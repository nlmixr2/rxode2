#include "rxStepRec.h"
#include "../inst/include/rxMemAlloc.h"
#include <algorithm>
#include <atomic>
#include <mutex>
// The kept records: one slot per subject, filled by est's inner solve (rxode2AdjKeepCtl what = 2 asks for it), taken by
// the gradient's solve at the same point (what = 3 allows it); the controls are those of the liblsoda records.
// A subject's inner solve is repeated many times (one per Newton step) and only the last one is replayed.  Each thread
// therefore keeps the record of its latest solve in a buffer of its own (hot in the cache: a repeat of the same subject
// overwrites it) and hands it to the subject's slot only when another subject's solve ends on the thread, or when the
// gradient asks (flush); a sequence number lets the latest solve of a subject win when two threads held one.
struct rxStepKeepSlot { bool valid = false, allow = false, done = false; unsigned long seq = 0; rxStepRec rec; };
static std::vector<rxStepKeepSlot> rxKeepSlots;
struct rxStepThread { rxStepRec cur, pend; int pendSub = -1; unsigned long pendSeq = 0; bool on = false; };
static std::vector<rxStepThread *> rxThreads;
static std::mutex rxThreadsMu;
static std::mutex rxSlotMu;   // the compare + swap of a slot (two threads can hold a record of the same subject)
static std::atomic<unsigned long> rxSeq(0);
static thread_local rxStepThread *rxTh = NULL;
static thread_local bool rxRecStash = false;
static int rxRecNq = 0;   // the adjoint layout's base states (est registers it: rxode2AdjKeepCtl what = 1)
static rxStepThread *rxThread() {
  if (rxTh == NULL) {
    std::lock_guard<std::mutex> lk(rxThreadsMu);
    rxTh = new rxStepThread();
    rxThreads.push_back(rxTh);
  }
  return rxTh;
}
// the thread's pending record goes to its subject's slot (the buffer the slot held comes back: no copy)
static void rxPendToSlot(rxStepThread *t) {
  if (t->pendSub >= 0 && t->pendSub < (int)rxKeepSlots.size()) {
    rxStepKeepSlot &K = rxKeepSlots[(size_t)t->pendSub];
    std::lock_guard<std::mutex> lk(rxSlotMu);
    if (!K.valid || K.seq < t->pendSeq) { std::swap(K.rec, t->pend); K.valid = true; K.seq = t->pendSeq; }
  }
  t->pendSub = -1;
}
static void rxFlushAll() {
  std::lock_guard<std::mutex> lk(rxThreadsMu);
  for (rxStepThread *t : rxThreads) rxPendToSlot(t);
}

extern "C" {
int rxStepRecWant(void) { return rxRecStash ? rxRecNq : 0; }
void rxStepRecBegin(int nq, int s) {
  rxStepThread *t = rxThread();
  t->cur.clear(); t->cur.nq = nq; t->cur.s = s; t->cur.ny = 0;
  t->on = true;
}
// the thread's open record (one thread-local read per solver call; NULL: nothing is being kept)
void *rxStepRecHandle(void) { return rxTh != NULL && rxTh->on ? &rxTh->cur : NULL; }
// the stage buffer of a trial step: the tail of the record's stage array (a rejected trial is overwritten by the next)
double *rxStepRecTrial(void *h, int *nq) {
  rxStepRec *r = (rxStepRec *)h;
  const size_t sq = (size_t)r->s * (size_t)r->nq;
  *nq = r->nq;
  if (r->a.size() < r->ac + sq) rxMemResize(adjointSweep, r->a, std::max(r->ac + sq, 2 * r->a.size()));   // (doublings)
  return r->a.data() + r->ac;
}
// the trial's Jacobian and stage vectors: the tails of J and k (a rejected trial is overwritten by the next)
void rxStepRecTrialJK(void *h, size_t nJ, size_t nk, double **J, double **k) {
  rxStepRec *r = (rxStepRec *)h;
  if (r->J.size() < r->jc + nJ) rxMemResize(adjointSweep, r->J, std::max(r->jc + nJ, 2 * r->J.size()));   // (doublings)
  if (r->k.size() < r->kc + nk) rxMemResize(adjointSweep, r->k, std::max(r->kc + nk, 2 * r->k.size()));
  r->tj = nJ; r->tk = nk;
  *J = r->J.data() + r->jc; *k = r->k.data() + r->kc;
}
void rxStepRecAccept(void *h, double t, double dt) {
  rxStepRec *r = (rxStepRec *)h;
  r->ac += (size_t)r->s * (size_t)r->nq;
  r->jc += r->tj; r->kc += r->tk; r->tj = r->tk = 0;
  r->t0.push_back(t); r->h.push_back(dt);
}
void rxStepRecSegBegin(void *h, double x0, const double *y) {
  rxStepRec *r = (rxStepRec *)h; r->sx0 = x0; r->sn0 = r->nStep();
  rxMemAssign(adjointSweep, r->sy0, y, y + r->nq);
}
void rxStepRecSegEnd(void *h, double x1, const double *y, int n, int ok) {
  rxStepRec *r = (rxStepRec *)h;
  if (!ok || (r->ny != 0 && r->ny != n)) { r->bad = true; return; }
  r->ny = n;
  r->seg.push_back({r->sx0, x1, r->sn0, r->nStep()});
  r->yEnd.insert(r->yEnd.end(), y, y + n);
  r->yStart.insert(r->yStart.end(), r->sy0.begin(), r->sy0.end());
}
// the subject's solve is over: its record stays on the thread (a failed or empty one is dropped)
void rxStepRecEnd(int sub, int ok) {
  rxStepThread *t = rxTh;
  if (t == NULL || !t->on) return;
  t->on = false;
  if (t->pendSub == sub) t->pendSub = -1;   // (this solve replaces the subject's earlier one)
  if (!ok || t->cur.bad || t->cur.seg.empty() || sub < 0 || sub >= (int)rxKeepSlots.size()) return;
  rxMemResize(adjointSweep, t->cur.a, t->cur.ac);   // (the buffers of a trial that was not taken)
  if (!t->cur.auxOn) {   // (a solver with an aux sizes its own J and k)
    rxMemResize(adjointSweep, t->cur.J, t->cur.jc); rxMemResize(adjointSweep, t->cur.k, t->cur.kc);
  }
  rxPendToSlot(t);
  std::swap(t->pend, t->cur);
  t->pendSub = sub; t->pendSeq = ++rxSeq;
}
// a new objective: nothing kept earlier may be replayed (the slots keep their buffers: no allocation per solve)
static void rxKeepReset(int nsub) {
  for (rxStepThread *t : rxThreads) t->pendSub = -1;
  rxMemResize(adjointSweep, rxKeepSlots, (size_t)std::max(nsub, 0));
  for (rxStepKeepSlot &K : rxKeepSlots) K.valid = K.allow = K.done = false;
}
static void rxKeepDrop(int sub) {
  for (rxStepThread *t : rxThreads) if (sub < 0 || t->pendSub == sub) t->pendSub = -1;
  for (size_t i = 0; i < rxKeepSlots.size(); ++i) if (sub < 0 || (int)i == sub) rxKeepSlots[i].valid = false;
}
// est's control (rxode2AdjKeepCtl): 0 size, 1 layout, 2 this thread's solves keep their record, 3 subject may
// replay, 4 drop
void rxStepKeepCtl(int what, int sub, const int *lay) {
  if (what == 0) rxKeepReset(sub);
  else if (what == 1) rxRecNq = lay != NULL ? lay[1] : 0;
  else if (what == 2) rxRecStash = sub != 0;
  else if (what == 3) {
    rxFlushAll();
    if (sub >= 0 && sub < (int)rxKeepSlots.size()) rxKeepSlots[(size_t)sub].allow = lay != NULL;
  }
  else if (what == 4) rxKeepDrop(sub);
}
// 5 kept, 6 bytes, 7 did the last gradient solve replay (5: asked by the thread that ran the solve; 6: the main thread)
int rxStepKeepAsk(int what, int sub) {
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return 0;
  if (what == 6) rxFlushAll();
  const rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  if (what == 5) return K.valid || (rxTh != NULL && rxTh->pendSub == sub);
  return what == 6 ? (int)std::min<size_t>(K.rec.bytes(), 2000000000u) : K.done;
}
}
// the solve opened with rxStepRecBegin was not one to keep (the adjoint's own interval solve): its record, null when
// the solve failed
const rxStepRec *rxStepScratchEnd(bool ok) {
  rxStepThread *t = rxTh;
  if (t == NULL || !t->on) return nullptr;
  t->on = false;
  return ok && !t->cur.bad && !t->cur.seg.empty() ? &t->cur : nullptr;
}
rxStepRec *rxStepKeepGet(int sub) {
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return nullptr;
  rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  return K.valid && K.allow ? &K.rec : nullptr;
}
void rxStepKeepSpend(int sub, bool replayed) {
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return;
  rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  K.valid = false; K.allow = false; K.done = replayed;
}
