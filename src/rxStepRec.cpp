#include "rxStepRec.h"
#include "../inst/include/rxMemAlloc.h"
#include "../inst/include/rxTls.h"
#include <algorithm>
#include <atomic>
#include <mutex>
// The kept records: one slot per subject, filled by est's inner solve (rxode2AdjKeepCtl what = 2 asks for it), taken by
// the gradient's solve at the same point (what = 3 allows it).
// A subject's inner solve is repeated many times (one per Newton step) and only the last one is replayed.  Each thread
// therefore keeps the record of its latest solve in a buffer of its own (hot in the cache: a repeat of the same subject
// overwrites it) and hands it to the subject's slot only when another subject's solve ends on the thread, or when the
// gradient asks (flush); a sequence number lets the latest solve of a subject win when two threads held one.
// valid is read without the slot mutex (rxStepKeepAsk, rxStepKeepGet from several threads): atomic, set after the swap.
// failSeq: the sequence number of the subject's latest failed solve or spent record; a record older than it is never published.
struct rxStepKeepSlot {
  std::atomic<bool> valid{false}; bool allow = false, done = false; unsigned long seq = 0, failSeq = 0; rxStepRec rec;
  rxStepKeepSlot() {}
  rxStepKeepSlot(const rxStepKeepSlot &o) : valid(o.valid.load()), allow(o.allow), done(o.done), seq(o.seq),
    failSeq(o.failSeq), rec() {}
  rxStepKeepSlot &operator=(const rxStepKeepSlot &o) {
    valid.store(o.valid.load()); allow = o.allow; done = o.done; seq = o.seq; failSeq = o.failSeq; return *this;
  }
};
static std::vector<rxStepKeepSlot> rxKeepSlots;
struct rxStepThread { rxStepRec cur, pend, sweep; int pendSub = -1; unsigned long pendSeq = 0; bool on = false; };
static std::vector<rxStepThread *> rxThreads;
static std::mutex rxThreadsMu;
static std::mutex rxSlotMu;   // the compare + swap of a slot (two threads can hold a record of the same subject)
static std::atomic<unsigned long> rxSeq(0);
static thread_local rxStepThread *rxTh = NULL;
static thread_local bool rxRecStash = false;
static int rxRecNq = 0;   // the adjoint layout's base states (est registers it: rxode2AdjKeepCtl what = 1)
// The memory the kept records' steps may take together, in KB (rxode2AdjKeepCtl what = 10 sets it, < 0: this default);
// each subject's slot holds at most an equal share, counting its buffers' capacities (rxKeepFit()).  A solve that
// passes its share keeps no record: the reversal solves its intervals.  On top of the limit: each thread's own buffers
// (the open, the pending and the swept record), which rxStepKeptBytes() counts
#define RX_STEP_KEEP_KB (1 << 20)
static int rxKeepKb = RX_STEP_KEEP_KB;
static size_t rxKeepShare() {
  return std::max<size_t>((size_t)rxKeepKb * 1024 / std::max<size_t>(rxKeepSlots.size(), 1), 1);
}
// r into its share of the limit: unused capacity is released, and a record that is still too large is freed (false)
static bool rxKeepFit(rxStepRec &r) {
  const size_t share = rxKeepShare();
  if (r.bytes() <= share) return true;
  r.shrink();
  if (r.bytes() <= share) return true;
  r = rxStepRec();
  return false;
}
static void rxPendToSlot(rxStepThread *t);
// a thread that ends hands its pending record to the subject's slot and frees its buffers (the thread list is not left
// with a record per worker ever created); a thread's own object with a destructor: RX_TLS_OBJ, and the destructor reads
// no thread_local (rxTlsFreeList runs it after the thread's TLS may be gone)
struct rxThreadHolder {
  rxStepThread *p = NULL;
  ~rxThreadHolder() {
    if (p == NULL) return;
    std::lock_guard<std::mutex> lk(rxThreadsMu);
    rxPendToSlot(p);
    rxThreads.erase(std::remove(rxThreads.begin(), rxThreads.end(), p), rxThreads.end());
    delete p; p = NULL;
  }
};
static rxStepThread *rxThread() {
  if (rxTh == NULL) {
    RX_TLS_OBJ(static, rxThreadHolder, hold);
    std::lock_guard<std::mutex> lk(rxThreadsMu);
    rxTh = hold.p = new rxStepThread();
    rxThreads.push_back(rxTh);
  }
  return rxTh;
}
// the thread's pending record goes to its subject's slot (the buffer the slot held comes back: no copy).  One that
// does not fit replaces the slot's earlier record too
static void rxPendToSlot(rxStepThread *t) {
  if (t->pendSub >= 0 && t->pendSub < (int)rxKeepSlots.size()) {
    rxStepKeepSlot &K = rxKeepSlots[(size_t)t->pendSub];
    std::lock_guard<std::mutex> lk(rxSlotMu);
    if (t->pendSeq > K.failSeq && (!K.valid.load(std::memory_order_relaxed) || K.seq < t->pendSeq)) {
      if (rxKeepFit(t->pend)) {
        std::swap(K.rec, t->pend); K.seq = t->pendSeq; K.valid.store(true, std::memory_order_release);
      } else {
        K.failSeq = t->pendSeq; K.valid.store(false, std::memory_order_release);
      }
    }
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
  if (r == NULL) return;
  const size_t sq = (size_t)r->s * (size_t)r->nq;
  if (r->bad) return;   // (the next trial overwrites this one: the buffers stop growing)
  if (r->cap != 0 && sizeof(double) * (r->ac + sq + r->jc + r->tj + r->kc + r->tk + 2 * (r->t0.size() + 1)) > r->cap) {
    r->bad = true;
    return;
  }
  r->ac += sq;
  r->jc += r->tj; r->kc += r->tk; r->tj = r->tk = 0;
  r->t0.push_back(t); r->h.push_back(dt);
}
void rxStepRecSegBegin(void *h, double x0, const double *y, int n) {
  if (h == NULL) return;
  rxStepRec *r = (rxStepRec *)h; r->sx0 = x0; r->sn0 = r->nStep();
  rxMemAssign(adjointSweep, r->sy0, y, y + n);
}
void rxStepRecSegEnd(void *h, double x1, const double *y, int n, int ok) {
  rxStepRec *r = (rxStepRec *)h;
  if (r == NULL || r->bad) return;   // (not kept: the segments' states stop growing too)
  if (!ok || (r->ny != 0 && r->ny != n) || (int)r->sy0.size() != n) { r->bad = true; return; }
  r->ny = n;
  r->seg.push_back({r->sx0, x1, r->sn0, r->nStep()});
  r->yEnd.insert(r->yEnd.end(), y, y + n);
  r->yStart.insert(r->yStart.end(), r->sy0.begin(), r->sy0.end());
}
void rxStepRecKey(void *h, int method, const double *key, int n) {
  rxStepRec *r = (rxStepRec *)h;
  r->method = method;
  // (only a solve that keeps its record is given a key)
  r->cap = rxKeepShare();
  rxMemAssign(adjointSweep, r->key, key, key + n);
}
// the subject's solve is over: its record stays on the thread (a failed or empty one is dropped)
void rxStepRecEnd(int sub, int ok) {
  rxStepThread *t = rxTh;
  if (t == NULL || !t->on) return;
  t->on = false;
  // (the thread's pending record is read by rxFlushAll from another thread: changed only under rxThreadsMu)
  std::lock_guard<std::mutex> lkT(rxThreadsMu);
  if (t->pendSub == sub) t->pendSub = -1;   // (this solve replaces the subject's earlier one)
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return;
  if (!ok || t->cur.bad || t->cur.seg.empty()) {
    // a failed solve replaces the subject's earlier ones wherever they are: the slot's, and a pending one of another
    // thread (published later, but older than failSeq)
    rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
    std::lock_guard<std::mutex> lk(rxSlotMu);
    K.failSeq = ++rxSeq; K.valid.store(false, std::memory_order_release);
    return;
  }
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
  std::lock_guard<std::mutex> lk(rxThreadsMu);   // (an exiting thread publishes into the slots under it)
  for (rxStepThread *t : rxThreads) {
    t->pendSub = -1;
    if (nsub > 0) continue;
    t->on = false;   // (the fit is over: no solve runs)
    t->cur = rxStepRec(); t->pend = rxStepRec(); t->sweep = rxStepRec();
  }
  rxMemResize(adjointSweep, rxKeepSlots, (size_t)std::max(nsub, 0));
  for (rxStepKeepSlot &K : rxKeepSlots) {
    K.valid.store(false); K.allow = K.done = false; K.failSeq = 0;
    rxKeepFit(K.rec);   // (more subjects: a smaller share)
  }
}
static void rxKeepDrop(int sub) {
  {
    std::lock_guard<std::mutex> lk(rxThreadsMu);
    for (rxStepThread *t : rxThreads) if (sub < 0 || t->pendSub == sub) t->pendSub = -1;
  }
  for (size_t i = 0; i < rxKeepSlots.size(); ++i) if (sub < 0 || (int)i == sub) rxKeepSlots[i].valid.store(false);
}
static void rxKeepAllow(int sub, bool allow) {
  rxFlushAll();
  if (sub >= 0 && sub < (int)rxKeepSlots.size()) rxKeepSlots[(size_t)sub].allow = allow;
}
// the memory all records may take (kb < 0: the default); those that no longer fit are dropped
static void rxKeepLimit(int kb) {
  rxKeepKb = kb < 0 ? RX_STEP_KEEP_KB : kb;
  for (rxStepKeepSlot &K : rxKeepSlots) if (!rxKeepFit(K.rec)) K.valid.store(false);
}
// est's control (rxode2AdjKeepCtl): 0 size, 1 layout, 2 this thread's solves keep their record, 3 subject may
// replay, 4 drop, 10 memory limit
void rxStepKeepCtl(int what, int sub, const int *lay) {
  if (what == 0) rxKeepReset(sub);
  else if (what == 1) rxRecNq = lay != NULL ? lay[1] : 0;
  else if (what == 2) rxRecStash = sub != 0;
  else if (what == 3) rxKeepAllow(sub, lay != NULL);
  else if (what == 4) rxKeepDrop(sub);
  else if (what == 10) rxKeepLimit(sub);
}
// 5 kept, 6 bytes, 7 did the last gradient solve replay
// (5: asked by the thread that ran the solve; 6: the main thread),
// 8 may the subject replay now (kept and allowed, nothing flushed here), 9 the number of live thread records
int rxStepKeepAsk(int what, int sub) {
  if (what == 9) { std::lock_guard<std::mutex> lk(rxThreadsMu); return (int)rxThreads.size(); }
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return 0;
  if (what == 6) rxFlushAll();
  const rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  if (what == 5) {
    if (K.valid.load(std::memory_order_acquire)) return 1;
    std::lock_guard<std::mutex> lkT(rxThreadsMu);   // (pendSub changes under it: rxFlushAll)
    if (rxTh == NULL || rxTh->pendSub != sub) return 0;
    // (a pending record older than the subject's latest failure is never published)
    std::lock_guard<std::mutex> lk(rxSlotMu);
    return rxTh->pendSeq > K.failSeq;
  }
  if (what == 8) return K.valid.load(std::memory_order_acquire) && K.allow;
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
rxStepRec *rxStepKeepGet(int sub, int method, const double *key, size_t n) {
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return nullptr;
  rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  return K.valid.load(std::memory_order_acquire) && K.allow && K.rec.keyIs(method, key, n) ? &K.rec : nullptr;
}
size_t rxStepKeptBytes(void) {
  std::lock_guard<std::mutex> lk(rxThreadsMu);
  size_t b = 0;
  for (const rxStepThread *t : rxThreads) b += t->cur.bytes() + t->pend.bytes() + t->sweep.bytes();
  std::lock_guard<std::mutex> lkS(rxSlotMu);
  for (const rxStepKeepSlot &K : rxKeepSlots) b += K.rec.bytes();
  return b;
}
void rxStepKeepSpend(int sub, bool replayed) {
  if (sub < 0 || sub >= (int)rxKeepSlots.size()) return;
  rxStepKeepSlot &K = rxKeepSlots[(size_t)sub];
  std::lock_guard<std::mutex> lk(rxSlotMu);   // (a record of the subject still pending on a thread is never published)
  K.failSeq = ++rxSeq;
  K.valid.store(false); K.allow = false; K.done = replayed;
  rxKeepFit(K.rec);   // (a swept record left the sweep's earlier buffers here)
}
rxStepRec *rxStepRecSweep(rxStepRec *r) {
  rxStepThread *t = rxThread();
  std::swap(t->sweep, *r);
  return &t->sweep;
}
