/* A solver-independent record of the accepted steps of a plain solve, written by the solver itself through a few
   calls (rxStepRec*) and read by the adjoint's backward driver (rk4s.cpp), which reverses the steps the objective's own
   solve took instead of integrating a second time.

   Layout (one record per subject solve): nq base states, s stages per step, steps n = 0 ..
     t0[n], h[n]            step start and signed size
     a[(n * s + i) * nq]    the nq base states of stage i (the argument the stage's slope was evaluated at)
     J[n * nq * nq], k[n * s * nq]   Rosenbrock / Radau extras (frozen Jacobian, stage vectors); empty for explicit RK
   The solve is cut in segments, one per call of the solver over [x0, x1] (events lie between them): seg[j] says which
   steps (n0 .. n1 - 1) it took and yEnd[j * ny ..] is the state at x1.  A solver hook is: rxStepRecHandle() once
   per call, rxStepRecTrial(h) for the stage buffer of a trial, rxStepRecAccept(h, t, h) when the step is accepted (a
   rejected trial writes nothing that survives), rxStepRecSegBegin / rxStepRecSegEnd around each call (a NULL handle, no
   record is open: nothing). */
#ifndef RX_STEP_REC_H
#define RX_STEP_REC_H
#include <stddef.h>
#include <stdint.h>
#ifdef __cplusplus
#include <vector>
#include <cstddef>
#include <cstring>
#include <memory>
#include <utility>
// what a solver keeps with its record besides the steps (liblsoda: segments, events' states); replay skips it
struct rxStepAux { virtual ~rxStepAux() {} virtual void clear() = 0; virtual size_t bytes() const { return 0; } };
struct rxStepSeg { double x0, x1; size_t n0, n1; };
// an allocator whose resize leaves new doubles unset (a buffer written row by row, never zero-filled and then written)
template <class T> struct rxNoInit : std::allocator<T> {
  template <class U> struct rebind { typedef rxNoInit<U> other; };
  template <class U> void construct(U *p) { ::new ((void *)p) U; }
  template <class U, class... A> void construct(U *p, A &&...a) { ::new ((void *)p) U(std::forward<A>(a)...); }
};
struct rxStepRec {
  int s = 0, nq = 0, ny = 0;
  size_t ac = 0, sn0 = 0;                 // stage values of the accepted steps; the open segment's first step
  size_t jc = 0, kc = 0, tj = 0, tk = 0;  // accepted J and k values; the open trial's
  double sx0 = 0.0;                       // ... and its start
  bool bad = false;                       // a solver call failed, or the record passed cap
  size_t cap = 0;                         // bytes of steps a kept record may hold (0: no limit)
  std::vector<double> t0, h, a, J, yEnd, yStart;   // yStart: the ny states at the start of each segment
  std::vector<double> sy0;                         // ... the open segment's
  std::vector<double, rxNoInit<double>> k;  // extras; liblsoda: step n's block [corrector iterates, states, metadata]
  std::vector<size_t> kEnd;               // where step n's extras end in k (a solver whose extras vary in width)
  std::vector<rxStepSeg> seg;
  std::unique_ptr<rxStepAux> aux;
  bool auxOn = false;                     // this record's solver fills aux (the buffer may hold an earlier solver's)
  // the point and solver the record was made at (rxStepRecKey); 0 / empty: none given, so it is never handed out
  int method = 0;
  std::vector<double> key;
  bool keyIs(int m, const double *k_, size_t n) const {
    return method != 0 && method == m && key.size() == n && std::memcmp(key.data(), k_, n * sizeof(double)) == 0;
  }
  void clear() {
    ac = sn0 = jc = kc = tj = tk = 0; sx0 = 0.0;
    t0.clear(); h.clear(); a.clear(); J.clear(); k.clear(); kEnd.clear(); yEnd.clear(); yStart.clear(); sy0.clear();
    seg.clear(); bad = auxOn = false; if (aux) aux->clear(); method = 0; key.clear(); cap = 0;
  }
  size_t nStep() const { return kEnd.empty() ? h.size() : kEnd.size(); }
  // every segment has its start and end state (n wide) stored, and the extras are one block per step (jc, kc: the
  // accepted J and k values, exact even before the trim; 0 in a record built by hand) or read by the record's own aux
  bool rows(int n) const {
    const size_t sq = (size_t)s * nq, qq = (size_t)nq * nq, m = seg.size() * (size_t)n;
    bool ok = yStart.size() >= m && yEnd.size() >= m && (kEnd.empty() || auxOn);
    return ok && (jc == 0 || jc == nStep() * qq) && (kc == 0 || kc == nStep() * sq);
  }
  // segment g's steps have one block each in t0, h, a (and J, k when kept)
  bool holds(const rxStepSeg &g) const {
    const size_t sq = (size_t)s * nq, qq = (size_t)nq * nq;
    bool ok = g.n0 <= g.n1 && t0.size() >= g.n1 && h.size() >= g.n1 && a.size() >= g.n1 * sq;
    return ok && (J.empty() || J.size() >= g.n1 * qq) && (k.empty() || k.size() >= g.n1 * sq);
  }
  void shrink() {
    t0.shrink_to_fit(); h.shrink_to_fit(); a.shrink_to_fit(); J.shrink_to_fit(); k.shrink_to_fit();
    yEnd.shrink_to_fit(); yStart.shrink_to_fit(); sy0.shrink_to_fit(); key.shrink_to_fit(); kEnd.shrink_to_fit();
    seg.shrink_to_fit();
  }
  size_t bytes() const {
    return 8 * (t0.capacity() + h.capacity() + a.capacity() + J.capacity() + k.capacity() + yEnd.capacity() +
                yStart.capacity() + sy0.capacity()) +
           key.capacity() * 8 + kEnd.capacity() * sizeof(size_t) + seg.capacity() * sizeof(rxStepSeg)
               + (aux ? aux->bytes() : 0);
  }
};
// Replay of a kept record into the backward driver's own record (dst: s, nq, t0, h, a, J, k), a segment per solver call
struct rxStepReplay {
  const rxStepRec *R = nullptr; size_t seg = 0, miss = 0; bool failed = false;
  // the next segment of the record that is [xp, xout], ny states wide and starts from the very state ys holds (bit
  // for bit, all ny states; y is the state to move on to the end) is taken: its steps and end state go to dst / y.
  // A call the
  // record has no such segment for (a solve the objective did not make the same way: a steady-state iteration,
  // say) is a miss: the caller solves it, and the replay goes on from the segment it had reached.
  template <class D> bool take(D &dst, double xp, double xout, double *y, int ny, const double *ys) {
    if (R == nullptr || failed || R->auxOn) return false;   // (a record with an aux is read by its own solver)
    if (R->ny != ny || R->s != dst.s || R->nq != dst.nq || !R->rows(ny)) { failed = true; return false; }
    const size_t j = findSeg(xp, xout, ny, ys);
    if (j == R->seg.size()) { ++miss; return false; }
    const rxStepSeg &g = R->seg[j];
    if (!R->holds(g)) { failed = true; return false; }   // (never read past the record's end)
    appendSeg(dst, g);
    std::memcpy(y, R->yEnd.data() + j * (size_t)ny, (size_t)ny * sizeof(double));
    seg = j + 1; ++taken; return true;
  }
  // the first segment from seg on that matches the call, R->seg.size() when there is none
  size_t findSeg(double xp, double xout, int ny, const double *ys) const {
    size_t j = seg;
    for (; j < R->seg.size(); ++j)
      if (R->seg[j].x0 == xp && R->seg[j].x1 == xout &&
          std::memcmp(R->yStart.data() + j * (size_t)ny, ys, (size_t)ny * sizeof(double)) == 0) break;
    return j;
  }
  // copies the steps of segment g of the record to the end of dst
  template <class D> void appendSeg(D &dst, const rxStepSeg &g) const {
    const size_t sq = (size_t)R->s * R->nq, qq = (size_t)R->nq * R->nq;
    dst.t0.insert(dst.t0.end(), R->t0.begin() + g.n0, R->t0.begin() + g.n1);
    dst.h.insert(dst.h.end(), R->h.begin() + g.n0, R->h.begin() + g.n1);
    dst.a.insert(dst.a.end(), R->a.begin() + g.n0 * sq, R->a.begin() + g.n1 * sq);
    if (!R->J.empty()) dst.J.insert(dst.J.end(), R->J.begin() + g.n0 * qq, R->J.begin() + g.n1 * qq);
    if (!R->k.empty()) dst.k.insert(dst.k.end(), R->k.begin() + g.n0 * sq, R->k.begin() + g.n1 * sq);
  }
  size_t taken = 0;
  // the subject's reversal took its steps from the record (every call that asked found its segment)
  bool complete() const { return R != nullptr && !failed && miss == 0 && taken > 0; }
};
// FNV-1a over the values' bits, continued from h (start at rxHashStart)
#define rxHashStart 14695981039346656037ULL
static inline uint64_t rxHashDoubles(uint64_t h, const double *x, size_t n) {
  for (size_t q = 0; q < n; ++q) {
    uint64_t b; std::memcpy(&b, &x[q], sizeof(b));
    h = (h ^ b) * 1099511628211ULL; h ^= h >> 32;
  }
  return h;
}
// ... of the event data (times, amounts, intervals, event ids of every record) of the solve set up last (rxData.cpp):
// part of a kept record's key
extern uint64_t rxAdjDataStamp;
// the subject's kept record (est's inner solve wrote it, the gradient's solve replays it): null when none may be used
// or it was made by another method or at another point (key: the parameters, tolerances and sizes of the solve)
rxStepRec *rxStepKeepGet(int sub, int method, const double *key, size_t n);
// the bytes the kept records hold (memory estimate)
size_t rxStepKeptBytes(void);
void rxStepKeepSpend(int sub, bool replayed);
// *r (the thread's open or a kept record) becomes the one the thread's backward sweep reads (swapped, no copy): the
// open one is free for the solves the sweep makes itself (a steady-state period)
rxStepRec *rxStepRecSweep(rxStepRec *r);
// the solvers that write a record (rxStepRecKey's method)
enum { RX_STEP_REC_DOP853 = 1, RX_STEP_REC_ROS4 = 3, RX_STEP_REC_LSODA = 4 };
// the record of a solve opened with rxStepRecBegin that nobody keeps (an adjoint's interval solve), null on failure
const rxStepRec *rxStepScratchEnd(bool ok);
extern "C" {
#endif
void rxStepRecBegin(int nq, int s);
void *rxStepRecHandle(void);
double *rxStepRecTrial(void *h, int *nq);
void rxStepRecTrialJK(void *h, size_t nJ, size_t nk, double **J, double **k);
void rxStepRecAccept(void *h, double t, double dt);
void rxStepRecSegBegin(void *h, double x0, const double *y, int n);   /* y: the n states of the whole state vector */
void rxStepRecSegEnd(void *h, double x1, const double *y, int n, int ok);
void rxStepRecKey(void *h, int method, const double *key, int n);   /* a record without one is never replayed */
void rxStepRecEnd(int sub, int ok);
int rxStepRecWant(void);                  /* est asked this thread's solve to keep its record: base states, else 0 */
void rxStepKeepCtl(int what, int sub, const int *lay);
int rxStepKeepAsk(int what, int sub);
#ifdef __cplusplus
}
// closes the thread's record at the end of the scope, also when the solve throws: declared after rxStepRecBegin, it
// does nothing when rxStepRecEnd was reached.  sub: the subject whose kept records the failed solve replaces (-1: a
// record nobody keeps)
struct rxStepRecScope {
  int sub;
  explicit rxStepRecScope(int sub_ = -1) : sub(sub_) {}
  ~rxStepRecScope() { rxStepRecEnd(sub, 0); }
};
#endif
#endif
