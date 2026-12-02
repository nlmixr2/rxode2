#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <algorithm>
#include <vector>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"
#include "crossModel.h"
#include "crossState.h"

// Threshold crossings: locating them after each solved interval of the
// record loop (see cross.cpp; one call site's search is in crossFind.cpp)

// The state at the end of the last interval of a subject: a candidate the
// solver saw past it is dropped when an event changes the state there
static thread_local std::vector<double> _rxCrossEnd;
static thread_local int _rxCrossEndSubj = -1;

// The call sites not crossed take g at t as their start (the solver's
// evaluations are watched from there); a missing value breaks the trajectory
// and the next one starts afresh
static void rxCrossBaseline(int subj, const rxCrossProbeVal &p, double t) {
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed) continue;
    double g = p.g(k);
    st->have = !ISNAN(g);
    st->gLast = g;
    st->dropUpTo(t);
    if (st->cand.empty()) {
      st->gRun = st->have ? g : NA_REAL;
      st->tRun = st->have ? t : NA_REAL;
    }
  }
}

// At the start of an interval (after any dose at xs): a dose that moved g
// across crosses at xs, a fixed time.  The first probe of a subject only
// records g.
void rxCrossStart(rx_solving_options_ind *ind, int subj, int neq, double xs, double *ys) {
  bool changed = _rxCrossEndSubj != subj || (int)_rxCrossEnd.size() != neq ||
    !std::equal(ys, ys + neq, _rxCrossEnd.begin());
  static thread_local rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xs, ys, p);
  int any = 0;
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed) continue;
    if (changed) st->cand.clear();
    if (!st->have || ISNAN(p.g(k)) || !rxCrossTransition(st->gLast, p.g(k), p.dir(k))) continue;
    st->crossed = 1;
    st->tau = xs;
    st->dot = R_PosInf;
    st->m = p.m(k);
    // the solver may not restart here: freeze at the end of the interval
    st->pending = rxCrossHasCopies(st->m);
    any = 1;
  }
  // a crossing here may give another call site its g
  if (any) rxCrossProbe(ind, subj, xs, ys, p);
  rxCrossBaseline(subj, p, xs);
}

// A dose crossed at xs: the frozen states take the values there; 1 when any
// changed
static int rxCrossFreezePending(int subj, int n, int neq, const double *ys, double *yout) {
  int used = 0;
  for (int k = 1; k <= n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || !st->pending) continue;
    rxCrossFreeze(st->m, neq, ys, yout);
    st->pending = 0;
    used = 1;
  }
  return used;
}

// The crossing of each call site in (t0, xout] (NA for none), g1 at xout from
// p1; returns the earliest
static double rxCrossFindAll(rx_solving_options_ind *ind, int subj, int neq, double xs,
                             const double *ys, double t0, double xout,
                             const rxCrossProbeVal &p1, const rxTteInteg &integ,
                             std::vector<double> &tau, int *used) {
  double best = R_PosInf;
  tau.assign((size_t)p1.n, NA_REAL);
  for (int k = 1; k <= p1.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed || !st->have || ISNAN(p1.g(k))) continue;
    double t = rxCrossFindSite(ind, subj, k, neq, st, xs, ys, t0, xout, p1.g(k),
                               p1.dir(k), integ, used);
    tau[k - 1] = t;
    if (!ISNA(t) && t < best) best = t;
  }
  return best;
}

// Commit the call sites crossing first, at best (the same crossing written
// twice crosses at the same time); returns the last of them
static double rxCrossCommitFirst(rx_solving_options_ind *ind, int subj, int neq, double xs,
                                 const double *ys, double xout, double *yout,
                                 const rxCrossProbeVal &p1, const std::vector<double> &tau,
                                 double best, const rxTteInteg &integ) {
  double tol = 1e-9 * std::max(1.0, fabs(best)), last = best;
  for (int k = 1; k <= p1.n; k++) {
    if (ISNA(tau[k - 1]) || tau[k - 1] > best + tol) continue;
    rxCrossCommit(ind, subj, k, neq, rxCrossGet(subj, k), tau[k - 1], p1.m(k), xs, ys,
                  xout, yout, integ);
    if (tau[k - 1] > last) last = tau[k - 1];
  }
  return last;
}

// After the interval (xs, xout] is solved: locate its crossings in time
// order, each from the last, since one crossing may change the g of another
// (call sites crossing together are marked together).  Returns 1 when the
// integrator was used or the state changed (it must restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  rxCrossProbeVal p1, p0;
  rxCrossProbe(ind, subj, xout, yout, p1);
  int used = rxCrossFreezePending(subj, p1.n, neq, ys, yout);
  std::vector<double> tau, y0(neq);
  double t0 = xs;
  for (int pass = 0; pass <= p1.n; pass++) {
    if (pass > 0) rxCrossProbe(ind, subj, xout, yout, p1);
    double best = rxCrossFindAll(ind, subj, neq, xs, ys, t0, xout, p1, integ, tau, &used);
    if (!R_FINITE(best)) break;
    best = rxCrossCommitFirst(ind, subj, neq, xs, ys, xout, yout, p1, tau, best, integ);
    used = 1;
    // the others start again after the crossing
    t0 = best;
    std::copy(ys, ys + neq, y0.begin());
    if (best > xs) integ(y0.data(), xs, best);
    rxCrossProbe(ind, subj, best, y0.data(), p0);
    rxCrossBaseline(subj, p0, best);
  }
  rxCrossBaseline(subj, p1, xout);
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  _rxCrossEnd.assign(yout, yout + neq);
  _rxCrossEndSubj = subj;
  return used;
}
