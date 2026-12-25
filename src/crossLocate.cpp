#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include "../inst/include/rxTls.h"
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
RX_TLS_OBJ(static, std::vector<double>, _rxCrossEnd);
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

// The frozen states in out take the values at their crossing again (an event
// such as a reset may have changed them, or the solver may not have restarted
// when they were set); 1 when any changed
static int rxCrossRefreeze(int subj, int n, int neq, double *out) {
  int changed = 0;
  for (int k = 1; k <= n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || !st->crossed || (int)st->yAt.size() != neq) continue;
    changed |= rxCrossFreeze(st->m, neq, st->yAt.data(), out);
  }
  return changed;
}

// Call site k (probe p at t, state y) crosses at t when g is across 0 from
// its start; 1 when it did
static int rxCrossJump(rxCrossState *st, const rxCrossProbeVal &p, int k, int neq,
                       double t, double *y, double *out) {
  if (!st->have || ISNAN(p.g(k)) || !rxCrossTransition(st->gLast, p.g(k), p.dir(k))) return 0;
  st->crossed = 1;
  st->tau = t;
  st->dot = R_PosInf;
  st->m = p.m(k);
  if (rxCrossHasCopies(st->m)) rxMemAssign(crossState, st->yAt, y, y + neq);
  if (out != NULL) rxCrossFreeze(st->m, neq, y, out);
  return 1;
}

// At t (state y): a call site whose g is now across 0 from its start crosses
// at t, a fixed time (a dose moved it, or another crossing at t changed it,
// possibly in turn); then the others start from t.  The frozen states go into
// out (when not NULL).  clear drops the candidates the solver saw (an event changed
// the state).  The first probe of a subject only records g.
static void rxCrossAt(rx_solving_options_ind *ind, int subj, int neq, double t,
                      double *y, double *out, bool clear, rxCrossProbeVal &p) {
  for (int pass = 0; pass < 100; pass++) {
    rxCrossProbe(ind, subj, t, y, p);
    int any = 0;
    for (int k = 1; k <= p.n; k++) {
      rxCrossState *st = rxCrossGet(subj, k);
      if (st == NULL || st->crossed) continue;
      if (clear) st->cand.clear();
      any |= rxCrossJump(st, p, k, neq, t, y, out);
    }
    if (!any) break;
  }
  rxCrossBaseline(subj, p, t);
}

// At the start of an interval (after any dose at xs)
void rxCrossStart(rx_solving_options_ind *ind, int subj, int neq, double xs, double *ys) {
  bool changed = _rxCrossEndSubj != subj || (int)_rxCrossEnd.size() != neq ||
    !std::equal(ys, ys + neq, _rxCrossEnd.begin());
  RX_TLS_OBJ(static, rxCrossProbeVal, p);
  rxCrossAt(ind, subj, neq, xs, ys, NULL, changed, p);
  rxCrossRefreeze(subj, p.n, neq, ys);
}

// After the last record (and its dose), whose state yp has no interval after
// it: the frozen states go straight into it
void rxCrossEnd(rx_solving_options_ind *ind, int subj, int neq, double xp, double *yp) {
  rxCrossProbeVal p;
  rxCrossAt(ind, subj, neq, xp, yp, yp, false, p);
  rxCrossRefreeze(subj, p.n, neq, yp);
}


// The crossing of each call site in (t0, xout] (NA for none), g1 at xout from
// p1; returns the earliest
static double rxCrossFindAll(rx_solving_options_ind *ind, int subj, int neq, double xs,
                             const double *ys, double t0, double xout,
                             const rxCrossProbeVal &p1, const rxTteInteg &integ,
                             std::vector<double> &tau, int *used) {
  double best = R_PosInf;
  rxMemAssign(fixed, tau, (size_t)p1.n, NA_REAL);
  for (int k = 1; k <= p1.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    // g missing at xout still leaves a crossing the solver saw
    if (st == NULL || st->crossed || !st->have) continue;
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
  int used = rxCrossRefreeze(subj, p1.n, neq, yout);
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
    rxCrossAt(ind, subj, neq, best, y0.data(), yout, false, p0);
  }
  rxCrossBaseline(subj, p1, xout);
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  rxMemAssign(fixed, _rxCrossEnd, yout, yout + neq);
  _rxCrossEndSubj = subj;
  return used;
}
