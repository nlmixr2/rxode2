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

// At the start of an interval (after any dose at xs): a dose that moved g
// across crosses at xs, a fixed time.  The first probe of a subject only
// records g.
void rxCrossStart(rx_solving_options_ind *ind, int subj, int neq, double xs, double *ys) {
  bool changed = _rxCrossEndSubj != subj || (int)_rxCrossEnd.size() != neq ||
    !std::equal(ys, ys + neq, _rxCrossEnd.begin());
  static thread_local rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xs, ys, p);
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    double gk = p.g(k);
    if (st == NULL || st->crossed) continue;
    if (changed) st->cA = st->cB = NA_REAL;
    if (ISNAN(gk)) {
      // a missing value breaks the trajectory: the next one starts afresh
      st->have = 0;
      continue;
    }
    if (st->have && rxCrossTransition(st->gLast, gk, p.dir(k))) {
      st->crossed = 1;
      st->tau = xs;
      st->dot = R_PosInf;
      st->m = p.m(k);
      // the solver may not restart here: freeze at the end of the interval
      st->pending = rxCrossHasCopies(st->m);
    }
    st->gLast = gk;
    st->have = 1;
    // the solver's evaluations from here are on the trajectory after any dose
    st->gRun = gk;
    st->tRun = xs;
  }
}

// g at the end of the interval, the next one's start
static void rxCrossSetLast(rxCrossState *st, double g1, double xout) {
  st->gLast = g1;
  st->have = 1;
  if (ISNA(st->cB)) {
    st->gRun = g1;
    st->tRun = xout;
  }
}

// A dose crossed at xs: the frozen states take the values there; 1 when they
// changed
static int rxCrossFreezePending(rxCrossState *st, int neq, const double *ys, double *yout) {
  if (!st->pending) return 0;
  rxCrossFreeze(st->m, neq, ys, yout);
  st->pending = 0;
  return 1;
}

// Does call site st have g at the start and end (g1) of the interval?  A
// missing value breaks the trajectory: the next one starts afresh.
static bool rxCrossHas(rxCrossState *st, double g1, double xout) {
  if (ISNAN(g1)) {
    st->have = 0;
    return false;
  }
  if (st->have) return true;
  rxCrossSetLast(st, g1, xout);
  return false;
}

// One pass over the call sites after the interval (xs, xout]; *tNew gets the
// earliest crossing it located.  Returns 1 when the integrator was used or
// the state changed.
static int rxCrossPass(rx_solving_options_ind *ind, int subj, int neq, double xs,
                       const double *ys, double xout, double *yout,
                       const rxTteInteg &integ, double *tNew) {
  rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xout, yout, p);
  int used = 0;
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL) continue;
    used |= rxCrossFreezePending(st, neq, ys, yout);
    if (st->crossed || !rxCrossHas(st, p.g(k), xout)) continue;
    if (rxCrossLocate(ind, subj, k, neq, st, xs, ys, xout, yout, p.g(k), p.dir(k),
                      p.m(k), integ)) {
      used = 1;
      if (st->crossed && st->tau < *tNew) *tNew = st->tau;
    }
    rxCrossSetLast(st, p.g(k), xout);
  }
  return used;
}

// Call sites without a value before a crossing at t (one whose g uses that
// crossing) start from it, with the state y there; 1 when any did
static int rxCrossRestart(rx_solving_options_ind *ind, int subj, double t, double *y) {
  rxCrossProbeVal p;
  rxCrossProbe(ind, subj, t, y, p);
  int any = 0;
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed || st->have || ISNAN(p.g(k))) continue;
    st->gLast = st->gRun = p.g(k);
    st->tRun = t;
    st->have = 1;
    any = 1;
  }
  return any;
}

// After the interval (xs, xout] is solved: locate the crossings in it, again
// from each new crossing for call sites whose g needs it.  Returns 1 when the
// integrator was used or the state changed (it must restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  double tNew = R_PosInf;
  int used = rxCrossPass(ind, subj, neq, xs, ys, xout, yout, integ, &tNew);
  std::vector<double> y0(ys, ys + neq), y1(neq);
  double t0 = xs;
  for (int pass = 0; pass < rxCrossN() && tNew < xout; pass++) {
    std::copy(y0.begin(), y0.end(), y1.begin());
    integ(y1.data(), t0, tNew);
    used = 1;
    t0 = tNew;
    y0 = y1;
    if (!rxCrossRestart(ind, subj, t0, y1.data())) break;
    tNew = R_PosInf;
    rxCrossPass(ind, subj, neq, t0, y0.data(), xout, yout, integ, &tNew);
  }
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  _rxCrossEnd.assign(yout, yout + neq);
  _rxCrossEndSubj = subj;
  return used;
}
