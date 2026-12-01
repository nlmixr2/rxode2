#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <algorithm>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"
#include "crossModel.h"
#include "crossState.h"

// Threshold crossings: locating them after each solved interval of the
// record loop (see cross.cpp)

// dg/dt of crossing k at (tau, y): a central difference along the trajectory
// direction (dy/dt, 1)
static double rxCrossDot(rx_solving_options_ind *ind, int subj, int k, int neq,
                         double tau, const double *y) {
  std::vector<double> f(neq), yh(neq);
  rxCrossProbeVal p;
  std::copy(y, y + neq, yh.begin());
  int nq[2] = {neq, subj};
  ((t_dydt)rxCrossCurrent()->dydt)(nq, tau, yh.data(), f.data());
  double h = 6e-6 * std::max(fabs(tau), 1.0);
  for (int j = 0; j < neq; j++) yh[j] = y[j] + h * f[j];
  rxCrossProbe(ind, subj, tau + h, yh.data(), p);
  double gp = p.g(k);
  for (int j = 0; j < neq; j++) yh[j] = y[j] - h * f[j];
  rxCrossProbe(ind, subj, tau - h, yh.data(), p);
  return (gp - p.g(k)) / (2.0 * h);
}

// At the start of an interval (after any dose at xs): a dose that moved g
// across crosses at xs, a fixed time.  The first probe of a subject only
// records g.
void rxCrossStart(rx_solving_options_ind *ind, int subj, double xs, double *ys) {
  static thread_local rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xs, ys, p);
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    double gk = p.g(k);
    if (st == NULL || st->crossed || ISNAN(gk)) continue;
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

// Time in (xs, xout] where crossing k's g reaches 0 (g0 at xs, g1 at
// xout), from g re-integrated from ys
static double rxCrossRoot(rx_solving_options_ind *ind, int subj, int k, int neq,
                          double xs, const double *ys, double xout, double g0,
                          double g1, const rxTteInteg &integ) {
  std::vector<double> tmp(neq);
  rxCrossProbeVal p;
  auto f = [&](double t) {
    std::copy(ys, ys + neq, tmp.begin());
    integ(tmp.data(), xs, t);
    rxCrossProbe(ind, subj, t, tmp.data(), p);
    return p.g(k);
  };
  boost::uintmax_t maxIter = 100;
  boost::math::tools::eps_tolerance<double> tol(40);
  try {
    std::pair<double, double> r =
      boost::math::tools::toms748_solve(f, xs, xout, g0, g1, tol, maxIter);
    return 0.5 * (r.first + r.second);
  } catch (...) {
    // g is not continuous in t here: interpolate the end values
    return xs + (xout - xs) * g0 / (g0 - g1);
  }
}

// The candidate crossing in (xs, xout], confirmed on the re-integrated
// trajectory: *tA/*gA and *tB/*gB bracket it and yA is the state at *tA.  A
// candidate after xout is kept for a later interval; *used is set when the
// integrator was used.
static int rxCrossConfirm(rx_solving_options_ind *ind, int subj, int k, int neq,
                          rxCrossState *st, double xs, const double *ys, double xout,
                          double dir, double *tA, double *gA, double *tB, double *gB,
                          std::vector<double> &yA, const rxTteInteg &integ, int *used) {
  if (ISNA(st->cB) || st->cB > xout) return 0;
  double a = st->cA > xs ? st->cA : xs, b = st->cB;
  st->cA = st->cB = NA_REAL;
  if (!(b > a)) return 0;
  *used = 1;
  std::vector<double> yb(neq);
  rxCrossProbeVal p;
  std::copy(ys, ys + neq, yA.begin());
  double ga = st->gLast;
  if (a > xs) {
    integ(yA.data(), xs, a);
    rxCrossProbe(ind, subj, a, yA.data(), p);
    ga = p.g(k);
  }
  std::copy(yA.begin(), yA.end(), yb.begin());
  integ(yb.data(), a, b);
  rxCrossProbe(ind, subj, b, yb.data(), p);
  double gb = p.g(k);
  if (ISNAN(ga) || ISNAN(gb) || !rxCrossTransition(ga, gb, dir)) return 0;
  *tA = a;
  *gA = ga;
  *tB = b;
  *gB = gb;
  return 1;
}

// Crossing k at tau in (xs, xout]: dg/dt there, and the frozen states
static void rxCrossFound(rx_solving_options_ind *ind, int subj, int k, int neq,
                         rxCrossState *st, double xs, const double *ys, double xout,
                         double *yout, const rxTteInteg &integ) {
  std::vector<double> yStar(yout, yout + neq);
  if (st->tau < xout) {
    std::copy(ys, ys + neq, yStar.begin());
    integ(yStar.data(), xs, st->tau);
  }
  st->dot = rxCrossDot(ind, subj, k, neq, st->tau, yStar.data());
  if (!R_FINITE(st->dot) || st->dot == 0.0) st->dot = R_PosInf;
  rxCrossFreeze(st->m, neq, yStar.data(), yout);
}

// Call site k (g1 at xout) after the interval (xs, xout]: its first crossing
// there, one the solver was seen to step over or else one between the
// interval's ends.  Returns 1 when the integrator was used.
static int rxCrossLocate(rx_solving_options_ind *ind, int subj, int k, int neq,
                         rxCrossState *st, double xs, const double *ys, double xout,
                         double *yout, double g1, double dir, int m,
                         const rxTteInteg &integ) {
  int used = 0;
  double tA = xs, gA = st->gLast, tB = xout, gB = g1;
  std::vector<double> yA(ys, ys + neq);
  if (!rxCrossConfirm(ind, subj, k, neq, st, xs, ys, xout, dir, &tA, &gA, &tB, &gB,
                      yA, integ, &used)) {
    if (!rxCrossTransition(st->gLast, g1, dir)) return used;
    std::copy(ys, ys + neq, yA.begin());
  }
  st->crossed = 1;
  st->m = m;
  st->tau = (gB == 0.0 || !(tB > tA)) ? tB :
    rxCrossRoot(ind, subj, k, neq, tA, yA.data(), tB, gA, gB, integ);
  rxCrossFound(ind, subj, k, neq, st, xs, ys, xout, yout, integ);
  return 1;
}

// After the interval (xs, xout] is solved: locate the crossings in it.
// Returns 1 when the integrator was used or the state changed (it must
// restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xout, yout, p);
  int used = 0;
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL) continue;
    if (st->pending) {
      // crossed at xs by a dose: the frozen states take the values there
      rxCrossFreeze(st->m, neq, ys, yout);
      st->pending = 0;
      used = 1;
    }
    double g1 = p.g(k);
    if (st->crossed || ISNAN(g1)) continue;
    if (st->have &&
        rxCrossLocate(ind, subj, k, neq, st, xs, ys, xout, yout, g1, p.dir(k), p.m(k), integ)) {
      used = 1;
    }
    st->gLast = g1;
    st->have = 1;
    if (ISNA(st->cB)) {
      st->gRun = g1;
      st->tRun = xout;
    }
  }
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  return used;
}
