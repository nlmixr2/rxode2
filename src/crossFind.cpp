#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <algorithm>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
#include "cross.h"
#include "crossModel.h"
#include "crossState.h"

// Threshold crossings: finding one call site's first crossing in a solved
// interval (see crossLocate.cpp)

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

// Time in (lo, hi] where crossing k's g reaches 0 (glo at lo, ghi at hi), from
// g re-integrated from (x0, y0): every re-integration starts at the interval
// start, so a delay() history stays whole
static double rxCrossRoot(rx_solving_options_ind *ind, int subj, int k, int neq,
                          double x0, const double *y0, double lo, double hi,
                          double glo, double ghi, const rxTteInteg &integ) {
  std::vector<double> tmp(neq);
  rxCrossProbeVal p;
  auto f = [&](double t) {
    std::copy(y0, y0 + neq, tmp.begin());
    integ(tmp.data(), x0, t);
    rxCrossProbe(ind, subj, t, tmp.data(), p);
    return p.g(k);
  };
  // bisect until both ends are finite (g may be +/-Inf, e.g. log(0))
  for (int i = 0; i < 200 && (!R_FINITE(glo) || !R_FINITE(ghi)); i++) {
    double mid = 0.5 * (lo + hi), gm = f(mid);
    if (ISNAN(gm)) break;
    if ((gm < 0.0) == (glo < 0.0)) {
      lo = mid;
      glo = gm;
    } else {
      hi = mid;
      ghi = gm;
    }
  }
  if (!R_FINITE(glo) || !R_FINITE(ghi)) return 0.5 * (lo + hi);
  boost::uintmax_t maxIter = 100;
  boost::math::tools::eps_tolerance<double> tol(40);
  try {
    std::pair<double, double> r =
      boost::math::tools::toms748_solve(f, lo, hi, glo, ghi, tol, maxIter);
    double t = 0.5 * (r.first + r.second);
    if (R_FINITE(t)) return t;
  } catch (...) {
  }
  // g is not continuous in t here: interpolate the end values
  return lo + (hi - lo) * glo / (glo - ghi);
}

// g of call site k at t on the trajectory re-integrated from (xs, ys)
static double rxCrossGAt(rx_solving_options_ind *ind, int subj, int k, int neq,
                         double xs, const double *ys, double t,
                         const rxTteInteg &integ) {
  std::vector<double> y(ys, ys + neq);
  if (t > xs) integ(y.data(), xs, t);
  rxCrossProbeVal p;
  rxCrossProbe(ind, subj, t, y.data(), p);
  return p.g(k);
}

// The earliest crossing the solver was seen to step over in (t0, xout] that
// the re-integrated trajectory confirms: *a/*ga and *b/*gb bracket it
static int rxCrossConfirm(rx_solving_options_ind *ind, int subj, int k, int neq,
                          const rxCrossState *st, double xs, const double *ys,
                          double t0, double xout, double dir, double *a, double *ga,
                          double *b, double *gb, const rxTteInteg &integ, int *used) {
  std::vector<std::pair<double, double> > c;
  // one that straddles xout is tried up to xout (and kept for after it)
  for (const std::pair<double, double> &x : st->cand) {
    if (x.second > t0 && x.first < xout) c.push_back(x);
  }
  std::sort(c.begin(), c.end(), [](const std::pair<double, double> &x,
                                   const std::pair<double, double> &y) {
    return x.second < y.second;
  });
  for (const std::pair<double, double> &x : c) {
    *a = x.first > t0 ? x.first : t0;
    *b = x.second < xout ? x.second : xout;
    *used = 1;
    *ga = *a > t0 ? rxCrossGAt(ind, subj, k, neq, xs, ys, *a, integ) : st->gLast;
    *gb = rxCrossGAt(ind, subj, k, neq, xs, ys, *b, integ);
    if (!ISNAN(*ga) && !ISNAN(*gb) && rxCrossTransition(*ga, *gb, dir)) return 1;
  }
  return 0;
}

// The first crossing in (t0, xout] of call site k, g at t0 its start and g1 at
// xout: one the solver was seen to step over, else one between the ends; NA
// for none.  *used is set when the integrator was used.
double rxCrossFindSite(rx_solving_options_ind *ind, int subj, int k, int neq,
                       const rxCrossState *st, double xs, const double *ys,
                       double t0, double xout, double g1, double dir,
                       const rxTteInteg &integ, int *used) {
  double a = t0, ga = st->gLast, b = xout, gb = g1;
  if (!rxCrossConfirm(ind, subj, k, neq, st, xs, ys, t0, xout, dir, &a, &ga, &b, &gb,
                      integ, used)) {
    if (ISNAN(g1) || !rxCrossTransition(st->gLast, g1, dir)) return NA_REAL;
    a = t0;
    ga = st->gLast;
    b = xout;
    gb = g1;
  }
  if (gb == 0.0 || !(b > a)) return b;
  *used = 1;
  return rxCrossRoot(ind, subj, k, neq, xs, ys, a, b, ga, gb, integ);
}

// Call site k crosses at tau in (xs, xout]: dg/dt there, and the frozen
// states of its group m in yout
void rxCrossCommit(rx_solving_options_ind *ind, int subj, int k, int neq,
                   rxCrossState *st, double tau, int m, double xs, const double *ys,
                   double xout, double *yout, const rxTteInteg &integ) {
  std::vector<double> yStar(yout, yout + neq);
  if (tau < xout) {
    std::copy(ys, ys + neq, yStar.begin());
    if (tau > xs) integ(yStar.data(), xs, tau);
  }
  st->tau = tau;
  st->crossed = 1;
  st->m = m;
  st->cand.clear();
  st->dot = rxCrossDot(ind, subj, k, neq, tau, yStar.data());
  if (!R_FINITE(st->dot) || st->dot == 0.0) st->dot = R_PosInf;
  if (rxCrossHasCopies(m)) st->yAt = yStar;
  rxCrossFreeze(m, neq, yStar.data(), yout);
}
