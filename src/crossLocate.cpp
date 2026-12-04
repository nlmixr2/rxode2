#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <cstdint>
#include <algorithm>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"
#include "crossState.h"

// Threshold crossings: locating them after each solved interval of the record
// loop (see cross.cpp)

// g0 -> g1 crosses 0 in the direction dir
static inline bool rxCrossTransition(double g0, double g1, double dir) {
  bool up = g0 < 0.0 && g1 >= 0.0, down = g0 > 0.0 && g1 <= 0.0;
  if (dir > 0) return up;
  if (dir < 0) return down;
  return up || down;
}

// One probe of every call site: g (NA when missing; +/-Inf tells the side) and
// direction
struct rxCrossVals {
  std::vector<double> v;
  rxCrossVals() : v(2 * (size_t)rxCrossN()) {}
  void probe(rx_solving_options_ind *ind, int subj, double t, double *y) {
    rxCrossProbe(ind, subj, t, y, v.data(), v.data() + rxCrossN());
  }
  double g(int k) const {
    double x = v[k - 1];
    return ISNAN(x) ? NA_REAL : x;
  }
  double dir(int k) const { return v[rxCrossN() + k - 1]; }
};

// The call sites not crossed take g (at t) as their start; a missing value
// breaks the trajectory and the next one starts afresh
static void rxCrossBaseline(int subj, const rxCrossVals &p) {
  for (int k = 1; k <= rxCrossN(); k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed) continue;
    st->gLast = p.g(k);
    st->have = !ISNA(st->gLast);
  }
}

// At t (state y): a call site whose g is now across 0 from its start crosses
// at t (a dose moved it, or another crossing at t changed it, possibly in
// turn); then the others start from t.  The first probe of a subject only
// records g.
static void rxCrossAt(rx_solving_options_ind *ind, int subj, double t, double *y,
                      rxCrossVals &p) {
  for (int pass = 0; pass <= rxCrossN(); pass++) {
    p.probe(ind, subj, t, y);
    int any = 0;
    for (int k = 1; k <= rxCrossN(); k++) {
      rxCrossState *st = rxCrossGet(subj, k);
      if (st == NULL || st->crossed || !st->have || ISNA(p.g(k)) ||
          !rxCrossTransition(st->gLast, p.g(k), p.dir(k))) continue;
      st->crossed = 1;
      st->tau = t;
      any = 1;
    }
    if (!any) break;
  }
  rxCrossBaseline(subj, p);
}

// At the start of an interval (after any dose at xs)
void rxCrossStart(rx_solving_options_ind *ind, int subj, double xs, double *ys) {
  if (rxCrossN() == 0) return;
  rxCrossVals p;
  rxCrossAt(ind, subj, xs, ys, p);
}

// Time in (lo, hi] where crossing k's g reaches 0 (glo at lo, ghi at hi), from
// g re-integrated from (x0, y0): every re-integration starts at the interval
// start, so a delay() history stays whole
static double rxCrossRoot(rx_solving_options_ind *ind, int subj, int k, int neq,
                          double x0, const double *y0, double lo, double hi,
                          double glo, double ghi, const rxTteInteg &integ) {
  std::vector<double> tmp(neq);
  rxCrossVals p;
  auto f = [&](double t) {
    std::copy(y0, y0 + neq, tmp.begin());
    integ(tmp.data(), x0, t);
    p.probe(ind, subj, t, tmp.data());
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

// The crossing in (t0, xout] of each call site with a start (g at t0) and g1
// at xout (NA for none); returns the earliest.  *used is set when the
// integrator was used.
static double rxCrossFind(rx_solving_options_ind *ind, int subj, int neq,
                          double xs, const double *ys, double t0, double xout,
                          const rxCrossVals &p1, const rxTteInteg &integ,
                          std::vector<double> &tau, int *used) {
  double best = R_PosInf;
  rxMemAssign(fixed, tau, (size_t)rxCrossN(), NA_REAL);
  for (int j = 1; j <= rxCrossN(); j++) {
    rxCrossState *st = rxCrossGet(subj, j);
    double g1 = p1.g(j);
    if (st == NULL || st->crossed || !st->have || ISNA(g1) ||
        !rxCrossTransition(st->gLast, g1, p1.dir(j))) continue;
    double t = xout;
    if (g1 != 0.0 && xout > t0) {
      t = rxCrossRoot(ind, subj, j, neq, xs, ys, t0, xout, st->gLast, g1, integ);
      *used = 1;
    }
    tau[j - 1] = t;
    if (t < best) best = t;
  }
  return best;
}

// Mark the call sites crossing at the earliest time best (the same crossing
// written twice crosses at the same time); returns the last of them, where
// the others start again
static double rxCrossMark(int subj, const std::vector<double> &tau, double best) {
  double tol = 1e-9 * std::max(1.0, fabs(best)), last = best;
  for (int j = 1; j <= rxCrossN(); j++) {
    if (ISNA(tau[j - 1]) || tau[j - 1] > best + tol) continue;
    rxCrossState *st = rxCrossGet(subj, j);
    st->tau = tau[j - 1];
    st->crossed = 1;
    if (st->tau > last) last = st->tau;
  }
  return last;
}

// After the interval (xs, xout] is solved: locate its crossings in time
// order, each from the last, since one crossing may change the g of another.
// Returns 1 when the integrator was used (it must restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  int n = rxCrossN();
  if (n == 0) return 0;
  int used = 0;
  double t0 = xs;
  rxCrossVals p1, p0;
  std::vector<double> y0(neq), tau;
  for (int pass = 0; pass <= n; pass++) {
    p1.probe(ind, subj, xout, yout);
    double t = rxCrossFind(ind, subj, neq, xs, ys, t0, xout, p1, integ, tau, &used);
    if (!R_FINITE(t)) break;
    t = rxCrossMark(subj, tau, t);
    // the others start again at the crossing
    t0 = t;
    std::copy(ys, ys + neq, y0.begin());
    if (t > xs) {
      integ(y0.data(), xs, t);
      used = 1;
    }
    rxCrossAt(ind, subj, t, y0.data(), p0);
  }
  rxCrossBaseline(subj, p1);
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  return used;
}
