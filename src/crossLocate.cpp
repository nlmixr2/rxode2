#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <cstdint>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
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

static std::vector<double> &rxCrossScratch(size_t n) {
  static thread_local std::vector<double> v;
  v.resize(n);
  return v;
}

// At the start of an interval (after any dose at xs): a dose that moved g
// across crosses at xs.  The first probe of a subject only records g.
void rxCrossStart(rx_solving_options_ind *ind, int subj, double xs, double *ys) {
  if (rxCrossN() == 0) return;
  std::vector<double> &gd = rxCrossScratch(2 * (size_t)rxCrossN());
  double *g = gd.data(), *dir = g + rxCrossN();
  rxCrossProbe(ind, subj, xs, ys, g, dir);
  for (int k = 1; k <= rxCrossN(); k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    double gk = g[k - 1];
    if (st == NULL || st->crossed) continue;
    if (ISNAN(gk)) {
      // a missing value breaks the trajectory: the next one starts afresh
      st->have = 0;
      continue;
    }
    if (st->have && rxCrossTransition(st->gLast, gk, dir[k - 1])) {
      st->crossed = 1;
      st->tau = xs;
    }
    st->gLast = gk;
    st->have = 1;
  }
}

// Time in (xs, xout] where crossing k's g reaches 0, from g re-integrated
// from ys
static double rxCrossRoot(rx_solving_options_ind *ind, int subj, int k, int neq,
                          double xs, const double *ys, double xout, double g0,
                          double g1, const rxTteInteg &integ) {
  std::vector<double> tmp(neq), gd(2 * (size_t)rxCrossN());
  auto f = [&](double t) {
    std::copy(ys, ys + neq, tmp.begin());
    integ(tmp.data(), xs, t);
    rxCrossProbe(ind, subj, t, tmp.data(), gd.data(), gd.data() + rxCrossN());
    return gd[k - 1];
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

// Call site k with g1 at xout after the interval (xs, xout]: located when g
// crossed since xs.  Returns 1 when the integrator was used.
static int rxCrossSite(rx_solving_options_ind *ind, int subj, int k, int neq,
                       rxCrossState *st, double xs, const double *ys, double xout,
                       double g1, double dir, const rxTteInteg &integ) {
  if (!st->have || !rxCrossTransition(st->gLast, g1, dir)) return 0;
  int used = 0;
  // located before it is marked crossed, so the probes see g before it
  if (g1 == 0.0 || !(xout > xs)) {
    st->tau = xout;
  } else {
    st->tau = rxCrossRoot(ind, subj, k, neq, xs, ys, xout, st->gLast, g1, integ);
    used = 1;
  }
  st->crossed = 1;
  return used;
}

// After the interval (xs, xout] is solved: locate the crossings in it.
// Returns 1 when the integrator was used (it must restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  int n = rxCrossN();
  if (n == 0) return 0;
  std::vector<double> gd(2 * (size_t)n);
  double *g = gd.data(), *dir = g + n;
  rxCrossProbe(ind, subj, xout, yout, g, dir);
  int used = 0;
  for (int k = 1; k <= n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL || st->crossed) continue;
    if (ISNAN(g[k - 1])) {
      // a missing value breaks the trajectory: the next one starts afresh
      st->have = 0;
      continue;
    }
    used |= rxCrossSite(ind, subj, k, neq, st, xs, ys, xout, g[k - 1], dir[k - 1], integ);
    st->gLast = g[k - 1];
    st->have = 1;
  }
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  return used;
}
