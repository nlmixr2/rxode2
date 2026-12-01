#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "rxomp.h"
#include <cmath>
#include <cstdint>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
#include "cross.h"

// Threshold crossings: crossing k is the k-th crossTime()/crossValue() call
// site of the model, crossTime(g, dir) the first time g reaches 0 (dir 1:
// rising, -1: falling, 0: either).  The record loop probes g at both ends of
// every solved interval and locates a crossing with toms748 on the
// re-integrated solution.

extern t_calc_lhs calc_lhs;

struct rxCrossState {
  double tau;    // crossing time (NA until crossed)
  double gLast;  // g at the last probe
  int crossed;
  int have;      // gLast holds a probe
};

// While probing, _rxCross() records each call site's g and direction instead
// of returning a value
static thread_local double *_rxCrossProbeG = NULL;
static thread_local double *_rxCrossProbeD = NULL;

static int _rxCrossN = 0;
static std::vector<rxCrossState> _rxCrossSt;

extern "C" int rxCrossN(void) {
  return _rxCrossN;
}

// Set by rxSolve() from rxModelVars()$flags["nCross"]
extern "C" void rxCrossSetN(int n) {
  // an R error out of a probe skips its cleanup
  _rxCrossProbeG = NULL;
  _rxCrossProbeD = NULL;
  _rxCrossN = n < 0 ? 0 : n;
  _rxCrossSt.clear();
}

static rxCrossState *rxCrossGet(int subj, int k) {
  size_t i = (size_t)subj * (size_t)_rxCrossN + (size_t)(k - 1);
  if (k < 1 || k > _rxCrossN || i >= _rxCrossSt.size()) return NULL;
  return &_rxCrossSt[i];
}

// Sized once per rxSolve() setup, before any thread solves a subject
extern "C" void rxCrossAlloc(int nSize) {
  if (_rxCrossN == 0) return;
  _rxCrossSt.assign((size_t)(nSize > 0 ? nSize : 0) * (size_t)_rxCrossN, rxCrossState());
}

void rxCrossSubjectInit(int subj) {
  if (_rxCrossN == 0) return;
  for (int k = 1; k <= _rxCrossN; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL) continue;
    st->tau = NA_REAL;
    st->gLast = NA_REAL;
    st->crossed = st->have = 0;
  }
}


// No in-model event is pushed while probing (see _rxPushDose())
extern "C" int rxCrossProbing(void) {
  return _rxCrossProbeG != NULL;
}

// The value at t, given the crossings located so far (also while probing, so
// one crossing may depend on another)
extern "C" double _rxCross(int cSub, double t, int what, int k, double g, double dir) {
  if (_rxCrossProbeG != NULL && k >= 1 && k <= _rxCrossN) {
    _rxCrossProbeG[k - 1] = g;
    _rxCrossProbeD[k - 1] = dir;
  }
  rxCrossState *st = rxCrossGet(cSub, k);
  if (st == NULL || !st->crossed || t < st->tau) return what == 0 ? NA_REAL : g;
  return what == 0 ? st->tau : 0.0;
}

// g and direction of every crossing at (t, y), from the model's lhs; NaN for a
// call site the lhs did not reach.  No in-model random draws (inLhs = 0).
static void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t,
                         double *y, double *g, double *dir) {
  rx_solve *rx = getRxSolve2_();
  static thread_local std::vector<double> lhs;
  lhs.resize(rx->op->nlhs > 0 ? rx->op->nlhs : 1);
  for (int k = 0; k < _rxCrossN; k++) {
    g[k] = R_NaN;
    dir[k] = 0.0;
  }
  // restores the state on any exit, a C++ exception from calc_lhs() included
  struct rxCrossProbeScope {
    rx_solving_options_ind *ind;
    int inLhs;
    rxCrossProbeScope(rx_solving_options_ind *i, double *g, double *dir)
      : ind(i), inLhs(i->inLhs) {
      ind->inLhs = 0;
      _rxCrossProbeG = g;
      _rxCrossProbeD = dir;
    }
    ~rxCrossProbeScope() {
      _rxCrossProbeG = NULL;
      _rxCrossProbeD = NULL;
      ind->inLhs = inLhs;
    }
  } scope(ind, g, dir);
  calc_lhs(subj, t, y, lhs.data());
}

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
  if (_rxCrossN == 0) return;
  std::vector<double> &gd = rxCrossScratch(2 * (size_t)_rxCrossN);
  double *g = gd.data(), *dir = g + _rxCrossN;
  rxCrossProbe(ind, subj, xs, ys, g, dir);
  for (int k = 1; k <= _rxCrossN; k++) {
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
  std::vector<double> tmp(neq), gd(2 * (size_t)_rxCrossN);
  auto f = [&](double t) {
    std::copy(ys, ys + neq, tmp.begin());
    integ(tmp.data(), xs, t);
    rxCrossProbe(ind, subj, t, tmp.data(), gd.data(), gd.data() + _rxCrossN);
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

// After the interval (xs, xout] is solved: locate the crossings in it.
// Returns 1 when the integrator was used (it must restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  if (_rxCrossN == 0) return 0;
  std::vector<double> gd(2 * (size_t)_rxCrossN);
  double *g = gd.data(), *dir = g + _rxCrossN;
  rxCrossProbe(ind, subj, xout, yout, g, dir);
  int used = 0;
  for (int k = 1; k <= _rxCrossN; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    double g1 = g[k - 1];
    if (st == NULL || st->crossed) continue;
    if (ISNAN(g1)) {
      st->have = 0;
      continue;
    }
    if (st->have && rxCrossTransition(st->gLast, g1, dir[k - 1])) {
      // located before it is marked crossed, so the probes see g before it
      if (g1 == 0.0 || !(xout > xs)) {
        st->tau = xout;
      } else {
        st->tau = rxCrossRoot(ind, subj, k, neq, xs, ys, xout, st->gLast, g1, integ);
        used = 1;
      }
      st->crossed = 1;
    }
    st->gLast = g1;
    st->have = 1;
  }
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  return used;
}
