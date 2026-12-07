// Threshold crossings: per-subject crossing state and probing, shared by
// cross.cpp (store, probing, the model helper) and crossLocate.cpp (locating
// crossings).  Internal to rxode2.
#ifndef __RXODE2_CROSS_STATE_H__
#define __RXODE2_CROSS_STATE_H__

#include <utility>
#include <vector>
#include "../inst/include/rxMemAlloc.h"
#include "tte.h"

struct rxCrossState {
  double tau = NA_REAL;    // crossing time (NA until crossed)
  double gLast = NA_REAL;  // g at the last probe
  double dot = NA_REAL;    // dg/dt at the crossing (Inf: the time is fixed)
  int crossed = 0;
  int have = 0;            // gLast holds a probe
  int m = 0;               // frozen-state group of the call site (0: none)
  std::vector<double> yAt; // the state at the crossing, the frozen states' source
  double gRun = NA_REAL;   // the last g the solver was seen to evaluate, at tRun
  double tRun = NA_REAL;
  // crossings the solver was seen to step over: g before one at .first and
  // after it at .second (trial steps give false ones; each is confirmed)
  std::vector<std::pair<double, double> > cand;
  // forget the candidates up to t
  void dropUpTo(double t) {
    size_t j = 0;
    for (size_t i = 0; i < cand.size(); i++) {
      if (cand[i].second > t) cand[j++] = cand[i];
    }
    rxMemResize(fixed, cand, j);
  }
};

// One probe of the model: g, direction and frozen-state group of each call
// site (g is NaN for a call site the lhs did not reach)
struct rxCrossProbeVal {
  std::vector<double> v;
  int n = 0;
  double g(int k) const { return k <= n ? v[3 * (size_t)(k - 1)] : R_NaN; }
  double dir(int k) const { return k <= n ? v[3 * (size_t)(k - 1) + 1] : 0.0; }
  int m(int k) const { return k <= n ? (int)v[3 * (size_t)(k - 1) + 2] : 0; }
  void record(int k, double gk, double dirk, int mk) {
    if (k < 1) return;
    if (k > n) {
      rxMemResize(fixed, v, 3 * (size_t)k, 0.0);
      for (int j = n; j < k - 1; j++) v[3 * (size_t)j] = R_NaN;
      n = k;
    }
    v[3 * (size_t)(k - 1)] = gk;
    v[3 * (size_t)(k - 1) + 1] = dirk;
    v[3 * (size_t)(k - 1) + 2] = (double)mk;
  }
};

// g0 -> g1 crosses 0 in the direction dir
static inline bool rxCrossTransition(double g0, double g1, double dir) {
  bool up = g0 < 0.0 && g1 >= 0.0, down = g0 > 0.0 && g1 <= 0.0;
  if (dir > 0) return up;
  if (dir < 0) return down;
  return up || down;
}

rxCrossState *rxCrossGet(int subj, int k);
void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t, double *y,
                  rxCrossProbeVal &p);

double rxCrossFindSite(rx_solving_options_ind *ind, int subj, int k, int neq,
                       const rxCrossState *st, double xs, const double *ys,
                       double t0, double xout, double g1, double dir,
                       const rxTteInteg &integ, int *used);
void rxCrossCommit(rx_solving_options_ind *ind, int subj, int k, int neq,
                   rxCrossState *st, double tau, int m, double xs, const double *ys,
                   double xout, double *yout, const rxTteInteg &integ);

#endif
