#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <cstdint>
#include <vector>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"
#include "crossState.h"

// Threshold crossings: crossing k is the k-th crossTime()/crossValue() call
// site of the model, crossTime(g, dir) the first time g reaches 0 (dir 1:
// rising, -1: falling, 0: either).  The record loop probes g at both ends of
// every solved interval and locates a crossing with toms748 on the
// re-integrated solution.

extern t_calc_lhs calc_lhs;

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

rxCrossState *rxCrossGet(int subj, int k) {
  size_t i = (size_t)subj * (size_t)_rxCrossN + (size_t)(k - 1);
  if (k < 1 || k > _rxCrossN || i >= _rxCrossSt.size()) return NULL;
  return &_rxCrossSt[i];
}

// Sized once per rxSolve() setup, before any thread solves a subject
extern "C" void rxCrossAlloc(int nSize) {
  if (_rxCrossN == 0) return;
  rxMemAssign(crossState, _rxCrossSt, (size_t)(nSize > 0 ? nSize : 0) * (size_t)_rxCrossN,
              rxCrossState());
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
void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t,
                         double *y, double *g, double *dir) {
  rx_solve *rx = getRxSolve2_();
  static thread_local std::vector<double> lhs;
  rxMemResize(fixed, lhs, rx->op->nlhs > 0 ? rx->op->nlhs : 1);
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

