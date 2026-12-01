#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <cstdint>
#include <string>
#include <vector>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"
#include "crossModel.h"
#include "crossState.h"

// Threshold crossings: crossing k is the k-th crossTime()/crossValue() call
// site of the model, crossTime(g, dir) the first time g reaches 0 (dir 1:
// rising, -1: falling, 0: either).  The record loop probes g at both ends of
// every solved interval, and watches the model's own evaluations of g while
// it integrates, and locates a crossing with toms748 on the re-integrated
// solution.
//
// Sensitivities: rxS() gives a crossing model frozen copies of its ODE states
// (rx_crossW<m>_<state>, d/dt = 0) and passes m to crossTime(g, dir, m, gW).
// At the crossing the copies, and the sensitivities of the copies, take the
// values of their source states, so gW (g on the copies) differentiates to
// dg/dp at the crossing; crossDot() supplies dg/dt there.
//
// The model probed is the one the record loop solves (crossModel.cpp); its
// call sites are counted by the probes.

// While probing, _rxCross() records into this instead of returning a value
static thread_local rxCrossProbeVal *_rxCrossProbe = NULL;

static int _rxCrossN = 0;
static std::vector<std::vector<rxCrossState> > _rxCrossSt;

extern "C" int rxCrossN(void) {
  return _rxCrossN;
}


// Set by rxSolve() from rxModelVars()$flags["nCross"]
extern "C" void rxCrossSetN(int n) {
  // an R error out of a probe skips its cleanup
  _rxCrossProbe = NULL;
  _rxCrossN = n < 0 ? 0 : n;
  _rxCrossSt.clear();
  rxCrossModelReset();
}

// Sized once per rxSolve() setup, before any thread solves a subject; each
// subject's call sites are then only touched by the thread solving it
extern "C" void rxCrossAlloc(int nSize) {
  if (_rxCrossN == 0) return;
  rxMemAssign(crossState, _rxCrossSt, (size_t)(nSize > 0 ? nSize : 0),
              std::vector<rxCrossState>());
}

rxCrossState *rxCrossGet(int subj, int k) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return NULL;
  std::vector<rxCrossState> &v = _rxCrossSt[(size_t)subj];
  if (k < 1 || (size_t)k > v.size()) return NULL;
  return &v[(size_t)(k - 1)];
}

// The subject has at least n call sites
static void rxCrossEnsure(int subj, int n) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return;
  std::vector<rxCrossState> &v = _rxCrossSt[(size_t)subj];
  if (v.size() < (size_t)n) rxMemResize(crossState, v, (size_t)n);
}

void rxCrossSubjectInit(int subj) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return;
  _rxCrossSt[(size_t)subj].clear();
}

// While the record loop integrates a subject's interval, the model's own
// evaluations of g (in dydt()) are watched, so a crossing that goes back
// between two records is still found
static thread_local int _rxCrossWatchSubj = -1;

void rxCrossWatch(int subj) {
  _rxCrossWatchSubj = subj;
}

// A solver evaluation of g at t (in time order): the first crossing between
// two of them is a candidate
static inline void rxCrossSee(rxCrossState *st, double t, double g, double dir) {
  if (st->crossed || ISNAN(g) || ISNA(st->tRun)) return;
  if (t < st->tRun) {
    // the solver went back (a rejected step): continue from here, without a
    // candidate the rejected step gave
    if (!ISNA(st->cB) && t < st->cB) st->cA = st->cB = NA_REAL;
    st->gRun = g;
    st->tRun = t;
    return;
  }
  // an earlier candidate wins (one past the record may predate a dose there)
  if ((ISNA(st->cB) || t < st->cB) && rxCrossTransition(st->gRun, g, dir)) {
    st->cA = st->tRun;
    st->cB = t;
  }
  st->gRun = g;
  st->tRun = t;
}


// what & 15: 0 crossTime, 1 crossValue, 2 crossDot (dg/dt at the crossing),
// 3 crossBefore (1 until the crossing, then 0); what >> 4: frozen-state group
// No in-model event is pushed while probing (see _rxPushDose())
extern "C" int rxCrossProbing(void) {
  return _rxCrossProbe != NULL;
}

// The value at t, given the crossings located so far (also while probing, so
// one crossing may depend on another)
extern "C" double _rxCross(int cSub, double t, int what, int k, double g, double dir) {
  int w = what & 15;
  rxCrossState *st = rxCrossGet(cSub, k);
  if (_rxCrossProbe != NULL) {
    _rxCrossProbe->record(k, g, dir, what >> 4);
  } else if (st != NULL && cSub == _rxCrossWatchSubj) {
    rxCrossSee(st, t, g, dir);
  }
  bool after = st != NULL && st->crossed && t >= st->tau;
  switch (w) {
  case 0: return after ? st->tau : NA_REAL;
  case 1: return after ? 0.0 : g;
  case 2: return after ? st->dot : NA_REAL;
  default: return after ? 0.0 : 1.0;
  }
}

// Probe the model at (t, y) through its lhs; no in-model random draws
// (inLhs = 0).  The subject gets a state for every call site seen.
void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t,
                         double *y, rxCrossProbeVal &p) {
  const rxCrossModel &mod = *rxCrossCurrent();
  static thread_local std::vector<double> lhs;
  rxMemResize(fixed, lhs, mod.nlhs > 0 ? (size_t)mod.nlhs : 1);
  p.n = 0;
  p.v.clear();
  {
    // restores the state on any exit, a C++ exception from calc_lhs() included
    struct rxCrossProbeScope {
      rx_solving_options_ind *ind;
      int inLhs;
      rxCrossProbeScope(rx_solving_options_ind *i, rxCrossProbeVal *pv)
        : ind(i), inLhs(i->inLhs) {
        ind->inLhs = 0;
        _rxCrossProbe = pv;
      }
      ~rxCrossProbeScope() {
        _rxCrossProbe = NULL;
        ind->inLhs = inLhs;
      }
    } scope(ind, &p);
    mod.lhs(subj, t, y, lhs.data());
  }
  rxCrossEnsure(subj, p.n);
}

