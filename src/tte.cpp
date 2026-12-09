#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "rxomp.h"
#include <cmath>
#include <cstdint>
#include <algorithm>
#include <vector>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "tte.h"
#include "tteState.h"

// Per-solve tte() configuration, set by _rxode2_rxTteSetup() from R before a
// ui simulation and cleared after it, and the per-subject event state.
static std::vector<rxTteEndpoint> _rxTteEps;
static uint64_t _rxTteSeed = 0;
static std::vector<rxTteState> _rxTteSt;
static uint32_t _rxTteNsub = 0;

// A subject's records, which the simulation re-times and re-flags in place.
// The simulated studies of one subject share the data subject's arrays, so
// each simulated subject solves on its own working copy, restored from the
// untouched records kept at its first solve.  A subject owning its arrays
// (indOwnAlloc, freed by rxode2) is restored in place instead.  The copies
// outlive the solve (the output reads them) and are released by the next
// tte() configuration.
struct rxTteRecords {
  bool kept = false;
  std::vector<double> dv0, at0, dv, at;
  std::vector<int> evid0, evid;
};
static std::vector<rxTteRecords> _rxTteRec;

extern "C" int rxTteN(void) {
  return (int)_rxTteEps.size();
}

const rxTteEndpoint &rxTteEp(int k) { return _rxTteEps[k - 1]; }
int rxTteHIdx(int k) { return rxTteEp(k).hIdx; }
int rxTteIsInterval(int k) { return rxTteEp(k).interval; }
int rxTteDropout(int k) { return rxTteEp(k).dropout; }

rxTteState *rxTteGet(int subj, int k) {
  size_t i = (size_t)subj * _rxTteEps.size() + (size_t)(k - 1);
  if (k < 1 || k > rxTteN() || i >= _rxTteSt.size()) return NULL;
  return &_rxTteSt[i];
}

// splitmix64: a counter-based draw, so the k-th threshold of a subject is the
// same for any thread count and independent of the other random streams
static inline uint64_t rxTteMix(uint64_t z) {
  z += 0x9e3779b97f4a7c15ULL;
  z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
  z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
  return z ^ (z >> 31);
}

static inline double rxTteThreshold(int subj, int k, int count) {
  uint64_t z = rxTteMix(_rxTteSeed);
  z = rxTteMix(z ^ (uint64_t)(uint32_t)subj);
  z = rxTteMix(z ^ ((uint64_t)(uint32_t)k << 32));
  z = rxTteMix(z ^ (uint64_t)(uint32_t)count);
  // uniform on (0, 1)
  double u = ((double)(z >> 11) + 0.5) * (1.0 / 9007199254740992.0);
  return -std::log(u);
}

// The subject count is fixed for the whole solve, so this resizes once
static void rxTteAlloc(rx_solve *rx) {
  uint32_t n = rx->nsub * rx->nsim;
  if (n == 0) n = rx->nsub;
  if (_rxTteNsub == n && _rxTteSt.size() == (size_t)n * _rxTteEps.size()) return;
  _rxTteSt.assign((size_t)n * _rxTteEps.size(), rxTteState());
  rxMemAssign(tteRecords, _rxTteRec, n, rxTteRecords());
  _rxTteNsub = n;
}

// Point the subject at its own copy of the records (a re-solve restarts
// from the originals)
static void rxTteOwnRecords(rx_solving_options_ind *ind, int subj) {
  if (subj < 0 || (size_t)subj >= _rxTteRec.size()) return;
  rxTteRecords &r = _rxTteRec[subj];
  int n = ind->n_all_times;
  if (!r.kept) {
    rxMemAssign(tteRecords, r.dv0, ind->dv, ind->dv + n);
    rxMemAssign(tteRecords, r.at0, ind->all_times, ind->all_times + n);
    rxMemAssign(tteRecords, r.evid0, ind->evid, ind->evid + n);
    r.kept = true;
  }
  r.dv = r.dv0;
  ind->dv = r.dv.data();
  if (ind->indOwnAlloc) {
    std::copy(r.at0.begin(), r.at0.end(), ind->all_times);
    std::copy(r.evid0.begin(), r.evid0.end(), ind->evid);
    return;
  }
  r.at = r.at0;
  r.evid = r.evid0;
  // getEvidP1() reads one guard element past the last record
  r.evid.push_back(0);
  ind->all_times = r.at.data();
  ind->evid = r.evid.data();
}

static void rxTteReset(rxTteState *st, int subj, int k) {
  st->start = st->end = NA_REAL;
  st->hStart = st->h0 = 0.0;
  st->e = rxTteThreshold(subj, k, 0);
  st->started = st->done = 0;
  st->evT.clear();
  st->evH.clear();
}

// Widen an endpoint's observation window to cover record r
static void rxTteWindowRecord(rx_solving_options_ind *ind, int subj, int r) {
  int k;
  int role = rxTteRoleAt(ind, r, &k);
  rxTteState *st = role == 0 ? NULL : rxTteGet(subj, k);
  if (st == NULL || role == RXTTE_EVENT || role == RXTTE_USED ||
      role == RXTTE_DATA) return;
  double t = ind->all_times[r];
  if (role == RXTTE_START || role == RXTTE_ORIGIN) {
    if (ISNA(st->start) || t < st->start) st->start = t;
  } else if (ISNA(st->end) || t > st->end) {
    st->end = t;
  }
}

// Before the subject is initialized (and its records sorted): its own copy
// of the records, restored to the originals
void rxTteSubjectRecords(rx_solving_options_ind *ind, int subj) {
  if (_rxTteEps.empty()) return;
  rx_solve *rx = getRxSolve2_();
#pragma omp critical(rxTteAllocCrit)
  rxTteAlloc(rx);
  rxTteOwnRecords(ind, subj);
}

void rxTteSubjectInit(rx_solving_options_ind *ind, int subj) {
  if (_rxTteEps.empty()) return;
  rx_solve *rx = getRxSolve2_();
#pragma omp critical(rxTteAllocCrit)
  rxTteAlloc(rx);
  for (int k = 1; k <= rxTteN(); k++) {
    rxTteState *st = rxTteGet(subj, k);
    if (st != NULL) rxTteReset(st, subj, k);
  }
  for (int r = 0; r < ind->n_all_times; r++) rxTteWindowRecord(ind, subj, r);
}

// Record an event; returns 1 when the endpoint has reached maxEventNumber
int rxTteRecord(int subj, int k, double tStar, double hStar) {
  rxTteState *st = rxTteGet(subj, k);
  if (st == NULL) return 1;
  st->evT.push_back(tStar);
  st->evH.push_back(hStar);
  st->h0 = hStar;
  int count = (int)st->evT.size();
  st->e = rxTteThreshold(subj, k, count);
  st->done = (double)count >= rxTteEp(k).maxEvent;
  return st->done;
}

void rxTteSetDone(int subj, int k) {
  rxTteState *st = rxTteGet(subj, k);
  if (st != NULL) st->done = 1;
}

// Unused event slots, slots holding interval-censored events, the endpoint's
// own (covariate) records and origin=TRUE window starts are not output rows
void rxTteSubjectFinish(rx_solving_options_ind *ind) {
  for (int r = 0; r < ind->n_all_times; r++) {
    int k;
    int role = rxTteRoleAt(ind, r, &k);
    if (role == RXTTE_FREE || role == RXTTE_USED || role == RXTTE_DATA ||
        role == RXTTE_ORIGIN) ind->evid[r] = 9;
  }
}

// The cumulative hazards never reach a steady state: an infinite ssAtol
// counts them as converged
extern "C" void rxTteSsAtol(double *ssAtol, int neq) {
  for (const rxTteEndpoint &ep : _rxTteEps) {
    if (ep.hIdx >= 0 && ep.hIdx < neq) ssAtol[ep.hIdx] = R_PosInf;
  }
}

// Set (or with NULL clear) the tte() configuration for the next solve
extern "C" void rxSetNaCovNoValue(int on);

extern "C" SEXP _rxode2_rxTteSetup(SEXP cfg) {
  _rxTteEps.clear();
  _rxTteSt.clear();
  _rxTteNsub = 0;
  if (!Rf_isNull(cfg)) _rxTteRec.clear();
  // the added tte() records carry no covariates
  rxSetNaCovNoValue(!Rf_isNull(cfg));
  if (Rf_isNull(cfg)) return R_NilValue;
  int n = Rf_length(VECTOR_ELT(cfg, 0));
  _rxTteEps.resize(n);
  for (int i = 0; i < n; i++) {
    _rxTteEps[i].hIdx = INTEGER(VECTOR_ELT(cfg, 0))[i];
    _rxTteEps[i].maxEvent = REAL(VECTOR_ELT(cfg, 1))[i];
    _rxTteEps[i].interval = INTEGER(VECTOR_ELT(cfg, 2))[i];
    _rxTteEps[i].dropout = INTEGER(VECTOR_ELT(cfg, 3))[i];
  }
  _rxTteSeed = (uint64_t)(uint32_t)INTEGER(VECTOR_ELT(cfg, 4))[0];
  return R_NilValue;
}
