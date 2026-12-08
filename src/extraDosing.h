#ifndef __EXTRA_DOSING_H__
#define __EXTRA_DOSING_H__
#include "../inst/include/rxMemAlloc.h"

static inline void freeExtraDosing() {
  int i = 0;

  if (_globals.pendingDoses != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.pendingDoses[i] != NULL) {
        free(_globals.pendingDoses[i]);
        _globals.pendingDoses[i] = NULL;
      }
    }
    free(_globals.pendingDoses);
    _globals.pendingDoses=NULL;
  }

  if (_globals.ignoredDoses != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.ignoredDoses[i] != NULL){
        free(_globals.ignoredDoses[i]);
        _globals.ignoredDoses[i] = NULL;
      }
    }
    free(_globals.ignoredDoses);
    _globals.ignoredDoses=NULL;
  }

  if (_globals.extraDoseTimeIdx != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.extraDoseTimeIdx[i] != NULL){
        free(_globals.extraDoseTimeIdx[i]);
        _globals.extraDoseTimeIdx[i] = NULL;
      }
    }
    free(_globals.extraDoseTimeIdx);
    _globals.extraDoseTimeIdx=NULL;
  }

  if (_globals.extraDoseTime != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.extraDoseTime[i] != NULL) {
        free(_globals.extraDoseTime[i]);
        _globals.extraDoseTime[i] = NULL;
      }
    }
    free(_globals.extraDoseTime);
    _globals.extraDoseTime=NULL;
  }

  if (_globals.extraDoseEvid != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.extraDoseEvid[i] != NULL) {
        free(_globals.extraDoseEvid[i]);
        _globals.extraDoseEvid[i] = NULL;
      }
    }
    free(_globals.extraDoseEvid);
    _globals.extraDoseEvid=NULL;
  }

  if (_globals.extraDoseDose != NULL) {
    for (i = 0; i < _globals.extraDoseCores; i++) {
      if (_globals.extraDoseDose[i] != NULL) {
        free(_globals.extraDoseDose[i]);
        _globals.extraDoseDose[i] = NULL;
      }
    }
    free(_globals.extraDoseDose);
    _globals.extraDoseDose=NULL;
  }

  if (_globals.extraDoseN != NULL) {
    free(_globals.extraDoseN);
  }
  _globals.extraDoseN = NULL;

  if (_globals.extraDoseAllocN != NULL) {
    free(_globals.extraDoseAllocN);
  }
  _globals.extraDoseAllocN = NULL;

  if (_globals.nPendingDoses != NULL) {
    free(_globals.nPendingDoses);
  }
  _globals.nPendingDoses = NULL;

  if (_globals.nAllocPendingDoses != NULL) {
    free(_globals.nAllocPendingDoses);
  }
  _globals.nAllocPendingDoses = NULL;

  if (_globals.nIgnoredDoses != NULL) {
    free(_globals.nIgnoredDoses);
  }
  _globals.nIgnoredDoses = NULL;

  if (_globals.nAllocIgnoredDoses != NULL) {
    free(_globals.nAllocIgnoredDoses);
  }
  _globals.nAllocIgnoredDoses = NULL;

  _globals.extraDoseCores = 0;
}

// An allocation of the extra-dose tables, or stop: rxSolveFree() releases
// what was already assigned to _globals.
static inline void *rxExtraDoseOrStop(void *p) {
  if (p == NULL) {
    rxSolveFree();
    stop(_("ran out of memory"));
  }
  return p;
}

static inline void allocExtraDosing(int ncores) {

  freeExtraDosing();

  size_t nI = (size_t)ncores * sizeof(int);
  _globals.extraDoseN = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));
  _globals.extraDoseAllocN = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));
  _globals.nPendingDoses = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));
  _globals.nAllocPendingDoses = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));
  _globals.nIgnoredDoses = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));
  _globals.nAllocIgnoredDoses = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, nI));

  // per-core tables, NULL-terminated
  size_t nT = (size_t)ncores + 1;
  _globals.pendingDoses = (int**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(int*)));
  _globals.ignoredDoses = (int**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(int*)));
  _globals.extraDoseTimeIdx = (int**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(int*)));
  _globals.extraDoseEvid = (int**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(int*)));
  _globals.extraDoseTime = (double**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(double*)));
  _globals.extraDoseDose = (double**)rxExtraDoseOrStop(rxMemCalloc(extraDosing, nT, sizeof(double*)));

  // the tables start NULL and count every slot, so a failed allocation below
  // leaves freeExtraDosing() everything allocated so far
  _globals.extraDoseCores = ncores;
  size_t eI = EVID_EXTRA_SIZE * sizeof(int), eD = EVID_EXTRA_SIZE * sizeof(double);
  for (int i = 0; i < ncores; i++) {
    _globals.pendingDoses[i] = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eI));
    _globals.nPendingDoses[i] = 0;
    _globals.nAllocPendingDoses[i] = EVID_EXTRA_SIZE;

    _globals.ignoredDoses[i] = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eI));
    _globals.nIgnoredDoses[i] = 0;
    _globals.nAllocIgnoredDoses[i] = EVID_EXTRA_SIZE;

    _globals.extraDoseTimeIdx[i] = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eI));
    _globals.extraDoseEvid[i] = (int*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eI));
    _globals.extraDoseTime[i] = (double*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eD));
    _globals.extraDoseDose[i] = (double*)rxExtraDoseOrStop(rxMemMalloc(extraDosing, eD));
    _globals.extraDoseAllocN[i] = EVID_EXTRA_SIZE;
    _globals.extraDoseN[i] = 0;
  }
  _globals.pendingDoses[ncores]     = NULL;
  _globals.ignoredDoses[ncores]     = NULL;
  _globals.extraDoseTimeIdx[ncores] = NULL;
  _globals.extraDoseEvid[ncores]    = NULL;
  _globals.extraDoseTime[ncores]    = NULL;
  _globals.extraDoseDose[ncores]    = NULL;
  _globals.extraDoseCores            = ncores;
}

static inline void resetExtraDosing() {
  for (int i = 0; i < _globals.extraDoseCores; i++) {
    _globals.nPendingDoses[i] = 0;
    _globals.nIgnoredDoses[i] = 0;
    _globals.extraDoseN[i] = 0;
  }
}

// Grow the pools to cover `ncores` solving threads.  These are indexed by
// `_rxTid()`, which is bounded by op->cores, but they are first sized at load
// from omp_get_max_threads().  omp_get_max_threads() honors OMP_NUM_THREADS,
// so an environment that sets it below the cores a solve asks for -- CRAN
// check machines set OMP_NUM_THREADS=2, and `rxSolve(cores=)` overrides it via
// the num_threads clause -- left every thread past the first two writing off
// the end of the arrays (`ind->extraDoseN[0] = 0` in iniSubject), corrupting
// the heap.  Called from solve setup, before any pointer into these is handed
// to a subject, so reallocating here is safe.
static inline void ensureExtraDosing(int ncores) {
  if (ncores <= _globals.extraDoseCores &&
      _globals.extraDoseN != NULL) return;
  allocExtraDosing(ncores);
}

#endif
