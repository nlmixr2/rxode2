#pragma once
// rx_globals: shared definition for rxData.cpp and rxSerialize.cpp
struct rx_globals {
  double *gLin;
  double *gLlikSave;
  double *gSolveLast2;
  double *gSolveLast;
  double *gSolveSave;
  double *gEsPendingJump;  // per-thread neq scratch: deferred non-dosed dtau jump
  int *gon;
  double *gIndSim;
  double *gSubjConst; // subject-level model values (#1726), the end of gsolve
  int *gSubjConstI;   // their int headers (RX_SC_IHEAD per thread), the end of gon
  double *gsolve;
  double **gInfusionRate;
  int    *gInfusionRateN;
  int     nInfusionRateThreads;
  double *gTlastS;
  double *gTfirstS;
  double *gCurDoseS;
  double *gall_times;
  double *gall_timesS;
  int *gix;
  double *gdv;
  double *glimit;
  int *gcens;
  double *gamt;
  double *gamtS;
  double *gii;
  double *glhs;
  double *gcov;
  double *ginits;
  double *gscale;
  double *gatol2;
  double *grtol2;
  double *gssAtol;
  double *gssRtol;
  double *gpars;
  double *gLinSave;
  double *gLinDummy;
  int *gevid;
  int *gBadDose;
  int *grc;
  int *gidose;
  int *ginfPair = NULL; /* per-record infusion pairing offsets, see ind->infPair */
  int *gpkSkip = NULL; /* per-record non-data-record flags, see ind->pkSkip */
  int *gdoseRow = NULL; /* per-record offset to an expanded record's dose row, see ind->doseRow */
  int *gaddlParent = NULL; /* per-record offset to an addl repeat's dose, see ind->addlParent */
  int *gpar_cov;
  int *gpar_covInterp;
  int *glhs_str;
  int *gParPos;
  int *gParPos2;
  int *gsvar;
  int *govar;
  int *gsiV;
  int *gsi;
  int *slvr_counter;
  int *dadt_counter;
  int *jac_counter;
  int *gSampleCov;
  double *gmtime;
  double *gmtime0;
  /* adjoint backward-work arena at the end of gsolve: gAdjWorkSlots slices of
     gAdjWorkPer doubles (rxAdjWorkPerThread(), src/rxAdjArena.h) */
  double *gAdjWork = NULL;
  int64_t gAdjWorkPer = 0;
  int gAdjWorkSlots = 0;
  double *gsigma = NULL;
  int nSigma = 0;
  double *gomega = NULL;
  int nOmega = 0;
  int *ordId = NULL;
  bool zeroTheta = false;
  bool zeroOmega = false;
  bool zeroSigma = false;
  int *gindLin = NULL;
  int *gdelayState = NULL; /* delay() history column -> ODE state index */
  int *gdelayCol = NULL;   /* ODE state index -> delay() history column (-1 if none) */
  /* 1 when state cmt-1 carries a modeled alag(); read by _rxPushDose() so a
     pushed steady-state dose expands the way the event table does
     (rxode2#1349).  Written once per solve before the parallel loop, and only
     read inside it.  This lives here rather than on rx_solve/rx_solving_options
     because those are sized into the serialization format and seen by
     downstream packages. */
  int *galagCmt = NULL;
  int galagCmtN = 0;
  int **pendingDoses = NULL;
  int *  nPendingDoses = NULL;
  int *  nAllocPendingDoses = NULL;
  int **ignoredDoses = NULL;
  int *  nIgnoredDoses = NULL;
  int *  nAllocIgnoredDoses = NULL;
  int    **extraDoseTimeIdx = NULL;
  double **extraDoseTime    = NULL;
  int    **extraDoseEvid    = NULL;
  double **extraDoseDose    = NULL;
  int     *extraDoseN       = NULL;
  int     *extraDoseAllocN  = NULL;
  int extraDoseCores = 0;
  double *timeThread = NULL;
  double *gatol2Thread = NULL;
  double *grtol2Thread = NULL;
  double *gssAtolThread = NULL;
  double *gssRtolThread = NULL;
  double *geta_pre = NULL;      // active pointer (NULL when deactivated)
  double *geta_pre_alloc = NULL; // actual allocated buffer (survives deactivate)
  int geta_pre_n = 0;            // capacity of geta_pre_alloc
  bool alloc=false;
  int64_t gall_times_n = 0; // actual allocation count of gall_times (representative, not expanded)
  int64_t gevid_dfN = 0; // gpar_cov/gpar_covInterp length in the gevid slab (event-table columns)
};
