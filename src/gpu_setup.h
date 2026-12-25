// The GPU solve installed from R, and its slot and thread settings.
// Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_SETUP_H
#define RXODE2_GPU_SETUP_H

// R: install (or clear, with round NULL) the GPU solve of the next rxSolve()
//   round   external pointer to rxg_host_round() of the model's host library
//   timeline external pointer to its rxg_host_timeline(), or NULL: rounds only
//           (dims[RXG_D_NROW] sizes the timeline rows)
//   cl      OpenCL run of .rxGpuRun() or NULL (CPU backend)
//   dims    the layout (RXG_D_*; dims[RXG_D_NSUB] slots)
//   od, oi  integrator options
//   threads OpenMP team
// Solve setup (rxSolve_()) of a GPU method: 1 when R installed the GPU setup
// for this model just before (it then serves this solve and its ind_solve()
// re-solves); 0 otherwise -- a solve set up from C, as nlmixr2est's FOCEi
// does, or of another model -- and the method runs as its host counterpart.
extern "C" int rxGpuSolveClaim(const char *key) {
  int ok = rxGpuSolveCfg.on && rxGpuSolveCfg.armed && rxGpuSolveCfg.round != NULL &&
    key != NULL && rxGpuSolveCfg.key == key;
  rxGpuSolveCfg.armed = 0;
  if (!ok) rxGpuSolveCfg.on = 0;
  return ok;
}

// slots the installed GPU setup needs (op->cores covers them)
extern "C" int rxGpuSolveSlots(void) {
  return rxGpuSolveCfg.on ? rxGpuSolveCfg.dims[RXG_D_NSUB] : 0;
}

// a solve that must run on one thread (NA times, ...) advances its subjects
// on one thread too
extern "C" void rxGpuSolveOneThread(void) {
  rxGpuSolveCfg.threads = 1;
}

// is x an external pointer to a function?
static bool rxGpuIsFnPtr(SEXP x) {
  return TYPEOF(x) == EXTPTRSXP && R_ExternalPtrAddrFn(x) != NULL;
}

// the OpenCL run cl (NULL for the CPU backend); errors when it is not one
static rxGpuCl *rxGpuSolveSetCl(SEXP cl) {
  if (Rf_isNull(cl)) return NULL;
  if (TYPEOF(cl) != EXTPTRSXP || R_ExternalPtrTag(cl) != Rf_install("rxGpuCl") ||
      R_ExternalPtrAddr(cl) == NULL) {
    (Rf_errorcall)(R_NilValue, _("invalid OpenCL run"));
  }
  return (rxGpuCl *)R_ExternalPtrAddr(cl);
}

// check the arguments of _rxode2_rxGpuSolveSet() other than cl
static void rxGpuSolveSetCheck(SEXP round, SEXP dims, SEXP key, SEXP timeline) {
  if (!rxGpuIsFnPtr(round)) (Rf_errorcall)(R_NilValue, _("invalid host round"));
  if (Rf_length(dims) != RXG_D_N) (Rf_errorcall)(R_NilValue, _("invalid GPU layout"));
  if (TYPEOF(key) != STRSXP || Rf_length(key) != 1) (Rf_errorcall)(R_NilValue, _("invalid model key"));
  if (!Rf_isNull(timeline) &&
      (!rxGpuIsFnPtr(timeline) || INTEGER(dims)[RXG_D_NROW] < INTEGER(dims)[RXG_D_NSUB])) {
    (Rf_errorcall)(R_NilValue, _("invalid host timeline"));
  }
}

extern "C" SEXP _rxode2_rxGpuSolveSet(SEXP round, SEXP cl, SEXP dims, SEXP od,
                                      SEXP oi, SEXP threads, SEXP key,
                                      SEXP timeline) {
  if (Rf_isNull(round)) {
    rxGpuSolveFreeAll();
    rxGpuSolveCfg.round = NULL;
    rxGpuSolveCfg.cl = NULL;
    return R_NilValue;
  }
  rxGpuSolveSetCheck(round, dims, key, timeline);
  // nothing is installed until every argument checks out
  rxGpuSolveCfg.on = 0;
  rxGpuSolveCfg.armed = 0;
  rxGpuCl *g = rxGpuSolveSetCl(cl);
  rxGpuSolveCfg.round = (rxGpuHostRound_t)R_ExternalPtrAddrFn(round);
  rxGpuSolveCfg.timeline = Rf_isNull(timeline) ? NULL :
    (rxGpuHostTimeline_t)R_ExternalPtrAddrFn(timeline);
  rxGpuSolveCfg.cl = g;
  memcpy(rxGpuSolveCfg.dims, INTEGER(dims), sizeof(int)*RXG_D_N);
  rxMemAssign(fixed, rxGpuSolveCfg.od, REAL(od), REAL(od) + Rf_length(od));
  rxMemAssign(fixed, rxGpuSolveCfg.oi, INTEGER(oi), INTEGER(oi) + Rf_length(oi));
  rxGpuSolveCfg.threads = Rf_asInteger(threads);
  rxGpuSolveCfg.gen++;
  rxGpuSolveCfg.key = CHAR(STRING_ELT(key, 0));
  rxGpuSolveCfg.on = 1;
  rxGpuSolveCfg.armed = 1;
  return R_NilValue;
}

#endif // RXODE2_GPU_SETUP_H
