#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "rxomp.h"
#include "../inst/include/rxTls.h"
#include "rxode2lincmtLink.h"
#include <atomic>
#include <mutex>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <string>
#include <vector>
#include <algorithm>
#include <new>
#include <exception>
#include <stdarg.h>
#include "strncmp.h"
#include "timsort.h"
#include "../inst/include/rxode2.h"
#include "rx2api.h"
#include "../inst/include/rxode2dataErr.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"
#include "../inst/include/rxode2EventTranslate.h"
#include "../inst/include/rxMemAlloc.h"
#include "linCmtDiffConstant.h"
#include "linCmtSensType.h"
#include "linCmtAdj.h"

#define SORT gfx::timsort

#define isSameTimeOp(xout, xp) (op->stiff == 0 ? isSameTimeDop(xout, xp) : isSameTime(xout, xp))

// dop853 is same time
#include "rxProtect.h"
#include "../inst/include/rxMemAlloc.h"
#include "rxSolveClock.h"
#include "rxSbufFormat.h"

extern "C" uint32_t getRxSeed1(int ncores);
extern "C" void setSeedEng1(uint32_t seed);
extern "C" void setRxSeedFinal(uint32_t seed);

extern "C" {
#include "dop853.h"
#include "common.h"
#include "solveWarn.h"
#include "solveDiag.h"
#include "lsoda.h"
#include "rxode2_df.h"
}
#include "par_solve.h"
#include "ode_nonautonomous.h"
#include "tte.h"
#include "cross.h"
#include "crossModel.h"
#include "cvode_solver.h"
#include "ssAnderson.h"
#include "rxStepRec.h"
#define max2( a , b )  ( (a) > (b) ? (a) : (b) )
// How much of ind->solve a failed subject may wipe.  A model that pushes its
// own doses grows ind->n_all_times during the solve (_rxPushDose()), while
// ind->solve holds what was allocated for it: solveAllocN events when the
// subject owns its arrays, and exactly the events it was carved for when it
// shares the gsolve arena.  Wiping n_all_times events writes past both once a
// push has grown it (nlmixr2/rxode2#3213), so stop at what is there.
static inline int rxBadSolveWipeN(rx_solving_options_ind *ind,
                                  rx_solving_options *op) {
  int64_t n = (int64_t)rxEffNeq(ind, op) * ind->n_all_times;
  int64_t cap = ind->indOwnAlloc ? (int64_t)op->neq * ind->solveAllocN :
    (ind->n_all_times_orig > 0 ? (int64_t)op->neq * ind->n_all_times_orig : n);
  return (int)(n > cap ? cap : n);
}

// A failed subject's diagnostics are captured before its states are wiped;
// `yFail` is the state after the failed step when the caller has it, else NULL.
#define badSolveExit(i) badSolveExitY(i, NULL)
#define badSolveExitY(i, yFail) rxSolveDiagCaptureInd(ind, op, i, yFail); \
  for (int j = rxBadSolveWipeN(ind, op); j--;){ \
    ind->solve[j] = NA_REAL;                                           \
  }                                                                     \
  _Pragma("omp atomic write")                                           \
  op->badSolve = 1;                                                     \
  i = ind->n_all_times-1; // Get out of here!
// Yay easy parallel support
// For Mac, see: http://thecoatlessprofessor.com/programming/openmp-in-r-on-os-x/ (as far as I can tell)
// and https://github.com/Rdatatable/data.table/wiki/Installation#openmp-enabled-compiler-for-mac
// It may have arrived, though I'm not sure...
// According to http://dirk.eddelbuettel.com/papers/rcpp_parallel_talk_jan2015.pdf
// OpenMP is excellent for parallelizing existing loops where the iterations are independent;
// OpenMP is used by part of the R core, therefore support will come for all platforms at some time in the future.
// Since these are independent, we will just use Open MP.

#define _(String) (String)
int _isRstudio = 0;

#include "rxData.h"

extern "C" void setRstudioPrint(int rstudio);
#include "rxPrintfFormat.h"
extern "C" void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);

// Pre-generated eta batch draw (defined in rxthreefry.cpp)
extern "C" void rxPreGenEta(rx_solve *rx, int ncores);
extern "C" void rxEtaPreDeactivate(void);
extern "C" void ensureExtraDosingC(int ncores);

extern "C" SEXP _rxHasOpenMp(){
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(LGLSXP,1));
#ifdef _OPENMP
  INTEGER(ret)[0] = 1;
#else
  INTEGER(ret)[0] = 0;
#endif
  // UNPROTECT
  return ret;
}

rx_solve rx_global;

// -- Per-thread LSODA context pool --------------------------------------------
// Eliminates one malloc/free pair of the large alloc_mem block per subject.
// Pattern mirrors the __linCmtA / __linCmtB pool in linCmt.cpp.
struct lsoda_pool_t {
  struct lsoda_context_t ctx;          // context (holds common ptr, function, etc.)
  struct lsoda_opt_t     opt;          // persistent opt storage ctx->opt points here
  int                    allocated_neq; // neq used for alloc_mem; 0 = not prepared yet
};

// Heap-allocated and never destroyed: R does not unload the DLL at exit, so a
// static vector's destructor would drop the slot pointers before
// freeLsodaCtxPool() runs, turning still-reachable memory into a leak.
static std::vector<lsoda_pool_t> &__lsodaCtxPool = *new std::vector<lsoda_pool_t>();

extern "C" void ensureLsodaCtxPool(int nCores) {
  if ((int)__lsodaCtxPool.size() < nCores) {
    __lsodaCtxPool.resize(nCores); // value-initializes new slots (all zero)
  }
}

extern "C" void freeLsodaCtxPool() {
  for (int i = 0; i < (int)__lsodaCtxPool.size(); i++) {
    lsoda_pool_t &p = __lsodaCtxPool[i];
    if (p.allocated_neq > 0 && p.ctx.common != NULL) {
      if (p.ctx.error) {
        free(p.ctx.error);
        p.ctx.error = NULL;
      }
      lsoda_free(&p.ctx);
      p.ctx.common = NULL;
    }
    p.allocated_neq = 0;
  }
  __lsodaCtxPool.clear();
}
// -----------------------------------------------------------------------------

// -- Errors found inside the per-subject parallel loops -----------------------
// Rf_error() longjmps; on an OpenMP worker thread that jumps onto the main
// thread's stack and crashes R, and a C++ exception that leaves an OpenMP
// region ends in std::terminate().  So code that runs inside the loops never
// raises: it records the message here with rxParErrSet() (the first one wins),
// marks the solve bad with op->badSolve, and returns.  par_solve() and
// ind_solve() raise it with rxParErrRaise() on the main thread once the loop
// is over -- the same text, and the same cleanup, as the in-loop error had.
#define RXPE_NILCALL 1   // raise with Rf_errorcall(R_NilValue, ...), not Rf_error()
#define RXPE_FREE    2   // rxSolveFreeC() first
#define RXPE_LEN     512
static char rxParErrMsg[RXPE_LEN];
static int rxParErrFlags = -1;   // -1: nothing recorded

extern "C" void rxParErrSet(int flags, const char *fmt, ...) R_PRINTF_FORMAT(2, 3);
extern "C" void rxParErrSet(int flags, const char *fmt, ...) {
#ifdef _OPENMP
#pragma omp critical(rxParErr)
#endif
  {
    if (rxParErrFlags < 0) {
      va_list args;
      va_start(args, fmt);
      vsnprintf(rxParErrMsg, RXPE_LEN, fmt, args);
      va_end(args);
      rxParErrFlags = flags;
    }
  }
  int bad = 1;
#pragma omp atomic write
  op_global.badSolve = bad;
}

// rxode2lincmt's solve-error recorder (.rxode2ptrs() element
// "rxode2LinCmtSolveErr", found by name): any thread, raised after the loop.
extern "C" void rxode2LinCmtSolveErr(const char *msg) {
  rxParErrSet(RXPE_FREE, "%s", msg);
}

// Called from a catch (...) in a loop: records what was thrown.
extern "C" void rxParCatch(void) {
  try {
    throw;
  } catch (const std::bad_alloc &) {
    rxParErrSet(RXPE_FREE, "%s", "not enough memory while solving (std::bad_alloc)");
  } catch (const std::exception &e) {
    rxParErrSet(RXPE_FREE, "the solver stopped with a C++ exception: %s", e.what());
  } catch (...) {
    rxParErrSet(RXPE_FREE, "%s", "the solver stopped with an unknown C++ exception");
  }
}

// Forget a message nobody raised (a caller that does its own loop).
extern "C" void rxParErrClear(void) {
  rxParErrFlags = -1;
}

// Main thread, outside the loops.
extern "C" void rxParErrRaise(void) {
  if (rxParErrFlags < 0) return;
  int flags = rxParErrFlags;
  char msg[RXPE_LEN];
  memcpy(msg, rxParErrMsg, RXPE_LEN);
  rxParErrFlags = -1;
  freeLsodaCtxPool();
  if (flags & RXPE_FREE) rxSolveFreeC();
  if (flags & RXPE_NILCALL) (Rf_errorcall)(R_NilValue, "%s", msg);
  (Rf_error)("%s", msg);
}
// Outside every parallel region only (a caller's own loop raises after it ends).
static inline void rxParErrRaiseSerial(void) {
  if (!omp_in_parallel()) rxParErrRaise();
}
// A subject that stopped with a recorded error: its output is NA and it is
// marked failed, so a caller that does not raise the error itself (a parallel
// ind_solve() driver) still sees the failure.  ind->solve and ind->rc are the
// subject's own, set at solve setup.
static inline void rxParSubjectFailed(rx_solving_options_ind *ind, rx_solving_options *op) {
  if (ind->solve != NULL) {
    for (int j = rxEffNeq(ind, op) * (ind->n_all_times); j--;) ind->solve[j] = NA_REAL;
  }
  if (ind->rc != NULL) ind->rc[0] = -2019;
  int bad = 1;
#pragma omp atomic write
  op->badSolve = bad;
}
// Test hook (rxTestParFail): 1 = every lsoda_prepare() fails, 2 = it throws a
// std::bad_alloc, 3 = it calls the recorder _rxTestSolveErrHook() bound and the
// solve goes on, 4 = every subject in RX_PAR_SUBJECT() throws a std::bad_alloc,
// 5 = as 4, and a GPU timeline launch fails too.
static int rxTestParFailMode = 0;
extern "C" SEXP _rxTestParFail(SEXP modeS) {
  rxTestParFailMode = Rf_asInteger(modeS);
  return R_NilValue;
}
static inline void rxParTestThrow(void) {
  if (rxTestParFailMode == 4 || rxTestParFailMode == 5) throw std::bad_alloc();
}
// Subject `id` of a loop: nothing it throws may leave the OpenMP region.
#define RX_PAR_SUBJECT(rx_, op_, id_, ...)                       \
  try {                                                          \
    rxParTestThrow();                                            \
    __VA_ARGS__                                                  \
  } catch (...) {                                                \
    rxParCatch();                                                \
    rxParSubjectFailed(&((rx_)->subjects[(id_)]), (op_));        \
  }
// -----------------------------------------------------------------------------

// -- Per-thread Fortran LSODA rwork/iwork pool --------------------------------
// Eliminates false-sharing on the global rwork/iwork arrays when par_lsoda runs
// in parallel.  Each thread gets its own pre-allocated work arrays sized once
// at setup time (22 + neq*max(16,neq+9) + 1 doubles; 20 + neq + 1 ints).
struct rwork_pool_t {
  double      *rworkp = NULL;  // real work array
  int         *iworkp = NULL;  // integer work array
  unsigned int rworki = 0;  // current capacity (element count)
  unsigned int iworki = 0;
};

// Never destroyed, for the same reason as __lsodaCtxPool.
static std::vector<rwork_pool_t> &__rworkPool = *new std::vector<rwork_pool_t>();

extern "C" void ensureRworkPool(int nCores, int lrw, int liw) {
  int need = lrw + 1;
  int needI = liw + 1;
  if ((int)__rworkPool.size() < nCores)
    __rworkPool.resize(nCores); // zero-initialises new slots
  for (int i = 0; i < nCores; i++) {
    rwork_pool_t &p = __rworkPool[i];
    if ((int)p.rworki < need) {
      double *np;
      if (p.rworki == 0 || p.rworkp == NULL) {
        if (p.rworkp != NULL) free(p.rworkp);
        np = (double *)calloc((size_t)need, sizeof(double));
      } else {
        np = (double *)realloc(p.rworkp, (size_t)need * sizeof(double));
        if (np) memset(np + p.rworki, 0, ((size_t)need - p.rworki) * sizeof(double));
      }
      if (!np) (Rf_error)("ensureRworkPool: out of memory allocating rwork (%d doubles)", need);
      p.rworkp = np;
      p.rworki = (unsigned int)need;
    }
    if ((int)p.iworki < needI) {
      int *np;
      if (p.iworki == 0 || p.iworkp == NULL) {
        if (p.iworkp != NULL) free(p.iworkp);
        np = (int *)calloc((size_t)needI, sizeof(int));
      } else {
        np = (int *)realloc(p.iworkp, (size_t)needI * sizeof(int));
        if (np) memset(np + p.iworki, 0, ((size_t)needI - p.iworki) * sizeof(int));
      }
      if (!np) (Rf_error)("ensureRworkPool: out of memory allocating iwork (%d ints)", needI);
      p.iworkp = np;
      p.iworki = (unsigned int)needI;
    }
  }
}

extern "C" void freeRworkPool() {
  for (int i = 0; i < (int)__rworkPool.size(); i++) {
    rwork_pool_t &p = __rworkPool[i];
    if (p.rworki > 0 && p.rworkp != NULL) {
      free(p.rworkp);
      p.rworkp = NULL;
      p.rworki = 0;
    }
    if (p.iworki > 0 && p.iworkp != NULL) {
      free(p.iworkp);
      p.iworkp = NULL;
      p.iworki = 0;
    }
  }
  __rworkPool.clear();
}
// -----------------------------------------------------------------------------

extern "C" void nullGlobals() {
  lineNull(&(rx_global.factors));
  lineNull(&(rx_global.factorNames));
}

// Populate the global solve state's ID factor levels directly from a vector
// of subject ids.  rxSolve_ev1Update() normally fills rx_global.factors from
// an `rxEtTran` event table's idLvl attribute, but nlmixr2est's FOCEi/SAEM
// estimation strips that class (it passes a plain data.frame / numeric matrix
// to rxSolve_), so during a fit the factor table is empty and getId() falls
// through to "Unknown".  nlmixr2est calls this helper (via a version-skew-safe
// R_GetCCallable lookup) right after estimation setup so warnings aggregated
// by solveWarn.cpp can be attributed to the real subject id.  We only populate
// the ID group (group 0) because getId() reads factorNs[0]/factors.n.
// lineIni() self-frees any prior buffers, so repeated calls (cov steps / theta
// resets) do not leak; setting hasFactors=1 lets rxSolveFree() reclaim the
// buffers afterwards.
//
// `idLvl` is normally a character vector.  An integer/real/logical vector is
// coerced (an estimation host whose ID column is numeric can pass it as-is);
// any other type -- and NULL -- clears the ID levels rather than reaching into
// a non-STRSXP, so a mis-typed call from a downstream package degrades to the
// "internal #N" fallback instead of erroring or reading the wrong memory.
extern "C" void rxSetIdLvlFactors(SEXP idLvl) {
  rx_solve *rx = &rx_global;
  rxProtect rx_protect;
  switch (idLvl == NULL ? NILSXP : TYPEOF(idLvl)) {
  case STRSXP:
    break;
  case INTSXP:
  case REALSXP:
  case LGLSXP:
    idLvl = rx_protect.protect(Rf_coerceVector(idLvl, STRSXP));
    break;
  default:
    idLvl = R_NilValue;
    break;
  }
  lineIni(&(rx->factors));
  lineIni(&(rx->factorNames));
  int len = (TYPEOF(idLvl) == STRSXP) ? Rf_length(idLvl) : 0;
  addLine(&(rx->factorNames), "%s", "ID");
  for (int i = 0; i < len; i++) {
    addLine(&(rx->factors), "%s", CHAR(STRING_ELT(idLvl, i)));
  }
  // count what was actually added, so factorNs[0] can never claim more levels
  // than rx->factors holds
  rx->factorNs[0] = rx->factors.n;
  rx->hasFactors = 1;
}

// Test-only entry point (registered in init.c, called via .Call) that
// exercises the solve-warning subject-id labelling deterministically without
// needing a stiff fit: set the id factor levels from `idLvl`, push one
// aggregated warning per supplied internal `ids` entry, then flush.  Used by
// tests/testthat/test-solve-warn-id.R.  A character `idLvl` yields real
// labels; an empty character(0) (or a non-vector SEXP) leaves the factor table
// empty so the "internal #N" fallback in solveWarn.cpp is exercised.
// rxSetIdLvlFactors() handles every input type, so it is always the one that
// resets the table -- nullGlobals() only drops the pointers (it is the
// load-time initializer for buffers that do not exist yet) and would leak the
// levels a previous call allocated.
//
// `maxIds` is the flush's cap on listed subjects.
//
// `setLvl=FALSE` skips the reset and flushes against whatever the last real
// rxSolve() left behind, which is the only way to reach the multiple-
// simulation branch of rxGetIdSim() (nsub/nsim come from the solve, not from
// the levels).
extern "C" SEXP _rxTestSolveWarnLabels(SEXP idLvl, SEXP idsSEXP, SEXP setLvlSEXP, SEXP maxIdsSEXP) {
  rxProtect rx_protect;
  rxSolveWarnReset();
  if (Rf_asLogical(setLvlSEXP) != FALSE) {
    rxSetIdLvlFactors(idLvl);
  }
  SEXP ids = rx_protect.protect(Rf_coerceVector(idsSEXP, INTSXP));
  int n = Rf_length(ids);
  int *pids = INTEGER(ids);
  for (int i = 0; i < n; i++) {
    rxSolveWarnPush(pids[i], "rxTest -- solve warning");
  }
  rxSolveWarnFlush(Rf_asInteger(maxIdsSEXP));
  return R_NilValue;
}

// Reset, push "rxTest -- warning <k>" (no subject) for each k in `ks`, then
// flush `nFlush` times, so a test can fill the aggregator past its 64
// distinct messages and see what each reset and flush leaves.
extern "C" SEXP _rxTestSolveWarnMany(SEXP ksSEXP, SEXP nFlushSEXP) {
  rxProtect rx_protect;
  rxSolveWarnReset();
  SEXP ks = rx_protect.protect(Rf_coerceVector(ksSEXP, INTSXP));
  int n = Rf_length(ks);
  int *pks = INTEGER(ks);
  for (int i = 0; i < n; i++) {
    rxSolveWarnPush(-1, "rxTest -- warning %d", pks[i]);
  }
  int nFlush = Rf_asInteger(nFlushSEXP);
  for (int i = 0; i < nFlush; i++) {
    rxSolveWarnFlush(64);
  }
  return R_NilValue;
}

// push one summarized warning per value of `x` (and its negative), no subject
extern "C" SEXP _rxTestSolveWarnStat(SEXP xSEXP) {
  rxProtect rx_protect;
  rxSolveWarnReset();
  SEXP x = rx_protect.protect(Rf_coerceVector(xSEXP, REALSXP));
  int n = Rf_length(x);
  double *px = REAL(x);
  for (int i = 0; i < n; i++) {
    double v[2] = {px[i], -px[i]};
    rxSolveWarnPushStat(-1, 2, v, "rxTest -- x = %%v, -x = %%v, n = %d", 3);
  }
  rxSolveWarnFlush(64);
  return R_NilValue;
}

static void rxSolveErrPush(int id, int err, int errExt);

// Reset, push the reasons the bits of `err` (and of `errExt`, err's second
// element) stand for (no subject), and flush, so a test can read each
// reason's line.
extern "C" SEXP _rxTestSolveErrPush(SEXP errSEXP) {
  rxSolveWarnReset();
  int errExt = (TYPEOF(errSEXP) == INTSXP && Rf_length(errSEXP) > 1) ? INTEGER(errSEXP)[1] : 0;
  rxSolveErrPush(-1, Rf_asInteger(errSEXP), errExt);
  rxSolveWarnFlush(64);
  return R_NilValue;
}

// Flush the aggregator, as an ind_solve() caller does after its solves.
extern "C" SEXP _rxTestSolveWarnFlush(void) {
  rxSolveWarnFlush(64);
  return R_NilValue;
}

static inline const char *getId(int id) {
  rx_solve *rx = &rx_global;
  int curLen=  rx->factorNs[0];
  const char *unknownId = "Unknown";
  if (id < 0) {
    return unknownId; // Bad value
  }
  if (id < curLen){
    if (id >= rx->factors.n) {
      return unknownId;
    }
    return rx->factors.line[id];
  } else {
    return unknownId;
  }
}

extern "C" const char *rxGetId(int id) {
  return getId(id);
}

// Resolve a solve index to its subject label, or NULL when no label exists.
// Callers that must distinguish "no label available" from a label that happens
// to read "Unknown" (a legitimate ID level) have to ask this rather than
// string-compare rxGetId()'s result -- see rxSolveWarnFlush() in solveWarn.cpp.
//
// `*sim` receives the 1-based simulation number.  The ID levels only ever
// cover one simulation's worth of subjects, but a multiple-simulation solve
// runs nsub*nsim of them, laid out simulation-major (subjects[csub +
// csim*nsub]) -- so a solve index past the end of the levels is subject
// `id % nsub` of simulation `id / nsub + 1`, not an unknown subject.
extern "C" const char *rxGetIdSim(int id, int *sim) {
  rx_solve *rx = &rx_global;
  int nlvl = rx->factorNs[0];
  if (sim != NULL) *sim = 1;
  if (id < 0 || nlvl <= 0 || nlvl > rx->factors.n) return NULL;
  // Whether nsub/nsim describe the solve these levels came from.  hasFactors
  // is the provenance: rxSolve_ev1Update() sets it to >= 2 (ID + CMT) for the
  // rxEtTran table it just read the levels from, 0 for a solve whose data
  // carried no levels, and rxSetIdLvlFactors() sets 1 for levels a host
  // supplied without solving.  Only the first pairs with the current counts;
  // the others would read a previous solve's.
  int trust = (rx->hasFactors >= 2 && rx->nsub > 0 && rx->nsim > 0);
  int nsub = trust ? (int)rx->nsub : 0;
  int nsim = trust ? (int)rx->nsim : 1;
  if (trust && nsub == nlvl) {
    // the levels enumerate exactly one simulation's worth of subjects
    int csim = id / nsub;
    if (csim >= nsim) return NULL;
    if (sim != NULL) *sim = csim + 1;
    return rx->factors.line[id % nsub];
  }
  // Otherwise the levels do not name this solve's subjects one-for-one.  No
  // solve reaches here today -- etTrans() builds the ID levels from the same
  // unique ids that set nsub, and `nSub=` replicates a one-subject table as
  // extra simulations rather than extra subjects, so nsub == nlvl throughout.
  // Should that ever stop holding, refuse rather than name the wrong subject:
  // past nsub an index is a later simulation, not a later level.
  if (trust && nsim > 1 && id >= nsub) return NULL;
  if (id < nlvl) return rx->factors.line[id];
  return NULL;
}

// Test-only entry point (registered in init.c): return rxGetId() labels for a
// vector of internal solve ids, reading whatever currently populates the
// global factor table.  Lets a host package assert that estimation setup
// populated the subject-id factors (e.g. via rxSetIdLvlFactors) rather than
// leaving them empty.  Used by nlmixr2est's wiring test.
extern "C" SEXP _rxTestGetIdLabels(SEXP idsSEXP) {
  rxProtect rx_protect;
  SEXP ids = rx_protect.protect(Rf_coerceVector(idsSEXP, INTSXP));
  int n = Rf_length(ids);
  int *pids = INTEGER(ids);
  SEXP ans = rx_protect.protect(Rf_allocVector(STRSXP, n));
  for (int i = 0; i < n; i++) {
    SET_STRING_ELT(ans, i, Rf_mkChar(rxGetId(pids[i])));
  }
  return ans;
}

// The reasons a subject's `err` bits stand for.  Bits that share a text push
// one aggregated line.
struct rxSolveErrReason {
  int flag;
  const char *text;
};
#define rxSolverFailText "the ODE solver failed (an exception, or a step it could not take)"
static const rxSolveErrReason rxSolveErrReasons[] = {
  {rxErrCorruptETSort, "Corrupted event table during sort (1)"},
  {rxErrRate0, "Rate is zero/negative"},
  {rxErrModelRateAbsent, "Modeled rate requested in event table, but not in model; use 'rate(cmt) ='"},
  {rxErrCorruptETSort2, "Corrupted event table during sort (2)"},
  {rxErrDurNeg0, "Duration is zero/negative"},
  {rxErrModelDurAbsent, "Modeled duration requested in event table, but not in model; use 'dur(cmt) ='"},
  {rxErrModelData686, "Data error 686: end of a modeled duration ('rate=-2') infusion is not preceded by its start"},
  {rxErrModelDataNeg6, "Data Error -6: end of a modeled duration ('rate=-2') infusion is the first record"},
  {rxErrModelDataErr8, "Data Error 8: a modeled duration ('rate=-2') infusion starts on the last record, so it has no end"},
  {rxErrModelDataErr886, "Data error 886: start of a modeled duration ('rate=-2') infusion is not followed by its end"},
  {rxErrModelDataErr797, "Data error 797: end of a modeled rate ('rate=-1') infusion is not preceded by its start"},
  {rxErrModelDataNeg7, "Data Error -7: end of a modeled rate ('rate=-1') infusion is the first record"},
  {rxErrModelDataErr9, "Data Error 9: a modeled rate ('rate=-1') infusion starts on the last record, so it has no end"},
  {rxErrModelDataErr997, "Data error 997: start of a modeled rate ('rate=-1') infusion is not followed by its end"},
  {rxErrCorruptETSort3, "Corrupted event table during sort (3)"},
  {rxErrCorruptET, "Corrupted event table"},
  {rxErrCorruptET2, "Corrupted events"},
  {rxErrNegCmt, "Supplied an invalid EVID"},
  {rxErrSync, "Corrupted event table (during sync)"},
  {rxErrSync2, "Corrupted event table (end of sync)"},
  {rxErrModeledFss2, "SS=2 & Modeled F does not work"},
  {rxErrModeledFss2n2, "SS=2 & Modeled F does not work"},
  {rxErrModeledFss2n3, "SS=2 & Modeled F does not work"},
  {rxErrRate02, "Rate is zero/negative"},
  {rxErrIndLinConverge, "Inductive linearization could not reach 'atol'/'rtol' within 'maxsteps' relinearization steps; loosen 'atol'/'rtol' or raise 'maxsteps'"},
  {rxErrIndLinCode, "Unsupported inductive linearization code; the model's 'indLin' descriptor does not match the solver"},
  {rxErrIndLinExcept, "Inductive linearization failed with an unhandled exception (most likely out of memory)"},
  {rxErrSolverFail, rxSolverFailText},
  {rxErrVvNotPairs, "method='vv' needs coordinate-momentum state pairs with d/dt(q_i) = p_i"},
  {rxErrExt, "an extended solve error with no reason recorded"},
};

// The reasons the bits of a subject's `errExt` stand for (rxErrExt set in
// err), as {rxExtErr*, text}
static const rxSolveErrReason rxSolveErrExtReasons[] = {
  {rxExtErrMtimeSens, "the sensitivity jump at a moving mtime() is not supported here: a linear, spline or pchip interpolated covariate in the right-hand side at second order (use locf, nocb or midpoint), a covariate in the modeled time that changes within the subject, a covariate in the right-hand side that changes at the switch, a calcSens2 parameter not in calcSens, or a modeled time that does not match"},
  {rxExtErrEsTlSs, "forward sensitivities of tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag() do not support steady-state doses"},
  {rxExtErrEsSsFullIi,
   "second- and third-order forward sensitivities of a steady-state infusion with a duration from the data "
   "equal to its interval (ii) are not supported; use first-order sensitivities"},
  {rxExtErrEsLagCov,
   "forward sensitivities of an estimated alag() are not supported with addlKeepsCov = TRUE and a linear, spline "
   "or pchip interpolated covariate that changes within the subject; use locf, nocb or midpoint, or "
   "addlKeepsCov = FALSE; an adjoint method (use sensMethod=\"forward\") and third-order sensitivities also stop where "
   "the right-hand side steps with a lagged dose's covariates"},
  {rxExtErrEsReread,
   "a modeled rate() or dur() changes while its infusion runs: forward sensitivities do not support this for "
   "a steady-state dose, a compartment of linCmt() or, with nonmem = TRUE, where another infusion stops; "
   "keep the rate of the dose with rateAtDoseTime = TRUE / durAtDoseTime = TRUE"},
  {rxExtErrEsLagHist,
   "forward sensitivities of an alag() that reads the dose history (tad(), tlast(), podo(), dosenum(), ...) "
   "are not supported for an infusion or a steady-state dose, or when another dose arrives between a lagged dose's record time and its arrival; "
   "use eventSens = \"fd\""},
  {rxExtErrMtimeSame, "the sensitivity jump at a moving mtime() is not supported when another switch of the right-hand side falls at the same time and does not move with it (a kink); move one of the two switch times"},
  {rxExtErrAdjRecord,
   "this adjoint method cannot reverse a record of the subject (a compartment-off record, a later "
   "phantom (evid = 7) record, or one together with a modeled lag time, an infusion with modeled "
   "rate/duration/bioavailability or a steady-state dose), or a steady-state dose into a linCmt() "
   "compartment; use another adjoint method or forward sensitivities"},
  {rxExtErrAdjSsLag, "the one-step adjoint methods do not reverse this steady-state dose into a compartment with a lag time (an ss = 2 infusion; an infusion with a modeled rate, duration or bioavailability, or as long as ii; or a period that does not close on the record's state); use method = 'liblsodaadj' or forward sensitivities"},
};

// Push each distinct text of the bits of `bits` in `tab`; the bits with no
// text are pushed as their code (`fmt`).
static void rxSolveErrPushTab(int id, int bits, const rxSolveErrReason *tab, size_t n,
                              const char *fmt) {
  int known = 0;
  for (size_t i = 0; i < n; i++) {
    if (!(bits & tab[i].flag)) continue;
    known |= tab[i].flag;
    bool pushed = false;
    for (size_t j = 0; j < i && !pushed; j++) {
      pushed = (bits & tab[j].flag) && strcmp(tab[j].text, tab[i].text) == 0;
    }
    if (!pushed) rxSolveWarnPush(id, "solve error: %s", tab[i].text);
  }
  if (bits & ~known) {
    rxSolveWarnPush(id, fmt, bits & ~known);
  }
}

// Push the reasons a subject's solve failed to the solve-warning aggregator,
// which names the subjects whatever thread solved them; `id` is the subject's
// ind->id.  Each distinct text is pushed once; bits with no text, as their code.
// "solve error", not "could not solve": nlmixr2est retries a failed subject.
// With rxErrExt the reasons are errExt's bits; its own text only when errExt
// has none.
static void rxSolveErrPush(int id, int err, int errExt) {
  if ((err & rxErrExt) && errExt != 0) {
    err &= ~rxErrExt;
    rxSolveErrPushTab(id, errExt, rxSolveErrExtReasons,
                      sizeof(rxSolveErrExtReasons) / sizeof(rxSolveErrExtReasons[0]),
                      "solve error: extended code %d");
  }
  rxSolveErrPushTab(id, err, rxSolveErrReasons,
                    sizeof(rxSolveErrReasons) / sizeof(rxSolveErrReasons[0]),
                    "solve error: code %d");
}

rx_solving_options op_global;
extern int nPastEvid_global;
extern int ssNotConv_global;
extern int lsAdjFallback_global;
extern int lsAdjFlag_global;
extern int lsAdjUnver_global;
// A caller's own full-length copy of the state, which rxDydtState() keeps as is
// (it cannot tell a full-length temporary from an ODE-length work vector).
static thread_local const double *rxDydtFullHint = NULL;
static thread_local int rxDydtFullHintN = 0;

// The rate of change at y with rxSsAdvance (ind->doSS) set to adv
void dydt(int *neq, double t, double *A, double *DADT);
static inline void ssRateAt(int *neq, double t, const double *y, int adv,
                            rx_solving_options_ind *ind,
                            std::vector<double> &out) {
  std::vector<double> yc(y, y + neq[0]);
  rxMemAssign(fixed, out, neq[0], 0.0);
  int doSS = ind->doSS;
  ind->doSS = adv;
  const unsigned int solveNo = ind->solveNo;
  ind->solveNo = 0;   // a look at the rates, no step of the solve (rxode2IndSolveNo())
  const double *hint = rxDydtFullHint;
  int hintN = rxDydtFullHintN;
  rxDydtFullHint = yc.data();
  rxDydtFullHintN = neq[0];
  dydt(neq, t, yc.data(), out.data());
  rxDydtFullHint = hint;
  rxDydtFullHintN = hintN;
  ind->solveNo = solveNo;
  ind->doSS = doSS;
}

// ss=2 superposition: add the state before the dose to the added regimen's
// steady state.  The advance starts from that state, so a state the model
// holds with rxSsAdvance has nothing to add: one the advance left unchanged,
// that the dose does not enter, that does not move with rxSsAdvance = 1 before
// or after the advance and does move with rxSsAdvance = 0 at one of them.
// A compartment that is turned off is held at its initial value by the solve
// too: there is nothing to add to it or to its event sensitivities.
// Returns the amount to add to each state.
static inline std::vector<double> ssSavedToAdd(const double *yp, const double *solveSave,
                                               int *neq, double t,
                                               rx_solving_options_ind *ind) {
  std::vector<double> add(solveSave, solveSave + neq[0]);
  bool any = false;
  for (int j = neq[0]; j--;) {
    if (!ind->on[j]) add[j] = 0.0;
    if (yp[j] == solveSave[j] && j != ind->cmt) any = true;
  }
  if (!any) return add;
  std::vector<double> on0, off0, on1, off1;
  ssRateAt(neq, t, solveSave, 1, ind, on0);
  ssRateAt(neq, t, solveSave, 0, ind, off0);
  ssRateAt(neq, t, yp, 1, ind, on1);
  ssRateAt(neq, t, yp, 0, ind, off1);
  for (int j = neq[0]; j--;) {
    if (yp[j] == solveSave[j] && j != ind->cmt &&
        on0[j] == 0.0 && on1[j] == 0.0 &&
        (off0[j] != 0.0 || off1[j] != 0.0)) {
      add[j] = 0.0;
    }
  }
  return add;
}

// flag an iterated steady state that used maxSS doses without converging;
// minSS = maxSS asks for that many doses, and a failed solve (rc +/-2019) is
// reported on its own, so neither is flagged
static inline void ssNotConverged(int minSS, int maxSS, int rc) {
  if (minSS < maxSS && rc != 2019 && rc != -2019) {
#pragma omp atomic write
    ssNotConv_global = 1;
  }
}
extern int tieOrderData_global;
#include "rxGlobals.h"
extern rx_globals _globals;

rx_solving_options_ind *inds_global = NULL;
// Subjects `inds_global` holds; the next solve of the same size zeroes it in
// place instead of page-faulting a fresh array (#1745).
static int inds_globalN = 0;
// The subject array and its allocated size (0 when not allocated)
extern "C" rx_solving_options_ind *rxIndsGlobal(int *n) {
  *n = inds_global == NULL ? 0 : inds_globalN;
  return inds_global;
}
// Draw tapes (C++ state) left on the subjects, before inds_global goes.
static void rxFreeIndsDrawTapes(void) {
  if (inds_global == NULL) return;
  for (int _i = 0; _i < inds_globalN; _i++) rxDrawTapeFree(&inds_global[_i]);
}

rx_solving_options_ind *inds_thread = NULL;
// The individual each thread is currently solving.  `inds_thread` holds a COPY
// of it (_setIndPointersByThread), so anything that has to write back to the
// subject -- atolRtolFactorC_'s sticky tolerance factor -- goes through here.
rx_solving_options_ind **inds_threadCur = NULL;
// Its length, so a read or write cannot run off the end if `op->cores` is
// raised after the allocation.
int inds_threadCurN = 0;
// The subject each thread is evaluating the model for, named by
// _setThreadInd() and _setIndPointersByThread().  The random-number helpers the
// model calls (rxnorm(), rinorm(), simeta(), ...) take no subject argument and
// read it through here, in place.  Its length is inds_threadSubjN.
rx_solving_options_ind **inds_threadSubj = NULL;
int inds_threadSubjN = 0;


void par_flush_console() {
#if !defined(WIN32) && !defined(__WIN32) && !defined(__WIN32__)
  R_FlushConsole();
#endif
}

extern "C" int isRstudio();
extern "C" int isProgSupported();
int par_progress_0=0;
int par_progress_1=0;
double par_progress__=1.0;

extern "C" SEXP _rxParProgress(SEXP num){
  par_progress__=REAL(num)[0];
  return R_NilValue;
}

clock_t _lastT0;
// When the bar last printed, on the cheap clock: par_progress() runs once per
// subject and `clock()` is a system call (#1745).
static double _lastProgT = 0.0;

extern "C" int par_progress(int c, int n, int d, int cores, clock_t t0, int stop){
  if (par_progress__ > 0.0){
    float progress =0.0;
    progress = (float)(c);
    progress /=((float)(n));
    if (progress < 0.) progress = 0.;
    if (progress > 1.) progress = 1.;
    if (progress == 0.) {
      par_progress_0=0;
      par_progress_1=0;
    }
    if (c <= n && ((!par_progress_1 && progress == 1.0) ||
                   rxSolveClock() - _lastProgT > par_progress__)){
      if (progress == 1.0){
        par_progress_1=1;
      }
      if (std::isnan(progress)) {
        progress=0.0;
      }
      int nticks= (int)(progress * 50);
      int curTicks = d;
      if (nticks < 0) nticks=0;
      if (nticks > 50) nticks=50;
      if (curTicks < 0) curTicks=0;
      if (curTicks > 50) curTicks=50;
      int isSupported = isProgSupported();
      if (_isRstudio) isSupported = 0;

      if (isSupported == -1){
      } else if (isSupported == 0){
        int i;
        for (i = curTicks; i < nticks; i++){
          if (i == 0) {
            RSprintf("[");
          } else if (i % 5 == 0) {
            RSprintf("|");
          } else {
            RSprintf("=");
          }
        }
        if (nticks == 50){
          if (!par_progress_0){
            par_progress_0 = 1;
            RSprintf("] ");
            _lastT0 = clock();
            _lastProgT = rxSolveClock();
            clock_t t = _lastT0 - t0;
            double ts = ((double)t)/CLOCKS_PER_SEC;
            if (ts < 60){
              RSprintf("0:00:%02.f ", std::floor(ts));
            } else {
              double f = std::floor(ts/60);
              double s = ts-f*60;
              if (f >= 60){
                double h = std::floor(f/60);
                f = f-h*60;
                RSprintf("%.0f:%02.f:%02.f ", h, f, std::floor(s));
              } else {
                RSprintf("0:%02.f:%02.f ", f, std::floor(s));
              }
            }
            RSprintf("\n");
          }
        }
      } else {
        if (!par_progress_0){
          RSprintf("\r");
          int i;
          for (i = 0; i < nticks; i++){
            if (i == 0) {
              RSprintf("[");
            } else if (i % 5 == 0) {
              RSprintf("|");
            } else {
              RSprintf("=");
            }
          }
          if (nticks < 50) {
            RSprintf(">");
          }
          else {
            par_progress_0 = 1;
          }
          for (i = nticks+1; i < 50; i++){
            RSprintf("-");
          }
          RSprintf("] ");
          if (nticks < 50) RSprintf(" ");
          RSprintf("%02.f%%; ",100*progress);
          _lastT0 = clock();
          _lastProgT = rxSolveClock();
          clock_t t = _lastT0 - t0;
          double ts = ((double)t)/CLOCKS_PER_SEC;
          if (ts < 60){
            RSprintf("0:00:%02.f ", std::floor(ts));
          } else {
            double f = std::floor((double)(ts/60.0));
            double s = ts-f*60;
            if (f >= 60){
              double h = std::floor(f/60);
              f = f-h*60;
              RSprintf("%.0f:%02.f:%02.f ", h, f, std::floor(s));
            } else {
              RSprintf("0:%02.f:%02.f ", f, std::floor(s));
            }
          }
          if (stop){
            RSprintf("Stopped Calculation!\n");
          }
          par_flush_console();
        }
      }
      return nticks;
    }
  }
  return d;
}

typedef struct {
  int cur;
  int n;
  int d;
  int cores;
  clock_t t0;
} rx_tick;

rx_tick rxt;

extern "C" SEXP _rxTick(){
  rxProtect rx_protect;
  rxt.cur++;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 1));
  rxt.d =par_progress(rxt.cur, rxt.n, rxt.d, rxt.cores, rxt.t0, 0);
  INTEGER(ret)[0]=rxt.d;
  // UNPROTECT
  return ret;
}

extern "C" SEXP _rxProgress(SEXP num, SEXP core){
  if (TYPEOF(num) != INTSXP || Rf_length(num) < 1 ||
      TYPEOF(core) != INTSXP || Rf_length(core) < 1) {
    (Rf_errorcall)(R_NilValue, "'num' and 'core' must be non-empty integers");
  }
  par_progress_1=0;
  rxt.t0 = clock();
  rxt.cores = INTEGER(core)[0];
  rxt.n = INTEGER(num)[0];
  rxt.d=0;
  rxt.cur = 0;
  return R_NilValue;
}

extern "C" SEXP _rxProgressStop(SEXP clear){
  if (TYPEOF(clear) != INTSXP || Rf_length(clear) < 1) {
    (Rf_errorcall)(R_NilValue, "'clear' must be a non-empty integer");
  }
  int clearB = INTEGER(clear)[0];
  par_progress(rxt.n, rxt.n, rxt.d, rxt.cores, rxt.t0, 0);
  par_progress_0=0;
  if (clearB){
    int doIt=isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt==0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                 \r");
    }
  } else {
    int doIt=isProgSupported();
    if (isRstudio() || doIt == 0){
      RSprintf("\n");
    }
  }
  rxt.d = rxt.n;
  rxt.cur = rxt.n;
  return R_NilValue;
}

extern "C" SEXP _rxProgressAbort(SEXP str){
  par_progress(rxt.n, rxt.n, rxt.d, rxt.cores, rxt.t0, 0);
  par_progress_0=0;
  if (rxt.d != rxt.n || rxt.cur != rxt.n){
    rxSolveFreeC();
    // Often called from on.exit(); an unusable message falls back to the default
    const char *msg = (TYPEOF(str) == STRSXP && Rf_length(str) > 0) ?
      CHAR(STRING_ELT(str, 0)) : "Aborted calculation";
    (Rf_errorcall)(R_NilValue, "%s", msg);
  }
  return R_NilValue;
}

t_set_solve set_solve = NULL;

// Stride of one `inds_global` entry, published for getSolvingOptionsInd()
// (src/rx2api.c) so the ABI surface walks the subject array at the stride it
// was allocated with instead of its own `sizeof` -- see rx2api.h.  Seeded with
// this translation unit's value so it is right even if read before the first
// allocation.
extern "C" { size_t rxIndSize = sizeof(rx_solving_options_ind); }

extern "C" void rxOptionsIniEnsure(int mx, int cores) {
  rxFreeIndsDrawTapes();
  R_Free(inds_thread);
  // Set from the same expression the allocation immediately below uses, so
  // the published stride cannot drift from the real one.
  rxIndSize = sizeof(rx_solving_options_ind);
  if (inds_global != NULL && mx > 0 && mx == inds_globalN) {
    memset(inds_global, 0, (size_t)mx * sizeof(rx_solving_options_ind));
  } else {
    R_Free(inds_global);
    inds_global = R_Calloc(mx, rx_solving_options_ind);
    inds_globalN = mx;
  }
  inds_thread = R_Calloc(max2(1, cores), rx_solving_options_ind);
  R_Free(inds_threadCur);
  inds_threadCurN = max2(1, cores);
  inds_threadCur = R_Calloc(inds_threadCurN, rx_solving_options_ind*);
  R_Free(inds_threadSubj);
  inds_threadSubjN = max2(1, cores);
  inds_threadSubj = R_Calloc(inds_threadSubjN, rx_solving_options_ind*);
  rx_solve *rx=(&rx_global);
  rx->subjects = inds_global;
  rx->ordId = NULL;
}

extern "C" int rxstrcmpi(const char * str1, const char * str2);

extern "C" int compareFactorInt(int val,
                                const char *valStr,
                                int value) {
  if (val <= 0) {
    return 0; // Bad value
  }
  return (val == value);
}

extern "C" int compareFactorVal(int val,
                                const char *valStr,
                                const char *cmpValue){
  rx_solve *rx=(&rx_global);
  int base = 0, curLen=  rx->factorNs[0], curG=0;
  if (val <= 0) {
    return 0; // Bad value
  }
  if (!strcmp(valStr, "ID")) {
    // For ID these are zero
    if (val-1 < curLen){
      if (val-1 >= rx->factors.n) {
        return 0;
      }
      return (!strcmp(rx->factors.line[val-1], cmpValue));
    } else {
      return 0;
    }
  }
  base += curLen;
  curLen = rx->factorNs[++curG];
  if (!rxstrcmpi(valStr, "cmt")) {
    if (val-1 < curLen){
      if (base+val-1 >= rx->factors.n) {
        return 0;
      }
      return (!strcmp(rx->factors.line[base+val-1],
                      cmpValue));
    } else {
      return 0;
    }
  }
  int totN = rx->factorNames.n-2;
  base += curLen;
  for (int i = 0; i < totN; ++i) {
    const char *curFactor = rx->factorNames.line[++curG];
    curLen = rx->factorNs[curG];
    if (!strncmpci(valStr, curFactor, strlen(valStr))) {
      if (val-1 < curLen){
        if (base+val-1 >= rx->factors.n) {
          return 0;
        }
        return (!strcmp(rx->factors.line[base+val-1], cmpValue));
      } else {
        return 0;
      }
    }
    base += curLen;
  }
  // Other factors
  return 0;
}

// The model the global `dydt` / `dydt_lsoda_dum` names resolve to.
// rxUpdateFuns() installs ONE model (dydt_global), but an ind_solve() caller
// (nlmixr2est's solve pools, odeSwapSolveInd) may integrate a subject with
// ANOTHER model's dydt (its c_dydt) at that model's, often narrower, stride
// (neqOverride).  The per-subject drivers integrate with c_dydt, but the
// steady-state / single-interval solvers (solveWith1Pt -> _rxSolveOneInterval
// and every *_solveWith1Pt) call `dydt` by name, so they integrated the
// INSTALLED model: wrong states, and when that model has more states than the
// stride, its dydt wrote past dop853's stage block (sized to the stride):
// into the next stage vector, or past the block's end.  So `dydt` is a dispatcher: to the
// subject's model while an ind_solve() with a different model runs on this
// thread, to the installed one otherwise (one relaxed load when none does).
static t_dydt dydt_global = NULL;
static t_dydt_lsoda_dum dydt_lsoda_dum_global = NULL;
static thread_local t_dydt rxDydtSwap = NULL;
static thread_local t_dydt_lsoda_dum rxDydtLsodaSwap = NULL;
static thread_local int rxDydtSwapDepth = 0;
// x(0) of the model being solved, which need not be the installed one (ind_solve_peer()): for
// handle_evid(), which is not passed it
static thread_local t_update_inis rxInisSwap = NULL;
static thread_local t_dydt_liblsoda rxDydtLlsSwap = NULL;   // the liblsoda-style right-hand side of the model ind_solve() solves, when not the installed one
static std::atomic<int> rxDydtSwapN(0);
// ind_solve_peer(): the output function and the dosing-modifier table of the model being solved when that
// is not the installed one.  rxPeerFnsTls is read by iniSubject() (par_solve.h) for the subject's ind->fns.
// thread_local, like the dydt switch: another thread's solve of another model is not touched.
static thread_local t_calc_lhs rxCalcLhsSwap = NULL;
// the row width of the model being solved when it is a peer (ind_solve_impl()), else 0
static thread_local int rxPeerStoreNlhs = 0;
thread_local rx_fn_pointers *rxPeerFnsTls = NULL;
// the lhs row of a peer wider than the pool's, read by _setIndPointersByThread() (rxData.cpp)
thread_local double *rxPeerLhsTls = NULL;
// the splitBolus() targets of the model being solved (a peer's own: the tangent compartments of an adjoint model are no
// targets of the model that sized the pool), read where the solve expands a translated dose or finds the companions of a
// steady-state dose; the solve's own (rx->splitBolus) when no peer is being solved
static thread_local bool rxPeerSplitOn = false;
static thread_local const int *rxPeerSplit = NULL;
static thread_local int rxPeerSplitN = 0;
#define RX_SPLIT_BOLUS(rx) (rxPeerSplitOn ? rxPeerSplit : (rx)->splitBolus)
#define RX_SPLIT_BOLUS_N(rx) (rxPeerSplitOn ? rxPeerSplitN : (rx)->splitBolusN)

// Drops a swap an Rf_error() longjmp out of ind_solve() left on this thread,
// so a later solve does not integrate a stale (possibly unloaded) model.
// the solve layout of a peer (ind_solve_impl()): {blkN, blkMax} for ros4, an rxLsodaLay for liblsoda (prja.c)
thread_local const int *rxRos4LayTls = NULL;
extern "C" __thread const rxLsodaLay *rxLsodaLayTls;
// the layout of the model this thread solves, for its sensitivity orders (NULL: the installed model)
static thread_local const void *rxSsLayTls = NULL;
static void rxDydtSwapReset(void) {
  rxSsLayTls = NULL;
  rxDydtLlsSwap = NULL;
  rxLsodaLayTls = NULL;
  rxRos4LayTls = NULL;
  rxCalcLhsSwap = NULL;
  rxPeerStoreNlhs = 0;
  rxPeerFnsTls = NULL;
  rxPeerLhsTls = NULL;
  rxDydtFullHint = NULL;
  rxInisSwap = NULL; // also set by a solve of the installed model, which has no depth
  if (rxDydtSwapDepth == 0) return;
  rxDydtSwapN.fetch_sub(rxDydtSwapDepth, std::memory_order_relaxed);
  rxDydtSwapDepth = 0;
  rxDydtSwap = NULL;
  rxDydtLsodaSwap = NULL;
}

// A model with linCmt() compartments AND ODE states (numLin > 0, linOffset ODE
// states first) reads the whole state vector, linCmt amounts included, whatever
// the model uses them for.  liblsoda/lsoda integrate in the subject's own
// full-length row, whose linCmt tail holds the amounts at the start of the
// interval (ind->linCmtAlast, set by preSolve()).  Every other method steps a
// work vector of the ODE states only, so the model read past its end: out of
// bounds (heap-buffer-overflow in dop853's hinit and the boost/rk4s/implicit
// stages) and, when the model uses such an amount, a wrong or non-reproducible
// result.  A vector that is not one of the subject's full-length buffers is
// completed here with the interval-start tail, the values liblsoda reads.
static inline bool rxDydtFullVector(rx_solve *rx, rx_solving_options_ind *ind, const double *A,
                                    int nAll) {
  if (A == ind->linCmtDummy || A == rx->ypNA || A == ind->solveLast || A == ind->solveLast2) return true;
  if (A == rxDydtFullHint && rxDydtFullHintN >= nAll) return true;
  if (ind->solve != NULL && ind->n_all_times > 0) {
    const double *lo = ind->solve;
    const double *hi = lo + (size_t)ind->n_all_times * (size_t)op_global.neq;
    if (A >= lo && A < hi) return true;
  }
  return false;
}

// The state vector to hand the model's dydt() or calc_jac(): `A` itself, or
// (mixed model, `A` one of the solver's own ODE-length vectors) a thread-local
// full-length copy.  The layout is the solved model's: its rxEffNeq() states,
// the last op->neq - op->linOffset of them the linCmt tail, the same split the
// drivers step (neqOde) and preSolve() fills, so an ind_solve() peer model
// (nlmixr2est's pool) is completed too, and under a neqOverride the ODE part
// copied is never longer than the work vector.  A peer must share the
// installed model's linCmt layout (its storage is the installed model's):
// rxPeerSolvable() tells a pool which peers do.
static double *rxDydtState(int *neq, double *A) {
  rx_solving_options *op = &op_global;
  if (op->numLin <= 0 || op->linOffset <= 0) return A;
  rx_solve *rx = &rx_global;
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  const int nAll = rxEffNeq(ind, op), nOde = nAll - (op->neq - op->linOffset);
  if (nOde <= 0 || rxDydtFullVector(rx, ind, A, nAll)) return A;
  RX_TLS_OBJ(static, std::vector<double>, full);
  if ((int)full.size() < nAll) rxMemResize(fixed, full, nAll);
  std::copy(A, A + nOde, full.begin());
  if (ind->linCmtAlast != NULL) {
    std::copy(ind->linCmtAlast, ind->linCmtAlast + (nAll - nOde), full.begin() + nOde);
  } else {
    std::fill(full.begin() + nOde, full.begin() + nAll, 0.0);
  }
  return full.data();
}

void dydt(int *neq, double t, double *A, double *DADT) {
  if (rxDydtSwapN.load(std::memory_order_relaxed) != 0 && rxDydtSwap != NULL) {
    rxDydtSwap(neq, t, rxDydtState(neq, A), DADT);
    return;
  }
  dydt_global(neq, t, rxDydtState(neq, A), DADT);
}

// The peer model's dydt() as ind_solve() hands it to the per-subject drivers,
// which call it directly rather than through dydt(): completed by rxDydtState()
// like the installed model's.
static void rxDydtSwapState(int *neq, double t, double *A, double *DADT) {
  rxDydtSwap(neq, t, rxDydtState(neq, A), DADT);
}

void dydt_lsoda_dum(int *neq, double *t, double *A, double *DADT) {
  if (rxDydtSwapN.load(std::memory_order_relaxed) != 0 && rxDydtLsodaSwap != NULL) {
    rxDydtLsodaSwap(neq, t, A, DADT);
    return;
  }
  dydt_lsoda_dum_global(neq, t, A, DADT);
}

t_calc_jac calc_jac = NULL;

// forward-sensitivity layout of the model's states (rxAssignPtr()): blkN
// states, then blkMax - 1 blocks rx__sens_<state>_BY_..., each in state order;
// read by ros4's block solve (ros4block.h)
int rxRos4BlkN = 0;
int rxRos4BlkMax = 0;
// a peer's layout (rx_peer_fns state), built and cached in rxData.cpp; the dense layout of any other model
extern "C" {
  const void *rxSensLayPeer(const char *const *state, int nState);
  const rxLsodaLay *rxSensLayLsoda(const void *lay);
  const int *rxSensLayRos4(const void *lay);
  const void *rxSensLayNone(void);
  const int *rxSensLayDepth(const void *lay, int neq);
}
static const rxLsodaLay rxLsodaNoLay = {0, 0, NULL, NULL, NULL};
static const int rxRos4NoLay[2] = {0, 0};

t_calc_lhs calc_lhs_global = NULL;   // the installed model's per-record output function

// The per-record output function (updateSolve's firing point of evid_(), the steady-state, adjoint and
// dense-output replays all call it by this name).  ind_solve_peer() routes it to the model that is being
// solved when that is not the installed one; the switch is thread_local, so another thread's solve of
// another model is not touched.
void calc_lhs(int cSub, double t, double *A, double *lhs) {
  if (rxCalcLhsSwap != NULL) {
    rxCalcLhsSwap(cSub, t, A, lhs);
    return;
  }
  calc_lhs_global(cSub, t, A, lhs);
}

// Event ("jump") sensitivities: model-generated total-derivative functions for
// the modeled alag / F fractions (resolved by name from the model lib, like
// calc_jac/Lag/F -- model-internal ABI, never crosses a package boundary).
t_dLag dLag = NULL;
extern "C" {
  rxEsShape _rxEsG;
  __thread rxEsShape *_rxEsCur = &_rxEsG;
}

// Called by everything that installs a shape: it writes the installed one, and a thread shape left on this thread (an
// R error or a missing NULL) ends here.
static inline void rxEsUseInstalled(void) { _rxEsCur = &_rxEsG; }

// Event ("jump") sensitivity runtime dims for the current model (one model
// solves at a time, so module globals are sufficient -- same pattern as me_code
// / _es_*Code).  Set from R before a solve via _rxode2_setEventSensDims().
// _rxEsActive: 1 when jump injection is on, 2 for the record resets of an "fd" model; _rxEsNState/_rxEsNParam: the
// physical state count and first-order sensitivity-parameter count (sens compartment for state k / param p is
// nState + p*nState + k).
// Per thread: ind_solve() is integrating a model that is not the one the installed shape belongs to (see _esOn()).
// The shape's owners are _rxEsOwner (the model rxode2EventSensLoad() installed it for, or the installed model after
// rxSolve() set the dims) and the model whose jump tables are installed (dydtEs); a direct ind_solve() caller solving
// another model leaves the shape installed, and its dims must not act on that model's compartments.
thread_local int _rxEsForeign = 0;
// The ss markers below, and the table of armed ss doses after them, are per thread: they follow the subject a thread solves,
// so subjects on different threads (or one after another) do not overwrite each other's armed stops.
// Marker (cmt of a modeled-dur ss observation-window infusion) for the forward
// eventSens "jump" fix: solveSSinf re-expresses a modeled dur() ss infusion as a
// fixed-rate one, whose classic INF_RATE off does NOT remove the sensitivity
// forcing nor apply the moving-boundary jump.  handleSS sets this (only when
// _rxEsActive) so handle_evid runs the MODEL_DUR_OFF sens logic at that off; -1
// = inactive.  Primal-only solves never set it, so they are byte-identical.
thread_local int _esSSDurOffCmt = -1;
// Same marker for a modeled RATE() ss infusion (moving boundary tau2=tau1+F*amt/
// rate(p)); handle_evid runs the MODEL_RATE_OFF sens logic at the re-expressed off.
thread_local int _esSSRateOffCmt = -1;
// Same marker for a fixed-RATE ss infusion whose stop F moves (stop = t0 + F*D,
// D = amt/rate): handleSS arms cmt, the raw duration D and the start t0; the
// non-ss F-moves-stop jump in handle_evid then also runs at the re-expressed off.
thread_local int _esSSFOffCmt = -1;
thread_local int _esSSDDurOffCmt = -1;   // fixed-duration ss window (F scales the rate)
thread_local double _esSSAmt = 0.0;      // amt of a modeled ss infusion (curDoseS holds the rate once pushed starts run)
thread_local double _esSSFDur = 0.0;
thread_local double _esSSFT0 = 0.0;
thread_local int _esSSOffN = 0;   // pushed offs the armed marker still applies to
// extra-dose indices [_esSSIdx0, _esSSIdx1) handleSS pushed for the armed ss dose;
// only those records carry its sensitivity forcing and jumps
thread_local int _esSSIdx0 = 0;
thread_local int _esSSIdx1 = 0;
// the data record of the armed ss dose's start, whose kept state its pushed
// windows read their tables at (_esSSY()); INT_MIN for none
thread_local int _esSSRec = INT_MIN;
// F and its cmt row of dF/dp where handleSS read F for the armed windows' rate
thread_local double _esSSF = 0.0;
thread_local double *_esSSdF = NULL;

// The markers above are the live copy of one armed ss dose.  An ss = 2 dose keeps
// the previous regimen's pending stops, so each armed dose is kept in this table
// and handle_evid loads the one that pushed the record it handles.
#define ES_SS_NREG 8
typedef struct {
  int durCmt, rateCmt, fCmt, ddurCmt, offN, idx0, idx1, rec;
  double amt, fdur, ft0, f;
} esSSReg;
static thread_local esSSReg _esSSReg[ES_SS_NREG];
static thread_local int _esSSRegN = 0;
static thread_local int _esSSActive = -1;
// ES_SS_NREG rows of _rxEsNParam (p, n of them per row), freed when the thread exits
// (an OpenMP worker retired by a new thread count would otherwise leak it)
struct esSSdFAllT {
  double *p = NULL;
  int n = 0;
  ~esSSdFAllT() { free(p); }
};
RX_TLS_OBJ(static, esSSdFAllT, _esSSdFAllS);
// R_unload_rxode2: no thread exiting after the unload runs this library's deleters (rxTls.h)
extern "C" void rxTlsUnloadC(void) { rxTlsUnload(); }

// A lagged ss dose reads alag() once, at its record (handleSS()): the lag jumps
// of its cycle and of the records it pushes read d(alag)/dp there too, not at
// the cycle clock, a stop record or a pushed time (rxode2#2476).  Live while
// handleSS() runs; then kept per dose for its pushed records [idx0, idx1),
// keyed by the subject and the first pushed record's time.  rec: the raw dose record
// (its covariates), -1 for a pushed one.
typedef struct {
  int id, idx0, idx1, rec;
  double t0, t;
} esSSLagRegT;
static thread_local esSSLagRegT _esSSLagReg[ES_SS_NREG];
static thread_local int _esSSLagRegN = 0;
static thread_local int _esSSLagOn = 0;
static thread_local double _esSSLagT = 0.0;
static thread_local int _esSSLagLive = -1; // the record it was read at

// the entry of the dose that pushed the current record (NULL: none did)
static inline esSSLagRegT *esSSLagRegOf(rx_solving_options_ind *ind) {
  int i = -1 - ind->idx;
  if (ind->idx >= 0 || i >= ind->extraDoseN[0]) return NULL;
  for (int j = _esSSLagRegN; j--;) {
    esSSLagRegT *r = &_esSSLagReg[j];
    if (r->id == ind->id && i >= r->idx0 && i < r->idx1 &&
        ind->extraDoseTime[r->idx0] == r->t0) return r;
  }
  return NULL;
}

extern "C" double _esSSLagTime(rx_solving_options_ind *ind, double t) {
  if (_esSSLagOn) return _esSSLagT;
  esSSLagRegT *r = esSSLagRegOf(ind);
  return r == NULL ? t : r->t;
}

// The raw record whose covariates alag() was read with while handleSS() runs, and for
// a record it pushed; -1 for any other
extern "C" int _esSSLagRec(rx_solving_options_ind *ind) {
  if (_esSSLagOn) return _esSSLagLive;
  esSSLagRegT *r = esSSLagRegOf(ind);
  return r == NULL ? -1 : r->rec;
}

// Arms the live time for the rest of handleSS(); registers the pushed records on exit
struct esSSLagScope {
  rx_solving_options_ind *ind;
  int extraN0;
  bool on = false;
  esSSLagScope(rx_solving_options_ind *i, int n0) : ind(i), extraN0(n0) {}
  void arm(double t) {
    on = true;
    _esSSLagLive = ind->idx >= 0 && ind->idx < ind->n_all_times ? ind->ix[ind->idx] : -1;
    _esSSLagOn = 1;
    _esSSLagT = t;
  }
  ~esSSLagScope() {
    if (!on) return;
    _esSSLagOn = 0;
    int n1 = ind->extraDoseN[0];
    if (n1 <= extraN0) return;
    // a full table drops the oldest dose
    if (_esSSLagRegN == ES_SS_NREG) {
      memmove(_esSSLagReg, _esSSLagReg + 1, (ES_SS_NREG - 1) * sizeof(esSSLagRegT));
      _esSSLagRegN--;
    }
    esSSLagRegT *r = &_esSSLagReg[_esSSLagRegN++];
    r->id = ind->id;
    r->idx0 = extraN0;
    r->idx1 = n1;
    r->t0 = ind->extraDoseTime[extraN0];
    r->t = _esSSLagT;
    r->rec = _esSSLagLive;
  }
};

static inline void esSSLiveClear(void) {
  _esSSDurOffCmt = -1; _esSSRateOffCmt = -1; _esSSFOffCmt = -1; _esSSDDurOffCmt = -1;
  _esSSOffN = 0; _esSSIdx0 = _esSSIdx1 = 0; _esSSActive = -1; _esSSRec = INT_MIN;
}

// Disarm every armed ss dose (keep = 0), or only those with no stop left (keep = 1).
extern "C" void _esSSClear(int keep) {
  int k = 0, np = _rxEsNParam;
  if (keep) {
    for (int j = 0; j < _esSSRegN; j++) {
      if (_esSSReg[j].offN <= 0) continue;
      if (k != j) {
        _esSSReg[k] = _esSSReg[j];
        if (_esSSdFAllS.p != NULL && np > 0) {
          memcpy(_esSSdFAllS.p + k * np, _esSSdFAllS.p + j * np, np * sizeof(double));
        }
      }
      k++;
    }
  }
  _esSSRegN = k;
  if (!keep) _esSSLagRegN = 0;
  esSSLiveClear();
}

// The pushed stops ignored from place n0 of ind->ignoredDoses on (a compartment was turned off) are not to come: an
// armed ss dose has that many fewer.  Its infusions that start later keep their sensitivities.
extern "C" void _esSSCancelled(rx_solving_options_ind *ind, int n0) {
  for (int k = n0; k < ind->ignoredDosesN[0]; ++k) {
    const int i = -1 - ind->ignoredDoses[k];
    for (int j = _esSSRegN; j--;) {
      esSSReg *r = &_esSSReg[j];
      if (i < r->idx0 || i >= r->idx1) continue;
      r->offN--;
      break;
    }
  }
  esSSLiveClear();
}

// Load the armed ss dose that pushed this extra record into the live markers;
// 0 (and no live marker) for any other record.
extern "C" int _esSSSelect(rx_solving_options_ind *ind) {
  esSSLiveClear();
  if (ind->idx >= 0) return 0;
  int i = -1 - ind->idx;
  for (int j = _esSSRegN; j--;) {
    esSSReg *r = &_esSSReg[j];
    if (i < r->idx0 || i >= r->idx1 || r->offN <= 0) continue;
    _esSSDurOffCmt = r->durCmt; _esSSRateOffCmt = r->rateCmt;
    _esSSFOffCmt = r->fCmt; _esSSDDurOffCmt = r->ddurCmt;
    _esSSOffN = r->offN; _esSSIdx0 = r->idx0; _esSSIdx1 = r->idx1; _esSSRec = r->rec;
    _esSSAmt = r->amt; _esSSFDur = r->fdur; _esSSFT0 = r->ft0; _esSSF = r->f;
    _esSSdF = _esSSdFAllS.p + j * _rxEsNParam;
    _esSSActive = j;
    return 1;
  }
  return 0;
}

// Save the live stop count and markers back to the loaded ss dose.
extern "C" void _esSSStore(void) {
  if (_esSSActive < 0) return;
  esSSReg *r = &_esSSReg[_esSSActive];
  r->offN = _esSSOffN;
  r->durCmt = _esSSDurOffCmt; r->rateCmt = _esSSRateOffCmt;
  r->fCmt = _esSSFOffCmt; r->ddurCmt = _esSSDDurOffCmt;
  esSSLiveClear();
}

// Arm the marker of the pushed steady-state stops of an infusion (kind of its ON
// record infBixds) for the records handleSS() pushed since extraN0: a fixed rate
// (F moves the stop t0 + F*D, raw D = dur/F, dur the F-scaled window), a fixed
// duration, a modeled dur() or a modeled rate().  handle_evid applies each stop's
// sensitivity jump; the count is the number of pushed stops (negative rates).
// number of stops (negative rates) into cmt among the extra doses from extraN0
static inline int esSSCountOffs(rx_solving_options_ind *ind, int cmt, int extraN0) {
  int n = 0;
  for (int j = extraN0; j < ind->extraDoseN[0]; j++) {
    int w, c, w100, wI, w0;
    getWh(ind->extraDoseEvid[j], &w, &c, &w100, &wI, &w0);
    // a -0 stop is a window of an f() = 0 fixed duration (ssInfDurRates())
    if (c == cmt && std::signbit(ind->extraDoseDose[j])) n++;
  }
  return n;
}

// Make room for one more armed ss dose with np-wide dF rows; 0 on failure.
static inline int esSSRegReserve(int np) {
  if (_esSSdFAllS.n != np) {
    // the rows are np wide: a new width starts an empty table
    double *tmp = (double*) rxMemRealloc(fixed, _esSSdFAllS.p,
                                         (size_t)ES_SS_NREG * (np > 0 ? np : 1) * sizeof(double));
    if (tmp == NULL) return 0;
    _esSSdFAllS.p = tmp;
    _esSSdFAllS.n = np;
    _esSSRegN = 0;
  }
  // a full table drops the oldest armed dose
  if (_esSSRegN == ES_SS_NREG) {
    memmove(_esSSReg, _esSSReg + 1, (ES_SS_NREG - 1) * sizeof(esSSReg));
    memmove(_esSSdFAllS.p, _esSSdFAllS.p + np, (size_t)(ES_SS_NREG - 1) * np * sizeof(double));
    _esSSRegN--;
  }
  return 1;
}

// The integration of a steady-state cycle reads the covariates of the dose's own
// record, as linCmt() and doseAtRecord do; by time alone a record sharing the
// dose's time supplied them.  f(), rate(), dur() and alag() keep their own read
// times.  Sorted position of that record while handleSS() runs, else -1.
static thread_local int rxSsCovRec = -1;

// f() and its derivatives of the steady-state dose handleSS() runs, read as the
// solve reads that dose's f() (rxReadAt::dose())
struct ssFRead : ssFAtLag {
  explicit ssFRead(rx_solving_options_ind *i) : ssFAtLag(i) {
    if (rxSsCovRec >= 0) dose(ind->ix[rxSsCovRec]);
  }
};

// amt times f() of that dose at time tF, read where esSSFilldF() reads its derivatives
static inline double ssReadAmt(rx_solving_options_ind *ind, int id, int cmt, double amt, double tF,
                               double *yp) {
  ssFRead atRec(ind);
  return getAmt(ind, id, cmt, amt, tF, yp);
}

// Fill dFr with the cmt row of dF/dp (zero without dF) read at time tF; 0 on failure.
static inline int esSSFilldF(rx_solving_options_ind *ind, int id, int cmt, double tF,
                             double *yp, double *dFr) {
  int ns = _rxEsNState, np = _rxEsNParam;
  for (int p = 0; p < np; p++) dFr[p] = 0.0;
  if (dFEs == NULL || cmt >= ns || np <= 0) return 1;
  double *fb = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  if (fb == NULL) return 0;
  {
    ssFRead atRec(ind);
    dFEs(id, tF, yp, fb);
  }
  for (int p = 0; p < np; p++) dFr[p] = fb[cmt * np + p];
  esSSRecordDF(ind, id, cmt, tF, yp, dFr, 0);
  free(fb);
  return 1;
}

// The registered dose r: dose infBixds into cmt (infusion kind whI), its f(), stop time dur after t0
static inline void esSSRegSet(rx_solving_options_ind *ind, esSSReg *r, int infBixds, int cmt, int whI,
                              double f, double dur, double t0) {
  r->durCmt = whI == EVIDF_MODEL_DUR_ON ? cmt : -1;
  r->rateCmt = whI == EVIDF_MODEL_RATE_ON ? cmt : -1;
  r->ddurCmt = whI == EVIDF_INF_DUR ? cmt : -1;
  r->fCmt = (whI == EVIDF_INF_RATE && dFEs != NULL && f != 0.0) ? cmt : -1;
  r->rec = ind->idose[infBixds];
  // a fixed duration keeps its raw rate amt/dur, so the forcing does not divide by f()
  r->amt = whI == EVIDF_INF_DUR ? getDose(ind, ind->idose[infBixds]) : ind->curDoseS[cmt];
  r->f = f;
  r->fdur = f != 0.0 ? dur / f : 0.0;
  // a lagged fixed duration's windows read f() at its lagged start, as armSSOffs() does
  r->ft0 = r->ddurCmt >= 0 ? t0 + ind->ssFOff : t0;
}

// Returns the index it registered the dose at, -1 when it registered none.  yF:
// the state the dose's start read f() and dF/dp at (yp for a fixed rate, which keeps
// none), so its stop removes the forcing the start added (#2810, #2777).
static inline int armSSOffs(rx_solving_options_ind *ind, int id, int infBixds,
                            int extraN0, double dur, double t0, double xout,
                            double *yp, double *yF) {
  if (!_esOn()) return -1;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, ind->idose[infBixds]), &wh, &cmt, &wh100, &whI, &wh0);
  int n = esSSCountOffs(ind, cmt, extraN0);
  if (n == 0) return -1;
  int np = _rxEsNParam;
  if (!esSSRegReserve(np)) return -1;
  int k = _esSSRegN;
  esSSReg *r = &_esSSReg[k];
  // f() of a lagged data-duration infusion is read at its lagged start (ind->ssFOff)
  double tF = ind->ssFLag ? t0 + ind->ssFOff : xout;
  // at the start's record (the cycles may end at the stop's) and with the dose history
  // it read f() with: the dose may be counted by now
  int oIdx = ind->idx, pos = getSortedPosition(ind, ind->idose[infBixds]);
  int hist = _esOnHistIn(ind, pos);
  ind->idx = pos;
  int ok = esSSFilldF(ind, id, cmt, tF, yF, _esSSdFAllS.p + k * np);
  double f = ok ? ssReadAmt(ind, id, cmt, 1.0, tF, yF) : 0.0;
  ind->idx = oIdx;
  _esOnHistOut(ind, hist);
  if (!ok) return -1;
  r->offN = n;
  r->idx0 = extraN0;
  r->idx1 = ind->extraDoseN[0];
  esSSRegSet(ind, r, infBixds, cmt, whI, f, dur, t0);
  _esSSRegN++;
  return k;
}

// Whether the cmt row (n values from off) of the derivative table fn, read at tF, is nonzero.
static inline int esSSFullIiRowMoves(rx_solving_options_ind *ind, t_dF fn, size_t size,
                                     size_t off, int n, int id, double tF, double *yp) {
  if (fn == NULL || n <= 0) return 0;
  double *b = (double*) rxMemCalloc(fixed, size, sizeof(double));
  if (b == NULL) return 1;
  {
    ssFRead atRec(ind);
    fn(id, tF, yp, b);
  }
  int ret = 0;
  for (int k = 0; k < n && !ret; k++) ret = b[off + k] != 0.0;
  free(b);
  return ret;
}

// Whether f() of cmt has a nonzero first (dFr, np values), second or third derivative at tF.
static inline int esSSFullIiFMoves(rx_solving_options_ind *ind, int id, int cmt, double tF,
                                   double *yp, const double *dFr) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2, n3 = _rxEsNParam3;
  if (cmt < 0 || cmt >= ns) return 0;
  for (int p = 0; p < np; p++) if (dFr[p] != 0.0) return 1;
  size_t n12 = (size_t)np * np2;
  return esSSFullIiRowMoves(ind, d2FEs, (size_t)ns * n12, cmt * n12, (int)n12, id, tF, yp) ||
    esSSFullIiRowMoves(ind, d3FEs, _esEv3Size(ns, np, n3), (size_t)cmt * n3, n3, id, tF, yp);
}

// A steady-state data-duration infusion whose duration equals its interval runs as a
// constant rate R (handleSSinf8): turn on its forcing (R/F)*dF/dp, with f() read at tF
// as armSSOffs() reads it, before it reaches steady state (rxode2#2299); higher orders
// are refused.  Fills f and dFr (np values); 0 when there is no forcing to add.
static inline int esSSFullIiForceOn(rx_solving_options_ind *ind, int id, int cmt, int neq0,
                                    double tF, double R, double *yp, double *IR, double *f,
                                    double *dFr) {
  int ns = _rxEsNState, np = _rxEsNParam;
  if (!_esOn() || np <= 0 || dFEs == NULL || cmt < 0 || cmt >= ns || !_esDense(neq0)) return 0;
  if (!esSSFilldF(ind, id, cmt, tF, yp, dFr)) {
    rxSolverFail(ind);  // out of memory: fail rather than drop the forcing
    return 0;
  }
  // the constant rate opens no second-order window: refuse, before adding anything,
  // when this compartment's f() moves with a parameter
  if (_rxEsNParam2 > 0 && esSSFullIiFMoves(ind, id, cmt, tF, yp, dFr)) {
    rxErrSetExt(ind, rxExtErrEsSsFullIi);
    return 0;
  }
  *f = ssReadAmt(ind, id, cmt, 1.0, tF, yp);
  if (*f == 0.0) return 0;
  for (int p = 0; p < np; p++) IR[ns + p * ns + cmt] += (R / *f) * dFr[p];
  return 1;
}

// Owns the dF/dp row of a dur = ii infusion for the rest of handleSS()
struct esSSFullIiBuf {
  double *p = NULL;
  ~esSSFullIiBuf() { free(p); }
};

// Arm the pushed stop of that infusion so it removes the same forcing: the
// registered row and F are the ones esSSFullIiForceOn() added.  A stop that cannot
// be armed would leave the forcing on, so the subject fails instead.
static inline void esSSFullIiArm(rx_solving_options_ind *ind, int id, int infBixds, int extraN0,
                                 double dur, double t0, double xout, double *yp, double f,
                                 const double *dFr) {
  int k = armSSOffs(ind, id, infBixds, extraN0, dur, t0, xout, yp, yp);
  if (k < 0) {
    rxSolverFail(ind);
    return;
  }
  _esSSReg[k].f = f;
  memcpy(_esSSdFAllS.p + k * _rxEsNParam, dFr, _rxEsNParam * sizeof(double));
}

// Third-order (Phase H1) calcSens3 parameter count.  Set via its own setter
// (`_rxode2_setEventSensNParam3`) rather than widening `_rxEsNParam`
// dims -- same rationale as `_rxEsUseCalcJac`'s dedicated setter (added
// after the original dims setter shipped; a new arg would break the
// existing 4-arg call sites).
// When 1, handle_evid's dtau/lag jump row sources its Jacobian column from
// `calc_jac` instead of the sensitivity rows of `dydt` -- needed for
// matExp()/indLin() models, whose compiled `dydt()` is a no-op stub (the
// primal system is solved by matrix-exponential propagation, not RHS
// evaluation), which otherwise makes that row silently always zero. Set
// alongside the dims from R (`.rxSetEventSensDims()`/`rxEventSensLoadModel()`)
// based on the model's `mv$indLin`.
// Pruned sensitivity layout of the installed model (see _esDense() in
// rxode2parseHandleEvid.h): per physical state k < _rxEsPrN, its kept
// sensitivity compartments _rxEsPrCmt[_rxEsPrOff[k] .. _rxEsPrOff[k + 1]).
// NULL = the dense nState + p*nState + k layout.  The arrays live in a
// registry keyed by the model prefix (never freed, so saved shapes stay valid);
// R registers them before an install, and rxode2EventSensLoad() looks the
// model up, so C-side installs (nlmixr2est's swaps) get the right layout.
// _rxEsSym > 0: the second-order sensitivity states are a symmetric grid of _rxEsSym kept
// pairs per state; _rxEsSymTab[p * nParam2 + q] is the kept pair's ordinal (-1 dropped).
// A pruned second-order block (first order dense): _rxEsI2[o * nState + k] is the
// compartment of (kept pair o, state k), -1 for a pruned state; _rxEsI2Need is
// the compartment count through it and _rxEsI2Ns its state count.  NULL: the
// stride-nState pair layout.

typedef struct rxEsPrEntry {
  std::string prefix;
  int n;
  std::vector<int> sym; // empty: full grid; else the kept-pair count, then the table (see _rxEsSym)
  std::vector<int> i2;  // empty: stride layout; else the pruned second-order map (see _rxEsI2)
  std::vector<int> off, cmt;
} rxEsPrEntry;
static std::vector<rxEsPrEntry*> _rxEsPrReg;

static rxEsPrEntry *_rxEsPrFind(const char *prefix) {
  for (size_t i = _rxEsPrReg.size(); i--;) {
    if (_rxEsPrReg[i]->prefix == prefix) return _rxEsPrReg[i];
  }
  return NULL;
}

static void _rxEsI2Install(const rxEsPrEntry *e) {
  _rxEsI2 = NULL;
  _rxEsI2Need = 0;
  _rxEsI2Ns = 0;
  if (e == NULL || e->i2.empty()) return;
  _rxEsI2 = e->i2.data();
  _rxEsI2Ns = (int)(e->i2.size() / e->sym[0]);
  for (size_t i = 0; i < e->i2.size(); i++) {
    if (e->i2[i] >= _rxEsI2Need) _rxEsI2Need = e->i2[i] + 1;
  }
}

static void _rxEsPrInstall(const rxEsPrEntry *e) {
  rxEsUseInstalled();
  _rxEsI2Install(e);
  if (e == NULL) {
    _rxEsPrN = 0;
    _rxEsPrOff = NULL;
    _rxEsPrCmt = NULL;
    _rxEsSym = 0;
    _rxEsSymTab = NULL;
    return;
  }
  _rxEsPrN = e->n;
  _rxEsPrOff = (e->n == 0) ? NULL : e->off.data();
  _rxEsPrCmt = (e->n == 0) ? NULL : e->cmt.data();
  _rxEsSym = e->sym.empty() ? 0 : e->sym[0];
  _rxEsSymTab = e->sym.empty() ? NULL : e->sym.data() + 1;
}

// off/cmt form a valid layout: off[0] == 0, nondecreasing, off[n] == nc.
static bool _rxEsPrValid(const int *o, int n, int nc) {
  if (n < 1 || o[0] != 0 || o[n] != nc) return false;
  for (int k = 0; k < n; k++) {
    if (o[k] > o[k + 1]) return false;
  }
  return true;
}

static bool _rxEsPrSame(const rxEsPrEntry *e, const int *o, int n, const int *c, int nc, const std::vector<int> &sym,
                        const std::vector<int> &i2) {
  return e != NULL && e->n == n && e->sym == sym && e->i2 == i2 && e->off == std::vector<int>(o, o + n + 1) &&
    e->cmt == std::vector<int>(c, c + nc);
}

// Append a new registry entry (n = 0 is dense), built fully before it is
// published; NULL when out of memory.
static rxEsPrEntry *_rxEsPrAdd(const char *p, const int *o, int n, const int *c, int nc, const std::vector<int> &sym,
                               const std::vector<int> &i2) {
  rxEsPrEntry *ne = NULL;
  try {
    ne = new rxEsPrEntry();
    ne->prefix = p;
    ne->n = n;
    rxMemAssign(fixed, ne->sym, sym.begin(), sym.end());
    rxMemAssign(fixed, ne->i2, i2.begin(), i2.end());
    if (n > 0) {
      rxMemAssign(fixed, ne->off, o, o + n + 1);
      rxMemAssign(fixed, ne->cmt, c, c + nc);
    }
    _rxEsPrReg.push_back(ne);
  } catch (...) {
    return NULL;
  }
  return ne;
}

// The symmetric-grid table from R (kept-pair count, then the table); empty = full grid.
// A list(table, map) also carries a pruned second-order map (see _rxEsI2).
// Fills sym and i2; false when out of memory.
static bool _rxEsSymFromSEXP(SEXP symS, std::vector<int> &sym, std::vector<int> &i2) {
  SEXP mapS = R_NilValue;
  if (TYPEOF(symS) == VECSXP && Rf_length(symS) == 2) {
    mapS = VECTOR_ELT(symS, 1);
    symS = VECTOR_ELT(symS, 0);
  }
  if (TYPEOF(symS) == INTSXP && Rf_length(symS) > 1 && INTEGER(symS)[0] > 0) {
    try {
      rxMemAssign(fixed, sym, INTEGER(symS), INTEGER(symS) + Rf_length(symS));
      // one entry per (kept pair, state)
      if (TYPEOF(mapS) == INTSXP && Rf_length(mapS) > 0 && Rf_length(mapS) % sym[0] == 0) {
        rxMemAssign(fixed, i2, INTEGER(mapS), INTEGER(mapS) + Rf_length(mapS));
      }
    } catch (...) {
      return false;
    }
  }
  return true;
}

// Install a dense layout; a known pruned or differently-symmetric prefix gets
// a dense entry so later lookups see it.  false when out of memory.
static bool _rxEsPrInstallDense(const char *p, rxEsPrEntry *e, const std::vector<int> &sym,
                                const std::vector<int> &i2) {
  bool add = (e == NULL) ? !sym.empty() : (e->n != 0 || e->sym != sym || e->i2 != i2);
  if (add) {
    e = _rxEsPrAdd(p, NULL, 0, NULL, 0, sym, i2);
    if (e == NULL) return false;
  }
  _rxEsPrInstall(e);
  return true;
}

// Register and install; returns an error message or NULL.  Keeps the vector
// local so no (Rf_error) long-jumps past its destructor.
static const char *_rxEsPrSet(const char *p, SEXP off, SEXP cmt, SEXP symS) {
  std::vector<int> sym, i2;
  if (!_rxEsSymFromSEXP(symS, sym, i2)) return "[eventSensSetPruned]: out of memory";
  rxEsPrEntry *e = _rxEsPrFind(p);
  if (Rf_isNull(off)) {
    return _rxEsPrInstallDense(p, e, sym, i2) ? NULL : "[eventSensSetPruned]: out of memory";
  }
  int n = Rf_length(off) - 1, nc = Rf_length(cmt);
  const int *o = INTEGER(off), *c = INTEGER(cmt);
  if (!_rxEsPrValid(o, n, nc)) return "[eventSensSetPruned]: bad layout";
  if (!_rxEsPrSame(e, o, n, c, nc, sym, i2)) {
    e = _rxEsPrAdd(p, o, n, c, nc, sym, i2);
    if (e == NULL) return "[eventSensSetPruned]: out of memory";
  }
  _rxEsPrInstall(e);
  return NULL;
}

// Register (and install) a model's pruned layout and symmetric-grid table sym
// (see _rxEsSym; empty = full grid); off = NULL means dense.  A changed layout for a known prefix
// gets a new entry, the old one is kept (saved shapes may point at it).
extern "C" SEXP _rxode2_eventSensSetPruned(SEXP prefix, SEXP off, SEXP cmt, SEXP symS) {
  bool dense = Rf_isNull(off);
  if (TYPEOF(prefix) != STRSXP || Rf_length(prefix) < 1 ||
      (!dense && (TYPEOF(off) != INTSXP || TYPEOF(cmt) != INTSXP))) {
    (Rf_error)("[eventSensSetPruned]: bad arguments");
  }
  const char *err = _rxEsPrSet(CHAR(STRING_ELT(prefix, 0)), off, cmt, symS);
  if (err != NULL) (Rf_error)("%s", err);
  return R_NilValue;
}

// Aliases exposed to handle_evid (extern in rxode2.h).  Distinct names from the
// local `dydt`/`dLag` globals so the widely-used `dydt` identifier is not shadowed
// in the many TUs that include handle_evid.  Point at the model functions in
// rxUpdateFuns().
// Phase H1's dtau/lag row: d(F)/dq (q in calcSens2's index space) and the
// total derivative of the physical right-hand side d(f_k)/dq (dLagJac).
// Safety guard for the dtau/lag row's 2nd-order piece: nonzero at (cmt,q)
// means q ALSO drives this alag, the case not yet handled (see
// `.rxEventSensDerivs()`'s "lagQ" table).
// Modeled-DUR continuous-forcing 2nd-order piece: d(dur)/dq (q in calcSens2's
// index space), avoiding a calcSens2-position -> calcSens-position
// cross-index map (see `.rxEventSensDerivs()`'s "durQ" table).
// Moving mtime() tables (`.rxEventSensDerivs()`'s "mt"; see _esMtJump()).
// The model the installed shape belongs to, by its dydt (rxode2EventSensLoad()); NULL is the installed model, as
// rxSolve() sets the dims for the model it solves.  Kept apart from dydtEs, which rxUpdateFuns() rewrites.

extern "C" SEXP _rxode2_setEventSensDims(SEXP active, SEXP nState, SEXP nParam, SEXP nParam2) {
  rxEsUseInstalled();
  _rxEsActive = INTEGER(active)[0];
  _rxEsNState = INTEGER(nState)[0];
  _rxEsNParam = INTEGER(nParam)[0];
  _rxEsNParam2 = INTEGER(nParam2)[0];
  return R_NilValue;
}

extern "C" SEXP _rxode2_setEventSensUseCalcJac(SEXP useCalcJac) {
  rxEsUseInstalled();
  _rxEsUseCalcJac = INTEGER(useCalcJac)[0];
  return R_NilValue;
}

extern "C" SEXP _rxode2_setEventSensNParam3(SEXP nParam3) {
  rxEsUseInstalled();
  _rxEsNParam3 = INTEGER(nParam3)[0];
  return R_NilValue;
}

// C-callable (R_RegisterCCallable) for downstream packages (e.g. nlmixr2est's
// FOCEi) that solve a sensitivity model directly through ind_solve() without
// going through R's rxSolve()/.rxSetEventSensDims().  Points rxode2's event
// ("jump") sensitivity globals -- the dosing-derivative function pointers and
// the runtime dims -- at the supplied model (its `trans` vector) and activates
// the jumps.  The handle_evid jump blocks are additionally guarded by a
// compartment-count bound (<= neq), so leaving this active while solving a
// smaller model (no sensitivity compartments, e.g. the FOCEi pred model) is
// safe: those solves skip the injection automatically.
extern "C" void rxCompileJoinPendingC(SEXP trans);
extern "C" void rxode2EventSensLoad(SEXP trans, int active, int nState, int nParam, int nParam2) {
  rxCompileJoinPendingC(trans); // its library must be in place (R/compileAsync.R)
  rxEsUseInstalled();
  const char *lib = CHAR(STRING_ELT(trans, 0));
  const char *prefix = CHAR(STRING_ELT(trans, 2));
  const char *s_dydt = CHAR(STRING_ELT(trans, 3));
  const char *s_DUR = CHAR(STRING_ELT(trans, 17));
  char nm[300];
  dydtEs = (t_dydt) R_GetCCallable(lib, s_dydt);
  _rxEsOwner = dydtEs;
  _rxEsG.es_jacSrc = NULL;
  calcJacEs = (t_calc_jac) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 4)));
  durEsFn = (t_DUR) R_GetCCallable(lib, s_DUR);
  snprintf(nm, 300, "%sdLag", prefix);  dLagEs  = (t_dLag)  R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdF", prefix);    dFEs    = (t_dF)    R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdRate", prefix); dRateEs = (t_dRate) R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdDur", prefix);  dDurEs  = (t_dDur)  R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sd2F", prefix);   d2FEs   = (t_dF)    R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sd2Lag", prefix); d2LagEs = (t_dLag)  R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sd2Rate", prefix);d2RateEs= (t_dRate) R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sd2Dur", prefix); d2DurEs = (t_dDur)  R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sd3F", prefix);   d3FEs   = (t_dF)    R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdFQ", prefix);   dFQEs   = (t_dF)    R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdLagJac", prefix); dLagJacEs = (t_dLag) R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdLagQ", prefix); dLagQEs = (t_dLag) R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdDurQ", prefix); dDurQEs = (t_dDur) R_GetCCallable(lib, nm);
  snprintf(nm, 300, "%sdMt", prefix); dMtEs = (t_dLag) R_GetCCallable(lib, nm);
  _rxEsActive = active;
  _rxEsNState = nState;
  _rxEsNParam = nParam;
  _rxEsNParam2 = nParam2;
  // the pruned jump layout registered for this model, if any
  rxEsPrEntry *e = _rxEsPrFind(prefix);
  _rxEsPrInstall(e);
}

// Toggle only the active flag (cheap; for bracketing or for turning the jumps
// off after a run).  Pointers/dims are preserved.
extern "C" void rxode2EventSensSetActive(int active) {
  rxEsUseInstalled();
  _rxEsActive = active;
}

// R .Call wrapper around rxode2EventSensLoad, so a downstream package's R code
// (e.g. nlmixr2est's FOCEi) can point the event-sensitivity globals at a
// sensitivity model just before handing off to a direct C++ solve loop.
extern "C" SEXP _rxode2_eventSensLoad(SEXP trans, SEXP active, SEXP nState,
                                      SEXP nParam, SEXP nParam2) {
  rxode2EventSensLoad(trans, INTEGER(active)[0], INTEGER(nState)[0],
                      INTEGER(nParam)[0], INTEGER(nParam2)[0]);
  return R_NilValue;
}

////////////////////////////////////////////////////////////////////////
// Event-sensitivity shape: function-pointer-table API (issue #1169)
//
// A "shape" is everything that describes one model's event ("jump")
// sensitivities: the six dims above plus the model's dosing-derivative function
// pointers.  Downstream packages (nlmixr2est's FOCEi) solve several peer models
// -- pred, inner, augmented outer -- through ONE shared solve pool, each with a
// different shape, so a swap has to install the batch's shape and restore the
// previous one afterwards.  These entry points make that a self-contained C++
// batch boundary with no R round trip (which is not usable there: installing
// from R can repoint rxode2's global model pointer while the pool solve is
// live).  The shape is saved into a caller-owned opaque buffer rather than a
// published struct, so its layout stays rxode2's business.
//
// The installed shape is shared by every thread and read inside the OpenMP solve
// loops, so install and restore only at batch boundaries -- never from inside a
// parallel region.  A loop that needs a second shape uses
// rxode2EventSensThreadShape().
////////////////////////////////////////////////////////////////////////

// Stamped into every saved buffer and checked on restore, so a buffer that did
// not come from rxode2EventSensShapeSave() -- a corrupted one, or one saved by a
// different rxode2 build whose layout has moved -- is rejected instead of
// installed as live function pointers.  Bump when rxEsShape changes.
#define RX_ES_SHAPE_MAGIC 0x72455337  /* "rES7" */

// dydt of the model rxSolve_() replaced with its Jacobian model (same layout),
// so a caller still solving with the original dydt keeps the analytic Jacobian
static t_dydt rxJacSrcDydt = NULL;

// 1 when buf holds a shape saved by this build (memcpy'd, so no alignment is needed)
static int rxEsShapeRead(const void *buf, int bufSize, rxEsShape *s) {
  if (buf == NULL || bufSize < (int) sizeof(rxEsShape)) return 0;
  memcpy(s, buf, sizeof(rxEsShape));
  return s->magic == RX_ES_SHAPE_MAGIC && s->size == (int) sizeof(rxEsShape);
}

// Bytes a caller must allocate for one saved shape.
extern "C" int rxode2EventSensShapeSize(void) {
  return (int) sizeof(rxEsShape);
}

// Snapshot the installed shape into `buf`, whose capacity is `bufSize` bytes.
// Returns 1 on success, 0 if `buf` is NULL or too small (nothing is written --
// the callee cannot otherwise tell, and a short buffer would be a silent
// out-of-bounds write).  memcpy'd, so `buf` needs no particular alignment.
extern "C" int rxode2EventSensShapeSave(void *buf, int bufSize) {
  if (buf == NULL || bufSize < (int) sizeof(rxEsShape)) return 0;
  rxEsShape s = _rxEsG;
  s.magic = RX_ES_SHAPE_MAGIC;
  s.size = (int) sizeof(rxEsShape);
  // a restored shape keeps the source it was saved with
  if (rxJacSrcDydt != NULL && _rxEsG.es_dydtEs == dydt_global) s.es_jacSrc = rxJacSrcDydt;
  memcpy(buf, &s, sizeof(rxEsShape));
  return 1;
}

// Reinstall a shape previously written by rxode2EventSensShapeSave().  Rejects
// a buffer that does not carry this build's stamp rather than installing
// whatever bytes it holds as function pointers.  Returns 1 on success and 0 if
// the buffer was rejected (leaving the installed shape untouched); it never
// calls Rf_error, so a C++ caller holding the buffer in a local container is
// not longjmp'd past its destructor.
extern "C" int rxode2EventSensShapeRestore(const void *buf, int bufSize) {
  rxEsShape s;
  if (!rxEsShapeRead(buf, bufSize, &s)) return 0;
  rxEsUseInstalled();
  _rxEsG = s;
  return 1;
}

// Make the calling thread solve under a saved shape, leaving the installed one to every other thread; NULL goes back
// to the installed shape.  Unlike the batch entry points above this is safe inside a parallel region, so a caller's
// per-subject loop can alternate between models with different shapes.  Returns 0 for a rejected buffer (the thread
// keeps what it had).  Pair every set with a NULL on the same thread; sets do not nest (a second one replaces the
// first).  Installing a shape on the thread (the entry points above, or a model load) also ends it.
extern "C" int rxode2EventSensThreadShape(const void *buf, int bufSize) {
  static __thread rxEsShape own; // plain C storage, as _rxEsCur: no destructor (test-thread-local-dtor.R)
  if (buf == NULL) {
    _rxEsCur = &_rxEsG;
    return 1;
  }
  rxEsShape s; // a rejected buffer must not reach the shape the thread is on
  if (!rxEsShapeRead(buf, bufSize, &s)) return 0;
  // rxSolve()'s dims name no owner and another model may be installed by now: the owner is the one with the jump tables
  if (s.es_owner == NULL) s.es_owner = s.es_jacSrc != NULL ? s.es_jacSrc : s.es_dydtEs;
  own = s;
  _rxEsCur = &own;
  return 1;
}

// rxode2EventSensLoad plus the two dims that setter predates (nParam3,
// useCalcJac); the C equivalent of R's rxEventSensLoadModel().
extern "C" void rxode2EventSensLoadFull(SEXP trans, int active, int nState,
                                        int nParam, int nParam2, int nParam3,
                                        int useCalcJac) {
  rxode2EventSensLoad(trans, active, nState, nParam, nParam2);
  _rxEsNParam3 = nParam3;
  _rxEsUseCalcJac = useCalcJac;
}

// Read the installed dims (any pointer may be NULL to skip it), whatever shape this thread solves under.  Pair with
// rxode2EventSensSetDims() when only the dims change between peers -- use the
// shape save/restore when the models differ, since the dosing-derivative
// function pointers differ with them.
extern "C" void rxode2EventSensGetDims(int *active, int *nState, int *nParam,
                                       int *nParam2, int *nParam3,
                                       int *useCalcJac) {
  if (active != NULL) *active = _rxEsG.es_Active;
  if (nState != NULL) *nState = _rxEsG.es_NState;
  if (nParam != NULL) *nParam = _rxEsG.es_NParam;
  if (nParam2 != NULL) *nParam2 = _rxEsG.es_NParam2;
  if (nParam3 != NULL) *nParam3 = _rxEsG.es_NParam3;
  if (useCalcJac != NULL) *useCalcJac = _rxEsG.es_UseCalcJac;
}

// Set all six dims at once, leaving the function pointers alone.
extern "C" void rxode2EventSensSetDims(int active, int nState, int nParam,
                                       int nParam2, int nParam3,
                                       int useCalcJac) {
  rxEsUseInstalled();
  _rxEsActive = active;
  _rxEsNState = nState;
  _rxEsNParam = nParam;
  _rxEsNParam2 = nParam2;
  _rxEsNParam3 = nParam3;
  _rxEsUseCalcJac = useCalcJac;
}

// Turn the jump injection off and zero the dims (C equivalent of R's
// rxEventSensDeactivate()).  Function pointers and the pruned jump layout are
// preserved, so a later rxode2EventSensSetDims() can turn the same model back
// on; installing another model goes through rxode2EventSensLoad().
extern "C" void rxode2EventSensDeactivate(void) {
  rxEsUseInstalled();
  _rxEsActive = 0;
  _rxEsNState = 0;
  _rxEsNParam = 0;
  _rxEsNParam2 = 0;
  _rxEsNParam3 = 0;
  _rxEsUseCalcJac = 0;
  _rxEsSym = 0;
  _rxEsSymTab = NULL;
  _rxEsI2 = NULL;
  _rxEsI2Need = 0;
  _rxEsI2Ns = 0;
}

// R .Call wrappers around the entry points above, so the R side
// (rxEventSensLoadModel() / rxEventSensDeactivate() / .rxSetEventSensDims())
// and the C API drive the same code.
extern "C" SEXP _rxode2_eventSensLoadFull(SEXP trans, SEXP active, SEXP nState,
                                          SEXP nParam, SEXP nParam2,
                                          SEXP nParam3, SEXP useCalcJac) {
  rxode2EventSensLoadFull(trans, INTEGER(active)[0], INTEGER(nState)[0],
                          INTEGER(nParam)[0], INTEGER(nParam2)[0],
                          INTEGER(nParam3)[0], INTEGER(useCalcJac)[0]);
  return R_NilValue;
}

extern "C" SEXP _rxode2_eventSensSetDims(SEXP active, SEXP nState, SEXP nParam,
                                         SEXP nParam2, SEXP nParam3,
                                         SEXP useCalcJac) {
  rxEsUseInstalled();
  _rxEsOwner = NULL; // rxSolve()'s dims, for the model it installs
  rxode2EventSensSetDims(INTEGER(active)[0], INTEGER(nState)[0],
                         INTEGER(nParam)[0], INTEGER(nParam2)[0],
                         INTEGER(nParam3)[0], INTEGER(useCalcJac)[0]);
  return R_NilValue;
}

extern "C" SEXP _rxode2_eventSensGetDims(void) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 6));
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 6));
  rxode2EventSensGetDims(INTEGER(ret), INTEGER(ret) + 1, INTEGER(ret) + 2,
                         INTEGER(ret) + 3, INTEGER(ret) + 4, INTEGER(ret) + 5);
  SET_STRING_ELT(nm, 0, Rf_mkChar("active"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("nState"));
  SET_STRING_ELT(nm, 2, Rf_mkChar("nParam"));
  SET_STRING_ELT(nm, 3, Rf_mkChar("nParam2"));
  SET_STRING_ELT(nm, 4, Rf_mkChar("nParam3"));
  SET_STRING_ELT(nm, 5, Rf_mkChar("useCalcJac"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  return ret;
}

extern "C" SEXP _rxode2_eventSensDeactivate(void) {
  rxode2EventSensDeactivate();
  return R_NilValue;
}

// Shape save/restore as an R raw vector.  The bytes are an internal snapshot
// (they hold live function pointers), so they are valid only within the session
// that produced them -- never serialize one.
extern "C" SEXP _rxode2_eventSensShapeSave(void) {
  rxProtect rx_protect;
  int n = rxode2EventSensShapeSize();
  SEXP ret = rx_protect.protect(Rf_allocVector(RAWSXP, n));
  rxode2EventSensShapeSave(RAW(ret), n);
  return ret;
}

extern "C" SEXP _rxode2_eventSensShapeRestore(SEXP buf) {
  if (TYPEOF(buf) != RAWSXP || Rf_xlength(buf) != rxode2EventSensShapeSize()) {
    (Rf_error)("[eventSensShapeRestore]: expected a raw vector of %d bytes",
               rxode2EventSensShapeSize());
  }
  if (!rxode2EventSensShapeRestore(RAW(buf), (int) Rf_xlength(buf))) {
    (Rf_error)("[eventSensShapeRestore]: not an event-sensitivity shape saved by this rxode2 build");
  }
  return R_NilValue;
}

t_update_inis update_inis = NULL;

t_dydt_liblsoda dydt_liblsoda = NULL;

// The liblsoda-style right-hand side of the model this thread is solving: ind_solve() sets it to the
// model it was given when that is not the installed one (a pool of models, as in nlmixr2est), so
// a solver that reaches the right-hand side through a trampoline (CVODE) integrates its own model
// and not the one loaded last.
static inline t_dydt_liblsoda rxCurDydtLiblsoda(void) {
  return rxDydtLlsSwap != NULL ? rxDydtLlsSwap : dydt_liblsoda;
}

t_jdum_lsoda jdum_lsoda = NULL;

t_get_solve get_solve = NULL;

t_assignFuns assignFuns=NULL;

// The call of the model that advances the linear compartments over
// (start, end] reads that interval's covariates, as an ODE solver
// integrating through it does: they are interpolated at its middle (locf
// the start record's, nocb the end record's, midpoint their mean), not read
// at the end record, whose own values start the next interval.  Returns
// whether it set the covariate time, which linCmtCovIntervalEnd() clears; a
// steady-state solve sets ssTime itself and is left alone.
static inline bool linCmtCovIntervalStart(rx_solving_options_ind *ind, double start, double end) {
  if (!ISNA(ind->ssTime) || !(end > start)) return false;
  ind->ssTime = 0.5*(start + end);
  return true;
}

static inline void linCmtCovIntervalEnd(rx_solving_options_ind *ind, bool set) {
  if (set) ind->ssTime = NA_REAL;
}

static inline void copyLinCmt(int *neq,
                              rx_solving_options_ind *ind, rx_solving_options *op,
                              double *yp) {
  if (op->numLin > 0) {
    // Here we are doing ODE solving OR only linear solving
    // save the values here
    std::copy(yp,
              yp + op->neq,
              ind->linCmtDummy);
    // preSolve() set (tprior, tout] to the interval just solved
    bool covInterval = linCmtCovIntervalStart(ind, ind->tprior, ind->tout);
    dydt(neq, ind->tout, ind->linCmtDummy, ind->linCmtDummy);
    linCmtCovIntervalEnd(ind, covInterval);
    std::copy(ind->linCmtSave,
              ind->linCmtSave + op->numLin + op->numLinSens,
              yp + op->linOffset);
  }
}

// Applies stateTrimU/stateTrimL; false when a state is still not finite after
// the trims (liblsoda and indLin carry a non-finite right-hand side on into the
// state without failing the step).
static inline bool trimStatesFinite(double *yp, rx_solving_options_ind *ind,
                                    rx_solving_options *op, rx_solve *rx) {
  int n = rxEffNeq(ind, op);
  if (R_FINITE(rx->stateTrimU)) {
    double top = fabs(rx->stateTrimU);
    for (int j = n; j--;) yp[j] = min(top, yp[j]);
  }
  if (R_FINITE(rx->stateTrimL)) {
    double bottom = rx->stateTrimL;
    for (int j = n; j--;) yp[j] = max(bottom, yp[j]);
  }
  for (int k = n; k--;) {
    if (!R_FINITE(yp[k])) return false;
  }
  return true;
}

// Record a failing subject's last accepted state (row ind->solvedIdx, when it
// is before the failing row `i`, which the solver may have integrated in place)
// and the state after the failed step, if known, for the diagnostics pushed
// with its reasons (rxode2#1805).  Only the ODE states are kept; under an
// nlmixr2est neqOverride they are labeled by position.
static inline void rxSolveDiagCaptureInd(rx_solving_options_ind *ind,
                                         rx_solving_options *op, int i,
                                         const double *yFail) {
  if (ind->solve == NULL || ind->n_all_times <= 0) return;
  int eff = rxEffNeq(ind, op);
  int named = eff == op->neq;
  int n = named ? op->neq - op->numLin - op->numLinSens - op->numLinCarry : eff;
  if (n <= 0) return;
  int k = ind->solvedIdx;
  const double *yAcc = NULL;
  double tAcc = NA_REAL;
  if (k >= 0 && k < i && k < ind->n_all_times) {
    yAcc = ind->solve + eff * k;
    if (ind->timeThread != NULL && ind->ix != NULL) {
      tAcc = ind->timeThread[ind->ix[k]];
    }
  }
  rxSolveDiagCapture(ind->id, n, named, tAcc, yAcc, yFail);
}

// The bool is unused: a failed subject's reasons are pushed after the solve,
// by par_solve() and ind_solve().
static inline void postSolve(int *neq, int *idid, int *rc, int *i, double *yp, const char** err_msg, int nerr, bool,
                             rx_solving_options_ind *ind, rx_solving_options *op, rx_solve *rx) {
  if (*idid <= 0) {
    if (err_msg != NULL) {
      int cid = -*idid-1;
      if (cid >= 0 && cid < nerr){
        // a NULL text: the solver reported this failure itself
        if (err_msg[cid] != NULL) {
          rxSolveWarnPush(ind->id, "IDID=%d, %s", *idid, err_msg[cid]);
        }
      }
      else {
        rxSolveWarnPush(ind->id, "IDID=%d, unhandled exception", *idid);
      }
    } else if (ind->err == 0) {
      // no IDID texts (cvode, indLin): name the failure here, as the err walk
      // only reports subjects with err set
      rxSolveWarnPush(ind->id, "solve error: %s", rxSolverFailText);
    }
    *rc = *idid;
    badSolveExitY(*i, yp);
  } else if (ind->err) {
    *rc = -2019;
    // Bad Solve => NA
    badSolveExitY(*i, yp);
  } else if (!trimStatesFinite(yp, ind, op, rx)) {
    rxSolverFail(ind);
    *rc = -2019;
    badSolveExitY(*i, yp);
  }
  ind->slvr_counter[0]++;
}

int global_jt = 2;
int global_mf = 22;
// calc_jac() has the block Jacobian of a sensitivity model (trans["jac"] == "coupled"): the columns of the plain
// states, for the implicit methods' block system (sensBlock.h) and nobody else, so global_jt stays 2
static bool rxJacBlock = false;
extern "C" int rxJacIsBlock(void) { return rxJacBlock; }
int global_debug = 0;

extern "C" void rxJacSrcSet(SEXP trans) {
  rxJacSrcDydt = NULL;
  if (TYPEOF(trans) != STRSXP || Rf_length(trans) < 4) return;
  rxJacSrcDydt = (t_dydt) R_GetCCallable(CHAR(STRING_ELT(trans, 0)),
                                         CHAR(STRING_ELT(trans, 3)));
}

// The analytic Jacobian of c_dydt, or NULL (a finite difference of c_dydt):
// calc_jac belongs to the model rxSolve_() set up, so a peer solved in its
// pool (nlmixr2est's odeSwapSolveInd) must not use it, and without df()/dy()
// lines it is an empty stub.  The by-name `dydt` is the installed model unless
// an ind_solve() swap routes it to a peer; then it is the peer's.
static inline t_calc_jac rxJacFor(t_dydt c_dydt) {
  if ((global_jt != 1 && !rxJacBlock) || calc_jac == NULL || c_dydt == NULL) return NULL;
  if ((c_dydt == dydt && rxDydtSwapN.load(std::memory_order_relaxed) != 0 &&
       rxDydtSwap != NULL) || c_dydt == rxDydtSwapState) {
    c_dydt = rxDydtSwap;
  }
  if (c_dydt == dydt || c_dydt == rxJacSrcDydt) return calc_jac;
  return NULL;
}

// lsoda's jt for the by-name dydt_lsoda_dum: a finite difference (2) while an
// ind_solve() swap routes it to a peer, whose layout jdum_lsoda does not share
static inline int rxLsodaJtFor(void) {
  if (rxDydtSwapN.load(std::memory_order_relaxed) != 0 && rxDydtLsodaSwap != NULL) return 2;
  return global_jt;
}

extern "C" int getRxBandMl();
extern "C" int getRxBandMu();
extern "C" int getRxBandN();

// Bands of single models (rxSetModelBand()), keyed by the model's dydt entry
// point, so a peer that an ind_solve() swap installs on a thread uses its own
// band; `lib` lets rxDynUnload() drop a model's entry before its address can
// be reused.  Written from R between solves; lookups take the mutex.
#define RX_BAND_MODELS 64
struct rxBandModelEntry {
  t_dydt dydt;
  std::string lib;
  int ml, mu, n;
};
static rxBandModelEntry rxBandModels[RX_BAND_MODELS];
static int rxBandModelsN = 0;
static std::mutex rxBandModelsMutex;
static std::atomic<int> rxBandModelsAny(0);
// the registered band of the installed model (dydt_global), refreshed when
// either changes; n = -1 when it has none
static std::atomic<int> rxBandInstMl(-1), rxBandInstMu(-1), rxBandInstN(-1);
// the registered band of the peer an ind_solve() swap installed on this thread
static thread_local int rxBandSwapMl = -1, rxBandSwapMu = -1, rxBandSwapN = -1;

static bool rxBandModelFind(t_dydt d, int *ml, int *mu, int *n) {
  if (d == NULL || rxBandModelsAny.load(std::memory_order_relaxed) == 0) return false;
  std::lock_guard<std::mutex> lock(rxBandModelsMutex);
  for (int i = 0; i < rxBandModelsN; i++) {
    if (rxBandModels[i].dydt == d) {
      *ml = rxBandModels[i].ml;
      *mu = rxBandModels[i].mu;
      *n = rxBandModels[i].n;
      return true;
    }
  }
  return false;
}

static void rxBandInstRefresh(void) {
  int ml = -1, mu = -1, n = -1;
  if (!rxBandModelFind(dydt_global, &ml, &mu, &n)) n = -1;
  rxBandInstMl.store(ml, std::memory_order_relaxed);
  rxBandInstMu.store(mu, std::memory_order_relaxed);
  rxBandInstN.store(n, std::memory_order_relaxed);
}

// The peer `d` an ind_solve() installs on this thread (NULL: none) takes its
// registered band
static void rxBandSwapSet(t_dydt d) {
  int ml = -1, mu = -1, n = -1;
  if (!rxBandModelFind(d, &ml, &mu, &n)) n = -1;
  rxBandSwapMl = ml;
  rxBandSwapMu = mu;
  rxBandSwapN = n;
}

static void rxBandModelRemove(int i) {
  rxBandModels[i] = rxBandModels[rxBandModelsN - 1];
  rxBandModels[rxBandModelsN - 1] = rxBandModelEntry();
  rxBandModelsN--;
}

// Drop the bands of the models in `lib` (rxDynUnload())
extern "C" void rxBandModelDrop(const char *lib) {
  {
    std::lock_guard<std::mutex> lock(rxBandModelsMutex);
    for (int i = rxBandModelsN - 1; i >= 0; i--) {
      if (rxBandModels[i].lib == lib) rxBandModelRemove(i);
    }
    rxBandModelsAny.store(rxBandModelsN, std::memory_order_relaxed);
  }
  rxBandInstRefresh();
}

// rxBandModelDrop() for R's bulk unload of orphan models; returns how many
// models keep a band
extern "C" SEXP _rxode2_rxBandModelDropLib(SEXP lib) {
  rxBandModelDrop(CHAR(STRING_ELT(lib, 0)));
  return Rf_ScalarInteger(rxBandModelsAny.load(std::memory_order_relaxed));
}

// Register the band c(ml, mu) of the model `trans` names, for n ODE states;
// ml < 0 drops it.  Returns whether it is registered.
extern "C" SEXP _rxode2_rxSetModelBand(SEXP trans, SEXP mlS, SEXP muS, SEXP nS) {
  const char *lib = CHAR(STRING_ELT(trans, 0));
  t_dydt d = (t_dydt) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 3)));
  int ml = Rf_asInteger(mlS), mu = Rf_asInteger(muS), n = Rf_asInteger(nS);
  bool ok = true;
  {
    std::lock_guard<std::mutex> lock(rxBandModelsMutex);
    int i = 0;
    while (i < rxBandModelsN && rxBandModels[i].dydt != d) i++;
    if (ml < 0 || mu < 0) {
      if (i < rxBandModelsN) rxBandModelRemove(i);
      ok = false;
    } else if (i == rxBandModelsN && rxBandModelsN == RX_BAND_MODELS) {
      ok = false; // full: the model keeps the dense Jacobian
    } else {
      if (i == rxBandModelsN) rxBandModelsN++;
      rxBandModels[i].dydt = d;
      rxBandModels[i].lib = lib;
      rxBandModels[i].ml = ml;
      rxBandModels[i].mu = mu;
      rxBandModels[i].n = n;
    }
    rxBandModelsAny.store(rxBandModelsN, std::memory_order_relaxed);
  }
  rxBandInstRefresh();
  return Rf_ScalarLogical(ok);
}

// The band of the model this thread solves, for a system of n ODE states:
// a peer an ind_solve() swap installed uses its own registered band (none when
// it has none); the installed model uses the band rxSolve() set, or else its
// registered one
static inline bool rxBandOf(int n, int *ml, int *mu) {
  int bn;
  if (rxDydtSwap != NULL || rxDydtLsodaSwap != NULL || rxDydtLlsSwap != NULL) {
    bn = rxBandSwapN;
    *ml = rxBandSwapMl;
    *mu = rxBandSwapMu;
  } else if (getRxBandN() >= 0) {
    bn = getRxBandN();
    *ml = getRxBandMl();
    *mu = getRxBandMu();
  } else {
    bn = rxBandInstN.load(std::memory_order_relaxed);
    *ml = rxBandInstMl.load(std::memory_order_relaxed);
    *mu = rxBandInstMu.load(std::memory_order_relaxed);
  }
  return bn == n && *ml >= 0 && *mu >= 0 && *ml + *mu + 1 < n;
}

// rxBandOf() for CVODE's band matrix
extern "C" int rxBandForCvode(int n, int *ml, int *mu) {
  return rxBandOf(n, ml, mu) ? 1 : 0;
}

// rxBandOf(), when its LU band storage (2ml + mu + 1 rows) also fits in the
// dense matrix's
static inline bool rxBandFor(int n, int *ml, int *mu) {
  return rxBandOf(n, ml, mu) && 2 * *ml + *mu + 1 <= n;
}

// DLSODA's jt with the band: 5 (banded finite difference) with iwork(1:2) =
// ml, mu; otherwise jt unchanged
static inline int rxLsodaBandJt(int jt, int n, int *iwork) {
  int ml, mu;
  if (!rxBandFor(n, &ml, &mu)) return jt;
  iwork[0] = ml;
  iwork[1] = mu;
  return 5;
}

/* -----------------------------------------------------------------------
 * DLSODE-based solvers (method 106 = lsode/Adams, method 107 = bdf/BDF)
 *
 * DLSODE (Hindmarsh 1983, from ODEPACK) uses a fixed method:
 *   lsode (106): MF=10  -- Adams (nonstiff), variable order 1-12
 *   bdf   (107): MF=22  -- BDF (stiff), internally generated dense Jacobian
 *
 * DLSODE uses non-reentrant COMMON blocks -- NOT thread-safe.
 * Both methods always run single-threaded.
 *
 * DLSODE's F signature: F(NEQ, T, Y, YDOT, RPAR, IPAR) -- deSolve extension.
 * We bridge via rxode2_dlsode_F which drops RPAR/IPAR and passes full NEQ[].
 * JAC is a dummy (MF=10 = no Jacobian; MF=22 = internal finite-difference Jacobian).
 * ----------------------------------------------------------------------- */
extern "C" {
  void F77_NAME(dlsode)(void (*)(int*, double*, double*, double*, double*, int*),
                        int*, double*, double*, double*,
                        int*, double*, double*, int*, int*, int*,
                        double*, int*, int*, int*,
                        void (*)(int*, double*, double*, int*, int*, double*, int*, double*, int*),
                        int*, double*, int*);
}

/* Bridge: DLSODE calls F(NEQ, T, Y, YDOT, RPAR, IPAR).
 * rxode2's derivative uses F(NEQ, T, Y, YDOT) -- same NEQ array (solveid in NEQ[1]). */
static void rxode2_dlsode_F(int *neq, double *t, double *y, double *ydot,
                             double *rpar, int *ipar) {
  (void)rpar; (void)ipar;
  dydt_lsoda_dum(neq, t, y, ydot);
}

/* Dummy JAC -- never called for MF=10 or MF=22 (both use internal Jacobian). */
static void rxode2_dlsode_JAC(int *neq, double *t, double *y,
                               int *ml, int *mu, double *pd, int *nrowpd,
                               double *rpar, int *ipar) {
  (void)neq; (void)t; (void)y; (void)ml; (void)mu;
  (void)pd; (void)nrowpd; (void)rpar; (void)ipar;
}


extern "C" int _locateTimeIndex(double obs_time,  rx_solving_options_ind *ind);

extern "C" int handle_evidL(int evid, double *yp, double xout, int id, rx_solving_options_ind *ind);
extern "C" double _getDur(int l, rx_solving_options_ind *ind, int backward, unsigned int *p);

extern "C" void _rxode2_assignFuns2(rx_solve rx,
                                   rx_solving_options op,
                                   t_F f,
                                   t_LAG lag,
                                   t_RATE rate,
                                   t_DUR dur,
                                   t_calc_mtime mtime,
                                   t_ME me,
                                   t_IndF indf,
                                   t_getTime gettime,
                                   t_locateTimeIndex timeindex,
                                   t_handle_evidL handleEvid,
                                   t_getDur getdur) {
  rx_solve *rxp = getRxSolve_();
  rxp->fns.f = f;
  rxp->fns.lag = lag;
  rxp->fns.rate = rate;
  rxp->fns.dur = dur;
  rxp->fns.mtime = mtime;
  rxp->fns.me = me;
  rxp->fns.indf = indf;
  rxp->fns.gettime = gettime;
  rxp->fns.timeindex = timeindex;
  rxp->fns.handleEvid = handleEvid;
  rxp->fns.getdur = getdur;
}

void rxUpdateFuns(SEXP trans){
  const char *lib, *s_dydt, *s_calc_jac, *s_calc_lhs, *s_inis, *s_dydt_lsoda_dum, *s_dydt_jdum_lsoda,
    *s_ode_solver_solvedata, *s_ode_solver_get_solvedata, *s_dydt_liblsoda, *s_AMT, *s_LAG, *s_RATE,
    *s_DUR, *s_mtime, *s_assignFuns,
    *s_ME, *s_IndF;
  rxDydtSwapReset();
  // (a longjmp out of ind_solve_peer() leaves the peer's own-compartment count in the subjects)
  if (inds_global != NULL) for (int i = 0; i < inds_globalN; ++i) inds_global[i].cmtOwn = 0;
  _rxEsForeign = 0;   // (a longjmp out of ind_solve() skips its restore)
  rxEsUseInstalled(); // (and its caller's rxode2EventSensThreadShape(NULL))
  rxPeerSplitOn = false;
  lib = CHAR(STRING_ELT(trans, 0));
  s_dydt = CHAR(STRING_ELT(trans, 3));
  s_calc_jac = CHAR(STRING_ELT(trans, 4));
  s_calc_lhs = CHAR(STRING_ELT(trans, 5));
  s_inis = CHAR(STRING_ELT(trans, 8));
  s_dydt_lsoda_dum = CHAR(STRING_ELT(trans, 9));
  s_dydt_jdum_lsoda = CHAR(STRING_ELT(trans, 10));
  s_ode_solver_solvedata = CHAR(STRING_ELT(trans, 11));
  s_ode_solver_get_solvedata = CHAR(STRING_ELT(trans, 12));
  s_dydt_liblsoda = CHAR(STRING_ELT(trans, 13));
  s_AMT=CHAR(STRING_ELT(trans,14));
  s_LAG=CHAR(STRING_ELT(trans, 15));
  s_RATE=CHAR(STRING_ELT(trans, 16));
  s_DUR=CHAR(STRING_ELT(trans, 17));
  s_mtime=CHAR(STRING_ELT(trans, 18));
  s_assignFuns=CHAR(STRING_ELT(trans, 19));
  s_ME=CHAR(STRING_ELT(trans, 20));
  s_IndF=CHAR(STRING_ELT(trans, 21));
  global_jt = 2;
  global_mf = 22;
  global_debug = 0;
  rxJacBlock = strcmp(CHAR(STRING_ELT(trans, 1)), "coupled") == 0;
  if (strcmp(CHAR(STRING_ELT(trans, 1)),"fulluser") == 0){
    global_jt = 1;
    global_mf = 21;
  } else {
    global_jt = 2;
    global_mf = 22;
  }
  calc_lhs_global =(t_calc_lhs) R_GetCCallable(lib, s_calc_lhs);
  dydt_global =(t_dydt) R_GetCCallable(lib, s_dydt);
  rxBandInstRefresh();
  calc_jac =(t_calc_jac) R_GetCCallable(lib, s_calc_jac);
  // Event ("jump") sensitivity helpers: names are <prefix>dLag / <prefix>dF.
  // Derived from the prefix (trans[2]) rather than carried in the trans vector,
  // so the shared model-vars structure is unchanged.  Every model exports these
  // (trivial body when unused), so the lookup never misses.
  {
    const char *s_prefix = CHAR(STRING_ELT(trans, 2));
    char s_dLag[300], s_dF[300], s_dRate[300], s_dDur[300], s_d2F[300];
    char s_d2Lag[300], s_d2Rate[300], s_d2Dur[300], s_d3F[300];
    char s_dFQ[300], s_dLagJac[300], s_dLagQ[300], s_dDurQ[300], s_dMt[300];
    snprintf(s_dLag, 300, "%sdLag", s_prefix);
    snprintf(s_dF, 300, "%sdF", s_prefix);
    snprintf(s_dRate, 300, "%sdRate", s_prefix);
    snprintf(s_dDur, 300, "%sdDur", s_prefix);
    snprintf(s_d2F, 300, "%sd2F", s_prefix);
    snprintf(s_d2Lag, 300, "%sd2Lag", s_prefix);
    snprintf(s_d2Rate, 300, "%sd2Rate", s_prefix);
    snprintf(s_d2Dur, 300, "%sd2Dur", s_prefix);
    snprintf(s_d3F, 300, "%sd3F", s_prefix);
    snprintf(s_dFQ, 300, "%sdFQ", s_prefix);
    snprintf(s_dLagJac, 300, "%sdLagJac", s_prefix);
    snprintf(s_dLagQ, 300, "%sdLagQ", s_prefix);
    snprintf(s_dDurQ, 300, "%sdDurQ", s_prefix);
    snprintf(s_dMt, 300, "%sdMt", s_prefix);
    dLag = (t_dLag) R_GetCCallable(lib, s_dLag);
    dFEs = (t_dF) R_GetCCallable(lib, s_dF);
    dLagEs = dLag;   // expose to handle_evid (jump sensitivities)
    dRateEs = (t_dRate) R_GetCCallable(lib, s_dRate);
    dDurEs = (t_dDur) R_GetCCallable(lib, s_dDur);
    d2FEs = (t_dF) R_GetCCallable(lib, s_d2F);
    d2LagEs = (t_dLag) R_GetCCallable(lib, s_d2Lag);
    d2RateEs = (t_dRate) R_GetCCallable(lib, s_d2Rate);
    d2DurEs = (t_dDur) R_GetCCallable(lib, s_d2Dur);
    d3FEs = (t_dF) R_GetCCallable(lib, s_d3F);
    dFQEs = (t_dF) R_GetCCallable(lib, s_dFQ);
    dLagJacEs = (t_dLag) R_GetCCallable(lib, s_dLagJac);
    dLagQEs = (t_dLag) R_GetCCallable(lib, s_dLagQ);
    dDurQEs = (t_dDur) R_GetCCallable(lib, s_dDurQ);
    dMtEs = (t_dLag) R_GetCCallable(lib, s_dMt);
    dydtEs = dydt_global;
    _rxEsG.es_jacSrc = NULL;
    calcJacEs = calc_jac;
    // the pruned jump layout follows a registered bound model; an unregistered
    // one (e.g. the Jacobian variant an implicit method swaps in) keeps the
    // layout installed for the solve
    rxEsPrEntry *e = _rxEsPrFind(s_prefix);
    if (e != NULL) _rxEsPrInstall(e);
  }
  update_inis =(t_update_inis) R_GetCCallable(lib, s_inis);
  dydt_lsoda_dum_global =(t_dydt_lsoda_dum) R_GetCCallable(lib, s_dydt_lsoda_dum);
  jdum_lsoda =(t_jdum_lsoda) R_GetCCallable(lib, s_dydt_jdum_lsoda);
  set_solve = (t_set_solve)R_GetCCallable(lib, s_ode_solver_solvedata);
  get_solve = (t_get_solve)R_GetCCallable(lib, s_ode_solver_get_solvedata);
  dydt_liblsoda = (t_dydt_liblsoda)R_GetCCallable(lib, s_dydt_liblsoda);
  t_F AMT = (t_F)R_GetCCallable(lib, s_AMT);
  t_LAG LAG = (t_LAG) R_GetCCallable(lib, s_LAG);
  t_RATE RATE = (t_RATE) R_GetCCallable(lib, s_RATE);
  t_DUR DUR = (t_DUR) R_GetCCallable(lib, s_DUR);
  durEsFn = DUR;   // expose duration to handle_evid (modeled-dur jump sensitivities)
  t_ME ME  = (t_ME) R_GetCCallable(lib, s_ME);
  t_IndF IndF  = (t_IndF) R_GetCCallable(lib, s_IndF);
  t_calc_mtime calc_mtime = (t_calc_mtime) R_GetCCallable(lib, s_mtime);
  assignFuns = (t_assignFuns)R_GetCCallable(lib, s_assignFuns);
  rx_solve *rx=(&rx_global);
  rx->subjects = inds_global;
  rx_solving_options *op = &op_global;
  rx->op = op;
  char s_assignFuns2[300];
  snprintf(s_assignFuns2, 300, "%s2", s_assignFuns);
  rxode2_assignFuns2_t assignFuns2 = (rxode2_assignFuns2_t)R_GetCCallable(lib, s_assignFuns2);
  if (assignFuns2 != NULL) {
    // The generated model's __assignFuns2 may call back into rxode2 via a
    // cached static function pointer.  That pointer becomes stale when rxode2
    // is reloaded (e.g. by pkgload::load_all inside devtools::test), causing
    // the callback to write to the OLD rx_global instead of the current one.
    // Call it for external-package side-effects only; then unconditionally
    // overwrite rx->fns below so the current rx_global is always correct.
    assignFuns2(rx_global, op_global, AMT, LAG, RATE, DUR, calc_mtime, ME, IndF, getTime, _locateTimeIndex, handle_evidL, _getDur);
  }
  // Always set rx->fns directly so the current rx_global has valid pointers
  // regardless of whether assignFuns2 was called and regardless of whether
  // its internal cached callable was stale.
  rx->fns.f = AMT;
  rx->fns.lag = LAG;
  rx->fns.rate = RATE;
  rx->fns.dur = DUR;
  rx->fns.mtime = calc_mtime;
  rx->fns.me = ME;
  rx->fns.indf = IndF;
  rx->fns.gettime = getTime;
  rx->fns.timeindex = _locateTimeIndex;
  rx->fns.handleEvid = handle_evidL;
  rx->fns.getdur = _getDur;
}

extern "C" void rxClearFuns(){
  calc_lhs_global	= NULL;
  dydt_global		= NULL;
  calc_jac		= NULL;
  _rxEsG.es_calcJac	= NULL;
  update_inis		= NULL;
  dydt_lsoda_dum_global	= NULL;
  jdum_lsoda		= NULL;
  set_solve		= NULL;
  get_solve		= NULL;
  dydt_liblsoda		= NULL;
  rx_global.fns.f = NULL;
  rx_global.fns.lag = NULL;
  rx_global.fns.rate = NULL;
  rx_global.fns.dur = NULL;
  rx_global.fns.mtime = NULL;
  rx_global.fns.me = NULL;
  rx_global.fns.indf = NULL;
  rx_global.fns.gettime = NULL;
  rx_global.fns.timeindex = NULL;
  rx_global.fns.handleEvid = NULL;
  rx_global.fns.getdur = NULL;
}

extern "C" void F77_NAME(dlsoda)(
                                 void (*)(int *, double *, double *, double *),
                                 int *, double *, double *, double *, int *, double *, double *,
                                 int *, int *, int *, double *,int *,int *, int *,
                                 void (*)(int *, double *, double *, int *, int *, double *, int *),
                                 int *);

static inline void linSolve(int *neq, rx_solving_options_ind *ind,
                            double *yp, double *xp, double xout) {
  // there is no ODEs when using linSolve
  rx_solve *rx = &rx_global;
  rx_solving_options *op = &op_global;

  // The assumption here is that the linear solver does not depend on
  // state values.
  //
  // This means that the clearances do not depend on
  // depot values.  To ensure this, the values while solving are set to NA
  //
  bool covInterval = linCmtCovIntervalStart(ind, *xp, xout);
  dydt(neq, xout, rx->ypNA, ind->linCmtDummy);
  linCmtCovIntervalEnd(ind, covInterval);
  std::copy(ind->linCmtSave,
            ind->linCmtSave + op->numLin + op->numLinSens,
            yp + op->linOffset);
  // The values **could** depend on state, though it would require a
  // recursive solve and currently isn't implemented.  It also would
  // no longer be a linear compartment model :)
}

extern "C" rx_solve *getRxSolve2_(){
  return &rx_global;
}

extern "C" rx_solve *getRxSolve_(){
  rx_solve *rx = &rx_global;
  rx->subjects = inds_global;
  rx->op = &op_global;
  return &rx_global;
}

extern "C" double getTime(int idx, rx_solving_options_ind *ind) {
  return getTime__(idx, ind, 0);
}

// The stops of modeled-rate / modeled-duration infusions that end together: a tangent copy of a window reads its own f(), rate() or
// dur(), which gives the stop the source's expression gives to within rounding.  Stops that close within rounding are one time (the sort
// would otherwise order them by the last bit, and a zero-length interval would separate them).
static inline void snapModeledStops(rx_solving_options_ind *ind, int startI) {
  std::vector<std::pair<double, int> > st;
  for (int p = startI; p < ind->n_all_times; ++p) {
    int raw = ind->ix[p];
    if (raw < 0) continue;
    int ev = ind->evid[raw];
    if (ev < 100) continue;
    int w, c, w100, wI, w0;
    getWh(ev, &w, &c, &w100, &wI, &w0);
    if (wI == EVIDF_MODEL_RATE_OFF || wI == EVIDF_MODEL_DUR_OFF) st.push_back(std::make_pair(ind->timeThread[raw], raw));
  }
  if (st.size() < 2) return;
  std::sort(st.begin(), st.end());
  double t0 = st[0].first;
  for (size_t k = 1; k < st.size(); ++k) {
    if (st[k].first - t0 <= 1e-13 * (fabs(t0) > 1.0 ? fabs(t0) : 1.0)) {
      ind->timeThread[st[k].second] = t0;
    } else {
      t0 = st[k].first;
    }
  }
}

// Re-sorts ind->ix[startI..n_all_times-1] using ind->timeThread for times.
// timeThread must be current for all raw indices at positions >= startI.
static inline void reSortMainTimeline(rx_solving_options_ind *ind, int startI) {
  snapModeledStops(ind, startI);
  double *time = ind->timeThread;
  int    *evid = ind->evid;
  if (tieOrderData_global) {
    // rxControl(tieOrder="data"): ties keep etTrans()'s order (the data's
    // row order); records pushed while solving come after them
    SORT(ind->ix + startI, ind->ix + ind->n_all_times,
         [time](int a, int b) -> bool {
           double ta = time[a], tb = time[b];
           if (ta != tb) return ta < tb;
           return a < b;
         });
    return;
  }
  SORT(ind->ix + startI, ind->ix + ind->n_all_times,
       [time, evid](int a, int b) -> bool {
         double ta = time[a], tb = time[b];
         if (ta != tb) return ta < tb;
         // Match etTrans() ordering: higher evid (doses) sort before lower evid (obs)
         // etTran() negates evid so that larger evid values become more negative;
         // sort first
         int ea = evid[a], eb = evid[b];
         // Reset events (evid==3) must sort BEFORE dose events at the same time
         // to preserve evid=4 (reset+dose) semantics: reset zeroes compartments,
         // then dose is applied -- not the other way around.
         if (ea == 3 && eb != 3) return true;
         if (eb == 3 && ea != 3) return false;
         // Otherwise: higher evid (doses) before lower evid (obs) -- matches etTrans()
         if (ea != eb) return ea > eb;
         return a < b;
       });
}

// Re-sorts the main timeline from sorted record startI once modeled times
// moved: an mtime() record takes its new time, and a modeled rate/duration
// stop the absolute time updateDur()/updateRate() stored.
static inline void rxResortMainTimeline(rx_solving_options_ind *ind, int startI) {
  double *_rtime = ind->timeThread;
  for (int _j = startI; _j < ind->n_all_times; _j++) {
    int _raw = ind->ix[_j];
    int _evid = getEvid(ind, _raw);
    if (_evid >= 10 && _evid <= 99) {
      _rtime[_raw] = ind->mtime[_evid - 10];
    } else if (!isObs(_evid)) {
      int _wh, _cmt, _wh100, _whI, _wh0;
      getWh(_evid, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) {
        _rtime[_raw] = getAllTimes(ind, _raw);
      }
    }
  }
  reSortMainTimeline(ind, startI);
  ind->mainSorted = 1;
}

// Applies the next extra (pushed) dose at xout: handle_evid() reads it through
// ind->idx = -1 - its index, and the solver's record position is kept.
static inline void rxApplyNextExtraDose(rx_solving_options_ind *ind, int *neq,
                                        double *yp, double xout) {
  int idx = ind->idx;
  int ixds = ind->ixds;
  int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
  ind->idx = -1 - trueIdx;
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                ind->BadDose, ind->InfusionRate, yp, xout, neq[1], ind);
  ind->ixds = ixds;
  ind->idx = idx;
  ind->idxExtra++;
}

// Re-sorts ind->idose[startDose..ndoses-1] by time (for pushed future doses).
static inline void _rxSortIdoseSuffix(rx_solving_options_ind *ind, int startDose) {
  if (startDose >= ind->ndoses) return;
  double *time = ind->timeThread;
  int    *idose = ind->idose;
  SORT(idose + startDose, idose + ind->ndoses,
       [time](int a, int b) -> bool {
         return time[a] < time[b];
       });
}

// ix position that _rxPushDose() re-sorts from, set by updateSolve() around the
// calc_lhs() call that fires evid_(): the slot immediately after the record the
// model body is being evaluated at.  A pushed event therefore lands after that
// record and before every record still to be processed, so a dose pushed at the
// current time is applied before the solver advances -- the same place the
// identical event written in the data would sort.  -1 when no fire is in
// progress (then the pre-existing ind->idx rule applies).  Thread-local because
// a subject is solved start to finish on one thread.
static thread_local int _rxEvidSortStart = -1;

// Set when recomputeMtimeIfNeeded() has just rescheduled a model time and the
// driver is about to re-process this same slot (its `i--`).  The record sitting
// in slot i is about to move somewhere later, so updateSolve() must not run the
// model body for it; the settled pass over slot i does that instead, exactly
// once.  Without this a state-dependent mtime() that reschedules fires evid_()
// twice at the same time -- once on the requeued pass and again on the record
// that takes over slot i.
//
// Keyed on the subject and record it was set for so a value stranded by an
// aborted solve cannot suppress an unrelated record's push later on the same
// thread.
static thread_local int _rxEvidRequeueId  = -1;
static thread_local int _rxEvidRequeueIdx = -1;
// the model has a push statement (rxData.cpp; flags["evid_"])
extern "C" int rxModelEvidPush;
extern "C" int rxModelHistRec;
void rxCovJumpTimes(rx_solve *rx, rx_solving_options_ind *ind, std::vector<int> &has, std::vector<double> &rec,
                    std::vector<double> &times, std::vector<double> &jumps, std::vector<char> &how);
void rxCovStretch(double t0, double t1, double tm);

// Where the subject's covariates change course, found once per solve and again
// only when a record with covariate values has moved
struct rxCovSteps {
  std::vector<int> has;
  std::vector<double> rec, times, jumps;
  std::vector<char> how;
  int n = -1, pushed = -1;
  void reset() { n = -1; }
  void update(rx_solve *rx, rx_solving_options_ind *ind) {
    if (n == ind->n_all_times && pushed == ind->nPushedExtra) return;
    n = ind->n_all_times;
    pushed = ind->nPushedExtra;
    rxCovJumpTimes(rx, ind, has, rec, times, jumps, how);
  }
  bool any(rx_solve *rx, rx_solving_options_ind *ind) {
    update(rx, ind);
    return !jumps.empty();
  }
};

// An observation record a solver may step past and interpolate over
// (isPassObsEs()): not where the right-hand side changes, as it does at every
// record when d/dt() reads lag()/diff()/....  Such a step also reads past the
// record, so none is passed when a covariate changes anywhere in the timeline
static inline bool rxPassObs(rx_solve *rx, rx_solving_options_ind *ind, int i, rxCovSteps &cov) {
  return !rxModelHistRec && isPassObsEs(getEvid(ind, ind->ix[i])) &&
    !cov.any(rx, ind);
}

// A deferred abort of the solve from _rxPushDose(): badSolve = bad, and the
// flag that names the message (NULL: none) once the parallel loop has finished
// (rxode2_df.cpp).  Returns -1.
static inline int _rxPushAbort(rx_solving_options *op, int *flag, int bad) {
  if (flag != NULL) {
#pragma omp atomic write
    *flag = bad;
  }
#pragma omp atomic write
  op->badSolve = bad;
  return -1;
}

// Grow the individual's event arrays to hold nRec more records; 0 on success, -1
// on allocation failure.
// NOTE: ind->solve is intentionally NOT reallocated here.  _rxPushDose can
// be called from within the dydt callback while an ODE integrator (lsoda/dop)
// is actively using yp = getSolve(i) = ind->solve + neq*i.  Reallocating
// ind->solve here would free that buffer under the integrator's feet, causing
// a use-after-free / heap corruption.  The pushed events all have future
// times; the current solver loop uses a cached nx = n_all_times and never
// accesses getSolve(j) for j >= nx.  The solve array is grown to the correct
// size by rxAllocInd() at the start of the next rxSolve() call.
static inline int _rxPushGrowEventsIn(rx_solving_options_ind *_ind, int nRec) {
  if (_ind->n_all_times + nRec <= _ind->indOwnAllocN) return 0;
  int newCap = _ind->n_all_times + nRec + EVID_EXTRA_SIZE;
  // Every event array holds newCap+1 elements, the same invariant
  // rxAllocInd() sets up: dose, all_times, ii and evid need the guard so the
  // [idx+1] "plus-one" macros (setDoseP1, getDoseP1, setAllTimesP1,
  // getAllTimesP1, getEvidP1) stay in bounds when idx == n_all_times-1, and
  // ix and timeThread carry it so an accidental [n_all_times] read does not
  // reach adjacent heap metadata.
  // Each successful realloc is published on _ind straight away.  realloc()
  // frees the old block when it moves one, so holding the new pointer in a
  // local until every call has succeeded would leave _ind pointing at freed
  // memory on a later failure -- and the driver loop keeps reading these
  // arrays after the abort flag is set.
  double *a   = (double*)realloc(_ind->all_times,  (newCap+1) * sizeof(double));
  if (a   != NULL) _ind->all_times  = a;
  double *d   = (double*)realloc(_ind->dose,       (newCap+1) * sizeof(double));
  if (d   != NULL) _ind->dose       = d;
  double *i2  = (double*)realloc(_ind->ii,         (newCap+1) * sizeof(double));
  if (i2  != NULL) _ind->ii         = i2;
  int    *ev2 = (int*)   realloc(_ind->evid,       (newCap+1) * sizeof(int));
  if (ev2 != NULL) _ind->evid       = ev2;
  int    *ix  = (int*)   realloc(_ind->ix,         (newCap+1) * sizeof(int));
  if (ix  != NULL) _ind->ix         = ix;
  double *tt  = (double*)realloc(_ind->timeThread, (newCap+1) * sizeof(double));
  if (tt  != NULL) _ind->timeThread = tt;
  if (!a || !d || !i2 || !ev2 || !ix || !tt) return -1;
  _ind->indOwnAllocN = newCap;
  // Zero guard elements (solve slots are grown on next rxAllocInd call)
  memset(a + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(double));
  memset(d + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(double));
  memset(i2 + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(double));
  memset(ev2 + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(int));
  // ix and timeThread carry the same guard slot, so zero it here too --
  // realloc leaves it holding whatever was in the old block
  memset(ix + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(int));
  memset(tt + _ind->n_all_times, 0, (newCap + 1 - _ind->n_all_times) * sizeof(double));
  return 0;
}

// another thread may be reading these records (rxCovDonorTimes())
static inline int _rxPushGrowEvents(rx_solving_options_ind *_ind, int nRec) {
  if (_ind->n_all_times + nRec <= _ind->indOwnAllocN) return 0;
  int ret;
#pragma omp critical(rxIndRecords)
  ret = _rxPushGrowEventsIn(_ind, nRec);
  return ret;
}

// Grow idose to hold nDose more doses; 0 on success, -1 on allocation failure
static inline int _rxPushGrowIdose(rx_solving_options_ind *_ind, int nDose) {
  if (nDose <= 0 || _ind->ndoses + nDose <= _ind->idoseOwnAllocN) return 0;
  int newCap = _ind->ndoses + nDose + EVID_EXTRA_SIZE;
  int *id = (int*)realloc(_ind->idose, (newCap + 1) * sizeof(int));
  if (!id) return -1;
  memset(id + _ind->ndoses, 0, (newCap - _ind->ndoses) * sizeof(int));
  _ind->idose          = id;
  _ind->idoseOwnAllocN = newCap;
  return 0;
}

// Which translated events split as a bolus (splitK), and the records (*nRec) and
// doses (*nDose) they add.  Every eligible record splits, not just the first: a
// lagged steady-state bolus translates to TWO splittable records (the flg 9/19
// steady-state record and its plain flg 1 companion), and etTran.cpp splits each
// one independently in its own post-pass.  A split bolus expands its one
// translated event into splitBolusN-1 records, so the RECORD count is not ev.n.
static inline void _rxPushSplitCounts(rx_solve *rx, const rx_translated_event &ev, int _cmt,
                                      double _amt, int *splitK, int *nRec, int *nDose) {
  if (RX_SPLIT_BOLUS(rx) != NULL && RX_SPLIT_BOLUS_N(rx) >= 2 && _cmt == RX_SPLIT_BOLUS(rx)[0]) {
    for (int _k = 0; _k < ev.n; _k++) {
      splitK[_k] = _rxShouldSplitTranslatedBolus(ev.evid[_k], _cmt, _amt,
                                                 RX_SPLIT_BOLUS(rx)[0]);
    }
  }
  *nDose = 0;
  *nRec = 0;
  for (int _k = 0; _k < ev.n; _k++) {
    int nHere = splitK[_k] ? RX_SPLIT_BOLUS_N(rx) - 1 : 1;
    *nRec += nHere;
    if (ev.isDose[_k]) *nDose += nHere;
  }
}

// Append the translated events (split as splitK says) to the event arrays
static inline void _rxPushAppend(rx_solving_options_ind *_ind, rx_solve *rx,
                                 const rx_translated_event &ev, const int *splitK) {
  for (int _k = 0; _k < ev.n; _k++) {
    int splitStart = splitK[_k] ? 1 : 0;
    int splitEnd = splitK[_k] ? RX_SPLIT_BOLUS_N(rx) : 1;
    for (int _s = splitStart; _s < splitEnd; _s++) {
      int rawIdx = _ind->n_all_times;
      int curEvid = ev.evid[_k];
      if (splitK[_k]) {
        curEvid = _rxEncodeEventCmt(ev.evid[_k], RX_SPLIT_BOLUS(rx)[_s]);
      }
      _ind->all_times[rawIdx]  = ev.time[_k];
      _ind->dose[rawIdx]       = ev.amt[_k];
      _ind->ii[rawIdx]         = ev.ii[_k];
      _ind->evid[rawIdx]       = curEvid;
      _ind->timeThread[rawIdx] = ev.time[_k];
      _ind->ix[rawIdx]         = rawIdx;
      _ind->n_all_times++;
      if (ev.isDose[_k]) {
        _ind->idose[_ind->ndoses++] = rawIdx;
      }
    }
  }
}

// The solve times of records rawStart.. (getTime__() at each), keeping the
// individual's record state
static inline void _rxPushRetime(rx_solving_options_ind *_ind, int rawStart) {
  int savedIdx = _ind->idx;
  int savedWh = _ind->wh, savedCmt = _ind->cmt, savedWh100 = _ind->wh100,
    savedWhI = _ind->whI, savedWh0 = _ind->wh0;
  for (int rawIdx = rawStart; rawIdx < _ind->n_all_times; rawIdx++) {
    _ind->idx = rawIdx;
    _ind->timeThread[rawIdx] = getTime__(rawIdx, _ind, 1);
    lagTimed(_ind, rawIdx, -1, _ind->solve);
  }
  _ind->idx = savedIdx;
  _ind->wh = savedWh; _ind->cmt = savedCmt; _ind->wh100 = savedWh100;
  _ind->whI = savedWhI; _ind->wh0 = savedWh0;
}

// The ix position a push re-sorts from: after the record being evaluated, or
// the current record outside an evid_() fire
static inline int _rxPushSortStart(rx_solving_options_ind *_ind) {
  if (_rxEvidSortStart >= 0) return min2(_rxEvidSortStart, _ind->n_all_times);
  return (_ind->idx >= 0 && _ind->idx < _ind->n_all_times) ? _ind->idx : 0;
}

// The ss _rxTranslateOneEvent() needs to re-derive an addl occurrence's flg: it
// re-derives flg from (ss, ii, amt).  ss = 3 keeps its seed; a linCmt() model
// solves it as ss = 1, which is the same steady state for a linear system
// (rxode2#1728)
static inline int _rxPushOccSs(int _occFlg, int _ss, rx_solving_options *op) {
  int _doseSs = (_occFlg == EVID0_SS2) ? 2 :
    ((_occFlg == EVID0_SS || _occFlg == EVID0_SSINF) ? 1 : 0);
  if (_doseSs == 1 && _ss == 3 && op->numLin == 0) _doseSs = 3;
  return _doseSs;
}

// The time an addl occurrence is pushed at: the current time when it is the same
// time (also marginally before it); NA when it is in the past (counted, skipped)
static inline double _rxPushDoseTime(double _doseTime, double _curTime,
                                     rx_solving_options *op) {
  if (isSameTimeOp(_doseTime, _curTime)) {
    // Dose at same time as current time, BUT marginally before curTime;
    // assign to be the same.
    return _doseTime < _curTime ? _curTime : _doseTime;
  }
  if (_doseTime < _curTime) {
#pragma omp atomic
    nPastEvid_global++;
    return NA_REAL;
  }
  return _doseTime;
}

// Whether the dosed compartment carries a modeled alag().  Loaded once per solve
// by rxLoadAlagCmt() (src/rxData.cpp) from the same mv[RxMv_alag] the event
// table reads, so a pushed steady-state dose expands identically
// (rxode2#1349).  A compartment outside the table reads as "no alag".
static inline int _rxPushHasAlag(int _cmt) {
  int _alagCmt = (_cmt < 0) ? -_cmt : _cmt;
  return (_globals.galagCmt != NULL && _alagCmt >= 1 && _alagCmt <= _globals.galagCmtN)
    ? _globals.galagCmt[_alagCmt - 1] : 0;
}

// Whether a steady-state dose (ss given) would be a plain dose (flg0 regular)
static inline bool _rxPushSsIsPlain(int _flg0, int _ss, int _cmt, int _evid) {
  if (_flg0 != EVID0_REGULAR || _ss == 0 || _ss == NA_INTEGER || _cmt <= 0) return false;
  return _evid == 1 || _evid == 4 || _evid == 7;
}

// Push one translated occurrence: check the push limit, grow, append, re-time and
// re-sort.  Returns 1 when pushed, -1 on abort.
static inline int _rxPushTranslated(rx_solving_options_ind *_ind, rx_solve *rx,
                                    rx_solving_options *op, const rx_translated_event &ev,
                                    int _cmt, double _amt) {
  int splitK[RX_TRANSLATED_EVENT_MAX] = {0};
  int nDose = 0, nRec = 0;
  _rxPushSplitCounts(rx, ev, _cmt, _amt, splitK, &nRec, &nDose);
  // Check per-individual push limit (maxExtra > 0 enables the guard).
  _ind->nPushedExtra++;
  if (rx->maxExtra > 0 && _ind->nPushedExtra > rx->maxExtra) {
    return _rxPushAbort(op, &rx->extraPushAbort, 1);
  }
  if (_rxPushGrowEvents(_ind, nRec) < 0 || _rxPushGrowIdose(_ind, nDose) < 0) {
    return _rxPushAbort(op, NULL, 1);
  }
  int doseSuffix = _ind->ndoses; // idose sort start
  int rawStart = _ind->n_all_times;
  _rxPushAppend(_ind, rx, ev, splitK);
  _rxPushRetime(_ind, rawStart);
  // Re-sort ix from current event forward so new events land in the right slots
  reSortMainTimeline(_ind, _rxPushSortStart(_ind));
  // Re-sort unprocessed idose suffix
  _rxSortIdoseSuffix(_ind, doseSuffix < _ind->ixds ? _ind->ixds : doseSuffix);
  return 1;
}

// Push a current/future event into the individual's own event arrays during ODE solving.
// _curTime: current ODE model time (for past-time guard with solver tolerance).
// Returns 1 on success, 0 if ignored (past time or unknown evid), -1 on alloc failure.
extern "C" int _rxPushDose(rx_solving_options_ind *_ind, double _curTime,
                           double _time, int _evid, double _amt, int _cmt,
                           double _rate, double _ii, int _addl, int _ss,
                           int _isDur) {
  rx_solving_options *op = &op_global;
  int _isDurFlag = _isDur & 1;

  if (!_ind->indOwnAlloc) return 0; // safety: only works with owned arrays
  if (rxCrossProbing()) return 0; // a crossing probe is not a model evaluation

  rx_solve *rx = &rx_global;

  // Loop over the addl series.  _rxAddlApplies()/_rxAddlCount()/
  // _rxAddlOccurrence() (inst/include/rxode2EventTranslate.h) are shared with
  // the event table so the two paths cannot disagree about what a repeat is:
  // repeats drop steady state, drop ii, drop the lagged expansion, and never
  // reset (rxode2#1351).  An observation/other/reset record is not repeated at
  // all, which is what etTran.cpp does when it warns "'addl' is ignored".
  int _hasAlag = _rxPushHasAlag(_cmt);
  int _flg0 = _rxDeriveFlg(_ss, _ii, _amt);
  if (_rxPushSsIsPlain(_flg0, _ss, _cmt, _evid)) {
    // a steady state that would be a plain dose; deferred abort (rxode2#1728)
    return _rxPushAbort(op, &rx->ssInfDurAbort, 2);
  }
  int nDosesToPush = _rxAddlApplies(_evid) ? _rxAddlCount(_ii, _addl) : 1;
  int anyPushed = 0;
  for (int _rep = 0; _rep < nDosesToPush; _rep++) {
    double _doseIi = 0.0;
    int _occFlg = _rxAddlOccurrence(_rep, _flg0, _ii, _addl, 1, &_doseIi);
    int _doseSs = _rxPushOccSs(_occFlg, _ss, op);
    double _doseTime = _rxPushDoseTime(_time + _rep * _ii, _curTime, op);
    if (ISNA(_doseTime)) continue;

    // NONMEM (and etTran.cpp's data-table addl expansion, see the case 4:
    // comment there) resets only on the FIRST occurrence of an evid=4
    // (reset+dose) record; addl repeats are plain doses, not further resets.
    // rxode2#1351/#1352: without this the pushed evid_()/addl path re-reset
    // the compartment on every repeat.
    int _doseEvid = (_rep > 0 && _evid == 4) ? 1 : _evid;
    rx_translated_event ev = _rxTranslateOneEvent(_doseTime, _doseEvid, _cmt,
                                                  _amt, _doseIi, _doseSs,
                                                  _rate, _isDurFlag, _hasAlag);
    if (ev.n < 0) {
      // Steady-state constant infusion (flg 40) paired with a duration --
      // meaningless since flg 40 never turns off (rxode2#1350).  Abort the
      // same deferred way maxExtra does: the message fires once the parallel
      // solve loop has finished (rxode2_df.cpp), not from inside it.
      return _rxPushAbort(op, &rx->ssInfDurAbort, 1);
    }
    if (ev.n == 0) continue;
    if (_rxPushTranslated(_ind, rx, op, ev, _cmt, _amt) < 0) return -1;
    anyPushed = 1;
  } // end addl loop

  return anyPushed ? 1 : 0;
}

// Is the solver at the original sort-time of an mtime slot that has not fired?
static inline int _rxMtimeTriggerPending(rx_solve *rx,
                                         rx_solving_options_ind *ind,
                                         double xout) {
  for (int k = 0; k < rx->nMtime; k++) {
    if (ind->mtime0[k] != R_NegInf && isSameTime(xout, ind->mtime0[k])) return 1;
  }
  return 0;
}

// Points every not-yet-processed record of mtime slot k at its re-evaluated
// time.  Returns 1 if any record in ix[nextI..] moved.
static inline int _rxRetimeMtimeSlot(rx_solving_options_ind *ind, int k,
                                     int nextI) {
  double *time = ind->timeThread;
  int moved = 0;
  for (int j = nextI; j < ind->n_all_times; j++) {
    int raw = ind->ix[j];
    if (getEvid(ind, raw) == k + 10) {
      time[raw] = ind->mtime[k];
      moved = 1;
    }
  }
  return moved;
}

// Locks in the re-evaluated newMtime[k] of every slot whose trigger time
// mtime0[k] is xout, retimes its records and marks it fired.  Returns 1 if any
// record moved.
static inline int _rxApplyFiredMtime(rx_solving_options_ind *ind,
                                     double *newMtime, int nm, int nextI,
                                     double xout) {
  int changed = 0;
  for (int k = 0; k < nm; k++) {
    if (ind->mtime0[k] == R_NegInf) continue;          // already fired
    if (!isSameTime(xout, ind->mtime0[k])) continue;   // not yet at trigger time
    if (newMtime[k] != ind->mtime[k]) {
      ind->mtime[k] = newMtime[k];
      if (_rxRetimeMtimeSlot(ind, k, nextI)) changed = 1;
    }
    ind->mtime0[k] = R_NegInf; // mark fired; no further re-evaluation
  }
  return changed;
}

// Is the record in sorted slot nextI at time xout?
static inline int _rxSlotAtTime(rx_solving_options_ind *ind, int nextI,
                                double xout) {
  return nextI >= 0 && nextI < ind->n_all_times &&
    isSameTime(ind->timeThread[ind->ix[nextI]], xout);
}

// Recomputes ind->mtime[k] with current state yp when the solver is exactly at
// the original sort-time mtime0[k].  Only fires once per mtime slot (mtime0[k]
// is set to R_NegInf after firing to prevent double re-evaluation).
// Updates timeThread for changed mtime events in ix[nextI..n_all_times-1].
// Returns 1 if any mtime value changed (re-sort needed), 0 otherwise.
static inline int recomputeMtimeIfNeeded(rx_solve *rx,
                                         rx_solving_options_ind *ind,
                                         double *yp, int nextI, double xout) {
  if (rx->nMtime == 0) return 0;
  int nm = rx->nMtime;
  if (!_rxMtimeTriggerPending(rx, ind, xout)) return 0;
  // Evaluate all mtime slots with current state into a temporary buffer so we
  // can selectively apply only the slot(s) whose trigger time has arrived.
  double newMtime[90];
  for (int k = 0; k < nm; k++) newMtime[k] = ind->mtime[k];
  rxDrawKeySet(ind, -1, RX_DRAW_MTIME);
  if (ind->fns && ind->fns->mtime) ind->fns->mtime(ind->id, newMtime, yp);
  rxDrawKeyClear(ind);
  int changed = _rxApplyFiredMtime(ind, newMtime, nm, nextI, xout);
  // The trigger can fire on another record at the same time (a dose sorted
  // before the mtime record).  That record stays in slot nextI and must not be
  // run again, so re-sort only the records after it and do not requeue.
  if (changed && _rxSlotAtTime(ind, nextI, xout)) {
    rxResortMainTimeline(ind, nextI + 1);
    return 0;
  }
  // Every driver responds to a change by re-sorting and re-running this slot;
  // tell updateSolve() to sit this pass out (see _rxEvidRequeueId).
  // Only a solve that can fire evid_() reads it (updateSolve()).
  if (changed && rx->op->indOwnAlloc && rxModelEvidPush) {
    _rxEvidRequeueId  = ind->id;
    _rxEvidRequeueIdx = nextI;
  }
  return changed;
}

// The dose number of start startRaw (of infusion kind startWhI) when the record at sorted position k is its
// stop, else -1.  A stop of that kind leaves its own ind->idx and wh fields
static inline int stopOfStart(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int k,
                              int startRaw, int startWhI) {
  int raw = ind->ix[k];
  int evid = getEvid(ind, raw);
  if (!isCmtDose(evid)) return -1;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != startWhI || wh0 == EVID0_RATEADJ || !(getDose(ind, raw) < 0)) return -1;
  ind->idx = k;
  ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
  int infBidx = getInfusionStartDose(raw, rx, op, ind);
  return infBidx >= 0 && ind->idose[infBidx] == startRaw ? infBidx : -1;
}

// Moves the stop of the infusion that record startRaw starts with its start:
// a fixed-rate stop's lagged time is its start's plus F*duration
// (handleInfusionItem()), alag() reading yp; a fixed-duration stop's is its
// start's plus the data duration, so the infusion keeps its duration and
// amount.  Looks at sorted positions from `from` on; the wh fields and
// ind->idx are left as the stop's.
static inline void refreshInfusionStop(rx_solve *rx, rx_solving_options *op,
                                       rx_solving_options_ind *ind, int startRaw,
                                       int startWhI, int from, double *yp) {
  for (int k = from; k < ind->n_all_times; k++) {
    if (stopOfStart(rx, op, ind, k, startRaw, startWhI) < 0) continue;
    int raw = ind->ix[k];
    if (startWhI == EVIDF_INF_DUR) {
      ind->timeThread[raw] = ind->timeThread[startRaw] + getAllTimes(ind, raw) -
        getAllTimes(ind, startRaw);
      lagTimed(ind, raw, startRaw, NULL);
      return;
    }
    double t = handleInfusionItem(raw, rx, op, ind, yp);
    if (!ISNA(t)) {
      ind->timeThread[raw] = t;
      lagTimed(ind, raw, -1, yp);
    }
    return;
  }
}

// Is record raw (of the data or pushed) the start of a fixed-rate infusion whose
// stop is read again?  A steady-state dose's stop is ignored, yet it is still a
// record of the timeline and the output.
static inline int isRereadFixedRateStart(rx_solve *rx, rx_solving_options_ind *ind, int raw) {
  if (raw < 0 || raw >= ind->n_all_times) return 0;
  int evid = getEvid(ind, raw);
  if (!isCmtDose(evid)) return 0;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  return whI == EVIDF_INF_RATE && isFixedRateRereadStart(rx, wh0) && getDose(ind, raw) > 0;
}

// Once the fixed-rate infusion start at sorted position i has run, reads its
// f() again with the dose counted and the state yp, as a bolus or fixed-duration
// infusion reads it (rxode2#2508, rxode2#2890), and moves its stop to the
// start's time plus F*duration.  Returns 1 when the stop moved (re-sort needed).
static inline int refreshFixedRateStopAtDose(rx_solve *rx, rx_solving_options_ind *ind,
                                             double *yp, int i) {
  if (!(rx->needSort & needSortF) || i < 0 || i >= ind->n_all_times) return 0;
  int startRaw = ind->ix[i];
  if (!isRereadFixedRateStart(rx, ind, startRaw)) return 0;
  rx_solving_options *op = &op_global;
  int savedIdx = ind->idx;
  int savedWh = ind->wh, savedCmt = ind->cmt, savedWh100 = ind->wh100,
    savedWhI = ind->whI, savedWh0 = ind->wh0;
  double savedCurShift = ind->curShift;
  ind->curShift = 0.0;
  int changed = 0;
  for (int k = i + 1; k < ind->n_all_times; k++) {
    int infBidx = stopOfStart(rx, op, ind, k, startRaw, EVIDF_INF_RATE);
    if (infBidx < 0) continue;
    int raw = ind->ix[k];
    int infEidx = getDoseNumberFromIndex(ind, raw);
    if (infEidx < 0) break;
    // a pushed dose's f() that reads no state may be NA (its duration is kept)
    int naOk = startRaw >= ind->n_all_times_orig && !(rx->needSort & needSortFState);
    double t = ind->timeThread[startRaw] +
      getInfusionRateFDur(raw, infBidx, infEidx, rx, ind, yp, naOk);
    if (!ISNA(t)) lagTimed(ind, raw, startRaw, NULL);
    if (!ISNA(t) && t != ind->timeThread[raw]) {
      ind->timeThread[raw] = t;
      changed = 1;
    }
    break;
  }
  ind->curShift = savedCurShift;
  ind->idx = savedIdx;
  ind->wh = savedWh; ind->cmt = savedCmt; ind->wh100 = savedWh100;
  ind->whI = savedWhI; ind->wh0 = savedWh0;
  return changed;
}

// Is the time of dose record raw not its own lagged time?  A modeled stop
// stores an absolute time, a fixed-rate or fixed-duration infusion's stop
// moves with its start (refreshInfusionStop()), and a rate adjustment keeps
// its data time.
static inline int isDoseTimedByOther(rx_solving_options_ind *ind, int raw,
                                     int whI, int wh0) {
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) return 1;
  if (whI == EVIDF_INF_DUR) return !(getDose(ind, raw) > 0);
  return whI == EVIDF_INF_RATE && (wh0 == EVID0_RATEADJ || !(getDose(ind, raw) > 0));
}

// Recomputes timeThread for remaining non-stop dose events using current state yp.
// Guards on needSortAlag; saves/restores ind wh fields to avoid side effects.
// Returns 1 if any lag-adjusted time changed (re-sort needed), 0 otherwise.
//
// NOTE: The generated RxLag function returns (t + _alag[cmt] - ind->curShift).
// sortInd runs with curShift=0, so timeThread[raw] = all_times[raw] + lag.
// At runtime after a reset curShift != 0; we must zero it temporarily so
// getLag gives the same sort-key convention as sortInd.
// Whether refreshLagTimesIfNeeded() re-evaluates the lag of record `raw` at
// xout: a compartment dose (mtime records are retimed by
// recomputeMtimeIfNeeded()) timed by its own lag (isDoseTimedByOther()) whose
// data time is xout.  Only at the dose's data time does yp hold the state the
// lag is a function of; updating before or after it would use a different
// state (e.g. pushing a pending dose forward on every observation).
static inline int lagRefreshDue(rx_solving_options_ind *ind, int raw, double xout) {
  int evid = getEvid(ind, raw);
  if (!isCmtDose(evid)) return 0;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (isDoseTimedByOther(ind, raw, whI, wh0)) return 0;
  return isSameTime(getAllTimes(ind, raw), xout);
}

// Whether refreshLagTimesIfNeeded() would re-evaluate any lag at xout
static inline int lagRefreshPending(rx_solve *rx, rx_solving_options_ind *ind,
                                    int nextI, double xout) {
  if (!(rx->needSort & needSortAlag)) return 0;
  for (int j = nextI; j < ind->n_all_times; j++) {
    if (lagRefreshDue(ind, ind->ix[j], xout)) return 1;
  }
  return 0;
}

static inline int refreshLagTimesIfNeeded(rx_solve *rx,
                                          rx_solving_options_ind *ind,
                                          double *yp, int nextI,
                                          double xout) {
  if (!(rx->needSort & needSortAlag)) return 0;
  rx_solving_options *op = &op_global;
  double *time = ind->timeThread;
  int changed = 0;
  int savedIdx = ind->idx;
  int savedWh = ind->wh, savedCmt = ind->cmt, savedWh100 = ind->wh100,
      savedWhI = ind->whI, savedWh0 = ind->wh0;
  // Zero curShift so getLag matches the sort-time convention (sortInd uses curShift=0).
  double savedCurShift = ind->curShift;
  ind->curShift = 0.0;
  for (int j = nextI; j < ind->n_all_times; j++) {
    int raw = ind->ix[j];
    // an infusion's stop moves with its start (refreshInfusionStop())
    if (!lagRefreshDue(ind, raw, xout)) continue;
    int wh, cmt, wh100, whI, wh0;
    getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
    // Set ind->idx to j (ix[] position) so _update_par_ptr reads covariates at the
    // correct event position (getValue uses y[ind->ix[ind->idx]] = y[raw]).
    ind->idx = j;
    ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
    double rawTime = getAllTimes(ind, raw);
    double newTime = (whI == EVIDF_INF_RATE) ? handleInfusionItem(raw, rx, op, ind, yp) :
      getLag(ind, ind->id, cmt, rawTime, yp);
    if (!ISNA(newTime)) lagTimed(ind, raw, -1, yp);
    if (!ISNA(newTime) && newTime != time[raw]) {
      time[raw] = newTime;
      changed = 1;
      if (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) {
        refreshInfusionStop(rx, op, ind, raw, whI, j + 1, yp);
      }
    }
  }
  ind->curShift = savedCurShift;
  ind->idx = savedIdx;
  ind->wh = savedWh; ind->cmt = savedCmt; ind->wh100 = savedWh100;
  ind->whI = savedWhI; ind->wh0 = savedWh0;
  return changed;
}

// Every driver's step after running record i: re-times the mtime() and
// state-dependent lag records that moved with it, flagging the timeline for a
// re-sort.  Returns 1 when record i must run again (its mtime moved); the
// driver then decrements i after updateSolve().
static inline int rxRetimeAfterRecord(rx_solve *rx, rx_solving_options_ind *ind,
                                      double *yp, int i, double xout) {
  int requeued = 0;
  if (rx->nMtime > 0 && recomputeMtimeIfNeeded(rx, ind, yp, i, xout)) {
    ind->mainSorted = 0;
    requeued = 1;
  }
  if (refreshFixedRateStopAtDose(rx, ind, yp, i)) ind->mainSorted = 0;
  if ((rx->needSort & needSortAlag) &&
      refreshLagTimesIfNeeded(rx, ind, yp, i + 1, xout)) {
    ind->mainSorted = 0;
  }
  return requeued;
}

// Adapted from
extern "C" void sortInd(rx_solving_options_ind *ind) {
// #ifdef _OPENMP
//   int core = omp_get_thread_num();
// #else
//   int core = 0;
// #endif
  rx_solve *rx = &rx_global;
  rx_solving_options *op = &op_global;
  // Reset times for infusion
  int doSort = 1;
  double *time = ind->timeThread;
  ind->ixds = 0;
  ind->curShift = 0;
  // the record order is set before any record's time: a record whose
  // covariate is missing takes it from its neighbours through ix when
  // alag() and the other modifiers read it
  for (int i = 0; i < ind->n_all_times; i++) {
    ind->ix[i] = i;
  }
  for (int i = 0; i < ind->n_all_times; i++) {
    ind->idx = i;
    if (!isObs(getEvid(ind, i))) {
      time[i] = getTime__(ind->ix[i], ind, 1);
      lagTimed(ind, i, -1, ind->solve);
      ind->ixds++;
    } else {
      if (getEvid(ind, i) == 3) {
        ind->curShift -= rx->maxShift;
      }
      time[i] = getTime__(ind->ix[i], ind, 1);
      lagTimed(ind, i, -1, ind->solve);
    }
    // this subject's own times only: op->naTime stays set until the next
    // solve set-up, and a caller that solves a subject again (nlmixr2est)
    // needs its records sorted after another solve saw an NA alag()
    if (op->naTime != 0 && ISNAN(time[i])) {
      doSort=0;
      break;
    }
  }
  if (doSort) {
    reSortMainTimeline(ind, 0);
  }
}

extern "C" int iniSubjectE(int solveid, int inLhs, rx_solving_options_ind *ind, rx_solving_options *op, rx_solve *rx,
                           t_update_inis u_inis) {
  return iniSubject(solveid, inLhs, ind, op, rx, u_inis);
}

static void chkIntFn(void *dummy) {
  R_CheckUserInterrupt();
}

int checkInterrupt() {
  return (R_ToplevelExec(chkIntFn, NULL) == FALSE);
}

static const char *err_msg_ls[] =
  {
    "excess work done on this call (perhaps wrong jt).",
    "excess accuracy requested (tolerances too small).",
    "illegal input detected (see printed message).",
    "repeated error test failures (check all inputs).",
    "repeated convergence failures (perhaps bad jacobian supplied or wrong choice of jt or tolerances).",
    "error weight became zero during problem. (solution component i vanished, and atol or atol(i) = 0.)",
    "work space insufficient to finish (see messages)."
  };

//dummy solout fn
extern "C" void solout(long int nr, double t_old, double t, double *y, int *nptr,
                       dop853_ctx_t *ctx, void *userdata, int *irtrn){}

extern "C" int indLin(int cSub, rx_solving_options *op, rx_solving_options_ind *ind,
                      double tp, double *yp_, double tf,
		      double *InfusionRate_, int *on_,
		      t_ME ME, t_IndF  IndF);

extern "C" void rkf78_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ck54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ab_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void abm_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void dop5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void bs_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ros4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void iem_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void sem_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void sb3a_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void sb3am4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void vv_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void mm_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void em_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void trapz_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ssp3_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf32_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk43_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void dop54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void vern65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void vern76_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void vern76_solveWith1PtProbe(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void dop87_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void vern98_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void grk4a_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ind_grk4a(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_grk4a(rx_solve *rx);
extern "C" void ros6_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void backwardEuler_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void gauss6_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void iiic6_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void radauiia5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void geng5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void sdirk43_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void euler_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void midpoint_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void heun_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkssp22_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk3_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkssp53_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkr4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkls44_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkls54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkssp54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkc5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkl5_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rklk5a_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rklk5b_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkb6_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk7_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk8_10_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkcv8_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rk8_12_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks10_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkz10_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rko10_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkh10_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkbs32_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkssp43_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf45_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkt54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkt54_solveWith1PtProbe(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkpp54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkpp54b_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkbs54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkss54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkdp65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkc65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktp64_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv65r_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void dverk65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktf65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktp75_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktmy7_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktmy7s_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv76r_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkss76_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv78_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void dverk78_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkdp85_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rktp86_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv87e_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv87r_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkev87_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkk87_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf89_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv89_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkt98a_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkv98r_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks98_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf108_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkc108_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkb109_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rks1110a_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf1210_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rko129_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void rkf1412_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ind_rkbs32(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkssp43(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkf45(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkt54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkpp54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkpp54b(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkbs54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkss54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkdp65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkc65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktp64(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv65r(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_dverk65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktf65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktp75(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktmy7(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktmy7s(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv76r(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkss76(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv78(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_dverk78(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkdp85(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rktp86(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv87e(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv87r(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkev87(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkk87(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkf89(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv89(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkt98a(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkv98r(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks98(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkf108(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkc108(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkb109(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks1110a(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkf1210(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rko129(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkf1412(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_rkbs32(rx_solve *rx);
extern "C" void par_rkssp43(rx_solve *rx);
extern "C" void par_rkf45(rx_solve *rx);
extern "C" void par_rkt54(rx_solve *rx);
extern "C" void par_rks54(rx_solve *rx);
extern "C" void par_rkpp54(rx_solve *rx);
extern "C" void par_rkpp54b(rx_solve *rx);
extern "C" void par_rkbs54(rx_solve *rx);
extern "C" void par_rkss54(rx_solve *rx);
extern "C" void par_rkdp65(rx_solve *rx);
extern "C" void par_rkc65(rx_solve *rx);
extern "C" void par_rktp64(rx_solve *rx);
extern "C" void par_rkv65r(rx_solve *rx);
extern "C" void par_rkv65(rx_solve *rx);
extern "C" void par_dverk65(rx_solve *rx);
extern "C" void par_rktf65(rx_solve *rx);
extern "C" void par_rktp75(rx_solve *rx);
extern "C" void par_rktmy7(rx_solve *rx);
extern "C" void par_rktmy7s(rx_solve *rx);
extern "C" void par_rkv76r(rx_solve *rx);
extern "C" void par_rkss76(rx_solve *rx);
extern "C" void par_rkv78(rx_solve *rx);
extern "C" void par_dverk78(rx_solve *rx);
extern "C" void par_rkdp85(rx_solve *rx);
extern "C" void par_rktp86(rx_solve *rx);
extern "C" void par_rkv87e(rx_solve *rx);
extern "C" void par_rkv87r(rx_solve *rx);
extern "C" void par_rkev87(rx_solve *rx);
extern "C" void par_rkk87(rx_solve *rx);
extern "C" void par_rkf89(rx_solve *rx);
extern "C" void par_rkv89(rx_solve *rx);
extern "C" void par_rkt98a(rx_solve *rx);
extern "C" void par_rkv98r(rx_solve *rx);
extern "C" void par_rks98(rx_solve *rx);
extern "C" void par_rkf108(rx_solve *rx);
extern "C" void par_rkc108(rx_solve *rx);
extern "C" void par_rkb109(rx_solve *rx);
extern "C" void par_rks1110a(rx_solve *rx);
extern "C" void par_rkf1210(rx_solve *rx);
extern "C" void par_rko129(rx_solve *rx);
extern "C" void par_rkf1412(rx_solve *rx);
extern "C" void ind_ros6(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_backwardEuler(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_gauss6(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_iiic6(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_radauiia5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_geng5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_sdirk43(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_euler(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_midpoint(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_heun(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkssp22(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rk3(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkssp53(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkr4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkls44(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkls54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkssp54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rk5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkc5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkl5(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rklk5a(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rklk5b(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkb6(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rk7(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rk8_10(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkcv8(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rk8_12(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rks10(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkz10(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rko10(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ind_rkh10(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_ros6(rx_solve *rx);
extern "C" void gpu_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ind_gpu(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_gpu(rx_solve *rx);
extern "C" void ros54p_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
extern "C" void ind_ros54p(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_ros54p(rx_solve *rx);
extern "C" void par_backwardEuler(rx_solve *rx);
extern "C" void par_gauss6(rx_solve *rx);
extern "C" void par_iiic6(rx_solve *rx);
extern "C" void par_radauiia5(rx_solve *rx);
extern "C" void par_geng5(rx_solve *rx);
extern "C" void par_sdirk43(rx_solve *rx);
extern "C" void par_euler(rx_solve *rx);
extern "C" void par_midpoint(rx_solve *rx);
extern "C" void par_heun(rx_solve *rx);
extern "C" void par_rkssp22(rx_solve *rx);
extern "C" void par_rk3(rx_solve *rx);
extern "C" void par_rkssp53(rx_solve *rx);
extern "C" void par_rks4(rx_solve *rx);
extern "C" void par_rkr4(rx_solve *rx);
extern "C" void par_rkls44(rx_solve *rx);
extern "C" void par_rkls54(rx_solve *rx);
extern "C" void par_rkssp54(rx_solve *rx);
extern "C" void par_rks5(rx_solve *rx);
extern "C" void par_rk5(rx_solve *rx);
extern "C" void par_rkc5(rx_solve *rx);
extern "C" void par_rkl5(rx_solve *rx);
extern "C" void par_rklk5a(rx_solve *rx);
extern "C" void par_rklk5b(rx_solve *rx);
extern "C" void par_rkb6(rx_solve *rx);
extern "C" void par_rk7(rx_solve *rx);
extern "C" void par_rk8_10(rx_solve *rx);
extern "C" void par_rkcv8(rx_solve *rx);
extern "C" void par_rk8_12(rx_solve *rx);
extern "C" void par_rks10(rx_solve *rx);
extern "C" void par_rkz10(rx_solve *rx);
extern "C" void par_rko10(rx_solve *rx);
extern "C" void par_rkh10(rx_solve *rx);


// Load/store dop853's stiffness-probe state around one dop853() call.  The
// probe runs once per interval, so without carrying hlamb and the verdict
// counters between calls the detector restarts every few accepted steps and can
// never reach its limit -- which is why the composite used to switch only when
// dop853 hard-failed (nlmixr2/rxode2#1307).
static inline void rxStiffLoad(dop853_stiff_t *st, rx_solving_options *op,
                               rx_solving_options_ind *ind) {
  st->hlamb  = ind->autoStiffHlamb;
  st->iasti  = ind->autoStiffIasti;
  st->nonsti = ind->autoStiffNonsti;
  st->naccpt = ind->autoStiffNaccpt;
  // Julia's AutoSwitch test is eigen_est*dt/alg_stability_size > tol; 6.1 is
  // dop853's stability size, so the tolerance scales it.  Julia has two: one
  // for deciding to leave the non-stiff method and one, applied while in stiff
  // mode, for deciding to come back.  Here the detector only ever runs on the
  // primary, so the stiff-mode tolerance is the one that governs a RE-probe --
  // the optimistic retry after this subject has already switched at least once,
  // which autoBackoff marks.  A lower autoSwitchStifftol makes that retry trip
  // sooner, i.e. makes stiff mode stickier, which is what it means in Julia.
  // Both default to 0.9, so a subject that has never switched is unaffected.
  double tol = (ind->autoBackoff > 0) ? op->autoSwitchStifftol
                                      : op->autoSwitchNonstifftol;
  st->threshold = 6.1 * ((tol > 0.0) ? tol : 0.9);
  st->maxStiff = 0;  // 0 = Hairer's 15 verdicts
  st->xLast = 0.0;
}

static inline void rxStiffSave(const dop853_stiff_t *st,
                               rx_solving_options_ind *ind) {
  ind->autoStiffHlamb  = st->hlamb;
  ind->autoStiffIasti  = st->iasti;
  ind->autoStiffNonsti = st->nonsti;
  ind->autoStiffNaccpt = st->naccpt;
}

// nstiff for the composite probe: 1 = evaluate the estimate on every accepted
// step.  It costs 2n flops on quantities the step has already computed, and the
// verdict counters (now persistent) supply the hysteresis.
#define RX_AUTOSWITCH_NSTIFF 1

/* Run one ODE interval with the specified method code.
   On entry:  *xp = interval start time; yp = current state.
   On return: *xp = xout (if successful), yp = updated state.
   *istate <= 0 or ind->rc[0] == -2019 signals failure.
   *idid is set for dop853 (method==0); positive = success, -4 = stiff detected.
   autoSwitchPrimary: when true, dop853 runs its stiffness estimator (and keeps
   its state on ind across intervals), and a failure is the composite's signal to
   fall back rather than a user-visible error. */
static inline void _rxSolveOneInterval(int method, bool autoSwitchPrimary,
                                       int *neq, double *yp, double *xp,
                                       double xout, int *istate, int *idid,
                                       rx_solving_options *op,
                                       rx_solving_options_ind *ind,
                                       int *i, void *ctx,
                                       int eff) {
  // dop853's itol=1 selects the per-compartment tolerance vectors, which is what
  // the main-timeline loop uses (ind_dop0).  This used to pass itol=0 with the
  // scalar op->RTOL/op->ATOL, so a solve whose tolerances differ per compartment
  // -- a sensitivity model, where they are scaled per equation -- integrated its
  // steady-state intervals to different tolerances than the rest of the solve.
  // (Unrelated to the LSODA calls below, whose itol=1 means scalar.)
  int itol = 1;
  // Single-interval / steady-state sub-solves advance the FORWARD primal only.
  // The discrete-adjoint method variants use method code = base + 200 (e.g.
  // rk4s=206 -> rk4=6, liblsodaadj=202 -> liblsoda=2, dop853s=200 -> dop853=0);
  // here they reuse their base method's single-point stepper (the backward
  // sweep is driven separately by the adjoint driver).  Without this the
  // steady-state pre-solve had no matching case and left yp un-advanced,
  // giving divergent ss results.  All base codes are < 200, so the test
  // cleanly identifies adjoint codes.
  if (method >= 200) method -= 200;
  switch (method) {
    case 3:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        *idid = indLin(ind->id, op, ind, *xp, yp, xout, ind->InfusionRate, ind->on,
                       (ind->fns ? ind->fns->me : NULL), (ind->fns ? ind->fns->indf : NULL));
        copyLinCmt(neq, ind, op, yp);
      }
      if (*idid <= 0) {
        ind->rc[0] = *idid;
        badSolveExit(*i);
      } else if (ind->err){
        ind->rc[0] = *idid;
        badSolveExit(*i);
      }
      break;
    case 2:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        // the record loop may have left itask 4 and a tcrit behind xout
        ((lsoda_context_t*)ctx)->opt->itask = 1;
        lsoda((lsoda_context_t*)ctx, yp, xp, xout);
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) {
        rxSolveWarnPush(ind->id, "IDID=%d, %s", *istate, err_msg_ls[-(*istate)-1]);
        ind->rc[0] = -2019;
        break;
      } else if (ind->err){
        ind->rc[0] = -2019;
        *i = ind->n_all_times-1;
        break;
      }
      break;
    case 5:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf78_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 6:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk4_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 7:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ck54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 8:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ab_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 9:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); abm_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 10:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); dop5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 11:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); bs_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 13:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ros4_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 14:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); iem_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 15:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); sem_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 16:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); sb3a_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 17:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); sb3am4_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 18:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); vv_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 19:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); mm_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 20:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); em_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 21:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); cvode_solveWith1Pt(neq, yp, xp, xout, istate, op, ind, ctx); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 22:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); trapz_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 23:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ssp3_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 24:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf32_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 25:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk43_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 26:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); dop54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 27:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); vern65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 28:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        // as a composite's primary, with the stiffness probe dop853 and the
        // device integrators use: a stiff report stops at the last accepted
        // step (*xp) with *idid = -4, for the secondary to continue from
        if (autoSwitchPrimary) {
          vern76_solveWith1PtProbe(neq, yp, xp, xout, istate, op, ind);
          if (*istate == -4) *idid = -4;
        } else {
          vern76_solveWith1Pt(neq, yp, xp, xout, istate, op, ind);
        }
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 29:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); dop87_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 30:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); vern98_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 31:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); grk4a_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 32:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ros6_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 110: case 111: case 112: case 113: case 114: // device integrators (gpu_solve.cpp)
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); gpu_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 108:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); ros54p_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 33:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); backwardEuler_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 34:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); gauss6_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 35:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); iiic6_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 36:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); radauiia5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 37:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); geng5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 38:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); sdirk43_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 39:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); euler_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 40:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); midpoint_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 41:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); heun_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 42:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkssp22_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 43:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk3_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 44:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkssp53_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 45:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks4_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 46:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkr4_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 47:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkls44_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 48:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkls54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 49:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkssp54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 50:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 51:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 52:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkc5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 53:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkl5_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 54:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rklk5a_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 55:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rklk5b_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 56:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkb6_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 57:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk7_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 58:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk8_10_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 59:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkcv8_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 60:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rk8_12_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 61:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks10_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 62:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkz10_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 63:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rko10_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 64:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkh10_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 65:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkbs32_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 66:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkssp43_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 67:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf45_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 68:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        // as a composite's primary, with the stiffness probe dop853 and the
        // device integrators use: a stiff report stops at the last accepted
        // step (*xp) with *idid = -4, for the secondary to continue from
        if (autoSwitchPrimary) {
          rkt54_solveWith1PtProbe(neq, yp, xp, xout, istate, op, ind);
          if (*istate == -4) *idid = -4;
        } else {
          rkt54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind);
        }
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 69:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 70:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkpp54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 71:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkpp54b_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 72:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkbs54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 73:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkss54_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 74:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkdp65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 75:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkc65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 76:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktp64_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 77:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv65r_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 78:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 79:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); dverk65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 80:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktf65_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 81:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktp75_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 82:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktmy7_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 83:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktmy7s_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 84:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv76r_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 85:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkss76_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 86:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv78_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 87:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); dverk78_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 88:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkdp85_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 89:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rktp86_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 90:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv87e_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 91:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv87r_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 92:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkev87_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 93:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkk87_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 94:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf89_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 95:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv89_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 96:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkt98a_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 97:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkv98r_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 98:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks98_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 99:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf108_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 100:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkc108_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 101:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkb109_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 102:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rks1110a_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 103:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf1210_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 104:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rko129_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 105:
      if (!isSameTime(xout, *xp)) { preSolve(op, ind, *xp, xout, yp); rkf1412_solveWith1Pt(neq, yp, xp, xout, istate, op, ind); copyLinCmt(neq, ind, op, yp); }
      if (*istate <= 0) { ind->rc[0] = -2019; break; } else if (ind->err) { ind->rc[0] = -2019; break; } break;
    case 106:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
        {
          int _lrw = 22 + op->neq * max(16, op->neq + 9);
          int _liw = 20 + op->neq;
          int _itol = 1, _itask = 1, _iopt = 1, _mf = 10;
          double rtolInd = rxIndTol(ind, op->RTOL), atolInd = rxIndTol(ind, op->ATOL);
          double _rpar = 0.0; int _ipar = 0;
          F77_CALL(dlsode)(rxode2_dlsode_F, neq, yp, xp, &xout,
                           &_itol, &rtolInd, &atolInd, &_itask,
                           istate, &_iopt, __rworkPool[0].rworkp,
                           &_lrw, __rworkPool[0].iworkp, &_liw,
                           rxode2_dlsode_JAC, &_mf, &_rpar, &_ipar);
        }
        neq[0] = eff;
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) {
        rxSolveWarnPush(ind->id, "IDID=%d, %s", *istate, err_msg_ls[-(*istate)-1]);
        ind->rc[0] = -2019;
        break;
      } else if (ind->err) { ind->rc[0] = -2019; break; }
      break;
    case 107:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
        {
          int _lrw = 22 + 9 * op->neq + 2 * op->neq * op->neq;
          int _liw = 20 + op->neq;
          int _itol = 1, _itask = 1, _iopt = 1;
          double rtolInd = rxIndTol(ind, op->RTOL), atolInd = rxIndTol(ind, op->ATOL);
          // MF 25 (banded finite difference) with iwork(1:2) = ml, mu, as jt 5
          int _mf = rxLsodaBandJt(2, neq[0], __rworkPool[0].iworkp) == 5 ? 25 : 22;
          double _rpar = 0.0; int _ipar = 0;
          F77_CALL(dlsode)(rxode2_dlsode_F, neq, yp, xp, &xout,
                           &_itol, &rtolInd, &atolInd, &_itask,
                           istate, &_iopt, __rworkPool[0].rworkp,
                           &_lrw, __rworkPool[0].iworkp, &_liw,
                           rxode2_dlsode_JAC, &_mf, &_rpar, &_ipar);
        }
        neq[0] = eff;
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) {
        rxSolveWarnPush(ind->id, "IDID=%d, %s", *istate, err_msg_ls[-(*istate)-1]);
        ind->rc[0] = -2019;
        break;
      } else if (ind->err) { ind->rc[0] = -2019; break; }
      break;
    case 1:
      if (!isSameTime(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
        {
          int _lrw = 22 + op->neq * max(16, op->neq + 9);
          int _liw = 20 + op->neq;
          int _itol = 1, _itask = 1, _iopt = 1;
          double rtolInd = rxIndTol(ind, op->RTOL), atolInd = rxIndTol(ind, op->ATOL);
          int _jt = rxLsodaBandJt(rxLsodaJtFor(), neq[0], __rworkPool[0].iworkp);
          F77_CALL(dlsoda)(dydt_lsoda_dum, neq, yp, xp, &xout,
                           &_itol, &rtolInd, &atolInd, &_itask,
                           istate, &_iopt, __rworkPool[0].rworkp,
                           &_lrw, __rworkPool[0].iworkp, &_liw, jdum_lsoda, &_jt);
        }
        neq[0] = eff;
        copyLinCmt(neq, ind, op, yp);
      }
      if (*istate <= 0) {
        rxSolveWarnPush(ind->id, "IDID=%d, %s", *istate, err_msg_ls[-(*istate)-1]);
        ind->rc[0] = -2019;
        break;
      } else if (ind->err){
        ind->rc[0] = -2019;
        break;
      }
      break;
    case 0:
      if (!isSameTimeDop(xout, *xp)) {
        preSolve(op, ind, *xp, xout, yp);
        neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
        double _h0use = (ind->autoHcur > 0.0) ? ind->autoHcur : op->H0;
        dop853_stiff_t _st;
        if (autoSwitchPrimary) rxStiffLoad(&_st, op, ind);
        *idid = dop853(neq,
                       dydt,
                       *xp,
                       yp,
                       xout,
                       ind->rtol2,
                       ind->atol2,
                       itol,
                       solout,
                       0,
                       NULL,
                       DBL_EPSILON,
                       0,
                       0,
                       0,
                       0,
                       ind->HMAX,
                       _h0use,
                       op->mxstep,
                       1,
                       autoSwitchPrimary ? RX_AUTOSWITCH_NSTIFF : -1,
                       0,
                       NULL,
                       0,
                       NULL,
                       ind->id,
                       autoSwitchPrimary ? &_st : NULL
                       );
        if (autoSwitchPrimary) {
          rxStiffSave(&_st, ind);
          // Hand the caller the point the probe actually reached, so the stiff
          // secondary can continue from there rather than redo the interval.
          *xp = _st.xLast;
        }
        neq[0] = eff;
        copyLinCmt(neq, ind, op, yp);
      }
      if (*idid == -4) {
        /* stiffness detected: signal for AutoSwitch; not treated as fatal here */
        ind->rc[0] = -2019;
        break;
      }
      if (*idid < 0) {
        ind->rc[0] = -2019;
        break;
      } else if (ind->err){
        // As the composite's probe this is not a failure: the caller clears
        // ind->err and re-solves with the stiff secondary, so the caller's
        // event loop (*i) is not truncated for an interval about to succeed.
        if (!autoSwitchPrimary) {
          *i = ind->n_all_times-1;
        }
        break;
      }
      break;
  }
}

/* Reactive AutoSwitch hysteresis counter (defined later); used by the
   single-interval composite dispatch below. */
static void rxAutoSwitchCount(rx_solving_options *op, rx_solving_options_ind *ind,
                              bool dop853Tried, bool dop853Failed);

// One interval of an AutoSwitch composite, point to point: probe the primary
// and, when it reports stiffness or fails, hand the rest of the interval to the
// stiff secondary (op->stiff2).  Once persistently stiff (autoMethod==1) the
// probe is skipped.  This is the single-interval sibling of
// rxSegmentAutoSwitch; steady-state dosing advances through here repeatedly.
//
// The previous interval-length Gershgorin pre/post check lived here; it
// over-estimated the spectral radius on the long tau-sized intervals used
// during steady-state solving and spuriously toggled autoMethod, which then
// corrupted the main-timeline (dense) solve.  Dropping it keeps the composite
// consistent across the SS and main-solve paths.
//
// On a switch the secondary continues from wherever the probe got to rather
// than redoing the interval, so a switch costs one integration
// (nlmixr2/rxode2#1307).  dop853, t54 and vern76 report that point (the last
// two through their stiffness probe, src/ode_stiff_probe.h); after any other
// failure the secondary restarts from the saved state.
static inline void solveWith1PtComposite(int *neq, double *yp, double xout, double xp,
                                         int *i, int *istate,
                                         rx_solving_options *op,
                                         rx_solving_options_ind *ind,
                                         void *ctx, int eff) {
  int idid = 1;
  if (ind->autoMethod != 0) {
    // Persistently stiff: go straight to the secondary.
    _rxSolveOneInterval(op->stiff2, false, neq, yp, &xp, xout, istate, &idid,
                        op, ind, i, ctx, eff);
    rxAutoSwitchCount(op, ind, false, false);
    return;
  }
  double _ypStack[64];
  double *_ypDyn = NULL;
  double *_ypSave = (eff <= 64) ? _ypStack
                                : (_ypDyn = (double*)malloc((size_t)eff * sizeof(double)));
  if (_ypSave == NULL) {
    rxSolverFail(ind);
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    return;
  }
  memcpy(_ypSave, yp, (size_t)eff * sizeof(double));
  double _xpOrig = xp;
  _rxSolveOneInterval(op->stiff, true, neq, yp, &xp, xout, istate, &idid,
                      op, ind, i, ctx, eff);
  bool _failed = (idid <= 0 || ind->rc[0] == -2019 || ind->err != 0);
  if (_failed) {
    bool _stiffStop = (idid == -4);
    ind->rc[0] = 0; ind->err = 0; ind->errExt = 0; *istate = 1; idid = 1;
    rxSolveDiagClear(ind->id); // the secondary takes over: not a failure
    // yp/xp are the probe's last fully accepted step when the primary is dop853
    // and it got anywhere; otherwise rewind to the interval start.
    // A t54/vern76 probe's stiff report (idid -4) also stops at its last
    // accepted step; any other failure rewinds.
    bool _continueFrom = (op->stiff == 0 || _stiffStop) &&
      ((xout > _xpOrig) ? (xp > _xpOrig && xp < xout)
                        : (xp < _xpOrig && xp > xout));
    if (!_continueFrom) {
      memcpy(yp, _ypSave, (size_t)eff * sizeof(double));
      xp = _xpOrig;
    }
    _rxSolveOneInterval(op->stiff2, false, neq, yp, &xp, xout, istate, &idid,
                        op, ind, i, ctx, eff);
  }
  if (_ypDyn != NULL) free(_ypDyn);
  rxAutoSwitchCount(op, ind, true, _failed);
}

static void rxDelaySSSolve(int *neq, double *yp, double xp, double xout,
                           rx_solving_options *op, rx_solving_options_ind *ind,
                           int eff, void *ctx);

// Whether the individual's (possibly overridden) state count is pure linCmt().
// The carry states come last, so in a pure linCmt() model an override that
// drops exactly them is still pure linCmt() (nlmixr2est's nlm pred solve beside
// a carrying gradient model); sent to the ODE branch its neqOde is negative.
static inline bool indIsPureLinCmt(rx_solving_options_ind *ind,
                                   rx_solving_options *op) {
  const int linStates = op->numLinSens + op->numLin;
  if (op->neq != linStates + op->numLinCarry) return false;
  const int eff = rxEffNeq(ind, op);
  return eff == op->neq || (op->numLinCarry > 0 && eff > 0 && eff == linStates);
}

// A pushed (evid_()) dose has no values of its own: the ones at its time are
// read once and kept for the whole cycle
struct ssRecCovScope {
  rx_solving_options_ind *ind;
  int old, oldIn;
  ssRecCovScope(rx_solving_options_ind *ind_, int id, int i) :
    ind(ind_), old(rxSsCovRec), oldIn(ind_->_update_par_ptr_in) {
    if (ind->idx < 0) return;
    if (ind->ix[i] < ind->n_all_times_orig) {
      rxSsCovRec = i;
    } else {
      _update_par_ptr(NA_REAL, id, ind->rx ? ind->rx : &rx_global, i);
      ind->_update_par_ptr_in = 1;
    }
  }
  ~ssRecCovScope() { rxSsCovRec = old; ind->_update_par_ptr_in = oldIn; }
};

// Holds that record's covariates and position over one integration: every
// route runs as at the ss dose record `rec`, so lag()/lead() count records from
// it, not from a companion or stop record sorted behind later records (#3063)
struct ssRecHold : rxReadAt {
  ssRecHold(rx_solving_options_ind *i, int rec) : rxReadAt(i) {
    if (rxSsCovRec >= 0) given(rxSsCovRec);
    ind->idx = rec;
  }
};

static inline void solveWith1Pt(int *neq,
                                int *BadDose,
                                double *InfusionRate,
                                double *dose,
                                double *yp,
                                double xout, double xp, int id,
                                int *i, int nx,
                                int *istate,
                                rx_solving_options *op,
                                rx_solving_options_ind *ind,
                                t_update_inis u_inis,
                                void *ctx){
  int idid = 1;
  ssRecHold ssRec(ind, *i);
  // Per-individual effective neq under neqOverride; allocations are still
  // sized for op->neq, only stepping uses the smaller stride.
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  // neqOde is below 0 for a pure linCmt() model whose override drops the carry
  // states: no ODEs, and ind_linCmt() brings no solver context
  if (eff > 0 && (neqOde == 0 || indIsPureLinCmt(ind, op))) {
    if (!isSameTime(xout, xp)) {
      preSolve(op, ind, xp, xout, yp);
      linSolve(neq, ind, yp, &xp, xout);
    }
  } else if (ind->delaySS && xout > xp) {
    // steady state of a delay() model: record the history (rxode2#1447)
    rxDelaySSSolve(neq, yp, xp, xout, op, ind, eff, ctx);
  } else if (op->stiff2 > 0) {
    solveWith1PtComposite(neq, yp, xout, xp, i, istate, op, ind, ctx, eff);
  } else {
    /* Single (non-composite) method: run it directly. */
    _rxSolveOneInterval(op->stiff, false, neq, yp, &xp, xout, istate, &idid,
                        op, ind, i, ctx, eff);
  }
}


// rxControl(ssMethod=): 0 plain iteration, 1 Anderson acceleration (#1762)
extern int ssMethod_global;

// One solve of a steady-state cycle, which runs on a 0..ii clock: tad() counts
// from the cycle's dose at clock 0, and the dose times are restored after (#1585)
static inline void solveSSCycle(int *neq,
                                int *BadDose,
                                double *InfusionRate,
                                double *dose,
                                double *yp,
                                double xout, double xp, int id,
                                int *i, int nx,
                                int *istate,
                                rx_solving_options *op,
                                rx_solving_options_ind *ind,
                                t_update_inis u_inis,
                                void *ctx) {
  int cmt = ind->cmt;
  bool hasCmt = cmt >= 0 && cmt < op->neq + op->extraCmt;
  double tlast = ind->tlast;
  double tlastS = hasCmt ? ind->tlastS[cmt] : 0.0;
  ind->tlast = ind->curShift;
  if (hasCmt) ind->tlastS[cmt] = ind->curShift;
  // a switch that moves with a parameter (`tad() > 1` after a lagged dose, `t > p`): the
  // cycle stops there for its jump.
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  double done = R_NegInf;
  const bool clock = _esMtN(ind, neq[0], xp, yp) > _esClockFrom(rx, ind);
  _esTlCycle slots(ind, cmt, neq[0], clock);
  while (clock) {
    double tau = _esClockNext(rx, ind, neq[0], xp, xout, done, yp);
    if (!(tau < xout)) break;
    if (tau > xp && !isSameTime(tau, xp)) {
      solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
                   tau, xp, id, i, nx, istate, op, ind, u_inis, ctx);
      xp = tau;
    }
    _esClockJump(rx, ind, id, neq[0], yp, tau);
    *istate = 1;
    done = tau;
  }
  solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
               xout, xp, id, i, nx, istate, op, ind, u_inis, ctx);
  _rxEsSSClock = xout;
  ind->tlast = tlast;
  if (hasCmt) ind->tlastS[cmt] = tlastS;
}

//' This function is used to check if the steady state can be handled
//' by the pre-solved linear solutions
//'
//' @param op The rx solving options
//'
//' @param ind The rx solving individual options
//'
//' @param idx The index of the current dose
//'
//' @return 1 if the steady state can be handled, 0 otherwise
//'
//' Currently this requires:
//'
//' - Only linCmt() is defined (no mixed ODE/solved)
//' - The dose is to the depot or central compartment
//' - The dose adds to the amount (not a replace or multiply record)
static inline int canHandleSSLinear(rx_solving_options *op, rx_solving_options_ind *ind, int idx) {
  if (op->ssSolved == 1 && op->neq == op->numLinSens + op->numLin + op->numLinCarry) {
    int evid = getEvid(ind, idx);
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (whI == EVIDF_REPLACE || whI == EVIDF_MULT) return 0;
    if (op->depotLin) {
      return (cmt == 0 || cmt == 1);
    } else {
      return (cmt == 0);
    }
  }
  return 0;
}

// steady-state bolus from the linear solution; returns 1 when it applies
static inline int handleSSbolusLinear(int *neq,
                                      int *BadDose,
                                      double *InfusionRate,
                                      double *dose,
                                      double *yp,
                                      double *xout, int id,
                                      int *i, int nx,
                                      int *istate,
                                      rx_solving_options *op,
                                      rx_solving_options_ind *ind,
                                      t_update_inis u_inis,
                                      void *ctx,
                                      double *xout2,
                                      double *xp2,
                                      double *curIi,
                                      int adjustEvidBolusLag) {
  if (!canHandleSSLinear(op, ind, ind->ix[*i])) return 0;
  // only a linear solved, use calculated steady state instead of
  // solved steady state.
  //
  // First set the steady state options for linCmtA or linCmtB
  ind->linSS = 3;
  ind->linSStau = *curIi;

  // use handle evid to figure out what dose is applied

  double ydum[2];
  ydum[0] = ydum[1] = 0;

  // here dose can be to the depot or central compartment
  ind->idx=*i;
  *xout2 = *xp2 + *curIi;
  int evid = getEvid(ind, ind->ix[*i])-adjustEvidBolusLag;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  ind->linSSbolusCmt = cmt;
  // Use "real" xout for handle_evid functions.
  handle_evid(getEvid(ind, ind->ix[*i])-adjustEvidBolusLag, neq[0],
              BadDose, InfusionRate, dose, ydum,
              *xout, neq[1], ind);
  ind->ixds--; // This dose stays in place

  ind->linSSvar = ydum[cmt];
  solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
               *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
  ind->linSS = 0; // reset to normal solve

  if (yp[cmt] > 0) {
    // now advance system by the bolus time to get the right derivatives
    // and use the trough concentrations (as expected in this function)
    *xp2 = *xout2;
    *xout2 = *xp2 + *curIi;
    solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
                 *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    return 1;
  }
  return 0;
}

// test one iterated steady-state bolus; returns 1 to stop iterating
static inline int ssBolusDone(int nDose, int minSS, int maxSS, int *neq,
                              double *yp, int *i,
                              rx_solving_options *op,
                              rx_solving_options_ind *ind,
                              int *canBreak) {
  *canBreak=1;
  if (nDose < minSS || (nDose == 1 && ind->rc[0] == -2019)) {
    if (ind->rc[0]== -2019){
      badSolveExit(*i);
      return 1;
    }
    for (int k = rxEffNeq(ind, op); k--;) {
      ind->solveLast[k] = yp[k];
    }
    *canBreak=0;
    return 0;
  }
  if (ind->rc[0] == -2019){
    for (int k = neq[0]; k--;) {
      yp[k] = ind->solveLast[k];
    }
    ind->rc[0] = 2019;
    return 1;
  }
  for (int k = neq[0]; k--;){
    if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast[k])){
      *canBreak=0;
    }
    ind->solveLast[k] = yp[k];
  }
  return *canBreak || nDose >= maxSS;
}

// How the steady state of the ss dose being handled was found, for the reversal
struct adjSsSearch {
  std::vector<double> start;    // the state the search started from
  std::vector<char> current;    // 1: that state has its value from before the dose, not an initial condition
  int n = 0;                    // plain periods from there to the steady state (0: not known, or an accelerated step)
  double time = 0.0, rate = 0.0;   // a continuous infusion: its time from there, and its rate
  // the tolerance stopped the search later than it could have: how long it ran moves with the parameters
  bool byTol = false;
  bool met = true;   // the last period met the tolerance: the solved state is the fixed point
  // the covariates the initial conditions of the start read (empty: none applied), and their d x0/dp there
  std::vector<double> par, dx0;
};
// the covariates u_inis() read in the subject's solve: the start, then each reset
struct rxAdjIniCov { std::vector<std::vector<double> > sets; const void *ind = NULL; };
RX_TLS_OBJ(static, rxAdjIniCov, _rxAdjIni);
static void rxAdjCovGet(const rx_solving_options_ind *ind, const rx_solving_options *op, std::vector<double> &v) {
  rxMemAssign(adjointSsState, v, op->do_par_cov ? op->ncov : 0, 0.0);
  for (int k = (int)v.size(); k--;) if (op->par_cov[k]) v[k] = ind->par_ptr[op->par_cov[k] - 1];
}
static void rxAdjCovPut(rx_solving_options_ind *ind, const rx_solving_options *op, const std::vector<double> &v) {
  for (int k = (int)v.size(); k--;) if (op->par_cov[k]) ind->par_ptr[op->par_cov[k] - 1] = v[k];
}
void rxAdjIniKeep(rx_solving_options_ind *ind, rx_solving_options *op, bool reset) {
  if (!reset) { _rxAdjIni.sets.clear(); _rxAdjIni.ind = ind; }
  _rxAdjIni.sets.push_back(std::vector<double>());
  rxAdjCovGet(ind, op, _rxAdjIni.sets.back());
}
RX_TLS_OBJ(static, adjSsSearch, _adjSSsearch);
// adjSsSearch::byTol of a search that ended at its n-th period; moved: the tolerance, not a fixed rule, ended it
static inline bool ssByTol(int moved, int n, int minSS) { return moved && n > minSS; }

// rxControl(ssMethod="anderson") for the steady-state bolus loop: the
// accelerated map is trough -> trough; a fixed dose count (minSS == maxSS) is
// never accelerated, nor a delay() model, whose recorded history must come
// from consecutive cycles (#1762)
class rxSsBolusAnderson {
public:
  rxSsBolusAnderson(rx_solving_options *op, rx_solving_options_ind *ind,
                    int neq, int minSS, int maxSS) : n(neq) {
    if (ssMethod_global == 1 && minSS < maxSS && !op->hasDelay) {
      aa.init(neq, ind->ssAtol, ind->ssRtol, rxSensLayDepth(rxSsLayTls, neq));
      if (aa.on) xin.assign(ind->solveLast, ind->solveLast + neq);
    }
  }

  // ssBolusDone() plus the accelerated convergence test; returns 1 to stop.
  // nDose restarts from where acceleration began when it gives up
  bool done(int &nDose, int minSS, int maxSS, int *neq, double *yp, int *i,
            rx_solving_options *op, rx_solving_options_ind *ind,
            int *canBreak) {
    bool failed = ind->rc[0] == -2019;
    if (failed && aa.on && aa.mixed) {
      // a cycle from an accelerated input failed: keep the last true cycle
      std::copy(aa.last(), aa.last() + n, ind->solveLast);
    }
    bool ret = ssBolusDone(nDose, minSS, maxSS, neq, yp, i, op, ind, canBreak);
    if (failed || !aa.on) return ret;
    if (ret && *canBreak && !aa.settled(xin.data(), yp, ind->ssAtol, ind->ssRtol)) {
      // a small residual alone is not enough: the input must have settled too
      *canBreak = 0;
      ret = nDose >= maxSS;
    }
    if (ret && !*canBreak && aa.giveUp()) {
      // maxSS doses without converging: give plain iteration's result
      std::copy(aa.start(), aa.start() + n, yp);
      std::copy(yp, yp + n, ind->solveLast);
      nDose = nDoseAA - 1;
      jumped = false;
      ret = false;
    }
    return ret;
  }

  // every period since the start was a plain one
  bool plain() const { return !jumped; }

  // yp = P(xin) becomes the next input, which ssBolusDone() compares
  // against; the first output is the first trough, so it starts the history,
  // and acceleration starts once minSS doses are given
  void cycleEnd(rx_solving_options *op, rx_solving_options_ind *ind,
                double *yp, int &nDose, int minSS) {
    if (!aa.on) return;
    if (nDose > 1 && nDose >= minSS) {
      if (nDoseAA == 0) nDoseAA = nDose;
      if (!aa.step(yp, xin.data(), ind->ssAtol, ind->ssRtol) && aa.fellBack) {
        // no fixed point reached: iterate plainly from where acceleration
        // started, as if it had never run
        std::copy(aa.start(), aa.start() + n, yp);
        nDose = nDoseAA - 1;
        jumped = false;
      } else if (aa.mixed) {
        jumped = true;
      }
      std::copy(yp, yp + n, ind->solveLast);
    }
    std::copy(yp, yp + n, xin.begin());
  }

private:
  rxSsAnderson aa;
  int n;
  std::vector<double> xin;
  bool jumped = false;
  int nDoseAA = 0;
};

// iterate steady-state boluses until converged between minSS and maxSS doses
// An ss bolus of a model with splitBolus(): the copies of the record into the other targets (the dose of an adjoint's tangent
// states) sit next to it (the table sorts them before or after), one dose each, with the same flag and interval.  They are part of the same steady-state cycle, so
// every dosing of the record in the cycles applies them too (and, once the steady state is found, the main loop skips them).
struct ssCompRec { int pos, dose; };
RX_TLS_OBJ(static, std::vector<ssCompRec>, _ssComp);
// is the 0-based compartment c one of the splitBolus() targets
static inline bool ssCompanionIsSplit(rx_solve *rx, int c) {
  for (int k = 0; k < RX_SPLIT_BOLUS_N(rx); ++k) {
    if (c + 1 == RX_SPLIT_BOLUS(rx)[k]) return true;
  }
  return false;
}
// is dose record r a bolus copy with the same steady-state flag and interval
static inline bool ssCompanionMatches(rx_solve *rx, rx_solving_options_ind *ind, int r, int ev, int w0, double curIi) {
  if (isObs(ev) || !isDose(ev)) return false;
  int w2, c2, w1002, wI2, w02;
  getWh(ev, &w2, &c2, &w1002, &wI2, &w02);
  if (wI2 != 0 || w02 != w0 || getIi(ind, r) != curIi) return false;
  return ssCompanionIsSplit(rx, c2);
}
static inline void ssCompanionsFind(rx_solve *rx, rx_solving_options_ind *ind, int i, double curIi) {
  _ssComp.clear();
  if (RX_SPLIT_BOLUS(rx) == NULL || RX_SPLIT_BOLUS_N(rx) < 2) return;
  int w, c, w100, wI, w0;
  getWh(getEvid(ind, ind->ix[i]), &w, &c, &w100, &wI, &w0);
  // (the table sorts the copies before or after the source: the first of the group leads)
  if (wI != 0 || !ssCompanionIsSplit(rx, c)) return;
  double t0 = getAllTimes(ind, ind->ix[i]);
  for (int p = i + 1; p < ind->n_all_times; ++p) {
    int r = ind->ix[p], ev = getEvid(ind, r);
    if (getAllTimes(ind, r) != t0) break;
    if (!ssCompanionMatches(rx, ind, r, ev, w0, curIi)) continue;
    int d = getDoseNumberFromIndex(ind, r);
    if (d >= 0) _ssComp.push_back(ssCompRec{p, d});
  }
}
// dose the companions as the record itself is dosed
static inline void ssCompanionsDose(int *neq, int *BadDose, double *InfusionRate, double *dose, double *yp, double xout,
                                    rx_solving_options_ind *ind, int adjustEvid) {
  if (_ssComp.empty()) return;
  int idx0 = ind->idx, ixds0 = ind->ixds, wh = ind->wh, cmt = ind->cmt, wh100 = ind->wh100, whI = ind->whI, wh0 = ind->wh0;
  for (size_t k = 0; k < _ssComp.size(); ++k) {
    ind->idx = _ssComp[k].pos; ind->ixds = _ssComp[k].dose;
    handle_evid(getEvid(ind, ind->ix[_ssComp[k].pos]) - adjustEvid, neq[0], BadDose, InfusionRate, dose, yp, xout, neq[1], ind);
  }
  ind->idx = idx0; ind->ixds = ixds0; ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
}
static inline void ssCompanionsIgnore(rx_solving_options_ind *ind) {
  for (size_t k = 0; k < _ssComp.size(); ++k) pushIgnoredDose(_ssComp[k].dose, ind);
}

// An ss modeled-rate / modeled-duration infusion with tangent copies (the adjoint's z = (x, T) model: splitInfusion() copies the record
// into the tangent states, and the stop of a copy of a moving window is marked ii < 0, a net-zero input).  Every copy is part of the same
// steady-state cycle as the source infusion: the start and the stop of each member are applied in every cycle with the lead's (the
// first record of the group leads), and after the steady state the members' stops are pushed like the lead's, a net-zero stop also
// taking the infused amount back.  The group exists only when a member's stop is marked net-zero.
struct ssInfCompRec { int pos, ixds, offPos, offIxds, cmt; double rateOff; bool netZero; };
RX_TLS_OBJ(static, std::vector<ssInfCompRec>, _ssInfComp);
static thread_local bool _ssInfLeadNetZero = false;
static inline int ssRawPos(rx_solving_options_ind *ind, int raw) {
  for (int p = 0; p < ind->n_all_times; ++p) if (ind->ix[p] == raw) return p;
  return -1;
}
// dose k has the lead's kind, time, ii and amount: sets its compartment c2
static inline bool ssInfCompDoseMatches(rx_solving_options_ind *ind, int k, int wI, int w0, double t0, double curIi,
                                        double amt0, int &c2) {
  int raw = ind->idose[k], ev = getEvid(ind, raw);
  if (isObs(ev) || !isDose(ev)) return false;
  int w2, w1002, wI2, w02;
  getWh(ev, &w2, &c2, &w1002, &wI2, &w02);
  return !(wI2 != wI || w02 != w0 || getAllTimes(ind, raw) != t0 || getIiNumber(ind, k) != curIi || getDose(ind, raw) != amt0);
}
// the stop offRaw closes compartment c2's window of kind wI at tOff0 (to within rounding)
static inline bool ssInfCompStopMatches(rx_solving_options_ind *ind, int offRaw, int c2, int wI, double tOff0) {
  int wo, co, wo100, wIo, wo0;
  getWh(getEvid(ind, offRaw), &wo, &co, &wo100, &wIo, &wo0);
  if (co != c2 || wIo != (wI == EVIDF_MODEL_RATE_ON ? EVIDF_MODEL_RATE_OFF : EVIDF_MODEL_DUR_OFF)) return false;
  // (a copy over the source's window, ii <= -2, comes only from a split and closes with the source; its stop is not resolved yet)
  if (rxIiFOnly(getIi(ind, offRaw))) return true;
  double tOff = getAllTimes(ind, offRaw);
  return !(fabs(tOff - tOff0) > 1e-10 * (fabs(tOff0) > 1.0 ? fabs(tOff0) : 1.0));
}
// dose k as a member of the lead's group (same kind, time, ii and amount as a split copy has; its stop follows it and closes the lead's
// window to within rounding, so an unrelated infusion at the same time is not taken in): fills rec, returns false otherwise
static inline bool ssInfCompMember(rx_solving_options_ind *ind, int k, int wI, int w0, double t0, double curIi,
                                   double amt0, double tOff0, ssInfCompRec &rec) {
  int c2;
  if (!ssInfCompDoseMatches(ind, k, wI, w0, t0, curIi, amt0, c2)) return false;
  int raw = ind->idose[k], offRaw = ind->idose[k + 1];
  if (!ssInfCompStopMatches(ind, offRaw, c2, wI, tOff0)) return false;
  int pos = ssRawPos(ind, raw), offPos = ssRawPos(ind, offRaw);
  if (pos < 0 || offPos < 0) return false;
  rec = ssInfCompRec{pos, k, offPos, k + 1, c2, getDose(ind, offRaw), rxIiNetZero(getIi(ind, offRaw))};
  return true;
}
static inline void ssInfCompFind(rx_solving_options_ind *ind, int leadIxds, double curIi) {
  _ssInfComp.clear();
  _ssInfLeadNetZero = false;
  if (leadIxds < 0 || leadIxds + 1 >= ind->ndoses) return;
  int leadRaw = ind->idose[leadIxds];
  int w, c, w100, wI, w0;
  getWh(getEvid(ind, leadRaw), &w, &c, &w100, &wI, &w0);
  if (wI != EVIDF_MODEL_RATE_ON && wI != EVIDF_MODEL_DUR_ON) return;
  _ssInfLeadNetZero = rxIiNetZero(getIi(ind, ind->idose[leadIxds + 1]));
  bool anyNz = _ssInfLeadNetZero;
  double t0 = getAllTimes(ind, leadRaw), amt0 = getDose(ind, leadRaw), tOff0 = getAllTimes(ind, ind->idose[leadIxds + 1]);
  ssInfCompRec rec;
  for (int k = 0; k + 1 < ind->ndoses; ++k) {
    if (k == leadIxds || !ssInfCompMember(ind, k, wI, w0, t0, curIi, amt0, tOff0, rec)) continue;
    anyNz = anyNz || rec.netZero;
    _ssInfComp.push_back(rec);
  }
  if (!anyNz) { _ssInfComp.clear(); _ssInfLeadNetZero = false; }
}
// apply the members' starts (on) or stops (off) as the record itself is applied
static inline void ssInfCompApply(bool on, int *neq, int *BadDose, double *InfusionRate, double *dose, double *yp, double xout,
                                  rx_solving_options_ind *ind) {
  if (_ssInfComp.empty()) return;
  int idx0 = ind->idx, ixds0 = ind->ixds, wh = ind->wh, cmt = ind->cmt, wh100 = ind->wh100, whI = ind->whI, wh0 = ind->wh0;
  for (size_t k = 0; k < _ssInfComp.size(); ++k) {
    const ssInfCompRec &m = _ssInfComp[k];
    ind->idx = on ? m.pos : m.offPos; ind->ixds = on ? m.ixds : m.offIxds;
    handle_evid(getEvid(ind, ind->idose[ind->ixds]), neq[0], BadDose, InfusionRate, dose, yp, xout, neq[1], ind);
  }
  ind->idx = idx0; ind->ixds = ixds0; ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
}
// the stop of a member pushed after the steady state: a rate adjustment, and for a net-zero copy the modeled-stop flag (the stop takes
// the infused amount back, as the translated stop record does)
static inline void ssInfPushStop(double time, double rateOff, int cmt0, bool netZero, int adjEvid, rx_solving_options_ind *ind) {
  if (!netZero) { pushDosingEvent(time, rateOff, adjEvid, ind); return; }
  rxSsNzStopRemember(ind, time, cmt0, ind->curDoseS[cmt0]);
  int c1 = cmt0 + 1;
  int ev = (c1 / 100) * 100000 + EVIDF_MODEL_RATE_OFF * 10000 + (c1 % 100) * 100 + EVID0_RATEADJ;
  pushDosingEvent(time, rateOff, ev, ind);
}

// the members' stop rates read again from their stop records, which each
// member's start re-reads a state-dependent rate() into (rxode2#2636)
static inline void ssInfCompRatesReread(rx_solving_options_ind *ind) {
  for (size_t k = 0; k < _ssInfComp.size(); ++k) {
    _ssInfComp[k].rateOff = getDose(ind, ind->idose[_ssInfComp[k].offIxds]);
  }
}

static inline void handleSSbolusIterate(int *neq,
                                        int *BadDose,
                                        double *InfusionRate,
                                        double *dose,
                                        double *yp,
                                        double *xout, int id,
                                        int *i, int nx,
                                        int *istate,
                                        rx_solving_options *op,
                                        rx_solving_options_ind *ind,
                                        t_update_inis u_inis,
                                        void *ctx,
                                        double *xout2,
                                        double *xp2,
                                        double *curIi,
                                        int *canBreak,
                                        int adjustEvidBolusLag,
                                        int minSS, int maxSS) {
  // advance to trough; like NONMEM every cycle runs on a clock from 0 to ii,
  // so a model reading t has a fixed point (#1585)
  ind->idx=*i;
  *xp2 = 0.0;
  *xout2 = *curIi;
  for (int k = rxEffNeq(ind, op); k--;) {
    ind->solveLast[k] = yp[k];
  }
  // restart: the cycle clock is not the solver's last time
  *istate=1;
  // yp is last solve or y0
  solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
  *xp2 = *xout2;
  int evid=0;
  // rxControl(ssMethod="anderson") accelerates the trough map (#1762)
  rxSsBolusAnderson aa(op, ind, neq[0], minSS, maxSS);
  for (int nDose = 1; ; nDose++) {
    if (aa.done(nDose, minSS, maxSS, neq, yp, i, op, ind, canBreak)) {
      _adjSSsearch.n = aa.plain() ? nDose : 0;
      _adjSSsearch.byTol = ssByTol(*canBreak, nDose, minSS);
      _adjSSsearch.met = *canBreak != 0;
      break;
    }
    aa.cycleEnd(op, ind, yp, nDose, minSS);
    ind->idx=*i;
    *xp2 = 0.0;
    *xout2 = *curIi;
    // Use "real" xout for handle_evid functions.
    evid = getEvid(ind, ind->ix[*i])-adjustEvidBolusLag;
    handle_evid(evid, neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout, neq[1], ind);
    ssCompanionsDose(neq, BadDose, InfusionRate, dose, yp, *xout, ind, adjustEvidBolusLag);
    // restart so lsoda integrates from the dosed yp, not its internal state
    *istate=1;
    // yp is last solve or y0
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    ind->ixds--; // This dose stays in place
    // REprintf("ixds-- #2\n");
    *istate=1;
    *xp2 = *xout2;
  }
}

extern "C" void handleSSbolus(int *neq,
                              int *BadDose,
                              double *InfusionRate,
                              double *dose,
                              double *yp,
                              double *xout, double xp, int id,
                              int *i, int nx,
                              int *istate,
                              rx_solving_options *op,
                              rx_solving_options_ind *ind,
                              t_update_inis u_inis,
                              void *ctx,
                              rx_solve *rx,
                              double *xout2,
                              double *xp2,
                              double *curIi,
                              int *canBreak,
                              int adjustEvidBolusLag,
                              bool giveFirst) {
  ind->ssTime = *xp2;
  // yp holds the first dose (given below when giveFirst) and an ss lag adds one
  // after this, so minSS and maxSS count every dose before the steady-state one
  int isSsLag = ind->wh0 == EVID0_SS20 || ind->wh0 == EVID0_SS0;
  int minSS = max2(op->minSS - isSsLag, 1);
  int maxSS = max2(op->maxSS - isSsLag, minSS);
  if (giveFirst) {
    ind->idx = *i;
    handle_evid(getEvid(ind, ind->ix[*i])-adjustEvidBolusLag, neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout, neq[1], ind);
    ssCompanionsDose(neq, BadDose, InfusionRate, dose, yp, *xout, ind, adjustEvidBolusLag);
    *rxSsRestarted() = 0;
    ind->ixds--; // This dose stays in place
  }
  // linCmt() iterates a fixed dose count (minSS == maxSS) and stops at minSS
  // doses when converged there, as the ODE solve does; otherwise its steady
  // state is exact (#1500)
  if (minSS < maxSS && canHandleSSLinear(op, ind, ind->ix[*i])) {
    std::vector<double> y0(yp, yp + neq[0]);
    double xp20 = *xp2, xout20 = *xout2;
    // the linCmt() adjoint follows the closed form only: no iterate-first stop for it
    if (!rxLcAdjActive()) {
      handleSSbolusIterate(neq, BadDose, InfusionRate, dose, yp, xout, id, i, nx,
                           istate, op, ind, u_inis, ctx, xout2, xp2, curIi,
                           canBreak, adjustEvidBolusLag, minSS, minSS);
      if (*canBreak) {
        ind->ssTime = NA_REAL;
        return;
      }
      std::copy(y0.begin(), y0.end(), yp);
      *xp2 = xp20; *xout2 = xout20; *istate = 1;
    }
    if (handleSSbolusLinear(neq, BadDose, InfusionRate, dose, yp, xout, id, i,
                            nx, istate, op, ind, u_inis, ctx, xout2, xp2,
                            curIi, adjustEvidBolusLag)) {
      ind->ssTime = NA_REAL;
      return;
    }
    std::copy(y0.begin(), y0.end(), yp);
    *xp2 = xp20; *xout2 = xout20; *istate = 1;
  }
  handleSSbolusIterate(neq, BadDose, InfusionRate, dose, yp, xout, id, i, nx,
                       istate, op, ind, u_inis, ctx, xout2, xp2, curIi,
                       canBreak, adjustEvidBolusLag, minSS, maxSS);
  // canBreak is only unset when maxSS doses were given without converging
  if (!*canBreak) ssNotConverged(op->minSS, op->maxSS, ind->rc[0]);
  ind->ssTime = NA_REAL;
}

// Adjoint steady-state INFUSION handoff.  rk4s.cpp is #included into this
// translation unit, so the rk4s discrete-adjoint driver reads these directly.
// When op->adjoint, the steady-state infusion dispatch below publishes the
// converged period's on/off durations, rate, and compartment so ind_rk4s_0 can
// record one steady-state period (infusion ON for _adjSSinfDur, OFF for
// _adjSSinfDur2) for the monodromy IC term.  Fixed-rate infusions with
// dur < ii only (dR/dp == 0, single on/off window per period); other ss cases
// leave _adjSSinfKind at its handleSS-entry value so the driver can guard them.
//   kind: 0 none, 1 fixed-rate periodic infusion (dur<ii), 2 unhandled ss
static thread_local int    _adjSSinfKind = 0;
static thread_local int    _adjSSinfCmt = -1;
// ss==1 BOLUS period, published for the liblsodaadj multistep driver (whose ss
// pre-solve is recording-paused, so it re-records one ss period for the monodromy
// IC using this interval; the rk4s framework uses its own event-derived _ssPend*).
// 0 = no bolus ss this window.  Dose Jacobian is I, so only the period is needed.
static thread_local double _adjSSbolusIi = 0.0;
// a LAGGED ss bolus (modeled alag): the lag modulo ii (the record's state is the periodic solution before the dose, which arrives
// that long after the record); -1 without a lag
static thread_local double _adjSSbolusLag = -1.0;
// the ss dose being handled is an ss = 2 (superposition) one: the state after it is the state before plus the added regimen's steady
// state (published in _adjSS2peak), which is what the backward fill differentiates
static thread_local int _adjSSdo2 = 0;
// a LAGGED ss infusion: the lag modulo ii (the record's state is the periodic one before the lagged start); -1 without a lag
static thread_local double _adjSSinfLag = -1.0;
RX_TLS_OBJ(static, std::vector<double>, _adjSS2peak);   // (declared here for the snapshot below; documented at its uses)
// what the ss = 2 dose added to the state (the saved state before it): the added regimen's own state is the state after minus this
RX_TLS_OBJ(static, std::vector<double>, _adjSS2add);
// Two-phase steady-state infusion period: rate _adjSSinfRate for _adjSSinfDur,
// then rate _adjSSinfRate2 for _adjSSinfDur2.  Fixed-rate periodic (dur<ii) uses
// (R, dur) then (0, ii-dur); large-duration (dur>=ii, overlapping infusions)
// uses ((numDoseInf+1)*R, offTime) then (numDoseInf*R, addTime).
static thread_local double _adjSSinfDur = 0.0, _adjSSinfDur2 = 0.0, _adjSSinfRate = 0.0, _adjSSinfRate2 = 0.0;
// MODELED rate()/dur() steady-state infusion: the ON duration D depends on the
// parameters (moving boundary), so the monodromy B gets a forcing term dR/dp over
// the ON phase and a transversality term at the ON->OFF boundary.  0 = fixed rate
// (no augmentation), 1 = modeled rate, 2 = modeled dur; _adjSSinfAmt is the dose
// amount (the boundary factor is -(amt/R)*durMult, durMult = 1 rate / amt dur).
static thread_local int    _adjSSinfModeled = 0;
static thread_local double _adjSSinfAmt = 0.0;      // F-adjusted (F*amt)
static thread_local double _adjSSinfAmtRaw = 0.0;   // raw (non-F) amt, for the dF dual
// a modeled infusion as long as ii or longer: the earlier periods' infusions still running at the dose (numDoseInf), and
// how many of them end at the dose itself with no stop pushed (1 for one exactly as long as ii)
static thread_local int    _adjSSinfOver = 0, _adjSSinfOverNow = 0;
// FIXED-rate (1) or fixed-duration (2) ss infusion with a modeled F: F stretches a
// fixed-rate ON phase (dF weight: the raw amount at the ON->OFF boundary) and
// scales a fixed-duration rate (dF weight: the raw rate over the ON phase).
static thread_local int    _adjSSinfFixed = 0;
// STICKY snapshot of the ss handoff for the liblsodaadj backward fill: the
// forward loop calls handleSS again for every addl-expanded dose (even under
// addlDropSs), and each entry RESETS the live handoff -- so the driver snapshots
// the regimen the moment handleSS actually establishes one (kind != 0) and reads
// the snapshot, not the live (reset) value, in the backward sweep.
static thread_local int    _lsSsKind = 0;      // 0 none, 1 finite-infusion monodromy, 2 continuous
static thread_local double _lsSsBolusIi = 0.0;
static thread_local double _lsSsBolusLag = -1.0;   // _adjSSbolusLag of the snapshot
static thread_local double _lsSsInfLag = -1.0;     // _adjSSinfLag of the snapshot
static thread_local int    _lsSsIs2 = 0;           // the snapshot is of an ss = 2 dose: its state is the added regimen's steady state
static thread_local int    _lsSsCmt = -1;
static thread_local double _lsSsDur = 0.0, _lsSsDur2 = 0.0, _lsSsRate = 0.0, _lsSsRate2 = 0.0;
static thread_local double _lsSsT = 0.0;       // time the snapshot's steady state was established
static thread_local int    _lsSsIdx = -1;      // ... and its record (the ss solve's clock)
static thread_local int    _lsSsNi = 2;        // ... and the newind the ss solve saw
static thread_local int    _lsSsFixed = 0;     // _adjSSinfFixed of the snapshot
static thread_local int    _lsSsMdl = 0;       // modeled rate (1) / dur (2) ss infusion: _adjSSinfModeled, amounts
static thread_local int    _lsSsOver = 0, _lsSsOverNow = 0;   // _adjSSinfOver / _adjSSinfOverNow of the snapshot
static thread_local double _lsSsMdlAmt = 0.0, _lsSsMdlAmtRaw = 0.0;
// the state right after the steady-state dose (before later same-time events):
// the period's starting state; the last ss = 1 dose at _lsSsT wins
RX_TLS_OBJ(static, std::vector<double>, _lsSsY);
// ss==2 (superposition): Y_after = Y_before + Y_ss_new(p).  handleSS publishes
// the new-regimen steady state Y_ss_new (yp just BEFORE the += solveSave) so the
// rk4s driver can record that regimen's monodromy and apply lambda^T dY_ss_new/dp
// at the interior ss2 event.  1 = a bolus ss2 was just added (infusion ss2 TBD).
static thread_local int    _adjSS2 = 0;
// _adjSS2peak holds the added regimen's steady state Y_ss_new (yp just BEFORE the
// += solveSave).  For a bolus/finite infusion ss2 it is the monodromy period
// boundary; for a full-interval infusion ss2 it is the constant steady state used
// in the dY_ss_new/dp = -J^{-1} df/dp linear solve (kind 2).
// every steady state the solve established, one per ss dose time (the last ss dose at a time), for the reversal's
// pair rows: kind 1 a period (bolus: bolusIi; infusion: rate over dur, then rate2 over dur2), 2 a constant state;
// ss2: the added regimen's own steady state of an ss = 2 dose (the state is that plus what was there)
// the sticky ss handoff of the moment a snapshot was taken (the reversal records that regimen's period from it;
// the live values above hold the LAST ss dose's regimen only)
struct lsSsReg {
  int kind = 0, cmt = -1, fixed = 0, mdl = 0, over = 0, overNow = 0;
  double bolusIi = 0.0, bolusLag = -1.0, infLag = -1.0, dur = 0.0, dur2 = 0.0, rate = 0.0, rate2 = 0.0;
  double mdlAmt = 0.0, mdlAmtRaw = 0.0;
};
// dcmt, amt, lag: the dose record's compartment, amount and the lag; y: the state before the dose (an ss = 2 bolus:
// the added steady state before the dose); y0: the period's starting state, right after the dose
struct lsSsSnap {
  int kind = 0, cmt = -1, idx = -1, ni = 2, dcmt = -1;
  bool ss2 = false;
  double bolusIi = 0.0, dur = 0.0, dur2 = 0.0, rate = 0.0, rate2 = 0.0, t = 0.0, amt = 0.0, lag = -1.0;
  std::vector<double> y, y0;
  adjSsSearch search;
  lsSsReg reg;
};
RX_TLS_OBJ(static, std::vector<lsSsSnap>, _lsSsAll);
// the ss = 1 steady states that a later ss = 1 dose of the same time replaced, in order
RX_TLS_OBJ(static, std::vector<lsSsSnap>, _lsSsOld);
// the current infusion steady state's compartment, durations and rates into a snapshot
static inline void lsSsSnapInf(lsSsSnap &S) {
  S.cmt = _adjSSinfCmt; S.dur = _adjSSinfDur; S.dur2 = _adjSSinfDur2; S.rate = _adjSSinfRate; S.rate2 = _adjSSinfRate2;
}
// the reversal's steady-state kind and period from the ss dose just handled
static inline void lsAdjSsKindSet() {
  if (_adjSSbolusIi > 0.0) { _lsSsKind = 1; _lsSsBolusIi = _adjSSbolusIi; _lsSsBolusLag = _adjSSbolusLag; }
  else if (_adjSSinfKind == 1) { _lsSsKind = 1; _lsSsBolusIi = 0.0; _lsSsCmt = _adjSSinfCmt;
    _lsSsDur = _adjSSinfDur; _lsSsDur2 = _adjSSinfDur2; _lsSsRate = _adjSSinfRate; _lsSsRate2 = _adjSSinfRate2;
    _lsSsFixed = _adjSSinfFixed; _lsSsInfLag = _adjSSinfLag;
    _lsSsMdl = _adjSSinfModeled; _lsSsOver = _adjSSinfOver; _lsSsOverNow = _adjSSinfOverNow; _lsSsMdlAmt = _adjSSinfAmt;
        _lsSsMdlAmtRaw = _adjSSinfAmtRaw; }
  else if (_adjSSinfKind == 2) { _lsSsKind = 2; _lsSsCmt = _adjSSinfCmt; _lsSsMdl = _adjSSinfModeled; }
}
static inline void lsSsRegSave(lsSsReg &R) {
  R.kind = _lsSsKind; R.cmt = _lsSsCmt; R.fixed = _lsSsFixed; R.mdl = _lsSsMdl; R.over = _lsSsOver;
      R.overNow = _lsSsOverNow;
  R.bolusIi = _lsSsBolusIi; R.bolusLag = _lsSsBolusLag; R.infLag = _lsSsInfLag;
  R.dur = _lsSsDur; R.dur2 = _lsSsDur2; R.rate = _lsSsRate; R.rate2 = _lsSsRate2;
  R.mdlAmt = _lsSsMdlAmt; R.mdlAmtRaw = _lsSsMdlAmtRaw;
}
static inline void lsSsRegLoad(const lsSsReg &R) {
  _lsSsKind = R.kind; _lsSsCmt = R.cmt; _lsSsFixed = R.fixed; _lsSsMdl = R.mdl; _lsSsOver = R.over;
      _lsSsOverNow = R.overNow;
  _lsSsBolusIi = R.bolusIi; _lsSsBolusLag = R.bolusLag; _lsSsInfLag = R.infLag;
  _lsSsDur = R.dur; _lsSsDur2 = R.dur2; _lsSsRate = R.rate; _lsSsRate2 = R.rate2;
  _lsSsMdlAmt = R.mdlAmt; _lsSsMdlAmtRaw = R.mdlAmtRaw;
}
// ss = 2: the added regimen alone (ii2: a bolus's interval, from its record)
static inline void lsAdjSnapshotSs2(double t, int rec, int ni, int n, double ii2, int dcmt, double amt) {
  lsSsSnap S;
  S.dcmt = dcmt; S.amt = amt; S.lag = _adjSSbolusIi > 0.0 || _adjSSinfKind != 1 ? _adjSSbolusLag : _adjSSinfLag;
  S.ss2 = true; S.kind = _adjSSinfKind == 2 ? 2 : 1; S.t = t; S.idx = rec; S.ni = ni;
  if (_adjSSinfKind == 1) lsSsSnapInf(S);
  else if (_adjSSinfKind == 2) S.cmt = _adjSSinfCmt;
  else S.bolusIi = ii2;
  rxMemAssign(adjointSsState, S.y, _adjSS2peak.data(), _adjSS2peak.data() + n);
  _lsSsAll.push_back(std::move(S));
}
// an established steady state; the last ss dose at a time replaces an earlier one
static inline void lsAdjSnapshotSs1(double t, int rec, int ni, const double *yp, int n, int dcmt, double amt) {
  lsSsSnap S;
  S.dcmt = dcmt; S.amt = amt; S.lag = _adjSSbolusIi > 0.0 || _adjSSinfKind != 1 ? _adjSSbolusLag : _adjSSinfLag;
  S.kind = _adjSSbolusIi > 0.0 || _adjSSinfKind == 1 ? 1 : 2; S.t = t; S.idx = rec; S.ni = ni;
  if (_adjSSbolusIi > 0.0) S.bolusIi = _adjSSbolusIi;
  else lsSsSnapInf(S);
  rxMemAssign(adjointSsState, S.y, yp, yp + n);
  if (!_lsSsAll.empty() && _lsSsAll.back().t == t && !_lsSsAll.back().ss2) {
    _lsSsOld.push_back(std::move(_lsSsAll.back()));
    _lsSsAll.back() = std::move(S);
  } else _lsSsAll.push_back(std::move(S));
}
// the state yp with the jumps of the tangents that are held back until the next step
static void adjWithPending(const rx_solving_options_ind *ind, const double *yp, int n, std::vector<double> &y) {
  rxMemAssign(adjointSsState, y, yp, yp + n);
  if (ind->esHasPending && ind->esPendingJump != NULL) for (int j = 0; j < n; ++j) y[j] += ind->esPendingJump[j];
}
// the state after an ss dose without what an ss = 2 dose added to: the period's starting state, with the jumps of the
// tangents that the solve holds back until its next step
static inline void lsSsPeak(const rx_solving_options_ind *ind, std::vector<double> &y, const double *yp, int n) {
  adjWithPending(ind, yp, n, y);
  if (_adjSSdo2 && (int)_adjSS2add.size() >= n) for (int j = 0; j < n; ++j) y[j] -= _adjSS2add[j];
}
// the snapshot just taken keeps its regimen and its period's start
static inline void lsSsKeepLast(const rx_solving_options_ind *ind, double t, const double *yp, int n) {
  if (_lsSsAll.empty() || _lsSsAll.back().t != t) return;
  lsSsRegSave(_lsSsAll.back().reg);
  lsSsPeak(ind, _lsSsAll.back().y0, yp, n);
  _lsSsAll.back().search = _adjSSsearch;
}
static inline void lsAdjSnapshotSs(const rx_solving_options_ind *ind, double t, int rec, int ni, const double *yp,
                                   int n, double ii2 = 0.0, int dcmt = -1, double amt = 0.0) {
  // called right after an ss handleSS while liblsoda recording is active
  bool est = (_adjSSbolusIi > 0.0 || _adjSSinfKind != 0);
  if (_adjSS2 && (int)_adjSS2peak.size() >= n) lsAdjSnapshotSs2(t, rec, ni, n, ii2, dcmt, amt);
  else if (est) lsAdjSnapshotSs1(t, rec, ni, yp, n, dcmt, amt);
  if (_lsSsKind == 0 && est) _lsSsT = t;
  if (est && t == _lsSsT) {   // the clock follows the state: the last ss dose at _lsSsT
    lsSsPeak(ind, _lsSsY, yp, n);   // (ss = 2: the added regimen's own state)
    _lsSsIdx = rec; _lsSsNi = ni; _lsSsIs2 = _adjSSdo2;
  }
  lsAdjSsKindSet();
  if (est) lsSsKeepLast(ind, t, yp, n);
}

// steady-state infusion from the linear solution; returns 1 when it applies
static inline int solveSSinfLinear(int *neq,
                                   int *BadDose,
                                   double *InfusionRate,
                                   double *dose,
                                   double *yp,
                                   double *xout, int id,
                                   int *i, int nx,
                                   int *istate,
                                   rx_solving_options *op,
                                   rx_solving_options_ind *ind,
                                   t_update_inis u_inis,
                                   void *ctx,
                                   double *xout2,
                                   double *xp2,
                                   int *infBixds,
                                   int *bi,
                                   int *infEixds,
                                   int *ei,
                                   double *curIi,
                                   double *dur,
                                   double *dur2,
                                   int *canBreak,
                                   double ssStart) {
  if (!canHandleSSLinear(op, ind, ind->idose[*infBixds])) return 0;
  // only a linear solved, use calculated steady state instead of
  // solved steady state.
  //
  // First set the steady state options for linCmtA or linCmtB
  ind->linSS = 2;
  ind->linSSvar = *dur; // tinf or dur
  ind->linSStau = *curIi;
  ind->ssTime = ssStart;

  // Next, turn on the infusion in the appropriate compartment
  *canBreak=1;
  *xout2 = *xp2+*dur;
  ind->idx=*bi;
  ind->ixds = *infBixds;
  handle_evid(getEvid(ind, ind->idose[*infBixds]), neq[0],
              BadDose, InfusionRate, dose, yp,
              *xout, neq[1], ind);
  // yp is last solve or y0
  *istate=1;
  // yp is last solve or y0
  solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
               *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
  *xp2 = *xout2;
  // Turn off Infusion; no need to solve anything afterward
  *xout2 = *xp2 + *dur2;
  ind->ixds = *infEixds;
  ind->idx=*ei;
  handle_evid(getEvid(ind, ind->idose[*infEixds]), neq[0],
              BadDose, InfusionRate, dose, yp,
              *xout+*dur, neq[1], ind);
  ind->linSS = 0; // switch back to normal solve
  // solved successfully when positive
  return yp[ind->cmt] > 0;
}

// rxControl(ssMethod="anderson") for the steady-state infusion loops, which
// test both the end of the infusion (solveLast) and the trough (solveLast2);
// the accelerated map is trough -> trough (#1762)
class rxSsInfAnderson {
public:
  rxSsInfAnderson(rx_solving_options *op, rx_solving_options_ind *ind, int neq,
                  double *yp, int minSS, int maxSS) : n(neq) {
    // never for a delay() model, whose recorded history must come from
    // consecutive cycles
    if (ssMethod_global == 1 && minSS < maxSS && !op->hasDelay) {
      aa.init(neq, ind->ssAtol, ind->ssRtol, rxSensLayDepth(rxSsLayTls, neq));
      if (aa.on) xin.assign(yp, yp + neq);
    }
  }
  // the end-of-infusion state the cycle's test compares against
  void cycleStart(rx_solving_options_ind *ind, int nDup = 0) {
    if (!aa.on) return;
    midPrev.assign(ind->solveLast, ind->solveLast + n);
    nDupPrev = nDup;
  }
  // a trough from an accelerated input failed: keep the last true trough
  void restoreFailed(rx_solving_options_ind *ind, int neq) {
    if (aa.on && aa.mixed) std::copy(aa.last(), aa.last() + neq, ind->solveLast2);
  }
  // a cycle from an accelerated (not plain) input failed: that is not a
  // failure of the steady state, so keep the last true trough, as a
  // steady-state bolus does; returns true to stop iterating
  bool rescue(rx_solving_options_ind *ind, double *yp) {
    if (!(aa.on && aa.mixed && ind->rc[0] == -2019)) return false;
    std::copy(aa.last(), aa.last() + n, yp);
    std::copy(aa.last(), aa.last() + n, ind->solveLast2);
    ind->rc[0] = 2019;
    return true;
  }
  // a small residual alone is not enough: the input must have settled too
  void checkSettled(rx_solving_options_ind *ind, const double *yp, int *canBreak) {
    if (aa.on && *canBreak && !aa.settled(xin.data(), yp, ind->ssAtol, ind->ssRtol)) {
      *canBreak = 0;
    }
  }
  // take the accelerated step once minSS doses are given; j (and *nDup)
  // restart from where acceleration began when it falls back or when maxSS
  // doses are spent without converging, so the result is plain iteration's
  void cycleEnd(rx_solving_options *op, rx_solving_options_ind *ind,
                double *yp, int &j, int minSS, int maxSS, int *nDup = NULL) {
    if (!aa.on) return;
    if (j + 1 >= minSS) {
      if (jAA < 0) {
        jAA = j;
        midAA = midPrev;
        nDupAA = nDupPrev;
      }
      if ((j + 1 >= maxSS && aa.giveUp()) ||
          (!aa.step(yp, xin.data(), ind->ssAtol, ind->ssRtol) && aa.fellBack)) {
        // no fixed point reached: iterate plainly from where acceleration
        // started, as if it had never run
        std::copy(aa.start(), aa.start() + n, yp);
        std::copy(midAA.begin(), midAA.end(), ind->solveLast);
        if (nDup != NULL) *nDup = nDupAA;
        j = jAA - 1;
        jumped = false;
      } else if (aa.mixed) {
        jumped = true;
      }
      std::copy(yp, yp + n, ind->solveLast2);
    }
    std::copy(yp, yp + n, xin.begin());
  }
  // every period since the start was a plain one
  bool plain() const { return !jumped; }
private:
  rxSsAnderson aa;
  int n;
  bool jumped = false;
  std::vector<double> xin, midPrev, midAA;
  int jAA = -1, nDupPrev = 0, nDupAA = 0;
};

// The window (rate, duration) a steady-state modeled infusion was read with
// before its cycles, which solveSSinf() and solveSSinfLargeDur() keep.  They
// return as soon as a start re-reads another window (a rate(), dur() or f()
// reading a state), and ssMovingInf solves the steady state (rxode2#2638).
struct ssWindowT { bool on, moved; int start; double rate, dur, tol; };
static thread_local ssWindowT _ssWin = {false, false, -1, 0.0, 0.0, 0.0};

// the duration the start record filed in its stop record
static inline double ssWindowDur(rx_solving_options_ind *ind, int start) {
  return getAllTimes(ind, start + 1) - ind->timeThread[start];
}

static inline void ssWindowWatch(rx_solving_options_ind *ind, bool on, int start,
                                 double dur, double curIi) {
  _ssWin.on = on;
  _ssWin.moved = false;
  if (!on) return;
  _ssWin.start = start;
  _ssWin.rate = -getDose(ind, start + 1);
  _ssWin.dur = dur;
  // rounding of the stop's absolute time
  _ssWin.tol = 32.0 * DBL_EPSILON * max2(fabs(getAllTimes(ind, start)), max2(dur, curIi));
}

// whether the start just handled (or read) has another window
static inline bool ssWindowMoved(rx_solving_options_ind *ind) {
  if (!_ssWin.on || !_ssInfComp.empty()) return false;
  if (!_ssWin.moved) {
    _ssWin.moved = -getDose(ind, _ssWin.start + 1) != _ssWin.rate ||
      fabs(ssWindowDur(ind, _ssWin.start) - _ssWin.dur) > _ssWin.tol;
  }
  return _ssWin.moved;
}

// ssWindowMoved() for a start at the steady state yp, which linCmt()'s own steady
// state and a short run of cycles never started the infusion at
static inline bool ssWindowMovedAt(rx_solving_options_ind *ind, int bi, double *yp) {
  if (!_ssWin.on || _ssWin.moved || !_ssInfComp.empty() || ind->rc[0] == -2019) {
    return _ssWin.on && _ssWin.moved;
  }
  int idx = ind->idx, wh = ind->wh, cmt = ind->cmt, wh100 = ind->wh100, whI = ind->whI,
    wh0 = ind->wh0, err = ind->err;
  ind->idx = bi;
  getWh(getEvid(ind, _ssWin.start), &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  if (ind->whI == EVIDF_MODEL_RATE_ON) updateRate(_ssWin.start, ind, yp, 1);
  else updateDur(_ssWin.start, ind, yp, 1);
  // a rate() <= 0 here comes from the fixed window: the moving one decides
  if (ind->err != err) _ssWin.moved = true;
  ind->idx = idx; ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI;
  ind->wh0 = wh0; ind->err = err;
  return ssWindowMoved(ind);
}

// iterate steady-state infusions until converged between minSS and maxSS
// doses; returns 1 when maxSS doses were given without converging
static inline int solveSSinfIterate(int *neq,
                                    int *BadDose,
                                    double *InfusionRate,
                                    double *dose,
                                    double *yp,
                                    double *xout, int id,
                                    int *i, int nx,
                                    int *istate,
                                    rx_solving_options *op,
                                    rx_solving_options_ind *ind,
                                    t_update_inis u_inis,
                                    void *ctx,
                                    double *xout2,
                                    double *xp2,
                                    int *infBixds,
                                    int *bi,
                                    int *infEixds,
                                    int *ei,
                                    double *curIi,
                                    double *dur,
                                    double *dur2,
                                    int *canBreak,
                                    double ssStart, int minSS, int maxSS) {
  for (int k = neq[0]; k--;) {
    ind->solveLast[k] = ind->solveLast2[k] = yp[k];
  }
  // rxControl(ssMethod="anderson") accelerates the trough map (#1762)
  rxSsInfAnderson aa(op, ind, neq[0], yp, minSS, maxSS);
  for (int j = 0; j < maxSS; j++) {
    aa.cycleStart(ind);
    // Turn on Infusion, solve (0-dur) on the 0..ii cycle clock (#1585)
    *canBreak=1;
    *xp2 = 0.0;
    *xout2 = *dur;
    ind->idx=*bi;
    ind->ixds = *infBixds;
    ind->ssTime = ssStart;

    handle_evid(getEvid(ind, ind->idose[*infBixds]), neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout, neq[1], ind);
    if (ssWindowMoved(ind)) return 0;
    ssInfCompApply(true, neq, BadDose, InfusionRate, dose, yp, *xout, ind);
    // yp is last solve or y0
    *istate=1;
    // yp is last solve or y0
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    *xp2 = *xout2;
    // Turn off Infusion, solve (*dur-ii)
    *xout2 = *xp2 + *dur2;
    ind->ixds = *infEixds;
    ind->idx=*ei;
    handle_evid(getEvid(ind, ind->idose[*infEixds]), neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout+*dur, neq[1], ind);
    ssInfCompApply(false, neq, BadDose, InfusionRate, dose, yp, *xout+*dur, ind);
    if (aa.rescue(ind, yp)) break;
    if (j + 1 < minSS){
      if (ind->rc[0]== -2019){
        badSolveExit(*i);
        return 0;
      }
      for (int k = neq[0]; k--;) {
        ind->solveLast[k] = yp[k];
      }
      *canBreak=0;
    } else {
      if (ind->rc[0]== -2019){
        if (op->strictSS){
          badSolveExit(*i);
        } else {
          for (int k = neq[0]; k--;){
            yp[k] = ind->solveLast[k];
          }
          ind->rc[0] = 2019;
        }
      }
      for (int k = neq[0]; k--;) {
        if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast[k])){
          *canBreak=0;
        }
        ind->solveLast[k] = yp[k];
      }
    }
    // yp is last solve or y0
    *istate=1;
    ind->ssTime = ssStart;
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    if (aa.rescue(ind, yp)) break;
    if (j + 1 < minSS){
      if (ind->rc[0]== -2019){
        badSolveExit(*i);
        return 0;
      }
      for (int k = neq[0]; k--;){
        ind->solveLast2[k] = yp[k];
      }
      *canBreak=0;
    } else {
      if (ind->rc[0]== -2019){
        if (op->strictSS){
          badSolveExit(*i);
        } else {
          aa.restoreFailed(ind, neq[0]);
          for (int k = neq[0]; k--;){
            yp[k] = ind->solveLast2[k];
          }
          ind->rc[0] = 2019;
        }
        return 0;
      }
      for (int k = neq[0]; k--;){
        if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast2[k])){
          *canBreak=0;
        }
        ind->solveLast2[k] = yp[k];
      }
      aa.checkSettled(ind, yp, canBreak);
      _adjSSsearch.n = aa.plain() ? j + 1 : 0;
      _adjSSsearch.byTol = ssByTol(*canBreak, j + 1, minSS);
      _adjSSsearch.met = *canBreak != 0;
      if (*canBreak){
        return 0;
      }
    }
    aa.cycleEnd(op, ind, yp, j, minSS, maxSS);
    *xp2 = *xout2;
  }
  return 1;
}

static inline void ssInfDurRates(rx_solving_options_ind *ind, int infB, int infE,
                                 double *yp, double *rateOn, double *rateOff);

// Whether a fixed duration's f() reads another rate at the state y1 than at y0, so a
// closed form that reads it once is not its steady state (rxode2#2864)
static inline bool ssInfDurRateMoved(rx_solve *rx, rx_solving_options_ind *ind, bool isFixedDur,
                                     int infB, int infE, double *y0, double *y1) {
  if (!isFixedDur || !(rx->needSort & needSortF)) return false;
  double on0 = 0.0, on1 = 0.0, off = 0.0;
  ssInfDurRates(ind, infB, infE, y0, &on0, &off);
  ssInfDurRates(ind, infB, infE, y1, &on1, &off);
  return on0 != on1;
}

extern "C" void solveSSinf(int *neq,
                           int *BadDose,
                           double *InfusionRate,
                           double *dose,
                           double *yp,
                           double *xout, double xp, int id,
                           int *i, int nx,
                           int *istate,
                           rx_solving_options *op,
                           rx_solving_options_ind *ind,
                           t_update_inis u_inis,
                           void *ctx,
                           rx_solve *rx,
                           double *xout2,
                           double *xp2,
                           int *infBixds,
                           int *bi,
                           int *infEixds,
                           int *ei,
                           double *curIi,
                           double *dur,
                           double *dur2,
                           int *canBreak,
                           int nAfter,
                           bool isFixedDur) {
  // every phase of the cycle uses the covariates of the ss dose record
  double ssStart = *xp2;
  // minSS/maxSS count every dose before the steady-state one, including the
  // nAfter that handleSS() gives after this loop
  int minSS = max2(op->minSS - nAfter, 1);
  int maxSS = max2(op->maxSS - nAfter, minSS);
  // linCmt() iterates a fixed dose count (minSS == maxSS) and stops at minSS
  // doses when converged there, as the ODE solve does; otherwise its steady
  // state is exact (#1500)
  if (minSS < maxSS && canHandleSSLinear(op, ind, ind->idose[*infBixds])) {
    std::vector<double> y0(yp, yp + neq[0]);
    double xp20 = *xp2, xout20 = *xout2;
    // the linCmt() adjoint follows the closed form only: no iterate-first stop for it
    if (!rxLcAdjActive()) {
      solveSSinfIterate(neq, BadDose, InfusionRate, dose, yp, xout, id, i, nx, istate,
                        op, ind, u_inis, ctx, xout2, xp2, infBixds, bi, infEixds,
                        ei, curIi, dur, dur2, canBreak, ssStart, minSS, minSS);
      if (*canBreak || _ssWin.moved) {
        ind->ssTime = NA_REAL;
        return;
      }
      std::copy(y0.begin(), y0.end(), yp);
      *xp2 = xp20; *xout2 = xout20;
    }
    if (solveSSinfLinear(neq, BadDose, InfusionRate, dose, yp, xout, id, i, nx, istate,
                         op, ind, u_inis, ctx, xout2, xp2, infBixds, bi, infEixds,
                         ei, curIi, dur, dur2, canBreak, ssStart) &&
        !ssInfDurRateMoved(rx, ind, isFixedDur, *infBixds, *infEixds, y0.data(), yp)) {
      ind->ssTime = NA_REAL;
      return;
    }
    std::copy(y0.begin(), y0.end(), yp);
    *xp2 = xp20; *xout2 = xout20;
  }
  if (solveSSinfIterate(neq, BadDose, InfusionRate, dose, yp, xout, id, i, nx,
                        istate, op, ind, u_inis, ctx, xout2, xp2, infBixds, bi,
                        infEixds, ei, curIi, dur, dur2, canBreak, ssStart,
                        minSS, maxSS)) {
    ssNotConverged(op->minSS, op->maxSS, ind->rc[0]);
  }
  ind->ssTime = NA_REAL;
}

// The infusions of a steady-state fixed duration longer than ii that run at once,
// oldest first: f() may read a state, so each adds its own rate (and sensitivity
// forcing), and the stop handled in a cycle ends the oldest, not the start handled
// last (rxode2#2864).  Off (no effect) for the other kinds.
struct ssInfDurRunning {
  bool on;
  size_t neq;
  std::vector<double> before, rates;  // rates: neq values per running infusion
  ssInfDurRunning(bool isFixedDur, int n) : on(isFixedDur), neq(n) {}
  // before and after handle_evid() of a start
  void startPre(const double *IR) {
    if (on) rxMemAssign(fixed, before, IR, IR + neq);
  }
  void startPost(const double *IR) {
    if (!on) return;
    size_t n0 = rates.size();
    rxMemResize(fixed, rates, n0 + neq);
    for (size_t k = 0; k < neq; ++k) rates[n0 + k] = IR[k] - before[k];
  }
  // after handle_evid() of a stop
  void stopPost(double *IR) {
    if (!on || rates.empty()) return;
    rates.erase(rates.begin(), rates.begin() + neq);
    apply(IR);
  }
  // the converged cycles' infusions all run at the last start's rate, which the
  // pushed stops remove
  void settle(double *IR) {
    if (!on || rates.empty()) return;
    for (size_t j = 0; j + neq < rates.size(); ++j) rates[j] = rates[rates.size() - neq + j % neq];
    apply(IR);
  }

private:
  void apply(double *IR) {
    std::fill(IR, IR + neq, 0.0);
    for (size_t j = 0; j < rates.size(); ++j) IR[j % neq] += rates[j];
  }
};

extern "C" void solveSSinfLargeDur(int *neq,
                                   int *BadDose,
                                   double *InfusionRate,
                                   double *dose,
                                   double *yp,
                                   double *xout, double xp, int id,
                                   int *i, int nx,
                                   int *istate,
                                   rx_solving_options *op,
                                   rx_solving_options_ind *ind,
                                   t_update_inis u_inis,
                                   void *ctx,
                                   rx_solve *rx,
                                   double *xout2,
                                   double *xp2,
                                   int *infBixds,
                                   int *bi,
                                   int *infEixds,
                                   int *ei,
                                   double *curIi,
                                   double *dur,
                                   int *numDoseInf,
                                   double *offTime,
                                   double *addTime,
                                   int *canBreak,
                                   int nAfter,
                                   ssInfDurRunning *running) {
  *numDoseInf = (int)(*dur / *curIi);
  *offTime = *dur - (*numDoseInf)*(*curIi);
  *addTime = *curIi - *offTime;
  ind->ixds = *infBixds;
  ind->idx = *bi;
  // every phase of the cycle uses the covariates of the ss dose record
  double timeStart = *xp2;
  ind->ssTime = timeStart;
  for (int j = 0; j < *numDoseInf; j++) {
    ind->ixds = *infBixds;
    ind->idx = *bi;
    // each period on the 0..ii cycle clock (#1585)
    *xp2 = 0.0;
    *xout2 = *curIi;
    // Use "real" xout for handle_evid functions.
    running->startPre(InfusionRate);
    handle_evid(getEvid(ind, ind->ix[*bi]), neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout, neq[1], ind);
    running->startPost(InfusionRate);
    if (ssWindowMoved(ind)) {
      ind->ssTime = NA_REAL;
      return;
    }
    // restart so lsoda integrates each interval from the dosed yp
    *istate=1;
    // yp is last solve or y0
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
  }
  // minSS/maxSS count every dose before the steady-state one: the
  // numDoseInf started above, one per period and the nAfter that handleSS()
  // gives after this loop.  Convergence is checked from the first period.
  int minSS = max2(op->minSS - nAfter - *numDoseInf, 1);
  int maxSS = max2(op->maxSS - nAfter - *numDoseInf, minSS);
  for (int k = neq[0]; k--;) {
    ind->solveLast[k] = ind->solveLast2[k] = yp[k];
  }
  int nDup = 0, ranOut = 1;
  // rxControl(ssMethod="anderson") accelerates the trough map (#1762)
  rxSsInfAnderson aa(op, ind, neq[0], yp, minSS, maxSS);
  for (int j = 0; j < maxSS; j++) {
    aa.cycleStart(ind, nDup);
    // Turn on Infusion, solve (0-dur) on the 0..ii cycle clock (#1585)
    *canBreak =1;
    *xp2      = 0.0;
    *xout2    = *offTime;
    ind->idx  = *bi;
    ind->ixds = *infBixds;
    running->startPre(InfusionRate);
    handle_evid(getEvid(ind, ind->idose[*infBixds]), neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout, neq[1], ind);
    running->startPost(InfusionRate);
    if (ssWindowMoved(ind)) {
      ind->ssTime = NA_REAL;
      return;
    }
    // yp is last solve or y0
    *istate=1;
    // yp is last solve or y0
    ind->ssTime = timeStart;
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    *xp2 = *xout2;
    // Turn off Infusion, solve (dur-ii)
    *xout2 = *xp2 + *addTime;
    ind->ixds = *infEixds;
    ind->idx= *ei;
    handle_evid(getEvid(ind, ind->idose[*infEixds]), neq[0],
                BadDose, InfusionRate, dose, yp,
                *xout + *dur, neq[1], ind);
    running->stopPost(InfusionRate);
    if (aa.rescue(ind, yp)) break;
    if (j + 1 < minSS && ind->rc[0]== -2019){
      badSolveExit(*i);
      ranOut = 0;
      break;
    } else {
      if (ind->rc[0]== -2019){
        if (op->strictSS){
          badSolveExit(*i);
        } else {
          for (int k = neq[0]; k--;){
            yp[k] = ind->solveLast[k];
          }
          ind->rc[0] = 2019;
        }
      }
      for (int k = neq[0]; k--;) {
        if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast[k])){
          *canBreak=0;
        }
        ind->solveLast[k] = yp[k];
      }
    }
    // yp is last solve or y0
    *istate=1;
    ind->ssTime = timeStart;
    solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                  *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    if (aa.rescue(ind, yp)) break;
    if (j + 1 < minSS && ind->rc[0]== -2019){
      badSolveExit(*i);
      ranOut = 0;
      break;
    } else {
      if (ind->rc[0]== -2019){
        if (op->strictSS){
          badSolveExit(*i);
        } else {
          aa.restoreFailed(ind, neq[0]);
          for (int k = neq[0]; k--;){
            yp[k] = ind->solveLast2[k];
          }
          ind->rc[0] = 2019;
        }
        ranOut = 0;
        break;
      }
      for (int k = neq[0]; k--;){
        if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast2[k])){
          *canBreak=0;
        }
        ind->solveLast2[k] = yp[k];
      }
      aa.checkSettled(ind, yp, canBreak);
      if (*canBreak){
        nDup++;
      }
      // 7 converged periods, or every one when minSS is smaller
      if (j + 1 >= minSS && (nDup >= 7 || nDup == j + 1)) {
        _adjSSsearch.byTol = ssByTol(nDup < j + 1, j + 1, minSS);
        _adjSSsearch.met = true;
        ranOut = 0;
        break;
      }
    }
    aa.cycleEnd(op, ind, yp, j, minSS, maxSS, &nDup);
    *xp2 = *xout2;
  }
  // the first period is compared at another point of the cycle, so a short
  // maxSS can run out with converged periods; flag only an unconverged last one
  if (ranOut && !*canBreak) {
    _adjSSsearch.met = false;
    ssNotConverged(op->minSS, op->maxSS, ind->rc[0]);
  }
  ind->ssTime = NA_REAL;
}

extern "C" void handleSSinf8(int *neq,
                             int *BadDose,
                             double *InfusionRate,
                             double *dose,
                             double *yp,
                             double *xout, double xp, int id,
                             int *i, int nx,
                             int *istate,
                             rx_solving_options *op,
                             rx_solving_options_ind *ind,
                             t_update_inis u_inis,
                             void *ctx,
                             rx_solve *rx,
                             int *infBixds,
                             int *bi,
                             double *rateOn,
                             double *xout2,
                             double *xp2,
                             int *canBreak,
                             int *notConverged) {
  *notConverged = 0;
  ind->ssTime = *xp2;
  if (canHandleSSLinear(op, ind, ind->idose[*infBixds])) {
    // only a linear solved, use calculated steady state instead of
    // solved steady state.
    //
    // First set the steady state options for linCmtA or linCmtB
    ind->linSS = 1; // infinite infusin

    // Next, turn on the infusion in the appropriate compartment
    ind->ixds= *infBixds;
    ind->idx= *bi;
    // REprintf("Assign ind->ixds to %d (idx: %d) #0\n", ind->ixds, ind->idx);
    // Rate is fixed, so modifying bio-availability doesn't change duration.
    ind->InfusionRate[ind->cmt] = *rateOn;
    ind->on[ind->cmt] = 1;
    *xp2 = 0.0;
    // the caller leaves xout2 unset; a span equal to xp2 skips the solve
    *xout2 = *xp2 + 1.0;

    // next solve
    solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
                 *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);

    // turn off infusion
    ind->InfusionRate[ind->cmt] = 0.0;
    *xp2=*xout;
    *istate=1;

    ind->linSS = 0; // switch back to normal solve
    if (yp[ind->cmt] > 0.0) {
      // successful solve; for some reason the mac doesn't update here
      // :(
      ind->ssTime = NA_REAL;
      return;
    }
  }
  ind->ixds= *infBixds;
  ind->idx= *bi;
  // REprintf("Assign ind->ixds to %d (idx: %d) #0\n", ind->ixds, ind->idx);
  // Rate is fixed, so modifying bio-availability doesn't change duration.
  ind->InfusionRate[ind->cmt] = *rateOn;
  ind->on[ind->cmt] = 1;
  *xp2 = 0.0;
  double infStep = op->infSSstep, a1=1.0, t1=*xp2+1.0;
  // Based on http://www.rxkinetics.com/theo.html -- Chiou method
  // These are convergence steps, not doses, so a small dose count cannot
  // stop them early
  int minSS = max2(op->minSS, 5);
  int maxSS = max2(op->maxSS, 10000), ranOut = 1;
  for (int j = 0; j < maxSS; j++) {
    if (j == 0) *xout2 = *xp2+1.; // the first level drawn one hour after infusion
    else *xout2 = *xp2+infStep;
    _adjSSsearch.time += *xout2 - *xp2;
    solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
                 *xout2, *xp2, id, i, nx, istate, op, ind, u_inis, ctx);
    *canBreak=1;
    if (j <= minSS -1){
      for (int k = neq[0]; k--;) {
        ind->solveLast[k] = yp[k];
      }
      if (j == 0) {
        a1 = yp[ind->cmt];
      }
      *canBreak=0;
    } else {
      for (int k = 0; k < neq[0]; k++){
        // if (k == 0) REprintf("\n");
        // REprintf("j: %d rtol[k:%d]: %f  Atol: %f xout: %f:  y: %f diff: %f\n", j, k,
        //          ind->ssRtol[k], ind->ssAtol[k], *xout2,
        //          yp[k],
        //          fabs(yp[k]-ind->solveLast[k]));
        if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k]-ind->solveLast[k])){
          *canBreak=0;
        }
        ind->solveLast[k] = yp[k];
      }
      if (*canBreak){
        _adjSSsearch.byTol = j > minSS;
        _adjSSsearch.met = true;
        ind->InfusionRate[ind->cmt] = 0.0;
        ranOut = 0;
        break;
      } else {
        // Assumes that this is at least one half life.
        double a2 = yp[ind->cmt];
        double step = M_LN2/(*rateOn/(a1+a2) + 2*(a1-a2)/((a1+a2)*(*xout-t1)));
        // with a rate of 0 (f() = 0) the level may say nothing: 0/0 or 1/0
        if (R_FINITE(step)) infStep = max2(infStep, step);
      }
    }
    *xp2=*xout;
    *istate=1;
  }
  // the step count actually run, which the user's minSS/maxSS do not fix; the
  // caller warns when it keeps this solve
  *notConverged = ranOut && minSS < maxSS;
  ind->ssTime = NA_REAL;
}


// Whether a steady-state infusion lasts exactly ii: 0 no, 1 yes, 2 yes and the equations read the clock (asked for
// derivatives only).  With such equations it has two states, the constant rate's and the one of cycles, and a
// derivative never changes the solution
static int ssFullIi(const rx_solving_options *op, double ii, double dur) {
  if (!isSameTimeOp(ii, dur) || isSameTimeOp(dur, 0.0)) return 0;
  return (op->adjoint || _esOn()) && (rxModelClockDep || rxDydtForceN() > 0) ? 2 : 1;
}

// Whether a steady-state infusion lasting exactly ii has a stop that a parameter
// moves (a modeled rate() or dur(), or a fixed rate in a model with f()): the state
// is then that of a constant rate, but its event sensitivities are not.
// An adjoint reverses the solve it runs, so it needs that stop as well.
static inline bool ssFullIiStopMoves(rx_solving_options_ind *ind) {
  const rx_solving_options *op = ind->op ? ind->op : &op_global;
  const bool es = _esOn() && _rxEsNParam > 0, adj = op->adjoint && (op->adjDfOff >= 0 || op->adjDrateOff >= 0);
  if (!es && !adj) return false;
  if (ind->whI == EVIDF_INF_RATE) {
    return ((es && dFEs != NULL) || (adj && op->adjDfOff >= 0)) && (ind->rx->needSort & needSortF);
  }
  return ind->whI == EVIDF_MODEL_RATE_ON || ind->whI == EVIDF_MODEL_DUR_ON;
}

static bool rxDelayHistSuperpose(rx_solving_options_ind *ind,
                                 rx_solving_options *op,
                                 double *oldH, int oldN, double oldT0,
                                 double *ssH, int ssN, double t1);
static bool rxDelayHistPeriodic(rx_solving_options_ind *ind,
                                rx_solving_options *op,
                                double *runH, int runN, double cEnd,
                                double ii, double t1);
void handleSS(int *neq,
              int *BadDose,
              double *InfusionRate,
              double *dose,
              double *yp,
              double xout, double xp, int id,
              int *i, int nx,
              int *istate,
              rx_solving_options *op,
              rx_solving_options_ind *ind,
              t_update_inis u_inis,
              void *ctx);
void handleSSTte(int *neq,
                 int *BadDose,
                 double *InfusionRate,
                 double *dose,
                 double *yp,
                 double xout, double xp, int id,
                 int *i, int nx,
                 int *istate,
                 rx_solving_options *op,
                 rx_solving_options_ind *ind,
                 t_update_inis u_inis,
                 void *ctx);

// The previous delay() history, set aside while the steady state records its own.
struct rxDelayHistSaved {
  double *hist;
  int n, cap, stride, neq;
  double t0;
};

static inline bool rxDelayIsSSDose(rx_solving_options_ind *ind) {
  return ind->wh0 == EVID0_SS || ind->wh0 == EVID0_SS0 ||
    ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20 ||
    ind->wh0 == EVID0_SSINF;
}

static void rxDelayHistRestore(rx_solving_options_ind *ind,
                               const rxDelayHistSaved &old) {
  free(ind->delayHist);
  ind->delayHist = old.hist;
  ind->delayHistN = old.n;
  ind->delayHistCap = old.cap;
  ind->delayHistStride = old.stride;
  ind->delayHistNeq = old.neq;
  ind->delayT0 = old.t0;
}

// Build the history after the steady state from the run in ind's buffer: the
// converged interval repeated back over the longest delay and ending at t1; for
// ss=2 added to the previous history.  False when out of memory.
static bool rxDelaySSBuild(rx_solving_options_ind *ind, rx_solving_options *op,
                           const rxDelayHistSaved &old, bool ss2, double ii,
                           double t1) {
  double *runH = ind->delayHist, *ssH = NULL;
  bool ok = false;
  try {
    ok = rxDelayHistPeriodic(ind, op, runH, ind->delayHistN,
                             ind->delaySSClock, ii, t1);
    if (ok && ss2) {
      ssH = ind->delayHist;
      ok = rxDelayHistSuperpose(ind, op, old.hist, old.n, old.t0, ssH,
                                ind->delayHistN, t1);
    }
  } catch (const std::bad_alloc &) {
    ok = false;
  }
  if (ssH == ind->delayHist) ind->delayHist = NULL;  // threw before replacing it
  free(ssH);
  free(runH);
  free(old.hist);
  if (!ok) {
    free(ind->delayHist);
    ind->delayHist = NULL;
    ind->delayHistN = 0;
    ind->delayHistCap = 0;
  }
  return ok;
}

// Steady state of a delay() model (rxode2#1447): the iterations record their
// own history on a fresh buffer whose virtual clock starts at the dose time.
// The converged history is shifted to end at the dose time; for ss=1 (which
// resets the system) it replaces the previous history, for ss=2 it is added to
// it (superposition).  Called by the drivers that can solve a delay() model
// (dense dop853, ros4, rk4s) in place of handleSS().
static void handleSSDelay(int *neq,
                          int *BadDose,
                          double *InfusionRate,
                          double *dose,
                          double *yp,
                          double xout, double xp, int id,
                          int *i, int nx,
                          int *istate,
                          rx_solving_options *op,
                          rx_solving_options_ind *ind,
                          t_update_inis u_inis,
                          void *ctx) {
  if (!ind->delayHistOn || !rxDelayIsSSDose(ind)) {
    handleSSTte(neq, BadDose, InfusionRate, dose, yp, xout, xp, id, i, nx,
                istate, op, ind, u_inis, ctx);
    return;
  }
  rxDelayHistSaved old = {ind->delayHist, ind->delayHistN, ind->delayHistCap,
                          ind->delayHistStride, ind->delayHistNeq, ind->delayT0};
  bool ss2 = (ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20);
  ind->delayHist = NULL;
  ind->delayHistN = 0;
  ind->delayHistCap = 0;
  ind->delayT0 = xp;
  ind->delaySSClock = xp;
  ind->delayTOff = 0.0;
  // dosing interval, read the way handleSS() reads it; 0 for a constant
  // (ii = 0) infusion
  double curIi = (ind->wh0 == EVID0_SSINF || ind->ixds == 0) ? 0.0 :
    getIiNumber(ind, ind->ixds - 1);
  ind->delaySSii = curIi;
  ind->delaySS = 1;
  handleSSTte(neq, BadDose, InfusionRate, dose, yp, xout, xp, id, i, nx,
              istate, op, ind, u_inis, ctx);
  ind->delaySS = 0;
  ind->delayTOff = 0.0;
  ind->delaySSii = 0.0;
  if (ind->delaySSClock == xp || ind->delayHistN == 0) {
    rxDelayHistRestore(ind, old);   // no steady state was solved
  } else if (!rxDelaySSBuild(ind, op, old, ss2, curIi, xout)) {
    // out of memory: fail this subject rather than use a partial history
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    badSolveExit(*i);
  }
}

// F*amt of a fixed-duration infusion's start (dose infB) and stop (dose
// infE): both with the start's F, so the stop removes the rate its start added
// (rxode2#1568), also when f() reads t or a covariate
static inline void ssInfDurRates(rx_solving_options_ind *ind, int infB, int infE,
                                 double *yp, double *rateOn, double *rateOff) {
  ssFAtLag atLag(ind);
  *rateOn = getAmtAtRecordShift(ind, ind->idose[infB], getDose(ind, ind->idose[infB]), yp, ind->ssFOff);
  *rateOff = getAmtAtRecordShift(ind, ind->idose[infB], getDose(ind, ind->idose[infE]), yp, ind->ssFOff);
  // f() = 0: keep the start a +0 and the stop a -0, so the pushed windows still
  // tell start from stop for their f() sensitivity forcing (rxode2#2355)
  if (*rateOn == 0.0) *rateOn = 0.0;
  if (*rateOff == 0.0) *rateOff = -0.0;
}

// The rates of a steady-state fixed-duration infusion read again after a start:
// f() may read a state, so the pushed windows use the rate that start added (filed
// under its stop, dose infE), not the one read before the cycles (rxode2#2864)
static inline void ssInfDurRatesReread(rx_solving_options_ind *ind, bool isFixedDur, int infE,
                                       double *rateOn, double *rateOff) {
  if (!isFixedDur || infE < 0 || infE >= ind->ndoses) return;
  if (!peekInfDurOn(ind, ind->idose[infE], rateOn, NULL)) return;
  *rateOff = -*rateOn;  // -0 for f() = 0, as in ssInfDurRates()
}

// The rate a steady-state fixed duration lasting ii reads at a state, and with event
// sensitivities its dF/dp row and whether f() has higher-order ones: when any moves with the state, one constant rate is
// not the regimen, and each interval's start has to read it (rxode2#2864)
struct ssInfDurRead {
  double on = 0.0, off = 0.0;
  int moves2 = 0;
  std::vector<double> dFr;
  ssInfDurRead(rx_solving_options_ind *ind, int id, int infB, int infE, double tF, double *yp) {
    ssInfDurRates(ind, infB, infE, yp, &on, &off);
    if (!_esOn() || _rxEsNParam <= 0) return;
    rxMemAssign(fixed, dFr, _rxEsNParam, 0.0);
    if (!esSSFilldF(ind, id, ind->cmt, tF, yp, dFr.data())) rxSolverFail(ind);
    if (_rxEsNParam2 > 0) moves2 = esSSFullIiFMoves(ind, id, ind->cmt, tF, yp, dFr.data());
  }
  // f() = 0 with a sensitivity: the constant rate R/F*dF/dp cannot carry it, the cycles do
  bool zeroF() const {
    return on == 0.0 && std::any_of(dFr.begin(), dFr.end(), [](double v) { return v != 0.0; });
  }
  bool operator!=(const ssInfDurRead &o) const { return on != o.on || moves2 != o.moves2 || dFr != o.dFr; }
};

// After the start that follows the cycles of a fixed duration longer than ii: the
// infusions still running and the windows pushed since extraN0 take its rate
static inline void ssInfDurLargeStarted(rx_solving_options_ind *ind, ssInfDurRunning &running,
                                        int infE, int extraN0, double *rateOn, double *rateOff) {
  if (!running.on) return;
  running.startPost(ind->InfusionRate);
  running.settle(ind->InfusionRate);
  ssInfDurRatesReread(ind, true, infE, rateOn, rateOff);
  for (int j = extraN0; j < ind->extraDoseN[0]; ++j) {
    ind->extraDoseDose[j] = std::signbit(ind->extraDoseDose[j]) ? *rateOff : *rateOn;
  }
}

// whether a steady-state modeled infusion (no lag, one window per interval)
// ends at its own stop record (dose index offIxds) rather than at a pushed
// copy: when its rate()/dur() is re-read at each data record (rxode2#1586)
// and neither event sensitivities nor the adjoint, which keep the dose's rate,
// nor a grouped regimen (_ssInfComp) is solving it (rxode2#2629)
static inline bool ssModeledStopKept(rx_solve *rx, rx_solving_options_ind *ind, bool plain,
                                     int offIxds, rx_solving_options *op) {
  if (!plain || !_ssInfComp.empty() || _rxEsActive == 1 || op->adjoint) return false;
  if (offIxds < 1 || offIxds >= ind->ndoses) return false;
  int on = ind->idose[offIxds] - 1, cmt = -1;
  if (ind->idose[offIxds - 1] != on) return false;
  return modeledRereadKind(rx, modeledInfusionKindAny(ind, on, &cmt)) != 0;
}

// handleEvid1() re-read the running modeled infusions before handleSS() started
// the kept one at its dose's rate: re-read it after the record at sorted
// position i again, as a dose that is not steady state is (rxode2#2629).  An
// event-sensitivity solve with nonmem = TRUE runs it too: the next record's
// rate() is read here, and esSsReread() stops the solve when it differs
static inline void ssModeledStopReread(rx_solve *rx, rx_solving_options_ind *ind, int i,
                                       double *yp, int keepStop) {
  if (!keepStop && !(_rxEsActive == 1 && rx->nonmem)) return;
  if (updateModeledRates(rx, ind, i, yp, ind->InfusionRate)) ind->mainSorted = 0;
}

// The rates of a steady-state modeled infusion read again once its cycles are
// solved: each cycle's start re-reads a state-dependent rate()/dur() into its
// stop record, so the pushed starts and stops use the steady-state rate, not
// the one read before the cycles (rxode2#2636)
static inline void ssModeledRatesReread(rx_solving_options_ind *ind, bool isModeled,
                                        int infB, double *rateOn, double *rateOff) {
  if (!isModeled || infB < 0 || infB + 1 >= ind->ndoses) return;
  *rateOn = -getDose(ind, ind->idose[infB + 1]);
  *rateOff = -*rateOn;
}

// Names the stop record the start of a lagged steady-state infusion files its rate
// under (ind->infDurOnKey, see pushInfDurOn()) for the rest of handleSS(), and
// the lag its f() is read later than the dose record (ind->ssFOff), as for a
// lagged dose outside steady state
struct infDurOnKeyScope {
  rx_solving_options_ind *ind;
  infDurOnKeyScope(rx_solving_options_ind *i, bool lagged, int stopIdx) : ind(i) {
    ind->infDurOnKey = (lagged && ind->whI == EVIDF_INF_DUR && stopIdx < ind->n_all_times) ?
      ind->ix[stopIdx] + 1 : 0;
    ind->ssFOff = 0.0;
    ind->ssFLag = 0;
  }
  // the lag is known: read f() at the lagged start, also for the rates of the extra doses
  void lag(double lagTime, int infB, int infE, double *yp, double *rateOn, double *rateOff);
  ~infDurOnKeyScope() {
    ind->infDurOnKey = 0;
    ind->ssFOff = 0.0;
    ind->ssFLag = 0;
  }
};

void infDurOnKeyScope::lag(double lagTime, int infB, int infE, double *yp,
                           double *rateOn, double *rateOff) {
  // doseAtRecord reads f() at the dose record itself: no lag is added to its time
  if (ind->infDurOnKey <= 0 || doseAtRecord(ind)) return;
  ind->ssFOff = lagTime;
  ind->ssFLag = 1;
  ssInfDurRates(ind, infB, infE, yp, rateOn, rateOff);
}

// Co-timed lagged steady-state records into one compartment with the same
// amount have companions (start, stop, INFRM) that match each of them, so each
// takes only its own (#2619): the one etTrans() links back to its dose row's
// record (rxDoseRow).  1 when dose doseIdx is ssIxds's companion, 0 when it is
// another record's in the same compartment, -1 when that is not known: no link,
// or one to a record in another compartment (splitInfusion() copies a row into
// several compartments and links all their companions to one of the copies).
static inline int ssLagCompanionOf(rx_solving_options_ind *ind, int doseIdx,
                                   int ssIxds) {
  int r = ind->idose[doseIdx];
  int n = ind->n_all_times_orig;
  if (ind->doseRow == NULL || r < 0 || r >= n || ind->doseRow[r] == 0) {
    return -1;
  }
  int o = r + ind->doseRow[r], t = ind->idose[ssIxds];
  if (o == t) return 1;
  if (o < 0 || o >= n || !isDose(getEvid(ind, o))) return -1;
  int eo = getEvid(ind, o), et = getEvid(ind, t);
  return eo - _rxRawFlg(eo) == et - _rxRawFlg(et) ? 0 : -1;
}

// Is dose j a co-timed twin of ssIxds: a lagged ss record into the same
// compartment with the same amount (and, when sameIi, the same ii)?
static inline bool ssLagIsTwin(rx_solving_options_ind *ind, int j, int ssIxds,
                               bool sameIi) {
  if (j == ssIxds) return false;
  int evid = getEvid(ind, ind->idose[ssIxds]), e = getEvid(ind, ind->idose[j]);
  int wh, cmt, wh100, whI, wh0;
  getWh(e, &wh, &cmt, &wh100, &whI, &wh0);
  return (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) &&
    e - _rxRawFlg(e) == evid - _rxRawFlg(evid) &&
    getDoseNumber(ind, j) == getDoseNumber(ind, ssIxds) &&
    getAllTimes(ind, ind->idose[j]) == getAllTimes(ind, ind->idose[ssIxds]) &&
    (!sameIi || getIiNumber(ind, j) == getIiNumber(ind, ssIxds));
}

// The number of earlier twins (from t in [from, ssIxds)) that take none of the
// unlinked matches following ssIxds (#2619)
template <typename Match>
static int ssLagEarlierTwinsSkipped(rx_solving_options_ind *ind, int from,
                                    int ssIxds, bool sameIi, Match match) {
  int skip = 0;
  for (int t = from; t < ssIxds; ++t) {
    // twins with another ss flag sort apart from their companions, which keep
    // the data order: no rank can tell their records apart, so they do not count
    if (!ssLagIsTwin(ind, t, ssIxds, sameIi) ||
        getEvid(ind, ind->idose[t]) != getEvid(ind, ind->idose[ssIxds])) continue;
    bool linked = false, before = false;
    for (int j = from + 1; j < ind->ndoses && !linked; ++j) {
      if (!match(j)) continue;
      linked = ssLagCompanionOf(ind, j, t) == 1;
      if (j > t && j < ssIxds && ssLagCompanionOf(ind, j, ssIxds) == -1) before = true;
    }
    if (!linked && !before) skip++;
  }
  return skip;
}

// The dose index of ssIxds's companion among the doses `match` accepts, or -1:
// the one linked to it when there is one; else, without links, companions
// follow their records in order, so the k-th unlinked twin takes the k-th
// unlinked match (#2619).  The search starts at the first co-timed twin.
template <typename Match>
static int ssLagFindCompanion(rx_solving_options_ind *ind, int ssIxds,
                              bool sameIi, Match match) {
  int from = ssIxds;
  for (int j = 0; j < ssIxds; ++j) {
    if (ssLagIsTwin(ind, j, ssIxds, false)) {
      from = j;
      break;
    }
  }
  for (int j = from + 1; j < ind->ndoses; ++j) {
    if (match(j) && ssLagCompanionOf(ind, j, ssIxds) == 1) return j;
  }
  // The earlier twins no match is linked to share the unlinked matches that
  // follow this record (records sorted by evid keep every companion after every
  // ss record); a twin whose unlinked matches already sit before this record
  // (tieOrder = "data" keeps each record's companions after it) takes none.
  int skip = ssLagEarlierTwinsSkipped(ind, from, ssIxds, sameIi, match);
  for (int j = ssIxds + 1; j < ind->ndoses; ++j) {
    if (!match(j) || ssLagCompanionOf(ind, j, ssIxds) != -1) continue;
    if (skip == 0) return j;
    skip--;
  }
  return -1;
}

// The rates of a steady-state infusion from dose infB to infE; returns the F
// that scales its duration (1 for a fixed duration).  A data rate's cycles keep
// that duration, so an f() that reads a state fails the solve: it is also read
// without one (#2890)
static inline double ssInfRates(rx_solving_options_ind *ind, int infB, int infE,
                                double *yp, double *rateOn, double *rateOff) {
  if (ind->whI == EVIDF_INF_RATE) {
    *rateOn = getDose(ind, ind->idose[infB]);
    *rateOff = getDose(ind, ind->idose[infE]);
    rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
    if (rx->needSort & needSortFState) getAmtAtRecord(ind, ind->idose[infB], 1.0, rx->ypNA);
    return getAmtAtRecord(ind, ind->idose[infB], 1.0, yp);
  }
  ssInfDurRates(ind, infB, infE, yp, rateOn, rateOff);
  return 1.0;
}

extern "C" const int *rxSsHoldMask(void);

// Enters dose ixds into the right-hand side's dose history at xout without
// handling it: the record's own start of a lagged steady-state infusion whose
// alag() is 0, which handleSS() runs inline and lists as ignored (#2610).
static inline void ssDoseHistoryNow(rx_solving_options_ind *ind, int ixds, double xout, int neq) {
  if (ixds < 0 || ixds >= ind->ndoses || ind->inLhs) return;
  int rec = ind->idose[ixds], pos = 0;
  while (pos < ind->n_all_times && ind->ix[pos] != rec) pos++;
  if (pos >= ind->n_all_times) return;
  int idx = ind->idx, oIxds = ind->ixds, wh = ind->wh, cmt = ind->cmt,
    wh100 = ind->wh100, whI = ind->whI, wh0 = ind->wh0;
  ind->idx = pos; ind->ixds = ixds;
  getWh(getEvid(ind, rec), &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  int firstAny = ISNA(ind->tfirst), dn = ind->dosenum;
  handleTlastInline(&xout, ind);
  if (ind->dosenum != dn) _esTlUntracked(ind, neq, firstAny);
  ind->idx = idx; ind->ixds = oIxds; ind->wh = wh; ind->cmt = cmt;
  ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
}

// The states rxSolve(ssCmt=) leaves out keep their value from before the
// steady-state dose
struct ssAdvanceScope {
  rx_solving_options_ind *ind;
  double *yp;
  int neq;
  int *istate;
  const int *hold;
  std::vector<double> held;
  ssAdvanceScope(rx_solving_options_ind *i, double *y, int n, int *ist) :
    ind(i), yp(y), neq(n), istate(ist), hold(rxSsHoldMask()) {
    if (hold != NULL) rxMemAssign(fixed, held, yp, yp + neq);
  }
  ~ssAdvanceScope() {
    if (hold == NULL) return;
    bool changed = false;
    for (int k = 0; k < neq; ++k) {
      if (hold[k] && yp[k] != held[k]) {
        yp[k] = held[k];
        changed = true;
      }
    }
    if (changed) *istate = 1;
  }
};

// Forward eventSens, an ss = 2 record that its lag moves as a whole (classic EVID 120, 10220): the added regimen's
// periodic sensitivity (after its own infusion start) carries -f(x_ss)*dlag, where the exact jump has
// f0(x-) - f(x- + x_ss), f0 with the rates before the record (the record ends a running infusion); add the
// difference dlag*D, D = f0(x-) + f(x_ss) - f(x+), which is zero on a linear model without such an infusion (#2428).
struct esSS2Lag {
  rx_solving_options_ind *ind;
  int id, cmt, neq;
  double t;
  double *y[3];  // the state before the record, the added regimen's steady state, their sum
  const double *rate0;  // the infusion rates (all neq) at the record, with its own infusion
  double own;  // the record's own infusion rate in cmt
  const std::vector<double> *ownS;  // and its d(rate)/dp, empty for none
  // the lag tables: dlag (ns x np); of the second-order rows, when there are any, d2lag (ns x np x np2) and dlag of the
  // calcSens2 parameters (ns x np2)
  std::vector<double> dLag, d2Lag, dLagQ;
};

// The right-hand side at state j (all neq rows when full, else the physical ones); the state before the record takes
// the rates before it: those at the record less the current ones, and in cmt less only the record's own (a duration
// over ii has several of its regimen's infusions running at the record)
static inline int esSS2LagRhs(esSS2Lag &s, int j, bool full, double *out) {
  int ns = _rxEsNState;
  std::vector<double> rate;
  if (j == 0) {
    rxMemAssign(fixed, rate, s.ind->InfusionRate, s.ind->InfusionRate + s.neq);
    for (int k = 0; k < s.neq; ++k) s.ind->InfusionRate[k] = s.rate0[k] - rate[k];
    s.ind->InfusionRate[s.cmt] = s.rate0[s.cmt] - s.own;
    int ns = _rxEsNState;
    for (size_t p = 0; p < s.ownS->size(); ++p) {
      int k = ns + (int)p * ns + s.cmt;
      s.ind->InfusionRate[k] = s.rate0[k] - (*s.ownS)[p];
    }
  }
  int ok = full ? _esRhsFull(s.id, s.t, s.y[j], s.neq, out, s.ind) : _esRhs(s.id, s.t, s.y[j], ns, s.neq, out, s.ind);
  if (j == 0) std::copy(rate.begin(), rate.end(), s.ind->InfusionRate);
  return ok;
}

// D (n rows: the physical ones, or all neq for the sensitivity rows); the right-hand sides at the three states in f
static inline int esSS2LagD(esSS2Lag &s, bool full, std::vector<double> *f, std::vector<double> &D) {
  int n = full ? s.neq : _rxEsNState;
  rxMemAssign(fixed, D, n, 0.0);
  for (int j = 0; j < 3; ++j) {
    rxMemAssign(fixed, f[j], n, 0.0);
    if (!esSS2LagRhs(s, j, full, f[j].data())) return 0;
  }
  for (int k = 0; k < n; ++k) D[k] = f[0][k] + f[1][k] - f[2][k];
  return 1;
}

// The moving-time part of the second-order rows, both parameters moving the record:
// T = J(x-) f0(x-) + J(x_ss) f(x_ss) + J(x+) f(x+) - 2 J(x+) (f0(x-) + f(x_ss)), zero when J is constant
static inline int esSS2LagT(esSS2Lag &s, std::vector<double> *f, std::vector<double> &T) {
  int ns = _rxEsNState;
  std::vector<double> w, ab;
  rxMemAssign(fixed, T, ns, 0.0);
  rxMemAssign(fixed, w, ns, 0.0);
  rxMemAssign(fixed, ab, ns, 0.0);
  for (int k = 0; k < ns; ++k) ab[k] = f[0][k] + f[1][k];
  const double sg[4] = {1.0, 1.0, 1.0, -2.0};
  const double *vs[4] = {f[0].data(), f[1].data(), f[2].data(), ab.data()};
  for (int j = 0; j < 4; ++j) {
    if (!_esJv(s.id, s.t, s.y[j < 3 ? j : 2], ns, s.neq, vs[j], w.data(), NULL, s.ind)) return 0;
    for (int k = 0; k < ns; ++k) T[k] += sg[j] * w[k];
  }
  return 1;
}

// Fills the lag tables; whether the lag moves the record
static inline int esSS2LagTables(esSS2Lag &s) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  if (np2 <= 0 || d2LagEs == NULL || _esNeed2(ns, np, np2) > s.neq) np2 = 0;
  rxMemAssign(fixed, s.dLag, (size_t)ns * np, 0.0);
  rxMemAssign(fixed, s.d2Lag, (size_t)ns * np * np2, 0.0);
  rxMemAssign(fixed, s.dLagQ, (size_t)ns * np2, 0.0);
  rxEsLag(dLagEs, s.id, s.t, s.y[2], s.dLag.data());
  if (np2 > 0) rxEsLag(d2LagEs, s.id, s.t, s.y[2], s.d2Lag.data());
  if (np2 > 0 && dLagQEs != NULL) rxEsLag(dLagQEs, s.id, s.t, s.y[2], s.dLagQ.data());
  return _esLagMoves(s.dLag.data() + s.cmt * np, np, s.dLagQ.data() + s.cmt * np2,
                     s.d2Lag.data() + s.cmt * np * np2, np2);
}

// The second-order rows: d/dq of dlag_p*D, with D's sensitivity rows (R, all neq rows) for dD/dq and dD/dp, d2lag_pq*D
// and the moving-time part dlag_p*dlag_q*T
static inline void esSS2LagFix2(esSS2Lag &s, const std::vector<double> &D) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  if (s.d2Lag.empty()) return;
  std::vector<double> R, T, f[3];
  const double *dLagQ = s.dLagQ.data() + s.cmt * np2;
  bool anyQ = std::any_of(dLagQ, dLagQ + np2, [](double v) { return v != 0.0; });
  if (!esSS2LagD(s, true, f, R)) return;
  if (!anyQ) {
    rxMemAssign(fixed, T, ns, 0.0);
  } else if (!esSS2LagT(s, f, T)) {
    return;
  }
  double *G = _esRhsQ(s.id, s.t, s.y[2], ns, np2);
  if (G == NULL) return;
  for (int p = 0; p < np; ++p) {
    double dlp = s.dLag[s.cmt * np + p];
    for (int q = 0; q < np2; ++q) {
      double d2 = s.d2Lag[s.cmt * (np * np2) + p * np2 + q], dlq = dLagQ[q];
      int qp = _esQToP(G, ns, np, np2, q);
      for (int k = 0; k < ns; ++k) {
        double v = d2 * D[k] + dlq * R[ns + p * ns + k] + dlp * dlq * T[k];
        if (qp >= 0) v += dlp * R[ns + qp * ns + k];
        if (v != 0.0) _esAdd2(s.y[2], ns, np, np2, p, q, k, v);
      }
    }
  }
  free(G);
}

// yPre: the state before the record, ySs: the added regimen's steady state, yp: their sum (updated); rate0: the
// infusion rates at the record, with its own infusion, whose rate in cmt is own
static inline void esSS2LagFix(rx_solving_options_ind *ind, int id, int cmt, int neq0, double t, double *yPre,
                               double *ySs, double *yp, const double *rate0, double own,
                               const std::vector<double> &ownS) {
  int ns = _rxEsNState, np = _rxEsNParam;
  if (!_esOn() || np <= 0 || dLagEs == NULL || cmt < 0 || cmt >= ns || !_esDense(neq0)) return;
  esSS2Lag s = {ind, id, cmt, neq0, t, {yPre, ySs, yp}, rate0, own, &ownS, {}, {}, {}};
  if (!esSS2LagTables(s)) return;
  std::vector<double> D, f[3];
  if (!esSS2LagD(s, false, f, D)) return;
  esSS2LagFix2(s, D);  // reads the first-order rows before they change
  for (int p = 0; p < np; ++p) {
    for (int k = 0; k < ns; ++k) yp[ns + p * ns + k] += s.dLag[cmt * np + p] * D[k];
  }
}

// The ss = 2 superposition yp += add, with esSS2LagFix() when the record moves with its lag as a whole (fix); rate0:
// the infusion rates at the record (NULL without forward event sensitivities), own: the record's own rate in its
// compartment
static inline void ssAddSaved(rx_solving_options_ind *ind, int id, int *neq, double t, double *yp,
                              const std::vector<double> &add, const double *rate0, double own,
                              const std::vector<double> &ownS, bool fix) {
  std::vector<double> ySs;
  fix = fix && rate0 != NULL && _esOn() && dLagEs != NULL;
  if (fix) rxMemAssign(fixed, ySs, yp, yp + neq[0]);
  for (int j = neq[0]; j--;) yp[j] += add[j];
  if (fix) esSS2LagFix(ind, id, ind->cmt, neq[0], t, ind->solveSave, ySs.data(), yp, rate0, own, ownS);
}

// _adjSS2add once the whole ss = 2 dose is given (yp): with the terms of the lag that the sum's tangents have and the
// added regimen's own state has not, so that taking it away leaves that state (fix, rate0, own: as above)
static void adjSs2AddLag(rx_solving_options_ind *ind, int id, int cmt, int *neq, double t, const double *yp,
                         const std::vector<double> &rate0, double own, const std::vector<double> &ownS, bool fix) {
  if (!fix || rate0.empty() || !_esOn() || dLagEs == NULL || (int)_adjSS2add.size() < neq[0]) return;
  const int n = neq[0], n1 = _rxEsNState * (1 + _rxEsNParam);
  std::vector<double> y0, y, ySs(n);
  adjWithPending(ind, yp, n, y0);
  // (the second-order terms read the first-order ones of the sum without the lag's: a second pass)
  for (int pass = 0; pass < (n > n1 ? 2 : 1); ++pass) {
    for (int j = 0; pass > 0 && j < n1; ++j) y0[j] -= y[j] - y0[j];
    y = y0;
    for (int j = 0; j < n; ++j) ySs[j] = y0[j] - _adjSS2add[j];
    esSS2LagFix(ind, id, cmt, n, t, ind->solveSave, ySs.data(), y.data(), rate0.data(), own, ownS);
  }
  for (int j = 0; j < n; ++j) _adjSS2add[j] += y[j] - y0[j];
}

// dosed copies of the adjoint's tangents among the records (a copy's stop is marked with ii < 0)
static bool ssInfHasCopies(rx_solving_options_ind *ind) {
  for (int k = 0; k < ind->ndoses; ++k) if (getIi(ind, ind->idose[k]) < 0.0) return true;
  return false;
}

// The adjoint hand-off of a modeled rate()/dur() ss infusion as long as ii or longer (#2371): over the period from the dose
// nOver + 1 infusions of rate R = F*amt/dur run for `on`, then nOver of them for `off`; nNow of the earlier ones end at the
// dose itself, with no stop pushed.  A lagged one is refused, and one with copies: no group is formed for it above.
static void adjSsModeledLong(rx_solving_options_ind *ind, int c, int wI, double amtRaw, double t, double *yp, double dur,
                             double on, double off, int nOver, int nNow, bool lagged) {
  _adjSSinfKind = 1; _adjSSinfCmt = c;
  if (lagged || ssInfHasCopies(ind) || nOver < 1 || !(dur > 0.0)) { _adjSSinfModeled = -1; return; }
  double amt = ssReadAmt(ind, ind->id, c, amtRaw, t, yp), R = amt / dur;
  _adjSSinfDur = on; _adjSSinfRate = (nOver + 1) * R;
  _adjSSinfDur2 = off; _adjSSinfRate2 = nOver * R;
  _adjSSinfModeled = (wI == EVIDF_MODEL_DUR_ON) ? 2 : 1;
  _adjSSinfAmt = amt; _adjSSinfAmtRaw = amtRaw;
  _adjSSinfOver = nOver; _adjSSinfOverNow = nNow;
}

// Keeps the doses of the steady-state cycles off the list of applied doses, and adds what handleSS() did at its end
//
// The on flags with which each steady state of the subject was solved, by the place of its record: the reversal replays
// the period after the solve, when a later record may have switched a compartment off
struct adjSsOnT { int idx; std::vector<double> on; };
RX_TLS_OBJ(static, std::vector<adjSsOnT>, _adjSsOn);
static const double *adjSsOnAt(int idx) {   // (NULL: not recorded)
  for (size_t q = _adjSsOn.size(); q-- > 0;) if (_adjSsOn[q].idx == idx) return _adjSsOn[q].on.data();
  return NULL;
}
static void adjSsOnPut(const rx_solving_options_ind *ind, const rx_solving_options *op, int idx) {
  if (!op->adjoint || ind->on == NULL || idx < 0) return;
  _adjSsOn.push_back({idx, std::vector<double>(ind->on, ind->on + op->neq)});
}
struct ssAppliedScope {
  rx_solving_options_ind *ind;
  const rx_solving_options *op;
  rxApplied *const applied;
  const int cmt, idx, &start, &stop;
  const double &ii, &dur, &rateOn;
  double lag = 0.0;
  int full = 0;   // (rxSsApplied::full)
  ssAppliedScope(rx_solving_options_ind *i, const rx_solving_options *op_, const int &on, const int &off,
                 const double &ii_, const double &dur_, const double &rate) :
    ind(i), op(op_), applied(i->applied), cmt(i->cmt), idx(i->idx), start(on), stop(off), ii(ii_), dur(dur_),
        rateOn(rate) {
    ind->applied = NULL;
  }
  int raw(int ixds) const { return ixds >= 0 && ixds < ind->ndoses ? ind->idose[ixds] : -1; }
  ~ssAppliedScope() {
    ind->applied = applied;
    adjSsOnPut(ind, op, idx);
    if (applied == NULL) return;
    std::vector<int> more;
    for (const ssCompRec &c : _ssComp) more.push_back(raw(c.dose));
    const rxSsApplied s = {raw(start), raw(stop), ii, lag, dur, ind->InfusionRate[cmt], rateOn, full,
      more.data(), (int)more.size()};
    applied->add(applied, ind, NA_REAL, &s);
  }
};

// A modeled ss infusion exactly as long as ii: its steady state is constant, but its duration moves its stop off the next
// dose, so the adjoint reverses it as one longer than ii whose earlier infusion ends at the dose (#2371); a continuous
// one (doSSinf) is refused.
static void adjSsModeledFull(rx_solving_options_ind *ind, int infBixds, double t, double *yp, double dur, double ii,
                             int doSSinf, bool lagged) {
  if (doSSinf) { _adjSSinfModeled = -1; return; }
  int w, c, w100, wI, w0;
  getWh(getEvid(ind, ind->idose[infBixds]), &w, &c, &w100, &wI, &w0);
  if (wI != EVIDF_MODEL_RATE_ON && wI != EVIDF_MODEL_DUR_ON) { _adjSSinfModeled = -1; return; }
  adjSsModeledLong(ind, c, wI, getDose(ind, ind->idose[infBixds]), t, yp, dur, 0.0, ii, 1, 1, lagged);
}

// Publishes the start yp of a steady-state search. The model's initial conditions set only the states that have one,
// unless ssReset: a state they leave alone comes out as it went in, for two values. ss = 3 applies neither
static void adjSsStartSet(int *neq, const double *yp, bool ss3, bool reset, t_update_inis u_inis,
                          rx_solving_options_ind *ind, rx_solving_options *op) {
  const int n = neq[0];
  _adjSSsearch.n = 0; _adjSSsearch.time = _adjSSsearch.rate = 0.0; _adjSSsearch.byTol = false;
  _adjSSsearch.met = true;
  reset = reset && !ss3;
  rxMemAssign(adjointSsState, _adjSSsearch.start, yp, yp + n);
  rxMemAssign(adjointSsState, _adjSSsearch.current, n, (char)(reset ? 0 : 1));
  _adjSSsearch.par.clear(); _adjSSsearch.dx0.clear();
  if (ss3) return;
  const double probe[2] = {1.25, 2.5};
  for (int q = 0; q < 2 && !reset; ++q) {
    std::vector<double> y(n, probe[q]);
    inisAtRecord(ind, ind->rx ? ind->rx : &rx_global, neq[1], y.data(), u_inis);
    for (int j = 0; j < n; ++j) if (!(y[j] == probe[q])) _adjSSsearch.current[j] = 0;
  }
  // (a switched-off compartment stays at 0: no initial condition reaches it)
  for (int j = 0; ind->on != NULL && j < n; ++j) if (!ind->on[j]) _adjSSsearch.current[j] = 1;
  rxAdjCovGet(ind, op, _adjSSsearch.par);   // (those x(0) was just read with)
}

// The cycles of a steady state run on the time since the dose, and the record of a lagged dose leaves them at ii - lag
// of that clock.  So its doses do not move with alag() (rxEsLag()), and the sensitivities get one shift where the
// cycles end: those of the state at the time -alag(p), y(-alag(p), p) (_esOnYTotal()), at every order.  A record that
// moves as a whole with its lag (evid 110, 120, ssAtDoseTime=FALSE) leaves no such state and keeps its jumps
struct esSSLagShift {
  rx_solving_options_ind *ind;
  int *neq;
  int rec, cmt;
  double tLag, ssTime;  // the record's time, where alag() is read, and that of its covariates
  bool armed;
  esSSLagShift(rx_solving_options_ind *i, int *n, int r, double t, double xp, bool lagged) :
    ind(i), neq(n), rec(r), cmt(i->cmt), tLag(t), ssTime(xp),
    armed(lagged && _esOn() && dLagEs != NULL && _rxEsNParam > 0 && _esDense(n[0]) && cmt >= 0 && cmt < _rxEsNState) {
    _rxEsSSLag = armed;
  }
  ~esSSLagShift() { _rxEsSSLag = 0; _rxEsSSClock = NAN; }
  // the cycles end here: yp is the state they left at `clock` of theirs, and IR the rates there
  void apply(double *yp, double *IR, double clock) {
    _rxEsSSClock = NAN;
    if (!armed) return;
    armed = false;
    _rxEsSSLag = 2;
    int idx = ind->idx;
    double tlast = ind->tlast, tlastS = ind->tlastS[cmt], time = ind->ssTime;
    ind->idx = rec;
    ind->tlast = ind->tlastS[cmt] = ind->curShift;  // as solveSSCycle()
    ind->ssTime = ssTime;
    _esOnYTotal(neq[1], clock, tLag, yp, IR, cmt, neq[0], ind, -1.0);
    ind->idx = idx;
    ind->tlast = tlast;
    ind->tlastS[cmt] = tlastS;
    ind->ssTime = time;
    _rxEsSSLag = 0;
  }
};

// Forward eventSens, a bolus steady state its lag moves as a whole (classic EVID 110/120): the cycles read the
// covariates at the record time T = tau (ssTime) and t on a 0..ii clock, and their in-cycle lag rows
// j = f(x-) - f(x+) leave the lag part P = (I - M)^-1 M j at the trough.  The exact lag part there is
// -f(x_tr, tau) + dx_tr/dT, so add dlag * C, C = D - f(x_tr, tau), with D = dx_tr/dT - P the derivative of the
// trough when the covariates are read at T + d and every cycle's dose is kicked by -d*j (#2461).
struct esSSLagT {
  int *neq, *BadDose, *i, *istate, nx, id, evid, adj, ns;
  double *InfusionRate, *dose, xout, ii;
  rx_solving_options *op;
  rx_solving_options_ind *ind;
  t_update_inis u_inis;
  void *ctx;
};

// The physical right-hand side at time t with the covariates read at the record time
static inline int esSSLagTRhs(esSSLagT &s, double t, double *y, double *out) {
  double ssTime = s.ind->ssTime;
  s.ind->ssTime = s.xout;
  int ok = _esRhs(s.id, t, y, s.ns, s.neq[0], out, s.ind);
  s.ind->ssTime = ssTime;
  return ok;
}

// Whether the right-hand side at y reads t (the covariates held at the record time)
static inline bool esSSLagTReadsT(esSSLagT &s, double *y) {
  // (also a third time, for a right-hand side periodic in ii)
  std::vector<double> f0, f1, f2;
  rxMemAssign(fixed, f0, s.ns, 0.0);
  rxMemAssign(fixed, f1, s.ns, 0.0);
  rxMemAssign(fixed, f2, s.ns, 0.0);
  if (!esSSLagTRhs(s, s.xout, y, f0.data()) || !esSSLagTRhs(s, s.xout + s.ii, y, f1.data()) ||
      !esSSLagTRhs(s, s.xout + 0.3819660113 * s.ii, y, f2.data())) {
    return false;
  }
  return f0 != f1 || f0 != f2;
}

// Whether the steady state can depend on T, or its cycle clock on t: a covariate with a slope at the record, or
// a right-hand side that reads t
static inline bool esSSLagTNeeded(esSSLagT &s, double *ytr) {
  rx_solving_options *op = s.op;
  rx_solve *rx = s.ind->rx != NULL ? s.ind->rx : &rx_global;
  if (op->do_par_cov) {
    for (int c = 0; c < op->ncov; ++c) {
      if (_rxCovSlope(s.xout, (unsigned int)s.id, rx, s.ind->idx, c) != 0.0) return true;
    }
  }
  return esSSLagTReadsT(s, ytr);
}

// max |a_k - b_k| / (1 + |b_k|) over the physical states
static inline double esSSLagTDiff(const double *a, const double *b, int ns) {
  double d = 0.0;
  for (int k = 0; k < ns; ++k) {
    double e = fabs(a[k] - b[k]) / (1.0 + fabs(b[k]));
    if (e > d) d = e;
  }
  return d;
}

// One dose and cycle from the trough y (covariates at the current ssTime); kick (ns, or NULL) is added after the
// dose, and j (ns, or NULL) takes f(x-) - f(x+) of the dose at the record time
static inline void esSSLagTCycle(esSSLagT &s, double *y, const double *kick, double *j) {
  rx_solving_options_ind *ind = s.ind;
  std::vector<double> fm;
  if (j != NULL) {
    rxMemAssign(fixed, fm, s.ns, 0.0);
    if (!esSSLagTRhs(s, s.xout, y, fm.data())) j = NULL;
  }
  ind->idx = *s.i;
  handle_evid(s.evid, s.neq[0], s.BadDose, s.InfusionRate, s.dose, y, s.xout, s.neq[1], ind);
  ssCompanionsDose(s.neq, s.BadDose, s.InfusionRate, s.dose, y, s.xout, ind, s.adj);
  if (j != NULL && esSSLagTRhs(s, s.xout, y, j)) {
    for (int k = 0; k < s.ns; ++k) j[k] = fm[k] - j[k];
  }
  if (kick != NULL) {
    for (int k = 0; k < s.ns; ++k) y[k] += kick[k];
  }
  *s.istate = 1;  // restart: the solver integrates from y
  solveSSCycle(s.neq, s.BadDose, s.InfusionRate, s.dose, y, s.ii, 0.0, s.id, s.i, s.nx, s.istate, s.op, ind,
               s.u_inis, s.ctx);
  ind->ixds--;  // this dose stays in place
}

// Iterate the cycles from the trough y with the covariates read at T until the trough settles
static inline void esSSLagTRun(esSSLagT &s, double T, std::vector<double> &y, const double *kick, double *j) {
  std::vector<double> prev;
  double last = R_PosInf;
  s.ind->ssTime = T;
  for (int n = 0; n < s.op->maxSS; ++n) {
    rxMemAssign(fixed, prev, y.begin(), y.begin() + s.ns);
    esSSLagTCycle(s, y.data(), kick, j);
    double d = esSSLagTDiff(y.data(), prev.data(), s.ns);
    if (d < 1e-14 || (n > 4 && d >= last)) break;
    last = d;
  }
  s.ind->ssTime = NA_REAL;
}

// The trough after the perturbation d (y, from the unperturbed trough), j as esSSLagTRun() gives it
static inline void esSSLagTAt(esSSLagT &s, double d, const std::vector<double> &y0, const std::vector<double> &j,
                              std::vector<double> &y) {
  std::vector<double> kick;
  rxMemAssign(fixed, kick, s.ns, 0.0);
  for (int k = 0; k < s.ns; ++k) kick[k] = -d * j[k];
  rxMemAssign(fixed, y, y0.begin(), y0.end());
  esSSLagTRun(s, s.xout + d, y, kick.data(), NULL);
}

// C (ns) for the trough ytr; returns 0 when it cannot be formed.  D is a forward difference (a covariate takes the
// slope to its right), extrapolated to second order.
static inline int esSSLagTC(esSSLagT &s, double *ytr, double *C) {
  int ns = s.ns, neq0 = s.neq[0];
  double h = 1e-4 * (fabs(s.xout) > 1.0 ? fabs(s.xout) : 1.0);
  std::vector<double> y0, y1, y2, j;
  rxMemAssign(fixed, y0, ytr, ytr + neq0);
  rxMemAssign(fixed, j, ns, 0.0);
  esSSLagTRun(s, s.xout, y0, NULL, j.data());
  esSSLagTAt(s, h, y0, j, y1);
  esSSLagTAt(s, 0.5 * h, y0, j, y2);
  if (!esSSLagTRhs(s, s.xout, ytr, C)) return 0;
  for (int k = 0; k < ns; ++k) C[k] = (4.0 * y2[k] - y1[k] - 3.0 * y0[k]) / h - C[k];
  return 1;
}

// dlag (ns x np) at the state y; false when the event sensitivities do not move the record with its lag
static inline bool esSSLagTDLag(esSSLagT &s, double *y, std::vector<double> &dLag) {
  int ns = _rxEsNState, np = _rxEsNParam, cmt = s.ind->cmt;
  s.ns = ns;
  // (a delay() model's cycles would record history)
  if (s.ind->delaySS || !_esOn() || np <= 0 || dLagEs == NULL || cmt < 0 || cmt >= ns || !_esDense(s.neq[0]) || !(s.ii > 0.0)) {
    return false;
  }
  rxMemAssign(fixed, dLag, (size_t)ns * np, 0.0);
  rxEsLag(dLagEs, s.id, s.xout, y, dLag.data());
  return !std::all_of(dLag.begin() + cmt * np, dLag.begin() + (cmt + 1) * np, [](double v) { return v == 0.0; });
}

// yp += dlag * C (the physical rows of each sensitivity block)
static inline void esSSLagTAdd(esSSLagT &s, const std::vector<double> &dLag, const double *C, double *yp) {
  int ns = s.ns, np = _rxEsNParam, cmt = s.ind->cmt;
  for (int p = 0; p < np; ++p) {
    for (int k = 0; k < ns; ++k) yp[ns + p * ns + k] += dLag[cmt * np + p] * C[k];
  }
}

// yp: the trough the bolus steady state left before the record's own dose (updated); ok0: the record moves as a
// whole and its steady state converged
static inline void esSSLagTFix(esSSLagT &s, bool ok0, double *yp) {
  rx_solving_options_ind *ind = s.ind;
  int ns = _rxEsNState;
  std::vector<double> dLag;
  if (!ok0 || !esSSLagTDLag(s, yp, dLag) || !esSSLagTNeeded(s, yp)) return;
  int idx = ind->idx, ixds = ind->ixds;
  std::vector<double> C;
  rxMemAssign(fixed, C, ns, 0.0);
  int ok = esSSLagTC(s, yp, C.data());
  *s.istate = 1;
  ind->idx = idx;
  ind->ixds = ixds;
  if (ok) esSSLagTAdd(s, dLag, C.data(), yp);
}

// An ss record its lag delays (isSsLag): the record's state is the cycle's at clock c = ii - lag, so its exact lag
// part is -f(X(c), c), while the in-cycle lag rows leave P(c) = dX(c)/de with every dose kicked by +e*j.  The
// trough under the kicks e*j, then the dose and the advance to c
static inline void esSSLagAdvAt(esSSLagT &s, double e, const std::vector<double> &y0, const std::vector<double> &j,
                                double c, std::vector<double> &y) {
  std::vector<double> kick;
  rxMemAssign(fixed, kick, s.ns, 0.0);
  for (int k = 0; k < s.ns; ++k) kick[k] = e * j[k];
  rxMemAssign(fixed, y, y0.begin(), y0.end());
  esSSLagTRun(s, s.xout, y, kick.data(), NULL);
  double ii = s.ii;
  s.ii = c;
  s.ind->ssTime = s.xout;
  esSSLagTCycle(s, y.data(), kick.data(), NULL);
  s.ind->ssTime = NA_REAL;
  s.ii = ii;
}

// From the converged trough ytr, before the record's own dose: C = -f(X(c), c) - P(c) (ns) and dlag; false when the
// lag column needs nothing (#2461)
static inline bool esSSLagAdvC(esSSLagT &s, bool ok, double *ytr, double c, std::vector<double> &C,
                               std::vector<double> &dLag) {
  rx_solving_options_ind *ind = s.ind;
  if (!ok || !(c > 0.0) || !esSSLagTDLag(s, ytr, dLag) || !esSSLagTReadsT(s, ytr)) return false;
  int ns = s.ns, idx = ind->idx, ixds = ind->ixds;
  double e = 1e-4 * (s.ii > 1.0 ? s.ii : 1.0);
  std::vector<double> y0, j, yP, yM;
  rxMemAssign(fixed, y0, ytr, ytr + s.neq[0]);
  rxMemAssign(fixed, j, ns, 0.0);
  esSSLagTRun(s, s.xout, y0, NULL, j.data());
  esSSLagAdvAt(s, e, y0, j, c, yP);
  esSSLagAdvAt(s, -e, y0, j, c, yM);
  ind->idx = idx;
  ind->ixds = ixds;
  *s.istate = 1;
  rxMemAssign(fixed, C, ns, 0.0);
  for (int k = 0; k < ns; ++k) y0[k] = 0.5 * (yP[k] + yM[k]);  // X(c)
  if (!esSSLagTRhs(s, c, y0.data(), C.data())) return false;
  for (int k = 0; k < ns; ++k) C[k] = -C[k] - (yP[k] - yM[k]) / (2.0 * e);
  return true;
}

// The steady state of a modeled infusion whose window depends on the state
// (rxode2#2638): the regimen's doses are given one interval at a time from the
// starting state.  Each start reads its own rate and duration, and each
// infusion stops at its own time with the rate it added, so a duration may be
// shorter or longer than ii and may cross it.
struct ssMovingInf {
  int *neq, *BadDose;
  double *InfusionRate, *dose, *yp;
  double xout, xp;
  int id, *i, nx, *istate;
  rx_solving_options *op;
  rx_solving_options_ind *ind;
  t_update_inis u_inis;
  void *ctx;
  int infB, infE, bi, ei;  // the start's and stop's dose and sorted indices
  double curIi;
  bool probe;  // only find out whether the window moves: stop at the first that does
  // the last start
  double rate = 0.0, dur = 0.0;
  // the running infusions: stop time on the 0..ii cycle clock, rate, and what
  // the start added to every state's rate (its sensitivities' forcing too)
  std::vector<double> tStop, rates, forcing;
  std::vector<double> before, last, tStop0, rates0, forcing0;

  // the rates of the running infusions, summed so no rounding is left behind
  void sumRates() {
    int n = neq[0];
    std::fill(InfusionRate, InfusionRate + n, 0.0);
    for (size_t q = 0; q < rates.size(); ++q) {
      for (int k = 0; k < n; ++k) InfusionRate[k] += forcing[q * n + k];
    }
  }
  // starts the regimen's infusion; false when rate() or dur() is refused
  bool start() {
    int n = neq[0], rec = ind->idose[infB];
    std::copy(InfusionRate, InfusionRate + n, before.begin());
    ind->idx = bi;
    ind->ixds = infB;
    handle_evid(getEvid(ind, rec), n, BadDose, InfusionRate, dose, yp, xout, neq[1], ind);
    if (ind->err || (ssWindowMoved(ind) && probe)) return false;
    rate = -getDose(ind, rec + 1);
    dur = ssWindowDur(ind, rec);
    if (rate == 0.0) return true;  // dur() = 0: given as a bolus
    tStop.push_back(dur);
    rates.push_back(rate);
    for (int k = 0; k < n; ++k) forcing.push_back(InfusionRate[k] - before[k]);
    sumRates();
    return true;
  }
  // stops the infusions due at t with the rate each one added
  void stopDue(double t) {
    int n = neq[0], rec = ind->idose[infE];
    double keep = ind->dose[rec];
    for (size_t q = 0; q < tStop.size();) {
      if (tStop[q] > t + _ssWin.tol) {
        ++q;
        continue;
      }
      ind->dose[rec] = -rates[q];
      ind->idx = ei;
      ind->ixds = infE;
      handle_evid(getEvid(ind, rec), n, BadDose, InfusionRate, dose, yp, xout + dur, neq[1], ind);
      tStop.erase(tStop.begin() + q);
      rates.erase(rates.begin() + q);
      forcing.erase(forcing.begin() + q * n, forcing.begin() + (q + 1) * n);
      sumRates();
    }
    ind->dose[rec] = keep;
  }
  // one start and the solve to span on the cycle clock, which then restarts;
  // covariates are read at ssTime; no start when the dose was given already
  bool cycle(double span, double ssTime, bool given = false) {
    if (!given && !start()) return false;
    stopDue(0.0);  // f() = 0: a rate that lasts no time
    for (double t = 0.0; t < span - _ssWin.tol;) {
      double next = span;
      for (size_t q = 0; q < tStop.size(); ++q) next = min2(next, tStop[q]);
      if (next > span - _ssWin.tol) next = span;
      *istate = 1;
      ind->ssTime = ssTime;
      solveSSCycle(neq, BadDose, InfusionRate, dose, yp, next, t, id, i, nx, istate,
                   op, ind, u_inis, ctx);
      if (ind->rc[0] == -2019) return false;
      t = next;
      stopDue(t);
    }
    for (size_t q = 0; q < tStop.size(); ++q) tStop[q] -= span;
    return true;
  }
  // whether the trough converged; keeps it for the next cycle
  bool converged() {
    bool ret = true;
    for (int k = neq[0]; k--;) {
      if (ind->ssRtol[k]*fabs(yp[k]) + ind->ssAtol[k] <= fabs(yp[k] - last[k])) ret = false;
      last[k] = yp[k];
    }
    return ret;
  }
  // gives the doses before the steady-state one, between minSS and maxSS of them;
  // given: yp holds the first one, a bolus
  bool solve(int minSS, int maxSS, bool given) {
    int n = neq[0], same = 0;
    rxMemAssign(fixed, before, n, 0.0);
    rxMemAssign(fixed, last, yp, yp + n);
    for (int j = 0; j < maxSS; ++j) {
      tStop0 = tStop; rates0 = rates; forcing0 = forcing;
      if (!cycle(curIi, xp, given && j == 0)) {
        if (ind->err || j + 1 < minSS || op->strictSS) return false;
        // keep the last trough, as the other steady-state solves do
        std::copy(last.begin(), last.end(), yp);
        tStop = tStop0; rates = rates0; forcing = forcing0;
        sumRates();
        ind->rc[0] = 2019;
        return true;
      }
      same = converged() ? same + 1 : 0;
      // the infusions still running started from converged troughs too
      if (j + 1 >= minSS && same > (int)tStop.size()) return true;
    }
    if (!probe) ssNotConverged(op->minSS, op->maxSS, ind->rc[0]);
    return true;
  }
  // The steady-state dose at t0, whose own start arrives lag + overIi*ii later:
  // solves to t0 and pushes the stops of the running infusions and the windows
  // still to arrive.  The stop of an unlagged dose's only infusion is kept, not
  // pushed, when keep.
  bool place(double t0, double lag, int overIi, int regEvid, int extraEvid, bool keep, bool *kept,
             esSSLagShift &shift) {
    if (lag > 0 && !cycle(curIi - lag, t0)) return false;
    shift.apply(yp, InfusionRate, curIi - lag);
    if (!(lag > 0) && !start()) return false;
    *kept = keep && rate != 0.0 && tStop.size() == 1;
    for (size_t q = 0; !*kept && q < tStop.size(); ++q) {
      pushDosingEvent(t0 + tStop[q], -rates[q], extraEvid, ind);
    }
    int rec = ind->idose[infB];
    for (int cur = lag > 0 ? 0 : 1; cur <= overIi; ++cur) {
      double t = t0 + lag + cur*curIi;
      if (rate == 0.0) {  // dur() = 0: a bolus
        double amt = getDose(ind, rec);
        pushDosingEvent(t, amt, getEvidClassic(ind->cmt + 1, amt, 0.0, 0.0, 0.0, 1, 0), ind);
        continue;
      }
      pushDosingEvent(t, rate, regEvid, ind);
      pushDosingEvent(t + dur, -rate, regEvid, ind);
    }
    return true;
  }
};

// whether the dose of raw record rec is a modeled dur() of 0, whose stop is dose
// offIxds: handle_evid() gave it as a bolus (not one with f() = 0)
static inline bool ssZeroDur(rx_solving_options_ind *ind, int rec, int offIxds) {
  if (offIxds < 1 || offIxds >= ind->ndoses || getDose(ind, ind->idose[offIxds]) != 0.0 ||
      _esZeroWin(getDose(ind, ind->idose[offIxds]))) return false;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, rec), &wh, &cmt, &wh100, &whI, &wh0);
  return whI == EVIDF_MODEL_DUR_ON && isEvidModeledDurationStop(getEvid(ind, ind->idose[offIxds]));
}

extern "C" int *rxSsRestarted(void) {
  static thread_local int restarted = 0;
  return &restarted;
}

extern "C" void rxSsInis(rx_solving_options_ind *ind, int id, double *yp) {
  inisAtRecord(ind, ind->rx ? ind->rx : &rx_global, id, yp, rxInisSwap != NULL ? rxInisSwap : update_inis);
}

// x(0) at the steady-state record rec, unless handle_evid() already set it before
// the dose: then only the states ssReset restarted need it, and the dose stays
static inline void ssInisRecord(rx_solving_options_ind *ind, int rec, int *neq, double *yp,
                                rx_solving_options *op, int doSS2, t_update_inis u_inis) {
  bool dosed = _ssInisBeforeDose(op, getEvid(ind, rec));
  if (dosed && !(op->ssReset && !doSS2)) return;
  double keep = dosed ? yp[ind->cmt] : 0.0;
  inisAtRecord(ind, ind->rx ? ind->rx : &rx_global, neq[1], yp, u_inis);
  if (dosed) yp[ind->cmt] = keep;
}

// whether the dose handleSSbolus() is to give lands on the state ssReset restarted
static inline void ssFlagRestart(bool giveFirst, bool ss3, rx_solving_options *op, int doSS2) {
  *rxSsRestarted() = giveFirst && !ss3 && op->ssReset && !doSS2;
}

// The same for an infusion steady state (dur < ii) whose start its lag delays: the record's state is the cycle's at
// clock c = ii - lag, and the in-cycle lag rows sit at the starts and the stops (#2461)
struct esSSLagInf {
  esSSLagT s;
  int bi, ei, infB, infE;
  double dur, offAt;  // the stop on the cycle clock, and after the record (the full duration)
  ssInfDurRunning *running;  // a duration longer than ii: the infusions running at once (or NULL)
};

// The start (on) or the stop of the cycle into y, kicked by e times its lag row
static inline void esSSLagInfEv(esSSLagInf &q, bool on, double *y, double e) {
  esSSLagT &s = q.s;
  rx_solving_options_ind *ind = s.ind;
  double t = on ? s.xout : s.xout + q.offAt;
  std::vector<double> fm, fp;
  rxMemAssign(fixed, fm, s.ns, 0.0);
  rxMemAssign(fixed, fp, s.ns, 0.0);
  bool row = e != 0.0 && esSSLagTRhs(s, t, y, fm.data());
  ind->idx = on ? q.bi : q.ei;
  ind->ixds = on ? q.infB : q.infE;
  if (on && q.running != NULL) q.running->startPre(s.InfusionRate);
  handle_evid(getEvid(ind, ind->idose[ind->ixds]), s.neq[0], s.BadDose, s.InfusionRate, s.dose, y, t, s.neq[1], ind);
  if (q.running != NULL) {
    if (on) q.running->startPost(s.InfusionRate);
    else q.running->stopPost(s.InfusionRate);
  }
  ssInfCompApply(on, s.neq, s.BadDose, s.InfusionRate, s.dose, y, t, ind);
  if (row && esSSLagTRhs(s, t, y, fp.data())) {
    for (int k = 0; k < s.ns; ++k) y[k] += e * (fm[k] - fp[k]);
  }
}

// Solve y over the cycle clock a..b
static inline void esSSLagInfSolve(esSSLagInf &q, double *y, double a, double b) {
  esSSLagT &s = q.s;
  *s.istate = 1;
  s.ind->ssTime = s.xout;
  solveSSCycle(s.neq, s.BadDose, s.InfusionRate, s.dose, y, b, a, s.id, s.i, s.nx, s.istate, s.op, s.ind, s.u_inis,
               s.ctx);
}

// From the trough y through the cycle to clock c
static inline void esSSLagInfTo(esSSLagInf &q, double *y, double e, double c) {
  esSSLagInfEv(q, true, y, e);
  esSSLagInfSolve(q, y, 0.0, c < q.dur ? c : q.dur);
  if (c > q.dur) {
    esSSLagInfEv(q, false, y, e);
    esSSLagInfSolve(q, y, q.dur, c);
  }
}

// X(c) when every lag row is kicked by e, from the converged trough y0
static inline void esSSLagInfAt(esSSLagInf &q, double e, const std::vector<double> &y0, double c,
                                std::vector<double> &y) {
  esSSLagT &s = q.s;
  std::vector<double> prev;
  double last = R_PosInf;
  rxMemAssign(fixed, y, y0.begin(), y0.end());
  for (int n = 0; n < s.op->maxSS; ++n) {
    rxMemAssign(fixed, prev, y.begin(), y.begin() + s.ns);
    esSSLagInfTo(q, y.data(), e, s.ii);
    double d = esSSLagTDiff(y.data(), prev.data(), s.ns);
    if (d < 1e-14 || (n > 4 && d >= last)) break;
    last = d;
  }
  esSSLagInfTo(q, y.data(), e, c);
}

// P(c) (ns) from the converged trough ytr, and dlag; false when the lag column needs nothing
static inline bool esSSLagInfP(esSSLagInf &q, double *ytr, double c, std::vector<double> &P,
                               std::vector<double> &dLag) {
  esSSLagT &s = q.s;
  rx_solving_options_ind *ind = s.ind;
  int idx = ind->idx, ixds = ind->ixds;
  ind->idx = q.bi;  // alag() reads the start record
  bool on = esSSLagTDLag(s, ytr, dLag) && esSSLagTReadsT(s, ytr);
  ind->idx = idx;
  if (!on) return false;
  int ns = s.ns, neq0 = s.neq[0];
  double e = 1e-4 * (s.ii > 1.0 ? s.ii : 1.0), ssTime = ind->ssTime;
  std::vector<double> y0, yP, yM, ir, run;
  rxMemAssign(fixed, ir, s.InfusionRate, s.InfusionRate + neq0);
  if (q.running != NULL) run = q.running->rates;
  rxMemAssign(fixed, y0, ytr, ytr + neq0);
  esSSLagInfAt(q, e, y0, c, yP);
  std::copy(ir.begin(), ir.end(), s.InfusionRate);
  if (q.running != NULL) q.running->rates = run;
  esSSLagInfAt(q, -e, y0, c, yM);
  std::copy(ir.begin(), ir.end(), s.InfusionRate);
  if (q.running != NULL) q.running->rates = run;
  ind->idx = idx;
  ind->ixds = ixds;
  ind->ssTime = ssTime;
  *s.istate = 1;
  rxMemAssign(fixed, P, ns, 0.0);
  for (int k = 0; k < ns; ++k) P[k] = (yP[k] - yM[k]) / (2.0 * e);
  return true;
}

// P(c) when the record (converged, ok) is delayed into the cycle away from the phase switch at clock kink
static inline bool esSSLagInfBegin(esSSLagInf &q, bool ok, double lagExtra, double kink, double *ytr, double c,
                                   std::vector<double> &P, std::vector<double> &dLag) {
  rx_solving_options *op = q.s.op;  // isSameTimeOp() reads op
  return ok && _esOn() && lagExtra > 0 && !isSameTimeOp(c, kink) && esSSLagInfP(q, ytr, c, P, dLag);
}

// After the advance to clock c (yp, the rates as there): yp += dlag * (-f(X(c), c) - P(c))
static inline void esSSLagInfAdd(esSSLagInf &q, double c, const std::vector<double> &P,
                                 const std::vector<double> &dLag, double *yp) {
  esSSLagT &s = q.s;
  std::vector<double> C;
  rxMemAssign(fixed, C, s.ns, 0.0);
  if (!esSSLagTRhs(s, c, yp, C.data())) return;
  for (int k = 0; k < s.ns; ++k) C[k] = -C[k] - P[k];
  esSSLagTAdd(s, dLag, C.data(), yp);
}

void handleSS(int *neq,
              int *BadDose,
              double *InfusionRate,
              double *dose,
              double *yp,
              double xout, double xp, int id,
              int *i, int nx,
              int *istate,
              rx_solving_options *op,
              rx_solving_options_ind *ind,
              t_update_inis u_inis,
              void *ctx) {
  ssAdvanceScope ssAdvanceOn(ind, yp, neq[0], istate);
  rx_solve *rx = &rx_global;
  _ssComp.clear();
  _ssInfComp.clear(); _ssInfLeadNetZero = false;
  // reset adjoint ss handoffs
  _adjSSinfKind = 0; _adjSS2 = 0; _adjSSbolusIi = 0.0; _adjSSbolusLag = -1.0; _adjSSdo2 = 0; _adjSSinfLag = -1.0;
  _adjSSinfModeled = 0; _adjSSinfAmt = 0.0; _adjSSinfAmtRaw = 0.0; _adjSSinfOver = 0; _adjSSinfOverNow = 0;
  _adjSSinfFixed = 0;
  int j;
  int doSS2=0;
  int doSSinf=0;
  int maxSS = op->maxSS;
  int minSS = op->minSS;
  int isSsLag = ind->wh0 == EVID0_SS20 || ind->wh0 == EVID0_SS0;
  // ss = 3 (NONMEM): ss = 1 whose search starts from the current state rather
  // than the initial conditions (rxode2#1728)
  bool ss3 = _rxIsSs3Evid(getEvid(ind, ind->ix[*i]));
  bool skipDosingEvent = false, isRateDose = false;
  bool isModeled = ind->whI == EVIDF_MODEL_DUR_ON ||
    ind->whI == EVIDF_MODEL_RATE_ON;
  bool isFixedDur = ind->whI == EVIDF_INF_DUR;
  int adjustEvidBolusLag = 0;
  // the modeled duration's stop record follows its start in idose (with an ss
  // lag the start follows the ss record); read it by dose index, not record
  // index (#1602)
  int offIxds = isSsLag ? ind->ixds + 1 : ind->ixds;
  if (isModeled &&
      ind->whI == EVIDF_MODEL_DUR_ON &&
      offIxds < ind->ndoses &&
      getDoseNumber(ind, offIxds) == 0.0 && !_esZeroWin(getDoseNumber(ind, offIxds))
      ) {
    // This is a modeled duration dose with duration = 0 (not one with f() = 0).
    // Handle like a bolus dose.
    isModeled = false;
    ind->whI = EVIDF_NORMAL;
    adjustEvidBolusLag = EVIDF_MODEL_DUR_ON*10000;
  }
  double curIi = ind->ixds == 0 ? 0.0 : getIiNumber(ind, ind->ixds-1);
  if (((ind->wh0 == EVID0_SS2  || isSsLag ||
        ind->wh0 == EVID0_SS) &&
       curIi > 0) || ind->wh0 == EVID0_SSINF) {
    ssRecCovScope ssRecCov(ind, neq[1], *i);
    int oldIdx = ind->idx, oldIxds = ind->ixds;
    int ignoreDoses[4];
    ignoreDoses[0] = ignoreDoses[1] = ignoreDoses[2] = ignoreDoses[3] = -1;
    int nIgnoredDoses = 0;
    if (isSsLag) {
      maxSS--; minSS--;
    }
    ind->doSS=1;
    // forward eventSens: a new ss dose disarms the previous ones' pending stops,
    // except that ss = 2 keeps them (as it keeps the stops themselves)
    if (_esOn()) {
      _esSSClear((ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20) && !rx->ss2cancelAllPending);
    }
    ind->ixds--; // This dose stays in place; Reverse dose
    if (ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20){
      doSS2=1; _adjSSdo2 = 1;
    } else if (ind->wh0 == EVID0_SSINF) {
      doSSinf=1;
    }
    double dur = 0, dur2=0, rateOn=0.0, rateOff = 0.0;
    int infBixds =0, infBixds2=0, infEixds = 0, infFixds = 0,
      infSixds = 0,
      ei=0, wh, cmt, wh100, whI, wh0, oldI,
      bi = *i, fi = *i;
    ssAppliedScope ssApplied(ind, op, infBixds2, infEixds, curIi, dur, rateOn);
    if (doSSinf) {
    } else if (ind->whI == EVIDF_INF_RATE || ind->whI == EVIDF_INF_DUR) {
      if (getDose(ind, ind->idose[ind->ixds]) < 0) return;
      oldI = ind->whI;
      isRateDose=true;
      infBixds = infBixds2 = infFixds = ind->ixds;
      // Find the next fixed length infusion that is turned off.
      if (isSsLag) {
        ignoreDoses[nIgnoredDoses++] = infBixds;
        int bEvid = getEvid(ind, ind->idose[infBixds2]);
        double bIi = getIiNumber(ind, infBixds2);
        double bDose = getDoseNumber(ind,ind->ixds);
        getWh(bEvid, &wh, &cmt, &wh100, &whI, &wh0);
        // This structure is
        // TIME  EVID AMT II
        //    0 10209  10 24
        //    0 10208 -10 24
        //    0 10201  10  0
        // ...
        //   10 10201 -10  0
        //
        // or with ss=2
        //
        // TIME  EVID AMT II
        //    0 10219  10 24 (note the 19 flag)
        //    0 10208 -10 24
        //    0 10201  10  0
        // ...
        //   10 10201 -10  0
        int evid8 = bEvid - _rxRawFlg(bEvid) + EVID0_INFRM;
        int evid1 = bEvid - _rxRawFlg(bEvid) + EVID0_REGULAR;
        // this record's own INFRM and start among co-timed twins (#2619)
        int ssIxds = infBixds2;
        int e8 = ssLagFindCompanion(ind, ssIxds, true, [&](int j) {
          return getEvid(ind, ind->idose[j]) == evid8 &&
            getDoseNumber(ind, j) == -bDose && getIiNumber(ind, j) == bIi;
        });
        if (e8 != -1) ignoreDoses[nIgnoredDoses++] = e8;
        infBixds2 = ssLagFindCompanion(ind, ssIxds, false, [&](int j) {
          return getEvid(ind, ind->idose[j]) == evid1 &&
            getDoseNumber(ind, j) == bDose && getIiNumber(ind, j) == 0.0;
        });
        if (infBixds2 == -1) {
          infBixds = infEixds = -1;
        } else {
          ignoreDoses[nIgnoredDoses++] = infBixds2;
        }
        if (infEixds != -1) {
          handleInfusionGetEndOfInfusionIndex(infBixds2,
                                              &infEixds, rx, op, ind);
        }
        if (infEixds == -1 || infBixds2 == -1) {
          ind->wrongSSDur=1;
          // // Bad Solve => NA
          badSolveExit(*i);
          return;
        } else {
          ignoreDoses[nIgnoredDoses++] = infEixds;
          double f = ssInfRates(ind, infBixds2, infEixds, yp, &rateOn, &rateOff);
          // REprintf("get dur isSsLag: %d\n", isSsLag);
          dur = getAllTimes(ind, ind->idose[infEixds]);// -
          // REprintf("\ttime infEixds: %f %d\n", dur, infEixds);
          dur -= getAllTimes(ind, ind->idose[infBixds2]);
          // REprintf("\ttime infBixds: %f %d\n", getAllTimes(ind, ind->idose[infBixds2]), infBixds2);
          dur *= f;
          // REprintf("\tdur: %f\n", dur);
          dur2 = curIi - dur;
          // REprintf("\tdur2: %f\n", dur2);
          infSixds = infBixds;
        }
       } else {
        // This is the infusion structure:
        // TIME  EVID AMT II
        //    0 10201  10  0
        // ...
        //   10 10201 -10  0
        infBixds=infBixds2=infEixds=infFixds=ind->ixds;
        ignoreDoses[nIgnoredDoses++] = infBixds;
        handleInfusionGetEndOfInfusionIndex(infBixds, &infEixds, rx, op, ind);
        if (infEixds == -1) {
          ind->wrongSSDur=1;
          // // Bad Solve => NA
          badSolveExit(*i);
          return;
        } else {
          ignoreDoses[nIgnoredDoses++] = infEixds;
          double f = ssInfRates(ind, infBixds2, infEixds, yp, &rateOn, &rateOff);
          // REprintf("get dur2\n");
          dur = getAllTimes(ind, ind->idose[infEixds]);// -
          // REprintf("\ttime infEixds: %f\n", dur);
          dur -= getAllTimes(ind, ind->idose[ind->ixds]);
          dur *= f;
          // REprintf("\tdur: %f\n", dur);
          dur2 =  curIi - dur;
          infSixds = infBixds;
          // REprintf("\tdur2: %f\n", dur2);
        }
      }
    } else if (isModeled) {
      isRateDose=true;
      // These are typically right next to another.
      infBixds=infBixds2=infEixds=infFixds=ind->ixds;
      if (isSsLag) {
        // The structure of this modeled rate with a lag item is:
        //
        // SS=1
        // TIME  EVID AMT II
        //    0 90209 100 24
        //    0 90201 100  0
        //    0 70201 100  0
        //
        // OR
        //
        // SS=2
        // TIME  EVID AMT II
        //    0 90219 100 24
        //    0 90201 100  0
        //    0 70201 100  0

        // The structure of this modeled duration item is:
        //
        // SS=1
        // TIME  EVID AMT II
        //    0 80209 100 24
        //    0 80201 100  0
        //    0 60201 100  0
        //
        // OR
        //
        // SS=2
        // TIME  EVID AMT II
        //    0 80219 100 24
        //    0 80201 100  0
        //    0 60201 100  0
        ignoreDoses[nIgnoredDoses++] = infBixds;
        int bEvid = getEvid(ind, ind->idose[infBixds]);
        double bDose = getDoseNumber(ind,ind->ixds);
        int evid1 = bEvid - _rxRawFlg(bEvid) + EVID0_REGULAR;
        int evidOff = bEvid - _rxRawFlg(bEvid) + EVID0_REGULAR - 2*10000;
        // this record's own start among co-timed twins (#2619)
        int ssIxds = infBixds;
        infEixds = -1;
        int curRec = ssLagFindCompanion(ind, ssIxds, false, [&](int j) {
          return getEvid(ind, ind->idose[j]) == evid1 &&
            getDoseNumber(ind, j) == bDose && getIiNumber(ind, j) == 0.0;
        });
        if (curRec == -1) {
          infBixds = infBixds2 = -1;
        } else {
          infBixds = infBixds2 = curRec;
          ignoreDoses[nIgnoredDoses++] = infBixds;
          // its stop is the record right after it, which stores the
          // calculated infusion rate (in amt) and duration (in time)
          int sWh, sCmt, sWh100, sWhI, sWh0;
          getWh(evid1, &sWh, &sCmt, &sWh100, &sWhI, &sWh0);
          int e = getModeledInfusionStop(ind, ind->idose[curRec], sCmt, sWhI);
          if (e >= 0 && e < ind->ndoses &&
              getEvid(ind, ind->idose[e]) == evidOff &&
              copysign(1.0, getDoseNumber(ind, e)) < 0.0 && getIiNumber(ind, e) == 0.0) {
            infEixds = e;
            ignoreDoses[nIgnoredDoses++] = infEixds;
          }
        }
        if (infEixds == -1) {
          ind->wrongSSDur=1;
          // // Bad Solve => NA
          badSolveExit(*i);
          return;
        } else {
          // These use the getTime_() to grab calculated duration
          // REprintf("getDur3\n");
          dur = getTime_(ind->idose[infEixds], ind);// -
          dur -= getTime_(ind->idose[infBixds],ind);
          // REprintf("\tdur: %f\n", dur);
          dur2 = curIi - dur;
          // REprintf("\tdur2: %f\n", dur2);
          // Search from index 0: companion SS records (e.g. evid 90201) sort
          // BEFORE the SS trigger (e.g. evid 90209) at the same time, so a
          // forward search starting at *i never finds them.
          bi = 0;
          while (bi < ind->n_all_times && ind->ix[bi] != ind->idose[infBixds]) {
            bi++;
          }
          if (bi >= ind->n_all_times) {
            ind->wrongSSDur = 1;
            badSolveExit(*i);
            ind->doSS = 0;
            updateExtraDoseGlobals(ind);
            ind->ixds = oldIxds;
            ind->idx = oldIdx;
            return;
          }
          infSixds = infBixds;
        }
      } else {
        // SS=1
        // TIME  EVID AMT II
        //    0 90210 100 24
        //    0 70201 100  0
        //
        // OR
        //
        // SS=2
        // TIME  EVID AMT II
        //    0 90201 100 24
        //    0 70201 100  0

        // The structure of this modeled duration item is:
        //
        // SS=1
        // TIME  EVID AMT II
        //    0 80201 100 24
        //    0 60201 100  0
        //
        // OR
        //
        // SS=2
        // TIME  EVID AMT II
        //    0 80201 100 24
        //    0 60201 100  0
        infFixds = infBixds = infBixds2 = ind->ixds;
        infEixds = infBixds+1;
        ignoreDoses[nIgnoredDoses++] = infBixds;
        ignoreDoses[nIgnoredDoses++] = infEixds;
        // (the stop's time is that of the start with its lag)
        dur = getAllTimes(ind, ind->idose[infEixds]) - ind->timeThread[ind->idose[infBixds]];
        dur2 = curIi - dur;
        infSixds = infBixds;
      }
      if (dur > curIi) {
        infSixds = infFixds;
      }
      rateOn = -getDose(ind, ind->idose[infEixds]);
      rateOff = -rateOn;
    }
    std::vector<double> ssRateY; // the state a constant modeled rate() is read at
    if (ind->wh0 == EVID0_SSINF) {
      infEixds=infBixds=infBixds2 = ind->ixds;
      if (ind->whI == EVIDF_INF_RATE) {
        rateOn = getDose(ind, ind->idose[infBixds]);
        rateOff = -getDose(ind, ind->idose[infEixds]);
      } else if (isModeled) {
        // its sensitivities read this state too, before the reset below
        if (_esOn()) {
          rxMemAssign(fixed, ssRateY, yp, yp + neq[0]);
          // alag() moves the time rate() reads the state at (#2779)
          if (_rxEsNParam > 0 && ind->cmt < _rxEsNState && _esDense(neq[0])) {
            _esOnYTotal(id, xout, getAllTimes(ind, ind->idose[ind->ixds]), ssRateY.data(),
                        ind->InfusionRate, ind->cmt, neq[0], ind);
          }
        }
        rateOn =getRate(ind, ind->id, ind->cmt, 0.0,
                        getAllTimes(ind, ind->idose[ind->ixds]), yp);
        rateOff = -rateOn;
      } else {
        // shouldn't ever get here modeled duration would have to be
        // infinite for this to occur... but I don't think that is
        // supported yet
        ssInfDurRates(ind, infBixds2, infEixds, yp, &rateOn, &rateOff);
      }
    } else if (ind->whI == EVIDF_INF_RATE ||
               ind->whI == EVIDF_INF_DUR ||
               isModeled) {
      // Search from index 0: the end-of-infusion record (e.g. evid 70201)
      // sorts BEFORE the SS trigger at the same time, so searching from *i
      // forward never finds it.
      ei = 0;
      while(ei < ind->n_all_times && ind->ix[ei] != ind->idose[infEixds]) {
        ei++;
      }
      if (ei >= ind->n_all_times || ind->ix[ei] != ind->idose[infEixds]){
        /* (Rf_errorcall)(R_NilValue, "Cannot figure out infusion end time."); */
        if (!(ind->err & rxErrRate02)){
          ind->err += rxErrRate02;
          /* (Rf_errorcall)(R_NilValue, "Rate is zero/negative"); */
        }
        return;
      }
    }
    // REprintf("rateOn: %f rateOff: %f; dur: %f dur2: %f\n", rateOn, rateOff, dur, dur2);
    // the lagged part starts at the trigger record, which has no mate (its evid
    // differs from its stop's): its starts file their rate under the stop handled
    infDurOnKeyScope durKey(ind, isSsLag, ei);
    double startTimeD = 0.0;
    double curLagExtra = 0.0;
    int overIi = 0, regEvid = 0, extraEvid = 0;
    // the modeled infusion runs to its own stop record (ssModeledStopKept())
    bool keepStop = false;
    int extraN0 = ind->extraDoseN[0];   // the stops pushed below start here
    esSSLagScope esLagT(ind, extraN0);
    esSSLagShift lagShift(ind, neq, *i, xout, xp, isSsLag);
    if (isRateDose) {
      startTimeD = getTime_(ind->idose[infSixds], ind);
      // a fixed or modeled duration with f() = 0 still pushes infusion windows (rxode2#2355)
      bool zeroWin = rateOn == 0.0 &&
        (ind->whI == EVIDF_INF_DUR || (ind->whI == EVIDF_MODEL_DUR_ON && dur > 0.0));
      double evRate = zeroWin ? 1.0 : rateOn;
      regEvid = getEvidClassic(ind->cmt+1, evRate, evRate, 0.0, 0.0, 1, 0);
      extraEvid = regEvid - EVID0_REGULAR + EVID0_RATEADJ;
    } else {
      startTimeD = getTime_(ind->idose[ind->ixds], ind);
    }
    if (isSsLag) {
      // alag() is read at the dose record; a modeled start's own time already
      // carries the lag, so a modeled dose reads it at its unlagged trigger
      // record (infFixds), as a data rate or duration does (rxode2#2476)
      double lagT = isModeled ?
        (ind->fns ? ind->fns->gettime(ind->idose[infFixds], ind) : getTime(ind->idose[infFixds], ind)) :
        startTimeD;
      int wh0 = ind->wh0; ind->wh0=1;
      curLagExtra = getLag(ind, neq[1], ind->cmt, lagT, yp) - lagT;
      if (ind->idx >= 0) {
        lagTimed(ind, ind->ix[ind->idx], -1, yp);
        // its infusion starts and stops with it (a bolus has no start: its own record keeps the read that timed it)
        if (isRateDose) {
          lagTimed(ind, ssApplied.raw(ssApplied.start), ind->ix[ind->idx], NULL);
          lagTimed(ind, ssApplied.raw(ssApplied.stop), ind->ix[ind->idx], NULL);
        }
      }
      ind->wh0 = wh0;
      overIi = floor(curLagExtra/curIi);
      curLagExtra = curLagExtra - overIi*curIi;
      ssApplied.lag = curLagExtra + overIi*curIi;
      esLagT.arm(lagT);
      durKey.lag(curLagExtra + overIi*curIi, infBixds2, infEixds, yp, &rateOn, &rateOff);
    }
    // the infusion rates at the record (with its own infusion, already on), for the lag terms of an ss = 2 record
    // (esSS2LagFix())
    // rateOwn: the record's own part of them, as its start filed it
    double rateOwn = rateOn;
    std::vector<double> sensOwn;
    if (isFixedDur && !isSsLag && infEixds >= 0 && infEixds < ind->ndoses) {
      rxMemAssign(fixed, sensOwn, _infDurOnNs(), 0.0);
      if (!peekInfDurOn(ind, ind->idose[infEixds], &rateOwn, sensOwn.data())) sensOwn.clear();
    }
    std::vector<double> esRate0;
    if (doSS2 && _esOn()) rxMemAssign(fixed, esRate0, ind->InfusionRate, ind->InfusionRate + neq[0]);
    // First Reset
    cancelRunningInfusionStops(ind, rx, op, *i, neq[0], -1);
    dropInfDurOn(ind);
    if (!rx->ss2cancelAllPending && doSS2) {
      // the pending stops of running steady-state infusions are kept too
      for (j = neq[0]; j--;) cancelRunningExtraInfusionStops(ind, j, startTimeD);
    }
    for (j = neq[0]; j--;) {
      ind->InfusionRate[j] = 0;
      // ind->on[j] = 1; // nonmem doesn't reset on according to doc
    }
    // REprintf("reset & cancel pending doses\n");
    cancelInfusionsThatHaveStarted(ind, neq[1], startTimeD);
    if (!rx->ss2cancelAllPending && doSS2) {
    } else {
      cancelPendingDoses(ind, neq[1]);
      // and the lagged doses of earlier records still to arrive (#1588)
      cancelPendingPriorDoses(ind, rx, op, *i, neq[0]);
      // and the lagged starts of earlier infusions lasting ii (#2593)
      dropHistoryDoses(ind);
    }
    ind->cacheME=0;
    // The calculated variables keep the previous record's values: lag() of one
    // reads them at this record, in the solve as in the output.  The hidden
    // evid 9 record at time 0 is not in the output, so its values are dropped.
    ind->inLhs = 0;
    if (*i > 0 && getEvid(ind, ind->ix[*i - 1]) == 9) rxLhsIni(ind, op);
    double yDosed = ind->cmt < neq[0] ? yp[ind->cmt] : 0.0;
    // whether yp lacks a bolus's first dose: handle_evid() does not give a lagged
    // modeled start (its dur() is 0 here), and the reset below erases one
    bool giveFirst = isSsLag && adjustEvidBolusLag;
    if (!ss3) {
      if (op->ssReset && !doSS2) {
        // NONMEM ss = 1 starts from the initial conditions; the linCmt()
        // compartments solve their own steady state (rxControl(ssReset=))
        int nOde = (op->numLin > 0 && op->linOffset < neq[0]) ? op->linOffset : neq[0];
        std::copy(op->inits, op->inits + nOde, yp);
        // with its event-sensitivity jumps still to apply (preSolve())
        if (ind->esPendingJump != NULL) std::fill(ind->esPendingJump, ind->esPendingJump + nOde, 0.0);
        if (!isRateDose && ind->cmt < nOde) giveFirst = true;
      }
      ssInisRecord(ind, ind->ix[*i], neq, yp, op, doSS2, u_inis);
    }
    if (op->adjoint) adjSsStartSet(neq, yp, ss3, op->ssReset && !doSS2, u_inis, ind, op);
    // the state was reset, so the integrator restarts
    *istate = 1;
    int k;
    double xp2, xout2;
    int canBreak=0;
    xp2 = xp;
    // a window that depends on the state is not the one read above (rxode2#2638);
    // the discrete adjoint refuses such a model
    // a dur() of 0 was given as a bolus: its window is the start and stop at offIxds
    bool zeroDur = ssZeroDur(ind, ind->idose[ind->ixds], offIxds);
    int winB = zeroDur ? offIxds - 1 : infBixds, winE = zeroDur ? offIxds : infEixds;
    ssWindowWatch(ind, (isModeled || zeroDur) && !doSSinf && !op->adjoint &&
                  (rx->needSort & (!zeroDur && ind->whI == EVIDF_MODEL_RATE_ON ? needSortRate : needSortDur)) &&
                  ind->idose[winE] == ind->idose[winB] + 1 &&
                  !rxIiFOnly(getIi(ind, ind->idose[winB])),
                  ind->idose[winB], zeroDur ? 0.0 : dur, curIi);
    std::vector<double> yStart;
    if (_ssWin.on) rxMemAssign(fixed, yStart, yp, yp + neq[0]);
    // and an earlier event's sensitivity jump still to apply (preSolve())
    int hasPending = ind->esHasPending;
    double pendingTau = ind->esPendingTau;
    std::vector<double> pending;
    if (_ssWin.on && ind->esPendingJump != NULL) {
      rxMemAssign(fixed, pending, ind->esPendingJump, ind->esPendingJump + neq[0]);
    }
    bool keptDose = ind->cmt < neq[0] && yp[ind->cmt] == yDosed;
    double lagMv = curLagExtra > 0 ? curLagExtra : 0.0;
    // minSS/maxSS count the doses place() gives before the steady-state one
    int nAfterMv = overIi + (lagMv > 0 ? 1 : 0), minMv = max2(op->minSS - nAfterMv, 1);
    // the regimen dose by dose from the starting state
    auto restart = [&]() {
      std::copy(yStart.begin(), yStart.end(), yp);
      std::fill(InfusionRate, InfusionRate + neq[0], 0.0);
      ind->cacheME = 0;
      std::copy(pending.begin(), pending.end(), ind->esPendingJump);
      ind->esHasPending = hasPending;
      ind->esPendingTau = pendingTau;
      if (ind->delaySS) {  // and its delay() history (handleSSDelay())
        ind->delayHistN = 0;
        ind->delaySSClock = xp;
        ind->delayTOff = 0.0;
      }
    };
    auto solveCycles = [&](ssMovingInf &mv) {
      restart();
      // yp holds the first dose of an unlagged dur() of 0, unless the reset wiped it
      return mv.solve(minMv, max2(op->maxSS - nAfterMv, minMv),
                      zeroDur && !isSsLag && keptDose);
    };
    ssMovingInf mv = {neq, BadDose, InfusionRate, dose, yp, xout, xp, id, i, nx, istate, op, ind,
                      u_inis, ctx, winB, winE, zeroDur ? ssRawPos(ind, ind->idose[winB]) : bi,
                      zeroDur ? ssRawPos(ind, ind->idose[winE]) : ei, curIi, false};
    // whether the window moves in those cycles, for the solves that never start
    // the infusion (a constant rate, a bolus); leaves the starting state
    auto cyclesMove = [&]() {
      if (!_ssWin.on) return false;
      int err = ind->err, rc = ind->rc[0], ixds = ind->ixds, idx = ind->idx, wh = ind->wh,
        cmt0 = ind->cmt, wh100 = ind->wh100, whI0 = ind->whI, wh0 = ind->wh0;
      ssMovingInf pr = mv;
      pr.probe = true;
      solveCycles(pr);
      // a refused rate() or dur() is left for solveMoving() to report
      bool moved = ind->err != err || ssWindowMovedAt(ind, mv.bi, yp);
      restart();
      ind->err = err; ind->rc[0] = rc; ind->ixds = ixds; ind->idx = idx; ind->wh = wh;
      ind->cmt = cmt0; ind->wh100 = wh100; ind->whI = whI0; ind->wh0 = wh0;
      ind->ssTime = NA_REAL;
      *istate = 1;
      return moved;
    };
    // solves such a regimen and finishes the dose
    auto solveMoving = [&]() {
      if (zeroDur) {
        infFixds = ind->idose[winB] == ind->ix[*i] ? winB : winB - 1;
        infBixds = infBixds2 = winB;
        infEixds = winE;
        bi = mv.bi;
        nIgnoredDoses = 0;
        for (int d = infFixds; d <= winE; ++d) ignoreDoses[nIgnoredDoses++] = d;
        regEvid = getEvidClassic(ind->cmt+1, 1.0, 1.0, 0.0, 0.0, 1, 0);
        extraEvid = regEvid - EVID0_REGULAR + EVID0_RATEADJ;
      }
      // a lagged start's own record time carries its lag: the dose is at its trigger
      double t0 = isSsLag ?
        (ind->fns ? ind->fns->gettime(ind->idose[infFixds], ind) : getTime(ind->idose[infFixds], ind)) :
        startTimeD;
      bool ok = solveCycles(mv) &&
        mv.place(t0, lagMv, overIi, regEvid, extraEvid,
                 ssModeledStopKept(rx, ind, !isSsLag, infEixds, op), &keepStop, lagShift);
      ind->ssTime = NA_REAL;
      if (!ok) {
        badSolveExit(*i);
      } else {
        // alag() = 0: as for a window that does not move (#2610)
        if (isSsLag && lagMv == 0 && overIi == 0) ssDoseHistoryNow(ind, infBixds2, xout, neq[0]);
        *istate = 1;
        std::copy(yp, yp + neq[0], ind->solveLast);
        ind->idx = fi;
        ind->ixds = infFixds;
        for (int ii = 0; ii < nIgnoredDoses; ++ii) {
          if (keepStop && ignoreDoses[ii] == infEixds) continue;
          pushIgnoredDose(ignoreDoses[ii], ind);
        }
        armSSOffs(ind, id, infBixds, extraN0, mv.dur, t0, xout, yp,
                  _esOnY(ind, bi, yp, neq[0]));
        if (doSS2) {
          std::vector<double> ssAdd = ssSavedToAdd(yp, ind->solveSave, neq, xout, ind);
          ssAddSaved(ind, id, neq, xout, yp, ssAdd, esRate0.empty() ? NULL : esRate0.data(),
                     _ssWin.rate, sensOwn,
                     !isSsLag);  // the record's own rate in esRate0, no forcing filed
        }
      }
      ind->doSS = 0;
      ind->ixds = oldIxds; ind->idx = oldIdx;
      ssModeledStopReread(rx, ind, *i, yp, keepStop);
      updateExtraDoseGlobals(ind);
    };
    // a modeled rate() that f() = 0 gives no time is not a bolus either
    if ((_ssWin.on && isModeled && dur == 0) ||
        ((zeroDur || (!doSSinf && isSameTimeOp(curIi, dur))) && cyclesMove())) {
      solveMoving();
      return;
    }
    // an infusion lasting ii whose stop a parameter moves is solved with cycles
    const int fullIi = doSSinf ? 0 : ssFullIi(op, curIi, dur);
    bool movingStop = fullIi == 1 && ssFullIiStopMoves(ind);
    if (movingStop) {
      dur = curIi;
      dur2 = 0.0;
    }
    bool constRate = doSSinf || (isSameTimeOp(curIi, dur) && !movingStop), rateMoved = false;
    // a data duration equal to the interval is a constant rate: its sensitivity
    // forcing is on while it reaches steady state and its pushed stop removes it
    double esFullF = 0.0;
    esSSFullIiBuf esFullBuf;  // frees the row on every exit
    double *&esFulldF = esFullBuf.p;
    bool esFull = false;
    if (constRate) {
      double tF = ind->ssFOff != 0.0 ? startTimeD + ind->ssFOff : xout;
      bool readsF = isFixedDur && !doSSinf && !isSameTimeOp(dur, 0.0) && (rx->needSort & needSortF);
      std::vector<double> yPre;
      int notConverged = 0;
      if (readsF) {
        // one interval at the rate read now, the first cycle: a rate that moves
        // over it is solved with cycles, not first at a constant rate
        rxMemAssign(fixed, yPre, yp, yp + neq[0]);
        ssInfDurRead read0(ind, id, infBixds2, infEixds, tF, yp);
        // the reset above may have moved the state f() reads
        rateOn = read0.on;
        rateOff = read0.off;
        InfusionRate[ind->cmt] = rateOn;
        ind->on[ind->cmt] = 1;
        ind->ssTime = xp;
        solveWith1Pt(neq, BadDose, InfusionRate, dose, yp,
                     curIi, 0.0, id, i, nx, istate, op, ind, u_inis, ctx);
        ind->ssTime = NA_REAL;
        rateMoved = read0.zeroF() || ssInfDurRead(ind, id, infBixds2, infEixds, tF, yp) != read0;
        std::copy(yPre.begin(), yPre.end(), yp);
        InfusionRate[ind->cmt] = 0.0;
        *istate = 1;
      }
      if (!rateMoved) {
        esFull = !doSSinf && !isModeled && ind->whI == EVIDF_INF_DUR && !isSameTimeOp(dur, 0.0) &&
          _esOn() && _rxEsNParam > 0;
        if (esFull) {
          esFulldF = (double*) rxMemCalloc(fixed, (size_t)_rxEsNParam, sizeof(double));
          if (esFulldF == NULL) rxSolverFail(ind);
          esFull = esFulldF != NULL &&
            esSSFullIiForceOn(ind, id, ind->cmt, neq[0], tF, rateOn, yp, ind->InfusionRate, &esFullF, esFulldF);
          if (ind->err) {
            // higher orders refused or out of memory: stop the subject here, as handleSSinf8's solves do not
            badSolveExit(*i);
            ind->doSS = 0;
            updateExtraDoseGlobals(ind);
            ind->ixds = oldIxds;
            ind->idx = oldIdx;
            return;
          }
        }
        // a modeled rate() held constant (AMT = 0): its sensitivity forcing, at every
        // order, is on while the solve reaches steady state, as the rate itself is
        int ssModRate = doSSinf && ind->whI == EVIDF_MODEL_RATE_ON;
        double *ssRateYp = ssRateY.empty() ? yp : ssRateY.data();
        double ssRateT = doSSinf ? getAllTimes(ind, ind->idose[infBixds]) : 0.0;
        if (ssModRate) _esSSInfRate(id, ind->cmt, ssRateT, ssRateYp, ind->InfusionRate, neq[0], 1.0);
        _rxEsSSLag = 0;  // no cycles here, and the end of a continuous infusion moves with alag()
        handleSSinf8(neq,
                     BadDose,
                     InfusionRate,
                     dose,
                     yp,
                     &xout, xp, id,
                     i, nx,
                     istate,
                     op,
                     ind,
                     u_inis,
                     ctx,
                     rx,
                     &infBixds,
                     &bi,
                     &rateOn,
                     &xout2,
                     &xp2,
                     &canBreak,
                     &notConverged);
        // the constant infusion ends here: forcing off and, with alag(), the moved stop
        if (doSSinf) {
          _esSSInfStop(ind, id, ind->cmt, ssRateT, getTime_(ind->idose[infBixds], ind), yp,
                       ssRateYp, ind->InfusionRate, neq[0], ssModRate, rateOn);
        }
        if (readsF && ssInfDurRead(ind, id, infBixds2, infEixds, tF, yp) !=
            ssInfDurRead(ind, id, infBixds2, infEixds, tF, yPre.data())) {
          // f() moved only later: start over with cycles
          rateMoved = true;
          std::copy(yPre.begin(), yPre.end(), yp);
          std::fill(InfusionRate, InfusionRate + neq[0], 0.0);
          *istate = 1;
        } else if (notConverged) {
          ssNotConverged(0, 1, ind->rc[0]);
        }
      }
      if (rateMoved) {
        _rxEsSSLag = lagShift.armed;
        // solved as an infusion longer than ii
        xp2 = xp;
        dur = curIi;
        dur2 = 0.0;
        constRate = false;
      }
    }
    if (constRate) {
      ssApplied.full = isSameTimeOp(curIi, dur) * max2(fullIi, 1);
      if (isSameTimeOp(curIi, dur) && !isSameTimeOp(dur, 0.0)) {
        ind->InfusionRate[ind->cmt] = rateOn;
        // the last dose stops one interval after its lagged start; a modeled
        // dose's companion record already carries the lag (startTimeD may be
        // the unlagged trigger when dur rounds above curIi)
        double lagStart = isModeled ? getTime_(ind->idose[infBixds], ind) :
          startTimeD + overIi*curIi + curLagExtra;
        // a re-read modeled infusion runs to its own stop (rxode2#2629)
        keepStop = ssModeledStopKept(rx, ind, isModeled && !isSsLag && overIi == 0,
                                     infEixds, op);
        if (!keepStop) pushDosingEvent(lagStart + curIi, rateOff, extraEvid, ind);
        if (esFull) esSSFullIiArm(ind, id, infBixds, extraN0, dur, startTimeD, xout, yp, esFullF, esFulldF);
        for (int ii = 0; ii < nIgnoredDoses; ++ii) {
          if (keepStop && ignoreDoses[ii] == infEixds) continue;
          pushIgnoredDose(ignoreDoses[ii], ind);
        }
        // the lagged start runs on the rate set above, yet still arrives (#2593);
        // with alag() > ii the earlier intervals' starts are not doses here, as
        // the constant rate pushes none
        if (isSsLag && infBixds2 >= 0) pushHistoryDose(infBixds2, ind);
      } else {
        ind->InfusionRate[ind->cmt] = 0.0;
      }
      // REprintf("at ss: %f (inf: %f; rate: %f)\n", yp[ind->cmt],
      //          ind->InfusionRate[ind->cmt], rate);
      if (doSS2){
        // ss==2 superposition: yp (BEFORE the += solveSave) is the added regimen's
        // constant steady state Y_ss_new; publish it in _adjSS2peak so the rk4s
        // driver adds lambda^T dY_ss_new/dp (via -J^{-1} df/dp) at the ss2 event.
        if (op->adjoint) {
          _adjSS2 = 1; _adjSS2peak.assign(yp, yp + neq[0]);
          _adjSSinfKind = 2; _adjSSinfCmt = ind->cmt; _adjSSsearch.rate = rateOn;
          if (isModeled) adjSsModeledFull(ind, infBixds, xout, yp, dur, curIi, doSSinf, isSsLag);
        }
        // Add at the end
        std::vector<double> ssAdd = ssSavedToAdd(yp, ind->solveSave, neq, xout, ind);
        if (op->adjoint) _adjSS2add = ssAdd;
        // the added regimen is a constant steady state, f(x_ss) = 0: its lag terms are esSS2LagFix()'s too (#2440)
        ssAddSaved(ind, id, neq, xout, yp, ssAdd, esRate0.empty() ? NULL : esRate0.data(), rateOwn, sensOwn,
                   !isSsLag && !doSSinf);
        if (op->adjoint) {
          adjSs2AddLag(ind, id, ind->cmt, neq, xout, yp, esRate0, rateOwn, sensOwn, !isSsLag && !doSSinf);
        }
      }
      // Adjoint handoff: continuous / full-interval infusion reaches a CONSTANT
      // steady state (f(Y_ss)+R.e = 0), so dY_ss/dp = -J^{-1} df/dp (a linear
      // solve, no monodromy).  kind 2 tells the rk4s driver to take that path.
      if (op->adjoint && !doSS2) {
        _adjSSinfKind = 2; _adjSSinfCmt = ind->cmt; _adjSSsearch.rate = rateOn;
        // A MODELED rate/dur continuous ss needs dR/dp in the linear solve (not yet done); flag it so the driver
        // errors instead of returning silently-wrong sensitivities.  One exactly as long as ii is a period.
        if (isModeled) adjSsModeledFull(ind, infBixds, xout, yp, dur, curIi, doSSinf, isSsLag);
      }
      ind->doSS=0;
      ssModeledStopReread(rx, ind, *i, yp, keepStop);
      updateExtraDoseGlobals(ind);
      return;
    } else if (dur == 0) {
      // Bolus
      ssCompanionsFind(rx, ind, *i, curIi);
      // the reset state does not move with the record: the jumps of the dose given
      // again from it are -f(x+)
      ssFlagRestart(giveFirst, ss3, op, doSS2);
      handleSSbolus(neq,
                    BadDose,
                    InfusionRate,
                    dose,
                    yp,
                    &xout, xp, id,
                    i, nx,
                    istate,
                    op,
                    ind,
                    u_inis,
                    ctx,
                    rx,
                    &xout2,
                    &xp2,
                    &curIi,
                    &canBreak,
                    adjustEvidBolusLag,
                    giveFirst);
      // Adjoint handoff (liblsodaadj): a bolus ss window has period curIi and dose
      // Jacobian I; publish the period so the multistep driver re-records one
      // steady-state period's flow from the post-dose peak for the monodromy IC.
      if (op->adjoint) { _adjSSbolusIi = curIi; _adjSSbolusLag = isSsLag ? curLagExtra : -1.0; }
      esSSLagT esT = {neq, BadDose, i, istate, nx, id, getEvid(ind, ind->ix[*i]) - adjustEvidBolusLag,
                      adjustEvidBolusLag, 0, InfusionRate, dose, xout, curIi, op, ind, u_inis, ctx};
      esSSLagTFix(esT, !isSsLag && canBreak, yp);
      // the segments placing the lag after steady state use the ss dose record's covariates
      ind->ssTime = xp;
      if (isSsLag) {
        //advance the lag time on the steady-state cycle clock
        ind->idx=*i;
        xp2 = 0.0;
        xout2 = curIi - curLagExtra;
        // Use "real" xout for handle_evid functions.
        *istate=1;
        handle_evid(getEvid(ind, ind->ix[bi])-adjustEvidBolusLag, neq[0],
                    BadDose, InfusionRate, dose, yp,
                    xout, neq[1], ind);
        ssCompanionsDose(neq, BadDose, InfusionRate, dose, yp, xout, ind, adjustEvidBolusLag);
        // covariates stay at the dose time, as in the cycles
        ind->ssTime = xp;
        // yp is last solve or y0
        solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                      xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
        ind->ssTime = NA_REAL;
        lagShift.apply(yp, InfusionRate, curIi - curLagExtra);
        if (overIi > 0) {
          // lag > ii: the doses of the overIi earlier intervals arrive in this
          // one, as regular boluses (rateOn/regEvid are only set for infusions)
          int bolusEvid = getEvid(ind, ind->ix[bi]) - adjustEvidBolusLag;
          getWh(bolusEvid, &wh, &cmt, &wh100, &whI, &wh0);
          bolusEvid = bolusEvid - _rxRawFlg(bolusEvid) + EVID0_REGULAR;
          double bolusAmt = getDoseIndex(ind, bi);
          for (int cur = 0; cur < overIi; ++cur) {
            pushDosingEvent(startTimeD+curLagExtra+cur*curIi,
                            bolusAmt, bolusEvid, ind);
            for (size_t kc = 0; kc < _ssComp.size(); ++kc) {   // and the companions' (a tangent state's) boluses
              int rc = ind->ix[_ssComp[kc].pos], wc, cc, w100c, wIc, w0c;
              int ec = getEvid(ind, rc) - adjustEvidBolusLag;
              getWh(ec, &wc, &cc, &w100c, &wIc, &w0c);
              pushDosingEvent(startTimeD+curLagExtra+cur*curIi, getDose(ind, rc), ec - w0c + EVID0_REGULAR, ind);
            }
          }
        }
        for (k = neq[0]; k--;){
          ind->solveLast[k] = yp[k];
        }
        if (adjustEvidBolusLag != 0) {
          pushIgnoredDose(ind->ixds+1, ind);
        }
        ind->ixds--; // This dose stays in place
        // REprintf("ixds-- #3\n");
        xp2 = xout2;
      }
    } else {
      if (dur > curIi || rateMoved) {
        // in this case, the duration is greater than the inter-dose interval
        // number of doses before infusions turn off:
        int numDoseInf;
        double offTime, addTime;
        ssInfDurRunning running(isFixedDur, neq[0]);
        solveSSinfLargeDur(neq,
                           BadDose,
                           InfusionRate,
                           dose,
                           yp,
                           &xout, xp, id,
                           i, nx,
                           istate,
                           op,
                           ind,
                           u_inis,
                           ctx,
                           rx,
                           &xout2,
                           &xp2,
                           &infBixds,
                           &bi,
                           &infEixds,
                           &ei,
                           &curIi,
                           &dur,
                           &numDoseInf,
                           &offTime,
                           &addTime,
                           &canBreak,
                           (isSsLag && curLagExtra > 0) ? 1 + overIi : 0,
                           &running);
        if (ssWindowMovedAt(ind, bi, yp)) {
          solveMoving();
          return;
        }
        // Adjoint handoff: large-duration fixed-rate infusion (dur>=ii) reaches
        // a periodic steady state with numDoseInf overlapping infusions -- the
        // period effective rate is (numDoseInf+1)*R for offTime then numDoseInf*R
        // for addTime.  Fixed rate -> dR/dp==0, so the two-phase monodromy IC
        // term (kind 1) applies.
        if (op->adjoint && addTime > 0 && numDoseInf >= 1) {
          int _w, _c, _w100, _wI, _w0;
          getWh(getEvid(ind, ind->idose[infBixds]), &_w, &_c, &_w100, &_wI, &_w0);
          if (_wI == EVIDF_INF_RATE || _wI == EVIDF_INF_DUR) {
            // a fixed duration's rate is F-scaled
            double _rawR = getDose(ind, ind->idose[infBixds]), _R = _rawR;
            double _f = ssReadAmt(ind, ind->id, _c, 1.0, xout, yp);
            if (_wI == EVIDF_INF_DUR) _R *= _f;
            _adjSSinfKind = 1; _adjSSinfCmt = _c;
            _adjSSinfDur  = offTime; _adjSSinfRate  = (numDoseInf + 1) * _R;
            _adjSSinfDur2 = addTime; _adjSSinfRate2 = numDoseInf * _R;
            // dF weights: F scales each overlapping fixed-dur rate (numDoseInf + 1,
            // then numDoseInf of them), and moves the oldest fixed-rate infusion's
            // end, the phase switch, by dur/F
            _adjSSinfFixed = (_wI == EVIDF_INF_DUR) ? 2 : 1;
            _adjSSinfLag = isSsLag ? curLagExtra : -1.0;
          } else if (_wI == EVIDF_MODEL_RATE_ON || _wI == EVIDF_MODEL_DUR_ON) {
            // modeled rate()/dur() lasting longer than ii: numDoseInf + 1 infusions of rate R = F*amt/dur run for offTime, then
            // numDoseInf of them; each one's dR/dp forcing and its moving stop (the ON->OFF boundary) as for one shorter than ii
            adjSsModeledLong(ind, _c, _wI, getDose(ind, ind->idose[infBixds]), xout, yp, dur, offTime, addTime, numDoseInf, 0,
                             isSsLag);
          }
        }
        skipDosingEvent = true;
        // REprintf("Assign ind->ixds to %d (idx: %d) #1\n", indf->ixds, ind->idx);
        for (int cur = 0; cur < overIi; ++cur) {
          pushDosingEvent(startTimeD + offTime + cur*curIi + curLagExtra,
                          rateOff, extraEvid, ind);
          pushDosingEvent(startTimeD + (cur+1)*curIi + curLagExtra,
                          rateOn, extraEvid, ind);
        }
        for (int cur = 0; cur < numDoseInf+1; ++cur) {
          pushDosingEvent(startTimeD + offTime + (overIi+cur)*curIi + curLagExtra,
                          rateOff, extraEvid, ind);
        }
        // the segments placing the lag after steady state use the ss dose record's covariates
        ind->ssTime = xp;
        if (curLagExtra > 0) {
          // covariates stay at the dose time, as in the cycles
          ind->ssTime = startTimeD;
          double solveTo=curIi - curLagExtra;
          if (solveTo > offTime) {
            // infusion where the lag time does not cause the infusion
            // to occur during the inter-dose interval
            xp2 = 0.0; // the 0..ii cycle clock (#1585)
            xout2 = xp2+offTime;
            ind->idx=bi;
            ind->ixds = infBixds;
            // REprintf("Assign ind->ixds to %d (idx: %d) #2\n", ind->ixds, ind->idx);
            running.startPre(InfusionRate);
            handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                        BadDose, InfusionRate, dose, yp,
                        xout, neq[1], ind);
            ssInfDurLargeStarted(ind, running, infEixds, extraN0, &rateOn, &rateOff);
            // yp is last solve or y0
            *istate=1;
            // yp is last solve or y0
            solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                          xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
            xp2 = xout2;
            // Turn off Infusion, and solve to infusion stop time
            xout2 = xp2 + solveTo - offTime;
            ind->ixds = infEixds;
            ind->idx=ei;
            // REprintf("Assign ind->ixds to %d (idx: %d) #3\n", ind->ixds, ind->idx);
            handle_evid(getEvid(ind, ind->idose[infEixds]), neq[0],
                        BadDose, InfusionRate, dose, yp,
                        xout+dur, neq[1], ind);
            running.stopPost(InfusionRate);
            *istate=1;
            solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                          xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
            pushDosingEvent(startTimeD+curLagExtra,
                            rateOn, extraEvid, ind);
          } else {
            // infusion where the lag time occurs during the inter-dose interval split
            xp2 = 0.0; // the 0..ii cycle clock (#1585)
            xout2 = xp2 + solveTo;
            ind->idx=bi;
            ind->ixds = infBixds;
            // REprintf("Assign ind->ixds to %d (idx: %d) #4\n", ind->ixds, ind->idx);

            running.startPre(InfusionRate);
            handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                        BadDose, InfusionRate, dose, yp,
                        xout, neq[1], ind);
            ssInfDurLargeStarted(ind, running, infEixds, extraN0, &rateOn, &rateOff);
            // yp is last solve or y0
            *istate=1;
            // yp is last solve or y0
            solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                          xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
            pushDosingEvent(startTimeD+offTime-solveTo,
                            rateOff, extraEvid, ind);
            pushDosingEvent(startTimeD+curLagExtra,
                            rateOn, extraEvid, ind);
          }
          lagShift.apply(yp, InfusionRate, curIi - curLagExtra);
          ind->ssTime = NA_REAL;
        } else {
          // infusion without a lag time.
          *istate=1;
          ind->idx = bi;
          ind->ixds = infBixds;
          // REprintf("Assign ind->ixds to %d (idx: %d) #5\n", ind->ixds, ind->idx);
          lagShift.apply(yp, InfusionRate, curIi);
          running.startPre(InfusionRate);
          handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0], BadDose, InfusionRate, dose, yp,
                      xout, neq[1], ind);
          ssInfDurLargeStarted(ind, running, infEixds, extraN0, &rateOn, &rateOff);
          // alag() = 0: as for an infusion shorter than ii (#2610)
          if (isSsLag && overIi == 0) ssDoseHistoryNow(ind, infBixds2, xout, neq[0]);
        }
        // REprintf("Assign ind->ixds to %d (idx: %d) #5a\n", ind->ixds, ind->idx);
        // yp is last solve or y0
        *istate=1;
        for (int ii = 0; ii < nIgnoredDoses; ++ii) {
          pushIgnoredDose(ignoreDoses[ii], ind);
        }
      } else if (ind->err) {
        badSolveExit(*i);
      } else {
        // Infusion
        dur2 = curIi-dur;
        // (the group is per record: a record that forms none must not replay an earlier record's)
        if (isModeled && !isSsLag && _rxEsActive != 1) {
          ssInfCompFind(ind, infFixds, curIi);
        } else {
          _ssInfComp.clear();
          _ssInfLeadNetZero = false;
        }
        if (isModeled && isSsLag) {
          // adjust start time for modeled w/ssLag
          startTimeD = (ind->fns ? ind->fns->gettime(ind->idose[infFixds],ind) : getTime(ind->idose[infFixds],ind));
        }
        solveSSinf(neq,
                   BadDose,
                   InfusionRate,
                   dose,
                   yp,
                   &xout, xp, id,
                   i, nx,
                   istate,
                   op,
                   ind,
                   u_inis,
                   ctx,
                   rx,
                   &xout2,
                   &xp2,
                   &infBixds,
                   &bi,
                   &infEixds,
                   &ei,
                   &curIi,
                   &dur,
                   &dur2,
                   &canBreak,
                   (curLagExtra > 0 ? 1 : 0) + overIi,
                   isFixedDur);
        if (ssWindowMovedAt(ind, bi, yp)) {
          solveMoving();
          return;
        }
        ssModeledRatesReread(ind, isModeled, infBixds2, &rateOn, &rateOff);
        ssInfCompRatesReread(ind);
        // Adjoint handoff: a fixed-rate (whI == EVIDF_INF_RATE) infusion with a
        // single on/off window per period (dur < ii, this solveSSinf branch)
        // has dR/dp == 0, so the rk4s driver can record its steady-state period
        // for the monodromy IC term.  rate = getDose of the ON dose.
        if (op->adjoint && dur > 0 && dur2 >= 0) {
          int _w, _c, _w100, _wI, _w0;
          getWh(getEvid(ind, ind->idose[infBixds]), &_w, &_c, &_w100, &_wI, &_w0);
          if (_wI == EVIDF_INF_RATE || _wI == EVIDF_INF_DUR) {
            // a fixed duration's rate is F-scaled; a fixed rate's duration is
            double _rawR = getDose(ind, ind->idose[infBixds]);
            double _f = ssReadAmt(ind, ind->id, _c, 1.0, xout, yp);
            _adjSSinfKind = 1; _adjSSinfCmt = _c;
            _adjSSinfDur = dur; _adjSSinfDur2 = dur2;
            _adjSSinfRate = (_wI == EVIDF_INF_DUR) ? _f * _rawR : _rawR;
            _adjSSinfRate2 = 0.0;                 // OFF phase (dur<ii)
            _adjSSinfFixed = (_wI == EVIDF_INF_DUR) ? 2 : 1;
            _adjSSinfLag = isSsLag ? curLagExtra : -1.0;
          } else if (_wI == EVIDF_MODEL_RATE_ON || _wI == EVIDF_MODEL_DUR_ON) {
            // modeled rate()/dur(): the effective ON rate is R = F*amt/D (the
            // bioavailability-adjusted amount, matching the non-ss dual's getAmt);
            // the moving boundary D(p) is handled by the B augmentation.
            double _amtRaw = getDose(ind, ind->idose[infBixds]);
            double _amt = ssReadAmt(ind, ind->id, _c, _amtRaw, xout, yp);
            _adjSSinfKind = 1; _adjSSinfCmt = _c;
            _adjSSinfDur = dur; _adjSSinfDur2 = dur2;
            _adjSSinfRate = (dur > 0.0) ? _amt / dur : 0.0;
            _adjSSinfRate2 = 0.0;
            _adjSSinfModeled = (_wI == EVIDF_MODEL_DUR_ON) ? 2 : 1;
            _adjSSinfLag = isSsLag ? curLagExtra : -1.0;
            _adjSSinfAmt = _amt; _adjSSinfAmtRaw = _amtRaw;
          }
        }
        *istate=1;
        // REprintf("Assign ind->ixds to %d (idx: %d) #6\n", ind->ixds, ind->idx);
        for (k = neq[0]; k--;){
          ind->solveLast[k] = yp[k];
        }
        xp2 = xout2;
        // the segments placing the lag after steady state use the ss dose record's covariates
        ind->ssTime = xp;
        bool doNoLag = false;
        if (isSsLag) {
          // the lag tail starts the next 0..ii cycle (#1585) with the
          // covariates at the dose time, as in the cycles
          xp2 = 0.0;
          ind->ssTime = startTimeD;
          double totTime = dur + dur2 - curLagExtra;
          if (curLagExtra > 0) {
            if (isSameTimeOp(curLagExtra+dur, curIi)) {
              // REprintf("isSameTimeOp(curLagExtra:%f+dur:%f, curIi:%f)\n",
              //          curLagExtra, dur, curIi);
              ind->idx  = bi;
              ind->ixds = infBixds;
              handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                          BadDose, InfusionRate, dose, yp,
                          xout, neq[1], ind);
              // the post-steady-state start re-read its rate (rxode2#2636)
              ssModeledRatesReread(ind, isModeled, infBixds, &rateOn, &rateOff);
              ssInfDurRatesReread(ind, isFixedDur, infEixds, &rateOn, &rateOff);
              xp2   = 0.0; // the 0..ii cycle clock (#1585)
              xout2 = dur;
              // yp is last solve or y0
              *istate=1;
              // yp is last solve or y0
              solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                            xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
              ind->idx=ei;
              ind->ixds = infEixds;
              handle_evid(getEvid(ind, ind->idose[infEixds]), neq[0],
                          BadDose, InfusionRate, dose, yp,
                          xout, neq[1], ind);
              ind->idx=ei;
              ind->ixds = infEixds;
              for (int cur = 0; cur < (overIi+1); ++cur) {
                pushDosingEvent(startTimeD+curLagExtra+cur*curIi,
                                rateOn, regEvid, ind);
                pushDosingEvent(startTimeD+curLagExtra+dur+cur*curIi,
                                rateOff, regEvid, ind);
              }
              ind->idx=fi;
              ind->ixds = infFixds;
            } else if (curLagExtra > dur2) {
              // REprintf("(curLagExtra: %f > dur2: %f)\n",
              //          curLagExtra, dur2);
              // dosing time occurs during the infusion
              double solveExtra=dur+dur2-curLagExtra;
              ind->idx=bi;
              ind->ixds = infBixds;
              handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                          BadDose, InfusionRate, dose, yp,
                          xout, neq[1], ind);
              // the post-steady-state start re-read its rate (rxode2#2636)
              ssModeledRatesReread(ind, isModeled, infBixds, &rateOn, &rateOff);
              ssInfDurRatesReread(ind, isFixedDur, infEixds, &rateOn, &rateOff);
              xp2   = 0.0; // the 0..ii cycle clock (#1585)
              xout2 = solveExtra;
              // yp is last solve or y0
              *istate=1;
              // yp is last solve or y0
              solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                            xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);

              for (int cur = 0; cur < (overIi+1); ++cur) {
                pushDosingEvent(startTimeD+dur-solveExtra+cur*curIi,
                                rateOff, (cur == 0) ? extraEvid : regEvid, ind);
                pushDosingEvent(startTimeD+dur+dur2-solveExtra+cur*curIi,
                                rateOn, regEvid, ind);
              }
              pushDosingEvent(startTimeD+dur-solveExtra+(overIi+1)*curIi,
                              rateOff, overIi == 0 ? extraEvid : regEvid, ind);
              ind->idx=fi;
              ind->ixds = infFixds;
            } else {
              if (xp2 + dur < totTime) {
                xout2 = xp2 + dur;
              } else {
                xout2 = totTime;
              }
              ind->idx=bi;
              ind->ixds = infBixds;
              handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                          BadDose, InfusionRate, dose, yp,
                          xout, neq[1], ind);
              // the post-steady-state start re-read its rate (rxode2#2636)
              ssModeledRatesReread(ind, isModeled, infBixds, &rateOn, &rateOff);
              ssInfDurRatesReread(ind, isFixedDur, infEixds, &rateOn, &rateOff);
              // yp is last solve or y0
              *istate=1;
              // yp is last solve or y0
              solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                            xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
              if (!isSameTimeOp(totTime, xout2)) {
                // don't give the infusion off dose
                xp2 = xout2;
                // Turn off Infusion, solve (dur-ii)
                xout2 = totTime;
                ind->ixds = infEixds;
                ind->idx = ei;
                handle_evid(getEvid(ind, ind->idose[infEixds]), neq[0],
                            BadDose, InfusionRate, dose, yp,
                            xout+dur, neq[1], ind);
                // yp is last solve or y0
                *istate=1;
                solveSSCycle(neq, BadDose, InfusionRate, dose, yp,
                              xout2, xp2, id, i, nx, istate, op, ind, u_inis, ctx);
              }
              for (int cur = 0; cur < (overIi+1); ++cur) {
                pushDosingEvent(startTimeD+curLagExtra+cur*curIi,
                                rateOn, regEvid, ind);
                pushDosingEvent(startTimeD+curLagExtra+dur+cur*curIi,
                                rateOff, regEvid, ind);
              }
            }
          } else {
            doNoLag = true;
          }
          lagShift.apply(yp, InfusionRate, curIi - curLagExtra);
          ind->ssTime = NA_REAL;
        } else {
          doNoLag = true;
        }
        if (doNoLag) {
          lagShift.apply(yp, InfusionRate, curIi - curLagExtra);  // before the dose given at the record
          // a modeled infusion re-read at each data record (rxode2#1586) ends
          // at its own stop record, which the re-read moves, as when it is not
          // steady state (rxode2#2629)
          keepStop = ssModeledStopKept(rx, ind, isModeled && !isSsLag && overIi == 0,
                                       infEixds, op);
          ind->idx=bi;
          ind->ixds=infBixds;
          handle_evid(getEvid(ind, ind->idose[infBixds]), neq[0],
                      BadDose, InfusionRate, dose, yp,
                      xout, neq[1], ind);
          ssInfDurRatesReread(ind, isFixedDur, infEixds, &rateOn, &rateOff);
          ssInfCompApply(true, neq, BadDose, InfusionRate, dose, yp, xout, ind);
          // alag() = 0: the record's own start arrives now, yet it is ignored
          // when reached; with a lag of overIi*ii it is an earlier interval's (#2610)
          if (isSsLag && overIi == 0) ssDoseHistoryNow(ind, infBixds2, xout, neq[0]);
          // the stops remove the rates these starts re-read (rxode2#2636)
          ssModeledRatesReread(ind, isModeled, infBixds, &rateOn, &rateOff);
          ssInfCompRatesReread(ind);
          // Forward eventSens fix: this modeled ON set up the sensitivity forcing,
          // but the re-expressed fixed-rate OFF below (extraEvid) will not remove
          // it or apply the moving-boundary jump.  Arm the marker so handle_evid
          // runs the MODEL_DUR_OFF sens logic at that off (modeled dur only).
          if (!keepStop) {
            ssInfPushStop(startTimeD+dur, rateOff, ind->cmt, _ssInfLeadNetZero, extraEvid, ind);
          }
          for (size_t kc = 0; kc < _ssInfComp.size(); ++kc) {   // and the other members' stops
            const ssInfCompRec &m = _ssInfComp[kc];
            int ev1 = getEvidClassic(m.cmt+1, -m.rateOff, -m.rateOff, 0.0, 0.0, 1, 0) - EVID0_REGULAR + EVID0_RATEADJ;
            ssInfPushStop(startTimeD+dur, m.rateOff, m.cmt, m.netZero, ev1, ind);
          }
          // lag == overIi*ii: the infusion above is the earliest arriving dose;
          // the later ones, the record's own last, start overIi*ii after it
          for (int cur = 1; cur <= overIi; ++cur) {
            pushDosingEvent(startTimeD+cur*curIi,
                            rateOn, regEvid, ind);
            pushDosingEvent(startTimeD+dur+cur*curIi,
                            rateOff, regEvid, ind);
          }
        }
        *istate=1;
        for (k = neq[0]; k--;){
          ind->solveLast[k] = yp[k];
        }
        xp2 = xout2;
        ind->idx=fi;
        ind->ixds = infFixds;
        for (int ii = 0; ii < nIgnoredDoses; ++ii) {
          if (keepStop && ignoreDoses[ii] == infEixds) continue;
          pushIgnoredDose(ignoreDoses[ii], ind);
        }
        for (size_t kc = 0; kc < _ssInfComp.size(); ++kc) {
          pushIgnoredDose(_ssInfComp[kc].ixds, ind);
          pushIgnoredDose(_ssInfComp[kc].offIxds, ind);
        }
      }
    }
    ind->ssTime = NA_REAL;
    if (isRateDose && !doSSinf) {
      armSSOffs(ind, id, infBixds, extraN0, dur, startTimeD, xout, yp,
                _esOnY(ind, bi, yp, neq[0]));
    }
    lagShift.apply(yp, InfusionRate, curIi);  // (an unlagged bolus; no-op after the others)
    const int ss2Cmt = ind->cmt;
    double esOwn = 0.0;
    if (doSS2){
      // Publish the new-regimen steady state Y_ss_new (yp before adding back the
      // saved pre-ss2 state) for the adjoint superposition term.
      if (op->adjoint) { _adjSS2 = 1; _adjSS2peak.assign(yp, yp + neq[0]); }
      // Add at the end
      std::vector<double> ssAdd = ssSavedToAdd(yp, ind->solveSave, neq, xout, ind);
      if (op->adjoint) _adjSS2add = ssAdd;
      // a duration longer than ii has several of its regimen's infusions running at the record, the record's own
      // being one of them (#2440)
      esOwn = (skipDosingEvent || isFixedDur) ? rateOwn : ind->InfusionRate[ind->cmt];
      ssAddSaved(ind, id, neq, xout, yp, ssAdd, esRate0.empty() ? NULL : esRate0.data(), esOwn, sensOwn,
                 !isSsLag);
    }
    if (!doSSinf && !isSsLag && !skipDosingEvent){
      // REprintf("handleEvid %d %d %d\n", doSSinf, isSsLag, skipDosingEvent);
      handle_evid(getEvid(ind, ind->ix[*i]), neq[0],
                  BadDose, InfusionRate, dose, yp,
                  xout, neq[1], ind);
      ssCompanionsDose(neq, BadDose, InfusionRate, dose, yp, xout, ind, 0);
    }
    if (doSS2 && op->adjoint) adjSs2AddLag(ind, id, ss2Cmt, neq, xout, yp, esRate0, esOwn, sensOwn, !isSsLag);
    ssCompanionsIgnore(ind);
    // if (isRateDose) {
    //   REprintf("at %f\n", getAllTimes(ind, ind->idose[infFixds]));
    //   REprintf("\tinfFixds(idx:%d/ixds:%d): %d %f %f (ignored: %d)\n",
    //            ind->idose[infFixds], infFixds,
    //            getEvid(ind, ind->idose[infFixds]),
    //            getAllTimes(ind, ind->idose[infFixds]),
    //            getDose(ind, ind->idose[infFixds]),
    //            isIgnoredDose(ind, infFixds));
    //   REprintf("\tinfSixds(idx:%d/ixds:%d): %d %f %f (ignored: %d)\n",
    //            ind->idose[infSixds], infSixds,
    //            getEvid(ind, ind->idose[infSixds]),
    //            getAllTimes(ind, ind->idose[infSixds]),
    //            getDose(ind, ind->idose[infSixds]),
    //            isIgnoredDose(ind, infSixds));
    //   REprintf("\tinfBixds(idx:%d/ixds:%d): %d %f %f (ignored: %d)\n",
    //            ind->idose[infBixds], infBixds,
    //            getEvid(ind, ind->idose[infBixds]),
    //            getAllTimes(ind, infBixds),
    //            getDose(ind, ind->idose[infBixds]),
    //            isIgnoredDose(ind, infBixds));
    //   REprintf("\tinfBixds2(idx:%d/ixds:%d): %d %f %f (ignored: %d)\n",
    //            ind->idose[infBixds2], infBixds2,
    //            getEvid(ind, ind->idose[infBixds2]),
    //            getAllTimes(ind, ind->idose[infBixds2]),
    //            getDose(ind, ind->idose[infBixds2]),
    //            isIgnoredDose(ind, infBixds2));
    //   REprintf("\tinfEixds(idx:%d/ixds:%d): %d %f %f (ignored: %d)\n",
    //            ind->idose[infEixds], infEixds,
    //            getEvid(ind, ind->idose[infEixds]),
    //            getAllTimes(ind, ind->idose[infEixds]),
    //            getDose(ind, ind->idose[infEixds]),
    //            isIgnoredDose(ind, infEixds));
    // }
    ind->doSS=0;
    ind->ixds=oldIxds; ind->idx=oldIdx;
    ssModeledStopReread(rx, ind, *i, yp, keepStop);
  }
  updateExtraDoseGlobals(ind);
}

// tte() cumulative hazards only grow, so they take no part in a steady-state
// solve: their ssAtol is Inf (always converged) and they keep their value
void handleSSTte(int *neq,
                 int *BadDose,
                 double *InfusionRate,
                 double *dose,
                 double *yp,
                 double xout, double xp, int id,
                 int *i, int nx,
                 int *istate,
                 rx_solving_options *op,
                 rx_solving_options_ind *ind,
                 t_update_inis u_inis,
                 void *ctx) {
  int n = rxTteN();
  if (n > 0 && op->hasDelay && op->delayCol != NULL && rxDelayIsSSDose(ind)) {
    // a delayed cumulative hazard has no steady state to record (rxSolve()
    // refuses the data-table case; this catches pushed and classic-evid doses)
    for (int k = 1; k <= n; k++) {
      if (op->delayCol[rxTteHIdx(k)] < 0) continue;
      rxSolveWarnPush(ind->id, "a delay() of a tte() cumulative hazard cannot be used with steady-state doses");
      rxSolverFail(ind);
      return;
    }
  }
  std::vector<double> h(n);
  for (int k = 1; k <= n; k++) h[k - 1] = yp[rxTteHIdx(k)];
  handleSS(neq, BadDose, InfusionRate, dose, yp, xout, xp, id, i, nx,
           istate, op, ind, u_inis, ctx);
  for (int k = 1; k <= n; k++) yp[rxTteHIdx(k)] = h[k - 1];
  _esClockArm(ind->rx ? ind->rx : &rx_global, ind, neq[0] + op->extraCmt, xout, yp);
}

// Grow ind->solve if slot i (and optionally i+1) are beyond the current
// allocated capacity.  Safe to call between ODE steps -- no integrator holds
// a live pointer into ind->solve at those points.
static inline void _growSolveIfNeeded(rx_solving_options_ind *ind,
                                      rx_solving_options *op,
                                      int i, int need_next) {
  if (!ind->indOwnAlloc) return;
  int need = need_next ? i + 2 : i + 1;
  if (need > ind->solveAllocN) {
    int newN = need + EVID_EXTRA_SIZE;
    double *ns = (double*)realloc(ind->solve, (int64_t)op->neq * newN * sizeof(double));
    if (ns) {
      memset(ns + (int64_t)op->neq * ind->solveAllocN, 0,
             (int64_t)op->neq * (newN - ind->solveAllocN) * sizeof(double));
      ind->solve = ns;
      ind->solveAllocN = newN;
    }
    // On realloc failure ind->solve is unchanged and the access will be OOB,
    // but there is no good recovery path here.
  }
}

// Should the model body be run (and evid_() fired) at record i?
//
// Once per DISTINCT record time, at the FIRST record of that time.  "First of
// the time group" is what makes the rule self-limiting: an event the model
// pushes at the current time is inserted after record i, so it is never the
// first record of its time group and cannot re-trigger the same condition.
// Anchoring on record i-1 keeps this stateless -- reSortMainTimeline() only
// ever touches slots after the current record, so ix[i-1] is stable.
// The last record of the timeline does not fire: it starts no integration
// interval, which is also where the old dydt() firing point drew the line.
// Keeping that boundary keeps an unconditional evid_() self-limiting -- a push
// made at the final record could only ever extend the timeline, and the record
// it appends would push again, without bound.
static inline bool _rxFireEvid(rx_solving_options_ind *ind,
                               rx_solving_options *op, int i) {
  if (!op->indOwnAlloc) return false;
  if (i + 1 >= ind->n_all_times) return false;
  if (i == 0) return true;
  return !isSameTime(ind->timeThread[ind->ix[i]],
                     ind->timeThread[ind->ix[i-1]]);
}

// Per-record lhs store (rxLhsStoreSet()/rxLhsStoreGet(), slots 147-148): a
// copy of ind->lhs after updateSolve()'s calc_lhs(), so a caller reading the
// outputs after the solve need not run the model body again (#1713).
typedef struct {
  std::vector<double> v;
  int n;              // leading records stored in order; -1 after a gap
  unsigned int gen;   // the par_solve() that stored them
  int w;              // the row width of the solve that stored them (a peer model's own)
  int wMax;           // the widest row its buffer has held (the buffer never shrinks)
  int nall;           // the records the solve had when it began (the layout below)
  unsigned int differsGen; // the par_solve() in which a value read while solving was not the output's; 0 none
} rxLhsStoreInd;
static std::vector<rxLhsStoreInd> _rxLhsStore;
static t_calc_lhs _rxLhsStoreFn = NULL;
static rx_solve *_rxLhsStoreRx = NULL; // the solve the store belongs to
static int _rxLhsStoreNlhs = 0;
static unsigned int _rxLhsStoreGen = 1;
static bool _rxLhsStorePeer = false; // asked with on == 2

// Turns the store off; every new rxSolve() setup calls this
extern "C" void rxLhsStoreReset(void) {
  _rxLhsStoreFn = NULL;
  _rxLhsStoreRx = NULL;
  _rxLhsStoreNlhs = 0;
  _rxLhsStorePeer = false;
  std::vector<rxLhsStoreInd>().swap(_rxLhsStore);
}

// on != 0 stores every record's lhs row of the current solve's subjects from
// the next solve on; returns the row width (op->nlhs), 0 when off.  on == 2 returns
// minus the width and also keeps the rows of a peer model's solve (ind_solve_peer())
// and each record's transform values; a build without them answers with the positive
// width.  Any other on != 0 keeps the installed model's rows only.
extern "C" int rxLhsStoreSet(rx_solve *rx, int on) {
  rxLhsStoreReset();
  if (!on || rx == NULL || rx->op == NULL || calc_lhs_global == NULL ||
      rx->op->nlhs <= 0) return 0;
  int n = rx->nsub * rx->nsim;
  if (n <= 0) return 0;
  rxMemResize(lhsStore, _rxLhsStore, (size_t)n);
  for (int k = 0; k < n; ++k) {
    _rxLhsStore[k].n = -1;
    _rxLhsStore[k].gen = 0;
    _rxLhsStore[k].w = 0;
    _rxLhsStore[k].wMax = 0;
    _rxLhsStore[k].nall = 0;
    _rxLhsStore[k].differsGen = 0;
  }
  _rxLhsStoreNlhs = rx->op->nlhs;
  _rxLhsStoreFn = calc_lhs_global;
  _rxLhsStoreRx = rx;
  _rxLhsStorePeer = on == 2;
  return on == 2 ? -_rxLhsStoreNlhs : _rxLhsStoreNlhs;
}

// The row width while the store is on, 0 when off (its memory estimate)
extern "C" int rxLhsStoreNlhs(void) { return _rxLhsStoreFn == NULL ? 0 : _rxLhsStoreNlhs; }

// The doubles the store keeps per record (the widest row stored so far, plus the 4
// transform values when asked with 2) and the bytes of its per-subject header
extern "C" int rxLhsStoreRecordDoubles(void) {
  int w = rxLhsStoreNlhs();
  if (w == 0 || !_rxLhsStorePeer) return w;
  for (size_t k = 0; k < _rxLhsStore.size(); ++k) {
    if (_rxLhsStore[k].wMax > w) w = _rxLhsStore[k].wMax;
  }
  return w + 4;
}
extern "C" int rxLhsStoreIndBytes(void) { return (int)sizeof(rxLhsStoreInd); }

// The stored rows of subject solveid (row j at j*nlhs), or NULL unless the
// last par_solve() or ind_solve() of it stored all its records.  Asked with 2,
// *nlhs is the width of the model that stored them, and after the n rows come
// n groups of 4 doubles, record j's rx_yj_, rx_lambda_, rx_hi_ and rx_low_ (the
// transform values a model's calc_lhs leaves in the individual).
extern "C" const double *rxLhsStoreGet(rx_solve *rx, int solveid, int *nlhs) {
  if (nlhs != NULL) *nlhs = _rxLhsStoreNlhs;
  if (_rxLhsStoreFn == NULL || rx != _rxLhsStoreRx || solveid < 0 ||
      (size_t)solveid >= _rxLhsStore.size()) return NULL;
  rxLhsStoreInd &s = _rxLhsStore[(size_t)solveid];
  if (nlhs != NULL && _rxLhsStorePeer) *nlhs = s.w;
  rx_solving_options_ind *ind = &(rx->subjects[solveid]);
  if (s.differsGen == _rxLhsStoreGen || s.gen != _rxLhsStoreGen || s.n <= 0 || s.n != ind->n_all_times) return NULL;
  return s.v.data();
}

// A subject solved again on its own: its rows count only once it re-stores
// them, even when the solve stops before the first record
static inline void rxLhsStoreDrop(unsigned int cid) {
  if (_rxLhsStoreFn == NULL || (size_t)cid >= _rxLhsStore.size()) return;
  _rxLhsStore[cid].n = -1;
  _rxLhsStore[cid].differsGen = 0;
}

// Something calc_lhs() reads has, for this subject, another value while solving than
// in the output pass: its rows are not the outputs
extern "C" void rxLhsStoreDiffers(int cSub) {
  if (_rxLhsStoreFn != NULL && (size_t)cSub < _rxLhsStore.size()) _rxLhsStore[cSub].differsGen = _rxLhsStoreGen;
}

// Record i's row when the store was asked with 2: the rows of all nall records,
// then their transform values
static inline void rxLhsStorePeerCopy(rx_solving_options_ind *ind, rxLhsStoreInd &s,
                                      int i, size_t w) {
  size_t nall = (size_t)s.nall;
  if (s.v.size() < nall * (w + 4)) rxMemResize(lhsStore, s.v, nall * (w + 4));
  std::copy(ind->lhs, ind->lhs + w, s.v.begin() + (size_t)i * w);
  double *x = s.v.data() + nall * w + (size_t)i * 4;
  x[0] = ind->yj;
  x[1] = ind->lambda;
  x[2] = ind->logitHi;
  x[3] = ind->logitLow;
}

// Record i's row of the installed model
static inline void rxLhsStoreCopy(rx_solving_options_ind *ind, rxLhsStoreInd &s,
                                  int i, size_t w) {
  size_t need = (size_t)(i + 1) * w;
  if (s.v.size() < need) {
    size_t want = (size_t)ind->n_all_times * w;
    rxMemResize(lhsStore, s.v, want > need ? want : need);
  }
  std::copy(ind->lhs, ind->lhs + w, s.v.begin() + (size_t)i * w);
}

// The width of the row just computed; 0 when it does not belong in the store
static inline size_t rxLhsStoreRowWidth(void) {
  if (calc_lhs_global != _rxLhsStoreFn) return 0; // another installed model
  if (rxCalcLhsSwap == NULL) {
    // a peer that is the installed model but not of the width the solve was set up with
    if (_rxLhsStorePeer && rxPeerStoreNlhs > 0 && rxPeerStoreNlhs != _rxLhsStoreNlhs) return 0;
    return (size_t)_rxLhsStoreNlhs;
  }
  return _rxLhsStorePeer ? (size_t)rxPeerStoreNlhs : 0; // a peer's output function
}

static inline void rxLhsStoreRow(rx_solving_options_ind *ind, int solveid, int i) {
  if (solveid < 0 || (size_t)solveid >= _rxLhsStore.size()) return;
  rxLhsStoreInd &s = _rxLhsStore[(size_t)solveid];
  size_t w = rxLhsStoreRowWidth();
  if (w == 0) {
    s.n = -1; // another model's solve: the stored rows are no longer its last
    return;
  }
  if (i == 0) {
    s.n = 0;
    s.gen = _rxLhsStoreGen;
    s.w = (int)w;
    if (s.w > s.wMax) s.wMax = s.w;
    s.nall = ind->n_all_times;
  }
  // a record skipped (or stored by another solve) leaves the subject unread
  // (as do records pushed under 2: that layout is fixed at the first record)
  if (s.gen != _rxLhsStoreGen || s.n < 0 || i > s.n ||
      (_rxLhsStorePeer && s.nall != ind->n_all_times)) {
    s.n = -1;
    return;
  }
  if (_rxLhsStorePeer) rxLhsStorePeerCopy(ind, s, i, w);
  else rxLhsStoreCopy(ind, s, i, w);
  if (i == s.n) s.n++;
}

// updateSolve()'s calc_lhs() for a solve that can fire evid_() pushes
static inline void
updateSolveFire(rx_solving_options_ind *ind, rx_solving_options *op, int *neq,
                double &xout, int &i) {
  // Clear any sort-start stranded by an earlier call that did not return
  // normally (an R-level error inside a user function can longjmp out of
  // calc_lhs).  Safe to do unconditionally here: a push only ever happens
  // inside the calc_lhs() below, which this function sets the value for.
  _rxEvidSortStart = -1;
  // This calc_lhs() is the single firing point for evid_() (bolus(), infuse(),
  // replace(), multiply(), reset(), ...) on EVERY method.  It runs at the
  // record's own time with the record's own events already applied, and pushes
  // land in the slot right after it -- so the pushed event is applied before
  // the solver advances, exactly as the same event written in the data would
  // be.  The old ODE-only path fired from dydt() at the start of the next
  // integration interval, which inserted the event only after the solver had
  // already integrated past it.
  bool _mtimeRequeued = (_rxEvidRequeueId == ind->id && _rxEvidRequeueIdx == i);
  _rxEvidRequeueId = -1;
  _rxEvidRequeueIdx = -1;
  bool _fire = _rxFireEvid(ind, op, i) && !_mtimeRequeued;
  if (_fire) {
    _rxEvidSortStart = i + 1;
    ind->_atEventTime = 1;
  }
  // draws made here are the ones the output pass shows for this record
  rxDrawKeySet(ind, ind->ix[i], RX_DRAW_LHS);
  calc_lhs(neq[1], xout, getSolve(i), ind->lhs);
  rxDrawKeyClear(ind);
  if (_fire) _rxEvidSortStart = -1;
}

static inline void
updateSolve(rx_solving_options_ind *ind, rx_solving_options *op, int *neq,
            double &xout,
            int &i, int &nx) {
  (void)nx; // the timeline can grow below, so ind->n_all_times is the authority
  _growSolveIfNeeded(ind, op, i, 0);
  if (rxOneRowAsPrev(ind, i)) {
    // evaluated at the record before, which fired its evid_() too
  } else if (!op->indOwnAlloc || !rxModelEvidPush) {
    // No evid_() can fire: the individual has no own arrays (_rxFireEvid(),
    // _rxPushDose()) or the model has no push statement (flags["evid_"]; with
    // indOwnAlloc = TRUE, rxSolve()'s default, the arrays are owned either
    // way).  So updateSolveFire()'s push state is not read.  It is
    // thread-local storage, which costs a __tls_get_addr() per record (see
    // _rxTidRaw() in rxData.cpp).
    // An armed linCmt() costate sweep reads the outputs itself after the solve: nothing uses these.
    if (!rxLcAdjActive() || _rxLhsStoreFn != NULL) calc_lhs(neq[1], xout, getSolve(i), ind->lhs);
  } else {
    updateSolveFire(ind, op, neq, xout, i);
  }
  if (_rxLhsStoreFn != NULL) rxLhsStoreRow(ind, neq[1], i);
  // Carry this record's state forward into the next slot.  Done AFTER calc_lhs
  // (which only reads getSolve(i) and writes ind->lhs) so that a slot the push
  // above just created is seeded too, rather than left with whatever the
  // reallocation happened to leave there.
  if (i + 1 != ind->n_all_times) {
    _growSolveIfNeeded(ind, op, i, 1);
    std::copy(getSolve(i), getSolve(i) + rxEffNeq(ind, op), getSolve(i+1));
  }
}


//================================================================================
// Inductive linearization routines
// The caller binds the model functions: `par_indLin` once before its parallel
// region, `ind_indLin` for the per-individual entry.  `assignFuns` reaches
// `R_GetCCallable` and writes the generated DLL's global function pointers, so
// it must not run per subject inside the loop -- no other `ind_*` driver does.
extern "C" void ind_indLin0(rx_solve *rx, rx_solving_options *op, int solveid,
                            t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int i;
  int neq[2];
  neq[1] = solveid;
  /* double *yp = &yp0[neq[1]*neq[0]]; */
  int nx;
  rx_solving_options_ind *ind;
  double xout;
  int *rc;
  double *yp;
  int idid = 0;
  int localBadSolve = 0;
  ind = &(rx->subjects[neq[1]]);
  // Per-individual effective neq (rxEffNeq) needs ind in scope.
  neq[0] = rxEffNeq(ind, op);
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  nx = ind->n_all_times;
  rc= ind->rc;
  double xp = ind->all_times[0];
  ind->solvedIdx = 0;
  for (i=0; i<ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    xout = ind->timeThread[ind->ix[i]];
    _growSolveIfNeeded(ind, op, i, 1);
    yp = getSolve(i);
    // This is the SAME forward loop every other per-method driver runs (see
    // rkr4.cpp and the 98 other solver files); only the stepper differs.  It
    // used to be hand-written here and had drifted -- it never drained the
    // pending-dose queue at all, so a steady-state infusion never switched off
    // and anything else that arrives through that queue (doses pushed by the
    // model at run time, modeled rate/duration off records) was silently
    // ignored on this method alone.
    // No `&& !isSameTime(xout, xp)` on this guard.  rkr4.cpp and friends have
    // it, but liblsoda deliberately does not: a dose pushed at the CURRENT
    // record's own time leaves xout == xp, and the queue still has to be
    // drained or that dose is silently dropped.
    if (getEvid(ind, ind->ix[i]) != 3) {
      if (ind->err){
        *rc = -1000;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &idid, op, ind, u_inis, NULL)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            idid = indLin(solveid, op, ind, xp, yp, ind->extraDoseNewXout,
                          ind->InfusionRate, ind->on,
                          (ind->fns ? ind->fns->me : NULL),
                          (ind->fns ? ind->fns->indf : NULL));
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &idid, rc, &i, yp, NULL, 0, true, ind, op, rx);
            if (*rc < 0) localBadSolve = 1;
            xp = ind->extraDoseNewXout;
          }
          if (!localBadSolve) {
            rxApplyNextExtraDose(ind, neq, yp, xout);
            idid = 1;
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          idid = indLin(solveid, op, ind, xp, yp, xout, ind->InfusionRate, ind->on,
                        (ind->fns ? ind->fns->me : NULL), (ind->fns ? ind->fns->indf : NULL));
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &idid, rc, &i, yp, NULL, 0, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &idid, u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        handleSSTte(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                    xp, ind->id, &i, ind->n_all_times, &idid, op, ind, u_inis, NULL);
        idid = 1;
        xp = xout;
      }
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      // evid_() fires inside updateSolve(), shared by every method.
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      ind->slvr_counter[0]++; // doesn't need do be critical; one subject at a time.
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_indLin(rx_solve *rx,
                           int solveid, t_update_inis u_inis){
  // `ind_solve` reaches this, and an external driver (nlmixr2est's FOCEi) calls
  // that from its OWN thread team -- where `assignFuns()` would have every
  // thread hit `R_GetCCallable` and, on a miss, write the model's global
  // function pointers.  No other `ind_*` driver binds here at all; they rely on
  // the caller having done it during setup.  Keep the bind for the serial call
  // and skip it under a team.  `getRxThreadId() >= 0` is the external driver's
  // own signal, and is what `omp_in_parallel()` cannot see: rxode2's statically
  // linked libgomp does not know about another DLL's team.
  if (rxDydtLlsSwap != NULL) {
    // a PEER model (ind_solve() with the functions of a model that is not the installed one): indLin reads the
    // installed model's matrix-exponential functions and linearization descriptor, which are not the peer's, and
    // would return the installed model's solution (or none) as if it were the peer's.  Declined.
    rx_solving_options_ind *indP = &(rx->subjects[solveid]);
    indP->err |= rxErrIndLinCode;
    indP->rc[0] = -1;
    return;
  }
#ifdef _OPENMP
  if (getRxThreadId() < 0 && !omp_in_parallel()) assignFuns();
#else
  assignFuns();
#endif
  rx_solving_options *op = &op_global;
  ind_indLin0(rx, op, solveid, u_inis);
}


extern "C" void par_indLin(rx_solve *rx){
  assignFuns();
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  int curTick=0;
  int cur=0;
  // Breaking of of loop ideas came from http://www.thinkingparallel.com/2007/06/29/breaking-out-of-loops-in-openmp/
  // http://permalink.gmane.org/gmane.comp.lang.r.devel/27627
  // Use omp atomic read/write for thread-safe flag access across OpenMP threads
  int abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores) schedule(dynamic,1)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++){
    int localAbort;
#pragma omp atomic read
    localAbort = abort;
    if (localAbort == 0){
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      // `ind_indLin0` rather than the `ind_indLin` wrapper: the wrapper binds
      // the model functions, which `assignFuns()` above already did once for
      // the whole team.
      RX_PAR_SUBJECT(rx, op, _id, ind_indLin0(rx, op, _id, update_inis);)
      if (displayProgress){
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0) // only in master thread!
#endif
          {
            curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
            int localAbort2;
#pragma omp atomic read
            localAbort2 = abort;
            if (localAbort2 == 0){
              if (checkInterrupt()) {
                int newAbort = 1;
#pragma omp atomic write
                abort = newAbort;
              }
            }
          }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
    par_progress(cur, nsolve, curTick, cores, t0, 1);
  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
  }
  if (displayProgress) {
    int doIt = isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt == 0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                \r");
    }
  }
}




// ================================================================================
// liblsoda
// Discrete-adjoint (method="liblsodaadj") recording hooks, defined in the
// #included lsoda_adjoint.cpp; ind_liblsoda0 installs them on the ctx common
// block when recording is active for this thread.
extern "C" int  lsAdjIsActive(void);
extern "C" void *lsAdjUserPtr(void);
extern "C" void lsAdjSetActive(int a);
extern "C" void lsAdjPreEvent(double t, const double *y, int n, int rec);
extern "C" void lsAdjPostEvent(int raw, double *y);
extern "C" void lsAdjInitStep(struct lsoda_context_t *ctx);
extern "C" void lsAdjPushStep(struct lsoda_context_t *ctx);
extern "C" void lsAdjIter(struct lsoda_context_t *ctx, const double *y, int m);
extern "C" void lsAdjPrja(struct lsoda_context_t *ctx, const double *y);
extern "C" int  lsAdjProbeTo(struct lsoda_context_t *ctx, double *y, double *t, double tout);
extern "C" int intdy(struct lsoda_context_t *ctx, double t, int k, double *dky);
static void rxDelayHistPushNodes(rx_solving_options_ind *ind, rx_solving_options *op,
                                 double xold, double h, const double *const *s);
static inline double rxDelayStepCap(rx_solving_options_ind *ind);

// Record the step lsoda just accepted into the delay() history: a degree-7
// record from intdy() on 8 equispaced nodes of [tn - hu, tn].
static void lsDelayPushStep(struct lsoda_context_t *ctx) {
  int *neq = (int *)ctx->data;
  rx_solving_options *op = rx_global.op;
  rx_solving_options_ind *ind = &(rx_global.subjects[neq[1]]);
  if (!ind->delayHistOn) return;
  double tn = ctx->common->tn, hu = ctx->common->hu;
  std::vector<double> q((size_t)8 * rxEffNeq(ind, op), 0.0);
  size_t stride = q.size() / 8;
  const double *qp[8];
  for (int m = 0; m < 8; m++) {
    double *qm = &q[m * stride];
    intdy(ctx, m == 7 ? tn : tn - hu + hu * m / 7.0, 0, qm - 1);   // dky is 1-based
    qp[m] = qm;
  }
  rxDelayHistPushNodes(ind, op, tn - hu, hu, qp);
}

// The time a delay() solve may step to without passing an event: the next
// non-observation record from slot i on, or the next pending extra dose
// (queued when the dose that makes it is handled), but not before xout.
static inline double rxLsodaTcrit(rx_solving_options_ind *ind, int i, double xp,
                                  double xout) {
  double tc = ind->timeThread[ind->ix[ind->n_all_times - 1]];
  for (int j = i; j < ind->n_all_times; j++) {
    int raw = ind->ix[j];
    if (rxModelHistRec || !isPassObsEs(getEvid(ind, raw))) {
      tc = ind->timeThread[raw];
      break;
    }
  }
  for (int k = ind->idxExtra; k < ind->extraDoseN[0]; k++) {
    double te = getAllTimes(ind, -1 - ind->extraDoseTimeIdx[k]);
    if (te > xp && te < tc) tc = te;
  }
  return (tc > xout) ? tc : xout;
}

// lsoda() toward tout, stepping no further than tcrit (the next event), so
// the solver stops at it and a delay() history never runs past one.  For a
// delay() model, if a step fails on the history from before a delay
// breakpoint (a kink in the solution), restart there once.
static inline void rxLsodaTo(struct lsoda_context_t *ctx, double *yp, double *t,
                              double tout, double tcrit, rx_solving_options_ind *ind,
                              double hini, bool &jumped) {
  ctx->opt->itask = 4;
  ctx->opt->tcrit = tcrit;
  // Restarted at a covariate jump: the step lsoda picks from the tolerances is
  // too large there and the errors add up over many jumps.  It starts with a
  // small part of its last step instead: of the one before it was cut to end at
  // the jump, as a step cut short says nothing about the error.  Any other start
  // takes the requested hini (0: lsoda picks)
  ctx->opt->h0 = hini;
  const double last = max2(fabs(ctx->common->hu), ctx->common->hfree);
  if (jumped && ctx->state == 1 && last > 0.0) {
    ctx->opt->h0 = copysign(min2(0.03 * last, 0.5 * fabs(tout - *t)), tout - *t);
  }
  if (ctx->state == 1) ctx->common->hfree = 0.0;
  jumped = false;
  if (ctx->common->adjInit != NULL && lsAdjProbeTo(ctx, yp, t, tout)) return;
  lsoda(ctx, yp, t, tout);
  if (!ind->delayHistOn) return;
  if ((ctx->state == -4 || ctx->state == -5) && *t < tout) {
    if (ctx->error) {
      free(ctx->error);
      ctx->error = NULL;
    }
    ctx->state = 1;
    lsoda(ctx, yp, t, tout);
  }
}

// The stop time (tcrit, with itask 4) an lsoda-family solver integrates
// toward record i with: the first record from i on that is not a plain
// observation (evid 0, or the time-0 placeholder 9) -- a dose, an infusion
// edge, a reset, an mtime() or evid 2 record -- or the last record, or the
// first pending extra dose after xp when that comes earlier, and never before
// xout.  The solver then stops exactly at such an event instead of stepping
// past it and interpolating back; it still steps past plain observation
// records and interpolates them, as before.  The record scan is cached
// until the timeline changes.  When d/dt() reads lag()/diff()/... (which
// steps at every record) it stops at every record.
struct rxLsodaStop {
  int rec = -1, n = -1, pushed = -1;
  rxCovSteps cov;
  mutable bool jumped = false; // a covariate jump restarted the solver

  void restart(int *state) const {
    if (*state != 1) jumped = true;
    *state = 1;
  }

  // The first change after xp; a jump at xp restarts the solver
  size_t after(double xp, int *state) const {
    size_t j = std::lower_bound(cov.jumps.begin(), cov.jumps.end(), xp) - cov.jumps.begin();
    if (j > 0 && isSameTime(cov.jumps[j - 1], xp) && cov.how[j - 1] == 2) restart(state);
    if (j < cov.jumps.size() && isSameTime(cov.jumps[j], xp)) {
      if (cov.how[j] == 2) restart(state);
      ++j;
    }
    return j;
  }

  // Calls solve(to, tcrit) from xp to xout.  Such a solver reads the right-hand
  // side at its step ends only, so a change in between is stepped over: it stops
  // at each change, and restarts after a jump, as at a dose
  template <class Solve>
  void go(rx_solve *rx, rx_solving_options_ind *ind, const double &xp, double xout,
          double tcrit, int *state, Solve solve) {
    cov.update(rx, ind);
    const std::vector<double> &jumps = cov.jumps, &times = cov.times;
    if (jumps.empty()) {
      solve(xout, tcrit);
      return;
    }
    for (size_t j = after(xp, state);; ++j) {
      double tj = j < jumps.size() ? jumps[j] : R_PosInf;
      const bool before = tj < xout && !isSameTime(tj, xout);
      const double to = before ? tj : xout;
      const double stop = min2(tcrit, max2(tj, to));
      auto next = std::upper_bound(times.begin(), times.end(), xp);
      // the backward sweep of liblsodaadj reads by time, so its forward solve does
      if (rx->op->stiff < 200) {
        rxCovStretch(xp, stop, 0.5 * (xp + (next == times.end() ? stop : min2(*next, stop))));
      }
      solve(to, stop);
      if (!before || *state < 0) break;
      // a kink (linear, spline) only has to be stepped to; a jump restarts
      if (cov.how[j] == 2) restart(state);
    }
    rxCovStretch(0.0, 0.0, 0.0);
  }
  double at(rx_solving_options_ind *ind, int i, double xp, double xout, int *state) {
    // A record pushed since the last stop can lie before the time the solver has
    // already stepped to: lsoda refuses that tcrit, and what it computed past it
    // lacks the dose.  It starts again from here
    if (pushed >= 0 && pushed != ind->nPushedExtra) *state = 1;
    if (rxModelHistRec) return xout;
    if (rec < i || n != ind->n_all_times || pushed != ind->nPushedExtra) {
      n = ind->n_all_times;
      pushed = ind->nPushedExtra;
      rec = i;
      while (rec < n - 1) {
        int evid = getEvid(ind, ind->ix[rec]);
        if (evid != 0 && evid != 9) break;
        rec++;
      }
    }
    double ts = ind->timeThread[ind->ix[rec]];
    for (int e = ind->idxExtra; e < ind->extraDoseN[0]; e++) {
      double te = ind->extraDoseTime[ind->extraDoseTimeIdx[e]];
      if (te > xp && te < ts) ts = te;
    }
    return (ts < xout) ? xout : ts;
  }
  void reset() { rec = -1; cov.reset(); jumped = false; }
};

// A free event-slot record of tte() endpoint k at or after timeline slot i
static int rxTteFreeSlot(rx_solving_options_ind *ind, int i, int k) {
  for (int j = i; j < ind->n_all_times; j++) {
    int raw = ind->ix[j], kk;
    if (rxTteRoleAt(ind, raw, &kk) == RXTTE_FREE && kk == k) return raw;
  }
  return -1;
}

// The earliest tte() event in (xs, xout] with a free event slot; an endpoint
// out of slots is marked done.  Returns the slot, or -1 (no event) with
// *exhausted set when an endpoint ran out.
static int _rxTteNextEvent(rx_solving_options_ind *ind, int subj, int neq, int i,
                           double xs, const double *ys, double xout, const double *yout,
                           const rxTteInteg &integ, double *tStar, int *k,
                           double *yStar, int *exhausted) {
  *exhausted = 0;
  while (rxTteLocate(subj, neq, xs, ys, xout, yout, integ, tStar, k, yStar)) {
    int slot = rxTteFreeSlot(ind, i, *k);
    if (slot >= 0) return slot;
    // the other endpoints may still have an event in this interval
    rxSolveWarnPush(ind->id, "tte() endpoint %d ran out of event slots; later events were not simulated", *k);
    rxTteSetDone(subj, *k);
    *exhausted = 1;
  }
  return -1;
}

// An interval-censored event marks the first interval end at or after tStar
// (returned, or tStar when there is none) as holding an event
static double _rxTteMarkInterval(rx_solving_options_ind *ind, int i, int k, double tStar) {
  int best = -1;
  double bt = R_PosInf;
  for (int j = i; j < ind->n_all_times; j++) {
    int raw = ind->ix[j], kk;
    int role = rxTteRoleAt(ind, raw, &kk);
    if (kk != k || (role != RXTTE_INTERVAL && role != RXTTE_EVENT)) continue;
    double t = ind->timeThread[raw];
    if (t >= tStar && t < bt) {
      bt = t;
      best = raw;
    }
  }
  if (best < 0) return tStar;
  ind->dv[best] = rxTteDv(k, RXTTE_EVENT);
  return bt;
}

// Records past tKeep are no longer observed (all of them on dropout, else the
// endpoint's censoring/interval records): evid 9 keeps them in the timeline
// but out of the output
static void _rxTteStopObserving(rx_solving_options_ind *ind, int i, int k, double tKeep,
                                int dropout) {
  for (int j = i + 1; j < ind->n_all_times; j++) {
    int raw = ind->ix[j], kk;
    int ev = ind->evid[raw];
    if ((ev != 0 && ev != 2) || !(ind->timeThread[raw] > tKeep)) continue;
    int role = rxTteRoleAt(ind, raw, &kk);
    if (dropout || (kk == k && (role == RXTTE_CENSOR || role == RXTTE_INTERVAL))) {
      ind->evid[raw] = 9;
    }
  }
}

// tte() simulation: after the interval (xs, *xout] is solved, locate the
// earliest event in it.  The event takes a free event-slot record of its
// endpoint, which is re-timed to the event time and sorted into slot i; the
// state is rewound to the event time so the solver continues from there.
// Returns 0 when the integrator was not touched, 1 after a rewind, and 2 when
// the integrator was used without a rewind (both need an integrator restart).
static int _rxTteAfterInterval(rx_solve *rx, rx_solving_options *op,
                               rx_solving_options_ind *ind, int neq, int i,
                               double xs, const double *ys, double *xp,
                               double *xout, double *yp,
                               const rxTteInteg &integ) {
  int subj = (int)(ind - rx->subjects);
  double tStar = 0.0;
  int k = 0, exhausted = 0;
  std::vector<double> yStar(neq);
  int slot = _rxTteNextEvent(ind, subj, neq, i, xs, ys, *xout, yp, integ, &tStar, &k,
                             yStar.data(), &exhausted);
  if (slot < 0) {
    if (!exhausted) return 0;
    if (ind->delayHistOn) {
      // the root finding left the delay() history at the event time
      std::copy(ys, ys + neq, yp);
      integ(yp, xs, *xout);
    }
    return 2;
  }
  // last time of the endpoint's records that are still observed
  double tKeep = tStar;
  ind->all_times[slot] = tStar;
  ind->timeThread[slot] = tStar;
  if (rxTteIsInterval(k)) {
    ind->dv[slot] = rxTteDv(k, RXTTE_USED);
    ind->evid[slot] = 9;
    tKeep = _rxTteMarkInterval(ind, i, k, tStar);
  } else {
    ind->dv[slot] = rxTteDv(k, RXTTE_EVENT);
  }
  reSortMainTimeline(ind, i);
  std::copy(yStar.begin(), yStar.end(), yp);
  *xp = *xout = tStar;
  int full = rxTteRecord(subj, k, tStar, yStar[rxTteHIdx(k)]);
  int dropout = rxTteDropout(k);
  if (full || dropout) _rxTteStopObserving(ind, i, k, tKeep, dropout);
  if (dropout) {
    for (int kk = 1; kk <= rxTteN(); kk++) rxTteSetDone(subj, kk);
  }
  return 1;
}

// The tte() side of a per-subject record loop: start() saves the state at the
// start of each interval, after() locates events once it is solved (returning
// nonzero when the integrator must restart) and finish() drops unused slots.
// The same hook locates the crossTime()/crossValue() threshold crossings (nc),
// which only read the solution: they never rewind it.
struct rxTteHook {
  int n;
  int nc;
  int subj;
  double xs;
  std::vector<double> ys;
  rx_solving_options_ind *ind;
  int hist;
  int hit; // an event ended the record before its extra dose
  // f: the dydt() (or dydt_liblsoda()) of the model being solved
  rxTteHook(rx_solve *rx, rx_solving_options_ind *ind0, int neq, DL_FUNC f)
    : n(rxTteN()), nc(rxCrossN() > 0 && rxCrossBind(f, neq) ? rxCrossN() : 0),
      subj((int)(ind0 - rx->subjects)), xs(0.0),
      ys(n + nc > 0 ? neq : 0), ind(ind0), hist(0), hit(0) {
    if (n > 0) rxTteSubjectInit(ind, subj);
    if (nc > 0) rxCrossSubjectInit(subj);
  }
  void start(double xp, double *yp) {
    hit = 0;
    if (n + nc == 0) return;
    xs = xp;
    std::copy(yp, yp + ys.size(), ys.begin());
    hist = ind->delayHistN;
    if (nc > 0) {
      rxCrossStart(ind, subj, (int)ys.size(), xp, yp);
      rxCrossWatch(subj);
    }
  }
  // a re-integration from the interval start replaces the delay() history
  // recorded after it
  void rewindHistory() {
    if (ind->delayHistOn) ind->delayHistN = hist;
  }
  int after(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
            int i, double *xp, double *xout, double *yp,
            const rxTteInteg &integ) {
    int r = 0;
    if (nc > 0) rxCrossWatch(-1);
    if (n > 0) r = _rxTteAfterInterval(rx, op, ind, (int)ys.size(), i, xs, ys.data(),
                                       xp, xout, yp, integ);
    // crossings up to a tte() event, on the trajectory that is kept
    if (nc > 0 && rxCrossAfter(ind, subj, (int)ys.size(), xs, ys.data(), *xout, yp, integ) &&
        r == 0) r = 2;
    return r;
  }
  // before an extra dose at *xp: 1 when the dose is skipped, after a bad
  // solve or when an event ends the record there (the dose stays pending for
  // the next one)
  int skipDose(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
               int i, double *xp, double *xout, double *yp, const rxTteInteg &integ,
               int bad, int *restart) {
    if (bad) return 1;
    double end = *xp;
    int r = after(rx, op, ind, i, xp, &end, yp, integ);
    if (r) *restart = 1;
    if (r != 1) return 0;
    *xout = *xp;
    hit = 1;
    return 1;
  }
  // after the record is solved
  void afterRecord(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                   int i, double *xp, double *xout, double *yp, const rxTteInteg &integ,
                   int bad, int *restart) {
    if (!bad && !hit && after(rx, op, ind, i, xp, xout, yp, integ)) *restart = 1;
  }
  // after the last record (and its dose): xp/yp the state there
  void finish(rx_solving_options_ind *ind, double xp, double *yp) {
    if (nc > 0) rxCrossWatch(-1);
    if (nc > 0 && ind->n_all_times > 0) rxCrossEnd(ind, subj, (int)ys.size(), xp, yp);
    if (n > 0) rxTteSubjectFinish(ind);
  }
};

// Re-integration of (t0, t1] with liblsoda for the tte() root finding
static rxTteInteg rxTteLsodaInteg(struct lsoda_context_t *ctx, rx_solving_options *op,
                                  rx_solving_options_ind *ind, int *neq) {
  return [=](double *y, double t0, double t1) {
    if (isSameTime(t0, t1)) return;
    ctx->state = 1;
    double tt = t0;
    preSolve(op, ind, tt, t1, y);
    lsoda(ctx, y, &tt, t1);
    copyLinCmt(neq, ind, op, y);
  };
}

// lsoda_prepare(), or a refusal made on demand by the test hook (rxTestParFail).
// Binds the .rxode2ptrs() element "rxode2LinCmtSolveErr" by name, as
// rxode2lincmt does; TRUE when found.
typedef void (*rxTestSolveErr_t)(const char *msg);
static rxTestSolveErr_t rxTestSolveErrFn = NULL;
extern "C" SEXP _rxTestSolveErrHook(SEXP p) {
  rxTestSolveErrFn = NULL;
  SEXP nm = Rf_getAttrib(p, R_NamesSymbol);
  if (TYPEOF(p) == VECSXP && TYPEOF(nm) == STRSXP) {
    for (int i = (int)Rf_length(p) - 1; i >= 0; --i) {
      if (!strcmp(CHAR(STRING_ELT(nm, i)), "rxode2LinCmtSolveErr")) {
        SEXP e = VECTOR_ELT(p, i);
        if (TYPEOF(e) == EXTPTRSXP) rxTestSolveErrFn = (rxTestSolveErr_t)R_ExternalPtrAddrFn(e);
        break;
      }
    }
  }
  return Rf_ScalarLogical(rxTestSolveErrFn != NULL);
}
// A subject whose lsoda work memory could not be set up.
static inline void rxLsodaPrepareFailed(rx_solving_options_ind *ind, rx_solving_options *op) {
  rxParSubjectFailed(ind, op);
  rxParErrSet(RXPE_FREE, _("not enough memory for lsoda context"));
}
static inline int rxLsodaPrepare(struct lsoda_context_t *ctx, struct lsoda_opt_t *opt) {
  if (rxTestParFailMode == 2) throw std::bad_alloc();
  if (rxTestParFailMode == 3 && rxTestSolveErrFn != NULL) {
    rxTestSolveErrFn("linCmt test: not enough memory for the rate history");
  }
  if (rxTestParFailMode == 1) {
    opt->mxordn = -1; // check_opt() refuses it, as it would an invalid option
  }
  return lsoda_prepare(ctx, opt);
}
extern "C" void ind_liblsoda0(rx_solve *rx, rx_solving_options *op, struct lsoda_opt_t opt, int solveid,
                              t_dydt_liblsoda dydt_liblsoda, t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int i;
  int neq[2];
  // `solveid` is a subject id, not a position in rx->ordId -- the same
  // convention as ind_lsoda0() and ind_dop0().  ind_solve() is the
  // per-individual entry point for external drivers (nlmixr2est's FOCEi solves
  // one subject at a time through it) and they pass ids.  The loops that walk
  // positions map to an id before calling.
  neq[1] = solveid;
  /* double *yp = &yp0[neq[1]*neq[0]]; */
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  // Per-individual effective neq honors ind->neqOverride (rxEffNeq); under
  // a parallel inner-pred alternation in nlmixr2est this is the predNeq
  // for this thread's subject, while op->neq remains the full neq.
  neq[0] = rxEffNeq(ind, op);
  double xout;
  int *rc;
  double *yp;
  int neqOde = *neq - op->numLin - op->numLinSens - op->numLinCarry;
  int localBadSolve = 0;

  // -- LSODA context: use per-thread pool when available (avoids per-subject
  //    malloc/free of the large alloc_mem working-array block).
  bool _usingPool = (!__lsodaCtxPool.empty());
  lsoda_pool_t *_pool = _usingPool
    ? &__lsodaCtxPool[rx_get_thread((int)__lsodaCtxPool.size())]
    : NULL;
  struct lsoda_context_t *ctx;
  if (_usingPool) {
    ctx = &_pool->ctx;
  } else {
    ctx = lsoda_create_ctx();
    if (ctx == NULL) {
      rxParErrSet(RXPE_FREE, _("not enough memory for lsoda context"));
      return;
    }
  }
  ctx->function = (_lsoda_f)dydt_liblsoda;
  ctx->data = neq;
  ctx->neq = neqOde;
  ctx->state = 1;
  ctx->error = NULL;
  // tte(): the subject's own records, before iniSubject() sorts them
  if (rxTteN() > 0) rxTteSubjectRecords(ind, neq[1]);
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) {
    if (!_usingPool) free(ctx);
    return;
  }
  // x = ind->all_times;
  rc= ind->rc;
  double xp = ind->all_times[0];
  // Use per-individual tolerance arrays if available (assigned by
  // _setIndPointersByThread and scaled by iniSubject).
  if (ind->rtol2 != NULL && ind->atol2 != NULL) {
    opt.rtol = ind->rtol2;
    opt.atol = ind->atol2;
  }
  opt.hmax = rxIndHmax(ind);
  // rxControl(band=): miter 5 in the stiff method, for the installed model;
  // the discrete adjoint records the dense matrix, so it keeps miter 2
  opt.band = (dydt_liblsoda == ::dydt_liblsoda ||
              (rxDydtLlsSwap != NULL && dydt_liblsoda == rxDydtLlsSwap)) &&
    !lsAdjIsActive() &&
    rxBandFor(neqOde, &opt.bandMl, &opt.bandMu);
  if (_usingPool) {
    _pool->opt = opt; // copy opt into pool so ctx->opt stays valid across subjects
    if (_pool->allocated_neq != neqOde) {
      // neq changed (or first use): free old memory and re-prepare
      if (_pool->allocated_neq > 0 && ctx->common != NULL) {
        lsoda_free(ctx);
        ctx->common = NULL;
      }
      if (!rxLsodaPrepare(ctx, &_pool->opt)) {
        // the pool is freed after the loop (rxParErrRaise), not under the
        // other threads' feet; a non-zero allocated_neq has it freed then
        _pool->allocated_neq = neqOde;
        rxLsodaPrepareFailed(ind, op);
        return;
      }
      _pool->allocated_neq = neqOde;
    } else {
      // neq changed or reusing pool slot: free and re-prepare to guarantee
      // identical state to a first-subject solve (lsoda_reset is insufficient
      // because check_opt normalises mxordn/mxords on state=1 entry).
      // (common is NULL when the last prepare on this slot threw)
      if (ctx->common != NULL) lsoda_free(ctx);
      ctx->common = NULL;
      if (!rxLsodaPrepare(ctx, &_pool->opt)) {
        _pool->allocated_neq = neqOde;
        rxLsodaPrepareFailed(ind, op);
        return;
      }
      _pool->allocated_neq = neqOde;
      ctx->function = (_lsoda_f)dydt_liblsoda;
      ctx->data = neq;
      ctx->neq = neqOde;
      ctx->state = 1;
      ctx->error = NULL;
      ctx->opt = &_pool->opt;
    }
  } else {
    if (!rxLsodaPrepare(ctx, &opt)) {
      if (ctx->common != NULL) lsoda_free(ctx);
      free(ctx);
      rxLsodaPrepareFailed(ind, op);
      return;
    }
  }
  /* Record the rxode2 subject id on the LSODA context so intdy.c can
     attribute its warnings to the correct subject. Placed before `memory`
     in lsoda_common_t so lsoda_reset's memset doesn't clobber it on
     pooled-context reuse. */
  ctx->common->id = ind->id;
  // Discrete-adjoint recording (method="liblsodaadj"): install the per-step /
  // init hooks when the adjoint driver has flagged this thread active; set
  // unconditionally so a pooled ctx never carries a stale hook onto a following
  // non-adjoint subject.
  if (lsAdjIsActive()) {
    ctx->common->adjInit = lsAdjInitStep;
    ctx->common->adjPush = lsAdjPushStep;
    ctx->common->adjIter = lsAdjIter;
    ctx->common->adjPrja = lsAdjPrja;
    ctx->common->adjUser = lsAdjUserPtr();
  } else {
    ctx->common->adjInit = NULL;
    ctx->common->adjPush = NULL;
    ctx->common->adjIter = NULL;
    ctx->common->adjPrja = NULL;
  }
  // delay() history, as in ind_dop0_dense(): each lsoda call stops at its
  // target and every step is recorded, with the step capped at the smallest
  // delay (learned from one RHS evaluation).
  ind->delayHistOn = op->hasDelay;
  ind->delayHistN  = 0;
  ind->delayT0     = xp;
  ind->delayMinT   = R_PosInf;
  ind->delayMaxT   = 0.0;
  ind->delayWarmed = 0;
  ctx->common->stepPush = ind->delayHistOn ? lsDelayPushStep : NULL;
  if (ind->delayHistOn && neqOde > 0) {
    ctx->opt->itask = 4;
    std::vector<double> _ddt((size_t)neq[0]);
    dydt_liblsoda(xp, getSolve(0), _ddt.data(), neq);
    ind->delayWarmed = 1;
    if (R_FINITE(ind->delayMinT)) {
      double _cap = rxDelayStepCap(ind);
      if (ctx->opt->hmax <= 0.0 || _cap < ctx->opt->hmax) ctx->opt->hmax = _cap;
    }
  }
  rxLsodaStop lsStop; // where the solver must stop (tcrit)
  ind->solvedIdx = 0;
  rxTteHook _tte(rx, ind, neq[0], (DL_FUNC)dydt_liblsoda);
  rxTteInteg _tteLsoda = rxTteLsodaInteg(ctx, op, ind, neq);
  // a re-integration from the interval start replaces the delay() history
  // recorded after it
  rxTteInteg _tteInteg = [&](double *y, double t0, double t1) {
    _tte.rewindHistory();
    _tteLsoda(y, t0, t1);
  };
  for(i=0; i< ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) {
      lsStop.reset();
      double *_rtime = ind->timeThread;
      for (int _j = i; _j < ind->n_all_times; _j++) {
        int _raw = ind->ix[_j];
        int _evid = getEvid(ind, _raw);
        if (_evid >= 10 && _evid <= 99) {
          _rtime[_raw] = ind->mtime[_evid - 10];
        } else if (!isObs(_evid)) {
          int _wh, _cmt, _wh100, _whI, _wh0;
          getWh(_evid, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) {
            _rtime[_raw] = getAllTimes(ind, _raw);  // absolute time stored by updateDur/updateRate
          }
        }
      }
      reSortMainTimeline(ind, i);
      ind->mainSorted = 1;
    }
    _growSolveIfNeeded(ind, op, i, 1);
    yp = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    _tte.start(xp, yp);
    if (getEvid(ind, ind->ix[i]) != 3) {
      if (ind->err){
        *rc = -1000;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve && !_tte.hit &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times,
                               &(ctx->state), op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            lsStop.go(rx, ind, xp, ind->extraDoseNewXout, ind->extraDoseNewXout, &(ctx->state),
                      [&](double to, double tc) { rxLsodaTo(ctx, yp, &xp, to, tc, ind, op->H0, lsStop.jumped); });
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &(ctx->state), rc, &i, yp, err_msg_ls, 7, false, ind, op, rx);
            if (*rc < 0) localBadSolve = 1;
          }
          if (!_tte.skipDose(rx, op, ind, i, &xp, &xout, yp, _tteInteg,
                             localBadSolve, &(ctx->state))) {
            int idx = ind->idx;
            int ixds= ind->ixds;
            int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1-trueIdx;
            lsAdjPreEvent(ind->extraDoseNewXout, yp, neq[0], ind->n_all_times + trueIdx);
            _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                          ind->BadDose, ind->InfusionRate, yp, xout, neq[1], ind);
            ctx->state = 1;
            ind->idx = idx;
            ind->ixds = ixds;
            ind->idxExtra++;
            _tte.start(ind->extraDoseNewXout, yp);
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          const double _stop = lsStop.at(ind, i, xp, xout, &(ctx->state));
          lsStop.go(rx, ind, xp, xout, ind->delayHistOn ? rxLsodaTcrit(ind, i, xp, xout) : _stop,
                    &(ctx->state),
                    [&](double to, double tc) { rxLsodaTo(ctx, yp, &xp, to, tc, ind, op->H0, lsStop.jumped); });
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &(ctx->state), rc, &i, yp, err_msg_ls, 7, false, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
        }
        xp = xout;
        _tte.afterRecord(rx, op, ind, i, &xp, &xout, yp, _tteInteg,
                         localBadSolve, &(ctx->state));
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      // (the reversal's pair rows of a moving event time read the state before the event)
      lsAdjPreEvent(xout, yp, neq[0], i);
      const int _lsRaw = ind->ix[i];   // (the record, for lsAdjPostEvent())
      const double _lsIi = getIi(ind, ind->ix[i]);   // (this record's interval, for the snapshot of an ss = 2 bolus)
      const double _lsAmt = getDose(ind, ind->ix[i]);   // (and its amount and compartment: the snapshot's regimen)
      int _lsWh, _lsCmt, _lsWh100, _lsWhI, _lsWh0;
      getWh(getEvid(ind, ind->ix[i]), &_lsWh, &_lsCmt, &_lsWh100, &_lsWhI, &_lsWh0);
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &(ctx->state), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        // Pause discrete-adjoint recording across the steady-state pre-solve so
        // the recorded window starts cleanly at Y_ss (its repeated per-period
        // doses must not pollute the segment-event reconstruction); the IC
        // sensitivity dY_ss/dp is added analytically in the backward sweep.
        int _lsWasActive = lsAdjIsActive();
        if (_lsWasActive) lsAdjSetActive(0);
        handleSSDelay(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                      xp, ind->id, &i, ind->n_all_times, &(ctx->state), op, ind, u_inis, ctx);
        if (_lsWasActive) {
          lsAdjSetActive(1);
          lsAdjSnapshotSs(ind, xout, i, ind->_newind, yp, neq[0], _lsIi, _lsCmt, _lsAmt);
        }
        // the event changed the state or the right-hand side, so the integrator
        // restarts here
        ctx->state = 1;
        xp = xout;
      } else if (getEvid(ind, ind->ix[i]) >= 10 &&
                 getEvid(ind, ind->ix[i]) <= 99) {
        // the solver stopped at this mtime() record (rxLsodaStop) and restarts
        // there, as at a dose: its next step then starts from the right-hand
        // side as it is from this time, instead of from a history that ends
        // just short of it and can step over a window the record opens
        ctx->state = 1;
      }
      // (a modeled rate()/dur() start only: a dose record, not an observation or a reset)
      if (op->adjoint && getEvid(ind, _lsRaw) != 3 && !isObs(getEvid(ind, _lsRaw))) lsAdjPostEvent(_lsRaw, yp);
      // lag()/diff()/... in d/dt() step here
      if (rxModelHistRec) ctx->state = 1;
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      ind->slvr_counter[0]++; // doesn't need do be critical; one subject at a time.
      if (_mtime_requeued) i--;
      /* for(j=0; j<neq[0]; j++) ret[neq[0]*i+j] = yp[j]; */
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  _tte.finish(ind, xp, yp);
  // Reset LHS to NA
  if (_usingPool) {
    // Pool: keep the context alive for the next subject; just clean up any error.
    if (ctx->error) {
      free(ctx->error);
      ctx->error = NULL;
    }
  } else {
    lsoda_free(ctx);
    free(ctx);
  }
  ind->solveTime += rxSolveClock() - t0;
}

// lsoda_adjoint.cpp (#included below): an inner solve that keeps its forward record (rxode2AdjKeepCtl)
extern "C" void ind_liblsodaOrKeep(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt,
                                   t_update_inis u_inis);
extern "C" void ind_liblsoda(rx_solve *rx, int solveid,
                             t_dydt_liblsoda dydt, t_update_inis u_inis){
  rx_solving_options *op = rx->op;
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0; // No extra printing...
  // Unlike traditional lsoda, these are vectors.
  opt.rtol = op->rtol2;
  opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep;
  opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN;
  opt.mxords = op->MXORDS;
  opt.blockSens = op->lsodaSensBlock;
  opt.h0 = op->H0;
  opt.hmax = op->hmax2;
  opt.hmin = op->HMIN;
  opt.hmxi = op->hmxi;
  ind_liblsoda0(rx, op, opt, solveid, dydt, u_inis);
}


extern "C" int getRxThreads(const int64_t n, const bool throttle);

extern "C" void ind_linCmt0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
                            t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_linCmt(rx_solve *rx) {
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;
  /* double *yp0=(double*) malloc((op->neq)*nsim*nsub*sizeof(double)); */
  int curTick=0;
  int cur=0;
  // Breaking of of loop ideas came from http://www.thinkingparallel.com/2007/06/29/breaking-out-of-loops-in-openmp/
  // http://permalink.gmane.org/gmane.comp.lang.r.devel/27627
  // It was buggy due to Rprint.  Use REprint instead since Rprint calls the interrupt every so often....
  // Use omp atomic read/write for thread-safe flag access across OpenMP threads
  int abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores)
#endif
  for (int thread=0; thread < cores; thread++) {
    for (int solveid = thread; solveid < nsolve; solveid+=cores){
      int localAbort;
#pragma omp atomic read
        localAbort = abort;
      if (localAbort == 0){
        // rx->ordId walks the subjects most-expensive-first (sortIds), so this
        // loop counts positions; the drivers take subject ids.
        int _id = rx->ordId[solveid] - 1;
        setSeedEng1(seed0 + _id);

        RX_PAR_SUBJECT(rx, op, _id, ind_linCmt0(rx, op, _id, neq, dydt, update_inis);)

        if (displayProgress && thread == 0) {
#pragma omp critical
          cur++;
#ifdef _OPENMP
          if (omp_get_thread_num() == 0) // only in master thread!
#endif
            {
              curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
              int localAbort2;
#pragma omp atomic read
              localAbort2 = abort;
              if (localAbort2 == 0){
                if (checkInterrupt()) {
                  int newAbort = 1;
#pragma omp atomic write
                  abort = newAbort;
                }
              }
            }
        }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
    /* yp0 = NULL; */
    par_progress(cur, nsolve, curTick, cores, t0, 1);
  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
  }
  if (displayProgress) {
    int doIt = isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt == 0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                \r");
    }
  }
}

extern "C" void par_liblsodaR(rx_solve *rx) {
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  /* double *yp0=(double*) malloc((op->neq)*nsim*nsub*sizeof(double)); */
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0; // No extra printing...
  // Unlike traditional lsoda, these are vectors.
  opt.rtol = op->rtol2;
  opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep;
  opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN;
  opt.mxords = op->MXORDS;
  opt.blockSens = op->lsodaSensBlock;
  opt.h0 = op->H0;
  opt.hmax = op->hmax2;
  opt.hmin = op->HMIN;
  opt.hmxi = op->hmxi;
  int curTick=0;
  int cur=0;
  // Breaking of of loop ideas came from http://www.thinkingparallel.com/2007/06/29/breaking-out-of-loops-in-openmp/
  // http://permalink.gmane.org/gmane.comp.lang.r.devel/27627
  // It was buggy due to Rprint.  Use REprint instead since Rprint calls the interrupt every so often....
  // Use omp atomic read/write for thread-safe flag access across OpenMP threads
  int abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores)
#endif
  for (int thread=0; thread < cores; thread++) {
    for (int solveid = thread; solveid < nsolve; solveid+=cores){
      int localAbort;
#pragma omp atomic read
        localAbort = abort;
      if (localAbort == 0){
        // rx->ordId walks the subjects most-expensive-first (sortIds), so this
        // loop counts positions; the drivers take subject ids.
        int _id = rx->ordId[solveid] - 1;
        setSeedEng1(seed0 + _id);
        RX_PAR_SUBJECT(rx, op, _id, ind_liblsoda0(rx, op, opt, _id, dydt_liblsoda, update_inis);)
        if (displayProgress && thread == 0) {
#pragma omp critical
          cur++;
#ifdef _OPENMP
          if (omp_get_thread_num() == 0) // only in master thread!
#endif
            {
              curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
              int localAbort2;
#pragma omp atomic read
              localAbort2 = abort;
              if (localAbort2 == 0){
                if (checkInterrupt()) {
                  int newAbort = 1;
#pragma omp atomic write
                  abort = newAbort;
                }
              }
            }
        }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
    /* yp0 = NULL; */
    par_progress(cur, nsolve, curTick, cores, t0, 1);
  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
  }
  if (displayProgress) {
    int doIt = isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt == 0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                \r");
    }
  }
}

extern "C" void par_liblsoda(rx_solve *rx){
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  /* double *yp0=(double*) malloc((op->neq)*nsim*nsub*sizeof(double)); */
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0; // No extra printing...
  // Unlike traditional lsoda, these are vectors.
  opt.rtol = op->rtol2;
  opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep;
  opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN;
  opt.mxords = op->MXORDS;
  opt.blockSens = op->lsodaSensBlock;
  opt.h0 = op->H0;
  opt.hmax = op->hmax2;
  opt.hmin = op->HMIN;
  opt.hmxi = op->hmxi;
  int curTick=0;
  int cur=0;
  // Breaking of of loop ideas came from http://www.thinkingparallel.com/2007/06/29/breaking-out-of-loops-in-openmp/
  // http://permalink.gmane.org/gmane.comp.lang.r.devel/27627
  // It was buggy due to Rprint.  Use REprint instead since Rprint calls the interrupt every so often....
  // Use omp atomic read/write for thread-safe flag access across OpenMP threads
  int abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(dynamic,1)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++){
    int localAbort;
#pragma omp atomic read
        localAbort = abort;
    if (localAbort == 0){
      // rx->ordId walks the subjects most-expensive-first (sortIds), so this
      // loop counts positions; the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      RX_PAR_SUBJECT(rx, op, _id, ind_liblsoda0(rx, op, opt, _id, dydt_liblsoda, update_inis);)
      if (displayProgress){
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0) // only in master thread!
#endif
          {
            curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
            int localAbort2;
#pragma omp atomic read
            localAbort2 = abort;
            if (localAbort2 == 0){
              if (checkInterrupt()) {
                int newAbort = 1;
#pragma omp atomic write
                abort = newAbort;
              }
            }
          }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
    /* yp0 = NULL; */
    par_progress(cur, nsolve, curTick, cores, t0, 1);
  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
  }
  if (displayProgress) {
    int doIt = isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt == 0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                \r");
    }
  }
}


double *global_InfusionRatep;
unsigned int global_InfusionRatei = 0;
double *global_InfusionRate(unsigned int mx){
  if (mx >= global_InfusionRatei){
    bool first = (global_InfusionRatei == 0);
    global_InfusionRatei = mx+1024;
    if (first) {
      global_InfusionRatep = R_Calloc(global_InfusionRatei, double);
    } else {
      global_InfusionRatep = R_Realloc(global_InfusionRatep, global_InfusionRatei, double);
    }
  }
  return global_InfusionRatep;
}

double *global_scalep;
unsigned int global_scalei = 0;
double *global_scale(unsigned int mx){
  if (mx >= global_scalei){
    bool first = (global_scalei==0);
    global_scalei = mx+1024;
    if (first) {
      global_scalep = R_Calloc(global_scalei, double);
    } else {
      global_scalep = R_Realloc(global_scalep, global_scalei, double);
    }
  }
  return global_scalep;
}


int *global_BadDosep;
unsigned int global_BadDosei = 0;
int *global_BadDose(unsigned int mx){
  if (mx >= global_BadDosei){
    bool first = (global_BadDosei==0);
    global_BadDosei = mx+1024;
    if (first) {
      global_BadDosep = R_Calloc(global_BadDosei, int);
    } else {
      global_BadDosep = R_Realloc(global_BadDosep, global_BadDosei, int);
    }
  }
  return global_BadDosep;
}

extern "C" void rxOptionsIni() {
  rx_solve *rx=(&rx_global);

  rx->op = &op_global;
  rx->subjects = inds_global;
}

extern "C" void freeIndLinExpCache(void);

extern "C" void rxOptionsFree(){
  freeLsodaCtxPool();
  freeIndLinExpCache();
  freeRworkPool();
  rxEtaPreFree();

  if (global_InfusionRatei != 0) R_Free(global_InfusionRatep);
  global_InfusionRatei = 0;

  if (global_BadDosei != 0) R_Free(global_BadDosep);
  global_BadDosei = 0;

  if (global_scalei !=  0) R_Free(global_scalep);
  global_scalei = 0;
}

extern "C" void freeExtraDosingC();
extern "C" void rxFreeLast(){
  freeExtraDosingC();
  rxFreeIndsDrawTapes();
  R_Free(inds_global);
  inds_globalN = 0;
  R_Free(inds_thread);
  R_Free(inds_threadCur);
  inds_threadCurN = 0;
  R_Free(inds_threadSubj);
  inds_threadSubjN = 0;
  inds_thread = NULL;
  inds_threadCur = NULL;
  inds_global=NULL;
  inds_globalN = 0;
}

extern "C" void ind_lsoda0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq, double *rwork, int lrw, int *iwork, int liw, int jt,
                           t_dydt_lsoda_dum dydt_lsoda,
                           t_update_inis u_inis,
                           t_jdum_lsoda jdum){
  double t0 = rxSolveClock();
  rx_solving_options_ind *ind;
  double *yp;
  void *ctx = NULL;


  int istate = 1, i = 0;
  // Thread-local copies of solver flags (replaces shared globals gitol/gitask/giopt/gliw/glrw)
  // itask 4: stop at rwork[0] (tcrit), the next event
  int itol = 1, itask = 4, iopt = 1;

  std::fill(rwork, rwork + lrw + 1, 0.0); // Works because it is a double
  std::fill(iwork, iwork + liw + 1, 0); // Works because it is a integer

  neq[1] = solveid;

  ind = &(rx->subjects[neq[1]]);
  // Per-individual effective neq honors ind->neqOverride; allocations are
  // sized for op->neq, only stepping uses the smaller stride.
  int eff = rxEffNeq(ind, op);

  rwork[4] = op->H0; // H0
  rwork[5] = ind->HMAX; // Hmax
  rwork[6] = op->HMIN; // Hmin

  iwork[4] = 0; // ixpr
  iwork[5] = op->mxstep; // mxstep
  iwork[6] = op->mxhnil; // MXHNIL
  iwork[7] = op->MXORDN; // MXORDN
  iwork[8] = op->MXORDS;  // MXORDS
  // a banded Jacobian (rxControl(band=)): jt 5 with iwork(1:2) = ml, mu
  if (dydt_lsoda == dydt_lsoda_dum || dydt_lsoda == dydt_lsoda_dum_global ||
      (rxDydtLsodaSwap != NULL && dydt_lsoda == rxDydtLsodaSwap)) {
    jt = rxLsodaBandJt(jt, eff - op->numLin - op->numLinSens - op->numLinCarry, iwork);
  }

  double xp = getAllTimes(ind, 0);
  double xout;
  int localBadSolve = 0;

  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  // the subject's own tolerances (a failed solve may have loosened them)
  double rtolInd = rxIndTol(ind, op->RTOL), atolInd = rxIndTol(ind, op->ATOL);
  rxLsodaStop lsStop; // where the solver must stop (tcrit)
  ind->solvedIdx = 0;
  for(i=0; i < ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) {
      lsStop.reset();
      double *_rtime = ind->timeThread;
      for (int _j = i; _j < ind->n_all_times; _j++) {
        int _raw = ind->ix[_j];
        int _evid = getEvid(ind, _raw);
        if (_evid >= 10 && _evid <= 99) {
          _rtime[_raw] = ind->mtime[_evid - 10];
        } else if (!isObs(_evid)) {
          int _wh, _cmt, _wh100, _whI, _wh0;
          getWh(_evid, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) {
            _rtime[_raw] = getAllTimes(ind, _raw);  // absolute time stored by updateDur/updateRate
          }
        }
      }
      reSortMainTimeline(ind, i);
      ind->mainSorted = 1;
    }
    _growSolveIfNeeded(ind, op, i, 1);
    yp   = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    if (getEvid(ind, ind->ix[i]) != 3 && !isSameTime(xout, xp)) {
      if (ind->err){
        ind->rc[0] = -1000;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
            lsStop.go(rx, ind, xp, ind->extraDoseNewXout, ind->extraDoseNewXout, &istate,
                      [&](double to, double tc) {
              rwork[0] = tc;
              F77_CALL(dlsoda)(dydt_lsoda, neq, yp, &xp, &to, &itol, &rtolInd, &atolInd, &itask,
                               &istate, &iopt, rwork, &lrw, iwork, &liw, jdum, &jt);
            });
            neq[0] = eff;
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &istate, ind->rc, &i, yp, err_msg_ls, 7, true, ind, op, rx);
            if (*(ind->rc) < 0) localBadSolve = 1;
          }
          if (!localBadSolve) {
            rxApplyNextExtraDose(ind, neq, yp, xout);
            istate = 1;
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
          const double _stop = lsStop.at(ind, i, xp, xout, &istate);
          lsStop.go(rx, ind, xp, xout, _stop, &istate, [&](double to, double tc) {
            rwork[0] = tc;
            F77_CALL(dlsoda)(dydt_lsoda, neq, yp, &xp, &to, &itol, &rtolInd, &atolInd, &itask,
                             &istate, &iopt, rwork, &lrw, iwork, &liw, jdum, &jt);
          });
          neq[0] = eff;
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &istate, ind->rc, &i, yp, err_msg_ls, 7, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
        //dadt_counter = 0;
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &(istate), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        handleSSTte(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                    xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        // the event changed the state or the right-hand side, so the integrator
        // restarts here
        istate = 1;
        xp = xout;
      } else if (getEvid(ind, ind->ix[i]) >= 10 &&
                 getEvid(ind, ind->ix[i]) <= 99) {
        // the solver stopped at this mtime() record (rxLsodaStop) and restarts
        // there, as at a dose: its next step then starts from the right-hand
        // side as it is from this time, instead of from a history that ends
        // just short of it and can step over a window the record opens
        istate = 1;
      }
      // lag()/diff()/... in d/dt() step here
      if (rxModelHistRec) istate = 1;
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      // Copy to next solve so when assigned to
      // yp=ind->solve[neq[0]*i]; it will be the prior values
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_lsoda(rx_solve *rx, int solveid,
                          t_dydt_lsoda_dum dydt_ls, t_update_inis u_inis, t_jdum_lsoda jdum,
                          int cjt) {
  rx_solving_options *op = rx->op;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;

  int lrw=22+neq[0]*max(16, neq[0]+9), liw=20+neq[0];
  if (global_debug)
    RSprintf("JT: %d\n",cjt);
  double *rwork = __rworkPool[0].rworkp;
  int    *iwork = __rworkPool[0].iworkp;
  ind_lsoda0(rx, op, solveid, neq, rwork, lrw, iwork, liw, cjt,
             dydt_ls, u_inis, jdum);
}

extern "C" void par_lsoda(rx_solve *rx) {
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  rx_solving_options *op = rx->op;
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();

  int baseNeq = op->neq;
  int lrw = 22 + baseNeq * max(16, baseNeq + 9), liw = 20 + baseNeq;
  int jt = global_jt;
  if (global_debug)
    RSprintf("JT: %d\n", jt);

  // Fortran dlsoda uses non-reentrant COMMON blocks -- must remain single-threaded.
  // Pool slot 0 is always pre-allocated by ensureRworkPool before solving begins.
  double *rwork = __rworkPool[0].rworkp;
  int    *iwork = __rworkPool[0].iworkp;

  int curTick = 0;
  int abort = 0;
  uint32_t seed0 = getRxSeed1(1);
  for (int solveid = 0; solveid < nsolve; solveid++){
    if (abort == 0){
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      int neq[2];
      neq[0] = baseNeq;
      neq[1] = 0;
      ind_lsoda0(rx, op, _id, neq, rwork, lrw, iwork, liw, jt,
                 dydt_lsoda_dum, update_inis, jdum_lsoda);
      if (displayProgress){
        curTick = par_progress(solveid, nsolve, curTick, 1, t0, 0);
#ifdef _OPENMP
        if (omp_get_thread_num() == 0) {
#endif
        if (checkInterrupt()){
          abort = 1;
          break;
        }
#ifdef _OPENMP
        }
#endif
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, 1, t0, 0);
  }
}


/* -----------------------------------------------------------------------
 * ind_lsode0: per-subject DLSODE solver (MF=10 Adams or MF=22 BDF).
 * Same structure as ind_lsoda0 but calls F77_CALL(dlsode) with MF and
 * extra RPAR/IPAR args via rxode2_dlsode_F bridge.
 * ----------------------------------------------------------------------- */
static void ind_lsode0(rx_solve *rx, rx_solving_options *op, int solveid,
                       int *neq, double *rwork, int lrw, int *iwork, int liw,
                       int mf) {
  double t0 = rxSolveClock();
  rx_solving_options_ind *ind;
  double *yp;
  void *ctx = NULL;

  int istate = 1;
  // itask 4: stop at rwork[0] (tcrit), the next event
  int itol = 1, itask = 4, iopt = 1;
  double rpar = 0.0; int ipar = 0;

  std::fill(rwork, rwork + lrw + 1, 0.0);
  std::fill(iwork, iwork + liw + 1, 0);

  neq[1] = solveid;
  ind = &(rx->subjects[neq[1]]);
  int eff = rxEffNeq(ind, op);

  rwork[4] = op->H0;
  rwork[5] = (ind->HMAX > 0.0 && std::isfinite(ind->HMAX)) ? ind->HMAX : 0.0;
  rwork[6] = op->HMIN;
  iwork[5] = op->mxstep;
  iwork[6] = op->mxhnil;
  // a banded Jacobian (rxControl(band=)) for BDF: MF 25 with iwork(1:2) = ml, mu
  if (mf == 22 &&
      rxLsodaBandJt(2, eff - op->numLin - op->numLinSens - op->numLinCarry, iwork) == 5) {
    mf = 25;
  }

  double xp = getAllTimes(ind, 0);
  double xout;
  int localBadSolve = 0;

  if (!iniSubject(neq[1], 0, ind, op, rx, update_inis)) return;
  // the subject's own tolerances (a failed solve may have loosened them)
  double rtolInd = rxIndTol(ind, op->RTOL), atolInd = rxIndTol(ind, op->ATOL);
  rxLsodaStop lsStop; // where the solver must stop (tcrit)
  ind->solvedIdx = 0;
  for (int i = 0; i < ind->n_all_times; i++) {
    ind->idx = i;
    ind->linSS = 0;
    if (ind->mainSorted == 0) {
      lsStop.reset();
      double *_rtime = ind->timeThread;
      for (int _j = i; _j < ind->n_all_times; _j++) {
        int _raw = ind->ix[_j];
        int _evid = getEvid(ind, _raw);
        if (_evid >= 10 && _evid <= 99) {
          _rtime[_raw] = ind->mtime[_evid - 10];
        } else if (!isObs(_evid)) {
          int _wh, _cmt, _wh100, _whI, _wh0;
          getWh(_evid, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF)
            _rtime[_raw] = getAllTimes(ind, _raw);
        }
      }
      reSortMainTimeline(ind, i);
      ind->mainSorted = 1;
    }
    _growSolveIfNeeded(ind, op, i, 1);
    yp   = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    if (getEvid(ind, ind->ix[i]) != 3 && !isSameTime(xout, xp)) {
      if (ind->err) {
        ind->rc[0] = -1000;
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &istate, op, ind, update_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
            lsStop.go(rx, ind, xp, ind->extraDoseNewXout, ind->extraDoseNewXout, &istate,
                      [&](double to, double tc) {
              rwork[0] = tc;
              F77_CALL(dlsode)(rxode2_dlsode_F, neq, yp, &xp, &to, &itol, &rtolInd, &atolInd, &itask,
                               &istate, &iopt, rwork, &lrw, iwork, &liw, rxode2_dlsode_JAC, &mf, &rpar, &ipar);
            });
            neq[0] = eff;
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &istate, ind->rc, &i, yp, err_msg_ls, 7, true, ind, op, rx);
            if (*(ind->rc) < 0) localBadSolve = 1;
          }
          if (!localBadSolve) {
            int idx = ind->idx, ixds = ind->ixds;
            int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1 - trueIdx;
            _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                          ind->BadDose, ind->InfusionRate, yp, xout, neq[1], ind);
            istate = 1;
            ind->ixds = ixds;
            ind->idx  = idx;
            ind->idxExtra++;
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
          const double _stop = lsStop.at(ind, i, xp, xout, &istate);
          lsStop.go(rx, ind, xp, xout, _stop, &istate, [&](double to, double tc) {
            rwork[0] = tc;
            F77_CALL(dlsode)(rxode2_dlsode_F, neq, yp, &xp, &to, &itol, &rtolInd, &atolInd, &itask,
                             &istate, &iopt, rwork, &lrw, iwork, &liw, rxode2_dlsode_JAC, &mf, &rpar, &ipar);
          });
          neq[0] = eff;
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &istate, ind->rc, &i, yp, err_msg_ls, 7, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    if (!localBadSolve) {
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &istate, update_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        handleSSTte(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                    xp, ind->id, &i, ind->n_all_times, &istate, op, ind, update_inis, ctx);
        // the event changed the state or the right-hand side, so the integrator
        // restarts here
        istate = 1;
        xp = xout;
      } else if (getEvid(ind, ind->ix[i]) >= 10 &&
                 getEvid(ind, ind->ix[i]) <= 99) {
        // the solver stopped at this mtime() record (rxLsodaStop) and restarts
        // there, as at a dose: its next step then starts from the right-hand
        // side as it is from this time, instead of from a history that ends
        // just short of it and can step over a window the record opens
        istate = 1;
      }
      // lag()/diff()/... in d/dt() step here
      if (rxModelHistRec) istate = 1;
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  ind->solveTime += rxSolveClock() - t0;
}

/* par_lsode_bdf: serial loop over subjects using DLSODE (mf=10 or 22). */
static void par_lsode_bdf(rx_solve *rx, int mf) {
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim * nsub);
  rx_solving_options *op = rx->op;
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();

  int baseNeq = op->neq;
  int lrw = (mf == 22) ? (22 + 9 * baseNeq + 2 * baseNeq * baseNeq)
                        : (22 + baseNeq * max(16, baseNeq + 9));
  int liw = 20 + baseNeq;

  double *rwork = __rworkPool[0].rworkp;
  int    *iwork = __rworkPool[0].iworkp;

  int curTick = 0, abort = 0;
  uint32_t seed0 = getRxSeed1(1);
  for (int solveid = 0; solveid < nsolve; solveid++) {
    if (abort == 0) {
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      int neq[2]; neq[0] = baseNeq; neq[1] = 0;
      RX_PAR_SUBJECT(rx, op, _id, ind_lsode0(rx, op, _id, neq, rwork, lrw, iwork, liw, mf);)
      if (displayProgress) {
        curTick = par_progress(solveid + 1, nsolve, curTick, 1, t0, 0);
      }
      if (op->abort) abort = 1;
    }
  }
  // close the per-subject seed block: the loop consumed nsolve seeds, not
  // cores, and the next solve must not re-use any of them
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1) op->abort = 1;
  else if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, 1, t0, 0);
}

extern "C" void ind_lsode(rx_solve *rx, int solveid) {
  /* lsode: DLSODE Adams MF=10 (non-stiff, variable order 1-12).
   * Non-reentrant COMMON blocks -- always single-threaded. */
  rx_solving_options *op = rx->op;
  int neq[2]; neq[0] = op->neq; neq[1] = 0;
  int lrw = 22 + neq[0] * max(16, neq[0] + 9), liw = 20 + neq[0];
  ind_lsode0(rx, op, solveid, neq, __rworkPool[0].rworkp, lrw,
             __rworkPool[0].iworkp, liw, 10);
}

extern "C" void ind_bdf(rx_solve *rx, int solveid) {
  /* bdf: DLSODE BDF MF=22 (stiff, internally generated dense Jacobian).
   * Non-reentrant COMMON blocks -- always single-threaded. */
  rx_solving_options *op = rx->op;
  int neq[2]; neq[0] = op->neq; neq[1] = 0;
  int lrw = 22 + 9 * neq[0] + 2 * neq[0] * neq[0], liw = 20 + neq[0];
  ind_lsode0(rx, op, solveid, neq, __rworkPool[0].rworkp, lrw,
             __rworkPool[0].iworkp, liw, 22);
}

extern "C" void par_lsode(rx_solve *rx) {
  /* lsode: DLSODE Adams MF=10 -- single-threaded (non-reentrant COMMON blocks). */
  par_lsode_bdf(rx, 10);
}

extern "C" void par_bdf(rx_solve *rx) {
  /* bdf: DLSODE BDF MF=22 -- single-threaded (non-reentrant COMMON blocks). */
  par_lsode_bdf(rx, 22);
}

extern "C" double ind_linCmt0H(rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                               t_dydt c_dydt, t_update_inis u_inis) {
  int i;
  double xout;
  double *yp;
  int istate = 0;
  rx_solving_options_ind *ind;
  double *x;
  int *BadDose;
  double *InfusionRate;
  int *rc;
  void *ctx = NULL;
  int idid=1;
  const char **err_msg = NULL;
  int nx;
  int neq[2];
  // `solveid` is a subject id, not a position in rx->ordId (see ind_liblsoda0()).
  neq[1] = solveid;
  ind = &(rx->subjects[neq[1]]);
  // Per-individual effective neq (rxEffNeq) -- see ind_liblsoda0 for context.
  neq[0] = rxEffNeq(ind, op);

  double ret = 0.0;
  double cur = 0.0;
  double delta = 0.0;
  int n =0, nzero = 0;

  // this subject's own failure; op->badSolve is shared by every subject and thread
  int localBadSolve = 0;
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return NA_REAL;

  nx = ind->n_all_times;
  BadDose = ind->BadDose;
  InfusionRate = ind->InfusionRate;
  x = ind->all_times;
  rc= ind->rc;
  double xp = x[0];
  ind->solvedIdx = 0;
  for(i=0; i<nx; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    _growSolveIfNeeded(ind, op, i, 1);
    yp = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    if (global_debug) {
      RSprintf("i=%d xp=%f xout=%f\n", i, xp, xout);
    }
    if (getEvid(ind, ind->ix[i]) != 3) {
      if (ind->err) {
        *rc = idid;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, BadDose, InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            linSolve(neq, ind, yp, &xp, ind->extraDoseNewXout);
            postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
            if (*rc < 0) localBadSolve = 1;
            xp = ind->extraDoseNewXout;
          }
          if (!localBadSolve) {
            int idx = ind->idx;
            int ixds = ind->ixds;
            int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1-trueIdx;
            _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                          BadDose, InfusionRate, yp, xout, neq[1], ind);
            ind->idx = idx;
            ind->ixds = ixds;
            ind->idxExtra++;
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          linSolve(neq, ind, yp, &xp, xout);
          postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
          xp = xout;
        }
      }
    }
    if (!localBadSolve) {
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &(idid), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        handleSSTte(neq, BadDose, InfusionRate, ind->dose, yp, xout,
                    xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx);
        xp = xout;
      }
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      // Geometric mean of all compartments
      double cur0 = 0.0;
      int n0=0;
      int nzero0 = 0;
      int cmtId = 1;
      for (int i = 0; i < rx->linCmtNcmt; ++i) {
        if ((rx->linCmtHcmt & cmtId) != 0) {
          cur = yp[op->numLin + rx->linCmtOral0 + i];
          if (cur == 0) {
            nzero0++;
          } else {
            n0++;
            switch (rx->linCmtHmeanI) {
            case 1:
              delta = cur - cur0; // arithmetic mean
              break;
            case 2:
              delta = log(cur) - cur0; // geometric mean
              break;
            case 3:
              delta = 1.0/cur - cur0; // harmonic mean
              break;
            }
            cur0 += delta/n0;
          }
        }
        cmtId <<= 1;
      }
      if (rx->linCmtOral0 == 1) {
        if ((rx->linCmtHcmt & linCmtDepot) != 0) {
          cur = yp[op->numLin + rx->linCmtOral0 + i];
          if (cur == 0) {
            nzero0++;
          } else {
            n0++;
            switch (rx->linCmtHmeanI) {
            case 1:
              delta = cur - cur0; // arithmetic mean
              break;
            case 2:
              delta = log(cur) - cur0; // geometric mean
              break;
            case 3:
              delta = 1.0/cur - cur0; // harmonic mean
              break;
            }
            cur0 += delta/n0;
          }
        }
      }
      if ((rx->linCmtHcmt & linCmtConc) != 0) {
        cur = yp[op->numLin+rx->linCmtOral0]/ind->linCmtHV;
        if (cur == 0) {
          nzero0++;
        } else {
          n0++;
          switch (rx->linCmtHmeanI) {
          case 1:
            delta = cur - cur0; // arithmetic mean
            break;
          case 2:
            delta = log(cur) - cur0; // geometric mean
            break;
          case 3:
            delta = 1.0/cur - cur0; // harmonic mean
            break;
          }
          cur0 += delta/n0;
        }
      }
      // Finalize the current mean
      double correction0 = 1.0;
      switch (rx->linCmtHmeanI) {
      case 1:
        // arithmetic mean, already finalized
        cur = cur0;
        break;
      case 2:
        // geometric mean
        cur = exp(cur0);
        break;
      case 3:
        // harmonic mean
        correction0 = (double)(n0-nzero0)/((double)n);
        if (correction0 <= 0) correction0=1;
        cur =  (double)(n0)/cur0 * correction0;
        break;
      }
      if (cur == 0) {
        nzero++;
      } else {
        n++;
        switch (rx->linCmtHmeanO) {
        case 1: // arithmetic mean
          delta = cur - ret;
          break;
        case 2: // geometric mean
          delta = log(cur) - ret;
          break;
        case 3: // harmonic mean
          delta = 1.0/cur - ret;
          break;
        }
        // delta = log(cur) - ret; // geometric mean
        ret += delta/n0;
      }

      updateSolve(ind, op, neq, xout, i, nx);
      // Refresh the cached loop bound: evid_() inside calc_lhs may have pushed
      // events past the original end of the timeline.
      nx = ind->n_all_times;

      ind->slvr_counter[0]++; // doesn't need do be critical; one subject at a time.
      if (_mtime_requeued) i--;
      /* for(j=0; j<neq[0]; j++) ret[neq[0]*i+j] = yp[j]; */
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  // a failed subject has no mean: what accumulated before the failure is partial
  // (reached only through nlmixr2est's ind_solve(), via setupLinH())
  if (localBadSolve) return NA_REAL; // # nocov
  double correction;
  switch (rx->linCmtHmeanO) {
  case 1: // arithmetic mean
    return ret;
    break;
  case 2: // geometric mean
    return exp(ret);
    break;
  case 3: // harmonic mean
    correction =  (double)(n-nzero)/((double)n);
    if (correction <= 0) correction=1;
    return (double)(n)/ret * correction;
  }
  return ret;
}

extern "C" void ind_linCmt0(rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                            t_dydt c_dydt, t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int i;
  double xout;
  double *yp;
  int istate = 0;
  rx_solving_options_ind *ind;
  int *rc;
  void *ctx = NULL;
  int idid=1;
  const char **err_msg = NULL;
  int nx;
  int neq[2];
  // `solveid` is a subject id, not a position in rx->ordId (see ind_liblsoda0()).
  neq[1] = solveid;
  ind = &(rx->subjects[neq[1]]);
  // rows are rxEffNeq() wide: an override drops the carry states (ind_solve0())
  neq[0] = rxEffNeq(ind, op);

  // this subject's own failure; op->badSolve is shared by every subject and thread
  int localBadSolve = 0;
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;

  // linCmt costate sweep (rxode2LinCmtAdjArm()): the tape records while the subject solves
  rxLcAdjBegin(ind);
  nx = ind->n_all_times;
  rc= ind->rc;
  double xp = ind->all_times[0];
  ind->solvedIdx = 0;
  for(i=0; i<nx; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    _growSolveIfNeeded(ind, op, i, 1);
    yp = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    if (global_debug) {
      RSprintf("i=%d xp=%f xout=%f\n", i, xp, xout);
    }
    if (getEvid(ind, ind->ix[i]) != 3) {
      if (ind->err) {
        *rc = idid;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            linSolve(neq, ind, yp, &xp, ind->extraDoseNewXout);
            postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
            if (*rc < 0) localBadSolve = 1;
            xp = ind->extraDoseNewXout;
          }
          if (!localBadSolve) {
            rxApplyNextExtraDose(ind, neq, yp, xout);
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          linSolve(neq, ind, yp, &xp, xout);
          postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
          xp = xout;
        }
      }
    }
    if (!localBadSolve) {
      ind->idx = i;
      rxLcAdjBefore(ind);
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &(idid), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        handleSSTte(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                    xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx);
        xp = xout;
      }
      rxLcAdjAfter(ind, xout, yp);
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      // evid_() fires inside updateSolve(), shared by every method.
      updateSolve(ind, op, neq, xout, i, nx);
      // Refresh nx after updateSolve: evid_() inside calc_lhs may have pushed
      // new events into the timeline, growing ind->n_all_times.
      nx = ind->n_all_times;
      ind->slvr_counter[0]++; // doesn't need do be critical; one subject at a time.
      if (_mtime_requeued) i--;
      /* for(j=0; j<neq[0]; j++) ret[neq[0]*i+j] = yp[j]; */
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  rxLcAdjEnd(ind, solveid);
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_linCmt(rx_solve *rx, int solveid,
                           t_dydt dydt, t_update_inis u_inis){
  rx_solving_options *op = &op_global;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = solveid;
  ind_linCmt0(rx, op, solveid, neq, dydt, u_inis);
}

// --- AutoSwitch helpers -------------------------------------------------------
// AutoSwitch is reactive: each interval the non-stiff primary (dop853) is tried
// first with its built-in stiffness estimator enabled (nstiff=50 -- the Hairer
// II dominant-eigenvalue estimate hlamb = h*||k4-k3||/||k5-yhat|| using the
// ACTUAL step h, the same quantity Julia's AutoSwitch calls eigen_est).  If
// dop853 reports/encounters stiffness (idid<=0) the interval is re-solved with
// the stiff secondary.  A Gershgorin pre-check on the full interval length is
// deliberately NOT used: it overestimates stiffness (rho*interval vs rho*step)
// and false-triggers switches on non-stiff problems whose Jacobian norm is
// large but whose accuracy-limited step is small (e.g. Lorenz-type systems).
//
// rxAutoSwitchCount keeps a little hysteresis so a persistently stiff problem
// stops paying the wasted dop853 probe every interval:
//   primary tried + failed -> count stiff intervals; after maxStiff, stick on
//                             the stiff secondary (autoMethod=1)
//   primary tried + ok      -> reset the stiff counter, and forget the back-off
//   stiff secondary used    -> after enough intervals, optimistically try the
//                             primary again (autoMethod=0)
//
// The wait before re-probing is max(autoSwitchMaxNonstiff, autoSwitchSwitchMax)
// intervals, doubled on each re-probe that fails again (capped at 64x).  Without
// the back-off a persistently stiff subject pays a wasted probe every few
// intervals for the whole solve.
static void rxAutoSwitchCount(rx_solving_options *op, rx_solving_options_ind *ind,
                              bool dop853Tried, bool dop853Failed) {
  if (dop853Tried) {
    if (dop853Failed) {
      ind->autoCount = (ind->autoCount > 0) ? ind->autoCount + 1 : 1;
      if (ind->autoCount >= op->autoSwitchMaxStiff) {
        ind->autoMethod = 1;
        ind->autoCount = 0;
        ind->autoLastSwitchIntervals = 0;
        ind->autoBackoff = (ind->autoBackoff > 0) ?
          ((ind->autoBackoff < 64) ? ind->autoBackoff * 2 : 64) : 1;
      }
    } else {
      if (ind->autoCount > 0) ind->autoCount = 0;
      // the primary is coping again, so the next switch starts from scratch
      ind->autoBackoff = 0;
    }
  } else {
    ind->autoLastSwitchIntervals++;
    int back = (op->autoSwitchMaxNonstiff > 0) ? op->autoSwitchMaxNonstiff : 3;
    if (op->autoSwitchSwitchMax > back) back = op->autoSwitchSwitchMax;
    if (ind->autoBackoff > 1) {
      // guard the multiply: `back` is user-supplied
      back = (back > INT_MAX / ind->autoBackoff) ? INT_MAX
                                                 : back * ind->autoBackoff;
    }
    if (ind->autoLastSwitchIntervals >= back) {
      ind->autoMethod = 0;
      ind->autoLastSwitchIntervals = 0;
    }
  }
}

// Solve one non-dense interval [xp, xout] with an AutoSwitch composite
// (point-to-point, no dense output): the analogue of denseSegmentSolve for the
// standard non-dense path.  Reactive switching -- the primary (op->stiff) is
// tried first and the rest of the interval handed to the stiff secondary
// (op->stiff2) if the primary reports stiffness or fails; once a problem is
// persistently stiff the probe is skipped (autoMethod==1).  The caller has
// already run preSolve() and set neq[0] to the ODE dimension.
//
// A dop853 primary is called directly so it can carry its stiffness estimator's
// state across intervals; any other primary goes through _rxSolveOneInterval.
// t54 and vern76 run the same estimator there (src/ode_stiff_probe.h, as the
// device integrators do) and report where they stopped; another primary
// switches only when it actually fails.  That is the same contract the
// steady-state leg (solveWith1Pt) has.
// 1 when the segment solved, else -4
static inline int rxSegmentStatus(int istate, rx_solving_options_ind *ind) {
  return (istate > 0 && !ind->err) ? 1 : -4;
}

// did the primary's probe fail (or report stiffness)?
static inline bool rxProbeFailed(int istate, int idid, rx_solving_options_ind *ind) {
  return istate <= 0 || idid <= 0 || ind->rc[0] == -2019 || ind->err != 0;
}

// a t54/vern76 probe's stiff report (idid -4) stops at its last accepted
// step strictly inside (xp, xout), where the secondary continues
static inline bool rxProbeContinues(int idid, double xp, double xout, double xpLoc) {
  if (idid != -4) return false;
  return (xout > xp) ? (xpLoc > xp && xpLoc < xout) : (xpLoc < xp && xpLoc > xout);
}

// Composite segment for a primary that is not dop853: probe with the primary,
// and hand the interval to the stiff secondary from where a stiff report
// stopped, or from the start after a failure.
static int rxSegmentAutoSwitchGeneric(rx_solving_options *op,
                                      rx_solving_options_ind *ind, int *neq,
                                      double xp, double xout, double *yp,
                                      int *istate, int eff, int *iRec) {
  int idid = 1;
  double xpLoc = xp;
  if (ind->autoMethod != 0) {
    *istate = 1;
    _rxSolveOneInterval(op->stiff2, false, neq, yp, &xpLoc, xout, istate,
                        &idid, op, ind, iRec, NULL, eff);
    rxAutoSwitchCount(op, ind, false, false);
    return rxSegmentStatus(*istate, ind);
  }
  double _ypStack[64];
  double *_ypDyn = NULL;
  double *ypSave = (eff <= 64) ? _ypStack
                               : (_ypDyn = (double*)malloc((size_t)eff * sizeof(double)));
  if (ypSave == NULL) {
    rxSolverFail(ind);
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    return -4;
  }
  memcpy(ypSave, yp, (size_t)eff * sizeof(double));
  *istate = 1;
  _rxSolveOneInterval(op->stiff, true, neq, yp, &xpLoc, xout, istate,
                      &idid, op, ind, iRec, NULL, eff);
  bool failed = rxProbeFailed(*istate, idid, ind);
  if (failed) {
    // a stiff report continues where it stopped; any other failure rewinds
    bool cont = rxProbeContinues(idid, xp, xout, xpLoc);
    ind->rc[0] = 0;
    ind->err = 0;
    ind->errExt = 0;
    rxSolveDiagClear(ind->id); // the secondary takes over: not a failure
    *istate = 1;
    idid = 1;
    if (!cont) {
      memcpy(yp, ypSave, (size_t)eff * sizeof(double));
      xpLoc = xp;
    }
    _rxSolveOneInterval(op->stiff2, false, neq, yp, &xpLoc, xout, istate,
                        &idid, op, ind, iRec, NULL, eff);
  }
  if (_ypDyn) free(_ypDyn);
  rxAutoSwitchCount(op, ind, true, failed);
  return rxSegmentStatus(*istate, ind);
}

// One interval of a single method other than dop853 (the record loop that
// tte() models use for every method); the caller set neq[0] to the ODE size.
static int rxSegmentSingle(rx_solving_options *op, rx_solving_options_ind *ind,
                           int *neq, double xp, double xout, double *yp,
                           int *istate, int eff, int *iRec, void *ctx) {
  int idid = 1;
  double xpLoc = xp;
  int neqOde = neq[0];
  neq[0] = eff;
  *istate = 1;
  _rxSolveOneInterval(op->stiff, false, neq, yp, &xpLoc, xout, istate,
                      &idid, op, ind, iRec, ctx, eff);
  neq[0] = neqOde;
  return (*istate > 0 && idid > 0 && ind->rc[0] != -2019 && !ind->err) ? 1 : -2019;
}

static int rxDelayRecordSegment(rx_solve *rx, rx_solving_options *op,
                                rx_solving_options_ind *ind, int *neq,
                                t_dydt c_dydt, double xp, double xout,
                                double *yp, int eff);

// h0 is dop853's first step (0 lets dop853 choose it); *hNext gets the step
// it would take next, or 0 when the stiff secondary solved any of the interval.
static int rxSegmentAutoSwitch(rx_solve *rx, rx_solving_options *op,
                               rx_solving_options_ind *ind, int *neq, t_dydt c_dydt,
                               double xp, double xout, double *yp,
                               int *istate, int itol, int eff, int *iRec,
                               double h0, double *hNext) {
  (void) rx;
  *hNext = 0.0;
  // Non-composite: plain dop853.
  if (op->stiff2 <= 0) {
    return dop853Next(neq, c_dydt, xp, yp, xout, ind->rtol2, ind->atol2, itol,
                      solout, 0, NULL, DBL_EPSILON, 0, 0, 0, 0,
                      ind->HMAX, h0, op->mxstep, 1, -1,
                      0, NULL, 0, NULL, ind->id, NULL, hNext);
  }
  if (op->stiff != 0) return rxSegmentAutoSwitchGeneric(op, ind, neq, xp, xout, yp,
                                                        istate, eff, iRec);
  int idid;
  if (ind->autoMethod == 0) {
    // Probe with dop853, its stiffness estimator on and its state carried over
    // from the previous interval.
    double _ypStack[64];
    double *_ypDyn = NULL;
    double *ypSave = (eff <= 64) ? _ypStack
                                 : (_ypDyn = (double*)malloc((size_t)eff * sizeof(double)));
    if (ypSave == NULL) {
      rxSolverFail(ind);
      if (ind->rc[0] == 0) ind->rc[0] = -2019;
      return -4;
    }
    memcpy(ypSave, yp, (size_t)eff * sizeof(double));
    dop853_stiff_t st;
    rxStiffLoad(&st, op, ind);
    idid = dop853Next(neq, c_dydt, xp, yp, xout, ind->rtol2, ind->atol2, itol,
                      solout, 0, NULL, DBL_EPSILON, 0, 0, 0, 0,
                      ind->HMAX, h0, op->mxstep, 1, RX_AUTOSWITCH_NSTIFF,
                      0, NULL, 0, NULL, ind->id, &st, hNext);
    rxStiffSave(&st, ind);
    bool failed = (idid <= 0 || ind->err);
    if (failed) {
      *hNext = 0.0;
      // Stiffness: hand the stiff secondary (op->stiff2) the rest of the
      // interval, starting from the probe's last fully accepted step, via the
      // shared per-method interval solver (its preSolve() is idempotent).  Only
      // rewind when the probe accepted nothing.
      ind->rc[0] = 0;
      ind->err = 0;
      ind->errExt = 0;
      rxSolveDiagClear(ind->id); // the secondary takes over: not a failure
      *istate = 1;
      double xpLoc = st.xLast;
      bool continueFrom = (xout > xp) ? (xpLoc > xp && xpLoc < xout)
                                      : (xpLoc < xp && xpLoc > xout);
      if (!continueFrom) {
        memcpy(yp, ypSave, (size_t)eff * sizeof(double));
        xpLoc = xp;
      }
      int _sd = 1;
      _rxSolveOneInterval(op->stiff2, false, neq, yp, &xpLoc, xout, istate,
                          &_sd, op, ind, iRec, NULL, eff);
      idid = (*istate > 0 && !ind->err) ? 1 : -4;
    }
    if (_ypDyn) free(_ypDyn);
    rxAutoSwitchCount(op, ind, true, failed);
  } else {
    // Persistently stiff: go straight to the stiff secondary.
    double xpLoc = xp;
    int _sd = 1;
    *istate = 1;
    _rxSolveOneInterval(op->stiff2, false, neq, yp, &xpLoc, xout, istate,
                        &_sd, op, ind, iRec, NULL, eff);
    idid = (*istate > 0 && !ind->err) ? 1 : -4;
    rxAutoSwitchCount(op, ind, false, false);
  }
  return idid;
}

// One interval of the generic record loop: records the delay() history when
// needed, a single non-dop853 method, or dop853 and its AutoSwitch composites.
// h0/hNext as in rxSegmentAutoSwitch (*hNext is 0 outside dop853).
static int rxSegmentSolve(rx_solve *rx, rx_solving_options *op,
                          rx_solving_options_ind *ind, int *neq, t_dydt c_dydt,
                          double xp, double xout, double *yp,
                          int *istate, int itol, int eff, int *iRec, void *ctx,
                          double h0, double *hNext) {
  *hNext = 0.0;
  if (ind->delayHistOn) {
    return rxDelayRecordSegment(rx, op, ind, neq, c_dydt, xp, xout, yp, eff);
  }
  if (op->stiff2 <= 0 && op->stiff != 0) {
    return rxSegmentSingle(op, ind, neq, xp, xout, yp, istate, eff, iRec, ctx);
  }
  return rxSegmentAutoSwitch(rx, op, ind, neq, c_dydt, xp, xout, yp, istate, itol,
                             eff, iRec, h0, hNext);
}

extern "C" int getCvodeLinearSolver();

static int rxGenericCvodeRhs(double t, double *y, double *ydot, void *data) {
  return rxCurDydtLiblsoda()(t, rxDydtState((int *)data, y), ydot, data);
}

static inline int rxBaseMethod(rx_solving_options *op) {
  return op->stiff >= 200 ? op->stiff - 200 : op->stiff;
}

// Methods whose Fortran solvers share one work array (single threaded)
static inline bool rxFortranMethod(rx_solving_options *op) {
  int base = rxBaseMethod(op);
  return base == 1 || base == 106 || base == 107;
}

// The per-subject solver state a single method needs in the generic record
// loop: a CVODE context (returned, freed by the caller), or the Fortran
// LSODA/LSODE option slots of the shared work arrays.
static void *rxGenericCtxInit(rx_solving_options *op, rx_solving_options_ind *ind,
                              int *neq, double xp) {
  if (op->stiff2 > 0) return NULL;
  if (rxFortranMethod(op)) {
    rwork_pool_t &p = __rworkPool[0];
    std::fill(p.rworkp, p.rworkp + p.rworki, 0.0);
    std::fill(p.iworkp, p.iworkp + p.iworki, 0);
    p.rworkp[4] = op->H0;
    p.rworkp[5] = (ind->HMAX > 0.0 && std::isfinite(ind->HMAX)) ? ind->HMAX : 0.0;
    p.rworkp[6] = op->HMIN;
    p.iworkp[5] = op->mxstep;
    p.iworkp[6] = op->mxhnil;
    p.iworkp[7] = op->MXORDN;
    p.iworkp[8] = op->MXORDS;
    return NULL;
  }
  // (the solve's own states: a peer of a larger pool has eff < op->neq)
  int neqOde = rxEffNeq(ind, op) - op->numLin - op->numLinSens - op->numLinCarry;
  if (rxBaseMethod(op) != 21 || neqOde <= 0) return NULL;
  double rtol = (ind->rtol2 != NULL) ? ind->rtol2[0]
    : (op->rtol2 != NULL) ? op->rtol2[0] : op->RTOL;
  std::vector<double> atol(neqOde, op->ATOL);
  const double *atolIn = (ind->atol2 != NULL) ? ind->atol2 : op->atol2;
  if (atolIn != NULL) std::copy(atolIn, atolIn + neqOde, atol.begin());
  int lin = op->cvodeLinSolver > 0 ? op->cvodeLinSolver : getCvodeLinearSolver();
  _growSolveIfNeeded(ind, op, 0, 1);
  return cvode_ctx_create(neqOde, getSolve(0), atol.data(), rtol, xp, op->HMIN,
                          rxIndHmax(ind), op->mxstep,
                          rxGenericCvodeRhs, (void *)neq, lin);
}

// the key of a subject's solve: sizes, parameters (no covariates) and tolerances (lsoda_adjoint.cpp)
void rxAdjSolveKey(std::vector<double> &key, rx_solve *rx, const rx_solving_options *op,
                   const rx_solving_options_ind *ind);
// est's inner solve asks for this solve's accepted steps when the adjoint's gradient will reverse them.  A subject with
// a steady-state, reset or compartment-off record keeps none: its reversal solves its own intervals.  Replace and
// multiply records are kept (the replay compares each interval's start state)
static bool rxStepRecEvents(rx_solving_options_ind *ind) {
  for (int i = 0; i < ind->n_all_times; ++i) {
    const int ev = getEvid(ind, ind->ix[i]);
    if (!isDose(ev)) continue;
    int wh, cmt, wh100, whI, wh0; getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 > EVID0_REGULAR || wh100 != 0) return false;
  }
  return true;
}
static void rxStepRecOpen(rx_solve *rx, const rx_solving_options *op, rx_solving_options_ind *ind, int eff,
                          int method) {
  const int nq = rxStepRecWant();
  if (method == RX_STEP_REC_DOP853 && op->stiff != 0) return;   // (ind_dop0() also runs other methods)
  if (method == RX_STEP_REC_ROS4 && op->useDense) return;   // (dense steps do not end at the observations)
  if (nq <= 0 || op->stiff2 > 0 || op->hasDelay || rxTteN() + rxCrossN() > 0 ||   // (rewound sub-intervals)
      nq > eff - op->numLin - op->numLinSens - op->numLinCarry || !rxStepRecEvents(ind)) return;
  std::vector<double> key;
  rxAdjSolveKey(key, rx, op, ind);
  rxStepRecBegin(nq, method == RX_STEP_REC_DOP853 ? 12 : 6);
  rxStepRecKey(rxStepRecHandle(), method, key.data(), (int)key.size());
}
// ... the subject's solve is over: its record is kept when the solve succeeded
static void rxStepRecClose(int solveid, const rx_solving_options_ind *ind, int badSolve) {
  rxStepRecEnd(solveid, !badSolve && ind->rc[0] >= 0 && ind->err == 0);
}

extern "C" void ind_dop0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
                         t_dydt c_dydt,
                         t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int itol=1;           //1: rtol/atol are vectors (per-compartment), matching liblsoda
  int idid=0;
  int i;
  double xout;
  double *yp;
  void *ctx = NULL;
  int istate = 0;
  // this subject's own failure; op->badSolve is shared by every subject and thread
  int localBadSolve = 0;
  // dop853 reports its step limit (-2) and step size (-3) failures itself,
  // with the x and h it stopped at, so they have no text here
  static const char *err_msg[]=
    {
      "input is not consistent",
      NULL,
      NULL,
      "problem is probably stiff (interrupted)"
    };
  rx_solving_options_ind *ind;
  double *x;
  double *InfusionRate;
  int *rc;
  int nx;
  neq[1] = solveid;
  ind = &(rx->subjects[neq[1]]);
  // Per-individual effective neq (rxEffNeq) honors ind->neqOverride; under
  // override the dop853 stepping uses the smaller stride.  Caller (ind_dop /
  // par_dop) initialises neq[0] from op->neq before this function runs;
  // update it now that ind is known so handle_evid / postSolve / etc. see
  // the per-individual effective stride for the current subject.
  int eff = rxEffNeq(ind, op);
  neq[0] = eff;
  // tte(): the subject's own records, before iniSubject() sorts them
  if (rxTteN() > 0) rxTteSubjectRecords(ind, neq[1]);
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  nx = ind->n_all_times;
  InfusionRate = ind->InfusionRate;
  x = ind->all_times;
  rc= ind->rc;
  double xp = x[0];
  ind->solvedIdx = 0;
  // delay() history, recorded by the dense solver of each interval
  ind->delayHistOn = op->hasDelay;
  ind->delayHistN  = 0;
  ind->delayT0     = xp;
  ind->delayMinT   = R_PosInf;
  ind->delayMaxT   = 0.0;
  ind->delayWarmed = 0;
  ctx = rxGenericCtxInit(op, ind, neq, xp);
  if (ctx == NULL && rxBaseMethod(op) == 21 && op->stiff2 <= 0 &&
      eff > op->numLin + op->numLinSens + op->numLinCarry) {
    ind->rc[0] = -2019;
    rxSolverFail(ind);
    return;
  }
  rxTteHook _tte(rx, ind, eff, (DL_FUNC)c_dydt);
  rxTteInteg _tteInteg = [&](double *y, double t0, double t1) {
    _tte.rewindHistory();
    if (isSameTimeDop(t0, t1)) return;
    int st = 1;
    preSolve(op, ind, t0, t1, y);
    neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
    double _hNext;
    rxSegmentSolve(rx, op, ind, neq, c_dydt, t0, t1, y, &st, itol, eff, &i, ctx,
                   op->H0, &_hNext);
    neq[0] = eff;
    copyLinCmt(neq, ind, op, y);
  };
  rxStepRecOpen(rx, op, ind, eff, RX_STEP_REC_DOP853);
  const rxStepRecScope stepRecScope(solveid);
  rxStepKeeper keep; // how each segment starts
  // dop853 restarts after a dose: hinit() already starts near the capped
  // kept step, and growing from the cap costs it more steps than hinit()
  keep.acrossDoses = false;
  double hNext = 0.0;
  for(i=0; i<ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    yp = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    _tte.start(xp, yp);
    if (global_debug){
      RSprintf("i=%d xp=%f xout=%f\n", i, xp, xout);
    }
    if (getEvid(ind, ind->ix[i]) != 3) {
      if (ind->err){
        *rc = idid;
        // Bad Solve => NA
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve && !_tte.hit &&
               handleExtraDose(neq, ind->BadDose, InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTimeDop(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
            idid = rxSegmentSolve(rx, op, ind, neq, c_dydt, xp,
                                  ind->extraDoseNewXout, yp, &istate, itol, eff, &i, ctx,
                                  keep.first(op->H0, op, ind, neq, neq[0], c_dydt, xp, yp),
                                  &hNext);
            keep.solved(hNext);
            if (_tte.n != 0) keep.reset();
            neq[0] = eff;
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
            if (*rc < 0) localBadSolve = 1;
            xp = ind->extraDoseNewXout;
          }
          if (!_tte.skipDose(rx, op, ind, i, &xp, &xout, yp, _tteInteg,
                             localBadSolve, &istate)) {
            int idx = ind->idx;
            int ixds = ind->ixds;
            int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1-trueIdx;
            _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                          ind->BadDose, InfusionRate, yp, xout, neq[1], ind);
            idid = 1;
            keep.stateChanged();
            ind->idx = idx;
            ind->ixds = ixds;
            ind->idxExtra++;
            _tte.start(xp, yp);
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTimeDop(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
          idid = rxSegmentSolve(rx, op, ind, neq, c_dydt, xp, xout, yp,
                                &istate, itol, eff, &i, ctx,
                                keep.first(op->H0, op, ind, neq, neq[0], c_dydt, xp, yp),
                                &hNext);
          keep.solved(hNext);
          if (_tte.n != 0) keep.reset();
          neq[0] = eff;
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
          xp = xout;
        }
        _tte.afterRecord(rx, op, ind, i, &xp, &xout, yp, _tteInteg,
                         localBadSolve, &istate);
        //dadt_counter = 0;
      }
    }
    if (!localBadSolve) {
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout,  yp, &(idid), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        handleSSDelay(neq, ind->BadDose, InfusionRate, ind->dose, yp, xout,
                      xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        xp = xout;
      }
      keep.record(getEvid(ind, ind->ix[i]));
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      /* for(j=0; j<neq[0]; j++) ret[neq[0]*i+j] = yp[j]; */
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  rxStepRecClose(solveid, ind, localBadSolve);
  _tte.finish(ind, xp, yp);
  if (ctx != NULL && rxBaseMethod(op) == 21) cvode_ctx_destroy((cvode_ctx_t *)ctx);
  ind->solveTime += rxSolveClock() - t0;
}

// --- Delay differential equation (DDE) dense history -------------------------
// Records of accepted dense steps so that delay(state, T) lookups can later
// interpolate any earlier state to the accuracy of the integrator (the
// approach of Hairer's RETARD method and the 'dde' package).  A single subject
// solve may mix dop853 and ros4 steps (the dense AutoSwitch composite), so a
// uniform record layout with a per-record solver tag is used:
//
//   slots [0 .. 8n-1] : dop853 rcont1..8, or ros4 4 cubic samples (first 4n)
//   slot   8n         : t_old
//   slot   8n+1       : h
//   slot   8n+2       : type (0 = dop853 8th-order, 1 = ros4 cubic)
//
// t_old/h/type live in the last three slots regardless of solver, so the
// bracketing search and dispatch in _rxDelay are uniform.
#define RX_DELAY_STRIDE(n) (8 * (n) + 3)

static double *rxDelayHistSlot(rx_solving_options_ind *ind, int n) {
  int stride = RX_DELAY_STRIDE(n);
  if (ind->delayHistStride != stride || ind->delayHistNeq != n) {
    ind->delayHistN = 0;                 // neq changed: start a fresh buffer
    ind->delayHistStride = stride;
    ind->delayHistNeq = n;
  }
  if (ind->delayHistN >= ind->delayHistCap) {
    int newCap = ind->delayHistCap > 0 ? ind->delayHistCap * 2 : 256;
    double *np = (double*) realloc(ind->delayHist,
                                   (size_t) newCap * stride * sizeof(double));
    if (np == NULL) return NULL;  // out of memory: stop growing
    ind->delayHist = np;
    ind->delayHistCap = newCap;
  }
  return ind->delayHist + (size_t) ind->delayHistN * stride;
}

// Record one dop853 dense step (8th-order Dormand-Prince interpolant).  Only the
// columns for the states delay() looks back on (op->delayState) are stored, so a
// model that delays one state in a large ODE system keeps a compact history.
static void rxDelayHistPush(rx_solving_options_ind *ind, rx_solving_options *op,
                            double xold, double h, dop853_ctx_t *ctx) {
  int nd = op->nDelayState;
  double *rec = rxDelayHistSlot(ind, nd);
  if (rec == NULL) return;
  const int *ds = op->delayState;
  const double *rc[8] = {ctx->rcont1, ctx->rcont2, ctx->rcont3, ctx->rcont4,
                         ctx->rcont5, ctx->rcont6, ctx->rcont7, ctx->rcont8};
  for (int k = 0; k < 8; k++) {
    double *col = rec + (size_t) k * nd;
    const double *src = rc[k];
    for (int c = 0; c < nd; c++) col[c] = src[ds[c]];
  }
  rec[8 * nd]     = xold + ind->delayTOff;  // virtual time during handleSS()
  rec[8 * nd + 1] = h;
  rec[8 * nd + 2] = 0.0;  // dop853 record
  ind->delayHistN++;
}

// Record one ros4 (Rosenbrock) dense step.  ros4's dense output is a cubic in
// the normalized step variable, so four samples at s = 0, 1/3, 2/3, 1 (via the
// stepper's public calc_state) reconstruct it exactly.
static void rxDelayHistPushSamples(rx_solving_options_ind *ind, rx_solving_options *op,
                                   double xold, double h,
                                   const double *s0, const double *s1,
                                   const double *s2, const double *s3) {
  int nd = op->nDelayState;
  double *rec = rxDelayHistSlot(ind, nd);
  if (rec == NULL) return;
  const int *ds = op->delayState;
  const double *src[4] = {s0, s1, s2, s3};
  for (int k = 0; k < 4; k++) {
    double *col = rec + (size_t) k * nd;
    const double *s = src[k];
    for (int c = 0; c < nd; c++) col[c] = s[ds[c]];
  }
  rec[8 * nd]     = xold + ind->delayTOff;  // virtual time during handleSS()
  rec[8 * nd + 1] = h;
  rec[8 * nd + 2] = 1.0;  // ros4 cubic-sample record
  ind->delayHistN++;
}

// Value of compact history column `col` of one record at time td.
static double rxDelayRecValue(const double *rec, int stride, int n, int col,
                              double td) {
  double s = (td - rec[stride - 3]) / rec[stride - 2];
  if (rec[stride - 1] == 1.0) {
    double L0 = -4.5 * (s - 1.0/3.0) * (s - 2.0/3.0) * (s - 1.0);
    double L1 = 13.5 * s * (s - 2.0/3.0) * (s - 1.0);
    double L2 = -13.5 * s * (s - 1.0/3.0) * (s - 1.0);
    double L3 = 4.5 * s * (s - 1.0/3.0) * (s - 2.0/3.0);
    return L0 * rec[col] + L1 * rec[n + col] + L2 * rec[2 * n + col] +
      L3 * rec[3 * n + col];
  }
  double s1 = 1.0 - s;
  return rec[col] + s * (rec[n + col] + s1 * (rec[2 * n + col] +
         s * (rec[3 * n + col] + s1 * (rec[4 * n + col] + s * (rec[5 * n + col] +
         s1 * (rec[6 * n + col] + s * rec[7 * n + col]))))));
}

// Index of the record whose step covers td (the last with t_old <= td).
static int rxDelayHistFind(const double *hist, int nrec, int stride, double td) {
  int lo = 0, hi = nrec - 1;
  while (lo < hi) {
    int mid = (lo + hi + 1) / 2;
    if (hist[(size_t) mid * stride + (stride - 3)] <= td) lo = mid; else hi = mid - 1;
  }
  return lo;
}

// dop853 interpolant basis c0 + s*(c1 + s1*(c2 + s*(c3 + ...))) at s.
static void rxDelayDop853Basis(double s, double *b) {
  double s1 = 1.0 - s;
  b[0] = 1.0;
  b[1] = s;
  for (int k = 2; k < 8; ++k) b[k] = b[k - 1] * ((k % 2 == 0) ? s1 : s);
}

static void rxDelayDop853Inverse(double inv[8][8]);
static void rxDelayRecRefit(const double *src, int stride, int nd,
                            const double inv[8][8], double a, double h,
                            double *rec);

// Steady-state delay() history (rxode2#1447) from the steady-state run runH
// (virtual times, ending at cEnd): the last dosing interval ii is repeated back
// to cover the longest delay seen and shifted to end at t1.  A constant steady
// state (ii = 0) becomes one constant record.  Replaces ind's buffer.
static bool rxDelayHistPeriodic(rx_solving_options_ind *ind,
                                rx_solving_options *op,
                                double *runH, int runN, double cEnd,
                                double ii, double t1) {
  int nd = op->nDelayState;
  int stride = RX_DELAY_STRIDE(nd);
  double span = ind->delayMaxT > 0.0 ? ind->delayMaxT : 1.0;
  ind->delayHist = NULL;
  ind->delayHistN = 0;
  ind->delayHistCap = 0;
  ind->delayHistStride = stride;
  ind->delayHistNeq = nd;
  int first = 0;
  if (ii > 0.0) {
    // records reaching into the last interval [cEnd - ii, cEnd]
    while (first < runN &&
           runH[(size_t)first * stride + (stride - 3)] +
           runH[(size_t)first * stride + (stride - 2)] <= cEnd - ii) first++;
  }
  if (ii <= 0.0 || first >= runN) {
    // constant: the state at cEnd over [t1 - span - 1, t1]
    const double *last = runH + (size_t)rxDelayHistFind(runH, runN, stride, cEnd) * stride;
    double *rec = rxDelayHistSlot(ind, nd);
    if (rec == NULL) return false;
    {
      memset(rec, 0, (size_t)stride * sizeof(double));
      for (int col = 0; col < nd; ++col) {
        rec[col] = rxDelayRecValue(last, stride, nd, col, cEnd);
      }
      rec[8 * nd]     = t1 - span - 1.0;
      rec[8 * nd + 1] = span + 1.0;
      ind->delayHistN = 1;
    }
    ind->delayT0 = t1 - span - 1.0;
    return true;
  }
  // at most ~1e6 records; a longer delay than that covers reads the pre-history
  double nPer = (double)(runN - first);
  double nCopyD = ceil(span / ii) + 1.0;
  if (nCopyD * nPer > 1e6) nCopyD = fmax(1.0, floor(1e6 / nPer));
  int nCopy = (int)nCopyD;
  double inv[8][8];
  rxDelayDop853Inverse(inv);
  const double *f = runH + (size_t)first * stride;
  double fEnd = f[stride - 3] + f[stride - 2];
  // copies run oldest first and are disjoint: each starts exactly at its
  // interval start, the record crossing it refit onto [start, its end]
  for (int m = nCopy - 1; m >= 0; --m) {
    double sh = t1 - cEnd - m * ii;
    int k = first;
    if (f[stride - 3] < cEnd - ii) {
      double *rec = rxDelayHistSlot(ind, nd);
      if (rec == NULL) return false;
      rxDelayRecRefit(f, stride, nd, inv, cEnd - ii, fEnd - (cEnd - ii), rec);
      rec[stride - 3] += sh;
      ind->delayHistN++;
      k++;
    }
    for (; k < runN; ++k) {
      double *rec = rxDelayHistSlot(ind, nd);
      if (rec == NULL) return false;
      memcpy(rec, runH + (size_t)k * stride, (size_t)stride * sizeof(double));
      rec[stride - 3] += sh;
      ind->delayHistN++;
    }
  }
  ind->delayT0 = t1 - nCopy * ii;
  return true;
}

// Inverse of the dop853 basis matrix at the nodes s_k = k/7 (Gauss-Jordan).
static void rxDelayDop853Inverse(double inv[8][8]) {
  double M[8][16];
  for (int k = 0; k < 8; ++k) {
    rxDelayDop853Basis(k / 7.0, M[k]);
    for (int j = 0; j < 8; ++j) M[k][8 + j] = (j == k) ? 1.0 : 0.0;
  }
  for (int c = 0; c < 8; ++c) {
    int piv = c;
    for (int r = c + 1; r < 8; ++r) if (fabs(M[r][c]) > fabs(M[piv][c])) piv = r;
    if (piv != c) for (int j = 0; j < 16; ++j) std::swap(M[c][j], M[piv][j]);
    double d = M[c][c];
    for (int j = 0; j < 16; ++j) M[c][j] /= d;
    for (int r = 0; r < 8; ++r) {
      if (r == c) continue;
      double f = M[r][c];
      for (int j = 0; j < 16; ++j) M[r][j] -= f * M[c][j];
    }
  }
  for (int k = 0; k < 8; ++k) {
    for (int j = 0; j < 8; ++j) inv[k][j] = M[k][8 + j];
  }
}

// Append the step start times of hist that fall inside (ws, t1).
static void rxDelayHistBreaks(std::vector<double> &bp, const double *hist,
                              int nrec, int stride, double ws, double t1) {
  for (int k = 0; k < nrec; ++k) {
    double t = hist[(size_t)k * stride + (stride - 3)];
    if (t > ws && t < t1) bp.push_back(t);
  }
}

// Inputs of an ss=2 superposition: the old and steady-state histories.
struct rxDelaySum {
  rx_solving_options_ind *ind;
  rx_solving_options *op;
  const double *oldH;
  int oldN;
  double oldT0;
  const double *ssH;
  int ssN;
  int stride;
  int nd;
};

// Fit coefficients rec[j * nd + col] of a dop853 record from its values v at
// the nodes s_k = k/7.
static inline void rxDelayFitColumn(const double inv[8][8], const double *v,
                                    int nd, int col, double *rec) {
  for (int j = 0; j < 8; ++j) {
    double cj = 0.0;
    for (int k = 0; k < 8; ++k) cj += inv[j][k] * v[k];
    rec[(size_t)j * nd + col] = cj;
  }
}

static inline void rxDelaySetRecTime(double *rec, int nd, double a, double h) {
  rec[8 * nd]     = a;
  rec[8 * nd + 1] = h;
  rec[8 * nd + 2] = 0.0;  // dop853 record
}

// Record one dense step as a degree-7 (dop853-form) record fitted to the
// stepper's dense output sampled at s_k = k/7, k = 0..7 (dop5 and bs).
struct rxDelayDop853InvTab {
  double inv[8][8];
  rxDelayDop853InvTab() { rxDelayDop853Inverse(inv); }
};
static void rxDelayHistPushNodes(rx_solving_options_ind *ind, rx_solving_options *op,
                                 double xold, double h, const double *const *s) {
  static const rxDelayDop853InvTab tab;
  int nd = op->nDelayState;
  double *rec = rxDelayHistSlot(ind, nd);
  if (rec == NULL) return;
  const int *ds = op->delayState;
  double v[8];
  for (int c = 0; c < nd; c++) {
    for (int k = 0; k < 8; k++) v[k] = s[k][ds[c]];
    rxDelayFitColumn(tab.inv, v, nd, c, rec);
  }
  rxDelaySetRecTime(rec, nd, xold + ind->delayTOff, h);  // virtual time during handleSS()
  ind->delayHistN++;
}

// Fit the dop853 record for [a, a + h] exactly to old + steady state.  Each
// history's record is chosen once at the midpoint (the breakpoints include
// every record start), so a dose jump at either end is not straddled; before
// the old history starts it is the constant pre-history (x(0)).
static void rxDelaySumRecord(const rxDelaySum &d, const double inv[8][8],
                             double a, double h, double *rec) {
  double mid = a + 0.5 * h, v[8];
  const double *sr = d.ssH + (size_t)rxDelayHistFind(d.ssH, d.ssN, d.stride, mid) * d.stride;
  const double *orr = (d.oldN > 0 && mid > d.oldT0) ?
    d.oldH + (size_t)rxDelayHistFind(d.oldH, d.oldN, d.stride, mid) * d.stride : NULL;
  for (int col = 0; col < d.nd; ++col) {
    int st = d.op->delayState[col];
    double pre = (st < d.ind->delayIniN) ? d.ind->delayIni[st] : d.op->inits[st];
    for (int k = 0; k < 8; ++k) {
      double td = a + h * (k / 7.0);
      v[k] = rxDelayRecValue(sr, d.stride, d.nd, col, td) +
        (orr ? rxDelayRecValue(orr, d.stride, d.nd, col, td) : pre);
    }
    rxDelayFitColumn(inv, v, d.nd, col, rec);
  }
  rxDelaySetRecTime(rec, d.nd, a, h);
}

// Refit record src exactly onto [a, a + h] (a sub-interval of its step).
static void rxDelayRecRefit(const double *src, int stride, int nd,
                            const double inv[8][8], double a, double h,
                            double *rec) {
  double v[8];
  for (int col = 0; col < nd; ++col) {
    for (int k = 0; k < 8; ++k) {
      v[k] = rxDelayRecValue(src, stride, nd, col, a + h * (k / 7.0));
    }
    rxDelayFitColumn(inv, v, nd, col, rec);
  }
  rxDelaySetRecTime(rec, nd, a, h);
}

// ss=2 (superposition) of a delay() model (rxode2#1447): from the start ws of
// the steady-state history ssH (already shifted to end at t1) up to t1 the
// history becomes old + steady state.  Each sub-interval between the two
// histories' step boundaries is refit exactly as a dop853 record (the sum of
// two interpolants of degree <= 7 has degree <= 7).  Replaces ind's buffer.
static bool rxDelayHistSuperpose(rx_solving_options_ind *ind,
                                 rx_solving_options *op,
                                 double *oldH, int oldN, double oldT0,
                                 double *ssH, int ssN, double t1) {
  rxDelaySum d = {ind, op, oldH, oldN, oldT0, ssH, ssN,
                  RX_DELAY_STRIDE(op->nDelayState), op->nDelayState};
  int stride = d.stride, nd = d.nd;
  double ws = ssH[stride - 3];
  std::vector<double> bp;
  bp.reserve((size_t)(ssN + oldN + 3));
  bp.push_back(ws);
  rxDelayHistBreaks(bp, ssH, ssN, stride, ws, t1);
  rxDelayHistBreaks(bp, oldH, oldN, stride, ws, t1);
  if (oldN > 0 && oldT0 > ws && oldT0 < t1) bp.push_back(oldT0);
  bp.push_back(t1);
  std::sort(bp.begin(), bp.end());
  double inv[8][8];
  rxDelayDop853Inverse(inv);
  ind->delayHist = NULL;
  ind->delayHistN = 0;
  ind->delayHistCap = 0;
  ind->delayHistStride = stride;
  ind->delayHistNeq = nd;
  // old records strictly before ws keep serving lookups before ws
  for (int k = 0; k < oldN && oldH[(size_t)k * stride + (stride - 3)] < ws; ++k) {
    double *rec = rxDelayHistSlot(ind, nd);
    if (rec == NULL) return false;
    memcpy(rec, oldH + (size_t)k * stride, (size_t)stride * sizeof(double));
    ind->delayHistN++;
  }
  for (size_t q = 0; q + 1 < bp.size(); ++q) {
    if (isSameTimeDop(bp[q + 1], bp[q])) continue;
    double *rec = rxDelayHistSlot(ind, nd);
    if (rec == NULL) return false;
    rxDelaySumRecord(d, inv, bp[q], bp[q + 1] - bp[q], rec);
    ind->delayHistN++;
  }
  ind->delayT0 = (oldN > 0 && oldT0 < ws) ? oldT0 : ws;
  return true;
}

// Cap the maximum step size so the integrator never steps over the smallest
// delay; this keeps every delay() lookup inside already-recorded history
// instead of extrapolating off the current (not yet recorded) step.
// The step-size cap: the smallest delay, or half of it while a constant
// (ii = 0) steady state reads back half the smallest delay (rxode2#1447).
static inline double rxDelayStepCap(rx_solving_options_ind *ind) {
  return (ind->delaySS && ind->delaySSii <= 0.0) ? 0.5 * ind->delayMinT :
    ind->delayMinT;
}

static inline double rxDelayCapHmax(rx_solving_options_ind *ind) {
  double h = ind->HMAX;
  if (ind->delayHistOn && R_FINITE(ind->delayMinT)) {
    double cap = rxDelayStepCap(ind);
    if (h <= 0.0 || cap < h) h = cap;
  }
  return h;
}

// Dense-output context passed as userdata to dopDenseSolout
struct DopDenseCtx {
  rx_solving_options_ind *ind;
  rx_solving_options     *op;
  int                    *neq;
  int                     obs_next;    // next ix-array slot to fill in solout
  int                     segment_end; // last ix-array slot for this segment
};

static void dopDenseSolout(long int nr, double xold, double x, double *y,
                           int *nptr, dop853_ctx_t *ctx,
                           void *userdata, int *irtrn) {
  DopDenseCtx *dc = (DopDenseCtx *)userdata;
  rx_solving_options_ind *ind = dc->ind;
  rx_solving_options     *op  = dc->op;
  int solveid = dc->neq[1];
  int n = nptr[0];
  double eps = 1e-8;

  // For delay differential equations, record this accepted step's dense
  // coefficients so delay() lookups can interpolate it later.  The very first
  // solout call (xold == x) carries no dense coefficients yet, so skip it.
  if (ind->delayHistOn && x != xold) {
    rxDelayHistPush(ind, op, ctx->xold, ctx->hout, ctx);
  }

  // Forward-only, by construction: this fills observations from the main
  // timeline, which ind_dop0_dense walks in ix[] order over an event table
  // rxSolve() has sorted ascending, so x always advances.  (rxRos4DenseSegment,
  // which takes segments over from here, carries a direction flag because it is
  // also reachable from paths that do not have that guarantee.)
  while (dc->obs_next <= dc->segment_end) {
    int    idx   = dc->obs_next;
    int    raw   = ind->ix[idx];
    double t_obs = ind->timeThread[raw];

    if (t_obs > x + eps) break;              // beyond this DOP853 step

    if (!isObs(getEvid(ind, raw))) {         // key events shouldn't appear here
      dc->obs_next++;
      continue;
    }
    if (t_obs >= xold - eps) {              // in [xold, x]: interpolate
      _growSolveIfNeeded(ind, op, idx, (idx + 1 != ind->n_all_times));
      double *slot = getSolve(idx);
      if (xold == x) {
        // Initial solout call before the first step: rcont1 not yet initialized.
        // y holds the initial state; copy it directly for any obs at the start time.
        for (int j = 0; j < n; j++) slot[j] = y[j];
      } else {
        for (int j = 0; j < n; j++)
          slot[j] = contd8(ctx, j, t_obs);   // 0-based component index
      }
      rxDrawKeySet(ind, raw, RX_DRAW_LHS);
      calc_lhs(solveid, t_obs, slot, ind->lhs);
      rxDrawKeyClear(ind);
    }
    dc->obs_next++;
  }
}

// Defined in ros4.cpp, dop5.cpp and bs.cpp (included later in this
// translation unit).
int rxRos4DenseSegment(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                       int *neq, t_dydt c_dydt, double xp, double xout, double *yp,
                       int obs_first, int obs_last, int solveid);
int rxDop5DenseSegment(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                       int *neq, t_dydt c_dydt, double xp, double xout, double *yp,
                       int obs_first, int obs_last, int solveid);
int rxBsDenseSegment(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                     int *neq, t_dydt c_dydt, double xp, double xout, double *yp,
                     int obs_first, int obs_last, int solveid);

// Non-composite dense segment: the method's own dense output (dop853 unless
// dop5, bs or ros4 was requested).
static int denseSegmentSolveSingle(rx_solve *rx, rx_solving_options *op,
                                   rx_solving_options_ind *ind, int *neq,
                                   t_dydt c_dydt, double xp, double xout,
                                   double *yp, DopDenseCtx *dc, int itol) {
  int solveid = neq[1];
  switch (op->stiff) {
  case 10:
    return rxDop5DenseSegment(rx, op, ind, neq, c_dydt, xp, xout, yp,
                              dc->obs_next, dc->segment_end, solveid);
  case 11:
    return rxBsDenseSegment(rx, op, ind, neq, c_dydt, xp, xout, yp,
                            dc->obs_next, dc->segment_end, solveid);
  case 13:
    return rxRos4DenseSegment(rx, op, ind, neq, c_dydt, xp, xout, yp,
                              dc->obs_next, dc->segment_end, solveid);
  }
  return dop853(neq, c_dydt, xp, yp, xout, ind->rtol2, ind->atol2, itol,
                dopDenseSolout, 2, NULL, DBL_EPSILON, 0, 0, 0, 0,
                rxDelayCapHmax(ind), op->H0, op->mxstep, 1, -1,
                neq[0], NULL, 0, dc, ind->id, NULL);
}

// Solve one dense segment [xp, xout], filling the segment's observations and
// recording delay history.  When the AutoSwitch composite is active (stiff2>0)
// this picks dop853 or ros4 per segment using the same Gershgorin pre/post
// stiffness checks and autoMethod hysteresis as the non-dense path, so the
// dop853+ros4 composite switches to ros4 mid-solve in dense mode.  The caller
// must set neq[0] = eff - numLin - numLinSens and dc->obs_next/segment_end.
// Leaves yp = state at xout and returns the dop853/ros4 idid.
static int denseSegmentSolve(rx_solve *rx, rx_solving_options *op,
                             rx_solving_options_ind *ind, int *neq, t_dydt c_dydt,
                             double xp, double xout, double *yp,
                             DopDenseCtx *dc, int itol, int eff) {
  if (op->stiff2 <= 0) {
    return denseSegmentSolveSingle(rx, op, ind, neq, c_dydt, xp, xout, yp, dc,
                                   itol);
  }
  int neqOde  = neq[0];
  int solveid = neq[1];
  // Reactive switching, mirroring rxSegmentAutoSwitch (see its comment): probe
  // with dop853 (its stiffness estimator on, its state carried over from the
  // previous segment) and hand the rest of the segment to ros4 if it reports
  // stiffness; skip the probe once persistently stiff (autoMethod==1).  No
  // interval-length Gershgorin pre-check.
  int idid;
  if (ind->autoMethod == 0) {
    int hist0 = ind->delayHistN;
    int obs0 = dc->obs_next;
    double _ypStack[64];
    double *_ypDyn = NULL;
    double *ypSave = (eff <= 64) ? _ypStack
                                 : (_ypDyn = (double*)malloc((size_t)eff * sizeof(double)));
    if (ypSave == NULL) {
      rxSolverFail(ind);
      if (ind->rc[0] == 0) ind->rc[0] = -2019;
      return -4;
    }
    memcpy(ypSave, yp, (size_t)eff * sizeof(double));
    dop853_stiff_t st;
    rxStiffLoad(&st, op, ind);
    idid = dop853(neq, c_dydt, xp, yp, xout, ind->rtol2, ind->atol2, itol,
                  dopDenseSolout, 2, NULL, DBL_EPSILON, 0, 0, 0, 0,
                  rxDelayCapHmax(ind), op->H0, op->mxstep, 1, RX_AUTOSWITCH_NSTIFF,
                  neqOde, NULL, 0, dc, ind->id, &st);
    rxStiffSave(&st, ind);
    bool failed = (idid <= 0 || ind->err);
    if (failed) {
      // Stiffness: ros4 takes the segment over from the probe's last fully
      // accepted step.  Everything before that point is already correct -- the
      // observations dopDenseSolout filled and the dense history it recorded --
      // so both are kept, and the switch costs one integration rather than two.
      // Rewinding all three (state, history, obs_next) together is what makes
      // the fallback consistent; the old code rewound the state and the history
      // but not obs_next, so a re-solved segment kept the probe's fills.
      ind->rc[0] = 0;
      ind->err = 0;
      ind->errExt = 0;
      rxSolveDiagClear(ind->id); // ros4 takes over: not a failure
      double xpLoc = st.xLast;
      bool continueFrom = (xout > xp) ? (xpLoc > xp && xpLoc < xout)
                                      : (xpLoc < xp && xpLoc > xout);
      if (!continueFrom) {
        ind->delayHistN = hist0;
        dc->obs_next = obs0;
        memcpy(yp, ypSave, (size_t)eff * sizeof(double));
        xpLoc = xp;
      }
      idid = rxRos4DenseSegment(rx, op, ind, neq, c_dydt, xpLoc, xout, yp,
                                dc->obs_next, dc->segment_end, solveid);
    }
    if (_ypDyn) free(_ypDyn);
    rxAutoSwitchCount(op, ind, true, failed);
  } else {
    idid = rxRos4DenseSegment(rx, op, ind, neq, c_dydt, xp, xout, yp,
                              dc->obs_next, dc->segment_end, solveid);
    rxAutoSwitchCount(op, ind, false, false);
  }
  return idid;
}

static int rxCvodeDelaySegment(void *ctx_ptr, rx_solving_options *op,
                               rx_solving_options_ind *ind, int *neq,
                               double xp, double xout, double *yp, bool *init);

// One steady-state sub-solve [xp, xout] of a delay() model (rxode2#1447): use
// the dense solver so every step is recorded into the delay history on the
// virtual clock ind->delaySSClock (no observations are filled).  ros4 for a pure
// ros4 solve, CVODE (its context `ctx`) for cvode, otherwise dop853 (with the
// stiff secondary of a composite).
static void rxDelaySSSolve(int *neq, double *yp, double xp, double xout,
                           rx_solving_options *op, rx_solving_options_ind *ind,
                           int eff, void *ctx) {
  if (isSameTimeDop(xout, xp)) return;
  ind->delayTOff = ind->delaySSClock - xp;
  preSolve(op, ind, xp, xout, yp);
  neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
  if (!ind->delayWarmed) {
    // one RHS evaluation so delay() learns the step-size cap
    std::vector<double> _ddt((size_t)eff);
    dydt(neq, xp, yp, _ddt.data());
    ind->delayWarmed = 1;
  }
  int base = op->stiff >= 200 ? op->stiff - 200 : op->stiff;
  int idid;
  if (base == 13 && op->stiff2 <= 0) {
    idid = rxRos4DenseSegment(&rx_global, op, ind, neq, dydt, xp, xout, yp,
                              1, 0, neq[1]);
  } else if (op->stiff == 21) {
    bool init = false;
    neq[0] = eff;
    idid = rxCvodeDelaySegment(ctx, op, ind, neq, xp, xout, yp, &init);
  } else {
    DopDenseCtx dc;
    dc.ind = ind;
    dc.op  = op;
    dc.neq = neq;
    dc.obs_next = 1;    // empty observation range: record history only
    dc.segment_end = 0;
    idid = denseSegmentSolve(&rx_global, op, ind, neq, dydt, xp, xout, yp,
                             &dc, 1, eff);
  }
  neq[0] = eff;
  copyLinCmt(neq, ind, op, yp);
  ind->delaySSClock += xout - xp;
  ind->delayTOff = 0.0;
  if ((idid <= 0 || ind->err) && ind->rc[0] == 0) ind->rc[0] = -2019;
}

// One interval of a delay() model in the per-record loop (ind_dop0): the dense
// solver records every step into the history and fills no observations.  The
// caller set neq[0] to the ODE size.
static int rxDelayRecordSegment(rx_solve *rx, rx_solving_options *op,
                                rx_solving_options_ind *ind, int *neq,
                                t_dydt c_dydt, double xp, double xout,
                                double *yp, int eff) {
  if (!ind->delayWarmed) {
    // one RHS evaluation so delay() learns the step-size cap
    std::vector<double> _ddt((size_t)eff);
    c_dydt(neq, xp, yp, _ddt.data());
    ind->delayWarmed = 1;
  }
  if (rxBaseMethod(op) == 13 && op->stiff2 <= 0) {
    return rxRos4DenseSegment(rx, op, ind, neq, c_dydt, xp, xout, yp, 1, 0, neq[1]);
  }
  DopDenseCtx dc;
  dc.ind = ind;
  dc.op  = op;
  dc.neq = neq;
  dc.obs_next = 1;    // empty observation range: record history only
  dc.segment_end = 0;
  return denseSegmentSolve(rx, op, ind, neq, c_dydt, xp, xout, yp, &dc, 1, eff);
}

// The outputs at an observation at the time of the last key event
static inline void denseObsLhs(rx_solving_options_ind *ind, rx_solving_options *op,
                               int solveid, double xout, int i) {
  if (rxOneRowAsPrev(ind, i)) return;
  rxDrawKeySet(ind, ind->ix[i], RX_DRAW_LHS);
  calc_lhs(solveid, xout, getSolve(i), ind->lhs);
  rxDrawKeyClear(ind);
}

extern "C" void ind_dop0_dense(rx_solve *rx, rx_solving_options *op, int solveid,
                               int *neq, t_dydt c_dydt, t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int itol=1;
  int idid=0;
  int i;
  double xout;
  double *yp;
  void *ctx = NULL;
  int istate = 0;
  // this subject's own failure; op->badSolve is shared by every subject and thread
  int localBadSolve = 0;
  // dop853 reports its step limit (-2) and step size (-3) failures itself,
  // with the x and h it stopped at, so they have no text here
  static const char *err_msg[]=
    {
      "input is not consistent",
      NULL,
      NULL,
      "problem is probably stiff (interrupted)"
    };
  rx_solving_options_ind *ind;
  double *x;
  double *InfusionRate;
  int *rc;
  int nx;
  // `solveid` is a subject id, not a position in rx->ordId (see ind_liblsoda0()).
  neq[1] = solveid;
  ind = &(rx->subjects[neq[1]]);
  int eff = rxEffNeq(ind, op);
  neq[0] = eff;
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  nx = ind->n_all_times;
  InfusionRate = ind->InfusionRate;
  x = ind->all_times;
  rc = ind->rc;
  double xp = x[0];
  ind->solvedIdx = 0;

  // Delay differential equation history: start recording dense steps for this
  // subject when the model uses delay().  The history before x[0] is the
  // constant initial condition (handled in _rxDelay).
  ind->delayHistOn = op->hasDelay;
  ind->delayHistN  = 0;
  ind->delayT0     = x[0];
  ind->delayMinT   = R_PosInf;
  ind->delayMaxT   = 0.0;
  ind->delayWarmed = 0;

  // Track the last key event index so we know where each segment starts.
  // -1 means we haven't seen any key event yet; segment scans start at 0.
  int last_key_i = -1;

  DopDenseCtx dc;
  dc.ind = ind;
  dc.op  = op;
  dc.neq = neq;

  rxCovSteps covSteps;
  for (i = 0; i < nx; i++) {
    ind->idx  = i;
    ind->linSS = 0;

    // mainSorted re-sort -- identical to ind_dop0
    if (ind->mainSorted == 0) { covSteps.reset(); rxResortMainTimeline(ind, i); }

    yp   = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    if (global_debug) {
      RSprintf("dense i=%d xp=%f xout=%f\n", i, xp, xout);
    }

    int this_evid = getEvid(ind, ind->ix[i]);
    bool is_obs   = isObs(this_evid);
    bool is_last  = (i == nx - 1);
    // the subject's first record (newind == 1) closes a segment too, so the
    // integration after it sees newind == 2
    bool is_first = is_obs && ind->_newind == 1;
    // A lagged dose's knot (evid 8) closes one too, where its covariates start.
    // So does an observation where handleEvid1() reads a running modeled rate or
    // duration again, or where a dose's alag() is evaluated again, so that both
    // run there as they do in ind_dop0.
    bool refresh = is_obs && (modeledRereadPending(rx, ind, i) ||
                              lagRefreshPending(rx, ind, i + 1, xout));
    bool need_seg = is_obs && (is_last || is_first || refresh || !rxPassObs(rx, ind, i, covSteps));

    if (is_obs && !need_seg) {
      // Pure observation interior to a segment.
      // Same-time obs (at xp): fill directly from the carry-forward state.
      if (isSameTimeDop(xout, xp)) {
        _growSolveIfNeeded(ind, op, i, 1);
        int src = (last_key_i >= 0) ? last_key_i : 0;
        std::copy(getSolve(src), getSolve(src) + eff, getSolve(i));
        denseObsLhs(ind, op, solveid, xout, i);
        // also prime the next slot so getSolve(i+1) stays consistent
        std::copy(getSolve(i), getSolve(i) + eff, getSolve(i+1));
      }
      // else: will be filled by dopDenseSolout when the segment closes
      rxNewindAfterRecord(ind, i);
      ind->solvedIdx = i;
      continue;
    }

    // KEY EVENT or last obs: close the pending segment, then process the event.
    // Obs events use 'continue' above and skip updateSolve's carry-forward,
    // so getSolve(i) may be uninitialized. Grow the buffer and copy current
    // state from the last key event's slot before any integration call.
    _growSolveIfNeeded(ind, op, i, !is_last);
    yp = getSolve(i);
    {
      int _src = (last_key_i >= 0) ? last_key_i : 0;
      if (i != _src) std::copy(getSolve(_src), getSolve(_src) + eff, yp);
    }
    if (this_evid == 3) {
      // evid3 (reset): no extraDose, but close any pending obs segment first.
      // Closing it moves xp to the reset, so the pushed doses since the last
      // key event are counted now (#2594).
      countExtraDosesBeforeReset(ind, op, xp, xout);
      if (!isSameTimeDop(xout, xp)) {
        dc.obs_next    = last_key_i + 1;
        dc.segment_end = i - 1;
        // the observation before the reset may have closed the segment itself:
        // with delay() run the (empty) one anyway, it records the history up to
        // the reset
        if (dc.obs_next <= dc.segment_end || ind->delayHistOn) {
          preSolve(op, ind, xp, xout, yp);
          neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
          // as below: delay() learns the minimum delay that caps the step size
          if (ind->delayHistOn && !ind->delayWarmed) {
            std::vector<double> _ddt((size_t)neq[0]);
            c_dydt(neq, xp, yp, _ddt.data());
            ind->delayWarmed = 1;
          }
          idid = denseSegmentSolve(rx, op, ind, neq, c_dydt, xp, xout, yp,
                                   &dc, itol, eff);
          neq[0] = eff;
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
          xp = xout;
        }
      }
    } else {
      if (ind->err) {
        *rc = idid;
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        // extraDose loop: use dense output for each pre-dose sub-segment so
        // obs before every extra-dose time are filled via dopDenseSolout.
        // The final post-dose sub-segment is handled by the main dense call below.
        while (handleExtraDose(neq, ind->BadDose, InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, nx, &istate, op, ind, u_inis, ctx)) {
          if (!isSameTimeDop(ind->extraDoseNewXout, xp)) {
            // Dense dop853 from xp to extraDoseNewXout, filling obs in this range.
            dc.obs_next    = last_key_i + 1;
            dc.segment_end = (need_seg && !rxModelHistRec) ? i : i - 1;
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
            idid = denseSegmentSolve(rx, op, ind, neq, c_dydt, xp,
                                     ind->extraDoseNewXout, yp, &dc, itol, eff);
            neq[0] = eff;
            copyLinCmt(neq, ind, op, yp);
            postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
            xp = ind->extraDoseNewXout;
            if (*rc < 0) {
              localBadSolve = 1;
              break;
            }
          }
          int idx  = ind->idx;
          int ixds = ind->ixds;
          int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
          ind->idx = -1-trueIdx;
          _esHandleEvid(ind->extraDoseEvid[trueIdx], neq[0] + op->extraCmt, neq[0],
                        ind->BadDose, InfusionRate, yp, xout, neq[1], ind);
          idid = 1;
          ind->idx = idx;
          ind->ixds = ixds;
          ind->idxExtra++;
        }

        // Dense segment solve from xp to xout, filling all pending obs via callback.
        // For a key (non-obs) event: obs in segment are slots [last_key_i+1 .. i-1].
        // For last-obs case (need_seg): obs in segment are slots [last_key_i+1 .. i].
        if (!localBadSolve && !isSameTimeDop(xout, xp)) {
          dc.obs_next    = last_key_i + 1;
          // when d/dt() reads lag()/diff()/..., every obs closes its own
          // segment and is left to updateSolve() below: a calc_lhs() in the
          // callback too would move the lag on twice
          dc.segment_end = (need_seg && !rxModelHistRec) ? i : i - 1;

          preSolve(op, ind, xp, xout, yp);
          neq[0] = eff - op->numLin - op->numLinSens - op->numLinCarry;
          // Before the first delay step, evaluate the RHS once so delay()
          // learns the minimum delay used to cap the step size.
          if (ind->delayHistOn && !ind->delayWarmed) {
            std::vector<double> _ddt((size_t)neq[0]);
            c_dydt(neq, xp, yp, _ddt.data());
            ind->delayWarmed = 1;
          }
          idid = denseSegmentSolve(rx, op, ind, neq, c_dydt, xp, xout, yp,
                                   &dc, itol, eff);
          neq[0] = eff;
          copyLinCmt(neq, ind, op, yp);
          postSolve(neq, &idid, rc, &i, yp, err_msg, 4, true, ind, op, rx);
          if (*rc < 0) localBadSolve = 1;
          xp = xout;
        }
      }
    }

    // Handle the key event and updateSolve -- identical to ind_dop0
    if (!localBadSolve) {
      ind->idx = i;
      if (this_evid == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(idid), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        handleSSDelay(neq, ind->BadDose, InfusionRate, ind->dose, yp, xout,
                      xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        xp = xout;
      }
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      // Refresh the cached loop bound: evid_() inside calc_lhs may have pushed
      // events past the original end of the timeline, and this driver's `for`
      // tests against nx rather than ind->n_all_times.
      nx = ind->n_all_times;
      if (_mtime_requeued) i--;
      // a requeued slot re-runs from the state this pass integrated into it,
      // not from the key event before it
      last_key_i = _mtime_requeued ? i + 1 : i;
    } else {
      last_key_i = i;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  // Keep this subject's delay history: the output data frame recalculates lhs
  // after the solve (rxode2_df), so an lhs reading delay() still needs to
  // interpolate it.  rxFreeInd() releases it with the other per-subject
  // buffers; the next solve resets delayHistN and reuses the allocation.
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_dop(rx_solve *rx, int solveid,
                        t_dydt c_dydt, t_update_inis u_inis){
  rx_solving_options *op = rx->op;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;
  // The dense segment path is dop853 + ros4; a composite with any other
  // primary uses the non-dense record loop (rxData.cpp clears useDense for it).
  // the dense path has no tte() hook
  if (op->useDense && (op->stiff2 <= 0 || op->stiff == 0) && rxTteN() + rxCrossN() == 0)
    ind_dop0_dense(rx, op, solveid, neq, c_dydt, u_inis);
  else
    ind_dop0(rx, op, solveid, neq, c_dydt, u_inis);
}

// the dense dop853 loop: dense output without tte()
static inline bool rxUseDenseLoop(rx_solving_options *op) {
  return op->useDense && rxTteN() + rxCrossN() == 0;
}
void par_dop(rx_solve *rx){
  rx_solving_options *op = rx->op;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub); // safe: overflow guard ensures nsim*nsub <= INT_MAX
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  int curTick = 0;
  int cur = 0;
  // dop853 is thread-safe: dop853_ctx_t is stack-allocated per call (no static
  // state); the Fortran methods the generic loop also runs are not
  if (rxFortranMethod(op)) cores = 1;
  int abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++){
    int neq[2];        // per-thread: ind_dop0 writes neq[0] and neq[1]
    neq[0] = op->neq;
    neq[1] = 0;
    int localAbort;
#pragma omp atomic read
    localAbort = abort;
    if (localAbort == 0){
      // rx->ordId walks the subjects most-expensive-first (sortIds), so this
      // loop counts positions; the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      if (rxUseDenseLoop(op)) {
        RX_PAR_SUBJECT(rx, op, _id, ind_dop0_dense(rx, op, _id, neq, dydt, update_inis);)
      } else {
        RX_PAR_SUBJECT(rx, op, _id, ind_dop0(rx, op, _id, neq, dydt, update_inis);)
      }
      if (displayProgress){
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0) // only in master thread!
#endif
          {
            curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
            int localAbort2;
#pragma omp atomic read
            localAbort2 = abort;
            if (localAbort2 == 0){
              if (checkInterrupt()) {
                int newAbort = 1;
#pragma omp atomic write
                abort = newAbort;
              }
            }
          }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1){
    op->abort = 1;
    par_progress(cur, nsolve, curTick, cores, t0, 1);

  } else {
    if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
  }
  if (displayProgress){
    int doIt = isProgSupported();
    if (doIt == -1){
    } else if (isRstudio() || doIt == 0){
      RSprintf("\n");
    } else {
      RSprintf("\r                                                                                \r");
    }
  }
}

double ind_linCmtFH(double h, int i,
                    rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                    t_dydt c_dydt, t_update_inis u_inis) {
  rx_solving_options_ind *ind = &(rx->subjects[_neq[1]]);
  ind->linCmtH = h;
  ind->linCmtHparIndex = i;
  return ind_linCmt0H(rx, op, solveid, _neq, c_dydt, u_inis);
}

// Gill 1983 Chat
static inline double Chat(double phi, double h, double epsA){
  if (phi == 0) return 2*epsA/(h*h);
  return 2*epsA/(h*fabs(phi));
}

static inline double ChatP(double phi, double h, double epsA){
  if (phi == 0) return 4*epsA/(h*h*h);
  return 4*epsA/(h*h*fabs(phi));
}

static inline double Phi(double fp, double f, double fn, double h){
  return (fp-2*f+fn)/(h*h);
}
static inline double phiC(double fp, double fn, double h){
  return (fp-fn)/(2*h);
}
static inline double phiF(double f, double fp, double h){
  return (fp-f)/h;
}
static inline double phiB(double f, double fn, double h){
  return (f-fn)/h;
}


//' @param *hf is the forward difference final estimate
//' @param *hphif is central difference final estimate (when switching from forward to central differences)
//' @param *df is the derivative estimate
//' @param *df2 is the 2nd derivative estimate, useful for pre-conditioning.
//' @param *ef is the err of the final estimate.
//' @param thetaSens is the sensitivity vector
//' @param cpar (integer) is the parameter we are considering
//'
//' @param epsR (err) is the relative error for the problem
//'
//' @param K is the maximum number of iterations before giving up on searching for the best interval.

//' @param fTol gradient error tolerance that
//'     is acceptable before issuing a warning/error about the gradient estimates.
//'
//' @param gillStep When looking for the optimal forward difference
//'     step size, this is This is the step size to increase the
//'     initial estimate by.  So each iteration the new step size =
//'     (prior step size)*gillStep
//'
//' @param gillF This is the f value at the current estimate
//'
//' Returns 1 -- Success
//'         2 -- Large error; Derivative estimate error 50% or more of the derivative
//'         3 -- Function constant or nearly constant for this parameter
//'         4 -- Function odd or nearly linear, df = K, df2 ~ 0
//'         5 -- df2 increases rapidly as h decreases
int gill83linCmt(double *hf, double *hphif, double *df, double *df2, double *ef,
                 int cpar, double epsR, int K, double gillStep,
                 double fTol, double gillF,
                 rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                 t_dydt c_dydt, t_update_inis u_inis) {
  double f , hbar, h0, fp, fn=NA_REAL,
    phif, phib, phic, phicc = 0, phi, Chf, Chb,
    Ch, hs, hphi, hk, tmp, ehat, lasth,
    lastht=NA_REAL, lastfpt=NA_REAL, phict=NA_REAL;
  f = gillF;
  int k = 0;
  double x = _p_linCmtScaleInitPar(cpar);
  // Relative error should be given by the tolerances, I believe.
  double epsA=std::fabs(f)*epsR;
  // FD1: // Initialization
  hbar = 2*(1+std::fabs(x))*sqrt(epsA/(1+std::fabs(f)));
  h0 = gillStep*hbar;
  lasth=h0;
  // theta(cpar, 0) = x + h0;
  fp = ind_linCmtFH(h0, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  // theta(cpar, 0) = x - h0;
  fn = ind_linCmtFH(-h0, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  phif = phiF(f, fp, h0);
  phib = phiB(f, fn, h0);
  phic = phiC(fp, fn, h0);
  phi = Phi(fp, f, fn, h0);

  Chf = Chat(phif, h0, epsA);
  Chb = Chat(phib, h0, epsA);
  Ch  = ChatP(phi, h0, epsA);
  hs  = -1;
  hphi=hbar; // Not defined in Gill, but used for central difference switch if there are problems
  // FD2:  // Decide if to accept the interval
  hk = h0;
  if (max2(Chf, Chb) <= 0.1){
    hs=h0;
  }
  if (0.001 <= Ch && Ch <= 0.1){
    phicc=phic;
    hphi=h0;
    if (fTol != 0 && fabs(phif) < fTol){
      lastfpt = fp;
      phict=phic;
      lastht  = lasth;
    }
    goto FD5;
  }
  if (fTol != 0 && fabs(phif) < fTol){
    lastfpt = fp;
    lastht  = lasth;
    phict=phic;
  }
  if (Ch < 0.001){
    goto FD4;
  }
 FD3: // Increase h
  k++;
  hk=hk*gillStep;
  lasth=hk;
  // Compute the associated finite difference estimates and their
  // relative condition errors.
  // theta(cpar, 0) = x + hk;
  fp = ind_linCmtFH(hk, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  // theta(cpar, 0) = x-hk;
  fn = ind_linCmtFH(-hk, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  phif = phiF(f, fp, hk);
  phib = phiB(f, fn, hk);
  phic = phiC(fp, fn, hk);
  phi = Phi(fp, f, fn, hk);
  Chf = Chat(phif, hk, epsA);
  Chb = Chat(phib, hk, epsA);
  Ch = ChatP(phi, hk, epsA);
  if (hs < 0 && max2(Chf, Chb) <= 0.1){
    hs = hk;
  }
  if (Ch <= 0.1){
    phicc=phic;
    hphi = hk;
    if (fTol != 0 && fabs(phif) < fTol){
      lastfpt = fp;
      lastht  = lasth;
      phict=phic;
    }
    goto FD5;
  }
  if (fTol != 0 && fabs(phif) < fTol){
    lastfpt = fp;
    lastht  = lasth;
    phict=phic;
  }
  if (k == K) goto FD6;
  goto FD3;
 FD4: // Decrease h
  k++;
  hk=hk/gillStep;
  lasth=hk;
  // Compute the associated finite difference estimates and their
  // relative condition errors.
  // theta(cpar, 0) = x + hk;
  fp = ind_linCmtFH(hk, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  // theta(cpar, 0) = x-hk;
  fn = ind_linCmtFH(-hk, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  phif = phiF(f, fp, hk);
  phib = phiB(f, fn, hk);
  tmp=phic;
  phic = phiC(fp, fn, hk);
  phi = Phi(fp, f, fn, hk);
  Chf = Chat(phif, hk, epsA);
  Chb = Chat(phib, hk, epsA);
  Ch = ChatP(phi, hk, epsA);
  if (Ch > .1){
    phicc=tmp;
    hphi=hk*gillStep; // hphi = h_k-1
    if (fTol != 0 && fabs(phif) < fTol){
      lastfpt = fp;
      lastht  = lasth;
      phict=phic;
    }
    goto FD5;
  }
  if (max2(Chf, Chb) <= 0.1){
    hs = hk;
  }
  if (0.001 <= Ch && Ch <= 1){
    hphi = hk;
    if (fTol != 0 && fabs(phif) < fTol){
      lastfpt = fp;
      lastht  = lasth;
      phict=phic;
    }
    goto FD5;
  }
  if (fTol != 0 && fabs(phif) < fTol){
    lastfpt = fp;
    lastht  = lasth;
    phict=phic;
  }
  if (k == K) goto FD6;
  goto FD4;
 FD5: // Compute the estimate of the optimal interval
  *df2 = phi;
  *hf = 2*sqrt(epsA/fabs(phi));
  fp = ind_linCmtFH(*hf, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
  // Restore theta
  // theta(cpar, 0) = x;
  *df = phiF(f, fp, *hf);
  *ef = (*hf)*fabs(phi)/2+2*epsA/(*hf);
  *hphif=hphi;
  ehat = fabs(*df-phicc);
  if (max2(*ef, ehat) <= 0.5*(*df)){
    return 1;
  } else {
    // warning("The finite difference derivative err more than 50%% of the slope; Consider a different starting point.");
    if (!ISNA(lastht)){
      // Could be used;  Stick with the last below Ftol
      // *hf = lasth;
      // fp = lastfp;
      // *df = phiF(f, fp, *hf);
      // *df2=0;
      // // *df = 0.0; // Doesn't move.
      // *hphif=2*(*hf);
      // } else {
      *hf = lastht;
      fp = lastfpt;
      *df = phiF(f, fp, *hf);
      *df2=phic;
      // *df = 0.0; // Doesn't move.
      *hphif=phict;
    }
    return 2;
  }
  //
 FD6: // Check unsatisfactory cases
  if (hs < 0){
    // F nearly constant.
    // Use sqrt(h0) as a last ditch effort.
    *hf = pow(DBL_EPSILON, 0.25);//hbar;
    // *df=phic;
    // theta(cpar, 0) = x + *hf;
    fp = ind_linCmtFH(*hf, cpar, rx, op, solveid, _neq, c_dydt, u_inis);
    *df = phiF(f, fp, *hf);
    *df2=0;
    // *df = 0.0; // Doesn't move.
    *hphif= sqrt(h0);
    // warning("The surface around the initial estimate is nearly constant in one parameter grad=0.  Consider a different starting point.");
    return 3;
  }
  if (Ch > 0.1){ // Odd or nearly linear.
    *hf = h0;
    *df = phic;
    *df2 = 0;
    *ef = 2*epsA/(*hf);
    *hphif=hphi;
    // warning("The surface odd or nearly linear for one parameter; Check your function.");
    return 4;
  }
  // f'' is increasing rapidly as h decreases
  *hf = h0;
  *df = phic;
  *df2 = phi;
  *hphif=hphi;
  *ef = (*hf)*fabs(phi)/2+2*epsA/(*hf);
  // warning("The surface around the initial estimate is highly irregular in at least one parameter.  Consider a different starting point.");
  return 5;
}


void gillForwardH(rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
 t_dydt c_dydt, t_update_inis u_inis) {
  double f0 = ind_linCmtFH(0.0, -1, rx, op, solveid, _neq, c_dydt, u_inis);
  double hf=0, hphif=0, df=0, df2=0, ef=0;
  int N = _p_linCmtScaleInitN();
  rx_solving_options_ind *ind = &(rx->subjects[_neq[1]]);
  double *hh = ind->linH;

  for (int i = 0; i < N; i++) {
    if (_p_linCmtZeroJac(i)) {
      hh[i] = 0.0;
      continue;
    }
    gill83linCmt(&hf, &hphif, &df, &df2, &ef,
                 i, rx->linCmtGillRtol, rx->linCmtGillK, rx->linCmtGillStep,
                 rx->linCmtGillFtol, f0, rx, op, solveid, _neq, c_dydt, u_inis);
    hh[i] = hf;
  }
}

double shiRF(double &h,
             double ef,
             int &idx,
             double &f0, double &f1, double &l, double &u,
             bool &finiteF1, bool &finiteF4,
             rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
             t_dydt c_dydt, t_update_inis u_inis) {
  // Eigen::Matrix<double, Eigen::Dynamic, 1> tp4 = thetaIn;
  // Eigen::Matrix<double, Eigen::Dynamic, 1> tp1 = thetaIn;
  // tp4[idx] += 4*h;
  // tp1[idx] += h;
  // f1 = fdoubleh(tp1);
  f1 = ind_linCmtFH(h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteF1 = std::isfinite(f1);
  if (!finiteF1) {
    finiteF4 = true;
    return -1.0;
  }
  double f4 = ind_linCmtFH(4*h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteF4 = std::isfinite(f4);
  if (!finiteF4) {
    return -1.0;
  }
  // REprintf("f0 = %f f1 = %f f4 = %f\n", f0, f1, f4);
  return abs(f4-4*f1+3*f0)/(8.0*ef);
}

double shi21Forward(double &h,
                    double &f0,
                    // arma::vec &gr,
                    int idx,
                    double ef,
                    double rl,
                    double ru,
                    int maxiter,
                    rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                    t_dydt c_dydt, t_update_inis u_inis) {
  // Algorithm 2.1 in paper
  // q=2, alpha=4, r=3
  // s = 0, 1
  // w = -1, 1
  if (h == 0) {
    // 2/sqrt(3) = 1.154700538379251684162
    h = 1.154700538379251684162 * sqrt(ef);
  } else {
    h = fabs(h);
  }
  double l = 0, u = R_PosInf, rcur = NA_REAL;
  double f1;
  double lasth = h;
  int iter=0;
  bool finiteF1 = true, finiteF4 = true, calcGrad = false;
  while(true) {
    iter++;
    if (iter > maxiter) {
      h = lasth;
      break;
    }
    rcur = shiRF(h, ef, idx, f0, f1, l, u,
                 finiteF1, finiteF4, rx, op, solveid, _neq,
                 c_dydt, u_inis);
    if (rcur == -1) {
      if (!finiteF1) {
        // hnew = t + 2.5*hold
        h = 0.5*h;
        continue;
      }
      h = 3.5*h;

      if (!calcGrad) {
        lasth = h;
        // gr = (f1-f0)/h;
      }
      continue;
    } else {
      lasth = h;
      // gr = (f1-f0)/h;
    }
    if (rcur < rl) {
      l = h;
    } else if (rcur > ru) {
      u = h;
    } else {
      break;
    }
    if (!R_finite(u)) {
      h = 4.0*h;
    } else if (l == 0) {
      h = h/4.0;
    } else {
      h = (l + u)/2.0;
    }
  }
  return h;
}

void shi21ForwardH(rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                   t_dydt c_dydt, t_update_inis u_inis) {
  double h = 0.0;
  double f0 = ind_linCmtFH(0.0, -1, rx, op, solveid, _neq, c_dydt, u_inis);
  int N = _p_linCmtScaleInitN();
  rx_solving_options_ind *ind = &(rx->subjects[_neq[1]]);
  double *hh = ind->linH;
  for (int i = 0; i < N; i++) {
    if (_p_linCmtZeroJac(i)) {
      hh[i] = 0.0;
      continue;
    }
    h = 0.0;
    hh[i] = shi21Forward(h, f0, i,
                         rx->linCmtShiErr,
                         1.5,
                         6.0,
                         rx->linCmtShiMax,
                         rx, op, solveid, _neq,
                         c_dydt, u_inis);
  }
}

// reached only through nlmixr2est's ind_solve(), via setupLinH()
double shiRC(double &h, double ef,
             int &idx,
             double &fp1, double &fm1,
             double &l, double &u,
             bool &finiteFp1, bool &finiteFp3,
             bool &finiteFm1, bool &finiteFm3,
             rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
             t_dydt c_dydt, t_update_inis u_inis) {
  // tp3(idx)  += 3*h;
  // tp1(idx)  += h;
  // tm3(idx)  -= 3*h;
  // tm1(idx)  -= h;
  fp1 = ind_linCmtFH(h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteFp1 = std::isfinite(fp1);
  if (!finiteFp1) {
    finiteFm1 = true;
    finiteFp3 = true;
    finiteFm3 = true;
    return -1.0;
  }
  fm1 = ind_linCmtFH(-h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteFm1 = std::isfinite(fm1);
  if (!finiteFm1) {
    finiteFp3 = true;
    finiteFm3 = true;
    return -1.0;
  }
  double fp3 = ind_linCmtFH(3*h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteFp3 = std::isfinite(fp3);
  if (!finiteFp3) {
    return -1.0;
  }
  double fm3 = ind_linCmtFH(-3*h, idx, rx, op, solveid, _neq, c_dydt, u_inis);
  finiteFm3 = std::isfinite(fm3);
  if (!finiteFm3) {
    return -1.0;
  }
  return abs(fp3-3*fp1+3*fm1-fm3)/(8.0*ef);
}

double shi21Central(double &h,
                    double &f0, int idx,
                    double ef, double rl, double ru, double nu,
                    int maxiter,
                    rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                    t_dydt c_dydt, t_update_inis u_inis) {
  // Algorithm 3.1
  // weights = -0.5, 0.5
  // s = -1, 1
  // Equation 3.3
  //
  if (h == 0.0) {
    h = pow(3.0*ef, 0.3333333333333333333333);
  } else {
    h = fabs(h);
  }
  double l = 0, u = R_PosInf, rcur = NA_REAL;
  double hlast = h;

  double fp1;
  double fm1;

  int iter=0;
  bool finiteFp1 = true, finiteFp3 = true,
    finiteFm1=true, finiteFm3=true, calcGrad=false;
  while(true) {
    iter++;
    if (iter > maxiter) {
      h=hlast;
      break;
    }
    rcur = shiRC(h, ef, idx, fp1, fm1, l, u,
                 finiteFp1, finiteFp3, finiteFm1, finiteFm3,
                 rx, op, solveid, _neq, c_dydt, u_inis);
    // Need f1 from shiRF to compute forward difference
    if (rcur == -1.0) {
      if (!finiteFp1) {
        // hnew*3 = hold*0.5
        h = h*0.5/3.0;
        continue;
      } else if (!finiteFm1) {
        if (!calcGrad) {
          // forward difference
          calcGrad = true;
          // gr = (fp1-f0)/h;
        }
        h = h*0.5/3.0;
        continue;
      }
      // hnew*3 = hold*2
      h = h*2.0/3.0;
      if (!calcGrad) {
        // central difference
        calcGrad = true;
        // gr = (fp1-fm1)/(2*h);
        hlast = h;
      }
      continue;
    } else {
      calcGrad = true;
      // gr = (fp1-fm1)/(2*h);
      hlast = h;
    }
    if (rcur < rl) {
      l = h;
    } else if (rcur > ru) {
      u = h;
    } else {
      break;
    }
    if (!R_finite(u)) {
      h = nu*h;
    } else if (l == 0) {
      h = h/nu;
    } else {
      h = (l + u)/2.0;
    }
  }
  return h;
}

void shi21CentralH(rx_solve *rx, rx_solving_options *op, int solveid, int *_neq,
                   t_dydt c_dydt, t_update_inis u_inis) {
  double h = 0.0;
  double f0 = ind_linCmtFH(0.0, -1, rx, op, solveid, _neq, c_dydt, u_inis);
  int N = _p_linCmtScaleInitN();
  rx_solving_options_ind *ind = &(rx->subjects[_neq[1]]);
  double *hh = ind->linH;
  for (int i = 0; i < N; i++) {
    if (_p_linCmtZeroJac(i)) {
      hh[i] = 0.0;
      continue;
    }
    h = 0.0;
    hh[i] = shi21Central(h, f0, i,
                         rx->linCmtShiErr,
                         1.5,
                         4.5,
                         3.0,
                         rx->linCmtShiMax,
                         rx, op, solveid, _neq,
                         c_dydt, u_inis);
  }
}


void setupLinH(rx_solve *rx, int solveid,
               t_dydt dydt, t_update_inis u_inis) {
  // normally already resolved at the control read (rxData.cpp); same rule here
  // so an ind_solve() caller that set rx->sensType itself agrees.
  rx->sensType = linCmtSensResolveAuto(rx->sensType, rx->ndiff,
                                       rx->linCmtNcmt, rx->linCmtOral0);
  rx_solving_options *op = &op_global;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = solveid;
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  double *hh = ind->linH;
  if (ind->linCmtHparIndex == -3) return; // already setup
  if (linCmtSensIsAD(rx->sensType)) {
    // AD Jacobians (forward-mode fvar 3/30, reverse-mode 31) are exact and
    // never read ind->linH, so skip the finite-difference step-size estimation
    // (shi21ForwardH/gillForwardH) -- it would run a base solve plus several
    // probe solves per parameter that the AD path discards.
    std::fill_n(ind->linH, 7, rx->sensH);
    ind->linCmtH = NA_REAL;
    ind->linCmtHparIndex = -3;
    return;
  }
  switch (rx->sensType) {
  case 1: // forward; shi difference
    shi21ForwardH(rx, op, solveid, neq, dydt, u_inis);
    break;
  case 2: // central; shi
    shi21CentralH(rx, op, solveid, neq, dydt, u_inis);
    break;
  case 4: // 5-point endpoint difference; shi
    shi21CentralH(rx, op, solveid, neq, dydt, u_inis);
    for (int i = 0; i < 7; i++) {
      hh[i] /= 4;
    }
    break;
  case 7: // 3 pt forward, gill
  case 6: // forward difference with gill H est
    gillForwardH(rx, op, solveid, neq, dydt, u_inis);
    break;
  case 8: // 5-point endpoint; Gill
    gillForwardH(rx, op, solveid, neq, dydt, u_inis);
    for (int i = 0; i < 7; i++) {
      hh[i] /= 4;
    }
    break;
  default: // all the rest are constant
    std::fill_n(ind->linH, 7, rx->sensH);
    break;
  }
  ind->linCmtH = NA_REAL;
  ind->linCmtHparIndex = -3;
}

// This is used by focei to optimize per individual
static void ind_solve0(rx_solve *rx, unsigned int cid,
                       t_dydt_liblsoda dydt_lls,
                       t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                       t_dydt c_dydt, t_update_inis u_inis,
                       int jt) {
  // par_progress_1=0;
  // _isRstudio = isRstudio();
  // setRstudioPrint(_isRstudio);
  // rxt.t0 = clock();
  // rxt.cores = 1;
  // rxt.n = 100;
  // rxt.d = 0;
  // rxt.cur = 0;
  // assignFuns();
  rx_solving_options *op = rx->op;
  if (op->neq !=  0) {
    if (rx->linB == 1) {
      // Setup H
      setupLinH(rx, cid, c_dydt, u_inis);
    }
    // A per-individual neqOverride (nlmixr2est solving a narrower peer model
    // in this solve) goes to the ODE branch, except when it drops only the
    // carry states of a pure linCmt() model (indIsPureLinCmt()).
    if (indIsPureLinCmt(&(rx->subjects[cid]), op)) {
      // This only is linear compartment solving
      ind_linCmt(rx, cid, c_dydt, u_inis);
      return;
    } else if (rxTteN() > 0 ||
               (rxCrossN() > 0 && (dydt_lls == dydt_liblsoda || c_dydt == dydt ||
                                   rxBaseMethod(op) == 2))) {
      // tte() simulation and threshold crossings: see par_solve().  A caller's
      // other model takes the crossing loops only with liblsoda, the one that
      // integrates the functions it is handed
      if (rxBaseMethod(op) == 2) {
        ind_liblsoda(rx, cid, dydt_lls, u_inis);
      } else {
        ind_dop(rx, cid, c_dydt, u_inis);
      }
      return;
    } else if (op->stiff2 > 0 && op->stiff != 0 && op->stiff < 200) {
      // AutoSwitch composite whose primary is not dop853.  Its own driver knows
      // nothing about op->stiff2, so it would silently run as the plain
      // primary on the main timeline while the steady-state leg switched --
      // one solve, two behaviors.  Route it through the generic record loop,
      // which solves each interval with the primary and falls back to the
      // stiff secondary.  The 2xx discrete-adjoint family has its own
      // composite scheme (rk4s.cpp) and is left to it.
      ind_dop(rx, cid, c_dydt, u_inis);
      return;
    } else {
      switch (op->stiff){
      case 3:
        ind_indLin(rx, cid, u_inis);
        break;
      case 2:
        ind_liblsodaOrKeep(rx, cid, dydt_lls, c_dydt, u_inis);
        break;
      case 1:
        ind_lsoda(rx,cid, dydt_lsoda, u_inis, jdum, jt);
        break;
      case 5:
        ind_rkf78(rx, cid, c_dydt, u_inis);
        break;
      case 6:
        ind_rk4(rx, cid, c_dydt, u_inis);
        break;
      case 206: // rk4s      -- discrete-adjoint RK4
      case 239: // eulers    -- discrete-adjoint forward Euler
      case 240: // midpoints -- discrete-adjoint explicit midpoint
      case 241: // heuns     -- discrete-adjoint Heun
      case 243: // rk3s      -- discrete-adjoint Kutta RK3
      case 210: // dop5s     -- discrete-adjoint adaptive Dormand-Prince 5(4)
      case 225: // rk43s     -- discrete-adjoint adaptive Runge-Kutta 4(3)
      case 200: // dop853s   -- discrete-adjoint adaptive Dormand-Prince 8(5,3)
      case 207: // ck54s     -- discrete-adjoint adaptive Cash-Karp 5(4)
      case 265: // bs32s     -- discrete-adjoint adaptive Bogacki-Shampine 3(2)
      case 227: // vern65s   -- discrete-adjoint adaptive Verner 6(5)
      case 228: // vern76s   -- discrete-adjoint adaptive Verner 7(6)
      case 229: // dop87s    -- discrete-adjoint adaptive Prince-Dormand 8(7)
      case 226: // dop54s/dp54s -- discrete-adjoint adaptive Dormand-Prince 5(4)
      case 230: // vern98s   -- discrete-adjoint adaptive Verner 9(8)
      case 205: // f78s      -- discrete-adjoint adaptive Fehlberg 7(8)
      case 213: // ros4s     -- discrete-adjoint Rosenbrock (stiff)
      case 236: // radauiia5s -- discrete-adjoint Radau IIA 5th (stiff)
      case 233: // backwardEulers -- discrete-adjoint implicit Euler (stiff)
      case 234: // gauss6s   -- discrete-adjoint Gauss-Legendre 6th (stiff)
      case 238: // sdirk43s  -- discrete-adjoint SDIRK 5-stage order 3 (stiff)
      case 235: // iiic6s    -- discrete-adjoint Lobatto IIIC 6th (stiff)
      case 231: // ros43s    -- discrete-adjoint GRK4A Rosenbrock 4th (stiff)
      case 232: // ros6s     -- discrete-adjoint ROW6A Rosenbrock 6th (stiff)
      case 237: // geng5s    -- discrete-adjoint Geng5 fully-implicit 5th (stiff)
      case 267: // f45s
      case 268: // t54s
      case 270: // pp54s
      case 271: // pp54bs
      case 272: // bs54s
      case 273: // ss54s
      case 274: // dp65s
      case 275: // c65s
      case 276: // tp64s
      case 277: // v65rs
      case 279: // dverk65s
      case 280: // tf65s
      case 281: // tp75s
      case 283: // tmy7ss
      case 284: // v76rs
      case 285: // ss76s
      case 286: // v78s
      case 287: // dverk78s
      case 288: // dp85s
      case 289: // tp86s
      case 290: // v87es
      case 291: // v87rs
      case 292: // ev87s
      case 293: // k87s
      case 295: // v89s
      case 296: // t98as
      case 297: // v98rs
      case 298: // s98s
      case 300: // c108s
      case 301: // b109s
      case 302: // s1110as
      case 304: // o129s
      case 282: // tmy7adj
        ind_rk4s(rx, cid, c_dydt, u_inis);
        break;
      case 221: // cvodesadj -- CVODES adjoint sensitivities (self-managed primal)
        ind_cvodesadj(rx, cid, c_dydt, u_inis);
        break;
      case 202: // liblsodaadj -- exact discrete adjoint of liblsoda's multistep map
        ind_liblsodaadj(rx, cid, dydt_lls, c_dydt, u_inis);
        break;
      case 208: // abs -- discrete-adjoint Adams-Bashforth
        ind_ab_adj(rx, cid, c_dydt, u_inis);
        break;
      case 7:
        ind_ck54(rx, cid, c_dydt, u_inis);
        break;
      case 8:
        ind_ab(rx, cid, c_dydt, u_inis);
        break;
      case 9:
        ind_abm(rx, cid, c_dydt, u_inis);
        break;
      case 10:
        ind_dop5(rx, cid, c_dydt, u_inis);
        break;
      case 11:
        ind_bs(rx, cid, c_dydt, u_inis);
        break;
      case 13:
        ind_ros4(rx, cid, c_dydt, u_inis);
        break;
      case 14:
        ind_iem(rx, cid, c_dydt, u_inis);
        break;
      case 15:
        ind_sem(rx, cid, c_dydt, u_inis);
        break;
      case 16:
        ind_sb3a(rx, cid, c_dydt, u_inis);
        break;
      case 17:
        ind_sb3am4(rx, cid, c_dydt, u_inis);
        break;
      case 18:
        ind_vv(rx, cid, c_dydt, u_inis);
        break;
      case 19:
        ind_mm(rx, cid, c_dydt, u_inis);
        break;
      case 20:
        ind_em(rx, cid, c_dydt, u_inis);
        break;
      case 21:
        ind_cvode(rx, cid, u_inis);
        break;
      case 22:
        ind_trapz(rx, cid, c_dydt, u_inis);
        break;
      case 23:
        ind_ssp3(rx, cid, c_dydt, u_inis);
        break;
      case 24:
        ind_rkf32(rx, cid, c_dydt, u_inis);
        break;
      case 25:
        ind_rk43(rx, cid, c_dydt, u_inis);
        break;
      case 26:
        ind_dop54(rx, cid, c_dydt, u_inis);
        break;
      case 27:
        ind_vern65(rx, cid, c_dydt, u_inis);
        break;
      case 28:
        ind_vern76(rx, cid, c_dydt, u_inis);
        break;
      case 29:
        ind_dop87(rx, cid, c_dydt, u_inis);
        break;
      case 30:
        ind_vern98(rx, cid, c_dydt, u_inis);
        break;
      case 31: ind_grk4a(rx, cid, c_dydt, u_inis); break;
      case 32: ind_ros6(rx, cid, c_dydt, u_inis); break;
      case 108: ind_ros54p(rx, cid, c_dydt, u_inis); break;
      case 110: case 111: case 112: case 113: case 114: ind_gpu(rx, cid, c_dydt, u_inis); break;
      case 33: ind_backwardEuler(rx, cid, c_dydt, u_inis); break;
      case 34: ind_gauss6(rx, cid, c_dydt, u_inis); break;
      case 35: ind_iiic6(rx, cid, c_dydt, u_inis); break;
      case 36: ind_radauiia5(rx, cid, c_dydt, u_inis); break;
      case 37: ind_geng5(rx, cid, c_dydt, u_inis); break;
      case 38: ind_sdirk43(rx, cid, c_dydt, u_inis); break;
      case 39: ind_euler(rx, cid, c_dydt, u_inis); break;
      case 40: ind_midpoint(rx, cid, c_dydt, u_inis); break;
      case 41: ind_heun(rx, cid, c_dydt, u_inis); break;
      case 42: ind_rkssp22(rx, cid, c_dydt, u_inis); break;
      case 43: ind_rk3(rx, cid, c_dydt, u_inis); break;
      case 44: ind_rkssp53(rx, cid, c_dydt, u_inis); break;
      case 45: ind_rks4(rx, cid, c_dydt, u_inis); break;
      case 46: ind_rkr4(rx, cid, c_dydt, u_inis); break;
      case 47: ind_rkls44(rx, cid, c_dydt, u_inis); break;
      case 48: ind_rkls54(rx, cid, c_dydt, u_inis); break;
      case 49: ind_rkssp54(rx, cid, c_dydt, u_inis); break;
      case 50: ind_rks5(rx, cid, c_dydt, u_inis); break;
      case 51: ind_rk5(rx, cid, c_dydt, u_inis); break;
      case 52: ind_rkc5(rx, cid, c_dydt, u_inis); break;
      case 53: ind_rkl5(rx, cid, c_dydt, u_inis); break;
      case 54: ind_rklk5a(rx, cid, c_dydt, u_inis); break;
      case 55: ind_rklk5b(rx, cid, c_dydt, u_inis); break;
      case 56: ind_rkb6(rx, cid, c_dydt, u_inis); break;
      case 57: ind_rk7(rx, cid, c_dydt, u_inis); break;
      case 58: ind_rk8_10(rx, cid, c_dydt, u_inis); break;
      case 59: ind_rkcv8(rx, cid, c_dydt, u_inis); break;
      case 60: ind_rk8_12(rx, cid, c_dydt, u_inis); break;
      case 61: ind_rks10(rx, cid, c_dydt, u_inis); break;
      case 62: ind_rkz10(rx, cid, c_dydt, u_inis); break;
      case 63: ind_rko10(rx, cid, c_dydt, u_inis); break;
      case 64: ind_rkh10(rx, cid, c_dydt, u_inis); break;
      case 65: ind_rkbs32(rx, cid, c_dydt, u_inis); break;
      case 66: ind_rkssp43(rx, cid, c_dydt, u_inis); break;
      case 67: ind_rkf45(rx, cid, c_dydt, u_inis); break;
      case 68: ind_rkt54(rx, cid, c_dydt, u_inis); break;
      case 69: ind_rks54(rx, cid, c_dydt, u_inis); break;
      case 70: ind_rkpp54(rx, cid, c_dydt, u_inis); break;
      case 71: ind_rkpp54b(rx, cid, c_dydt, u_inis); break;
      case 72: ind_rkbs54(rx, cid, c_dydt, u_inis); break;
      case 73: ind_rkss54(rx, cid, c_dydt, u_inis); break;
      case 74: ind_rkdp65(rx, cid, c_dydt, u_inis); break;
      case 75: ind_rkc65(rx, cid, c_dydt, u_inis); break;
      case 76: ind_rktp64(rx, cid, c_dydt, u_inis); break;
      case 77: ind_rkv65r(rx, cid, c_dydt, u_inis); break;
      case 78: ind_rkv65(rx, cid, c_dydt, u_inis); break;
      case 79: ind_dverk65(rx, cid, c_dydt, u_inis); break;
      case 80: ind_rktf65(rx, cid, c_dydt, u_inis); break;
      case 81: ind_rktp75(rx, cid, c_dydt, u_inis); break;
      case 82: ind_rktmy7(rx, cid, c_dydt, u_inis); break;
      case 83: ind_rktmy7s(rx, cid, c_dydt, u_inis); break;
      case 84: ind_rkv76r(rx, cid, c_dydt, u_inis); break;
      case 85: ind_rkss76(rx, cid, c_dydt, u_inis); break;
      case 86: ind_rkv78(rx, cid, c_dydt, u_inis); break;
      case 87: ind_dverk78(rx, cid, c_dydt, u_inis); break;
      case 88: ind_rkdp85(rx, cid, c_dydt, u_inis); break;
      case 89: ind_rktp86(rx, cid, c_dydt, u_inis); break;
      case 90: ind_rkv87e(rx, cid, c_dydt, u_inis); break;
      case 91: ind_rkv87r(rx, cid, c_dydt, u_inis); break;
      case 92: ind_rkev87(rx, cid, c_dydt, u_inis); break;
      case 93: ind_rkk87(rx, cid, c_dydt, u_inis); break;
      case 94: ind_rkf89(rx, cid, c_dydt, u_inis); break;
      case 95: ind_rkv89(rx, cid, c_dydt, u_inis); break;
      case 96: ind_rkt98a(rx, cid, c_dydt, u_inis); break;
      case 97: ind_rkv98r(rx, cid, c_dydt, u_inis); break;
      case 98: ind_rks98(rx, cid, c_dydt, u_inis); break;
      case 99: ind_rkf108(rx, cid, c_dydt, u_inis); break;
      case 100: ind_rkc108(rx, cid, c_dydt, u_inis); break;
      case 101: ind_rkb109(rx, cid, c_dydt, u_inis); break;
      case 102: ind_rks1110a(rx, cid, c_dydt, u_inis); break;
      case 103: ind_rkf1210(rx, cid, c_dydt, u_inis); break;
      case 104: ind_rko129(rx, cid, c_dydt, u_inis); break;
      case 105: ind_rkf1412(rx, cid, c_dydt, u_inis); break;
      case 106: ind_lsode(rx, cid); break;
      case 107: ind_bdf(rx, cid); break;

      case 0:
        ind_dop(rx, cid, c_dydt, u_inis);
        break;
      }
    }
  }
  iniSubject(cid, 1, &(rx->subjects[cid]), op, rx, u_inis);
  par_progress_0=0;
}

// The model a dydt stands for: the by-name dispatcher is the installed model, and the model rxSolve_() replaced with
// its Jacobian model (same layout, rxJacFor()) is that Jacobian model, the installed one.
static inline t_dydt rxEsModelOf(t_dydt f) {
  if (f == dydt) return dydt_global;
  if (f != NULL && f == rxJacSrcDydt) return dydt_global;
  return f;
}

// 1 when the model ind_solve() integrates (c_dydt) is neither the model the installed event-sensitivity shape was
// loaded for (_rxEsOwner) nor the one whose jump tables are installed (dydtEs, which rxUpdateFuns() sets for a
// same-layout peer a caller set up after loading the shape)
static inline int rxEsIsForeign(t_dydt c_dydt) {
  if (!_rxEsActive) return 0;
  t_dydt solved = rxEsModelOf(c_dydt);
  if (solved == NULL) return 0;
  t_dydt owner = rxEsModelOf(_rxEsOwner != NULL ? _rxEsOwner : dydt);
  t_dydt tables = rxEsModelOf(dydtEs);
  if (owner == NULL && tables == NULL) return 0;
  return (solved != owner && solved != tables) ? 1 : 0;
}

// ind_solve0() for a caller outside par_solve(): nothing it throws goes further.  On the main thread ind_solve() raises
// the error itself.  In a caller's own parallel region it stays recorded for the main thread, which raises it when its
// loop ends (par_solve() or the caller's own rxParErrRaise()).
static void ind_solve0_caught(rx_solve *rx, unsigned int cid, t_dydt_liblsoda dydt_lls, t_dydt_lsoda_dum dydt_lsoda,
                              t_jdum_lsoda jdum, t_dydt c_dydt, t_update_inis u_inis, int jt) {
  if (!omp_in_parallel()) rxParErrClear();
  RX_PAR_SUBJECT(rx, rx->op, cid, ind_solve0(rx, cid, dydt_lls, dydt_lsoda, jdum, c_dydt, u_inis, jt);)
}

// True when a caller's callback differs from the installed model's.
static inline bool rxIsPeerDydt(t_dydt f) {
  return f != NULL && f != dydt && f != dydt_global;
}
static inline bool rxIsPeerLsoda(t_dydt_lsoda_dum f) {
  return f != NULL && f != dydt_lsoda_dum && f != dydt_lsoda_dum_global;
}
static inline t_dydt_liblsoda rxPeerLls(t_dydt_liblsoda f) {
  return (f != NULL && f != dydt_liblsoda) ? f : NULL;
}

// One subject's solve for a caller outside par_solve() (nlmixr2est's inner
// problem), which flushes the aggregator itself: a failure's reasons are
// pushed with the subject named, whichever thread solved it.
static void ind_solve_impl(rx_solve *rx, unsigned int cid,
                           t_dydt_liblsoda dydt_lls,
                           t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                           t_dydt c_dydt, t_update_inis u_inis,
                           int jt, const rx_peer_fns *peer);
static void ind_solve_swap(rx_solve *rx, unsigned int cid,
                          t_dydt_liblsoda dydt_lls,
                          t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                          t_dydt c_dydt, t_update_inis u_inis,
                          int jt) {
  // Route the by-name `dydt` / `dydt_lsoda_dum` (steady state, single-interval
  // solves) to this subject's model when it is not the installed one.  Each
  // callback is checked on its own, and a nested call always sets both so it
  // never inherits the outer call's model.
  t_dydt prevDydt = rxDydtSwap;
  t_dydt_lsoda_dum prevLsoda = rxDydtLsodaSwap;
  // the installed event-sensitivity shape acts only on the model it belongs to
  const int prevForeign = _rxEsForeign;
  _rxEsForeign = rxEsIsForeign(c_dydt);
  t_dydt_liblsoda prevLls = rxDydtLlsSwap;
  int prevBand[3] = {rxBandSwapMl, rxBandSwapMu, rxBandSwapN};
  rxDydtLlsSwap = rxPeerLls(dydt_lls);
  t_update_inis prevInis = rxInisSwap;
  rxInisSwap = u_inis;
  bool swapD = rxIsPeerDydt(c_dydt);
  bool swapL = rxIsPeerLsoda(dydt_lsoda);
  bool swap = swapD || swapL || rxDydtSwapDepth > 0;
  // a peer uses its own registered band (rxSetModelBand())
  rxBandSwapSet(swapD ? c_dydt : NULL);
  if (swap) {
    rxDydtSwap = swapD ? c_dydt : NULL;
    rxDydtLsodaSwap = swapL ? dydt_lsoda : NULL;
    rxDydtSwapDepth++;
    rxDydtSwapN.fetch_add(1, std::memory_order_relaxed);
  }
  // a mixed linCmt() + ODE peer reads its linCmt tail: complete the drivers' vector
  t_dydt c_dydt0 = (swapD && op_global.numLin > 0) ? rxDydtSwapState : c_dydt;
  ind_solve0_caught(rx, cid, dydt_lls, dydt_lsoda, jdum, c_dydt0, u_inis, jt);
  if (swap) {
    rxDydtSwapDepth--;
    rxDydtSwapN.fetch_sub(1, std::memory_order_relaxed);
    rxDydtSwap = prevDydt;
    rxDydtLsodaSwap = prevLsoda;
  }
  _rxEsForeign = prevForeign;
  rxDydtLlsSwap = prevLls;
  rxInisSwap = prevInis;
  rxBandSwapMl = prevBand[0];
  rxBandSwapMu = prevBand[1];
  rxBandSwapN = prevBand[2];
  rx_solving_options_ind *ind = &(rx->subjects[cid]);
  if (ind->err != 0) rxSolveErrPush(ind->id, ind->err, ind->errExt);
  rxSolveDiagPush(ind->id);
  rxParErrRaiseSerial();
}

// The lhs row of a peer wider than the pool's: ind_solve_peer() points ind->lhs at a per-thread buffer
// of the peer's width for the solve.  A buffer is replaced by a larger one, never freed, so a pointer an
// error exit left in ind->lhs stays valid.
static double *rxPeerLhsBuf(int n) {
  static thread_local double *buf = NULL;
  static thread_local int bufN = 0;
  if (n > bufN) {
    buf = (double*) rxMemCalloc(fixed, (size_t)n, sizeof(double));
    bufN = buf == NULL ? 0 : n;
  }
  return buf;
}

// The solve's function table with the peer's own dosing modifiers and modeled-time function in place.
static void rxPeerFnsFill(rx_fn_pointers *tab, rx_solve *rx, const rx_peer_fns *peer) {
  *tab = rx->fns;
  if (peer->fns.f != NULL) tab->f = peer->fns.f;
  if (peer->fns.lag != NULL) tab->lag = peer->fns.lag;
  if (peer->fns.rate != NULL) tab->rate = peer->fns.rate;
  if (peer->fns.dur != NULL) tab->dur = peer->fns.dur;
  if (peer->fns.mtime != NULL) tab->mtime = peer->fns.mtime;
}

// The forward-sensitivity layout of the model solved: the peer's own, the globals for the installed model,
// else dense.  Both point into the cached layout (never freed), so a longjmp leaves no dangling pointer.
static void rxSetSolveLayout(const rx_peer_fns *peer, bool other) {
  if (peer != NULL && peer->state != NULL && peer->nState > 0) {
    const void *pl = rxSensLayPeer(peer->state, peer->nState);
    rxSsLayTls = pl;
    rxLsodaLayTls = rxSensLayLsoda(pl);
    rxRos4LayTls = rxSensLayRos4(pl);
  } else if (other) {
    rxSsLayTls = rxSensLayNone();
    rxLsodaLayTls = &rxLsodaNoLay;
    rxRos4LayTls = rxRos4NoLay;
  } else {
    // the installed model, also inside a peer's solve: never the outer peer's layout
    rxSsLayTls = NULL;
    rxLsodaLayTls = NULL;
    rxRos4LayTls = NULL;
  }
}

// another model than the installed one, by any of its right-hand sides (as ind_solve_swap() swaps them)
static inline bool rxIsPeerRhs(t_dydt_liblsoda dydt_lls, t_dydt_lsoda_dum dydt_lsoda, t_dydt c_dydt) {
  return rxIsPeerDydt(c_dydt) || rxIsPeerLsoda(dydt_lsoda) || rxPeerLls(dydt_lls) != NULL;
}

// The row width of a peer with its own output function, else 0
static inline int rxPeerStoreWidth(const rx_peer_fns *peer) {
  return peer != NULL && peer->calc_lhs != NULL && peer->nlhs > 0 ? peer->nlhs : 0;
}

// ind_solve() for the model `peer` describes (NULL: the installed one, as ind_solve() always did).
// Like the right-hand side, a peer's dosing modifiers, modeled-time function and per-record output
// function are the peer's own for this subject's solve and put back after it; a nested call always
// sets all of them, so it never inherits the outer call's model.
static void ind_solve_impl(rx_solve *rx, unsigned int cid,
                           t_dydt_liblsoda dydt_lls,
                           t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                           t_dydt c_dydt, t_update_inis u_inis,
                           int jt, const rx_peer_fns *peer) {
  rx_solving_options_ind *ind = &(rx->subjects[cid]);
  rxLhsStoreDrop(cid);
  rx_fn_pointers *prevTab = rxPeerFnsTls;
  t_calc_lhs prevLhs = rxCalcLhsSwap;
  const int prevStoreNlhs = rxPeerStoreNlhs;
  rxPeerStoreNlhs = rxPeerStoreWidth(peer);
  double *prevLhsRow = ind->lhs;
  double *prevLhsTls = rxPeerLhsTls;
  const int prevCmtOwn = ind->cmtOwn;
  const bool prevSplitOn = rxPeerSplitOn;
  const int *prevSplit = rxPeerSplit;
  const int prevSplitN = rxPeerSplitN;
  static thread_local rx_fn_pointers tab;
  bool lhsSwapped = false;   // ind->lhs points at the peer's own row until the solve is done
  const rxLsodaLay *prevLay = rxLsodaLayTls;
  const int *prevRosLay = rxRos4LayTls;
  const void *prevSsLay = rxSsLayTls;
  rxSetSolveLayout(peer, rxIsPeerRhs(dydt_lls, dydt_lsoda, c_dydt));
  bool noRow = false;   // no memory for the peer's lhs row: the solve fails, the pool's row is too short for it
  if (peer != NULL) {
    rxPeerFnsFill(&tab, rx, peer);
    rxPeerFnsTls = &tab;
    rxPeerSplitOn = true;
    rxPeerSplit = peer->splitBolus;
    rxPeerSplitN = peer->splitBolus != NULL && peer->splitBolusN > 0 ? peer->splitBolusN : 0;
    rxCalcLhsSwap = (peer->calc_lhs != NULL && peer->calc_lhs != calc_lhs_global) ? peer->calc_lhs : NULL;
    if (rxCalcLhsSwap != NULL && rx->op != NULL && peer->nlhs > rx->op->nlhs) {
      double *w = rxPeerLhsBuf(peer->nlhs);
      if (w != NULL) { ind->lhs = w; rxPeerLhsTls = w; lhsSwapped = true; } else noRow = true;
    } else {
      rxPeerLhsTls = NULL;
    }
  } else {
    rxPeerSplitOn = false;
    rxPeerFnsTls = NULL;
    rxCalcLhsSwap = NULL;
    rxPeerLhsTls = NULL;
  }
  ind->fns = rxPeerFnsTls != NULL ? rxPeerFnsTls : &(rx->fns);
  ind->cmtOwn = peer != NULL ? peer->cmtOwn : 0;
  if (noRow) {
    ind->rc[0] = -2019;
    rx->op->badSolve = 1;
  } else {
    ind_solve_swap(rx, cid, dydt_lls, dydt_lsoda, jdum, c_dydt, u_inis, jt);
  }
  rxPeerFnsTls = prevTab;
  rxCalcLhsSwap = prevLhs;
  rxPeerStoreNlhs = prevStoreNlhs;
  rxPeerLhsTls = prevLhsTls;
  // a row the solve set up itself (the current thread's slice) stays: the caller goes on with it
  if (lhsSwapped) ind->lhs = prevLhsRow;
  ind->cmtOwn = prevCmtOwn;
  rxPeerSplitOn = prevSplitOn;
  rxPeerSplit = prevSplit;
  rxPeerSplitN = prevSplitN;
  rxLsodaLayTls = prevLay;
  rxRos4LayTls = prevRosLay;
  rxSsLayTls = prevSsLay;
  ind->fns = prevTab != NULL ? prevTab : &(rx->fns);
}

extern "C" void ind_solve(rx_solve *rx, unsigned int cid,
                          t_dydt_liblsoda dydt_lls,
                          t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                          t_dydt c_dydt, t_update_inis u_inis,
                          int jt) {
  ind_solve_impl(rx, cid, dydt_lls, dydt_lsoda, jdum, c_dydt, u_inis, jt, NULL);
}

extern "C" void ind_solve_peer(rx_solve *rx, unsigned int cid,
                               t_dydt_liblsoda dydt_lls,
                               t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                               t_dydt c_dydt, t_update_inis u_inis,
                               int jt, const rx_peer_fns *peer) {
  ind_solve_impl(rx, cid, dydt_lls, dydt_lsoda, jdum, c_dydt, u_inis, jt, peer);
}

extern "C" void setRxThreadId(int id);
extern "C" int rxSolveIsSetup(void);
extern "C" void freeIndLinExpCache(void);

// The loop below walks POSITIONS; `ind_solve()` takes a SUBJECT ID.  rxode2
// itself leaves `rx->ordId` the identity, but the mapping is the convention
// every `par_*()` loop follows and the reason `ind_solve` takes an id at all.
static inline int rxDriveTeamId(rx_solve *rx, int pos) {
  return (rx->ordId == NULL) ? pos : rx->ordId[pos] - 1;
}

// Position-weighted sum of every solved value, so a test can compare what a
// drive actually WROTE.  Re-running `rxSolve()` cannot do that job: it frees
// and rebuilds the solve first, so it would compare two fresh solves and never
// look at the drive's output at all.  Weighted rather than plain so a pair of
// values swapped between rows does not cancel.
//
// Two things this must NOT do, both of which would let a broken cache pass:
//
//   * read what this drive did not write.  A subject that aborts stops writing,
//     and the tail of `ind->solve` then still holds the PREVIOUS solve's
//     correct values -- so an exponential wrong enough to abort on row one
//     would checksum exactly as the good solve before it did.
//   * depend on a driver's error bookkeeping to know how far it got.
//     `solvedIdx` is not a reliable bound for that: an `iniSubject` failure
//     returns before it is even reset, leaving the previous solve's value, and
//     a driver that breaks out of its record loop leaves it one short or one
//     long depending on where it broke.
//
// Hence `rxDriveTeamZeroSolve` below: the region is cleared before the drive,
// so whatever the checksum reads was written by THIS drive or is a zero where
// the drive stopped -- either way it is the drive's own output and nothing
// else's.  `solvedIdx`, `rc` and `err` still go into the sum, and `errN` counts
// the failed subjects, so a caller can assert that every subject finished.
static long rxDriveTeamRows(rx_solving_options_ind *ind) {
  long rows = (long)ind->n_all_times;
  if (rows > (long)ind->solveAllocN) rows = (long)ind->solveAllocN;
  return (rows < 0) ? 0 : rows;
}

static void rxDriveTeamZeroSolve(rx_solve *rx, int nsolve) {
  rx_solving_options *op = rx->op;
  for (int pos = 0; pos < nsolve; pos++) {
    rx_solving_options_ind *ind = &(rx->subjects[rxDriveTeamId(rx, pos)]);
    if (ind->solve == NULL) continue;
    long n = rxDriveTeamRows(ind) * (long)rxEffNeq(ind, op);
    if (n > 0) memset(ind->solve, 0, (size_t)n * sizeof(double));
  }
}

static double rxDriveTeamChecksum(rx_solve *rx, int nsolve, int *errN) {
  rx_solving_options *op = rx->op;
  double acc = 0.0;
  long k = 0;
  *errN = 0;
  for (int pos = 0; pos < nsolve; pos++) {
    rx_solving_options_ind *ind = &(rx->subjects[rxDriveTeamId(rx, pos)]);
    int rc = (ind->rc == NULL) ? 0 : ind->rc[0];
    if (rc != 0 || ind->err != 0) (*errN)++;
    acc += (double)ind->solvedIdx + 7.0*(double)rc + 13.0*(double)ind->err;
    if (ind->solve == NULL) continue;
    long n = rxDriveTeamRows(ind) * (long)rxEffNeq(ind, op);
    for (long j = 0; j < n; j++, k++) acc += ind->solve[j] * (double)(k + 1);
  }
  return acc;
}

// Re-solve the global solve the way an ESTIMATION package does, for the tests
// (issue #1302).  An `rxSolve()` is not the drive pattern in doubt: a fit never
// re-enters `rxSolve_`, so nothing re-sizes the thread pools between its
// iterations, and it runs `ind_solve()` from a team rxode2 did not create --
// which is why the exponential cache could plausibly have been sized once,
// cleared, and then never consulted for a whole fit.  This is nlmixr2est's loop
// (`odeSwap.cpp`'s `odeSwapSolveId`) reduced to its essentials, including the
// `setRxThreadId()` every one of its parallel regions does.
//
// `nThreads` is CLAMPED to `op->cores` because that is the contract every
// caller of `ind_solve()` owes rxode2: `op->cores` is the width of the team,
// the per-thread pools are sized to it, and nothing may run wider (see
// `rx_get_thread()` in rxomp.h and `_setIndPointersByThread`).  A driver here
// that ignored it would not be testing rxode2, it would be testing what happens
// when the contract is broken -- which is a data race on the solve state, not a
// property of the exponential cache.  So this mirrors a driver that honors it,
// and `clearExpCache` reaches the cache's no-slot fallback the legitimate way:
// every thread is ownerless because the pool is empty, not because it is short.
//
// Nothing but the tests may drive this, so it is a `.Call` and not a
// pointer-table entry.
extern "C" SEXP _rxode2_rxIndLinDriveTeam(SEXP nThreadsS, SEXP clearExpCacheS) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(REALSXP, 3));
  SEXP nm  = rx_protect.protect(Rf_allocVector(STRSXP, 3));
  SET_STRING_ELT(nm, 0, Rf_mkChar("nsolve"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("checksum"));
  SET_STRING_ELT(nm, 2, Rf_mkChar("errN"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  REAL(ret)[0] = REAL(ret)[1] = REAL(ret)[2] = 0.0;
  rx_solve *rx = getRxSolve_();
  // Refuse a freed solve.  `rx->subjects` survives `rxSolveFree()` (it points at
  // `inds_global`) and `rx->nsub` is left stale, so without this the loop would
  // re-solve subjects whose arrays have already been released.
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL ||
      rxSolveIsSetup() == 0) {
    return ret;
  }
  rx_solving_options *op = rx->op;
  int nt = Rf_asInteger(nThreadsS);
  if (nt < 1) nt = 1;
  if (op->cores > 0 && nt > op->cores) nt = op->cores;
  int nsolve = (int)(rx->nsim * rx->nsub);
  if (nsolve <= 0) return ret;
  if (Rf_asLogical(clearExpCacheS) == TRUE) freeIndLinExpCache();
  // Clear what the drive is about to write, so the checksum below reads this
  // drive's output and never the last one's.
  rxDriveTeamZeroSolve(rx, nsolve);
  rxParErrClear();  // raise only this drive's errors below
  // Bind the model's functions once, serially, exactly as the external driver's
  // setup does -- `ind_indLin`'s own bind is skipped under a team on purpose.
  assignFuns();
#ifdef _OPENMP
#pragma omp parallel num_threads(nt)
  {
    setRxThreadId(omp_get_thread_num());
#pragma omp for schedule(static)
    for (int solveid = 0; solveid < nsolve; solveid++) {
      ind_solve(rx, (unsigned int)rxDriveTeamId(rx, solveid), dydt_liblsoda,
                dydt_lsoda_dum, jdum_lsoda, dydt, update_inis, global_jt);
    }
    setRxThreadId(-1);
  }
#else
  for (int solveid = 0; solveid < nsolve; solveid++) {
    ind_solve(rx, (unsigned int)rxDriveTeamId(rx, solveid), dydt_liblsoda,
              dydt_lsoda_dum, jdum_lsoda, dydt, update_inis, global_jt);
  }
#endif
  rxParErrRaise();
  int errN = 0;
  REAL(ret)[0] = (double) nsolve;
  REAL(ret)[1] = rxDriveTeamChecksum(rx, nsolve, &errN);
  REAL(ret)[2] = (double) errN;
  return ret;
}

// Test hook: solve every subject of the current solve with a PEER model's
// functions (its rxModelVars() `mv`, state count `neqS`, parameters in the
// same order), the way nlmixr2est's odeSwapSolveInd() does, refusing a peer
// rxPeerSolvable() refuses.  Returns time, evid and the states of every row,
// with the peer's right-hand-side calls as attribute "dadt".
// Nothing but the tests drives this.  withState: through ind_solve_peer() with the peer's state names (its own
// sensitivity layout) and nothing else of the peer's.
static SEXP rxPeerSolveTest0(SEXP mv, SEXP neqS, bool withState) {
  rxProtect rx_protect;
  rx_solve *rx = getRxSolve_();
  int pn = Rf_asInteger(neqS);
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL ||
      rxSolveIsSetup() == 0 || pn < 0 || pn > rx->op->neq) {
    return R_NilValue;
  }
  if (!rxPeerSolvable(mv, pn)) {
    (Rf_error)("the peer's linCmt() layout differs from the installed model's");
  }
  SEXP trans = VECTOR_ELT(mv, RxMv_trans);
  const char *lib = CHAR(STRING_ELT(trans, 0));
  t_dydt p_dydt = (t_dydt) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 3)));
  t_update_inis p_inis = (t_update_inis) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 8)));
  t_dydt_lsoda_dum p_lsoda = (t_dydt_lsoda_dum) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 9)));
  t_jdum_lsoda p_jdum = (t_jdum_lsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 10)));
  t_dydt_liblsoda p_lls = (t_dydt_liblsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 13)));
  int p_jt = (strcmp(CHAR(STRING_ELT(trans, 1)), "fulluser") == 0) ? 1 : 2;
  int nsolve = (int)(rx->nsim * rx->nsub);
  int nrow = 0;
  for (int j = 0; j < nsolve; j++) nrow += rx->subjects[j].n_all_times;
  SEXP ret = rx_protect.protect(Rf_allocVector(REALSXP, (R_xlen_t)nrow * (pn + 2)));
  double *out = REAL(ret);
  assignFuns();
  SEXP st = VECTOR_ELT(mv, RxMv_state);
  std::vector<const char*> stN((size_t)Rf_length(st));
  for (int i = 0; i < Rf_length(st); i++) stN[(size_t)i] = CHAR(STRING_ELT(st, i));
  rx_peer_fns peer;
  memset(&peer, 0, sizeof(peer));
  peer.state = stN.data();
  peer.nState = (int)stN.size();
  peer.splitBolus = rx->splitBolus;
  peer.splitBolusN = rx->splitBolusN;
  int r = 0;
  double dadt = 0.0;
  for (int j = 0; j < nsolve; j++) {
    rx_solving_options_ind *ind = &(rx->subjects[j]);
    ind->neqOverride = pn;
    int dadt0 = ind->dadt_counter[0];
    if (withState) {
      ind_solve_peer(rx, (unsigned int)j, p_lls, p_lsoda, p_jdum, p_dydt, p_inis, p_jt, &peer);
    } else {
      ind_solve(rx, (unsigned int)j, p_lls, p_lsoda, p_jdum, p_dydt, p_inis, p_jt);
    }
    dadt += ind->dadt_counter[0] - dadt0;
    rx_solving_options *op = rx->op;
    for (int i = 0; i < ind->n_all_times; i++, r++) {
      out[r] = ind->timeThread[ind->ix[i]];
      out[nrow + r] = (double) getEvid(ind, ind->ix[i]);
      double *yp = getSolve(i);
      for (int k = 0; k < pn; k++) out[(R_xlen_t)(k + 2) * nrow + r] = yp[k];
    }
    ind->neqOverride = -1;
  }
  SEXP dim = rx_protect.protect(Rf_allocVector(INTSXP, 2));
  INTEGER(dim)[0] = nrow;
  INTEGER(dim)[1] = pn + 2;
  Rf_setAttrib(ret, R_DimSymbol, dim);
  // the peer's right-hand-side calls
  Rf_setAttrib(ret, Rf_install("dadt"), rx_protect.protect(Rf_ScalarReal(dadt)));
  return ret;
}
extern "C" SEXP _rxode2_rxPeerSolveTest(SEXP mv, SEXP neqS) { return rxPeerSolveTest0(mv, neqS, false); }
extern "C" SEXP _rxode2_rxPeerSolveStateTest(SEXP mv, SEXP neqS) { return rxPeerSolveTest0(mv, neqS, true); }

extern "C" void par_solve(rx_solve *rx) {
  rxParErrClear();
  _rxLhsStoreGen++; // rows from an earlier solve are not this one's
  _isRstudio = isRstudio();
  setRstudioPrint(_isRstudio);
  par_progress_1=0;
  rxt.t0 = clock();
  rxt.cores = 1;
  rxt.n = 100;
  rxt.d = 0;
  rxt.cur = 0;
  assignFuns();
  rx_solving_options *op = rx->op;
  // The extra-dosing pools are indexed by the solving thread id, bounded by
  // op->cores; they are first sized from omp_get_max_threads(), which honors
  // OMP_NUM_THREADS.  Grow them here so a solve that asks for more cores than
  // OMP_NUM_THREADS cannot write off their ends (heap corruption).
  ensureExtraDosingC(op->cores);
  if (op->neq != 0) {
    if (rx->linB == 1) {
      // Setup H
    }
    if (op->neq == op->numLinSens + op->numLin + op->numLinCarry) {
      // This only is linear compartment solving
      par_linCmt(rx);
    } else {
#ifdef _OPENMP
      int cores = op->cores;
#else
      int cores = 1;
#endif
      int etaCores = cores;
      // DLSODA/DLSODE backends are intentionally single-threaded (COMMON blocks).
      // Keep ETA pre-generation single-threaded too for these methods on Windows.
      if (op->stiff == 1 || op->stiff == 106 || op->stiff == 107) {
        etaCores = 1;
      }
      // Pre-generate all eta draws before the parallel loop.
      // simeta() reads from the buffer instead of calling rxRmvnA() per subject.
      rxPreGenEta(rx, etaCores);
      // See ind_solve: a composite whose primary is not dop853 runs the generic
      // record loop, the only main-timeline driver that knows about
      // op->stiff2.  Dispatching on -1 then skips the per-method switch (which
      // has no default) without skipping the teardown below it.
      int _dispatch = op->stiff;
      if (rxTteN() + rxCrossN() > 0) {
        // tte() simulation and threshold crossings run in the two record loops
        // with their hook: the liblsoda loop, and the generic loop for every
        // other method
        if (rxBaseMethod(op) == 2) {
          par_liblsoda(rx);
        } else {
          par_dop(rx);
        }
        _dispatch = -1;
      } else if (op->stiff2 > 0 && op->stiff != 0 && op->stiff < 200) {
        par_dop(rx);
        _dispatch = -1;
      }
      switch(_dispatch){
      case 3:
        par_indLin(rx);
        break;
      case 2:
        par_liblsoda(rx);
        break;
      case 4:
        par_liblsodaR(rx);
        break;
      case 1:
        // lsoda
        par_lsoda(rx);
        break;
      case 5:
        // rkf78
        par_rkf78(rx);
        break;
      case 6:
        // rk4
        par_rk4(rx);
        break;
      case 206: // rk4s -- discrete-adjoint RK4
      case 239: // eulers
      case 240: // midpoints
      case 241: // heuns
      case 243: // rk3s
      case 210: // dop5s
      case 225: // rk43s
      case 200: // dop853s
      case 207: // ck54s
      case 265: // bs32s
      case 227: // vern65s
      case 228: // vern76s
      case 229: // dop87s
      case 226: // dop54s/dp54s
      case 230: // vern98s
      case 205: // f78s
      case 213: // ros4s
      case 236: // radauiia5s
      case 233: // backwardEulers
      case 234: // gauss6s
      case 238: // sdirk43s
      case 235: // iiic6s
      case 231: // ros43s
      case 232: // ros6s
      case 237: // geng5s
      case 267: // f45s
      case 268: // t54s
      case 270: // pp54s
      case 271: // pp54bs
      case 272: // bs54s
      case 273: // ss54s
      case 274: // dp65s
      case 275: // c65s
      case 276: // tp64s
      case 277: // v65rs
      case 279: // dverk65s
      case 280: // tf65s
      case 281: // tp75s
      case 283: // tmy7ss
      case 284: // v76rs
      case 285: // ss76s
      case 286: // v78s
      case 287: // dverk78s
      case 288: // dp85s
      case 289: // tp86s
      case 290: // v87es
      case 291: // v87rs
      case 292: // ev87s
      case 293: // k87s
      case 295: // v89s
      case 296: // t98as
      case 297: // v98rs
      case 298: // s98s
      case 300: // c108s
      case 301: // b109s
      case 302: // s1110as
      case 304: // o129s
      case 282: // tmy7adj
        par_rk4s(rx);
        break;
      case 221: // cvodesadj
        par_cvodesadj(rx);
        break;
      case 202: // liblsodaadj
        par_liblsodaadj(rx);
        break;
      case 208: // abs
        par_ab_adj(rx);
        break;
      case 7:
        // ck54
        par_ck54(rx);
        break;
      case 8:
        par_ab(rx);
        break;
      case 9:
        par_abm(rx);
        break;
      case 10:
        par_dop5(rx);
        break;
      case 11:
        par_bs(rx);
        break;
      case 13:
        par_ros4(rx);
        break;
      case 14:
        par_iem(rx);
        break;
      case 15:
        par_sem(rx);
        break;
      case 16:
        par_sb3a(rx);
        break;
      case 17:
        par_sb3am4(rx);
        break;
      case 18:
        par_vv(rx);
        break;
      case 19:
        par_mm(rx);
        break;
      case 20:
        par_em(rx);
        break;
      case 21:
        par_cvode(rx);
        break;
      case 22:
        par_trapz(rx);
        break;
      case 23:
        par_ssp3(rx);
        break;
      case 24:
        par_rkf32(rx);
        break;
      case 25:
        par_rk43(rx);
        break;
      case 26:
        par_dop54(rx);
        break;
      case 27:
        par_vern65(rx);
        break;
      case 28:
        par_vern76(rx);
        break;
      case 29:
        par_dop87(rx);
        break;
      case 30:
        par_vern98(rx);
        break;
      case 31: par_grk4a(rx); break;
      case 32: par_ros6(rx); break;
      case 108: par_ros54p(rx); break;
      case 110: case 111: case 112: case 113: case 114: par_gpu(rx); break;
      case 33: par_backwardEuler(rx); break;
      case 34: par_gauss6(rx); break;
      case 35: par_iiic6(rx); break;
      case 36: par_radauiia5(rx); break;
      case 37: par_geng5(rx); break;
      case 38: par_sdirk43(rx); break;
      case 39: par_euler(rx); break;
      case 40: par_midpoint(rx); break;
      case 41: par_heun(rx); break;
      case 42: par_rkssp22(rx); break;
      case 43: par_rk3(rx); break;
      case 44: par_rkssp53(rx); break;
      case 45: par_rks4(rx); break;
      case 46: par_rkr4(rx); break;
      case 47: par_rkls44(rx); break;
      case 48: par_rkls54(rx); break;
      case 49: par_rkssp54(rx); break;
      case 50: par_rks5(rx); break;
      case 51: par_rk5(rx); break;
      case 52: par_rkc5(rx); break;
      case 53: par_rkl5(rx); break;
      case 54: par_rklk5a(rx); break;
      case 55: par_rklk5b(rx); break;
      case 56: par_rkb6(rx); break;
      case 57: par_rk7(rx); break;
      case 58: par_rk8_10(rx); break;
      case 59: par_rkcv8(rx); break;
      case 60: par_rk8_12(rx); break;
      case 61: par_rks10(rx); break;
      case 62: par_rkz10(rx); break;
      case 63: par_rko10(rx); break;
      case 64: par_rkh10(rx); break;
      case 65: par_rkbs32(rx); break;
      case 66: par_rkssp43(rx); break;
      case 67: par_rkf45(rx); break;
      case 68: par_rkt54(rx); break;
      case 69: par_rks54(rx); break;
      case 70: par_rkpp54(rx); break;
      case 71: par_rkpp54b(rx); break;
      case 72: par_rkbs54(rx); break;
      case 73: par_rkss54(rx); break;
      case 74: par_rkdp65(rx); break;
      case 75: par_rkc65(rx); break;
      case 76: par_rktp64(rx); break;
      case 77: par_rkv65r(rx); break;
      case 78: par_rkv65(rx); break;
      case 79: par_dverk65(rx); break;
      case 80: par_rktf65(rx); break;
      case 81: par_rktp75(rx); break;
      case 82: par_rktmy7(rx); break;
      case 83: par_rktmy7s(rx); break;
      case 84: par_rkv76r(rx); break;
      case 85: par_rkss76(rx); break;
      case 86: par_rkv78(rx); break;
      case 87: par_dverk78(rx); break;
      case 88: par_rkdp85(rx); break;
      case 89: par_rktp86(rx); break;
      case 90: par_rkv87e(rx); break;
      case 91: par_rkv87r(rx); break;
      case 92: par_rkev87(rx); break;
      case 93: par_rkk87(rx); break;
      case 94: par_rkf89(rx); break;
      case 95: par_rkv89(rx); break;
      case 96: par_rkt98a(rx); break;
      case 97: par_rkv98r(rx); break;
      case 98: par_rks98(rx); break;
      case 99: par_rkf108(rx); break;
      case 100: par_rkc108(rx); break;
      case 101: par_rkb109(rx); break;
      case 102: par_rks1110a(rx); break;
      case 103: par_rkf1210(rx); break;
      case 104: par_rko129(rx); break;
      case 105: par_rkf1412(rx); break;
      case 106: par_lsode(rx); break;
      case 107: par_bdf(rx); break;
      case 0:
        // dop
        par_dop(rx);
        break;
      }
      rxEtaPreDeactivate();
    }
  } else {
    // Pure-LHS (neq==0) models: the ODE solve block is skipped entirely.
    // Call iniSubject for every subject so that:
    //   (1) _setIndPointersByThread sets ind->timeThread (non-NULL invariant
    //       that rxode2_df relies on), and
    //   (2) sortInd initialises ix[] (required for correct event iteration
    //       in rxode2_df).
    // rxSolveFree() at the start of rxSolve_ clears timeThread for any
    // subject that previously owned its allocation, so this loop is the
    // only place those pointers are restored before output creation.
    uint32_t nsubAll = (uint32_t)rx->nsub * rx->nsim;
    for (uint32_t _sid = 0; _sid < nsubAll; _sid++) {
      iniSubject((int)_sid, 1, &rx->subjects[_sid], op, rx, update_inis);
    }
  }
  // No subject is in flight once the solve returns, so drop each thread's
  // current-individual pointer.  Otherwise a downstream atolRtolFactorC_()
  // call made between solves would pin its sticky factor on whichever subject
  // that thread happened to solve last.  nlmixr2est's retry loop is unaffected:
  // it relaxes right after its own ind_solve(), which does not come through
  // here.
  if (inds_threadCur != NULL) {
    for (int _t = inds_threadCurN; _t--;) inds_threadCur[_t] = NULL;
  }
  // an error a subject recorded inside the loop (rxParErrSet()): raised here,
  // on the main thread, once every thread is out of the loop
  rxParErrRaise();
  // Each failed subject's reasons, pushed here on the main thread, so every
  // subject is named whichever thread solved it.
  uint32_t nsubErr = (uint32_t)rx->nsub * rx->nsim;
  for (uint32_t _sid = 0; _sid < nsubErr; _sid++) {
    rx_solving_options_ind *_indErr = &rx->subjects[_sid];
    if (_indErr->err != 0) rxSolveErrPush(_indErr->id, _indErr->err, _indErr->errExt);
    rxSolveDiagPush(_indErr->id);
  }
  /* Standalone rxSolve users see one summary line per call instead of a
     flood. nlmixr2est does not enter through par_solve for inner iterations
     (it calls ind_solve per subject) and flushes from its own iteration
     printout -- so this flush will not interfere with that aggregation. */
  rxSolveWarnFlush(5);
  par_progress_0=0;
}

rx_solve *_globalRx = NULL;

extern "C" void rxode2_assign_rx(rx_solve *rx){
  _globalRx=rx;
}

extern "C" double rxLhsP(int i, rx_solve *rx, unsigned int id){
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  rx_solving_options *op = &op_global;
  if (i < op->nlhs){
    return(ind->lhs[i]);
  } else {
    if (omp_in_parallel()) {
      rxParErrSet(RXPE_FREE | RXPE_NILCALL,
                  "Trying to access an equation that isn't calculated. lhs(%d/%d); id: %s\n", i, op->nlhs, getId(id));
      return NA_REAL;
    }
    rxSolveFreeC();
    (Rf_errorcall)(R_NilValue, "Trying to access an equation that isn't calculated. lhs(%d/%d); id: %s\n",i, op->nlhs, getId(id));
  }
  return 0;
}

#undef min
#undef max
#include "implicit_euler_rxode2.h"
#define IN_PAR_SOLVE
#include "rkf78.cpp"
#include "rk4.cpp"
#include "rxAdjComp.h"
#include "rk4s.cpp"
#include "cvodes_adjoint.cpp"   // CVODES ASA adjoint-sensitivity driver
#include "lsoda_adjoint.cpp"    // exact discrete-adjoint of liblsoda's multistep map
#include "ck54.cpp"
#include "ab.cpp"
#include "ab_adjoint.cpp"      // discrete-adjoint of Adams-Bashforth (abs, 208)
#include "abm.cpp"
#include "dop5.cpp"
#include "bs.cpp"
#include "ros4.cpp"
#include "iem.cpp"
#include "sem.cpp"
#include "sb3a.cpp"
#include "sb3am4.cpp"
#include "vv.cpp"
#include "mm.cpp"
#include "em.cpp"
#include "cvode.cpp"
#include "cvode_dense.cpp"
#include "trapz.cpp"
#include "ssp3.cpp"
#include "rkf32.cpp"
#include "rk43.cpp"
#include "dop54.cpp"
#include "vern65.cpp"
#include "vern76.cpp"
#include "dop87.cpp"
#include "vern98.cpp"
#include "grk4a.cpp"
#include "implicit_solvers.cpp"
#include "gpu_solve.cpp"
#include "euler.cpp"
#include "midpoint.cpp"
#include "heun.cpp"
#include "rkssp22.cpp"
#include "rk3.cpp"
#include "rkssp53.cpp"
#include "rks4.cpp"
#include "rkr4.cpp"
#include "rkls44.cpp"
#include "rkls54.cpp"
#include "rkssp54.cpp"
#include "rks5.cpp"
#include "rk5.cpp"
#include "rkc5.cpp"
#include "rkl5.cpp"
#include "rklk5a.cpp"
#include "rklk5b.cpp"
#include "rkb6.cpp"
#include "rk7.cpp"
#include "rk8_10.cpp"
#include "rkcv8.cpp"
#include "rk8_12.cpp"
#include "rks10.cpp"
#include "rkz10.cpp"
#include "rko10.cpp"
#include "rkh10.cpp"
#include "rkbs32.cpp"
#include "rkssp43.cpp"
#include "rkf45.cpp"
#include "rkt54.cpp"
#include "rks54.cpp"
#include "rkpp54.cpp"
#include "rkpp54b.cpp"
#include "rkbs54.cpp"
#include "rkss54.cpp"
#include "rkdp65.cpp"
#include "rkc65.cpp"
#include "rktp64.cpp"
#include "rkv65r.cpp"
#include "rkv65.cpp"
#include "dverk65.cpp"
#include "rktf65.cpp"
#include "rktp75.cpp"
#include "rktmy7.cpp"
#include "rktmy7s.cpp"
#include "rkv76r.cpp"
#include "rkss76.cpp"
#include "rkv78.cpp"
#include "dverk78.cpp"
#include "rkdp85.cpp"
#include "rktp86.cpp"
#include "rkv87e.cpp"
#include "rkv87r.cpp"
#include "rkev87.cpp"
#include "rkk87.cpp"
#include "rkf89.cpp"
#include "rkv89.cpp"
#include "rkt98a.cpp"
#include "rkv98r.cpp"
#include "rks98.cpp"
#include "rkf108.cpp"
#include "rkc108.cpp"
#include "rkb109.cpp"
#include "rks1110a.cpp"
#include "rkf1210.cpp"
#include "rko129.cpp"
#include "rkf1412.cpp"

////////////////////////////////////////////////////////////////////////
// Deferred index errors from inside a parallel region (see rx2api.c)
////////////////////////////////////////////////////////////////////////
// The recording lives here, not beside the accessors, because Makevars.in puts
// $(SHLIB_OPENMP_CXXFLAGS) on PKG_CXXFLAGS only: rx2api.c is C, so _OPENMP is
// not defined there and it can neither ask omp_in_parallel() nor open a
// critical section.  It calls these.
static char _rxApiErrMsg[512];
static int _rxApiErrSet = 0;

extern "C" int rxInParallel(void) {
#ifdef _OPENMP
  return omp_in_parallel();
#else
  return 0;
#endif
}

// First writer wins.  Only ever reached on the error path, so the critical
// section costs nothing that matters and an interleaved message would.
extern "C" void rxApiErrRecord(const char *msg) {
#ifdef _OPENMP
#pragma omp critical(rxApiErr)
#endif
  {
    if (!_rxApiErrSet) {
      snprintf(_rxApiErrMsg, sizeof(_rxApiErrMsg), "%s", msg);
      _rxApiErrSet = 1;
    }
  }
}

extern "C" int rxApiErrPendingImpl(void) {
  return _rxApiErrSet;
}

// Hand back the recorded message and clear, so the caller can raise it.  NULL
// when nothing is pending.
extern "C" const char *rxApiErrTakeImpl(void) {
  if (!_rxApiErrSet) return NULL;
  _rxApiErrSet = 0;
  return _rxApiErrMsg;
}

// Test hook: call an accessor with a deliberately out-of-range index, from
// inside a parallel region when asked to.  That is the case the deferring
// exists for and the one case that cannot be provoked from R any other way --
// every ordinary path reaches these accessors with an index its own loop bound
// already made valid.  Returns TRUE when an error is pending afterwards.
extern "C" SEXP _rxode2_rxApiErrTest_(SEXP inParallelS) {
  int inParallel = Rf_asLogical(inParallelS) == TRUE;
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->subjects == NULL) {
    Rf_error("[rxApiErrTest]: needs a populated solve");
  }
  rx_solving_options_ind *ind = getSolvingOptionsInd(rx, 0);
  const int bad = -1;   // never valid
  if (inParallel) {
#ifdef _OPENMP
#pragma omp parallel num_threads(2)
    {
#pragma omp for
      for (int i = 0; i < 2; ++i) {
        (void)getIndIx(ind, bad);
      }
    }
#else
    (void)getIndIx(ind, bad);
#endif
  } else {
    (void)getIndIx(ind, bad);
  }
  return Rf_ScalarLogical(rxApiErrPendingImpl());
}

// For unit tests: push a line, then run par_solve() on the last set-up solve,
// as SAEM does between its subjects' own ind_solve() calls.  par_solve()'s
// flush prints the line only if par_solve() keeps what was pushed before it.
extern "C" SEXP _rxTestParSolveAfterPush(void) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL ||
      rxSolveIsSetup() == 0) {
    return R_NilValue;
  }
  rxSolveWarnPush(-1, "rxTest -- pushed before par_solve()");
  par_solve(rx);
  return R_NilValue;
}

// Solve every subject through ind_solve_peer() with a peer model's (its
// rxModelVars() `mv`, same states and parameters) output function and width
static void rxTestLhsStorePeerSolve(rx_solve *rx, SEXP mv) {
  SEXP trans = VECTOR_ELT(mv, RxMv_trans);
  const char *lib = CHAR(STRING_ELT(trans, 0));
  t_dydt p_dydt = (t_dydt) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 3)));
  t_update_inis p_inis = (t_update_inis) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 8)));
  t_dydt_lsoda_dum p_lsoda = (t_dydt_lsoda_dum) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 9)));
  t_jdum_lsoda p_jdum = (t_jdum_lsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 10)));
  t_dydt_liblsoda p_lls = (t_dydt_liblsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 13)));
  int p_jt = (strcmp(CHAR(STRING_ELT(trans, 1)), "fulluser") == 0) ? 1 : 2;
  rx_peer_fns peer;
  memset(&peer, 0, sizeof(peer));
  peer.calc_lhs = (t_calc_lhs) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 5)));
  peer.nlhs = Rf_length(VECTOR_ELT(mv, RxMv_lhs));
  peer.splitBolus = rx->splitBolus;
  peer.splitBolusN = rx->splitBolusN;
  assignFuns();
  for (int j = 0; j < rx->nsim * rx->nsub; j++) {
    ind_solve_peer(rx, (unsigned int)j, p_lls, p_lsoda, p_jdum, p_dydt, p_inis, p_jt, &peer);
  }
}

// Test hook for the lhs store (slots 147-148), called through the pointer table
// as a downstream package calls it: on the current (setup-only) solve, set the
// store to `on` (unless NA), solve `nsolve` times, then once more as the peer `peerS`
// (unless NULL) and return list(nlhs, rows, evid, trans) with each subject's stored
// rows (NULL when not stored), record evids and, under on == 2, transform values.
extern "C" SEXP _rxTestLhsStore(SEXP ptrs, SEXP onS, SEXP nsolveS, SEXP peerS) {
  int (*set)(rx_solve *, int) = (int (*)(rx_solve *, int)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 147));
  const double *(*get)(rx_solve *, int, int *) =
    (const double *(*)(rx_solve *, int, int *)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 148));
  rx_solve *rx = getRxSolve_();
  int on = Rf_asInteger(onS), nlhs = -1;
  if (on != NA_INTEGER) nlhs = set(rx, on); // NA leaves the store as the setup left it
  for (int k = Rf_asInteger(nsolveS); k-- > 0; ) par_solve(rx);
  if (!Rf_isNull(peerS)) rxTestLhsStorePeerSolve(rx, peerS);
  int n = rx->nsub * rx->nsim;
  rxProtect rx_protect;
  SEXP rows = rx_protect.protect(Rf_allocVector(VECSXP, n));
  SEXP evid = rx_protect.protect(Rf_allocVector(VECSXP, n));
  SEXP tr = rx_protect.protect(Rf_allocVector(VECSXP, n));
  for (int id = 0; id < n; ++id) {
    rx_solving_options_ind *ind = &(rx->subjects[id]);
    int nr = ind->n_all_times, w = 0;
    SEXP ev = rx_protect.protect(Rf_allocVector(INTSXP, nr));
    for (int j = 0; j < nr; ++j) INTEGER(ev)[j] = getEvid(ind, ind->ix[j]);
    SET_VECTOR_ELT(evid, id, ev);
    const double *s = get(rx, id, &w);
    if (s == NULL) continue;
    SEXP m = rx_protect.protect(Rf_allocMatrix(REALSXP, nr, w));
    for (int j = 0; j < nr; ++j) {
      for (int c = 0; c < w; ++c) REAL(m)[j + (size_t)c * nr] = s[(size_t)j * w + c];
    }
    SET_VECTOR_ELT(rows, id, m);
    if (on != 2) continue;
    SEXP t = rx_protect.protect(Rf_allocMatrix(REALSXP, nr, 4));
    const double *x = s + (size_t)nr * w;
    for (int j = 0; j < nr; ++j) {
      for (int c = 0; c < 4; ++c) REAL(t)[j + (size_t)c * nr] = x[(size_t)j * 4 + c];
    }
    SET_VECTOR_ELT(tr, id, t);
  }
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(ret, 0, Rf_ScalarInteger(nlhs));
  SET_VECTOR_ELT(ret, 1, rows);
  SET_VECTOR_ELT(ret, 2, evid);
  SET_VECTOR_ELT(ret, 3, tr);
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 4));
  SET_STRING_ELT(nm, 3, Rf_mkChar("trans"));
  SET_STRING_ELT(nm, 0, Rf_mkChar("nlhs"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("rows"));
  SET_STRING_ELT(nm, 2, Rf_mkChar("evid"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  return ret;
}
