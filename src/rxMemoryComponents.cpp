// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
// [[Rcpp::interfaces(r,cpp)]]
#include <RcppArmadillo.h>
#include <cstring>
#include "../inst/include/rxode2.h"       /* rxLlikSaveSize; pulls in rxode2parseStruct.h */
#include "invCdfMemo.h"
#include "../inst/include/rxMemoryCalc.h" /* rx_mem_layout, rxFillMemLayout()             */
#include "rx2api.h"                       /* getSolvingOptionsInd(), getIndNallTimes()    */
#include "rxDrawTape.h"                       /* rxDrawTapeBytes()                            */
#include "gpu_opencl.h"                 /* RXG_D_*, rxGpuHostBytes(), rxGpuClBytes()   */
#include "crossState.h"                 /* rxCrossState                                */
#include "rxStepRec.h"   // rxStepKeptBytes()
#include "rxDfWalk.h"                   /* rxDfWalkStateBytes()                        */

extern "C" rx_solve *getRxSolve_(void);
extern "C" int rxode2AdjLayout(SEXP mv, int method, int *lay);

using namespace Rcpp;

//' Report the byte sizes of every rxode2 solver memory allocation
//'
//' Returns a named numeric vector of byte counts for every buffer rxode2
//' allocates during \code{rxSolve()}.  Values are computed with the same
//' formulas used by the actual allocator in \code{rxData.cpp} via the shared
//' \code{rxFillMemLayout()} function, so any change to the allocator
//' automatically changes the estimate.
//'
//' @param neq       Number of ODE states (\code{length(rxModelVars(model)$state)}).
//' @param stateSize Effective \code{state.size()} passed to the solver.
//'   For pure ODE models this equals \code{neq}; for linCmt-only models it
//'   may be 0.  Use \code{neq} when in doubt.
//' @param nlhs      Number of LHS (calculated) outputs.
//' @param npars     Number of model parameters (for \code{gpars} estimate).
//' @param neta      Number of random effects (etas).
//' @param neps      Number of residual-error levels (epsilons).
//' @param ncov      Number of time-varying covariates.
//' @param nsim      Number of simulations.
//' @param cores     Number of parallel OMP threads.
//' @param nMtime    Number of model measurement times.
//' @param extraCmt  Extra compartments (0, 1 = depot, 2 = depot+central).
//' @param linB      1 if using an analytical linear-compartment model, else 0.
//' @param nLlik     Number of log-likelihood terms (FOCEi).
//' @param nIndSim   Per-individual simulation count (typically \code{neta+neps}).
//' @param numLinSens Number of linear sensitivity parameters (FOCEi mixed models).
//' @param numLin    Number of linear compartment terms (FOCEi mixed models).
//' @param nsub      Number of subjects in ONE simulation (\code{rx$nsub});
//'   the total individual count is \code{nsub * nsim}.
//' @param nallTotal Total events across all subjects (sum of obs + doses).
//' @param ndosesTotal Total dose events across all subjects.
//' @param maxAllTimes Maximum events for any single subject.
//' @param indOwnAlloc 1 if every individual gets its own event/solve arrays
//'   (\code{op$indOwnAlloc}), else 0.  These are allocated ON TOP of
//'   \code{gsolve}, whose \code{n0} region then goes unused.
//' @param sample 1 when \code{rxControl(resample=)} asks for covariate
//'   resampling, which allocates \code{gSampleCov}; else 0.
//' @param nDelayState Number of ODE states \code{delay()} looks back on
//'   (\code{op$nDelayState}); 0 for a model without \code{delay()}.  Drives
//'   the per-individual dense-history bound.
//'   The \code{linCmtB(which1 = -3)} rate history is charged at
//'   \code{numLin} wide, which is the width \code{linCmtBRateSlot()} uses.
//' @param stiff     The solving method (\code{op$stiff}); only 3
//'   (\code{"indLin"}) allocates anything extra here.
//' @param doIndLin  Which matrix-exponential driver runs: 0 not a
//'   \code{matExp()} model, 1 pure matrix exponential, 2 plus a state-free
//'   \code{indLin()} forcing, 3/4 true inductive linearization (the adaptive,
//'   iterating driver).  These cost very different amounts.
//' Not counted: a handful of fixed-size index tables whose sizes depend on
//' values only the solver has (\code{gParPos}, the \code{gevid} tail holding
//' \code{gpar_cov}/\code{glhs_str}, \code{gdelayCol}/\code{gdelayState},
//' \code{gindLin}, \code{splitBolus}).  Each is tens to hundreds of ints and
//' none scales with subjects or events, so they are left out rather than
//' folded into a component whose scaling law is the useful part of it.
//'
//' @return Named numeric vector; each element is bytes for that allocation.
//'   Also includes \code{sizeofInd} (bytes per \code{rx_solving_options_ind}
//'   struct) and \code{rxLlikSaveSize} (the compile-time constant).
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryComponents_(
  int    neq,
  int    stateSize,
  int    nlhs,
  int    npars,
  int    neta,
  int    neps,
  int    ncov,
  int    nsim,
  int    cores,
  int    nMtime,
  int    extraCmt,
  int    linB,
  int    nLlik,
  int    nIndSim,
  int    numLinSens,
  int    numLin,
  int    nsub,
  double nallTotal,
  double ndosesTotal,
  double maxAllTimes,
  int    stiff,
  int    doIndLin,
  int    indOwnAlloc,
  int    sample,
  int    nDelayState)
{
  rx_mem_layout _mem;
  rxFillMemLayout(
    neq,
    stateSize,
    nlhs,
    nsim,
    cores,
    nMtime,
    extraCmt,
    linB,
    nLlik,
    nIndSim,
    nsub,
    (int64_t)nallTotal,
    (int)maxAllTimes,
    numLinSens,
    numLin,
    (int64_t)neq,          /* n4_actual: neq proxy for estimate */
    (int64_t)neq,          /* n6_actual: neq proxy for estimate */
    &_mem);

  /* Byte counts for allocations outside gsolve/gon */
  double b_gall_times  = 5.0  * nallTotal * sizeof(double);
  double b_gevid       = 3.0  * nallTotal * sizeof(int);
  /* the per-record links etTrans() may attach (infPair, pkSkip, doseRow,
     addlParent): nallTotal ints each, a bound since each is optional */
  double b_gRecordLinks = 4.0 * nallTotal * sizeof(int);
  double b_gcov        = (double)ncov * nallTotal * sizeof(double);
  /* gpars is calloc'd at npars*max2(nsub, nPopPar) and inds_global at
     nPopPar, where nPopPar = nsub*nsim -- both are sized by the TOTAL
     individual count, not the per-simulation one. */
  double b_gpars       = (double)npars * nsub * nsim * sizeof(double);
  double b_gomega      = (double)(2 * neta + neta * neta) * sizeof(double);
  double b_gsigma      = (double)(2 * neps + neps * neps) * sizeof(double);
  /* rxOwnRecordsAlloc() (src/rxData.cpp): a block of records and a guard slot
     per subject for each simulation after the first; rxMemoryEstimate()
     replaces this when the data show the doses */
  double b_gall_timesS = indOwnAlloc ? 0.0 : 2.0 * (nsim - 1) * (nallTotal + nsub) * sizeof(double);
  /* rx->ordId is the solve ORDER over individuals, not over events:
     malloc(rx->nsub * rx->nsim * sizeof(int)) (src/rxData.cpp, where the local
     is confusingly named `nall`). */
  double b_ordId       = (double)nsub * nsim * sizeof(int);
  /* where covariates change (rxCovSteps), per thread: has and rec for each of the
     subject's records; times, also with a donor's records per resampled
     covariate; jumps and how, up to two per time (a change and the middle of the
     ramp after it).  Those that grow by push_back() hold up to twice that */
  double nCovTimes     = maxAllTimes * (sample ? 1.0 + ncov : 1.0);
  double b_covStop     = ncov == 0 ? 0.0 : (double)cores *
    (maxAllTimes * (2.0 * sizeof(int) + sizeof(double)) +
     2.0 * nCovTimes * (3.0 * sizeof(double) + 2.0 * sizeof(char)));
  /* the per-thread pointer table and its length array are allocated alongside
     the per-thread infusion buffers themselves */
  double b_gInfRate    = (double)cores * (neq + extraCmt) * sizeof(double) +
    (double)cores * (sizeof(double*) + sizeof(int));
  /* extraDosing (allocExtraDosing() in src/extraDosing.h): per thread, six
     counters, six pointer-table slots and the evid_() push pools of
     EVID_EXTRA_SIZE records (four int and two double arrays).  A pool that
     fills grows by realloc during the solve; that growth is not counted. */
  double b_extraDosing = (double)cores * (6.0 * sizeof(int) + 6.0 * sizeof(void*) +
                                          EVID_EXTRA_SIZE * (4.0 * sizeof(int) + 2.0 * sizeof(double))) +
    6.0 * sizeof(void*);
  /* gSampleCov: only when rxControl(resample=) asks for it */
  double b_gSampleCov  = sample ? (double)ncov * nsub * nsim * sizeof(int) : 0.0;
  /* geta_pre_alloc (rxPreGenEta in src/rxthreefry.cpp): every individual's eta
     draws generated up front, malloc(nsim*nsub*neta doubles), whenever the
     model has etas and a nonzero omega */
  double b_gEtaPre     = (neta > 0)
    ? (double)nsub * nsim * neta * sizeof(double)
    : 0.0;
  double b_inds        = (double)nsub * nsim * sizeof(rx_solving_options_ind);

  /* -- method="indLin" (src/expm.cpp) ---------------------------------------
   *
   * Unlike everything above, these scale with CORES and not with subjects: the
   * exponential cache and the solver's Armadillo scratch are per thread, and a
   * subject is solved start to finish on one thread.  `.rxOomChunkSize()` has
   * to hold them out of its per-subject division for that reason.
   *
   * `m` is the dimension of the matrix actually exponentiated, which is NOT
   * `neq`: `meOnly()` augments by one row per compartment carrying a nonzero
   * forcing, and the iterating schemes augment further (exprb2 neq+1, exprb32
   * neq+3, and the `indLinPmat()` phi fallback neq*(p+1), up to 3*neq).  Take
   * the worst case each driver can reach, since the estimate exists to answer
   * "will this fit", and an estimate that is too low is the useless kind.
   */
  double b_indLinCache = 0.0;
  double b_indLinWork  = 0.0;
  if (stiff == 3 && doIndLin > 0) {
    const double dneq = (double) neq;
    double m;
    switch (doIndLin) {
    case 1:  m = dneq + 1.0;  break;   /* pure matExp: augmented while infusing */
    case 2:  m = 2.0 * dneq;  break;   /* + a forcing that may fill every row   */
    default: m = 3.0 * dneq;  break;   /* iterating: the indLinPmat p=2 fallback */
    }
    /* The cache holds RX_INDLIN_EXPCACHE_N slots per thread, each a key and a
     * value of m*m doubles -- but caching is SKIPPED above
     * RX_INDLIN_EXPCACHE_MAXN2, so past that only the empty slots cost
     * anything.  Both constants live in src/expm.cpp. */
    const double slots  = 16.0;                     /* RX_INDLIN_EXPCACHE_N     */
    const double maxN2  = 16384.0;                  /* RX_INDLIN_EXPCACHE_MAXN2 */
    const double m2     = m * m;
    const double perSlot = (m2 <= maxN2) ? 2.0 * m2 * sizeof(double) : 0.0;
    /* An empty slot is still two std::vector headers plus the key fields. */
    const double slotHdr = 2.0 * 24.0 + 2.0 * sizeof(double);
    b_indLinCache = (double)cores * slots * (perSlot + slotHdr);
    /* Scratch live at once in one thread.  The fixed-grid drivers (1/2) only
     * ever hold meOnly()'s rate matrix and its augmented exponential; the
     * iterating ones additionally hold the Jacobian, P(h), its inverse, the
     * ramp and the Richardson table. */
    const double sq = (doIndLin <= 2) ? (dneq*dneq + 2.0*m2)
                                      : (12.0*dneq*dneq + 2.0*m2);
    const double vec = (doIndLin <= 2) ? (4.0*dneq) : (25.0*dneq);
    b_indLinWork = (double)cores * (sq + vec) * sizeof(double);
  }

  /* -- op->indOwnAlloc (rxAllocInd() in src/rxData.cpp) ----------------------
   *
   * Each individual gets its own event and solve arrays; gsolve is still
   * calloc'd at gsolve_total, so this is memory on top of it rather than
   * instead of it.  Zero for the ordinary case, where ind->solve just points
   * into gsolve's n0 region.
   */
  double b_indOwn = 0.0;
  if (indOwnAlloc) {
    rx_ind_alloc _ia;
    rxFillIndAllocTotal(neq, (int64_t)nallTotal, (int64_t)ndosesTotal,
                        nsub, nsim, &_ia);
    b_indOwn = (double)_ia.dbl * sizeof(double) + (double)_ia.i32 * sizeof(int);
  }

  /* -- per-individual history buffers (delay() and linCmtB rate history) -----
   *
   * Both grow by doubling inside the solve rather than being sized up front,
   * so these are a documented BOUND rather than a mirror -- see
   * rxDelayHistCap()/rxLinCmtRateHistCap() in inst/include/rxMemoryCalc.h.
   * `maxAllTimes` is the busiest individual, so charging every individual at
   * that capacity is the conservative reading.
   */
  double b_delayHist = 0.0;
  double b_linRateHist = 0.0;
  {
    double nind = (double)nsub * nsim;
    b_delayHist = nind *
      (double)rxDelayHistCap((int64_t)maxAllTimes, nDelayState) * sizeof(double);
    b_linRateHist = nind *
      (double)rxLinCmtRateHistCap((int64_t)maxAllTimes, numLin) * sizeof(double);
  }

  NumericVector out = NumericVector::create(
    Named("gsolve")        = (double)_mem.gsolve_total * sizeof(double),
    Named("gsolve_n0")     = (double)_mem.n0           * sizeof(double),
    Named("gon")           = (double)_mem.gon_total    * sizeof(int),
    Named("gall_times")    = b_gall_times,
    Named("gevid")         = b_gevid,
    Named("gRecordLinks")  = b_gRecordLinks,
    Named("gcov")          = b_gcov,
    Named("gpars")         = b_gpars,
    Named("gomega")        = b_gomega,
    Named("gsigma")        = b_gsigma,
    Named("gall_timesS")   = b_gall_timesS,
    Named("ordId")         = b_ordId,
    Named("covStop")       = b_covStop,
    Named("gInfusionRate") = b_gInfRate,
    Named("inds_global")   = b_inds,
    Named("indLinExpCache")= b_indLinCache,
    Named("indLinWork")    = b_indLinWork,
    Named("indOwnAlloc")   = b_indOwn,
    Named("gSampleCov")    = b_gSampleCov,
    Named("extraDosing")   = b_extraDosing,
    Named("gEtaPre")       = b_gEtaPre,
    Named("delayHist")     = b_delayHist,
    Named("linCmtRateHist")= b_linRateHist,
    Named("sizeofInd")    = (double)sizeof(rx_solving_options_ind),
    Named("rxLlikSaveSize")= (double)rxLlikSaveSize,
    // Per-thread memo for the root-finding inverse CDFs (gammapInv, ibetaInv,
    // studentTInv, ...).  Sized by the PARSER from what the model calls, so this
    // is the exact cost, not a nominal one; a model calling none pays only the
    // small default.
    Named("invCdfMemo")    = rxInvCdfMemoBytes(cores));

  return out;
}

//' Report the byte sizes of an adjoint method's backward-work arena
//'
//' The arena that \code{rxSolve()} adds at the end of \code{gsolve} for an
//' adjoint expansion: one slice per thread of \code{rxAdjWorkPerThread()}
//' doubles (\code{inst/include/rxMemoryCalc.h}), the layout
//' \code{src/rxData.cpp} carves.  Not counted: the per-period Jacobian tapes,
//' sized by the recorded period's steps, which take the heap.  Also reports
//' \code{adjointSsState}, the per-thread heap copy of the state right after a
//' steady-state dose (\code{neq} doubles per thread), and \code{adjointSweep}, the
//' seeded sweep's per-thread state copies and work (0: a downstream caller turns
//' them on and they do not scale with the solve; a companion-only expansion's stand-in lhs,
//' \code{sweepDoubles} per thread, is counted), and \code{adjointKeep}, the
//' bytes the kept forward records hold now (\code{rxode2AdjKeepCtl()}: one per
//' subject, each as long as its solve's steps, and the records each thread works
//' on, so measured, not predicted; 0 before a liblsoda adjoint solve).
//'
//' @param neq Number of ODE states (\code{op->neq}).
//' @param nBase Number of base (non-adjoint) states (\code{op->adjNbase}).
//' @param np Number of sensitivity parameters (\code{op->adjNp}).
//' @param cores Number of parallel OMP threads.
//' @param maxAllTimes Maximum events for any single subject.
//' @param sweepDoubles Doubles of the companion's stand-in lhs per thread (\code{rxMemoryAdjCompanion_()}).
//' @return Named numeric vector with \code{adjointWork},
//'   \code{adjointSsState}, \code{adjointSweep} and \code{adjointKeep} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryAdjointComponents_(int neq, int nBase, int np, int cores, double maxAllTimes,
                                         double sweepDoubles = 0.0) {
  const double per = (double)rxAdjWorkPerThread(neq, nBase, np, (int)maxAllTimes);
  const double nc = (double)(cores > 0 ? cores : 1);
  return NumericVector::create(Named("adjointWork") = nc * per * sizeof(double),
                               Named("adjointSsState") = nc * (double)neq * sizeof(double),
                               Named("adjointSweep") = nc * sweepDoubles * sizeof(double),
                               Named("adjointKeep") = (double)rxStepKeptBytes());
}

int rxAdjTimeRows(CharacterVector &lhs);   // src/rxData.cpp

//' Report the layout of a companion-only adjoint expansion and its per-thread stand-in lhs
//'
//' The one-step engines (\code{dop853s}, \code{ros4s}, \code{radauiia5s}) on an expansion without the dense
//' \code{rx__adjFX_*} lhs read the derivative blocks from a per-thread stand-in lhs (\code{rk4sSpOpen},
//' \code{src/lsoda_adjoint.cpp}): its blocks sit past the model's own lhs, the stiff methods' dJ/dy block is
//' \code{nBase^3} doubles.
//'
//' @param mv \code{rxModelVars()} of the model.
//' @param method Solving method code for the layout, 0: the layout alone (no registered companion needed).
//' @return Numeric \code{c(nBase, np, doublesPerThread)}; zeros when the model is not a companion-only expansion.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryAdjCompanion_(SEXP mv, int method) {
  int lay[RXADJ_LAY_N];
  NumericVector ret = NumericVector::create(0.0, 0.0, 0.0);
  if (rxode2AdjLayout(mv, method, lay) != 0 || (lay[0] & 3) != 2) return ret;   // (the other bits: rxode2AdjLayout())
  const int nb = lay[1], np = lay[2];
  CharacterVector lhs = VECTOR_ELT(mv, RxMv_lhs);
  // the layout of rk4sSpOpen: nlhs, six blocks of nBase x max(nBase, np) (the third, drate: 2 np), dJ/dtheta, dJ/dy
  const int o6[6] = {lay[5], lay[11], lay[12], lay[15], lay[3], lay[4]};
  double mx = (double)lhs.size();
  for (int b = 0; b < 6; ++b) mx = std::max(mx, (double)o6[b] + (double)nb * std::max(nb, (b == 2 ? 2 : 1) * np));
  if (lay[0] & 32) mx = std::max(mx, (double)lay[11] + (double)nb * np + rxAdjTimeRows(lhs));   // (after the dlag block)
  if (lay[6] >= 0) mx = std::max(mx, (double)lay[6] + (double)nb * nb * np);
  if (lay[7] >= 0) mx = std::max(mx, (double)lay[7] + (double)nb * nb * nb);
  ret[0] = nb; ret[1] = np; ret[2] = mx + 1.0;
  return ret;
}

//' Report the bytes of ros4's per-thread stepper scratch
//'
//' \code{rxRosenbrock4} (\code{src/ros4block.h}), used when ros4 is the method
//' or the stiff secondary of a composite (\code{"dop853+ros4"}): per thread,
//' two live steppers (the controller's and the copy the adaptive driver or the
//' dense stepper holds), each with the neq x neq Jacobian, 13 neq-vectors and
//' the permutation, plus the block solve's bn x bn LU (bn <= neq/2) and the
//' entries left of the diagonal blocks (at most neq^2/2, a double and an index
//' each).
//'
//' @param neq Number of ODE states, sensitivities included.
//' @param cores Number of parallel OMP threads.
//' @return Named numeric vector with \code{ros4Work} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryRos4Components_(int neq, int cores) {
  const double dneq = (double) neq;
  const double perStepper = dneq * dneq * sizeof(double) +
    13.0 * dneq * sizeof(double) + dneq * sizeof(size_t) +
    0.25 * dneq * dneq * sizeof(double) + 2.0 * dneq * sizeof(size_t) +
    0.5 * dneq * dneq * (sizeof(double) + sizeof(size_t));
  const double nc = (double)(cores > 0 ? cores : 1);
  return NumericVector::create(Named("ros4Work") = nc * 2.0 * perStepper);
}

//' Report the byte size of the implicit methods' block system
//'
//' Matches `rxSensBlk` (src/sensBlock.h) and the stage vectors beside it: the
//' plain states' Jacobian, the couplings, the work vectors, and at most 8
//' vectors of the plain states (4 stages, gathered and right-hand side).  Two
//' per thread: a steady state solves inside the record loop.
//'
//' @param neq Number of ODE states, sensitivities included.
//' @param nPlain Number of ODE states without the sensitivities.
//' @param cores Number of parallel OMP threads.
//' @return Named numeric vector with \code{sensBlkWork} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemorySensBlkComponents_(int neq, int nPlain, int cores) {
  const double N = (double) neq, n = (double) nPlain;
  const double nc = (double)(cores > 0 ? cores : 1);
  return NumericVector::create(Named("sensBlkWork") = nc * 2.0 * sizeof(double) *
                               (N * n + 1.0 * N + 10.0 * n));
}

//' Report the byte sizes of the spline/pchip covariate knot buffers
//'
//' The knot times, values and derivatives (doubles) and knot counts (ints)
//' that \code{rxSplineCovSetup()} (\code{src/approx.cpp}) lays out like
//' \code{gcov}, one block per distinct covariate pointer.
//'
//' @param ncov Number of time-varying covariates.
//' @param nallTotal Total events of one simulation across subjects.
//' @return Named numeric vector with \code{splineCov} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemorySplineCovComponents_(int ncov, double nallTotal) {
  return NumericVector::create(Named("splineCov") = static_cast<double>(ncov) * nallTotal *
                               (3.0 * sizeof(double) + sizeof(int)));
}

//' Report the bytes of the per-subject random-draw tapes
//'
//' A model that makes random draws (\code{rxnorm()} ...) keeps each subject's
//' solve-pass draws for the output pass (rxode2#1812), sized by
//' \code{rxDrawTapeBytes()} in \code{src/rxthreefry.cpp}.
//'
//' @param nsub Subjects of one simulation.
//' @param nsim Simulations.
//' @param nallTotal Records of one simulation.
//' @return Named numeric vector with \code{drawTape} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryDrawTapeComponents_(int nsub, int nsim, double nallTotal) {
  return NumericVector::create(Named("drawTape") =
                               rxDrawTapeBytes((double)nsub * nsim, nallTotal * nsim));
}

//' Report the bytes of the per-subject crossTime()/crossValue() state
//'
//' One \code{rxCrossState} per subject, simulation and crossing, sized by
//' \code{rxCrossAlloc()} in \code{src/cross.cpp}.
//'
//' @param nsub Subjects of one simulation.
//' @param nsim Simulations.
//' @param nCross Crossing call sites of the model.
//' @return Named numeric vector with \code{crossState} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryCrossComponents_(int nsub, int nsim, int nCross) {
  return NumericVector::create(Named("crossState") =
                               (double)nsub * (nsim > 0 ? nsim : 1) * nCross * sizeof(rxCrossState));
}

//' Report the bytes of the output walk's per-thread states
//'
//' \code{rxode2_df()} walks each subject's records with one state per thread,
//' whose queue holds a slot per lagged steady-state record
//' (\code{rxDfWalkInit()} in \code{src/rxode2_df.cpp}).
//'
//' @param cores Threads.
//' @param maxDoses Most dose records of one subject, which bounds its lagged
//'   steady-state records.
//' @return Named numeric vector with \code{dfWalk} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryDfWalkComponents_(int cores, double maxDoses) {
  return NumericVector::create(Named("dfWalk") =
                               (double)(cores > 0 ? cores : 1) * rxDfWalkStateBytes(maxDoses));
}

extern "C" int rxTteN(void);

//' Report the bytes of the per-subject tte() record copies
//'
//' Each simulated subject keeps its original records and solves on a working
//' copy (\code{rxTteOwnRecords()} in \code{src/tte.cpp}): \code{dv} and
//' \code{all_times} twice each, and \code{evid} twice plus one guard element.
//' Zero unless a tte() simulation is configured.
//'
//' @param nsub Subjects of one simulation.
//' @param nsim Simulations.
//' @param nallTotal Records of one simulation, all subjects.
//' @return Named numeric vector with \code{tteRecords} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryTteComponents_(int nsub, int nsim, double nallTotal) {
  double ns = nsim > 0 ? nsim : 1;
  double b = 0.0;
  if (rxTteN() > 0) {
    b = ns * (nallTotal * (4.0 * sizeof(double) + 2.0 * sizeof(int)) +
              (double)nsub * sizeof(int));
  }
  return NumericVector::create(Named("tteRecords") = b);
}

extern "C" int rxLhsStoreRecordDoubles(void);
extern "C" int rxLhsStoreIndBytes(void);

//' Report the bytes of the per-record lhs store
//'
//' With the store on (\code{rxLhsStoreSet()}, slot 147), each subject keeps
//' one row of \code{nlhs} doubles per record plus its header
//' (\code{rxLhsStoreRow()} in \code{src/par_solve.cpp}).  Asked with 2, a row
//' is as wide as the widest model that stored one and 4 transform values follow.
//' Zero while off.
//'
//' @param nsub Subjects of one simulation.
//' @param nsim Simulations.
//' @param nallTotal Records of one simulation, all subjects.
//' @return Named numeric vector with \code{lhsStore} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryLhsStoreComponents_(int nsub, int nsim, double nallTotal) {
  double ns = nsim > 0 ? nsim : 1;
  int nlhs = rxLhsStoreRecordDoubles();
  double b = 0.0;
  if (nlhs > 0) {
    b = ns * (nallTotal * nlhs * sizeof(double) +
              (double)nsub * rxLhsStoreIndBytes());
  }
  return NumericVector::create(Named("lhsStore") = b);
}

//' Report the bytes of the states an alag() was read with
//'
//' With event sensitivities each subject keeps, for an \code{alag()} that reads
//' a state, \code{neq} doubles and a record number per dose record
//' (\code{lagStateKeep()} in \code{inst/include/rxode2parseGetTime.h}); the
//' list grows to \code{2 * n + 8} records, so this is a bound.
//'
//' @param nind Subjects of all simulations.
//' @param ndosesTotal Dose records of all of them.
//' @param neq Number of ODE states.
//' @return Named numeric vector with \code{lagState} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryLagStateComponents_(double nind, double ndosesTotal, int neq) {
  return NumericVector::create(Named("lagState") =
                               (2.0 * ndosesTotal + 8.0 * nind) * (neq * sizeof(double) + sizeof(int)));
}

//' Report the bytes of the subject-level values region of gsolve
//'
//' The values of the model lines computed once per subject (#1726) take
//' \code{nSubjConst} doubles per thread at the end of gsolve
//' (\code{rxMemLayoutSubjConst()}), on top of what \code{rxMemoryComponents_()}
//' reports.
//'
//' @param nSubjConst Doubles per thread (the model's \code{subjConst} flag).
//' @param cores Number of parallel OMP threads.
//' @param npars Number of model parameters.
//' @return Named numeric vector with \code{subjConst} bytes.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemorySubjConstComponents_(int nSubjConst, int cores, int npars) {
  rx_mem_layout _mem;
  _mem.gsolve_total = 0;
  _mem.gon_total = 0;
  rxMemLayoutSubjConst(&_mem, nSubjConst, cores, npars);
  return NumericVector::create(Named("subjConst") = (double)_mem.n12 * sizeof(double) +
                               (double)_mem.n12i * sizeof(int));
}

//' Report the byte sizes of a GPU method's solve allocations
//'
//' The GPU methods (codes 110-114) allocate per slot (\code{gpuBatch}
//' subjects in flight), not per subject, on top of what
//' \code{rxMemoryComponents_()} reports.  Values come from the same layout
//' the solve allocates with (\code{rxGpuHostBytes()} in
//' \code{src/gpu_solve.cpp}, \code{rxGpuClBytes()} in
//' \code{src/gpu_opencl.c}).
//'
//' @param dims  The run layout (\code{RXG_D_*}, \code{src/gpu_opencl.h});
//'   \code{dims[1]} is the number of slots.
//' @param single 1 for single-precision device buffers.
//' @param opencl 1 for the OpenCL backend, 0 for the CPU backend.
//' @param threads The OpenMP threads of the host work.
//' @return Named numeric vector of bytes: \code{gpuHostWork},
//'   \code{gpuHostState}, \code{gpuSlotWork}, \code{gpuTimeline} and
//'   \code{gpuStage} on the host,
//'   \code{gpuDevice} on the device (not host RAM); attribute
//'   \code{gpuDeviceMaxBuffer} is the largest single device buffer.
//' @noRd
// [[Rcpp::export]]
NumericVector rxMemoryGpuComponents_(IntegerVector dims, int single, int opencl, int threads) {
  if (dims.size() != RXG_D_N) Rcpp::stop("dims must have %d values", (int)RXG_D_N);
  double host[4] = {0.0, 0.0, 0.0, 0.0}, cl[3] = {0.0, 0.0, 0.0};
  rxGpuHostBytes(dims.begin(), opencl, threads < 1 ? 1 : threads, host);
  if (opencl) rxGpuClBytes(dims.begin(), single, cl);
  NumericVector ret = NumericVector::create(
    Named("gpuHostWork")  = host[0],
    Named("gpuHostState") = host[1],
    Named("gpuSlotWork")  = host[2],
    Named("gpuTimeline")  = host[3],
    Named("gpuStage")     = cl[1],
    Named("gpuDevice")    = cl[0]);
  // the largest single device buffer (CL_DEVICE_MAX_MEM_ALLOC_SIZE bounds it)
  ret.attr("gpuDeviceMaxBuffer") = cl[2];
  return ret;
}

// Per-subject record counts read through the ABI, plus the two strides.
//
// getSolvingOptionsInd() lives in src/rx2api.c, a separate translation unit
// from the one that allocates the subject array, so a build where the two
// disagree on the layout of rx_solving_options_ind walks the array at the
// wrong stride and every subject but the first is read from the wrong address
// (nlmixr2/nlmixr2est#1039).  A test compares `nAllTimes` -- read entirely
// through the accessors downstream packages resolve -- against the dataset,
// and `abiStride` against `localStride`, this translation unit's own view.
//
// Deliberately does NOT also read rx->subjects[i] directly: under the
// staleness this exists to catch, one of the two views is walking at the
// wrong stride, and the direct read is the one that would run off the end of
// the allocation.  A test should fail, not read unallocated memory.
//
// Test-only; not exported to users.
// [[Rcpp::export]]
List rxTestAbiSubjectCounts_() {
  rx_solve *rx = getRxSolve_();
  int nsub = 0;
  if (rx != NULL && rx->subjects != NULL) {
    nsub = (int)((uint64_t)rx->nsub*(uint64_t)rx->nsim);
  }
  IntegerVector nAllTimes(nsub);
  for (int i = 0; i < nsub; ++i) {
    nAllTimes[i] = getIndNallTimes(getSolvingOptionsInd(rx, i));
  }
  return List::create(_["nAllTimes"] = nAllTimes,
                      _["abiStride"] = (double)rxIndSize,
                      _["localStride"] = (double)sizeof(rx_solving_options_ind));
}

// Does getSolvingOptionsInd() honour the PUBLISHED stride, or its own sizeof?
//
// The canary above only compares two views that a clean build makes equal.
// This one builds the disagreement on purpose: a private array whose entries
// are `pad` bytes further apart than sizeof(rx_solving_options_ind), with each
// entry's n_all_times marked, and rxIndSize temporarily set to that stride.
// An accessor that walks with its own sizeof reads the wrong entries for any
// pad > 0; one that walks with rxIndSize reads the markers back.  Nothing is
// solved and the array is this function's own, so the override cannot reach a
// real solve -- but it IS a process global, so restore it before anything else
// can run.
//
// Test-only; not exported to users.
// [[Rcpp::export]]
IntegerVector rxTestAbiStrideProbe_(int pad, int n) {
  if (n <= 0 || pad < 0) return IntegerVector(0);
  size_t stride = sizeof(rx_solving_options_ind) + (size_t)pad;
  std::vector<char> buf(stride*(size_t)n, 0);
  for (int i = 0; i < n; ++i) {
    rx_solving_options_ind *ind =
      (rx_solving_options_ind*)(&buf[0] + stride*(size_t)i);
    ind->n_all_times = 1000 + i;
  }
  rx_solve fake;
  rx_solving_options fakeOp;
  std::memset(&fake, 0, sizeof(fake));
  std::memset(&fakeOp, 0, sizeof(fakeOp));
  fake.op = &fakeOp;
  fake.subjects = (rx_solving_options_ind*)(&buf[0]);
  fake.nsub = (unsigned int)n;
  fake.nsim = 1;
  std::vector<int> got((size_t)n, NA_INTEGER);
  size_t saved = rxIndSize;
  rxIndSize = stride;
  for (int i = 0; i < n; ++i) {
    got[(size_t)i] = getIndNallTimes(getSolvingOptionsInd(&fake, i));
  }
  rxIndSize = saved;
  IntegerVector out(n);
  for (int i = 0; i < n; ++i) out[i] = got[(size_t)i];
  return out;
}
