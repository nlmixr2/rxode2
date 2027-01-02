#pragma once
#define STRICT_R_HEADERS
// size of the rxode2AdjLayout()/rxode2AdjLayoutSwap() layout array (also for pointer-table users)
#ifndef RXADJ_LAY_N
#define RXADJ_LAY_N 16
#endif
#ifndef __rxode2_H__
#define __rxode2_H__

#define rxLlikSaveSize 9

#include <stdbool.h>
#include "rxode2parse.h"
#include <R.h>
#include <Rinternals.h>
#include <Rversion.h>
#include <Rmath.h>
#include <R_ext/Rdynload.h>

#include "rxode2parseSbuf.h"

#include <float.h>
#include <stdio.h>
#include <stdarg.h>


#define isDose(evid) ((evid) == 3 || (evid) >= 100)
// a dose into a compartment: a dose record other than a reset (evid 3)
#define isCmtDose(evid) (isDose(evid) && (evid) != 3)
// evid 8: hidden covariate knot at a lagged dose's data time (#1584)
#define isObs(evid) ((evid) == 0 || (evid) == 2 || ((evid) >= 8 && (evid) <= 99))
#define isHiddenEvid(evid) ((evid) == 8 || (evid) == 9)
// an observation-like record an integrator may step past (a lagged-dose knot
// and an mtime() record are stops: the RHS can switch there)
#define isPassObs(evid) (isObs(evid) && (evid) != 8 && ((evid) < 10 || (evid) > 99))

#include "rxode2_control.h"
#include "rxode2prior.h"
#include <stdint.h>    // for uint64_t rather than unsigned long long

#ifndef __RXODE2PTR_H__  // directly refer to abi need to be excluded
// Effective neq for the SOLVE LOOP and per-event SOLVE BUFFER stride.
// Returns ind->neqOverride when set in [0, op->neq], else op->neq.
// Allocations remain sized for op->neq; the override is always <= op->neq
// (caller's contract).  Used by getSolve()/getAdvan() so that a per-
// individual pred-mode solve writes and reads at the same compact stride
// without mutating shared op->neq from a parallel worker thread.
// An override does NOT narrow rx->fns: ME/IndF (and the calc_jac global) are
// bound by rxAssignPtr(), which rxSolve() calls with the model that also sized
// op->neq, and nothing rebinds them per individual -- nlmixr2est's odeSwap
// swaps the dydt family into its own struct, which has no me/indf.  So a
// generated ME()/IndF()/calc_jac() body still indexes by op->neq while an
// override is armed, and a buffer handed to one must be sized op->neq even
// where the surrounding loop runs to rxEffNeq() (rxode2#1200; see the shims in
// src/expm.cpp).
// NOTE: getAdvan() + neqOverride is unsupported when op->numLin > 0
// (op->linOffset is computed from the full neq layout); rxPeerSolvable()
// refuses such a peer (rxode2#2300).  A linCmt() model
// mixed with ODEs does reach nlmixr2est's FOCEi flow with numLin > 0 on the
// predNoLhs model, so this is NOT covered by the model itself; nlmixr2est
// translates those models with linToOde() before estimating (its issue #286),
// which leaves numLin == 0 here.
static inline int rxEffNeq(const rx_solving_options_ind *ind,
                           const rx_solving_options *op) {
  int o = ind->neqOverride;
  return (o >= 0 && o <= op->neq) ? o : op->neq;
}
#define getSolve(idx) ind->solve + (rxEffNeq(ind, op))*(idx)
#define getAdvan(idx) ind->solve + op->linOffset + (rxEffNeq(ind, op))*(idx)
#endif

#ifndef max2
#define max2( a , b )  ( (a) > (b) ? (a) : (b) )
#endif
#define isSameTime(xout, xp) (fabs((xout)-(xp))  <= 2.0*DBL_EPSILON*max2(fabs(xout),fabs(xp)))
// use ~dop853 definition of same time
#define isSameTimeDop(xout, xp) (0.1 * fabs((xout)-(xp)) <= fabs(xout) * 2.3E-16)

#ifdef _isrxode2_

#else

#if defined(__cplusplus)
#include "rxode2_RcppExports.h"

#endif

#endif // _isrxode2_

#define rxNEG_LOG_SQRT_TWO_PI

#if defined(__cplusplus)
extern "C" {
#endif


#ifdef _isrxode2_
  void parseFree(int last);
#endif

typedef void (*t_dydt)(int *neq, double t, double *A, double *DADT);
typedef void (*t_calc_jac)(int *neq, double t, double *A, double *JAC, unsigned int __NROWPD__);
typedef void (*t_calc_lhs)(int cSub, double t, double *A, double *lhs);
typedef void (*t_update_inis)(int cSub, double *);

// The per-model functions of a pooled model that is solved on a pool another model sized
// (ind_solve_peer(), pointer-table slot RXODE2_PEER_SOLVE_SLOT): the dosing modifiers f() / alag() /
// rate() / dur(), the modeled-time function and the per-record output function of THAT model.  A NULL
// entry keeps the solve's own.  `nlhs` is the width of this model's lhs row (0: not wider than the
// pool's).  cmtOwn: the compartments 0 .. cmtOwn - 1 are the model's own; a modeled-rate record into another one
// (a sensitivity state of the model that built the event table, which the model integrates itself) gets no infusion
// (0: every compartment is the model's own).
#define RXODE2_PEER_SOLVE_SLOT 144
typedef struct {
  rx_fn_pointers fns;     // f, lag, rate, dur and mtime are used; the rest is the solve's
  t_calc_lhs calc_lhs;
  int nlhs;
  int cmtOwn;
  // the model's splitBolus() targets (1-based compartments, the first the source; NULL or fewer than 2: none): the companions of
  // a steady-state dose and the split of a translated dose are the model's own, not those of the model that sized the pool
  const int *splitBolus;
  int splitBolusN;
  // the model's states (names, in solve order): its forward-sensitivity layout for liblsoda's and ros4's block
  // solves (NULL: the solve's own layout, as long as the model is the installed one; another model's is dense)
  const char *const *state;
  int nState;
} rx_peer_fns;
typedef void (*t_dydt_lsoda_dum)(int *neq, double *t, double *A, double *DADT);
typedef void (*t_jdum_lsoda)(int *neq, double *t, double *A,int *ml, int *mu, double *JAC, int *nrowpd);
typedef int (*t_dydt_liblsoda)(double t, double *y, double *ydot, void *data);
typedef void (*t_ode_current)(void);

typedef void (*t_set_solve)(rx_solve *);

typedef rx_solve *(*t_get_solve)(void);

typedef void (*t_assignFuns)(void);

// External parameter-block loader hook signature.  A package registers a
// callback (via the rxode2 function-pointer table) that rxode2 invokes once per
// solve, after gpars is filled and before integration, so it can overwrite
// reserved par_ptr slots with externally-owned values (e.g. neural-network
// weights).  gpars is laid out `npars` per column with `ncols` columns; write a
// population-constant block to every column.  Defined outside the
// __RXODE2PTR_H__ guard so downstream packages see the typedef.
typedef void (*t_rxParLoader)(rx_solve *rx, double *gpars, int npars, int ncols);

// dydt forcing hook: add forcing to state derivatives from generated model dydt.
// Defined outside the __RXODE2PTR_H__ guard so downstream packages see the typedef.
typedef void (*t_rxDydtForce)(int *neq, double t, double *y, double *dydt);

// Status codes of the multivariate t sampler (rxRmvtSetup/rxRmvtDraw); >0 are
// warnings (the handle is usable), <0 are errors.  Outside the __RXODE2PTR_H__
// guard so downstream packages see them.
#define RXMVT_OK 0
#define RXMVT_WARN_INFEASIBLE 1
#define RXMVT_WARN_SINGULAR 2
#define RXMVT_BAD_ARGS -1
#define RXMVT_BAD_BOUNDS -2
#define RXMVT_NOT_PD -3
#define RXMVT_BAD_DF -4
#define RXMVT_NLEQ_FAIL -5
#define RXMVT_ACCEPT_FAIL -6
#define RXMVT_NO_ENGINE -7
#define RXMVT_ALLOC_FAIL -8

// The output-record walk rxSolve()'s data frame is built with (rxDfWalkInit,
// rxDfWalkStep and rxDfWalkDull in src/rxode2_df.cpp), so a package solving
// through rxode2 lays out the same rows.  rxDfWalkStep() returns one of these
// for a record and fills `out` with the RXDF_OUT_* fields.  Outside the
// __RXODE2PTR_H__ guard so downstream packages see them.
#define RXDF_BAD -2  // the state or `out` buffer was rejected
#define RXDF_SKIP -1 // no calc_lhs, no row (EVID 9, or the compartment record of an EVID 2 row)
#define RXDF_LHS 0   // calc_lhs at RXDF_OUT_LHS_TIME, no row
#define RXDF_ROW 1   // calc_lhs at RXDF_OUT_LHS_TIME, then a row
#define RXDF_KNOT 2  // a lagged dose's knot: calc_lhs only
#define RXDF_OUT_LHS_TIME 0 // time calc_lhs is called with
#define RXDF_OUT_TIME 1     // the row's time column
#define RXDF_OUT_RESETNO 2  // the row's resetno column (resets so far + 1)
#define RXDF_OUT_EVID 3     // the evid column (NONMEM code when addDosing=TRUE)
#define RXDF_OUT_CMT 4      // cmt, ss, rate, dur, ii: addDosing=TRUE only
#define RXDF_OUT_SS 5
#define RXDF_OUT_AMT 6      // amt: addDosing=TRUE or NA
#define RXDF_OUT_RATE 7
#define RXDF_OUT_DUR 8
#define RXDF_OUT_II 9
#define RXDF_OUT_SIMERR 10  // 1 when the record takes a simulated residual row
#define RXDF_OUT_NEWIND 11  // 1 when the subject's newind is 2 after it
#define RXDF_OUT_N 12
// rxDfSolveRefused(): why rxSolve() refuses a solve instead of returning it
#define RXDF_REFUSE_NONE 0       // returned (failed subjects NA, with a warning)
#define RXDF_REFUSE_NA_TIME 1    // an alag()/rate()/dur()/amt() gave NA
#define RXDF_REFUSE_VV 2         // method='vv' cannot integrate the model
#define RXDF_REFUSE_EXTRA_PUSH 3 // evid_() pushed past maxExtra
#define RXDF_REFUSE_SS_INF_DUR 4 // duration with a steady-state infusion
#define RXDF_REFUSE_INDLIN 5     // one subject; indLin did not converge
#define RXDF_REFUSE_UNSOLVED 6   // one subject; it could not be solved
#define RXDF_REFUSE_SS_UNSUPPORTED 7 // evid_() steady state read as a plain dose

#ifndef __RXODE2PTR_H__
int rxDfWalkInit(void *state, int stateSize, rx_solve *rx,
                 rx_solving_options_ind *ind, int doDose, int countOnly);
int rxDfWalkStep(void *state, int i, double *out, int nOut);
void rxDfWalkDull(const void *state, int *dull);
int rxDfKeepSetup(rx_solve *rx);
int rxDfKeepFirst(rx_solve *rx, int solveid);
void rxDfKeepRow(rx_solve *rx, rx_solving_options_ind *ind, int solveid,
                 int fid, int i, double t, double *out);
SEXP rxDfKeepCols(SEXP vals);
SEXP getDfLevels(const char *item, rx_solve *rx, R_xlen_t nrow);
int rxDfSolveRefused(rx_solve *rx);
typedef void (*rxSubjConstEnableFn_t)(int gen);
rxSubjConstEnableFn_t rxSubjConstEnable(SEXP trans);
void rxSetIndCache(rx_solving_options_ind *ind, double *ptr, int n, int *iptr);
void rxSubjConstClear(rx_solving_options_ind *ind);
int rxode2IndSolveThread(rx_solving_options_ind *ind);
int rxode2IndNAllTimes(rx_solving_options_ind *ind);
int rxode2OpNumLinCarry(rx_solving_options *op);
int *rxode2IndLinCmtCarryRow(rx_solving_options_ind *ind);
int rxPeerSolvable(SEXP mv, int neq);
int rxLhsStoreSet(rx_solve *rx, int on);
const double *rxLhsStoreGet(rx_solve *rx, int solveid, int *nlhs);
// slot 121 (rxode2lincmt reads it by number): the subject's initial amounts of the linCmt() blocks
double *rxode2IndLinCmtIni(rx_solving_options_ind *ind);
double rxode2IndIi(rx_solving_options_ind *ind, int raw);
unsigned int rxode2IndSolveNo(rx_solving_options_ind *ind);
// rxode2AdjSeedSet(): seeded scalar discrete adjoint (src/rk4s.cpp).  After each
// subject's forward solve fn fills cover (nObs x nBase, one covector per evid 0
// record) and returns 0 (else the subject is refused); the backward sweep then
// writes sum_o cover_o . dY(t_o)/dp to out[cSub*np] and sets ok[cSub] = 1 when it
// is finite (0: the backward failed, the subject is declined).
// fn = NULL turns it off.  One setting serves the whole solve: out and ok are
// indexed by solve id (sized nsub*nsim*np and nsub*nsim), and fn is called from
// the solver's OpenMP threads, so it must be thread safe and must not call the R
// API.  The setting outlives the solve: clear it also when the solve errors.
typedef int (*rxAdjSeedFn_t)(int cSub, int nObs, const double *tObs, const double *zObs,
                             int neq, double *cover, int nBase, void *ctx);
void rxode2AdjSeedSet(rxAdjSeedFn_t fn, void *ctx, double *out, int *ok);
// discrete-adjoint layout of a model (src/rxData.cpp); lay has RXADJ_LAY_N ints
int rxode2AdjLayout(SEXP mv, int method, int *lay);
void rxode2AdjLayoutSwap(rx_solving_options *op, int *lay);
// per-thread adjoint state (src/rk4s.cpp): from rxode2AdjTlsBegin() to
// rxode2AdjTlsEnd() the seed setting, the layout swap and the rk4s-family solves on
// the calling thread use the thread's own copy (inherit != 0: a copy of the global
// one, else empty), so the threads of a caller's team can run seeded subject solves
// (ind_solve) with different callbacks and layouts.  The copy is kept by the
// thread's rxode2 id: an external team sets it (setRxThreadId) before Begin.
// Returns 0, and the thread keeps the global state, when its id is past the slots.
int rxode2AdjTlsBegin(int inherit);
void rxode2AdjTlsEnd(void);
// Vector-Jacobian-product companion of an adjoint expansion (src/rk4s.cpp;
// .rxAdjointVjpModel()): in seeded mode the explicit rk4s-family reverse stages call it
// for (J^T v, F_p^T v) instead of the dense lhs.  NULL trans / fn unsets.
void rxode2AdjVjpSetModel(SEXP trans, int nComp);
void rxode2AdjVjpSet(t_dydt fn, int nComp);
// K-set seeded adjoint (src/rk4s.cpp): one forward pass, then backward passes over its
// stored steps.  Per subject fn is called with pass = 0, 1, ...; it fills K <= kMax cover
// sets (cover: K x nObs x nBase) and returns K (0: done, < 0 at pass 0: refused); pairs
// run on set *pairSet (-1 none) with output seeds outSeed (nObs x nOut).  The next call
// gets that pass's grad (K x np) and pair / pairOut (npr each; NULL unless pairs ran);
// a pass whose grad is not finite (a failed backward) ends the subject without that call.
// It takes precedence over rxode2AdjSeedSet(); fn = NULL turns it off.
typedef int (*rxAdjSeedKFn_t)(int cSub, int pass, int nPrev, const double *grad, const double *pair,
                              const double *pairOut, int nObs, const double *tObs, const double *zObs,
                              int neq, int nBase, int np, double *cover, double *outSeed,
                              int *pairSet, void *ctx);
void rxode2AdjSeedKSet(rxAdjSeedKFn_t fn, void *ctx, int kMax);
// pair quadratures of the K-set pair set (src/rk4s.cpp): tan nDir x nBase
// (direction-major) recorded-state indices of each direction's tangent (-1 zero), par its
// hvp parameter (-1 none), kind 0 (reserved), nRec = nBase, nh / nOut the companion's
// hvp parameters and outputs, hess = 1 for the scalar-Hessian stage pairs; npr =
// nDir (nDir + 1) / 2 pairs a <= b, row-major.  nDir = 0 turns pairs off.
void rxode2AdjPairSet(const int *tan, const int *par, const int *kind, int nDir, int nBase,
                      int nRec, int nh, int nOut, int hess);
// VJP-only companion of the same expansion for the K-set sets without pairs; NULL unsets
void rxode2AdjVjpLeanSet(t_dydt fn, int nComp);
// x-only pair companion (VJP over the leading hb states plus their scalar Hessian); NULL unsets
void rxode2AdjVjpPairXSet(t_dydt fn, int nComp, int hb);
// plain adjoint kernels (device code compiled as host C, parameter-only terms hoisted
// into a pre kernel): which 0 replaces the VJP-only companion, 1 the x-only pair
// companion, 2 the full companion's output block; kset(par, on, shift) once per
// parameter change, kcall per stage; NULL unsets
typedef void (*rxAdjKSet_t)(const double *par, const int *on, double curShift);
typedef void (*rxAdjKCall_t)(double t, double *y, double *dy);
void rxode2AdjVjpKernelSet(int which, rxAdjKSet_t kset, rxAdjKCall_t kcall, rxAdjKSet_t pset,
                           rxAdjKCall_t pcall, int npar, int nh, int nComp);
// pointer-table slot 133: an inert stub (the continuous adjoint's keep / replay store was removed)
void rxode2AdjKeep(int what, t_dydt model, int n);
int rxRmvtSetup(void **handle, int d, const double *mu, const double *sigma,
                int isChol, const double *lower, const double *upper, double nu,
                double a, double tol, double nlTol, int nlMaxiter);
int rxRmvtDraw(void *handle, double *out, int n);
void rxRmvtFree(void *handle);
#endif

// Adjoint objective-gradient backward sweep (src/adjoint.cpp).  Its address is
// exported to downstream packages through the rxode2 function-pointer table
// (see _rxode2_rxode2Ptr in src/init.c and rxode2ptr.h); this direct declaration
// is used only when building rxode2 itself (guarded off once rxode2ptr.h has
// redeclared the name as a function pointer).
#ifndef __RXODE2PTR_H__
void rxode2AdjointSweep(double *tg, double *J, double *dP, double *cover,
                        int *obsK, int ns, int np, int nt, int nobs, double *out,
                        int nCj, int *cjK, int *cjCmt, double *cjAlpha,
                        int nDual, int *dualK, double *dualW, double *dualC);
void rxode2AdjointTrajSweep(double *tg, double *J, double *dP, int ns, int np,
                            int nt, int *outK, int nOut, int *stateIdx,
                            int nStates, double *result, int nCj, int *cjK,
                            int *cjCmt, double *cjAlpha, int nDual, int *dualK,
                            double *dualW, double *dualC);
rx_solve *getRxSolve_(void);
void rxSetSolveAtolRtol(double atol, double rtol);
void rxGetSolveAtolRtol(double *atol, double *rtol);

// External parameter-block loader hook register/remove (t_rxParLoader typedef
// is above, outside the guard).  Direct declarations for building rxode2
// itself; downstream packages get these as function pointers via the table.
void rxRegisterParLoader(t_rxParLoader cb);
void rxRegisterParLoaderNamed(const char* name, t_rxParLoader cb);
void rxRemoveParLoader(t_rxParLoader cb);
void rxRegisterDydtForce(t_rxDydtForce cb);
void rxRemoveDydtForce(t_rxDydtForce cb);
int getIndCmt(rx_solving_options* op, rx_solving_options_ind* ind, int kk);
void setIndCmt(rx_solving_options* op, rx_solving_options_ind* ind, int kk, int cmt);
// Event ("jump") sensitivity shape (src/par_solve.cpp); see the block comment
// there for how a downstream package swaps shapes around a batch of solves.
int rxode2EventSensShapeSize(void);
int rxode2EventSensShapeSave(void *buf, int bufSize);
int rxode2EventSensShapeRestore(const void *buf, int bufSize);
int rxode2EventSensThreadShape(const void *buf, int bufSize);
void rxode2EventSensLoadFull(SEXP trans, int active, int nState, int nParam,
                             int nParam2, int nParam3, int useCalcJac);
void rxode2EventSensGetDims(int *active, int *nState, int *nParam, int *nParam2,
                            int *nParam3, int *useCalcJac);
void rxode2EventSensSetDims(int active, int nState, int nParam, int nParam2,
                            int nParam3, int useCalcJac);
void rxode2EventSensSetActive(int active);
void rxode2EventSensDeactivate(void);
#endif
rx_solve *getRxSolve2_(void);
rx_solve *getRxSolve(SEXP ptr);

#ifndef __RXODE2PTR_H__
void par_solve(rx_solve *rx);
#endif

rx_solving_options *getRxOp(rx_solve *rx);

SEXP rxode2_par_df(void);

void rxOptionsIniEnsure(int mx, int cores);

void rxUpdateFuns(SEXP trans);

#define _eps sqrt(DBL_EPSILON)

static inline double erfinv(double x)  __attribute__((unused));
static inline double erfinv(double x) {
  return Rf_qnorm5((1 + x)/2.0, 0, 1, 1, 0)*M_SQRT1_2;
}
#define rxDistributionNorm     1
#define rxDistributionPois     2
#define rxDistributionBinom    3
#define rxDistributionBeta     4
#define rxDistributionT        5
#define rxDistributionChisq    6
#define rxDistributionDexp     7
#define rxDistributionF        8
#define rxDistributionGeom     9
#define rxDistributionHyper   10
#define rxDistributionUnif    11
#define rxDistributionWeibull 12
#define rxDistributionCauchy  13
#define rxDistributionGamma   14
#define rxDistributionOrdinal 15
#define rxDistributionN2ll    16
#define rxDistributionDnorm   17
#define rxDistributionNbinom  18
#define rxDistributionNbinomMu 19
#define rxDistributionTte     20

static inline void _splitYj(int *yj, int *dist,  int *trans) {
  *dist  = *yj/10;
  *trans = *yj - *dist*10;
  *dist  = *dist + 1;
}
// Inverse
static inline double _powerDi(double x, double lambda, int yj0, double low, double high)  __attribute__((unused));
static inline double _powerDi(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double x0=x, ret, l2, yjd;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch(yj){
  case 9: // inverse-Box-Cox followed by pnorm
    yjd = _powerDi(x, lambda, 0, low, high);
    return (high-low)*Rf_pnorm5(yjd, 0, 1, 1, 0)+low;
  case 8: // inverse-Box-Cox followed by expit
    yjd = _powerDi(x, lambda, 0, low, high);
    return (high-low)/(1+exp(-yjd))+low;
  case 7: // inverse-Yeo Johnson followed by pnorm
    yjd = _powerDi(x, lambda, 1, low, high);
    return (high-low)*Rf_pnorm5(yjd, 0, 1, 1, 0)+low;
  case 6: // probitInverse
    return (high-low)*Rf_pnorm5(x, 0, 1, 1, 0)+low;
  case 5: // inverse-Yeo-Johnson followed by expit
    yjd = _powerDi(x, lambda, 1, low, high);
    return (high-low)/(1+exp(-yjd))+low;
  case 4:
    return (high-low)/(1+exp(-x))+low; // expit
  case 3:
    return exp(x);
  case 2:
    return x;
  case 0:
    if (lambda == 1.0) return (x+1.0);
    if (lambda == 0) return exp(x);
    // (x^lambda-1)/lambda=y
    // (lambda*y+1)^(1/lambda)
    x0 = x*lambda+1.0;
    if (x0 <= _eps) return _eps;
    ret = pow(x0, 1.0/lambda);
    if (ISNA(ret)) {
      // Warning?
      return _eps;
    }
    return ret;
  case 1:
    if (lambda == 1.0) return x;
    if (x >= 0){
      // log(x+1)= y; exp(y)-1=x
      if (lambda == 0) return expm1(x);
      // ((x+1)^lambda-1)/lambda=y
      // (y*lambda+1)^(1/y)-1=y
      return pow(x*lambda+1.0, 1.0/lambda)-1.0;
    } else {
      // (-(1-x)^(2-lambda)-1)/(2-lambda)
      if (lambda ==  2.0) return -expm1(-x);
      // (-(1-x)^(2-lambda)-1)/(2-lambda) = y
      l2 = (2.0 - lambda);
      return 1.0 - pow(1.0 - l2*x, 1.0/l2);
    }
  }
  return NA_REAL;
}

static inline double _powerD(double x, double lambda, int yj0, double low, double high)  __attribute__((unused));
static inline double _powerD(double x, double lambda, int yj0, double low, double high) {
  if (!R_finite(x)) return NA_REAL;
  double x0=x, l2, p;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch (yj) {
  case 9: // probit followed by Box-Cox
    return _powerD(_powerD(x, lambda, 6, low, high), lambda, 0, low, high);
  case 8: // logit followed by Box-Cox
    return _powerD(_powerD(x, lambda, 4, low, high), lambda, 0, low, high);
  case 7:
    p = (x-low)/(high-low);
    if (p >= 1) return R_NaN;
    if (p <= 0) return R_NaN;
    /* REprintf("%f %f %f\n", x, p, -log(1/p-1)); */
    p = Rf_qnorm5(p, 0, 1, 1, 0);
    if (lambda == 1.0) return p;
    if (p >= 0){
      if (lambda == 0) return log1p(p);
      return (pow(p + 1.0, lambda) - 1.0)/lambda;
    } else {
      if (lambda == 2.0) return -log1p(-p);
      l2 = 2.0 - lambda;
      return (1.0 - pow(1.0 - p, l2))/l2;
    }
  case 6: // probitNorm
    p = (x-low)/(high-low);
    if (p >= 1) return R_NaN;
    if (p <= 0) return R_NaN;
    /* REprintf("%f %f %f\n", x, p, -log(1/p-1)); */
    return Rf_qnorm5(p, 0, 1, 1, 0);
  case 5: // logit followed by yeo-johnson
    if (!(x > low && x < high)) return R_NaN;
    p = log(x-low) - log(high-x);
    if (lambda == 1.0) return p;
    if (p >= 0){
      if (lambda == 0) return log1p(p);
      return (pow(p + 1.0, lambda) - 1.0)/lambda;
    } else {
      if (lambda == 2.0) return -log1p(-p);
      l2 = 2.0 - lambda;
      return (1.0 - pow(1.0 - p, l2))/l2;
    }
  case 4: // logitNorm
    if (!(x > low && x < high)) return R_NaN;
    return log(x-low) - log(high-x);
  case 3: // logNorm
    if (x <= _eps) x0= _eps;
    return log(x0);
  case 2: // norm
    return x;
  case 0: // boxCoxNorm
    if (lambda == 1.0) return x-1.0;
    if (x <= _eps) x0= _eps;
    if (lambda ==  0.0) return log(x0);
    return (pow(x0, lambda) - 1.0)/lambda;
  case 1: // yeoJohnsonNorm
    if (lambda == 1.0) return x;
    if (x >= 0){
      if (lambda == 0) return log1p(x);
      return (pow(x + 1.0, lambda) - 1.0)/lambda;
    } else {
      if (lambda == 2.0) return -log1p(-x);
      l2 = 2.0 - lambda;
      return (1.0 - pow(1.0 - x, l2))/l2;
    }
  }
  return NA_REAL;
}

static inline double _powerDD(double x, double lambda, int yj0, double low, double high)  __attribute__((unused));
static inline double _powerDD(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double x0 = x, xl, hl,eri;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch(yj){
  case 9: // boxCox'(probit(x))*probit'(x)
    return _powerDD(_powerD(x, lambda, 6, low, high), lambda, 0, low, high)*_powerDD(x, lambda, 6, low, high);
  case 8: // boxCox'(logit(x))*logit'(x)
    return _powerDD(_powerD(x, lambda, 4, low, high), lambda, 0, low, high)*_powerDD(x, lambda, 4, low, high);
  case 7:
    // Subs(Derivative(yeoJohnson(_xi_1), _xi_1), (_xi_1), (logit(x)))*Derivative(logit(x), x)
    return _powerDD(_powerD(x, lambda, 6, low, high), lambda, 1, low, high)*_powerDD(x, lambda, 6, low, high);
  case 6: // derivative
    // 2.82842712474619*M_SQRT_PI/2*exp((erfinv(-1+2*(-low+x)/(high-low)))^2)/(high-low)
    hl = (high-low);
    eri = erfinv(-1+2*(-low+x)/hl);
    return 2.506628274631000241612*exp(eri*eri)/hl;
  case 5: // logit followed by yeo-johnson  yeoJohnson(logit(x))
    // Subs(Derivative(yeoJohnson(_xi_1), _xi_1), (_xi_1), (logit(x)))*Derivative(logit(x), x)
    return _powerDD(_powerD(x, lambda, 4, low, high), lambda, 1, low, high)*_powerDD(x, lambda, 4, low, high);
  case 4: // logitNorm
    xl = (x-low);
    hl = (high - low);
    return hl/(xl*(hl-xl));
  case 3:
    if (x <= _eps) x0 = _eps;
    return 1/x0;
  case 2:
    return 1.0;
  case 0:
    if (lambda == 1.0) return 1.0;
    if (x <= _eps) x0 = _eps;
    if (lambda == 0.0) return 1/x0;
    // pow(x,lambda)/lambda - 1/lambda
    return pow(x0, lambda-1);
  case 1: // Yeo Johnson derivative
    if (lambda ==  1.0) return 1.0;
    if (x >= 0){
      if (lambda == 0.0) return 1.0/(x + 1.0);
      return pow(x + 1.0, lambda-1.0);
    } else {
      if (lambda == 2.0) return 1/(1.0 - x);
      return pow(1.0 - x, 1.0-lambda);
    }
  }
  return NA_REAL;
}

static inline double _powerDDD(double x, double lambda, int yj0, double low, double high) __attribute__((unused));
static inline double _powerDDD(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double x0 = x, hl, xl,  t1, dL, eri;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch(yj){
  case 9:
    // bc''(probit(x))*probit'(x)^2 + bc'(probit(x))*probit''(x)
    dL = _powerDD(x, lambda, 6, low, high);
    t1 = _powerD(x, lambda, 6, low, high);
    return dL*dL*_powerDDD(t1, lambda, 0, low, high) +
      _powerDD(t1, lambda, 0, low, high)*_powerDDD(x, lambda, 6, low, high);
  case 8:
    // bc''(logit(x))*logit'(x)^2 + bc'(logit(x))*logit''(x)
    dL = _powerDD(x, lambda, 4, low, high);
    t1 = _powerD(x, lambda, 4, low, high);
    return dL*dL*_powerDDD(t1, lambda, 0, low, high) +
      _powerDD(t1, lambda, 0, low, high)*_powerDDD(x, lambda, 4, low, high);
  case 7:
    // yj''(probit(x))*probit'(x)^2 + yj'(probit(x))*probit''(x)
    dL = _powerDD(x, lambda, 6, low, high);
    t1 = _powerD(x, lambda, 6, low, high);
    return dL*dL*_powerDDD(t1, lambda, 1, low, high) +
      _powerDD(t1, lambda, 1, low, high)*_powerDDD(x, lambda, 6, low, high);
  case 6: // derivative
    //10.026513098524*exp(erfinv(-1+2*(-low+x)/(high-low))^2)*M_SQRT_PI/2*exp((erfinv(-1+2*(-low+x)/(high-low)))^2)*erfinv(-1+2*(-low+x)/(high-low))/(high-low)^2
    hl = (high-low);
    eri = erfinv(-1+2*(-low+x)/hl);
    return 8.885765876316728650863*exp(2*eri*eri)*eri/(hl*hl);
  case 5:
    // yj''(logit(x))*logit'(x)^2 + yj'(logit(x))*logit''(x)
    dL = _powerDD(x, lambda, 4, low, high);
    t1 = _powerD(x, lambda, 4, low, high);
    return dL*dL*_powerDDD(t1, lambda, 1, low, high) +
      _powerDD(t1, lambda, 1, low, high)*_powerDDD(x, lambda, 4, low, high);
  case 4: // logit
    // d2/dx2 logit((x-low)/(high-low)) = 1/(high-x)^2 - 1/(x-low)^2
    hl = (high - low);
    xl = (-low + x);
    t1 = hl - xl;
    return 1.0/(t1*t1) - 1.0/(xl*xl);
  case 3:
    if (x <= _eps) x0 = _eps;
    return -1/(x0*x0);
  case 2:
    return 0;
  case 0:
    if (lambda == 1.0) return 0;
    if (x <= _eps) x0 = _eps;
    if (lambda == 0.0) return -1/(x0*x0);
    // pow(x,lambda)/lambda - 1/lambda
    return (lambda-1)*pow(x0, lambda-2);
  case 1:
    if (lambda == 1.0) return 0;
    if (x >= 0){
      if (lambda ==  0.0) return -1/((x + 1.0)*(x + 1.0));
      return (lambda-1.0)*pow(x + 1.0, lambda-2.0);
    } else {
      if (lambda == 2.0) return 1/((1.0 - x)*(1.0 - x));
      return -(1.0-lambda)*pow(1.0 - x, -lambda);
    }
  }
  return NA_REAL;
}

// Third and fourth x-derivatives of the both-sides transform (rxTBSd3/rxTBSd4): d[k] is the k-th derivative.
// Box-Cox (and log, lambda = 0) of b; orders 3 and 4 are 0 at or below the clamp, where rxTBSd2 is constant
static inline void _bcD4(double b, double lam, double *d) __attribute__((unused));
static inline void _bcD4(double b, double lam, double *d) {
  int flat = b <= _eps;
  if (flat) b = _eps;
  d[1] = pow(b, lam - 1.0);
  d[2] = (lam - 1.0)*pow(b, lam - 2.0);
  d[3] = flat ? 0.0 : (lam - 1.0)*(lam - 2.0)*pow(b, lam - 3.0);
  d[4] = flat ? 0.0 : (lam - 1.0)*(lam - 2.0)*(lam - 3.0)*pow(b, lam - 4.0);
}
// Yeo-Johnson of x: Box-Cox of 1 + x, or the reflected one of 1 - x
static inline void _yjD4(double x, double lam, double *d) __attribute__((unused));
static inline void _yjD4(double x, double lam, double *d) {
  if (x >= 0) {
    _bcD4(x + 1.0, lam, d);
  } else {
    _bcD4(1.0 - x, 2.0 - lam, d);
    d[2] = -d[2];
    d[4] = -d[4];
  }
}
// logit, from the distances to the two bounds
static inline void _logitD4(double x, double low, double high, double *d) __attribute__((unused));
static inline void _logitD4(double x, double low, double high, double *d) {
  double a = 1.0/(x - low), b = 1.0/(high - x);
  d[1] = a + b;
  d[2] = b*b - a*a;
  d[3] = 2.0*(a*a*a + b*b*b);
  d[4] = 6.0*(b*b*b*b - a*a*a*a);
}
// probit, from the normal quantile z of the nearer bound's probability
static inline void _probitD4(double x, double low, double high, double *d) __attribute__((unused));
static inline void _probitD4(double x, double low, double high, double *d) {
  double hl = high - low, lo = (x - low)/hl, hi = (high - x)/hl, z, g;
  if (!(lo > 0 && hi > 0)) {
    d[1] = d[2] = d[3] = d[4] = R_NaN;
    return;
  }
  z = (lo <= hi) ? Rf_qnorm5(lo, 0, 1, 1, 0) : -Rf_qnorm5(hi, 0, 1, 1, 0);
  g = 2.506628274631000241612*exp(0.5*z*z)/hl;
  d[1] = g;
  d[2] = z*g*g;
  d[3] = (1.0 + 2.0*z*z)*g*g*g;
  d[4] = z*(7.0 + 6.0*z*z)*g*g*g*g;
}
// the third (order 3) or fourth derivative of g(p(x)) from the derivatives of g and p
static inline double _tbsChain34(const double *g, const double *p, int order) __attribute__((unused));
static inline double _tbsChain34(const double *g, const double *p, int order) {
  double p1 = p[1], p2 = p[2];
  if (order == 3) return g[3]*p1*p1*p1 + 3.0*g[2]*p1*p2 + g[1]*p[3];
  return g[4]*p1*p1*p1*p1 + 6.0*g[3]*p1*p1*p2 + g[2]*(3.0*p2*p2 + 4.0*p1*p[3]) + g[1]*p[4];
}
static inline double _powerD34(double x, double lambda, int yj0, double low, double high, int order) __attribute__((unused));
static inline double _powerD34(double x, double lambda, int yj0, double low, double high, int order) {
  if (!R_finite(x)) return NA_REAL;
  double p[5], g[5], t;
  int yj, dist, inner;
  _splitYj(&yj0, &dist, &yj);
  switch(yj){
  case 2: // norm
    return 0;
  case 0: // boxCoxNorm
    _bcD4(x, lambda, g);
    return g[order];
  case 3: // logNorm
    _bcD4(x, 0.0, g);
    return g[order];
  case 1: // yeoJohnsonNorm
    _yjD4(x, lambda, g);
    return g[order];
  case 4: case 5: case 8: // logit, alone or followed by yeoJohnson or boxCox
    inner = 4;
    _logitD4(x, low, high, p);
    break;
  case 6: case 7: case 9: // probit, alone or followed by yeoJohnson or boxCox
    inner = 6;
    _probitD4(x, low, high, p);
    break;
  default:
    return NA_REAL;
  }
  if (yj == inner) return p[order];
  t = _powerD(x, lambda, inner, low, high);
  if (yj >= 8) {
    _bcD4(t, lambda, g);
    if (t <= _eps) {
      // clamped: g' and g'' are constants in rxTBSd2 = g''*p'^2 + g'*p''
      if (order == 3) return 2.0*g[2]*p[1]*p[2] + g[1]*p[3];
      return 2.0*g[2]*(p[2]*p[2] + p[1]*p[3]) + g[1]*p[4];
    }
  } else {
    _yjD4(t, lambda, g);
  }
  return _tbsChain34(g, p, order);
}

// Box-Cox VALUE lambda-derivatives at base b (>0), exponent lam.  y=(b^lam-1)/lam;
// near lam=0, y ~ ln b + lam*(ln b)^2/2 + lam^2*(ln b)^3/6 gives the removable-singularity limits.
static inline double _bcDL(double b, double lam) __attribute__((unused));
static inline double _bcDL(double b, double lam){ // dy/dlam
  if (b <= _eps) b = _eps;
  double lb = log(b);
  if (lam == 0.0) return 0.5*lb*lb;
  double bl = pow(b, lam);
  return bl*lb/lam - (bl - 1.0)/(lam*lam);
}
static inline double _bcDLx(double b, double lam) __attribute__((unused));
static inline double _bcDLx(double b, double lam){ // d2y/(dlam db)
  if (b <= _eps) b = _eps;
  return pow(b, lam - 1.0)*log(b);
}
static inline double _bcDL2(double b, double lam) __attribute__((unused));
static inline double _bcDL2(double b, double lam){ // d2y/dlam2
  if (b <= _eps) b = _eps;
  double lb = log(b);
  if (lam == 0.0) return lb*lb*lb/3.0;
  double bl = pow(b, lam);
  return bl*lb*lb/lam - 2.0*bl*lb/(lam*lam) + 2.0*(bl - 1.0)/(lam*lam*lam);
}
// Yeo-Johnson VALUE lambda-derivatives (x>=0: base x+1, exp lam; x<0: base 1-x, exp 2-lam,
// with the extra chain-rule signs from d(2-lam)/dlam=-1 and d(1-x)/dx=-1).
static inline double _yjDL(double x, double lam) __attribute__((unused));
static inline double _yjDL(double x, double lam){
  if (x >= 0) return _bcDL(x + 1.0, lam);
  return _bcDL(1.0 - x, 2.0 - lam);
}
static inline double _yjDLx(double x, double lam) __attribute__((unused));
static inline double _yjDLx(double x, double lam){
  if (x >= 0) return _bcDLx(x + 1.0, lam);
  return -_bcDLx(1.0 - x, 2.0 - lam);
}
static inline double _yjDL2(double x, double lam) __attribute__((unused));
static inline double _yjDL2(double x, double lam){
  if (x >= 0) return _bcDL2(x + 1.0, lam);
  return -_bcDL2(1.0 - x, 2.0 - lam);
}

// d(tbs)/dlambda -- the VALUE lambda-derivative of the both-sides transform (rxTBSdL).
static inline double _powerDLambda(double x, double lambda, int yj0, double low, double high) __attribute__((unused));
static inline double _powerDLambda(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double p; int yj, dist;
  _splitYj(&yj0, &dist, &yj);
  switch(yj){
  case 0: return _bcDL(x, lambda);                     // boxCox
  case 1: return _yjDL(x, lambda);                     // yeoJohnson
  case 2: case 3: case 4: case 6: return 0.0;          // norm/logNorm/logit/probit: no lambda
  case 5: // logit then yeoJohnson
    if (!(x > low && x < high))
      return R_NaN;
    p = log(x-low) - log(high-x);
    return _yjDL(p, lambda);
  case 7: // probit then yeoJohnson
    p = (x-low)/(high-low);
    if (p >= 1 || p <= 0)
      return R_NaN;
    p = Rf_qnorm5(p, 0, 1, 1, 0);
    return _yjDL(p, lambda);
  case 8: // logit then boxCox
    p = _powerD(x, lambda, 4, low, high); if (ISNAN(p)) return p;
    return _bcDL(p, lambda);
  case 9: // probit then boxCox
    p = _powerD(x, lambda, 6, low, high); if (ISNAN(p)) return p;
    return _bcDL(p, lambda);
  }
  return NA_REAL;
}
// d2(tbs)/dlambda2 (rxTBSdL2).
static inline double _powerDLambda2(double x, double lambda, int yj0, double low, double high) __attribute__((unused));
static inline double _powerDLambda2(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double p; int yj, dist;
  _splitYj(&yj0, &dist, &yj);
  switch(yj){
  case 0:
    return _bcDL2(x, lambda);
  case 1:
    return _yjDL2(x, lambda);
  case 2:
  case 3:
  case 4:
  case 6:
    return 0.0;
  case 5:
    if (!(x > low && x < high))
      return R_NaN;
    p = log(x-low) - log(high-x);
    return _yjDL2(p, lambda);
  case 7:
    p = (x-low)/(high-low);
    if (p >= 1 || p <= 0)
      return R_NaN;
    p = Rf_qnorm5(p, 0, 1, 1, 0);
    return _yjDL2(p, lambda);
  case 8:
    p = _powerD(x, lambda, 4, low, high);
    if (ISNAN(p))
      return p;
    return _bcDL2(p, lambda);
  case 9:
    p = _powerD(x, lambda, 6, low, high);
    if (ISNAN(p))
      return p;
    return _bcDL2(p, lambda);
  }
  return NA_REAL;
}
// d2(tbs)/(dlambda dx) (rxTBSdLx).  For the logit/probit-composed cases the inner transform p
// is lambda-free, so d/dx chains through dp/dx = _powerDD(x, lambda, <innerYj>, low, high).
static inline double _powerDLambdaX(double x, double lambda, int yj0, double low, double high) __attribute__((unused));
static inline double _powerDLambdaX(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double p; int yj, dist;
  _splitYj(&yj0, &dist, &yj);
  switch(yj){
  case 0:
    return _bcDLx(x, lambda);
  case 1:
    return _yjDLx(x, lambda);
  case 2:
  case 3:
  case 4:
  case 6:
    return 0.0;
  case 5:
    if (!(x > low && x < high))
      return R_NaN;
    p = log(x-low) - log(high-x);
    return _yjDLx(p, lambda)*_powerDD(x, lambda, 4, low, high);
  case 7:
    p = (x-low)/(high-low);
    if (p >= 1 || p <= 0)
      return R_NaN;
    p = Rf_qnorm5(p, 0, 1, 1, 0);
    return _yjDLx(p, lambda)*_powerDD(x, lambda, 6, low, high);
  case 8:
    p = _powerD(x, lambda, 4, low, high);
    if (ISNAN(p))
      return p;
    return _bcDLx(p, lambda)*_powerDD(x, lambda, 4, low, high);
  case 9:
    p = _powerD(x, lambda, 6, low, high);
    if (ISNAN(p))
      return p;
    return _bcDLx(p, lambda)*_powerDD(x, lambda, 6, low, high);
  }
  return NA_REAL;
}

static inline double _powerL(double x, double lambda, int yj0, double low, double high) __attribute__((unused));
static inline double _powerL(double x, double lambda, int yj0, double low, double high){
  if (!R_finite(x)) return NA_REAL;
  double x0 = x, hl, xl, hl2, eri;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch(yj){
  case 9:
    return _powerL(_powerD(x, lambda, 6, low, high), lambda, 0, low, high)+_powerL(x, lambda, 6, low, high);
  case 8:
    return _powerL(_powerD(x, lambda, 4, low, high), lambda, 0, low, high)+_powerL(x, lambda, 4, low, high);
  case 7:
    return log(_powerDD(_powerD(x, lambda, 6, low, high), lambda, 1, low, high))+log(_powerDD(x, lambda, 6, low, high));
  case 6:
    hl = (high-low);
    eri = erfinv(-1+2*(-low+x)/hl);
    return 0.918938533204672669541 +eri*eri-log(hl);
  case 5:
    // Subs(Derivative(yeoJohnson(_xi_1), _xi_1), (_xi_1), (logit(x)))*Derivative(logit(x), x)
    return log(_powerDD(_powerD(x, lambda, 4, low, high), lambda, 1, low, high))+log(_powerDD(x, lambda, 4, low, high));
  case 4: // logit d/dx(logit(x))
    xl = (x-low);
    if (xl <= _eps) xl = _eps;
    hl = (high - low);
    hl2 = hl-xl;
    if (hl2 <= _eps) hl2 = _eps;
    return log(hl)-log(xl)-log(hl2);
    /* return 0; */
  case 3:
    if (x <= _eps) x0 = _eps;
    return -log(x0);
  case 2:
    return 0;
  case 0:
    if (lambda == 1.0) return 0;
    if (x <= _eps) x0 = _eps;
    return (lambda - 1.0)*log(x0);
  case 1:
    if (x >= 0) return (lambda - 1.0)*log1p(x);
    return (1.0-lambda)*log1p(-x);
  }
  return NA_REAL;
  // d = 0.0 for cox box
  // d = 1.0 fo  Yeo- Johnson
  // logLik approximation
  // y^(lambda)/lambda - 1/lambda
  // dh/dy = y^(lambda-1)
  // log(dh/dy) = (lambda-1)*log(y) + log(lambda)
  //
  // (x + 1.0)^(lambda)/lambda - 1/lambda
  // dh/dy = (x+1.0)^(lambda-1)
  // log(dh/dy) = (lambda-1)*log(x+1.0)

  // For negative values yj becomes
  // (-x+1)^(2-lambda)/(2-lambda) - 1/(2-lambda)
  // dh/dy = (-x+1)^(1-lambda)
  // log(dh/dy) = (1-lambda)*log(-x+1)
}

// extra liklihood
static inline double _powerDL(double x, double lambda, int yj0, double low, double hi) __attribute__((unused));
static inline double _powerDL(double x, double lambda, int yj0, double low, double hi) {
  // d(logLik/dlambda)
  if (!R_finite(x)) return NA_REAL;
  double x0 = x;
  int yj, dist;
  _splitYj(&yj0, &dist,  &yj);
  switch (yj){
  case 9:
    return _powerDL(_powerD(x, lambda, 6, low, hi), lambda, 0, low, hi);
  case 8:
    return _powerDL(_powerD(x, lambda, 4, low, hi), lambda, 0, low, hi);
  case 7:
    return _powerDL(_powerD(x, lambda, 6, low, hi), lambda, 1, low, hi);
  case 6:
    return 0; // does not depend on lambda
  case 5:
    return _powerDL(_powerD(x, lambda, 4, low, hi), lambda, 1, low, hi);
  case 4:
    // For logit norm, no dependence on lambda
    return 0;
  case 3:
    // log-Jacobian of logNorm is -log(x): no dependence on lambda
    return 0;
  case 2:
    // For normal transform no dependence of lambda
    return 0;
  case 0:
    // d/dlambda[(lambda-1)*log(x)] = log(x) for every lambda
    if (x <= _eps) x0 = _eps;
    return log(x0);
  case 1:
    // d/dlambda[(lambda-1)*log1p(x)] and d/dlambda[(1-lambda)*log1p(-x)]
    if (x >= 0) return log1p(x);
    return -log1p(-x);
  }
  return NA_REAL;
  // d = 0.0 for cox box
  // d = 1.0 fo  Yeo- Johnson
  // logLik approximation
  // y^(lambda)/lambda - 1/lambda
  // dh/dy = y^(lambda-1)
  // log(dh/dy) = (lambda-1)*log(y) + log(lambda)
  //
  // (x + 1.0)^(lambda)/lambda - 1/lambda
  // dh/dy = (x+1.0)^(lambda-1)
  // log(dh/dy) = (lambda-1)*log(x+1.0)

  // For negative values yj becomes
  // (-x+1)^(2-lambda)/(2-lambda) - 1/(2-lambda)
  // dh/dy = (-x+1)^(1-lambda)
  // log(dh/dy) = (1-lambda)*log(-x+1)
}

static inline double abs1(double x){
  if (x == 0.0) return 1.0;
  return fabs(x);
}
static inline double dabs1(double x){
  return (x>0)-(x<0);
}

static inline double dabs(double x) {
  return (x>0)-(x<0);
}

static inline double dabs2(double x) {
  return 0.0;
}

// Event ("jump") sensitivity shape of one model: its dims and dosing-derivative functions.  Every read goes through
// _rxEsCur, so a thread can solve under its own shape (rxode2EventSensThreadShape()) while other threads keep the
// installed one (_rxEsG).  The names below are the former globals.
typedef struct rxEsShape {
  unsigned int magic;
  int size;
  int es_Active;
  int es_NState;
  int es_NParam;
  int es_NParam2;
  int es_NParam3;
  int es_UseCalcJac;
  int es_Sym;
  const int *es_SymTab;
  const int *es_I2;
  int es_I2Need;
  int es_I2Ns;
  int es_PrN;
  const int *es_PrOff;
  const int *es_PrCmt;
  t_dF es_dFEs;
  t_dLag es_dLagEs;
  t_dRate es_dRateEs;
  t_dDur es_dDurEs;
  t_dF es_d2FEs;
  t_dLag es_d2LagEs;
  t_dRate es_d2RateEs;
  t_dDur es_d2DurEs;
  t_dF es_d3FEs;
  t_dF es_dFQEs;
  t_dLag es_dLagJacEs;
  t_dLag es_dLagQEs;
  t_dDur es_dDurQEs;
  t_dLag es_dMtEs;
  t_DUR es_durEsFn;
  t_dydt es_dydtEs;
  t_dydt es_owner; // the model the shape was loaded for (see rxEsIsForeign())
  t_dydt es_jacSrc; // saved shape: the model an implicit method's Jacobian model (es_dydtEs) stands for, or NULL
  t_calc_jac es_calcJac; // its analytic Jacobian, for handle_evid (matExp()/indLin() jumps)
} rxEsShape;
#if defined(__cplusplus)
  extern "C" rxEsShape _rxEsG;
  extern "C" __thread rxEsShape *_rxEsCur;
#else
  extern rxEsShape _rxEsG;
  extern __thread rxEsShape *_rxEsCur;
#endif
#define _rxEsActive (_rxEsCur->es_Active)
#define _rxEsNState (_rxEsCur->es_NState)
#define _rxEsNParam (_rxEsCur->es_NParam)
#define _rxEsNParam2 (_rxEsCur->es_NParam2)
#define _rxEsNParam3 (_rxEsCur->es_NParam3)
#define _rxEsUseCalcJac (_rxEsCur->es_UseCalcJac)
#define _rxEsSym (_rxEsCur->es_Sym)
#define _rxEsSymTab (_rxEsCur->es_SymTab)
#define _rxEsI2 (_rxEsCur->es_I2)
#define _rxEsI2Need (_rxEsCur->es_I2Need)
#define _rxEsI2Ns (_rxEsCur->es_I2Ns)
#define _rxEsPrN (_rxEsCur->es_PrN)
#define _rxEsPrOff (_rxEsCur->es_PrOff)
#define _rxEsPrCmt (_rxEsCur->es_PrCmt)
#define dFEs (_rxEsCur->es_dFEs)
#define dLagEs (_rxEsCur->es_dLagEs)
#define dRateEs (_rxEsCur->es_dRateEs)
#define dDurEs (_rxEsCur->es_dDurEs)
#define d2FEs (_rxEsCur->es_d2FEs)
#define d2LagEs (_rxEsCur->es_d2LagEs)
#define d2RateEs (_rxEsCur->es_d2RateEs)
#define d2DurEs (_rxEsCur->es_d2DurEs)
#define d3FEs (_rxEsCur->es_d3FEs)
#define dFQEs (_rxEsCur->es_dFQEs)
#define dLagJacEs (_rxEsCur->es_dLagJacEs)
#define dLagQEs (_rxEsCur->es_dLagQEs)
#define dDurQEs (_rxEsCur->es_dDurQEs)
#define dMtEs (_rxEsCur->es_dMtEs)
#define durEsFn (_rxEsCur->es_durEsFn)
#define dydtEs (_rxEsCur->es_dydtEs)
#define _rxEsOwner (_rxEsCur->es_owner)
#define calcJacEs (_rxEsCur->es_calcJac)

#if defined(__cplusplus)
  extern "C" rx_solve rx_global;
  extern "C" rx_solving_options op_global;
  extern "C" rx_solving_options_ind *inds_global;
  extern "C" rx_solving_options_ind *inds_thread;
  // Event ("jump") sensitivities: model dF/dLag/dydt functions + runtime dims
  // (defined in par_solve.cpp); used by handle_evid to inject dosing-parameter
  // jumps.  dydt provides the Jacobian column by central difference.
  // matExp()/indLin() models have no functional dydt() (the primal system is
  // solved by matrix-exponential propagation, not RHS evaluation), so the
  // dtau/lag jump row's usual central-difference-of-dydt Jacobian column is
  // always zero for them. `_rxEsUseCalcJac` (set alongside the dims, from the
  // model's `mv$indLin`) tells handle_evid to read the Jacobian column from
  // `calc_jac` instead for such models (populated via explicit df/dy lines
  // rxSensMatExp() emits from its already-known Jacobian).
  extern "C" t_calc_jac calc_jac;
  // set (per thread) while ind_solve() integrates a model that is not the one the installed event-sensitivity shape
  // belongs to; _esOn() is the shape's activity for the solve running on this thread
  extern thread_local int _rxEsForeign;
  // _rxEsActive 2 is the reset-only layout of an eventSens = "fd" model (.rxEventSensReset()): replace, multiply and
  // turn-off records act on its sensitivities, and no jump does
  static inline int _esOn(void) { return _rxEsActive == 1 && !_rxEsForeign; }
  extern "C" thread_local int _esSSDurOffCmt;
  extern "C" thread_local int _esSSRateOffCmt;
  extern "C" thread_local int _esSSFOffCmt;
  extern "C" thread_local int _esSSDDurOffCmt;
  extern "C" thread_local double _esSSAmt;
  extern "C" thread_local double _esSSFDur;
  extern "C" thread_local double _esSSFT0;
  extern "C" thread_local int _esSSOffN;
  extern "C" thread_local int _esSSIdx0;
  extern "C" thread_local int _esSSIdx1;
  extern "C" thread_local int _esSSRec;
  extern "C" thread_local double _esSSF;
  extern "C" thread_local double *_esSSdF;
  extern "C" void _esSSClear(int keep);
  extern "C" void _esSSCancelled(rx_solving_options_ind *ind, int n0);
  extern "C" int _esSSSelect(rx_solving_options_ind *ind);
  extern "C" void _esSSStore(void);
  extern "C" double _esSSLagTime(rx_solving_options_ind *ind, double t);
  extern "C" int _esSSLagRec(rx_solving_options_ind *ind);
#else
  extern rx_solve rx_global;
  extern rx_solving_options op_global;
  extern rx_solving_options_ind *inds_global;
  extern rx_solving_options_ind *inds_thread;
  extern t_calc_jac calc_jac;
  extern __thread int _esSSDurOffCmt;
  extern __thread int _esSSRateOffCmt;
  extern __thread int _esSSFOffCmt;
  extern __thread int _esSSDDurOffCmt;
  extern __thread double _esSSAmt;
  extern __thread double _esSSFDur;
  extern __thread double _esSSFT0;
  extern __thread int _esSSOffN;
  extern __thread int _esSSIdx0;
  extern __thread int _esSSIdx1;
  extern __thread int _esSSRec;
  extern __thread double _esSSF;
  extern __thread double *_esSSdF;
  void _esSSClear(int keep);
  void _esSSCancelled(rx_solving_options_ind *ind, int n0);
  int _esSSSelect(rx_solving_options_ind *ind);
  void _esSSStore(void);
  double _esSSLagTime(rx_solving_options_ind *ind, double t);
  int _esSSLagRec(rx_solving_options_ind *ind);
#endif



#endif
#if defined(__cplusplus)
}
#endif
