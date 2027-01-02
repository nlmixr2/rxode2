#ifndef __RXODE2PTR_H__
#define __RXODE2PTR_H__

#include "rxode2.h"
#include "rxode2LinCmtAdj.h"

#if defined(__cplusplus)
extern "C" {
#endif

  typedef SEXP (*_rxode2_rxRmvnSEXP_t)(SEXP nSSEXP, SEXP muSSEXP, SEXP sigmaSSEXP, SEXP lowerSSEXP, SEXP upperSSEXP, SEXP ncoresSSEXP, SEXP isCholSSEXP, SEXP keepNamesSSEXP, SEXP aSSEXP, SEXP tolSSEXP, SEXP nlTolSSEXP, SEXP nlMaxiterSSEXP);
  extern _rxode2_rxRmvnSEXP_t _rxode2_rxRmvnSEXP_;

  // Adjoint objective-gradient backward sweep (src/adjoint.cpp); installed into
  // the downstream package's function-pointer table by iniRxodePtrs().
  typedef void (*rxode2AdjointSweep_t)(double *tg, double *J, double *dP, double *cover, int *obsK, int ns, int np, int nt, int nobs, double *out, int nCj, int *cjK, int *cjCmt, double *cjAlpha, int nDual, int *dualK, double *dualW, double *dualC);
  extern rxode2AdjointSweep_t rxode2AdjointSweep;

  // Full-trajectory adjoint sweep: dy_k(t_i)/dp for every state of interest,
  // output time, and parameter (adjoint counterpart of forward sensitivity's
  // rx__sens_<state>_BY_<param>__ columns); see src/adjoint.cpp for the layout.
  typedef void (*rxode2AdjointTrajSweep_t)(double *tg, double *J, double *dP, int ns, int np, int nt, int *outK, int nOut, int *stateIdx, int nStates, double *result, int nCj, int *cjK, int *cjCmt, double *cjAlpha, int nDual, int *dualK, double *dualW, double *dualC);
  extern rxode2AdjointTrajSweep_t rxode2AdjointTrajSweep;

  // Shared prior log-density kernel (nlmixr2/nlmixr2est#929, src/priorDensity.cpp):
  // pure C++, no R/Rcpp touch, safe from inside an OpenMP-parallel objective.
  // Build the spec once (R/priorDensity.R's rxPriorBuildSpec(), main thread
  // only) and call this per evaluation.
  typedef double (*rxPriorLogDensityEval_t)(const rx_prior_spec_t *spec, const double *theta, int thetaLen, const double *omega, int omegaDim, double *gradTheta, double *gradOmega);
  extern rxPriorLogDensityEval_t rxPriorLogDensityEval;
  typedef bool (*rxPriorOmegaToCholOmegaInvGrad_t)(const double *omegaBlock, int p, const double *gradOmegaBlock, double *gradCholOmegaInv);
  extern rxPriorOmegaToCholOmegaInvGrad_t rxPriorOmegaToCholOmegaInvGrad;

  // Set / get the current solve's exact ODE atol/rtol (for tightening the cov step).
  typedef void (*rxSetSolveAtolRtol_t)(double atol, double rtol);
  extern rxSetSolveAtolRtol_t rxSetSolveAtolRtol;
  typedef void (*rxGetSolveAtolRtol_t)(double *atol, double *rtol);
  extern rxGetSolveAtolRtol_t rxGetSolveAtolRtol;

  // threefry RNG engine entry points (src/rxthreefry.cpp); downstream packages
  // seed a per-subject stream with setSeedEng1(getRxSeed1(cores) + id) -- after
  // setRxThreadId() sets the OpenMP thread -- then draw with rxNormEng().
  typedef uint32_t (*getRxSeed1_t)(int ncores);
  extern getRxSeed1_t getRxSeed1;
  typedef void (*setSeedEng1_t)(uint32_t seed);
  extern setSeedEng1_t setSeedEng1;
  typedef void (*seedEng_t)(int ncores);
  extern seedEng_t seedEng;
  typedef double (*rxNormEng_t)(double mean, double sd);
  extern rxNormEng_t rxNormEng;
  typedef double (*rxUnifEng_t)(double low, double hi);
  extern rxUnifEng_t rxUnifEng;
  // Multivariate t (truncated by Botev and L'Ecuyer 2015 tilting): rxRmvtSetup()
  // solves the tilting once into *handle (sigma column-major d x d, the upper
  // Cholesky factor when isChol; NULL mu/lower/upper mean 0/-Inf/Inf; truncation
  // needs a finite nu >= 1).  rxRmvtDraw() writes n draws column-major (n x d)
  // from the current thread's engine (setRxThreadId() + setSeedEng1() as for
  // rxNormEng()); threads may share one handle.  Both return an RXMVT_* status
  // (rxode2.h).  Free with rxRmvtFree().
  typedef SEXP (*_rxode2_rxRmvtSEXP_t)(SEXP nS, SEXP muS, SEXP sigmaS, SEXP dfS, SEXP lowerS, SEXP upperS, SEXP ncoresS, SEXP isCholS, SEXP keepNamesS, SEXP aS, SEXP tolS, SEXP nlTolS, SEXP nlMaxiterS);
  extern _rxode2_rxRmvtSEXP_t _rxode2_rxRmvtSEXP_;
  typedef int (*rxRmvtSetup_t)(void **handle, int d, const double *mu, const double *sigma, int isChol, const double *lower, const double *upper, double nu, double a, double tol, double nlTol, int nlMaxiter);
  extern rxRmvtSetup_t rxRmvtSetup;
  typedef int (*rxRmvtDraw_t)(void *handle, double *out, int n);
  extern rxRmvtDraw_t rxRmvtDraw;
  typedef void (*rxRmvtFree_t)(void *handle);
  extern rxRmvtFree_t rxRmvtFree;
  // Per-observation CMT.  Returns 1 when the model has no CMT covariate (every
  // observation is compartment 1) but NA_INTEGER when the covariate is present and
  // this row's value is missing -- so "no compartment recorded" is distinguishable
  // from "compartment 1".  For the old lenient behaviour, map NA_INTEGER to 1.
  typedef int (*getIndCmt_t)(rx_solving_options* op, rx_solving_options_ind* ind, int kk);
  extern getIndCmt_t getIndCmt;
  // Writer for the CMT covariate (inverse of getIndCmt); lets a downstream
  // package re-base the CMT column without touching op->cmtCov / ind->cov_ptr.
  typedef void (*setIndCmt_t)(rx_solving_options* op, rx_solving_options_ind* ind, int kk, int cmt);
  extern setIndCmt_t setIndCmt;

  // Event ("jump") sensitivity shape.  A shape is one model's six dims
  // (active/nState/nParam/nParam2/nParam3/useCalcJac) plus its dosing-derivative
  // function pointers; rxode2 holds exactly one installed at a time.  To solve
  // peer models with different shapes through a shared solve pool, save the
  // installed shape into a caller-owned buffer of rxode2EventSensShapeSize()
  // bytes, install the batch's shape (rxode2EventSensLoadFull() from the model's
  // `trans`, or a previously saved buffer), solve, then restore:
  //
  //   std::vector<char> saved(rxode2EventSensShapeSize());
  //   rxode2EventSensShapeSave(saved.data(), saved.size());
  //   rxode2EventSensShapeRestore(peer.data(), peer.size());  // solve the batch
  //   rxode2EventSensShapeRestore(saved.data(), saved.size());
  //
  // Both take the buffer's capacity and refuse to touch a buffer that is too
  // small, so a mis-sized allocation fails cleanly instead of running off its
  // end.  The layout is opaque and may change between rxode2 versions: a buffer
  // rxode2 does not recognize is rejected rather than installed, and a buffer
  // must never be serialized or reused across sessions.  A saved shape also
  // holds pointers INTO the model's shared library, so unloading that model
  // (rxUnload()) invalidates it -- re-install with rxode2EventSensLoadFull()
  // rather than restoring a shape saved before the unload.  These globals are
  // read inside the OpenMP solve loops, so install and restore only at batch
  // boundaries, never from a parallel region or while a solve is running.
  // Neither calls Rf_error, so a C++ caller is not longjmp'd past its
  // destructors; both return 1 on success and 0 if the buffer was rejected.
  typedef int (*rxode2EventSensShapeSize_t)(void);
  extern rxode2EventSensShapeSize_t rxode2EventSensShapeSize;
  typedef int (*rxode2EventSensShapeSave_t)(void *buf, int bufSize);
  extern rxode2EventSensShapeSave_t rxode2EventSensShapeSave;
  typedef int (*rxode2EventSensShapeRestore_t)(const void *buf, int bufSize);
  extern rxode2EventSensShapeRestore_t rxode2EventSensShapeRestore;
  // Per-thread event-sensitivity shape, safe inside a parallel region (NULL: back to the installed one).  Not in the
  // pointer table: R_GetCCallable("rxode2", "rxode2EventSensThreadShape"), fetched on the main thread before the
  // parallel region (it is R API).  Sets do not nest.
#define RXODE2_ES_THREAD_SHAPE 1
  typedef int (*rxode2EventSensThreadShape_t)(const void *buf, int bufSize);
  // Install a model's shape from its `trans` vector (all six dims).
  typedef void (*rxode2EventSensLoadFull_t)(SEXP trans, int active, int nState, int nParam, int nParam2, int nParam3, int useCalcJac);
  extern rxode2EventSensLoadFull_t rxode2EventSensLoadFull;
  // Read / write the dims only (any getter pointer may be NULL to skip it).
  typedef void (*rxode2EventSensGetDims_t)(int *active, int *nState, int *nParam, int *nParam2, int *nParam3, int *useCalcJac);
  extern rxode2EventSensGetDims_t rxode2EventSensGetDims;
  typedef void (*rxode2EventSensSetDims_t)(int active, int nState, int nParam, int nParam2, int nParam3, int useCalcJac);
  extern rxode2EventSensSetDims_t rxode2EventSensSetDims;
  // Toggle the active flag only / turn the jumps off and zero the dims.
  typedef void (*rxode2EventSensSetActive_t)(int active);
  extern rxode2EventSensSetActive_t rxode2EventSensSetActive;
  typedef void (*rxode2EventSensDeactivate_t)(void);
  extern rxode2EventSensDeactivate_t rxode2EventSensDeactivate;

  // Per-individual ODE solve buffer-pointer swap (nlmixr2est impmap gradient):
  // save the originals, install private larger buffers for a higher-state
  // sensitivity solve (with setOpNeq), then restore.  getIndSolve() already
  // returns ind->solve.
  typedef void (*setIndSolvePtr_t)(rx_solving_options_ind* ind, double* solve);
  extern setIndSolvePtr_t setIndSolvePtr;
  typedef double *(*getIndSolveSave_t)(rx_solving_options_ind* ind);
  extern getIndSolveSave_t getIndSolveSave;
  typedef void (*setIndSolveSave_t)(rx_solving_options_ind* ind, double* solveSave);
  extern setIndSolveSave_t setIndSolveSave;
  typedef double *(*getIndSolveLast_t)(rx_solving_options_ind* ind);
  extern getIndSolveLast_t getIndSolveLast;
  typedef void (*setIndSolveLast_t)(rx_solving_options_ind* ind, double* solveLast);
  extern setIndSolveLast_t setIndSolveLast;
  typedef double *(*getIndSolveLast2_t)(rx_solving_options_ind* ind);
  extern getIndSolveLast2_t getIndSolveLast2;
  typedef void (*setIndSolveLast2_t)(rx_solving_options_ind* ind, double* solveLast2);
  extern setIndSolveLast2_t setIndSolveLast2;

  typedef int (*par_progress_t)(int c, int n, int d, int cores, clock_t t0, int stop);
  extern par_progress_t par_progress;

  typedef rx_solve *(*getRxSolve_t)(void);
  extern getRxSolve_t getRxSolve_;

  typedef void (*ind_solve_t)(rx_solve *rx, unsigned int cid, t_dydt_liblsoda dydt_lls,
                              t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                              t_dydt c_dydt, t_update_inis u_inis, int jt);
  extern ind_solve_t ind_solve;

  // ind_solve() with the model's own dosing-modifier functions and output function (see rx_peer_fns);
  // NULL `peer` is ind_solve().  Slot RXODE2_PEER_SOLVE_SLOT of the pointer table.
  typedef void (*ind_solve_peer_t)(rx_solve *rx, unsigned int cid, t_dydt_liblsoda dydt_lls,
                                   t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                                   t_dydt c_dydt, t_update_inis u_inis, int jt, const rx_peer_fns *peer);
  extern ind_solve_peer_t ind_solve_peer;

  typedef double (*getTime_t)(int idx, rx_solving_options_ind *ind);
  extern getTime_t getTime;

  typedef int (*isRstudio_t)(void);
  extern isRstudio_t isRstudio;

  typedef int (*iniSubjectE_t)(int solveid, int inLhs, rx_solving_options_ind *ind, rx_solving_options *op, rx_solve *rx,
                               t_update_inis u_inis);
  extern iniSubjectE_t iniSubjectE;

  typedef void (*sortIds_t)(rx_solve* rx, int ini);
  extern sortIds_t sortIds;

  typedef rx_solving_options* (*getSolvingOptions_t)(rx_solve* rx);
  extern getSolvingOptions_t getSolvingOptions;

  typedef rx_solving_options_ind *(*getSolvingOptionsInd_t)(rx_solve *rx, int id);
  extern getSolvingOptionsInd_t getSolvingOptionsInd;

  typedef SEXP (*_rxode2_rxModelVars_t)(SEXP);
  extern _rxode2_rxModelVars_t _rxode2_rxModelVars_;

  typedef void (*par_solve_t)(rx_solve *rx);
  extern par_solve_t par_solve;

  typedef const char *(*rxGetId_t)(int id);
  extern rxGetId_t rxGetId;

  typedef double (*getIndLambda_t)(rx_solving_options_ind* ind);
  extern getIndLambda_t getIndLambda;

  typedef int (*getIndLambdaYj_t)(rx_solving_options_ind* ind);
  extern getIndLambdaYj_t getIndLambdaYj;

  typedef double (*getIndLogitLow_t)(rx_solving_options_ind* ind);
  extern getIndLogitLow_t getIndLogitLow;

  typedef double (*getIndLogitHi_t)(rx_solving_options_ind* ind);
  extern getIndLogitHi_t getIndLogitHi;

  typedef void (*setIndParPtr_t)(rx_solving_options_ind* ind, int i, double val);
  extern setIndParPtr_t setIndParPtr;

  typedef double (*getIndParPtr_t)(rx_solving_options_ind* ind, int i);
  extern getIndParPtr_t getIndParPtr;

  typedef int (*getIndNallTimes_t)(rx_solving_options_ind* ind);
  extern getIndNallTimes_t getIndNallTimes;

  typedef void (*setIndIdx_t)(rx_solving_options_ind* ind, int j);
  extern setIndIdx_t setIndIdx;

  typedef int (*getIndIx_t)(rx_solving_options_ind* ind, int j);
  extern getIndIx_t getIndIx;

  typedef int (*getIndEvid_t)(rx_solving_options_ind* ind, int kk);
  extern getIndEvid_t getIndEvid;

  typedef double *(*getIndLhs_t)(rx_solving_options_ind* ind);
  extern getIndLhs_t getIndLhs;

  typedef int (*getIndNdoses_t)(rx_solving_options_ind* ind);
  extern getIndNdoses_t getIndNdoses;

  typedef int (*getIndNevid2_t)(rx_solving_options_ind* ind);
  extern getIndNevid2_t getIndNevid2;

  typedef void (*setIndSolve_t)(rx_solving_options_ind* ind, int solve);
  extern setIndSolve_t setIndSolve;

  typedef double *(*getIndSolve_t)(rx_solving_options_ind* ind);
  extern getIndSolve_t getIndSolve;

  typedef double (*getIndDv_t)(rx_solving_options_ind* ind, int j);
  extern getIndDv_t getIndDv;

  typedef int (*getIndYj_t)(rx_solving_options_ind* ind);
  extern getIndYj_t getIndYj;

  typedef double (*getIndLimit_t)(rx_solving_options_ind* ind, int kk);
  extern getIndLimit_t getIndLimit;

  typedef int (*getIndCens_t)(rx_solving_options_ind* ind, int kk);
  extern getIndCens_t getIndCens;

  typedef int (*getIndIdx_t)(rx_solving_options_ind* ind);
  extern getIndIdx_t getIndIdx;

  typedef int (*getOpNeq_t)(rx_solving_options* op);
  extern getOpNeq_t getOpNeq;

#define getRxNeq(rx) getOpNeq(getSolvingOptions(rx))

  typedef void (*setOpNeq_t)(rx_solving_options* op, int neq);
  extern setOpNeq_t setOpNeq;

#define setRxNeq(rx, neq)  setOpNeq(getSolvingOptions(rx), neq)

  typedef int (*hasOpBadSolve_t)(rx_solving_options* op);
  extern hasOpBadSolve_t hasOpBadSolve;
#define hasRxBadSolve(rx)  hasOpBadSolve(getSolvingOptions(rx))

  typedef int (*getOpNlin_t)(rx_solving_options* op);
  extern getOpNlin_t getOpNlin;
#define getRxNlin(rx) getOpNlin(getSolvingOptions(rx))

  typedef int (*getOpCores_t)(rx_solving_options* op);
  extern getOpCores_t getOpCores;
#define getRxCores(rx) getOpCores(getSolvingOptions(rx))

  typedef int (*getOpNlhs_t)(rx_solving_options* op);
  extern getOpNlhs_t getOpNlhs;
#define getRxNlhs(rx) getOpNlhs(getSolvingOptions(rx))

  typedef int (*getOpStiff_t)(rx_solving_options* op);
  extern getOpStiff_t getOpStiff;
#define getRxStiff(rx) getOpStiff(getSolvingOptions(rx))

  typedef void (*resetOpBadSolve_t)(rx_solving_options* op);
  extern resetOpBadSolve_t resetOpBadSolve;
#define resetRxBadSolve(rx) resetOpBadSolve(getSolvingOptions(rx))

  typedef int (*getRxNsub_t)(rx_solve *rx);
  extern getRxNsub_t getRxNsub;

  typedef int (*hasRxLimit_t)(rx_solve *rx);
  extern hasRxLimit_t hasRxLimit;

  typedef int (*hasRxCens_t)(rx_solve *rx);
  extern hasRxCens_t hasRxCens;

  typedef int (*getRxNall_t)(rx_solve *rx);
  extern getRxNall_t getRxNall;

  typedef int (*getRxNobs_t)(rx_solve *rx);
  extern getRxNobs_t getRxNobs;

  typedef int (*getRxNobs2_t)(rx_solve *rx);
  extern getRxNobs2_t getRxNobs2;

  typedef double * (*getOpIndSolve_t)(rx_solving_options* op, rx_solving_options_ind* ind, int idx);
  extern getOpIndSolve_t getOpIndSolve;

  typedef int (*getRxNpars_t)(rx_solve *rx);
  extern getRxNpars_t getRxNpars;

  typedef int (*getIndMixest_t)(rx_solving_options_ind* ind);
  extern getIndMixest_t getIndMixest;

  typedef void (*setIndMixest_t)(rx_solving_options_ind* ind, int mixest);
  extern setIndMixest_t setIndMixest;

  // A subject's newind (the model's `newind`): 1 at its first record, 2 after.
  // A walk over the records with calc_lhs sets it before each, as rxode2's does.
  typedef void (*setIndNewind_t)(rx_solving_options_ind* ind, int newind);
  extern setIndNewind_t setIndNewind;

  // The record walk rxSolve()'s data frame is built with (RXDF_* in rxode2.h).
  // rxDfWalkInit(NULL, 0, rx, NULL, ...) gives the state size for any subject
  // of `rx` (it depends on the data); a caller-owned buffer that large is then
  // set up for one subject (returns 1, or 0 if too small), and
  // rxDfWalkStep() walks its records in time order from position 0.  The state
  // layout is opaque and may change between rxode2 versions.
  typedef int (*rxDfWalkInit_t)(void *state, int stateSize, rx_solve *rx, rx_solving_options_ind *ind, int doDose, int countOnly);
  extern rxDfWalkInit_t rxDfWalkInit;
  typedef int (*rxDfWalkStep_t)(void *state, int i, double *out, int nOut);
  extern rxDfWalkStep_t rxDfWalkStep;
  typedef void (*rxDfWalkDull_t)(const void *state, int *dull);
  extern rxDfWalkDull_t rxDfWalkDull;

  // rxSolve()'s keep columns for rows a downstream package lays out itself:
  // rxDfKeepSetup() readies the solve's keep store and gives the number of keep
  // columns; rxDfKeepFirst() is a subject's first internal row; rxDfKeepRow()
  // reads a row's values at its calc_lhs time (thread safe, like calc_lhs);
  // rxDfKeepCols() (main thread) turns a numeric matrix of them into the named,
  // typed columns rxSolve() returns.  getDfLevels() is the column template of a
  // string lhs or factor covariate (a factor when it has levels).
  typedef int (*rxDfKeepSetup_t)(rx_solve *rx);
  extern rxDfKeepSetup_t rxDfKeepSetup;
  typedef int (*rxDfKeepFirst_t)(rx_solve *rx, int solveid);
  extern rxDfKeepFirst_t rxDfKeepFirst;
  typedef void (*rxDfKeepRow_t)(rx_solve *rx, rx_solving_options_ind *ind, int solveid, int fid, int i, double t, double *out);
  extern rxDfKeepRow_t rxDfKeepRow;
  typedef SEXP (*rxDfKeepCols_t)(SEXP vals);
  extern rxDfKeepCols_t rxDfKeepCols;
  typedef SEXP (*getDfLevels_t)(const char *item, rx_solve *rx, R_xlen_t nrow);
  extern getDfLevels_t getDfLevels;
  // Whether rxSolve() refuses the current solve (an RXDF_REFUSE_* code, 0 when
  // it returns it), for a package that solves through rxode2 to hand the same
  // problem to rxSolve() for its error.
  typedef int (*rxDfSolveRefused_t)(rx_solve *rx);
  extern rxDfSolveRefused_t rxDfSolveRefused;
  // subject-level values (#1726): enable a model (rxModelVars()$trans) for the
  // current solve, and point an individual at that model's own block of
  // flags["subjConst"] doubles and its 2-int header before running it
  // defined from the rxode2 that has these (slots 114-116)
#define RXODE2_SUBJCONST_API 1
  // returns the model's enable function, to call as f(rx->subjConstGen) for a
  // later solve (NULL when the model keeps no subject-level values)
  typedef void (*rxSubjConstEnableFn_t)(int gen);
  typedef rxSubjConstEnableFn_t (*rxSubjConstEnable_t)(SEXP trans);
  extern rxSubjConstEnable_t rxSubjConstEnable;
  typedef void (*rxSetIndCache_t)(rx_solving_options_ind *ind, double *ptr, int n, int *iptr);
  extern rxSetIndCache_t rxSetIndCache;
  // clear an individual's subject-level values (all models of the solve) after
  // changing its parameters without re-initializing it
  typedef void (*rxSubjConstClear_t)(rx_solving_options_ind *ind);
  extern rxSubjConstClear_t rxSubjConstClear;
  // 1 + the thread slot the individual was last set up on, 0 = none
  typedef int (*rxode2IndSolveThread_t)(rx_solving_options_ind *ind);
  extern rxode2IndSolveThread_t rxode2IndSolveThread;
  // the linCmt() carry fields: ind->n_all_times, op->numLinCarry and
  // &ind->linCmtCarryRow
  typedef int (*rxode2IndNAllTimes_t)(rx_solving_options_ind *ind);
  extern rxode2IndNAllTimes_t rxode2IndNAllTimes;
  typedef int (*rxode2OpNumLinCarry_t)(rx_solving_options *op);
  extern rxode2OpNumLinCarry_t rxode2OpNumLinCarry;
  typedef int *(*rxode2IndLinCmtCarryRow_t)(rx_solving_options_ind *ind);
  extern rxode2IndLinCmtCarryRow_t rxode2IndLinCmtCarryRow;
  // slot 121 belongs to rxode2lincmt (host.c, LC_RXODE2_PTR_IND_LIN_CMT_INI): never reuse it
  typedef double *(*rxode2IndLinCmtIni_t)(rx_solving_options_ind *ind);
  extern rxode2IndLinCmtIni_t rxode2IndLinCmtIni;
  // slot 152: rxode2lincmt finds it by name
  typedef double (*rxode2IndIi_t)(rx_solving_options_ind *ind, int raw);
  extern rxode2IndIi_t rxode2IndIi;
  // Seeded scalar discrete adjoint (src/rk4s.cpp, slots 134 (set) and 122-123): after each subject's forward
  // solve the callback returns one covector per observation over the base
  // states; the backward sweep writes sum_o cover_o . dY(t_o)/dp to out[cSub*np].
  // out/ok are sized for every solve id (nsub*nsim); fn runs on the solver's
  // OpenMP threads (thread safe, no R API); clear the setting even on an error.
  typedef int (*rxAdjSeedCb_t)(int cSub, int nObs, const double *tObs, const double *zObs,
                               int neq, double *cover, int nBase, void *ctx);
  typedef void (*rxode2AdjSeedSet_t)(rxAdjSeedCb_t fn, void *ctx, double *out, int *ok);
  extern rxode2AdjSeedSet_t rxode2AdjSeedSet;
  // Discrete-adjoint layout of a model (rxModelVars) and its swap into a solve's
  // options (src/rxData.cpp): lay[0..15], method in lay[14]; swapping twice restores.
  typedef int (*rxode2AdjLayout_t)(SEXP mv, int method, int *lay);
  extern rxode2AdjLayout_t rxode2AdjLayout;
  typedef void (*rxode2AdjLayoutSwap_t)(rx_solving_options *op, int *lay);
  extern rxode2AdjLayoutSwap_t rxode2AdjLayoutSwap;
  // Per-thread adjoint state (see rxode2.h): the calling thread's seed setting and
  // layout swap use its own copy until rxode2AdjTlsEnd(); 0 when it has none.
  typedef int (*rxode2AdjTlsBegin_t)(int inherit);
  extern rxode2AdjTlsBegin_t rxode2AdjTlsBegin;
  typedef void (*rxode2AdjTlsEnd_t)(void);
  extern rxode2AdjTlsEnd_t rxode2AdjTlsEnd;
  // Vector-Jacobian-product companion, K-set passes and pair quadratures of the seeded
  // adjoint (see rxode2.h)
  typedef void (*rxode2AdjVjpSetModel_t)(SEXP trans, int nComp);
  extern rxode2AdjVjpSetModel_t rxode2AdjVjpSetModel;
  typedef void (*rxode2AdjVjpSet_t)(t_dydt fn, int nComp);
  extern rxode2AdjVjpSet_t rxode2AdjVjpSet;
  typedef int (*rxAdjSeedKCb_t)(int cSub, int pass, int nPrev, const double *grad, const double *pair,
                                const double *pairOut, int nObs, const double *tObs, const double *zObs,
                                int neq, int nBase, int np, double *cover, double *outSeed,
                                int *pairSet, void *ctx);
  typedef void (*rxode2AdjSeedKSet_t)(rxAdjSeedKCb_t fn, void *ctx, int kMax);
  extern rxode2AdjSeedKSet_t rxode2AdjSeedKSet;
  typedef void (*rxode2AdjPairSet_t)(const int *tan, const int *par, const int *kind, int nDir,
                                     int nBase, int nRec, int nh, int nOut, int hess);
  extern rxode2AdjPairSet_t rxode2AdjPairSet;
  typedef void (*rxode2AdjVjpLeanSet_t)(t_dydt fn, int nComp);
  extern rxode2AdjVjpLeanSet_t rxode2AdjVjpLeanSet;
  typedef void (*rxode2AdjVjpPairXSet_t)(t_dydt fn, int nComp, int hb);
  extern rxode2AdjVjpPairXSet_t rxode2AdjVjpPairXSet;
  // plain adjoint kernels (which 0 VJP-only, 1 x-only pair, 2 output block) with a hoisting pre kernel
  typedef void (*rxAdjKSetP_t)(const double *par, const int *on, double curShift);
  typedef void (*rxAdjKCallP_t)(double t, double *y, double *dy);
  typedef void (*rxode2AdjVjpKernelSet_t)(int which, rxAdjKSetP_t kset, rxAdjKCallP_t kcall,
                                          rxAdjKSetP_t pset, rxAdjKCallP_t pcall, int npar, int nh,
                                          int nComp);
  extern rxode2AdjVjpKernelSet_t rxode2AdjVjpKernelSet;
  typedef void (*rxode2AdjKeep_t)(int what, t_dydt model, int n);
  extern rxode2AdjKeep_t rxode2AdjKeep;
  // the Jacobian companion of the discrete adjoint solve (liblsodaadj, "small-block" reversal): its function, size and entry pattern
  typedef void (*rxode2AdjJacSet_t)(t_dydt fn, int nComp, int nz, const int *row, const int *col);
  extern rxode2AdjJacSet_t rxode2AdjJacSet;
  // the second-derivative states of the Jacobian companion
  typedef void (*rxode2AdjJac2Set_t)(const int *val, int nH, const int *h2, int nb, int nh, int nOut, int dep);
  extern rxode2AdjJac2Set_t rxode2AdjJac2Set;
  // the known rows of a final K set
  typedef void (*rxode2AdjKnownRows_t)(int set, int nBlk, int m, const int *dst, const int *src, const double *coef, int nPrev);
  extern rxode2AdjKnownRows_t rxode2AdjKnownRows;
  // (slot 135 is rxode2AdjJacSet, declared above with the Jacobian companion)
  // the a-posteriori check's tangent map of the seeded solve (tan NULL clears it)
  typedef void (*rxode2AdjCheckSet_t)(const int *tan, const int *par, int nE, int nB);
  extern rxode2AdjCheckSet_t rxode2AdjCheckSet;
  // per-subject outcome of the last seeded solve: 0 needed no check, 1 verified, 2 failed, 3 needed it without check information, 4 returned unverified; returns the number that needed it
  typedef int (*rxode2AdjCheckStat_t)(int nsub, int *status);
  extern rxode2AdjCheckStat_t rxode2AdjCheckStat;
  // liblsodaadj, from the K-set callback for the pass it returns: the model-state vectors of seed sets 0 .. nRow - 1 are
  // not swept; set k's is sum_l coef[k * nBlk + l] (seed set src's vector of declared block l), as under the full
  // Laplacian (w_k = sum_l H_kl rho_l).  Slot RXODE2_SLOT_ADJXCOMB (140 - 142 are reserved)
#define RXODE2_SLOT_ADJXCOMB 143
  typedef void (*rxode2AdjXComb_t)(int nRow, int src, int nBlk, const double *coef);
  extern rxode2AdjXComb_t rxode2AdjXComb;
  // records a solve error from any thread; raised on the main thread after the loop (slot 145)
  typedef void (*rxode2LinCmtSolveErr_t)(const char *msg);
  extern rxode2LinCmtSolveErr_t rxode2LinCmtSolveErr;
  // can a peer model (its rxModelVars()) be solved through ind_solve() at neq
  // states on the current solve: 1 yes, 0 no (a different linCmt() layout).  Slot 146
  typedef int (*rxPeerSolvable_t)(SEXP mv, int neq);
  extern rxPeerSolvable_t rxPeerSolvable;
  // keep every record's lhs row from the next solve on, so it can be read back
  // without calling calc_lhs() again (on = 0 stops); returns the row width.  Slot 147
  // on = 2 returns minus the row width and also keeps the rows of a peer model's
  // solve (ind_solve_peer()) and each record's transform values; a build without
  // them returns the positive width
  typedef int (*rxLhsStoreSet_t)(rx_solve *rx, int on);
  extern rxLhsStoreSet_t rxLhsStoreSet;
  // the stored rows of a subject (record j at j*nlhs), NULL unless its last
  // solve stored all of them.  Slot 148
  // A row is what calc_lhs() computed while solving; an output that depends on the
  // solve's progress (tad(), podo(), d/dt() at an infusion start) can differ from rxSolve()'s
  // Set with 2: *nlhs is the width of the model that stored the rows (a peer's own),
  // and record j's rx_yj_, rx_lambda_, rx_hi_, rx_low_ are at n*nlhs + 4*j
  typedef const double *(*rxLhsStoreGet_t)(rx_solve *rx, int solveid, int *nlhs);
  extern rxLhsStoreGet_t rxLhsStoreGet;
  // the hook of the linCmt() costate sweep (rxode2LinCmtAdj.h).  Slot 149
  typedef void (*rxode2LinCmtAdjArm_t)(rxLcAdjCb_t fn, void *ctx);
  extern rxode2LinCmtAdjArm_t rxode2LinCmtAdjArm;
  extern rxode2LinCmtAdjArm_t rxode2LinCmtAdjArmThread;
  // what the solve did with a dosing record (rxode2LinCmtAdj.h).  Slot 150
  typedef int (*rxode2LinCmtDoseRec_t)(rx_solving_options_ind *ind, int at, double *f);
  extern rxode2LinCmtDoseRec_t rxode2LinCmtDoseRec;
  // est's control of the kept forward records of liblsodaadj (slot 151): what = 0 size to sub subjects, 1 the adjoint
  // layout of the solve (lay, NULL: off), 2 this thread's inner solves keep their record (sub 0 / 1), 3 subject sub
  // may replay its record (lay non-NULL), 4 drop (sub < 0: all), 5 is subject sub's record kept, 6 its bytes, 7 did
  // its last gradient solve replay
  typedef int (*rxode2AdjKeepCtl_t)(int what, int sub, const int *lay);
  extern rxode2AdjKeepCtl_t rxode2AdjKeepCtl;

  typedef void (*mexpit_t)(double *x, double *p, int n);
  extern mexpit_t mexpit;

  typedef int (*getRxMixnum_t)(rx_solve *rx);
  extern getRxMixnum_t getRxMixnum;

  typedef void (*setRxMixnum_t)(rx_solve *rx, int mixnum);
  extern setRxMixnum_t setRxMixnum;

  // Get the per-individual sticky tolerance factor
  typedef double (*getIndTolFactor_t)(rx_solving_options_ind *ind);
  extern getIndTolFactor_t getIndTolFactor;

  // Set the per-individual sticky tolerance factor
  typedef void (*setIndTolFactor_t)(rx_solving_options_ind *ind, double tolFactor);
  extern setIndTolFactor_t setIndTolFactor;

  // Get the per-individual neq override (-1 = use op->neq)
  typedef int (*getIndNeqOverride_t)(rx_solving_options_ind *ind);
  extern getIndNeqOverride_t getIndNeqOverride;

  // Set the per-individual neq override (pass -1 to clear)
  typedef void (*setIndNeqOverride_t)(rx_solving_options_ind *ind, int neq);
  extern setIndNeqOverride_t setIndNeqOverride;

  typedef void (*rxSetSilentErr_t)(int silent);
  extern rxSetSilentErr_t rxSetSilentErr;

  typedef int (*getOrdId_t)(rx_solve *rx, int solveid);
  extern getOrdId_t getOrdId;

  typedef int (*solveMethodThreadSafe_t)(rx_solving_options* op);
  extern solveMethodThreadSafe_t solveMethodThreadSafe;
  // Thread-safe C-level tolerance adjustment -- no Rcpp/PROTECT overhead, safe from OMP threads
  typedef void (*atolRtolFactor_t)(double factor);
  extern atolRtolFactor_t atolRtolFactor_;

  typedef int (*rxInt_t)(SEXP x, R_xlen_t i);
  extern rxInt_t rxInt;

  typedef double (*rxReal_t)(SEXP x, R_xlen_t i);
  extern rxReal_t rxReal;

  typedef int (*getRxNsim_t)(rx_solve *rx);
  extern getRxNsim_t getRxNsim;

  typedef void (*setRxThreadId_t)(int id);
  extern setRxThreadId_t setRxThreadId;

  // The id setRxThreadId() last set on the calling thread, or -1 when none
  // is (rxode2 then takes omp_get_thread_num() from its own OpenMP runtime),
  // so a caller can check the id rxode2 will use.
  typedef int (*getRxThreadId_t)(void);
  extern getRxThreadId_t getRxThreadId;

  // Register / remove an external parameter-block loader (t_rxParLoader from
  // rxode2.h); rxode2 calls registered loaders once per solve so a package can
  // fill reserved par_ptr slots with externally-owned values.
  typedef void (*rxRegisterParLoader_t)(t_rxParLoader cb);
  extern rxRegisterParLoader_t rxRegisterParLoader;
  typedef void (*rxRemoveParLoader_t)(t_rxParLoader cb);
  extern rxRemoveParLoader_t rxRemoveParLoader;
  // Register a NAMED loader ("<package>:<function>") that runs only for a model
  // flagging that name (rxParLoader()), so an injector never touches an unrelated
  // model's par_ptr.
  typedef void (*rxRegisterParLoaderNamed_t)(const char* name, t_rxParLoader cb);
  extern rxRegisterParLoaderNamed_t rxRegisterParLoaderNamed;

  // Register / remove a dydt forcing hook (t_rxDydtForce from rxode2.h); the
  // generated model calls all registered hooks at the end of its RHS so a
  // package can add forcing to state derivatives (e.g. NN-weight variational
  // states).
  typedef void (*rxRegisterDydtForce_t)(t_rxDydtForce cb);
  extern rxRegisterDydtForce_t rxRegisterDydtForce;
  typedef void (*rxRemoveDydtForce_t)(t_rxDydtForce cb);
  extern rxRemoveDydtForce_t rxRemoveDydtForce;

  // slots 149 and 150, the hook of the linCmt() costate sweep and its dosing records; an older rxode2 gave a shorter table
  static inline void iniRxodePtrsLcAdj(SEXP p) {
    if (Rf_length(p) > 149) rxode2LinCmtAdjArm = (rxode2LinCmtAdjArm_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 149));
    if (Rf_length(p) > 150) rxode2LinCmtDoseRec = (rxode2LinCmtDoseRec_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 150));
    if (Rf_length(p) > 154) rxode2LinCmtAdjArmThread = (rxode2LinCmtAdjArm_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 154));
  }
  // slot 151, the kept-record control of liblsodaadj
  static inline void iniRxodePtrsKeep(SEXP p) {
    if (Rf_length(p) > 151) rxode2AdjKeepCtl = (rxode2AdjKeepCtl_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 151));
  }

  // the adjoint slots, 126 and up (called by iniRxodePtrs0() when the table has them)
  static inline void iniRxodePtrsAdj(SEXP p) {
    rxode2AdjVjpSetModel = (rxode2AdjVjpSetModel_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 126));
    rxode2AdjVjpSet = (rxode2AdjVjpSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 127));
    rxode2AdjSeedKSet = (rxode2AdjSeedKSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 128));
    rxode2AdjPairSet = (rxode2AdjPairSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 129));
    rxode2AdjVjpLeanSet = (rxode2AdjVjpLeanSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 130));
    rxode2AdjVjpPairXSet = (rxode2AdjVjpPairXSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 131));
    rxode2AdjVjpKernelSet = (rxode2AdjVjpKernelSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 132));
    if (Rf_length(p) > 134) rxode2AdjSeedSet = (rxode2AdjSeedSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 134));
    if (Rf_length(p) > 133) rxode2AdjKeep = (rxode2AdjKeep_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 133));
    if (Rf_length(p) > 135) rxode2AdjJacSet = (rxode2AdjJacSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 135));
    if (Rf_length(p) > 136) rxode2AdjJac2Set = (rxode2AdjJac2Set_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 136));
    if (Rf_length(p) > 137) rxode2AdjKnownRows = (rxode2AdjKnownRows_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 137));
    if (Rf_length(p) > 138) rxode2AdjCheckSet = (rxode2AdjCheckSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 138));
    if (Rf_length(p) > 139) rxode2AdjCheckStat = (rxode2AdjCheckStat_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 139));
    if (Rf_length(p) > 143) rxode2AdjXComb = (rxode2AdjXComb_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 143));   // RXODE2_SLOT_ADJXCOMB
    // slot 144 == RXODE2_PEER_SOLVE_SLOT (the literal is what test-event-sensitivities-api.R reads)
    if (Rf_length(p) > 144 && VECTOR_ELT(p, 144) != R_NilValue)
      ind_solve_peer = (ind_solve_peer_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 144));
    if (Rf_length(p) > 145) rxode2LinCmtSolveErr = (rxode2LinCmtSolveErr_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 145));
    if (Rf_length(p) > 146) rxPeerSolvable = (rxPeerSolvable_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 146));
    if (Rf_length(p) > 148) {
      rxLhsStoreSet = (rxLhsStoreSet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 147));
      rxLhsStoreGet = (rxLhsStoreGet_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 148));
    }
    iniRxodePtrsLcAdj(p);
    iniRxodePtrsKeep(p);
  }

  static inline SEXP iniRxodePtrs0(SEXP p) {
    if (_rxode2_rxRmvnSEXP_ == NULL) {
      _rxode2_rxRmvnSEXP_ = (_rxode2_rxRmvnSEXP_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 0));
      par_progress = (par_progress_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 1));
      getRxSolve_ = (getRxSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 2));
      ind_solve = (ind_solve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 3));
      getTime = (getTime_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 4));
      isRstudio = (isRstudio_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 5));
      iniSubjectE = (iniSubjectE_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 6));
      sortIds = (sortIds_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 7));
      getSolvingOptions = (getSolvingOptions_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 8));
      getSolvingOptionsInd = (getSolvingOptionsInd_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 9));
      _rxode2_rxModelVars_ = (_rxode2_rxModelVars_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 10));
      par_solve = (par_solve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 11));
      rxGetId = (rxGetId_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 12));
      getIndLambda = (getIndLambda_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 13));
      getIndLambdaYj = (getIndLambdaYj_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 14));
      getIndLogitLow = (getIndLogitLow_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 15));
      getIndLogitHi = (getIndLogitHi_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 16));
      setIndParPtr =  (setIndParPtr_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 17));
      getIndParPtr = (getIndParPtr_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 18));
      getIndNallTimes = (getIndNallTimes_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 19));
      setIndIdx = (setIndIdx_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 20));
      getIndIx = (getIndIx_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 21));
      getIndEvid= (getIndEvid_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 22));
      getIndLhs = (getIndLhs_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 23));
      getIndNdoses = (getIndNdoses_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 24));
      getIndNevid2 = (getIndNevid2_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 25));
      setIndSolve = (setIndSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 26));
      getIndSolve = (getIndSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 27));
      getIndDv = (getIndDv_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 28));
      getIndYj = (getIndYj_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 29));
      getIndLimit = (getIndLimit_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 30));
      getIndCens = (getIndCens_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 31));
      getIndIdx = (getIndIdx_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 32));
      getOpNeq = (getOpNeq_t)  R_ExternalPtrAddrFn(VECTOR_ELT(p, 33));
      setOpNeq= (setOpNeq_t)  R_ExternalPtrAddrFn(VECTOR_ELT(p, 34));
      hasOpBadSolve = (hasOpBadSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 35));
      getOpNlin = (getOpNlin_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 36));
      getOpCores = (getOpCores_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 37));
      getOpNlhs = (getOpNlhs_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 38));
      getOpStiff = (getOpStiff_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 39));
      resetOpBadSolve = (resetOpBadSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 40));
      getRxNsub = (getRxNsub_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 41));
      hasRxLimit = (hasRxLimit_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 42));
      hasRxCens = (hasRxCens_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 43));
      getRxNall = (getRxNall_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 44));
      getRxNobs = (getRxNobs_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 45));
      getRxNobs2 = (getRxNobs2_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 46));
      getOpIndSolve = (getOpIndSolve_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 47));
      getRxNpars = (getRxNpars_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 48));
      getIndMixest = (getIndMixest_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 49));
      setIndMixest = (setIndMixest_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 50));
      mexpit = (mexpit_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 51));
      getRxMixnum = (getRxMixnum_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 52));
      setRxMixnum = (setRxMixnum_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 53));
      getIndTolFactor = (getIndTolFactor_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 54));
      setIndTolFactor = (setIndTolFactor_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 55));
      getIndNeqOverride = (getIndNeqOverride_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 56));
      setIndNeqOverride = (setIndNeqOverride_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 57));
      rxSetSilentErr = (rxSetSilentErr_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 58));
      getOrdId       = (getOrdId_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 59));
      solveMethodThreadSafe = (solveMethodThreadSafe_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 60));
      atolRtolFactor_ = (atolRtolFactor_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 61));
      rxInt = (rxInt_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 62));
      rxReal = (rxReal_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 63));
      getRxNsim = (getRxNsim_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 64));
      setRxThreadId = (setRxThreadId_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 65));
      rxode2AdjointSweep = (rxode2AdjointSweep_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 66));
      rxode2AdjointTrajSweep = (rxode2AdjointTrajSweep_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 67));
      rxSetSolveAtolRtol = (rxSetSolveAtolRtol_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 68));
      rxGetSolveAtolRtol = (rxGetSolveAtolRtol_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 69));
      getRxSeed1 = (getRxSeed1_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 70));
      setSeedEng1 = (setSeedEng1_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 71));
      seedEng = (seedEng_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 72));
      rxNormEng = (rxNormEng_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 73));
      setIndSolvePtr = (setIndSolvePtr_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 74));
      getIndSolveSave = (getIndSolveSave_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 75));
      setIndSolveSave = (setIndSolveSave_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 76));
      getIndSolveLast = (getIndSolveLast_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 77));
      setIndSolveLast = (setIndSolveLast_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 78));
      getIndSolveLast2 = (getIndSolveLast2_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 79));
      setIndSolveLast2 = (setIndSolveLast2_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 80));
      rxUnifEng = (rxUnifEng_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 81));
      getIndCmt = (getIndCmt_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 82));
      setIndCmt = (setIndCmt_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 83));
      rxode2EventSensShapeSize = (rxode2EventSensShapeSize_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 84));
      rxode2EventSensShapeSave = (rxode2EventSensShapeSave_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 85));
      rxode2EventSensShapeRestore = (rxode2EventSensShapeRestore_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 86));
      rxode2EventSensLoadFull = (rxode2EventSensLoadFull_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 87));
      rxode2EventSensGetDims = (rxode2EventSensGetDims_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 88));
      rxode2EventSensSetDims = (rxode2EventSensSetDims_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 89));
      rxode2EventSensSetActive = (rxode2EventSensSetActive_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 90));
      rxode2EventSensDeactivate = (rxode2EventSensDeactivate_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 91));
      rxRegisterParLoader = (rxRegisterParLoader_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 92));
      rxRemoveParLoader = (rxRemoveParLoader_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 93));
      rxRegisterDydtForce = (rxRegisterDydtForce_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 94));
      rxRemoveDydtForce = (rxRemoveDydtForce_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 95));
      rxRegisterParLoaderNamed = (rxRegisterParLoaderNamed_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 96));
      rxPriorLogDensityEval = (rxPriorLogDensityEval_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 97));
      rxPriorOmegaToCholOmegaInvGrad = (rxPriorOmegaToCholOmegaInvGrad_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 98));
      getRxThreadId = (getRxThreadId_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 99));
      _rxode2_rxRmvtSEXP_ = (_rxode2_rxRmvtSEXP_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 100));
      rxRmvtSetup = (rxRmvtSetup_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 101));
      rxRmvtDraw = (rxRmvtDraw_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 102));
      rxRmvtFree = (rxRmvtFree_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 103));
      setIndNewind = (setIndNewind_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 104));
      rxDfWalkInit = (rxDfWalkInit_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 105));
      rxDfWalkStep = (rxDfWalkStep_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 106));
      rxDfWalkDull = (rxDfWalkDull_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 107));
      rxDfKeepSetup = (rxDfKeepSetup_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 108));
      rxDfKeepFirst = (rxDfKeepFirst_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 109));
      rxDfKeepRow = (rxDfKeepRow_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 110));
      rxDfKeepCols = (rxDfKeepCols_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 111));
      getDfLevels = (getDfLevels_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 112));
      rxDfSolveRefused = (rxDfSolveRefused_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 113));
      rxSubjConstEnable = (rxSubjConstEnable_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 114));
      rxSetIndCache = (rxSetIndCache_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 115));
      rxSubjConstClear = (rxSubjConstClear_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 116));
      rxode2IndSolveThread = (rxode2IndSolveThread_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 117));
      rxode2IndNAllTimes = (rxode2IndNAllTimes_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 118));
      rxode2OpNumLinCarry = (rxode2OpNumLinCarry_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 119));
      rxode2IndLinCmtCarryRow = (rxode2IndLinCmtCarryRow_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 120));
      if (Rf_length(p) > 121) rxode2IndLinCmtIni = (rxode2IndLinCmtIni_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 121));
      if (Rf_length(p) > 152) rxode2IndIi = (rxode2IndIi_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 152));
      if (Rf_length(p) > 123) {
        rxode2AdjLayout = (rxode2AdjLayout_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 122));
        rxode2AdjLayoutSwap = (rxode2AdjLayoutSwap_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 123));
      }
      if (Rf_length(p) > 125) {
        rxode2AdjTlsBegin = (rxode2AdjTlsBegin_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 124));
        rxode2AdjTlsEnd = (rxode2AdjTlsEnd_t) R_ExternalPtrAddrFn(VECTOR_ELT(p, 125));
      }
      if (Rf_length(p) > 132) iniRxodePtrsAdj(p);
    }
    return R_NilValue;
  }

#define iniRxode2ptr                                    \
  _rxode2_rxRmvnSEXP_t _rxode2_rxRmvnSEXP_ = NULL;      \
  par_progress_t par_progress = NULL;                   \
  getRxSolve_t getRxSolve_ = NULL;                      \
  ind_solve_t ind_solve = NULL;                         \
  par_solve_t par_solve = NULL;                         \
  getTime_t getTime = NULL;                             \
  isRstudio_t isRstudio = NULL;                         \
  iniSubjectE_t iniSubjectE = NULL;                     \
  sortIds_t sortIds = NULL;                             \
  getSolvingOptions_t getSolvingOptions = NULL;         \
  getSolvingOptionsInd_t getSolvingOptionsInd = NULL;   \
  _rxode2_rxModelVars_t _rxode2_rxModelVars_ = NULL;    \
  getIndLambda_t getIndLambda = NULL;                   \
  getIndLambdaYj_t getIndLambdaYj = NULL;               \
  getIndLogitLow_t getIndLogitLow = NULL;               \
  getIndLogitHi_t getIndLogitHi = NULL;                 \
  rxGetId_t rxGetId = NULL;                             \
  setIndParPtr_t setIndParPtr = NULL;                   \
  getIndParPtr_t getIndParPtr = NULL;                   \
  getIndNallTimes_t getIndNallTimes = NULL;             \
  setIndIdx_t setIndIdx = NULL;                         \
  getIndIx_t getIndIx = NULL;                           \
  getIndEvid_t getIndEvid = NULL;                       \
  getIndLhs_t getIndLhs = NULL;                         \
  getIndNdoses_t getIndNdoses = NULL;                   \
  getIndNevid2_t getIndNevid2 = NULL;                   \
  setIndSolve_t setIndSolve = NULL;                     \
  getIndSolve_t getIndSolve = NULL;                     \
  getIndDv_t getIndDv = NULL;                           \
  getIndYj_t getIndYj = NULL;                           \
  getIndLimit_t getIndLimit = NULL;                     \
  getIndCens_t getIndCens = NULL;                       \
  getIndIdx_t getIndIdx = NULL;                         \
  getOpNeq_t getOpNeq = NULL;                           \
  setOpNeq_t setOpNeq = NULL;                           \
  hasOpBadSolve_t hasOpBadSolve = NULL;                 \
  getOpNlin_t getOpNlin = NULL;                         \
  getOpCores_t getOpCores = NULL;                       \
  getOpNlhs_t getOpNlhs = NULL;                         \
  getOpStiff_t getOpStiff = NULL;                       \
  resetOpBadSolve_t resetOpBadSolve = NULL;             \
  getRxNsub_t getRxNsub = NULL;                         \
  hasRxLimit_t hasRxLimit = NULL;                       \
  hasRxCens_t hasRxCens = NULL;                         \
  getRxNall_t getRxNall = NULL;                         \
  getRxNobs_t getRxNobs = NULL;                         \
  getRxNobs2_t getRxNobs2 = NULL;                       \
  getOpIndSolve_t getOpIndSolve = NULL;                 \
  getRxNpars_t getRxNpars = NULL;                       \
  getIndMixest_t getIndMixest = NULL;                   \
  setIndMixest_t setIndMixest = NULL;                   \
  mexpit_t mexpit = NULL;                               \
  getRxMixnum_t getRxMixnum = NULL;                     \
  setRxMixnum_t setRxMixnum = NULL;                     \
  getIndTolFactor_t getIndTolFactor = NULL;             \
  setIndTolFactor_t setIndTolFactor = NULL;             \
  getIndNeqOverride_t getIndNeqOverride = NULL;         \
  setIndNeqOverride_t setIndNeqOverride = NULL;         \
  rxSetSilentErr_t rxSetSilentErr = NULL;               \
  getOrdId_t getOrdId = NULL;                           \
  solveMethodThreadSafe_t solveMethodThreadSafe = NULL; \
  atolRtolFactor_t atolRtolFactor_ = NULL;              \
  rxInt_t rxInt = NULL;                                 \
  rxReal_t rxReal = NULL;                               \
  getRxNsim_t getRxNsim = NULL;                         \
  setRxThreadId_t setRxThreadId = NULL;                 \
  rxode2AdjointSweep_t rxode2AdjointSweep = NULL;        \
  rxode2AdjointTrajSweep_t rxode2AdjointTrajSweep = NULL; \
  rxSetSolveAtolRtol_t rxSetSolveAtolRtol = NULL;        \
  rxGetSolveAtolRtol_t rxGetSolveAtolRtol = NULL;        \
  getRxSeed1_t getRxSeed1 = NULL;                       \
  setSeedEng1_t setSeedEng1 = NULL;                     \
  seedEng_t seedEng = NULL;                             \
  rxNormEng_t rxNormEng = NULL;                         \
  rxUnifEng_t rxUnifEng = NULL;                         \
  getIndCmt_t getIndCmt = NULL;                         \
  setIndSolvePtr_t setIndSolvePtr = NULL;               \
  getIndSolveSave_t getIndSolveSave = NULL;             \
  setIndSolveSave_t setIndSolveSave = NULL;             \
  getIndSolveLast_t getIndSolveLast = NULL;             \
  setIndSolveLast_t setIndSolveLast = NULL;             \
  getIndSolveLast2_t getIndSolveLast2 = NULL;           \
  setIndSolveLast2_t setIndSolveLast2 = NULL;           \
  setIndCmt_t setIndCmt = NULL;                         \
  rxode2EventSensShapeSize_t rxode2EventSensShapeSize = NULL;       \
  rxode2EventSensShapeSave_t rxode2EventSensShapeSave = NULL;       \
  rxode2EventSensShapeRestore_t rxode2EventSensShapeRestore = NULL; \
  rxode2EventSensLoadFull_t rxode2EventSensLoadFull = NULL;         \
  rxode2EventSensGetDims_t rxode2EventSensGetDims = NULL;           \
  rxode2EventSensSetDims_t rxode2EventSensSetDims = NULL;           \
  rxode2EventSensSetActive_t rxode2EventSensSetActive = NULL;       \
  rxode2EventSensDeactivate_t rxode2EventSensDeactivate = NULL;     \
  rxRegisterParLoader_t rxRegisterParLoader = NULL;     \
  rxRemoveParLoader_t rxRemoveParLoader = NULL;         \
  rxRegisterDydtForce_t rxRegisterDydtForce = NULL;     \
  rxRemoveDydtForce_t rxRemoveDydtForce = NULL;         \
  rxRegisterParLoaderNamed_t rxRegisterParLoaderNamed = NULL; \
  rxPriorLogDensityEval_t rxPriorLogDensityEval = NULL; \
  rxPriorOmegaToCholOmegaInvGrad_t rxPriorOmegaToCholOmegaInvGrad = NULL; \
  getRxThreadId_t getRxThreadId = NULL;                 \
  _rxode2_rxRmvtSEXP_t _rxode2_rxRmvtSEXP_ = NULL;      \
  rxRmvtSetup_t rxRmvtSetup = NULL;                     \
  rxRmvtDraw_t rxRmvtDraw = NULL;                       \
  rxRmvtFree_t rxRmvtFree = NULL;                       \
  setIndNewind_t setIndNewind = NULL;                   \
  rxDfWalkInit_t rxDfWalkInit = NULL;                   \
  rxDfWalkStep_t rxDfWalkStep = NULL;                   \
  rxDfWalkDull_t rxDfWalkDull = NULL;                   \
  rxDfKeepSetup_t rxDfKeepSetup = NULL;                 \
  rxDfKeepFirst_t rxDfKeepFirst = NULL;                 \
  rxDfKeepRow_t rxDfKeepRow = NULL;                     \
  rxDfKeepCols_t rxDfKeepCols = NULL;                   \
  getDfLevels_t getDfLevels = NULL;                     \
  rxDfSolveRefused_t rxDfSolveRefused = NULL;           \
  rxSubjConstEnable_t rxSubjConstEnable = NULL;         \
  rxSetIndCache_t rxSetIndCache = NULL;                 \
  rxSubjConstClear_t rxSubjConstClear = NULL;           \
  rxode2IndSolveThread_t rxode2IndSolveThread = NULL;   \
  rxode2IndNAllTimes_t rxode2IndNAllTimes = NULL;       \
  rxode2OpNumLinCarry_t rxode2OpNumLinCarry = NULL;     \
  rxode2IndLinCmtCarryRow_t rxode2IndLinCmtCarryRow = NULL; \
  rxode2AdjSeedSet_t rxode2AdjSeedSet = NULL;           \
  rxode2IndLinCmtIni_t rxode2IndLinCmtIni = NULL;       \
  rxode2IndIi_t rxode2IndIi = NULL;                     \
  rxode2AdjLayout_t rxode2AdjLayout = NULL;             \
  rxode2AdjLayoutSwap_t rxode2AdjLayoutSwap = NULL;     \
  rxode2AdjTlsBegin_t rxode2AdjTlsBegin = NULL;         \
  rxode2AdjTlsEnd_t rxode2AdjTlsEnd = NULL;             \
  rxode2AdjVjpSetModel_t rxode2AdjVjpSetModel = NULL;   \
  rxode2AdjVjpSet_t rxode2AdjVjpSet = NULL;             \
  rxode2AdjSeedKSet_t rxode2AdjSeedKSet = NULL;         \
  rxode2AdjPairSet_t rxode2AdjPairSet = NULL;           \
  rxode2AdjVjpLeanSet_t rxode2AdjVjpLeanSet = NULL;     \
  rxode2AdjVjpPairXSet_t rxode2AdjVjpPairXSet = NULL;   \
  rxode2AdjVjpKernelSet_t rxode2AdjVjpKernelSet = NULL; \
  rxode2AdjKeep_t rxode2AdjKeep = NULL;                 \
  rxode2AdjJacSet_t rxode2AdjJacSet = NULL;             \
  rxode2AdjJac2Set_t rxode2AdjJac2Set = NULL;           \
  rxode2AdjKnownRows_t rxode2AdjKnownRows = NULL;       \
  rxode2AdjCheckSet_t rxode2AdjCheckSet = NULL;         \
  rxode2AdjCheckStat_t rxode2AdjCheckStat = NULL;       \
  rxode2AdjXComb_t rxode2AdjXComb = NULL;       \
  ind_solve_peer_t ind_solve_peer = NULL;               \
  rxode2LinCmtSolveErr_t rxode2LinCmtSolveErr = NULL;   \
  rxPeerSolvable_t rxPeerSolvable = NULL;               \
  rxLhsStoreSet_t rxLhsStoreSet = NULL;                 \
  rxLhsStoreGet_t rxLhsStoreGet = NULL;                 \
  rxode2LinCmtAdjArm_t rxode2LinCmtAdjArm = NULL;       \
  rxode2LinCmtAdjArm_t rxode2LinCmtAdjArmThread = NULL; \
  rxode2LinCmtDoseRec_t rxode2LinCmtDoseRec = NULL;     \
  rxode2AdjKeepCtl_t rxode2AdjKeepCtl = NULL;           \
  SEXP iniRxodePtrs(SEXP ptr) {                         \
    return iniRxodePtrs0(ptr);                          \
  }                                                     \

#if defined(__cplusplus)
}
#endif

#endif
