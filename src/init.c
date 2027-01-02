#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include <stdint.h>
#include <stdlib.h> // for NULL
#define __DOINIT__
#include "cbindThetaOmega.h"
#include "../inst/include/rxode2.h"
#include "linCmtAdj.h"
#include "rxode2lincmtLink.h"
#include "../inst/include/rxode2parseGetTime.h"
#include "rxthreefry.h"
#include "rx2api.h"
#include "mlogit.h"
#include "rxode2_altrep.h"
#include "rxProtect.h"

SEXP _rxHasOpenMp(void);

extern int _rxPushDose(rx_solving_options_ind *_ind, double _curTime,
                       double _time, int _evid, double _amt, int _cmt,
                       double _rate, double _ii, int _addl, int _ss,
                       int _isDur);
extern double _rxTte(int cSub, double t, int what, int cmtBase, int cmtSens, double code);
extern double _rxTmv(int site, double df, double mean, double sd, double lower, double upper, double phi);
extern double _riTmv(int id, double df, double mean, double sd, double lower, double upper);
extern double _rxCross(int cSub, double t, int what, int k, double g, double dir);
extern void _rxCrossRegister(int on, DL_FUNC lsoda, DL_FUNC dydtF, DL_FUNC lhs, int nlhs,
                             const char **state, int n);
SEXP _rxode2_rxTteSetup(SEXP);

SEXP _vecDF(SEXP cv, SEXP n_);
SEXP _rxode2_dropUnitsRxSolve(SEXP);
SEXP _rxode2_rxSolveSEXP(SEXP, SEXP, SEXP, SEXP, SEXP,
                         SEXP, SEXP, SEXP);
SEXP _rxode2_etTrans(SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP);
SEXP _rxode2_rxUpdateTrans_(SEXP, SEXP, SEXP);
double powerDi(double x, double lambda, int yj);
double powerD(double x, double lambda, int yj);
double powerDD(double x, double lambda, int yj);
double powerDDD(double x, double lambda, int yj);
double powerL(double x, double lambda, int yj);
double powerDL(double x, double lambda, int yj);

SEXP _rxProgress(SEXP num, SEXP core);
SEXP _rxTick(void);
SEXP _rxProgressStop(SEXP);
SEXP _rxProgressAbort(SEXP);
SEXP _rxode2_codeLoaded(void);
SEXP _rxode2_rxGpuClAvailable(void);
SEXP _rxode2_rxGpuClDeviceMem(SEXP);
SEXP _rxode2_rxGpuClNew(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxGpuClRound(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                          SEXP, SEXP);
SEXP _rxode2_rxGpuClFree(SEXP);
SEXP _rxode2_rxGpuSolveSet(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxGpuSolveStats(SEXP);
SEXP _rxode2_rxDydtForceN(void);

SEXP _rxode2_codegen(SEXP c_file, SEXP prefix, SEXP libname, SEXP pMd5, SEXP lastMv, SEXP goodFuns, SEXP esDLagCode, SEXP esDFCode, SEXP esDRateCode, SEXP esDDurCode, SEXP esD2FCode, SEXP esD2LagCode, SEXP esD2RateCode, SEXP esD2DurCode, SEXP esD3FCode, SEXP esDFQCode, SEXP esDLagJacCode, SEXP esDLagQCode, SEXP esDDurQCode, SEXP esDMtCode);
SEXP _rxode2_setEventSensDims(SEXP active, SEXP nState, SEXP nParam, SEXP nParam2);
SEXP _rxode2_setEventSensUseCalcJac(SEXP useCalcJac);
SEXP _rxode2_setEventSensNParam3(SEXP nParam3);
void rxode2EventSensLoad(SEXP trans, int active, int nState, int nParam, int nParam2);
int rxode2EventSensThreadShape(const void *buf, int bufSize);
SEXP _rxode2_eventSensLoad(SEXP trans, SEXP active, SEXP nState, SEXP nParam, SEXP nParam2);
SEXP _rxode2_eventSensLoadFull(SEXP trans, SEXP active, SEXP nState, SEXP nParam, SEXP nParam2, SEXP nParam3, SEXP useCalcJac);
SEXP _rxode2_eventSensSetDims(SEXP active, SEXP nState, SEXP nParam, SEXP nParam2, SEXP nParam3, SEXP useCalcJac);
SEXP _rxode2_eventSensGetDims(void);
SEXP _rxode2_rxIndLinSteps(void);
SEXP _rxode2_rxSubjConstEnable_(SEXP trans);
SEXP _rxode2_rxSubjConstLayout_(void);
SEXP _rxode2_rxIndLinExpStats(SEXP);
SEXP _rxode2_rxIndLinDriveTeam(SEXP, SEXP);
SEXP _rxode2_rxPeerSolveTest(SEXP, SEXP);
SEXP _rxode2_rxPeerSolveStateTest(SEXP, SEXP);
SEXP _rxode2_rxSensLayTest(SEXP);
SEXP _rxode2_rxSensDepthTest(SEXP);
SEXP _rxode2_rxSensDepTest(SEXP);
SEXP _rxode2_rxSensBlockLay(SEXP);
SEXP _rxode2_rxPeerSolvable_(SEXP, SEXP);
SEXP _rxode2_eventSensDeactivate(void);
SEXP _rxode2_eventSensSetPruned(SEXP prefix, SEXP off, SEXP cmt, SEXP sym);
SEXP _rxode2_dop853PairsMin(SEXP nSEXP);
SEXP _rxode2_eventSensShapeSave(void);
SEXP _rxode2_eventSensShapeRestore(SEXP buf);
SEXP _rxode2_parseModel(SEXP type);
SEXP _rxode2_rxSubjConstInfo(void);
/* symengine text -> rxode2/C, src/seFromSE.c */
SEXP _rxode2_rxFromSEChar(SEXP strVec, SEXP numDerS, SEXP tabs, SEXP stamp);
SEXP _rxode2_seFormatDouble(SEXP x, SEXP scipen);
SEXP _rxode2_seFromSEfnTable(void);
SEXP _rxode2_seStepZero(SEXP x, SEXP smooth);
SEXP _rxode2_seCachePutR(SEXP dirS, SEXP keyS, SEXP valS);
SEXP _rxode2_seCacheResetR(void);
SEXP _rxode2_seStatsR(SEXP resetS);
/* rxode2 -> symengine text, src/rxToSE.c */
SEXP _rxode2_rxToSEChar(SEXP strVec, SEXP stamp);
SEXP _rxode2_rxToSEenv(SEXP str, SEXP stamp);
/* common subexpression elimination, src/rxCse.c */
SEXP _rxode2_rxCse(SEXP linesVec, SEXP impure, SEXP expensiveS);
SEXP _rxode2_rxCsePickThreads(SEXP n);
SEXP _rxode2_rxDparserParallel(SEXP set);
SEXP _rxode2_isLinCmt(void);
SEXP _rxode2_RcppExport_registerCCallable(void);
SEXP _rxode2_setRstudio(SEXP);
SEXP _rxode2_rxSolveFree(void);
SEXP _rxode2_rxInv(SEXP matrix);
SEXP _rxCholInv(SEXP dms, SEXP theta, SEXP tn);
SEXP _rxode2_rxSymInvCholEnvCalculate(SEXP, SEXP, SEXP);
SEXP _rxode2_rxSymInvChol(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxIs(SEXP,SEXP);
SEXP _rxode2_rxModelVars_(SEXP);
SEXP _rxode2_rxState(SEXP, SEXP);
SEXP _rxode2_rxParams_(SEXP);
SEXP _rxode2_rxDfdy(SEXP);
SEXP _rxode2_rxLhs(SEXP);
SEXP _rxode2_rxInits(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxSetupIni(SEXP, SEXP);
SEXP _rxode2_rxSetupScale(SEXP,SEXP,SEXP);
SEXP _rxode2_rxSolveGet(SEXP, SEXP, SEXP);
SEXP _rxode2_rxSolveUpdate(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAssignPtr(SEXP);
SEXP _rxode2_rxAssignPtr(SEXP objectSEXP);
SEXP _rxode2_dynLoad(SEXP dllSEXP);
SEXP _rxode2_rxOptRep_(SEXP, SEXP);
SEXP _rxode2_rxIndLin_(SEXP);
SEXP _rxParProgress(SEXP);
SEXP _rxode2_rxRmvn_(SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxCholperm(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxGradpsi(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxNleq(SEXP, SEXP, SEXP);
SEXP _rxode2_rxMvnrnd(SEXP, SEXP, SEXP, SEXP, SEXP,
                      SEXP, SEXP);
SEXP _rxode2_rxMvrandn_(SEXP, SEXP, SEXP, SEXP, SEXP,
                        SEXP, SEXP, SEXP, SEXP, SEXP);

SEXP _rxode2_rxSolveDollarNames(SEXP);
SEXP _rxode2_rxExpandNesting(SEXP, SEXP, SEXP);
SEXP _rxode2_expandTheta_(SEXP, SEXP, SEXP, SEXP, SEXP,
                          SEXP);

SEXP _rxode2_rxRmvnSEXP(SEXP, SEXP, SEXP, SEXP, SEXP,
                        SEXP, SEXP, SEXP, SEXP, SEXP,
                        SEXP, SEXP);
SEXP _rxode2_rxRmvtSEXP(SEXP, SEXP, SEXP, SEXP, SEXP,
                        SEXP, SEXP, SEXP, SEXP, SEXP,
                        SEXP, SEXP, SEXP);
SEXP _rxode2_rxRmvtTilt_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxRmvtTeamDraw_(SEXP, SEXP, SEXP, SEXP, SEXP,
                             SEXP, SEXP, SEXP, SEXP);

SEXP _rxode2_itostr(SEXP, SEXP);
SEXP _rxode2_itoletter(SEXP, SEXP);

SEXP _rxode2_rxGetSerialType_(SEXP);

SEXP _cbindOme(SEXP et_, SEXP mat_, SEXP n_);

SEXP _rxode2_nestingInfo_(SEXP omega, SEXP data);

SEXP _rxode2_isNullZero(SEXP in);

SEXP rxode2_get_mv(void);
SEXP _rxode2_rxGetSeed(void);
SEXP _rxode2_setGlobalSeed(SEXP);

SEXP _gammap(SEXP, SEXP);
SEXP _gammaq(SEXP, SEXP);
SEXP _lowergamma(SEXP, SEXP);
SEXP _uppergamma(SEXP, SEXP);
SEXP _gammapDer(SEXP, SEXP);

SEXP _gammapInv(SEXP, SEXP);
SEXP _gammaqInv(SEXP, SEXP);

SEXP _gammapInva(SEXP, SEXP);
SEXP _gammaqInva(SEXP, SEXP);

/* inverse CDFs (and their shape derivatives) for declared non-normal
   random effects; see src/boost.cpp and R/etaDist.R */
SEXP _rxode2_phiU(SEXP);
SEXP _rxode2_gammapDera(SEXP, SEXP);
SEXP _rxode2_ibeta(SEXP, SEXP, SEXP);
SEXP _rxode2_ibetaDer(SEXP, SEXP, SEXP);
SEXP _rxode2_ibetaInv(SEXP, SEXP, SEXP);
SEXP _rxode2_ibetaDera(SEXP, SEXP, SEXP);
SEXP _rxode2_ibetaDerb(SEXP, SEXP, SEXP);
SEXP _rxode2_studentTDen(SEXP, SEXP);
SEXP _rxode2_studentTCdf(SEXP, SEXP);
SEXP _rxode2_studentTCdfDnu(SEXP, SEXP);
SEXP _rxode2_studentTInv(SEXP, SEXP);

/* eta shape transforms; see src/etaShape.cpp */
SEXP _rxode2_exprelD(SEXP, SEXP);
SEXP _rxode2_etaBoxCox(SEXP, SEXP);
SEXP _rxode2_etaJohnDraper(SEXP, SEXP);
SEXP _rxode2_etaYeoJohnson(SEXP, SEXP);
SEXP _rxode2_absPowLog(SEXP, SEXP, SEXP);
SEXP _rxode2_etaHeavyTail(SEXP, SEXP);
SEXP _rxode2_etaLogit(SEXP, SEXP, SEXP);
SEXP _rxode2_etaSinhAsinh(SEXP, SEXP, SEXP);
SEXP _rxode2_etaTukeyGH(SEXP, SEXP, SEXP);

double phiU(double);
double gammapDera(double, double);
double ibeta_(double, double, double);
double ibetaDer(double, double, double);
double ibetaInv(double, double, double);
double ibetaDera(double, double, double);
double ibetaDerb(double, double, double);
double studentTDen(double, double);
double studentTCdf(double, double);
double studentTCdfDnu(double, double);
double studentTInv(double, double);

double exprelD(double, double);
double etaBoxCox(double, double);
double etaJohnDraper(double, double);
double etaYeoJohnson(double, double);
double absPowLog(double, double, double);
double etaHeavyTail(double, double);
double etaLogit(double, double, double);
double etaSinhAsinh(double, double, double);
double etaTukeyGH(double, double, double);

double expit(double, double, double);
double logit(double, double, double);

double probit(double, double, double);
double probitInv(double, double, double);

double ReLU(double x);
double dReLU(double x);
double GELU(double x);
double dGELU(double x);
double d2GELU(double x);
double d3GELU(double x);
double d4GELU(double x);
double ELU(double x, double alpha);
double dELU(double x, double alpha);
double d2ELU(double x, double alpha);
double d2aELU(double x, double alpha);
double dELUa(double x, double alpha);
double d2ELUa(double x, double alpha);
double softplus(double x);
double dsoftplus(double x);
double d2softplus(double x);
double d3softplus(double x);
double d4softplus(double x);
double SELU(double x);
double dSELU(double x);
double lReLU(double x);
double dlReLU(double x);
double PReLU(double x, double alpha);
double dPReLU(double x, double alpha);
double dPReLUa(double x, double alpha);
double dPReLUa1(double x, double alpha);
double Swish(double x);
double dSwish(double x);

SEXP _linCmtParse(SEXP vars, SEXP inStr, SEXP verbose);
SEXP _rxode2_linCmtGen(SEXP linCmt, SEXP vars, SEXP linCmtSens, SEXP verbose);

SEXP _rxode2_rxordSelect(SEXP, SEXP);
SEXP _rxode2_isIntel(void);

static R_NativePrimitiveArgType rxode2_Sum_t[] = {
  REALSXP, INTSXP
};

extern int rxode2_current_fn_pointer_id(void);
extern double rxode2_sum(double *input, int len);
extern double rxode2_prod(double *input, int len);

extern void rxode2_assign_fn_pointers(SEXP mv);
extern void _rxode2_assignFuns2(rx_solve rx, rx_solving_options op, t_F f, t_LAG lag, t_RATE rate, t_DUR dur, t_calc_mtime mtime, t_ME me, t_IndF indf, t_getTime gettime, t_locateTimeIndex timeindex, t_handle_evidL handleEvid, t_getDur getdur);


// Need to change to remove global variables
extern void rxode2_ode_free(void);

// Changed for Parallel
extern void rxode2_ode_freeP(rx_solve *rx, unsigned int id);

extern void rxRmModelLib(const char* s);
extern SEXP rxGetModelLib(const char *s);

extern SEXP _rxode2_rxRmModelLib_(SEXP);
extern SEXP _rxode2_rxDll(SEXP);
extern SEXP _rxode2_rxIsLoaded(SEXP);
extern SEXP _rxode2_rxDynUnload(SEXP);
extern SEXP _rxode2_rxDynLoad(SEXP);
extern SEXP _rxode2_rxDelete(SEXP);
extern SEXP _rxode2_rxGetrxode2(SEXP);
extern SEXP _rxode2_rxC(SEXP);

extern SEXP _rxode2_rxIsCurrent(SEXP);

SEXP _rxode2_cvPost_(SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP, SEXP);
SEXP _rxode2_expandPars_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rinvchisq(SEXP, SEXP, SEXP);

SEXP _rxode2_setProgSupported(SEXP);
SEXP _rxode2_getProgSupported(void);
SEXP _rxode2_rxSetSilentErr(SEXP silentSEXP);
SEXP _rxode2_rxUnloadAll_(void);
SEXP _rxode2_rxLock(SEXP);
SEXP _rxode2_rxUnlock(SEXP);
SEXP _rxode2_rxAllowUnload(SEXP);

void rxode2AdjointSweep(double *tg, double *J, double *dP, double *cover, int *obsK, int ns, int np, int nt, int nobs, double *out, int nCj, int *cjK, int *cjCmt, double *cjAlpha, int nDual, int *dualK, double *dualW, double *dualC);
SEXP _rxode2_rxAdjointSweep(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjSeedFixedSet(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjSeedFixedGet(void);
SEXP _rxode2_rxAdjProbe(SEXP);
SEXP _rxode2_rxAdjTlsDrive(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjSeedRegistered(void);
SEXP _rxode2_rxAdjOpLay(void);
SEXP _rxode2_rxAdjEulerDrive(SEXP, SEXP);
SEXP _rxode2_rxAdjVjpSetModel(SEXP, SEXP);
SEXP _rxode2_rxAdjVjpLeanSetModel(SEXP, SEXP);
SEXP _rxode2_rxAdjJacSetModel(SEXP, SEXP, SEXP, SEXP);
void rxode2AdjJacSet(t_dydt fn, int nComp, int nz, const int *row, const int *col);
SEXP _rxode2_rxAdjJac2SetModel(SEXP, SEXP, SEXP);
void rxode2AdjJac2Set(const int *val, int nH, const int *h2, int nb, int nh, int nOut, int dep);
void rxode2AdjKnownRows(int set, int nBlk, int m, const int *dst, const int *src, const double *coef, int nPrev);
void rxode2LinCmtSolveErr(const char *msg);
int rxPeerSolvable(SEXP mv, int neq);
int rxLhsStoreSet(rx_solve *rx, int on);
const double *rxLhsStoreGet(rx_solve *rx, int solveid, int *nlhs);
SEXP _rxode2_rxAdjVjpPairXSetModel(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjVjpKernelSetR(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjSeedKFixedSet(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjSeedKFixedGet(void);
SEXP _rxode2_rxAdjPairFixedSet(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjBlkSet(SEXP, SEXP);
SEXP _rxode2_rxAdjLsCheckSet(SEXP, SEXP);
SEXP _rxode2_rxAdjLsCheckStat(SEXP);
int rxode2AdjCheckStat(int nsub, int *status);
void rxode2AdjXComb(int nRow, int src, int nBlk, const double *coef);
// its slot in the pointer table (140 - 142 are left to other branches: NULL placeholders; renumber here and in rxode2ptr.h)
#define RXODE2_SLOT_ADJXCOMB 143
// slots 149-150 are taken by the linCmt adjoint (rxode2 #2674)
#define RXODE2_SLOT_ADJKEEPCTL 151   /* RXODE2_PEER_SOLVE_SLOT + 7 */
int rxode2AdjKeepCtl(int what, int sub, const int *lay);
void rxode2AdjCheckSet(const int *tan, const int *par, int nE, int nB);
SEXP _rxode2_rxAdjPairFixedGet(void);
SEXP _rxode2_rxAdjOutHvpFixed(SEXP, SEXP, SEXP);
SEXP _rxode2_rxAdjLayoutOf(SEXP, SEXP);
SEXP _rxode2_rxAdjAllBaseSet(SEXP);
SEXP _rxode2_rxAdjCompParseSet(SEXP);
SEXP _rxode2_rxAdjScCtl(SEXP, SEXP);
SEXP _rxode2_rxPriorBuildSpec(SEXP);
SEXP _rxode2_rxPriorLogDensity(SEXP, SEXP, SEXP);
SEXP _rxode2_rxPriorOmegaToCholOmegaInvGrad(SEXP, SEXP);
void rxode2AdjointTrajSweep(double *tg, double *J, double *dP, int ns, int np, int nt, int *outK, int nOut, int *stateIdx, int nStates, double *result, int nCj, int *cjK, int *cjCmt, double *cjAlpha, int nDual, int *dualK, double *dualW, double *dualC);
SEXP _rxode2_rxAdjointTrajSweep(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxExpandGrid_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxExpandSens_(SEXP, SEXP);
SEXP _rxode2_rxExpandSens2_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxExpandSens3_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxOmegaVarCovDeriv_(SEXP, SEXP);
SEXP _rxode2_rxExpandFEta_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxRepR0_(SEXP);
SEXP _rxode2_rLKJ1(SEXP, SEXP, SEXP);
SEXP _rxode2_rLKJcv1(SEXP, SEXP);
SEXP _rxode2_rLKJcvLsd1(SEXP, SEXP, SEXP);
SEXP _rxode2_rcvC1(SEXP, SEXP, SEXP, SEXP, SEXP);

SEXP _rxode2_rxSeedEng(SEXP);
SEXP _rxode2_rxnorm_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxpois_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxt__(SEXP, SEXP, SEXP);
SEXP _rxode2_rxunif_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxweibull_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxlnorm_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxgeom_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxbeta_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxgamma_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxf_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxexp_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxchisq_(SEXP, SEXP, SEXP);
SEXP _rxode2_rxcauchy_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxbinom_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxnbinomMu_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxnbinom_(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxRmvn0(SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP, SEXP, SEXP, SEXP, SEXP,
                     SEXP);
SEXP _rxode2_invWR1d(SEXP dSEXP, SEXP nuSEXP, SEXP omegaIsCholSEXP);

SEXP _rxode2_rxSimThetaOmega(SEXP paramsSEXP, SEXP omegaSEXP, SEXP omegaDfSEXP, SEXP omegaLowerSEXP, SEXP omegaUpperSEXP,
                             SEXP omegaIsCholSEXP, SEXP omegaSeparationSEXP, SEXP omegaXformSEXP, SEXP nSubSEXP, SEXP thetaMatSEXP,
                             SEXP thetaLowerSEXP, SEXP thetaUpperSEXP, SEXP thetaDfSEXP, SEXP thetaIsCholSEXP, SEXP nStudSEXP,
                             SEXP sigmaSEXP, SEXP sigmaLowerSEXP, SEXP sigmaUpperSEXP, SEXP sigmaDfSEXP, SEXP sigmaIsCholSEXP,
                             SEXP sigmaSeparationSEXP, SEXP sigmaXformSEXP, SEXP nCoresRVSEXP, SEXP nObsSEXP, SEXP dfSubSEXP,
                             SEXP dfObsSEXP, SEXP simSubjectsSEXP, SEXP simVar);

SEXP _rxode2_convertId_(SEXP);

SEXP _rxode2_rpp_(SEXP nS, SEXP lambdaS, SEXP gammaS, SEXP probS, SEXP t0S,
                  SEXP tmaxS, SEXP randomOrderS);

SEXP _rxode2_qsDes(SEXP);

extern int rxIsCurrentC(SEXP obj);

rx_solve *getRxSolve_(void);

void avoid_openmp_hang_within_fork(void);
void initRxThreads(void);

// Remove these functions later...

void rxOptionsIni(void);
/* void rxOptionsIniFocei(void); */

void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);
void rxode2AdjKernDydt0(int *neq, double t, double *y, double *dy);
void rxode2AdjKernDydt1(int *neq, double t, double *y, double *dy);
void rxode2AdjKernNoop(void);
void _update_par_ptr_rd(double t, unsigned int id, rx_solve *rx, int idx,
                        const unsigned char *rd, int nrd);
double _rxPkTime(double t, unsigned int id, rx_solve *rx);
double _rxDoseTime(double t, unsigned int id, rx_solve *rx);
double _rxLagTime(double t, unsigned int id, rx_solve *rx);
double _rxCovSlopeP(double tt, unsigned int id, rx_solve *rx, int idxIn, int p, int order);
void _rxEsFAtRec(unsigned int id, rx_solve *rx, int raw);
double _getParCov(unsigned int id, rx_solve *rx, int parNo, int idx);
double _rxUpdateAtLag(unsigned int id, rx_solve *rx, int idxIn);
/* rxRegisterParLoader / rxRemoveParLoader + t_rxParLoader come from rxode2.h;
   they are exported to downstream packages via the function-pointer table
   (_rxode2_rxode2Ptr below), not R_RegisterCCallable. */

/* dydt forcing hook: rxCallDydtForce is called from generated model code and so
   is resolved via R_GetCCallable; rxRegisterDydtForce / rxRemoveDydtForce are
   exported to plugins via the function-pointer table (like the par loaders). */
void rxCallDydtForce(int *neq, double t, double *y, double *dydt);
const int *rxDydtForceNPtr(void);

int par_progress(int c, int n, int d, int cores, clock_t t0, int stop);
void ind_solve(rx_solve *rx, unsigned int cid, t_dydt_liblsoda dydt_lls,
               t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
               t_dydt c_dydt, t_update_inis u_inis, int jt);
void ind_solve_peer(rx_solve *rx, unsigned int cid, t_dydt_liblsoda dydt_lls,
                    t_dydt_lsoda_dum dydt_lsoda, t_jdum_lsoda jdum,
                    t_dydt c_dydt, t_update_inis u_inis, int jt, const rx_peer_fns *peer);
void par_solve(rx_solve *rx);
int isRstudio(void);

const char *rxGetId(int id);


double phi(double q);
SEXP _rxode2_phi(SEXP q);

double gamma_p(double, double z);
double gamma_q(double, double z);
double tgamma_lower(double a, double z);
double tgamma_upper(double a, double z);
double gamma_p_derivative(double a, double x);
double gamma_q_inv(double a, double q);
double gamma_p_inv(double a, double p);
double gamma_q_inva(double a, double q);
double gamma_p_inva(double a, double p);

int compareFactorVal(int val, const char *factor, const char *value);
int compareFactorInt(int val, const char *factor, int value);
SEXP _rxode2_rxLinCmtSensDebug_(void);
SEXP _rxode2_rxSolve_(SEXP, SEXP, SEXP, SEXP, SEXP,
                      SEXP, SEXP, SEXP);
SEXP _rxode2_rxSolveFromRaw_(SEXP, SEXP, SEXP, SEXP, SEXP,
                             SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxSaveState_(void);
SEXP _rxode2_rxIsSerializeFile_(SEXP);
SEXP _rxode2_rxRestoreState_(SEXP);

SEXP getRxThreads_R(SEXP verbose);
SEXP setRxthreads(SEXP threads, SEXP percent, SEXP throttle);

int getSilentErr(void);
void setSilentErr(int silent);

// current value of the C silent flag, so rxode2() can put it back
SEXP _rxode2_rxGetSilentErr(void) {
  return Rf_ScalarInteger(getSilentErr());
}

#include "rxPrintfFormat.h"
void rxSolveWarnPush(int id, const char *msg, ...) R_PRINTF_FORMAT(2, 3);
void rxSolveWarnFlush(int maxIds);
void rxSolveWarnReset(void);
void rxSetIdLvlFactors(SEXP idLvl);
const char *rxGetIdSim(int id, int *sim);
SEXP _rxTestSolveWarnLabels(SEXP idLvl, SEXP ids, SEXP setLvl, SEXP maxIds);
SEXP _rxTestSolveWarnMany(SEXP ks, SEXP nFlush);
SEXP _rxTestSolveWarnStat(SEXP x);
SEXP _rxTestSolveErrPush(SEXP err);
SEXP _rxTestSolveWarnFlush(void);
SEXP _rxTestParSolveAfterPush(void);
SEXP _rxTestGetIdLabels(SEXP ids);
SEXP _rxTestRestoreOwnedN(void);

int iniSubjectE(int solveid, int inLhs, rx_solving_options_ind *ind, rx_solving_options *op, rx_solve *rx,
                t_update_inis u_inis);

t_update_inis getUpdateInis(void);

void sortIds(rx_solve* rx, int ini);
SEXP _rxode2_sortIdsWanted_(SEXP coresS, SEXP nallS, SEXP throttleS);

void handleTlast(double *time, rx_solving_options_ind *ind);

SEXP _rxode2_rxrandnV(SEXP, SEXP);
SEXP _rxode2_rxErf(SEXP);

void simeps(void);
void simeta(void);
void simepsI(int n);
void simetaI(int n);

void nullGlobals(void);
SEXP _rxode2_codeLoaded(void);
SEXP _rxode2_parseModel(SEXP type);
SEXP _rxode2_isLinCmt(void);
SEXP _rxode2_rxIsReservedName(SEXP inSEXP);
SEXP _rxode2_trans(SEXP parse_file, SEXP prefix, SEXP model_md5, SEXP parseStr,
                   SEXP isEscIn, SEXP inME, SEXP goodFuns, SEXP fullPrintIn);
SEXP _rxode2_rxSetSeed(SEXP);
SEXP _rxode2_meanProbs_(SEXP x, SEXP probs, SEXP naRm, SEXP useT, SEXP pred, SEXP inN);
SEXP _rxode2_binomProbs_(SEXP x, SEXP probs, SEXP naRm, SEXP inN, SEXP cont);
SEXP _rxode2_binomProbsPredVec_(SEXP n, SEXP m, SEXP Y, SEXP M, SEXP doP, SEXP tol);

typedef SEXP (*rxSolveFreeSexp_t)(void);
extern void setZeroMatrix(int which);
extern rx_solve rx_global;
extern rx_solving_options op_global;
extern void setZeroMatrix(int which);
extern void rxModelsAssignC(const char *str0, SEXP assign);

SEXP _rxode2_rxSolveSetup(void);
SEXP _rxode2_rxNTimeCopies_(void);
SEXP _rxode2_rxTestAbiSubjectCounts_(void);
SEXP _rxode2_rxTestAbiStrideProbe_(SEXP, SEXP);

SEXP _rxode2_RcppExport_registerCCallable(void);
SEXP _rxode2_rxParseSetSilentErr(SEXP silentSEXP);

SEXP _rxode2_setCvodeLinearSolver(SEXP);
SEXP _rxode2_setRxBand(SEXP, SEXP, SEXP);
SEXP _rxode2_rxSetModelBand(SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxBandModelDropLib(SEXP);
SEXP _rxode2_rxApiErrTest_(SEXP);
SEXP _rxTestParFail(SEXP);
SEXP _rxTestSolveErrHook(SEXP);

double _rxode2_evalUdf(const char *fun, int n, const double *args);

SEXP _rxode2_rxode2parseSetRstudio(SEXP isRstudioSEXP);
SEXP _rxode2_rxQr(SEXP);
SEXP _rxode2_rxCompilePendingSet(SEXP);

SEXP _rxode2_parse_strncmpci(void);

SEXP _rxode2_rxIsEt2(SEXP);
SEXP _rxode2_etTransEvidIsObs(SEXP);
SEXP _rxode2_etTransGetEvidIsObs(void);
SEXP _rxode2_etTransGetStrCmp(void);
SEXP _rxode2_rxTranslateOneEvent_(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP _rxode2_rxInvChol_(SEXP, SEXP);
SEXP _rxode2_rxSetIni0(SEXP ini0SEXP);
SEXP _rxode2_rxGetIni0(void);
SEXP _rxode2_rxEtTransAsDataFrame_(SEXP inData1SEXP);
SEXP _rxode2_swapMatListWithCube_(SEXP inOSEXP);
SEXP _rxode2_omegaListRse(SEXP omegaInSEXP);

SEXP _rxode2_rxCbindStudyIndividual(SEXP inputParameters, SEXP individualParameters);
SEXP _rxode2_rxModelVarsStack(SEXP xSEXP);
SEXP _rxode2_rxStack_(SEXP DataSEXP, SEXP varsSEXP);

SEXP _rxode2_getWh(SEXP in);

SEXP _rxode2_parseFreeSexp(SEXP last);
SEXP _rxode2_getClassicEvid(SEXP, SEXP, SEXP, SEXP, SEXP,
                            SEXP, SEXP);
SEXP _rxode2_rxQs(SEXP);

SEXP iniLotriPtr(SEXP ptr);
SEXP iniPreciseSumsPtr(SEXP ptr);

SEXP _rxode2_iniDparserPtr(SEXP ptr);
// src/rxode2lincmtLink.cpp: tables shared with rxode2lincmt (forwarders declared in the header)
SEXP _rxode2_iniRxode2lincmtPtrs(SEXP p);
SEXP _rxode2_rxode2lincmtHost(void);
SEXP _rxode2_rxode2lincmtLinked(void);











// test-only driver for _getDur() (see src/handle_evid.cpp)
SEXP _rxode2_getDurTest(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);



SEXP _rxode2_atolRtolFactor_(SEXP);
void allocExtraDosingC(void);
void atolRtolFactorC_(double factor);
void rxSetSolveAtolRtol(double atol, double rtol);
void rxGetSolveAtolRtol(double *atol, double *rtol);

// Cross-DLL OpenMP thread-id override (defined in rxData.cpp); see comment there.
void setRxThreadId(int id);
int getRxThreadId(void);

// threefry RNG engine entry points shared with downstream packages
// (nlmixr2est importance sampling); defined in rxthreefry.cpp.
uint32_t getRxSeed1(int ncores);
void setSeedEng1(uint32_t seed);
void seedEng(int ncores);
double rxNormEng(double mean, double sd);
double rxUnifEng(double low, double hi);
int rxRmvtSetup(void **handle, int d, const double *mu, const double *sigma,
                int isChol, const double *lower, const double *upper, double nu,
                double a, double tol, double nlTol, int nlMaxiter);
int rxRmvtDraw(void *handle, double *out, int n);
void rxRmvtFree(void *handle);

// per-individual ODE solve buffer-pointer accessors (defined in rx2api.c); let a
// downstream caller swap in private, larger solve buffers for a higher-state
// sensitivity model and restore them afterward (nlmixr2est impmap gradient).
void setIndSolvePtr(rx_solving_options_ind* ind, double* solve);
double *getIndSolveSave(rx_solving_options_ind* ind);
void setIndSolveSave(rx_solving_options_ind* ind, double* solveSave);
double *getIndSolveLast(rx_solving_options_ind* ind);
void setIndSolveLast(rx_solving_options_ind* ind, double* solveLast);
double *getIndSolveLast2(rx_solving_options_ind* ind);
void setIndSolveLast2(rx_solving_options_ind* ind, double* solveLast2);

SEXP _rxTestThreadIdSlots(SEXP ptrs);
SEXP _rxTestAdjCheckSet(SEXP ptrs, SEXP tan, SEXP par);
SEXP _rxTestAdjCheckStat(SEXP ptrs, SEXP nsub);
SEXP _rxTestLhsStore(SEXP ptrs, SEXP on, SEXP nsolve, SEXP peer);
SEXP _rxTestDfWalkSlots(SEXP ptrs, SEXP doDose);
SEXP _rxTestDfKeepSlots(SEXP ptrs, SEXP doDose, SEXP lvlName);
SEXP _rxTestDfRefusedSlot(SEXP ptrs);
SEXP _rxTestEtTranForModel(SEXP inData, SEXP obj);
SEXP _rxTestLinCmtScaleUpgrade(SEXP keptS, SEXP linBS, SEXP sensTypeS, SEXP ncmtS,
                               SEXP oralS, SEXP ndiffS, SEXP fmtS);
struct rx_solving_options_ind_s;
int rxode2LinCmtDoseCovMoves(struct rx_solving_options_ind_s *ind, int at);
int rxode2LinCmtLocf(rx_solving_options *op);

SEXP _rxode2_rxode2Ptr(void) {
  rxProtectGuard;
  // Create an external pointer for _lotriLstToMat
  SEXP rxode2rxRmvnSEXP = rxP(R_MakeExternalPtrFn((DL_FUNC)&_rxode2_rxRmvnSEXP, R_NilValue, R_NilValue));

  SEXP rxode2rxParProgress = rxP(R_MakeExternalPtrFn((DL_FUNC)&par_progress, R_NilValue, R_NilValue));

  SEXP rxode2getRxSolve_ = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxSolve_, R_NilValue,
                                                       R_NilValue));
  SEXP rxode2indSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&ind_solve, R_NilValue, R_NilValue));
  SEXP rxode2getTime = rxP(R_MakeExternalPtrFn((DL_FUNC)&getTime, R_NilValue, R_NilValue));
  SEXP rxode2isRstudio = rxP(R_MakeExternalPtrFn((DL_FUNC)&isRstudio, R_NilValue, R_NilValue));
  SEXP rxode2iniSubjectE = rxP(R_MakeExternalPtrFn((DL_FUNC)&iniSubjectE, R_NilValue, R_NilValue));
  SEXP rxode2sortIds = rxP(R_MakeExternalPtrFn((DL_FUNC)&sortIds, R_NilValue, R_NilValue));
  SEXP rxode2_rxode2_rxModelVars_ = rxP(R_MakeExternalPtrFn((DL_FUNC)&_rxode2_rxModelVars_, R_NilValue, R_NilValue));

  SEXP rxode2_par_solve = rxP(R_MakeExternalPtrFn((DL_FUNC)&par_solve, R_NilValue, R_NilValue));
  SEXP rxode2rxGetId = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxGetId, R_NilValue, R_NilValue));
  SEXP rxode2getSolvingOptions = rxP(R_MakeExternalPtrFn((DL_FUNC)&getSolvingOptions, R_NilValue, R_NilValue));

  SEXP rxode2getSolvingOptionsInd = rxP(R_MakeExternalPtrFn((DL_FUNC)&getSolvingOptionsInd, R_NilValue, R_NilValue));

  SEXP rxode2getIndLambda = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLambda, R_NilValue, R_NilValue));

  SEXP rxode2getIndLambdaYj =  rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLambdaYj, R_NilValue, R_NilValue));

  SEXP rxode2getIndLogitLow = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLogitLow, R_NilValue, R_NilValue));

  SEXP rxode2getIndLogitHi = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLogitHi, R_NilValue, R_NilValue));

  SEXP rxode2setIndParPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndParPtr, R_NilValue, R_NilValue));
  SEXP rxode2getIndParPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndParPtr, R_NilValue, R_NilValue));
  SEXP rxode2getIndNallTimes = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndNallTimes, R_NilValue, R_NilValue));
  SEXP rxode2setIndIdx = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndIdx, R_NilValue, R_NilValue));
  SEXP rxode2getIndIx = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndIx, R_NilValue, R_NilValue));
  SEXP rxode2getIndEvid = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndEvid, R_NilValue, R_NilValue));
  SEXP rxode2getIndLhs = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLhs, R_NilValue, R_NilValue));
  SEXP rxode2getIndNdoses = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndNdoses, R_NilValue, R_NilValue));
  SEXP rxode2getIndNevid2 = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndNevid2, R_NilValue, R_NilValue));
  SEXP rxode2setIndSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndSolve, R_NilValue, R_NilValue));
  SEXP rxode2getIndSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndSolve, R_NilValue, R_NilValue));
  SEXP rxode2getIndDv = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndDv, R_NilValue, R_NilValue));
  SEXP rxode2getIndYj = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndYj, R_NilValue, R_NilValue));
  SEXP rxode2getIndLimit = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndLimit, R_NilValue, R_NilValue));
  SEXP rxode2getIndCens = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndCens, R_NilValue, R_NilValue));
  SEXP rxode2getIndIdx = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndIdx, R_NilValue, R_NilValue));
  SEXP rxode2getOpNeq = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpNeq, R_NilValue, R_NilValue));
  SEXP rxode2setOpNeq =  rxP(R_MakeExternalPtrFn((DL_FUNC)&setOpNeq, R_NilValue, R_NilValue));
  SEXP rxode2hasOpBadSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&hasOpBadSolve, R_NilValue, R_NilValue));
  SEXP rxode2getOpNlin = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpNlin, R_NilValue, R_NilValue));
  SEXP rxode2getOpCores = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpCores, R_NilValue, R_NilValue));
  SEXP rxode2getOpNlhs = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpNlhs, R_NilValue, R_NilValue));
  SEXP rxode2getOpStiff = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpStiff, R_NilValue, R_NilValue));
  SEXP rxode2resetOpBadSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&resetOpBadSolve, R_NilValue, R_NilValue));
  SEXP rxode2getRxNsub = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNsub, R_NilValue, R_NilValue));
  SEXP rxode2hasRxLimit = rxP(R_MakeExternalPtrFn((DL_FUNC)&hasRxLimit, R_NilValue, R_NilValue));
  SEXP rxode2hasRxCens = rxP(R_MakeExternalPtrFn((DL_FUNC)&hasRxCens, R_NilValue, R_NilValue));
  SEXP rxode2getRxNall = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNall, R_NilValue, R_NilValue));
  SEXP rxode2getRxNobs = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNobs, R_NilValue, R_NilValue));
  SEXP rxode2getRxNobs2 = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNobs2, R_NilValue, R_NilValue));
  SEXP rxode2getOpIndSolve = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOpIndSolve, R_NilValue, R_NilValue));
  SEXP rxode2getRxNpars = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNpars,
 R_NilValue, R_NilValue));
  SEXP rxode2getIndMixest = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndMixest, R_NilValue, R_NilValue));
  SEXP rxode2setIndMixest = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndMixest, R_NilValue, R_NilValue));
  SEXP rxode2mexpit = rxP(R_MakeExternalPtrFn((DL_FUNC)&mexpit, R_NilValue, R_NilValue));
  SEXP rxode2getRxMixnum = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxMixnum, R_NilValue, R_NilValue));
  SEXP rxode2setRxMixnum = rxP(R_MakeExternalPtrFn((DL_FUNC)&setRxMixnum, R_NilValue, R_NilValue));
  SEXP rxode2getIndTolFactor = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndTolFactor, R_NilValue, R_NilValue));
  SEXP rxode2setIndTolFactor = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndTolFactor, R_NilValue, R_NilValue));
  SEXP rxode2getIndNeqOverride = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndNeqOverride, R_NilValue, R_NilValue));
  SEXP rxode2setIndNeqOverride = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndNeqOverride, R_NilValue, R_NilValue));
  SEXP rxode2rxSetSilentErr =  rxP(R_MakeExternalPtrFn((DL_FUNC)&setSilentErr, R_NilValue, R_NilValue));
  SEXP rxode2getOrdId = rxP(R_MakeExternalPtrFn((DL_FUNC)&getOrdId, R_NilValue, R_NilValue));
  SEXP rxode2solveMethodThreadSafe = rxP(R_MakeExternalPtrFn((DL_FUNC)&solveMethodThreadSafe, R_NilValue, R_NilValue));
  SEXP rxode2atolRtolFactor_ = rxP(R_MakeExternalPtrFn((DL_FUNC)&atolRtolFactorC_, R_NilValue, R_NilValue));
  SEXP rxode2rxInt = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxInt, R_NilValue, R_NilValue));
  SEXP rxode2rxReal = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxReal, R_NilValue, R_NilValue));
  SEXP rxode2getRxNsim = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxNsim, R_NilValue, R_NilValue));
  SEXP rxode2setRxThreadId = rxP(R_MakeExternalPtrFn((DL_FUNC)&setRxThreadId, R_NilValue, R_NilValue));
  SEXP rxode2AdjointSweepPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjointSweep, R_NilValue, R_NilValue));
  SEXP rxode2AdjointTrajSweepPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjointTrajSweep, R_NilValue, R_NilValue));
  SEXP rxode2rxSetSolveAtolRtol = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxSetSolveAtolRtol, R_NilValue, R_NilValue));
  SEXP rxode2rxGetSolveAtolRtol = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxGetSolveAtolRtol, R_NilValue, R_NilValue));
  SEXP rxode2getRxSeed1 = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxSeed1, R_NilValue, R_NilValue));
  SEXP rxode2setSeedEng1 = rxP(R_MakeExternalPtrFn((DL_FUNC)&setSeedEng1, R_NilValue, R_NilValue));
  SEXP rxode2seedEng = rxP(R_MakeExternalPtrFn((DL_FUNC)&seedEng, R_NilValue, R_NilValue));
  SEXP rxode2rxNormEng = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxNormEng, R_NilValue, R_NilValue));
  SEXP rxode2rxUnifEng = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxUnifEng, R_NilValue, R_NilValue));
  SEXP rxode2getIndCmt = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndCmt, R_NilValue, R_NilValue));
  SEXP rxode2setIndSolvePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndSolvePtr, R_NilValue, R_NilValue));
  SEXP rxode2getIndSolveSave = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndSolveSave, R_NilValue, R_NilValue));
  SEXP rxode2setIndSolveSave = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndSolveSave, R_NilValue, R_NilValue));
  SEXP rxode2getIndSolveLast = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndSolveLast, R_NilValue, R_NilValue));
  SEXP rxode2setIndSolveLast = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndSolveLast, R_NilValue, R_NilValue));
  SEXP rxode2getIndSolveLast2 = rxP(R_MakeExternalPtrFn((DL_FUNC)&getIndSolveLast2, R_NilValue, R_NilValue));
  SEXP rxode2setIndSolveLast2 = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndSolveLast2, R_NilValue, R_NilValue));
  SEXP rxode2setIndCmt = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndCmt, R_NilValue, R_NilValue));
  SEXP rxode2EventSensShapeSizePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensShapeSize, R_NilValue, R_NilValue));
  SEXP rxode2EventSensShapeSavePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensShapeSave, R_NilValue, R_NilValue));
  SEXP rxode2EventSensShapeRestorePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensShapeRestore, R_NilValue, R_NilValue));
  SEXP rxode2EventSensLoadFullPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensLoadFull, R_NilValue, R_NilValue));
  SEXP rxode2EventSensGetDimsPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensGetDims, R_NilValue, R_NilValue));
  SEXP rxode2EventSensSetDimsPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensSetDims, R_NilValue, R_NilValue));
  SEXP rxode2EventSensSetActivePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensSetActive, R_NilValue, R_NilValue));
  SEXP rxode2EventSensDeactivatePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2EventSensDeactivate, R_NilValue, R_NilValue));
  SEXP rxode2rxRegisterParLoader = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRegisterParLoader, R_NilValue, R_NilValue));
  SEXP rxode2rxRemoveParLoader = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRemoveParLoader, R_NilValue, R_NilValue));
  SEXP rxode2rxRegisterDydtForce = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRegisterDydtForce, R_NilValue, R_NilValue));
  SEXP rxode2rxRemoveDydtForce = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRemoveDydtForce, R_NilValue, R_NilValue));
  SEXP rxode2rxRegisterParLoaderNamed = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRegisterParLoaderNamed, R_NilValue, R_NilValue));
  SEXP rxode2rxPriorLogDensityEval = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxPriorLogDensityEval, R_NilValue, R_NilValue));
  SEXP rxode2rxPriorOmegaToCholOmegaInvGrad = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxPriorOmegaToCholOmegaInvGrad, R_NilValue, R_NilValue));
  SEXP rxode2getRxThreadId = rxP(R_MakeExternalPtrFn((DL_FUNC)&getRxThreadId, R_NilValue, R_NilValue));
  SEXP rxode2rxRmvtSEXP = rxP(R_MakeExternalPtrFn((DL_FUNC)&_rxode2_rxRmvtSEXP, R_NilValue, R_NilValue));
  SEXP rxode2rxRmvtSetup = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRmvtSetup, R_NilValue, R_NilValue));
  SEXP rxode2rxRmvtDraw = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRmvtDraw, R_NilValue, R_NilValue));
  SEXP rxode2rxRmvtFree = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxRmvtFree, R_NilValue, R_NilValue));
  SEXP rxode2setIndNewind = rxP(R_MakeExternalPtrFn((DL_FUNC)&setIndNewind, R_NilValue, R_NilValue));
  SEXP rxode2rxDfWalkInit = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfWalkInit, R_NilValue, R_NilValue));
  SEXP rxode2rxDfWalkStep = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfWalkStep, R_NilValue, R_NilValue));
  SEXP rxode2rxDfWalkDull = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfWalkDull, R_NilValue, R_NilValue));
  SEXP rxode2rxDfKeepSetup = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfKeepSetup, R_NilValue, R_NilValue));
  SEXP rxode2rxDfKeepFirst = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfKeepFirst, R_NilValue, R_NilValue));
  SEXP rxode2rxDfKeepRow = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfKeepRow, R_NilValue, R_NilValue));
  SEXP rxode2rxDfKeepCols = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfKeepCols, R_NilValue, R_NilValue));
  SEXP rxode2getDfLevels = rxP(R_MakeExternalPtrFn((DL_FUNC)&getDfLevels, R_NilValue, R_NilValue));
  SEXP rxode2rxDfSolveRefused = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxDfSolveRefused, R_NilValue, R_NilValue));
  SEXP rxode2rxSubjConstEnable = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxSubjConstEnable, R_NilValue, R_NilValue));
  SEXP rxode2rxSetIndCache = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxSetIndCache, R_NilValue, R_NilValue));
  SEXP rxode2rxSubjConstClear = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxSubjConstClear, R_NilValue, R_NilValue));
  SEXP rxode2IndSolveThreadP = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndSolveThread, R_NilValue, R_NilValue));
  SEXP rxode2IndNAllTimesP = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndNAllTimes, R_NilValue, R_NilValue));
  SEXP rxode2OpNumLinCarryP = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2OpNumLinCarry, R_NilValue, R_NilValue));
  SEXP rxode2IndLinCmtCarryRowP = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndLinCmtCarryRow, R_NilValue, R_NilValue));
  SEXP rxode2IndLinCmtIniP = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndLinCmtIni, R_NilValue, R_NilValue));
  SEXP rxode2AdjSeedSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjSeedSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjLayoutPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjLayout, R_NilValue, R_NilValue));
  SEXP rxode2AdjLayoutSwapPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjLayoutSwap, R_NilValue, R_NilValue));
  SEXP rxode2AdjTlsBeginPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjTlsBegin, R_NilValue, R_NilValue));
  SEXP rxode2AdjTlsEndPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjTlsEnd, R_NilValue, R_NilValue));
  SEXP rxode2AdjVjpSetModelPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjVjpSetModel, R_NilValue, R_NilValue));
  SEXP rxode2AdjVjpSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjVjpSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjSeedKSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjSeedKSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjPairSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjPairSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjVjpLeanSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjVjpLeanSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjVjpPairXSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjVjpPairXSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjVjpKernelSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjVjpKernelSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjKeepPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjKeep, R_NilValue, R_NilValue));
  SEXP rxode2AdjJacSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjJacSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjJac2SetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjJac2Set, R_NilValue, R_NilValue));
  SEXP rxode2AdjKnownRowsPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjKnownRows, R_NilValue, R_NilValue));
  SEXP rxode2AdjCheckSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjCheckSet, R_NilValue, R_NilValue));
  SEXP rxode2AdjCheckStatPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjCheckStat, R_NilValue, R_NilValue));
  SEXP rxode2AdjXCombPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjXComb, R_NilValue, R_NilValue));
  SEXP rxode2IndSolvePeerPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&ind_solve_peer, R_NilValue, R_NilValue));
  SEXP rxode2LinCmtSolveErrPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtSolveErr, R_NilValue, R_NilValue));
  SEXP rxPeerSolvablePtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxPeerSolvable, R_NilValue, R_NilValue));
  SEXP rxLhsStoreSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxLhsStoreSet, R_NilValue, R_NilValue));
  SEXP rxLhsStoreGetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxLhsStoreGet, R_NilValue, R_NilValue));
  SEXP rxLcAdjSetPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtAdjArm, R_NilValue, R_NilValue));
  SEXP rxLcDoseRecPtr = rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtDoseRec, R_NilValue, R_NilValue));

// slot 145 (RXODE2_PEER_SOLVE_SLOT + 1) is rxode2LinCmtSolveErr
// slot 146 (RXODE2_PEER_SOLVE_SLOT + 2) is rxPeerSolvable
// slots 147-148 are rxLhsStoreSet / rxLhsStoreGet
// slot 149 is rxode2LinCmtAdjArm, slot 150 rxode2LinCmtDoseRec, slot 151 rxode2AdjKeepCtl (main); slot 152
// is rxode2IndIi, slot 153 rxode2LinCmtDoseCovMoves, slot 154 rxode2LinCmtAdjArmThread, slot 155
// rxode2LinCmtLocf, slot 156 rxode2IndSolveNo
#define nVec (RXODE2_PEER_SOLVE_SLOT + 13)
  SEXP ret = rxP(Rf_allocVector(VECSXP, nVec));
  SET_VECTOR_ELT(ret, 0, rxode2rxRmvnSEXP);
  SET_VECTOR_ELT(ret, 1, rxode2rxParProgress);
  SET_VECTOR_ELT(ret, 2, rxode2getRxSolve_);
  SET_VECTOR_ELT(ret, 3, rxode2indSolve);
  SET_VECTOR_ELT(ret, 4, rxode2getTime);
  SET_VECTOR_ELT(ret, 5, rxode2isRstudio);
  SET_VECTOR_ELT(ret, 6, rxode2iniSubjectE);
  SET_VECTOR_ELT(ret, 7, rxode2sortIds);
  SET_VECTOR_ELT(ret, 8, rxode2getSolvingOptions);
  SET_VECTOR_ELT(ret, 9, rxode2getSolvingOptionsInd);
  SET_VECTOR_ELT(ret, 10, rxode2_rxode2_rxModelVars_);
  SET_VECTOR_ELT(ret, 11, rxode2_par_solve);
  SET_VECTOR_ELT(ret, 12, rxode2rxGetId);
  SET_VECTOR_ELT(ret, 13, rxode2getIndLambda);
  SET_VECTOR_ELT(ret, 14, rxode2getIndLambdaYj);
  SET_VECTOR_ELT(ret, 15, rxode2getIndLogitLow);
  SET_VECTOR_ELT(ret, 16, rxode2getIndLogitHi);
  SET_VECTOR_ELT(ret, 17, rxode2setIndParPtr);
  SET_VECTOR_ELT(ret, 18, rxode2getIndParPtr);
  SET_VECTOR_ELT(ret, 19, rxode2getIndNallTimes);
  SET_VECTOR_ELT(ret, 20, rxode2setIndIdx);
  SET_VECTOR_ELT(ret, 21, rxode2getIndIx);
  SET_VECTOR_ELT(ret, 22, rxode2getIndEvid);
  SET_VECTOR_ELT(ret, 23, rxode2getIndLhs);
  SET_VECTOR_ELT(ret, 24, rxode2getIndNdoses);
  SET_VECTOR_ELT(ret, 25, rxode2getIndNevid2);
  SET_VECTOR_ELT(ret, 26, rxode2setIndSolve);
  SET_VECTOR_ELT(ret, 27, rxode2getIndSolve);
  SET_VECTOR_ELT(ret, 28, rxode2getIndDv);
  SET_VECTOR_ELT(ret, 29, rxode2getIndYj);
  SET_VECTOR_ELT(ret, 30, rxode2getIndLimit);
  SET_VECTOR_ELT(ret, 31, rxode2getIndCens);
  SET_VECTOR_ELT(ret, 32, rxode2getIndIdx);
  SET_VECTOR_ELT(ret, 33, rxode2getOpNeq);
  SET_VECTOR_ELT(ret, 34, rxode2setOpNeq);
  SET_VECTOR_ELT(ret, 35, rxode2hasOpBadSolve);
  SET_VECTOR_ELT(ret, 36, rxode2getOpNlin);
  SET_VECTOR_ELT(ret, 37, rxode2getOpCores);
  SET_VECTOR_ELT(ret, 38, rxode2getOpNlhs);
  SET_VECTOR_ELT(ret, 39, rxode2getOpStiff);
  SET_VECTOR_ELT(ret, 40, rxode2resetOpBadSolve);
  SET_VECTOR_ELT(ret, 41, rxode2getRxNsub);
  SET_VECTOR_ELT(ret, 42, rxode2hasRxLimit);
  SET_VECTOR_ELT(ret, 43, rxode2hasRxCens);
  SET_VECTOR_ELT(ret, 44, rxode2getRxNall);
  SET_VECTOR_ELT(ret, 45, rxode2getRxNobs);
  SET_VECTOR_ELT(ret, 46, rxode2getRxNobs2);
  SET_VECTOR_ELT(ret, 47, rxode2getOpIndSolve);
  SET_VECTOR_ELT(ret, 48, rxode2getRxNpars);
  SET_VECTOR_ELT(ret, 49, rxode2getIndMixest);
  SET_VECTOR_ELT(ret, 50, rxode2setIndMixest);
  SET_VECTOR_ELT(ret, 51, rxode2mexpit);
  SET_VECTOR_ELT(ret, 52, rxode2getRxMixnum);
  SET_VECTOR_ELT(ret, 53, rxode2setRxMixnum);
  SET_VECTOR_ELT(ret, 54, rxode2getIndTolFactor);
  SET_VECTOR_ELT(ret, 55, rxode2setIndTolFactor);
  SET_VECTOR_ELT(ret, 56, rxode2getIndNeqOverride);
  SET_VECTOR_ELT(ret, 57, rxode2setIndNeqOverride);
  SET_VECTOR_ELT(ret, 58, rxode2rxSetSilentErr);
  SET_VECTOR_ELT(ret, 59, rxode2getOrdId);
  SET_VECTOR_ELT(ret, 60, rxode2solveMethodThreadSafe);
  SET_VECTOR_ELT(ret, 61, rxode2atolRtolFactor_);
  SET_VECTOR_ELT(ret, 62, rxode2rxInt);
  SET_VECTOR_ELT(ret, 63, rxode2rxReal);
  SET_VECTOR_ELT(ret, 64, rxode2getRxNsim);
  SET_VECTOR_ELT(ret, 65, rxode2setRxThreadId);
  SET_VECTOR_ELT(ret, 66, rxode2AdjointSweepPtr);
  SET_VECTOR_ELT(ret, 67, rxode2AdjointTrajSweepPtr);
  SET_VECTOR_ELT(ret, 68, rxode2rxSetSolveAtolRtol);
  SET_VECTOR_ELT(ret, 69, rxode2rxGetSolveAtolRtol);
  SET_VECTOR_ELT(ret, 70, rxode2getRxSeed1);
  SET_VECTOR_ELT(ret, 71, rxode2setSeedEng1);
  SET_VECTOR_ELT(ret, 72, rxode2seedEng);
  SET_VECTOR_ELT(ret, 73, rxode2rxNormEng);
  SET_VECTOR_ELT(ret, 74, rxode2setIndSolvePtr);
  SET_VECTOR_ELT(ret, 75, rxode2getIndSolveSave);
  SET_VECTOR_ELT(ret, 76, rxode2setIndSolveSave);
  SET_VECTOR_ELT(ret, 77, rxode2getIndSolveLast);
  SET_VECTOR_ELT(ret, 78, rxode2setIndSolveLast);
  SET_VECTOR_ELT(ret, 79, rxode2getIndSolveLast2);
  SET_VECTOR_ELT(ret, 80, rxode2setIndSolveLast2);
  SET_VECTOR_ELT(ret, 81, rxode2rxUnifEng);
  SET_VECTOR_ELT(ret, 82, rxode2getIndCmt);
  SET_VECTOR_ELT(ret, 83, rxode2setIndCmt);
  SET_VECTOR_ELT(ret, 84, rxode2EventSensShapeSizePtr);
  SET_VECTOR_ELT(ret, 85, rxode2EventSensShapeSavePtr);
  SET_VECTOR_ELT(ret, 86, rxode2EventSensShapeRestorePtr);
  SET_VECTOR_ELT(ret, 87, rxode2EventSensLoadFullPtr);
  SET_VECTOR_ELT(ret, 88, rxode2EventSensGetDimsPtr);
  SET_VECTOR_ELT(ret, 89, rxode2EventSensSetDimsPtr);
  SET_VECTOR_ELT(ret, 90, rxode2EventSensSetActivePtr);
  SET_VECTOR_ELT(ret, 91, rxode2EventSensDeactivatePtr);
  SET_VECTOR_ELT(ret, 92, rxode2rxRegisterParLoader);
  SET_VECTOR_ELT(ret, 93, rxode2rxRemoveParLoader);
  SET_VECTOR_ELT(ret, 94, rxode2rxRegisterDydtForce);
  SET_VECTOR_ELT(ret, 95, rxode2rxRemoveDydtForce);
  SET_VECTOR_ELT(ret, 96, rxode2rxRegisterParLoaderNamed);
  SET_VECTOR_ELT(ret, 97, rxode2rxPriorLogDensityEval);
  SET_VECTOR_ELT(ret, 98, rxode2rxPriorOmegaToCholOmegaInvGrad);
  SET_VECTOR_ELT(ret, 99, rxode2getRxThreadId);
  SET_VECTOR_ELT(ret, 100, rxode2rxRmvtSEXP);
  SET_VECTOR_ELT(ret, 101, rxode2rxRmvtSetup);
  SET_VECTOR_ELT(ret, 102, rxode2rxRmvtDraw);
  SET_VECTOR_ELT(ret, 103, rxode2rxRmvtFree);
  SET_VECTOR_ELT(ret, 104, rxode2setIndNewind);
  SET_VECTOR_ELT(ret, 105, rxode2rxDfWalkInit);
  SET_VECTOR_ELT(ret, 106, rxode2rxDfWalkStep);
  SET_VECTOR_ELT(ret, 107, rxode2rxDfWalkDull);
  SET_VECTOR_ELT(ret, 108, rxode2rxDfKeepSetup);
  SET_VECTOR_ELT(ret, 109, rxode2rxDfKeepFirst);
  SET_VECTOR_ELT(ret, 110, rxode2rxDfKeepRow);
  SET_VECTOR_ELT(ret, 111, rxode2rxDfKeepCols);
  SET_VECTOR_ELT(ret, 112, rxode2getDfLevels);
  SET_VECTOR_ELT(ret, 113, rxode2rxDfSolveRefused);
  SET_VECTOR_ELT(ret, 114, rxode2rxSubjConstEnable);
  SET_VECTOR_ELT(ret, 115, rxode2rxSetIndCache);
  SET_VECTOR_ELT(ret, 116, rxode2rxSubjConstClear);
  SET_VECTOR_ELT(ret, 117, rxode2IndSolveThreadP);
  SET_VECTOR_ELT(ret, 118, rxode2IndNAllTimesP);
  SET_VECTOR_ELT(ret, 119, rxode2OpNumLinCarryP);
  SET_VECTOR_ELT(ret, 120, rxode2IndLinCmtCarryRowP);
  SET_VECTOR_ELT(ret, 121, rxode2IndLinCmtIniP);   // rxode2lincmt reads slot 121: do not reuse
  SET_VECTOR_ELT(ret, 122, rxode2AdjLayoutPtr);
  SET_VECTOR_ELT(ret, 123, rxode2AdjLayoutSwapPtr);
  SET_VECTOR_ELT(ret, 124, rxode2AdjTlsBeginPtr);
  SET_VECTOR_ELT(ret, 125, rxode2AdjTlsEndPtr);
  SET_VECTOR_ELT(ret, 126, rxode2AdjVjpSetModelPtr);
  SET_VECTOR_ELT(ret, 127, rxode2AdjVjpSetPtr);
  SET_VECTOR_ELT(ret, 128, rxode2AdjSeedKSetPtr);
  SET_VECTOR_ELT(ret, 129, rxode2AdjPairSetPtr);
  SET_VECTOR_ELT(ret, 130, rxode2AdjVjpLeanSetPtr);
  SET_VECTOR_ELT(ret, 131, rxode2AdjVjpPairXSetPtr);
  SET_VECTOR_ELT(ret, 132, rxode2AdjVjpKernelSetPtr);   // unused downstream (set through .Call)
  SET_VECTOR_ELT(ret, 133, rxode2AdjKeepPtr);
  SET_VECTOR_ELT(ret, 134, rxode2AdjSeedSetPtr);
  SET_VECTOR_ELT(ret, 135, rxode2AdjJacSetPtr);
  SET_VECTOR_ELT(ret, 136, rxode2AdjJac2SetPtr);
  SET_VECTOR_ELT(ret, 137, rxode2AdjKnownRowsPtr);
  SET_VECTOR_ELT(ret, 138, rxode2AdjCheckSetPtr);
  SET_VECTOR_ELT(ret, 139, rxode2AdjCheckStatPtr);
  // slots 140-142 belong to other open branches: each holds an external pointer with a NULL address, so a
  // package built against a branch where the slot is a real function reads NULL ("not available")
  for (int _r = 140; _r < RXODE2_SLOT_ADJXCOMB; ++_r) {
    SET_VECTOR_ELT(ret, _r, rxP(R_MakeExternalPtrFn((DL_FUNC)NULL, R_NilValue, R_NilValue)));
  }
  SET_VECTOR_ELT(ret, RXODE2_SLOT_ADJXCOMB, rxode2AdjXCombPtr);
  SET_VECTOR_ELT(ret, RXODE2_PEER_SOLVE_SLOT, rxode2IndSolvePeerPtr);
  // slots 149-150 belong to the linCmt costate-sweep branch (#2674): reserved here the same way
  for (int _r = 149; _r < RXODE2_SLOT_ADJKEEPCTL; ++_r) {
    if (!Rf_isNull(VECTOR_ELT(ret, _r))) continue;   // (filled)
    SET_VECTOR_ELT(ret, _r, rxP(R_MakeExternalPtrFn((DL_FUNC)NULL, R_NilValue, R_NilValue)));
  }
  SET_VECTOR_ELT(ret, RXODE2_SLOT_ADJKEEPCTL,
                 rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2AdjKeepCtl, R_NilValue, R_NilValue)));
  SET_VECTOR_ELT(ret, RXODE2_PEER_SOLVE_SLOT + 1, rxode2LinCmtSolveErrPtr);
  SET_VECTOR_ELT(ret, RXODE2_PEER_SOLVE_SLOT + 2, rxPeerSolvablePtr);
  SET_VECTOR_ELT(ret, 147, rxLhsStoreSetPtr);
  SET_VECTOR_ELT(ret, 148, rxLhsStoreGetPtr);
  SET_VECTOR_ELT(ret, 149, rxLcAdjSetPtr);
  SET_VECTOR_ELT(ret, 150, rxLcDoseRecPtr);
  SET_VECTOR_ELT(ret, 152, rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndIi, R_NilValue, R_NilValue)));


  SET_VECTOR_ELT(ret, 153, rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtDoseCovMoves, R_NilValue, R_NilValue)));
  SET_VECTOR_ELT(ret, 154, rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtAdjArmThread, R_NilValue, R_NilValue)));
  SET_VECTOR_ELT(ret, 155, rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2LinCmtLocf, R_NilValue, R_NilValue)));
  SET_VECTOR_ELT(ret, 156, rxP(R_MakeExternalPtrFn((DL_FUNC)&rxode2IndSolveNo, R_NilValue, R_NilValue)));
  SEXP retN = rxP(Rf_allocVector(STRSXP, nVec));
  SET_STRING_ELT(retN, 0, Rf_mkChar("rxode2rxRmvnSEXP"));
  SET_STRING_ELT(retN, 1, Rf_mkChar("rxode2rxParProgress"));
  SET_STRING_ELT(retN, 2, Rf_mkChar("rxode2getRxSolve_"));
  SET_STRING_ELT(retN, 3, Rf_mkChar("rxode2indSolve"));
  SET_STRING_ELT(retN, 4, Rf_mkChar("rxode2getTime"));
  SET_STRING_ELT(retN, 5, Rf_mkChar("rxode2isRstudio"));
  SET_STRING_ELT(retN, 6, Rf_mkChar("rxode2iniSubjectE"));
  SET_STRING_ELT(retN, 7, Rf_mkChar("rxode2sortIds"));
  // These two labels do not describe slots 8 and 9 (which are getSolvingOptions
  // and getSolvingOptionsInd), but they are FROZEN.  A released downstream package
  // may have snapshotted this name vector at build time and compare it at load, so
  // renaming a slot breaks that package with no way to patch it retroactively.  The
  // contract is the POSITION; the names are only labels, and correcting one is never
  // worth breaking a reverse dependency.  Append new slots at the end -- never rename
  // or reorder an existing one.
  SET_STRING_ELT(retN, 8, Rf_mkChar("getSolvingOptionsInd"));
  SET_STRING_ELT(retN, 9, Rf_mkChar("rxode2getUpdateInis"));
  SET_STRING_ELT(retN, 10, Rf_mkChar("rxode2_rxode2_rxModelVars_"));
  SET_STRING_ELT(retN, 11, Rf_mkChar("rxode2_par_solve"));
  SET_STRING_ELT(retN, 12, Rf_mkChar("rxode2rxGetId"));
  SET_STRING_ELT(retN, 13, Rf_mkChar("rxode2getIndLambda"));
  SET_STRING_ELT(retN, 14, Rf_mkChar("rxode2getIndLambdaYj"));
  SET_STRING_ELT(retN, 15, Rf_mkChar("rxode2getIndLogitLow"));
  SET_STRING_ELT(retN, 16, Rf_mkChar("rxode2getIndLogitHi"));
  SET_STRING_ELT(retN, 17, Rf_mkChar("rxode2setIndParPtr"));
  SET_STRING_ELT(retN, 18, Rf_mkChar("rxode2getIndParPtr"));
  SET_STRING_ELT(retN, 19, Rf_mkChar("rxode2getIndNallTimes"));
  SET_STRING_ELT(retN, 20, Rf_mkChar("rxode2setIndIdx"));
  SET_STRING_ELT(retN, 21, Rf_mkChar("rxode2getIndIx"));
  SET_STRING_ELT(retN, 22, Rf_mkChar("rxode2getIndEvid"));
  SET_STRING_ELT(retN, 23, Rf_mkChar("rxode2getIndLhs"));
  SET_STRING_ELT(retN, 24, Rf_mkChar("rxode2getIndNdoses"));
  SET_STRING_ELT(retN, 25, Rf_mkChar("rxode2getIndNevid2"));
  SET_STRING_ELT(retN, 26, Rf_mkChar("rxode2setIndSolve"));
  SET_STRING_ELT(retN, 27, Rf_mkChar("rxode2getIndSolve"));
  SET_STRING_ELT(retN, 28, Rf_mkChar("rxode2getIndDv"));
  SET_STRING_ELT(retN, 29, Rf_mkChar("rxode2getIndYj"));
  SET_STRING_ELT(retN, 30, Rf_mkChar("rxode2getIndLimit"));
  SET_STRING_ELT(retN, 31, Rf_mkChar("rxode2getIndCens"));
  SET_STRING_ELT(retN, 32, Rf_mkChar("rxode2getIndIdx"));
  SET_STRING_ELT(retN, 33, Rf_mkChar("rxode2getOpNeq"));
  SET_STRING_ELT(retN, 34, Rf_mkChar("rxode2setOpNeq"));
  SET_STRING_ELT(retN, 35, Rf_mkChar("rxode2hasOpBadSolve"));
  SET_STRING_ELT(retN, 36, Rf_mkChar("rxode2getOpNlin"));
  SET_STRING_ELT(retN, 37, Rf_mkChar("rxode2getOpCores"));
  SET_STRING_ELT(retN, 38, Rf_mkChar("rxode2getOpNlhs"));
  SET_STRING_ELT(retN, 39, Rf_mkChar("rxode2getOpStiff"));
  SET_STRING_ELT(retN, 40, Rf_mkChar("rxode2resetOpBadSolve"));
  SET_STRING_ELT(retN, 41, Rf_mkChar("rxode2getRxNsub"));
  SET_STRING_ELT(retN, 42, Rf_mkChar("rxode2hasRxLimit"));
  SET_STRING_ELT(retN, 43, Rf_mkChar("rxode2hasRxCens"));
  SET_STRING_ELT(retN, 44, Rf_mkChar("rxode2getRxNall"));
  SET_STRING_ELT(retN, 45, Rf_mkChar("rxode2getRxNobs"));
  SET_STRING_ELT(retN, 46, Rf_mkChar("rxode2getRxNobs2"));
  SET_STRING_ELT(retN, 47, Rf_mkChar("rxode2getOpIndSolve"));
  SET_STRING_ELT(retN, 48, Rf_mkChar("rxode2getRxNpars"));
  SET_STRING_ELT(retN, 49, Rf_mkChar("rxode2getIndMixest"));
  SET_STRING_ELT(retN, 50, Rf_mkChar("rxode2setIndMixest"));
  SET_STRING_ELT(retN, 51, Rf_mkChar("rxode2mexpit"));
  SET_STRING_ELT(retN, 52, Rf_mkChar("rxode2getRxMixnum"));
  SET_STRING_ELT(retN, 53, Rf_mkChar("rxode2setRxMixnum"));
  SET_STRING_ELT(retN, 54, Rf_mkChar("rxode2getIndTolFactor"));
  SET_STRING_ELT(retN, 55, Rf_mkChar("rxode2setIndTolFactor"));
  SET_STRING_ELT(retN, 56, Rf_mkChar("rxode2getIndNeqOverride"));
  SET_STRING_ELT(retN, 57, Rf_mkChar("rxode2setIndNeqOverride"));
  SET_STRING_ELT(retN, 58, Rf_mkChar("rxode2rxSetSilentErr"));
  SET_STRING_ELT(retN, 59, Rf_mkChar("rxode2getOrdId"));
  SET_STRING_ELT(retN, 60, Rf_mkChar("rxode2solveMethodThreadSafe"));
  SET_STRING_ELT(retN, 61, Rf_mkChar("rxode2atolRtolFactor_"));
  SET_STRING_ELT(retN, 62, Rf_mkChar("rxode2rxInt"));
  SET_STRING_ELT(retN, 63, Rf_mkChar("rxode2rxReal"));
  SET_STRING_ELT(retN, 64, Rf_mkChar("rxode2getRxNsim"));
  SET_STRING_ELT(retN, 65, Rf_mkChar("rxode2setRxThreadId"));
  SET_STRING_ELT(retN, 66, Rf_mkChar("rxode2AdjointSweep"));
  SET_STRING_ELT(retN, 67, Rf_mkChar("rxode2AdjointTrajSweep"));
  SET_STRING_ELT(retN, 68, Rf_mkChar("rxode2rxSetSolveAtolRtol"));
  SET_STRING_ELT(retN, 69, Rf_mkChar("rxode2rxGetSolveAtolRtol"));
  SET_STRING_ELT(retN, 70, Rf_mkChar("rxode2getRxSeed1"));
  SET_STRING_ELT(retN, 71, Rf_mkChar("rxode2setSeedEng1"));
  SET_STRING_ELT(retN, 72, Rf_mkChar("rxode2seedEng"));
  SET_STRING_ELT(retN, 73, Rf_mkChar("rxode2rxNormEng"));
  SET_STRING_ELT(retN, 74, Rf_mkChar("rxode2setIndSolvePtr"));
  SET_STRING_ELT(retN, 75, Rf_mkChar("rxode2getIndSolveSave"));
  SET_STRING_ELT(retN, 76, Rf_mkChar("rxode2setIndSolveSave"));
  SET_STRING_ELT(retN, 77, Rf_mkChar("rxode2getIndSolveLast"));
  SET_STRING_ELT(retN, 78, Rf_mkChar("rxode2setIndSolveLast"));
  SET_STRING_ELT(retN, 79, Rf_mkChar("rxode2getIndSolveLast2"));
  SET_STRING_ELT(retN, 80, Rf_mkChar("rxode2setIndSolveLast2"));
  SET_STRING_ELT(retN, 81, Rf_mkChar("rxode2rxUnifEng"));
  SET_STRING_ELT(retN, 82, Rf_mkChar("rxode2getIndCmt"));
  SET_STRING_ELT(retN, 83, Rf_mkChar("rxode2setIndCmt"));
  SET_STRING_ELT(retN, 84, Rf_mkChar("rxode2EventSensShapeSize"));
  SET_STRING_ELT(retN, 85, Rf_mkChar("rxode2EventSensShapeSave"));
  SET_STRING_ELT(retN, 86, Rf_mkChar("rxode2EventSensShapeRestore"));
  SET_STRING_ELT(retN, 87, Rf_mkChar("rxode2EventSensLoadFull"));
  SET_STRING_ELT(retN, 88, Rf_mkChar("rxode2EventSensGetDims"));
  SET_STRING_ELT(retN, 89, Rf_mkChar("rxode2EventSensSetDims"));
  SET_STRING_ELT(retN, 90, Rf_mkChar("rxode2EventSensSetActive"));
  SET_STRING_ELT(retN, 91, Rf_mkChar("rxode2EventSensDeactivate"));
  SET_STRING_ELT(retN, 92, Rf_mkChar("rxode2rxRegisterParLoader"));
  SET_STRING_ELT(retN, 93, Rf_mkChar("rxode2rxRemoveParLoader"));
  SET_STRING_ELT(retN, 94, Rf_mkChar("rxode2rxRegisterDydtForce"));
  SET_STRING_ELT(retN, 95, Rf_mkChar("rxode2rxRemoveDydtForce"));
  SET_STRING_ELT(retN, 96, Rf_mkChar("rxode2rxRegisterParLoaderNamed"));
  SET_STRING_ELT(retN, 97, Rf_mkChar("rxPriorLogDensityEval"));
  SET_STRING_ELT(retN, 98, Rf_mkChar("rxPriorOmegaToCholOmegaInvGrad"));
  SET_STRING_ELT(retN, 99, Rf_mkChar("rxode2getRxThreadId"));
  SET_STRING_ELT(retN, 100, Rf_mkChar("rxode2rxRmvtSEXP"));
  SET_STRING_ELT(retN, 101, Rf_mkChar("rxode2rxRmvtSetup"));
  SET_STRING_ELT(retN, 102, Rf_mkChar("rxode2rxRmvtDraw"));
  SET_STRING_ELT(retN, 103, Rf_mkChar("rxode2rxRmvtFree"));
  SET_STRING_ELT(retN, 104, Rf_mkChar("rxode2setIndNewind"));
  SET_STRING_ELT(retN, 105, Rf_mkChar("rxode2rxDfWalkInit"));
  SET_STRING_ELT(retN, 106, Rf_mkChar("rxode2rxDfWalkStep"));
  SET_STRING_ELT(retN, 107, Rf_mkChar("rxode2rxDfWalkDull"));
  SET_STRING_ELT(retN, 108, Rf_mkChar("rxode2rxDfKeepSetup"));
  SET_STRING_ELT(retN, 109, Rf_mkChar("rxode2rxDfKeepFirst"));
  SET_STRING_ELT(retN, 110, Rf_mkChar("rxode2rxDfKeepRow"));
  SET_STRING_ELT(retN, 111, Rf_mkChar("rxode2rxDfKeepCols"));
  SET_STRING_ELT(retN, 112, Rf_mkChar("rxode2getDfLevels"));
  SET_STRING_ELT(retN, 113, Rf_mkChar("rxode2rxDfSolveRefused"));
  SET_STRING_ELT(retN, 114, Rf_mkChar("rxode2rxSubjConstEnable"));
  SET_STRING_ELT(retN, 115, Rf_mkChar("rxode2rxSetIndCache"));
  SET_STRING_ELT(retN, 116, Rf_mkChar("rxode2rxSubjConstClear"));
  SET_STRING_ELT(retN, 117, Rf_mkChar("rxode2IndSolveThread"));
  SET_STRING_ELT(retN, 118, Rf_mkChar("rxode2IndNAllTimes"));
  SET_STRING_ELT(retN, 119, Rf_mkChar("rxode2OpNumLinCarry"));
  SET_STRING_ELT(retN, 120, Rf_mkChar("rxode2IndLinCmtCarryRow"));
  SET_STRING_ELT(retN, 121, Rf_mkChar("rxode2IndLinCmtIni"));
  SET_STRING_ELT(retN, 122, Rf_mkChar("rxode2AdjLayout"));
  SET_STRING_ELT(retN, 123, Rf_mkChar("rxode2AdjLayoutSwap"));
  SET_STRING_ELT(retN, 124, Rf_mkChar("rxode2AdjTlsBegin"));
  SET_STRING_ELT(retN, 125, Rf_mkChar("rxode2AdjTlsEnd"));
  SET_STRING_ELT(retN, 126, Rf_mkChar("rxode2AdjVjpSetModel"));
  SET_STRING_ELT(retN, 127, Rf_mkChar("rxode2AdjVjpSet"));
  SET_STRING_ELT(retN, 128, Rf_mkChar("rxode2AdjSeedKSet"));
  SET_STRING_ELT(retN, 129, Rf_mkChar("rxode2AdjPairSet"));
  SET_STRING_ELT(retN, 130, Rf_mkChar("rxode2AdjVjpLeanSet"));
  SET_STRING_ELT(retN, 131, Rf_mkChar("rxode2AdjVjpPairXSet"));
  SET_STRING_ELT(retN, 132, Rf_mkChar("rxode2AdjVjpKernelSet"));
  SET_STRING_ELT(retN, 133, Rf_mkChar("rxode2AdjKeep"));
  SET_STRING_ELT(retN, 134, Rf_mkChar("rxode2AdjSeedSet"));
  SET_STRING_ELT(retN, 135, Rf_mkChar("rxode2AdjJacSet"));
  SET_STRING_ELT(retN, 136, Rf_mkChar("rxode2AdjJac2Set"));
  SET_STRING_ELT(retN, 137, Rf_mkChar("rxode2AdjKnownRows"));
  SET_STRING_ELT(retN, 138, Rf_mkChar("rxode2AdjCheckSet"));
  SET_STRING_ELT(retN, 139, Rf_mkChar("rxode2AdjCheckStat"));
  // slots 140-142 are left for other open branches: empty, with a unique placeholder name
  for (int _r = 140; _r < RXODE2_SLOT_ADJXCOMB; ++_r) {
    char _nm[32];
    snprintf(_nm, sizeof(_nm), "rxode2Reserved%d", _r);
    SET_STRING_ELT(retN, _r, Rf_mkChar(_nm));
  }
  SET_STRING_ELT(retN, RXODE2_SLOT_ADJXCOMB, Rf_mkChar("rxode2AdjXComb"));
  SET_STRING_ELT(retN, RXODE2_PEER_SOLVE_SLOT, Rf_mkChar("rxode2IndSolvePeer"));
  // rxode2lincmt finds this one by name
  SET_STRING_ELT(retN, RXODE2_PEER_SOLVE_SLOT + 1, Rf_mkChar("rxode2LinCmtSolveErr"));
  SET_STRING_ELT(retN, RXODE2_PEER_SOLVE_SLOT + 2, Rf_mkChar("rxPeerSolvable"));
  SET_STRING_ELT(retN, 147, Rf_mkChar("rxLhsStoreSet"));
  SET_STRING_ELT(retN, 148, Rf_mkChar("rxLhsStoreGet"));
  SET_STRING_ELT(retN, 149, Rf_mkChar("rxode2LinCmtAdjArm"));
  SET_STRING_ELT(retN, 150, Rf_mkChar("rxode2LinCmtDoseRec"));  // rxode2lincmt finds it by name
  for (int _r = 149; _r < RXODE2_SLOT_ADJKEEPCTL; ++_r) {
    if (LENGTH(STRING_ELT(retN, _r)) > 0) continue;
    char _nm[32];
    snprintf(_nm, sizeof(_nm), "rxode2Reserved%d", _r);
    SET_STRING_ELT(retN, _r, Rf_mkChar(_nm));
  }
  SET_STRING_ELT(retN, RXODE2_SLOT_ADJKEEPCTL, Rf_mkChar("rxode2AdjKeepCtl"));
  SET_STRING_ELT(retN, 152, Rf_mkChar("rxode2IndIi"));  // rxode2lincmt finds it by name
  SET_STRING_ELT(retN, 153, Rf_mkChar("rxode2LinCmtDoseCovMoves"));  // rxode2lincmt finds it by name
  SET_STRING_ELT(retN, 154, Rf_mkChar("rxode2LinCmtAdjArmThread"));
  SET_STRING_ELT(retN, 155, Rf_mkChar("rxode2LinCmtLocf"));  // rxode2lincmt finds it by name
  SET_STRING_ELT(retN, 156, Rf_mkChar("rxode2IndSolveNo"));

  // Nothing is validated here.  Every reverse dependency calls this at load, so a
  // check that fails takes them all down at once and they cannot be patched
  // retroactively.  The "every slot is filled" invariant is asserted in rxode2's own
  // test suite instead (tests/testthat/test-event-sensitivities-api.R).

#undef nVec

  // Set the names attribute of the list
  Rf_setAttrib(ret, R_NamesSymbol, retN);

  // Unprotect all protected objects
  rxUPAll();

  // Return the list of external pointers
  return ret;
}

SEXP _rxode2_powerD(SEXP, SEXP, SEXP, SEXP, SEXP,
                    SEXP);
SEXP _rxode2_powerLDL(SEXP, SEXP, SEXP, SEXP, SEXP,
                      SEXP);
SEXP _rxode2_activationF(SEXP xS, SEXP typeS);
SEXP _rxode2_activationF2(SEXP xS, SEXP aS, SEXP typeS);



SEXP _rxode2_getLinInfo_(SEXP);
SEXP _rxode2_getCmtNum_(SEXP, SEXP, SEXP);
SEXP _rxode2_cmtSupportsInfusion_(SEXP, SEXP);
SEXP _rxode2_cmtSupportsOff_(SEXP, SEXP);
SEXP _rxode2_mexpit(SEXP p);
SEXP _rxode2_dmexpit(SEXP p);
SEXP _rxode2_mlogit_f(SEXP x, SEXP p);
SEXP _rxode2_mlogit_j(SEXP x);
SEXP _rxode2_rxMemoryComponents_(SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryGpuComponents_(SEXP,SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryAdjointComponents_(SEXP,SEXP,SEXP,SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryAdjCompanion_(SEXP,SEXP);
SEXP _rxode2_rxMemorySplineCovComponents_(SEXP,SEXP);
SEXP _rxode2_rxMemoryRos4Components_(SEXP,SEXP);
SEXP _rxode2_rxMemorySensBlkComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemorySubjConstComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxCovCacheOn_(SEXP);
SEXP _rxode2_rxMemoryDrawTapeComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryJointDrawComponents_(SEXP,SEXP);
SEXP _rxode2_rxMemoryCrossComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryTteComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryLhsStoreComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxMemoryLagStateComponents_(SEXP,SEXP,SEXP);
SEXP _rxode2_rxAdjWorkStats_(void);
SEXP _rxode2_rxRamBytes_(void);
SEXP _rxode2_rxSolveSetCurObj_(SEXP);
SEXP _rxode2_rxPruneC(SEXP, SEXP, SEXP);

extern SEXP _rxode2_rxRegisterTestParLoaders(SEXP);
extern SEXP _rxode2_rxRemoveTestParLoaders(void);
extern SEXP _rxode2_rxRegisterTestParLoaderNamed(SEXP);
extern SEXP _rxode2_rxRegisterTestDydtForce(void);
extern SEXP _rxode2_rxRemoveTestDydtForce(void);
extern SEXP _rxode2_rxGetInjectedPars(void);
extern SEXP _rxode2_rxSetForcedPars(SEXP, SEXP);
extern SEXP _rxode2_rxClearForcedPars(void);
extern SEXP _rxode2_rxSetActiveParLoader(SEXP);
extern SEXP _rxode2_rxClearActiveParLoader(void);

void R_init_rxode2(DllInfo *info){
  allocExtraDosingC();
  R_CallMethodDef callMethods[]  = {
    {"_rxode2_rxRegisterTestParLoaders", (DL_FUNC) &_rxode2_rxRegisterTestParLoaders, 1},
    {"_rxode2_rxRemoveTestParLoaders", (DL_FUNC) &_rxode2_rxRemoveTestParLoaders, 0},
    {"_rxode2_rxRegisterTestParLoaderNamed", (DL_FUNC) &_rxode2_rxRegisterTestParLoaderNamed, 1},
    {"_rxode2_rxRegisterTestDydtForce", (DL_FUNC) &_rxode2_rxRegisterTestDydtForce, 0},
    {"_rxode2_rxRemoveTestDydtForce", (DL_FUNC) &_rxode2_rxRemoveTestDydtForce, 0},
    {"_rxode2_rxGetInjectedPars", (DL_FUNC) &_rxode2_rxGetInjectedPars, 0},
    {"_rxode2_rxSetForcedPars", (DL_FUNC) &_rxode2_rxSetForcedPars, 2},
    {"_rxode2_rxClearForcedPars", (DL_FUNC) &_rxode2_rxClearForcedPars, 0},
    {"_rxode2_rxSetActiveParLoader", (DL_FUNC) &_rxode2_rxSetActiveParLoader, 1},
    {"_rxode2_rxClearActiveParLoader", (DL_FUNC) &_rxode2_rxClearActiveParLoader, 0},
    {"_rxTestSolveWarnLabels", (DL_FUNC) &_rxTestSolveWarnLabels, 4},
    {"_rxTestSolveWarnMany", (DL_FUNC) &_rxTestSolveWarnMany, 2},
    {"_rxTestSolveWarnStat", (DL_FUNC) &_rxTestSolveWarnStat, 1},
    {"_rxTestSolveErrPush", (DL_FUNC) &_rxTestSolveErrPush, 1},
    {"_rxTestSolveWarnFlush", (DL_FUNC) &_rxTestSolveWarnFlush, 0},
    {"_rxTestParSolveAfterPush", (DL_FUNC) &_rxTestParSolveAfterPush, 0},
    {"_rxTestGetIdLabels", (DL_FUNC) &_rxTestGetIdLabels, 1},
    {"_rxTestRestoreOwnedN", (DL_FUNC) &_rxTestRestoreOwnedN, 0},
    {"_rxode2_qsDes", (DL_FUNC) &_rxode2_qsDes, 1},
    {"_rxode2_rxGetSerialType_", (DL_FUNC) &_rxode2_rxGetSerialType_, 1},
    {"_rxode2_mlogit_f", (DL_FUNC) &_rxode2_mlogit_f, 2},
    {"_rxode2_mlogit_j", (DL_FUNC) &_rxode2_mlogit_j, 1},
    {"_rxode2_mexpit", (DL_FUNC) &_rxode2_mexpit, 1},
    {"_rxode2_dmexpit", (DL_FUNC) &_rxode2_dmexpit, 1},
    {"_rxode2_cmtSupportsOff_", (DL_FUNC) &_rxode2_cmtSupportsOff_, 2},
    {"_rxode2_cmtSupportsInfusion_", (DL_FUNC) &_rxode2_cmtSupportsInfusion_, 2},
    {"_rxode2_getCmtNum_", (DL_FUNC) &_rxode2_getCmtNum_, 3},
    {"_rxode2_getLinInfo_", (DL_FUNC) &_rxode2_getLinInfo_, 1},
    {"_rxode2_getDurTest", (DL_FUNC) &_rxode2_getDurTest, 6},
    {"_rxode2_activationF2", (DL_FUNC) &_rxode2_activationF2, 3},
    {"_rxode2_activationF", (DL_FUNC) &_rxode2_activationF, 2},
    {"_rxode2_itoletter", (DL_FUNC) &_rxode2_itoletter, 2},
    {"_rxode2_itostr", (DL_FUNC) &_rxode2_itostr, 2},
    {"_rxode2_powerD", (DL_FUNC) &_rxode2_powerD, 6},
    {"_rxode2_powerLDL", (DL_FUNC) &_rxode2_powerLDL, 6},
    {"_rxode2_rxode2Ptr", (DL_FUNC) &_rxode2_rxode2Ptr, 0},
    {"_rxTestThreadIdSlots", (DL_FUNC) &_rxTestThreadIdSlots, 1},
    {"_rxTestAdjCheckSet", (DL_FUNC) &_rxTestAdjCheckSet, 3},
    {"_rxTestAdjCheckStat", (DL_FUNC) &_rxTestAdjCheckStat, 2},
    {"_rxTestLhsStore", (DL_FUNC) &_rxTestLhsStore, 4},
    {"_rxTestDfWalkSlots", (DL_FUNC) &_rxTestDfWalkSlots, 2},
    {"_rxTestDfKeepSlots", (DL_FUNC) &_rxTestDfKeepSlots, 3},
    {"_rxTestDfRefusedSlot", (DL_FUNC) &_rxTestDfRefusedSlot, 1},
    {"_rxTestEtTranForModel", (DL_FUNC) &_rxTestEtTranForModel, 2},
    {"_rxTestLinCmtScaleUpgrade", (DL_FUNC) &_rxTestLinCmtScaleUpgrade, 7},
    {"_rxode2_iniDparserPtr", (DL_FUNC) &_rxode2_iniDparserPtr, 1},
    {"_iniPreciseSumsPtr", (DL_FUNC) &iniPreciseSumsPtr, 1},
    {"_iniLotriPtr", (DL_FUNC) &iniLotriPtr, 1},
    {"_rxode2_iniRxode2lincmtPtrs", (DL_FUNC) &_rxode2_iniRxode2lincmtPtrs, 1},
    {"_rxode2_rxode2lincmtHost", (DL_FUNC) &_rxode2_rxode2lincmtHost, 0},
    {"_rxode2_rxode2lincmtLinked", (DL_FUNC) &_rxode2_rxode2lincmtLinked, 0},
    {"_rxode2_rxode2parseSetRstudio", (DL_FUNC) &_rxode2_rxode2parseSetRstudio, 1},
    {"_rxode2_rxQs", (DL_FUNC) &_rxode2_rxQs, 1},
    {"_rxode2_rxQr", (DL_FUNC) &_rxode2_rxQr, 1},
    {"_rxode2_rxCompilePendingSet", (DL_FUNC) &_rxode2_rxCompilePendingSet, 1},
    {"_rxode2_getClassicEvid", (DL_FUNC) &_rxode2_getClassicEvid, 7},
    {"_rxode2_parseFreeSexp", (DL_FUNC) &_rxode2_parseFreeSexp, 1},
    {"_rxode2_getWh", (DL_FUNC) &_rxode2_getWh, 1},
    {"_rxode2_rxStack_", (DL_FUNC) &_rxode2_rxStack_, 2},
    {"_rxode2_rxCbindStudyIndividual", (DL_FUNC) &_rxode2_rxCbindStudyIndividual, 2},
    {"_rxode2_rxModelVarsStack", (DL_FUNC) &_rxode2_rxModelVarsStack, 1},
    {"_rxode2_omegaListRse", (DL_FUNC) &_rxode2_omegaListRse, 1},
    {"_rxode2_swapMatListWithCube_", (DL_FUNC) &_rxode2_swapMatListWithCube_, 1},
    {"_rxode2_rxEtTransAsDataFrame_", (DL_FUNC) &_rxode2_rxEtTransAsDataFrame_, 1},
    {"_rxode2_rxSetIni0", (DL_FUNC) &_rxode2_rxSetIni0, 1},
    {"_rxode2_rxGetIni0", (DL_FUNC) &_rxode2_rxGetIni0, 0},
    {"_rxode2_etTransEvidIsObs", (DL_FUNC) &_rxode2_etTransEvidIsObs, 1},
    {"_rxode2_etTransGetEvidIsObs", (DL_FUNC) &_rxode2_etTransGetEvidIsObs, 0},
    {"_rxode2_etTransGetStrCmp", (DL_FUNC) &_rxode2_etTransGetStrCmp, 0},
    {"_rxode2_rxTranslateOneEvent_", (DL_FUNC) &_rxode2_rxTranslateOneEvent_, 9},
    {"_rxode2_rxPruneC", (DL_FUNC) &_rxode2_rxPruneC, 3},
    {"_rxode2_rxInvChol_", (DL_FUNC) &_rxode2_rxInvChol_, 2},
    {"_rxode2_parse_strncmpci",(DL_FUNC) &_rxode2_parse_strncmpci, 0},
    {"_rxode2_rxParseSetSilentErr", (DL_FUNC) &_rxode2_rxParseSetSilentErr, 1},
    {"_rxode2_rxIsEt2", (DL_FUNC) &_rxode2_rxIsEt2, 1},
    {"_rxode2_rxSolveSetup", (DL_FUNC) &_rxode2_rxSolveSetup, 0},
    {"_rxode2_rxNTimeCopies_", (DL_FUNC) &_rxode2_rxNTimeCopies_, 0},
    {"_rxode2_rxTestAbiSubjectCounts_", (DL_FUNC) &_rxode2_rxTestAbiSubjectCounts_, 0},
    {"_rxode2_rxTestAbiStrideProbe_", (DL_FUNC) &_rxode2_rxTestAbiStrideProbe_, 2},
    {"_rxode2_isIntel", (DL_FUNC) &_rxode2_isIntel, 0},
    {"_rxode2_binomProbsPredVec_", (DL_FUNC) &_rxode2_binomProbsPredVec_, 6},
    {"_rxode2_binomProbs_", (DL_FUNC) &_rxode2_binomProbs_, 5},
    {"_rxode2_meanProbs_", (DL_FUNC) &_rxode2_meanProbs_, 6},
    {"_rxProgress", (DL_FUNC) &_rxProgress, 2},
    {"_rxTick", (DL_FUNC) &_rxTick, 0},
    {"_rxProgressStop", (DL_FUNC) &_rxProgressStop, 1},
    {"_rxProgressAbort", (DL_FUNC) &_rxProgressAbort, 1},
    {"_rxode2_trans", (DL_FUNC) &_rxode2_trans, 8},
    {"_rxode2_codegen", (DL_FUNC) &_rxode2_codegen, 20},
    {"_rxode2_setEventSensDims", (DL_FUNC) &_rxode2_setEventSensDims, 4},
    {"_rxode2_setEventSensUseCalcJac", (DL_FUNC) &_rxode2_setEventSensUseCalcJac, 1},
    {"_rxode2_setEventSensNParam3", (DL_FUNC) &_rxode2_setEventSensNParam3, 1},
    {"_rxode2_eventSensLoad", (DL_FUNC) &_rxode2_eventSensLoad, 5},
    {"_rxode2_eventSensLoadFull", (DL_FUNC) &_rxode2_eventSensLoadFull, 7},
    {"_rxode2_eventSensSetDims", (DL_FUNC) &_rxode2_eventSensSetDims, 6},
    {"_rxode2_eventSensGetDims", (DL_FUNC) &_rxode2_eventSensGetDims, 0},
    {"_rxode2_rxSubjConstEnable_", (DL_FUNC) &_rxode2_rxSubjConstEnable_, 1},
    {"_rxode2_rxSubjConstLayout_", (DL_FUNC) &_rxode2_rxSubjConstLayout_, 0},
    {"_rxode2_rxIndLinSteps", (DL_FUNC) &_rxode2_rxIndLinSteps, 0},
    {"_rxode2_rxIndLinExpStats", (DL_FUNC) &_rxode2_rxIndLinExpStats, 1},
    {"_rxode2_rxIndLinDriveTeam", (DL_FUNC) &_rxode2_rxIndLinDriveTeam, 2},
    {"_rxode2_rxPeerSolveTest", (DL_FUNC) &_rxode2_rxPeerSolveTest, 2},
    {"_rxode2_rxPeerSolveStateTest", (DL_FUNC) &_rxode2_rxPeerSolveStateTest, 2},
    {"_rxode2_rxSensLayTest", (DL_FUNC) &_rxode2_rxSensLayTest, 1},
    {"_rxode2_rxSensDepthTest", (DL_FUNC) &_rxode2_rxSensDepthTest, 1},
    {"_rxode2_rxSensDepTest", (DL_FUNC) &_rxode2_rxSensDepTest, 1},
    {"_rxode2_rxSensBlockLay", (DL_FUNC) &_rxode2_rxSensBlockLay, 1},
    {"_rxode2_rxPeerSolvable_", (DL_FUNC) &_rxode2_rxPeerSolvable_, 2},
    {"_rxode2_eventSensDeactivate", (DL_FUNC) &_rxode2_eventSensDeactivate, 0},
    {"_rxode2_eventSensSetPruned", (DL_FUNC) &_rxode2_eventSensSetPruned, 4},
    {"_rxode2_dop853PairsMin", (DL_FUNC) &_rxode2_dop853PairsMin, 1},
    {"_rxode2_eventSensShapeSave", (DL_FUNC) &_rxode2_eventSensShapeSave, 0},
    {"_rxode2_eventSensShapeRestore", (DL_FUNC) &_rxode2_eventSensShapeRestore, 1},
    {"_rxode2_codeLoaded", (DL_FUNC) &_rxode2_codeLoaded, 0},
    {"_rxode2_parseModel", (DL_FUNC) &_rxode2_parseModel, 1},
    {"_rxode2_rxSubjConstInfo", (DL_FUNC) &_rxode2_rxSubjConstInfo, 0},
    {"_rxode2_rxFromSEChar", (DL_FUNC) &_rxode2_rxFromSEChar, 4},
    {"_rxode2_rxToSEChar", (DL_FUNC) &_rxode2_rxToSEChar, 2},
    {"_rxode2_rxToSEenv", (DL_FUNC) &_rxode2_rxToSEenv, 2},
    {"_rxode2_seFormatDouble", (DL_FUNC) &_rxode2_seFormatDouble, 2},
    {"_rxode2_seFromSEfnTable", (DL_FUNC) &_rxode2_seFromSEfnTable, 0},
    {"_rxode2_seStepZero", (DL_FUNC) &_rxode2_seStepZero, 2},
    {"_rxode2_seCachePutR", (DL_FUNC) &_rxode2_seCachePutR, 3},
    {"_rxode2_seCacheResetR", (DL_FUNC) &_rxode2_seCacheResetR, 0},
    {"_rxode2_seStatsR", (DL_FUNC) &_rxode2_seStatsR, 1},
    {"_rxode2_rxCse", (DL_FUNC) &_rxode2_rxCse, 3},
    {"_rxode2_rxCsePickThreads", (DL_FUNC) &_rxode2_rxCsePickThreads, 1},
    {"_rxode2_rxDparserParallel", (DL_FUNC) &_rxode2_rxDparserParallel, 1},
    {"_rxode2_isLinCmt", (DL_FUNC) &_rxode2_isLinCmt, 0},
    {"_rxode2_rxIsReservedName", (DL_FUNC) &_rxode2_rxIsReservedName, 1},
    {"rxode2_get_mv", (DL_FUNC) &rxode2_get_mv, 0},
    {"_rxode2_rxGetSeed", (DL_FUNC) &_rxode2_rxGetSeed, 0},
    {"_rxode2_setGlobalSeed", (DL_FUNC) &_rxode2_setGlobalSeed, 1},
    {"_rxode2_rxInv", (DL_FUNC) &_rxode2_rxInv, 1},
    {"_rxCholInv", (DL_FUNC) &_rxCholInv, 3},
    {"_rxode2_rxSymInvCholEnvCalculate", (DL_FUNC) &_rxode2_rxSymInvCholEnvCalculate, 3},
    {"_rxode2_rxSymInvChol", (DL_FUNC) &_rxode2_rxSymInvChol, 4},
    {"_rxode2_rxIs", (DL_FUNC) &_rxode2_rxIs, 2},
    {"_rxode2_rxModelVars_", (DL_FUNC) &_rxode2_rxModelVars_, 1},
    {"_rxode2_rxState", (DL_FUNC) &_rxode2_rxState, 2},
    {"_rxode2_rxParams_", (DL_FUNC) &_rxode2_rxParams_, 1},
    {"_rxode2_rxDfdy", (DL_FUNC) &_rxode2_rxDfdy, 1},
    {"_rxode2_rxLhs", (DL_FUNC) &_rxode2_rxLhs, 1},
    {"_rxode2_rxInits", (DL_FUNC) &_rxode2_rxInits, 7},
    {"_rxode2_rxSetupIni", (DL_FUNC) &_rxode2_rxSetupIni, 2},
    {"_rxode2_rxSetupScale", (DL_FUNC) &_rxode2_rxSetupScale, 3},
    {"_rxode2_rxSolveGet", (DL_FUNC) &_rxode2_rxSolveGet, 3},
    {"_rxode2_rxSolveUpdate", (DL_FUNC) &_rxode2_rxSolveUpdate, 3},
    {"_rxode2_rxAssignPtr", (DL_FUNC) &_rxode2_rxAssignPtr, 1},
    {"_rxode2_rxRmModelLib_",(DL_FUNC) &_rxode2_rxRmModelLib_, 1},
    {"_rxode2_rxDll",(DL_FUNC) &_rxode2_rxDll, 1},
    {"_rxode2_rxC",(DL_FUNC) &_rxode2_rxC, 1},
    {"_rxode2_rxIsLoaded", (DL_FUNC) &_rxode2_rxIsLoaded, 1},
    {"_rxode2_rxDynUnload", (DL_FUNC) &_rxode2_rxDynUnload, 1},
    {"_rxode2_rxDynLoad", (DL_FUNC) &_rxode2_rxDynLoad, 1},
    {"_rxode2_rxDelete", (DL_FUNC) &_rxode2_rxDelete, 1},
    {"_rxode2_rxGetrxode2", (DL_FUNC) &_rxode2_rxGetrxode2, 1},
    {"_rxode2_rxIsCurrent", (DL_FUNC) &_rxode2_rxIsCurrent, 1},
    {"_rxode2_cvPost_", (DL_FUNC) &_rxode2_cvPost_, 7},
    {"_rxode2_rinvchisq", (DL_FUNC) &_rxode2_rinvchisq, 3},
    {"_rxode2_dynLoad", (DL_FUNC) &_rxode2_dynLoad, 1},
    {"_rxode2_rxSolveFree", (DL_FUNC) &_rxode2_rxSolveFree, 0},
    {"_rxode2_setRstudio", (DL_FUNC) &_rxode2_setRstudio, 1},
    {"_rxode2_RcppExport_registerCCallable", (DL_FUNC) &_rxode2_RcppExport_registerCCallable, 0},
    {"_rxode2_setProgSupported", (DL_FUNC) &_rxode2_setProgSupported, 1},
    {"_rxode2_getProgSupported", (DL_FUNC) &_rxode2_getProgSupported, 0},
    {"_rxode2_rxUpdateTrans_", (DL_FUNC) &_rxode2_rxUpdateTrans_, 3},
    {"_rxode2_etTrans", (DL_FUNC) &_rxode2_etTrans, 16},
    {"_rxode2_rxSolveSEXP", (DL_FUNC) &_rxode2_rxSolveSEXP, 8},
    {"_rxode2_dropUnitsRxSolve", (DL_FUNC) &_rxode2_dropUnitsRxSolve, 1},
    {"_rxode2_rxAdjointSweep", (DL_FUNC) &_rxode2_rxAdjointSweep, 9},
    {"_rxode2_rxAdjSeedFixedSet", (DL_FUNC) &_rxode2_rxAdjSeedFixedSet, 3},
    {"_rxode2_rxAdjSeedFixedGet", (DL_FUNC) &_rxode2_rxAdjSeedFixedGet, 0},
    {"_rxode2_rxAdjProbe", (DL_FUNC) &_rxode2_rxAdjProbe, 1},
    {"_rxode2_rxAdjTlsDrive", (DL_FUNC) &_rxode2_rxAdjTlsDrive, 3},
    {"_rxode2_rxAdjSeedRegistered", (DL_FUNC) &_rxode2_rxAdjSeedRegistered, 0},
    {"_rxode2_rxAdjOpLay", (DL_FUNC) &_rxode2_rxAdjOpLay, 0},
    {"_rxode2_rxAdjEulerDrive", (DL_FUNC) &_rxode2_rxAdjEulerDrive, 2},
    {"_rxode2_rxAdjVjpSetModel", (DL_FUNC) &_rxode2_rxAdjVjpSetModel, 2},
    {"_rxode2_rxAdjVjpLeanSetModel", (DL_FUNC) &_rxode2_rxAdjVjpLeanSetModel, 2},
    {"_rxode2_rxAdjJacSetModel", (DL_FUNC) &_rxode2_rxAdjJacSetModel, 4},
    {"_rxode2_rxAdjJac2SetModel", (DL_FUNC) &_rxode2_rxAdjJac2SetModel, 3},
    {"_rxode2_rxAdjVjpPairXSetModel", (DL_FUNC) &_rxode2_rxAdjVjpPairXSetModel, 3},
    {"_rxode2_rxAdjVjpKernelSetR", (DL_FUNC) &_rxode2_rxAdjVjpKernelSetR, 3},
    {"_rxode2_rxAdjSeedKFixedSet", (DL_FUNC) &_rxode2_rxAdjSeedKFixedSet, 6},
    {"_rxode2_rxAdjSeedKFixedGet", (DL_FUNC) &_rxode2_rxAdjSeedKFixedGet, 0},
    {"_rxode2_rxAdjPairFixedSet", (DL_FUNC) &_rxode2_rxAdjPairFixedSet, 4},
    {"_rxode2_rxAdjLsCheckSet", (DL_FUNC) &_rxode2_rxAdjLsCheckSet, 2},
    {"_rxode2_rxAdjLsCheckStat", (DL_FUNC) &_rxode2_rxAdjLsCheckStat, 1},
    {"_rxode2_rxAdjBlkSet", (DL_FUNC) &_rxode2_rxAdjBlkSet, 2},
    {"_rxode2_rxAdjPairFixedGet", (DL_FUNC) &_rxode2_rxAdjPairFixedGet, 0},
    {"_rxode2_rxAdjOutHvpFixed", (DL_FUNC) &_rxode2_rxAdjOutHvpFixed, 3},
    {"_rxode2_rxAdjLayoutOf", (DL_FUNC) &_rxode2_rxAdjLayoutOf, 2},
    {"_rxode2_rxAdjAllBaseSet", (DL_FUNC) &_rxode2_rxAdjAllBaseSet, 1},
    {"_rxode2_rxAdjCompParseSet", (DL_FUNC) &_rxode2_rxAdjCompParseSet, 1},
    {"_rxode2_rxAdjScCtl", (DL_FUNC) &_rxode2_rxAdjScCtl, 2},
    {"_rxode2_rxAdjointTrajSweep", (DL_FUNC) &_rxode2_rxAdjointTrajSweep, 9},
    {"_rxode2_rxPriorBuildSpec", (DL_FUNC) &_rxode2_rxPriorBuildSpec, 1},
    {"_rxode2_rxPriorLogDensity", (DL_FUNC) &_rxode2_rxPriorLogDensity, 3},
    {"_rxode2_rxPriorOmegaToCholOmegaInvGrad", (DL_FUNC) &_rxode2_rxPriorOmegaToCholOmegaInvGrad, 2},
    {"_rxode2_rxExpandGrid_", (DL_FUNC) &_rxode2_rxExpandGrid_, 3},
    {"_rxode2_rxExpandSens_", (DL_FUNC) &_rxode2_rxExpandSens_, 2},
    {"_rxode2_rxExpandSens2_",(DL_FUNC) &_rxode2_rxExpandSens2_, 3},
    {"_rxode2_rxExpandSens3_",(DL_FUNC) &_rxode2_rxExpandSens3_, 4},
    {"_rxode2_rxOmegaVarCovDeriv_",(DL_FUNC) &_rxode2_rxOmegaVarCovDeriv_, 2},
    {"_rxode2_rxExpandFEta_", (DL_FUNC) &_rxode2_rxExpandFEta_, 4},
    {"_rxode2_rxRepR0_", (DL_FUNC) &_rxode2_rxRepR0_, 1},
    {"_rxode2_rxOptRep_", (DL_FUNC) &_rxode2_rxOptRep_, 2},
    {"_rxode2_rxSetSilentErr", (DL_FUNC) &_rxode2_rxSetSilentErr, 1},
    {"_rxode2_rxGetSilentErr", (DL_FUNC) &_rxode2_rxGetSilentErr, 0},
    {"_rxode2_rxIndLin_",(DL_FUNC) &_rxode2_rxIndLin_, 1},
    {"_rxode2_rxUnloadAll_", (DL_FUNC) &_rxode2_rxUnloadAll_, 0},
    {"_rxode2_rxLock", (DL_FUNC) &_rxode2_rxLock, 1},
    {"_rxode2_rxUnlock", (DL_FUNC) &_rxode2_rxUnlock, 1},
    {"_rxode2_rxAllowUnload", (DL_FUNC) &_rxode2_rxAllowUnload, 1},
    {"_rxParProgress", (DL_FUNC) &_rxParProgress, 1},
    {"_rxode2_rLKJ1", (DL_FUNC) &_rxode2_rLKJ1, 3},
    {"_rxode2_rLKJcv1", (DL_FUNC) &_rxode2_rLKJcv1, 2},
    {"_rxode2_rLKJcvLsd1", (DL_FUNC) &_rxode2_rLKJcvLsd1, 3},
    {"_rxode2_rcvC1", (DL_FUNC) &_rxode2_rcvC1, 5},
    {"_rxode2_rxRmvn_", (DL_FUNC) &_rxode2_rxRmvn_, 5},
    {"_rxode2_rxCholperm", (DL_FUNC) &_rxode2_rxCholperm, 4},
    {"_rxode2_rxGradpsi", (DL_FUNC) &_rxode2_rxGradpsi, 4},
    {"_rxode2_rxNleq", (DL_FUNC) &_rxode2_rxNleq, 3},
    {"_rxode2_rxMvnrnd", (DL_FUNC) &_rxode2_rxMvnrnd, 7},
    {"_rxode2_rxMvrandn_", (DL_FUNC) &_rxode2_rxMvrandn_, 10},
    {"_rxode2_rxSeedEng", (DL_FUNC) &_rxode2_rxSeedEng, 1},
    {"_rxode2_rxnorm_", (DL_FUNC) &_rxode2_rxnorm_, 4},
    {"_rxode2_rxpois_", (DL_FUNC) &_rxode2_rxpois_, 3},
    {"_rxode2_rxt__", (DL_FUNC) &_rxode2_rxt__, 3},
    {"_rxode2_rxunif_", (DL_FUNC) &_rxode2_rxunif_, 4},
    {"_rxode2_rxweibull_", (DL_FUNC) &_rxode2_rxweibull_, 4},
    {"_rxode2_rxlnorm_", (DL_FUNC) &_rxode2_rxlnorm_, 4},
    {"_rxode2_rxgeom_", (DL_FUNC) &_rxode2_rxgeom_, 3},
    {"_rxode2_rxbeta_", (DL_FUNC) &_rxode2_rxbeta_, 4},
    {"_rxode2_rxgamma_", (DL_FUNC) &_rxode2_rxgamma_, 4},
    {"_rxode2_rxf_", (DL_FUNC) &_rxode2_rxf_, 4},
    {"_rxode2_rxexp_", (DL_FUNC) &_rxode2_rxexp_, 3},
    {"_rxode2_rxchisq_", (DL_FUNC) &_rxode2_rxchisq_, 3},
    {"_rxode2_rxcauchy_", (DL_FUNC) &_rxode2_rxcauchy_, 4},
    {"_rxode2_rxbinom_", (DL_FUNC) &_rxode2_rxbinom_, 4},
    {"_rxode2_rxnbinomMu_", (DL_FUNC) &_rxode2_rxnbinomMu_, 4},
    {"_rxode2_rxnbinom_", (DL_FUNC) &_rxode2_rxnbinom_, 4},
    {"_rxode2_rxSolveDollarNames", (DL_FUNC) _rxode2_rxSolveDollarNames, 1},
    {"_rxode2_rxExpandNesting", (DL_FUNC) _rxode2_rxExpandNesting, 3},
    {"_rxode2_rxRmvn0", (DL_FUNC) _rxode2_rxRmvn0, 11},
    {"_vecDF", (DL_FUNC) _vecDF, 2},
    {"_cbindOme", (DL_FUNC) _cbindOme, 3},
    {"_rxode2_rxRmvnSEXP", (DL_FUNC) _rxode2_rxRmvnSEXP, 12},
    {"_rxode2_rxRmvtSEXP", (DL_FUNC) _rxode2_rxRmvtSEXP, 13},
    {"_rxode2_rxRmvtTilt_", (DL_FUNC) _rxode2_rxRmvtTilt_, 4},
    {"_rxode2_rxRmvtTeamDraw_", (DL_FUNC) _rxode2_rxRmvtTeamDraw_, 9},
    {"_rxode2_expandPars_", (DL_FUNC) _rxode2_expandPars_, 4},
    {"_rxode2_convertId_", (DL_FUNC) _rxode2_convertId_, 1},
    {"_rxode2_nestingInfo_", (DL_FUNC) _rxode2_nestingInfo_, 2},
    {"_phi", (DL_FUNC) _rxode2_phi, 1},
    {"_rxode2_expandTheta_", (DL_FUNC) _rxode2_expandTheta_, 6},
    {"_gammap", (DL_FUNC) _gammap, 2},
    {"_gammaq", (DL_FUNC) _gammaq, 2},
    {"_uppergamma", (DL_FUNC) _uppergamma, 2},
    {"_lowergamma", (DL_FUNC) _lowergamma, 2},
    {"_gammapDer", (DL_FUNC) _gammapDer, 2},
    {"_gammapInv", (DL_FUNC) _gammapInv, 2},
    {"_gammaqInv", (DL_FUNC) _gammaqInv, 2},
    {"_gammapInva", (DL_FUNC) _gammapInva, 2},
    {"_gammaqInva", (DL_FUNC) _gammaqInva, 2},
    {"_rxode2_phiU", (DL_FUNC) _rxode2_phiU, 1},
    {"_rxode2_gammapDera", (DL_FUNC) _rxode2_gammapDera, 2},
    {"_rxode2_ibeta", (DL_FUNC) _rxode2_ibeta, 3},
    {"_rxode2_ibetaDer", (DL_FUNC) _rxode2_ibetaDer, 3},
    {"_rxode2_ibetaInv", (DL_FUNC) _rxode2_ibetaInv, 3},
    {"_rxode2_ibetaDera", (DL_FUNC) _rxode2_ibetaDera, 3},
    {"_rxode2_ibetaDerb", (DL_FUNC) _rxode2_ibetaDerb, 3},
    {"_rxode2_studentTDen", (DL_FUNC) _rxode2_studentTDen, 2},
    {"_rxode2_studentTCdf", (DL_FUNC) _rxode2_studentTCdf, 2},
    {"_rxode2_studentTCdfDnu", (DL_FUNC) _rxode2_studentTCdfDnu, 2},
    {"_rxode2_studentTInv", (DL_FUNC) _rxode2_studentTInv, 2},
    {"_rxode2_exprelD", (DL_FUNC) _rxode2_exprelD, 2},
    {"_rxode2_etaBoxCox", (DL_FUNC) _rxode2_etaBoxCox, 2},
    {"_rxode2_etaJohnDraper", (DL_FUNC) _rxode2_etaJohnDraper, 2},
    {"_rxode2_etaYeoJohnson", (DL_FUNC) _rxode2_etaYeoJohnson, 2},
    {"_rxode2_absPowLog", (DL_FUNC) _rxode2_absPowLog, 3},
    {"_rxode2_etaHeavyTail", (DL_FUNC) _rxode2_etaHeavyTail, 2},
    {"_rxode2_etaLogit", (DL_FUNC) _rxode2_etaLogit, 3},
    {"_rxode2_etaSinhAsinh", (DL_FUNC) _rxode2_etaSinhAsinh, 3},
    {"_rxode2_etaTukeyGH", (DL_FUNC) _rxode2_etaTukeyGH, 3},
    {"_linCmtParse", (DL_FUNC) _linCmtParse, 3},
    {"_rxode2_linCmtGen", (DL_FUNC) _rxode2_linCmtGen, 4},
    {"_rxode2_rpp_", (DL_FUNC) _rxode2_rpp_, 7},
    {"_rxode2_rxLinCmtSensDebug_", (DL_FUNC) &_rxode2_rxLinCmtSensDebug_, 0},
    {"_rxode2_rxSolve_", (DL_FUNC) _rxode2_rxSolve_, 8},
    {"getRxThreads_R", (DL_FUNC) getRxThreads_R, 1},
    {"setRxthreads", (DL_FUNC) setRxthreads, 3},
    {"_rxHasOpenMp", (DL_FUNC) _rxHasOpenMp, 0},
    {"_rxode2_isNullZero", (DL_FUNC) _rxode2_isNullZero, 1},
    {"_rxode2_invWR1d", (DL_FUNC) _rxode2_invWR1d, 3},
    {"_rxode2_rxSimThetaOmega", (DL_FUNC) _rxode2_rxSimThetaOmega, 28},
    {"_rxSetSeed", (DL_FUNC) _rxode2_rxSetSeed, 1},
    {"_rxode2_rxordSelect", (DL_FUNC) _rxode2_rxordSelect, 2},
    {"_rxode2_rxTteSetup", (DL_FUNC) _rxode2_rxTteSetup, 1},
    {"_rxode2_rxErf", (DL_FUNC) &_rxode2_rxErf, 1},
    {"_rxode2_rxMemoryComponents_", (DL_FUNC) &_rxode2_rxMemoryComponents_, 25},
    {"_rxode2_rxMemoryGpuComponents_", (DL_FUNC) &_rxode2_rxMemoryGpuComponents_, 4},
    {"_rxode2_rxMemoryAdjointComponents_", (DL_FUNC) &_rxode2_rxMemoryAdjointComponents_, 6},
    {"_rxode2_rxMemoryAdjCompanion_", (DL_FUNC) &_rxode2_rxMemoryAdjCompanion_, 2},
    {"_rxode2_rxMemorySplineCovComponents_", (DL_FUNC) &_rxode2_rxMemorySplineCovComponents_, 2},
    {"_rxode2_rxMemoryRos4Components_", (DL_FUNC) &_rxode2_rxMemoryRos4Components_, 2},
    {"_rxode2_rxMemorySensBlkComponents_", (DL_FUNC) &_rxode2_rxMemorySensBlkComponents_, 3},
    {"_rxode2_rxMemorySubjConstComponents_", (DL_FUNC) &_rxode2_rxMemorySubjConstComponents_, 3},
    {"_rxode2_rxCovCacheOn_", (DL_FUNC) &_rxode2_rxCovCacheOn_, 1},
    {"_rxode2_rxMemoryDrawTapeComponents_", (DL_FUNC) &_rxode2_rxMemoryDrawTapeComponents_, 3},
    {"_rxode2_rxMemoryJointDrawComponents_", (DL_FUNC) &_rxode2_rxMemoryJointDrawComponents_, 2},
    {"_rxode2_rxMemoryCrossComponents_", (DL_FUNC) &_rxode2_rxMemoryCrossComponents_, 3},
    {"_rxode2_rxMemoryTteComponents_", (DL_FUNC) &_rxode2_rxMemoryTteComponents_, 3},
    {"_rxode2_rxMemoryLhsStoreComponents_", (DL_FUNC) &_rxode2_rxMemoryLhsStoreComponents_, 3},
    {"_rxode2_rxMemoryLagStateComponents_", (DL_FUNC) &_rxode2_rxMemoryLagStateComponents_, 3},
    {"_rxode2_rxAdjWorkStats_", (DL_FUNC) &_rxode2_rxAdjWorkStats_, 0},
    {"_rxode2_rxRamBytes_", (DL_FUNC) &_rxode2_rxRamBytes_, 0},
    {"_rxode2_rxSaveState_", (DL_FUNC) _rxode2_rxSaveState_, 0},
    {"_rxode2_rxIsSerializeFile_", (DL_FUNC) _rxode2_rxIsSerializeFile_, 1},
    {"_rxode2_rxRestoreState_", (DL_FUNC) _rxode2_rxRestoreState_, 1},
    {"_rxode2_rxSolveFromRaw_", (DL_FUNC) _rxode2_rxSolveFromRaw_, 9},
    {"_rxode2_rxSolveSetCurObj_", (DL_FUNC) &_rxode2_rxSolveSetCurObj_, 1},
    {"_rxode2_atolRtolFactor_", (DL_FUNC) &_rxode2_atolRtolFactor_, 1},
    {"_rxode2_setCvodeLinearSolver", (DL_FUNC) &_rxode2_setCvodeLinearSolver, 1},
    {"_rxode2_setRxBand", (DL_FUNC) &_rxode2_setRxBand, 3},
    {"_rxode2_rxSetModelBand", (DL_FUNC) &_rxode2_rxSetModelBand, 4},
    {"_rxode2_rxBandModelDropLib", (DL_FUNC) &_rxode2_rxBandModelDropLib, 1},
    {"_rxode2_rxApiErrTest_", (DL_FUNC) &_rxode2_rxApiErrTest_, 1},
    {"_rxTestParFail", (DL_FUNC) &_rxTestParFail, 1},
    {"_rxTestSolveErrHook", (DL_FUNC) &_rxTestSolveErrHook, 1},
    {"_rxode2_sortIdsWanted_", (DL_FUNC) &_rxode2_sortIdsWanted_, 3},
    {"_rxode2_rxGpuClAvailable", (DL_FUNC) &_rxode2_rxGpuClAvailable, 0},
    {"_rxode2_rxGpuClDeviceMem", (DL_FUNC) &_rxode2_rxGpuClDeviceMem, 1},
    {"_rxode2_rxGpuClNew", (DL_FUNC) &_rxode2_rxGpuClNew, 8},
    {"_rxode2_rxGpuClRound", (DL_FUNC) &_rxode2_rxGpuClRound, 10},
    {"_rxode2_rxGpuClFree", (DL_FUNC) &_rxode2_rxGpuClFree, 1},
    {"_rxode2_rxGpuSolveSet", (DL_FUNC) &_rxode2_rxGpuSolveSet, 8},
    {"_rxode2_rxGpuSolveStats", (DL_FUNC) &_rxode2_rxGpuSolveStats, 1},
    {"_rxode2_rxDydtForceN", (DL_FUNC) &_rxode2_rxDydtForceN, 0},
    {NULL, NULL, 0}
  };
  // C callable to assign environments.
  // compiled models bind these names; the forwarders call rxode2lincmt
  R_RegisterCCallable("rxode2", "linCmtA", (DL_FUNC) &rxode2LinCmtAFwd);
  R_RegisterCCallable("rxode2", "linCmtB", (DL_FUNC) &rxode2LinCmtBFwd);
  R_RegisterCCallable("rxode2", "rxLcInlinePtr", (DL_FUNC) &rxLcInlinePtr);
  R_RegisterCCallable("rxode2", "rxode2EventSensLoad", (DL_FUNC) &rxode2EventSensLoad);
  R_RegisterCCallable("rxode2", "rxode2EventSensThreadShape", (DL_FUNC) &rxode2EventSensThreadShape);
  R_RegisterCCallable("rxode2", "rxode2EventSensSetActive", (DL_FUNC) &rxode2EventSensSetActive);
  R_RegisterCCallable("rxode2", "_rxode2_rxRmvnSEXP",
                      (DL_FUNC) &_rxode2_rxRmvnSEXP);
  R_RegisterCCallable("rxode2", "_rxode2_evalUdf", (DL_FUNC) &_rxode2_evalUdf);
  R_RegisterCCallable("rxode2", "_rxode2_rxQr", (DL_FUNC) &_rxode2_rxQr);

  R_RegisterCCallable("rxode2", "_rxode2_rxModelVars_", (DL_FUNC) &_rxode2_rxModelVars_);
  R_RegisterCCallable("rxode2", "getSilentErr", (DL_FUNC) &getSilentErr);
  R_RegisterCCallable("rxode2", "setSilentErr", (DL_FUNC) &setSilentErr);
  R_RegisterCCallable("rxode2", "rxSolveWarnPush", (DL_FUNC) &rxSolveWarnPush);
  R_RegisterCCallable("rxode2", "rxSolveWarnFlush", (DL_FUNC) &rxSolveWarnFlush);
  R_RegisterCCallable("rxode2", "rxSolveWarnReset", (DL_FUNC) &rxSolveWarnReset);
  R_RegisterCCallable("rxode2", "rxSetIdLvlFactors", (DL_FUNC) &rxSetIdLvlFactors);
  R_RegisterCCallable("rxode2", "logit", (DL_FUNC) &logit);
  R_RegisterCCallable("rxode2", "expit", (DL_FUNC) &expit);

  R_RegisterCCallable("rxode2", "probit", (DL_FUNC) &probit);
  R_RegisterCCallable("rxode2", "probitInv", (DL_FUNC) &probitInv);

  R_RegisterCCallable("rxode2", "ReLU", (DL_FUNC) &ReLU);
  R_RegisterCCallable("rxode2", "dReLU", (DL_FUNC) &dReLU);
  R_RegisterCCallable("rxode2", "GELU", (DL_FUNC) &GELU);
  R_RegisterCCallable("rxode2", "dGELU", (DL_FUNC) &dGELU);
  R_RegisterCCallable("rxode2", "d2GELU", (DL_FUNC) &d2GELU);
  R_RegisterCCallable("rxode2", "d3GELU", (DL_FUNC) &d3GELU);
  R_RegisterCCallable("rxode2", "d4GELU", (DL_FUNC) &d4GELU);
  R_RegisterCCallable("rxode2", "ELU", (DL_FUNC) &ELU);
  R_RegisterCCallable("rxode2", "dELU", (DL_FUNC) &dELU);
  R_RegisterCCallable("rxode2", "d2ELU", (DL_FUNC) &d2ELU);
  R_RegisterCCallable("rxode2", "d2aELU", (DL_FUNC) &d2aELU);
  R_RegisterCCallable("rxode2", "dELUa", (DL_FUNC) &dELUa);
  R_RegisterCCallable("rxode2", "d2ELUa", (DL_FUNC) &d2ELUa);
  R_RegisterCCallable("rxode2", "softplus", (DL_FUNC) &softplus);
  R_RegisterCCallable("rxode2", "dsoftplus", (DL_FUNC) &dsoftplus);
  R_RegisterCCallable("rxode2", "d2softplus", (DL_FUNC) &d2softplus);
  R_RegisterCCallable("rxode2", "d3softplus", (DL_FUNC) &d3softplus);
  R_RegisterCCallable("rxode2", "d4softplus", (DL_FUNC) &d4softplus);
  R_RegisterCCallable("rxode2", "SELU", (DL_FUNC) &SELU);
  R_RegisterCCallable("rxode2", "dSELU", (DL_FUNC) &dSELU);
  R_RegisterCCallable("rxode2", "lReLU", (DL_FUNC) &lReLU);
  R_RegisterCCallable("rxode2", "dlReLU", (DL_FUNC) &dlReLU);
  R_RegisterCCallable("rxode2", "PReLU", (DL_FUNC) &PReLU);
  R_RegisterCCallable("rxode2", "dPReLU", (DL_FUNC) &dPReLU);
  R_RegisterCCallable("rxode2", "dPReLUa", (DL_FUNC) &dPReLUa);
  R_RegisterCCallable("rxode2", "dPReLUa1", (DL_FUNC) &dPReLUa1);
  R_RegisterCCallable("rxode2", "Swish", (DL_FUNC) &Swish);
  R_RegisterCCallable("rxode2", "dSwish", (DL_FUNC) &dSwish);
  R_RegisterCCallable("rxode2", "powerDi", (DL_FUNC) &powerDi);
  R_RegisterCCallable("rxode2", "powerD", (DL_FUNC) &powerD);
  R_RegisterCCallable("rxode2", "powerDD", (DL_FUNC) &powerDD);
  R_RegisterCCallable("rxode2", "powerDDD", (DL_FUNC) &powerDDD);
  R_RegisterCCallable("rxode2", "powerL", (DL_FUNC) &powerL);
  R_RegisterCCallable("rxode2", "powerDL", (DL_FUNC) &powerDL);
  R_RegisterCCallable("rxode2", "par_progress", (DL_FUNC) &par_progress);
  R_RegisterCCallable("rxode2", "isRstudio", (DL_FUNC) &isRstudio);
  R_RegisterCCallable("rxode2", "ind_solve", (DL_FUNC) &ind_solve);
  R_RegisterCCallable("rxode2", "ind_solve_peer", (DL_FUNC) &ind_solve_peer);
  R_RegisterCCallable("rxode2", "par_solve", (DL_FUNC) &par_solve);
  R_RegisterCCallable("rxode2", "_update_par_ptr", (DL_FUNC) &_update_par_ptr);
  R_RegisterCCallable("rxode2", "_update_par_ptr_rd", (DL_FUNC) &_update_par_ptr_rd);
  R_RegisterCCallable("rxode2", "_rxPkTime", (DL_FUNC) &_rxPkTime);
  R_RegisterCCallable("rxode2", "_rxDoseTime", (DL_FUNC) &_rxDoseTime);
  R_RegisterCCallable("rxode2", "_rxLagTime", (DL_FUNC) &_rxLagTime);
  R_RegisterCCallable("rxode2", "rxCallDydtForce", (DL_FUNC) &rxCallDydtForce);
  R_RegisterCCallable("rxode2", "rxDydtForceNPtr", (DL_FUNC) &rxDydtForceNPtr);
  R_RegisterCCallable("rxode2", "_getParCov", (DL_FUNC) &_getParCov);
  R_RegisterCCallable("rxode2", "_rxCovSlopeP", (DL_FUNC) &_rxCovSlopeP);
  R_RegisterCCallable("rxode2", "_rxUpdateAtLag", (DL_FUNC) &_rxUpdateAtLag);
  R_RegisterCCallable("rxode2", "_rxEsFAtRec", (DL_FUNC) &_rxEsFAtRec);
  R_RegisterCCallable("rxode2","rxRmModelLib", (DL_FUNC) &rxRmModelLib);
  R_RegisterCCallable("rxode2","rxGetModelLib", (DL_FUNC) &rxGetModelLib);

  R_RegisterCCallable("rxode2","rxode2_ode_free", (DL_FUNC) &rxode2_ode_free);

  //Functions
      R_RegisterCCallable("rxode2","rxode2_sum",                (DL_FUNC) &rxode2_sum);
  R_RegisterCCallable("rxode2","rxode2_prod",               (DL_FUNC) &rxode2_prod);

  R_RegisterCCallable("rxode2","rxode2_assign_fn_pointers", (DL_FUNC) &rxode2_assign_fn_pointers);
  R_RegisterCCallable("rxode2","_rxode2_assignFuns2", (DL_FUNC) &_rxode2_assignFuns2);

  R_RegisterCCallable("rxode2","_rxode2_rxAssignPtr",       (DL_FUNC) _rxode2_rxAssignPtr);
  R_RegisterCCallable("rxode2", "rxIsCurrentC", (DL_FUNC) rxIsCurrentC);
  R_RegisterCCallable("rxode2","rxode2_current_fn_pointer_id", (DL_FUNC) &rxode2_current_fn_pointer_id);
  R_RegisterCCallable("rxode2","getRxSolve_", (DL_FUNC) &getRxSolve_);

  R_RegisterCCallable("rxode2", "gammap", (DL_FUNC) &gamma_p);
  R_RegisterCCallable("rxode2", "gammaq", (DL_FUNC) &gamma_q);
  R_RegisterCCallable("rxode2", "lowergamma", (DL_FUNC) &tgamma_lower);
  R_RegisterCCallable("rxode2", "uppergamma", (DL_FUNC) &tgamma_upper);
  R_RegisterCCallable("rxode2", "gammapDer", (DL_FUNC) &gamma_p_derivative);
  R_RegisterCCallable("rxode2", "gammapInv", (DL_FUNC) &gamma_p_inv);
  R_RegisterCCallable("rxode2", "gammapInva", (DL_FUNC) &gamma_p_inva);
  R_RegisterCCallable("rxode2", "gammaqInv", (DL_FUNC) &gamma_q_inv);
  R_RegisterCCallable("rxode2", "gammaqInva", (DL_FUNC) &gamma_q_inva);
  R_RegisterCCallable("rxode2", "compareFactorVal", (DL_FUNC) &compareFactorVal);
  R_RegisterCCallable("rxode2", "compareFactorInt", (DL_FUNC) &compareFactorInt);
  R_RegisterCCallable("rxode2", "handleTlast", (DL_FUNC) &handleTlast);
  R_RegisterCCallable("rxode2", "phi", (DL_FUNC) &phi);
  R_RegisterCCallable("rxode2", "phiU", (DL_FUNC) &phiU);
  R_RegisterCCallable("rxode2", "gammapDera", (DL_FUNC) &gammapDera);
  R_RegisterCCallable("rxode2", "ibeta", (DL_FUNC) &ibeta_);
  R_RegisterCCallable("rxode2", "ibetaDer", (DL_FUNC) &ibetaDer);
  R_RegisterCCallable("rxode2", "ibetaInv", (DL_FUNC) &ibetaInv);
  R_RegisterCCallable("rxode2", "ibetaDera", (DL_FUNC) &ibetaDera);
  R_RegisterCCallable("rxode2", "ibetaDerb", (DL_FUNC) &ibetaDerb);
  R_RegisterCCallable("rxode2", "studentTDen", (DL_FUNC) &studentTDen);
  R_RegisterCCallable("rxode2", "studentTCdf", (DL_FUNC) &studentTCdf);
  R_RegisterCCallable("rxode2", "studentTCdfDnu", (DL_FUNC) &studentTCdfDnu);
  R_RegisterCCallable("rxode2", "studentTInv", (DL_FUNC) &studentTInv);
  R_RegisterCCallable("rxode2", "exprelD", (DL_FUNC) &exprelD);
  R_RegisterCCallable("rxode2", "etaBoxCox", (DL_FUNC) &etaBoxCox);
  R_RegisterCCallable("rxode2", "etaJohnDraper", (DL_FUNC) &etaJohnDraper);
  R_RegisterCCallable("rxode2", "etaYeoJohnson", (DL_FUNC) &etaYeoJohnson);
  R_RegisterCCallable("rxode2", "absPowLog", (DL_FUNC) &absPowLog);
  R_RegisterCCallable("rxode2", "etaHeavyTail", (DL_FUNC) &etaHeavyTail);
  R_RegisterCCallable("rxode2", "etaLogit", (DL_FUNC) &etaLogit);
  R_RegisterCCallable("rxode2", "etaSinhAsinh", (DL_FUNC) &etaSinhAsinh);
  R_RegisterCCallable("rxode2", "etaTukeyGH", (DL_FUNC) &etaTukeyGH);
  R_RegisterCCallable("rxode2", "_setThreadInd", (DL_FUNC) &_setThreadInd);
  R_RegisterCCallable("rxode2", "_rxPushDose",   (DL_FUNC) &_rxPushDose);
  R_RegisterCCallable("rxode2", "_rxTte",        (DL_FUNC) &_rxTte);
  R_RegisterCCallable("rxode2", "_rxTmv",        (DL_FUNC) &_rxTmv);
  R_RegisterCCallable("rxode2", "_riTmv",        (DL_FUNC) &_riTmv);
  R_RegisterCCallable("rxode2", "_rxCross",      (DL_FUNC) &_rxCross);
  R_RegisterCCallable("rxode2", "_rxCrossRegister", (DL_FUNC) &_rxCrossRegister);

  R_RegisterCCallable("rxode2", "ribeta", (DL_FUNC) &ribeta);
  R_RegisterCCallable("rxode2", "ribinom", (DL_FUNC) &ribinom);
  R_RegisterCCallable("rxode2", "ricauchy", (DL_FUNC) &ricauchy);
  R_RegisterCCallable("rxode2", "richisq", (DL_FUNC) &richisq);
  R_RegisterCCallable("rxode2", "riexp", (DL_FUNC) &riexp);
  R_RegisterCCallable("rxode2", "rif", (DL_FUNC) &rif);
  R_RegisterCCallable("rxode2", "rigamma", (DL_FUNC) &rigamma);
  R_RegisterCCallable("rxode2", "rigeom", (DL_FUNC) &rigeom);
  R_RegisterCCallable("rxode2", "rinbinom", (DL_FUNC) &rinbinom);
  R_RegisterCCallable("rxode2", "rinbinomMu", (DL_FUNC) &rinbinomMu);
  R_RegisterCCallable("rxode2", "rinorm", (DL_FUNC) &rinorm);
  R_RegisterCCallable("rxode2", "ripois", (DL_FUNC) &ripois);
  R_RegisterCCallable("rxode2", "rit_", (DL_FUNC) &rit_);
  R_RegisterCCallable("rxode2", "riunif", (DL_FUNC) &riunif);
  R_RegisterCCallable("rxode2", "riweibull", (DL_FUNC) &riweibull);
  R_RegisterCCallable("rxode2", "rxbeta", (DL_FUNC) &rxbeta);
  R_RegisterCCallable("rxode2", "rxbinom", (DL_FUNC) &rxbinom);
  R_RegisterCCallable("rxode2", "rxcauchy", (DL_FUNC) &rxcauchy);
  R_RegisterCCallable("rxode2", "rxchisq", (DL_FUNC) &rxchisq);
  R_RegisterCCallable("rxode2", "rxexp", (DL_FUNC) &rxexp);
  R_RegisterCCallable("rxode2", "rxf", (DL_FUNC) &rxf);
  R_RegisterCCallable("rxode2", "rxgamma", (DL_FUNC) &rxgamma);
  R_RegisterCCallable("rxode2", "rxgeom", (DL_FUNC) &rxgeom);
  R_RegisterCCallable("rxode2", "rxnbinom", (DL_FUNC) &rxnbinom);
  R_RegisterCCallable("rxode2", "rxnbinomMu", (DL_FUNC) &rxnbinomMu);
  R_RegisterCCallable("rxode2", "rxnorm", (DL_FUNC) &rxnorm);
  R_RegisterCCallable("rxode2", "rxpois", (DL_FUNC) &rxpois);
  R_RegisterCCallable("rxode2", "rxt_", (DL_FUNC) &rxt_);
  R_RegisterCCallable("rxode2", "rxunif", (DL_FUNC) &rxunif);
  R_RegisterCCallable("rxode2", "rxweibull", (DL_FUNC) &rxweibull);
  R_RegisterCCallable("rxode2", "rxlnorm", (DL_FUNC) &rxlnorm);
  R_RegisterCCallable("rxode2", "simeps", (DL_FUNC) &simeps);
  R_RegisterCCallable("rxode2", "simeta", (DL_FUNC) &simeta);
  R_RegisterCCallable("rxode2", "simepsI", (DL_FUNC) &simepsI);
  R_RegisterCCallable("rxode2", "simetaI", (DL_FUNC) &simetaI);
  R_RegisterCCallable("rxode2", "getIndTolFactor", (DL_FUNC) &getIndTolFactor);
  R_RegisterCCallable("rxode2", "setIndTolFactor", (DL_FUNC) &setIndTolFactor);
  R_RegisterCCallable("rxode2", "getIndNeqOverride", (DL_FUNC) &getIndNeqOverride);
  R_RegisterCCallable("rxode2", "setIndNeqOverride", (DL_FUNC) &setIndNeqOverride);
  // kernel-backed adjoint companions (.rxAdjointKernelTrans())
  R_RegisterCCallable("rxode2", "rxode2AdjKernDydt0", (DL_FUNC) &rxode2AdjKernDydt0);
  R_RegisterCCallable("rxode2", "rxode2AdjKernDydt1", (DL_FUNC) &rxode2AdjKernDydt1);
  R_RegisterCCallable("rxode2", "rxode2AdjKernNoop", (DL_FUNC) &rxode2AdjKernNoop);
  // log likelihoods used in calculations
  static const R_CMethodDef cMethods[] = {
    {"rxode2_sum",               (DL_FUNC) &rxode2_sum, 2, rxode2_Sum_t},
    {"rxode2_prod",              (DL_FUNC) &rxode2_prod, 2, rxode2_Sum_t},
    {NULL, NULL, 0, NULL}
  };

  R_registerRoutines(info, cMethods, callMethods, NULL, NULL);
  R_useDynamicSymbols(info, FALSE);
  rxOptionsIni();
  rxode2_init_altrep_class(info);
  initRxThreads();
  avoid_openmp_hang_within_fork();
  nullGlobals();
  _rxode2_RcppExport_registerCCallable();
  /* rxOptionsIniFocei(); */
}
void parseFree(int last);
void rxOptionsFree(void);
void gFree(void);
void rxFreeLast(void);
void rxode2AdjTlsFreeAll(void);
void rxGpuSolveFreeAll(void);
void rxTlsUnloadC(void);
void R_unload_rxode2(DllInfo *info){
  rxTlsUnloadC();
  rxode2AdjTlsFreeAll();
  gFree();
  rxGpuSolveFreeAll();
  rxOptionsFree();
  rxOptionsIni();
  parseFree(1);
  rxFreeLast();
}
