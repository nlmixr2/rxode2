// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
// [[Rcpp::interfaces(r,cpp)]]
//#undef NDEBUG
#define STRICT_R_HEADER
#define NCMT 100
// NONMEM 7.1 has a max of 50 obesrrvations/individual
#define MAXIDS 500
#define NALL 500
#define NDOSES 50
//#define rxSolveT 1
// NONMEM nTHETA=20
// NONMEM nETA=30
// NONMEM nSIGMA=10
#define NPARS 60
#include <RcppArmadillo.h>
#include "nearPD.h"
#include "invChol.h"
#include <Rmath.h>
#include <thread>
#include <string>
#include <vector>
#include <set>
#include <unordered_set>
#include <mutex>
#include <map>
#include <algorithm>  // std::stable_sort in sortIds()
#include <numeric>    // std::iota in sortIds()
#include <cstring>   // std::memcpy in the returnType="matrix" fill
#include <sys/stat.h>
#include <unistd.h>
#include <stdio.h>
#include <climits>
#include "checkmate.h"
#include <stdint.h>    // for uint64_t rather than unsigned long long
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseVer.h"
#include "../inst/include/rxode2random_fillVec.h"
#include "rxomp.h"
#include "rxode2lincmtLink.h"
#include "rxDrawTape.h"
#include "rxStepRec.h"
#include "rxMemAvail.h"
#include "solveWarn.h"
#include "solveDiag.h"
#include "strncmp.h"
#include "rxode2_altrep.h"
#include "rxode2_df.h"
#include "rxProtect.h"
#include "rxLsodaLay.h"
#include "tte.h"
#include "../inst/include/rxMemoryCalc.h"
#include "../inst/include/rxPresent.h"
#include "rxSbufFormat.h"
#define _(String) (String)
#define rxModelVars(a) rxModelVars_(a)
#define min2( a , b )  ( (a) < (b) ? (a) : (b) )
#define max2( a , b )  ( (a) > (b) ? (a) : (b) )
void resetSolveLinB();
using namespace Rcpp;
using namespace arma;

extern "C" void seedEng(int ncores);
extern "C" void ensureLsodaCtxPool(int nCores);
extern "C" void ensureIndLinExpCache(int nCores);
extern "C" int rxTteN(void);
extern "C" void rxCrossSetN(int n);
extern "C" void rxCrossSetCopies(SEXP state);
extern "C" void rxCrossAlloc(int nSize);
extern "C" int rxCrossN(void);
extern "C" void rxTteSsAtol(double *ssAtol, int neq);

// rxSolve(ssCmt=): 1 for each state the steady-state advance leaves out; empty
// when it advances them all.  handleSS() keeps these states at their value
// before the dose and their ssAtol is Inf, so they never fail the
// convergence test.
static std::vector<int> _rxSsHold;

extern "C" void rxTteDataNewSolve(void);
extern "C" void ensureRworkPool(int nCores, int lrw, int liw);

#include "cbindThetaOmega.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h" // defines updateRate/updateDur forward-declared in handleEvid.h
#include "rxThreadData.h"

#include "threadSafeConstants.h"
#include "linCmtSensType.h"
//#include "seed.h"

SEXP rxSaveState_();         // defined in rxSerialize.cpp
SEXP rxRestoreStateRaw(SEXP rawSexp);    // defined in rxSerialize.cpp
void rxLinCmtScaleWarn(void);            // the restore's deferred warning
bool rxIsSerializeFile_(SEXP pathSexp);   // defined in rxSerialize.cpp
#include "rxPrintfFormat.h"
extern "C" void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);
extern "C" int getRxThreads(const int64_t n, const bool throttle);
extern "C" double *global_InfusionRate(unsigned int mx);
extern "C" void rxOptionsFree();
extern "C" void rxOptionsIni();
extern "C" void rxOptionsIniEnsure(int mx, int cores);
extern "C" void rxClearFuns();
extern "C" void rxJacSrcSet(SEXP trans);
bool rxIsLoaded(RObject obj);
extern "C" void rxFreeLast();
extern "C" rx_solving_options_ind *rxIndsGlobal(int *n);
extern "C" void rxode2_assign_fn_pointers(SEXP);
extern "C" int getThrottle();
// Raises an index error an accessor recorded from inside a parallel region,
// where Rf_error() could not run (rx2api.c).  Declared here rather than by
// including rx2api.h: that header declares rxSetSilentErr() void while this
// file defines it bool, so pulling it in breaks on an unrelated pre-existing
// mismatch.
extern "C" void rxApiErrRaise(void);
extern "C" int getRxThreads(const int64_t n, const bool throttle);
extern "C" void rxode2_assign_fn_pointers_(const char *mv);
extern "C" void setSilentErr(int silent);
extern "C" SEXP _rxode2_assignUdf(SEXP in);
extern "C" SEXP _rxode2_udfEnvSet(SEXP udf);
extern "C" SEXP _rxode2_udfReset();
extern "C" SEXP _rxode2_rxC(SEXP in);
extern "C" double rxunifmix(rx_solving_options_ind* ind);

#include "../inst/include/rxode2_as.h"

SEXP qassertS(SEXP in, const char *test, const char *what);

// nPastEvid is kept out of rx_solving_options to avoid breaking the
// assignFuns2 ABI (which passes rx_solving_options by value).
int nPastEvid_global = 0;
// set when an iterated steady state stops at maxSS without converging (#1749)
int ssNotConv_global = 0;
// subjects liblsodaadj solved with dop853s (unstable recorded Adams steps)
int lsAdjFallback_global = 0;
// subjects whose liblsodaadj reversal failed its a-posteriori check (handed to the forward gradient)
int lsAdjFlag_global = 0;
// subjects whose liblsodaadj reversal needed the check and none was supplied (not verified, returned as NA)
int lsAdjUnver_global = 0;

// The model rxSolve_() locked; released once, by rxSolve_finalize() or
// rxSolveFree()
RObject rxSolveFreeObj=R_NilValue;
LogicalVector rxSolveFree();
extern "C" void rxRestoreFreeOwned(void);
RObject rxUnlock(RObject obj);
RObject rxLock(RObject obj);
static void rxSolveUnlockObj() {
  if (!rxIsNull(rxSolveFreeObj)) {
    rxUnlock(rxSolveFreeObj);
    rxSolveFreeObj = R_NilValue;
  }
}
static void rxSolveLockObj(RObject obj) {
  rxSolveUnlockObj();
  rxLock(obj);
  rxSolveFreeObj = obj;
}
extern "C" int rxSplineCovSetup(rx_solve *rx, int nSub);
extern "C" void rxSplineCovFree(void);
List etTrans(List inData, const RObject &obj, bool addCmt,
             bool dropUnits, bool allTimeVar,
             bool keepDosingOnly, Nullable<LogicalVector> combineDvid,
             CharacterVector keep,
             bool addlKeepsCov,
             bool addlDropSs,
             bool ssAtDoseTime,
             Nullable<List> iCovIn = R_NilValue,
             std::string tieOrder = "evid",
             bool resetCancelsPending = true,
             bool checkModeledRateDur = true,
             bool addlDropPastObs = false);
// rxControl(tieOrder=); a control list built before that slot existed gets
// the historical evid order
std::string rxControlTieOrder(const List &control) {
  if (Rf_length(control) <= Rxc_tieOrder) return "evid";
  return as<std::string>(control[Rxc_tieOrder]);
}
// rxControl(resetCancelsPending=); an older control list gets NONMEM's
// behavior, the default
bool rxControlResetCancelsPending(const List &control) {
  if (Rf_length(control) <= Rxc_resetCancelsPending) return true;
  return asBool(control[Rxc_resetCancelsPending], "resetCancelsPending");
}
// rxControl(checkModeledRateDur=); on unless an rxControl() says otherwise
bool rxControlCheckModeledRateDur(const List &control) {
  if (Rf_length(control) <= Rxc_checkModeledRateDur) return true;
  return asBool(control[Rxc_checkModeledRateDur], "checkModeledRateDur");
}
// rxControl(addlDropPastObs=), on only when the output has no dose rows
// (addDosing FALSE or NULL) and no covariate is resampled from another
// subject's records; an older control list keeps every repeat
bool rxControlAddlDropPastObs(const List &control) {
  if (Rf_length(control) <= Rxc_addlDropPastObs) return false;
  if (!asBool(control[Rxc_addlDropPastObs], "addlDropPastObs")) return false;
  SEXP rs = control[Rxc_resample];
  if (!Rf_isNull(rs) &&
      !(TYPEOF(rs) == LGLSXP && Rf_length(rs) == 1 && LOGICAL(rs)[0] == FALSE)) {
    return false;
  }
  SEXP ad = control[Rxc_addDosing];
  if (Rf_isNull(ad)) return true;
  return Rf_length(ad) == 1 && LOGICAL(ad)[0] == FALSE;
}
// 1 when tied records keep their translated order while solving
int tieOrderData_global = 0;
// 1 when a reset cancels the lagged doses of the records before it (the
// model has an alag())
extern "C" int resetCancelsPending_global = 1;
// rxControl(ssMethod=): 0 plain iteration, 1 Anderson acceleration; a
// control list built before that slot existed iterates (#1762)
int ssMethod_global = 0;

RObject et_(List input, List et__);

extern "C" SEXP _rxode2_setEvCur(SEXP x1);

extern "C" SEXP _rxode2_cvPost_(SEXP nuS, SEXP omega, SEXP n, SEXP omegaIsChol, SEXP returnChol,
                                SEXP type, SEXP diagXformType);

RObject rxUnlock(RObject obj);
RObject rxLock(RObject obj);

static int rxode2AdjLayout0(SEXP mv, int method, int *lay, int *why);
static void rxAdjCountStates(SEXP mv, int &nBase, int &nSens, int &nLin);
static int rxAdjSecondaryRefuse(SEXP mv, int stiff2, int rc, int *why);
static bool rxAdjHasSlots(SEXP mv);
static int rxAdjNoExpansion(int method, int nSens, int nBase, int *why);
bool rxAdjSeedActive(void);   // a seed callback is registered (adjSeed.h, defined in rk4s.cpp)
// the methods whose seeded engine reverses an expansion without output slots
// (a seeded solve on every discrete method but the Adams-Bashforth one)
static inline bool rxAdjEngineSlotless(int method) {
  return method >= 200 && method != 208 && rxAdjSeedActive();
}
// .rxAdjointSeeded(allBase = TRUE): a plain model (its sensitivity states included) solved by liblsodaadj with every
// state a recorded base state, the layout a caller of rxode2AdjLayoutSwap gives from C
static bool _rxAdjAllBase = false;
extern "C" SEXP _rxode2_rxAdjAllBaseSet(SEXP on) { _rxAdjAllBase = Rf_asLogical(on) == TRUE; return R_NilValue; }
// the methods whose solve derives the adjoint layout from the model names: the discrete-adjoint methods
static inline bool rxAdjLayoutMethod(int method) {
  static const int codes[] = {206, 239, 240, 241, 210, 200, 207, 265, 227, 228, 229, 205, 213, 236, 233, 234, 238, 235, 231, 232, 237, 243, 225, 221, 202, 226, 230, 208, 282, 300, 301, 302, 304, 267, 268, 270, 271, 272, 273, 274, 275, 276, 277, 279, 280, 281, 283, 284, 285, 286, 287, 288, 289, 290, 291, 292, 293, 295, 296, 297, 298};
  for (int c : codes) if (c == method) return true;
  return false;
}

int rxcEvid  = -1;
int rxcTime  = -1;
int rxcAmt   = -1;
int rxcId    = -1;
int rxcDv    = -1;
int rxcLimit = -1;
int rxcCens  = -1;
int rxcLen   = -1;
int rxcIi    = -1;
bool resetCache = true;
bool rxHasEventNames(CharacterVector &nm){
  int len = nm.size();
  bool reset  = resetCache;
  if (reset || len != rxcLen){
    reset    = resetCache;
    rxcEvid  = -1;
    rxcTime  = -1;
    rxcAmt   = -1;
    rxcId    = -1;
    rxcDv    = -1;
    rxcIi    = -1;
    rxcLimit = -1;
    rxcCens  = -1;
    rxcLen   = len;
    for (unsigned int i = len; i--;){
      if (as<std::string>(nm[i]) == "evid" ||
          as<std::string>(nm[i]) == "EVID" ||
          as<std::string>(nm[i]) == "Evid"){
        rxcEvid = i;
      } else if (as<std::string>(nm[i]) == "time" ||
                 as<std::string>(nm[i]) == "TIME" ||
                 as<std::string>(nm[i]) == "Time"){
        rxcTime = i;
      } else if (as<std::string>(nm[i]) == "amt" ||
                 as<std::string>(nm[i]) == "AMT" ||
                 as<std::string>(nm[i]) == "Amt"){
        rxcAmt = i;
      } else if (as<std::string>(nm[i]) == "id" ||
                 as<std::string>(nm[i]) == "ID" ||
                 as<std::string>(nm[i]) == "Id"){
        rxcId = i;
      } else if (as<std::string>(nm[i]) == "dv" ||
                 as<std::string>(nm[i]) == "DV" ||
                 as<std::string>(nm[i]) == "Dv"){
        rxcDv = i;
      } else if (as<std::string>(nm[i]) == "ii" ||
                 as<std::string>(nm[i]) == "II" ||
                 as<std::string>(nm[i]) == "Ii"){
        rxcIi = i;
      } else if (as<std::string>(nm[i]) == "cens" ||
                 as<std::string>(nm[i]) == "CENS" ||
                 as<std::string>(nm[i]) == "Cens"){
        rxcCens = i;
      } else if (as<std::string>(nm[i]) == "limit" ||
                 as<std::string>(nm[i]) == "LIMIT" ||
                 as<std::string>(nm[i]) == "Limit"){
        rxcLimit = i;
      }
    }
  }
  resetCache = true;
  if (rxcTime >= 0){
    return true;
  } else {
    return false;
  }
}

bool rxIs_list(const RObject &obj, std::string cls){
  bool hasCls = obj.hasAttribute("class");
  if (hasCls){
    CharacterVector classattr = obj.attr("class");
    bool hasDf = false;
    bool hasEt = false;
    std::string cur;
    for (unsigned int i = classattr.size(); i--; ){
      cur = as<std::string>(classattr[i]);
      if (cur == "rxEt") {
        hasEt = true;
        if (cls == "rxEt" || cls == "eventTable") {
          return true;
        }
      }
      if (cur == cls) {
        if (cls == "rxSolve") {
          Environment e = as<Environment>(classattr.attr(".rxode2.env"));
          List lobj = List(obj);
          CharacterVector cls2= CharacterVector::create("data.frame");
          if (as<int>(e[".check.ncol"]) != lobj.size()){
            lobj.attr("class") = cls2;
            return false;
          }
          int nrow = (as<NumericVector>(lobj[0])).size();
          if (as<int>(e[".check.nrow"]) != nrow){
            lobj.attr("class") = cls2;
            return false;
          }
          CharacterVector cn = CharacterVector(e[".check.names"]);
          if (cn.size() != lobj.size()){
            lobj.attr("class") = cls2;
            return false;
          }
          CharacterVector cn2 = CharacterVector(lobj.names());
          for (int j = 0; j < cn.size();j++){
            if (cn[j] != cn2[j]){
              lobj.attr("class") = cls2;
              return false;
            }
          }
          return true;
        } else {
          return true;
        }
      } else if (cur == "data.frame"){
        hasDf=true;
      }
    }
    rx_solve* rx = getRxSolve_();
    if (hasDf && (cls == "rx.event" || cls == "event.data.frame")){
      // an "rxEtTran" table whose translation list is missing or short is
      // checked by its column names, like any data frame
      SEXP etLst = Rf_getAttrib(classattr, Rf_install(".rxode2.lst"));
      if (classattr[0] == "rxEtTran" && TYPEOF(etLst) == VECSXP &&
          Rf_xlength(etLst) > RxTrans_maxShift){
        rxcEvid = 2;
        rxcTime = 1;
        rxcAmt  = 3;
        rxcId   = 0;
        rxcDv   = 5;
        rxcIi   = 4;
        List e = as<List>(classattr.attr(".rxode2.lst"));
        int censAdd = asInt(e[RxTrans_censAdd], "censAdd");
        int limitAdd = asInt(e[RxTrans_limitAdd], "limitAdd");
        rx->maxShift = asDouble(e[RxTrans_maxShift],"maxShift");
        CharacterVector nDf = obj.attr("names");
        int nCol = nDf.size();
        if (censAdd == 1 && limitAdd == 1) {
          if (nCol > 6 && nDf[6] == "CENS") {
            rxcCens = 6;
            rxcLimit = 7;
          } else if (nCol > 7 && nDf[7] == "CENS") {
            rxcCens = 7;
            rxcLimit = 8;
          } else {
            Rcpp::stop("Corrupt translation, 'cens' / 'limit' is not in expected location");
          }
        } else if (censAdd == 1){
          if (nCol > 6 && nDf[6] == "CENS") {
            rxcCens = 6;
          } else if (nCol > 7 && nDf[7] == "CENS") {
            rxcCens = 7;
          } else {
            Rcpp::stop("Corrupt translation, 'cens' is not in expected location");
          }
          rxcLimit = -1;
        } else if (limitAdd == 1){
          if (nCol > 6 && nDf[6] == "LIMIT") {
            rxcLimit = 6;
          } else if (nCol > 7 && nDf[7] == "LIMIT") {
            rxcLimit = 7;
          } else {
            Rcpp::stop("Corrupt translation, 'limit' is not in expected location");
          }
          rxcCens  = -1;
        } else {
          rxcCens  = -1;
          rxcLimit = -1;
        }
        return true;
      } else {
        // Check for event.data.frame
        CharacterVector cv =as<CharacterVector>((as<DataFrame>(obj)).names());
        return rxHasEventNames(cv);
      }
    } else if (hasEt) {
      return (cls == "rx.event" || cls == "eventTable");
    } else {
      return false;
    }
  } else {
    return (cls == "list");
  }
}

bool rxDropB = false;

//' This handles the drop list
//'
//' @param drop a character vector representing the list of items to
//'   drop from the output
//'
//' @param input The input data frame (technically a data.frame is a
//'   special list)
//'
//' @param warnDrop is a boolean that will determine if nonsense drops
//'   should be warned about in R.
//'
//' @return a data-frame with the requested items dropped.
//' @noRd
List rxDrop(CharacterVector drop, List input, bool warnDrop) {
  rxDropB=false;
  CharacterVector inNames = input.attr("names");
  std::vector<int> keepI;
  int ndrop=0;
  for (unsigned int i = 0; i < inNames.size(); ++i) {
    std::string curName = as<std::string>(inNames[i]);
    bool dropCur = false;
    for (int j = drop.size();j--;){
      if (as<std::string>(drop[j]) == curName){
        dropCur = true;
        break;
      }
    }
    if (dropCur) ndrop++;
    else keepI.push_back(i);
    if (dropCur && !rxDropB && i < 10){
      if (curName == "time" ||
          curName == "sim.id" ||
          curName == "id") {
        rxDropB=true;
      }
    }
  }
  if (warnDrop && ndrop != drop.size()) {
    warning(_("column(s) in 'drop' were not in solved data"));
  }
  List ret(keepI.size());
  CharacterVector retN(keepI.size());
  for (unsigned int i = keepI.size(); i--;){
    ret[i] = input[keepI[i]];
    retN[i] = inNames[keepI[i]];
  }
  ret.attr("names") = retN;
  ret.attr("row.names")=input.attr("row.names");
  return ret;
}

//' Check the type of an object using Rcpp
//'
//' @param obj Object to check
//'
//' @param cls Type of class.  Only s3 classes for lists/environments
//'   and primitive classes are checked.  For matrix types they are
//'   distinguished as `numeric.matrix`, `integer.matrix`,
//'   `logical.matrix`, and `character.matrix` as well as the
//'   traditional `matrix` class. Additionally checks for
//'   `event.data.frame` which is an `data.frame` object with `time`,
//'   `evid` and `amt`. (UPPER, lower or Title cases accepted)
//'
//'
//' @return A boolean indicating if the object is a member of the class.
//'
//' @keywords internal
//'
//' @author Matthew L. Fidler
//'
//' @export
//'
// [[Rcpp::export]]
bool rxIs(const RObject &obj, std::string cls){
  if (obj == NULL) return false;
  if (cls == "altrep") return ALTREP(obj);
  if (cls == "seqrep") return is_rx_seqrep(obj);
  if (cls == "repint") return is_rx_rep_int(obj);
  if (cls == "repstr") return is_rx_rep_str(obj);
  if (cls == "units"){
    if (obj.hasAttribute("class")){
      CharacterVector cls = obj.attr("class");
      return as<std::string>(cls[0]) == "units";
    }
  }
  if (obj == NULL) return false;
  int type = obj.sexp_type();
  bool hasDim = false;
  bool hasCls = false;
  switch (type){
  case 0: return (cls == "NULL");
  case REALSXP:
    hasDim = obj.hasAttribute("dim");
    if (hasDim){
      if (cls == "event.matrix" || cls ==  "rx.event"){
        if (obj.hasAttribute("dimnames")){
          List dn = as<List>(obj.attr("dimnames"));
          if (dn.size() == 2){
            CharacterVector cv = as<CharacterVector>(dn[1]);
            return rxHasEventNames(cv);
          } else {
            return false;
          }
        } else {
          return false;
        }
      } else {
        return (cls == "matrix" || cls == "numeric.matrix");
      }
    } else {
      return (cls == "numeric");
    }
  case 13: // integer vectors
    // An integer vector cannot be an event matrix.
    hasDim = obj.hasAttribute("dim");
    if (hasDim){
      return (cls == "matrix" || cls == "integer.matrix");
    } else {
      if (cls == "integer") return true;
      hasCls = obj.hasAttribute("class");
      if (hasCls){
        CharacterVector classattr = obj.attr("class");
        if (as<std::string>(classattr[0]) == cls){
          return true;
        }
        return false;
      }
      return false;
    }
  case LGLSXP:
    hasDim = obj.hasAttribute("dim");
    if (hasDim){
      return (cls == "matrix" ||  cls == "logical.matrix");
    } else {
      return (cls == "logical");
    }
  case STRSXP:
    hasDim = obj.hasAttribute("dim");
    if (hasDim){
      return (cls == "matrix" || cls == "character.matrix");
    } else {
      return (cls == "character");
    }
  case VECSXP:
    return rxIs_list(obj, cls);
  case 4: // environment
    hasCls = obj.hasAttribute("class");
    if (hasCls){
      CharacterVector classattr = obj.attr("class");
      std::string cur;
      for (unsigned int i = classattr.size(); i--; ){
        cur = as<std::string>(classattr[i]);
        if (cur == cls) return true;
      }
    } else if (cls == "environment"){
      return true;
    }
    return false;
  case 22: // external pointer
    return (cls == "externalptr" || cls == "refObject");
  }
  return false;
}

Function loadNamespace("loadNamespace", R_BaseNamespace);

Function requireNamespace("requireNamespace", R_BaseNamespace);

Environment cliNS = loadNamespace("cli");
Function cliAlert0 = as<Function>(cliNS["cli_alert_info"]);

extern "C" void cliAlert(const char *format, ...) R_PRINTF_FORMAT(1, 2);
extern "C" void cliAlert(const char *format, ...) {
  va_list args;
  char buffer[256];
  va_start(args, format);
  vsnprintf(buffer, 256, format, args);
  cliAlert0(wrap(buffer));
  va_end (args);
}

extern "C" SEXP _rxode2_rxRmvn0(SEXP A_SEXP, SEXP muSEXP, SEXP sigmaSEXP,
                                SEXP lowerSEXP, SEXP upperSEXP, SEXP ncoresSEXP,
                                SEXP isCholSEXP, SEXP aSEXP, SEXP tolSEXP,
                                SEXP nlTolSEXP, SEXP nlMaxiterSEXP);

SEXP rxRmvn0(NumericMatrix& A_, arma::rowvec mu, arma::mat sigma,
             arma::vec lower, arma::vec upper, int ncores=1, bool isChol=false,
             double a=0.4, double tol = 2.05, double nlTol=1e-10,
             int nlMaxiter=100);

Function getRxFn(std::string name);

RObject rxSimSigma(const RObject &sigma,
                   const RObject &df,
                   int ncores,
                   const bool &isChol,
                   int nObs,
                   const bool checkNames = true,
                   NumericVector lowerIn =NumericVector::create(R_NegInf),
                   NumericVector upperIn = NumericVector::create(R_PosInf),
                   double a=0.4, double tol = 2.05, double nlTol=1e-10,
                   int nlMaxiter=100){
  if (nObs < 1){
    rxSolveFree();
    stop(_("refusing to simulate %d items"),nObs);
  }
  NumericMatrix sigmaM;
  if (rxIs(sigma, "numeric.matrix")) {
    sigmaM = as<NumericMatrix>(sigma);
  } else if (rxIs(sigma, "numeric")) {
    int dim = sqrt(Rf_length(sigma));
    if (dim*dim == Rf_length(sigma)) {
      RObject sigma2 = sigma;
      sigma2.attr("dim") = IntegerVector::create(dim, dim);
      sigmaM = as<NumericMatrix>(sigma2);
    } else {
      rxSolveFree();
      stop(_("'sigma' is not a matrix"));
    }
  } else {
    rxSolveFree();
    stop(_("'sigma' is not a matrix"));
  }
  if (sigmaM.nrow() != sigmaM.ncol()){
    rxSolveFree();
    stop(_("matrix must be a square matrix"));
  }
  List dimnames;
  StringVector simNames;
  bool addNames = false;
  if (checkNames){
    if (!sigmaM.hasAttribute("dimnames")) {
      rxSolveFree();
      stop(_("matrix must have named dimensions (try 'lotri')"));
    }
    dimnames = sigmaM.attr("dimnames");
    simNames = as<StringVector>(dimnames[1]);
    addNames=true;
  } else if (sigmaM.hasAttribute("dimnames")){
    dimnames = sigmaM.attr("dimnames");
    simNames = as<StringVector>(dimnames[1]);
    addNames = true;
  }
  NumericMatrix simMat(nObs,sigmaM.ncol());
  arma::rowvec m(sigmaM.ncol(),arma::fill::zeros);
  NumericVector lower(sigmaM.ncol());
  NumericVector upper(sigmaM.ncol());
  if (lowerIn.hasAttribute("names")){
    // Named
    CharacterVector lowN = lowerIn.attr("names");
    for (int j = simNames.size(); j--;){
      lower[j] = R_NegInf;
      for (int k = lowN.size(); k--;){
        if (lowN[k] == simNames[j]){
          lower[j] = lowerIn[k];
          break;
        }
      }
    }
  } else if (lowerIn.size() == 1){
    std::fill_n(lower.begin(), lower.size(), lowerIn[0]);
  } else if (lowerIn.size() == lower.size()){
    lower = lowerIn;
  } else {
    rxSolveFree();
    stop(_("lower bounds needs to be a named vector, a single value or exactly the same size"));
  }
  if (upperIn.hasAttribute("names")){
    // Named
    CharacterVector upN = upperIn.attr("names");
    for (int j = simNames.size(); j--;){
      upper[j] = R_NegInf;
      for (int k = upN.size(); k--;){
        if (upN[k] == simNames[j]){
          upper[j] = upperIn[k];
          break;
        }
      }
    }
  } else if (upperIn.size() == 1){
    std::fill_n(upper.begin(), upper.size(), upperIn[0]);
  } else if (!upperIn.hasAttribute("names") && upperIn.size() == upper.size()){
    upper = upperIn;
  } else {
    rxSolveFree();
    stop(_("upper bounds needs to be a named vector, a single value or exactly the same size"));
  }

  // Ncores = 1?  Should it be parallelized when it can be...?
  // Note that if so, the number of cores also affects the output.
  // while (totSim < nObs){
  if (df.isNULL()){
    rxRmvn0(simMat, m, as<arma::mat>(sigmaM), as<arma::vec>(lower),
            as<arma::vec>(upper), ncores, isChol, a, tol, nlTol, nlMaxiter);
    // Function rmvn = as<Function>(mvnfast["rmvn"]);
    // rmvn(_["n"]=curSimN, _["mu"]=m, _["sigma"]=sigmaM, _["ncores"]=ncores,
    //      _["isChol"]=isChol, _["A"] = simMat0); // simMat is updated with the random deviates
  } else {
    double df2 = asDouble(df, "df");
    if (R_FINITE(df2)){
      rxSolveFree();
      stop(_("t distribution not yet supported"));
      // Function rmvt = as<Function>(mvnfast["rmvt"]);
      // rmvt(_["n"]=curSimN, _["mu"]=m, _["sigma"]=sigmaM, _["df"] = df,
      //      _["ncores"]=ncores, _["isChol"]=isChol, _["A"] = simMat0);
    } else {
      // Function rmvn = as<Function>(mvnfast["rmvn"]);
      // rmvn(_["n"]=curSimN, _["mu"]=m, _["sigma"]=sigmaM, _["ncores"]=ncores,
      //      _["isChol"]=isChol, _["A"] = simMat0);
      rxRmvn0(simMat, m, as<arma::mat>(sigmaM), as<arma::vec>(lower),
              as<arma::vec>(upper), ncores, isChol, a, tol, nlTol, nlMaxiter);
    }
  }
  if (addNames){
    simMat.attr("dimnames") = List::create(R_NilValue, simNames);
  }
  return wrap(simMat);
}

bool foundEnv = false;
Environment _rxModels;
bool _rxode2_found = false;
Environment _rxode2;

Environment rxode2env() {
  Function loadNamespace("loadNamespace", R_BaseNamespace);
  _rxode2 = loadNamespace("rxode2");
  _rxode2_found = true;
  return _rxode2;
}

Function getRxFn(std::string name) {
  Environment rx = rxode2env();
  return as<Function>(rx[name]);
}

//' This gets the rxModels_ environment from the rxode2 namespace
//'
//' @return `rxModels_` environment
//' @noRd
void getRxModels() {
  if (!foundEnv){ // minimize R call
    Function f = getRxFn("rxModels_");
    _rxModels = f();
    foundEnv = true;
  }
}

extern "C" void rxModelsAssignC(const char *str0, SEXP assign) {
  getRxModels();
  std::string str = str0;
  _rxModels[str] = assign;
}

//' This allows assignment inside the `rxModels_` environment
//'
//' @param string that should be assigned
//'
//' @param a R/S expression (SEXP) to assign in the `rxModels_`
//'   environment
//'
//' @return nothing, called for side effects
//'
//' @noRd
void rxModelsAssign(std::string str, SEXP assign){
  getRxModels();
  _rxModels[str] = assign;
}

//' Returns (unsurprisingly) if the file exists
//'
//' @param file name
//'
//' @return boolean of if the file exists
//' @noRd
inline bool fileExists(const std::string& name) {
  struct stat buffer;
  return (stat (name.c_str(), &buffer) == 0);
}

// Use this function to keep dynLoad options consistent.
//[[Rcpp::export]]
SEXP dynLoad(std::string dll){
  Function ns = getRxFn(".nsToLoad");
  ns();
  Function dl("dyn.load", R_BaseNamespace);
  SEXP ret = dl(dll, _["local"]=false, _["now"]=true);
  return ret;
}

// This declares the `rxModelVars_` interface
List rxModelVars_(const RObject &obj); // model variables section

//' If nothing else works, try dispatching the `rxModelVarsS3`
//' dispatch
//'
//' @param obj is the R object trying to get the model variables from
//'
//' @return model variables (or error from `rxModelVarsS3` default method)
//' @noRd
List rxModelVars_lastChance(const RObject &obj) {
  Function getMV = getRxFn("rxModelVarsS3");
  return getMV(obj);
}

//' Get the rxModelVars from an rxode2 object
//'
//' @param obj is the rxode2 object to get the model variables from
//'
//' @return model variables
//' @noRd
List rxModelVars_rxode2(const RObject &obj){
  Environment e = asEnv(obj, "obj");
  List rxDll = asList(e["rxDll"], "e[\"rxDll\"]");
  List ret = asList(rxDll["modVars"], "rxDll[\"modVars\"]");
  RObject pkgR = e["package"];
  if (rxIsNull(pkgR)){
    return ret;
  } else {
    bool isV;
    Function isValid = e["isValid"];
    isV = asBool(isValid(), "$isValid()");
    if (isV){
      return ret;
    } else {
      std::string sobj = asStr(e["modName"], "e[\"modName\"]");
      if (sobj.find("_new")!=std::string::npos){
        return ret;
      }
      Function pkgLoaded = getRxFn(".rxPkgLoaded");
      isV = asBool(pkgLoaded(pkgR), ".rxPkgLoaded(pkgR)");
      if (isV){
        Environment ns;
        if (as<std::string>(pkgR) == "rxode2"){
          return ret;
        } else {
          ns=loadNamespace(pkgR);
        }
        if (ns.exists(".rxUpdated")){
          Environment rxU = ns[".rxUpdated"];
          if (rxU.exists(sobj)){
            e = rxU[sobj];
            rxDll = e["rxDll"];
            ret = rxDll["modVars"];
            return ret;
          } else {
            Function rxode2 = getRxFn("rxode2");
            e["modName"] = sobj + "_new"; // For rxode2 parsing add "new"
            Environment newRx = rxode2(e);
            e["modName"] = sobj; // Put back
            rxU[sobj] = newRx;
            return rxModelVars_(as<RObject>(newRx));
          }
        } else {
          return ret;
        }
      } else {
        return ret;
      }
    }
  }
}

//' This gives a blank model variables object
//'
//' @return blank model variables object (though has same structure)
//'
//' @noRd
List rxModelVars_blank() {
  List ret(38);
  CharacterVector retN(38);
  ret[0]  = CharacterVector::create(); // params
  retN[0] = "params";
  ret[1]  = CharacterVector::create(); // lhs
  retN[1] = "lhs";
  ret[2]  = CharacterVector::create(); // state
  retN[2] = "state";
  ret[3]  = CharacterVector::create(); // trans
  retN[3] = "trans";
  ret[4]  = CharacterVector::create(_["normModel"] = ""); // model
  retN[4] = "model";
  ret[5]  = NumericVector::create(); // ini
  retN[5] = "ini";
  ret[6]  = LogicalVector::create(); // dfdy
  retN[6] = "dfdy";
  ret[7]  = LogicalVector::create(); // sens
  retN[7] = "sens";
  ret[8] = IntegerVector::create(); // state.ignore
  retN[8] = "state.ignore";
  ret[9] = CharacterVector::create(); // version
  retN[9] = "version";
  ret[10] = CharacterVector::create(); // normal.state
  retN[10] = "normal.state";
  ret[11] = IntegerVector::create(0); // need sort
  retN[11] = "needSort";
  ret[12] = IntegerVector::create(0); // nMtime
  retN[12] = "nMtime";
  ret[13] = IntegerVector::create(0); // extraCmt
  retN[13] = "extraCmt";
  ret[14] = CharacterVector::create(); // stateExtra
  retN[14] = "stateExtra";
  ret[15] = IntegerVector::create(); // dvid
  retN[15] = "dvid";
  ret[16] = List::create();
  retN[16] = "indLin";

  ret[17] = IntegerVector::create(_["ncmt"] = 0,
                                  _["ka"] = 0,
                                  _["linB"] = 0,
                                  _["maxeta"] = 0,
                                  _["maxtheta"] = 0,
                                  _["hasCmt"] = 0,
                                  _["linCmt"] = -100,
                                  _["linCmtFlg"] = 0,
                                  _["nIndSim"] = 0,
                                  _["simflg"] = 0,
                                  _["thread"] = 0,
                                  _["nLlik"] = 0,
                                  _["mix"] = 0); // flags
  retN[17] = "flags";

  ret[18] = CharacterVector::create();
  retN[18] = "slhs";

  ret[19] = CharacterVector::create();
  retN[19] = "alag";

  ret[20] = IntegerVector::create(0); // udf
  retN[20] = "udf";

  IntegerVector interp = IntegerVector::create();
  interp.attr("names") = CharacterVector::create();
  interp.attr("levels") = CharacterVector::create("default", "linear", "locf", "nocb", "midpoint",
                                                  "spline", "pchip");
  interp.attr("class") = "factor";
  ret[21] = interp;
  retN[21] = "interp";

  List strAssign;
  strAssign.attr("names") = CharacterVector::create();
  ret[22] = strAssign; // strAssign
  retN[22] = "strAssign";

  LogicalVector lhsStr = LogicalVector::create();
  lhsStr.attr("names") = CharacterVector::create();
  ret[23] = lhsStr; // lhsStr
  retN[23] = "lhsStr";

  IntegerVector stateProp = IntegerVector::create();
  stateProp.attr("names") = CharacterVector::create();
  ret[24] = stateProp; // stateProp
  retN[24] = "stateProp";

  IntegerVector sensProp = IntegerVector::create();
  sensProp.attr("names") = CharacterVector::create();
  ret[25] = sensProp; // sensProp
  retN[25] = "sensProp";

  IntegerVector normProp = IntegerVector::create();
  normProp.attr("names") = CharacterVector::create();
  ret[26] = normProp; // normProp
  retN[26] = "normProp";

  IntegerVector stateOrd = IntegerVector::create();
  normProp.attr("names") = CharacterVector::create();
  ret[27] = stateOrd;
  retN[27] = "stateOrd";

  IntegerVector lhsOrd = IntegerVector::create();
  normProp.attr("names") = CharacterVector::create();
  ret[28] = lhsOrd;
  retN[28] = "lhsOrd";

  ret[29] = IntegerVector::create(0); // splitBolus
  retN[29] = "splitBolus";

  List strCmpParams;
  strCmpParams.attr("names") = CharacterVector::create();
  ret[30] = strCmpParams; // strCmpParams
  retN[30] = "strCmpParams";

  ret[31] = CharacterVector::create(_["file_md5"] = "", _["parsed_md5"] = ""); // md5
  retN[31] = "md5";

  ret[32] = IntegerVector::create(0); // splitInfusion
  retN[32] = "splitInfusion";

  ret[33] = IntegerVector::create(0); // splitInfusionBolus
  retN[33] = "splitInfusionBolus";

  ret[34] = IntegerVector::create(0); // splitBolusInfusion
  retN[34] = "splitBolusInfusion";

  ret[35] = IntegerVector::create(0); // transitDose
  retN[35] = "transitDose";

  ret[36] = CharacterVector::create(); // readFirst
  retN[36] = "readFirst";

  ret[37] = CharacterVector::create(); // optional
  retN[37] = "optional";

  ret.attr("names") = retN;
  ret.attr("class") = "rxModelVars";
  return ret;
}

//' Get the model variables object from a character object
//'
//' @param obj character vector to convert to model variables object
//'
//' @return model variables
//'
//' @noRd
// True when the text holds no statement at all -- only whitespace and '#'
// comments.  The grammar cannot match that (`statement_list : (statement)+`,
// and `statement` is deliberately not nullable; see inst/tran.g), so it is
// routed to the blank model here, which is where "" has always gone.
static inline bool rxModelIsBlankText(const std::string &s) {
  for (size_t i = 0; i < s.size(); ++i) {
    char c = s[i];
    if (c == ' ' || c == '\t' || c == '\r' || c == '\n') continue;
    if (c == '#') {
      while (i < s.size() && s[i] != '\n') ++i;
      continue;
    }
    return false;
  }
  return true;
}

List rxModelVars_character(const RObject &obj){
  CharacterVector modList = asCv(obj, "rxModelVars_character(obj)");
  if (modList.size() == 1){
    std::string sobj =as<std::string>(obj);
    if (rxModelIsBlankText(sobj)){
      // Blank rxode2 model
      return rxModelVars_blank();
    } else if (fileExists(sobj)) {
      // From file
      Function f = getRxFn(".rxModelVarsCharacter");
      return f(obj);
    } else if ((sobj.find("=") == std::string::npos) &&
               (sobj.find("<-") == std::string::npos) &&
               (sobj.find("~") == std::string::npos)){
      if (_rxModels.exists(sobj)){
        RObject obj1 = _rxModels.get(sobj);
        if (rxIs(obj1, "rxModelVars")){
          return asList(obj1, "obj1");
        } else if (rxIs(obj1, "rxode2")){
          return rxModelVars_(obj1);
        }
      }
      std::string sobj1 = sobj + "_model_vars";
      if (_rxModels.exists(sobj1)){
        RObject obj1 = _rxModels.get(sobj1);
        if (rxIs(obj1, "rxModelVars")){
          return asList(obj1, "obj1");
        }
      }
      Function get("get",R_BaseNamespace);
      List platform = get(_["x"]=".Platform", _["envir"] = R_BaseEnv);
      sobj1 = sobj + "_" + as<std::string>(platform["r_arch"]) + "_model_vars";
      if (_rxModels.exists(sobj1)){
        RObject obj1 = _rxModels.get(sobj1);
        if (rxIs(obj1, "rxModelVars")){
          return asList(obj1, "obj1");
        }
      }
      Function filePath("file.path", R_BaseNamespace);
      Function wd("getwd", R_BaseNamespace);
      sobj1 = as<std::string>(wd());
      std::string sobj2 = sobj + ".d";
      std::string sobj3 = sobj + "_" + as<std::string>(platform["r_arch"]) +
        as<std::string>(platform["dynlib.ext"]);
      sobj1 = as<std::string>(filePath(sobj1,sobj2, sobj3));
      if (fileExists(sobj1)){
        Rcout << "Path: " << sobj1 << "\n";
        dynLoad(sobj1);
        sobj1 = sobj + "_" + as<std::string>(platform["r_arch"]) +
          "_model_vars";
        Function call(".Call", R_BaseNamespace);
        List ret = asList(call(sobj1), "call(sobj1)");
        return ret;
      }
    }
  } else if (modList.hasAttribute("names")){
    bool containsPrefix = false;
    CharacterVector modListNames = modList.names();
    for (unsigned int i = 0; i < modListNames.size(); i++){
      if (modListNames[i] == "prefix"){
        containsPrefix=true;
        break;
      }
    }
    if (containsPrefix){
      std::string mvstr = asStr(modList["prefix"], "modList[\"prefix\"]") +
        "model_vars";
      if(_rxModels.exists(mvstr)){
        RObject obj1 = _rxModels.get(mvstr);
        if (rxIs(obj1, "rxModelVars")){
          return asList(obj1, "obj1");
        }
      }
    }
  }
  if (obj == NULL) {
    return rxModelVars_blank();
  }
  // fileExists(const std::string& name)
  Function f = getRxFn(".rxModelVarsCharacter");
  return f(obj);
}

//' List to convert Model variables object into
//'
//' @param obj R list to extract model variable from.
//'
//' @return model variable object
//' @noRd
List rxModelVars_list(const RObject &obj) {
  bool params=false, lhs=false, state=false, trans=false, ini=false, model=false, md5=false, dfdy=false;
  List lobj  = asList(obj, "rxModelVars_list");
  // An unnamed list (eg list()) has no names to convert; Rcpp aborts on it
  if (!lobj.hasAttribute("names")) return rxModelVars_lastChance(obj);
  CharacterVector nobj = lobj.names();
  // create a blank and then copy everthing over.  to return a valid
  // object need at least params, lhs, state, trans, ini, model, md5,
  // and dfdy in the object
  List blank = rxModelVars_blank();
  CharacterVector nobj2 = blank.names();
  for (unsigned int i = 0; i < nobj.size(); i++){
    if (nobj[i] == "modVars"){
      return(rxModelVars_(lobj["modVars"]));
    }
    for (unsigned int j = 0; j < nobj2.size(); j++){
      if (nobj[i] == nobj2[j]){
        if (nobj[i] == "params"){
          params = true;
        } else if (nobj[i] == "lhs"){
          lhs = true;
        } else if (nobj[i] == "state"){
          state = true;
        } else if (nobj[i] == "trans"){
          trans = true;
        } else if (nobj[i] == "ini"){
          ini = true;
        } else if (nobj[i] == "model"){
          model = true;
        } else if (nobj[i] == "md5"){
          md5 = true;
        } else if (nobj[i] == "dfdy"){
          dfdy = true;
        }
        break;
      }
    }
  }
  if (params && lhs && state && trans && ini && model && md5 && dfdy) {
    return blank;
  }
  return rxModelVars_lastChance(obj);
}
//' Get the model variables for an object
//'
//' @param obj the R object to try to extract the model variable object from.
//'
//' @return model variable object or error
//'
//' @noRd
// [[Rcpp::export]]
List rxModelVars_(const RObject &obj){
  if (obj == NULL) return rxModelVars_blank();
  getRxModels();
  if (rxIs(obj, "rxModelVars")){
    List ret(obj);
    return ret;
  } else if (rxIs(obj,"rxode2")) {
    return rxModelVars_rxode2(obj);
  } else if (Rf_isFunction(obj)){
    Function getUi = getRxFn("assertRxUi");
    RObject ro = getUi(obj);
    Function rxUiDecompress = getRxFn("rxUiDecompress");
    Environment e = asEnv(rxUiDecompress(ro), "rxode2(rxUiDecompress(obj))");
    List ret = asList(e["mv0"], "e[\"mv0\"]");
    return ret;
  } else if (rxIs(obj, "rxUi")){
    Function rxUiDecompress = getRxFn("rxUiDecompress");
    Environment e = asEnv(rxUiDecompress(obj), "obj");
    List ret = asList(e["mv0"], "e[\"mv0\"]");
    return ret;
  } else if (rxIs(obj, "rxS")){
    Environment e = asEnv(obj, "obj");
    List ret = asList(e["..mv"], "e[\"..mv\"]");
    return ret;
  } else if (rxIs(obj,"rxSolve")){
    CharacterVector cls = obj.attr("class");
    Environment e = asEnv(cls.attr(".rxode2.env"), ".rxode2.env");
    return  rxModelVars_(as<RObject>(e[".args.object"]));
  } else if (rxIs(obj,"rxDll")){
    List lobj = (asList(obj, "obj"))["modVars"];
    return lobj;
  } else if (rxIs(obj, "environment")){
    Environment e = asEnv(obj, "obj");
    if (e.exists(".args.object")){
      return rxModelVars_(e[".args.object"]);
    } else {
      return rxModelVars_lastChance(obj);
    }
  } else if (rxIsChar(obj)){
    return rxModelVars_character(obj);
  } else if (rxIsList(obj)){
    return rxModelVars_list(obj);
  } else if (rxIsNull(obj)) {
    rxSolveFree();
    stop(_("a NULL object does not have any rxode2 model variables"));
  } else {
    return rxModelVars_lastChance(obj);
  }
}

//' State variables
//'
//' This returns the model's compartments or states.
//'
//' @inheritParams rxModelVars
//'
//' @param state is a string indicating the state or compartment that
//'     you would like to lookup.
//'
//' @return If state is missing, return a character vector of all the states.
//'
//' If state is a string, return the compartment number of the named state.
//'
//' @seealso [rxode2()]
//' @family Query model information
//' @author Matthew L.Fidler
//' @export
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     ka <- 0.5; cl <- 1; v <- 10
//'   })
//'   model({
//'     d/dt(depot) <- -ka * depot
//'     d/dt(central) <- ka * depot - cl / v * central
//'     cp <- central / v
//'   })
//' }
//' m <- f()
//' rxState(m)
//' rxState(m, "central")
//' }
// [[Rcpp::export]]
RObject rxState(const RObject &obj = R_NilValue, RObject state = R_NilValue){
  List modVar = rxModelVars(obj);
  CharacterVector states = modVar["state"];
  if (state.isNULL()){
    return states;
  }
  else if (rxIsChar(state)){
    CharacterVector lookup = asCv(state, "state");
    if (lookup.size() > 1){
      // Fixme?
      rxSolveFree();
      stop(_("can only lookup one state at a time"));
    }
    if (states.size() == 1){
      warning(_("only one state variable should be input"));
    }
    IntegerVector ret(1);
    for (unsigned int i = 0; i < states.size(); i++){
      if (states[i] == lookup[0]){
        ret[0] = i+1;
        return ret;
      }
    }
    rxSolveFree();
    stop(_("cannot locate compartment \"%s\""),as<std::string>(lookup[0]).c_str());
  }
  return R_NilValue;
}

//[[Rcpp::export]]
CharacterVector rxParams_(const RObject &obj){
  List modVar = rxModelVars(obj);
  CharacterVector ret = modVar["params"];
  return ret;
}

//' Jacobian and parameter derivatives
//'
//' Return Jacobain and parameter derivatives
//'
//' @inheritParams rxModelVars
//'
//' @return A list of the jacobian parameters defined in this rxode2
//'     object.
//'
//' @author Matthew L. Fidler
//'
//' @family Query model information
//' @export
//' @family Sensitivities
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     k <- 0.1
//'   })
//'   model({
//'     d/dt(x) <- -k * x
//'     df(x)/dy(x) <- -k
//'   })
//' }
//' rxDfdy(f())
//' }
//[[Rcpp::export]]
CharacterVector rxDfdy(const RObject &obj){
  List modVar = rxModelVars(obj);
  CharacterVector ret = modVar["dfdy"];
  return ret;
}

//' Left handed Variables
//'
//' This returns the model calculated variables
//'
//' @inheritParams rxModelVars
//'
//' @return a character vector listing the calculated parameters
//' @seealso \code{\link{rxode2}}
//' @family Query model information
//' @author Matthew L.Fidler
//' @export
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     ka <- 0.5; cl <- 1; v <- 10
//'   })
//'   model({
//'     d/dt(depot) <- -ka * depot
//'     d/dt(central) <- ka * depot - cl / v * central
//'     cp <- central / v
//'   })
//' }
//' rxLhs(f())
//' }
//[[Rcpp::export]]
CharacterVector rxLhs(const RObject &obj){
  List modVar = rxModelVars(obj);
  CharacterVector ret = modVar["lhs"];
  return ret;
}
NumericVector rxInits0(const RObject &obj,
                       Nullable<NumericVector> vec = R_NilValue,
                       Nullable<CharacterVector> req = R_NilValue,
                       double defaultValue = 0,
                       bool noerror = false,
                       bool noini=false){
  NumericVector oini;
  CharacterVector cini;
  List modVar = rxModelVars(obj);
  if (!noini){
    oini = (modVar["ini"]);
    cini = oini.names();
  }
  int i, j, k;
  CharacterVector nreq;
  NumericVector miss;
  if (!req.isNull()){
    nreq = CharacterVector(req);
    if ((ISNA(defaultValue) && noerror) || !ISNA(defaultValue)){
      miss = NumericVector(nreq.size());
      for (i = 0; i < nreq.size(); i++) {
        miss[i] = defaultValue;
      }
      miss.attr("names") = CharacterVector(nreq);
    }
  }
  NumericVector nvec;
  CharacterVector nvecNames;
  if (!vec.isNull()){
    nvec = NumericVector(vec);
    if (nvec.size() > 0){
      if (!nvec.hasAttribute("names")){
        if (!req.isNull() && nreq.size() == nvec.size()){
          // name a copy: nvec is the caller's own vector (inits = , scale =)
          nvec = clone(nvec);
          nvec.attr("names") = req;
          nvecNames = req;
          std::string wstr = "Assumed order of inputs: ";
          for (i = 0; i < nreq.size(); i++){
            wstr += (i == 0 ? "" : ", ") + nreq[i];
          }
          warning(wstr);
        } else {
          std::string sstr = "Length mismatch\nreq: c(";
          for (i = 0; i < nreq.size(); i++){
            sstr += (i == 0 ? "" : ", ") + nreq[i];
          }
          sstr += ")\nvec: c(";
          for (i = 0; i < nvec.size(); i++){
            sstr += (i == 0 ? "" : ", ") + std::to_string((double)(nvec[i]));
          }
          sstr += ")";
          rxSolveFree();
          stop(sstr);
        }
      } else {
        nvecNames = nvec.names();
      }
    }
  }
  // Prefer c(vec, ini, miss)
  NumericVector ret;
  CharacterVector nret;
  if (!req.isNull()){
    ret =  NumericVector(nreq.size());
    bool found = false;
    for (i = 0; i < nreq.size(); i++){
      found = false;
      for (j = 0; !found && j < nvec.size(); j++){
        if (nreq[i] == nvecNames[j]){
          found =  true;
          ret[i] = nvec[j];
          break;
        }
      }
      for (j = 0; !found && j < cini.size(); j++){
        if (nreq[i] == cini[j]){
          found =  true;
          ret[i] = oini[j];
          break;
        }
      }
      if (!found)
        ret[i] = miss[i];
    }
    ret.attr("names")= nreq;
  } else {
    // In this case
    // vec <- c(vec, ini);
    // vec <- vec[!duplicated(names(vec))]
    CharacterVector dupnames(nvec.size()+oini.size()+miss.size());
    j = 0;
    for (i = 0; i < nvec.size(); i++){
      dupnames[j] = nvecNames[i];
      j++;
    }
    for (i = 0; i < oini.size(); i++){
      dupnames[j] = cini[i];
      j++;
    }
    LogicalVector dups = duplicated(dupnames);
    j = 0;
    for (i = 0; i < dups.size(); i++){
      if (!dups[i]) j++;
    }
    ret = NumericVector(j);
    CharacterVector retn(j);
    k = 0, j = 0;
    for (i = 0; i < nvec.size(); i++){
      if (!dups[j]){
        ret[k] = nvec[i];
        retn[k] = nvecNames[i];
        k++;
      }
      j++;
    }
    for (i = 0; i < oini.size(); i++){
      if (!dups[j]){
        ret[k] = oini[i];
        retn[k] = cini[i];
        k++;
      }
      j++;
    }
    ret.attr("names") = retn;
  }
  return ret;
}

//' Initial Values and State values for a rxode2 object
//'
//' Returns the initial values of the rxDll object
//'
//' @param obj rxDll, rxode2, or named vector representing default
//'     initial arguments
//'
//' @param vec If supplied, named vector for the model.
//'
//' @param req Required names, and the required order for the ODE solver
//'
//' @param defaultValue a number or NA representing the default value for
//'     parameters missing in `vec`, but required in `req`.
//'
//' @param noerror is a boolean specifying if an error should be thrown
//'     for missing parameter values when `default` = `NA`
//'
//' @return Initial values of the rxDll object
//'
//' @keywords internal
//' @family Query model information
//' @author Matthew L.Fidler
//' @export
//[[Rcpp::export]]
SEXP rxInits(const RObject &obj,
             RObject vec = R_NilValue,
             Nullable<CharacterVector> req = R_NilValue,
             double defaultValue = 0,
             bool noerror = false,
             bool noini=false,
             bool rxLines=false){
  if (rxLines){
    if (rxIsNull(obj)){
      CharacterVector ret = "";
      return ret;
    }
    NumericVector inits = rxInits(obj, vec, req, defaultValue, noerror,noini,false);
    if (!obj.hasAttribute("names")) {
      CharacterVector ret = "";
      return ret;
    }
    CharacterVector nms = inits.names();
    List mv = rxModelVars(obj);
    CharacterVector state = mv[RxMv_state];
    std::string ret="";
    bool isState;
    for (int j=inits.size(); j--;){
      isState=false;
      for (int k=state.size(); k--;){
        if (nms[j] == state[k]){
          isState=true;
          break;
        }
      }
      if (as<std::string>(nms[j]) != ""){
        ret += as<std::string>(nms[j]);
        if (isState) ret += "(0)";
        ret += "=" + std::to_string(inits[j]) + ";\n";
      }
    }
    return wrap(ret);
  } else if (vec.isNULL()){
    return wrap(rxInits0(obj, R_NilValue, req, defaultValue, noerror,noini));
  } else if (rxIsList(vec)){
    List vecL = asList(vec, "vec");
    Function unlist("unlist", R_BaseNamespace);
    NumericVector vec2 = as<NumericVector>(unlist(vec));
    if (vec2.size() != vecL.size()){
      rxSolveFree();
      stop(_("only one estimate per named list item; use 'list(x=1)' instead of 'list(x=1:2)'"));
    }
    return wrap(rxInits0(obj, vec2, req, defaultValue, noerror,noini));
  } else if (rxIsNumInt(vec)){
    return wrap(rxInits0(obj, as<NumericVector>(vec), req, defaultValue, noerror,noini));
  } else {
    rxSolveFree();
    stop(_("incompatible initial estimate"));
  }
}

//' Setup the initial conditions.
//'
//' @param obj rxode2 object
//' @param inits A numeric vector of initial conditions.
//' @return initial conditions that were setup
//' @author Matthew L. Fidler
//' @keywords internal
//' @export
//[[Rcpp::export]]
NumericVector rxSetupIni(const RObject &obj,
                         RObject inits = R_NilValue){
  List modVars = rxModelVars(obj);
  CharacterVector state = modVars["state"];
  return rxInits(obj, inits, state, 0.0);
}

//' Setup the initial conditions.
//'
//' @param obj rxode2 object
//'
//' @param scale A numeric vector scales
//'
//' @param extraArgs A list of extra args to parse for initial conditions.
//'
//' @author Matthew L. Fidler
//'
//' @keywords internal
//'
//' @return setup scale for changing compartment values
//'
//' @export
//[[Rcpp::export]]
NumericVector rxSetupScale(const RObject &obj,
                           RObject scale = R_NilValue,
                           Nullable<List> extraArgs = R_NilValue){
  List modVars = rxModelVars(obj);
  CharacterVector state = modVars["state"];
  NumericVector ret = rxInits(obj, scale, state, 1.0, false, true);
  unsigned int usedS = 0, foundS = 0;
  if (!extraArgs.isNull()){
    List xtra = as<List>(extraArgs);
    int i, n=state.size();
    std::string cur;
    for (i = 0; i < n; i++){
      cur = "S" + std::to_string(i+1);
      if (xtra.containsElementNamed(cur.c_str())){
        if (ret[i] == 1.0){
          ret[i] = asDouble(xtra[cur], "xtra[cur]");
          usedS++;
        } else {
          rxSolveFree();
          stop(_("trying to scale the same compartment by 'scale=c(%s=%f,...)' and 'S%d=%f' choose one"),
               (as<std::string>(state[i])).c_str(), ret[i], i+1,asDouble(xtra[i], "xtra[i]"));
        }
      } else {
        cur = "s" + std::to_string(i+1);
        if (xtra.containsElementNamed(cur.c_str())){
          if (ret[i] == 1.0){
            ret[i] = asDouble(xtra[cur], "xtra[cur]");
            usedS++;
          } else {
            rxSolveFree();
            stop(_("trying to scale the same compartment by 'scale=c(%s=%f,...)' and 's%d=%f' choose one"),
                 (as<std::string>(state[i])).c_str(), ret[i], i+1,
                 asDouble(xtra[i], "xtra[i]"));
          }
        }
      }
    }
    Nullable<StringVector> xtraN2 = xtra.names();
    if (!xtraN2.isNull()){
      StringVector xtraN = StringVector(xtraN2);
      n = xtraN.size();
      std::string tmpstr;
      for (i = 0; i < n; i++){
        tmpstr = (as<std::string>(xtraN[i])).substr(0,1);
        if (tmpstr == "S" || tmpstr == "s"){
          tmpstr = (as<std::string>(xtraN[i])).substr(1,1);
          if (tmpstr == "0" || tmpstr == "1" || tmpstr == "2" || tmpstr == "3" || tmpstr == "4" ||
              tmpstr == "5" || tmpstr == "6" || tmpstr == "7" || tmpstr == "8" || tmpstr == "9"){
            foundS++;
          }
        }
      }
    }
    if (foundS > usedS){
      warning(_("scaled a compartment that is not defined by the rxode2 model"));
    }
  }
  return ret;
}

#include "rxGlobals.h"

extern bool rxEtTransStrCmpQuiet;
void rxEtSetSensShift(List mv);
// Quiets etTrans string-comparison warnings while in scope; keep the scope to
// one etTransR() call, whose R errors return as C++ exceptions (an Rf_warningcall
// longjmp would skip the destructor)
struct rxEtTransStrCmpQuietGuard {
  bool old;
  rxEtTransStrCmpQuietGuard(bool quiet) : old(rxEtTransStrCmpQuiet) {
    if (quiet) rxEtTransStrCmpQuiet = true;
  }
  ~rxEtTransStrCmpQuietGuard() { rxEtTransStrCmpQuiet = old; }
};

extern std::vector<std::string> rxEtTransStrCmpParams;
SEXP rxStrCmpParamCol(SEXP cur, List mv, std::string par);
// Names the character and factor columns of a 'params' data frame for etTrans
// (rxEtTransStrCmpParams) while in scope
struct rxEtTransStrCmpParamsGuard {
  rxEtTransStrCmpParamsGuard(RObject par) {
    rxEtTransStrCmpParams.clear();
    if (!Rf_inherits(par, "data.frame")) return;
    SEXP nms = Rf_getAttrib(par, R_NamesSymbol);
    for (int i = 0; i < Rf_length(par); ++i) {
      SEXP col = VECTOR_ELT(par, i);
      if (TYPEOF(col) == STRSXP || Rf_isFactor(col)) {
        rxEtTransStrCmpParams.push_back(CHAR(STRING_ELT(nms, i)));
      }
    }
  }
  ~rxEtTransStrCmpParamsGuard() { rxEtTransStrCmpParams.clear(); }
};

rx_globals _globals;
uint64_t rxAdjDataStamp = 0;   // (rxStepRec.h)
// (once per setup, not per solve: identical data set up again give the same stamp)
static void rxStampData() {
  const size_t n = (size_t)_globals.gall_times_n;
  uint64_t h = rxHashDoubles(rxHashStart, _globals.gall_times, n);
  h = rxHashDoubles(rxHashDoubles(h, _globals.gamt, n), _globals.gii, n);
  for (size_t i = 0; i < n; ++i) h = (h ^ (uint64_t)_globals.gevid[i]) * 1099511628211ULL;
  rxAdjDataStamp = h;
}

// The adjoint backward-work arena (src/rxAdjArena.h)
#include "rxAdjArena.h"
thread_local rxAdjArenaState rxAdjTls;
static unsigned _rxAdjWorkGen = 0;
static uint64_t _rxAdjWorkSpills = 0;   // heap requests since the arena was last set
static uint64_t _rxAdjWorkTapes = 0;    // of those, the per-period tapes (always heap)
static int64_t _rxAdjLastPer = 0;       // the last arena set, for rxAdjWorkStats_()
static int _rxAdjLastSlots = 0;
extern "C" void rxAdjWorkSpill(int tape) {
  __atomic_add_fetch(tape ? &_rxAdjWorkTapes : &_rxAdjWorkSpills, (uint64_t)1, __ATOMIC_RELAXED);
}
extern "C" unsigned rxAdjWorkGen(void) { return __atomic_load_n(&_rxAdjWorkGen, __ATOMIC_ACQUIRE); }
extern "C" double *rxAdjWorkSlab(int slot, int64_t *n) {
  *n = 0;
  if (_globals.gAdjWork == NULL || slot < 0 || slot >= _globals.gAdjWorkSlots) return NULL;
  *n = _globals.gAdjWorkPer;
  return _globals.gAdjWork + (int64_t)slot * _globals.gAdjWorkPer;
}
extern "C" int rxAdjWorkOwns(const void *p) {
  const double *d = (const double *)p;
  return _globals.gAdjWork != NULL && d >= _globals.gAdjWork &&
    d < _globals.gAdjWork + (int64_t)_globals.gAdjWorkSlots * _globals.gAdjWorkPer;
}
// Point the arena at `base` (the end of a fresh gsolve), or drop it
extern "C" void rxAdjWorkSet(double *base, int64_t per, int slots) {
  _globals.gAdjWork = (per > 0 && slots > 0) ? base : NULL;
  _globals.gAdjWorkPer = (_globals.gAdjWork != NULL) ? per : 0;
  _globals.gAdjWorkSlots = (_globals.gAdjWork != NULL) ? slots : 0;
  if (base != NULL) {   // a new solve: its own counts
    __atomic_store_n(&_rxAdjWorkSpills, (uint64_t)0, __ATOMIC_RELAXED);
    __atomic_store_n(&_rxAdjWorkTapes, (uint64_t)0, __ATOMIC_RELAXED);
    _rxAdjLastPer = _globals.gAdjWorkPer;
    _rxAdjLastSlots = _globals.gAdjWorkSlots;
  }
  __atomic_add_fetch(&_rxAdjWorkGen, 1u, __ATOMIC_ACQ_REL);
}

//' The adjoint backward-work arena of the last solve
//'
//' Test hook: for the last solve that set up the arena, the doubles per thread
//' slice, the slices, how many requests sized at setup went to the heap because
//' the arena could not serve them (should be 0), and how many period-tape
//' allocations (always heap) there were.
//'
//' @return Named numeric vector \code{perThread}, \code{slots}, \code{spills},
//'   \code{tapes}.
//' @noRd
// [[Rcpp::export]]
NumericVector rxAdjWorkStats_() {
  return NumericVector::create(
    Named("perThread") = (double)_rxAdjLastPer,
    Named("slots") = (double)_rxAdjLastSlots,
    Named("spills") = (double)__atomic_load_n(&_rxAdjWorkSpills, __ATOMIC_RELAXED),
    Named("tapes") = (double)__atomic_load_n(&_rxAdjWorkTapes, __ATOMIC_RELAXED));
}

#include "extraDosing.h"

// ---------------------------------------------------------------------------
// Pre-generated eta buffer accessors (C linkage for rxthreefry.cpp)
// ---------------------------------------------------------------------------
extern "C" {

  // Ensure buffer has at least nsolve*neta doubles. Returns pointer to buffer.
  double* rxEtaPreGetOrAlloc(int nsolve_neta) {
    if (nsolve_neta > _globals.geta_pre_n) {
      free(_globals.geta_pre_alloc);
      _globals.geta_pre_alloc = (double*)malloc((size_t)nsolve_neta * sizeof(double));
      _globals.geta_pre_n     = (_globals.geta_pre_alloc ? nsolve_neta : 0);
    }
    _globals.geta_pre = _globals.geta_pre_alloc;
    return _globals.geta_pre;
  }

  // Return current pre-gen buffer (NULL if not allocated / not active).
  double* rxGetEtaPre(void) { return _globals.geta_pre; }

  // Deactivate: set active pointer to NULL, keep underlying allocation for reuse.
  void rxEtaPreDeactivate(void) { _globals.geta_pre = NULL; }

  // Free buffer and reset counters.
  void rxEtaPreFree(void) {
    free(_globals.geta_pre_alloc);
    _globals.geta_pre_alloc = NULL;
    _globals.geta_pre       = NULL;
    _globals.geta_pre_n     = 0;
  }

  // Number of omega matrices (1 = same for all sims, >1 = per-sim omega).
  int rxGetNOmega(void) { return _globals.nOmega; }

  // True when omega is zero (skip pre-gen).
  int rxIsZeroOmega(void) { return _globals.zeroOmega ? 1 : 0; }

} // extern "C"

// --- Cross-DLL OpenMP thread-id override (Windows static-libgomp fix) --------
// When rxode2's per-individual solve is driven from an EXTERNAL OpenMP team
// (e.g. nlmixr2est's FOCEi innerOpt), rxode2's own statically-linked libgomp
// returns omp_get_thread_num()==0 for every foreign thread, collapsing all
// per-thread buffers (LSODA ctx pool, glhs, gon, tol arrays, ...) onto slot 0
// -> concurrent writes / lsoda_free -> heap corruption (Windows segment heap;
// benign on Linux's single shared libgomp).  The external driver supplies the
// correct per-thread id via setRxThreadId(); when set (>=0) rxode2 uses it
// instead of omp_get_thread_num().  thread_local is compiler TLS (per-OS-
// thread), so the same OS thread that sets the id also runs the solve.  Inside
// rxode2's own par_solve the override stays -1 and omp_get_thread_num()
// (correct within rxode2's own team) is used.
static thread_local int _rxThreadIdOverride = -1;
extern "C" void setRxThreadId(int id) { _rxThreadIdOverride = id; }
extern "C" int getRxThreadId(void) { return _rxThreadIdOverride; }

// Test hook: setRxThreadId() and getRxThreadId() called through the pointer
// table's slots 65 and 99, as a package linking to rxode2 calls them; returns
// the ids read after setting 5 and then -1
extern "C" SEXP _rxTestThreadIdSlots(SEXP ptrs) {
  void (*set)(int) = (void (*)(int)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 65));
  int (*get)(void) = (int (*)(void)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 99));
  int old = get();
  set(5);
  int a = get();
  set(-1);
  int b = get();
  set(old);
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 2));
  INTEGER(ret)[0] = a;
  INTEGER(ret)[1] = b;
  return ret;
}
// Test hooks: rxode2AdjCheckSet() and rxode2AdjCheckStat() called through the pointer table's slots 138 and 139, as a
// package linking to rxode2 calls them.  Set: tan (nE x nB, column-major) and par, or both NULL to clear the check
// information.  Stat: list(n = the subjects that needed the check, status = the per-subject outcome).
extern "C" SEXP _rxTestAdjCheckSet(SEXP ptrs, SEXP tan, SEXP par) {
  void (*set)(const int *, const int *, int, int) = (void (*)(const int *, const int *, int, int)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 138));
  if (Rf_isNull(tan) || Rf_isNull(par)) {
    set(NULL, NULL, 0, 0);
  } else {
    const int nE = Rf_length(par);
    set(INTEGER(tan), INTEGER(par), nE, nE > 0 ? Rf_length(tan) / nE : 0);
  }
  return R_NilValue;
}
extern "C" SEXP _rxTestAdjCheckStat(SEXP ptrs, SEXP nsub) {
  int (*stat)(int, int *) = (int (*)(int, int *)) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 139));
  const int n = Rf_asInteger(nsub);
  rxProtect rx_protect;
  SEXP st = rx_protect.protect(Rf_allocVector(INTSXP, n > 0 ? n : 0));
  SEXP nn = rx_protect.protect(Rf_allocVector(INTSXP, 1));
  INTEGER(nn)[0] = stat(n, INTEGER(st));
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(ret, 0, nn);
  SET_VECTOR_ELT(ret, 1, st);
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(nm, 0, Rf_mkChar("n"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("status"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  return ret;
}
// This thread's id: the external driver's override, else OpenMP's.  The
// override is thread_local in a dlopen()ed library, so each read calls
// __tls_get_addr, which glibc can send down its slow path for the rest of the
// session once a later library with thread-local storage is loaded; per-subject
// setup reads it once (_setIndPointersByThread).
static inline int _rxTidRaw(void) {
  int t = _rxThreadIdOverride;
  if (t < 0) t = omp_get_thread_num();
  return t;
}

// rx_get_thread(mx) (rxomp.h) of an id already read
static inline int _rxTidMx(int t, int mx) {
  if (t < 0) return 0;
  if (t < mx) return t;
  return (mx > 0) ? mx - 1 : 0;
}

static inline int _rxTidOf(int t) {
  if (t < 0) return 0;
  // Every `_globals` per-thread slice is sized by op->cores, recorded in
  // nInfusionRateThreads when they are allocated, and op->cores is the
  // CONTRACT: no caller may run a team wider than the count it set.  So `t >=
  // mx` cannot happen in a correct caller, and the clamp is a backstop, not a
  // supported mode -- see the longer note on rx_get_thread() in rxomp.h.
  //
  // Clamping rather than letting it through, for the reason given there: a
  // thread id at or past the count indexes out of bounds, and gInfusionRate[]
  // is an array of pointers, so it yields a garbage pointer (a NULL there
  // segfaults in iniSubject) while the flat arrays (gon, gTlastS,
  // gatol2Thread, ...) are silently overrun.
  int mx = _globals.nInfusionRateThreads;
  if (mx <= 0) return 0;
  return (t < mx) ? t : mx - 1;
}

static inline int _rxTid(void) {
  return _rxTidOf(_rxTidRaw());
}

// The thread's slice of the subject-level model values (#1726); the values are
// keyed on the parameters they read, so a thread's subjects can share it.
static inline void rxSubjConstPoint(rx_solving_options_ind *ind, int nSubjConst, int t) {
  if (ind->subjConstUser != NULL) {
    // the caller's block for the model it runs (rxSetIndCache)
    ind->subjConst = ind->subjConstUser;
    ind->subjConstN = ind->subjConstUserN;
    ind->subjConstI = ind->subjConstUserI;
    return;
  }
  if (_globals.gSubjConst == NULL || _globals.gSubjConstI == NULL || nSubjConst <= 0) {
    ind->subjConst = NULL;
    ind->subjConstN = 0;
    ind->subjConstI = NULL;
    return;
  }
  ind->subjConst = _globals.gSubjConst + (int64_t)nSubjConst * t;
  ind->subjConstN = nSubjConst;
  ind->subjConstI = _globals.gSubjConstI + (int64_t)RX_SC_IHEAD * t;
}

static inline double *getLinCmtSaveThread(int t) {
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  return _globals.gLinSave + (op->numLinSens+op->numLin)*t;
}

static inline double *getLinCmtDummyThread(int t) {
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  return _globals.gLinDummy + (op->neq)*t;
}

static inline double *getAlagFamilyPointerFromThreadId(double *ptr, int t) {
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  return ptr + (op->neq + op->extraCmt)*t;
}

static inline double *getInfusionRateThread(int t) {
  return _globals.gInfusionRate[t];
}

static inline double *getTlastSThread(int t) {
  return getAlagFamilyPointerFromThreadId(_globals.gTlastS, t);
}

static inline double *getTfirstSThread(int t) {
  return getAlagFamilyPointerFromThreadId(_globals.gTfirstS, t);
}

static inline double *getCurDoseSThread(int t) {
  return getAlagFamilyPointerFromThreadId(_globals.gCurDoseS, t);
}

extern rx_solving_options_ind **inds_threadCur;
extern int inds_threadCurN;
extern rx_solving_options_ind **inds_threadSubj;
extern int inds_threadSubjN;

// The individual this thread is currently solving, or NULL between solves.
static inline rx_solving_options_ind **curIndSlotT(int _t) {
  if (inds_threadCur == NULL) return NULL;
  if (_t < 0 || _t >= inds_threadCurN) return NULL;
  return inds_threadCur + _t;
}

static inline rx_solving_options_ind **curIndSlot(rx_solving_options *op) {
  return curIndSlotT(rx_get_thread(op->cores));
}

// Point this individual at the scratch belonging to the thread solving it.
// Called from iniSubject(), so once per subject per thread.
//
// Everything indexed by rx_get_thread()/_rxTid() below is exclusive to one
// thread ONLY because op->cores bounds the team -- that is the contract, and
// the pools are sized to it.  Two threads landing on one slot would share the
// infusion rates, the pending and ignored dose arrays, `gon` and `solveLast`,
// which is the integration's own state and not something a lock here could
// paper over.  If you are tempted to widen a team past op->cores, this is what
// breaks; raise op->cores instead.
// The subject's thread slot (pointer-table slot 117): 1 + the slot it was last
// set up on, 0 = none.  For code called per record in another package (eg
// linCmt() in rxode2lincmt) to index its per-thread pools without reading the
// thread id, which is thread-local storage.
extern "C" int rxode2IndSolveThread(rx_solving_options_ind *ind) {
  return ind->solveThread;
}

// The linCmt() carry fields rxode2lincmt reads (pointer-table slots
// 118-120), as accessors rather than host-table rows so a released rxode2
// still compiles against rxode2lincmt's headers
extern "C" int rxode2IndNAllTimes(rx_solving_options_ind *ind) {
  return ind->n_all_times;
}

extern "C" int rxode2OpNumLinCarry(rx_solving_options *op) {
  return op->numLinCarry;
}

extern "C" int *rxode2IndLinCmtCarryRow(rx_solving_options_ind *ind) {
  return &ind->linCmtCarryRow;
}

// the subject's evaluated initial amounts of the linCmt() blocks (pointer-table slot 121, read by
// rxode2lincmt: its host.c LC_RXODE2_PTR_IND_LIN_CMT_INI)
extern "C" double *rxode2IndLinCmtIni(rx_solving_options_ind *ind) {
  return ind->linCmtIni;
}

extern thread_local double *rxPeerLhsTls;

extern "C" void _setIndPointersByThread(rx_solving_options_ind *ind) {
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  // the thread id, read once (see _rxTidRaw()): _tg is rx_get_thread(op->cores)
  // and t is _rxTid()
  int _raw = _rxTidRaw();
  int _tg = _rxTidMx(_raw, op->cores);
  int t = _rxTidOf(_raw);
  ind->solveThread = _tg + 1;
  inds_thread[_tg] = *ind;
  // the random-number helpers read the subject itself through this slot
  int _tSubj = _tg;
  if (_tSubj < inds_threadSubjN) inds_threadSubj[_tSubj] = ind;
  // ... and the individual itself, for writes that have to reach the subject
  // rather than the copy (atolRtolFactorC_'s sticky tolerance factor).
  rx_solving_options_ind **_cur = curIndSlotT(_tg);
  if (_cur != NULL) *_cur = ind;
  int ncmt = (op->neq + op->extraCmt);
  if (ncmt) {
    ind->InfusionRate = getInfusionRateThread(t);
    ind->tlastS = getTlastSThread(t);
    ind->tfirstS = getTfirstSThread(t);
    ind->curDoseS = getCurDoseSThread(t);
    ind->linCmtSave = getLinCmtSaveThread(t);
    ind->linCmtDummy = getLinCmtDummyThread(t);

    ind->ignoredDoses = _globals.ignoredDoses[t];
    ind->ignoredDosesN = &(_globals.nIgnoredDoses[t]);
    ind->ignoredDosesN[0] = 0; // reset
    ind->ignoredDosesAllocN = &(_globals.nAllocIgnoredDoses[t]);

    ind->pendingDoses = _globals.pendingDoses[t];
    ind->pendingDosesN = &(_globals.nPendingDoses[t]);
    ind->pendingDosesN[0] = 0; // reset
    ind->pendingDosesAllocN = &(_globals.nAllocPendingDoses[t]);

    ind->extraDoseN = &(_globals.extraDoseN[t]);
    ind->extraDoseN[0] = 0; //reset
    ind->extraDoseAllocN = &(_globals.extraDoseAllocN[t]);
    ind->extraDoseTimeIdx = _globals.extraDoseTimeIdx[t];
    ind->extraDoseTime = _globals.extraDoseTime[t];
    ind->extraDoseEvid = _globals.extraDoseEvid[t];
    ind->extraDoseDose = _globals.extraDoseDose[t];
    ind->idxExtra = 0;
    ind->extraSorted = 0;

    ind->on = _globals.gon + ncmt*t;
    ind->solveSave = _globals.gSolveSave + op->neq*t;
    ind->solveLast = _globals.gSolveLast + op->neq*t;
    ind->solveLast2 = _globals.gSolveLast2 + op->neq*t;
    ind->esPendingJump = _globals.gEsPendingJump + op->neq*t;
  } else {
    ind->InfusionRate = NULL;
    ind->tlastS = NULL;
    ind->tfirstS = NULL;
    ind->curDoseS = NULL;
    ind->on = NULL;
    ind->solveSave = NULL;
    ind->solveLast = NULL;
    ind->solveLast2 = NULL;
    ind->esPendingJump = NULL;
    ind->linCmtSave = NULL;
  }
  if (rx->nMtime > 0) {
    ind->mtime0 = _globals.gmtime0 + rx->nMtime * t;
  } else {
    ind->mtime0 = NULL;
  }
  if (!ind->indOwnAlloc) {
    ind->timeThread = _globals.timeThread + rx->maxAllTimes*t;
  }
  ind->llikSave = _globals.gLlikSave + op->nLlik*rxLlikSaveSize*t;
  // a peer wider than the pool is solved on its own lhs row (ind_solve_peer(), par_solve.cpp)
  ind->lhs = rxPeerLhsTls != NULL ? rxPeerLhsTls : _globals.glhs+op->nlhs*t;
  rxSubjConstPoint(ind, rx->nSubjConst, t);
  // Point the individual's tolerance arrays at the current thread's
  // slice.  iniSubject() will then multiply them by ind->tolFactor to
  // apply any sticky loosening.  No conditional needed here: tolFactor
  // is always valid (set to 1.0 by setupRxInd() on first allocation).
  ind->atol2  = _globals.gatol2Thread  + op->neq * t;
  ind->rtol2  = _globals.grtol2Thread  + op->neq * t;
  ind->ssAtol = _globals.gssAtolThread + op->neq * t;
  ind->ssRtol = _globals.gssRtolThread + op->neq * t;
}

extern "C" void setZeroMatrix(int which) {
  switch(which){
  case 1:
    _globals.zeroTheta = true;
    break;
  case 2:
    _globals.zeroOmega = true;
    break;
  case 3:
    _globals.zeroSigma = true;
    break;
  }
}

double maxAtolRtolFactor = 0.1;
// the model's d/dt() reads time (flags["timeDep"]; 1 for models built
// before the flag): ros54p evaluates df/dt only then or with a covariate
// changing over the interval
extern "C" int rxModelTimeDep = 1;
// ... and reads the clock (flags["clockDep"]): delay() alone does not
extern "C" int rxModelClockDep = 1;
// (both 1 for a model built before the flags)
static void rxModelTimeSet(SEXP flags) {
  const int n = Rf_length(flags);
  rxModelTimeDep = n > RxMvFlag_timeDep ? INTEGER(flags)[RxMvFlag_timeDep] : 1;
  rxModelClockDep = n > RxMvFlag_clockDep ? INTEGER(flags)[RxMvFlag_clockDep] : rxModelTimeDep;
}
// the model's d/dt() reads lag()/diff()/... (flags["histRec"]), which steps at
// every record: the lsoda-family solvers stop and restart at each one
extern "C" int rxModelHistRec = 0;
// the model can push events (flags["evid_"]: evid_(), bolus(), infuse(), ...);
// 1 until a solve sets it, so updateSolve() keeps its push state then
extern "C" int rxModelEvidPush = 1;
extern "C" void rxLhsStoreReset(void);
extern "C" int rxGpuSolveClaim(const char *key);
extern "C" int rxGpuSolveSlots(void);
extern "C" void rxGpuSolveOneThread(void);
extern "C" void rxGpuSolveWorkers(int n);

// Upper bound for a subject's accumulated tolerance MULTIPLIER.
// `maxAtolRtolFactor` bounds the resulting tolerance, not the multiplier, and
// iniSubject() applies that bound when it scales the base tolerances; this only
// keeps repeated atolRtolFactorC_() calls from running the factor to infinity.
#define maxTolFactor 1e12

//[[Rcpp::interfaces(cpp)]]
//[[Rcpp::export]]
void atolRtolFactor_(double factor) {
  // this is NOT thread safe and is intended for backward compatibility only.
  // it will eventually go away but nlmixr2est 5.0 needs this interface.
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  for (int i = op->neq;i--;){
    _globals.grtol2[i] = min2(_globals.grtol2[i]*factor, maxAtolRtolFactor);
    _globals.gatol2[i] = min2(_globals.gatol2[i]*factor, maxAtolRtolFactor);
  }
  op->ATOL = min2(op->ATOL*factor, maxAtolRtolFactor);
  op->RTOL = min2(op->RTOL*factor, maxAtolRtolFactor);
}

extern "C" void atolRtolFactorC_(double factor) {
  rx_solve *rx = getRxSolve_();
  rx_solving_options *op = rx->op;

  // Modify only the current thread's tolerance arrays -- fully thread-safe,
  // no critical section needed because each thread has its own slice.
  int _threadId = _rxTid();
  double *_atol2  = _globals.gatol2Thread  + op->neq * _threadId;
  double *_rtol2  = _globals.grtol2Thread  + op->neq * _threadId;
  double *_ssAtol = _globals.gssAtolThread + op->neq * _threadId;
  double *_ssRtol = _globals.gssRtolThread + op->neq * _threadId;

  for (int _i = op->neq; _i--;) {
    _atol2[_i]  = min2(_atol2[_i]  * factor, maxAtolRtolFactor);
    _rtol2[_i]  = min2(_rtol2[_i]  * factor, maxAtolRtolFactor);
    if (_rxSsHold.empty() || !_rxSsHold[_i]) {
      _ssAtol[_i] = min2(_ssAtol[_i] * factor, maxAtolRtolFactor);
    }
    _ssRtol[_i] = min2(_ssRtol[_i] * factor, maxAtolRtolFactor);
  }

  // Persist the cumulative factor on the individual being solved so that
  // iniSubject() reapplies it on every re-solve.  It has to be the individual
  // itself, not `inds_thread[]`, which is a copy: a factor written there is
  // lost when the next subject overwrites the slot.  Note this is a
  // multiplier, so it is bounded by maxTolFactor and not by
  // maxAtolRtolFactor (which bounds the tolerance iniSubject() derives).
  rx_solving_options_ind **_cur = curIndSlot(op);
  rx_solving_options_ind *_ind = (_cur == NULL) ? NULL : *_cur;
  if (_ind != NULL) {
    _ind->tolFactor = min2(_ind->tolFactor * factor, maxTolFactor);
  }
  // Note: op->ATOL and op->RTOL are deliberately NOT modified here to
  // avoid races between threads sharing the op structure.
}

extern "C" double * getAol(int n, double atol){
  return _globals.gatol2;
}

extern "C" double * getRol(int n, double rtol) {
  return _globals.grtol2;
}

extern "C" const int *rxSsHoldMask(void) {
  return _rxSsHold.empty() ? NULL : _rxSsHold.data();
}

static inline void rxSsHoldAtol(double *ssAtol, int neq) {
  int n = min2(neq, (int)_rxSsHold.size());
  for (int k = 0; k < n; ++k) {
    if (_rxSsHold[k]) ssAtol[k] = R_PosInf;
  }
}

// The compartment a state belongs to: its own name, or for a sensitivity
// rx__sens_<cmt>_BY_<par>__ the state cmt (either may contain _BY_) whose
// <par> has a sensitivity for the most states, as a sensitivity parameter has
// one for every state; the longest such cmt on a tie
static inline std::string rxSsHoldCmt(const std::string &cur,
                                      const std::vector<std::string> &base,
                                      const std::unordered_set<std::string> &all) {
  if (cur.compare(0, 9, "rx__sens_") != 0 || cur.size() < 11 ||
      cur.compare(cur.size() - 2, 2, "__") != 0) {
    return cur;
  }
  std::string best = cur;
  size_t bestN = 0, bestScore = 0;
  for (const std::string &s : base) {
    std::string pre = "rx__sens_" + s + "_BY_";
    if (cur.size() <= pre.size() + 2 || cur.compare(0, pre.size(), pre) != 0) {
      continue;
    }
    std::string par = cur.substr(pre.size(), cur.size() - pre.size() - 2);
    size_t score = 0;
    for (const std::string &s2 : base) {
      score += all.count("rx__sens_" + s2 + "_BY_" + par + "__");
    }
    if (score > bestScore || (score == bestScore && s.size() > bestN)) {
      best = s;
      bestN = s.size();
      bestScore = score;
    }
  }
  return best;
}

// Check the compartments ssCmt names and collect them in `named`; returns an
// error message, or "" when they are fine
static std::string rxSsHoldNamed(const CharacterVector &ssCmt,
                                 const CharacterVector &state, int nState,
                                 bool neg, int linB, int linE,
                                 std::vector<std::string> &named) {
  for (int j = 0; j < ssCmt.size(); ++j) {
    std::string cur = (std::string)ssCmt[j];
    if (neg) cur = cur.substr(1);
    if (cur.compare(0, 9, "rx__sens_") == 0) {
      return "'ssCmt' names compartments, not sensitivities like '" + cur + "'";
    }
    int k = 0;
    while (k < nState && (std::string)state[k] != cur) k++;
    if (k == nState) {
      return "'ssCmt' names '" + cur + "', which is not a compartment of the model";
    }
    if (neg && k >= linB && k < linE) {
      return "'ssCmt' cannot leave out the linCmt() compartment '" + cur + "'";
    }
    named.push_back(cur);
  }
  return "";
}

// The model's states (`all`) and those that are not sensitivities (`base`)
static void rxSsHoldStates(const CharacterVector &state, int nState,
                           std::vector<std::string> &base,
                           std::unordered_set<std::string> &all) {
  for (int k = 0; k < nState; ++k) {
    std::string cur = (std::string)state[k];
    all.insert(cur);
    if (cur.compare(0, 9, "rx__sens_") != 0) base.push_back(cur);
  }
}

// Whether state `cur` (not in the linCmt() block) is held during steady state
static inline bool rxSsHoldState(const std::string &cur, bool neg, bool isNamed) {
  // the positive form leaves out only the model's own compartments and their
  // sensitivities
  if (!neg && !isNamed && cur.compare(0, 4, "rx__") == 0 &&
      cur.compare(0, 9, "rx__sens_") != 0) {
    return false;
  }
  return neg ? isNamed : !isNamed;
}

// Build _rxSsHold from rxControl(ssCmt=) and the model's states; returns an
// error message, or "" when ssCmt is fine
static std::string rxSsHoldSetup(const List &rxControl, const List &mv,
                                 rx_solving_options *op) {
  _rxSsHold.clear();
  if (Rf_length(rxControl) <= Rxc_ssCmt || Rf_isNull(rxControl[Rxc_ssCmt]) ||
      mv.size() <= RxMv_state) {
    return "";
  }
  CharacterVector ssCmt = rxControl[Rxc_ssCmt];
  CharacterVector state = mv[RxMv_state];
  int nState = min2((int)state.size(), op->neq);
  std::vector<std::string> base;
  std::unordered_set<std::string> all;
  rxSsHoldStates(state, nState, base, all);
  int linB = op->linOffset, linE = op->linOffset + op->numLin + op->numLinSens;
  bool neg = ssCmt.size() > 0 && ((std::string)ssCmt[0]).compare(0, 1, "-") == 0;
  std::vector<std::string> named;
  std::string err = rxSsHoldNamed(ssCmt, state, nState, neg, linB, linE, named);
  if (!err.empty()) return err;
  std::vector<int> hold(op->neq, 0);
  bool any = false;
  for (int k = 0; k < nState; ++k) {
    std::string cur = (std::string)state[k];
    std::string cmt = rxSsHoldCmt(cur, base, all);
    bool isNamed = std::find(named.begin(), named.end(), cmt) != named.end();
    if (k >= linB && k < linE) {
      // the linCmt() block is always advanced, so it has to be named
      if (!neg && !isNamed && cur.compare(0, 4, "rx__") != 0) {
        return "'ssCmt' has to name the linCmt() compartment '" + cur + "'";
      }
      continue;
    }
    hold[k] = rxSsHoldState(cur, neg, isNamed);
    any = any || hold[k];
  }
  if (any) _rxSsHold.swap(hold);
  return "";
}

// Set the current solve's ODE absolute/relative tolerances to exact values (all
// compartments and threads), clearing any sticky per-subject loosening.  Used by
// downstream packages to tighten the covariance-step solves; pair with
// rxGetSolveAtolRtol to save and restore.
extern "C" void rxSetSolveAtolRtol(double atol, double rtol) {
  rx_solve* rx = getRxSolve_();
  if (rx == NULL) return;
  rx_solving_options* op = rx->op;
  if (op == NULL) return;
  int neq = op->neq;
  op->ATOL = atol;
  op->RTOL = rtol;
  for (int i = neq; i--;) {
    _globals.gatol2[i]  = atol;
    _globals.grtol2[i]  = rtol;
    _globals.gssAtol[i] = atol;
    _globals.gssRtol[i] = rtol;
  }
  int cores = op->cores;
  for (int t = 0; t < cores; t++) {
    double *a  = _globals.gatol2Thread  + neq*t;
    double *r  = _globals.grtol2Thread  + neq*t;
    double *sa = _globals.gssAtolThread + neq*t;
    double *sr = _globals.gssRtolThread + neq*t;
    for (int i = neq; i--;) { a[i]=atol; r[i]=rtol; sa[i]=atol; sr[i]=rtol; }
    rxSsHoldAtol(sa, neq);
  }
  rxSsHoldAtol(_globals.gssAtol, neq);
  uint32_t nall = rx->nsub*rx->nsim;
  for (uint32_t s = 0; s < nall; s++) rx->subjects[s].tolFactor = 1.0;
}

// Report the current solve's base ODE absolute/relative tolerances (op->ATOL/RTOL).
extern "C" void rxGetSolveAtolRtol(double *atol, double *rtol) {
  rx_solve* rx = getRxSolve_();
  if (rx == NULL || rx->op == NULL) { *atol = NA_REAL; *rtol = NA_REAL; return; }
  *atol = rx->op->ATOL;
  *rtol = rx->op->RTOL;
}
// This sets up the constant covariates if ev1 is rxEtTran
static inline void gparsCovSetupConstant(RObject &ev1, int npars){
  if (rxIs(ev1, "rxEtTran")) {
    rx_solve* rx = getRxSolve_();
    CharacterVector tmpCls = ev1.attr("class");
    List envCls = tmpCls.attr(".rxode2.lst");
    NumericMatrix iniPars = envCls[RxTrans_pars];
    SEXP homGroupsS = Rf_getAttrib(ev1, Rf_install("rxHomGroups"));
    // Copy the pre-filled covariates into the parameter values.
    for (int j = (int)rx->nsim; j--; ){
      double *cur = &_globals.gpars[0] + (int)rx->nsub * npars * j;
      if (!Rf_isNull(homGroupsS)) {
        List homGroups = as<List>(homGroupsS);
        int outCol = 0;
        for (int hg = 0; hg < homGroups.size(); ++hg) {
          IntegerVector ids = as<IntegerVector>(homGroups[hg]);
          for (int rid = 0; rid < ids.size(); ++rid, ++outCol) {
            for (int p = 0; p < npars; ++p) {
              cur[outCol * npars + p] = iniPars(p, hg);
            }
          }
        }
      } else {
        std::copy(iniPars.begin(), iniPars.end(), cur);
      }
    }
    IntegerVector parPos = envCls["covParPos0"];
    std::copy(parPos.begin(), parPos.end(), &_globals.gParPos2[0]);
    rx->nCov0 = parPos.size();
    rx->cov0 = _globals.gParPos2;
  }
}
void gparsCovSetup(int npars, int nPopPar, uint32_t nsub, RObject ev1,rx_solve* rx){
  if (_globals.gpars != NULL) free(_globals.gpars);
  _globals.gpars = (double*)calloc(npars*max2(nsub, nPopPar), sizeof(double));
  if (_globals.gpars == NULL){
    rxSolveFree();
    stop(_("could not allocate memory for solving parameters"));
  }
  // Fill the parameters with NA.
  // std::fill_n(&_globals.gpars[0], npars*nPopPar, NA_REAL);
  gparsCovSetupConstant(ev1, npars);
}

double *_rxGetErrs = NULL;
void rxFreeErrs(){
  free(_rxGetErrs);
  _rxGetErrs=NULL;
}

static void rxAllocInd(rx_solving_options_ind *ind, rx_solving_options *op) {
  int nat = ind->n_all_times;
  int nd  = ind->ndoses;

  // dose, ii, all_times, evid indexed by ALL event indices (0..n_all_times-1).
  // Allocate nat+1 elements so that the [idx+1] "plus-one" macros
  // (setDoseP1, getDoseP1, setAllTimesP1, getAllTimesP1, getEvidP1) are always
  // within bounds even when idx == nat-1.  The guard element is zero-initialised
  // and must never be written with a meaningful value.
  double *newDose  = nat > 0 ? (double*)calloc(nat + 1, sizeof(double)) : NULL;
  double *newIi    = nat > 0 ? (double*)calloc(nat + 1, sizeof(double)) : NULL;
  double *newAT    = nat > 0 ? (double*)calloc(nat + 1, sizeof(double)) : NULL;
  // Allocate solve with EVID_EXTRA_SIZE extra event slots so that _rxPushDose
  // can grow n_all_times by up to EVID_EXTRA_SIZE without OOB in the solve loop.
  // updateSolve() will realloc further if needed (safe there -- between ODE steps).
  int solveN = nat + EVID_EXTRA_SIZE;
  double *newSolve = (double*)calloc((int64_t)op->neq * solveN, sizeof(double));
  // Extended ownership: evid, ix (sortInd re-initialises), timeThread (sortInd fills), idose
  // evid also gets +1 guard element for getEvidP1.
  int    *newEvid  = nat > 0 ? (int*)   calloc(nat + 1, sizeof(int))   : NULL;
  // ix and timeThread get +1 guard so any accidental [nat] access doesn't corrupt
  // adjacent heap metadata.  idose gets +1 for the same reason.
  int    *newIx    = nat > 0 ? (int*)   calloc(nat + 1, sizeof(int))   : NULL;
  double *newTT    = nat > 0 ? (double*)calloc(nat + 1, sizeof(double)): NULL;
  int    *newIdose = nd  > 0 ? (int*)   calloc(nd  + 1, sizeof(int))   : NULL;

  if ((nat > 0 && (!newDose || !newIi || !newAT || !newEvid || !newIx || !newTT)) ||
      !newSolve || (nd > 0 && !newIdose)) {
    free(newDose); free(newIi); free(newAT); free(newSolve);
    free(newEvid); free(newIx); free(newTT); free(newIdose);
    rxSolveFree();
    (Rf_error)(_("cannot allocate per-individual memory"));
  }
  if (nat > 0) {
    memcpy(newDose, ind->dose,      nat * sizeof(double));
    memcpy(newIi,   ind->ii,        nat * sizeof(double));
    memcpy(newAT,   ind->all_times, nat * sizeof(double));
    memcpy(newEvid, ind->evid,      nat * sizeof(int));
    // ix and timeThread: sortInd re-initialises both; no copy needed
    // guard elements [nat] remain zero from calloc
  }
  if (nd > 0) {
    memcpy(newIdose, ind->idose, nd * sizeof(int));
  }

  ind->dose           = newDose;
  ind->ii             = newIi;
  ind->all_times      = newAT;
  ind->solve          = newSolve;
  ind->evid           = newEvid;
  ind->ix             = newIx;
  ind->timeThread     = newTT;
  ind->idose          = newIdose;
  ind->indOwnAlloc    = 1;
  ind->indOwnAllocN   = nat;
  ind->solveAllocN    = solveN;
  ind->idoseOwnAllocN = nd;
}

// whether the data have a modeled rate()/dur() dose
static bool rxModeledDoseRecords(const int *evid, int64_t n) {
  for (int64_t i = 0; i < n; ++i) {
    int wh, cmt, wh100, whI, wh0;
    getWh(evid[i], &wh, &cmt, &wh100, &whI, &wh0);
    if (whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON) return true;
  }
  return false;
}

// Records in one simulation's block of own copies: each subject has a guard
// element after its records, as rxAllocInd() gives it for the [idx+1] macros
static inline int64_t rxOwnBlockN(const rx_solve *rx) {
  return (int64_t)rx->nall + rx->nsub;
}

// Room for the own dose and time records of the subjects that would share them:
// one block per simulation after the first, and one for the first
// when its subjects share too.  false: none needed (rxAllocInd() copies them all
// when op->indOwnAlloc)
static bool rxOwnRecordsAlloc(rx_solve *rx, rx_solving_options *op, bool sharedSim0) {
  free(_globals.gall_timesS);
  _globals.gall_timesS = _globals.gamtS = NULL;
  int64_t blocks = (int64_t)rx->nsim - 1 + (sharedSim0 ? 1 : 0);
  if (op->indOwnAlloc || blocks <= 0 ||
      !rxModeledDoseRecords(_globals.gevid, _globals.gall_times_n)) return false;
  _globals.gall_timesS = (double*)rxMemCalloc(gall_timesS, 2*blocks*rxOwnBlockN(rx), sizeof(double));
  if (_globals.gall_timesS == NULL) {
    rxSolveFree();
    stop(_("ran out of memory")); // C++ callers: no longjmp past their objects
  }
  _globals.gamtS = _globals.gall_timesS + blocks*rxOwnBlockN(rx);
  return true;
}

static void rxOwnDoseRecords(rx_solving_options_ind *ind, int64_t at) {
  std::copy(ind->all_times, ind->all_times + ind->n_all_times, _globals.gall_timesS + at);
  std::copy(ind->dose, ind->dose + ind->n_all_times, _globals.gamtS + at);
  ind->all_times = _globals.gall_timesS + at;
  ind->dose = _globals.gamtS + at;
}

static void rxFreeInd(rx_solving_options_ind *ind) {
  if (ind->indOwnAlloc) {
    free(ind->dose);       ind->dose = NULL;
    free(ind->ii);         ind->ii = NULL;
    free(ind->all_times);  ind->all_times = NULL;
    free(ind->solve);      ind->solve = NULL;
    free(ind->evid);       ind->evid = NULL;
    free(ind->ix);         ind->ix = NULL;
    free(ind->timeThread); ind->timeThread = NULL;
    free(ind->idose);      ind->idose = NULL;
    ind->indOwnAlloc = 0;
  }
  // The delay() dense history is allocated by the solver (rxDelayHistSlot) and
  // kept after the solve so the output data frame's lhs recalculation can still
  // interpolate delayed states; it is released here with the subject.
  free(ind->delayHist);
  ind->delayHist = NULL;
  ind->delayHistCap = 0;
  ind->delayHistStride = 0;
  ind->delayHistNeq = 0;
  ind->delayHistN = 0;
  ind->delayHistOn = 0;
  free(ind->delayIni);
  ind->delayIni = NULL;
  ind->delayIniCap = 0;
  ind->delayIniN = 0;
  free(ind->infDurOn);
  ind->infDurOn = NULL;
  ind->infDurOnCap = 0;
  ind->infDurOnN = 0;
  ind->infDurOnKey = 0;
  ind->ssFOff = 0.0;
  ind->ssFLag = 0;
  free(ind->esTlS);
  ind->esTlS = NULL;
  ind->esTlSCap = 0;
  free(ind->lagY);
  ind->lagY = NULL;
  free(ind->lagYRaw);
  ind->lagYRaw = NULL;
  ind->lagYN = 0;
  ind->lagYCap = 0;
  // linCmtB()'s rate / per-origin histories (kept after the solve like
  // delayHist above) and its per-individual carried state are allocated in
  // rxode2lincmt, so they are freed there too.
  _p_linCmtFreeInd(ind);
  _p_linCmtBindFree(ind);
  rxDrawTapeFree(ind);
}

extern "C" void gFree(){
  // Note: per-individual arrays (indOwnAlloc) are freed in rxSolveFree()
  // before gFree() is called, where inds_global is still valid.
  // Free per-thread InfusionRate (independently allocated)
  if (_globals.gInfusionRate != NULL) {
    for (int _t = 0; _t < _globals.nInfusionRateThreads; _t++) {
      if (_globals.gInfusionRate[_t] != NULL) free(_globals.gInfusionRate[_t]);
    }
    free(_globals.gInfusionRate);
    _globals.gInfusionRate = NULL;
  }
  if (_globals.gInfusionRateN != NULL) {
    free(_globals.gInfusionRateN);
    _globals.gInfusionRateN = NULL;
  }
  _globals.nInfusionRateThreads = 0;
  // Free cov_sample
  if (_globals.gSampleCov!=NULL) free(_globals.gSampleCov);
  _globals.gSampleCov=NULL;
  if (_globals.gsolve != NULL) free(_globals.gsolve);
  _globals.gsolve=NULL;
  _globals.gSubjConst=NULL;
  _globals.gSubjConstI=NULL;
  rxAdjWorkSet(NULL, 0, 0);
  if (_globals.gon != NULL) free(_globals.gon);
  _globals.gon=NULL;
  if (_globals.gpars != NULL) free(_globals.gpars);
  _globals.gpars=NULL;
  if (_globals.gParPos != NULL) free(_globals.gParPos);
  _globals.gParPos=NULL;
  // gParPos2, gsvar, govar are sub-pointers within gParPos slab; null after free
  _globals.gParPos2=NULL;
  _globals.gsvar=NULL;
  _globals.govar=NULL;
  if (_globals.gevid != NULL) free(_globals.gevid);
  _globals.gevid=NULL;
  _globals.gevid_dfN = 0;
  if (_globals.ginfPair != NULL) free(_globals.ginfPair);
  _globals.ginfPair=NULL;
  if (_globals.gpkSkip != NULL) free(_globals.gpkSkip);
  _globals.gpkSkip=NULL;
  if (_globals.gdoseRow != NULL) free(_globals.gdoseRow);
  _globals.gdoseRow=NULL;
  if (_globals.gaddlParent != NULL) free(_globals.gaddlParent);
  _globals.gaddlParent=NULL;
  if (_globals.gall_times != NULL) free(_globals.gall_times);
  _globals.gall_times=NULL;
  _globals.gall_times_n = 0;
  rxSplineCovFree();
  if (_globals.gcov != NULL) free(_globals.gcov);
  _globals.gcov=NULL;
  if (_rxGetErrs != NULL) free(_rxGetErrs);
  _rxGetErrs=NULL;
  if (_globals.gdelayState != NULL) { R_Free(_globals.gdelayState); _globals.gdelayState = NULL; }
  if (_globals.gdelayCol != NULL) { R_Free(_globals.gdelayCol); _globals.gdelayCol = NULL; }
  if (_globals.galagCmt != NULL) { R_Free(_globals.galagCmt); _globals.galagCmt = NULL; }
  _globals.galagCmtN = 0;
  _globals.alloc = false;
}

extern "C" double *rxGetErrs(){
  getRxModels();
  if (_rxModels.exists(".sigma")){
    NumericMatrix sigma = _rxModels[".sigma"];
    if (_rxGetErrs == NULL){
      _rxGetErrs = (double*)calloc(sigma.ncol()*sigma.nrow(), sizeof(double));
      if (_rxGetErrs == NULL) {
        rxSolveFree();
        stop(_("memory for residual errors could not be allocated"));
      }
    }
    else {
      double *tmpErr = (double*)realloc(_rxGetErrs, sigma.ncol()*sigma.nrow()*sizeof(double));
      if (tmpErr == NULL){
        rxSolveFree();
        stop(_("cannot allocate memory to simulate the residuals"));
      }
      _rxGetErrs  = tmpErr;
    }
    std::copy(sigma.begin(),sigma.end(),&_rxGetErrs[0]);
    return _rxGetErrs;
  }
  return NULL;
}

extern "C" int rxGetErrsNcol(){
  getRxModels();
  if (_rxModels.exists(".sigma")){
    NumericMatrix sigma = _rxModels[".sigma"];
    int ret = sigma.ncol();
    return ret;
  }
  return 0;
}

extern "C" int rxGetErrsNrow(){
  getRxModels();
  if (_rxModels.exists(".sigma")){
    NumericMatrix sigma = _rxModels[".sigma"];
    int ret = sigma.nrow();
    return ret;
  }
  return 0;
}

SEXP rxGetFromChar(char *ptr, std::string var){
  // Rcout << str << "\n";
  CharacterVector cv(1);
  cv[0] = Rf_mkChar(ptr);
  List mv = rxModelVars(as<RObject>(cv));
  if (var == ""){
    return wrap(mv);
  } else {
    return wrap(mv[var]);
  }
}

void rxSimTheta(CharacterVector &thetaN,
                CharacterVector& parN,
                IntegerVector &thetaPar,
                NumericMatrix &thetaM,
                bool &simTheta,
                const Nullable<NumericMatrix> &thetaMat = R_NilValue,
                const NumericVector &thetaLower = NumericVector::create(R_NegInf),
                const NumericVector &thetaUpper = NumericVector::create(R_PosInf),
                const Nullable<NumericVector> &thetaDf  = R_NilValue,
                const bool &thetaIsChol = false,
                int nStud = 1,
                int nCoresRV = 1,
                const LogicalVector &simVariability = LogicalVector::create(NA_LOGICAL)){
  int i, j;
  bool simVar;
  if (simVariability[0] == NA_LOGICAL) {
    simVar = nStud > 1;
  } else {
    simVar = simVariability[0];
  }
  if (!thetaMat.isNull() && simVar){
    thetaM = as<NumericMatrix>(thetaMat);
    if (!thetaM.hasAttribute("dimnames")){
      rxSolveFree();
      stop(_("'thetaMat' must be a named matrix"));
    }
    if (!thetaIsChol){
      arma::mat tmpM = as<arma::mat>(thetaMat);
      if (tmpM.is_zero()) {
        setZeroMatrix(1);
      } else if (!tmpM.is_sympd()){
        rxSolveFree();
        stop(_("'thetaMat' must be symmetric"));
      }
    }

    thetaM = as<NumericMatrix>(rxSimSigma(wrap(thetaMat), wrap(thetaDf),
                                          nCoresRV, thetaIsChol, nStud, true,
                                          thetaLower, thetaUpper));
    thetaN = as<CharacterVector>((as<List>(thetaM.attr("dimnames")))[1]);
    // Now put in theta parameter position; This will be used for
    // alternate types of simulation strategies A position of -1 means
    // that the parameter is not defined in the theta matrix.
    for (i = 0; i < parN.size(); i++){
      thetaPar[i] = -1;
      for (j = 0; j < thetaN.size(); j++){
        if (parN[i] == thetaN[j]){
          thetaPar[i] = j;
          break;
        }
      }
    }
    simTheta = true;
  } else if (!thetaMat.isNull() && simVariability[0] == NA_LOGICAL && !simVar){
    warning(_("'thetaMat' is ignored since nStud <= 1\nuse 'simVariability = TRUE' to override."));
  }
}


// A NONMEM TNPRI draws the omega *elements* as part of one joint normal
// with the thetas.  Drawn that way the omega is not guaranteed positive
// definite, so a study whose draw is not gets the whole joint vector
// redrawn, up to `priorPdRetry` times.  If none of them is, every kept
// draw is projected onto the positive definite cone and the closest
// projection is used.
//
// That fallback is biased: `rxNearPD()` projects onto the *boundary* of
// the cone and taking the closest projection then picks the least
// positive definite draw, so a study that reaches it is not a draw from
// the stated prior.  It warns for that reason.
// Which thetaMat column carries each entry.  Matched by *name* rather
// than by position: a column can be dropped before the draw (an item the
// model does not have, or a zero variance), which would shift every index.
static std::vector<int> rxPriorElCols(const CharacterVector &elN,
                                      const CharacterVector &thetaN) {
  std::vector<int> col(elN.size(), -1);
  for (int r = 0; r < elN.size(); ++r) {
    for (int j = 0; j < thetaN.size(); ++j) {
      if (elN[r] == thetaN[j]) { col[r] = j; break; }
    }
  }
  return col;
}

// One candidate matrix: the point estimate with the drawn deviation added
// into each entry the prior names.  The matrix is symmetric, so an off
// diagonal is written both ways.  `"invchol"` moves the entries on the
// inverse Cholesky scale instead.
static arma::mat rxPriorCand(const rxInvCholJoint &ic,
                             const arma::mat &cur, const arma::mat &base,
                             const IntegerMatrix &el,
                             const std::vector<int> &col,
                             const NumericVector &dev, int dim) {
  if (ic.on) return rxInvCholJointCand(ic, cur, dev, col);
  arma::mat cand = cur;
  for (int r = 0; r < el.nrow(); ++r) {
    if (col[r] < 0) continue;
    int a = el(r, 0) - 1, b = el(r, 1) - 1;
    if (a < 0 || b < 0 || a >= dim || b >= dim) continue;
    cand(a, b) = base(a, b) + dev[col[r]];
    cand(b, a) = cand(a, b);
  }
  return cand;
}

// The reason the matrix has to be positive definite is that the draw that
// uses it takes its Cholesky, so that is the test.  `is_sympd()` is
// stricter and would reject a projection that is perfectly usable.
static bool rxPriorUsable(const arma::mat &m) {
  arma::mat chk;
  return arma::chol(chk, m);
}

// The fallback: project every kept draw onto the positive definite cone
// and take the closest projection that worked.
//
// `rxNearPD()` copies its input into `ret` when it fails, which would give
// a distance of zero and win the comparison -- so the flag decides, not the
// distance.
static bool rxPriorNearest(const rxInvCholJoint &ic,
                           const std::vector<NumericVector> &keep,
                           const arma::mat &cur, const arma::mat &base,
                           const IntegerMatrix &el,
                           const std::vector<int> &col, int dim,
                           arma::mat &bestMat, NumericVector &bestDev) {
  double best = -1.0;
  for (size_t k = 0; k < keep.size(); ++k) {
    arma::mat bad = rxPriorCand(ic, cur, base, el, col, keep[k], dim);
    arma::mat np;
    if (!rxNearPD(np, 0.5 * (bad + bad.t()))) continue;
    if (!rxPriorUsable(np)) continue;
    double d = arma::norm(np - bad, "fro");
    if (best < 0.0 || d < best) { best = d; bestMat = np; bestDev = keep[k]; }
  }
  return best >= 0.0;
}

// A pure TNPRI has no `cvPost()` draw to seed the list, so it arrives
// empty; a model that also gives a block degrees of freedom does, and
// those draws must not be thrown away.
static void rxPriorSeedList(List &matList, const arma::mat &base,
                            const CharacterVector &matN, int nStud) {
  if (matList.size() != 0) return;
  matList = List(nStud);
  for (int i = 0; i < nStud; ++i) {
    NumericMatrix cur = wrap(base);
    cur.attr("dimnames") = List::create(matN, matN);
    matList[i] = cur;
  }
}

static void rxPriorJointMat(NumericMatrix &thetaM,
                            CharacterVector &thetaN,
                            List &omegaList,
                            NumericMatrix &omegaM,
                            CharacterVector &omegaN,
                            const RObject &priorOmegaEl,
                            const Nullable<NumericMatrix> &thetaMat,
                            const Nullable<NumericVector> &thetaDf,
                            const bool &thetaIsChol,
                            const NumericVector &thetaLower,
                            const NumericVector &thetaUpper,
                            int nCoresRV,
                            int nStud,
                            int priorPdRetry,
                            const char *what,
                            const rxInvCholJoint &ic) {
  if (Rf_isNull(priorOmegaEl)) return;
  IntegerMatrix el = as<IntegerMatrix>(priorOmegaEl);
  if (el.nrow() == 0) return;
  RObject elDn = el.attr("dimnames");
  if (Rf_isNull(elDn)) {
    rxSolveFree();
    stop(_("'prior%sEl' must name its rows"), what);
  }
  std::vector<int> col = rxPriorElCols(as<CharacterVector>((as<List>(elDn))[0]),
                                       thetaN);
  int dim = omegaN.size();
  arma::mat base = as<arma::mat>(omegaM);
  rxPriorSeedList(omegaList, base, omegaN, nStud);
  // every `thetaMat` entry had zero variance and was pruned, so there is
  // nothing to draw: the entries stay at their estimates
  if (thetaM.nrow() < nStud) return;
  int nFallback = 0;
  for (int i = 0; i < nStud; ++i) {
    arma::mat cur = as<arma::mat>(as<NumericMatrix>(omegaList[i]));
    // attempt 0 is the row the joint draw already made -- do not waste it
    NumericVector dev = thetaM(i, _);
    std::vector<NumericVector> keep;
    arma::mat cand = rxPriorCand(ic, cur, base, el, col, dev, dim);
    for (int k = 1; !rxPriorUsable(cand) && k <= priorPdRetry; ++k) {
      keep.push_back(dev);
      if (k == priorPdRetry) break;
      // the WHOLE joint vector is redrawn, not just the failing entries
      NumericMatrix one =
        as<NumericMatrix>(rxSimSigma(wrap(thetaMat), wrap(thetaDf), nCoresRV,
                                     thetaIsChol, 1, true, thetaLower,
                                     thetaUpper));
      dev = one(0, _);
      cand = rxPriorCand(ic, cur, base, el, col, dev, dim);
    }
    if (!keep.empty() && !rxPriorUsable(cand)) {
      if (!rxPriorNearest(ic, keep, cur, base, el, col, dim, cand, dev)) {
        rxSolveFree();
        stop(_("could not draw a positive definite '%s' from the prior for study %d after %d tries"),
             what, i + 1, priorPdRetry);
      }
      nFallback++;
    }
    thetaM(i, _) = dev;
    NumericMatrix out = wrap(cand);
    out.attr("dimnames") = List::create(omegaN, omegaN);
    omegaList[i] = out;
  }
  if (nFallback > 0) {
    warning(_("%d of %d studies needed the nearest positive definite '%s' after %d prior draws; those studies are not draws from the stated prior"),
            nFallback, nStud, what, priorPdRetry);
  }
}

// `"invchol"` draws the entries on the inverse Cholesky scale, so the
// thetaMat covariance `cov` is moved there before anything is drawn from it
static void rxInvCholThetaMat(rxInvCholJoint &ic, arma::mat &cov,
                              bool &haveCov,
                              const Nullable<NumericMatrix> &thetaMat,
                              const bool &thetaIsChol, const RObject &mat,
                              const bool &matIsChol,
                              const RObject &priorEl, const char *what) {
  if (Rf_isNull(priorEl) || thetaMat.isNull() || !rxIs(mat, "matrix")) return;
  if (matIsChol) {
    rxSolveFree();
    stop(_("'%sSeparation=\"invchol\"' needs '%s' as a covariance, not its Cholesky decomposition"),
         what, what);
  }
  IntegerMatrix el = as<IntegerMatrix>(priorEl);
  RObject elDn = el.attr("dimnames");
  NumericMatrix tm(thetaMat);
  if (el.nrow() == 0 || Rf_isNull(elDn) || !tm.hasAttribute("dimnames")) return;
  if (!haveCov) {
    arma::mat t = as<arma::mat>(tm);
    cov = thetaIsChol ? arma::mat(t.t() * t) : t;
    haveCov = true;
  }
  CharacterVector tn = as<CharacterVector>((as<List>(tm.attr("dimnames")))[1]);
  std::vector<int> col =
    rxPriorElCols(as<CharacterVector>((as<List>(elDn))[0]), tn);
  if (!rxInvCholJointSetup(ic, cov, as<arma::mat>(mat), el, col)) {
    rxSolveFree();
    stop(_("'%sSeparation=\"invchol\"' needs a positive definite '%s'"),
         what, what);
  }
}

void rxSimOmega(bool &simOmega,
                bool &omegaSep,
                NumericMatrix &omegaM,
                CharacterVector &omegaN,
                NumericMatrix &omegaMC,
                List &omegaList,
                CharacterVector &thetaN,
                NumericMatrix &thetaM,
                std::string omegatxt="omega",
                const RObject &omega= R_NilValue,
                const Nullable<NumericVector> &omegaDf= R_NilValue,
                const NumericVector &omegaLower = NumericVector::create(R_NegInf),
                const NumericVector &omegaUpper = NumericVector::create(R_PosInf),
                const bool &omegaIsChol = false,
                std::string omegaSeparation= "auto",//("lkj", "separation")
                const int omegaXform = 1,
                double dfSub = 0,
                uint32_t nStud = 1,
                uint32_t nSub = 1,
                const LogicalVector &simVariability = LogicalVector::create(NA_LOGICAL),
                const RObject &priorOmega = R_NilValue) {
  int j;
  bool simVar;
  if (simVariability[0] == NA_LOGICAL) {
    simVar = nStud > 1;
  } else {
    simVar = simVariability[0];
  }
  if (Rf_isNull(omega)){
  } else if (rxIsChar(omega)){
    // Create a matrix in order of the names.
    omegaN = as<CharacterVector>(omega);
    omegaSep=true;
    omegaMC = NumericMatrix(nStud, omegaN.size());
    j=0;
    for (unsigned int i = 0; i < omegaN.size(); i++){
      for (j = 0; j < thetaN.size(); j++){
        if (omegaN[i] == thetaN[j]){
          omegaMC(_,i) = thetaM(_,j);
          break;
        }
      }
      if (j == thetaN.size()){
        stop(_("parameter '%s' was not simulated in 'thetaMat'"), (as<std::string>(omegaN[i])).c_str());
      }
    }
    simOmega = true;
  } else if (rxIs(omega,"matrix") && nSub >= 1){
    omegaM = as<NumericMatrix>(omega);
    if (omegaM.size() == 0) {
    } else {
      simOmega = true;
      if (!omegaM.hasAttribute("dimnames")){
        rxSolveFree();
        stop(_("'%s' must be a named matrix"),omegatxt.c_str());
      }
      if (omegaIsChol){
        omegaMC = omegaM;
      } else {
        arma::mat tmpM = as<arma::mat>(omegaM);
        if (tmpM.is_zero()){
          omegaMC = omegaM;
        } else if (!tmpM.is_sympd()){
          switch(rxNearPdChol(omegaMC, omegaM, omegaIsChol)) {
          case rxNearPdChol_not_named:
            rxSolveFree();
            stop(_("'%s' must be a named matrix"), omegatxt.c_str());
            break;
          case rxNearPdChol_zero_size:
          case rxNearPdChol_zero:
          case rxNearPdChol_isChol:
            break;
          case rxNearPdChol_nearpd_bad_chol:
          case rxNearPdChol_sympd_bad_chol:
            rxSolveFree();
            stop(_("error calculating 'chol(%s)'"), omegatxt.c_str());
            break;
          case rxNearPdChol_bad_nearpd:
            stop(_("error trying to correct '%s' to be a symmetric, positive definite matrix"),
                 omegatxt.c_str());
            break;
          case rxNearPdChol_nearpd_chol:
            warning(_("corrected '%s' to be a symmetric, positive definite matrix"),
                    omegatxt.c_str());
          case rxNearPdChol_sympd_chol:
            break;
          }
        } else {
          omegaMC = wrap(arma::chol(as<arma::mat>(omegaM)));
        }
      }
      omegaN = as<CharacterVector>((as<List>(omegaM.attr("dimnames")))[1]);
    }
  }
  if (simVar){
    // `priorOmega` is the `ini({})` block's per block degrees of freedom,
    // shaped as a 'lotri'.  `cvPost_()` already draws per block from one of
    // those: it ignores the scalar `nu` argument and reads each block's own,
    // then reassembles the full matrix -- which is the whole of the NWPRI
    // omega half.  A block with no prior carries `nu = 1`, which is how
    // `cvPost_()` spells "leave this one at its point estimate".
    if (!Rf_isNull(priorOmega) && simOmega) {
      RObject ol = _rxode2_cvPost_(as<SEXP>(R_NilValue),
                                   as<SEXP>(priorOmega),
                                   as<SEXP>(IntegerVector::create(nStud)),
                                   as<SEXP>(LogicalVector::create(false)),
                                   as<SEXP>(LogicalVector::create(false)),
                                   as<SEXP>(IntegerVector::create(1)),
                                   as<SEXP>(IntegerVector::create(1)));
      // `cvPost_()` returns a bare matrix when n == 1 and a list otherwise
      if (TYPEOF(ol) == VECSXP) {
        omegaList = ol;
      } else {
        omegaList = List::create(ol);
      }
    } else if (dfSub > 0 && simOmega) {
      if (omegaSep) {
        int defaultType = 2;
        if (omegaSeparation == "auto"){
          if (omegaN.size() >= 10){
            defaultType = 3;
          }
        } else if (omegaSeparation == "separation") {
          defaultType = 3;
        }
        RObject ol = _rxode2_cvPost_(as<SEXP>(NumericVector::create(dfSub)),
                                     as<SEXP>(omegaMC),
                                     as<SEXP>(IntegerVector::create(1)),
                                     as<SEXP>(LogicalVector::create(false)),
                                     as<SEXP>(LogicalVector::create(false)),
                                     as<SEXP>(IntegerVector::create(defaultType)),
                                     as<SEXP>(IntegerVector::create(omegaXform)));
        if (TYPEOF(ol) == VECSXP) {
          omegaList = ol;
        } else {
          omegaList = List::create(ol);
        }
      } else {
        RObject ol = _rxode2_cvPost_(as<SEXP>(NumericVector::create(dfSub)),
                                     as<SEXP>(omegaMC),
                                     as<SEXP>(IntegerVector::create(nStud)),
                                     as<SEXP>(LogicalVector::create(true)),
                                     as<SEXP>(LogicalVector::create(false)),
                                     as<SEXP>(IntegerVector::create(1)),
                                     as<SEXP>(IntegerVector::create(1)));
        if (TYPEOF(ol) == VECSXP) {
          omegaList = ol;
        } else {
          omegaList = List::create(ol);
        }
      }
      RObject cur = omegaList[0];
      int dim = omegaN.size();
      if (Rf_length(cur)== dim*dim) {
        for (int i = 0; i < omegaList.size(); i++) {
          RObject cur = omegaList[i];
          cur.attr("dim") = IntegerVector::create(dim, dim);
          cur.attr("dimnames") = List::create(omegaN, omegaN);
        }
      } else {
        REprintf("Simulated 'cvPost()' does not match the required dimensions:\n");
        print(omegaMC);
        print(omegaN);
        print(wrap(cur));
        stop("cvPost() mismatch");
      }
    }
  }
}

arma::vec getLowerVec(int type, rx_solve* rx) {
  if (type == 0) { // eps
    return arma::vec(_globals.gsigma, rx->neps, false, true);
  } else { // eta
    return arma::vec(_globals.gomega, rx->neta, false, true);
  }
}

arma::vec getUpperVec(int type, rx_solve* rx) {
  if (type == 0) { // eps
    return arma::vec(_globals.gsigma + rx->neps, rx->neps, false, true);
  } else { // eta
    return arma::vec(_globals.gomega + rx->neta, rx->neta, false, true);
  }
}

arma::mat getArmaMat(int type, int csim, rx_solve* rx) {
  if (type == 0) { // eps
    if (_globals.nSigma == 1) {
      return arma::mat(_globals.gsigma + 2 * rx->neps + csim * rx->neps * rx->neps, rx->neps, rx->neps, false, true);
    } else {
      return arma::mat(_globals.gsigma + 2 * rx->neps, rx->neps, rx->neps, false, true);
    }
  } else { // eta
    if (_globals.nOmega == 1) {
      return arma::mat(_globals.gomega + 2 * rx->neta  + csim * rx->neta * rx->neta, rx->neta,  rx->neta, false, true);
    } else {
      return arma::mat(_globals.gomega + 2 * rx->neta, rx->neta,  rx->neta, false, true);
    }
  }
}

// The exported `rxSimThetaOmega()` below is frozen at 28 arguments: it is
// registered with that arity in `src/init.c`, re-exported through
// `R_RegisterCCallable()` and declared in `inst/include/rxode2_RcppExports.h`,
// so changing its signature would break every already-built reverse
// dependency.  The prior simulation arguments go on this internal one
// instead, and the exported function forwards defaults for them.
List rxSimThetaOmega0(const Nullable<NumericVector> &params    = R_NilValue,
                     const RObject &omega= R_NilValue,
                     const Nullable<NumericVector> &omegaDf= R_NilValue,
                     const NumericVector &omegaLower = NumericVector::create(R_NegInf),
                     const NumericVector &omegaUpper = NumericVector::create(R_PosInf),
                     const bool &omegaIsChol = false,
                     std::string omegaSeparation= "auto",//("lkj", "separation")
                     const int omegaXform = 1,
                     int nSub = 1,
                     const Nullable<NumericMatrix> &thetaMat = R_NilValue,
                     const NumericVector &thetaLower = NumericVector::create(R_NegInf),
                     const NumericVector &thetaUpper = NumericVector::create(R_PosInf),
                     const Nullable<NumericVector> &thetaDf  = R_NilValue,
                     const bool &thetaIsChol = false,
                     int nStud = 1,
                     const RObject sigma = R_NilValue,
                     const NumericVector &sigmaLower = NumericVector::create(R_NegInf),
                     const NumericVector &sigmaUpper = NumericVector::create(R_PosInf),
                     const Nullable<NumericVector> &sigmaDf= R_NilValue,
                     const bool &sigmaIsChol = false,
                     std::string sigmaSeparation= "auto",//("lkj", "separation")
                     const int sigmaXform = 1,
                     int nCoresRV = 1,
                     int nObs = 1,
                     double dfSub = 0,
                     double dfObs = 0,
                     bool simSubjects=true,
                     const LogicalVector &simVariability = LogicalVector::create(NA_LOGICAL),
                     const RObject &priorOmega = R_NilValue,
                     const RObject &priorOmegaEl = R_NilValue,
                     int priorPdRetry = 10,
                     const RObject &priorSigmaEl = R_NilValue) {
  if (nSub > 0 && nStud > 0 && (int64_t)nSub * nStud > INT_MAX) {
    stop(_("the combination of subjects (%d) and studies (%d) is too large"), nSub, nStud);
  }
  rx_solve* rx = getRxSolve_();
  NumericVector par;
  CharacterVector parN;
  bool simVar;
  if (simVariability[0] == NA_LOGICAL) {
    simVar = nStud > 1;
  } else {
    simVar = simVariability[0];
  }

  if (params.isNull()){
  } else {
    par = NumericVector(params);
    if (!par.hasAttribute("names")){
      rxSolveFree();
      stop(_("'params' must be a named vector"));
    }
    parN = CharacterVector(par.attr("names"));
  }
  NumericMatrix thetaM;
  CharacterVector thetaN;
  bool simTheta = false;
  IntegerVector thetaPar(parN.size());
  int i, j, k;
  rxInvCholJoint omegaIc, sigmaIc;
  Nullable<NumericMatrix> thetaMatUse = thetaMat;
  // `Nullable` does not protect what it holds, so this does
  NumericMatrix thetaMatHold;
  bool thetaIsCholUse = thetaIsChol;
  if (simVar) {
    arma::mat cov;
    bool haveCov = false;
    if (omegaSeparation == "invchol") {
      rxInvCholThetaMat(omegaIc, cov, haveCov, thetaMat, thetaIsChol, omega,
                        omegaIsChol, priorOmegaEl, "omega");
    }
    if (sigmaSeparation == "invchol") {
      rxInvCholThetaMat(sigmaIc, cov, haveCov, thetaMat, thetaIsChol, sigma,
                        sigmaIsChol, priorSigmaEl, "sigma");
    }
    if (omegaIc.on || sigmaIc.on) {
      thetaMatHold = wrap(cov);
      thetaMatHold.attr("dimnames") = NumericMatrix(thetaMat).attr("dimnames");
      thetaMatUse = Nullable<NumericMatrix>(thetaMatHold);
      thetaIsCholUse = false;
    }
  }
  rxSimTheta(thetaN, parN, thetaPar, thetaM, simTheta,
             thetaMatUse, thetaLower, thetaUpper, thetaDf,
             thetaIsCholUse, nStud, nCoresRV, simVariability);
  bool simOmega = false;
  bool omegaSep=false;
  NumericMatrix omegaM;
  CharacterVector omegaN;
  NumericMatrix omegaMC;
  List omegaList;

  if (nSub > 1 && rxIsNull(omega)){
    // rxSolveFree();
    warning(_("multi-subject simulation without 'omega'"));
  }
  // "tnpri" draws every entry from the `thetaMat`, so an entry it carries
  // no variance for stays at its estimate rather than coming from the
  // `dfSub` inverse Wishart (#1388).  Only when the joint draw will run:
  // without `priorOmegaEl` (a direct `rxSimThetaOmega()` call) it would
  // leave nothing to seed the per-study list.
  double dfSubSim = ((omegaSeparation == "tnpri" || omegaSeparation == "invchol") &&
                     !Rf_isNull(priorOmegaEl)) ? 0.0 : dfSub;
  rxSimOmega(simOmega, omegaSep, omegaM, omegaN, omegaMC,
             omegaList, thetaN, thetaM, "omega", omega, omegaDf,
             omegaLower, omegaUpper, omegaIsChol,
             omegaSeparation, omegaXform, dfSubSim, nStud, nSub, simVariability,
             priorOmega);
  // Whether the omega varies by study at all.  `dfSub` is the only source
  // today; a prior draw leaves it at 0, so every gate that decides whether
  // the drawn matrix is used, exported, or handed to `simeta()` has to ask
  // this instead -- otherwise the matrices are built and then silently
  // thrown away.
  bool omegaByStudy = (dfSub > 0 || !Rf_isNull(priorOmega) ||
                       !Rf_isNull(priorOmegaEl));
  // The joint (TNPRI) draw runs here rather than in place of rxSimTheta():
  // `omegaList` does not exist until after `rxSimOmega()`, and this needs
  // both it and the drawn `thetaM`.
  if (simOmega && simVar) {
    rxPriorJointMat(thetaM, thetaN, omegaList, omegaM, omegaN, priorOmegaEl,
                    thetaMatUse, thetaDf, thetaIsCholUse, thetaLower, thetaUpper,
                    nCoresRV, nStud, priorPdRetry, "omega", omegaIc);
  }
  arma::mat tmp = as<arma::mat>(omegaM);
  if (tmp.is_zero()) {
    setZeroMatrix(2);
  }
  bool simSigma = false;
  bool sigmaSep=false;
  NumericMatrix sigmaM;
  CharacterVector sigmaN;
  NumericMatrix sigmaMC;
  List sigmaList;
  double dfObsSim = ((sigmaSeparation == "tnpri" || sigmaSeparation == "invchol") &&
                     !Rf_isNull(priorSigmaEl)) ? 0.0 : dfObs;
  rxSimOmega(simSigma, sigmaSep, sigmaM, sigmaN, sigmaMC,
             sigmaList, thetaN, thetaM, "sigma", sigma, sigmaDf,
             sigmaLower, sigmaUpper, sigmaIsChol,
             sigmaSeparation, sigmaXform, dfObsSim, nStud, nObs, simVariability);
  // the sigma equivalent of `omegaByStudy`: a joint draw leaves `dfObs` at
  // zero, so every gate that decides whether the drawn sigma is used has to
  // ask this instead
  bool sigmaByStudy = (dfObs > 0 || !Rf_isNull(priorSigmaEl));
  if (simSigma && simVar) {
    rxPriorJointMat(thetaM, thetaN, sigmaList, sigmaM, sigmaN, priorSigmaEl,
                    thetaMatUse, thetaDf, thetaIsCholUse, thetaLower, thetaUpper,
                    nCoresRV, nStud, priorPdRetry, "sigma", sigmaIc);
  }

  tmp = as<arma::mat>(sigmaM);
  if (tmp.is_zero()) {
    setZeroMatrix(3);
  }
  // Now create data frame of parameter values
  List iovList;

  int pcol = par.size();
  int ocol = 0;
  int ncol = pcol;
  if (simOmega){
    ocol = omegaMC.ncol();
    ncol += ocol;
  }
  int scol = 0;
  if (simSigma){
    scol = sigmaMC.ncol();
  }
  NumericMatrix ret1;
  if (simSigma){
    ncol += scol;
    if (simSubjects){
      ret1 = NumericMatrix((R_xlen_t)nObs*nStud*nSub, scol);
    } else {
      ret1 = NumericMatrix((R_xlen_t)nObs*nStud, scol);
    }
  }
  List ret0(ncol);
  NumericVector nm;
  NumericMatrix nm1;
  for (i = 0; i < ncol; i++){
    nm = NumericVector((R_xlen_t)nSub*nStud);
    ret0[i] = nm;
  }
  for (i = 0; i < nStud; i++) {
    for (j = 0; j < pcol; j++) {
      nm = ret0[j];
      for (k = 0; k < nSub; k++) {
        nm[(R_xlen_t)nSub*i + k] = par[j];
      }
      if (simTheta) {
        if(thetaPar[j] != -1) {
          for (k = 0; k < nSub; k++) {
            nm[(R_xlen_t)nSub*i + k] += thetaM(i, thetaPar[j]);
          }
        }
      }
      ret0[j] = nm;
    }
    // Now Omega Covariates
    if (ocol > 0) {
      if (omegaByStudy && simVar) {
        // nm = ret0[j]; // parameter column
        RObject ol = wrap(omegaList[i]);
        RObject nm0 = rxSimSigma(wrap(omegaList[i]), wrap(omegaDf), nCoresRV, false, nSub,
                                 false, omegaLower, omegaUpper);
        nm1 = as<NumericMatrix>(nm0);
      } else {
        nm1 = as<NumericMatrix>(rxSimSigma(wrap(omegaMC), wrap(omegaDf), nCoresRV, true, nSub,
                                           false, omegaLower, omegaUpper));
      }
      for (j=pcol; j < pcol+ocol; j++) {
        nm = ret0[j];
        for (k = 0; k < nSub; k++) {
          nm[(R_xlen_t)nSub*i + k] = nm1(k, j-pcol);
        }
        ret0[j] = nm;
      }
    }
    if (scol > 0) {
      if (simSubjects) {
        if (sigmaByStudy && simVar) {
          nm1 = as<NumericMatrix>(rxSimSigma(as<RObject>(sigmaList[i]), as<RObject>(sigmaDf), nCoresRV, false, nObs*nSub,
                                             false, sigmaLower, sigmaUpper));
        } else {
          nm1 = as<NumericMatrix>(rxSimSigma(as<RObject>(sigmaMC), as<RObject>(sigmaDf), nCoresRV, true, nObs*nSub,
                                             false, sigmaLower, sigmaUpper));
        }
        for (j = 0; j < scol; j++) {
          for (k = 0; k < nObs*nSub; k++){
            // ret1 = NumericMatrix(nObs*nStud, scol);
            ret1(nObs*nSub*i+k, j) = nm1(k, j);
          }
        }
      } else {
        if (sigmaByStudy && simVar) {
          nm1 = as<NumericMatrix>(rxSimSigma(as<RObject>(sigmaList[i]), as<RObject>(sigmaDf), nCoresRV, false, nObs,
                                             false, sigmaLower, sigmaUpper));
        } else {
          nm1 = as<NumericMatrix>(rxSimSigma(as<RObject>(sigmaMC), as<RObject>(sigmaDf), nCoresRV, true, nObs,
                                             false, sigmaLower, sigmaUpper));
        }
        for (j = 0; j < scol; j++) {
          for (k = 0; k < nObs; k++) {
            // ret1 = NumericMatrix(nObs*nStud, scol);
            ret1(nObs*i+k, j) = nm1(k, j);
          }
        }
      }
    }
  }
  CharacterVector dfName(ncol);
  for (i = 0; i < pcol; i++){
    dfName[i] = parN[i];
  }
  for (i = pcol; i < pcol+ocol; i++) {
    dfName[i] = omegaN[i-pcol];
  }
  for (i = pcol+ocol; i < ncol; i++) {
    dfName[i] = sigmaN[i-pcol-ocol];
  }
  ret0.attr("names") = dfName;
  ret0.attr("class") = "data.frame";
  ret0.attr("row.names") = IntegerVector::create(NA_INTEGER,-nSub*nStud);
  getRxModels();
  // publish any draw, including a single row (#1364); otherwise rxSolve_ falls
  // back to the sigma covariance matrix, which would be read as the residuals
  if (ret1.nrow() > 0) {
    ret1.attr("dimnames") = List::create(R_NilValue, sigmaN);
    _rxModels[".sigma"] = ret1;
  }
  if (simTheta) {
    _rxModels[".theta"] = thetaM;
  }
  if (omegaByStudy && simVar) {
    _rxModels[".omegaL"] = omegaList;
    _rxModels[".omegaN"] = omegaN;
  } else if (Rf_isMatrix(omega)) {
    _rxModels[".omegaN"]= as<CharacterVector>((as<List>((as<NumericMatrix>(omega)).attr("dimnames")))[1]);
  }
  if (sigmaByStudy && simVar) {
    _rxModels[".sigmaL"] = sigmaList;
  }
  if (Rf_isNull(sigma) || rxIsChar(sigma) || Rf_length(sigma) == 0) {
  } else {
    // Fill in sigma information for simeta()
    arma::mat sigma0;
    if (sigmaByStudy && simVar) {
      sigma0 = as<arma::mat>(sigmaList[0]);
      if (_globals.gsigma != NULL) free(_globals.gsigma);
      rx->neps = sigma0.n_rows;
      _globals.gsigma = (double*)malloc((rx->neps * rx->neps * sigmaList.size() + 2 * rx->neps) * sizeof(double));
      if (_globals.gsigma == NULL) {
        rxSolveFree();
        stop(_("memory for residual errors could not be allocated"));
      }
      for (int i = 0; i < sigmaList.size(); i++) {
        sigma0 = as<arma::mat>(sigmaList[i]);
        std::copy(&sigma0[0], &sigma0[0] + rx->neps * rx->neps, _globals.gsigma + 2 * rx->neps + i * rx->neps * rx->neps);
      }
      _globals.nSigma = 1;
    } else {
      if (sigmaIsChol) {
        sigma0 = as<arma::mat>(sigmaM);
        sigma0 = sigma0 * arma::trans(sigma0);
      } else {
        sigma0 = as<arma::mat>(sigmaM);
      }
      if (_globals.gsigma != NULL) free(_globals.gsigma);
      rx->neps = sigma0.n_rows;
      if (rx->neps > 0) {
        _globals.gsigma = (double*)malloc((rx->neps * rx->neps + 2 * rx->neps)* sizeof(double));
        if (_globals.gsigma == NULL) {
          rxSolveFree();
          stop(_("memory for residual errors could not be allocated"));
        }
        std::copy(&sigma0[0], &sigma0[0] + rx->neps * rx->neps,
                  _globals.gsigma + 2 * rx->neps);
      } else {
        _globals.gsigma = NULL;
      }
      _globals.nSigma = 0;
    }
    arma::vec in = as<arma::vec>(sigmaLower);
    arma::vec lowerSigmaV = fillVec(in, sigma0.n_rows);
    in = as<arma::vec>(sigmaUpper);
    arma::vec upperSigmaV = fillVec(in, sigma0.n_rows);
    if (rx->neps > 0) {
      std::copy(&lowerSigmaV[0], &lowerSigmaV[0] + rx->neps, _globals.gsigma);
      std::copy(&upperSigmaV[0], &upperSigmaV[0] + rx->neps, _globals.gsigma + rx->neps);
    }
    // structure of _globals.gsigma is
    // lower
    // upper
    // matrix list (n x n;  nStud matrices)
  }

  if (Rf_isNull(omega) || rxIsChar(omega)) {
  } else {
    // Fill in omega information for simeta()
    arma::mat omega0;
    if (omegaByStudy && simVar) {
      omega0 = as<arma::mat>(omegaList[0]);
      rx->neta = omega0.n_rows;
      if (_globals.gomega != NULL) free(_globals.gomega);
      _globals.gomega = (double*)malloc((2 * rx->neta + rx->neta * rx->neta * omegaList.size())*sizeof(double));
      if (_globals.gomega == NULL) {
        rxSolveFree();
        stop(_("memory for inter-individual variability could not be allocated"));
      }
      for (int i = 0; i < omegaList.size(); i++) {
        omega0 = as<arma::mat>(omegaList[i]);
        std::copy(&omega0[0], &omega0[0] + rx->neta * rx->neta, _globals.gomega + 2 * rx->neta + i * rx->neta * rx->neta);
      }
      _globals.nOmega = 1;
    } else {
      if (omegaIsChol) {
        omega0 = as<arma::mat>(omegaM);
        omega0 = omega0 * arma::trans(omega0);
      } else {
        omega0 = as<arma::mat>(omegaM);
      }
      if (_globals.gomega != NULL) free(_globals.gomega);
      rx->neta = omega0.n_rows;
      _globals.gomega = (double*)malloc((2 * rx->neta + rx->neta * rx->neta)*sizeof(double));
      if (_globals.gomega == NULL) {
        rxSolveFree();
        stop(_("memory for inter-individual variability could not be allocated"));
      }
      std::copy(&omega0[0], &omega0[0] + rx->neta * rx->neta, _globals.gomega + 2 * rx->neta);
      _globals.nOmega = 0;
    }
    arma::vec in = as<arma::vec>(omegaLower);
    arma::vec lowerOmegaV = fillVec(in, rx->neta);
    in = as<arma::vec>(omegaUpper);
    arma::vec upperOmegaV = fillVec(in, rx->neta);
    std::copy(&lowerOmegaV[0], &lowerOmegaV[0] + rx->neta, _globals.gomega);
    std::copy(&upperOmegaV[0], &upperOmegaV[0] + rx->neta, _globals.gomega + rx->neta);
    // structure of _globals.gomega is
    // lower
    // upper
    // matrix list (n x n;  nStud matrices)
  }
  return ret0;
}

//' Simulate Parameters from a Theta/Omega specification
//'
//' @param params Named Vector of rxode2 model parameters
//'
//' @param nObs Number of observations to simulate (with `sigma` matrix)
//'
//' @inheritParams rxSolve
//'
//' @param simSubjects boolean indicated rxode2 should simulate subjects in studies (`TRUE`,
//'         default) or studies (`FALSE`)
//'
//' @return a data frame with the simulated subjects
//'
//' @author Matthew L.Fidler
//'
//' @export
//' @family Variability and uncertainty
//' @examples
//' rxWithSeed(42, {
//'   rxSimThetaOmega(
//'     params = c(tka = 1, tcl = 2),
//'     omega = lotri::lotri(eta.ka ~ 0.1), nSub = 3
//'   )
//' })
//[[Rcpp::export]]
List rxSimThetaOmega(const Nullable<NumericVector> &params    = R_NilValue,
                     const RObject &omega= R_NilValue,
                     const Nullable<NumericVector> &omegaDf= R_NilValue,
                     const NumericVector &omegaLower = NumericVector::create(R_NegInf),
                     const NumericVector &omegaUpper = NumericVector::create(R_PosInf),
                     const bool &omegaIsChol = false,
                     std::string omegaSeparation= "auto",//("lkj", "separation")
                     const int omegaXform = 1,
                     int nSub = 1,
                     const Nullable<NumericMatrix> &thetaMat = R_NilValue,
                     const NumericVector &thetaLower = NumericVector::create(R_NegInf),
                     const NumericVector &thetaUpper = NumericVector::create(R_PosInf),
                     const Nullable<NumericVector> &thetaDf  = R_NilValue,
                     const bool &thetaIsChol = false,
                     int nStud = 1,
                     const RObject sigma = R_NilValue,
                     const NumericVector &sigmaLower = NumericVector::create(R_NegInf),
                     const NumericVector &sigmaUpper = NumericVector::create(R_PosInf),
                     const Nullable<NumericVector> &sigmaDf= R_NilValue,
                     const bool &sigmaIsChol = false,
                     std::string sigmaSeparation= "auto",//("lkj", "separation")
                     const int sigmaXform = 1,
                     int nCoresRV = 1,
                     int nObs = 1,
                     double dfSub = 0,
                     double dfObs = 0,
                     bool simSubjects=true,
                     const LogicalVector &simVariability = LogicalVector::create(NA_LOGICAL)) {
  return rxSimThetaOmega0(params, omega, omegaDf, omegaLower, omegaUpper,
                          omegaIsChol, omegaSeparation, omegaXform, nSub,
                          thetaMat, thetaLower, thetaUpper, thetaDf,
                          thetaIsChol, nStud, sigma, sigmaLower, sigmaUpper,
                          sigmaDf, sigmaIsChol, sigmaSeparation, sigmaXform,
                          nCoresRV, nObs, dfSub, dfObs, simSubjects,
                          simVariability,
                          R_NilValue, R_NilValue, 10, R_NilValue);
}

#define defrx_params R_NilValue
#define defrx_events R_NilValue
#define defrx_inits R_NilValue
#define defrx_covs R_NilValue
#define defrx_method 2
#define defrx_atol 1.0e-8
#define defrx_rtol 1.0e-8
#define defrx_maxsteps 5000
#define defrx_hmin 0
#define defrx_hmax R_NilValue
#define defrx_hini 0
#define defrx_maxordn 12
#define defrx_maxords 5
#define defrx_cores 1
#define defrx_covs_interpolation 0
#define defrx_addCov false
#define defrx_matrix 0
#define defrx_sigma  R_NilValue
#define defrx_sigmaDf R_NilValue
#define defrx_nCoresRV 1
#define defrx_sigmaIsChol false
#define defrx_nDisplayProgress 10000
#define defrx_amountUnits NA_STRING
#define defrx_timeUnits "hours"
#define defrx_addDosing false
#define defrx_stateTrim R_PosInf


RObject rxCurObj;

//[[Rcpp::export]]
void rxSolveSetCurObj_(SEXP obj) {
  rxCurObj = as<RObject>(obj);
}

Nullable<Environment> rxrxode2env(RObject obj);

std::string rxDll(RObject obj);

bool rxDynLoad(RObject obj);
extern RObject evCur;
List getEtRxsolve(Environment e) {
  if (!e.exists(".et")) {
    RObject eventso = e[".args.events"];
    Function asEt = getRxFn("as.et");
    RObject et = asEt(eventso);
    e[".et"] = et;
    evCur = et;
    Function parse2("parse", R_BaseNamespace);
    Function eval2("eval", R_BaseNamespace);
    // eventTable style methods
    e["get.EventTable"] = eval2(_["expr"]   = parse2(_["text"]="function() .et"),
                                _["envir"]  = e);
    e["get.obs.rec"] = eval2(_["expr"]   = parse2(_["text"]="function() .et$get.obs.rec()"),
                             _["envir"]  = e);
    e["get.nobs"] = eval2(_["expr"]   = parse2(_["text"]="function() .et$get.nobs()"),
                          _["envir"]  = e);
    e["add.dosing"] = eval2(_["expr"]   = parse2(_["text"]="function(...) {.et$add.dosing(...); invisible(rxSolve(.args.object,events=.et, updateObject=TRUE))}"),
                            _["envir"]  = e);
    e["clear.dosing"] = eval2(_["expr"]   = parse2(_["text"]="function(...) {.et$clear.dosing(...); invisible(rxSolve(.args.object,events=.et, updateObject=TRUE))}"),
                              _["envir"]  = e);
    e["get.dosing"] = eval2(_["expr"]   = parse2(_["text"]="function() .et$get.dosing()"),
                            _["envir"]  = e);

    e["add.sampling"] = eval2(_["expr"]   = parse2(_["text"]="function(...) {.et$add.sampling(...); invisible(rxSolve(.args.object,events=.et,updateObject=TRUE))}"),
                              _["envir"]  = e);

    e["clear.sampling"] = eval2(_["expr"]   = parse2(_["text"]="function(...) {.et$clear.sampling(...); invisible(rxSolve(.args.object,events=.et,updateObject=TRUE))}"),
                                _["envir"]  = e);

    e[".replace.sampling"] = eval2(_["expr"]   = parse2(_["text"]="function(...) {.et$clear.sampling(); .et$add.sampling(...); invisible(rxSolve(.args.object,events=.et,updateObject=TRUE))}"),
                                   _["envir"]  = e);

    e["get.sampling"] = eval2(_["expr"]   = parse2(_["text"]="function() .et$get.sampling()"),
                              _["envir"]  = e);

    e["get.units"] = eval2(_["expr"]   = parse2(_["text"]="function() .et$get.units()"),
                           _["envir"]  = e);

    e["import.EventTable"] = eval2(_["expr"]   = parse2(_["text"]="function(imp) {.et <- as.et(imp); invisible(rxSolve(.args.object,events=.et,updateObject=TRUE))}"),
                                   _["envir"]  = e);

    // Note event.copy doesn't really make sense...?  The create.eventTable does basically the same thing.
  }
  return e[".et"];
}

// A solve's $params (with .params.single), $counts and event table are each
// built, in R or by getEtRxsolve(), on the first access that needs them
static inline void rxSolveEnsureParams(Environment e){
  if (!e.exists(".params.dat")) {
    Function materialize = getRxFn(".rxSolveMaterializeParams");
    materialize(e, e);
  }
}

static inline void rxSolveEnsureCounts(Environment e){
  if (!e.exists("counts")) {
    Function materialize = getRxFn(".rxSolveMaterializeCounts");
    materialize(e);
  }
}

// The event table and the eventTable-style methods getEtRxsolve() adds
static const char* etCacheNames[] = {
  ".et", "add.dosing", "clear.dosing", "add.sampling",
  "clear.sampling", ".replace.sampling", "get.dosing",
  "get.sampling", "get.obs.rec", "get.EventTable",
  "import.EventTable", "get.units", "get.nobs", nullptr
};

static inline bool rxSolveIsEtName(const std::string& sarg){
  for (int i = 0; etCacheNames[i] != nullptr; i++) {
    if (sarg == etCacheNames[i]) return true;
  }
  return false;
}

extern "C" void freeExtraDosingC() {
  freeExtraDosing();
}


extern "C" void allocExtraDosingC() {
  allocExtraDosing(omp_get_max_threads());
}

// Called from par_solve(), the one choke point every solve goes through --
// including a downstream package driving par_solve directly rather than
// through rxSolve_()'s setup.  Runs before the parallel region, and
// iniSubject() (which hands these pools out) runs inside it.
extern "C" void ensureExtraDosingC(int ncores) {
  ensureExtraDosing(ncores);
}

void resetFkeep();
static void rxSolveFreeAlloc(rx_solve *rx);

// Frees rxode2's own copy of linCmtScale (rxLinCmtScaleSet(), or the one
// rxRestoreStateRaw() read).
static void rxLinCmtScaleFree(rx_solve *rx) {
  if (rx->linCmtScale != NULL) free(rx->linCmtScale);
  rx->linCmtScale = NULL;
}

//' Free the C solving/parsing information.
//'
//' Take the ODE C system and free it.
//'
//' @keywords internal
//' @return logical indicating if the memory was successfully freed
//' @export
// [[Rcpp::export]]
LogicalVector rxSolveFree(){
  if (omp_get_thread_num() != 0) {
    // Only the main thread should be freeing the solver.
    return LogicalVector::create(false);
  }
  // the per-subject arrays a restored state allocated (rxSerialize.cpp),
  // released even when no solve is set up: a restore that stops part way
  // has kept them without setting _globals.alloc, and its subjects are not
  // read again until a setup or restore points them at new arrays
  rxRestoreFreeOwned();
  _rxSsHold.clear();
  _rxode2_udfReset();
  resetFkeep();
  // Release what a solve acquires before `alloc` is set, so a solve that
  // fails during setup does not leave the model locked or leak buffers
  rxSolveUnlockObj();
  rx_solve* rx = getRxSolve_();
  // freed even when the solve set up nothing else: a setup that stops
  // after copying it has not set _globals.alloc
  rxLinCmtScaleFree(rx);
  // Free per-individual owned arrays over the whole subject array, since
  // nsub/nsim may not describe it after a partial setup
  int _nInd = 0;
  rx_solving_options_ind *_inds = rxIndsGlobal(&_nInd);
  for (int _i = 0; _i < _nInd; _i++) {
    rxFreeInd(&_inds[_i]);
    // the counters point into gsolve, which is freed below; a later solve sets them again
    _inds[_i].slvr_counter = _inds[_i].dadt_counter = _inds[_i].jac_counter = NULL;
  }
  if (rx->splitBolus != NULL) free(rx->splitBolus);
  rx->splitBolus = NULL;
  rx->splitBolusN = 0;
  if (!_globals.alloc) return true;
  rxSolveFreeAlloc(rx);
  return LogicalVector::create(true);
}

extern "C" void rxSolveFreeC() {
  rxSolveFree();
}

// The buffers a solve owns once `_globals.alloc` is set
static void rxSolveFreeAlloc(rx_solve *rx) {
  // Free the solve id order
  if (rx->par_sample != NULL) free(rx->par_sample);
  rx->par_sample=NULL;
  if (_globals.ordId != NULL) free(_globals.ordId);
  _globals.ordId = rx->ordId = NULL;
  // Free the omega info
  if (_globals.gomega != NULL) free(_globals.gomega);
  _globals.gomega = NULL;
  if (_globals.gsigma != NULL) free(_globals.gsigma);
  _globals.gsigma = NULL;

  _globals.zeroTheta = false;
  _globals.zeroOmega = false;
  _globals.zeroSigma = false;

  if (_globals.ordId != NULL) {
    free(_globals.ordId);
  }
  _globals.ordId = rx->ordId = NULL;

  if (rx->hasFactors == 1){
    lineFree(&(rx->factors));
    lineFree(&(rx->factorNames));
  }
  if (_globals.gindLin != NULL) R_Free(_globals.gindLin);

  //freeExtraDosing();

  if (_globals.gall_timesS != NULL) free(_globals.gall_timesS);
  _globals.gall_timesS = NULL;
  // gamtS is a sub-pointer within gall_timesS; null after free
  _globals.gamtS = NULL;
  rxOptionsFree(); // f77 losda free
  rxOptionsIni();// realloc f77 lsoda cache
  rxClearFuns(); // Assign all the global ODE solving functions to NULL pointers
  gFree();// Frees all the global pointers
}

// Gives rx->linCmtScale a copy of rxControl(linCmtScale=) that rxode2 owns,
// so rxSolveFree() and rxRestoreStateRaw() can free it: a pointer into the R
// vector would outlive it once the control list is garbage collected.  The
// copy always has RX_LINCMT_SCALE_N (7) entries, the length rxControl()
// gives it, which is what the serializer writes.
static void rxLinCmtScaleSet(rx_solve *rx, SEXP scale) {
  rxLinCmtScaleFree(rx);
  rx->linCmtScale = (double*)rxMemCalloc(fixed, RX_LINCMT_SCALE_N, sizeof(double));
  if (rx->linCmtScale == NULL) {
    rxSolveFree();
    stop(_("memory for 'linCmtScale' could not be allocated"));
  }
  R_xlen_t n = Rf_xlength(scale);
  if (n > RX_LINCMT_SCALE_N) n = RX_LINCMT_SCALE_N;
  memcpy(rx->linCmtScale, REAL(scale), (size_t)n * sizeof(double));
}


List keepFcov;
List keepFcovType;
static std::vector<int>     _keepCovIdx;
static std::vector<double*> _keepCovPtrs;

extern void resetFkeep() {
  keepFcov = List::create();
  keepFcovType = List::create();
  _keepCovIdx.clear();
  _keepCovPtrs.clear();
}

extern "C" void setupFkeepCache() {
  int n = keepFcov.size();
  _keepCovIdx.resize(n);
  _keepCovPtrs.resize(n);
  List keepFcovI = keepFcov.attr("keepCov");
  for (int i = 0; i < n; i++) {
    _keepCovIdx[i] = as<int>(keepFcovI[i]);
    _keepCovPtrs[i] = (_keepCovIdx[i] == 0) ? REAL(keepFcov[i]) : nullptr;
  }
}


// The data record whose kept value (vals: the subject's, by data record) the record
// at position i has: its own, or for a record the solve added (which has none) the
// nearest in time with a value, before it (keepInterpolation = "locf") or after it
// ("nocb"), else on the other side.  -1 for none
static int fkeepRecord(const double *vals, rx_solving_options_ind *ind, int i, int keepInterp) {
  int raw = ind->ix[i];
  if (raw < ind->n_all_times_orig) return raw;
  if (keepInterp == 2) return -1;
  int dir = (keepInterp == 1) ? -1 : 1;
  for (int side = 0; side < 2; ++side, dir = -dir) {
    for (int k = i + dir; k >= 0 && k < ind->n_all_times; k += dir) {
      raw = ind->ix[k];
      if (raw < ind->n_all_times_orig && !R_IsNA(vals[raw]) && !R_IsNaN(vals[raw])) return raw;
    }
  }
  return -1;
}

// The nearest value of vals[lo, hi) that is not missing, looking from id in the
// direction dir (-1 for locf, 1 for nocb) and then the other way; vals[id] when
// all are missing
static double fkeepFill(const double *vals, int id, int lo, int hi, int dir) {
  for (int side = 0; side < 2; ++side, dir = -dir) {
    for (int k = id; k >= lo && k < hi; k += dir) {
      if (!R_IsNA(vals[k]) && !R_IsNaN(vals[k])) return vals[k];
    }
  }
  return vals[id];
}

extern "C" double get_fkeep(int col, int fid, rx_solving_options_ind *ind, int i) {
  // fid is the first data record of the id for keep
  int idx = _keepCovIdx[col];
  if (idx == 0) {
    double *vals = _keepCovPtrs[col];
    rx_solving_options* op = getRxSolve_()->op;
    int raw = fkeepRecord(vals + fid, ind, i, op->keep_interp);
    if (raw < 0) return NA_REAL;
    int id = fid + raw;
    double val = vals[id];
    if (op->keep_interp != 2 && (R_IsNA(val) || R_IsNaN(val))) {
      return fkeepFill(vals, id, fid, fid + ind->n_all_times_orig, op->keep_interp == 1 ? -1 : 1);
    }
    return val;
  }
  return ind->par_ptr[idx-1];
}

// The keep value of sorted record i of a subject whose records start at `fid`
extern "C" double get_fkeepRec(int col, rx_solving_options_ind *ind, int fid, int i) {
  double val;
  if (_keepCovIdx[col] == 0 &&
      rxTteKeepValue(ind, _keepCovPtrs[col] + fid, i,
                     getRxSolve_()->op->keep_interp == 0, &val)) {
    return val;
  }
  return get_fkeep(col, fid, ind, i);
}

extern "C" int get_fkeepType(int col) {
  List cur = keepFcovType[col];
  return as<int>(cur[0]);
}

extern "C" SEXP get_fkeepLevels(int col) {
  List cur = keepFcovType[col];
  return wrap(cur[1]);
}

extern "C" SEXP assign_fkeepAttr(int col, SEXP in) {
  List cur = keepFcovType[col];
  List attr = cur[2];
  RObject curRO = as<RObject>(in);
  CharacterVector attrN = attr.names();
  for (unsigned int i = 0; i < attr.size(); i++) {
    std::string curAttr = as<std::string>(attrN[i]);
    curRO.attr(curAttr) = attr[i];
  }
  return wrap(curRO);
}


extern "C" SEXP get_fkeepChar(int col, double val) {
  List cur = keepFcovType[col];
  StringVector levels = cur[1];
  if (R_IsNA(val) || R_IsNaN(val)) {
    return NA_STRING;
  }
  int i = (int)(val - 1.0);
  if (i < 0 || i >= levels.size()) {
    return NA_STRING;
  }
  return wrap(levels[i]);
}

extern "C" SEXP get_fkeepn() {
  SEXP names = keepFcov.attr("names");
  if (Rf_isNull(names)) {
    CharacterVector ret(0);
    return wrap(ret);
  }
  return names;
}

// Should sortIds() re-order the solve by accumulated run time?
//
// The throttle SUPPRESSES the sort for problems too small to gain from it: with
// `nall` subject-solves, `cores` threads and the `throttle` from
// ?setRxThreads, the sort is skipped when nall*throttle <= cores, and taken
// otherwise.  A single thread never reorders because there is no other thread
// to wait on.
//
// 64-bit because `throttle` is user-settable to any positive int
// (setRxThreads(throttle=) / rxode2_THROTTLE) and `nall` reaches INT_MAX, so
// the product overflows 32 bits; `cores` is widened rather than cast to
// unsigned so a non-positive value compares as itself.
static inline bool sortIdsWanted(int cores, uint32_t nall, int throttle) {
  return cores > 1 && (int64_t)nall * (int64_t)throttle > (int64_t)cores;
}

extern "C" SEXP _rxode2_sortIdsWanted_(SEXP coresS, SEXP nallS, SEXP throttleS) {
  int cores = Rf_asInteger(coresS), throttle = Rf_asInteger(throttleS);
  double nall = Rf_asReal(nallS);
  if (cores == NA_INTEGER || throttle == NA_INTEGER || ISNA(nall) ||
      nall < 0 || nall > (double)UINT32_MAX) {
    Rf_error("%s", _("'cores', 'nall' and 'throttle' must be non-NA, with 0 <= 'nall' <= 2^32-1"));
  }
  return Rf_ScalarLogical(sortIdsWanted(cores, (uint32_t)nall, throttle));
}

extern "C" void sortIds(rx_solve* rx, int ini) {
  rx_solving_options_ind* ind;
  uint64_t nSizeLong = (uint64_t)rx->nsim * (uint64_t)rx->nsub;
  if (nSizeLong > (uint64_t)INT_MAX) {
    rxSolveFree();
    stop(_("the combination of subjects (%u) and simulations (%u) is too large for rxSolve to handle"),
         rx->nsub, rx->nsim);
  }
  uint32_t nall = rx->nsub*rx->nsim;
  // Perhaps throttle this to nall*X
  if (ini == 2 && rx->ordId != NULL) return;
  if (ini) {
    if (_globals.ordId != NULL) free(_globals.ordId);
    _globals.ordId=NULL;
    rx->ordId = _globals.ordId = (int*)malloc(nall*sizeof(int));
    if (rx->ordId == NULL) {
      rxSolveFree();
      stop(_("memory for solve order could not be allocated"));
    }
    std::iota(rx->ordId,rx->ordId+nall,1);
  } else if (sortIdsWanted(rx->op->cores, nall, getThrottle())) {
    // Order the solve by each subject's accumulated run time, most expensive
    // first, so that a long solve is not what a thread picks up last.  Because
    // `solveTime` keeps accumulating, each pass re-ranks on everything solved
    // so far.
    //
    // Sorted here rather than through rxode2's .order1(): a caller invokes this
    // once per solve pass of an estimation, where .order1()'s data.table round
    // trip (~300us for a few hundred subjects) costs more than the ordering it
    // computes saves.  stable_sort on a descending comparator is
    // order(decreasing=TRUE): ties keep their original, ascending, position.
    //
    // rx->ordId is allocated by the ini branch above, which every caller of
    // this branch has already run (directly, or as sortIds(rx, 2)).
    std::vector<double> solveTime(nall);
    for (uint32_t i = 0; i < nall; i++) {
      ind = &(rx->subjects[i]);
      solveTime[i] = ind->solveTime;
    }
    std::vector<int> ord(nall);
    std::iota(ord.begin(), ord.end(), 0);
    std::stable_sort(ord.begin(), ord.end(),
                     [&solveTime](int a, int b) { return solveTime[a] > solveTime[b]; });
    for (uint32_t i = 0; i < nall; i++) rx->ordId[i] = ord[i] + 1;
  }
}

struct rxSolve_t {
  bool updateObject;
  bool isRxSolve;
  bool isEnvironment;
  bool hasCmt;
  List mv;
  Nullable<LogicalVector> addDosing = R_NilValue;
  RObject timeUnitsU;
  bool addTimeUnits;
  List covUnits;
  RObject par1;
  bool usePar1 = false;
  bool par1cbind = false;
  bool finalPar1 = false;
  bool par1Keep = false;
  bool swappedEvents = false;
  RObject par1ini;
  NumericVector initsC;
  uint32_t nSize;
  bool fromIni = false;
  IntegerVector eGparPos;
  NumericVector fixedPar; // values of the RX_PAR_FIXED parameters
  CharacterVector sigmaN;
  CharacterVector omegaN;
  NumericVector parNumeric;
  DataFrame parDf;
  NumericMatrix parMat;
  int parType = 1;
  int nPopPar = 1;
  CharacterVector nmP;
  NumericVector mvIni;
  int nsvar;
  bool idFactor;
  bool labelID;
  bool warnIdSort;
  CharacterVector idLevels;
  bool convertInt = false;
  bool throttle = false;
  int maxItemsPerId = 0;
  bool hasICov = false;
};

SEXP rxSolve_(const RObject &obj, const List &rxControl, const Nullable<CharacterVector> &specParams,
              const Nullable<List> &extraArgs, const RObject &params, const RObject &events,
              const RObject &inits, const int setupOnly);


// This will update the rxSolve object with any new features
//
static inline SEXP rxSolve_update(const RObject &object,
                                  const List &rxControl,
                                  const Nullable<CharacterVector> &specParams,
                                  const Nullable<List> &extraArgs,
                                  const RObject &params,
                                  const RObject &events,
                                  const RObject &inits,
                                  rxSolve_t* rxSolveDat){
  bool update_params = false,
    update_events = false,
    update_inits = false;
  if (specParams.isNull()){
    warning(_("No additional parameters were specified, returning original object"));
    return object;
  }
  CharacterVector specs = CharacterVector(specParams);
  int n = specs.size(), i;
  for (i = n; i--;){
    if (as<std::string>(specs[i]) == "params")
      update_params = true;
    else if (as<std::string>(specs[i]) == "events")
      update_events = true;
    else if (as<std::string>(specs[i]) == "inits")
      update_inits = true;
  }
  // Now update
  Environment e;
  List lobj;
  if (rxSolveDat->isRxSolve){
    lobj = as<List>(object);
    CharacterVector classattr = object.attr("class");
    e = as<Environment>(classattr.attr(".rxode2.env"));
  } else  { // if (rxIs(object, "environment"))
    e = as<Environment>(object);
    lobj = as<List>(e["obj"]);
  }
  getRxModels();
  if (e.exists(".params.dat")){
    e.remove(".params.dat");
  }
  if (e.exists("counts")){
    e.remove("counts");
  }
  // Remove cached event-table functions to be re-created from .args.events
  for (int _i = 0; etCacheNames[_i] != nullptr; _i++) {
    if (e.exists(etCacheNames[_i])) e.remove(etCacheNames[_i]);
  }
  if(e.exists(".sigma")){
    if (Rf_isMatrix(e[".sigma"])) {
      _rxModels[".sigma"]=as<NumericMatrix>(e[".sigma"]);
    }
  }
  if(e.exists(".sigmaL")){
    _rxModels[".sigmaL"]=as<List>(e[".sigmaL"]);
  }
  if(e.exists(".omegaL")){
    _rxModels[".omegaL"] = as<List>(e[".omegaL"]);
    _rxModels[".omegaN"] = as<CharacterVector>(e[".omegaN"]);
  }
  if(e.exists(".thetaL")){
    _rxModels[".thetaL"] = as<List>(e[".thetaL"]);
  }
  if(e.exists(".theta")){
    _rxModels[".theta"] = as<NumericMatrix>(e[".theta"]);
  }
  RObject new_params;
  RObject new_events;
  if (rxIs(params, "rx.event")){
    new_events = params;
    new_params = events;
  } else {
    new_params = update_params ? params : e[".args.params"];
    new_events = update_events ? events : e[".args.events"];
  }

  RObject new_inits = update_inits ? inits : e[".args.inits"];
  List newRxControl = clone(rxControl);
  RObject new_object = as<RObject>(e[".args.object"]);
  newRxControl[Rxc_updateObject] = false;
  List dat = as<List>(rxSolve_(new_object, newRxControl, R_NilValue, extraArgs,
                               new_params, new_events, new_inits, 0));
  if (rxSolveDat->updateObject && as<bool>(e[".real.update"])){
    List old = lobj;
    //Should I zero out the List...?
    CharacterVector oldNms = old.names();
    CharacterVector nms = dat.names();
    if (oldNms.size() == nms.size()){
      int i;
      for (i = 0; i < nms.size(); i++){
        old[as<std::string>(nms[i])] = as<SEXP>(dat[as<std::string>(nms[i])]);
      }
      old.attr("class") = dat.attr("class");
      old.attr("row.names") = dat.attr("row.names");
      if (update_events) {
        e[".args.events"] = new_events;
      }
      return old;
    } else {
      warning(_("can not update object"));
      return dat;
    }
  }
  e[".real.update"] = true;
  return dat;
}

// This updates the event table with sequences and other similar items
// This is useful when there is an event table without any
// observations in it.  This is the way that deSolve/mrgsolve handles
// events.
// The sampling times rxSolve() adds to an event table without observations,
// from rxControl's from/to/by/length.out (to defaults to the last TIME + 24)
static inline NumericVector rxEv1SampleTimes(const List &rxControl,
                                             List evTrans,
                                             rx_solve *rx) {
  int lenOut = 200;
  double by = NA_REAL;
  double to;
  double from = 0.0;
  NumericVector tmp;
  IntegerVector tmpI;
  if (rxIsNumInt(rxControl[Rxc_from])){
    tmp = asNv(rxControl[Rxc_from], "from");
    if (tmp.size() != 1){
      rxSolveFree();
      stop(_("'from' must be of length 1"));
    }
    from = tmp[0];
  }
  if (rxIsNumInt(rxControl[Rxc_to])){
    tmp = asNv(rxControl[Rxc_to], "to");
    if (tmp.size() != 1){
      rxSolveFree();
      stop(_("'to' must be of length 1"));
    }
    to = tmp[0];
  } else {
    to = (max(as<NumericVector>(evTrans["TIME"]))+24);
  }
  if (rxIsNumInt(rxControl[Rxc_by])){
    tmp = asNv(rxControl[Rxc_by], "by");
    if (tmp.size() != 1){
      rxSolveFree();
      stop(_("'by' must be of length 1"));
    }
    by = tmp[0];
  }
  if (rxIsNumInt(rxControl[Rxc_length_out])){
    tmpI = asIv(rxControl[Rxc_length_out], "length.out");
    if (tmpI.size() != 1){
      rxSolveFree();
      stop(_("'length.out' must be of length 1"));
    }
    lenOut = tmpI[0];
    if (!ISNA(by)){
      // Matches seq(0,1,by=0.1,length.out=3)
      rxSolveFree();
      stop(_("cannot use both 'by' and 'length.out' for rxode2 simulations"));
    }
    by = (to-from)/(lenOut-1);
  } else if (ISNA(by)) {
    lenOut=200;
    by = (to-from)/(lenOut-1);
  } else {
    lenOut= (int)((to-from)/by+1.0);
  }
  NumericVector newObs(lenOut);
  // ((to - from)/(length.out - 1))
  for (int i = lenOut; i--;){
    newObs[i]=by*i+from;
  }
  rx->nobs2 = lenOut;
  return newObs;
}

// An rxEt event table without observations gets rxSolve()'s sampling times
static inline void rxEv1UpdateRxEt(const RObject &obj, const List &rxControl,
                                   RObject &ev1, rxSolve_t* rxSolveDat,
                                   rx_solve *rx, Function &etTransR) {
  CharacterVector cls = ev1.attr("class");
  List etE = cls.attr(".rxode2.lst");
  int nobs = asInt(etE["nobs"], "nobs");
  if (nobs != 0) return;
  // KEEP/DROP?
  if (rxSolveDat->hasICov) {
    Rf_warningcall(R_NilValue, "'iCov' ignored when there are no samples/observations in the input dataset");
  }
  List ev1a;
  {
    // no 'iCov' here: quiet its string-comparison warnings
    rxEtTransStrCmpQuietGuard strCmpQuiet(rxSolveDat->hasICov);
    ev1a = etTransR(ev1, obj, rxSolveDat->hasCmt,
                    false, false, true, R_NilValue,
                    rxControl[Rxc_keepF],
                    rxControl[Rxc_addlKeepsCov],
                    rxControl[Rxc_addlDropSs],
                    rxControl[Rxc_ssAtDoseTime],
                    R_NilValue,
                    rxControlTieOrder(rxControl),
                    rxControlResetCancelsPending(rxControl),
                    rxControlCheckModeledRateDur(rxControl));
  }
  rxSolveDat->labelID=true;
  CharacterVector tmpC = ev1a.attr("class");
  List tmpL = tmpC.attr(".rxode2.lst");
  rxSolveDat->idLevels = asCv(tmpL[RxTrans_idLvl], "idLvl");
  List keep = tmpL[0];
  keepFcov=keep;
  keepFcovType = tmpL[1];
  rx->nKeepF = keepFcov.size();
  NumericVector newObs = rxEv1SampleTimes(rxControl, ev1a, rx);
  Function etFun = getRxFn("et");
  ev1 = etFun(ev1, wrap(newObs));
  {
    rxEtTransStrCmpQuietGuard strCmpQuiet(rxSolveDat->hasICov);
    ev1 = etTransR(ev1, obj, rxSolveDat->hasCmt,
                   false, false, false, R_NilValue,
                   rxControl[Rxc_keepF], rxControl[Rxc_addlKeepsCov],
                   rxControl[Rxc_addlDropSs], rxControl[Rxc_ssAtDoseTime],
                   R_NilValue,
                   rxControlTieOrder(rxControl),
                   rxControlResetCancelsPending(rxControl),
                   false, // the doses were checked above
                   rxControlAddlDropPastObs(rxControl));
  }
}

// Each hom group's first translated row and row count (-1/0 when it has none)
static inline void rxEv1HomGroupRows(const IntegerVector &idKeep, int nHomGroups,
                                     std::vector<int> &rowStart,
                                     std::vector<int> &rowLen) {
  for (int _i = 0; _i < idKeep.size(); ++_i) {
    int rid = idKeep[_i];
    if (rid < 1 || rid > nHomGroups) continue;
    int gi = rid - 1;
    if (rowStart[gi] == -1) rowStart[gi] = _i;
    rowLen[gi]++;
  }
}

// One keep vector with each group's rows repeated once per real id
static inline NumericVector rxEv1ExpandKeepOne(const NumericVector &cur, int expandedRows,
                                               const List &homGroups0,
                                               const std::vector<int> &rowStart,
                                               const std::vector<int> &rowLen) {
  NumericVector out(expandedRows, NA_REAL);
  int at = 0;
  for (int gi = 0; gi < homGroups0.size(); ++gi) {
    if (rowStart[gi] == -1 || rowLen[gi] == 0) continue;
    int reps = Rf_length(homGroups0[gi]);
    for (int rep = 0; rep < reps; ++rep) {
      std::copy(cur.begin() + rowStart[gi],
                cur.begin() + rowStart[gi] + rowLen[gi],
                out.begin() + at);
      at += rowLen[gi];
    }
  }
  return out;
}

// Homogeneous/grouped event tables share representative translated rows across
// multiple real IDs; keep vectors must be expanded to match per-subject output order.
static inline void rxEv1ExpandKeepHomGroups(const RObject &ev1) {
  SEXP homGroupsS0 = Rf_getAttrib(ev1, Rf_install("rxHomGroups"));
  if (Rf_isNull(homGroupsS0) || keepFcov.size() == 0) return;
  DataFrame evDf = as<DataFrame>(ev1);
  IntegerVector idKeep = as<IntegerVector>(evDf[0]);
  int nRowsKeep = idKeep.size();
  List homGroups0 = as<List>(homGroupsS0);
  int nHomGroups = homGroups0.size();
  std::vector<int> rowStart(nHomGroups, -1);
  std::vector<int> rowLen(nHomGroups, 0);
  rxEv1HomGroupRows(idKeep, nHomGroups, rowStart, rowLen);
  int expandedRows = 0;
  for (int gi = 0; gi < nHomGroups; ++gi) {
    if (rowStart[gi] == -1 || rowLen[gi] == 0) continue;
    expandedRows += rowLen[gi] * Rf_length(homGroups0[gi]);
  }
  if (expandedRows <= 0 || expandedRows == nRowsKeep) return;
  for (int _k = 0; _k < keepFcov.size(); ++_k) {
    NumericVector cur = as<NumericVector>(keepFcov[_k]);
    if (cur.size() != nRowsKeep) continue;
    keepFcov[_k] = rxEv1ExpandKeepOne(cur, expandedRows, homGroups0, rowStart, rowLen);
  }
}

// Column positions of the translated table, cens/limit when it has them
static inline void rxEv1SetColumns(List &tmpL) {
  rxcEvid = 2;
  rxcTime = 1;
  rxcAmt = 3;
  rxcId = 0;
  rxcDv = 5;
  rxcIi = 4;
  int censAdd = as<int>(tmpL["censAdd"]);
  int limitAdd = as<int>(tmpL["limitAdd"]);
  if (censAdd == 1 && limitAdd == 1) {
    rxcCens = 6;
    rxcLimit = 7;
  } else if (censAdd == 1){
    rxcCens = 6;
    rxcLimit = -1;
  } else if (limitAdd == 1){
    rxcCens = -1;
    rxcLimit = 6;
  } else {
    rxcCens = -1;
    rxcLimit = -1;
  }
}

// The keep covariates of a translated table
static inline void rxEv1SetKeep(List &tmpL) {
  List keep0 = tmpL[RxTrans_keepL];
  List keep = keep0[0];
  _rxModels[".fkeep"] = keep0;
  keepFcov=keep;
  keepFcovType = keep0[1];
}

// Translates a data frame for model obj with etTransR() and reads the
// translation's ids, keep covariates and columns.  etTransR() hands back a
// table already translated for obj as it is and translates any other one,
// including a table translated for another model, whose columns and covariate
// positions follow that model.  It is called for obj's own table too: the
// Rcpp export it reaches syncs R's random number state, so the call is part
// of a seeded rxSolve()'s random numbers, and skipping it would change what
// a seeded solve draws from an already translated table.
static inline void rxEv1UpdateDf(const RObject &obj, const List &rxControl,
                                 RObject &ev1, rxSolve_t* rxSolveDat,
                                 rx_solve *rx, Function &etTransR) {
  List ev1k;
  bool dropPastObs = rxControlAddlDropPastObs(rxControl);
  {
    rxEtTransStrCmpQuietGuard strCmpQuiet(rxSolveDat->hasICov);
    ev1k = etTransR(ev1, obj, rxSolveDat->hasCmt,
                    false, false, true, R_NilValue,
                    rxControl[Rxc_keepF], rxControl[Rxc_addlKeepsCov],
                    rxControl[Rxc_addlDropSs], rxControl[Rxc_ssAtDoseTime],
                    R_NilValue,
                    rxControlTieOrder(rxControl),
                    rxControlResetCancelsPending(rxControl),
                    rxControlCheckModeledRateDur(rxControl),
                    dropPastObs);
  }
  CharacterVector tmpCk = ev1k.attr("class");
  List tmpLk = tmpCk.attr(".rxode2.lst");
  if (dropPastObs && asInt(tmpLk[RxTrans_nobs], "nobs") == 0) {
    // the sampling times span every dose: translate again with each repeat
    rxEtTransStrCmpQuietGuard strCmpQuiet(rxSolveDat->hasICov);
    ev1k = etTransR(ev1, obj, rxSolveDat->hasCmt,
                    false, false, true, R_NilValue,
                    rxControl[Rxc_keepF], rxControl[Rxc_addlKeepsCov],
                    rxControl[Rxc_addlDropSs], rxControl[Rxc_ssAtDoseTime],
                    R_NilValue,
                    rxControlTieOrder(rxControl),
                    rxControlResetCancelsPending(rxControl),
                    false); // the doses were checked above
    tmpCk = ev1k.attr("class");
    tmpLk = tmpCk.attr(".rxode2.lst");
  }
  if (asInt(tmpLk[RxTrans_nobs], "nobs") == 0) {
    rxSolveDat->labelID=true;
    rxSolveDat->idLevels = asCv(tmpLk[RxTrans_idLvl], "idLvl");
    rxEv1SetKeep(tmpLk);
    rx->nKeepF = keepFcov.size();
    NumericVector newObs = rxEv1SampleTimes(rxControl, ev1k, rx);
    Function asEtFun = getRxFn("as.et");
    Function etFun = getRxFn("et");
    RObject evEt = asEtFun(ev1);
    evEt = etFun(evEt, wrap(newObs));
    ev1 = etTransR(evEt, obj, rxSolveDat->hasCmt,
                   false, false, false, R_NilValue,
                   rxControl[Rxc_keepF], rxControl[Rxc_addlKeepsCov],
                   rxControl[Rxc_addlDropSs], rxControl[Rxc_ssAtDoseTime],
                   rxControl[Rxc_iCov],
                   rxControlTieOrder(rxControl),
                   rxControlResetCancelsPending(rxControl),
                   false, // the doses were checked above
                   dropPastObs);
  } else if (Rf_isNull(rxControl[Rxc_iCov])) {
    // Same arguments as ev1k; reuse it rather than translating twice
    ev1 = ev1k;
  } else {
    ev1 = etTransR(ev1, obj, rxSolveDat->hasCmt,
                   false, false, true, R_NilValue,
                   rxControl[Rxc_keepF], rxControl[Rxc_addlKeepsCov],
                   rxControl[Rxc_addlDropSs], rxControl[Rxc_ssAtDoseTime],
                   rxControl[Rxc_iCov],
                   rxControlTieOrder(rxControl),
                   rxControlResetCancelsPending(rxControl),
                   false, // the doses were checked above
                   dropPastObs);
  }
  rxSolveDat->labelID=true;
  CharacterVector tmpC = ev1.attr("class");
  List tmpL = tmpC.attr(".rxode2.lst");
  rxSolveDat->idLevels = asCv(tmpL[RxTrans_idLvl], "idLvl");
  rxEv1SetKeep(tmpL);
  rxEv1ExpandKeepHomGroups(ev1);
  rx->nKeepF = keepFcov.size();
  rxEv1SetColumns(tmpL);
}

// One factor's levels: its name, then each level
static inline void rxEv1AddFactor(rx_solve *rx, const char *name, SEXP lvl) {
  int len = Rf_length(lvl);
  addLine(&(rx->factorNames), "%s", name);
  for (int i = 0; i < len; i++) {
    addLine(&(rx->factors), "%s", CHAR(STRING_ELT(lvl, i)));
  }
  rx->factorNs[rx->hasFactors++] = len;
}

// SETUP factors for ID=="" and CMT="" etc
static inline void rxEv1SetFactors(rx_solve *rx, const RObject &ev1,
                                   rxSolve_t* rxSolveDat) {
  CharacterVector cls = ev1.attr("class");
  List tmpL = cls.attr(".rxode2.lst");
  rx->nobs2 = asInt(tmpL[RxTrans_nobs], "nobs");
  rxSolveDat->convertInt = (asInt(tmpL[RxTrans_idInfo], "idInfo")==1);
  CharacterVector clsEt = Rf_getAttrib(ev1, R_ClassSymbol);
  List e = clsEt.attr(".rxode2.lst");
  lineIni(&(rx->factors));
  lineIni(&(rx->factorNames));
  // ID factors are always present in etTrans; explicit in errors/call ID==""
  rxEv1AddFactor(rx, "ID", e[RxTrans_idLvl]);
  // CMT may or may not be present, but the compartment info is present
  rxEv1AddFactor(rx, "CMT", e[RxTrans_cmtInfo]);
  List lvlInfo = e[RxTrans_levelInfo];
  SEXP lvlInfoN = lvlInfo.attr("names");
  for (int i = Rf_length(lvlInfoN);i--;){
    SEXP cur = lvlInfo[i];
    if (Rf_isNull(cur)) continue;
    rxEv1AddFactor(rx, CHAR(STRING_ELT(lvlInfoN, i)), cur);
    if (rx->hasFactors >= 500){
      rxSolveFree();
      stop(_("rxode2 only supports 500 factors"));
    }
  }
}

static inline void rxSolve_ev1Update(const RObject &obj,
                                     const List &rxControl,
                                     const Nullable<CharacterVector> &specParams,
                                     const Nullable<List> &extraArgs,
                                     const RObject &params,
                                     RObject &ev1,
                                     const RObject &inits,
                                     rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  // the cached translator (R/etTran.R), so every translation site below is
  // served from the cache when the table, the model and the flags repeat
  Function etTransR = getRxFn(".rxEtTransCached");
  if (rxIs(ev1, "rxEt")) {
    rxEv1UpdateRxEt(obj, rxControl, ev1, rxSolveDat, rx, etTransR);
  }
  if (rxIs(ev1, "data.frame")) {
    rxEv1UpdateDf(obj, rxControl, ev1, rxSolveDat, rx, etTransR);
  }
  rxEtSetSensShift(rxSolveDat->mv);
  rx->hasFactors=0;
  if (rxIs(ev1, "rxEtTran")) {
    rxEv1SetFactors(rx, ev1, rxSolveDat);
  }
  _rxModels[".lastEv1"] = ev1;
}

// A homogeneous event table stores ONE representative subject per group and the
// real ids in `rxHomGroups`, so the raw record counts are one group's worth.
// Expand `rx->nall`/`nobs`/`nobs2`/`nevid9` the way the setup pass does -- the
// residual (`sigma`) draw is sized from these, and an unexpanded count simulates
// the residual for the first subject only.  Returns the expanded subject count,
// or 0 for a table that is not homogeneous, which is left untouched.
static inline unsigned int rxExpandHomGroupCounts(rx_solve *rx,
                                                  const RObject &ev1,
                                                  const IntegerVector &id,
                                                  const IntegerVector &evid) {
  RObject hgs = Rf_getAttrib(ev1, Rf_install("rxHomGroups"));
  if (Rf_isNull(hgs)) return 0;
  List hgl = as<List>(hgs);
  int nHg = hgl.size();
  unsigned int nSub0 = 0;
  for (int _hg = 0; _hg < nHg; ++_hg) {
    nSub0 += Rf_length(hgl[_hg]);
  }
  int nall = 0, nobs = 0, nobs2 = 0, evid9 = 0, nknot = 0;
  for (int _j = 0; _j < evid.size(); ++_j) {
    int _gi = id[_j] - 1;
    int _mult = (_gi >= 0 && _gi < nHg) ? Rf_length(hgl[_gi]) : 1;
    nall += _mult;
    if (isObs(evid[_j])) nobs += _mult;
    if (evid[_j] == 0) nobs2 += _mult;
    if (isHiddenEvid(evid[_j])) evid9 += _mult;
    if (evid[_j] == 8) nknot += _mult;
  }
  rx->nall = nall;
  rx->nobs = nobs;
  rx->nobs2 = nobs2;
  rx->nevid9 = evid9;
  rx->nknot = nknot;
  return nSub0;
}

// This function simulates individual parameter values and residual
// parameter values and then converts them to a data.frame.  This
// allows rxSolve_ to solve as if the user specified these parameters
// directly
static inline void rxSolve_simulate(const RObject &obj,
                                    const List &rxControl,
                                    const Nullable<CharacterVector> &specParams,
                                    const Nullable<List> &extraArgs,
                                    const RObject &params,
                                    const RObject &ev1,
                                    const RObject &inits,
                                    rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;

  RObject omega = rxControl[Rxc_omega];
  Nullable<NumericVector> omegaDf = asNNv(rxControl[Rxc_omegaDf], "omegaDf");
  bool omegaIsChol = asBool(rxControl[Rxc_omegaIsChol], "Rxc_omegaIsChol");

  LogicalVector simVariability = rxControl[Rxc_simVariability];

  bool thetaIsChol = asBool(rxControl[Rxc_thetaIsChol], "thetaIsChol");
  RObject tmpRO = rxControl[Rxc_thetaMat];
  Nullable<NumericMatrix> thetaMat;
  if (!Rf_isNull(tmpRO)) {
    NumericMatrix thetaMatIn = as<NumericMatrix>(tmpRO);
    NumericMatrix thetaMatOut;
    switch(rxNearPdChol(thetaMatOut, thetaMatIn, thetaIsChol)) {
    case rxNearPdChol_not_named:
      rxSolveFree();
      stop(_("'thetaMat' must be a named matrix"));
      break;
    case rxNearPdChol_zero_size:
    case rxNearPdChol_zero:
    case rxNearPdChol_isChol:
      break;
    case rxNearPdChol_nearpd_bad_chol:
    case rxNearPdChol_sympd_bad_chol:
      rxSolveFree();
      stop(_("error calculating 'chol(thetaMat)'"));
      break;
    case rxNearPdChol_bad_nearpd:
      stop(_("error trying to correct 'thetaMat' to be a symmetric, positive definite matrix"));
      break;
    case rxNearPdChol_nearpd_chol:
      warning(_("corrected 'thetaMat' to be a symmetric, positive definite matrix"));
    case rxNearPdChol_sympd_chol:
      break;
    }
    thetaMat = as<Nullable<NumericMatrix>>(wrap(thetaMatOut));
    thetaIsChol=true;
  } else {
    thetaMat = as<Nullable<NumericMatrix>>(tmpRO);
  }

  Nullable<NumericVector> thetaDf = asNNv(rxControl[Rxc_thetaDf], "thetaDf");



  RObject sigma= rxControl[Rxc_sigma];
  Nullable<NumericVector> sigmaDf= asNNv(rxControl[Rxc_sigmaDf], "sigmaDf");
  bool sigmaIsChol= asBool(rxControl[Rxc_sigmaIsChol], "sigmaIsChol");

  op->isChol = (int)(sigmaIsChol);
  unsigned int nSub = asUnsignedInt(rxControl[Rxc_nSub], "nSub");
  unsigned int nStud = asUnsignedInt(rxControl[Rxc_nStud], "nStud");
  double dfSub=asDouble(rxControl[Rxc_dfSub], "dfSub");
  double dfObs=asDouble(rxControl[Rxc_dfObs], "dfObs");

  bool simVar;
  if (simVariability[0] == NA_LOGICAL) {
    simVar = nStud > 1;
  } else {
    simVar = simVariability[0];
  }


  unsigned int nCoresRV = asUnsignedInt(rxControl[Rxc_nCoresRV], "nCoresRV");

  bool simSubjects = false;

  op->ncoresRV = nCoresRV;
  rx->nevid9 = 0;
  rx->nknot = 0;

  if (!thetaMat.isNull() || !rxIsNull(omega) || !rxIsNull(sigma)){
    // Simulated Variable3
    bool cbindPar1 = false;
    if (!rxIsNum(rxSolveDat->par1)){
      if (!thetaMat.isNull()) {
        rxSolveFree();
        stop(_("when specifying 'thetaMat' the parameters cannot be a 'data.frame'/'matrix'."));
      } else {
        cbindPar1 = true;
      }
    }
    unsigned int nSub0 = 0;
    int curObs = 0;
    rx->nall = 0;
    rx->nobs = 0;
    rx->nobs2 = 0;
    if (rxIs(ev1,"event.data.frame")||
        rxIs(ev1,"event.matrix")){
      if (rxcId > -1){
        DataFrame dataf = as<DataFrame>(ev1);
        IntegerVector id = as<IntegerVector>(dataf[rxcId]);
        IntegerVector evid  = as<IntegerVector>(dataf[rxcEvid]);
        int lastid= id[id.size()-1]+42;
        rx->nall = evid.size();
        int evid9=0;
        for (unsigned int j = rx->nall; j--;){
          if (lastid != id[j]){
            lastid=id[j];
            nSub0++;
          }
          if (isObs(evid[j])) rx->nobs++;
          if (evid[j] == 0) rx->nobs2++;
          if (isHiddenEvid(evid[j])) evid9++;
          if (evid[j] == 8) rx->nknot++;
        }
        rx->nevid9 = evid9;
        // Get true number of subjects if this is a homogenous event table.
        unsigned int hgSub = rxExpandHomGroupCounts(rx, ev1, id, evid);
        if (hgSub > 0) nSub0 = hgSub;
      } else {
        nSub0 =1;
        DataFrame dataf = as<DataFrame>(ev1);
        IntegerVector evid  = as<IntegerVector>(dataf[rxcEvid]);
        rx->nall = evid.size();
        int evid9=0;
        for (unsigned int j =rx->nall; j--;){
          if (isObs(evid[j])) rx->nobs++;
          if (evid[j] == 0) rx->nobs2++;
          if (isHiddenEvid(evid[j])) evid9++;
          if (evid[j] == 8) rx->nknot++;
        }
        rx->nevid9= evid9;
      }
    }
    if (simVar && nSub0 == nSub*nStud){
    } else if (nSub > 1 && nSub0 > 1 && nSub != nSub0){
      rxSolveFree();
      stop(_("provided multi-subject data (n=%d) trying to simulate a different number of subjects (n=%d)"), nSub0, nSub);
    } else if (nSub > 1 && nSub0 == 1) {
      nSub0 = nSub;
      simSubjects = true;
    } else if (nSub >= 1 && nSub0 == 1 && !rxIsNull(omega)) {
      nSub0 = nSub;
      simSubjects = true;
    }
    if (rxSolveDat->addDosing.isNull()){
      // only evid=0
      curObs= rx->nobs2;
    } else {
      LogicalVector addDosing1 = as<LogicalVector>(rxSolveDat->addDosing);
      if (LogicalVector::is_na(addDosing1[0])){
        curObs = rx->nall - rx->nevid9;
      } if (addDosing1[0]){
        curObs = rx->nall - rx->nevid9;
      } else {
        curObs = rx->nobs - rx->nevid9;
      }
    }
    if (rxIs(as<RObject>(thetaMat), "matrix")){
      if (!thetaIsChol){
        arma::mat tmpM = as<arma::mat>(thetaMat);
        if (tmpM.is_zero()) {
          setZeroMatrix(1);
        } else if (!tmpM.is_sympd()){
          rxSolveFree();
          stop(_("'thetaMat' must be symmetric"));
        }
      }
    }
    Nullable<NumericVector> params0 = R_NilValue;
    if (!cbindPar1) {
      params0 = as<Nullable<NumericVector>>(rxSolveDat->par1);
    }
    List lst = rxSimThetaOmega0(params0,
                               omega,
                               omegaDf,
                               asNv(rxControl[Rxc_omegaLower], "omegaLower"),
                               asNv(rxControl[Rxc_omegaUpper], "omegaUpper"),
                               omegaIsChol,
                               asStr(rxControl[Rxc_omegaSeparation], "omegaSeparation"),
                               asInt(rxControl[Rxc_omegaXform], "omegaXform"),
                               nSub0, thetaMat,
                               asNv(rxControl[Rxc_thetaLower], "thetaLower"),
                               asNv(rxControl[Rxc_thetaUpper], "thetaUpper"),
                               thetaDf, thetaIsChol, nStud,
                               sigma,
                               asNv(rxControl[Rxc_sigmaLower], "sigmaLower"),
                               asNv(rxControl[Rxc_sigmaUpper], "sigmaUpper"),
                               sigmaDf, sigmaIsChol,
                               asStr(rxControl[Rxc_sigmaSeparation], "sigmaSeparation"),
                               asInt(rxControl[Rxc_sigmaXform], "sigmaXform"),
                               nCoresRV, curObs,
                               dfSub, dfObs, simSubjects,
                               simVariability,
                               rxControl[Rxc_priorOmega],
                               rxControl[Rxc_priorOmegaEl],
                               asInt(rxControl[Rxc_priorPdRetry], "priorPdRetry"),
                               rxControl[Rxc_priorSigmaEl]);
    if (cbindPar1) {
      lst = cbindThetaOmega(rxSolveDat->par1, lst);
      rxSolveDat->par1cbind = true;
    } else {
      rxSolveDat->par1cbind = false;
    }
    rxSolveDat->warnIdSort = false;
    rxSolveDat->par1 =  as<RObject>(lst);
    rxSolveDat->usePar1=true;
    // The parameters are in the same format as they would be if they were
    // specified as part of the original dataset.
  }
}

// This will setup the parNumeric, parDf, or parMat for solving. It
// will also set the parameter type.
static inline void rxSolve_parSetup(const RObject &obj,
                                    const List &rxControl,
                                    const Nullable<CharacterVector> &specParams,
                                    const Nullable<List> &extraArgs,
                                    const CharacterVector& pars,
                                    const RObject &ev1,
                                    const RObject &inits,
                                    rxSolve_t* rxSolveDat){
  //  determine which items will be sampled from
  if (rxIsNumInt(rxSolveDat->par1)) {
    rxSolveDat->parNumeric = as<NumericVector>(rxSolveDat->par1);
    if (rxSolveDat->parNumeric.hasAttribute("names")){
      rxSolveDat->nmP = rxSolveDat->parNumeric.names();
    } else if (rxSolveDat->parNumeric.size() == pars.size()) {
      rxSolveDat->nmP = pars;
    } else {
      rxSolveFree();
      stop(_("if parameters are not named, they must match the order and size of the parameters in the model"));
    }
  } else if (rxIs(rxSolveDat->par1, "data.frame")) {
    rxSolveDat->parDf = as<DataFrame>(rxSolveDat->par1);
    rxSolveDat->parType = 2;
    rxSolveDat->nmP = rxSolveDat->parDf.names();
    rxSolveDat->nPopPar = rxSolveDat->parDf.nrows();
  } else if (rxSolveDat->par1cbind) {
    List tmp = as<List>(rxSolveDat->par1);
    rxSolveDat->parDf = as<DataFrame>(tmp[0]);
    rxSolveDat->parType = 2;
    rxSolveDat->nmP = rxSolveDat->parDf.names();
    rxSolveDat->nPopPar = rxSolveDat->parDf.nrows();
  } else if (rxIs(rxSolveDat->par1, "matrix")) {
    rxSolveDat->parMat = as<NumericMatrix>(rxSolveDat->par1);
    rxSolveDat->nPopPar = rxSolveDat->parMat.nrow();
    rxSolveDat->parType = 3;
    if (rxSolveDat->parMat.hasAttribute("dimnames")){
      Nullable<CharacterVector> colnames0 = as<Nullable<CharacterVector>>((as<List>(rxSolveDat->parMat.attr("dimnames")))[1]);
      if (colnames0.isNull()){
        if (rxSolveDat->parMat.ncol() == pars.size()){
          rxSolveDat->nmP = pars;
        } else {
          rxSolveFree();
          stop(_("if parameters are not named, they must match the order and size of the parameters in the model"));
        }
      } else {
        rxSolveDat->nmP = CharacterVector(colnames0);
      }
    } else if (rxSolveDat->parMat.ncol() == pars.size()) {
      rxSolveDat->nmP = pars;
    } else {
      rxSolveFree();
      stop(_("if parameters are not named, they must match the order and size of the parameters in the model"));
    }
  }
}

extern "C" void setupRxInd(rx_solving_options_ind* ind, int first) {
  ind->_newind    = -1;
  ind->allCovWarn = 0;
  ind->bT   = NA_REAL;
  ind->cacheME    = 0;
  ind->doSS   = 0;
  ind->dosenum    = 0;
  ind->err    = 0;
  ind->errExt = 0;
  ind->idx    = 0;
  ind->ixds   = 0;
  ind->lambda   = 1.0;
  ind->solved   = -1;
  ind->tfirst   = NA_REAL;
  ind->tlast    = NA_REAL;
  ind->tend     = NA_REAL;
  ind->curDose  = NA_REAL;
  ind->yj   = 0;
  ind->logitLow         = 0;
  ind->logitHi          = 1;
  ind->isIni            = 0;
  ind->_update_par_ptr_in = 0;
  ind->linCmtHparIndex  = -2;
  ind->autoMethod = 0;
  ind->autoCount  = 0;
  ind->autoHcur   = 0.0;
  ind->autoLastSwitchIntervals = 0;
  ind->autoStiffHlamb  = 0.0;
  ind->autoStiffIasti  = 0;
  ind->autoStiffNonsti = 0;
  ind->autoStiffNaccpt = 0;
  ind->autoBackoff     = 0;
  ind->solveThread     = 0;
  if (first){
    ind->solveTime  = 0.0;
    ind->nBadDose = 0;
    ind->wrongSSDur = 0;
    // tolFactor is the per-individual cumulative tolerance multiplier.
    // Initialized to 1.0 (no effect) here and intentionally NOT reset
    // on subsequent calls (first == 0) so that stiff individuals retain
    // their loosened tolerances across re-solves.
    ind->tolFactor = 1.0;
    // neqOverride = -1 means "use op->neq".  Reset on first allocation
    // only; downstream callers (e.g. nlmixr2est) set/restore this
    // per-call and we do not want to clobber an in-flight override.
    ind->neqOverride = -1;
  }
}

static inline NumericVector getMixUnif(const RObject &ev1)  {
  NumericVector mixUnif;
  rx_solve* rx = getRxSolve_();
  rx->input_mixnum = 0;
  if (rxIs(ev1, "rxEtTran")){
    CharacterVector tmpCls = ev1.attr("class");
    List e = tmpCls.attr(".rxode2.lst");
    RObject tmpO = e[RxTrans_mixUnif];
    if (!Rf_isNull(tmpO)){
      mixUnif = as<NumericVector>(tmpO);
      rx->input_mixnum = 1;
    }
  } else {
  }
  return mixUnif;
}

// A mixest supplied per individual (from the data or from iCov) arrives in
// mixunif carrying the >= 1.0 sentinel.  _mix() decodes that sentinel, but a
// model whose mix() call was expanded to rx_mixsel_<k>_ selectors never calls
// _mix() -- it reads ind->mixest directly -- so decode it here as well.
static inline void rxSetIndMix(rx_solving_options_ind* ind, unsigned int nsub,
                               const NumericVector& mixUnif) {
  ind->mixest = 0;
  if (nsub >= (unsigned int)mixUnif.size()) {
    ind->mixunif = rxunifmix(ind);
  } else {
    ind->mixunif = mixUnif[nsub];
    if (ind->mixunif >= 1.0) ind->mixest = (int) trunc(ind->mixunif);
  }
}

// hmax=NA: mean time difference + hmaxSd*sd; the sd needs >= 2 differences
static inline double rxHmaxMean(double mean, double ss, double n, double hmaxSd) {
  if (n < 2.0 || hmaxSd == 0.0 || !(ss > 0.0)) return mean;
  return mean + hmaxSd*sqrt(ss/(n-1));
}

double rxHmaxUserG = 0.0;   // the hmax the user gave, 0 when it is taken from the data (ros4's step limit, ros4.cpp)
// A computed hmax (hmax=NA or NULL) comes from the observation spacing, which
// can be far smaller than the longest stretch a solve covers in one call (a
// record gap or a steady-state interval); keep the cap from spending more than
// half of maxsteps there (#2494)
static inline double rxHmaxFloor(double hmax, double maxSeg, int mxstep) {
  if (hmax > 0.0 && mxstep > 0 && maxSeg > 0.0) {
    double lo = 2.0*maxSeg/mxstep;
    if (hmax < lo) return lo;
  }
  return hmax;
}

// The longest stretch one solve call covers: the gap from the record before,
// or a dose's interval (its steady-state cycles)
static inline void rxHmaxSeg(double *seg, bool hasPrev, double tPrev, double t,
                             bool dose, double ii) {
  if (hasPrev && t - tPrev > *seg) *seg = t - tPrev;
  if (dose && R_FINITE(ii) && ii > *seg) *seg = ii;
}

// Add RX_NOT_DATA to the records etTrans() lists in "rxNotData" (1-based)
static inline void rxSolve_markNotData(const RObject &ev1, int nr) {
  SEXP rowS = Rf_getAttrib(ev1, Rf_install("rxNotData"));
  if (TYPEOF(rowS) != INTSXP || Rf_length(rowS) == 0) return;
  if (_globals.gpkSkip == NULL) {
    _globals.gpkSkip = (int*)rxMemCalloc(gRecordLinks, nr, sizeof(int));
    if (_globals.gpkSkip == NULL) {
      rxSolveFree();
      (Rf_errorcall)(R_NilValue, "%s", _("can not allocate enough memory to load record types"));
    }
  }
  int *ip = INTEGER(rowS);
  for (int k = 0; k < Rf_length(rowS); ++k) {
    if (ip[k] >= 1 && ip[k] <= nr) _globals.gpkSkip[ip[k] - 1] |= RX_NOT_DATA;
  }
}

// Loads *dst from the event table's `attr` attribute, 1-based (record,
// linked) row pairs, stored as the offset from the record to its linked row
static inline void rxSolve_loadRowLink(SEXP ev1, int nr, const char *attr,
                                       int **dst) {
  if (*dst != NULL) free(*dst);
  *dst = NULL;
  SEXP linkS = Rf_getAttrib(ev1, Rf_install(attr));
  if (TYPEOF(linkS) != INTSXP || Rf_length(linkS) < 2) return;
  *dst = (int*)rxMemCalloc(gRecordLinks, nr, sizeof(int));
  if (*dst == NULL){
    rxSolveFree();
    stop(_("can not allocate enough memory to load record types"));
  }
  int *ip = INTEGER(linkS);
  for (int k = 0; k + 1 < Rf_length(linkS); k += 2) {
    int r0 = ip[k] - 1, p0 = ip[k+1] - 1;
    if (r0 >= 0 && r0 < nr && p0 >= 0 && p0 < r0) (*dst)[r0] = p0 - r0;
  }
}

// This loops through the data to put each individual into the
// approiate data structure.
// At the same time calculate hmax per individual as well
// in the overall population.
// remembers where the observation's own columns sit among the covariates (op->obsCov)
static inline void rxNoteObsCov(rx_solving_options *op, const char *name, int len, int ncov) {
  if (len == 2 && !strncmpci(name, "DV", 2)) op->obsCov[0] = ncov + 1;
  if (len == 4 && !strncmpci(name, "CENS", 4)) op->obsCov[1] = ncov + 1;
  if (len == 5 && !strncmpci(name, "LIMIT", 5)) op->obsCov[2] = ncov + 1;
}

static inline void rxSolve_datSetupHmax(const RObject &obj, const List &rxControl,
                                        const Nullable<CharacterVector> &specParams,
                                        const Nullable<List> &extraArgs,
                                        CharacterVector& pars,
                                        const RObject &ev1,
                                        const RObject &inits,
                                        rxSolve_t* rxSolveDat){
  Nullable<NumericVector> hmax = asNNv(rxControl[Rxc_hmax], "hmax");
  bool doMean=false;
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  rx_solving_options_ind* ind;
  double tmp, hmax1 = 0.0, hmax1m = 0.0, hmax1mo, hmax1s=0.0,
    hmax1n=0.0, hmax2 = 0.0, hmax2m = 0.0, hmax2mo, hmax2s=0.0,
    hmax2n=0.0, tlast, seg1 = 0.0, seg2 = 0.0;
  int i, j;
  unsigned int nsub = 0;
  unsigned int nobs = 0, ndoses = 0;

  int ncov =0, curcovi = 0;

  NumericVector mixUnif = getMixUnif(ev1);

  if (rxIs(ev1,"event.data.frame")||
      rxIs(ev1,"event.matrix")){
    // data.frame or matrix
    double hmax0 = 0.0;
    if (!hmax.isNull()){
      NumericVector hmax00(hmax);
      hmax0 = hmax00[0];
      if (NumericVector::is_na(hmax00[0])){
        hmax0 = 0.0;
        doMean = true;
      } else {
        hmax0 = hmax00[0];
        if (fabs(hmax0) < sqrt(DBL_EPSILON)) {
          doMean = true;
          hmax0 = 0.0;
        }
      }
    }
    rxHmaxUserG = hmax0;
    DataFrame dataf = as<DataFrame>(ev1);
    CharacterVector dfNames = dataf.names();
    int dfN = dfNames.size();
    SEXP homGroupsS = Rf_getAttrib(ev1, Rf_install("rxHomGroups"));
    bool hasHomGroups = !Rf_isNull(homGroupsS);
    List homGroups;
    int homNsub = 0;
    if (hasHomGroups) {
      homGroups = as<List>(homGroupsS);
      for (int hg = 0; hg < homGroups.size(); ++hg) {
        homNsub += Rf_length(homGroups[hg]);
      }
    }
    IntegerVector evid  = as<IntegerVector>(dataf[rxcEvid]);
    IntegerVector si = as<IntegerVector>(rxSolveDat->mv[RxMv_state_ignore]);
    IntegerVector strLhs = as<IntegerVector>(rxSolveDat->mv[RxMv_lhsStr]);
    if (_globals.gevid != NULL) free(_globals.gevid);
    _globals.gevid = (int*)calloc(3*evid.size()+dfN*2+ strLhs.size(), sizeof(int));
    if (_globals.gevid == NULL){
      rxSolveFree();
      stop(_("can not allocate enough memory to load 'evid'"));
    }
    _globals.gevid_dfN = (int64_t)dfN;
    std::copy(evid.begin(),evid.end(), &_globals.gevid[0]);
    _globals.gidose = _globals.gevid + evid.size();
    _globals.gcens = _globals.gidose + evid.size();
    _globals.gpar_cov = _globals.gcens + evid.size();//[dfN];
    _globals.gpar_covInterp = _globals.gpar_cov + dfN; // [dfN]
    _globals.glhs_str = _globals.gpar_covInterp + dfN; // [strLhs.size()]
    std::copy(strLhs.begin(),strLhs.end(), &_globals.glhs_str[0]);
    // fixed infusion start/stop pairs etTrans() recorded as 1-based row pairs
    // (nlmixr2/rxode2#1348), stored per record as the offset to the mate
    if (_globals.ginfPair != NULL) free(_globals.ginfPair);
    _globals.ginfPair = NULL;
    SEXP infPairS = Rf_getAttrib(ev1, Rf_install("rxInfPair"));
    bool infPairRec = (TYPEOF(infPairS) == INTSXP && Rf_length(infPairS) > 1);
    // etTrans() records a pairing only for the infusions the start/stop scans
    // would pair wrongly, so without one those scans walk the subject's whole
    // dose list for every infusion record (nlmixr2/rxode2#3115).
    // rxFillInfusionPairs() writes the pairing they would reach for the rest,
    // per subject below, so the table is kept for any fixed rate or duration
    // infusion and not only for a recorded pairing.
    // A model that pushes doses while solving (evid_(), bolus(), infuse(), ...)
    // adds records after this runs, and the scans pair over the records as they
    // stand then, so such a model keeps the scans and whatever etTrans()
    // recorded (etTrans() declines its own work for these models the same way,
    // src/etTran.cpp).
    SEXP mvFlagsIP = rxSolveDat->mv[RxMv_flags];
    bool infPairPush = (TYPEOF(mvFlagsIP) == INTSXP &&
                        Rf_length(mvFlagsIP) > RxMvFlag_evid_ &&
                        INTEGER(mvFlagsIP)[RxMvFlag_evid_] != 0);
    bool infPairFix = false;
    for (int k = infPairPush ? 0 : evid.size(); k--;) {
      int e = _globals.gevid[k];
      if (!isDose(e)) continue;
      int wh, dCmt, wh100, whI, wh0;
      getWh(e, &wh, &dCmt, &wh100, &whI, &wh0);
      if (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) {
        infPairFix = true;
        break;
      }
    }
    if (infPairRec || infPairFix) {
      int nr = evid.size();
      _globals.ginfPair = (int*)rxMemCalloc(gRecordLinks, nr, sizeof(int));
      if (_globals.ginfPair == NULL){
        rxSolveFree();
        stop(_("can not allocate enough memory to load infusion pairing"));
      }
      int *ip = infPairRec ? INTEGER(infPairS) : NULL;
      for (int k = 0; infPairRec && k + 1 < Rf_length(infPairS); k += 2) {
        int s0 = ip[k] - 1, e0 = ip[k+1] - 1;
        if (s0 < 0 || s0 >= nr) continue;
        if (ip[k+1] == 0) {
          // a fixed-infusion start with no stop record of its own
          _globals.ginfPair[s0] = RX_INF_UNPAIRED;
          continue;
        }
        if (e0 < 0 || e0 >= nr || s0 == e0) continue;
        _globals.ginfPair[s0] = e0 - s0;
        _globals.ginfPair[e0] = s0 - e0;
      }
    }
    // rows that are not data records, for PK-type time with nonmem=TRUE
    // (rxode2#1429), as 1-based row numbers
    if (_globals.gpkSkip != NULL) free(_globals.gpkSkip);
    _globals.gpkSkip = NULL;
    SEXP pkSkipS = Rf_getAttrib(ev1, Rf_install("rxPkSkip"));
    if (TYPEOF(pkSkipS) == INTSXP && Rf_length(pkSkipS) > 0) {
      int nr = evid.size();
      _globals.gpkSkip = (int*)rxMemCalloc(gRecordLinks, nr, sizeof(int));
      if (_globals.gpkSkip == NULL){
        rxSolveFree();
        stop(_("can not allocate enough memory to load record types"));
      }
      int *ip = INTEGER(pkSkipS);
      for (int k = 0; k < Rf_length(pkSkipS); ++k) {
        if (ip[k] >= 1 && ip[k] <= nr) _globals.gpkSkip[ip[k] - 1] = 1;
      }
      // 2 marks the dose of an addl repeat, 2 + n when the dose it repeats is
      // n rows back (rxode2#1583)
      SEXP addlRepS = Rf_getAttrib(ev1, Rf_install("rxAddlRep"));
      SEXP addlParS = Rf_getAttrib(ev1, Rf_install("rxAddlParent"));
      if (TYPEOF(addlRepS) == INTSXP) {
        ip = INTEGER(addlRepS);
        int *pp = (TYPEOF(addlParS) == INTSXP &&
                   Rf_length(addlParS) == Rf_length(addlRepS)) ? INTEGER(addlParS) : NULL;
        for (int k = 0; k < Rf_length(addlRepS); ++k) {
          if (ip[k] < 1 || ip[k] > nr) continue;
          int off = (pp != NULL && pp[k] > 0 && pp[k] < ip[k]) ? pp[k] : 0;
          _globals.gpkSkip[ip[k] - 1] = 2 + off;
        }
      }
    }
    rxSolve_markNotData(ev1, evid.size());
    // the records a dose row expands to and that row's own record
    rxSolve_loadRowLink(ev1, evid.size(), "rxDoseRow", &_globals.gdoseRow);
    // addl repeats without their covariates and the dose record each repeats
    rxSolve_loadRowLink(ev1, evid.size(), "rxAddlCovDose", &_globals.gaddlParent);
    int ntot = 1;

    IntegerVector id(evid.size(), 1);
    if (rxcId > -1){
      id    = as<IntegerVector>(dataf[rxcId]);
      int nid = homNsub;
      if (!hasHomGroups) {
        int lastid = NA_INTEGER;
        nid = 0;
        for (int ii = 0; ii < id.size(); ii++){
          if (id[ii] != lastid){
            lastid = id[ii];
            nid++;
          }
        }
      }
      // One `rx_solving_options_ind` is needed per individual SOLVE, that is
      // `nsub*nsim`, which is `nPopPar` whenever the parameters were expanded
      // per subject (`nPopPar == 1` is a single population set, i.e. nsim=1 and
      // one solve per subject).  Multiplying nid by nPopPar over-allocated by a
      // factor of nsub: a large study then either exhausted memory or overflowed
      // `int` and reported "nothing to solve" (nlmixr2/nlmixr2#412).
      if (nid == 0 || rxSolveDat->nPopPar == 0) {
        // both were 0 under the old expression too, so the ntot <= 0 guard
        // below keeps firing exactly where it used to
        ntot = 0;
      } else if (nid > rxSolveDat->nPopPar) {
        ntot = nid;
      } else {
        ntot = rxSolveDat->nPopPar;
      }
    } else {
      if (rxSolveDat->nPopPar != 0) ntot = rxSolveDat->nPopPar;
    }

    NumericVector time0 = dataf[rxcTime];
    // Get the range

    if (rxIs(time0, "units")){
      rxSolveDat->addTimeUnits=true;
      rxSolveDat->timeUnitsU=time0.attr("units");
    }

    tlast = time0[0];
    // - all_times
    if (ntot <= 0) {
      rxSolveFree();
      stop(_("nothing to solve"));
    }
    rxOptionsIniEnsure(ntot, op->cores);
    if (_globals.gall_times != NULL) free(_globals.gall_times);
    _globals.gall_times = (double*)calloc(5*time0.size(), sizeof(double));
    _globals.gall_times_n = (int64_t)time0.size();
    std::copy(time0.begin(), time0.end(), &_globals.gall_times[0]);
    _globals.gdv = _globals.gall_times + time0.size(); // Perhaps allocate zero size if missing?
    _globals.gamt = _globals.gdv + time0.size();
    _globals.gii = _globals.gamt + time0.size();
    _globals.glimit=_globals.gii + time0.size();
    NumericVector dv;
    if (rxcDv > -1){
      dv = as<NumericVector>(dataf[rxcDv]);
      std::copy(dv.begin(), dv.end(), &_globals.gdv[0]);
    }
    IntegerVector cens;
    rx->cens=0;
    if (rxcCens > -1){
      cens = as<IntegerVector>(dataf[rxcCens]);
      std::copy(cens.begin(), cens.end(), &_globals.gcens[0]);
      rx->cens=1;
    }
    NumericVector limit;
    rx->limit=0;
    if (rxcLimit > -1){
      rx->limit=1;
      limit = as<NumericVector>(dataf[rxcLimit]);
      std::copy(limit.begin(), limit.end(), &_globals.glimit[0]);
    }
    NumericVector amt   = dataf[rxcAmt];
    NumericVector datIi(amt.size());
    if (rxcIi > -1){
      datIi = as<NumericVector>(dataf[rxcIi]);
    } else {
      std::fill_n(datIi.begin(), datIi.size(), 0.0);
    }
    // a paired stop's ii holds etTrans()'s count back to its start, not an
    // interval; the solve has the pair itself
    auto recordIi = [&](int i) {
      bool counted = _globals.ginfPair != NULL && _globals.ginfPair[i] < 0 &&
        _globals.ginfPair[i] != RX_INF_UNPAIRED && datIi[i] > 0.0;
      return counted ? 0.0 : datIi[i];
    };
    ncov = 0;
    std::vector<int> covPos(dfN);
    curcovi=0;
    IntegerVector interp0 = as<IntegerVector>(rxSolveDat->mv[RxMv_interp]);
    //
    // linear, midpoint, spline and pchip interpolate between values
    bool isLinearOrMidpointInterp = op->is_locf == 0 || op->is_locf >= 3;
    op->cmtCov = -1;   // covariate index of the CMT covariate; -1 = none (single endpoint)
    op->obsCov[0] = op->obsCov[1] = op->obsCov[2] = 0;
    for (i = dfN; i--;){
      for (j = rx->npars; j--;){
        if (pars[j] == dfNames[i]){
          _globals.gpar_cov[ncov] = j+1;
          // We minus 2 here because that way that the covariates
          // interpolation will match the interpolation method defined in
          // the rxControl() object
          const char *curDf = dfNames[i];
          int curDfN = strlen(curDf);
          // cache the CMT covariate's covariate-index so getIndCmt can read the
          // per-observation endpoint (cov_ptr) without a per-call name comparison.
          if (op->cmtCov < 0 && curDfN == 3 && !strncmpci(curDf, "CMT", 3)) {
            op->cmtCov = ncov;
          }
          rxNoteObsCov(op, curDf, curDfN, ncov);
          _globals.gpar_covInterp[ncov] = interp0[j] - 2;
          // CMT selects the endpoint of each record, so it is never smoothed
          if (op->cmtCov == ncov &&
              (_globals.gpar_covInterp[ncov] >= 4 ||
               (_globals.gpar_covInterp[ncov] == -1 && op->is_locf >= 4))) {
            _globals.gpar_covInterp[ncov] = 1;
          }
          if ((isLinearOrMidpointInterp &&
               _globals.gpar_covInterp[ncov] == -1) ||
              _globals.gpar_covInterp[ncov] == 0 ||
              _globals.gpar_covInterp[ncov] >= 3) {
            // linear or midpoint extrapolation, make sure it isn't a
            // character/integer
            // factorName.line[0] == "ID"

            // the rest represent the character vectors that should
            // not be interpolated with anything by locf / nocb
            // change to locf if necessary.

            for (int ifct = 2; ifct < rx->factorNames.n; ++ifct) {
              const char *curFactor = rx->factorNames.line[ifct];
              if (!strncmpci(curDf, curFactor, curDfN)) {
                // This is a string/factor
                _globals.gpar_covInterp[ncov] = 1; //
                Rcpp::warning("changed '%s' interpolation to locf", curDf);
                break;
              }
            }
          }
          covPos[ncov] = i;
          ncov++;
        }
      }
    }
    // linCmt() advances each interval with the covariates at its middle, so it
    // cannot follow a linear ramp; refuse "linear" for a covariate that varies
    // within a subject and feeds the linCmt() parameters, rather than silently
    // giving the midpoint solution.  The dependencies (.rxLinCmtDepends) are
    // looked up only once a varying covariate is found.
    if (op->numLin > 0) {
      bool haveDeps = false;
      RObject linDeps = R_NilValue;
      for (int ic = 0; ic < ncov; ic++) {
        if (ic == op->cmtCov) continue;
        int curInterp = _globals.gpar_covInterp[ic];
        if (curInterp == -1) curInterp = op->is_locf;
        // linear, spline and pchip vary within an interval
        if (!(curInterp == 0 || curInterp == 4 || curInterp == 5)) continue;
        NumericVector curCov = as<NumericVector>(dataf[covPos[ic]]);
        int lastId = NA_INTEGER;
        double firstVal = NA_REAL;
        for (int ir = 0; ir < curCov.size(); ir++) {
          if (id[ir] != lastId) {
            lastId = id[ir];
            firstVal = NA_REAL;
          }
          double curVal = curCov[ir];
          if (ISNAN(curVal)) continue;
          if (ISNAN(firstVal)) {
            firstVal = curVal;
          } else if (curVal != firstVal) {
            std::string covName = as<std::string>(dfNames[covPos[ic]]);
            if (!haveDeps) {
              Environment rxode2ns = Environment::namespace_env("rxode2");
              Function linCmtDepends = rxode2ns[".rxLinCmtDepends"];
              linDeps = linCmtDepends(rxSolveDat->mv);
              haveDeps = true;
            }
            if (!Rf_isNull(linDeps)) {
              CharacterVector deps = as<CharacterVector>(linDeps);
              // the parameter name, which may differ in case from the column
              std::string parName = as<std::string>(pars[_globals.gpar_cov[ic] - 1]);
              bool feedsLin = false;
              for (int id0 = 0; id0 < deps.size(); id0++) {
                if (as<std::string>(deps[id0]) == parName) {
                  feedsLin = true;
                  break;
                }
              }
              if (!feedsLin) break;
            }
            rxSolveFree();
            stop(_("'%s' interpolation of time-varying covariate '%s' on a linCmt() parameter is not supported; use covsInterpolation = \"locf\", \"nocb\" or \"midpoint\" (or declare that interpolation for '%s' in the model), or write the model as ODEs"),
                 curInterp == 0 ? "linear" : (curInterp == 4 ? "spline" : "pchip"),
                 covName.c_str(), covName.c_str());
          }
        }
      }
    }
    // A calcSens3 jump at a moving event takes the time derivatives from the
    // right-hand side without a covariate's interpolation slope (#2117).  For
    // each covariate that varies within a subject under linear, spline or
    // pchip interpolation, .rxEventSens3CovCheck() is given the compartment
    // and infusion kind of those subjects' doses and refuses the solve when
    // the model's right-hand side reads it and a dose moves.
    // only a model with third-order sensitivity states (rx__sens_*_BY_*_BY_*_BY_*__)
    bool hasSens3 = false;
    {
      CharacterVector st3 = rxSolveDat->mv[RxMv_state];
      for (int is = 0; is < st3.size() && !hasSens3; is++) {
        std::string sn = as<std::string>(st3[is]);
        if (sn.compare(0, 9, "rx__sens_") != 0) continue;
        int nBy = 0;
        for (size_t pos = sn.find("_BY_"); pos != std::string::npos; pos = sn.find("_BY_", pos + 4)) nBy++;
        hasSens3 = nBy >= 3;
      }
    }
    // a resampled covariate (resample = TRUE, or named) can move to any
    // subject's doses
    SEXP rs3 = rxControl[Rxc_resample];
    bool resampleAll3 = TYPEOF(rs3) == LGLSXP && Rf_length(rs3) == 1 && LOGICAL(rs3)[0] == TRUE;
    for (int ic = 0; hasSens3 && ic < ncov; ic++) {
      int curInterp = _globals.gpar_covInterp[ic];
      if (curInterp == -1) curInterp = op->is_locf;
      if (!(curInterp == 0 || curInterp == 4 || curInterp == 5)) continue;
      bool resample3 = resampleAll3;
      if (TYPEOF(rs3) == STRSXP) {
        std::string covNm3 = as<std::string>(pars[_globals.gpar_cov[ic] - 1]);
        for (int ir = 0; ir < Rf_length(rs3) && !resample3; ir++) {
          resample3 = covNm3 == CHAR(STRING_ELT(rs3, ir));
        }
      }
      NumericVector curCov = as<NumericVector>(dataf[covPos[ic]]);
      std::unordered_set<int> varyIds;
      int lastId = NA_INTEGER;
      double firstVal = NA_REAL;
      for (int ir = 0; ir < curCov.size(); ir++) {
        if (id[ir] != lastId) {
          lastId = id[ir];
          firstVal = NA_REAL;
        }
        if (ISNAN(curCov[ir])) continue;
        if (ISNAN(firstVal)) {
          firstVal = curCov[ir];
        } else if (curCov[ir] != firstVal) {
          varyIds.insert(id[ir]);
        }
      }
      if (varyIds.empty()) continue;
      // 1-based compartment and kind (EVIDF_*) of the doses of those subjects;
      // a constant steady-state infusion, a turn-off, a phantom bolus or an
      // on-dose record moves nothing
      std::vector<int> doseCmt, doseKind;
      std::unordered_set<int> seen;
      for (int ir = 0; ir < evid.size(); ir++) {
        int e = evid[ir];
        if (e == NA_INTEGER || e < 100 || (!resample3 && varyIds.count(id[ir]) == 0)) continue;
        int wh, dCmt, wh100, whI, wh0;
        getWh(e, &wh, &dCmt, &wh100, &whI, &wh0);
        if (wh0 == EVID0_SSINF || wh0 == EVID0_OFF || wh0 == EVID0_ONDOSE ||
            (wh0 == EVID0_PHANTOM && whI == 0)) continue;
        if (!seen.insert((dCmt + 1) * 10 + whI).second) continue;
        doseCmt.push_back(dCmt + 1);
        doseKind.push_back(whI);
      }
      if (doseCmt.empty()) continue;
      CharacterVector trans3 = rxSolveDat->mv[RxMv_trans];
      CharacterVector prefix3 = CharacterVector::create(trans3[RxMvTrans_prefix]);
      CharacterVector cov3 = CharacterVector::create(pars[_globals.gpar_cov[ic] - 1]);
      IntegerVector interp3 = IntegerVector::create(curInterp);
      IntegerVector doseCmt3(doseCmt.begin(), doseCmt.end());
      IntegerVector doseKind3(doseKind.begin(), doseKind.end());
      Environment rxode2ns = Environment::namespace_env("rxode2");
      Function cov3Check = rxode2ns[".rxEventSens3CovCheck"];
      std::string msg = as<std::string>(
        cov3Check(prefix3, cov3, interp3, doseCmt3, doseKind3, rxSolveDat->mv));
      if (!msg.empty()) {
        rxSolveFree();
        stop("%s", msg.c_str());
      }
    }
    // Make sure the covariates are a #ncov * all times size
    if (_globals.gcov != NULL) free(_globals.gcov);
    _globals.gcov = (double*)calloc(ncov * amt.size(), sizeof(double));
    if (_globals.gcov == NULL){
      rxSolveFree();
      stop(_("can not allocate memory for the covariates"));
    }
    op->par_cov=&(_globals.gpar_cov[0]);
    op->lhs_str=&(_globals.glhs_str[0]);
    op->par_cov_interp = &(_globals.gpar_covInterp[0]);
    op->ncov=ncov;
    op->do_par_cov = (ncov > 0);
    // Each covariate column is copied out of dataf once per subject below.
    // Coerce every column to double once, here, so the copies read a plain
    // pointer.  A column that is already double is not copied at all, but an
    // integer column -- CMT, when the model reads it as a covariate -- would
    // otherwise be converted in full for each subject.  covD keeps the coerced
    // columns alive so covDp[] stays valid for the copies below.
    List covD(ncov);
    std::vector<double*> covDp(ncov, NULL);
    for (int ic = 0; ic < ncov; ic++) {
      NumericVector curCovD = as<NumericVector>(dataf[covPos[ic]]);
      covD[ic]  = curCovD;
      covDp[ic] = REAL(curCovD);
    }
    // Make sure the covariates are a #ncov * all times size
    int ids = id.size();
    // Get the number of subjects
    // Get the number of observations
    // Get the number of doses
    if (hasHomGroups) {
      int nall = 0, nobst=0, lasti =0, ii=0, nobs2t=0, nevid9=0, nknot=0;
      int groupNobs2 = 0, groupNevid9 = 0, groupNevid2 = 0, groupNknot = 0, groupHasEvid2 = 0;
      nsub = 0;
      j=0;
      rx->maxAllTimes=0;
      int lastId = id[0]-42;
      double groupHmax1 = 0.0, groupHmax1m = 0.0, groupHmax1mo = 0.0;
      double groupHmax1s = 0.0, groupHmax1n = 0.0;
      auto finalizeGroup = [&](int startRow) {
        if (nobs + ndoses == 0) return;
        int groupIndex = id[startRow] - 1;
        IntegerVector curIds = as<IntegerVector>(homGroups[groupIndex]);
        int groupNAll = ndoses + nobs;
        double *groupCov = &(_globals.gcov[curcovi]);
        for (ii = 0; ii < ncov; ii++){
          double *cur = covDp[ii];
          std::copy(cur+lasti, cur+lasti+groupNAll,
                    _globals.gcov+curcovi);
          curcovi += groupNAll;
        }
        double curHmax = hmax0;
        if (doMean) {
          curHmax = rxHmaxMean(groupHmax1m, groupHmax1s, groupHmax1n,
                               asDouble(rxControl[Rxc_hmaxSd], "hmaxSd"));
        } else if (hmax0 == 0.0) {
          curHmax = groupHmax1;
        }
        if (doMean || hmax0 == 0.0) curHmax = rxHmaxFloor(curHmax, seg1, op->mxstep);
        if (groupNAll > rx->maxAllTimes) rx->maxAllTimes = groupNAll;
        for (int gid = 0; gid < curIds.size(); ++gid) {
          ind = &(rx->subjects[nsub]);
          setupRxInd(ind, 1);
          ind->id               = nsub+1;
          ind->idReal           = curIds[gid];
          ind->all_times        = &_globals.gall_times[startRow];
          ind->dv               = &_globals.gdv[startRow];
          ind->limit            = &_globals.glimit[startRow];
          ind->cens             = &_globals.gcens[startRow];
          ind->evid             = &_globals.gevid[startRow];
          ind->idose            = &_globals.gidose[startRow];
          ind->dose             = &_globals.gamt[startRow];
          ind->ii               = &_globals.gii[startRow];
          ind->infPair          = _globals.ginfPair ? &_globals.ginfPair[startRow] : NULL;
          ind->pkSkip           = _globals.gpkSkip ? &_globals.gpkSkip[startRow] : NULL;
          ind->doseRow          = _globals.gdoseRow ? &_globals.gdoseRow[startRow] : NULL;
          ind->addlParent       = _globals.gaddlParent ? &_globals.gaddlParent[startRow] : NULL;
          ind->cov_ptr          = groupCov;
          ind->n_all_times      = groupNAll;
          ind->n_all_times_orig = groupNAll;
          ind->ndoses           = ndoses;
          // every id of a homogeneous group shares the one record slice, so
          // the pairing is written once for the group
          if (!infPairPush && gid == 0) rxFillInfusionPairs(ind);
          ind->nevid2           = groupNevid2;
          ind->HMAX             = curHmax;
          // A homogeneous group is ONE translated subject, so the per-id
          // mixest vector is indexed by the group, not by the expanded
          // subject counter.
          if (rx->mixnum) rxSetIndMix(ind, (unsigned int)groupIndex, mixUnif);
          nsub++;
        }
        if (groupHasEvid2) rx->hasEvid2 = 1;
        nall += groupNAll * curIds.size();
        nobst += nobs * curIds.size();
        nobs2t += groupNobs2 * curIds.size();
        nevid9 += groupNevid9 * curIds.size();
        nknot += groupNknot * curIds.size();
      };
      ndoses=0;
      nobs=0;
      tlast = NA_REAL;
      for (i = 0; i < ids; i++) {
        if (lastId != id[i]) {
          if (i != 0) {
            finalizeGroup(lasti);
          }
          lasti = i;
          lastId = id[i];
          j = i;
          ndoses = 0;
          nobs = 0;
          groupNobs2 = 0;
          groupNevid9 = 0;
          groupNknot = 0;
          groupNevid2 = 0;
          groupHasEvid2 = 0;
          groupHmax1m = 0.0;
          groupHmax1s = 0.0;
          groupHmax1n = 0.0;
          groupHmax1 = 0.0;
          seg1 = 0.0;
          tlast = NA_REAL;
        }
        _globals.gii[i] = recordIi(i);
        _globals.gamt[i] = amt[i];
        rxHmaxSeg(&seg1, i != lasti, i != lasti ? time0[i-1] : 0.0, time0[i],
                  isDose(_globals.gevid[i]), _globals.gii[i]);
        if (seg1 > seg2) seg2 = seg1;
        if (isDose(_globals.gevid[i])){
          _globals.gidose[j] = i-lasti;
          ndoses++;
          j++;
          if (_globals.gevid[i] == 3) {
            tlast = NA_REAL;
          }
        } else {
          nobs++;
          if (_globals.gevid[i] == 2) {
            groupNevid2++;
            groupHasEvid2 = 1;
          } else if (_globals.gevid[i] == 8) {
            // a hidden knot is no observation either
            groupNevid2++;
          }
          if (_globals.gevid[i] == 0) groupNobs2++;
          if (isHiddenEvid(_globals.gevid[i])) groupNevid9++;
          if (_globals.gevid[i] == 8) groupNknot++;
          if (!ISNA(tlast)) {
            tmp = time0[i]-tlast;
            if (tmp < 0){
              rxSolveFree();
              stop(_("data must be ordered by 'ID' and 'TIME' variables"));
            }
            groupHmax1n++;
            groupHmax1mo = groupHmax1m;
            groupHmax1m += (tmp-groupHmax1m)/groupHmax1n;
            groupHmax1s += (tmp-groupHmax1m)*(tmp-groupHmax1mo);
            hmax2n++;
            hmax2mo = hmax2m;
            hmax2m += (tmp-hmax2m)/hmax2n;
            hmax2s += (tmp-hmax2m)*(tmp-hmax2mo);
            if (tmp > groupHmax1){
              groupHmax1 = tmp;
              if (groupHmax1 > hmax2){
                hmax2 = groupHmax1;
              }
            }
          }
        }
        tlast = time0[i];
      }
      finalizeGroup(lasti);
      if (doMean){
        hmax2  = hmax2m;
      }
      rx->nobs = nobst;
      rx->nobs2 = nobs2t;
      rx->nall = nall;
      rx->nevid9 = nevid9;
      rx->nknot = nknot;
      if (doMean || hmax0 == 0.0){
        op->hmax2 = rxHmaxFloor(hmax2, seg2, op->mxstep);
      } else {
        op->hmax2 = hmax0;
      }
      rx->nsub= nsub;
    } else {
      int nall = 0, nobst=0, lasti =0, ii=0, nobs2t=0, nevid9=0, nknot=0;
      nsub = 0;
      ind = &(rx->subjects[0]);
      setupRxInd(ind, 1);
      j=0;
      rx->maxAllTimes=0;
      int lastId = id[0]-42;
      for (i = 0; i < ids; i++) {
        if (lastId != id[i]) {
          if (nall != 0) {
            // Finalize last solve.
            ind->n_all_times    = ndoses+nobs;
            ind->n_all_times_orig = ind->n_all_times;
            if (!infPairPush) rxFillInfusionPairs(ind);
            if (rx->mixnum) rxSetIndMix(ind, nsub, mixUnif);
            if (ind->n_all_times > rx->maxAllTimes) rx->maxAllTimes= ind->n_all_times;
            ind->cov_ptr = &(_globals.gcov[curcovi]);
            for (ii = 0; ii < ncov; ii++){
              double *cur = covDp[ii];
              std::copy(cur+lasti, cur+lasti+ind->n_all_times,
                        _globals.gcov+curcovi);
              curcovi += ind->n_all_times;
            }
            nsub++;
            if (doMean){
              ind->HMAX = rxHmaxMean(hmax1m, hmax1s, hmax1n,
                                     asDouble(rxControl[Rxc_hmaxSd], "hmaxSd"));
            } else if (hmax0 == 0.0){
              ind->HMAX = hmax1;
            } else {
              ind->HMAX = hmax0;
            }
            if (doMean || hmax0 == 0.0) ind->HMAX = rxHmaxFloor(ind->HMAX, seg1, op->mxstep);
            ind = &(rx->subjects[nsub]);
            setupRxInd(ind, 1);
          }
          // Setup the pointers.
          ind->id               = nsub+1;
          ind->idReal           = id[i];
          ind->all_times        = &_globals.gall_times[i];
          ind->dv = &_globals.gdv[i];
          ind->limit = &_globals.glimit[i];
          ind->cens = &_globals.gcens[i];
          ind->evid           = &_globals.gevid[i];
          ind->idose          = &_globals.gidose[i];
          ind->dose           = &_globals.gamt[i];
          ind->ii             = &_globals.gii[i];
          ind->infPair        = _globals.ginfPair ? &_globals.ginfPair[i] : NULL;
          ind->pkSkip         = _globals.gpkSkip ? &_globals.gpkSkip[i] : NULL;
          ind->doseRow        = _globals.gdoseRow ? &_globals.gdoseRow[i] : NULL;
          ind->addlParent     = _globals.gaddlParent ? &_globals.gaddlParent[i] : NULL;
          lasti = i;

          hmax1m=0.0;
          hmax1s=0.0;
          hmax1n=0.0;
          hmax1 = 0.0;
          seg1 = 0.0;
          lastId=id[i];
          j=i;
          ind->ndoses=0;
          ind->nevid2=0;
          ndoses=0;
          nobs=0;
          tlast = NA_REAL;
        }
        // Create index
        _globals.gii[i] = recordIi(i);
        _globals.gamt[i] = amt[i];
        rxHmaxSeg(&seg1, i != lasti, i != lasti ? time0[i-1] : 0.0, time0[i],
                  isDose(_globals.gevid[i]), _globals.gii[i]);
        if (seg1 > seg2) seg2 = seg1;

        if (isDose(_globals.gevid[i])){
          _globals.gidose[j] = i-lasti;
          ind->ndoses++;
          ndoses++; nall++; j++;
          if (_globals.gevid[i] == 3) {
            tlast = NA_REAL;
          }
        } else {
          nobs++; nobst++; nall++;
          if (_globals.gevid[i] == 2) {
            ind->nevid2++;
            rx->hasEvid2 = 1;
          } else if (_globals.gevid[i] == 8) {
            // a hidden knot is no observation either
            ind->nevid2++;
          }
          if (_globals.gevid[i] == 0) nobs2t++;
          if (isHiddenEvid(_globals.gevid[i])) nevid9++;
          if (_globals.gevid[i] == 8) nknot++;
          if (!ISNA(tlast)) {
            tmp = time0[i]-tlast;
            if (tmp < 0){
              rxSolveFree();
              stop(_("data must be ordered by 'ID' and 'TIME' variables"));
            }
            hmax1n++;
            hmax1mo = hmax1m;
            hmax1m += (tmp-hmax1m)/hmax1n;
            hmax1s += (tmp-hmax1m)*(tmp-hmax1mo);
            hmax2n++;
            hmax2mo = hmax2m;
            hmax2m += (tmp-hmax2m)/hmax2n;
            hmax2s += (tmp-hmax2m)*(tmp-hmax2mo);
            if (tmp > hmax1){
              hmax1 = tmp;
              if (hmax1 > hmax2){
                hmax2=hmax1;
              }
            }
          }
        }
        tlast = time0[i];
      }
      if (doMean){
        hmax2  = hmax2m;
      }
      rx->nobs = nobst;
      rx->nobs2 = nobs2t;
      rx->nall = nall;
      rx->nevid9 = nevid9;
      rx->nknot = nknot;
      // Finalize the prior individual
      ind->n_all_times    = ndoses+nobs;
      ind->n_all_times_orig = ind->n_all_times;
      if (!infPairPush) rxFillInfusionPairs(ind);
      if (rx->mixnum) rxSetIndMix(ind, nsub, mixUnif);
      if (ind->n_all_times > rx->maxAllTimes) rx->maxAllTimes= ind->n_all_times;
      ind->cov_ptr = &(_globals.gcov[curcovi]);
      for (ii = 0; ii < ncov; ii++){
        double *cur = covDp[ii];
        std::copy(cur+lasti, cur+lasti+ind->n_all_times,
                  _globals.gcov+curcovi);
        curcovi += ind->n_all_times;
      }
      if (doMean || hmax0 == 0.0){
        op->hmax2 = rxHmaxFloor(hmax2, seg2, op->mxstep);
      } else {
        op->hmax2 = hmax0;
      }
      nsub++;
      rx->nsub= nsub;
      if (doMean){
        ind->HMAX = rxHmaxMean(hmax1m, hmax1s, hmax1n,
                               asDouble(rxControl[Rxc_hmaxSd], "hmaxSd"));
      } else if (hmax0 == 0.0){
        ind->HMAX = hmax1;
      } else {
        ind->HMAX = hmax0;
      }
      if (doMean || hmax0 == 0.0) ind->HMAX = rxHmaxFloor(ind->HMAX, seg1, op->mxstep);
    }
  }
  if (!rxSplineCovSetup(rx, rx->nsub)) {
    rxSolveFree();
    stop(_("cannot allocate memory for the covariate splines"));
  }
}

// gParPos of a parameter whose value is in rxSolveDat->fixedPar: an optional
// input nothing supplies, or an option of the solve
#define RX_PAR_FIXED NA_INTEGER

// The value of rxControl(<option>) in a model; false when `par` does not name
// an option, or the option is not a single number (NULL is NA)
static inline bool rxSolve_controlPar(const List &rxControl, const char *par, double *val) {
  if (strncmp(par, "rxControl.", 10)) return false;
  RObject cur;
  if (rxControl.containsElementNamed(par + 10)) {
    cur = rxControl[par + 10];
  } else {
    // a control list saved before the option existed gets its default
    Function rxControlR = as<Function>(getRxFn("rxControl"));
    List def = rxControlR();
    if (!def.containsElementNamed(par + 10)) return false;
    cur = def[par + 10];
  }
  if (Rf_isNull(cur)) {
    *val = NA_REAL;
    return true;
  }
  if (Rf_length(cur) != 1) return false;
  switch (TYPEOF(cur)) {
  case REALSXP:
  case INTSXP:
  case LGLSXP:
    *val = Rf_asReal(cur);
    return true;
  }
  return false;
}

CharacterVector rxReadFirstGet(List mv);

// Warn for the data columns (etTrans() lists them), parameters and simulated
// effects that the model reads before it assigns them
static inline void rxSolve_readFirstWarn(rxSolve_t* rxSolveDat, const RObject &ev1) {
  CharacterVector readFirst = rxReadFirstGet(rxSolveDat->mv);
  if (readFirst.size() == 0) return;
  CharacterVector in;
  auto add = [&](const CharacterVector &names) {
    for (int j = 0; j < names.size(); ++j) {
      std::string v = as<std::string>(names[j]);
      if (std::find(readFirst.begin(), readFirst.end(), v) != readFirst.end()) in.push_back(v);
    }
  };
  SEXP data = Rf_getAttrib(Rf_getAttrib(ev1, R_ClassSymbol), Rf_install("readFirst"));
  if (!Rf_isNull(data)) add(data);
  if (!rxSolveDat->fromIni) add(rxSolveDat->nmP); // not the model's own default values
  add(rxSolveDat->omegaN);
  add(rxSolveDat->sigmaN);
  if (in.size() == 0) return;
  Function warn = getRxFn(".rxReadFirstWarn");
  try {
    warn(rxSolveDat->mv, in);
  } catch (...) { // options(warn = 2)
    rxSolveFree();
    throw;
  }
}

// Setup the parameter order and covariate from the dataset and input parameters
static inline void rxSolve_parOrder(const RObject &obj, const List &rxControl,
                                    const Nullable<CharacterVector> &specParams,
                                    const Nullable<List> &extraArgs,
                                    CharacterVector& pars,
                                    const RObject &ev1,
                                    const RObject &inits,
                                    rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  if (_globals.gParPos != NULL) free(_globals.gParPos);
  _globals.gParPos = (int*)calloc(rx->npars*2 +
                                  rxSolveDat->sigmaN.size() + rxSolveDat->omegaN.size(), sizeof(int));// [npars]
  if (_globals.gParPos == NULL){
    rxSolveFree();
    stop(_("cannot allocate enough memory to sort input parameters"));
  }
  _globals.gParPos2 =  _globals.gParPos + rx->npars; // [npars]
  _globals.gsvar =  _globals.gParPos2 + rx->npars;//[sigmaN.size()]
  _globals.govar =  _globals.gsvar + rxSolveDat->sigmaN.size(); // [omegaN.size()]
  std::string errStr = "";
  bool allPars = true;
  bool curPar = false;
  CharacterVector mvIniN = rxSolveDat->mvIni.names();
  CharacterVector mvCov1N;
  if (rxIs(ev1, "rxEtTran")){
    CharacterVector tmpCls = ev1.attr("class");
    List e = tmpCls.attr(".rxode2.lst");
    List tmpCov1 = e[RxTrans_cov1];
    mvCov1N = tmpCov1.attr("names");
  }
  int i, j;
  rxSolveDat->fixedPar = NumericVector(rx->npars);
  // by name: the model variables of an older rxode2 do not have it
  std::set<std::string> optional;
  if (rxSolveDat->mv.containsElementNamed("optional")) {
    CharacterVector opt = as<CharacterVector>(rxSolveDat->mv["optional"]);
    for (j = 0; j < opt.size(); j++) optional.insert(as<std::string>(opt[j]));
  }

  for (i = rx->npars; i--;) {
    curPar = false;
    const char *p0 = CHAR(pars[i]);
    // Check for the omega-style simulated parameters.
    for (j = rxSolveDat->omegaN.size(); j--;) {
      const char *p1 = CHAR(rxSolveDat->omegaN[j]);
      if (!strcmp(p0, p1)){
        _globals.govar[j] = i;
        break;
      }
    }
    // Check to see if this is a covariate.
    for (j = op->ncov; j--;) {
      if (_globals.gpar_cov[j] == (int)(i + 1)) {
        _globals.gParPos[i] = 0; // These are set at run-time and "dont" matter.
        curPar = true;
        rxSolveDat->eGparPos[i]=_globals.gParPos[i];
        break;
      }
    }
    // Check for the sigma-style simulated parameters.
    if (!curPar){
      for (j = rxSolveDat->sigmaN.size(); j--;) {
        const char *p1 = CHAR(rxSolveDat->sigmaN[j]);
        if (!strcmp(p0, p1)){
          _globals.gsvar[j] = i;
          rxSolveDat->nsvar++;
          _globals.gParPos[i] = 0; // These are set at run-time and "dont" matter.
          curPar = true;
          rxSolveDat->eGparPos[i]=_globals.gParPos[i];
          break;
        }
      }
    }
    // Next, check to see if this is a user-specified parameter
    if (!curPar){
      for (j = rxSolveDat->nmP.size(); j--;){
        const char *p1 = CHAR(rxSolveDat->nmP[j]);
        if (!strcmp(p0, p1)){
          curPar = true;
          _globals.gParPos[i] = j + 1;
          rxSolveDat->eGparPos[i]=_globals.gParPos[i];
          break;
        }
      }
    }
    // Next, check event-derived covariates before falling back to model ini
    // defaults so dual lhs/param variables like `Nominal = Nominal` use the
    // data value when it is present.
    if (!curPar){
      for (j = 1; j < mvCov1N.size(); j++) {
        const char *p1 = CHAR(mvCov1N[j]);
        if (!strcmp(p0, p1)){
          // These are setup once and don't need to be updated
          _globals.gParPos[i] = 0; // These are set at run-time and "dont" matter.
          curPar = true;
          rxSolveDat->eGparPos[i]=_globals.gParPos[i];
          break;
        }
      }
    }
    // last, check for $ini values
    if (!curPar){
      for (j = mvIniN.size(); j--;){
        const char *p1 = CHAR(mvIniN[j]);
        if (!strcmp(p0, p1)) {
          curPar = true;
          _globals.gParPos[i] = -j - 1;
          rxSolveDat->eGparPos[i]=_globals.gParPos[i];
          break;
        }
      }
    }
    // an input present() asks for may be missing
    double fixed = rxAbsentValue();
    if (!curPar && (optional.find(p0) != optional.end() ||
                    rxSolve_controlPar(rxControl, p0, &fixed))) {
      curPar = true;
      _globals.gParPos[i] = RX_PAR_FIXED;
      rxSolveDat->eGparPos[i] = 0; // not one of $params
      rxSolveDat->fixedPar[i] = fixed;
    }
    if (!curPar && !strncmp(p0, "rxControl.", 10)) {
      rxSolveFree();
      stop(_("'rxControl(%s)' in the model is not a numeric or logical rxSolve() option"), p0 + 10);
    }
    if (!curPar){
      if (errStr == ""){
        errStr = "The following parameter(s) are required for solving: " + pars[i];
      } else {
        errStr = errStr + ", " + pars[i];
      }
      allPars = false;
    }
  }
  if (!allPars){
    CharacterVector modSyntax = rxSolveDat->mv[RxMv_model];
    Rcout << "Model:\n\n" + modSyntax[0] + "\n";
    rxSolveFree();
    stop(errStr);
  }
  rxSolve_readFirstWarn(rxSolveDat, ev1);
}

static inline void rxSolve_assignGpars(rxSolve_t* rxSolveDat);

// ---- external parameter-block loader hooks --------------------------------
// Packages (e.g. rxode2nn) register a callback that runs once per solve, after
// gpars is populated from the supplied parameters and before integration, so
// they can overwrite reserved par_ptr slots with externally-owned values (e.g.
// neural-network weights held in a torch module).  This runs single-threaded,
// before the parallel per-subject solve, so callbacks writing gpars are safe.
// gpars is laid out npars per column with `ncols` columns (>= nsub*nsim and
// nPopPar); a population-constant block is written to every column.
typedef void (*t_rxParLoader)(rx_solve* rx, double* gpars, int npars, int ncols);
#define RX_MAX_PAR_LOADERS 32
static t_rxParLoader _rxParLoaders[RX_MAX_PAR_LOADERS] = {NULL};
// Each loader has a NAME (empty = "unnamed").  A model that needs a specific
// injector flags its name (via rxParLoader() -> _rxActiveParLoader, below); a
// NAMED loader then runs ONLY for a model that flags it, so an injector (e.g. a
// package's neural-network weight loader) cannot clobber an unrelated model's
// par_ptr just because it happens to be registered.  Unnamed loaders keep the
// legacy "run on every solve" behavior for backward compatibility.
static std::string _rxParLoaderNames[RX_MAX_PAR_LOADERS];
static int _rxNParLoaders = 0;
static std::string _rxActiveParLoader;  // set per-solve; empty = no named loader

static void rxRegisterParLoaderImpl(const char* name, t_rxParLoader cb) {
  if (cb == NULL) return;
  for (int i = 0; i < _rxNParLoaders; ++i) if (_rxParLoaders[i] == cb) return;
  if (_rxNParLoaders < RX_MAX_PAR_LOADERS) {
    _rxParLoaderNames[_rxNParLoaders] = (name == NULL) ? std::string() : std::string(name);
    _rxParLoaders[_rxNParLoaders++] = cb;
  } else {
    // registration usually happens during a package's .onLoad(); fail loudly so a
    // dropped injector is diagnosable instead of silently never running.
    Rf_warning("rxode2: parameter-loader registry full (max %d); loader '%s' not registered",
               RX_MAX_PAR_LOADERS, (name == NULL) ? "<unnamed>" : name);
  }
}

extern "C" void rxRegisterParLoader(t_rxParLoader cb) {
  rxRegisterParLoaderImpl(NULL, cb);            // unnamed -> legacy always-run
}

// Register a loader under a "<package>:<function>" name so it dispatches only to
// models that flag that name.
extern "C" void rxRegisterParLoaderNamed(const char* name, t_rxParLoader cb) {
  rxRegisterParLoaderImpl(name, cb);
}

extern "C" void rxRemoveParLoader(t_rxParLoader cb) {
  for (int i = 0; i < _rxNParLoaders; ++i) {
    if (_rxParLoaders[i] == cb) {
      for (int k = i; k < _rxNParLoaders - 1; ++k) {
        _rxParLoaders[k] = _rxParLoaders[k + 1];
        _rxParLoaderNames[k] = _rxParLoaderNames[k + 1];
      }
      _rxParLoaders[--_rxNParLoaders] = NULL;
      _rxParLoaderNames[_rxNParLoaders].clear();
      return;
    }
  }
}

// The active injector flag for the next solve: set from the model about to be
// solved (rxSetActiveParLoader), READ by rxCallParLoaders to dispatch to the
// matching named loader, and cleared afterward by the R on-exit hook
// .rxClearActiveParLoaderC() -- rxCallParLoaders does not clear it itself.
extern "C" SEXP _rxode2_rxSetActiveParLoader(SEXP nameSxp) {
  _rxActiveParLoader = (TYPEOF(nameSxp) == STRSXP && Rf_length(nameSxp) >= 1) ?
    std::string(CHAR(STRING_ELT(nameSxp, 0))) : std::string();
  return R_NilValue;
}
extern "C" SEXP _rxode2_rxClearActiveParLoader(void) {
  _rxActiveParLoader.clear();
  return R_NilValue;
}

// ---- dydt forcing hooks ---------------------------------------------------
// Packages register a callback the generated model invokes at the end of its RHS
// (dydt) evaluation, so they can ADD forcing to designated state derivatives --
// e.g. the b_j = dR/dg * dg/dw_j term for NN-weight forward-sensitivity
// (variational) states, on top of the J*s_j part rxode2's sensitivity codegen
// already produces.  Called inside the per-subject solve (possibly parallel), so
// callbacks must be thread-safe (read-only shared state, write only their own
// dydt slots).  neq[0]=nstate, neq[1]=cSub.
typedef void (*t_rxDydtForce)(int *neq, double t, double *y, double *dydt);
#define RX_MAX_DYDT_FORCE 32
static t_rxDydtForce _rxDydtForce[RX_MAX_DYDT_FORCE] = {NULL};
extern "C" int rxNDydtForceG = 0; // read directly by approx.cpp; generated models read it through rxDydtForceNPtr()
#define _rxNDydtForce rxNDydtForceG

extern "C" void rxRegisterDydtForce(t_rxDydtForce cb) {
  if (cb == NULL) return;
  for (int i = 0; i < _rxNDydtForce; ++i) if (_rxDydtForce[i] == cb) return;
  if (_rxNDydtForce < RX_MAX_DYDT_FORCE) _rxDydtForce[_rxNDydtForce++] = cb;
}

// registered forcing hooks (they make d/dt() time dependent, and the GPU
// methods' device code does not call them)
extern "C" int rxDydtForceN(void) {
  return _rxNDydtForce;
}

extern "C" const int *rxDydtForceNPtr(void) {
  return &_rxNDydtForce;
}

extern "C" SEXP _rxode2_rxDydtForceN(void) {
  return Rf_ScalarInteger(_rxNDydtForce);
}

extern "C" void rxRemoveDydtForce(t_rxDydtForce cb) {
  for (int i = 0; i < _rxNDydtForce; ++i) {
    if (_rxDydtForce[i] == cb) {
      for (int k = i; k < _rxNDydtForce - 1; ++k) _rxDydtForce[k] = _rxDydtForce[k + 1];
      _rxDydtForce[--_rxNDydtForce] = NULL;
      return;
    }
  }
}

// Invoked by generated model dydt (resolved via R_GetCCallable at model load).
// Fast no-op when nothing is registered -- one branch per RHS evaluation.
extern "C" void rxCallDydtForce(int *neq, double t, double *y, double *dydt) {
  for (int i = 0; i < _rxNDydtForce; ++i) _rxDydtForce[i](neq, t, y, dydt);
}

// Parameters injected by the loaders on the most recent solve, captured by
// diffing the population parameter block (column 0) before/after the loaders.
// Lets the solved object save/restore externally-injected values (e.g. trained
// neural-network weights) so re-solving from the object reproduces them even in
// a session where the injecting package's buffer is gone.
static std::vector<int> _rxInjIdx;
static std::vector<double> _rxInjVal;

// Forced parameters for the current solve: (0-based param index, value) pairs set
// from R (a model/ui's `forcedPars` slot resolved to solve-param indices) and
// injected into EVERY gpars column before the registered par-loaders run.  This
// is the first-class, plugin-free forcing mechanism: a ui carries its forced
// values (e.g. trained NN weights) and every solve of that ui reproduces them, so
// a fit is self-contained and portable.  Population-constant (same value in every
// column), single-threaded (set before the parallel per-subject solve).
static std::vector<int> _rxForcedIdx;
static std::vector<double> _rxForcedVal;

extern "C" SEXP _rxode2_rxSetForcedPars(SEXP idx, SEXP val) {
  int n = Rf_length(idx);
  if (Rf_length(val) != n) Rf_error("forcedPars idx/val length mismatch");
  rxProtect rx_protect;
  SEXP idxI = rx_protect.protect(Rf_coerceVector(idx, INTSXP));
  SEXP valR = rx_protect.protect(Rf_coerceVector(val, REALSXP));
  _rxForcedIdx.assign(INTEGER(idxI), INTEGER(idxI) + n);
  _rxForcedVal.assign(REAL(valR), REAL(valR) + n);
  return R_NilValue;
}

extern "C" SEXP _rxode2_rxClearForcedPars(void) {
  _rxForcedIdx.clear();
  _rxForcedVal.clear();
  return R_NilValue;
}

static inline void rxCallParLoaders(rx_solve* rx, int npars, int ncols) {
  _rxInjIdx.clear();
  _rxInjVal.clear();
  if (_rxNParLoaders == 0 && _rxForcedIdx.empty()) return;
  static std::vector<double> pre;
  pre.assign(&_globals.gpars[0], &_globals.gpars[0] + npars);   // subject 0 block
  // ui-driven forced parameters: write to every subject/sim column first, so a
  // registered loader (if any) can still override them.
  for (size_t f = 0; f < _rxForcedIdx.size(); ++f) {
    int k = _rxForcedIdx[f];
    if (k < 0 || k >= npars) continue;
    double v = _rxForcedVal[f];
    for (int c = 0; c < ncols; ++c) _globals.gpars[(size_t)c * npars + k] = v;
  }
  for (int i = 0; i < _rxNParLoaders; ++i) {
    // an UNNAMED loader runs always (legacy); a NAMED loader runs only when the
    // model being solved flags its name (_rxActiveParLoader), so a package's
    // injector never touches an unrelated model's par_ptr.
    if (!_rxParLoaderNames[i].empty() && _rxParLoaderNames[i] != _rxActiveParLoader) continue;
    _rxParLoaders[i](rx, &_globals.gpars[0], npars, ncols);
  }
  for (int k = 0; k < npars; ++k) {
    if (_globals.gpars[k] != pre[k]) {
      _rxInjIdx.push_back(k);
      _rxInjVal.push_back(_globals.gpars[k]);
    }
  }
}

// Injected params from the last solve as list(index0 = <0-based par indices>,
// value = <injected values>); the R layer maps indices to parameter names.
extern "C" SEXP _rxode2_rxGetInjectedPars(void) {
  int n = (int) _rxInjIdx.size();
  rxProtect rx_protect;
  SEXP idx = rx_protect.protect(Rf_allocVector(INTSXP, n));
  SEXP val = rx_protect.protect(Rf_allocVector(REALSXP, n));
  for (int i = 0; i < n; ++i) {
    INTEGER(idx)[i] = _rxInjIdx[i];
    REAL(val)[i] = _rxInjVal[i];
  }
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(ret, 0, idx);
  SET_VECTOR_ELT(ret, 1, val);
  return ret;
}

// Test-only par loaders (tests/testthat/test-par-loader.R): confirm that
// multiple registered loaders are applied in series -- A writes a sentinel to
// parameter 0, B to parameter 1.
extern "C" void rxTestParLoaderA(rx_solve* rx, double* gpars, int npars, int ncols) {
  (void) rx;
  if (npars < 1) return;
  for (int c = 0; c < ncols; ++c) gpars[(size_t) c * npars + 0] = 111.0;
}
extern "C" void rxTestParLoaderB(rx_solve* rx, double* gpars, int npars, int ncols) {
  (void) rx;
  if (npars < 2) return;
  for (int c = 0; c < ncols; ++c) gpars[(size_t) c * npars + 1] = 222.0;
}
extern "C" SEXP _rxode2_rxRegisterTestParLoaders(SEXP nSEXP) {
  int n = Rf_asInteger(nSEXP);
  rxRegisterParLoader(rxTestParLoaderA);
  if (n >= 2) rxRegisterParLoader(rxTestParLoaderB);
  return R_NilValue;
}
extern "C" SEXP _rxode2_rxRemoveTestParLoaders(void) {
  rxRemoveParLoader(rxTestParLoaderA);
  rxRemoveParLoader(rxTestParLoaderB);
  return R_NilValue;
}

// Test-only NAMED par loader: registers loader A under a caller-supplied name so
// tests can confirm it fires only for a model that flags that name.
extern "C" SEXP _rxode2_rxRegisterTestParLoaderNamed(SEXP nameSEXP) {
  if (TYPEOF(nameSEXP) != STRSXP || Rf_length(nameSEXP) < 1) {
    (Rf_error)("'name' must be a character string");
  }
  rxRegisterParLoaderNamed(CHAR(STRING_ELT(nameSEXP, 0)), rxTestParLoaderA);
  return R_NilValue;
}

// Test-only dydt forcing (tests/testthat/test-par-loader.R): adds a constant to
// the first state's derivative, so a solve shows the forcing was integrated.
extern "C" void rxTestDydtForce(int *neq, double t, double *y, double *dydt) {
  (void) t; (void) y;
  if (neq == NULL || neq[0] < 1) return;   // guard: runs for every model solved
  dydt[0] += 1.0;
}
extern "C" SEXP _rxode2_rxRegisterTestDydtForce(void) {
  rxRegisterDydtForce(rxTestDydtForce);
  return R_NilValue;
}
extern "C" SEXP _rxode2_rxRemoveTestDydtForce(void) {
  rxRemoveDydtForce(rxTestDydtForce);
  return R_NilValue;
}

static inline void rxSolve_resample(const RObject &obj,
                                    const List &rxControl,
                                    const Nullable<CharacterVector> &specParams,
                                    const Nullable<List> &extraArgs,
                                    const RObject &params, const RObject &events,
                                    const RObject &inits,
                                    rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  rx->sample = false;
  if (!Rf_isNull(rxControl[Rxc_resample])) {
    SEXP sampleVars = rxControl[Rxc_resample];
    bool doSample = true;
    CharacterVector pars = rxSolveDat->mv[RxMv_params];
    if (TYPEOF(sampleVars) == LGLSXP) {
      doSample = asBool(rxControl[Rxc_resample], "resample");
      if (doSample){
        CharacterVector vars(op->ncov+rx->nCov0);
        int *par_cov = op->par_cov;
        int jj = 0;
        for (int i = 0; i < op->ncov; i++){
          vars[jj++] = pars[par_cov[i]-1];
        }
        par_cov = rx->cov0;
        for (int i = 0; i < rx->nCov0; i++){
          vars[jj++] = pars[par_cov[i]];
        }
        sampleVars = wrap(vars);
      }
    } else if (TYPEOF(sampleVars) != STRSXP){
      rxSolveFree();
      stop(_("'resample' must be NULL or a character vector"));
    }
    if (doSample) {
      bool resampleID = asBool(rxControl[Rxc_resampleID], "resampleID");
      rx->sample = true;
      if (rx->par_sample != NULL) free(rx->par_sample);
      rx->par_sample = (int*)calloc(pars.size(), sizeof(int));
      for (int ip = rx->npars; ip--;){
        for (int is = Rf_length(sampleVars); is--;){
          if (!strcmp(pars[ip],CHAR(STRING_ELT(sampleVars, is)))){
            rx->par_sample[ip] = 1;
            break;
          }
        }
      }
      List parList;
      CharacterVector parNames;
      CharacterVector keepNames;
      List parListF;
      bool updatePar=false;
      if (rxSolveDat->usePar1 && (rxSolveDat->par1).sexp_type()==VECSXP) {
        parList = as<List>(rxSolveDat->par1);
        parNames = parList.names();
        parListF = clone(parList);
        updatePar = true;
      }
      int nrow = rx->npars;
      int ncol = (int)rx->nsub;
      int size = (int)(rx->nsub*rx->nsim);
      NumericMatrix iniPars(nrow, ncol, &_globals.gpars[0]);
      // iniPars.attr("dimnames") = List::create(pars, R_NilValue);
      // REprintf("iniPars\n");
      // Rcpp::print(iniPars);
      NumericMatrix ret(nrow, size);
      IntegerVector idSel(size);
      std::fill(idSel.begin(),idSel.end(),0);
      const char *cur;
      // add sample indicators
      if (_globals.gSampleCov != NULL) free(_globals.gSampleCov);
      {
        // use size_t and explicit overflow checks for allocation size
        size_t ncov = static_cast<size_t>(op->ncov);
        size_t nsub = static_cast<size_t>(rx->nsub);
        size_t nsim = static_cast<size_t>(rx->nsim);
        size_t count1 = 0;
        size_t total  = 0;
        if (ncov != 0 && nsub > SIZE_MAX / ncov) {
          rxSolveFree();
          stop(_("memory for sampling covariates could not be allocated (size overflow)"));
        }
        count1 = ncov * nsub;
        if (nsim != 0 && count1 > SIZE_MAX / nsim) {
          rxSolveFree();
          stop(_("memory for sampling covariates could not be allocated (size overflow)"));
        }
        total = count1 * nsim;
        _globals.gSampleCov = (int*)calloc(total, sizeof(int));
      }
      if (_globals.gSampleCov == NULL) {
        rxSolveFree();
        stop(_("memory for sampling covariates could not be allocated"));
      }
      for (int ir = nrow; ir--;) {
        // For sampling  (with replacement)
        if (rx->par_sample[ir]) {
          cur = CHAR(pars[ir]);
          for (int is = size; is--;){
            int ic = is % ncol;
            int val;
            // Retrieve or generate sample
            // Only need to resample from the number of input items (ncol)
            // Probably doesn't make much difference, though.
            if (resampleID) {
              val = idSel[is];
              if (val == 0) {
                val = (int)(unif_rand()*ncol)+1;
                idSel[is] = val;
                // Fill in the selected ID for the time-varying
                // covariate(s) This is filled in reverse order
                // because ind->cov_sample is filled in reverse order
                std::fill_n(&_globals.gSampleCov[0]+(size-is-1)*op->ncov, op->ncov, val);
              }
              val--;
            } else {
              val = (int)(unif_rand()*ncol);
            }
            for (int ip = parList.size(); ip--;) {
              if (!strcmp(CHAR(parNames[ip]), cur)) {
                SEXP curIn = parList[ip];
                SEXP curOut = parListF[ip];
                if (TYPEOF(curIn) == INTSXP) {
                  INTEGER(curOut)[ic] = INTEGER(curIn)[val];
                } else if (TYPEOF(curIn) == REALSXP) {
                  REAL(curOut)[ic] = REAL(curIn)[val];
                }
                break;
              }
            }
            ret(ir, is) = iniPars(ir, val);
          }
        } else {
          // This is for copying
          for (int is = size; is--;) {
            ret(ir, is) = iniPars(ir, is % ncol);
          }
        }
      }
      if (updatePar){
        rxSolveDat->par1 = as<RObject>(parListF);
      }
      // Put sampled dataset in gpars
      std::copy(ret.begin(), ret.end(), &_globals.gpars[0]);
    }
  }
}

// Which columns of the params data frame a model parameter reads (gParPos)
static inline std::vector<bool> rxSolve_parDfUsed(rxSolve_t* rxSolveDat) {
  rx_solve* rx = getRxSolve_();
  unsigned int n = rxSolveDat->parDf.size();
  std::vector<bool> used(n, false);
  for (int k = 0; k < rx->npars; ++k) {
    int pos = _globals.gParPos[k];
    if (pos > 0 && pos <= (int)n) used[pos - 1] = true;
  }
  return used;
}

// Column j of the params data frame as numbers, in `out`.  A column no model
// parameter reads (an id, a label) is converted only when it is numeric, and
// is otherwise left NA, unread (returns false); a character or factor column
// a parameter reads is converted as etTrans() converts a data column
// (rxStrCmpParamCol()).
static inline bool rxSolve_parDfCol(rxSolve_t* rxSolveDat, const std::vector<bool>& used,
                                    int j, NumericVector& out) {
  RObject col = rxSolveDat->parDf[j];
  if (!used[j] && !Rf_isNumeric(col) && !Rf_isLogical(col)) return false;
  if (TYPEOF(col) == STRSXP || Rf_isFactor(col)) {
    CharacterVector parNames = rxSolveDat->parDf.names();
    col = rxStrCmpParamCol(col, rxSolveDat->mv, as<std::string>(parNames[j]));
  }
  out = NumericVector(col);
  return true;
}

// A one-row parameter data frame or matrix is one set for every subject, as a
// named vector is, and is expanded here to a row per subject.
static inline void rxSolve_parOneRow(rxSolve_t* rxSolveDat, uint32_t nsub) {
  if (rxSolveDat->parType == 1 || rxSolveDat->nPopPar != 1 || nsub <= 1) return;
  int ncol = rxSolveDat->nmP.size();
  NumericMatrix mat(nsub, ncol);
  std::vector<bool> used;
  if (rxSolveDat->parType == 2) used = rxSolve_parDfUsed(rxSolveDat);
  for (int j = 0; j < ncol; ++j) {
    double v;
    if (rxSolveDat->parType == 2) {
      NumericVector col;
      v = rxSolve_parDfCol(rxSolveDat, used, j, col) ? col[0] : NA_REAL;
    } else {
      v = rxSolveDat->parMat(0, j);
    }
    std::fill_n(mat.begin() + (R_xlen_t)j * nsub, nsub, v);
  }
  rxSolveDat->parMat = mat;
  rxSolveDat->parType = 3;
  rxSolveDat->nPopPar = nsub;
}

// A one-row parameter data frame or matrix with an id column names one
// subject, so with more subjects in the data it is an error, whatever the
// solve would do with the row (recycle it, or simulate from it).  Run on the
// user's params, before simulation replaces them; the subjects are etTrans()'s
// labels.  The message is .rxParamsOneRowIdMsg()'s, which a chunked solve also
// uses.
static inline void rxSolve_parOneRowIdCheck(rxSolve_t* rxSolveDat) {
  SEXP p = rxSolveDat->par1;
  bool oneRow = false;
  if (Rf_inherits(p, "data.frame")) {
    oneRow = Rf_length(p) > 0 && Rf_length(VECTOR_ELT(p, 0)) == 1;
  } else if (Rf_isMatrix(p)) {
    oneRow = Rf_nrows(p) == 1;
  }
  if (!oneRow || rxSolveDat->idLevels.size() <= 1) return;
  Function msgFn = getRxFn(".rxParamsOneRowIdMsg");
  RObject msg = msgFn(rxSolveDat->par1, rxSolveDat->idLevels);
  if (!Rf_isNull(msg)) {
    std::string m = as<std::string>(msg);
    rxSolveFree();
    stop(m);
  }
}

// A multi-row parameter data frame or matrix is matched to the subjects by
// position; warn (when warnIdSort) if its id column says otherwise.  The
// message is .rxParamsIdOrderMsg()'s, which a chunked solve also uses.
static inline void rxSolve_parIdOrderCheck(rxSolve_t* rxSolveDat) {
  if (!rxSolveDat->warnIdSort || rxSolveDat->idLevels.size() <= 1) return;
  SEXP p = rxSolveDat->par1;
  if (!Rf_inherits(p, "data.frame") && !Rf_isMatrix(p)) return;
  std::string m;
  {
    Function msgFn = getRxFn(".rxParamsIdOrderMsg");
    RObject msg = msgFn(rxSolveDat->par1, rxSolveDat->idLevels);
    if (Rf_isNull(msg)) return;
    m = as<std::string>(msg);
  }
  // the Rcpp objects are released before warning(), which options(warn=2) can
  // turn into an error
  Rf_warningcall(R_NilValue, "%s", m.c_str());
}

// Normalizes parameter input
// It will also load the parameters into the solving data structure.
// Doubles per subject for the subject-level model values (#1726); models
// compiled before #1726 carry no subjConst flag.
// Subject-level values (#1726).  A model uses the block an individual points
// to (ind->subjConst) only when it was enabled for the current solve: its
// <prefix>subjConstEnable() holds the solve's generation.  The solve setup
// enables the solved model, whose blocks are per-thread slices at the end of
// gsolve; a caller that runs other models on the same solve (nlmixr2est's ODE
// pool) enables each with rxSubjConstEnable() and points the individual at
// that model's own block with rxSetIndCache() before using it.
typedef void (*rxScEnable_t)(int gen);
static int _rxScGen = 0;

typedef struct {
  const char *lib;
  const char *nm;
  DL_FUNC f;
} rxScLookup_t;

static SEXP rxScLookupFn(void *data) {
  rxScLookup_t *l = (rxScLookup_t *)data;
  l->f = R_GetCCallable(l->lib, l->nm);
  return R_NilValue;
}

static SEXP rxScLookupMissing(SEXP cond, void *data) {
  (void)cond;
  ((rxScLookup_t *)data)->f = NULL;
  return R_NilValue;
}

// The model's enable function (registered by the model's R_init), NULL for a
// model compiled without one.
static inline rxScEnable_t rxScEnableFor(SEXP trans) {
  if (TYPEOF(trans) != STRSXP || Rf_length(trans) < 3) return NULL;
  char nm[600];
  snprintf(nm, sizeof(nm), "%ssubjConstEnable", CHAR(STRING_ELT(trans, 2)));
  rxScLookup_t l = {CHAR(STRING_ELT(trans, 0)), nm, NULL};
  R_tryCatchError(rxScLookupFn, &l, rxScLookupMissing, &l);
  return (rxScEnable_t) l.f;
}

// Enable the model with this `trans` (its rxModelVars()$trans) for the current
// solve, and return its enable function (NULL for a model without one), so a
// caller can enable it for a later solve, f(rx->subjConstGen), from plain C --
// eg inside a parallel region, where this lookup through R cannot run.
extern "C" rxScEnable_t rxSubjConstEnable(SEXP trans) {
  rxScEnable_t f = rxScEnableFor(trans);
  if (f != NULL) f(getRxSolve_()->subjConstGen);
  return f;
}

// Point an individual at a block of `n` doubles and its int header (RX_SC_IHEAD
// ints, zero or cleared with rxSubjConstClear()) for the subject-level values
// of the model run next on it; kept through subject initializations (which
// clear it) until changed or the next solve setup.  NULL goes back to the
// thread's slice at the next initialization.
extern "C" void rxSetIndCache(rx_solving_options_ind *ind, double *ptr, int n, int *iptr) {
  if (ind == NULL) return;
  if (ptr == NULL || iptr == NULL || n <= 0) {
    // stop using the caller's block now
    if (ind->subjConst == ind->subjConstUser) {
      ind->subjConst = NULL;
      ind->subjConstN = 0;
      ind->subjConstI = NULL;
    }
    ind->subjConstUser = NULL;
    ind->subjConstUserN = 0;
    ind->subjConstUserI = NULL;
    return;
  }
  ind->subjConstUser = ptr;
  ind->subjConstUserN = n;
  ind->subjConstUserI = iptr;
  ind->subjConst = ptr;
  ind->subjConstN = n;
  ind->subjConstI = iptr;
}

// Clear the individual's current block so the model refills it on its next
// call: at subject initialization, or after its parameters change.
extern "C" void rxSubjConstClear(rx_solving_options_ind *ind) {
  if (ind == NULL) return;
  ind->subjConstEpoch++; // every model's block for the individual is stale
  if (ind->subjConstI != NULL) ind->subjConstI[0] = 0;
}

extern "C" SEXP _rxode2_rxSubjConstEnable_(SEXP trans) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 1));
  INTEGER(ret)[0] = (rxSubjConstEnable(trans) != NULL);
  return ret;
}

// Each parameter's kind for this solve (rx->subjConstParKind), after the
// thread headers: read by the models when they fill their values.
static inline void rxSubjConstParKinds(rx_solve *rx, rx_solving_options *op, int *head) {
  if (head == NULL) {
    rx->subjConstParKind = NULL;
    return;
  }
  int *k = head + ((rx->nSubjConst > 0) ? (int64_t)RX_SC_IHEAD * op->cores : 0);
  for (int p = 0; p < rx->npars; ++p) k[p] = 0;
  for (int j = 0; j < op->ncov; ++j) {
    int p = op->par_cov[j] - 1;
    if (p < 0 || p >= rx->npars) continue;
    int ci = (op->par_cov_interp == NULL) ? -1 : op->par_cov_interp[j];
    if (ci == -1) ci = op->is_locf;
    k[p] = (ci == 1 || ci == 2 || ci == 3) ? 1 : 2;
  }
  for (int j = 0; j < rx->neps; ++j) {
    int p = rx->svar[j];
    if (p >= 0 && p < rx->npars) k[p] = 2;
  }
  rx->subjConstParKind = k;
}

// At solve setup: a new generation, the solved model enabled for it, and the
// per-thread width.
static inline int rxSubjConstSetup(rx_solve *rx, SEXP trans, int nOwn) {
  rx->subjConstGen = ++_rxScGen;
  if (nOwn <= 0) return 0;
  rxSubjConstEnable(trans);
  return nOwn;
}

// The last carve, for tests: doubles per thread, threads, slice offset in
// gsolve, gsolve_total and whether the slice was zero when carved.
static double _rxScLast[5] = {0, 0, -1, 0, 0};

extern "C" SEXP _rxode2_rxSubjConstLayout_(void) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(REALSXP, 5));
  for (int i = 0; i < 5; ++i) REAL(ret)[i] = _rxScLast[i];
  return ret;
}

static inline int rxSubjConstFlag(SEXP flags) {
  if (Rf_length(flags) <= RxMvFlag_subjConst) return 0;
  return INTEGER(flags)[RxMvFlag_subjConst];
}

// The last gsolve region, before the adjoint arena; zeroed by the calloc, so no
// subject starts with a cached value.
static inline double *rxSubjConstCarve(rx_mem_layout *mem, int nSubjConst, int cores) {
  _rxScLast[0] = nSubjConst;
  _rxScLast[1] = cores;
  _rxScLast[2] = -1;
  _rxScLast[3] = (double)mem->gsolve_total;
  _rxScLast[4] = 0;
  if (_globals.gsolve == NULL || mem->n12 == 0) return NULL;
  double *sc = _globals.gsolve + (mem->gsolve_total - mem->n12);
  int zero = 1;
  for (int64_t i = 0; i < mem->n12; ++i) {
    if (sc[i] != 0.0) { zero = 0; break; }
  }
  _rxScLast[2] = (double)(mem->gsolve_total - mem->n12);
  _rxScLast[4] = zero;
  return sc;
}


static inline void rxSolve_normalizeParms(const RObject &obj, const List &rxControl,
                                          const Nullable<CharacterVector> &specParams,
                                          const Nullable<List> &extraArgs,
                                          const CharacterVector& pars,
                                          const RObject &ev1,
                                          const RObject &inits,
                                          rxSolve_t* rxSolveDat) {
  int i;
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  rx_solving_options_ind* ind;
  int64_t curEvent = 0, curSolve=0; int curIdx = 0;
  rxSolve_parOneRow(rxSolveDat, rx->nsub);
  switch(rxSolveDat->parType) {
  case 1: // NumericVector
    {
      if (rxSolveDat->nPopPar != 1) {
        rxSolveFree();
        stop(_("nPopPar != 1 but parameters are specified as a NumericVector"));
      }
      // Convert to DataFrame to simplify code.
      List parDfL(rxSolveDat->parNumeric.size());
      for (i = rxSolveDat->parNumeric.size(); i--;){
        parDfL[i] = NumericVector(rx->nsub,rxSolveDat->parNumeric[i]);
      }
      parDfL.attr("names") = rxSolveDat->nmP;
      parDfL.attr("row.names") = IntegerVector::create(NA_INTEGER,-(int)rx->nsub);
      parDfL.attr("class") = CharacterVector::create("data.frame");
      rxSolveDat->parDf = as<DataFrame>(parDfL);
      rxSolveDat->parType = 2;
      rxSolveDat->nPopPar = rxSolveDat->parDf.nrows();
      rx->nsim=1;
    }
  case 2: // DataFrame
    // Convert to NumericMatrix, column by column (rxSolve_parDfCol())
    {
      unsigned int parDfi = rxSolveDat->parDf.size();
      rxSolveDat->parMat = NumericMatrix(rxSolveDat->nPopPar,parDfi);
      std::vector<bool> used = rxSolve_parDfUsed(rxSolveDat);
      while (parDfi--){
        NumericVector col;
        if (rxSolve_parDfCol(rxSolveDat, used, parDfi, col)) {
          rxSolveDat->parMat(_,parDfi) = col;
        } else {
          NumericMatrix::Column unread = rxSolveDat->parMat(_, parDfi);
          std::fill(unread.begin(), unread.end(), NA_REAL);
        }
      }
      rxSolveDat->parMat.attr("dimnames") = List::create(R_NilValue, rxSolveDat->parDf.names());
    }
  case 3: // NumericMatrix
    {
      gparsCovSetup(rx->npars, rxSolveDat->nPopPar, rx->nsub*rx->nsim, ev1, rx);
      rxSolve_assignGpars(rxSolveDat);
      {
        int _ncols = (int)(rx->nsub*rx->nsim);
        if (rxSolveDat->nPopPar > _ncols) _ncols = rxSolveDat->nPopPar;
        rxCallParLoaders(rx, rx->npars, _ncols);
      }
      rxSolve_resample(obj, rxControl, specParams, extraArgs, pars, ev1,
                       inits, rxSolveDat);
      curSolve=0;
      curEvent=0;
      curIdx=0; // curIdx is n_all_times only (not scaled by neq); stays int
      int curCov=0;
      int curSimIni=0;
      int curLin = 0;
      rx_solving_options_ind indS;
      int linCmt = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_linCmt];
      int nIndSim = rx->nIndSim;
      // The subjects of an et(id=) group, and the simulations of one subject,
      // start on one copy of the records.  What the solve writes into them (a
      // modeled rate()/dur() puts the infusion's stop there) needs a copy each
      bool sharedSim0 = (int64_t)rx->nall > _globals.gall_times_n;
      bool ownRec = rxOwnRecordsAlloc(rx, op, sharedSim0);
      for (unsigned int simNum = rx->nsim; simNum--;) {
        int64_t cIdx2 = rxOwnBlockN(rx);
        for (unsigned int id = rx->nsub; id--;) {
          unsigned int cid = id+simNum*rx->nsub;
          ind = &(rx->subjects[cid]);
          ind->linCmt = linCmt;
          setupRxInd(ind, 1);
          ind->par_ptr = &_globals.gpars[cid*rx->npars];
          ind->mtime   = &_globals.gmtime[rx->nMtime*cid];
          if (rx->nMtime > 0) ind->mtime[0]=-1;
          ind->BadDose = &_globals.gBadDose[op->neq*cid];
          // Hmax defined above.
          ind->sim = simNum+1;
          ind->rc = &_globals.grc[(int64_t)cid*RX_CTR_LINE];
          ind->slvr_counter = &_globals.slvr_counter[(int64_t)cid*RX_CTR_LINE];
          ind->dadt_counter = &_globals.dadt_counter[(int64_t)cid*RX_CTR_LINE];
          ind->jac_counter = &_globals.jac_counter[(int64_t)cid*RX_CTR_LINE];
          if (simNum){
            // Assign the pointers to the shared data
            indS = rx->subjects[id];
            if (op->do_par_cov){
              ind->cov_ptr = indS.cov_ptr;
            }
            ind->n_all_times =indS.n_all_times;
            ind->n_all_times_orig = indS.n_all_times;
            if (rx->mixnum) {
              // In this case, it is a new individual so rxunifmix is
              // always selected.
              //
              // In the case where simulating, the input dataset should not
              // contain mixest
              //
              ind->mixest = 0;
              ind->mixunif = rxunifmix(ind);
            }
            if (ind->n_all_times > rx->maxAllTimes) rx->maxAllTimes= ind->n_all_times;
            ind->HMAX = indS.HMAX;
            ind->idose = &(indS.idose[0]);
            ind->ndoses = indS.ndoses;
            ind->nevid2 = indS.nevid2;
            ind->ii   = &(indS.ii[0]);
            ind->infPair = indS.infPair;
            ind->pkSkip = indS.pkSkip;
            ind->doseRow = indS.doseRow;
            ind->addlParent = indS.addlParent;
            ind->evid =&(indS.evid[0]);
            ind->dv    = &(indS.dv[0]);
            ind->limit = &(indS.limit[0]);
            ind->cens  = &(indS.cens[0]);
            ind->id=id+1;
            ind->idReal = indS.idReal;
            ind->dose = &(indS.dose[0]);
            ind->all_times = &(indS.all_times[0]);
          }
          // sim 0 comes last, so the others copy records nothing wrote to yet
          if (ownRec && (simNum || sharedSim0)) {
            cIdx2 -= ind->n_all_times + 1;
            rxOwnDoseRecords(ind, (int64_t)(simNum ? simNum - 1 : rx->nsim - 1)*rxOwnBlockN(rx) + cIdx2);
          }
          int64_t eLen = (int64_t)op->neq*ind->n_all_times;
          if (op->indOwnAlloc) {
            rxAllocInd(ind, op); // mallocs dose/ii/all_times (copied) and solve (zeroed)
          } else {
            ind->solve = &_globals.gsolve[curSolve];
          }
          ind->linH = &_globals.gLin[curLin];
          curLin += 7;
          ind->simIni = &_globals.gIndSim[curSimIni];
          curSimIni += nIndSim;
          ind->subjConst = NULL; // per thread, set by _setIndPointersByThread()
          ind->subjConstN = 0;
          ind->subjConstUser = NULL;
          ind->subjConstUserN = 0;
          ind->subjConstI = NULL;
          ind->subjConstUserI = NULL;
          ind->subjConstEpoch = 0;
          ind->solveThread = 0;
          curSolve += (int64_t)(op->neq)*ind->n_all_times;
          if (!op->indOwnAlloc) ind->ix = &_globals.gix[curIdx];
          curEvent += eLen;
          curIdx += ind->n_all_times;
          if (rx->sample) {
            ind->cov_sample = &_globals.gSampleCov[curCov];
            curCov += op->ncov;
          }
        }
      }
    }
    _globals.alloc = true;
    break;
  default:
    rxSolveFree();
    stop(_("Something is wrong"));
  }
}

//' See if the memory is installed for a solve
//'
//' @return boolean saying if the memnory is currently free for rxode2
//' @keywords internal
//' @export
//' @author Matthew L. Fidler
//[[Rcpp::export]]
LogicalVector rxSolveSetup() {
  return _globals.alloc;
}

// Test hook: how many copies of the dose times the subjects (and simulations)
// of the last solve were given
//[[Rcpp::export]]
int rxNTimeCopies_() {
  rx_solve *rx = getRxSolve_();
  if (!_globals.alloc) return 0;
  std::unordered_set<const double*> copies;
  for (uint32_t i = 0; i < rx->nsub*rx->nsim; ++i) copies.insert(rx->subjects[i].all_times);
  return (int)copies.size();
}

// The same flag from C: is there a global solve to read, or has `rxSolveFree()`
// already released the per-individual arrays?  `rx->subjects` stays non-NULL
// across a free (it points at `inds_global`, which only `rxFreeLast()` releases)
// and `rx->nsub` keeps its stale value, so a pointer check alone is not enough
// to tell a live solve from a freed one.
extern "C" int rxSolveIsSetup(void) { return _globals.alloc ? 1 : 0; }

// op->linCmtOriginMask from a "which compartments have one of these properties" test.
// Bit c: compartment c has a modeled f(), alag() or initial amount.  Bits
// 8 + 4*c + kind (0 f(), 1 alag(), 2 rate(), 3 dur()): each modeled dose
// parameter, one carried sensitivity of linCmtB(which1 = -16).
template <class Test> static inline int rxLinCmtKindMask(Test has) {
  const int kinds[4] = {2, 4, 8, 16};  // propF, propAlag, propRate, propDur
  int mask = has(1 | 2 | 4) & ((1 << 8) - 1);
  for (int k = 0; k < 4; ++k) {
    const int one = has(kinds[k]);
    for (int c = 0; c < RX_LINCMT_ORIGIN_MAX; ++c) {
      if ((one & (1 << c)) != 0) mask |= 1 << (8 + 4*c + k);
    }
  }
  return mask;
}

// rxLinCmtPropMask() from plain R API (no Rcpp conversion may throw from C)
static inline int rxPeerPropMask(SEXP mv, int linOffset, int numLin, int bits) {
  if (numLin <= 0 || Rf_length(mv) <= RxMv_stateProp) return 0;
  SEXP sp = VECTOR_ELT(mv, RxMv_stateProp);
  if (TYPEOF(sp) != INTSXP) return 0;
  int n = Rf_length(sp), mask = 0, nLin = numLin < 31 ? numLin : 31;
  for (int c = 0; c < nLin; ++c) {
    int i = linOffset + c;
    if (i >= 0 && i < n && (INTEGER(sp)[i] & bits) != 0) mask |= (1 << c);
  }
  return mask;
}

// A peer's state count and linCmt() layout from its rxModelVars(); 0 if malformed
typedef struct {
  int neq, lin, sens, depot, carry;
} rxPeerLayout;

static inline int rxPeerOriginMask(SEXP mv, int linOffset, int numLin) {
  return rxLinCmtKindMask([=](int bits) { return rxPeerPropMask(mv, linOffset, numLin, bits); });
}

static inline int rxPeerReadLayout(SEXP mv, rxPeerLayout *pl) {
  if (TYPEOF(mv) != VECSXP || Rf_length(mv) <= RxMv_flags) return 0;
  SEXP state = VECTOR_ELT(mv, RxMv_state), flags = VECTOR_ELT(mv, RxMv_flags);
  if (TYPEOF(state) != STRSXP || TYPEOF(flags) != INTSXP ||
      Rf_length(flags) <= RxMvFlag_linCmtFlg) return 0;
  pl->neq = Rf_length(state);
  int lf = INTEGER(flags)[RxMvFlag_linCmtFlg];  // numSens*100 + numLin*10 + depot
  pl->sens = lf / 100;
  pl->lin = (lf - pl->sens * 100) / 10;
  pl->depot = lf % 10;
  pl->carry = (Rf_length(flags) > RxMvFlag_linCmtCarry) ? INTEGER(flags)[RxMvFlag_linCmtCarry] : 0;
  return 1;
}

// A pure linCmt() installed model with carry states and a pure linCmt() peer that has none: the peer drops
// exactly the carry states, which ind_solve() takes through the closed-form solve (indIsPureLinCmt(), #2257).
static inline int rxPeerDropsCarryOnly(const rxPeerLayout *pl, int neq, rx_solving_options *op) {
  return (op->linOffset == 0 && op->numLinCarry > 0 && pl->carry == 0 &&
          op->neq == op->numLin + op->numLinSens + op->numLinCarry &&
          pl->neq == pl->lin + pl->sens && neq == pl->neq) ? 1 : 0;
}

// Does a peer with linCmt() compartments have the installed model's exact layout?
// (or, for a pure linCmt() model, its layout without the carry states)
static inline int rxPeerLinCmtMatches(SEXP mv, const rxPeerLayout *pl, int neq,
                                      rx_solving_options *op) {
  const int dropC = rxPeerDropsCarryOnly(pl, neq, op);
  if (pl->lin != op->numLin || pl->sens != op->numLinSens ||
      pl->depot != op->depotLin) return 0;
  if (!dropC && (pl->carry != op->numLinCarry || pl->neq != op->neq || neq != op->neq)) return 0;
  int pOff = pl->neq - pl->lin - pl->sens - pl->carry;
  if (pOff != op->linOffset) return 0;
  return (rxPeerPropMask(mv, pOff, pl->lin, 4) == op->linCmtLagMask &&
          rxPeerOriginMask(mv, pOff, pl->lin) == op->linCmtOriginMask) ? 1 : 0;
}

// Can a peer model (its rxModelVars() `mv`) be integrated through ind_solve()
// at `neq` states on the current solve?  The per-subject linCmt() storage and
// the drivers' ODE/linCmt split follow the installed model, so a peer with
// linCmt() compartments must have its exact layout, and when the installed
// model has them a pure-ODE peer is refused too (rxode2#2300).  For a solve
// pool to ask when it registers a model; ind_solve() itself checks nothing.
extern "C" int rxPeerSolvable(SEXP mv, int neq) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->op == NULL || rxSolveIsSetup() == 0) return 0;
  rx_solving_options *op = rx->op;
  rxPeerLayout pl;
  if (!rxPeerReadLayout(mv, &pl)) return 0;
  if (op->numLin <= 0 && pl.lin <= 0 && pl.sens <= 0 && pl.carry <= 0) {
    return (pl.neq <= neq && neq <= op->neq) ? 1 : 0;
  }
  return rxPeerLinCmtMatches(mv, &pl, neq, op);
}

extern "C" SEXP _rxode2_rxPeerSolvable_(SEXP mv, SEXP neq) {
  return Rf_ScalarLogical(rxPeerSolvable(mv, Rf_asInteger(neq)));
}

// This creates the final dataset from the currently solved object.
// Most of this is a direct C call, but some items are done in C++
List rxSolve_df(const RObject &obj,
                const List &rxControl,
                const Nullable<CharacterVector> &specParams,
                const Nullable<List> &extraArgs,
                const RObject &params,
                const RObject &events,
                const RObject &inits,
                rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  rx_solving_options* op = rx->op;
  if (op->abort){
    rxSolveFree();
    stop(_("aborted solve"));
  }
  // An accessor handed a bad index from inside a parallel region could not
  // raise there (see rxApiError in rx2api.c); this is the serial boundary that
  // reports it, so the bug surfaces rather than being swallowed.
  rxApiErrRaise();
  int doDose = 0;
  if (rxSolveDat->addDosing.isNull()){
    // only evid=0
    doDose=-1;
  } else {
    LogicalVector addDosing1 = as<LogicalVector>(rxSolveDat->addDosing);
    if (LogicalVector::is_na(addDosing1[0])){
      doDose = 1;
    } else if (addDosing1[0]){
      doDose = 2;
      if (asBool(rxControl[Rxc_subsetNonmem], "subsetNonmem")) doDose = 3;
    } else {
      doDose = 0;
    }
  }
  int doTBS = (rx->matrix == 3);
  if (doTBS) rx->matrix=2;
  if (rx->matrix == 4 || rx->matrix == 5) rx->matrix=2;

  // Determine:
  // 1. Is the id=1, 2, 3 etc
  // 2. What are the id levels as integers (filled in lvlI)
  bool isIdentity = false;
  std::vector<int> lvlI;
  if (rxSolveDat->convertInt && rx->nsub > 1) {
    CharacterVector lvlC = rxSolveDat->idLevels;
    lvlI.resize(lvlC.size());
    isIdentity = true;
    for (int j = (int)lvlC.size(); j--;) {
      lvlI[j] = atoi(CHAR(lvlC[j]));
      if (lvlI[j] != j + 1) isIdentity = false;
    }
  }

  List dat = rxode2_df(doDose, doTBS, lvlI, isIdentity);
  if (rx->whileexit) {
    warning(_("exited from at least one while after %d iterations, (increase with `rxSolve(..., maxwhile=#)`)"), rx->maxwhile);
  }
  if (nPastEvid_global > 0) {
    warning(_("evid_() was called %d time(s) with time <= current solve time; those calls were ignored"), nPastEvid_global);
  }
  if (ssNotConv_global) {
    warning(_("steady state did not converge within 'maxSS' doses (increase with `rxSolve(..., maxSS=#)`)"));
  }
  if (lsAdjFallback_global > 0) {
    warning(_("liblsodaadj solved %d subject(s) with dop853s: their Adams steps were unstable for the adjoint"), lsAdjFallback_global);
  }
  if (lsAdjFlag_global > 0) {
    warning(_("liblsodaadj: %d subject(s) failed the reversal check (the reversed gradient disagrees with the forward sensitivities of the same solve): their gradients are NA so the forward gradient is used"), lsAdjFlag_global);
  }
  if (lsAdjUnver_global > 0) {
    warning(_("liblsodaadj: the reversal of %d subject(s) could not be verified (steps past the stability limit of their formula and no check information): their gradients are NA; supply `check = list(tan, par)` to .rxAdjointSeeded() or use the forward sensitivities (`check = FALSE` returns the unverified values)"), lsAdjUnver_global);
  }
  if (!rxIsNull(rxControl[Rxc_drop])) {
    dat = rxDrop(asCv(rxControl[Rxc_drop], "drop"), dat, asBool(rxControl[Rxc_warnDrop], "warnDrop"));
  }
  // Apply factor conversion only for character (non-integer) IDs.
  if (rxSolveDat->idFactor && rxSolveDat->labelID && rx->nsub > 1
      && !rxSolveDat->convertInt) {
    SEXP didS = dat["id"];
    if (!ALTREP(didS)) {
      RObject did = didS;
      did.attr("levels") = rxSolveDat->idLevels;
      did.attr("class") = "factor";
    }
  }
  if (rxSolveDat->addTimeUnits){
    RObject tmpN = dat["time"];
    tmpN.attr("class") = "units";
    tmpN.attr("units") = rxSolveDat->timeUnitsU;
  }
  dat.attr("class") = CharacterVector::create("data.frame");
  if (rx->add_cov && (rx->matrix == 2 || rx->matrix == 0) &&
      rxSolveDat->covUnits.hasAttribute("names")){
    CharacterVector nmC = rxSolveDat->covUnits.attr("names");
    NumericVector tmpN;
    for (unsigned int i = nmC.size(); i--;){
      tmpN = rxSolveDat->covUnits[i];
      if (rxIs(tmpN, "units")){
        RObject tmpN2 = dat[as<std::string>(nmC[i])];
        tmpN2.attr("class") = "units";
        tmpN2.attr("units") = tmpN.attr("units");
      }
    }
  }
  return dat;
}

// Generate environment for saving solving information
static inline Environment rxSolve_genenv(const RObject &object,
                                         const List &rxControl,
                                         const Nullable<CharacterVector> &specParams,
                                         const List &dat,
                                         const RObject &params,
                                         const RObject &events,
                                         const RObject &inits,
                                         rxSolve_t* rxSolveDat){
  rx_solve* rx = getRxSolve_();
  IntegerVector slvr_counterIv(rxSolveDat->nSize);
  IntegerVector dadt_counterIv(rxSolveDat->nSize);
  IntegerVector  jac_counterIv(rxSolveDat->nSize);
  CharacterVector timeUnits = asCv(rxControl[Rxc_timeUnits], "timeUnits");
  CharacterVector amountUnits = asCv(rxControl[Rxc_amountUnits], "amountUnits");

  // the counters are one cache line apart per subject (rxMemoryCalc.h)
  for (int _ci = 0; _ci < rxSolveDat->nSize; ++_ci) {
    int64_t _co = (int64_t)_ci*RX_CTR_LINE;
    slvr_counterIv[_ci] = _globals.slvr_counter[_co];
    dadt_counterIv[_ci] = _globals.dadt_counter[_co];
    jac_counterIv[_ci]  = _globals.jac_counter[_co];
  }
  Function newEnv("new.env", R_BaseNamespace);
  Environment e = newEnv(_["size"] = 29, _["parent"] = rxode2env());
  getRxModels();
  if(_rxModels.exists(".theta")){
    if (Rf_isMatrix(_rxModels[".theta"])) {
      e[".theta"] = as<NumericMatrix>(_rxModels[".theta"]);
    }
    _rxModels.remove(".theta");
  }
  if(_rxModels.exists(".sigma")){
    if (Rf_isMatrix(_rxModels[".sigma"])) {
      e[".sigma"] = as<NumericMatrix>(_rxModels[".sigma"]);
    }
    _rxModels.remove(".sigma");
  }
  if(_rxModels.exists(".thetaL")){
    SEXP tmp = _rxModels[".thetaL"];
    if (TYPEOF(tmp) == VECSXP && Rf_length(tmp) > 0) {
      e[".thetaL"] = as<List>(tmp);
    } else {
      e[".thetaL"] = R_NilValue;
    }
    _rxModels.remove(".thetaL");
  }
  if(_rxModels.exists(".omegaL")){
    SEXP tmp = _rxModels[".omegaL"];
    if (TYPEOF(tmp) == VECSXP && Rf_length(tmp) > 0) {
      e[".omegaL"] = as<List>(tmp);
    } else {
      e[".omegaL"] = R_NilValue;
    }
    _rxModels.remove(".omegaL");
  }
  if(_rxModels.exists(".sigmaL")){
    SEXP tmp = _rxModels[".sigmaL"];
    if (TYPEOF(tmp) == VECSXP && Rf_length(tmp) > 0) {
      e[".sigmaL"] = as<List>(_rxModels[".sigmaL"]);
    } else {
      e[".sigmaL"] = R_NilValue;
    }
    _rxModels.remove(".sigmaL");
  }
  if(_rxModels.exists(".nestEta")){
    SEXP tmp = _rxModels[".nestEta"];
    if (TYPEOF(tmp) == STRSXP) {
      e[".nestEta"] = tmp;
    }
    _rxModels.remove(".nestEta");
  }
  if(_rxModels.exists(".nestTheta")){
    SEXP tmp = _rxModels[".nestTheta"];
    if (TYPEOF(tmp) == STRSXP) {
      e[".nestTheta"] = tmp;
    }
    _rxModels.remove(".nestTheta");
  }
  e[".check.nrow"] = (double)rx->nr;
  e[".check.ncol"] = dat.size();
  e[".check.names"] = dat.names();
  e[".idLevels"] = as<CharacterVector>(rxSolveDat->idLevels);
  e[".par.pos"] = rxSolveDat->eGparPos;
  e[".par.pos.ini"] = rxSolveDat->fromIni;
  e[".slvr.counter"] = slvr_counterIv;
  e[".dadt.counter"] = dadt_counterIv;
  e[".jac.counter"] = jac_counterIv;
  // the parameters par-loaders injected into this solve, if any, kept now:
  // their buffer holds the last solve's, so a later solve would overwrite them
  if (!_rxInjIdx.empty()) {
    RObject injectedPars = _rxode2_rxGetInjectedPars();
    e[".injectedPars.raw"] = injectedPars;
  }
  e[".nsub"] = (int)rx->nsub;
  e[".nsim"] = (int)rx->nsim;
  {
    NumericVector _tf((int)rx->nsub);
    CharacterVector _idLevels = as<CharacterVector>(rxSolveDat->idLevels);
    for (uint32_t _si = 0; _si < rx->nsub; _si++) {
      _tf[_si] = rx->subjects[_si].tolFactor;
    }
    if ((int)_idLevels.size() == (int)rx->nsub) _tf.names() = _idLevels;
    e[".tolFactor"] = _tf;
  }
  e[".init.dat"] = rxSolveDat->initsC;
  CharacterVector units = CharacterVector::create(amountUnits[0], timeUnits[0]);
  units.names() = CharacterVector::create("dosing","time");
  e["units"] = units;
  e["nobs"] = rx->nobs - rx->nevid9;
  e[".args.object"] = object;
  e["dll"] = rxDll(object);
  e[".args.par0"] = rxSolveDat->par1ini;
  if (rxSolveDat->par1cbind) {
    List tmp = as<List>(rxSolveDat->par1);
    e[".args.params"] = tmp[0];
    if (!rxSolveDat->swappedEvents){
      e[".args.events"] = events;
    } else {
      e[".args.events"] = params;
    }
  } else if (!rxSolveDat->swappedEvents){
    if (rxSolveDat->usePar1){
      e[".args.params"] = rxSolveDat->par1;
    } else {
      e[".args.params"] = params;
    }
    e[".args.events"] = events;
  } else {
    if (rxSolveDat->usePar1){
      e[".args.params"] = rxSolveDat->par1;
    } else {
      e[".args.params"] = events;
    }
    e[".args.events"] = params;
  }
  e[".args.inits"] = inits;
  e[".args"] = rxControl;
  e[".real.update"] = true;
  return e;
}

void rxAssignPtr(SEXP object);

int getNRows(RObject obj){
  switch (obj.sexp_type()){
  case 13: // Integer Vectors
  case REALSXP:
    {
      bool hasDim = obj.hasAttribute("dim");
      if (hasDim){
        // matrix
        IntegerVector ret0  = obj.attr("dim");
        return ret0[0];
      } else {
        return 1;
      }
    }
  case VECSXP:
    {
      bool rn = obj.hasAttribute("row.names");
      if (rn){
        RObject ret0 = obj.attr("row.names");
        if (rxIsInt(ret0)){
          IntegerVector ret1 = IntegerVector(ret0);
          if (ret1.size() == 2 && IntegerVector::is_na(ret1[0])){
            return(ret1[1]);
          } else {
            return ret1.size();
          }
        } else if (rxIsChar(ret0)){
          CharacterVector ret1 = CharacterVector(ret0);
          return ret1.size();
        } else {
          return NA_INTEGER;
        }
      } else {
        return NA_INTEGER;
      }
    }
  default:
    return NA_INTEGER;
  }
}

rxSolve_t rxSolveDatLast;

static inline List rxSolveDatState(rxSolve_t* rxSolveDat){
  return List::create(
    _["addDosing"] = rxSolveDat->addDosing,
    _["timeUnitsU"] = rxSolveDat->timeUnitsU,
    _["addTimeUnits"] = rxSolveDat->addTimeUnits,
    _["covUnits"] = rxSolveDat->covUnits,
    _["par1"] = rxSolveDat->par1,
    _["usePar1"] = rxSolveDat->usePar1,
    _["par1cbind"] = rxSolveDat->par1cbind,
    _["swappedEvents"] = rxSolveDat->swappedEvents,
    _["par1ini"] = rxSolveDat->par1ini,
    _["initsC"] = rxSolveDat->initsC,
    _["nSize"] = rxSolveDat->nSize,
    _["fromIni"] = rxSolveDat->fromIni,
    _["eGparPos"] = rxSolveDat->eGparPos,
    _["idFactor"] = rxSolveDat->idFactor,
    _["labelID"] = rxSolveDat->labelID,
    _["idLevels"] = rxSolveDat->idLevels,
    _["convertInt"] = rxSolveDat->convertInt
  );
}

static inline void rxSolveDatLoadState(rxSolve_t* rxSolveDat, SEXP stateSEXP){
  if (Rf_isNull(stateSEXP)) return;
  List state(stateSEXP);
  SEXP tmp = state["addDosing"];
  rxSolveDat->addDosing = as<Nullable<LogicalVector>>(tmp);
  tmp = state["timeUnitsU"];
  if (!Rf_isNull(tmp)) rxSolveDat->timeUnitsU = tmp;
  rxSolveDat->addTimeUnits = as<bool>(state["addTimeUnits"]);
  tmp = state["covUnits"];
  if (!Rf_isNull(tmp)) rxSolveDat->covUnits = as<List>(tmp);
  tmp = state["par1"];
  if (!Rf_isNull(tmp)) rxSolveDat->par1 = tmp;
  rxSolveDat->usePar1 = as<bool>(state["usePar1"]);
  rxSolveDat->par1cbind = as<bool>(state["par1cbind"]);
  rxSolveDat->swappedEvents = as<bool>(state["swappedEvents"]);
  tmp = state["par1ini"];
  if (!Rf_isNull(tmp)) rxSolveDat->par1ini = tmp;
  tmp = state["initsC"];
  if (!Rf_isNull(tmp)) rxSolveDat->initsC = as<NumericVector>(tmp);
  rxSolveDat->nSize = as<uint32_t>(state["nSize"]);
  rxSolveDat->fromIni = as<bool>(state["fromIni"]);
  tmp = state["eGparPos"];
  if (!Rf_isNull(tmp)) rxSolveDat->eGparPos = as<IntegerVector>(tmp);
  rxSolveDat->idFactor = as<bool>(state["idFactor"]);
  rxSolveDat->labelID = as<bool>(state["labelID"]);
  tmp = state["idLevels"];
  if (!Rf_isNull(tmp)) rxSolveDat->idLevels = as<CharacterVector>(tmp);
  rxSolveDat->convertInt = as<bool>(state["convertInt"]);
}

static inline void rxSolveSaveRxSolve(rxSolve_t* rxSolveDat){
  rxSolveDatLast = rxSolveDat[0];
  // Assigned as a precaution against R's gc()
  _rxModels[".rxSolveDat.mv"] = rxSolveDat->mv;
  _rxModels[".rxSolveDat.addDosing"] = rxSolveDat->addDosing;
  _rxModels[".rxSolveDat.timeUnitsU"] = rxSolveDat->timeUnitsU;
  _rxModels[".rxSolveDat.covUnits"] = rxSolveDat->covUnits;
  _rxModels[".rxSolveDat.par1"] = rxSolveDat->par1;
  _rxModels[".rxSolveDat.par1ini"] = rxSolveDat->par1ini;
  _rxModels[".rxSolveDat.initsC"] = rxSolveDat->initsC;
  _rxModels[".rxSolveDat.eGparPos"] = rxSolveDat->eGparPos;
  _rxModels[".rxSolveDat.sigmaN"] = rxSolveDat->sigmaN;
  _rxModels[".rxSolveDat.omegaN"] = rxSolveDat->omegaN;
  _rxModels[".rxSolveDat.parNumeric"] = rxSolveDat->parNumeric;
  _rxModels[".rxSolveDat.parDf"] = rxSolveDat->parDf;
  _rxModels[".rxSolveDat.parMat"] = rxSolveDat->parMat;
  _rxModels[".rxSolveDat.nmP"] = rxSolveDat->nmP;
  _rxModels[".rxSolveDat.mvIni"] = rxSolveDat->mvIni;
  _rxModels[".rxSolveDat.idLevels"] = rxSolveDat->idLevels;
}

RObject _curPar;
// Whether `p` (inside `mod`) starts a `fun(<digit>` call, not the tail of a
// longer name.
static inline bool rxSimIsCall(const char *mod, const char *p, const char *fun,
                               size_t len) {
  if (strncmp(p, fun, len) || p[len] != '(') return false;
  if (!isdigit((unsigned char)p[len + 1])) return false;
  if (p == mod) return true;
  unsigned char prev = (unsigned char)p[-1];
  return !(isalnum(prev) || prev == '_' || prev == '.');
}

// Past the quoted string that starts at `p`: the closing quote, or the end.
static inline const char *rxSimSkipQuote(const char *p) {
  char quote = *p;
  for (p++; *p && *p != quote; p++) {
    if (*p == '\\' && p[1]) p++;
  }
  return *p ? p : p - 1;
}

// Largest n in the model's `fun(n)` statements (0 when there are none),
// skipping quoted strings.
static inline int rxSimMaxIndex(const char *mod, const char *fun) {
  int ret = 0;
  size_t len = strlen(fun);
  for (const char *p = mod; *p; p++) {
    if (*p == '"' || *p == '\'') {
      p = rxSimSkipQuote(p);
    } else if (rxSimIsCall(mod, p, fun, len)) {
      ret = std::max(ret, atoi(p + len + 1));
    }
  }
  return ret;
}

extern "C" void rxSetSimIdx(int type, const int *idx, int n);

// A chunked solve (R/rxOom.R) supplies the pre-drawn etas through `params` with
// no `omega`; `.oomOmega` in `.rxModels` hands the chunk the omega (one
// covariance per study) so simeta() can still redraw (#1866).
static inline void rxSolveOomOmega(rx_solve *rx, rxSolve_t* rxSolveDat) {
  getRxModels();
  if (!_rxModels.exists(".oomOmega")) return;
  List oo = as<List>(_rxModels[".oomOmega"]);
  _rxModels.remove(".oomOmega");
  List oms = as<List>(oo["omega"]);
  if (oms.size() == 0) return;
  NumericMatrix om0 = as<NumericMatrix>(oms[0]);
  int neta = om0.nrow();
  if (neta == 0) return;
  if (_globals.gomega != NULL) free(_globals.gomega);
  _globals.gomega = (double*)rxMemMalloc(gomega, (2 * neta + neta * neta * oms.size()) * sizeof(double));
  if (_globals.gomega == NULL) {
    rxSolveFree();
    stop(_("memory for inter-individual variability could not be allocated"));
  }
  rx->neta = neta;
  for (int i = 0; i < oms.size(); i++) {
    arma::mat cur = as<arma::mat>(oms[i]);
    std::copy(&cur[0], &cur[0] + neta * neta, _globals.gomega + 2 * neta + i * neta * neta);
  }
  _globals.nOmega = oms.size() > 1 ? 1 : 0;
  arma::vec in = as<arma::vec>(oo["lower"]);
  arma::vec lowerV = fillVec(in, neta);
  in = as<arma::vec>(oo["upper"]);
  arma::vec upperV = fillVec(in, neta);
  std::copy(&lowerV[0], &lowerV[0] + neta, _globals.gomega);
  std::copy(&upperV[0], &upperV[0] + neta, _globals.gomega + neta);
  rxSolveDat->omegaN = as<CharacterVector>((as<List>(om0.attr("dimnames")))[1]);
}

// The recorded omega (type 1) or sigma (type 0) names, or R_NilValue.
static inline SEXP rxSimNamesFor(const List &rxControl, int type) {
  if (Rf_length(rxControl) <= Rxc__simNames) return R_NilValue;
  SEXP sn = rxControl[Rxc__simNames];
  if (TYPEOF(sn) != VECSXP || Rf_length(sn) < 2) return R_NilValue;
  SEXP nms = VECTOR_ELT(sn, 1 - type);
  return TYPEOF(nms) == STRSXP ? nms : R_NilValue;
}

// 1-based position of each of `nms` in `sim`, 0 when absent.
static inline std::vector<int> rxSimMatch(SEXP nms, const CharacterVector &sim) {
  int n = Rf_length(nms);
  std::vector<int> idx(n, 0);
  for (int i = 0; i < n; i++) {
    const char *cur = CHAR(STRING_ELT(nms, i));
    for (int j = 0; j < sim.size(); j++) {
      if (!strcmp(cur, CHAR(sim[j]))) {
        idx[i] = j + 1;
        break;
      }
    }
  }
  return idx;
}

// Error when the model's largest `fun(n)` is past `size` items.
static inline void rxSimCheckRange(const char *m, const char *fun, int size,
                                   const char *what, const char *unit) {
  int n = rxSimMaxIndex(m, fun);
  if (n > 0 && size > 0 && n > size) {
    rxSolveFree();
    stop(_("'%s(%d)' is out of range: '%s' has %d %s(s)"), fun, n, what, size, unit);
  }
}

// Hand the solver where each simeta(n)/simeps(n) index lands: index n names
// the n-th item of the omega/sigma as given, which may have lost items (zero
// variance, supplied in `params`, not in the model) before simulation.  Then
// reject an index past it (#1793).
static inline void rxSolveCheckSimIndex(rxSolve_t* rxSolveDat, rx_solve* rx,
                                        const List &rxControl) {
  int size[2] = {rx->neps, rx->neta};
  for (int type = 0; type < 2; type++) {
    rxSetSimIdx(type, NULL, 0);
    SEXP nms = rxSimNamesFor(rxControl, type);
    if (Rf_isNull(nms)) continue;
    CharacterVector sim = (type == 0) ? rxSolveDat->sigmaN : rxSolveDat->omegaN;
    std::vector<int> idx = rxSimMatch(nms, sim);
    rxSetSimIdx(type, idx.data(), (int)idx.size());
    size[type] = (int)idx.size();
  }
  if (rx->simflg == 0) return;
  CharacterVector mod = rxSolveDat->mv[RxMv_model];
  const char *m = CHAR(STRING_ELT(mod, 0));
  rxSimCheckRange(m, "simeta", size[1], "omega", "eta");
  rxSimCheckRange(m, "simeps", size[0], "sigma", "eps");
}

static inline void rxSolve_assignGpars(rxSolve_t* rxSolveDat){
  unsigned int i;
  rx_solve* rx = getRxSolve_();
  for (unsigned int j = 0; j < (unsigned int)rxSolveDat->nPopPar; j++){
    for (unsigned int k = 0; k < (unsigned int)rx->npars; k++){
      i = k+rx->npars*j;
      if (ISNA(_globals.gpars[i])){
        if (_globals.gParPos[k] == 0){
          _globals.gpars[i] = 0;
        } else if (_globals.gParPos[k] == RX_PAR_FIXED) {
          _globals.gpars[i] = rxSolveDat->fixedPar[k];
        } else if (_globals.gParPos[k] > 0){
          // posPar[i] = j + 1;
          _globals.gpars[i] = rxSolveDat->parMat(j, _globals.gParPos[k]-1);
        } else {
          // posPar[i] = -j - 1;
          _globals.gpars[i] = rxSolveDat->mvIni[-_globals.gParPos[k]-1];
        }
      }
    }
  }
}


// Per-subject tolFactor from rxControl(tolFactor=), by id name or position
static void rxSolveSetTolFactor(rx_solve *rx, const List &rxControl,
                                rxSolve_t *rxSolveDat) {
  SEXP _tfSEXP = rxControl[Rxc_tolFactor];
  if (Rf_isNull(_tfSEXP) || (TYPEOF(_tfSEXP) != REALSXP && TYPEOF(_tfSEXP) != INTSXP)) {
    return;
  }
  NumericVector _tf = as<NumericVector>(_tfSEXP);
  SEXP _tfNames = Rf_getAttrib(_tfSEXP, R_NamesSymbol);
  bool _named = (!Rf_isNull(_tfNames)) && (Rf_length(_tfNames) == (int)_tf.size());
  if (!_named) {
    uint32_t _n = std::min((uint32_t)_tf.size(), rx->nsub);
    for (uint32_t _si = 0; _si < _n; _si++) {
      rx->subjects[_si].tolFactor = _tf[_si];
    }
    return;
  }
  CharacterVector _ids = as<CharacterVector>(rxSolveDat->idLevels);
  CharacterVector _tfn = as<CharacterVector>(_tfNames);
  int _tnSize = (int)_tfn.size();
  for (uint32_t _si = 0; _si < rx->nsub; _si++) {
    std::string _sid = as<std::string>(_ids[_si]);
    for (int _j = 0; _j < _tnSize; _j++) {
      if (as<std::string>(_tfn[_j]) == _sid) {
        rx->subjects[_si].tolFactor = _tf[_j];
        break;
      }
    }
  }
}

static inline SEXP rxSolve_finalize(const RObject &obj,
                                    const List &rxControl,
                                    const Nullable<CharacterVector> &specParams,
                                    const Nullable<List> &extraArgs,
                                    const RObject &params, const RObject &events,
                                    const RObject &inits,
                                    rxSolve_t* rxSolveDat){
#ifdef rxSolveT
  clock_t _lastT0 = clock();
#endif
  rxSolveSaveRxSolve(rxSolveDat);
  rx_solve* rx = getRxSolve_();
  // if (rxSolveDat->throttle){
  //   rx->op->cores = getRxThreads(rx->nsim*rx->nsub, true);
  // }
  if (_globals.zeroTheta) {
    cliAlert(_("zero 'thetaMat' specified, no uncertainty in fixed effects"));
  }
  if (_globals.zeroOmega) {
    cliAlert(_("zero 'omega', no variability from random-effects"));
  }
  if (_globals.zeroSigma) {
    cliAlert(_("zero 'sigma', no unexplained variability"));
  }
  rxSolveSetTolFactor(rx, rxControl, rxSolveDat);
  // An rxSolve() prints only its own solve warnings: an ind_solve() caller that
  // has not flushed (babelmixr2's PopED) loses its lines rather than passing them
  // to this solve's subjects.  SAEM calls par_solve() directly, so the reasons its
  // subjects pushed in between survive until its flush.
  rxSolveWarnReset();
  ssNotConv_global = 0;
  lsAdjFallback_global = 0;
  lsAdjFlag_global = 0;
  lsAdjUnver_global = 0;
  par_solve(rx);
#ifdef rxSolveT
  RSprintf("  Time1: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif// rxSolveT

  List dat = rxSolve_df(obj, rxControl, specParams, extraArgs,
                        params, events, inits, rxSolveDat);
#ifdef rxSolveT
  RSprintf("  Time2: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif// rxSolveT
  // release the lock rxSolve_() took (rxSolveFromRaw_() takes none)
  rxSolveUnlockObj();
  if (rx->matrix == 0 && rxDropB){
    rx->matrix=2;
    warning(_("dropped key column, returning data.frame instead of special solved data.frame"));
  }
#ifdef rxSolveT
  RSprintf("  Time3: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif// rxSolveT
  if (rx->matrix){
    // rxSolveFree();
    for (const char *_nm : {".sigma", ".sigmaL", ".omegaL", ".thetaL", ".theta"}) {
      if (_rxModels.exists(_nm)) _rxModels.remove(_nm);
    }
    if (rx->matrix == 2){
      dat.attr("class") = "data.frame";
#ifdef rxSolveT
      RSprintf("  Time4: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
      _lastT0 = clock();
#endif
      return dat;
    } else {
      // Fill the matrix column by column, straight into its own storage.
      // Rcpp's matrix constructor zero-fills every element before this writes
      // it, as<NumericVector>() of an integer, logical or compact column
      // allocates another whole column to throw away, and the column assignment
      // copies element by element.  A column that is not numeric, integer or
      // logical still goes through as<NumericVector>(), so a character column
      // fails exactly as it did.
      NumericMatrix tmpM(Rcpp::no_init_matrix((R_xlen_t)rx->nr, (R_xlen_t)dat.size()));
      // the row count comes from the allocation, not from rx->nr: rx->nr is 64
      // bit and the allocation takes an int, and the column assignment this
      // replaces wrote through the allocated row count too
      R_xlen_t nrM = (R_xlen_t)tmpM.nrow();
      double *tmpMd = REAL(tmpM);
      for (unsigned int i = dat.size(); i--;){
        double *outCol = tmpMd + (R_xlen_t)i * nrM;
        SEXP curCol = dat[i];
        int curType = TYPEOF(curCol);
        bool byRegion = (Rf_xlength(curCol) == nrM) &&
          (curType == REALSXP || curType == INTSXP || curType == LGLSXP);
        if (byRegion && !ALTREP(curCol)) {
          // a column that is already a plain vector is read straight off
          if (curType == REALSXP) {
            std::memcpy(outCol, REAL(curCol), (size_t)nrM * sizeof(double));
          } else {
            // NA_INTEGER and NA_LOGICAL are the same value
            const int *curInt = (curType == INTSXP) ? INTEGER(curCol) : LOGICAL(curCol);
            for (R_xlen_t _k = 0; _k < nrM; _k++) {
              outCol[_k] = (curInt[_k] == NA_INTEGER) ? NA_REAL : (double)curInt[_k];
            }
          }
          continue;
        }
        if (byRegion) {
          // read a compact or integer column a region at a time, so an ALTREP
          // one is never materialized; NA keeps the meaning
          // as<NumericVector>() gave it.  A class that fills less of the region
          // than asked drops the whole column to the conversion below rather
          // than leaving the buffer's previous chunk in place.
          const int nBuf = 1024;
          double bufR[nBuf];
          int bufI[nBuf];
          for (R_xlen_t _st = 0; _st < nrM; _st += nBuf) {
            R_xlen_t _n = (nrM - _st < (R_xlen_t)nBuf) ? (nrM - _st) : (R_xlen_t)nBuf;
            if (curType == REALSXP) {
              if (REAL_GET_REGION(curCol, _st, _n, bufR) != _n) {
                byRegion = false;
                break;
              }
              std::memcpy(outCol + _st, bufR, (size_t)_n * sizeof(double));
            } else if (curType == INTSXP) {
              if (INTEGER_GET_REGION(curCol, _st, _n, bufI) != _n) {
                byRegion = false;
                break;
              }
              for (R_xlen_t _k = 0; _k < _n; _k++) {
                outCol[_st + _k] = (bufI[_k] == NA_INTEGER) ? NA_REAL : (double)bufI[_k];
              }
            } else {
              if (LOGICAL_GET_REGION(curCol, _st, _n, bufI) != _n) {
                byRegion = false;
                break;
              }
              for (R_xlen_t _k = 0; _k < _n; _k++) {
                outCol[_st + _k] = (bufI[_k] == NA_LOGICAL) ? NA_REAL : (double)bufI[_k];
              }
            }
          }
          if (byRegion) continue;
        }
        // the same conversion, and the same error, as before.  A column of
        // another length cannot happen (a short one is wrapped back to nr
        // before this point), but fill exactly the matrix's rows either way:
        // never write past them, and never leave one unwritten.
        NumericVector curNum = as<NumericVector>(curCol);
        R_xlen_t nCopy = (curNum.size() < nrM) ? (R_xlen_t)curNum.size() : nrM;
        std::copy_n(curNum.begin(), nCopy, outCol);
        for (R_xlen_t _k = nCopy; _k < nrM; _k++) outCol[_k] = NA_REAL;
      }
      tmpM.attr("dimnames") = List::create(R_NilValue,dat.names());
#ifdef rxSolveT
      RSprintf("  Time4: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
      _lastT0 = clock();
#endif
      return tmpM;
    }
  } else {
    CharacterVector cls= CharacterVector::create("rxSolve", "rxSolveParams","rxSolveCovs",
                                                 "rxSolveInits", "rxSolveSimType",
                                                 "data.frame");
    cls.attr(".rxode2.env") = rxSolve_genenv(obj, rxControl, specParams,
                                             dat, params, events,
                                             inits, rxSolveDat);
    // eGparPos
    dat.attr("class") = cls;
#ifdef rxSolveT
    RSprintf("  Time4: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif
    return(dat);
  }
}

#define expandPars_ _rxode2_expandPars_
extern "C" SEXP expandPars_(SEXP objectS, SEXP paramsS, SEXP eventsS, SEXP controlS);

static inline void iniRx(rx_solve* rx) {
  rx->hasEvid2 = 0;
  rx->nsub = 0;
  rx->nsim = 0;
  rx->neta=0;
  rx->neps=0;
  rx->nIndSim=0;
  rx->nSubjConst = 0;
  rx->simflg = 0;
  rx->nall = 0;
  rx->nevid9 = 0;
  rx->nknot = 0;
  rx->nobs = 0;
  rx->nobs2 = 0;
  rx->nr = 0;
  rx->add_cov = 0;
  rx->matrix = 0;
  rx->needSort = 0;
  rx->nMtime = 0;
  rx->stateTrimU = R_PosInf;
  rx->stateTrimL = R_NegInf;
  rx->nCov0 = 0;
  rx->cov0 = NULL;
  rx->nKeepF = 0;
  rx->istateReset=1;
  rx->cens = 0;
  rx->limit = 0;
  rx->safeZero = 1;
  rx->safePow = 1;
  rx->safeLog = 1;
  rx->useStdPow = 0;
  rx->ss2cancelAllPending = false;
  rx->addlKeepsCov = 0;
  rx->addlCovAtTime = 1;
  rx->sumType = 1; // pairwise
  rx->prodType = 1; // long double
  rx->hasFactors = 0;
  rx->ordId = NULL;
  rx->ypNA = NULL;
  rx->sample = false;
  rx->par_sample = NULL;
  rx->maxShift = 0.0;
  rx->maxwhile = 100000;
  rx->whileexit= 0;
  rx->maxExtra = 100;
  rx->extraPushAbort = 0;
  rx->ssInfDurAbort = 0;
  rx->splitBolus = NULL;
  rx->splitBolusN = 0;

  rx_solving_options* op = rx->op;
  op->badSolve = 0;
  nPastEvid_global = 0;
  op->naTime = 0;
  op->ATOL = 1e-8; //absolute error
  op->RTOL = 1e-8; //relative error
  op->H0  = 0;
  op->HMIN = 0;
  op->mxstep = 70000;
  op->MXORDN =12;
  op->MXORDS = 5;
  //
  op->nlhs = 0;
  op->neq = 0;
  op->stiff = 0;
  op->useDense = 0;
  op->adjoint = 0;
  op->adjNbase = 0;
  op->adjNp = 0;
  op->adjFxOff = 0;
  op->adjFpOff = 0;
  op->adjDfOff = -1;
  op->adjJpOff = -1;
  op->adjJyOff = -1;
  op->adjFxdOff = -1;
  op->adjTauOff = -1;
  op->adjDtauOff = -1;
  op->adjDlagOff = -1;
  op->adjDrateOff = -1;
  op->adjDx0Off = -1;
  op->lsodaSensBlock = 0;
  op->ssReset = 0;
  op->adjSensOff = 0;
  op->hasDelay = 0;
  op->ncov = 0;
  op->stiff2 = 0;
  op->autoSwitchMaxStiff    = 10;
  op->autoSwitchMaxNonstiff = 3;
  op->autoSwitchStiffFirst  = 0;
  op->autoSwitchNonstifftol = 0.9;
  op->autoSwitchStifftol    = 0.9;
  op->autoSwitchDtfac       = 2.0;
  op->autoSwitchSwitchMax   = 5;
  op->par_cov = NULL;
  op->par_cov_interp = NULL;
  op->lhs_str = NULL;
  op->inits = NULL;
  op->scale = NULL;
  op->do_par_cov=false;
  // approx fun options
  op->is_locf = 1;
  op->instant_backward = 1;
  op->cores = 0;
  op->extraCmt = 0;
  op->hmax2 = 0; // Determined by diff
  op->rtol2 = NULL;
  op->atol2 = NULL;
  op->ssRtol = NULL;
  op->ssAtol = NULL;
  op->indLin = NULL;
  op->indLinN = 0;
  op->indLinPhiTol = 1e-7;
  op->indLinPhiM = 0;
  op->indLinMatExpType = 3; // Al-Mohy; see rxsolve.R's indLinMatExpType
  op->indLinMatExpOrder = 6;
  op->indLinStepSearch = 1; // secant
  op->indLinMaxIter = 20;
  op->indLinRichardson = 2; // auto
  op->indLinIteration = 3;  // auto (stiffness-gated)
  op->indLinJac = 0; // auto: symbolic when the model carries one
  op->indLinForcing = 1; // ramp: integrate the forcing as a line over the substep
  op->nDisplayProgress = 10000;
  op->isChol = 0;
  op->nsvar = 0;
  op->abort = 0;
  op->minSS = 10;
  op->maxSS = 1000;
  op->doIndLin  = 0;
  op->strictSS = 1;
  op->infSSstep = 12;
  op->ncoresRV = 1;
  op->mxhnil = 0;
  op->hmxi = 0.0;
  op->numLinSens = 0;
  op->numLin = 0;
  op->numLinCarry = 0;
  op->depotLin = 0;
  op->linOffset = 0;
  op->linCmtLagMask = 0;
  op->linCmtOriginMask = 0;
  rx->svar = _globals.gsvar;
  rx->ovar = _globals.govar;
  op->nLlik = 0;
  op->cvodeLinSolver = 1;
}

static inline void rxLoadSplitBolus(List mv, rx_solve *rx) {
  IntegerVector splitBolus = mv[RxMv_splitBolus];
  if (splitBolus.size() < 2) return;
  rx->splitBolusN = splitBolus.size();
  rx->splitBolus = (int*)malloc(rx->splitBolusN * sizeof(int));
  if (rx->splitBolus == NULL) {
    rxSolveFree();
    stop(_("ran out of memory"));
  }
  std::copy(INTEGER(splitBolus), INTEGER(splitBolus) + rx->splitBolusN, rx->splitBolus);
}

void getLinInfo(List mv, int &numLinSens, int &numLin, int &depotLin);

// Bitmask of the linCmt() block's physical compartments carrying a modeled
// alag(), for op->linCmtLagMask.  `mv[RxMv_stateProp]` is parallel to
// `mv[RxMv_state]`, which is the compartment order, and the linCmt() block is
// the trailing `numLin + numLinSens` compartments, so block index c is state
// index `linOffset + c`.  propAlag is src/tran.h's bit 4 (not included here).
static inline int rxLinCmtPropMask(List mv, int linOffset, int numLin, int bits) {
  if (numLin <= 0 || mv.size() <= RxMv_stateProp) return 0;
  IntegerVector stateProp = mv[RxMv_stateProp];
  int mask = 0;
  int n = stateProp.size();
  int nLin = numLin < 31 ? numLin : 31;   // same clamp linCmtDoseScan() uses
  for (int c = 0; c < nLin; ++c) {
    int i = linOffset + c;
    if (i < 0 || i >= n) continue;
    if ((stateProp[i] & bits) != 0) mask |= (1 << c);
  }
  return mask;
}

static inline int rxLinCmtLagMask(List mv, int linOffset, int numLin) {
  return rxLinCmtPropMask(mv, linOffset, numLin, 4);
}

// Per-compartment "has a modeled alag()" table for _rxPushDose(), so a pushed
// steady-state dose into a lagged compartment expands the way the event table
// does (rxode2#1349).  op->linCmtLagMask answers the same question but only
// for the linCmt() block and only for its first 31 compartments; an ODE model
// can have more states than that, so this is a plain array over all of them.
// Uses mv[RxMv_alag] -- the same 1-based compartment list etTran.cpp reads --
// rather than the stateProp bit, so both engines agree by construction.
static inline void rxLoadAlagCmt(List mv, int neq, bool ssAtDoseTime) {
  if (_globals.galagCmt != NULL) {
    R_Free(_globals.galagCmt);
    _globals.galagCmt = NULL;
  }
  _globals.galagCmtN = 0;
  if (neq <= 0) return;
  _globals.galagCmt = R_Calloc(neq, int);
  _globals.galagCmtN = neq;
  // etTrans() only rewrites a steady-state dose to its unlagged form under
  // ssAtDoseTime, so an all-zero table is the right answer when it is off
  if (!ssAtDoseTime) return;
  if (mv.size() <= RxMv_alag) return;
  IntegerVector alag = mv[RxMv_alag];
  for (int i = 0; i < alag.size(); ++i) {
    int c = alag[i];
    if (c >= 1 && c <= neq) _globals.galagCmt[c - 1] = 1;
  }
}

// Compartments whose DOSE the model moves or scales -- a modeled alag()
// (propAlag, bit 4) or f() (propF, bit 2) -- or whose initial amount it sets
// (cmt(0), prop0, bit 1: linCmtB which1 = -11 reads it off the per-origin
// decomposition) -- for op->linCmtOriginMask.
static inline int rxLinCmtOriginMask(List mv, int linOffset, int numLin) {
  return rxLinCmtKindMask([&](int bits) { return rxLinCmtPropMask(mv, linOffset, numLin, bits); });
}

// LRW/LIW of the restored solve's work arrays for ODE method `stiff` with `neq` states
static inline void rxRworkSizes(int stiff, int neq, int &lrw, int &liw) {
  if (stiff == 107) {
    /* bdf: DVODE BDF (MF=22): LRW = 22+9*NEQ+2*NEQ^2, LIW = 30+NEQ */
    lrw = 22 + 9 * neq + 2 * neq * neq;
    liw = 30 + neq;
  } else if (stiff == 106) {
    /* lsode: DVODE Adams (MF=10): LRW = 20+16*NEQ, LIW = 30.
     * Standard LSODA sizing covers LRW; use 30+NEQ for LIW. */
    lrw = 22 + neq * std::max(16, neq + 9);
    liw = 30 + neq;
  } else {
    lrw = 22 + neq * std::max(16, neq + 9);
    liw = 20 + neq;
  }
}

static int _rxSolveCallN = 0;

// Restore serialized state then run integration + build output data frame.
// rxSolveFromRaw_(): the model-derived masks and ssCmt hold, which the saved
// state does not carry
static void rxRawRestoreModel(const List &mvRaw, const List &rxControl,
                              rx_solving_options* op) {
  // Which linCmt() compartments carry a modeled alag() is a property of the
  // MODEL, so take it from the model rather than the stream: a stream
  // written before format 6 does not carry it at all, and would otherwise
  // leave the mask at 0 and let linCmtB(which1 = -3) answer a mixed-delay
  // regimen it should refuse (nlmixr2/rxode2#1119).  Only when the model
  // describes the layout that was just restored, though -- otherwise the
  // stream's own value (format 6 and later) is the better answer.
  if (mvRaw.size() > RxMv_state) {
    CharacterVector mvState = mvRaw[RxMv_state];
    if (mvState.size() == op->neq) {
      op->linCmtLagMask = rxLinCmtLagMask(mvRaw, op->linOffset, op->numLin);
      op->linCmtOriginMask = rxLinCmtOriginMask(mvRaw, op->linOffset, op->numLin);
    }
    // rxRestoreStateRaw() frees the globals, so this has to be rebuilt here
    // exactly as linCmtLagMask above is
    rxLoadAlagCmt(mvRaw, op->neq, asBool(rxControl[Rxc_ssAtDoseTime], "ssAtDoseTime"));
    // rxSolve(ssCmt=) is set by the solve, not the saved state
    std::string _ssCmtErr = rxSsHoldSetup(rxControl, mvRaw, op);
    if (!_ssCmtErr.empty()) {
      rxSolveFree();
      stop(_ssCmtErr.c_str());
    }
    if (_globals.gssAtol != NULL) rxSsHoldAtol(_globals.gssAtol, op->neq);
    if (_globals.gssAtolThread != NULL) {
      for (int _core = 0; _core < op->cores; _core++) {
        rxSsHoldAtol(_globals.gssAtolThread + _core * op->neq, op->neq);
      }
    }
  }
}

// rxSolveFromRaw_(): the per-thread pools, which are not serialized
static void rxRawEnsurePools(rx_solving_options* op) {
  seedEng((int)(op->cores));
  _p_ensureLinCmtA((int)op->cores);
  _p_ensureLinCmtB((int)op->cores);
  ensureLsodaCtxPool((int)op->cores);
  ensureIndLinExpCache((int)op->cores);
  ensureExtraDosing((int)op->cores);
  int _bneq = (int)op->neq;
  int _lrw, _liw;
  rxRworkSizes(op->stiff, _bneq, _lrw, _liw);
  ensureRworkPool((int)op->cores, _lrw, _liw);
}

// rxSolveFromRaw_(): claim the GPU setup R installed for this model
static void rxRawGpuClaim(const List &mvRaw, rx_solving_options* op) {
  if (op->stiff >= 110 && op->stiff <= 114) {
    // a restored GPU solve runs on the setup R installed for this model just
    // before, with the restored per-thread pools as its slots
    CharacterVector _trans = mvRaw[RxMv_trans];
    std::string _key = as<std::string>(_trans[RxMvTrans_model_vars]) + ":" +
      std::to_string(op->stiff);
    if (!rxGpuSolveClaim(_key.c_str())) {
      (Rf_errorcall)(R_NilValue, _("the GPU solve of the restored state is not set up"));
    }
    if (op->cores <= 1) rxGpuSolveOneThread();
    rxGpuSolveWorkers(op->cores);
  }
}

// flags["histRec"]; model variables parsed before it are reparsed in R (#2819)
static int rxMvHistRec(const List &mv) {
  SEXP fl = mv[RxMv_flags];
  if (TYPEOF(fl) == INTSXP && Rf_length(fl) > RxMvFlag_histRec) {
    return INTEGER(fl)[RxMvFlag_histRec];
  }
  Function f = getRxFn(".rxHistRecOld");
  return as<int>(f(mv));
}

// By parameter: whether its change between records changes the solve (flags
// attribute "solveVars"; model variables parsed before it are reparsed in R)
static std::vector<char> rxSolvePar;
extern "C" int rxParChangesSolve(int p) {
  return p >= (int)rxSolvePar.size() || rxSolvePar[p];
}

static CharacterVector rxMvSolveVars(const List &mv) {
  SEXP vars = Rf_getAttrib(mv[RxMv_flags], Rf_install("solveVars"));
  if (TYPEOF(vars) == STRSXP) return vars;
  Function f = getRxFn(".rxSolveVarsOld");
  return f(mv);
}

static void rxSetSolvePar(const List &mv, const CharacterVector &vars) {
  CharacterVector pars = mv[RxMv_params];
  std::unordered_set<std::string> used;
  for (int i = 0; i < vars.size(); ++i) used.insert(as<std::string>(vars[i]));
  rxMemAssign(fixed, rxSolvePar, pars.size(), 0);
  for (int i = 0; i < pars.size(); ++i) rxSolvePar[i] = used.count(as<std::string>(pars[i])) != 0;
}

// [[Rcpp::export]]
SEXP rxSolveFromRaw_(const RObject &obj, const RObject &rawObj,
                              const RObject &solveState,
                              const List &rxControl,
                              const Nullable<CharacterVector> &specParams,
                              const Nullable<List> &extraArgs,
                              const RObject &params, const RObject &events,
                              const RObject &inits) {
  // Load compiled model and assign function pointers
  if (!rxDynLoad(obj)) {
    (Rf_error)(_("rxSolve: cannot load rxode2 dll for model"));
  }

  // Take the model variables BEFORE the restore.  rxModelVars_() can run R --
  // a model that came from another package and no longer validates is
  // re-parsed here -- and nothing that runs R belongs between rxRestoreStateRaw()
  // and the solve it set up.  This is also the order the ordinary rxSolve_()
  // path uses: model vars first, then op.
  List mvRaw = rxModelVars_(obj);
  int histRec = rxMvHistRec(mvRaw);
  CharacterVector solveVars = rxMvSolveVars(mvRaw);

  // Restore the pre-integration solve state from binary file.
  // rxRestoreStateRaw calls rxSolveFreeC() (which clears ODE function pointers),
  // then rebuilds inds_global via rxOptionsIniEnsure and populates per-subject data.
  // Under unwindProtect, so a refusal's Rf_error() unwinds as a C++ exception
  // and releases mvRaw rather than leaking it past this frame; a C++ exception
  // is carried out of R_UnwindProtect's C frame and rethrown here.
  std::exception_ptr restoreErr;
  Rcpp::unwindProtect([&]() -> SEXP {
    try {
      rxRestoreStateRaw(rawObj);
    } catch (...) {
      restoreErr = std::current_exception();
    }
    return R_NilValue;
  });
  if (restoreErr) std::rethrow_exception(restoreErr);
  // Re-assign ODE function pointers cleared by rxSolveFreeC inside rxRestoreStateRaw.
  // rxUpdateFuns sets rx->subjects = inds_global (same pointer restored above).
  rxAssignPtr(SEXP(obj));

  // Build a minimal rxSolveDat for the finalize path.
  // DO NOT memset -- rxSolve_t contains Rcpp objects (List, RObject, etc.)
  // whose constructors initialize internal SEXP to R_NilValue; memset would
  // corrupt those to NULL pointer, causing VECTOR_ELT crashes.
  rxSolve_t rxSolveDat{};
  rxSolveDat.updateObject  = false;
  rxSolveDat.isRxSolve     = false;
  rxSolveDat.isEnvironment = false;
  rxSolveDat.hasCmt        = false;
  rxSolveDat.addDosing = as<Nullable<LogicalVector>>(rxControl[Rxc_addDosing]);
  // rxControl(ssMethod=) is a solve-time global, not part of the saved state
  ssMethod_global = (Rf_length(rxControl) > Rxc_ssMethod) ?
    asInt(rxControl[Rxc_ssMethod], "ssMethod") : 0;
  rxSolveDatLoadState(&rxSolveDat, solveState);
  if (Rf_isNull(solveState)) {
    getRxSolve_()->matrix = 2;
  }

  // Mirror the setup calls that rxSolve_ does before rxSolve_finalize.
  // rxRestoreStateRaw rebuilds op (including op->neq and op->cores) and
  // inds_global, but the thread-local pools are not serialized and must
  // be re-created here.
  {
    rx_solve* rx = getRxSolve_();
    rx_solving_options* op = rx->op;
    if (op->cores == 0) op->cores = 1;
    rxRawRestoreModel(mvRaw, rxControl, op);
    // crossTime()/crossValue() state, as rxSolve_() sets it up
    {
      SEXP _fl = mvRaw.size() > RxMv_flags ? VECTOR_ELT(mvRaw, RxMv_flags) : R_NilValue;
      rxCrossSetN((TYPEOF(_fl) == INTSXP && Rf_length(_fl) > RxMvFlag_nCross) ?
                  INTEGER(_fl)[RxMvFlag_nCross] : 0);
      rxModelHistRec = histRec;
      rxSetSolvePar(mvRaw, solveVars);
      if (mvRaw.size() > RxMv_state) rxCrossSetCopies(mvRaw[RxMv_state]);
      // nsub/nsim are restored with the solve (nSize only with a solve state)
      rxCrossAlloc((int)(rx->nsub * (rx->nsim > 0 ? rx->nsim : 1)));
    }
    rxRawEnsurePools(op);
    rxRawGpuClaim(mvRaw, op);
  }

  RObject ret = rxSolve_finalize(obj, rxControl, specParams, extraArgs,
                                 params, events, inits, &rxSolveDat);
  // the restore's warning, given once the solve has returned, since R code a
  // calling handler runs could solve again and replace the restored state;
  // under warn = 2 its error comes after a finished solve, as on rxSolve()'s
  // path, which collects warnings and gives them after the solve
  rxLinCmtScaleWarn();
  return ret;
}
extern "C" int solveMethodThreadSafe(rx_solving_options* op) {
  int stiff = op->stiff;
  /* lsoda (1), lsode (106), and bdf (107) use non-reentrant Fortran COMMON
   * blocks and must run single-threaded.  indLin (3) was on this list by
   * association and is not one of them: its default backend (matexp_MH09) is
   * plain C with a stack workspace, its one Fortran backend (matexpRBS) uses
   * automatic arrays with no SAVE/COMMON, and its caches are already per
   * thread (src/expm.cpp). */
  return stiff != 1 && stiff != 106 && stiff != 107;
}

// Test-only accessor for the linCmt() finite-difference control values that
// land in the global rx_solve struct (nlmixr2/rxode2#1276): rx->sensType and
// rx->sensH must come from their own, distinct rxControl slots.
// [[Rcpp::export]]
List rxLinCmtSensDebug_() {
  rx_solve *rx = getRxSolve_();
  return List::create(_["sensType"]=rx->sensType, _["sensH"]=rx->sensH);
}

// The methods that read calc_jac() (rxIsImplicit() in R): ros4, iem,
// ros43/ros6/backwardEuler/gauss6/iiic6/radauiia5/geng5/sdirk43 and ros54p
static inline bool rxImplicitMethod(int m) {
  return m == 13 || m == 14 || (m >= 31 && m <= 38) || m == 108;
}

static inline void rxCompileJoinPending(SEXP trans); // R/compileAsync.R hooks, below

// Swap in the model with its analytic Jacobian (see rxSolve_()); true when
// swapped
static bool rxJacSwapModel(RObject &object, rxSolve_t *rxSolveDat) {
  CharacterVector _tr = rxSolveDat->mv[RxMv_trans];
  if (as<std::string>(_tr[RxMvTrans_jac]) == "fulluser") return false;
  // a pending background build is joined first, so the source dydt is bound below
  rxCompileJoinPending(as<SEXP>(_tr));
  Function _jm = getRxFn(".rxJacSolveModelC");
  RObject _jo = _jm(object);
  if (Rf_isNull(_jo)) return false;
  // the original dydt keeps this Jacobian (rxJacFor() in par_solve.cpp)
  if (rxIsLoaded(object)) rxJacSrcSet(_tr);
  object = _jo;
  rxSolveDat->mv = rxModelVars(object);
  return true;
}

// [[Rcpp::export]]
SEXP rxSolve_(const RObject &obj, const List &rxControl,
              const Nullable<CharacterVector> &specParams,
              const Nullable<List> &extraArgs,
              const RObject &params, const RObject &events, const RObject &inits,
              const int setupOnly){
  _rxSolveCallN++;
  if (setupOnly == 0){
    rxSolveFree();
  }
  rxJacSrcSet(R_NilValue);
  rxDropB = false;

  // Solve-from-file dispatch has been moved to R (rxSolve.default).
#ifdef rxSolveT
  clock_t _lastT0 = clock();
#endif
  if (!rxIs(rxControl,"rxControl")){
    rxSolveFree();
    stop(_("control list not setup correctly"));
  }
  maxAtolRtolFactor = asDouble(rxControl[Rxc_maxAtolRtolFactor], "maxAtolRtolFactor");
  RObject scale = rxControl[Rxc_scale];
  int method = asInt(rxControl[Rxc_method], "method");
  NumericVector atolNV = asNv(rxControl[Rxc_atol], "atol");
  NumericVector rtolNV = asNv(rxControl[Rxc_rtol], "rtol");
  NumericVector atolNVss = asNv(rxControl[Rxc_ssAtol], "ssAtol");
  NumericVector rtolNVss = asNv(rxControl[Rxc_ssRtol], "ssRtol");
  int maxsteps = asInt(rxControl[Rxc_maxsteps], "maxsteps");
  double hmin = asDouble(rxControl[Rxc_hmin], "hmin");
  double hini = asDouble(rxControl[Rxc_hini], "hini");
  int maxordn = asInt(rxControl[Rxc_maxordn], "maxordn");
  int maxords = asInt(rxControl[Rxc_maxords], "maxords");
  int covs_interpolation = asInt(rxControl[Rxc_covsInterpolation], "covsInterpolation");
  bool addCov = asBool(rxControl[Rxc_addCov], "addCov");
  int matrix = asInt(rxControl[Rxc_returnType], "returnType");
  int nDisplayProgress = asInt(rxControl[Rxc_nDisplayProgress], "nDisplayProgress");
  NumericVector stateTrim = asNv(rxControl[Rxc_stateTrim], "stateTrim");
  double stateTrimU= R_PosInf;
  double stateTrimL= R_NegInf;
  if (stateTrim.size() == 2){
    if (stateTrim[0] > stateTrim[1]){
      stateTrimU = stateTrim[0];
      stateTrimL = stateTrim[1];
    } else {
      stateTrimU = stateTrim[1];
      stateTrimL = stateTrim[0];
    }
  } else if (stateTrim.size() == 1){
    if (!ISNA(stateTrimU)){
      stateTrimU = fabs(stateTrim[0]);
      stateTrimL = -stateTrimU;
    }
  } else {
    RSprintf("rxControl\n");
    print(rxControl[Rxc_stateTrim]);
    RSprintf("stateTrim\n");
    print(stateTrim);
    rxSolveFree();
    stop("'stateTrim' must be a vector of 1-2 elements");
  }
  rxSolve_t rxSolveDat0;
  rxSolve_t* rxSolveDat = &rxSolveDat0;
  RObject object;
  rxSolveDat->hasICov = !Rf_isNull(rxControl[Rxc_iCov]);
  rxSolveDat->updateObject = asBool(rxControl[Rxc_updateObject], "updateObject");
  rxSolveDat->isRxSolve = rxIs(obj, "rxSolve");
  rxSolveDat->isEnvironment = rxIs(obj, "environment");
  rxSolveDat->idFactor= asBool(rxControl[Rxc_idFactor], "idFactor");
  rxSolveDat->warnIdSort = asBool(rxControl[Rxc_warnIdSort], "warnIdSort");
  RObject trueParams;
  RObject trueEvents;
  bool swappedEvents=false;
  if (rxIs(params, "rx.event")){
    trueEvents = params;
    trueParams = events;
    swappedEvents=true;
  } else if (rxIs(events, "rx.event")){
    trueEvents = events;
    trueParams = params;
  } else {
    rxSolveFree();
    stop(_("cannot solve without event information\nthis can occur when the data frame you are providing does not have the column 'time'"));
  }
  getRxModels();
  bool didNesting=false;
  if (rxSolveDat->updateObject && !rxSolveDat->isRxSolve && !rxSolveDat->isEnvironment) {
    if (rxIs(rxCurObj, "rxSolve")){
      object = rxCurObj;
      rxSolveDat->isRxSolve = true;
    } else {
      rxSolveFree();
      stop(_("cannot update this object"));
    }
  } else {
    object = obj;
    // Update rxode2 model (if needed) and simulate nesting
    if ((!Rf_isNull(rxControl[Rxc_thetaMat]) ||
         !Rf_isNull(rxControl[Rxc_omega]) ||
         !Rf_isNull(rxControl[Rxc_sigma])) &&
        rxIs(rxControl[Rxc_omega], "lotri") &&
        TYPEOF(rxControl[Rxc_sigma]) != STRSXP
        ) {
      // Update model, events and parameters based on nesting
      _rxModels[".nestPars"] = expandPars_(wrap(object), wrap(trueParams),
                                           wrap(trueEvents), wrap(rxControl));
      object = _rxModels[".nestObj"];
      trueEvents = _rxModels[".nestEvents"];
      didNesting=true;
    } else {
      object = obj;
    }
    rxSolveDat->mv = rxModelVars(object);
  }
  if (rxSolveDat->mv.size() == 0) {
    // sometimes the model variables have not been assigned, but this
    // needs to be assigned to set the user defined functions
    // this is shown indirectly in the backward compatible testing
    // where the subscript wasn't defined;  See #750
    rxSolveDat->mv = rxModelVars(object);
  }
  _rxode2_udfEnvSet(rxSolveDat->mv[RxMv_udf]);
  LogicalVector recompileUdf = _rxode2_assignUdf(rxSolveDat->mv[RxMv_udf]);

  if (recompileUdf[0]) {
    Function rxode2 = getRxFn("rxode2");
    object = rxode2(object);
    rxSolveDat->mv = rxModelVars(object);
  }
  // The event data belongs to the model as given: the Jacobian model swapped in
  // below has the same parameters and states, and a table etTrans() translated
  // for the given model is used as it is
  RObject dataModel = object;
  // can run the R parser, so before any solve setup
  int histRec = rxMvHistRec(rxSolveDat->mv);
  CharacterVector solveVars = rxMvSolveVars(rxSolveDat->mv);
  if (!rxSolveDat->isRxSolve && !rxSolveDat->isEnvironment &&
      (rxImplicitMethod(asInt(rxControl[Rxc_method], "method")) ||
       rxImplicitMethod(asInt(rxControl[Rxc_stiff2], "stiff2")))) {
    // An implicit method needs the model's analytic Jacobian; without df()/dy()
    // lines calc_jac() is an empty stub.  rxSolve() swaps in the model with its
    // Jacobian before calling here; a solve set up from C (nlmixr2est) gets the
    // same model now, once, when it keeps the parameter, state and lhs order.
    // (A GPU method's setup is keyed by the model as given; its host fallback
    // swaps below.)
    rxJacSwapModel(object, rxSolveDat);
  }
  if (rxSolveDat->isRxSolve || rxSolveDat->isEnvironment){
    rx_solve* rx = getRxSolve_();
    iniRx(rx);
    rx->maxwhile = asInt(rxControl[Rxc_maxwhile], "maxwhile");
    rx->maxExtra = asInt(rxControl[Rxc_maxExtra], "maxExtra");
    rx->extraPushAbort = 0;
    rx->ssInfDurAbort = 0;
    rxLoadSplitBolus(rxSolveDat->mv, rx);
    rx->sumType = asInt(rxControl[Rxc_sumType], "sumType");
    rx->prodType = asInt(rxControl[Rxc_prodType], "prodType");
    return rxSolve_update(object, rxControl, specParams,
                          extraArgs, params, events, inits,
                          rxSolveDat);
  } else {
    rxSolveLockObj(object);
#ifdef rxSolveT
    RSprintf("Time1: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    // Load model
    if (!rxDynLoad(object)){
      rxSolveFree();
      stop(_("cannot load rxode2 dlls for this model"));
    }
    // Get model
    // Get the C solve object
    rx_solve* rx = getRxSolve_();
    iniRx(rx);
    rx->nIndSim = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_nIndSim];
    rx->nSubjConst = rxSubjConstSetup(rx, rxSolveDat->mv[RxMv_trans],
                                      rxSubjConstFlag(rxSolveDat->mv[RxMv_flags]));
    rx->mixnum  = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_mix];
    rx->simflg  = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_simflg];
    rx->ndiff   =  INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_ndiff];
    rx->sensType= asInt(rxControl[Rxc_linCmtSensType], "linCmtSensType");
    // "auto" resolves here, at the one place the control is read, so every
    // solve path (threaded rxSolve() and ind_solve()) sees the same method.
    rx->sensType = linCmtSensResolveAuto(rx->sensType, rx->ndiff,
                                         INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_ncmt],
                                         INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_ka]);
    // flag 16 only exists in model variables parsed by this version
    rx->linCmtBraw = (Rf_length(rxSolveDat->mv[RxMv_flags]) > RxMvFlag_linCmtBraw) ?
      INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_linCmtBraw] : 1;
    rx->sensH   = asDouble(rxControl[Rxc_linCmtSensH], "linCmtSensH");
    // A control list built before this slot existed (an older reverse
    // dependency's) gets the same route rxSolve()'s own default resolves to,
    // so the two cannot drift: 2 = the closed-form transition matrix.
    rx->linCmtSensPhi = (Rf_length(rxControl) > Rxc_linCmtSensPhi) ?
      asInt(rxControl[Rxc_linCmtSensPhi], "linCmtSensPhi") : 2;
    rx->nonmem = (Rf_length(rxControl) > Rxc_nonmem) ?
      (int)asBool(rxControl[Rxc_nonmem], "nonmem") : 0;
    rx->rateAtDoseTime = (Rf_length(rxControl) > Rxc_rateAtDoseTime) ?
      (int)asBool(rxControl[Rxc_rateAtDoseTime], "rateAtDoseTime") : 0;
    rx->durAtDoseTime = (Rf_length(rxControl) > Rxc_durAtDoseTime) ?
      (int)asBool(rxControl[Rxc_durAtDoseTime], "durAtDoseTime") : rx->nonmem;
    rx->doseAtRecord = (Rf_length(rxControl) > Rxc_doseAtRecord) ?
      (int)asBool(rxControl[Rxc_doseAtRecord], "doseAtRecord") : rx->nonmem;
    rx->addlCovAtTime = (Rf_length(rxControl) > Rxc_addlCovAtTime) ?
      (int)asBool(rxControl[Rxc_addlCovAtTime], "addlCovAtTime") : !rx->nonmem;
    tieOrderData_global = (rxControlTieOrder(rxControl) == "data");
    // only a lagged dose can still be ahead of a reset, so a model with no
    // alag() skips the scan
    resetCancelsPending_global = (int)rxControlResetCancelsPending(rxControl) &&
      rxSolveDat->mv.size() > RxMv_alag &&
      Rf_length(rxSolveDat->mv[RxMv_alag]) > 0;
    ssMethod_global = (Rf_length(rxControl) > Rxc_ssMethod) ?
      asInt(rxControl[Rxc_ssMethod], "ssMethod") : 0;
    rx->sumType = asInt(rxControl[Rxc_sumType], "sumType");
    rx->prodType = asInt(rxControl[Rxc_prodType], "prodType");
    rx->maxwhile = asInt(rxControl[Rxc_maxwhile], "maxwhile");
    rx->maxExtra = asInt(rxControl[Rxc_maxExtra], "maxExtra");
    rx->extraPushAbort = 0;
    rx->ssInfDurAbort = 0;
    rxLoadSplitBolus(rxSolveDat->mv, rx);
    rx_solving_options* op = rx->op;
    op->naTimeInputWarn = 0;
    op->naTimeInput = asInt(rxControl[Rxc_naTimeHandle], "naTimeHandle");
#ifdef rxSolveT
    RSprintf("Time2: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    _rxModels[".lastEvents"] = trueEvents;
    _rxModels[".lastParNames"] = trueParams.attr("names");
    _rxModels[".lastNrow"] = getNRows(trueParams);
    _rxModels[".lastMv"] = rxSolveDat->mv;
    _rxModels[".lastControl"] = rxControl;
    _rxModels[".lastInits"] = inits;
    rxSolveDat->addDosing = asNLv(rxControl[Rxc_addDosing], "addDosing");
#ifdef rxSolveT
    RSprintf("Time3: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    CharacterVector pars = rxSolveDat->mv[RxMv_params];
    rx->npars = pars.size();
    rxSolveDat->hasCmt = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_hasCmt] == 1;
    // Assign Pointers
    rxAssignPtr(rxSolveDat->mv);
    rx->nKeepF = 0;
    rx->stateTrimU = stateTrimU;
    rx->stateTrimL = stateTrimL;
    rx->matrix = matrix;
    rx->linB = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_linB];
    rx->linCmtOral0 = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_ka];
    rx->linCmtNcmt = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_ncmt];

    rx->linCmtGillFtol = asDouble(rxControl[Rxc_linCmtGillFtol], "linCmtGillFtol");
    rx->linCmtGillK = asInt(rxControl[Rxc_linCmtGillK], "linCmtGillK");
    rx->linCmtGillStep = asDouble(rxControl[Rxc_linCmtGillStep], "linCmtGillStep");
    rx->linCmtGillRtol = asDouble(rxControl[Rxc_linCmtGillRtol], "linCmtGillRtol");

    rx->linCmtShiErr = asDouble(rxControl[Rxc_linCmtShiErr], "linCmtShiErr");
    rx->linCmtShiMax = asInt(rxControl[Rxc_linCmtShiMax], "linCmtShiMax");
    rx->linCmtHcmt = asInt(rxControl[Rxc_linCmtHcmt], "linCmtHcmt");
    rx->linCmtHmeanI = asInt(rxControl[Rxc_linCmtHmeanI], "linCmtHmeanI");
    rx->linCmtHmeanO = asInt(rxControl[Rxc_linCmtHmeanO], "linCmtHmeanO");
    rx->linCmtSuspect = asDouble(rxControl[Rxc_linCmtSuspect], "linCmtSuspect");
    rx->linCmtForwardMax = asInt(rxControl[Rxc_linCmtForwardMax], "linCmtForwardMax");

    // read-only while solving, so the threads share one copy
    rxLinCmtScaleSet(rx, rxControl[Rxc_linCmtScale]);

    rx->needSort = as<int>(rxSolveDat->mv[RxMv_needSort]);
    rx->nMtime = as<int>(rxSolveDat->mv[RxMv_nMtime]);
    rx->add_cov = (int)(addCov);
    rx->istateReset = 1; // deprecated rxControl slot, kept so the indices stay put
    rx->safeZero = asInt(rxControl[Rxc_safeZero], "safeZero");
    rx->safePow = asInt(rxControl[Rxc_safePow], "safePow");
    rx->safeLog = asInt(rxControl[Rxc_safeLog], "safeLog");
    rx->useStdPow = asInt(rxControl[Rxc_useStdPow], "useStdPow");
    rx->ss2cancelAllPending = asInt(rxControl[Rxc_ss2cancelAllPending], "ss2cancelAllPending");
    rx->addlKeepsCov = (int)asBool(rxControl[Rxc_addlKeepsCov], "addlKeepsCov");
    op->ssSolved = asInt(rxControl[Rxc_ssSolved], "ssSolved");
    op->indOwnAlloc = asInt(rxControl[Rxc_indOwnAlloc], "indOwnAlloc");
    if (op->indOwnAlloc == -1) {
      op->indOwnAlloc = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_evid_];
    }
    op->useDense = (int)asBool(rxControl[Rxc_dense], "dense");
    op->hasDelay = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_hasDelay];
    rxModelEvidPush = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_evid_] != 0;
    rxLhsStoreReset(); // a caller turns the lhs store on per solve
    rxModelTimeSet(rxSolveDat->mv[RxMv_flags]);
    rxModelHistRec = histRec;
    rxSetSolvePar(rxSolveDat->mv, solveVars);
    // crossTime()/crossValue() call sites (none in models parsed before them)
    rxCrossSetN((Rf_length(rxSolveDat->mv[RxMv_flags]) > RxMvFlag_nCross) ?
                INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_nCross] : 0);
    rxCrossSetCopies(rxSolveDat->mv[RxMv_state]);
    // Build the delay-history column map: record dense history only for the ODE
    // states that delay() actually looks back on (propDelay bit in stateProp).
    // delayState[col] = ODE state index for history column `col`; delayCol[state]
    // is the inverse (-1 for states with no delay), used by _rxDelay to read its
    // compacted column.  Both are indexed in increasing ODE-state order, the same
    // order stateProp / the runtime dense coefficients use.
    op->nDelayState = 0;
    op->delayState = NULL;
    op->delayCol = NULL;
    if (op->hasDelay) {
      IntegerVector _stateProp = rxSolveDat->mv[RxMv_stateProp];
      int _nState = _stateProp.size();
      int _nAlloc = _nState > 0 ? _nState : 1;
      if (_globals.gdelayCol != NULL) R_Free(_globals.gdelayCol);
      if (_globals.gdelayState != NULL) R_Free(_globals.gdelayState);
      _globals.gdelayCol = R_Calloc(_nAlloc, int);
      _globals.gdelayState = R_Calloc(_nAlloc, int);
      int _col = 0;
      for (int _s = 0; _s < _nState; _s++) {
        if (_stateProp[_s] & rxDelayStateProp) {
          _globals.gdelayCol[_s] = _col;
          _globals.gdelayState[_col] = _s;
          _col++;
        } else {
          _globals.gdelayCol[_s] = -1;
        }
      }
      // Defensive fallback: if hasDelay is set but no state carried the bit
      // (should not happen), record every state -- the pre-compaction behavior.
      if (_col == 0) {
        for (int _s = 0; _s < _nState; _s++) {
          _globals.gdelayCol[_s] = _s;
          _globals.gdelayState[_s] = _s;
        }
        _col = _nState;
      }
      op->nDelayState = _col;
      op->delayState = _globals.gdelayState;
      op->delayCol = _globals.gdelayCol;
    }
    op->cvodeLinSolver        = asInt(rxControl[Rxc_cvodeLinSolver], "cvodeLinSolver");
    op->stiff2                = asInt(rxControl[Rxc_stiff2], "stiff2");
    if (method >= 110 && method <= 114) {
      // a GPU method without a GPU setup for this model (installed by R just
      // before) integrates with its host counterpart: t54 (68), vern76 (28),
      // ros54p (108) and their AutoSwitch composites
      CharacterVector _trans = rxSolveDat->mv[RxMv_trans];
      // the key names the model and the method the setup was built for
      std::string _key = as<std::string>(_trans[RxMvTrans_model_vars]) + ":" + std::to_string(method);
      int _gpuOk = rxGpuSolveClaim(_key.c_str());
      if (!_gpuOk) {
        // set up from C (nlmixr2est): install it now, once (R at setup only)
        Function _inst = getRxFn(".rxGpuSolveInstallC");
        if (as<bool>(_inst(obj, rxControl, params, events))) {
          _gpuOk = rxGpuSolveClaim(_key.c_str());
        }
      }
      if (!_gpuOk) {
        switch (method) {
        case 110: method = 68; break;
        case 111: method = 28; break;
        case 112: method = 108; break;
        case 113: method = 68; op->stiff2 = 108; break;
        default: method = 28; op->stiff2 = 108; break;
        }
        // the host ros54p reads calc_jac(): the model with its Jacobian, as
        // for any implicit solve set up from C
        if ((method == 108 || op->stiff2 == 108) && rxJacSwapModel(object, rxSolveDat)) {
          rxSolveLockObj(object);
          if (!rxDynLoad(object)) {
            rxSolveFree();
            stop(_("cannot load rxode2 dlls for this model"));
          }
          _rxModels[".lastMv"] = rxSolveDat->mv;
          rxAssignPtr(rxSolveDat->mv);
          // the swapped model keeps its own subject-level values
          rx_solve *_rxSw = getRxSolve_();
          _rxSw->nSubjConst = rxSubjConstSetup(_rxSw, rxSolveDat->mv[RxMv_trans],
                                               rxSubjConstFlag(rxSolveDat->mv[RxMv_flags]));
        }
      }
    }
    if (op->stiff2 > 0) {
      /* LSODA (1,2), CVODE (21), DLSODE (106,107) have internal switching and
         cannot be cleanly retried within an interval. */
      if (op->stiff2 == 1 || op->stiff2 == 2 ||
          op->stiff2 == 21 ||
          op->stiff2 == 106 || op->stiff2 == 107) {
        rxSolveFree();
        (Rf_error)("stiff2=%d is not allowed for AutoSwitch; use a single-step "
                   "stiff method (e.g. ros4=13, grk4a=31)", op->stiff2);
      }
      if (method == 1 || method == 2 || method == 21 ||
          method == 106 || method == 107) {
        rxSolveFree();
        (Rf_error)("AutoSwitch (stiff2>0) requires a single-step primary method; "
                   "stiff=%d is not compatible", method);
      }
    }
    op->autoSwitchMaxStiff    = asInt(rxControl[Rxc_autoSwitchMaxStiff], "autoSwitchMaxStiff");
    op->autoSwitchMaxNonstiff = asInt(rxControl[Rxc_autoSwitchMaxNonstiff], "autoSwitchMaxNonstiff");
    op->autoSwitchStiffFirst  = asInt(rxControl[Rxc_autoSwitchStiffFirst], "autoSwitchStiffFirst");
    op->autoSwitchNonstifftol = asDouble(rxControl[Rxc_autoSwitchNonstifftol], "autoSwitchNonstifftol");
    op->autoSwitchStifftol    = asDouble(rxControl[Rxc_autoSwitchStifftol], "autoSwitchStifftol");
    op->autoSwitchDtfac       = asDouble(rxControl[Rxc_autoSwitchDtfac], "autoSwitchDtfac");
    op->autoSwitchSwitchMax   = asInt(rxControl[Rxc_autoSwitchSwitchMax], "autoSwitchSwitchMax");
    if (op->useDense) {
      /* Dense output is only supported for dop853(0), liblsoda(2), dop5(10),
         bs(11), ros4(13), cvode(21). */
      int _primDense = (method == 0 || method == 2 || method == 10 || method == 11 ||
                        method == 13 || method == 21);
      /* For AutoSwitch composites (stiff2>0) the stiff secondary must be dense
         too -- only ros4(13) is -- and the dense segment driver that hands a
         segment from the primary to the secondary exists only for a dop853
         primary, so that is the one dense composite. */
      int _autoActive = (op->stiff2 > 0);
      int _stifDense = !_autoActive || (op->stiff2 == 13 && method == 0);
      if (!_primDense || !_stifDense) {
        op->useDense = 0;
      }
    }
    if (op->useDense && (op->numLin > 0 || op->numLinSens > 0)) {
      Rf_warning("dense output not yet supported for linCmt models; using standard dop853");
      op->useDense = 0;
    }
    // A dense segment integrates across every observation between two key
    // events at once, so an observation is only filled in once the segment has
    // closed.  A model that pushes its own events cannot work that way: the
    // event it decides on at an observation has to be applied before the solver
    // moves past that observation (rxode2#1214).
    // Keyed on the PARSER flag, not op->indOwnAlloc: a caller can ask for
    // indOwnAlloc = TRUE, which would then disable dense output for any model
    // -- including the delay() models whose history needs it.
    //
    // delay() needs that dense output (a non-dense method records no history
    // and silently returns wrong lagged values), so a model asking for both is
    // asking for two incompatible things.  Refuse instead of dropping one of
    // them.  rxSolve() refuses this earlier with a fuller message; this is the
    // backstop for a caller that reaches solver setup another way.
    // tte() models set the evid_() flag but solve delay() in the per-record
    // loop, whose dense steps record the history
    if (op->hasDelay && INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_evid_] &&
        rxTteN() == 0) {
      rxSolveFree();
      (Rf_error)("a model cannot combine delay() with evid_() event pushing: "
                 "delay() requires dense output, which cannot apply an event "
                 "pushed at an observation");
    }
    if (op->useDense && INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_evid_]) {
      // tte() sets the evid_() flag without pushing events; its record loop
      // gives the same solution, so no warning
      if (rxTteN() == 0) {
        Rf_warning("dense output not yet supported for models that push events with evid_(); using standard output");
      }
      op->useDense = 0;
    }
    op->stiff = method;
    // crossTime()/crossValue() run in the record loops' hook, which the
    // adjoint methods do not use (only models with crossings reach this)
    if (rxCrossN() > 0 && (method >= 200 || method == 4)) {
      rxCrossSetN(0);
      (Rf_error)("crossTime()/crossValue() are not supported with the adjoint sensitivity methods");
    }

    if (rxAdjLayoutMethod(method)) {
      // discrete-adjoint explicit-RK methods: rk4s (206), eulers (239),
      // midpoints (240), heuns (241), dop5s (210, adaptive).  Derive the layout
      // by scanning model names.
      // States are [base ODE states..., rx__sens_* output slots...]; lhs carry
      // the F_X (rx__adjFX_i_j__) then F_p (rx__adjFP_i_p__) blocks emitted by
      // .rxAdjointExpand.  HARD GUARD: absent the F_X/F_p lhs, error (no silent
      // bare-primal solve).
      int _lay[RXADJ_LAY_N];
      int _why = 0;
      int _rc;
      if (_rxAdjAllBase) {   // every state a recorded base state, no parameter of its own
        int _nBase, _nSens, _nLin;
        rxAdjCountStates(rxSolveDat->mv, _nBase, _nSens, _nLin);
        const int _n = _nBase + _nSens;
        int _l[RXADJ_LAY_N] = {1, _n, 0, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, _n, method, -1};
        if (method != 202) {   // (a one-step method: the blocks of the Jacobian companion, F_X, F_p and dJ/dy)
          const int _o = Rf_length(VECTOR_ELT(rxSolveDat->mv, RxMv_lhs));   // (behind the model's own lhs)
          _l[0] = 2; _l[3] = _o; _l[4] = _l[7] = _o + _n * _n;
        }
        std::copy(_l, _l + RXADJ_LAY_N, _lay);
        _rc = 0;
      } else _rc = rxode2AdjLayout0(rxSolveDat->mv, method, _lay, &_why);
      _rc = rxAdjSecondaryRefuse(rxSolveDat->mv, op->stiff2, _rc, &_why);
      // an expansion without output slots (.rxAdjointExpand(slots = FALSE)) is reversed
      // only by a seeded engine; a method without one solves it forward only, as a plain
      // model, and so refuses it as it refuses a plain model
      if (_rc == 0 && !_rxAdjAllBase && !rxAdjHasSlots(rxSolveDat->mv) && !rxAdjEngineSlotless(method)) {
        _rc = rxAdjNoExpansion(method, 0, _lay[1], &_why);
      }
      if (_rc == 2) {
        // 1: no ODE state; 2: sensitivity states without the Jacobian lhs;
        // 3: a model the method cannot solve without the expansion
        Function _msgFn = getRxFn(".rxAdjointRefuseMsg");
        std::string _msg = as<std::string>(_msgFn(method, _why));
        rxSolveFree();
        Rcpp::stop(_msg);
      }
      // _rc == 1: plain model, forward-only (op->adjoint stays 0)
      if (_rc == 0) rxode2AdjLayoutSwap(op, _lay);
    }

    rxSolveDat->throttle = false;
    if (!solveMethodThreadSafe(op)) { // dop853 and liblsoda should be thread safe
      op->cores = 1;//getRxThreads(1, false);
    } else {
      op->cores = asInt(rxControl[Rxc_cores], "cores");
      int thread = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_thread];
      // linCmtB is thread safe on the AD Jacobian paths: each thread evaluates
      // its own subject on its own __linCmtB[rx_get_thread()] slot, forward
      // mode with stack-local fvar and reverse mode on STAN_THREADS' per-thread
      // tape.  linCmtSensAdThreadSafe() (linCmtSensType.h) is the shared
      // classifier -- only the finite-difference paths (first-subject
      // scaling/step setup) keep the single-core guard.
      int linCmtBThreadSafe = linCmtSensAdThreadSafe(rx->sensType);
      if (op->cores == 0) {
        switch (thread) {
        case threadSafeRepNumThread:
          // Every par_* solver seeds its RNG per-subject as
          // seed0 + rx->ordId[solveid] - 1 immediately before solving that
          // subject (see par_solve.cpp), so the result is already a pure
          // function of solveid and does not depend on which thread picks up
          // which subject or on scheduling order.  There is therefore nothing
          // to gain by silently swapping the user's requested solver for
          // liblsodaR here -- doing so previously changed the solver a user
          // explicitly named without any message (issue #1240).
          rxSolveDat->throttle = false;
          break;
        case threadSafe:
          op->cores = getRxThreads(INT_MAX, false);
          rxSolveDat->throttle = true;
          break;
        case notThreadSafe:
          // Not thread safe.
          warning(_("not thread safe method, using 1 core"));
          op->cores = 1;
          rxSolveDat->throttle = false;
          break;
        case notThreadLinCmtB:
          if (linCmtBThreadSafe) {
            op->cores = getRxThreads(INT_MAX, false);
            rxSolveDat->throttle = true;
          } else {
            op->cores = 1;
            rxSolveDat->throttle = false;
          }
          break;
        }
      } else {
        switch (thread) {
        case threadSafeRepNumThread:
          // See the op->cores == 0 arm above: the RNG stream is already
          // reproducible per solveid, so no solver swap is needed here either.
          break;
        case threadSafe:
          // Thread safe, and reproducible
          rxSolveDat->throttle = true;
          break;
        case notThreadSafe:
          // Not thread safe.
          warning(_("not thread safe method, using 1 core"));
          op->cores = 1;
          rxSolveDat->throttle = false;
          break;
        case notThreadLinCmtB:
          if (linCmtBThreadSafe) {
            // Thread safe (forward-mode AD); keep the user-requested core count.
            rxSolveDat->throttle = true;
          } else {
            op->cores = 1;
            rxSolveDat->throttle = false;
          }
          break;
        }
      }
    }
    if (op->cores == 0) {
      op->cores = 1;
    }
    if (op->cores != 1 && op->naTimeInput == rxode2naTimeInputError) {
      warning(_("since throwing warning with NA time, change to single threaded"));
      op->cores = 1;
    }
    if (op->stiff >= 110 && op->stiff <= 114) {
      // single threaded (NA times, ...) stays so for the subjects' host work
      if (op->cores <= 1) rxGpuSolveOneThread();
      // each subject in flight owns a per-thread slot (src/gpu_solve.cpp)
      if (rxGpuSolveSlots() > op->cores) op->cores = rxGpuSolveSlots();
      // a reusable workspace per thread slot for ind_solve() and steady state
      rxGpuSolveWorkers(op->cores);
    }
    seedEng((int)(op->cores));
    _p_ensureLinCmtA((int)op->cores);
    _p_ensureLinCmtB((int)op->cores);
    ensureLsodaCtxPool((int)op->cores);
    ensureIndLinExpCache((int)op->cores);
    ensureExtraDosing((int)op->cores);

    CharacterVector _mvState = rxSolveDat->mv[RxMv_state];
    int _bneq = (int)_mvState.size();
    int _lrw2, _liw2;
    if (op->stiff == 107) {
      /* bdf: DVODE BDF (MF=22): 22+9N+2N^2 doubles, 30+N ints */
      _lrw2 = 22 + 9 * _bneq + 2 * _bneq * _bneq;
      _liw2 = 30 + _bneq;
    } else if (op->stiff == 106) {
      /* lsode: DVODE Adams (MF=10): LSODA sizing for doubles, 30+N ints */
      _lrw2 = 22 + _bneq * std::max(16, _bneq + 9);
      _liw2 = 30 + _bneq;
    } else {
      _lrw2 = 22 + _bneq * std::max(16, _bneq + 9);
      _liw2 = 20 + _bneq;
    }
    ensureRworkPool((int)op->cores, _lrw2, _liw2);

    // Now set up events and parameters
    RObject par0 = params;
    RObject ev0  = events;
    RObject ev1;
    rxSolveDat->swappedEvents = false;
    rxSolveDat->nsvar = 0;
    rxSolveDat->labelID=false;
    rxSolveDat->swappedEvents=swappedEvents;
    ev1 = trueEvents;
    rxSolveDat->par1 = trueParams;
    if (rxIsNull(rxSolveDat->par1)){
      rxSolveDat->par1=rxInits(obj);
      rxSolveDat->fromIni=true;
    }
#ifdef rxSolveT
    RSprintf("Time5: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    // Update event table with observations if they are missing
    {
      rxEtTransStrCmpParamsGuard strCmpParams(rxSolveDat->par1);
      rxSolve_ev1Update(dataModel, rxControl, specParams, extraArgs, params,
                        ev1, inits, rxSolveDat);
    }

#ifdef rxSolveT
    RSprintf("Time6: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    // Now get the parameters (and covariates)
    //
    // Unspecified parameters can be found in the modVars["ini"]
    rxSolveDat->mvIni = rxSolveDat->mv[RxMv_ini];
    // The event table can contain covariate information, if it is acutally a data frame or matrix.
    Nullable<CharacterVector> covnames0, simnames0;
    CharacterVector covnames, simnames;
    rxSolveDat->eGparPos = IntegerVector(rx->npars);
    CharacterVector state = rxSolveDat->mv[RxMv_state];
    CharacterVector lhs = rxSolveDat->mv[RxMv_lhs];
    op->neq = state.size();
    rxSolveDiagSetup(state);
    int numLinSens, numLin, depotLin;
    getLinInfo(rxSolveDat->mv, numLinSens, numLin, depotLin);
    op->numLinSens = numLinSens;
    op->numLin = numLin;
    op->depotLin = depotLin;
    // the carry states, last in the model; a flag absent from model
    // variables parsed by an older version means none
    op->numLinCarry = (Rf_length(rxSolveDat->mv[RxMv_flags]) > RxMvFlag_linCmtCarry) ?
      INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_linCmtCarry] : 0;
    op->linOffset = op->neq - numLin - numLinSens - op->numLinCarry;
    if (rxCrossN() > 0 && op->linOffset <= 0) {
      // crossings are located in the ODE record loops, which a model without
      // ODEs (or only linCmt()) does not use
      rxCrossSetN(0);
      rxSolveFree();
      stop(_("crossTime()/crossValue() need a model with at least one ODE ('d/dt()')"));
    }
    op->linCmtLagMask = rxLinCmtLagMask(rxSolveDat->mv, op->linOffset, numLin);
    op->linCmtOriginMask = rxLinCmtOriginMask(rxSolveDat->mv, op->linOffset, numLin);
    rxLoadAlagCmt(rxSolveDat->mv, op->neq, asBool(rxControl[Rxc_ssAtDoseTime], "ssAtDoseTime"));
    op->nLlik = INTEGER(rxSolveDat->mv[RxMv_flags])[RxMvFlag_nLlik];
    if (!Rf_isNull(rxControl[Rxc_nLlikAlloc])) {
      op->nLlik = max2(asInt(rxControl[Rxc_nLlikAlloc],"control$nLlikAlloc"), op->nLlik);
    }
    op->badSolve = 0;
    nPastEvid_global = 0;
    op->naTime = 0;
    op->abort = 0;
    op->ATOL = atolNV[0];          //absolute error
    op->RTOL = rtolNV[0];          //relative error

    op->minSS = asInt(rxControl[Rxc_minSS], "minSS");
    op->maxSS = asInt(rxControl[Rxc_maxSS], "maxSS");
    op->infSSstep = asDouble(rxControl[Rxc_infSSstep], "infSSstep");
    if (op->infSSstep <= 0) {
      rxSolveFree();
      stop(_("'infSSstep' needs to be positive"));
    }
    op->indLinPhiTol=asDouble(rxControl[Rxc_indLinPhiTol], "indLinPhiTol");
    op->indLinMatExpType=asInt(rxControl[Rxc_indLinMatExpType], "indLinMatExpType");
    op->indLinPhiM = asInt(rxControl[Rxc_indLinPhiM],"indLinPhiM");
    op->indLinMatExpOrder=asInt(rxControl[Rxc_indLinMatExpOrder], "indLinMatExpOrder");
    op->indLinStepSearch=asInt(rxControl[Rxc_indLinStepSearch], "indLinStepSearch");
    op->indLinMaxIter=asInt(rxControl[Rxc_indLinMaxIter], "indLinMaxIter");
    op->indLinRichardson=asInt(rxControl[Rxc_indLinRichardson], "indLinRichardson");
    op->indLinIteration=asInt(rxControl[Rxc_indLinIteration], "indLinIteration");
    op->indLinJac=asInt(rxControl[Rxc_indLinJac], "indLinJac");
    op->indLinForcing=asInt(rxControl[Rxc_indLinForcing], "indLinForcing");
    // The symbolic forcing Jacobian cannot be trusted on a sensitivity model.
    // indLinForcingJacSym() wants calc_jac over the WHOLE system, but
    // rxSensMatExp() emits df()/dy() rows for the physical block only -- it has
    // to, because _esJacColF() (rxode2parseHandleEvid.h) calls calc_jac with a
    // buffer sized by the physical state count.  `calc_jac - A` would therefore
    // hand back -A for every sensitivity row, which newton merely converges
    // slowly through but exprb/exprb32 use directly and get a wrong answer from.
    // Difference the forcing instead; that is right for every row, and only the
    // newton/exprb schemes ever ask for one.
    //
    // An explicit "symbolic" is downgraded too, not just "auto": the same thing
    // indLinUseSymJac() already does when the model carries no df()/dy() at all
    // ("cannot force what is not there").
    //
    // Deliberately blunt.  An ODE model built with calcSens= and then converted
    // by method="indLin"'s auto-conversion has df()/dy() for every compartment,
    // sensitivity ones included, so its symbolic Jacobian would have been fine;
    // it loses nothing but the 2n forcing evaluations, and only under the
    // schemes that ask for a Jacobian at all.  Whether calc_jac spans the system
    // is a property of which generator wrote the model, which is not something
    // modelVars records -- so err toward the source that is right either way.
    if (op->indLinJac != 2 &&
        Rf_length(as<SEXP>(rxSolveDat->mv[RxMv_sens])) > 0) {
      op->indLinJac = 2;
    }
    List indLin = rxSolveDat->mv[RxMv_indLin];
    op->doIndLin=0;
    if (indLin.size() == 4){
      int me = rxIsNull(indLin[1]);
      if (as<bool>(indLin[2])){
        // Inductive linearization
        IntegerVector indLinItems = as<IntegerVector>(indLin[3]);
        op->indLinN = indLinItems.size();
        if (_globals.gindLin != NULL) R_Free(_globals.gindLin);
        _globals.gindLin = R_Calloc(op->indLinN,int);
        op->indLin = _globals.gindLin;
        std::copy(indLinItems.begin(), indLinItems.end(), op->indLin);
        if (me){
          // homogenous ME + IndLin
          op->doIndLin=3;
        } else {
          // inhomogenous ME + IndLin
          op->doIndLin=4;
        }
      } else {
        op->indLinN = 0;
        op->indLin = NULL;
        if (me){
          op->doIndLin=1;
        } else {
          op->doIndLin=2;
        }
      }
    } else if (indLin.size() == 3) {
      // f is NULL
    }
    op->H0 = hini;
    op->HMIN = hmin;
    op->mxstep = maxsteps;
    op->MXORDN = maxordn;
    op->MXORDS = maxords;
    op->lsodaSensBlock = (Rf_length(rxControl) > Rxc_lsodaSensBlock) ? (int)asBool(rxControl[Rxc_lsodaSensBlock], "lsodaSensBlock") : 0;
    op->ssReset = (Rf_length(rxControl) > Rxc_ssReset) ? (int)asBool(rxControl[Rxc_ssReset], "ssReset") : 0;
    // The initial conditions cannot be changed for each individual; If
    // they do they need to be a parameter.
    op->nlhs = lhs.size();
    CharacterVector trans = rxSolveDat->mv[RxMv_trans];
    // Make sure the model variables are assigned...
    // This fixes random issues on windows where the solves are done and the data set cannot be solved.
    getRxModels();
    _rxModels[as<std::string>(trans[RxMvTrans_model_vars])] = rxSolveDat->mv;
    snprintf(op->modNamePtr, 1000, "%s", (as<std::string>(trans[RxMvTrans_model_vars])).c_str());
    // approx fun options
    op->instant_backward = asInt(rxControl[Rxc_naInterpolation], "naInterpolation");
    op->keep_interp = asInt(rxControl[Rxc_keepInterpolation], "keepInterpolation");
    op->is_locf = covs_interpolation;
    if (op->is_locf == 0){//linear
    } else if (op->is_locf == 1){ // locf
    } else if (op->is_locf == 2){ //nocb
    } else if (op->is_locf == 3){ // midpoint
    } else if (op->is_locf == 4){ // spline
    } else if (op->is_locf == 5){ // pchip
    } else {
      rxSolveFree();
      stop(_("unknown covariate interpolation specified"));
    }
    op->extraCmt=as<int>(rxSolveDat->mv[RxMv_extraCmt]);
    op->nDisplayProgress = nDisplayProgress;
    // Covariate options
    // Simulation variabiles
    // int *svar;
    rxSolveDat->usePar1 = false;
    rxSolveDat->addTimeUnits = false;
    if (rxIs(ev1, "rxEtTran")){
      CharacterVector cls = ev1.attr("class");
      // a shallow copy: ev1 can be the caller's own translated table
      List evT = Rf_shallow_duplicate(cls.attr(".rxode2.lst"));
      evT.attr("class") = R_NilValue;
      rxSolveDat->covUnits = evT[RxTrans_covUnits];
      rxSolveDat->maxItemsPerId = evT[RxTrans_maxItemsPerId];
    }
    rxSolve_parOneRowIdCheck(rxSolveDat);
    rxSolve_parIdOrderCheck(rxSolveDat);
    rxSolveDat->par1ini = rxSolveDat->par1;
    // This will update par1 with simulated values
#ifdef rxSolveT
    RSprintf("Time7: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    if (!didNesting) {
      rxSolve_simulate(dataModel, rxControl, specParams, extraArgs,
                       params, ev1, inits, rxSolveDat);
      // RSprintf("\nold method:\n");
    } else {
      rxSolveDat->warnIdSort = false;
      rxSolveDat->par1 =  as<RObject>(_rxModels[".nestPars"]);
      rxSolveDat->usePar1=true;
      // RSprintf("\nnesting:\n");
    }
    // .sigma could be reassigned in an update, so check outside simulation function.
    if (_rxModels.exists(".sigma")){
      if (Rf_isMatrix(_rxModels[".sigma"]) && Rf_length(_rxModels[".sigma"]) > 0) {
        rxSolveDat->sigmaN=  as<CharacterVector>((as<List>((as<NumericMatrix>(_rxModels[".sigma"])).attr("dimnames")))[1]);
      } else {
        _rxModels.remove(".sigma");
      }
    } else if (Rf_isMatrix(rxControl[Rxc_sigma]) && Rf_length(rxControl[Rxc_sigma]) > 0) {
      rxSolveDat->sigmaN= as<CharacterVector>((as<List>((as<NumericMatrix>(rxControl[Rxc_sigma])).attr("dimnames")))[1]);
      _rxModels[".sigma"] = rxControl[Rxc_sigma];
    }
    if (_rxModels.exists(".omega")){
      if (Rf_isMatrix(_rxModels[".omega"]) && Rf_length(_rxModels[".omega"]) > 0) {
        rxSolveDat->omegaN= as<CharacterVector>((as<List>((as<NumericMatrix>(_rxModels[".omega"])).attr("dimnames")))[1]);
      } else {
        _rxModels.remove(".omega");
      }
    } else if (_rxModels.exists(".omegaN")) {
      rxSolveDat->omegaN = as<CharacterVector>(_rxModels[".omegaN"]);
    } else if (Rf_isMatrix(rxControl[Rxc_omega]) && Rf_length(rxControl[Rxc_omega]) > 0) {
      _rxModels[".omega"] = rxControl[Rxc_omega];
      rxSolveDat->omegaN= as<CharacterVector>((as<List>((as<NumericMatrix>(rxControl[Rxc_omega])).attr("dimnames")))[1]);
    }
    if (!didNesting && rxIsNull(rxControl[Rxc_omega])) {
      rxSolveOomOmega(getRxSolve_(), rxSolveDat);
    }
#ifdef rxSolveT
    RSprintf("Time8: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    // This will setup the parameters
    rxSolve_parSetup(object, rxControl, specParams, extraArgs,
                     pars, ev1, inits, rxSolveDat);
#ifdef rxSolveT
    RSprintf("Time9: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT
    // 1 simulation per parameter specification; event data sizes the subject
    // array itself in rxSolve_datSetupHmax(), so zeroing it here too is wasted
    if (!rxIs(ev1, "event.data.frame") && !rxIs(ev1, "event.matrix")) {
      rxOptionsIniEnsure(rxSolveDat->nPopPar, op->cores);
    }

    // Setup some data-based parameters like hmax
    rxSolve_datSetupHmax(object, rxControl, specParams, extraArgs,
                         pars, ev1, inits, rxSolveDat);

#ifdef rxSolveT
    RSprintf("Time10: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT

    // Make sure the user input all the parameters.
    rxSolve_parOrder(object, rxControl, specParams, extraArgs,
                     pars, ev1, inits, rxSolveDat);

#ifdef rxSolveT
    RSprintf("Time11: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT

    rx->svar = _globals.gsvar;
    rx->ovar = _globals.govar;
    op->nsvar = rxSolveDat->nsvar;
    if (op->nsvar == 0){
      getRxModels();
      if(_rxModels.exists(".sigma")){
        _rxModels.remove(".sigma");
      }
    }
    // Now setup the rest of the rx_solve object
    if (rxSolveDat->nPopPar != 1 && rxSolveDat->nPopPar % rx->nsub != 0){
      rxSolveFree();
      stop(_("number of parameters (%d) solved by rxode2 for multi-subject data needs to be a multiple of the number of subjects (%u)"),rxSolveDat->nPopPar, rx->nsub);
    }
#ifdef rxSolveT
    RSprintf("Time12: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    if (rxSolveDat->nPopPar % rx->nsub == 0) rx->nsim = rxSolveDat->nPopPar / rx->nsub;
    else rx->nsim=1;
    {
      uint64_t nSizeLong = (uint64_t)rx->nsim * (uint64_t)rx->nsub;
      if (nSizeLong > (uint64_t)INT_MAX) {
        rxSolveFree();
        stop(_("the combination of subjects (%u) and simulations (%u) is too large for rxSolve to handle"),
             (unsigned int)rx->nsub, (unsigned int)rx->nsim);
      }
      rxSolveDat->nSize = (uint32_t)nSizeLong;
    }
    // crossTime()/crossValue() state of every subject and simulation
    rxCrossAlloc((int)rxSolveDat->nSize);
    if (rx->input_mixnum && rx->nsim > 1) {
      rxSolveFree();
      stop(_("with mixnum or mixunif specified, cannot simulate %u simulations"),
           rx->nsim);
    }
    IntegerVector linCmtI = rxSolveDat->mv[RxMv_flags];

    // Compute inits and scale first so their actual sizes feed into the layout.
#ifdef rxSolveT
    RSprintf("Time12a: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    rxSolveDat->initsC = rxInits(object, inits, state, 0.0);
#ifdef rxSolveT
    RSprintf("Time12b: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    // The initial conditions cannot be changed for each individual; If
    // they do they need to be a parameter.
    NumericVector scaleC = rxSetupScale(object, scale, extraArgs);

    // Fill layout using the single formula source (inst/include/rxMemoryCalc.h).
    // All element counts and the two calloc totals (gsolve_total, gon_total)
    // are computed here; nothing is duplicated below.
    rx_mem_layout _mem;
    rxFillMemLayout(
      op->neq,
      (int)state.size(),                      /* state_size: exact, not neq proxy */
      (int)lhs.size(),                         /* nlhs */
      (int)rx->nsim,
      op->cores,
      rx->nMtime,
      op->extraCmt,
      rx->linB,
      op->nLlik,
      rx->nIndSim,
      (int)rx->nsub,
      (int64_t)rx->nall,
      rx->maxAllTimes,
      op->numLinSens,
      op->numLin,
      (int64_t)rxSolveDat->initsC.size(),     /* n4_actual */
      (int64_t)scaleC.size(),                 /* n6_actual */
      &_mem);
    rxMemLayoutSubjConst(&_mem, rx->nSubjConst, op->cores, rx->npars);

    // Guard 1: fast hard limit -- n0 > INT_MAX means gsolve alone exceeds ~16 GB.
    // Portable, zero-cost backstop that catches the dominant overflow path.
    if (_mem.n0 > (int64_t)INT_MAX) {
      rxSolveFree();
      stop(_("the solver buffer (%lld elements, %.1f GB) is too large for rxSolve to handle; "
             "reduce the number of timepoints or simulations; "
             "use rxSolve(..., file = 'prefix') to solve in chunks"),
           (long long)_mem.n0, (double)_mem.n0 * sizeof(double) / 1e9);
    }
    // Guard 2: platform-specific available-memory check (advisory; see rxMemAvail.h).
    // Returns UINT64_MAX on unsupported platforms, skipping the check.
    // the adjoint backward-work arena, one slice per thread, after the rest
    // (empty unless op->adjoint set adjNbase/adjNp above)
    const int64_t _adjPer = rxAdjWorkPerThread(op->neq, op->adjNbase, op->adjNp, rx->maxAllTimes);
    const int64_t _adjN = _adjPer * op->cores;
    {
      uint64_t _needed = (uint64_t)(_mem.gsolve_total + _adjN) * sizeof(double);
      uint64_t _avail  = rxAvailableMemoryBytes();
      if (_avail != UINT64_MAX && _needed > _avail) {
        rxSolveFree();
        stop(_("the solver requires %.1f GB but only %.1f GB appears available; "
               "reduce the number of timepoints or simulations; "
               "use rxSolve(..., file = 'prefix') to solve in chunks"),
             (double)_needed / 1e9, (double)_avail / 1e9);
      }
    }
    if (_globals.gsolve != NULL) free(_globals.gsolve);
    _globals.gsolve = (double*)calloc(_mem.gsolve_total + _adjN, sizeof(double));
    _globals.gSubjConst = rxSubjConstCarve(&_mem, rx->nSubjConst, op->cores);
#ifdef rxSolveT
    RSprintf("Time12c (double alloc): %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    if (_globals.gsolve == NULL) {
      rxSolveFree();
      stop(_("could not allocate enough memory for solving (%.1f GB requested)"),
           (double)(_mem.gsolve_total + _adjN) * sizeof(double) / 1e9);
    }
    rxAdjWorkSet(_globals.gsolve + _mem.gsolve_total, _adjPer, op->cores);
    // Pointer layout within gsolve -- field names match rx_mem_layout members.
    _globals.gLin        = _globals.gsolve     + _mem.n0;
    _globals.gLlikSave   = _globals.gLin        + _mem.nlin;
    _globals.gSolveSave  = _globals.gLlikSave   + _mem.nllik_c;
    _globals.gSolveLast  = _globals.gSolveSave  + _mem.nsave;
    _globals.gSolveLast2 = _globals.gSolveLast  + _mem.nsave;
    _globals.gEsPendingJump = _globals.gSolveLast2 + _mem.nsave;
    _globals.gmtime      = _globals.gEsPendingJump + _mem.nsave;
    // gInfusionRate is now allocated per-thread independently (see below)
    _globals.ginits      = _globals.gmtime      + _mem.n2;
    std::copy(rxSolveDat->initsC.begin(), rxSolveDat->initsC.end(), &_globals.ginits[0]);
    op->inits = &_globals.ginits[0];
    _globals.glhs        = _globals.ginits      + _mem.n4;
    _globals.gscale      = _globals.glhs        + _mem.n5_c;
    std::copy(scaleC.begin(), scaleC.end(), &_globals.gscale[0]);
    op->scale = &_globals.gscale[0];
    _globals.gatol2      = _globals.gscale      + _mem.n6;
    _globals.grtol2      = _globals.gatol2      + op->neq;
    _globals.gssRtol     = _globals.grtol2      + op->neq;
    _globals.gssAtol     = _globals.gssRtol     + op->neq;
    // All NA_REAL fill are below; one statement to initialize them all
    rx->ypNA             = _globals.gssAtol     + op->neq;
    _globals.gTlastS     = rx->ypNA             + op->neq;
    _globals.gTfirstS    = _globals.gTlastS     + _mem.n3a_c;
    _globals.gCurDoseS   = _globals.gTfirstS    + _mem.n3a_c;
    _globals.gIndSim     = _globals.gCurDoseS   + _mem.n3a_c;
    _globals.gLinSave    = _globals.gIndSim     + _mem.n7;
    _globals.gLinDummy   = _globals.gLinSave    + _mem.n9;
    _globals.timeThread  = _globals.gLinDummy   + _mem.n10;
    _globals.gatol2Thread  = _globals.timeThread  + _mem.n8;
    _globals.grtol2Thread  = _globals.gatol2Thread  + op->neq * op->cores;
    _globals.gssAtolThread = _globals.grtol2Thread  + op->neq * op->cores;
    _globals.gssRtolThread = _globals.gssAtolThread + op->neq * op->cores;
    _globals.gmtime0       = _globals.gssRtolThread + op->neq * op->cores;

    // Allocate gInfusionRate per-thread independently so each thread's buffer
    // can be realloc'd without disturbing others
    {
      int _ncmt = op->neq + op->extraCmt;
      if (_globals.gInfusionRate != NULL) {
        for (int _t = 0; _t < _globals.nInfusionRateThreads; _t++) {
          if (_globals.gInfusionRate[_t] != NULL) free(_globals.gInfusionRate[_t]);
        }
        free(_globals.gInfusionRate);
        free(_globals.gInfusionRateN);
      }
      _globals.gInfusionRate  = (double**)calloc(op->cores, sizeof(double*));
      _globals.gInfusionRateN = (int*)calloc(op->cores, sizeof(int));
      _globals.nInfusionRateThreads = op->cores;
      if (_globals.gInfusionRate == NULL || _globals.gInfusionRateN == NULL) {
        rxSolveFree();
        stop(_("could not allocate per-thread InfusionRate memory"));
      }
      for (int _t = 0; _t < op->cores; _t++) {
        if (_ncmt > 0) {
          _globals.gInfusionRate[_t]  = (double*)calloc(_ncmt, sizeof(double));
          if (_globals.gInfusionRate[_t] == NULL) {
            rxSolveFree();
            stop(_("could not allocate per-thread InfusionRate memory for thread %d"), _t);
          }
        }
        _globals.gInfusionRateN[_t] = _ncmt;
      }
    }

    std::fill_n(rx->ypNA, op->neq, NA_REAL);

    std::fill_n(&_globals.gatol2[0],op->neq, atolNV[0]);
    std::fill_n(&_globals.grtol2[0],op->neq, rtolNV[0]);
    std::copy(atolNV.begin(), atolNV.begin() + min2(op->neq, atolNV.size()), &_globals.gatol2[0]);
    std::copy(rtolNV.begin(), rtolNV.begin() + min2(op->neq, rtolNV.size()), &_globals.grtol2[0]);

    std::fill_n(&_globals.gssAtol[0],op->neq, atolNVss[0]);
    std::fill_n(&_globals.gssRtol[0],op->neq, rtolNVss[0]);
    std::copy(atolNVss.begin(), atolNVss.begin() + min2(op->neq, atolNVss.size()), &_globals.gssAtol[0]);
    std::copy(rtolNVss.begin(), rtolNVss.begin() + min2(op->neq, rtolNVss.size()), &_globals.gssRtol[0]);
    op->atol2 = &_globals.gatol2[0];
    op->rtol2 = &_globals.grtol2[0];
    op->ssAtol = _globals.gssAtol;
    op->ssRtol = _globals.gssRtol;
    rxTteSsAtol(_globals.gssAtol, op->neq);
    {
      std::string _ssCmtErr = rxSsHoldSetup(rxControl, rxSolveDat->mv, op);
      if (!_ssCmtErr.empty()) {
        rxSolveFree();
        stop(_ssCmtErr.c_str());
      }
    }
    rxSsHoldAtol(_globals.gssAtol, op->neq);
    rxTteDataNewSolve();

    // Initialize per-thread tolerance arrays from the global baseline values.
    for (int _core = 0; _core < op->cores; _core++) {
      std::copy(&_globals.gatol2[0],  &_globals.gatol2[0]  + op->neq,
                _globals.gatol2Thread  + _core * op->neq);
      std::copy(&_globals.grtol2[0],  &_globals.grtol2[0]  + op->neq,
                _globals.grtol2Thread  + _core * op->neq);
      std::copy(&_globals.gssAtol[0], &_globals.gssAtol[0] + op->neq,
                _globals.gssAtolThread + _core * op->neq);
      std::copy(&_globals.gssRtol[0], &_globals.gssRtol[0] + op->neq,
                _globals.gssRtolThread + _core * op->neq);
    }
    // Not needed since we use Calloc.
    // std::fill_n(&_globals.gsolve[0], rx->nall*state.size()*rx->nsim, 0.0);
#ifdef rxSolveT
    RSprintf("Time12d (fill in!): %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    if (_globals.gon != NULL) free(_globals.gon);
    _globals.gon = (int*)calloc(_mem.gon_total, sizeof(int));
#ifdef rxSolveT
    RSprintf("Time12e (int alloc): %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    if (_globals.gon == NULL) {
      rxSolveFree();
      stop(_("could not allocate enough memory for solving (gon)"));
    }
    // the subject-level int headers and parameter kinds: the end of gon, the
    // headers zero from the calloc
    int *_scHead = (_mem.n12i > 0) ? _globals.gon + (_mem.gon_total - _mem.n12i) : NULL;
    rxSubjConstParKinds(rx, op, _scHead);
    _globals.gSubjConstI = (rx->nSubjConst > 0) ? _scHead : NULL;
    _globals.gBadDose    = _globals.gon          + _mem.n3a_c;
    // one cache line of counters per subject (rxMemoryCalc.h), so threads do
    // not share a line through their subjects' dadt counters
    int *_ctr = rxCtrBase(_globals.gBadDose + _mem.n3);
    _globals.grc          = _ctr + RX_CTR_RC;
    _globals.slvr_counter = _ctr + RX_CTR_SLVR;
    _globals.dadt_counter = _ctr + RX_CTR_DADT;
    _globals.jac_counter  = _ctr + RX_CTR_JAC;
    _globals.gix          = _globals.gBadDose + _mem.n3 + RX_CTR_TOTAL(rxSolveDat->nSize);

#ifdef rxSolveT
    RSprintf("Time13: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    rxSolve_normalizeParms(object, rxControl, specParams, extraArgs,
                           pars, ev1, inits, rxSolveDat);
    sortIds(rx, 1);
    rxStampData();
    // write pre-integration state if serializeFile is set

    RObject _sf = rxControl[Rxc_serializeFile];
    if (!rxIsNull(_sf) && Rf_isString(_sf) && LENGTH(_sf) == 1) {
      if (STRING_ELT(_sf, 0) != NA_STRING) {
        RObject _pathSexp(Rf_ScalarString(STRING_ELT(_sf, 0)));
        RObject cState(rxSaveState_());
        Function saveFn = getRxFn(".rxSaveStateBundle");
          saveFn(_pathSexp, cState, object, rxSolveDatState(rxSolveDat),
                 params, events, inits);
      }
    }

    // also for a setup-only solve, whose par_solve() a caller runs later
    rxSolveCheckSimIndex(rxSolveDat, getRxSolve_(), rxControl);
    if (setupOnly){
      return as<SEXP>(LogicalVector::create(true));
    }
#ifdef rxSolveT
    RSprintf("Time14: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif// rxSolveT

    // rxSolve_finalize() returns a bare SEXP; keep it protected until return.
    rxProtect rx_protect;
    SEXP ret = rx_protect.protect(rxSolve_finalize(object, rxControl, specParams, extraArgs,
                                                   params, events, inits, rxSolveDat));
#ifdef rxSolveT
    RSprintf("Time15: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
    _lastT0 = clock();
#endif // rxSolveT
    return ret;
  }
  return R_NilValue;
}


RObject rxSolveGet_rxSolve(RObject &obj, std::string &sarg, LogicalVector &exact,
                           List &lst) {
  int i, j, n;
  rxCurObj = obj;
  CharacterVector cls = lst.attr("class");
  Environment e = as<Environment>(cls.attr(".rxode2.env"));
  if (sarg == "env"){
    return as<RObject>(e);
  }
  if (sarg == "model"){
    List mv = rxModelVars(obj);
    CharacterVector mods = mv[RxMv_model];
    CharacterVector retS = as<std::string>(mods["normModel"]);
    retS.attr("class") = "rxModelText";
    return(retS);
  }
  if (sarg == "counts") {
    rxSolveEnsureCounts(e);
  } else if (sarg == ".params.dat" || sarg == ".params.single") {
    rxSolveEnsureParams(e);
  } else if (rxSolveIsEtName(sarg)) {
    getEtRxsolve(e);
  }
  if (e.exists(sarg)){
    return e[sarg];
  }
  if (sarg == "params" || sarg == "par" || sarg == "pars" || sarg == "param"){
    rxSolveEnsureParams(e);
    List ret = clone(as<List>(e[".params.dat"]));
    return ret;
  } else if (sarg == "inits" || sarg == "init"){
    NumericVector ret = clone(as<NumericVector>(e[".init.dat"]));
    return ret;
  } else if (sarg == "t"){
    return lst["time"];
  } else if ((sarg == "theta.mat" || sarg == "thetaMat") && e.exists(".theta")){
    return e[".theta"];
  } else if ((sarg == "sigma.list" || sarg == "sigmaList") && e.exists(".sigmaL")){
    return e[".sigmaL"];
  } else if ((sarg == "omega.list" || sarg == "omegaList") && e.exists(".omegaL")){
    return e[".omegaL"];
  } else if (sarg == "tolFactor") {
    if (e.exists(".tolFactor")) return e[".tolFactor"];
    return R_NilValue;
  } else if ((sarg == "theta.list" || sarg == "thetaList")) {
    return e[".thetaL"];
  }
  // Now parameters
  rxSolveEnsureParams(e);
  List pars = clone(List(e[".params.dat"]));
  CharacterVector nmp = pars.names();
  n = pars.size();
  for (i = n; i--;){
    if (nmp[i] == sarg){
      return pars[sarg];
    }
  }
  // // Now inis.
  // Function sub("sub", R_BaseNamespace);
  NumericVector ini = clone(NumericVector(e[".init.dat"]));
  CharacterVector nmi = ini.names();
  n = ini.size();
  std::string cur;
  NumericVector retN(1);
  for (i = n; i--; ){
    cur = as<std::string>(nmi[i]) + "0";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
    cur = as<std::string>(nmi[i]) + "_0";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
    cur = as<std::string>(nmi[i]) + ".0";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
    cur = as<std::string>(nmi[i]) + "[0]";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
    cur = as<std::string>(nmi[i]) + "(0)";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
    cur = as<std::string>(nmi[i]) + "{0}";
    if (cur == sarg){
      retN = ini[i];
      return as<RObject>(retN);
    }
  }
  List mv = rxModelVars(obj);
  if (sarg == "rx" || sarg == "rxode2" || sarg == "rxode2"){
    CharacterVector trans = mv[RxMv_trans];
    getRxModels();
    std::string pre = as<std::string>(trans[RxMvTrans_prefix]);
    if (_rxModels.exists(pre)){
      return as<RObject>(_rxModels[pre]);
    }
  }
  CharacterVector normState = mv[RxMv_normal_state];
  CharacterVector parsC = mv[RxMv_params];
  CharacterVector lhsC = mv[RxMv_lhs];
  for (i = normState.size(); i--;){
    for (j = parsC.size(); j--; ){
      std::string test = "_sens_" + as<std::string>(normState[i]) + "_" + as<std::string>(parsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(parsC[j]) + "__";
        return lst[test];
      }
      test = as<std::string>(normState[i]) + "_" + as<std::string>(parsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(parsC[j]) + "__";
        return lst[test];
      }
      test = as<std::string>(normState[i]) + "." + as<std::string>(parsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(parsC[j]) + "__";
        return lst[test];
      }
    }
    for (j = lhsC.size(); j--;){
      std::string test = "_sens_" + as<std::string>(normState[i]) + "_" + as<std::string>(lhsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(lhsC[j]) + "__";
        return lst[test];
      }
      test = as<std::string>(normState[i]) + "_" + as<std::string>(lhsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(lhsC[j]) + "__";
        return lst[test];
      }
      test = as<std::string>(normState[i]) + "." + as<std::string>(lhsC[j]);
      if (test == sarg){
        test = "rx__sens_" + as<std::string>(normState[i]) + "_BY_" + as<std::string>(lhsC[j]) + "__";
        return lst[test];
      }
    }
  }
  return R_NilValue;
}

//[[Rcpp::export]]
CharacterVector rxSolveDollarNames(RObject obj){
  CharacterVector names1 = obj.attr("names");
  List lst = as<List>(obj);
  CharacterVector cls = lst.attr("class");
  Environment e = as<Environment>(cls.attr(".rxode2.env"));
  rxSolveEnsureParams(e);
  // $counts and the eventTable-style methods are listed before they are built
  std::vector<std::string> lazyNames;
  if (!e.exists("counts")) lazyNames.push_back("counts");
  for (int i = 0; etCacheNames[i] != nullptr; i++) {
    if (etCacheNames[i][0] != '.' && !e.exists(etCacheNames[i])) {
      lazyNames.push_back(etCacheNames[i]);
    }
  }
  int nExtra = 7 + (int)lazyNames.size();
  if (e.exists(".theta")) nExtra++;
  if (e.exists(".sigmaL")) nExtra++;
  if (e.exists(".thetaL")) nExtra++;
  if (e.exists(".omegaL")) nExtra++;

  List pars = List(e[".params.dat"]);
  CharacterVector pn = pars.attr("names");

  NumericVector ini = NumericVector(e[".init.dat"]);
  CharacterVector nmi = ini.names();

  Function ls2("ls", R_BaseNamespace);

  CharacterVector envl = ls2(_["envir"]=e,
                             _["all.names"]=false,
                             _["sorted"]=false);


  CharacterVector ret(nExtra + names1.size() +
                      pn.size() + nmi.size() + envl.size());

  int j = 0;
  for (unsigned int i = names1.size(); i--;){
    ret[j++] = names1[i];
  }

  for (unsigned int i = pn.size(); i--;){
    ret[j++] = pn[i];
  }

  for (unsigned int i = nmi.size(); i--;){
    ret[j++] = as<std::string>(nmi[i]) + "0";
  }

  for (unsigned int i = envl.size(); i--;){
    ret[j++] = envl[i];
  }
  for (unsigned int i = 0; i < lazyNames.size(); i++){
    ret[j++] = lazyNames[i];
  }

  ret[j++] = "env";
  ret[j++] = "model";
  ret[j++] = "params";
  ret[j++] = "inits";
  ret[j++] = "t";
  ret[j++] = "rxode2";
  ret[j++] = "tolFactor";
  if (e.exists(".theta")) ret[j++] = "thetaMat";
  if (e.exists(".sigmaL")) ret[j++] = "sigmaList";
  if (e.exists(".thetaL")) ret[j++] = "thetaList";
  if (e.exists(".omegaL")) ret[j++] = "omegaList";
  return ret;
}

//[[Rcpp::export]]
RObject rxSolveGet(RObject obj, RObject arg, LogicalVector exact = true){
  std::string sarg;
  int i, n;
  if (rxIs(obj, "data.frame")) {
    List lst = as<List>(obj);
    if (rxIsChar(arg)){
      sarg = as<std::string>(arg);
      CharacterVector nm = lst.names();
      n = nm.size();
      unsigned int slen = strlen(sarg.c_str());
      int dexact = -1;
      if (exact[0] == TRUE){
        dexact = 1;
      } else if (exact[0] == FALSE){
        dexact = 0;
      }
      unsigned int slen2;
      int possible = -1;
      for (i = 0; i < n; i++) {
        slen2 = strlen((as<std::string>(nm[i])).c_str());
        if (slen <= slen2 &&
            (strncmp((as<std::string>(nm[i])).c_str(), sarg.c_str(), slen)  == 0 ) &&
            (dexact != 1 || (dexact == 1 && slen == slen2))){
          if (slen != slen2){
            possible = i;
          } else {
            return lst[i];
          }
        }
      }
      if (possible != -1) {
        if (dexact == -1) {
          warning(_("partial match of '%s' to '%s'"),sarg.c_str(),
                  (as<std::string>(nm[possible])).c_str());
        }
        return lst[possible];
      }
      if (rxIs(obj, "rxSolve")) {
        RObject ret0 = rxSolveGet_rxSolve(obj, sarg, exact, lst);
        if (!rxIsNull(ret0)) {
          return ret0;
        }
      }
    } else {
      if (rxIsNumInt(arg)) {
        int iarg = as<int>(arg);
        if (iarg <= lst.size()){
          return lst[iarg-1];
        }
      }
    }
  }
  return R_NilValue;
}

//[[Rcpp::export]]
RObject rxSolveUpdate(RObject obj,
                      RObject arg = R_NilValue,
                      RObject value = R_NilValue){
  if (rxIs(obj,"rxSolve")) {
    rxCurObj = obj;
    if (rxIsChar(arg)) {
      CharacterVector what = CharacterVector(arg);
      CharacterVector classattr = obj.attr("class");
      Environment e = as<Environment>(classattr.attr(".rxode2.env"));
      List rxControl = e[".args"];
      // updateSolveEnvPost(e);
      if (what.size() == 1){
        std::string sarg = as<std::string>(what[0]);
        // Now check to see if this is something that can be updated...
        if (sarg == "params"){
          // rxControl[Rxc_params] = value;
          return rxSolve_(obj,rxControl,
                          CharacterVector::create("params"),
                          R_NilValue,
                          value, //defrx_params,
                          List(e[".args.events"]),
                          defrx_inits, 0);
        } else if (sarg == "events"){
          return rxSolve_(obj,rxControl,
                          CharacterVector::create("events"),
                          R_NilValue,
                          List(e[".params.dat"]),
                          value, // defrx_events,
                          defrx_inits, 0);
        } else if (sarg == "inits"){
          return rxSolve_(obj, rxControl,
                          CharacterVector::create("inits"),
                          R_NilValue,
                          List(e[".params.dat"]),
                          List(e[".args.events"]),
                          as<RObject>(value), //defrx_inits,
                          0);
        } else if (sarg == "t" || sarg == "time"){
          CharacterVector classattr = obj.attr("class");
          Environment e = as<Environment>(classattr.attr(".rxode2.env"));
          getEtRxsolve(e);
          Function f = as<Function>(e[".replace.sampling"]);
          return f(value);
        } else {
          CharacterVector classattr = obj.attr("class");
          Environment e = as<Environment>(classattr.attr(".rxode2.env"));
          rxSolveEnsureParams(e);
          if (rxIsNull(e[".params.dat"])) {
            rxSolveFree();
            stop(_("cannot update nonexistent parameters"));
          }
          List pars = List(e[".params.dat"]);
          CharacterVector nmp = pars.names();
          int i, n, np, nc, j;
          np = (as<NumericVector>(pars[0])).size();
          List events = List(e[".args.events"]);
          CharacterVector nmc;
          nmc = events.names();
          nc = (as<NumericVector>(events[0])).size();
          /////////////////////////////////////////////////////////
          // Update Parameters by name
          n = pars.size();
          for (i = n; i--; ) {
            if (nmp[i] == sarg) {
              // Update solve.
              NumericVector val = NumericVector(value);
              if (val.size() == np){
                // Update Parameter
                pars[i] = val;
                return rxSolve_(obj,rxControl,
                                CharacterVector::create("params"),
                                R_NilValue,
                                pars, //defrx_params,
                                List(e[".args.events"]),
                                defrx_inits, 0);
              } else if (val.size() == nc){
                // Change parameter -> Covariate
                List newPars(pars.size()-1);
                CharacterVector newParNames(pars.size()-1);
                for (j = i; j--;){
                  newPars[j]     = pars[j];
                  newParNames[j] = nmp[j];
                }
                for (j=i+1; j < pars.size(); j++){
                  newPars[j-1]     = pars[j];
                  newParNames[j-1] = nmp[j];
                }
                newPars.attr("names") = newParNames;
                newPars.attr("class") = "data.frame";
                newPars.attr("row.names") = IntegerVector::create(NA_INTEGER,-np);
                List newEvents(events.size()+1);
                CharacterVector newEventsNames(events.size()+1);
                for (j = events.size(); j--;){
                  newEvents[j]      = events[j];
                  newEventsNames[j] = nmc[j];
                }
                j = events.size();
                newEvents[j]      = val;
                newEventsNames[j] = nmp[i];
                newEvents.attr("names") = newEventsNames;
                newEvents.attr("class") = "data.frame";
                newEvents.attr("row.names") = IntegerVector::create(NA_INTEGER,-nc);
                SEXP homGroupsS = Rf_getAttrib(events, Rf_install("rxHomGroups"));
                SEXP homIdLevelsS = Rf_getAttrib(events, Rf_install("rxHomIdLevels"));
                if (!Rf_isNull(homGroupsS)) Rf_setAttrib(newEvents, Rf_install("rxHomGroups"), homGroupsS);
                if (!Rf_isNull(homIdLevelsS)) Rf_setAttrib(newEvents, Rf_install("rxHomIdLevels"), homIdLevelsS);
                return rxSolve_(obj, rxControl,
                                CharacterVector::create("params","events"),
                                R_NilValue,
                                newPars, //defrx_params,
                                newEvents,
                                defrx_inits, 0);
              }
              return R_NilValue;
            }
          }
          ////////////////////////////////////////////////////////////////
          // Update Covariates by covariate name
          n = events.size();
          for (i = n; i--;){
            if (nmc[i] == sarg){
              // Update solve.
              NumericVector val = NumericVector(value);
              if (val.size() == nc){
                // Update Covariate
                events[i]=val;
                return rxSolve_(obj, rxControl,
                                CharacterVector::create("events"),
                                R_NilValue,
                                defrx_params,
                                events,
                                defrx_inits, 0);
              } else if (val.size() == np){
                // Change Covariate -> Parameter
                List newPars(pars.size()+1);
                CharacterVector newParNames(pars.size()+1);
                for (j = 0; j < pars.size(); j++){
                  newPars[j]     = pars[j];
                  newParNames[j] = nmp[j];
                }
                newPars[j]     = val;
                newParNames[j] = nmc[i];
                newPars.attr("names") = newParNames;
                newPars.attr("class") = "data.frame";
                newPars.attr("row.names") = IntegerVector::create(NA_INTEGER,-np);
                // if ()
                List newEvents(events.size()-1);
                CharacterVector newEventsNames(events.size()-1);
                for (j = 0; j < i; j++){
                  newEvents[j]      = events[j];
                  newEventsNames[j] = nmc[j];
                }
                for (j=i+1; j < events.size(); j++){
                  newEvents[j-1]      = events[j];
                  newEventsNames[j-1] = nmc[j];
                }
                newEvents.attr("names") = newEventsNames;
                newEvents.attr("class") = "data.frame";
                newEvents.attr("row.names") = IntegerVector::create(NA_INTEGER,-nc);
                SEXP homGroupsS = Rf_getAttrib(events, Rf_install("rxHomGroups"));
                SEXP homIdLevelsS = Rf_getAttrib(events, Rf_install("rxHomIdLevels"));
                if (!Rf_isNull(homGroupsS)) Rf_setAttrib(newEvents, Rf_install("rxHomGroups"), homGroupsS);
                if (!Rf_isNull(homIdLevelsS)) Rf_setAttrib(newEvents, Rf_install("rxHomIdLevels"), homIdLevelsS);
                return rxSolve_(obj,rxControl,
                                CharacterVector::create("events", "params"),
                                R_NilValue,
                                newPars,//defrx_params,
                                newEvents,
                                defrx_inits, 0);
              }
            }
          }
          ////////////////////////////////////////////////////
          // Update Initial Conditions
          NumericVector ini = NumericVector(e[".init.dat"]);
          CharacterVector nmi = ini.names();
          n = ini.size();
          std::string cur;
          bool doIt = false;
          for (i = 0; i < n; i++){
            cur = as<std::string>(nmi[i]) + "0";
            if (cur == sarg){
              doIt = true;
            } else {
              cur = as<std::string>(nmi[i]) + ".0";
              if (cur == sarg){
                doIt = true;
              } else {
                cur = as<std::string>(nmi[i]) + "_0";
                if (cur == sarg){
                  doIt = true;
                } else {
                  cur = as<std::string>(nmi[i]) + "(0)";
                  if (cur == sarg){
                    doIt = true;
                  } else {
                    cur = as<std::string>(nmi[i]) + "[0]";
                    if (cur == sarg){
                      doIt = true;
                    }
                  }
                }
              }
            }
            if (doIt){
              cur=as<std::string>(nmi[i]);
              NumericVector ini = NumericVector(e[".init.dat"]);
              double v = asDouble(value, "value");
              for (j = 0; j < n; j++){
                if (cur == as<std::string>(nmi[j])){
                  ini[j] = v;
                }
              }
              return rxSolve_(obj, rxControl,
                              CharacterVector::create("inits"),
                              R_NilValue,
                              List(e[".params.dat"]),
                              List(e[".args.events"]),
                              ini, 0);
            }
          }
          return R_NilValue;
        }
      }
    }
  }
  return R_NilValue;
}

//[[Rcpp::export]]
SEXP rxSolveSEXP(SEXP objS,
                 SEXP rxControlS,
                 SEXP specParamsS,
                 SEXP extraArgsS,
                 SEXP paramsS,
                 SEXP eventsS,
                 SEXP initsS,
                 SEXP setupOnlyS) {
  const RObject obj = as<const RObject>(objS);
  qassertS(rxControlS, "l", "rxControl");
  const List rxControl=as<const List>(rxControlS);
  const Nullable<CharacterVector> specParams = as<const Nullable<CharacterVector>>(specParamsS);
  const Nullable<List> extraArgs= as<const Nullable<List>>(extraArgsS);
  const RObject params = as<const RObject>(paramsS);
  const RObject events = as<const RObject>(eventsS);
  const RObject inits = as<const RObject>(initsS);
  const int setupOnly = as<const int>(setupOnlyS);
  return rxSolve_(obj, rxControl, specParams, extraArgs,
                  params, events, inits, setupOnly);
}


extern "C" SEXP rxGetModelLib(const char *s){
  std::string str(s);
  getRxModels();
  if (_rxModels.exists(str)){
    return wrap(_rxModels.get(str));
  } else {
    return R_NilValue;
  }
}

//[[Rcpp::export]]
void rxRmModelLib_(std::string str){
  getRxModels();
  if (_rxModels.exists(str)){
    List trans =(as<List>(as<List>(_rxModels[str]))["trans"]);
    std::string rxlib = as<std::string>(trans[RxMvTrans_prefix]);
    _rxModels.remove(str);
    if (_rxModels.exists(rxlib)){
      _rxModels.remove(rxlib);
    }
  }
}
extern "C" void rxRmModelLib(const char* s){
  std::string str(s);
  rxClearFuns();
  rxRmModelLib_(str);
}

Nullable<Environment> rxrxode2env(RObject obj){
  if (rxIs(obj, "rxode2")){
    return(as<Environment>(obj));
  } else if (rxIs(obj, "rxSolve")){
    CharacterVector cls = obj.attr("class");
    Environment e = as<Environment>(cls.attr(".rxode2.env"));
    return rxrxode2env(as<RObject>(e["args.object"]));
  } else if (rxIs(obj, "rxModelVars")){
    List mv = as<List>(obj);
    CharacterVector trans = mv[RxMv_trans];
    getRxModels();
    std::string prefix = as<std::string>(trans[RxMvTrans_prefix]);
    if (_rxModels.exists(prefix)){
      return as<Environment>(_rxModels[prefix]);
    } else {
      return R_NilValue;
    }
  } else {
    return rxrxode2env(as<RObject>(rxModelVars(obj)));
  }
}

//' Get rxode2 model from object
//' @param obj rxode2 family of objects
//' @return rxode2 model
//' @family Developer API
//' @export
//[[Rcpp::export]]
RObject rxGetrxode2(RObject obj){
  Nullable<Environment> rxode21 = rxrxode2env(obj);
  if (rxode21.isNull()){
    // FIXME compile if needed.
    rxSolveFree();
    stop(_("Can not figure out the rxode2 object"));
  } else {
    Environment e = as<Environment>(rxode21);
    e.attr("class") = "rxode2";
    return as<RObject>(e);
  }
}

//' Checks if the rxode2 object was built with the current build
//'
//' @inheritParams rxModelVars
//'
//' @return boolean indicating if this was built with current rxode2
//'
//' @export
//' @family Utilities
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     ka <- 0.5; cl <- 1; v <- 10
//'   })
//'   model({
//'     d/dt(depot) <- -ka * depot
//'     d/dt(central) <- ka * depot - cl / v * central
//'     cp <- central / v
//'   })
//' }
//' rxIsCurrent(f()$simulationModel)
//' }
//[[Rcpp::export]]
bool rxIsCurrent(RObject obj){
  List mv = rxModelVars(obj);
  if (mv.containsElementNamed("version")){
    CharacterVector version = mv[RxMv_version];
    std::string str = __VER_md5__;
    std::string str2 = as<std::string>(version["md5"]);
    if (str2 == str){
      return true;
    } else {
      return false;
    }
  } else {
    return false;
  }
}

#include "rk4sBlk.h"
extern int rxRos4BlkN;
extern int rxRos4BlkMax;

// the z = (x, dx/deta) block layout of the one-step adjoint (src/rk4sBlk.h)
int rxAdjBlkN = 0, rxAdjBlkNb = 0;
static void rxAdjBlkLayout(CharacterVector state) {
  std::vector<std::string> st(state.size());
  for (int i = 0; i < state.size(); i++) st[i] = std::string(state[i]);
  rk4sBlkLayoutFromNames(st, rxAdjBlkN, rxAdjBlkNb);
}

extern "C" {
  extern int rxLsodaN, rxLsodaNb;
  extern int *rxLsodaOff, *rxLsodaRow, *rxLsodaPat, *rxLsodaDep, *rxLsodaCol;
  extern int rxLsodaNcol;
  extern int *rxLsodaPair, *rxLsodaPos;
  extern int rxLsodaNpair;
}

// The forward-sensitivity layout of a model's states, for ros4's block solve
// (the leading n states that are not sensitivities, then whole blocks of
// them) and for liblsoda's (prja.c: a block is a run of states with one
// suffix and ascending state order; a pruned block (sensPrune) keeps a subset
// of the n states).  The sensitivity states are named
// rx__sens_<state>_BY_<suffix>__ (calcSens, calcSens2) or, in nlmixr2est's
// adjoint and Hessian-sweep models, rx_as_<state>_<suffix>.  Nothing is set
// (nb = 0, ros4N = 0: dense solve) unless every state after the first n parses
// this way.
struct rxSensLay {
  int ros4N = 0, ros4Max = 0;
  int ros4[2] = {0, 0};  // {ros4N, ros4Max} for rxRos4LayTls (the cached layouts live for the process)
  std::vector<int> off, row, pat, dep, col, pair, pos;
  rxLsodaLay lsoda = {0, 0, NULL, NULL, NULL, NULL, NULL, 0, NULL, NULL, -1};
  // per state, the order of its forward sensitivity (ssAnderson.h); empty when there is none
  std::vector<int> depth;
};

static bool rxSensStart(const std::string &s, const char *pre) {
  return s.rfind(pre, 0) == 0;
}
// The order of each forward-sensitivity state: 0 for a model state, 1 for rx__sens_<cmt>_BY_<p>__, and one more
// for each lower-order state the name extends (rx__sens_<cmt>_BY_<p>__ for ..._BY_<p>_BY_<q>__).  A _BY_ that is
// part of a compartment or parameter name is not an order.  Empty when the model has no sensitivities.
static std::vector<int> rxSensDepth(const std::vector<std::string> &state) {
  std::vector<std::string> base;
  std::unordered_set<std::string> all(state.begin(), state.end());
  for (const std::string &s : state) {
    if (!rxSensStart(s, "rx__sens_")) base.push_back(s);
  }
  std::vector<int> depth;
  if (base.size() == state.size()) return depth;
  rxMemResize(fixed, depth, state.size(), 0);
  for (size_t k = 0; k < state.size(); k++) {
    const std::string &cur = state[k];
    if (!rxSensStart(cur, "rx__sens_")) continue;
    depth[k] = 1;
    const std::string cmt = rxSsHoldCmt(cur, base, all);
    for (size_t pos = cur.find("_BY_", cmt.size() + 13); pos != std::string::npos; pos = cur.find("_BY_", pos + 4)) {
      depth[k] += all.count(cur.substr(0, pos) + "__") > 0;
    }
  }
  return depth;
}
// first block with the same row set (a full block is block 0)
static std::vector<int> rxLsodaSensPat(const std::vector<std::vector<int>> &rows, int n) {
  const int nb = (int)rows.size();
  std::vector<int> pat(nb, 0);
  for (int b = 1; b < nb; b++) {
    pat[b] = b;
    if ((int)rows[b].size() == n) {
      pat[b] = 0;
      continue;
    }
    for (int k = 1; k < b; k++) {
      if (rows[k] == rows[b]) {
        pat[b] = k;
        break;
      }
    }
  }
  return pat;
}
// The names of the blocks' parts: a first-order suffix is p, a second-order one p_BY_q, a third-order one
// p_BY_q_BY_r.  idx maps a block of one or two parts (the parts sorted and joined) to its number; a pair can be
// named both ways round.  False when a name does not fit, has more than three parts, or a suffix repeats (a block
// split in two by a state out of order).
static std::string rxSensKey(std::vector<std::string> v) {
  std::sort(v.begin(), v.end());
  std::string k;
  for (size_t i = 0; i < v.size(); i++) k += v[i] + "\n";
  return k;
}
static bool rxSensParts(const std::vector<std::string> &suf, std::vector<std::vector<std::string>> &part,
                        std::multimap<std::string, int> &idx) {
  const int nb = (int)suf.size();  // suf[0] unused (the plain states)
  std::unordered_set<std::string> seen;
  for (int b = 1; b < nb; b++) {
    if (!seen.insert(suf[b]).second) return false;
    std::string s = suf[b];
    if (s.size() >= 2 && s.compare(s.size() - 2, 2, "__") == 0) s.erase(s.size() - 2);
    size_t at = 0, k;
    while ((k = s.find("_BY_", at)) != std::string::npos) {
      part[b].push_back(s.substr(at, k - at));
      at = k + 4;
    }
    part[b].push_back(s.substr(at));
    for (size_t i = 0; i < part[b].size(); i++) if (part[b][i].empty()) return false;
    if (part[b].size() > 3) return false;
    if (part[b].size() < 3) idx.insert(std::make_pair(rxSensKey(part[b]), b));
  }
  return true;
}
// block b reads the block of the parts p when it exists (must: or else it is an error) and comes earlier
static bool rxSensRead(const std::multimap<std::string, int> &idx, const std::vector<std::string> &p, bool must,
                       int b, int nb, std::vector<int> &d) {
  typedef std::multimap<std::string, int>::const_iterator It;
  std::pair<It, It> r = idx.equal_range(rxSensKey(p));
  if (r.first == r.second) return !must;
  for (It it = r.first; it != r.second; ++it) {
    if (it->second >= b) return false;
    d[(size_t)b * nb + it->second] = 1;
  }
  return true;
}
// d[b * nb + c] = 1 when block b reads block c.  A block of two or three parts reads the blocks of its single
// parts (which must exist) and, for three, those of its pairs that exist; false when one is missing or later
static bool rxSensReads(const std::vector<std::vector<std::string>> &part, const std::multimap<std::string, int> &idx,
                        int nb, std::vector<int> &d) {
  d = std::vector<int>((size_t)nb * nb, 0);
  for (int b = 1; b < nb; b++) {
    d[(size_t)b * nb] = 1;
    const std::vector<std::string> &p = part[b];
    if (p.size() < 2) continue;
    for (size_t i = 0; i < p.size(); i++) {
      if (!rxSensRead(idx, std::vector<std::string>(1, p[i]), true, b, nb, d)) return false;
      for (size_t j = i + 1; j < p.size() && p.size() == 3; j++) {
        std::vector<std::string> q(1, p[i]);
        q.push_back(p[j]);
        if (!rxSensRead(idx, q, false, b, nb, d)) return false;
      }
    }
  }
  return true;
}
// block c cannot share colour g with an earlier block that it reads, or that is read together with it
static bool rxSensClash(const std::vector<int> &d, const std::vector<int> &col, int nb, int c, int g) {
  for (int c2 = 1; c2 < c; c2++) {
    if (col[c2] != g) continue;
    if (d[(size_t)c * nb + c2] != 0) return true;
    for (int b = c + 1; b < nb; b++) if (d[(size_t)b * nb + c] != 0 && d[(size_t)b * nb + c2] != 0) return true;
  }
  return false;
}
// colours: the blocks that other blocks read, two of them apart when a block reads both or one reads the other
static void rxSensColours(const std::vector<int> &d, int nb, std::vector<int> &col, int &ncol) {
  col = std::vector<int>(nb, -1);
  for (int c = 1; c < nb; c++) {
    bool read = false;
    for (int b = c + 1; b < nb && !read; b++) read = d[(size_t)b * nb + c] != 0;
    if (!read) continue;
    int g = 0;
    while (rxSensClash(d, col, nb, c, g)) g++;
    col[c] = g;
    if (g + 1 > ncol) ncol = g + 1;
  }
}
// The block lower triangle of the Jacobian from the block names: a first-order block (suffix p) reads
// block 0 and itself, a second-order block (suffix p_BY_q) also the first-order blocks p and q, a third-order block
// (p_BY_q_BY_r) also p, q, r and the pair blocks that exist.  Empty (dense) when a name does not fit, a block it reads
// is missing or comes later, or a suffix repeats.
static void rxLsodaSensDep(const std::vector<std::string> &suf, std::vector<int> &dep, std::vector<int> &col,
                           int &ncol) {
  const int nb = (int)suf.size();
  dep.clear();
  col.clear();
  ncol = 0;
  std::vector<std::vector<std::string>> part(nb);
  std::multimap<std::string, int> idx;
  std::vector<int> d;
  if (!rxSensParts(suf, part, idx) || !rxSensReads(part, idx, nb, d)) return;
  rxSensColours(d, nb, col, ncol);
  dep = d;
}
// the block of the parts p[i], i in `mask`: 0 when there is none, -1 when two have these parts
static int rxSensPartBlock(const std::multimap<std::string, int> &idx, const std::vector<std::string> &p, int mask) {
  std::vector<std::string> q;
  for (size_t i = 0; i < p.size(); i++) if (mask & (1 << i)) q.push_back(p[i]);
  const std::string k = rxSensKey(q);
  const size_t m = idx.count(k);
  return m == 0 ? 0 : m > 1 ? -1 : idx.find(k)->second;
}
// rxLsodaLay.pair: for every way to split the parts of block b into T and O, both not empty (called after
// rxSensReads() accepted the names: the blocks read come earlier).  False when two blocks have the same parts.
static bool rxSensPairs(const std::vector<std::string> &suf, std::vector<int> &pair) {
  std::vector<std::vector<std::string>> part(suf.size());
  std::multimap<std::string, int> idx;
  pair.clear();
  if (!rxSensParts(suf, part, idx)) return false;
  for (int b = 1; b < (int)suf.size(); b++) {
    const int all = (1 << part[b].size()) - 1;
    std::map<std::pair<int, int>, int> times;
    for (int mask = 1; mask < all; mask++) {
      const int T = rxSensPartBlock(idx, part[b], mask), O = rxSensPartBlock(idx, part[b], all - mask);
      if (T < 0 || O < 0) return false;
      if (T > 0 && O > 0) times[std::make_pair(T, O)]++;
    }
    for (const auto &m : times) pair.insert(pair.end(), {b, m.first.first, m.first.second, m.second});
  }
  return true;
}
// ros4: whole blocks of n, one suffix per block
static void rxSensRos4(const std::vector<std::string> &state, const std::vector<std::string> &base, rxSensLay &L) {
  const int n = (int)base.size(), ns = (int)state.size();
  int nb = 1;
  for (int b0 = n; b0 + n <= ns; b0 += n, nb++) {
    std::string suf;
    bool ok = true;
    for (int i = 0; i < n && ok; i++) {
      const std::string &s = state[b0 + i];
      ok = rxSensStart(s, base[i].c_str());
      if (!ok) break;
      if (i == 0) suf = s.substr(base[i].size());
      else ok = s.substr(base[i].size()) == suf;
    }
    if (!ok) break;
  }
  if (nb >= 2) {
    L.ros4N = n;
    L.ros4Max = nb;
  }
}
// liblsoda: the blocks of the sensitivity states (their offsets, rows and suffixes); false when a state
// does not belong to a sensitivity of one of the original states
static bool rxSensBlocks(const std::vector<std::string> &state, const std::vector<std::string> &base,
                         std::vector<int> &off, std::vector<int> &row, std::vector<std::vector<int>> &rows,
                         std::vector<std::string> &sufs) {
  const int n = (int)base.size(), ns = (int)state.size();
  off = {0, n};
  row = std::vector<int>(ns, 0);
  rows = std::vector<std::vector<int>>(1);
  for (int i = 0; i < n; i++) {
    row[i] = i;
    rows[0].push_back(i);
  }
  std::string suf;
  sufs = std::vector<std::string>(1);
  int prev = -1;
  for (int s = n; s < ns; s++) {
    int hit = -1, nhit = 0;  // the state whose (longest) sensitivity prefix starts this one
    for (int i = 0; i < n; i++) {
      if (!rxSensStart(state[s], base[i].c_str())) continue;
      nhit++;
      if (hit < 0 || base[i].size() > base[hit].size()) hit = i;
    }
    // rx_as_<state>_<suffix> has no separator of its own: a name two states' prefixes start is ambiguous
    if (hit < 0 || (nhit > 1 && rxSensStart(state[s], "rx_as_"))) return false;
    const std::string sf = state[s].substr(base[hit].size());
    if (prev < 0 || sf != suf || hit <= prev) {
      if (prev >= 0) off.push_back(s);
      rows.emplace_back();
      suf = sf;
      sufs.push_back(sf);
    }
    rows.back().push_back(hit);
    row[s] = hit;
    prev = hit;
  }
  off.push_back(ns);
  return true;
}
// rxLsodaLay.npair, and `pair` filled
static int rxSensNpair(const std::vector<std::string> &suf, const int *dep, std::vector<int> &pair) {
  return dep != NULL && rxSensPairs(suf, pair) ? (int)pair.size() / 4 : -1;
}
// rxLsodaLay.pos
static std::vector<int> rxSensPos(const std::vector<int> &off, const std::vector<int> &row, int nb, int n) {
  std::vector<int> pos((size_t)nb * n, -1);
  for (int b = 0; b < nb; b++)
    for (int s = off[b]; s < off[b + 1]; s++) pos[(size_t)b * n + row[s]] = s;
  return pos;
}
static void rxSensLayBuild(const std::vector<std::string> &state, rxSensLay &L) {
  L = rxSensLay();
  L.depth = rxSensDepth(state);
  const int ns = (int)state.size();
  int n = 0;
  while (n < ns && !rxSensStart(state[n], "rx__sens_") && !rxSensStart(state[n], "rx_as_")) n++;
  if (n == 0 || n == ns) return;
  const bool as = rxSensStart(state[n], "rx_as_");
  // state i's sensitivity prefix
  std::vector<std::string> base(n);
  for (int i = 0; i < n; i++) base[i] = as ? "rx_as_" + state[i] + "_" : "rx__sens_" + state[i] + "_BY_";
  rxSensRos4(state, base, L);
  std::vector<int> off, row;
  std::vector<std::vector<int>> rows;
  std::vector<std::string> sufs;
  if (!rxSensBlocks(state, base, off, row, rows, sufs)) return;
  const int nb = (int)rows.size();
  if (nb < 2) return;
  L.off = off;
  L.row = row;
  L.pat = rxLsodaSensPat(rows, n);
  int ncol = 0;
  rxLsodaSensDep(sufs, L.dep, L.col, ncol);
  const int *dep = L.dep.empty() ? NULL : L.dep.data();
  L.pos = rxSensPos(off, row, nb, n);
  // rx_as_ states are not named by parameter
  const int npair = as ? -1 : rxSensNpair(sufs, dep, L.pair);
  L.lsoda = {n, nb, L.off.data(), L.row.data(), L.pat.data(), dep, dep ? L.col.data() : NULL, ncol,
             L.pair.data(), L.pos.data(), npair};
}
static void rxSensLayBuild(CharacterVector state, rxSensLay &L) {
  std::vector<std::string> st(state.size());
  for (int i = 0; i < (int)st.size(); i++) st[i] = std::string(state[i]);
  rxSensLayBuild(st, L);
}
// the installed model's layout, in the globals ros4 and liblsoda read
static rxSensLay rxSensLayGlobal;
static void rxSensLayInstall(CharacterVector state) {
  rxSensLayBuild(state, rxSensLayGlobal);
  rxRos4BlkN = rxSensLayGlobal.ros4N;
  rxRos4BlkMax = rxSensLayGlobal.ros4Max;
  rxLsodaN = rxSensLayGlobal.lsoda.n;
  rxLsodaNb = rxSensLayGlobal.lsoda.nb;
  rxLsodaOff = (int*)rxSensLayGlobal.lsoda.off;
  rxLsodaRow = (int*)rxSensLayGlobal.lsoda.row;
  rxLsodaPat = (int*)rxSensLayGlobal.lsoda.pat;
  rxLsodaDep = (int*)rxSensLayGlobal.lsoda.dep;
  rxLsodaCol = (int*)rxSensLayGlobal.lsoda.col;
  rxLsodaNcol = rxSensLayGlobal.lsoda.ncol;
  rxLsodaPair = (int*)rxSensLayGlobal.lsoda.pair;
  rxLsodaPos = (int*)rxSensLayGlobal.lsoda.pos;
  rxLsodaNpair = rxSensLayGlobal.lsoda.npair;
}
// A peer model's layout (ind_solve_peer(): rx_peer_fns state / nState), built on its first solve
// and kept for the life of the process; a cache keeps one per distinct state vector.  The solves
// of a fit start on many threads at once, so the lookup is locked.
extern "C" const void *rxSensLayPeer(const char *const *state, int nState) {
  static std::mutex mtx;
  static std::map<std::string, rxSensLay*> cache;
  std::string key;
  for (int i = 0; i < nState; i++) {
    key += state[i];
    key += '\n';
  }
  std::lock_guard<std::mutex> lock(mtx);
  auto it = cache.find(key);
  if (it == cache.end()) {
    rxSensLay *L = new rxSensLay();
    rxSensLayBuild(std::vector<std::string>(state, state + nState), *L);
    L->ros4[0] = L->ros4N;
    L->ros4[1] = L->ros4Max;
    it = cache.insert(std::make_pair(key, L)).first;
  }
  return it->second;
}
// Test hook: the layout of a character vector of state names: n, nb, ros4 blkN, ros4 blkMax, then off[0..nb]
extern "C" SEXP _rxode2_rxSensLayTest(SEXP st) {
  std::vector<std::string> v((size_t)Rf_length(st));
  for (int i = 0; i < Rf_length(st); i++) v[(size_t)i] = CHAR(STRING_ELT(st, i));
  rxSensLay L;
  rxSensLayBuild(v, L);
  const int nb = L.lsoda.nb;
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 4 + (nb > 0 ? nb + 1 : 0)));
  INTEGER(ret)[0] = L.lsoda.n;
  INTEGER(ret)[1] = nb;
  INTEGER(ret)[2] = L.ros4N;
  INTEGER(ret)[3] = L.ros4Max;
  for (int b = 0; b <= nb && nb > 0; b++) INTEGER(ret)[4 + b] = L.lsoda.off[b];
  return ret;
}
// Test hook: the block lower triangle of a character vector of state names: integer(0) when the layout is
// dense, else nb, ncol, the colour of each block, then dep row by row
extern "C" SEXP _rxode2_rxSensDepTest(SEXP st) {
  std::vector<std::string> v((size_t)Rf_length(st));
  for (int i = 0; i < Rf_length(st); i++) v[(size_t)i] = CHAR(STRING_ELT(st, i));
  rxSensLay L;
  rxSensLayBuild(v, L);
  const int nb = L.lsoda.nb;
  if (nb < 2 || L.lsoda.dep == NULL) return Rf_allocVector(INTSXP, 0);
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(INTSXP, 2 + nb + nb * nb));
  INTEGER(ret)[0] = nb;
  INTEGER(ret)[1] = L.lsoda.ncol;
  for (int b = 0; b < nb; b++) INTEGER(ret)[2 + b] = L.lsoda.col[b];
  for (int i = 0; i < nb * nb; i++) INTEGER(ret)[2 + nb + i] = L.lsoda.dep[i];
  return ret;
}
// The block system the names of these states give (sensBlock.h), for .rxJacPlainOnly(): the plain states n, the
// first state of every block and the end (off), each state's plain state (row, from 0) and the couplings (pair, one
// column each); NULL when they give none
extern "C" SEXP _rxode2_rxSensBlockLay(SEXP st) {
  rxSensLay L;
  rxSensLayBuild(CharacterVector(st), L);
  if (L.lsoda.npair < 0) return R_NilValue;
  IntegerVector pair(L.pair.begin(), L.pair.end());
  pair.attr("dim") = IntegerVector::create(4, L.lsoda.npair);
  return List::create(_["n"] = L.lsoda.n, _["off"] = L.off, _["row"] = L.row, _["pair"] = pair);
}
extern "C" const rxLsodaLay *rxSensLayLsoda(const void *lay) { return &((const rxSensLay*)lay)->lsoda; }
extern "C" const int *rxSensLayRos4(const void *lay) { return ((const rxSensLay*)lay)->ros4; }
// Test hook: the sensitivity orders of a character vector of state names (0 when it has no sensitivities)
extern "C" SEXP _rxode2_rxSensDepthTest(SEXP st) {
  std::vector<std::string> v((size_t)Rf_length(st));
  for (int i = 0; i < Rf_length(st); i++) v[(size_t)i] = CHAR(STRING_ELT(st, i));
  const std::vector<int> depth = rxSensDepth(v);
  SEXP ret = Rf_allocVector(INTSXP, (R_xlen_t)v.size());
  for (size_t i = 0; i < v.size(); i++) INTEGER(ret)[i] = depth.empty() ? 0 : depth[i];
  return ret;
}
// a layout without sensitivities
extern "C" const void *rxSensLayNone(void) {
  static const rxSensLay none;
  return &none;
}
// The sensitivity orders of the neq states of `lay` (NULL: the installed model); NULL when there are no
// sensitivities, or the layout is of another width
extern "C" const int *rxSensLayDepth(const void *lay, int neq) {
  const rxSensLay *L = lay == NULL ? &rxSensLayGlobal : (const rxSensLay*)lay;
  return (int)L->depth.size() == neq && neq > 0 ? L->depth.data() : NULL;
}

// background model compiles still pending (R/compileAsync.R): loading or binding a
// model first joins its build, so its library is in place
static int _rxCompilePendingN = 0;
extern "C" SEXP _rxode2_rxCompilePendingSet(SEXP n) {
  _rxCompilePendingN = Rf_asInteger(n);
  return R_NilValue;
}
// join the build of the library `trans` describes (Rcpp callers: an R error is
// an Rcpp exception their BEGIN_RCPP/END_RCPP turns back into an R error)
static inline void rxCompileJoinPending(SEXP trans) {
  if (_rxCompilePendingN > 0 && TYPEOF(trans) == STRSXP && Rf_length(trans) > 2) {
    Function join = getRxFn(".rxCompileJoinPrefix");
    CharacterVector pre = CharacterVector::create(STRING_ELT(trans, 2));
    join(pre);
  }
}
// The same for C entries that bind a model's functions by name from its trans and
// have no BEGIN_RCPP/END_RCPP: .rxCompileJoinPrefixMsg() catches the R error itself
// and returns its message (no C++ exception or R error crosses this frame), and
// R_tryEval() contains anything else (an interrupt); the failure is raised as a
// plain R error once nothing is protected.
extern "C" void rxCompileJoinPendingC(SEXP trans) {
  if (_rxCompilePendingN <= 0 || TYPEOF(trans) != STRSXP || Rf_length(trans) <= 2) return;
  static char msg[1024];
  bool bad = false;
  {
    rxProtect rx_protect;
    SEXP ns = rx_protect.protect(R_FindNamespace(Rf_mkString("rxode2")));
    SEXP pre = rx_protect.protect(Rf_ScalarString(STRING_ELT(trans, 2)));
    SEXP call = rx_protect.protect(Rf_lang2(Rf_install(".rxCompileJoinPrefixMsg"), pre));
    int err = 0;
    SEXP res = rx_protect.protect(R_tryEval(call, ns, &err));
    if (err) {
      bad = true;
      snprintf(msg, sizeof(msg), "error building model");
    } else if (TYPEOF(res) == STRSXP && Rf_length(res) == 1 &&
               STRING_ELT(res, 0) != NA_STRING && CHAR(STRING_ELT(res, 0))[0] != 0) {
      bad = true;
      snprintf(msg, sizeof(msg), "%s", CHAR(STRING_ELT(res, 0)));
    }
  }
  if (bad) (Rf_error)("%s", msg);
}

//' Assign pointer based on model variables
//' @param object rxode2 family of objects
//' @return nothing, called for side effects
//' @family Developer API
//' @export
//[[Rcpp::export]]
void rxAssignPtr(SEXP object = R_NilValue){
  List mv=rxModelVars(as<RObject>(object));
  CharacterVector trans = mv[RxMv_trans];
  rxCompileJoinPending(trans);
  rxode2_assign_fn_pointers_((as<std::string>(trans[RxMvTrans_model_vars])).c_str());
  rxUpdateFuns(as<SEXP>(trans));
  rxAdjBlkLayout(mv[RxMv_state]);
  rxSensLayInstall(mv[RxMv_state]);
  getRxSolve_();
  // Update rxModels environment.
  getRxModels();

  std::string ptr = as<std::string>(trans[RxMvTrans_model_vars]);
  if (!_rxModels.exists(ptr)){
    _rxModels[ptr] = mv;
  } else if (!rxIsCurrent(as<RObject>(_rxModels[ptr]))) {
    _rxModels[ptr] = mv;
  }
  Nullable<Environment> e1 = rxrxode2env(object);
  if (!e1.isNull()){
    std::string prefix = as<std::string>(trans[RxMvTrans_prefix]);
    if (!_rxModels.exists(prefix)){
      Environment e = as<Environment>(e1);
      _rxModels[prefix] = e;
    }
  }
}

extern "C" void updateExtraDoseGlobals(rx_solving_options_ind* ind) {
  int t = _rxTid();
  _globals.ignoredDoses[t] = ind->ignoredDoses;
  _globals.pendingDoses[t] = ind->pendingDoses;
  _globals.extraDoseTimeIdx[t] = ind->extraDoseTimeIdx;
  _globals.extraDoseTime[t] = ind->extraDoseTime;
  _globals.extraDoseEvid[t] = ind->extraDoseEvid;
  _globals.extraDoseDose[t] = ind->extraDoseDose;
}

extern "C" void rxAssignPtrC(SEXP obj){
  rxAssignPtr(obj);
}

static inline std::string rxDllFromSlot(SEXP rxDllSlot) {
  if (TYPEOF(rxDllSlot) == ENVSXP) {
    Environment rxDllEnv = as<Environment>(rxDllSlot);
    return as<std::string>(rxDllEnv["dll"]);
  }
  return as<std::string>((as<List>(rxDllSlot))["dll"]);
}

//' Return the DLL associated with the rxode2 object
//'
//' This will return the dynamic load library or shared object used to
//' run the C code for rxode2.
//'
//' @param obj A rxode2 family of objects or a character string of the
//'     model specification or location of a file with a model
//'     specification.
//'
//' @return a path of the library
//'
//' @keywords internal
//' @author Matthew L.Fidler
//' @export
// [[Rcpp::export]]
std::string rxDll(RObject obj){
  if (rxIs(obj,"rxode2")){
    Environment e = as<Environment>(obj);
    Nullable<CharacterVector>pkgn = e["package"];
    if (!pkgn.isNull()){
      Function rxPkgDll = getRxFn(".rxPkgDll");
      return(as<std::string>(rxPkgDll(wrap(obj))));
    }
    return rxDllFromSlot(e["rxDll"]);
  } else if (rxIs(obj,"rxSolve")) {
    CharacterVector cls = obj.attr("class");
    Environment e = as<Environment>(cls.attr(".rxode2.env"));
    return(as<std::string>(e["dll"]));
  } else if (rxIs(obj, "rxDll")){
    return as<std::string>(as<List>(obj)["dll"]);
  } else if (rxIs(obj, "character")){
    Function f = getRxFn("rxCompile.character");
    RObject newO = f(as<std::string>(obj));
    return(rxDll(newO));
  } else {
    List mv = rxModelVars(obj);
    Nullable<Environment> en = rxrxode2env(mv);
    if (en.isNull()){
      rxSolveFree();
      stop(_("can not figure out the DLL for this object"));
    } else {
      Environment e = as<Environment>(en);
      return rxDllFromSlot(e["rxDll"]);
    }
  }
}

//' Return the C file associated with the rxode2 object
//'
//' This will return C code for generating the rxode2 DLL.
//'
//' @param obj A rxode2 family of objects or a character string of the
//'     model specification or location of a file with a model
//'     specification.
//'
//' @return a path of the library
//'
//' @keywords internal
//' @author Matthew L.Fidler
//' @export
//[[Rcpp::export]]
CharacterVector rxC(RObject obj){
  std::string rets;
  CharacterVector ret(1);
  if (rxIs(obj,"rxode2")){
    Environment e = as<Environment>(obj);
    rets = as<std::string>((as<List>(e["rxDll"]))["c"]);
  } else if (rxIs(obj,"rxSolve")) {
    CharacterVector cls = obj.attr("class");
    Environment e = as<Environment>(cls.attr(".rxode2.env"));
    rets = as<std::string>(e["c"]);
  } else if (rxIs(obj, "rxDll")){
    rets = as<std::string>(as<List>(obj)["c"]);
  } else if (rxIs(obj, "character")) {
    Function rxC2 = getRxFn(".rxC");
    Nullable<CharacterVector> rxCp = rxC2(obj);
    if (!rxCp.isNull()) {
      return as<CharacterVector>(rxCp);
    }
    Function f = getRxFn("rxCompile.character");
    RObject newO = f(as<std::string>(obj));
    rets = rxDll(newO);
  } else {
    List mv = rxModelVars(obj);
    Nullable<Environment> en = rxrxode2env(mv);
    if (en.isNull()){
      rxSolveFree();
      stop(_("can not figure out the DLL for this object"));
    } else {
      Environment e = as<Environment>(en);
      rets = as<std::string>((as<List>(e["rxDll"]))["dll"]);
    }
  }
  ret[0] = rets;
  ret.attr("class") = "rxC";
  return ret;
}


//' Determine if the DLL associated with the rxode2 object is loaded
//'
//' @param obj A rxode2 family of objects
//'
//' @return Boolean returning if the rxode2 library is loaded.
//'
//' @keywords internal
//' @author Matthew L.Fidler
//' @export
//[[Rcpp::export]]
bool rxIsLoaded(RObject obj) {
  if (obj.isNULL()) return false;
  Function isLoaded("is.loaded", R_BaseNamespace);
  List mv = rxModelVars(obj);
  CharacterVector trans = mv[RxMv_trans];
  std::string dydt = as<std::string>(trans[RxMvTrans_model_vars]);
  bool ret = asBool(isLoaded(dydt), "isLoaded(dydt)");
  return ret;
}

//' Load rxode2 object
//'
//' @param obj A rxode2 family of objects
//'
//' @return Boolean returning if the rxode2 library is loaded.
//'
//' @keywords internal
//' @author Matthew L.Fidler
//' @export
//[[Rcpp::export]]
bool rxDynLoad(RObject obj){
  if (_rxCompilePendingN > 0 && !obj.isNULL()) {
    List mv = rxModelVars(obj);
    rxCompileJoinPending(as<SEXP>(mv[RxMv_trans]));
  }
  if (!rxIsLoaded(obj)){
    std::string file = rxDll(obj);
    if (fileExists(file)){
      dynLoad(file);
    } else {
      Nullable<Environment> e1 = rxrxode2env(obj);
      if (!e1.isNull()){
        Environment e = asEnv(e1, "e1");
        Function compile = as<Function>(e["compile"]);
        compile();
        // inside a background-compile scope the rebuild is pending: join it now
        if (_rxCompilePendingN > 0) {
          List mv = rxModelVars(obj);
          rxCompileJoinPending(as<SEXP>(mv[RxMv_trans]));
        }
      }
    }
  }
  if (rxIsLoaded(obj)){
    rxAssignPtr(obj);
    return true;
  } else {
    return false;
  }
}

//' Lock/unlocking of rxode2 dll file
//'
//' @param obj A rxode2 family of objects
//'
//' @return nothing; called for side effects
//'
//' @export
//' @family Utilities
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     ka <- 0.5; cl <- 1; v <- 10
//'   })
//'   model({
//'     d/dt(depot) <- -ka * depot
//'     d/dt(central) <- ka * depot - cl / v * central
//'     cp <- central / v
//'   })
//' }
//' m <- f()$simulationModel
//' rxLock(m)
//' rxUnlock(m)
//' }
//[[Rcpp::export]]
RObject rxLock(RObject obj){
  getRxModels();
  std::string file = rxDll(obj);
  int ret = 1;
  if (_rxModels.exists(file)){
    ret = asInt(_rxModels[file], "_rxModels[file]");
    ret = ret+1;
    _rxModels[file] = ret;
  } else {
    _rxModels[file] = ret;
  }
  return R_NilValue;
}

//' @rdname rxLock
//' @export
//[[Rcpp::export]]
RObject rxUnlock(RObject obj){
  getRxModels();
  std::string file = rxDll(obj);
  int ret;
  if (_rxModels.exists(file)){
    RObject tmp = _rxModels[file];
    if (TYPEOF(tmp) != INTSXP) {
      _rxModels[file] = 0;
      return R_NilValue;
    }
    ret = asInt(tmp, "_rxModels[file]");
    ret = ret - 1;
    if (ret > 0) _rxModels[file] = ret;
    else  _rxModels[file] = 0;
  }
  return R_NilValue;
}

bool rxCanUnload(RObject obj){
  getRxModels();
  std::string file = rxDll(obj);
  if(_rxModels.exists(file)){
    RObject tmp = _rxModels[file];
    if (TYPEOF(tmp) != INTSXP) {
      _rxModels[file] = 0;
      return true;
    }
    int ret = asInt(tmp, "_rxModels[file]");
    return (ret == 0L);
  }
  return true;
}

void rmRxModelsFromDll(std::string str) {
  Function getInfo = getRxFn(".rxGetModelInfoFromDll");
  CharacterVector extra = getInfo(str);
  for (int j = extra.size(); j--;){
    if (_rxModels.exists(as<std::string>(extra[j]))){
      _rxModels.remove(as<std::string>(extra[j]));
    }
  }
  if (_rxModels.exists(str)){
    _rxModels.remove(str);
  }
}
bool rxUnload_ = true;
//' Allow unloading of dlls
//'
//' @param allow boolean indicating if garbage collection will unload of rxode2 dlls.
//'
//' @return Boolean allow; called for side effects
//'
//' @examples
//'
//' # Garbage collection will not unload un-used rxode2 dlls
//' rxAllowUnload(FALSE);
//'
//' # Garbage collection will unload unused rxode2 dlls
//' rxAllowUnload(TRUE);
//' @family Developer API
//' @export
//' @author Matthew Fidler
//[[Rcpp::export]]
bool rxAllowUnload(bool allow){
  rxUnload_=allow;
  return rxUnload_;
}

extern "C" void rxBandModelDrop(const char *lib);

// Drop the bands (rxSetModelBand()) of the model in the dll file `file`, named
// as its file without the extension, before the file is unloaded
static void rxBandModelDropFile(const std::string &file) {
  size_t b = file.find_last_of("/\\");
  std::string name = (b == std::string::npos) ? file : file.substr(b + 1);
  size_t e = name.find_last_of('.');
  if (e != std::string::npos) name = name.substr(0, e);
  rxBandModelDrop(name.c_str());
}

//[[Rcpp::export]]
RObject rxUnloadAll_(){
  getRxModels();
  Function dynUnload("dyn.unload", R_BaseNamespace);
  Function shouldUnloadDll = getRxFn(".rxShouldUnload");
  Function ls2("ls", R_BaseNamespace);

  CharacterVector vars = ls2(_["envir"]=_rxModels,
                             _["all.names"]=true,
                             _["sorted"]=false);
  std::string exclude = ".rxSolveDat.";
  for (unsigned int i = vars.size(); i--;) {
    std::string varC = as<std::string>(vars[i]);
    if (varC.find(exclude) == std::string::npos){
      if (rxIsInt(_rxModels[varC])){
        int val = asInt(_rxModels[varC], "_rxModels[varC]");
        if (val > 1){
        } else if (val == 0 && rxUnload_){
          if (shouldUnloadDll(varC)){
            rxBandModelDropFile(varC);
            dynUnload(varC);
          }
        }
      }
    }
  }
  // Now get
  return R_NilValue;
}


//' Unload rxode2 object
//'
//' @param obj A rxode2 family of objects
//'
//' @return Boolean returning if the rxode2 library is loaded.
//'
//' @keywords internal
//' @author Matthew L.Fidler
//' @export
//[[Rcpp::export]]
bool rxDynUnload(RObject obj){
  if (!rxUnload_) return false;
  if (rxIs(obj, "rxode2")){
    Environment e = asEnv(obj, "rxDynUnload(obj)");
    Nullable<CharacterVector> pkg = e["package"];
    if (!pkg.isNull()){
      std::string sobj = asStr(e["modName"], "e[\"modName\"]");
      if (sobj.find("_new")==std::string::npos){
        rxSolveFree();
        stop(_("package-based models cannot be unloaded"));
      }
    }
  }
  List mv = rxModelVars(obj);
  CharacterVector trans = mv[RxMv_trans];
  std::string ptr = asStr(trans[RxMvTrans_model_vars], "trans[\"model_vars\"]");
  if (rxIsLoaded(obj)) {
    Function dynUnload("dyn.unload", R_BaseNamespace);
    std::string file = rxDll(obj);
    rxUnlock(obj);
    if (rxCanUnload(obj)){
      // its band (rxSetModelBand()) must not outlive the address it is keyed by
      rxBandModelDrop(CHAR(STRING_ELT(trans, RxMvTrans_lib_name)));
      dynUnload(file);
    } else {
      rxLock(obj);
      return false;
    }
  }
  rxRmModelLib_(ptr); // Clears all pointers
  std::string file = rxDll(obj);
  getRxModels();
  if(_rxModels.exists(file)){
    _rxModels.remove(file);
  }
  return !(rxIsLoaded(obj));
}

//' Delete the DLL for the model
//'
//' This function deletes the DLL, but doesn't delete the model
//' information in the object.
//'
//' @param obj rxode2 family of objects
//'
//' @return A boolean stating if the operation was successful.
//'
//' @author Matthew L.Fidler
//' @export
//' @family Model definition
//' @examples
//' \donttest{
//' f <- function() {
//'   ini({
//'     ka <- 0.5; cl <- 1; v <- 10
//'   })
//'   model({
//'     d/dt(depot) <- -ka * depot
//'     d/dt(central) <- ka * depot - cl / v * central
//'     cp <- central / v
//'   })
//' }
//' m <- f()$simulationModel
//' rxDelete(m)
//' }
//[[Rcpp::export]]
bool rxDelete(RObject obj){
  if (rxIs(obj, "rxode2")){
    Environment e = asEnv(obj, "rxDelete(obj)");
    Nullable<CharacterVector> pkg = e["package"];
    if (!pkg.isNull()){
      std::string sobj = asStr(e["modName"], "e[\"modName\"]");
      if (sobj.find("_new")==std::string::npos){
        rxSolveFree();
        stop(_("package-based models cannot be deleted"));
      }
    }
  }
  std::string file = rxDll(obj);
  if (_rxCompilePendingN > 0) {
    // a pending background build of it is dropped, not joined (R/compileAsync.R)
    Function discard = getRxFn(".rxCompileAsyncDiscard");
    discard(CharacterVector::create(file));
  }
  if (rxDynUnload(obj)){
    CharacterVector cfileV = rxC(obj);
    std::string cfile = asStr(cfileV[0], "cfileV[0]");
    if (fileExists(cfile)) remove(cfile.c_str());
    if (!fileExists(file)) return true;
    if (remove(file.c_str()) == 0) return true;
  }
  return false;
}

extern "C" SEXP rxModelVarsC(char *ptr) {
  // Rcout << "rxModelVars C: ";
  return rxGetFromChar(ptr, "");
}

extern "C" SEXP rxStateNames(char *ptr) {
  // Rcout << "State: ";
  return rxGetFromChar(ptr, "state");
}

extern "C" SEXP rxStateIgnore(char *ptr) {
  return rxGetFromChar(ptr, "state.ignore");
}

extern "C" SEXP rxLhsNames(char *ptr) {
  // Rcout << "Lhs: ";
  return rxGetFromChar(ptr, "lhs");
}

extern "C" SEXP rxParamNames(char *ptr) {
  // Rcout << "Param: ";
  return rxGetFromChar(ptr, "params");
}

extern "C" int rxIsCurrentC(SEXP obj) {
  RObject robj = as<RObject>(obj);
  if (robj.isNULL()) return 0;
  bool ret = rxIsCurrent(robj);
  if (ret) return 1;
  return 0;
}

extern "C" int Rcat(char *msg) {
  std::string str(msg);
  Rcpp::Function msgF("message");
  msgF(str, _["appendLF"]=false);
  return 1;
}

int isRstudioI = 0;

//[[Rcpp::export]]
SEXP setRstudio(bool isRstudio=false){
  if (isRstudio) isRstudioI=1;
  else isRstudioI=0;
  return wrap(isRstudioI);
}

extern "C" int isRstudio(){
  return isRstudioI;
}

int isProgSupportedI = 1;

//[[Rcpp::export]]
SEXP setProgSupported(int isSupported=1){
  isProgSupportedI=isSupported;
  return wrap(isProgSupportedI);
}

extern "C" int isProgSupported() {
  return isProgSupportedI;
}

//[[Rcpp::export]]
SEXP getProgSupported(){
  return wrap(isProgSupportedI);
}
//[[Rcpp::export]]
List rxUpdateTrans_(List ret, std::string prefix, std::string libName){
  CharacterVector oldTrans = asCv(ret["trans"], "ret[\"trans\"]");
  CharacterVector newLst(22);
  CharacterVector newNme(22);
  newNme[0] ="lib.name";
  newLst[0] = libName;

  newNme[1] = "jac";
  newLst[1] = asStr(oldTrans[1], "oldTrans[1]");

  newNme[2] = "prefix";
  newLst[2] = prefix;

  newNme[3] = "dydt";
  newLst[3] = prefix + "dydt";

  newNme[4] = "calc_jac";
  newLst[4] = prefix + "calc_jac";

  newNme[5] = "calc_lhs";
  newLst[5] = prefix + "calc_lhs";

  newNme[6] = "model_vars";
  newLst[6] = prefix + "model_vars";

  newNme[7] = "theta";
  newLst[7] = prefix + "theta";

  newNme[8]="inis";
  newLst[8]= prefix + "inis";

  newNme[9]="dydt_lsoda";
  newLst[9]= prefix + "dydt_lsoda";

  newNme[10]="calc_jac_lsoda";
  newLst[10]= prefix + "calc_jac_lsoda";

  newNme[11]= "ode_solver_solvedata";
  newLst[11]= prefix + "ode_solver_solvedata";

  newNme[12] = "ode_solver_get_solvedata";
  newLst[12] = prefix+"ode_solver_get_solvedata";

  newNme[13]= "dydt_liblsoda";
  newLst[13]= prefix + "dydt_liblsoda";

  newNme[14]="F";
  newLst[14]= prefix + "F";

  newNme[15] ="Lag";
  newLst[15] = prefix + "Lag";

  newNme[16]= "Rate";
  newLst[16] = prefix + "Rate";

  newNme[17] ="Dur";
  newLst[17] = prefix + "Dur";

  newNme[18] = "mtime";
  newLst[18] = prefix + "mtime";

  newNme[19] = "assignFuns";
  newLst[19] = prefix + "assignFuns";

  newNme[20] = "ME";
  newLst[20] = prefix + "ME";

  newNme[21] = "IndF";
  newLst[21]= prefix + "IndF";

  newLst.attr("names") = newNme;

  ret[3] = newLst;

  return(ret);
}

//[[Rcpp::export]]
List dropUnitsRxSolve(List x){
  List ret;
  if (rxIs(x, "rxSolve")){
    ret = clone(x);
    for (int j = (int)ret.size(); j--;){
      if (rxIs(ret[j],"units")){
        RObject cur = ret[j];
        cur.attr("units") = R_NilValue;
        cur.attr("class") = R_NilValue;
      }
    }
  }
  return ret;
}

//' Silence some of rxode2's C/C++ messages
//'
//' @param silent can be 0L "noisy"  or 1L "silent"
//'
//' @keywords internal
//' @return TRUE; called for side effects
//' @export
//[[Rcpp::export]]
bool rxSetSilentErr(int silent){
  setSilentErr(silent);
  return true;
}

#undef MV

// ---- adjoint layout (rxSolve's setup; downstream pooled solves) ----
// base and sensitivity states of a model's ODE system.  The state list ends with
// the linCmt() block (nLin compartments and sensitivities, solved in closed
// form and not swept), then the block's carry states
static void rxAdjCountStates(SEXP mv, int &nBase, int &nSens, int &nLin) {
  CharacterVector st = VECTOR_ELT(mv, RxMv_state);
  int numLinSens, numLin, depotLin, nCarry = 0;
  getLinInfo(mv, numLinSens, numLin, depotLin);
  nLin = numLin + numLinSens;
  for (int i = 0; i < st.size(); ++i)
    if (strncmp(CHAR(st[i]), "rx__carry_", 10) == 0) nCarry++;
  const int nOde = st.size() - nLin - nCarry;
  nBase = 0;
  for (int i = 0; i < nOde; ++i)
    if (strncmp(CHAR(st[i]), "rx__sens_", 9) != 0) nBase++;
  nSens = nOde - nBase;
}

// lhs index of the first lhs of each block: fx, fp, df, jp, jy, DDE
// fxd/tau/dtau, dlag, drate, dx0 (-1: absent)
static void rxAdjBlockOffsets(CharacterVector &lhs, int *off) {
  static const char *const blk[11] = {"rx__adjFX_0_0__", "rx__adjFP_0_0__", "rx__adjdF_0_0__",
    "rx__adjJp_0_0_0__", "rx__adjJy_0_0_0__", "rx__adjFXd_0_0__", "rx__adjTau_0_0__",
    "rx__adjDtau_0_0_0__", "rx__adjDlag_0_0__", "rx__adjDrate_0_0__", "rx__adjDx0_0_0__"};
  for (int k = 0; k < 11; ++k) off[k] = -1;
  for (int i = 0; i < lhs.size(); ++i)
    for (int k = 0; k < 11; ++k)
      if (off[k] < 0 && strcmp(CHAR(lhs[i]), blk[k]) == 0) off[k] = i;
}

// No F_X/F_p lhs (or no ODE state).  A malformed expansion (rx__sens_* output
// slots without the F_X/F_p lhs) would leave the slots at zero.  A plain model
// may run forward-only (1) on the explicit/multistep adjoint variants; the
// implicit/Rosenbrock/CVODES ones size their factorization from the expansion (2).
static int rxAdjNoExpansion(int method, int nSens, int nBase, int *why) {
  const bool stiffAdj = method == 213 || method == 221 || (method >= 231 && method <= 238);
  if (nSens <= 0 && nBase > 0 && !stiffAdj) return 1;
  if (why) *why = nBase <= 0 ? 1 : (nSens > 0 ? 2 : 3);
  return 2;
}

// No output slots (.rxAdjointExpand(slots = FALSE)): only the seeded sweep
// (.rxAdjointSeeded()) reads it; np from the F_p block, or -1 (refused) for the
// adjoints with no seeded sweep
static int rxAdjSlotlessNp(int method, CharacterVector &lhs, int *why) {
  if (method == 208) {
    if (why) *why = 3;
    return -1;
  }
  int np = 0;
  for (int i = 0; i < lhs.size(); ++i)
    if (strncmp(CHAR(lhs[i]), "rx__adjFP_0_", 12) == 0) np++;
  return np;
}

// An expansion without the dense F_X/F_p lhs (.rxAdjointExpand(jac = FALSE)) carries
// the marker rx__adjVjp_<np>__: its np, or -1 when there is none.  Only a seeded engine
// that reverses it through the VJP companion runs it: the stiff, liblsoda and other
// dense adjoints refuse it (why 3), as does a model with output slots (why 2).
static int rxAdjVjpNp(CharacterVector &lhs) {
  for (int i = 0; i < lhs.size(); ++i) {
    const char *s = CHAR(lhs[i]);
    int k = 0;
    if (strncmp(s, "rx__adjVjp_", 11) == 0 && sscanf(s + 11, "%d", &k) == 1) return k;
  }
  return -1;
}
// The marker's second number (rx__adjVjp_<np>_<mask>__): every derivative block is a row set of the Jacobian
// companion instead of lhs; the mask says which dose / initial-condition blocks exist (bit 0 dF, 1 dlag, 2 drate,
// 3 dx0).  -1: a marker without it
static int rxAdjSpMask(CharacterVector &lhs) {
  for (int i = 0; i < lhs.size(); ++i) {
    const char *s = CHAR(lhs[i]);
    int k = 0, m = 0;
    if (strncmp(s, "rx__adjVjp_", 11) == 0 && sscanf(s + 11, "%d_%d", &k, &m) == 2) return m;
  }
  return -1;
}
extern "C" int rxAdjJacGet(t_dydt *fn, int *nComp, const int **row, const int **col);
static bool rxAdjDenseOnly(int method) {
  if (method == 202) {   // liblsodaadj reverses it through a registered Jacobian companion
    t_dydt fn; int n; const int *r, *c;
    return rxAdjJacGet(&fn, &n, &r, &c) <= 0;
  }
  // ros4s (213) and radauiia5s (236) read their derivative tables from the companion (mask bit 4); the other
  // stiff one-step methods still need the dense lhs
  return method == 221 || (method >= 231 && method <= 238 && method != 236) || method == 208;
}
// a VJP companion model the method cannot run: 1 (why filled) or 0
static int rxAdjVjpRefused(int method, int nBase, int nSens, int *why) {
  if (!rxAdjDenseOnly(method) && nBase > 0 && nSens == 0) return 0;
  if (why) *why = nBase <= 0 ? 1 : (nSens != 0 ? 2 : 3);
  return 1;
}

// the number of time rows after the dlag block (the marker rx__adjTime_<n>__ of .rxAdjointExpand()); 0: none
int rxAdjTimeRows(CharacterVector &lhs) {
  int n = 0;
  for (int i = lhs.size(); i-- > 0;)
    if (strncmp(CHAR(lhs[i]), "rx__adjTime_", 12) == 0) return sscanf(CHAR(lhs[i]) + 12, "%d", &n) == 1 ? n : 0;
  return 0;
}
// companion-carried blocks: offsets past the lhs; 0 (filled) or 2 (refused)
static int rxAdjCompanionLayout(int method, int mask, int nLhs, int nBase, int np, int nTime, int *lay, int *why) {
  // liblsodaadj, and the one-step discrete-adjoint methods (src/rk4s.cpp) that read the companion the same way
  if (method != 202 && method != 0 && !(method >= 200 && !rxAdjDenseOnly(method))) { if (why) *why = 3; return 2; }
  if (method != 202 && method != 0) {   // a one-step method without a registered Jacobian companion has nothing to read
    t_dydt _fn; int _n; const int *_r, *_c;
    if (rxAdjJacGet(&_fn, &_n, &_r, &_c) <= 0) { if (why) *why = 3; return 2; }
  }
  static const int _slot[4] = {5, 11, 12, 15};
  int _o = nLhs;
  lay[3] = _o; _o += nBase * nBase;
  lay[4] = _o; _o += nBase * np;
  for (int b = 0; b < 4; ++b) {
    if (!(mask & (1 << b))) continue;
    lay[_slot[b]] = _o;
    _o += (b == 2 ? 2 : 1) * nBase * np + (b == 1 ? nTime : 0);   // (drate: rate() and dur() rows)
  }
  // bit 4: the stiff one-step methods' dJ/dtheta (nBase^2 np) and dJ/dy (nBase^3) blocks
  if (mask & 16) { lay[6] = _o; _o += nBase * nBase * np; lay[7] = _o; _o += nBase * nBase * nBase; }
  lay[0] = 2;
  return 0;
}
// np of a vjp expansion (no fx/fp blocks); -1 otherwise
static int rxAdjVjpNpIf(const int *off, CharacterVector &lhs) {
  if (off[0] >= 0 || off[1] >= 0) return -1;
  return rxAdjVjpNp(lhs);
}
// the parameter count: vjp, forward-sensitivity states or slotless
static int rxAdjLayoutNp(int npVjp, int nSens, int nBase, int method, CharacterVector &lhs, int *why) {
  if (npVjp >= 0) return npVjp;
  if (nSens > 0) return nSens / nBase;
  return rxAdjSlotlessNp(method, lhs, why);
}
// a vjp expansion with companion-carried blocks fills their layout; otherwise 0
static int rxAdjVjpCompanion(int npVjp, int method, CharacterVector &lhs, int nBase, int np, int *lay, int *why) {
  if (npVjp < 0) return 0;
  const int mask = rxAdjSpMask(lhs);
  if ((method == 213 || method == 236) && (mask < 0 || !(mask & 16))) {   // needs dJ/dtheta, dJ/dy
    if (why) *why = 3;
    return 2;
  }
  if (mask < 0) return 0;
  return rxAdjCompanionLayout(method, mask, (int)lhs.size(), nBase, np, rxAdjTimeRows(lhs), lay, why);
}

// a composite's stiff secondary that reads dJ/dtheta, dJ/dy (ros4s 213, radauiia5s 236) on a companion-only
// expansion that lacks them: refused (rc 2, why 3), else rc
static int rxAdjSecondaryRefuse(SEXP mv, int stiff2, int rc, int *why) {
  if (rc != 0 || (stiff2 != 213 && stiff2 != 236)) return rc;
  CharacterVector _lhs = VECTOR_ELT(mv, RxMv_lhs);
  int _off[11];
  rxAdjBlockOffsets(_lhs, _off);
  if (rxAdjVjpNpIf(_off, _lhs) < 0) return rc;
  const int _mask = rxAdjSpMask(_lhs);
  if (_mask >= 0 && (_mask & 16)) return rc;
  *why = 3;
  return 2;
}

// the bits that the lhs adds to lay[0]: + 32 with time rows after the dlag block (at dlagOff); the marker of tangent
// states (.rxAdjointExpand()): + 4, and + 8 in a model without f(), alag(), rate() and dur(), + 16 in one with an eta
// in one of those (the etas are the last parameters then)
static int rxAdjLhsMarks(CharacterVector &lhs, int dlagOff) {
  const int ret = dlagOff >= 0 && rxAdjTimeRows(lhs) > 0 ? 32 : 0;
  for (int i = lhs.size(); i-- > 0;) {
    if (strncmp(CHAR(lhs[i]), "rx__adjTan", 10) != 0) continue;
    const char *kind = CHAR(lhs[i]) + 10;
    return ret | (strcmp(kind, "Plain__") == 0 ? 12 : strcmp(kind, "Eta__") == 0 ? 20 : 4);
  }
  return ret;
}

// Scans a model's states and lhs for the adjoint expansion (.rxAdjointExpand).
// lay[0..15] = adjoint (1, or 2 with companion-carried blocks; + 4, 8, 16 with tangents and + 32 with time rows, see
// below), nBase, np,
// fxOff, fpOff, dfOff, jpOff, jyOff, fxdOff,
// tauOff, dtauOff, dlagOff, drateOff, sensOff, method, dx0Off.  Returns 0 (layout
// filled), 1 (no expansion: forward-only) or 2 (refused; why: 1 no ODE state,
// 2 sensitivity states without the Jacobian lhs, 3 a method that needs the
// expansion or cannot run this one).
static int rxode2AdjLayout0(SEXP mv, int method, int *lay, int *why) {
  CharacterVector _adjLhs = VECTOR_ELT(mv, RxMv_lhs);
  for (int i = 0; i < RXADJ_LAY_N; ++i) lay[i] = -1;
  lay[0] = 0; lay[14] = method;
  int _nBase, _nSens, _nLin, _off[11];
  rxAdjCountStates(mv, _nBase, _nSens, _nLin);
  rxAdjBlockOffsets(_adjLhs, _off);
  const int _npVjp = rxAdjVjpNpIf(_off, _adjLhs);
  if (_npVjp >= 0 && rxAdjVjpRefused(method, _nBase, _nSens, why)) return 2;
  if (_npVjp < 0 && (_off[0] < 0 || _off[1] < 0 || _nBase <= 0)) {
    return rxAdjNoExpansion(method, _nSens, _nBase + _nLin, why);
  }
  const int _np = rxAdjLayoutNp(_npVjp, _nSens, _nBase, method, _adjLhs, why);
  if (_np < 0) return 2;
  lay[0] = 1; lay[1] = _nBase; lay[2] = _np;
  for (int k = 0; k < 10; ++k) lay[3 + k] = _off[k];
  lay[13] = _nBase; lay[15] = _off[10];
  // companion-carried blocks: offsets past the lhs (liblsodaadj fills a stand-in buffer from the companion;
  // method 0: a caller that only asks for the layout), adjoint = 2
  const int rc = rxAdjVjpCompanion(_npVjp, method, _adjLhs, _nBase, _np, lay, why);
  if (rc == 0) lay[0] |= rxAdjLhsMarks(_adjLhs, lay[11]);
  return rc;
}

// downstream C entry point: no C++ exception crosses it
extern "C" int rxode2AdjLayout(SEXP mv, int method, int *lay) {
  try {
    return rxode2AdjLayout0(mv, method, lay, NULL);
  } catch (...) {
    return 2;
  }
}

// op's adjoint layout and method in rxode2AdjLayout's format, and back
extern "C" void rxAdjLayGet(const rx_solving_options *op, int *lay) {
  const int cur[RXADJ_LAY_N] = {op->adjoint, op->adjNbase, op->adjNp, op->adjFxOff, op->adjFpOff,
                                op->adjDfOff, op->adjJpOff, op->adjJyOff, op->adjFxdOff, op->adjTauOff,
                                op->adjDtauOff, op->adjDlagOff, op->adjDrateOff, op->adjSensOff, op->stiff,
                                op->adjDx0Off};
  for (int i = 0; i < RXADJ_LAY_N; ++i) lay[i] = cur[i];
}
extern "C" void rxAdjLaySet(rx_solving_options *op, const int *lay) {
  op->adjoint = lay[0]; op->adjNbase = lay[1]; op->adjNp = lay[2]; op->adjFxOff = lay[3];
  op->adjFpOff = lay[4]; op->adjDfOff = lay[5]; op->adjJpOff = lay[6]; op->adjJyOff = lay[7];
  op->adjFxdOff = lay[8]; op->adjTauOff = lay[9]; op->adjDtauOff = lay[10];
  op->adjDlagOff = lay[11]; op->adjDrateOff = lay[12]; op->adjSensOff = lay[13]; op->stiff = lay[14];
  op->adjDx0Off = lay[15];
}
extern "C" int rk4sAdjTlsLaySwap(const rx_solving_options *op, int *lay);
// Exchange lay (rxode2AdjLayout's format) with op's adjoint layout and method: a
// second call with the same array restores op.  op->stiff2 (a composite's
// secondary method) is not part of the layout and is left as it is.  On a thread
// with its own adjoint state (rxode2AdjTlsBegin) the exchange is with that
// thread's layout, and op is not touched.
extern "C" void rxode2AdjLayoutSwap(rx_solving_options *op, int *lay) {
  if (rk4sAdjTlsLaySwap(op, lay)) return;
  int cur[RXADJ_LAY_N];
  rxAdjLayGet(op, cur);
  rxAdjLaySet(op, lay);
  for (int i = 0; i < RXADJ_LAY_N; ++i) lay[i] = cur[i];
}

// does the model carry the rx__sens_* output slots of the full-trajectory expansion?
static bool rxAdjHasSlots(SEXP mv) {
  CharacterVector st = VECTOR_ELT(mv, RxMv_state);
  for (int i = 0; i < st.size(); ++i)
    if (strncmp(CHAR(st[i]), "rx__sens_", 9) == 0) return true;
  return false;
}
// Test hook: the layout of a model (rxModelVars) for a method code; list(rc, lay, why)
extern "C" SEXP _rxode2_rxAdjLayoutOf(SEXP mv, SEXP methodS) {
  int lay[RXADJ_LAY_N], why = 0;
  const int rc = rxode2AdjLayout0(mv, Rf_asInteger(methodS), lay, &why);
  rxProtect pr;
  SEXP r = pr.protect(Rf_allocVector(VECSXP, 3)), nm = pr.protect(Rf_allocVector(STRSXP, 3));
  SET_VECTOR_ELT(r, 0, pr.protect(Rf_ScalarInteger(rc)));
  SEXP l = pr.protect(Rf_allocVector(INTSXP, RXADJ_LAY_N));
  std::copy(lay, lay + RXADJ_LAY_N, INTEGER(l));
  SET_VECTOR_ELT(r, 1, l);
  SET_VECTOR_ELT(r, 2, pr.protect(Rf_ScalarInteger(why)));
  SET_STRING_ELT(nm, 0, Rf_mkChar("rc")); SET_STRING_ELT(nm, 1, Rf_mkChar("lay")); SET_STRING_ELT(nm, 2, Rf_mkChar("why"));
  Rf_setAttrib(r, R_NamesSymbol, nm);
  return r;
}
