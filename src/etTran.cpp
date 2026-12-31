// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
//#undef NDEBUG
#define USE_FC_LEN_T
#define STRICT_R_HEADERS

#include <Rcpp.h>
#include <algorithm>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <unordered_map>
#include <climits>
#include <regex>
#include <set>
#include <deque>
#include <map>
#include <string>
#include <utility>
#include "../inst/include/rxode2parse.h"
#include "../inst/include/rxode2EventTranslate.h"
#include "timsort.h"
#include "strncmpi.h"
#include "../inst/include/needSortDefines.h"
#define SORT gfx::timsort

#define min2( a , b )  ( (a) < (b) ? (a) : (b) )
#define max2( a , b )  ( (a) > (b) ? (a) : (b) )


#define _(String) (String)

using namespace Rcpp;
#define rxIsNumIntLgl rx2parseIsNumIntLgl
#define rxIsFactor rx2parseIsFactor
#define rxIsChar rx2parseIsChar
#define rxIsInt rx2parseIsInt
#define rxIsNumInt rx2parseIsNumInt
#define asIv rx2parseAsIv
#define asBool rx2parseAsBool
#define asCv rx2parseAsCv

extern int fastFactorDataHasNa;

// the number of threads rxode2 itself is set to (src/forder.cpp)
extern "C" int getRxThreads(const int64_t n, const bool throttle);

SEXP convertId_(SEXP x);

// The first ten of `rows`, then "... (N more)", for a message naming rows
static std::string etRowList(const std::vector<int> &rows) {
  std::string ret;
  size_t n = rows.size() < 10 ? rows.size() : 10;
  for (size_t k = 0; k < n; ++k) {
    if (k > 0) ret += ", ";
    ret += std::to_string(rows[k]);
  }
  if (rows.size() > 10) {
    ret += ", ... (" + std::to_string(rows.size() - 10) + " more)";
  }
  return ret;
}

// A rate or duration that is dose information, as the no-EVID-column path reads
// it: positive, or modeled (-1, -2).  A NaN, 0 or other negative value is none.
// An integer rxModelVars element looked up by name; 0 when absent or not integer
static inline IntegerVector mvIntByName(List &mv, const char *name) {
  SEXP nm = Rf_getAttrib(mv, R_NamesSymbol);
  for (R_xlen_t i = 0; i < Rf_xlength(nm); ++i) {
    if (!strcmp(CHAR(STRING_ELT(nm, i)), name)) {
      SEXP cur = VECTOR_ELT(mv, i);
      if (TYPEOF(cur) == INTSXP) return clone(as<IntegerVector>(cur));
      break;
    }
  }
  return IntegerVector::create(0);
}

static inline bool etTransitDoseCmt(const IntegerVector &v, int cmt) {
  for (R_xlen_t i = 0; i < v.size(); ++i) {
    if (v[i] == cmt) return true;
  }
  return false;
}

// a plain bolus into a transitDose() compartment is a phantom dose: the
// record's amount drives transit(), but is not added to the state
static inline int etTransitDoseFlg(const IntegerVector &v, int flg, int rateI, int cmt) {
  if (flg == 1 && rateI == 0 && cmt > 0 && etTransitDoseCmt(v, cmt)) return EVID0_PHANTOM;
  return flg;
}

static inline bool etRateDurIsDose(double x) {
  return x > 0.0 || x == -1.0 || x == -2.0;
}

// The columns that say what a record is, and how etTrans() reads them.  Shared
// by etTrans() and etTransEvid(), so the two cannot disagree.
struct etRecordCols {
  // hasEvid: an EVID column, or an MDV one standing in for it (evidIsMDV)
  // hasMethod: the EVID of a deSolve-style METHOD column, used without either
  bool hasEvid = false, evidIsMDV = false, hasMethod = false, hasMdv = false, hasDv = false,
    hasAmt = false, hasRate = false, hasDur = false, hasSs = false,
    hasIi = false, hasCmt = false;
  IntegerVector evid, mdv, ss, cmt;
  NumericVector dv, amt, rate, dur, ii;

  double amount(int i) const { return hasAmt ? amt[i] : 0.0; }
  // a negative CMT turns a compartment off
  bool cmtOff(int i) const {
    return hasCmt && !IntegerVector::is_na(cmt[i]) && cmt[i] < 0;
  }
  bool rateDose(int i) const { return hasRate && etRateDurIsDose(rate[i]); }
  bool durDose(int i) const { return hasDur && etRateDurIsDose(dur[i]); }

  // An observation with no DV but a dose amount is read as that dose; its MDV,
  // if any, describes the observation it is not.  A NaN DV is a value, a NaN
  // AMT is missing.
  bool obsAmtDose(int i) const {
    double a = amount(i);
    return hasEvid && evid[i] == 0 && hasDv && ISNA(dv[i]) && !ISNAN(a) &&
      a != 0.0 && !(hasMdv && mdv[i] == 1) && !cmtOff(i);
  }
  // A missing MDV standing in for the EVID is a dose, unless it has a zero
  // amount and no rate or duration: then there is nothing to dose and it is
  // EVID 2.  A negative CMT is left alone.
  bool mdvMissing(int i) const {
    return evidIsMDV && IntegerVector::is_na(evid[i]) && !cmtOff(i);
  }
  bool mdvNaNoDose(int i) const {
    return mdvMissing(i) && hasAmt && amount(i) == 0.0 && !rateDose(i) && !durDose(i);
  }
  // Read as EVID 1 (so its rate or duration is read) with a nonzero amount or
  // as a steady-state constant infusion; other doses keep the missing-EVID
  // reading.
  bool mdvNaDose(int i) const {
    if (!mdvMissing(i) || mdvNaNoDose(i)) return false;
    double a = amount(i), cii = hasIi && !ISNA(ii[i]) ? ii[i] : 0.0;
    return (hasAmt && !ISNAN(a) && a != 0.0) ||
      (a == 0.0 && rateDose(i) && hasSs && ss[i] == 1 && cii == 0);
  }
  // MDV 1 with a zero amount is not a dose
  bool mdvNoDose(int i, int evidRow) const {
    return evidIsMDV && evidRow == 1 && amount(i) == 0 && !mdvNaDose(i);
  }
  // an observation record without an observation: MDV 1, or no DV and no amount
  bool obsMissing(int i) const {
    if (hasMdv && mdv[i] == 1) return true;
    return hasDv && ISNA(dv[i]) && (!hasAmt || ISNAN(amt[i]) || amt[i] == 0);
  }
  // without an EVID, a record is a dose when it has an amount, rate or duration
  bool plainObs(int i) const {
    double a = amount(i);
    return !rateDose(i) && !durDose(i) && (ISNA(a) || a == 0.0);
  }
  // the EVID a record is read as: 0 only for an observation, 1 for a dose
  int read(int i) const {
    int ev;
    if (hasMethod) {
      ev = IntegerVector::is_na(evid[i]) ? 0 : evid[i];
    } else if (!hasEvid) {
      ev = plainObs(i) ? 0 : 1;
    } else {
      ev = (obsAmtDose(i) || mdvNaDose(i)) ? 1 : (mdvNaNoDose(i) ? 2 : evid[i]);
      if (mdvNoDose(i, ev)) ev = 2;
      if (IntegerVector::is_na(ev)) ev = evidIsMDV ? 1 : 0;
    }
    return (ev == 0 && (cmtOff(i) || obsMissing(i))) ? 2 : ev;
  }
};

// as<IntegerVector>() maps a value in (-1, 0) to 0 and one below INT_MIN to
// NA; keep it negative so the row loop rejects it like any negative 'addl'/'ss'.
static inline void etKeepNegative(IntegerVector &out, SEXP in) {
  if (TYPEOF(in) != REALSXP) return;
  double *x = REAL(in);
  for (R_xlen_t j = 0; j < out.size(); ++j) {
    if (x[j] < 0.0 && (out[j] == 0 || out[j] == NA_INTEGER)) out[j] = -1;
  }
}

static inline bool rxIsNumInt(RObject obj) {
  int type = obj.sexp_type();
  if (type == REALSXP || type == 13) {
    return (!obj.hasAttribute("dim"));
  }
  return false;
}

static inline CharacterVector asCv(SEXP in, const char *what) {
  int type = TYPEOF(in);
  if (type != STRSXP){
    REprintf("'%s'\n", what);
    Rcpp::print(in);
#ifdef asError
    REprintf(_("'%s' needs to be a vector of strings"), what);
    abort();
#else
    Rcpp::stop(_("'%s' needs to be a vector of strings"), what);
#endif
  }
  return as<CharacterVector>(in);
}

static inline bool rxIsNumIntLgl(RObject obj) {
  int type = obj.sexp_type();
  if (type == REALSXP || type == INTSXP || type == LGLSXP) {
    return (!obj.hasAttribute("dim"));
  }
  return false;
}

static inline bool rxIsFactor(RObject obj) {
  return !Rf_isNull(Rf_getAttrib(as<SEXP>(obj), R_LevelsSymbol));
}

static inline bool rxIsChar(RObject obj) {
  int type = obj.sexp_type();
  if (type == STRSXP) {
    return (!obj.hasAttribute("dim"));
  }
  return false;
}

static inline bool rxIsInt(RObject obj) {
  if (obj.sexp_type() == 13) {
    return (!obj.hasAttribute("dim"));
  }
  return false;
}

static inline IntegerVector asIv(SEXP in, const char* what) {
  int type = TYPEOF(in);
  if (type != INTSXP && type != REALSXP) {
    REprintf("'%s':\n", what);
    Rcpp::print(in);
#ifdef asError
    REprintf(_("'%s' needs to be a integer vector"), what);
    abort();
#else
    Rcpp::stop(_("'%s' needs to be a integer vector"), what);
#endif
  }
  return as<IntegerVector>(in);
}

static inline bool asBool(SEXP in, const char *what) {
  int type = TYPEOF(in);
  if (Rf_length(in) != 1 && type != LGLSXP){
    REprintf("'%s'\n", what);
    Rcpp::print(in);
#ifdef asError
    REprintf(_("'%s' needs to be a boolean"), what);
    abort();
#else
    Rcpp::stop(_("'%s' needs to be a boolean"), what);
#endif
  }
  return as<bool>(in);
}

Function getRxFn(std::string name);

Environment rxode2env();

IntegerVector convertDvid_(SEXP inCmt, int maxDvid=0){
  IntegerVector id = asIv(inCmt, "inCmt");
  IntegerVector udvid = sort_unique(id);
  if (udvid.size() == 0) {
    return id;  // nothing to convert; preserves the empty/zero-row case
  }
  int mDvid = udvid[udvid.size()-1];
  if (mDvid > maxDvid) {
    return Rcpp::match(id, udvid);
  }
  return id;
}

// Index of the model parameter `par` in the string-comparison table, or -1;
// exact, since the model can compare case-distinct parameters (lvl, Lvl)
static inline int getStrCmpParamIndex(CharacterVector strCmpNames,
                                      std::string par) {
  for (int i = 0; i < strCmpNames.size(); ++i) {
    if (as<std::string>(strCmpNames[i]) == par) {
      return i;
    }
  }
  return -1;
}

static inline SEXP refactorStrCmpCovariate(SEXP cur, CharacterVector modelLevels) {
  Function asCharacter("as.character", R_BaseNamespace);
  Function factor2("factor", R_BaseNamespace);
  CharacterVector curChr = as<CharacterVector>(asCharacter(cur));
  std::vector<std::string> levels;
  levels.reserve(modelLevels.size() + curChr.size());
  for (int i = 0; i < modelLevels.size(); ++i) {
    levels.push_back(as<std::string>(modelLevels[i]));
  }
  for (int i = 0; i < curChr.size(); ++i) {
    if (curChr[i] == NA_STRING) continue;
    std::string val = as<std::string>(curChr[i]);
    if (std::find(levels.begin(), levels.end(), val) == levels.end()) {
      levels.push_back(val);
    }
  }
  CharacterVector fullLevels(levels.size());
  for (size_t i = 0; i < levels.size(); ++i) {
    fullLevels[i] = levels[i];
  }
  return factor2(curChr, _["levels"] = fullLevels);
}

// Set by rxSolve around its etTrans passes without the 'iCov' it solves with
bool rxEtTransStrCmpQuiet = false;
// Parameters rxSolve's 'params' gives as character or factor columns; etTrans
// does not warn that no data column was matched to them
std::vector<std::string> rxEtTransStrCmpParams;

// Warn for each model literal compared to `name` that no data value has
// (the comparison then never matches); `cur` is the re-leveled factor.
static inline void warnStrCmpMissingLevels(SEXP cur, CharacterVector modelLevels,
                                           std::string name) {
  if (rxEtTransStrCmpQuiet) return;
  int nLvl = modelLevels.size();
  std::vector<bool> seen(nLvl, false);
  int *codes = INTEGER(cur);
  R_xlen_t n = Rf_xlength(cur);
  for (R_xlen_t k = 0; k < n; ++k) {
    int c = codes[k];
    if (c != NA_INTEGER && c >= 1 && c <= nLvl) seen[c - 1] = true;
  }
  for (int k = 0; k < nLvl; ++k) {
    if (!seen[k]) {
      Rf_warningcall(R_NilValue,
                     _("'%s' is compared to \"%s\", which is not in the data, so it never matches"),
                     name.c_str(), CHAR(STRING_ELT(modelLevels, k)));
    }
  }
}

// Warn for each string-compared model parameter that no character or factor
// data column was re-leveled for; the comparison then uses positional codes.
static inline void warnStrCmpNotReleveled(CharacterVector strCmpNames,
                                          std::vector<bool> &releveled,
                                          CharacterVector pars) {
  if (rxEtTransStrCmpQuiet) return;
  for (int k = 0; k < strCmpNames.size(); ++k) {
    if (releveled[k]) continue;
    std::string nm = as<std::string>(strCmpNames[k]);
    if (std::find(rxEtTransStrCmpParams.begin(), rxEtTransStrCmpParams.end(), nm) !=
        rxEtTransStrCmpParams.end()) continue;
    for (int j = 0; j < pars.size(); ++j) {
      if (nm == as<std::string>(pars[j])) {
        Rf_warningcall(R_NilValue,
                       _("'%s' is compared to strings, but no character or factor data column was matched to it; the comparison uses its value as a level code"),
                       nm.c_str());
        break;
      }
    }
  }
}

// A character or factor 'params' column read by the model parameter `par`,
// converted as etTrans() converts a data column: re-leveled to the model's
// string literals when `par` is compared to strings, otherwise a factor
SEXP rxStrCmpParamCol(SEXP cur, List mv, std::string par) {
  List strCmpParams = mv[RxMv_strCmpParams];
  CharacterVector strCmpParamNames = strCmpParams.names();
  int strCmpIdx = getStrCmpParamIndex(strCmpParamNames, par);
  if (strCmpIdx != -1) {
    CharacterVector modelLevels = Rf_getAttrib(strCmpParams[strCmpIdx], R_LevelsSymbol);
    RObject ret = refactorStrCmpCovariate(cur, modelLevels);
    warnStrCmpMissingLevels(ret, modelLevels, par);
    return ret;
  }
  if (TYPEOF(cur) == STRSXP) return convertId_(cur);
  return cur;
}

/*
 * Get the linear compartment information from the model variables
 *
 * @param mv The model variables list
 *
 * @param numLinSens The number of linear sensitivity compartments in
 * the model, will be assigned
 *
 * @param numLin The number of linear compartments in the model
 *
 * @param depotLin If the solved linear model has a depot compartment
 *
 * @return None, but the values are assigned to the input variables
 */
void getLinInfo(List mv, int &numLinSens,
                int &numLin, int &depotLin) {
  IntegerVector flags = mv[RxMv_flags];
  int linCmtFlg = flags[RxMvFlag_linCmtFlg];
  // numSens*100+nLin*10 + depot
  numLinSens = std::floor(linCmtFlg/100);
  numLin = std::floor((linCmtFlg - numLinSens*100)/10);
  depotLin = std::floor((linCmtFlg - numLinSens*100- numLin*10));
}

// The sensitivity compartments of the model last translated: the data's compartment numbers past the model's are
// shifted past them (getCmtNum()), which a warning about such a dose undoes to name the user's number.
int rxEtSensShift = 0;
// The linCmt() carry states (flag linCmtCarry) end the state list after the
// linCmt() sensitivities; compartment numbering counts them with those.
static inline int getLinCarryN(List mv) {
  IntegerVector flags = mv[RxMv_flags];
  return flags.size() > RxMvFlag_linCmtCarry ? flags[RxMvFlag_linCmtCarry] : 0;
}

// Sets rxEtSensShift for model mv; rxSolve() calls it because a translation
// served from the cache (.rxEtTransCached, R/etTran.R) does not run etTrans()
void rxEtSetSensShift(List mv) {
  rxEtSensShift = Rf_length(mv[RxMv_sens]) + getLinCarryN(mv);
}

//' Get the Linear Compartment Information based on the model variables
//'
//' @param obj The model variables object
//'
//' @return A named integer vector with the linear sensitivity compartments.
//'
//' @noRd
//[[Rcpp::export]]
IntegerVector getLinInfo_(List mv) {
  int numLinSens, numLin, depotLin;
  getLinInfo(mv, numLinSens,
             numLin, depotLin);
  return IntegerVector::create(_["numLinSens"] = numLinSens,
                               _["numLin"] = numLin,
                               _["depotLin"] = depotLin);
}

/*
 * Get the compartment number, adjusting for linear solved systems
 *
 * This will swap cmt 1 with the depot and cmt 2 with the central when
 * an oral linear compartment is present in the model.
 *
 * This will also swap cmt 1 with the central compartment when a
 * linear compartment is present in the model
 *
 * @param cmt The compartment number provided with traditional NONMEM numbering
 *
 * @param numLin The number of linear compartments in the model
 *
 * @param numLinSens The number of linear sensitivity compartments in the model
 *
 * @param depotLin If the solved linear model has a depot compartment
 *
 * @param numCmt The number of compartments in the model (including linear and sensitivity)
 *
 * @param numSens The number of sensitivity compartments in the model
 *
 * @return The compartment number adjusted for linear solved systems
 */
int getCmtNum(int cmt, int numLin, int numLinSens, int depotLin, int numCmt,
              int numSens, int sens) {
  if (cmt == NA_INTEGER) return NA_INTEGER;
  if (cmt == 0) return 0;
  if (cmt < 0) {
    // The same rules apply for negative compartments (called recursively)
    return -getCmtNum(-cmt, numLin, numLinSens, depotLin, numCmt,
                      numSens, sens);
  }
  // With no linear compartments, the compartment number is the same
  int nODE = numCmt - numLin - numSens;
  if (numLin == 0 && depotLin == 0) {
    if (cmt > nODE) {
      // This is a DVID, so return it as is
      return cmt + numSens;
    } else {
      return cmt;
    }
  }
  // With a oral linear compartment:
  // 1. The depot is always the first compartment
  // 2. The central compartment is always the second compartment
  // 3. The non-senstivity ODE compartments are next, and shifted by 2.
  // 4. The peripheral compartments are next, and shifted by 2+the number of ODEs
  // 5. The ODE and linear sensitivites are the very last values
  //
  // But the actual ODEs/linCmt parameters are defined by:
  // 1. The ODE compartments
  // 2. The Senstivitiy ODE compartments
  // 3. The linear compartments
  // 4. The linear sensitivity compartments

  // This is similar to the linear compartment, but there is no depot.
  int numOff = 1 + depotLin;

  int nODEsens = numSens - numLinSens;


  // REprintf("cmt: %d, numLin: %d, numLinSens: %d, depotLin: %d, numCmt: %d, numSens: %d\n", cmt, numLin, numLinSens, depotLin, numCmt, numSens);

  // REprintf("\tnumOff: %d, nODEsens: %d, nODE: %d\n", numOff, nODEsens, nODE);

  if (cmt <= numOff) {
    // This pushes the 1 (and 2) compartment to true compartment in the middle
    // REprintf("\tcmt <= numOff\n");
    // REprintf("\treturn: %d\n", cmt+nODE+nODEsens);
    return cmt+nODE+nODEsens;
  }
  if (cmt <= numOff+nODE) {
    // This removes the offset for the ODE compartments
    return cmt-numOff;
  }
  // This is the peripharal compartments
  if (cmt <= nODE+numLin) {
    // This is the peripharal compartments
    // The input offset is cmt-nODE-numOff
    // The output is nODE+nODEsens+(cmt-nODE-numOff), which reduces to
    //return nODE+nODEsens+numOff+cmt-nODE-numOff;//numOff;
    return nODEsens+cmt;
  }
  if (sens) {
    // ODE sensitivities
    if (cmt <= nODE+numLin+nODEsens) {
      // This is the ODE sensitivities
      // The input offset is cmt-nODE-numLin
      // The output is nODE+(cmt-nODE-numLin)
      // which reduces to
      return cmt-numLin;
    }
    // Linear sensitivities, these should be the same compartments
    return cmt;
  }
  // Sensitivities are ignored, these are DVIDs instead
  int extra = cmt - nODE - numLin;
  return numCmt + extra;
}

//' Get the real compartment number based on NONMEM-style compartment
//' adjusting for linear solved systems.
//'
//' This export is mostly for testing purposes.
//'
//' @param cmt The compartment number provided with traditional NONMEM numbering
//'
//' @param mv The model variables list
//'
//' @return An integer vector with the real compartment numbers
//'
//' @noRd
//[[Rcpp::export]]
IntegerVector getCmtNum_(IntegerVector cmt, List mv, bool sens=true) {
  int numLinSens, numLin, depotLin;
  getLinInfo(mv, numLinSens,
             numLin, depotLin);
  int nCarry = getLinCarryN(mv);
  numLinSens += nCarry;
  IntegerVector ret(cmt.size());
  CharacterVector state = mv[RxMv_state];
  CharacterVector sensCV = mv[RxMv_sens];
  for (int i = cmt.size(); i--;){
    ret[i] = getCmtNum(cmt[i], numLin, numLinSens, depotLin,
                       state.size(), sensCV.size() + nCarry, sens);
  }
  return ret;
}

// Strip a leading "-" (a compartment turned off); true when there was one
static inline bool toCmtSplitNeg(std::string &cmt) {
  if (cmt.substr(0, 1) == "-") {
    cmt = cmt.substr(1, std::string::npos);
    return true;
  }
  return false;
}

// 1-based index of the last state named `name`, 0 when there is none
static inline int toCmtFindState(CharacterVector& state, const std::string &name) {
  for (int j = state.size(); j--;) {
    if (as<std::string>(state[j]) == name) return j + 1;
  }
  return 0;
}

static inline void toCmtStopNeg(const char *fmt, const std::string &cmt,
                                const IntegerVector& inId, const CharacterVector& idLvl,
                                int i) {
  stop(fmt, cmt.c_str(), CHAR(idLvl[((inId.size() == 0) ? 1 : inId[i])-1]), i+1);
}

static inline void toCmtAppendExtra(List &extraCmt, const std::string &cmt) {
  List tmpList(extraCmt.size()+1);
  for (int i = extraCmt.size(); i--;) tmpList[i] = extraCmt[i];
  tmpList[extraCmt.size()] = cmt;
  extraCmt = tmpList;
}

// state names followed by the extra (non-ODE) compartments
static inline CharacterVector toCmtNames(CharacterVector& state, List &extraCmt) {
  CharacterVector newCmt(state.size()+extraCmt.size());
  for (int j = state.size(); j--;) newCmt[j]=state[j];
  for (int j = extraCmt.size(); j--;)
    newCmt[j+state.size()] = as<std::string>(extraCmt[j]);
  return newCmt;
}

static inline IntegerVector toCmtFactor(RObject inCmt, CharacterVector& state,
                                        const IntegerVector& inId,
                                        const CharacterVector& idLvl) {
  List extraCmt;
  CharacterVector lvl = Rf_getAttrib(as<SEXP>(inCmt), R_LevelsSymbol);
  IntegerVector lvlI(lvl.size());
  int k = 0;
  for (int i = 0; i < lvlI.size(); i++){
    std::string curLvl = as<std::string>(lvl[i]);
    bool isNeg = toCmtSplitNeg(curLvl);
    int j = toCmtFindState(state, curLvl);
    if (j > 0) {
      lvlI[i] = isNeg ? -j : j;
    } else if (curLvl == "(default)" || curLvl == "(obs)"){
      lvlI[i] = 1;
    } else {
      k++;
      if (isNeg){
        toCmtStopNeg(_("negative compartments on non-ode 'cmt' (%s) does not make sense (id: %s, row: %d)"),
                     curLvl, inId, idLvl, i);
      }
      toCmtAppendExtra(extraCmt, curLvl);
      lvlI[i] = state.size() + k;
    }
  }
  IntegerVector cmtIn = IntegerVector(inCmt);
  IntegerVector ret(cmtIn.size());
  for (int j=ret.size(); j--;){
    if (IntegerVector::is_na(cmtIn[j])){
      ret[j] = NA_INTEGER;
    } else {
      ret[j] = lvlI[cmtIn[j]-1];
    }
  }
  ret.attr("cmtNames") = toCmtNames(state, extraCmt);
  return ret;
}

static inline void toCmtWarnDvid(std::vector<int> &warnDvid) {
  if (warnDvid.size() <= 1) return;
  std::string warn = "Undefined 'dvid' integer values in data: ";
  SORT(warnDvid.begin(), warnDvid.end());
  for (int i = 0; i < (int)(warnDvid.size()-1); i++){
    warn = warn + std::to_string(warnDvid[i]) + ", ";
  }
  warn = warn + std::to_string(warnDvid[warnDvid.size()-1]);
  Rf_warningcall(R_NilValue, "%s", warn.c_str());
}

// DVID to cmt; values that do not match become -9999
static inline IntegerVector toCmtDvid(RObject inCmt, CharacterVector& state,
                                      IntegerVector& curDvid) {
  Environment rx = rxode2env();
  IntegerVector in = convertDvid_(inCmt, curDvid.length());
  IntegerVector out(in.size());
  IntegerVector conv = curDvid;
  std::vector<int> warnDvid;
  std::vector<int> warnConvertDvid;
  std::string warnC = "'dvid' were not numbered 1, 2, etc\nThey were converted from->to:";
  IntegerVector cmtIn = IntegerVector(inCmt);
  for (int i = in.size(); i--;){
    if (in[i] != cmtIn[i] &&
        std::find(warnConvertDvid.begin(), warnConvertDvid.end(), in[i]) == warnConvertDvid.end()){
      warnConvertDvid.push_back(in[i]);
      warnC = warnC + " " + std::to_string(cmtIn[i]) + "->" + std::to_string(in[i]);
    }
    if (in[i] > 0 && in[i] <= conv.size()){
      int curConv = conv[in[i]-1];
      out[i] = (curConv > 0) ? curConv : curConv + state.size() + 1;
    } else {
      if (std::find(warnDvid.begin(), warnDvid.end(), in[i]) == warnDvid.end()){
        warnDvid.push_back(in[i]);
      }
      out[i] = -9999;
    }
  }
  toCmtWarnDvid(warnDvid);
  if (warnConvertDvid.size() > 0){
    Rf_warningcall(R_NilValue, "%s", warnC.c_str());
  }
  return out;
}

// 1-based index among the extra compartments named so far, 0 when none
static inline int toCmtFindExtra(List &extraCmt, int k, const std::string &name) {
  for (int j = k; j--;) {
    CharacterVector cur = extraCmt[j];
    if (as<std::string>(cur) == name) return j + 1;
  }
  return 0;
}

// One character compartment to its number, naming a new extra compartment
// when it is neither a state nor an extra compartment seen before
static inline int toCmtCharOne(std::string strCmt, CharacterVector& state,
                               List &extraCmt, int &k, int cmt1, bool isNa,
                               const IntegerVector& inId, const CharacterVector& idLvl,
                               int i) {
  bool isNeg = toCmtSplitNeg(strCmt);
  if (strCmt == "(default)" || strCmt == "(obs)" || isNa){
    return cmt1;
  }
  int j = toCmtFindState(state, strCmt);
  if (j > 0) return isNeg ? -j : j;
  j = toCmtFindExtra(extraCmt, k, strCmt);
  if (isNeg) {
    toCmtStopNeg(_("negative compartments on non-ode 'cmt' (%s) does not make sense (id: %s row: %d)"),
                 strCmt, inId, idLvl, i);
  }
  if (j > 0) return state.size() + j;
  toCmtAppendExtra(extraCmt, strCmt);
  k++;
  return state.size() + k;
}

static inline IntegerVector toCmtChar(RObject inCmt, CharacterVector& state,
                                      const IntegerVector& inId,
                                      const CharacterVector& idLvl, int cmt1) {
  List extraCmt;
  RObject cmtInfo = R_NilValue;
  CharacterVector iCmt = as<CharacterVector>(inCmt);
  std::vector<int> newCmt;
  newCmt.reserve(iCmt.size());
  int k = 0;
  // R interns a character vector's strings, so equal names share a CHARSXP and
  // each distinct compartment is read, copied and looked up only the once
  std::unordered_map<SEXP, int> seen;
  for (int i = 0; i < iCmt.size(); i++){
    SEXP cur = STRING_ELT(SEXP(iCmt), i);
    std::unordered_map<SEXP, int>::iterator it = seen.find(cur);
    if (it != seen.end()) {
      newCmt.push_back(it->second);
      continue;
    }
    int cmtI = toCmtCharOne(as<std::string>(iCmt[i]), state, extraCmt, k, cmt1,
                            CharacterVector::is_na(iCmt[i]), inId, idLvl, i);
    seen.emplace(cur, cmtI);
    newCmt.push_back(cmtI);
  }
  if (iCmt.size() > 0) cmtInfo = as<RObject>(toCmtNames(state, extraCmt));
  IntegerVector ret = wrap(newCmt);
  ret.attr("cmtNames") = cmtInfo;
  return ret;
}

IntegerVector toCmt(RObject inCmt, CharacterVector& state,
                    const bool isDvid,
                    const int stateSize, const int sensSize, IntegerVector& curDvid,
                    const IntegerVector& inId, const CharacterVector& idLvl,
                    int &numLin, int &numLinSens, int &depotLin, int &numCmt,
                    int &numSens, int &cmt1){
  if (rxIsNumIntLgl(inCmt)) {
    if (rxIsFactor(inCmt)) return toCmtFactor(inCmt, state, inId, idLvl);
    if (isDvid) return toCmtDvid(inCmt, state, curDvid);
    IntegerVector in = asIv(inCmt, "inCmt");
    IntegerVector out(in.size());
    for (int i = in.size(); i--;){
      out[i] = getCmtNum(in[i], numLin, numLinSens, depotLin, numCmt,
                         numSens, false);
    }
    return out;
  } else if (rxIsChar(inCmt)) {
    return toCmtChar(inCmt, state, inId, idLvl, cmt1);
  }
  stop(_("should not reach here"));
  return IntegerVector::create(0);
}

// True when `cmt` (or its negative) is a compartment that dvid() lists; a negative dvid()
// entry counts from the last compartment
static inline bool etTransDvidHas(const IntegerVector &curDvid, int cmt, int nState) {
  for (int j = curDvid.size(); j--;) {
    int cmpCmt = curDvid[j] > 0 ? curDvid[j] : nState + curDvid[j] + 1;
    if (cmpCmt == cmt || cmpCmt == -cmt) return true;
  }
  return false;
}

// True when a user evid column holds a classic internal evid (>= 100): data
// translated before, whose compartments are numbered in model order
static inline bool etTransHasClassicEvid(const IntegerVector &inEvid) {
  for (int j = inEvid.size(); j--;) {
    if (!IntegerVector::is_na(inEvid[j]) && inEvid[j] > 99) return true;
  }
  return false;
}

// The numeric 'cmt' as given, kept only for translated data of a model with
// linCmt(): there getCmtNum() reads it in NONMEM order (depot, central, ODEs,
// peripherals) while the data and dvid() number the states in model order
static inline IntegerVector etTransRawCmt(RObject inCmt, int numLin, bool translated) {
  if (numLin <= 0 || !translated || !rxIsNumIntLgl(inCmt) || rxIsFactor(inCmt)) {
    return IntegerVector(0);
  }
  return asIv(inCmt, "inCmt");
}

// True when the as-given 'cmt' of row i is a state that dvid() lists as an endpoint
static inline bool etTransRawEndpoint(const IntegerVector &raw, int i, const IntegerVector &curDvid, int baseSize) {
  if (raw.size() == 0 || IntegerVector::is_na(raw[i])) return false;
  int r = raw[i];
  if (r < 1 || r > baseSize) return false;
  for (int j = curDvid.size(); j--;) {
    if (curDvid[j] == r) return true;
  }
  return false;
}

bool _ini0=true;
//' Set Initial conditions to time zero instead of the first observed/dosed time
//'
//' @param ini0 When `TRUE` (default), set initial conditions to time
//'   zero. Otherwise the initial conditions are the first observed
//'   time.
//'
//' @return the boolean ini0, though this is called for its side effects
//'
//' @export
//' @family Solving
//' @examples
//' # initial conditions at the first record time rather than time zero
//' rxSetIni0(FALSE)
//' # restore the default
//' rxSetIni0(TRUE)
//[[Rcpp::export]]
bool rxSetIni0(bool ini0 = true) {
  _ini0=ini0;
  return _ini0;
}

// rxSetIni0()'s current setting, which etTrans() reads; the translation cache
// (.rxEtTransCached, R/etTran.R) keys on it, since rxSetIni0() changes what a
// translation of the same table gives.  Not exported: rxSetIni0() both reads
// and writes, so R has no way to read this without changing it.
//[[Rcpp::export]]
bool rxGetIni0() {
  return _ini0;
}

// EVID of a deSolve event method (1 = replace, 2 = add, 3 = multiply)
static int etMethodEvid(const std::string &method) {
  char c = method.empty() ? ' ' : method[0];
  if (c == 'A' || c == 'a' || c == '2') return 1;
  if (c == 'M' || c == 'm' || c == '3') return 6;
  if (c == 'R' || c == 'r' || c == '1') return 5;
  stop(_("unknown method: '%s'"), method.c_str());
}

static IntegerVector etMethodEvids(const CharacterVector &method) {
  IntegerVector ret(method.size());
  for (int j = ret.size(); j--;) ret[j] = etMethodEvid(as<std::string>(method[j]));
  return ret;
}

static IntegerVector etMethodFactor(const IntegerVector &method) {
  IntegerVector trans = etMethodEvids(as<CharacterVector>(method.attr("levels")));
  IntegerVector ret(method.size());
  for (int j = ret.size(); j--;) {
    if (method[j] == NA_INTEGER) stop(_("unknown method: '%s'"), "NA");
    ret[j] = trans[method[j] - 1];
  }
  return ret;
}

// Any other number is EVID 0
static IntegerVector etMethodNumber(const IntegerVector &method) {
  const int evid[] = {0, 5, 1, 6};
  IntegerVector ret(method.size());
  for (int j = ret.size(); j--;) {
    if (method[j] >= 1 && method[j] <= 3) ret[j] = evid[method[j]];
  }
  return ret;
}

IntegerVector convertMethod(RObject method) {
  if (rxIsChar(method)) return etMethodEvids(asCv(method, "method"));
  if (Rf_inherits(method, "factor")) return etMethodFactor(asIv(method, "method"));
  if (rxIsNumInt(method)) return etMethodNumber(as<IntegerVector>(method));
  stop(_("'method' needs to be a character, factor or integer"));
}

extern "C" SEXP _rxode2parse_convertId_(SEXP id);

bool warnedNeg=false;
bool evid2isObs=true;

//[[Rcpp::export]]
RObject etTransEvidIsObs(SEXP isObsSexp) {
  evid2isObs=INTEGER(isObsSexp)[0];
  return R_NilValue;
}

// The numeric column `name` of `data`, in any case, or -1 when it has none.  Of
// several, etTrans() reads the first, but an exact 'cmt' before the other cases.
static int etRecordCol(const List &data, const CharacterVector &nm, const char *name,
                       const char *msg) {
  int ret = -1;
  bool exactFirst = strcmp(name, "cmt") == 0;
  for (int j = nm.size(); j--;) {
    std::string cur = as<std::string>(nm[j]);
    if (exactFirst && cur == name) {
      ret = j;
      break;
    }
    std::transform(cur.begin(), cur.end(), cur.begin(), ::tolower);
    if (cur == name) ret = j;
  }
  if (ret == -1) return ret;
  if (msg != NULL && !rxIsNumIntLgl(data[ret])) stop("%s", msg);
  if (Rf_length(data[ret]) != Rf_length(data[0])) {
    stop(_("the '%s' column does not have the same length as the first column"), name);
  }
  return ret;
}

// 1 for a compartment, -1 for one turned off (a negative or "-name" CMT)
static IntegerVector etRecordCmt(SEXP cmt) {
  bool num = !Rf_isFactor(cmt) && !rxIsChar(cmt);
  NumericVector v;
  CharacterVector c;
  if (num) {
    v = as<NumericVector>(cmt);
  } else {
    c = as<CharacterVector>(Rf_isFactor(cmt) ? Rf_asCharacterFactor(cmt) : cmt);
  }
  int n = num ? v.size() : c.size();
  IntegerVector ret(n);
  for (int i = 0; i < n; ++i) {
    bool off = num ? v[i] <= -1.0 : (c[i] != NA_STRING && CHAR(c[i])[0] == '-');
    ret[i] = off ? -1 : 1;
  }
  return ret;
}

// The first of `names` that `data` has a column for, or -1
static int etRecordColAny(const List &data, const CharacterVector &nm,
                          std::initializer_list<const char *> names, const char *msg) {
  for (const char *name : names) {
    int j = etRecordCol(data, nm, name, msg);
    if (j != -1) return j;
  }
  return -1;
}

// Read a numeric column into `val`; false when `data` has none
template <class V>
static bool etRecordRead(const List &data, const CharacterVector &nm,
                         std::initializer_list<const char *> names, const char *msg, V &val) {
  int j = etRecordColAny(data, nm, names, msg);
  if (j == -1) return false;
  val = as<V>(data[j]);
  return true;
}

// The EVID, or the MDV or METHOD standing in for it
static void etRecordEvid(const List &data, const CharacterVector &nm, etRecordCols &recs) {
  if (etRecordRead(data, nm, {"evid"}, _("event id ('evid') needs to be an integer"), recs.evid)) {
    recs.hasEvid = true;
    recs.hasMdv = etRecordRead(data, nm, {"mdv"},
                               _("missing dependent variable ('mdv') needs to be an integer"), recs.mdv);
    return;
  }
  if (etRecordRead(data, nm, {"mdv"}, _("missing DV ('mdv') needs to be an integer"), recs.evid)) {
    recs.hasEvid = recs.evidIsMDV = true;
    return;
  }
  int j = etRecordCol(data, nm, "method", NULL);
  if (j == -1) return;
  recs.hasMethod = true;
  recs.evid = convertMethod(data[j]);
}

// Records without a TIME, which etTrans() drops.  A clock time is not
// converted here, only checked for being there.
static LogicalVector etRecordNoTime(const List &data, const CharacterVector &nm, int n) {
  int j = etRecordCol(data, nm, "time", NULL);
  if (j == -1) return LogicalVector(n);
  if (rxIsChar(data[j])) return is_na(as<CharacterVector>(data[j]));
  NumericVector time = as<NumericVector>(data[j]);
  LogicalVector ret(n);
  for (int i = 0; i < n; ++i) ret[i] = (bool)ISNA(time[i]);
  return ret;
}

//[[Rcpp::export]]
IntegerVector etTransEvid_(List data) {
  CharacterVector nm = Rf_isNull(data.names()) ? CharacterVector(0) : CharacterVector(data.names());
  int n = data.size() == 0 ? 0 : Rf_length(data[0]);
  etRecordCols recs;
  etRecordEvid(data, nm, recs);
  // etTrans() takes the other names of 'amt' and 'cmt' when there is no such column
  recs.hasAmt = etRecordRead(data, nm, {"amt", "value", "dose"},
                             _("amount ('amt') needs to be a number"), recs.amt);
  recs.hasRate = etRecordRead(data, nm, {"rate"}, _("'rate' needs to be a number"), recs.rate);
  recs.hasDur = etRecordRead(data, nm, {"dur"}, _("'dur' needs to be a number"), recs.dur);
  recs.hasSs = etRecordRead(data, nm, {"ss"},
                            _("steady state column ('ss') needs to be an integer"), recs.ss);
  recs.hasIi = etRecordRead(data, nm, {"ii"},
                            _("inter-dose interval ('ii') needs to be a number"), recs.ii);
  recs.hasDv = etRecordRead(data, nm, {"dv"},
                            _("dependent variable ('dv') needs to be a number"), recs.dv);
  int j = etRecordColAny(data, nm, {"cmt", "ytype", "state", "var"}, NULL);
  if (j != -1) {
    recs.hasCmt = true;
    recs.cmt = etRecordCmt(data[j]);
  }
  LogicalVector noTime = etRecordNoTime(data, nm, n);
  IntegerVector ret(n);
  for (int i = 0; i < n; ++i) ret[i] = noTime[i] ? NA_INTEGER : recs.read(i);
  return ret;
}

// etTransEvidIsObs()'s current setting, read by etTrans() rather than given to
// it, so the translation cache keys on it as it does on rxGetIni0().  Only
// rxode2's own tests set it, and they call etTrans() directly, but a key that
// leaves it out would serve them a stale translation if they ever stopped.
//[[Rcpp::export]]
bool etTransGetEvidIsObs() {
  return evid2isObs;
}

// What decides whether etTrans() gives its string-comparison warnings: NULL
// when rxSolve() quiets them, otherwise the parameters it gives as character
// or factor columns.  The translation cache keys on it, so a translation that
// was quiet is not served to a solve that should warn.
//[[Rcpp::export]]
RObject etTransGetStrCmp() {
  if (rxEtTransStrCmpQuiet) return R_NilValue;
  return wrap(rxEtTransStrCmpParams);
}

// Test hook: run the shared single-event translator
// (inst/include/rxode2EventTranslate.h) over a vector of events and return the
// records it produces, one row per record.  This lets the test suite compare
// the two translators record-for-record without going through a solve;
// otherwise _rxTranslateOneEvent() is only reachable from a compiled model's
// evid_().  A rejected event (n < 0) comes back as one row with n = -1.
//[[Rcpp::export]]
List rxTranslateOneEvent_(NumericVector time, IntegerVector evid,
                          IntegerVector cmt, NumericVector amt,
                          NumericVector ii, IntegerVector ss,
                          NumericVector rate, IntegerVector isDur,
                          IntegerVector hasAlag) {
  int n = time.size();
  if (evid.size() != n || cmt.size() != n || amt.size() != n ||
      ii.size() != n || ss.size() != n || rate.size() != n ||
      isDur.size() != n || hasAlag.size() != n) {
    stop(_("all inputs to 'rxTranslateOneEvent_' must be the same length"));
  }
  std::vector<int> oRow, oN, oK, oEvid, oIsDose;
  std::vector<double> oTime, oAmt, oIi;
  for (int i = 0; i < n; ++i) {
    rx_translated_event ev =
      _rxTranslateOneEvent(time[i], evid[i], cmt[i], amt[i], ii[i], ss[i],
                           rate[i], isDur[i], hasAlag[i]);
    if (ev.n <= 0) {
      oRow.push_back(i + 1); oN.push_back(ev.n); oK.push_back(NA_INTEGER);
      oEvid.push_back(NA_INTEGER); oIsDose.push_back(NA_INTEGER);
      oTime.push_back(NA_REAL); oAmt.push_back(NA_REAL); oIi.push_back(NA_REAL);
      continue;
    }
    for (int k = 0; k < ev.n; ++k) {
      oRow.push_back(i + 1); oN.push_back(ev.n); oK.push_back(k + 1);
      oEvid.push_back(ev.evid[k]); oIsDose.push_back(ev.isDose[k]);
      oTime.push_back(ev.time[k]); oAmt.push_back(ev.amt[k]);
      oIi.push_back(ev.ii[k]);
    }
  }
  List ret(8);
  ret[0] = wrap(oRow); ret[1] = wrap(oN); ret[2] = wrap(oK);
  ret[3] = wrap(oEvid); ret[4] = wrap(oTime); ret[5] = wrap(oAmt);
  ret[6] = wrap(oIi); ret[7] = wrap(oIsDose);
  ret.attr("names") = CharacterVector::create("row", "n", "k", "evid", "time",
                                              "amt", "ii", "isDose");
  ret.attr("class") = "data.frame";
  ret.attr("row.names") = IntegerVector::create(NA_INTEGER, -(int)oRow.size());
  return ret;
}

bool rxode2parseIsIntegerish(SEXP in) {
  Environment rx = rxode2env();
  Function isIntegerish = rx[".isIntegerish"];
  return as<bool>(isIntegerish(in));
}

RObject etTranGetAttrKeep(SEXP in) {
  RObject cur = as<RObject>(in);
  std::vector<std::string> attr = cur.attributeNames();
  if (cur.hasAttribute("levels")) {
    List ret(attr.size()-1);
    CharacterVector retN(attr.size()-1);
    unsigned int j = 0;
    for (unsigned int i = 0; i < attr.size(); ++i) {
      if (attr[i] != "levels") {
        retN[j] = attr[i];
        ret[j] = cur.attr(attr[i]);
        j++;
      }
    }
    ret.attr("names") = retN;
    return as<RObject>(ret);
  }
  List ret(attr.size());
  CharacterVector retN(attr.size());
  for (unsigned int i = 0; i < attr.size(); ++i) {
    retN[i] = attr[i];
    ret[i] = cur.attr(attr[i]);
  }
  ret.attr("names") = retN;
  return as<RObject>(ret);
}


/*
 * Determine if actual compartment number supports infusions
 *
 * @param cmt The compartment number provided with traditional NONMEM numbering
 *
 * @param numLin The number of linear compartments in the model
 *
 * @param numLinSens The number of linear sensitivity compartments in the model
 *
 * @param depotLin If the solved linear model has a depot compartment
 *
 * @param numCmt represents the number of compartments in the model
 *
 * @param numSens represents the number of sensitivity compartments in the model
 *
 * @return an integer that tells if this compartment supports infusion
 *
 */
int cmtSupportsInfusion(int cmt, int numLin, int numLinSens, int depotLin, int numCmt,
                        int numSens) {
  if (cmt == 0) return 0;
  // For ODEs, all compartments support infusion
  if (numLin == 0 && depotLin == 0) {
    return 1;
  }
  // Negative values give same values as positive values
  if (cmt < 0) {
    // The same rules apply for negative compartments (called recursively)
    return cmtSupportsInfusion(-cmt, numLin, numLinSens, depotLin, numCmt,
                               numSens);
  }
  int numOff = 1 + depotLin;
  int nODEsens = numSens - numLinSens;
  int nODE = numCmt - numLin - numSens;

  if (cmt <= numOff) { // infusion for central/depot
    return 1;
  }
  if (cmt <= numOff+nODE) {
    // This removes the offset for the ODE compartments
    // Infusions for ODEs
    return 1;
  }
  // This is the peripharal compartments
  if (cmt <= nODE+numLin) {
    // No infusion for peripharal compartments
    return 0;
  }
  // ODE sensitivities
  if (cmt <= nODE+numLin+nODEsens) {
    return 1;
  }
  // No infusions in linear sensitivites
  return 0;
}

//' See if the NONMEM compartment number supports infusion
//'
//' This export is mostly for testing purposes.
//'
//' @param cmt The compartment number provided with traditional NONMEM numbering
//'
//' @param mv The model variables list
//'
//' @return An integer vector with the real compartment numbers
//'
//' @noRd
//[[Rcpp::export]]
LogicalVector cmtSupportsInfusion_(IntegerVector cmt, List mv) {
  int numLinSens, numLin, depotLin;
  getLinInfo(mv, numLinSens,
             numLin, depotLin);
  int nCarry = getLinCarryN(mv);
  numLinSens += nCarry;
  LogicalVector ret(cmt.size());
  CharacterVector state = mv[RxMv_state];
  CharacterVector sens = mv[RxMv_sens];
  for (int i = cmt.size(); i--;){
    ret[i] = cmtSupportsInfusion(cmt[i], numLin, numLinSens, depotLin,
                                 state.size(), sens.size() + nCarry);
  }
  return ret;
}

// A linCmt() compartment (cmt, numbered from 1) is turned off only with an rxode2lincmt that holds its amount;
// another one would solve on as if it were on.
static void etTransLinOff(int cmt, int numLin, int numLinSens, int numCmt, const char *id, int row) {
  if (numLin <= 0 || cmt <= numCmt - numLin - numLinSens) return;
  Function holds = as<Function>(Environment::namespace_env("rxode2")[".rxLinCmtHoldsOff"]);
  if (!as<bool>(holds())) {
    stop(_("compartment cannot be turned off (id: %s, row: %d)"), id, row);
  }
}

/*
 * Determine if actual compartment can be turned off: every compartment that takes a dose can, the linCmt() depot and
 * central ones included (rxode2lincmt holds the amount of one that is off).  Arguments: cmtSupportsInfusion().
 */
int cmtSupportsOff(int cmt, int numLin, int numLinSens, int depotLin, int numCmt,
                   int numSens) {
  return cmtSupportsInfusion(cmt, numLin, numLinSens, depotLin, numCmt, numSens);
}


//' See if the NONMEM compartment number supports infusion
//'
//' This export is mostly for testing purposes.
//'
//' @param cmt The compartment number provided with traditional NONMEM numbering
//'
//' @param mv The model variables list
//'
//' @return An integer vector with the real compartment numbers
//'
//' @noRd
//[[Rcpp::export]]
LogicalVector cmtSupportsOff_(IntegerVector cmt, List mv) {
  int numLinSens, numLin, depotLin;
  getLinInfo(mv, numLinSens,
             numLin, depotLin);
  int nCarry = getLinCarryN(mv);
  numLinSens += nCarry;
  LogicalVector ret(cmt.size());
  CharacterVector state = mv[RxMv_state];
  CharacterVector sens = mv[RxMv_sens];
  for (int i = cmt.size(); i--;){
    ret[i] = cmtSupportsOff(cmt[i], numLin, numLinSens, depotLin,
                            state.size(), sens.size() + nCarry);
  }
  return ret;
}

// Classify a record for modeled rate (RATE=-1) / modeled duration (RATE=-2)
// start/stop pairing.  Returns +1/+2 for a duration/rate start, -1/-2 for the
// matching stop and 0 for anything else; `cmt` is the 0-based compartment.
// The starts getTime__() skips the pairing for are excluded: flg 9/19 pair
// through the lagged flg=1 record that follows, and flg 40 (steady state
// constant infusion) has no stop record at all.
static inline int etTransModeledPairType(int evid, int *cmt) {
  int wh, eCmt, wh100, whI, wh0;
  getWh(evid, &wh, &eCmt, &wh100, &whI, &wh0);
  *cmt = eCmt;
  int unpaired = (wh0 == EVID0_SS0 || wh0 == EVID0_SS20 || wh0 == EVID0_SSINF);
  switch (whI) {
  case EVIDF_MODEL_DUR_ON:
    return unpaired ? 0 : 1;
  case EVIDF_MODEL_RATE_ON:
    return unpaired ? 0 : 2;
  case EVIDF_MODEL_DUR_OFF:
    return -1;
  case EVIDF_MODEL_RATE_OFF:
    return -2;
  }
  return 0;
}

static inline bool etTransIsSsFlg(int wh0) {
  return wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SS2 || wh0 == EVID0_SS20;
}

// The stop record of a modeled rate or duration only ends the infusion its start
// record began, steady state or not.  A hand-encoded stop that repeats its
// start's steady-state flag or ii (90110 with 70110, ii on both) would be solved
// as a steady-state dose of its own, so it becomes the stop written for a data
// dose: flag 1, no ii.  A negative ii is not an interval but the mark of a split
// copy in a table translated before (rxIiNetZero(), rxIiFOnly()): it stays.
static inline void etTransModeledStopPlain(int *evid, double *ii) {
  int wh, cmt, wh100, whI, wh0;
  if (*evid < 100) return;
  getWh(*evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != EVIDF_MODEL_RATE_OFF && whI != EVIDF_MODEL_DUR_OFF) return;
  if (etTransIsSsFlg(wh0) || wh0 == EVID0_SSINF) {
    *evid += EVID0_REGULAR - _rxRawFlg(*evid);
  } else if (wh0 != EVID0_REGULAR) {
    return;
  }
  if (*ii > 0.0) *ii = 0.0;
}

// The flag the addl series of a record goes by: a classic evid carries its own.
// The companion that ends a lagged steady-state infusion (flag 8) goes with its
// steady-state record (flag 9).
static inline int etTransSeriesFlg(bool classicEvid, int cevid, int flg) {
  if (!classicEvid) return flg;
  int wh, cmt, wh100, whI, wh0;
  getWh(cevid, &wh, &cmt, &wh100, &whI, &wh0);
  // a modeled stop ends each infusion of its series
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) return flg;
  if (wh0 == EVID0_INFRM) return EVID0_SS0;
  return etTransIsSsFlg(wh0) ? wh0 : flg;
}

// A classic lagged steady-state record has its plain dose in a record of its
// own, whose addl gives the plain repeats: with dropSs it does not repeat.
static inline int etTransSeriesCount(int nOcc, bool classicEvid, int seriesFlg, bool dropSs) {
  bool lagged = seriesFlg == EVID0_SS0 || seriesFlg == EVID0_SS20;
  return (classicEvid && dropSs && lagged) ? 1 : nOcc;
}

// The classic evid of an occurrence of its addl series whose flag went from
// seriesFlg to occFlg: a repeat of a steady-state dose is a plain dose (see
// _rxAddlOccurrence())
static inline int etTransOccEvid(int cevid, int seriesFlg, int occFlg) {
  return occFlg == seriesFlg ? cevid : cevid + occFlg - _rxRawFlg(cevid);
}

// Steady-state flags of hand-encoded modeled infusions: a stop with one whose
// start has none is solved as a plain dose, which is reported
struct etTransModeledSs {
  typedef std::pair<std::pair<int, double>, int> key; // (id, time), start evid with flag 1
  std::set<key> starts, stops;
  void note(int id, double time, int evid, double ii) {
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    bool on = whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON;
    if (!on && whI != EVIDF_MODEL_RATE_OFF && whI != EVIDF_MODEL_DUR_OFF) return;
    if (!(etTransIsSsFlg(wh0) && ii > 0.0) && wh0 != EVID0_SSINF) return;
    int start = evid - _rxRawFlg(evid) + EVID0_REGULAR + (on ? 0 : 20000);
    (on ? starts : stops).insert(key(std::make_pair(id, time), start));
  }
  void warn() const {
    if (std::includes(starts.begin(), starts.end(), stops.begin(), stops.end())) return;
    Rf_warningcall(R_NilValue, "%s", _("the stop record of a modeled infusion has a steady-state 'EVID' but "
                                       "its start has not; it is not solved as a steady-state dose"));
  }
};

// Modeled rate/duration doses are emitted as a start record immediately
// followed by its stop record sharing one time; the solver pairs the two
// positionally (handleTurnOn/OffModeled*() in rxode2parseGetTime.h).  The sort
// gives a stop its start's key (etTransModeledStopKey()), which keeps
// translated pairs together; hand-encoded records or tieOrder="data" can still
// split a pair (#1218, #2325).  Walk each tied (id, time) block that is not
// already paired and put every stop back after its start, matching on
// compartment and infusion type.
// scratch buffers reused across blocks
typedef struct {
  std::vector<int> block;   // record indexes of the current block
  std::vector<int> type;    // etTransModeledPairType() of each
  std::vector<int> bCmt;    // compartment of each
  std::vector<int> mate;    // index of the stop each start pairs with, or -1
  std::vector<bool> claimed;// stop already paired to a start
  std::string orphanWarn;
} etTransPairBuf;

// Load the block at [start, start+len) and classify each record; returns how
// many of them take part in modeled rate/duration pairing.
static int etTransClassifyBlock(etTransPairBuf& b, const std::vector<int>& idxOutput,
                                int start, int len, const std::vector<int>& evid) {
  b.block.assign(idxOutput.begin() + start, idxOutput.begin() + start + len);
  b.type.resize(len);
  b.bCmt.resize(len);
  int nModeled = 0;
  for (int k = 0; k < len; ++k) {
    b.type[k] = etTransModeledPairType(evid[b.block[k]], &b.bCmt[k]);
    if (b.type[k] != 0) nModeled++;
  }
  return nModeled;
}

// Sort evid of a record: a modeled rate/duration stop takes its start's evid
// (infusion flag 6 -> 8, 7 -> 9), so the stable sort keeps each translated
// stop right after its own start (#2325).  The bound is per block of 100
// compartments, so every evid of a compartment is raised or none is, and a
// raised key stays below INT_MAX and clear of the NA_INTEGER+1/+2 keys.
static inline int etTransModeledStopKey(int e) {
  if (e < 10000 || e / 100000 > (INT_MAX - 20000 - 99999) / 100000) return e;
  int f = (e % 100000) / 10000;
  if (f == EVIDF_MODEL_DUR_OFF || f == EVIDF_MODEL_RATE_OFF) return e + 20000;
  return e;
}

// TRUE when every modeled start in the classified block is directly followed by
// a stop of its own compartment and type, and every stop directly follows one.
static bool etTransBlockPaired(const etTransPairBuf& b, int len) {
  for (int k = 0; k < len; ++k) {
    if (b.type[k] < 0) return false;
    if (b.type[k] == 0) continue;
    if (k + 1 >= len || b.type[k + 1] != -b.type[k] || b.bCmt[k + 1] != b.bCmt[k]) {
      return false;
    }
    ++k;
  }
  return true;
}

// Weighted Welford mean/variance of the observations per subject; a weight w
// equals w unit updates (w identical subjects of a homogeneous group).
struct etTransObsWelford {
  double n = 0.0, mean = 0.0, m2 = 0.0;
  void add(double x, double w) {
    if (w <= 0.0) return;
    n += w;
    double delta = x - mean;
    mean += delta * w / n;
    m2 += w * delta * (x - mean);
  }
  // sample standard deviation (as sd()); 0 for fewer than 2 subjects
  double sd() const {
    if (n < 2.0) return 0.0;
    double v = m2 / (n - 1.0);
    return v > 0.0 ? sqrt(v) : 0.0;
  }
};

// Observations per subject overall and per endpoint (observation cmt); an
// endpoint only counts the subjects with at least one of its observations.
// Endpoints are kept in a short slot list (no table indexed by cmt), so an
// arbitrary cmt number costs one slot.
struct etTransObsDensity {
  etTransObsWelford all;
  std::vector<int> cmts;                // endpoint cmt of each slot
  std::vector<int> cnt;                 // current subject's count per slot
  std::vector<etTransObsWelford> stat;  // per-slot Welford accumulator
  std::vector<int> touched;             // slots seen for the current subject
  int cur = 0, last = -1;
  void obs(int cmt) {
    cur++;
    if (cmt < 1) return;
    int s = last;
    if (s < 0 || cmts[s] != cmt) {
      s = -1;
      for (int k = 0; k < (int)cmts.size(); ++k) {
        if (cmts[k] == cmt) { s = k; break; }
      }
      if (s < 0) {
        s = (int)cmts.size();
        cmts.push_back(cmt);
        cnt.push_back(0);
        stat.push_back(etTransObsWelford());
      }
      last = s;
    }
    if (cnt[s]++ == 0) touched.push_back(s);
  }
  void endSubject(double w) {
    all.add(cur, w);
    cur = 0;
    for (int s : touched) {
      stat[s].add(cnt[s], w);
      cnt[s] = 0;
    }
    touched.clear();
  }
  // data.frame(endpoint, cmt, nid, mean, sd) of the observed endpoints, by cmt;
  // `names` are the compartment names (cmt 1 first)
  List byCmtDf(const CharacterVector& names) const {
    int n = (int)cmts.size();
    std::vector<int> ord(n);
    for (int k = 0; k < n; ++k) ord[k] = k;
    std::sort(ord.begin(), ord.end(),
              [this](int a, int b) { return cmts[a] < cmts[b]; });
    CharacterVector endpoint(n);
    IntegerVector cmt(n);
    NumericVector nid(n), mean(n), sd(n);
    for (int k = 0; k < n; ++k) {
      int s = ord[k];
      cmt[k] = cmts[s];
      if (cmts[s] <= names.size()) {
        endpoint[k] = names[cmts[s] - 1];
      } else {
        endpoint[k] = NA_STRING;
      }
      nid[k] = stat[s].n;
      mean[k] = stat[s].mean;
      sd[k] = stat[s].sd();
    }
    List ret = List::create(_["endpoint"] = endpoint, _["cmt"] = cmt,
                            _["nid"] = nid, _["mean"] = mean, _["sd"] = sd);
    ret.attr("class") = "data.frame";
    ret.attr("row.names") = IntegerVector::create(NA_INTEGER, -n);
    return ret;
  }
};

// Number of real subjects a translated id stands for (rxHomGroups), else 1.
static inline double etTransHomWeight(const List& homGroups, int id) {
  if (homGroups.size() == 0 || id < 1 || id > homGroups.size()) return 1.0;
  return (double)Rf_length(homGroups[id - 1]);
}

// Claim for start k the first unclaimed stop of the same compartment, stepping
// from `from` (inclusive) toward `to` (exclusive) by `step`.
static inline void etTransClaimMate(etTransPairBuf& b, int k, int from, int to,
                                    int step) {
  for (int m = from; m != to; m += step) {
    if (b.claimed[m] || b.type[m] != -b.type[k] || b.bCmt[m] != b.bCmt[k]) continue;
    b.mate[k] = m;
    b.claimed[m] = true;
    return;
  }
}

// Rewrite one classified block in place so each start is followed by its own
// stop.  A start usually precedes its own stop, so the mate is searched
// forward first.  A classic-evid stop can sort
// before its start (an amt=0 stop, or tieOrder="data"), so a start left without
// one then takes the nearest unclaimed earlier stop.  Records that are not part
// of a pair keep their relative position, and a start with no matching stop is
// left alone and named.
static void etTransPairModeledBlock(etTransPairBuf& b, std::vector<int>& idxOutput,
                                    int start, int len, int curId, double curTime,
                                    const CharacterVector& idLvl) {
  b.mate.assign(len, -1);
  b.claimed.assign(len, false);
  for (int k = 0; k < len; ++k) {
    if (b.type[k] > 0) etTransClaimMate(b, k, k + 1, len, 1);
  }
  for (int k = 0; k < len; ++k) {
    if (b.type[k] <= 0 || b.mate[k] != -1) continue;
    etTransClaimMate(b, k, k - 1, -1, -1);
    if (b.mate[k] == -1) {
      b.orphanWarn += " (id: " + as<std::string>(idLvl[curId-1]) +
        ", time: " + std::to_string(curTime) +
        ", cmt: " + std::to_string(b.bCmt[k]+1) + ")";
    }
  }
  int pos = start;
  for (int k = 0; k < len; ++k) {
    if (b.claimed[k]) continue; // emitted next to its start
    idxOutput[pos++] = b.block[k];
    if (b.mate[k] != -1) idxOutput[pos++] = b.block[b.mate[k]];
  }
}

// Put the block at [start, end) back in the order the plain -evid key gave
// (before #2325), so the re-pairing below matches it exactly.  `key` is the
// sort key used; a modeled stop's was raised to its start's.
static void etTransRestoreEvidOrder(std::vector<int>& idxOutput, int start, int end,
                                    const std::vector<int>& evid,
                                    const IntegerVector& key) {
  auto oldKey = [&](int r) {
    int m = etTransModeledStopKey(evid[r]);
    return (m != evid[r] && key[r] == -m) ? -evid[r] : key[r];
  };
  std::stable_sort(idxOutput.begin() + start, idxOutput.begin() + end,
                   [&](int a, int b) { return oldKey(a) < oldKey(b); });
}

static void etTransPairModeledRateDur(std::vector<int>& idxOutput,
                                      const std::vector<int>& id,
                                      const std::vector<double>& time,
                                      const std::vector<int>& evid,
                                      const IntegerVector& key,
                                      const CharacterVector& idLvl) {
  int n = (int)idxOutput.size();
  etTransPairBuf b;
  int i = 0;
  while (i < n) {
    int curId = id[idxOutput[i]];
    double curTime = time[idxOutput[i]];
    int j = i + 1;
    // NaN times tie in the sort; they get the old order back but, as
    // before, no re-pairing
    bool nanTime = ISNAN(curTime);
    while (j < n && id[idxOutput[j]] == curId &&
           (time[idxOutput[j]] == curTime || (nanTime && ISNAN(time[idxOutput[j]])))) j++;
    // the sort key already pairs translated records, so only a block with a
    // hand-encoded or tieOrder="data" split pair is reordered
    int nModeled = j - i > 1 ? etTransClassifyBlock(b, idxOutput, i, j - i, evid) : 0;
    if (nModeled > 0 && (nanTime || !etTransBlockPaired(b, j - i))) {
      etTransRestoreEvidOrder(idxOutput, i, j, evid, key);
      // a single modeled record in the block is already next to its own pair
      if (nModeled > 1 && !nanTime) {
        etTransClassifyBlock(b, idxOutput, i, j - i, evid);
        etTransPairModeledBlock(b, idxOutput, i, j - i, curId, curTime, idLvl);
      }
    }
    i = j;
  }
  if (!b.orphanWarn.empty()) {
    Rf_warningcall(R_NilValue, "%s%s",
                   _("modeled 'rate'/'dur' dose without a matching infusion end record:"),
                   b.orphanWarn.c_str());
  }
}

// Fixed rate/duration infusion pairing (nlmixr2/rxode2#1348).  A fixed
// infusion's records carry its RATE, so two infusions into one compartment at
// the same rate emit start/stop records that differ only in time and the
// solver's start/stop scans cannot tell which stop is whose.  The translator
// knows, so it records each pair here as pre-sort record indices.
static void etTransNoteInfPairs(const rx_translated_event& ev, int base,
                                std::vector<std::pair<int,int>>& pairs) {
  for (int k = 0; k < ev.n; ++k) {
    if (ev.amt[k] <= 0) continue;
    int wh, cmt, wh100, whI, wh0;
    getWh(ev.evid[k], &wh, &cmt, &wh100, &whI, &wh0);
    if (!_rxIsFixedInf(whI)) continue;
    for (int j = k + 1; j < ev.n; ++j) {
      if (ev.evid[j] == ev.evid[k] && ev.amt[j] == -ev.amt[k]) {
        pairs.emplace_back(base + k, base + j);
        break;
      }
    }
  }
}

// The pairs as 1-based output rows (start, stop, start, stop, ...), kept only
// for the (subject, evid, rate) groups where one of those scans would
// pick the wrong record: the first stop after a start (_getDur()), the last
// start before a stop, or the k-th start with the k-th stop
// (handleInfusionGetEndOfInfusionIndex()/handleInfusionStartDefault()).
// Everywhere else the scans are right and the output is left untouched.
// A classic internal evid (>= 100) in the input data is emitted verbatim, so its
// start and stop records are whatever the user wrote: they may pair up, and a
// start may have no stop at all.  Note every such record; they are paired
// first-in-first-out below, after the pairs the translator itself emitted, and a
// start left over is recorded as having no stop so the scans do not hand it
// another infusion's stop (nlmixr2/rxode2#1348).
static void etTransNoteInfClassic(int evidK, double amtK, int base,
                                  std::vector<int>& classic) {
  if (amtK == 0 || evidK < 100) return;
  int wh, cmt, wh100, whI, wh0;
  getWh(evidK, &wh, &cmt, &wh100, &whI, &wh0);
  if (!_rxIsFixedInf(whI)) return;
  classic.push_back(base);
}

// The group's records seen from one scan's point of view.  `rows` holds every
// output row a scan sees for the group, in dose index order.
struct etTransInfScan {
  // the stops after the first start, in order: the k-th start of the group is
  // what handleInfusionGetEndOfInfusionIndex() pairs with the k-th of these
  std::vector<int> ordinal;
  const std::vector<int>* rows;
  const std::vector<int>* outPre;
  const std::vector<double>* amt;
  bool isStart(size_t a) const { return (*amt)[(*outPre)[(*rows)[a]]] > 0; }
  // the first stop after position `a`, which is what _getDur() takes
  int firstStopAfter(size_t a) const {
    for (size_t b = a + 1; b < rows->size(); ++b) {
      if (!isStart(b)) return (*rows)[b];
    }
    return -1;
  }
  // the last start before position `a`, which is _getDur()'s backward scan
  int lastStartBefore(size_t a) const {
    for (size_t b = a; b-- > 0; ) {
      if (isStart(b)) return (*rows)[b];
    }
    return -1;
  }
};

static void etTransInfScanInit(etTransInfScan& sc, const std::vector<int>& rows,
                               const std::vector<int>& outPre,
                               const std::vector<double>& amt) {
  sc.rows = &rows; sc.outPre = &outPre; sc.amt = &amt;
  sc.ordinal.clear();
  bool seenStart = false;
  for (size_t a = 0; a < rows.size(); ++a) {
    if (sc.isStart(a)) seenStart = true;
    else if (seenStart) sc.ordinal.push_back(rows[a]);
  }
}

// Would any start/stop scan mis-pair this group?  mate[] is the true pairing and
// known[] says which records it is known for; a known record with no mate has no
// stop at all, so a scan finding one for it is wrong too.
// Infusions that start at the same time with the same rate are flagged even
// though their records are indistinguishable and any pairing of them gives the
// same duration; recording the pairing there is harmless.
static bool etTransInfGroupMispaired(const std::vector<int>& rows,
                                     const std::vector<int>& mate,
                                     const std::vector<int>& known,
                                     const std::vector<int>& outPre,
                                     const std::vector<double>& amt) {
  etTransInfScan sc;
  etTransInfScanInit(sc, rows, outPre, amt);
  int kStart = 0;
  for (size_t a = 0; a < rows.size(); ++a) {
    int r = rows[a];
    if (!sc.isStart(a)) {
      // a stop: the backward scan must find the start it belongs to
      if (known[r] && sc.lastStartBefore(a) != mate[r]) return true;
      continue;
    }
    int ord = kStart < (int)sc.ordinal.size() ? sc.ordinal[kStart] : -1;
    kStart++;
    if (!known[r]) continue;
    int fwd = sc.firstStopAfter(a);
    if (fwd != mate[r] || ord != mate[r]) return true;
  }
  return false;
}

// Output row of each pre-sort record (-1 when it is not in the output), and the
// pre-sort record of each output row.
static void etTransInfOutRows(const std::vector<int>& idxOutput, size_t nPre,
                              std::vector<int>& outRow, std::vector<int>& outPre) {
  outRow.assign(nPre, -1);
  outPre.clear();
  outPre.reserve(idxOutput.size());
  for (size_t i = 0; i < idxOutput.size(); ++i) {
    if (idxOutput[i] < 0) continue;
    outRow[idxOutput[i]] = (int)outPre.size();
    outPre.push_back(idxOutput[i]);
  }
}

// This subject's records carrying +rate or -rate with this evid: everything a
// scan of the group looks at.
static void etTransInfGroupRows(std::vector<int>& rows, int seedRow, int nOut,
                                const std::vector<int>& outPre,
                                const std::vector<int>& id,
                                const std::vector<int>& evid,
                                const std::vector<double>& amt) {
  int curId = id[outPre[seedRow]];
  int curEvid = evid[outPre[seedRow]];
  double rate = amt[outPre[seedRow]];
  int lo = seedRow;
  while (lo > 0 && id[outPre[lo - 1]] == curId) lo--;
  rows.clear();
  for (int r = lo; r < nOut && id[outPre[r]] == curId; ++r) {
    if (evid[outPre[r]] == curEvid &&
        (amt[outPre[r]] == rate || amt[outPre[r]] == -rate)) {
      rows.push_back(r);
    }
  }
}

// Starts and stops of one evid and rate, in time order, paired
// first-in-first-out.  An evid=3 reset ends what is open, so a start open at one
// gives its stop up to a later start, the earliest first, unless a stop would
// then have no start: the solve cancels a stop at a reset only through its
// start, and would run the compartment at minus its rate (#2820).
struct etTransInfFifo {
  std::vector<int> isStart, occ; // 1 a start, 0 a stop; the resets before it
  std::vector<int> mate;         // index of the other record, -1 for none
  std::vector<int> gaveUp;       // 1 for a start that gave its stop up
  void add(bool start, int nReset) {
    isStart.push_back(start);
    occ.push_back(nReset);
    mate.push_back(-1);
    gaveUp.push_back(0);
  }
  void pair() {
    size_t n = isStart.size();
    // how many starts must be open before each record for every later stop to
    // close one
    std::vector<int> need(n + 1, 0);
    for (size_t a = n; a-- > 0;) {
      need[a] = isStart[a] ? std::max(need[a + 1] - 1, 0) : need[a + 1] + 1;
    }
    std::deque<int> open;
    for (size_t a = 0; a < n; ++a) {
      if (a > 0 && occ[a] != occ[a - 1]) {
        while ((int)open.size() > need[a]) {
          gaveUp[open.front()] = 1;
          open.pop_front();
        }
      }
      if (isStart[a]) {
        open.push_back((int)a);
      } else if (!open.empty()) {
        mate[a] = open.front();
        mate[open.front()] = (int)a;
        open.pop_front();
      }
    }
  }
};

// Classic records the translator did not pair are paired first-in-first-out; a
// start with no stop left is known to have none.  nReset[r] counts the evid=3
// resets up to output row r.
static void etTransInfPairClassic(const std::vector<int>& rows,
                                  const std::vector<int>& isClassic,
                                  const std::vector<int>& outPre,
                                  const std::vector<double>& amt,
                                  const std::vector<int>& nReset,
                                  std::vector<int>& mate, std::vector<int>& known) {
  std::vector<int> left;
  etTransInfFifo fifo;
  for (int r : rows) {
    if (!isClassic[r] || known[r]) continue;
    left.push_back(r);
    fifo.add(amt[outPre[r]] > 0, nReset[r]);
  }
  fifo.pair();
  for (size_t a = 0; a < left.size(); ++a) {
    if (fifo.mate[a] != -1) mate[left[a]] = left[fifo.mate[a]];
    known[left[a]] = fifo.isStart[a] || fifo.mate[a] != -1;
  }
}

// What the translator emitted, and the classic records it passed through, as
// output rows.  `seed` names every group that has to be looked at.
static void etTransInfSeed(const std::vector<std::pair<int,int>>& pairs,
                           const std::vector<int>& classic,
                           const std::vector<int>& outRow,
                           const std::vector<int>& outPre,
                           const std::vector<double>& amt,
                           std::vector<int>& mate, std::vector<int>& known,
                           std::vector<int>& isClassic, std::vector<int>& seed) {
  for (const auto& pr : pairs) {
    int s = outRow[pr.first], e = outRow[pr.second];
    if (s < 0 || e < 0) continue;
    mate[s] = e; mate[e] = s;
    known[s] = known[e] = 1;
    seed.push_back(s);
  }
  for (int c : classic) {
    int r = outRow[c];
    if (r < 0) continue;
    isClassic[r] = 1;
    if (amt[outPre[r]] > 0) seed.push_back(r);
  }
}

// The recorded pairs also have to outlive the rxInfPair attribute, which any
// conversion of the table to a plain data frame drops.  So each paired stop
// says in its ii, otherwise 0, how many starts of its group back its own start
// is: 1 for the latest start before it.  A stop with a negative ii (a tangent
// copy, rxIiFOnly() and friends) keeps that mark instead.
enum etTransInfCountState { infCountNone, infCountUsed, infCountBad };

// Read the counts of a group of classic records, all or none of them: every
// stop needs a whole number >= 1, and its own start.
static etTransInfCountState etTransInfReadCounts(const std::vector<int>& rows,
                                                 const std::vector<int>& isClassic,
                                                 const std::vector<int>& outPre,
                                                 const std::vector<double>& amt,
                                                 const std::vector<double>& ii,
                                                 std::vector<std::pair<int,int>>& found) {
  std::vector<int> starts;
  std::vector<int> taken;
  bool fits = true;
  found.clear();
  for (int r : rows) {
    if (!isClassic[r]) continue;
    if (amt[outPre[r]] > 0) {
      starts.push_back(r);
      taken.push_back(0);
      continue;
    }
    double k = ii[outPre[r]];
    if (!(k >= 1.0) || k != std::floor(k)) return infCountNone;
    if (k > (double)starts.size() || taken[starts.size() - (size_t)k]) {
      fits = false;
      continue;
    }
    size_t s = starts.size() - (size_t)k;
    taken[s] = 1;
    found.emplace_back(starts[s], r);
  }
  if (!fits) return infCountBad;
  return found.empty() ? infCountNone : infCountUsed;
}

// The first output row of row r's subject
static int etTransSubjFirstRow(int r, const std::vector<int>& outPre,
                               const std::vector<int>& id) {
  int curId = id[outPre[r]];
  while (r > 0 && id[outPre[r - 1]] == curId) r--;
  return r;
}

// Hand-written records may all repeat the dosing interval in ii; that is no
// count, even where it would fit as one.
static bool etTransInfIiRepeated(const std::vector<int>& rows,
                                 const std::vector<int>& outPre,
                                 const std::vector<int>& evid,
                                 const std::vector<double>& ii) {
  double first = ii[outPre[rows[0]]];
  if (evid[outPre[rows[0]]] % 100 != 1 || !(first > 0.0)) return false;
  return std::all_of(rows.begin(), rows.end(), [&](int r) {
    return ii[outPre[r]] == first;
  });
}

// Counts that do not fit are intervals when every stop repeats one.
static bool etTransInfCountIsInterval(const std::vector<int>& rows, int nOut,
                                      const std::vector<int>& outPre,
                                      const std::vector<int>& id,
                                      const std::vector<double>& amt,
                                      const std::vector<double>& ii) {
  int curId = id[outPre[rows[0]]];
  std::set<double> intervals;
  for (int r = etTransSubjFirstRow(rows[0], outPre, id);
       r < nOut && id[outPre[r]] == curId; ++r) {
    if (amt[outPre[r]] > 0) intervals.insert(ii[outPre[r]]);
  }
  for (int r : rows) {
    if (amt[outPre[r]] < 0 && !intervals.count(ii[outPre[r]])) return false;
  }
  return true;
}

// The source compartment of a group of tangent copies of a fixed infusion
// (every stop has ii = -(source compartment)), 0 for any other group
static int etTransInfCopySource(const std::vector<int>& rows,
                                const std::vector<int>& isClassic,
                                const std::vector<int>& outPre,
                                const std::vector<double>& amt,
                                const std::vector<double>& ii) {
  double mark = 0.0;
  for (int r : rows) {
    if (!isClassic[r]) return 0;
    if (amt[outPre[r]] > 0) continue;
    if (mark == 0.0) mark = ii[outPre[r]];
    if (!(mark <= -1.0) || ii[outPre[r]] != mark) return 0;
  }
  return (int)(-mark);
}

// The rows of the infusions a group was copied from, one for one with rows;
// empty when they do not match
static std::vector<int> etTransInfSourceRows(const std::vector<int>& rows, int nOut,
                                             int srcEvid,
                                             const std::vector<int>& outPre,
                                             const std::vector<int>& id,
                                             const std::vector<int>& evid,
                                             const std::vector<double>& amt) {
  double rate = std::fabs(amt[outPre[rows[0]]]);
  int curId = id[outPre[rows[0]]];
  std::vector<int> src;
  for (int r = etTransSubjFirstRow(rows[0], outPre, id);
       r < nOut && id[outPre[r]] == curId; ++r) {
    if (evid[outPre[r]] == srcEvid && std::fabs(amt[outPre[r]]) == rate) src.push_back(r);
  }
  bool same = src.size() == rows.size() &&
    std::equal(src.begin(), src.end(), rows.begin(), [&](int a, int b) {
      return amt[outPre[a]] == amt[outPre[b]];
    });
  if (!same) src.clear();
  return src;
}

// Tangent copies pair as the infusions they were copied from.
static bool etTransInfPairLikeSource(const std::vector<int>& rows, int nOut,
                                     const std::vector<int>& isClassic,
                                     const std::vector<int>& outPre,
                                     const std::vector<int>& id,
                                     const std::vector<int>& evid,
                                     const std::vector<double>& amt,
                                     const std::vector<double>& ii,
                                     std::vector<std::pair<int,int>>& found) {
  int srcCmt = etTransInfCopySource(rows, isClassic, outPre, amt, ii);
  if (srcCmt == 0) return false;
  int copyEvid = evid[outPre[rows[0]]];
  int srcEvid = _rxEncodeEventCmt(copyEvid, srcCmt);
  if (srcEvid == copyEvid) return false;
  std::vector<int> src = etTransInfSourceRows(rows, nOut, srcEvid, outPre, id, evid, amt);
  if (src.empty()) return false;
  if (etTransInfReadCounts(src, isClassic, outPre, amt, ii, found) != infCountUsed) return false;
  std::unordered_map<int,int> copyOf;
  for (size_t a = 0; a < rows.size(); ++a) copyOf[src[a]] = rows[a];
  for (auto& pr : found) pr = std::make_pair(copyOf[pr.first], copyOf[pr.second]);
  return true;
}

// The counts to write for a group's known pairs
static void etTransInfWriteCounts(const std::vector<int>& rows,
                                  const std::vector<int>& mate,
                                  const std::vector<int>& outPre,
                                  const std::vector<double>& amt,
                                  const std::vector<double>& ii,
                                  std::vector<std::pair<int,double>>& newIi) {
  std::unordered_map<int,int> startNo;
  int n = 0;
  for (int r : rows) {
    if (amt[outPre[r]] > 0) {
      startNo[r] = n++;
    } else if (mate[r] != -1 && ii[outPre[r]] >= 0.0) {
      auto it = startNo.find(mate[r]);
      newIi.emplace_back(outPre[r], it == startNo.end() ? 0.0 : (double)(n - it->second));
    }
  }
}

// Pair a group by the counts its stops carry, or as the infusions it was
// copied from.  infCountBad when it has counts that do not fit.
static etTransInfCountState etTransInfPairCounted(const std::vector<int>& rows, int nOut,
                                  const std::vector<int>& isClassic,
                                  const std::vector<int>& outPre,
                                  const std::vector<int>& id,
                                  const std::vector<int>& evid,
                                  const std::vector<double>& amt,
                                  const std::vector<double>& ii,
                                  std::vector<int>& mate,
                                  std::vector<int>& known) {
  std::vector<std::pair<int,int>> found;
  if (etTransInfIiRepeated(rows, outPre, evid, ii)) return infCountNone;
  etTransInfCountState state = etTransInfReadCounts(rows, isClassic, outPre, amt, ii, found);
  if (state == infCountBad) {
    return etTransInfCountIsInterval(rows, nOut, outPre, id, amt, ii) ? infCountNone : infCountBad;
  }
  if (state == infCountNone &&
      !etTransInfPairLikeSource(rows, nOut, isClassic, outPre, id, evid, amt, ii, found)) {
    return infCountNone;
  }
  for (const auto& pr : found) {
    mate[pr.first] = pr.second; mate[pr.second] = pr.first;
    known[pr.first] = known[pr.second] = 1;
  }
  return state;
}

// Clear the counts of a group that no longer needs its pairs recorded
static void etTransInfClearCounts(const std::vector<int>& rows,
                                  const std::vector<int>& outPre,
                                  const std::vector<double>& amt,
                                  const std::vector<double>& ii,
                                  std::vector<std::pair<int,double>>& newIi) {
  for (int r : rows) {
    if (amt[outPre[r]] < 0 && ii[outPre[r]] > 0.0) newIi.emplace_back(outPre[r], 0.0);
  }
}

// Append a group's known pairs, as 1-based output rows
static void etTransInfRecordPairs(const std::vector<int>& rows,
                                  const std::vector<int>& mate,
                                  const std::vector<int>& known,
                                  const std::vector<int>& outPre,
                                  const std::vector<double>& amt,
                                  std::vector<int>& ret) {
  for (int r : rows) {
    if (!known[r] || amt[outPre[r]] < 0) continue;
    ret.push_back(r + 1);
    ret.push_back(mate[r] + 1); // 0 = this start has no stop record
  }
}

static IntegerVector etTransInfPairAttr(const std::vector<std::pair<int,int>>& pairs,
                                        const std::vector<int>& classic,
                                        const std::vector<int>& idxOutput,
                                        const std::vector<int>& id,
                                        const std::vector<int>& evid,
                                        const std::vector<double>& amt,
                                        std::vector<double>& ii) {
  std::vector<int> ret;
  if (pairs.empty() && classic.empty()) return IntegerVector(0);
  std::vector<int> outRow, outPre;
  etTransInfOutRows(idxOutput, evid.size(), outRow, outPre);
  int nOut = (int)outPre.size();
  std::vector<int> mate(nOut, -1), known(nOut, 0), isClassic(nOut, 0), seed;
  etTransInfSeed(pairs, classic, outRow, outPre, amt, mate, known, isClassic, seed);
  if (seed.empty()) return IntegerVector(0);
  std::vector<int> nReset(nOut, 0);
  for (int r = 0; r < nOut; ++r) {
    nReset[r] = (r > 0 ? nReset[r - 1] : 0) + (evid[outPre[r]] == 3);
  }
  // group by subject, evid and rate; the output is sorted by subject
  auto key = [&](int row) {
    return std::make_tuple(id[outPre[row]], evid[outPre[row]], amt[outPre[row]]);
  };
  std::sort(seed.begin(), seed.end(), [&](int a, int b) {
    auto ka = key(a), kb = key(b);
    if (ka != kb) return ka < kb;
    return a < b;
  });
  std::vector<int> rows;
  std::vector<std::pair<int,double>> newIi; // applied last: a copy reads its source's
  bool badCount = false;
  size_t g = 0;
  while (g < seed.size()) {
    size_t gEnd = g + 1;
    while (gEnd < seed.size() && key(seed[gEnd]) == key(seed[g])) gEnd++;
    etTransInfGroupRows(rows, seed[g], nOut, outPre, id, evid, amt);
    etTransInfCountState counted =
      etTransInfPairCounted(rows, nOut, isClassic, outPre, id, evid, amt, ii, mate, known);
    if (counted == infCountBad) badCount = true;
    etTransInfPairClassic(rows, isClassic, outPre, amt, nReset, mate, known);
    if (etTransInfGroupMispaired(rows, mate, known, outPre, amt)) {
      etTransInfWriteCounts(rows, mate, outPre, amt, ii, newIi);
      etTransInfRecordPairs(rows, mate, known, outPre, amt, ret);
    } else if (counted != infCountNone) {
      etTransInfClearCounts(rows, outPre, amt, ii, newIi);
    }
    for (int r : rows) { mate[r] = -1; known[r] = 0; }
    g = gEnd;
  }
  for (const auto& w : newIi) ii[w.first] = w.second;
  if (badCount) {
    Rf_warningcall(R_NilValue, "%s",
                   _("infusions removed or moved in translated data; overlapping stops paired in time order"));
  }
  return wrap(ret);
}

// The compartment of an input record.  A classic EVID (101 and up) names its own,
// whatever the CMT column says (compartment 1 without one): the dose splits and
// the output CMT read it from here.
static inline int etTransRecordCmt(bool classicEvid, int cevid, int cmt) {
  if (!classicEvid || cevid < 100) return cmt;
  int wh, wCmt, wh100, whI, wh0;
  getWh(cevid, &wh, &wCmt, &wh100, &whI, &wh0);
  return wCmt + 1;
}

// The dose row of the k-th record a steady-state dose row i expands to: none
// (-1) for the dose itself, row i for its companions
static inline int etTransCompanionDoseRow(int k, int i) {
  return k == 0 ? -1 : i;
}

// The input row and dose row of the k-th record of an addl repeat of row i.
// Under addlKeepsCov it takes row i's covariates, except an infusion's stop
// record, which has none, as the stop of the dose it repeats (not for a
// steady-state dose, whose restart reads the records it expands to)
static inline void etTransRepeatRow(bool keeps, int k, int evid0, int evid, double amt, int i,
                                    std::vector<int> &idxInput, std::vector<int> &doseRow) {
  int wh, cmt, wh100, whI, wh0, whI0;
  getWh(evid0, &wh, &cmt, &wh100, &whI0, &wh0);
  bool regular = wh0 == EVID0_REGULAR;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  bool stop = k > 0 && regular &&
    (amt < 0 || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF);
  idxInput.push_back(keeps && !stop ? i : -1);
  doseRow.push_back(keeps && stop ? i : -1);
}

// A hand-encoded lagged steady-state infusion (classic evids, which etTrans()
// does not link): its ss record, waiting for its INFRM, start and stop
// (#2732).
struct etTransClassicSs {
  int cid, row, base;
  double amt, ii, time;
  bool infrm, start;
  int startRec; // the start's record, before sorting
  int startRow; // the start's input row
  double startIi; // the ii and addl of the start's row
  int startAddl;
  int startOcc; // its occasion (the evid=3 resets before it)
  bool startGaveUp; // it gives its stop up at a reset (etTransInfFifo)
  // the record of a stop paired by skipping the start's later repeats, else
  // -1; the ss record waits for a stop that shows there are more stops than
  // starts (#2787)
  int stopRec;
  int stopRow; // its input row, whose repeats close the start's own
  double stopEnd; // the time of its last repeat
  // written out, a repeat of another start's own stop would have taken or
  // released it (etTransClassicSsRepeat())
  bool released;
};

// A subject's hand-encoded fixed-rate starts (addl repeats included) of one
// evid less its flag and rate that no stop has closed yet, by time
struct etTransClassicSsOpened {
  int row; // input row
  // the last occasion it is open in: its own when a reset ends it and its stop
  // goes to a later start (etTransInfFifo), else INT_MAX (#2820)
  int lastOcc;
};
typedef std::multimap<double, etTransClassicSsOpened> etTransClassicSsOpen;

// A subject's hand-encoded fixed-rate starts or stops (addl repeats
// included) of one evid less its flag and rate: the occasion (the evid=3
// resets before it in time order), time, input row and record of each
struct etTransClassicSsAt {
  int occ;
  double time;
  int row;
  int rec;
};
typedef std::vector<etTransClassicSsAt> etTransClassicSsSeen;

// A hand-encoded classic record, in the order read: its record before sorting
// and input row, whether it is an addl repeat, the ii it is linked by, whether
// its compartment is lagged, and the ii and addl of its row
struct etTransClassicSsRow {
  int rec, row;
  bool repeat, lagged;
  double ii, rowIi;
  int rowAddl;
};

// One subject's waiting ss records, its open starts, and all its starts and
// stops, by (evid less its flag, rate)
struct etTransClassicSsSubj {
  std::vector<etTransClassicSsRow> rows;
  bool hasSs = false; // has a lagged ss record to link
  std::vector<std::pair<double, int>> resets; // time and record, sorted
  bool dataOrder = false; // tied records keep the order read (tieOrder="data")
  // the stop that already closed its start in open and in openOwn
  int closedRec = -1, closedOwnRec = -1;
  std::set<int> gaveUp; // start records that give their stop up at a reset
  std::vector<etTransClassicSs> wait;
  // the open starts as the records read written out row by row, and (own) with
  // the repeats of a stop paired provisionally closing its start's own (#2820)
  std::map<std::pair<int, double>, etTransClassicSsOpen> open, openOwn;
  std::map<std::pair<int, double>, etTransClassicSsSeen> starts, stops;
  // the start's input row of each stop row paired with an ss start, when
  // the two rows repeat alike: their records are that series' own (#2799)
  std::map<int, int> paired;
  std::vector<std::pair<int, int>> pairs; // (start, stop) records paired
  std::set<int> pairRecs; // and those records
  std::set<int> droppedStarts; // the start records of pairings dropped
  // and their (evid, rate, occasion)
  std::set<std::tuple<int, double, int>> droppedKeys;
  bool reread = false; // a pairing dropped: read the records again without it
  // forget what was read, keeping the pairings dropped
  void restart() {
    wait.clear();
    open.clear();
    openOwn.clear();
    starts.clear();
    stops.clear();
    paired.clear();
    pairs.clear();
    pairRecs.clear();
    closedRec = closedOwnRec = -1;
    reread = false;
  }
  // the resets sorted before record rec at `time`
  int occOf(double time, int rec) const {
    return (int)(std::upper_bound(resets.begin(), resets.end(),
                                  std::make_pair(time, dataOrder ? rec : INT_MAX)) -
                 resets.begin());
  }
};
typedef std::unordered_map<int, etTransClassicSsSubj> etTransClassicSsState;

// The first open start a stop at `time` in occasion occ may close, from `it` on
static etTransClassicSsOpen::const_iterator
etTransClassicSsNextOpen(const etTransClassicSsOpen& o,
                         etTransClassicSsOpen::const_iterator it, double time,
                         int occ) {
  while (it != o.end() && it->first <= time && it->second.lastOcc < occ) ++it;
  return it != o.end() && it->first <= time ? it : o.end();
}

// The open starts (openOwn when `own`) hand-encoded fixed-rate start or stop
// `evid` of subject cid counts against, else NULL
static etTransClassicSsOpen* etTransClassicSsOpenOf(etTransClassicSsState& st,
                                                    int cid, int evid, double amt,
                                                    bool own = false) {
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (!_rxIsFixedInf(whI) || _rxRawFlg(evid) != EVID0_REGULAR || amt == 0) return NULL;
  std::pair<int, double> key(evid - _rxRawFlg(evid), std::fabs(amt));
  return own ? &st[cid].openOwn[key] : &st[cid].open[key];
}

// Is a start of input row `row` up to `time` open, ended by a reset or not?
static bool etTransClassicSsRowOpen(const etTransClassicSsOpen& o, double time,
                                    int row) {
  for (etTransClassicSsOpen::const_iterator it = o.begin();
       it != o.end() && it->first <= time; ++it) {
    if (it->second.row == row) return true;
  }
  return false;
}

// Close the earliest open start of input row `row` up to `time`, whether or not
// a reset ended it; false when there is none
static bool etTransClassicSsCloseRow(etTransClassicSsOpen& o, double time, int row) {
  for (etTransClassicSsOpen::iterator it = o.begin();
       it != o.end() && it->first <= time; ++it) {
    if (it->second.row == row) {
      o.erase(it);
      return true;
    }
  }
  return false;
}

// Close the earliest start of o open to a stop at `time` in occasion occ: one of
// input row `ownRow` when it has any, else one a reset ended when no other is
static void etTransClassicSsClose(etTransClassicSsOpen& o, double time, int occ,
                                  int ownRow) {
  if (ownRow != -1 && etTransClassicSsCloseRow(o, time, ownRow)) return;
  etTransClassicSsOpen::const_iterator close =
    etTransClassicSsNextOpen(o, o.begin(), time, occ);
  if (close == o.end()) close = etTransClassicSsNextOpen(o, o.begin(), time, INT_MIN);
  if (close != o.end()) o.erase(close);
}

// The input row of the ss start whose repeats those of stop row i are: the stop
// is paired with it and the rows repeat alike.  Else -1, as once a pairing of
// that evid and rate dropped, unless this one is still provisional: then the
// repeats read as written out.
static int etTransClassicSsOwnRow(const etTransClassicSsSubj& subj, int i,
                                  int evid, double amt, int occ) {
  for (const etTransClassicSs& w : subj.wait) {
    if (w.stopRec >= 0 && w.stopRow == i) return w.startRow;
  }
  std::map<int, int>::const_iterator it = subj.paired.find(i);
  if (it == subj.paired.end() ||
      subj.droppedKeys.count(std::make_tuple(evid - _rxRawFlg(evid),
                                             std::fabs(amt), occ)) != 0) {
    return -1;
  }
  return it->second;
}

// Count hand-encoded fixed-rate start or stop `evid` at `time` (input row i)
// of subject cid: a start opens, a stop closes the earliest open start, or, in
// openOwn, for a stop row paired with an ss start whose row repeats alike, the
// earliest open occurrence of that row (#2787)
static void etTransClassicSsCount(etTransClassicSsState& st, int cid, int evid,
                                  double amt, double time, int i, int rec) {
  etTransClassicSsOpen* o = etTransClassicSsOpenOf(st, cid, evid, amt);
  if (o == NULL) return;
  etTransClassicSsOpen* own = etTransClassicSsOpenOf(st, cid, evid, amt, true);
  std::pair<int, double> key(evid - _rxRawFlg(evid), std::fabs(amt));
  etTransClassicSsSubj& subj = st[cid];
  int occ = subj.occOf(time, rec);
  (amt > 0 ? subj.starts : subj.stops)[key].push_back({occ, time, i, rec});
  if (amt > 0) {
    etTransClassicSsOpened start = {i, subj.gaveUp.count(rec) != 0 ? occ : INT_MAX};
    o->insert({time, start});
    own->insert({time, start});
    return;
  }
  if (subj.closedRec != rec) etTransClassicSsClose(*o, time, occ, -1);
  if (subj.closedOwnRec != rec) {
    etTransClassicSsClose(*own, time, occ,
                          etTransClassicSsOwnRow(subj, i, evid, amt, occ));
  }
  subj.closedRec = subj.closedOwnRec = -1;
}

// The open starts a stop at `time` in occasion occ may close, 0 when w's start
// is not one of them (another stop closed it as the table reads): a
// later start is never its (#2750), nor, when the stop's row repeats with the
// ii and addl of the start's row (rowIi, rowAddl), is a later addl repeat of
// w's start, which the stop's repeats close; `skipped` says whether such a
// repeat was left out
static int etTransClassicSsOpenAt(const etTransClassicSsOpen* o, double time,
                                  int occ, const etTransClassicSs& w, double rowIi,
                                  int rowAddl, bool& skipped) {
  skipped = false;
  if (o == NULL) return 0;
  bool repeats = rowIi > 0.0 && rowAddl > 0 && rowIi == w.startIi &&
    rowAddl == w.startAddl;
  int ret = 0;
  bool ownOpen = false;
  for (etTransClassicSsOpen::const_iterator it =
         etTransClassicSsNextOpen(*o, o->begin(), time, occ);
       it != o->end(); it = etTransClassicSsNextOpen(*o, std::next(it), time, occ)) {
    if (!repeats || it->second.row != w.startRow || it->first <= w.time) ret++;
    else skipped = true;
    if (it->second.row == w.startRow && it->first == w.time) ownOpen = true;
  }
  return ownOpen ? ret : 0;
}

// etTransClassicSsOpenAt() with the repeats of a provisional stop closing its
// start's own (own); when that does not say whose stop it is, as the table
// reads written out (open)
static int etTransClassicSsNOpen(const etTransClassicSsOpen* own,
                                 const etTransClassicSsOpen* open, double time,
                                 int occ, const etTransClassicSs& w,
                                 double rowIi, int rowAddl, bool& skipped) {
  int nOpen = etTransClassicSsOpenAt(own, time, occ, w, rowIi, rowAddl, skipped);
  if (nOpen == 1 || w.released) return nOpen;
  return etTransClassicSsOpenAt(open, time, occ, w, rowIi, rowAddl, skipped);
}

// Does a hand-encoded INFRM (isInfrm), start (amt > 0) or fixed-rate stop
// fit waiting ss record w?  Each ss record takes one of each.
static inline bool etTransClassicSsFits(const etTransClassicSs& w, bool isInfrm,
                                        double amt, double ii, double time,
                                        bool fixedInf) {
  if (isInfrm) return !w.infrm && amt == -w.amt && ii == w.ii && time == w.time;
  // a stop closes the start whatever its ii, as etTransClassicSsCount() counts it
  if (amt < 0) return w.start && fixedInf && amt == -w.amt && time >= w.time;
  return ii == 0.0 && !w.start && amt == w.amt && time == w.time;
}

// Did w's start give its stop up at a reset before occasion occ?
static inline bool etTransClassicSsEnded(const etTransClassicSs& w, int occ) {
  return w.startGaveUp && w.startOcc < occ;
}

// Drop the provisional pairing of ss record w: what was read after it may rest
// on it, so the records are read again without it (#2787, #2820)
static void etTransClassicSsDrop(etTransClassicSsSubj& subj,
                                 const etTransClassicSs& w) {
  subj.droppedStarts.insert(w.startRec);
  subj.droppedKeys.insert(std::make_tuple(w.base, std::fabs(w.amt), w.startOcc));
  subj.reread = true;
}

// Drop the unpaired ss records of `base` that a stop (amt < 0) fits: its
// owner is not known
static void etTransClassicSsDropStop(std::vector<etTransClassicSs>& wait, int base,
                                     double amt, double ii, double time) {
  wait.erase(std::remove_if(wait.begin(), wait.end(),
                            [&](const etTransClassicSs& w) {
                              return w.stopRec < 0 && w.base == base &&
                                etTransClassicSsFits(w, false, amt, ii, time, true);
                            }), wait.end());
}

// Mark the ss records that a repeat of another start's own stop fits: written
// out, that stop would have taken or released them
static void etTransClassicSsMarkReleased(std::vector<etTransClassicSs>& wait,
                                         int base, double amt, double ii,
                                         double time, int occ) {
  for (etTransClassicSs& w : wait) {
    if (w.base == base && !etTransClassicSsEnded(w, occ) &&
        etTransClassicSsFits(w, false, amt, ii, time, true)) {
      w.released = true;
    }
  }
}

// Index in `wait` of the ss record that a hand-encoded record takes, or -1.
// Sets `unknown` when a stop's owner is not known and the fitting ss records
// are dropped from `wait`, and `skipped` when the stop's pairing skips the
// start's later repeats (#2787).
static int etTransClassicSsPick(std::vector<etTransClassicSs>& wait, int base,
                                bool isInfrm, double amt, double ii, double time,
                                int occ, bool fixedInf,
                                const etTransClassicSsOpen* own,
                                const etTransClassicSsOpen* open,
                                const std::set<int>& droppedStarts,
                                double rowIi, int rowAddl, bool& unknown,
                                bool& skipped) {
  bool isStop = !isInfrm && amt < 0;
  int found = -1;
  skipped = false;
  for (size_t k = 0; k < wait.size(); ++k) {
    if (wait[k].stopRec >= 0 || wait[k].base != base ||
        !etTransClassicSsFits(wait[k], isInfrm, amt, ii, time, fixedInf)) {
      continue;
    }
    if (!isStop) {
      // a start goes to the ss record whose INFRM it follows, when there is one
      if (found == -1 || (!isInfrm && wait[k].infrm && !wait[found].infrm)) {
        found = (int)k;
      }
      if (isInfrm || wait[k].infrm) break;
      continue;
    }
    // once its pairing dropped, a start's stop is judged as written out
    bool asWritten = droppedStarts.count(wait[k].startRec) != 0;
    // a start from before a reset keeps this stop only when no other is open,
    // ended by the reset or not (INT_MIN)
    bool ended = etTransClassicSsEnded(wait[k], occ), kSkipped = false;
    int nOpen = etTransClassicSsNOpen(own, open, time, wait[k].startOcc < occ ? INT_MIN : occ,
                                      wait[k], rowIi, asWritten ? 0 : rowAddl, kSkipped);
    if (ended && nOpen != 1) {
      // left to the existing pairing, or it could take a later start's stop
      wait.erase(wait.begin() + k--);
      continue;
    }
    if (found != -1 || nOpen != 1) {
      // whose stop this is is not known: leave these ss records unpaired
      etTransClassicSsDropStop(wait, base, amt, ii, time);
      unknown = true;
      return -1;
    }
    found = (int)k;
    skipped = kSkipped;
  }
  return found;
}

// A stop at `time` with no open start left to close (more stops than
// starts) that fits ss record w, no later than the last repeat of the stop
// w's start was paired with by skipping its repeats: that stop was read as
// closing w's start's occurrences in order, which holds only when there are
// as many stops as starts, so the data does not say whose stop either is
// (#2787).  Drop the pairing.  A stop past that series is another series'.
static void etTransClassicSsUnpairLate(etTransClassicSsSubj& subj,
                                       const etTransClassicSsOpen* open,
                                       int base, double amt, double ii,
                                       double time, int occ, bool fixedInf) {
  if (open != NULL &&
      etTransClassicSsNextOpen(*open, open->begin(), time, occ) != open->end()) {
    return;
  }
  for (const etTransClassicSs& w : subj.wait) {
    if (w.stopRec >= 0 && w.base == base && time <= w.stopEnd &&
        !etTransClassicSsEnded(w, occ) &&
        etTransClassicSsFits(w, false, amt, ii, time, fixedInf)) {
      etTransClassicSsDrop(subj, w);
    }
  }
}

// For hand-encoded classic record `rec` (input row i), the input row of the
// lagged ss record whose INFRM or start it is, else -1; a stop is paired with
// that ss record's start in `pairs` (and needs no link).  Without this,
// co-timed twins sort apart from their companions and lose them (#2732).  A
// companion follows its ss record in the data and the first waiting ss record
// it fits takes it.  A stop is paired only when that start is the one open
// start of its evid and rate: otherwise (a time-sorted table) the data does
// not say whose stop it is, and the ss records it fits are left to the
// existing pairing.  rowIi and rowAddl are the ii and addl of input row i.
static int etTransClassicSsFind(etTransClassicSsState& st, int cid,
                                int i, int rec, int evid, double amt, double ii,
                                double time, bool lagged, double rowIi,
                                int rowAddl) {
  const etTransClassicSsOpen* open = etTransClassicSsOpenOf(st, cid, evid, amt);
  const etTransClassicSsOpen* own = etTransClassicSsOpenOf(st, cid, evid, amt, true);
  std::vector<etTransClassicSs>& wait = st[cid].wait;
  int occ = st[cid].occOf(time, rec);
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  int base = evid - _rxRawFlg(evid);
  bool fixedInf = _rxIsFixedInf(whI);
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) {
    if (lagged && amt > 0 && (fixedInf || whI == EVIDF_MODEL_RATE_ON ||
                              whI == EVIDF_MODEL_DUR_ON)) {
      wait.push_back({cid, i, base, amt, ii, time, false, false, -1, -1, 0.0, 0, 0, false, -1, -1, 0.0, false});
    }
    return -1;
  }
  bool isInfrm = wh0 == EVID0_INFRM;
  if (!isInfrm && _rxRawFlg(evid) != EVID0_REGULAR) return -1;
  bool isStop = !isInfrm && amt < 0;
  if (isStop) {
    etTransClassicSsUnpairLate(st[cid], own, base, amt, ii, time, occ, fixedInf);
    if (st[cid].reread) return -1;
  }
  bool unknown = false;
  bool skipped = false;
  int found = etTransClassicSsPick(wait, base, isInfrm, amt, ii, time, occ,
                                   fixedInf, own, open, st[cid].droppedStarts,
                                   rowIi, rowAddl, unknown, skipped);
  if (unknown || found == -1) return -1;
  etTransClassicSs& w = wait[found];
  int row = w.row;
  if (isInfrm) {
    w.infrm = true;
  } else if (!isStop) {
    w.start = true;
    w.startRec = rec;
    w.startRow = i;
    w.startIi = rowIi;
    w.startAddl = rowAddl;
    w.startOcc = occ;
    w.startGaveUp = st[cid].gaveUp.count(rec) != 0;
    // a modeled stop is the record after its start, never paired here
    if (!fixedInf) wait.erase(wait.begin() + found);
  } else {
    st[cid].pairs.emplace_back(w.startRec, rec);
    // it closes the start it is paired with, ended by a reset or not
    if (etTransClassicSsCloseRow(*etTransClassicSsOpenOf(st, cid, evid, amt),
                                 w.time, w.startRow)) {
      st[cid].closedRec = rec;
    }
    if (etTransClassicSsCloseRow(*etTransClassicSsOpenOf(st, cid, evid, amt, true),
                                 w.time, w.startRow)) {
      st[cid].closedOwnRec = rec;
    }
    st[cid].pairRecs.insert(w.startRec);
    st[cid].pairRecs.insert(rec);
    if (rowAddl > 0 && rowIi == w.startIi && rowAddl == w.startAddl) {
      st[cid].paired[i] = w.startRow;
    }
    row = -1;
    if (skipped) {
      // paired by skipping the start's later repeats: a stop left over would
      // show this one may not be the first (#2787)
      w.stopRec = rec;
      w.stopRow = i;
      w.stopEnd = time + rowIi * rowAddl;
    } else {
      wait.erase(wait.begin() + found);
    }
  }
  return row;
}

// Once every record is read: a stop paired by skipping its start's later
// repeats keeps that pairing only when time order also gives the stop to the
// start: the start's rank among the starts matches the stop's among the stops
// that close an open start, as the existing pairing reads them.  The records
// of other pairs are left out, and, until a pairing of that evid and rate
// (and occasion) drops, those of other ss series paired with stop rows that
// repeat alike.
// Otherwise either of two starts could own the stop (another start between
// the ss start and its stop, or before it and still open), and the pairing is
// dropped so the records pair as they do written out row by row; a drop can
// change another pairing's ranks, so the records are read and ranked again until
// none drops (#2799).
// Co-timed starts or stops have no time order to go by and keep the pairing.
// A start that gives its stop up at an evid=3 reset is not ranked, unless w's
// own did (#2820).
static void etTransClassicSsRank(etTransClassicSsSubj& subj) {
  std::vector<etTransClassicSs>& wait = subj.wait;
  for (const etTransClassicSs& w : wait) {
    if (w.stopRec < 0) continue;
    std::pair<int, double> key(w.base, std::fabs(w.amt));
    // once a pairing of this evid and rate drops, the rest pair in time
    // order: only the records of the pairs settled at read are left out,
    // and the other provisional ones are ranked with the rest
    bool keyDropped = subj.droppedKeys.count(
      std::make_tuple(w.base, key.second, w.startOcc)) != 0;
    std::set<int> provRecs;
    if (keyDropped) {
      for (const etTransClassicSs& w2 : wait) {
        if (w2.stopRec < 0 || &w2 == &w ||
            key != std::make_pair(w2.base, std::fabs(w2.amt))) {
          continue;
        }
        provRecs.insert(w2.startRec);
        provRecs.insert(w2.stopRec);
      }
    }
    std::set<int> other;
    for (const auto& pr : subj.paired) {
      if (keyDropped || pr.first == w.stopRow) continue;
      other.insert(pr.first);
      if (pr.second != w.startRow) other.insert(pr.second);
    }
    const etTransClassicSsSeen& starts = subj.starts[key];
    const etTransClassicSsSeen& stops = subj.stops[key];
    auto left = [&](const etTransClassicSsAt& r) {
      return other.count(r.row) == 0 &&
        (r.rec == w.startRec || r.rec == w.stopRec ||
         provRecs.count(r.rec) != 0 || subj.pairRecs.count(r.rec) == 0);
    };
    // the starts and stops left, in time order and at a tie in record
    // order, as the records sort: (when, record, 0 start or 1 stop)
    std::vector<std::tuple<double, int, int>> ev;
    double startAt = 0.0, stopAt = 0.0;
    for (const auto& r : starts) {
      if (!left(r)) continue;
      ev.emplace_back(r.time, r.rec, 0);
      if (r.rec == w.startRec) startAt = r.time;
    }
    for (const auto& r : stops) {
      if (!left(r)) continue;
      ev.emplace_back(r.time, r.rec, 1);
      if (r.rec == w.stopRec) stopAt = r.time;
    }
    std::sort(ev.begin(), ev.end());
    etTransInfFifo fifo;
    for (const auto& e : ev) {
      fifo.add(std::get<2>(e) == 0, subj.occOf(std::get<0>(e), std::get<1>(e)));
    }
    fifo.pair();
    // a start the reset ended was read as this stop's only owner: rank them all
    bool ended = etTransClassicSsEnded(w, subj.occOf(stopAt, w.stopRec));
    // ranks [lo, hi] of the start among starts, and of the stop among
    // the stops that close an open start.  A co-timed start of a dropped
    // pairing, or any once one has dropped, goes in record order, as the
    // existing pairing takes it.
    int startLo = 0, startHi = -1, stopLo = 0, stopHi = -1, open = 0;
    for (size_t a = 0; a < ev.size(); ++a) {
      if (fifo.gaveUp[a] && !ended) continue;
      const auto& e = ev[a];
      double when = std::get<0>(e);
      if (std::get<2>(e) == 0) {
        open++;
        int rec = std::get<1>(e);
        bool tied = when == startAt && rec != w.startRec &&
          (keyDropped || subj.droppedStarts.count(rec) != 0);
        if (when < startAt || (tied && rec < w.startRec)) startLo++;
        if (when < startAt || (when == startAt && !(tied && rec > w.startRec))) {
          startHi++;
        }
      } else if (open > 0) {
        open--;
        if (when < stopAt) stopLo++;
        if (when <= stopAt) stopHi++;
      }
    }
    if (std::max(startLo, stopLo) <= std::min(startHi, stopHi)) continue;
    etTransClassicSsDrop(subj, w);
    return;
  }
}

// An addl repeat of hand-encoded record `evid`: a stop leaves the waiting ss
// records it fits unpaired, as it does written out as a row of its own, then the
// record is counted (#2787, #2820)
static void etTransClassicSsRepeat(etTransClassicSsState& st, int cid, int evid,
                                   double amt, double ii, double time, int i,
                                   int rec) {
  const etTransClassicSsOpen* own = etTransClassicSsOpenOf(st, cid, evid, amt, true);
  if (own != NULL && amt < 0) {
    int occ = st[cid].occOf(time, rec);
    int base = evid - _rxRawFlg(evid);
    int ownRow = etTransClassicSsOwnRow(st[cid], i, evid, amt, occ);
    if (ownRow == -1 || !etTransClassicSsRowOpen(*own, time, ownRow)) {
      etTransClassicSsUnpairLate(st[cid], own, base, amt, ii, time, occ, true);
    }
    if (ownRow == -1) {
      // it takes no ss start: the rows of the starts before it may follow
      etTransClassicSsDropStop(st[cid].wait, base, amt, ii, time);
    } else {
      etTransClassicSsMarkReleased(st[cid].wait, base, amt, ii, time, occ);
    }
  }
  etTransClassicSsCount(st, cid, evid, amt, time, i, rec);
}

// The starts among a subject's hand-encoded fixed-rate records that give their
// stop up at an evid=3 reset, read in time order (#2820)
static void etTransClassicSsGiveUp(etTransClassicSsSubj& subj,
                                   const std::vector<int>& evid,
                                   const std::vector<double>& amt,
                                   const std::vector<double>& time) {
  if (subj.resets.empty()) return;
  std::map<std::pair<int, double>, std::vector<std::pair<double, int>>> recs;
  for (const etTransClassicSsRow& r : subj.rows) {
    int wh, cmt, wh100, whI, wh0, e = evid[r.rec];
    getWh(e, &wh, &cmt, &wh100, &whI, &wh0);
    if (!_rxIsFixedInf(whI) || _rxRawFlg(e) != EVID0_REGULAR || amt[r.rec] == 0) continue;
    recs[std::make_pair(e, std::fabs(amt[r.rec]))].emplace_back(time[r.rec], r.rec);
  }
  for (auto& kv : recs) {
    std::sort(kv.second.begin(), kv.second.end());
    etTransInfFifo fifo;
    for (const auto& r : kv.second) {
      fifo.add(amt[r.second] > 0, subj.occOf(r.first, r.second));
    }
    fifo.pair();
    for (size_t a = 0; a < kv.second.size(); ++a) {
      if (fifo.gaveUp[a]) subj.gaveUp.insert(kv.second[a].second);
    }
  }
}

// etTransClassicSsFind(), then count the record as an open or closed start
static int etTransClassicSsLink(etTransClassicSsState& st, int cid,
                                int i, int rec, int evid, double amt, double ii,
                                double time, bool lagged, double rowIi,
                                int rowAddl) {
  int ret = etTransClassicSsFind(st, cid, i, rec, evid, amt, ii, time, lagged,
                                 rowIi, rowAddl);
  etTransClassicSsCount(st, cid, evid, amt, time, i, rec);
  return ret;
}

// Link the hand-encoded classic records once every row is read, when the
// evid=3 resets and the times they restart are known: doseRow of each INFRM and
// start of a lagged ss record, and `pairs` of its start and stop
static void etTransClassicSsLinkAll(etTransClassicSsState& st,
                                    const std::vector<int>& id,
                                    const std::vector<int>& evid,
                                    const std::vector<double>& amt,
                                    const std::vector<double>& time,
                                    bool dataOrder, std::vector<int>& doseRow,
                                    std::vector<std::pair<int,int>>& pairs) {
  if (st.empty()) return;
  for (size_t j = 0; j < evid.size(); ++j) {
    if (evid[j] != 3) continue;
    etTransClassicSsState::iterator sv = st.find(id[j]);
    if (sv != st.end()) sv->second.resets.emplace_back(time[j], (int)j);
  }
  for (auto& sv : st) {
    etTransClassicSsSubj& subj = sv.second;
    if (!subj.hasSs) continue;
    subj.dataOrder = dataOrder;
    std::sort(subj.resets.begin(), subj.resets.end());
    etTransClassicSsGiveUp(subj, evid, amt, time);
    // each reading again drops one more pairing at least, so this ends
    do {
      subj.restart();
      for (const etTransClassicSsRow& r : subj.rows) {
        if (r.repeat) {
          etTransClassicSsRepeat(st, sv.first, evid[r.rec], amt[r.rec], r.ii,
                                 time[r.rec], r.row, r.rec);
        } else {
          doseRow[r.rec] =
            etTransClassicSsLink(st, sv.first, r.row, r.rec, evid[r.rec],
                                 amt[r.rec], r.ii, time[r.rec], r.lagged, r.rowIi,
                                 r.rowAddl);
        }
        if (subj.reread) break;
      }
      if (!subj.reread) etTransClassicSsRank(subj);
    } while (subj.reread);
    pairs.insert(pairs.end(), subj.pairs.begin(), subj.pairs.end());
  }
}

// Shift the times after each evid=3 reset that restarts time past those before
// it; as.data.frame() takes the shift back out
static void etTransShiftResets(const std::vector<int>& id,
                               const std::vector<int>& evid, double maxShift,
                               std::vector<double>& time) {
  int lastId = NA_INTEGER;
  double curShift = 0.0;
  for (size_t j = 0; j < evid.size(); ++j) {
    if (lastId != id[j]) {
      lastId = id[j];
      curShift = 0.0;
    }
    if (evid[j] == 3) curShift += maxShift;
    time[j] += curShift;
  }
}

// A row that is a dose whatever its other columns hold; evidMode 0 reads
// 'amt' alone, 1 an 'evid' column and 2 an 'mdv' column standing in for it
static inline bool etTransRowSurelyDose(int i, const IntegerVector &inEvid,
                                        int evidMode, const NumericVector &inAmt,
                                        bool hasAmt) {
  bool hasDoseAmt = hasAmt && !ISNAN(inAmt[i]) && inAmt[i] != 0.0;
  if (evidMode == 0) return hasDoseAmt;
  int e = inEvid[i];
  if (IntegerVector::is_na(e)) return false;
  if (evidMode == 2) return e == 1 && hasDoseAmt;
  return e == 1 || (e >= 4 && e <= 7) || e >= 100;
}

// addlDropPastObs needs a model that reads no later record: no evid_()
// pushes (a pushed observation can fall past the data) and no lead(),
// last() or negative lag()
static inline bool etTransAddlDropModelOk(const List &mv) {
  IntegerVector flags = as<IntegerVector>(mv[RxMv_flags]);
  if (flags[RxMvFlag_evid_] != 0) return false;
  CharacterVector model = as<CharacterVector>(mv[RxMv_model]);
  if (model.size() == 0) return false;
  std::string norm = as<std::string>(model[0]);
  static const std::regex laterRecord("(^|[^A-Za-z0-9_.])((lead0?|last)\\(|lag0?\\([^,()]*,\\s*-)");
  return !std::regex_search(norm, laterRecord);
}

// addlDropPastObs: each subject's latest input row, after which addl repeats
// cannot change any other record.  Only subjects with a row that is neither
// surely a dose nor a reset (an observation, evid 2 or anything unsure) get one,
// and not a subject whose time moves back (a time reset).
static inline std::unordered_map<int, double>
etTransLastOutTime(const NumericVector &inTime, const IntegerVector &inId,
                   bool hasId, const IntegerVector &inEvid, int evidMode,
                   const NumericVector &inAmt, bool hasAmt) {
  std::unordered_map<int, double> ret;
  std::unordered_set<int> movesBack, hasOut;
  int lid = NA_INTEGER;
  double lt = NA_REAL;
  for (int i = 0; i < inTime.size(); ++i) {
    double t = inTime[i];
    if (ISNAN(t)) continue;
    int cid0 = hasId ? inId[i] : 1;
    if (lid == cid0 && t < lt) movesBack.insert(cid0);
    lid = cid0;
    lt = t;
    // a reset is not an observation
    bool isReset = evidMode == 1 && inEvid[i] == 3;
    if (!isReset && !etTransRowSurelyDose(i, inEvid, evidMode, inAmt, hasAmt)) {
      hasOut.insert(cid0);
    }
    auto it = ret.find(cid0);
    if (it == ret.end()) ret[cid0] = t;
    else if (t > it->second) it->second = t;
  }
  for (auto it = ret.begin(); it != ret.end(); ) {
    if (movesBack.count(it->first) || !hasOut.count(it->first)) {
      it = ret.erase(it);
    } else {
      ++it;
    }
  }
  return ret;
}

// The time after which an addl series stops (Inf: it does not).  A dose into
// an alag() compartment never stops, as its lag could move a repeat earlier,
// nor a classic infusion record, whose start and stop rows repeat apart.
static inline double etTransAddlStop(const std::unordered_map<int, double> &lastOut,
                                     int nOcc, int cid, bool classicEvid,
                                     int cevid, int cmt,
                                     const IntegerVector &curAlag,
                                     const IntegerVector &knotSplit) {
  if (nOcc <= 1 || lastOut.empty()) return R_PosInf;
  auto it = lastOut.find(cid);
  if (it == lastOut.end()) return R_PosInf;
  int dcmt = cmt;
  if (classicEvid) {
    int wh, wCmt, wh100, whI, wh0;
    getWh(cevid, &wh, &wCmt, &wh100, &whI, &wh0);
    if (whI != 0) return R_PosInf;
    dcmt = wCmt + 1;
  }
  for (int jj = 0; jj < curAlag.size(); ++jj) {
    if (dcmt == curAlag[jj]) return R_PosInf;
    for (int kk = 1; kk < knotSplit.size(); ++kk) {
      if (dcmt == knotSplit[0] && knotSplit[kk] == curAlag[jj]) return R_PosInf;
    }
  }
  return it->second;
}

// The dose row of a promoted infusion stop: its input row when it has one
static inline int etTransPromotedDoseRow(int idxIn, int cur) {
  return idxIn >= 0 ? idxIn : cur;
}

// Input row -> output row (0-based, in outPre order) of each dose row's own
// record, by input row and, when cmt is given, by input row and compartment.
// Not the time knot (evid 8) carrying its covariates, which can sort before
// it with tieOrder = "data" (#2619).
// `wanted` marks the input rows some link names; the rest are never looked up,
// so inserting them only costs a map node apiece
static void etTransLinkInputRows(const std::vector<int>& outPre,
                                 const std::vector<int>& idxInput,
                                 const std::vector<char>& recImplied,
                                 const std::vector<int>& evid,
                                 const std::vector<int>& cmt,
                                 const std::vector<char>& wanted,
                                 std::unordered_map<int, int>& inputRow,
                                 std::map<std::pair<int, int>, int>& inputRowCmt) {
  bool hasImplied = recImplied.size() == idxInput.size();
  bool hasCmt = cmt.size() == idxInput.size();
  for (int r = 0; r < (int)outPre.size(); ++r) {
    int q = outPre[r];
    if (idxInput[q] < 0 || (hasImplied && recImplied[q]) || evid[q] == 8) continue;
    if ((size_t)idxInput[q] >= wanted.size() || !wanted[idxInput[q]]) continue;
    inputRow.emplace(idxInput[q], r);
    if (hasCmt) inputRowCmt.emplace(std::make_pair(idxInput[q], cmt[q]), r);
  }
}

// (record, linked) 1-based output-row pairs from `link`, the input row each
// record is linked to (-1 for none), to the record standing in for that input
// row, which carries its covariates: the records a dose row expands to
// (rxDoseRow) and the addl repeats that do not keep their covariates
// (rxAddlCovDose).  A row splitInfusion() copies into several compartments has
// a record in each; given `cmt`, a record links to the one in its own
// compartment (#2619), else to the row's first record.
static IntegerVector etTransRowLinkAttr(const std::vector<int>& link,
                                        const std::vector<int>& idxInput,
                                        const std::vector<char>& recImplied,
                                        const std::vector<int>& idxOutput,
                                        const std::vector<int>& evid,
                                        const std::vector<int>& cmt) {
  if (link.size() != idxInput.size()) return IntegerVector(0);
  // the input rows the links name, which are the only ones looked up below
  int maxP = -1;
  for (size_t i = 0; i < link.size(); ++i) {
    if (link[i] > maxP) maxP = link[i];
  }
  if (maxP < 0) return IntegerVector(0);
  std::vector<char> wanted((size_t)maxP + 1, 0);
  for (size_t i = 0; i < link.size(); ++i) {
    if (link[i] >= 0) wanted[link[i]] = 1;
  }
  std::vector<int> outRow, outPre;
  etTransInfOutRows(idxOutput, idxInput.size(), outRow, outPre);
  bool hasCmt = cmt.size() == idxInput.size();
  std::unordered_map<int, int> inputRow;
  std::map<std::pair<int, int>, int> inputRowCmt;
  etTransLinkInputRows(outPre, idxInput, recImplied, evid, cmt, wanted,
                       inputRow, inputRowCmt);
  std::vector<int> ret;
  for (int r = 0; r < (int)outPre.size(); ++r) {
    int p = link[outPre[r]];
    if (p < 0) continue;
    int to = -1;
    if (hasCmt) {
      auto ic = inputRowCmt.find(std::make_pair(p, cmt[outPre[r]]));
      if (ic != inputRowCmt.end() && ic->second < r) to = ic->second;
    }
    if (to == -1) {
      auto it = inputRow.find(p);
      if (it != inputRow.end()) to = it->second;
    }
    if (to == -1 || to >= r) continue;
    ret.push_back(r + 1);
    ret.push_back(to + 1);
  }
  return wrap(ret);
}

List rxModelVars_(const RObject &obj); // model variables section

// The ".rxode2.lst" of inData when it is a table etTrans() translated for the
// model whose lib.name is libName, R_NilValue otherwise: an untranslated
// table, or one translated for another model, whose columns and covariate
// positions follow that model.  A list too short, or without a lib.name
// string, gives R_NilValue too.
static SEXP rxEtTranLstFor(SEXP inData, const std::string &libName) {
  if (!Rf_inherits(inData, "rxEtTran")) return R_NilValue;
  SEXP e0 = Rf_getAttrib(Rf_getAttrib(inData, R_ClassSymbol), Rf_install(".rxode2.lst"));
  if (TYPEOF(e0) != VECSXP || Rf_xlength(e0) <= RxTrans_allTimeVar) return R_NilValue;
  SEXP lib = VECTOR_ELT(e0, RxTrans_lib_name);
  if (TYPEOF(lib) != STRSXP || Rf_xlength(lib) != 1 ||
      STRING_ELT(lib, 0) == NA_STRING) return R_NilValue;
  if (libName != CHAR(STRING_ELT(lib, 0))) return R_NilValue;
  return e0;
}

// Whether etTrans(inData, obj, allTimeVar = FALSE) hands back inData as it
// is: inData was translated for model obj, and not with allTimeVar (a table
// etTrans() collapses).  A table of class "rxEtTran" that has lost its
// ".rxode2.lst" gives false, so it goes to etTrans() like any other table.
bool rxEtTranForModel(SEXP inData, const RObject &obj) {
  if (!Rf_inherits(inData, "rxEtTran")) return false;
  List mv = rxModelVars_(obj);
  CharacterVector trans = mv[RxMv_trans];
  SEXP e0 = rxEtTranLstFor(inData, as<std::string>(trans[RxMvTrans_lib_name]));
  if (Rf_isNull(e0)) return false;
  SEXP atv = VECTOR_ELT(e0, RxTrans_allTimeVar);
  if (TYPEOF(atv) != LGLSXP || Rf_xlength(atv) != 1 ||
      LOGICAL(atv)[0] == NA_LOGICAL) return false;
  return !LOGICAL(atv)[0];
}

// Test hook: rxEtTranForModel(inData, obj) for R
extern "C" SEXP _rxTestEtTranForModel(SEXP inData, SEXP obj) {
BEGIN_RCPP
  return Rf_ScalarLogical(rxEtTranForModel(inData, RObject(obj)));
END_RCPP
}

// Dose records whose modeled rate()/dur() request does not match the model
// (rxSolve(checkModeledRateDur=)), counted per compartment (state index).
struct etTransModeledCheck {
  std::map<int, int> notRequested; // a bolus into a cmt with rate()/dur()
  std::map<int, int> rateMissing;  // rate=-1 without rate(cmt)
  std::map<int, int> durMissing;   // rate=-2 without dur(cmt)
  std::map<int, int> splitBolus;   // split bolus copies into a cmt with rate()/dur()
  std::map<int, int> splitNoInf;   // mixed split infusion target without rate()/dur()
};

// A split directive's copy of a dose record into target cmt (#1668)
static inline void etTransModeledCheckSplit(etTransModeledCheck& chk,
                                            const IntegerVector& stateProp,
                                            int cmt, int whI, bool plainBolus,
                                            bool infTarget) {
  if (cmt < 1 || cmt > stateProp.size()) return;
  int prop = stateProp[cmt - 1];
  bool hasRate = (prop & 8) != 0, hasDur = (prop & 16) != 0;
  if (whI == EVIDF_MODEL_RATE_ON) {
    if (!hasRate) chk.rateMissing[cmt]++;
  } else if (whI == EVIDF_MODEL_DUR_ON) {
    if (!hasDur) chk.durMissing[cmt]++;
  } else if (plainBolus) {
    if (hasRate || hasDur) {
      chk.splitBolus[cmt]++;
    } else if (infTarget) {
      chk.splitNoInf[cmt]++;
    }
  }
}

static inline void etTransModeledCheckAdd(etTransModeledCheck& chk,
                                          const IntegerVector& stateProp,
                                          int cmt, int rateI, int splitSrc) {
  // a split directive's source routes its own copies, so it is not checked
  if (cmt < 1 || cmt > stateProp.size() || cmt == splitSrc) return;
  int prop = stateProp[cmt - 1];
  bool hasRate = (prop & 8) != 0, hasDur = (prop & 16) != 0;
  if (rateI == 9) {
    if (!hasRate) chk.rateMissing[cmt]++;
  } else if (rateI == 8) {
    if (!hasDur) chk.durMissing[cmt]++;
  } else if (rateI == 0 && (hasRate || hasDur)) {
    chk.notRequested[cmt]++;
  }
}

static inline std::string etTransModeledCheckList(const std::map<int, int>& m,
                                                  const IntegerVector& stateProp,
                                                  bool showProp) {
  CharacterVector nm = stateProp.attr("names");
  std::string ret;
  for (std::map<int, int>::const_iterator it = m.begin(); it != m.end(); ++it) {
    if (!ret.empty()) ret += ", ";
    ret += "'" + std::string(CHAR(nm[it->first - 1])) + "'";
    if (showProp) {
      int prop = stateProp[it->first - 1];
      ret += (prop & 16) != 0 ? ((prop & 8) != 0 ? " (rate()/dur()" : " (dur()") : " (rate()";
      ret += ", " + std::to_string(it->second) + (it->second == 1 ? " dose)" : " doses)");
    } else {
      ret += " (" + std::to_string(it->second) + (it->second == 1 ? " dose)" : " doses)");
    }
  }
  return ret;
}

// R's warning() rather than Rf_warningcall(): with options(warn=2) the error
// then unwinds as a C++ exception, so etTrans()'s allocations are freed
static inline void etTransModeledCheckWarn1(const std::string& w) {
  Function warningR = Environment::base_namespace()["warning"];
  warningR(w, Named("call.") = false);
}

// The variables of modelVars$readFirst that the columns `names` supply.  A column
// that is a covariate supplies that parameter; one that etTrans() reads itself
// (`own`) supplies nothing; any other one is matched as a covariate is: as
// written, lower case or upper case.  `covCol` holds column i as i for the data
// and as -i-1 for `iCov`.
static void rxReadFirstCols(const CharacterVector &readFirst, const CharacterVector &names, bool icov,
                            const std::vector<int> &covCol, const std::vector<int> &covParPos,
                            const CharacterVector &pars, const std::vector<int> &own,
                            std::vector<std::string> &out) {
  if (readFirst.size() == 0) return;
  auto in = [](const CharacterVector &x, const std::string &v) {
    return std::find(x.begin(), x.end(), v) != x.end();
  };
  for (int i = 0; i < names.size(); ++i) {
    std::string name = as<std::string>(names[i]), lo = name, up = name;
    auto cov = std::find(covCol.begin(), covCol.end(), icov ? -i - 1 : i);
    if (cov != covCol.end()) {
      std::string par = as<std::string>(pars[covParPos[cov - covCol.begin()]]);
      if (in(readFirst, par)) out.push_back(par);
      // both PEAK and peak are columns and parameters, and PEAK took both
      else if (name != par && in(readFirst, name) && in(names, par)) out.push_back(name);
      continue;
    }
    if (std::find(own.begin(), own.end(), i) != own.end()) continue;
    std::transform(lo.begin(), lo.end(), lo.begin(), ::tolower);
    std::transform(up.begin(), up.end(), up.begin(), ::toupper);
    for (const std::string &v : {name, lo, up}) {
      if (!in(readFirst, v) || in(pars, v)) continue;
      out.push_back(v);
      break;
    }
  }
}

// modelVars$readFirst; none for a model compiled before it existed
CharacterVector rxReadFirstGet(List mv) {
  if (!mv.containsElementNamed("readFirst")) return CharacterVector(0);
  return as<CharacterVector>(mv["readFirst"]);
}

static inline void rxReadFirstKeep(CharacterVector &cls, const std::vector<std::string> &supplied) {
  if (!supplied.empty()) cls.attr("readFirst") = supplied;
}

static inline void etTransModeledCheckWarn(const etTransModeledCheck& chk,
                                           const IntegerVector& stateProp) {
  const char *off = _("use 'checkModeledRateDur=FALSE' to silence this");
  if (!chk.notRequested.empty()) {
    std::string w = std::string(_("bolus doses into compartments with a modeled 'rate()'/'dur()' ignore the model value: ")) +
      etTransModeledCheckList(chk.notRequested, stateProp, true) + "; " +
      _("give them 'rate=-1' for the modeled rate or 'rate=-2' for the modeled duration, or ") + off;
    etTransModeledCheckWarn1(w);
  }
  if (!chk.splitBolus.empty()) {
    std::string w = std::string(_("split bolus copies stay boluses in compartments with a modeled 'rate()'/'dur()': ")) +
      etTransModeledCheckList(chk.splitBolus, stateProp, true) + "; " +
      _("only the first target of 'splitInfusionBolus()' or the last of 'splitBolusInfusion()' becomes an infusion; ") + off;
    etTransModeledCheckWarn1(w);
  }
  if (!chk.splitNoInf.empty()) {
    std::string w = std::string(_("the infusion target of 'splitInfusionBolus()'/'splitBolusInfusion()' has no 'rate()'/'dur()', so its bolus copies stay boluses: ")) +
      etTransModeledCheckList(chk.splitNoInf, stateProp, false) + "; " + off;
    etTransModeledCheckWarn1(w);
  }
  if (!chk.rateMissing.empty()) {
    std::string w = std::string(_("doses request a modeled rate ('rate=-1') but the model has no 'rate()' for: ")) +
      etTransModeledCheckList(chk.rateMissing, stateProp, false) + "; " + off;
    etTransModeledCheckWarn1(w);
  }
  if (!chk.durMissing.empty()) {
    std::string w = std::string(_("doses request a modeled duration ('rate=-2') but the model has no 'dur()' for: ")) +
      etTransModeledCheckList(chk.durMissing, stateProp, false) + "; " + off;
    etTransModeledCheckWarn1(w);
  }
}

// Which record stands for an input row first, see etTransNotDataRows(); the
// evid 9 record of a table that is translated again never does (3)
static inline int etTransRowRank(int evid) {
  if (evid == 9) return 3;
  return evid == 8 ? 0 : (evid == 2 ? 1 : 2);
}

// The one record that stands for each input row: the record at its data time
// when alag() adds one (evid 8; knots false ignores these), else its evid 2
// record (its compartment records are not in the output), else the first that is
// not implied (an addl repeat or a record a dose expands to).  seen starts
// with the input rows that a former translation added (etTransAddedRows()).
// Returns the output rows (1-based) of all other records.
static std::vector<int> etTransNotDataRows(const std::vector<int> &idxOutput,
                                           const std::vector<int> &idxInput,
                                           const std::vector<char> &recImplied,
                                           const std::vector<int> &evid,
                                           std::vector<char> seen, bool knots) {
  std::vector<char> isData(idxInput.size(), 0);
  bool hasImplied = recImplied.size() == idxInput.size();
  for (int pass = knots ? 0 : 1; pass < 3; ++pass) {
    for (int q : idxOutput) {
      if (q < 0 || etTransRowRank(evid[q]) != pass) continue;
      int row = idxInput[q];
      if (row < 0 || (hasImplied && recImplied[q])) continue;
      if (!seen[row]) isData[q] = seen[row] = 1;
    }
  }
  std::vector<int> rows;
  int row = 0;
  for (int q : idxOutput) {
    if (q == -1) continue;
    row++;
    if (!isData[q]) rows.push_back(row);
  }
  return rows;
}

// The ".rxAdded" column of a translated table (see rxEtTransAsDataFrame_()): 1
// for a record that etTrans() added, plus 2 times the id of the split directive
// (etTransSplitId()) the row's doses went through.  -1 when there is none.
// A column of that name that is not numeric is the user's own.
static inline int etTransAddedCol(const List &inData, const CharacterVector &lName) {
  for (int c = lName.size(); c--;) {
    if (strcmp(CHAR(STRING_ELT(lName, c)), ".rxadded")) continue;
    SEXP col = inData[c];
    if (TYPEOF(col) == REALSXP || (TYPEOF(col) == INTSXP && !Rf_isFactor(col))) return c;
  }
  return -1;
}

// The ".rxAdded" column of as.data.frame(): the attributes are by row of the
// etTrans() output, and the row names say which of those a row is, also after
// subsetting ("3.1" is a repeat of row 3) and reordering
static IntegerVector etTransAddedColumn(const List &inData, SEXP addedRows, SEXP splitRows) {
  IntegerVector added(Rf_xlength(inData[0]));
  SEXP rowNames = Rf_getAttrib(inData, R_RowNamesSymbol);
  for (int k = added.size(); k--;) {
    int row = k;
    if (TYPEOF(rowNames) == INTSXP) {
      row = INTEGER(rowNames)[k] - 1;
    } else if (TYPEOF(rowNames) == STRSXP) {
      const char *nm = CHAR(STRING_ELT(rowNames, k));
      char *end;
      row = (int)strtol(nm, &end, 10) - 1;
      if (end == nm || (*end != '\0' && *end != '.')) {
        Rf_errorcall(R_NilValue, "%s",
                     _("the row names of this etTrans() table were changed; use as.data.frame() before renaming rows"));
      }
    }
    if (TYPEOF(splitRows) == INTSXP && row >= 0 && row < Rf_length(splitRows)) added[k] = 2 * INTEGER(splitRows)[row];
    if (TYPEOF(addedRows) == INTSXP &&
        std::binary_search(INTEGER(addedRows), INTEGER(addedRows) + Rf_length(addedRows), row + 1)) {
      added[k] |= 1;
    }
  }
  return added;
}

// By input row, whether the column marks it as added (so is a row bound to it, NA)
// or, for an etTrans() object, its attribute does
static std::vector<char> etTransAddedRows(const List &inData, const CharacterVector &lName) {
  std::vector<char> added(Rf_xlength(inData[0]), 0);
  int c = etTransAddedCol(inData, lName);
  SEXP addedRows = Rf_getAttrib(inData, Rf_install("rxAddedRows"));
  if (c == -1 && TYPEOF(addedRows) != INTSXP) return added;
  NumericVector col = c != -1 ? as<NumericVector>(inData[c]) :
    as<NumericVector>(etTransAddedColumn(inData, addedRows, R_NilValue));
  for (int i = col.size(); i--;) added[i] = ISNAN(col[i]) || (((int)col[i]) & 1);
  return added;
}

// By input row, the id of the split directive its doses went through (0: none),
// read from the column ".rxAdded" or, for an etTrans() object, its attribute.
// `known` is false for a table without any such mark
static std::vector<int> etTransSplitRows(const List &inData, const CharacterVector &lName, bool &known) {
  std::vector<int> ret(Rf_xlength(inData[0]), 0);
  int c = etTransAddedCol(inData, lName);
  SEXP splitRows = Rf_getAttrib(inData, Rf_install("rxSplitRows"));
  known = false;
  if (c == -1 && TYPEOF(splitRows) != INTSXP) return ret;
  NumericVector col = c != -1 ? as<NumericVector>(inData[c]) :
    as<NumericVector>(etTransAddedColumn(inData, R_NilValue, splitRows));
  for (int i = col.size(); i--;) {
    ret[i] = ISNAN(col[i]) ? 0 : ((int)col[i]) >> 1;
    known = known || ret[i] != 0;
  }
  return ret;
}

// An id (1 to 2^29) of a split directive: its kind and its compartments.  For
// splitBolus() and splitInfusion() the order of the targets does not matter
static inline int etTransSplitId(int kind, const IntegerVector &cmts) {
  std::vector<int> c(cmts.begin(), cmts.end());
  if (kind < 2) std::sort(c.begin() + 1, c.end());
  unsigned int h = 2166136261u;
  h = (h ^ (unsigned int)kind) * 16777619u;
  for (int v : c) h = (h ^ (unsigned int)v) * 16777619u;
  return (int)((h ^ (h >> 29)) & 0x1FFFFFFF) + 1;
}

// The attribute "rxSplitRows": by output row, the mark of its record (records
// added after the split have none).  Only rxEtTransAsDataFrame_() reads it: it
// stays by output row when the rows are reordered.  A model with a split
// directive sets it also when nothing was split, so that its tables have the
// same columns.
static void etTransMarkSplit(List &lstF, const std::vector<int> &splitMark, const std::vector<int> &idxOutput,
                             bool splitModel) {
  if (!splitModel && std::all_of(splitMark.begin(), splitMark.end(), [](int v) { return v == 0; })) return;
  std::vector<int> ret;
  for (int q : idxOutput) {
    if (q != -1) ret.push_back(q >= 0 && q < (int)splitMark.size() ? splitMark[q] : 0);
  }
  lstF.attr("rxSplitRows") = ret;
}

// Whether record q is a row of a translated table: it has a hand-encoded internal evid
static inline bool etTransInternalRow(int q, const std::vector<int> &idxInput, const IntegerVector &inEvid) {
  int row = idxInput[q];
  return row >= 0 && row < (int)inEvid.size() && inEvid[row] >= 100;
}

// The records [first, second) at record j's id and time, next to each other however many doses are among them
static std::pair<int, int> etCoTimedRun(const std::vector<int> &id, const std::vector<double> &time, int j) {
  int first = j, last = j + 1;
  while (first > 0 && id[first - 1] == id[j] && time[first - 1] == time[j]) --first;
  while (last < (int)id.size() && id[last] == id[j] && time[last] == time[j]) ++last;
  return std::make_pair(first, last);
}

// The record at record j's subject and time that is its copy into compartment
// cmt, with its amount, the infusion flag whI (bolusToo: or a bolus) and flag
// wh0, and not yet in taken; -1 when there is none.  The compartment comes from
// the evid: a translated table without a CMT column has none of its own
static int etTransCopyNear(int j, int cmt, int whI, int wh0, bool bolusToo, const std::vector<char> &taken,
                           const std::vector<int> &id, const std::vector<double> &time,
                           const std::vector<int> &evid, const std::vector<double> &amt,
                           const std::vector<double> &ii, const std::vector<int> &idxInput,
                           const IntegerVector &inEvid) {
  std::pair<int, int> run = etCoTimedRun(id, time, j);
  for (int q = run.first; q < run.second; ++q) {
    if (q == j || taken[q] || amt[q] != amt[j] || ii[q] != ii[j] ||
        !etTransInternalRow(q, idxInput, inEvid)) continue;
    int wq, cq, w100q, wIq, w0q;
    getWh(evid[q], &wq, &cq, &w100q, &wIq, &w0q);
    if (cq + 1 == cmt && w0q == wh0 && (wIq == whI || (bolusToo && wIq == 0))) return q;
  }
  return -1;
}

// For a table without marks: whether dose record j of a translated table has a
// copy for every target of the split directive at its time (the sort puts them
// before or after it).  A copy belongs to one dose only (taken).  In raw data a
// dose to a target at the source's time is the user's own
template <class LagBolus>
static bool etTransCopiesNearby(int j, int splitKind, const IntegerVector &cmts, const std::vector<int> &id,
                                const std::vector<double> &time, const std::vector<int> &evid,
                                const std::vector<double> &amt, const std::vector<double> &ii,
                                const std::vector<int> &idxInput, const IntegerVector &inEvid,
                                LagBolus tangentLagBolus, std::vector<char> &taken) {
  if (!etTransInternalRow(j, idxInput, inEvid)) return false;
  int splitN = cmts.size(), wh, c, wh100, whI, wh0;
  getWh(evid[j], &wh, &c, &wh100, &whI, &wh0);
  bool fixedInf = splitKind == 1 && (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR);
  std::vector<int> found; // (a target equal to the source is the source's own record)
  for (int k = 1; k < splitN; ++k) {
    if (cmts[k] == cmts[0]) continue;
    // (the copy of a fixed infusion into a tangent state of a lagged window is a bolus of its rate: the start and stop
    // are boluses there, at every translation)
    bool lagBolus = fixedInf && tangentLagBolus(cmts[k] - 1);
    int q = etTransCopyNear(j, cmts[k], whI, wh0, lagBolus, taken, id, time, evid, amt, ii, idxInput, inEvid);
    if (q < 0) break;
    taken[q] = 1; // two targets can be one compartment
    found.push_back(q);
  }
  int nOther = 0;
  for (int k = 1; k < splitN; ++k) nOther += cmts[k] != cmts[0];
  if ((int)found.size() == nOther) return nOther > 0;
  for (int q : found) taken[q] = 0;
  return false;
}

// For a model with lag() of a covariate or of time: by input row, the records a
// former translation added; empty for any other model
static std::vector<char> etTransLagInAdded(const List &mv, const CharacterVector &pars,
                                           const List &inData,
                                           const CharacterVector &lName) {
  IntegerVector flags = mv[RxMv_flags];
  if (flags.size() <= RxMvFlag_recLag || flags[RxMvFlag_recLag] == 0) {
    return std::vector<char>();
  }
  for (int p = pars.size(); p--;) {
    std::string par = as<std::string>(pars[p]);
    std::transform(par.begin(), par.end(), par.begin(), ::tolower);
    if (par == ".rxadded") {
      stop(_("'.rxAdded' marks the records etTrans() added; a model with lag() of "
             "a covariate or of time cannot use it as a covariate, rename it"));
    }
  }
  return etTransAddedRows(inData, lName);
}

// Does the lagged dose of input row `row` stand at its data time: with covariate
// data there, or as a data record of a model with such a lag()
static inline bool etTransDataTime(const std::vector<char> &inAdded, int row,
                                   bool hasCov) {
  return hasCov || (!inAdded.empty() && !inAdded[row]);
}

// Does input row `row` replace row `old` as the one a lagged dose's record at
// its data time stands for?
static inline bool etTransKnotTakes(const std::vector<char> &inAdded, int row,
                                    int old, bool oldHasCov) {
  bool oldAdded = !inAdded.empty() && inAdded[old];
  bool newAdded = !inAdded.empty() && inAdded[row];
  return oldAdded == newAdded ? !oldHasCov : oldAdded;
}

// Do rows a and b of the covariate column col differ?
static inline bool etTransCovDiffers(SEXP col, int a, int b) {
  switch (TYPEOF(col)) {
  case REALSXP: return !(REAL(col)[a] == REAL(col)[b] || (ISNAN(REAL(col)[a]) && ISNAN(REAL(col)[b])));
  case INTSXP: return INTEGER(col)[a] != INTEGER(col)[b];
  case LGLSXP: return LOGICAL(col)[a] != LOGICAL(col)[b];
  case STRSXP: return STRING_ELT(col, a) != STRING_ELT(col, b);
  default: return false;
  }
}

// The evid column of a table that holds its knots (evid 8 rows), else NULL
static inline const int *etTransKnotEvid(const IntegerVector &inEvid) {
  return std::find(inEvid.begin(), inEvid.end(), 8) == inEvid.end() ? NULL : inEvid.begin();
}

// Does data row b need a knot of its own after the one of row a?  A table that
// holds its knots gets them from those rows alone
static bool etTransRowsCovDiffer(const List &inData, const std::vector<int> &covCol,
                                 const CharacterVector &lName, const int *knotEvid, int a, int b) {
  if (knotEvid != NULL && knotEvid[b] != 8) return false;
  for (size_t c = 0; c < covCol.size(); ++c) {
    int cc = covCol[c];
    if (cc >= 0 && as<std::string>(lName[cc]) != "cmt" && etTransCovDiffers(inData[cc], a, b)) return true;
  }
  return false;
}

// Can input row `row` share the record that stands for row `old` (-1: none) at
// its data time, taking it over when it should?  A data record replaces an added
// one, never the other way around.  With a lag() of a covariate or of time
// (inAdded) two data rows keep a record each, as without a lag; so do two rows
// whose covariates differ (the later one holds from there on under locf)
template <class HasCov, class Differs>
static bool etTransKnotShared(int &old, int row, const std::vector<char> &inAdded, HasCov hasCov,
                              Differs differs) {
  if (row < 0 || row == old) return true;
  if (old >= 0 && inAdded.empty() && hasCov(old) && hasCov(row) && differs(old, row)) return false;
  if (old >= 0 && !inAdded.empty() && !inAdded[old]) return inAdded[row] != 0;
  if (old < 0 || etTransKnotTakes(inAdded, row, old, hasCov(old))) old = row;
  return true;
}

// lag()/lead() of a covariate or of time count one record per input row: for a
// model that reads one, the attribute "rxNotData" lists the other rows of the
// table.  "rxAddedRows" does so for rxEtTransAsDataFrame_(): there a lagged dose
// stands for its row, since translating it again adds its evid 8 record again
static void etTransMarkNotData(List &lstF, const IntegerVector &mvFlags,
                               const std::vector<int> &idxOutput,
                               const std::vector<int> &idxInput,
                               const std::vector<char> &recImplied,
                               const std::vector<int> &evid,
                               const List &inData, const CharacterVector &lName) {
  if (mvFlags.size() <= RxMvFlag_recLag || mvFlags[RxMvFlag_recLag] == 0) return;
  std::vector<char> added = etTransAddedRows(inData, lName);
  lstF.attr("rxNotData") = etTransNotDataRows(idxOutput, idxInput, recImplied, evid, added, true);
  lstF.attr("rxAddedRows") = etTransNotDataRows(idxOutput, idxInput, recImplied, evid, added, false);
}

//' Event translation for rxode2
//'
//' @param inData Data frame to translate
//'
//' @param obj object where model variables can be extracted from
//'
//' @param addCmt Add compartment to data frame (default `FALSE`).
//'
//' @param dropUnits Boolean to drop the units (default `FALSE`).
//'
//' @param allTimeVar Treat all covariates as if they were time-varying
//'
//' @param keepDosingOnly keep the individuals who only have dosing records and any
//'   trailing dosing records after the last observation.
//'
//' @param combineDvid is a boolean indicating if rxode2 will use `DVID` on observation
//'     records to change the `cmt` value; Useful for multiple-endpoint nlmixr models.  By default
//'     this is determined by `option("rxode2.combine.dvid")` and if the option has not been set,
//'     this is `TRUE`. This typically does not affect rxode2 simulations.
//'
//' @param keep This is a named vector of items you want to keep in the final rxode2 dataset.
//'     For added rxode2 event records (if seen), last observation carried forward will be used.
//'
//' @param addlKeepsCov This determines if the additional dosing items
//'   repeats the dose only (`FALSE`) or keeps the covariates at the
//'   record of the dose (`TRUE`)
//'
//' @param addlDropSs When there are steady state doses with an `addl`
//'   specification the steady state flag is dropped with repeated
//'   doses (when `TRUE`) or retained (when `FALSE`)
//'
//' @param ssAtDoseTime Boolean that when `TRUE` back calculates the
//'   steady concentration at the actual time of dose, otherwise when
//'   `FALSE` the doses are shifted
//'
//' @param tieOrder How records that share a subject and time are ordered:
//'   `"evid"` (the default) puts resets first, then doses, then
//'   observations; `"data"` keeps the order of the rows in `inData`, the
//'   way NONMEM processes its records.  Records a row expands to (the reset
//'   of an `evid=4` dose, `addl` repeats, infusion ends) follow that row.
//'
//' @param resetCancelsPending When `TRUE` (default), the `addl` repeats of a
//'   record that a later reset (`evid` 3 or 4) is processed after are
//'   dropped from that reset's time on, as NONMEM cancels prior doses at a
//'   reset.
//'
//' @param checkModeledRateDur When `TRUE` (default), warn when a bolus dose
//'   goes into a compartment with a modeled `rate()`/`dur()` (data `rate` is
//'   not `-1`/`-2`), or a dose requests a modeled rate/duration the model
//'   does not define.
//'
//' @param addlDropPastObs When `TRUE`, the `addl` repeats of a subject with
//'   observations stop after the first one past the subject's last record,
//'   as later ones cannot change any record before it.  Doses into
//'   an `alag()` compartment, subjects whose time moves back and models with
//'   model times (`mtime()`), `evid_()` pushes, `lead()`, `last()` or a
//'   negative `lag()` keep every repeat.  Default `FALSE`.
//'
//' @inheritParams rxSolve
//'
//' @return Object for solving in rxode2
//'
//' @keywords internal
//'
//' @export
//[[Rcpp::export]]
List etTrans(List inData, const RObject &obj, bool addCmt=false,
             bool dropUnits=false, bool allTimeVar=false,
             bool keepDosingOnly=false, Nullable<LogicalVector> combineDvid=R_NilValue,
             CharacterVector keep = CharacterVector(0),
             bool addlKeepsCov=false,
             bool addlDropSs = true,
             bool ssAtDoseTime=true,
             Nullable<List> iCov = R_NilValue,
             std::string tieOrder = "evid",
             bool resetCancelsPending = true,
             bool checkModeledRateDur = true,
             bool addlDropPastObs = false) {
#ifdef rxSolveT
  clock_t _lastT0 = clock();
#endif
  List mv = rxModelVars_(obj);
  CharacterVector pars = as<CharacterVector>(mv[RxMv_params]);
  int parn = pars.size();
  IntegerVector flags = mv[RxMv_flags];
  int nmix = flags[RxMvFlag_mix];
  int numLinSens, numLin, depotLin;
  getLinInfo(mv, numLinSens,
             numLin, depotLin);
  int numCmt = Rf_length(mv[RxMv_state]);
  // compartment numbering counts the carry states with the sensitivities
  int nCarry = getLinCarryN(mv);
  numLinSens += nCarry;
  int numSens = Rf_length(mv[RxMv_sens]) + nCarry;
  rxEtSensShift = numSens;
  int cmt1 = getCmtNum(1, numLin, numLinSens, depotLin, numCmt,
                       numSens, false);
  bool hasIcov = false;
  List iCov_;
  if (!iCov.isNull()){
    iCov_ = as<List>(iCov);
    hasIcov = true;
  }
  Environment rx = rxode2env();
  bool combineDvidB = false;
  Environment b=Rcpp::Environment::base_namespace();
  if (!combineDvid.isNull()){
    combineDvidB = (as<LogicalVector>(combineDvid))[0];
  } else {
    Function getOption = b["getOption"];
    combineDvidB = as<bool>(getOption("rxode2.combine.dvid", true));
  }
  IntegerVector curDvid = clone(as<IntegerVector>(mv[RxMv_dvid]));
  IntegerVector curAlag = clone(as<IntegerVector>(mv[RxMv_alag]));
  // the model's alag() reads a state or the dose history: stop at the data time of every lagged
  // dose, where the solve reads that lag again (a model saved without the bit
  // stops only where a covariate knot does)
  bool stateLag = Rf_length(mv[RxMv_needSort]) > 0 &&
    (as<int>(mv[RxMv_needSort]) & needSortAlagState) != 0;
  IntegerVector splitBolus = clone(as<IntegerVector>(mv[RxMv_splitBolus]));
  int splitBolusN = splitBolus.size();
  /* splitInfusion()/splitInfusionBolus()/splitBolusInfusion() are read by
   * name: an rxModelVars saved by an older rxode2 may lack them or hold them
   * at other indexes (5.1.8 had timeId at 31) */
  IntegerVector splitInfusion = mvIntByName(mv, "splitInfusion");
  IntegerVector splitInfBol = mvIntByName(mv, "splitInfusionBolus");
  IntegerVector splitBolInf = mvIntByName(mv, "splitBolusInfusion");
  // transitDose(cmt): bolus doses into cmt drive transit() only (phantom)
  IntegerVector transitDoseCmt = mvIntByName(mv, "transitDose");
  // the split directive's source then targets, for the lagged-dose knots
  IntegerVector knotSplit = splitBolusN >= 2 ? splitBolus :
    splitInfusion.size() >= 2 ? splitInfusion :
    splitInfBol.size() >= 2 ? splitInfBol : splitBolInf;
  IntegerVector statePropSplit = IntegerVector::create();
  if (TYPEOF(mv[RxMv_stateProp]) == INTSXP) {
    statePropSplit = clone(as<IntegerVector>(mv[RxMv_stateProp]));
  }
  // Every tangent* predicate below requires a state named rx_as_ (or rx_sg_,
  // for the lagged-infusion bolus), so a model with none makes all of them
  // false and the post-translation passes that act only on them do nothing.
  bool anyTangentState = false;
  if (statePropSplit.size() > 0 && statePropSplit.hasAttribute("names")) {
    CharacterVector nmS0 = statePropSplit.attr("names");
    for (int iq = 0; iq < nmS0.size() && !anyTangentState; ++iq) {
      std::string nmq = std::string(CHAR(STRING_ELT(nmS0, iq)));
      anyTangentState = nmq.compare(0, 6, "rx_as_") == 0 ||
        nmq.compare(0, 6, "rx_sg_") == 0;
    }
  }
  // an adjoint tangent copy of a moving infusion window: the state is named rx_as_<state>_<eta> and declares BOTH rate() and dur()
  // (a user's own model may declare both for one compartment; only a tangent state is marked)
  // an adjoint tangent copy of a LAGGED fixed infusion: the state is named rx_as_*, declares alag() and f() (and no rate() / dur()): its
  // copies of the start and stop records are boluses (the input derivative of a moving window is a bolus at each end); so are those of
  // a contracted second-order state rx_sg_* of the seeded adjoint (#2219)
  auto tangentLagBolus = [&](int cmt0) {
    if (cmt0 < 0 || cmt0 >= (int)statePropSplit.size()) return false;
    if (!((statePropSplit[cmt0] & 4) && (statePropSplit[cmt0] & 2)) || (statePropSplit[cmt0] & (8 | 16))) return false;
    if (!statePropSplit.hasAttribute("names")) return false;
    CharacterVector nmS = statePropSplit.attr("names");
    if (cmt0 >= nmS.size()) return false;
    std::string nm = std::string(CHAR(STRING_ELT(nmS, cmt0)));
    return nm.compare(0, 6, "rx_as_") == 0 || nm.compare(0, 6, "rx_sg_") == 0;
  };
  auto tangentNetZero = [&](int cmt0) {   // cmt0: 0-based compartment
    if (cmt0 < 0 || cmt0 >= (int)statePropSplit.size()) return false;
    if (!((statePropSplit[cmt0] & 8) && (statePropSplit[cmt0] & 16))) return false;
    if (!statePropSplit.hasAttribute("names")) return false;
    CharacterVector nmS = statePropSplit.attr("names");
    return cmt0 < nmS.size() && std::string(CHAR(STRING_ELT(nmS, cmt0))).compare(0, 6, "rx_as_") == 0;
  };
  // an adjoint tangent copy of a FIXED-RATE infusion for an eta in the bioavailability: the state is named rx_as_*, declares f() (and no
  // alag(), rate() or dur()).  The window of a fixed-rate infusion ends at ton + F D0, so d/deta of its input is the bolus A F_k at the stop and
  // nothing else: the copy's start and stop records (ii = -(source compartment + 1), the compartment whose F moves the stop) do no infusion; the
  // stop gives the bolus.
  auto tangentFOnly = [&](int cmt0) {
    if (cmt0 < 0 || cmt0 >= (int)statePropSplit.size()) return false;
    if (!(statePropSplit[cmt0] & 2) || (statePropSplit[cmt0] & (4 | 8 | 16))) return false;
    if (!statePropSplit.hasAttribute("names")) return false;
    CharacterVector nmS = statePropSplit.attr("names");
    return cmt0 < nmS.size() && std::string(CHAR(STRING_ELT(nmS, cmt0))).compare(0, 6, "rx_as_") == 0;
  };
  // an adjoint tangent copy of a MODELED infusion for an eta in the bioavailability: rx_as_*, declares f() and no alag() or dur() (rate() optional).
  // Its window is the source's (the stop moves with the source's f, rate or dur); at the stop it gets the bolus f(T) A less what its own rate()
  // infused (rate() per unit amount for a modeled duration).  The mark is ii = -(source + 1), minus another 1000 when it declares rate().
  auto tangentWinMark = [&](int cmt0, int src1) {
    if (cmt0 < 0 || cmt0 >= (int)statePropSplit.size()) return 0.0;
    if (!(statePropSplit[cmt0] & 2) || (statePropSplit[cmt0] & (4 | 16))) return 0.0;
    if (!statePropSplit.hasAttribute("names")) return 0.0;
    CharacterVector nmS = statePropSplit.attr("names");
    if (!(cmt0 < nmS.size() && std::string(CHAR(STRING_ELT(nmS, cmt0))).compare(0, 6, "rx_as_") == 0)) return 0.0;
    return -(double)(src1 + 1 + ((statePropSplit[cmt0] & 8) ? 1000 : 0));
  };
  CharacterVector trans = mv[RxMv_trans];
  if (Rf_inherits(inData,"rxEtTran")){
    // a shallow copy of the class, which holds the translation's list: the
    // table returned below gets its own, and inData keeps the caller's
    CharacterVector cls = Rf_shallow_duplicate(Rf_getAttrib(inData, R_ClassSymbol));
    if (!Rf_isNull(rxEtTranLstFor(inData, as<std::string>(trans[RxMvTrans_lib_name])))) {
      List e0 = cls.attr(".rxode2.lst");
      if (asBool(e0[RxTrans_allTimeVar], "allTimeVar") && !allTimeVar){
        LogicalVector sub0 = as<LogicalVector>(e0[RxTrans_sub0]);
        int baseSize = as<int>(e0[RxTrans_baseSize]);
        int nTv = as<int>(e0[RxTrans_nTv]);
        List lst = as<List>(e0[RxTrans_lst]);
        CharacterVector nme = as<CharacterVector>(e0[RxTrans_nme]);
        List e = clone(e0);
        e[RxTrans_baseSize] = R_NilValue;
        e[RxTrans_nTv] = R_NilValue;
        e[RxTrans_lst] = R_NilValue;
        e[RxTrans_nme] = R_NilValue;
        e[RxTrans_sub0] = R_NilValue;
        e[RxTrans_allTimeVar] = false;
        cls.attr(".rxode2.lst") = e;
        List lstF = List(baseSize+nTv);
        CharacterVector nmeF = CharacterVector(baseSize+nTv);
        int j=0;
        for (int i = 0; i < lst.size();i++){
          if (sub0[i]){
            lstF[j]=lst[i];
            nmeF[j]=nme[i];
            j++;
          }
        }
        // the rows do not change, so what is recorded about them stays
        // (rxInfPair, rxDoseRow and so on)
        Rf_copyMostAttrib(inData, lstF);
        Rf_setAttrib(lstF, R_NamesSymbol, nmeF);
        Rf_setAttrib(lstF, R_ClassSymbol, cls);
        IntegerVector tmp = lstF[0];
        Rf_setAttrib(lstF, R_RowNamesSymbol,
                     IntegerVector::create(NA_INTEGER,-tmp.size()));
        return(lstF);
      } else {
        return inData;
      }
    }
    // translated for another model: the covariates it holds apart become columns
    inData = as<List>(getRxFn(".rxEtTranConstCov")(inData, iCov));
  }
#ifdef rxSolveT
  REprintf("  Time1: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  SEXP homGroupsS = Rf_getAttrib(inData, Rf_install("rxHomGroups"));
  SEXP homIdLevelsS = Rf_getAttrib(inData, Rf_install("rxHomIdLevels"));
  bool hasHomGroups = !Rf_isNull(homGroupsS);
  bool hasHomIdLevels = !Rf_isNull(homIdLevelsS);
  // Translates events + model into translated events
  CharacterVector dName = as<CharacterVector>(Rf_getAttrib(inData, R_NamesSymbol));
  CharacterVector lName = clone(dName);
  CharacterVector diName;
  CharacterVector liName;
  if (hasIcov) {
    diName = as<CharacterVector>(Rf_getAttrib(iCov_, R_NamesSymbol));
    liName = clone(diName);
  }
  int i, idCol = -1, evidCol=-1, timeCol=-1, amtCol=-1, cmtCol=-1,
    dvCol=-1, ssCol=-1, rateCol=-1, addlCol=-1, iiCol=-1, durCol=-1, j,
    mdvCol=-1, dvidCol=-1, censCol=-1, limitCol=-1, methodCol = -1,
    idIcovCol = -1;
  bool amtExplicit = false;
  bool hasMixest = false;
  bool hasMixUnif = false;
  std::string tmpS;

  std::vector<int> covCol;
  std::vector<int> covParPos;
  std::vector<int> keepCol;
  std::string tmpS0;
  bool allBolus = true;
  bool allInf = true;
  int mxCmt = 0;
  std::vector<int> keepI(keep.size(), 0);
  CharacterVector keepNameLc = clone(keep);
  for (j = keepNameLc.size(); j--;) {
    std::string keepS = as<std::string>(keepNameLc[j]);
    std::transform(keepS.begin(), keepS.end(), keepS.begin(), ::tolower);
    keepNameLc[j] = keepS;
  }
  bool needCmt = false;
  bool hasAmtCol = false;
  // a column named exactly 'cmt' is authoritative over the other
  // compartment spellings ('CMT', 'ytype', 'state', 'var'; #1410)
  int exactCmtCol = -1, nExactCmt = 0;
  for (i = lName.size(); i--;) {
    std::string nm = as<std::string>(lName[i]);
    if (nm == "cmt") {
      exactCmtCol = i;
      nExactCmt++;
    }
    std::transform(nm.begin(), nm.end(), nm.begin(), ::tolower);
    if (nm == "amt") hasAmtCol = true;
  }
  // two exact 'cmt' columns are still ambiguous
  if (nExactCmt > 1) exactCmtCol = -1;
  // Here we are looking for the items needed
  for (i = lName.size(); i--;) {
    tmpS0= as<std::string>(lName[i]);
    tmpS = as<std::string>(lName[i]);
    std::transform(tmpS.begin(), tmpS.end(), tmpS.begin(), ::tolower);
    lName[i] = tmpS;
    if (tmpS == "id") idCol=i;
    else if (tmpS == "evid") evidCol=i;
    else if (tmpS == "time") timeCol=i;
    else if (tmpS == "amt"){
      if (amtExplicit) stop(_("can only specify either 'amt' or 'value'"));
      amtCol=i;
      amtExplicit = true;
    }
    else if ((tmpS == "value" || tmpS == "dose") && !hasAmtCol){
      // without an 'amt' column, 'value'/'dose' is the dose alias (#1386)
      if (amtCol != -1) stop(_("can only specify either 'amt' or 'value'"));
      amtCol=i;
    }
    else if (exactCmtCol != -1 && (tmpS == "cmt" || tmpS == "ytype" || tmpS == "state" || tmpS == "var")) {
      // the exact 'cmt' column wins; the other spellings stay ordinary columns
      if (i == exactCmtCol) cmtCol=i;
    }
    else if (tmpS == "cmt" || tmpS == "ytype" || tmpS == "state" || tmpS == "var"){
      if (cmtCol != -1) stop(_("can only specify either 'cmt', 'ytype', 'state' or 'var'"));
      cmtCol=i;
    }
    else if (tmpS == "dv") dvCol=i;
    else if (tmpS == "ss")   ssCol=i;
    else if (tmpS == "rate") rateCol=i;
    else if (tmpS == "dur") durCol=i;
    else if (tmpS == "addl") addlCol=i;
    else if (tmpS == "ii")   iiCol=i;
    else if (tmpS == "mdv") mdvCol=i;
    else if (tmpS == "dvid") dvidCol=i;
    else if (tmpS == "cens") censCol=i;
    else if (tmpS == "limit") limitCol=i;
    else if (tmpS == "method") methodCol=i;
    else if (nmix > 0 && tmpS == "mixest") {
      // add it to the parameters
      if (hasMixUnif) stop(_("cannot have both 'mixest' and 'mixunif' in the same dataset"));
      CharacterVector parsNew = CharacterVector(pars.size()+1);
      for (j = pars.size(); j--;) parsNew[j] = pars[j];
      parsNew[pars.size()] = lName[i];
      pars = parsNew;
      hasMixest = true;
    }
    else if (nmix > 0 && tmpS == "mixunif") {
      if (hasMixest) stop(_("cannot have both 'mixest' and 'mixunif' in the same dataset"));
      CharacterVector parsNew = CharacterVector(pars.size()+1);
      for (j = pars.size(); j--;) parsNew[j] = pars[j];
      parsNew[pars.size()] = lName[i];
      pars = parsNew;
      hasMixUnif = true;
    }
    if (tmpS != "dv") {
      for (j = pars.size(); j--;) {
        // Check lower case
        if (tmpS == "cmt") {
          needCmt = true;
          continue;
        }
        if (tmpS == as<std::string>(pars[j])){
          // Covariate found; dv not considered covariate
          covCol.push_back(i);
          covParPos.push_back(j);
          break;
        }
        if (tmpS0 == as<std::string>(pars[j])){
          // Covariate found.
          covCol.push_back(i);
          covParPos.push_back(j);
          break;
        }
        // Check upper case.
        std::transform(tmpS.begin(), tmpS.end(), tmpS.begin(), ::toupper);
        if (tmpS == as<std::string>(pars[j])){
          // Covariate found.
          covCol.push_back(i);
          covParPos.push_back(j);
          break;
        }
      }
    }
    // with an exact 'cmt' column, keep="cmt" and keep="CMT" name different columns
    bool keepExactCase = exactCmtCol != -1 && as<std::string>(lName[i]) == "cmt";
    for (j = keep.size(); j--;) {
      if (keepExactCase ? tmpS0 == as<std::string>(keep[j]) :
          as<std::string>(lName[i]) == as<std::string>(keepNameLc[j])){
        if (tmpS == "evid") stop(_("cannot keep 'evid'; try 'addDosing=TRUE'"));
        keepCol.push_back(i);
        keepI[j] = 1;
        break;
      }
    }
  }
  // A 'value'/'dose' amt alias that is also a covariate turns every
  // record into a dose unless an evid/mdv/method column says otherwise
  if (amtCol != -1 && !amtExplicit && evidCol == -1 && mdvCol == -1 &&
      methodCol == -1 &&
      std::find(covCol.begin(), covCol.end(), amtCol) != covCol.end()) {
    stop(_("data column '%s' is read as the 'amt' alias, so it cannot be a covariate; rename it or add an 'amt' or 'evid' column"),
         as<std::string>(dName[amtCol]).c_str());
  }
  if (hasIcov) {
    for (i = liName.size(); i--;) {
      tmpS0= as<std::string>(liName[i]);
      tmpS = as<std::string>(liName[i]);
      std::transform(tmpS.begin(), tmpS.end(), tmpS.begin(), ::tolower);
      liName[i] = tmpS;
      if (tmpS == "id") {
        idIcovCol=i;
        continue;
      }
      else if (tmpS == "evid") {
        stop(_("cannot specify 'evid' in 'iCov'"));
      }
      else if (tmpS == "time") {
        stop(_("cannot specify 'time' in 'iCov'"));
      }
      else if (tmpS == "amt") {
        stop(_("cannot specify 'amt' in 'iCov'"));
      } else if (tmpS == "value") {
        stop(_("cannot specify 'value' in 'iCov'"));
      } else if (tmpS == "cmt") {
        stop(_("cannot specify 'cmt' in 'iCov'"));
      } else if (tmpS=="ytype") {
        stop(_("cannot specify 'ytype' in 'iCov'"));
      } else if (tmpS=="state") {
        stop(_("cannot specify 'state' in 'iCov'"));
      } else if (tmpS == "var") {
        stop(_("cannot specify 'var' in 'iCov'"));
      } else if (tmpS == "dv") {
        stop(_("cannot specify 'dv' in 'iCov'"));
      } else if (tmpS == "ss") {
        stop(_("cannot specify 'ss' in 'iCov'"));
      } else if (tmpS == "rate") {
        stop(_("cannot specify 'rate' in 'iCov'"));
      } else if (tmpS == "dur") {
        stop(_("cannot specify 'dur' in 'iCov'"));
      } else if (tmpS == "addl") {
        stop(_("cannot specify 'addl' in 'iCov'"));
      } else if (tmpS == "ii") {
        stop(_("cannot specify 'ii' in 'iCov'"));
      } else if (tmpS == "mdv") {
        stop(_("cannot specify 'mdv' in 'iCov'"));
      } else if (tmpS == "dvid") {
        stop(_("cannot specify 'dvid' in 'iCov'"));
      } else if (tmpS == "cens") {
        stop(_("cannot specify 'cens' in 'iCov'"));
      } else if (tmpS == "limit") {
        stop(_("cannot specify 'limit' in 'iCov'"));
      } else if (tmpS == "method") {
        stop(_("cannot specify 'method' in 'iCov'"));
      } else if (nmix > 0 && tmpS == "mixest") {
        // add it to the parameters
        // NOTE: use liName[i] (iCov column name), NOT lName[i] (main data column name)
        if (hasMixUnif) stop(_("cannot have both 'mixest' and 'mixunif' in the same dataset"));
        CharacterVector parsNew = CharacterVector(pars.size()+1);
        for (j = pars.size(); j--;) parsNew[j] = pars[j];
        parsNew[pars.size()] = liName[i];
        pars = parsNew;
        hasMixest = true;
      } else if (nmix > 0 && tmpS == "mixunif") {
        if (hasMixUnif) stop(_("cannot have both 'mixest' and 'mixunif' in the same dataset"));
        CharacterVector parsNew = CharacterVector(pars.size()+1);
        for (j = pars.size(); j--;) parsNew[j] = pars[j];
        parsNew[pars.size()] = liName[i];
        pars = parsNew;
        hasMixUnif = true;
      }
      for (j = pars.size(); j--;) {
        if (tmpS == as<std::string>(pars[j])) {
          // Covariate found; dv not considered covariate
          covCol.push_back(-i-1);
          covParPos.push_back(j);
          break;
        }
        if (tmpS0 == as<std::string>(pars[j])) {
          // Covariate found.
          covCol.push_back(-i-1);
          covParPos.push_back(j);
          break;
        }
        // Check upper case.
        std::transform(tmpS.begin(), tmpS.end(), tmpS.begin(), ::toupper);
        if (tmpS == as<std::string>(pars[j])) {
          // Covariate found.
          covCol.push_back(-i-1);
          covParPos.push_back(j);
          break;
        }
      }
      for (j = keep.size(); j--;) {
        if (as<std::string>(liName[i]) == as<std::string>(keepNameLc[j])) {
          keepCol.push_back(-i-1);
          keepI[j] = 2;
          break;
        }
      }
    }
    if (idIcovCol == -1) {
      stop(_("'iCov' must have an 'id' column"));
    }
  }
#ifdef rxSolveT
  REprintf("  Time2: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  std::string wKeep = "";
  if ((int)(keepCol.size()) != (int)keep.size()) {
    wKeep = "Cannot keep missing columns:";
    for (j = 0; j < keep.size(); j++) {
      if (keepI[j] == 0){
        wKeep += " " + as<std::string>(keep[j]);
      }
    }
  }
  List covUnits(covCol.size());
  CharacterVector covUnitsN(covCol.size());
  NumericVector nvTmp, nvTmp2;
  bool hasCmt = false;
  bool cmtEvidWarned = false; // a cmt column that contradicts a classic evid
  int cmtI =0;
  List strCmpParams = mv[RxMv_strCmpParams];
  CharacterVector strCmpParamNames = strCmpParams.names();
  List strAssign = mv[RxMv_strAssign];
  List strAssignN = strAssign.names();
  List inDataF(covCol.size());
  List inDataLvlN(covCol.size()+strAssign.size());
  List inDataLvl(covCol.size()+strAssign.size());
  std::vector<bool> strCmpReleveled(strCmpParamNames.size(), false);
  for (i = covCol.size(); i--;) {
    int covColi = covCol[i];
    if (covColi >= 0) {
      inDataLvlN[i] = covUnitsN[i] = lName[covColi];
    } else {
      // Get from iCov; when found the i was pushed back as:
      //   covCol.push_back(-i-1);
      // Using some algebra you have
      // -i-1 = covColi
      // i    = -covColi-1
      inDataLvlN[i] = covUnitsN[i] = liName[-covColi-1];
    }
    nvTmp2 = NumericVector::create(1.0);
    if (hasCmt || covColi < 0 || as<std::string>(lName[covColi]) != "cmt") {
      RObject cur;
      if (covColi >= 0) {
        cur = inData[covColi];
      } else {
        cur = iCov_[-covColi-1];
      }
      // Look up by the model parameter this column matched; the data name
      // is lowercased and misses mixed-case model names (#1656).
      int strCmpIdx = getStrCmpParamIndex(strCmpParamNames,
                                          as<std::string>(pars[covParPos[i]]));
      if (strCmpIdx != -1 && (TYPEOF(cur) == STRSXP || Rf_inherits(cur, "factor"))) {
        CharacterVector modelLevels = Rf_getAttrib(strCmpParams[strCmpIdx], R_LevelsSymbol);
        cur = refactorStrCmpCovariate(cur, modelLevels);
        inDataF[i] = cur;
        strCmpReleveled[strCmpIdx] = true;
        warnStrCmpMissingLevels(cur, modelLevels,
                                as<std::string>(strCmpParamNames[strCmpIdx]));
      }
      if (TYPEOF(cur) == INTSXP){
        RObject lvls = cur.attr("levels");
        if (!Rf_isNull(lvls)){
          inDataLvl[i] = lvls;
        }
      } else if (TYPEOF(cur) == STRSXP) {
        cur = convertId_(cur);
        inDataF[i] = cur;
        RObject lvls = cur.attr("levels");
        inDataLvl[i] = lvls;
      }
      nvTmp = as<NumericVector>(cur);
      if (!dropUnits && Rf_inherits(nvTmp, "units")) {
        Rf_setAttrib(nvTmp2, R_ClassSymbol, wrap("units"));
        nvTmp2.attr("units") = nvTmp.attr("units");
      }
    } else {
      hasCmt=true;
      cmtI = i;
    }
    covUnits[i] = nvTmp2;
  }
  warnStrCmpNotReleveled(strCmpParamNames, strCmpReleveled, pars);
  for (i = 0; i < strAssign.size(); ++i) {
    inDataLvlN[i+covCol.size()] = strAssignN[i];
    inDataLvl[i+covCol.size()] = strAssign[i];
  }
  Rf_setAttrib(inDataLvl, R_NamesSymbol, inDataLvlN);
  Rf_setAttrib(covUnits, R_NamesSymbol, covUnitsN);
  // EVID = 0; Observations
  // EVID = 1; is illegal, but converted from NONMEM
  // EVID = 2; Non-observation, possibly covariate
  // EVID = 3; Reset ODE states to zero; Non-observation event
  // EVID = 4; Reset and then dose event;  Illegal
  // EVID = 8; Hidden covariate knot at a lagged dose's record time (not output)
  // EVID = 9; Non-observation event to ini system at time zero; This is to set the INIs at the correct place.
  // EVID = 10-99; mtime events (from ODE system)
  // When EVID > 100
  // EVID: ## # ## ##
  //       c2 I c1 xx
  // c2 = Compartment numbers over 100
  //  I = Infusion Flag/ Special event flag
  //      0 = no Infusion
  //      1 = Infusion, AMT=rate (mg/hr for instance)
  //      2 = Infusion, duration is fixed
  //      4 = Replacement event
  //      5 = Multiplication event
  //      6 = Turn off modeled duration
  //      7 = Turn off modeled rate compartment
  //      8 = Duration is modeled, AMT=dose; Rate = AMT/(Modeled Duration) NONMEM RATE=-2
  //      9 = Rate is modeled, AMT=dose; Duration = AMT/(Modeled Rate) NONMEM RATE=-1
  // c1 = Compartment numbers below 99
  // xx = 1, regular event
  // xx = 9, Hidden Zero event to make sure that X(0) happens at time 0
  // xx = 10, steady state event SS=1
  // xx = 20, steady state event + last observed info.
  // xx = 30, Turn off compartment
  // xx = 40, Steady state constant infusion
  // Steady state events need a II data item > 0

  CharacterVector state0 = as<CharacterVector>(mv[RxMv_state]);
  CharacterVector stateE = as<CharacterVector>(mv[RxMv_stateExtra]);
  CharacterVector stateS = as<CharacterVector>(mv[RxMv_sens]);
  CharacterVector state(state0.size() + stateE.size());
  for (int i = 0; i < state0.size(); i++) {
    state[i] = state0[i];
  }
  for (int i = 0; i < stateE.size(); i++) {
    state[i+state0.size()] = stateE[i];
  }
  // Now adjust the compartment numbers if needed.
  // the carry states sit with the sensitivities, before the extra cmt()s
  int baseSize = state0.size() - stateS.size() - nCarry;
  for (int i = curDvid.size(); i--;){
    if (curDvid[i] > baseSize) {
      curDvid[i] = stateS.size()+nCarry+curDvid[i];
    }
  }
  if (timeCol== -1) {
    stop(_("'time' is required in dataset"));
  }
  NumericVector inTime;
  if (rxIsNumIntLgl(inData[timeCol])) {
    inTime = as<NumericVector>(inData[timeCol]);
  } else {
    List newInData = clone(inData);
    Function convDate = rx[".convertExtra"];
    newInData =  convDate(newInData, tieOrder);
    return etTrans(newInData, mv, addCmt, dropUnits, allTimeVar, keepDosingOnly,
                   combineDvid, CharacterVector(0), false, true, true, iCov,
                   tieOrder, resetCancelsPending, checkModeledRateDur,
                   addlDropPastObs);
  }
  size_t resSize = inTime.size()+256;
  std::vector<int> id;
  id.reserve(resSize);
  std::vector<int> idIcov;
  // These four hold one entry per subject.  Membership in them is tested once
  // per input row, so a std::find() linear scan makes the row loop below cost
  // O(rows * subjects) -- at a fixed 120000 rows, going from 100 to 12000
  // subjects cost 12.6x.  The vectors stay (their size, and the order they are
  // iterated in for the warnings, are both used); the per-level flag vectors
  // alongside them (allIdSeen/obsIdSeen/zeroIdSeen, built just before the
  // translation loop) make the membership test an array read.
  std::vector<int> allId;
  allId.reserve(resSize);
  std::vector<int> obsId;
  obsId.reserve(resSize);
  std::vector<int> zeroId;
  zeroId.reserve(resSize);
  // (id, time) of every lagged-dose knot emitted, and its row, so a
  // re-translated table's own knots and its dose records never emit the same
  // knot twice
  std::map<std::pair<int, double>, int> knotRow;
  std::vector<char> inAdded = etTransLagInAdded(mv, pars, inData, lName);
  // does input row r carry time-varying covariate data (a covariate knot)?
  // A translated table's implied records (addl repeats, steady-state
  // companions, infusion stops) carry none.
  auto rowHasCovData = [&](int r) -> bool {
    for (size_t c = 0; c < covCol.size(); ++c) {
      int cc = covCol[c];
      if (cc < 0 || as<std::string>(lName[cc]) == "cmt") continue;
      SEXP col = inData[cc];
      switch (TYPEOF(col)) {
      case REALSXP: if (!ISNA(REAL(col)[r])) return true; break;
      case INTSXP: if (INTEGER(col)[r] != NA_INTEGER) return true; break;
      case LGLSXP: if (LOGICAL(col)[r] != NA_LOGICAL) return true; break;
      case STRSXP: if (STRING_ELT(col, r) != NA_STRING) return true; break;
      default: return true;
      }
    }
    return false;
  };
  // the input's evid, when it holds knots already (set below)
  const int *knotEvid = NULL;
  auto rowCovDiffers = [&](int a, int b) -> bool {
    return etTransRowsCovDiffer(inData, covCol, lName, knotEvid, a, b);
  };
  std::vector<int> doseId;
  doseId.reserve(resSize);
  std::unordered_set<int> doseIdSet;
  std::vector<int> evid;
  evid.reserve(resSize);
  std::vector<double> time;
  time.reserve(resSize);
  std::vector<double> amt;
  amt.reserve(resSize);
  std::vector<double> ii;
  ii.reserve(resSize);
  std::vector<double> limit;
  limit.reserve(resSize);
  std::vector<int> idxInput;
  idxInput.reserve(resSize);
  // for an addl repeat without its covariates, the input row of the dose it
  // repeats; -1 for every other record
  std::vector<int> addlCovDose;
  addlCovDose.reserve(resSize);
  // 1 for a record that is not a data record (an addl repeat or a record a
  // dose expands to); only read for PK-type time with nonmem=TRUE (rxode2#1429)
  std::vector<char> recImplied;
  recImplied.reserve(resSize);
  // for a record a dose row expands to (a steady-state companion, an
  // infusion's stop), that input row; -1 for every other record
  std::vector<int> doseRow;
  doseRow.reserve(resSize);
  std::vector<std::pair<int,int>> infPairs; // see etTransNoteInfPairs()
  // (addl repeat dose, the dose record it repeats) (rxode2#1583)
  std::vector<std::pair<int,int>> addlParents;
  std::vector<int> infClassic;               // see etTransNoteInfClassic()
  etTransModeledSs modeledSs;
  etTransClassicSsState classicSs;          // see etTransClassicSsLink()
  std::vector<int> cmtF; // Final compartment
  cmtF.reserve(resSize);
  std::vector<int> dvidF;
  dvidF.reserve(resSize);
  std::vector<double> dv;
  dv.reserve(resSize);
  std::vector<int> idxOutput;
  std::vector<int> idxIcov;
  std::vector<int> cens;
  cens.reserve(resSize);
  std::vector<int> nObsId;
  // Adds the hidden record (internal evid 8) at (kid, ktime) once.  It carries
  // the covariates of input row `row`, or none for -1; a knot first added
  // without covariates, or read back from a translated table with none, takes
  // those of a later call that has them.
  auto addKnot = [&](int kid, double ktime, int row) {
    std::pair<int, double> key = std::make_pair(kid, ktime);
    std::map<std::pair<int, double>, int>::iterator it = knotRow.find(key);
    if (it != knotRow.end() &&
        etTransKnotShared(idxInput[it->second], row, inAdded, rowHasCovData, rowCovDiffers)) return;
    knotRow[key] = (int)idxInput.size();
    id.push_back(kid);
    evid.push_back(8);
    cmtF.push_back(0);
    time.push_back(ktime);
    amt.push_back(NA_REAL);
    ii.push_back(0.0);
    dv.push_back(NA_REAL);
    limit.push_back(NA_REAL);
    cens.push_back(0);
    idxInput.push_back(row);
    addlCovDose.push_back(-1);
    recImplied.push_back(0);
    doseRow.push_back(-1);
  };

#ifdef rxSolveT
  REprintf("  Time3: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif

  // save units information
  bool addTimeUnits = false;
  RObject timeUnits;
  if (Rf_inherits(inTime, "units")) {
    addTimeUnits=true;
    timeUnits=inTime.attr("units");
  }
  int tmpCmt = cmt1;
  IntegerVector inId;
  CharacterVector idLvl;
  IntegerVector inIdCov;
  int idInt=0;
  if (idCol != -1) {
    if (rxode2parseIsIntegerish(inData[idCol])) {
      idInt = 1;
    }
    inId = convertId_(inData[idCol]);//as<IntegerVector>();
    if (fastFactorDataHasNa == 1) stop(_("'id' cannot have NA values"));
    idLvl = Rf_getAttrib(inId, R_LevelsSymbol);
  } else {
    idLvl = CharacterVector::create("1");
  }
  if (hasIcov) {
    if (!rxode2parseIsIntegerish(iCov_[idIcovCol]) &&
        idInt == 1) {
      stop(_("data 'id' column is an integer; 'iCov' 'id' also needs to be an integer"));
    }
    bool badSize = false;
    if (Rf_length(iCov_[idIcovCol]) != idLvl.size()) badSize=true;
    if (!badSize) {
      Function factor2("factor", R_BaseNamespace);
      inIdCov = factor2(iCov_[idIcovCol], _["levels"]=idLvl);
      if (inIdCov.size() != idLvl.size()) badSize=true;
    }
    if (badSize) {
      stop(_("the 'id' in the iCov must have 1 unique match to the event table"));
    }
    for (int i=0; i < inIdCov.size(); ++i) {
      idxIcov.push_back(i);
      if (inIdCov[i] == NA_INTEGER) {
        stop(_("some of the 'id' values do not match the input event table"));
      }
    }
  }
  IntegerVector inCmt;
  IntegerVector inCmtRaw;
  RObject cmtInfo = R_NilValue;
  if (cmtCol != -1) {
    inCmt = as<IntegerVector>(toCmt(inData[cmtCol], state, false,
                                    state0.size(), stateS.size(), curDvid,
                                    inId, idLvl,
                                    numLin, numLinSens, depotLin, numCmt,
                                    numSens, cmt1));//as<IntegerVector>();
    cmtInfo = inCmt.attr("cmtNames");
    inCmt.attr("cmtNames") = R_NilValue;
  }
  IntegerVector inDvid;
  if (dvidCol != -1) {
    inDvid = as<IntegerVector>(toCmt(inData[dvidCol], state, true,
                                     state0.size(), stateS.size(),
                                     curDvid, inId, idLvl,
                                     numLin, numLinSens, depotLin, numCmt,
                                     numSens, cmt1));//as<IntegerVector>();
    inDvid.attr("cmtNames") = R_NilValue;
  }
  IntegerVector inSs;
  if (ssCol != -1) {
    if (rxIsNumIntLgl(inData[ssCol])) {
      // NA by default is NA_logical
      inSs = as<IntegerVector>(inData[ssCol]);
      etKeepNegative(inSs, inData[ssCol]);
    } else {
      stop(_("steady state column ('ss') needs to be an integer"));
    }
  }
  IntegerVector inEvid;
  bool evidIsMDV = false;
  bool hasEvid=false;
  if (evidCol != -1) {
    if (rxIsNumIntLgl(inData[evidCol])){
      inEvid = as<IntegerVector>(inData[evidCol]);
      hasEvid=true;
      knotEvid = etTransKnotEvid(inEvid);
    } else {
      stop(_("event id ('evid') needs to be an integer"));
    }
  } else if (mdvCol != -1) {
    evidCol = mdvCol;
    mdvCol=-1;
    evidIsMDV=true;
    if (rxIsNumIntLgl(inData[evidCol])) {
      inEvid = as<IntegerVector>(inData[evidCol]);
    } else {
      stop(_("missing DV ('mdv') needs to be an integer"));
    }
    hasEvid=true;
  } else if (methodCol != -1) {
    inEvid = convertMethod(inData[methodCol]);
    evidCol= methodCol;
    //hasEvid=true; The EVID is not present in the right form.
    // This allows mixing of deSolve with rate info
  }
  if (cmtCol != -1) {
    inCmtRaw = etTransRawCmt(inData[cmtCol], numLin,
                             hasEvid && !evidIsMDV && etTransHasClassicEvid(inEvid));
  }
  IntegerVector inMdv;
  if (mdvCol != -1) {
    if (rxIsNumIntLgl(inData[mdvCol])) {
      inMdv = as<IntegerVector>(inData[mdvCol]);
    } else {
      stop(_("missing dependent variable ('mdv') needs to be an integer"));
    }
  }

  NumericVector inRate;
  if (rateCol != -1) {
    if (rxIsNumIntLgl(inData[rateCol])) {
      inRate = as<NumericVector>(inData[rateCol]);
    } else {
      stop(_("'rate' needs to be a number"));
    }
  }

  NumericVector inDur;
  if (durCol != -1) {
    if (rxIsNumIntLgl(inData[durCol])) {
      inDur = as<NumericVector>(inData[durCol]);
    } else {
      stop(_("'dur' needs to be a number"));
    }
  }

  bool addAmtUnits = false;
  RObject amtUnits;
  NumericVector inAmt;
  if (amtCol != -1) {
    if (rxIsNumIntLgl(inData[amtCol])) {
      inAmt = as<NumericVector>(inData[amtCol]);
      if (Rf_inherits(inAmt, "units")) {
        addAmtUnits=true;
        amtUnits=inAmt.attr("units");
      }
    } else {
      stop(_("amount ('amt') needs to be a number"));
    }
  }
  NumericVector inIi;
  if (iiCol != -1) {
    if (rxIsNumIntLgl(inData[iiCol])) {
      inIi = as<NumericVector>(inData[iiCol]);
    } else {
      stop(_("inter-dose interval ('ii') needs to be a number"));
    }
  }
  IntegerVector inAddl;
  if (addlCol != -1) {
    if (rxIsNumIntLgl(inData[addlCol])) {
      inAddl = as<IntegerVector>(inData[addlCol]);
      etKeepNegative(inAddl, inData[addlCol]);
    } else {
      stop(_("number of additional doses ('addl') needs to be an integer"));
    }
  }
  NumericVector inDv;
  if (dvCol != -1) {
    if (rxIsNumIntLgl(inData[dvCol])) {
      inDv = as<NumericVector>(inData[dvCol]);
    } else {
      stop(_("dependent variable ('dv') needs to be a number"));
    }
  }
  IntegerVector inCens;
  if (censCol != -1) {
    if (rxIsNumIntLgl(inData[censCol])) {
      inCens = as<IntegerVector>(inData[censCol]);
    } else {
      stop(_("censoring variable ('cens') needs to be a number"));
    }
  }
  NumericVector inLimit;
  if (limitCol != -1) {
    if (rxIsNumIntLgl(inData[limitCol])) {
      inLimit = as<NumericVector>(inData[limitCol]);
    } else {
      stop(_("limit variable ('limit') needs to be a number"));
    }
  }

  etRecordCols recs;
  recs.hasEvid = hasEvid; recs.evidIsMDV = evidIsMDV; recs.evid = inEvid;
  recs.hasMdv = mdvCol != -1; recs.mdv = inMdv;
  recs.hasDv = dvCol != -1; recs.dv = inDv;
  recs.hasAmt = amtCol != -1; recs.amt = inAmt;
  recs.hasRate = rateCol != -1; recs.rate = inRate;
  recs.hasDur = durCol != -1; recs.dur = inDur;
  recs.hasSs = ssCol != -1; recs.ss = inSs;
  recs.hasIi = iiCol != -1; recs.ii = inIi;
  recs.hasCmt = cmtCol != -1; recs.cmt = inCmt;

  int flg = 0;
  int cid = 0;
  int nMtime = as<int>(mv[RxMv_nMtime]);
  if (nMtime > 90) {
    stop(_("a model can have at most 90 'mtime()' statements"));
  }
  double rate = 0.0;
  int nid=0;
  int cmt = 0;
  int rateI = 0;
  bool hasModeledRateDur = false; // any RATE=-1/-2 dose (needs start/stop re-pairing after the sort)
  bool anyClassicEvid = false; // any hand-encoded internal evid: the table may be a translated one, already split
  etTransModeledCheck modeledChk;
  int cmt100; //= amt[i]/100;
  int cmt99;  //= amt[i]-amt100*100;
  int cevid;
  int nevid;
  int caddl;
  double ctime;
  double cii;
  double dur =0.0;
  double camt;
  double cdv, climit;
  int nobs=0, ndose=0;

  int ccens=0;
  bool warnCensNA=false;
  // 1-based rows read differently from their face value, for the warnings
  // after the loop
  std::vector<int> obsAmtDoseRows, mdvNaNoDoseRows, ssUnknownRows, ssIi0Rows;
  // rxode2lincmt reads the dose flags itself, so a linCmt() model gets ss = 3
  // as ss = 1: the same steady state for its linear part, and for its ODEs
  // unless rxControl(ssReset=TRUE), which rxSolve() warns about (rxode2#1728)
  bool ss3AsSs1 = numLin > 0 || depotLin > 0;
  bool censNone=true;
  bool swapDvLimit=false;
  // cens = NA_INTEGER with LIMIT is M2
  bool doWarnNeg=false;

#ifdef rxSolveT
  REprintf("  Time4: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif

  bool isSorted = true;
  int lastId = NA_INTEGER;
  double lastTime = NA_REAL;
  bool hasReset = false;
  double maxShift = 0;
  bool warnNaTime=false;
  // resetCancelsPending: NONMEM cancels prior doses at a reset (rxode2#1720),
  // so the addl repeats of a row stop at the first reset of its subject
  // processed after it -- a later row at a later time, or at the same time
  // when ties keep the data order (the evid order resets first).  The data
  // order keeps a repeat at the reset's own time: it is processed before the
  // reset, which wipes it.  A reset that moves time back cancels the repeats
  // after the row before it.
  std::vector<double> addlCap;
  std::vector<char> addlCapStrict;
  // only a reset caps a repeat, so without a reset record there is nothing to
  // cap: addlCap stays empty, which its reader takes as no cap -- the same as
  // the R_PosInf every entry would otherwise hold
  bool hasResetRow = false;
  if (hasEvid && !evidIsMDV) {
    for (int i = 0; i < inTime.size(); ++i) {
      if (inEvid[i] == 3 || inEvid[i] == 4) {
        hasResetRow = true;
        break;
      }
    }
  }
  if (resetCancelsPending && hasEvid && !evidIsMDV && addlCol != -1 && hasResetRow) {
    int nIn = inTime.size();
    bool capDataOrder = (tieOrder == "data");
    addlCap.assign(nIn, R_PosInf);
    addlCapStrict.assign(nIn, 0);
    std::vector<int> nextReset(nIn, -1);
    std::vector<double> prevTime(nIn, NA_REAL);
    std::unordered_map<int, int> upcoming;
    std::unordered_map<int, double> lastT;
    // each subject's resets as (time, row), and whether one moves time back
    std::unordered_map<int, std::vector<std::pair<double, int> > > resets;
    std::unordered_set<int> movesBack;
    // resets ahead of every other record are dropped (evid 3) or given as
    // plain doses (evid 4) below, so they cancel nothing
    bool leading = true;
    std::vector<char> dropped(nIn, 0);
    for (int i = 0; i < nIn; ++i) {
      if (leading && (inEvid[i] == 3 || inEvid[i] == 4)) dropped[i] = 1;
      if (inEvid[i] != 3) leading = false;
    }
    // the previous row's time when it is the same subject's, as the
    // time-reset test below compares adjacent rows
    int capLastId = NA_INTEGER;
    for (int i = 0; i < nIn; ++i) {
      int cid0 = idCol == -1 ? 1 : inId[i];
      auto it = lastT.find(cid0);
      if (it != lastT.end() && capLastId == cid0) prevTime[i] = it->second;
      if (ISNAN(inTime[i])) continue;
      capLastId = cid0;
      lastT[cid0] = inTime[i];
      if ((inEvid[i] == 3 || inEvid[i] == 4) && !dropped[i]) {
        resets[cid0].push_back(std::make_pair(inTime[i], i));
        if (!ISNAN(prevTime[i]) && inTime[i] < prevTime[i]) movesBack.insert(cid0);
      }
    }
    for (auto &r : resets) std::sort(r.second.begin(), r.second.end());
    // as below, a reset only moves time back when the data are otherwise
    // sorted; unsorted data are sorted by time instead
    {
      int lid = NA_INTEGER;
      double lt = NA_REAL;
      for (int i = 0; i < nIn && !movesBack.empty(); ++i) {
        if (ISNAN(inTime[i])) continue;
        int cid0 = idCol == -1 ? 1 : inId[i];
        if (lid == cid0 && lt > inTime[i] && inEvid[i] != 3 && inEvid[i] != 4) {
          movesBack.clear();
        }
        lid = cid0;
        lt = inTime[i];
      }
    }
    for (int i = nIn; i--;) {
      int cid0 = idCol == -1 ? 1 : inId[i];
      auto it = upcoming.find(cid0);
      if (it != upcoming.end()) nextReset[i] = it->second;
      if ((inEvid[i] == 3 || inEvid[i] == 4) && !dropped[i]) upcoming[cid0] = i;
    }
    for (int i = 0; i < nIn; ++i) {
      if (IntegerVector::is_na(inAddl[i]) || inAddl[i] <= 0 || ISNAN(inTime[i])) continue;
      int cid0 = idCol == -1 ? 1 : inId[i];
      auto rs = resets.find(cid0);
      if (rs == resets.end()) continue;
      double ti = inTime[i];
      if (movesBack.find(cid0) == movesBack.end()) {
        // the records are processed by time, so the first reset after the
        // row is the earliest later one, or a tied one listed after it in
        // the data order; the input order of the rows does not matter
        const std::vector<std::pair<double, int> > &v = rs->second;
        auto lo = capDataOrder ?
          std::lower_bound(v.begin(), v.end(), std::make_pair(ti, i + 1)) :
          std::upper_bound(v.begin(), v.end(), std::make_pair(ti, INT_MAX));
        if (lo != v.end()) {
          addlCap[i] = lo->first;
          // a repeat at the reset's time is emitted with its row, so the data
          // order processes it before the reset only when the row comes first
          addlCapStrict[i] = capDataOrder && i < lo->second;
        }
        continue;
      }
      // a reset that moves time back starts a new time frame: follow the
      // input order
      for (int j = nextReset[i]; j != -1; j = nextReset[j]) {
        double tj = inTime[j];
        if (ISNAN(tj)) continue;
        if (!ISNAN(prevTime[j]) && tj < prevTime[j]) {
          addlCap[i] = prevTime[j];
          addlCapStrict[i] = 1;
          break;
        }
        if (tj > ti || (tj == ti && capDataOrder)) {
          addlCap[i] = tj;
          addlCapStrict[i] = capDataOrder;
          break;
        }
      }
    }
  }
  // addlDropPastObs: an addl series stops after its first repeat past the
  // subject's last input row, so the records up to it are solved as with the
  // full series (the solver also looks one record ahead).  Model times may
  // fall anywhere, so they turn it off.
  std::unordered_map<int, double> addlLastOut;
  if (addlDropPastObs && addlCol != -1 && nMtime == 0 &&
      etTransAddlDropModelOk(mv)) {
    int evidMode = !hasEvid ? 0 : (evidIsMDV ? 2 : 1);
    addlLastOut = etTransLastOutTime(inTime, inId, idCol != -1, inEvid,
                                     evidMode, inAmt, amtCol != -1);
  }
  // This section of the code:
  // - Loops over the input dataset
  // - Changes nonmem-style evid to classic rxode events
  // - adds infusion endings and additional doses
  // The common case appends one record per input row, so size the output
  // buffers once instead of letting thirteen vectors double their way up.
  {
    size_t nRes = (size_t)inTime.size();
    if (nRes > 0) {
      id.reserve(nRes);
      evid.reserve(nRes);
      cmtF.reserve(nRes);
      time.reserve(nRes);
      amt.reserve(nRes);
      ii.reserve(nRes);
      dv.reserve(nRes);
      limit.reserve(nRes);
      cens.reserve(nRes);
      idxInput.reserve(nRes);
      addlCovDose.reserve(nRes);
      recImplied.reserve(nRes);
      doseRow.reserve(nRes);
    }
  }
  // 'cid' is a level of the 'id' factor, so first-appearance membership is a
  // flag indexed by the level, not a hash lookup once per record.  The
  // allId/obsId/zeroId vectors keep the push order they had.
  // 'id' may not be NA (rejected above), so every cid is a level >= 1; with no
  // id column every record is cid 1 whatever the level count, so size by the
  // largest cid the loop can see rather than by the levels alone.
  int maxCid = idLvl.size() < 1 ? 1 : (int)idLvl.size();
  if (idCol == -1) {
    if (maxCid < 1) maxCid = 1;
  } else {
    for (int q = 0; q < inId.size(); ++q) {
      if (inId[q] > maxCid) maxCid = inId[q];
    }
  }
  const int nIdSeen = maxCid + 1;
  std::vector<unsigned char> allIdSeen(nIdSeen, 0);
  std::vector<unsigned char> obsIdSeen(nIdSeen, 0);
  std::vector<unsigned char> zeroIdSeen(nIdSeen, 0);
  for (int i = 0; i < inTime.size(); i++) {
    if (idCol == -1) cid = 1;
    else cid = inId[i];
    /* Guard: reject NA IDs here, before any idLvl[cid-1] access.
     * cid == NA_INTEGER causes idLvl[cid-1] to overflow and read
     * out-of-bounds memory in every error-message path below.        */
    if (cid == NA_INTEGER) stop(_("'id' cannot be 'NA'"));
    // an mtime() record etTrans() added itself: this model adds its own below
    if (hasEvid && !evidIsMDV && amtCol != -1 && inEvid[i] >= 10 &&
        inEvid[i] <= 99 && inTime[i] == 0 && ISNAN(inAmt[i])) continue;
    if (dvCol == -1) cdv = NA_REAL;
    else cdv = inDv[i];
    if (censCol == -1) ccens = NA_INTEGER;
    else ccens = inCens[i];
    if (ccens != 0 && ccens != 1 &&
        ccens != -1 && !IntegerVector::is_na(ccens))
      stop(_("censoring column can only be -1, 0 or 1 (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
    // without a DV column (its own output, DV dropped) CENS and LIMIT are kept
    if (dvCol != -1 && ISNA(cdv) && ccens != 0) {
      if (!IntegerVector::is_na(ccens)) {
        warnCensNA=true;
        ccens=0;
      }
    }
    ctime=inTime[i];
    if (ISNA(ctime)) {
      warnNaTime=true;
      continue;
    }
    // REprintf("lastId: %d; cid: %d, lastTime: %f, ctime %f\n", lastId, cid, lastTime, ctime);
    if (IntegerVector::is_na(lastId)) {
      lastId = cid;
    } else if (lastId != cid) {
      lastId = cid;
    } else if (lastTime > ctime) {
      if (!hasEvid || (inEvid[i] != 3 && inEvid[i] != 4)) {
        isSorted = false; // The prior EVID=3 w/reset a reset time
        // REprintf("\t not sorted");
      } else if (lastTime > ctime) {
        maxShift = max2(maxShift, lastTime-ctime);
      }
    }
    lastTime = ctime;
    if (limitCol == -1) climit = R_NegInf;
    else climit = inLimit[i];
    if (ISNA(climit)) climit = R_NegInf;
    if (std::isinf(ctime)) {
      stop(_("infinite times are not allowed (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
    }
    if (ctime < 0 && _ini0) {
      doWarnNeg=true;
    }
    if (iiCol == -1) cii = 0;
    else cii = inIi[i];
    if (ISNA(cii)) cii=0.0;

    if (!allIdSeen[cid]) {
      allId.push_back(cid);
      allIdSeen[cid] = 1;
      // New ID
      // Add mtime records
      for (j = nMtime; j--;) {
        id.push_back(cid);
        evid.push_back(j+10);
        cmtF.push_back(0);
        time.push_back(0.0);
        amt.push_back(NA_REAL);
        ii.push_back(0.0);
        dv.push_back(NA_REAL);
        cens.push_back(0);
        limit.push_back(NA_REAL);

        idxInput.push_back(-1);
        addlCovDose.push_back(-1);
        recImplied.push_back(0);
        doseRow.push_back(-1);
      }
      nid++;
    }

    // Amt
    if (amtCol == -1) camt = 0.0;
    else camt = inAmt[i];
    // Decided here, as the rate and duration below are read as a dose's only on
    // a dose record; evidRow is the record's EVID as read.
    bool obsAmtDose = recs.obsAmtDose(i);
    bool mdvNaDose = recs.mdvNaDose(i), mdvNaNoDose = recs.mdvNaNoDose(i);
    if (mdvNaNoDose) mdvNaNoDoseRows.push_back(i + 1);
    int evidRow = evidCol == -1 ? NA_INTEGER :
      ((obsAmtDose || mdvNaDose) ? 1 :
       (mdvNaNoDose ? 2 : inEvid[i]));
    if (obsAmtDose) obsAmtDoseRows.push_back(i + 1);

    if (addlCol != -1 && !IntegerVector::is_na(inAddl[i]) && inAddl[i] < 0) {
      stop(_("'addl' cannot be negative (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
    }
    // A positive 'ss' other than 1, 2 or 3 (e.g. the 99 placeholder in
    // nlmixr2data) stays an ordinary dose with a warning (rxode2#1867);
    // only a negative one is rejected.
    if (ssCol != -1 && !IntegerVector::is_na(inSs[i]) && inSs[i] < 0) {
      stop(_("'ss' cannot be negative (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
    }
    // SS flag
    flg=1;
    if (ssCol == -1) flg=1;
    else if (inSs[i] == 0) flg=1;
    else if (IntegerVector::is_na(inSs[i])) flg=1;
    else if ((inSs[i] == 1 || inSs[i] == 3) && cii > 0) flg=10;
    else if (inSs[i] == 2 && cii > 0) flg=20;
    else if ((inSs[i] == 1 || inSs[i] == 3) && cii == 0 && camt == 0.0) {
      flg=40;
    }
    // ss = 3 translates as ss = 1; its steady-state record is marked after
    // translation (_rxSs3Evid) unless a linCmt() model solves it as ss = 1
    bool ss3 = (flg == 10 || flg == 40) && inSs[i] == 3;
    // a steady-state request read as an ordinary dose: 1 = unknown 'ss',
    // 2 = 'ss' 1/2/3 with 'ii' 0 that is not a constant infusion (rxode2#1728)
    int ssPlain = 0;
    if (flg == 1 && ssCol != -1 && !IntegerVector::is_na(inSs[i]) && inSs[i] != 0) {
      ssPlain = (inSs[i] >= 1 && inSs[i] <= 3) ? 2 : 1;
    }

    if (cmtCol != -1) {
      tmpCmt = inCmt[i];
      if (inCmt[i] == 0 || IntegerVector::is_na(inCmt[i])) {
        if (evidCol == -1) {
          tmpCmt=cmt1;
        } else if (inEvid[i] == 0) {
          tmpCmt=cmt1;
        } else {
          tmpCmt=cmt1;
        }
      }
      if (IntegerVector::is_na(inCmt[i])) {
        tmpCmt = cmt1;
      } else if (inCmt[i] < 0) {
        if (flg != 1) stop(_("steady state records cannot be on negative compartments (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        if (cmtSupportsOff(-tmpCmt, numLin, numLinSens, depotLin, numCmt, numSens)) {
          flg = 30;
          tmpCmt = -tmpCmt;
          etTransLinOff(tmpCmt, numLin, numLinSens, numCmt, CHAR(idLvl[cid-1]), i+1);
        } else {
          stop(_("compartment cannot be turned off (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
      }
      cmt = tmpCmt;
    } else if (cmtCol == -1) {
      cmt = cmt1;
    } else {
      cmt = tmpCmt;
    }
    // see if you need to adjust for lagged
    if (ssAtDoseTime) {
      if (flg == 10 || flg == 20) {
        for (int jj = 0; jj < curAlag.size(); ++jj) {
          if (cmt == curAlag[jj]) {
            if (flg == 10) {
              flg = 9;
            } else {
              flg = 19;
            }
            break;
          }
        }
      }
    }
    if (cmt <= 99) {
      cmt100=0;
      cmt99=cmt;
    } else {
      cmt100=cmt/100;
      cmt99=cmt-cmt100*100;
    }
    mxCmt = max2(cmt,mxCmt);

    rateI = 0;
    // Rate
    if (durCol == -1 || inDur[i] == 0 || ISNA(inDur[i])) {
      if (rateCol == -1 || inRate[i] == 0 || ISNA(inRate[i])) rate = 0.0;
      else rate = inRate[i];
      if (rate == -1.0) {
        // rate is modeled
        if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                depotLin, numCmt, numSens)) {
          rateI = 9;
        } else {
          stop(_("specifying a modeled rate with a non-infusion compartment (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
      } else if (rate == -2.0) {
        // duration is modeled
        if (flg == 40) {
          stop(_("when using steady state constant infusion modeling duration does not make sense (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                depotLin, numCmt, numSens)) {
          rateI = 8;
        }  else {
          stop(_("specifying a modeled duration with a non-infusion compartment (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        //durModeled = true;
      } else if (rate > 0){
        // Rate is fixed
        if (evidCol == -1 || evidRow == 1 || evidRow == 4) {
          if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                  depotLin, numCmt, numSens)) {
            rateI = 1;
          } else {
            stop(_("specifying a fixed rate with a non-infusion compartment (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
          }
        } else {
          rateI = 0;
          rate = 0.0;
        }
      }
    } else if (rateCol == -1 || inRate[i] == 0 || ISNA(inRate[i])) {
      if (durCol == -1) rate = 0.0;
      if (inDur[i] == 0) rate = 0;
      // if (inDur[i] > 0)
      if (inDur[i] == -1.0) {
        // rate is modeled
        if (flg == 40){
          stop(_("specifying duration with a steady state constant infusion makes no sense (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                depotLin, numCmt, numSens)) {
          rateI = 9;
        } else {
          stop(_("specifying a modeled rate with a non-infusion compartment (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
      } else if (inDur[i] == -2.0){
        // duration is modeled
        if (flg == 40) {
          stop(_("specifying duration with a steady state constant infusion makes no sense (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                depotLin, numCmt, numSens)) {
          rateI = 8;
        } else {
          stop(_("specifying a modeled duration with a non-infusion compartment (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
      } else if (inDur[i] > 0) {
        // Duration is fixed
        if (flg == 40){
          stop(_("specifying duration with a steady state constant infusion makes no sense (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        if (evidCol == -1 || evidRow == 1 || evidRow == 4) {
          if (cmtSupportsInfusion(cmt, numLin, numLinSens,
                                  depotLin, numCmt, numSens)) {
            rateI = 2;
          } else {
            stop(_("specifying a fixed duration with a non-infusion compartment (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
          }
          rate = camt/inDur[i];
        } else if (evidRow > 4) {
          rateI=0;
          rate = 0.0;
        }
      }
    } else {
      stop(_("'rate' and/or 'dur' are not specified correctly (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
    }
    if (addlCol == -1) caddl=0;
    else caddl = inAddl[i];
    if (IntegerVector::is_na(caddl)) caddl = 0;
    // EVID flag
    if (evidCol == -1) {
      // Missing EVID
      if (rateI == 0 && (ISNA(camt) || camt == 0.0)) {
        cevid = 0;
        if (mdvCol != -1 && inMdv[i] == 1) {
          cevid=2;
        }
        if ((cevid == 0 || (cevid == 2 && evid2isObs)) &&
            !obsIdSeen[cid]) {
          obsId.push_back(cid);
          obsIdSeen[cid] = 1;
        }
      } else {
        if (mdvCol != -1 && (inMdv[i] == 0 || IntegerVector::is_na(inMdv[i]))) {
          stop(_("'amt' or 'dur'/'rate' are non-zero therefore MDV cannot = 0 (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        // For Rates and non-zero amts, assume dosing event
        flg = etTransitDoseFlg(transitDoseCmt, flg, rateI, cmt);
        cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
        allBolus=false;
      }
    } else {
      cevid = evidRow;
    }
    if (recs.mdvNoDose(i, cevid)) {
      cevid=2;
    }
    if (IntegerVector::is_na(cevid)) {
      if (evidIsMDV) {
        cevid=1;
      } else {
        // a missing EVID is an observation, which would silently drop the
        // record's dose information, read as the no-EVID-column path reads it
        // (there such a record is a dose): a nonzero amount (NaN too), or a rate
        // or duration etRateDurIsDose() takes, as a constant infusion has
        if (hasEvid &&
            ((!ISNA(camt) && camt != 0.0) ||
             recs.rateDose(i) || recs.durDose(i))) {
          stop(_("'evid' is missing on a record with dose information ('amt', 'rate' or 'dur'); use 1 for a dose or 0 for an observation (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        cevid=0;
      }
    }
    if (cevid == 8) {
      // a knot from an earlier translation; addlKeepsCov needs none unless
      // the lag reads a state, and then only as a stop without covariates
      if (!addlKeepsCov) {
        addKnot(cid, ctime, (int)i);
      } else if (stateLag) {
        addKnot(cid, ctime, -1);
      }
      continue;
    }
    if (cevid == 4 && nobs ==0 && ndose == 0) {
      // No reset here
      cevid = 1;
    }
    if (cevid == 3 && nobs == 0 && ndose == 0) {
      continue;
    }
    if (cevid == 0 && flg == 30) {
      cevid = 2;
    }
    if (checkModeledRateDur && flg != 30 && flg != 40 &&
        (evidCol == -1 ? cevid > 99 : (cevid == 1 || cevid == 4 || cevid == 7))) {
      etTransModeledCheckAdd(modeledChk, statePropSplit, cmt, rateI,
                             knotSplit.size() >= 2 ? knotSplit[0] : 0);
    }
    // set when the row carries a hand-encoded classic internal evid, which is
    // emitted verbatim rather than translated
    bool classicEvid = false;
    switch(cevid) {
    case 0:
      // Observation
      nobs++;
      cevid = 0;
      if (recs.obsMissing(i)) cevid = 2;
      if ((cevid == 0 || (cevid == 2 && evid2isObs)) &&
          !obsIdSeen[cid]) {
        obsId.push_back(cid);
        obsIdSeen[cid] = 1;
      }
      if (caddl > 0) {
        Rf_warningcall(R_NilValue, "%s", _("'addl' is ignored with observations"));
      }
      if (flg != 1) {
        flg=1;
      }
      {
        bool goodCmt = false;
        if (etTransRawEndpoint(inCmtRaw, i, curDvid, baseSize) &&
            (dvidCol == -1 || IntegerVector::is_na(inDvid[i]) || inDvid[i] <= 0)) {
          // translated data number an observation on an ODE state of a linCmt()
          // model in model order, as dvid() does
          cmt = inCmtRaw[i];
          goodCmt = true;
        } else if ((curDvid.size()) > 1) {
          goodCmt = etTransDvidHas(curDvid, cmt, state.size());
          if (combineDvidB && dvidCol != -1 &&
              !IntegerVector::is_na(inDvid[i]) &&
              inDvid[i]>0){
            if (goodCmt && cmt != inDvid[i] && cmt != 1 && cmt != 0){
              stop(_("'cmt' and 'dvid' specify different compartments (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
            }
            cmt = inDvid[i];
            goodCmt=true;
          }
        } else {
          goodCmt = true;
          if (combineDvidB && dvidCol != -1 && !IntegerVector::is_na(inDvid[i]) &&
              inDvid[i]>0){
            cmt = inDvid[i];
          }
        }
        if (!goodCmt) {
          IntegerVector dvidDF(curDvid.size());
          for (int j = dvidDF.size(); j--;){
            dvidDF[j] = j+1;
          }
          List dvidTrans = List::create(_["dvid"]=dvidDF, _["modeledCmt"]=curDvid);
          Rf_setAttrib(dvidTrans, R_ClassSymbol, wrap("data.frame"));
          Rf_setAttrib(dvidTrans, R_RowNamesSymbol,
                       IntegerVector::create(NA_INTEGER, -dvidDF.size()));
          Rprintf("%s", _("'DVID'/'CMT' translation:\n"));
          print(dvidTrans);
          if (dvidCol != -1){
            Rprintf("'DVID': %d\t", inDvid[i]);
          }
          Rprintf("'CMT': %d\n", cmt);
          stop(_("'dvid'->'cmt' or 'cmt' on observation record or on a undefined compartment (use 'cmt()' 'dvid()') id: %s row: %d"),
               CHAR(idLvl[cid-1]), i+1);
        }
        id.push_back(cid);
        evid.push_back(cevid);
        cmtF.push_back(cmt);
        time.push_back(ctime);
        if (ctime == 0){
          if (!zeroIdSeen[cid]){
            zeroId.push_back(cid);
            zeroIdSeen[cid] = 1;
          }
        }
        amt.push_back(NA_REAL);
        ii.push_back(0.0);
        cens.push_back(ccens);
        if (ccens!=0) censNone=false;
        if (ccens == 1 && !std::isinf(climit)){
          // limit should be lower than dv
          if (cdv < climit){
            dv.push_back(climit);
            limit.push_back(cdv);
            swapDvLimit=true;
          } else if (cdv == climit){
            stop(_("'limit' (%f) cannot equal 'dv' (%f) id: %s row: %d"), climit, cdv, CHAR(idLvl[cid-1]), i+1);
          } else {
            dv.push_back(cdv);
            limit.push_back(climit);
          }
        } else {
          dv.push_back(cdv);
          limit.push_back(climit);
        }

        idxInput.push_back(i);
        addlCovDose.push_back(-1);
        recImplied.push_back(0);
        doseRow.push_back(-1);
        cevid = -1;
      }
      break;
    case 7:
    case 1:
      if (!obsAmtDose && mdvCol != -1 && (inMdv[i] == 0 || IntegerVector::is_na(inMdv[i]))){
        stop(_("'mdv' cannot be 0 when 'evid'=%d id: %s row: %d"), cevid, CHAR(idLvl[cid-1]), i+1);
      }
      if (amtCol == -1) {
        stop(_("'amt' column missing with dosing event (EVID=%d, id: %s row: %d)"), cevid, CHAR(idLvl[cid-1]), i+1);
      }
      if (cevid == 7) {
        flg = 50;
        cevid=1;
      }
      if (ssPlain == 1 && flg != 30) ssUnknownRows.push_back(i + 1);
      else if (ssPlain == 2 && flg != 30) ssIi0Rows.push_back(i + 1);
      flg = etTransitDoseFlg(transitDoseCmt, flg, rateI, cmt);
      cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
      if (rateI == 0) allInf=false;
      else allBolus=false;
      break;
    case 2:
      cevid = 2;
      if ((cevid == 0 || (cevid == 2 && evid2isObs)) && !obsIdSeen[cid]){
        obsId.push_back(cid);
        obsIdSeen[cid] = 1;
      }
      if (flg == 30){
        rateI = 0;
        cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
        allInf=false; allBolus=false;
      } else {
        cevid = cmt100*100000+rateI*10000+cmt99*100+1;
        if (rateI == 0) allInf=false;
        else allBolus=false;
        if (caddl > 0){
          Rf_warningcall(R_NilValue, "%s", _("'addl' is ignored with 'EVID=2'"));
        }
        if (flg != 1){
          Rf_warningcall(R_NilValue, "%s", _("'ss' is ignored with 'EVID=2'"));
        }
        id.push_back(cid);
        evid.push_back(2);
        cmtF.push_back(cmt);
        time.push_back(ctime);
        if (ctime == 0){
          if (!zeroIdSeen[cid]){
            zeroId.push_back(cid);
            zeroIdSeen[cid] = 1;
          }
        }
        amt.push_back(NA_REAL);
        ii.push_back(0.0);
        dv.push_back(NA_REAL);
        limit.push_back(NA_REAL);
        cens.push_back(0);

        idxInput.push_back(i);
        addlCovDose.push_back(-1);
        recImplied.push_back(0);
        doseRow.push_back(-1);
        ndose++;
        // + cmt needs to turn on cmts.
        // This gives a zero dose to cmt
        if (cmtCol != -1 && cmt > 0 && cmt <= baseSize) {
          // Turn on state with dose
          id.push_back(cid);
          evid.push_back(cevid-flg+60);
          cmtF.push_back(cmt);
          time.push_back(ctime);
          amt.push_back(0.0);
          ii.push_back(0.0);
          dv.push_back(NA_REAL);
          limit.push_back(NA_REAL);
          cens.push_back(0);

          idxInput.push_back(i);
          addlCovDose.push_back(-1);
          recImplied.push_back(0);
          doseRow.push_back(-1);
          ndose++;
        }
        cevid = -1;
      }
      break;
    case 3:
      cevid = 3;
      if (caddl > 0){
        Rf_warningcall(R_NilValue, "%s", _("'addl' is ignored with 'EVID=3'"));
      }
      if (flg != 1){
        Rf_warningcall(R_NilValue, "%s", _("'ss' is ignored with 'EVID=3'"));
      }
      id.push_back(cid);
      evid.push_back(3);
      cmtF.push_back(cmt);
      time.push_back(ctime);
      hasReset = true;
      if (ctime == 0){
        if (!zeroIdSeen[cid]){
          zeroId.push_back(cid);
          zeroIdSeen[cid] = 1;
        }
      }
      amt.push_back(NA_REAL);
      ii.push_back(0.0);
      dv.push_back(NA_REAL);
      limit.push_back(NA_REAL);
      cens.push_back(0);

      idxInput.push_back(i);
      addlCovDose.push_back(-1);
      recImplied.push_back(0);
      doseRow.push_back(-1);
      ndose++;
      cevid = -1;
      break;
    case 4:
      // NONMEM-matching, intentional: an EVID=4 record pushes exactly ONE
      // EVID=3 reset (below), then falls through to the normal dose-record
      // logic with 'cevid' rewritten to a plain-dose code (no reset bit).
      // When this record also has 'addl' > 0, the later addl-expansion loop
      // (search "cii > 0 && caddl > 0" below) starts from this already-reset
      // 'cevid', so the repeated doses it emits are plain doses -- they do
      // NOT reset the compartment again. This matches NONMEM: expanding an
      // EVID=4 + ADDL record resets only on the first occurrence, and is
      // pinned by the real-NONMEM-derived fixture
      // tests/testthat/nmtest-evid4.rds (test-nmtest.R "evid4"), whose later
      // ADDL-equivalent rows are plain EVID=1, not EVID=4. See GitHub issue
      // #1351 and https://blog.nlmixr2.org/blog/2024-04-04-steady-state/ for
      // the analogous ADDL+SS behavior. Do not "fix" this to reset on every
      // addl repetition -- that was considered and is wrong.
      if (mdvCol != -1 && (inMdv[i] == 0 || IntegerVector::is_na(inMdv[i]))){
        stop(_("'mdv' cannot be 0 when 'evid'=4 id: %s row: %d"), CHAR(idLvl[cid-1]), i+1);
      }
      if (ssPlain == 1 && flg != 30) ssUnknownRows.push_back(i + 1);
      else if (ssPlain == 2 && flg != 30) ssIi0Rows.push_back(i + 1);
      if (amtCol == -1) {
        stop(_("'amt' column missing with dosing event (EVID=%d, id: %s row: %d)"), cevid, CHAR(idLvl[cid-1]), i+1);
      }
      id.push_back(cid);
      evid.push_back(3);
      cmtF.push_back(cmt);
      time.push_back(ctime);
      hasReset = true;
      if (ctime == 0){
        if (!zeroIdSeen[cid]){
          zeroId.push_back(cid);
          zeroIdSeen[cid] = 1;
        }
      }
      amt.push_back(NA_REAL);
      ii.push_back(0.0);
      dv.push_back(NA_REAL);
      limit.push_back(NA_REAL);
      cens.push_back(0);

      idxInput.push_back(i);   // the reset has the record's covariates: cmt(0) reads them (#1587)
      addlCovDose.push_back(-1);
      recImplied.push_back(1);
      doseRow.push_back(-1);
      ndose++;
      // Now use the transformed compartment
      flg = etTransitDoseFlg(transitDoseCmt, flg, rateI, cmt);
      cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
      if (rateI == 0) allInf=false;
      else allBolus=false;
      break;
    case 5: // replace
      if (rateI != 0) stop(_("cannot have an infusion event with a replacement event (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
      if (amtCol == -1) {
        stop(_("'amt' column missing with dosing event (EVID=%d, id: %s row: %d)"), cevid, CHAR(idLvl[cid-1]), i+1);
      }
      rateI=4;
      cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
      allInf=false;
      allBolus=false;
      break;
    case 6: // multiply
      if (rateI != 0) stop(_("cannot have an infusion event with a multiplication event (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
      if (amtCol == -1) {
        stop(_("'amt' column missing with dosing event (EVID=%d, id: %s row: %d)"), cevid, CHAR(idLvl[cid-1]), i+1);
      }
      rateI=5;
      cevid = cmt100*100000+rateI*10000+cmt99*100+flg;
      allInf=false;
      allBolus=false;
      break;
    default:
      if (cevid > 10 && cevid < 99){
        continue;
      }
      if (rateI != 0 && hasEvid){
        Rf_warningcall(R_NilValue, "%s", _("'rate' or 'dur' is ignored with classic rxode2 'EVID's"));
        rateI = 0;
      }
      if (flg!=1 && hasEvid){ // ss=1 is the same as ss=0 for NONMEM
        Rf_warningcall(R_NilValue, "%s", _("'ss' is ignored with classic rxode2 'EVID's"));
        flg=1;
      }
      // Only a user-supplied evid column can carry a hand-encoded classic
      // internal evid.  Without one, cevid was DERIVED from the amt/rate/dur
      // columns above and has to be translated like any other dose -- the
      // rateI/flg resets just above are themselves gated on hasEvid.
      classicEvid = hasEvid;
      anyClassicEvid = anyClassicEvid || classicEvid;
      int evidCmt = etTransRecordCmt(classicEvid, cevid, cmt);
      // (a translated table of a linCmt() model has the number in model order)
      if (evidCmt != cmt && cmtCol != -1 && inCmt[i] > 0 && !cmtEvidWarned &&
          !(inCmtRaw.size() > 0 && inCmtRaw[i] == evidCmt)) {
        Rf_warningcall(R_NilValue,
                       _("'cmt' is ignored with classic rxode2 'EVID's, which name their own compartment "
                         "(first at id: %s row: %d)"),
                       CHAR(idLvl[cid-1]), i+1);
        cmtEvidWarned = true;
      }
      cmt = evidCmt;
    }
    if (cevid != -1){
      if (rateI == 9){
        nevid = cmt100*100000+70001+cmt99*100;
        hasModeledRateDur = true;
      } else if (rateI == 8) {
        nevid = cmt100*100000+60001+cmt99*100;
        hasModeledRateDur = true;
      }
      // A hand-encoded classic internal evid is emitted verbatim: it already
      // names its own compartment, rate flag and steady-state flag, and the
      // switch above has warned about and cleared anything that conflicts.
      // The one thing still worth refusing is a constant-infusion steady state
      // carrying a duration, which never turns off and so steady-states the
      // compartment to zero -- the same combination the shared translator
      // rejects for a pushed dose (rxode2#1350).
      if (classicEvid) {
        int wh, wCmt, wh100, whI, wh0;
        getWh(cevid, &wh, &wCmt, &wh100, &whI, &wh0);
        // an already translated modeled rate/duration start or stop: the sort
        // below can interleave tied starts and stops of several compartments,
        // so they need the same re-pairing as a data RATE=-1/-2 dose (#2188)
        if (whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_DUR_OFF ||
            whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_RATE_OFF) {
          hasModeledRateDur = true;
        }
        if (wh0 == EVID0_SSINF && whI == EVIDF_INF_DUR) {
          stop(_("specifying duration with a steady state constant infusion makes no sense (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
        if (wh0 == EVID0_SSINF && whI == EVIDF_MODEL_DUR_ON) {
          stop(_("when using steady state constant infusion modeling duration does not make sense (id: %s, row: %d)"), CHAR(idLvl[cid-1]), i+1);
        }
      }
      // 'amt' validation, kept here (it needs the row's identity for the
      // message) and in the same order as the record emission below
      if (!classicEvid && rateI > 2 && rateI != 4 && rateI != 5 && flg != 40) {
        if (ISNA(camt) || camt == 0.0) {
          if (nevid != 2){
            stop(_("'amt' value NA or 0 for dose event (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
          }
        }
      } else if (classicEvid || !(rateI == 1 || rateI == 2)) {
        if (cevid != 0 && cevid != 2 && cevid != 9 && flg != 30 && ISNA(camt)) {
          stop(_("'amt' value NA for dose event; (id: %s, amt: %f, evid: %d rxode2 evid: %d, row: %d)"), CHAR(idLvl[cid-1]), camt, inEvid[i], cevid, (int)i+1);
        }
      }
      if (rateI == 1) {
        dur = camt / rate;
      } else if (rateI == 2) {
        dur = inDur[i];
      }
      // One pass per occurrence of the addl series (rep 0 is the record
      // itself).  What each occurrence carries, and what records it expands
      // to, comes from the shared translator in
      // inst/include/rxode2EventTranslate.h, which the runtime evid_() push
      // path uses as well, so the two cannot disagree.
      // a data dose alag() moves off its record's time (not a compartment
      // turn-off).  For its covariates a classic evid row needs a knot only
      // when it carries covariate data: a translated table's implied records
      // carry none.  A lag that reads a state needs a stop at every lagged
      // dose's data time (not at a stop's).
      bool lagCmt = false, lagState = false, classicLagged = false;
      if (classicEvid) {
        int wh, wCmt, wh100, whI, wh0;
        getWh(cevid, &wh, &wCmt, &wh100, &whI, &wh0);
        bool lagged = false;
        if (wh0 == EVID0_OFF) {
          etTransLinOff(wCmt + 1, numLin, numLinSens, numCmt, CHAR(idLvl[cid-1]), i+1);
        } else {
          for (int jj = 0; jj < curAlag.size() && !lagged; ++jj) {
            lagged = (wCmt + 1 == curAlag[jj]);
          }
        }
        classicLagged = lagged;
        // lag() of a covariate or of time: a data record at a lagged dose
        // stands at its data time even without covariate data
        lagCmt = lagged && etTransDataTime(inAdded, (int)i, rowHasCovData((int)i));
        // not a stop (a replacement or multiplication may set 0 or less); an
        // infusion's stop, modeled rate()/dur() included, moves with its start
        lagState = lagged && stateLag &&
          (camt > 0 || whI == EVIDF_REPLACE || whI == EVIDF_MULT) &&
          whI != EVIDF_MODEL_RATE_OFF && whI != EVIDF_MODEL_DUR_OFF;
      } else if (flg != 30) {
        for (int jj = 0; jj < curAlag.size() && !lagCmt; ++jj) {
          lagCmt = (cmt == curAlag[jj]);
          // a split dose lands in its targets, which may carry the alag()
          for (int kk = 1; kk < knotSplit.size() && !lagCmt; ++kk) {
            lagCmt = (cmt == knotSplit[0] && knotSplit[kk] == curAlag[jj]);
          }
        }
        // every lagged dose: an infusion's stop, modeled rate()/dur()
        // included, moves with its start
        lagState = lagCmt && stateLag;
      }
      const int seriesFlg = etTransSeriesFlg(classicEvid, cevid, flg);
      int nOcc = etTransSeriesCount(_rxAddlCount(cii, caddl), classicEvid, seriesFlg, addlDropSs);
      int addlParent = (int)evid.size();
      double addlStop = etTransAddlStop(addlLastOut, nOcc, cid, classicEvid,
                                        cevid, cmt, curAlag, knotSplit);
      if (classicEvid) modeledSs.note(cid, ctime, cevid, cii);
      for (int rep = 0; rep < nOcc; ++rep) {
        if (rep > 0) ctime += cii;
        if (rep > 0 && !addlCap.empty() &&
            (ctime > addlCap[i] || (ctime == addlCap[i] && !addlCapStrict[i]))) {
          break;
        }
        double occIi = 0.0;
        int occFlg = _rxAddlOccurrence(rep, seriesFlg, cii, caddl, addlDropSs, &occIi);
        rx_translated_event ev;
        if (classicEvid) {
          ev.n = 1;
          ev.evid[0] = etTransOccEvid(cevid, seriesFlg, occFlg);
          ev.time[0] = ctime;
          ev.amt[0] = camt;
          ev.ii[0] = occIi;
          etTransModeledStopPlain(&ev.evid[0], &ev.ii[0]);
          ev.isDose[0] = 1;
        } else {
          ev.n = _rxTranslateDoseInto(&ev, 0, ctime, cmt100, cmt99, rateI,
                                      occFlg, camt, rate, dur, occIi,
                                      /*isDur=*/0);
          if (ev.n < 0) {
            stop(_("specifying duration with a steady state constant infusion makes no sense (id: %s row: %d)"), CHAR(idLvl[cid-1]), i+1);
          }
          if (ss3 && !ss3AsSs1) {
            for (int k = 0; k < ev.n; ++k) ev.evid[k] = _rxSs3Evid(ev.evid[k]);
          }
        }
        for (int k = 0; k < ev.n; ++k) {
          id.push_back(cid);
          evid.push_back(ev.evid[k]);
          cmtF.push_back(cmt);
          time.push_back(ev.time[k]);
          amt.push_back(ev.amt[k]);
          ii.push_back(ev.ii[k]);
          dv.push_back(NA_REAL);
          limit.push_back(NA_REAL);
          cens.push_back(0);
          // a classic start links by the ii it ends up with: a repeated
          // record's is zeroed below (#2750)
          bool zeroIi = k == ev.n - 1 && _rxRawFlg(ev.evid[k]) == EVID0_REGULAR &&
            _rxAddlZeroLastIi(rep, flg, cii, caddl);
          // only the record standing in for the input row carries its
          // covariates; the companions it expands to never do, and a repeat
          // only does when addlKeepsCov asks for it
          if (rep == 0) {
            idxInput.push_back(k == 0 ? (int)i : -1);
            addlCovDose.push_back(-1);
            recImplied.push_back(k == 0 ? 0 : 1);
            // a classic record's is set by etTransClassicSsLinkAll()
            doseRow.push_back(classicEvid ? -1 : etTransCompanionDoseRow(k, (int)i));
          } else {
            etTransRepeatRow(addlKeepsCov, k, ev.evid[0], ev.evid[k], ev.amt[k], (int)i, idxInput, doseRow);
            // the dose it repeats, when it does not keep that dose's covariates
            addlCovDose.push_back(addlKeepsCov ? -1 : (int)i);
            // 2: the dose of an addl repeat (rxode2#1583)
            recImplied.push_back(k == 0 ? 2 : 1);
            if (k == 0) addlParents.emplace_back((int)evid.size() - 1, addlParent);
          }
          if (classicEvid) {
            etTransClassicSsSubj& subj = classicSs[cid];
            subj.rows.push_back({(int)evid.size() - 1, (int)i, rep > 0,
                                 classicLagged, zeroIi ? 0.0 : ev.ii[k], cii, caddl});
            int wh, wCmt, wh100, whI, wh0; // getWh() folds the ss = 3 flags
            getWh(ev.evid[k], &wh, &wCmt, &wh100, &whI, &wh0);
            subj.hasSs = subj.hasSs ||
              (classicLagged && (wh0 == EVID0_SS0 || wh0 == EVID0_SS20));
          }
          ndose++;
        }
        if (classicEvid) {
          etTransNoteInfClassic(ev.evid[0], ev.amt[0],
                                (int)evid.size() - ev.n, infClassic);
        } else {
          etTransNoteInfPairs(ev, (int)evid.size() - ev.n, infPairs);
        }
        if (_rxAddlZeroLastIi(rep, seriesFlg, cii, caddl) && !ii.empty()) {
          ii[ii.size() - 1] = 0.0;
        }
        // alag() moves the dose, but its record's time stays a covariate
        // knot (#1584); a hidden record there makes every solve stop at it.
        // A stop only for a state-dependent lag carries no covariates.
        bool covKnot = rep == 0 && !addlKeepsCov && lagCmt;
        if (covKnot || lagState) addKnot(cid, ctime, covKnot ? (int)i : -1);
        if (rep == 0 && ctime == 0){
          if (!zeroIdSeen[cid]){
            zeroId.push_back(cid);
            zeroIdSeen[cid] = 1;
          }
        }
        if (ctime > addlStop) break;
      }
    }
  }
  modeledSs.warn();
  if (hasReset && isSorted && maxShift > 0) {
    // Here EVID=3 resets time
    maxShift += 0.1;
    etTransShiftResets(id, evid, maxShift, time);
  }
  etTransClassicSsLinkAll(classicSs, id, evid, amt, time, tieOrder == "data",
                          doseRow, infPairs);
  // Dose-splitting directives: splitBolus() (bolus records), splitInfusion()
  // (infusion records), splitInfusionBolus() and splitBolusInfusion() (either).
  // Under the two mixed directives, a plain bolus record is split so the
  // designated infusion target receives a modeled infusion start/stop pair
  // and every other target receives a bolus copy: the FIRST target for
  // splitInfusionBolus(), the LAST target for splitBolusInfusion().  The
  // designated target must declare a modeled dur()/rate() property, otherwise
  // its copies stay boluses.  The parser allows at most one splitting
  // directive per model.  Translation time only: unlike splitBolus(),
  // splitInfusion()/splitInfusionBolus()/splitBolusInfusion() do not rewrite
  // doses pushed at solve time with evid_().
  IntegerVector splitCmts;
  bool splitKnown = false;
  std::vector<int> splitMark; // by record: the id of the split it went through
  {
    std::vector<int> splitRow = etTransSplitRows(inData, lName, splitKnown);
    splitMark.reserve(idxInput.size());
    for (int row : idxInput) splitMark.push_back(row < 0 ? 0 : splitRow[row]);
  }
  int splitKind = -1; // 0 bolus, 1 infusion, 2 infusion-then-bolus, 3 bolus-then-infusion
  if (splitBolusN >= 2) {
    splitKind = 0;
    splitCmts = splitBolus;
  } else if (splitInfusion.size() >= 2) {
    splitKind = 1;
    splitCmts = splitInfusion;
  } else if (splitInfBol.size() >= 2) {
    splitKind = 2;
    splitCmts = splitInfBol;
  } else if (splitBolInf.size() >= 2) {
    splitKind = 3;
    splitCmts = splitBolInf;
  }
  if (splitKind >= 0) {
    const int splitSrc = splitCmts[0];
    const int splitN = splitCmts.size();
    // per-target promotion flag for the mixed directives: the designated
    // infusion target (FIRST for splitInfusionBolus, LAST for
    // splitBolusInfusion) gets modeled dur (16) or rate (8); any other
    // target keeps its bolus copy even when it declares dur()/rate()
    std::vector<int> promote(splitN, 0);
    if (splitKind == 2 || splitKind == 3) {
      int pick = (splitKind == 2) ? 1 : splitN - 1;
      int curCmt = splitCmts[pick];
      if (statePropSplit.size() >= curCmt) {
        int prop = statePropSplit[curCmt - 1];
        if (prop & 16) {
          promote[pick] = EVIDF_MODEL_DUR_ON;
        } else if (prop & 8) {
          promote[pick] = EVIDF_MODEL_RATE_ON;
        }
      }
    }
    std::vector<int> id2;
    std::vector<int> evid2;
    std::vector<int> cmtF2;
    std::vector<double> time2;
    std::vector<double> amt2;
    std::vector<double> ii2;
    std::vector<double> dv2;
    std::vector<double> limit2;
    std::vector<int> cens2;
    std::vector<int> idxInput2;
    std::vector<int> addlCovDose2;
    std::vector<char> recImplied2;
    std::vector<int> splitMark2;
    std::vector<int> doseRow2;
    id2.reserve(id.size());
    evid2.reserve(evid.size());
    cmtF2.reserve(cmtF.size());
    time2.reserve(time.size());
    amt2.reserve(amt.size());
    ii2.reserve(ii.size());
    dv2.reserve(dv.size());
    limit2.reserve(limit.size());
    cens2.reserve(cens.size());
    idxInput2.reserve(idxInput.size());
    addlCovDose2.reserve(addlCovDose.size());
    recImplied2.reserve(recImplied.size());
    splitMark2.reserve(splitMark.size());
    doseRow2.reserve(doseRow.size());
    // where each record's copies land, to carry infPairs across
    std::vector<int> newFirst(evid.size(), 0), newCount(evid.size(), 0);
    ndose = 0;
    nobs = 0;
    mxCmt = 0;
    bool ssPromoteWarned = false;
    const int splitId = etTransSplitId(splitKind, splitCmts);
    std::vector<char> splitTaken(evid.size(), 0); // copies already matched to their dose
    for (int j = 0; j < (int)evid.size(); ++j) {
      bool splitBolusRec = _rxShouldSplitTranslatedBolus(evid[j], cmtF[j], amt[j], splitSrc);
      if (!splitBolusRec && amt[j] > 0.0 && cmtF[j] == splitSrc &&
          etTransitDoseCmt(transitDoseCmt, splitSrc)) {
        // a phantom (transitDose) source splits too: its own copy stays
        // phantom and the other targets become ordinary boluses
        int _w, _c, _w100, _wI, _w0;
        getWh(evid[j], &_w, &_c, &_w100, &_wI, &_w0);
        splitBolusRec = _wI == 0 && _w0 == EVID0_PHANTOM;
      }
      bool splitInfRec = splitBolusRec ? false :
        _rxShouldSplitTranslatedInfusion(evid[j], cmtF[j], amt[j], splitSrc);
      bool splitThis = (splitKind == 0 && splitBolusRec) ||
        (splitKind == 1 && splitInfRec) ||
        ((splitKind == 2 || splitKind == 3) && (splitBolusRec || splitInfRec));
      int whJ, eventCmtJ, wh100J, whIJ, wh0J;
      getWh(evid[j], &whJ, &eventCmtJ, &wh100J, &whIJ, &wh0J);
      // a translated table says which directive its doses went through: the same
      // one is not applied again, and another one cannot be applied on top
      bool splitDone = splitMark[j] == splitId;
      if (!splitDone && splitThis && splitMark[j] != 0) {
        Rf_errorcall(R_NilValue, "%s",
                     _("the table's doses were split by another split directive; use the untranslated data"));
      }
      if (!splitKnown && splitThis && anyClassicEvid) {
        splitDone = etTransCopiesNearby(j, splitKind, splitCmts, id, time, evid, amt, ii, idxInput, inEvid,
                                        tangentLagBolus, splitTaken);
      }
      if (splitDone) splitThis = false;
      // does this record get promoted to modeled infusion pairs, and to how many targets
      // a phantom (transitDose) source bolus promotes like a plain one
      bool plainBolusJ = whIJ == 0 && (wh0J == EVID0_REGULAR || wh0J == EVID0_PHANTOM);
      bool canPromote = splitThis && splitBolusRec && (splitKind == 2 || splitKind == 3) && plainBolusJ;
      if (isDose(evid[j])) {
        if (!splitThis) {
          ndose += 1;
        } else if (canPromote) {
          for (int k = 1; k < splitN; ++k) ndose += promote[k] ? 2 : 1;
        } else {
          ndose += splitN - 1;
        }
      } else if (isObs(evid[j]) && evid[j] != 8) nobs++;
      newFirst[j] = (int)id2.size();
      if (!splitThis) {
        id2.push_back(id[j]);
        evid2.push_back(evid[j]);
        cmtF2.push_back(cmtF[j]);
        time2.push_back(time[j]);
        amt2.push_back(amt[j]);
        ii2.push_back(ii[j]);
        dv2.push_back(dv[j]);
        limit2.push_back(limit[j]);
        cens2.push_back(cens[j]);
        idxInput2.push_back(idxInput[j]);
        addlCovDose2.push_back(addlCovDose[j]);
        recImplied2.push_back(recImplied[j]);
        splitMark2.push_back(splitDone ? splitId : splitMark[j]);
        doseRow2.push_back(doseRow[j]);
        mxCmt = max2(mxCmt, cmtF[j]);
        newCount[j] = 1;
        continue;
      }
      if (splitThis && splitBolusRec && (splitKind == 2 || splitKind == 3) && !plainBolusJ) {
        // steady-state boluses are copied as-is; warn once if the
        // designated infusion target declares a modeled infusion it
        // will not receive
        if (!ssPromoteWarned) {
          int pick = (splitKind == 2) ? 1 : splitN - 1;
          if (pick >= 1 && pick < splitN && promote[pick]) {
            Rf_warningcall(R_NilValue, "%s",
                           _("splitInfusionBolus()/splitBolusInfusion(): steady-state bolus records are not converted to modeled infusions; targets with dur()/rate() receive bolus doses"));
            ssPromoteWarned = true;
          }
        }
      }
      for (int k = 1; k < splitN; ++k) {
        int curCmt = splitCmts[k];
        auto pushRow = [&](int ev) {
          id2.push_back(id[j]);
          evid2.push_back(ev);
          cmtF2.push_back(curCmt);
          time2.push_back(time[j]);
          amt2.push_back(amt[j]);
          // the stop of a modeled infusion copied into a target that declares BOTH rate() and dur() (an adjoint tangent of a
          // moving infusion window) is marked by ii = -1: the engine takes the infused amount back at that stop
          bool netZeroStop = splitKind == 1 && (whIJ == EVIDF_MODEL_DUR_OFF || whIJ == EVIDF_MODEL_RATE_OFF) && tangentNetZero(curCmt - 1);
          bool fOnlyStop = splitKind == 1 && whIJ == EVIDF_INF_RATE && wh0J == EVID0_REGULAR && tangentFOnly(curCmt - 1);
          bool mdlRow = splitKind == 1 && wh0J == EVID0_REGULAR && (whIJ == EVIDF_MODEL_RATE_ON || whIJ == EVIDF_MODEL_RATE_OFF ||
                                                                        whIJ == EVIDF_MODEL_DUR_ON || whIJ == EVIDF_MODEL_DUR_OFF);
          double winMark = mdlRow ? tangentWinMark(curCmt - 1, splitSrc) : 0.0;
          ii2.push_back(netZeroStop ? -1.0 : fOnlyStop ? -(double)splitSrc : winMark != 0.0 ? winMark : ii[j]);
          dv2.push_back(dv[j]);
          limit2.push_back(limit[j]);
          cens2.push_back(cens[j]);
          idxInput2.push_back(idxInput[j]);
          addlCovDose2.push_back(addlCovDose[j]);
          recImplied2.push_back(recImplied[j]);
          splitMark2.push_back(splitId);
          doseRow2.push_back(doseRow[j]);
          mxCmt = max2(mxCmt, curCmt);
        };
        int promotion = canPromote ? promote[k] : 0;
        if (checkModeledRateDur && promotion == 0 && isDose(evid[j])) {
          // a source that is its own infusion target just keeps its dose
          bool infTarget = canPromote && k == ((splitKind == 2) ? 1 : splitN - 1) &&
            curCmt != splitSrc;
          etTransModeledCheckSplit(modeledChk, statePropSplit, curCmt, whIJ,
                                   plainBolusJ, infTarget);
        }
        if (promotion) {
          // modeled infusion start immediately followed by its stop,
          // mirroring the translator's own RATE=-1/-2 record pairs
          int stopFlag = promotion == EVIDF_MODEL_DUR_ON ? EVIDF_MODEL_DUR_OFF : EVIDF_MODEL_RATE_OFF;
          // the promoted infusion is never phantom, even from a phantom source
          int evJ = wh0J == EVID0_PHANTOM ? _rxEncodeEventCmtRegular(evid[j], curCmt) : evid[j];
          pushRow(_rxEncodeEventCmtInf(evJ, curCmt, promotion));
          pushRow(_rxEncodeEventCmtInf(evJ, curCmt, stopFlag));
          recImplied2.back() = 1;
          // the promoted stop is a record its dose row expands to
          doseRow2.back() = etTransPromotedDoseRow(idxInput[j], doseRow2.back());
          hasModeledRateDur = true;
        } else if (plainBolusJ && etTransitDoseCmt(transitDoseCmt, curCmt)) {
          // a split plain bolus into a target that feeds transit() gets a
          // phantom dose; steady-state and infusion records keep their
          // flags, as they do when dosed there directly
          pushRow(_rxEncodeEventCmtPhantom(evid[j], curCmt));
        } else if (wh0J == EVID0_PHANTOM) {
          // a phantom source keeps the phantom copy on itself; the other
          // targets are ordinary boluses
          pushRow(_rxEncodeEventCmtRegular(evid[j], curCmt));
        } else if (splitKind == 1 && whIJ != 0 && (whIJ == EVIDF_INF_RATE || whIJ == EVIDF_INF_DUR) && tangentLagBolus(curCmt - 1)) {
          // the start / stop of a fixed infusion as a bolus of its rate (a stop: minus the rate) into the tangent state
          int c0 = curCmt - 1;
          pushRow(((c0 / 100) * 100000) + 0 * 10000 + ((c0 % 100) + 1) * 100 + wh0J);
        } else {
          pushRow(_rxEncodeEventCmt(evid[j], curCmt));
        }
      }
      newCount[j] = (int)id2.size() - newFirst[j];
    }
    // a split infusion's start and stop are copied to the same targets in the
    // same order, so the m-th copies pair up
    std::vector<std::pair<int,int>> infPairs2;
    for (const auto& pr : infPairs) {
      if (newCount[pr.first] != newCount[pr.second]) continue;
      for (int m = 0; m < newCount[pr.first]; ++m) {
        infPairs2.emplace_back(newFirst[pr.first] + m, newFirst[pr.second] + m);
      }
    }
    infPairs.swap(infPairs2);
    // a split repeat's m-th copy repeats the dose's m-th copy
    std::vector<std::pair<int,int>> addlParents2;
    for (const auto& pr : addlParents) {
      int nP = newCount[pr.second];
      if (nP == 0) continue;
      for (int m = 0; m < newCount[pr.first]; ++m) {
        addlParents2.emplace_back(newFirst[pr.first] + m,
                                  newFirst[pr.second] + (m < nP ? m : nP - 1));
      }
    }
    addlParents.swap(addlParents2);
    std::vector<int> infClassic2;
    for (int c : infClassic) {
      for (int m = 0; m < newCount[c]; ++m) infClassic2.push_back(newFirst[c] + m);
    }
    infClassic.swap(infClassic2);
    id.swap(id2);
    evid.swap(evid2);
    cmtF.swap(cmtF2);
    time.swap(time2);
    amt.swap(amt2);
    ii.swap(ii2);
    dv.swap(dv2);
    limit.swap(limit2);
    cens.swap(cens2);
    idxInput.swap(idxInput2);
    addlCovDose.swap(addlCovDose2);
    recImplied.swap(recImplied2);
    splitMark.swap(splitMark2);
    doseRow.swap(doseRow2);
  }
  // The stop of a modeled infusion into a compartment that declares BOTH rate() and dur() (the infusion copy of an adjoint tangent of a
  // moving window) is marked ii = -1: the engine takes the infused amount back there.  Property driven, so a table translated again
  // (or never split by this model's own directive) keeps the mark.
  // the start / stop records of a fixed infusion into a tangent state of a lagged window (rx_as_*, declares alag() and f()) are boluses of the
  // rate and of minus the rate, at every translation (the first translation may not know the target's properties)
  if (anyTangentState) {
    for (int j = 0; j < (int)evid.size(); ++j) {
      int wq, cq, w100q, wIq, w0q;
      getWh(evid[j], &wq, &cq, &w100q, &wIq, &w0q);
      if ((wIq == EVIDF_INF_RATE || wIq == EVIDF_INF_DUR) && tangentLagBolus(cq))
        evid[j] = ((cq / 100) * 100000) + ((cq % 100) + 1) * 100 + w0q;
    }
  }
  if (anyTangentState && splitInfusion.size() >= 2) {
    // (again at every translation: a table translated before the target's properties were known)
    for (int j = 0; j < (int)evid.size(); ++j) {
      int wq, cq, w100q, wIq, w0q;
      getWh(evid[j], &wq, &cq, &w100q, &wIq, &w0q);
      if (wIq == EVIDF_INF_RATE && w0q == EVID0_REGULAR && tangentFOnly(cq)) ii[j] = -(double)splitInfusion[0];
      else if (wIq == EVIDF_INF_RATE && (w0q == EVID0_SS || w0q == EVID0_SS0 || w0q == EVID0_SS2 || w0q == EVID0_SS20 || w0q == EVID0_SSINF) &&
               tangentFOnly(cq))
        Rf_errorcall(R_NilValue, "%s",
                     _("a steady-state fixed-rate infusion with an eta in the bioavailability has no tangent copy (the stop-only bolus is not built for steady-state records)"));
      if ((wIq == EVIDF_MODEL_RATE_ON || wIq == EVIDF_MODEL_RATE_OFF || wIq == EVIDF_MODEL_DUR_ON || wIq == EVIDF_MODEL_DUR_OFF) &&
          w0q == EVID0_REGULAR) {
        double wm = tangentWinMark(cq, splitInfusion[0]);
        if (wm != 0.0) ii[j] = wm;
      }
    }
  }
  if (hasModeledRateDur && anyTangentState) {
    for (int j = 0; j < (int)evid.size(); ++j) {
      int wq, cq, w100q, wIq, w0q;
      getWh(evid[j], &wq, &cq, &w100q, &wIq, &w0q);
      if ((wIq == EVIDF_MODEL_DUR_OFF || wIq == EVIDF_MODEL_RATE_OFF) && tangentNetZero(cq)) ii[j] = -1.0;
    }
  }
  if (hasReset && !isSorted && maxShift > 0) {
    warning(_("there are evid=3/4 records in an incorrectly sorted dataset, system is reset, but time is not reset"));
    maxShift = 0.0;
  }
#ifdef rxSolveT
  REprintf("  Time5: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  if (checkModeledRateDur) etTransModeledCheckWarn(modeledChk, statePropSplit);
  bool redoId=false;
  if (!keepDosingOnly){
    if (obsId.size() != allId.size()){
      std::string idWarn = "IDs without observations dropped:";
      for (j = allId.size(); j--;){
        if (!obsIdSeen[allId[j]]){
          idWarn = idWarn + " " +as<std::string>(idLvl[allId[j]-1]);
          doseId.push_back(allId[j]);
          doseIdSet.insert(allId[j]);
        }
      }
      Rf_warningcall(R_NilValue, "%s", idWarn.c_str());
      redoId=true;
    }
  }
#ifdef rxSolveT
  REprintf("  Time6: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  if (zeroId.size() != allId.size()) {
    std::string idWarn = "IDs without zero-time start at the first observed time:";
    for (j = allId.size(); j--;){
      if (!zeroIdSeen[allId[j]]){
        bool skipIt=false;
        if (!keepDosingOnly){
          // Excluded from list
          if (!obsIdSeen[allId[j]]){
            skipIt=true;
          }
        }
        if (!skipIt){
          if (!_ini0){
            idWarn = idWarn + " " +as<std::string>(idLvl[allId[j]-1]);
          } else {
            id.push_back(allId[j]);
            evid.push_back(9);
            cmtF.push_back(0);
            time.push_back(0.0);
            amt.push_back(NA_REAL);
            ii.push_back(0.0);
            dv.push_back(NA_REAL);
            limit.push_back(NA_REAL);
            cens.push_back(0);

            idxInput.push_back(-1);
            addlCovDose.push_back(-1);
            recImplied.push_back(0);
            doseRow.push_back(-1);
          }
        }
      }
    }
    if (!_ini0) Rf_warningcall(R_NilValue, "%s", idWarn.c_str());
  }
  CharacterVector readFirst = rxReadFirstGet(mv);
  std::vector<std::string> readFirstIn;
  rxReadFirstCols(readFirst, dName, false, covCol, covParPos, pars,
                  {idCol, evidCol, timeCol, amtCol, cmtCol, dvCol, ssCol, rateCol, durCol, addlCol,
                   iiCol, mdvCol, dvidCol, censCol, limitCol, methodCol}, readFirstIn);
  rxReadFirstCols(readFirst, diName, true, covCol, covParPos, pars, {idIcovCol}, readFirstIn);
  if (warnCensNA) Rf_warningcall(R_NilValue, "%s", _("censoring missing 'DV' values do not make sense"));
  if (warnNaTime) Rf_warningcall(R_NilValue, "%s", _("missing 'TIME' values do not make sense (ignored)"));
  if (!obsAmtDoseRows.empty()) {
    // with no evid column the mdv column stands in for it
    std::string msg = std::string(evidIsMDV ?
                                  _("'mdv' 0 with a missing 'dv' and a nonzero 'amt' is read as a dose") :
                                  _("'evid' 0 with a missing 'dv' and a nonzero 'amt' is read as a dose")) +
      "\nrows: " + etRowList(obsAmtDoseRows);
    Rf_warningcall(R_NilValue, "%s", msg.c_str());
  }
  if (!ssUnknownRows.empty()) {
    std::string msg = std::string(_("'ss' other than 0, 1, 2 or 3 is not supported; solved as an ordinary dose")) +
      "\nrows: " + etRowList(ssUnknownRows);
    Rf_warningcall(R_NilValue, "%s", msg.c_str());
  }
  if (!ssIi0Rows.empty()) {
    std::string msg = std::string(_("steady state with 'ii' 0 needs 'amt' 0 and a rate (constant infusion); solved as an ordinary dose")) +
      "\nrows: " + etRowList(ssIi0Rows);
    Rf_warningcall(R_NilValue, "%s", msg.c_str());
  }
  if (!mdvNaNoDoseRows.empty()) {
    std::string msg = std::string(_("a missing 'mdv' with a zero 'amt' is read as 'evid' 2, not a dose")) +
      "\nrows: " + etRowList(mdvNaNoDoseRows);
    Rf_warningcall(R_NilValue, "%s", msg.c_str());
  }
#ifdef rxSolveT
  REprintf("  Time7: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  // The tie key of every translated record, and the records of a subject that
  // is dropped (they sort after every kept record and are cut off below).
  std::vector<int> sortKey(evid.begin(), evid.end());
  std::vector<unsigned char> dropRow(id.size(), 0);

  // tieOrder="data": a constant key, so the stable sort keeps the order the
  // records were emitted in, which is the row order of inData
  bool dataTieOrder = (tieOrder == "data");
  if (!keepDosingOnly && doseId.size() > 0) {
#define sortID if (dataTieOrder) {              \
      sortKey[j] = 0;                           \
    } else if (sortKey[j]==3){                  \
      sortKey[j] = NA_INTEGER+1;                \
    } else if (amt[j] == 0){                    \
      sortKey[j] = NA_INTEGER+2;                \
    } else {                                    \
      sortKey[j] = -etTransModeledStopKey(sortKey[j]); \
    }
    for (int j = (int)id.size(); j--; ){
      if (!(doseIdSet.find(id[j]) == doseIdSet.end())){
        dropRow[j] = 1; // Drop
      }
      // Duplicated below for speed.
      sortID
        }
  } else {
    for (int j = (int)sortKey.size(); j--; ){
      sortID
        }
  }
#undef sortID
  Function order1  = getRxFn(".order1");
  IntegerVector ordI;
  // Order the records by (id, time, tie key), stably.  Every record carries
  // its subject's level of the 'id' factor, so the first key is a counting
  // sort over the levels and each subject's block is then ordered on its own
  // -- one subject at a time, over rxode2's own thread count.  The emitted
  // order of a subject's records is a few already-ordered runs (the
  // observations, then each dose series), which is what timsort merges in
  // linear time.
  {
    const int nRec = (int)id.size();
    int maxId = (int)idLvl.size();
    for (int j = 0; j < nRec; ++j) if (id[j] > maxId) maxId = id[j];
    const int dropB = maxId + 1;
    std::vector<int> start(maxId + 3, 0);
    for (int j = 0; j < nRec; ++j) start[(dropRow[j] ? dropB : id[j]) + 1]++;
    for (int b = 1; b <= maxId + 2; ++b) start[b] += start[b - 1];
    std::vector<int> fill(start.begin(), start.end());
    std::vector<int> ord2(nRec);
    for (int j = 0; j < nRec; ++j) {
      ord2[fill[dropRow[j] ? dropB : id[j]]++] = j;
    }
    const int nKeep = start[dropB];
    const double *timeP = time.data();
    const int *keyP = sortKey.data();
    int *ordP = ord2.data();
    const int nthr = getRxThreads((int64_t)nRec, true);
#ifdef _OPENMP
#pragma omp parallel for num_threads(nthr) schedule(dynamic)
#endif
    for (int b = 1; b <= maxId; ++b) {
      int s0 = start[b], e0 = start[b + 1];
      if (e0 - s0 > 1) {
        SORT(ordP + s0, ordP + e0,
             [timeP, keyP](int ia, int ib) {
               double ta = timeP[ia], tb = timeP[ib];
               bool na = ISNAN(ta), nb = ISNAN(tb);
               if (na != nb) return nb;  // NA/NaN last, as na.last=TRUE
               if (!na && ta != tb) return ta < tb;
               return keyP[ia] < keyP[ib];
             });
      }
    }
    idxOutput = std::vector<int>(ord2.begin(), ord2.begin() + nKeep);
  }
  if (hasModeledRateDur) {
    // only needed when RATE=-1/-2 is present; see issue #1218
    IntegerVector ivEvid = wrap(sortKey);
    etTransPairModeledRateDur(idxOutput, id, time, evid, ivEvid, idLvl);
  }
  if (hasIcov) {
    ordI = order1(inIdCov);
    ordI = ordI-1;
    idxIcov = as<std::vector<int>>(ordI);
  }
#ifdef rxSolveT
  REprintf("  Time8: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  if (idxOutput.size()==0) stop(_("no rows in event table or input data"));
  lastId = id[idxOutput.back()]+42;
  int rmAmt = 0;
  // Remove trailing doses
  if (!keepDosingOnly) {
    for (j =idxOutput.size(); j--; ) {
      if (lastId != id[idxOutput[j]]) {
        // New id
        lastId = id[idxOutput[j]];
        while (isDose(evid[idxOutput[j]]) && amt[idxOutput[j]] > 0 && j--) {
          // keep negative doses or turning infusion off
          idxOutput[j+1] = -1;
          rmAmt++;
        }
        if (j <= 0) break;
      }
    }
    // Remove trailing dose from idO
    while(idxOutput.size() > 0 && idxOutput.back() == -1) {
      idxOutput.pop_back();
      rmAmt--;
    }
  }
  if (idxOutput.size()-rmAmt <= 0) stop(_("empty data"));
  IntegerVector infPairAttr = etTransInfPairAttr(infPairs, infClassic, idxOutput,
                                                 id, evid, amt, ii);
  IntegerVector doseRowAttr = etTransRowLinkAttr(doseRow, idxInput, recImplied,
                                                 idxOutput, evid, cmtF);
  // an addl repeat keeps its link to the row's first record
  IntegerVector addlCovDoseAttr = etTransRowLinkAttr(addlCovDose, idxInput,
                                                    recImplied, idxOutput, evid,
                                                    std::vector<int>());
  if (!keepDosingOnly) {
    nid = obsId.size();
  } else {
    nid = allId.size();
  }
  NumericVector fPars = NumericVector(pars.size()*nid, NA_REAL);
  // sorted create the vectors/list
  if (needCmt || (addCmt && !hasCmt)) {
    baseSize = 7;
  } else {
    baseSize = 6;
  }
  int censAdd = 0;
  if (censCol != -1) censAdd=1;
  if (censAdd && censNone) {
    Rf_warningcall(R_NilValue, "%s", _("while censoring is included in dataset, no observations are censored"));
    censAdd=0;
  }
  if (swapDvLimit) {
    Rf_warningcall(R_NilValue, "%s", _("'dv' and 'limit' swapped since 'limit' > 'dv'"));
  }
  int limitAdd = 0;
  if (limitCol != -1) limitAdd=1;

  List lst = List(baseSize+censAdd+limitAdd+covCol.size());
  std::vector<bool> sub0(baseSize+censAdd+limitAdd+covCol.size(), true);
  CharacterVector nme(baseSize+censAdd+limitAdd+covCol.size());
#ifdef rxSolveT
  REprintf("  Time9: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif

  // no_init: the fill loop below writes every row of each of these columns,
  // so Rcpp's zero fill is overwritten in full
  lst[0] = IntegerVector(no_init(idxOutput.size()-rmAmt));
  nme[0] = "ID";

  lst[1] = NumericVector(no_init(idxOutput.size()-rmAmt));
  nme[1] = "TIME";

  lst[2] = IntegerVector(no_init(idxOutput.size()-rmAmt));
  nme[2] = "EVID";

  lst[3] = NumericVector(no_init(idxOutput.size()-rmAmt));
  nme[3] = "AMT";

  lst[4] = NumericVector(no_init(idxOutput.size()-rmAmt));
  nme[4] = "II";

  lst[5] = NumericVector(no_init(idxOutput.size()-rmAmt));
  nme[5] = "DV";

  int cmtAdd = 0;
  if (baseSize == 7){
    lst[6] = IntegerVector(no_init(idxOutput.size()-rmAmt));
    nme[6] = "CMT";
    cmtAdd=1;
  }

  if (censAdd){
    lst[baseSize] = IntegerVector(no_init(idxOutput.size()-rmAmt));
    nme[baseSize] = "CENS";
    baseSize++;
  }

  if (limitAdd){
    lst[baseSize] = NumericVector(no_init(idxOutput.size()-rmAmt));
    nme[baseSize] = "LIMIT";
    baseSize++;
  }
  List lst1(1+covCol.size());
  CharacterVector nme1(1+covCol.size());
  std::vector<bool> sub1(1+covCol.size(), true);

  lst1[0] = IntegerVector(nid);
  nme1[0] = "ID";

  for (j = 0; j < (int)(covCol.size()); j++){
    int covColj = covCol[j];
    if (hasCmt && covColj >= 0 && j == cmtI) {
      lst[baseSize+j] = IntegerVector(idxOutput.size()-rmAmt);
      nme[baseSize+j] = pars[covParPos[j]];
      sub0[baseSize+j] = false;
      lst1[1+j] = IntegerVector(nid);
      nme1[1+j] = nme[baseSize+j];
      sub1[1+j] = true;
    } else {
      nvTmp = NumericVector(nid);
      nme[baseSize+j] = pars[covParPos[j]];
      if (covColj < 0) {
        // An 'iCov' covariate is invariant within an id, so the per-row column
        // is a zero-length placeholder -- except under 'allTimeVar', where the
        // row loop writes it for every output row and it must be full length.
        if (allTimeVar) {
          lst[baseSize+j] = NumericVector(idxOutput.size()-rmAmt);
        } else {
          lst[baseSize+j] = NumericVector(0);
        }
        SEXP curCov = iCov_[-covColj-1];
        if (!Rf_isNull(inDataF[j])) {
          curCov = inDataF[j];
        }
        NumericVector curNV = curCov;
        for (int idx1c=curNV.size(); idx1c--;) {
          double vcur = curNV[idxIcov[idx1c]];
          fPars[idx1c*pars.size()+covParPos[j]] = vcur;
          nvTmp[idx1c] = vcur;
        }
      } else {
        lst[baseSize+j] = NumericVector(idxOutput.size()-rmAmt);
      }
      lst1[1+j] = nvTmp;
      sub0[baseSize+j] = false;
      nme1[1+j] = nme[baseSize+j];
      sub1[1+j] = true;
    }
  }
  List keepL = List(keepCol.size());
  CharacterVector keepN(keepCol.size());
  IntegerVector keepLc(keepCol.size());
  for (j = 0; j < (int)(keepCol.size()); j++){
    // size = the same size as the output with exception of the rmAmt or tr
    keepL[j] = NumericVector(idxOutput.size()-rmAmt);
    int keepColj = keepCol[j];
    const char* cmp;
    if (keepColj >= 0) {
      keepN[j] = dName[keepColj];
      cmp = CHAR(dName[keepColj]);
    } else {
      keepN[j] = diName[-keepColj-1];
      cmp = CHAR(diName[-keepColj-1]);
    }
    keepLc[j] = 0;
    for (int ip = pars.size(); ip--;){
      if (!strcmp(cmp, CHAR(pars[ip]))) {
        keepLc[j] = ip+1;
        break;
      }
    }
  }
#ifdef rxSolveT
  REprintf("  Time10: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  IntegerVector ivTmp;
  lastId = NA_INTEGER;
  bool addId = false, added=false;
  int idx1=nid, nTv=0;
  std::vector<int> covParPosTV;
  bool cmtFadd = false;
  int jj = idxOutput.size()-rmAmt;
  List inDataFK(keepCol.size());
  List inDataFKL(keepCol.size());
  bool calcIcovKeepIdx = false;
  IntegerVector iCovKeepIdx;
  std::vector<int> covParInterpMv = as<std::vector<int>>(mv[RxMv_interp]);
  for (j = 0; j < (int)(keepCol.size()); j++) {
    int keepColj = keepCol[j];
    SEXP cur;
    if (keepColj >= 0) {
      cur = inData[keepColj];
    } else {
      // Need to create a new vector that as if it was a covariate from the data
      if (!calcIcovKeepIdx) {
        List inDf(2);
        inDf[0] = inId;
        IntegerVector inDfIdx(inId.size());
        std::iota(inDfIdx.begin(), inDfIdx.end(), 0);
        inDf[1]  = inDfIdx;
        inDf.attr("names") = CharacterVector::create("id", "idx0");
        inDf.attr("class") = "data.frame";
        inDf.attr("row.names") = IntegerVector::create(NA_INTEGER, -inId.size());
        List iDf(2);
        iDf[0] = inIdCov;
        IntegerVector iDfIdx(inIdCov.size());
        std::iota(iDfIdx.begin(), iDfIdx.end(), 0);
        iDf[1]  = iDfIdx;
        iDf.attr("names") = CharacterVector::create("id", "idxi");
        iDf.attr("class") = "data.frame";
        iDf.attr("row.names") = IntegerVector::create(NA_INTEGER, -inIdCov.size());
        Function getIcovIdx = getRxFn(".getIcovIdx");
        iCovKeepIdx = getIcovIdx(inDf, iDf);
        calcIcovKeepIdx = true;
      }
      SEXP cur2 = iCov_[-keepColj-1];
      if (TYPEOF(cur2) == STRSXP) {
        CharacterVector cur3 = as<CharacterVector>(cur2);
        CharacterVector cur4(iCovKeepIdx.size());
        for (int i = iCovKeepIdx.size(); i--;) {
          int idx = iCovKeepIdx[i];
          if (idx == NA_INTEGER || idx < 0 || idx >= cur3.size()) {
            cur4[i] = NA_STRING;
          } else {
            cur4[i] = cur3[idx];
          }
        }
        cur = wrap(cur4);
        // save attributes
        Rf_copyMostAttrib(cur2, cur);
      } else if (TYPEOF(cur2) == INTSXP){
        // Create an integer vector for each element
        IntegerVector cur3 = as<IntegerVector>(cur2);
        IntegerVector cur4(iCovKeepIdx.size());
        for (int i = iCovKeepIdx.size(); i--;) {
          int idx = iCovKeepIdx[i];
          if (idx == NA_INTEGER || idx < 0 || idx >= cur3.size()) {
            cur4[i] = NA_INTEGER;
          } else {
            cur4[i] = cur3[idx];
          }
        }
        cur = wrap(cur4);
        // save attributes
        Rf_copyMostAttrib(cur2, cur);
      } else if (TYPEOF(cur2) == REALSXP) {
        NumericVector cur3 = as<NumericVector>(cur2);
        NumericVector cur4(iCovKeepIdx.size());
        for (int i = iCovKeepIdx.size(); i--;) {
          int idx = iCovKeepIdx[i];
          if (idx == NA_INTEGER || idx < 0 || idx >= cur3.size()) {
            cur4[i] = NA_REAL;
          } else {
            cur4[i] = cur3[idx];
          }
        }
        // save attributes
        std::vector<std::string> attr = cur3.attributeNames();
        for (int i = attr.size(); i--;) {
          cur4.attr(attr[i]) = cur3.attr(attr[i]);
        }
        cur = wrap(cur4);
        // save attributes
        Rf_copyMostAttrib(cur2, cur);
      } else if (TYPEOF(cur2) == LGLSXP) {
        LogicalVector cur3 = as<LogicalVector>(cur2);
        LogicalVector cur4(iCovKeepIdx.size());
        for (int i = iCovKeepIdx.size(); i--;) {
          int idx = iCovKeepIdx[i];
          if (idx == NA_INTEGER || idx < 0 || idx >= cur3.size()) {
            cur4[i] = NA_LOGICAL;
          } else {
            cur4[i] = cur3[idx];
          }
        }
        cur = wrap(cur4);
        // save attributes
        Rf_copyMostAttrib(cur2, cur);
      } else {
        stop(_("the columns that are kept must be either an underlying logical, string, factor, integer number, or real number"));
      }
    }
    RObject calc;
    List curType(3);
    if (TYPEOF(cur) == STRSXP){
      calc = convertId_(cur);
      curType[0] = IntegerVector::create(1);
      curType[1] = calc.attr("levels");
      curType[2] = etTranGetAttrKeep(cur);
      calc.attr("levels") = R_NilValue;
      calc.attr("class") = R_NilValue;
      inDataFK[j] = as<NumericVector>(calc);
      inDataFKL[j] = curType;
    } else if (TYPEOF(cur) == INTSXP){
      calc = cur;
      if (calc.hasAttribute("levels")) {
        // need to check type
        calc = clone(cur); // make sure they don't affect changes
        curType[0] = IntegerVector::create(2);
        curType[1] = calc.attr("levels");
        curType[2] = etTranGetAttrKeep(cur);
        calc.attr("levels") = R_NilValue;
        calc.attr("class") = R_NilValue;
        inDataFK[j] = as<NumericVector>(calc);
      } else {
        curType[0] = IntegerVector::create(3);
        curType[1] = R_NilValue;
        curType[2] = etTranGetAttrKeep(cur);
        inDataFK[j] = as<NumericVector>(calc);
      }
      inDataFKL[j] = curType;
    } else if (TYPEOF(cur) == REALSXP) {
      curType[0] = IntegerVector::create(4);
      curType[1] = R_NilValue;
      curType[2] = etTranGetAttrKeep(cur);
      inDataFK[j] = cur;
      inDataFKL[j] = curType;
    } else if (TYPEOF(cur) == LGLSXP) {
      curType[0]  = IntegerVector::create(5);
      curType[1]  = R_NilValue;
      curType[2] = etTranGetAttrKeep(cur);
      inDataFK[j] = as<NumericVector>(cur);
      inDataFKL[j] = curType;
    } else {
      stop(_("the columns that are kept must be either an underlying logical, string, factor, integer number, or real number"));
    }
  }
  // The row loop below reads every covariate column once per output row.
  // Coercing to double there costs a whole-column allocation and copy for each
  // integer or logical column on each row, which makes the loop quadratic in
  // the number of rows.  Coerce each column to double once, here, and keep the
  // coerced columns alive in covD so covDp[] stays valid for the loop.  A
  // column that is already double is not copied at all.
  List covD(covCol.size());
  std::vector<double*> covDp(covCol.size(), NULL);
  std::vector<R_xlen_t> covDn(covCol.size(), 0);
  for (j = 0; j < (int)(covCol.size()); j++) {
    int covColj = covCol[j];
    // cmt is carried as an integer compartment column, not a double covariate
    if (hasCmt && covColj >= 0 && j == cmtI) continue;
    SEXP curCov;
    if (covColj >= 0) {
      // This comes from the original data
      curCov = inData[covColj];
    } else {
      // this comes from the individual covariate table
      curCov = iCov_[-covColj-1];
    }
    if (!Rf_isNull(inDataF[j])) {
      curCov = inDataF[j];
    }
    NumericVector curCovD = as<NumericVector>(curCov);
    covD[j]  = curCovD;
    covDp[j] = REAL(curCovD);
    covDn[j] = curCovD.size();
  }
  // The output columns below are ours -- allocated above as IntegerVector /
  // NumericVector -- so re-wrapping them per row only pays Rcpp's
  // preserve/release bookkeeping.  Take the pointers once.
  int    *outId    = INTEGER(lst[0]);
  int    *outId1   = INTEGER(lst1[0]);
  double *outTime  = REAL(lst[1]);
  int    *outEvid  = INTEGER(lst[2]);
  double *outAmt   = REAL(lst[3]);
  double *outIi    = REAL(lst[4]);
  double *outDv    = REAL(lst[5]);
  int    *outCmt   = cmtAdd  ? INTEGER(lst[6])              : NULL;
  int    *outCens  = censAdd ? INTEGER(lst[6+cmtAdd])       : NULL;
  double *outLimit = limitAdd? REAL(lst[6+cmtAdd+censAdd])  : NULL;
  std::vector<double*> keepP(keepCol.size(), NULL);
  for (j = 0; j < (int)(keepCol.size()); j++) keepP[j] = REAL(keepL[j]);
  // covariate output columns; the cmt covariate is the one integer column
  std::vector<double*> covOutP(covCol.size(), NULL);
  std::vector<int*>    covOutI(covCol.size(), NULL);
  std::vector<double*> cov1P(covCol.size(), NULL);
  for (j = 0; j < (int)(covCol.size()); j++) {
    if (hasCmt && covCol[j] >= 0 && j == cmtI) {
      covOutI[j] = INTEGER(lst[baseSize+j]);
      continue;
    }
    if (!allTimeVar && covCol[j] < 0) continue;
    covOutP[j] = REAL(lst[baseSize+j]);
    cov1P[j]   = REAL(lst1[1+j]);
  }
  int maxItemsPerId = 0;
  int curItems = 0;
  // Observations (evid 0) per subject, accumulated by Welford's method as the
  // rows are written; a homogeneous group's row counts once per real id.
  etTransObsDensity obsD;
  List homGroupsL;
  if (hasHomGroups) homGroupsL = as<List>(homGroupsS);
  // Output rows that are not data records, for a model whose PK-type
  // statements read `time` (rxode2#1429) or that re-reads modeled rates and
  // durations at data records (rxode2#1586), and the addl repeat doses among
  // them, for a model whose f()/alag()/rate()/dur() may (rxode2#1583)
  std::vector<int> pkSkipRows;
  std::vector<int> addlRepRows;
  std::vector<int> addlParentOff; // rows back to the dose each repeat repeats
  IntegerVector mvFlags = mv[RxMv_flags];
  int mvNeedSort = Rf_length(mv[RxMv_needSort]) > 0 ? as<int>(mv[RxMv_needSort]) : 0;
  bool needAddlRep = mvFlags.size() > RxMvFlag_doseTime &&
    mvFlags[RxMvFlag_doseTime] != 0;
  std::vector<int> addlOutRow, addlParentOf;
  if (needAddlRep) {
    std::vector<int> outPre;
    etTransInfOutRows(idxOutput, evid.size(), addlOutRow, outPre);
    addlParentOf.assign(evid.size(), -1);
    for (const auto& pr : addlParents) addlParentOf[pr.first] = pr.second;
  }
  bool needPkSkip = (needAddlRep ||
                     (mvFlags.size() > RxMvFlag_pkTime && mvFlags[RxMvFlag_pkTime] != 0) ||
                     (mvNeedSort & (needSortRate | needSortDur)) != 0) &&
    recImplied.size() == idxInput.size();
  for (i =idxOutput.size(); i--;){
    if (idxOutput[i] != -1) {
      jj--;
      if (needPkSkip && recImplied[idxOutput[i]]) {
        pkSkipRows.push_back(jj + 1);
        if (needAddlRep && recImplied[idxOutput[i]] == 2) {
          addlRepRows.push_back(jj + 1);
          int par = addlParentOf[idxOutput[i]];
          int parRow = par >= 0 ? addlOutRow[par] : -1;
          addlParentOff.push_back(parRow >= 0 && parRow < jj ? jj - parRow : 0);
        }
      }
      outId[jj] = id[idxOutput[i]];
      if (lastId != id[idxOutput[i]]) {
        maxItemsPerId = max2(curItems, maxItemsPerId);
        if (lastId != NA_INTEGER) {
          obsD.endSubject(etTransHomWeight(homGroupsL, lastId));
        }
        curItems=0;
        addId=true;
        idx1--;
        if (idx1 < 0) stop(_("number of individuals not calculated correctly"));
        // Add ID
        outId1[idx1] = id[idxOutput[i]];
        lastId=id[idxOutput[i]];
      }
      // retId[i]=id[idxOutput[i]];
      outTime[jj] = time[idxOutput[i]];
      outEvid[jj] = evid[idxOutput[i]];
      if (outEvid[jj] == 0) obsD.obs(cmtF[idxOutput[i]]);
      outAmt[jj] = amt[idxOutput[i]];
      outIi[jj] = ii[idxOutput[i]];
      outDv[jj] = dv[idxOutput[i]];
      if (cmtAdd)  outCmt[jj]   = cmtF[idxOutput[i]];
      if (censAdd) outCens[jj]  = cens[idxOutput[i]];
      if (limitAdd) outLimit[jj] = limit[idxOutput[i]];
      // Now add the other items.
      added=false;
      if (idxInput[idxOutput[i]] == -1) {
        // not in data
        for (j = 0; j < (int)(keepCol.size()); j++){
          keepP[j][jj] = NA_REAL;
        }
      } else {
        for (j = 0; j < (int)(keepCol.size()); j++){
          // These keep variables are added.
          keepP[j][jj] = REAL(inDataFK[j])[idxInput[idxOutput[i]]];
        }
      }
      for (j = 0; j < (int)(covCol.size()); j++){
        int covColj = covCol[j];
        if (hasCmt && covColj >= 0 &&j == cmtI) {
          covOutI[j][jj] = cmtF[idxOutput[i]];
          if (!cmtFadd){
            sub0[baseSize+j] = true;
            sub1[1+j] = false;
            covParPosTV.push_back(covParPos[j]);
            cmtFadd=true;
            nTv++;
          }
        } else {
          if (!allTimeVar && covColj < 0) continue;
          double *covOut = covOutP[j];
          if (idxInput[idxOutput[i]] == -1){
            // These should be ignored for interpolation.
            covOut[jj] = NA_REAL;
          } else {
            // These covariates are added; covDp[j] is the column already
            // coerced to double above.
            double *curCovD = covDp[j];
            R_xlen_t curCovDn = covDn[j];
            if (covColj < 0) {
              // By definition, not time varying, no need to check
              // curCovD in this case is the column sorted by id
              // so we get the current
              // idx1 = the index of the current id
              if (allTimeVar) {
                covOut[jj] = curCovD[idxIcov[idx1]];
              }
              // nvTmp = as<NumericVector>(lst1[1+j]);
              // double vCur = curCovD[idx1];
              // nvTmp[idx1] = vCur;
              // fPars[idx1*pars.size()+covParPos[j]] = nvTmp[idx1];
            } else {
              covOut[jj] = curCovD[idxInput[idxOutput[i]]];
              if (addId) {
                double *cov1 = cov1P[j];
                int iCur = i;
                int idxOut = i;
                int idxIn = i;
                double vCur = curCovD[idxInput[idxOutput[i]]];
                // Could be NA, look for non NA value OR beginning of subject.
                // The enclosing loop walks the output rows backwards, so addId
                // is set on a subject's LAST row and walking iCur down from
                // there covers every one of that subject's rows.  Searching
                // forwards as well would only reach the next subject, which
                // the lastId guard rejects.
                while (ISNA(vCur) && iCur != 0 &&
                       id.size() > (idxOut = idxOutput[iCur]) &&
                       idxOut >= 0 &&
                       lastId == id[idxOut] &&
                       idxInput.size() > idxOut &&
                       curCovDn > (idxIn = idxInput[idxOut]) &&
                       idxIn >= 0) {
                  vCur = curCovD[idxIn];
                  iCur--;
                }
                if (ISNA(vCur)) {
                  Rf_warningcall(R_NilValue,
                                 "column '%s' has only 'NA' values for id '%s'" , CHAR(nme1[1+j]),
                                 CHAR(idLvl[((inId.size() == 0) ? 1 : lastId)-1]));
                }
                cov1[idx1] = vCur;
                fPars[idx1*pars.size()+covParPos[j]] = cov1[idx1];
                added = true;
              } else if (sub1[1+j]) {
                double *cov1 = cov1P[j];
                double cur2 = curCovD[idxInput[idxOutput[i]]];
                if (!ISNA(cur2) && cov1[idx1] != cur2){
                  sub0[baseSize+j] = true;
                  sub1[1+j] = false;
                  fPars[idx1*pars.size()+covParPos[j]] = NA_REAL;
                  if (std::find(covParPosTV.begin(), covParPosTV.end(), covParPos[j]) == covParPosTV.end()){
                    covParPosTV.push_back(covParPos[j]);
                  }
                  nTv++;
                }
              }
            }
          }
        }
      }
      if (added && addId){
        addId=false;
        added=false;
      }
      curItems++;
    }
  }
  maxItemsPerId = max2(curItems, maxItemsPerId);
  if (lastId != NA_INTEGER) {
    obsD.endSubject(etTransHomWeight(homGroupsL, lastId));
  }
#ifdef rxSolveT
  REprintf("  Time11: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif

  if (!dropUnits && addTimeUnits){
    NumericVector tmpN = as<NumericVector>(lst[1]);
    Rf_setAttrib(tmpN, R_ClassSymbol, wrap("units"));
    tmpN.attr("units") = timeUnits;
  }
  if (!dropUnits && addAmtUnits){
    NumericVector tmpN = as<NumericVector>(lst[3]);
    Rf_setAttrib(tmpN, R_ClassSymbol, wrap("units"));
    tmpN.attr("units") = amtUnits;
  }
  // Now subset based on time-varying covariates
  List lstF;
  CharacterVector nmeF;
  if (allTimeVar){
    lstF = List(baseSize+covCol.size());
    nmeF = CharacterVector(baseSize+covCol.size());
  } else {
    lstF = List(baseSize+nTv);
    nmeF = CharacterVector(baseSize+nTv);
  }
  j=0;
  for (i = 0; i < lst.size();i++){
    if (allTimeVar || sub0[i]){
      lstF[j]=lst[i];
      nmeF[j]=nme[i];
      j++;
    }
  }
  j=0;
  // covCol is filled walking the data columns backwards, so the mixest/mixunif
  // column can sit anywhere in lst1; find it by name.
  int mixIdx = -1;
  if (hasMixest || hasMixUnif) {
    const char *mixNm = hasMixest ? "mixest" : "mixunif";
    for (i = 1; i < lst1.size(); i++) {
      if (!rxstrcmpi(CHAR(nme1[i]), mixNm)) {
        mixIdx = i;
        break;
      }
    }
  }
  if (hasMixest && (mixIdx == -1 || !sub1[mixIdx])) {
    stop(_("mixest is time-varying but must be constant within an individual"));
  }
  if (hasMixUnif && (mixIdx == -1 || !sub1[mixIdx])) {
    stop(_("mixunif is time-varying but must be constant within an individual"));
  }
  int rmExtra = 0;
  RObject mixUnif = R_NilValue;
  if (hasMixest || hasMixUnif) {
    rmExtra = 1;
    NumericVector mixEst = as<NumericVector>(lst1[mixIdx]);
    NumericVector mixUnifNV(nid);
    for (i = 0; i < nid; i++) {
      if (hasMixest) {
        if (mixEst[i] <= 0 || mixEst[i] > nmix) {
          stop(_("mixest must be between 1 and %d for this model"), nmix);
        }
        if (std::trunc(mixEst[i]) != mixEst[i]) {
          stop(_("mixest must be an integer value, one non-integer value is %f"), mixEst[i]);
        }
      } else {
        if (mixEst[i] < 0 || mixEst[i] > 1) {
          stop(_("mixunif must be between 0 and 1"));
        }
      }
      // These are determined by the mixture probabilities, and cannot
      // be determined without the parameter estimates
      mixUnifNV[i] = mixEst[i];
    }
    mixUnif = wrap(mixUnifNV);
    // erase "mixest" or "mixunif" from the covParPos
    covParPos.erase(std::remove(covParPos.begin(), covParPos.end(), parn),
                    covParPos.end());

    // Remove mixest from the covUnits
    List covUnits2(covCol.size()-1);
    CharacterVector covUnitsN2(covCol.size()-1);
    j = 0;
    if (hasMixest) {
      for (i = 0; i < covCol.size(); i++){
        if (rxstrcmpi(CHAR(covUnitsN[i]), "mixest")) {
          covUnits2[j] = covUnits[i];
          covUnitsN2[j] = covUnitsN[i];
          j++;
        }
      }
    } else {
      for (i = 0; i < covCol.size(); i++){
        if (rxstrcmpi(CHAR(covUnitsN[i]), "mixunif")) {
          covUnits2[j] = covUnits[i];
          covUnitsN2[j] = covUnitsN[i];
          j++;
        }
      }
    }
    Rf_setAttrib(covUnits2, R_NamesSymbol, covUnitsN2);
    covUnits = covUnits2;
    covUnitsN = covUnitsN2;

    // Remove mixest or mixunif from $pars

    NumericVector fPars2 = NumericVector((pars.size()-1)*nid, NA_REAL);
    for (i = 0; i < nid; i++){
      // copy, removing the last row
      std::copy(fPars.begin() + i*pars.size(),
                fPars.begin() + i*pars.size() + pars.size() - 1,
                fPars2.begin()+ i*(pars.size()-1));
    }
    Rf_setAttrib(fPars2, R_DimSymbol,
                 IntegerVector::create(pars.size()-1, nid));
    Rf_setAttrib(fPars2, R_DimNamesSymbol,
                 List::create(as<CharacterVector>(mv[RxMv_params]), R_NilValue));

    fPars = fPars2;

    // Remove mixest or mixunif from levelInfo
    List inDataLvlN2(covCol.size()+strAssign.size()-1);
    List inDataLvl2(covCol.size()+strAssign.size()-1);
    int j = 0;
    if (hasMixest) {
      for (i = 0; i < inDataLvl.size(); ++i) {
        if (rxstrcmpi(CHAR(inDataLvlN[i]), "mixest")) {
          inDataLvlN2[j] = inDataLvlN[i];
          inDataLvl2[j] = inDataLvl[i];
          j++;
        }
      }
    } else {
      for (i = 0; i < inDataLvl.size(); ++i) {
        if (rxstrcmpi(CHAR(inDataLvlN[i]), "mixunif")) {
          inDataLvlN2[j] = inDataLvlN[i];
          inDataLvl2[j] = inDataLvl[i];
          j++;
        }
      }
    }
    Rf_setAttrib(inDataLvl2, R_NamesSymbol, inDataLvlN2);
    inDataLvl = inDataLvl2;
  } else {
    Rf_setAttrib(fPars, R_DimSymbol,
                 IntegerVector::create(pars.size(), nid));

    Rf_setAttrib(fPars, R_DimNamesSymbol,
                 List::create(pars, R_NilValue));
  }
  List lst1F(1+covCol.size()-nTv-rmExtra);
  CharacterVector nme1F(1+covCol.size()-nTv-rmExtra);
  j = 0;
  for (i = 0; i < lst1.size();i++){
    if (sub1[i] && i != mixIdx) {
      lst1F[j]=lst1[i];
      nme1F[j]=nme1[i];
      j++;
    }
  }
  CharacterVector cls = CharacterVector::create("rxEtTran","data.frame");
  if (covCol.size() == 0 && !rxIsInt(lst1F[0]) && !redoId){
    stop(_("corrupted event table"));
  }
#ifdef rxSolveT
  REprintf("  Time12: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  IntegerVector tmp = lst1F[0];
  CharacterVector idLvl2;
  if (redoId){
    Rf_setAttrib(tmp, R_ClassSymbol, wrap("factor"));
    Rf_setAttrib(tmp, R_LevelsSymbol, idLvl);
    tmp = convertId_(tmp);//as<IntegerVector>();
    idLvl2 = tmp.attr("levels");
    Rf_setAttrib(tmp, R_ClassSymbol, R_NilValue);
    Rf_setAttrib(tmp, R_LevelsSymbol, R_NilValue);
    lst1F[0] = tmp;
  }

#ifdef rxSolveT
  REprintf("  Time13: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif

  Rf_setAttrib(lst1F, R_NamesSymbol, nme1F);
  Rf_setAttrib(lst1F, R_ClassSymbol, wrap("data.frame"));
  Rf_setAttrib(lst1F, R_RowNamesSymbol,
               IntegerVector::create(NA_INTEGER, -nid));
  List e(35);
  RxTransNames;
  e[RxTrans_ndose] = IntegerVector::create(ndose);
  e[RxTrans_nobs]  = IntegerVector::create(nobs);
  e[RxTrans_nid]   = IntegerVector::create(nid);
  e[RxTrans_cov1] = lst1F;
  e[RxTrans_covParPos]  = wrap(covParPos);
  e[RxTrans_covParPosTV] = wrap(covParPosTV); // Time-varying pos
  // We minus 2 here because that way that the covariates
  // interpolation will match the interpolation method defined in
  // the rxControl() object
  if (allTimeVar){
    e[RxTrans_sub0] = wrap(sub0);
    e[RxTrans_baseSize] = baseSize;
    e[RxTrans_nTv] = IntegerVector::create(nTv);
    e[RxTrans_lst] = lst;
    e[RxTrans_nme] = nme;
  } else {
    e[RxTrans_sub0] = R_NilValue;
    e[RxTrans_baseSize] = R_NilValue;
    e[RxTrans_nTv] = R_NilValue;
    e[RxTrans_lst] = R_NilValue;
    e[RxTrans_nme] = R_NilValue;
  }
  std::vector<int> covParPos0;
  // flag the time-varying covariates
  for (j = covParPos.size();j--;) {
    if (std::find(covParPosTV.begin(), covParPosTV.end(), covParPos[j]) == covParPosTV.end()) {
      covParPos0.push_back(covParPos[j]);
    }
  }
  e[RxTrans_covParPos0] = wrap(covParPos0);
  e[RxTrans_covUnits] = covUnits;
  e[RxTrans_pars] = fPars;
  e[RxTrans_allBolus] = allBolus;
  e[RxTrans_allInf] = allInf;
  e[RxTrans_mxCmt] = mxCmt;
  e[RxTrans_lib_name] = trans["lib.name"]; // FIXME
  e[RxTrans_addCmt] = addCmt;
  e[RxTrans_cmtInfo] = cmtInfo;
  if (hasHomIdLevels) {
    e[RxTrans_idLvl] = homIdLevelsS;
  } else if (redoId){
    e[RxTrans_idLvl] = idLvl2;
  } else {
    e[RxTrans_idLvl] = idLvl;
  }
  e[RxTrans_allTimeVar] = allTimeVar;
  e[RxTrans_keepDosingOnly] = true;
  e[RxTrans_censAdd] = censAdd;
  e[RxTrans_limitAdd] = limitAdd;
  e[RxTrans_levelInfo] = inDataLvl;
  e[RxTrans_idInfo] = idInt;
  e[RxTrans_maxShift] = maxShift;
  Rf_setAttrib(keepL, R_NamesSymbol, keepN);
  Rf_setAttrib(keepL, R_ClassSymbol, wrap("data.frame"));
  Rf_setAttrib(keepL, R_RowNamesSymbol,
               IntegerVector::create(NA_INTEGER,-idxOutput.size()+rmAmt));
  Rf_setAttrib(keepL, Rf_install("keepCov"), wrap(keepLc));
  e[RxTrans_keepL] = List::create(_["keepL"]=keepL, _["keepLtype"]=inDataFKL);
  e[RxTrans_maxItemsPerId] = maxItemsPerId;
  e[RxTrans_mixUnif] = mixUnif;
  e[RxTrans_nobsMean] = obsD.all.mean;
  e[RxTrans_nobsSd] = obsD.all.sd();
  e[RxTrans_nobsCmt] = obsD.byCmtDf(Rf_isNull(cmtInfo) ? state
                                     : as<CharacterVector>(cmtInfo));
  e[RxTrans_nobsN] = obsD.all.n;
  Rf_setAttrib(e, R_ClassSymbol, wrap("rxHidden"));
  cls.attr(".rxode2.lst") = e;
  // for the warning of .rxReadFirstWarn(), which a solve gives once
  rxReadFirstKeep(cls, readFirstIn);
  tmp = lstF[0];
  if (redoId){
    Rf_setAttrib(tmp, R_ClassSymbol, wrap("factor"));
    Rf_setAttrib(tmp, R_LevelsSymbol, idLvl);
    tmp = convertId_(tmp);
    //as<IntegerVector>();
    Rf_setAttrib(tmp, R_ClassSymbol, R_NilValue);
    Rf_setAttrib(tmp, R_LevelsSymbol, R_NilValue);
    lstF[0]=tmp;
  }
  if (!dropUnits){
    Rf_setAttrib(tmp, R_ClassSymbol, wrap("factor"));
    if (redoId){
      Rf_setAttrib(tmp, R_LevelsSymbol, idLvl2);
    } else {
      Rf_setAttrib(tmp, R_LevelsSymbol, idLvl);
    }
  }
#ifdef rxSolveT
  REprintf("  Time14: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  if (hasHomGroups) {
    Rf_setAttrib(lstF, Rf_install("rxHomGroups"), homGroupsS);
  }
  if (hasHomIdLevels) {
    Rf_setAttrib(lstF, Rf_install("rxHomIdLevels"), homIdLevelsS);
  }
  if (infPairAttr.size() > 0) {
    Rf_setAttrib(lstF, Rf_install("rxInfPair"), infPairAttr);
  }
  etTransMarkNotData(lstF, mvFlags, idxOutput, idxInput, recImplied, evid, inData, lName);
  etTransMarkSplit(lstF, splitMark, idxOutput, splitKind >= 0);
  if (pkSkipRows.size() > 0) {
    std::reverse(pkSkipRows.begin(), pkSkipRows.end());
    Rf_setAttrib(lstF, Rf_install("rxPkSkip"), wrap(pkSkipRows));
  }
  if (addlRepRows.size() > 0) {
    std::reverse(addlRepRows.begin(), addlRepRows.end());
    Rf_setAttrib(lstF, Rf_install("rxAddlRep"), wrap(addlRepRows));
    std::reverse(addlParentOff.begin(), addlParentOff.end());
    Rf_setAttrib(lstF, Rf_install("rxAddlParent"), wrap(addlParentOff));
  }
  if (doseRowAttr.size() > 0) {
    Rf_setAttrib(lstF, Rf_install("rxDoseRow"), doseRowAttr);
  }
  if (addlCovDoseAttr.size() > 0) {
    Rf_setAttrib(lstF, Rf_install("rxAddlCovDose"), addlCovDoseAttr);
  }
  Rf_setAttrib(lstF, R_NamesSymbol, nmeF);
  Rf_setAttrib(lstF, R_ClassSymbol, cls);
  Rf_setAttrib(lstF, R_RowNamesSymbol, IntegerVector::create(NA_INTEGER,-idxOutput.size()+rmAmt));
  if (doWarnNeg){
    if (!warnedNeg){
      Rf_warningcall(R_NilValue, "%s", _("\nwith negative times, compartments initialize at first negative observed time\nwith positive times, compartments initialize at time zero\nuse 'rxSetIni0(FALSE)' to initialize at first observed time\nthis warning is displayed once per session"));
      warnedNeg=true;
    }
  }
#ifdef rxSolveT
  REprintf("  Time15: %f\n", ((double)(clock() - _lastT0))/CLOCKS_PER_SEC);
  _lastT0 = clock();
#endif
  if (wKeep != "")
    Rf_warningcall(R_NilValue, "%s", wKeep.c_str());
  return lstF;
}


//[[Rcpp::export]]
List rxEtTransAsDataFrame_(List inData1) {
  List inData = clone(inData1);
  CharacterVector cls = Rf_getAttrib(inData, R_ClassSymbol);
  List e = cls.attr(".rxode2.lst");
  double maxShift = as<double>(e[RxTrans_maxShift]);
  if (maxShift > 0) {
  IntegerVector id = as<IntegerVector>(inData[0]);
  NumericVector time = as<NumericVector>(inData[1]);
  IntegerVector evid = as<IntegerVector>(inData[2]);
  int lastId = NA_INTEGER;
  double curShift = 0.0;
  for (int j = 0; j < (int)evid.size(); ++j) {
    if (lastId != id[j]) {
      lastId = id[j];
      curShift = 0.0;
      //lastTime = time[j];
    }
    if (evid[j] == 3) {
      curShift -= maxShift;
    }
    time[j] += curShift;
    //lastTime = time[j];
    }
  }
  // The records etTrans() added (for a model with lag() of a covariate or of
  // time) and the doses it split, so that translating this table again does not
  // take the first for data and does not split the others again
  SEXP addedRows = Rf_getAttrib(inData, Rf_install("rxAddedRows"));
  SEXP splitRows = Rf_getAttrib(inData, Rf_install("rxSplitRows"));
  if (TYPEOF(addedRows) == INTSXP || TYPEOF(splitRows) == INTSXP) {
    IntegerVector added = etTransAddedColumn(inData, addedRows, splitRows);
    int n = inData.size();
    List out(n + 1);
    CharacterVector nmIn = inData.names(), nmOut(n + 1);
    for (int k = n; k--;) {
      out[k] = inData[k];
      nmOut[k] = nmIn[k];
    }
    out[n] = added;
    nmOut[n] = ".rxAdded";
    Rf_copyMostAttrib(inData, out); // row.names too
    out.names() = nmOut;
    Rf_setAttrib(out, Rf_install("rxNotData"), R_NilValue);
    Rf_setAttrib(out, Rf_install("rxAddedRows"), R_NilValue);
    Rf_setAttrib(out, Rf_install("rxSplitRows"), R_NilValue);
    inData = out;
  }
  cls = CharacterVector::create("data.frame");
  Rf_setAttrib(inData, R_ClassSymbol, cls);
  return inData;
}
