#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "genModelVars.h"

SEXP _rxode2parse_getUdf(void);
extern void calcLinCmt(void);
// trans["jac"]: who gives the Jacobian, and which part of it
static const char *rxJacKind(void) {
  // rows of sensitivity states without the mark .rxJacStateModel() writes are the user's own: the whole Jacobian
  int mark = 0;
  if (jac_sensRow) {
    for (int i = 0; i < NV && !mark; i++) mark = !strcmp(tb.ss.line[i], "rx__jacBlock__");
  }
  if (rxJacPlainGiven() && (!jac_sensRow || mark)) {
    // the columns of the plain states of a sensitivity model's, without or with the sensitivity states' rows
    return jac_sensRow ? "coupled" : "plain";
  }
  return rxJacGiven() ? "fulluser" : "fullint"; // Full User Matrix, Full Internal Matrix
}

SEXP generateModelVars(void) {
  calcLinCmt();
  assertNoLinCmtDepotCentral();
  calcNparamsNlhsNslhs();
  calcNextra();

  rxProtectGuard;
  SEXP lst   = rxP(Rf_allocVector(VECSXP, 38));
  SEXP names = rxP(Rf_allocVector(STRSXP, 38));

  SEXP sNeedSort = rxP(Rf_allocVector(INTSXP,1));
  int *iNeedSort  = INTEGER(sNeedSort);
  iNeedSort[0] = needSort;

  SEXP sLinCmt =rxP(calcSLinCmt());

  SEXP sMtime = rxP(Rf_allocVector(INTSXP,1));
  int *iMtime  = INTEGER(sMtime);
  iMtime[0] = (int)nmtime;

  SEXP tran  = rxP(Rf_allocVector(STRSXP, 22));
  SEXP trann = rxP(Rf_allocVector(STRSXP, 22));

  // These are the normal states
  SEXP state      = rxP(Rf_allocVector(STRSXP,tb.statei-tb.nExtra));
  SEXP stateProp  = rxP(Rf_allocVector(INTSXP,tb.statei-tb.nExtra));

  SEXP stateRmS   = rxP(Rf_allocVector(INTSXP,tb.statei-tb.nExtra));
  int *stateRm    = INTEGER(stateRmS);

  SEXP extraState = rxP(Rf_allocVector(STRSXP,tb.nExtra));

  SEXP sens       = rxP(Rf_allocVector(STRSXP,tb.sensi));
  SEXP sensProp   = rxP(Rf_allocVector(INTSXP,tb.sensi));

  SEXP normState  = rxP(Rf_allocVector(STRSXP,tb.statei-tb.sensi-tb.nExtra));
  SEXP normProp   = rxP(Rf_allocVector(INTSXP,tb.statei-tb.sensi-tb.nExtra));

  SEXP ordS = rxP(Rf_allocVector(INTSXP, tb.de.n));
  SEXP ordF = rxP(sortStateVectors(ordS));
  if (Rf_isNull(ordF)) {
    rxUPAll();
    trans_syntax_error_report_fn0(_gbuf.s);
    return R_NilValue;
  }
  populateStateVectors(state, sens, normState, stateRm, extraState, stateProp, sensProp, normProp, INTEGER(ordF));
  SEXP dfdy = rxP(Rf_allocVector(STRSXP,tb.ndfdy));
  populateDfdy(dfdy);

  SEXP params = rxP(Rf_allocVector(STRSXP, tb.pi));
  SEXP lhsIn  = rxP(Rf_allocVector(STRSXP, tb.li));
  SEXP lhs    = rxP(Rf_allocVector(STRSXP, tb.li));
  SEXP lhsStrIn = rxP(Rf_allocVector(LGLSXP, tb.li));
  SEXP lhsStr = rxP(Rf_allocVector(LGLSXP, tb.li));
  SEXP lhsOrd = rxP(Rf_allocVector(INTSXP, tb.li));
  SEXP slhs   = rxP(Rf_allocVector(STRSXP, tb.sli));
  SEXP interp = rxP(Rf_allocVector(INTSXP, tb.pi));

  SEXP version = rxP(calcVersionInfo());
  SEXP ini = rxP(calcIniVals());

  SEXP model  = rxP(Rf_allocVector(STRSXP,2));
  SEXP modeln = rxP(Rf_allocVector(STRSXP,2));

  populateParamsLhsSlhs(params, lhsIn, slhs, INTEGER(interp), lhsStrIn,
                        INTEGER(lhsOrd));

  SEXP lhsOrdFS = rxP(orderForderS1(lhsOrd));
  int *lhsOrdF = INTEGER(lhsOrdFS);
  int *lhsStrInI = INTEGER(lhsStrIn);
  int *lhsStrI = INTEGER(lhsStr);
  for (int i = 0; i < Rf_length(lhsOrdFS); ++i) {
    // change from 1 indexed to 0 indexed (will be saved 0 indexed)
    lhsOrdF[i] = lhsOrdF[i]-1;
    SET_STRING_ELT(lhs, i, STRING_ELT(lhsIn, lhsOrdF[i]));
    lhsStrI[i] = lhsStrInI[lhsOrdF[i]];
  }
  INTEGER(sLinCmt)[5] = tb.hasCmt;
  tb.ini_i = Rf_length(ini);

  SET_STRING_ELT(names,0,Rf_mkChar("params"));
  SET_VECTOR_ELT(lst,  0,params);

  SET_STRING_ELT(names,1,Rf_mkChar("lhs"));
  SET_VECTOR_ELT(lst,  1,lhs);

  SET_STRING_ELT(names,2,Rf_mkChar("state"));
  SET_VECTOR_ELT(lst,  2,state);

  SET_STRING_ELT(names,3,Rf_mkChar("trans"));
  SET_VECTOR_ELT(lst,  3,tran);

  SET_STRING_ELT(names,4,Rf_mkChar("model"));
  SET_VECTOR_ELT(lst,  4,model);

  SET_STRING_ELT(names,5,Rf_mkChar("ini"));
  SET_VECTOR_ELT(lst,  5,ini);

  SET_STRING_ELT(names,6,Rf_mkChar("dfdy"));
  SET_VECTOR_ELT(lst,  6,dfdy);

  SET_STRING_ELT(names,7,Rf_mkChar("sens"));
  SET_VECTOR_ELT(lst,  7,sens);

  SET_STRING_ELT(names,8,Rf_mkChar("state.ignore"));
  SET_VECTOR_ELT(lst,  8,stateRmS);

  SET_STRING_ELT(names,9,Rf_mkChar("version"));
  SET_VECTOR_ELT(lst,  9,version);

  SET_STRING_ELT(names,10,Rf_mkChar("normal.state"));
  SET_VECTOR_ELT(lst,  10,normState);

  SET_STRING_ELT(names,11,Rf_mkChar("needSort"));
  SET_VECTOR_ELT(lst,  11,sNeedSort);

  SET_STRING_ELT(names,12,Rf_mkChar("nMtime"));
  SET_VECTOR_ELT(lst,  12,sMtime);

  SET_STRING_ELT(names, 13, Rf_mkChar("extraCmt"));
  SEXP sExtraCmt = rxP(Rf_allocVector(INTSXP,1));
  INTEGER(sExtraCmt)[0] = 0;
  SET_VECTOR_ELT(lst, 13, sExtraCmt);

  SET_STRING_ELT(names, 14, Rf_mkChar("stateExtra"));
  SET_VECTOR_ELT(lst,   14, extraState);

  SET_STRING_ELT(names, 15, Rf_mkChar("dvid"));
  SEXP sDvid = rxP(Rf_allocVector(INTSXP,tb.dvidn));
  for (int i = 0; i < tb.dvidn; i++) INTEGER(sDvid)[i]=tb.dvid[i];
  SET_VECTOR_ELT(lst,  15, sDvid);

  SET_STRING_ELT(names, 16, Rf_mkChar("indLin"));
  SEXP matLst;
  if (tb.isMexp) {
    matLst = rxP(Rf_allocVector(VECSXP, 4));
    SEXP matLstNames = rxP(Rf_allocVector(STRSXP, 4));
    SET_STRING_ELT(matLstNames, 0, Rf_mkChar("A"));
    SET_STRING_ELT(matLstNames, 1, Rf_mkChar("f"));
    SET_STRING_ELT(matLstNames, 2, Rf_mkChar("fullIndLin"));
    SET_STRING_ELT(matLstNames, 3, Rf_mkChar("wIndLin"));
    Rf_setAttrib(matLst, R_NamesSymbol, matLstNames);

    SET_VECTOR_ELT(matLst, 0, R_NilValue);
    if (tb.hasIndLinProp) {
      SET_VECTOR_ELT(matLst, 1, rxP(Rf_ScalarInteger(1)));
    } else {
      SET_VECTOR_ELT(matLst, 1, R_NilValue);
    }
    // A state whose indLin() forcing reads a state needs the inductive
    // fixed-point iteration (rxode2#1185); with none, keep the cheap
    // single-pass codes 1/2.
    SEXP wIndLin = rxP(calcWIndLin(state));
    SET_VECTOR_ELT(matLst, 2, rxP(Rf_ScalarLogical(Rf_length(wIndLin) > 0)));
    SET_VECTOR_ELT(matLst, 3, wIndLin);
  } else {
    matLst = rxP(Rf_allocVector(VECSXP, 0));
  }
  SET_VECTOR_ELT(lst,  16, matLst);

  SET_STRING_ELT(names, 17, Rf_mkChar("flags"));
  SET_VECTOR_ELT(lst,   17, sLinCmt);

  SET_STRING_ELT(names, 18, Rf_mkChar("slhs"));
  SET_VECTOR_ELT(lst,   18, slhs);

  SEXP alagVarSexp = rxP(Rf_allocVector(INTSXP, tb.alagn));
  SEXP splitBolusSexp = rxP(Rf_allocVector(INTSXP, tb.splitBolusN));
  SEXP splitInfusionSexp = rxP(Rf_allocVector(INTSXP, tb.splitInfusionN));
  SEXP splitInfusionBolusSexp = rxP(Rf_allocVector(INTSXP, tb.splitInfusionBolusN));
  SEXP splitBolusInfusionSexp = rxP(Rf_allocVector(INTSXP, tb.splitBolusInfusionN));
  SEXP transitDoseSexp = rxP(Rf_allocVector(INTSXP, tb.transitDoseN));
  SEXP infusionIntoSexp = rxP(Rf_allocVector(INTSXP, 2 * tb.infIntoAllN));
  SEXP strCmpParams = rxP(Rf_allocVector(VECSXP, tb.strCmp.n));
  SEXP strCmpParamsN = rxP(Rf_allocVector(STRSXP, tb.strCmp.n));
  SEXP factorCls = rxP(Rf_allocVector(STRSXP, 1));
  int *alagVar = INTEGER(alagVarSexp);
  int *splitBolus = INTEGER(splitBolusSexp);
  int *splitInfusion = INTEGER(splitInfusionSexp);
  int *splitInfusionBolus = INTEGER(splitInfusionBolusSexp);
  int *splitBolusInfusion = INTEGER(splitBolusInfusionSexp);
  int *transitDose = INTEGER(transitDoseSexp);
  // Directives store the parse index (tb.id + 1); map it to the compartment
  // number, states then extra states as populateStateVectors() numbers them
  // (rxode2#1452).
  int *ordFP = INTEGER(ordF);
  SEXP ordFInv = rxP(Rf_allocVector(INTSXP, tb.de.n));
  int *ordFI = INTEGER(ordFInv);
  int nCmtI = 0;
  for (int pass = 1; pass >= 0; --pass) {
    for (int i = 0; i < tb.de.n; ++i) {
      if ((tb.idu[ordFP[i]-1] == 1) == pass) ordFI[ordFP[i]-1] = ++nCmtI;
    }
  }
  SET_STRING_ELT(factorCls, 0, Rf_mkChar("factor"));

  for (int i = 0; i < tb.splitBolusN; ++i) {
    splitBolus[i] = ordFI[tb.splitBolus[i]-1];
  }

  for (int i = 0; i < tb.splitInfusionN; ++i) {
    splitInfusion[i] = ordFI[tb.splitInfusion[i]-1];
  }

  for (int i = 0; i < tb.splitInfusionBolusN; ++i) {
    splitInfusionBolus[i] = ordFI[tb.splitInfusionBolus[i]-1];
  }

  for (int i = 0; i < tb.splitBolusInfusionN; ++i) {
    splitBolusInfusion[i] = ordFI[tb.splitBolusInfusion[i]-1];
  }
  for (int i = 0; i < tb.transitDoseN; ++i) {
    transitDose[i] = ordFI[tb.transitDose[i]-1];
  }
  // infusionInto(): source then target compartment of each directive, then of
  // each sensitivity state pair (see assertInfusionInto())
  int *infusionInto = INTEGER(infusionIntoSexp);
  for (int i = 0; i < 2 * tb.infIntoAllN; ++i) {
    infusionInto[i] = ordFI[tb.infIntoAll[i]];
  }

  for (int i = 0; i < tb.strCmp.n; ++i) {
    SEXP cur = rxP(Rf_allocVector(INTSXP, tb.strCmpN[i]));
    SEXP curLvl = rxP(Rf_allocVector(STRSXP, tb.strCmpN[i]));
    int *curI = INTEGER(cur);
    int k = 0;
    for (int j = 0; j < tb.strCmpVal.n; ++j) {
      if (tb.strCmpValI[j] == i) {
        curI[k] = k + 1;
        SET_STRING_ELT(curLvl, k, Rf_mkChar(tb.strCmpVal.line[j]));
        k++;
      }
    }
    Rf_classgets(cur, factorCls);
    Rf_setAttrib(cur, R_LevelsSymbol, curLvl);
    SET_VECTOR_ELT(strCmpParams, i, cur);
    SET_STRING_ELT(strCmpParamsN, i, Rf_mkChar(tb.strCmp.line[i]));
  }
  Rf_setAttrib(strCmpParams, R_NamesSymbol, strCmpParamsN);

  for (int i = 0; i < tb.alagn; ++i) {
    alagVar[i] = ordFI[tb.alag[i]-1];
  }
  SET_STRING_ELT(names, 19, Rf_mkChar("alag"));
  SET_VECTOR_ELT(lst,   19, alagVarSexp);

   sPrint(&_bufw,"%.*s", (int)strlen(model_prefix)-1, model_prefix);

  SET_STRING_ELT(trann,0,Rf_mkChar("lib.name"));
  SET_STRING_ELT(tran,0,Rf_mkChar(_bufw.s));

  SET_STRING_ELT(trann,1,Rf_mkChar("jac"));
  SET_STRING_ELT(tran,1,Rf_mkChar(rxJacKind()));

  SET_STRING_ELT(trann,2,Rf_mkChar("prefix"));
  SET_STRING_ELT(tran,2,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sdydt",model_prefix);
  SET_STRING_ELT(trann,3,Rf_mkChar("dydt"));
  SET_STRING_ELT(tran,3,Rf_mkChar(_bufw.s)) ;

  sPrint(&_bufw,"%scalc_jac",model_prefix);
  SET_STRING_ELT(trann,4,Rf_mkChar("calc_jac"));
  SET_STRING_ELT(tran, 4,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%scalc_lhs",model_prefix);
  SET_STRING_ELT(trann,5,Rf_mkChar("calc_lhs"));
  SET_STRING_ELT(tran, 5,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%smodel_vars",model_prefix);
  SET_STRING_ELT(trann,6,Rf_mkChar("model_vars"));
  SET_STRING_ELT(tran, 6,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%stheta",model_prefix);
  SET_STRING_ELT(trann,7,Rf_mkChar("theta"));
  SET_STRING_ELT(tran, 7,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sinis",model_prefix);
  SET_STRING_ELT(trann,8,Rf_mkChar("inis"));
  SET_STRING_ELT(tran, 8,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sdydt_lsoda",model_prefix);
  SET_STRING_ELT(trann,9,Rf_mkChar("dydt_lsoda"));
  SET_STRING_ELT(tran, 9,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%scalc_jac_lsoda",model_prefix);
  SET_STRING_ELT(trann,10,Rf_mkChar("calc_jac_lsoda"));
  SET_STRING_ELT(tran, 10,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sode_solver_solvedata",model_prefix);
  SET_STRING_ELT(trann,11,Rf_mkChar("ode_solver_solvedata"));
  SET_STRING_ELT(tran, 11,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sode_solver_get_solvedata",model_prefix);
  SET_STRING_ELT(trann,12,Rf_mkChar("ode_solver_get_solvedata"));
  SET_STRING_ELT(tran, 12,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sdydt_liblsoda",model_prefix);
  SET_STRING_ELT(trann,13,Rf_mkChar("dydt_liblsoda"));
  SET_STRING_ELT(tran, 13,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sF",model_prefix);
  SET_STRING_ELT(trann,14,Rf_mkChar("F"));
  SET_STRING_ELT(tran, 14,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sLag",model_prefix);
  SET_STRING_ELT(trann,15,Rf_mkChar("Lag"));
  SET_STRING_ELT(tran, 15,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sRate",model_prefix);
  SET_STRING_ELT(trann,16,Rf_mkChar("Rate"));
  SET_STRING_ELT(tran, 16,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sDur",model_prefix);
  SET_STRING_ELT(trann,17,Rf_mkChar("Dur"));
  SET_STRING_ELT(tran, 17,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%smtime",model_prefix);
  SET_STRING_ELT(trann,18,Rf_mkChar("mtime"));
  SET_STRING_ELT(tran, 18,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sassignFuns",model_prefix);
  SET_STRING_ELT(trann,19,Rf_mkChar("assignFuns"));
  SET_STRING_ELT(tran, 19,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sME",model_prefix);
  SET_STRING_ELT(trann,20,Rf_mkChar("ME"));
  SET_STRING_ELT(tran, 20,Rf_mkChar(_bufw.s));

  sPrint(&_bufw,"%sIndF",model_prefix);
  SET_STRING_ELT(trann,21,Rf_mkChar("IndF"));
  SET_STRING_ELT(tran, 21,Rf_mkChar(_bufw.s));

  // nlmixr2/rxode2#1279: collapse repeated param() statements into the single
  // merged declaration the parameter vector already reports.
  mergeNormParamStatements(params);

  SET_STRING_ELT(modeln,0,Rf_mkChar("normModel"));
  SET_STRING_ELT(model,0,Rf_mkChar(sbNrm.s));

  SET_STRING_ELT(modeln,1,Rf_mkChar("indLin"));
  SET_STRING_ELT(model,1,Rf_mkChar(me_code));

  SET_STRING_ELT(names, 20, Rf_mkChar("udf"));
  SEXP udf = rxP(_rxode2parse_getUdf());
  SET_VECTOR_ELT(lst,   20, udf);

  Rf_setAttrib(interp, R_NamesSymbol, params);
  SEXP clsInterp = rxP(Rf_allocVector(STRSXP, 1));
  SET_STRING_ELT(clsInterp, 0, Rf_mkChar("factor"));
  Rf_classgets(interp, clsInterp);

  SEXP lvlInterp = rxP(Rf_allocVector(STRSXP, 7));
  SET_STRING_ELT(lvlInterp, 0, Rf_mkChar("default"));
  SET_STRING_ELT(lvlInterp, 1, Rf_mkChar("linear"));
  SET_STRING_ELT(lvlInterp, 2, Rf_mkChar("locf"));
  SET_STRING_ELT(lvlInterp, 3, Rf_mkChar("nocb"));
  SET_STRING_ELT(lvlInterp, 4, Rf_mkChar("midpoint"));
  SET_STRING_ELT(lvlInterp, 5, Rf_mkChar("spline"));
  SET_STRING_ELT(lvlInterp, 6, Rf_mkChar("pchip"));
  Rf_setAttrib(interp, R_LevelsSymbol, lvlInterp);

  SET_VECTOR_ELT(lst, 21, interp);
  SET_STRING_ELT(names, 21, Rf_mkChar("interp"));

  SEXP strAssign = rxP(Rf_allocVector(VECSXP, tb.str.n));
  SEXP strAssignN = rxP(Rf_allocVector(STRSXP, tb.str.n));
  for (int i = 0; i < tb.str.n; i++) {
    SEXP cur = rxP(Rf_allocVector(STRSXP, tb.sin[i]));
    int k = 0;
    for (int j = 0; j < tb.strVal.n; j++) {
      if (tb.strValI[j] == i) {
        SET_STRING_ELT(cur, k, Rf_mkChar(tb.strVal.line[j]));
        k++;
      }
    }
    SET_VECTOR_ELT(strAssign, i, cur);
    SET_STRING_ELT(strAssignN, i, Rf_mkChar(tb.str.line[i]));
  }
  Rf_setAttrib(strAssign, R_NamesSymbol, strAssignN);
  Rf_setAttrib(lhsStr, R_NamesSymbol, lhs);


  SET_VECTOR_ELT(lst, 22, strAssign);
  SET_STRING_ELT(names, 22, Rf_mkChar("strAssign"));

  SET_VECTOR_ELT(lst, 23, lhsStr);
  SET_STRING_ELT(names, 23, Rf_mkChar("lhsStr"));

  Rf_setAttrib(stateProp, R_NamesSymbol, state);
  SET_VECTOR_ELT(lst, 24, stateProp);
  SET_STRING_ELT(names, 24, Rf_mkChar("stateProp"));

  Rf_setAttrib(sensProp, R_NamesSymbol, sens);
  SET_VECTOR_ELT(lst, 25, sensProp);
  SET_STRING_ELT(names, 25, Rf_mkChar("sensProp"));

  Rf_setAttrib(normProp, R_NamesSymbol, normState);
  SET_VECTOR_ELT(lst, 26, normProp);
  SET_STRING_ELT(names, 26, Rf_mkChar("normProp"));

  Rf_setAttrib(ordF, R_NamesSymbol, state);
  SET_VECTOR_ELT(lst, 27, ordF);
  SET_STRING_ELT(names, 27, Rf_mkChar("stateOrd"));

  Rf_setAttrib(lhsOrdFS, R_NamesSymbol, lhs);

  SET_VECTOR_ELT(lst, 28, lhsOrdFS);
  SET_STRING_ELT(names, 28, Rf_mkChar("lhsOrd"));

  SET_STRING_ELT(names, 29, Rf_mkChar("splitBolus"));
  SET_VECTOR_ELT(lst,   29, splitBolusSexp);

  SET_STRING_ELT(names, 30, Rf_mkChar("strCmpParams"));
  SET_VECTOR_ELT(lst,   30, strCmpParams);

  /* md5 (31) is filled in on the R side (rxode2.R/tran.R); the named NULL
     placeholder keeps its index stable. */
  SET_STRING_ELT(names, 31, Rf_mkChar("md5"));
  SET_VECTOR_ELT(lst,   31, R_NilValue);

  SET_STRING_ELT(names, 32, Rf_mkChar("splitInfusion"));
  SET_VECTOR_ELT(lst,   32, splitInfusionSexp);

  SET_STRING_ELT(names, 33, Rf_mkChar("splitInfusionBolus"));
  SET_VECTOR_ELT(lst,   33, splitInfusionBolusSexp);

  SET_STRING_ELT(names, 34, Rf_mkChar("splitBolusInfusion"));
  SET_VECTOR_ELT(lst,   34, splitBolusInfusionSexp);

  SET_STRING_ELT(names, 35, Rf_mkChar("transitDose"));
  SET_VECTOR_ELT(lst,   35, transitDoseSexp);

  SET_STRING_ELT(names, 36, Rf_mkChar("readFirst"));
  SET_VECTOR_ELT(lst,   36, calcReadFirst());

  SET_STRING_ELT(names, 37, Rf_mkChar("infusionInto"));
  SET_VECTOR_ELT(lst,   37, infusionIntoSexp);


  Rf_setAttrib(tran,  R_NamesSymbol, trann);
  Rf_setAttrib(lst,   R_NamesSymbol, names);
  Rf_setAttrib(model, R_NamesSymbol, modeln);
  SEXP cls = rxP(Rf_allocVector(STRSXP, 1));
  SET_STRING_ELT(cls, 0, Rf_mkChar("rxModelVars"));
  Rf_classgets(lst, cls);

  rxUPAll();
  return lst;
}
