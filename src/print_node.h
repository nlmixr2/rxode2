#ifndef __PRINT_NODE_H__
#define __PRINT_NODE_H__
#pragma once
#include <sys/stat.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <stdint.h>   /* dj: import intptr_t */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rmath.h>
#include <unistd.h>
#include <errno.h>
#define _(String) (String)
#include "../inst/include/rxode2parse.h"
#include "rxSbufFormat.h"
#include "tran.h"

#include "threadSafeConstants.h"

int rxstrcmpi(const char * str1, const char * str2);

static inline int nodeMixnum(char *value) {
  if (!rxstrcmpi("mixnum", value)) {
    aAppendN("_solveData->mixnum", 18);
    sAppendN(&sbt, "mixnum", 6);
    return 1;
  }
  return 0;
}

static inline int nodeMixest(char *value) {
  if (!rxstrcmpi("mixest",value)){
    aAppendN("_solveData->subjects[_cSub].mixest", 34);
    sAppendN(&sbt, "mixest", 6);
    return 1;
  }
  return 0;
}

// rx_mixsel_<k>_<n>_ is the per-component selector an expanded mix() leaves
// behind; it reads as (mixest == k) and, unlike a bare mixest == k, keeps the
// component count visible to the parser (tb.mixSel).
static inline int nodeMixSel(char *value) {
  int n = 0;
  int k = mixSelNum(value, &n);
  if (k == 0) return 0;
  // both the selector form and a literal mix() must agree on the count; the
  // combined value genModelVars() reports takes mix() first, so a silent
  // disagreement would report the wrong number of components
  if ((tb.mixSel != 0 && tb.mixSel != n) ||
      (tb.hasMix != 0 && tb.hasMix != n)) {
    updateSyntaxCol();
    trans_syntax_error_report_fn((char*)_("a mixture model cannot change its number of components"));
    return 1;
  }
  tb.mixSel = n;
  sAppend(&sb,   "(_solveData->subjects[_cSub].mixest == %d)", k);
  sAppend(&sbDt, "(_solveData->subjects[_cSub].mixest == %d)", k);
  sAppend(&sbt,  "rx_mixsel_%d_%d_", k, n);
  return 1;
}

static inline int nodeMixunif(char *value) {
  if (!rxstrcmpi("mixunif",value)){
    aAppendN("_solveData->subjects[_cSub].mixunif", 35);
    sAppendN(&sbt, "mixunif", 7);
    return 1;
  }
  return 0;
}

static inline int nodeTime(char *value) {
  if (!rxstrcmpi("time",value)){
    aAppendN("t", 1);
    sAppendN(&sbt, "t", 1);
    return 1;
  }
  return 0;
}

static inline int nodeCmt(char *value) {
  if (!strcmp("CMT",value)){
    aAppendN("_CMT", 4);
    sAppendN(&sbt, "CMT", 3);
    return 1;
  }
  return 0;
}

static inline int nodeAmt(char *value) {
  if (!rxstrcmpi("AMT",value)){
    aAppendN("amt", 3);
    sAppendN(&sbt, "amt", 3);
    return 1;
  }
  return 0;
}

static inline int nodeTlast(char *value) {
  if (!rxstrcmpi("tlast",value)){
    aAppendN("_solveData->subjects[_cSub].tlast", 33);
    sAppendN(&sbt, "tlast", 5);
    return 1;
  }
  return 0;
}

static inline int nodePtr(char *value) {
  if (!strcmp("rx__PTR__",value)){
    aAppendN("_solveData, _cSub", 17);
    sAppendN(&sbt, "rx__PTR__", 9);
    return 1;
  }
  return 0;
}

// rx__tls_<n>__: dose-time sensitivity slot n
static inline int nodeTlS(char *value) {
  int n = rxIsTlSlot(value);
  if (n == 0) return 0;
  sAppend(&sb, "_rxTlS(%.*s)", n, value + 8);
  sAppend(&sbDt, "_rxTlS(%.*s)", n, value + 8);
  sAppend(&sbt, "%s", value);
  return 1;
}

// rx__isObs__: 1 on an observation record (internal evid 0), else 0
static inline int nodeIsObs(char *value) {
  if (!strcmp("rx__isObs__",value)){
    aAppendN("_rxIsObs", 8);
    sAppendN(&sbt, "rx__isObs__", 11);
    return 1;
  }
  return 0;
}

static inline int nodeNaN(char *value){
  if (!strcmp("NaN",value)){
    aAppendN("NAN", 3);
    sAppendN(&sbt,"NaN", 3);
    return 1;
  }
  return 0;
}

static inline int nodeNA(char *value) {
  if (!strcmp("NA",value)){
    aAppendN("NA_REAL", 7);
    sAppendN(&sbt,"NA", 2);
    return 1;
  }
  return 0;
}

static inline int nodeInf(char *value) {
  if (!strcmp("Inf",value)){
    // Any preceding '-' stays in the C code, so '1 - Inf' is not '1R_NegInf'
    aAppendN("R_PosInf", 8);
    sAppendN(&sbt,"Inf", 3);
    return 1;
  }
  return 0;
}

// gamma() is the Gamma function; C's gamma() is log-gamma in glibc
static inline int nodeFunGamma(char *value) {
  if (!strcmp("gamma",value)){
    aAppendN("gammafn", 7);
    sAppendN(&sbt, "gamma", 5);
    return 1;
  }
  return 0;
}

static inline int nodeFunLfactorial(char *value) {
  if (!strcmp("lfactorial",value)){
    aAppendN("lgamma1p", 8);
    sAppendN(&sbt, "lgamma1p", 8);
    return 1;
  }
  return 0;
}

static inline int nodeFunLog(char *value) {
  if (!strcmp("log",value)){
    aAppendN("_safe_log", 9);
    sAppendN(&sbt, "log", 3);
    return 1;
  }
  return 0;
}

static inline int nodeFunAbs(char *value) {
  if (!strcmp("abs",value)){
    aAppendN("fabs", 4);
    sAppendN(&sbt,"abs", 3);
    return 1;
  }
  return 0;
}

static inline int nodeFunLinCmt(char *value) {
  if (!strcmp("linCmt",value)) {
    if (tb.linCmt == 0){
      aAppendN("linCmt", 6);
      aProp(-100);
      sAppendN(&sbt,"linCmt", 6);
      tb.linCmt=1;
    } else {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("only one 'linCmt()' per model"));
    }
    return 1;
  }
  return 0;
}

static inline int nodeFunLinCmtA(char *value) {
  if (!strcmp("linCmtA",value)){
    aAppendN("linCmtA", 7);
    sAppendN(&sbt,"linCmtA", 7);
    tb.linCmt=2;
    return 1;
  }
  return 0;
}

static inline int nodeFunLinCmtB(char *value) {
  if (!strcmp("linCmtB",value)){
    aAppendN("linCmtB", 7);
    sAppendN(&sbt,"linCmtB", 7);
    tb.linCmt=2;

    // Mark the model as linCmtB-bearing.  The solve-time thread decision
    // (rxData.cpp) threads the forward-mode AD Jacobian path and keeps the
    // reverse-mode AD (stan shared arena) and finite-difference paths serial.
    if (tb.thread == threadSafe) {
      tb.thread = notThreadLinCmtB;
    }
    return 1;
  }
  return 0;
}

void wprint_node(int depth, char *name, char *value, void *client_data);
#endif //
