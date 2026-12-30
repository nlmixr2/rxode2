// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
// Variables the model assigns but may read before that (#3212):
// `if (WT > 70) WT <- 70`, `if (cp > peak) peak <- cp`.  The text does not say
// whether such a name is an input or keeps the value of the previous record;
// it is the latter, so values supplied for it are not used.  modelVars$readFirst
// lists them for the solve, which warns when the data or the parameters have one.
#ifndef __READFIRST_H__
#define __READFIRST_H__

#include "../inst/include/rxMemAlloc.h"
#include "parseSubjConst.h"
#include "subjConst.h"

#define rfRead 1  // read where not every path has assigned it (or never assigned on some path)
#define rfConst 2 // a constant is assigned to it where that is no default: inside if/else/while, or between two reads
#define rfAfter 4 // a constant is assigned to it after a read
#define rfSet 8   // an expression is assigned to it

typedef struct {
  int *span;  // per line: the block it opens, -1 for none
  char *flag; // per symbol: rfRead, rfConst
} rfWorkT;

static inline void rfLine(rfWorkT *w, int i, char *def, int inBlock) {
  for (int r = tb.lnR0[i]; r < tb.lnR0[i] + tb.lnRn[i]; ++r) {
    int k = tb.lnRef[r];
    if (w->flag[k] & rfAfter) w->flag[k] |= rfConst;
    if (!def[k]) w->flag[k] |= rfRead;
  }
  int ini = sbPm.lType[i] == TINI && sbPm.lProp[i] >= 0;
  int lhs = ini || sbPm.lType[i] == TMTIME ? sbPm.lProp[i] : scLineLhs(i);
  if (lhs < 0) return;
  def[lhs] = 1;
  if (!ini) {
    w->flag[lhs] |= rfSet;
    return;
  }
  if (inBlock) w->flag[lhs] |= rfConst;
  else if (w->flag[lhs] & rfRead) w->flag[lhs] |= rfAfter;
}

// Lines [a, b]; def: the symbols every path so far has assigned
static void rfLines(rfWorkT *w, int a, int b, char *def, int inBlock) {
  for (int i = a; i <= b; ++i) {
    rfLine(w, i, def, inBlock);
    int s = w->span[i];
    if (s < 0) continue;
    int els = tb.spElse[s], end = tb.spE[s];
    char *d1 = rxMemTag(fixed, R_Calloc(2 * NV + 1, char)), *d2 = d1 + NV;
    memcpy(d1, def, NV);
    memcpy(d2, def, NV);
    rfLines(w, i + 1, (els < 0 ? end : els) - 1, d1, 1);
    if (els >= 0) rfLines(w, els + 1, end - 1, d2, 1);
    for (int k = 0; k < NV; ++k) def[k] = d1[k] && d2[k];
    R_Free(d1);
    i = end;
  }
}

// Is a value supplied for symbol k mixed up with what the model assigns to it?
// Not for an input assigned once (wt <- wt/70), which starts as the input, nor
// for a parameter with a default value (ka <- 1).
static inline int rfIsMixed(int k, int flag) {
  int lh = tb.lh[k];
  int isDefault = tb.ini[k] == 1 && tb.ini0[k] == 0;
  // (wt ~ wt/70 leaves wt a parameter)
  if (lh == notLHS) return (isDefault && (flag & rfConst)) || (flag & rfSet);
  if (lh == isLHSparam) return isDefault;
  return (flag & rfRead) && (scIsLhsKind(lh) || lh == isLhsStateExtra || lh == 29);
}

static inline SEXP calcReadFirst(void) {
  rxProtectGuard;
  int nl = sbPm.n, n = 0;
  scLineEnsure(nl);
  rfWorkT w;
  w.span = rxMemTag(fixed, R_Calloc(nl + 1, int));
  w.flag = rxMemTag(fixed, R_Calloc(2 * NV + 1, char));
  for (int i = 0; i <= nl; ++i) w.span[i] = -1;
  for (int s = 0; s < tb.spN; ++s) {
    if (tb.spC[s] < nl && tb.spE[s] > tb.spC[s]) w.span[tb.spC[s]] = s;
  }
  char *def = w.flag + NV;
  rfLines(&w, 0, nl - 1, def, 0);
  // the output reads every variable at the end
  for (int k = 0; k < NV; ++k) {
    if (!def[k]) w.flag[k] |= rfRead;
  }
  for (int k = 0; k < NV; ++k) n += rfIsMixed(k, w.flag[k]);
  SEXP ret = rxP(Rf_allocVector(STRSXP, n));
  n = 0;
  for (int k = 0; k < NV; ++k) {
    if (rfIsMixed(k, w.flag[k])) SET_STRING_ELT(ret, n++, Rf_mkChar(tb.ss.line[k]));
  }
  R_Free(w.span);
  R_Free(w.flag);
  rxUPAll();
  return ret;
}

#endif // __READFIRST_H__
