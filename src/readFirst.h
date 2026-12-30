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

#define rfRead 1  // read where not every path has assigned it
#define rfConst 2 // a constant is assigned to it inside if/else/while

typedef struct {
  int *span;  // per line: the block it opens, -1 for none
  char *flag; // per symbol: rfRead, rfConst
} rfWorkT;

// Is the name that ends the text [s, p) the function of a history read of
// `name`: lag_<name>1( or lag0_<name>(, but not diff(), which reads the value too
static inline int rfIsHistCall(const char *s, const char *p, const char *name) {
  static const char *f[] = {"lag_", "lag0_", "lead_", "lead0_", "first_", "last_", NULL};
  if (p == s || *(--p) != '(') return 0;
  const char *e = p;
  while (p > s && (isalnum((unsigned char)p[-1]) || p[-1] == '_')) p--;
  int ln = (int)strlen(name);
  for (int k = 0; f[k] != NULL; ++k) {
    int lf = (int)strlen(f[k]);
    int rest = (int)(e - p) - lf - ln;
    if (rest >= 0 && rest <= 1 && !strncmp(p, f[k], lf) && !strncmp(p + lf, name, ln)) return 1;
  }
  return 0;
}

// Does line i read symbol k only through lag(), lead(), first() or last()?
static inline int rfOnlyHist(int i, int k) {
  if (tb.lag[k] == 0) return 0;
  sbuf nm;
  sNull(&nm);
  sIni(&nm);
  doDot(&nm, tb.ss.line[k]);
  const char *s = sbPm.line[i], *p = s;
  int ln = (int)strlen(nm.s), hist = 0, other = 0;
  while ((p = strstr(p, nm.s)) != NULL) {
    int in = (p > s && (isalnum((unsigned char)p[-1]) || p[-1] == '_')) ||
      isalnum((unsigned char)p[ln]) || p[ln] == '_';
    if (!in) {
      if (rfIsHistCall(s, p, nm.s)) hist++;
      else if (p != s || scLineLhs(i) != k) other++;
    }
    p += ln;
  }
  sFree(&nm);
  return hist > 0 && other == 0;
}

static inline void rfLine(rfWorkT *w, int i, char *def, int inBlock) {
  for (int r = tb.lnR0[i]; r < tb.lnR0[i] + tb.lnRn[i]; ++r) {
    int k = tb.lnRef[r];
    if (!def[k] && !(w->flag[k] & rfRead) && !rfOnlyHist(i, k)) w->flag[k] |= rfRead;
  }
  int ini = sbPm.lType[i] == TINI && sbPm.lProp[i] >= 0;
  int lhs = ini || sbPm.lType[i] == TMTIME ? sbPm.lProp[i] : scLineLhs(i);
  if (lhs < 0) return;
  def[lhs] = 1;
  if (ini && inBlock) w->flag[lhs] |= rfConst;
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
  if (!(flag & rfRead)) return 0;
  if (lh == notLHS) return tb.ini[k] == 1 && tb.ini0[k] == 0 && (flag & rfConst);
  if (lh == isLHSparam) return tb.ini[k] == 1;
  return scIsLhsKind(lh) || lh == isLhsStateExtra;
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
  rfLines(&w, 0, nl - 1, w.flag + NV, 0);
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
