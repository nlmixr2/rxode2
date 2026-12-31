// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
// Parse-time tags for the model lines (#1726): for each sbPm line, whether it
// reads time or anything impure and which symbols it reads, plus the
// if/while/ifelse blocks as line spans.  subjConst.h classifies the lines from
// these into the subject-level ones that can be computed once per subject.
#ifndef __PARSESUBJCONST_H__
#define __PARSESUBJCONST_H__

#include "../inst/include/rxMemAlloc.h"

// growth step of the tag arrays (MXSYM in tran.c)
#define SC_GROW 50000

// Make room for the tags of sbPm line `n`.
static inline void scLineEnsure(int n) {
  if (n < tb.lnAlloc) return;
  int old = tb.lnAlloc;
  while (n >= tb.lnAlloc) tb.lnAlloc += SC_GROW;
  tb.lnTime = rxMemTag(fixed, R_Realloc(tb.lnTime, tb.lnAlloc, int));
  tb.lnR0   = rxMemTag(fixed, R_Realloc(tb.lnR0,   tb.lnAlloc, int));
  tb.lnRn   = rxMemTag(fixed, R_Realloc(tb.lnRn,   tb.lnAlloc, int));
  tb.lnLhs  = rxMemTag(fixed, R_Realloc(tb.lnLhs,  tb.lnAlloc, int));
  for (int i = old; i < tb.lnAlloc; ++i) {
    tb.lnTime[i] = 0;
    tb.lnR0[i] = 0;
    tb.lnRn[i] = 0;
    tb.lnLhs[i] = -1;
  }
}

// The line being parsed assigns symbol `ix`.
static inline void scMarkLhs(int ix) {
  scLineEnsure(sbPm.n);
  tb.lnLhs[sbPm.n] = ix;
}

// The line being parsed (the next one added to sbPm) depends on time, the
// solver state or something impure, so it is never subject-level.
static inline void scMarkTime(void) {
  scLineEnsure(sbPm.n);
  tb.lnTime[sbPm.n] = 1;
}

// Is the parser past the left-hand side of the line, whose type is `ty`?  d/dt(),
// f(), indLin(), ... print their own left-hand side, so for them didEq stays 0.
static inline int scIsReading(int ty) {
  if (tb.inCond || tb.didEq == 1 || tb.curIndLin != 0) return 1;
  return ty == TDDT || ty == FBIO || ty == ALAG || ty == RATE || ty == DUR || ty == PAST;
}

// The line being parsed reads symbol `ix`: its right-hand side, or the
// condition of the block it opens.  The symbol it assigns is not a read.
static inline void scRecordRead(int ix) {
  if (ix < 0) return;
  int n = sbPm.n;
  if (!scIsReading(sbPm.lType[n])) return;
  scLineEnsure(n);
  if (tb.lnRn[n] == 0) {
    tb.lnR0[n] = tb.lnRefN;
  } else {
    for (int i = tb.lnR0[n]; i < tb.lnRefN; ++i) {
      if (tb.lnRef[i] == ix) return;
    }
  }
  if (tb.lnRefN + 1 > tb.lnRefAlloc) {
    tb.lnRefAlloc += SC_GROW;
    tb.lnRef = rxMemTag(fixed, R_Realloc(tb.lnRef, tb.lnRefAlloc, int));
  }
  tb.lnRef[tb.lnRefN++] = ix;
  tb.lnRn[n]++;
}

// The line being parsed reads the symbol named `s` (registered by a handler
// that skips the identifier, eg THETA[n] or a string comparison).
static inline void scRecordName(const char *s) {
  for (int k = 0; k < NV; ++k) {
    if (!strcmp(tb.ss.line[k], s)) {
      scRecordRead(k);
      return;
    }
  }
}

// A block opens: its condition is the line being parsed.
static inline void scBlockOpen(int isWhile) {
  if (tb.spN + 1 > tb.spAlloc) {
    tb.spAlloc += SC_GROW;
    tb.spC     = rxMemTag(fixed, R_Realloc(tb.spC,     tb.spAlloc, int));
    tb.spElse  = rxMemTag(fixed, R_Realloc(tb.spElse,  tb.spAlloc, int));
    tb.spE     = rxMemTag(fixed, R_Realloc(tb.spE,     tb.spAlloc, int));
    tb.spW     = rxMemTag(fixed, R_Realloc(tb.spW,     tb.spAlloc, int));
    tb.spStack = rxMemTag(fixed, R_Realloc(tb.spStack, tb.spAlloc, int));
  }
  tb.spC[tb.spN] = sbPm.n;
  tb.spElse[tb.spN] = -1;
  tb.spE[tb.spN] = -1;
  tb.spW[tb.spN] = isWhile;
  tb.spStack[tb.spStackN++] = tb.spN++;
  tb.inCond = 1;
  if (isWhile) scMarkTime();
}

// The innermost open block reaches its `else` (the line being parsed).
static inline void scBlockElse(void) {
  if (tb.spStackN > 0) tb.spElse[tb.spStack[tb.spStackN - 1]] = sbPm.n;
}

// The innermost open block closes on the line being parsed.
static inline void scBlockClose(void) {
  if (tb.spStackN > 0) tb.spE[tb.spStack[--tb.spStackN]] = sbPm.n;
}

// A user function (R or rxFun() C), or another package's C function, is pure
// -- its value depends on its arguments only, whose own tags carry any time or
// state dependence -- unless registered with rxImpureFun().
extern SEXP _rxScImpure;
static inline int scIsImpureFun(const char *v) {
  if (_rxScImpure == NULL) return 0;
  for (int i = Rf_length(_rxScImpure); i--;) {
    if (!strcmp(CHAR(STRING_ELT(_rxScImpure, i)), v)) return 1;
  }
  return 0;
}

// Functions whose value depends on the record, the dosing history or the
// solver state rather than on their arguments alone.
static inline int scIsTimeFun(const char *v) {
  static const char *f[] = {
    "tad", "tad0", "tafd", "tafd0", "tlast", "tlast0", "tfirst", "tfirst0",
    "dose", "dose0", "podo", "podo0", "dosenum", "lag", "lead", "diff",
    "first", "last", "lag0", "lead0", "diff0", "delay", "past", "transit",
    "linCmt", "linCmtA", "linCmtB", "rxord", "mix", "obs", "rxDelayD",
    "rxDelayD2", "rxDelayD3", "rxCovSlope", "rxTteSim", "rxTteH0", "tteTime", "tteCount",
    "crossTime", "crossValue", NULL
  };
  for (int i = 0; f[i] != NULL; ++i) {
    if (!strcmp(f[i], v)) return 1;
  }
  return 0;
}

#endif // __PARSESUBJCONST_H__
