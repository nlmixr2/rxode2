// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
// Subject-level model lines (#1726).
//
// The model is split into units in source order: each top-level assignment
// line, and each top-level if/else (with everything nested in it).  A unit is a
// candidate when none of its lines reads time, a state or anything impure
// (parseSubjConst.h tags these while parsing), every lhs it reads already holds
// a candidate value, and -- for an if/else -- its condition qualifies and every
// symbol it assigns is assigned on every path, so no previous value leaks
// through.  Each candidate carries its leaf parameters, the parameters it
// reads directly or through earlier candidates; at solve time a candidate is
// subject-level unless one of them is a time-varying covariate.
#ifndef __SUBJCONST_H__
#define __SUBJCONST_H__

#include "../inst/include/rxMemAlloc.h"
#include "subjConstHoist.h"

typedef struct {
  int nLine;
  int *unit;     // per sbPm line: its unit
  int nUnit;
  int *uStart;   // first line of the unit
  int *uEnd;     // last line of the unit
  int *uCand;    // candidate for a subject-level value
  int *uOut0;    // first outSym entry
  int *uOutN;
  int *outSym;   // symbols the unit assigns (cached when it is a candidate)
  int *uLeaf0;   // first leafPar entry
  int *uLeafN;
  int *leafPar;  // parameter (_PP) indexes the unit's values depend on
  int *parIdx;   // per symbol: its _PP index, -1 when not a parameter
} scInfoT;

static scInfoT scInfo = {0, NULL, 0, NULL, NULL, NULL, NULL, NULL, NULL,
                         NULL, NULL, NULL, NULL};

static inline void scInfoFree(void) {
  scHoistFree();
  R_Free(scInfo.unit);
  R_Free(scInfo.uStart);
  R_Free(scInfo.uEnd);
  R_Free(scInfo.uCand);
  R_Free(scInfo.uOut0);
  R_Free(scInfo.uOutN);
  R_Free(scInfo.outSym);
  R_Free(scInfo.uLeaf0);
  R_Free(scInfo.uLeafN);
  R_Free(scInfo.leafPar);
  R_Free(scInfo.parIdx);
  scInfo.nLine = 0;
  scInfo.nUnit = 0;
}

static inline int scIsLhsKind(int lh) {
  return lh == isLHS || lh == isSuppressedLHS || lh == isLHSparam ||
    lh == isLHSstr || lh == isSuppressedLHSstr;
}

// A constant assignment to an lhs is a TINI line, emitted like an assignment.
static inline int scIsAssignLine(int i) {
  int ty = sbPm.lType[i];
  if (ty == TASSIGN) return 1;
  return ty == TINI && sbPm.lProp[i] >= 0 && scIsLhsKind(tb.lh[sbPm.lProp[i]]);
}

// The symbol a line assigns, recorded at parse time (also for a linCmt() or
// d/dt() right-hand side); lProp for a constant (TINI) assignment.
static inline int scLineLhs(int i) {
  if (i < tb.lnAlloc && tb.lnLhs[i] >= 0) return tb.lnLhs[i];
  if (scIsAssignLine(i) && sbPm.lProp[i] >= 0) return sbPm.lProp[i];
  return -1;
}

// A name in generated C that reads the record time, the subject or the solver
// state: a guard for any handler that emits such code without tagging the line.
static inline int scIsStateName(const char *s, int len) {
  static const char *names[] = {
    "t", "__t", "_t", "_tPK", "_cSub", "_ind", "_solveData", "_PL", "_PP",
    "_IR", "_ON", "CMT", "_CMT", "__zzStateVar__", "__DDtStateVar__", NULL
  };
  static const char *prefixes[] = {
    "__DDtStateVar_", "__PDStateVar_", "_rxDelay", "_rxTte", "_tad", "_tafd",
    "_tlast", "_tfirst", "_dose", "_podo", "_transit", "_obs", "_mix",
    "_getParCov", "linCmt", "_rxTlS", NULL
  };
  for (int k = 0; names[k] != NULL; ++k) {
    if ((int)strlen(names[k]) == len && !strncmp(names[k], s, len)) return 1;
  }
  for (int k = 0; prefixes[k] != NULL; ++k) {
    int pl = (int)strlen(prefixes[k]);
    if (len >= pl && !strncmp(prefixes[k], s, pl)) return 1;
  }
  return 0;
}

static inline int scTextReadsState(const char *s) {
  while (*s) {
    if (*s == '"') { // skip string literals
      s++;
      while (*s && *s != '"') s++;
      if (*s) s++;
      continue;
    }
    if (isalpha((unsigned char)*s) || *s == '_') {
      const char *e = s;
      while (isalnum((unsigned char)*e) || *e == '_') e++;
      if (scIsStateName(s, (int)(e - s))) return 1;
      s = e;
      continue;
    }
    if (isdigit((unsigned char)*s)) { // a number, eg 1e-5
      while (isalnum((unsigned char)*s) || *s == '.') s++;
      continue;
    }
    s++;
  }
  return 0;
}

static inline int scSpanAt(int line) {
  for (int s = 0; s < tb.spN; ++s) {
    if (tb.spC[s] == line) return s;
  }
  return -1;
}

// Mark in `def` the symbols assigned on every path through lines [a, b].
static void scDefBranch(int a, int b, char *def, char *tmp);

static inline void scDefSpan(int s, char *def, char *tmp) {
  if (tb.spElse[s] < 0) return; // without an else nothing is certain
  char *d1 = rxMemTag(fixed, R_Calloc(NV, char));
  char *d2 = rxMemTag(fixed, R_Calloc(NV, char));
  scDefBranch(tb.spC[s] + 1, tb.spElse[s] - 1, d1, tmp);
  scDefBranch(tb.spElse[s] + 1, tb.spE[s] - 1, d2, tmp);
  for (int k = 0; k < NV; ++k) {
    if (d1[k] && d2[k]) def[k] = 1;
  }
  R_Free(d1);
  R_Free(d2);
}

static void scDefBranch(int a, int b, char *def, char *tmp) {
  for (int i = a; i <= b; ++i) {
    int s = scSpanAt(i);
    if (s >= 0) {
      scDefSpan(s, def, tmp);
      i = tb.spE[s];
      continue;
    }
    if (scIsAssignLine(i) && sbPm.lProp[i] >= 0) def[sbPm.lProp[i]] = 1;
  }
}

// Whether line i is the condition, else or closing line of a block.
static inline int scIsBlockLine(int i) {
  for (int s = 0; s < tb.spN; ++s) {
    if (tb.spC[s] == i || tb.spElse[s] == i || tb.spE[s] == i) return 1;
  }
  return 0;
}

// Working state of scClassify().
typedef struct {
  int npar;
  int nb;              // bytes in one leaf bitset
  char *st;            // per symbol: 0 not assigned yet, 1 candidate, 2 time-varying
  unsigned char *leaf; // per symbol: its leaf parameters as a bitset
  unsigned char *cur;  // leaf parameters of the unit being scanned
  char *asg;           // symbols the unit assigns
  char *def;           // symbols the block assigns on every path
  int *last;           // per symbol: 1 + the last unit assigning it, 0 = none
  int hoist;           // keep the subject-level parts of the other lines
  scParT par;
  int outAlloc, outN, leafAlloc, leafN;
} scWorkT;

static inline void scAllocInfo(int n) {
  scInfo.nLine = n;
  scInfo.unit   = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uStart = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uEnd   = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uCand  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uOut0  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uOutN  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uLeaf0 = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uLeafN = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.outSym  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.leafPar = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.parIdx = rxMemTag(fixed, R_Calloc(NV + 1, int));
}

// _PP index of each symbol, in the order printPopulateParameters() loads them.
static inline int scParIdx(void) {
  int npar = 0;
  for (int k = 0; k < NV; ++k) {
    if (tb.lh[k] > 0 && tb.lh[k] != isLHSparam) {
      scInfo.parIdx[k] = -1;
    } else {
      scInfo.parIdx[k] = npar++;
    }
  }
  return npar;
}

static inline void scWorkIni(scWorkT *w, int n, int npar) {
  w->npar = npar;
  w->nb = npar / 8 + 1;
  w->st   = rxMemTag(fixed, R_Calloc(NV + 1, char));
  w->leaf = rxMemTag(fixed, R_Calloc((size_t)(NV + 1) * w->nb, unsigned char));
  w->cur  = rxMemTag(fixed, R_Calloc(w->nb, unsigned char));
  w->asg  = rxMemTag(fixed, R_Calloc(NV + 1, char));
  w->def  = rxMemTag(fixed, R_Calloc(NV + 1, char));
  w->last = rxMemTag(fixed, R_Calloc(NV + 1, int));
  w->hoist = 0;
  memset(&w->par, 0, sizeof(w->par));
  w->outAlloc = w->leafAlloc = n + 1;
  w->outN = w->leafN = 0;
}

static inline void scWorkFree(scWorkT *w) {
  R_Free(w->st);
  R_Free(w->leaf);
  R_Free(w->cur);
  R_Free(w->asg);
  R_Free(w->def);
  R_Free(w->last);
  R_Free(w->par.nd);
}

// Add what line l reads to the unit's leaf parameters; 0 when it reads a
// state, a symbol not held in _PP, or an lhs without a candidate value (one
// assigned in this unit could still hold an earlier record's value).
static inline int scLineReads(scWorkT *w, int l) {
  int ok = 1;
  for (int r = tb.lnR0[l]; r < tb.lnR0[l] + tb.lnRn[l]; ++r) {
    int v = tb.lnRef[r];
    if (scIsLhsKind(tb.lh[v])) {
      if (w->st[v] != 1 || w->asg[v]) {
        ok = 0;
        continue;
      }
      for (int k = 0; k < w->nb; ++k) w->cur[k] |= w->leaf[(size_t)v * w->nb + k];
    } else if (scInfo.parIdx[v] >= 0) {
      int p = scInfo.parIdx[v];
      w->cur[p / 8] |= (unsigned char)(1u << (p % 8));
    } else {
      ok = 0;
    }
  }
  return ok;
}

// Whether line l itself can be part of a candidate unit; records what it assigns.
static inline int scLineOk(scWorkT *w, int l) {
  int ok = !tb.lnTime[l] && !scTextReadsState(sbPm.line[l]) &&
    !scTextReadsState(sbPmDt.line[l]);
  if (sbPm.lType[l] == TLOGIC) {
    if (!scIsBlockLine(l)) ok = 0; // break, simeta(), ...
  } else if (!scIsAssignLine(l)) {
    ok = 0;
  }
  int lhs = scLineLhs(l);
  if (lhs < 0) return ok && !scIsAssignLine(l);
  w->asg[lhs] = 1;
  int lh = tb.lh[lhs];
  if (lh == isLHSparam || lh == isLHSstr || lh == isSuppressedLHSstr ||
      !scIsLhsKind(lh)) {
    ok = 0;
  }
  return ok;
}

// Every symbol block s assigns has to be assigned on every path through it.
static inline int scBlockDefOk(scWorkT *w, int s) {
  memset(w->def, 0, NV + 1);
  scDefSpan(s, w->def, NULL);
  for (int k = 0; k < NV; ++k) {
    if (w->asg[k] && !w->def[k]) return 0;
  }
  return 1;
}

static inline void scPushOut(scWorkT *w, int k) {
  if (w->outN + 1 > w->outAlloc) {
    w->outAlloc += scInfo.nLine + 1;
    scInfo.outSym = rxMemTag(fixed, R_Realloc(scInfo.outSym, w->outAlloc, int));
  }
  scInfo.outSym[w->outN++] = k;
}

static inline void scPushLeaves(scWorkT *w) {
  for (int p = 0; p < w->npar; ++p) {
    if (!(w->cur[p / 8] & (1u << (p % 8)))) continue;
    if (w->leafN + 1 > w->leafAlloc) {
      w->leafAlloc += scInfo.nLine + 1;
      scInfo.leafPar = rxMemTag(fixed, R_Realloc(scInfo.leafPar, w->leafAlloc, int));
    }
    scInfo.leafPar[w->leafN++] = p;
  }
}

// Record unit u (lines a..b) and update the symbols it assigns.
static inline void scStoreUnit(scWorkT *w, int u, int a, int b, int cand) {
  scInfo.uStart[u] = a;
  scInfo.uEnd[u] = b;
  scInfo.uCand[u] = cand;
  scInfo.uOut0[u] = w->outN;
  scInfo.uLeaf0[u] = w->leafN;
  for (int k = 0; k < NV; ++k) {
    if (!w->asg[k]) continue;
    w->st[k] = cand ? 1 : 2;
    w->last[k] = u + 1;
    if (cand) memcpy(w->leaf + (size_t)k * w->nb, w->cur, w->nb);
    scPushOut(w, k);
  }
  scInfo.uOutN[u] = w->outN - scInfo.uOut0[u];
  if (cand) scPushLeaves(w);
  scInfo.uLeafN[u] = w->leafN - scInfo.uLeaf0[u];
}

// Settle whether node i of a parsed line holds for the subject: a name must be a
// parameter, or an lhs with a subject-level value this unit does not assign.
static int scHoistCst(scWorkT *w, int i) {
  scNodeT *x = &w->par.nd[i];
  if (x->cst < 0) {
    int len = x->b - x->a;
    while (len > 0 && isspace((unsigned char)w->par.s[x->a + len - 1])) len--;
    int v = scIsStateName(w->par.s + x->a, len) ? -1 : scHoistSym(w->par.s + x->a, len);
    x->cst = v >= 0 && !w->asg[v] && strncmp(w->par.s + x->a, "rx_", 3) &&
      (scIsLhsKind(tb.lh[v]) ? w->st[v] == 1 : scInfo.parIdx[v] >= 0);
    return x->cst;
  }
  int c = x->cst;
  for (int k = x->kid; k >= 0; k = w->par.nd[k].next) c &= scHoistCst(w, k);
  return w->par.nd[i].cst = c;
}

// The leaf parameters of node i (into cur) and the last unit assigning a value it reads.
static int scHoistLeaves(scWorkT *w, int i) {
  scNodeT *x = &w->par.nd[i];
  int born = 0;
  if (x->kid < 0 && x->sym) {
    int len = x->b - x->a;
    while (len > 0 && isspace((unsigned char)w->par.s[x->a + len - 1])) len--;
    int v = scHoistSym(w->par.s + x->a, len);
    if (scIsLhsKind(tb.lh[v])) {
      for (int k = 0; k < w->nb; ++k) w->cur[k] |= w->leaf[(size_t)v * w->nb + k];
      born = w->last[v];
    } else {
      w->cur[scInfo.parIdx[v] / 8] |= (unsigned char)(1u << (scInfo.parIdx[v] % 8));
    }
  }
  for (int k = x->kid; k >= 0; k = w->par.nd[k].next) {
    int b = scHoistLeaves(w, k);
    if (b > born) born = b;
  }
  return born;
}

// Whether node i holds a call of a costly function.
static int scHoistCostly(scWorkT *w, int i) {
  if (w->par.nd[i].root > 1) return 1;
  for (int k = w->par.nd[i].kid; k >= 0; k = w->par.nd[k].next) {
    if (scHoistCostly(w, k)) return 1;
  }
  return 0;
}

// Keep the largest subject-level parts below node i that hold a costly call.
static void scHoistNode(scWorkT *w, int u, int i) {
  scNodeT *x = &w->par.nd[i];
  if (!(x->cst && x->sym && x->root && scHoistCostly(w, i))) {
    for (int k = x->kid; k >= 0; k = w->par.nd[k].next) scHoistNode(w, u, k);
    return;
  }
  const char *s = w->par.s + x->a;
  int len = x->b - x->a;
  if (scHoistFind(u, s, len) >= 0) return;
  memset(w->cur, 0, w->nb);
  int born = scHoistLeaves(w, i);
  unsigned int h = scHoistSlot(s, len, born);
  int k = scHoist.hash[h] - 1;
  if (k < 0) {
    if (scHoist.n >= scHMax) return;
    k = scHoistNew(s, len, u, born);
    scHoist.hash[h] = k + 1;
    scHoist.it[k].leaf0 = w->leafN;
    scPushLeaves(w);
    scHoist.it[k].leafN = w->leafN - scHoist.it[k].leaf0;
  }
  scHoistRef(u, k);
}

// The parts of the lines of a unit that is not subject-level itself.
static inline void scHoistUnit(scWorkT *w, int u, int a, int b) {
  for (int l = a; l <= b; ++l) {
    if (!scHoistable(sbPm.lType[l])) continue;
    int r = scParseLine(&w->par, sbPm.line[l]);
    if (r < 0) continue;
    scHoistCst(w, r);
    scHoistNode(w, u, r);
  }
}

// A loop assigns values its earlier lines read again: no parts are kept.
static inline int scHasLoop(void) {
  for (int i = 0; i < sbPm.n; ++i) {
    if (sbPm.lType[i] == TLOGIC && strstr(sbPm.line[i], "while") != NULL) return 1;
  }
  return 0;
}

// options(rxode2.subjConstPart = FALSE) keeps whole lines only.
static inline int scPartEnabled(void) {
  SEXP o = Rf_GetOption1(Rf_install("rxode2.subjConstPart"));
  if (o == R_NilValue) return 1;
  return Rf_asLogical(o) == TRUE;
}

static inline void scHoistBegin(scWorkT *w, int enable) {
  w->hoist = enable && scPartEnabled() && !scHasLoop();
  if (!w->hoist) return;
  scHoistNames();
  sIni(&scHoist.txt);
  scHoist.txtOn = 1;
  scHoist.hash = rxMemTag(fixed, R_Calloc(4 * scHMax, int));
}

// Scan the unit starting on line i; returns its last line.
static inline int scScanUnit(scWorkT *w, int u, int i, int enable) {
  int s0 = scSpanAt(i);
  int b = (s0 >= 0 && tb.spE[s0] > i) ? tb.spE[s0] : i;
  int cand = enable;
  memset(w->cur, 0, w->nb);
  memset(w->asg, 0, NV + 1);
  for (int l = i; l <= b; ++l) {
    scInfo.unit[l] = u;
    if (!scLineReads(w, l)) cand = 0;
    if (!scLineOk(w, l)) cand = 0;
  }
  if (cand && s0 >= 0) cand = scBlockDefOk(w, s0);
  if (!cand && w->hoist) scHoistUnit(w, u, i, b);
  scStoreUnit(w, u, i, b, cand);
  return b;
}

static inline void scClassify(int enable) {
  scInfoFree();
  int n = sbPm.n;
  scLineEnsure(n);
  scAllocInfo(n);
  scWorkT w;
  scWorkIni(&w, n, scParIdx());
  // simeta()/simeps() rewrite the parameters in the middle of the model
  if (tb.simflg != 0) enable = 0;
  scHoistBegin(&w, enable);
  int u = 0;
  for (int i = 0; i < n; ++i, ++u) {
    i = scScanUnit(&w, u, i, enable);
  }
  scInfo.nUnit = u;
  scWorkFree(&w);
}

// options(rxode2.subjConst = FALSE) keeps every line per call.
static inline int scEnabled(void) {
  SEXP o = Rf_GetOption1(Rf_install("rxode2.subjConst"));
  if (o == R_NilValue) return 1;
  return Rf_asLogical(o) == TRUE;
}

// options(rxode2.subjConstCovKey = FALSE): a unit reading a step-interpolated
// time-varying covariate runs per call instead of being refilled when the
// covariate's value changes.
static inline int scCovKeyEnabled(void) {
  SEXP o = Rf_GetOption1(Rf_install("rxode2.subjConstCovKey"));
  if (o == R_NilValue) return 1;
  return Rf_asLogical(o) == TRUE;
}

// The per-thread layout of the classified model's doubles: nKey leaf parameter
// values, nKey flags (1 = a step-interpolated time-varying covariate compared
// per call, -1 = one that changes every call, 0 = holds for the subject), one
// ok flag per candidate unit, and the cached values.  The subject id and the
// count of compared covariates are its int header, in gon.
static inline void scLayout(int *nKey, int *nCand, int *nVal) {
  nKey[0] = nCand[0] = nVal[0] = 0;
  int npar = 0;
  for (int k = 0; k < NV; ++k) {
    if (scInfo.parIdx != NULL && scInfo.parIdx[k] >= 0) npar++;
  }
  char *seen = rxMemTag(fixed, R_Calloc(npar + 1, char));
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (!scInfo.uCand[u]) continue;
    nCand[0]++;
    nVal[0] += scInfo.uOutN[u];
    for (int k = 0; k < scInfo.uLeafN[u]; ++k) {
      int p = scInfo.leafPar[scInfo.uLeaf0[u] + k];
      if (!seen[p]) {
        seen[p] = 1;
        nKey[0]++;
      }
    }
  }
  // the parts of the other lines (subjConstHoist.h): a flag and a value each
  for (int h = 0; h < scHoist.n; ++h) {
    for (int k = 0; k < scHoist.it[h].leafN; ++k) {
      int p = scInfo.leafPar[scHoist.it[h].leaf0 + k];
      nKey[0] += !seen[p];
      seen[p] = 1;
    }
  }
  nCand[0] += scHoist.n;
  nVal[0] += scHoist.n;
  R_Free(seen);
}

// Doubles per subject, 0 when no line is subject-level.
static inline int scSubjSize(void) {
  int nKey, nCand, nVal;
  scLayout(&nKey, &nCand, &nVal);
  if (nCand == 0) return 0;
  // the subject and key count are the int header (RX_SC_IHEAD, in gon); the
  // first double is the owner tag of the block (codegenSubjConst.h)
  return 2 * nKey + nCand + nVal + 1;
}

#endif // __SUBJCONST_H__
