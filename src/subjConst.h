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

// The symbol a line assigns: lProp for an assignment, otherwise read from the
// text before " =" (eg a linCmt() line), -1 when there is none.
// A constant assignment to an lhs is a TINI line, emitted like an assignment.
static inline int scIsAssignLine(int i) {
  int ty = sbPm.lType[i];
  if (ty == TASSIGN) return 1;
  return ty == TINI && sbPm.lProp[i] >= 0 && scIsLhsKind(tb.lh[sbPm.lProp[i]]);
}

static inline int scLineLhs(int i) {
  if (scIsAssignLine(i) && sbPm.lProp[i] >= 0) return sbPm.lProp[i];
  const char *s = sbPm.line[i];
  while (*s == ' ') s++;
  const char *e = s;
  while (isalnum((unsigned char)*e) || *e == '_' || *e == '.') e++;
  if (e == s || strncmp(e, " =", 2) || e[2] == '=') return -1;
  int len = (int)(e - s);
  for (int k = 0; k < NV; ++k) {
    const char *v = tb.ss.line[k];
    if ((int)strlen(v) == len && !strncmp(v, s, len)) return k;
  }
  return -1;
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

static inline void scClassify(int enable) {
  scInfoFree();
  int n = sbPm.n;
  scLineEnsure(n);
  scInfo.nLine = n;
  scInfo.unit   = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uStart = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uEnd   = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uCand  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uOut0  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uOutN  = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uLeaf0 = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.uLeafN = rxMemTag(fixed, R_Calloc(n + 1, int));
  scInfo.parIdx = rxMemTag(fixed, R_Calloc(NV + 1, int));
  int npar = 0;
  for (int k = 0; k < NV; ++k) {
    // the order printPopulateParameters() loads _PP in
    if (tb.lh[k] > 0 && tb.lh[k] != isLHSparam) {
      scInfo.parIdx[k] = -1;
    } else {
      scInfo.parIdx[k] = npar++;
    }
  }
  int outAlloc = n + 1, outN = 0, leafAlloc = n + 1, leafN = 0;
  scInfo.outSym  = rxMemTag(fixed, R_Calloc(outAlloc, int));
  scInfo.leafPar = rxMemTag(fixed, R_Calloc(leafAlloc, int));
  // per symbol: 0 not assigned yet, 1 holds a candidate value, 2 time-varying
  char *st = rxMemTag(fixed, R_Calloc(NV + 1, char));
  // per symbol: its leaf parameters, as a bitset over the npar parameters
  int nb = npar / 8 + 1;
  unsigned char *leaf = rxMemTag(fixed, R_Calloc((size_t)(NV + 1) * nb, unsigned char));
  unsigned char *cur = rxMemTag(fixed, R_Calloc(nb, unsigned char));
  char *asg = rxMemTag(fixed, R_Calloc(NV + 1, char));
  char *def = rxMemTag(fixed, R_Calloc(NV + 1, char));
  // simeta()/simeps() rewrite the parameters in the middle of the model
  if (tb.simflg != 0) enable = 0;
  int u = 0;
  for (int i = 0; i < n; ++i, ++u) {
    int a = i, b = i;
    int s0 = scSpanAt(i);
    if (s0 >= 0) b = tb.spE[s0];
    if (b < a) b = a;
    int cand = enable;
    memset(cur, 0, nb);
    memset(asg, 0, NV + 1);
    for (int l = a; l <= b; ++l) {
      scInfo.unit[l] = u;
      int ty = sbPm.lType[l];
      if (tb.lnTime[l]) cand = 0;
      if (ty == TLOGIC) {
        if (!scIsBlockLine(l)) cand = 0; // break, simeta(), ...
      } else if (!scIsAssignLine(l)) {
        cand = 0;
      }
      for (int r = tb.lnR0[l]; r < tb.lnR0[l] + tb.lnRn[l]; ++r) {
        int v = tb.lnRef[r];
        int lh = tb.lh[v];
        if (scIsLhsKind(lh)) {
          // a value assigned in this unit could be an earlier record's
          if (st[v] != 1 || asg[v]) {
            cand = 0;
          } else {
            for (int k = 0; k < nb; ++k) cur[k] |= leaf[(size_t)v * nb + k];
          }
        } else if (scInfo.parIdx[v] >= 0) {
          int p = scInfo.parIdx[v];
          cur[p / 8] |= (unsigned char)(1u << (p % 8));
        } else {
          cand = 0; // a state, or a symbol not held in _PP
        }
      }
      int lhs = scLineLhs(l);
      if (lhs >= 0) {
        asg[lhs] = 1;
        int lh = tb.lh[lhs];
        if (lh == isLHSparam || lh == isLHSstr || lh == isSuppressedLHSstr ||
            !scIsLhsKind(lh)) {
          cand = 0;
        }
      } else if (scIsAssignLine(l)) {
        cand = 0;
      }
    }
    if (cand && s0 >= 0) {
      // every symbol the block assigns has to be assigned on every path
      memset(def, 0, NV + 1);
      scDefSpan(s0, def, NULL);
      for (int k = 0; k < NV; ++k) {
        if (asg[k] && !def[k]) cand = 0;
      }
    }
    scInfo.uStart[u] = a;
    scInfo.uEnd[u] = b;
    scInfo.uCand[u] = cand;
    scInfo.uOut0[u] = outN;
    scInfo.uLeaf0[u] = leafN;
    for (int k = 0; k < NV; ++k) {
      if (!asg[k]) continue;
      st[k] = cand ? 1 : 2;
      if (cand) memcpy(leaf + (size_t)k * nb, cur, nb);
      if (outN + 1 > outAlloc) {
        outAlloc += n + 1;
        scInfo.outSym = rxMemTag(fixed, R_Realloc(scInfo.outSym, outAlloc, int));
      }
      scInfo.outSym[outN++] = k;
    }
    scInfo.uOutN[u] = outN - scInfo.uOut0[u];
    if (cand) {
      for (int p = 0; p < npar; ++p) {
        if (!(cur[p / 8] & (1u << (p % 8)))) continue;
        if (leafN + 1 > leafAlloc) {
          leafAlloc += n + 1;
          scInfo.leafPar = rxMemTag(fixed, R_Realloc(scInfo.leafPar, leafAlloc, int));
        }
        scInfo.leafPar[leafN++] = p;
      }
    }
    scInfo.uLeafN[u] = leafN - scInfo.uLeaf0[u];
    i = b;
  }
  scInfo.nUnit = u;
  R_Free(st);
  R_Free(leaf);
  R_Free(cur);
  R_Free(asg);
  R_Free(def);
}

#endif // __SUBJCONST_H__
