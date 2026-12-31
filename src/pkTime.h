#ifndef __PKTIME_H__
#define __PKTIME_H__
// PK-type time with rxControl(nonmem = TRUE) (rxode2#1429).
//
// A statement that does not depend on a state reads `time` as the time of the
// record that ends the integration interval (NONMEM's $PK TIME); a statement
// that depends on a state, and d/dt() itself, keep the integrator's time
// ($DES T).  The classification runs on the generated C lines (sbPm): a line
// is state dependent when it reads a state or a state-dependent variable, or
// sits in an if/else/while chain that contains a state-dependent line.
// Iterated to a fixed point, so it is conservative in the direction of
// keeping the continuous time.
//
// A temporary of rxOptExpr() (rx_expr_...) that reads no state is not a
// statement of its own, but a part of the lines that read it (rxode2#3132):
// its value keeps the continuous time, and the PK-type lines read a second
// copy of it, _rxPk_rx_expr_..., computed with the record time.

static inline int pkTimeIdStart(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}

static inline int pkTimeIdChar(char c) {
  return pkTimeIdStart(c) || (c >= '0' && c <= '9');
}

// Index just past the string/char literal opening at s[k].
static inline int pkTimeSkipString(const char *s, int k) {
  char q = s[k];
  int j = k + 1;
  while (s[j] != '\0' && s[j] != q) {
    if (s[j] == '\\' && s[j+1] != '\0') j++;
    j++;
  }
  return (s[j] == '\0') ? j : j + 1;
}

static inline int pkTimeNumberChar(const char *s, int j) {
  if (pkTimeIdChar(s[j]) || s[j] == '.') return 1;
  // exponent sign, as in 1e-05
  return (s[j] == '+' || s[j] == '-') && (s[j-1] == 'e' || s[j-1] == 'E');
}

// Index just past the number starting at s[k].
static inline int pkTimeSkipNumber(const char *s, int k) {
  int j = k;
  while (s[j] != '\0' && pkTimeNumberChar(s, j)) j++;
  return j;
}

static inline int pkTimeIsDigit(char c) {
  return c >= '0' && c <= '9';
}

// Advance past a string/char literal or a number starting at s[k]; returns the
// new index, or k when s[k] starts none of them.
static inline int pkTimeSkipLiteral(const char *s, int k) {
  char c = s[k];
  if (c == '"' || c == '\'') return pkTimeSkipString(s, k);
  if (pkTimeIsDigit(c) || (c == '.' && pkTimeIsDigit(s[k+1]))) {
    return pkTimeSkipNumber(s, k);
  }
  return k;
}

// Is there an `else` token before s[k] (the `{` it opens)?
static inline int pkTimeHasElse(const char *s, int k) {
  for (int j = 0; j + 4 <= k; ++j) {
    if (!strncmp(s + j, "else", 4) && (j == 0 || !pkTimeIdChar(s[j-1])) &&
        !pkTimeIdChar(s[j+4])) return 1;
  }
  return 0;
}

typedef struct pkTimeVars {
  char **v;
  int n;
  int nAlloc;
} pkTimeVars;

static inline int pkTimeHasVar(pkTimeVars *d, const char *s, int len) {
  for (int i = d->n; i--;) {
    if ((int)strlen(d->v[i]) == len && !strncmp(d->v[i], s, len)) return 1;
  }
  return 0;
}

static inline void pkTimeDropVar(pkTimeVars *d, const char *s, int len) {
  for (int i = d->n; i--;) {
    if ((int)strlen(d->v[i]) == len && !strncmp(d->v[i], s, len)) d->v[i] = d->v[--d->n];
  }
}

static inline void pkTimeAddVar(pkTimeVars *d, const char *s, int len) {
  if (pkTimeHasVar(d, s, len)) return;
  if (d->n + 1 > d->nAlloc) {
    int nAlloc = d->nAlloc + 64;
    char **v = (char**)R_alloc(nAlloc, sizeof(char*));
    for (int i = 0; i < d->n; ++i) v[i] = d->v[i];
    d->v = v;
    d->nAlloc = nAlloc;
  }
  char *c = R_alloc(len + 1, sizeof(char));
  memcpy(c, s, len);
  c[len] = '\0';
  d->v[d->n++] = c;
}

// The next identifier of C text s at or after *pos (string and character
// literals skipped): its start index, with *len its length and *pos the index
// after it; -1 (and *pos at the end) when there is none.
static inline int pkTimeNextId(const char *s, int *pos, int *len) {
  int k = *pos;
  while (s[k] != '\0') {
    int j = pkTimeSkipLiteral(s, k);
    if (j != k) {
      k = j;
    } else if (pkTimeIdStart(s[k])) {
      j = k;
      while (pkTimeIdChar(s[j])) j++;
      *len = j - k;
      *pos = j;
      return k;
    } else {
      k++;
    }
  }
  *pos = k;
  return -1;
}

// Does the line read a state-dependent symbol?  Also reports (via *hasT)
// whether it reads the identifier `t`.
static inline int pkTimeLineReadsDep(const char *s, pkTimeVars *d, int *hasT) {
  int ret = 0;
  int pos = 0, len = 0, k;
  *hasT = 0;
  while ((k = pkTimeNextId(s, &pos, &len)) >= 0) {
    if (len == 1 && s[k] == 't') {
      *hasT = 1;
    } else if (pkTimeHasVar(d, s + k, len)) {
      ret = 1;
    }
  }
  return ret;
}

// The variable a `x = ...` line assigns, or 0 when the line is not one.
static inline int pkTimeLhs(const char *s, int *start) {
  int k = 0;
  while (s[k] == ' ' || s[k] == '\t') k++;
  if (!pkTimeIdStart(s[k])) return 0;
  int j = k;
  while (pkTimeIdChar(s[j])) j++;
  int len = j - k;
  while (s[j] == ' ' || s[j] == '\t') j++;
  if (s[j] != '=' || s[j+1] == '=') return 0;
  *start = k;
  return len;
}

static inline int pkTimeCandidate(int t) {
  return t == TASSIGN || t == TLOGIC || t == TINI;
}

// Does any line that could be PK-type read `t`?
static inline int pkTimeAnyT(int n) {
  pkTimeVars d0;
  d0.v = NULL;
  d0.n = 0;
  d0.nAlloc = 0;
  int anyT = 0;
  for (int i = 0; i < n && !anyT; ++i) {
    if (pkTimeCandidate(sbPm.lType[i])) pkTimeLineReadsDep(sbPm.line[i], &d0, &anyT);
  }
  return anyT;
}

// if/else/while chains: group g spans lines first[g]..last[g]
typedef struct pkTimeGroups {
  int *first;
  int *last;
  int *stack; // group of each open brace
  int n;
  int nStack;
} pkTimeGroups;

static inline void pkTimeGroupOpen(pkTimeGroups *g, const char *s, int k, int i,
                                   int lastClosed) {
  int cur;
  if (lastClosed >= 0 && pkTimeHasElse(s, k)) {
    cur = lastClosed; // else branch: same chain as the if it follows
  } else {
    cur = g->n++;
    g->first[cur] = i;
  }
  g->last[cur] = i;
  g->stack[g->nStack++] = cur;
}

// Record the braces of logic line i
static inline void pkTimeGroupLine(pkTimeGroups *g, int i) {
  const char *s = sbPm.line[i];
  int lastClosed = -1;
  int k = 0;
  while (s[k] != '\0') {
    int j = pkTimeSkipLiteral(s, k);
    if (j != k) {
      k = j;
      continue;
    }
    if (s[k] == '}' && g->nStack > 0) {
      lastClosed = g->stack[--g->nStack];
      g->last[lastClosed] = i;
    } else if (s[k] == '{') {
      pkTimeGroupOpen(g, s, k, i, lastClosed);
    }
    k++;
  }
}

static inline void pkTimeGroupsFind(pkTimeGroups *g, int n) {
  g->first = (int*)R_alloc(n, sizeof(int));
  g->last = (int*)R_alloc(n, sizeof(int));
  g->stack = (int*)R_alloc(n + 1, sizeof(int));
  g->n = 0;
  g->nStack = 0;
  for (int i = 0; i < n; ++i) {
    if (sbPm.lType[i] == TLOGIC) pkTimeGroupLine(g, i);
  }
  while (g->nStack > 0) g->last[g->stack[--g->nStack]] = n - 1;
}

// Is line i the assignment of a temporary of rxOptExpr()?  Its variable is
// returned in *start and *len.
static inline int pkTimeTemp(int i, int *start, int *len) {
  if (sbPm.lType[i] != TASSIGN) return 0;
  *len = pkTimeLhs(sbPm.line[i], start);
  return *len > 8 && !strncmp(sbPm.line[i] + *start, "rx_expr_", 8);
}

// Does the line read one of the variables in d (its own variable not counted)?
static inline int pkTimeReadsVar(const char *s, pkTimeVars *d) {
  int start = 0, len = 0, hasT = 0;
  len = pkTimeLhs(s, &start);
  return pkTimeLineReadsDep(len > 0 ? s + start + len : s, d, &hasT);
}

// The state names, as the generated C spells them
static inline void pkTimeSeedStates(pkTimeVars *d) {
  d->v = NULL;
  d->n = 0;
  d->nAlloc = 0;
  sbuf buf;
  buf.s = NULL;
  buf.sN = 0;
  buf.o = 0;
  sIni(&buf);
  for (int i = 0; i < tb.de.n; ++i) {
    sClear(&buf);
    doDot(&buf, tb.ss.line[tb.di[i]]);
    pkTimeAddVar(d, buf.s, (int)strlen(buf.s));
  }
  sFree(&buf);
}

// Lines of these types are part of the ODE system (or linCmt() solution)
static inline int pkTimeStateType(int t) {
  return t == TDDT || t == TLIN || t == TJAC || t == TMTIME ||
    t == TMAT0 || t == TMATF || t == TEVID;
}

// Is line i state dependent on its own (ignoring the chain it sits in)?
static inline int pkTimeLineDep(int i, pkTimeVars *d, int *hasT) {
  int t = sbPm.lType[i];
  int cur = pkTimeLineReadsDep(sbPm.line[i], d, hasT);
  if (pkTimeStateType(t)) return 1;
  // an indLin(state) <- forcing is part of the ODE right-hand side
  if (t == TASSIGN && !cur) {
    int start = 0;
    int len = pkTimeLhs(sbPm.line[i], &start);
    if (len > 10 && !strncmp(sbPm.line[i] + start, "rx_indLin_", 10)) return 1;
  }
  return cur;
}

// A state-dependent assignment makes its variable state dependent; returns 1
// when that is new
static inline int pkTimeMarkLhs(int i, pkTimeVars *d) {
  int t = sbPm.lType[i];
  if (t != TASSIGN && t != TLIN && t != TINI) return 0;
  int start = 0;
  int len = pkTimeLhs(sbPm.line[i], &start);
  if (len <= 0 || pkTimeHasVar(d, sbPm.line[i] + start, len)) return 0;
  pkTimeAddVar(d, sbPm.line[i] + start, len);
  return 1;
}

// One pass over the lines; returns 1 when anything changed
static inline int pkTimeLinePass(int n, int *dep, int *hasT, pkTimeVars *d) {
  int changed = 0;
  for (int i = 0; i < n; ++i) {
    if (pkTimeLineDep(i, d, &hasT[i]) && !dep[i]) {
      dep[i] = 1;
      changed = 1;
    }
    // a temporary takes no state dependence from the chain it sits in
    int start = 0, len = 0;
    if (dep[i] && (!pkTimeTemp(i, &start, &len) || pkTimeReadsVar(sbPm.line[i], d)) &&
        pkTimeMarkLhs(i, d)) changed = 1;
  }
  return changed;
}

static inline int pkTimeSpanDep(int *dep, int from, int to) {
  for (int i = from; i <= to; ++i) {
    if (dep[i]) return 1;
  }
  return 0;
}

// A chain with any state-dependent line is state dependent throughout;
// returns 1 when anything changed
static inline int pkTimeGroupPass(pkTimeGroups *g, int *dep) {
  int changed = 0;
  for (int k = 0; k < g->n; ++k) {
    if (!pkTimeSpanDep(dep, g->first[k], g->last[k])) continue;
    for (int i = g->first[k]; i <= g->last[k]; ++i) {
      if (!dep[i]) {
        dep[i] = 1;
        changed = 1;
      }
    }
  }
  return changed;
}

// The temporaries that read no state but `t`, directly or through another
// temporary; isTmp[i] marks their lines
static inline void pkTimeTempsT(int n, pkTimeVars *d, pkTimeVars *tmp, int *isTmp) {
  for (int i = 0; i < n; ++i) {
    int start = 0, len = 0, hasT = 0;
    isTmp[i] = 0;
    if (!pkTimeTemp(i, &start, &len) || pkTimeReadsVar(sbPm.line[i], d)) continue;
    pkTimeLineReadsDep(sbPm.line[i], tmp, &hasT);
    if (!hasT && !pkTimeReadsVar(sbPm.line[i], tmp)) continue;
    isTmp[i] = 1;
    pkTimeAddVar(tmp, sbPm.line[i] + start, len);
  }
}

// Add the identifiers of the line that are in tmp to need
static inline void pkTimeNeed(const char *s, pkTimeVars *tmp, pkTimeVars *need) {
  int pos = 0, len = 0, k;
  while ((k = pkTimeNextId(s, &pos, &len)) >= 0) {
    if (pkTimeHasVar(tmp, s + k, len)) pkTimeAddVar(need, s + k, len);
  }
}

// The temporaries that PK-type lines read, set by pkTimeClassify()
static pkTimeVars pkTimeCopies;

// Fill isPk[i] (sbPm.n entries) with 1 when line i has a PK-type reading of
// `t`, and pkTimeCopies; returns the number of such lines.  A marked temporary
// is written twice (see above).
static inline int pkTimeClassify(int *isPk) {
  int n = sbPm.n;
  pkTimeVars *need = &pkTimeCopies;
  need->v = NULL;
  need->n = 0;
  need->nAlloc = 0;
  if (n <= 0) return 0;
  for (int i = 0; i < n; ++i) isPk[i] = 0;
  if (!pkTimeAnyT(n)) return 0;
  int *dep = (int*)R_alloc(2 * (size_t)n, sizeof(int)); // and isTmp
  int *hasT = (int*)R_alloc(n, sizeof(int));
  int *isTmp = dep + n;
  for (int i = 0; i < n; ++i) dep[i] = hasT[i] = 0;
  pkTimeGroups g;
  pkTimeGroupsFind(&g, n);
  pkTimeVars d;
  pkTimeSeedStates(&d);
  int changed = 1;
  while (changed) {
    changed = pkTimeLinePass(n, dep, hasT, &d);
    changed = pkTimeGroupPass(&g, dep) || changed;
  }
  pkTimeVars tmp;
  tmp.v = NULL;
  tmp.n = 0;
  tmp.nAlloc = 0;
  pkTimeTempsT(n, &d, &tmp, isTmp);
  int ret = 0;
  // backwards: a temporary is read after it is assigned
  for (int i = n; i--;) {
    if (isTmp[i]) {
      int start = 0, len = 0;
      pkTimeTemp(i, &start, &len);
      isPk[i] = pkTimeHasVar(need, sbPm.line[i] + start, len);
    } else {
      isPk[i] = !dep[i] && pkTimeCandidate(sbPm.lType[i]) &&
        (hasT[i] || pkTimeReadsVar(sbPm.line[i], &tmp));
    }
    if (isPk[i]) {
      pkTimeNeed(sbPm.line[i], &tmp, need);
      ret++;
    }
  }
  return ret;
}

// Can an f(), alag(), rate() or dur() statement read `t`?  Conservative: the
// model has one and a line outside the ODE system reads `t` (rxode2#1583).
static inline int pkTimeDoseT(void) {
  if (!(foundF || foundLag || foundRate || foundDur)) return 0;
  pkTimeVars d0;
  d0.v = NULL;
  d0.n = 0;
  d0.nAlloc = 0;
  int anyT = 0;
  for (int i = 0; i < sbPm.n && !anyT; ++i) {
    if (pkTimeStateType(sbPm.lType[i])) continue;
    pkTimeLineReadsDep(sbPm.line[i], &d0, &anyT);
  }
  return anyT;
}

int linCmtReadsAmount(const char *line); // codegen.c

// Does identifier s[0..len) of the generated C move with the clock at a fixed state: the time, the time of the last
// dose, linCmt(), transit(), a time-to-event value or crossing (not the amount or number of the doses)?  hist: delay()
// too, whose value moves with the history, not with the clock
static inline int pkTimeMoves(const char *s, int len, int hist) {
  static const char *const starts[] = {"_rxDelay", "_tad", "_tafd", "_tlast", "_rxTlS", "_transit",
                                       "_rxTte", "_rxCross", "linCmt", NULL};
  if (len == 1 && s[0] == 't') return 1;
  for (int k = hist ? 0 : 1; starts[k] != NULL; ++k) {
    int n = (int)strlen(starts[k]);
    if (len >= n && !strncmp(starts[k], s, n)) return 1;
  }
  return 0;
}

// The variables that move with the clock at the current line
typedef struct pkTimeClock {
  pkTimeVars d;
  int hist;
  int ode; // a line of the equations moves
} pkTimeClock;

// Does line s read one of them (the variable it assigns is no read)?
static inline int pkTimeClockReads(pkTimeClock *k, const char *s) {
  int pos = 0, len = 0, b, skip = 0;
  if ((b = pkTimeLhs(s, &pos)) > 0) pos += b;
  // a linCmt() amount follows its own solution, not the state vector
  if (linCmtReadsAmount(s + pos)) return 1;
  while ((b = pkTimeNextId(s, &pos, &len)) >= 0) {
    if (skip > 0) {
      skip--;
    } else if (pkTimeMoves(s + b, len, k->hist) || pkTimeHasVar(&k->d, s + b, len)) {
      return 1;
    } else if (len >= 8 && !strncmp("_rxDelay", s + b, 8)) {
      skip = 3; // _rxDelay(_ind, state, t, T): this t is not a read of the model
    }
  }
  return 0;
}

// Line i, whose value moves also when its block's condition does (cond); sets the variable it assigns.  In a block
// (inBlock) an assignment may not be reached: the variable keeps what it was.  Returns 1 when anything changed.
static inline int pkTimeClockLine(pkTimeClock *k, int i, int inBlock, int cond) {
  const char *s = sbPm.line[i];
  int start = 0, len, dep = cond || pkTimeClockReads(k, s);
  // (a model given by matrices has no d/dt() lines: every line counts)
  if (dep && (sbPm.lType[i] == TDDT || tb.isMexp || tb.matn || tb.matnf)) k->ode = 1;
  if (dep) return pkTimeMarkLhs(i, &k->d);
  if (!inBlock && (len = pkTimeLhs(s, &start)) > 0) pkTimeDropVar(&k->d, s + start, len);
  return 0;
}

// The if/else/while block in lines a..b, to a fixed point (a loop reads what a later line assigned): all of it moves
// when a condition in it does
static inline void pkTimeClockBlock(pkTimeClock *k, int a, int b) {
  int cond = 0;
  for (int changed = 1; changed;) {
    changed = 0;
    for (int i = a; i <= b; ++i) {
      if (pkTimeClockLine(k, i, 1, cond)) changed = 1;
      if (!cond && sbPm.lType[i] == TLOGIC && pkTimeClockReads(k, sbPm.line[i])) cond = changed = 1;
    }
  }
}

// 1 when a d/dt() line reads something that moves with the clock (pkTimeMoves()), directly or through the variables it
// reads; what only an output line or a dosing modifier reads does not count
static inline int pkTimeDdt(int hist) {
  int n = sbPm.n;
  if (n <= 0) return 0;
  pkTimeGroups g;
  pkTimeGroupsFind(&g, n);
  pkTimeClock k = {{NULL, 0, 0}, hist, 0};
  for (int i = 0; i < n && !k.ode; ++i) {
    int end = -1;
    for (int j = 0; j < g.n; ++j) if (g.first[j] == i && g.last[j] > end) end = g.last[j];
    if (end < 0) {
      pkTimeClockLine(&k, i, 0, 0);
    } else {
      pkTimeClockBlock(&k, i, end);
      i = end;
    }
  }
  return k.ode;
}

// Append `line`, reading the identifier `t` as `_tPK`.
static inline void pkTimeAppendLine(sbuf *out, const char *line) {
  int k = 0;
  while (line[k] != '\0') {
    int j = pkTimeSkipLiteral(line, k);
    if (j != k) {
      sAppendN(out, line + k, j - k);
      k = j;
    } else if (pkTimeIdStart(line[k])) {
      j = k;
      while (pkTimeIdChar(line[j])) j++;
      if (j - k == 1 && line[k] == 't') {
        sAppendN(out, "_tPK", 4);
      } else {
        // and a temporary as its record-time copy
        if (pkTimeHasVar(&pkTimeCopies, line + k, j - k)) sAppendN(out, "_rxPk_", 6);
        sAppendN(out, line + k, j - k);
      }
      k = j;
    } else {
      sPut(out, line[k]);
      k++;
    }
  }
}

#endif // __PKTIME_H__
