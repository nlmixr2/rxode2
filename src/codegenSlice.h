#ifndef __CODEGENSLICE_H__
#define __CODEGENSLICE_H__
// Per-function statement slicing (options(rxode2.fullOpt = "slice")).
//
// Every generated function used to evaluate every model statement.  Here each
// function keeps only the statements its outputs depend on: the lines it must
// emit (d/dt() in dydt, the lhs written back by calc_lhs, f()/alag()/... in
// their own functions, and every line whose type is not an ordinary assignment)
// seed a backward closure over the variables they read.  A needed variable
// pulls in every line that assigns it, an if/else/while chain is kept whole
// when any line in it is kept, and a line that calls anything with a side
// effect (random draws, linCmt(), user functions, ...) is never dropped.  The
// kept lines run in their original order on identical inputs, so the result
// is the same as evaluating every line.
//
// The analysis reads the sbPmDt form of each line, where d/dt() and Jacobian
// values are plain locals (__DDtStateVar_k__, __PDStateVar_*__).

#include "pkTime.h"
#include "../inst/include/rxMemAlloc.h"

typedef struct cslHash {
  char **key;
  int *id;
  int cap;
  int n;
} cslHash;

typedef struct cslModel {
  int ok;        // 1 when the analysis is usable
  int n;         // number of lines
  int *def;      // identifier assigned by line i, -1 when none
  int *rdStart;  // reads of line i are rd[rdStart[i] .. rdStart[i+1]-1]
  int *rd;
  int *slice;    // 1 when line i may be dropped (pure, understood)
  int *impure;   // 1 when line i calls something impure
  int *indField; // 1 when line i assigns a field of the individual
  int *out;      // 1 when line i assigns a d/dt() value, 2 a Jacobian element
  int *span;     // top-level if/else/while chain of line i, -1 when none
  int *spanFirst;
  int *spanLast;
  int nSpan;
  int *dlStart;  // lines assigning identifier v: dl[dlStart[v] .. dlStart[v+1]-1]
  int *dl;
  int *nv;       // identifier of model variable i (tb.ss.line[i])
  cslHash h;
} cslModel;

static cslModel _csl;
// Lines the function being generated keeps; NULL keeps everything
static int *_cslKeep = NULL;
static int _cslLevel = 0;
// The keep set of the function last sliced, reused by the prologue, the
// subject-level fetch and the model loop of the same function
static int _cslKeepFor = -1;
static int *_cslKeepSaved = NULL;
// Model variables the function being generated names: its prologue declares,
// silences and loads only these; NULL declares every one
static int *_cgUse = NULL;

static inline unsigned int cslHashStr(const char *s, int len) {
  unsigned int h = 2166136261u;
  for (int i = 0; i < len; ++i) {
    h ^= (unsigned char)s[i];
    h *= 16777619u;
  }
  return h;
}

static inline void cslHashInit(cslHash *h, int cap) {
  h->cap = cap;
  h->n = 0;
  h->key = (char**)rxMemRalloc(fixed, cap, sizeof(char*));
  h->id = (int*)rxMemRalloc(fixed, cap, sizeof(int));
  for (int i = 0; i < cap; ++i) h->key[i] = NULL;
}

static inline int cslHashSlot(cslHash *h, const char *s, int len) {
  unsigned int m = (unsigned int)h->cap - 1u;
  unsigned int k = cslHashStr(s, len) & m;
  while (h->key[k] != NULL &&
         !((int)strlen(h->key[k]) == len && !strncmp(h->key[k], s, len))) {
    k = (k + 1u) & m;
  }
  return (int)k;
}

static inline void cslHashGrow(cslHash *h) {
  cslHash g;
  cslHashInit(&g, h->cap * 2);
  for (int i = 0; i < h->cap; ++i) {
    if (h->key[i] == NULL) continue;
    int k = cslHashSlot(&g, h->key[i], (int)strlen(h->key[i]));
    g.key[k] = h->key[i];
    g.id[k] = h->id[i];
  }
  g.n = h->n;
  *h = g;
}

// id of an identifier; -1 when absent and !add
static inline int cslId(cslHash *h, const char *s, int len, int add) {
  int k = cslHashSlot(h, s, len);
  if (h->key[k] != NULL) return h->id[k];
  if (!add) return -1;
  if (2 * (h->n + 1) > h->cap) {
    cslHashGrow(h);
    k = cslHashSlot(h, s, len);
  }
  char *c = rxMemRalloc(fixed, len + 1, sizeof(char));
  memcpy(c, s, len);
  c[len] = '\0';
  h->key[k] = c;
  h->id[k] = h->n++;
  return h->id[k];
}

static inline int cslIdStr(cslHash *h, const char *s) {
  return cslId(h, s, (int)strlen(s), 0);
}

// growable int vector
typedef struct cslVec {
  int *v;
  int n;
  int cap;
} cslVec;

static inline void cslVecPush(cslVec *x, int val) {
  if (x->n + 1 > x->cap) {
    int cap = x->cap == 0 ? 256 : x->cap * 2;
    int *v = (int*)rxMemRalloc(fixed, cap, sizeof(int));
    for (int i = 0; i < x->n; ++i) v[i] = x->v[i];
    x->v = v;
    x->cap = cap;
  }
  x->v[x->n++] = val;
}

// Impure call names (from .rxFullOptInfo()); a line calling one is kept.  An R
// user function is matched by the name quoted in its _udf("name", ...) call
static cslHash _cslImpure;

static inline int cslIsImpureCall(const char *s, int len) {
  return _cslImpure.cap > 0 && cslId(&_cslImpure, s, len, 0) >= 0;
}

// Model variables that are macros for fields of the individual
// (rxode2_model_shared.h): assigning one is a side effect read after lhs()
static inline int cslIndField(const char *s, int len) {
  return (len == 10 && !strncmp(s, "rx_lambda_", 10)) ||
    (len == 6 && !strncmp(s, "rx_yj_", 6)) ||
    (len == 6 && !strncmp(s, "rx_hi_", 6)) ||
    (len == 7 && !strncmp(s, "rx_low_", 7));
}

static const char *_cslKeywords[] = {"if", "else", "while", "for", "return",
                                      "sizeof", "break", "double", "int"};

static inline int cslIsKeyword(const char *s, int len) {
  for (int i = 0; i < (int)(sizeof(_cslKeywords) / sizeof(_cslKeywords[0])); ++i) {
    if ((int)strlen(_cslKeywords[i]) == len && !strncmp(s, _cslKeywords[i], len)) {
      return 1;
    }
  }
  return 0;
}

// struct members are not model variables
static inline int cslIsMember(const char *s, int k) {
  return (k > 0 && s[k-1] == '.') || (k > 1 && s[k-1] == '>' && s[k-2] == '-');
}

// Is the call at s[k] (len characters, `(` at s[m]) an R user function
// _udf("name", ...) whose name is registered as impure?
static inline int cslIsImpureUdf(const char *s, int k, int len, int m) {
  if (len != 4 || strncmp(s + k, "_udf", 4)) return 0;
  int p = m + 1;
  while (s[p] == ' ' || s[p] == '\t') p++;
  if (s[p] != '"') return 0;
  int q = ++p;
  while (s[q] != '\0' && s[q] != '"') q++;
  return s[q] == '"' && cslIsImpureCall(s + p, q - p);
}

// The identifier at s[k]: a call is checked against the impure names, any
// other non-member read except the one assigned at defStart is recorded.
// Returns the index just past it.
static inline int cslScanId(const char *s, int k, int defStart, cslVec *rd,
                            int *impure) {
  int j = k;
  while (pkTimeIdChar(s[j])) j++;
  int len = j - k;
  if (cslIsKeyword(s + k, len)) return j;
  int m = j;
  while (s[m] == ' ' || s[m] == '\t') m++;
  if (s[m] == '(') {
    if (cslIsImpureCall(s + k, len) || cslIsImpureUdf(s, k, len, m)) *impure = 1;
    return j;
  }
  if (!cslIsMember(s, k) && k != defStart) {
    cslVecPush(rd, cslId(&_csl.h, s + k, len, 1));
  }
  return j;
}

// Scan line i: record the identifiers it reads (skipping the one it assigns at
// defStart) and report whether it calls anything impure or holds more than one
// statement.
static inline void cslScanLine(const char *s, int defStart, cslVec *rd,
                               int *impure, int *nSemi, int *nBrace) {
  int k = 0;
  *impure = 0;
  *nSemi = 0;
  *nBrace = 0;
  while (s[k] != '\0') {
    int j = pkTimeSkipLiteral(s, k);
    if (j != k) {
      k = j;
    } else if (pkTimeIdStart(s[k])) {
      k = cslScanId(s, k, defStart, rd, impure);
    } else {
      if (s[k] == ';') (*nSemi)++;
      else if (s[k] == '{' || s[k] == '}') (*nBrace)++;
      k++;
    }
  }
}

typedef struct cslSpanState {
  int depth;
  int cur;
  int prev;
} cslSpanState;

// A brace at s[k] of line i; returns 1 when it is one
static inline int cslSpanBrace(cslSpanState *st, const char *s, int k, int i) {
  if (s[k] == '{') {
    if (st->depth == 0) {
      if (st->prev >= 0 && pkTimeHasElse(s, k)) {
        st->cur = st->prev;
      } else {
        st->cur = _csl.nSpan++;
        _csl.spanFirst[st->cur] = i;
      }
    }
    st->depth++;
    return 1;
  }
  if (s[k] == '}' && st->depth > 0) {
    st->depth--;
    if (st->depth == 0) {
      _csl.spanLast[st->cur] = i;
      st->prev = st->cur;
    }
    return 1;
  }
  return 0;
}

// Track the braces of line i; returns 1 when it has any
static inline int cslSpanLine(cslSpanState *st, int i) {
  if (sbPm.lType[i] != TLOGIC) return 0;
  const char *s = sbPm.line[i];
  int touched = 0;
  int k = 0;
  while (s[k] != '\0') {
    int j = pkTimeSkipLiteral(s, k);
    if (j != k) {
      k = j;
      continue;
    }
    touched |= cslSpanBrace(st, s, k, i);
    k++;
  }
  return touched;
}

// Top-level if/else/while chains: an `else` opening at depth 0 joins the chain
// that just closed.
static inline void cslFindSpans(int n) {
  _csl.span = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.spanFirst = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.spanLast = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.nSpan = 0;
  cslSpanState st = {0, -1, -1};
  for (int i = 0; i < n; ++i) {
    int touched = cslSpanLine(&st, i);
    if (st.depth > 0 || touched) {
      _csl.span[i] = st.cur;
      _csl.spanLast[st.cur] = i;
    } else {
      _csl.span[i] = -1;
      // only an `else` directly after the chain may join it
      if (sbPm.lType[i] != TLOGIC) st.prev = -1;
    }
  }
  if (st.depth > 0 && st.cur >= 0) _csl.spanLast[st.cur] = n - 1;
}

static inline int cslSliceType(int t) {
  return t == TASSIGN || t == TINI || t == TDDT || t == TJAC || t == TMTIME;
}

// Where the variable line s assigns starts (-1 when none) and its length
static inline int cslLineDef(const char *s, int t, int *start) {
  *start = -1;
  if (!cslSliceType(t)) return 0;
  int len = pkTimeLhs(s, start);
  if (len <= 0) *start = -1;
  return len;
}

// 1 when the assignment at s[start] is a d/dt() value, 2 a Jacobian element
static inline int cslLineOut(const char *s, int start, int len) {
  if (start < 0) return 0;
  if (len > 13 && !strncmp(s + start, "__DDtStateVar", 13)) return 1;
  if (len > 12 && !strncmp(s + start, "__PDStateVar", 12)) return 2;
  return 0;
}

// May line i (type t) be dropped?  pinned: it has a side effect; single: it
// holds one statement
static inline int cslLineSlice(int i, int t, int pinned, int single) {
  if (pinned) return 0;
  // braces and conditions go with their chain
  if (t == TLOGIC) return _csl.span[i] >= 0;
  return cslSliceType(t) && _csl.def[i] >= 0 && single;
}

// Record the reads of line i and whether it may be dropped
static inline void cslBuildLine(int i, cslVec *rd) {
  const char *s = sbPmDt.line[i];
  int t = sbPm.lType[i];
  int start;
  int len = cslLineDef(s, t, &start);
  _csl.rdStart[i] = rd->n;
  int impure = 0, nSemi = 0, nBrace = 0;
  cslScanLine(s, start, rd, &impure, &nSemi, &nBrace);
  // reads of the dydt form too (the union is conservative)
  if (sbPm.line[i] != NULL && strcmp(sbPm.line[i], s)) {
    int start2, impure2 = 0, nSemi2 = 0, nBrace2 = 0;
    cslLineDef(sbPm.line[i], t, &start2);
    cslScanLine(sbPm.line[i], start2, rd, &impure2, &nSemi2, &nBrace2);
    impure = impure || impure2;
    nSemi = nSemi2 > nSemi ? nSemi2 : nSemi;
    nBrace = nBrace2 > nBrace ? nBrace2 : nBrace;
  }
  _csl.impure[i] = impure;
  _csl.def[i] = (start >= 0) ? cslId(&_csl.h, s + start, len, 1) : -1;
  // a TDDT/TJAC line may also be an ordinary assignment that reads one
  _csl.out[i] = cslLineOut(s, start, len);
  _csl.slice[i] = cslLineSlice(i, t, impure, nSemi <= 1 && nBrace == 0);
  // an individual-field write is read after the lhs() call only: dydt and
  // the Jacobian may drop it (they would read CMT for nothing)
  _csl.indField[i] = start >= 0 && cslIndField(s + start, len);
}

// Index the lines assigning each identifier
static inline void cslBuildDefLines(int n) {
  int nId = _csl.h.n;
  _csl.dlStart = (int*)rxMemRalloc(fixed, nId + 1, sizeof(int));
  for (int v = 0; v <= nId; ++v) _csl.dlStart[v] = 0;
  for (int i = 0; i < n; ++i) {
    if (_csl.def[i] >= 0) _csl.dlStart[_csl.def[i] + 1]++;
  }
  for (int v = 0; v < nId; ++v) _csl.dlStart[v + 1] += _csl.dlStart[v];
  int nDl = _csl.dlStart[nId];
  _csl.dl = (int*)rxMemRalloc(fixed, nDl > 0 ? nDl : 1, sizeof(int));
  int *fill = (int*)rxMemRalloc(fixed, nId > 0 ? nId : 1, sizeof(int));
  for (int v = 0; v < nId; ++v) fill[v] = _csl.dlStart[v];
  for (int i = 0; i < n; ++i) {
    if (_csl.def[i] >= 0) _csl.dl[fill[_csl.def[i]]++] = i;
  }
}

// Analyze the model once; _csl.ok says whether slicing may be used
static inline void cslBuild(void) {
  _csl.ok = 0;
  int n = sbPm.n;
  if (n <= 0 || sbPmDt.n != n) return;
  _csl.n = n;
  cslHashInit(&_csl.h, 1024);
  _csl.def = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.slice = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.impure = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.out = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.indField = (int*)rxMemRalloc(fixed, n, sizeof(int));
  _csl.rdStart = (int*)rxMemRalloc(fixed, n + 1, sizeof(int));
  cslFindSpans(n);
  cslVec rd = {NULL, 0, 0};
  for (int i = 0; i < n; ++i) cslBuildLine(i, &rd);
  _csl.rdStart[n] = rd.n;
  _csl.rd = rd.v;
  // every model variable gets an id, before the def-line index is sized
  _csl.nv = (int*)rxMemRalloc(fixed, NV > 0 ? NV : 1, sizeof(int));
  sbuf nm;
  sNull(&nm);
  sIni(&nm);
  for (int i = 0; i < NV; ++i) {
    sClear(&nm);
    doDot(&nm, tb.ss.line[i]);
    _csl.nv[i] = cslId(&_csl.h, nm.s, (int)strlen(nm.s), 1);
  }
  sFree(&nm);
  cslBuildDefLines(n);
  _csl.ok = 1;
}

static inline int cslIsMe(int show_ode) {
  return show_ode == ode_mexp || show_ode == ode_indLinVec;
}

static inline int cslIsDose(int show_ode) {
  return show_ode == ode_fbio || show_ode == ode_lag || show_ode == ode_rate ||
    show_ode == ode_dur || show_ode == ode_past;
}

// The one function emitting lines of type t; -1 when not a one-function type
static inline int cslOwner(int t) {
  switch (t) {
  case TF0: return ode_ini;
  case FBIO: return ode_fbio;
  case ALAG: return ode_lag;
  case RATE: return ode_rate;
  case DUR: return ode_dur;
  case PAST: return ode_past;
  case TMAT0: return ode_mexp;
  case TMATF: return ode_indLinVec;
  }
  return -1;
}

static inline int cslEmittedAssign(int show_ode, int i) {
  if (!(tb.isMexp || !cslIsMe(show_ode))) return 0;
  return !(show_ode == ode_past && strstr(sbPmDt.line[i], "_rxDelay") != NULL);
}

// A constant assignment (TINI) is a model statement when the variable is an
// lhs; otherwise it is a parameter's default value.  isLhsStateExtra: a
// constant that cmt() declared (cp <- 5; cmt(cp)).
static inline int cslEmittedIni(int show_ode, int i) {
  if (cslIsMe(show_ode) || sbPm.lProp[i] < 0) return 0;
  int lh = tb.lh[sbPm.lProp[i]];
  return lh == isLHS || lh == isLHSstr || lh == isLHSparam || lh == isLhsStateExtra;
}

static inline int cslEmittedDdt(int show_ode) {
  return !(show_ode == ode_ini || cslIsDose(show_ode) ||
           show_ode == ode_mtime || cslIsMe(show_ode));
}

// Lines that are not model statements; -1 for the other types
static inline int cslEmittedSpecial(int show_ode, int t) {
  switch (t) {
  case TEVID: return show_ode == ode_dydt || show_ode == ode_lhs;
  case TJAC: return show_ode == ode_lhs || show_ode == ode_jac;
  case TDDT: return cslEmittedDdt(show_ode);
  case PPRN: return fullPrint ? !cslIsMe(show_ode) : show_ode == ode_dydt;
  case TNONE: return 0;
  }
  return -1;
}

// Would codegen() emit line i into function show_ode?  Mirrors the switch in
// codegen(); erring towards 1 only keeps more lines.
static inline int cslEmitted(int show_ode, int i) {
  int t = sbPm.lType[i];
  int own = cslOwner(t);
  if (own >= 0) return show_ode == own;
  int sp = cslEmittedSpecial(show_ode, t);
  if (sp >= 0) return sp;
  int me = cslIsMe(show_ode);
  switch (t) {
  case TLIN: return (tb.isMexp || !me) && !cslIsDose(show_ode);
  case TMTIME: return !me;
  case TASSIGN: return cslEmittedAssign(show_ode, i);
  case TINI: return cslEmittedIni(show_ode, i);
  case TLOGIC: return tb.isMexp || !me;
  }
  return 1;
}

// Lines that are outputs of the function, whatever reads them
static inline int cslRootLine(int show_ode, int i) {
  return (show_ode == ode_dydt && _csl.out[i] == 1) ||
    (show_ode == ode_jac && _csl.out[i] == 2);
}

// An individual-field write stays in every function but dydt and the
// Jacobian; with no lhs, calc_lhs is empty and never called, so it stays there too
static inline int cslIndPinned(int show_ode, int i) {
  return _csl.indField[i] &&
    ((show_ode != ode_dydt && show_ode != ode_jac) || tb.li == 0);
}

typedef struct cslWork {
  int *keep;
  int *emit;
  int *needed;
  int *spanDone;
  cslVec lines;
  cslVec vars;
} cslWork;

static inline void cslNeedVar(cslWork *w, int v) {
  if (v < 0 || w->needed[v]) return;
  w->needed[v] = 1;
  cslVecPush(&w->vars, v);
}

static inline void cslKeepLine(cslWork *w, int i) {
  if (w->keep[i] || !w->emit[i]) return;
  w->keep[i] = 1;
  cslVecPush(&w->lines, i);
}

static inline void cslNeedName(cslWork *w, const char *name) {
  cslNeedVar(w, cslIdStr(&_csl.h, name));
}

// The C spelling of variable i (as doDot() writes it), for the roots below
static inline void cslNeedVarIdx(cslWork *w, sbuf *buf, int i) {
  sClear(buf);
  doDot(buf, tb.ss.line[i]);
  cslNeedName(w, buf->s);
}

// Does variable i reach the epilogue of show_ode?
static inline int cslEpilogueVar(int show_ode, int i) {
  switch (show_ode) {
  case ode_lhs:
    return tb.lh[i] == isLHS || tb.lh[i] == isLhsStateExtra ||
      tb.lh[i] == isLHSparam || tb.lh[i] == isLHSstr;
  case ode_mtime:
    return tb.mtime[i] == 1;
  case ode_mexp: {
    char cmt1[100];
    char cmt2[100];
    return parse_micro_constant(tb.ss.line[i], cmt1, cmt2);
  }
  case ode_indLinVec:
    return strncmp(tb.ss.line[i], "rx_indLin_", 10) == 0;
  }
  return 0;
}

// Variables the function's epilogue reads
static inline void cslEpilogueRoots(cslWork *w, int show_ode) {
  sbuf buf;
  sNull(&buf);
  sIni(&buf);
  if (show_ode == ode_ini) {
    for (int i = 0; i < tb.de.n; i++) cslNeedVarIdx(w, &buf, tb.di[i]);
  } else {
    for (int i = 0; i < NV; i++) {
      if (cslEpilogueVar(show_ode, i)) cslNeedVarIdx(w, &buf, i);
    }
  }
  sFree(&buf);
}

static inline int *cslZeros(int n) {
  int *v = (int*)rxMemRalloc(fixed, n > 0 ? n : 1, sizeof(int));
  for (int i = 0; i < n; ++i) v[i] = 0;
  return v;
}

// A kept line needs what it reads and the rest of its if/else/while chain
static inline void cslKeptLine(cslWork *w, int i) {
  for (int k = _csl.rdStart[i]; k < _csl.rdStart[i + 1]; ++k) {
    cslNeedVar(w, _csl.rd[k]);
  }
  int s = _csl.span[i];
  if (s < 0 || w->spanDone[s]) return;
  w->spanDone[s] = 1;
  for (int j = _csl.spanFirst[s]; j <= _csl.spanLast[s]; ++j) cslKeepLine(w, j);
}

// Backward closure from the roots already queued
static inline void cslClosure(cslWork *w) {
  while (w->lines.n > 0 || w->vars.n > 0) {
    if (w->lines.n > 0) {
      cslKeptLine(w, w->lines.v[--w->lines.n]);
    } else {
      int v = w->vars.v[--w->vars.n];
      for (int k = _csl.dlStart[v]; k < _csl.dlStart[v + 1]; ++k) {
        cslKeepLine(w, _csl.dl[k]);
      }
    }
  }
}

// Empty closure over the lines function show_ode emits
static inline void cslWorkInit(cslWork *w, int show_ode) {
  int n = _csl.n;
  w->keep = cslZeros(n);
  w->emit = (int*)rxMemRalloc(fixed, n, sizeof(int));
  w->needed = cslZeros(_csl.h.n);
  w->spanDone = cslZeros(_csl.nSpan);
  w->lines = (cslVec){NULL, 0, 0};
  w->vars = (cslVec){NULL, 0, 0};
  for (int i = 0; i < n; ++i) w->emit[i] = cslEmitted(show_ode, i);
}

// Fill _cslKeep for function show_ode (NULL when slicing is off)
static inline void cslForFunction(int show_ode) {
  _cslKeep = NULL;
  if (_cslLevel < 1 || !_csl.ok) return;
  if (ode_is_es_dcode(show_ode) || show_ode == ode_printaux) return;
  if (_cslKeepFor == show_ode && _cslKeepSaved != NULL) {
    _cslKeep = _cslKeepSaved;
    return;
  }
  int n = _csl.n;
  cslWork w;
  cslWorkInit(&w, show_ode);
  for (int i = 0; i < n; ++i) {
    if (w.emit[i] && (!_csl.slice[i] || cslRootLine(show_ode, i) ||
                      cslIndPinned(show_ode, i))) {
      cslKeepLine(&w, i);
    }
  }
  cslEpilogueRoots(&w, show_ode);
  cslClosure(&w);
  // lines this function does not emit are left to the codegen() switch
  for (int i = 0; i < n; ++i) {
    if (!w.emit[i]) w.keep[i] = 1;
  }
  _cslKeep = w.keep;
  _cslKeepSaved = w.keep;
  _cslKeepFor = show_ode;
}

// The variables line i assigns and reads
static inline void cslMarkLine(int i, int *idf) {
  if (_csl.def[i] >= 0) idf[_csl.def[i]] = 1;
  for (int k = _csl.rdStart[i]; k < _csl.rdStart[i + 1]; ++k) idf[_csl.rd[k]] = 1;
}

// The model variables C text not from a model line names (event-sensitivity code)
static inline void cslMarkText(const char *s, int *idf) {
  if (s == NULL) return;
  int pos = 0, len = 0, k;
  while ((k = pkTimeNextId(s, &pos, &len)) >= 0) {
    if (!cslIsMember(s, k)) {
      int v = cslId(&_csl.h, s + k, len, 0);
      if (v >= 0) idf[v] = 1;
    }
  }
}

// Does idf name _SYNC_simeps_/_SYNC_simeta_ (header macros assigning every
// parameter)?
static inline int cslIdsSync(const int *idf) {
  int se = cslIdStr(&_csl.h, "_SYNC_simeps_"), so = cslIdStr(&_csl.h, "_SYNC_simeta_");
  return (se >= 0 && idf[se]) || (so >= 0 && idf[so]);
}

// Does idf name CMT through a macro (_CMT, or the other spellings
// rxode2_model_shared.h defines as CMT)?
static inline int cslIdsCmt(const int *idf) {
  static const char *alias[] = {"_CMT", "cmt", "Cmt", "cMt", "cmT", "CMt", "CmT", "cMT"};
  for (int k = 0; k < 8; ++k) {
    int v = cslIdStr(&_csl.h, alias[k]);
    if (v >= 0 && idf[v]) return 1;
  }
  return 0;
}

// The model variables of the identifiers in idf, with those the header macros
// name: every parameter for _SYNC_sim*, CMT for its aliases
static inline int *cslUseOfIds(const int *idf) {
  int *use = cslZeros(NV);
  int sync = cslIdsSync(idf);
  int cmt = cslIdsCmt(idf) ? cslIdStr(&_csl.h, "CMT") : -1;
  for (int i = 0; i < NV; ++i) {
    int v = _csl.nv[i];
    use[i] = (v >= 0 && (idf[v] || v == cmt)) ||
      (sync && !(tb.lh[i] > 0 && tb.lh[i] != isLHSparam));
  }
  return use;
}

// Forget everything from the previous model (its R_alloc memory is gone)
static inline void cslReset(void) {
  _cslKeep = NULL;
  _cslKeepFor = -1;
  _cslKeepSaved = NULL;
  _cgUse = NULL;
  _cslLevel = 0;
  _csl.ok = 0;
  _cslImpure.cap = 0;
  _cslImpure.n = 0;
}

SEXP getRxode2FullOpt(void);

// Read the impure call names into _cslImpure (left empty when they cannot be
// read) and return the slicing level (0 when slicing is off)
static inline int cslLoadInfo(void) {
  rxProtectGuard;
  SEXP info = rxP(getRxode2FullOpt());
  if (TYPEOF(info) != VECSXP || Rf_length(info) < 2) {
    rxUPAll();
    return 0;
  }
  int level = Rf_asInteger(VECTOR_ELT(info, 0));
  SEXP imp = VECTOR_ELT(info, 1);
  if (TYPEOF(imp) != STRSXP) {
    rxUPAll();
    return 0;
  }
  int ni = Rf_length(imp);
  int cap = 64;
  while (cap < 4 * (ni + 1)) cap *= 2;
  cslHashInit(&_cslImpure, cap);
  for (int i = 0; i < ni; ++i) {
    const char *c = CHAR(STRING_ELT(imp, i));
    cslId(&_cslImpure, c, (int)strlen(c), 1);
  }
  rxUPAll();
  return (level == NA_INTEGER || level < 1) ? 0 : level;
}

// Read the level and the impure call names, then analyze the parsed model
static inline void cslSetup(void) {
  cslReset();
  int level = cslLoadInfo();
  // built at every level: it also gives each function the variables it names
  cslBuild();
  if (_csl.ok && level >= 1) _cslLevel = level;
}

// Is c an identifier character?
static inline int cslIdChar(char c) {
  return isalnum((unsigned char)c) || c == '_' || c == '.';
}

// Does p start an identifier in s (not inside a longer name or after a dot)?
static inline int cslIdStartAt(const char *s, const char *p) {
  return p == s || !cslIdChar(p[-1]);
}

// Does s call transit() (_transit3P(/_transit4P()?
static inline int cslLineReadsTransit(const char *s) {
  for (const char *p = strstr(s, "_transit"); p != NULL; p = strstr(p + 1, "_transit")) {
    if (cslIdStartAt(s, p) && isdigit((unsigned char)p[8])) return 1;
  }
  return 0;
}

// Does s call a dose-history macro: dosenum(), transit(), or _tad, _tafd,
// _tlast, _tfirst, _dose or _podo, optionally with On, then one or two of 0/1,
// then '('?
static inline int cslLineReadsDoseHist(const char *s) {
  static const char *fn[] = {"_tad", "_tafd", "_tlast", "_tfirst", "_dose", "_podo", NULL};
  if (strstr(s, ".dosenum)") != NULL || cslLineReadsTransit(s)) return 1;
  for (int k = 0; fn[k] != NULL; ++k) {
    size_t n = strlen(fn[k]);
    for (const char *p = strstr(s, fn[k]); p != NULL; p = strstr(p + 1, fn[k])) {
      const char *q = p + n;
      if (!strncmp(q, "On", 2)) q += 2;
      if (!cslIdStartAt(s, p) || (*q != '0' && *q != '1')) continue;
      ++q;
      if (*q == '0' || *q == '1') ++q;
      if (*q == '(') return 1;
    }
  }
  return 0;
}

// Does s call lag(), lead(), diff(), first() or last() (or a 0 form) of a
// variable, emitted as <fn>_<variable>(?
static inline int cslLineReadsRecord(const char *s) {
  static const char *fn[] = {"lag_", "lag0_", "lead_", "lead0_", "diff_", "diff0_",
                             "first_", "last_", NULL};
  for (int k = 0; fn[k] != NULL; ++k) {
    size_t n = strlen(fn[k]);
    for (const char *p = strstr(s, fn[k]); p != NULL; p = strstr(p + 1, fn[k])) {
      const char *q = p + n;
      while (cslIdChar(*q)) ++q;
      if (cslIdStartAt(s, p) && q > p + n && *q == '(') return 1;
    }
  }
  return 0;
}

// Does s read amt?
static inline int cslLineReadsAmt(const char *s) {
  for (const char *p = strstr(s, "amt"); p != NULL; p = strstr(p + 1, "amt")) {
    if (cslIdStartAt(s, p) && !cslIdChar(p[3])) return 1;
  }
  return 0;
}

// Does generated line s read what changes as the solve passes the records, so
// that a function of it differs between the sort and the record's data time:
// the dose history (tad(), tafd(), tlast(), tfirst(), dose(), podo() and their
// 0 forms, dosenum()), another record (lag(), lead(), diff(), first(), last()
// and their 0 forms, of any variable) or amt (read through the dose counter)?
static inline int cslLineReadsHistory(const char *s) {
  return cslLineReadsDoseHist(s) || cslLineReadsRecord(s) || cslLineReadsAmt(s);
}

// Can model line i give a different value at a record's data time than at the
// sort: impure, linCmt() (reads states), an if/else, or cslLineReadsHistory()?
static inline int cslLineMayMove(int i) {
  if (_csl.impure[i] || sbPm.lType[i] == TLOGIC) return 1;
  if (strstr(sbPmDt.line[i], "linCmt(") != NULL || cslLineReadsHistory(sbPmDt.line[i])) return 1;
  return sbPm.line[i] != NULL && cslLineReadsHistory(sbPm.line[i]);
}

// Do the lines of type t (owned by one function, such as ALAG) depend on an ODE
// state, or on a line that calls linCmt() or something impure, which may read
// one, or on what changes from record to record (cslLineReadsHistory(), or an
// if/else, whose unassigned branch keeps the previous record's value)?  States
// reach the generated functions through their preludes, so a model line reads
// a state by name and no model line assigns it.
static inline int cslTypeReadsState(int t) {
  int own = cslOwner(t);
  if (own < 0) return 1;
  cslWork w;
  cslWorkInit(&w, own);
  for (int i = 0; i < _csl.n; ++i) {
    if (sbPm.lType[i] == t) cslKeepLine(&w, i);
  }
  cslClosure(&w);
  for (int i = 0; i < _csl.n; ++i) {
    // linCmt() reads the states of the linear compartments
    if (w.keep[i] && cslLineMayMove(i)) return 1;
  }
  sbuf buf;
  sNull(&buf);
  sIni(&buf);
  int ret = 0;
  for (int i = 0; i < tb.de.n && !ret; i++) {
    sClear(&buf);
    doDot(&buf, tb.ss.line[tb.di[i]]);
    int v = cslIdStr(&_csl.h, buf.s);
    ret = v >= 0 && w.needed[v];
  }
  if (t == FBIO && tb.linCmt) {
    // the compartments of linCmt() are not in tb.de yet
    static const char *lin[] = {"depot", "central", "peripheral1", "peripheral2"};
    for (int i = 0; i < 4 && !ret; i++) {
      int v = cslIdStr(&_csl.h, lin[i]);
      ret = v >= 0 && w.needed[v];
    }
  }
  sFree(&buf);
  return ret;
}

// Do the parsed model's lines of type t (ALAG, FBIO) read an ODE state or the dose
// history (or call something impure)?  1 when the model or the impure names cannot
// be read.
static inline int cslPropReadsState(int t) {
  cslReset();
  cslLoadInfo();
  // without the impure names a random draw or linCmt() would look pure
  if (_cslImpure.cap == 0) return 1;
  cslBuild();
  int ret = _csl.ok ? cslTypeReadsState(t) : 1;
  cslReset();
  return ret;
}

// elementary math and the protected forms the translator writes it with
static inline int cslIsMath(const char *s, int len) {
  static const char *math[] = {"exp", "log", "sqrt", "pow", "fabs", "log1p", "expm1", "log10", "log2",
                               "Rx_pow", "Rx_pow_di", "R_pow", "R_pow_di", "_safe_log", "_safe_sqrt",
                               "_as_zero", "_safe_zero", "_div0", "if", NULL};
  for (int f = 0; math[f] != NULL; f++) {
    if ((int)strlen(math[f]) == len && !strncmp(s, math[f], len)) return 1;
  }
  return 0;
}

// Is the identifier s[k .. k+len) a call to a record-history function
// (lag/lead/diff/first/last and their 0 forms) that codegen spells
// <fun>_<var>[1](...)?
static inline int cslIsHistCall(const char *s, int k, int len) {
  static const char *pre[] = {"lag_", "lag0_", "lead_", "lead0_", "diff_", "diff0_",
                              "first_", "last_"};
  int m = k + len;
  while (s[m] == ' ' || s[m] == '\t') m++;
  if (s[m] != '(') return 0;
  for (int p = 0; p < (int)(sizeof(pre) / sizeof(pre[0])); ++p) {
    int n = (int)strlen(pre[p]);
    if (len > n && !strncmp(s + k, pre[p], n)) return 1;
  }
  return 0;
}

// the row a rate() / dur() line assigns: _rate[__DDTn__] = ...
static inline int cslIsDoseRow(const char *s, int len) {
  return !strncmp(s, "__DDT", 5) || (len == 5 && !strncmp(s, "_rate", 5)) ||
    (len == 4 && !strncmp(s, "_dur", 4));
}

// whether the identifier s (len characters; call: followed by `(`) is math, or
// names a parameter or a model variable (`known`)
static inline int cslIdOfParams(const char *s, int len, int call, const int *known) {
  if (call) return cslIsMath(s, len);
  if (cslIsKeyword(s, len) || cslIsDoseRow(s, len)) return 1;
  int v = cslId(&_csl.h, s, len, 0);
  return v >= 0 && known[v];
}

static inline int cslLineOfParams(int i, const int *known) {
  const char *s = sbPm.line[i];
  int k = 0;
  while (s[k] != '\0') {
    int j = pkTimeSkipLiteral(s, k);
    if (j != k) { k = j; continue; }
    if (!pkTimeIdStart(s[k])) { k++; continue; }
    j = k;
    while (pkTimeIdChar(s[j])) j++;
    int m = j;
    while (s[m] == ' ' || s[m] == '\t') m++;
    if (!cslIdOfParams(s + k, j - k, s[m] == '(', known)) return 0;
    k = j;
  }
  return 1;
}

// the ids of the parameters and of the variables a model line assigns
static inline int *cslKnownIds(void) {
  int *known = cslZeros(_csl.h.n);
  for (int i = 0; i < NV; ++i) {
    if (!(tb.lh[i] > 0 && tb.lh[i] != isLHSparam)) known[_csl.nv[i]] = 1;
  }
  for (int i = 0; i < _csl.n; ++i) {
    if (_csl.def[i] >= 0) known[_csl.def[i]] = 1;
  }
  return known;
}

// do the lines of type t, with what they are computed from, read only those?
static inline int cslTypeOfParams(int t, const int *known) {
  cslWork w;
  cslWorkInit(&w, cslOwner(t));
  for (int i = 0; i < _csl.n; ++i) {
    if (sbPm.lType[i] == t) cslKeepLine(&w, i);
  }
  cslClosure(&w);
  for (int i = 0; i < _csl.n; ++i) {
    if (w.keep[i] && !cslLineOfParams(i, known)) return 0;
  }
  return 1;
}

// Are the rate() and dur() lines functions of the parameters only?
static inline int cslModeledOfParams(void) {
  if (cslPropReadsState(RATE) || cslPropReadsState(DUR)) return 0;
  cslReset();
  cslLoadInfo();
  cslBuild();
  if (!_csl.ok) return 0;
  int *known = cslKnownIds();
  int ret = cslTypeOfParams(RATE, known) && cslTypeOfParams(DUR, known);
  cslReset();
  return ret;
}

static inline int cslLineReadsHist(const char *s) {
  if (s == NULL) return 0;
  int pos = 0, len = 0, k;
  while ((k = pkTimeNextId(s, &pos, &len)) >= 0) {
    if (!cslIsMember(s, k) && cslIsHistCall(s, k, len)) return 1;
  }
  return 0;
}

static const char *linCmtSolveCall(const char *line);

// just past the call whose name starts at s
static inline const char *cslCallEnd(const char *s) {
  int depth = 0;
  for (; *s != '\0'; ++s) {
    if (*s == '(') depth++;
    else if (*s == ')' && --depth == 0) return s + 1;
  }
  return s;
}

// Do all row solves of the model make the same linCmt() call?
static inline int cslLinCmtOneCall(void) {
  const char *first = NULL;
  size_t n = 0;
  for (int i = 0; i < _csl.n; ++i) {
    for (const char *c = linCmtSolveCall(sbPm.line[i]); c != NULL; c = linCmtSolveCall(cslCallEnd(c))) {
      if (first == NULL) {
        first = c;
        n = cslCallEnd(c) - c;
      } else if ((size_t)(cslCallEnd(c) - c) != n || strncmp(c, first, n)) {
        return 0;
      }
    }
  }
  return 1;
}

// does s call something impure other than linCmt()?
static inline int cslImpureBesidesLinCmt(const char *s) {
  int pos = 0, len = 0, k;
  while ((k = pkTimeNextId(s, &pos, &len)) >= 0) {
    int m = k + len;
    while (s[m] == ' ' || s[m] == '\t') m++;
    if (s[m] != '(' || strncmp(s + k, "linCmt", 6) == 0) continue;
    if (cslIsImpureCall(s + k, len) || cslIsImpureUdf(s, k, len, m)) return 1;
  }
  return 0;
}

// The variable line i assigns, also when its type is not sliced (def is -1
// there, as for the lines calling linCmt()); -1 when it assigns none
static inline int cslAssigned(int i) {
  int start = -1;
  int len = pkTimeLhs(sbPmDt.line[i], &start);
  return len > 0 ? cslId(&_csl.h, sbPmDt.line[i] + start, len, 0) : -1;
}

// A line that is kept only because it calls linCmt(), when every row solve is
// the same call: the hoisted copy (codegen.c) makes it on every row, so the
// condition around this one does not change the amounts and only the call's
// arguments are read.  Returns 0 for any other line
static inline int cslLinCmtArgsOnly(cslWork *w, int i) {
  const char *s = sbPm.line[i];
  int start = -1;
  int len0 = pkTimeLhs(sbPmDt.line[i], &start);
  if (s == NULL || cslLineOut(sbPmDt.line[i], start, len0) || cslImpureBesidesLinCmt(s)) return 0;
  const char *c = strstr(s, "linCmt");
  if (c == NULL) return 0;
  for (; c != NULL; c = strstr(cslCallEnd(c), "linCmt")) {
    const char *end = cslCallEnd(c);
    int pos = 0, len = 0, k;
    while ((k = pkTimeNextId(c, &pos, &len)) >= 0 && c + k < end) {
      cslNeedVar(w, cslId(&_csl.h, c + k, len, 0));
    }
  }
  return 1;
}

// Keep in full each line taken for its arguments only whose assigned variable
// the closure needs
static inline void cslLinCmtAssignedUses(cslWork *w, const int *argsOnly) {
  int again = 1;
  while (again) {
    cslClosure(w);
    again = 0;
    for (int i = 0; i < _csl.n; ++i) {
      int v = argsOnly[i] && !w->keep[i] ? cslAssigned(i) : -1;
      if (v >= 0 && w->needed[v]) {
        cslKeepLine(w, i);
        again = 1;
      }
    }
  }
}

// The closure of the lines d/dt() depends on.  0 when the model or the impure
// names cannot be read.  cslReset() frees it.  solveUses: of what changes the
// solve between records
static inline int cslDdtWork(cslWork *w, int solveUses) {
  cslReset();
  cslLoadInfo();
  if (_cslImpure.cap == 0) return 0;
  cslBuild();
  if (!_csl.ok) return 0;
  cslWorkInit(w, ode_dydt);
  const int oneCall = solveUses && cslLinCmtOneCall();
  int *argsOnly = cslZeros(_csl.n);
  for (int i = 0; i < _csl.n; ++i) {
    if (!w->emit[i] || (_csl.slice[i] && !cslRootLine(ode_dydt, i))) continue;
    if (oneCall && cslLinCmtArgsOnly(w, i)) argsOnly[i] = 1;
    else cslKeepLine(w, i);
  }
  cslLinCmtAssignedUses(w, argsOnly);
  return 1;
}

// Does a line d/dt() depends on read a record-history function?  Its value
// then steps at every record.  1 when the model cannot be read.
static inline int cslDdtReadsHist(void) {
  cslWork w;
  int ret = !cslDdtWork(&w, 0);
  for (int i = 0; !ret && i < _csl.n; ++i) {
    ret = w.keep[i] && cslLineReadsHist(sbPm.line[i]);
  }
  cslReset();
  return ret;
}

// Add the reads of the dose modifiers that act during an infusion: rate(),
// dur(), f(), each in its own function, and of past()
static inline void cslDoseUses(int *needed) {
  static const int types[] = {RATE, DUR, FBIO, PAST};
  for (int k = 0; k < 4; ++k) {
    cslWork w;
    cslWorkInit(&w, cslOwner(types[k]));
    for (int i = 0; i < _csl.n; ++i) {
      if (sbPm.lType[i] == types[k]) cslKeepLine(&w, i);
    }
    cslClosure(&w);
    for (int v = 0; v < _csl.h.n; ++v) needed[v] |= w.needed[v];
  }
}

// use[i]: does variable i change the solve between records?  All of them when
// the model cannot be read or locates threshold crossings, none without d/dt()
static inline void cslSolveUses(int *use) {
  cslWork w;
  const int ok = tb.de.n > 0 && tb.nCross == 0 && cslDdtWork(&w, 1);
  if (ok) cslDoseUses(w.needed);
  // as for the loads of a function, with what the header macros name (_CMT)
  const int *read = ok ? cslUseOfIds(w.needed) : NULL;
  for (int i = 0; i < NV; ++i) {
    use[i] = ok ? read[i] : tb.de.n > 0;
  }
  cslReset();
}

#endif // __CODEGENSLICE_H__
