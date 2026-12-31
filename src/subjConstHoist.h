// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
// Subject-level parts of the lines computed at every call.
//
// A d/dt(), Jacobian or lhs line that reads a state still holds parts that
// read only subject-level values, as km^g in cp^g/(km^g + cp^g).  Those with a
// call of a costly pure function are kept in the block of the subject-level
// lines (subjConst.h) too: the call itself, or a quotient around it.  Not a
// product or a sum, as the compiler may fuse a product with the sum around it
// and moving one could then change the last bit; and not a plain quotient
// (cl/v), which costs no more than testing and loading its value.  The parts
// are found in the generated C text, whose expressions scParseLine() reads; a
// line it does not understand is left as it is.
#ifndef __SUBJCONSTHOIST_H__
#define __SUBJCONSTHOIST_H__

#include "../inst/include/rxMemAlloc.h"

#define scHMax 4096    // parts kept per model
#define scHDepth 200   // nesting read

typedef struct {
  int a, b;       // text [a, b)
  int kid, next;  // first child and next sibling, -1 = none
  int cst;        // reads only subject-level values and numbers
  int sym;        // reads at least one of them
  int root;       // 2 a costly call, 1 a quotient, 0 anything else
} scNodeT;

typedef struct {
  int a, len;     // the part, in scHoist.txt
  int unit;       // the unit that computes it (its first line)
  int born;       // last unit assigning a value it reads
  int leaf0, leafN;
} scHItemT;

typedef struct {
  int n, alloc;
  scHItemT *it;
  sbuf txt;
  int txtOn;
  int nRef, refAlloc;
  int *refUnit;   // unit u uses part refIt, in unit order
  int *refIt;
  int *hash;      // open addressing over the parts' text, item + 1
  int nSym;       // slots of the name table
  int *symAt;     // symbol + 1
  char **symNm;
} scHoistT;

static scHoistT scHoist = {0};

// parse state
typedef struct {
  const char *s;
  int p, bad, depth;
  int n, alloc;
  scNodeT *nd;
} scParT;

static inline unsigned int scHashStr(const char *s, int len) {
  unsigned int h = 2166136261u;
  for (int i = 0; i < len; ++i) h = (h ^ (unsigned char)s[i]) * 16777619u;
  return h;
}

static inline void scHoistFree(void) {
  R_Free(scHoist.it);
  R_Free(scHoist.refUnit);
  R_Free(scHoist.refIt);
  R_Free(scHoist.hash);
  R_Free(scHoist.symAt);
  if (scHoist.symNm != NULL) {
    for (int i = 0; i < scHoist.nSym; ++i) R_Free(scHoist.symNm[i]);
  }
  R_Free(scHoist.symNm);
  if (scHoist.txtOn) sFree(&scHoist.txt);
  memset(&scHoist, 0, sizeof(scHoist));
}

// The C names of the model's symbols.
static inline void scHoistNames(void) {
  int cap = 64;
  while (cap < 4 * (NV + 1)) cap *= 2;
  scHoist.nSym = cap;
  scHoist.symAt = rxMemTag(fixed, R_Calloc(cap, int));
  scHoist.symNm = rxMemTag(fixed, R_Calloc(cap, char *));
  sbuf nm = {0};
  sIni(&nm);
  for (int k = 0; k < NV; ++k) {
    sClear(&nm);
    doDot(&nm, tb.ss.line[k]);
    int len = (int)strlen(nm.s);
    unsigned int h = scHashStr(nm.s, len) & (unsigned int)(cap - 1);
    while (scHoist.symAt[h] && strcmp(scHoist.symNm[h], nm.s)) h = (h + 1) & (unsigned int)(cap - 1);
    if (scHoist.symAt[h]) {
      scHoist.symAt[h] = -1; // two symbols with one C name: neither is used
      continue;
    }
    scHoist.symAt[h] = k + 1;
    scHoist.symNm[h] = rxMemTag(fixed, R_Calloc(len + 1, char));
    memcpy(scHoist.symNm[h], nm.s, len + 1);
  }
  sFree(&nm);
}

static inline int scHoistSym(const char *s, int len) {
  if (scHoist.nSym == 0) return -1;
  unsigned int m = (unsigned int)(scHoist.nSym - 1), h = scHashStr(s, len) & m;
  while (scHoist.symAt[h]) {
    const char *k = scHoist.symNm[h];
    if ((int)strlen(k) == len && !strncmp(k, s, len)) return scHoist.symAt[h] - 1;
    h = (h + 1) & m;
  }
  return -1;
}

static inline int scInList(const char **l, const char *s, int len) {
  for (; *l != NULL; ++l) {
    if ((int)strlen(*l) == len && !strncmp(*l, s, len)) return 1;
  }
  return 0;
}

// Pure functions: 2 = costly enough to keep, 1 = only as part of something else.
static inline int scPureCall(const char *s, int len) {
  static const char *costly[] = {"exp", "_safe_log", "log", "log10", "log2", "log1p", "expm1", "sqrt",
    "Rx_pow", "R_pow", "pow", "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", NULL};
  static const char *cheap[] = {"_div0", "fabs", "Rx_pow_di", NULL};
  return scInList(costly, s, len) ? 2 : scInList(cheap, s, len) ? 1 : 0;
}

static inline int scPeek(scParT *P) {
  while (isspace((unsigned char)P->s[P->p])) P->p++;
  return (unsigned char)P->s[P->p];
}

static inline int scNode(scParT *P, int a) {
  if (P->n == P->alloc) {
    P->alloc = P->alloc ? 2 * P->alloc : 256;
    P->nd = rxMemTag(fixed, R_Realloc(P->nd, P->alloc, scNodeT));
  }
  scNodeT x = {a, a, -1, -1, 1, 0, 0};
  P->nd[P->n] = x;
  return P->n++;
}

// make k a child of node i
static inline void scKid(scParT *P, int i, int k) {
  if (k < 0) return;
  P->nd[k].next = P->nd[i].kid;
  P->nd[i].kid = k;
  P->nd[i].cst &= P->nd[k].cst;
  P->nd[i].sym |= P->nd[k].sym;
}

static int scTernary(scParT *P);

static inline int scIdEnd(const char *s, int p) {
  while (isalnum((unsigned char)s[p]) || s[p] == '_') p++;
  return p;
}

// The arguments of a call, or an index: up to the closing character.
static inline void scArgs(scParT *P, int i, int close) {
  if (scPeek(P) == close) {
    P->p++;
    return;
  }
  while (!P->bad) {
    scKid(P, i, scTernary(P));
    int c = scPeek(P);
    P->p++;
    if (c == close) return;
    if (c != ',') P->bad = 1;
  }
}

// an identifier, call or indexed value; the caller's test decides what holds for the subject
static int scName(scParT *P) {
  int i = scNode(P, P->p), a = P->p;
  P->p = scIdEnd(P->s, a);
  int len = P->p - a;
  if (scPeek(P) == '(') {
    int k = scPureCall(P->s + a, len);
    P->p++;
    scArgs(P, i, ')');
    if (k == 0) P->nd[i].cst = 0;
    P->nd[i].root = (k == 2) ? 2 : 0;
  } else {
    P->nd[i].sym = 1;
    P->nd[i].cst = -1; // a plain name: scHoistCst() looks it up
  }
  while (!P->bad && scPeek(P) == '[') {
    P->p++;
    scArgs(P, i, ']');
    P->nd[i].cst = 0;
  }
  P->nd[i].b = P->p;
  return i;
}

static inline int scNumber(scParT *P) {
  int i = scNode(P, P->p);
  const char *s = P->s;
  int p = P->p + 1;
  while (isalnum((unsigned char)s[p]) || s[p] == '.' ||
         ((s[p] == '+' || s[p] == '-') && (s[p - 1] == 'e' || s[p - 1] == 'E'))) p++;
  P->nd[i].b = P->p = p;
  return i;
}

static int scUnary(scParT *P);

static int scParen(scParT *P) {
  int i = scNode(P, P->p);
  P->p++;
  int c = scPeek(P);
  if (!strncmp(P->s + P->p, "double)", 7) || !strncmp(P->s + P->p, "int)", 4)) { // a cast
    P->p += (c == 'd') ? 7 : 4;
    scKid(P, i, scUnary(P));
    P->nd[i].cst = 0;
  } else {
    scKid(P, i, scTernary(P));
    if (scPeek(P) != ')') P->bad = 1;
    else P->p++;
  }
  P->nd[i].b = P->p;
  return i;
}

static int scUnary(scParT *P) {
  int c = scPeek(P);
  if (P->bad || ++P->depth > scHDepth) {
    P->bad = 1;
    return -1;
  }
  int r = -1;
  if (c == '-' || c == '+' || c == '!') {
    int i = scNode(P, P->p);
    P->p++;
    scKid(P, i, scUnary(P));
    P->nd[i].b = P->p;
    r = i;
  } else if (c == '(') {
    r = scParen(P);
  } else if (isdigit(c) || c == '.') {
    r = scNumber(P);
  } else if (isalpha(c) || c == '_') {
    r = scName(P);
  } else {
    P->bad = 1; // a string, an address, ...
  }
  P->depth--;
  return r;
}

// The binary operators of a generated line; a two-character one comes before
// the one it starts with, and ++, -- and -> (prec 0) end the expression.
typedef struct {
  const char *op;
  int prec;
} scBinOpT;
static const scBinOpT scBinOps[] = {
    {"++", 0}, {"--", 0}, {"->", 0}, {"<=", 4}, {">=", 4}, {"==", 3}, {"!=", 3}, {"&&", 2}, {"||", 1},
    {"*", 6},  {"/", 6},  {"%", 6},  {"+", 5},  {"-", 5},  {"<", 4},  {">", 4},  {NULL, 0}};

// Precedence of the binary operator at the position (0: none), and its length.
static inline int scBinPrec(scParT *P, int *len) {
  *len = 1;
  if (!scPeek(P)) return 0;
  for (const scBinOpT *o = scBinOps; o->op != NULL; ++o) {
    *len = (int)strlen(o->op);
    if (!strncmp(P->s + P->p, o->op, *len)) return o->prec;
  }
  return 0;
}

static int scBinary(scParT *P, int prec) {
  int l = scUnary(P), len, q;
  while (!P->bad && (q = scBinPrec(P, &len)) >= prec && q > 0) {
    int op = P->s[P->p];
    P->p += len;
    int r = scBinary(P, q + 1);
    if (P->bad) break;
    int i = scNode(P, P->nd[l].a);
    scKid(P, i, l);
    scKid(P, i, r);
    P->nd[i].b = P->nd[r].b;
    // a comparison is an int; C's int division never appears (a denominator is _div0())
    P->nd[i].root = (op == '/' && !strncmp(P->s + P->nd[r].a, "_div0(", 6)) ? 1 : 0;
    l = i;
  }
  return l;
}

static int scTernary(scParT *P) {
  if (P->bad || ++P->depth > scHDepth) {
    P->bad = 1;
    return -1;
  }
  int c = scBinary(P, 1);
  if (!P->bad && scPeek(P) == '?') {
    int i = scNode(P, P->nd[c].a);
    scKid(P, i, c);
    P->p++;
    scKid(P, i, scTernary(P));
    if (scPeek(P) != ':') P->bad = 1;
    else P->p++;
    int e = scTernary(P);
    scKid(P, i, e);
    if (!P->bad) {
      P->nd[i].b = P->nd[e].b;
      P->nd[i].cst = 0;
    }
    c = i;
  }
  P->depth--;
  return c;
}

// Position of the = of the assignment a line starts with, or -1.
static inline int scAssignAt(const char *s) {
  int d = 0, p = 0;
  for (; s[p] && (s[p] != '=' || d != 0); ++p) {
    if (strchr("\";{", s[p])) return -1;
    if (strchr("([", s[p])) d++;
    if (strchr(")]", s[p])) d--;
  }
  return (s[p] == '=' && s[p + 1] != '=') ? p : -1;
}

// Parse the right-hand side of the one assignment of a line: its node, or -1.
static inline int scParseLine(scParT *P, const char *s) {
  P->s = s;
  P->p = P->bad = P->depth = P->n = 0;
  int p = scAssignAt(s);
  if (p < 0) return -1;
  P->p = p + 1;
  int r = scTernary(P);
  if (P->bad || scPeek(P) != ';') return -1;
  P->p++;
  return scPeek(P) == 0 ? r : -1;
}

static inline int scHoistable(int type) {
  return type == TASSIGN || type == TDDT || type == TJAC;
}

static inline unsigned int scHoistSlot(const char *s, int len, int born) {
  unsigned int m = 4 * scHMax - 1, h = (scHashStr(s, len) + 31u * (unsigned int)(born + 1)) & m;
  while (scHoist.hash[h]) {
    scHItemT *x = &scHoist.it[scHoist.hash[h] - 1];
    if (x->born == born && x->len == len && !strncmp(scHoist.txt.s + x->a, s, len)) break;
    h = (h + 1) & m;
  }
  return h;
}

// the first reference of unit u, or where it would be
static inline int scHoistRef0(int u) {
  int lo = 0, hi = scHoist.nRef;
  while (lo < hi) {
    int mid = (lo + hi) / 2;
    if (scHoist.refUnit[mid] < u) lo = mid + 1; else hi = mid;
  }
  return lo;
}

// the part of unit u with this text, -1 when it has none
static inline int scHoistFind(int u, const char *s, int len) {
  int lo = scHoistRef0(u);
  for (; lo < scHoist.nRef && scHoist.refUnit[lo] == u; ++lo) {
    scHItemT *x = &scHoist.it[scHoist.refIt[lo]];
    if (x->len == len && !strncmp(scHoist.txt.s + x->a, s, len)) return scHoist.refIt[lo];
  }
  return -1;
}

static inline int scHoistAny(int u) {
  int lo = scHoistRef0(u);
  return lo < scHoist.nRef && scHoist.refUnit[lo] == u;
}

static inline int scHoistNew(const char *s, int len, int u, int born) {
  if (scHoist.n == scHoist.alloc) {
    scHoist.alloc = scHoist.alloc ? 2 * scHoist.alloc : 32;
    scHoist.it = rxMemTag(fixed, R_Realloc(scHoist.it, scHoist.alloc, scHItemT));
  }
  scHItemT x = {scHoist.txt.o, len, u, born, 0, 0};
  sAppend(&scHoist.txt, "%.*s", len, s);
  scHoist.it[scHoist.n] = x;
  return scHoist.n++;
}

static inline void scHoistRef(int u, int k) {
  if (scHoist.nRef == scHoist.refAlloc) {
    scHoist.refAlloc = scHoist.refAlloc ? 2 * scHoist.refAlloc : 64;
    scHoist.refUnit = rxMemTag(fixed, R_Realloc(scHoist.refUnit, scHoist.refAlloc, int));
    scHoist.refIt = rxMemTag(fixed, R_Realloc(scHoist.refIt, scHoist.refAlloc, int));
  }
  scHoist.refUnit[scHoist.nRef] = u;
  scHoist.refIt[scHoist.nRef++] = k;
}

#endif // __SUBJCONSTHOIST_H__
