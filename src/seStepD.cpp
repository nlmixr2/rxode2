/*
 * seStepD.cpp -- drop symengine's step-function derivatives in C (#2761).
 *
 * The C form of
 *
 *   .rxZeroProp(eval(parse(text = paste0("quote({", .rxSubsTupleExpand(txt, TRUE), "})"))))
 *
 * (R/symengine.R) for the .rxUnXi()'d text .rxSEhasStepD() flags; it builds
 * the same R call tree without parse().  A comparison is locally constant and
 * ifelse(c, a, b) does not change with c, so:
 *
 *  - Subs(Derivative(rxLt(...), ...), v, w) (any .rxSEstepFun) -> 0
 *  - Subs(Derivative(ifelse(c, ...), vars), v, w) with c in vars, or more
 *    than one var -> 0
 *  - Subs(Derivative(ifelse(C, x, B), x), v, w) with C and B free of _xi_
 *    -> ifelse(C, 1, 0) (ifelse(C, 0, 1) for the other branch)
 *  - any other tuple Subs(F, (v1, v2), (w1, w2)) becomes the nested
 *    Subs(Subs(F, (v1), (w1)), (v2), (w2))
 *
 * and the zero terms that leave are folded bottom up as .rxZeroProp() does:
 * 0*a, a*0, 0/a -> 0; a+0, a-0, 0+a -> a; 0-a -> -a; (0), -0, +0 -> 0.
 *
 * Anything else R's parser would read differently (a reserved word, a tuple
 * outside a Subs(), a newline, a character the symengine printer never
 * writes) returns NULL and the R rewrite runs instead.  All memory is R's, so an R error
 * leaks nothing.
 */
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>
#include <string.h>
#include <limits.h>
#include "rxProtect.h"

namespace {

enum sdKind { SD_NUM, SD_SYM, SD_CALL, SD_PAREN, SD_TUPLE, SD_POW, SD_UN, SD_CHAIN };

/* One parse-tree node; kids are linked through sib.  An SD_CHAIN is a left
   associative run of + and - (or of * and /): kid k is joined to the ones
   before it by its own lop. */
struct sdNode {
  int kind;
  char op;   /* SD_UN: '-' or '+'; SD_CHAIN: '+' or '*' */
  char lop;  /* operator before this node in its SD_CHAIN */
  int s, e;  /* source span [s, e) */
  int nlen;  /* SD_CALL: length of the function name at s */
  int kid;   /* first child, -1 for none */
  int sib;   /* next sibling, -1 for none */
  int nkid;
};

struct sdCtx {
  const char *src;
  int n, pos, depth;
  int failed;
  sdNode *nodes;
  int nn, cap;
  SEXP keep;  /* VECSXP: [0] the node store, then two slots per depth; the
                 text form keeps its output buffer in [1] */
  char *out;
  size_t olen, ocap;
};

const int sdMaxDepth = 2000;

const char *sdStepFun[] = {"rxEq", "rxNeq", "rxGeq", "rxLeq", "rxLt",
                           "rxGt", "rxAnd", "rxOr", "rxNot", NULL};

/* names R's parser reads as a constant or a keyword, not a symbol */
const char *sdReserved[] = {"if", "else", "repeat", "while", "function", "for",
                            "next", "break", "in", "TRUE", "FALSE", "NULL",
                            "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
                            "NA_character_", "NA_complex_", NULL};

int sdNew(sdCtx *c, int kind, int s) {
  if (c->nn == c->cap) {
    int ncap = c->cap == 0 ? 1024 : c->cap * 2;
    SEXP raw = Rf_allocVector(RAWSXP, (R_xlen_t)ncap * (R_xlen_t)sizeof(sdNode));
    if (c->nn > 0) memcpy(RAW(raw), c->nodes, (size_t)c->nn * sizeof(sdNode));
    SET_VECTOR_ELT(c->keep, 0, raw);
    c->nodes = (sdNode*) RAW(raw);
    c->cap = ncap;
  }
  sdNode *x = &c->nodes[c->nn];
  x->kind = kind;
  x->op = 0;
  x->lop = 0;
  x->s = s;
  x->e = s;
  x->nlen = 0;
  x->kid = -1;
  x->sib = -1;
  x->nkid = 0;
  return c->nn++;
}

/* append kid as the last child of node p (tail is the previous last child) */
void sdAdd(sdCtx *c, int p, int *tail, int kid) {
  if (*tail < 0) {
    c->nodes[p].kid = kid;
  } else {
    c->nodes[*tail].sib = kid;
  }
  *tail = kid;
  c->nodes[p].nkid++;
}

int sdFail(sdCtx *c) {
  c->failed = 1;
  return -1;
}

void sdWs(sdCtx *c) {
  while (c->pos < c->n) {
    /* not a newline: R ends a statement there (symengine prints none) */
    char ch = c->src[c->pos];
    if (ch != ' ' && ch != '\t') break;
    c->pos++;
  }
}

int sdIsDigit(char ch) {
  return ch >= '0' && ch <= '9';
}

int sdIsIdStart(char ch) {
  return (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z') || ch == '.';
}

int sdIsId(char ch) {
  return sdIsIdStart(ch) || sdIsDigit(ch) || ch == '_';
}

int sdExpr(sdCtx *c);
int sdUnary(sdCtx *c);

/* number: [0-9]+(.[0-9]*)?([eE][+-]?[0-9]+)? or .[0-9]+...; a suffix R
   reads differently (2L, 1i, 0x1F) is declined */
/* an optional exponent (e or E) at c->pos: 0 when it is malformed */
int sdExponent(sdCtx *c) {
  if (c->pos >= c->n || (c->src[c->pos] != 'e' && c->src[c->pos] != 'E')) return 1;
  int q = c->pos + 1;
  if (q < c->n && (c->src[q] == '+' || c->src[q] == '-')) q++;
  if (q >= c->n || !sdIsDigit(c->src[q])) return 0;
  while (q < c->n && sdIsDigit(c->src[q])) q++;
  c->pos = q;
  return 1;
}

int sdNumber(sdCtx *c) {
  int s = c->pos;
  while (c->pos < c->n && sdIsDigit(c->src[c->pos])) c->pos++;
  if (c->pos < c->n && c->src[c->pos] == '.') {
    c->pos++;
    while (c->pos < c->n && sdIsDigit(c->src[c->pos])) c->pos++;
  }
  if (!sdExponent(c)) return sdFail(c);
  if (c->pos < c->n && sdIsId(c->src[c->pos])) return sdFail(c);
  int x = sdNew(c, SD_NUM, s);
  c->nodes[x].e = c->pos;
  return x;
}

/* the comma-separated expressions up to `)`, as kids of node p */
int sdList(sdCtx *c, int p) {
  int tail = -1;
  sdWs(c);
  if (c->pos < c->n && c->src[c->pos] == ')') {
    c->pos++;
    return 1;
  }
  for (;;) {
    int a = sdExpr(c);
    if (a < 0) return 0;
    sdAdd(c, p, &tail, a);
    sdWs(c);
    if (c->pos >= c->n) return 0;
    char ch = c->src[c->pos++];
    if (ch == ')') return 1;
    if (ch != ',') return 0;
  }
}

int sdReservedName(const char *p, int len) {
  int i;
  for (i = 0; sdReserved[i] != NULL; i++) {
    if ((int)strlen(sdReserved[i]) == len && strncmp(p, sdReserved[i], (size_t)len) == 0) return 1;
  }
  return 0;
}

/* a symbol, or a call when `(` follows it */
int sdIdentifier(sdCtx *c) {
  int s = c->pos;
  while (c->pos < c->n && sdIsId(c->src[c->pos])) c->pos++;
  int nlen = c->pos - s;
  if (sdReservedName(c->src + s, nlen)) return sdFail(c);
  int save = c->pos;
  sdWs(c);
  if (c->pos < c->n && c->src[c->pos] == '(') {
    c->pos++;
    int x = sdNew(c, SD_CALL, s);
    c->nodes[x].nlen = nlen;
    if (!sdList(c, x)) return sdFail(c);
    c->nodes[x].e = c->pos;
    return x;
  }
  c->pos = save;
  int x = sdNew(c, SD_SYM, s);
  c->nodes[x].e = c->pos;
  return x;
}

/* a parenthesized expression, or a tuple of two or more */
int sdParen(sdCtx *c) {
  int s = c->pos;
  c->pos++;
  int x = sdNew(c, SD_PAREN, s);
  if (!sdList(c, x) || c->nodes[x].nkid == 0) return sdFail(c);
  if (c->nodes[x].nkid > 1) c->nodes[x].kind = SD_TUPLE;
  c->nodes[x].e = c->pos;
  return x;
}

int sdPrimary(sdCtx *c) {
  sdWs(c);
  if (c->pos >= c->n) return sdFail(c);
  char ch = c->src[c->pos];
  if (sdIsDigit(ch) || (ch == '.' && c->pos + 1 < c->n && sdIsDigit(c->src[c->pos + 1]))) {
    return sdNumber(c);
  }
  if (sdIsIdStart(ch)) return sdIdentifier(c);
  if (ch == '(') return sdParen(c);
  return sdFail(c);
}

/* primary (^|**) unary: right associative, the exponent may be signed */
int sdPower(sdCtx *c) {
  int a = sdPrimary(c);
  if (a < 0) return -1;
  sdWs(c);
  int skip = 0;
  if (c->pos < c->n && c->src[c->pos] == '^') {
    skip = 1;
  } else if (c->pos + 1 < c->n && c->src[c->pos] == '*' && c->src[c->pos + 1] == '*') {
    skip = 2;
  }
  if (skip == 0) return a;
  c->pos += skip;
  /* a^b^c... recurses once per power */
  if (++c->depth > sdMaxDepth) return sdFail(c);
  int b = sdUnary(c);
  c->depth--;
  if (b < 0) return -1;
  int x = sdNew(c, SD_POW, c->nodes[a].s);
  int tail = -1;
  sdAdd(c, x, &tail, a);
  sdAdd(c, x, &tail, b);
  c->nodes[x].e = c->nodes[b].e;
  return x;
}

int sdUnary(sdCtx *c) {
  sdWs(c);
  if (c->pos < c->n && (c->src[c->pos] == '-' || c->src[c->pos] == '+')) {
    if (++c->depth > sdMaxDepth) return sdFail(c);
    int s = c->pos;
    char op = c->src[c->pos++];
    int a = sdUnary(c);
    c->depth--;
    if (a < 0) return -1;
    int x = sdNew(c, SD_UN, s);
    int tail = -1;
    c->nodes[x].op = op;
    sdAdd(c, x, &tail, a);
    c->nodes[x].e = c->nodes[a].e;
    return x;
  }
  return sdPower(c);
}

/* a left-associative run of `ops` over `next`, as one SD_CHAIN node */
int sdChain(sdCtx *c, int (*next)(sdCtx *), const char *ops, char grp) {
  int a = next(c);
  if (a < 0) return -1;
  int x = -1, tail = -1;
  for (;;) {
    sdWs(c);
    if (c->pos >= c->n) break;
    char ch = c->src[c->pos];
    if (strchr(ops, ch) == NULL) break;
    /* `**` is a power, never a product */
    if (ch == '*' && c->pos + 1 < c->n && c->src[c->pos + 1] == '*') break;
    c->pos++;
    int b = next(c);
    if (b < 0) return -1;
    if (x < 0) {
      x = sdNew(c, SD_CHAIN, c->nodes[a].s);
      c->nodes[x].op = grp;
      sdAdd(c, x, &tail, a);
    }
    c->nodes[b].lop = ch;
    sdAdd(c, x, &tail, b);
    c->nodes[x].e = c->nodes[b].e;
  }
  return x < 0 ? a : x;
}

int sdMul(sdCtx *c) {
  return sdChain(c, sdUnary, "*/", '*');
}

int sdExpr(sdCtx *c) {
  if (++c->depth > sdMaxDepth) return sdFail(c);
  int r = sdChain(c, sdMul, "+-", '+');
  c->depth--;
  return r;
}

/* ------------------------------------------------------------ helpers -- */

int sdKid(const sdCtx *c, int x, int i) {
  int k = c->nodes[x].kid;
  while (i-- > 0 && k >= 0) k = c->nodes[k].sib;
  return k;
}

int sdSpanEq(const sdCtx *c, int x, int y) {
  int lx = c->nodes[x].e - c->nodes[x].s, ly = c->nodes[y].e - c->nodes[y].s;
  return lx == ly && strncmp(c->src + c->nodes[x].s, c->src + c->nodes[y].s, (size_t)lx) == 0;
}

int sdSpanHasXi(const sdCtx *c, int x) {
  const char *p = c->src + c->nodes[x].s;
  int len = c->nodes[x].e - c->nodes[x].s, i;
  for (i = 0; i + 4 <= len; i++) {
    if (p[i] == '_' && p[i + 1] == 'x' && p[i + 2] == 'i' && p[i + 3] == '_') return 1;
  }
  return 0;
}

int sdCallIs(const sdCtx *c, int x, const char *name) {
  if (x < 0 || c->nodes[x].kind != SD_CALL) return 0;
  size_t len = (size_t)c->nodes[x].nlen;
  return strlen(name) == len && strncmp(c->src + c->nodes[x].s, name, len) == 0;
}

/* Is Derivative node d 0 almost everywhere (.stepD() in .rxSubsTupleExpand):
   the derivative of a comparison / logical function, or of ifelse() with
   respect to its condition or to more than one variable? */
int sdStepD(const sdCtx *c, int d) {
  if (!sdCallIs(c, d, "Derivative") || c->nodes[d].nkid < 1) return 0;
  int f = sdKid(c, d, 0), i;
  for (i = 0; sdStepFun[i] != NULL; i++) {
    if (sdCallIs(c, f, sdStepFun[i])) return 1;
  }
  if (!sdCallIs(c, f, "ifelse") || c->nodes[f].nkid < 1) return 0;
  if (c->nodes[d].nkid > 2) return 1;
  int cond = sdKid(c, f, 0);
  for (int v = sdKid(c, d, 1); v >= 0; v = c->nodes[v].sib) {
    if (sdSpanEq(c, cond, v)) return 1;
  }
  return 0;
}

/* Derivative(ifelse(C, v, B), v) (or ifelse(C, A, v)) with C and the other
   branch free of _xi_: the branch slot (1 or 2), else 0 (.ifelseD1()) */
int sdIfelseD1(const sdCtx *c, int d, int *cond) {
  if (!sdCallIs(c, d, "Derivative") || c->nodes[d].nkid != 2) return 0;
  int f = sdKid(c, d, 0), v = sdKid(c, d, 1);
  if (!sdCallIs(c, f, "ifelse") || c->nodes[f].nkid != 3) return 0;
  int a0 = sdKid(c, f, 0), a1 = sdKid(c, f, 1), a2 = sdKid(c, f, 2);
  int m1 = sdSpanEq(c, a1, v), m2 = sdSpanEq(c, a2, v);
  if (m1 + m2 != 1) return 0;
  if (sdSpanHasXi(c, a0) || sdSpanHasXi(c, m1 ? a2 : a1)) return 0;
  *cond = a0;
  return m1 ? 1 : 2;
}

/* the elements of a Subs() variable / value argument: a tuple's items, a
   parenthesized expression, or the expression itself */
int sdPieces(const sdCtx *c, int x, int *first) {
  if (c->nodes[x].kind == SD_TUPLE || c->nodes[x].kind == SD_PAREN) {
    *first = c->nodes[x].kid;
    return c->nodes[x].nkid;
  }
  *first = x;
  return 1;
}

/* ----------------------------------------------------------- R trees -- */

/* Every value under construction sits in keep[] at its depth's two slots, so
   any allocation may run the garbage collector. */
#define sdSlotA(c) (1 + 2 * (c)->depth)
#define sdSlotB(c) (2 + 2 * (c)->depth)

/* the symbols the trees use, installed once before any tree is built */
SEXP sdS_paren, sdS_minus, sdS_plus, sdS_times, sdS_div, sdS_pow, sdS_subs,
  sdS_ifelse, sdS_brace;

void sdSymsInit(void) {
  sdS_paren = Rf_install("(");
  sdS_minus = Rf_install("-");
  sdS_plus = Rf_install("+");
  sdS_times = Rf_install("*");
  sdS_div = Rf_install("/");
  sdS_pow = Rf_install("^");
  sdS_subs = Rf_install("Subs");
  sdS_ifelse = Rf_install("ifelse");
  sdS_brace = Rf_install("{");
}

SEXP sdHold(sdCtx *c, int slot, SEXP x) {
  SET_VECTOR_ELT(c->keep, slot, x);
  return x;
}

SEXP sdZero(void) {
  return Rf_ScalarReal(0.0);
}

/* .rxZeroProp()'s .z(): a numeric literal equal to 0 */
int sdIsZero(SEXP x) {
  return TYPEOF(x) == REALSXP && XLENGTH(x) == 1 && REAL(x)[0] == 0.0;
}

SEXP sdTree(sdCtx *c, int x);

SEXP sdSym(const sdCtx *c, int s, int len) {
  char buf[256];
  if (len >= (int)sizeof(buf)) return Rf_installChar(Rf_mkCharLen(c->src + s, len));
  memcpy(buf, c->src + s, (size_t)len);
  buf[len] = 0;
  return Rf_install(buf);
}

/* f(args...) with the kids of node x as the arguments */
SEXP sdCallTree(sdCtx *c, int x) {
  int a = sdSlotA(c), b = sdSlotB(c);
  SEXP head = R_NilValue, tail = R_NilValue;
  for (int k = c->nodes[x].kid; k >= 0; k = c->nodes[k].sib) {
    SEXP v = sdTree(c, k);
    if (c->failed) return R_NilValue;
    sdHold(c, b, v);
    SEXP cell = Rf_cons(v, R_NilValue);
    if (head == R_NilValue) {
      head = sdHold(c, a, cell);
    } else {
      SETCDR(tail, cell);
    }
    tail = cell;
  }
  sdHold(c, b, R_NilValue);
  SEXP fn = sdSym(c, c->nodes[x].s, c->nodes[x].nlen);
  return Rf_lcons(fn, head);
}

SEXP sdSubsTree(sdCtx *c, int x) {
  int f = sdKid(c, x, 0), a = sdKid(c, x, 1), b = sdKid(c, x, 2);
  if (sdStepD(c, f)) return sdZero();
  int sa = sdSlotA(c), sb = sdSlotB(c);
  int cond = -1, slot = sdIfelseD1(c, f, &cond);
  if (slot > 0) {
    SEXP ct = sdHold(c, sa, sdTree(c, cond));
    if (c->failed) return R_NilValue;
    SEXP one = sdHold(c, sb, Rf_ScalarReal(1.0));
    SEXP zero = sdHold(c, sb, Rf_cons(Rf_ScalarReal(0.0), one));
    zero = CAR(zero);
    return slot == 1 ? Rf_lang4(sdS_ifelse, ct, one, zero) : Rf_lang4(sdS_ifelse, ct, zero, one);
  }
  int vs, rs;
  int nv = sdPieces(c, a, &vs), nr = sdPieces(c, b, &rs);
  if (nv < 2 || nv != nr) return sdCallTree(c, x);
  /* Subs(Subs(F, (v1), (w1)), (v2), (w2)) */
  SEXP inner = sdHold(c, sa, sdTree(c, f));
  for (int k = 0; k < nv && !c->failed; k++) {
    SEXP v = sdTree(c, vs);
    if (c->failed) break;
    sdHold(c, sb, v);
    v = sdHold(c, sb, Rf_lang2(sdS_paren, v));
    SEXP r = sdTree(c, rs);
    if (c->failed) break;
    SEXP rv = sdHold(c, sb, Rf_cons(r, v));  /* keeps r and v */
    SETCAR(rv, Rf_lang2(sdS_paren, r));
    inner = sdHold(c, sa, Rf_lang4(sdS_subs, inner, v, CAR(rv)));
    vs = c->nodes[vs].sib;
    rs = c->nodes[rs].sib;
  }
  sdHold(c, sb, R_NilValue);
  return inner;
}

/* a + - (or * /) run, folded left to right as .rxZeroProp() folds the tree */
SEXP sdChainTree(sdCtx *c, int x) {
  int sa = sdSlotA(c), sb = sdSlotB(c);
  int k = c->nodes[x].kid;
  SEXP acc = sdHold(c, sa, sdTree(c, k));
  for (k = c->nodes[k].sib; k >= 0 && !c->failed; k = c->nodes[k].sib) {
    SEXP r = sdHold(c, sb, sdTree(c, k));
    if (c->failed) break;
    char op = c->nodes[k].lop;
    int zl = sdIsZero(acc), zr = sdIsZero(r);
    if (op == '*') {
      acc = (zl || zr) ? sdZero() : Rf_lang3(sdS_times, acc, r);
    } else if (op == '/') {
      acc = zl ? sdZero() : Rf_lang3(sdS_div, acc, r);
    } else if (zr) {
      /* a+0, a-0 -> a */
    } else if (zl) {
      /* 0+b -> b, 0-b -> -b */
      acc = op == '+' ? r : Rf_lang2(sdS_minus, r);
    } else {
      acc = Rf_lang3(op == '+' ? sdS_plus : sdS_minus, acc, r);
    }
    sdHold(c, sa, acc);
  }
  sdHold(c, sb, R_NilValue);
  return acc;
}

/* a number, as R's parser converts it (mkFloat() -> R_atof()) */
SEXP sdNumTree(sdCtx *c, const sdNode *nd) {
  char buf[128];
  int len = nd->e - nd->s;
  if (len >= (int)sizeof(buf)) {
    c->failed = 1;
    return R_NilValue;
  }
  memcpy(buf, c->src + nd->s, (size_t)len);
  buf[len] = 0;
  return Rf_ScalarReal(R_strtod(buf, NULL));
}

/* (x), -x or +x: 0 when x is 0 */
SEXP sdWrapTree(sdCtx *c, const sdNode *nd, SEXP fn) {
  SEXP v = sdTree(c, nd->kid);
  if (c->failed) return R_NilValue;
  return sdIsZero(v) ? sdZero() : Rf_lang2(fn, v);
}

SEXP sdPowTree(sdCtx *c, const sdNode *nd) {
  SEXP l = sdHold(c, sdSlotA(c), sdTree(c, nd->kid));
  SEXP r = sdHold(c, sdSlotB(c), sdTree(c, c->nodes[nd->kid].sib));
  return c->failed ? R_NilValue : Rf_lang3(sdS_pow, l, r);
}

SEXP sdNodeTree(sdCtx *c, int x) {
  const sdNode *nd = &c->nodes[x];
  switch (nd->kind) {
  case SD_NUM:
    return sdNumTree(c, nd);
  case SD_SYM:
    return sdSym(c, nd->s, nd->e - nd->s);
  case SD_CALL:
    return (sdCallIs(c, x, "Subs") && nd->nkid == 3) ? sdSubsTree(c, x) : sdCallTree(c, x);
  case SD_PAREN:
    return sdWrapTree(c, nd, sdS_paren);
  case SD_UN:
    return sdWrapTree(c, nd, nd->op == '-' ? sdS_minus : sdS_plus);
  case SD_POW:
    return sdPowTree(c, nd);
  case SD_CHAIN:
    return sdChainTree(c, x);
  default:
    /* SD_TUPLE: R cannot parse a tuple outside a Subs() */
    c->failed = 1;
    return R_NilValue;
  }
}

/* node x as an R call tree; the value is unprotected, so the caller holds it
   before its next allocation */
SEXP sdTree(sdCtx *c, int x) {
  if (c->failed) return R_NilValue;
  if (++c->depth > sdMaxDepth) {
    c->failed = 1;
    return R_NilValue;
  }
  SEXP ret = sdNodeTree(c, x);
  sdHold(c, sdSlotA(c), R_NilValue);
  sdHold(c, sdSlotB(c), R_NilValue);
  c->depth--;
  return c->failed ? R_NilValue : ret;
}

/* -------------------------------------------------------------- text -- */

/* The same rewrite as symengine text, for the C translator.  It parses to the
   tree above but for 0 - b*c, whose -(b*c) keeps its parentheses. */

void sdPut(sdCtx *c, const char *p, size_t len) {
  if (c->olen + len + 1 > c->ocap) {
    size_t ncap = c->ocap == 0 ? 4096 : c->ocap;
    while (c->olen + len + 1 > ncap) ncap *= 2;
    SEXP raw = Rf_allocVector(RAWSXP, (R_xlen_t)ncap);
    if (c->olen > 0) memcpy(RAW(raw), c->out, c->olen);
    SET_VECTOR_ELT(c->keep, 1, raw);
    c->out = (char*) RAW(raw);
    c->ocap = ncap;
  }
  memcpy(c->out + c->olen, p, len);
  c->olen += len;
}

void sdPuts(sdCtx *c, const char *p) {
  sdPut(c, p, strlen(p));
}

/* replace the output from `at` on by the literal 0 */
int sdTxtZero(sdCtx *c, size_t at) {
  c->olen = at;
  sdPuts(c, "0");
  return 1;
}

int sdText(sdCtx *c, int x);

/* f(args...); 1 when it wrote the literal 0 */
int sdCallText(sdCtx *c, int x) {
  const sdNode *nd = &c->nodes[x];
  size_t at = c->olen;
  if (sdCallIs(c, x, "Subs") && nd->nkid == 3) {
    int f = sdKid(c, x, 0), a = sdKid(c, x, 1), b = sdKid(c, x, 2);
    if (sdStepD(c, f)) return sdTxtZero(c, at);
    int cond = -1, slot = sdIfelseD1(c, f, &cond);
    if (slot > 0) {
      sdPuts(c, "ifelse(");
      sdText(c, cond);
      sdPuts(c, slot == 1 ? ", 1, 0)" : ", 0, 1)");
      return 0;
    }
    int vs, rs;
    int nv = sdPieces(c, a, &vs), nr = sdPieces(c, b, &rs);
    if (nv >= 2 && nv == nr) {
      /* Subs(Subs(F, (v1), (w1)), (v2), (w2)) */
      for (int k = 0; k < nv; k++) sdPuts(c, "Subs(");
      sdText(c, f);
      for (int k = 0; k < nv; k++) {
        sdPuts(c, ", (");
        sdText(c, vs);
        sdPuts(c, "), (");
        sdText(c, rs);
        sdPuts(c, "))");
        vs = c->nodes[vs].sib;
        rs = c->nodes[rs].sib;
      }
      return 0;
    }
  }
  sdPut(c, c->src + nd->s, (size_t)nd->nlen);
  sdPuts(c, "(");
  for (int k = nd->kid; k >= 0; k = c->nodes[k].sib) {
    if (k != nd->kid) sdPuts(c, ", ");
    sdText(c, k);
  }
  sdPuts(c, ")");
  return 0;
}

/* 0+b -> b, 0-b -> -b over the text from `at`; b starts at `rs`.  A product
   b*c becomes -(b*c), since -b*c would be (-b)*c.  The left operand wrote at
   least "0 - ", so the sign and parenthesis fit before b's old start. */
void sdTxtDropLeft(sdCtx *c, size_t at, size_t rs, char op, int paren) {
  size_t len = c->olen - rs, off = at;
  if (op == '-') {
    c->out[off++] = '-';
    if (paren) c->out[off++] = '(';
  }
  memmove(c->out + off, c->out + rs, len);
  c->olen = off + len;
  if (op == '-' && paren) sdPuts(c, ")");
}

/* a + - (or * /) run folded left to right */
int sdChainText(sdCtx *c, int x) {
  size_t at = c->olen;
  int k = c->nodes[x].kid;
  int z = sdText(c, k);
  for (k = c->nodes[k].sib; k >= 0 && !c->failed; k = c->nodes[k].sib) {
    char op = c->nodes[k].lop;
    size_t mid = c->olen;
    if (op == '+' || op == '-') {
      sdPuts(c, op == '+' ? " + " : " - ");
    } else {
      sdPut(c, &op, 1);
    }
    size_t rs = c->olen;
    int zr = sdText(c, k);
    if (op == '*') {
      if (z || zr) z = sdTxtZero(c, at);
    } else if (op == '/') {
      if (z) z = sdTxtZero(c, at);
    } else if (zr) {
      c->olen = mid;  /* a+0, a-0 -> a */
    } else if (z) {
      sdTxtDropLeft(c, at, rs, op, c->nodes[k].kind == SD_CHAIN);
      z = 0;
    }
  }
  return z;
}

/* (x), -x or +x: 0 when x is 0 */
int sdWrapText(sdCtx *c, int x, const char *open, const char *close) {
  size_t at = c->olen;
  sdPuts(c, open);
  if (sdText(c, c->nodes[x].kid)) return sdTxtZero(c, at);
  sdPuts(c, close);
  return 0;
}

int sdNodeText(sdCtx *c, int x) {
  const sdNode *nd = &c->nodes[x];
  switch (nd->kind) {
  case SD_NUM: {
    char buf[128];
    int len = nd->e - nd->s;
    sdPut(c, c->src + nd->s, (size_t)len);
    if (len >= (int)sizeof(buf)) return 0;
    memcpy(buf, c->src + nd->s, (size_t)len);
    buf[len] = 0;
    return R_strtod(buf, NULL) == 0.0;
  }
  case SD_SYM:
    sdPut(c, c->src + nd->s, (size_t)(nd->e - nd->s));
    return 0;
  case SD_CALL:
    return sdCallText(c, x);
  case SD_PAREN:
    return sdWrapText(c, x, "(", ")");
  case SD_UN:
    return sdWrapText(c, x, nd->op == '-' ? "-" : "+", "");
  case SD_POW:
    sdText(c, nd->kid);
    sdPuts(c, "^");
    sdText(c, c->nodes[nd->kid].sib);
    return 0;
  case SD_CHAIN:
    return sdChainText(c, x);
  default:
    c->failed = 1;
    return 0;
  }
}

/* node x written to the output; 1 when it wrote the literal 0 */
int sdText(sdCtx *c, int x) {
  if (c->failed) return 0;
  if (++c->depth > sdMaxDepth) {
    c->failed = 1;
    return 0;
  }
  int z = sdNodeText(c, x);
  c->depth--;
  return z;
}

} // namespace

/* parse the one string in strS into c; the root node, or -1 */
static int sdParse(sdCtx *c, SEXP strS, rxProtect &rx_protect) {
  if (TYPEOF(strS) != STRSXP || Rf_xlength(strS) != 1 || STRING_ELT(strS, 0) == NA_STRING) {
    return -1;
  }
  sdSymsInit();
  memset(c, 0, sizeof(sdCtx));
  c->keep = rx_protect.protect(Rf_allocVector(VECSXP, 2 * (sdMaxDepth + 2) + 1));
  c->src = CHAR(STRING_ELT(strS, 0));
  c->n = (int)strlen(c->src);
  int root = sdExpr(c);
  sdWs(c);
  if (root < 0 || c->failed || c->pos != c->n) return -1;
  c->depth = 0;
  return root;
}

/* .Call: the `{` block of the step-derivative rewrite of one (.rxUnXi()'d)
   string, or NULL where the R rewrite must run instead */
extern "C" SEXP _rxode2_rxSEstepDrop(SEXP strS) {
  rxProtect rx_protect;
  sdCtx c;
  int root = sdParse(&c, strS, rx_protect);
  if (root < 0) return R_NilValue;
  SEXP t = sdTree(&c, root);
  if (c.failed) return R_NilValue;
  sdHold(&c, 1, t);
  return Rf_lang2(sdS_brace, t);
}

/* .Call: the same rewrite as symengine text, or NULL */
extern "C" SEXP _rxode2_rxSEstepDropText(SEXP strS) {
  rxProtect rx_protect;
  sdCtx c;
  int root = sdParse(&c, strS, rx_protect);
  if (root < 0) return R_NilValue;
  sdText(&c, root);
  if (c.failed || c.olen > (size_t)INT_MAX) return R_NilValue;
  return Rf_ScalarString(Rf_mkCharLen(c.out, (int)c.olen));
}
