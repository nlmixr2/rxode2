/*
 * rxCseSel.h -- choose, order and name the candidates, then rewrite each in
 * terms of the shorter ones.
 *
 * The filters and their ORDER are R/rxOptExpr.R:1000-1015; the ordering is
 * order(nchar(...)) over a list whose names are in first-encounter order, which
 * is stable, so ties break by first encounter -- that is what `firstSeen`
 * reconstructs after a parallel count.
 *
 * The rewrite is rxOptRep_ (src/rxOptRep.cpp), and its two odd properties are
 * reproduced on purpose: only the FIRST occurrence is replaced, and a match
 * only counts when both sides are a string edge or one of ()+*_/-^=<>&| .
 * The consequence -- a candidate containing the same sub-candidate twice
 * reduces to text machine A can never build, so it is defined but never used --
 * is real behavior that the fixture pins.
 */
#ifndef __RX_CSE_SEL_H__
#define __RX_CSE_SEL_H__

#include "rxCseCtx.h"

static inline int csIsBoundary(char ch) {
  return ch == '(' || ch == ')' || ch == '+' || ch == '*' || ch == '/' ||
    ch == '-' || ch == '^' || ch == '=' || ch == '<' || ch == '>' ||
    ch == '&' || ch == '|';
}

/* replace1 (src/rxOptRep.cpp:9-69): first occurrence only, both boundaries.
   Grows the buffer as needed rather than giving up: a replacement makes the
   string LONGER whenever the name is longer than the text it replaces
   (`(a+1)` -> `rx_expr_0` adds four bytes), and a candidate can absorb many
   of them.  Silently skipping one because a fixed buffer ran out would emit
   text that differs from the R walker WITHOUT declining, which is the one
   outcome this whole file exists to prevent.  Returns -1 if it cannot grow. */
static inline int csReplace1(char **str, size_t *cap, const char *from, const char *to) {
  char *at = strstr(*str, from);
  size_t fl = strlen(from), tl = strlen(to), sl = strlen(*str);
  size_t off, need;
  if (at == NULL) return 0;
  off = (size_t)(at - *str);
  if (off > 0 && !csIsBoundary((*str)[off - 1])) return 0;
  if (off + fl != sl && !csIsBoundary((*str)[off + fl])) return 0;
  need = sl - fl + tl + 1;
  if (need > *cap) {
    size_t want = need * 2;
    char *p = (char*) realloc(*str, want);
    if (p == NULL) return -1;
    *str = p; *cap = want;
    at = *str + off;
  }
  memmove(at + tl, at + fl, sl - off - fl + 1);
  memcpy(at, to, tl);
  return 1;
}

/* is the text a bare THETA[n] / ETA[n]? */
static inline int csIsThetaEta(const char *s) {
  const char *p = s;
  if (!strncmp(p, "THETA[", 6)) p += 6;
  else if (!strncmp(p, "ETA[", 4)) p += 4;
  else return 0;
  if (!(*p >= '0' && *p <= '9')) return 0;
  while (*p >= '0' && *p <= '9') p++;
  return p[0] == ']' && p[1] == '\0';
}

/* does the text call one of the NULL-terminated names `fns` (each spelled
   with its trailing `(`) at an identifier boundary? */
static inline int csHasCallIn(const char *s, const char *const *fns) {
  const char *p;
  int i;
  if (fns == NULL) return 0;
  for (p = s; *p != '\0'; p++) {
    if (p > s) {
      char b = p[-1];
      if ((b >= 'A' && b <= 'Z') || (b >= 'a' && b <= 'z') ||
          (b >= '0' && b <= '9') || b == '_' || b == '.') continue;
    }
    for (i = 0; fns[i] != NULL; i++) {
      if (!strncmp(p, fns[i], strlen(fns[i]))) return 1;
    }
  }
  return 0;
}

/* does the text call lag()/lead()/diff()/first()/last() (or a 0 variant)?
   Such a call reads a stored value, so hoisting it could move a self-recursive
   `x = f(lag(x, 1))` reference above the assignment of x, which the parser
   rejects; it is never a candidate.  Nor is a d/dt() read (`dt(`), whose
   parts are not expressions, nor a bare podo() or a transit(), which read the
   compartment of the d/dt() they are written at (R/rxOptExpr.R
   `.rxOptHistRe`). */
static inline int csHasHistCall(const char *s) {
  static const char *const fns[] = {"lag0(", "lead0(", "diff0(", "lag(", "lead(",
                                    "diff(", "first(", "last(", "dt(",
                                    "podo()", "transit(", NULL};
  return csHasCallIn(s, fns);
}

typedef struct csCand {
  const char *key;      /* the text machine A builds */
  char *reduced;        /* the same, with shorter candidates substituted in */
  char *name;           /* rx_expr_<i> */
  uint64_t firstSeen;
  size_t len;
} csCand;

/* is s one power x^y: a `^` at depth 0 and no other operator there (a sign
   right after it is the exponent's)?  A power is an expensive call too, but
   `x^n` for an integer n >= 2 never gets here (expanded to a product) */
static inline int csIsPowExpr(const char *s) {
  const char *p;
  int depth = 0, pw = 0;
  if (s[0] == '^') return 0;
  for (p = s; *p != '\0'; p++) {
    if (*p == '(' || *p == '[') depth++;
    else if (*p == ')' || *p == ']') depth--;
    else if (depth == 0) {
      if (*p == '^') pw++;
      else if (strchr("+-*/%<>=!&|,", *p) != NULL && !(p > s && p[-1] == '^' && (*p == '-' || *p == '+')))
        return 0;
    }
  }
  return pw > 0 && depth == 0;
}

/* is s one call `f(...)` of a function (or a power) worth computing on its own line
   (rxOptExpr(expensive = TRUE))?  Mirrors .rxOptIsExpensiveCall() and
   .rxOptExpensiveFuns in R/rxOptExpr.R */
static inline int csIsExpensiveCall(const char *s) {
  static const char *fns[] = {
    "exp", "log", "log10", "log2", "log1p", "expm1", "sqrt", "gamma",
    "lgamma", "lgamma1p", "digamma", "trigamma", "beta", "lbeta", "sin", "cos",
    "tan", "asin", "acos", "atan", "atan2", "sinh", "cosh", "tanh", "pnorm",
    "qnorm", "dnorm", "erf", "erfc", "expit", "logit", "probit", "probitInv",
    "pow", "R_pow", NULL};
  const char *p = strchr(s, '(');
  size_t nl, i;
  int depth = 0, found = 0;
  if (csIsPowExpr(s)) return strstr(s, "delay(") == NULL;
  if (p == NULL || p == s) return 0;
  nl = (size_t)(p - s);
  for (i = 0; fns[i] != NULL; i++) {
    if (strlen(fns[i]) == nl && strncmp(fns[i], s, nl) == 0) { found = 1; break; }
  }
  if (!found || strstr(s, "delay(") != NULL) return 0;
  /* the opening parenthesis closes at the last character */
  for (; *p != '\0'; p++) {
    if (*p == '(') depth++;
    else if (*p == ')') {
      depth--;
      if (depth == 0) return p[1] == '\0';
    }
  }
  return 0;
}

static inline int csCandCmp(const void *a, const void *b) {
  const csCand *x = (const csCand*) a, *y = (const csCand*) b;
  if (x->len != y->len) return x->len < y->len ? -1 : 1;
  if (x->firstSeen != y->firstSeen) return x->firstSeen < y->firstSeen ? -1 : 1;
  return 0;
}

#endif /* __RX_CSE_SEL_H__ */
