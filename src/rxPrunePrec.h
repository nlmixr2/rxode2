// When an operand the rxPrune() C walker writes needs parentheses: R's
// operator precedence, as `.rxPruneNeedParen()` (R/rxPrune.R) applies it, what
// the model grammar takes only in parentheses, and the primary operands of `%%`.
#ifndef RXODE2_RXPRUNEPREC_H
#define RXODE2_RXPRUNEPREC_H
#include <R.h>
#include <Rinternals.h>
#include <cctype>
#include <cstring>
#include <string>

// advances `i` past digits in `x`, returning how many it skipped
static inline size_t rxPruneSkipDigits(const std::string &x, size_t &i) {
  size_t start = i;
  while (i < x.size() && isdigit((unsigned char)x[i])) ++i;
  return i - start;
}

// .rxModOperand()'s ^([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$
static inline bool rxPruneIsNumber(const std::string &x) {
  size_t i = 0, n = x.size();
  bool lead = rxPruneSkipDigits(x, i) > 0;
  bool dot = i < n && x[i] == '.';
  if (dot) ++i;
  bool frac = rxPruneSkipDigits(x, i) > 0;
  if (!lead && !(dot && frac)) return false;
  if (i < n && (x[i] == 'e' || x[i] == 'E')) {
    ++i;
    if (i < n && (x[i] == '-' || x[i] == '+')) ++i;
    if (rxPruneSkipDigits(x, i) == 0) return false;
  }
  return i == n;
}

static inline bool rxPruneIsIdent(const std::string &x) {
  if (x.empty()) return false;
  unsigned char c = (unsigned char)x[0];
  if (!(isalpha(c) || c == '.' || c == '_') || c > 127) return false;
  for (size_t i = 1; i < x.size(); ++i) {
    c = (unsigned char)x[i];
    if (c > 127 || !(isalnum(c) || c == '.' || c == '_')) return false;
  }
  return true;
}

static inline std::string rxPruneModOperand(const std::string &x) {
  if (rxPruneIsNumber(x) || rxPruneIsIdent(x)) return x;
  return "(" + x + ")";
}

// .rxPruneInfixPrec: R's precedence of an operator written infix, 0 if none
static inline int rxPruneInfixPrec(const char *op) {
  static const struct {
    const char *op;
    int prec;
  } tbl[] = {{"^", 15},  {"%%", 12}, {"*", 11},  {"/", 11},  {"+", 10},
             {"-", 10},  {"<", 9},   {">", 9},   {"<=", 9},  {">=", 9},
             {"==", 9},  {"!=", 9},  {"&", 7},   {"&&", 7},  {"|", 6},
             {"||", 6},  {"~", 5},   {"<-", 3},  {"=", 2}};
  for (const auto &e : tbl) {
    if (strcmp(e.op, op) == 0) return e.prec;
  }
  return 0;
}

// 14 (a sign's) for a negative number, which is written with a leading `-`
static inline int rxPruneNumberPrec(SEXP x) {
  if (Rf_length(x) != 1) return 0;
  if (TYPEOF(x) == REALSXP) {
    return (!ISNAN(REAL(x)[0]) && REAL(x)[0] < 0) ? 14 : 0;
  }
  if (TYPEOF(x) == INTSXP) {
    return (INTEGER(x)[0] != NA_INTEGER && INTEGER(x)[0] < 0) ? 14 : 0;
  }
  return 0;
}

static inline int rxPruneOperandPrec(SEXP x);

// precedence of a one-argument call written as an operand
static inline int rxPruneUnaryPrec(SEXP x, const char *op) {
  // a one-statement block is written as its statement
  if (strcmp(op, "{") == 0) return rxPruneOperandPrec(CADR(x));
  if (strcmp(op, "-") == 0 || strcmp(op, "+") == 0) return 14;
  return strcmp(op, "!") == 0 ? 8 : 0;
}

// .rxPruneOperandPrec(): 14 for a sign or a negative number, 0 when primary
static inline int rxPruneOperandPrec(SEXP x) {
  if (TYPEOF(x) != LANGSXP) return rxPruneNumberPrec(x);
  if (TYPEOF(CAR(x)) != SYMSXP) return 0;
  const char *op = CHAR(PRINTNAME(CAR(x)));
  // pruned into assignments, which bind loosest
  if (strcmp(op, "if") == 0) return 1;
  int n = Rf_length(x);
  if (n == 2) return rxPruneUnaryPrec(x, op);
  return n == 3 ? rxPruneInfixPrec(op) : 0;
}

// .rxPruneNeedParen(); side is 'l'/'r' for an infix operand, 'u' for a sign's
static inline bool rxPruneNeedParen(SEXP x, int prec, char side) {
  // a one-statement block is written as its statement
  while (TYPEOF(x) == LANGSXP && CAR(x) == R_BraceSymbol && Rf_length(x) == 2) {
    x = CADR(x);
  }
  int c = rxPruneOperandPrec(x);
  if (c == 0) return false;
  // the grammar takes no sign or negation right after a sign
  if (side == 'u') return c != 15;
  // a sign on the right takes only the operand that follows it, but the
  // grammar wants a power after `^-` parenthesized
  if (c == 14 && side == 'r') {
    return prec == 15 && TYPEOF(x) == LANGSXP &&
           rxPruneOperandPrec(CADR(x)) == 15;
  }
  if (c != prec) return c < prec;
  // comparisons do not associate, nor does `^` in the grammar
  if (prec == 9 || prec == 15) return true;
  if (prec == 3 || prec == 2) return side == 'l';
  return side == 'r';
}

#endif // RXODE2_RXPRUNEPREC_H
