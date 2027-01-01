/*
 * seStepZero.cpp -- resolve the derivatives of comparisons in symengine text
 * before it is translated.
 *
 * A comparison or logical function is locally constant (.rxFromSEstepD(),
 * R/symengine.R), but to symengine it is an unknown function whose derivative is
 *   Subs(Derivative(rxLeq(_xi_1, 0), _xi_1), (_xi_1), (v))
 * with all of v in it.  Every term such a derivative multiplies is dropped
 * here, in one pass over the text, except that of an estimated threshold
 * (seThreshold.h); what the pass does not recognize leaves the text as it was.
 */
#define STRICT_R_HEADERS
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <cctype>
#include <cstring>
#include <string>
#include "rxProtect.h"
#include "seThreshold.h"

namespace {

class seStepText {
  const char *p;
  std::string out;
  bool ok = true;
  bool smooth; /* keep the smooth step of an estimated threshold */

  bool eat(const char *s) {
    size_t n = std::strlen(s);
    if (std::strncmp(p, s, n) != 0) return false;
    p += n;
    return true;
  }
  void blanks() { while (*p == ' ') ++p; }
  /* a zero already written from `mark` on becomes "0" */
  void zeroAt(size_t mark) {
    out.erase(mark);
    out += '0';
  }

  /* the list inside a call or a group, up to and with its ')';
     true when it is one expression and that is zero */
  bool list() {
    int n = 0;
    bool zero = false;
    out += '(';
    blanks();
    while (ok && *p != ')') {
      size_t mark = out.size();
      zero = sum();
      if (zero) zeroAt(mark);
      ++n;
      blanks();
      if (!eat(",")) break;
      out += ", ";
      blanks();
    }
    if (!eat(")")) ok = false;
    out += ')';
    return zero && n == 1;
  }

  /* a number (with its exponent's sign) or a name */
  bool word() {
    const char *s = p;
    bool num = std::isdigit((unsigned char) *p) || *p == '.';
    while (std::isalnum((unsigned char) *p) || *p == '_' || *p == '.') {
      ++p;
      if (num && (p[-1] == 'e' || p[-1] == 'E') && (*p == '+' || *p == '-')) ++p;
    }
    out.append(s, p - s);
    return p != s;
  }

  /* move past the start of a comparison's derivative, or (`step` false) of an ifelse()'s */
  bool eatStepStart(bool &step) {
    static const char *const fn[] = {"Eq(", "Neq(", "Geq(", "Leq(", "Lt(", "Gt(", "And(", "Or(", "Not("};
    step = eat("Derivative(rx");
    if (!step) return smooth && eat("Derivative(ifelse(");
    for (const char *f : fn) {
      if (eat(f)) return true;
    }
    return false;
  }
  /* move past the ')' that closes `depth` open ones */
  void close(int depth) {
    for (; *p != '\0' && depth > 0; ++p) {
      if (*p == '(') ++depth;
      else if (*p == ')') --depth;
    }
  }

  /* read the derivative of a comparison, substituted or not; false, and nothing read,
     at anything else.  `zero` tells if it is 0, otherwise it is written. */
  bool stepD(bool &zero) {
    const char *s = p;
    bool step;
    int depth = eat("Subs(") ? 3 : 2;
    if (!eatStepStart(step)) {
      p = s;
      return false;
    }
    close(depth);
    std::string d = smooth ? seThreshold::text(std::string(s, p - s)) : "";
    out += d;
    zero = d.empty();
    if (zero && !step) p = s;
    return step || !zero;
  }

  bool primary() {
    blanks();
    if (eat("(")) return list();
    bool zero;
    if (stepD(zero)) return zero;
    if (!word()) ok = false;
    if (eat("(")) list();
    return false;
  }

  bool factor() {
    blanks();
    if (eat("-")) {
      out += '-';
      return factor();
    }
    bool zero = primary();
    if (eat("^")) {
      out += '^';
      size_t mark = out.size();
      if (factor()) zeroAt(mark);
    }
    return zero;
  }

  bool term() {
    bool zero = factor();
    while (ok && (*p == '*' || *p == '/')) {
      char op = *p++;
      out += op;
      size_t mark = out.size();
      if (factor()) {
        if (op == '/') zeroAt(mark);
        else zero = true;
      }
    }
    return zero;
  }

  /* true when every term is zero (what is written is then meaningless) */
  bool sum() {
    bool any = false;
    char op = '+';
    do {
      size_t mark = out.size();
      if (any) {
        out += ' ';
        out += op;
        out += ' ';
      } else if (op == '-') {
        out += '-';
      }
      if (term()) out.erase(mark);
      else any = true;
      blanks();
      op = *p;
    } while (ok && (eat("+") || eat("-")));
    return !any;
  }

public:
  seStepText(const char *txt, bool keep) : p(txt), smooth(keep) {
    out.reserve(std::strlen(txt));
  }
  bool run() {
    if (sum()) out = "0";
    return ok && *p == '\0';
  }
  const std::string &text() const { return out; }
};

} // namespace

extern "C" SEXP _rxode2_seStepZero(SEXP x, SEXP smooth) {
  rxProtect rx_protect;
  R_xlen_t n = Rf_xlength(x);
  SEXP ret = rx_protect.protect(Rf_allocVector(STRSXP, n));
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP cur = STRING_ELT(x, i);
    SET_STRING_ELT(ret, i, cur);
    if (cur == NA_STRING || std::strstr(CHAR(cur), "Derivative(") == NULL) continue;
    seStepText g(CHAR(cur), Rf_asLogical(smooth) == TRUE);
    if (g.run()) {
      SET_STRING_ELT(ret, i, Rf_mkCharLenCE(g.text().data(), (int) g.text().size(), Rf_getCharCE(cur)));
    }
  }
  return ret;
}
