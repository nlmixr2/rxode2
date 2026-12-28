/*
 * seStepZero.cpp -- drop the derivatives of comparisons from symengine text
 * before it is translated.
 *
 * A comparison or logical function is locally constant (.rxFromSEstepD(),
 * R/symengine.R), but to symengine it is an unknown function whose derivative is
 *   Subs(Derivative(rxLeq(_xi_1, 0), _xi_1), (_xi_1), (v))
 * with all of v in it.  Every term such a derivative multiplies is dropped
 * here, in one pass over the text; what the pass does not recognize leaves the
 * text as it was.
 */
#define STRICT_R_HEADERS
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <cctype>
#include <cstring>
#include <string>
#include "rxProtect.h"

namespace {

class seStepText {
  const char *p;
  std::string out;
  bool ok = true;

  bool eat(const char *s) {
    size_t n = std::strlen(s);
    if (std::strncmp(p, s, n) != 0) return false;
    p += n;
    return true;
  }
  void need(const char *s) {
    if (!eat(s)) ok = false;
  }
  void blanks() {
    while (*p == ' ') ++p;
  }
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
    need(")");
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

  /* skip the derivative of a comparison, substituted or not; false, and nothing read,
     at anything else */
  bool stepD() {
    static const char *const fn[] = {"Eq(", "Neq(", "Geq(", "Leq(", "Lt(",
                                     "Gt(", "And(", "Or(", "Not("};
    const char *s = p;
    int depth = eat("Subs(") ? 3 : 2;
    if (!eat("Derivative(rx")) {
      p = s;
      return false;
    }
    bool found = false;
    for (const char *f : fn) found = found || eat(f);
    if (!found) {
      p = s;
      return false;
    }
    for (; *p != '\0' && depth > 0; ++p) {
      if (*p == '(') ++depth;
      else if (*p == ')') --depth;
    }
    return true;
  }

  bool primary() {
    blanks();
    if (eat("(")) return list();
    if (stepD()) return true;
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
  explicit seStepText(const char *txt) : p(txt) {
    out.reserve(std::strlen(txt));
  }
  bool run() {
    if (sum()) out = "0";
    return ok && *p == '\0';
  }
  const std::string &text() const { return out; }
};

} // namespace

extern "C" SEXP _rxode2_seStepZero(SEXP x) {
  rxProtect rx_protect;
  R_xlen_t n = Rf_xlength(x);
  SEXP ret = rx_protect.protect(Rf_allocVector(STRSXP, n));
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP cur = STRING_ELT(x, i);
    SET_STRING_ELT(ret, i, cur);
    if (cur == NA_STRING || std::strstr(CHAR(cur), "Derivative(rx") == NULL) continue;
    seStepText g(CHAR(cur));
    if (g.run()) {
      SET_STRING_ELT(ret, i, Rf_mkCharLenCE(g.text().data(), (int) g.text().size(), Rf_getCharCE(cur)));
    }
  }
  return ret;
}
