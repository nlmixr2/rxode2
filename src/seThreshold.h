/*
 * seThreshold.h -- the derivative of a comparison with an estimated threshold,
 * for the text pass of seStepZero.cpp.
 *
 * A threshold is an expression of population parameters alone compared with
 * data (`x <= THETA_3_`, `x <= exp(THETA_3_)`).  A derivative of 0 would leave it
 * at its start value, so it gets that of the smooth step
 * 1/2 +/- 1/2*tanh(10*(a - b)).
 */
#ifndef __seThreshold_H__
#define __seThreshold_H__
#include <cctype>
#include <cstring>
#include <string>
#include <vector>

namespace seThreshold {

typedef std::vector<std::string> strs;

/* a call: its function and its arguments; a group has no function */
struct call {
  std::string fn;
  strs args;
};

inline bool isWordChar(char c) {
  return std::isalnum((unsigned char) c) || c == '_' || c == '.';
}

/* the call that starts at s[from] */
inline call readCall(const std::string &s, size_t from = 0) {
  call ret;
  size_t i = s.find('(', from);
  if (i == std::string::npos) return ret;
  ret.fn = s.substr(from, i - from);
  ret.args.push_back("");
  int depth = 1;
  for (++i; i < s.size(); ++i) {
    char c = s[i];
    if (c == '(') ++depth;
    if (c == ')') --depth;
    if (depth == 0) break;
    std::string &cur = ret.args.back();
    if (c == ',' && depth == 1) ret.args.push_back("");
    else if (c != ' ' || !cur.empty()) cur += c;
  }
  return ret;
}

enum nameKind { nameNumber, nameTheta, nameData, nameMath, nameOther };

/* What a name is; `other` is anything a threshold does not have: an ETA, time, a
   Subs() variable, or a function other than those of a transformed parameter */
inline nameKind kindOf(const std::string &w, bool isCall) {
  if (isCall) return w == "exp" || w == "log" || w == "sqrt" ? nameMath : nameOther;
  if (std::isdigit((unsigned char) w[0]) || w[0] == '.') return nameNumber;
  if (w.compare(0, 6, "THETA_") == 0) return nameTheta;
  if (w == "t" || w == "time") return nameOther;
  if (w.compare(0, 4, "ETA_") == 0 || w.find("_xi_") != std::string::npos) return nameOther;
  return nameData;
}

/* does s have a name of the kind `want`, and none but numbers and math functions beside? */
inline bool onlyOf(const std::string &s, nameKind want) {
  bool found = false;
  for (size_t i = 0; i < s.size(); ++i) {
    size_t from = i;
    while (i < s.size() && isWordChar(s[i])) ++i;
    if (i == from) continue;
    nameKind k = kindOf(s.substr(from, i - from), i < s.size() && s[i] == '(');
    if (k == want) found = true;
    else if (k != nameNumber && k != nameMath) return false;
  }
  return found;
}

inline bool isEstimated(const std::string &val, const std::string &other) {
  return onlyOf(val, nameTheta) && onlyOf(other, nameData);
}

/* does a condition compare with an estimated threshold? */
inline bool inCondition(const std::string &cond) {
  static const char *const fn[] = {"rxGeq(", "rxLeq(", "rxLt(", "rxGt("};
  for (const char *f : fn) {
    for (size_t i = cond.find(f); i != std::string::npos; i = cond.find(f, i + 1)) {
      strs a = readCall(cond, i).args;
      if (a.size() == 2 && (isEstimated(a[0], a[1]) || isEstimated(a[1], a[0]))) return true;
    }
  }
  return false;
}

/* one derivative: of f, `order` times for its argument `with`, at `val` */
struct deriv {
  call f;
  size_t with;
  size_t order;
  std::string val;
};

/* read [Subs(]Derivative(fun(a, b), v[, v])[, (v), (val))]; false for a mixed derivative */
inline bool readDeriv(const std::string &tok, deriv &d) {
  call outer = readCall(tok);
  bool subs = outer.fn == "Subs";
  if (subs && outer.args.size() != 3) return false;
  strs der = subs ? readCall(outer.args[0]).args : outer.args;
  if (der.size() < 2) return false;
  for (size_t i = 2; i < der.size(); ++i) {
    if (der[i] != der[1]) return false;
  }
  d.order = der.size() - 1;
  d.f = readCall(der[0]);
  for (d.with = 0; d.with < d.f.args.size(); ++d.with) {
    if (d.f.args[d.with] == der[1]) break;
  }
  strs val = subs ? readCall(outer.args[2]).args : strs(1, der[1]);
  d.val = val[0];
  return d.with < d.f.args.size() && val.size() == 1;
}

/* a comparison: the smooth step's first or second derivative */
inline std::string ofComparison(const deriv &d) {
  bool up = d.f.fn == "rxGt" || d.f.fn == "rxGeq";
  bool down = d.f.fn == "rxLt" || d.f.fn == "rxLeq";
  if (!up && !down) return "";
  if (d.order > 2 || !isEstimated(d.val, d.f.args[1 - d.with])) return "";
  strs a = d.f.args;
  a[d.with] = d.val;
  std::string th = "tanh(10*(" + a[0] + " - (" + a[1] + ")))";
  if (d.order == 2) {
    return up ? "(-100*" + th + " + 100*" + th + "^3)" : "(100*" + th + " - 100*" + th + "^3)";
  }
  return up == (d.with == 0) ? "(5 - 5*" + th + "^2)" : "(-5 + 5*" + th + "^2)";
}

/* a logical function or ifelse(), linear in a condition that is 0 or 1 */
inline std::string ofCondition(const deriv &d) {
  if (d.order > 1 || !inCondition(d.val)) return "";
  const strs &a = d.f.args;
  if (d.f.fn == "rxNot") return "(-1)";
  if (d.f.fn == "rxAnd") return a[1 - d.with];
  if (d.f.fn == "rxOr") return "(1 - " + a[1 - d.with] + ")";
  if (d.f.fn == "ifelse" && d.with == 0) return "(" + a[1] + " - (" + a[2] + "))";
  return "";
}

/* the derivative as symengine text; "" when it is 0 */
inline std::string text(const std::string &tok) {
  deriv d;
  if (!readDeriv(tok, d)) return "";
  std::string ret = ofComparison(d);
  return ret.empty() ? ofCondition(d) : ret;
}

} // namespace seThreshold

#endif
