// C++ port of the R walker `.rxPrune()` (R/rxPrune.R): turns if/else into
// arithmetic and string values into their integer levels.  The output text
// matches the R walker; any construct the port does not reproduce exactly makes
// it return NULL so rxPrune() falls back to the R walker.
#ifndef USE_FC_LEN_T
#define USE_FC_LEN_T
#endif
#ifndef STRICT_R_HEADERS
#define STRICT_R_HEADERS
#endif
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include <R.h>
#include <Rinternals.h>
#include <string>
#include <vector>
#include <unordered_set>
#include <unordered_map>
#include "rxProtect.h"
#include "rxPrunePrec.h"

namespace {

// Thrown for anything the port does not handle; rxPrune() then uses R.
struct rxPruneUnsupported {};

struct rxPruneCapture {
  std::string original, condition, capVar;
};

struct rxPruneState;

// rewrites the call `x` of length `n` whose function is `op`
typedef std::string (*rxPruneHandler)(rxPruneState &st, SEXP x, int n,
                                      const char *op);

struct rxPruneOp {
  rxPruneHandler fn;
  int minN; // shorter calls error in R, so they go to the R walker
};

struct rxPruneState {
  std::unordered_map<SEXP, rxPruneOp> ops;
  SEXP sDeparse1, sQuote;
  SEXP strAssign;
  SEXP strNames;
  bool capture;
  std::vector<std::string> ifs;
  // the raw condition of each enclosing if, and whether in its else branch
  std::vector<std::string> ifCond;
  std::vector<bool> ifElse;
  std::unordered_set<std::string> def1;
  // the lhs of the enclosing `else` branch's `then` branch (`.else`)
  const std::unordered_set<std::string> *els;
  // every symbol assigned so far, in order; `.else` is a slice of it
  std::vector<std::string> lhsLog;
  std::vector<rxPruneCapture> captures;
};

const char *rxPruneAdaptiveFns[] = {"evid_", "bolus", "infuse", "infuseDur",
                                    "reset", "replace", "multiply", "phantom",
                                    "obs"};

// deparse1(x), evaluated by R so quoting/escaping is identical
std::string rxPruneDeparse(rxPruneState &st, SEXP x) {
  rxProtect rx_protect;
  SEXP q = rx_protect.protect(Rf_lang2(st.sQuote, x));
  SEXP call = rx_protect.protect(Rf_lang2(st.sDeparse1, q));
  int err = 0;
  SEXP ret = R_tryEvalSilent(call, R_BaseEnv, &err);
  if (err || TYPEOF(ret) != STRSXP || Rf_length(ret) != 1) {
    throw rxPruneUnsupported();
  }
  return std::string(CHAR(STRING_ELT(ret, 0)));
}

// as.character() of a length-one non-string atomic
std::string rxPruneAsChar(SEXP x) {
  if (Rf_length(x) != 1) {
    throw rxPruneUnsupported();
  }
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_coerceVector(x, STRSXP));
  return std::string(CHAR(STRING_ELT(ret, 0)));
}

std::string rxPruneNum(double d) {
  rxProtect rx_protect;
  SEXP x = rx_protect.protect(Rf_ScalarReal(d));
  return rxPruneAsChar(x);
}

bool rxPruneIsAtomic(SEXP x) {
  switch (TYPEOF(x)) {
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    return true;
  default:
    return false;
  }
}

bool rxPruneIsAscii(const char *x) {
  for (; *x; ++x) {
    if ((unsigned char)*x > 127) return false;
  }
  return true;
}

// identical() of two CHARSXPs: NA only matches NA
bool rxPruneSameStr(SEXP a, SEXP b) {
  if (a == NA_STRING || b == NA_STRING) return a == b;
  // non-ASCII needs translation (which may error); leave it to R
  if (!rxPruneIsAscii(CHAR(a)) || !rxPruneIsAscii(CHAR(b))) {
    throw rxPruneUnsupported();
  }
  return strcmp(CHAR(a), CHAR(b)) == 0;
}

// 1-based position of `v` in `lev` when it occurs exactly once, else 0
int rxPruneUniqueMatch(SEXP lev, SEXP v) {
  int found = 0, nFound = 0;
  for (int j = 0; j < Rf_length(lev); ++j) {
    if (rxPruneSameStr(STRING_ELT(lev, j), v)) {
      found = j + 1;
      nFound++;
    }
  }
  return nFound == 1 ? found : 0;
}

// .rxPruneStrAssign(): the 1-based level of `val` in strAssign[[lhs]], or 0
int rxPruneStrLevel(rxPruneState &st, SEXP lhs, SEXP val) {
  if (TYPEOF(lhs) != SYMSXP || TYPEOF(val) != STRSXP || Rf_length(val) != 1 ||
      Rf_isNull(st.strNames)) {
    return 0;
  }
  const char *name = CHAR(PRINTNAME(lhs));
  int n = Rf_length(st.strNames);
  for (int i = 0; i < n; ++i) {
    if (strcmp(CHAR(STRING_ELT(st.strNames, i)), name) == 0) {
      return rxPruneUniqueMatch(VECTOR_ELT(st.strAssign, i),
                                STRING_ELT(val, 0));
    }
  }
  return 0;
}

std::string rxPruneIfProduct(rxPruneState &st) {
  std::string ret;
  for (size_t i = 0; i < st.ifs.size(); ++i) {
    if (i > 0) ret += "*";
    ret += "(" + st.ifs[i] + ")";
  }
  return ret;
}

SEXP rxPruneArg(SEXP x, int i) {
  for (int j = 0; j < i; ++j) x = CDR(x);
  return CAR(x);
}

std::string rxPruneWalk(rxPruneState &st, SEXP x);
std::string rxPruneOperand(rxPruneState &st, SEXP x, int prec, char side);

// TRUE for a call to a comparison or logical operator
bool rxPruneIsBoolCall(SEXP x) {
  static const char *const boolOps[] = {"==", "!=", ">=", "<=", ">", "<",
                                        "&&", "||", "&",  "|",  "!"};
  if (TYPEOF(CAR(x)) != SYMSXP) return false;
  const char *h = CHAR(PRINTNAME(CAR(x)));
  for (const char *op : boolOps) {
    if (strcmp(op, h) == 0) return true;
  }
  return false;
}

// TRUE for a logical/numeric literal that is 0 or 1
bool rxPruneIsBoolLiteral(SEXP x) {
  if (Rf_length(x) != 1) return false;
  double d;
  if (TYPEOF(x) == LGLSXP) {
    if (LOGICAL(x)[0] == NA_LOGICAL) return false;
    d = LOGICAL(x)[0];
  } else if (TYPEOF(x) == INTSXP) {
    if (INTEGER(x)[0] == NA_INTEGER) return false;
    d = INTEGER(x)[0];
  } else if (TYPEOF(x) == REALSXP) {
    d = REAL(x)[0];
  } else {
    return false;
  }
  return d == 0.0 || d == 1.0;
}

// TRUE when the condition `x` is already 0 or 1 (mirrors .rxPruneIsBool())
bool rxPruneIsBool(SEXP x) {
  while (TYPEOF(x) == LANGSXP && Rf_length(x) == 2 &&
         TYPEOF(CAR(x)) == SYMSXP && strcmp(CHAR(PRINTNAME(CAR(x))), "(") == 0) {
    x = CADR(x);
  }
  if (TYPEOF(x) == LANGSXP) {
    // 1-(c) and c1*c2 of 0/1 conditions, as rxPrune() writes nested and else
    // branches, are 0/1 too, so a second prune leaves them alone (#2002)
    if (Rf_length(x) == 3 && TYPEOF(CAR(x)) == SYMSXP) {
      const char *h = CHAR(PRINTNAME(CAR(x)));
      SEXP a = CADR(x), b = CADDR(x);
      if (strcmp(h, "-") == 0 && TYPEOF(a) == REALSXP && Rf_length(a) == 1 &&
          REAL(a)[0] == 1.0) {
        return rxPruneIsBool(b);
      }
      if (strcmp(h, "*") == 0) return rxPruneIsBool(a) && rxPruneIsBool(b);
    }
    return rxPruneIsBoolCall(x);
  }
  return rxPruneIsBoolLiteral(x);
}

// a condition that is not already 0/1 is tested as `(cond)!=0`
std::string rxPruneCond(rxPruneState &st, SEXP x) {
  std::string ret = rxPruneWalk(st, x);
  if (rxPruneIsBool(x)) return ret;
  return "(" + ret + ")!=0";
}

std::string rxPruneIf(rxPruneState &st, SEXP x, int n, const char *) {
  st.ifs.push_back(rxPruneCond(st, rxPruneArg(x, 1)));
  st.ifCond.push_back(st.ifs.back());
  st.ifElse.push_back(false);
  std::string ret;
  if (n == 4) {
    size_t logStart = st.lhsLog.size();
    std::string ret1 = rxPruneWalk(st, rxPruneArg(x, 2));
    st.ifs.back() = "1-(" + st.ifs.back() + ")";
    st.ifElse.back() = true;
    std::unordered_set<std::string> newEls(st.lhsLog.begin() + logStart,
                                           st.lhsLog.end());
    const std::unordered_set<std::string> *oldEls = st.els;
    st.els = &newEls;
    std::string ret2 = rxPruneWalk(st, rxPruneArg(x, 3));
    st.els = oldEls;
    ret = ret1 + "\n" + ret2;
  } else if (n == 3) {
    ret = rxPruneWalk(st, rxPruneArg(x, 2));
  } else {
    throw rxPruneUnsupported();
  }
  st.ifs.pop_back();
  st.ifCond.pop_back();
  st.ifElse.pop_back();
  return ret;
}

// alag(), f(), rate(), dur(), mtime() are assigned, never read: inside if/else the R
// walker carries them through a hidden helper variable
bool rxPruneIsDoseModifier(SEXP lhs) {
  if (TYPEOF(lhs) != LANGSXP || TYPEOF(CAR(lhs)) != SYMSXP) return false;
  const char *name = CHAR(PRINTNAME(CAR(lhs)));
  return strcmp(name, "alag") == 0 || strcmp(name, "lag") == 0 ||
         strcmp(name, "f") == 0 || strcmp(name, "F") == 0 ||
         strcmp(name, "rate") == 0 || strcmp(name, "dur") == 0 || strcmp(name, "mtime") == 0;
}

// The assigned value, `lev` being its string level (0 when not a string)
std::string rxPruneValue(rxPruneState &st, SEXP rhs, int lev) {
  return lev ? rxPruneNum(lev) : rxPruneWalk(st, rhs);
}

// One ifelse() per enclosing condition around `v`, `fb` in the branch not taken
std::string rxPruneIfelseChain(rxPruneState &st, std::string v,
                               const std::string &fb) {
  for (size_t i = st.ifCond.size(); i-- > 0;) {
    std::string yes = v, no = fb;
    if (st.ifElse[i]) std::swap(yes, no);
    v = "ifelse((" + st.ifCond[i] + "), " + yes + ", " + no + ")";
  }
  return v;
}

// An assignment inside if/else
std::string rxPruneAssignIf(rxPruneState &st, SEXP lhs, SEXP rhs, int lev,
                            const char *op) {
  std::string f2 = rxPruneWalk(st, lhs);
  // R checks `.def1` before pruning the rhs
  bool defined = st.def1.count(f2) > 0;
  std::string v = rxPruneValue(st, rhs, lev);
  // ifelse() keeps a NA/Inf in the branch not taken out of the result,
  // which an indicator blend c*a+(1-c)*b would not (#2002); nesting one
  // ifelse() per condition (an else branch in the `no` slot) lets
  // symengine fold an if/else if/else chain
  bool keep = defined || (st.els != nullptr && st.els->count(f2));
  v = rxPruneIfelseChain(st, v, keep ? f2 : std::string("0"));
  st.def1.insert(f2);
  return f2 + op + v;
}

std::string rxPruneAssign(rxPruneState &st, SEXP x, int, const char *op) {
  SEXP lhs = rxPruneArg(x, 1), rhs = rxPruneArg(x, 2);
  if (!st.ifs.empty() && rxPruneIsDoseModifier(lhs)) throw rxPruneUnsupported();
  int lev = rxPruneStrLevel(st, lhs, rhs);
  if (TYPEOF(lhs) == SYMSXP) st.lhsLog.push_back(CHAR(PRINTNAME(lhs)));
  if (!st.ifs.empty()) return rxPruneAssignIf(st, lhs, rhs, lev, op);
  std::string f2 = rxPruneWalk(st, lhs);
  st.def1.insert(f2);
  return f2 + op + rxPruneValue(st, rhs, lev);
}

bool rxPruneIsAdaptive(SEXP head) {
  const char *name = CHAR(PRINTNAME(head));
  for (const char *fn : rxPruneAdaptiveFns) {
    if (strcmp(fn, name) == 0) return true;
  }
  return false;
}

std::string rxPruneCaptureCall(rxPruneState &st, SEXP x) {
  rxPruneCapture c;
  c.condition = st.ifs.empty() ? std::string("1") : rxPruneIfProduct(st);
  c.capVar = "rxCaptureId" + std::to_string(st.captures.size() + 1);
  c.original = rxPruneDeparse(st, x);
  for (unsigned char ch : c.original) {
    if (ch > 127) throw rxPruneUnsupported();
  }
  st.lhsLog.push_back(c.capVar);
  st.captures.push_back(c);
  return c.capVar + " <- " + c.condition;
}

std::string rxPruneBracket(rxPruneState &, SEXP x, int, const char *) {
  SEXP type = rxPruneArg(x, 1), idx = rxPruneArg(x, 2);
  // as.character() of a missing argument errors in R
  if (TYPEOF(type) != SYMSXP || type == R_MissingArg || idx == R_MissingArg) {
    throw rxPruneUnsupported();
  }
  std::string t = CHAR(PRINTNAME(type));
  for (char &ch : t) {
    if ((unsigned char)ch > 127) throw rxPruneUnsupported();
    ch = (char)toupper((unsigned char)ch);
  }
  std::string i;
  if (TYPEOF(idx) == SYMSXP) {
    i = CHAR(PRINTNAME(idx));
  } else if (TYPEOF(idx) == STRSXP && Rf_length(idx) == 1) {
    i = CHAR(STRING_ELT(idx, 0));
  } else if (rxPruneIsAtomic(idx)) {
    i = rxPruneAsChar(idx);
  } else {
    throw rxPruneUnsupported();
  }
  return t + "[" + i + "]";
}

std::string rxPruneGeneric(rxPruneState &st, SEXP x) {
  std::string ret = rxPruneWalk(st, CAR(x)) + "(";
  bool first = true;
  for (SEXP a = CDR(x); a != R_NilValue; a = CDR(a)) {
    if (!first) ret += ", ";
    ret += rxPruneWalk(st, CAR(a));
    first = false;
  }
  return ret + ")";
}

std::string rxPruneParen(rxPruneState &st, SEXP x, int, const char *) {
  return "(" + rxPruneWalk(st, rxPruneArg(x, 1)) + ")";
}

std::string rxPruneBrace(rxPruneState &st, SEXP x, int, const char *) {
  std::string ret;
  bool first = true;
  for (SEXP a = CDR(x); a != R_NilValue; a = CDR(a)) {
    if (!first) ret += "\n";
    ret += rxPruneWalk(st, CAR(a));
    first = false;
  }
  return ret;
}

// `==`/`!=`: a string compared with a string variable becomes its level
std::string rxPruneEqNe(rxPruneState &st, SEXP x, int, const char *op) {
  SEXP a = rxPruneArg(x, 1), b = rxPruneArg(x, 2);
  int levA = rxPruneStrLevel(st, b, a);
  int levB = rxPruneStrLevel(st, a, b);
  std::string ra = levA ? rxPruneNum(levA) : rxPruneOperand(st, a, 9, 'l');
  std::string rb = levB ? rxPruneNum(levB) : rxPruneOperand(st, b, 9, 'r');
  return ra + op + rb;
}

std::string rxPruneOperand(rxPruneState &st, SEXP x, int prec, char side) {
  std::string ret = rxPruneWalk(st, x);
  if (rxPruneNeedParen(x, prec, side)) return "(" + ret + ")";
  return ret;
}

std::string rxPruneInfix(rxPruneState &st, SEXP x, int, const char *op) {
  int prec = rxPruneInfixPrec(op);
  std::string ra = rxPruneOperand(st, rxPruneArg(x, 1), prec, 'l');
  std::string rb = rxPruneOperand(st, rxPruneArg(x, 2), prec, 'r');
  // `a<-b` would read as an assignment
  if (strcmp(op, "<") == 0 && !rb.empty() && rb[0] == '-') rb = "(" + rb + ")";
  return ra + op + rb;
}

std::string rxPruneMod(rxPruneState &st, SEXP x, int, const char *) {
  std::string ra = rxPruneModOperand(rxPruneWalk(st, rxPruneArg(x, 1)));
  return ra + "%%" + rxPruneModOperand(rxPruneWalk(st, rxPruneArg(x, 2)));
}

// `+`, `-`, `*`, `/`, `^`: binary, or unary when not of length 3
std::string rxPruneArith(rxPruneState &st, SEXP x, int n, const char *op) {
  if (n == 3) return rxPruneInfix(st, x, n, op);
  return op + rxPruneOperand(st, rxPruneArg(x, 1), 14, 'u');
}

std::string rxPruneIfelse(rxPruneState &st, SEXP x, int, const char *) {
  std::string f2 = rxPruneCond(st, rxPruneArg(x, 1));
  std::string f3 = rxPruneWalk(st, rxPruneArg(x, 2));
  std::string f4 = rxPruneWalk(st, rxPruneArg(x, 3));
  return "ifelse(" + f2 + ", " + f3 + ", " + f4 + ")";
}

std::string rxPruneCall(rxPruneState &st, SEXP x) {
  SEXP h = CAR(x);
  int n = Rf_length(x);
  if (TYPEOF(h) != SYMSXP) {
    // R's adaptive check errors on a non-symbol head; let R report it
    if (st.capture) throw rxPruneUnsupported();
    return rxPruneGeneric(st, x);
  }
  auto it = st.ops.find(h);
  if (it != st.ops.end()) {
    if (n < it->second.minN) throw rxPruneUnsupported();
    return it->second.fn(st, x, n, CHAR(PRINTNAME(h)));
  }
  if (st.capture && rxPruneIsAdaptive(h)) return rxPruneCaptureCall(st, x);
  return rxPruneGeneric(st, x);
}

std::string rxPruneWalk(rxPruneState &st, SEXP x) {
  switch (TYPEOF(x)) {
  case SYMSXP:
    // a missing argument errors in R's lapply()
    if (x == R_MissingArg) throw rxPruneUnsupported();
    return std::string(CHAR(PRINTNAME(x)));
  case STRSXP:
    return rxPruneDeparse(st, x);
  case LANGSXP:
    return rxPruneCall(st, x);
  default:
    if (rxPruneIsAtomic(x)) return rxPruneAsChar(x);
    throw rxPruneUnsupported();
  }
}

void rxPruneAddOps(rxPruneState &st, const char *const *names, int nNames,
                   rxPruneHandler fn, int minN) {
  for (int i = 0; i < nNames; ++i) {
    st.ops[Rf_install(names[i])] = rxPruneOp{fn, minN};
  }
}

void rxPruneInitOps(rxPruneState &st) {
  const char *const cmp[] = {">=", "<=", ">", "<", "&&", "||", "&", "|"};
  const char *const eq[] = {"==", "!="};
  const char *const assign[] = {"=", "<-", "~"};
  const char *const arith[] = {"*", "^", "+", "-", "/"};
  const char *const sIf[] = {"if"};
  const char *const paren[] = {"("};
  const char *const brace[] = {"{"};
  const char *const mod[] = {"%%"};
  const char *const ifelse[] = {"ifelse"};
  const char *const bracket[] = {"["};
  rxPruneAddOps(st, cmp, 8, rxPruneInfix, 3);
  rxPruneAddOps(st, eq, 2, rxPruneEqNe, 3);
  rxPruneAddOps(st, assign, 3, rxPruneAssign, 3);
  rxPruneAddOps(st, arith, 5, rxPruneArith, 2);
  rxPruneAddOps(st, sIf, 1, rxPruneIf, 0);
  rxPruneAddOps(st, paren, 1, rxPruneParen, 2);
  rxPruneAddOps(st, brace, 1, rxPruneBrace, 0);
  rxPruneAddOps(st, mod, 1, rxPruneMod, 3);
  rxPruneAddOps(st, ifelse, 1, rxPruneIfelse, 4);
  rxPruneAddOps(st, bracket, 1, rxPruneBracket, 3);
  st.sDeparse1 = Rf_install("deparse1");
  st.sQuote = Rf_install("quote");
}

// TRUE when `strAssign` is what rxModelVars() gives: unnamed character
// levels keyed by variable names.  Otherwise R's deparse1()/identical()
// matching could differ from the symbol/string matching here.
bool rxPruneStrAssignOk(SEXP strAssign, SEXP strNames) {
  if (Rf_isNull(strAssign)) return true;
  if (TYPEOF(strAssign) != VECSXP) return false;
  int n = Rf_length(strAssign);
  if (n == 0) return true;
  if (TYPEOF(strNames) != STRSXP) return false;
  const char *const reserved[] = {"TRUE", "FALSE", "NA", "NULL", "Inf", "NaN"};
  for (int i = 0; i < n; ++i) {
    SEXP lev = VECTOR_ELT(strAssign, i);
    SEXP nm = STRING_ELT(strNames, i);
    if (TYPEOF(lev) != STRSXP || nm == NA_STRING ||
        !Rf_isNull(Rf_getAttrib(lev, R_NamesSymbol)) ||
        !rxPruneIsIdent(CHAR(nm))) {
      return false;
    }
    for (const char *r : reserved) {
      if (strcmp(r, CHAR(nm)) == 0) return false;
    }
  }
  return true;
}

// Runs the walk; false when the expression needs the R walker.
bool rxPruneRun(rxPruneState &st, SEXP expr, std::string &out) {
  try {
    out = rxPruneWalk(st, expr);
  } catch (...) {
    // rxPruneUnsupported, or std::bad_alloc
    return false;
  }
  // R marks the encoding of non-ASCII text; leave that to the R walker
  for (unsigned char c : out) {
    if (c > 127) return false;
  }
  return true;
}

} // namespace

// Prune the parsed expression `expr` (quoted `{...}` of rxNorm() text) with the
// model's `strAssign`; `capture` turns on adaptive-dosing capture.  Returns the
// pruned text (with a `capturedEvid` attribute when any call was captured), or
// NULL when the R walker has to be used.
extern "C" SEXP _rxode2_rxPruneC(SEXP expr, SEXP strAssign, SEXP capture) {
  rxProtect rx_protect;
  rxPruneState st;
  rxPruneInitOps(st);
  st.strAssign = strAssign;
  st.strNames = TYPEOF(strAssign) == VECSXP
                    ? Rf_getAttrib(strAssign, R_NamesSymbol)
                    : R_NilValue;
  if (TYPEOF(expr) != LANGSXP || !rxPruneStrAssignOk(strAssign, st.strNames)) {
    return R_NilValue;
  }
  st.capture = Rf_asLogical(capture) == 1;
  st.els = nullptr;
  std::string out;
  if (!rxPruneRun(st, expr, out)) return R_NilValue;
  SEXP ret = rx_protect.protect(Rf_mkString(out.c_str()));
  if (!st.captures.empty()) {
    int nc = (int)st.captures.size();
    SEXP lst = rx_protect.protect(Rf_allocVector(VECSXP, nc));
    SEXP nms = rx_protect.protect(Rf_allocVector(STRSXP, 4));
    SET_STRING_ELT(nms, 0, Rf_mkChar("id"));
    SET_STRING_ELT(nms, 1, Rf_mkChar("original"));
    SET_STRING_ELT(nms, 2, Rf_mkChar("condition"));
    SET_STRING_ELT(nms, 3, Rf_mkChar("capVar"));
    for (int i = 0; i < nc; ++i) {
      SEXP e = Rf_allocVector(VECSXP, 4);
      SET_VECTOR_ELT(lst, i, e);
      SET_VECTOR_ELT(e, 0, Rf_ScalarInteger(i + 1));
      SET_VECTOR_ELT(e, 1, Rf_mkString(st.captures[i].original.c_str()));
      SET_VECTOR_ELT(e, 2, Rf_mkString(st.captures[i].condition.c_str()));
      SET_VECTOR_ELT(e, 3, Rf_mkString(st.captures[i].capVar.c_str()));
      Rf_setAttrib(e, R_NamesSymbol, nms);
    }
    Rf_setAttrib(ret, Rf_install("capturedEvid"), lst);
  }
  return ret;
}
