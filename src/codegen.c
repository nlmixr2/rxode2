#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "codegen.h"
#include "rxProtect.h"
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

/**
 * Generates a random string of 4 alphanumeric characters.
 *
 * The returned string is null-terminated and consists of characters
 * from the set [0-9, A-Z, a-z]. The pointer returned by this function
 * points to a global buffer, `_gbuf.s`, whose contents may be overwritten
 * by subsequent calls to this function or other functions that use `_gbuf`.
 *
 * @return A pointer to the global buffer containing the random string.
 */
char * genRandomChar(void) {
  const char digits[] = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";
  // 62 digits
  for (int j = 0; j < 4; j++) {
    _gbuf.s[j] = digits[(int)floor(Rf_runif(0, 62))];
  }
  _gbuf.s[4] = 0;
  return _gbuf.s;
}

SEXP _rxode2parse_rxFunctionName;
SEXP _rxode2parse_functionName;
SEXP _rxode2parse_functionType;
SEXP _rxode2parse_functionPackageName;
SEXP _rxode2parse_functionPackageFunction;
SEXP _rxode2parse_functionArgMin;
SEXP _rxode2parse_functionArgMax;
SEXP _rxode2parse_functionThreadSafe;
SEXP _rxode2parse_functionGpuSafe = NULL;
SEXP _rxode2parse_funNameGpuSafe = NULL;

SEXP _rxode2parse_funName;
SEXP _rxode2parse_funNameInt;

SEXP _rxode2parse_packages;

#undef df

SEXP getRxode2ParseDfBuiltin(void);

// Event ("jump") sensitivities: per-model C assignment lines for the dLag/dF
// functions, generated in R (.rxEventSensCLines) and passed as arguments to
// _rxode2_codegen() (set at the top of that function).  NULL/empty -> the
// dLag/dF functions emit only the preamble and leave the buffer untouched.
// Cleared after each codegen so they never leak to the next model.
char *_es_dLagCode = NULL;
char *_es_dFCode = NULL;
char *_es_dRateCode = NULL;
char *_es_dDurCode = NULL;
char *_es_d2FCode = NULL;
char *_es_d2LagCode = NULL;
char *_es_d2RateCode = NULL;
char *_es_d2DurCode = NULL;
char *_es_d3FCode = NULL;
char *_es_dFQCode = NULL;
char *_es_dLagJacCode = NULL;
char *_es_dLagQCode = NULL;
char *_es_dDurQCode = NULL;
char *_es_dMtCode = NULL;

static void _es_freeCode(void) {
  if (_es_dLagCode != NULL) { free(_es_dLagCode); _es_dLagCode = NULL; }
  if (_es_dFCode != NULL) { free(_es_dFCode); _es_dFCode = NULL; }
  if (_es_dRateCode != NULL) { free(_es_dRateCode); _es_dRateCode = NULL; }
  if (_es_dDurCode != NULL) { free(_es_dDurCode); _es_dDurCode = NULL; }
  if (_es_d2FCode != NULL) { free(_es_d2FCode); _es_d2FCode = NULL; }
  if (_es_d2LagCode != NULL) { free(_es_d2LagCode); _es_d2LagCode = NULL; }
  if (_es_d2RateCode != NULL) { free(_es_d2RateCode); _es_d2RateCode = NULL; }
  if (_es_d2DurCode != NULL) { free(_es_d2DurCode); _es_d2DurCode = NULL; }
  if (_es_d3FCode != NULL) { free(_es_d3FCode); _es_d3FCode = NULL; }
  if (_es_dFQCode != NULL) { free(_es_dFQCode); _es_dFQCode = NULL; }
  if (_es_dLagJacCode != NULL) { free(_es_dLagJacCode); _es_dLagJacCode = NULL; }
  if (_es_dLagQCode != NULL) { free(_es_dLagQCode); _es_dLagQCode = NULL; }
  if (_es_dDurQCode != NULL) { free(_es_dDurQCode); _es_dDurQCode = NULL; }
  if (_es_dMtCode != NULL) { free(_es_dMtCode); _es_dMtCode = NULL; }
}

// Persistent copy of an R string (malloc, not R_alloc: must survive past the
// codegen .Call setup).  Portable replacement for strdup (which is POSIX-only).
static char *_es_dup(SEXP s) {
  if (TYPEOF(s) != STRSXP || Rf_length(s) != 1) return NULL;
  const char *src = CHAR(STRING_ELT(s, 0));
  size_t n = strlen(src) + 1;
  char *dst = (char *) malloc(n);
  if (dst != NULL) memcpy(dst, src, n);
  return dst;
}

/* The translation table (and _goodFuns) has to stay alive for the whole parse,
   but an R error can longjmp out of the parse between the point it is claimed
   and the matching _rxode2parse_unprotect() -- not every error path unwinds
   through that call.  R releases the PROTECT stack on such an unwind while
   this counter stays set, so the NEXT parse's _rxode2parse_unprotect() would
   UNPROTECT entries it no longer owns and pop the caller's own protections off
   the stack.  That corrupts the stack for whoever called us: on macOS it
   surfaced as "R_Reprotect: only 137 protected items, can't reprotect index
   143" thrown out of vapply(), which holds a PROTECT_INDEX across the calls it
   makes.

   R_PreserveObject is not undone by an unwind, so the objects and the count
   stay in step across an error and releasing them stays correct either way.
   The list is fixed and short (9 + 3 translation entries, plus _goodFuns). */
#define RXP_MAX_PRESERVED 32
static SEXP _rxode2parse_pres[RXP_MAX_PRESERVED];
int _rxode2parse_protected = 0;

SEXP _rxode2parse_preserve(SEXP x) {
  /* unreachable with the fixed list above; never preserve what we cannot
     release, since that would leak the object instead of the stack */
  if (_rxode2parse_protected >= RXP_MAX_PRESERVED) return x;
  R_PreserveObject(x);
  _rxode2parse_pres[_rxode2parse_protected++] = x;
  return x;
}

/* The getters' frames may be unreferenced (the builtin one is rebuilt per call)
   and _rxode2parse_preserve() allocates, so protect each frame until its columns
   are claimed; the protection is released before returning, never crossing the
   parse. */
// The optional gpuSafe column, found by name and returned as an integer
// vector; NULL (no function is gpu safe) when it is missing or not numeric
static SEXP rxgGpuSafeColumn(SEXP df) {
  SEXP nm = Rf_getAttrib(df, R_NamesSymbol);
  if (TYPEOF(nm) != STRSXP) return NULL;
  for (int i = Rf_length(nm); i--;) {
    if (strcmp(CHAR(STRING_ELT(nm, i)), "gpuSafe")) continue;
    SEXP col = VECTOR_ELT(df, i);
    switch (TYPEOF(col)) {
    case INTSXP:
      return _rxode2parse_preserve(col);
    case LGLSXP:
    case REALSXP: {
      // R_PreserveObject() allocates, so hold the copy until it is preserved
      rxProtectGuard;
      SEXP ret = _rxode2parse_preserve(rxP(Rf_coerceVector(col, INTSXP)));
      rxUPAll();
      return ret;
    }
    default:
      return NULL;
    }
  }
  return NULL;
}

void _rxode2parse_assignTranslationBuiltin(void) {
  rxProtectGuard;
  SEXP df = rxP(getRxode2ParseDfBuiltin());
  _rxode2parse_funName = _rxode2parse_preserve(VECTOR_ELT(df, 0));
  _rxode2parse_funNameInt = _rxode2parse_preserve(VECTOR_ELT(df, 1));
  _rxode2parse_funNameGpuSafe = rxgGpuSafeColumn(df);
  rxUP(1);
}

void _rxode2parse_assignTranslation(SEXP df) {
  rxProtectGuard;
  rxP(df);
  _rxode2parse_unprotect();
  _rxode2parse_rxFunctionName = _rxode2parse_preserve(VECTOR_ELT(df, 0));
  _rxode2parse_functionName = _rxode2parse_preserve(VECTOR_ELT(df, 1));
  _rxode2parse_functionType = _rxode2parse_preserve(VECTOR_ELT(df, 2));
  _rxode2parse_functionPackageName = _rxode2parse_preserve(VECTOR_ELT(df, 3));
  _rxode2parse_functionPackageFunction = _rxode2parse_preserve(VECTOR_ELT(df, 4));
  _rxode2parse_functionArgMin = _rxode2parse_preserve(VECTOR_ELT(df, 5));
  _rxode2parse_functionArgMax = _rxode2parse_preserve(VECTOR_ELT(df, 6));
  _rxode2parse_functionThreadSafe = _rxode2parse_preserve(VECTOR_ELT(df, 7));
  // gpuSafe is optional: without it no registered function is gpu safe
  _rxode2parse_functionGpuSafe = rxgGpuSafeColumn(df);
  _rxode2parse_assignTranslationBuiltin();
  rxUP(1);
}

void _rxode2parse_unprotect(void) {
#ifdef RXODE2_DEBUG_PROTECT
  if (_rxode2parse_protected != 0)
    REprintf("parse claim imbalance: %d outstanding at release (%s:%d)\n",
             _rxode2parse_protected, __FILE__, __LINE__);
#endif
  while (_rxode2parse_protected > 0) {
    _rxode2parse_protected--;
    R_ReleaseObject(_rxode2parse_pres[_rxode2parse_protected]);
    _rxode2parse_pres[_rxode2parse_protected] = NULL;
  }
}

#include "codegen2.h"
#include "pkTime.h"
#include "codegenSlice.h"
#include "parseSubjConst.h"
#include "subjConst.h"
#include "../inst/include/rxMemAlloc.h"

int rxAlagReadsState(void) {
  return cslAlagReadsState();
}

// Device units computed by rxg_pre() (#1901): the subject-level units of
// subjConst.h.  _rxgUnitK[u] is unit u's flag in rxg_ctx.preOk (-1 when it
// stays in rxg_dydt()/rxg_jac()), _rxgUnitVal[u] its first value in
// rxg_ctx.pre, _rxgUnitSame[u] 1 when rxg_jac() emits the same lines;
// _rxgPreMode emits rxg_pre() itself
static int *_rxgUnitK = NULL;
static int *_rxgUnitVal = NULL;
static int *_rxgUnitSame = NULL;
static int _rxgNPre = 0;  // values
static int _rxgNPreU = 0; // units
static int _rxgPreMode = 0;
static int _rxgOpenEnd = -1; // last line of the unit whose else branch is open

static inline void rxgPreReset(void) {
  _rxgUnitK = _rxgUnitVal = _rxgUnitSame = NULL;
  _rxgNPre = _rxgNPreU = 0;
  _rxgPreMode = 0;
  _rxgOpenEnd = -1;
}

// the transform-both-sides values come from the request, not the parameters
static inline int rxgUnitReadsTbs(int u) {
  static const char *tbs[] = {"rx_lambda_", "rx_yj_", "rx_hi_", "rx_low_", NULL};
  for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
    for (int r = tb.lnR0[l]; r < tb.lnR0[l] + tb.lnRn[l]; ++r) {
      for (int k = 0; tbs[k] != NULL; ++k) {
        if (!strcmp(tb.ss.line[tb.lnRef[r]], tbs[k])) return 1;
      }
    }
  }
  return 0;
}

// Classify the device units for rxg_pre(); returns the number of values
static int rxgPreClassify(void) {
  rxgPreReset();
  int n = sbPm.n;
  if (n <= 0) return 0;
  scClassify(1);
  int nu = scInfo.nUnit;
  _rxgUnitK = (int*)rxMemRalloc(fixed, nu + 1, sizeof(int));
  _rxgUnitVal = (int*)rxMemRalloc(fixed, nu + 1, sizeof(int));
  _rxgUnitSame = (int*)rxMemRalloc(fixed, nu + 1, sizeof(int));
  for (int u = 0; u < nu; ++u) {
    _rxgUnitK[u] = -1;
    _rxgUnitVal[u] = 0;
    _rxgUnitSame[u] = 1;
    if (!scInfo.uCand[u] || scInfo.uOutN[u] == 0 || rxgUnitReadsTbs(u)) continue;
    _rxgUnitK[u] = _rxgNPreU++;
    _rxgUnitVal[u] = _rxgNPre;
    _rxgNPre += scInfo.uOutN[u];
    for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
      if (strcmp(sbPm.line[l], sbPmDt.line[l])) _rxgUnitSame[u] = 0;
    }
  }
  return _rxgNPre;
}

// the hoisted unit starting on line i, -1 when none
static inline int rxgPreUnitAt(int i) {
  if (_rxgUnitK == NULL || i >= scInfo.nLine) return -1;
  int u = scInfo.unit[i];
  if (scInfo.uStart[u] != i || _rxgUnitK[u] < 0) return -1;
  return u;
}

// rxg_preOk(): a unit's rxg_pre() value holds over the interval when none of
// its leaf parameters (a time-varying covariate) moves within it
static void rxgPreOkFn(sbuf *out) {
  sAppend(out, "// which units' rxg_pre() values hold over the interval\n"
          "RXG_FN void rxg_preOk(rxg_ctx *c)\n{\n  int _c0 = (c->covType == 0);\n  (void)_c0;\n");
  for (int u = 0; u < scInfo.nUnit; ++u) {
    int k = _rxgUnitK[u];
    if (k < 0) continue;
    sAppend(out, "  c->preOk[%d] = _c0 || (1", k);
    for (int j = 0; j < scInfo.uLeafN[u]; ++j) {
      int p = scInfo.leafPar[scInfo.uLeaf0[u] + j];
      sAppend(out, " && c->p0[%d] == c->p1[%d]", p, p);
    }
    sAppendN(out, ");\n", 3);
  }
  sAppendN(out, "}\n\n", 3);
}

// The leaf parameters of the hoisted units: the key of a subject's rxg_pre()
// values (rxg_round.h).  Writes RXG_NKEY, rxg_preKeySame() and
// rxg_preKeySave(); a NaN key never matches, so its values are recomputed.
static void rxgPreKeyFns(sbuf *hdr, sbuf *out) {
  int npar = 0;
  for (int k = 0; k < NV; ++k) {
    if (scInfo.parIdx[k] >= 0) npar++;
  }
  char *isKey = (char*)rxMemRalloc(fixed, npar + 1, sizeof(char));
  memset(isKey, 0, npar + 1);
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_rxgUnitK[u] < 0) continue;
    for (int j = 0; j < scInfo.uLeafN[u]; ++j) isKey[scInfo.leafPar[scInfo.uLeaf0[u] + j]] = 1;
  }
  sbuf same, save;
  sNull(&same); sIni(&same);
  sNull(&save); sIni(&save);
  int nKey = 0;
  for (int p = 0; p < npar; ++p) {
    if (!isKey[p]) continue;
    sAppend(&same, " && c->p0[%d] == k[%d]", p, nKey);
    sAppend(&save, "  k[%d] = c->p0[%d];\n", nKey, p);
    nKey++;
  }
  sAppend(hdr, "#define RXG_NKEY %d\n", nKey);
  sAppend(out, "// the parameters a subject's rxg_pre() values were computed from\n"
          "RXG_FN int rxg_preKeySame(const rxg_ctx *c, RXG_GLOBAL const double *k)\n{\n"
          "  (void)c;\n  (void)k;\n  return 1%s;\n}\n\n"
          "RXG_FN void rxg_preKeySave(const rxg_ctx *c, RXG_GLOBAL double *k)\n{\n"
          "  (void)c;\n  (void)k;\n%s}\n\n", same.s, save.s);
  sFree(&same);
  sFree(&save);
}

// Lines that read `time` as the record time (see pkTime.h); NULL when
// the function being generated never does.
static int *_pkLine = NULL;

// GPU (OpenCL C) device code: while _rxgDev is set, codegen(ode_dydt/ode_jac)
// emits rxg_dydt()/rxg_jac(), which read only their arguments (see
// inst/include/rxode2gpu/rxg_model.h).  _rxgHdr keeps the __DDT/_LHS_
// defines.  Whether a model can run as device code is decided while parsing
// (rxModelVars()$flags["gpuSafe"]); the lines skipped here only occur in
// models that are not.
static int _rxgDev = 0;
static sbuf _rxgHdr;

// Device code: opens rxg_pre()/rxg_dydt()/rxg_jac(); 1 when it did
static int rxgDevOpen(int show_ode) {
  if (!_rxgDev) return 0;
  if (show_ode == ode_dydt && _rxgPreMode) {
    sAppend(&sbOut, "// the lines that depend only on parameters, once per interval\nRXG_FN void rxg_pre(double __t, double *__zzStateVar__, double *__DDtStateVar__, const rxg_ctx *_rxg, double *_rxgPre)\n{\n  int _itwhile = 0;\n  (void)_itwhile;\n  int _cSub = 0;\n  (void)_cSub;\n  double t = __t + _rxg->curShift;\n  (void)t;\n  (void)__DDtStateVar__;\n");
    return 1;
  }
  if (show_ode == ode_dydt) {
    sAppend(&sbOut, "RXG_FN void rxg_dydt(double __t, double *__zzStateVar__, double *__DDtStateVar__, const rxg_ctx *_rxg)\n{\n  int _itwhile = 0;\n  (void)_itwhile;\n  int _cSub = 0;\n  (void)_cSub;\n  double t = __t + _rxg->curShift;\n  (void)t;\n");
    return 1;
  }
  if (show_ode == ode_jac) {
    sAppend(&sbOut, "RXG_FN void rxg_jac(double __t, double *__zzStateVar__, double *__PDStateVar__, int __NROWPD__, const rxg_ctx *_rxg)\n{\n  int _itwhile = 0;\n  (void)_itwhile;\n  int _cSub = 0;\n  (void)_cSub;\n  double t = __t + _rxg->curShift;\n  (void)t;\n  (void)__PDStateVar__;\n  (void)__NROWPD__;\n");
    return 1;
  }
  return 0;
}

// Device code: closes rxg_pre()/rxg_dydt()/rxg_jac(); 1 when it did
static int rxgDevClose(int show_ode) {
  if (!_rxgDev) return 0;
  if (show_ode != ode_dydt && show_ode != ode_jac) return 0;
  sAppendN(&sbOut,  "}\n\n", 3);
  return 1;
}

static inline void appendModelLine(int i, const char *line);

// does the function being generated keep a line of unit u (codegenSlice.h)?
static inline int rxgPreUnitKept(int u) {
  if (_cslKeep == NULL) return 1;
  for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
    if (_cslKeep[l]) return 1;
  }
  return 0;
}

// Device code, before line i.  rxg_pre() emits only the hoisted units' lines
// and stores each unit's values after its last line; rxg_dydt()/rxg_jac()
// load a hoisted unit's values when rxg_pre() computed them for the interval
// and otherwise run its lines:
//   if (_rxg->preOk[k]) { x = _rxg->pre[v]; ... } else { <the lines> }
// Returns 1 when line i is handled.
static int rxgPreLine(int i, int show_ode) {
  if (!_rxgDev || _rxgUnitK == NULL) return 0;
  if (_rxgOpenEnd >= 0 && i > _rxgOpenEnd) {
    sAppendN(&sbOut, "  }\n", 4);
    _rxgOpenEnd = -1;
  }
  if (i >= sbPm.n) return 1;
  int u = scInfo.unit[i];
  if (_rxgPreMode) {
    if (_rxgUnitK[u] < 0) return 1;
    appendModelLine(i, sbPm.line[i]);
    if (i != scInfo.uEnd[u]) return 1;
    for (int j = 0; j < scInfo.uOutN[u]; ++j) {
      sAppend(&sbOut, "  _rxgPre[%d] = ", _rxgUnitVal[u] + j);
      doDot(&sbOut, tb.ss.line[scInfo.outSym[scInfo.uOut0[u] + j]]);
      sAppendN(&sbOut, ";\n", 2);
    }
    return 1;
  }
  u = rxgPreUnitAt(i);
  if (u < 0 || (show_ode == ode_jac && !_rxgUnitSame[u]) || !rxgPreUnitKept(u)) return 0;
  sAppend(&sbOut, "  if (_rxg->preOk[%d]) {\n", _rxgUnitK[u]);
  for (int j = 0; j < scInfo.uOutN[u]; ++j) {
    sAppendN(&sbOut, "    ", 4);
    doDot(&sbOut, tb.ss.line[scInfo.outSym[scInfo.uOut0[u] + j]]);
    sAppend(&sbOut, " = _rxg->pre[%d];\n", _rxgUnitVal[u] + j);
  }
  sAppendN(&sbOut, "  } else {\n", 11);
  _rxgOpenEnd = scInfo.uEnd[u];
  return 0;
}

// Device code: the transform-both-sides values; the model may assign them,
// so per-call copies seeded from the context
static void rxgDevTbs(void) {
  if (!_rxgDev) return;
  sAppend(&sbOut, "  double _rxgLambda = _rxg->lambda, _rxgYj = _rxg->yj, _rxgHi = _rxg->logitHi, _rxgLow = _rxg->logitLow;\n");
  sAppend(&sbOut, "  (void)_rxgLambda; (void)_rxgYj; (void)_rxgHi; (void)_rxgLow;\n");
}

// Device code skips lines that read host solver state or print
static int rxgDevSkipLine(int lType) {
  if (!_rxgDev) return 0;
  switch (lType) {
  case TLIN:
  case TMTIME:
  case TEVID:
  case PPRN:
    return 1;
  default:
    return 0;
  }
}

// The functions the integrator calls between records (dydt, its Jacobian, the
// matrix exponential, inductive linearization) interpolate only the covariates
// they read: rdSplice() replaces their parameter update by
// _update_par_ptr_rd() with the parameters their emitted body names.
static int _rdPos = -1, _rdLen = 0, _rdPopA = 0, _rdPopB = 0;
static const char *_rdT = "__t";

static inline int rdIdStart(char c) {
  return isalpha((unsigned char)c) || c == '_';
}

static inline int rdIdChar(char c) {
  return isalnum((unsigned char)c) || c == '_';
}

// The parameter assignments `  name = _PP[j];` in s[a..b): names into nm/nl, j into jj
static int rdPopulated(const char *s, int a, int b, const char **nm, int *nl, int *jj, int mx) {
  int n = 0, k = a;
  while (k < b && n < mx) {
    int e = k;
    while (e < b && s[e] != '\n') e++;
    int i = k;
    while (i < e && s[i] == ' ') i++;
    int i0 = i;
    while (i < e && rdIdChar(s[i])) i++;
    int j = -1;
    if (i > i0 && sscanf(s + i, " = _PP[%d];", &j) == 1 && j >= 0) {
      nm[n] = s + i0; nl[n] = i - i0; jj[n] = j; n++;
    }
    k = e + 1;
  }
  return n;
}

// 1 when s[a..b) reads parameters other than through their names
static int rdDirect(const char *s, int a, int b) {
  for (int k = a; k + 4 <= b; ++k) {
    if (!strncmp(s + k, "_PP[", 4) || !strncmp(s + k, "_SYNC_sim", 9) ||
        !strncmp(s + k, "_update_par_ptr", 15)) return 1;
  }
  return 0;
}

// rd[i] = 1 for the names nm[i] that occur as an identifier in s[a..b)
static void rdMark(const char *s, int a, int b, const char **nm, const int *nl, int n, int *rd) {
  int k = a;
  while (k < b) {
    if (!rdIdStart(s[k]) || (k > 0 && rdIdChar(s[k - 1]))) {
      k++;
      continue;
    }
    int e = k;
    while (e < b && rdIdChar(s[e])) e++;
    // the _CMT macro reads CMT
    int k0 = (e - k == 4 && !strncmp(s + k, "_CMT", 4)) ? k + 1 : k;
    for (int i = 0; i < n; ++i) {
      if (nl[i] == e - k0 && !strncmp(nm[i], s + k0, nl[i])) rd[i] = 1;
    }
    k = e;
  }
}

// The masked update for the read flags rd of parameters jj; 0 when all are read
static int rdCall(sbuf *r, const int *rd, const int *jj, int n) {
  int nrd = 0, all = 1;
  for (int i = 0; i < n; ++i) {
    if (rd[i] && jj[i] + 1 > nrd) nrd = jj[i] + 1;
    if (!rd[i]) all = 0;
  }
  if (all) return 0;
  if (nrd == 0) {
    sAppend(r, "  _update_par_ptr_rd(%s, _cSub, _solveData, _idx, NULL, 0);\n", _rdT);
    return 1;
  }
  char *f = (char *)rxMemRalloc(fixed, nrd, sizeof(char));
  memset(f, 0, nrd);
  for (int i = 0; i < n; ++i) if (rd[i]) f[jj[i]] = 1;
  sAppend(r, "  static const unsigned char _rxRd[%d] = {", nrd);
  for (int j = 0; j < nrd; ++j) sAppend(r, j ? ",%d" : "%d", (int)f[j]);
  sAppend(r, "};\n  _update_par_ptr_rd(%s, _cSub, _solveData, _idx, _rxRd, %d);\n", _rdT, nrd);
  return 1;
}

// Replaces the parameter update of the function just written by the masked one
static void rdSplice(void) {
  if (_rdPos < 0) return;
  int pos = _rdPos, end = sbOut.o;
  _rdPos = -1;
  const char *s = sbOut.s;
  if (rdDirect(s, _rdPopB, end)) return;
  int mx = 0;
  for (int k = _rdPopA; k < _rdPopB; ++k) if (s[k] == '\n') mx++;
  if (mx == 0) return;
  const char **nm = (const char **)rxMemRalloc(fixed, mx, sizeof(char *));
  int *nl = (int *)rxMemRalloc(fixed, mx, sizeof(int));
  int *jj = (int *)rxMemRalloc(fixed, mx, sizeof(int));
  int *rd = (int *)rxMemRalloc(fixed, mx, sizeof(int));
  int n = rdPopulated(s, _rdPopA, _rdPopB, nm, nl, jj, mx);
  if (n == 0) return;
  memset(rd, 0, n * sizeof(int));
  rdMark(s, _rdPopB, end, nm, nl, n, rd);
  sbuf r;
  sNull(&r);
  sIni(&r);
  if (rdCall(&r, rd, jj, n)) {
    int tl = end - pos - _rdLen;
    char *tail = (char *)rxMemRalloc(fixed, tl + 1, sizeof(char));
    memcpy(tail, s + pos + _rdLen, tl);
    tail[tl] = '\0';
    sbOut.o = pos;
    sbOut.s[pos] = '\0';
    sAppendN(&sbOut, r.s, r.o);
    sAppendN(&sbOut, tail, tl);
  }
  sFree(&r);
}

// Marks the parameter update about to be written for rdSplice()
static void rdBegin(int show_ode) {
  if (show_ode == ode_dydt || show_ode == ode_jac || show_ode == ode_mexp ||
      show_ode == ode_indLinVec) {
    _rdPos = sbOut.o;
    _rdT = (show_ode == ode_mexp || show_ode == ode_indLinVec) ? "_t" : "__t";
  }
}

// The parameter update at the top of each generated function
static void writeUpdateParPtr(int show_ode) {
  _rdPos = -1;
  if (_rxgDev) {
    sAppend(&sbOut, "  double _rxgPP[RXG_NPAR1];\n  const double *_PP = rxg_par(_rxg, __t, _rxgPP);\n  (void)_PP;\n");
    return;
  }
  rdBegin(show_ode);
  if (show_ode == ode_dMt) {
    // the record's covariates, or those at __t when _esMtJump() flags an
    // evaluation beside the moving time (_dMtSave[-1])
    sAppend(&sbOut, "  _update_par_ptr(_dMtSave[-1] != 0.0 ? __t : NA_REAL, _cSub, _solveData, _idx);\n");
    return;
  }
  // dLagJac differentiates the right-hand side, so it reads the covariates
  // the right-hand side reads at its time; the other event-sensitivity
  // functions read them at the dose record, as alag()/F() do
  if (ode_is_es_dcode(show_ode) && show_ode != ode_dLagJac) show_ode = ode_lag;
  switch (show_ode) {
  case ode_ini:
    sAppendN(&sbOut, "  _update_par_ptr(0.0, _cSub, _solveData, _idx);\n", 49);
    break;
  case ode_lag:
  case ode_rate:
  case ode_dur:
  case ode_mtime:
  case ode_past:
    // functional lag, rate, duration, mtime, past-history, event-sensitivity dLag/dF
    sAppendN(&sbOut, "  _update_par_ptr(NA_REAL, _cSub, _solveData, _idx);\n", 53);
    break;
  case ode_indLinVec:
  case ode_mexp:
    sAppendN(&sbOut, "  _update_par_ptr(_t, _cSub, _solveData, _idx);\n", 48);
    break;
  default:
    sAppendN(&sbOut, "  _update_par_ptr(__t, _cSub, _solveData, _idx);\n", 49);
  }
}

// _tPK: the time PK-type statements read (pkTime.h); only the functions
// the integrator calls between records read the record time
static void writePkTime(int show_ode) {
  _pkLine = NULL;
  switch (show_ode) {
  case ode_dydt:
  case ode_jac:
  case ode_mexp:
  case ode_indLinVec:
    break;
  default:
    return;
  }
  int *pkLine = (int*)R_alloc(sbPm.n > 0 ? sbPm.n : 1, sizeof(int));
  if (pkTimeClassify(pkLine) <= 0) return;
  _pkLine = pkLine;
  if (_rxgDev) {
    sAppend(&sbOut, "  double _tPK = (_rxg->nonmem ? _rxg->tpk : t);\n  (void)_tPK;\n");
  } else {
    sAppend(&sbOut, "  double _tPK = _rxPkTime(t, _cSub, _solveData);\n  (void)_tPK;\n");
  }
}

static inline void appendModelLine(int i, const char *line) {
  if (_pkLine != NULL && _pkLine[i]) {
    sAppendN(&sbOut, "  ", 2);
    pkTimeAppendLine(&sbOut, line);
  } else {
    sAppend(&sbOut, "  %s", line);
  }
}

SEXP _rxode2_rxQs(SEXP);
SEXP _rxode2_rxQr(SEXP);
SEXP getRxode2ParseDf(void);
SEXP getRxode2ParseGetPointerAssignment(void);

static FILE *fpIO;

/* when prnt_vars() is called, user defines the behavior in "case" */
void prnt_vars(int scenario, int lhs, const char *pre_str, const char *post_str, int show_ode) {
  int i, j;
  char *buf;
  sAppend(&sbOut, "%s", pre_str);
  if (scenario == print_double || scenario == print_void){
    printDdtDefine(show_ode, scenario);
    printPDStateVar(show_ode, scenario);
  }
  for (i=0, j=0; i<NV; i++) {
    if (shouldSkipPrintLhsI(scenario, lhs, i)) continue;
    buf = tb.ss.line[i];
    switch(scenario) {
    case print_paramLags: // Case 5 is for using #define lag_var(x)
      printParamLags(buf, &j, i);
      break;
    case print_lhsLags: // Case 4 is for using #define lag_var(x)
      printLhsLag(buf, &j, i);
      break;
    case print_lastLhsValue: // Case 3 is for using the last lhs value
      printLastLhsValue(buf, &j);
      break;
    case print_double:   // Case 0 is for declaring the variables
      printDoubleDeclaration(buf);
      break;
    case print_void: // Case 2 is for suppressing all the warnings for the variables by using (void)var;
      // See https://stackoverflow.com/questions/1486904/how-do-i-best-silence-a-warning-about-unused-variables
      printVoidDeclaration(buf);
      break;
    case print_populateParameters:
      // Case 1 is for declaring the par_ptr.
      printPopulateParameters(buf, &j, &i);
      break;
    case print_simeps:
      // Case 15 is for declaring eps the sync parameters
      printSimEps(buf, &j);
      break;
    case print_simeta:
      // Case 16 is for declaring eta the sync parameters
      printSimEta(buf, &j);
      break;
    default: break;
    }
  }
  sAppend(&sbOut, "%s", post_str);
}



// The model's states and lhs count, for the threshold-crossing registration
static SEXP _rxCrossState = NULL;
static int _rxCrossNlhs = 0;

// A model with crossTime()/crossValue() tells rxode2 its dydt()/calc_lhs()
// and states when it loads (on = 1) and unloads (on = 0), so the solver probes
// the model it is solving even when a caller swaps models (src/cross.cpp)
static void printCrossReg(const char *prefix) {
  int n = _rxCrossState == NULL ? 0 : Rf_length(_rxCrossState);
  sAppend(&sbOut, "\nstatic void _rxCrossReg(int on) {\n  static const char *_st[] = {");
  for (int i = 0; i < n; i++) {
    sAppend(&sbOut, "%s\"%s\"", i == 0 ? "" : ", ", CHAR(STRING_ELT(_rxCrossState, i)));
  }
  if (n == 0) sAppend(&sbOut, "\"\"");
  sAppend(&sbOut, "};\n");
  sAppend(&sbOut, "  typedef void (*_rxCrossReg_t)(int, DL_FUNC, DL_FUNC, DL_FUNC, int, const char **, int);\n");
  sAppend(&sbOut, "  _rxCrossReg_t f = (_rxCrossReg_t) R_GetCCallable(\"rxode2\", \"_rxCrossRegister\");\n");
  sAppend(&sbOut, "  f(on, (DL_FUNC) %sdydt_liblsoda, (DL_FUNC) %sdydt, (DL_FUNC) %scalc_lhs, %d, _st, %d);\n}\n",
          prefix, prefix, prefix, _rxCrossNlhs, n);
}

void print_aux_info(const char *prefix, const char *libname,
                    const char *libname2){
  sbuf bufw;
  sNull(&bufw);
  sIniTo(&bufw, 1024);
  /* char bufw[1024]; */
  printCModelVars(prefix);

  sAppend(&sbOut,"extern void %sdydt_lsoda(int *neq, double *t, double *A, double *DADT)\n{\n  %sdydt(neq, *t, A, DADT);\n}\n", prefix, prefix);
  sAppend(&sbOut, "extern int %sdydt_liblsoda(double __t, double *y, double *ydot, void *data)\n{\n  int *neq = (int*)(data);\n  %sdydt(neq, __t, y, ydot);\n  return(0);\n}\n",
          prefix,prefix);
  // calc_jac is row major; DLSODA/DLSODE read PD(nrowpd, neq) column major.
  sAppend(&sbOut,"extern void %scalc_jac_lsoda(int *neq, double *t, double *A,int *ml, int *mu, double *JAC, int *nrowpd){\n  %scalc_jac(neq, *t, A, JAC, *nrowpd);\n  int _n = neq[0], _r = *nrowpd;\n  for (int _i = 0; _i < _n; _i++) {\n    for (int _j = _i + 1; _j < _n; _j++) {\n      double _tmp = JAC[_i*_r + _j];\n      JAC[_i*_r + _j] = JAC[_j*_r + _i];\n      JAC[_j*_r + _i] = _tmp;\n    }\n  }\n}\n",
          prefix, prefix);

  if (tb.nCross > 0) printCrossReg(prefix);
  printRInit(libname, libname2, prefix, tb.nCross > 0);

  sFree(&bufw);
}

extern SEXP getRxode2ParseDf(void);


// Dead-declaration pass: every generated function declares each model
// variable, silences it with (void) and loads it from _PL / _PP / the state
// vector, whether or not the function body reads it.  The helper functions
// (dose modifiers, event sensitivities, mtime, ...) read few of them, and on a
// model with many lhs these lines dominate the C file and its compile time.
// The prologue is bracketed by the markers below; once the function is
// written, the declarations, (void) casts and loads of the variables the
// function never names afterwards are dropped.  The body is unchanged.
#define RX_PRO0 "//__rxPro0__\n"
#define RX_PRO1 "//__rxPro1__\n"
typedef struct { const char *p; int n; } dpTok;
static inline int dpIdChar(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_';
}
static inline int dpIdStart(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}
static unsigned dpHash(const char *p, int n) {
  unsigned h = 2166136261u;
  for (int i = 0; i < n; ++i) h = (h ^ (unsigned char)p[i]) * 16777619u;
  return h;
}
static void dpAdd(dpTok *tab, unsigned mask, const char *p, int n) {
  unsigned h = dpHash(p, n) & mask;
  while (tab[h].p != NULL) {
    if (tab[h].n == n && !memcmp(tab[h].p, p, n)) return;
    h = (h + 1) & mask;
  }
  tab[h].p = p; tab[h].n = n;
}
static int dpHas(const dpTok *tab, unsigned mask, const char *p, int n) {
  unsigned h = dpHash(p, n) & mask;
  while (tab[h].p != NULL) {
    if (tab[h].n == n && !memcmp(tab[h].p, p, n)) return 1;
    h = (h + 1) & mask;
  }
  return 0;
}
// add every identifier of s[b, e) to the table
static void dpScan(dpTok *tab, unsigned mask, const char *s, int b, int e) {
  for (int k = b; k < e;) {
    if (dpIdStart(s[k])) {
      int j = k; while (j < e && dpIdChar(s[j])) ++j;
      dpAdd(tab, mask, s + k, j - k); k = j;
    } else if (s[k] >= '0' && s[k] <= '9') {
      while (k < e && dpIdChar(s[k])) ++k;
    } else ++k;
  }
}
// The identifier a prologue line declares ("  double X = NA_REAL;", kind 1),
// silences ("  (void)X;", 2) or loads ("  X = _PL[..];", _PP[, __zzStateVar__[;
// 3); 0 for any other line.
static int dpIdLen(const char *b, const char *e) {
  const char *c = b;
  while (c < e && dpIdChar(*c)) ++c;
  return (int)(c - b);
}
// "double X = NA_REAL;" (q is past the two-space indent)
static int dpLineDecl(const char *q, const char *e, const char **id, int *idn) {
  const char *b = q + 7;
  int len = dpIdLen(b, e);
  const char *c = b + len;
  if (len == 0 || (e - c) != 11 || strncmp(c, " = NA_REAL;", 11)) return 0;
  *id = b; *idn = len; return 1;
}
// "(void)X;"
static int dpLineVoid(const char *q, const char *e, const char **id, int *idn) {
  const char *b = q + 6;
  int len = dpIdLen(b, e);
  const char *c = b + len;
  if (len == 0 || c + 1 != e || *c != ';') return 0;
  *id = b; *idn = len; return 1;
}
// "X = _PL[..];", "X = _PP[..];" or "X = __zzStateVar__[..];"
static int dpLineLoad(const char *q, const char *e, const char **id, int *idn) {
  int len = dpIdLen(q, e);
  const char *c = q + len;
  if (len == 0 || e - c < 4 || strncmp(c, " = ", 3)) return 0;
  const char *r = c + 3;
  if (strncmp(r, "_PL[", 4) && strncmp(r, "_PP[", 4) && strncmp(r, "__zzStateVar__[", 15)) return 0;
  if (e[-1] != ';') return 0;
  *id = q; *idn = len; return 1;
}
static int dpLine(const char *l, int n, int *kind, const char **id, int *idn) {
  if (n < 5 || l[0] != ' ' || l[1] != ' ') return 0;
  const char *e = l + n, *q = l + 2;
  if (n > 9 && !strncmp(q, "double ", 7)) {
    *kind = 1; return dpLineDecl(q, e, id, idn);
  }
  if (!strncmp(q, "(void)", 6)) {
    *kind = 2; return dpLineVoid(q, e, id, idn);
  }
  *kind = 3; return dpLineLoad(q, e, id, idn);
}
// The #define lines of the file so far (header macros such as _CMT and
// _SYNC_simeps_ name model variables without the function body naming them).
static char *_dpMac = NULL;
static int _dpMacN = 0, _dpMacCap = 0;
static void dpMacReset(void) { _dpMacN = 0; }
static void dpMacAdd(const char *s, int o) {
  for (int k = 0; k < o;) {
    int j = k; while (j < o && s[j] != '\n') ++j;
    if (j - k > 8 && !strncmp(s + k, "#define ", 8)) {
      if (_dpMacN + (j - k) + 2 > _dpMacCap) {
        _dpMacCap = 2 * (_dpMacN + (j - k) + 2) + 4096;
        _dpMac = (char*)rxMemRealloc(fixed, _dpMac, _dpMacCap);
        if (_dpMac == NULL) { _dpMacN = _dpMacCap = 0; return; }
      }
      memcpy(_dpMac + _dpMacN, s + k, j - k); _dpMacN += j - k;
      _dpMac[_dpMacN++] = '\n';
    }
    k = j + 1;
  }
}
// used: every identifier after the prologue, and in the prologue lines that
// are not a declaration, a cast or a load; dec: the names the prologue declares
static void dpCollect(const char *s, int preBeg, int preEnd, int bodyBeg,
                      int bodyEnd, dpTok *used, dpTok *dec, unsigned mask) {
  dpScan(used, mask, s, bodyBeg, bodyEnd);
  if (_dpMacN > 0) dpScan(used, mask, _dpMac, 0, _dpMacN);
  for (int k = preBeg; k < preEnd;) {
    int j = k; while (j < preEnd && s[j] != '\n') ++j;
    int kd, idn; const char *id;
    if (!dpLine(s + k, j - k, &kd, &id, &idn)) dpScan(used, mask, s, k, j);
    else if (kd == 1) dpAdd(dec, mask, id, idn);
    k = j + 1;
  }
}
// Copy the prologue s[preBeg, preEnd) to out + w without its dead lines; the
// body s[bodyBeg, bodyEnd) decides what is used.  Returns the new w, -1 when
// out of memory.
static int dpFilterPrologue(const char *s, int preBeg, int preEnd, int bodyBeg,
                            int bodyEnd, char *out, int w) {
  // an identifier and its separator take at least 2 characters, so the tables
  // (prologue declarations, body and macro names) never fill
  int cap = 1024;
  while (cap < (preEnd - preBeg + bodyEnd - bodyBeg + _dpMacN) / 2 + 64) cap *= 2;
  dpTok *used = (dpTok*)rxMemCalloc(fixed, cap, sizeof(dpTok));
  dpTok *dec = (dpTok*)rxMemCalloc(fixed, cap, sizeof(dpTok));
  if (used == NULL || dec == NULL) { free(used); free(dec); return -1; }
  unsigned mask = (unsigned)cap - 1;
  dpCollect(s, preBeg, preEnd, bodyBeg, bodyEnd, used, dec, mask);
  for (int k = preBeg; k < preEnd;) {
    int j = k; while (j < preEnd && s[j] != '\n') ++j;
    int kd, idn; const char *id;
    int drop = dpLine(s + k, j - k, &kd, &id, &idn) && dpHas(dec, mask, id, idn) &&
      !dpHas(used, mask, id, idn);
    if (!drop) {
      int len = (j < preEnd ? j + 1 : j) - k;
      memcpy(out + w, s + k, len); w += len;
    }
    k = j + 1;
  }
  free(used); free(dec);
  return w;
}
// User C code (rxFunParse() functions, extraC) is written to extraC.h after this
// runs, and its macros can name model variables a function body never names.
// The macros visible to the generated file cannot be known here, so a model with
// any user C keeps every prologue line (also when the R side cannot be asked).
static int _dpKeepAll = 0;
static void dpUserC(void) {
  rxProtectGuard;
  int err = 0;
  SEXP fn = rxP(Rf_lang3(R_DoubleColonSymbol, Rf_install("rxode2"), Rf_install(".extraCnow")));
  SEXP call = rxP(Rf_lang1(fn));
  SEXP r = rxP(R_tryEvalSilent(call, R_GlobalEnv, &err));
  _dpKeepAll = 1;
  if (!err && TYPEOF(r) == STRSXP) {
    _dpKeepAll = 0;
    for (int i = Rf_length(r); i--;) {
      for (const char *c = CHAR(STRING_ELT(r, i)); *c; ++c) {
        if (!isspace((unsigned char)*c)) { _dpKeepAll = 1; break; }
      }
    }
  }
  rxUPAll();
}
static void dropDeadPrologue(void) {
  char *s = sbOut.s;
  int o = sbOut.o;
  if (_dpKeepAll || s == NULL || o <= 0) return;
  s[o] = '\0';
  dpMacAdd(s, o);
  const int m0 = (int)strlen(RX_PRO0), m1 = (int)strlen(RX_PRO1);
  char *out = (char*)rxMemMalloc(fixed, o + 1);
  if (out == NULL) return;
  int w = 0, pos = 0;
  while (pos < o) {
    char *a = strstr(s + pos, RX_PRO0);
    if (a == NULL) break;
    char *b = strstr(a + m0, RX_PRO1);
    if (b == NULL) break;
    char *nx = strstr(b + m1, RX_PRO0);
    int bodyBeg = (int)(b - s) + m1, bodyEnd = nx == NULL ? o : (int)(nx - s);
    memcpy(out + w, s + pos, (int)(a - s) - pos); w += (int)(a - s) - pos;
    w = dpFilterPrologue(s, (int)(a - s) + m0, (int)(b - s), bodyBeg, bodyEnd, out, w);
    if (w < 0) { free(out); return; }
    memcpy(out + w, s + bodyBeg, bodyEnd - bodyBeg); w += bodyEnd - bodyBeg;
    pos = bodyEnd;
  }
  memcpy(out + w, s + pos, o - pos); w += o - pos;
  memcpy(s, out, w);
  s[w] = '\0';
  sbOut.o = w;
  free(out);
}

#include "codegenSubjConst.h"

void codegen(int show_ode, const char *prefix, const char *libname, const char *pMd5, const char *libname2) {
  _pkLine = NULL;
  _scFetched = 0;
  dpUserC();
  _rxode2parse_assignTranslation(getRxode2ParseDf());
  _rxode2parse_packages = getRxode2ParseGetPointerAssignment();
  if (show_ode == ode_printaux) {
    print_aux_info(prefix, libname, libname2);
  } else {
    int i, j;
    char *buf;
    if (rxgDevOpen(show_ode)) {
      // device code: rxg_pre()/rxg_dydt()/rxg_jac() have no host header
    } else if (show_ode == ode_dydt){
      const char *extra = "";
      if (strncmp("rx_", libname, 3) != 0) extra = libname;
      dpMacReset();
      writeHeader(pMd5, extra);
      for (int i = Rf_length(_rxode2parse_functionName); i--;) {
        sAppend(&sbOut, "#define %s _rx%s%s%ld_%s_%s\n",
                R_CHAR(STRING_ELT(_rxode2parse_functionName, i)),
                extra, pMd5, __timeId++,
                R_CHAR(STRING_ELT(_rxode2parse_functionName, i)),
                genRandomChar());
      }
      sAppendN(&sbOut,"#include <rxode2_model_shared.h>\n",33);
      int mx = maxSumProdN;
      if (SumProdLD > mx) mx = SumProdLD;
      sAppend(&sbOut,"#define __MAX_PROD__ %d\n", mx);
      // the linCmt() carry states are numbered with the sensitivities
      int sensOff = tb.sensi + tb.linCmtCarryN;
      int baseSize = tb.statei-tb.nExtra+extraCmt - sensOff;
      if (sensOff > 0){
        // This converts CMT to user CMT in model
        // Hence CMT = 4 could translate in data to 44 with sensi=10
        // Then cmt=44 translates back to cmt-10 or 4.
        // This makes the sensitivity equations insensitive to CMT changes that occur in FOCEi
        sAppend(&sbOut,"#define _CMT ((fabs(CMT)<=%d) ? CMT : ((CMT<0) ? CMT+%d: CMT-%d))\n",
                baseSize, sensOff, sensOff);
      } else {
        sAppendN(&sbOut,"#define _CMT CMT\n", 17);
      }
      // the same remap for tte() data lookups of other records' CMT
      sAppend(&sbOut,"#define _RXTTE_CMTB %d\n#define _RXTTE_CMTS %d\n",
              baseSize, sensOff);
      // Now define lhs lags
      prnt_vars(print_lhsLags, 1, "", "", 13);
      // And covariate/parameter lags
      prnt_vars(print_paramLags, 1, "", "", 15);
      printTimeLags();
      // Add sync PP define
      prnt_vars(print_simeps, 1, "#define _SYNC_simeps_ for (int _svari=_solveData->neps; _svari--;){", "}\n", 15);
      prnt_vars(print_simeta, 1, "#define _SYNC_simeta_ for (int _ovari=_solveData->neta; _ovari--;){", "}\n", 16);
      writeBody0();
      for (int i = Rf_length(_rxode2parse_functionName); i--;) {
        const char *pkg = R_CHAR(STRING_ELT(_rxode2parse_functionPackageName, i));
        if (strcmp(pkg, "rxode2") && strcmp(pkg, "rxode2ll")) {
          sAppend(&sbOut, "%s %s;\n",
                  R_CHAR(STRING_ELT(_rxode2parse_functionType, i)),
                  R_CHAR(STRING_ELT(_rxode2parse_functionName, i)));

        }
      }
      sAppendN(&sbOut,"#include \"extraC.h\"\n", 20);
      // Only the random-number helpers read the slot _setThreadInd() names;
      // user C code (extraC.h defines _rxNeedThreadInd) may call them too.
      sAppend(&sbOut, "#if %d || defined(_rxNeedThreadInd)\n#define _rxSetThreadInd(x) _setThreadInd(x)\n#else\n#define _rxSetThreadInd(x) (void)(x)\n#endif\n", tb.rng);
      scCgHeader(prefix);
      writeBody1();
      for (int i = Rf_length(_rxode2parse_functionName); i--;) {
        sAppend(&sbOut,"  %s = (%s) R_GetCCallable(\"%s\", \"%s\");\n",
                R_CHAR(STRING_ELT(_rxode2parse_functionName, i)),
                R_CHAR(STRING_ELT(_rxode2parse_functionType, i)),
                R_CHAR(STRING_ELT(_rxode2parse_functionPackageName, i)),
                R_CHAR(STRING_ELT(_rxode2parse_functionPackageFunction, i)));
      }
      writeBody2();
      for (int i = Rf_length(_rxode2parse_packages); i--;) {
        const char* cur = R_CHAR(STRING_ELT(_rxode2parse_packages, i));
        // Do not cache the callable pointer statically: the package DLL can be
        // reloaded (e.g. by pkgload::load_all inside devtools::test), which
        // changes the callable address.  A stale static pointer would write to
        // the old rx_global instead of the current one.  R_GetCCallable is
        // fast enough that the lookup cost here is negligible.
        sAppend(&sbOut,"    rxode2_assignFuns2_t %s_assignFuns2 = (rxode2_assignFuns2_t)(R_GetCCallable(\"%s\", \"_%s_assignFuns2\"));\n",
                cur, cur, cur);
        sAppend(&sbOut,"    %s_assignFuns2(rx, op, f, lag, rate, dur, mtime, me, indf, gettime, timeindex, handleEvid, getdur);\n",
                cur);
      }
      writeBody3();
      sAppend(&sbOut, "extern void  %sode_solver_solvedata (rx_solve *solve){\n  _solveData = solve;\n}\n",prefix);
      sAppend(&sbOut, "extern rx_solve *%sode_solver_get_solvedata(void){\n  return _solveData;\n}\n", prefix);
      sAppend(&sbOut, "SEXP %smodel_vars(void);\n", prefix);
      sAppendN(&sbOut,"\n", 1);

      sAppend(&sbOut, "\n// prj-specific differential eqns\n"
              "#if defined(__GNUC__) || defined(__clang__)\n"
              "__attribute__((hot))\n"
              "#endif\nvoid ");
      sAppend(&sbOut, "%sdydt(int *_neq, double __t, double * __restrict__ __zzStateVar__, double * __restrict__ __DDtStateVar__)\n{\n  int _itwhile = 0;\n  (void)_itwhile;\n  int _cSub = _neq[1];\n  double t = __t + _solveData->subjects[_neq[1]].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=1;\n  int _wasAtEventTime = _ind->_atEventTime; _ind->_atEventTime = 0;\n  (void)_wasAtEventTime;\n", prefix);
    } else if (show_ode == ode_jac){
      sAppend(&sbOut, "// Jacobian derived vars\nvoid %scalc_jac(int *_neq, double __t, double *__zzStateVar__, double *__PDStateVar__, unsigned int __NROWPD__) {\n  int _itwhile = 0;\n  (void)_itwhile;\n    int _cSub=_neq[1];\n  double t = __t + _solveData->subjects[_neq[1]].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=2;\n", prefix);
    } else if (show_ode == ode_ini){
      sAppend(&sbOut,  "// Functional based initial conditions.\nvoid %sinis(int _cSub, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  \n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n _ind->_rxFlag=3;\n", prefix);
      if (foundF0){
        sAppendN(&sbOut, "  double t=0;\n", 14);
      }
    } else if (show_ode == ode_fbio){
      if (foundF){
        int nnn = tb.de.n;
        if (tb.linCmt){
          if (tb.hasKa){
            nnn+=2;
          } else {
            nnn+=1;
          }
        }
        sAppend(&sbOut,  "// Functional based bioavailability (returns amount)\ndouble %sF(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  double _f[%d];\n  (void)_f;\n  double t = _rxDoseTime(__t + _solveData->subjects[_cSub].curShift, _cSub, _solveData);\n  (void)t;\n    rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=4;\n",
                prefix, nnn);
        for (int jjj = nnn; jjj--;){
          sAppend(&sbOut, "  _f[%d]=1.0;\n",jjj);
        }
      } else {
        sAppend(&sbOut,  "// Functional based bioavailability\ndouble %sF(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n return _amt;\n  ",
                prefix);
      }
    } else if (show_ode == ode_lag){
      if (foundLag) {
        int nnn = tb.de.n;
        if (tb.linCmt){
          if (tb.hasKa){
            nnn+=2;
          } else {
            nnn+=1;
          }
        }
        sAppend(&sbOut,  "// Functional based absorption lag\ndouble %sLag(int _cSub,  int _cmt, double __t, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  double _alag[%d];\n  double _tDose = __t + _solveData->subjects[_cSub].curShift;\n  double t = _rxLagTime(_tDose, _cSub, _solveData);\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=5;\n",
                prefix, nnn);
        for (int jjj = nnn; jjj--;){
          sAppend(&sbOut, "  _alag[%d]=0.0;\n",jjj);
        }
      } else {
        sAppend(&sbOut,  "// Functional based absorption lag\ndouble %sLag(int _cSub,  int _cmt, double __t, double *__zzStateVar__){\n return __t;\n",
                prefix);
      }
    } else if (show_ode == ode_rate){
      if (foundRate){
        int nnn = tb.de.n;
        if (tb.linCmt){
          if (tb.hasKa){
            nnn+=2;
          } else {
            nnn+=1;
          }
        }
        sAppend(&sbOut,  "// Modeled zero-order rate\ndouble %sRate(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n    int _itwhile = 0;\n  (void)_itwhile;\n  double _rate[%d];\n   double t = _rxDoseTime(__t + _solveData->subjects[_cSub].curShift, _cSub, _solveData);\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=6;\n",
                prefix, nnn);
        for (int jjj = nnn; jjj--;){
          sAppend(&sbOut, "  _rate[%d]=0.0;\n",jjj);
        }
      } else {
        sAppend(&sbOut,  "// Modeled zero-order rate\ndouble %sRate(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n return 0.0;\n",
                prefix);
      }
    } else if (show_ode == ode_dur){
      if (foundDur){
        int nnn = tb.de.n;
        if (tb.linCmt){
          if (tb.hasKa){
            nnn+=2;
          } else {
            nnn+=1;
          }
        }
        sAppend(&sbOut,  "// Modeled zero-order duration\ndouble %sDur(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n double _dur[%d];\n  double t = _rxDoseTime(__t + _solveData->subjects[_cSub].curShift, _cSub, _solveData);\n  (void)t;\n    rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=7;\n",
                prefix, nnn);
        for (int jjj = nnn; jjj--;){
          sAppend(&sbOut, "  _dur[%d]=0.0;\n",jjj);
        }
      } else {
        sAppend(&sbOut,  "// Modeled zero-order duration\ndouble %sDur(int _cSub,  int _cmt, double _amt, double __t, double *__zzStateVar__){\n return 0.0;\n",
                prefix);
      }
    } else if (show_ode == ode_past){
      // Non-constant delay() pre-history (past(state, tau) <- expr).  Its own
      // dedicated function/array, called by _rxDelay() for t' = t - tau < t0.
      if (foundPast){
        int nnn = tb.de.n;
        if (tb.linCmt){
          if (tb.hasKa){
            nnn+=2;
          } else {
            nnn+=1;
          }
        }
        sAppend(&sbOut,  "// Non-constant delay() pre-history\ndouble _rxPast(int _cSub, int _cmt, double __t, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  double _past[%d];\n  (void)_past;\n  double t = __t + _solveData->subjects[_cSub].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=11;\n",
                nnn);
        // default: the constant initial condition (states with no past() keep
        // the previous constant-history behavior)
        for (int jjj = nnn; jjj--;){
          sAppend(&sbOut, "  _past[%d]=_rxDelayIni(_ind, %d);\n", jjj, jjj);
        }
      } else {
        // body left open; the catch-all close ("}\n") at the end finishes it
        sAppend(&sbOut,  "// Non-constant delay() pre-history\ndouble _rxPast(int _cSub, int _cmt, double __t, double *__zzStateVar__){\n  (void)__t; (void)__zzStateVar__;\n  return _rxDelayIni(&(_solveData->subjects[_cSub]), _cmt);\n");
      }
    } else if (show_ode == ode_mtime){
      if (nmtime){
        sAppend(&sbOut,  "// Model Times\nvoid %smtime(int _cSub, double *_mtime, double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  double t = 0;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=8;\n",
                prefix);
      } else {
        sAppend(&sbOut,  "// Model Times\nvoid %smtime(int _cSub, double *_mtime, double *__zzStateVar__){\n",
                prefix);
      }
    } else if (show_ode == ode_mexp){
      sAppend(&sbOut, "// Matrix Exponential (%d)\nvoid %sME(int _cSub, double _t, double __t, double *_mat, const double *__zzStateVar__){\n  int _itwhile = 0;\n  (void)_itwhile;\n  double t = __t + _solveData->subjects[_cSub].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=9;\n",
              tb.matn, prefix);
    } else if (show_ode == ode_indLinVec) {
      sAppend(&sbOut, "// Inductive linearization Matf\nvoid %sIndF(int _cSub, double _t, double __t, double *_matf, const double *__zzStateVar__){\n int _itwhile = 0;\n  (void)_itwhile;\n  double t = __t + _solveData->subjects[_cSub].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=10;\n", prefix);
    } else if (ode_is_es_dcode(show_ode)) {
      // Event ("jump") sensitivities: total derivative of the modeled
      // alag / F / rate / dur wrt each first-order sensitivity parameter,
      // written into the per-subject buffer.  Shares the Lag/F preamble
      // (state/param population from __zzStateVar__); the per-(cmt,param) body
      // assignment lines come from the R-generated `_es_d*Code` global (empty
      // -> the function just leaves the buffer untouched).  No closing brace:
      // the trailing `else` of the body switch emits it.
      const char *_esDesc =
        (show_ode == ode_dLag) ? "d(alag)/dp" :
        (show_ode == ode_dF)   ? "d(F)/dp" :
        (show_ode == ode_dRate)? "d(rate)/dp" :
        (show_ode == ode_dDur) ? "d(dur)/dp" :
        (show_ode == ode_d2F)  ? "d2(F)/dp/dq" :
        (show_ode == ode_d2Lag)? "d2(alag)/dp/dq" :
        (show_ode == ode_d2Rate)?"d2(rate)/dp/dq" :
        (show_ode == ode_d2Dur)?"d2(dur)/dp/dq" :
        (show_ode == ode_d3F)  ? "d3(F)/dp/dq/dr" :
        (show_ode == ode_dFQ)  ? "d(F)/dq" :
        (show_ode == ode_dLagJac) ? "d(f_k)/dq" :
        (show_ode == ode_dLagQ) ? "d(alag)/dq" :
        (show_ode == ode_dMt) ? "moving mtime()" : "d(dur)/dq";
      const char *_esFun =
        (show_ode == ode_dLag) ? "dLag" :
        (show_ode == ode_dF)   ? "dF" :
        (show_ode == ode_dRate)? "dRate" :
        (show_ode == ode_dDur) ? "dDur" :
        (show_ode == ode_d2F)  ? "d2F" :
        (show_ode == ode_d2Lag)? "d2Lag" :
        (show_ode == ode_d2Rate)?"d2Rate" :
        (show_ode == ode_d2Dur)?"d2Dur" :
        (show_ode == ode_d3F)  ? "d3F" :
        (show_ode == ode_dFQ)  ? "dFQ" :
        (show_ode == ode_dLagJac) ? "dLagJac" :
        (show_ode == ode_dLagQ) ? "dLagQ" :
        (show_ode == ode_dMt) ? "dMt" : "dDurQ";
      const char *_esBuf =
        (show_ode == ode_dLag) ? "_dLagSave" :
        (show_ode == ode_dF)   ? "_dFSave" :
        (show_ode == ode_dRate)? "_dRateSave" :
        (show_ode == ode_dDur) ? "_dDurSave" :
        (show_ode == ode_d2F)  ? "_d2FSave" :
        (show_ode == ode_d2Lag)? "_d2LagSave" :
        (show_ode == ode_d2Rate)?"_d2RateSave" :
        (show_ode == ode_d2Dur)?"_d2DurSave" :
        (show_ode == ode_d3F)  ? "_d3FSave" :
        (show_ode == ode_dFQ)  ? "_dFQSave" :
        (show_ode == ode_dLagJac) ? "_dLagJacSave" :
        (show_ode == ode_dLagQ) ? "_dLagQSave" :
        (show_ode == ode_dMt) ? "_dMtSave" : "_dDurQSave";
      sAppend(&sbOut,
              "// Event-sensitivity %s\nvoid %s%s(int _cSub, double __t, double *__zzStateVar__, double *%s){\n"
              "  int _itwhile = 0;\n  (void)_itwhile;\n  double t = __t + _solveData->subjects[_cSub].curShift;\n  (void)t;\n"
              "  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=5;\n  (void)%s;\n",
              _esDesc, prefix, _esFun, _esBuf, _esBuf);
    } else {
      sAppend(&sbOut,  "// prj-specific derived vars\n"
              "#if defined(__GNUC__) || defined(__clang__)\n"
              "__attribute__((hot))\n"
              "#endif\n"
              "void %scalc_lhs(int _cSub, double __t, double * __restrict__ __zzStateVar__, double *_lhs) {\n    int _itwhile = 0;\n  (void)_itwhile;\n  double t = __t + _solveData->subjects[_cSub].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=11;\n  int _wasAtEventTime = _ind->_atEventTime; _ind->_atEventTime = 0; (void)_wasAtEventTime;\n", prefix);
    }
    if ((show_ode == ode_jac && found_jac == 1 && good_jac == 1) ||
        (show_ode != ode_jac && show_ode != ode_ini && show_ode != ode_fbio &&
         show_ode != ode_dur && show_ode != ode_rate && show_ode != ode_lag &&
         show_ode != ode_lhs && show_ode != ode_mtime && show_ode != ode_mexp &&
         show_ode != ode_past &&
         show_ode != ode_indLinVec && !ode_is_es_dcode(show_ode)) ||
        (show_ode == ode_dur && foundDur) ||
        (show_ode == ode_rate && foundRate) ||
        (show_ode == ode_lag && foundLag) ||
        (show_ode == ode_fbio && foundF) ||
        (show_ode == ode_past && foundPast) ||
        ode_is_es_dcode(show_ode) ||
        (show_ode == ode_ini && foundF0) ||
        /* tb.evid_: calc_lhs() is the firing point for evid_() pushes, so it
           needs its preamble even when the model defines no lhs variable */
        (show_ode == ode_lhs && (tb.li || tb.evid_)) ||
        (show_ode == ode_mtime && nmtime) ||
        (show_ode == ode_mexp && (tb.matn || tb.isMexp)) ||
        (show_ode == ode_indLinVec && (tb.matnf || tb.isMexp))){
      sAppend(&sbOut, RX_PRO0);
      prnt_vars(print_double, 0, "", "\n",show_ode);     /* declare all used vars */
      if (maxSumProdN > 0 || SumProdLD > 0){
        int mx = maxSumProdN;
        if (SumProdLD > mx) mx = SumProdLD;
        sAppend(&sbOut,  "  double _p[%d], _input[%d];\n", mx, mx);
        sAppend(&sbOut,  "  double _pld[%d];\n", mx);
        sAppend(&sbOut,  "  for (int ddd=%d; ddd--;){_p[ddd]=_input[ddd]=_pld[ddd]=0.0;}", mx);

      }
      if (maxUdf > 0) {
        sAppend(&sbOut,  "  double __udf[%d];\n", maxUdf);
      }
      else prnt_vars(print_void, 0, "  (void)t;\n", "\n",show_ode);     /* declare all used vars */
      if (maxSumProdN){
        sAppendN(&sbOut,  "  (void)_p;\n  (void)_input;\n", 28);
        if (SumProdLD){
          sAppendN(&sbOut,  "  (void)_pld;\n", 14);
        }
      }

      rxgDevTbs();
      prnt_vars(print_lastLhsValue, 0,"","\n", 12);
      writeUpdateParPtr(show_ode);
      if (_rdPos >= 0) _rdLen = sbOut.o - _rdPos;
      writePkTime(show_ode);
      _rdPopA = sbOut.o;
      prnt_vars(print_populateParameters, 1, "", "\n",show_ode);                   /* pass system pars */
      _rdPopB = sbOut.o;
      if (show_ode != ode_past){
        // past() history is a function of t and parameters only (no states); its
        // __zzStateVar__ is NULL, so state-var population is skipped for ode_past.
        for (i=0; i<tb.de.n; i++) {                   /* name state vars */
          buf = tb.ss.line[tb.di[i]];
          if (tb.idu[i] == 0) {
          } else {
            // Rate/Dur/F/Lag functions: populate state vars from __zzStateVar__
            sAppendN(&sbOut, "  ", 2);
            doDot(&sbOut, buf);
            sAppend(&sbOut, " = __zzStateVar__[__DDT%d__]*((double)(_ON[__DDT%d__]));\n", i, i);
          }
        }
        sAppendN(&sbOut, "\n", 1);
      }
      sAppend(&sbOut, RX_PRO1);
      scCgFetch(show_ode);
    }
    if ((foundDur && show_ode == ode_dur) ||
        (foundRate && show_ode == ode_rate) ||
        (foundLag && show_ode == ode_lag) ||
        (foundF && show_ode == ode_fbio) ||
        (foundPast && show_ode == ode_past) ||
        ode_is_es_dcode(show_ode) ||
        (foundF0 && show_ode == ode_ini) ||
        (show_ode == ode_lhs && (tb.li || tb.evid_)) ||
        (show_ode == ode_mtime && nmtime) ||
        (show_ode == ode_jac && found_jac == 1 && good_jac == 1) ||
        (show_ode != ode_mtime && show_ode != ode_lhs &&
         show_ode != ode_jac && show_ode != ode_ini &&
         show_ode != ode_fbio && show_ode != ode_lag  &&
         show_ode != ode_rate && show_ode != ode_dur &&
         show_ode != ode_past &&
         !ode_is_es_dcode(show_ode))){
      cslForFunction(show_ode);
      for (i = 0; i < sbPm.n; i++){
        // values computed once per subject (codegenSubjConst.h)
        scCgLine(i, show_ode);
        // Event-sensitivity dLag/dF emit no model statements here (preamble
        // only); their body comes from the end switch below.
        if (ode_is_es_dcode(show_ode)) break;
        if (rxgPreLine(i, show_ode)) continue;
        // a statement this function's outputs do not depend on (codegenSlice.h)
        if (_cslKeep != NULL && !_cslKeep[i]) continue;
        if (rxgDevSkipLine(sbPm.lType[i])) continue;
        switch(sbPm.lType[i]){
        case TLIN:
          // Same routing as TASSIGN -- a linCmt()-bearing assignment is still an
          // assignment -- except that linCmt() cannot be evaluated from the
          // F/alag/rate/dur/past functions.  `tb.isMexp` is what lets a matExp()
          // rate constant read a linCmt() concentration: without it the ME/IndF
          // functions skipped the line and used a stale _PL[] value
          // (rxode2#1215).
          if ((tb.isMexp || (show_ode != ode_mexp && show_ode != ode_indLinVec)) &&
              show_ode != ode_fbio && show_ode != ode_lag &&
              show_ode != ode_rate && show_ode != ode_dur && show_ode != ode_past){
            sAppend(&sbOut,"  %s",
                    (show_ode == ode_dydt || show_ode == ode_mexp || show_ode == ode_indLinVec) ?
                    sbPm.line[i] : sbPmDt.line[i]);
          }
          break;
        case TMTIME:
          if (show_ode != ode_mexp && show_ode != ode_indLinVec){
            // For ode_mtime (calc_mtime): use the primal equation (sbPm) to evaluate
            // the mtime expression using the provided __zzStateVar__ state vector.
            // sbPmDt contains the sensitivity form which references dual state vars
            // (__DDtStateVar_k__) that are excluded (TDDT is skipped for ode_mtime),
            // so using sbPmDt here would leave the mtime expression unevaluated.
            sAppend(&sbOut,"  %s",(show_ode == ode_dydt || show_ode == ode_mtime) ? sbPm.line[i] : sbPmDt.line[i]);
          }
          break;
        case TEVID:
          /* evid_() calls emit code in dydt and lhs, guarded by _wasAtEventTime */
          if (show_ode == ode_dydt || show_ode == ode_lhs) {
            sAppend(&sbOut, "  if (_wasAtEventTime) { %s }\n", sbPm.line[i]);
          }
          break;
        case TASSIGN:
          if (tb.isMexp || (show_ode != ode_mexp && show_ode != ode_indLinVec)){
            const char *_taLine = (show_ode == ode_dydt || show_ode == ode_mexp || show_ode == ode_indLinVec) ? sbPm.line[i] : sbPmDt.line[i];
            // The pre-history function _rxPast() must never evaluate a delay():
            // past() is a function of t and parameters only, and rxOptExpr can
            // hoist delay() into a common-subexpression assignment -- emitting it
            // into _rxPast would recurse (_rxDelay -> _rxPast -> _rxDelay ...).
            if (!(show_ode == ode_past && strstr(_taLine, "_rxDelay") != NULL)) {
              appendModelLine(i, _taLine);
            }
          }
          break;
        case TINI:
          // See if this is an ini or a reclaimed expression.
          if (show_ode != ode_mexp && show_ode != ode_indLinVec){
            if (sbPm.lProp[i] >= 0 ){
              tb.ix = sbPm.lProp[i];
              if (tb.lh[tb.ix] == isLHS || tb.lh[tb.ix] == isLHSstr ||
                  tb.lh[tb.ix] == isLHSparam){
                appendModelLine(i, show_ode == ode_dydt ? sbPm.line[i] : sbPmDt.line[i]);
              }
            }
          }
          break;
        case TF0:
          // functional ini
          if (show_ode == ode_ini) sAppend(&sbOut,"  %s",sbPmDt.line[i]);
          break;
        case FBIO:
          if (show_ode == ode_fbio) sAppend(&sbOut,"  %s", sbPmDt.line[i]);
          break;
        case ALAG:
          if (show_ode == ode_lag) sAppend(&sbOut, "  %s", sbPmDt.line[i]);
          break;
        case RATE:
          if (show_ode == ode_rate) sAppend(&sbOut, "  %s", sbPmDt.line[i]);
          break;
        case DUR:
          if (show_ode == ode_dur) sAppend(&sbOut,"  %s", sbPmDt.line[i]);
          break;
        case PAST:
          if (show_ode == ode_past) sAppend(&sbOut,"  %s", sbPmDt.line[i]);
          break;
        case TJAC:
          if (show_ode == ode_lhs) sAppend(&sbOut, "  %s", sbPmDt.line[i]);
          else if (show_ode == ode_jac)  sAppend(&sbOut, "  %s", sbPm.line[i]);
          break;
        case TDDT:
          // d/dt()
          if (show_ode != ode_ini && show_ode != ode_fbio && show_ode != ode_lag &&
              show_ode != ode_rate && show_ode != ode_dur && show_ode != ode_mtime &&
              show_ode != ode_past &&
              show_ode !=10 && show_ode != ode_indLinVec){
            sAppend(&sbOut, "  %s", show_ode == ode_dydt ? sbPm.line[i] : sbPmDt.line[i]);
          }
          break;
        case PPRN:
          // Rprintf
          if ((fullPrint && show_ode != ode_mexp && show_ode != ode_indLinVec) || (!fullPrint && show_ode == 1)) {
            sAppend(&sbOut, "  %s", show_ode == ode_dydt ? sbPm.line[i] : sbPmDt.line[i]);
          }
          break;
        case TLOGIC:
          if (tb.isMexp || (show_ode != ode_mexp && show_ode != ode_indLinVec)){
            appendModelLine(i, (show_ode == ode_dydt || show_ode == ode_mexp || show_ode == ode_indLinVec) ? sbPm.line[i] : sbPmDt.line[i]);
          }
          break;
        case TMAT0:
          if (show_ode == ode_mexp){
            sAppend(&sbOut,"  %s", sbPm.line[i]);
          }
          break;
        case TMATF:
          if (show_ode == ode_indLinVec){
            sAppend(&sbOut,"  %s", sbPm.line[i]);
          }
          break;
        case TNONE: // no code is output (just props)
          break;
        default:
          RSprintf("line Number: %d\n", i);
          RSprintf("type: %d\n", sbPm.lType[i]);
          RSprintf("line: %s\n", sbPm.line[i]);
          RSprintf("PmDt Line: %s\n", sbPmDt.line[i]);
          RSprintf("Prop: %d\n", sbPm.lProp[i]);
        }
      }
      scCgLine(sbPm.n, show_ode);
      rxgPreLine(sbPm.n, show_ode); // closes a unit left open
      _cslKeep = NULL;
      // End statements
      switch (show_ode){
      case ode_dur:
        // RATE
        sAppendN(&sbOut, "\n  return _dur[_cmt];\n", 22);
        break;
      case ode_rate:
        // DUR
        sAppendN(&sbOut, "\n  return _rate[_cmt];\n", 23);
        break;
      case ode_lag:
        // Alag
        sAppend(&sbOut, "\n  return _tDose + _alag[_cmt] - _solveData->subjects[_cSub].curShift;\n");
        break;
      case ode_fbio:
        sAppendN(&sbOut, "\n  return _f[_cmt]*_amt;\n", 25);
        break;
      case ode_past:
        // when foundPast the header opened the body + declared _past[]; close
        // with the selected compartment's history value.  When !foundPast the
        // header already emitted a complete self-contained function.
        if (foundPast) sAppendN(&sbOut, "\n  return _past[_cmt];\n", 22);
        break;
      case ode_dLag:
        // Event-sensitivity d(alag)/dp assignment lines (may be empty)
        if (_es_dLagCode != NULL && _es_dLagCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dLagCode);
        }
        break;
      case ode_dF:
        // Event-sensitivity d(F)/dp assignment lines (may be empty)
        if (_es_dFCode != NULL && _es_dFCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dFCode);
        }
        break;
      case ode_dRate:
        // Event-sensitivity d(rate)/dp assignment lines (may be empty)
        if (_es_dRateCode != NULL && _es_dRateCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dRateCode);
        }
        break;
      case ode_dDur:
        // Event-sensitivity d(dur)/dp assignment lines (may be empty)
        if (_es_dDurCode != NULL && _es_dDurCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dDurCode);
        }
        break;
      case ode_d2F:
        // Second-order event-sensitivity d2(F)/dp/dq assignment lines (may be empty)
        if (_es_d2FCode != NULL && _es_d2FCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_d2FCode);
        }
        break;
      case ode_d2Lag:
        // Second-order event-sensitivity d2(alag)/dp/dq assignment lines (may be empty)
        if (_es_d2LagCode != NULL && _es_d2LagCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_d2LagCode);
        }
        break;
      case ode_d2Rate:
        // Second-order event-sensitivity d2(rate)/dp/dq assignment lines (may be empty)
        if (_es_d2RateCode != NULL && _es_d2RateCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_d2RateCode);
        }
        break;
      case ode_d2Dur:
        // Second-order event-sensitivity d2(dur)/dp/dq assignment lines (may be empty)
        if (_es_d2DurCode != NULL && _es_d2DurCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_d2DurCode);
        }
        break;
      case ode_d3F:
        // Third-order event-sensitivity d3(F)/dp/dq/dr assignment lines (may be empty)
        if (_es_d3FCode != NULL && _es_d3FCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_d3FCode);
        }
        break;
      case ode_dFQ:
        // Event-sensitivity d(F)/dq assignment lines (may be empty)
        if (_es_dFQCode != NULL && _es_dFQCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dFQCode);
        }
        break;
      case ode_dLagJac:
        // Event-sensitivity d(f_k)/dq assignment lines (may be empty)
        if (_es_dLagJacCode != NULL && _es_dLagJacCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dLagJacCode);
        }
        break;
      case ode_dLagQ:
        // Event-sensitivity d(alag)/dq assignment lines (may be empty)
        if (_es_dLagQCode != NULL && _es_dLagQCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dLagQCode);
        }
        break;
      case ode_dDurQ:
        // Event-sensitivity d(dur)/dq assignment lines (may be empty)
        if (_es_dDurQCode != NULL && _es_dDurQCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dDurQCode);
        }
        break;
      case ode_dMt:
        // Event-sensitivity moving mtime() lines (may be empty)
        if (_es_dMtCode != NULL && _es_dMtCode[0] != '\0') {
          sAppend(&sbOut, "\n%s\n", _es_dMtCode);
        }
        break;
      }
    }
    if (rxgDevClose(show_ode)) {
      // device code: rxg_pre()/rxg_dydt()/rxg_jac() are closed
    } else if (show_ode == ode_dydt){
      sAppendN(&sbOut,  "  if (_rxDydtForceCb != NULL) _rxDydtForceCb(_neq, __t, __zzStateVar__, __DDtStateVar__);\n", 90);
      sAppendN(&sbOut,  "  (&_solveData->subjects[_cSub])->dadt_counter[0]++;\n}\n\n", 56);
    } else if (show_ode == ode_jac){
      //sAppendN(&sbOut, "  free(__ld_DDtStateVar__);\n");
      sAppendN(&sbOut,  "  (&_solveData->subjects[_cSub])->jac_counter[0]++;\n", 52);
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_ini){
      if (foundF0){
        for (i = 0; i < tb.de.n; i++) {
          buf=tb.ss.line[tb.di[i]];
          sAppend(&sbOut, "  __zzStateVar__[__DDT%d__]=((double)(_ON[__DDT%d__]))*(",i,i);
          doDot(&sbOut, buf);
          sAppendN(&sbOut,  ");\n", 3);
        }
      }
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_fbio || show_ode == ode_lag || show_ode == ode_rate ||
               show_ode == ode_dur){
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_past && foundPast){
      // !foundPast already closed the function body in its header
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_lhs && tb.li){
      sAppendN(&sbOut,  "\n", 1);
      for (i=0, j=0; i<NV; i++) {
        if (tb.lh[i] != isLHS && tb.lh[i] != isLhsStateExtra &&
            tb.lh[i] != isLHSparam && tb.lh[i] != isLHSstr) continue;
        buf = tb.ss.line[i];
        sAppend(&sbOut,  "  _lhs[_LHS_%d_]=", j);
        doDot(&sbOut, buf);
        sAppendN(&sbOut,  ";\n", 2);
        j++;
      }
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_mtime && nmtime){
      sAppendN(&sbOut,  "\n", 1);
      for (i=0, j=0; i<NV; i++) {
        if (tb.mtime[i] != 1) continue;
        buf = tb.ss.line[i];
        sAppend(&sbOut,  "  _mtime[%d]=", j);
        doDot(&sbOut, buf);
        sAppendN(&sbOut,  ";\n", 2);
        j++;
      }
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_mexp && tb.isMexp) {
      sAppend(&sbOut, "\n  for (int _i = 0; _i < %d; _i++) _mat[_i] = 0.0;\n", tb.de.n * tb.de.n);
      for (j = 0; j < NV; j++) {
        char cmt1[100];
        char cmt2[100];
        int res = parse_micro_constant(tb.ss.line[j], cmt1, cmt2);
        if (res) {
          int idx1 = -1, idx2 = -1;
          for (int k = 0; k < tb.de.n; k++) {
            if (strcmp(tb.de.line[k], cmt1) == 0) idx1 = k;
            if (strcmp(tb.de.line[k], cmt2) == 0) idx2 = k;
          }
          if (idx1 != -1 && idx2 != -1) {
            sAppend(&sbOut, "  _mat[__DDT%d__ * %d + __DDT%d__] += ", idx1, tb.de.n, idx2);
            doDot(&sbOut, tb.ss.line[j]);
            sAppendN(&sbOut, ";\n", 2);

            if (res != 2) {
              sAppend(&sbOut, "  _mat[__DDT%d__ * %d + __DDT%d__] -= ", idx1, tb.de.n, idx1);
              doDot(&sbOut, tb.ss.line[j]);
              sAppendN(&sbOut, ";\n", 2);
            }
          }
        }
      }
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_indLinVec && tb.isMexp) {
      sAppend(&sbOut, "\n  for (int _i = 0; _i < %d; _i++) _matf[_i] = _IR[_i];\n", tb.de.n);
      for (j = 0; j < NV; j++) {
        if (strncmp(tb.ss.line[j], "rx_indLin_", 10) == 0) {
          const char *cmt = tb.ss.line[j] + 10;
          int idx = -1;
          for (int k = 0; k < tb.de.n; k++) {
            if (strcmp(tb.de.line[k], cmt) == 0) {
              idx = k;
              break;
            }
          }
          if (idx != -1) {
            sAppend(&sbOut, "  _matf[__DDT%d__] += ", idx);
            doDot(&sbOut, tb.ss.line[j]);
            sAppendN(&sbOut, ";\n", 2);
          }
        }
      }
      sAppendN(&sbOut,  "}\n", 2);
    } else {
      sAppendN(&sbOut,  "}\n", 2);
    }
  }
  rdSplice();
  dropDeadPrologue();
  _rxode2parse_unprotect();
}

void writeSb(sbuf *sbb, FILE *fp){
  // Adapted from ideas by Christian H
  // http://forums.codeguru.com/showthread.php?77477-What-is-the-fastest-way-to-write-data-to-a-file
  unsigned totalWritten=0;
  const unsigned OS_PAGESIZE = 4*1024;
  while( totalWritten < sbb->o) {
    register unsigned toWrite = min( OS_PAGESIZE, sbb->o - totalWritten);
    register unsigned written = fwrite(sbb->s + totalWritten, 1, toWrite, fp);
    if( toWrite != written){
      fclose(fp);
      _rxode2parse_unprotect();
      err_trans("IO error writing parsed C file");
    } else{
      totalWritten += written; // add the written bytes
    }
  }
  if (totalWritten != sbb->o) {
    fclose(fp);
    _rxode2parse_unprotect();
    err_trans("IO error writing parsed C file");
  }
}

extern SEXP _goodFuns;
void rxGoodFunsBuild(void);

static inline int rxgIsIdChar(char c) {
  return isalnum((unsigned char)c) || c == '_' || c == '.';
}

// is the identifier b[0..n) t, or time in any case?
static inline int rxgIsTimeId(const char *b, size_t n) {
  if (n == 1) return b[0] == 't';
  if (n != 4) return 0;
  return tolower((unsigned char)b[0]) == 't' && tolower((unsigned char)b[1]) == 'i' &&
    tolower((unsigned char)b[2]) == 'm' && tolower((unsigned char)b[3]) == 'e';
}

// is the identifier b[0..n) one whose value moves with time: t/time,
// linCmt*() or one of the NULL-terminated names fns?
static inline int rxgIsTimeDepId(const char *b, size_t n, const char *const *fns) {
  if (rxgIsTimeId(b, n)) return 1;
  if (n >= 6 && strncmp(b, "linCmt", 6) == 0) return 1;
  for (int k = 0; fns[k] != NULL; k++) {
    if (strlen(fns[k]) == n && strncmp(b, fns[k], n) == 0) return 1;
  }
  return 0;
}

// 1 when the normalized model reads time: t/time, or a function whose value
// moves with time between records (tad(), tafd(), transit(), delay(),
// past(), linCmt()); rxModelVars()$flags["timeDep"]
int rxgUsesTime(const char *s) {
  static const char *const fns[] = {"tad", "tad0", "tafd", "tafd0", "transit",
                                    "delay", "past", NULL};
  const char *p = s;
  while (*p) {
    if (isalpha((unsigned char)*p) || *p == '_' || *p == '.') {
      const char *b = p;
      while (*p && rxgIsIdChar(*p)) p++;
      if (rxgIsTimeDepId(b, (size_t)(p - b), fns)) return 1;
    } else if (isdigit((unsigned char)*p)) {
      while (*p && (isalnum((unsigned char)*p) || *p == '.')) p++;
    } else {
      p++;
    }
  }
  return 0;
}

// Writes <c_file>l (eg model.cl): OpenCL C for rxg_dydt()/rxg_jac() for a
// model whose flags["gpuSafe"] is 1.  nState counts the solved states only:
// a cmt() without d/dt() (nlmixr2's endpoint compartments) comes after them
// and is never integrated.
static void writeRxgDevice(const char *cfile, const char *prefix,
                           const char *libname, const char *pMd5,
                           const char *libname2, int nState, int nLhs,
                           int nPar, int gpuSafe) {
  if (!gpuSafe) return;
  sbuf path; sNull(&path); sIni(&path);
  sAppend(&path, "%sl", cfile);
  FILE *fp = fopen(path.s, "wb");
  sFree(&path);
  if (fp == NULL) return;
  sbuf body; sNull(&body); sIni(&body);
  _rxgDev = 1;
  rxgPreClassify();
  sbuf keyHdr; sNull(&keyHdr); sIni(&keyHdr);
  if (_rxgNPre > 0) {
    rxgPreOkFn(&body);
    rxgPreKeyFns(&keyHdr, &body);
    _rxgPreMode = 1;
    sbOut.s[0] = '\0'; sbOut.o = 0;
    codegen(ode_dydt, prefix, libname, pMd5, libname2);
    sAppend(&body, "%s", sbOut.s);
    _rxgPreMode = 0;
  }
  sbOut.s[0] = '\0'; sbOut.o = 0;
  codegen(ode_dydt, prefix, libname, pMd5, libname2);
  sAppend(&body, "%s", sbOut.s);
  sbOut.s[0] = '\0'; sbOut.o = 0;
  codegen(ode_jac, prefix, libname, pMd5, libname2);
  sAppend(&body, "%s", sbOut.s);
  _rxgDev = 0;
  int nPre = _rxgNPre, nPreU = _rxgNPreU;
  scInfoFree();
  rxgPreReset();
  sbOut.s[0] = '\0'; sbOut.o = 0;
  sAppend(&sbOut, "// rxode2 device (OpenCL C) model code\n");
  sAppend(&sbOut, "#define RXG_NEQ %d\n#define RXG_NLHS %d\n#define RXG_NPAR %d\n",
          nState, nLhs, nPar);
  sAppend(&sbOut, "#define RXG_NEQ1 %d\n#define RXG_NLHS1 %d\n#define RXG_NPAR1 %d\n",
          nState > 0 ? nState : 1, nLhs > 0 ? nLhs : 1, nPar > 0 ? nPar : 1);
  sAppend(&sbOut, "#define RXG_HAS_JAC %d\n", (found_jac == 1 && good_jac == 1) ? 1 : 0);
  sAppend(&sbOut, "#define RXG_HAS_DELAY %d\n", tb.hasDelay ? 1 : 0);
  sAppend(&sbOut, "#define RXG_NPRE %d\n#define RXG_NPREU %d\n%s", nPre, nPreU, keyHdr.s);
  sFree(&keyHdr);
  // delay() reads the history at t - T: time dependent too
  sAppend(&sbOut, "#define RXG_TIME %d\n", (tb.hasDelay || rxgUsesTime(sbNrm.s)) ? 1 : 0);
  if (tb.hasDelay) {
    // the delay() history keeps only the states delay() reads: column of a
    // state (RXG_DCOL) and state of a column (RXG_DSTATE)
    int nd = 0;
    sbuf dc, ds;
    sNull(&dc); sIni(&dc);
    sNull(&ds); sIni(&ds);
    for (int k = 0; k < tb.de.n; k++) {
      if ((tb.dprop[k] & propDelay) == 0) continue;
      sAppend(&dc, "(i) == __DDT%d__ ? %d : ", k, nd);
      sAppend(&ds, "(j) == %d ? __DDT%d__ : ", nd, k);
      nd++;
    }
    sAppend(&sbOut, "#define RXG_NDLY %d\n#define RXG_DCOL(i) (%s-1)\n#define RXG_DSTATE(j) (%s0)\n",
            nd, dc.s, ds.s);
    sFree(&dc);
    sFree(&ds);
  }
  sAppend(&sbOut, "%s", _rxgHdr.s);
  sAppend(&sbOut, "%s", "#include \"rxode2gpu/rxg_model.h\"\n");
  sAppend(&sbOut, "%s", body.s);
  writeSb(&sbOut, fp);
  fclose(fp);
  sFree(&body);
  sbOut.s[0] = '\0'; sbOut.o = 0;
}

SEXP _rxode2_codegen(SEXP c_file, SEXP prefix, SEXP libname,
                          SEXP pMd5, SEXP mvLast,
                          SEXP goodFuns, SEXP esDLagCode, SEXP esDFCode,
                          SEXP esDRateCode, SEXP esDDurCode, SEXP esD2FCode,
                          SEXP esD2LagCode, SEXP esD2RateCode, SEXP esD2DurCode,
                          SEXP esD3FCode, SEXP esDFQCode, SEXP esDLagJacCode,
                          SEXP esDLagQCode, SEXP esDDurQCode, SEXP esDMtCode) {
  _rxgDev = 0; // host code, even after an error left the device mode set
  rxgPreReset();
  // Event ("jump") sensitivities: the dLag/dF/dRate/dDur body lines are passed as
  // arguments (not a module global) so the setter and the codegen always run in
  // the same package instance -- the global channel was unreliable under
  // pkgload's load_all (setter and codegen could bind different rxode2 C
  // instances).
  _es_freeCode();
  _es_dLagCode = _es_dup(esDLagCode);
  _es_dFCode = _es_dup(esDFCode);
  _es_dRateCode = _es_dup(esDRateCode);
  _es_dDurCode = _es_dup(esDDurCode);
  _es_d2FCode = _es_dup(esD2FCode);
  _es_d2LagCode = _es_dup(esD2LagCode);
  _es_d2RateCode = _es_dup(esD2RateCode);
  _es_d2DurCode = _es_dup(esD2DurCode);
  _es_d3FCode = _es_dup(esD3FCode);
  _es_dFQCode = _es_dup(esDFQCode);
  _es_dLagJacCode = _es_dup(esDLagJacCode);
  _es_dLagQCode = _es_dup(esDLagQCode);
  _es_dDurQCode = _es_dup(esDDurQCode);
  _es_dMtCode = _es_dup(esDMtCode);
  _goodFuns = _rxode2parse_preserve(goodFuns);
  rxGoodFunsBuild();
  cslReset();
  if (!sbPm.o || !sbNrm.o){
    _rxode2parse_unprotect();
    err_trans("nothing in output queue to write");
  }
  if (!Rf_isString(c_file) || Rf_length(c_file) != 1){
    _rxode2parse_unprotect();
    err_trans("c_file should only be 1 file");
  }
  if (Rf_length(libname) != 2){
    _rxode2parse_unprotect();
    err_trans("libname needs 2 elements");
  }
  fpIO = fopen(CHAR(STRING_ELT(c_file,0)), "wb");
  err_msg((intptr_t) fpIO, "error opening output c file\n", -2);

  if (badMd5 || md5 == NULL){
    SET_STRING_ELT(VECTOR_ELT(mvLast, RxMv_md5), 0, Rf_mkChar(""));
  } else {
    SET_STRING_ELT(VECTOR_ELT(mvLast, RxMv_md5), 0, Rf_mkChar(md5));
  }
  SET_STRING_ELT(VECTOR_ELT(mvLast, RxMv_model), 1, Rf_mkChar(me_code == NULL ? "" : me_code));
  rxProtectGuard;
  SEXP trans = rxP(VECTOR_ELT(mvLast, RxMv_trans));
  sbuf buf; sNull(&buf);
  sIni(&buf);
  if (strcmp(CHAR(STRING_ELT(trans, 0)), CHAR(STRING_ELT(libname, 0)))) {
    SET_STRING_ELT(trans, 0, STRING_ELT(libname, 0)); // libname
    SET_STRING_ELT(trans, 2, STRING_ELT(prefix, 0)); // prefix
    const char *curPrefix = CHAR(STRING_ELT(prefix,0));
    sPrint(&buf, "%sdydt", curPrefix);
    SET_STRING_ELT(trans, 3, Rf_mkChar(buf.s)); // dydt
    sPrint(&buf, "%scalc_jac", curPrefix);
    SET_STRING_ELT(trans, 4, Rf_mkChar(buf.s)); // calc_jac
    sPrint(&buf, "%scalc_lhs", curPrefix);
    SET_STRING_ELT(trans, 5, Rf_mkChar(buf.s)); // calc_lhs
    sPrint(&buf, "%smodel_vars", curPrefix);
    SET_STRING_ELT(trans, 6, Rf_mkChar(buf.s)); // model_vars
    sPrint(&buf, "%stheta", curPrefix);
    SET_STRING_ELT(trans, 7, Rf_mkChar(buf.s)); // theta
    sPrint(&buf, "%sinis", curPrefix);
    SET_STRING_ELT(trans, 8, Rf_mkChar(buf.s)); // inis
    sPrint(&buf, "%sdydt_lsoda", curPrefix);
    SET_STRING_ELT(trans, 9, Rf_mkChar(buf.s)); // dydt_lsoda
    sPrint(&buf, "%scalc_jac_lsoda", curPrefix);
    SET_STRING_ELT(trans, 10, Rf_mkChar(buf.s)); // calc_jac_lsoda
    sPrint(&buf, "%sode_solver_solvedata", curPrefix);
    SET_STRING_ELT(trans, 11, Rf_mkChar(buf.s)); // ode_solver_solvedata
    sPrint(&buf, "%sode_solver_get_solvedata", curPrefix);
    SET_STRING_ELT(trans, 12, Rf_mkChar(buf.s)); // ode_solver_get_solvedata
    sPrint(&buf, "%sdydt_liblsoda", curPrefix);
    SET_STRING_ELT(trans, 13, Rf_mkChar(buf.s)); // dydt_liblsoda
    sPrint(&buf, "%sF", curPrefix);
    SET_STRING_ELT(trans, 14, Rf_mkChar(buf.s)); // F
    sPrint(&buf, "%sLag", curPrefix);
    SET_STRING_ELT(trans, 15, Rf_mkChar(buf.s)); // Lag
    sPrint(&buf, "%sRate", curPrefix);
    SET_STRING_ELT(trans, 16, Rf_mkChar(buf.s)); // Rate
    sPrint(&buf, "%sDur", curPrefix);
    SET_STRING_ELT(trans, 17, Rf_mkChar(buf.s)); // Dur
    sPrint(&buf, "%smtime", curPrefix);
    SET_STRING_ELT(trans, 18, Rf_mkChar(buf.s)); // mtime
    sPrint(&buf, "%sassignFuns", curPrefix);
    SET_STRING_ELT(trans, 19, Rf_mkChar(buf.s)); // assignFuns
    sPrint(&buf, "%sME", curPrefix);
    SET_STRING_ELT(trans, 20, Rf_mkChar(buf.s)); // ME
    sPrint(&buf, "%sIndF", curPrefix);
    SET_STRING_ELT(trans, 21, Rf_mkChar(buf.s)); // IndF
  }
  //sPrint(&_mv, "%s", CHAR(STRING_ELT(PROTECT(_rxode2_rxQs(mvLast)), 0))); pro++;
  SEXP rawMV = rxP(_rxode2_rxQs(mvLast));
  sPrint(&_mv,"   SEXP rw    = PROTECT(Rf_allocVector(RAWSXP, %d));pro++;\n", Rf_length(rawMV));
  unsigned char *raw = RAW(rawMV);
  sAppendN(&_mv, "    unsigned char r[]={", 23);
  for (int i = 0; i < Rf_length(rawMV); i++) {
    if (i > 0){
      sAppendN(&_mv, ", ", 2);
    } if (i % 10 == 0) {
      sAppendN(&_mv, "\n                ", 17);
    }
    sAppend(&_mv, "0x%02x", raw[i]);
  }
  sAppendN(&_mv, "\n                };\n", 20);
  sAppendN(&_mv, "    memcpy(RAW(rw), r, sizeof(r));\n", 35);
  sFree(&buf);
  //SET_STRING_ELT(tran, 0, Rf_mkChar());
  sFree(&sbOut);
  sIniTo(&sbOut, (int)((sbPm.sN)*5.3));
  sFree(&_rxgHdr);
  sIni(&_rxgHdr);

  SEXP stateOrd = rxP(VECTOR_ELT(mvLast, RxMv_stateOrd));
  int nOrd = Rf_length(stateOrd);
  if (nOrd > 0) {
    SEXP stateOrdNames = rxP(Rf_getAttrib(stateOrd, R_NamesSymbol));
    int *stateOrdInt = INTEGER(stateOrd);
    sAppend(&sbOut, "// Define translation state order for %d states\n", Rf_length(stateOrd));
    // Re-key the __DDT defines by each state's actual tb.de index, so that
    // __DDT<tb.de index>__ expands to that state's __zzStateVar__ slot (== the
    // stateOrd loop index i).  Every __DDT *use* in this file indexes by the
    // tb.de loop position (codegen reads/writes __zzStateVar__[__DDT<i>__] with
    // i the tb.de index, and the Jacobian/matrix code finds idx via
    // tb.de.line[k]); keying the *define* by stateOrdInt[i]-1 only agrees with
    // that when tb.de order matches stateOrd order.  An endpoint that injects an
    // observation cmt() (registered ahead of the linCmt compartments, which
    // calcLinCmt appends last) breaks that alignment and made in-equation reads
    // of e.g. peripheral1 resolve to an unwritten slot (== 0).  Mapping by NAME
    // fixes all uses and is a no-op when the orders already agree.
    //
    // Match each stateOrd name to its tb.de index; the injected observation
    // compartment (stateOrd name may be "NA") is never read in equations, so it
    // gets any leftover (unclaimed) tb.de index -- guaranteeing no duplicate
    // __DDT keys.
    {
      int nde = tb.de.n;
      // tb.de index claimed by a matched state (-1 == free)
      int *deClaimed = (int*)R_alloc(nde > 0 ? nde : 1, sizeof(int));
      for (int k = 0; k < nde; k++) deClaimed[k] = 0;
      // tb.de index assigned to each stateOrd slot (-1 == not yet assigned)
      int *slotDe = (int*)R_alloc(nOrd > 0 ? nOrd : 1, sizeof(int));
      for (int i = 0; i < nOrd; i++) slotDe[i] = -1;
      // First pass: name-match stateOrd entries to tb.de indices
      for (int i = 0; i < nOrd; i++) {
        const char *nm = CHAR(STRING_ELT(stateOrdNames, i));
        for (int k = 0; k < nde; k++) {
          if (!deClaimed[k] && !strcmp(tb.de.line[k], nm)) {
            slotDe[i] = k;
            deClaimed[k] = 1;
            break;
          }
        }
      }
      // Second pass: give unmatched stateOrd entries the leftover tb.de indices
      for (int i = 0; i < nOrd; i++) {
        if (slotDe[i] == -1) {
          for (int k = 0; k < nde; k++) {
            if (!deClaimed[k]) {
              slotDe[i] = k;
              deClaimed[k] = 1;
              break;
            }
          }
        }
      }
      for (int i = 0; i < nOrd; i++) {
        // __DDT<tb.de index>__ -> __zzStateVar__ slot i.  In every model
        // tb.de.n == nOrd (each solved state is a declared compartment), so a
        // tb.de index is always found; fall back to the legacy key only if the
        // table is somehow shorter, to avoid emitting __DDT-1__.
        int ddtKey = (slotDe[i] >= 0) ? slotDe[i] : (stateOrdInt[i]-1);
        sAppend(&sbOut, "#define __DDT%d__ %d // %s\n", ddtKey, i,
                CHAR(STRING_ELT(stateOrdNames, i)));
        if (!strcmp("depot", CHAR(STRING_ELT(stateOrdNames, i)))) {
          sAppend(&sbOut, "#define _DEPOT_ %d // %s\n", i,
                  CHAR(STRING_ELT(stateOrdNames, i)));
        } else if (!strcmp("central", CHAR(STRING_ELT(stateOrdNames, i)))) {
          sAppend(&sbOut, "#define _CENTRAL_ %d // %s\n", i,
                  CHAR(STRING_ELT(stateOrdNames, i)));
        }
      }
    }
    sAppend(&_rxgHdr, "%s", sbOut.s);
    writeSb(&sbOut, fpIO);
    sbOut.o = 0;
  }
  SEXP lhsOrd = rxP(VECTOR_ELT(mvLast, RxMv_lhsOrd));
  int  nLhs  =  Rf_length(lhsOrd);
  if (nLhs > 0) {
    SEXP lhsOrdNames = rxP(Rf_getAttrib(lhsOrd, R_NamesSymbol));
    int *lhsOrdInt = INTEGER(lhsOrd);
    sAppend(&sbOut, "// Define %d LHS values\n", nLhs);
    for (int i = 0; i < nLhs; i++){
      sAppend(&sbOut, "#define _LHS_%d_ %d // %s\n", lhsOrdInt[i], i,
              CHAR(STRING_ELT(lhsOrdNames, i)));
    }
    sAppend(&_rxgHdr, "%s", sbOut.s);
    writeSb(&sbOut, fpIO);
    sbOut.o = 0;
  }
  int nPar = Rf_length(VECTOR_ELT(mvLast, RxMv_params));
  int gpuSafe = INTEGER(VECTOR_ELT(mvLast, RxMv_flags))[RxMvFlag_gpuSafe];
  rxUPAll();
  cslSetup();
  // show_ode = 1 dydt
  // show_ode = 2 Jacobian
  // show_ode = 3 Ini statement
  // show_ode = 0 LHS
  // show_ode = 5 functional bioavailibility
  // show_ode = 6 functional rate
  scCgSetup(); // the subject-level units, before the header uses them
  gCode(1); // d/dt()
  gCode(2); // jac
  gCode(3); // ini()
  gCode(0); //
  gCode(5);
  gCode(6);
  gCode(7);
  gCode(8);
  gCode(9); // mtime
  gCode(10); //mat
  gCode(11); //matF
  gCode(ode_past); // non-constant delay() pre-history _rxPast()
  // _rxSubjConst(), the subject-level values (codegenSubjConst.h)
  (&sbOut)->s[0] = '\0';
  (&sbOut)->o = 0;
  scCgWriteFn();
  dropDeadPrologue();
  writeSb(&sbOut, fpIO);
  gCode(ode_dLag); // event-sensitivity d(alag)/dp
  gCode(ode_dF);   // event-sensitivity d(F)/dp
  gCode(ode_dRate);// event-sensitivity d(rate)/dp
  gCode(ode_dDur); // event-sensitivity d(dur)/dp
  gCode(ode_d2F);  // second-order event-sensitivity d2(F)/dp/dq
  gCode(ode_d2Lag);  // second-order event-sensitivity d2(alag)/dp/dq
  gCode(ode_d2Rate); // second-order event-sensitivity d2(rate)/dp/dq
  gCode(ode_d2Dur);  // second-order event-sensitivity d2(dur)/dp/dq
  gCode(ode_d3F);    // third-order event-sensitivity d3(F)/dp/dq/dr
  gCode(ode_dFQ);    // event-sensitivity d(F)/dq (Phase H1 dtau/lag row)
  gCode(ode_dLagJac);// event-sensitivity d(f_k)/dq (Phase H1 dtau/lag row)
  gCode(ode_dLagQ);  // event-sensitivity d(alag)/dq (Phase H1 dtau/lag row guard)
  gCode(ode_dDurQ);  // event-sensitivity d(dur)/dq (modeled-DUR continuous-forcing 2nd order)
  gCode(ode_dMt);    // event-sensitivity moving mtime() tables
  _rxCrossState = VECTOR_ELT(mvLast, RxMv_state);
  _rxCrossNlhs = Rf_length(VECTOR_ELT(mvLast, RxMv_lhs));
  gCode(4); // Registration
  _rxCrossState = NULL;
  scCgFree();
  writeFooter(); // undef
  fclose(fpIO);
  writeRxgDevice(CHAR(STRING_ELT(c_file,0)), CHAR(STRING_ELT(prefix,0)),
                 CHAR(STRING_ELT(libname, 0)), CHAR(STRING_ELT(pMd5,0)),
                 CHAR(STRING_ELT(libname, 1)), nOrd - tb.nExtra, nLhs, nPar, gpuSafe);
  parseFree(0);
  reset();
  _es_freeCode(); // event-sensitivity code is single-use per model
  cslReset();
  return R_NilValue;
}
