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

// The event-sensitivity code of function show_ode (NULL for any other)
static const char *esCodeFor(int show_ode) {
  switch (show_ode) {
  case ode_dLag: return _es_dLagCode;
  case ode_dF: return _es_dFCode;
  case ode_dRate: return _es_dRateCode;
  case ode_dDur: return _es_dDurCode;
  case ode_d2F: return _es_d2FCode;
  case ode_d2Lag: return _es_d2LagCode;
  case ode_d2Rate: return _es_d2RateCode;
  case ode_d2Dur: return _es_d2DurCode;
  case ode_d3F: return _es_d3FCode;
  case ode_dFQ: return _es_dFQCode;
  case ode_dLagJac: return _es_dLagJacCode;
  case ode_dLagQ: return _es_dLagQCode;
  case ode_dDurQ: return _es_dDurQCode;
  case ode_dMt: return _es_dMtCode;
  }
  return NULL;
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
  return cslPropReadsState(ALAG);
}

int rxFReadsState(void) {
  return cslPropReadsState(FBIO);
}

int rxModeledVaries(void) {
  return !cslModeledOfParams();
}

int rxDdtReadsHist(void) {
  return cslDdtReadsHist();
}

// The variables whose change between records changes the solve (flags
// attribute "solveVars")
SEXP rxSolveVars(void) {
  rxProtectGuard;
  int *use = (int*)rxMemRalloc(fixed, NV > 0 ? NV : 1, sizeof(int));
  cslSolveUses(use);
  int n = 0;
  for (int i = 0; i < NV; ++i) n += use[i] != 0;
  SEXP ret = rxP(Rf_allocVector(STRSXP, n));
  for (int i = 0, j = 0; i < NV; ++i) {
    if (use[i]) SET_STRING_ELT(ret, j++, Rf_mkChar(tb.ss.line[i]));
  }
  rxUPAll();
  return ret;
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

// State i of the initial conditions, up to its value: a sensitivity is off with its state, as in d/dt() (parseDdt.h)
static void cgIniState(int i) {
  int base = sensBaseDe(tb.de.line[i]);
  sAppend(&sbOut, "  __zzStateVar__[__DDT%d__]=((double)(_ON[__DDT%d__]))*", i, i);
  if (base >= 0) sAppend(&sbOut, "((double)(_ON[__DDT%d__]))*", base);
  sAppendN(&sbOut, "(", 1);
}

static void cgJacOffRows(void);
// Device code: closes rxg_pre()/rxg_dydt()/rxg_jac(); 1 when it did
static int rxgDevClose(int show_ode) {
  if (!_rxgDev) return 0;
  if (show_ode != ode_dydt && show_ode != ode_jac) return 0;
  if (show_ode == ode_jac) cgJacOffRows();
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
// they read: _update_par_ptr_rd() with the parameters _cgRead names
// (cgUseBegin()), unless the function reads _PP directly.
static int *_cgRead = NULL;
static int _cgDirect = 1;

static int rdIsPopulated(int i) {
  return tb.lh[i] != isLHS && !(tb.lh[i] == isLHSparam && tb.ini[i] == 1);
}

static void rdWriteUpdate(const char *tt) {
  int nrd = 0, all = 1, j = 0;
  if (_cgRead != NULL && !_cgDirect) {
    for (int i = 0; i < NV; ++i) {
      if (shouldSkipPrintLhsI(print_populateParameters, 1, i)) continue;
      if (rdIsPopulated(i)) {
        if (_cgRead[i]) nrd = j + 1;
        else all = 0;
      }
      j++;
    }
  }
  // a model without covariates: both calls return at once (approx.cpp), so skip the call
  const char *g = "if (_solveData->op->do_par_cov) ";
  if (all) {
    sAppend(&sbOut, "  %s_update_par_ptr(%s, _cSub, _solveData, _idx);\n", g, tt);
    return;
  }
  if (nrd == 0) {
    sAppend(&sbOut, "  %s_update_par_ptr_rd(%s, _cSub, _solveData, _idx, NULL, 0);\n", g, tt);
    return;
  }
  sAppend(&sbOut, "  static const unsigned char _rxRd[%d] = {", nrd);
  j = 0;
  for (int i = 0; i < NV && j < nrd; ++i) {
    if (shouldSkipPrintLhsI(print_populateParameters, 1, i)) continue;
    sAppend(&sbOut, j ? ",%d" : "%d", rdIsPopulated(i) && _cgRead[i]);
    j++;
  }
  sAppend(&sbOut, "};\n  %s_update_par_ptr_rd(%s, _cSub, _solveData, _idx, _rxRd, %d);\n", g, tt, nrd);
}

// the event-sensitivity derivatives of F()
static inline int ode_is_es_f(int show_ode) {
  return show_ode == ode_dF || show_ode == ode_d2F || show_ode == ode_d3F || show_ode == ode_dFQ;
}

// The derivatives of a modeled f() read through a modeled alag() name
// rxEsAtDose_<par> (the parameter as alag() reads it, at the dose record) and
// rxEsSlope<n>_<par> (the n-th time derivative at the arrival of the covariate
// that is parameter par, 0 when it is not one; .rxEventSensDerivs()).

// Whether model variable `line` (dots written _DoT_ in C) is name[0..n)
static int esVarNameIs(const char *line, const char *name, size_t n) {
  size_t m = 0;
  for (const char *q = line; *q; q++) {
    if (*q == '.') {
      if (m + 5 > n || strncmp(name + m, "_DoT_", 5)) return 0;
      m += 5;
    } else {
      if (m >= n || name[m] != *q) return 0;
      m++;
    }
  }
  return m == n;
}

// The parameter (_PP) index of name[0..n), or -1
static int esParIndex(const char *name, size_t n) {
  int j = 0;
  for (int i = 0; i < NV; i++) {
    if (shouldSkipPrintLhsI(print_populateParameters, 1, i)) continue;
    if (esVarNameIs(tb.ss.line[i], name, n)) return j;
    j++;
  }
  return -1;
}

static int esIsIdChar(char c) {
  return isalnum((unsigned char)c) || c == '_';
}

// Declares every distinct <tok><name> of `code` once: `fmt` gets the name and
// the parameter index (absent: `fmt0`, with the name only)
static void esDeclTok(const char *code, const char *tok, const char *fmt, const char *fmt0) {
  size_t nt = strlen(tok);
  for (const char *q = code; (q = strstr(q, tok)) != NULL; q += nt) {
    if (q != code && esIsIdChar(q[-1])) continue;
    const char *nm = q + nt, *e = nm;
    while (esIsIdChar(*e)) e++;
    size_t n = (size_t)(e - nm);
    if (n == 0) continue;
    // first appearance only
    int seen = 0;
    for (const char *r = code; !seen && (r = strstr(r, tok)) != NULL && r < q; r += nt) {
      if (r != code && esIsIdChar(r[-1])) continue;
      const char *re = r + nt;
      while (esIsIdChar(*re)) re++;
      seen = (size_t)(re - (r + nt)) == n && !strncmp(r + nt, nm, n);
    }
    if (seen) continue;
    int j = esParIndex(nm, n);
    if (j < 0) {
      sAppend(&sbOut, fmt0, (int)n, nm);
    } else {
      sAppend(&sbOut, fmt, (int)n, nm, j);
    }
  }
}

// The parameter update of the f() rows of the event-sensitivity code
static void writeEsFParPtr(int show_ode) {
  const char *es = esCodeFor(show_ode);
  if (es != NULL && (strstr(es, "rxEsAtDose_") != NULL || strstr(es, "rxEsAtDoseTime") != NULL)) {
    // the alag() inside the f() rows reads the parameters as alag() does
    // (alag() reads t at the dose record too: rxEsAtDoseTime)
    sAppend(&sbOut, "  double _esAtLagT = _rxUpdateAtLag(_cSub, _solveData, _idx);\n  (void)_esAtLagT;\n");
    if (strstr(es, "rxEsAtDoseTime") != NULL) {
      sAppend(&sbOut, "  double rxEsAtDoseTime = ISNA(_esAtLagT) ? t : _esAtLagT;\n");
    }
    esDeclTok(es, "rxEsAtDose_", "  double rxEsAtDose_%.*s = _PP[%d];\n",
              "  double rxEsAtDose_%.*s = 0.0;\n");
  }
  // f() of a modeled rate()/dur() infusion, and of a fixed-rate infusion for its
  // stop, is read at its data record (getAmtAtRecord()): _esFRaw
  sAppend(&sbOut, "  if (_esFRaw >= 0) _rxEsFAtRec(_cSub, _solveData, _esFRaw);\n"
          "  else _update_par_ptr(_esAtRec ? NA_REAL : __t, _cSub, _solveData, _idx);\n");
  if (es != NULL) {
    esDeclTok(es, "rxEsSlope1_", "  double rxEsSlope1_%.*s = _rxCovSlopeP(__t, _cSub, _solveData, _idx, %d, 1);\n",
              "  double rxEsSlope1_%.*s = 0.0;\n");
    esDeclTok(es, "rxEsSlope2_", "  double rxEsSlope2_%.*s = _rxCovSlopeP(__t, _cSub, _solveData, _idx, %d, 2);\n",
              "  double rxEsSlope2_%.*s = 0.0;\n");
    esDeclTok(es, "rxEsSlope3_", "  double rxEsSlope3_%.*s = _rxCovSlopeP(__t, _cSub, _solveData, _idx, %d, 3);\n",
              "  double rxEsSlope3_%.*s = 0.0;\n");
  }
}

// The parameter update at the top of each generated function
static void writeUpdateParPtr(int show_ode) {
  if (_rxgDev) {
    sAppend(&sbOut, "  double _rxgPP[RXG_NPAR1];\n  const double *_PP = rxg_par(_rxg, __t, _rxgPP);\n  (void)_PP;\n");
    return;
  }
  if (show_ode == ode_dMt) {
    // the record's covariates, or those at __t when _esMtJump() flags an
    // evaluation beside the moving time (_dMtSave[-1])
    sAppend(&sbOut, "  _update_par_ptr(_dMtSave[-1] != 0.0 ? __t : NA_REAL, _cSub, _solveData, _idx);\n");
    return;
  }
  // dLagJac differentiates the right-hand side, so it reads the covariates
  // the right-hand side reads at its time; the derivatives of a modeled F()
  // read them as F() does: at the time the dose arrives, or at the dose record
  // with doseAtRecord (getAmtAtRecord()) or for a modeled rate()/dur() infusion
  // (updateRate()/updateDur()), or when rxEsLag()/rxEsRec() ask for d3F's
  // alag()/rate()/dur() rows (_esAtRec).  The others, and the derivatives of a
  // model without a modeled F() (nothing in them reads a covariate), read them
  // at the dose record, as alag()/rate()/dur() do
  if (ode_is_es_dcode(show_ode) && show_ode != ode_dLagJac) {
    if (foundF && ode_is_es_f(show_ode)) {
      writeEsFParPtr(show_ode);
      return;
    }
    show_ode = ode_lag;
  }
  switch (show_ode) {
  case ode_ini:
    sAppendN(&sbOut, "  _update_par_ptr(0.0, _cSub, _solveData, _idx);\n", 49);
    break;
  case ode_lag:
  case ode_rate:
  case ode_dur:
  case ode_mtime:
    // functional lag, rate, duration, mtime, event-sensitivity dLag/dF
    sAppendN(&sbOut, "  _update_par_ptr(NA_REAL, _cSub, _solveData, _idx);\n", 53);
    break;
  case ode_indLinVec:
  case ode_mexp:
    rdWriteUpdate("_t");
    break;
  case ode_dydt:
  case ode_jac:
    rdWriteUpdate("__t");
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
  for (int i = 0; i < pkTimeCopies.n; ++i) {
    sAppend(&sbOut, "  double _rxPk_%s = 0.0;\n  (void)_rxPk_%s;\n", pkTimeCopies.v[i], pkTimeCopies.v[i]);
  }
}

static inline void appendModelLine(int i, const char *line) {
  int pk = _pkLine != NULL && _pkLine[i];
  int start = 0, len = 0;
  // a temporary keeps its line, and gets the record-time copy after it
  if (!pk || pkTimeTemp(i, &start, &len)) sAppend(&sbOut, "  %s", line);
  if (pk) {
    sAppendN(&sbOut, "  ", 2);
    pkTimeAppendLine(&sbOut, line);
  }
}

SEXP _rxode2_rxQs(SEXP);
SEXP _rxode2_rxQr(SEXP);
SEXP getRxode2ParseDf(void);
SEXP getRxode2ParseGetPointerAssignment(void);

static FILE *fpIO;

// A variable the function does not name (_cgUse) is not declared, silenced
// or loaded; its load still counts its _PL/_PP index
static inline int cgSkipVar(int scenario, int i, int *j) {
  if (_cgUse == NULL || _cgUse[i]) return 0;
  switch (scenario) {
  case print_lastLhsValue:
  case print_populateParameters:
    (*j)++;
    return 1;
  case print_double:
  case print_void:
    return 1;
  }
  return 0;
}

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
    if (shouldSkipPrintLhsI(scenario, lhs, i) || cgSkipVar(scenario, i, &j)) continue;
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


// User C code (rxFunParse() functions, extraC) is written to extraC.h after this
// runs, and its macros can name model variables a function body never names.
// The macros visible to the generated file cannot be known here, so a model with
// any user C keeps every prologue line (also when the R side cannot be asked).
static int _cgKeepAll = 0;
static void cgUserC(void) {
  rxProtectGuard;
  int err = 0;
  SEXP fn = rxP(Rf_lang3(R_DoubleColonSymbol, Rf_install("rxode2"), Rf_install(".extraCnow")));
  SEXP call = rxP(Rf_lang1(fn));
  SEXP r = rxP(R_tryEvalSilent(call, R_GlobalEnv, &err));
  _cgKeepAll = 1;
  if (!err && TYPEOF(r) == STRSXP) {
    _cgKeepAll = 0;
    for (int i = Rf_length(r); i--;) {
      for (const char *c = CHAR(STRING_ELT(r, i)); *c; ++c) {
        if (!isspace((unsigned char)*c)) { _cgKeepAll = 1; break; }
      }
    }
  }
  rxUPAll();
}
#include "codegenChunk.h"
#include "codegenSubjConst.h"

// A model with linCmt() compartments AND ODE states reads the linCmt amounts
// (and, with linCmtB(), their sensitivities) as states.  The row solve --
// linCmtA(), or linCmtB() with which1 = which2 = -1 -- advances them to the
// time t of this evaluation (into ind->linCmtSave: the amounts depot (oral
// only), central, peripheral1, peripheral2, then the sensitivities in the
// order calcLinCmt() declares them); the state vector holds them at the start
// of the interval.  So the generated dydt re-reads them from linCmtSave right
// after the row-solve statement, and (hoist) also before the first statement
// that reads one when that statement is written above the linCmt() line.
static const char *linCmtNm[4] = {"depot", "central", "peripheral1", "peripheral2"};

// the tb.de index of linCmt() compartment j (of linCmtNm), -1 when linCmt()
// has no such compartment (no ka, or fewer compartments): an ODE state with
// that name is then the user's own
static int linCmtDeIdx(int j) {
  if ((j == 0 && !tb.hasKa) || (j >= 2 && tb.ncmt < j)) return -1;
  for (int i = 0; i < tb.de.n; i++) {
    if (!strcmp(tb.de.line[i], linCmtNm[j])) return i;
  }
  return -1;
}

static inline int linCmtIdCh(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '.';
}

// does `line` contain the identifier `id` as a whole token?
static int linCmtHasTok(const char *line, const char *id) {
  size_t n = strlen(id);
  for (const char *q = line; (q = strstr(q, id)) != NULL; q++) {
    if ((q == line || !linCmtIdCh(q[-1])) && !linCmtIdCh(q[n])) return 1;
  }
  return 0;
}

// does `line` assign `id` (id = ..., not ==)?
static int linCmtAssigns(const char *line, const char *id) {
  while (*line == ' ' || *line == '\t') line++;
  size_t n = strlen(id);
  if (strncmp(line, id, n) != 0 || linCmtIdCh(line[n])) return 0;
  line += n;
  while (*line == ' ') line++;
  return line[0] == '=' && line[1] != '=';
}

// whether state `nm` is a linCmtB() sensitivity, rx__sens_<cmt>_BY_<slot>
static int linCmtIsSensNm(const char *nm) {
  static const char *slot[7] = {"p1", "v1", "p2", "p3", "p4", "p5", "ka"};
  if (!tb.linB || strncmp(nm, "rx__sens_", 9) != 0) return 0;
  nm += 9;
  for (int j = 0; j < 4; j++) {
    size_t n = strlen(linCmtNm[j]);
    if (strncmp(nm, linCmtNm[j], n) != 0 || strncmp(nm + n, "_BY_", 4) != 0) continue;
    for (int k = 0; k < 7; k++) {
      if (!strcmp(nm + n + 4, slot[k])) return 1;
    }
  }
  return 0;
}

// the linCmtSave slot of state i (tb.de index), -1 when it is not a linCmt()
// amount or sensitivity
static int linCmtSlot(int i) {
  int nLin = 0, k = -1;
  for (int j = 0; j < 4; j++) {
    int d = linCmtDeIdx(j);
    if (d < 0) continue;
    if (d == i) k = nLin;
    nLin++;
  }
  if (k >= 0 || !linCmtIsSensNm(tb.de.line[i])) return k;
  k = nLin;
  for (int d = 0; d < i; d++) {
    if (linCmtIsSensNm(tb.de.line[d])) k++;
  }
  return k;
}

// whether `line` reads a linCmt() amount or sensitivity
int linCmtReadsAmount(const char *line) {
  if (!tb.linCmt) return 0;
  for (int i = 0; i < tb.de.n; i++) {
    if (linCmtSlot(i) >= 0 && linCmtHasTok(line, tb.de.line[i])) return 1;
  }
  return 0;
}

static int linCmtMixedModel(void) {
  if (!tb.linCmt) return 0;
  for (int i = 0; i < tb.de.n; i++) {
    if (linCmtSlot(i) < 0) return 1;
  }
  return 0;
}

// past the n-th top-level comma of the call whose arguments start at q; NULL
// when the call closes first
static const char *linCmtSkipArgs(const char *q, int n) {
  int depth = 1, arg = 0;
  while (*q && depth > 0 && arg < n) {
    if (*q == '(') depth++;
    if (*q == ')') depth--;
    if (*q == ',' && depth == 1) arg++;
    q++;
  }
  return arg < n ? NULL : q;
}

// whether the linCmtB( call at a has which1 = which2 = -1
static int linCmtIsRowSolveB(const char *a) {
  const char *q = linCmtSkipArgs(a + 8, 6);
  if (q == NULL) return 0;
  char *e;
  long w1 = strtol(q, &e, 10);
  while (*e == ' ') e++;
  if (e == q || *e != ',') return 0;
  q = e + 1;
  long w2 = strtol(q, &e, 10);
  return e != q && w1 == -1 && w2 == -1;
}

// the row-solve call on `line`: linCmtA(, or linCmtB( with which1 = which2 =
// -1 (its 7th and 8th arguments); NULL when there is none
static const char *linCmtSolveCall(const char *line) {
  if (line == NULL) return NULL;
  const char *a = strstr(line, "linCmtA(");
  if (a != NULL) return a;
  for (a = strstr(line, "linCmtB("); a != NULL; a = strstr(a + 8, "linCmtB(")) {
    if (linCmtIsRowSolveB(a)) return a;
  }
  return NULL;
}

static inline void linCmtRefreshAmounts(const char *line) {
  if (!linCmtMixedModel() || linCmtSolveCall(line) == NULL) return;
  for (int i = 0; i < tb.de.n; i++) {
    int k = linCmtSlot(i);
    if (k < 0) continue;
    sAppendN(&sbOut, "  ", 2);
    doDot(&sbOut, tb.ss.line[tb.di[i]]);
    sAppend(&sbOut, " = _ind->linCmtSave[%d]*((double)(_ON[__DDT%d__]));\n", k, i);
  }
}

// the statement `(void)linCmtA(...);` for the row-solve call on `line`
static inline void linCmtEmitCall(const char *line) {
  const char *a = linCmtSolveCall(line), *q = a + 8;
  int depth = 1;
  while (*q && depth > 0) {
    if (*q == '(') depth++;
    if (*q == ')') depth--;
    q++;
  }
  sAppend(&sbOut, "  (void)%.*s;\n", (int)(q - a), a);
}

// The linCmtA() statement, then the amounts at t.  During a steady-state
// iteration (doSS) linCmtA() advances the amounts over tout - tprior whatever
// the time asked for, which freezes them at the end of the cycle for the ODE
// states; give it the time of this evaluation as tout instead.  The hoisted
// copy (callOnly) evaluates only the linCmtA(...) call, so the statement's
// left-hand side keeps its value until the statement itself.
static inline int linCmtEmitA(const char *line, int callOnly) {
  if (!tb.linCmt || (!callOnly && !linCmtMixedModel()) || linCmtSolveCall(line) == NULL) return 0;
  sAppend(&sbOut, "%s", "  { double _lcTo = _ind->tout; if (_ind->doSS) _ind->tout = t;\n");
  if (callOnly) {
    linCmtEmitCall(line);
  } else {
    sAppend(&sbOut, "  %s", line);
  }
  linCmtRefreshAmounts(line);
  sAppend(&sbOut, "%s", "  _ind->tout = _lcTo; }\n");
  return 1;
}

// line i of dydt (sbPm) or calc_jac (sbPmDt) with the amounts at t after its
// linCmtA(); 0 when show_ode is neither or the line has no linCmtA()
static int linCmtEmitLine(int show_ode, int i) {
  if (show_ode == ode_dydt) return linCmtEmitA(sbPm.line[i], 0);
  if (show_ode == ode_jac) return linCmtEmitA(sbPmDt.line[i], 0);
  return 0;
}

// The sbPm line of the linCmtA() statement that is read by the generated dydt
// ahead of its own position: returns its index T, sets *at to the first
// top-level statement (a subject-level unit start, so outside any if/else and
// any cached unit) after the last assignment above T of every argument of
// linCmtA() (the hoisted copy goes there) and *firstRead to the first line
// reading an amount; -1 when nothing has to be hoisted.  A read above that
// point cannot be given the amount at t: it warns and keeps the old read.
// whether line i starts a top-level statement (a unit of codegenSubjConst.h)
static int linCmtTopLevel(int i) {
  if (scInfo.unit == NULL || scInfo.nLine != sbPm.n || i >= sbPm.n) return 1;
  return scInfo.uStart[scInfo.unit[i]] == i;
}

// the top-level statement holding line i
static int linCmtTopStart(int i) {
  if (scInfo.unit == NULL || scInfo.nLine != sbPm.n || i >= sbPm.n) return i;
  return scInfo.uStart[scInfo.unit[i]];
}

// the line after the top-level statement (the whole if/else block is one) that holds the last
// assignment above line T of the variable `tok`; 0 when it is not a variable assigned there.
// *same is set when that statement also holds line T: the call then reads a value that is
// assigned in the branch that makes the call, which no row-level solve can have
static int linCmtArgDefinedAt(const char *tok, int T, int *same) {
  int isVar = (tok[0] >= 'a' && tok[0] <= 'z') || (tok[0] >= 'A' && tok[0] <= 'Z');
  if (!isVar || strcmp(tok, "t") == 0) return 0;
  for (int j = T; j--;) {
    if (!linCmtAssigns(sbPm.line[j], tok)) continue;
    *same = !linCmtTopLevel(T) && linCmtTopStart(j) == linCmtTopStart(T);
    if (scInfo.unit == NULL || scInfo.nLine != sbPm.n) return j + 1;
    return scInfo.uEnd[scInfo.unit[j]] + 1;
  }
  return 0;
}

static inline int linCmtDigitDot(char c) {
  return (c >= '0' && c <= '9') || c == '.';
}

// copy the identifier at q into tok (at most 255 characters); returns its end
static const char *linCmtCopyTok(const char *q, char *tok) {
  int p = 0;
  while (linCmtIdCh(*q)) {
    if (p < 255) tok[p++] = *q;
    q++;
  }
  tok[p] = 0;
  return q;
}

// the first line before which every variable in the arguments of the
// linCmtA(...) call on line T is defined; bad gets the name of an argument that is only
// assigned in the statement that holds line T ("" when there is none)
static int linCmtArgsDefinedAt(int T, const char *line, char *bad) {
  const char *q = linCmtSolveCall(line) + 8;
  int depth = 1, at0 = 0;
  char tok[256];
  bad[0] = 0;
  while (*q && depth > 0) {
    if (*q == '(') depth++;
    if (*q == ')') depth--;
    if (linCmtDigitDot(*q)) {
      // a number: skip it
      while (linCmtIdCh(*q)) q++;
    } else if (!linCmtIdCh(*q)) {
      q++;
    } else {
      q = linCmtCopyTok(q, tok);
      int same = 0, at1 = linCmtArgDefinedAt(tok, T, &same);
      if (same && !bad[0]) strcpy(bad, tok);
      if (at1 > at0) at0 = at1;
    }
  }
  return at0;
}

// one calc_jac line of type TJAC: mark the row it writes
static void cgJacOffMarkRow(const char *line, int n, char *row) {
  const char *jacPre = "__PDStateVar__[__DDT";
  const char *s = strstr(line, jacPre);
  int k;
  if (s != NULL && sscanf(s + strlen(jacPre), "%d", &k) == 1 && k >= 0 && k < n) row[k] = 1;
}

// one TDDT line: track the _ON base that every d/dt() line of a state shares
static void cgJacOffBase(const char *line, int n, int *base) {
  const char *s = strstr(line, "__DDtStateVar__[__DDT");
  int k, k2, b;
  if (s == NULL) return;
  int got = sscanf(s, "__DDtStateVar__[__DDT%d__] = ((double)(_ON[__DDT%d__]))*((double)(_ON[__DDT%d__]))",
                   &k, &k2, &b);
  if (got < 2 || k < 0 || k >= n) return;
  if (got < 3 || b < 0 || b >= n) b = -1;
  // gate on the base only when every d/dt() line of the state is
  base[k] = (base[k] == -2 || base[k] == b) ? b : -1;
}

// calc_jac's tail: zero each df()/dy() row whose d/dt() is gated off, by the
// _ON factors that state's d/dt() lines carry (parseDdt.h): the state itself
// and, for a sensitivity state, the state it is a sensitivity of
static void cgJacOffRows(void) {
  const int n = tb.de.n;
  if (!found_jac || !good_jac || n <= 0) return;
  char *row = (char*)rxMemRalloc(fixed, n, sizeof(char));
  int *base = (int*)rxMemRalloc(fixed, n, sizeof(int));
  memset(row, 0, (size_t)n);
  for (int k = 0; k < n; k++) base[k] = -2;  // -2: no d/dt() line seen
  for (int i = 0; i < sbPm.n; i++) {
    if (sbPm.lType[i] == TJAC) cgJacOffMarkRow(sbPm.line[i], n, row);
    else if (sbPm.lType[i] == TDDT) cgJacOffBase(sbPm.line[i], n, base);
  }
  for (int k = 0; k < n; k++) {
    if (!row[k] || tb.idu[k] == 0) continue;
    sAppend(&sbOut, "  if (!_ON[__DDT%d__]", k);
    if (base[k] >= 0) sAppend(&sbOut, " || !_ON[__DDT%d__]", base[k]);
    sAppend(&sbOut, ") for (int _c = 0; _c < (int)(__NROWPD__); ++_c) "
            "__PDStateVar__[__DDT%d__*(__NROWPD__)+_c] = 0.0;\n", k);
  }
}

// whether function show_ode (dydt or calc_jac) emits line i: neither emits
// f(), alag(), rate(), dur(), x(0) and past() lines; the df()/dy() lines are
// calc_jac's only
static int linCmtDydtLine(int i, int show_ode) {
  switch (sbPm.lType[i]) {
  case TLIN: case TF0: case FBIO: case ALAG: case RATE: case DUR: case PAST:
    return 0;
  case TJAC:
    return show_ode == ode_jac;
  }
  return 1;
}

// index of the first line of dydt up to the linCmtA() statement `T` reading an
// amount (the statement itself reads it before its own refresh)
static int linCmtFirstAmountRead(int T, int show_ode) {
  for (int i = 0; i <= T; i++) {
    if (i < T && !linCmtDydtLine(i, show_ode)) continue;
    // a line dydt's slice drops (codegenSlice.h) is not evaluated there
    if (i < T && _cslKeep != NULL && !_cslKeep[i]) continue;
    if (linCmtReadsAmount(sbPm.line[i])) return i;
  }
  return -1;
}

// a line that dydt (or calc_jac) emits and that calls linCmt(): an assignment,
// a d/dt(), an if/while condition, a branch of if/else or ifelse()
static int linCmtCallLine(int i, int show_ode) {
  if (!(linCmtDydtLine(i, show_ode) || sbPm.lType[i] == TLIN) || linCmtSolveCall(sbPm.line[i]) == NULL) return 0;
  return _cslKeep == NULL || _cslKeep[i];
}

// whether `op` occurs in `line` before `end`
static int linCmtOpBefore(const char *line, const char *op, const char *end) {
  const char *c = strstr(line, op);
  return c != NULL && c < end;
}

// whether the call on line T may be skipped on a row: inside if/else, after a
// ?: (ifelse()) or a short-circuit && / ||
static int linCmtCondCall(int T) {
  const char *a = linCmtSolveCall(sbPm.line[T]);
  return !linCmtTopLevel(T) || linCmtOpBefore(sbPm.line[T], "?", a) ||
    linCmtOpBefore(sbPm.line[T], "&&", a) || linCmtOpBefore(sbPm.line[T], "||", a);
}

static int linCmtFirstCallLine(int show_ode) {
  for (int i = 0; i < sbPm.n; i++) {
    if (linCmtCallLine(i, show_ode)) return i;
  }
  return -1;
}

// the first linCmt() argument assigned in the conditional that calls it; raised
// by linCmtRefuseRaise() once _rxode2_codegen() has closed its file and state
static char _lcRefuse[256] = "";

// records an argument assigned in the statement of any call at or below line T
static void linCmtRefuseArgs(int T, int show_ode) {
  char bad[256];
  for (int i = T; i < sbPm.n && !_lcRefuse[0]; i++) {
    if (!linCmtCallLine(i, show_ode)) continue;
    linCmtArgsDefinedAt(i, sbPm.line[i], bad);
    if (bad[0]) snprintf(_lcRefuse, sizeof(_lcRefuse), "%s", bad);
  }
}

static void linCmtRefuseRaise(void) {
  if (!_lcRefuse[0]) return;
  char bad[256];
  snprintf(bad, sizeof(bad), "%s", _lcRefuse);
  _lcRefuse[0] = 0;
  Rf_errorcall(R_NilValue,
    _("linCmt() is called inside a conditional where its argument '%s' is assigned, so there is no "
      "point where it is defined on every row for the row solve; assign '%s' above the conditional"), bad, bad);
}

// the line whose read needs the solve first (-1: none) for a first call on line T
static int linCmtHoistFirstRead(int T, int mixed, int cond, int show_ode) {
  int fr = mixed ? linCmtFirstAmountRead(T, show_ode) : -1;
  // no ODE reads an amount: the solve is only needed first when the call may be skipped
  if (fr < 0 && cond) fr = T;
  return fr;
}

// arguments assigned below the read on line fr: T when a call that may be
// skipped can still be solved there, else -1 (start-of-interval amounts)
static int linCmtHoistLate(int T, int fr, int at0, int mixed, int cond, int show_ode) {
  // keep the amounts at the start of the interval there, as before (calc_jac
  // repeats dydt's warning)
  if (mixed && show_ode == ode_dydt) Rf_warningcall(R_NilValue,
    _("a linCmt() amount is used in '%s' above the linCmt() line, where linCmt() cannot be evaluated "
      "(its arguments are assigned below it), so it is the "
      "amount at the start of the integration interval; move the linCmt() line up"), sbPm.line[fr]);
  // a call that may be skipped still needs the row solve on every row
  if (!cond || at0 > linCmtTopStart(T)) return -1;
  return T;
}

static int linCmtHoistPlan(int *at, int *firstRead, int show_ode) {
  *at = *firstRead = -1;
  if ((show_ode != ode_dydt && show_ode != ode_jac) || !tb.linCmt) return -1;
  int T = linCmtFirstCallLine(show_ode);
  if (T < 0) return -1;
  int mixed = linCmtMixedModel();
  int cond = linCmtCondCall(T);
  int fr = linCmtHoistFirstRead(T, mixed, cond, show_ode);
  if (fr < 0) return -1;
  char bad[256];
  int at0 = linCmtArgsDefinedAt(T, sbPm.line[T], bad);
  // an unconditional first call already solves every row
  if (cond) linCmtRefuseArgs(T, show_ode);
  if (_lcRefuse[0]) return -1;
  while (at0 < T && !linCmtTopLevel(at0)) at0++;
  if (at0 > linCmtTopStart(fr)) {
    fr = linCmtHoistLate(T, fr, at0, mixed, cond, show_ode);
    if (fr < 0) return -1;
  }
  *at = at0;
  *firstRead = fr;
  return T;
}

// Before the prologue of function show_ode: _cgRead, the model variables it
// names (those of the model lines it emits, the slice it keeps; of its
// epilogue; of the subject-level values it fetches; of its event-sensitivity
// code), and _cgUse, the ones it declares: _cgRead, or every variable (NULL)
// with user C.  Both NULL for device code and a model that was not analyzed.
// The identifiers of the model lines function show_ode emits (or of its
// event-sensitivity code)
static int *cgIdsOf(int show_ode) {
  int *idf = cslZeros(_csl.h.n);
  if (ode_is_es_dcode(show_ode)) {
    cslMarkText(esCodeFor(show_ode), idf);
    return idf;
  }
  cslForFunction(show_ode);
  for (int i = 0; i < _csl.n; ++i) {
    if ((_cslKeep == NULL || _cslKeep[i]) && cslEmitted(show_ode, i)) cslMarkLine(i, idf);
  }
  return idf;
}

// linCmtRefreshAmounts() assigns every linCmt amount (and sensitivity) after
// the row solve
static void cgUseLinCmtAmounts(int *use) {
  if (!linCmtMixedModel()) return;
  for (int i = 0; i < tb.de.n; ++i) {
    if (linCmtSlot(i) >= 0) use[tb.di[i]] = 1;
  }
}

static void cgUseBegin(int show_ode) {
  _cgUse = _cgRead = NULL;
  _cgDirect = 1;
  if (_rxgDev || !_csl.ok || show_ode == ode_printaux) return;
  int *idf = cgIdsOf(show_ode);
  int pp = cslIdStr(&_csl.h, "_PP");
  _cgDirect = cslIdsSync(idf) || (pp >= 0 && idf[pp]);
  int *use = cslUseOfIds(idf);
  for (int i = 0; i < NV; ++i) {
    if (cslEpilogueVar(show_ode, i)) use[i] = 1;
  }
  if (show_ode == ode_ini) {
    for (int i = 0; i < tb.de.n; ++i) use[tb.di[i]] = 1;
  }
  if (show_ode == ode_dydt || show_ode == ode_jac) cgUseLinCmtAmounts(use);
  scCgUseOuts(show_ode, use);
  _cgRead = use;
  if (!_cgKeepAll) _cgUse = use;
}

// A sensitivity state without an initial condition of its own, of a state that
// inis() assigns (tb.if0: it has a TF0 line, unlike a numeric x(0)): its
// initial condition is zero and has to be set wherever inis() sets the parent (a
// steady-state search starts from a state that is not zeroed)
static int isTangentOfInitState(int i) {
  if ((tb.dprop[i] & prop0) != 0) return 0;
  int j = sensBaseDe(tb.de.line[i]);
  return j >= 0 && tb.if0[j];
}

// Write state i back from its local at the end of inis()
static void inisWriteState(int i) {
  if (isTangentOfInitState(i)) {
    sAppend(&sbOut, "  __zzStateVar__[__DDT%d__]=0.0;\n", i);
    return;
  }
  cgIniState(i);
  doDot(&sbOut, tb.ss.line[tb.di[i]]);
  sAppendN(&sbOut,  ");\n", 3);
}

// The states of a matExp() model: its compartments less a cmt() of an assigned
// variable (see mexpMarkStates()).  This is op->neq, the size the solver gives
// the rate matrix and forcing vector.
static inline int mexpNState(void) {
  int n = 0;
  for (int i = 0; i < tb.de.n; i++) n += tb.idu[i] == 1;
  return n;
}

// ME() and IndF() tail: zero the row of a switched-off compartment, and of its
// sensitivity compartments, as the _ON factors of d/dt() do (parseDdt.h).
// ME() is column-major (nCol = states); IndF() is a vector (nCol = 0).  ME()
// also zeroes the compartment's column: it is propagated with the raw state,
// while d/dt() reads an off compartment as 0.
static void cgMexpOffRows(int nCol) {
  for (int i = 0; i < tb.de.n; i++) {
    if (tb.idu[i] != 1) continue;
    int base = sensBaseDe(tb.de.line[i]);
    sAppend(&sbOut, "  if (!_ON[__DDT%d__]", i);
    if (base >= 0) sAppend(&sbOut, " || !_ON[__DDT%d__]", base);
    if (nCol) {
      sAppend(&sbOut, ") for (int _c = 0; _c < %d; _c++) _mat[_c * %d + __DDT%d__] = 0.0;\n", nCol, nCol, i);
      sAppend(&sbOut, "  if (!_ON[__DDT%d__]) for (int _r = 0; _r < %d; _r++) _mat[__DDT%d__ * %d + _r] = 0.0;\n",
              i, nCol, i, nCol);
    } else {
      sAppend(&sbOut, ") _matf[__DDT%d__] = 0.0;\n", i);
    }
  }
}

// The #define of a model function's unique name.  Calls of the model's linCmtB go through
// _rxLcBsw (second-order reads without a call): its unique name is also a function-like macro,
// while the pointer is still declared and assigned under the name alone (a macro that takes
// arguments is not expanded without a '(').
static void cgDefineFun(const char *extra, const char *pMd5, const char *fnNm) {
  const char *rnd = genRandomChar();
  sAppend(&sbOut, "#define %s _rx%s%s%ld_%s_%s\n", fnNm, extra, pMd5, __timeId, fnNm, rnd);
  if (!strcmp(fnNm, "linCmtB")) {
    sAppend(&sbOut, "#define _rx%s%s%ld_%s_%s(...) _rxLcBsw(_rxLcInlineP, _rx%s%s%ld_%s_%s, __VA_ARGS__)\n",
            extra, pMd5, __timeId, fnNm, rnd, extra, pMd5, __timeId, fnNm, rnd);
  }
  __timeId++;
}

// Cut the long function codegen(show_ode) has just written into smaller ones
static void ckApplyFn(int show_ode) {
  if (show_ode == ode_dydt) ckApply("dydt", 1);
  if (show_ode == ode_jac) ckApply("jac", 0);
  if (show_ode == ode_lhs) ckApply("lhs", 1);
}

// " = <state i>;" from __zzStateVar__.  infusionInto(): a target reads what its input
// ports hold too (only a hypothetical state, such as an event sensitivity's post-dose
// one, has a port non-zero)
static void cgStateLoad(int i) {
  int nPort = 0;
  for (int k = 0; k < tb.infIntoAllN; k++) nPort += tb.infIntoAll[2 * k + 1] == i;
  if (nPort == 0) {
    sAppend(&sbOut, " = __zzStateVar__[__DDT%d__]*((double)(_ON[__DDT%d__]));\n", i, i);
    return;
  }
  sAppend(&sbOut, " = (__zzStateVar__[__DDT%d__]", i);
  for (int k = 0; k < tb.infIntoAllN; k++) {
    if (tb.infIntoAll[2 * k + 1] == i) sAppend(&sbOut, " + __zzStateVar__[__DDT%d__]", tb.infIntoAll[2 * k]);
  }
  sAppend(&sbOut, ")*((double)(_ON[__DDT%d__]));\n", i);
}

// the dydt tail of infusionInto(): the source's derivative (its infusion rate) goes to the
// target, and the source stays put
static void cgInfusionIntoDydt(void) {
  for (int k = 0; k < tb.infIntoAllN; k++) {
    int s = tb.infIntoAll[2 * k], d = tb.infIntoAll[2 * k + 1];
    sAppend(&sbOut, "  __DDtStateVar__[__DDT%d__] += ((double)(_ON[__DDT%d__]))*__DDtStateVar__[__DDT%d__];\n", d, d, s);
    sAppend(&sbOut, "  __DDtStateVar__[__DDT%d__] = 0.0;\n", s);
  }
}

void codegen(int show_ode, const char *prefix, const char *libname, const char *pMd5, const char *libname2) {
  _pkLine = NULL;
  _scFetched = 0;
  cgUserC();
  _cslKeepFor = -1;
  _rxode2parse_assignTranslation(getRxode2ParseDf());
  _rxode2parse_packages = getRxode2ParseGetPointerAssignment();
  if (show_ode == ode_printaux) {
    print_aux_info(prefix, libname, libname2);
  } else {
    int i, j;
    char *buf;
    _ckFnAt = _ckBodyAt = _ckEnd = -1;
    if (rxgDevOpen(show_ode)) {
      // device code: rxg_pre()/rxg_dydt()/rxg_jac() have no host header
    } else if (show_ode == ode_dydt){
      const char *extra = "";
      if (strncmp("rx_", libname, 3) != 0) extra = libname;
      writeHeader(pMd5, extra);
      for (int i = Rf_length(_rxode2parse_functionName); i--;) {
        cgDefineFun(extra, pMd5, R_CHAR(STRING_ELT(_rxode2parse_functionName, i)));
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

      _ckFnAt = sbOut.o;
      sAppend(&sbOut, "\n// prj-specific differential eqns\n"
              "#if defined(__GNUC__) || defined(__clang__)\n"
              "__attribute__((hot))\n"
              "#endif\nvoid ");
      sAppend(&sbOut, "%sdydt(int *_neq, double __t, double * __restrict__ __zzStateVar__, double * __restrict__ __DDtStateVar__)\n{\n  int _itwhile = 0;\n  (void)_itwhile;\n  int _cSub = _neq[1];\n  double t = __t + _solveData->subjects[_neq[1]].curShift;\n  (void)t;\n  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n  _ind->_rxFlag=1;\n  int _wasAtEventTime = _ind->_atEventTime; _ind->_atEventTime = 0;\n  (void)_wasAtEventTime;\n", prefix);
    } else if (show_ode == ode_jac){
      _ckFnAt = sbOut.o;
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
              "  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n  _rxSetThreadInd(_cSub);\n%s  _ind->_rxFlag=5;\n  (void)%s;\n",
              _esDesc, prefix, _esFun,  _esBuf,
              // read at the dose record when rxEsLag()/rxEsRec() ask (_rxFlag 15) or at the
              // start/stop of a modeled infusion (whI EVIDF_MODEL_DUR_OFF 6 .. EVIDF_MODEL_RATE_ON 9)
              ode_is_es_f(show_ode) ?
              "  int _esAtRec = (_ind->_rxFlag == 15 || (_ind->whI >= 6 && _ind->whI <= 9) ||\n"
              "    (_solveData->doseAtRecord && _ind->idx >= 0 && (_ind->whI == 1 || _ind->whI == 2)));\n"
              "  (void)_esAtRec;\n"
              // the data record f() was read at: given (esFRec), or a modeled infusion's start
              // record (its stop record follows it, updateDur()/updateRate())
              "  int _esFRaw = -1;\n"
              "  if (_ind->_rxFlag != 15) {\n"
              "    if (_ind->esFRec > 0) _esFRaw = _ind->esFRec - 1;\n"
              "    else if (_ind->idx >= 0 && _ind->idx < _ind->n_all_times &&\n"
              "             _ind->whI >= 6 && _ind->whI <= 9)\n"
              "      _esFRaw = _ind->ix[_ind->idx] - ((_ind->whI == 6 || _ind->whI == 7) ? 1 : 0);\n"
              "  }\n"
              "  (void)_esFRaw;\n" : "",
              _esBuf);
    } else {
      _ckFnAt = sbOut.o;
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
      cgUseBegin(show_ode);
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
      writePkTime(show_ode);
      prnt_vars(print_populateParameters, 1, "", "\n",show_ode);                   /* pass system pars */
      if (show_ode != ode_past){
        // past() history is a function of t and parameters only (no states); its
        // __zzStateVar__ is NULL, so state-var population is skipped for ode_past.
        for (i=0; i<tb.de.n; i++) {                   /* name state vars */
          buf = tb.ss.line[tb.di[i]];
          if (tb.idu[i] == 0 || (_cgUse != NULL && !_cgUse[tb.di[i]])) {
          } else {
            // Rate/Dur/F/Lag functions: populate state vars from __zzStateVar__
            sAppendN(&sbOut, "  ", 2);
            doDot(&sbOut, buf);
            cgStateLoad(i);
          }
        }
        sAppendN(&sbOut, "\n", 1);
      }
      _cgUse = _cgRead = NULL;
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
      _ckBodyAt = sbOut.o;
      int _hoistAt = -1, _hoistFr = -1, _hoistT = -1;
      _hoistT = linCmtHoistPlan(&_hoistAt, &_hoistFr, show_ode);
      _scGroupBreak = (_hoistT >= 0) ? _hoistAt : -1;
      for (i = 0; i < sbPm.n; i++){
        // values computed once per subject (codegenSubjConst.h)
        if (_hoistT >= 0 && i == _hoistAt) {
          // linCmt() amounts at t, before the first statement that reads one,
          // between the subject-level unit that ends and the one that starts
          scCgLineClose(i, show_ode);
          linCmtEmitA(sbPm.line[_hoistT], 1);
          scCgLineOpen(i, show_ode);
        } else {
          scCgLine(i, show_ode);
        }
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
            if (!linCmtEmitLine(show_ode, i))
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
          // a constant assignment, unless it is a parameter's default value
          if (cslEmittedIni(show_ode, i)) {
            appendModelLine(i, show_ode == ode_dydt ? sbPm.line[i] : sbPmDt.line[i]);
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
            // a d/dt() calling linCmt(): the amounts at t after it, as for TLIN
            if (!linCmtEmitLine(show_ode, i))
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
      _scGroupBreak = -1;
      rxgPreLine(sbPm.n, show_ode); // closes a unit left open
      _ckEnd = sbOut.o;
      _cslKeep = NULL;
      // End statements
      switch (show_ode){
      case ode_dur:
        // RATE
        // (a compartment this model lacks, from an event table translated for a larger model: no modifier)
        sAppend(&sbOut, "\n  return (_cmt >= 0 && _cmt < (int)(sizeof(_dur)/sizeof(_dur[0]))) ?"
                " _dur[_cmt] : 0.0;\n");
        break;
      case ode_rate:
        // DUR
        sAppend(&sbOut, "\n  return (_cmt >= 0 && _cmt < (int)(sizeof(_rate)/sizeof(_rate[0]))) ?"
                " _rate[_cmt] : 0.0;\n");
        break;
      case ode_lag:
        // Alag
        sAppend(&sbOut, "\n  if (_cmt < 0 || _cmt >= (int)(sizeof(_alag)/sizeof(_alag[0]))) return __t;\n"
                "  return _tDose + _alag[_cmt] - _solveData->subjects[_cSub].curShift;\n");
        break;
      case ode_fbio:
        sAppend(&sbOut, "\n  return (_cmt >= 0 && _cmt < (int)(sizeof(_f)/sizeof(_f[0]))) ? _f[_cmt]*_amt : _amt;\n");
        break;
      case ode_past:
        // when foundPast the header opened the body + declared _past[]; close
        // with the selected compartment's history value.  When !foundPast the
        // header already emitted a complete self-contained function.
        if (foundPast) sAppendN(&sbOut, "\n  return _past[_cmt];\n", 22);
        break;
      default:
        // event-sensitivity assignment lines (may be empty)
        if (ode_is_es_dcode(show_ode)) {
          const char *es = esCodeFor(show_ode);
          if (es != NULL && es[0] != '\0') {
            sAppend(&sbOut, "\n%s\n", es);
          }
        }
        break;
      }
    }
    if (rxgDevClose(show_ode)) {
      // device code: rxg_pre()/rxg_dydt()/rxg_jac() are closed
    } else if (show_ode == ode_dydt){
      cgInfusionIntoDydt();
      sAppendN(&sbOut,  "  if (*_rxDydtForceNp != 0) "
               "_rxDydtForceCb(_neq, __t, __zzStateVar__, __DDtStateVar__);\n", 88);
      sAppendN(&sbOut,  "  (&_solveData->subjects[_cSub])->dadt_counter[0]++;\n}\n\n", 56);
    } else if (show_ode == ode_jac){
      //sAppendN(&sbOut, "  free(__ld_DDtStateVar__);\n");
      cgJacOffRows();
      sAppendN(&sbOut,  "  (&_solveData->subjects[_cSub])->jac_counter[0]++;\n", 52);
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_ini){
      if (foundF0){
        for (i = 0; i < tb.de.n; i++) {
          // A cmt()-only compartment (idu == 0) has no state slot; writing it
          // overruns into the previous subject's states (same test as the read).
          if (tb.idu[i] == 0) continue;
          inisWriteState(i);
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
      _ckEnd = sbOut.o;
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
      int nState = mexpNState();
      sAppend(&sbOut, "\n  for (int _i = 0; _i < %d; _i++) _mat[_i] = 0.0;\n", nState * nState);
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
            sAppend(&sbOut, "  _mat[__DDT%d__ * %d + __DDT%d__] += ", idx1, nState, idx2);
            doDot(&sbOut, tb.ss.line[j]);
            sAppendN(&sbOut, ";\n", 2);

            if (res != 2) {
              sAppend(&sbOut, "  _mat[__DDT%d__ * %d + __DDT%d__] -= ", idx1, nState, idx1);
              doDot(&sbOut, tb.ss.line[j]);
              sAppendN(&sbOut, ";\n", 2);
            }
          }
        }
      }
      cgMexpOffRows(nState);
      sAppendN(&sbOut,  "}\n", 2);
    } else if (show_ode == ode_indLinVec && tb.isMexp) {
      sAppend(&sbOut, "\n  for (int _i = 0; _i < %d; _i++) _matf[_i] = _IR[_i];\n", mexpNState());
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
      cgMexpOffRows(0);
      sAppendN(&sbOut,  "}\n", 2);
    } else {
      sAppendN(&sbOut,  "}\n", 2);
    }
    ckApplyFn(show_ode);
  }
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
  sAppend(&sbOut, "#define RXG_HAS_JAC %d\n", (rxJacGiven() && !rxJacPlainGiven()) ? 1 : 0);
  sAppend(&sbOut, "#define RXG_HAS_DELAY %d\n", tb.hasDelay ? 1 : 0);
  sAppend(&sbOut, "#define RXG_NPRE %d\n#define RXG_NPREU %d\n%s", nPre, nPreU, keyHdr.s);
  sFree(&keyHdr);
  sAppend(&sbOut, "#define RXG_TIME %d\n", pkTimeDdt(1));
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
  _lcRefuse[0] = 0;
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
  linCmtRefuseRaise();
  return R_NilValue;
}
