#include "strncmpi.h"

static inline int assertForbiddenVariables(const char *s) {
  if (!strcmp("printf", s)){
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'printf' cannot be a variable in an rxode2 model"));
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("ID", s) || !strcmp("id", s) ||
      !strcmp("Id", s) || !strcmp("iD", s)) {
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'id' can only be used in the following ways 'id==\"id-value\"' or 'id !=\"id-value\"'"));
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("Rprintf", s)){
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'Rprintf' cannot be a variable in an rxode2 model"));
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("print", s)){
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'print' cannot be a variable in an rxode2 model"));
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("ifelse", s)){
    updateSyntaxCol();
    _rxode2parse_unprotect();
    err_trans("'ifelse' cannot be a state in an rxode2 model");
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("if", s)){
    updateSyntaxCol();
    _rxode2parse_unprotect();
    err_trans("'if' cannot be a variable/state in an rxode2 model");
    tb.ix=-2;
    return 0;
  }
  if (!rxstrcmpi("evid", s)){ // This is mangled by rxode2 so don't use it.
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'evid' cannot be a variable in an rxode2 model"));
    tb.ix=-2;
    return 0;
  }
  if (!rxstrcmpi("ii", s)){ // This is internally driven and not in the
  			 // covariate table so don't use it.
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'ii' cannot be a variable in an rxode2 model"));
    tb.ix=-2;
    return 0;
  }
  return 1;
}
// exact-match reserved variables: internal pointers, M_ constants, rxFlag,
// rxSsAdvance and newind/t
static const char *const reservedVariableNames[] = {
  "rx__PTR__", "rx__isObs__", "tlast",
  "M_E", "M_LOG2E", "M_LOG10E", "M_LN2", "M_LN10", "M_PI", "M_PI_2",
  "M_PI_4", "M_1_PI", "M_2_PI", "M_2_SQRTPI", "M_SQRT2", "M_SQRT1_2",
  "M_SQRT_3", "M_SQRT_32", "M_LOG10_2", "M_2PI", "M_SQRT_PI",
  "M_1_SQRT_2PI", "M_SQRT_2dPI", "M_LN_SQRT_PI", "M_LN_SQRT_2PI",
  "M_LN_SQRT_PId2",
  "rxFlag", "rxSsAdvance",
  "newind", "NEWIND", "t"
};
static inline int isReservedVariableName(const char *s) {
  int n = (int)(sizeof(reservedVariableNames)/sizeof(reservedVariableNames[0]));
  for (int i = 0; i < n; i++) {
    if (!strcmp(reservedVariableNames[i], s)) return 1;
  }
  return 0;
}
static inline int isReservedVariable(const char *s) {
  return !rxstrcmpi("amt", s) ||
    !rxstrcmpi("time", s) ||
    !rxstrcmpi("mixnum", s) ||
    !rxstrcmpi("mixest", s) ||
    !rxstrcmpi("mixunif", s) ||
    mixSelNum(s, NULL) != 0 ||
    isReservedVariableName(s);
}


// Names that can never be a user variable: the reserved variables above, the
// constants skipped by skipReservedVariables(), and the names new_or_ith()
// drops or rewrites before it reaches either.  Exposed to R through
// `.rxIsReservedName()` so model piping does not promote them.
static inline int isReservedName(const char *s) {
  return isReservedVariable(s) ||
    !strcmp("pi", s) ||
    !strcmp("NA", s) ||
    !strcmp("NaN", s) ||
    !strcmp("Inf", s) ||
    !strcmp("lhs", s) ||
    !strcmp("rxlin___", s) ||
    // any spelling of CMT but the exact one is rewritten to CMT
    (strcmp("CMT", s) && !rxstrcmpi("CMT", s));
}

static inline int isKa(const char *s) {
  if (tb.hasKa) return 1;
  if (!strcmp("ka", s) || !strcmp("Ka", s) || !strcmp("KA", s) || !strcmp("kA", s)) {
    tb.hasKa=1;
    return 1;
  }
  return 0;
}

static inline int skipReservedVariables(const char *s) {
  if (isReservedVariable(s)) {
    tb.ix=-2;
    return 0;
  }
  if (!strcmp("pi", s)) tb.isPi=1;
  if (!strcmp("NA", s) || !strcmp("NaN", s) || !strcmp("Inf", s)) return 0;
  isKa(s); // To update tb.hasKa
  return 1;
}

// String -> index of tb.ss (first occurrence), so a lookup does not scan every
// symbol.  Filled lazily from tb.ss; symHashReset() when tb.ss is reset.
static int *_symHash = NULL;
static int _symHashCap = 0, _symHashN = 0;

static inline void symHashReset(void) {
  if (_symHash != NULL) R_Free(_symHash);
  _symHash = NULL;
  _symHashCap = 0;
  _symHashN = 0;
}

static inline unsigned int symHashStr(const char *s) {
  unsigned int h = 2166136261u;
  for (; *s; s++) h = (h ^ (unsigned char)(*s)) * 16777619u;
  return h;
}

static inline void symHashPut(int i) {
  unsigned int m = (unsigned int)_symHashCap - 1u;
  unsigned int k = symHashStr(tb.ss.line[i]) & m;
  while (_symHash[k] >= 0) {
    if (!strcmp(tb.ss.line[_symHash[k]], tb.ss.line[i])) return;
    k = (k + 1u) & m;
  }
  _symHash[k] = i;
}

static inline void symHashSync(void) {
  if (NV < _symHashN) symHashReset();
  if (2 * NV >= _symHashCap) {
    int cap = 1024;
    while (cap <= 2 * NV) cap *= 2;
    if (_symHash != NULL) R_Free(_symHash);
    _symHash = rxMemTag(fixed, R_Calloc(cap, int));
    for (int k = 0; k < cap; k++) _symHash[k] = -1;
    _symHashCap = cap;
    _symHashN = 0;
  }
  for (; _symHashN < NV; _symHashN++) symHashPut(_symHashN);
}

// index of s in tb.ss, or -1
static inline int symHashFind(const char *s) {
  symHashSync();
  unsigned int m = (unsigned int)_symHashCap - 1u;
  unsigned int k = symHashStr(s) & m;
  while (_symHash[k] >= 0) {
    if (!strcmp(tb.ss.line[_symHash[k]], s)) return _symHash[k];
    k = (k + 1u) & m;
  }
  return -1;
}

/* new symbol? if no, find it's ith */
static inline int new_or_ith(const char *s) {
  int i;
  tb.ix=-2;
  if (tb.fn) {tb.ix=-2; return 0;}
  if (!strcmp("lhs", s)){tb.ix=-1; return 0;}
  if (strcmp("CMT", s) && !rxstrcmpi("CMT", s)) {
    return new_or_ith("CMT");
  }
  if (assertForbiddenVariables(s) == 0) return 0;
  if (skipReservedVariables(s) == 0) return 0;
  // Ignore THETA[] and ETA
  if (strstr("[", s) != NULL) {tb.ix=-2;return 0;}
  if (!strcmp("rxlin___", s)) return 0;

  i = symHashFind(s);
  if (i >= 0) {
    tb.ix = i;
    // if currently defining an interpolation and
    // this variable has not been assigned an interpolation
    // then assign it.
    if (tb.interpC != 0) {
      if (tb.interp[tb.ix] == 0) {
        tb.interp[tb.ix] = tb.interpC;
      } else {
        // It this variable has already been assigned an
        // interpolation error
        sPrint(&_gbuf,"'%s' cannot have more than one interpolation method", s);
        updateSyntaxCol();
        trans_syntax_error_report_fn(_gbuf.s);
      }
    }
    return 0;
  }
  if (NV+1 > tb.allocNV){
    int oldNV = tb.allocNV;
    tb.allocNV += MXSYM;
    tb.lh = R_Realloc(tb.lh, tb.allocNV, int);
    tb.lho = R_Realloc(tb.lho, tb.allocNV, int);
    tb.interp = R_Realloc(tb.interp, tb.allocNV, int);
    tb.lag = R_Realloc(tb.lag, tb.allocNV, int);
    tb.lagMax = rxMemTag(fixed, R_Realloc(tb.lagMax, tb.allocNV, int));
    tb.lagFwd = rxMemTag(fixed, R_Realloc(tb.lagFwd, tb.allocNV, int));
    tb.lagHist = rxMemTag(fixed, R_Realloc(tb.lagHist, tb.allocNV, int));
    tb.alag = R_Realloc(tb.alag, tb.allocNV, int);
    tb.ini = R_Realloc(tb.ini, tb.allocNV, int);
    tb.mtime = R_Realloc(tb.mtime, tb.allocNV, int);
    tb.iniv = R_Realloc(tb.iniv, tb.allocNV, double);
    tb.ini0 = R_Realloc(tb.ini0, tb.allocNV, int);
    // R_Realloc does not zero; the first block is R_Calloc'd and read as 0
    memset(tb.lh + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.lho + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.interp + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.lag + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.lagMax + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.lagFwd + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.lagHist + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.alag + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.ini + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.mtime + oldNV, 0, MXSYM*sizeof(int));
    memset(tb.iniv + oldNV, 0, MXSYM*sizeof(double));
    memset(tb.ini0 + oldNV, 0, MXSYM*sizeof(int));
  }
  return 1;
}

// Can `name` be a compartment?  A reserved name, or one that new_or_ith()
// rejects without a symbol slot (id, evid, ...), would make add_de() write
// outside the symbol tables, so it is refused.
static inline int cmtNameOk(const char *name) {
  int reserved = isReservedName(name);
  if (!reserved && (new_or_ith(name) || tb.ix >= 0)) return 1;
  updateSyntaxCol();
  sPrint(&_gbuf, "'%s' is a reserved variable and cannot be a compartment", name);
  trans_syntax_error_report_fn0(_gbuf.s);
  return 0;
}
