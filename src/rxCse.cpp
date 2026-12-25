/*
 * rxCse.cpp -- the rxCse .Call.
 *
 * R strings in, one optimized model text out (or NA_character_ to decline).
 * The work is in rxCseRun.h; this file only reads the argument and hands the
 * result back to R.  Why the pipeline exists at all, and why declining is all
 * or nothing, is in rxCseRun.h.
 */
#include "rxCseRun.h"
#include "rxProtect.h"
#include "../inst/include/rxMemAlloc.h"

/* Hand the finished text to R under R_UnwindProtect: Rf_mkChar() allocates and
   can longjmp, and `outText` is malloc'd, so the cleanup is what frees it on
   the error path.  Same pattern as src/seBatch.h. */
typedef struct csFinish { char *text; } csFinish;

static SEXP csFinishFun(void *data) {
  csFinish *f = (csFinish*) data;
  return Rf_ScalarString(Rf_mkChar(f->text));
}

static void csFinishClean(void *data, Rboolean jump) {
  csFinish *f = (csFinish*) data;
  (void) jump;
  free(f->text);
  f->text = NULL;
}

/* the model's statements as C strings.  CHAR() before any thread starts, with
   R_alloc so an error cannot leak them (the rule from src/seBatch.h:88-104);
   NULL when any element is NA, which declines the whole call. */
static const char **csReadLines(SEXP linesVec, R_xlen_t n) {
  const char **in = (const char**) rxMemRalloc(fixed, (size_t) n, sizeof(char*));
  R_xlen_t i;
  for (i = 0; i < n; i++) {
    SEXP el = STRING_ELT(linesVec, i);
    if (el == NA_STRING) return NULL;
    in[i] = CHAR(el);
  }
  return in;
}

/* the thread count rxCse would use for `n` statements, for the tests */
extern "C" SEXP _rxode2_rxCsePickThreads(SEXP n) {
  return Rf_ScalarInteger(csPickThreads((R_xlen_t) Rf_asInteger(n)));
}

/* the impure call names as NULL-terminated `name(` C strings (R_alloc'd);
   NULL when there are none */
static const char *const *csReadImpure(SEXP impure) {
  R_xlen_t n, i, k = 0;
  const char **ret;
  if (TYPEOF(impure) != STRSXP) return NULL;
  n = Rf_xlength(impure);
  if (n == 0) return NULL;
  ret = (const char**) rxMemRalloc(fixed, (size_t) n + 1, sizeof(char*));
  for (i = 0; i < n; i++) {
    SEXP el = STRING_ELT(impure, i);
    if (el == NA_STRING) continue;
    {
      const char *nm = CHAR(el);
      size_t len = strlen(nm);
      char *buf = rxMemRalloc(fixed, len + 2, sizeof(char));
      memcpy(buf, nm, len);
      buf[len] = '(';
      buf[len + 1] = '\0';
      ret[k++] = buf;
    }
  }
  ret[k] = NULL;
  return ret;
}

/* NA: the model is left to R; tagged "none" when it declined only because no
   subexpression is worth a temporary */
static SEXP csDeclined(int none) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_ScalarString(NA_STRING));
  if (none) Rf_setAttrib(ret, Rf_install("none"), Rf_ScalarLogical(1));
  return ret;
}

/* outText is the last hand-managed allocation; R_UnwindProtect is what frees
   it if Rf_mkChar longjmps */
static SEXP csFinishText(char *outText) {
  csFinish fin; fin.text = outText;
  rxProtect rx_protect;
  SEXP cont = rx_protect.protect(R_MakeUnwindCont());
  SEXP ret = R_UnwindProtect(csFinishFun, &fin, csFinishClean, &fin, cont);
  /* csFinishClean() NULLs the pointer, so this frees it if the cleanup did
     not already run and is a no-op if it did.  Correct either way: whether
     R_UnwindProtect runs the cleanup on a NORMAL return is not something to
     take on faith. */
  free(fin.text);
  fin.text = NULL;
  return ret;
}

extern "C" SEXP _rxode2_rxCse(SEXP linesVec, SEXP impure, SEXP expensiveS) {
  R_xlen_t n;
  const char **in;
  csRun r;
  char *outText;
  int none;

  if (TYPEOF(linesVec) != STRSXP) Rf_error("%s", "'linesVec' must be character");
  n = Rf_xlength(linesVec);
  if (n == 0) return Rf_ScalarString(NA_STRING);
  in = csReadLines(linesVec, n);
  if (in == NULL) return Rf_ScalarString(NA_STRING);

  csRunInit(&r, n, in, csPickThreads(n));
  r.impure = csReadImpure(impure);
  r.expensive = Rf_asLogical(expensiveS) == 1;
  outText = csRunAll(&r);
  none = outText == NULL && r.cand != NULL && r.ncand == 0;
  csRunFree(&r);
  return outText == NULL ? csDeclined(none) : csFinishText(outText);
}
