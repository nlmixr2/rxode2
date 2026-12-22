// The hook of the linCmt() costate sweep: see inst/include/rxode2LinCmtAdj.h.
#define STRICT_R_HEADERS
#define R_NO_REMAP
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include "linCmtAdj.h"

// written by the main thread before a solve, only read by the solver threads
typedef void (*tapeFn_t)(struct rx_solving_options_ind_s *, int);
static tapeFn_t lcTape = NULL;
static rxLcAdjCb_t adjFn = NULL;
static void *adjCtx = NULL;

extern "C" {
void rxode2LinCmtAdjArm(rxLcAdjCb_t fn, void *ctx) {
  adjFn = NULL;  // stays off when the entry is missing (R_GetCCallable() raises the error)
  // resolved at every arming: a reloaded rxode2lincmt has its entry elsewhere
  if (fn != NULL) lcTape = (tapeFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTape");
  adjCtx = ctx;
  adjFn = fn;
}

int rxLcAdjActive(void) { return adjFn != NULL; }

void rxLcAdjBegin(struct rx_solving_options_ind_s *ind) {
  if (adjFn != NULL) lcTape(ind, 1);
}

void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id) {
  if (adjFn == NULL) return;
  adjFn(ind, id, adjCtx);
  lcTape(ind, 0);
}
}
