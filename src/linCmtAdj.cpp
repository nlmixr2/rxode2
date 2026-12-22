// The hook of the linCmt() costate sweep: see inst/include/rxode2LinCmtAdj.h.
#define STRICT_R_HEADERS
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"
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

// what the solve did with the dosing record at sorted position at (rxode2LinCmtAdj.h)
int rxode2LinCmtDoseRec(rx_solving_options_ind *ind, int at, double *f) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  const int raw = ind->ix[at], idx = ind->idx, keep = ind->wh0;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  // f() as handle_evid() reads it: at the record's time and position in the solve
  const double t = raw < 0 ? getAllTimes(ind, raw) : ind->timeThread[raw];
  ind->idx = at;
  *f = getAmtNoFlag(ind, ind->id, cmt, 1.0, t, getSolve(at));
  ind->idx = idx;
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return -1;
  ind->wh0 = wh0;
  const int on = getInfusionStartDose(raw, rx, op, ind);
  ind->wh0 = keep;
  return on < 0 ? -1 : ind->idose[on];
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
