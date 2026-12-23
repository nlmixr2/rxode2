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
#include "../inst/include/rxTls.h"
#include <utility>
#include <vector>

// written by the main thread before a solve, only read by the solver threads
typedef void (*tapeFn_t)(struct rx_solving_options_ind_s *, int);
static tapeFn_t lcTape = NULL;
static rxLcAdjCb_t adjFn = NULL;
static void *adjCtx = NULL;
// the f() of each bolus, replace and multiply record of the subject this thread solves, with its record number
typedef std::vector<std::pair<int, double> > rxLcRecF;
RX_TLS_OBJ(static, rxLcRecF, recF);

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
  const int raw = ind->ix[at], keep = ind->wh0;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  // a model without dose parameters has no f(); a record that was not kept is NA, never 1
  *f = op->linCmtOriginMask == 0 ? 1.0 : NA_REAL;
  for (size_t k = recF.size(); k-- > 0;) if (recF[k].first == raw) { *f = recF[k].second; break; }
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return -1;
  ind->wh0 = wh0;
  const int on = getInfusionStartDose(raw, rx, op, ind);
  ind->wh0 = keep;
  return on < 0 ? -1 : ind->idose[on];
}

int rxLcAdjActive(void) { return adjFn != NULL; }

void rxLcAdjBegin(struct rx_solving_options_ind_s *ind) {
  if (adjFn == NULL) return;
  recF.clear();
  lcTape(ind, 1);
}

// right after the record at ind->idx was applied: the dose history that f() may read is still the record's
void rxLcAdjRecord(rx_solving_options_ind *ind, double t, double *yp) {
  if (adjFn == NULL || (ind->op ? ind->op : &op_global)->linCmtOriginMask == 0) return;
  int wh, cmt, wh100, whI, wh0;
  const int raw = ind->ix[ind->idx], evid = getEvid(ind, raw);
  if (evid < 100) return;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != EVIDF_NORMAL && whI != EVIDF_REPLACE && whI != EVIDF_MULT) return;
  recF.push_back(std::make_pair(raw, getAmtNoFlag(ind, ind->id, cmt, 1.0, t, yp)));
}

void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id) {
  if (adjFn == NULL) return;
  adjFn(ind, id, adjCtx);
  lcTape(ind, 0);
}
}
