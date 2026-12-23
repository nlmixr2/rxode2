// What rxode2lincmt asks about a dosing record; it finds both functions by their names in the pointer table.
#define STRICT_R_HEADERS
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"

extern "C" {
// What the solve did with the dosing record at sorted position at: *f is the f() it applied (at the record's time in
// the solve, with its covariates), the return value the record of the data that started the infusion this one stops, -1
// when it stops none.  Call it on the thread that solves the subject.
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

// the dose interval of the record of the data raw
double rxode2IndIi(rx_solving_options_ind *ind, int raw) {
  return getIi(ind, raw);
}
}
