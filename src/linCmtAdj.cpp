// The hook of the linCmt() costate sweep: see inst/include/rxode2LinCmtAdj.h.
#define STRICT_R_HEADERS
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"
#include <R_ext/Rdynload.h>
#include "rxomp.h"
#include "linCmtAdj.h"
#include "timsort.h"
#define SORT gfx::timsort
#include "par_solve.h"  // isIgnoredDoseRecord()
#include "../inst/include/rxTls.h"
#include <vector>

// written by the main thread before a solve, only read by the solver threads
typedef void (*tapeFn_t)(struct rx_solving_options_ind_s *, int);
static tapeFn_t lcTape = NULL;
static rxLcAdjCb_t adjFn = NULL;
static void *adjCtx = NULL;
// one thread's own hook (rxode2LinCmtAdjArmThread()), before the one of all threads
static thread_local rxLcAdjCb_t myFn = NULL;
static thread_local void *myCtx = NULL;
static inline bool armed() { return myFn != NULL || adjFn != NULL; }
// the dosing records of the subject this thread solves, in the order of the solve: the record, whether the solve skipped
// it, and the f() it applied (NA for the stop of an infusion)
struct rxLcRec { int raw; bool skip; double f; };
typedef std::vector<rxLcRec> rxLcRecs;
RX_TLS_OBJ(static, rxLcRecs, recs);

// Did a reset or a steady-state dose cancel dose record raw, so that it acts on nothing?  From the tape when one was
// recorded (*f: the f() it applied), else from rxode2's list.  Not for a stop there: rxode2 also lists the stop it
// replaces in a steady state, which is still paired with its start
static bool rxLcSkipped(rx_solving_options_ind *ind, int raw, double *f) {
  if (armed()) {
    for (size_t k = recs.size(); k-- > 0;) {
      if (recs[k].raw != raw) continue;
      if (!recs[k].skip) *f = recs[k].f;
      return recs[k].skip;
    }
    return false;
  }
  if (getEvid(ind, raw) < 100) return false;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  const bool isStop = whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF ||
    ((whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) && getDose(ind, raw) < 0);
  return !isStop && isIgnoredDoseRecord(ind, raw);
}

// f() of dosing record raw (kind whI, compartment cmt) as the solve read it, which handles it at time t with the
// states yp.  The length of an infusion of a fixed rate, and the rate and length of a modeled one, have the f() of the
// data record, whatever covariates a lag moves the infusion to (getAmtAtRecord()); every other dose reads it where it
// lands, as does one of a modeled duration of 0, which is given as a bolus
static double rxLcF(rx_solving_options_ind *ind, int raw, int whI, int cmt, double t, double *yp) {
  const bool modeled = (whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON) && raw >= 0 &&
    raw + 1 < ind->n_all_times && getDose(ind, raw + 1) != 0.0;
  rxReadAt at(ind);
  ind->ssTime = NA_REAL;  // asked during a linCmt() interval, whose covariates are those of its middle
  if (whI != EVIDF_INF_RATE && !modeled) return getAmtNoFlag(ind, ind->id, cmt, 1.0, t, yp);
  ind->idx = getDoseRecordIdx(ind, raw);
  at.dose(raw);
  return getAmtNoFlag(ind, ind->id, cmt, 1.0, getAllTimes(ind, raw), yp);
}

extern "C" {
void rxode2LinCmtAdjArm(rxLcAdjCb_t fn, void *ctx) {
  adjFn = NULL;  // stays off when the entry is missing (R_GetCCallable() raises the error)
  // resolved at every arming: a reloaded rxode2lincmt has its entry elsewhere
  if (fn != NULL) lcTape = (tapeFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTape");
  adjCtx = ctx;
  adjFn = fn;
}

void rxode2LinCmtAdjArmThread(rxLcAdjCb_t fn, void *ctx) {
  if (fn != NULL && !omp_in_parallel()) lcTape = (tapeFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTape");
  myCtx = ctx;
  myFn = fn;
}

// which record's rate() or dur() a running modeled infusion has after the record at sorted position i, and whether the
// stop of a fixed rate is timed by its start (rxode2LinCmtAdj.h)
int rxode2LinCmtReread(rx_solving_options_ind *ind, int i, int on) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  int dataRec = 0, cmt = -1, wh, wh100, whI, wh0;
  getWh(getEvid(ind, on), &wh, &cmt, &wh100, &whI, &wh0);
  if (whI == EVIDF_INF_RATE) {
    return (rx->needSort & needSortF) && isFixedRateRereadStart(rx, wh0) ? getSortedPosition(ind, on) : -1;
  }
  if (modeledRereadStart(rx, ind, i, &dataRec) == NULL || (!dataRec && ind->ix[i] != on) ||
      !modeledRereadKind(rx, modeledInfusionKind(ind, on, &cmt))) return -1;
  return rx->nonmem ? rereadNextRecord(ind, i) : i;
}

// what the solve did with the dosing record at sorted position at (rxode2LinCmtAdj.h)
int rxode2LinCmtDoseRec(rx_solving_options_ind *ind, int at, double *f) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  const int raw = ind->ix[at], keep = ind->wh0;
  *f = NA_REAL;
  if (!armed()) {
    // no tape was recorded (the forward sensitivities of rxode2lincmt ask here): f() as the solve reads it, at the
    // record's position in the solve
    const int idx = ind->idx;
    int cmt0, x1, x2, whI0, x4;
    getWh(getEvid(ind, raw), &x1, &cmt0, &x2, &whI0, &x4);
    const double t = raw < 0 ? getAllTimes(ind, raw) : ind->timeThread[raw];
    ind->idx = at;
    *f = rxLcF(ind, raw, whI0, cmt0, t, getSolve(at));
    ind->idx = idx;
  }
  if (rxLcSkipped(ind, raw, f)) return -2;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) return raw - 1;  // its start is the record before it
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return -1;
  ind->wh0 = wh0;
  const int on = getInfusionStartDose(raw, rx, op, ind);
  ind->wh0 = keep;
  return on < 0 ? -1 : ind->idose[on];
}

int rxLcAdjActive(void) { return armed(); }

void rxLcAdjBegin(struct rx_solving_options_ind_s *ind) {
  if (!armed()) return;
  recs.clear();
  lcTape(ind, myFn != NULL ? 2 : 1);
}

// before the solve handles the record at ind->idx: will it skip it (cancelled by a reset or a steady-state dose)?
void rxLcAdjBefore(rx_solving_options_ind *ind) {
  const int raw = ind->ix[ind->idx];
  if (!armed() || getEvid(ind, raw) < 100) return;
  recs.push_back(rxLcRec{raw, isIgnoredDoseRecord(ind, raw) != 0, NA_REAL});
}

// the records that f() applies to: a bolus, replace or multiply record and the start of an infusion, whose rate or
// length holds it (the stop of a fixed one has no f() of its own)
static bool rxLcHasF(rx_solving_options_ind *ind, int raw, int whI) {
  if (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) return getDose(ind, raw) > 0;
  return whI == EVIDF_NORMAL || whI == EVIDF_REPLACE || whI == EVIDF_MULT || whI == EVIDF_MODEL_RATE_ON ||
    whI == EVIDF_MODEL_DUR_ON;
}

// right after it was handled: the dose history that f() may read is still the record's
void rxLcAdjAfter(rx_solving_options_ind *ind, double t, double *yp) {
  const int raw = ind->ix[ind->idx], evid = getEvid(ind, raw);
  if (!armed() || evid < 100 || recs.empty() || recs.back().raw != raw || recs.back().skip) return;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (!rxLcHasF(ind, raw, whI)) return;
  const bool hasF = (ind->op ? ind->op : &op_global)->linCmtOriginMask != 0;
  recs.back().f = hasF ? rxLcF(ind, raw, whI, cmt, t, yp) : 1.0;
}

void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id) {
  if (!armed()) return;
  if (myFn != NULL) myFn(ind, id, myCtx);
  else adjFn(ind, id, adjCtx);
  lcTape(ind, 0);
}
}
