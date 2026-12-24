#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "rxomp.h"
#include <stdio.h>
#include <stdarg.h>
#include <cstring>
#include <stdint.h>
#include <climits>
#include <algorithm>
#include <functional>
#include <vector>
#include <new>
#include <type_traits>
#include <utility>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"
#include "../inst/include/rxMemAlloc.h"
#include "tte.h"

#define safe_zero(a) ((a) == 0 ? DBL_EPSILON : (a))
#define _as_zero(a) (fabs(a) < sqrt(DBL_EPSILON) ? 0.0 : a)
#define _as_dbleps(a) (fabs(a) < sqrt(DBL_EPSILON) ? ((a) < 0 ? -sqrt(DBL_EPSILON)  : sqrt(DBL_EPSILON)) : a)

#define isSameTimeOp(xout, xp) (op->stiff == 0 ? isSameTimeDop(xout, xp) : isSameTime(xout, xp))

#define _(String) (String)
//#include "lincmtB2.h"
//#include "lincmtB3d.h"

extern "C" void handleTlast(double *time, rx_solving_options_ind *ind);

double rxunif(rx_solving_options_ind* ind, double low, double hi);

// From https://cran.r-project.org/web/packages/Rmpfr/vignettes/log1mexp-note.pdf
extern "C" double log1mex(double a){
  if (a < M_LN2) return log(-expm1(-a));
  return(log1p(-exp(-a)));
}

extern "C" int _locateTimeIndex(double obs_time,  rx_solving_options_ind *ind){
  // Uses bisection for slightly faster lookup of dose index.
  int i, j, ij;
  i = 0;
  j = ind->n_all_times - 1;
  if (obs_time < (ind->fns ? ind->fns->gettime(ind->ix[i], ind) : getTime(ind->ix[i], ind))){
    return i;
  }
  if (obs_time > (ind->fns ? ind->fns->gettime(ind->ix[j], ind) : getTime(ind->ix[j], ind))){
    return j;
  }
  while(i < j - 1) { /* x[i] <= obs_time <= x[j] */
    ij = (i + j)/2; /* i+1 <= ij <= j-1 */
    if(obs_time < (ind->fns ? ind->fns->gettime(ind->ix[ij], ind) : getTime(ind->ix[ij], ind)))
      j = ij;
    else
      i = ij;
  }
  /* if (i == 0) return 0; */
  while(i != 0 && isSameTime(obs_time, (ind->fns ? ind->fns->gettime(ind->ix[i], ind) : getTime(ind->ix[i], ind)))){
    i--;
  }
  if (i == 0){
    while(i < ind->ndoses-2 && fabs(obs_time  - (ind->fns ? ind->fns->gettime(ind->ix[i+1], ind) : getTime(ind->ix[i+1], ind)))<= sqrt(DBL_EPSILON)){
      i++;
    }
  }
  return i;
}

/* Authors: Robert Gentleman and Ross Ihaka and The R Core Team */
/* Taken directly from https://github.com/wch/r-source/blob/922777f2a0363fd6fe07e926971547dd8315fc24/src/library/stats/src/approx.c*/
/* Changed as follows:
   - Different Name
   - Use rxode2 structure
   - Use getTime(to allow model-based changes to dose timing
   - Use getValue to ignore NA values for time-varying covariates
*/
// ISNA() without the R_IsNA() call for the usual non-NaN value
static inline bool rxIsNA(double x) {
  if (x == x) return false;
  uint64_t u;
  memcpy(&u, &x, sizeof(u));
  return (uint32_t)u == 1954;  // R's NA payload, as R_IsNA() reads it
}

static inline double rxCovRec(double *y, int raw, int nOrig) {
  return (raw >= 0 && raw < nOrig) ? y[raw] : NA_REAL;
}

static inline bool rxPushedRec(const int *ix, int i, int nOrig) {
  return (ix == NULL ? i : ix[i]) >= nOrig;
}

// getValue/rx_approxP index records through ix (NULL = record order, the
// resampled-covariate case) and report the lh = -2/2 index through *iOut.
// Records from nOrig on were pushed while solving and have no covariate value.
// Whether an NA covariate value is looked up backward first (else forward)
static inline int rxNaBackward(int is_locf, rx_solving_options *op, int lh) {
  if (is_locf == 1) return 1; // for locf always get the previous value
  if (is_locf == 2) return 0; // for nocb always get the next value
  if (is_locf == 0 || is_locf == 3) {
    // linear & midpoint choose based on direction: the previous value for the
    // left or centered value, the next value for the right value for approx
    if (lh == -1 || lh == -2) return 1;
    if (lh == 0) return op->instant_backward;
    return 0;
  }
  return 1;
}

static double getValueNA(int idx, double *y, int is_locf, const int *ix, int n,
                          int nOrig, rx_solving_options *op, int lh, int *iOut){
#define _Y(i) rxCovRec(y, ix == NULL ? (i) : ix[i], nOrig)
  int i = idx;
  double ret = _Y(idx);
  if (rxIsNA(ret)) {
    // NA handling
    if (rxNaBackward(is_locf, op, lh)) {
      // Go backward.
      while (rxIsNA(ret) && i != 0) {
        i--; ret = _Y(i);
      }
      if (rxIsNA(ret)) {
        // Still not found go forward.
        i = idx;
        while (rxIsNA(ret) && i != n-1){
          i++; ret = _Y(i);
        }
      }
    } else {
      // Go forward
      while (rxIsNA(ret) && i != n-1) {
        i++; ret = _Y(i);
      }
      if (rxIsNA(ret)) {
        // Still not found go backward
        i = idx;
        while (rxIsNA(ret) && i != 0){
          i--; ret = _Y(i);
        }
      }
    }
  }
#undef _Y
  if (iOut != NULL) *iOut = i;
  return ret;
}

// A value that is not NaN needs no NA handling
static inline double getValue(int idx, double *y, int is_locf, const int *ix, int n,
                              int nOrig, rx_solving_options *op, int lh, int *iOut = NULL){
  double ret = rxCovRec(y, ix == NULL ? idx : ix[idx], nOrig);
  if (ret == ret) {
    if (iOut != NULL) *iOut = idx;
    return ret;
  }
  return getValueNA(idx, y, is_locf, ix, n, nOrig, op, lh, iOut);
}

static inline double getValue(int idx, double *y, int is_locf,
                              rx_solving_options_ind *ind, rx_solving_options *op,
                              int lh){
  return getValue(idx, y, is_locf, ind->ix, ind->n_all_times, ind->n_all_times_orig, op, lh);
}

// During a tte() solve a record rxSolve() adds for an endpoint (found by its
// DV role) without a value of a covariate (NA) has no value of its own either
static int _rxNaCovNoValue = 0;
extern "C" void rxSetNaCovNoValue(int on) {
  _rxNaCovNoValue = on;
}

static inline const double *rxTteDvs(rx_solving_options_ind *ind) {
  return _rxNaCovNoValue ? ind->dv : NULL;
}

static inline bool rxNoValueRec(const double *y, const double *dv, const int *ix, int i,
                                int nOrig, const int *addl = NULL, bool naNoValue = false) {
  if (rxPushedRec(ix, i, nOrig)) return true;
  // inside a step a linear covariate interpolates across any record without a
  // value of its own (an infusion's stop, a row with NA), see rxNaNoValue()
  if (naNoValue && rxIsNA(y[ix == NULL ? i : ix[i]])) return true;
  // an addl repeat (addl: ind->addlParent) whose covariates were not given has
  // no value of its own either: between records it is interpolated across
  if (addl != NULL) {
    int raw = ix == NULL ? i : ix[i];
    if (addl[raw] != 0 && ISNA(y[raw])) return true;
  }
  if (dv == NULL) return false;
  int raw = ix == NULL ? i : ix[i], k;
  int role = rxTteRole(dv[raw], &k);
  return role > 0 && role != RXTTE_DATA && rxIsNA(y[raw]);
}

// v is at record i's time; a record without a value of its own (pushed) is
// interpolated across instead
static inline bool rxAtDataRec(double v, double ti, const double *y, const double *dv,
                               const int *ix, int i, int nOrig, const int *addl,
                               bool naNoValue) {
  return isSameTime(v, ti) && !rxNoValueRec(y, dv, ix, i, nOrig, addl, naNoValue);
}

// The data record whose covariates a record-based read of sorted record `pos`
// reads, or -1 for a pushed record: with rxControl(doseAtRecord=TRUE) a
// record a dose row expands to (a steady-state companion, an infusion's
// stop; ind->doseRow) reads that dose row's record, any other its own
static inline int rxRecCovRow(rx_solving_options_ind *ind, int pos) {
  if (pos < 0 || pos >= ind->n_all_times) return -1;
  int raw = ind->ix[pos];
  if (raw < 0 || raw >= ind->n_all_times_orig) return -1;
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  if (rx->doseAtRecord && ind->doseRow != NULL && ind->doseRow[raw] != 0) {
    return raw + ind->doseRow[raw];
  }
  return raw;
}

// The value of data record `raw`, a missing one filled from its neighbours in
// record (data) order.
//
// An addl repeat that does not keep its covariates (ind->addlParent) has no
// value of its own.  It is sorted before the data records at its time, so a
// fill from earlier records would skip them.  With
// rxControl(addlCovAtTime=TRUE) the repeat reads the last of those records
// with a value instead: under locf the value at a time is the one set by the
// last record at or before it, and addlKeepsCov = FALSE imputes a repeat's
// covariates at its actual dosing time, so a record at that time is already
// in effect.  Otherwise only the records before the repeat count, as NONMEM
// reads them.  A fill from later records reaches those records anyway.
static inline double rxRecValue(int raw, double *y, int is_locf,
                                rx_solving_options_ind *ind, rx_solving_options *op) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  int nOrig = ind->n_all_times_orig;
  if (rx->addlCovAtTime && ind->addlParent != NULL && raw >= 0 && raw < nOrig &&
      ind->addlParent[raw] != 0 && rxIsNA(y[raw]) &&
      (is_locf == 1 || ((is_locf == 0 || is_locf == 3) && op->instant_backward))) {
    double t0 = getAllTimes(ind, raw), ret = NA_REAL;
    for (int j = raw + 1; j < nOrig && isSameTime(getAllTimes(ind, j), t0); ++j) {
      if (!rxIsNA(y[j])) ret = y[j];
    }
    if (!rxIsNA(ret)) return ret;
  }
  return getValue(raw, y, is_locf, NULL, nOrig, nOrig, op, 0);
}

// What a record-based read of sorted record `pos` reads: its data record's
// value (that of the dose row, for a record a dose row expands to), a missing
// one filled from the neighbours in record (data) order wherever a lag sorts
// the records.  With addlKeepsCov a lagged dose carries its covariates to its
// arrival (#1584), so a record's own missing value keeps the sorted fill, as
// does a pushed record, which has no data neighbours.
static inline double rxRecRead(int pos, double *y, int is_locf,
                               rx_solving_options_ind *ind, rx_solving_options *op,
                               int keepsCov) {
  int rec = rxRecCovRow(ind, pos);
  if (rec < 0 || (keepsCov && rec == ind->ix[pos])) {
    return getValue(pos, y, is_locf, ind, op, 0);
  }
  return rxRecValue(rec, y, is_locf, ind, op);
}

// The subject whose covariate k subject ind samples, drawn on first use
static inline rx_solving_options_ind *rxCovSampleInd(rx_solving_options_ind *ind,
                                                     rx_solve *rx, int k) {
  if (ind->cov_sample[k] == 0) {
    // Set inLhs to 1 to make sure uniform is going to be used
    int inLhs = ind->inLhs;
    ind->inLhs = 1;
    ind->cov_sample[k] = floor(rxunif(ind, 0.0, (double)rx->nsub * rx->nsim))+1;
    ind->inLhs = inLhs;
  }
  return &(rx->subjects[ind->cov_sample[k]-1]);
}

// Linear interpolation between records i and j, moved past NA values
template <typename TimeFn>
static inline double rxApproxLinear(double v, int i, int j, double *y, int n, int nOrig,
                                    const int *ix, rx_solving_options *Meth, TimeFn T) {
  int idxLow = i, idxHi = j;
  double vi = getValue(i, y, 0, ix, n, nOrig, Meth, -2, &idxLow);
  double vj = getValue(j, y, 0, ix, n, nOrig, Meth, 2, &idxHi);
  // only one side has a value (eg a trailing NA or pushed record)
  if (idxLow == idxHi) return vi;
  double ti = T(idxLow);
  double tj = T(idxHi);
  if (isSameTime(ti, tj)) return vi;
  return vi + (vj - vi) * ((v - ti)/(tj - ti));
}

#define V(i, lh) getValue(i, y, is_locf, ix, n, nOrig, Meth, lh)
template <typename TimeFn>
static inline double rx_approxP(double v, double *y, int is_locf, int n, int nOrig,
                                const int *ix, const double *dv,
                                rx_solving_options *Meth, TimeFn T, const int *addl = NULL,
                                int hint = -1, bool naNoValue = false){
  /* Approximate  y(v),  given (x,y)[i], i = 0,..,n-1 */
  int i, j, ij;
  if(!n) return R_NaN;

  i = 0; j = n - 1;

  if (hint >= 0 && hint < n - 1 && T(hint) <= v && v < T(hint + 1)) {
    /* the interval the caller expects holds v: the one the bisection finds,
       as T is sorted */
    i = hint; j = i + 1;
  } else {
    /* handle out-of-domain points */
    if(v < T(i)) return V(0, -1);
    if(v > T(j)) return V(n-1, 1);

    /* find the correct interval by bisection */
    while(i < j - 1) { /* T(i) <= v <= T(j) */
      ij = (i + j)/2; /* i+1 <= ij <= j-1 */
      if(v < T(ij)) j = ij; else i = ij;
      /* still i < j */
    }
  }
  /* provably have i == j-1 */

  /* interpolation */

  double tj = T(j);
  double ti = T(i);
  if(rxAtDataRec(v, tj, y, dv, ix, j, nOrig, addl, naNoValue)) return V(j, 1);
  if(rxAtDataRec(v, ti, y, dv, ix, i, nOrig, addl, naNoValue)) return V(i, -1);
  /* impossible: if(T(j) == T(i)) return V(i); */

  switch (is_locf) {
  case 0: // linear
    return rxApproxLinear(v, i, j, y, n, nOrig, ix, Meth, T);
    break;
  case 1: // locf
    return V(i, -1);
    break;
  case 2: // nocb
    return V(j, 1);
    break;
  case 3: // midpoint
    return 0.5*(V(i, -1) + V(j, 1));
    break;
  }
  return NA_REAL; // nocov
}/* approx1() */

#undef V

// The time of sorted record i that a covariate update at time t is matched,
// searched and interpolated against.  In the solve it is the time the solve
// gave the record (its xout, lagged as sortInd() or refreshLagTimesIfNeeded()
// left it), the order ix is sorted in, so a lagged dose reads its own
// record's covariates and a time between records interpolates between the
// records the solve integrates across.  gettime() would evaluate alag() again,
// inside this update, where it reads the covariates the previous update left.
// timeThread is the thread's, so outside the solve (the initial conditions,
// the output walks) it can hold another subject's times; gettime() is used
// there.
static inline double rxRecMatchTime(rx_solving_options_ind *ind, int i) {
  if (ind->timeThread != NULL && ind->inLhs == 0 && ind->isIni == 0) {
    return ind->timeThread[ind->ix[i]];
  }
  return (ind->fns && ind->fns->gettime) ? ind->fns->gettime(ind->ix[i], ind) :
    getTime(ind->ix[i], ind);
}

// Covariate of this subject at time t, on its (possibly lagged) sorted times.
// getTime() is 0 for an internal evid 9 record; the tte() records made evid 9
// after solving keep their own time.
static inline double rxApproxCov(double t, double *y, int is_locf,
                                 rx_solving_options *op, rx_solving_options_ind *id,
                                 const int *addl = NULL, int hint = -1,
                                 bool naNoValue = false) {
  const int *ix = id->ix;
  if (id->timeThread != NULL && id->inLhs == 0 && id->isIni == 0 && !_rxNaCovNoValue) {
    // the solve's own times, as rxRecMatchTime() reads them
    const double *tt = id->timeThread;
    return rx_approxP(t, y, is_locf, id->n_all_times, id->n_all_times_orig, ix, rxTteDvs(id), op,
                      [tt, ix](int i) { return tt[ix[i]]; }, addl, hint, naNoValue);
  }
  return rx_approxP(t, y, is_locf, id->n_all_times, id->n_all_times_orig, ix, rxTteDvs(id), op,
                    [id, ix](int i) {
    if (_rxNaCovNoValue && getEvid(id, ix[i]) == 9) return getAllTimes(id, ix[i]);
    return rxRecMatchTime(id, i);
  }, addl, hint, naNoValue);
}

// Covariate k of a subject at time t from its data records in record order and
// their data times, never ix/timeThread: the subject a resampled covariate is
// drawn from may be unsorted or solving on another thread, and a pushed record
// is not sorted into ix yet when its lag is evaluated.
static inline double rxApproxCovData(double t, int k, int is_locf,
                                     rx_solving_options *op, rx_solving_options_ind *indSample,
                                     const int *addl = NULL, bool naNoValue = false) {
  int n = indSample->n_all_times_orig;
  double *y = indSample->cov_ptr + n*k;
  double *at = indSample->all_times;
  int *evid = indSample->evid;
  // a modeled rate/duration stop's time is set while solving; use its start's
  return rx_approxP(t, y, is_locf, n, n, NULL, rxTteDvs(indSample), op, [at, evid](int i) {
    return (i > 0 && (isEvidModeledRateStop(evid[i]) ||
                      isEvidModeledDurationStop(evid[i]))) ? at[i-1] : at[i];
  }, addl, -1, naNoValue);
}

// Whether the model function running now is one the solver calls while it
// integrates toward a record (dydt, its Jacobian, the matrix exponential and
// inductive linearization); calc_lhs, the initial conditions and the dose
// functions evaluate at a record instead.
static inline bool rxIntegratingToRecord(rx_solving_options_ind *ind) {
  int f = ind->_rxFlag;
  return f == 1 || f == 2 || f == 9 || f == 10;
}

// Whether sorted record pos is the stop of a modeled rate()/dur() infusion:
// its row has no covariate values of its own at the time the stop falls
static inline bool rxModelStopRec(rx_solving_options_ind *ind, int pos) {
  if (pos < 0 || pos >= ind->n_all_times) return false;
  int raw = ind->ix[pos];
  if (raw < 0 || raw >= ind->n_all_times_orig) return false;
  return isEvidModeledRateStop(ind->evid[raw]) || isEvidModeledDurationStop(ind->evid[raw]);
}

// Which side of t a step covariate must be read from while the solver
// integrates toward sorted record i: the interval (t[i-1], t[i]) has one value
// of a locf or nocb covariate, but at its ends the lookup gives the value of
// the record there, which belongs to the neighbouring interval.  Returns -1
// when t is the record's own time and the covariate is locf (read the value
// before t), +1 when t is the previous record's time and it is nocb (read the
// value after t), and 0 otherwise.  Linear interpolation is continuous; a
// midpoint covariate is read at the interval's middle (rxMidStepCovTime()).
static inline int rxStepCovSide(double t, int is_locf, int i, rx_solving_options_ind *ind,
                                rx_solving_options *op) {
  if ((is_locf != 1 && is_locf != 2) || i <= 0 || i >= ind->n_all_times) return 0;
  // while ssTime is set the covariates are read at that fixed time: a
  // steady-state solve integrates forward from its dose record with the
  // record's own values, and a linCmt() interval reads its middle
  if (!rxIsNA(ind->ssTime)) return 0;
  // an adjoint method (code >= 200) reads its step ends with rxAdjStepCovTime()
  if (op->stiff >= 200) return 0;
  // only while record i is still ahead: once it is solved, the output walk
  // reads its covariates with the flag the last model call left
  if (!rxIntegratingToRecord(ind) || ind->solvedIdx >= i) return 0;
  double ti = rxRecMatchTime(ind, i);
  double tp = rxRecMatchTime(ind, i - 1);
  if (isSameTimeOp(ti, tp)) return 0;
  if (is_locf == 1 && isSameTimeOp(t, ti)) return -1;
  if (is_locf == 2 && isSameTimeOp(t, tp)) return 1;
  return 0;
}

// rxStepCovSide(), and +1 for a nocb covariate at the stop of a modeled
// infusion: the interval that follows the stop has the value of the next record
static inline int rxStepCovSideStop(double t, int is_locf, int i, rx_solving_options_ind *ind,
                                    rx_solving_options *op) {
  int side = rxStepCovSide(t, is_locf, i, ind, op);
  if (side == 0 && is_locf == 2 && rxModelStopRec(ind, i) && rxIsNA(ind->ssTime) &&
      isSameTimeOp(t, rxRecMatchTime(ind, i))) return 1;
  return side;
}

// A pushed record has no covariate value of its own, nor (looking forward)
// a modeled infusion's stop
static inline bool rxNoOwnValueRec(rx_solving_options_ind *ind, int j, int side) {
  return rxPushedRec(ind->ix, j, ind->n_all_times_orig) || (side > 0 && rxModelStopRec(ind, j));
}

// The time a midpoint covariate is read at while the solver integrates toward
// sorted record i: the interval (t[i-1], t[i]) has the mean of its two records,
// but at its ends the lookup gives the value of the record there, so an end
// reads at the middle.  Otherwise t (the conditions of rxStepCovSide()).
static inline double rxMidStepCovTime(double t, int is_locf, int i, rx_solving_options_ind *ind,
                                      rx_solving_options *op) {
  if (is_locf != 3 || i <= 0 || i >= ind->n_all_times || !rxIsNA(ind->ssTime) ||
      op->stiff >= 200 || !rxIntegratingToRecord(ind) || ind->solvedIdx >= i) return t;
  double ti = rxRecMatchTime(ind, i);
  double tp = rxRecMatchTime(ind, i - 1);
  if (isSameTimeOp(ti, tp)) return t;
  if (isSameTimeOp(t, ti) || isSameTimeOp(t, tp)) return 0.5 * (tp + ti);
  return t;
}

// The step [t0, t1] an adjoint method (code >= 200) is evaluating, set by its
// forward stepper and by its backward sweep around each step's stages (0, 0:
// none).  At an end of the step a locf, nocb or midpoint covariate is read at
// the step's middle, the value it has inside the step, so both passes see the
// same value.
static thread_local double rxAdjStepT0 = 0.0, rxAdjStepT1 = 0.0;
extern "C" void rxAdjCovStep(double t0, double t1, double *prev) {
  if (prev != NULL) {
    prev[0] = rxAdjStepT0;
    prev[1] = rxAdjStepT1;
  }
  rxAdjStepT0 = t0;
  rxAdjStepT1 = t1;
}
static inline double rxAdjStepCovTime(double t, int is_locf, rx_solving_options_ind *ind,
                                       rx_solving_options *op) {
  if (op->stiff < 200 || (is_locf != 1 && is_locf != 2 && is_locf != 3) || rxAdjStepT0 == rxAdjStepT1 ||
      !rxIsNA(ind->ssTime)) return t;
  if (isSameTimeOp(t, rxAdjStepT0) || isSameTimeOp(t, rxAdjStepT1)) {
    return 0.5 * (rxAdjStepT0 + rxAdjStepT1);
  }
  return t;
}

// The addl repeats (ind->addlParent) that have no covariate values of their own
// while the model is evaluated inside a step: the solver integrating toward a
// record, or an adjoint method's step (both passes).  At the record itself,
// f(), alag() and the dose read a repeat as addlCovAtTime says (NULL), as do
// the output walk and a steady-state solve.  of: the subject whose records are
// read (a resampled covariate's donor), ind by default.  cvodesadj (221),
// liblsodaadj (202) and abs (208) mark no step in their backward pass, so they
// keep reading the repeat in both passes.
static inline bool rxCovInStep(rx_solving_options_ind *ind, rx_solving_options *op) {
  if (ind->inLhs || !ISNA(ind->ssTime)) return false;
  if (op->stiff == 202 || op->stiff == 208 || op->stiff == 221) return false;
  return rxIntegratingToRecord(ind) || (op->stiff >= 200 && rxAdjStepT0 != rxAdjStepT1);
}
static inline const int *rxAddlNoValue(rx_solving_options_ind *ind, rx_solving_options *op,
                                       rx_solving_options_ind *of = NULL) {
  return rxCovInStep(ind, op) ? (of == NULL ? ind : of)->addlParent : NULL;
}

// Whether a linear covariate interpolates across every record without a value
// of its own (NA, eg an infusion's stop): inside a step (rxCovInStep()), as it
// already does between records, so the value at such a record's time is the
// one on either side of it rather than a fill from the previous record.
static inline bool rxNaNoValue(int is_locf, rx_solving_options_ind *ind,
                               rx_solving_options *op) {
  return is_locf == 0 && rxCovInStep(ind, op);
}

// The subject's last data time before (side < 0) or first one after
// (side > 0) time t; t itself when there is none on that side
static inline double rxCovDataTimeSide(double t, int side, rx_solving_options *op,
                                       rx_solving_options_ind *indSample) {
  int n = indSample->n_all_times_orig;
  double *at = indSample->all_times;
  int *evid = indSample->evid;
  double best = t;
  bool found = false;
  for (int i = 0; i < n; i++) {
    double ti = (i > 0 && (isEvidModeledRateStop(evid[i]) ||
                           isEvidModeledDurationStop(evid[i]))) ? at[i-1] : at[i];
    if (isSameTimeOp(ti, t) || (side < 0 ? ti > t : ti < t)) continue;
    if (!found || (side < 0 ? ti > best : ti < best)) {
      best = ti;
      found = true;
    }
  }
  return best;
}

// Covariate k of a sampled subject just before (side < 0) or just after
// (side > 0) time t: its value at its last data time before t, or at its first
// data time after t; at t itself when there is none on that side.
static inline double rxApproxCovDataSide(double t, int k, int is_locf, int side,
                                         rx_solving_options *op,
                                         rx_solving_options_ind *indSample) {
  return rxApproxCovData(rxCovDataTimeSide(t, side, op, indSample), k, is_locf, op,
                         indSample);
}

/* End approx from R */

// Smooth covariate interpolation: is_locf 4 = natural cubic spline, 5 = pchip
// (monotone piecewise cubic Hermite).  The knots of covariate k of a subject
// are its data records with a value, on their data times (a tie keeps the last
// record's value); they are built once per solve by rxSplineCovSetup().  Each
// distinct cov_ptr (simulated copies and homogeneous groups share theirs) has
// a block laid out like its covariates, from _rxSplKey's offset +
// n_all_times_orig*k; _rxSplD holds the second derivatives (spline) or the
// slopes (pchip) and _rxSplN the knot count at the block start.  Read-only
// while solving.
struct RxSplKey {
  const double *cov;
  int64_t off;
  bool operator<(const RxSplKey &o) const { return std::less<const double*>()(cov, o.cov); }
};
static std::vector<RxSplKey> _rxSplKey;
static std::vector<double> _rxSplT, _rxSplY, _rxSplD;
static std::vector<int> _rxSplN;

static inline bool rxIsSplineInterp(int is_locf) {
  return is_locf == 4 || is_locf == 5;
}

extern "C" void rxSplineCovFree(void) {
  std::vector<RxSplKey>().swap(_rxSplKey);
  std::vector<double>().swap(_rxSplT);
  std::vector<double>().swap(_rxSplY);
  std::vector<double>().swap(_rxSplD);
  std::vector<int>().swap(_rxSplN);
}

// Natural cubic spline second derivatives (tridiagonal solve)
static void rxSplineNatural(const double *x, const double *y, double *m, int n,
                            std::vector<double> *wv) {
  for (int i = 0; i < n; ++i) m[i] = 0.0;
  if (n < 3) return;
  rxMemAssign(splineCov, *wv, n, 0.0);
  double *w = wv->data();
  for (int i = 1; i < n - 1; ++i) {
    double h0 = x[i] - x[i-1], h1 = x[i+1] - x[i];
    double r = 6.0*((y[i+1] - y[i])/h1 - (y[i] - y[i-1])/h0);
    double diag = 2.0*(h0 + h1);
    if (i > 1) {
      diag -= h0*w[i-1];
      r -= h0*m[i-1];
    }
    w[i] = h1/diag;
    m[i] = r/diag;
  }
  for (int i = n - 3; i >= 1; --i) m[i] -= w[i]*m[i+1];
}

static inline double rxSign(double a) {
  return (a > 0) - (a < 0);
}

// pchip end slope (non-centered three point formula, shape preserving)
static inline double rxPchipEnd(double h0, double h1, double d0, double d1) {
  double d = ((2.0*h0 + h1)*d0 - h0*d1)/(h0 + h1);
  if (rxSign(d) != rxSign(d0)) return 0.0;
  if (rxSign(d0) != rxSign(d1) && fabs(d) > fabs(3.0*d0)) return 3.0*d0;
  return d;
}

// pchip slopes (Fritsch-Butland weighted harmonic mean, as Matlab's pchip)
static void rxSplinePchip(const double *x, const double *y, double *d, int n) {
  if (n < 2) {
    if (n == 1) d[0] = 0.0;
    return;
  }
  if (n == 2) {
    d[0] = d[1] = (y[1] - y[0])/(x[1] - x[0]);
    return;
  }
  for (int i = 1; i < n - 1; ++i) {
    double h0 = x[i] - x[i-1], h1 = x[i+1] - x[i];
    double s0 = (y[i] - y[i-1])/h0, s1 = (y[i+1] - y[i])/h1;
    if (s0*s1 <= 0.0) {
      d[i] = 0.0;
    } else {
      double w1 = 2.0*h1 + h0, w2 = h1 + 2.0*h0;
      d[i] = (w1 + w2)/(w1/s0 + w2/s1);
    }
  }
  double h0 = x[1] - x[0], h1 = x[2] - x[1];
  d[0] = rxPchipEnd(h0, h1, (y[1] - y[0])/h0, (y[2] - y[1])/h1);
  h0 = x[n-1] - x[n-2];
  h1 = x[n-2] - x[n-3];
  d[n-1] = rxPchipEnd(h0, h1, (y[n-1] - y[n-2])/h0, (y[n-2] - y[n-3])/h1);
}

static inline int rxSplineCovInterp(rx_solving_options *op, int k) {
  int is_locf = op->par_cov_interp[k];
  return is_locf == -1 ? op->is_locf : is_locf;
}

static inline void rxSplineCovBuild(rx_solving_options *op, rx_solving_options_ind *ind,
                                    int64_t off, std::vector<double> *w) {
  int n = ind->n_all_times_orig;
  double *at = ind->all_times;
  int *evid = ind->evid;
  for (int k = 0; k < op->ncov; ++k) {
    int is_locf = rxSplineCovInterp(op, k);
    if (!op->par_cov[k] || !rxIsSplineInterp(is_locf)) continue;
    int64_t b = off + static_cast<int64_t>(n)*k;
    double *y = ind->cov_ptr + static_cast<int64_t>(n)*k;
    double *T = &_rxSplT[b], *Y = &_rxSplY[b], *D = &_rxSplD[b];
    int m = 0;
    for (int i = 0; i < n; ++i) {
      if (ISNAN(y[i])) continue;
      // a modeled rate/duration stop's time is set while solving; use its start's
      double ti = (i > 0 && (isEvidModeledRateStop(evid[i]) ||
                             isEvidModeledDurationStop(evid[i]))) ? at[i-1] : at[i];
      if (m > 0 && isSameTime(ti, T[m-1])) {
        Y[m-1] = y[i];
      } else if (m == 0 || ti > T[m-1]) {
        T[m] = ti;
        Y[m] = y[i];
        m++;
      }
    }
    _rxSplN[b] = m;
    if (is_locf == 4) {
      rxSplineNatural(T, Y, D, m, w);
    } else {
      rxSplinePchip(T, Y, D, m);
    }
  }
}

// Whether any covariate uses spline/pchip interpolation
static inline bool rxAnySplineCov(rx_solving_options *op) {
  for (int k = 0; k < op->ncov; ++k) {
    if (op->par_cov[k] && rxIsSplineInterp(rxSplineCovInterp(op, k))) return true;
  }
  return false;
}

// Subjects 0..nSub-1 with covariates, sorted by cov_ptr
static inline void rxSplineCovSubjects(rx_solve *rx, int nSub,
                                       std::vector<std::pair<RxSplKey, int> > *subs) {
  for (int s = 0; s < nSub; ++s) {
    rx_solving_options_ind *ind = &(rx->subjects[s]);
    if (ind->cov_ptr == NULL) continue;
    subs->push_back(std::make_pair(RxSplKey{ind->cov_ptr, 0}, s));
  }
  std::sort(subs->begin(), subs->end(),
            [](const std::pair<RxSplKey, int> &a, const std::pair<RxSplKey, int> &b) {
              return a.first < b.first;
            });
}

// Build the knots of every spline/pchip covariate of subjects 0..nSub-1;
// returns 0 when out of memory
extern "C" int rxSplineCovSetup(rx_solve *rx, int nSub) {
  rxSplineCovFree();
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov || rx->subjects == NULL) return 1;
  if (!rxAnySplineCov(op)) return 1;
  try {
    std::vector<std::pair<RxSplKey, int> > subs;
    rxSplineCovSubjects(rx, nSub, &subs);
    int64_t len = 0;
    for (size_t i = 0; i < subs.size(); ++i) {
      if (!_rxSplKey.empty() && _rxSplKey.back().cov == subs[i].first.cov) continue;
      rx_solving_options_ind *ind = &(rx->subjects[subs[i].second]);
      _rxSplKey.push_back(RxSplKey{ind->cov_ptr, len});
      len += static_cast<int64_t>(ind->n_all_times_orig)*op->ncov;
    }
    rxMemAssign(splineCov, _rxSplT, len, 0.0);
    rxMemAssign(splineCov, _rxSplY, len, 0.0);
    rxMemAssign(splineCov, _rxSplD, len, 0.0);
    rxMemAssign(splineCov, _rxSplN, len, 0);
    std::vector<double> w;
    size_t kk = 0;
    for (size_t i = 0; i < subs.size(); ++i) {
      if (i > 0 && subs[i].first.cov == subs[i-1].first.cov) continue;
      rxSplineCovBuild(op, &(rx->subjects[subs[i].second]), _rxSplKey[kk++].off, &w);
    }
  } catch (std::bad_alloc &) {
    rxSplineCovFree();
    return 0;
  }
  return 1;
}

// Spline/pchip covariate k of a subject at time t; the boundary value is held
// outside the knots
static inline double rxSplineCov(double t, int k, int is_locf, rx_solving_options *op,
                                 rx_solving_options_ind *ind) {
  RxSplKey key{ind->cov_ptr, 0};
  auto it = std::lower_bound(_rxSplKey.begin(), _rxSplKey.end(), key);
  if (it == _rxSplKey.end() || it->cov != ind->cov_ptr) return NA_REAL;  // nocov
  int64_t b = it->off + static_cast<int64_t>(ind->n_all_times_orig)*k;
  int m = _rxSplN[b];
  if (m == 0) return NA_REAL;
  const double *T = &_rxSplT[b], *Y = &_rxSplY[b], *D = &_rxSplD[b];
  if (m == 1 || t <= T[0]) return Y[0];
  if (t >= T[m-1]) return Y[m-1];
  int i = 0, j = m - 1;
  while (i < j - 1) {
    int ij = (i + j)/2;
    if (t < T[ij]) {
      j = ij;
    } else {
      i = ij;
    }
  }
  double h = T[j] - T[i];
  if (is_locf == 4) {
    double a = (T[j] - t)/h, c = (t - T[i])/h;
    return a*Y[i] + c*Y[j] + ((a*a*a - a)*D[i] + (c*c*c - c)*D[j])*h*h/6.0;
  }
  double s = (t - T[i])/h, s1 = 1.0 - s;
  return (1.0 + 2.0*s)*s1*s1*Y[i] + s*s1*s1*h*D[i] +
    s*s*(3.0 - 2.0*s)*Y[j] + s*s*(s - 1.0)*h*D[j];
}

// d/dt of rxSplineCov(); 0 outside the knots, where the boundary value is held
static inline double rxSplineCovSlope(double t, int k, int is_locf, rx_solving_options_ind *ind) {
  RxSplKey key{ind->cov_ptr, 0};
  auto it = std::lower_bound(_rxSplKey.begin(), _rxSplKey.end(), key);
  if (it == _rxSplKey.end() || it->cov != ind->cov_ptr) return 0.0;
  int64_t b = it->off + static_cast<int64_t>(ind->n_all_times_orig)*k;
  int m = _rxSplN[b];
  const double *T = &_rxSplT[b], *Y = &_rxSplY[b], *D = &_rxSplD[b];
  if (m < 2 || t <= T[0] || t >= T[m-1]) return 0.0;
  int i = 0, j = m - 1;
  while (i < j - 1) {
    int ij = (i + j)/2;
    if (t < T[ij]) {
      j = ij;
    } else {
      i = ij;
    }
  }
  double h = T[j] - T[i];
  if (is_locf == 4) {
    double a = (T[j] - t)/h, c = (t - T[i])/h;
    return (Y[j] - Y[i])/h + ((3.0*c*c - 1.0)*D[j] - (3.0*a*a - 1.0)*D[i])*h/6.0;
  }
  double s = (t - T[i])/h, s1 = 1.0 - s;
  return 6.0*s*s1*(Y[j] - Y[i])/h + s1*(1.0 - 3.0*s)*D[i] + s*(3.0*s - 2.0)*D[j];
}

// d^n/dt^n of rxSplineCov() (n = 2, 3); 0 outside the knots
static inline double rxSplineCovDn(double t, int k, int is_locf, int n,
                                   rx_solving_options_ind *ind) {
  RxSplKey key{ind->cov_ptr, 0};
  auto it = std::lower_bound(_rxSplKey.begin(), _rxSplKey.end(), key);
  if (it == _rxSplKey.end() || it->cov != ind->cov_ptr) return 0.0;
  int64_t b = it->off + static_cast<int64_t>(ind->n_all_times_orig)*k;
  int m = _rxSplN[b];
  const double *T = &_rxSplT[b], *Y = &_rxSplY[b], *D = &_rxSplD[b];
  if (m < 2 || t <= T[0] || t >= T[m-1]) return 0.0;
  int i = 0, j = m - 1;
  while (i < j - 1) {
    int ij = (i + j)/2;
    if (t < T[ij]) {
      j = ij;
    } else {
      i = ij;
    }
  }
  double h = T[j] - T[i];
  if (is_locf == 4) {
    double a = (T[j] - t)/h, c = (t - T[i])/h;
    if (n == 2) return a*D[i] + c*D[j];
    return (D[j] - D[i])/h;
  }
  double s = (t - T[i])/h;
  if (n == 2) {
    return ((12.0*s - 6.0)*(Y[i] - Y[j])/h + (6.0*s - 4.0)*D[i] + (6.0*s - 2.0)*D[j])/h;
  }
  return (12.0*(Y[i] - Y[j])/h + 6.0*D[i] + 6.0*D[j])/(h*h);
}

// Set spline/pchip covariate k of subject ind at time t (read from indSample)
static inline void rxSetSplineCov(double t, int k, int is_locf, rx_solving_options *op,
                                  rx_solving_options_ind *ind,
                                  rx_solving_options_ind *indSample) {
  double *p = &(ind->par_ptr[op->par_cov[k]-1]);
  double v = rxSplineCov(t, k, is_locf, op, indSample);
  if (!isSameTimeOp(v, *p)) ind->cacheME = 0;
  *p = v;
}

// Is sorted position i a data record?  etTrans() marks the others
// (RX_NOT_DATA); records pushed while solving are not data records either.
static inline bool rxIsDataRec(const rx_solving_options_ind *ind, int i) {
  int raw = ind->ix[i];
  return raw >= 0 && raw < ind->n_all_times_orig &&
    (ind->pkSkip == NULL || !(ind->pkSkip[raw] & RX_NOT_DATA));
}

// The k-th data record met from position i (included) in steps of step; -1
static inline int rxDataRecFrom(const rx_solving_options_ind *ind, int i, int step, int k) {
  for (; i >= 0 && i < ind->n_all_times; i += step) {
    if (rxIsDataRec(ind, i) && --k == 0) return i;
  }
  return -1;
}

// The position lag()/lead() (idx0 = ind->idx -/+ k), first() (NA_INTEGER) and
// last() (INT_MAX) read, counting data records only; -1 when there is none.
// An added record (say an infusion stop) stands for the next data record.
static inline int rxLagRec(const rx_solving_options_ind *ind, int idx0) {
  int n = ind->n_all_times;
  if (idx0 == NA_INTEGER) return rxDataRecFrom(ind, 0, 1, 1);
  if (idx0 == INT_MAX) return rxDataRecFrom(ind, n - 1, -1, 1);
  int k = idx0 - ind->idx;
  int cur = rxDataRecFrom(ind, ind->idx < 0 ? 0 : ind->idx, 1, 1);
  if (cur < 0) cur = n;
  if (k == 0) return cur < n ? cur : -1;
  int step = k > 0 ? 1 : -1;
  return rxDataRecFrom(ind, cur + step, step, abs(k));
}

// getParCov first(parNo, idx=NA) last(parNo, idx=INT_MAX); parNo = -1 is time
extern "C" double _getParCov(unsigned int id, rx_solve *rx, int parNo, int idx0){
  rx_solving_options_ind *ind;
  ind = &(rx->subjects[id]);
  rx_solving_options *op = rx->op;
  int j = rxLagRec(ind, idx0);
  if (j < 0) return NA_REAL; // before the first or after the last record
  if (parNo < 0) return getAllTimes(ind, ind->ix[j]);
  if (op->do_par_cov){
    for (int k = op->ncov; k--;){
      if (op->par_cov[k] == parNo+1){
        double *y = ind->cov_ptr + ind->n_all_times_orig*k;
        return rxCovRec(y, ind->ix[j], ind->n_all_times_orig);
      }
    }
  }
  return ind->par_ptr[parNo];
}

// The time PK-type statements read with rxControl(nonmem = TRUE)
// (rxode2#1429): the time of the first data record at or after `t`, starting
// from the record that ends the interval being integrated (ind->idx), since a
// solver may step past it.  Records that are not data records are skipped,
// like NONMEM's non-event doses: addl repeats and the records a dose expands
// to (ind->pkSkip, from etTrans()), doses pushed at run time and lagged doses.
extern "C" double _rxPkTime(double t, unsigned int id, rx_solve *rx) {
  if (!rx->nonmem) return t;
  rx_solving_options *op = rx->op;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  if (ind->idx < 0 || ind->timeThread == NULL) return t;
  double t0 = t - ind->curShift;
  for (int j = ind->idx; j < ind->n_all_times; ++j) {
    int raw = ind->ix[j];
    if (raw < 0 || raw >= ind->n_all_times_orig) continue;
    if (ind->pkSkip != NULL && rxPkSkipVal(ind, raw)) continue;
    double tj = ind->timeThread[raw];
    if (tj < t0 && !isSameTimeOp(tj, t0)) continue;
    if (isDose(getEvid(ind, raw)) && !isSameTime(tj, ind->all_times[raw])) continue;
    return tj + ind->curShift;
  }
  return t;
}

// The addl repeat dose whose f()/alag()/rate()/dur() is being evaluated at `t0`, or
// -1.  ind->idx is an ix position while events are handled, but the record
// itself in updateDur()/updateRate().
static inline int rxAddlRepDose(rx_solving_options *op, rx_solving_options_ind *ind,
                                double t0) {
  if (ind->pkSkip == NULL || ind->idx < 0) return -1;
  int n = ind->n_all_times_orig;
  int cand[2] = {(ind->ix != NULL && ind->idx < ind->n_all_times) ?
                 ind->ix[ind->idx] : -1, ind->idx};
  for (int k = 0; k < 2; ++k) {
    int c = cand[k];
    if (c < 0 || c >= n || rxPkSkipVal(ind, c) < 2) continue;
    if (isSameTimeOp(t0, ind->all_times[c]) ||
        (ind->timeThread != NULL && isSameTimeOp(t0, ind->timeThread[c]))) {
      return c;
    }
  }
  return -1;
}

// The time f(), rate() and dur() read with rxControl(nonmem = TRUE)
// (rxode2#1583): for an addl repeat dose, the time of the first data record
// at or after it (the record that ends its interval, as NONMEM evaluates F1,
// R1 and D1); otherwise `t`.
extern "C" double _rxDoseTime(double t, unsigned int id, rx_solve *rx) {
  if (!rx->nonmem) return t;
  rx_solving_options *op = rx->op;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  double t0 = t - ind->curShift;
  int c = rxAddlRepDose(op, ind, t0);
  if (c < 0) return t;
  double tc = ind->all_times[c];
  int j = c;
  while (j > 0 && isSameTimeOp(ind->all_times[j-1], tc)) j--;
  for (; j < ind->n_all_times_orig; ++j) {
    if (rxPkSkipVal(ind, j)) continue;
    double tj = ind->all_times[j];
    if (tj < tc && !isSameTimeOp(tj, tc)) continue;
    return tj + ind->curShift;
  }
  return t;
}

// The time alag() reads with rxControl(nonmem = TRUE) (rxode2#1583): for an
// addl repeat dose, the time of the dose record it repeats (as NONMEM
// evaluates ALAG1); otherwise `t`.
extern "C" double _rxLagTime(double t, unsigned int id, rx_solve *rx) {
  if (!rx->nonmem) return t;
  rx_solving_options *op = rx->op;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  int c = rxAddlRepDose(op, ind, t - ind->curShift);
  if (c < 0 || rxPkSkipVal(ind, c) <= 2) return t;
  return ind->all_times[c - (rxPkSkipVal(ind, c) - 2)] + ind->curShift;
}

static inline bool rxParRead(int p, const unsigned char *rd, int nrd) {
  return p < nrd && (rd == NULL || rd[p]);
}

// getTime() decodes the evid of the record it looks up into
// ind->wh/cmt/wh100/whI/wh0.  Looking up neighbouring records while
// interpolating a covariate must not clobber the event being handled.
struct RxSaveWh {
  rx_solving_options_ind *ind;
  int wh, cmt, wh100, whI, wh0;
  RxSaveWh(rx_solving_options_ind *i) : ind(i), wh(i->wh), cmt(i->cmt),
                                         wh100(i->wh100), whI(i->whI), wh0(i->wh0) {}
  ~RxSaveWh() {
    ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
  }
};

// The sorted record _update_par_ptr() reads record-based covariates at: idxIn,
// an extra dose's nearest record, clamped to the subject's records
static int rxParPtrIdxOut(rx_solving_options_ind *ind, rx_solving_options *op,
                          int idxIn) {
  int idx = idxIn;
  // handle extra dose, and out of bounds idx values
  if (idx < 0 && ind->extraDoseN[0] > 0) {
    // extra dose time, find the closest index
    // an extra dose's time is already lagged: read it as stored (getTime() would
    // evaluate alag() again, which calls back here and never ends, and has no
    // start record for a pushed infusion stop)
    double v = getAllTimes(ind, idxIn);
    int i, j, ij, n = ind->n_all_times;
    i = 0;
    j = n - 1;
    if (v < rxRecMatchTime(ind, i)) {
      idx = i;
    } else if (v > rxRecMatchTime(ind, j)) {
      idx = j;
    } else {
      /* find the correct interval by bisection */
      while(i < j - 1) { /* T(i) <= v <= T(j) */
        ij = (i + j)/2; /* i+1 <= ij <= j-1 */
        if (v < rxRecMatchTime(ind, ij)) {
          j = ij;
        } else  {
          i = ij;
        }
      }
      // Pick best match
      if (isSameTimeOp(v, rxRecMatchTime(ind, j))) {
        idx = j;
      } else if (isSameTimeOp(v, rxRecMatchTime(ind, i))) {
        idx = i;
      } else if (op->instant_backward == 0) {
        // use instant_backward to change the idx too; it does not
        // change based on covariate
        // backward=0=locf
        // backward=1=nocb
        // nocb
        idx = j;
      }  else {
        // locf
        idx = i;
      }
    }
  }
  if (idx >= ind->n_all_times) {
    idx = ind->n_all_times-1;
  } else if (idx < 0) {
    idx = 0;
  }
  return idx;
}

static inline int rxParPtrIdx(rx_solving_options_ind *ind, rx_solving_options *op,
                              int idxIn) {
  if (idxIn >= 0 && idxIn < ind->n_all_times) return idxIn;
  return rxParPtrIdxOut(ind, op, idxIn);
}

// Covariate k holds one value, and no NA, in every record of the subject: any
// interpolation of it reads that value, so no search is needed.  Scanned on
// first use per subject initialization.  Not the _CMT covariate, which can be
// rewritten while solving (rx2api.c), nor a resampled one.
static inline bool rxCovSame(rx_solving_options_ind *ind, rx_solving_options *op,
                             rx_solve *rx, int k) {
  if (k >= 64 || rx->sample || k == op->cmtCov) return false;
  unsigned long long b = 1ULL << k;
  if (!(ind->covSeen & b)) {
    int n = ind->n_all_times_orig;
    const double *y = ind->cov_ptr + (size_t)n * k;
    bool same = n > 0 && !ISNAN(y[0]);
    for (int i = 1; same && i < n; i++) same = y[i] == y[0];
    ind->covSeen |= b;
    if (same) ind->covSame |= b;
  }
  return (ind->covSame & b) != 0;
}

// Set covariate k (parameter p) from its one value.  The matrix-exponential
// cache is dropped where the full read drops it: at the first record, at
// records without a value of their own, and when the value changes.
static inline void rxSetSameCov(rx_solving_options_ind *ind, int k, int p, int idx) {
  double v = ind->cov_ptr[(size_t)ind->n_all_times_orig * k];
  if (ind->par_ptr[p] != v || idx == 0 || ind->lagParent > 0 || ind->recCovPos > 0 ||
      _rxNaCovNoValue || rxPushedRec(ind->ix, idx, ind->n_all_times_orig)) {
    ind->cacheME = 0;
  }
  ind->par_ptr[p] = v;
}

// The number of covariates read, or -1 when one of them needs a search
// (spline interpolation, or more than one value in the subject's records)
static inline int rxSameCovsRead(rx_solving_options_ind *ind, rx_solving_options *op,
                                 rx_solve *rx, const unsigned char *rd, int nrd) {
  int nread = 0;
  for (int k = op->ncov; k--;) {
    if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) {
      int is_locf = op->par_cov_interp[k];
      if (is_locf == -1) is_locf = op->is_locf;
      if (rxIsSplineInterp(is_locf) || !rxCovSame(ind, op, rx, k)) return -1;
      nread++;
    }
  }
  return nread;
}

// A call that needs no search: no covariate read, or every one read holds one
// value in the subject's records.  Sets them and returns true; nothing else is
// touched, so a model whose covariates are constant per subject pays for this
// alone.
static inline bool rxUpdateSame(unsigned int id, rx_solve *rx, int idx,
                                const unsigned char *rd, int nrd) {
  if (rx == NULL || rx->sample) return false;
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov) return true;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  if (ind->_update_par_ptr_in) return true;
  if (idx < 0 || idx >= ind->n_all_times) return false;
  int nread = rxSameCovsRead(ind, op, rx, rd, nrd);
  if (nread < 0) return false;
  if (nread == 0) return true;
  for (int k = op->ncov; k--;) {
    if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) {
      rxSetSameCov(ind, k, op->par_cov[k]-1, idx);
    }
  }
  if (rd != NULL) {
    ind->covSetRd = rd;
    ind->covSetNrd = nrd;
  }
  return true;
}

// The call after rxUpdateSame() set this read set (rd) from one-valued covariates: rxSetSameCov() would write the
// same values and leave cacheME alone unless the record is the first, pushed, lagged, or without a value of its own
static inline bool rxUpdateAgain(unsigned int id, rx_solve *rx, int idx, const unsigned char *rd, int nrd) {
  if (rd == NULL || rx == NULL) return false;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  return ind->covSetRd == rd && ind->covSetNrd == nrd && idx > 0 && idx < ind->n_all_times &&
    ind->lagParent <= 0 && ind->recCovPos <= 0 && !_rxNaCovNoValue &&
    !rxPushedRec(ind->ix, idx, ind->n_all_times_orig);
}

// The record interval cache of _update_par_ptr(): covariate values read at a
// time strictly inside the interval (t0, t1) between sorted records i and i + 1
// are constant (locf, nocb, midpoint) or linear in t, whatever the call, so
// they are kept for the interval instead of searched and filtered per call.
// Per thread (a subject is solved on one thread), for the first 32
// covariates: mask = set, lin = linear (the values at its two ends,
// v[state][k] = {y0, y1, t0, t1}), else a constant (v[state][k][0]), each for
// the read state 0 or 1 (inside a solver step or not).  It belongs to the
// subject `owner` of solve `gen` (rx->subjConstGen) since its initialization
// `epoch` (ind->subjConstEpoch) and restore `rgen`; anything else drops it, as
// does a change of the interval or its records.
struct rxCovCacheT {
  const rx_solving_options_ind *owner;
  int gen, epoch, rgen;
  int key, idx, i, n, ix0, ix1, state;
  unsigned int mask[2], lin[2];
  double t0, t1;
  double v[2][32][4];
};
static_assert(std::is_trivially_destructible<rxCovCacheT>::value,
              "a thread_local must not have a destructor (MinGW, #2483)");
static thread_local rxCovCacheT rxCovCacheTls;
// bumped when a solve is restored (rxSerialize), whose subjects restart their epochs
static int rxCovCacheRgen = 0;
extern "C" void rxCovCacheInvalidate(void) {
  rxCovCacheRgen++;
}

// rxode2's tests compare a solve with the cache off (on = FALSE) to one with it on
static int rxCovCacheOn = 1;
extern "C" SEXP _rxode2_rxCovCacheOn_(SEXP on) {
  int prev = rxCovCacheOn;
  rxCovCacheOn = Rf_asLogical(on) == TRUE ? 1 : 0;
  return Rf_ScalarLogical(prev);
}

// Whether the cache applies to this call (the solve's own sorted times, no
// sampled covariates, not a lagged dose's read)
static inline bool rxCovCacheUsable(rx_solving_options_ind *ind, int idx) {
  return rxCovCacheOn && ind->timeThread != NULL && ind->lagParent <= 0 && ind->inLhs == 0 && ind->isIni == 0 &&
    !_rxNaCovNoValue && idx >= 1 && idx < ind->n_all_times;
}

// t is strictly inside (tp, ti), by every measure of the same time
static inline bool rxCovCacheIn(rx_solving_options *op, double t, double tp, double ti) {
  return t > tp && t < ti && !isSameTimeOp(t, tp) && !isSameTimeOp(t, ti) &&
    !isSameTime(t, tp) && !isSameTime(t, ti);
}

// The sorted record whose interval to the next one holds t strictly inside, or -1
static int rxCovCacheFind(rx_solving_options_ind *ind, rx_solving_options *op, double t) {
  int lo = 0, hi = ind->n_all_times - 1;
  if (t < rxRecMatchTime(ind, lo) || t > rxRecMatchTime(ind, hi)) return -1;
  while (hi - lo > 1) {
    int mid = (lo + hi) / 2;
    if (t < rxRecMatchTime(ind, mid)) hi = mid; else lo = mid;
  }
  return rxCovCacheIn(op, t, rxRecMatchTime(ind, lo), rxRecMatchTime(ind, hi)) ? lo : -1;
}

static inline bool rxCovCacheSame(const rxCovCacheT *C, rx_solving_options_ind *ind, int idx,
                                  int i, double tp, double ti) {
  return C->key == 1 && C->idx == idx && C->i == i && C->n == ind->n_all_times &&
    C->ix0 == ind->ix[i] && C->ix1 == ind->ix[i + 1] && C->t0 == tp && C->t1 == ti;
}

// The thread's cache opened on the interval holding t (the last one when t is
// still inside it), for the record idx the covariates are read at; NULL when
// it does not apply
static rxCovCacheT *rxCovCacheOpen(rx_solving_options_ind *ind, rx_solving_options *op,
                                   rx_solve *rx, int idx, double t) {
  if (!rxCovCacheUsable(ind, idx)) return NULL;
  rxCovCacheT *C = &rxCovCacheTls;
  if (C->owner != ind || C->gen != rx->subjConstGen || C->epoch != ind->subjConstEpoch ||
      C->rgen != rxCovCacheRgen) {
    C->key = 0;
  }
  int i = C->key == 1 ? C->i : -1;
  if (i < 0 || i >= ind->n_all_times - 1 ||
      !rxCovCacheIn(op, t, rxRecMatchTime(ind, i), rxRecMatchTime(ind, i + 1))) {
    i = rxCovCacheFind(ind, op, t);
    if (i < 0) return NULL;
  }
  double tp = rxRecMatchTime(ind, i), ti = rxRecMatchTime(ind, i + 1);
  if (!rxCovCacheSame(C, ind, idx, i, tp, ti)) {
    C->owner = ind; C->gen = rx->subjConstGen; C->epoch = ind->subjConstEpoch; C->rgen = rxCovCacheRgen;
    C->key = 1; C->idx = idx; C->i = i; C->n = ind->n_all_times;
    C->ix0 = ind->ix[i]; C->ix1 = ind->ix[i + 1];
    C->t0 = tp; C->t1 = ti;
    C->mask[0] = C->mask[1] = C->lin[0] = C->lin[1] = 0;
  }
  // addl repeats and NA records are read differently inside a solver step
  C->state = rxCovInStep(ind, op) ? 1 : 0;
  return C;
}

// The cached value of covariate k at t, inside the open interval
static inline double rxCovCacheGet(const rxCovCacheT *C, int k, double t) {
  const double *c = C->v[C->state][k];
  if (!(C->lin[C->state] & (1u << k))) return c[0];
  return c[0] + (c[1] - c[0]) * ((t - c[2])/(c[3] - c[2]));
}

// Covariate k of this call from the open interval cache C (NULL: none) when it
// is there
static inline bool rxCovCacheHit(const rxCovCacheT *C, rx_solving_options *op,
                                 int k, double t, double *v) {
  if (C == NULL || k >= 32 || k == op->cmtCov || !(C->mask[C->state] & (1u << k))) {
    return false;
  }
  *v = rxCovCacheGet(C, k, t);
  return true;
}

// Keep covariate k, read at t inside the open interval as v.  A linear
// covariate keeps the two records it interpolates between (rxApproxLinear()).
static void rxCovCachePut(rxCovCacheT *C, rx_solving_options_ind *ind, rx_solving_options *op,
                          double *y, int k, int is_locf, double v) {
  if (k >= 32 || k == op->cmtCov) return;
  int s = C->state;
  double *c = C->v[s][k];
  unsigned int b = 1u << k;
  C->mask[s] |= b;
  C->lin[s] &= ~b;
  c[0] = v;
  if (is_locf != 0) return;
  const int *ix = ind->ix;
  int n = ind->n_all_times, nOrig = ind->n_all_times_orig;
  int idxLow = C->i, idxHi = C->i + 1;
  double vi = getValue(idxLow, y, 0, ix, n, nOrig, op, -2, &idxLow);
  double vj = getValue(idxHi, y, 0, ix, n, nOrig, op, 2, &idxHi);
  double ti = rxRecMatchTime(ind, idxLow), tj = rxRecMatchTime(ind, idxHi);
  if (idxLow == idxHi || isSameTime(ti, tj)) {
    c[0] = vi;
    return;
  }
  c[0] = vi; c[1] = vj; c[2] = ti; c[3] = tj;
  C->lin[s] |= b;
}

// Whether sorted record i is an mtime() record (evid 10-99).  Its row holds no
// covariate value, and its place in data order (time 0) says nothing about
// when it happens.
static inline bool rxMtimeRec(rx_solving_options_ind *ind, int i) {
  if (i < 0 || i >= ind->n_all_times || rxPushedRec(ind->ix, i, ind->n_all_times_orig)) return false;
  int evid = ind->evid[ind->ix[i]];
  return evid >= 10 && evid <= 99;
}

// The record with a value of covariate y at the time of the mtime() record at
// sorted position i; of several the last, or with nocb the first, whose value
// the interval up to that time has.  -1 when there is none, and the covariate
// is then read by time, across the mtime() record
static int rxMtimeTieRec(rx_solving_options_ind *ind, rx_solving_options *op,
                         const double *y, int is_locf, int i) {
  double ti = rxRecMatchTime(ind, i);
  int lo = i, hi = i;
  while (lo > 0 && isSameTimeOp(rxRecMatchTime(ind, lo - 1), ti)) lo--;
  while (hi < ind->n_all_times - 1 && isSameTimeOp(rxRecMatchTime(ind, hi + 1), ti)) hi++;
  bool nocb = is_locf == 2;
  for (int j = nocb ? lo : hi; j >= lo && j <= hi; j += nocb ? 1 : -1) {
    if (!rxIsNA(rxCovRec(const_cast<double*>(y), ind->ix[j], ind->n_all_times_orig))) return j;
  }
  return -1;
}

// Whether covariate y has no value of its own at sorted record *idx, where
// _update_par_ptr() reads it (rxNoValueRec()).  An mtime() record reads the
// data record at its time (*idx moves there), and without one has no value of
// its own either.  *naNo interpolates across every record without a value.
static inline bool rxSampleNoValue(rx_solving_options_ind *ind, rx_solve *rx, const double *y,
                                   int is_locf, int *idx, const int *addl, bool *naNo) {
  if (rx->nMtime > 0 && rxMtimeRec(ind, *idx)) {
    *naNo = true;
    int tie = rxMtimeTieRec(ind, rx->op, y, is_locf, *idx);
    if (tie < 0) return true;
    *idx = tie;
  }
  return rxNoValueRec(y, rxTteDvs(ind), ind->ix, *idx, ind->n_all_times_orig, addl, *naNo);
}

// Whether sorted record pos is the stop of an infusion, modeled or with its
// rate or duration in the data
static inline bool rxStopRec(rx_solving_options_ind *ind, int pos) {
  if (rxModelStopRec(ind, pos)) return true;
  if (pos < 0 || pos >= ind->n_all_times) return false;
  int raw = ind->ix[pos];
  if (raw < 0 || raw >= ind->n_all_times_orig || !isDose(ind->evid[raw])) return false;
  int wh, cmt, wh100, whI, wh0;
  getWh(ind->evid[raw], &wh, &cmt, &wh100, &whI, &wh0);
  return (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) && getDose(ind, raw) < 0;
}

// Whether alag() has moved sorted record pos away from its data time
static inline bool rxMovedRec(rx_solving_options_ind *ind, rx_solving_options *op,
                              int pos) {
  // only a dose record moves, and the check below may evaluate alag()
  if (pos < 0 || pos >= ind->n_all_times || !isDose(ind->evid[ind->ix[pos]])) return false;
  return !isSameTimeOp(getAllTimes(ind, ind->ix[pos]), rxRecMatchTime(ind, pos));
}

// Whether calc_lhs (_rxFlag 11, as _update_par_ptr() was called) reads at a
// record that does not stand at a data time of its own: the stop of an
// infusion, or a record alag() has moved (a dose's arrival).  These are read as
// rxStopCov() says.
static inline bool rxLhsAdded(bool lhs, rx_solving_options_ind *ind,
                              rx_solving_options *op, int pos) {
  return lhs && rxIsNA(ind->ssTime) && (rxStopRec(ind, pos) || rxMovedRec(ind, op, pos));
}

// Whether the added record at sorted position pos reads the data records: one a
// lag has moved unless addlKeepsCov carries its covariates there, or a stop
// without a value of covariate y of its own
static inline bool rxAddedReadsData(rx_solving_options_ind *ind, rx_solving_options *op,
                                    int pos, double *y) {
  if (!(ind->rx ? ind->rx : &rx_global)->addlKeepsCov && rxMovedRec(ind, op, pos)) return true;
  return rxStopRec(ind, pos) && rxIsNA(rxCovRec(y, ind->ix[pos], ind->n_all_times_orig));
}

// The sorted position of the data record at time t that runs before the added
// record at sorted position pos, or -1; with y, a record with a value of it.
// Only data times are looked at: a record lagged away from t sorts after the
// stop, and alag() and f() are not evaluated.
static int rxStopTieRec(rx_solving_options_ind *ind, rx_solving_options *op, int pos, double t,
                        const double *y) {
  for (int j = pos - 1; j >= 0; --j) {
    int raw = ind->ix[j];
    if (raw >= ind->n_all_times_orig || rxStopRec(ind, j) || rxMtimeRec(ind, j)) continue;
    double tj = getAllTimes(ind, raw);
    if (isSameTimeOp(tj, t)) {
      if (y == NULL || !rxIsNA(y[raw])) return j;
    } else if (tj < t && (ind->evid[raw] == 0 || ind->evid[raw] == 2)) {
      break; // an observation runs at its own time: all before it ran before t
    }
  }
  return -1;
}

// The nearest record from sorted position pos in steps of step that has a value
// of covariate y of its own (a stop's row is not looked at); -1
static int rxStopValueRec(rx_solving_options_ind *ind, const double *y, int pos, int step) {
  for (int j = pos + step; j >= 0 && j < ind->n_all_times; j += step) {
    if (!rxStopRec(ind, j) && !rxMtimeRec(ind, j) &&
        !rxIsNA(rxCovRec(const_cast<double*>(y), ind->ix[j], ind->n_all_times_orig))) return j;
  }
  return -1;
}

// rxStopCov() with addlKeepsCov: a dose or repeat a lag moved keeps its
// covariates, so the records are read where they are sorted
static double rxStopCovSorted(double t, int is_locf, int pos, rx_solving_options *op,
                              rx_solving_options_ind *ind, const double *y) {
  int lo = rxStopValueRec(ind, y, pos, -1), hi = rxStopValueRec(ind, y, pos, 1);
  if (lo < 0) return hi < 0 ? NA_REAL : y[ind->ix[hi]];
  double vlo = y[ind->ix[lo]], tlo = rxRecMatchTime(ind, lo);
  if (hi < 0 || (is_locf != 2 && isSameTimeOp(tlo, t))) return vlo;
  double vhi = y[ind->ix[hi]], thi = rxRecMatchTime(ind, hi);
  if (is_locf == 2) return vhi;
  if (is_locf == 1) return vlo;
  if (is_locf == 3) return 0.5 * (vlo + vhi);
  return isSameTimeOp(tlo, thi) ? vlo : vlo + (vhi - vlo) * ((t - tlo) / (thi - tlo));
}

// Covariate k as calc_lhs reads it at an added record (rxLhsAdded()), sorted
// position pos at time t.  A linear covariate has one value there.  After a data
// record at t a locf or midpoint one has that record's value; otherwise it, as
// a nocb one, has that of the interval the record ends (at a subject's first
// time, of the first record).  A resampled covariate has the donor's value, at
// t or in that interval as for the subject's own records.
static inline double rxStopCov(double t, int k, int is_locf, int pos, rx_solving_options *op,
                               rx_solving_options_ind *ind, rx_solving_options_ind *indSample,
                               const int *addl, bool naNo) {
  if (indSample == ind && (ind->rx ? ind->rx : &rx_global)->addlKeepsCov) {
    return rxStopCovSorted(t, is_locf, pos, op, ind, ind->cov_ptr + ind->n_all_times_orig*k);
  }
  if (is_locf != 0) {
    const double *y = indSample == ind ? ind->cov_ptr + ind->n_all_times_orig*k : NULL;
    int j = is_locf == 2 ? -1 : rxStopTieRec(ind, op, pos, t, y);
    if (j >= 0 && y != NULL) return y[ind->ix[j]];
    if (j < 0) {
      double prev = rxCovDataTimeSide(t, -1, op, indSample);
      t = prev < t ? 0.5 * (prev + t) : R_NegInf;
    }
  }
  return rxApproxCovData(t, k, is_locf, op, indSample, addl, naNo);
}

// Covariate k resampled from subject indSample at sorted record idx and time t.
// The donor's data times can fall inside an interval, so an adjoint method
// keeps reading at t (not rxAdjStepCovTime()).
static inline double rxSampledCov(bool lhs, double t, int k, int is_locf, int idx,
                                  rx_solving_options *op, rx_solving_options_ind *ind,
                                  rx_solving_options_ind *indSample) {
  int side = rxStepCovSide(t, is_locf, idx, ind, op);
  if (side != 0) return rxApproxCovDataSide(t, k, is_locf, side, op, indSample);
  const int *addl = rxAddlNoValue(ind, op, indSample);
  bool naNo = rxNaNoValue(is_locf, ind, op);
  if (rxLhsAdded(lhs, ind, op, idx)) {
    return rxStopCov(t, k, is_locf, idx, op, ind, indSample, addl, naNo);
  }
  return rxApproxCovData(t, k, is_locf, op, indSample, addl, naNo);
}

// rd/nrd: only the covariates at parameter positions p < nrd with rd[p] != 0
// (rd NULL: every p < nrd); a compiled dydt/jac passes the parameters it reads
static void _update_par_ptr(double tt, unsigned int id, rx_solve *rx, int idxIn,
                            const unsigned char *rd, int nrd) {
  if (rx == NULL) (Rf_errorcall)(R_NilValue, _("solve data is not loaded"));
  rx_solving_options_ind *ind, *indSample;
  ind = &(rx->subjects[id]);
  // return before anything else for models without covariates
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov) return;
  if (ind->_update_par_ptr_in) return;
  // read before any record time: getTime() of a dose sets _rxFlag
  const bool lhs = ind->_rxFlag == 11;
  double t = 0.0;
  if (!rxIsNA(ind->ssTime)) {
    t = ind->ssTime;
  } else {
    t = tt;
  }
  RxSaveWh _saveWh(ind);
  int idx = rxParPtrIdx(ind, op, idxIn);
  ind->_update_par_ptr_in = 1;
  // a resampled covariate draws its subject at first use: keep that order
  if (rx->sample) { rd = NULL; nrd = INT_MAX; }
  if (rxIsNA(t)) {
    // functional lag, rate, duration, mtime
    // Update all covariate parameters
    int k, idxSample;
    int ncov = op->ncov;
    indSample = ind;
    if (op->do_par_cov) {
      for (k = ncov; k--;) {
        if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) {
          int is_locf = op->par_cov_interp[k];
          if (is_locf == -1) is_locf = op->is_locf;
          if (rxIsSplineInterp(is_locf)) {
            // smooth in time: read at the data time of record idx
            rxSetSplineCov(getAllTimes(ind, ind->ix[idx]), k, is_locf, op, ind,
                           (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) ?
                           rxCovSampleInd(ind, rx, k) : ind);
            continue;
          }
          if (rxCovSame(ind, op, rx, k)) {
            rxSetSameCov(ind, k, op->par_cov[k]-1, idx);
            continue;
          }
          if (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) {
            // Get or sample id from overall ids
            indSample = rxCovSampleInd(ind, rx, k);
            // the sampled subject at the data time of this subject's record idx
            ind->par_ptr[op->par_cov[k]-1] =
              rxApproxCovData(getAllTimes(ind, ind->ix[idx]), k, is_locf, op, indSample);
            ind->cacheME=0;
            continue;
          } else {
            indSample = ind;
            idxSample = idx;
          }
          // an addl repeat's alag() reads a nocb covariate at the dose
          // record it repeats, as NONMEM's ALAG1 does (see getLag())
          if (is_locf == 2 && ind->lagParent > 0) idxSample = ind->lagParent - 1;
          // cov_ptr is laid out by the data records (n_all_times_orig)
          double *y = indSample->cov_ptr + indSample->n_all_times_orig*k;
          if (rxPushedRec(ind->ix, idxSample, ind->n_all_times_orig)) {
            ind->par_ptr[op->par_cov[k]-1] =
              rxApproxCovData(getAllTimes(ind, ind->ix[idx]), k, is_locf, op, ind);
            ind->cacheME=0;
            continue;
          }
          if (rxNoValueRec(y, rxTteDvs(ind), ind->ix, idx, ind->n_all_times_orig)) {
            // a tte() record: interpolate on the sorted timeline at its time
            double _t = ind->fns && ind->fns->gettime ? ind->fns->gettime(ind->ix[idx], ind) :
              getTime(ind->ix[idx], ind);
            ind->par_ptr[op->par_cov[k]-1] = rxApproxCov(_t, y, is_locf, op, ind);
            ind->cacheME=0;
            continue;
          }
          // alag(), rate(), dur() and mtime() read at the record's data time,
          // so a missing value is filled in record order even with
          // addlKeepsCov: the same fill sortInd() gave it, wherever a lag has
          // moved the record when refreshLagTimesIfNeeded() reads it again
          // (#2553)
          double v = rxRecRead(idxSample, y, is_locf, indSample, op, 0);
          ind->par_ptr[op->par_cov[k]-1] = v;
          // idxSample is the dose record's position for a repeat's alag(),
          // which can be 0 when idx is not
          if (idx == 0 || idxSample == 0 ||
              !isSameTimeOp(v, rxRecRead(idxSample - 1, y, is_locf, indSample, op, 0))) {
            ind->cacheME=0;
          }
        }
      }
    }
  } else {
    // Update all covariate parameters
    int k, idxSample;
    int ncov = op->ncov;
    if (op->do_par_cov) {
      rxCovCacheT *cc = rx->sample ? NULL : rxCovCacheOpen(ind, op, rx, idx, t);
      for (k = ncov; k--;) {
        if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) {
          int is_locf = op->par_cov_interp[k];
          if (is_locf == -1) is_locf = op->is_locf;
          if (rxIsSplineInterp(is_locf)) {
            // smooth in time; a given record's covariates are read at its data time
            double tS = t;
            if (ind->recCovPos > 0 && rxRecCovRow(ind, ind->recCovPos - 1) >= 0) {
              tS = getAllTimes(ind, rxRecCovRow(ind, ind->recCovPos - 1));
            }
            rxSetSplineCov(tS, k, is_locf, op, ind,
                           (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) ?
                           rxCovSampleInd(ind, rx, k) : ind);
            continue;
          }
          if (rxCovSame(ind, op, rx, k)) {
            rxSetSameCov(ind, k, op->par_cov[k]-1, idx);
            continue;
          }
          if (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) {
            // Get or sample id from overall ids
            indSample = rxCovSampleInd(ind, rx, k);
            // Use the same methodology as approxfun.  Don't need to reset ME
            // because solver doesn't use the times in-between.
            ind->par_ptr[op->par_cov[k]-1] =
              rxSampledCov(lhs, t, k, is_locf, idx, op, ind, indSample);
            continue;
          } else {
            indSample = ind;
            idxSample = idx;
          }
          double *par_ptr = ind->par_ptr;
          //double *all_times = indSample->all_times;
          // cov_ptr is laid out by the data records (n_all_times_orig)
          double *y = indSample->cov_ptr + indSample->n_all_times_orig*k;
          if (ind->recCovPos > 0 && rxRecCovRow(ind, ind->recCovPos - 1) >= 0) {
            // a given record's covariates, whatever time t is
            // (getAmtAtRecord()), a missing one from its neighbours in record
            // order; a record a dose row expands to reads that row
            par_ptr[op->par_cov[k]-1] =
              rxRecValue(rxRecCovRow(ind, ind->recCovPos - 1), y, is_locf, indSample, op);
            ind->cacheME=0;
            continue;
          }
          double vc;
          if (rxCovCacheHit(cc, op, k, t, &vc)) {
            par_ptr[op->par_cov[k]-1] = vc;
            continue;
          }
          // integrating toward the record, a step covariate at an end of the
          // interval takes the value it has inside it
          double tc = rxMidStepCovTime(rxAdjStepCovTime(t, is_locf, ind, op), is_locf, idxSample, ind, op);
          // calc_lhs at an added record reads the data records (rxStopCov()):
          // an infusion's stop without a value of its own (filling it in record
          // order gives its dose row's), and a record a lag has moved unless
          // addlKeepsCov carries its covariates there.  The solver has its own
          // rules at a stop (rxStepCovSideStop()), which are not for it, also
          // when the stop has a value of its own.
          bool lagTimes = (rx->needSort & needSortAlag) != 0;
          bool lhsAdded = rxLhsAdded(lhs, ind, op, idxSample);
          bool readData = lhsAdded && rxAddedReadsData(ind, op, idxSample, y);
          int side = (!lhsAdded && (is_locf == 1 || is_locf == 2)) ?
            rxStepCovSideStop(tc, is_locf, idxSample, ind, op) : 0;
          if (side != 0) {
            // a pushed record has no value of its own: take the nearest data
            // record on that side
            int j = side < 0 ? idxSample - 1 : idxSample;
            while (j >= 0 && j < ind->n_all_times && rxNoOwnValueRec(ind, j, side)) j += side;
            bool lagData = !rx->addlKeepsCov && (rx->needSort & needSortAlag);
            if (lagData || (j >= 0 && j < ind->n_all_times)) {
              // a lagged dose imputes on the data records' times (#1584), so
              // the interval's value is read on them too
              double vIn = lagData ?
                rxApproxCovDataSide(tc, k, is_locf, side, op, indSample) :
                getValue(j, y, is_locf, indSample, op, 0);
              if (!isSameTimeOp(vIn, par_ptr[op->par_cov[k]-1])) ind->cacheME = 0;
              par_ptr[op->par_cov[k]-1] = vIn;
              continue;
            }
          }
          // a pushed record has no value of its own; interpolate across it
          // inside a step an addl repeat without values of its own is
          // interpolated across too
          const int *addlI = rxAddlNoValue(ind, op);
          bool naNo = rxNaNoValue(is_locf, ind, op);
          bool pushed = rxSampleNoValue(ind, rx, y, is_locf, &idxSample, addlI, &naNo);
          if ((readData || (!rx->addlKeepsCov && lagTimes)) &&
              (pushed || readData || idxSample >= indSample->n_all_times ||
               !isSameTimeOp(tc, getAllTimes(indSample, indSample->ix[idxSample])) ||
               !isSameTimeOp(tc, rxRecMatchTime(indSample, idxSample)) ||
               rxIsNA(rxCovRec(y, indSample->ix[idxSample], indSample->n_all_times_orig)))) {
            // a lagged dose sorts at its arrival; unless addlKeepsCov carries
            // its record's covariates there, away from a record at its own
            // data time impute on the data records' times (#1584).  A record
            // with no value of its own does too: filling it along the sorted
            // records would read a lagged dose at its arrival.
            double v = readData ?
              rxStopCov(tc, k, is_locf, idxSample, op, ind, indSample, addlI, naNo) :
              rxApproxCovData(tc, k, is_locf, op, indSample, addlI, naNo);
            if (!isSameTimeOp(v, par_ptr[op->par_cov[k]-1])) ind->cacheME=0;
            par_ptr[op->par_cov[k]-1] = v;
            continue;
          }
          if (!pushed && idxSample == 0 &&
              isSameTimeOp(tc, rxRecMatchTime(indSample, idxSample))) {
            // y is in record order; a lagged dose can move record 0 off sorted slot 0
            par_ptr[op->par_cov[k]-1] = rxRecRead(0, y, is_locf, indSample, op, rx->addlKeepsCov);
            ind->cacheME=0;
          } else if (!pushed && idxSample > 0 && idxSample < indSample->n_all_times &&
                     isSameTimeOp(tc, rxRecMatchTime(indSample, idxSample))) {
            double v = rxRecRead(idxSample, y, is_locf, indSample, op, rx->addlKeepsCov);
            par_ptr[op->par_cov[k]-1] = v;
            if (!isSameTimeOp(v, rxRecRead(idxSample - 1, y, is_locf, indSample, op, rx->addlKeepsCov))) {
              ind->cacheME=0;
            }
          } else {
            // Use the same methodology as approxfun.
            par_ptr[op->par_cov[k]-1] = rxApproxCov(tc, y, is_locf, op, indSample, addlI,
                                                    idxSample - 1, naNo);
            if (cc != NULL) rxCovCachePut(cc, ind, op, y, k, is_locf, par_ptr[op->par_cov[k]-1]);
            // Don't need to reset ME because solver doesn't use the
            // times in-between.
          }
        }
      }
    }
  }
  ind->_update_par_ptr_in = 0;
}

// d/dt of rx_approxP(v, ...) under linear interpolation: the slope of the
// interval holding v (the one to its right at a record), past NA values as
// rxApproxLinear(); 0 outside the records.
template <typename TimeFn>
static inline double rx_approxSlopeP(double v, double *y, int n, int nOrig, const int *ix,
                                     rx_solving_options *Meth, TimeFn T) {
  if (n < 2 || v < T(0) || v > T(n - 1)) return 0.0;
  int i = 0, j = n - 1, ij;
  while (i < j - 1) {
    ij = (i + j)/2;
    if (v < T(ij)) j = ij; else i = ij;
  }
  int idxLow = i, idxHi = j;
  double vi = getValue(i, y, 0, ix, n, nOrig, Meth, -2, &idxLow);
  double vj = getValue(j, y, 0, ix, n, nOrig, Meth, 2, &idxHi);
  if (idxLow == idxHi) return 0.0;
  double ti = T(idxLow), tj = T(idxHi);
  if (isSameTime(ti, tj)) return 0.0;
  return (vj - vi) / (tj - ti);
}

// rx_approxSlopeP() on rxApproxCovData()'s records and times
static inline double rxCovSlopeData(double tc, int k, rx_solving_options *op,
                                    rx_solving_options_ind *indS) {
  int n = indS->n_all_times_orig;
  double *y = indS->cov_ptr + n*k;
  double *at = indS->all_times;
  int *evid = indS->evid;
  return rx_approxSlopeP(tc, y, n, n, NULL, op, [at, evid](int i) {
    return (i > 0 && (isEvidModeledRateStop(evid[i]) ||
                      isEvidModeledDurationStop(evid[i]))) ? at[i-1] : at[i];
  });
}

// The slope of the subject's own covariate k at sorted record idx, following
// _update_par_ptr()'s branches for a linear covariate.  `arrive`: the slope at a
// lagged dose's arrival, which a lag of 0 puts on the dose record; where the
// records keep their data times, the lag moves the arrival into the interval
// after it, so take that one-sided (right) slope of the data.
static inline double rxCovSlopeOwn(double tc, int k, int idx, rx_solve *rx,
                                   rx_solving_options_ind *ind, bool arrive) {
  rx_solving_options *op = rx->op;
  int nOrig = ind->n_all_times_orig;
  double *y = ind->cov_ptr + nOrig*k;
  // a given record's covariates
  if (ind->recCovPos > 0 && rxRecCovRow(ind, ind->recCovPos - 1) >= 0) return 0.0;
  bool pushed = rxNoValueRec(y, rxTteDvs(ind), ind->ix, idx, nOrig,
                             rxAddlNoValue(ind, op), rxNaNoValue(0, ind, op));
  bool atRec = idx < ind->n_all_times && isSameTimeOp(tc, rxRecMatchTime(ind, idx));
  if (!rx->addlKeepsCov && (rx->needSort & needSortAlag) &&
      (arrive || pushed || !atRec || !isSameTimeOp(tc, getAllTimes(ind, ind->ix[idx])) ||
       rxIsNA(rxCovRec(y, ind->ix[idx], nOrig)))) {
    return rxCovSlopeData(tc, k, op, ind);
  }
  // a record's own value (a lagged dose's record moves with it)
  if (!pushed && atRec) return 0.0;
  return rx_approxSlopeP(tc, y, ind->n_all_times, nOrig, ind->ix, op, [ind](int i) {
    if (_rxNaCovNoValue && getEvid(ind, ind->ix[i]) == 9) return getAllTimes(ind, ind->ix[i]);
    return rxRecMatchTime(ind, i);
  });
}

// Spline / pchip slope as _update_par_ptr() reads the covariate: 0 for a
// given record's covariates (read at its data time)
static inline double rxCovSlopeSpline(double tt, int k, int is_locf, rx_solve *rx,
                                      rx_solving_options_ind *ind) {
  if (ind->recCovPos > 0 && rxRecCovRow(ind, ind->recCovPos - 1) >= 0) return 0.0;
  rx_solving_options *op = rx->op;
  return rxSplineCovSlope(tt, k, is_locf,
                          (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) ?
                          rxCovSampleInd(ind, rx, k) : ind);
}

// d/dt of covariate k (op->par_cov[k]) as _update_par_ptr(tt, id, rx, idxIn)
// sets it: the interval slope where it interpolates linearly in time (the
// same records and times as rxApproxCov() / rxApproxCovData()), the spline /
// pchip derivative, 0 where it reads a record's value, a steady-state time or
// a locf / nocb / midpoint covariate (constant between records).  `arrive`: see
// rxCovSlopeOwn().
static inline double rxCovSlopeK(double tt, unsigned int id, rx_solve *rx, int idxIn, int k,
                                 bool arrive) {
  if (rx == NULL || rx->op == NULL) return 0.0;
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov || k < 0 || k >= op->ncov || !op->par_cov[k] || rxIsNA(tt)) return 0.0;
  int is_locf = op->par_cov_interp[k];
  if (is_locf == -1) is_locf = op->is_locf;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  if (!rxIsNA(ind->ssTime)) return 0.0;
  if (rxIsSplineInterp(is_locf)) return rxCovSlopeSpline(tt, k, is_locf, rx, ind);
  if (is_locf != 0) return 0.0;
  if (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) {
    return rxCovSlopeData(tt, k, op, rxCovSampleInd(ind, rx, k));
  }
  RxSaveWh _saveWh(ind);
  return rxCovSlopeOwn(tt, k, rxParPtrIdx(ind, op, idxIn), rx, ind, arrive);
}

extern "C" double _rxCovSlope(double tt, unsigned int id, rx_solve *rx, int idxIn, int k) {
  return rxCovSlopeK(tt, id, rx, idxIn, k, false);
}

// d^order/dt^order (order 1, 2, 3) of the covariate that is parameter p (the
// _PP index of a generated model), as _update_par_ptr(tt, ...) reads it: 0 when
// p is not a covariate or is read at a record, a step covariate, or order > 1
// of a linear one.  The derivatives of a modeled f() read through a modeled
// alag() carry it (.rxEventSensDerivs()): tt is the arrival, so a lag of 0 takes
// the slope to its right (rxCovSlopeOwn())
extern "C" double _rxCovSlopeP(double tt, unsigned int id, rx_solve *rx, int idxIn, int p,
                               int order) {
  if (rx == NULL || rx->op == NULL) return 0.0;
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov) return 0.0;
  for (int k = 0; k < op->ncov; ++k) {
    if (op->par_cov[k] - 1 != p) continue;
    if (order <= 1) return rxCovSlopeK(tt, id, rx, idxIn, k, true);
    if (rxIsNA(tt)) return 0.0;
    int is_locf = op->par_cov_interp[k];
    if (is_locf == -1) is_locf = op->is_locf;
    if (!rxIsSplineInterp(is_locf)) return 0.0;
    rx_solving_options_ind *ind = &(rx->subjects[id]);
    if (!rxIsNA(ind->ssTime)) return 0.0;
    if (ind->recCovPos > 0 && rxRecCovRow(ind, ind->recCovPos - 1) >= 0) return 0.0;
    return rxSplineCovDn(tt, k, is_locf, order,
                         (rx->sample && rx->par_sample[op->par_cov[k]-1] == 1) ?
                         rxCovSampleInd(ind, rx, k) : ind);
  }
  return 0.0;
}

extern "C" void _update_par_ptr(double tt, unsigned int id, rx_solve *rx, int idxIn) {
  if (rxUpdateSame(id, rx, idxIn, NULL, INT_MAX)) return;
  _update_par_ptr(tt, id, rx, idxIn, NULL, INT_MAX);
}

// The parameters as getAmtAtRecord() reads f() of data record `raw` (with
// ind->idx at its record, as updateDur()/updateRate()/handleInfusionItem() set
// it), for the derivatives of that f() (codegen.c).  Those read it while the
// records are in data order (raw is its sorted position then); during the solve
// a lag has moved them, so the record's sorted position is taken, and its own
// covariates when the dose keeps them (doseKeepsRecordCov())
extern "C" void _rxEsFAtRec(unsigned int id, rx_solve *rx, int raw) {
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  int oIdx = ind->idx, oRec = ind->recCovPos;
  ind->idx = getSortedPosition(ind, raw);
  if (doseKeepsRecordCov(ind)) ind->recCovPos = ind->idx + 1;
  _update_par_ptr(getAllTimes(ind, raw), id, rx, ind->idx);
  ind->idx = oIdx;
  ind->recCovPos = oRec;
}

extern "C" int rxNDydtForceG;
// _update_par_ptr(NA_REAL, ...) as alag() is read: an addl repeat reads its nocb
// covariates at the dose record it repeats (see getLag()).  For the alag() inside
// the event-sensitivity f() rows.
extern "C" double _rxUpdateAtLag(unsigned int id, rx_solve *rx, int idxIn) {
  if (rx == NULL) return NA_REAL;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  // restore the caller's lagParent: rxEsLag() sets it for the lag rows d3F holds
  // after these f() rows, and getLag() (in _rxLagTime()) clears it
  int lp = ind->lagParent, oIdx = ind->idx;
  // a dose a steady state pushed: alag() was read at the record of that dose (_esLagPos())
  int ssRec = oIdx < 0 ? _esSSLagRec(ind) : -1;
  if (ssRec >= 0) idxIn = ind->idx = getSortedPosition(ind, ssRec);
  ind->lagParent = getAddlParentPosition(ind) + 1;
  _update_par_ptr(NA_REAL, id, rx, idxIn);
  ind->lagParent = lp;
  // the t alag() reads: the dose record's time (the f() rows read the arrival); NA off a dose
  double td = getDoseRecordTime(ind, NA_REAL);
  double ret = ISNA(td) ? td : _rxLagTime(td + ind->curShift, id, rx);
  ind->idx = oIdx;
  ind->lagParent = lp;
  return ret;
}

extern "C" void _update_par_ptr_rd(double tt, unsigned int id, rx_solve *rx, int idxIn,
                                   const unsigned char *rd, int nrd) {
  // a registered dydt forcing hook may read any covariate
  if (rxNDydtForceG > 0) { rd = NULL; nrd = INT_MAX; }
  if (rxUpdateAgain(id, rx, idxIn, rd, nrd) || rxUpdateSame(id, rx, idxIn, rd, nrd)) return;
  _update_par_ptr(tt, id, rx, idxIn, rd, nrd);
}

/* void doSort(rx_solving_options_ind *ind); */
extern "C" void sortInd(rx_solving_options_ind *ind);
