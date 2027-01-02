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
  // inside a step a linear or midpoint covariate interpolates across any record
  // without a value of its own (an infusion's stop, a row with NA), see
  // rxNaNoValue()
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

// rxRecMatchTime() of sorted record i.  getTime() is 0 for an internal evid 9
// record; the tte() records made evid 9 after solving keep their own time.
static inline double rxLineTime(rx_solving_options_ind *ind, int i) {
  if (_rxNaCovNoValue && getEvid(ind, ind->ix[i]) == 9) return getAllTimes(ind, ind->ix[i]);
  return rxRecMatchTime(ind, i);
}

// Covariate of this subject at time t, on its (possibly lagged) sorted times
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
                    [id](int i) { return rxLineTime(id, i); }, addl, hint, naNoValue);
}

// The time of data record i: a modeled rate/duration stop's is set while solving,
// so its start's
static inline double rxDataTime(const rx_solving_options_ind *ind, int i) {
  if (i == 0 || ind->evid[i] < 100) return ind->all_times[i];
  return ind->all_times[isEvidModeledRateStop(ind->evid[i]) || isEvidModeledDurationStop(ind->evid[i]) ? i-1 : i];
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
  return rx_approxP(t, y, is_locf, n, n, NULL, rxTteDvs(indSample), op,
                    [indSample](int i) { return rxDataTime(indSample, i); }, addl, -1, naNoValue);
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
static thread_local double rxAdjStepT0 = 0.0, rxAdjStepT1 = 0.0, rxAdjStepTm = 0.0;
extern "C" void rxAdjCovStep(double t0, double t1, double *prev) {
  if (prev != NULL) {
    prev[0] = rxAdjStepT0;
    prev[1] = rxAdjStepT1;
  }
  rxAdjStepT0 = t0;
  rxAdjStepT1 = t1;
  rxAdjStepTm = 0.5 * (t0 + t1);
}
// The same for the stretch [t0, t1] an lsoda-family solver steps in, where no
// step covariate changes (rxLsodaStop): its ends read at tm, inside it
void rxCovStretch(double t0, double t1, double tm) {
  rxAdjStepT0 = t0;
  rxAdjStepT1 = t1;
  rxAdjStepTm = tm;
}
// An adjoint method reads the derivatives of f(), alag(), rate() and dur() at a dose's record from its Jacobian
// companion, a right-hand side: the covariates are those of the record, as the solve reads the modifiers themselves
static inline double rxAdjStepCovTime(double t, int is_locf, rx_solving_options_ind *ind,
                                       rx_solving_options *op) {
  if ((is_locf != 1 && is_locf != 2 && is_locf != 3) || rxAdjStepT0 == rxAdjStepT1 ||
      !rxIsNA(ind->ssTime)) return t;
  if (isSameTimeOp(t, rxAdjStepT0) || isSameTimeOp(t, rxAdjStepT1)) {
    return rxAdjStepTm;
  }
  return t;
}

// The subject whose linCmt() interval is being advanced on this thread (NULL:
// none), set with ind->ssTime, which then holds the interval's middle and not a
// steady-state dose's time
static thread_local const rx_solving_options_ind *rxLinCmtCovInd = NULL;
extern "C" void rxLinCmtCovInterval(const rx_solving_options_ind *ind) {
  rxLinCmtCovInd = ind;
}

// An adjoint evaluates the right-hand side or its Jacobian at a record (rxAdjRhsAt): an added record (the stop of an
// infusion, a dose that a lag moved) has the covariates that the steps next to it have, as calc_lhs reads them there,
// not those of a row.  -1: it reads a dosing modifier there, as the solve does
static thread_local int rxAdjRhsOn = 0;
extern "C" int rxAdjCovRhs(int on) { const int was = rxAdjRhsOn; rxAdjRhsOn = on; return was; }
// ... or the event sensitivities of its solve do (a dose's jump of the tangents)
static inline bool rxAdjEsRhs(const rx_solving_options_ind *ind, const rx_solving_options *op) {
  return rxAdjRhsOn == 0 && op->adjoint && ind->applied != NULL && ind->applied->rhs > 0;
}

// The addl repeats (ind->addlParent) that have no covariate values of their own
// while the model is evaluated inside a step: the solver integrating toward a
// record, a linCmt() interval, or an adjoint method's step (both passes).  At
// the record itself, f(), alag() and the dose read a repeat as addlCovAtTime
// says (NULL), as do the output walk and a steady-state solve.  of: the subject whose records are
// read (a resampled covariate's donor), ind by default.  cvodesadj (221),
// liblsodaadj (202) and abs (208) mark no step in their backward pass, so they
// keep reading the repeat in both passes.
static inline bool rxCovInStep(rx_solving_options_ind *ind, rx_solving_options *op) {
  if (ind->inLhs) return false;
  if (!ISNA(ind->ssTime)) return rxLinCmtCovInd == ind;
  if (rxAdjRhsOn != 0) return rxAdjRhsOn > 0;
  if (op->stiff == 202 || op->stiff == 208 || op->stiff == 221) return false;
  return rxIntegratingToRecord(ind) || (op->stiff >= 200 && rxAdjStepT0 != rxAdjStepT1);
}
static inline const int *rxAddlNoValue(rx_solving_options_ind *ind, rx_solving_options *op,
                                       rx_solving_options_ind *of = NULL) {
  return rxCovInStep(ind, op) ? (of == NULL ? ind : of)->addlParent : NULL;
}

// Whether a linear or midpoint covariate interpolates across every record
// without a value of its own (NA, eg an infusion's stop): inside a step
// (rxCovInStep()), as it already does between records, so the value at such a
// record's time is the one on either side of it rather than a fill from a
// neighboring record.  A lagged dose's stop keeps its data time, which can
// fall inside an interval, even at its middle (#3096).
static inline bool rxNaNoValue(int is_locf, rx_solving_options_ind *ind,
                               rx_solving_options *op) {
  if (is_locf != 0 && is_locf != 3) return false;
  if (rxAdjEsRhs(ind, op)) return !ind->inLhs && ISNA(ind->ssTime);
  return rxCovInStep(ind, op);
}

// The subject's last data time before (side < 0) or first one after
// (side > 0) time t; t itself when there is none on that side
static inline double rxCovDataTimeSide(double t, int side, rx_solving_options *op,
                                       rx_solving_options_ind *indSample) {
  int n = indSample->n_all_times_orig;
  double best = t;
  bool found = false;
  for (int i = 0; i < n; i++) {
    double ti = rxDataTime(indSample, i);
    if (isSameTimeOp(ti, t) || (side < 0 ? ti > t : ti < t)) continue;
    if (!found || (side < 0 ? ti > best : ti < best)) {
      best = ti;
      found = true;
    }
  }
  return best;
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

// How covariate k is interpolated: its own method, else covsInterpolation
static inline int rxCovInterp(rx_solving_options *op, int k) {
  return op->par_cov_interp[k] == -1 ? op->is_locf : op->par_cov_interp[k];
}

static inline void rxSplineCovBuild(rx_solving_options *op, rx_solving_options_ind *ind,
                                    int64_t off, std::vector<double> *w) {
  int n = ind->n_all_times_orig;
  double *at = ind->all_times;
  int *evid = ind->evid;
  for (int k = 0; k < op->ncov; ++k) {
    int is_locf = rxCovInterp(op, k);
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
    if (op->par_cov[k] && rxIsSplineInterp(rxCovInterp(op, k))) return true;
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

// d^n/dt^n of rxSplineCov() (n = 1, 2, 3); 0 outside the knots
static inline double rxSplineCovDn(double t, int k, int is_locf, int n,
                                   rx_solving_options_ind *ind) {
  if (n == 1) return rxSplineCovSlope(t, k, is_locf, ind);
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

// Set covariate k (parameter p) from its one value
static inline void rxSetSameCov(rx_solving_options_ind *ind, int k, int p) {
  ind->par_ptr[p] = ind->cov_ptr[(size_t)ind->n_all_times_orig * k];
}

// The number of covariates read, or -1 when one of them needs a search
// (spline interpolation, or more than one value in the subject's records)
static inline int rxSameCovsRead(rx_solving_options_ind *ind, rx_solving_options *op,
                                 rx_solve *rx, const unsigned char *rd, int nrd) {
  int nread = 0;
  for (int k = op->ncov; k--;) {
    if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) {
      if (rxIsSplineInterp(rxCovInterp(op, k)) || !rxCovSame(ind, op, rx, k)) return -1;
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
      rxSetSameCov(ind, k, op->par_cov[k]-1);
    }
  }
  if (rd != NULL) {
    ind->covSetRd = rd;
    ind->covSetNrd = nrd;
  }
  return true;
}

// The call after rxUpdateSame() set this read set (rd) from one-valued covariates would write the same values
static inline bool rxUpdateAgain(unsigned int id, rx_solve *rx, const unsigned char *rd, int nrd) {
  if (rd == NULL || rx == NULL) return false;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  return ind->covSetRd == rd && ind->covSetNrd == nrd;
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

// Whether calc_lhs (_rxFlag 11, as _update_par_ptr() was called) at time t reads at
// a record that does not stand at a data time of its own: the stop of an infusion,
// or a record alag() has moved (a dose's arrival): rxCovWhereAdded().  The sweep of
// an adjoint method calls it at its steps' times, away from the record.
static inline bool rxLhsAdded(bool lhs, double t, rx_solving_options_ind *ind,
                              rx_solving_options *op, int pos) {
  return lhs && rxIsNA(ind->ssTime) && (rxStopRec(ind, pos) || rxMovedRec(ind, op, pos)) &&
    (rxIsNA(t) || isSameTimeOp(t, rxRecMatchTime(ind, pos)));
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

// Where one call of a model function reads the covariates
struct rxCovCall {
  rx_solve *rx;
  rx_solving_options *op;
  rx_solving_options_ind *ind;
  int idx;        // sorted position of the record the call is for
  double t;       // the time (a steady-state cycle's fixed one, ind->ssTime, when it is set); NA reads at record
                  // idx, also in such a cycle: alag(), rate(), dur(), mtime(), a reset's x(0)
  int given;      // the data record whose values are read whatever t is (ind->recCovPos), or -1
  bool lhs;       // the call is calc_lhs
  bool dataTimes; // a lag moves dose records, but not their covariates (addlKeepsCov = FALSE)
};

static inline rxCovCall rxCovCallAt(double tt, rx_solve *rx, rx_solving_options_ind *ind,
                                    int idxIn, bool lhs) {
  rxCovCall c = {rx, rx->op, ind, 0, rxIsNA(tt) || rxIsNA(ind->ssTime) ? tt : ind->ssTime, -1, lhs,
                 !rx->addlKeepsCov && (rx->needSort & needSortAlag)};
  c.idx = rxParPtrIdx(ind, c.op, idxIn);
  if (ind->recCovPos > 0 && !rxIsNA(c.t)) c.given = rxRecCovRow(ind, ind->recCovPos - 1);
  return c;
}

// Where a call reads one covariate: the one answer that both its value
// (rxCovValue()) and its time derivative (rxCovSlopeK()) are taken from
enum rxCovHow {
  rxCovData, // at time t, on the data records and their data times
  rxCovLine, // at time t, on the solve's records and times (rec: the interval expected to hold t)
  rxCovRow,  // the value of data record rec, a missing one filled in record order
  rxCovPos,  // the value of sorted record rec, a missing one filled along the sorted records
  rxCovMix   // between sorted records rec and rec2, a share w of the second
};
struct rxCovAt {
  rxCovHow how;
  rx_solving_options_ind *of; // the subject whose records are read
  double t;
  int rec, rec2;
  double w;
  const int *addl; // addl repeats that are interpolated across (rxAddlNoValue())
  bool naNo;       // so is every record without a value (rxNaNoValue())
};

static inline rxCovAt rxCovAtRec(rxCovAt at, rxCovHow how, int rec) {
  at.how = how;
  at.rec = rec;
  return at;
}

// The call reads at a record: the given one, or record idx.  Read at its data
// time when that record has no value of the covariate that could be taken
// (`timed`: a spline, or a covariate resampled from another subject; or a pushed
// record).
static rxCovAt rxCovWhereRecord(const rxCovCall &c, int k, int is_locf, bool timed, rxCovAt at) {
  rx_solving_options_ind *ind = c.ind;
  int pos = c.idx, rec = c.given, raw = rec >= 0 ? rec : ind->ix[pos];
  at.t = getAllTimes(ind, raw);
  if (rec < 0) {
    // an addl repeat's alag() reads a nocb covariate at the dose record it
    // repeats, as NONMEM's ALAG1 does (see getLag())
    if (is_locf == 2 && ind->lagParent > 0) pos = ind->lagParent - 1;
    rec = rxRecCovRow(ind, pos);
  }
  if (timed || rec < 0) return at;
  if (c.given < 0 && rxNoValueRec(ind->cov_ptr + ind->n_all_times_orig*k, rxTteDvs(ind), ind->ix,
                                  pos, ind->n_all_times_orig)) {
    // a tte() record: interpolate on the sorted timeline at its time
    at.t = ind->fns && ind->fns->gettime ? ind->fns->gettime(ind->ix[pos], ind) :
      getTime(ind->ix[pos], ind);
    return rxCovAtRec(at, rxCovLine, -1);
  }
  // alag(), rate(), dur() and mtime() read at the record's data time, so a
  // missing value is filled in record order even with addlKeepsCov, wherever a
  // lag has moved the record (#2553)
  return rxCovAtRec(at, rxCovRow, rec);
}

// Integrating from or toward a record, a step covariate at an end of the
// interval is read on the side of t inside it (rxStepCovSide()); false when the
// subject has no record on that side
static inline bool rxCovWhereSide(const rxCovCall &c, int side, bool dataTimes, rxCovAt *at) {
  if (dataTimes) {
    at->t = rxCovDataTimeSide(at->t, side, c.op, at->of);
    return true;
  }
  int j = side < 0 ? c.idx - 1 : c.idx;
  while (j >= 0 && j < c.ind->n_all_times && rxNoOwnValueRec(c.ind, j, side)) j += side;
  if (j < 0 || j >= c.ind->n_all_times) return false;
  *at = rxCovAtRec(*at, rxCovPos, j);
  return true;
}

// calc_lhs at an added record (rxLhsAdded()) with addlKeepsCov: a dose or repeat
// a lag moved keeps its covariates, so the records are read where they are sorted
static rxCovAt rxCovWhereAddedSorted(const rxCovCall &c, int is_locf, const double *y, rxCovAt at) {
  int lo = rxStopValueRec(c.ind, y, c.idx, -1), hi = rxStopValueRec(c.ind, y, c.idx, 1);
  if (lo < 0 || hi < 0) return rxCovAtRec(at, rxCovPos, lo >= 0 ? lo : (hi >= 0 ? hi : c.idx));
  if (is_locf == 2) return rxCovAtRec(at, rxCovPos, hi);
  rx_solving_options *op = c.op;
  double tlo = rxRecMatchTime(c.ind, lo), thi = rxRecMatchTime(c.ind, hi);
  if (is_locf == 1 || isSameTimeOp(tlo, at.t) || isSameTimeOp(tlo, thi)) {
    return rxCovAtRec(at, rxCovPos, lo);
  }
  at.rec2 = hi;
  at.w = is_locf == 3 ? 0.5 : (at.t - tlo) / (thi - tlo);
  return rxCovAtRec(at, rxCovMix, lo);
}

// calc_lhs at an added record.  A linear covariate has one value there.  After a
// data record at t a locf or midpoint one has that record's value; otherwise it,
// as a nocb one, has that of the interval the record ends (at a subject's first
// time, of the first record).  A resampled covariate has the donor's value, at t
// or in that interval as for the subject's own records.
static rxCovAt rxCovWhereAdded(const rxCovCall &c, int k, int is_locf, bool sampled, rxCovAt at) {
  const double *y = sampled ? NULL : c.ind->cov_ptr + c.ind->n_all_times_orig*k;
  if (!sampled && c.rx->addlKeepsCov) return rxCovWhereAddedSorted(c, is_locf, y, at);
  if (is_locf == 0) {
    at.naNo = true; // across the records without a value, as inside a step
    return at;
  }
  int j = is_locf == 2 ? -1 : rxStopTieRec(c.ind, c.op, c.idx, at.t, y);
  if (j >= 0) return sampled ? at : rxCovAtRec(at, rxCovPos, j);
  double prev = rxCovDataTimeSide(at.t, -1, c.op, at.of);
  at.t = prev < at.t ? 0.5 * (prev + at.t) : R_NegInf;
  return at;
}

// Whether calc_lhs reads an added record's covariate from the data records: one a
// lag has moved unless addlKeepsCov carries its covariates there, or a stop
// without a value of its own (looking forward, a modeled stop's is that of its
// dose, as in rxNoOwnValueRec())
static inline bool rxCovAddedReadsData(const rxCovCall &c, int is_locf, double own) {
  if (!c.rx->addlKeepsCov && rxMovedRec(c.ind, c.op, c.idx)) return true;
  if (is_locf == 2 && rxModelStopRec(c.ind, c.idx)) return true;
  return rxIsNA(own) && rxStopRec(c.ind, c.idx);
}

// The call reads a covariate resampled from another subject at time c.t.  The
// donor's data times can fall inside an interval, so at the end of an adjoint
// method's step it is read at t.
static rxCovAt rxCovWhereSampled(const rxCovCall &c, int k, int is_locf, rxCovAt at) {
  const bool added = rxLhsAdded(c.lhs, c.t, c.ind, c.op, c.idx);
  int side = added ? 0 : rxStepCovSide(at.t, is_locf, c.idx, c.ind, c.op);
  if (side != 0 && rxCovWhereSide(c, side, true, &at)) return at;
  at.addl = rxAddlNoValue(c.ind, c.op, at.of);
  at.naNo = rxNaNoValue(is_locf, c.ind, c.op);
  // the lsoda family stops at the donor's times too: a step covariate at an end
  // of such a stretch has the value inside it, as the subject's own has
  if (c.op->stiff < 200) at.t = rxAdjStepCovTime(at.t, is_locf, c.ind, c.op);
  return added ? rxCovWhereAdded(c, k, is_locf, true, at) : at;
}

// The call reads the subject's own covariate at time c.t: at sorted record pos
// when that is the record's time (noValue: it has no value of its own)
static inline rxCovAt rxCovWhereOwnRec(const rxCovCall &c, int pos, bool noValue, double own,
                                       rxCovAt at) {
  rx_solving_options_ind *ind = c.ind;
  rx_solving_options *op = c.op;
  bool atRec = !noValue && isSameTimeOp(at.t, rxRecMatchTime(ind, pos));
  // a lagged dose sorts at its arrival, so away from a record at its own data
  // time, and at one without a value, impute on the data records (#1584)
  if (c.dataTimes && (!atRec || rxIsNA(own) || !isSameTimeOp(at.t, getAllTimes(ind, ind->ix[pos])))) return at;
  if (!atRec) return rxCovAtRec(at, rxCovLine, pos - 1);
  // with addlKeepsCov a lagged dose carries its covariates to its arrival
  // (#1584), so a record's own missing value keeps the sorted fill
  int rec = rxRecCovRow(ind, pos);
  if (rec < 0 || (c.rx->addlKeepsCov && rec == ind->ix[pos])) return rxCovAtRec(at, rxCovPos, pos);
  return rxCovAtRec(at, rxCovRow, rec);
}

// A right-hand side of an adjoint at the stop of an infusion (of the sweep, rxAdjRhsOn, or of the event sensitivities
// of its solve), whose row has the covariates of its dose, or those of the row before it in the data: a locf or
// midpoint one has the value it has in the steps before the stop.  Returns a time inside those (t: the call is not
// such a one)
static inline double rxAdjStopCovTime(double t, int is_locf, int i, rx_solving_options_ind *ind,
                                      rx_solving_options *op) {
  if (!(rxAdjRhsOn > 0 || rxAdjEsRhs(ind, op)) || (is_locf != 1 && is_locf != 3)) return t;
  if (!rxStopRec(ind, i) || !rxIsNA(ind->ssTime) || !isSameTime(t, rxRecMatchTime(ind, i))) return t;
  int j = i - 1;
  while (j >= 0 && isSameTime(t, rxRecMatchTime(ind, j))) --j;
  return j < 0 ? t : 0.5 * (rxRecMatchTime(ind, j) + t);
}

static rxCovAt rxCovWhereOwn(const rxCovCall &c, int k, int is_locf, rxCovAt at) {
  rx_solving_options_ind *ind = c.ind;
  rx_solving_options *op = c.op;
  // integrating toward the record, a step covariate at an end of the interval
  // takes the value it has inside it
  at.t = rxMidStepCovTime(rxAdjStepCovTime(at.t, is_locf, ind, op), is_locf, c.idx, ind, op);
  at.t = rxAdjStopCovTime(at.t, is_locf, c.idx, ind, op);
  const bool added = at.t == c.t && rxLhsAdded(c.lhs, c.t, ind, op, c.idx);
  int side = added ? 0 : rxStepCovSideStop(at.t, is_locf, c.idx, ind, op);
  if (side != 0 && rxCovWhereSide(c, side, c.dataTimes, &at)) return at;
  at.addl = rxAddlNoValue(ind, op);
  at.naNo = rxNaNoValue(is_locf, ind, op);
  double *y = ind->cov_ptr + ind->n_all_times_orig*k;
  int pos = c.idx;
  bool noValue = rxSampleNoValue(ind, c.rx, y, is_locf, &pos, at.addl, &at.naNo);
  double own = rxCovRec(y, ind->ix[pos], ind->n_all_times_orig);
  if (added && rxCovAddedReadsData(c, is_locf, own)) return rxCovWhereAdded(c, k, is_locf, false, at);
  return rxCovWhereOwnRec(c, pos, noValue, own, at);
}

// Where call c reads covariate k, interpolated by is_locf
static rxCovAt rxCovWhere(const rxCovCall &c, int k, int is_locf) {
  bool sampled = c.rx->sample && c.rx->par_sample[c.op->par_cov[k]-1] == 1;
  bool spline = rxIsSplineInterp(is_locf);
  rxCovAt at = {rxCovData, sampled ? rxCovSampleInd(c.ind, c.rx, k) : c.ind, c.t, -1, -1, 0.0, NULL, false};
  if (c.given >= 0 || rxIsNA(c.t)) return rxCovWhereRecord(c, k, is_locf, sampled || spline, at);
  if (spline) return at;
  return sampled ? rxCovWhereSampled(c, k, is_locf, at) : rxCovWhereOwn(c, k, is_locf, at);
}

static inline double rxCovValue(const rxCovAt &at, int k, int is_locf, rx_solving_options *op) {
  if (rxIsSplineInterp(is_locf)) return rxSplineCov(at.t, k, is_locf, op, at.of);
  // cov_ptr is laid out by the data records (n_all_times_orig)
  double *y = at.of->cov_ptr + at.of->n_all_times_orig*k;
  const int *ix = at.of->ix;
  switch (at.how) {
  case rxCovLine:
    return rxApproxCov(at.t, y, is_locf, op, at.of, at.addl, at.rec, at.naNo);
  case rxCovRow:
    return rxRecValue(at.rec, y, is_locf, at.of, op);
  case rxCovPos:
    return getValue(at.rec, y, is_locf, at.of, op, 0);
  case rxCovMix:
    return y[ix[at.rec]] + at.w * (y[ix[at.rec2]] - y[ix[at.rec]]);
  default:
    return rxApproxCovData(at.t, k, is_locf, op, at.of, at.addl, at.naNo);
  }
}

// Reads covariate k for call c; cc: the open interval cache, or NULL
static inline void rxCovSet(const rxCovCall &c, int k, rxCovCacheT *cc) {
  rx_solving_options_ind *ind = c.ind;
  int p = c.op->par_cov[k] - 1, is_locf = rxCovInterp(c.op, k);
  if (!rxIsSplineInterp(is_locf) && rxCovSame(ind, c.op, c.rx, k)) {
    rxSetSameCov(ind, k, p);
    return;
  }
  if (rxCovCacheHit(cc, c.op, k, c.t, &(ind->par_ptr[p]))) return;
  rxCovAt at = rxCovWhere(c, k, is_locf);
  ind->par_ptr[p] = rxCovValue(at, k, is_locf, c.op);
  if (cc != NULL && at.how == rxCovLine) {
    rxCovCachePut(cc, ind, c.op, ind->cov_ptr + ind->n_all_times_orig*k, k, is_locf, ind->par_ptr[p]);
  }
}

// rd/nrd: only the covariates at parameter positions p < nrd with rd[p] != 0
// (rd NULL: every p < nrd); a compiled dydt/jac passes the parameters it reads
// the stop at time t among the sorted records (that of the infusion whose end a steady state pushed; else idx)
static inline int rxAdjRhsRec(rx_solving_options_ind *ind, int idx, double t) {
  if (rxAdjRhsOn <= 0 || rxIsNA(t) || !rxIsNA(ind->ssTime)) return idx;
  for (int j = 0; j < ind->n_all_times; ++j)
    if (rxStopRec(ind, j) && isSameTime(ind->timeThread[ind->ix[j]], t)) return j;
  return idx;
}

static void _update_par_ptr(double tt, unsigned int id, rx_solve *rx, int idxIn,
                            const unsigned char *rd, int nrd) {
  if (rx == NULL) (Rf_errorcall)(R_NilValue, _("solve data is not loaded"));
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  // return before anything else for models without covariates
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov || ind->_update_par_ptr_in) return;
  // read before any record time: getTime() of a dose sets _rxFlag
  // (an adjoint evaluates its derivative rows with calc_lhs in the solve, at the reads of the solve)
  const bool lhs = rxAdjRhsOn > 0 || (ind->_rxFlag == 11 && (!op->adjoint || ind->inLhs));
  RxSaveWh _saveWh(ind);
  rxCovCall c = rxCovCallAt(tt, rx, ind, idxIn, lhs);
  c.idx = rxAdjRhsRec(ind, c.idx, c.t);
  ind->_update_par_ptr_in = 1;
  // a resampled covariate draws its subject at first use: keep that order
  if (rx->sample) { rd = NULL; nrd = INT_MAX; }
  rxCovCacheT *cc = NULL;
  if (!rx->sample && c.given < 0 && !rxIsNA(c.t)) cc = rxCovCacheOpen(ind, op, rx, c.idx, c.t);
  for (int k = op->ncov; k--;) {
    if (op->par_cov[k] && rxParRead(op->par_cov[k] - 1, rd, nrd)) rxCovSet(c, k, cc);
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

// The slope of a linear covariate k where it is read.  `arrive`: the slope at a
// lagged dose's arrival, which a lag of 0 puts on the dose record; where the
// records keep their data times, the lag moves the arrival into the interval
// after it, so take that one-sided (right) slope of the data.
static inline double rxCovSlopeLinear(const rxCovCall &c, const rxCovAt &at, int k, bool arrive) {
  rx_solving_options_ind *of = at.of;
  int nOrig = of->n_all_times_orig;
  double *y = of->cov_ptr + nOrig*k;
  if (at.how == rxCovData || (arrive && c.dataTimes)) {
    return rx_approxSlopeP(at.t, y, nOrig, nOrig, NULL, c.op, [of](int i) { return rxDataTime(of, i); });
  }
  if (at.how != rxCovLine) return 0.0; // a record's value
  return rx_approxSlopeP(at.t, y, of->n_all_times, nOrig, of->ix, c.op, [of](int i) { return rxLineTime(of, i); });
}

// d^order/dt^order (order 1, 2, 3) of covariate k (op->par_cov[k]) as
// _update_par_ptr(tt, id, rx, idxIn) reads it: that of the line or spline it
// interpolates on, 0 where it reads a record's value, a steady-state time or a
// locf / nocb / midpoint covariate (constant between records)
static double rxCovSlopeK(double tt, unsigned int id, rx_solve *rx, int idxIn, int k,
                          int order, bool arrive) {
  if (rx == NULL || rx->op == NULL || rxIsNA(tt)) return 0.0;
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov || k < 0 || k >= op->ncov || !op->par_cov[k]) return 0.0;
  int is_locf = rxCovInterp(op, k);
  bool spline = rxIsSplineInterp(is_locf);
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  if (!rxIsNA(ind->ssTime) || (!spline && (is_locf != 0 || order > 1))) return 0.0;
  RxSaveWh _saveWh(ind);
  rxCovCall c = rxCovCallAt(tt, rx, ind, idxIn, rxAdjRhsOn > 0);
  c.idx = rxAdjRhsRec(ind, c.idx, c.t);
  if (c.given >= 0) return 0.0;
  const rxCovAt at = rxCovWhere(c, k, is_locf);
  return spline ? rxSplineCovDn(at.t, k, is_locf, order, at.of) : rxCovSlopeLinear(c, at, k, arrive);
}

extern "C" double _rxCovSlope(double tt, unsigned int id, rx_solve *rx, int idxIn, int k) {
  return rxCovSlopeK(tt, id, rx, idxIn, k, 1, false);
}

extern "C" double _rxCovSlopeP(double tt, unsigned int id, rx_solve *rx, int idxIn, int p, int order);
// whether the value just to the right of a record is `own`: the last one at its time, and for nocb / midpoint the next
static inline bool rxCovSameRight(int interp, double own, double last, double next) {
  return last == own && ((interp != 2 && interp != 3) || next == own);
}
// whether a covariate with the same value at t's records m0 and m1 is smooth there (l: last before, r: first after)
static bool rxCovSmoothAround(int interp, const double *y, const double *at, int l, int m0, int m1, int r) {
  if (y[m0] != y[m1]) return false;
  if (interp == 1) return y[l] == y[m0];
  if (interp == 2) return y[r] == y[m0];
  if (interp == 3) return y[l] == y[m0] && y[r] == y[m0];
  const double sl = l == m0 ? 0.0 : (y[m0] - y[l]) / (at[m0] - at[l]);
  const double sr = r == m1 ? 0.0 : (y[r] - y[m0]) / (at[r] - at[m1]);
  return fabs(sl - sr) <= 1e-9 * (fabs(sl) + fabs(sr));
}
// Whether covariate k is smooth in time at t: false at a record that changes its value (a step covariate) or its
// slope (a linear one; pchip: its second derivative).  A dose with a lag of 0 sits at its own record and is read to its
// right, as rxCovSlopeLinear() does: there only a value that jumps just after the record is not smooth
static bool rxCovSmooth(double t, int k, int interp, rx_solve *rx, rx_solving_options_ind *ind) {
  RxSaveWh _saveWh(ind);
  const rxCovAt at = rxCovWhere(rxCovCallAt(t, rx, ind, ind->idx, false), k, interp);   // (as a dose reads it at t)
  rx_solving_options_ind *s = at.of;
  const int n = s->n_all_times_orig;
  const double *y = s->cov_ptr + (size_t)n * k, tol = 1e-10 * (1.0 + fabs(t));
  int l = -1, m0 = -1, m1 = -1, r = -1;   // the last value before t, the first and last at t, the first after it
  for (int i = 0; i < n && r < 0; ++i) {
    if (rxIsNA(y[i])) continue;
    const double d = s->all_times[i] - t;
    if (d < -tol) l = i; else if (d > tol) r = i; else { m1 = i; if (m0 < 0) m0 = i; }
  }
  if (m0 < 0) return true;
  if (l < 0) l = m0;
  if (r < 0) r = m1;
  // the record in place: smooth unless the value just to its right is not the one it reads (its own)
  if (ind->idx >= 0 && ind->idx < ind->n_all_times && isSameTime(t, getAllTimes(ind, ind->ix[ind->idx]))) {
    return rxIsSplineInterp(interp) || rxCovSameRight(interp, rxCovValue(at, k, interp, rx->op), y[m1], y[r]);
  }
  return rxCovSmoothAround(interp, y, s->all_times, l, m0, m1, r);
}
// 1 when covariate k is smooth at t (rxCovSmooth()) or is not read in time there, else 0
extern "C" int rxCovSmoothAt(double t, rx_solve *rx, rx_solving_options_ind *ind, int k) {
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov || k >= op->ncov || !op->par_cov[k] || rxIsNA(t) || !rxIsNA(ind->ssTime)) return 1;
  const int interp = rxCovInterp(op, k);
  return interp == 4 || rxCovSmooth(t, k, interp, rx, ind);
}

// 1 when parameter p is a covariate that changes in time for this subject: interpolated on a line or a spline (one
// that is constant between records has no time derivative) and not the same on every record
static double rxCovMoves(rx_solve *rx, rx_solving_options_ind *ind, int p) {
  rx_solving_options *op = rx->op;
  for (int k = 0; op->do_par_cov && ind->cov_ptr != NULL && k < op->ncov; ++k) {
    if (op->par_cov[k] - 1 != p) continue;
    const int interp = rxCovInterp(op, k), n = ind->n_all_times_orig;
    if (interp != 0 && !rxIsSplineInterp(interp)) continue;
    const double *y = ind->cov_ptr + (size_t)n * k;
    double first = NA_REAL;
    for (int i = 0; i < n; ++i) {
      if (rxIsNA(y[i])) continue;
      if (rxIsNA(first)) first = y[i];
      else if (y[i] != first) return 1.0;
    }
  }
  return 0.0;
}

// The covariate that is parameter p, for the time rows of an adjoint expansion (rxCovSlope(cov, n) in a model): order
// 0:
// whether it is smooth at tt (1 or 0); order 11, 12: its first and second derivative and 10: order 0, as a dose's f()
// reads
// it (a dose that keeps the covariates of its record does not see them move); order 30, 31: 1 when it moves in time at
// all (rxCovMoves()), as f() and as a right-hand side read it
static double rxCovSlopeAdj(double tt, unsigned int id, rx_solve *rx, int idxIn, int p, int order) {
  if (order >= 30) return order == 30 && rx->addlKeepsCov ? 0.0 : rxCovMoves(rx, &(rx->subjects[id]), p);
  if (order >= 10 && rx->addlKeepsCov) return order == 10 ? 1.0 : 0.0;
  if (order > 10) return _rxCovSlopeP(tt, id, rx, idxIn, p, order - 10);
  for (int k = 0; k < rx->op->ncov; ++k)
    if (rx->op->par_cov[k] - 1 == p) return rxCovSmoothAt(tt, rx, &(rx->subjects[id]), k);
  return 1.0;
}

// rxCovSlopeK() of the covariate that is parameter p (the _PP index of a
// generated model), 0 when p is not a covariate.  The derivatives of a modeled
// f() read through a modeled alag() carry it (.rxEventSensDerivs()): tt is the
// arrival.
extern "C" double _rxCovSlopeP(double tt, unsigned int id, rx_solve *rx, int idxIn, int p,
                               int order) {
  if (rx == NULL || rx->op == NULL) return 0.0;
  if (order <= 0 || order >= 10) return rxCovSlopeAdj(tt, id, rx, idxIn, p, order);   // (0 and 10 to 12)
  if (!rx->op->do_par_cov) return 0.0;
  for (int k = 0; k < rx->op->ncov; ++k) {
    if (rx->op->par_cov[k] - 1 == p) return rxCovSlopeK(tt, id, rx, idxIn, k, order <= 1 ? 1 : order, true);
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
  rxReadAt at(ind);
  ind->idx = getSortedPosition(ind, raw);
  at.dose(raw);
  _update_par_ptr(getAllTimes(ind, raw), id, rx, ind->idx);
}

// a covariate a dose parameter can read: not DV, CENS, LIMIT or CMT (the endpoint selector: on the row where a
// lagged dose acts it names an observation's compartment)
static inline bool rxCovOfDose(const rx_solving_options *op, int k) {
  return op->par_cov[k] && k != op->cmtCov && std::find(op->obsCov, op->obsCov + 3, k + 1) == op->obsCov + 3;
}

// Does the dosing record at sorted position at read a covariate that differs from
// its record's own on the output row where the dose acts?  A lagged dose's row
// reads them at the landing, and doses at one time may share a read.  rxode2lincmt
// takes d parameter / d eta of a dose from that row (slot 153).  DV, CENS and LIMIT
// are an observation's columns: no dose parameter reads them.
extern "C" int rxode2LinCmtDoseCovMoves(rx_solving_options_ind *ind, int at) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  if (!op->do_par_cov) return 0;
  const int oIdx = ind->idx, oRec = ind->recCovPos;
  const double t = ind->timeThread[ind->ix[at]];
  std::vector<double> was, row;
  for (int k = 0; k < op->ncov; ++k)
    if (op->par_cov[k]) was.push_back(ind->par_ptr[op->par_cov[k] - 1]);
  ind->idx = at;
  int moves = 0;
  for (int own = 0; own < 2; ++own) {
    ind->recCovPos = own ? at + 1 : 0;
    _update_par_ptr(t, ind->id, rx, at, NULL, INT_MAX);
    for (int k = 0, j = 0; k < op->ncov; ++k) {
      if (!rxCovOfDose(op, k)) continue;
      const double v = ind->par_ptr[op->par_cov[k] - 1];
      if (!own) row.push_back(v);
      else { const double r = row[j++]; if (!isSameTimeOp(v, r)) moves = 1; }  // a macro: no ++ in it
    }
  }
  for (int k = 0, j = 0; k < op->ncov; ++k)
    if (op->par_cov[k]) ind->par_ptr[op->par_cov[k] - 1] = was[j++];
  ind->cacheME = 0;
  ind->idx = oIdx;
  ind->recCovPos = oRec;
  return moves;
}

// The covariates an interval is solved with, for rxode2lincmt, which takes that record's derivatives there (slot
// 155): 1 those of the record before it (locf), 0 of the record at its end (nocb), 2 of neither (linear, midpoint, the
// smooth ones, or covariates that differ in it)
extern "C" int rxode2LinCmtLocf(rx_solving_options *op) {
  int all = -1;
  for (int k = 0; k < op->ncov; ++k) {
    const int own = op->par_cov_interp == NULL ? -1 : op->par_cov_interp[k];
    const int how = own == -1 ? op->is_locf : own;
    if ((how != 1 && how != 2) || (all != -1 && all != how)) return 2;
    all = how;
  }
  return all == 1 || (all == -1 && op->is_locf == 1);
}

extern "C" int rxNDydtForceG;
// _update_par_ptr() as alag() was read for the current record (_esReadLag()), for the
// alag() inside the event-sensitivity f() rows; returns the t it was read at (the f()
// rows read the arrival), NA off a dose
extern "C" double _rxUpdateAtLag(unsigned int id, rx_solve *rx, int idxIn) {
  if (rx == NULL) return NA_REAL;
  rx_solving_options_ind *ind = &(rx->subjects[id]);
  rxReadAt at(ind);
  double td = _esReadLag(&at, NA_REAL);
  _update_par_ptr(NA_REAL, id, rx, ind->idx == at.idx ? idxIn : ind->idx);
  return ISNA(td) ? td : _rxLagTime(td + ind->curShift, id, rx);
}

extern "C" void _update_par_ptr_rd(double tt, unsigned int id, rx_solve *rx, int idxIn,
                                   const unsigned char *rd, int nrd) {
  // a registered dydt forcing hook may read any covariate
  if (rxNDydtForceG > 0) { rd = NULL; nrd = INT_MAX; }
  if (rxUpdateAgain(id, rx, rd, nrd) || rxUpdateSame(id, rx, idxIn, rd, nrd)) return;
  _update_par_ptr(tt, id, rx, idxIn, rd, nrd);
}

/* void doSort(rx_solving_options_ind *ind); */
extern "C" void sortInd(rx_solving_options_ind *ind);

extern "C" int rxParChangesSolve(int p);

// Covariate k at time t of the sorted timeline, as a step there reads it
static double rxCovInside(double t, int k, rx_solve *rx, rx_solving_options_ind *ind) {
  int lo = 0, hi = ind->n_all_times - 1;
  while (lo < hi) {
    int mid = (lo + hi) / 2;
    if (rxRecMatchTime(ind, mid) < t) lo = mid + 1; else hi = mid;
  }
  int is_locf = rxCovInterp(rx->op, k);
  rxCovCall c = rxCovCallAt(t, rx, ind, lo, false);
  c.given = -1;
  return rxCovValue(rxCovWhere(c, k, is_locf), k, is_locf, rx->op);
}

// Whether covariate k changes course at times[j]: 2 when a step covariate has
// another value after it, 1 when a linear or spline one is not one constant on
// both sides
// last: the interval j - 1's right-hand value (its index, value): the same
// middle as this left-hand one, so it is not read again
static int rxCovTurns(const std::vector<double> &times, size_t j, int k, rx_solve *rx,
                       rx_solving_options_ind *ind, std::pair<size_t, double> &last) {
  // (the first and last time too: the solve can go on past them, as to a lagged dose)
  double dl = j > 0 ? times[j] - times[j - 1] : 1.0, dr = j + 1 < times.size() ? times[j + 1] - times[j] : 1.0;
  const double left = j > 1 && last.first == j - 1 ? last.second : rxCovInside(times[j] - 0.5 * dl, k, rx, ind);
  const double right = rxCovInside(times[j] + 0.5 * dr, k, rx, ind);
  last = std::make_pair(j, right);
  int is_locf = rxCovInterp(rx->op, k);
  const bool step = is_locf != 0 && !rxIsSplineInterp(is_locf);
  if (left != right && !(ISNAN(left) && ISNAN(right))) return step ? 2 : 1;
  if (step) return 0;
  return rxCovInside(times[j] - 0.25 * dl, k, rx, ind) != left ||
    rxCovInside(times[j] + 0.25 * dr, k, rx, ind) != right;
}

// The data times of the subjects a resampled covariate is read from.  The
// donors are drawn here in the order of _update_par_ptr()'s first call
static void rxCovDonorTimes(rx_solve *rx, rx_solving_options_ind *ind, std::vector<double> &times) {
  rx_solving_options *op = rx->op;
  if (!rx->sample) return;
  for (int k = op->ncov; k--;) {
    if (!op->par_cov[k] || rx->par_sample[op->par_cov[k] - 1] != 1) continue;
    rx_solving_options_ind *of = rxCovSampleInd(ind, rx, k);
    if (!rxParChangesSolve(op->par_cov[k] - 1)) continue;
    // a push on the donor's thread moves its records (_rxPushGrowEvents())
#pragma omp critical(rxIndRecords)
    for (int i = 0; i < of->n_all_times_orig; ++i) {
      const double t = rxDataTime(of, i);
      if (R_FINITE(t)) times.push_back(t);
    }
  }
}

// The time covariate values of data record i are read on: its data time where a
// lag moves doses but not their covariates, else the time the solve gave it
static inline double rxCovRecTime(rx_solving_options_ind *ind, int i, bool dataTimes, const double *solved) {
  if (dataTimes) return rxDataTime(ind, i);
  if (solved != NULL) return solved[i];
  return (ind->fns && ind->fns->gettime) ? ind->fns->gettime(i, ind) : getTime(i, ind);
}

// The times of the records that carry covariate values, in record order.  A
// modeled rate()/dur() stop and a pushed record have no values of their own, so
// what a re-sort does to them changes nothing.  has: those records, listed once;
// false when none of them has moved since rec was filled
static bool rxCovRecTimes(rx_solve *rx, rx_solving_options_ind *ind, std::vector<int> &has,
                          std::vector<double> &rec) {
  const bool dataTimes = !rx->addlKeepsCov && (rx->needSort & needSortAlag);
  const double *solved = (ind->inLhs == 0 && ind->isIni == 0) ? ind->timeThread : NULL;
  const bool first = has.empty();
  if (first) {
    for (int i = 0; i < ind->n_all_times_orig; ++i) {
      if (!isEvidModeledRateStop(ind->evid[i]) && !isEvidModeledDurationStop(ind->evid[i])) has.push_back(i);
    }
    rxMemResize(covStop, rec, has.size());
  }
  size_t j = 0;
  while (!first && j < has.size() && rxCovRecTime(ind, has[j], dataTimes, solved) == rec[j]) ++j;
  if (!first && j == has.size()) return false;
  for (; j < has.size(); ++j) rec[j] = rxCovRecTime(ind, has[j], dataTimes, solved);
  return true;
}

// How the covariates of vary change course at times[j]: the strongest of
// rxCovTurns()
static inline int rxCovTurn(const std::vector<double> &times, size_t j, const std::vector<int> &vary,
                            rx_solve *rx, rx_solving_options_ind *ind,
                            std::vector<std::pair<size_t, double> > &last) {
  int turn = 0;
  for (size_t v = 0; v < vary.size() && turn < 2; ++v) {
    turn = std::max(turn, rxCovTurns(times, j, vary[v], rx, ind, last[v]));
  }
  return turn;
}

// Whether a linear or spline covariate changes within (t0, t1).  The solver
// keeps its step over a kink and reads the right-hand side at the step ends
// only, which a ramp that starts there need not change: it stops in the middle
// of that interval too (how = 0, nothing to restart)
static inline bool rxCovRamps(double t0, double t1, const std::vector<int> &vary,
                              rx_solve *rx, rx_solving_options_ind *ind) {
  const double h = t1 - t0;
  for (int k : vary) {
    const int f = rxCovInterp(rx->op, k);
    if (f != 0 && !rxIsSplineInterp(f)) continue;
    const double v = rxCovInside(t0 + 0.5 * h, k, rx, ind);
    if (rxCovInside(t0 + 0.25 * h, k, rx, ind) != v || rxCovInside(t0 + 0.75 * h, k, rx, ind) != v) return true;
  }
  return false;
}

// has, rec: rxCovRecTimes(), and where no record has moved the rest is kept;
// times: the distinct times, with a resampled covariate's donor's; jumps:
// those where a covariate the solve reads changes course, with how
// (rxCovTurns()).  All empty when none varies.
void rxCovJumpTimes(rx_solve *rx, rx_solving_options_ind *ind, std::vector<int> &has, std::vector<double> &rec,
                    std::vector<double> &times, std::vector<double> &jumps, std::vector<char> &how) {
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov) return;
  std::vector<int> vary;
  for (int k = 0; k < op->ncov; ++k) {
    if (op->par_cov[k] && rxParChangesSolve(op->par_cov[k] - 1) && !rxCovSame(ind, op, rx, k)) {
      vary.push_back(k);
    }
  }
  if (vary.empty()) return;
  RxSaveWh _saveWh(ind);
  if (!rxCovRecTimes(rx, ind, has, rec)) return;
  times.clear();
  for (double t : rec) {
    if (R_FINITE(t)) times.push_back(t);
  }
  rxCovDonorTimes(rx, ind, times);
  std::sort(times.begin(), times.end());
  times.erase(std::unique(times.begin(), times.end(),
                          [](double a, double b) { return isSameTime(a, b); }), times.end());
  jumps.clear();
  how.clear();
  const int flag = ind->_rxFlag;
  ind->_rxFlag = 1; // read as inside a step (rxCovInStep())
  std::vector<std::pair<size_t, double> > last(vary.size());
  for (size_t j = 0; j < times.size(); ++j) {
    const int turn = rxCovTurn(times, j, vary, rx, ind, last);
    if (!turn) continue;
    jumps.push_back(times[j]);
    how.push_back((char)turn);
    if (j + 1 < times.size() && rxCovRamps(times[j], times[j + 1], vary, rx, ind)) {
      jumps.push_back(times[j] + 0.5 * (times[j + 1] - times[j]));
      how.push_back(0);
    }
  }
  ind->_rxFlag = flag;
}
