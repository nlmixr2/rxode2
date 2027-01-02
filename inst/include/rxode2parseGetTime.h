// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef __RXODE2PARSEGETTTIME_H__
#define __RXODE2PARSEGETTTIME_H__
#include "needSortDefines.h"
#include "rxMemAlloc.h"
#include "rxode2dataErr.h"
#if defined(__cplusplus)

#include "rxode2parse.h"

#ifndef __DOINIT__

#define returnBadTime(time)                         \
  if (ISNA(time)) {                                 \
    switch (op->naTimeInput) {                      \
    case rxode2naTimeInputWarn:                     \
      op->naTimeInputWarn=1;                        \
    case rxode2naTimeInputIgnore:                   \
      return time;                                  \
      break;                                        \
    case rxode2naTimeInputError:                    \
      (Rf_errorcall)(R_NilValue, "supplied NA time"); \
      break;                                        \
    }                                               \
  }

static inline int getSortedPosition(rx_solving_options_ind *ind, int raw);

// The sorted position of the dose record that the addl repeat at ind->idx
// repeats (ind->addlParent), or -1
static inline int getAddlParentPosition(rx_solving_options_ind *ind) {
  if (ind->addlParent == NULL || ind->idx < 0 || ind->idx >= ind->n_all_times) return -1;
  int raw = ind->ix[ind->idx];
  if (raw < 0 || raw >= ind->n_all_times_orig || ind->addlParent[raw] == 0) return -1;
  return getSortedPosition(ind, raw + ind->addlParent[raw]);
}

static inline int getInfusionStartDose(int idx, rx_solve *rx, rx_solving_options *op,
                                       rx_solving_options_ind *ind);

// The record an infusion stop at record `raw` takes its alag() newind from:
// its start (a modeled stop follows its start), otherwise `raw`
static inline int getLagNewindRecord(rx_solving_options_ind *ind, int raw) {
  if (raw < 0 || raw >= ind->n_all_times) return raw;
  int evid = ind->evid[raw];
  if (evid <= 99) return raw;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) {
    return raw > 0 ? raw - 1 : raw;
  }
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return raw;
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  int oWh0 = ind->wh0;
  ind->wh0 = wh0;
  int infBidx = getInfusionStartDose(raw, rx, op, ind);
  ind->wh0 = oWh0;
  return infBidx == -1 ? raw : ind->idose[infBidx];
}

// The record whose alag() lags record `raw`: the start for a fixed infusion's stop
// (handleInfusionItem(), getInfusionDurTime()), otherwise `raw`
static inline int getLagRecord(rx_solving_options_ind *ind, int raw) {
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return raw;
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  // alag() of a data-duration stop is read at its own record without doseAtRecord
  if (whI == EVIDF_INF_DUR && !rx->doseAtRecord) return raw;
  int ret = getLagNewindRecord(ind, raw);
  return ret < 0 || ret >= ind->n_all_times_orig ? raw : ret;
}

// getLagRecord() as the solve ended up timing record `raw`, for the event
// sensitivities: a pushed stop has a pushed start, and a data-duration stop that
// refreshInfusionStop() moved with its start (an alag() reading a state or delay())
// was timed by the start's alag()
static inline int _esLagRecord(rx_solving_options_ind *ind, int raw) {
  int rec = getLagRecord(ind, raw);
  if (rec != raw) return rec;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return raw;
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  int moved = whI == EVIDF_INF_DUR && !rx->doseAtRecord;
  if (moved && !(rx->needSort & needSortAlag)) return raw;
  int st = getLagNewindRecord(ind, raw);
  if (st < 0 || st >= ind->n_all_times || st == raw) return raw;
  if (moved && ind->timeThread[raw] !=
      ind->timeThread[st] + getAllTimes(ind, raw) - getAllTimes(ind, st)) return raw;
  return st;
}

// The time of the dose record being handled, which alag() reads as t (the arrival
// moves with it); `fallback` when the current record is not a dose
static inline double getDoseRecordTime(rx_solving_options_ind *ind, double fallback) {
  if (ind->ix == NULL || ind->idx < 0 || ind->idx >= ind->n_all_times) return fallback;
  int raw = ind->ix[ind->idx];
  // a record the model pushed keeps the time it was pushed with (_rxPushRetime())
  if (raw < 0 || raw >= ind->n_all_times || !isDose(getEvid(ind, raw))) return fallback;
  return getAllTimes(ind, _esLagRecord(ind, raw));
}

// newind of the record alag() is read for (ind->idx): 1 for the subject's
// first data record, 2 otherwise, wherever the solve or the output pass reads
// it (hidden and mtime() records do not count); an infusion stop reads its
// start's
static inline int getLagNewind(rx_solving_options_ind *ind) {
  if (ind->idx < 0 || ind->idx >= ind->n_all_times) return ind->_newind;
  int raw = ind->ix[ind->idx];
  for (int j = 0; j < ind->n_all_times; ++j) {
    int evid = ind->evid[j];
    if (isHiddenEvid(evid) || (evid >= 10 && evid <= 99)) continue;
    if (j == raw) return 1;
    return getLagNewindRecord(ind, raw) == j ? 1 : 2;
  }
  return ind->_newind;
}

// The kept states of alag() reads (ind->lagY): the place of record `raw` in the ascending ind->lagYRaw
static inline int lagStatePlace(const rx_solving_options_ind *ind, int raw) {
  return ind->lagYN == 0 ? 0 : (int)(std::lower_bound(ind->lagYRaw, ind->lagYRaw + ind->lagYN, raw) - ind->lagYRaw);
}

// The state record `raw`'s alag() was last read with, or NULL
static inline double *lagStateOf(rx_solving_options_ind *ind, int raw) {
  int j = lagStatePlace(ind, raw);
  if (j >= ind->lagYN || ind->lagYRaw[j] != raw) return NULL;
  const rx_solving_options *op = ind->op ? ind->op : &op_global;
  double *y = ind->lagY + (size_t)j * op->neq;
  return ISNAN(y[0]) ? NULL : y;
}

// The state the derivatives of the current record's alag() are read at: for one that reads a state, the states and
// their sensitivities of the read that timed the record, else `y`
static inline double *lagStateRead(rx_solving_options_ind *ind, double *y) {
  double *kept = ind->idx >= 0 && ind->idx < ind->n_all_times ? lagStateOf(ind, ind->ix[ind->idx]) : NULL;
  return kept != NULL ? kept : y;
}

// Room for one more kept state; false when there is none
static inline bool lagStateRoom(rx_solving_options_ind *ind, int neq) {
  if (ind->lagYN < ind->lagYCap) return true;
  int cap = 2 * ind->lagYCap + 8;
  int *r = (int*) rxMemRealloc(lagState, ind->lagYRaw, (size_t)cap * sizeof(int));
  if (r == NULL) return false;
  ind->lagYRaw = r;
  double *b = (double*) rxMemRealloc(lagState, ind->lagY, (size_t)cap * neq * sizeof(double));
  if (b == NULL) return false;
  ind->lagY = b;
  ind->lagYCap = cap;
  return true;
}

// Keep as that state of the dose record `raw` the one of the record `from`, or `y` (from = -1; NULL: none).  Only
// the event sensitivities read it: a plain solve keeps nothing.
static inline void lagStateKeep(rx_solving_options_ind *ind, int raw, int from, const double *y) {
  const rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  const rx_solving_options *op = ind->op ? ind->op : &op_global;
  if (!(rx->needSort & needSortAlagState) || !_esOn() || raw < 0 || op->neq <= 0 || isObs(getEvid(ind, raw))) return;
  int j = lagStatePlace(ind, raw);
  const size_t neq = op->neq;
  if (j == ind->lagYN || ind->lagYRaw[j] != raw) {
    if (!lagStateRoom(ind, op->neq)) return;
    std::copy_backward(ind->lagYRaw + j, ind->lagYRaw + ind->lagYN, ind->lagYRaw + ind->lagYN + 1);
    std::copy_backward(ind->lagY + j * neq, ind->lagY + ind->lagYN * neq, ind->lagY + (ind->lagYN + 1) * neq);
    ind->lagYRaw[j] = raw;
    ind->lagYN++;
  }
  double *to = ind->lagY + j * neq;
  const int n = rxEffNeq(ind, op);   // (a peer model's state is shorter)
  if (from >= 0) y = lagStateOf(ind, from);   // (looked up here: the list may have moved)
  if (y == NULL) {
    to[0] = R_NaN;
  } else if (to != y) {
    std::copy(y, y + n, to);
  }
}

// The solve has timed the record `raw` with the alag() it just read with the state `y` (from = -1)
// or by the time of the record `from`
static inline void lagTimed(rx_solving_options_ind *ind, int raw, int from, const double *y) {
  lagStateKeep(ind, raw, from, y);
  rxLagLog *log = ind->lagLog;
  if (log != NULL) log->call(log, ind, from < 0 ? RX_LAG_TIMED : RX_LAG_FOLLOWS, raw, from);
}

static inline double getLag(rx_solving_options_ind *ind, int id, int cmt, double time, double *y) {
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  returnBadTime(time);
  if (!isLaggedRecord(ind)) return time;
  if (ind->fns == NULL || ind->fns->lag == NULL) return time;
  rxReadAt at(ind);
  at.lag();
  double ret = ind->fns->lag(id, cmt, time, y);
  // (after it: the covariates are the ones it read)
  if (ind->lagLog != NULL) ind->lagLog->call(ind->lagLog, ind, RX_LAG_READ, ind->idx, time);
  if (ISNA(ret)) {
    int newBadSolve = 1;
#pragma omp atomic write
    op->badSolve = newBadSolve;
    int newNaTime = 1 + 10*cmt;
#pragma omp critical
    { if (op->naTime == 0) op->naTime = newNaTime; }
  }
  return ret;
}

static inline double getRate(rx_solving_options_ind *ind, int id, int cmt, double dose, double t, double *y){
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  returnBadTime(t);
  if (ind->fns == NULL || ind->fns->rate == NULL) return 0.0;
  double ret = ind->fns->rate(id, cmt, dose, t, y);
  if (ISNA(ret)){
    int newBadSolve = 1;
#pragma omp atomic write
    op->badSolve = newBadSolve;
    int newNaTime = 2 + 10*cmt;
#pragma omp critical
    { if (op->naTime == 0) op->naTime = newNaTime; }
  }
  return ret;
}

static inline double getDur(rx_solving_options_ind *ind, int id, int cmt, double dose, double t, double *y){
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  returnBadTime(t);
  if (ISNA(t)) return t;
  if (ind->fns == NULL || ind->fns->dur == NULL) return 0.0;
  double ret = ind->fns->dur(id, cmt, dose, t, y);
  if (ISNA(ret)){
    int newBadSolve = 1;
#pragma omp atomic write
    op->badSolve = newBadSolve;
    int newNaTime = 3 + 10*cmt;
#pragma omp critical
    { if (op->naTime == 0) op->naTime = newNaTime; }
  }
  return ret;
}


static inline int isEvidType(int evid, int type) {
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  return (whI == type);
}

#define isEvidModeledDurationStart(evid) isEvidType(evid, EVIDF_MODEL_DUR_ON)
#define isEvidModeledDurationStop(evid) isEvidType(evid, EVIDF_MODEL_DUR_OFF)
#define isEvidModeledRateStart(evid) isEvidType(evid, EVIDF_MODEL_RATE_ON)
#define isEvidModeledRateStop(evid) isEvidType(evid, EVIDF_MODEL_RATE_OFF)

// Sorted position of data record `raw` (ind->ix is a permutation of the
// records); a covariate update reads ind->idx as a sorted position.  At sort
// time, and in a record order no lag changed, the record sits at its own slot.
static inline int getSortedPosition(rx_solving_options_ind *ind, int raw) {
  if (raw < 0) return raw; // an extra dose is addressed by its negative index
  if (raw < ind->n_all_times && ind->ix[raw] == raw) return raw;
  for (int j = 0; j < ind->n_all_times; ++j) {
    if (ind->ix[j] == raw) return j;
  }
  // unreachable while ix is a permutation (sortInd() pre-fills it): an
  // internal invariant, so fail the subject's solve as a corrupted event table
  ind->err |= rxErrCorruptET; // nocov
  return 0; // nocov
}

// rxControl(doseAtRecord=TRUE): a dose's f(), alag(), rate() and dur(), and
// the covariates of the records it expands to, are read at its own data
// record, as NONMEM reads them.  Otherwise (rxode2's rule) each record reads
// its own time and covariates.
static inline int doseAtRecord(rx_solving_options_ind *ind) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  return rx->doseAtRecord;
}

// A dose reads its record's covariates wherever it is given: doseAtRecord, or
// addlKeepsCov (an addl repeat or a dose moved by alag() keeps them)
static inline int doseKeepsRecordCov(rx_solving_options_ind *ind) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  return rx->doseAtRecord || rx->addlKeepsCov;
}

// The record of the steady-state dose whose f() data record `raw` reads: itself,
// or the row it was expanded from (a lagged dose's arrival copy, ind->doseRow);
// -1 for another record and for an addl repeat
static inline int rxSsDoseRec(rx_solving_options_ind *ind, int raw) {
  if (raw < 0 || raw >= ind->n_all_times_orig) return -1;
  if (ind->addlParent != NULL && ind->addlParent[raw] != 0) return -1;
  if (ind->doseRow != NULL) raw += ind->doseRow[raw];
  if (!isDose(getEvid(ind, raw))) return -1;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  return (wh0 >= EVID0_SS0 && wh0 <= EVID0_SS2) || wh0 == EVID0_SSINF ? raw : -1;
}

// 0: raw is no infusion; 2: one with a duration of a lagged steady-state dose, whose f() is read at its lagged start
// (ind->ssFLag); 1: another one
static inline int rxInfReadKind(rx_solving_options_ind *ind, int raw) {
  int wh, cmt, wh100, whI, wh0, rec = rxSsDoseRec(ind, raw);
  if (!isDose(getEvid(ind, raw))) return 0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  if (whI == EVIDF_NORMAL || whI == EVIDF_REPLACE || whI == EVIDF_MULT) return 0;
  if (whI != EVIDF_INF_DUR || rec < 0 || (ind->rx ? ind->rx : &rx_global)->doseAtRecord) return 1;
  getWh(getEvid(ind, rec), &wh, &cmt, &wh100, &whI, &wh0);
  return wh0 == EVID0_SS0 || wh0 == EVID0_SS20 ? 2 : 1;
}

// The ind->idx a read at dose record `raw` uses: its sorted position, since a
// covariate update reads ind->idx as one.  `raw` itself is that position only
// while the records are in data order (at sort time); during the solve a lag
// can move them (#1916).
static inline int getDoseRecordIdx(rx_solving_options_ind *ind, int raw) {
  // handle_evid() recomputes the dose at its own sorted position
  int i = ind->idx;
  if (raw >= 0 && i >= 0 && i < ind->n_all_times && ind->ix[i] == raw) return i;
  return getSortedPosition(ind, raw);
}

// f() of the dose at record `raw` times `dose`, at the record's data time.
// When the dose keeps its record's covariates (doseKeepsRecordCov():
// doseAtRecord or addlKeepsCov) it reads that record's, as NONMEM does,
// wherever a lag puts the record in the solve: a missing covariate is filled
// from the record's neighbours in record order, and a record a dose row
// expands to (an addl repeat) reads that row (ind->doseRow).  Otherwise (the
// default) the covariates are interpolated by covsInterpolation at the
// record's own time from the records around it, so an addl repeat reads those
// around the repeat, not the dose row's.
// With flagNA = 0 an NA f() does not fail the solve.
static inline double getAmtAtRecordShiftNA(rx_solving_options_ind *ind, int raw,
                                           double dose, double *yp, double shift,
                                           int flagNA) {
  rxReadAt at(ind);
  at.dose(raw);
  double t = getAllTimes(ind, raw) + shift;
  return flagNA ? getAmt(ind, ind->id, ind->cmt, dose, t, yp) :
    getAmtNoFlag(ind, ind->id, ind->cmt, dose, t, yp);
}

static inline double getAmtAtRecordShift(rx_solving_options_ind *ind, int raw,
                                         double dose, double *yp, double shift) {
  return getAmtAtRecordShiftNA(ind, raw, dose, yp, shift, 1);
}

static inline double getAmtAtRecord(rx_solving_options_ind *ind, int raw,
                                    double dose, double *yp) {
  return getAmtAtRecordShift(ind, raw, dose, yp, 0.0);
}

// The lagged start of a modeled infusion whose start is at data time t, with
// ind->idx at its record: alag() read there with doseAtRecord, otherwise at
// oldIdx; restores ind->idx to oldIdx
static inline double getLaggedStartAtRecord(rx_solving_options_ind *ind, int oldIdx,
                                            double t, double *yp) {
  if (!doseAtRecord(ind)) ind->idx = oldIdx;
  double laggedStart = getLag(ind, ind->id, ind->cmt, t, yp);
  ind->idx = oldIdx;
  return ISNA(laggedStart) ? t : laggedStart;
}

// Lagged start of the modeled infusion at record idx.  Once it runs, a main
// timeline start is taken from the timeline, since reading alag() again would
// see the state at the start; otherwise alag() is read.  Restores ind->idx.
static inline double modeledLaggedStart(rx_solving_options_ind *ind, int idx, int oldIdx,
                                        double t, double *yp, int started) {
  if (started && idx >= 0) {
    ind->idx = oldIdx;
    return ind->timeThread[idx];
  }
  return getLaggedStartAtRecord(ind, oldIdx, t, yp);
}

// Rate of the F-only / window-of-the-source copy at record idx (see updateRate()):
// its own rate() per unit raw amount, 0 when it has none.  A tangent rate may be negative.
static inline double updateDurWinRate(rx_solving_options_ind *ind, int idx, int cmt,
                                      double iiS, double t, double *yp) {
  double r = rxIiHasRate(iiS) ? getDose(ind, idx) * getRate(ind, ind->id, cmt, getDose(ind, idx), t, yp) : 0.0;
  return ISNA(r) ? 0.0 : r;
}

// A modeled duration <= 0 at record idx: a zero duration while sorting gives a
// zero-length window; otherwise the error is flagged
static inline void updateDurNonPositive(int idx, rx_solving_options_ind *ind, double dur,
                                        double laggedStart) {
  if (dur == 0 && ind->whI == EVIDF_MODEL_DUR_ON) {
    rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
    if (rx->needSort & needSortDur) {
      setDoseP1(ind, idx, 0.0);
      setAllTimesP1(ind, idx, laggedStart);
    } else {
      if (!(ind->err & rxErrModelDurAbsent)){
        ind->err += rxErrModelDurAbsent;
      }
      return;
    }
  } else {
    rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    if (ind->cmt < op->neq) {
      if (rx->needSort & needSortDur) {
        if (!(ind->err & rxErrDurNeg0)){
          ind->err += rxErrDurNeg0;
        }
        return;
      } else {
        if (!(ind->err & rxErrModelDurAbsent)){
          ind->err += rxErrModelDurAbsent;
        }
        return;
      }
    }
  }
}

// started: 1 when the modeled infusion's start runs, 0 while the timeline is
// sorted
static inline void updateDur(int idx, rx_solving_options_ind *ind, double *yp, int started){
  double t = getAllTimes(ind, idx);
  double dur, amt;
  // The duration and f cannot depend on state values; f() and dur() are read
  // at the start's record, and alag() too with doseAtRecord
  int oldIdx = ind->idx;
  ind->idx = getDoseRecordIdx(ind, idx);
  // the F-only / window-of-the-source copy (see updateRate()): f(), dur() and alag() are the source's; its own rate() is per unit raw amount
  int oCmt = ind->cmt;
  double iiS = getIi(ind, idx);
  bool win = rxIiFOnly(iiS);
  if (win) ind->cmt = rxIiSrc(iiS);
  amt  = getAmtAtRecord(ind, idx, getDose(ind, idx), yp);
  dur  = getDur(ind, ind->id, ind->cmt, amt, t, yp);
  double laggedStart = modeledLaggedStart(ind, idx, oldIdx, t, yp, started);
  ind->cmt = oCmt;
  // + 0.0: an amount of -0 gives +0, so f() = 0 always stores -0 (_esZeroWin())
  double rateT = win ? updateDurWinRate(ind, idx, oCmt, iiS, t, yp) : ((dur > 0) ? amt/dur + 0.0 : 0.0);
  if (dur > 0) {
    setDoseP1(ind, idx, -rateT);
    setAllTimesP1(ind, idx, laggedStart + dur);
    lagTimed(ind, idx + 1, started ? idx : -1, NULL);
  } else {
    updateDurNonPositive(idx, ind, dur, laggedStart);
  }
}

// A modeled rate <= 0 at record idx: a compartment the solving model gives no
// rate() gets no infusion; otherwise the error is flagged
static inline void updateRateNonPositive(int idx, rx_solving_options_ind *ind, double laggedStart) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  if (ind->cmtOwn > 0 && ind->cmt >= ind->cmtOwn) {
    // a compartment the solving model does not give a rate() (a sensitivity state of the model that built the table): no infusion
    setDoseP1(ind, idx, 0.0);
    setAllTimesP1(ind, idx, laggedStart);
    return;
  }
  if (ind->cmt >= rxEffNeq(ind, op)) return;
  if (rx->needSort & needSortRate) {
    if (!(ind->err & rxErrRate0)) ind->err += rxErrRate0;
  } else if (!(ind->err & rxErrModelRateAbsent)) {
    // FIXME don't error out with linear compartmental model
    ind->err += rxErrModelRateAbsent;
  }
}

// Rate of the F-only copy at record idx (see updateRate()): its own rate(), 0
// when it has none.  A tangent rate may be negative.
static inline double updateRateWinRate(rx_solving_options_ind *ind, int cmt, double iiS,
                                       double amt, double t, double *yp) {
  double r = rxIiHasRate(iiS) ? getRate(ind, ind->id, cmt, amt, t, yp) : 0.0;
  return ISNA(r) ? 0.0 : r;
}

// F*amt of the modeled rate()/dur() infusion start at record idx into cmt, as
// updateRate()/updateDur() read it when the start runs: f() at the start's
// record (the source's for an F-only copy).  The adjoint drivers read their
// window weights with it, after the dose is applied, so the dose history and
// newind are the forward solve's.
static inline double getModeledInfusionAmt(rx_solving_options_ind *ind, int idx, int cmt, double *yp) {
  int oldIdx = ind->idx, oCmt = ind->cmt;
  ind->idx = getDoseRecordIdx(ind, idx);
  double iiS = getIi(ind, idx);
  ind->cmt = rxIiFOnly(iiS) ? rxIiSrc(iiS) : cmt;
  double amt = getAmtAtRecord(ind, idx, getDose(ind, idx), yp);
  ind->idx = oldIdx;
  ind->cmt = oCmt;
  return amt;
}

static inline void updateRate(int idx, rx_solving_options_ind *ind, double *yp, int started) {
  double t = getAllTimes(ind, idx);
  // f() and rate() are read at the start's record, and alag() too with
  // doseAtRecord
  int oldIdx = ind->idx;
  ind->idx = getDoseRecordIdx(ind, idx);
  double dur, rate, amt;
  // the F-only copy of a modeled-rate infusion (an adjoint tangent for an eta in f(), ii <= -2, -(source compartment + 1)): its window is the
  // source's, so f(), rate() and alag() are read for the source compartment
  int oCmt = ind->cmt;
  double iiS = getIi(ind, idx);
  bool win = rxIiFOnly(iiS);
  if (win) ind->cmt = rxIiSrc(iiS);
  amt  = getAmtAtRecord(ind, idx, getDose(ind,idx), yp);
  rate  = getRate(ind, ind->id, ind->cmt, amt, t, yp);
  // restores ind->idx before the checks below so every return path leaves it
  // alone (mirrors updateDur() above)
  double laggedStart = modeledLaggedStart(ind, idx, oldIdx, t, yp, started);
  ind->cmt = oCmt;
  // the infusion rate of the record: the copy's own rate() over the source's window
  double rateT = win ? updateRateWinRate(ind, oCmt, iiS, amt, t, yp) : rate;
  // the infusion copy of an adjoint tangent (its stop marked net-zero) infuses R_k, which may be negative; so is its amount F A R_k / R
  bool signedRate = rate < 0.0 && amt < 0.0 && idx + 1 < ind->n_all_times && rxIiNetZero(getIi(ind, idx + 1));
  if (rate > 0 || signedRate){
    dur = amt/rate; // mg/hr
    setDoseP1(ind, idx, -rateT);
    setAllTimesP1(ind, idx, laggedStart + dur);
    lagTimed(ind, idx + 1, started ? idx : -1, NULL);
  } else {
    updateRateNonPositive(idx, ind, laggedStart);
  }
}

// whether raw record `raw` is a data record, one that ends an interval and
// re-reads modeled rates; skips the records _rxPkTime() skips
static inline int rereadDataRecord(rx_solving_options_ind *ind, int raw) {
  if (raw < 0 || raw >= ind->n_all_times_orig) return 0;
  if (ind->pkSkip != NULL && rxPkSkipVal(ind, raw)) return 0;
  int evid = getEvid(ind, raw);
  return !(isDose(evid) && (isEvidModeledRateStop(evid) || isEvidModeledDurationStop(evid) ||
                            !isSameTime(ind->timeThread[raw], ind->all_times[raw])));
}

// sorted position of the first data record after position i (the record that
// ends the next interval); -1 when there is none
static inline int rereadNextRecord(rx_solving_options_ind *ind, int i) {
  for (int j = i + 1; j < ind->n_all_times; ++j) {
    if (rereadDataRecord(ind, ind->ix[j])) return j;
  }
  return -1;
}

// whether the modeled rate started by record `on`
// (compartment cmt) is handled at or before sorted position i with no reset
// (evid = 3) or turn-off of cmt since
static inline int modeledRateStarted(rx_solving_options_ind *ind, int i, int on, int cmt) {
  double tOn = ind->timeThread[on];
  for (int p = i; p >= 0; --p) {
    int r = ind->ix[p];
    if (r == on) return 1;
    if (r < 0) continue;
    double tp = ind->timeThread[r];
    if (tp < tOn && !isSameTime(tp, tOn)) return 0;
    int evid = getEvid(ind, r);
    if (evid == 3) return 0;
    if (evid >= 100) {
      int wh, cmt2, wh100, whI, wh0;
      getWh(evid, &wh, &cmt2, &wh100, &whI, &wh0);
      if (wh0 == EVID0_OFF && cmt2 == cmt) return 0;
    }
  }
  return 0;
}

#define MODELED_RATE 1
#define MODELED_DUR 2

// whether the dose of raw record `raw` is ignored, as handleSS() leaves a
// steady-state dose it solved, or a reset (ss = 1, evid = 4) leaves the stop
// of an infusion it cancelled
static inline int modeledDoseIgnored(rx_solving_options_ind *ind, int raw) {
  int e = getDoseNumberFromIndexAny(ind, raw);
  if (e < 0) return 0;
  for (int k = 0; k < ind->ignoredDosesN[0]; ++k) {
    if (ind->ignoredDoses[k] == e) return 1;
  }
  return 0;
}

// MODELED_RATE when raw record `on` starts a modeled rate infusion paired with
// its stop at on + 1, MODELED_DUR for a modeled duration, 0 otherwise; sets
// *cmt.  An unlagged steady-state start counts too (rxode2#2629).
static inline int modeledInfusionKindAny(rx_solving_options_ind *ind, int on, int *cmt) {
  if (on < 0 || on + 1 >= ind->n_all_times_orig) return 0;
  int wh, wh100, whI, wh0;
  getWh(getEvid(ind, on), &wh, cmt, &wh100, &whI, &wh0);
  if (wh0 != EVID0_REGULAR && wh0 != EVID0_SS && wh0 != EVID0_SS2) return 0;
  int stop = getEvid(ind, on + 1);
  if (whI == EVIDF_MODEL_RATE_ON) return isEvidModeledRateStop(stop) ? MODELED_RATE : 0;
  if (whI == EVIDF_MODEL_DUR_ON) return isEvidModeledDurationStop(stop) ? MODELED_DUR : 0;
  return 0;
}

// modeledInfusionKindAny() of an infusion running as a plain dose: a
// steady-state start only once handleSS() solved it (its dose is then
// ignored), and only while its own stop ends it (ssModeledStopKept())
static inline int modeledInfusionKind(rx_solving_options_ind *ind, int on, int *cmt) {
  int kind = modeledInfusionKindAny(ind, on, cmt);
  if (kind == 0) return 0;
  int wh, cmt2, wh100, whI, wh0;
  getWh(getEvid(ind, on), &wh, &cmt2, &wh100, &whI, &wh0);
  if (wh0 != EVID0_REGULAR && !modeledDoseIgnored(ind, on)) return 0;
  return kind;
}

// whether the stop of the modeled infusion started by raw record `on` is
// ignored, as a reset (ss = 1, evid = 4) that cancelled the infusion leaves it
static inline int modeledStopIgnored(rx_solving_options_ind *ind, int on) {
  return modeledDoseIgnored(ind, on + 1);
}

// the rate of the modeled infusion into cmt started by raw record `on` when it
// is running at sorted position i (time tNow): started at or before it, ends
// after it.  0 when not running.
static inline double modeledRunningRate(rx_solving_options_ind *ind, int i, int on,
                                        double tNow, int ncmt, int cmt) {
  if (cmt < 0 || cmt >= ncmt || !ind->on[cmt]) return 0.0;
  if (rxIiFOnly(ind->ii[on + 1])) return 0.0;   // the F-only copy of a modeled-rate infusion runs no infusion
  double tOn = ind->timeThread[on];
  if (tOn > tNow && !isSameTime(tOn, tNow)) return 0.0;
  double tOff = ind->all_times[on + 1];
  if (tOff < tNow || isSameTime(tOff, tNow)) return 0.0;
  double rate = -ind->dose[on + 1];
  if (!(rate > 0)) return 0.0;
  if (modeledStopIgnored(ind, on)) return 0.0;
  if (!modeledRateStarted(ind, i, on, cmt)) return 0.0;
  return rate;
}

// the rate a modeled rate infusion started by raw record `on` reads at the
// data record at sorted position j; flags the error and returns 0 when it is
// not positive
static inline double modeledRereadRateAt(rx_solving_options_ind *ind, int j, int on, int cmt,
                                         double *yp) {
  double rNew;
  {
    rxReadAt at(ind);
    ind->idx = j;
    rNew = getRate(ind, ind->id, cmt, ind->dose[on], ind->timeThread[ind->ix[j]], yp);
  }
  if (!(rNew > 0)) {
    if (!(ind->err & rxErrRate0)) ind->err += rxErrRate0;
    return 0.0;
  }
  return rNew;
}

// the duration a modeled duration infusion started by raw record `on` reads at
// the data record at sorted position j; flags the error and returns -1 when it
// is NA or negative
static inline double modeledRereadDurAt(rx_solving_options_ind *ind, int j, int on, int cmt,
                                        double *yp) {
  double dNew;
  {
    rxReadAt at(ind);
    ind->idx = j;
    dNew = getDur(ind, ind->id, cmt, ind->dose[on], ind->timeThread[ind->ix[j]], yp);
  }
  if (ISNA(dNew)) return -1.0;
  if (dNew < 0) {
    if (!(ind->err & rxErrDurNeg0)) ind->err += rxErrDurNeg0;
    return -1.0;
  }
  return dNew;
}

// a running infusion into cmt at rate rOld, ending at *tOff with stop amount
// *stopAmt, now runs at rNew from tNow, keeping the amount it has left
static inline void modeledRereadRateApply(double rOld, double rNew, double tNow, int cmt,
                                          double *tOff, double *stopAmt,
                                          double *InfusionRate) {
  InfusionRate[cmt] += rNew - rOld;
  *stopAmt = -rNew;
  *tOff = tNow + rOld*(*tOff - tNow)/rNew;
}

// a running infusion into cmt at rate rOld, ending at *tOff with stop amount
// *stopAmt, now ends at tEnd, delivering what is left evenly, or stops now,
// delivering no more, when tEnd is not after tNow.  Returns 1 when moved.
static inline int modeledRereadDurApply(double rOld, double tEnd, double tNow, int cmt,
                                        double *tOff, double *stopAmt,
                                        double *InfusionRate) {
  if (isSameTime(tEnd, *tOff)) return 0;
  if (tEnd < tNow || isSameTime(tEnd, tNow)) {
    // the stop at tOff now removes nothing
    InfusionRate[cmt] -= rOld;
    *stopAmt = 0.0;
    return 1;
  }
  double rNew = rOld*(*tOff - tNow)/(tEnd - tNow);
  InfusionRate[cmt] += rNew - rOld;
  *stopAmt = -rNew;
  *tOff = tEnd;
  return 1;
}

// re-reads the rate of the infusion started by raw
// record `on` from the data record at sorted position j and moves its end so
// the remaining amount is kept.  Returns 1 when moved, 0 when unchanged, -1 on
// a non-positive rate.
static inline int modeledRereadRate(rx_solving_options_ind *ind, int j, int on, int cmt,
                                   double rOld, double tNow, double *yp,
                                   double *InfusionRate) {
  double rNew = modeledRereadRateAt(ind, j, on, cmt, yp);
  if (rNew == 0.0) return -1;
  if (rNew == rOld) return 0;
  modeledRereadRateApply(rOld, rNew, tNow, cmt, &(ind->all_times[on + 1]),
                         &(ind->dose[on + 1]), InfusionRate);
  return 1;
}

// re-reads the duration of the infusion started by raw record `on` from the
// data record at sorted position j: it now ends at its start plus the new
// duration, delivering what is left evenly, or stops now, delivering no more,
// when that end is not after tNow.  Returns like modeledRereadRate().
static inline int modeledRereadDur(rx_solving_options_ind *ind, int j, int on, int cmt,
                                   double rOld, double tNow, double *yp,
                                   double *InfusionRate) {
  double dNew = modeledRereadDurAt(ind, j, on, cmt, yp);
  if (dNew < 0) return -1;
  return modeledRereadDurApply(rOld, ind->timeThread[on] + dNew, tNow, cmt,
                               &(ind->all_times[on + 1]), &(ind->dose[on + 1]),
                               InfusionRate);
}

// puts the pushed doses not yet handled ([idxExtra, extraDoseN)) back in time
// order, as sortExtraDoses() does, after a re-read moved some of them.  Unlike
// a full re-sort (extraSorted = 0) it keeps idxExtra, so a dose already
// handled at the current time is not handled again.
static inline void modeledResortExtraTail(rx_solving_options_ind *ind) {
  if (!ind->extraSorted) return;  // a full sort is pending anyway
  int *a = ind->extraDoseTimeIdx;
  for (int k = ind->idxExtra + 1; k < ind->extraDoseN[0]; ++k) {
    int v = a[k], m = k;
    double tv = ind->extraDoseTime[v];
    int ev = ind->extraDoseEvid[v];
    while (m > ind->idxExtra) {
      int u = a[m - 1];
      double tu = ind->extraDoseTime[u];
      int eu = ind->extraDoseEvid[u];
      if (tu < tv || (tu == tv && (eu < ev || (eu == ev && u < v)))) break;
      a[m] = u;
      --m;
    }
    a[m] = v;
  }
}

// re-reads the earlier infusion pushed as extra dose x to the rate or dur v
// (the same stop as the one it is re-read from); returns 1 when it moved
static inline int modeledRereadSSEarlierOne(rx_solving_options_ind *ind, int kind, int x,
                                            double v, double d, double tNow, int cmt,
                                            double *InfusionRate) {
  double *tOff = &(ind->extraDoseTime[x]), *amt = &(ind->extraDoseDose[x]);
  double rOld = -*amt;
  if (!(rOld > 0) || *tOff < tNow || isSameTime(*tOff, tNow)) return 0;
  if (kind == MODELED_RATE) {
    if (v == rOld) return 0;
    modeledRereadRateApply(rOld, v, tNow, cmt, tOff, amt, InfusionRate);
    return 1;
  }
  return modeledRereadDurApply(rOld, *tOff - d + v, tNow, cmt, tOff, amt, InfusionRate);
}

// re-reads the earlier infusions a steady-state modeled infusion longer than
// ii started by raw record `on` (rate rOld) leaves running, whose stops
// handleSS() pushed (ind->ssMdlX0 .. ssMdlX1), from the data record at sorted
// position j, as modeledReread() reads `on` itself; call it before `on` is
// re-read.  Every one lasts as long as `on` and reads the same rate() or dur()
// at j (rxode2#2629).  Returns 1 when one moved.
static inline int modeledRereadSSEarlier(rx_solving_options_ind *ind, int kind, int j, int on,
                                         int cmt, double tNow, double *yp,
                                         double *InfusionRate) {
  if (ind->ssMdlX1 <= ind->ssMdlX0 || ind->ssMdlOn != on || j < 0) return 0;
  // as long as `on` runs now
  double d = ind->all_times[on + 1] - ind->timeThread[on];
  double v = kind == MODELED_RATE ? modeledRereadRateAt(ind, j, on, cmt, yp) :
    modeledRereadDurAt(ind, j, on, cmt, yp);
  if (kind == MODELED_RATE ? v == 0.0 : v < 0) return 0;
  int ret = 0;
  for (int x = ind->ssMdlX0; x < ind->ssMdlX1 && x < ind->extraDoseN[0]; ++x) {
    if (isIgnoredExtraDose(ind, x)) continue;
    ret |= modeledRereadSSEarlierOne(ind, kind, x, v, d, tNow, cmt, InfusionRate);
  }
  if (ret) modeledResortExtraTail(ind);
  return ret;
}

// re-reads the modeled infusion of the given kind from the data record at
// sorted position j (-1 when there is none)
static inline int modeledReread(rx_solving_options_ind *ind, int kind, int j, int on,
                                int cmt, double rOld, double tNow, double *yp,
                                double *InfusionRate) {
  if (j < 0) return -1;
  if (kind == MODELED_RATE) {
    return modeledRereadRate(ind, j, on, cmt, rOld, tNow, yp, InfusionRate);
  }
  return modeledRereadDur(ind, j, on, cmt, rOld, tNow, yp, InfusionRate);
}

// whether modeled infusions of the given kind are re-read
static inline int modeledRereadKind(rx_solve *rx, int kind) {
  if (kind == MODELED_RATE) return !rx->rateAtDoseTime && (rx->needSort & needSortRate);
  if (kind == MODELED_DUR) return !rx->durAtDoseTime && (rx->needSort & needSortDur);
  return 0;
}

// the solving options when modeled rates are re-read after the record at
// sorted position i; NULL when neither modeled rates nor durations are
// (rxControl(rateAtDoseTime =, durAtDoseTime =), or a model without them)
// (adj: for an adjoint solve, which reads none again: adjRereadCheck())
static inline rx_solving_options *modeledRereadOp(rx_solve *rx, rx_solving_options_ind *ind,
                                                 int i, int adj) {
  if (!modeledRereadKind(rx, MODELED_RATE) && !modeledRereadKind(rx, MODELED_DUR)) return NULL;
  if (ind->idose == NULL || ind->timeThread == NULL) return NULL;
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  if (op->adjoint && !adj) return NULL;
  // sensitivities: a rate()/dur() of the parameters alone, with no time-varying
  // covariate, reads the same at every record
  if ((_rxEsActive == 1 || adj) && !(rx->needSort & needSortModeledVary) && op->ncov == 0) return NULL;
  int raw = ind->ix[i];
  if (raw < 0 || raw >= ind->n_all_times_orig) return NULL;
  return op;
}

// the solving options when updateModeledRates() reads running modeled
// infusions again after the record at sorted position i, with *dataRec set as
// rereadDataRecord() gives it; NULL when it reads none there
static inline rx_solving_options *modeledRereadStart(rx_solve *rx, rx_solving_options_ind *ind,
                                                     int i, int *dataRec) {
  rx_solving_options *op = modeledRereadOp(rx, ind, i, 0);
  if (op == NULL) return NULL;
  *dataRec = rereadDataRecord(ind, ind->ix[i]);
  if (!*dataRec && !rx->nonmem) return NULL;
  return op;
}

// the rate of the modeled infusion started by dose d when updateModeledRates()
// reads it again after the record at sorted position i, setting its start
// record, kind and compartment; 0 when it does not
static inline double modeledRereadRunning(rx_solve *rx, rx_solving_options_ind *ind, int i,
                                          int d, int dataRec, int ncmt,
                                          int *on, int *kind, int *cmt) {
  int raw = ind->ix[i];
  *on = ind->idose[d];
  *cmt = -1;
  if (!dataRec && *on != raw) return 0.0;
  *kind = modeledInfusionKind(ind, *on, cmt);
  if (!modeledRereadKind(rx, *kind)) return 0.0;
  return modeledRunningRate(ind, i, *on, ind->timeThread[raw], ncmt, *cmt);
}

// whether updateModeledRates() reads a running modeled infusion again after
// the record at sorted position i
static inline int esSsRunning(rx_solve *rx, rx_solving_options_ind *ind, int i, int on,
                              double tNow, int ncmt, int *kind, int *cmt);

static inline int modeledRereadPending(rx_solve *rx, rx_solving_options_ind *ind, int i) {
  int dataRec = 0;
  rx_solving_options *op = modeledRereadStart(rx, ind, i, &dataRec);
  if (op == NULL) return 0;
  int ncmt = op->neq + op->extraCmt, on = -1, kind = 0, cmt = -1;
  for (int d = 0; d < ind->ndoses; ++d) {
    if (modeledRereadRunning(rx, ind, i, d, dataRec, ncmt, &on, &kind, &cmt) != 0.0) return 1;
    // a steady-state infusion of a sensitivity solve (esSsReread())
    if (_esOn() && esSsRunning(rx, ind, i, on, ind->timeThread[ind->ix[i]], ncmt, &kind, &cmt)) {
      return 1;
    }
  }
  return 0;
}

// whether an ss = 1 dose at or before sorted position i cancelled what record `on` started
static inline int ssCancelled(rx_solving_options_ind *ind, int i, int on) {
  for (int p = i; p >= 0 && ind->ix[p] != on; --p) {
    int r = ind->ix[p], wh, cmt, wh100, whI, wh0;
    if (r < 0 || !isDose(getEvid(ind, r))) continue;
    getWh(getEvid(ind, r), &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SSINF) return 1;
  }
  return 0;
}

// whether raw record `on` started a steady-state modeled infusion that the
// sensitivity solve runs as a pushed fixed rate (the plain solve keeps its own
// stop and reads it again, ssModeledStopKept()), at sorted position i (time
// tNow); sets kind, cmt
static inline int esSsRunning(rx_solve *rx, rx_solving_options_ind *ind, int i, int on,
                              double tNow, int ncmt, int *kind, int *cmt) {
  int wh, c, wh100, whI, wh0;
  *kind = modeledInfusionKind(ind, on, cmt);
  if (!modeledRereadKind(rx, *kind) || *cmt < 0 || *cmt >= ncmt || !ind->on[*cmt]) return 0;
  getWh(getEvid(ind, on), &wh, &c, &wh100, &whI, &wh0);
  if (wh0 == EVID0_REGULAR || !modeledStopIgnored(ind, on)) return 0;
  double tOn = ind->timeThread[on], tOff = ind->all_times[on + 1];
  if (tOn > tNow || tOff < tNow || isSameTime(tOff, tNow)) return 0;
  // a longer infusion than ii is pushed by the plain solve, too (one of ii is not)
  double ii = getIi(ind, on);
  return (tOff - tOn < ii || isSameTime(tOff - tOn, ii)) && -ind->dose[on + 1] > 0 &&
    modeledRateStarted(ind, i, on, *cmt) && !ssCancelled(ind, i, on);
}

// The sensitivities cannot follow a re-read in the periodic steady-state regimen:
// stop the solve when the data record at j gives another rate() or dur(), or
// another derivative of it, than the dose's record did
static inline void esSsReread(rx_solve *rx, rx_solving_options_ind *ind, int i, int j, int on,
                              double *yp, double *InfusionRate) {
  rx_solving_options *op = ind->op ? ind->op : &op_global;
  int ncmt = op->neq + op->extraCmt, kind = 0, cmt = -1;
  double tNow = ind->timeThread[ind->ix[i]];
  if (j < 0 || ind->ix[j] == on || !esSsRunning(rx, ind, i, on, tNow, ncmt, &kind, &cmt)) return;
  double dose = ind->dose[on + 1], tOff = ind->all_times[on + 1], rate = InfusionRate[cmt];
  int moved = modeledReread(ind, kind, j, on, cmt, -dose, tNow, yp, InfusionRate);
  ind->dose[on + 1] = dose;
  ind->all_times[on + 1] = tOff;
  InfusionRate[cmt] = rate;
  esRereadT r = {i, j, on, cmt, kind == MODELED_RATE, rxEffNeq(ind, op) + op->extraCmt,
                 -dose, tNow};
  if (moved == 0 && _esRereadHasSens(r)) moved = _esRereadTablesDiffer(ind, r, yp);
  if (moved > 0) _esMtRefuseBit(ind, op, rxExtErrEsReread);
}

// whether the record at sorted position j gives the infusion of dose d, running at the record at position i, another
// rate (the subject stays as it is)
static inline int modeledRereadDiffers(rx_solve *rx, rx_solving_options_ind *ind, int i, int j, int d, int dataRec,
                                       int ncmt, double *yp, double *InfusionRate) {
  const double tNow = ind->timeThread[ind->ix[i]];
  int on = -1, kind = 0, cmt = -1;
  double rOld = modeledRereadRunning(rx, ind, i, d, dataRec, ncmt, &on, &kind, &cmt);
  if (rOld == 0.0 && ind->ix[i] != on && esSsRunning(rx, ind, i, on, tNow, ncmt, &kind, &cmt)) {
    rOld = -ind->dose[on + 1];
  }
  if (rOld == 0.0) return 0;
  const double dose = ind->dose[on + 1], tOff = ind->all_times[on + 1], rate = InfusionRate[cmt];
  const int moved = modeledReread(ind, kind, j, on, cmt, rOld, tNow, yp, InfusionRate);
  ind->dose[on + 1] = dose; ind->all_times[on + 1] = tOff; InfusionRate[cmt] = rate;
  return moved > 0;
}

// The adjoint keeps the rate of the dose: says so in the list of applied doses when the plain solve would have another
// one from the record at sorted position i on (the gradient would be that of another solve)
static inline void adjRereadCheck(rx_solve *rx, rx_solving_options_ind *ind, int i, double *yp, double *InfusionRate) {
  if (ind->applied == NULL || ind->applied->missed || modeledRereadOp(rx, ind, i, 1) == NULL) return;
  rx_solving_options *op = ind->op ? ind->op : &op_global;
  const int dataRec = rereadDataRecord(ind, ind->ix[i]), ncmt = op->neq + op->extraCmt;
  if (!op->adjoint || (!dataRec && !rx->nonmem)) return;
  const int j = rx->nonmem ? rereadNextRecord(ind, i) : i;
  for (int d = 0; d < ind->ndoses && !ind->applied->missed; ++d)
    if (modeledRereadDiffers(rx, ind, i, j, d, dataRec, ncmt, yp, InfusionRate)) ind->applied->missed = 2;
}

// rxode2#1586: a modeled rate or duration is re-read at each data record
// until its amount is delivered; a new rate moves the end, a new duration
// moves the end to start + duration.  Called after the record at sorted
// position i is handled.  By default the value read at data record i holds on
// [t[i], t[i+1]) (LOCF); with rxControl(nonmem = TRUE) the value read with
// data record j holds on (t[j-1], t[j]], like NONMEM's R1, and any other
// record (an addl repeat, a lagged dose) re-reads the infusion it starts from
// the next data record.  Returns 1 when an infusion changed
// (the timeline needs a re-sort).  The event sensitivities follow (_esReread());
// the adjoint keeps the rate of the dose.
static inline int updateModeledRates(rx_solve *rx, rx_solving_options_ind *ind,
                                           int i, double *yp, double *InfusionRate) {
  int dataRec = 0;
  rx_solving_options *op = modeledRereadStart(rx, ind, i, &dataRec);
  if (op == NULL) {
    adjRereadCheck(rx, ind, i, yp, InfusionRate);
    return 0;
  }
  double tNow = ind->timeThread[ind->ix[i]];
  int ncmt = op->neq + op->extraCmt;
  int j = -2, ret = 0;
  for (int d = 0; d < ind->ndoses; ++d) {
    int on = -1, kind = 0, cmt = -1;
    double rOld = modeledRereadRunning(rx, ind, i, d, dataRec, ncmt, &on, &kind, &cmt);
    if (rOld == 0.0 && !_esOn()) continue;
    if (j == -2) j = rx->nonmem ? rereadNextRecord(ind, i) : i;
    if (rOld == 0.0) {
      esSsReread(rx, ind, i, j, on, yp, InfusionRate);
      continue;
    }
    ret |= modeledRereadSSEarlier(ind, kind, j, on, cmt, tNow, yp, InfusionRate);
    int moved = modeledReread(ind, kind, j, on, cmt, rOld, tNow, yp, InfusionRate);
    if (moved < 0) return ret;
    if (moved && ind->applied != NULL) ind->applied->missed = 1;
    ret |= moved;
    if (j >= 0) {
      esRereadT r = {i, j, on, cmt, kind == MODELED_RATE, ncmt, rOld, tNow};
      ret |= _esReread(rx, ind, r, moved, yp, InfusionRate);
    }
  }
  return ret;
}

static inline void handleTurnOffModeledDuration(int idx, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  if (idx > 0){
    if (!isEvidModeledDurationStart(getEvidM1(ind, idx))) {
      if (!(ind->err & rxErrModelData686)){
        ind->err += rxErrModelData686;
      }
      return;
    }
  } else {
    if (!(ind->err & rxErrModelDataNeg6)) {
      ind->err += rxErrModelDataNeg6;
    }
    return;
  }
}

static inline void handleTurnOnModeledDuration(int idx, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  // This calculates the rate and the duration and then assigns it to the next record
  // idx + 1 has to exist: the checks and updateDur() below read getEvidP1() and
  // write setDoseP1()/setAllTimesP1(), so the LAST record has no room for the
  // stop this start needs.  (A negative idx is an extra dose and indexes the
  // extraDose* pools instead; it never trips this.)
  if (idx + 1 >= ind->n_all_times){
    // error: Last record, can't be used.
    if (!(ind->err & rxErrModelDataErr8)){
      ind->err += rxErrModelDataErr8;
    }
    return;
  } else {
    if (!isEvidModeledDurationStop(getEvidP1(ind, idx))) {
      if (!(ind->err & rxErrModelDataErr886)){
        ind->err += rxErrModelDataErr886;
      }
      return;
    }
    updateDur(idx, ind, (op->neq > 0) ? ind->solve : op->inits, 0);
  }
}

static inline void handleTurnOffModeledRate(int idx, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  if (idx > 0){
    if (!isEvidModeledRateStart(getEvidM1(ind, idx))) {
      if (!(ind->err & rxErrModelDataErr797)){
        ind->err += rxErrModelDataErr797;
      }
      return;
    }
  } else {
    if (!(ind->err & rxErrModelDataNeg7)){
      ind->err += rxErrModelDataNeg7;
    }
    return;
  }
}

static inline void handleTurnOnModeledRate(int idx, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  // This calculates the rate and the duration and then assigns it to the next record
  // idx + 1 has to exist; see handleTurnOnModeledDuration() above
  if (idx + 1 >= ind->n_all_times){
    // error: Last record, can't be used.
    if (!(ind->err & rxErrModelDataErr9)){
      ind->err += rxErrModelDataErr9;
    }
    /* Rf_errorcall(R_NilValue, "Data Error 9\n"); */
    return;
  } else {
    if (!isEvidModeledRateStop(getEvidP1(ind, idx))) {
      if (!(ind->err & rxErrModelDataErr997)){
        ind->err += rxErrModelDataErr997;
      }
      return;
    }
    setAllTimesP1(ind, idx, getAllTimes(ind, idx));
    updateRate(idx, ind, (op->neq > 0) ? ind->solve : op->inits, 0);
  }
}

static inline int handleInfusionStartRm(int *startIdx, int *endIdx,
                                        double *amt, int *idx,
                                        rx_solve *rx, rx_solving_options *op,
                                        rx_solving_options_ind *ind) {
  if (ind->wh0 == EVID0_INFRM) {
    // This is a possible removal event.  Look at the next duration
    // int curEvid = getEvid(ind, ind->idose[*endIdx+1]);
    *startIdx = *endIdx+1;
    for (*endIdx = *startIdx; *endIdx < ind->ndoses; ++(*endIdx)) {
      if (getEvid(ind, ind->idose[*startIdx]) == getEvid(ind, ind->idose[*endIdx])) break;
      if (*endIdx == ind->ndoses-1) {
        //REprintf("curEvid@infrm: %d\n", curEvid);
        if (!(ind->err & rxErrCorruptET)){
          ind->err += rxErrCorruptET;
        }
        return 1;
      }
    }
    return 1;
  }
  return 0;
}

static inline int handleInfusionStartDefault(int *startIdx, int *endIdx,
                                             double *amt, int *idx,
                                             rx_solve *rx, rx_solving_options *op,
                                             rx_solving_options_ind *ind) {
  // This finds the duration based on the end of infusion
  int mate = getInfusionMateDoseNumber(ind, *endIdx);
  if (mate != -1 && mate < *endIdx) {
    *startIdx = mate;
    return 1;
  }
  int curEvid = getEvid(ind, ind->idose[*endIdx]);
  int jj = 0;
  for (*startIdx = 0; *startIdx < ind->ndoses; (*startIdx)++) {
    if (getEvid(ind, ind->idose[*startIdx]) == curEvid &&
        getDose(ind, ind->idose[*startIdx]) == -(*amt)) {
      // This will look after the last known infusion stopping point
      if (jj == 0) {
        jj = *startIdx;
      } else {
        jj++;
      }
      for (; jj < ind->ndoses; jj++) {
        if (getEvid(ind, ind->idose[jj]) == curEvid &&
            getDose(ind, ind->idose[jj]) == *amt) {
          break;
        }
      }
      if (jj == *endIdx) break;
    }
  }
  if (*startIdx == ind->ndoses) {
    //REprintf("cant match: %d\n", curEvid);
    if (!(ind->err & rxErrCorruptET)){
      ind->err += rxErrCorruptET;
    }
    return 1;
  }
  return 1;
}

static inline void handleInfusionGetStartOfInfusionIndex(int *startIdx, int *endIdx,
                                                         double *amt, int *idx,
                                                         rx_solve *rx, rx_solving_options *op,
                                                         rx_solving_options_ind *ind) {
  if (*amt > 0) {
    *startIdx = -1;
    *endIdx = -1;
    return;
  }
  *endIdx = getDoseNumberFromIndex(ind, *idx);
  if (*endIdx == -1){
    if (!(ind->err & rxErrCorruptETSort3)){
      ind->err += rxErrCorruptETSort3;
    }
    return;
    /* Rf_errorcall(R_NilValue, "Corrupted event table during sort (1)."); */
  }
  handleInfusionStartRm(startIdx, endIdx, amt, idx, rx, op, ind) ||
    handleInfusionStartDefault(startIdx, endIdx, amt, idx, rx, op, ind);
}

// The state alag() reads while the timeline is sorted, before the solve: the
// subject's first solve row, which holds its initial state, or NA without ODE
// states
static inline double *sortLagState(rx_solve *rx, rx_solving_options *op,
                                   rx_solving_options_ind *ind) {
  return (op->neq > 0) ? ind->solve : rx->ypNA;
}

// The lagged start time of the infusion that starts at dose number infBidx,
// alag() read at its record with doseAtRecord, otherwise with the covariates
// of the record being timed, and with the state yp
static inline double getInfusionStartLag(int infBidx, rx_solve *rx, rx_solving_options *op,
                                         rx_solving_options_ind *ind, double *yp) {
  int oIdx = ind->idx;
  if (rx->doseAtRecord) ind->idx = getSortedPosition(ind, ind->idose[infBidx]);
  // To the correct lag time, we need to make sure the steady state flags are not set...
  int wh0 = ind->wh0;
  int wh, cmt, wh100, whI;
  getWh(getEvid(ind, ind->idose[infBidx]), &wh, &cmt, &wh100, &whI, &(ind->wh0));
  double tB = getLag(ind, ind->id, ind->cmt, getAllTimes(ind, ind->idose[infBidx]), yp);
  ind->wh0 = wh0;
  ind->idx = oIdx;
  return tB;
}

// Dose number of the start of the infusion whose stop is record `idx`, or -1
// for a start or when none is found.  The search's corrupt-table flags are
// not kept: such a record keeps the reads it had before it was paired.
static inline int getInfusionStartDose(int idx, rx_solve *rx, rx_solving_options *op,
                                       rx_solving_options_ind *ind) {
  double amt = getDose(ind, idx);
  if (!(amt < 0) || ind->wh0 == EVID0_RATEADJ) return -1;
  int infEidx = getDoseNumberFromIndex(ind, idx), infBidx = -1, stop = idx;
  if (infEidx == -1) return -1;
  int err = ind->err, errExt = ind->errExt;
  handleInfusionGetStartOfInfusionIndex(&infBidx, &infEidx, &amt, &stop, rx, op, ind);
  ind->err = err;
  ind->errExt = errExt;
  return (infBidx < 0 || infBidx >= ind->ndoses) ? -1 : infBidx;
}

// The lagged time of a fixed-duration infusion's record: with doseAtRecord a
// stop is its start's lagged time plus the duration, alag() read at the
// start's record.  Otherwise, and for a start or a stop whose start is not
// found, alag() is read at the record's own.
static inline double getInfusionDurTime(int idx, rx_solve *rx, rx_solving_options *op,
                                        rx_solving_options_ind *ind) {
  int infBidx = rx->doseAtRecord ? getInfusionStartDose(idx, rx, op, ind) : -1;
  if (infBidx != -1) {
    return getInfusionStartLag(infBidx, rx, op, ind, sortLagState(rx, op, ind)) +
      getAllTimes(ind, idx) - getAllTimes(ind, ind->idose[infBidx]);
  }
  return getLag(ind, ind->id, ind->cmt, getAllTimes(ind, idx), sortLagState(rx, op, ind));
}

// F*amt of the fixed-duration infusion record at ind->idx, whose F scales the
// rate: with doseAtRecord the start's f() read at the start's record
// (getAmtAtRecord()), for the stop as for the start, so the stop removes the
// rate the start added.  Otherwise, and for an extra dose or a stop with no
// start found, f() is read at the record's own time.
static inline double getInfusionDurAmt(rx_solving_options_ind *ind, int id, int cmt,
                                       double amt, double xout, double *yp) {
  if (ind->idx >= 0 && doseAtRecord(ind)) {
    int raw = ind->ix[ind->idx];
    if (amt > 0 && raw < ind->n_all_times_orig) {
      return getAmtAtRecord(ind, raw, amt, yp);
    }
    if (amt < 0 && raw < ind->n_all_times_orig) {
      rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
      rx_solving_options *op = (ind->op ? ind->op : &op_global);
      int infBidx = getInfusionStartDose(raw, rx, op, ind);
      if (infBidx != -1) return getAmtAtRecord(ind, ind->idose[infBidx], amt, yp);
    }
  }
  ssFAtLag atLag(ind);
  return getAmt(ind, id, cmt, amt, xout + ind->ssFOff, yp);
}

// Whether a fixed-rate infusion's start of this kind (wh0) has its stop read
// again once it has run, with the dose counted (refreshFixedRateStopAtDose()); a
// steady-state dose's (ignored) stop only when f() reads a state
static inline int isFixedRateRereadStart(rx_solve *rxp, int wh0) {
  return wh0 == EVID0_REGULAR ||
    ((rxp->needSort & needSortFState) && (wh0 == EVID0_SS || wh0 == EVID0_SS2));
}

// Whether the stop of the infusion starting at dose number infBidx is
// provisional until that start has run, in a model with f()
static inline int isFixedRateStopReread(int infBidx, rx_solve *rxp,
                                        rx_solving_options_ind *ind) {
  if (!(rxp->needSort & needSortF)) return 0;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, ind->idose[infBidx]), &wh, &cmt, &wh100, &whI, &wh0);
  return isFixedRateRereadStart(rxp, wh0);
}

// The state the f() of the fixed-rate infusion started by record startRaw reads:
// yp in the solve, and the start's own solved row in the output pass, which has
// no other record of when the stop was
static inline double *fixedRateFState(int startRaw, rx_solve *rx, rx_solving_options *op,
                                      rx_solving_options_ind *ind, double *yp) {
  if (op->neq <= 0) return rx->ypNA;
  if (!ind->inLhs) return yp;
  return ind->solve + rxEffNeq(ind, op) * getSortedPosition(ind, startRaw);
}

// The record _esLagPos() takes the covariates of: a fixed rate's stop without
// doseAtRecord moves to its start only when it was timed again
static inline int _esLagPosRecord(rx_solving_options_ind *ind, int raw, int whI) {
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  if (rx->doseAtRecord || whI == EVIDF_INF_DUR) return _esLagRecord(ind, raw);
  if (whI != EVIDF_INF_RATE) return raw;
  int rec = getLagNewindRecord(ind, raw);
  int st = rec == raw ? -1 : getDoseNumberFromIndexAny(ind, rec);
  return st >= 0 && isFixedRateStopReread(st, rx, ind) ? rec : raw;
}

// Sorted position of the record whose covariates alag() was read with to time the current
// record, when that is another one (else -1): the start of a stop that was timed at it, as
// doseAtRecord does (getLagRecord()) and f() for a data rate, given or pushed
// (refreshFixedRateStopAtDose()), and the steady-state dose that is being solved or
// that pushed the record
static inline int _esLagPos(rx_solving_options_ind *ind) {
  int ssRec = _esSSLagRec(ind);
  if (ssRec >= 0) return getSortedPosition(ind, ssRec);
  if (ind->idx < 0) return -1;
  int raw = ind->idx >= ind->n_all_times ? -1 : ind->ix[ind->idx];
  if (raw < 0 || raw >= ind->n_all_times || !isDose(getEvid(ind, raw))) return -1;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, raw), &wh, &cmt, &wh100, &whI, &wh0);
  int rec = _esLagPosRecord(ind, raw, whI);
  return rec == raw ? -1 : getSortedPosition(ind, rec);
}

// Puts the reads where alag() was read to time the current record and returns the
// time it was read at (`t` when the record is not a dose)
static inline double _esReadLag(rxReadAt *at, double t) {
  rx_solving_options_ind *ind = at->ind;
  double tRec = _esSSLagTime(ind, getDoseRecordTime(ind, t));
  int pos = _esLagPos(ind);
  if (pos >= 0) {
    if (ind->idx >= 0 && _esSSLagRec(ind) < 0) tRec = getAllTimes(ind, ind->ix[pos]);
    ind->idx = pos;
  }
  at->lag();
  return tRec;
}

// F*duration of the fixed-rate infusion that starts at dose number infBidx
// and stops at dose number infEidx (stop record idx): f() read at the start's
// record with the state yp (fixedRateFState()), with the dose history as it
// stands (reset while sorting, the start counted once it has run, see
// refreshFixedRateStopAtDose()).  With provisional (a read the start's run
// replaces) an NA f() keeps the duration instead of failing the solve; while
// sorting, so does an f() that reads a state and puts the stop before the start
// or at infinity.
static inline double getInfusionRateFDur(int idx, int infBidx, int infEidx, rx_solve *rxp,
                                         rx_solving_options_ind *ind, double *yp,
                                         int provisional) {
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  int oIdx = ind->idx;
  ind->idx = getDoseRecordIdx(ind, ind->idose[infBidx]);
  // the stop of an adjoint tangent copy of a fixed-rate window (ii = -(source compartment + 1)) moves with the SOURCE's f()
  int oCmt = ind->cmt;
  double iiStop = getIi(ind, idx);
  if (iiStop < 0.0) ind->cmt = (int)(-iiStop + 0.5) - 1;
  int startRaw = ind->idose[infBidx];
  int readsState = (rxp->needSort & needSortFState) != 0;
  double *yF = readsState ? fixedRateFState(startRaw, rxp, op, ind, yp) : rxp->ypNA;
  double f = getAmtAtRecordShiftNA(ind, startRaw, 1.0, yF, 0.0, !provisional);
  if (readsState && ISNAN(f)) f = NA_REAL;  // fails as NA does
  if (provisional && readsState && !ind->inLhs && !(R_FINITE(f) && f >= 0)) f = 1.0;
  ind->cmt = oCmt;
  ind->idx = oIdx;
  if (ISNA(f) && provisional) {
    f = 1.0;
  } else if (ISNA(f)){
    int newBadSolve = 1;
#pragma omp atomic write
    op->badSolve = newBadSolve;
    int newNaTime = 4 + 10*ind->cmt;
#pragma omp critical
    { if (op->naTime == 0) op->naTime = newNaTime; }
  }
  double durOld = (getAllTimes(ind, ind->idose[infEidx]) -
                   getAllTimes(ind, ind->idose[infBidx]));
  return f*durOld;
}

// The lagged time of fixed-rate infusion record idx, alag() and f() reading the
// state yp: a start's own lag, a stop its start's lagged time plus F*duration
static inline double handleInfusionItem(int idx, rx_solve *rx, rx_solving_options *op,
                                        rx_solving_options_ind *ind, double *yp) {
  if (ind->wh0 == EVID0_RATEADJ) {
    return getAllTimes(ind, idx);
  }
  double amt = getDose(ind, idx);
  if (amt > 0) {
    return getLag(ind, ind->id, ind->cmt, getAllTimes(ind, idx), yp);
  } else if (amt < 0) {
    int infEidx = getDoseNumberFromIndex(ind, idx);
    if (infEidx == -1){
      if (!(ind->err & rxErrCorruptETSort3)){
        ind->err += rxErrCorruptETSort3;
      }
      return 0.0;
      /* Rf_errorcall(R_NilValue, "Corrupted event table during sort (1)."); */
    }
    int infBidx;
    handleInfusionGetStartOfInfusionIndex(&infBidx, &infEidx, &amt, &idx, rx, op, ind);
    if (infBidx == -1) return 0.0;
    rx_solve *rxp = (ind->rx ? ind->rx : &rx_global);
    // the stop is the start's lagged time plus F*duration, with f() read at
    // the start's record, and alag() too with doseAtRecord
    double tB = getInfusionStartLag(infBidx, rx, op, ind, yp);
    int reread = isFixedRateStopReread(infBidx, rxp, ind);
    double dur = getInfusionRateFDur(idx, infBidx, infEidx, rxp, ind, yp, reread);
    if (reread && (rxp->needSort & needSortFState) && !ind->inLhs) {
      // tB reads the stop's alag(): keep the stop after its start, whose run moves it
      double tOn = ind->timeThread[ind->idose[infBidx]];
      if (tB + dur < tOn) return tOn;
    }
    return tB + dur;
  } else {
    /* Rf_errorcall(R_NilValue, "Corrupted events."); */
    if (!(ind->err & rxErrCorruptET2)){
      ind->err += rxErrCorruptET2;
    }
    return 0.0;
  }
}

static inline double getTimeCalculateInfusionTimes(int idx, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  switch(ind->whI){
  case EVIDF_MODEL_DUR_OFF:
    handleTurnOffModeledDuration(idx, rx, op, ind);
    return getAllTimes(ind, idx);  // absolute lagged stop time stored by updateDur
  case EVIDF_MODEL_DUR_ON:
    handleTurnOnModeledDuration(idx, rx, op, ind);
    break;
  case EVIDF_MODEL_RATE_OFF:
    handleTurnOffModeledRate(idx, rx, op, ind);
    return getAllTimes(ind, idx);  // absolute lagged stop time stored by updateRate
  case EVIDF_MODEL_RATE_ON:
    handleTurnOnModeledRate(idx, rx, op, ind);
    break;
  case EVIDF_INF_RATE:
    return handleInfusionItem(idx, rx, op, ind, sortLagState(rx, op, ind));
    break;
  case EVIDF_INF_DUR:
    return getInfusionDurTime(idx, rx, op, ind);
  }
  // Sort-time lag for start/bolus events: use per-subject initial state
  return getLag(ind, ind->id, ind->cmt, getAllTimes(ind,idx), sortLagState(rx, op, ind));
}

static inline double getTime__(int idx, rx_solving_options_ind *ind, int update) {
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  int evid = getEvid(ind, idx);
  if (evid == 9) return 0.0;
  if (evid == 3) return getAllTimes(ind, idx);
  if (evid >= 10 && evid <= 99) return ind->mtime[evid-10];
  if (isObs(evid)) return getAllTimes(ind, idx);
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  if (ind->wh0 == EVID0_SSINF ||
      ind->wh0 == EVID0_SS0 ||
      ind->wh0 == EVID0_SS20){
  } else {
    // yp should be the current solve values
    //
    // Before solving the solve will be zero
    // After solving the yp will contain the solved values
    //
    if (update == 0) {
      if (ind->whI == EVIDF_INF_RATE) {
        return handleInfusionItem(idx, rx, op, ind, sortLagState(rx, op, ind));
      }
      if (ind->whI == EVIDF_INF_DUR) {
        return getInfusionDurTime(idx, rx, op, ind);
      }
      if (ind->whI == EVIDF_MODEL_RATE_OFF || ind->whI == EVIDF_MODEL_DUR_OFF) {
        return getAllTimes(ind, idx);  // absolute lagged stop time stored by updateRate/updateDur
      }
    } else {
      return getTimeCalculateInfusionTimes(idx, rx, op, ind);
    }
  }
  // Use per-subject initial state for sort-time lag; runtime uses timeThread[] directly
  return getLag(ind, ind->id, ind->cmt, getAllTimes(ind, idx), sortLagState(rx, op, ind));
}

static inline double getTime_(int idx, rx_solving_options_ind *ind) {
  return getTime__(idx, ind, 0);
}

static inline int cancelPendingDoses(rx_solving_options_ind *ind, int id) {
  int re = 0;
  for (int i = 0; i < ind->pendingDosesN[0]; ++i) {
    re = pushIgnoredDose(ind->pendingDoses[i], ind) || re;
  }
  ind->pendingDosesN[0] = 0;
  return re;
}

static inline int cancelInfusionsThatHaveStarted(rx_solving_options_ind *ind, int id, double time) {
  int re = 0;
  int wh, cmt, wh100, whI, wh0, evid;
  double amt, curTime;
  for (int i = 0; i < ind->extraDoseN[0]; ++i) {
    int cur = -1-i;
    evid = getEvid(ind, cur);
    // REprintf("Extra dose information (%d):\n", cur);
    // REprintf("\ttime: %f (curTime %f)\n", getAllTimes(ind, cur), time);
    // REprintf("\tevid: %d ", getEvid(ind, cur));
    // REprintf("\tdose: %f \n", getDose(ind, cur));
    // REprintf("================================================================================\n");
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (whI != 1 && whI != 2) {
      // not an infusion
      continue;
    }
    // infusions
    amt = getDose(ind, cur);
    curTime = getAllTimes(ind, cur);
    if (copysign(1.0, amt) > 0) {
      // an infusion start dose (f() = 0: +0 starts, -0 stops)
      bool ignore = curTime < time;
      // infusion starts after time;
      // These should still be pending
      if (ignore) {
        // REprintf("ignore!\n");
        re = pushIgnoredDose(cur, ind) || re;
      }
      i++;
      if (i >= ind->extraDoseN[0]) break;
      cur = -1-i;
      double nextAmt = getDose(ind, cur);
      evid = getEvid(ind, cur);
      int nextWhI =0;
      getWh(evid, &wh, &cmt, &wh100, &nextWhI, &wh0);
      // REprintf("pair (%d):\n", cur);
      // REprintf("\ttime: %f (curTime %f)\n", getAllTimes(ind, cur), time);
      // REprintf("\tevid: %d ", evid);
      // REprintf("\tdose: %f \n", nextAmt);
      // REprintf("================================================================================\n");
      if (amt == -nextAmt && copysign(1.0, nextAmt) < 0 && whI == nextWhI) {
        if (ignore) {
          // REprintf("ignore!\n");
          re = pushIgnoredDose(cur, ind) || re;
        }
      } else {
        i--;
      }
      continue;
    }
    // turn infusion off. Not sure what to do here. For now keep.
  }
  return re;
}

#undef cancelOrPush
#undef returnBadTime


#endif

extern "C" {
#endif

  double getTime(int idx, rx_solving_options_ind *ind);

#if defined(__cplusplus)
}
#endif
#endif
