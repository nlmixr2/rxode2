// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef __RXODE2PARSEHANDLEVID_H___
#define __RXODE2PARSEHANDLEVID_H___

#include <limits.h>
#include "rxode2parse.h"
#include "rxode2EventTranslate.h"
//#include "rxThreadData.h"
#include "rxode2dataErr.h"
#include "rxMemAlloc.h"
#include "needSortDefines.h"

#if defined(__cplusplus)
#define FLOOR(x) std::floor(x)
extern "C" {
#else
#define FLOOR(x) floor(x)
#endif

#ifndef _isrxode2parse_

  int handle_evidL(int evid, double *yp, double xout, int id, rx_solving_options_ind *ind);
  void handleTlast(double *time, rx_solving_options_ind *ind);
  double _getDur(int l, rx_solving_options_ind *ind, int backward, unsigned int *p);
  void updateExtraDoseGlobals(rx_solving_options_ind* ind);

#else
  #define _getDur _rxode2parse_getDur
  extern rx_solving_options op_global;
  extern rx_solve rx_global;
#endif

#if defined(__cplusplus)
}
#endif

// The EVIDF_*/EVID0_* evid flags live in rxode2EventTranslate.h (included above)

static inline double getDoseNumber(rx_solving_options_ind *ind, int i) {
  return getDose(ind, ind->idose[i]);
}

static inline double getDoseIndex(rx_solving_options_ind *ind, int i) {
  return (i < 0 ? getDose(ind, i) : getDose(ind, ind->ix[i]));
}

static inline double getDoseIndexPlus1(rx_solving_options_ind *ind, int i) {
  return getDoseP1(ind, ind->ix[i]);
}

static inline double getIiNumber(rx_solving_options_ind *ind, int i) {
  //return ind->ii[i];
  return getIi(ind,ind->idose[i]);
}

static inline void setDoseNumber(rx_solving_options_ind *ind, int i, int j, double value) {
  setDoseP1(ind, ind->idose[i] + j, value)
}

static inline int getDoseNumberFromIndex(rx_solving_options_ind *ind, int idx) {
  // bisection https://en.wikipedia.org/wiki/Binary_search_algorithm
  int l = 0, r = ind->ndoses-1, m=0, idose = 0;
  while(l <= r){
    m = FLOOR((l+r)/2);
    idose= ind->idose[m];
    if (idose < idx) l = m+1;
    else if (idose > idx) r = m-1;
    else return m;
  }
  return -1;
}

// ind->infPair entry for a fixed-infusion start etTrans() knows has no stop
// record -- a classic internal evid written straight into the data.  The scans
// would otherwise hand it the stop of another infusion at the same rate.
#define RX_INF_UNPAIRED INT_MIN

// Is record `i` a fixed-infusion start known to have no stop record?
static inline int isInfusionUnpaired(rx_solving_options_ind *ind, int i) {
  if (ind->infPair == NULL || i < 0 || i >= ind->n_all_times_orig) return 0;
  return ind->infPair[i] == RX_INF_UNPAIRED;
}

// Record that starts/stops the same fixed rate/duration infusion as record
// `i`, or -1 when etTrans() recorded no pairing for it.  Two infusions into
// one compartment at the same rate have records that differ only in time, so
// the start/stop scans cannot tell which stop belongs to which start; etTrans()
// records the pairing whenever those scans would get it wrong
// (nlmixr2/rxode2#1348).  The mate is re-checked so a stale table is ignored.
static inline int getInfusionMateRecord(rx_solving_options_ind *ind, int i) {
  if (ind->infPair == NULL || i < 0 || i >= ind->n_all_times_orig) return -1;
  int off = ind->infPair[i];
  if (off == 0 || off == RX_INF_UNPAIRED) return -1;
  int m = i + off;
  if (m < 0 || m >= ind->n_all_times_orig) return -1;
  if (getEvid(ind, m) != getEvid(ind, i) || getDose(ind, m) != -getDose(ind, i)) return -1;
  return m;
}

// Dose number (index into ind->idose) of the mate of dose number `l`, or -1.
static inline int getInfusionMateDoseNumber(rx_solving_options_ind *ind, int l) {
  if (ind->infPair == NULL || l < 0 || l >= ind->ndoses) return -1;
  int m = getInfusionMateRecord(ind, ind->idose[l]);
  if (m == -1) return -1;
  int ml = getDoseNumberFromIndex(ind, m);
  if (ml != -1) return ml;
  // idose is not guaranteed ascending once doses are pushed at solve time
  for (int j = 0; j < ind->ndoses; j++) {
    if (ind->idose[j] == m) return j;
  }
  return -1;
}

static inline void handleInfusionGetEndOfInfusionIndex(int idx, int *infEixds,
																											 rx_solve *rx,
                                                       rx_solving_options *op,
																											 rx_solving_options_ind *ind) {
	// the pairing etTrans() recorded, else the ordinal scan below.  A start
	// etTrans() marked as having no stop record (RX_INF_UNPAIRED) still falls
	// through to that scan: here -1 means the steady-state solve fails
	// (wrongSSDur, src/par_solve.cpp), so a classic steady-state infusion record
	// written without a stop keeps the duration the scan gives it rather than
	// turning data that solves today into a bad solve.  Only the reporting paths
	// (_getDur(), rxDfInfusionStop()) honour the marker.
	*infEixds = getInfusionMateDoseNumber(ind, idx);
	if (*infEixds > idx) return;
	int curEvid = getEvid(ind, ind->idose[idx]);
	double curAmt = getDoseNumber(ind, idx);
	int lastKnownOff = 0;
	*infEixds = -1;
	for (int j = 0; j < ind->ndoses; j++) {
		if (curEvid == getEvid(ind, ind->idose[j]) &&
				curAmt == getDoseNumber(ind, j)) {
			// get the first dose combination
			if (lastKnownOff == 0) {
				lastKnownOff=j+1;
			} else {
				lastKnownOff++;
			}
			for (int k = lastKnownOff; k < ind->ndoses; k++) {
				if (curEvid == getEvid(ind, ind->idose[k]) &&
						curAmt == -getDoseNumber(ind, k)) {
					lastKnownOff = k;
					if (j == idx) {
						*infEixds = k;
						// dur = getTime_(ind->idose[infEixds], ind);
						// dur -= getTime_(ind->idose[ind->ixds+2], ind);
						// dur2 = getIiNumber(ind, ind->ixds) - dur;
					}
					k = ind->ndoses;
				}
			}
		}
		if (*infEixds != -1) break;
	}
}

// Dose index (into ind->idose) of the record currently being handled.
// ind->ixds is the solver's running dose counter; the output/lhs pass
// (rxode2_df.cpp) calls handleTlastInline() without advancing or syncing it, so
// ixds can point at an unrelated dose there.  Recover the index from ind->idx
// whenever the record is a real (non-extra) dose, and only fall back to ixds
// for extra doses (idx < 0).  An extra dose's amount lives in extraDoseDose,
// not in idose, so there is no dose index to recover for it; callers that need
// an extra dose's infusion duration use handleTlastInlineDurExtra() instead.
// Dose number of record `idx`, or -1.  _rxPushDose() appends doses at the end
// of all_times and then re-sorts the unprocessed idose suffix by time, so idose
// is not guaranteed to stay ascending in the record index and the bisection can
// miss a dose that is there; scan for it before giving up.
static inline int getDoseNumberFromIndexScan(rx_solving_options_ind *ind, int idx) {
  int m = getDoseNumberFromIndex(ind, idx);
  if (m != -1) return m;
  for (int j = 0; j < ind->ndoses; j++) {
    if (ind->idose[j] == idx) return j;
  }
  return -1;
}

static inline int handleTlastInlineDoseIndex(rx_solving_options_ind *ind) {
  if (ind->idx < 0) return ind->ixds;
  int cur = ind->ix[ind->idx];
  // the solving pass syncs ixds before handle_evid(), so it usually already
  // matches and the bisection can be skipped
  if (ind->ixds >= 0 && ind->ixds < ind->ndoses &&
      ind->idose[ind->ixds] == cur) return ind->ixds;
  int m = getDoseNumberFromIndexScan(ind, cur);
  if (m != -1) return m;
  return ind->ixds;
}

// Is extra dose `a` later than extra dose `b`?  Ties broken by push index.
// This orders the pool for pairing, not for execution (handleExtraDose() sorts
// extraDoseTimeIdx by time, then evid, then index): the pairing below only ever
// compares records carrying the SAME amount, so any strict total order pairs
// them identically and the evid tier is not needed here.
static inline int handleTlastInlineExtraIsLater(rx_solving_options_ind *ind, int a, int b) {
  if (ind->extraDoseTime[a] != ind->extraDoseTime[b]) {
    return ind->extraDoseTime[a] > ind->extraDoseTime[b];
  }
  return a > b;
}

// Does extra dose `j` carry `amt` into the same compartment with the same rate
// type?  An on/off pair shares the compartment and whI; only the wh0 flag
// differs (EVID0_REGULAR vs EVID0_RATEADJ), so it is not compared.
static inline int handleTlastInlineExtraMatches(rx_solving_options_ind *ind, int j,
                                                int cmt, int whI, double amt) {
  if (ind->extraDoseDose[j] != amt) return 0;
  int whJ, cmtJ, wh100J, whIJ, wh0J;
  getWh(ind->extraDoseEvid[j], &whJ, &cmtJ, &wh100J, &whIJ, &wh0J);
  return cmtJ == cmt && whIJ == whI;
}

// How many extra doses carrying `amt` into that compartment come after `ref`?
static inline int handleTlastInlineExtraCountAfter(rx_solving_options_ind *ind, int ref,
                                                   int cmt, int whI, double amt) {
  int n = ind->extraDoseN[0], cnt = 0;
  for (int j = 0; j < n; ++j) {
    if (j != ref &&
        handleTlastInlineExtraMatches(ind, j, cmt, whI, amt) &&
        handleTlastInlineExtraIsLater(ind, j, ref)) cnt++;
  }
  return cnt;
}

// Infusion duration of an EXTRA dose.
// Extra doses -- the records pushDosingEvent() appends for the steady-state and
// modeled-lag infusion paths -- carry ind->idx = -1-trueIdx and live in
// ind->extraDose*, not in ind->idose, so _getDur()'s scan over idose cannot see
// them and the ixds fallback measures an unrelated record's infusion.  Pair the
// on record with its off record inside the extra-dose arrays instead.
//
// The pairing is done from the END: the last "on" belongs to the last "off",
// the one before it to the one before that, and so on.  A steady-state infusion
// longer than the inter-dose interval overlaps itself, so the pool holds more
// off records than on records -- the leading offs close infusions that started
// before the pool did.  Matching each on to the nearest following off would
// hand those to the wrong dose (an ii=12 regimen infusing over 20h reported 8h);
// counting back from the end pairs them correctly and degenerates to the
// obvious pairing when the counts are equal.
//
// Returns NA_REAL when there is no off record to pair with (a continuous
// steady-state infusion never turns off), matching _getDur()'s backward==2
// contract.  Two steady-state regimens on the same compartment at the same
// rate share one pool and cannot be told apart here, the same limitation
// _getDur() has over idose.
static inline double handleTlastInlineDurExtra(rx_solving_options_ind *ind) {
  if (ind->extraDoseN == NULL) return NA_REAL;
  int trueIdx = -1 - ind->idx;
  int n = ind->extraDoseN[0];
  if (trueIdx < 0 || trueIdx >= n) return NA_REAL;
  double curDose = ind->extraDoseDose[trueIdx];
  double curTime = ind->extraDoseTime[trueIdx];
  int wh, cmt, wh100, whI, wh0;
  getWh(ind->extraDoseEvid[trueIdx], &wh, &cmt, &wh100, &whI, &wh0);
  // how many identical infusions start after this one
  int nOnAfter = handleTlastInlineExtraCountAfter(ind, trueIdx, cmt, whI, curDose);
  // this dose ends at the off record that has exactly that many offs after it
  for (int j = 0; j < n; ++j) {
    if (!handleTlastInlineExtraMatches(ind, j, cmt, whI, -curDose)) continue;
    if (!handleTlastInlineExtraIsLater(ind, j, trueIdx)) continue;
    if (handleTlastInlineExtraCountAfter(ind, j, cmt, whI, -curDose) == nOnAfter) {
      return ind->extraDoseTime[j] - curTime;
    }
  }
  return NA_REAL;
}

// Amount and duration of a fixed rate/duration infusion record.  In rxode2 the
// amt of such a record is the infusion RATE, so the amount entered into the dose
// history is rate*duration.  Returns 0 when the record should not be entered.
static inline int handleTlastInlineInfusion(rx_solving_options_ind *ind, double *curDose, double *tinf) {
  if (curDose[0] <= 0) return 0;
  if (ind->idx < 0) {
    // extra dose: it has no idose entry, so its duration comes from the
    // extra-dose arrays (see handleTlastInlineDurExtra)
    tinf[0] = handleTlastInlineDurExtra(ind);
  } else {
    unsigned int p;
    int doseIdx = handleTlastInlineDoseIndex(ind);
    if (ind->fns->getdur) tinf[0] = ind->fns->getdur(doseIdx, ind, 2, &p);
    else tinf[0] = _getDur(doseIdx, ind, 2, &p);
  }
  if (ISNA(tinf[0])) return 0;
  curDose[0] = tinf[0] * curDose[0];
  return 1;
}

static inline int handleTlastInlineUpateDosingInformation(rx_solving_options_ind *ind, double *curDose, double *tinf) {
  switch (ind->whI) {
  case EVIDF_MODEL_RATE_ON: // modeled rate.
  case EVIDF_MODEL_DUR_ON: // modeled duration.
    // Rate already calculated and saved in the next dose record
    // InfusionRate[cmt] -= getDoseIndexPlus1(ind, ind->idx);
    *tinf = getAllTimesP1(ind, ind->idx) - getAllTimes(ind, ind->idx);
    return 1;
    break;
  case EVIDF_MODEL_RATE_OFF: // End modeled rate
  case EVIDF_MODEL_DUR_OFF: // end modeled duration
    return 0;
    break;
  case EVIDF_INF_DUR:
  case EVIDF_INF_RATE:
    return handleTlastInlineInfusion(ind, curDose, tinf);
    break;
  }
  if (ind->wh0 == EVID0_ONDOSE) {
    // evid=2 can add zero dose to turn on a compartment;
    // therefore if the current dose is zero and the next evid = 2
    // don't treat it as a new dose.
    return 0;
  }
  return 1;
}

static inline void handleTlastInline(double *time, rx_solving_options_ind *ind) {
  rx_solving_options *op = &op_global;
  double _time = *time + ind->curShift;
  int evid = 0;
  if (ind->idx < 0) {
    evid = getEvid(ind, ind->idx);
  } else {
    evid = getEvid(ind, ind->ix[ind->idx]);
  }
  if (op->neq + op->extraCmt != 0 &&
      isDose(evid) &&
      ind->cmt >= 0 &&
      ind->cmt < op->neq + op->extraCmt &&
      ind->tlastS[ind->cmt] != _time) {
    double curDose = getDoseIndex(ind, ind->idx), tinf = NA_REAL;
    if (handleTlastInlineUpateDosingInformation(ind, &curDose, &tinf) == 0) return;
    ind->dosenum++;
    ind->tlast = _time;
    ind->curDose = curDose;
    ind->curDoseS[ind->cmt] = ind->curDose;
    if (ISNA(ind->tfirst)) ind->tfirst = _time;
    ind->tlastS[ind->cmt] = _time;
    if (ISNA(ind->tfirstS[ind->cmt])) ind->tfirstS[ind->cmt] = _time;
  }
}



static inline int syncIdx(rx_solving_options_ind *ind) {
  if (ind->idx < 0) return 1; // additional dose; technically the idx doesn't relate to idose/ix
  // ind->ixds can be advanced past the last dose: handle_evid() does an
  // unconditional ind->ixds++ after handling a dose, and handleEvid1() ignores
  // syncIdx()'s return value, so a failed re-sync can leave ixds == ndoses and
  // the next dose pushes it past the end.  idose holds ndoses entries (+1 guard
  // slot), so dereferencing idose[ixds] when ixds >= ndoses reads out of bounds
  // (ASAN: heap-buffer-overflow in syncIdx).  Treat an out-of-range ixds as
  // "needs re-sync" instead of reading past the array.
  if (ind->ixds < 0 || ind->ixds >= ind->ndoses ||
      ind->ix[ind->idx] != ind->idose[ind->ixds]) {
    // bisection https://en.wikipedia.org/wiki/Binary_search_algorithm
    int m = getDoseNumberFromIndex(ind, ind->ix[ind->idx]);
    if (m != -1) {
      // REprintf("sync to %d ind->ixds from %d to %d #1 (ind->idx: %d)\n", getEvid(ind, ind->idose[m]),
      //          ind->ixds, m, ind->idx);
      ind->ixds=m;
    } else {
      //262144
      if (!(ind->err & rxErrSync)){
        ind->err += rxErrSync;
      }
      return 0;
    }
    // Need to adjust ixdsr
    for(int j = ind->ixds; j--;){
      if (ind->ix[ind->idx] == ind->idose[j]){
        ind->ixds = j;
        break;
      }
    }
    if (ind->ix[ind->idx] != ind->idose[ind->ixds]){
      for(int j = ind->ixds+1; j< ind->ndoses; j++){
        if (ind->ix[ind->idx] == ind->idose[j]){
          ind->ixds = j;
          break;
        }
      }
    }
    if (ind->ix[ind->idx] != ind->idose[ind->ixds]){
      //524288
      if (!(ind->err & rxErrSync2)){
        ind->err += rxErrSync2;
      }
      return 0;
    }
  }
  return 1;
}

static inline double getAmt(rx_solving_options_ind *ind, int id, int cmt,
                            double dose, double t, double *y) {
  if (ind->fns->f == NULL) return dose;
  double ret = ind->fns->f(id, cmt, dose, t, y);
  if (ISNA(ret)){
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    int newBadSolve = 1;
#pragma omp atomic write
    op->badSolve = newBadSolve;
    int newNaTime = 5 + 10*cmt;
#pragma omp critical
    { if (op->naTime == 0) op->naTime = newNaTime; }
  }
  return ret;
}

// A fixed-duration infusion's rate is F*amt/dur with F read once, at its start
// (rxode2#1568); evaluating a state-dependent f() again at the stop leaves a
// residual rate.  The start records the rate it added under its stop record,
// followed by the `ns` forward-sensitivity rates (d(rate)/dp, p = 1..ns), which
// the stop then removes.  `ns` is _infDurOnNs() for every entry so the stride
// is fixed; a NULL `sens` stores zeros.
static inline int _infDurOnNs(void) {
  return (_rxEsActive && _rxEsNParam > 0) ? _rxEsNParam : 0;
}

static inline void pushInfDurOn(rx_solving_options_ind *ind, double rate,
                                double *sens, int ns) {
  if (ind->idx < 0) return; // extra doses have no paired stop record
  int stop = -1;
  handleInfusionGetEndOfInfusionIndex(handleTlastInlineDoseIndex(ind), &stop,
                                      NULL, NULL, ind);
  if (stop < 0 || stop >= ind->ndoses) return;
  double rec = (double)ind->idose[stop];
  int w = 2 + ns, j;
  for (j = 0; j < ind->infDurOnN; j++) {
    if (ind->infDurOn[w*j] == rec) break; // the start was handled again
  }
  if (w*(j+1) > ind->infDurOnCap) {
    int cap = w*(j+8);
    double *p = (double*)realloc(ind->infDurOn, cap*sizeof(double));
    if (p == NULL) return; // the stop falls back to evaluating f() again
    ind->infDurOn = p;
    ind->infDurOnCap = cap;
  }
  double *e = ind->infDurOn + w*j;
  e[0] = rec;
  e[1] = rate;
  for (int k = 0; k < ns; k++) e[2+k] = (sens != NULL) ? sens[k] : 0.0;
  if (j == ind->infDurOnN) ind->infDurOnN++;
}

// Rate (and its `ns` sensitivities) the start of the infusion stopped by the
// current record added, forgetting it; returns 0 when no start recorded one.
static inline int popInfDurOn(rx_solving_options_ind *ind, double *rate,
                              double *sens, int ns) {
  if (ind->idx < 0) return 0;
  double rec = (double)ind->ix[ind->idx];
  int w = 2 + ns;
  for (int j = 0; j < ind->infDurOnN; j++) {
    double *e = ind->infDurOn + w*j;
    if (e[0] == rec) {
      *rate = e[1];
      if (sens != NULL) for (int k = 0; k < ns; k++) sens[k] = e[2+k];
      ind->infDurOnN--;
      memcpy(e, ind->infDurOn + w*ind->infDurOnN, w*sizeof(double));
      return 1;
    }
  }
  return 0;
}

// handleSS ignores the stop record of the steady-state infusion it starts and
// ends that infusion with a fixed-rate extra stop instead.  At such a stop on
// `cmt`, take the sensitivities its start recorded (under that ignored stop
// record) and the rate it added, so both can be removed; returns 0 when none
// were recorded.
static inline int popInfDurOnSS(rx_solving_options_ind *ind, int cmt,
                                double *rate, double *sens, int ns) {
  int w = 2 + ns;
  for (int j = 0; j < ind->infDurOnN; j++) {
    double *e = ind->infDurOn + w*j;
    int rec = (int)e[0], ign = 0;
    for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
      int d = ind->ignoredDoses[i];
      if (d >= 0 && d < ind->ndoses && ind->idose[d] == rec) { ign = 1; break; }
    }
    if (!ign) continue;
    int wh, c, wh100, whI, wh0;
    getWh(getEvid(ind, rec), &wh, &c, &wh100, &whI, &wh0);
    if (c != cmt || whI != EVIDF_INF_DUR) continue;
    *rate = e[1];
    if (sens != NULL) for (int k = 0; k < ns; k++) sens[k] = e[2+k];
    ind->infDurOnN--;
    memcpy(e, ind->infDurOn + w*ind->infDurOnN, w*sizeof(double));
    return 1;
  }
  return 0;
}

static inline int isIgnoredDose(rx_solving_options_ind *ind, int ixds) {
  for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
    if (ind->idx < 0 ) {
      return 0;
    } else if (ind->idx >= 0 && ind->ignoredDoses[i] == ixds) {
      return 1;
    }
  }
  return 0;
}

static inline int pushIgnoredDose(int doseIdx, rx_solving_options_ind *ind) {
  int re = 0;
  for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
    if (ind->ignoredDoses[i] == doseIdx) return 0;
  }
  if (ind->ignoredDosesN[0]+1 >= ind->ignoredDosesAllocN[0]) {
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    int allocFailed = 0;
#pragma omp critical
    {
      int *tmpI = (int*)realloc(ind->ignoredDoses, (ind->ignoredDosesN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
      if (tmpI == NULL) {
        allocFailed = 1;
      } else {
        ind->ignoredDoses = tmpI;
        ind->ignoredDosesAllocN[0] = (ind->ignoredDosesN[0]+1+EVID_EXTRA_SIZE);
        re = 1;
      }
    }
    if (allocFailed) {
#pragma omp atomic write
      op->badSolve = 1;
      return 0;
    }
#ifndef _isrxode2parse_
    // the thread's next subject re-reads the list from the globals
    updateExtraDoseGlobals(ind);
#endif
  }
  ind->ignoredDoses[ind->ignoredDosesN[0]] = doseIdx;
  ind->ignoredDosesN[0] = ind->ignoredDosesN[0]+1;
  return re;
}

// The dose number of record `r`; idose is not guaranteed ascending once doses
// are pushed at solve time, so fall back to a linear search.
static inline int getDoseNumberFromIndexAny(rx_solving_options_ind *ind, int r) {
  int l = getDoseNumberFromIndex(ind, r);
  if (l != -1) return l;
  for (int j = 0; j < ind->ndoses; j++) {
    if (ind->idose[j] == r) return j;
  }
  return -1;
}

// Is dose record `r` an infusion start that sets a compartment's rate?
static inline int isInfusionStartRecord(int wh0, int whI) {
  if (wh0 == EVID0_REGULAR) return 1;
  // a phantom modeled start still sets the rate (its stop is regular)
  return wh0 == EVID0_PHANTOM &&
    (whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON);
}

// The dose number of the stop of a modeled start `r`: the record right after
// it (getDoseIndexPlus1()); pushed doses keep that, but not idose order.
static inline int getModeledInfusionStop(rx_solving_options_ind *ind, int r,
                                         int cmt, int whI) {
  if (r + 1 >= ind->n_all_times) return -1;
  int sWh, sCmt, sWh100, sWhI, sWh0;
  getWh(getEvid(ind, r + 1), &sWh, &sCmt, &sWh100, &sWhI, &sWh0);
  if (sCmt != cmt || sWhI != whI - 2) return -1;
  return getDoseNumberFromIndexAny(ind, r + 1);
}

// The dose number of the stop of the infusion started by record `r`, or -1.
static inline int getInfusionStopDoseNumber(rx_solving_options_ind *ind,
                                            rx_solve *rx,
                                            rx_solving_options *op,
                                            int r, int cmt, int whI) {
  int l = getDoseNumberFromIndexAny(ind, r);
  if (l == -1) return -1;
  int e = -1;
  if (whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) {
    // a start with no stop record must not take a later infusion's stop
    if (getDoseNumber(ind, l) <= 0 || isInfusionUnpaired(ind, r)) return -1;
    handleInfusionGetEndOfInfusionIndex(l, &e, rx, op, ind);
  } else if (whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON) {
    e = getModeledInfusionStop(ind, r, cmt, whI);
  }
  return e;
}

// Ignore stop dose `e` when its record is still ahead of position `pos`.
static inline void ignoreStopAfter(rx_solving_options_ind *ind, int pos, int e) {
  int er = ind->idose[e];
  for (int kk = pos + 1; kk < ind->n_all_times; ++kk) {
    if (ind->ix[kk] == er) {
      pushIgnoredDose(e, ind);
      return;
    }
  }
}

// A reset (evid 3/4, ss=1) zeros InfusionRate and so cancels every running
// data-table infusion; ignore the stop records still ahead of it, or each
// would leave the compartment at -rate (nlmixr2/rxode2#1562).  `pos` is the
// reset's position in ind->ix; call before InfusionRate is zeroed.  `onlyCmt`
// limits it to one compartment (one turned off), -1 for all.
static inline void cancelRunningInfusionStops(rx_solving_options_ind *ind,
                                              rx_solve *rx,
                                              rx_solving_options *op,
                                              int pos, int neq, int onlyCmt) {
  int wh, cmt, wh100, whI, wh0;
  // an earlier evid=3 already cancelled every infusion that started before it
  for (int k = (pos < ind->n_all_times ? pos : ind->n_all_times); k--;) {
    int r = ind->ix[k];
    int evid = getEvid(ind, r);
    if (evid == 3) break;
    if (!isDose(evid)) continue;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (!isInfusionStartRecord(wh0, whI) ||
        cmt < 0 || cmt >= neq || (onlyCmt >= 0 && cmt != onlyCmt) ||
        ind->InfusionRate[cmt] == 0.0) continue;
    int e = getInfusionStopDoseNumber(ind, rx, op, r, cmt, whI);
    if (e >= 0) ignoreStopAfter(ind, pos, e);
  }
}

// The same for the infusions steady state pushes into the extra-dose pool, for
// compartment `cmt` cancelled at `time` while its pending doses are kept (an
// ss=2 dose) or when it is turned off.
// Same-rate infusions pair first in first out, so when the pool holds
// `running` more pending stops than starts, its first `running` stops belong to
// the running infusions.  Two such regimens with different durations cannot be
// told apart, the limitation handleTlastInlineDurExtra() documents.
static inline int isIgnoredExtraDose(rx_solving_options_ind *ind, int i) {
  for (int k = 0; k < ind->ignoredDosesN[0]; ++k) {
    if (ind->ignoredDoses[k] == -1-i) return 1;
  }
  return 0;
}

// Does pool stop `i` (amount `amt` at `t`) belong to an infusion running at
// `time`?  It does when the later pending stops do not outnumber the starts.
static inline int isRunningExtraInfusionStop(rx_solving_options_ind *ind,
                                             int i, int cmt, int whI,
                                             double amt, double t,
                                             double time) {
  int wh, oc, wh100, oWhI, wh0;
  int nStart = 0, nLaterStop = 0;
  for (int j = 0; j < ind->extraDoseN[0]; ++j) {
    int o = -1-j;
    if (j == i || isIgnoredExtraDose(ind, j)) continue;
    getWh(getEvid(ind, o), &wh, &oc, &wh100, &oWhI, &wh0);
    double oAmt = getDose(ind, o), ot = getAllTimes(ind, o);
    if (oc != cmt || oWhI != whI || (oAmt != amt && oAmt != -amt) ||
        ot <= time) continue;
    if (oAmt > 0) nStart++;
    else if (ot > t || (ot == t && j > i)) nLaterStop++;
  }
  return nLaterStop >= nStart;
}

static inline void cancelRunningExtraInfusionStops(rx_solving_options_ind *ind,
                                                   int cmt, double time) {
  if (ind->InfusionRate[cmt] == 0.0) return;
  int wh, c, wh100, whI, wh0;
  for (int i = 0; i < ind->extraDoseN[0]; ++i) {
    int cur = -1-i;
    if (isIgnoredExtraDose(ind, i)) continue;
    getWh(getEvid(ind, cur), &wh, &c, &wh100, &whI, &wh0);
    double amt = getDose(ind, cur), t = getAllTimes(ind, cur);
    if (c != cmt || (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) ||
        amt >= 0 || t <= time) continue;
    if (isRunningExtraInfusionStop(ind, i, cmt, whI, amt, t, time)) {
      pushIgnoredDose(cur, ind);
    }
  }
}

static inline int pushPendingDose(int doseIdx, rx_solving_options_ind *ind) {
  int re = 0;
  if (ind->pendingDosesN[0]+1 >= ind->pendingDosesAllocN[0]) {
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    int allocFailed = 0;
#pragma omp critical
    {
      int *tmpI = (int*)realloc(ind->pendingDoses, (ind->pendingDosesN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
      if (tmpI == NULL) {
        allocFailed = 1;
      } else {
        ind->pendingDoses = tmpI;
        ind->pendingDosesAllocN[0] = (ind->pendingDosesN[0]+1+EVID_EXTRA_SIZE);
        re = 1;
      }
    }
    if (allocFailed) {
#pragma omp atomic write
      op->badSolve = 1;
      return 0;
    }
  }
  ind->pendingDoses[ind->pendingDosesN[0]] = doseIdx;
  ind->pendingDosesN[0] = ind->pendingDosesN[0]+1;
  return re;
}


static inline int pushDosingEvent(double time, double amt, int evid,
                                   rx_solving_options_ind *ind) {
  int re = 0;
  if (ind->extraDoseN[0]+1 >= ind->extraDoseAllocN[0]) {
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    int allocFailed = 0;  // 0=ok, 1=partial alloc, -1=first alloc failed
#pragma omp critical
    {
      int *tmpI = (int*)realloc(ind->extraDoseTimeIdx, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
      if (tmpI == NULL) {
        allocFailed = -1;
      } else {
        ind->extraDoseTimeIdx = tmpI;

        tmpI = (int*)realloc(ind->extraDoseEvid, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
        if (tmpI == NULL) {
          allocFailed = 1;
        } else {
          ind->extraDoseEvid = tmpI;
          double * tmpD = (double*)realloc(ind->extraDoseTime, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(double));
          if (tmpD == NULL) {
            allocFailed = 1;
          } else {
            ind->extraDoseTime = tmpD;

            tmpD = (double*)realloc(ind->extraDoseDose,  (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(double));
            if (tmpD == NULL) {
              allocFailed = 1;
            } else {
              ind->extraDoseDose = tmpD;

              ind->extraDoseAllocN[0] = (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE);
              re = 1;
            }
          }
        }
      }
    }
    if (allocFailed != 0) {
      int newBadSolve = 1;
#pragma omp atomic write
      op->badSolve = newBadSolve;
      return (allocFailed == 1) ? 1 : 0;
    }
  }
  ind->extraDoseTimeIdx[ind->extraDoseN[0]] = ind->extraDoseN[0];
  ind->extraDoseTime[ind->extraDoseN[0]] = time;
  ind->extraDoseDose[ind->extraDoseN[0]] = amt;
  ind->extraDoseEvid[ind->extraDoseN[0]] = evid;
  pushPendingDose(-1-ind->extraDoseTimeIdx[ind->extraDoseN[0]], ind);
  ind->extraDoseN[0] = ind->extraDoseN[0]+1;
  ind->extraSorted = 0;
  return re;
}

static inline int pushUniqueDosingEvent(double time, double amt, int evid,
                                        rx_solving_options_ind *ind) {
  int re = 0;
  if (ind->extraDoseN[0]+1 >= ind->extraDoseAllocN[0]) {
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    int allocFailed = 0;  // 0=ok, 1=partial alloc, -1=first alloc failed
#pragma omp critical
    {
      int *tmpI = (int*)realloc(ind->extraDoseTimeIdx, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
      if (tmpI == NULL) {
        allocFailed = -1;
      }  else {
        ind->extraDoseTimeIdx = tmpI;

        tmpI = (int*)realloc(ind->extraDoseEvid, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(int));
        if (tmpI == NULL) {
          allocFailed = 1;
        } else {
          ind->extraDoseEvid = tmpI;

          double * tmpD = (double*)realloc(ind->extraDoseTime, (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(double));
          if (tmpD == NULL) {
            allocFailed = 1;
          } else {
            ind->extraDoseTime = tmpD;

            tmpD = (double*)realloc(ind->extraDoseDose,  (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE)*sizeof(double));
            if (tmpD == NULL) {
              allocFailed = 1;
            } else {
              ind->extraDoseDose = tmpD;

              ind->extraDoseAllocN[0] = (ind->extraDoseN[0]+1+EVID_EXTRA_SIZE);
            }
          }
        }
      }
    }
    if (allocFailed != 0) {
      int newBadSolve = 1;
#pragma omp atomic write
      op->badSolve = newBadSolve;
      return (allocFailed == 1) ? 1 : 0;
    }
    re = 1;
  }
  for (int i = 0; i < ind->extraDoseN[0]; ++i) {
    if (ind->extraDoseTime[i] == time &&
        ind->extraDoseDose[i] == amt &&
        ind->extraDoseEvid[i] == evid) {
      // found return early
      return re;
    }
  }
  ind->extraDoseTimeIdx[ind->extraDoseN[0]] = ind->extraDoseN[0];
  ind->extraDoseTime[ind->extraDoseN[0]] = time;
  ind->extraDoseDose[ind->extraDoseN[0]] = amt;
  ind->extraDoseEvid[ind->extraDoseN[0]] = evid;
  pushPendingDose(-1-ind->extraDoseTimeIdx[ind->extraDoseN[0]], ind);
  ind->extraDoseN[0] = ind->extraDoseN[0]+1;
  ind->extraSorted = 0;
  return re;
}

// Forward declarations: defined in rxode2parseGetTime.h (included after this header)
static inline void updateRate(int idx, rx_solving_options_ind *ind, double *yp);
static inline void updateDur(int idx, rx_solving_options_ind *ind, double *yp);
static inline int updateModeledRates(rx_solve *rx, rx_solving_options_ind *ind,
                                           int i, double *yp, double *InfusionRate);
static inline void handleInfusionGetStartOfInfusionIndex(int *startIdx, int *endIdx,
                                                         double *amt, int *idx,
                                                         rx_solve *rx, rx_solving_options *op,
                                                         rx_solving_options_ind *ind);

// Event ("jump") sensitivities: apply a 1st-order dtau/alag moving-boundary jump
// to sensitivity compartment `slot` (state esK, param p), or DEFER it.  The
// dosed compartment (esK == cmt) jumps in VALUE at the arrival time tau -- its
// reported state at an output coincident with tau is post-dose, so its
// sensitivity must be the post-jump value; apply immediately.  A NON-dosed
// compartment (esK != cmt) is physically continuous at tau -- its reported state
// at a coincident output is the pre-arrival (left-continuous) value, so its
// reported sensitivity must be the pre-jump left limit.  Its jump is genuine for
// t > tau, so we accumulate it into the per-thread pending buffer tagged with
// tau; preSolve() flushes it into yp at the first step that advances past tau.
// Deferring vs. applying at the event yields an identical yp for every t > tau
// (no integration happens in between), so this only changes the coincident-time
// output.  When the pending buffer is unavailable (e.g. op->neq == 0) fall back
// to applying immediately (old behavior).  Used by the replace/multiply dtau
// rows, whose 1st-order jump is the LAST sensitivity write of the event (no
// higher-order row reads it back), so it can be deferred out of yp immediately.
static inline void _esApplyOrDeferJump(rx_solving_options_ind *ind, double *yp,
                                       int slot, int esK, int cmt,
                                       double value, double tau) {
  if (esK == cmt || ind->esPendingJump == NULL) {
    yp[slot] += value;
    return;
  }
  ind->esPendingJump[slot] += value;
  ind->esHasPending = 1;
  ind->esPendingTau = tau;
}

// Additive-bolus variant: the same event's 2nd/3rd-order Leibniz rows read yp's
// POST-jump 1st-order sensitivity block (via dydt of a scratch copy), so the
// non-dosed 1st-order jump must be in yp while those rows run.  Apply it in place
// for ALL compartments here, and separately RECORD the non-dosed part into a
// per-event scratch `deferBuf` (indexed by slot-ns over the ns*np first-order
// block); _esMoveDeferredToPending() moves it out of yp into the pending buffer
// once the higher-order rows have run.
static inline void _esApplyJumpRecordNonDosed(double *yp, double *deferBuf,
                                              int ns, int slot, int esK, int cmt,
                                              double value) {
  yp[slot] += value;
  if (esK != cmt && deferBuf != NULL) deferBuf[slot - ns] += value;
}

// Move a recorded per-event non-dosed 1st-order jump out of yp and into the
// pending buffer, so an output coincident with tau reports the pre-jump left
// limit while preSolve() restores the post-jump value for t > tau.  No-op
// without a pending buffer (leaves the in-place jump -- old behavior).
static inline void _esMoveDeferredToPending(rx_solving_options_ind *ind, double *yp,
                                            double *deferBuf, int ns, int np,
                                            double tau) {
  if (deferBuf == NULL || ind->esPendingJump == NULL) return;
  int _any = 0;
  for (int _r = 0; _r < ns * np; _r++) {
    if (deferBuf[_r] != 0.0) {
      yp[ns + _r] -= deferBuf[_r];
      ind->esPendingJump[ns + _r] += deferBuf[_r];
      _any = 1;
    }
  }
  if (_any) { ind->esHasPending = 1; ind->esPendingTau = tau; }
}

// Event ("jump") sensitivities: physical Jacobian column J[.,cmt] (and
// optionally f_cmt), the linearized fallback of _esDtauRow() and the
// matExp() source of the 2nd-order rows.  matExp()/indLin() models
// (_rxEsUseCalcJac) read it from calc_jac, with the Jacobian row dotted with
// the state as f_cmt; ordinary ODE models take a central difference of dydt,
// with f_cmt the average of the two evaluations.  `_esJcol` (size >= ns) and
// `*_esFc` are left untouched if neither source is available; pass
// `_esFc = NULL` when no f_cmt is needed.
static inline void _esJacColCalcJac(int *_esNj, double xout, double *yp, int cmt,
                                    int ns, double *_esJcol, double *_esFc) {
  double *_esPD = (double*) calloc((size_t)ns * ns, sizeof(double));
  if (_esPD == NULL) return;
  calc_jac(_esNj, xout, yp, _esPD, (unsigned int) ns);
  double _f = 0.0;
  for (int _k = 0; _k < ns; _k++) {
    _esJcol[_k] = _esPD[_k * ns + cmt];
    _f += _esPD[cmt * ns + _k] * yp[_k];
  }
  if (_esFc != NULL) *_esFc = _f;
  free(_esPD);
}

// Ordinary ODE: central difference of dydt about yp[cmt], which yields f_cmt as
// the average of the two evaluations already made (O(eps^2), no third call).
static inline void _esJacColFd(int *_esNj, double xout, double *yp, int cmt,
                               int ns, int neq, double *_esJcol, double *_esFc) {
  double *_esF0 = (double*) calloc((size_t)neq, sizeof(double));
  double *_esF1 = (double*) calloc((size_t)neq, sizeof(double));
  if (_esF0 != NULL && _esF1 != NULL) {
    double _esXc = yp[cmt];
    double _esAx = _esXc < 0 ? -_esXc : _esXc;
    double _esEps = 6e-6 * (_esAx > 1.0 ? _esAx : 1.0);
    yp[cmt] = _esXc + _esEps; dydtEs(_esNj, xout, yp, _esF1);
    yp[cmt] = _esXc - _esEps; dydtEs(_esNj, xout, yp, _esF0);
    yp[cmt] = _esXc; // restore pre-event state
    double _esInv = 1.0 / (2.0 * _esEps);
    for (int _k = 0; _k < ns; _k++) {
      _esJcol[_k] = (_esF1[_k] - _esF0[_k]) * _esInv;
    }
    if (_esFc != NULL) *_esFc = 0.5 * (_esF0[cmt] + _esF1[cmt]);
  }
  if (_esF0 != NULL) free(_esF0);
  if (_esF1 != NULL) free(_esF1);
}

static inline void _esJacColF(int id, double xout, double *yp, int cmt, int ns,
                              int neq, double *_esJcol, double *_esFc,
                              rx_solving_options_ind *ind) {
  int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
  if (_rxEsUseCalcJac) {
    _esJacColCalcJac(_esNj, xout, yp, cmt, ns, _esJcol, _esFc);
  } else if (dydtEs != NULL) {
    _esJacColFd(_esNj, xout, yp, cmt, ns, neq, _esJcol, _esFc);
  }
}

// Is a physical Jacobian column source available for this model (see
// _esJacColF())?  Mirrors the guard the additive-bolus dtau row already used.
static inline int _esHaveJacCol(void) {
  return _rxEsUseCalcJac ? (calc_jac != NULL) : (dydtEs != NULL);
}

// State count ME()/IndF() write: the compiled one when known.
static inline int _esMeN(rx_solve *rx, int neq) {
  if (rx->op == NULL || rx->op->neq <= 0) return neq;
  return rx->op->neq;
}

// matExp()/indLin() right-hand side: the augmented rate matrix times the
// state plus forcing.  ME()/IndF() write the compiled state count (op->neq,
// column major), so the state is padded to it (as indLinME() in expm.cpp).
static inline int _esRhsFullMe(int id, double xout, double *y, int neq,
                               double *fOut, rx_solve *rx) {
  t_ME _esME = rx->fns.me;
  if (_esME == NULL) return 0;
  int _nMe = _esMeN(rx, neq);
  int _nY = _nMe > neq ? _nMe : neq;
  double *_esBuf = (double*) calloc((size_t)_nMe * _nMe + 2 * (size_t)_nY, sizeof(double));
  if (_esBuf == NULL) return 0;
  double *_esA = _esBuf, *_esFv = _esBuf + (size_t)_nMe * _nMe, *_esYa = _esFv + _nY;
  memcpy(_esYa, y, (size_t)neq * sizeof(double));
  _esME(id, xout, xout, _esA, _esYa);
  if (rx->fns.indf != NULL) rx->fns.indf(id, xout, xout, _esFv, _esYa);
  int _nK = neq < _nMe ? neq : _nMe;
  for (int _k = 0; _k < neq; _k++) fOut[_k] = 0.0;
  for (int _k = 0; _k < _nK; _k++) {
    double _fa = _esFv[_k];
    for (int _j = 0; _j < _nMe; _j++) _fa += _esA[_j * _nMe + _k] * _esYa[_j];
    fOut[_k] = _fa;
  }
  free(_esBuf);
  return 1;
}

// Full right-hand side (all neq rows, including the sensitivity equations)
// into `fOut`: dydt for ODE models, _esRhsFullMe() for matExp()/indLin()
// models.  Returns 0 (fOut untouched) when neither source is available.
static inline int _esRhsFull(int id, double xout, double *y, int neq,
                             double *fOut, rx_solving_options_ind *ind) {
  if (_rxEsUseCalcJac) {
    rx_solve *_esRx = (ind != NULL && ind->rx) ? ind->rx : &rx_global;
    return _esRhsFullMe(id, xout, y, neq, fOut, _esRx);
  }
  if (dydtEs == NULL) return 0;
  int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
  dydtEs(_esNj, xout, y, fOut);
  return 1;
}

// Physical right-hand side f(y) (rows 0..ns-1) into `fOut`.
static inline int _esRhs(int id, double xout, double *y, int ns, int neq,
                         double *fOut, rx_solving_options_ind *ind) {
  double *_esF = (double*) calloc((size_t)neq, sizeof(double));
  if (_esF == NULL) return 0;
  int _ok = _esRhsFull(id, xout, y, neq, _esF, ind);
  if (_ok) memcpy(fOut, _esF, (size_t)ns * sizeof(double));
  free(_esF);
  return _ok;
}

// Exact saltation f(x-) - f(x+) - fcCoef*[k==cmt]*f_cmt(x-) into `row`;
// returns 0 (row zeroed) when f cannot be evaluated.
static inline int _esDtauRowExact(int id, double xout, double *yp, int cmt, int ns,
                                  int neq, double xcPost, double fcCoef, double *row,
                                  rx_solving_options_ind *ind) {
  double *_esFPost = (double*) calloc((size_t)ns, sizeof(double));
  if (_esFPost == NULL) return 0;
  int _ok = _esRhs(id, xout, yp, ns, neq, row, ind);
  if (_ok) {
    double _esXc = yp[cmt];
    yp[cmt] = xcPost;
    _ok = _esRhs(id, xout, yp, ns, neq, _esFPost, ind);
    yp[cmt] = _esXc; // restore pre-event state
  }
  if (_ok) {
    double _esFc = row[cmt];
    for (int _k = 0; _k < ns; _k++) row[_k] -= _esFPost[_k];
    row[cmt] -= fcCoef * _esFc;
  } else {
    for (int _k = 0; _k < ns; _k++) row[_k] = 0.0;
  }
  free(_esFPost);
  return _ok;
}

// Event-time (dtau) saltation row for an event that sets x_cmt to `xcPost`:
//   row[k] = f_k(x-) - f_k(x+) - fcCoef*[k==cmt]*f_cmt(x-)
// (fcCoef: 0 additive, 1 replace, 1-alpha multiply).  Exact for a right-hand
// side that is nonlinear in the states; the linearization J[k][cmt]*(x- - x+)
// is used only when f itself cannot be evaluated (matExp() without ME()).
// Returns 0 (row zeroed) when no source is available.
static inline int _esDtauRow(int id, double xout, double *yp, int cmt, int ns,
                             int neq, double xcPost, double fcCoef, double *row,
                             rx_solving_options_ind *ind) {
  for (int _k = 0; _k < ns; _k++) row[_k] = 0.0;
  if (_esDtauRowExact(id, xout, yp, cmt, ns, neq, xcPost, fcCoef, row, ind)) return 1;
  if (!_esHaveJacCol()) return 0;
  double _esFc = 0.0;
  _esJacColF(id, xout, yp, cmt, ns, neq, row, fcCoef != 0.0 ? &_esFc : NULL, ind);
  double _esDx = yp[cmt] - xcPost;
  for (int _k = 0; _k < ns; _k++) row[_k] *= _esDx;
  row[cmt] -= fcCoef * _esFc;
  return 1;
}

// One side (step h) of _esDtauRowDt()'s central difference, accumulated into
// `out` with weight sgn/(2*eps).  `fm` is f(x-); `fa`/`fb`/`ys` are scratch.
static inline int _esDtauRowDtSide(int id, double xout, double *yp, int cmt, int ns,
                                   int neq, double xcPost, double gx, double h,
                                   double w, double *fm, double *fa, double *fb,
                                   double *ys, double *out,
                                   rx_solving_options_ind *ind) {
  memcpy(ys, yp, (size_t)neq * sizeof(double));
  for (int _k = 0; _k < ns; _k++) ys[_k] += h * fm[_k];
  if (!_esRhs(id, xout + h, ys, ns, neq, fa, ind)) return 0;
  ys[cmt] = xcPost + h * gx * fm[cmt];
  if (!_esRhs(id, xout + h, ys, ns, neq, fb, ind)) return 0;
  for (int _k = 0; _k < ns; _k++) {
    double _esD = fa[_k] - fb[_k];
    if (_k == cmt) _esD -= (1.0 - gx) * fa[cmt];
    out[_k] += w * _esD;
  }
  return 1;
}

// d/dtau of the _esDtauRow() saltation along the trajectory (x- moves with
// f(x-) and explicit time; x+_c = g(x-_c) moves with gx*f_c(x-), gx = dg/dx_c),
// by a central difference.  The 2nd-order dtau rows need it when q also drives
// the event time; it vanishes only for a linear, autonomous right-hand side.
static inline int _esDtauRowDt(int id, double xout, double *yp, int cmt, int ns,
                               int neq, double xcPost, double gx, double *out,
                               rx_solving_options_ind *ind) {
  double *_esBuf = (double*) calloc((size_t)ns * 3 + (size_t)neq, sizeof(double));
  if (_esBuf == NULL) return 0;
  double *_esFm = _esBuf, *_esFa = _esBuf + ns, *_esFb = _esBuf + 2 * ns;
  double *_esYs = _esBuf + 3 * ns;
  double _esAt = xout < 0 ? -xout : xout;
  double _esEps = 6e-6 * (_esAt > 1.0 ? _esAt : 1.0);
  for (int _k = 0; _k < ns; _k++) out[_k] = 0.0;
  int _ok = _esRhs(id, xout, yp, ns, neq, _esFm, ind) &&
    _esDtauRowDtSide(id, xout, yp, cmt, ns, neq, xcPost, gx, _esEps, 0.5 / _esEps,
                     _esFm, _esFa, _esFb, _esYs, out, ind) &&
    _esDtauRowDtSide(id, xout, yp, cmt, ns, neq, xcPost, gx, -_esEps, -0.5 / _esEps,
                     _esFm, _esFa, _esFb, _esYs, out, ind);
  free(_esBuf);
  return _ok;
}

// dLagJac output: G[k][q] = d(f_k)/dq (total) for each lag compartment
// (cmt*(ns*np2) + k*np2 + q), then np2 slots mapping each calcSens2 index to
// its calcSens index (-1 when absent), then a flag that is 1 when G is
// complete (0 for matExp(), which has no symbolic right-hand side).  Caller
// frees.
static inline double *_esRhsQ(int id, double xout, double *y, int ns, int np2) {
  size_t _n = (size_t)ns * ns * np2;
  double *_esG = (double*) calloc(_n + (size_t)np2 + 1, sizeof(double));
  if (_esG == NULL) return NULL;
  for (int _q = 0; _q < np2; _q++) _esG[_n + _q] = -1.0;
  dLagJacEs(id, xout, y, _esG);
  return _esG;
}

static inline int _esRhsQOk(double *G, int ns, int np2) {
  return G != NULL && G[(size_t)ns * ns * np2 + np2] == 1.0;
}

static inline int _esQToP(double *G, int ns, int np, int np2, int q) {
  if (G == NULL) return -1;
  int _p = (int) G[(size_t)ns * ns * np2 + q];
  return (_p >= 0 && _p < np) ? _p : -1;
}

// Overwrite G[cmt][.][q] with the sensitivity rows of the full right-hand side
// (dS^q_k/dt = d(f_k)/dq) for every q that is also a calcSens parameter; this
// covers matExp(), which has no symbolic d(f_k)/dq table.
static inline void _esGOverlay(int id, double xout, double *y, int ns, int np,
                               int np2, int neq, int cmt, double *G,
                               rx_solving_options_ind *ind) {
  if (G == NULL) return;
  double *_esR = (double*) calloc((size_t)neq, sizeof(double));
  if (_esR == NULL) return;
  if (_esRhsFull(id, xout, y, neq, _esR, ind)) {
    for (int _q = 0; _q < np2; _q++) {
      int _p = _esQToP(G, ns, np, np2, _q);
      if (_p < 0) continue;
      for (int _k = 0; _k < ns; _k++) {
        G[cmt * (ns * np2) + _k * np2 + _q] = _esR[ns + _p * ns + _k];
      }
    }
  }
  free(_esR);
}

// State shared by the _esReplMult2() term helpers.
typedef struct {
  double *dLag, *dF, *d2Lag, *d2F, *dLagQ, *dFQ; // event-parameter derivatives
  double *rPre, *rFix, *rPost;                    // full RHS: pre, fixed-time post, post
  double *dDt, *D, *fm;                           // d(D)/dtau, saltation D, f(x-)
  double *yPre, *map;
  int cmt, ns, np, np2, isMult, haveR, haveDt;
  double gx, rawAmt, xc;
} _esRm2;

// Fixed-time d(gp_p)/dq on the event row.
static inline double _esRm2Value(const _esRm2 *s, int p, int q, int pq) {
  int c = s->cmt, ns = s->ns, np = s->np, np2 = s->np2;
  double d2F = s->d2F[c * (np * np2) + p * np2 + q];
  if (!s->isMult) return s->rawAmt * d2F;
  double sqc = (pq >= 0) ? s->yPre[ns + pq * ns + c] : 0.0;
  return s->rawAmt * (s->dFQ[c * np2 + q] * s->yPre[ns + p * ns + c] +
                      sqc * s->dF[c * np + p] + s->xc * d2F);
}

// Fixed-time d/dq of D_k*tau_p; d(D_k)/dq comes from d(f_k)/dq = dS^q_k/dt.
static inline double _esRm2Lag(const _esRm2 *s, int p, int q, int pq, int k) {
  int c = s->cmt, ns = s->ns, np = s->np, np2 = s->np2;
  double tp = s->dLag[c * np + p];
  double t = s->D[k] * s->d2Lag[c * (np * np2) + p * np2 + q];
  if (tp == 0.0 || !s->haveR || pq < 0) return t;
  int gi = ns + pq * ns + k;
  double dDq = s->rPre[gi] - s->rFix[gi];
  if (k == c) {
    dDq -= (1.0 - s->gx) * s->rPre[gi];
    if (s->isMult) dDq += s->rawAmt * s->dFQ[c * np2 + q] * s->fm[c];
  }
  return t + dDq * tp;
}

// Moving-boundary term when q also drives the event time.
static inline double _esRm2Move(const _esRm2 *s, int p, int q, int k) {
  int c = s->cmt, ns = s->ns, np = s->np;
  double tq = s->dLagQ[c * s->np2 + q];
  if (tq == 0.0 || !s->haveDt) return 0.0;
  int gi = ns + p * ns + k;
  double l = (k == c ? s->gx : 1.0) * s->rPre[gi] - s->rPost[gi] +
    s->dDt[k] * s->dLag[c * np + p];
  if (k == c && s->isMult) l += s->rawAmt * s->dF[c * np + p] * s->fm[c];
  return l * tq;
}

static inline int getAddlParentPosition(rx_solving_options_ind *ind);

// An event-sensitivity derivative of alag() (dLagEs, d2LagEs, dLagQEs) of
// subject `id`, evaluated as getLag() evaluates alag(): an addl repeat reads
// its nocb covariates at the dose record it repeats (rxode2parseGetTime.h)
static inline void rxEsLag(t_dLag fn, int id, double t, double *y, double *out) {
  rx_solving_options_ind *ind = &(rx_global.subjects[id]);
  ind->lagParent = getAddlParentPosition(ind) + 1;
  fn(id, t, y, out);
  ind->lagParent = 0;
}

// Fill the event-parameter derivative tables at the pre-event state.
static inline void _esRm2Tables(_esRm2 *s, int id, double xout) {
  if (dLagEs != NULL) rxEsLag(dLagEs, id, xout, s->yPre, s->dLag);
  if (dF != NULL) dF(id, xout, s->yPre, s->dF);
  if (d2LagEs != NULL) rxEsLag(d2LagEs, id, xout, s->yPre, s->d2Lag);
  if (d2FEs != NULL) d2FEs(id, xout, s->yPre, s->d2F);
  if (dLagQEs != NULL) rxEsLag(dLagQEs, id, xout, s->yPre, s->dLagQ);
  if (dFQEs != NULL) dFQEs(id, xout, s->yPre, s->dFQ);
}

// Full right-hand side before the event, after it at fixed time (S+ =
// gx*S_c- + gp on the event row) and after the full 1st-order jump.  `y` is
// neq scratch.
static inline void _esRm2Rhs(_esRm2 *s, int id, double xout, double xcPost,
                             int neq, double *y, rx_solving_options_ind *ind) {
  int c = s->cmt, ns = s->ns, np = s->np;
  s->haveR = _esRhsFull(id, xout, s->yPre, neq, s->rPre, ind);
  if (s->haveR) memcpy(s->fm, s->rPre, (size_t)ns * sizeof(double));
  memcpy(y, s->yPre, (size_t)neq * sizeof(double));
  y[c] = xcPost;
  for (int _p = 0; _p < np; _p++) {
    double _gp = s->rawAmt * s->dF[c * np + _p] * (s->isMult ? s->xc : 1.0);
    y[ns + _p * ns + c] = s->gx * s->yPre[ns + _p * ns + c] + _gp;
  }
  if (s->haveR) s->haveR = _esRhsFull(id, xout, y, neq, s->rFix, ind);
  for (int _p = 0; _p < np; _p++) {
    double _tp = s->dLag[c * np + _p];
    for (int _k = 0; _k < ns; _k++) y[ns + _p * ns + _k] += s->D[_k] * _tp;
  }
  if (s->haveR) s->haveR = _esRhsFull(id, xout, y, neq, s->rPost, ind);
}

// Scratch size and layout for _esReplMult2(); returns the neq scratch state.
static inline size_t _esRm2Size(int ns, int np, int np2, int neq) {
  size_t _nsnp = (size_t)ns * np;
  return 2 * _nsnp * (1 + (size_t)np2) + 2 * (size_t)ns * np2 +
    4 * (size_t)neq + 3 * (size_t)ns;
}

static inline double *_esRm2Init(_esRm2 *s, double *buf, int ns, int np, int np2,
                                 int neq) {
  size_t _nsnp = (size_t)ns * np, _nsq = (size_t)ns * np2;
  s->ns = ns; s->np = np; s->np2 = np2;
  s->dLag = buf; s->dF = s->dLag + _nsnp;
  s->d2Lag = s->dF + _nsnp; s->d2F = s->d2Lag + _nsnp * np2;
  s->dLagQ = s->d2F + _nsnp * np2; s->dFQ = s->dLagQ + _nsq;
  s->rPre = s->dFQ + _nsq; s->rFix = s->rPre + neq; s->rPost = s->rFix + neq;
  s->dDt = s->rPost + neq; s->D = s->dDt + ns; s->fm = s->D + ns;
  return s->fm + ns;
}

// Does any calcSens2 parameter move this event's time?
static inline int _esRm2AnyLagQ(const _esRm2 *s) {
  for (int _q = 0; _q < s->np2; _q++) {
    if (s->dLagQ[s->cmt * s->np2 + _q] != 0.0) return 1;
  }
  return 0;
}

// d(D)/dtau into s->dDt when q can move the event time; 1 when available.
static inline int _esRm2HaveDt(_esRm2 *s, int id, double xout, double xcPost,
                               int neq, int hasRow, rx_solving_options_ind *ind) {
  if (!hasRow || !s->haveR || !_esRm2AnyLagQ(s)) return 0;
  return _esDtauRowDt(id, xout, s->yPre, s->cmt, s->ns, neq, xcPost, s->gx, s->dDt, ind);
}

// Add the S^{pq} increments into yp (layout: matExp p-outer, ODE q-outer).
static inline void _esRm2Apply(const _esRm2 *s, double *yp, int hasRow) {
  int ns = s->ns, np = s->np, np2 = s->np2;
  for (int _p = 0; _p < np; _p++) {
    for (int _q = 0; _q < np2; _q++) {
      int _pq = _esQToP(s->map, ns, np, np2, _q);
      for (int _k = 0; _k < ns; _k++) {
        double _t = _esRm2Move(s, _p, _q, _k);
        if (_k == s->cmt) _t += _esRm2Value(s, _p, _q, _pq);
        if (hasRow) _t += _esRm2Lag(s, _p, _q, _pq, _k);
        if (_t == 0.0) continue;
        int _c2 = _rxEsUseCalcJac ? (ns * (1 + np) + _k + ns * (_p * np2 + _q)) :
          (ns * (1 + np) + _k + ns * (_p + _q * np));
        yp[_c2] += _t;
      }
    }
  }
}

// Second-order jump of a replace (gx = 0) or multiply (gx = alpha) event at
// tau.  The 1st-order map is S^p_c+ = gx*S^p_c- + gp_p + D_c*tau_p, S^p_k+ =
// S^p_k- + D_k*tau_p with D the _esDtauRow() saltation and gp_p = d(F*amt)/dp
// (times x_c for multiply).  Differentiating it wrt q at fixed time and adding
// the moving-boundary term (when tau_q != 0) gives the S^{pq} increments added
// here; the caller has already applied gx*S^{pq}_c-.  d(f_k)/dq and dS^p/dt
// are sensitivity rows of the full right-hand side (_esRhsFull), so ODE and
// matExp() models share the formula.  `yPre` is the full pre-event state;
// `row` (D) may be NULL when the event time is fixed.
static inline void _esReplMult2(int id, double xout, double *yp, double *yPre,
                                int cmt, int ns, int np, int neq, double gx,
                                double xcPost, double rawAmt, int isMult,
                                double *row, rx_solving_options_ind *ind) {
  int np2 = _rxEsNParam2;
  if (np2 <= 0 || dLagJacEs == NULL || ns * (1 + np) + ns * np * np2 > neq) return;
  double *_esBuf = (double*) calloc(_esRm2Size(ns, np, np2, neq), sizeof(double));
  double *_esMap = _esRhsQ(id, xout, yPre, ns, np2);
  if (_esBuf != NULL && _esMap != NULL) {
    _esRm2 s;
    double *_esY = _esRm2Init(&s, _esBuf, ns, np, np2, neq);
    s.yPre = yPre; s.map = _esMap;
    s.cmt = cmt; s.isMult = isMult;
    s.gx = gx; s.rawAmt = rawAmt; s.xc = yPre[cmt];
    _esRm2Tables(&s, id, xout);
    if (row != NULL) memcpy(s.D, row, (size_t)ns * sizeof(double));
    _esRm2Rhs(&s, id, xout, xcPost, neq, _esY, ind);
    s.haveDt = _esRm2HaveDt(&s, id, xout, xcPost, neq, row != NULL, ind);
    _esRm2Apply(&s, yp, row != NULL);
  }
  free(_esBuf);
  free(_esMap);
}

// Second-order infusion-boundary jump (Phase F/H1's remaining infusion gap):
// a fixed-rate/duration infusion whose START or STOP time is shifted by a
// modeled alag jumps InfusionRate[cmt] by a FIXED (p,q-independent) amount
// `dtmp` at the lag-shifted boundary time. The validated 1st-order formula
// (see EVIDF_INF_DUR/EVIDF_INF_RATE/EVIDF_MODEL_RATE_ON etc.) is
// `[S^p]_cmt(tau) = -dtmp*dLag_p[cmt]` -- ONLY the DOSED compartment jumps
// in VALUE (unlike the additive-bolus dtau row, a forcing-jump does not
// couple to other states through the physical Jacobian at the instant of
// the jump: S^p_k for k != cmt stays continuous, picking up only a KINK --
// a jump in its own time-derivative, not its value -- since
// dS^p_k/dt = sum_l J[k][l]*S^p_l depends on the now-discontinuous S^p_cmt).
//
// Applying the same "jump condition one level up" derivation used for the
// additive-bolus dtau row (treating S^p_cmt itself as the jumping quantity)
// gives, for the FIXED-forcing-jump case, restricted to k=cmt:
//   [S^{p,q}]_cmt(tau) = -dtmp*d2Lag[p][q][cmt]                (product rule)
//                        - dLag_q[cmt] * (g+_cmt(tau) - g-_cmt(tau))  (Leibniz)
// where g_k = dS^p_k/dt (the RHS of S^p_k's own sensitivity ODE).
//
// CRITICAL EXTRA PIECE (found by FD on a depot-infused/central-observed
// model, i.e. cmt coupled to OTHER states -- every earlier isolated test
// happened to observe the SAME compartment being infused, which hid this):
// even though S^p_k (k != cmt) has NO value jump at 1st order, its SECOND
// derivative wrt q at FIXED time DOES pick up a Leibniz-style value jump,
// by the same "kink whose location moves with q" mechanism applied to
// dS^p_k/dt's OWN jump (proportional to the cmt jump, via the k-th row of
// the Jacobian) instead of to S^p_cmt directly:
//   [S^{p,q}]_k(tau) += -dLag_q[cmt] * (g+_k(tau) - g-_k(tau))   for ALL k
// (no product-rule term for k != cmt: dtmp/Delta only ever affects cmt
// directly, so there is nothing else to differentiate for those rows).
//
// `preState` must be captured by the caller (`_esInfusionDydtPre()`) BEFORE
// dtmp was applied to InfusionRate[cmt] and before the 1st-order jump was
// applied to yp; this function reads the CURRENT (already-updated)
// yp/InfusionRate for the "post" side, so no scratch-copy is needed here
// (unlike the additive-bolus case, InfusionRate is not part of yp itself).
//
// matExp()/indLin() models: dydtEs is a no-op stub, but (same trick as the
// additive-bolus dtau row's own matExp fix) indLin's premise is a physical
// Jacobian CONSTANT over the interval, so g+_k - g-_k = sum_l
// J[k][l]*(S^p_l|post - S^p_l|pre) exactly -- computed from the SAME
// calc_jac source `_esJacColF` uses, dotted against `preState` (here the
// pre-jump 1st-order sensitivity BLOCK, not a dydt snapshot -- see
// `_esInfusionDydtPre()`) and the current (already post-1st-order-jump) yp.
// Compartment layout is ALSO model-type-specific here, same reason as the
// dtau row (rxSensMatExp: p-outer/q-inner; ordinary ODE models via
// rxExpandSens2_: q-outer/p-inner) -- this row's own 3-term-only piece is
// asymmetric in (p,q) (gated on dtmp/dLag_p, not symmetric like d2F), so
// the per-model-type index matters here too, not just after adding the
// Leibniz term (unlike d2F, which never needed this because its own values
// are symmetric in (p,q) regardless of which slot receives them).
//
// SAFETY GUARD (found by FD, 2026-07-01): this derivation implicitly treats
// `dtmp` (the InfusionRate CHANGE at this event) as p,q-INDEPENDENT, valid
// for a fixed-rate/duration infusion (EVIDF_INF_RATE/DUR) but FALSE at the
// MODEL_RATE_ON/OFF and MODEL_DUR_ON/OFF events, where `tmp` IS the modeled
// rate value itself (tmp = +-F*amt/dur) and so genuinely depends on q
// whenever F or dur is modeled with q-dependence. The missing piece is an
// additional `-[d(tmp)/dq]*dLag_p[cmt]` cross term (confirmed wrong by FD
// when omitted). ALSO, when p ITSELF drives F/dur, the g+/g- (dS^p_k/dt)
// computation here runs BEFORE this same event's continuous-forcing code
// (dRate/dDur additions to InfusionRate) has executed for THIS event, so
// g+ is missing that just-turned-on forcing contribution -- an ordering
// issue, not just a missing term (confirmed wrong by FD: an alag+modeled
// -duration-only model, no F, still gave S^{tlag,tinf} off by ~8% even
// after guarding q alone). Rather than derive the full multi-parameter
// cross terms and fix the evaluation order, this SKIPS (leaves 0) any
// (p,q) pair where EITHER p or q drives F or dur at this cmt (checked via
// dF/dDurEs for p, dFQEs/dDurQEs for q) -- i.e. exactly the combination
// where the "dtmp constant" / "forcing already applied" assumptions break
// down -- shipping a documented incompleteness rather than a silently
// wrong value.
static inline void _esInfusionBoundary2ndOrder(int id, double xout, double *yp,
                                               int cmt, int ns, int neq,
                                               double dtmp, double *preState) {
  if (preState == NULL) return;
  if (!_rxEsUseCalcJac && dydtEs == NULL) return;
  if (_rxEsUseCalcJac && calc_jac == NULL) return;
  if (d2LagEs == NULL || dLagQEs == NULL) return;
  int np = _rxEsNParam, np2 = _rxEsNParam2;
  if (np2 <= 0) return;
  if (ns * (1 + np) + ns * np * np2 > neq) return;
  double *_d2LagB = (double*) calloc((size_t)ns * np * np2, sizeof(double));
  double *_dLagQB = (double*) calloc((size_t)ns * np2, sizeof(double));
  double *_dydtPost = NULL;  // ODE source for g+
  double *_fullJac = NULL;   // matExp source for g+ - g- (constant Jacobian)
  // Safety-guard tables: does p (calcSens-indexed) or q (calcSens2-indexed)
  // drive F/dur at this cmt?
  double *_fPGuard = (double*) calloc((size_t)ns * np, sizeof(double));
  double *_durPGuard = (double*) calloc((size_t)ns * np, sizeof(double));
  double *_fqGuard = (double*) calloc((size_t)ns * np2, sizeof(double));
  double *_durQGuard = (double*) calloc((size_t)ns * np2, sizeof(double));
  if (dF != NULL && _fPGuard != NULL) dF(id, xout, yp, _fPGuard);
  if (dDurEs != NULL && _durPGuard != NULL) dDurEs(id, xout, yp, _durPGuard);
  if (dFQEs != NULL && _fqGuard != NULL) dFQEs(id, xout, yp, _fqGuard);
  if (dDurQEs != NULL && _durQGuard != NULL) dDurQEs(id, xout, yp, _durQGuard);
  if (_rxEsUseCalcJac) {
    _fullJac = (double*) calloc((size_t)ns * ns, sizeof(double));
    if (_fullJac != NULL) {
      int _esNjF[2]; _esNjF[0] = neq; _esNjF[1] = id;
      calc_jac(_esNjF, xout, yp, _fullJac, (unsigned int) ns);
    }
  } else {
    _dydtPost = (double*) calloc((size_t)neq, sizeof(double));
    if (_dydtPost != NULL) {
      int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
      dydtEs(_esNj, xout, yp, _dydtPost);
    }
  }
  int _haveG = _rxEsUseCalcJac ? (_fullJac != NULL) : (_dydtPost != NULL);
  if (_d2LagB != NULL && _dLagQB != NULL && _haveG) {
    rxEsLag(d2LagEs, id, xout, yp, _d2LagB);
    rxEsLag(dLagQEs, id, xout, yp, _dLagQB);
    for (int _p = 0; _p < np; _p++) {
      // Safety guard: skip if tmp might depend on p (see comment above).
      if ((_fPGuard != NULL && _fPGuard[cmt * np + _p] != 0.0) ||
          (_durPGuard != NULL && _durPGuard[cmt * np + _p] != 0.0)) {
        continue;
      }
      for (int _q = 0; _q < np2; _q++) {
        // Safety guard: skip if tmp might depend on q (see comment above).
        if ((_fqGuard != NULL && _fqGuard[cmt * np2 + _q] != 0.0) ||
            (_durQGuard != NULL && _durQGuard[cmt * np2 + _q] != 0.0)) {
          continue;
        }
        double _d2LagPQ = _d2LagB[cmt * (np * np2) + _p * np2 + _q];
        double _dLagQq = _dLagQB[cmt * np2 + _q];
        int _c2cmt = _rxEsUseCalcJac ?
          (ns * (1 + np) + cmt + ns * (_p * np2 + _q)) :
          (ns * (1 + np) + cmt + ns * (_p + _q * np));
        yp[_c2cmt] += -dtmp * _d2LagPQ;
        if (_dLagQq != 0.0) {
          for (int _esK = 0; _esK < ns; _esK++) {
            double _gdiff;
            if (_rxEsUseCalcJac) {
              double _acc = 0.0;
              for (int _esL = 0; _esL < ns; _esL++) {
                double _dS = yp[ns + _p * ns + _esL] - preState[_p * ns + _esL];
                _acc += _fullJac[_esK * ns + _esL] * _dS;
              }
              _gdiff = _acc;
            } else {
              _gdiff = _dydtPost[ns + _p * ns + _esK] - preState[ns + _p * ns + _esK];
            }
            int _c2 = _rxEsUseCalcJac ?
              (ns * (1 + np) + _esK + ns * (_p * np2 + _q)) :
              (ns * (1 + np) + _esK + ns * (_p + _q * np));
            yp[_c2] += -_gdiff * _dLagQq;
          }
        }
      }
    }
  }
  if (_d2LagB != NULL) free(_d2LagB);
  if (_dLagQB != NULL) free(_dLagQB);
  if (_dydtPost != NULL) free(_dydtPost);
  if (_fullJac != NULL) free(_fullJac);
  if (_fqGuard != NULL) free(_fqGuard);
  if (_durQGuard != NULL) free(_durQGuard);
  if (_fPGuard != NULL) free(_fPGuard);
  if (_durPGuard != NULL) free(_durPGuard);
}

// Captures the state needed for `_esInfusionBoundary2ndOrder()`'s Leibniz
// term, BEFORE an infusion-boundary event mutates InfusionRate/yp: for ODE
// models, dS^p_./dt via dydtEs(); for matExp models (dydtEs is a no-op
// stub), the pre-jump 1st-order sensitivity BLOCK itself (same "constant
// Jacobian" trick as the additive-bolus dtau row's own matExp fix).
static inline double *_esInfusionDydtPre(int id, double xout, double *yp, int neq) {
  // SAFETY GUARD (found by git-bisecting a real C stack overflow crash,
  // 2026-07-01): every call site invokes this UNCONDITIONALLY, before any
  // `_rxEsActive` check, so it ran even for models with eventSens entirely
  // inactive. For an ODE model this meant calling `dydtEs()` (an alias for
  // the model's own compiled `dydt()`) -- but `handle_evid()` is itself
  // invoked FROM WITHIN `dydt()` for modeled-rate/duration events, so this
  // created unbounded re-entrant recursion into `dydt()` whenever a
  // MODEL_RATE_ON/MODEL_DUR_ON event fired on ANY model with modeled
  // rate()/dur(), active eventSens or not -- confirmed via `git bisect` to
  // this function's introducing commit, reproduced as a genuine "C stack
  // overflow" on a plain (non-eventSens) model using the classic `lsode`
  // solver (recursion depth is solver/step-count dependent, explaining why
  // it only manifested for specific method+dataset combinations). The
  // `_rxEsUseCalcJac` branch had a parallel latent bug: it `memcpy`s
  // `_ns*_np` doubles out of `yp` using POSSIBLY-STALE `_rxEsNState`/
  // `_rxEsNParam` dims left over from an earlier, unrelated active solve,
  // which could read past `yp`'s actual (`neq`-sized) allocation for the
  // CURRENT model. Gating on `_rxEsActive` here fixes both: no eventSens
  // means no jump-sensitivity information is needed, so there is nothing
  // for this function's caller to consume regardless.
  if (!_rxEsActive) return NULL;
  if (_rxEsUseCalcJac) {
    int _ns = _rxEsNState, _np = _rxEsNParam;
    if (_np <= 0 || _ns <= 0) return NULL;
    double *_pre = (double*) calloc((size_t)_ns * _np, sizeof(double));
    if (_pre != NULL) {
      memcpy(_pre, yp + _ns, (size_t)_ns * _np * sizeof(double));
    }
    return _pre;
  }
  if (dydtEs == NULL) return NULL;
  double *_pre = (double*) calloc((size_t)neq, sizeof(double));
  if (_pre != NULL) {
    int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
    dydtEs(_esNj, xout, yp, _pre);
  }
  return _pre;
}

// F*amt of a fixed-duration infusion record, read at its start's record
// (defined in rxode2parseGetTime.h)
static inline double getInfusionDurAmt(rx_solving_options_ind *ind, int id, int cmt,
                                       double amt, double xout, double *yp);

// Dose-time sensitivities tlast()/tfirst() (tad()/tafd()) read in the
// sensitivity right-hand side as _rxTlS(i): the sensitivity of the
// (lag-shifted) time of the last dose into each state and into any state,
// then of the first dose likewise.  Slot k = cmt0, ns for any state, plus
// ns + 1 for tfirst; i = k*np + p (first order), then
// 2*(ns + 1)*np + k*np*np2 + p*np2 + q (second order, calcSens2 index q).
static inline int _esTlNp2(int ns, int np, int neq) {
  int np2 = _rxEsNParam2;
  return (np2 > 0 && ns * (1 + np) + ns * np * np2 <= neq) ? np2 : 0;
}

// EVID 3 clears tlast (not tfirst): zero its slots.
static inline void _esTlReset(rx_solving_options_ind *ind, int neq) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _esTlNp2(ns, np, neq);
  if (ind->esTlS == NULL || ind->esTlSCap < 2 * (ns + 1) * np * (1 + np2)) return;
  memset(ind->esTlS, 0, (size_t)(ns + 1) * np * sizeof(double));
  memset(ind->esTlS + 2 * (ns + 1) * np, 0, (size_t)(ns + 1) * np * np2 * sizeof(double));
}

// The moved dose time (tau_p = dLag, tau_pq = d2Lag of cmt c) into slot k.
static inline void _esTlSet(double *b, int k, int c, int ns, int np, int np2,
                            const double *dLag, const double *d2Lag) {
  memcpy(b + k * np, dLag + c * np, (size_t)np * sizeof(double));
  if (np2 > 0) {
    memcpy(b + 2 * (ns + 1) * np + k * (np * np2), d2Lag + c * (np * np2),
           (size_t)np * np2 * sizeof(double));
  }
}

// Dose-history values a dose updates (handleTlastInline()), swapped to
// evaluate the right-hand side before or after it.
typedef struct {
  double tlast, tlastS, tfirst, tfirstS, curDose, curDoseS;
  int dosenum;
} _esTlHist;

static inline void _esTlSwap(rx_solving_options_ind *ind, int c, _esTlHist *h) {
  _esTlHist o = {ind->tlast, ind->tlastS[c], ind->tfirst, ind->tfirstS[c],
                 ind->curDose, ind->curDoseS[c], ind->dosenum};
  ind->tlast = h->tlast; ind->tlastS[c] = h->tlastS;
  ind->tfirst = h->tfirst; ind->tfirstS[c] = h->tfirstS;
  ind->curDose = h->curDose; ind->curDoseS[c] = h->curDoseS;
  ind->dosenum = h->dosenum;
  *h = o;
}

// A dose whose time is not tracked (eg into a compartment past the
// sensitivity states) becomes the last dose into any state: zero the
// any-state slots it now owns (and tfirst()'s, when it was the first).
static inline void _esTlUntracked(rx_solving_options_ind *ind, int neq, int firstAny) {
  int ns = _rxEsNState, np = _rxEsNParam;
  int np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
  if (ind->esTlS == NULL || np <= 0 || ind->esTlSCap < 2 * (ns + 1) * np * (1 + np2)) return;
  for (int j = 0; j < 1 + firstAny; j++) {
    int k = j == 0 ? ns : 2 * ns + 1;
    memset(ind->esTlS + k * np, 0, (size_t)np * sizeof(double));
    memset(ind->esTlS + 2 * (ns + 1) * np + k * np * np2, 0, (size_t)np * np2 * sizeof(double));
  }
}

// One dose's dose-time sensitivity work: dims, the alag() derivatives of
// the event (tau_p = L, tau_q = LQ, tau_pq = L2), the full right-hand side
// before it and the dose history before it.
typedef struct {
  int id, neq, c, ns, np, np2;
  double xout;
  double *yp, *L, *LQ, *L2, *rPre;
  _esTlHist h;
  rx_solving_options_ind *ind;
} _esTl;

// d(dF)/dt along x' (= rPre) at a fixed dose history, central difference;
// dF = f(x; -) - f(x; +).
static inline void _esTlDFdt(_esTl *s, double *ys, double *rS, double *dFt) {
  double at = s->xout < 0 ? -s->xout : s->xout;
  double eps = 6e-6 * (at > 1.0 ? at : 1.0);
  for (int sg = -1; sg <= 1; sg += 2) {
    memcpy(ys, s->yp, (size_t)s->neq * sizeof(double));
    for (int k = 0; k < s->ns; k++) ys[k] += sg * eps * s->rPre[k];
    for (int side = 0; side < 2; side++) {
      if (side == 1) _esTlSwap(s->ind, s->c, &(s->h));
      _esRhsFull(s->id, s->xout + sg * eps, ys, s->neq, rS, s->ind);
      if (side == 1) _esTlSwap(s->ind, s->c, &(s->h));
      double w = (side == 1 ? 0.5 : -0.5) * sg / eps;
      for (int k = 0; k < s->ns; k++) dFt[k] += w * rS[k];
    }
  }
}

// Second-order part of _esTlJump() (ODE layout); rPost = full right-hand side
// after the dose at S-, rS scratch.
static inline void _esTlJump2(_esTl *s, const double *dF, const double *rPost,
                              double *ys, double *rS, const double *map,
                              const double *dFt) {
  int ns = s->ns, np = s->np, np2 = s->np2, c = s->c;
  memcpy(ys, s->yp, (size_t)s->neq * sizeof(double));
  for (int p = 0; p < np; p++) {
    for (int k = 0; k < ns; k++) ys[ns + p * ns + k] += dF[k] * s->L[c * np + p];
  }
  _esRhsFull(s->id, s->xout, ys, s->neq, rS, s->ind); // R(S+; +)
  for (int q = 0; q < np2; q++) {
    int pq = _esQToP((double*)map, ns, np, np2, q);
    double tq = s->LQ[c * np2 + q];
    for (int p = 0; p < np; p++) {
      double tp = s->L[c * np + p], tpq = s->L2[c * (np * np2) + p * np2 + q];
      for (int k = 0; k < ns; k++) {
        int i = ns + p * ns + k;
        double v = tq * (s->rPre[i] - rS[i]) + tp * tq * dFt[k] + dF[k] * tpq;
        if (pq >= 0) v += tp * (s->rPre[ns + pq * ns + k] - rPost[ns + pq * ns + k]);
        s->yp[ns * (1 + np) + k + ns * (p + q * np)] += v;
      }
    }
  }
}

// Jump of switching f(x; history-) to f(x; history+) at the moving dose time
// tau (x continuous).  With dF = f(x; -) - f(x; +), S^p+ = S^p- + dF*tau_p and
//   S^{pq} += tau_q*(R_p(S-; -) - R_p(S+; +)) + tau_p*(R_q(S-; -) - R_q(S-; +))
//           + tau_p*tau_q*d(dF)/dt + dF*tau_pq,
// R_p the first-order sensitivity rows of the full right-hand side.  The
// non-dosed first-order jump is also recorded in `defer`.
static inline void _esTlJump(_esTl *s, double *defer) {
  int ns = s->ns, np = s->np, neq = s->neq;
  double *buf = (double*) rxMemCalloc(fixed, 3 * (size_t)neq + 2 * (size_t)ns, sizeof(double));
  if (buf == NULL) return;
  double *rPost = buf, *rS = rPost + neq, *ys = rS + neq, *dF = ys + neq, *dFt = dF + ns;
  int any = 0;
  if (_esRhsFull(s->id, s->xout, s->yp, neq, rPost, s->ind)) {
    for (int k = 0; k < ns; k++) {
      dF[k] = s->rPre[k] - rPost[k];
      any |= dF[k] != 0.0;
    }
  }
  // with dF = 0 the second-order jump still has the kink terms (the right-hand
  // side reads the moved dose time: _rxTlS() set esTlUsed in rPre)
  double *map = ((any || s->ind->esTlUsed) && s->np2 > 0 && dLagJacEs != NULL) ?
    _esRhsQ(s->id, s->xout, s->yp, ns, s->np2) : NULL;
  if (map != NULL) {
    _esTlDFdt(s, ys, rS, dFt);
    _esTlJump2(s, dF, rPost, ys, rS, map, dFt);
    free(map);
  }
  for (int p = 0; any && p < np; p++) {
    for (int k = 0; k < ns; k++) {
      double v = dF[k] * s->L[s->c * np + p];
      s->yp[ns + p * ns + k] += v;
      if (k != s->c && defer != NULL) defer[p * ns + k] += v;
    }
  }
  free(buf);
}

// Grow ind->esTlS to n doubles (new slots 0); 0 on failure.
static inline int _esTlBuf(rx_solving_options_ind *ind, int n) {
  if (ind->esTlSCap >= n) return 1;
  double *b = (double*) rxMemRealloc(indOwnAlloc, ind->esTlS, (size_t)n * sizeof(double));
  if (b == NULL) return 0;
  memset(b + ind->esTlSCap, 0, (size_t)(n - ind->esTlSCap) * sizeof(double));
  ind->esTlS = b;
  ind->esTlSCap = n;
  return 1;
}

// alag() derivatives of this dose and, when they move it, the full
// right-hand side before it; 1 when the dose time moves.
static inline int _esTlLag(_esTl *s) {
  int c = s->c, np = s->np, np2 = s->np2, moves = 0;
  rxEsLag(dLagEs, s->id, s->xout, s->yp, s->L);
  for (int p = 0; p < np; p++) moves |= s->L[c * np + p] != 0.0;
  if (np2 > 0) {
    rxEsLag(dLagQEs, s->id, s->xout, s->yp, s->LQ);
    rxEsLag(d2LagEs, s->id, s->xout, s->yp, s->L2);
    for (int q = 0; q < np2; q++) moves |= s->LQ[c * np2 + q] != 0.0;
  }
  s->ind->esTlUsed = 0;
  return moves && !_rxEsUseCalcJac && !s->ind->doSS &&
    _esRhsFull(s->id, s->xout, s->yp, s->neq, s->rPre, s->ind);
}

// Does this dose of a forward-sensitivity solve need the dose-time work?
static inline int _esTlOn(rx_solving_options_ind *ind, int neq) {
  int ns = _rxEsNState, np = _rxEsNParam, c = ind->cmt;
  return _rxEsActive && np > 0 && c >= 0 && c < ns && ns * (1 + np) <= neq &&
    dLagEs != NULL && !ind->inLhs;
}

// Record the dose-time sensitivities of the dose just handled (slots of its
// compartment and of any compartment; tfirst too when it was the first).
static inline void _esTlRecord(_esTl *s, int firstC, int firstAny) {
  double *b = s->ind->esTlS;
  int ns = s->ns, np = s->np, np2 = s->np2, c = s->c;
  _esTlSet(b, c, c, ns, np, np2, s->L, s->L2);
  _esTlSet(b, ns, c, ns, np, np2, s->L, s->L2);
  if (firstC) _esTlSet(b, ns + 1 + c, c, ns, np, np2, s->L, s->L2);
  if (firstAny) _esTlSet(b, 2 * ns + 1, c, ns, np, np2, s->L, s->L2);
}

// handleTlastInline() for a forward-sensitivity model: a dose moved by a
// modeled alag() moves tlast()/tfirst() with it.  Records the dose-time
// sensitivities and adds the jump of the right-hand side reading them; the
// non-dosed first-order part is returned in *defer (caller frees).
static inline void _esTlEvent(int id, double xout, double *yp, int neq,
                              rx_solving_options_ind *ind, double **defer) {
  _esTl s = {id, neq, ind->cmt, _rxEsNState, _rxEsNParam, 0, xout, yp,
             NULL, NULL, NULL, NULL, {0}, ind};
  int ns = s.ns, np = s.np, c = s.c;
  if (_esTlOn(ind, neq)) {
    s.np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
    if (_esTlBuf(ind, 2 * (ns + 1) * np * (1 + s.np2))) {
      s.L = (double*) rxMemCalloc(fixed, (size_t)ns * np * (1 + s.np2) * 2 + (size_t)neq, sizeof(double));
    }
  }
  if (s.L == NULL) {
    int firstAny = ISNA(ind->tfirst), dn = ind->dosenum;
    handleTlastInline(&xout, ind);
    if (ind->dosenum != dn && !ind->inLhs) _esTlUntracked(ind, neq, firstAny);
    return;
  }
  s.LQ = s.L + ns * np; s.L2 = s.LQ + ns * s.np2; s.rPre = s.L2 + ns * np * s.np2;
  int moves = _esTlLag(&s);
  int firstC = ISNA(ind->tfirstS[c]), firstAny = ISNA(ind->tfirst);
  _esTlHist h = {ind->tlast, ind->tlastS[c], ind->tfirst, ind->tfirstS[c],
                 ind->curDose, ind->curDoseS[c], ind->dosenum};
  s.h = h;
  handleTlastInline(&xout, ind);
  if (ind->dosenum != h.dosenum) {
    _esTlRecord(&s, firstC, firstAny);
    if (moves && ind->esPendingJump != NULL) {
      *defer = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
    }
    if (moves) _esTlJump(&s, *defer);
  }
  free(s.L);
}

// Steady-state doses (their cycles and the doses handleSS() pushes) do not
// carry the dose-time sensitivities: fail the subject when the right-hand side
// reads them (one evaluation; _rxTlS() sets ind->esTlUsed).
static inline void _esTlSsCheck(double xout, double *yp, int neq, int id,
                                rx_solving_options_ind *ind) {
  int w = ind->wh0;
  if (ind->inLhs || dydtEs == NULL || dLagEs == NULL || _rxEsUseCalcJac ||
      !(w == EVID0_SS0 || w == EVID0_SS || w == EVID0_SS20 || w == EVID0_SS2 ||
        w == EVID0_SSINF)) {
    return;
  }
  double *f = (double*) rxMemCalloc(fixed, (size_t)neq, sizeof(double));
  if (f == NULL) return;
  int nj[2] = {neq, id};
  ind->esTlUsed = 0;
  dydtEs(nj, xout, yp, f);
  free(f);
  if (ind->esTlUsed && !(ind->err & rxErrEsTlSs)) ind->err += rxErrEsTlSs;
}

// The dose-time part of handle_evid() for a forward-sensitivity solve, run
// just before it (its own handleTlastInline() is then a no-op).  Returns the
// non-dosed first-order jump to defer, or NULL.
static inline double *_esTlPre(int evid, int neq, double *yp, double xout, int id,
                               rx_solving_options_ind *ind) {
  if (!_rxEsActive || isObs(evid) || isIgnoredDose(ind, ind->ixds)) return NULL;
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  _esTlSsCheck(xout, yp, neq, id, ind);
  double *defer = NULL;
  _esTlEvent(id, xout, yp, neq, ind, &defer);
  return defer;
}

static inline int handle_evid(int evid, int neq,
                              int *BadDose,
                              double *InfusionRate,
                              double *dose,
                              double *yp,
                              double xout, int id,
                              rx_solving_options_ind *ind) {
  if (isObs(evid)) return 0;
  if (isIgnoredDose(ind, ind->ixds)) {
    // REprintf("ignored evid %d dose at time %f is value %f (ind->ixds: %d: ind->idx: %d)\n",
    //          evid, xout, getDoseIndex(ind, ind->idx), ind->ixds, ind->idx);
    ind->ixds++;
    ind->solved = ind->idx;
    return 0;
  } // else if (!ind->doSS) {
  //   rx_solving_options *op = &op_global;
  //   REprintf("handle evid[%d] %d dose at time %f is value %f (ind->ixds: %d; ind->idx: %d; id: %d)\n",
  //            op->numLin, evid, xout,
  //            getDoseIndex(ind, ind->idx), ind->ixds, ind->idx, ind->id);
  // }
  int cmt, foundBad, j;
  double tmp;
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  handleTlastInline(&xout, ind);
  // An out-of-range cmt falls through to the bad-dose handling below so
  // handleSS() never indexes InfusionRate[] past its end.
  if (ind->wh0 == EVID0_SSINF && ind->cmt >= 0 && ind->cmt < neq) {
    ind->ixds++;
    ind->solved = ind->idx;
    return 1;
  }
  /* wh100 = ind->wh100; */
  cmt = ind->cmt;
  if (cmt<0) {
    if (!(ind->err & rxErrNegCmt)) {
      ind->err += rxErrNegCmt;
      /* Rprintf("Supplied an invalid EVID (EVID=%d; cmt %d)", evid, cmt); */
    }
    return 0;
  }
  if (cmt >= neq) {
    foundBad = 0;
    for (j = 0; j < ind->nBadDose; j++) {
      if (BadDose[j] == cmt+1) {
        foundBad=1;
        break;
      }
    }
    if (!foundBad) {
      BadDose[ind->nBadDose]=cmt+1;
      ind->nBadDose++;
    }
  } else {
    rx_solving_options *op = (ind->op ? ind->op : &op_global);
    //if (syncIdx(ind) == 0) return 0;
    if (ind->wh0 == EVID0_OFF) {
      if (ind->idx >= 0) {
        rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
        cancelRunningInfusionStops(ind, rx, op, ind->idx, neq, cmt);
      }
      cancelRunningExtraInfusionStops(ind, cmt, xout);
      if (_rxEsActive && _esSSDurOffCmt == cmt) _esSSDurOffCmt = -1;
      if (_rxEsActive && _esSSRateOffCmt == cmt) _esSSRateOffCmt = -1;
      yp[cmt]=op->inits[cmt];
      InfusionRate[cmt] = 0;
      // and its event sensitivities, whose forcing the ignored stop no longer
      // removes
      if (_rxEsActive && cmt < _rxEsNState &&
          _rxEsNState * (1 + _rxEsNParam) <= neq) {
        for (int _k = cmt + _rxEsNState; _k < op->neq; _k += _rxEsNState) {
          yp[_k] = op->inits[_k];
          InfusionRate[_k] = 0;
        }
      }
      ind->cacheME=0;
      ind->on[cmt] = 0;
      return 1;
    }
    if (!ind->doSS && (ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20) &&
        cmt < op->neq) {
      // Save for adding at the end; Only for ODE systems
      memcpy(ind->solveSave, yp, op->neq*sizeof(double));
    }
    switch(ind->whI) {
    case EVIDF_MODEL_RATE_ON: // modeled rate.
    case EVIDF_MODEL_DUR_ON: // modeled duration.
      // Rate already calculated and saved in the next dose record
      if (ind->wh0 != EVID0_SS0 &&
          ind->wh0 != EVID0_SS20) {
        // Recompute with actual state for state-dependent rate/duration.
        // ind->idx is an ix-array index; updateRate/updateDur need the direct
        // all_times/dose index.  For extra-dose events (ind->idx < 0) the
        // negative value IS the direct index.
        {
          rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
          int _directIdx = (ind->idx >= 0) ? ind->ix[ind->idx] : ind->idx;
          if (ind->whI == EVIDF_MODEL_RATE_ON && (rx->needSort & needSortRate)) {
            updateRate(_directIdx, ind, yp);
            ind->extraSorted = 0;
            if (ind->idx >= 0) ind->mainSorted = 0;  // flag main timeline re-sort
          } else if (ind->whI == EVIDF_MODEL_DUR_ON && (rx->needSort & needSortDur)) {
            updateDur(_directIdx, ind, yp);
            ind->extraSorted = 0;
            if (ind->idx >= 0) ind->mainSorted = 0;  // flag main timeline re-sort
          }
        }
        ind->on[cmt] = 1;
        ind->cacheME = 0;
        tmp = getDoseIndexPlus1(ind, ind->idx);
        if (ind->whI == EVIDF_MODEL_DUR_ON && tmp == 0.0) {
          yp[cmt] += getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);
          break;
        }
        double *_esDydtPreB1 = _esInfusionDydtPre(id, xout, yp, neq);
        InfusionRate[cmt] -= tmp;
        // Modeled rate/duration infusion moving boundary from a modeled lag.  The
        // start time tau1 = t0 + alag shifts by d(alag)/dp; the forcing change
        // here is -tmp, so the sensitivity jumps by [S] = -(-tmp)*d(alag)/dp =
        // tmp*d(alag)/dp.  (Applies to both MODEL_RATE_ON and MODEL_DUR_ON.)
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq && dLagEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_eA != NULL) {
            rxEsLag(dLagEs, id, xout, yp, _eA);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += tmp * _eA[cmt * _np + _p];
            }
            free(_eA);
          }
          // Second-order moving-boundary term (product rule + Leibniz): the
          // actual InfusionRate[cmt] CHANGE here is -tmp (see the assignment
          // just above), matching this case's own 1st-order sign convention.
          // (An earlier naive attempt reusing just the product-rule piece,
          // without the Leibniz term, was found incorrect by FD -- see the
          // additive-bolus dtau row's own note and
          // _esInfusionBoundary2ndOrder()'s derivation comment.)
          _esInfusionBoundary2ndOrder(id, xout, yp, cmt, _ns, neq, -tmp, _esDydtPreB1);
        }
        if (_esDydtPreB1 != NULL) free(_esDydtPreB1);
        // Event ("jump") sensitivities -- modeled rate continuous forcing.
        // The infusion rate is a solver-applied forcing (not a symbolic term in
        // f), so the symbolic sensitivity ODE misses d(rate)/dp.  Mirror the same
        // InfusionRate operation on each sensitivity compartment using d(rate)/dp
        // so the sens ODE picks up the forcing over [tau1, tau2].
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq &&
            ind->whI == EVIDF_MODEL_RATE_ON && dRateEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL) {
            dRateEs(id, xout, yp, _esB);
            // Physical `InfusionRate[cmt] -= tmp` starts the infusion (the stored
            // rate `tmp` is negative); the forcing the state gains is +rate, so
            // the sensitivity compartment gains +d(rate)/dp.
            for (int _p = 0; _p < _np; _p++) {
              InfusionRate[_ns + _p * _ns + cmt] += _esB[cmt * _np + _p];
            }
            free(_esB);
          }
          // NOTE (2026-06-30): a naive second-order extension
          // (InfusionRate[2nd-order-cmt] += d2Rate[p][q] over the window)
          // was tried and found INCORRECT by FD after the infusion ends --
          // matches to machine precision *during* [tau1,tau2] but diverges
          // sharply afterward. Root cause: differentiating a forcing
          // integrated over a parameter-dependent window [tau1,tau2(p)] a
          // SECOND time picks up a genuine Leibniz-rule boundary-delta term
          // (~dRate(tau2)*d(tau2)/dq) that the first-order construction
          // never needed (the well-known, FD-validated 1st-order asymmetry
          // "modeled RATE needs no explicit boundary term, unlike modeled
          // DUR" does not survive a second differentiation -- tau2 depends
          // on the parameter here too, via tau2=tau1+amt/rate(p)). Deferred
          // pending a proper derivation; reverted rather than left in as a
          // silently-wrong result valid only inside the infusion window.
        }
        // Modeled duration continuous forcing.  rate = F*amt/dur, so
        //   d(rate)/dp = (amt/dur)*dF/dp - (rate/dur)*d(dur)/dp
        //             = (amt*dF + tmp*dDur)/dur     (tmp = -rate = stored value).
        // The dF term covers a parameter-dependent bioavailability on the
        // modeled-duration infusion; dDur covers a parameter-dependent duration.
        //
        // Second-order piece (2026-07-01): differentiating the quotient
        // rate=F*amt/dur a second time wrt q via the quotient rule needs
        // d(dur)/dq and d(F)/dq -- i.e. the FIRST-order dDur/dF value at q's
        // position in calcSens2, a DIFFERENT index space than the (cmt,p)
        // buffers above (calcSens-indexed). Rather than build a
        // calcSens2-position -> calcSens-position cross-index map, this
        // reuses the SAME "evaluate directly at calcSens2 params" trick as
        // the dtau row's "fq"/"lagQ" tables: `dFQEs`/`dDurQEs` give dF/dDur
        // AT q's own index space directly, so no remapping is needed. Full
        // derivation (rate=F*amt/dur, tmp=-rate):
        //   d2(rate)/dp/dq = amt*d2F[p][q]/dur
        //                    - amt*(dF_p*dDurQ_q + dFQ_q*dDur_p)/dur^2
        //                    + tmp*d2Dur[p][q]/dur
        //                    - 2*tmp*dDur_p*dDurQ_q/dur^2
        // Compartment layout is model-type-specific, same reason/formula as
        // the additive-bolus d2F row and the infusion moving-boundary term.
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq &&
            ind->whI == EVIDF_MODEL_DUR_ON && dDurEs != NULL && durEsFn != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double _esAmt = getDoseIndex(ind, ind->idx);
          double _esDur = durEsFn(id, cmt, _esAmt, xout, yp);
          if (_esDur != 0.0) {
            double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            if (_esB != NULL && _esFB != NULL) {
              dDurEs(id, xout, yp, _esB);
              if (dF != NULL) dF(id, xout, yp, _esFB);
              for (int _p = 0; _p < _np; _p++) {
                InfusionRate[_ns + _p * _ns + cmt] +=
                  (_esAmt * _esFB[cmt * _np + _p] + tmp * _esB[cmt * _np + _p]) / _esDur;
              }
              // Second-order continuous-forcing piece.
              if (d2FEs != NULL && d2DurEs != NULL && dFQEs != NULL && dDurQEs != NULL &&
                  _rxEsNParam2 > 0 &&
                  _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
                int _np2 = _rxEsNParam2;
                double *_esD2FB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
                double *_esD2DurB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
                double *_esFQB = (double*) calloc((size_t)_ns * _np2, sizeof(double));
                double *_esDurQB = (double*) calloc((size_t)_ns * _np2, sizeof(double));
                if (_esD2FB != NULL && _esD2DurB != NULL && _esFQB != NULL && _esDurQB != NULL) {
                  d2FEs(id, xout, yp, _esD2FB);
                  d2DurEs(id, xout, yp, _esD2DurB);
                  dFQEs(id, xout, yp, _esFQB);
                  dDurQEs(id, xout, yp, _esDurQB);
                  double _esDur2 = _esDur * _esDur;
                  for (int _p = 0; _p < _np; _p++) {
                    double _esDFp = _esFB[cmt * _np + _p];
                    double _esDDurp = _esB[cmt * _np + _p];
                    for (int _q = 0; _q < _np2; _q++) {
                      double _esD2Fpq = _esD2FB[cmt * (_np * _np2) + _p * _np2 + _q];
                      double _esD2Durpq = _esD2DurB[cmt * (_np * _np2) + _p * _np2 + _q];
                      double _esFQq = _esFQB[cmt * _np2 + _q];
                      double _esDurQq = _esDurQB[cmt * _np2 + _q];
                      double _esTerm = _esAmt * _esD2Fpq / _esDur
                        - _esAmt * (_esDFp * _esDurQq + _esFQq * _esDDurp) / _esDur2
                        + tmp * _esD2Durpq / _esDur
                        - 2.0 * tmp * _esDDurp * _esDurQq / _esDur2;
                      int _c2 = _rxEsUseCalcJac ?
                        (_ns * (1 + _np) + cmt + _ns * (_p * _np2 + _q)) :
                        (_ns * (1 + _np) + cmt + _ns * (_p + _q * _np));
                      InfusionRate[_c2] += _esTerm;
                    }
                  }
                }
                if (_esD2FB != NULL) free(_esD2FB);
                if (_esD2DurB != NULL) free(_esD2DurB);
                if (_esFQB != NULL) free(_esFQB);
                if (_esDurQB != NULL) free(_esDurQB);
              }
              // Second-order tau1-boundary cross term: tau1 = t0+alag(p)
              // shifts with alag-driving p, and the ON-event forcing jump
              // [xdot]_ON=-tmp=+rate depends on q whenever q drives F/dur
              // (dRateQq, same sign convention as the validated 1st-order
              // d(rate)/dp=(amt*dF+tmp*dDur)/dur formula). This is a
              // DIFFERENT term from the continuous-forcing piece above: it
              // comes from differentiating the general moving-boundary jump
              // condition "[S](tau1)=-[xdot]*d(tau1)/dp" a SECOND time wrt
              // q, picking up an extra -dRateQq*dLag_p product-rule term
              // (tau1 itself has NO dur dependence, so unlike the DUR-OFF
              // boundary tau2=tau1+dur(p) there is no Leibniz-side fix
              // needed here when q drives dur/F alone -- dtau1/dq=dLagQ_q
              // is unaffected by dur/F -- only this product-rule cross
              // term, previously entirely missing). Confirmed by FD: an
              // alag+modeled-dur-only model (no F) showed
              // S^{tlag,tinf}_depot analytically 0 throughout the WHOLE
              // infusion window while FD showed a decaying nonzero value
              // seeded right at tau1 (_esInfusionBoundary2ndOrder()'s own
              // guard skips this (p,q) pair entirely since q drives dur,
              // which is necessary for the DUR-OFF boundary but overly
              // conservative here since tau1 has no dur term to worry
              // about -- rather than loosen that shared guard, this adds
              // the missing piece directly); a full alag+dur+F model's
              // S^{tlag,doseAmt} (F-driven q, no dur) caught a further sign
              // bug in dRateQq's dur term that had accidentally cancelled
              // for the dur-only case above. Validated to ~1e-10 on both.
              if (dLagEs != NULL && dFQEs != NULL && dDurQEs != NULL &&
                  _rxEsNParam2 > 0 &&
                  _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
                int _np2 = _rxEsNParam2;
                double *_esLagB3 = (double*) calloc((size_t)_ns * _np, sizeof(double));
                double *_esFQB3 = (double*) calloc((size_t)_ns * _np2, sizeof(double));
                double *_esDurQB3 = (double*) calloc((size_t)_ns * _np2, sizeof(double));
                if (_esLagB3 != NULL && _esFQB3 != NULL && _esDurQB3 != NULL) {
                  rxEsLag(dLagEs, id, xout, yp, _esLagB3);
                  dFQEs(id, xout, yp, _esFQB3);
                  dDurQEs(id, xout, yp, _esDurQB3);
                  for (int _p = 0; _p < _np; _p++) {
                    double _esDLagP = _esLagB3[cmt * _np + _p];
                    if (_esDLagP == 0.0) continue;
                    for (int _q = 0; _q < _np2; _q++) {
                      double _esFQq3 = _esFQB3[cmt * _np2 + _q];
                      double _esDurQq3 = _esDurQB3[cmt * _np2 + _q];
                      double _esDRateQq3 = (_esAmt * _esFQq3 + tmp * _esDurQq3) / _esDur;
                      int _c2cmt3 = _rxEsUseCalcJac ?
                        (_ns * (1 + _np) + cmt + _ns * (_p * _np2 + _q)) :
                        (_ns * (1 + _np) + cmt + _ns * (_p + _q * _np));
                      yp[_c2cmt3] += -_esDRateQq3 * _esDLagP;
                    }
                  }
                }
                if (_esLagB3 != NULL) free(_esLagB3);
                if (_esFQB3 != NULL) free(_esFQB3);
                if (_esDurQB3 != NULL) free(_esDurQB3);
              }
            }
            if (_esB != NULL) free(_esB);
            if (_esFB != NULL) free(_esFB);
          }
        }
      }
      break;
    case EVIDF_MODEL_RATE_OFF: // End modeled rate
    case EVIDF_MODEL_DUR_OFF: // end modeled duration
      // In this case re-sort is not going to be assessed
      // If cmt is off, don't remove rate....
      // Probably should throw an error if the infusion rate is on still.
      // ind->curDose and ind->curDoseS[cmt] are handled when the modeled item is turned on.
      tmp = getDoseIndex(ind, ind->idx);
      if (tmp == 0.0) break;
      {
      double *_esDydtPreB2 = _esInfusionDydtPre(id, xout, yp, neq);
      InfusionRate[cmt] += tmp;
      // Modeled rate/duration infusion moving boundary from a modeled lag at the
      // stop time tau2 (which shifts with alag too): forcing change +tmp, so
      // [S] = -tmp*d(alag)/dp.  (Applies to MODEL_RATE_OFF and MODEL_DUR_OFF.)
      if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq && dLagEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
        if (_eA != NULL) {
          rxEsLag(dLagEs, id, xout, yp, _eA);
          for (int _p = 0; _p < _np; _p++) {
            yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
          }
          free(_eA);
        }
        // Second-order alag-boundary term (product rule + Leibniz); see
        // _esInfusionBoundary2ndOrder()'s derivation comment. For
        // MODEL_DUR_OFF on ODE models, tau2 = tau1(alag) + dur(F,dur-params)
        // can shift with BOTH alag- and dur-driving parameters
        // simultaneously, so the combined block below (using dtau2/dp =
        // dLag_p+dDur_p etc.) supersedes this call entirely for that case --
        // calling both would double-count the pure-alag-alag corner. The
        // combined block is ODE-only (needs dydtEs), so still fall back to
        // this generic (alag-only) helper for matExp/indLin MODEL_DUR_OFF
        // events -- better a documented alag-only-corner result than none at
        // all (matches prior behavior for those models; skipping here
        // regressed test-mexp-nonmem.R's S^{tlag,tlag} check). Also still
        // fire it for MODEL_RATE_OFF, whose own dur-analog
        // (tau2=tau1+amt/rate(p)) moving-boundary term is still deferred.
        if (ind->whI != EVIDF_MODEL_DUR_OFF || _rxEsUseCalcJac) {
          _esInfusionBoundary2ndOrder(id, xout, yp, cmt, _ns, neq, tmp, _esDydtPreB2);
        }
      }
      // Event ("jump") sensitivities -- modeled rate continuous forcing OFF.
      // Mirror of the MODEL_RATE_ON injection: remove d(rate)/dp from the
      // sensitivity compartments' forcing at the end of the infusion.
      if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq &&
          ind->whI == EVIDF_MODEL_RATE_OFF && dRateEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
        // Moving-boundary jump for MODELED RATE (was DEFERRED): the infusion end
        // tau2 = tau1 + F*amt/rate(p) moves with the rate (and F), so beyond the
        // continuous d(rate)/dp forcing removal the sensitivity also jumps by
        //   [S](tau2) = rate*d(tau2)/dp = amt*dF - (F*amt/rate)*d(rate)/dp
        // (rate = -tmp).  amt = curDoseS[cmt] (raw dose set at the ON).
        double _rrate = -tmp;
        double _amt0 = ind->curDoseS[cmt];
        double _amtEff = getAmt(ind, id, cmt, _amt0, xout, yp);   // F*amt
        double *_esFB = (dF != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        if (_esFB != NULL) dF(id, xout, yp, _esFB);
        if (_esB != NULL && _rrate != 0.0) {
          dRateEs(id, xout, yp, _esB);
          for (int _p = 0; _p < _np; _p++) {
            InfusionRate[_ns + _p * _ns + cmt] -= _esB[cmt * _np + _p];   // forcing removal
            double _jmp = -(_amtEff / _rrate) * _esB[cmt * _np + _p];     // rate-boundary
            if (_esFB != NULL) _jmp += _amt0 * _esFB[cmt * _np + _p];     // F-boundary
            yp[_ns + _p * _ns + cmt] += _jmp;
          }
        }
        if (_esB != NULL) free(_esB);
        if (_esFB != NULL) free(_esFB);
      }
      // Modeled duration: remove the continuous forcing AND add the moving-
      // boundary jump.  The infusion end time tau2 = tau1 + dur(p) depends on the
      // parameter, so as p changes the infusion stops earlier/later: the state's
      // derivative jumps by [xdot] = -rate at tau2, giving the sensitivity a jump
      // [S](tau2) = -[xdot]*d(tau2)/dp = rate*d(dur)/dp.  (rate = -tmp.)  The
      // continuous d(rate)/dp forcing alone is NOT enough for modeled duration --
      // unlike modeled rate, whose boundary is captured by the solver's OFF event.
      if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq &&
          ind->whI == EVIDF_MODEL_DUR_OFF && dDurEs != NULL && durEsFn != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        // At the OFF event getDoseIndex returns the rate, so recover the dose
        // amount from curDoseS[cmt] (set when the modeled item was turned on).
        double _esAmt = ind->curDoseS[cmt];
        double _esDur = durEsFn(id, cmt, _esAmt, xout, yp);
        if (_esDur != 0.0) {
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL && _esFB != NULL) {
            dDurEs(id, xout, yp, _esB);
            if (dF != NULL) dF(id, xout, yp, _esFB);
            for (int _p = 0; _p < _np; _p++) {
              double _esDDur = _esB[cmt * _np + _p];
              InfusionRate[_ns + _p * _ns + cmt] -=
                (_esAmt * _esFB[cmt * _np + _p] + tmp * _esDDur) / _esDur; // forcing off
              // moving boundary: tau2 = tau1 + dur(p) moves only with the
              // duration's parameters (not F), so d(tau2)/dp = d(dur)/dp = dDur.
              yp[_ns + _p * _ns + cmt] += (-tmp) * _esDDur;
            }
            // Second-order continuous-forcing REMOVAL: exact mirror of the
            // MODEL_DUR_ON case's own addition (same quotient-rule formula,
            // subtracted instead of added -- see that case's derivation
            // comment).
            if (d2FEs != NULL && d2DurEs != NULL && dFQEs != NULL && dDurQEs != NULL &&
                _rxEsNParam2 > 0 &&
                _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
              int _np2 = _rxEsNParam2;
              double *_esD2FB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
              double *_esD2DurB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
              double *_esFQB = (double*) calloc((size_t)_ns * _np2, sizeof(double));
              double *_esDurQB = (double*) calloc((size_t)_ns * _np2, sizeof(double));
              if (_esD2FB != NULL && _esD2DurB != NULL && _esFQB != NULL && _esDurQB != NULL) {
                d2FEs(id, xout, yp, _esD2FB);
                d2DurEs(id, xout, yp, _esD2DurB);
                dFQEs(id, xout, yp, _esFQB);
                dDurQEs(id, xout, yp, _esDurQB);
                double _esDur2 = _esDur * _esDur;
                for (int _p = 0; _p < _np; _p++) {
                  double _esDFp = _esFB[cmt * _np + _p];
                  double _esDDurp = _esB[cmt * _np + _p];
                  for (int _q = 0; _q < _np2; _q++) {
                    double _esD2Fpq = _esD2FB[cmt * (_np * _np2) + _p * _np2 + _q];
                    double _esD2Durpq = _esD2DurB[cmt * (_np * _np2) + _p * _np2 + _q];
                    double _esFQq = _esFQB[cmt * _np2 + _q];
                    double _esDurQq = _esDurQB[cmt * _np2 + _q];
                    double _esTerm = _esAmt * _esD2Fpq / _esDur
                      - _esAmt * (_esDFp * _esDurQq + _esFQq * _esDDurp) / _esDur2
                      + tmp * _esD2Durpq / _esDur
                      - 2.0 * tmp * _esDDurp * _esDurQq / _esDur2;
                    int _c2 = _rxEsUseCalcJac ?
                      (_ns * (1 + _np) + cmt + _ns * (_p * _np2 + _q)) :
                      (_ns * (1 + _np) + cmt + _ns * (_p + _q * _np));
                    InfusionRate[_c2] -= _esTerm;
                  }
                }
              }
              if (_esD2FB != NULL) free(_esD2FB);
              if (_esD2DurB != NULL) free(_esD2DurB);
              if (_esFQB != NULL) free(_esFQB);
              if (_esDurQB != NULL) free(_esDurQB);
            }
          }
          if (_esB != NULL) free(_esB);
          if (_esFB != NULL) free(_esFB);
          // Second-order DUR-boundary moving-boundary term, COMBINED across
          // both mechanisms that can shift tau2 = tau1(alag) + dur(F,dur):
          // alag shifting tau1, and dur/F shifting dur directly. These are
          // NOT separable into independent per-mechanism Leibniz terms --
          // both parts of dtau2/dp = dLag_p + dDur_p (and dtau2/dq =
          // dLagQ_q + dDurQ_q, d2tau2/dpdq = d2Lag[p][q] + d2Dur[p][q]) must
          // be SUMMED before use in the "jump condition one level up"
          // derivation (an earlier attempt handling alag and dur separately
          // -- one via _esInfusionBoundary2ndOrder(), one via a dur-only
          // Leibniz term guarded to skip alag-driving p -- either
          // cross-contaminated g+/g- or silently dropped the genuine
          // dLag_p-driven contribution to the product-rule term; confirmed
          // wrong/incomplete by FD on an alag+modeled-dur-only model with no
          // F, S^{tlag,tinf}; a SECOND bug of the same kind was later found
          // via a full F+dur+alag model's S^{tlag,doseAmt}, tracked to
          // dRateQq's dur-term sign below not matching the already-
          // validated 1st-order d(rate)/dp=(amt*dF+tmp*dDur)/dur formula --
          // it happened to cancel out for pure-dur q but flipped the answer
          // for pure-F q). tmp (=-rate, i.e. rate=-tmp) is parameter-
          // dependent (rate=F*amt/dur), contributing an extra d(rate)/dq
          // term (dRateQq, matching the SAME sign convention as the
          // validated 1st-order formula) on top of the Leibniz term:
          //   dtau2dp = dLag_p[cmt] + dDur_p[cmt]
          //   dtau2dq = dLagQ_q[cmt] + dDurQ_q[cmt]
          //   dRateQq = (amt*dFQ_q + tmp*dDurQ_q)/dur     (dur/F only; rate
          //             has no direct alag dependence)
          //   [S^{p,q}]_cmt += dRateQq*dtau2dp - tmp*(d2Lag[p][q]+d2Dur[p][q])
          //   [S^{p,q}]_k   += -dtau2dq * (g+_k - g-_k)      for ALL k
          // Validated by FD to ~1e-10 on an alag+modeled-dur-only isolate
          // (both compartments, through and after the boundary) AND on the
          // full alag+dur+F IMAX model's S^{doseAmt,tinf}, S^{tinf,tinf},
          // S^{doseAmt,doseAmt}, S^{tlag,tinf}, S^{tlag,doseAmt} pairs.
          // (same "kink whose location moves with q" extension to coupled
          // compartments as _esInfusionBoundary2ndOrder()'s own k!=cmt
          // piece). g_k = dS^p_k/dt via dydtEs, sampled AFTER all of this
          // event's forcing/first-order-jump updates (so S^p's own jump,
          // e.g. from a p that drives alag, is correctly reflected in g+ --
          // that inclusion is NOT contamination, it's exactly what the
          // envelope-theorem derivation calls for). This block supersedes
          // _esInfusionBoundary2ndOrder() entirely for MODEL_DUR_OFF (see
          // the guard added at that call site) -- reduces to the pure-alag
          // formula when dDur_p=dDurQ_q=d2Dur[p][q]=0, so there is no
          // double-count. ODE models only for now.
          if (!_rxEsUseCalcJac && dydtEs != NULL && _esDydtPreB2 != NULL &&
              d2DurEs != NULL && dDurQEs != NULL && dFQEs != NULL &&
              _rxEsNParam2 > 0 &&
              _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
            int _np2 = _rxEsNParam2;
            double *_esD2DurB2 = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
            double *_esDurQB2 = (double*) calloc((size_t)_ns * _np2, sizeof(double));
            double *_esFQB2 = (double*) calloc((size_t)_ns * _np2, sizeof(double));
            double *_esDydtPostB2 = (double*) calloc((size_t)neq, sizeof(double));
            double *_esDurB2 = (double*) calloc((size_t)_ns * _np, sizeof(double));
            // alag contribution to dtau2/dp, dtau2/dq, d2tau2/dpdq -- NULL
            // (treated as all-zero) when the model has no alag() tables.
            double *_esLagB2 = (d2LagEs != NULL && dLagQEs != NULL && dLagEs != NULL) ?
              (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
            double *_esLagQB2 = (_esLagB2 != NULL) ?
              (double*) calloc((size_t)_ns * _np2, sizeof(double)) : NULL;
            double *_esD2LagB2 = (_esLagB2 != NULL) ?
              (double*) calloc((size_t)_ns * _np * _np2, sizeof(double)) : NULL;
            if (_esLagB2 != NULL && _esLagQB2 != NULL && _esD2LagB2 != NULL) {
              rxEsLag(dLagEs, id, xout, yp, _esLagB2);
              rxEsLag(dLagQEs, id, xout, yp, _esLagQB2);
              rxEsLag(d2LagEs, id, xout, yp, _esD2LagB2);
            }
            if (_esD2DurB2 != NULL && _esDurQB2 != NULL && _esFQB2 != NULL &&
                _esDydtPostB2 != NULL && _esDurB2 != NULL) {
              d2DurEs(id, xout, yp, _esD2DurB2);
              dDurQEs(id, xout, yp, _esDurQB2);
              dFQEs(id, xout, yp, _esFQB2);
              dDurEs(id, xout, yp, _esDurB2);
              int _esNjD[2]; _esNjD[0] = neq; _esNjD[1] = id;
              dydtEs(_esNjD, xout, yp, _esDydtPostB2);
              for (int _p = 0; _p < _np; _p++) {
                double _esDDurP = _esDurB2[cmt * _np + _p];
                double _esDLagP = (_esLagB2 != NULL) ? _esLagB2[cmt * _np + _p] : 0.0;
                double _esDTau2dp = _esDLagP + _esDDurP;
                for (int _q = 0; _q < _np2; _q++) {
                  double _esD2DurPQ = _esD2DurB2[cmt * (_np * _np2) + _p * _np2 + _q];
                  double _esD2LagPQ = (_esD2LagB2 != NULL) ?
                    _esD2LagB2[cmt * (_np * _np2) + _p * _np2 + _q] : 0.0;
                  double _esDurQq = _esDurQB2[cmt * _np2 + _q];
                  double _esLagQq = (_esLagQB2 != NULL) ? _esLagQB2[cmt * _np2 + _q] : 0.0;
                  double _esDTau2dq = _esLagQq + _esDurQq;
                  double _esFQq = _esFQB2[cmt * _np2 + _q];
                  double _esDRateQq = (_esAmt * _esFQq + tmp * _esDurQq) / _esDur;
                  int _c2cmt = _ns * (1 + _np) + cmt + _ns * (_p + _q * _np);
                  yp[_c2cmt] += _esDRateQq * _esDTau2dp - tmp * (_esD2LagPQ + _esD2DurPQ);
                  if (_esDTau2dq != 0.0) {
                    for (int _esK = 0; _esK < _ns; _esK++) {
                      double _esGdiff = _esDydtPostB2[_ns + _p * _ns + _esK] -
                        _esDydtPreB2[_ns + _p * _ns + _esK];
                      int _c2 = _ns * (1 + _np) + _esK + _ns * (_p + _q * _np);
                      yp[_c2] += -_esGdiff * _esDTau2dq;
                    }
                  }
                }
              }
            }
            if (_esLagB2 != NULL) free(_esLagB2);
            if (_esLagQB2 != NULL) free(_esLagQB2);
            if (_esD2LagB2 != NULL) free(_esD2LagB2);
            if (_esD2DurB2 != NULL) free(_esD2DurB2);
            if (_esDurQB2 != NULL) free(_esDurQB2);
            if (_esFQB2 != NULL) free(_esFQB2);
            if (_esDydtPostB2 != NULL) free(_esDydtPostB2);
            if (_esDurB2 != NULL) free(_esDurB2);
          }
        }
      }
      if (_esDydtPreB2 != NULL) free(_esDydtPreB2);
      }
      ind->cacheME=0;
      break;
    case EVIDF_INF_DUR:
      // In this case bio-availability changes the rate, but the
      // duration remains constant.  rate = amt/dur
      ind->on[cmt] = 1;
      tmp = getDoseIndex(ind, ind->idx);
      if (tmp > 0) {
        ind->curDose = tmp;
        ind->curDoseS[cmt] = ind->curDose;
      }
      {
        // Event ("jump") sensitivities -- the rate F*amt/dur is a solver-applied
        // forcing, so the sensitivity ODE misses d(rate)/dp = (amt/dur)*dF/dp
        // over the infusion.  Mirror it on each sensitivity compartment: the
        // start adds it with dF read at the start, the stop removes it.
        int _esNp = (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState &&
                     _rxEsNState * (1 + _rxEsNParam) <= neq && dF != NULL) ?
          _rxEsNParam : 0;
        double *_esDRate = (_esNp > 0) ?
          (double*) calloc((size_t)_rxEsNState * _esNp, sizeof(double)) : NULL;
        if (_esDRate == NULL) _esNp = 0;
        int _esW = _infDurOnNs(); // every entry has this many sensitivities
        double _rateOn;
        if (tmp > 0) {
          if (_esNp > 0) {
            dF(id, xout, yp, _esDRate);
            // d(rate)/dp for this cmt, at the front of the buffer
            for (int _p = 0; _p < _esNp; _p++) {
              _esDRate[_p] = tmp * _esDRate[cmt * _esNp + _p];
            }
          }
          tmp = getInfusionDurAmt(ind, id, cmt, tmp, xout, yp);
          pushInfDurOn(ind, tmp, _esDRate, _esW);
        } else if (popInfDurOn(ind, &_rateOn, _esDRate, _esW)) {
          tmp = -_rateOn;
          for (int _p = 0; _p < _esNp; _p++) _esDRate[_p] = -_esDRate[_p];
        } else {
          if (_esNp > 0) {
            dF(id, xout, yp, _esDRate);
            for (int _p = 0; _p < _esNp; _p++) {
              _esDRate[_p] = tmp * _esDRate[cmt * _esNp + _p];
            }
          }
          tmp = getInfusionDurAmt(ind, id, cmt, tmp, xout, yp);
        }
        for (int _p = 0; _p < _esNp; _p++) {
          InfusionRate[_rxEsNState + _p * _rxEsNState + cmt] += _esDRate[_p];
        }
        if (_esDRate != NULL) free(_esDRate);
      }
      {
        double *_esDydtPreB = _esInfusionDydtPre(id, xout, yp, neq);
        InfusionRate[cmt] += tmp;
        // Event ("jump") sensitivities -- infusion moving boundary from a modeled
        // lag.  alag(cmt) shifts the whole infusion window [tau1, tau2] by
        // d(alag)/dp (tau1 = t0 + alag, tau2 = tau1 + dur).  The forcing jumps by
        // +tmp (this InfusionRate change) at the boundary, so the sensitivity jumps
        // by [S] = -tmp*d(alag)/dp.  Covers both the start (tmp > 0) and stop
        // (tmp < 0) records of a fixed-rate/duration infusion.
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq && dLagEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_eA != NULL) {
            rxEsLag(dLagEs, id, xout, yp, _eA);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
            }
            free(_eA);
          }
          // Second-order moving-boundary term (product rule + Leibniz), see
          // _esInfusionBoundary2ndOrder()'s own comment for the derivation.
          _esInfusionBoundary2ndOrder(id, xout, yp, cmt, _ns, neq, tmp, _esDydtPreB);
        }
        if (_esDydtPreB != NULL) free(_esDydtPreB);
      }
      ind->cacheME=0;
      break;
    case EVIDF_INF_RATE:
      // In this case bio-availability changes the duration, but the
      // rate remains constant.  rate = amt/dur
      ind->on[cmt] = 1;
      tmp = getDoseIndex(ind, ind->idx);
      if (tmp > 0) {
        ind->curDose = tmp;
        ind->curDoseS[cmt] = ind->curDose;
      }
      // if (!ind->doSS) {
      //   REprintf("infusion dose[cmt:%d] at %f is %f ind->ixds: %d\n",
      //            cmt, xout, tmp, ind->ixds);
      // }
      {
      double *_esDydtPreB = _esInfusionDydtPre(id, xout, yp, neq);
      // A fixed-rate extra stop ending a steady-state fixed-duration infusion
      // removes the rate, and the f() sensitivity forcing, that infusion's
      // start added (rxode2#1568).
      if (tmp < 0.0 && ind->idx < 0 && ind->infDurOnN > 0) {
        int _ns = _infDurOnNs();
        double _rateOn;
        double *_esB = (_ns > 0) ? (double*) calloc((size_t)_ns, sizeof(double)) : NULL;
        if (popInfDurOnSS(ind, cmt, &_rateOn, _esB, _ns)) {
          tmp = -_rateOn;
          if (_esB != NULL && cmt < _rxEsNState && _rxEsNState * (1 + _ns) <= neq) {
            for (int _p = 0; _p < _ns; _p++) {
              InfusionRate[_rxEsNState + _p * _rxEsNState + cmt] -= _esB[_p];
            }
          }
        }
        if (_esB != NULL) free(_esB);
      }
      InfusionRate[cmt] += tmp;
      // Infusion moving boundary from a modeled lag (see EVIDF_INF_DUR above):
      // [S] = -tmp*d(alag)/dp at each start/stop record.
      if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq && dLagEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
        if (_eA != NULL) {
          rxEsLag(dLagEs, id, xout, yp, _eA);
          for (int _p = 0; _p < _np; _p++) {
            yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
          }
          free(_eA);
        }
        // Second-order moving-boundary term (product rule + Leibniz), see
        // _esInfusionBoundary2ndOrder()'s own comment for the derivation.
        _esInfusionBoundary2ndOrder(id, xout, yp, cmt, _ns, neq, tmp, _esDydtPreB);
      }
      // Infusion stop moved by f() (rxode2#1676): f() scales the amount, so the
      // stop is t0 + lag + f*dur (handleInfusionItem(), f read at the raw start
      // t0).  The forcing drops by rate = -tmp there, so the sensitivity jumps by
      // rate*d(tstop)/dp = rate*dur*dF/dp.  First order only.
      if (tmp < 0.0 && ind->idx >= 0 && dF != NULL && _rxEsActive &&
          _rxEsNParam > 0 && cmt < _rxEsNState &&
          _rxEsNState * (1 + _rxEsNParam) <= neq &&
          _esSSDurOffCmt != cmt && _esSSRateOffCmt != cmt &&
          ind->wh0 != EVID0_RATEADJ && ind->wh0 != EVID0_SSINF &&
          ind->wh0 != EVID0_SS0 && ind->wh0 != EVID0_SS20) {
        // the start handleInfusionItem() paired this stop with
        int _esRec = ind->ix[ind->idx], _esStop = -1, _esStart = -1;
        double _esAmtStop = getDose(ind, _esRec);
        rx_solve *_esRx = (ind->rx ? ind->rx : &rx_global);
        rx_solving_options *_esOp = (ind->op ? ind->op : &op_global);
        handleInfusionGetStartOfInfusionIndex(&_esStart, &_esStop, &_esAmtStop,
                                              &_esRec, _esRx, _esOp, ind);
        if (_esStart >= 0 && _esStart < ind->ndoses &&
            _esStop >= 0 && _esStop < ind->ndoses) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double _esT0 = getAllTimes(ind, ind->idose[_esStart]);
          double _esDur = getAllTimes(ind, ind->idose[_esStop]) - _esT0;
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esFB != NULL) {
            dF(id, _esT0, yp, _esFB);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += -tmp * _esDur * _esFB[cmt * _np + _p];
            }
            free(_esFB);
          }
        }
      }
      // Forward eventSens fix (modeled dur() STEADY STATE): solveSSinf re-expresses
      // a modeled dur ss infusion as this fixed-rate INF_RATE window, so the
      // MODEL_DUR_OFF sens handling (forcing removal + moving-boundary jump
      // [S] = rate*d(dur)/dp, rate = -tmp) is otherwise skipped -- leaving the
      // sensitivity forcing on and no boundary jump.  When handleSS armed the
      // marker for this cmt (only under _rxEsActive), run that logic here at the
      // OFF (tmp < 0) exactly as EVIDF_MODEL_DUR_OFF would.
      if (_esSSDurOffCmt == cmt && tmp < 0.0 && _rxEsActive && _rxEsNParam > 0 &&
          cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq &&
          dDurEs != NULL && durEsFn != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double _esAmt = ind->curDoseS[cmt];
        double _esDur = durEsFn(id, cmt, _esAmt, xout, yp);
        if (_esDur != 0.0) {
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL && _esFB != NULL) {
            dDurEs(id, xout, yp, _esB);
            if (dF != NULL) dF(id, xout, yp, _esFB);
            for (int _p = 0; _p < _np; _p++) {
              double _esDDur = _esB[cmt * _np + _p];
              InfusionRate[_ns + _p * _ns + cmt] -=
                (_esAmt * _esFB[cmt * _np + _p] + tmp * _esDDur) / _esDur;
              yp[_ns + _p * _ns + cmt] += (-tmp) * _esDDur;
            }
          }
          if (_esB != NULL) free(_esB);
          if (_esFB != NULL) free(_esFB);
        }
        _esSSDurOffCmt = -1;   // fired once for this ss observation infusion
      }
      // Same fix for a modeled RATE() ss infusion re-expressed as fixed-rate: run
      // the MODEL_RATE_OFF sens logic (forcing removal + moving-boundary jump
      // [S] = amt*dF - (F*amt/rate)*d(rate)/dp, rate = -tmp) at this OFF.
      if (_esSSRateOffCmt == cmt && tmp < 0.0 && _rxEsActive && _rxEsNParam > 0 &&
          cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq && dRateEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double _rrate = -tmp;
        double _amt0 = ind->curDoseS[cmt];
        double _amtEff = getAmt(ind, id, cmt, _amt0, xout, yp);
        double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
        double *_esFB = (dF != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        if (_esFB != NULL) dF(id, xout, yp, _esFB);
        if (_esB != NULL && _rrate != 0.0) {
          dRateEs(id, xout, yp, _esB);
          for (int _p = 0; _p < _np; _p++) {
            InfusionRate[_ns + _p * _ns + cmt] -= _esB[cmt * _np + _p];
            double _jmp = -(_amtEff / _rrate) * _esB[cmt * _np + _p];
            if (_esFB != NULL) _jmp += _amt0 * _esFB[cmt * _np + _p];
            yp[_ns + _p * _ns + cmt] += _jmp;
          }
        }
        if (_esB != NULL) free(_esB);
        if (_esFB != NULL) free(_esFB);
        _esSSRateOffCmt = -1;
      }
      if (_esDydtPreB != NULL) free(_esDydtPreB);
      }
      ind->cacheME=0;
      break;
    case EVIDF_REPLACE: // replace
      ind->on[cmt] = 1;
      // Event ("jump") sensitivities -- replacement (plan Section 0, Table 1).
      // The replaced state is set to xi = F*amt, so its sensitivity wrt p is
      // reset to amt*dF/dp (0 without a modeled F).  Done BEFORE the physical
      // replace so the pre-event state is still available.  Sens compartment
      // for (state k, param p) = nState + p*nState + k.
      if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq) {
        int _ns = _rxEsNState;
        int _np = _rxEsNParam;
        double _esRawAmt = getDoseIndex(ind, ind->idx);
        double *_esYPre = (double*) malloc((size_t)neq * sizeof(double));
        if (_esYPre != NULL) memcpy(_esYPre, yp, (size_t)neq * sizeof(double));
        double *_esDFB = (dF != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        if (_esDFB != NULL) dF(id, xout, yp, _esDFB);
        for (int _p = 0; _p < _np; _p++) {
          yp[_ns + _p * _ns + cmt] = (_esDFB != NULL) ? _esRawAmt * _esDFB[cmt * _np + _p] : 0.0;
        }
        if (_esDFB != NULL) free(_esDFB);
        double *_esRow = NULL;
        // Second-order (Hessian path): a constant replacement value has an
        // identically zero second derivative wrt any parameter pair too (same
        // reasoning as the first-order row above) -- zero the 2nd-order
        // compartment for the replaced state, same rxExpandSens2_ layout as
        // the additive-bolus d2F row.
        if (d2FEs != NULL && _rxEsNParam2 > 0 &&
            _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
          int _np2 = _rxEsNParam2;
          for (int _i2 = 0; _i2 < _np; _i2++) {
            for (int _i3 = 0; _i3 < _np2; _i3++) {
              int _c2 = _ns * (1 + _np) + cmt + _ns * (_i2 + _i3 * _np);
              yp[_c2] = 0.0;
            }
          }
          // Third-order (Phase H1): same reasoning, one level deeper -- zero
          // the 3rd-order compartment for the replaced state too.
          if (d3FEs != NULL && _rxEsNParam3 > 0 &&
              _ns * (1 + _np) + _ns * _np * _np2 + _ns * _np * _np2 * _rxEsNParam3 <= neq) {
            int _np3 = _rxEsNParam3;
            for (int _i2 = 0; _i2 < _np; _i2++) {
              for (int _i3 = 0; _i3 < _np2; _i3++) {
                for (int _i4 = 0; _i4 < _np3; _i4++) {
                  int _c3 = _ns * (1 + _np) + _ns * _np * _np2 + cmt +
                    _ns * (_i2 + _np * _i3 + _np * _np2 * _i4);
                  yp[_c3] = 0.0;
                }
              }
            }
          }
        }
        // dtau row (event time), only if the lag is modeled on this
        // compartment (raw event-table replace/multiply records, not the
        // in-model replace()/multiply() plugins, which route param-dependent
        // values through a different, already-correct captured-dosing path
        // -- see the plan's Phase B "B2" note): the saltation
        // dxk/dtau = f_k(x-) - f_k(x+) - [k==c]*f_c(x-), x+ = x- with x_c = xi
        // (exact for nonlinear f; paper Table 1 is its linearization).
        double _esXi = getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);
        if (dLagEs != NULL) {
          double *_esDLagB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          _esRow = (double*) calloc((size_t)_ns, sizeof(double));
          if (_esRow != NULL && !_esDtauRow(id, xout, yp, cmt, _ns, neq, _esXi, 1.0, _esRow, ind)) {
            free(_esRow);
            _esRow = NULL;
          }
          if (_esDLagB != NULL && _esRow != NULL) {
            rxEsLag(dLagEs, id, xout, yp, _esDLagB);
            {
              for (int _p = 0; _p < _np; _p++) {
                double _esDLagP = _esDLagB[cmt * _np + _p];
                if (_esDLagP != 0.0) {
                  for (int _esK = 0; _esK < _ns; _esK++) {
                    // non-dosed compartments deferred to preSolve (coincident-time fix)
                    _esApplyOrDeferJump(ind, yp, _ns + _p * _ns + _esK, _esK, cmt,
                                        _esRow[_esK] * _esDLagP, xout);
                  }
                }
              }
            }
          }
          if (_esDLagB != NULL) free(_esDLagB);
        }
        // 2nd order: value (F) and event-time (alag) terms; gx = 0
        if (_esYPre != NULL) {
          _esReplMult2(id, xout, yp, _esYPre, cmt, _ns, _np, neq, 0.0, _esXi,
                       _esRawAmt, 0, _esRow, ind);
          free(_esYPre);
        }
        if (_esRow != NULL) free(_esRow);
      }
      yp[cmt] = getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);     //dosing before obs
      break;
    case EVIDF_MULT: //multiply
      ind->on[cmt] = 1;
      {
        double _esAlpha = getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);
        // Event ("jump") sensitivities -- multiplicative (plan Section 0,
        // Table 3).  The state is scaled by alpha, so each of its parameter
        // sensitivities is scaled by the same alpha.  Done BEFORE the physical
        // multiply so the pre-event state/sens are still available.
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq) {
          int _ns = _rxEsNState;
          int _np = _rxEsNParam;
          double _esX1 = yp[cmt]; // pre-event state, before the *= alpha below
          double _esRawAmt = getDoseIndex(ind, ind->idx);
          double *_esYPre = (double*) malloc((size_t)neq * sizeof(double));
          if (_esYPre != NULL) memcpy(_esYPre, yp, (size_t)neq * sizeof(double));
          // alpha = F*amt: S^p_c+ = alpha*S^p_c- + x1*amt*dF/dp
          double *_esDFB = (dF != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
          if (_esDFB != NULL) dF(id, xout, yp, _esDFB);
          for (int _p = 0; _p < _np; _p++) {
            yp[_ns + _p * _ns + cmt] *= _esAlpha;
            if (_esDFB != NULL) yp[_ns + _p * _ns + cmt] += _esX1 * _esRawAmt * _esDFB[cmt * _np + _p];
          }
          if (_esDFB != NULL) free(_esDFB);
          double *_esRow = NULL;
          // Second-order (Hessian path): alpha is treated as parameter-fixed
          // for this row (same convention as first order -- a parameter-
          // dependent VALUE routes through the captured-dosing path instead,
          // plan Phase B "B3"), so the second-order compartment for the
          // multiplied state scales by the same alpha, same rxExpandSens2_
          // layout as the additive-bolus d2F row.
          if (d2FEs != NULL && _rxEsNParam2 > 0 &&
              _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
            int _np2 = _rxEsNParam2;
            for (int _i2 = 0; _i2 < _np; _i2++) {
              for (int _i3 = 0; _i3 < _np2; _i3++) {
                int _c2 = _ns * (1 + _np) + cmt + _ns * (_i2 + _i3 * _np);
                yp[_c2] *= _esAlpha;
              }
            }
            // Third-order (Phase H1): same reasoning, one level deeper -- scale
            // the 3rd-order compartment for the multiplied state too.
            if (d3FEs != NULL && _rxEsNParam3 > 0 &&
                _ns * (1 + _np) + _ns * _np * _np2 + _ns * _np * _np2 * _rxEsNParam3 <= neq) {
              int _np3 = _rxEsNParam3;
              for (int _i2 = 0; _i2 < _np; _i2++) {
                for (int _i3 = 0; _i3 < _np2; _i3++) {
                  for (int _i4 = 0; _i4 < _np3; _i4++) {
                    int _c3 = _ns * (1 + _np) + _ns * _np * _np2 + cmt +
                      _ns * (_i2 + _np * _i3 + _np * _np2 * _i4);
                    yp[_c3] *= _esAlpha;
                  }
                }
              }
            }
          }
          // dtau row (event time), only if the lag is modeled (same B2 scope
          // note as EVIDF_REPLACE above): the saltation
          // dxk/dtau = f_k(x-) - f_k(x+) - [k==c]*(1-alpha)*f_c(x-),
          // x+ = x- with x_c = alpha*x1 (paper Table 3 is its linearization).
          if (dLagEs != NULL) {
            double *_esDLagB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            _esRow = (double*) calloc((size_t)_ns, sizeof(double));
            if (_esRow != NULL && !_esDtauRow(id, xout, yp, cmt, _ns, neq, _esAlpha * _esX1,
                                              1.0 - _esAlpha, _esRow, ind)) {
              free(_esRow);
              _esRow = NULL;
            }
            if (_esDLagB != NULL && _esRow != NULL) {
              rxEsLag(dLagEs, id, xout, yp, _esDLagB);
              {
                for (int _p = 0; _p < _np; _p++) {
                  double _esDLagP = _esDLagB[cmt * _np + _p];
                  if (_esDLagP != 0.0) {
                    for (int _esK = 0; _esK < _ns; _esK++) {
                      // non-dosed compartments deferred to preSolve (coincident-time fix)
                      _esApplyOrDeferJump(ind, yp, _ns + _p * _ns + _esK, _esK, cmt,
                                          _esRow[_esK] * _esDLagP, xout);
                    }
                  }
                }
              }
            }
            if (_esDLagB != NULL) free(_esDLagB);
          }
          // 2nd order: value (F) and event-time (alag) terms; gx = alpha
          if (_esYPre != NULL) {
            _esReplMult2(id, xout, yp, _esYPre, cmt, _ns, _np, neq, _esAlpha,
                         _esAlpha * _esX1, _esRawAmt, 1, _esRow, ind);
            free(_esYPre);
          }
          if (_esRow != NULL) free(_esRow);
        }
        yp[cmt] *= _esAlpha;     //dosing before obs
      }
      break;
    case EVIDF_NORMAL:
      ind->on[cmt] = 1;
      if (ind->wh0 != EVID0_PHANTOM) {
        // REprintf("handle_evid: EVIDF_NORMAL: %d; cmt: %d; dose: %f; xout: %f\n",
        //          evid, cmt, getDoseIndex(ind, ind->idx), xout);
        double _esRawAmt = getDoseIndex(ind, ind->idx);
        double _esDelta = getAmt(ind, id, cmt, _esRawAmt, xout, yp); // F*amt
        // Event ("jump") sensitivities -- additive bolus.  Inject the jump into
        // the sensitivity compartments BEFORE the physical state is dosed (so the
        // pre-event state is used).  Two contributions (plan Section 0):
        //   ddelta row: d(sens_xc_BY_p) += amt * dF[c][p]   (bioavailability)
        //   dtau   row: d(sens_xk_BY_p) += -J[k][c]*delta*dLag[c][p]  (lag time)
        // Sens compartment for (state k, param p) = nState + p*nState + k.  The
        // physical Jacobian column J[.][c] is taken by a central difference of
        // dydt (calc_jac is empty by default; this is a local df/dx, not the
        // event-parameter FD this method replaces).
        if (_rxEsActive && _rxEsNParam > 0 && cmt < _rxEsNState && _rxEsNState * (1 + _rxEsNParam) <= neq) {
          int _np = _rxEsNParam, _ns = _rxEsNState;
          // Phase H1-dtau Leibniz term prerequisite: dS^p_k/dt BEFORE any of
          // this event's jumps are applied (captured now, before the ddelta/
          // dtau blocks below mutate yp's sensitivity compartments in place).
          // Full right-hand side (dydt, or the augmented rate matrix for
          // matExp()/indLin()).
          double *_esDydtPre = (double*) calloc((size_t)neq, sizeof(double));
          if (_esDydtPre != NULL && !_esRhsFull(id, xout, yp, neq, _esDydtPre, ind)) {
            free(_esDydtPre);
            _esDydtPre = NULL;
          }
          // Without a full right-hand side (calc_jac only), g+ - g- falls back
          // to sum_l J[k][l]*(S^p_l|post - S^p_l|pre) from this pre-jump
          // snapshot (exact when the rate matrix does not depend on p).
          double *_esSensPre = NULL;
          if (_rxEsUseCalcJac && _esDydtPre == NULL) {
            _esSensPre = (double*) calloc((size_t)_ns * _np, sizeof(double));
            if (_esSensPre != NULL) {
              memcpy(_esSensPre, yp + _ns, (size_t)_ns * _np * sizeof(double));
            }
          }
          // Per-event scratch for the deferred non-dosed 1st-order dtau jump
          // (coincident-time fix).  Filled in place by the dtau row below and
          // moved to the pending buffer at the end of this block, AFTER the
          // 2nd/3rd-order Leibniz rows have read yp's post-jump 1st-order block.
          double *_esDeferBuf = (ind->esPendingJump != NULL) ?
            (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
          // dtau saltation f(x-) - f(x+) (filled by the 1st-order dtau row) and
          // the 2nd-order row's G[k][q] = d(f_k)/dq at the pre-event state
          // (captured here, before ddelta/dtau mutate the sensitivities) and
          // at the post-dose state (captured just before the dtau row).
          double *_esSalt = NULL;
          double *_esGPre = NULL;
          double *_esGPost = NULL;
          if (d2LagEs != NULL && dLagJacEs != NULL && dLagEs != NULL &&
              _rxEsNParam2 > 0 &&
              _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
            _esGPre = _esRhsQ(id, xout, yp, _ns, _rxEsNParam2);
            _esGOverlay(id, xout, yp, _ns, _np, _rxEsNParam2, neq, cmt, _esGPre, ind);
          }
          // ddelta row (bioavailability)
          if (dF != NULL) {
            double *_dFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            if (_dFB != NULL) {
              dF(id, xout, yp, _dFB);
              for (int _p = 0; _p < _np; _p++) {
                yp[_ns + _p * _ns + cmt] += _esRawAmt * _dFB[cmt * _np + _p];
              }
              free(_dFB);
            }
          }
          // Second-order ddelta row (Hessian path): the second-order
          // sensitivity S^{pq} of the dosed compartment jumps by amt*d2F[p][q].
          // 2nd-order compartment for (cmt, p=i2, q=i3) follows the
          // rxExpandSens2_ layout: nState*(1+np) + cmt + nState*(i2 + i3*np),
          // after the states and the first-order sens block -- for ordinary
          // ODE models. matExp models use their OWN (p-outer, q-inner) layout
          // instead (rxSensMatExp() declares `cmt()`s nested `for p in
          // calcSens { for q in calcSens2 { for state ... } }`, see the
          // dtau-row comment earlier in this file). This unconditionally used
          // the ODE formula for BOTH model types until 2026-07-01: harmless
          // when calcSens2==calcSens (d2F[i2][i3] is symmetric, so the two
          // layouts are just a transpose of each other and every written
          // value still lands on a slot expecting that same value by
          // coincidence) but a REAL bug once calcSens2 is a PROPER SUBSET
          // with FEWER elements than calcSens (i2 ranges further than np2-1,
          // so `i2 + i3*np` is not even a valid transposed-pair index
          // anymore) -- confirmed by FD: S^{tf,tf} and S^{ka,tlag} came out
          // completely uncorrelated with the ODE reference (calcSens=
          // c(tlag,tf,ka), calcSens2=c(tlag,tf)) while pairs that happened to
          // still coincide (S^{tlag,tlag}, S^{ka,tf}) matched fine, and even
          // some genuinely-scrambled pairs (S^{tlag,tf}/S^{tf,tlag}) looked
          // right ONLY because d2F's own value is symmetric under exchanging
          // i2<->i3 too -- a doubly-coincidental false negative that a
          // calcSens2==calcSens test alone would never catch.
          if (d2FEs != NULL && _rxEsNParam2 > 0 &&
              _ns * (1 + _np) + _ns * _np * _rxEsNParam2 <= neq) {
            int _np2 = _rxEsNParam2;
            double *_d2FB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
            if (_d2FB != NULL) {
              d2FEs(id, xout, yp, _d2FB);
              for (int _i2 = 0; _i2 < _np; _i2++) {
                for (int _i3 = 0; _i3 < _np2; _i3++) {
                  int _c2 = _rxEsUseCalcJac ?
                    (_ns * (1 + _np) + cmt + _ns * (_i2 * _np2 + _i3)) :
                    (_ns * (1 + _np) + cmt + _ns * (_i2 + _i3 * _np));
                  yp[_c2] += _esRawAmt * _d2FB[cmt * (_np * _np2) + _i2 * _np2 + _i3];
                }
              }
              free(_d2FB);
            }
          }
          // Third-order ddelta row (Phase H1): the third-order sensitivity
          // S^{pqr} of the dosed compartment jumps by amt*d3F[p][q][r].
          // Additive-bolus F row only (H1 scope).  3rd-order compartment for
          // (cmt, p=i2, q=i3, r=i4) follows the rxExpandSens3_ layout:
          // nState*(1+np) + nState*np*np2 + cmt + nState*(i2 + np*i3 + np*np2*i4),
          // after the states, first-order, and second-order sens blocks --
          // ODE models. matExp's own layout is p-outer/q-middle/r-inner
          // (i2*(np2*np3) + i3*np3 + i4), same subset-vs-equal caveat as the
          // 2nd-order fix above (rxSensMatExp() declares 3rd-order `cmt()`s
          // nested `for p { for q { for r { for state ... } } }`).
          if (d3FEs != NULL && _rxEsNParam3 > 0 && d2FEs != NULL && _rxEsNParam2 > 0 &&
              _ns * (1 + _np) + _ns * _np * _rxEsNParam2 + _ns * _np * _rxEsNParam2 * _rxEsNParam3 <= neq) {
            int _np2 = _rxEsNParam2, _np3 = _rxEsNParam3;
            double *_d3FB = (double*) calloc((size_t)_ns * _np * _np2 * _np3, sizeof(double));
            if (_d3FB != NULL) {
              d3FEs(id, xout, yp, _d3FB);
              for (int _i2 = 0; _i2 < _np; _i2++) {
                for (int _i3 = 0; _i3 < _np2; _i3++) {
                  for (int _i4 = 0; _i4 < _np3; _i4++) {
                    int _c3 = _rxEsUseCalcJac ?
                      (_ns * (1 + _np) + _ns * _np * _np2 + cmt +
                       _ns * (_i2 * (_np2 * _np3) + _i3 * _np3 + _i4)) :
                      (_ns * (1 + _np) + _ns * _np * _np2 + cmt +
                       _ns * (_i2 + _np * _i3 + _np * _np2 * _i4));
                    yp[_c3] += _esRawAmt * _d3FB[cmt * (_np * _np2 * _np3) +
                                                  _i2 * (_np2 * _np3) + _i3 * _np3 + _i4];
                  }
                }
              }
              free(_d3FB);
            }
          }
          // dtau row (lag time), only if the lag is modeled.  Jacobian column
          // J[.,cmt] source depends on _rxEsUseCalcJac: matExp()/indLin()
          // models have no functional dydt() (the primal system is solved by
          // matrix-exponential propagation, not RHS evaluation, so a central
          // difference of dydt is always zero for them) -- for those, read
          // the column from calc_jac instead (populated by rxSensMatExp()'s
          // explicit df/dy lines, sized/strided to the physical state count
          // to match how those lines are emitted). Ordinary ODE models keep
          // the central-difference-of-dydt approach (calc_jac is normally an
          // empty stub for them -- only populated by user-written df/dy).
          // The saltation is exact: f(x-) - f(x+) with x+ = x- + delta*e_c
          // (the paper's -J[k][c]*delta is its linearization, wrong once f is
          // nonlinear in the states).
          //
          // Second-order prerequisite: G[k][q] = d(f_k)/dq (total, via S^q)
          // at the post-dose state with the post-ddelta S^q, so the 2nd-order
          // row can form d/dq [f_k(x-) - f_k(x+)] exactly.
          if (_esGPre != NULL) {
            double *_esYG = (double*) malloc((size_t)neq * sizeof(double));
            if (_esYG != NULL) {
              memcpy(_esYG, yp, (size_t)neq * sizeof(double));
              _esYG[cmt] += _esDelta;
              _esGPost = _esRhsQ(id, xout, _esYG, _ns, _rxEsNParam2);
              _esGOverlay(id, xout, _esYG, _ns, _np, _rxEsNParam2, neq, cmt, _esGPost, ind);
              free(_esYG);
            }
          }
          if (dLagEs != NULL) {
            double *_esDLagB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            _esSalt = (double*) calloc((size_t)_ns, sizeof(double));
            if (_esSalt != NULL &&
                !_esDtauRow(id, xout, yp, cmt, _ns, neq, yp[cmt] + _esDelta, 0.0, _esSalt, ind)) {
              free(_esSalt);
              _esSalt = NULL;
            }
            if (_esDLagB != NULL && _esSalt != NULL) {
              rxEsLag(dLagEs, id, xout, yp, _esDLagB);
              for (int _p = 0; _p < _np; _p++) {
                double _esDLagP = _esDLagB[cmt * _np + _p];
                if (_esDLagP != 0.0) {
                  for (int _esK = 0; _esK < _ns; _esK++) {
                    // apply in place (2nd/3rd-order rows read the post-jump block);
                    // non-dosed part recorded for deferral (coincident-time fix)
                    _esApplyJumpRecordNonDosed(yp, _esDeferBuf, _ns,
                                               _ns + _p * _ns + _esK, _esK, cmt,
                                               _esSalt[_esK] * _esDLagP);
                  }
                }
              }
            }
            if (_esDLagB != NULL) free(_esDLagB);
          }
          // Second-order dtau row (Phase H1's dtau/lag row): d/dq of the
          // 1st-order dtau jump above, by the product rule applied to
          // Salt[k]*dLag_p[c], Salt[k] = f_k(x-) - f_k(x+):
          //   (G-[k][q] - G+[k][q])*dLag_p[c]   (d(Salt[k])/dq at fixed time)
          //   Salt[k]*d2Lag[p][q][c]            (dLag itself coupling)
          // G[k][q] = d(f_k)/dq, the total derivative of the physical RHS
          // (`.rxEventSensDerivs()`'s "lagRhsQ" table, compiled as dLagJac);
          // G- at (x-, S^q-), G+ at (x- + delta*e_c, S^q- + amt*dF_q*e_c), so
          // the difference also carries the delta = F*amt coupling.
          //
          // PLUS a Leibniz/moving-boundary term whenever q ALSO drives this
          // same alag (dLag_q[c] != 0): the three terms above hold time FIXED
          // at xout (they only capture q's effect through the CURRENT state,
          // via the S^q_l total-derivative coupling already baked into each
          // factor) -- they do not capture q ALSO shifting the jump time
          // itself. Re-deriving the standard jump-condition formula one
          // order up (treating S^p_k as "the state" that jumps, mirroring
          // how the physical-state formula -J[k][c]*delta*dLag_p[c] was
          // itself derived from x_k's own jump condition) gives an
          // additional term `-[g+(tau) - g-(tau)] * dLag_q[c]`, where
          // g = dS^p_k/dt is the RHS of S^p_k's OWN sensitivity ODE
          // (`sum_l J[k][l]*S^p_l`). Sign verified against the
          // ALREADY-VALIDATED 1st-order formula's own derivation (matching
          // signs requires g- - g+, i.e. `-(g+ - g-)`), then confirmed
          // against FD (two-lag-parameter and diagonal models, ~1e-9).
          //
          // ODE models read g directly from the compiled dydt() output for
          // the sensitivity compartment (g- pre-jump via `_esDydtPre`, g+
          // post-jump via a scratch copy with the physical dose added -- yp's
          // sensitivity compartments are already post-jump by this point).
          // matExp()/indLin() models: dydtEs is a no-op stub, but indLin's
          // whole premise is a Jacobian CONSTANT over the interval, so
          // g+ - g- = sum_l J[k][l]*(S^p_l|post - S^p_l|pre) exactly, using
          // the SAME physical Jacobian already read via calc_jac
          // (`_esJacColF`'s source) and the `_esSensPre` snapshot captured
          // at the top of this case.
          //
          // Compartment layout DIFFERS by model type and is NOT the same
          // rxExpandSens2_ layout the additive-bolus d2F row uses:
          // rxSensMatExp() builds its own (p-outer, q-inner) compartment
          // list for matExp models (confirmed directly from generated code),
          // vs. rxExpandSens2_'s (q-outer, p-inner) for ordinary ODE models.
          // d2F/d3F's own (p,q) writes are insensitive to this because their
          // values are symmetric in (p,q) by construction (a literal double/
          // triple symbolic differentiation, always commutes) -- swapping
          // which named compartment receives which of two equal values is
          // invisible. This row's 3-term-only piece is NOT symmetric on its
          // own (gated by dLag_p != 0), which is what originally exposed the
          // mismatch as a matExp-vs-ODE discrepancy; with the Leibniz term
          // added the full (p,q) result IS symmetric again, so getting the
          // per-model-type index right (rather than relying on symmetry to
          // paper over it) is what makes both model types correct together.
          if (_esSalt != NULL && _esGPre != NULL && _esGPost != NULL) {
            int _np2 = _rxEsNParam2;
            double *_esDLagB2 = (double*) calloc((size_t)_ns * _np, sizeof(double));
            double *_esD2LagB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
            double *_esDLagQB = (double*) calloc((size_t)_ns * _np2, sizeof(double));
            // matExp(): no symbolic RHS, so d(Salt)/dq falls back to the
            // linearization -J[k][c]*amt*dF/dq (exact for its linear system)
            int _esGOk = _esRhsQOk(_esGPre, _ns, _np2);
            double *_esJcolL = NULL, *_esDFQL = NULL;
            if (!_esGOk && _esHaveJacCol()) {
              _esJcolL = (double*) calloc((size_t)_ns, sizeof(double));
              _esDFQL = (double*) calloc((size_t)_ns * _np2, sizeof(double));
              if (_esJcolL != NULL) _esJacColF(id, xout, yp, cmt, _ns, neq, _esJcolL, NULL, ind);
              if (_esDFQL != NULL && dFQEs != NULL) dFQEs(id, xout, yp, _esDFQL);
            }
            // matExp()/indLin() only: the full physical ns x ns Jacobian
            // (row-major, J[k][l] = _esFullJac[k*ns+l]), needed for the
            // Leibniz term's `sum_l J[k][l]*(S^p_l|post - S^p_l|pre)`.
            double *_esFullJac = NULL;
            if (_rxEsUseCalcJac && calc_jac != NULL) {
              _esFullJac = (double*) calloc((size_t)_ns * _ns, sizeof(double));
              if (_esFullJac != NULL) {
                int _esNjF[2]; _esNjF[0] = neq; _esNjF[1] = id;
                calc_jac(_esNjF, xout, yp, _esFullJac, (unsigned int) _ns);
              }
            }
            if (_esDLagB2 != NULL && _esD2LagB != NULL && _esDLagQB != NULL) {
              rxEsLag(dLagEs, id, xout, yp, _esDLagB2);
              rxEsLag(d2LagEs, id, xout, yp, _esD2LagB);
              if (dLagQEs != NULL) rxEsLag(dLagQEs, id, xout, yp, _esDLagQB);
              // Does ANY calcSens2 param also drive this event's alag? The
              // Leibniz term below needs dS^p_./dt regardless of whether p
              // ITSELF has a nonzero dLag_p (S^p may have been jumped purely
              // via the ddelta/F row, e.g. p=tf when alag depends only on a
              // different parameter) -- so the p-loop below cannot skip on
              // dLag_p alone once this is true (that skip previously hid the
              // Leibniz contribution to the "mirror" compartment entirely).
              int _esAnyLagQ = 0;
              for (int _qq = 0; _qq < _np2; _qq++) {
                if (_esDLagQB[cmt * _np2 + _qq] != 0.0) { _esAnyLagQ = 1; break; }
              }
              // d(Salt)/dtau along the trajectory: the moving-boundary term's
              // tau_p*tau_q piece (zero for a linear, autonomous RHS).
              double *_esDSaltDt = NULL;
              if (_esAnyLagQ) {
                _esDSaltDt = (double*) calloc((size_t)_ns, sizeof(double));
                if (_esDSaltDt != NULL &&
                    !_esDtauRowDt(id, xout, yp, cmt, _ns, neq, yp[cmt] + _esDelta,
                                  1.0, _esDSaltDt, ind)) {
                  free(_esDSaltDt);
                  _esDSaltDt = NULL;
                }
              }
              for (int _p = 0; _p < _np; _p++) {
                double _esDLagP2 = _esDLagB2[cmt * _np + _p];
                if (_esDLagP2 == 0.0 && !_esAnyLagQ) continue;
                // Leibniz term prerequisite: g+ - g- = dS^p_./dt|post -
                // dS^p_./dt|pre, computed ONCE per active p (independent of
                // q). ODE: two real dydt() evaluations (handles state-
                // dependent/nonlinear Jacobians correctly). matExp: the
                // Jacobian is constant over the interval, so g+-g- reduces
                // to J*(S^p|post - S^p|pre) exactly -- yp's sensitivity
                // compartments already hold the post-jump S^p values
                // (mutated in place by the ddelta/dtau blocks above);
                // `_esSensPre` holds the pre-jump snapshot.
                double *_esDydtPostP = NULL;
                double *_esGdiff = NULL;
                if (_esAnyLagQ) {
                  if (_esDydtPre != NULL) {
                    double *_esYTemp = (double*) malloc((size_t)neq * sizeof(double));
                    if (_esYTemp != NULL) {
                      memcpy(_esYTemp, yp, (size_t)neq * sizeof(double));
                      _esYTemp[cmt] += _esDelta;
                      _esDydtPostP = (double*) calloc((size_t)neq, sizeof(double));
                      if (_esDydtPostP != NULL &&
                          !_esRhsFull(id, xout, _esYTemp, neq, _esDydtPostP, ind)) {
                        free(_esDydtPostP);
                        _esDydtPostP = NULL;
                      }
                      free(_esYTemp);
                    }
                  } else if (_esFullJac != NULL && _esSensPre != NULL) {
                    _esGdiff = (double*) calloc((size_t)_ns, sizeof(double));
                    if (_esGdiff != NULL) {
                      for (int _esK = 0; _esK < _ns; _esK++) {
                        double _esAcc = 0.0;
                        for (int _esL = 0; _esL < _ns; _esL++) {
                          double _esDS = yp[_ns + _p * _ns + _esL] - _esSensPre[_p * _ns + _esL];
                          _esAcc += _esFullJac[_esK * _ns + _esL] * _esDS;
                        }
                        _esGdiff[_esK] = _esAcc;
                      }
                    }
                  }
                }
                for (int _q = 0; _q < _np2; _q++) {
                  double _esD2LagPQ = _esD2LagB[cmt * (_np * _np2) + _p * _np2 + _q];
                  double _esDLagQq = _esDLagQB[cmt * _np2 + _q];
                  for (int _esK = 0; _esK < _ns; _esK++) {
                    int _esGi = cmt * (_ns * _np2) + _esK * _np2 + _q;
                    double _esDSaltQ = (_esGOk || _esQToP(_esGPre, _ns, _np, _np2, _q) >= 0) ?
                      _esGPre[_esGi] - _esGPost[_esGi] :
                      ((_esJcolL != NULL && _esDFQL != NULL) ?
                       -_esJcolL[_esK] * _esRawAmt * _esDFQL[cmt * _np2 + _q] : 0.0);
                    // Compartment layout is model-type-specific -- see the
                    // note above (rxSensMatExp: p-outer/q-inner; ordinary
                    // ODE models via rxExpandSens2_: q-outer/p-inner).
                    int _c2 = _rxEsUseCalcJac ?
                      (_ns * (1 + _np) + _esK + _ns * (_p * _np2 + _q)) :
                      (_ns * (1 + _np) + _esK + _ns * (_p + _q * _np));
                    double _esTerm = _esDSaltQ * _esDLagP2 + _esSalt[_esK] * _esD2LagPQ;
                    if (_esDLagQq != 0.0) {
                      if (_esDSaltDt != NULL) {
                        _esTerm += _esDSaltDt[_esK] * _esDLagP2 * _esDLagQq;
                      }
                      if (_esDydtPostP != NULL && _esDydtPre != NULL) {
                        double _esGpost = _esDydtPostP[_ns + _p * _ns + _esK];
                        double _esGpre = _esDydtPre[_ns + _p * _ns + _esK];
                        _esTerm += -(_esGpost - _esGpre) * _esDLagQq;
                      } else if (_esGdiff != NULL) {
                        _esTerm += -_esGdiff[_esK] * _esDLagQq;
                      }
                    }
                    yp[_c2] += _esTerm;
                  }
                }
                if (_esDydtPostP != NULL) free(_esDydtPostP);
                if (_esGdiff != NULL) free(_esGdiff);
              }
              if (_esDSaltDt != NULL) free(_esDSaltDt);
            }
            if (_esFullJac != NULL) free(_esFullJac);
            if (_esDLagB2 != NULL) free(_esDLagB2);
            if (_esD2LagB != NULL) free(_esD2LagB);
            if (_esDLagQB != NULL) free(_esDLagQB);
            if (_esJcolL != NULL) free(_esJcolL);
            if (_esDFQL != NULL) free(_esDFQL);
          }
          // Now that the 2nd/3rd-order rows have read yp's post-jump 1st-order
          // block, defer the non-dosed 1st-order jump (coincident-time fix).
          _esMoveDeferredToPending(ind, yp, _esDeferBuf, _ns, _np, xout);
          if (_esDeferBuf != NULL) free(_esDeferBuf);
          if (_esDydtPre != NULL) free(_esDydtPre);
          if (_esSensPre != NULL) free(_esSensPre);
          if (_esSalt != NULL) free(_esSalt);
          if (_esGPre != NULL) free(_esGPre);
          if (_esGPost != NULL) free(_esGPost);
        }
        yp[cmt] += _esDelta;     //dosing before obs
      }
		}
		ind->ixds++;
		ind->solved = ind->idx;
    return 1;
	}
  return 0;
}

static inline int handleEvid1(int *i, rx_solve *rx, int *neq, double *yp, double *xout) {
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  rx_solving_options *op = rx->op;
  ind->idx = *i;
  if (!isObs(getEvid(ind, ind->ix[ind->idx]))) {
    syncIdx(ind);
  }
  // For pushed events whose time was corrected to earlier than the integration
  // endpoint, use the event's own time so handleTlastInline records the correct
  // tlast (tad/podo would otherwise be off by the endpoint vs. event-time delta).
  double evTime = ind->timeThread[ind->ix[ind->idx]];
  double effectiveXout = (!isSameTime(evTime, *xout) && evTime < *xout) ? evTime : *xout;
  double *esTlDefer = _esTlPre(getEvid(ind, ind->ix[ind->idx]), neq[0] + op->extraCmt,
                               yp, effectiveXout, neq[1], ind);
  int he = handle_evid(getEvid(ind, ind->ix[ind->idx]), neq[0] + op->extraCmt,
                       ind->BadDose, ind->InfusionRate, ind->dose, yp,
                       effectiveXout, neq[1], ind);
  if (esTlDefer != NULL) {
    _esMoveDeferredToPending(ind, yp, esTlDefer, _rxEsNState, _rxEsNParam, effectiveXout);
    free(esTlDefer);
  }
  if (!ind->doSS &&
      updateModeledRates(rx, ind, *i, yp, ind->InfusionRate)) {
    ind->mainSorted = 0;
    if (!he) {
      // the forcing changed at an observation: report it like a plain dose so
      // the solver restarts (and handleSS() skips it)
      ind->wh0 = EVID0_REGULAR;
      ind->whI = EVIDF_NORMAL;
      he = 1;
    }
  }
  return he;
}

// time   amt rate          ii  addl evid            ss
static inline int getEvidFlag(int cmt, double amt, double rate, double ii, int evid, double ss) {
	// #define  30
	if (evid == 7) {
		if (cmt > 0) {
			return EVID0_PHANTOM;
		} else {
			return -1; // bad phantom
		}
	}
	if (ss == 1.0) {
		if (ii > 0.0) {
			if (cmt > 0) {
				return EVID0_SS;
			} else {
				return -2; // bad steady state 1
			}
		}
		if (ii == 0.0 && amt == 0.0) {
			if (cmt > 0) {
				return EVID0_SSINF;
			} else {
				return -3; // bad infinite steady state infusion
			}
		}
	} else if (ss == 2.0 && ii > 0.0) {
		if (cmt > 0) {
			return EVID0_SS2;
		} else {
			return -4;
		}
	}
	if (cmt < 0) {
		// turn off the compartment
		return EVID0_OFF;
	}
	if (ss == 0.0 || ISNA(ss)) return EVID0_REGULAR;
	return EVID0_REGULAR;
}


static inline int getEvidRateI(int cmt, double amt, double rate, double dur, double ii, int evid, double ss) {
	if (evid == 1) {
		if (dur == 0.0) {
			if (rate == -1.0) {
				return EVIDF_MODEL_RATE_ON;
				// #define EVIDF_MODEL_RATE_OFF 7
			} else if  (rate == -2.0) {
				return EVIDF_MODEL_DUR_ON;
			} else if (rate > 0.0) {
				return EVIDF_INF_RATE;
				// #define EVIDF_MODEL_DUR_OFF  6
			}
		} else if (rate == 0.0) {
			if (dur > 0.0 ) {
				return EVIDF_INF_DUR;
			}
		}
	} else if (evid == 5) {
		// replace
		return EVIDF_REPLACE;
	} else if (evid == 6) {
		return EVIDF_MULT;
	}
	return EVIDF_NORMAL;
}

static inline int getEvidClassic(int cmt, double amt, double rate, double dur, double ii, int evid, double ss) {
	if (isObs(evid)) return evid;
	int cmtP = cmt;
	int cmt100, cmt99, rateI, flg;
	if (cmtP < 0) cmtP = -cmtP;
	if (cmtP <= 99){
		cmt100=0;
		cmt99=cmtP;
	} else {
		cmt100=cmtP/100;
		cmt99=cmtP-cmt100*100;
	}
	rateI = getEvidRateI(cmt, amt, rate, dur, ii, evid, ss);
	flg = getEvidFlag(cmt, amt, rate, ii, evid, ss);
	return cmt100*100000+rateI*10000+cmt99*100+flg;
}

#endif
