// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef __RXODE2PARSEHANDLEVID_H___
#define __RXODE2PARSEHANDLEVID_H___

#include <limits.h>
#include "rxode2parse.h"
#include "rxode2EventTranslate.h"
#include "rxTls.h"
//#include "rxThreadData.h"
#include "rxode2dataErr.h"
#include "rxMemAlloc.h"
#include <float.h>
#include <algorithm>
#include <vector>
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

#ifndef _isrxode2parse_
  double _rxCovSlope(double tt, unsigned int id, rx_solve *rx, int idxIn, int k);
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

// The most fixed rate/duration infusion rates of one subject that are paired
// up front; past that the scans do the pairing, as they always have.
#define RX_INF_PAIR_KEYS 32

// Record, in ind->infPair, the start/stop pairing the scans would work out, so
// that each is one read instead of a walk over every dose.
//
// Both scans (handleInfusionGetEndOfInfusionIndex() and
// handleInfusionStartDefault()) pair the k-th start of an (evid, amt) with that
// key's k-th stop, and walk the subject's whole dose list for every infusion
// record they are asked about, which costs the square of a subject's infusion
// count (nlmixr2/rxode2#3115).  This writes the same pairing with one forward
// walk per rate: two cursors, one over that rate's starts and one over its
// stops, in dose order.
//
// Only entries left at 0 are written, so a pairing etTrans() recorded for the
// infusions the scans would pair wrongly (nlmixr2/rxode2#1348) and its
// RX_INF_UNPAIRED marks both stand.  A stop with no start of its own is left
// alone, so the scan still reaches it and still reports the corrupt table.
// A stop preceding its rate's first start is skipped, because both scans skip
// it too.  Doses pushed while solving are not covered (the table ends at
// n_all_times_orig), and those keep the scans.
// Collect the distinct (evid, |amt|) infusion rates of the subject into
// keyEvid/keyAmt; returns the count, or -1 when there are more than
// RX_INF_PAIR_KEYS.
static inline int rxInfPairKeys(rx_solving_options_ind *ind, int *keyEvid,
                                double *keyAmt) {
  int nKey = 0;
  for (int j = 0; j < ind->ndoses; j++) {
    int r = ind->idose[j];
    if (r < 0 || r >= ind->n_all_times_orig) continue;
    int evid = getEvid(ind, r);
    if (!isDose(evid)) continue;
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) continue;
    double amt = getDose(ind, r);
    if (!(amt > 0.0) && !(amt < 0.0)) continue;
    double a = (amt < 0.0) ? -amt : amt;
    int seen = 0;
    for (int k = 0; k < nKey; k++) {
      if (keyEvid[k] == evid && keyAmt[k] == a) { seen = 1; break; }
    }
    if (seen) continue;
    if (nKey == RX_INF_PAIR_KEYS) return -1;
    keyEvid[nKey] = evid;
    keyAmt[nKey] = a;
    nKey++;
  }
  return nKey;
}

// The record of dose j when it is (evid, amt) -- amt negated for a stop -- or
// -1 when it is not, or when the dose points outside the subject's records.
static inline int rxInfPairRec(rx_solving_options_ind *ind, int j, int evid,
                               double amt) {
  int c = ind->idose[j];
  if (c < 0 || c >= ind->n_all_times_orig) return -1;
  if (getEvid(ind, c) != evid || getDose(ind, c) != amt) return -1;
  return c;
}

// The next start of rate (evid, amt) at or after dose *sj; advances *sj past it.
// -1 when no start is left.
static inline int rxInfPairNextStart(rx_solving_options_ind *ind, int evid,
                                     double amt, int *sj) {
  for (; *sj < ind->ndoses; (*sj)++) {
    int c = rxInfPairRec(ind, *sj, evid, amt);
    if (c >= 0) {
      (*sj)++;
      return c;
    }
  }
  return -1;
}

// The dose that first starts rate (evid, amt), or -1 when it never starts.
static inline int rxInfPairFirstStart(rx_solving_options_ind *ind, int evid,
                                      double amt) {
  for (int j = 0; j < ind->ndoses; j++) {
    if (rxInfPairRec(ind, j, evid, amt) >= 0) return j;
  }
  return -1;
}

// Record that stop r ends the infusion start sr began, unless either already
// has a mate, or r is not after sr.
static inline void rxInfPairSet(rx_solving_options_ind *ind, int sr, int r) {
  if (r <= sr) return;
  if (ind->infPair[sr] != 0 || ind->infPair[r] != 0) return;
  ind->infPair[sr] = r - sr;
  ind->infPair[r] = sr - r;
}

// Pair the starts and stops of one infusion rate (evid, amt) in dose order.
static inline void rxInfPairRate(rx_solving_options_ind *ind, int evid,
                                 double amt) {
  // the scans look for a stop only after this rate's first start
  int j0 = rxInfPairFirstStart(ind, evid, amt);
  if (j0 < 0) return;   // this rate never starts: every stop is the scan's
  int sj = j0;  // the dose the start cursor has reached
  for (int j = j0; j < ind->ndoses; j++) {
    int r = rxInfPairRec(ind, j, evid, -amt);
    if (r < 0) continue;   // not a stop of this rate
    // the stop's own start: this rate's next start that no earlier stop took
    int sr = rxInfPairNextStart(ind, evid, amt, &sj);
    if (sr < 0) break;    // no start left for this stop: the scan reports it
    rxInfPairSet(ind, sr, r);
  }
}

static inline void rxFillInfusionPairs(rx_solving_options_ind *ind) {
  if (ind == NULL || ind->infPair == NULL || ind->ndoses <= 0 ||
      ind->n_all_times_orig <= 0) return;
  int keyEvid[RX_INF_PAIR_KEYS];
  double keyAmt[RX_INF_PAIR_KEYS];
  int nKey = rxInfPairKeys(ind, keyEvid, keyAmt);
  if (nKey < 0) return;
  for (int k = 0; k < nKey; k++) {
    rxInfPairRate(ind, keyEvid[k], keyAmt[k]);
  }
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
// The dose number of the infusion a lagged steady-state record starts (the
// next dose of its kind and amount without an ii), or doseIdx
static inline int handleTlastInlineSsLagStart(rx_solving_options_ind *ind, int doseIdx) {
  if (doseIdx < 0 || doseIdx >= ind->ndoses) return doseIdx;
  int evid = getEvid(ind, ind->idose[doseIdx]);
  int ev1 = evid - _rxRawFlg(evid) + EVID0_REGULAR;
  double amt = getDoseNumber(ind, doseIdx);
  for (int j = doseIdx + 1; j < ind->ndoses; j++) {
    if (getEvid(ind, ind->idose[j]) == ev1 && getDoseNumber(ind, j) == amt &&
        getIiNumber(ind, j) == 0.0) return j;
  }
  return doseIdx;
}

static inline int handleTlastInlineInfusion(rx_solving_options_ind *ind, double *curDose, double *tinf) {
  if (curDose[0] <= 0) return 0;
  if (ind->idx < 0) {
    // extra dose: it has no idose entry, so its duration comes from the
    // extra-dose arrays (see handleTlastInlineDurExtra)
    tinf[0] = handleTlastInlineDurExtra(ind);
  } else {
    unsigned int p;
    int doseIdx = handleTlastInlineDoseIndex(ind);
    // a lagged steady-state record's infusion is its companion start (#1920)
    if (ind->wh0 == EVID0_SS0 || ind->wh0 == EVID0_SS20) {
      doseIdx = handleTlastInlineSsLagStart(ind, doseIdx);
    }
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

// Defined in rxode2parseGetTime.h (included after this header)
static inline double rxSsLagPrevDoseTime(rx_solving_options_ind *ind, double time);

// Record a dose's time and amount as the last (and first) dose, overall and for its compartment
static inline void handleTlastInlineRecord(rx_solving_options_ind *ind, double _time,
                                           double _first, double curDose, int ssLag) {
  // ss = 2 keeps the earlier regimen, whose last dose (time and amount) may
  // be later
  int keep = ssLag && ind->wh0 == EVID0_SS20;
  ind->dosenum++;
  if (!(keep && !ISNA(ind->tlast) && ind->tlast > _time)) {
    ind->tlast = _time;
    ind->curDose = curDose;
  }
  if (ISNA(ind->tfirst)) ind->tfirst = _first;
  if (!(keep && !ISNA(ind->tlastS[ind->cmt]) && ind->tlastS[ind->cmt] > _time)) {
    ind->tlastS[ind->cmt] = _time;
    ind->curDoseS[ind->cmt] = curDose;
  }
  if (ISNA(ind->tfirstS[ind->cmt])) ind->tfirstS[ind->cmt] = _first;
  if (ssLag) {
    _rxSsLagInd = (void*)ind;
    _rxSsLagIx = ind->ix[ind->idx];
    _rxSsLagN = ind->dosenum;
  }
}

static inline int handleTlastInlineEvid(rx_solving_options_ind *ind) {
  if (ind->idx < 0) return getEvid(ind, ind->idx);
  return getEvid(ind, ind->ix[ind->idx]);
}

// the lagged steady-state record was already handled at this dose (#1920)
static inline int handleTlastInlineSeenSsLag(rx_solving_options_ind *ind, int ssLag) {
  return ssLag && _rxSsLagInd == (void*)ind && _rxSsLagIx == ind->ix[ind->idx] &&
    _rxSsLagN == ind->dosenum;
}

static inline void handleTlastInline(double *time, rx_solving_options_ind *ind) {
  rx_solving_options *op = &op_global;
  double _time = *time + ind->curShift;
  int evid = handleTlastInlineEvid(ind);
  // a lagged steady-state record's last dose arrived before it (#1920); its
  // steady-state cycles keep the history they run on (_esTlDose)
  int ssLag = ind->idx >= 0 && isDose(evid) &&
    (ind->wh0 == EVID0_SS0 || ind->wh0 == EVID0_SS20);
  // tfirst()/tafd() still count from the record: a steady state has no first dose
  double _first = _time;
  if (ssLag && ind->doSS) return;
  if (ssLag) _time = rxSsLagPrevDoseTime(ind, *time) + ind->curShift;
  // a lagged record replaces an earlier dose even at its time, once: a
  // forward-sensitivity solve handles it twice (_esTlPre(), handle_evid())
  if (handleTlastInlineSeenSsLag(ind, ssLag)) return;
  if (op->neq + op->extraCmt != 0 &&
      isDose(evid) &&
      ind->cmt >= 0 &&
      ind->cmt < op->neq + op->extraCmt &&
      (ssLag || ind->tlastS[ind->cmt] != _time)) {
    double curDose = getDoseIndex(ind, ind->idx), tinf = NA_REAL;
    if (handleTlastInlineUpateDosingInformation(ind, &curDose, &tinf) == 0) return;
    handleTlastInlineRecord(ind, _time, _first, curDose, ssLag);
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

// f()*dose without flagging an NA (getAmt() flags it)
static inline double getAmtNoFlag(rx_solving_options_ind *ind, int id, int cmt,
                                  double dose, double t, double *y) {
  if (ind->fns->f == NULL) return dose;
  return ind->fns->f(id, cmt, dose, t, y);
}

static inline double getAmt(rx_solving_options_ind *ind, int id, int cmt,
                            double dose, double t, double *y) {
  double ret = getAmtNoFlag(ind, id, cmt, dose, t, y);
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

// Pruned sensitivity layout (.rxSens(prune = TRUE)): the dense addressing
// nState + p*nState + k does not hold, so every (state, param) site is skipped
// (_esDense() is 0).  Pruning refuses modeled alag/F/rate/dur, so the only
// nonzero jumps left are replace (S = 0), multiply (S *= alpha) and turning
// the compartment off (S = S(0)).  They act on all kept sensitivity
// compartments of the event's state, _rxEsPrCmt[_rxEsPrOff[k] ..
// _rxEsPrOff[k + 1]) (any order); a pruned one is zero and stays zero.
static inline int _esDense(int neq) {
  return _rxEsPrOff == NULL && _rxEsNState * (1 + _rxEsNParam) <= neq;
}

// kind 0: replace, 1: multiply by a, 2: off (S(0), forcing stopped).  neq
// bounds yp/inits: the solved states, never the extra (non-ODE) compartments.
static inline void _esPrunedJump(double *yp, double *rate, const double *inits,
                                 int cmt, int neq, int kind, double a) {
  if (!_rxEsActive || _rxEsForeign || _rxEsPrOff == NULL || cmt < 0 || cmt >= _rxEsPrN) return;
  // a smaller model (no room for the states plus every kept sensitivity) is
  // left alone, as the dense check does
  if (_rxEsPrN + _rxEsPrOff[_rxEsPrN] > neq) return;
  for (int j = _rxEsPrOff[cmt]; j < _rxEsPrOff[cmt + 1]; j++) {
    int c = _rxEsPrCmt[j];
    if (c < 0 || c >= neq) continue;
    if (kind == 0) {
      yp[c] = 0.0;
    } else if (kind == 1) {
      yp[c] *= a;
    } else {
      yp[c] = inits[c];
      rate[c] = 0.0;
    }
  }
}

// A fixed-duration infusion's rate is F*amt/dur with F read once, at its start
// (rxode2#1568); evaluating a state-dependent f() again at the stop leaves a
// residual rate.  The start records the rate it added under its stop record,
// followed by the `ns` forward-sensitivity rates (d(rate)/dp, p = 1..ns), which
// the stop then removes.  `ns` is _infDurOnNs() for every entry so the stride
// is fixed; a NULL `sens` stores zeros.  The steady-state solve starts a lagged
// infusion at the record of its trigger, which has no mate (its evid differs
// from its stop's): it sets ind->infDurOnKey (1 + the record of the stop it will
// handle) and the rate is filed under that record.
static inline int _infDurOnNs(void) {
  return (_esOn() && _rxEsNParam > 0) ? _rxEsNParam : 0;
}

static inline void pushInfDurOn(rx_solving_options_ind *ind, double rate,
                                double *sens, int ns) {
  if (ind->idx < 0) return; // extra doses have no paired stop record
  double rec;
  if (ind->infDurOnKey > 0) {
    rec = (double)(ind->infDurOnKey - 1);
  } else {
    int stop = -1;
    handleInfusionGetEndOfInfusionIndex(handleTlastInlineDoseIndex(ind), &stop,
                                        NULL, NULL, ind);
    if (stop < 0 || stop >= ind->ndoses) return;
    rec = (double)ind->idose[stop];
  }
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

// Rate (and, with `sens`, its _infDurOnNs() sensitivities) the start of the infusion
// that raw record `rec` stops added, kept; returns 0 when no start recorded one.
static inline int peekInfDurOn(rx_solving_options_ind *ind, int rec, double *rate, double *sens) {
  int ns = _infDurOnNs(), w = 2 + ns;
  for (int j = 0; j < ind->infDurOnN; j++) {
    double *e = ind->infDurOn + w*j;
    if (e[0] != (double)rec) continue;
    *rate = e[1];
    if (sens != NULL) for (int k = 0; k < ns; k++) sens[k] = e[2+k];
    return 1;
  }
  return 0;
}

// handleSS ignores the stop record of the steady-state infusion it starts and
// ends that infusion with a fixed-rate extra stop instead.  At such a stop on
// `cmt`, take the sensitivities the start that added `rate` recorded (under that
// ignored stop record), so they can be removed; the rate tells the regimens into
// one compartment apart (rxode2#2864).  Returns 0 when none were recorded.
static inline int popInfDurOnSS(rx_solving_options_ind *ind, int cmt,
                                double rate, double *sens, int ns) {
  int w = 2 + ns;
  for (int j = 0; j < ind->infDurOnN; j++) {
    double *e = ind->infDurOn + w*j;
    if (e[1] != rate) continue;
    int rec = (int)e[0], ign = 0;
    for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
      int d = ind->ignoredDoses[i];
      if (d >= 0 && d < ind->ndoses && ind->idose[d] == rec) { ign = 1; break; }
    }
    if (!ign) continue;
    int wh, c, wh100, whI, wh0;
    getWh(getEvid(ind, rec), &wh, &c, &wh100, &whI, &wh0);
    if (c != cmt || whI != EVIDF_INF_DUR) continue;
    if (sens != NULL) for (int k = 0; k < ns; k++) sens[k] = e[2+k];
    ind->infDurOnN--;
    memcpy(e, ind->infDurOn + w*ind->infDurOnN, w*sizeof(double));
    return 1;
  }
  return 0;
}

// A reset (evid 3/4, ss) cancels the running fixed-duration infusions and
// ignores their stop records; forget the rates their starts filed under those
// records, or popInfDurOnSS() would hand one to the stop of a later
// steady-state infusion (rxode2#2753).  Call after cancelRunningInfusionStops().
static inline void dropInfDurOn(rx_solving_options_ind *ind) {
  int w = 2 + _infDurOnNs(), n = 0;
  for (int j = 0; j < ind->infDurOnN; j++) {
    double *e = ind->infDurOn + w*j;
    int rec = (int)e[0], ign = 0;
    for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
      int d = ind->ignoredDoses[i];
      if (d >= 0 && d < ind->ndoses && ind->idose[d] == rec) { ign = 1; break; }
    }
    if (ign) continue;
    if (n != j) memmove(ind->infDurOn + w*n, e, w*sizeof(double));
    n++;
  }
  ind->infDurOnN = n;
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

// An ignored dose record that still enters the dose history when reached: the
// lagged start of a steady-state infusion lasting ii, whose rate handleSS()
// already runs (#2593).  Listed with the ignored doses as RX_HIST_DOSE - doseIdx,
// which no dose index or extra dose (-1 - i) reaches.
#define RX_HIST_DOSE (INT_MIN / 2)
static inline int pushHistoryDose(int doseIdx, rx_solving_options_ind *ind) {
  return pushIgnoredDose(RX_HIST_DOSE - doseIdx, ind);
}

static inline int isHistoryDose(rx_solving_options_ind *ind, int ixds) {
  if (ixds < 0) return 0;
  for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
    if (ind->ignoredDoses[i] == RX_HIST_DOSE - ixds) return 1;
  }
  return 0;
}

// A steady state or reset cancelling the pending doses cancels these arrivals
// too; a marker whose record has passed no longer matters.
static inline void dropHistoryDoses(rx_solving_options_ind *ind) {
  int n = 0;
  for (int i = 0; i < ind->ignoredDosesN[0]; ++i) {
    int d = ind->ignoredDoses[i];
    if (d <= RX_HIST_DOSE && d > RX_HIST_DOSE - ind->ndoses) continue;
    ind->ignoredDoses[n++] = d;
  }
  ind->ignoredDosesN[0] = n;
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
  // a phantom modeled start still sets the rate (its stop is regular), and so
  // does an unlagged steady-state one that runs to its own stop (rxode2#2629)
  return (wh0 == EVID0_PHANTOM || wh0 == EVID0_SS || wh0 == EVID0_SS2) &&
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

// Is an infusion into cmt running?  With f() = 0 its rate is 0, but the forcing
// d(rate)/dp of its event sensitivities (any order) is on.
static inline int isInfusionRunning(rx_solving_options_ind *ind, int cmt) {
  if (ind->InfusionRate[cmt] != 0.0) return 1;
  int ns = _rxEsNState;
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  if (!_esOn() || cmt >= ns || !_esDense(op->neq)) return 0;
  // a pruned second-order block (_rxEsI2) is not strided: its own map
  int lim = (_rxEsI2 != NULL) ? ns * (1 + _rxEsNParam) : op->neq;
  for (int k = cmt + ns; k < lim; k += ns) {
    if (ind->InfusionRate[k] != 0.0) return 1;
  }
  if (_rxEsI2 == NULL || _rxEsI2Ns != ns) return 0;
  for (int o = 0; o < _rxEsSym; o++) {
    int k = _rxEsI2[o * ns + cmt];
    if (k >= 0 && k < op->neq && ind->InfusionRate[k] != 0.0) return 1;
  }
  return 0;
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
        cmt < 0 || cmt >= neq || (onlyCmt >= 0 && cmt != onlyCmt)) continue;
    // (an adjoint's tangent copy of an infusion, ii < 0, may give its input at the stop alone)
    if (!isInfusionRunning(ind, cmt) && getIi(ind, r) >= 0.0) continue;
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
    if (copysign(1.0, oAmt) > 0) nStart++;  // f() = 0: +0 starts, -0 stops
    else if (ot > t || (ot == t && j > i)) nLaterStop++;
  }
  return nLaterStop >= nStart;
}

static inline void cancelRunningExtraInfusionStops(rx_solving_options_ind *ind,
                                                   int cmt, double time) {
  if (!isInfusionRunning(ind, cmt)) return;
  int wh, c, wh100, whI, wh0;
  for (int i = 0; i < ind->extraDoseN[0]; ++i) {
    int cur = -1-i;
    if (isIgnoredExtraDose(ind, i)) continue;
    getWh(getEvid(ind, cur), &wh, &c, &wh100, &whI, &wh0);
    double amt = getDose(ind, cur), t = getAllTimes(ind, cur);
    // (a steady-state solve pushes the net-zero stop of an adjoint tangent copy as a modeled-rate stop with EVID0_RATEADJ: it is cancelled
    // with its infusion, or it would take back an amount the cancelled infusion never gave).  Only a running copy's stop is pushed there,
    // and its sign is the tangent rate's
    bool nzStop = whI == EVIDF_MODEL_RATE_OFF && wh0 == EVID0_RATEADJ;
    if (nzStop && c == cmt && t > time) {
      pushIgnoredDose(cur, ind);
      continue;
    }
    if (c != cmt || (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) ||
        copysign(1.0, amt) > 0 || t <= time) continue;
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

static inline int getAddlParentPosition(rx_solving_options_ind *ind);
static inline int getLagNewind(rx_solving_options_ind *ind);
static inline int getSortedPosition(rx_solving_options_ind *ind, int raw);
static inline int doseKeepsRecordCov(rx_solving_options_ind *ind);
static inline int rxSsDoseRec(rx_solving_options_ind *ind, int raw);
static inline int rxInfReadKind(rx_solving_options_ind *ind, int raw);

// newind for the sorted position pos: 1 for the subject's first record, 2 after it.  The hidden evid 9 start record,
// which the output table skips, is not that first record: it sees 2 and the record after it sees 1.
static inline int rxNewindAt(rx_solving_options_ind *ind, int pos) {
  int first = ind->n_all_times > 0 && getEvid(ind, ind->ix[0]) == 9;
  return pos == first ? 1 : 2;
}

// Where the model's functions read their covariates, time and dose count
// (approx.cpp: rxCovCallAt()), set for the reads made while this object lives and
// put back after.  The solve and the event sensitivities set it here alike.
struct rxReadAt {
  rx_solving_options_ind *ind;
  int idx, recCovPos, lagParent, newind;
  double ssTime;
  explicit rxReadAt(rx_solving_options_ind *i) :
    ind(i), idx(i->idx), recCovPos(i->recCovPos), lagParent(i->lagParent),
    newind(i->_newind), ssTime(i->ssTime) {}
  // f(), rate() or dur() of the record at sorted position pos, outside the solve's pass over it (an adjoint)
  rxReadAt(rx_solving_options_ind *i, int pos) : rxReadAt(i) {
    ind->idx = pos;
    ind->_newind = rxNewindAt(ind, pos);
    ind->recCovPos = 0; ind->ssTime = NA_REAL;   // (not as in a steady-state cycle)
  }
  rxReadAt(const rxReadAt &) = delete;
  rxReadAt &operator=(const rxReadAt &) = delete;
  ~rxReadAt() {
    ind->idx = idx;
    ind->recCovPos = recCovPos;
    ind->lagParent = lagParent;
    ind->_newind = newind;
    ind->ssTime = ssTime;
  }
  // alag() of the record at ind->idx: an addl repeat that does not keep its covariates evaluates it with the nocb
  // covariates of the dose record it repeats, as NONMEM's ALAG1 does
  void lag() {
    ind->lagParent = getAddlParentPosition(ind) + 1;
    ind->_newind = getLagNewind(ind);
  }
  // the covariates of the record at sorted position pos, whatever the time
  void given(int pos) { ind->recCovPos = pos + 1; }
  // the covariates of the steady-state dose whose record raw is (rxSsDoseRec()),
  // whatever the time: its whole cycle reads its record.  False for another record
  bool ssDose(int raw) {
    int rec = rxSsDoseRec(ind, raw);
    if (rec >= 0) given(getSortedPosition(ind, rec));
    return rec >= 0;
  }
  // f() of data record raw: with its covariates when the dose keeps them, and a
  // steady-state dose's always unless f() is read at its lagged start (ind->ssFLag)
  void dose(int raw) {
    if (raw < 0 || (!ind->ssFLag && ssDose(raw))) return;
    if (doseKeepsRecordCov(ind)) given(getSortedPosition(ind, raw));
  }
};

// A lagged steady-state infusion reads f() at its lagged start (ind->ssFOff): while it does, the
// covariates are read at that time too, not at the cycle's fixed ssTime (the dose record's),
// also for a lag of 0 (ind->ssFLag), whose time slope the lag column still carries.
struct ssFAtLag : rxReadAt {
  explicit ssFAtLag(rx_solving_options_ind *i) : rxReadAt(i) {
    if (ind->ssFLag) ind->ssTime = NA_REAL;
  }
};

// f(), rate() and dur() of the record at sorted position pos as the solve read them, outside its pass over that record
// (an adjoint): an infusion's with the covariates that rxReadAt::dose() gives them, another dose's where it lands
struct rxDoseReadAt : rxReadAt {
  rxDoseReadAt(rx_solving_options_ind *i, int pos) : rxReadAt(i, pos) {
    if (pos < 0 || pos >= ind->n_all_times) return;
    const int kind = rxInfReadKind(ind, ind->ix[pos]), was = ind->ssFLag;
    if (kind == 0) return;
    ind->ssFLag = kind == 2;
    dose(ind->ix[pos]);
    ind->ssFLag = was;
  }
};

// Forward declarations: defined in rxode2parseGetTime.h (included after this header)
static inline void updateRate(int idx, rx_solving_options_ind *ind, double *yp, int started);
static inline void updateDur(int idx, rx_solving_options_ind *ind, double *yp, int started);
static inline int updateModeledRates(rx_solve *rx, rx_solving_options_ind *ind,
                                           int i, double *yp, double *InfusionRate);
static inline void handleInfusionGetStartOfInfusionIndex(int *startIdx, int *endIdx,
                                                         double *amt, int *idx,
                                                         rx_solve *rx, rx_solving_options *op,
                                                         rx_solving_options_ind *ind);

// Raw dose amount of the modeled-rate/dur infusion whose stop is the current
// record.  curDoseS[cmt] holds only the LATEST start, so with two running
// infusions in one compartment it is the wrong amount for the earlier one.
static inline double _esModeledStopAmt(rx_solving_options_ind *ind, int cmt) {
  // a modeled start is the record right before its stop
  int rec = (ind->idx >= 0) ? ind->ix[ind->idx] : ind->idx;
  if (rec != 0) {
    int wh, c, wh100, whI, wh0;
    getWh(getEvidM1(ind, rec), &wh, &c, &wh100, &whI, &wh0);
    int on = (ind->whI == EVIDF_MODEL_RATE_OFF) ? EVIDF_MODEL_RATE_ON : EVIDF_MODEL_DUR_ON;
    double a = getDoseM1(ind, rec);
    if (whI == on && a > 0.0) return a;
  }
  return ind->curDoseS[cmt];
}

// The net-zero stop of a tangent copy that a steady-state solve pushed takes back the amount its own start
// gave.  curDoseS[cmt] holds only the latest start, which is another infusion's when it started while the
// steady-state infusion was still running, so the raw amount is kept with the pushed record (its index in
// the extra-dose pool, its time and its compartment).
struct rxSsNzStopAmt { int idx, cmt; double time, amt; };
static inline std::vector<rxSsNzStopAmt>& rxSsNzStopAmts() {
  RX_TLS_OBJ(static, std::vector<rxSsNzStopAmt>, v);
  return v;
}
static inline void rxSsNzStopRemember(rx_solving_options_ind *ind, double time, int cmt, double amt) {
  std::vector<rxSsNzStopAmt> &v = rxSsNzStopAmts();
  int idx = ind->extraDoseN[0];   // (the index the record about to be pushed gets)
  for (size_t k = v.size(); k--;) if (v[k].idx == idx) { v.erase(v.begin() + k); }
  v.push_back(rxSsNzStopAmt{idx, cmt, time, amt});
}
static inline double rxSsNzStopRaw(rx_solving_options_ind *ind, int cmt, double time) {
  const std::vector<rxSsNzStopAmt> &v = rxSsNzStopAmts();
  int idx = -1 - ind->idx;
  for (size_t k = v.size(); k--;)
    if (v[k].idx == idx && v[k].cmt == cmt && v[k].time == time) return v[k].amt;
  return ind->curDoseS[cmt];
}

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
// (_rxEsUseCalcJac) read it from calcJacEs, with the Jacobian row dotted with
// the state as f_cmt; ordinary ODE models take it exactly from the
// sensitivity rows of dydt (_esJv()).  `_esJcol` (size >= ns) and `*_esFc`
// are left untouched if neither source is available; pass `_esFc = NULL` when
// no f_cmt is needed.
static inline void _esJacColCalcJac(int *_esNj, double xout, double *yp, int cmt,
                                    int ns, double *_esJcol, double *_esFc) {
  double *_esPD = (double*) calloc((size_t)ns * ns, sizeof(double));
  if (_esPD == NULL) return;
  calcJacEs(_esNj, xout, yp, _esPD, (unsigned int) ns);
  double _f = 0.0;
  for (int _k = 0; _k < ns; _k++) {
    _esJcol[_k] = _esPD[_k * ns + cmt];
    _f += _esPD[cmt * ns + _k] * yp[_k];
  }
  if (_esFc != NULL) *_esFc = _f;
  free(_esPD);
}

// The dose clock (tad(), tlast(), tafd(), ...) next to an event, as the time switches read t on both sides of theirs:
// a dose given at t has just been given (tad() = +0, not 0), and an older one is read from the left (tad() < 5 with
// doses 5 apart).  For what a jump and its reverse evaluate only: the solve's own clock is unchanged.
static inline double rxDoseClockGap(double t) {
  return 1024.0 * DBL_EPSILON * (fabs(t) > 1.0 ? fabs(t) : 1.0);
}

static inline double rxDoseClockSide1(double c, double t, double gap) {
  if (ISNAN(c)) return c;
  return c >= t - gap ? t - gap : c + gap;
}

// Moves every dose time of ind (nc compartments) to the side of the model time t
static inline void rxDoseClockSide(rx_solving_options_ind *ind, int nc, double t) {
  double gap = rxDoseClockGap(t);
  ind->tlast = rxDoseClockSide1(ind->tlast, t, gap);
  ind->tfirst = rxDoseClockSide1(ind->tfirst, t, gap);
  for (int i = 0; i < nc; i++) {
    ind->tlastS[i] = rxDoseClockSide1(ind->tlastS[i], t, gap);
    ind->tfirstS[i] = rxDoseClockSide1(ind->tfirstS[i], t, gap);
  }
}

// Whether a dose was given at the model time t
static inline int rxDoseClockAt(const rx_solving_options_ind *ind, double t) {
  return !ISNAN(ind->tlast) && ind->tlast >= t - rxDoseClockGap(t);
}

// rxDoseClockSide() at the solve's time t of subject ind, while this lives
struct rxDoseClockScope {
  rx_solving_options_ind *ind;
  double tlast, tfirst;
  std::vector<double> was;
  rxDoseClockScope(rx_solving_options_ind *i, double t) : ind(i), tlast(i->tlast), tfirst(i->tfirst) {
    if (ind->tlastS == NULL) {
      ind = NULL;
      return;
    }
    const rx_solving_options *o = ind->op != NULL ? ind->op : &op_global;
    int nc = o->neq + o->extraCmt;
    rxMemAssign(fixed, was, ind->tlastS, ind->tlastS + nc);
    was.insert(was.end(), ind->tfirstS, ind->tfirstS + nc);
    rxDoseClockSide(ind, nc, t + ind->curShift);
  }
  rxDoseClockScope(const rxDoseClockScope &) = delete;
  ~rxDoseClockScope() {
    if (ind == NULL) return;
    size_t nc = was.size() / 2;
    ind->tlast = tlast;
    ind->tfirst = tfirst;
    memcpy(ind->tlastS, was.data(), nc * sizeof(double));
    memcpy(ind->tfirstS, was.data() + nc, nc * sizeof(double));
  }
};

// The right-hand side with its sensitivity rows at a record, which the list of applied doses of an adjoint's solve is
// told (its covariates are those of the steps next to it: rxAdjEsRhs())
static inline void _esDydt(int *neq, double t, double *y, double *f) {
  rxApplied *log = rx_global.subjects[neq[1]].applied;
  if (log != NULL) log->rhs++;
  rxDoseClockScope side(&rx_global.subjects[neq[1]], t);
  dydtEs(neq, t, y, f);
  if (log != NULL) log->rhs--;
}

static inline int _esRhsFull(int id, double xout, double *y, int neq,
                             double *fOut, rx_solving_options_ind *ind);

// J(y) v (physical rows) into `out`, exactly: a first-order sensitivity row
// is affine in its own direction's states, so with direction 0 set to v and
// to 0, R_0(v) - R_0(0) = J v.  `fOut` (ns, or NULL) gets f(y).  Needs the
// dense layout; returns 0 (out untouched) otherwise.
static inline int _esJv(int id, double xout, const double *y, int ns, int neq,
                        const double *v, double *out, double *fOut,
                        rx_solving_options_ind *ind) {
  if (_rxEsNParam <= 0 || !_esDense(neq)) return 0;
  double *_esW = (double*) malloc(3 * (size_t)neq * sizeof(double));
  if (_esW == NULL) return 0;
  double *_esE1 = _esW + neq, *_esE0 = _esE1 + neq;
  memcpy(_esW, y, (size_t)neq * sizeof(double));
  for (int _k = 0; _k < ns; _k++) _esW[ns + _k] = v[_k];
  int _ok = _esRhsFull(id, xout, _esW, neq, _esE1, ind);
  for (int _k = 0; _k < ns; _k++) _esW[ns + _k] = 0.0;
  _ok = _ok && _esRhsFull(id, xout, _esW, neq, _esE0, ind);
  if (_ok) {
    for (int _k = 0; _k < ns; _k++) out[_k] = _esE1[ns + _k] - _esE0[ns + _k];
    if (fOut != NULL) memcpy(fOut, _esE0, (size_t)ns * sizeof(double));
  }
  free(_esW);
  return _ok;
}

// Ordinary ODE: J e_cmt and f_cmt from _esJv().
static inline void _esJacColRhs(int id, double xout, double *yp, int cmt, int ns,
                                int neq, double *_esJcol, double *_esFc,
                                rx_solving_options_ind *ind) {
  double *_esV = (double*) calloc(2 * (size_t)ns, sizeof(double));
  if (_esV == NULL) return;
  _esV[cmt] = 1.0;
  if (_esJv(id, xout, yp, ns, neq, _esV, _esJcol, _esV + ns, ind) && _esFc != NULL) {
    *_esFc = _esV[ns + cmt];
  }
  free(_esV);
}

static inline void _esJacColF(int id, double xout, double *yp, int cmt, int ns,
                              int neq, double *_esJcol, double *_esFc,
                              rx_solving_options_ind *ind) {
  int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
  if (_rxEsUseCalcJac) {
    _esJacColCalcJac(_esNj, xout, yp, cmt, ns, _esJcol, _esFc);
  } else if (dydtEs != NULL) {
    _esJacColRhs(id, xout, yp, cmt, ns, neq, _esJcol, _esFc, ind);
  }
}

// Is a physical Jacobian column source available for this model (see
// _esJacColF())?  Mirrors the guard the additive-bolus dtau row already used.
static inline int _esHaveJacCol(void) {
  return _rxEsUseCalcJac ? (calcJacEs != NULL) : (dydtEs != NULL && _rxEsNParam > 0);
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
  _esDydt(_esNj, xout, y, fOut);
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

// d/dtau of the _esDtauRow() saltation along the trajectory: x- moves with
// f(x-), x+ = x- except x+_c = g(x-_c) moving with gx*f_c(x-) (gx = dg/dx_c),
// so with v+ = f(x-) (v+_c = gx*f_c(x-)) and f_t the time partial,
//   out_k = [J(x-) f(x-) + f_t(x-)]_k - [J(x+) v+ + f_t(x+)]_k
//           - [k==c] (1-gx) [J(x-) f(x-) + f_t(x-)]_c.
// J v from _esJv(); f_t from the dLagJac table (`gPre` at x-, NULL: none):
// the explicit partial plus, for each covariate the right-hand side reads,
// df/dc times the covariate's interpolation slope dc/dt (_rxCovSlope(); 0
// for a step covariate).  Without a complete table (matExp()), or with a
// delay() right-hand side (table flag 2), f_t is a central difference in time.
// The 2nd-order dtau rows need it when q also drives the event time.
static inline double *_esRhsQ(int id, double xout, double *y, int ns, int np2);
static inline int _esRhsQOk(double *G, int ns, int np2);

// Number of model parameters (the d(f_k)/dp_j block of the dLagJac table).
static inline int _esNPar(void) {
  return rx_global.npars > 0 ? rx_global.npars : 0;
}

// The steady state of a lagged dose (esSSLagShift, par_solve.cpp): 1 while its cycles run, whose doses do not move
// with alag(), so rxEsLag() leaves its (zeroed) output; 2 while the one shift after them is applied, with the
// covariates held at the dose's record
static thread_local int _rxEsSSLag = 0;
// The time a steady-state cycle has reached (its clock, the time since the dose); NAN outside the cycles.  The events
// inside them are handled at the record's time, but the equations run on this clock
static thread_local double _rxEsSSClock = NAN;
// the time at which the right-hand side is read at an event handled at xout
static inline double _esRhsT(double xout) {
  return std::isnan(_rxEsSSClock) ? xout : _rxEsSSClock;
}
// (unnamed namespace: each source file has its own copy of the variables above, so the linker must not merge the
// constructors)
namespace {
// ... and with the dose history of the cycle (its dose at the clock's 0, solveSSCycle()), until scope exit
struct _esCycleHist {
  rx_solving_options_ind *ind;
  int cmt;
  double tlast, tlastS;
  _esCycleHist(rx_solving_options_ind *i) : ind(std::isnan(_rxEsSSClock) ? NULL : i), cmt(-1), tlast(0.0), tlastS(0.0) {
    if (ind == NULL) return;
    if (ind->cmt >= 0 && ind->cmt < op_global.neq + op_global.extraCmt) cmt = ind->cmt;
    tlast = ind->tlast; ind->tlast = ind->curShift;
    if (cmt >= 0) { tlastS = ind->tlastS[cmt]; ind->tlastS[cmt] = ind->curShift; }
  }
  _esCycleHist(const _esCycleHist &) = delete;
  ~_esCycleHist() {
    if (ind == NULL) return;
    ind->tlast = tlast;
    if (cmt >= 0) ind->tlastS[cmt] = tlastS;
  }
};
// The record of a lagged steady-state dose (evid): its own dose, given ahead of handleSS(), is the first of the cycles.
// _rxEsSSLag is as it was again at scope exit
struct _esSSLagKeep {
  int was = _rxEsSSLag;
  _esSSLagKeep(int evid) {
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) _rxEsSSLag = 1;
  }
  ~_esSSLagKeep() { _rxEsSSLag = was; }
};
}

// Covariate part of f_t: the dLagJac table holds, after the explicit time
// partials, a slot with the parameter count (0: no block) and then
// d(f_k)/dp_j (ns x npar, k major) for every parameter the right-hand side
// reads; for each covariate k' (parameter par_cov[k']-1) add
// d(f_k)/dc * dc/dt at x- (gPre) and x+ (gPost) into fm / fp.
static inline void _esFtCov(int id, double xout, int ns, const double *gPre,
                            const double *gPost, double *fm, double *fp,
                            rx_solving_options_ind *ind) {
  int np2 = _rxEsNParam2, npar = _esNPar();
  size_t _esTc = (size_t)ns * ns * np2 + np2 + 2 + ns;
  if (npar <= 0 || gPre[_esTc] != (double)npar || _rxEsSSLag == 2) return;
  rx_solve *_esRx = (ind != NULL && ind->rx) ? ind->rx : &rx_global;
  rx_solving_options *op = _esRx->op;
  if (op == NULL || !op->do_par_cov) return;
  rx_solving_options_ind *_esInd = ind != NULL ? ind : &(_esRx->subjects[id]);
  for (int _c = 0; _c < op->ncov; _c++) {
    int _p = op->par_cov[_c] - 1;
    if (_p < 0 || _p >= npar) continue;
    double _sl = _rxCovSlope(xout, (unsigned int)id, _esRx, _esInd->idx, _c);
    if (_sl == 0.0) continue;
    for (int _k = 0; _k < ns; _k++) {
      fm[_k] += gPre[_esTc + 1 + (size_t)_k * npar + _p] * _sl;
      fp[_k] += gPost[_esTc + 1 + (size_t)_k * npar + _p] * _sl;
    }
  }
}

// Add f_t(y) by a central difference in time into `out`; `w` is 2*ns scratch.
static inline int _esFtFd(int id, double xout, double *y, int ns, int neq, double *w,
                          double *out, rx_solving_options_ind *ind) {
  double _esAt = xout < 0 ? -xout : xout;
  double _esH = 6e-6 * (_esAt > 1.0 ? _esAt : 1.0);
  if (!_esRhs(id, xout + _esH, y, ns, neq, w, ind) ||
      !_esRhs(id, xout - _esH, y, ns, neq, w + ns, ind)) return 0;
  for (int _k = 0; _k < ns; _k++) out[_k] += (w[_k] - w[ns + _k]) / (2.0 * _esH);
  return 1;
}

// The on flag of the event's compartment on the side before the event: off when
// the event switches it on (preOff).  Returns the flag to put back.
static inline int _esPreFlag(rx_solving_options_ind *ind, int cmt, int preOff) {
  int on = ind->on[cmt];
  if (preOff) ind->on[cmt] = 0;
  return on;
}

// f(x-) and J f(x-), with the on flag before the event
static inline int _esVelocity(int id, double xout, double *yp, int cmt, int ns, int neq,
                              int preOff, double *fm, double *jm,
                              rx_solving_options_ind *ind) {
  int on = _esPreFlag(ind, cmt, preOff);
  int ok = _esRhs(id, xout, yp, ns, neq, fm, ind) &&
    _esJv(id, xout, yp, ns, neq, fm, jm, NULL, ind);
  ind->on[cmt] = on;
  return ok;
}

static inline int _esDtauRowDt(int id, double xout, double *yp, int cmt, int ns,
                               int neq, double xcPost, double gx, int preOff,
                               const double *gPre, double *out, rx_solving_options_ind *ind) {
  double *_esBuf = (double*) calloc((size_t)ns * 6 + (size_t)neq, sizeof(double));
  if (_esBuf == NULL) return 0;
  double *_esFm = _esBuf, *_esJm = _esBuf + ns, *_esV = _esBuf + 2 * ns;
  double *_esJp = _esBuf + 3 * ns, *_esFt = _esBuf + 4 * ns, *_esYp = _esBuf + 6 * ns;
  int _ok = _esVelocity(id, xout, yp, cmt, ns, neq, preOff, _esFm, _esJm, ind);
  if (_ok) {
    memcpy(_esYp, yp, (size_t)neq * sizeof(double));
    _esYp[cmt] = xcPost;
    memcpy(_esV, _esFm, (size_t)ns * sizeof(double));
    _esV[cmt] = gx * _esFm[cmt];
    _ok = _esJv(id, xout, _esYp, ns, neq, _esV, _esJp, NULL, ind);
  }
  int np2 = _rxEsNParam2;
  size_t _esTo = (size_t)ns * ns * np2 + np2 + 1;
  if (_ok && (!_esRhsQOk((double *)gPre, ns, np2) || gPre[_esTo] == 2.0)) {
    // no complete symbolic table (matExp()), or delay(): the difference in
    // time also moves the delayed lookups
    int on = _esPreFlag(ind, cmt, preOff);
    _ok = _esFtFd(id, xout, yp, ns, neq, _esFt, _esJm, ind);
    ind->on[cmt] = on;
    _ok = _ok && _esFtFd(id, xout, _esYp, ns, neq, _esFt, _esJp, ind);
  } else if (_ok && gPre[_esTo] == 1.0) {
    double *_esGp = _esRhsQ(id, xout, _esYp, ns, np2);
    if (_esGp == NULL) {
      _ok = 0;
    } else {
      for (int _k = 0; _k < ns; _k++) {
        _esJm[_k] += gPre[_esTo + 1 + _k];
        _esJp[_k] += _esGp[_esTo + 1 + _k];
      }
      _esFtCov(id, xout, ns, gPre, _esGp, _esJm, _esJp, ind);
      if (preOff) _esJm[cmt] = 0.0; // the table does not know the on flag
      free(_esGp);
    }
  }
  if (_ok) {
    for (int _k = 0; _k < ns; _k++) out[_k] = _esJm[_k] - _esJp[_k];
    out[cmt] -= (1.0 - gx) * _esJm[cmt];
  }
  free(_esBuf);
  return _ok;
}

// dLagJac output: G[k][q] = d(f_k)/dq (total) for each lag compartment
// (cmt*(ns*np2) + k*np2 + q), then np2 slots mapping each calcSens2 index to
// its calcSens index (-1 when absent), then a flag that is 1 when G is
// complete (0 for matExp(), which has no symbolic right-hand side), then the
// time-partial flag and ns slots, then the d(f_k)/dp block (_esFtCov()).
// Caller frees.
static inline double *_esRhsQ(int id, double xout, double *y, int ns, int np2) {
  size_t _n = (size_t)ns * ns * np2;
  double *_esG = (double*) calloc(_n + (size_t)np2 + 3 + (size_t)ns * (1 + _esNPar()),
                                  sizeof(double));
  if (_esG == NULL) return NULL;
  for (int _q = 0; _q < np2; _q++) _esG[_n + _q] = -1.0;
  rx_solving_options_ind *ind = &rx_global.subjects[id];
  const rx_solving_options *op = ind->op ? ind->op : &op_global;
  const int in = ind->_update_par_ptr_in;
  if (op->do_par_cov && op->ncov > 0 && !_rxEsUseCalcJac && dydtEs != NULL) {
    // the covariates as the right-hand side reads them at xout: where one steps there, on the side it is integrated on
    std::vector<double> f;
    int nj[2] = {rxEffNeq(ind, op), id};
    rxMemAssign(fixed, f, nj[0], 0.0);
    _esDydt(nj, xout, y, f.data());
    ind->_update_par_ptr_in = 1;
  }
  rxDoseClockScope side(ind, xout);
  dLagJacEs(id, xout, y, _esG);
  ind->_update_par_ptr_in = in;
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
  double *yF;                                     // state f() derivatives are read at (_esDoseY())
  double *dLag, *dF, *d2Lag, *d2F, *dLagQ, *dFQ; // event-parameter derivatives
  double *rPre, *rFix, *rPost;                    // full RHS: pre, fixed-time post, post
  double *dDt, *D, *fm;                           // d(D)/dtau, saltation D, f(x-)
  double *yPre, *map;
  int cmt, ns, np, np2, isMult, haveR, haveDt;
  int preOff; // the compartment was off before the event, which switches it on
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

static inline double getDoseRecordTime(rx_solving_options_ind *ind, double fallback);

// Run `stmt` with ind->idx at the record that started the modeled infusion whose
// stop is being handled: a rate or duration kept at the dose reads the covariates
// of the dose record (the stop record's own, filled from its neighbours, can
// differ with nocb interpolation).  A pushed (extra) dose's start is the extra
// record before its stop; _ES_NO_POS when there is none.
#define _ES_NO_POS INT_MIN
static inline int getSortedPosition(rx_solving_options_ind *ind, int raw);
static inline int _esOnRec(rx_solving_options_ind *ind) {
  if (ind->idx < 0) {
    return (ind->idx < -1 && -1 - ind->idx < ind->extraDoseN[0]) ? ind->idx + 1 : _ES_NO_POS;
  }
  if (ind->idx >= ind->n_all_times) return _ES_NO_POS;
  int rec = ind->ix[ind->idx];
  // a pushed (evid_()) start is the record before its stop, as at a data record
  return (rec <= 0 || rec >= ind->n_all_times) ? _ES_NO_POS : rec - 1;
}
static inline int _esOnIdx(rx_solving_options_ind *ind) {
  int rec = _esOnRec(ind);
  return (rec == _ES_NO_POS || rec < 0) ? rec : getSortedPosition(ind, rec);
}
// The data time of that start record (xout when there is none): f() of a modeled
// rate/duration dose is read there, at the start's record (updateDur()/updateRate())
static inline double _esOnTime(rx_solving_options_ind *ind, double xout) {
  int rec = _esOnRec(ind);
  return rec == _ES_NO_POS ? xout : getAllTimes(ind, rec);
}
// The data time of the record being handled (xout when there is none): f() of a
// modeled rate/duration dose is read there, at the start's record
static inline double _esRecTime(rx_solving_options_ind *ind, double xout) {
  if (ind->idx >= ind->n_all_times) return xout;
  if (ind->idx >= 0) return getAllTimes(ind, ind->ix[ind->idx]);
  return (-1 - ind->idx < ind->extraDoseN[0]) ? getAllTimes(ind, ind->idx) : xout;
}
// The dose history (tlast, tfirst, curDose, dosenum and the per-compartment
// tlastS, tfirstS, curDoseS) a modeled rate()/dur() start left, kept per thread
// by its record: the stop's event sensitivities read rate(), dur(), f() and
// alag() with it, not with a dose given while the infusion ran.  An entry is
// the subject, its epoch, the start record, then the history.
#define _ES_OH_KEY 3
static inline std::vector<double>& _esOnHists() {
  RX_TLS_OBJ(static, std::vector<double>, v);
  return v;
}
// the saved states ES_AT_POS() puts back after its statement
static inline std::vector<double>& _esOnHistSaved() {
  RX_TLS_OBJ(static, std::vector<double>, v);
  return v;
}
// what a kept start belongs to, with its subject: the epoch restarts with every
// solve, so the solve's generation too
static inline double _esOnSetup(rx_solving_options_ind *ind) {
  return (double)rx_global.subjConstGen * 1048576.0 + (double)ind->subjConstEpoch;
}
static inline int _esOnHistNc(rx_solving_options_ind *ind) {
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  int nc = op->neq + op->extraCmt;
  return (nc <= 0 || ind->tlastS == NULL || ind->tfirstS == NULL || ind->curDoseS == NULL) ? 0 : nc;
}
// doubles of a kept history: the times and amounts, then the dose-time slots (the
// first half of ind->esTlS, _esTlEvent())
static inline size_t _esOnHistLen(rx_solving_options_ind *ind, int nc) {
  return 4 + 3 * (size_t)nc + (ind->esTlS == NULL ? 0 : (size_t)ind->esTlSCap / 2);
}
static inline void rxDoseHistGet(const rx_solving_options_ind *ind, int nc, double *o) {
  o[0] = ind->tlast; o[1] = ind->tfirst; o[2] = ind->curDose; o[3] = (double)ind->dosenum;
  std::copy(ind->tlastS, ind->tlastS + nc, o + 4);
  std::copy(ind->tfirstS, ind->tfirstS + nc, o + 4 + nc);
  std::copy(ind->curDoseS, ind->curDoseS + nc, o + 4 + 2 * nc);
}
static inline void rxDoseHistSet(rx_solving_options_ind *ind, int nc, const double *o) {
  ind->tlast = o[0]; ind->tfirst = o[1]; ind->curDose = o[2]; ind->dosenum = (int)o[3];
  std::copy(o + 4, o + 4 + nc, ind->tlastS);
  std::copy(o + 4 + nc, o + 4 + 2 * nc, ind->tfirstS);
  std::copy(o + 4 + 2 * nc, o + 4 + 3 * nc, ind->curDoseS);
}
static inline void _esOnHistGet(rx_solving_options_ind *ind, int nc, double *o) {
  rxDoseHistGet(ind, nc, o);
  if (ind->esTlS != NULL) std::copy(ind->esTlS, ind->esTlS + ind->esTlSCap / 2, o + 4 + 3 * nc);
}
static inline void _esOnHistSet(rx_solving_options_ind *ind, int nc, const double *o) {
  rxDoseHistSet(ind, nc, o);
  if (ind->esTlS != NULL) std::copy(o + 4 + 3 * nc, o + 4 + 3 * nc + ind->esTlSCap / 2, ind->esTlS);
}
// the entry of start record rec (-1: none)
static inline long _esOnHistFind(rx_solving_options_ind *ind, int nc, int rec) {
  const std::vector<double> &v = _esOnHists();
  size_t len = _ES_OH_KEY + _esOnHistLen(ind, nc);
  for (size_t k = 0; k + len <= v.size(); k += len) {
    if (v[k] == (double)ind->id && v[k + 1] == _esOnSetup(ind) && v[k + 2] == (double)rec) {
      return (long)k;
    }
  }
  return -1;
}
// keep the history the modeled start being handled leaves (after its handleTlastInline())
static inline void _esOnHistRemember(rx_solving_options_ind *ind) {
  int nc = _esOnHistNc(ind);
  if (nc == 0 || ind->idx >= ind->n_all_times) return;
  // no swap is running at a start: a save an R error skipped is dropped
  _esOnHistSaved().clear();
  std::vector<double> &v = _esOnHists();
  size_t len = _ES_OH_KEY + _esOnHistLen(ind, nc);
  // another subject (or the same one set up again): the kept entries are stale
  if (v.size() % len != 0 || (!v.empty() && (v[0] != (double)ind->id || v[1] != _esOnSetup(ind)))) {
    v.clear();
  }
  int rec = (ind->idx >= 0) ? ind->ix[ind->idx] : ind->idx;
  long k = _esOnHistFind(ind, nc, rec);
  if (k < 0) {
    k = (long)v.size();
    v.insert(v.end(), len, 0.0);
    v[k] = (double)ind->id; v[k + 1] = _esOnSetup(ind); v[k + 2] = (double)rec;
  }
  _esOnHistGet(ind, nc, &v[k + _ES_OH_KEY]);
}
// The state y(tau) an infusion's start reads its tables at and its
// total derivatives d y(tau(p), p) (_esOnYTotal()), kept per thread by its record
// (subject, _esOnSetup(), record, length, then the state): the rate()/dur()/f()
// derivatives read the state and its sensitivities, so the stop removes the
// forcing the start added only when it reads them there (#2641).
static inline std::vector<double>& _esOnYs() {
  RX_TLS_OBJ(static, std::vector<double>, v);
  return v;
}
// are the kept entries of this subject, set up and state length?
static inline int _esOnYValid(rx_solving_options_ind *ind, int neq) {
  const std::vector<double> &v = _esOnYs();
  return !v.empty() && v.size() % (4 + (size_t)neq) == 0 && v[0] == (double)ind->id &&
    v[1] == _esOnSetup(ind) && v[3] == (double)neq;
}
static inline long _esOnYFind(rx_solving_options_ind *ind, int rec, int neq) {
  const std::vector<double> &v = _esOnYs();
  if (!_esOnYValid(ind, neq)) return -1;
  for (size_t k = 0; k < v.size(); k += 4 + (size_t)neq) {
    if (v[k + 2] == (double)rec) return (long)k;
  }
  return -1;
}
// keep the state the infusion start being handled sees, with the deferred
// first-order jumps; returns the kept copy (`yp` when it cannot be kept)
static inline double *_esOnYRemember(rx_solving_options_ind *ind, double *yp, int neq) {
  // and the dose history it leaves, which f() may read too.  Always: an entry is
  // only dropped at another subject, so one an earlier solve left must be overwritten
  _esOnHistRemember(ind);
  if (neq <= 0 || ind->idx >= ind->n_all_times) return yp;
  std::vector<double> &v = _esOnYs();
  int rec = (ind->idx >= 0) ? ind->ix[ind->idx] : ind->idx;
  if (!_esOnYValid(ind, neq)) v.clear();
  long k = _esOnYFind(ind, rec, neq);
  if (k < 0) {
    k = (long)v.size();
    v.insert(v.end(), 4 + (size_t)neq, 0.0);
    v[k] = (double)ind->id; v[k + 1] = _esOnSetup(ind);
    v[k + 2] = (double)rec; v[k + 3] = (double)neq;
  }
  double *y = &v[k + 4];
  std::copy(yp, yp + neq, y);
  if (ind->esHasPending && ind->esPendingJump != NULL) {
    int n = _rxEsNState * (1 + _rxEsNParam);
    for (int i = _rxEsNState; i < n && i < neq; i++) y[i] += ind->esPendingJump[i];
  }
  return y;
}
// the state the start at record rec read, or `y` when none was kept
static inline double *_esOnYRec(rx_solving_options_ind *ind, int rec, double *y, int neq) {
  long k = _esOnYFind(ind, rec, neq);
  return k < 0 ? y : &_esOnYs()[k + 4];
}
// _esOnYRec() of the start at sorted position pos
static inline double *_esOnY(rx_solving_options_ind *ind, int pos, double *y, int neq) {
  if (pos == _ES_NO_POS || (pos >= 0 && pos >= ind->n_all_times)) return y;
  return _esOnYRec(ind, pos >= 0 ? ind->ix[pos] : pos, y, neq);
}
// The state the windows an armed ss dose pushed read their tables at: the one its
// last start in handleSS() read them at, as that start's rate is the one they push
// (#2777); `y` when none is armed or kept.
static inline double *_esSSY(rx_solving_options_ind *ind, double *y, int neq) {
  long k = _esSSRec == INT_MIN ? -1 : _esOnYFind(ind, _esSSRec, neq);
  return k < 0 ? y : &_esOnYs()[k + 4];
}
// the state the tables of an infusion window's switch are read at: its start's (onPos
// at a modeled (K >= 0) stop, ind->esFRec at a fixed rate's, ind->esFIdx at a fixed
// duration's, the current record at the start, _esSSY() for a pushed steady-state
// window), or yR when the caller has it.
static inline double *_esWinY(rx_solving_options_ind *ind, int K, int stop, int onPos,
                              double *y, int neq, double *yR) {
  if (yR != NULL) return yR;
  if (_esSSRec != INT_MIN) return _esSSY(ind, y, neq);
  if (K >= 0) return _esOnY(ind, stop ? onPos : ind->idx, y, neq);
  if (ind->whI == EVIDF_INF_RATE && stop && ind->esFRec > 0) {
    return _esOnYRec(ind, ind->esFRec - 1, y, neq);
  }
  if (ind->whI != EVIDF_INF_DUR) return y;
  if (!stop) return _esOnY(ind, ind->idx, y, neq);
  return ind->esFIdx > 0 ? _esOnY(ind, ind->esFIdx - 1, y, neq) : y;
}

// put the history the start at sorted position pos left on the subject; 1 when it did (undo with _esOnHistOut())
static inline int _esOnHistIn(rx_solving_options_ind *ind, int pos) {
  if (pos == _ES_NO_POS || (pos >= 0 && pos >= ind->n_all_times)) return 0;
  int nc = _esOnHistNc(ind);
  if (nc == 0 || _esOnHists().empty()) return 0;
  long k = _esOnHistFind(ind, nc, pos >= 0 ? ind->ix[pos] : pos);
  if (k < 0) return 0;
  std::vector<double> &s = _esOnHistSaved();
  size_t len = _esOnHistLen(ind, nc), at = s.size();
  s.insert(s.end(), len, 0.0);
  _esOnHistGet(ind, nc, &s[at]);
  _esOnHistSet(ind, nc, &_esOnHists()[k + _ES_OH_KEY]);
  return 1;
}
static inline void _esOnHistOut(rx_solving_options_ind *ind, int in) {
  if (!in) return;
  int nc = _esOnHistNc(ind);
  std::vector<double> &s = _esOnHistSaved();
  size_t len = _esOnHistLen(ind, nc);
  if (s.size() < len) return;
  _esOnHistSet(ind, nc, &s[s.size() - len]);
  s.erase(s.end() - len, s.end());
}

// Run `stmt` with ind->idx at sorted position pos (unchanged for _ES_NO_POS)
// (with the data record of that position as esFRec, where f() is read: the
// generated code would otherwise step back from a stop record that is not there)
// and the dose history that start left (_esOnHistRemember())
#define ES_AT_POS(ind, pos, ...) do { \
    rxReadAt _esOnAt(ind); /* puts the read record back */ \
    int _esOnPos = (pos), _esRecSave = (ind)->esFRec; \
    int _esOnHist = _esOnHistIn((ind), _esOnPos); \
    if (_esOnPos != _ES_NO_POS) { \
      (ind)->idx = _esOnPos; \
      if (_esOnPos >= 0 && _esOnPos < (ind)->n_all_times) (ind)->esFRec = (ind)->ix[_esOnPos] + 1; \
    } \
    __VA_ARGS__; \
    (ind)->esFRec = _esRecSave; \
    _esOnHistOut((ind), _esOnHist); \
  } while (0)
#define ES_AT_ON(ind, ...) ES_AT_POS(ind, _esOnIdx(ind), __VA_ARGS__)
static inline double _esReadLag(rxReadAt *at, double t);   // rxode2parseGetTime.h
static inline double *lagStateRead(rx_solving_options_ind *ind, double *y);   // rxode2parseGetTime.h

// A running modeled infusion that updateModeledRates() read again (rxode2#1586).
// The derivatives of an event quantity are kept as jets over the masks of up to
// three directions (mask 1, 2, 4 first order, 3, 5, 6 pairs, 7 the triple), one
// slot per first-order parameter p, then per second-order pair (p, q), then per
// third-order slot.  Per start record and thread:
//   [subject, _esOnSetup(), start record, t_last, length,
//    then per slot the jets of: F*amt, amount delivered up to t_last, t_last,
//    alag, rate in force, rate()/dur() as last read]
#define _ES_RR_KEY 5
enum { _ES_RR_A = 0, _ES_RR_P, _ES_RR_T, _ES_RR_TAU, _ES_RR_R, _ES_RR_Q, _ES_RR_N };
static inline std::vector<double>& _esRr() {
  RX_TLS_OBJ(static, std::vector<double>, v);
  return v;
}
static inline long _esRrFind(rx_solving_options_ind *ind, int on) {
  const std::vector<double> &v = _esRr();
  if (v.empty() || v[0] != (double)ind->id || v[1] != _esOnSetup(ind)) return -1;
  for (size_t k = 0; k < v.size(); k += (size_t)v[k + 4]) {
    if (v[k + 2] == (double)on) return (long)k;
  }
  return -1;
}
// a start record that is solved again has no re-read yet
static inline void _esRrErase(rx_solving_options_ind *ind, int on) {
  if (_esRr().empty()) return;
  long k = _esRrFind(ind, on);
  if (k >= 0) _esRr().erase(_esRr().begin() + k, _esRr().begin() + k + (long)_esRr()[k + 4]);
}
// the entry of the stop being handled, or NULL
static inline double *_esRrStop(rx_solving_options_ind *ind) {
  if (_esRr().empty()) return NULL;
  int rec = _esOnRec(ind);
  long k = rec == _ES_NO_POS ? -1 : _esRrFind(ind, rec);
  return k < 0 ? NULL : &_esRr()[k];
}
static inline double *_esRrJet(double *e, int slot, int part) {
  return e + _ES_RR_KEY + ((size_t)slot * _ES_RR_N + part) * 8;
}
// h = a*b and h = a/b of jets
static inline void _esJetMul(const double *a, const double *b, double *h) {
  for (int m = 0; m < 8; m++) {
    h[m] = 0.0;
    for (int q = 0; q < 8; q++) if ((q & m) == q) h[m] += a[q] * b[m ^ q];
  }
}
static inline void _esJetDiv(const double *a, const double *b, double *h) {
  for (int m = 0; m < 8; m++) {
    double acc = a[m];
    for (int q = 0; q < m; q++) if ((q & m) == q) acc -= h[q] * b[m ^ q];
    h[m] = (b[0] != 0.0) ? acc / b[0] : 0.0;
  }
}
// the moved end of a re-read infusion stopping at t: its derivatives into end[1..7]
static inline void _esRrEnd(double *e, int slot, int isRate, double t, double *end) {
  if (isRate) {
    double left[8];
    for (int m = 1; m < 8; m++) left[m] = _esRrJet(e, slot, _ES_RR_A)[m] - _esRrJet(e, slot, _ES_RR_P)[m];
    left[0] = _esRrJet(e, slot, _ES_RR_R)[0] * (t - e[3]);
    _esJetDiv(left, _esRrJet(e, slot, _ES_RR_R), end);
    for (int m = 1; m < 8; m++) end[m] += _esRrJet(e, slot, _ES_RR_T)[m];
  } else {
    for (int m = 1; m < 8; m++) end[m] = _esRrJet(e, slot, _ES_RR_TAU)[m] + _esRrJet(e, slot, _ES_RR_Q)[m];
  }
}
// the entry of a modeled window's stop (K >= 0), or NULL
static inline double *_esRrStopOf(rx_solving_options_ind *ind, int stop, int K) {
  return (stop && K >= 0) ? _esRrStop(ind) : NULL;
}
// first order at a re-read infusion's stop: the event time and rate derivatives
static inline void _esRrStopFirst(double *e, int kind_is_rate, double t, int np, double *tau, double *dr) {
  for (int p = 0; e != NULL && p < np; p++) {
    double end[8];
    _esRrEnd(e, p, kind_is_rate, t, end);
    tau[p] = end[1];
    dr[p] = -_esRrJet(e, p, _ES_RR_R)[1];
  }
}
// and second order, of pair slot `slot`
static inline void _esRrStopPair(double *e, int slot, int isRate, double t, double *tpq, double *rpq) {
  if (e == NULL) return;
  double end[8];
  _esRrEnd(e, slot, isRate, t, end);
  *tpq = end[3];
  *rpq = _esRrJet(e, slot, _ES_RR_R)[3];
}
// the first-order stop of a re-read modeled rate(): the forcing to remove, and the
// jump without the alag() row's part
static inline void _esRrStopRate(double *e, int p, double rate, double t, double *dR, double *jmp) {
  if (e == NULL) return;
  double end[8];
  _esRrEnd(e, p, 1, t, end);
  *dR = _esRrJet(e, p, _ES_RR_R)[1];
  *jmp = rate * (end[1] - _esRrJet(e, p, _ES_RR_TAU)[1]);
}
// and of a modeled dur()
static inline void _esRrStopDur(double *e, int p, double *dDur, double *dR) {
  if (e == NULL) return;
  *dDur = _esRrJet(e, p, _ES_RR_Q)[1];
  *dR = _esRrJet(e, p, _ES_RR_R)[1];
}
// a modeled start: keep the dose history and forget an earlier solve's re-read
static inline void _esOnStart(rx_solving_options_ind *ind) {
  _esOnHistRemember(ind);
  _esRrErase(ind, ind->idx >= 0 ? ind->ix[ind->idx] : ind->idx);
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

// The dose history from before the dose being applied.  getLag() times a
// dose with it, but handle_evid() records the dose before its event
// sensitivities read alag(), so rxEsLag() swaps it back while the history is
// still the one the dose left (same solve, subject, record and dosenum).
// `late`: another dose arrived after this dose's record time, so the history
// before it is not the one getLag() read at that time.  `inf`: an infusion or
// a steady-state dose (_esLagHistInf()).  `tlN`: when > 0, the dose-time slots
// from before the dose are esTlS[tlN, 2 tlN) (_esTlEvent()).
typedef struct {
  int on, gen, epoch, id, idx, cmt, dosenum, late, inf, tlN;
  _esTlHist h;
} _esLagHistT;
static thread_local _esLagHistT _esLagHist = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, {0, 0, 0, 0, 0, 0, 0}};

// The saved history belongs to this solve, subject and dose count
static inline int _esLagHistOwn(rx_solving_options_ind *ind, int id) {
  return _esLagHist.on && _esLagHist.gen == rx_global.subjConstGen &&
    _esLagHist.epoch == ind->subjConstEpoch && _esLagHist.id == id &&
    _esLagHist.dosenum == ind->dosenum;
}

// An infusion or a steady-state dose: its stop or its cycles read alag()
// with another history than the one before the dose
static inline int _esLagHistInf(rx_solving_options_ind *ind) {
  int w = ind->wh0;
  return _rxIsInfusionFlg(ind->whI) || ind->doSS ||
    (w >= EVID0_SS0 && w <= EVID0_SSINF3) || w == EVID0_SS20 || w == EVID0_SS2 ||
    w == EVID0_SSINF;
}

// A dose arriving after record time td, by the history h from before it
static inline int _esLagHistLate(rx_solving_options_ind *ind, const _esTlHist *h) {
  // tlast is stored without the reset shift (handleTlastInline())
  double td = (ind->idx >= 0 ? getAllTimes(ind, ind->ix[ind->idx]) : getAllTimes(ind, ind->idx)) +
    ind->curShift;
  return !ISNA(h->tlast) && h->tlast > td && !isSameTime(h->tlast, td);
}

// Call after handleTlastInline() with the history `h` from before it.  A
// dose handleTlastInline() did not count (one landing with an earlier dose
// into the same compartment) shares that dose's history; when a dose into
// another compartment came between them it is unknown, so it is refused if
// read (late).
static inline void _esLagHistArm(rx_solving_options_ind *ind, int id, const _esTlHist *h) {
  if (ind->dosenum == h->dosenum) {
    if (!_esLagHistOwn(ind, id)) return;
    if (_esLagHist.cmt != ind->cmt) {
      _esLagHist.cmt = ind->cmt;
      _esLagHist.h = *h;
      _esLagHist.late = 1;
    } else {
      _esLagHist.late |= _esLagHistLate(ind, &_esLagHist.h);
    }
    _esLagHist.idx = ind->idx;
    _esLagHist.inf |= _esLagHistInf(ind);
    return;
  }
  _esLagHist.on = 1; _esLagHist.gen = rx_global.subjConstGen;
  _esLagHist.epoch = ind->subjConstEpoch; _esLagHist.id = id; _esLagHist.idx = ind->idx;
  _esLagHist.cmt = ind->cmt; _esLagHist.dosenum = ind->dosenum;
  _esLagHist.late = _esLagHistLate(ind, h);
  _esLagHist.inf = _esLagHistInf(ind);
  _esLagHist.tlN = 0;
  _esLagHist.h = *h;
}

// Swap the dose-time slots with their copy from before the dose (#2537)
static inline void _esTlSlotSwap(rx_solving_options_ind *ind, int n) {
  if (n <= 0 || ind->esTlS == NULL || ind->esTlSCap < 2 * n) return;
  double *a = ind->esTlS, *b = a + n;
  for (int i = 0; i < n; i++) {
    double v = a[i];
    a[i] = b[i];
    b[i] = v;
  }
}

static inline int _esLagHistDue(rx_solving_options_ind *ind, int id) {
  return _esLagHistOwn(ind, id) && _esLagHist.idx == ind->idx;
}

static inline _esTlHist _esTlHistGet(rx_solving_options_ind *ind, int c) {
  _esTlHist h = {ind->tlast, ind->tlastS[c], ind->tfirst, ind->tfirstS[c],
                 ind->curDose, ind->curDoseS[c], ind->dosenum};
  return h;
}

// An event-sensitivity derivative of alag() (dLagEs, d2LagEs, dLagQEs) of
// subject `id`, evaluated as getLag() evaluates alag(): an addl repeat reads
// its nocb covariates at the dose record it repeats (rxode2parseGetTime.h)
static inline void rxEsLag(t_dLag fn, int id, double t, double *y, double *out) {
  if (_rxEsSSLag == 1) return;
  rx_solving_options_ind *ind = &(rx_global.subjects[id]);
  rxLagLog *log = ind->lagLog;
  if (log != NULL && ind->idx >= 0) {   // an adjoint: in the context the solve read this record's alag() in
    double tRead = log->call(log, ind, RX_LAG_ENTER, ind->ix[ind->idx], t);
    if (!ISNA(tRead)) {
      ind->_rxFlag = 15;
      fn(id, tRead, y, out);
      log->call(log, ind, RX_LAG_LEAVE, ind->ix[ind->idx], t);
      return;
    }
  }
  int hist = _esLagHistDue(ind, id), c = _esLagHist.cmt, used = ind->esTlUsed;
  int tlN = hist ? _esLagHist.tlN : 0;
  _esTlHist h;
  if (hist) {
    h = _esLagHist.h;
    _esTlSwap(ind, c, &h);
    _esTlSlotSwap(ind, tlN);
  }
  // the body sets 1 when this compartment's lag reads the dose history
  // (.rxEventSensMarkHist())
  ind->esTlUsed = -1 - ind->cmt;
  {
    rxReadAt at(ind);
    double tRec = _esReadLag(&at, t);
    y = lagStateRead(ind, y);
    // d3F, which also holds f()'s rows, reads the covariates at the dose record
    // (_rxFlag 15, see codegen.c)
    ind->_rxFlag = 15;
    fn(id, tRec, y, out);
  }
  if (hist) {
    _esTlSwap(ind, c, &h);
    _esTlSlotSwap(ind, tlN);
    if ((_esLagHist.late || _esLagHist.inf) && ind->esTlUsed == 1) rxErrSetExt(ind, rxExtErrEsLagHist);
  }
  ind->esTlUsed = used || ind->esTlUsed == 1;
}

// d3F read at the dose record as rate()/dur() are read (no lagParent)
static inline void rxEsRec(t_dLag fn, int id, double t, double *y, double *out) {
  rx_global.subjects[id]._rxFlag = 15;
  fn(id, t, y, out);
}

// Fill the event-parameter derivative tables at the pre-event state (f()'s with its
// total derivatives).
static inline void _esRm2Tables(_esRm2 *s, int id, double xout) {
  if (dLagEs != NULL) rxEsLag(dLagEs, id, xout, s->yPre, s->dLag);
  if (dFEs != NULL) dFEs(id, xout, s->yF, s->dF);
  if (d2LagEs != NULL) rxEsLag(d2LagEs, id, xout, s->yPre, s->d2Lag);
  if (d2FEs != NULL) d2FEs(id, xout, s->yF, s->d2F);
  if (dLagQEs != NULL) rxEsLag(dLagQEs, id, xout, s->yPre, s->dLagQ);
  if (dFQEs != NULL) dFQEs(id, xout, s->yF, s->dFQ);
}

// Full right-hand side before the event, after it at fixed time (S+ =
// gx*S_c- + gp on the event row) and after the full 1st-order jump.  `y` is
// neq scratch.
static inline void _esRm2Rhs(_esRm2 *s, int id, double xout, double xcPost,
                             int neq, double *y, rx_solving_options_ind *ind) {
  int c = s->cmt, ns = s->ns, np = s->np;
  int on = _esPreFlag(ind, c, s->preOff);
  s->haveR = _esRhsFull(id, xout, s->yPre, neq, s->rPre, ind);
  ind->on[c] = on;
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

// Second-order compartment of (state k, params p, q) after the states and the
// first-order block.  Full grid: q-outer/p-inner (matExp p-outer/q-inner).  A
// symmetric grid (_rxEsSym kept pairs per state) addresses the layout .rxSens
// built through _rxEsSymTab[p * np2 + q] (the kept pair's ordinal, -1 for a
// dropped pair): the mirror pair holds the same increment, so callers skip it.
// A pruned second-order block (_rxEsI2) maps (pair, state) to its compartment,
// -1 for a pruned state, which is zero and stays zero (callers skip it too).
static inline int _esIdx2(int ns, int np, int np2, int p, int q, int k) {
  if (_rxEsSym > 0) {
    int o = _rxEsSymTab[p * np2 + q];
    if (o < 0) return -1;
    if (_rxEsI2 == NULL) return ns * (1 + np) + ns * o + k;
    return (ns == _rxEsI2Ns && o < _rxEsSym) ? _rxEsI2[o * ns + k] : -1;
  }
  return _rxEsUseCalcJac ? ns * (1 + np) + k + ns * (p * np2 + q) : ns * (1 + np) + k + ns * (p + q * np);
}
// Whether a derivative of any order moves a dose's alag(): its n first ones l,
// and with np2 > 0 the calcSens2 ones lq and the n x np2 mixed ones l2.  The
// first ones alone do not tell: 0.5 + th * eta at th = eta = 0 has only the
// mixed one.
static inline int _esLagMoves(const double *l, int n, const double *lq,
                              const double *l2, int np2) {
  for (int i = 0; i < n; i++) if (l[i] != 0.0) return 1;
  for (int i = 0; i < np2; i++) if (lq[i] != 0.0) return 1;
  for (int i = 0; i < n * np2; i++) if (l2[i] != 0.0) return 1;
  return 0;
}
// Compartments needed through the second-order block.
static inline int _esNeed2(int ns, int np, int np2) {
  if (_rxEsSym > 0 && _rxEsI2 != NULL) return _rxEsI2Need;
  return ns * (1 + np) + ns * (_rxEsSym > 0 ? _rxEsSym : np * np2);
}
// yp[second-order slot] += v (a dropped mirror swallows it).
static inline void _esAdd2(double *yp, int ns, int np, int np2, int p, int q, int k, double v) {
  int c = _esIdx2(ns, np, np2, p, q, k);
  if (c >= 0) yp[c] += v;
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
  return _esDtauRowDt(id, xout, s->yPre, s->cmt, s->ns, neq, xcPost, s->gx, s->preOff,
                      s->map, s->dDt, ind);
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
        _esAdd2(yp, ns, np, np2, _p, _q, _k, _t);
      }
    }
  }
}

// Second-order jump of a replace (gx = 0) or multiply (gx = alpha) event, or of
// a compartment switched on (preOff, gx = 1: the state is kept), at
// tau.  The 1st-order map is S^p_c+ = gx*S^p_c- + gp_p + D_c*tau_p, S^p_k+ =
// S^p_k- + D_k*tau_p with D the _esDtauRow() saltation and gp_p = d(F*amt)/dp
// (times x_c for multiply).  Differentiating it wrt q at fixed time and adding
// the moving-boundary term (when tau_q != 0) gives the S^{pq} increments added
// here; the caller has already applied gx*S^{pq}_c-.  d(f_k)/dq and dS^p/dt
// are sensitivity rows of the full right-hand side (_esRhsFull), so ODE and
// matExp() models share the formula.  `yPre` is the full pre-event state, `yF`
// the state the derivatives of f() are read at (_esDoseY());
// `row` (D) may be NULL when the event time is fixed.
static inline void _esReplMult2(int id, double xout, double *yp, double *yPre, double *yF,
                                int cmt, int ns, int np, int neq, double gx,
                                double xcPost, double rawAmt, int isMult, int preOff,
                                double *row, rx_solving_options_ind *ind) {
  int np2 = _rxEsNParam2;
  if (np2 <= 0 || dLagJacEs == NULL || _esNeed2(ns, np, np2) > neq) return;
  double *_esBuf = (double*) calloc(_esRm2Size(ns, np, np2, neq), sizeof(double));
  int on = _esPreFlag(ind, cmt, preOff);
  double *_esMap = _esRhsQ(id, xout, yPre, ns, np2);
  ind->on[cmt] = on;
  if (_esBuf != NULL && _esMap != NULL) {
    _esRm2 s;
    double *_esY = _esRm2Init(&s, _esBuf, ns, np, np2, neq);
    s.yPre = yPre; s.yF = (yF != NULL) ? yF : yPre; s.map = _esMap;
    s.cmt = cmt; s.isMult = isMult; s.preOff = preOff;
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

// ---- ev3: third-order event jumps, any third-order layout ----
// An event at tau(p) (fixed, or moving with alag/rate/dur) maps the totals
// u_A = D_A[x(tau(p))] = x_A + T_A by a fixed-time map z = G(u) (bolus z_c =
// u_c + amt*F, replace amt*F, multiply amt*F*u_c, window switch z = u), and
// x+_A = z_A - T+_A.  T_A = sum over B < A and the set partitions P of A\B of
// X(|P|, B) * prod tau_P with X(n, B) = d^n/dt^n d_B x on that side (Faa di
// Bruno).  A, B: bit masks over a slot's three indices.  X(1, B) are rows of
// the full right-hand side; X(2, B) and X(3, 0) are rows with a helper
// direction c0 (c1 for a = c0) in time's place (a sensitivity row is affine in
// the states carrying one direction).  That holds no explicit time derivative, so
// a right-hand side that reads t (flag 8) takes X(2, B) and X(3, 0) from
// differences along the solution instead (_esEv3SideT()).  Tables and the slot
// trailer come from d3FEs (.rxEventSensEv3Tab()); _rxEsNParam3 = number of slots.
#define _ES_EV3_ADD 0
#define _ES_EV3_REPL 1
#define _ES_EV3_MULT 2
#define _ES_EV3_NONE 3
typedef struct {
  double *buf, *bufL;     // d3FEs output (bufL: read as alag is read)
  const double *hc, *sl;  // helper compartments (a, c0), (c0, a); slots
  int ns, np, np2, n3, flag, c0, c1;
} _esEv3Tr;

// tagged: the default member initializers make it non-C-compatible, and clang
// warns when a typedef is all that names such a type
typedef struct _esEv3Side {
  // full RHS, x_tt, x_ttt, x_tta (a*ns + k)
  double *E0 = nullptr, *X2 = nullptr, *X3 = nullptr, *Xa = nullptr;
  double sg = -1.0; // where _esEv3SideT() reads: -1 before the event, 1 after
} _esEv3Side;

static inline int _esEv3On(void) {
  return _esOn() && _rxEsNParam3 > 0 && _rxEsNParam2 > 0 && _rxEsNParam > 0 &&
    d3FEs != NULL && !_rxEsUseCalcJac && dydtEs != NULL;
}

// any third-order jump (the full ev3, or the fixed-time fallback _esEv3Fixed)
static inline int _esEv3Any(void) {
  return _esOn() && _rxEsNParam3 > 0 && _rxEsNParam > 0 && d3FEs != NULL;
}

static inline size_t _esEv3Size(int ns, int np, int n3) {
  return 4 * (size_t)ns * n3 + 3 + 2 * (size_t)ns * np + (size_t)n3 * (6 + 4 * (size_t)ns);
}

static inline const double *_esEv3Sl(const _esEv3Tr *tr, int s) {
  return tr->sl + (size_t)s * (6 + 4 * tr->ns);
}

// compartment of mask m (0 the state, 1/2/4 first order, 3/5/6 pairs, 7 the slot)
static inline int _esEv3C(const _esEv3Tr *tr, const double *sl, int m, int k) {
  int ns = tr->ns;
  switch (m) {
  case 1: return ns + (int) sl[0] * ns + k;
  case 2: return ns + (int) sl[1] * ns + k;
  case 4: return ns + (int) sl[2] * ns + k;
  case 3: return (int) sl[6 + k];
  case 5: return (int) sl[6 + ns + k];
  case 6: return (int) sl[6 + 2 * ns + k];
  case 7: return (int) sl[6 + 3 * ns + k];
  }
  return k;
}

static inline void _esEv3Free(_esEv3Tr *tr) {
  if (tr->buf != NULL) free(tr->buf);
  if (tr->bufL != NULL) free(tr->bufL);
  tr->buf = tr->bufL = NULL;
}

// 1 when the loaded ev3 table indices are within bounds of neq
static inline int _esEv3Valid(const _esEv3Tr *tr, int neq) {
  int ns = tr->ns, np = tr->np, n3 = tr->n3;
  int ok = (tr->flag & 1) && ns * (1 + np) <= neq;
  for (size_t i = 0; ok && i < 2 * (size_t)ns * np; i++) ok = tr->hc[i] < neq;
  for (int s = 0; ok && s < n3; s++) {
    const double *sl = _esEv3Sl(tr, s);
    for (int j = 0; ok && j < 3; j++) ok = sl[j] >= 0 && sl[j] < np;
    for (int j = 6; ok && j < 6 + 4 * ns; j++) ok = sl[j] >= 0 && sl[j] < neq;
  }
  return ok;
}

// the pair compartment of state k in a helper block h (-1 absent)
static inline int _esEv3Hc(const double *h, int ns, int k) {
  return h[k] >= 0 ? (int) h[k] : (int) h[ns + k];
}

// drop the moving jumps when their helper directions are not usable (flag 8
// needs none)
static inline void _esEv3CheckDirs(_esEv3Tr *tr) {
  if ((tr->flag & 10) != 2) return;
  int ns = tr->ns, np = tr->np;
  if (tr->c0 < 0 || tr->c0 >= np || tr->c1 < -1 || tr->c1 >= np) {
    tr->flag &= 1;
  } else if (tr->c1 < 0) {
    // no second helper direction: the (c0, c0) row (_esEv3SideXtaDiag)
    const double *hd = tr->hc + (size_t)tr->c0 * 2 * ns;
    for (int k = 0; k < ns; k++) if (_esEv3Hc(hd, ns, k) < 0) tr->flag &= 1;
  }
}

// 1 when the model carries ev3 tables (bounds checked against neq)
static inline int _esEv3Load(_esEv3Tr *tr, int id, double xout, double *y, int neq) {
  tr->buf = tr->bufL = NULL;
  if (!_esEv3On() || _rxEsNState * (1 + _rxEsNParam) > neq) return 0;
  int ns = _rxEsNState, np = _rxEsNParam, n3 = _rxEsNParam3;
  size_t n = _esEv3Size(ns, np, n3);
  tr->buf = (double*) rxMemCalloc(fixed, n, sizeof(double));
  if (tr->buf == NULL) return 0;
  d3FEs(id, xout, y, tr->buf);
  const double *h = tr->buf + 4 * (size_t)ns * n3;
  tr->flag = (int) h[0];
  tr->ns = ns; tr->np = np; tr->np2 = _rxEsNParam2; tr->n3 = n3;
  tr->c0 = (int) h[1]; tr->c1 = (int) h[2];
  tr->hc = h + 3; tr->sl = tr->hc + 2 * (size_t)ns * np;
  int ok = _esEv3Valid(tr, neq);
  _esEv3CheckDirs(tr);
  if (!ok) {
    _esEv3Free(tr);
    return 0;
  }
  if (dRateEs != NULL || dDurEs != NULL) {
    // the rate() and dur() rows (K = 2, 3) read at the dose record, as rate()/dur() are
    double *bQ = (double*) rxMemCalloc(fixed, n, sizeof(double));
    if (bQ != NULL) {
      rxEsRec((t_dLag) d3FEs, id, xout, y, bQ);
      size_t o = 2 * (size_t)ns * n3;
      memcpy(tr->buf + o, bQ + o, o * sizeof(double));
      free(bQ);
    }
  }
  if (dLagEs != NULL) {
    tr->bufL = (double*) rxMemCalloc(fixed, n, sizeof(double));
    if (tr->bufL != NULL) rxEsLag((t_dLag) d3FEs, id, xout, y, tr->bufL);
  }
  return 1;
}

// Fixed-time third-order jump when the full ev3 tables are unavailable
// (matExp()/indLin(), or a slot without its second-order pairs): the slot's own
// compartment only, z = u + amt*d3F (add), amt*d3F (replace) or alpha*u
// (multiply, exact for a parameter-free f()).  Needs flag bit 4.
static inline void _esEv3Fixed(int id, double xout, double *yp, double *y0, int neq,
                               int c, int kind, double rawAmt, double alpha) {
  int ns = _rxEsNState, np = _rxEsNParam, n3 = _rxEsNParam3;
  if (c < 0 || c >= ns) return;
  double *buf = (double*) rxMemCalloc(fixed, _esEv3Size(ns, np, n3), sizeof(double));
  if (buf == NULL) return;
  d3FEs(id, xout, y0, buf);
  _esEv3Tr tr;
  const double *h = buf + 4 * (size_t)ns * n3;
  tr.ns = ns; tr.np = np; tr.n3 = n3;
  tr.hc = h + 3; tr.sl = tr.hc + 2 * (size_t)ns * np;
  if (((int) h[0]) & 4) {
    for (int s = 0; s < n3; s++) {
      int c3 = (int) _esEv3Sl(&tr, s)[6 + 3 * ns + c];
      if (c3 < 0 || c3 >= neq) continue;
      double d3 = rawAmt * buf[(size_t)c * n3 + s];
      if (kind == _ES_EV3_ADD) yp[c3] += d3;
      else if (kind == _ES_EV3_REPL) yp[c3] = d3;
      else if (kind == _ES_EV3_MULT) yp[c3] *= alpha;
    }
  }
  free(buf);
}

// derivatives over masks 1..7 of an event quantity of compartment c: first
// order d1 (c*np + a), second d2 (c*np*np2 + i2), third kind K of b; v[0] is
// the caller's
static inline void _esEv3Q(const _esEv3Tr *tr, const double *sl, int s, int c,
                           const double *d1, const double *d2, const double *b,
                           int K, double *v) {
  int np = tr->np, np2 = tr->np2;
  for (int m = 1; m < 8; m++) v[m] = 0.0;
  if (d1 != NULL) {
    v[1] = d1[c * np + (int) sl[0]];
    v[2] = d1[c * np + (int) sl[1]];
    v[4] = d1[c * np + (int) sl[2]];
  }
  if (d2 != NULL) {
    size_t o = (size_t)c * np * np2;
    v[3] = d2[o + (int) sl[3]];
    v[5] = d2[o + (int) sl[4]];
    v[6] = d2[o + (int) sl[5]];
  }
  if (b != NULL) v[7] = b[(size_t)K * tr->ns * tr->n3 + (size_t)c * tr->n3 + s];
}

// write v into the helper states of direction d (first order ns + d*ns + k,
// with the pair compartments h (two blocks of ns, -1 absent))
static inline void _esEv3Put(double *w, const double *h, int ns, const double *v) {
  for (int k = 0; k < ns; k++) {
    double x = (v == NULL) ? 0.0 : v[k];
    if (h[k] >= 0) w[(int) h[k]] = x;
    if (h[ns + k] >= 0) w[(int) h[ns + k]] = x;
  }
}

// x_tt and x_tta, a != c0: c0 in time's place
static inline int _esEv3SideXtt(const _esEv3Tr *tr, _esEv3Side *sd, int id, double xout,
                                double *y, int neq, double *w, double *e,
                                rx_solving_options_ind *ind) {
  int ns = tr->ns, np = tr->np, c0 = tr->c0;
  for (int z = 0; z < 2; z++) {
    memcpy(w, y, (size_t)neq * sizeof(double));
    for (int k = 0; k < ns; k++) w[ns + c0 * ns + k] = z ? 0.0 : sd->E0[k];
    for (int a = 0; a < np; a++) {
      if (a == c0) continue;
      _esEv3Put(w, tr->hc + (size_t)a * 2 * ns, ns, z ? NULL : sd->E0 + ns + a * ns);
    }
    if (!_esRhsFull(id, xout, w, neq, e + z * neq, ind)) return 0;
  }
  for (int k = 0; k < ns; k++) sd->X2[k] = e[ns + c0 * ns + k] - e[neq + ns + c0 * ns + k];
  for (int a = 0; a < np; a++) {
    if (a == c0) continue;
    const double *h = tr->hc + (size_t)a * 2 * ns;
    for (int k = 0; k < ns; k++) {
      int c = _esEv3Hc(h, ns, k);
      sd->Xa[a * ns + k] = (c >= 0) ? e[c] - e[neq + c] : 0.0;
    }
  }
  return 1;
}

// x_tta, a = c0: c1 in time's place (hb the (c1, c0), (c0, c1) compartments)
static inline int _esEv3SideXtaC0(const _esEv3Tr *tr, _esEv3Side *sd, const double *hb,
                                  int id, double xout, double *y, int neq, double *w,
                                  double *e, rx_solving_options_ind *ind) {
  int ns = tr->ns, c0 = tr->c0, c1 = tr->c1;
  for (int z = 0; z < 2; z++) {
    memcpy(w, y, (size_t)neq * sizeof(double));
    for (int k = 0; k < ns; k++) w[ns + c1 * ns + k] = z ? 0.0 : sd->E0[k];
    _esEv3Put(w, hb, ns, z ? NULL : sd->E0 + ns + c0 * ns);
    if (!_esRhsFull(id, xout, w, neq, e + z * neq, ind)) return 0;
  }
  for (int k = 0; k < ns; k++) {
    int c = _esEv3Hc(hb, ns, k);
    sd->Xa[c0 * ns + k] = (c >= 0) ? e[c] - e[neq + c] : 0.0;
  }
  return 1;
}

// x_tta at a = c0 without a second helper direction, by polarization of the
// (c0, c0) row E(s, v) (S_c0 = s, S_c0c0 = v, quadratic in s, linear in v):
// (E(S + x_t, 2 S_t) - E(S - x_t, -2 S_t)) / 4, S = S_c0 and S_t its slope
static inline int _esEv3SideXtaDiag(const _esEv3Tr *tr, _esEv3Side *sd, const double *hd,
                                    int id, double xout, double *y, int neq, double *w,
                                    double *e, rx_solving_options_ind *ind) {
  int ns = tr->ns, c0 = tr->c0;
  double *v = e + 2 * neq;
  for (int z = 0; z < 2; z++) {
    double sg = z ? -1.0 : 1.0;
    memcpy(w, y, (size_t)neq * sizeof(double));
    for (int k = 0; k < ns; k++) {
      w[ns + c0 * ns + k] = y[ns + c0 * ns + k] + sg * sd->E0[k];
      v[k] = 2.0 * sg * sd->E0[ns + c0 * ns + k];
    }
    _esEv3Put(w, hd, ns, v);
    if (!_esRhsFull(id, xout, w, neq, e + z * neq, ind)) return 0;
  }
  for (int k = 0; k < ns; k++) {
    int c = _esEv3Hc(hd, ns, k);
    sd->Xa[c0 * ns + k] = (c >= 0) ? 0.25 * (e[c] - e[neq + c]) : 0.0;
  }
  return 1;
}

// x_ttt from the (c0, c0) row: (E(x_t, x_tt) + E(-x_t, x_tt)) / 2 - E(0, 0)
static inline int _esEv3SideXtttDiag(const _esEv3Tr *tr, _esEv3Side *sd, const double *hd,
                                     int id, double xout, double *y, int neq, double *w,
                                     double *e, rx_solving_options_ind *ind) {
  int ns = tr->ns, c0 = tr->c0;
  for (int z = 0; z < 3; z++) {
    double sg = (z == 0) ? 1.0 : ((z == 1) ? -1.0 : 0.0);
    memcpy(w, y, (size_t)neq * sizeof(double));
    for (int k = 0; k < ns; k++) w[ns + c0 * ns + k] = sg * sd->E0[k];
    _esEv3Put(w, hd, ns, (z < 2) ? sd->X2 : NULL);
    if (!_esRhsFull(id, xout, w, neq, e + z * neq, ind)) return 0;
  }
  for (int k = 0; k < ns; k++) {
    int c = _esEv3Hc(hd, ns, k);
    sd->X3[k] = (c >= 0) ? 0.5 * (e[c] + e[neq + c]) - e[2 * neq + c] : 0.0;
  }
  return 1;
}

// x_ttt = E(x_t, x_t, x_tt) - E(x_t, 0, 0) - E(0, x_t, 0) + E(0, 0, 0),
// E(a, b, v) the (c0, c1) row at S_c0 = a, S_c1 = b, S_c0c1 = v
static inline int _esEv3SideXttt(const _esEv3Tr *tr, _esEv3Side *sd, const double *hb,
                                 int id, double xout, double *y, int neq, double *w,
                                 double *e, rx_solving_options_ind *ind) {
  int ns = tr->ns, c0 = tr->c0, c1 = tr->c1;
  for (int z = 0; z < 4; z++) {
    memcpy(w, y, (size_t)neq * sizeof(double));
    for (int k = 0; k < ns; k++) {
      w[ns + c0 * ns + k] = (z < 2) ? sd->E0[k] : 0.0;
      w[ns + c1 * ns + k] = (z == 0 || z == 2) ? sd->E0[k] : 0.0;
    }
    _esEv3Put(w, hb, ns, z ? NULL : sd->X2);
    if (!_esRhsFull(id, xout, w, neq, e + z * neq, ind)) return 0;
  }
  for (int k = 0; k < ns; k++) {
    int c = _esEv3Hc(hb, ns, k);
    sd->X3[k] = (c >= 0) ? e[c] - e[neq + c] - e[2 * neq + c] + e[3 * neq + c] : 0.0;
  }
  return 1;
}

// One point of _esEv3SideT(): the right-hand side a time s from the event, at
// y + s*v1 + s^2/2*v2 (v2 may be NULL)
static inline int _esEv3Path(int id, double xout, const double *y, const double *v1,
                             const double *v2, double s, int neq, double *w, double *out,
                             rx_solving_options_ind *ind) {
  for (int i = 0; i < neq; i++) {
    w[i] = y[i] + s * v1[i] + (v2 == NULL ? 0.0 : 0.5 * s * s * v2[i]);
  }
  return _esRhsFull(id, xout + s, w, neq, out, ind);
}

// The step of _esEv3SideT(): 2^-10, halved (to 2^-20) while 64 steps of the
// right-hand side f would move a state by more than max(1, |y|): a fast
// infusion otherwise takes the points far from the event's state
static inline double _esEv3Step(const double *y, const double *f, int ns) {
  double h = 1.0 / 1024.0;
  for (int k = 0; k < ns; k++) {
    while (h > 1.0 / 1048576.0 && 64.0 * h * fabs(f[k]) > fmax(1.0, fabs(y[k]))) h *= 0.5;
  }
  return h;
}

// x_tt, x_tta and x_ttt of a right-hand side that reads t: the first and second
// derivative of the right-hand side along the solution, from five points on the
// side's own side of the event (a switch in t at the event is not straddled, and
// the value at the event is not used).  The points stay at times >= 0: an event
// within 5 steps of 0 reads both sides after it.  w (neq) and e (3*neq) scratch.
static inline int _esEv3SideT(const _esEv3Tr *tr, _esEv3Side *sd, int id, double xout,
                              double *y, int neq, double *w, double *e,
                              rx_solving_options_ind *ind) {
  // weights (times 12) of the first and second derivative at 0 from 1, ..., 5
  static const double w1[5] = {-77.0, 214.0, -234.0, 122.0, -25.0};
  static const double w2[5] = {71.0, -236.0, 294.0, -164.0, 35.0};
  const double h = _esEv3Step(y, sd->E0, tr->ns); // a power of two: xout + j*h is exact
  const double sg = xout >= 0.0 && xout < 5.0 * h ? 1.0 : sd->sg;
  int ns = tr->ns, np = tr->np;
  double *y2 = e + neq, *y3 = e + 2 * neq;
  for (int i = 0; i < neq; i++) y2[i] = y3[i] = 0.0;
  for (int j = 0; j < 5; j++) {
    if (!_esEv3Path(id, xout, y, sd->E0, NULL, sg * (j + 1) * h, neq, w, e, ind)) return 0;
    for (int i = 0; i < neq; i++) y2[i] += w1[j] * e[i] / (12.0 * sg * h);
  }
  for (int j = 0; j < 5; j++) {
    if (!_esEv3Path(id, xout, y, sd->E0, y2, sg * (j + 1) * h, neq, w, e, ind)) return 0;
    for (int i = 0; i < neq; i++) y3[i] += w2[j] * e[i] / (12.0 * h * h);
  }
  for (int k = 0; k < ns; k++) {
    sd->X2[k] = y2[k];
    sd->X3[k] = y3[k];
    for (int a = 0; a < np; a++) sd->Xa[a * ns + k] = y2[ns + a * ns + k];
  }
  return 1;
}

// x_tt, x_tta and x_ttt of one side, sd->E0 filled
static inline int _esEv3SideMoved(const _esEv3Tr *tr, _esEv3Side *sd, int id, double xout,
                                  double *y, int neq, double *w, double *e,
                                  rx_solving_options_ind *ind) {
  if (tr->flag & 8) return _esEv3SideT(tr, sd, id, xout, y, neq, w, e, ind);
  int ns = tr->ns, c1 = tr->c1;
  if (c1 < 0) {
    const double *hd = tr->hc + (size_t)tr->c0 * 2 * ns; // (c0, c0)
    return _esEv3SideXtt(tr, sd, id, xout, y, neq, w, e, ind) &&
      _esEv3SideXtaDiag(tr, sd, hd, id, xout, y, neq, w, e, ind) &&
      _esEv3SideXtttDiag(tr, sd, hd, id, xout, y, neq, w, e, ind);
  }
  const double *hb = tr->hc + (size_t)c1 * 2 * ns; // (c1, c0), (c0, c1)
  return _esEv3SideXtt(tr, sd, id, xout, y, neq, w, e, ind) &&
    _esEv3SideXtaC0(tr, sd, hb, id, xout, y, neq, w, e, ind) &&
    _esEv3SideXttt(tr, sd, hb, id, xout, y, neq, w, e, ind);
}

// time derivatives of one side: y the hierarchy, ir its infusion rates (NULL:
// IR as is); mv = 0 stops at the right-hand side.  w (neq) and e (4*neq)
// scratch.
static inline int _esEv3SideEval(const _esEv3Tr *tr, _esEv3Side *sd, int id, double xout,
                                 double *y, double *IR, const double *ir, int neq, int mv,
                                 double *w, double *e, rx_solving_options_ind *ind) {
  int ok;
  double *save = NULL;
  if (ir != NULL) {
    save = (double*) rxMemMalloc(fixed, (size_t)neq * sizeof(double));
    if (save == NULL) return 0;
    memcpy(save, IR, (size_t)neq * sizeof(double));
    memcpy(IR, ir, (size_t)neq * sizeof(double));
  }
  ok = _esRhsFull(id, xout, y, neq, sd->E0, ind);
  if (ok && mv) ok = _esEv3SideMoved(tr, sd, id, xout, y, neq, w, e, ind);
  if (save != NULL) {
    memcpy(IR, save, (size_t)neq * sizeof(double));
    free(save);
  }
  return ok;
}

// sum over the set partitions of R of xn[blocks] * prod tau[block]
static double _esEv3P(int R, int nb, double pr, const double *tau, const double *xn) {
  if (R == 0) return pr * xn[nb];
  int b = R & -R, rest = R ^ b;
  double s = 0.0;
  for (int sub = rest;; sub = (sub - 1) & rest) {
    int P = b | sub;
    if (tau[P] != 0.0) s += _esEv3P(R ^ P, nb + 1, pr * tau[P], tau, xn);
    if (sub == 0) break;
  }
  return s;
}

// T[m] of state k on one side
static inline double _esEv3T(const _esEv3Tr *tr, const _esEv3Side *sd, const double *sl,
                             int m, int k, const double *tau) {
  int ns = tr->ns;
  double t = 0.0, xn[4];
  for (int B = 0; B < m; B++) {
    if ((B & m) != B) continue;
    int nb = (B & 1) + ((B >> 1) & 1) + ((B >> 2) & 1);
    xn[0] = 0.0;
    xn[1] = sd->E0[_esEv3C(tr, sl, B, k)];
    xn[2] = xn[3] = 0.0;
    if (nb == 0) {
      xn[2] = sd->X2[k];
      xn[3] = sd->X3[k];
    } else if (nb == 1) {
      xn[2] = sd->Xa[(int) sl[B == 1 ? 0 : (B == 2 ? 1 : 2)] * ns + k];
    }
    t += _esEv3P(m ^ B, 0, 1.0, tau, xn);
  }
  return t;
}

// The ev3 jump of every slot into yp.  y0: pre-event hierarchy, ir0 its
// infusion rates (NULL: IR); y1: post (orders 1, 2 and the state jumped).
// kind: the fixed-time map on compartment c; tauS (8 per slot) event-time and
// gS (8 per slot) amt*F derivatives (mask 0: alpha for multiply).
// 1 when the event time moves (and both sides evaluate); *sbp then holds the
// side buffers the caller frees
static int _esEv3JumpSides(const _esEv3Tr *tr, _esEv3Side *sd, double **sbp, int id,
                           double xout, double *y0, const double *ir0, double *y1,
                           double *IR, int neq, const double *tauS, int c,
                           int onPre, int onPost, rx_solving_options_ind *ind) {
  int ns = tr->ns, np = tr->np, n3 = tr->n3, mv = 0;
  *sbp = NULL;
  if (tr->flag & 2) {
    for (int i = 0; i < 8 * n3 && !mv; i++) mv = (i % 8) != 0 && tauS[i] != 0.0;
  }
  if (!mv) return 0;
  size_t n1 = (size_t)neq + 2 * (size_t)ns + (size_t)np * ns;
  double *sb = (double*) rxMemCalloc(fixed, 2 * n1 + 5 * (size_t)neq, sizeof(double));
  if (sb == NULL) return 0;
  *sbp = sb;
  for (int j = 0; j < 2; j++) {
    sd[j].E0 = sb + j * n1; sd[j].X2 = sd[j].E0 + neq;
    sd[j].X3 = sd[j].X2 + ns; sd[j].Xa = sd[j].X3 + ns;
  }
  sd[1].sg = 1.0;
  double *w = sb + 2 * n1, *e = w + neq;
  // onPre / onPost (0 or 1; -1: as is): the event's compartment was off before /
  // is off after it, so its row of the right-hand side is zero on that side
  int onSave = ind->on[c];
  if (onPre >= 0) ind->on[c] = onPre;
  int ok = _esEv3SideEval(tr, sd, id, xout, y0, IR, ir0, neq, 1, w, e, ind);
  ind->on[c] = onPost >= 0 ? onPost : onSave;
  ok = ok && _esEv3SideEval(tr, sd + 1, id, xout, y1, IR, NULL, neq, 1, w, e, ind);
  ind->on[c] = onSave;
  return ok;
}

// the fixed-time map kind applied to z, compartment k of slot sl
static inline double _esEv3JumpKind(const _esEv3Tr *tr, const _esEv3Side *sd,
                                    const double *sl, int k, int kind, int mv,
                                    double z, const double *y0, const double *tau,
                                    const double *g) {
  if (kind == _ES_EV3_ADD) return z + g[7];
  if (kind == _ES_EV3_REPL) return g[7];
  if (kind != _ES_EV3_MULT) return z;
  double u[8];
  u[7] = z;
  for (int m = 0; m < 7; m++) {
    u[m] = y0[_esEv3C(tr, sl, m, k)] + ((mv && m) ? _esEv3T(tr, sd, sl, m, k, tau) : 0.0);
  }
  z = 0.0;
  for (int q = 0; q < 8; q++) z += g[q] * u[7 ^ q];
  return z;
}

static void _esEv3Jump(const _esEv3Tr *tr, int id, double xout, double *yp, double *y0,
                       const double *ir0, double *y1, double *IR, int neq, int c,
                       int kind, const double *tauS, const double *gS,
                       int onPre, int onPost, rx_solving_options_ind *ind) {
  int ns = tr->ns, n3 = tr->n3;
  _esEv3Side sd[2];
  double *sb = NULL;
  int mv = _esEv3JumpSides(tr, sd, &sb, id, xout, y0, ir0, y1, IR, neq, tauS, c, onPre, onPost, ind);
  for (int s = 0; s < n3; s++) {
    const double *sl = _esEv3Sl(tr, s), *tau = tauS + 8 * s, *g = gS + 8 * s;
    for (int k = 0; k < ns; k++) {
      if (k != c && !mv) continue;
      int c7 = _esEv3C(tr, sl, 7, k);
      double z = y0[c7] + (mv ? _esEv3T(tr, sd, sl, 7, k, tau) : 0.0);
      if (k == c) z = _esEv3JumpKind(tr, sd, sl, k, kind, mv, z, y0, tau, g);
      yp[c7] = z - (mv ? _esEv3T(tr, sd + 1, sl, 7, k, tau) : 0.0);
    }
  }
  if (sb != NULL) free(sb);
}

// a copy of yp plus the deferred first-order jumps (the true state)
static inline double *_esEv3Copy(rx_solving_options_ind *ind, double *yp, int neq) {
  double *y = (double*) rxMemMalloc(fixed, (size_t)neq * sizeof(double));
  if (y == NULL) return NULL;
  memcpy(y, yp, (size_t)neq * sizeof(double));
  if (ind->esHasPending && ind->esPendingJump != NULL) {
    int n = _rxEsNState * (1 + _rxEsNParam);
    for (int i = _rxEsNState; i < n && i < neq; i++) y[i] += ind->esPendingJump[i];
  }
  return y;
}

// reads the third-order f() rows of tr at the state yF
static inline void _esEv3FRows(_esEv3Tr *tr, int id, double xout, double *yF) {
  double *bF = (double*) rxMemCalloc(fixed, _esEv3Size(tr->ns, tr->np, tr->n3), sizeof(double));
  if (bF == NULL) return;
  d3FEs(id, xout, yF, bF);
  memcpy(tr->buf, bF, (size_t)tr->ns * tr->n3 * sizeof(double));
  free(bF);
}

// the lag (tauS) and amount (gS) terms of every slot for a dose of rawAmt into c,
// alag() read at y0 and f() at yF; b: zeros, n1 and n2 the sizes of the first- and
// second-order tables
static inline void _esEv3BolusTerms(const _esEv3Tr *tr, int id, double xout, double *y0, double *yF,
                                    int c, double rawAmt, double g0, double *b, size_t n1, size_t n2,
                                    double *tauS, double *gS) {
  double *L1 = b, *F1 = L1 + n1, *L2 = F1 + n1, *F2 = L2 + n2;
  if (dLagEs != NULL) rxEsLag(dLagEs, id, xout, y0, L1);
  if (d2LagEs != NULL) rxEsLag(d2LagEs, id, xout, y0, L2);
  if (dFEs != NULL) dFEs(id, xout, yF, F1);
  if (d2FEs != NULL) d2FEs(id, xout, yF, F2);
  for (int s = 0; s < tr->n3; s++) {
    const double *sl = _esEv3Sl(tr, s);
    double *tau = tauS + 8 * s, *g = gS + 8 * s;
    _esEv3Q(tr, sl, s, c, L1, L2, tr->bufL, 1, tau);
    tau[0] = 0.0;
    _esEv3Q(tr, sl, s, c, F1, F2, tr->buf, 0, g);
    for (int m = 1; m < 8; m++) g[m] *= rawAmt;
    g[0] = g0;
  }
}

// ev3 at a bolus / replace / multiply into c: y0 the pre-event copy
// (_esEv3Copy before any jump), the post state x_c = xcPost, g0 = alpha for
// multiply.  yp's orders 1 and 2 are already jumped.
static inline void _esEv3Bolus(int id, double xout, double *yp, double *y0, double *yF, double *IR,
                               int neq, int c, int kind, double rawAmt, double g0,
                               double xcPost, int onPre, int onPost,
                               rx_solving_options_ind *ind) {
  _esEv3Tr tr;
  if (y0 == NULL) return;
  if (!_esEv3Load(&tr, id, xout, y0, neq)) {
    _esEv3Fixed(id, xout, yp, y0, neq, c, kind, rawAmt, g0);
    return;
  }
  if (yF == NULL) yF = y0;
  if (yF != y0) _esEv3FRows(&tr, id, xout, yF);
  size_t n1 = (size_t)tr.ns * tr.np, n2 = n1 * tr.np2, n3 = (size_t)tr.n3;
  double *b = (double*) rxMemCalloc(fixed, 2 * n1 + 2 * n2 + 16 * n3, sizeof(double));
  double *y1 = _esEv3Copy(ind, yp, neq);
  if (b != NULL && y1 != NULL) {
    double *tauS = b + 2 * n1 + 2 * n2, *gS = tauS + 8 * n3;
    _esEv3BolusTerms(&tr, id, xout, y0, yF, c, rawAmt, g0, b, n1, n2, tauS, gS);
    y1[c] = xcPost;
    _esEv3Jump(&tr, id, xout, yp, y0, NULL, y1, IR, neq, c, kind, tauS, gS, onPre, onPost, ind);
  }
  if (b != NULL) free(b);
  if (y1 != NULL) free(y1);
  _esEv3Free(&tr);
}

// Second-order event sensitivities at an infusion window switch.
//
// A window into compartment c has rate R over [t1, t2), t1 = t0 + alag.  With
// raw amount A, the rxode2 semantics are
//   data rate r (_ES_WIN_DRATE):     R = r,       t2 - t1 = F*A/r
//   data duration d (_ES_WIN_DDUR):  R = F*A/d,   t2 - t1 = d
//   modeled rate() (_ES_WIN_MRATE):  R = Q,       t2 - t1 = F*A/Q
//   modeled dur() (_ES_WIN_MDUR):    R = F*A/Q,   t2 - t1 = Q
// The state is continuous at a switch tau (tau = t1 at the start, t2 at the
// stop) and its forcing changes by dR = +R (start) or -R (stop).  The caller
// applies the first-order part, S^p_c += -dR*tau_p and the forcing dR_p on
// S^p_c.  Differentiating that jump once more (moving-jump rule on the
// augmented state (x, S^p)) gives, for every state k,
//   S^{pq}_k += -(g+_k - g-_k)*tau_q - [k == c]*(dR_q*tau_p + dR*tau_pq)
// with g = dS^p/dt just before and just after the switch (all of this event's
// first-order changes applied); g+ - g- = J e_c (-dR tau_p) + dR_p e_c.  The
// second-order forcing dR_pq is added to S^{pq}_c over the window.
//
// `pre` is the `_esInfusionDydtPre()` snapshot taken before the event changed
// anything.  `a` is A/r (data rate; 0 when the stop does not move with f()),
// A/d (data duration) or A (modeled); `af` = F*A for the modeled kinds.  `tF`
// is the time f() was read for this window (the data kinds read it once, at
// the start).  The q derivatives of first order come from the p tables through the calcSens2
// -> calcSens index map.
// Whether the data-duration infusion record being handled reads f() at its dose
// record (doseAtRecord, an ordinary dose: getInfusionDurAmt())
static inline int _esInfDurAtRec(rx_solving_options_ind *ind) {
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  return ind->idx >= 0 && ind->infDurOnKey <= 0 && rx->doseAtRecord;
}

// The time f() of a data-duration infusion's window is read at, its start: the
// dose record's data time with doseAtRecord, else the lagged start (xout, or in
// a lagged steady state xout + ind->ssFOff, read under ssFAtLag)
static inline double _esInfDurStartF(rx_solving_options_ind *ind, double xout) {
  return _esInfDurAtRec(ind) ? _esRecTime(ind, xout) : xout + ind->ssFOff;
}

// Where the start of the data-duration infusion the current stop record ends read
// f(): its lagged start (xout minus its raw duration), or with doseAtRecord its dose
// record's data time; xout when unpaired.
static inline double _esInfDurStart(rx_solving_options_ind *ind, double xout) {
  ind->esFIdx = 0;
  if (!_esOn() || _rxEsNParam2 <= 0 || ind->idx < 0) return xout;
  int atRec = _esInfDurAtRec(ind);
  int rec = ind->ix[ind->idx], st = -1, en = -1;
  double amt = getDose(ind, rec);
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  rx_solving_options *op = (ind->op ? ind->op : &op_global);
  handleInfusionGetStartOfInfusionIndex(&st, &en, &amt, &rec, rx, op, ind);
  if (st < 0 || st >= ind->ndoses || en < 0 || en >= ind->ndoses) return xout;
  // the start's sorted index, for the f() the window reads there (_esFStartIn())
  for (int j = 0; j < ind->n_all_times; ++j) {
    if (ind->ix[j] == ind->idose[st]) {
      ind->esFIdx = j + 1;
      break;
    }
  }
  if (atRec) return getAllTimes(ind, ind->idose[st]);
  // the start and the stop may have read alag() with other covariates
  if (!ind->doSS && ind->timeThread != NULL) return ind->timeThread[ind->idose[st]];
  return xout - (getAllTimes(ind, ind->idose[en]) - getAllTimes(ind, ind->idose[st])) + ind->ssFOff;
}

#define _ES_WIN_DRATE 1
#define _ES_WIN_DDUR 2
#define _ES_WIN_MRATE 3
#define _ES_WIN_MDUR 4
// the stop of a modeled rate() held to steady state (AMT = 0): only alag() moves it
#define _ES_WIN_SSRATE 5
// Forcing d(rate)/dp one pushed steady-state window (rate R) adds at its start and
// removes at its stop (sgn = +1/-1) in the sensitivity compartments of `cmt`: a
// fixed duration (R/F)*dF/dp, a modeled dur() Q (amt*dF/dp - R*dQ/dp)/Q, a
// modeled rate() dQ/dp.  Only the armed kind (handleSS) acts.  `yp` is the state the
// armed dose's start read (_esSSY()).
// The armed dose's dF/dp row (read by handleSS where f() was read) into FB's cmt row
static inline void _esSSLoadFB(int cmt, double *FB) {
  if (_esSSdF == NULL) return;
  for (int p = 0; p < _rxEsNParam; p++) FB[cmt * _rxEsNParam + p] = _esSSdF[p];
}
// The reads of the armed steady-state dose's rate() and dur() at the records it
// pushed: with its record, as its cycle read them
struct esSSArmedRead : rxReadAt {
  explicit esSSArmedRead(rx_solving_options_ind *i) : rxReadAt(i) {
    // rate(), dur() and their derivatives read by record (ind->idx), not by time
    if (ssDose(_esSSRec)) ind->idx = ind->recCovPos - 1;
  }
};

// _esSSForce() of a modeled dur() or rate() window, with B and FB ns*np scratch
static inline void _esSSForceModeled(int id, int cmt, double R, double xout, double *yp,
                                     double *IR, double sgn, double *B, double *FB) {
  int ns = _rxEsNState, np = _rxEsNParam;
  // f(), rate() and dur() as handleSS read them for the dose: at its data time
  _esSSLoadFB(cmt, FB);
  xout = _esSSFT0;
  if (_esSSDurOffCmt == cmt && dDurEs != NULL && durEsFn != NULL) {
    double Q = durEsFn(id, cmt, _esSSAmt, xout, yp);
    if (Q == 0.0) return;
    dDurEs(id, xout, yp, B);
    for (int p = 0; p < np; p++) IR[ns + p * ns + cmt] += sgn * (_esSSAmt * FB[cmt * np + p] - R * B[cmt * np + p]) / Q;
  } else if (_esSSRateOffCmt == cmt && dRateEs != NULL) {
    dRateEs(id, xout, yp, B);
    for (int p = 0; p < np; p++) IR[ns + p * ns + cmt] += sgn * B[cmt * np + p];
  }
}

// doseAtRecord = TRUE: a lagged data-duration infusion (steady state, or an ordinary
// dose: ind->idx >= 0) reads f() at its dose record, not at the lagged start
// (ind->ssFOff stays 0), but dF/dp of a modeled f() that reads t takes t as the
// lagged time: drop its F'(t)*d(lag)/dp part from the cmt row dFrow (np values), F' a
// central difference of f() at the record time t.  `ordinary`: an ordinary dose.
static inline void esSSRecordDF(rx_solving_options_ind *ind, int id, int cmt, double t,
                                double *yp, double *dFrow, int ordinary) {
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  if ((ind->infDurOnKey <= 0 && !ordinary) || !rx->doseAtRecord || dLagEs == NULL || _rxEsActive != 1) return;
  // the generated dF row already leaves the lag out where rxEsFArrive is 0 (.rxEventSensCExpr()),
  // also while a steady-state cycle reads f() at its fixed ssTime
  if ((ind->whI == 2 && ind->idx >= 0) || (!ISNA(ind->ssTime) && !ind->ssFLag)) return;
  int ns = _rxEsNState, np = _rxEsNParam;
  double *lb = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  if (lb == NULL) return;
  double eps = 6e-6 * (fabs(t) > 1.0 ? fabs(t) : 1.0);
  double dFt = (getAmt(ind, id, cmt, 1.0, t + eps, yp) -
                getAmt(ind, id, cmt, 1.0, t - eps, yp)) / (2.0 * eps);
  int cycles = _rxEsSSLag;
  _rxEsSSLag = 0;  // (a time slope of f(), not the time of a dose)
  rxEsLag(dLagEs, id, t, yp, lb);
  _rxEsSSLag = cycles;
  for (int p = 0; p < np; p++) dFrow[p] -= dFt * lb[cmt * np + p];
  free(lb);
}

// dF/dp (ns*np values, dF) of the start of an infusion with a duration from the data.  With
// doseAtRecord f() is read at the dose's own record, its time and covariates; the lag adds
// no f'(t) d(lag)/dp part to its time (esSSRecordDF), nor at second and third order
// (_esInfDurStartF()).
static inline void esInfDurStartDF(rx_solving_options_ind *ind, int id, int cmt, double xout,
                                   double *yp, double *dFb, int np) {
  int atRec = _esInfDurAtRec(ind);
  rxReadAt at(ind);
  if (atRec) at.given(ind->idx);
  double tF = _esInfDurStartF(ind, xout);
  {
    ssFAtLag atLag(ind);
    dFEs(id, tF, yp, dFb);
  }
  esSSRecordDF(ind, id, cmt, tF, yp, dFb + cmt * np, atRec);
}

static inline void _esSSForce(rx_solving_options_ind *ind, int id, int cmt, double R,
                              double xout, double *yp, double *IR, double sgn) {
  int ns = _rxEsNState, np = _rxEsNParam;
  if (_esSSDDurOffCmt == cmt) {
    // (amt/dur)*dF/dp, dF/dp where handleSS read F for the rate, so each stop
    // removes exactly what its start added; not R/F, which f() = 0 loses (rxode2#2355)
    if (_esSSdF != NULL) {
      for (int p = 0; p < np; p++) IR[ns + p * ns + cmt] += sgn * _esSSAmt * _esSSdF[p];
    }
    return;
  }
  double *B = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  double *FB = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  if (B != NULL && FB != NULL) {
    esSSArmedRead armed(ind);
    _esSSForceModeled(id, cmt, R, xout, yp, IR, sgn, B, FB);
  }
  free(B); free(FB);
}

// The forcing d(rate)/dp, at every order, of a modeled rate() held constant while
// solveSSinf integrates to steady state (AMT = 0, RATE = -1, SS = 1), rate() read
// at tR and state yp: added before that solve (sgn = 1) and removed after it
// (sgn = -1).  Both read the state the solve read the rate at, not the current one:
// a rate() of a state would leave the difference on
static inline void _esSSInfRate1(int id, int cmt, double tR, double *yp, double *IR, double sgn) {
  int ns = _rxEsNState, np = _rxEsNParam;
  double *b = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  if (b == NULL) return;
  dRateEs(id, tR, yp, b);
  for (int p = 0; p < np; p++) IR[ns + p * ns + cmt] += sgn * b[cmt * np + p];
  free(b);
}
static inline void _esSSInfRate2(int id, int cmt, double tR, double *yp, double *IR, int neq, double sgn) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  if (d2RateEs == NULL || np2 <= 0 || _esNeed2(ns, np, np2) > neq) return;
  double *b = (double*) rxMemCalloc(fixed, (size_t)ns * np * np2, sizeof(double));
  if (b == NULL) return;
  d2RateEs(id, tR, yp, b);
  for (int i = 0; i < np * np2; i++) {
    int c2 = _esIdx2(ns, np, np2, i / np2, i % np2, cmt);
    if (c2 >= 0) IR[c2] += sgn * b[(size_t)cmt * np * np2 + i];
  }
  free(b);
}
static inline void _esSSInfRate3(int id, int cmt, double tR, double *yp, double *IR, int neq, double sgn) {
  _esEv3Tr tr;
  if (!_esEv3Load(&tr, id, tR, yp, neq)) return;
  for (int s = 0; s < tr.n3; s++) {
    const double *sl = _esEv3Sl(&tr, s);
    double Q[8];
    _esEv3Q(&tr, sl, s, cmt, NULL, NULL, tr.buf, 2, Q);
    IR[_esEv3C(&tr, sl, 7, cmt)] += sgn * Q[7];
  }
  _esEv3Free(&tr);
}
static inline int _esSSInfOn(int cmt, int neq) {
  return _esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq);
}
static inline void _esSSInfRate(int id, int cmt, double tR, double *yp, double *IR, int neq, double sgn) {
  if (!_esSSInfOn(cmt, neq) || dRateEs == NULL) return;
  _esSSInfRate1(id, cmt, tR, yp, IR, sgn);
  _esSSInfRate2(id, cmt, tR, yp, IR, neq, sgn);
  _esSSInfRate3(id, cmt, tR, yp, IR, neq, sgn);
}

// A steady-state infusion re-expressed as pushed fixed-rate stops arms one
// marker (cmt) for _esSSOffN stops; disarm after the last.
static inline void _esSSOffDone(int *marker) {
  if (--_esSSOffN <= 0) *marker = -1;
}

// first and second derivatives of the modeled rate() (K = 2) or dur() (K = 3)
static inline void _esEv3WinQTables(int K, int id, double xout, double *y0,
                                    double *Q1, double *Q2) {
  if (K == 2) {
    if (dRateEs != NULL) dRateEs(id, xout, y0, Q1);
    if (d2RateEs != NULL) d2RateEs(id, xout, y0, Q2);
  } else if (K == 3) {
    if (dDurEs != NULL) dDurEs(id, xout, y0, Q1);
    if (d2DurEs != NULL) d2DurEs(id, xout, y0, Q2);
  }
}

// h = F/Q (modeled kinds), from F = h*Q; sets Qv[0] and F[0]
static inline void _esEv3WinH(double Q, double a, double af, double *F, double *Qv,
                              double *h) {
  Qv[0] = Q;
  F[0] = (a != 0.0) ? af / a : 0.0;
  for (int m = 0; m < 8; m++) {
    double acc = F[m];
    for (int q = 0; q < m; q++) if ((q & m) == q) acc -= h[q] * Qv[m ^ q];
    h[m] = (Q != 0.0) ? acc / Q : 0.0;
  }
}

// mask m of the window's forcing r and (at the stop) event time tau
static inline void _esEv3WinKind(int kind, int stop, int m, double a, const double *F,
                                 const double *Qv, const double *h, double *tau,
                                 double *r) {
  switch (kind) {
  case _ES_WIN_DRATE:
    if (stop) tau[m] += a * F[m];
    break;
  case _ES_WIN_DDUR:
    r[m] = a * F[m];
    break;
  case _ES_WIN_MRATE:
    r[m] = Qv[m];
    if (stop) tau[m] += a * h[m];
    break;
  case _ES_WIN_SSRATE:
    r[m] = Qv[m];
    break;
  case _ES_WIN_MDUR:
    r[m] = a * h[m];
    if (stop) tau[m] += Qv[m];
    break;
  }
}

// the kind K of a window's rate()/dur() table (2 rate, 3 dur; -1 for a fixed rate or duration)
static inline int _esWinKindK(int kind) {
  if (kind == _ES_WIN_SSRATE) return 2;
  return (kind == _ES_WIN_MRATE) ? 2 : ((kind == _ES_WIN_MDUR) ? 3 : -1);
}
// the time a window's alag() and rate()/dur() read t at: the start record's for a
// modeled rate()/dur() (K >= 0), as f() reads it
static inline double _esWinTQ(int K, double tF, double xout) {
  return (K >= 0) ? tF : xout;
}

// the first and second derivative tables of alag(), f() (read at tF) and (K)
// rate()/dur()
// While f() of a data-rate or data-duration infusion is read at its stop (which sets
// ind->esFIdx): at the start's record and with the dose history that start left, as
// the solve read it.  _esFStartOut() puts back what _esFStartIn() returns.  (Not a scope
// object: its members would be shared between the compiled files, the kept histories
// are not.)  wh0 and whI are the start's too, as the window may be pushed as a fixed rate.
typedef struct { int idx, hist, wh0, whI; } _esFStart;
static inline _esFStart _esFStartIn(rx_solving_options_ind *ind) {
  _esFStart o = {ind->idx, 0, ind->wh0, ind->whI};
  if (ind->esFIdx > 0) {
    int wh, cmt, wh100;
    o.hist = _esOnHistIn(ind, ind->esFIdx - 1);
    ind->idx = ind->esFIdx - 1;
    getWh(getEvid(ind, ind->ix[ind->idx]), &wh, &cmt, &wh100, &(ind->whI), &(ind->wh0));
  }
  return o;
}
static inline void _esFStartOut(rx_solving_options_ind *ind, _esFStart o) {
  ind->idx = o.idx;
  ind->wh0 = o.wh0;
  ind->whI = o.whI;
  _esOnHistOut(ind, o.hist);
}

// While a window's f() tables are read: f() at a lagged steady-state start
// (ssFAtLag), and a fixed-duration window closed or opened by a record pushed as a
// fixed rate (a steady-state infusion's) reads f() as its data-duration start did,
// through the lag (rxEsFArrive), unless doseAtRecord read it at the record
static inline int _esWinFWhI(rx_solving_options_ind *ind, int kind) {
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  return (kind == _ES_WIN_DDUR && !rx->doseAtRecord) ? EVIDF_INF_DUR : ind->whI;
}
struct esWinFRead {
  rx_solving_options_ind *ind;
  int whI;
  ssFAtLag atLag;
  esWinFRead(rx_solving_options_ind *i, int kind) : ind(i), whI(i->whI), atLag(i) {
    ind->whI = _esWinFWhI(ind, kind);
  }
  ~esWinFRead() { ind->whI = whI; }
};

// (at sorted position onPos, the start of a modeled infusion being stopped, unless _ES_NO_POS)
static inline void _esEv3WinTables(int kind, int K, int id, double xout, double tF, double *y0,
                                   double *L1, double *F1, double *Q1, double *L2,
                                   double *F2, double *Q2, int onPos) {
  rx_solving_options_ind *ind = &(rx_global.subjects[id]);
  double tQ = _esWinTQ(K, tF, xout);
  ES_AT_POS(ind, onPos,
            if (dLagEs != NULL) rxEsLag(dLagEs, id, tQ, y0, L1);
            if (d2LagEs != NULL) rxEsLag(d2LagEs, id, tQ, y0, L2);
            _esFStart fStart = _esFStartIn(ind);
            {
              esWinFRead fRead(ind, kind);
              if (dFEs != NULL) dFEs(id, tF, y0, F1);
              if (d2FEs != NULL) d2FEs(id, tF, y0, F2);
            }
            _esFStartOut(ind, fStart);
            _esEv3WinQTables(K, id, tQ, y0, Q1, Q2));
}

// one ev3 slot s of a window switch: its event time tau, zero jump g and the
// forcing added to IR
static inline void _esEv3WinSlot(const _esEv3Tr *tr, int s, int cmt, int kind, int stop,
                                 int K, double a, double af, double Q,
                                 const double *L1, const double *L2, const double *F1,
                                 const double *F2, const double *Q1, const double *Q2,
                                 double *tau, double *g, double *IR,
                                 double *re, double xout) {
  const double *sl = _esEv3Sl(tr, s);
  double F[8], Qv[8], h[8], r[8];
  _esEv3Q(tr, sl, s, cmt, L1, L2, tr->bufL, 1, tau);
  tau[0] = 0.0;
  _esEv3Q(tr, sl, s, cmt, F1, F2, tr->buf, 0, F);
  for (int m = 0; m < 8; m++) Qv[m] = h[m] = r[m] = g[m] = 0.0;
  if (K >= 0) {
    _esEv3Q(tr, sl, s, cmt, Q1, Q2, tr->buf, K, Qv);
    _esEv3WinH(Q, a, af, F, Qv, h);
  }
  for (int m = 1; m < 8; m++) _esEv3WinKind(kind, stop, m, a, F, Qv, h, tau, r);
  if (re != NULL) {   // the stop of a re-read infusion (_esReread())
    int slot = tr->np * (1 + tr->np2) + s;
    _esRrEnd(re, slot, K == 2, xout, tau);
    tau[0] = 0.0;
    for (int m = 1; m < 8; m++) r[m] = _esRrJet(re, slot, _ES_RR_R)[m];
  }
  IR[_esEv3C(tr, sl, 7, cmt)] += (stop ? -1.0 : 1.0) * r[7];
}

// ev3 at a window switch (see _esWindow2 for kind / a / af / R): the state is
// continuous (z = u); tau = t0 + alag (+ the duration at the stop), the
// forcing R; its third derivatives are added to the slots' forcing.  `pre`
// holds the pre-event RHS, hierarchy and infusion rates (_esInfusionDydtPre).
static inline void _esEv3Win(int id, double xout, double *yp, double *IR, int cmt,
                             int neq, int kind, int stop, double R, double a,
                             double af, double Q, const double *pre, double tF,
                             rx_solving_options_ind *ind, int onPos, double *yR) {
  _esEv3Tr tr;
  double *y0 = (double*) pre + neq;
  if (!_esEv3Load(&tr, id, xout, y0, neq)) return;
  int ns = tr.ns, np = tr.np, np2 = tr.np2, n3 = tr.n3;
  int K = _esWinKindK(kind);
  // the dosing tables read the state at the start (#2641, #2779)
  double *yT = _esWinY(ind, K, stop, onPos, y0, neq, yR);
  if (tF != xout || _esWinFWhI(ind, kind) != ind->whI || yT != y0) {
    // f() is read when the infusion started (as _esWindow2 reads it), and so are
    // a modeled rate()/dur() and its alag(), with the state the start read them at
    double *bF = (double*) rxMemCalloc(fixed, _esEv3Size(ns, np, n3), sizeof(double));
    if (bF == NULL) {
      _esEv3Free(&tr);
      return;
    }
    _esFStart fStart = _esFStartIn(ind);
    {
      esWinFRead fRead(ind, kind);
      ES_AT_POS(ind, onPos, d3FEs(id, tF, yT, bF));
    }
    _esFStartOut(ind, fStart);
    memcpy(tr.buf, bF, (size_t)(K >= 0 ? 2 : 1) * ns * n3 * sizeof(double));
    if (K >= 0) {
      // the rate() and dur() rows, as _esEv3Load() reads them
      size_t o = 2 * (size_t)ns * n3;
      ES_AT_POS(ind, onPos, rxEsRec((t_dLag) d3FEs, id, tF, yT, bF));
      memcpy(tr.buf + o, bF + o, o * sizeof(double));
    }
    if (K >= 0 && tr.bufL != NULL) ES_AT_POS(ind, onPos, rxEsLag((t_dLag) d3FEs, id, tF, yT, tr.bufL));
    free(bF);
  }
  size_t n1 = (size_t)ns * np, n2 = n1 * np2;
  double *b = (double*) rxMemCalloc(fixed, 3 * n1 + 3 * n2 + 16 * (size_t)n3, sizeof(double));
  double *y1 = _esEv3Copy(ind, yp, neq);
  if (b != NULL && y1 != NULL) {
    double *L1 = b, *F1 = L1 + n1, *Q1 = F1 + n1, *L2 = Q1 + n1, *F2 = L2 + n2, *Q2 = F2 + n2;
    double *tauS = Q2 + n2, *gS = tauS + 8 * (size_t)n3;
    _esEv3WinTables(kind, K, id, xout, tF, yT, L1, F1, Q1, L2, F2, Q2, onPos);
    double *re = _esRrStopOf(ind, stop, K);
    for (int s = 0; s < n3; s++) {
      _esEv3WinSlot(&tr, s, cmt, kind, stop, K, a, af, Q, L1, L2, F1, F2, Q1, Q2,
                    tauS + 8 * s, gS + 8 * s, IR, re, xout);
    }
    _esCycleHist cycle(ind);
    _esEv3Jump(&tr, id, _esRhsT(xout), yp, y0, pre + 2 * neq, y1, IR, neq, cmt, _ES_EV3_NONE,
               tauS, gS, -1, -1, ind);
  }
  if (b != NULL) free(b);
  if (y1 != NULL) free(y1);
  _esEv3Free(&tr);
  (void) R;
}

// first order of a window switch: event time t (from L1) and unsigned rate r
static inline void _esWin2First(int kind, int stop, double a, double af, double Q,
                                double F1, double L1, double Q1, double *t, double *r) {
  *t = L1;
  *r = 0.0;
  switch (kind) {
  case _ES_WIN_DRATE:
    if (stop) *t += a * F1;
    break;
  case _ES_WIN_DDUR:
    *r = a * F1;
    break;
  case _ES_WIN_MRATE:
    *r = Q1;
    if (stop) *t += a * F1 / Q - af * Q1 / (Q * Q);
    break;
  case _ES_WIN_SSRATE:
    *r = Q1;
    break;
  case _ES_WIN_MDUR:
    *r = a * F1 / Q - af * Q1 / (Q * Q);
    if (stop) *t += Q1;
    break;
  }
}

// second order of a window switch: event time tpq (from L2) and rate rpq
static inline void _esWin2Second(int kind, int stop, double a, double af, double Q,
                                 double F2, double L2, double Q2, double Fa, double Fb,
                                 double Qa, double Qb, double *tpq, double *rpq) {
  // d2(k F/Q)/dp dq with k = A (only used by the modeled kinds)
  double g2 = 0.0;
  if (kind == _ES_WIN_MRATE || kind == _ES_WIN_MDUR) {
    g2 = a * F2 / Q - a * (Fa * Qb + Fb * Qa) / (Q * Q) - af * Q2 / (Q * Q) +
      2.0 * af * Qa * Qb / (Q * Q * Q);
  }
  *tpq = L2;
  *rpq = 0.0;
  switch (kind) {
  case _ES_WIN_DRATE:
    if (stop) *tpq += a * F2;
    break;
  case _ES_WIN_DDUR:
    *rpq = a * F2;
    break;
  case _ES_WIN_MRATE:
    *rpq = Q2;
    if (stop) *tpq += g2;
    break;
  case _ES_WIN_SSRATE:
    *rpq = Q2;
    break;
  case _ES_WIN_MDUR:
    *rpq = g2;
    if (stop) *tpq += Q2;
    break;
  }
}

// -(g+_k - g-_k)*tq for every state k, added to S^{pq}_k
static inline void _esWin2Leibniz(double *yp, int np, int np2, int q, int ns, int p, int cmt,
                                  double tq, double drp, const double *jac,
                                  const double *post, const double *pre) {
  if (tq == 0.0) return;
  for (int k = 0; k < ns; k++) {
    double gd;
    if (_rxEsUseCalcJac) {
      gd = (k == cmt) ? drp : 0.0;
      for (int l = 0; l < ns; l++) {
        gd += jac[k * ns + l] * (yp[ns + p * ns + l] - pre[p * ns + l]);
      }
    } else {
      gd = post[ns + p * ns + k] - pre[ns + p * ns + k];
    }
    _esAdd2(yp, ns, np, np2, p, q, k, -gd * tq);
  }
}

// the window's f() (read at tF), alag() and rate()/dur() tables, plus the
// post-event Jacobian (calc_jac) or RHS (dydtEs)
static inline void _esWin2Tables(int id, double xout, double *yp, int neq, int kind,
                                 double tF, double *Fp, double *Lp, double *Qp,
                                 double *Fpq, double *Lpq, double *Qpq, double *post,
                                 double *jac, int stop, int onPos, double *yR) {
  rx_solving_options_ind *ind = &(rx_global.subjects[id]);
  int K = _esWinKindK(kind);
  double tQ = _esWinTQ(K, tF, xout);
  // the tables at onPos (see _esEv3WinTables()); the right-hand side below at the event
  // with the state at the start (#2641, #2779)
  double *yT = _esWinY(ind, K, stop, onPos, yp, neq, yR);
  ES_AT_POS(ind, onPos,
            _esFStart fStart = _esFStartIn(ind);
            {
              esWinFRead fRead(ind, kind);
              if (dFEs != NULL) dFEs(id, tF, yT, Fp);
              if (d2FEs != NULL) d2FEs(id, tF, yT, Fpq);
            }
            _esFStartOut(ind, fStart);
            if (dLagEs != NULL) rxEsLag(dLagEs, id, tQ, yT, Lp);
            if (d2LagEs != NULL) rxEsLag(d2LagEs, id, tQ, yT, Lpq);
            _esEv3WinQTables(K, id, tQ, yT, Qp, Qpq));
  int nj[2]; nj[0] = neq; nj[1] = id;
  _esCycleHist cycle(&(rx_global.subjects[id]));
  if (_rxEsUseCalcJac) {
    calcJacEs(nj, _esRhsT(xout), yp, jac, (unsigned int) _rxEsNState);
  } else {
    _esDydt(nj, _esRhsT(xout), yp, post);
  }
}

// whether _esWindow2 applies (second-order sensitivities on, valid cmt, RHS
// available, and a nonzero modeled rate)
static inline int _esWindow2On(int cmt, int neq, int kind, double R, double af,
                               double *pre) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  if (pre == NULL || !_esOn() || np <= 0 || np2 <= 0 || cmt < 0 || cmt >= ns ||
      _esNeed2(ns, np, np2) > neq || dLagJacEs == NULL) return 0;
  if (_rxEsUseCalcJac ? (calcJacEs == NULL) : (dydtEs == NULL)) return 0;
  return !(kind == _ES_WIN_MRATE && (R == 0.0 || af == 0.0));
}

// Does the stored rate (its negative) of a modeled infusion say a window of rate 0,
// which f() = 0 gives a dur() > 0 (-0, updateDur())?  A duration of 0 stores +0.
static inline int _esZeroWin(double tmp) {
  return tmp == 0.0 && copysign(1.0, tmp) < 0.0;
}

// the value of a window's rate() or dur() (0: neither); f() = 0 leaves no rate to
// read the duration from, so it is evaluated (at onPos, see _esEv3WinTables())
static inline double _esWin2Q(rx_solving_options_ind *ind, int id, int cmt, int kind, double R,
                              double a, double af, double tF, double *yp, int onPos) {
  if (kind == _ES_WIN_MRATE) return R;
  if (kind != _ES_WIN_MDUR) return 0.0;
  if (R != 0.0) return af / R;
  double Q = 0.0;
  if (durEsFn != NULL) ES_AT_POS(ind, onPos, Q = durEsFn(id, cmt, a, tF, yp));
  return Q;
}

static inline void _esWin2FirstAll(int kind, int stop, double a, double af, double Q,
                                   double sgn, int cmt, int np, const double *Fp,
                                   const double *Lp, const double *Qp, double *tau,
                                   double *dr) {
  for (int p = 0; p < np; p++) {
    double t, r;
    _esWin2First(kind, stop, a, af, Q, Fp[cmt * np + p], Lp[cmt * np + p],
                 Qp[cmt * np + p], &t, &r);
    tau[p] = t;
    dr[p] = sgn * r;
  }
}

// (yR: the state the dosing tables are read at, when it is not the one _esWinY() finds)
static inline void _esWindow2(int id, double xout, double *yp, double *InfusionRate,
                              int cmt, int neq, int kind, int stop, double R,
                              double a, double af, double *pre, double tF,
                              rx_solving_options_ind *ind, double *yR = NULL) {
  if (!_esWindow2On(cmt, neq, kind, R, af, pre)) return;
  // the stop of a modeled infusion reads its tables at the start record, as at first order
  int onPos = (stop && (kind == _ES_WIN_MRATE || kind == _ES_WIN_MDUR)) ? _esOnIdx(ind) : _ES_NO_POS;
  double Q = _esWin2Q(ind, id, cmt, kind, R, a, af, tF, yp, onPos);
  if (kind == _ES_WIN_MDUR && Q == 0.0) return;
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  size_t n1 = (size_t)ns * np, n2 = (size_t)ns * np * np2;
  double *buf = (double*) calloc(3 * n1 + 3 * n2 + (size_t)np * 2 + (size_t)neq + (size_t)ns * ns,
                                 sizeof(double));
  double *map;
  {
    _esCycleHist cycle(&(rx_global.subjects[id]));
    map = _esRhsQ(id, _esRhsT(xout), yp, ns, np2);
  }
  if (buf == NULL || map == NULL) {
    free(buf); free(map);
    return;
  }
  double *Fp = buf, *Lp = Fp + n1, *Qp = Lp + n1;
  double *Fpq = Qp + n1, *Lpq = Fpq + n2, *Qpq = Lpq + n2;
  double *tau = Qpq + n2, *dr = tau + np, *post = dr + np, *jac = post + neq;
  _esWin2Tables(id, xout, yp, neq, kind, tF, Fp, Lp, Qp, Fpq, Lpq, Qpq, post, jac, stop, onPos, yR);
  double sgn = stop ? -1.0 : 1.0;
  // first order: tau_p and the (unsigned) rate derivative r_p
  _esWin2FirstAll(kind, stop, a, af, Q, sgn, cmt, np, Fp, Lp, Qp, tau, dr);
  // the stop of a re-read infusion (_esReread()) takes its moved end and rate
  double *re = _esRrStopOf(ind, stop, _esWinKindK(kind));
  _esRrStopFirst(re, kind == _ES_WIN_MRATE, xout, np, tau, dr);
  for (int p = 0; p < np; p++) {
    for (int q = 0; q < np2; q++) {
      int qp = _esQToP(map, ns, np, np2, q);
      if (qp < 0) continue;
      size_t i2 = (size_t)cmt * np * np2 + (size_t)p * np2 + q;
      double tpq, rpq;
      _esWin2Second(kind, stop, a, af, Q, Fpq[i2], Lpq[i2], Qpq[i2],
                    Fp[cmt * np + p], Fp[cmt * np + qp], Qp[cmt * np + p],
                    Qp[cmt * np + qp], &tpq, &rpq);
      _esRrStopPair(re, np + p * np2 + q, kind == _ES_WIN_MRATE, xout, &tpq, &rpq);
      // a dropped pair or pruned state (-1) is skipped
      _esWin2Leibniz(yp, np, np2, q, ns, p, cmt, tau[qp], dr[p], jac, post, pre);
      int c2 = _esIdx2(ns, np, np2, p, q, cmt);
      if (c2 < 0) continue;
      yp[c2] += -(dr[qp] * tau[p] + sgn * R * tpq);
      InfusionRate[c2] += sgn * rpq;
    }
  }
  free(buf);
  free(map);
  if (_esEv3On()) _esEv3Win(id, xout, yp, InfusionRate, cmt, neq, kind, stop, R, a, af, Q, pre, tF, ind, onPos, yR);
}

// Captures the state needed for `_esWindow2()`'s Leibniz
// term, BEFORE an infusion-boundary event mutates InfusionRate/yp: for ODE
// models, dS^p_./dt via dydtEs(); for matExp models (dydtEs is a no-op
// stub), the pre-jump 1st-order sensitivity BLOCK itself (same "constant
// Jacobian" trick as the additive-bolus dtau row's own matExp fix).
static inline double *_esInfusionDydtPre(int id, double xout, double *yp, int neq,
                                         double *InfusionRate,
                                         rx_solving_options_ind *ind) {
  // SAFETY GUARD (found by git-bisecting a real C stack overflow crash,
  // 2026-07-01): every call site invokes this UNCONDITIONALLY, before any
  // `_esOn()` check, so it ran even for models with eventSens entirely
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
  // CURRENT model. Gating on `_esOn()` here fixes both: no eventSens
  // means no jump-sensitivity information is needed, so there is nothing
  // for this function's caller to consume regardless.
  if (!_esOn()) return NULL;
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
  // ev3: also the pre-event hierarchy and infusion rates
  int _ev3 = _esEv3On();
  double *_pre = (double*) rxMemCalloc(fixed, (size_t)neq * (_ev3 ? 3 : 1), sizeof(double));
  if (_pre != NULL) {
    int _esNj[2]; _esNj[0] = neq; _esNj[1] = id;
    _esCycleHist cycle(&(rx_global.subjects[id]));
    _esDydt(_esNj, _esRhsT(xout), yp, _pre);
    if (_ev3) {
      // the true state, as the post side's (_esEv3Copy()): with the deferred
      // jumps of another dose arriving at this time
      double *_y = _esEv3Copy(ind, yp, neq);
      memcpy(_pre + neq, _y == NULL ? yp : _y, (size_t)neq * sizeof(double));
      free(_y);
      memcpy(_pre + 2 * neq, InfusionRate, (size_t)neq * sizeof(double));
    }
  }
  return _pre;
}

static inline void _esOnYTotalBack(int id, double xout, double tR, double *y, double *IR, int cmt, int neq,
                                   rx_solving_options_ind *ind);

// The end of that constant infusion (rate R) at its lagged record time tau: the
// state leaves steady state there, so alag() moves it as it moves a stop, S += R *
// d(alag)/dp in cmt, with the second and third order of a window's stop.  Called
// with the sensitivity forcing still on; turns it off.  yR: the state rate() was
// read at.
static inline void _esSSInfStop(rx_solving_options_ind *ind, int id, int cmt, double tR, double tau,
                                double *yp, double *yR, double *IR, int neq, int modeled, double R) {
  int ns = _rxEsNState, np = _rxEsNParam;
  IR[cmt] = R;  // handleSSinf8() has already turned the state's rate off
  // the steady state is that of the record's covariates; with those at tau it would move, and tau with alag()
  if (_esSSInfOn(cmt, neq)) _esOnYTotalBack(id, tau, tR, yp, IR, cmt, neq, ind);
  double *pre = _esInfusionDydtPre(id, tau, yp, neq, IR, ind), *L = NULL;
  IR[cmt] = 0.0;
  if (_esSSInfOn(cmt, neq) && dLagEs != NULL) L = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
  if (L != NULL) rxEsLag(dLagEs, id, tR, yR, L);
  // _esWindow2() removes the second and third order forcing itself
  int kind = modeled ? _ES_WIN_SSRATE : _ES_WIN_DRATE;
  int win2 = L != NULL && _esWindow2On(cmt, neq, kind, R, 0.0, pre);
  if (modeled && _esSSInfOn(cmt, neq) && dRateEs != NULL) {
    _esSSInfRate1(id, cmt, tR, yR, IR, -1.0);
    if (!win2) {
      _esSSInfRate2(id, cmt, tR, yR, IR, neq, -1.0);
      _esSSInfRate3(id, cmt, tR, yR, IR, neq, -1.0);
    }
  }
  if (L != NULL) {
    for (int p = 0; p < np; p++) yp[ns + p * ns + cmt] += R * L[cmt * np + p];
    _esWindow2(id, tau, yp, IR, cmt, neq, kind, 1, R, 0.0, 0.0, pre, tR, ind, yR);
  }
  free(L);
  free(pre);
}

// F*amt of a fixed-duration infusion record, read at its start's record
// (defined in rxode2parseGetTime.h)
static inline double getInfusionDurAmt(rx_solving_options_ind *ind, int id, int cmt,
                                       double amt, double xout, double *yp);
static inline double getAmtAtRecord(rx_solving_options_ind *ind, int raw,
                                    double dose, double *yp);

// F*amt of the modeled rate()/dur() infusion at the current record (`stop`:
// its stop, whose start is the record before) as the solve read it:
// getAmtAtRecord() of the start record with ind->idx at it (updateRate(),
// updateDur()), not f() at the event's own time; a pushed dose reads getAmt()
// at tRec (the dose record's time), at the start's position for a stop
static inline double _esModeledFAmtPushed(rx_solving_options_ind *ind, int id, int cmt,
                                          double amt, int stop, double tRec, double *yp) {
  double ret = 0.0;
  ES_AT_POS(ind, stop ? _esOnIdx(ind) : _ES_NO_POS, ret = getAmt(ind, id, cmt, amt, tRec, yp));
  return ret;
}

static inline double _esModeledFAmt(rx_solving_options_ind *ind, int id, int cmt,
                                    double amt, int stop, double tRec, double *yp) {
  if (ind->idx < 0 || ind->idx >= ind->n_all_times) {
    return _esModeledFAmtPushed(ind, id, cmt, amt, stop, tRec, yp);
  }
  int raw = ind->ix[ind->idx] - (stop ? 1 : 0);
  if (raw < 0) return _esModeledFAmtPushed(ind, id, cmt, amt, stop, tRec, yp);
  int o = ind->idx, pos = _ES_NO_POS;
  for (int j = 0; j < ind->n_all_times; ++j) {
    if (ind->ix[j] == raw) {
      ind->idx = pos = j;
      break;
    }
  }
  // a stop reads f() with the dose history its start left (ES_AT_POS())
  int hist = stop ? _esOnHistIn(ind, pos) : 0;
  double ret = getAmtAtRecord(ind, raw, amt, yp);
  _esOnHistOut(ind, hist);
  ind->idx = o;
  return ret;
}

// Dose-time sensitivities tlast()/tfirst() (tad()/tafd()) read in the
// sensitivity right-hand side as _rxTlS(i): the sensitivity of the
// (lag-shifted) time of the last dose into each state and into any state,
// then of the first dose likewise.  Slot k = cmt0, ns for any state, plus
// ns + 1 for tfirst; i = k*np + p (first order), then
// 2*(ns + 1)*np + k*np*np2 + p*np2 + q (second order, calcSens2 index q), then
// 2*(ns + 1)*np*(1 + np2) + k*n3 + s (third order, calcSens3 slot s).
static inline int _esTlNp2(int ns, int np, int neq) {
  int np2 = _rxEsNParam2;
  return (np2 > 0 && _esNeed2(ns, np, np2) <= neq) ? np2 : 0;
}

static inline int _esTlN3() {
  return _esEv3On() ? _rxEsNParam3 : 0;
}

// Doubles in one copy of the dose-time slots
static inline int _esTlSize(int ns, int np, int np2) {
  return 2 * (ns + 1) * (np * (1 + np2) + _esTlN3());
}

// Zero the slots k0, .., k1 - 1
static inline void _esTlZero(rx_solving_options_ind *ind, int k0, int k1, int ns, int np, int np2) {
  if (ind->esTlS == NULL || ind->esTlSCap < _esTlSize(ns, np, np2)) return;
  const size_t n[3] = {(size_t)np, (size_t)np * np2, (size_t)_esTlN3()};
  double *b = ind->esTlS;
  for (int o = 0; o < 3; o++) {
    memset(b + k0 * n[o], 0, (k1 - k0) * n[o] * sizeof(double));
    b += 2 * (ns + 1) * n[o];
  }
}

// EVID 3 clears tlast (not tfirst): zero its slots.
static inline void _esTlReset(rx_solving_options_ind *ind, int neq) {
  int ns = _rxEsNState, np = _rxEsNParam;
  _esTlZero(ind, 0, ns + 1, ns, np, _esTlNp2(ns, np, neq));
}

// The moved dose time (tau_p = dLag, tau_pq = d2Lag of cmt c) into slot k.
static inline void _esTlSet(double *b, int k, int c, int ns, int np, int np2,
                            const double *dLag, const double *d2Lag, const double *d3Lag) {
  memcpy(b + k * np, dLag + c * np, (size_t)np * sizeof(double));
  int n3 = _esTlN3();
  if (n3 > 0) {
    // d3Lag: the alag() rows of a d3FEs buffer (NULL: not moved)
    double *to = b + 2 * (ns + 1) * np * (1 + np2) + k * n3;
    if (d3Lag == NULL) memset(to, 0, (size_t)n3 * sizeof(double));
    else memcpy(to, d3Lag + (size_t)(ns + c) * n3, (size_t)n3 * sizeof(double));
  }
  if (np2 > 0) {
    memcpy(b + 2 * (ns + 1) * np + k * (np * np2), d2Lag + c * (np * np2),
           (size_t)np * np2 * sizeof(double));
  }
}

// The dose histories a steady state's cycles replace (with the cycle dose's,
// so its infusion stop reads it) and handleSS() gives back: per compartment
// (at most ES_TL_NKEEP) its number and dosenum, then the six times and amounts
// of _esTlHist (#1920)
#define ES_TL_NKEEP 8
extern thread_local int _esTlSsKeptN;
extern thread_local int _esTlSsKeptI[2 * ES_TL_NKEEP];
extern thread_local double _esTlSsKeptD[6 * ES_TL_NKEEP];

// Keep compartment c's history h before the steady state replaced it (the
// first time only); fails the subject past ES_TL_NKEEP compartments
static inline void _esTlSsKeep(rx_solving_options_ind *ind, int c, const _esTlHist *h) {
  for (int j = 0; j < _esTlSsKeptN; j++) {
    if (_esTlSsKeptI[2 * j] == c) return;
  }
  if (_esTlSsKeptN == ES_TL_NKEEP) {
    rxErrSetExt(ind, rxExtErrEsTlSsMany);
    return;
  }
  int j = _esTlSsKeptN++;
  double *d = _esTlSsKeptD + 6 * j;
  _esTlSsKeptI[2 * j] = c;
  _esTlSsKeptI[2 * j + 1] = h->dosenum;
  d[0] = h->tlast; d[1] = h->tlastS; d[2] = h->tfirst; d[3] = h->tfirstS;
  d[4] = h->curDose; d[5] = h->curDoseS;
}

// Give back the j-th kept history
static inline void _esTlSsKeptBack(rx_solving_options_ind *ind, int j) {
  double *d = _esTlSsKeptD + 6 * j;
  _esTlHist h = {d[0], d[1], d[2], d[3], d[4], d[5], _esTlSsKeptI[2 * j + 1]};
  _esTlSwap(ind, _esTlSsKeptI[2 * j], &h);
}

// A dose whose time is not tracked (eg into a compartment past the
// sensitivity states) becomes the last dose into any state: zero the
// any-state slots it now owns (and tfirst()'s, when it was the first).
static inline void _esTlUntracked(rx_solving_options_ind *ind, int neq, int firstAny) {
  int ns = _rxEsNState, np = _rxEsNParam;
  int np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
  if (np <= 0) return;
  _esTlZero(ind, ns, ns + 1, ns, np, np2);
  if (firstAny) _esTlZero(ind, 2 * ns + 1, 2 * ns + 2, ns, np, np2);
}

// A steady-state cycle runs on the clock of its own dose, which does not move: while this lives, the slots of the
// last dose into compartment c and into any compartment are 0.  The other doses keep theirs.
struct _esTlCycle {
  rx_solving_options_ind *ind;
  std::vector<double> was;
  _esTlCycle(rx_solving_options_ind *i, int c, int neq, bool on) : ind(i) {
    int ns = _rxEsNState, np = _rxEsNParam;
    if (!on || ind->esTlS == NULL) return;
    int np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
    rxMemAssign(fixed, was, ind->esTlS, ind->esTlS + ind->esTlSCap);
    if (c >= 0 && c < ns) _esTlZero(ind, c, c + 1, ns, np, np2);
    _esTlZero(ind, ns, ns + 1, ns, np, np2);
  }
  ~_esTlCycle() {
    std::copy(was.begin(), was.end(), ind->esTlS);
  }
};

// One dose's dose-time sensitivity work: dims, the alag() derivatives of
// the event (tau_p = L, tau_q = LQ, tau_pq = L2), the full right-hand side
// before it and the dose history before it.
typedef struct {
  int id, neq, c, ns, np, np2;
  double xout;
  double *yp, *L, *LQ, *L2, *rPre, *L3;
  _esTlHist h;
  rx_solving_options_ind *ind;
} _esTl;

static inline int _esMtDt(int id, double t, double *y, int neq, const double *v, double *out,
                          rx_solving_options_ind *ind);

// Is covariate c read between records (linear, spline, pchip)?
static inline int _esCovSlopes(const rx_solving_options *op, int c) {
  const int how = op->par_cov_interp[c] == -1 ? op->is_locf : op->par_cov_interp[c];
  return how == 0 || how == 4 || how == 5;
}

// A covariate read between records that changes within the subject
static inline int _esCovVaries(rx_solving_options *op, rx_solving_options_ind *ind) {
  for (int c = 0; op->do_par_cov && ind->cov_ptr != NULL && c < op->ncov; c++) {
    if (!_esCovSlopes(op, c)) continue;
    const double *y = ind->cov_ptr + (size_t)ind->n_all_times_orig * c;
    double v0 = NA_REAL;
    for (int r = 0; r < ind->n_all_times_orig; r++) {
      if (ISNAN(y[r])) continue;
      if (ISNAN(v0)) v0 = y[r];
      else if (y[r] != v0) return 1;
    }
  }
  return 0;
}

// Copies the subject's covariates into cov (put = 0), or puts the ones that only step between records back from it
static inline void _esStepCovs(const rx_solving_options *op, rx_solving_options_ind *ind, std::vector<double> &cov, int put) {
  if (!put) rxMemAssign(fixed, cov, op->ncov, 0.0);
  for (int c = 0; c < op->ncov; c++) {
    if (!op->par_cov[c]) continue;
    double *v = &ind->par_ptr[op->par_cov[c] - 1];
    if (!put) cov[c] = *v;
    else if (!_esCovSlopes(op, c)) *v = cov[c];
  }
}

// d/dt of the physical right-hand side at t along dy/dt = v (ns) at the current dose history.  With a table of moving
// switches exactly, at the switches' positions at t: one of them may be there too, and a difference would step over
// it.  Else by a one-sided difference: forward for a history with a dose at this time (tad() < 0 is not its side),
// backward for one without.  It holds the covariates of t, so that it does not step over theirs either, except the
// ones read between records.  A caller that holds the covariates itself (_update_par_ptr_in) keeps all of them.
static inline void _esFdt(int id, int neq, double t, double *y, const double *v, double *out,
                          rx_solving_options_ind *ind) {
  static const double coef[3] = {-3.0, 4.0, -1.0};
  const int ns = _rxEsNState, in = ind->_update_par_ptr_in;
  if (_esMtDt(id, t, y, neq, v, out, ind)) return;
  const double eps = 6e-6 * std::max(1.0, fabs(t));
  const double sg = rxDoseClockAt(ind, t + ind->curShift) ? 1.0 : -1.0;
  rx_solving_options *op = ind->op ? ind->op : &op_global;
  const int hold = in || !_esCovVaries(op, ind);
  std::vector<double> ys, f, cov;
  rxMemAssign(fixed, f, neq, 0.0);
  std::fill(out, out + ns, 0.0);
  for (int j = 0; j < 3; j++) {
    rxMemAssign(fixed, ys, y, y + neq);
    for (int k = 0; k < ns; k++) ys[k] += sg * j * eps * v[k];
    const double tj = t + sg * j * eps;
    if (!hold && j > 0) {
      // read the covariates at tj, then put back the ones that only step
      ind->_update_par_ptr_in = in;
      _esRhsFull(id, tj, ys.data(), neq, f.data(), ind);
      _esStepCovs(op, ind, cov, 1);
      ind->_update_par_ptr_in = 1;
    }
    _esRhsFull(id, tj, ys.data(), neq, f.data(), ind);
    for (int k = 0; k < ns; k++) out[k] += 0.5 * sg * coef[j] / eps * f[k];
    if (j == 0 && !hold) _esStepCovs(op, ind, cov, 0);
    ind->_update_par_ptr_in = 1;   // (the first evaluation has read them)
  }
  ind->_update_par_ptr_in = in;
}

// d(dF)/dt along x' (= rPre), each history held; dF = f(x; -) - f(x; +).
static inline void _esTlDFdt(_esTl *s, double *dFt) {
  std::vector<double> post, pre;
  rxMemAssign(fixed, post, s->ns, 0.0);
  rxMemAssign(fixed, pre, s->ns, 0.0);
  _esFdt(s->id, s->neq, s->xout, s->yp, s->rPre, post.data(), s->ind);
  _esTlSwap(s->ind, s->c, &(s->h));
  _esFdt(s->id, s->neq, s->xout, s->yp, s->rPre, pre.data(), s->ind);
  _esTlSwap(s->ind, s->c, &(s->h));
  for (int k = 0; k < s->ns; k++) dFt[k] += pre[k] - post[k];
}

// One (p, q) block of _esTlJump2(): all states k at once.
static inline void _esTlJump2Pq(_esTl *s, int p, int q, int pq, const double *dF,
                                const double *rPost, const double *rS, const double *dFt) {
  int ns = s->ns, np = s->np, np2 = s->np2, c = s->c;
  double tq = s->LQ[c * np2 + q];
  double tp = s->L[c * np + p], tpq = s->L2[c * (np * np2) + p * np2 + q];
  for (int k = 0; k < ns; k++) {
    int i = ns + p * ns + k;
    double v = tq * (s->rPre[i] - rS[i]) + tp * tq * dFt[k] + dF[k] * tpq;
    if (pq >= 0) v += tp * (s->rPre[ns + pq * ns + k] - rPost[ns + pq * ns + k]);
    _esAdd2(s->yp, ns, np, np2, p, q, k, v);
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
    for (int p = 0; p < np; p++) _esTlJump2Pq(s, p, q, pq, dF, rPost, rS, dFt);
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
    _esTlDFdt(s, dFt);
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

// alag() derivatives of this dose; 1 when they move it.
static inline int _esTlLagD(_esTl *s) {
  int c = s->c, np = s->np, np2 = s->np2;
  rxEsLag(dLagEs, s->id, s->xout, s->yp, s->L);
  if (_esTlN3() > 0) {
    s->L3 = (double*) rxMemCalloc(fixed, _esEv3Size(s->ns, np, _esTlN3()), sizeof(double));
    if (s->L3 != NULL) rxEsLag((t_dLag) d3FEs, s->id, s->xout, s->yp, s->L3);
  }
  if (np2 > 0) {
    rxEsLag(dLagQEs, s->id, s->xout, s->yp, s->LQ);
    rxEsLag(d2LagEs, s->id, s->xout, s->yp, s->L2);
  }
  s->ind->esTlUsed = 0;
  return _esLagMoves(s->L + c * np, np, s->LQ + c * np2, s->L2 + c * np * np2, np2) &&
    !_rxEsUseCalcJac;
}

// A steady-state record switches the dose history at its own time, which does
// not move (its doses move: _esTlDose)
static inline int _esTlSsRecord(rx_solving_options_ind *ind) {
  int w = ind->wh0;
  return w == EVID0_SS0 || w == EVID0_SS || w == EVID0_SS20 || w == EVID0_SS2 ||
    w == EVID0_SSINF;
}

// alag() derivatives of this dose and, when they move it, the full
// right-hand side before it; 1 when the dose time moves.  A record that stays at its
// data time (getLag()) has none: its slots are 0.
static inline int _esTlLag(_esTl *s) {
  int w = s->ind->wh0;
  if (w == EVID0_SS0 || w == EVID0_SS20 || w == EVID0_OFF || w == EVID0_ONDOSE) return 0;
  return _esTlLagD(s) && !s->ind->doSS && !_esTlSsRecord(s->ind) &&
    _esRhsFull(s->id, s->xout, s->yp, s->neq, s->rPre, s->ind);
}

// Does this dose of a forward-sensitivity solve need the dose-time work?
static inline int _esTlOn(rx_solving_options_ind *ind, int neq) {
  int ns = _rxEsNState, np = _rxEsNParam, c = ind->cmt;
  return _esOn() && np > 0 && c >= 0 && c < ns && ns * (1 + np) <= neq &&
    dLagEs != NULL && !ind->inLhs;
}

// Record the dose-time sensitivities of the dose just handled (slots of its
// compartment and of any compartment; tfirst too when it was the first).  An
// ss = 2 record that keeps a later dose of the earlier regimen in tlast() (or
// its compartment's) leaves that slot to it (handleTlastInline()).
static inline void _esTlRecord(_esTl *s, int firstC, int firstAny) {
  double *b = s->ind->esTlS;
  int ns = s->ns, np = s->np, np2 = s->np2, c = s->c;
  rx_solving_options_ind *ind = s->ind;
  double pa = (ind->wh0 == EVID0_SS20 && !ind->doSS) ?
    rxSsLagPrevDoseTime(ind, s->xout) + ind->curShift : NA_REAL;
  int keptC = !ISNA(pa) && !ISNA(ind->tlastS[c]) && ind->tlastS[c] > pa;
  int keptAny = !ISNA(pa) && !ISNA(ind->tlast) && ind->tlast > pa;
  if (!keptC) _esTlSet(b, c, c, ns, np, np2, s->L, s->L2, s->L3);
  if (!keptAny) _esTlSet(b, ns, c, ns, np, np2, s->L, s->L2, s->L3);
  if (firstC) _esTlSet(b, ns + 1 + c, c, ns, np, np2, s->L, s->L2, s->L3);
  if (firstAny) _esTlSet(b, 2 * ns + 1, c, ns, np, np2, s->L, s->L2, s->L3);
}

// _esTlEvent() without the dose-time slots: handleTlastInline() alone, with
// the lag history armed and the untracked-dose marking when the dose moved.
static inline void _esTlPlain(int id, double xout, int neq,
                              rx_solving_options_ind *ind) {
  int firstAny = ISNA(ind->tfirst), dn = ind->dosenum, c = ind->cmt;
  if (c >= 0 && c < neq && dLagEs != NULL) {
    _esTlHist h0 = _esTlHistGet(ind, c);
    handleTlastInline(&xout, ind);
    _esLagHistArm(ind, id, &h0);
  } else {
    handleTlastInline(&xout, ind);
  }
  if (ind->dosenum != dn && !ind->inLhs) _esTlUntracked(ind, neq, firstAny);
}

// handleTlastInline() for a forward-sensitivity model: a dose moved by a
// modeled alag() moves tlast()/tfirst() with it.  Records the dose-time
// sensitivities and adds the jump of the right-hand side reading them; the
// non-dosed first-order part is returned in *defer (caller frees).
static inline void _esTlEvent(int id, double xout, double *yp, int neq,
                              rx_solving_options_ind *ind, double **defer) {
  _esTl s = {id, neq, ind->cmt, _rxEsNState, _rxEsNParam, 0, xout, yp,
             NULL, NULL, NULL, NULL, NULL, {0}, ind};
  int ns = s.ns, np = s.np, c = s.c;
  if (_esTlOn(ind, neq)) {
    s.np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
    // the second half keeps the slots from before the dose (rxEsLag())
    if (_esTlBuf(ind, 2 * _esTlSize(ns, np, s.np2))) {
      s.L = (double*) rxMemCalloc(fixed, (size_t)ns * np * (1 + s.np2) * 2 + (size_t)neq, sizeof(double));
    }
  }
  if (s.L == NULL) {
    _esTlPlain(id, xout, neq, ind);
    return;
  }
  s.LQ = s.L + ns * np; s.L2 = s.LQ + ns * s.np2; s.rPre = s.L2 + ns * np * s.np2;
  int moves = _esTlLag(&s);
  int firstC = ISNA(ind->tfirstS[c]), firstAny = ISNA(ind->tfirst);
  _esTlHist h = {ind->tlast, ind->tlastS[c], ind->tfirst, ind->tfirstS[c],
                 ind->curDose, ind->curDoseS[c], ind->dosenum};
  s.h = h;
  handleTlastInline(&xout, ind);
  _esLagHistArm(ind, id, &h);
  if (ind->dosenum != h.dosenum) {
    int n = _esTlSize(ns, np, s.np2);
    memcpy(ind->esTlS + n, ind->esTlS, (size_t)n * sizeof(double));
    if (_esLagHistOwn(ind, id)) _esLagHist.tlN = n;
    _esTlRecord(&s, firstC, firstAny);
    if (moves && ind->esPendingJump != NULL) {
      *defer = (double*) rxMemCalloc(fixed, (size_t)ns * np, sizeof(double));
    }
    if (moves) _esTlJump(&s, *defer);
  }
  free(s.L3);
  free(s.L);
}

// The dose-time sensitivities of a dose a steady state of a moving alag()
// gives, around handle_evid() (#1920).
//
// A dose of a steady-state cycle (or of its lag tail): the cycle runs on its own
// clock with its dose at the start, so the history is that dose's after it
// (tad() = 0) and the previous cycle's before it; every cycle's dose moves with
// the lag, so the sensitivities jump as at an ordinary moving dose.  The cycle
// keeps the history after the dose; handleSS() restores the one it replaced.
//
// A dose the lagged steady state pushed (an arrival past the record): handled
// as handleEvid1() handles a record (_esTlEvent()).
struct _esTlDose {
  rx_solving_options_ind *ind;
  int c, id;
  double xout, *yp, *defer;
  _esTlDose(int evid, int neq, double *yp_, double xout_, int id_,
            rx_solving_options_ind *ind_) : ind(ind_), c(ind_->cmt), id(id_),
                                             xout(xout_), yp(yp_), defer(NULL) {
    if (!isDose(evid) || !_esTlOn(ind, neq)) return;
    if (!ind->doSS) {
      if (ind->idx < 0 && _esTlSsPushed(-1 - ind->idx)) {
        _esTlEvent(id, xout, yp, neq, ind, &defer);
      }
      return;
    }
    if (!(_esTlSsIi > 0.0) || ind->idx < 0 || ind->whI == EVIDF_MODEL_RATE_OFF ||
        ind->whI == EVIDF_MODEL_DUR_OFF || !(getDoseIndex(ind, ind->idx) > 0.0)) return;
    _esTl s = {id, neq, c, _rxEsNState, _rxEsNParam, 0, xout, yp,
               NULL, NULL, NULL, NULL, {0}, ind};
    int ns = s.ns, np = s.np;
    s.np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
    if (!_esTlBuf(ind, 2 * (ns + 1) * np * (1 + s.np2))) return;
    s.L = (double*) rxMemCalloc(fixed, (size_t)ns * np * (1 + s.np2) * 2 + (size_t)neq, sizeof(double));
    if (s.L == NULL) return;
    s.LQ = s.L + ns * np; s.L2 = s.LQ + ns * s.np2; s.rPre = s.L2 + ns * np * s.np2;
    int moves = _esTlLagD(&s);
    double T = xout + ind->curShift;
    _esTlHist post = {T, T, ind->tfirst, ind->tfirstS[c], ind->curDose,
                      ind->curDoseS[c], ind->dosenum};
    _esTlHist h = post;
    _esTlSwap(ind, c, &h);  // the history after the dose
    _esTlSsKeep(ind, c, &h);
    _esTlRecord(&s, 0, 0);
    s.h = post;
    s.h.tlast = s.h.tlastS = T - _esTlSsIi;
    if (moves) {
      _esTlSwap(ind, c, &(s.h));
      int ok = _esRhsFull(id, xout, yp, neq, s.rPre, ind);
      _esTlSwap(ind, c, &(s.h));
      if (ok) _esTlJump(&s, NULL);
    }
    free(s.L);
  }
  ~_esTlDose() {
    if (defer != NULL) {
      _esMoveDeferredToPending(ind, yp, defer, _rxEsNState, _rxEsNParam, xout);
      free(defer);
    }
  }
};

// tafd()/tfirst() have no steady state (its doses have no first one): fail the
// subject of a steady-state record when the sensitivities read their dose-time
// slots, which then turn NaN (#1920)
static inline void _esTlSsFirstCheck(double xout, double *yp, int neq, int id,
                                     rx_solving_options_ind *ind) {
  if (!_esTlSsRecord(ind) || ind->inLhs || dydtEs == NULL || dLagEs == NULL ||
      _rxEsUseCalcJac || _rxEsNParam <= 0) return;
  int ns = _rxEsNState, np = _rxEsNParam;
  int np2 = (dLagQEs == NULL || d2LagEs == NULL) ? 0 : _esTlNp2(ns, np, neq);
  int n1 = 2 * (ns + 1) * np, n = n1 * (1 + np2);
  if (!_esTlBuf(ind, n)) return;
  double *sv = (double*) rxMemCalloc(fixed, (size_t)n + 2 * (size_t)neq, sizeof(double));
  if (sv == NULL) return;
  double *f0 = sv + n, *f1 = f0 + neq;
  int nj[2] = {neq, id};
  memcpy(sv, ind->esTlS, (size_t)n * sizeof(double));
  _esDydt(nj, xout, yp, f0);
  for (int i = (ns + 1) * np; i < n1; i++) ind->esTlS[i] = R_NaN;
  for (int i = n1 + (ns + 1) * np * np2; i < n; i++) ind->esTlS[i] = R_NaN;
  _esDydt(nj, xout, yp, f1);
  memcpy(ind->esTlS, sv, (size_t)n * sizeof(double));
  int bad = 0;
  for (int k = 0; k < neq; k++) bad |= !ISNAN(f0[k]) && ISNAN(f1[k]);
  free(sv);
  if (bad) rxErrSetExt(ind, rxExtErrEsTlSs);
}

// The dose-time part of handle_evid() for a forward-sensitivity solve, run
// just before it (its own handleTlastInline() is then a no-op).  Returns the
// non-dosed first-order jump to defer, or NULL.
static inline double *_esTlPre(int evid, int neq, double *yp, double xout, int id,
                               rx_solving_options_ind *ind) {
  if (!_esOn() || isObs(evid) || isIgnoredDose(ind, ind->ixds)) return NULL;
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  _esTlSsFirstCheck(xout, yp, neq, id, ind);
  double *defer = NULL;
  _esTlEvent(id, xout, yp, neq, ind, &defer);
  return defer;
}

// Does alag() move the record being handled?  A compartment turn-off or turn-on
// (evid=2) stays at its data time, as in NONMEM, where ALAG moves doses only
static inline int isLaggedRecord(rx_solving_options_ind *ind) {
  return ind->wh0 != EVID0_SS0 && ind->wh0 != EVID0_SS20 &&
    ind->wh0 != EVID0_OFF && ind->wh0 != EVID0_ONDOSE;
}

// The state before an ss = 2 record, added back to its steady state; only for ODE
// systems
static inline void _ssSaveState(rx_solving_options_ind *ind, rx_solving_options *op, int cmt,
                                const double *yp) {
  if (ind->doSS || (ind->wh0 != EVID0_SS2 && ind->wh0 != EVID0_SS20) || cmt >= op->neq) return;
  memcpy(ind->solveSave, yp, op->neq*sizeof(double));
}

// Saltation f(on = 0) - f(on = 1) of switching cmt on (its flag is on here), at
// the state it has; 1 when there is a jump to apply.  A right-hand side that does
// not read the flag (matExp()) has none; one that does can have a zero saltation
// with nonzero derivatives, which the higher orders need.
static inline int _esSwitchOnRow(int id, double xout, double *yp, int cmt, int ns, int neq,
                                 double *row, double *fOn, rx_solving_options_ind *ind) {
  int on = _esPreFlag(ind, cmt, 1);
  int ok = _esRhs(id, xout, yp, ns, neq, row, ind), any = !_rxEsUseCalcJac;
  ind->on[cmt] = on;
  if (!ok || !_esRhs(id, xout, yp, ns, neq, fOn, ind)) return 0;
  for (int k = 0; k < ns; k++) {
    row[k] -= fOn[k];
    any = any || row[k] != 0.0;
  }
  return any;
}

// The event-time jump, at every order, of cmt's on flag going from 0 to 1 (its
// flag is on here) at a time that moves with alag(): the state is kept, the
// right-hand side changes.  defer (ns*np) gets the first-order part of the
// other compartments (_esMoveDeferredToPending()).
static inline void _esSwitchOnJump(int id, double xout, double *yp, double *IR, int cmt,
                                   int neq, double *defer, rx_solving_options_ind *ind) {
  int ns = _rxEsNState, np = _rxEsNParam;
  double *b = (double*) rxMemCalloc(fixed, (size_t)ns * (np + 2) + (size_t)neq, sizeof(double));
  if (b == NULL) return;
  double *dLag = b, *row = dLag + (size_t)ns * np, *fOn = row + ns, *yPre = fOn + ns;
  if (_esSwitchOnRow(id, xout, yp, cmt, ns, neq, row, fOn, ind)) {
    double *y3 = _esEv3Any() ? _esEv3Copy(ind, yp, neq) : NULL; // ev3 pre-event
    memcpy(yPre, yp, (size_t)neq * sizeof(double));
    rxEsLag(dLagEs, id, xout, yp, dLag);
    for (int p = 0; p < np; p++) {
      for (int k = 0; k < ns; k++) {
        _esApplyJumpRecordNonDosed(yp, defer, ns, ns + p * ns + k, k, cmt,
                                   row[k] * dLag[cmt * np + p]);
      }
    }
    _esReplMult2(id, xout, yp, yPre, NULL, cmt, ns, np, neq, 1.0, yp[cmt], 0.0, 0, 1, row, ind);
    if (y3 != NULL) {
      _esEv3Bolus(id, xout, yp, y3, NULL, IR, neq, cmt, _ES_EV3_NONE, 0.0, 0.0, yp[cmt], 0, 1, ind);
    }
    free(y3);
  }
  free(b);
}

// Every record that switches its compartment on does it here, before what else it
// does: when the flag changes at a time that moves with alag(), the right-hand
// side starts with it.  Inside a steady-state search the flag changes with the
// record, not at the search's times.
static inline void _esTurnOn(int id, double xout, double *yp, double *IR, int cmt, int neq,
                             double **defer, rx_solving_options_ind *ind,
                             rx_solving_options *op) {
  int was = ind->on[cmt];
  ind->on[cmt] = 1;
  if (was || ind->doSS || !isLaggedRecord(ind) || !_esOn() || _rxEsNParam <= 0 ||
      cmt >= _rxEsNState || !_esDense(neq) || dLagEs == NULL) return;
  // a steady state replaces or adds back the state, so nothing is deferred past it
  int ss = ind->wh0 == EVID0_SS || ind->wh0 == EVID0_SS2;
  if (!ss && ind->esPendingJump != NULL && *defer == NULL) {
    *defer = (double*) rxMemCalloc(fixed, (size_t)_rxEsNState * _rxEsNParam, sizeof(double));
  }
  _esSwitchOnJump(id, xout, yp, IR, cmt, neq, *defer, ind);
  _ssSaveState(ind, op, cmt, yp);
}

// the dose or reset at ind->idx is applied at time t (rx_solving_options_ind.applied)
static inline void rxAppliedAdd(rx_solving_options_ind *ind, double t) {
  if (ind->applied != NULL) ind->applied->add(ind->applied, ind, t, NULL);
}

// x_tt = J f + f_t of the physical states at y (f = f(y)) into `out`
static inline int _esXtt(int id, double xout, double *y, int ns, int neq,
                         const double *f, double *out, rx_solving_options_ind *ind) {
  int np2 = _rxEsNParam2;
  double *w = (double*) rxMemCalloc(fixed, 2 * (size_t)ns, sizeof(double));
  double *g = _esRhsQ(id, xout, y, ns, np2);
  int ok = w != NULL && g != NULL && _esJv(id, xout, y, ns, neq, f, out, NULL, ind);
  size_t to = (size_t)ns * ns * np2 + np2 + 1;
  if (ok && (!_esRhsQOk(g, ns, np2) || g[to] == 2.0)) {
    // 2: delay(), f_t by a central difference in time, as _esDtauRowDt()
    ok = _esFtFd(id, xout, y, ns, neq, w, out, ind);
  } else if (ok && g[to] == 1.0) {
    for (int k = 0; k < ns; k++) out[k] += g[to + 1 + k];
    _esFtCov(id, xout, ns, g, g, out, w, ind);
  }
  free(w);
  free(g);
  return ok;
}

// second order of _esOnYTotal(): E0 the right-hand side at y0, L1/L2 the
// derivatives of the event time
static inline void _esOnYTotal2(int id, double xout, double *y0, double *y, int cmt, int neq,
                                const double *E0, const double *L1, const double *L2,
                                rx_solving_options_ind *ind) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  double *map = _esRhsQ(id, xout, y0, ns, np2);
  double *xtt = (double*) rxMemCalloc(fixed, (size_t)ns, sizeof(double));
  if (map != NULL && xtt != NULL && _esXtt(id, xout, y0, ns, neq, E0, xtt, ind)) {
    for (int p = 0; p < np; p++) {
      for (int q = 0; q < np2; q++) {
        int qp = _esQToP(map, ns, np, np2, q);
        if (qp < 0) continue;
        double tp = L1[cmt * np + p], tq = L1[cmt * np + qp];
        double tpq = L2[(size_t)cmt * np * np2 + (size_t)p * np2 + q];
        for (int k = 0; k < ns; k++) {
          _esAdd2(y, ns, np, np2, p, q, k,
                  E0[ns + p * ns + k] * tq + E0[ns + qp * ns + k] * tp +
                  xtt[k] * tp * tq + E0[k] * tpq);
        }
      }
    }
  }
  free(xtt);
  free(map);
}

// third order of _esOnYTotal(): the ev3 totals u_A = x_A + T_A before the event
static inline void _esOnYTotal3(int id, double xout, double tR, double *y0, double *y,
                                double *IR, int cmt, int neq, const double *L1,
                                const double *L2, double sg, rx_solving_options_ind *ind) {
  _esEv3Tr tr;
  if (!_esEv3Load(&tr, id, tR, y0, neq)) return;
  int ns = tr.ns;
  size_t n1 = (size_t)neq + 2 * (size_t)ns + (size_t)tr.np * ns;
  double *sb = (tr.flag & 2) ? (double*) rxMemCalloc(fixed, n1 + 5 * (size_t)neq, sizeof(double)) : NULL;
  if (sb != NULL) {
    _esEv3Side sd;
    sd.E0 = sb; sd.X2 = sb + neq; sd.X3 = sd.X2 + ns; sd.Xa = sd.X3 + ns;
    if (_esEv3SideEval(&tr, &sd, id, xout, y0, IR, NULL, neq, 1, sb + n1, sb + n1 + neq, ind)) {
      for (int s = 0; s < tr.n3; s++) {
        const double *sl = _esEv3Sl(&tr, s);
        double tau[8];
        _esEv3Q(&tr, sl, s, cmt, L1, L2, tr.bufL, 1, tau);
        tau[0] = 0.0;
        tau[7] *= sg;  // (L1 and L2 have the sign already)
        for (int k = 0; k < ns; k++) {
          int c7 = _esEv3C(&tr, sl, 7, k);
          y[c7] = y0[c7] + _esEv3T(&tr, &sd, sl, 7, k, tau);
        }
      }
    }
    free(sb);
  }
  _esEv3Free(&tr);
}

// Whether the lag of compartment cmt moves with a parameter (first or second order).
static inline int _esLagMoves(const double *L1, const double *L2, int cmt,
                              int np, int np2, int o2) {
  for (int p = 0; p < np; p++) {
    if (L1[cmt * np + p] != 0.0) return 1;
  }
  if (!o2) return 0;
  for (size_t i = 0; i < (size_t)np * np2; i++) {
    if (L2[(size_t)cmt * np * np2 + i] != 0.0) return 1;
  }
  return 0;
}

// The right-hand side that moves the state f() reads in the steady-state cycles
// (handleSS()) of a lagged dose whose record stays at its data time: as at that record,
// like the cycle's integrations (ssRecHold).  A classic record (evid 110, 120) moves
// with its lag and reads by time.
struct esSSCycleRead : rxReadAt {
  explicit esSSCycleRead(rx_solving_options_ind *i) : rxReadAt(i) {
    if (!ind->doSS || ind->idx < 0 || !ssDose(ind->ix[ind->idx])) return;
    int pos = ind->recCovPos - 1, wh, cmt, wh100, whI, wh0;
    getWh(getEvid(ind, ind->ix[pos]), &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) ind->idx = pos;
    else ind->recCovPos = recCovPos;
  }
};

static inline void _esScale(double *x, size_t n, double a) {
  for (size_t i = 0; i < n; i++) x[i] *= a;
}

// A modeled rate()/dur() start at tau(p) = t0 + alag(p) reads rate(), dur() and
// f() at y(tau(p), p): turn the sensitivities in y (the state just before the
// event) into the total derivatives of y(tau(p), p), e.g. S^p + f*tau_p at first
// order (#2779).  Call it before the start changes InfusionRate (IR), once the
// record has switched its compartment on (_esTurnOn()).  sg = -1: tau(p) = t0 - alag(p), the time at which a
// lagged steady state leaves its cycle
static inline void _esOnYTotal(int id, double xout, double tR, double *y, double *IR,
                               int cmt, int neq, rx_solving_options_ind *ind, double sg = 1.0) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  if (dLagEs == NULL) return;
  int o2 = np2 > 0 && d2LagEs != NULL && dLagJacEs != NULL && _esNeed2(ns, np, np2) <= neq;
  size_t n1 = (size_t)ns * np, n2 = o2 ? n1 * np2 : 0;
  double *L1 = (double*) rxMemCalloc(fixed, n1 + n2 + 2 * (size_t)neq, sizeof(double));
  if (L1 == NULL) return;
  double *L2 = L1 + n1, *y0 = L2 + n2, *E0 = y0 + neq;
  rxEsLag(dLagEs, id, tR, y, L1);
  if (o2) rxEsLag(d2LagEs, id, tR, y, L2);
  // (at third order: the lag can move with its third derivative alone)
  if (_esLagMoves(L1, L2, cmt, np, np2, o2) || (o2 && _esEv3On())) {
    _esScale(L1, n1 + n2, sg);  // (L2 follows L1)
    memcpy(y0, y, (size_t)neq * sizeof(double));
    esSSCycleRead atDose(ind);
    if (_esRhsFull(id, xout, y0, neq, E0, ind)) {
      for (int p = 0; p < np; p++) {
        for (int k = 0; k < ns; k++) y[ns + p * ns + k] += E0[k] * L1[cmt * np + p];
      }
      if (o2) _esOnYTotal2(id, xout, y0, y, cmt, neq, E0, L1, L2, ind);
      if (o2 && _esEv3On()) _esOnYTotal3(id, xout, tR, y0, y, IR, cmt, neq, L1, L2, sg, ind);
    }
  }
  free(L1);
}

// Back, from those totals in y to the sensitivities.  What _esOnYTotal() adds at an
// order comes from the lower orders alone, so each pass makes one more order exact
static inline void _esOnYTotalBack(int id, double xout, double tR, double *y, double *IR, int cmt, int neq,
                                   rx_solving_options_ind *ind) {
  double *u = (double*) rxMemCalloc(fixed, 2 * (size_t)neq, sizeof(double));
  if (u == NULL) return;
  double *total = u + neq;
  memcpy(total, y, (size_t)neq * sizeof(double));
  for (int k = 1 + (_rxEsNParam2 > 0) + (_esEv3On() != 0); k-- > 0;) {
    memcpy(u, y, (size_t)neq * sizeof(double));
    _esOnYTotal(id, xout, tR, u, IR, cmt, neq, ind);
    for (int i = _rxEsNState; i < neq; i++) y[i] += total[i] - u[i];
  }
  free(u);
}

// set while handleSS() gives a dose again from the reset state (par_solve.cpp)
extern "C" int *rxSsRestarted(void);

// The state just before the dose being handled with the total derivatives of
// y(tau(p), p) (_esOnYTotal()), where the derivatives of f() are read (#2810): a
// copy to free, or NULL when it cannot be made.
static inline double *_esDoseY(int id, double xout, double *yp, double *IR, int cmt,
                               int neq, rx_solving_options_ind *ind) {
  double *y = _esEv3Copy(ind, yp, neq);
  // the state a steady-state restart starts from does not move with the dose
  if (y != NULL && dFEs != NULL && !*rxSsRestarted()) _esOnYTotal(id, xout, xout, y, IR, cmt, neq, ind);
  return y;
}

// A replace, multiply or switch-off sets or scales a linCmt() compartment's amount,
// so its row of the carried linCmt() sensitivities (the derivatives in the PK
// parameters, held in the states after the amounts) takes the same factor: 0
// for a replace or switch-off (f()'s derivative is the dose decomposition's, linCmtB()), the
// multiplier for a multiply.
static inline void _linCmtSensKeep(double *yp, rx_solving_options *op,
                                   rx_solving_options_ind *ind, int cmt, double keep) {
  if (op->numLinSens <= 0) return;
  int c = cmt - op->linOffset;
  if (c < 0 || c >= op->numLin) return;
  rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
  int oral0 = rx->linCmtOral0, ncmt = op->numLin - oral0, width = 2*ncmt + oral0;
  double *sens = yp + op->linOffset + op->numLin;
  if (c < oral0) {
    sens[width*ncmt] *= keep; // the depot only depends on ka
    return;
  }
  sens += width*(c - oral0);
  for (int k = 0; k < width; ++k) sens[k] *= keep;
}

// A steady-state bolus record whose x(0) is set before its dose, so that the
// dose stays (rxode2#2898).  ss = 3 sets no x(0); under ssReset, ss = 1 resets
// in handleSS(), which gives an ODE compartment its dose again itself.
static inline bool _ssInisBeforeDose(rx_solving_options *op, int evid) {
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI != EVIDF_NORMAL || _rxIsSs3Evid(evid)) return false;
  if (wh0 == EVID0_SS2 || wh0 == EVID0_SS20) return true;
  return (wh0 == EVID0_SS || wh0 == EVID0_SS0) &&
    (!op->ssReset || (op->numLin > 0 && cmt >= op->linOffset));
}
// x(0) of subject id at the record ind->idx (update_inis(), par_solve.cpp)
extern "C" void rxSsInis(rx_solving_options_ind *ind, int id, double *yp);

// whether x(0) writes a state (inis() writes the others back from themselves)
static inline bool _ssInisWrites(rx_solving_options_ind *ind, int id, int neq,
                                 void (*inis)(rx_solving_options_ind *, int, double *)) {
  std::vector<double> set(neq);
  for (int k = 0; k < neq; ++k) set[k] = 1.2345 + 0.001*k;
  inis(ind, id, set.data());
  for (int k = 0; k < _rxEsNState; ++k) if (set[k] != 1.2345 + 0.001*k) return true;
  return false;
}

// x(0) at the record, and what it adds to the event-time jump of a moving dose:
// the dose's saltation f(x-) - f(x+) starts from x- = x(0) of the state y before
// the record, whose derivative in the record time is d x(0)/dy f(y) - f(x-)
// short of that.  Empty when there is no jump or x(0) writes no state.
static inline std::vector<double> _ssInisJump(rx_solving_options_ind *ind, int id, double xout,
                                              double *yp, int neq) {
  int ns = _rxEsNState;
  bool jump = _esOn() && _rxEsNParam > 0 && dLagEs != NULL && _esDense(neq) &&
    _ssInisWrites(ind, id, neq, rxSsInis);
  std::vector<double> ret, f, fx, up, dn;
  if (jump) {
    rxMemAssign(fixed, f, neq, 0.0);
    jump = _esRhsFull(id, xout, yp, neq, f.data(), ind);
  }
  if (jump) {
    // central difference of x(0) along f(y)
    double h = 1e-6;
    rxMemAssign(fixed, up, yp, yp + neq);
    dn = up;
    for (int k = 0; k < ns; ++k) { up[k] += h*f[k]; dn[k] -= h*f[k]; }
    rxSsInis(ind, id, up.data());
    rxSsInis(ind, id, dn.data());
    rxMemResize(fixed, ret, ns);
    for (int k = 0; k < ns; ++k) ret[k] = (up[k] - dn[k])/(2.0*h);
  }
  rxSsInis(ind, id, yp);
  if (jump) {
    rxMemAssign(fixed, fx, neq, 0.0);
    if (!_esRhsFull(id, xout, yp, neq, fx.data(), ind)) return std::vector<double>();
    for (int k = 0; k < ns; ++k) ret[k] -= fx[k];
  }
  return ret;
}

// _ssInisJump() before the dose of a steady-state bolus record; empty otherwise
static inline std::vector<double> _ssInisDose(rx_solving_options_ind *ind, rx_solving_options *op,
                                              int id, int evid, double xout, double *yp, int neq) {
  if (ind->doSS || !_ssInisBeforeDose(op, evid) || getIiNumber(ind, ind->ixds) <= 0) {
    return std::vector<double>();
  }
  return _ssInisJump(ind, id, xout, yp, neq);
}

// The saltation f(x-) - f(x+) of a dose at a steady-state restart: x(0) does not
// move with the record (add, from _ssInisJump()), nor does the state ssReset
// restarts, whose jump is -f(x+)
static inline void _ssAddSalt(double *salt, const std::vector<double> &add, int id,
                              double xout, double *yp, int neq, rx_solving_options_ind *ind) {
  if (salt == NULL) return;
  if (*rxSsRestarted()) {
    std::vector<double> f(neq, 0.0);
    if (_esRhsFull(id, xout, yp, neq, f.data(), ind)) {
      for (int k = 0; k < _rxEsNState; ++k) salt[k] -= f[k];
    }
  }
  for (size_t k = 0; k < add.size(); ++k) salt[k] += add[k];
}

static inline int handle_evid(int evid, int neq,
                              int *BadDose,
                              double *InfusionRate,
                              double *dose,
                              double *yp,
                              double xout, int id,
                              rx_solving_options_ind *ind) {
  if (isObs(evid)) return 0;
  // A pushed (extra) dose, e.g. the earlier-interval doses of a steady state
  // with a modeled lag longer than ii, is applied from the solver loop with the
  // time of the NEXT record as xout.  Use the time the dose arrives at: f() is
  // read there (with or without sensitivities, so the states do not depend on
  // the sampling grid or on calcSens), and the event sensitivities defer the
  // non-dosed jump to it (preSolve() flushes it when the solver restarts there).
  if (ind->idx < 0) xout = getAllTimes(ind, ind->idx);
  if (isIgnoredDose(ind, ind->ixds)) {
    if (ind->idx >= 0 && isHistoryDose(ind, ind->ixds)) {
      // the arrival changes no rate, only the dose history
      int wh = ind->wh, cmt = ind->cmt, wh100 = ind->wh100, whI = ind->whI, wh0 = ind->wh0;
      getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
      int firstAny = ISNA(ind->tfirst), dn = ind->dosenum;
      handleTlastInline(&xout, ind);
      if (ind->dosenum != dn && !ind->inLhs) _esTlUntracked(ind, neq, firstAny);
      ind->wh = wh; ind->cmt = cmt; ind->wh100 = wh100; ind->whI = whI; ind->wh0 = wh0;
    }
    // REprintf("ignored evid %d dose at time %f is value %f (ind->ixds: %d: ind->idx: %d)\n",
    //          evid, xout, getDoseIndex(ind, ind->idx), ind->ixds, ind->idx);
    ind->ixds++;
    ind->solved = ind->idx;
    return 0;
  }
  // else if (!ind->doSS) {
  //   rx_solving_options *op = &op_global;
  //   REprintf("handle evid[%d] %d dose at time %f is value %f (ind->ixds: %d; ind->idx: %d; id: %d)\n",
  //            op->numLin, evid, xout,
  //            getDoseIndex(ind, ind->idx), ind->ixds, ind->idx, ind->id);
  // }
  int cmt, foundBad, j;
  double tmp;
  const double tApplied = xout;
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  _esTlDose esTlDose(evid, neq, yp, xout, id, ind);
  if (_esOn() && dLagEs != NULL && ind->cmt >= 0 && ind->cmt < neq) {
    _esTlHist h0 = _esTlHistGet(ind, ind->cmt);
    handleTlastInline(&xout, ind);
    _esLagHistArm(ind, id, &h0);
  } else {
    handleTlastInline(&xout, ind);
  }
  // An out-of-range cmt falls through to the bad-dose handling below so
  // handleSS() never indexes InfusionRate[] past its end.
  if (ind->wh0 == EVID0_SSINF && ind->cmt >= 0 && ind->cmt < neq) {
    rxAppliedAdd(ind, tApplied);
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
  // a dose record into a sensitivity compartment of the installed event-sensitivity shape is not a dose of
  // the model: the adjoint's tangent-state records reach the inner model, whose sensitivity compartments sit
  // at the same indices, through the event table, and are ignored like a compartment it does not have.  A
  // delay() model is left alone: its translated event table carries its own records into the sensitivity
  // compartments (the jump of the tau sensitivity at t_dose + tau).
  rx_solving_options *_rxGuardOp = (ind->op ? ind->op : &op_global);
  if (cmt >= neq || (_esOn() && _rxEsNParam > 0 && !_rxGuardOp->hasDelay && _esDense(neq) &&
                     cmt >= _rxEsNState && cmt < _rxEsNState * (1 + _rxEsNParam))) {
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
    rxAppliedAdd(ind, tApplied);
    //if (syncIdx(ind) == 0) return 0;
    if (ind->wh0 == EVID0_OFF) {
      if (ind->idx >= 0) {
        rx_solve *rx = (ind->rx ? ind->rx : &rx_global);
        cancelRunningInfusionStops(ind, rx, op, ind->idx, neq, cmt);
      }
      const int nIgnored = ind->ignoredDosesN[0];
      cancelRunningExtraInfusionStops(ind, cmt, xout);
      if (_esOn()) _esSSCancelled(ind, nIgnored);
      _linCmtSensKeep(yp, op, ind, cmt, 0.0);
      yp[cmt]=op->inits[cmt];
      InfusionRate[cmt] = 0;
      // and its event sensitivities, whose forcing the ignored stop no longer
      // removes
      if (_esOn() && cmt < _rxEsNState &&
          _esDense(neq)) {
        // a pruned second-order block (_rxEsI2) is not strided: its own map
        int _lim = (_rxEsI2 != NULL) ? _rxEsNState * (1 + _rxEsNParam) : op->neq;
        for (int _k = cmt + _rxEsNState; _k < _lim; _k += _rxEsNState) {
          yp[_k] = op->inits[_k];
          InfusionRate[_k] = 0;
        }
        for (int _o = 0; _rxEsI2 != NULL && _rxEsI2Ns == _rxEsNState && _o < _rxEsSym; _o++) {
          int _k = _rxEsI2[_o * _rxEsNState + cmt];
          if (_k < 0 || _k >= ((neq < op->neq) ? neq : op->neq)) continue;
          yp[_k] = op->inits[_k];
          InfusionRate[_k] = 0;
        }
      }
      _esPrunedJump(yp, InfusionRate, op->inits, cmt, (neq < op->neq) ? neq : op->neq, 2, 0.0);
      ind->cacheME=0;
      ind->on[cmt] = 0;
      return 1;
    }
    _ssSaveState(ind, op, cmt, yp);
    double *_esOnDefer = NULL; // see _esTurnOn()
    // x(0) of a steady-state bolus comes before the dose and its jumps, but after
    // its compartment is switched on: that is a jump of the state an ss = 2 adds back
    if (!ind->doSS && _ssInisBeforeDose(op, evid) && getIiNumber(ind, ind->ixds) > 0) {
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
    }
    std::vector<double> _ssSalt = _ssInisDose(ind, op, id, evid, xout, yp, neq);
    int _esWhI = ind->whI; // EVIDF_NORMAL for a modeled duration of zero
  _esSwitch:
    switch(_esWhI) {
    case EVIDF_MODEL_RATE_ON: // modeled rate.
    case EVIDF_MODEL_DUR_ON: // modeled duration.
      // its stop's event sensitivities read the dose history as it is now (ES_AT_ON)
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState) _esOnStart(ind);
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
            updateRate(_directIdx, ind, yp, 1);
            ind->extraSorted = 0;
            if (ind->idx >= 0) ind->mainSorted = 0;  // flag main timeline re-sort
          } else if (ind->whI == EVIDF_MODEL_DUR_ON && (rx->needSort & needSortDur)) {
            updateDur(_directIdx, ind, yp, 1);
            ind->extraSorted = 0;
            if (ind->idx >= 0) ind->mainSorted = 0;  // flag main timeline re-sort
          }
        }
        _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
        ind->cacheME = 0;
        if (ind->idx >= 0 && rxIiFOnly(getIi(ind, ind->ix[ind->idx]))) {   // the copy over the source's window: its own infusion (if any) starts
          InfusionRate[cmt] -= getDoseIndexPlus1(ind, ind->idx);
          break;
        }
        tmp = getDoseIndexPlus1(ind, ind->idx);
        if (ind->whI == EVIDF_MODEL_DUR_ON && tmp == 0.0 && !_esZeroWin(tmp)) {
          // a zero modeled duration is a bolus: take the bolus path, with its
          // event-sensitivity jumps at every order (whI: f() read at arrival)
          _esWhI = EVIDF_NORMAL;
          ind->whI = EVIDF_NORMAL;
          goto _esSwitch;
        }
        double *_esDydtPreB1 = _esInfusionDydtPre(id, xout, yp, neq, InfusionRate, ind);
        // alag(), rate(), dur() and f() read t at the data time of this record
        double _esTR = _esRecTime(ind, xout);
        // the state the tables below (and at the stop) are read at (#2641, #2779)
        double *_esYS = yp;
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq)) {
          _esYS = _esOnYRemember(ind, yp, neq);
          if (_esYS != yp) _esOnYTotal(id, xout, _esTR, _esYS, InfusionRate, cmt, neq, ind);
        }
        InfusionRate[cmt] -= tmp;
        // Modeled rate/duration infusion moving boundary from a modeled lag.  The
        // start time tau1 = t0 + alag shifts by d(alag)/dp; the forcing change
        // here is -tmp, so the sensitivity jumps by [S] = -(-tmp)*d(alag)/dp =
        // tmp*d(alag)/dp.  (Applies to both MODEL_RATE_ON and MODEL_DUR_ON.)
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) && dLagEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_eA != NULL) {
            rxEsLag(dLagEs, id, _esTR, yp, _eA);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += tmp * _eA[cmt * _np + _p];
            }
            free(_eA);
          }
        }
        // Event ("jump") sensitivities -- modeled rate continuous forcing.
        // The infusion rate is a solver-applied forcing (not a symbolic term in
        // f), so the symbolic sensitivity ODE misses d(rate)/dp.  Mirror the same
        // InfusionRate operation on each sensitivity compartment using d(rate)/dp
        // so the sens ODE picks up the forcing over [tau1, tau2].
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) &&
            ind->whI == EVIDF_MODEL_RATE_ON && dRateEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL) {
            dRateEs(id, _esTR, _esYS, _esB);
            // Physical `InfusionRate[cmt] -= tmp` starts the infusion (the stored
            // rate `tmp` is negative); the forcing the state gains is +rate, so
            // the sensitivity compartment gains +d(rate)/dp.
            for (int _p = 0; _p < _np; _p++) {
              InfusionRate[_ns + _p * _ns + cmt] += _esB[cmt * _np + _p];
            }
            free(_esB);
          }
        }
        // Modeled duration continuous forcing.  rate = F*amt/dur, so
        //   d(rate)/dp = (amt/dur)*dF/dp - (rate/dur)*d(dur)/dp
        //             = (amt*dF + tmp*dDur)/dur     (tmp = -rate = stored value).
        // The dF term covers a parameter-dependent bioavailability on the
        // modeled-duration infusion; dDur covers a parameter-dependent duration.
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) &&
            ind->whI == EVIDF_MODEL_DUR_ON && dDurEs != NULL && durEsFn != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double _esAmt = getDoseIndex(ind, ind->idx);
          double _esDur = durEsFn(id, cmt, _esAmt, _esTR, _esYS);
          if (_esDur != 0.0) {
            double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            if (_esB != NULL && _esFB != NULL) {
              dDurEs(id, _esTR, _esYS, _esB);
              if (dFEs != NULL) dFEs(id, _esTR, _esYS, _esFB);
              for (int _p = 0; _p < _np; _p++) {
                InfusionRate[_ns + _p * _ns + cmt] +=
                  (_esAmt * _esFB[cmt * _np + _p] + tmp * _esB[cmt * _np + _p]) / _esDur;
              }
            }
            if (_esB != NULL) free(_esB);
            if (_esFB != NULL) free(_esFB);
          }
        }
        // second order at the window start (exact for f/alag/rate/dur)
        if (_esDydtPreB1 != NULL) {
          double _esA1 = getDoseIndex(ind, ind->idx), _esT1 = _esTR;
          _esWindow2(id, xout, yp, InfusionRate, cmt, neq,
                     ind->whI == EVIDF_MODEL_RATE_ON ? _ES_WIN_MRATE : _ES_WIN_MDUR, 0,
                     -tmp, _esA1, _esModeledFAmt(ind, id, cmt, _esA1, 0, _esT1, yp), _esDydtPreB1, _esT1,
                     ind);
          free(_esDydtPreB1);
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
      if (ind->idx >= 0 && rxIiFOnly(getIi(ind, ind->ix[ind->idx]))) {
        // the copy of a modeled infusion that stops with the source's window (an adjoint tangent for an eta in f(); etTran marks it ii <= -2): its
        // own infusion (tmp, if it declares rate()) ends, and the stop gives the bolus f amt less what that infusion gave over the window;
        // f() is read at the copy's start record, as the source's is at its dose (#2523)
        double _win = xout - ind->timeThread[ind->ix[ind->idx] - 1];
        InfusionRate[cmt] += tmp;
        yp[cmt] += _esModeledFAmt(ind, id, cmt, _esModeledStopAmt(ind, cmt), 1, _esOnTime(ind, xout), yp) + tmp * _win;
        ind->cacheME = 0;
        break;
      }
      if (tmp == 0.0 && !_esZeroWin(tmp)) break;
      {
      double *_esDydtPreB2 = _esInfusionDydtPre(id, xout, yp, neq, InfusionRate, ind);
      // rate(), dur() and f() read t (and a data-time covariate) at the start record
      double _esTOn = _esOnTime(ind, xout);
      InfusionRate[cmt] += tmp;
      // The stop of the infusion copy of an adjoint tangent (translated with ii = -1, see etTran's split directives): the tangent
      // of a moving window gets a net-zero input, so the stop takes the infused amount back (f() read at the start record, #2523).
      if (ind->idx >= 0 && rxIiNetZero(getIi(ind, ind->ix[ind->idx]))) {
        yp[cmt] -= _esModeledFAmt(ind, id, cmt, _esModeledStopAmt(ind, cmt), 1, _esTOn, yp);
      } else if (ind->idx < 0 && ind->wh0 == EVID0_RATEADJ) {
        // the same stop pushed by a steady-state solve (the copy's stop after its steady state)
        yp[cmt] -= getAmt(ind, id, cmt, rxSsNzStopRaw(ind, cmt, xout), xout, yp);
      }
      // the state (and sensitivities) the start read rate()/dur(), f() and alag() at (#2641)
      double *_esYOn = _esOnY(ind, _esOnIdx(ind), yp, neq);
      // Modeled rate/duration infusion moving boundary from a modeled lag at the
      // stop time tau2 (which shifts with alag too): forcing change +tmp, so
      // [S] = -tmp*d(alag)/dp.  (Applies to MODEL_RATE_OFF and MODEL_DUR_OFF.)
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) && dLagEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
        if (_eA != NULL) {
          ES_AT_ON(ind, rxEsLag(dLagEs, id, _esTOn, _esYOn, _eA));
          for (int _p = 0; _p < _np; _p++) {
            yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
          }
          free(_eA);
        }
      }
      // Event ("jump") sensitivities -- modeled rate continuous forcing OFF.
      // Mirror of the MODEL_RATE_ON injection: remove d(rate)/dp from the
      // sensitivity compartments' forcing at the end of the infusion.
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) &&
          ind->whI == EVIDF_MODEL_RATE_OFF && dRateEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
        // Moving-boundary jump for MODELED RATE (was DEFERRED): the infusion end
        // tau2 = tau1 + F*amt/rate(p) moves with the rate (and F), so beyond the
        // continuous d(rate)/dp forcing removal the sensitivity also jumps by
        //   [S](tau2) = rate*d(tau2)/dp = amt*dF - (F*amt/rate)*d(rate)/dp
        // (rate = -tmp).  amt = curDoseS[cmt] (raw dose set at the ON).
        double _rrate = -tmp;
        double *_esRe = _esRrStop(ind);   // read again while running
        double _amt0 = _esModeledStopAmt(ind, cmt);
        double _amtEff = _esModeledFAmt(ind, id, cmt, _amt0, 1, _esTOn, _esYOn);   // F*amt
        double *_esFB = (dFEs != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        if (_esFB != NULL) { ES_AT_ON(ind, dFEs(id, _esTOn, _esYOn, _esFB)); }
        if (_esB != NULL && _rrate != 0.0) {
          ES_AT_ON(ind, dRateEs(id, _esTOn, _esYOn, _esB));
          for (int _p = 0; _p < _np; _p++) {
            double _dR = _esB[cmt * _np + _p];
            double _jmp = -(_amtEff / _rrate) * _dR;                      // rate-boundary
            if (_esFB != NULL) _jmp += _amt0 * _esFB[cmt * _np + _p];     // F-boundary
            _esRrStopRate(_esRe, _p, _rrate, xout, &_dR, &_jmp);
            InfusionRate[_ns + _p * _ns + cmt] -= _dR;                    // forcing removal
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
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) &&
          ind->whI == EVIDF_MODEL_DUR_OFF && dDurEs != NULL && durEsFn != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        // At the OFF event getDoseIndex returns the rate, so recover the dose
        // amount from curDoseS[cmt] (set when the modeled item was turned on).
        double _esAmt = _esModeledStopAmt(ind, cmt);
        double _esDur = 0.0;
        ES_AT_ON(ind, _esDur = durEsFn(id, cmt, _esAmt, _esTOn, _esYOn));
        double *_esRe = _esRrStop(ind);   // read again while running
        if (_esDur != 0.0) {
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL && _esFB != NULL) {
            ES_AT_ON(ind, dDurEs(id, _esTOn, _esYOn, _esB));
            if (dFEs != NULL) { ES_AT_ON(ind, dFEs(id, _esTOn, _esYOn, _esFB)); }
            for (int _p = 0; _p < _np; _p++) {
              double _esDDur = _esB[cmt * _np + _p];
              double _dR = (_esAmt * _esFB[cmt * _np + _p] + tmp * _esDDur) / _esDur;
              _esRrStopDur(_esRe, _p, &_esDDur, &_dR);
              InfusionRate[_ns + _p * _ns + cmt] -= _dR; // forcing off
              // moving boundary: tau2 = tau1 + dur(p) moves only with the
              // duration's parameters (not F), so d(tau2)/dp = d(dur)/dp = dDur.
              yp[_ns + _p * _ns + cmt] += (-tmp) * _esDDur;
            }
          }
          if (_esB != NULL) free(_esB);
          if (_esFB != NULL) free(_esFB);
        }
      }
      // second order at the window stop (exact for f/alag/rate/dur)
      if (_esDydtPreB2 != NULL) {
        double _esA2 = _esModeledStopAmt(ind, cmt), _esT2 = _esTOn;
        int _esWk = ind->whI == EVIDF_MODEL_RATE_OFF ? _ES_WIN_MRATE : _ES_WIN_MDUR;
        double _esAf2 = _esModeledFAmt(ind, id, cmt, _esA2, 1, _esT2, _esYOn);
        // f(), alag() and rate()/dur() as read at the dose record (onPos in _esWindow2())
        _esWindow2(id, xout, yp, InfusionRate, cmt, neq, _esWk, 1, -tmp, _esA2, _esAf2,
                   _esDydtPreB2, _esT2, ind);
      }
      if (_esDydtPreB2 != NULL) free(_esDydtPreB2);
      }
      ind->cacheME=0;
      break;
    case EVIDF_INF_DUR:
      // In this case bio-availability changes the rate, but the
      // duration remains constant.  rate = amt/dur
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
      tmp = getDoseIndex(ind, ind->idx);
      if (tmp > 0) {
        ind->curDose = tmp;
        ind->curDoseS[cmt] = ind->curDose;
      }
      {
        // before this event changes any forcing (second-order Leibniz term)
        double *_esDydtPreB = _esInfusionDydtPre(id, xout, yp, neq, InfusionRate, ind);
        double _esRawD = tmp; // raw rate amt/dur
        // the state the f() tables below (and at the stop) are read at (#2810)
        double *_esYS = yp;
        if (tmp > 0 && _esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) && dFEs != NULL) {
          _esYS = _esOnYRemember(ind, yp, neq);
          if (_esYS != yp) _esOnYTotal(id, xout, xout, _esYS, InfusionRate, cmt, neq, ind);
        }
        // Event ("jump") sensitivities -- the rate F*amt/dur is a solver-applied
        // forcing, so the sensitivity ODE misses d(rate)/dp = (amt/dur)*dF/dp
        // over the infusion.  Mirror it on each sensitivity compartment: the
        // start adds it with dF read at the start, the stop removes it.
        int _esNp = (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState &&
                     _esDense(neq) && dFEs != NULL) ?
          _rxEsNParam : 0;
        double *_esDRate = (_esNp > 0) ?
          (double*) calloc((size_t)_rxEsNState * _esNp, sizeof(double)) : NULL;
        if (_esDRate == NULL) _esNp = 0;
        int _esW = _infDurOnNs(); // every entry has this many sensitivities
        double _rateOn;
        if (tmp > 0) {
          if (_esNp > 0) {
            esInfDurStartDF(ind, id, cmt, xout, _esYS, _esDRate, _esNp);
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
            {
              ssFAtLag atLag(ind);
              dFEs(id, xout + ind->ssFOff, yp, _esDRate);
            }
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
        InfusionRate[cmt] += tmp;
        // Event ("jump") sensitivities -- infusion moving boundary from a modeled
        // lag.  alag(cmt) shifts the whole infusion window [tau1, tau2] by
        // d(alag)/dp (tau1 = t0 + alag, tau2 = tau1 + dur).  The forcing jumps by
        // +tmp (this InfusionRate change) at the boundary, so the sensitivity jumps
        // by [S] = -tmp*d(alag)/dp.  Covers both the start (tmp > 0) and stop
        // (tmp < 0) records of a fixed-rate/duration infusion.
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) && dLagEs != NULL) {
          int _ns = _rxEsNState, _np = _rxEsNParam;
          double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_eA != NULL) {
            rxEsLag(dLagEs, id, xout, yp, _eA);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
            }
            free(_eA);
          }
        }
        // second order at the switch (alag, and f() scaling the rate); the raw rate
        // tells a stop, as F*amt/dur is 0 when f() is (rxode2#2355)
        _esWindow2(id, xout, yp, InfusionRate, cmt, neq, _ES_WIN_DDUR, _esRawD < 0.0,
                   fabs(tmp), fabs(_esRawD), 0.0, _esDydtPreB,
                   (_esRawD < 0.0) ? _esInfDurStart(ind, xout) : _esInfDurStartF(ind, xout), ind);
        ind->esFIdx = 0;
        if (_esDydtPreB != NULL) free(_esDydtPreB);
      }
      ind->cacheME=0;
      break;
    case EVIDF_INF_RATE:
      // In this case bio-availability changes the duration, but the
      // rate remains constant.  rate = amt/dur
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
      tmp = getDoseIndex(ind, ind->idx);
      if (ind->idx >= 0 && getIi(ind, ind->ix[ind->idx]) < 0.0) {
        // an adjoint tangent copy of a fixed-rate window for an eta in f() (etTran marks it ii < 0): the input is the bolus f amt at the
        // stop, amt = rate * the table's duration, and nothing else; f() is read at the window's start record, as the source's is (#2523)
        if (tmp < 0.0) {
          int _fS = -1, _fE = -1, _fRec = ind->ix[ind->idx];
          double _fAmt = tmp;
          rx_solve *_fRx = (ind->rx ? ind->rx : &rx_global);
          rx_solving_options *_fOp = (ind->op ? ind->op : &op_global);
          handleInfusionGetStartOfInfusionIndex(&_fS, &_fE, &_fAmt, &_fRec, _fRx, _fOp, ind);
          if (_fS >= 0 && _fS < ind->ndoses && _fE >= 0 && _fE < ind->ndoses) {
            double _fDur = getAllTimes(ind, ind->idose[_fE]) - getAllTimes(ind, ind->idose[_fS]);
            int _fOn = ind->idose[_fS], _fIdx = ind->idx;
            ind->idx = getSortedPosition(ind, _fOn);
            yp[cmt] += getAmtAtRecord(ind, _fOn, -tmp * _fDur, yp);
            ind->idx = _fIdx;
          }
        }
        ind->cacheME = 0;
        break;
      }
      if (tmp > 0) {
        ind->curDose = tmp;
        ind->curDoseS[cmt] = ind->curDose;
      }
      // if (!ind->doSS) {
      //   REprintf("infusion dose[cmt:%d] at %f is %f ind->ixds: %d\n",
      //            cmt, xout, tmp, ind->ixds);
      // }
      // the state its stop reads the f() tables at (rxode2#2890)
      if (tmp > 0 && ind->idx >= 0 && _esOn() && _rxEsNParam > 0 && cmt < _rxEsNState &&
          _esDense(neq) && dFEs != NULL) {
        double *_esYS = _esOnYRemember(ind, yp, neq);
        if (_esYS != yp) _esOnYTotal(id, xout, xout, _esYS, InfusionRate, cmt, neq, ind);
      }
      {
      double *_esDydtPreB = _esInfusionDydtPre(id, xout, yp, neq, InfusionRate, ind);
      double _esWinA = 0.0; // `a` of _esWindow2(): raw duration when f() moves the stop
      double _esTF = xout; // when f() was read (the raw start, for that stop)
      // a steady-state modeled rate()/dur() stop re-expressed as this record
      // closes its window as that kind (removing its second-order forcing)
      int _esWinK = _ES_WIN_DRATE;
      double _esWinAf = 0.0;
      // load the armed ss dose that pushed this record (_esSSStore() below)
      int _esMine = _esOn() ? _esSSSelect(ind) : 0;
      double *_esYSS = _esMine ? _esSSY(ind, yp, neq) : yp;
      // f() of its window is read at that dose's record, too
      if (_esMine && _esSSRec >= 0 && (_esSSDDurOffCmt == cmt || _esSSFOffCmt == cmt ||
                                       _esSSDurOffCmt == cmt || _esSSRateOffCmt == cmt)) {
        ind->esFIdx = getSortedPosition(ind, _esSSRec) + 1;
      }
      // A fixed-rate extra stop ending a steady-state fixed-duration infusion
      // carries the rate its start added; when no armed dose claims it, it also
      // removes the f() sensitivity forcing that start added (rxode2#1568).
      if (tmp < 0.0 && ind->idx < 0 && ind->infDurOnN > 0 && !_esMine) {
        int _ns = _infDurOnNs();
        double *_esB = (_ns > 0) ? (double*) calloc((size_t)_ns, sizeof(double)) : NULL;
        if (popInfDurOnSS(ind, cmt, -tmp, _esB, _ns) &&
            _esB != NULL && cmt < _rxEsNState && _rxEsNState * (1 + _ns) <= neq) {
          for (int _p = 0; _p < _ns; _p++) {
            InfusionRate[_rxEsNState + _p * _rxEsNState + cmt] -= _esB[_p];
          }
        }
        if (_esB != NULL) free(_esB);
      }
      InfusionRate[cmt] += tmp;
      // Infusion moving boundary from a modeled lag (see EVIDF_INF_DUR above):
      // [S] = -tmp*d(alag)/dp at each start/stop record.
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq) && dLagEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double *_eA = (double*) calloc((size_t)_ns * _np, sizeof(double));
        if (_eA != NULL) {
          rxEsLag(dLagEs, id, xout, yp, _eA);
          for (int _p = 0; _p < _np; _p++) {
            yp[_ns + _p * _ns + cmt] += -tmp * _eA[cmt * _np + _p];
          }
          free(_eA);
        }
      }
      // Infusion stop moved by f() (rxode2#1676): f() scales the amount, so the
      // stop is t0 + lag + f*dur (handleInfusionItem(), f read at the raw start
      // t0).  The forcing drops by rate = -tmp there, so the sensitivity jumps by
      // rate*d(tstop)/dp = rate*dur*dF/dp.
      if (tmp < 0.0 && ind->idx >= 0 && dFEs != NULL && _esOn() &&
          _rxEsNParam > 0 && cmt < _rxEsNState &&
          _esDense(neq) &&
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
          _esWinA = _esDur;
          _esTF = _esT0;
          // f() as handleInfusionItem() read it, at the start's record (here
          // and in the window below)
          ind->esFRec = ind->idose[_esStart] + 1;
          ind->esFIdx = getSortedPosition(ind, ind->idose[_esStart]) + 1;
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esFB != NULL) {
            _esFStart fStart = _esFStartIn(ind);
            dFEs(id, _esT0, _esOnYRec(ind, ind->esFRec - 1, yp, neq), _esFB);
            _esFStartOut(ind, fStart);
            for (int _p = 0; _p < _np; _p++) {
              yp[_ns + _p * _ns + cmt] += -tmp * _esDur * _esFB[cmt * _np + _p];
            }
            free(_esFB);
          }
        }
      }
      // Pushed windows of a steady-state infusion (lagged starts, overlap): each start
      // adds and each stop removes the window's forcing d(rate)/dp (_esSSForce()); a
      // fixed duration's stop also closes its second-order window as a fixed duration.
      if (_esMine && _esOn() && _rxEsNParam > 0 && cmt < _rxEsNState &&
          _esDense(neq) &&
          (_esSSDDurOffCmt == cmt || _esSSDurOffCmt == cmt || _esSSRateOffCmt == cmt)) {
        // a pushed fixed-duration window with f() = 0 starts at +0 and stops at -0
        if (tmp > 0.0 || (tmp == 0.0 && copysign(1.0, tmp) > 0.0)) {
          _esSSForce(ind, id, cmt, tmp, xout, _esYSS, InfusionRate, 1.0);
          // second order opens the window as the kind it is
          if (_esSSDDurOffCmt == cmt) {
            _esWinK = _ES_WIN_DDUR;
            _esWinA = _esSSAmt;
            _esTF = _esSSFT0;
          } else {
            _esWinK = _esSSDurOffCmt == cmt ? _ES_WIN_MDUR : _ES_WIN_MRATE;
            _esWinA = _esSSAmt;
            _esWinAf = _esSSAmt * _esSSF;
            _esTF = _esSSFT0;
          }
        } else if (_esSSDDurOffCmt == cmt) {
          _esSSForce(ind, id, cmt, -tmp, xout, _esYSS, InfusionRate, -1.0);
          _esWinK = _ES_WIN_DDUR;
          _esWinA = _esSSAmt;
          _esTF = _esSSFT0;
          _esSSOffDone(&_esSSDDurOffCmt);
        }
      }
      // Fixed-rate ss infusion re-expressed by solveSSinf: the stop-moved-by-F
      // jump above skips ss (no paired start record), so apply it from the
      // handleSS marker: [S] = rate*D*dF/dp with D = amt/rate read at the start.
      if (_esSSFOffCmt == cmt && tmp < 0.0 && _esMine && _esOn() && _rxEsNParam > 0 &&
          cmt < _rxEsNState && _esDense(neq) && _esSSdF != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        // dF/dp where handleSS read F (time t0, the ss state)
        for (int _p = 0; _p < _np; _p++) {
          yp[_ns + _p * _ns + cmt] += -tmp * _esSSFDur * _esSSdF[_p];
        }
        _esWinA = _esSSFDur;
        _esTF = _esSSFT0;
        _esSSOffDone(&_esSSFOffCmt);
      }
      // Forward eventSens fix (modeled dur() STEADY STATE): solveSSinf re-expresses
      // a modeled dur ss infusion as this fixed-rate INF_RATE window, so the
      // MODEL_DUR_OFF sens handling (forcing removal + moving-boundary jump
      // [S] = rate*d(dur)/dp, rate = -tmp) is otherwise skipped -- leaving the
      // sensitivity forcing on and no boundary jump.  When handleSS armed the
      // marker for this cmt (only under _esOn()), run that logic here at the
      // OFF (tmp < 0, or -0 with f() = 0) exactly as EVIDF_MODEL_DUR_OFF would.
      if (_esSSDurOffCmt == cmt && copysign(1.0, tmp) < 0.0 && _esMine && _esOn() && _rxEsNParam > 0 &&
          cmt < _rxEsNState && _esDense(neq) &&
          dDurEs != NULL && durEsFn != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double _esAmt = _esSSAmt;
        esSSArmedRead armed(ind);
        double _esDur = durEsFn(id, cmt, _esAmt, _esSSFT0, _esYSS);
        if (_esDur != 0.0) {
          double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          double *_esFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
          if (_esB != NULL && _esFB != NULL) {
            dDurEs(id, _esSSFT0, _esYSS, _esB);
            _esSSLoadFB(cmt, _esFB);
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
        _esWinK = _ES_WIN_MDUR;
        _esWinA = _esAmt;
        _esWinAf = _esAmt * _esSSF;
        _esTF = _esSSFT0;
        _esSSOffDone(&_esSSDurOffCmt);   // once per re-expressed ss off
      }
      // Same fix for a modeled RATE() ss infusion re-expressed as fixed-rate: run
      // the MODEL_RATE_OFF sens logic (forcing removal + moving-boundary jump
      // [S] = amt*dF - (F*amt/rate)*d(rate)/dp, rate = -tmp) at this OFF.
      if (_esSSRateOffCmt == cmt && tmp < 0.0 && _esMine && _esOn() && _rxEsNParam > 0 &&
          cmt < _rxEsNState && _esDense(neq) && dRateEs != NULL) {
        int _ns = _rxEsNState, _np = _rxEsNParam;
        double _rrate = -tmp;
        double _amt0 = _esSSAmt;
        double _amtEff = _amt0 * _esSSF;
        double *_esB = (double*) calloc((size_t)_ns * _np, sizeof(double));
        double *_esFB = (dFEs != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        if (_esFB != NULL) _esSSLoadFB(cmt, _esFB);
        if (_esB != NULL && _rrate != 0.0) {
          esSSArmedRead armed(ind);
          dRateEs(id, _esSSFT0, _esYSS, _esB);
          for (int _p = 0; _p < _np; _p++) {
            InfusionRate[_ns + _p * _ns + cmt] -= _esB[cmt * _np + _p];
            double _jmp = -(_amtEff / _rrate) * _esB[cmt * _np + _p];
            if (_esFB != NULL) _jmp += _amt0 * _esFB[cmt * _np + _p];
            yp[_ns + _p * _ns + cmt] += _jmp;
          }
        }
        if (_esB != NULL) free(_esB);
        if (_esFB != NULL) free(_esFB);
        _esWinK = _ES_WIN_MRATE;
        _esWinA = _amt0;
        _esWinAf = _amtEff;
        _esTF = _esSSFT0;
        _esSSOffDone(&_esSSRateOffCmt);
      }
      // second order at the switch (alag, and f() moving the stop)
      // a -0 stop (f() = 0 fixed duration) closes its window too
      _esWindow2(id, xout, yp, InfusionRate, cmt, neq, _esWinK, copysign(1.0, tmp) < 0.0,
                 fabs(tmp), _esWinA, _esWinAf, _esDydtPreB, _esTF, ind);
      if (_esMine) _esSSStore();
      ind->esFRec = 0;
      ind->esFIdx = 0;
      if (_esDydtPreB != NULL) free(_esDydtPreB);
      }
      ind->cacheME=0;
      break;
    case EVIDF_REPLACE: // replace
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
      _esPrunedJump(yp, InfusionRate, NULL, cmt, (neq < op->neq) ? neq : op->neq, 0, 0.0);
      // Event ("jump") sensitivities -- replacement (plan Section 0, Table 1).
      // The replaced state is set to xi = F*amt, so its sensitivity wrt p is
      // reset to amt*dF/dp (0 without a modeled F).  Done BEFORE the physical
      // replace so the pre-event state is still available.  Sens compartment
      // for (state k, param p) = nState + p*nState + k.
      if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq)) {
        int _ns = _rxEsNState;
        int _np = _rxEsNParam;
        double _esRawAmt = getDoseIndex(ind, ind->idx);
        double *_esYPre = (double*) malloc((size_t)neq * sizeof(double));
        if (_esYPre != NULL) memcpy(_esYPre, yp, (size_t)neq * sizeof(double));
        double *_esY3 = _esEv3Any() ? _esEv3Copy(ind, yp, neq) : NULL; // ev3 pre-event
        double *_esDFB = (dFEs != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
        double *_esYF = _esDoseY(id, xout, yp, InfusionRate, cmt, neq, ind);
        if (_esDFB != NULL) dFEs(id, xout, _esYF != NULL ? _esYF : yp, _esDFB);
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
            _esNeed2(_ns, _np, _rxEsNParam2) <= neq) {
          int _np2 = _rxEsNParam2;
          for (int _i2 = 0; _i2 < _np; _i2++) {
            for (int _i3 = 0; _i3 < _np2; _i3++) {
              int _c2 = _esIdx2(_ns, _np, _np2, _i2, _i3, cmt);
              if (_c2 >= 0) yp[_c2] = 0.0;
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
          _esReplMult2(id, xout, yp, _esYPre, _esYF, cmt, _ns, _np, neq, 0.0, _esXi,
                       _esRawAmt, 0, 0, _esRow, ind);
          free(_esYPre);
        }
        if (_esRow != NULL) free(_esRow);
        // 3rd order (ev3)
        if (_esY3 != NULL) {
          _esEv3Bolus(id, xout, yp, _esY3, _esYF, InfusionRate, neq, cmt, _ES_EV3_REPL, _esRawAmt,
                      0.0, _esXi, -1, -1, ind);
          free(_esY3);
        }
        free(_esYF);
      }
      _linCmtSensKeep(yp, op, ind, cmt, 0.0);
      yp[cmt] = getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);     //dosing before obs
      break;
    case EVIDF_MULT: //multiply
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
      {
        double _esAlpha = getAmt(ind, id, cmt, getDoseIndex(ind, ind->idx), xout, yp);
        _esPrunedJump(yp, InfusionRate, NULL, cmt, (neq < op->neq) ? neq : op->neq, 1, _esAlpha);
        // Event ("jump") sensitivities -- multiplicative (plan Section 0,
        // Table 3).  The state is scaled by alpha, so each of its parameter
        // sensitivities is scaled by the same alpha.  Done BEFORE the physical
        // multiply so the pre-event state/sens are still available.
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq)) {
          int _ns = _rxEsNState;
          int _np = _rxEsNParam;
          double _esX1 = yp[cmt]; // pre-event state, before the *= alpha below
          double _esRawAmt = getDoseIndex(ind, ind->idx);
          double *_esYPre = (double*) malloc((size_t)neq * sizeof(double));
          if (_esYPre != NULL) memcpy(_esYPre, yp, (size_t)neq * sizeof(double));
          double *_esY3 = _esEv3Any() ? _esEv3Copy(ind, yp, neq) : NULL; // ev3 pre-event
          // alpha = F*amt: S^p_c+ = alpha*S^p_c- + x1*amt*dF/dp
          double *_esDFB = (dFEs != NULL) ? (double*) calloc((size_t)_ns * _np, sizeof(double)) : NULL;
          double *_esYF = _esDoseY(id, xout, yp, InfusionRate, cmt, neq, ind);
          if (_esDFB != NULL) dFEs(id, xout, _esYF != NULL ? _esYF : yp, _esDFB);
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
              _esNeed2(_ns, _np, _rxEsNParam2) <= neq) {
            int _np2 = _rxEsNParam2;
            for (int _i2 = 0; _i2 < _np; _i2++) {
              for (int _i3 = 0; _i3 < _np2; _i3++) {
                int _c2 = _esIdx2(_ns, _np, _np2, _i2, _i3, cmt);
                if (_c2 >= 0) yp[_c2] *= _esAlpha;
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
            _esReplMult2(id, xout, yp, _esYPre, _esYF, cmt, _ns, _np, neq, _esAlpha,
                         _esAlpha * _esX1, _esRawAmt, 1, 0, _esRow, ind);
            free(_esYPre);
          }
          if (_esRow != NULL) free(_esRow);
          // 3rd order (ev3)
          if (_esY3 != NULL) {
            _esEv3Bolus(id, xout, yp, _esY3, _esYF, InfusionRate, neq, cmt, _ES_EV3_MULT, _esRawAmt,
                        _esAlpha, _esAlpha * _esX1, -1, -1, ind);
            free(_esY3);
          }
          free(_esYF);
        }
        _linCmtSensKeep(yp, op, ind, cmt, _esAlpha);
        yp[cmt] *= _esAlpha;     //dosing before obs
      }
      break;
    case EVIDF_NORMAL:
      _esTurnOn(id, xout, yp, InfusionRate, cmt, neq, &_esOnDefer, ind, op);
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
        // saltation is exact (f(x-) - f(x+), _esDtauRow()).
        if (_esOn() && _rxEsNParam > 0 && cmt < _rxEsNState && _esDense(neq)) {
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
              _esNeed2(_ns, _np, _rxEsNParam2) <= neq) {
            _esGPre = _esRhsQ(id, xout, yp, _ns, _rxEsNParam2);
            _esGOverlay(id, xout, yp, _ns, _np, _rxEsNParam2, neq, cmt, _esGPre, ind);
          }
          double *_esY3 = _esEv3Any() ? _esEv3Copy(ind, yp, neq) : NULL; // ev3 pre-event
          // f()'s derivatives are read at the pre-event state, with the total
          // derivatives of a moved dose, which the rows below change (#2810)
          double *_esYF = _esDoseY(id, xout, yp, InfusionRate, cmt, neq, ind);
          // ddelta row (bioavailability)
          if (dFEs != NULL) {
            double *_dFB = (double*) calloc((size_t)_ns * _np, sizeof(double));
            if (_dFB != NULL) {
              dFEs(id, xout, _esYF != NULL ? _esYF : yp, _dFB);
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
              _esNeed2(_ns, _np, _rxEsNParam2) <= neq) {
            int _np2 = _rxEsNParam2;
            double *_d2FB = (double*) calloc((size_t)_ns * _np * _np2, sizeof(double));
            if (_d2FB != NULL) {
              d2FEs(id, xout, _esYF != NULL ? _esYF : yp, _d2FB);
              for (int _i2 = 0; _i2 < _np; _i2++) {
                for (int _i3 = 0; _i3 < _np2; _i3++) {
                  _esAdd2(yp, _ns, _np, _np2, _i2, _i3, cmt,
                          _esRawAmt * _d2FB[cmt * (_np * _np2) + _i2 * _np2 + _i3]);
                }
              }
              free(_d2FB);
            }
          }
          // dtau row (lag time), only if the lag is modeled.  Jacobian column
          // J[.,cmt] source depends on _rxEsUseCalcJac: matExp()/indLin()
          // models have no functional dydt() (the primal system is solved by
          // matrix-exponential propagation, not RHS evaluation, so dydt
          // rows are always zero for them) -- for those, read
          // the column from calc_jac instead (populated by rxSensMatExp()'s
          // explicit df/dy lines, sized/strided to the physical state count
          // to match how those lines are emitted). Ordinary ODE models take
          // it exactly from the sensitivity rows of dydt (_esJv(); calc_jac
          // is normally an empty stub for them).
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
            _ssAddSalt(_esSalt, _ssSalt, id, xout, yp, neq, ind);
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
              if (_esDFQL != NULL && dFQEs != NULL) dFQEs(id, xout, _esYF != NULL ? _esYF : yp, _esDFQL);
            }
            // matExp()/indLin() only: the full physical ns x ns Jacobian
            // (row-major, J[k][l] = _esFullJac[k*ns+l]), needed for the
            // Leibniz term's `sum_l J[k][l]*(S^p_l|post - S^p_l|pre)`.
            double *_esFullJac = NULL;
            if (_rxEsUseCalcJac && calcJacEs != NULL) {
              _esFullJac = (double*) calloc((size_t)_ns * _ns, sizeof(double));
              if (_esFullJac != NULL) {
                int _esNjF[2]; _esNjF[0] = neq; _esNjF[1] = id;
                calcJacEs(_esNjF, xout, yp, _esFullJac, (unsigned int) _ns);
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
                                  1.0, 0, _esGPre, _esDSaltDt, ind)) {
                  free(_esDSaltDt);
                  _esDSaltDt = NULL;
                }
              }
              // a stationary alag() still moves the dose at second order
              int _esAnyLag2 = _esLagMoves(_esDLagB2, _esD2LagB, cmt, _np, _np2, 1);
              for (int _p = 0; _p < _np; _p++) {
                double _esDLagP2 = _esDLagB2[cmt * _np + _p];
                if (!_esAnyLag2 && !_esAnyLagQ) continue;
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
                    if (_esIdx2(_ns, _np, _np2, _p, _q, _esK) < 0) continue;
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
                    _esAdd2(yp, _ns, _np, _np2, _p, _q, _esK, _esTerm);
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
          // 3rd order (ev3), before the 1st-order deferral below
          if (_esY3 != NULL) {
            _esEv3Bolus(id, xout, yp, _esY3, _esYF, InfusionRate, neq, cmt, _ES_EV3_ADD, _esRawAmt,
                        0.0, yp[cmt] + _esDelta, -1, -1, ind);
            free(_esY3);
          }
          // Now that the 2nd/3rd-order rows have read yp's post-jump 1st-order
          // block, defer the non-dosed 1st-order jump (coincident-time fix).
          _esMoveDeferredToPending(ind, yp, _esDeferBuf, _ns, _np, xout);
          if (_esDeferBuf != NULL) free(_esDeferBuf);
          if (_esDydtPre != NULL) free(_esDydtPre);
          if (_esSensPre != NULL) free(_esSensPre);
          if (_esSalt != NULL) free(_esSalt);
          free(_esYF);
          if (_esGPre != NULL) free(_esGPre);
          if (_esGPost != NULL) free(_esGPost);
        }
        yp[cmt] += _esDelta;     //dosing before obs
      }
		}
    if (_esOnDefer != NULL) {
      _esMoveDeferredToPending(ind, yp, _esOnDefer, _rxEsNState, _rxEsNParam, xout);
      free(_esOnDefer);
    }
		ind->ixds++;
		ind->solved = ind->idx;
    return 1;
	}
  return 0;
}

// Refuse the jump.  The solver acts on ind->err at the next record; at the
// subject's last record there is none, so the rows become NA and the solve
// is marked bad here, as badSolveExit() does.
static inline void _esMtRefuseBit(rx_solving_options_ind *ind, rx_solving_options *op, int bit) {
  rxErrSetExt(ind, bit);
  if (ind->idx < ind->n_all_times - 1) return;
  for (int j = rxEffNeq(ind, op) * ind->n_all_times; j--;) ind->solve[j] = NA_REAL;
#pragma omp atomic write
  op->badSolve = 1;
}

static inline void _esMtRefuse(rx_solving_options_ind *ind, rx_solving_options *op) {
  _esMtRefuseBit(ind, op, rxExtErrMtimeSens);
}

// The event sensitivities of a re-read (rxode2#1586), after modeledReread() of
// the infusion started by raw record `on` changed its rate from rOld (moved), or
// may have changed only its derivatives.  Between re-reads the sensitivities are
// forced with the derivatives of the rate in force; the amount delivered depends
// on the earlier rates and moves the end (_esRrEnd()).  A re-read at a dose
// (nonmem = TRUE) switches at that dose's lagged time.
struct esRereadT {
  int i, j, on, cmt, isRate, neq;
  double rOld, tNow;
};

// whether a change can be followed; the others stop the solve
static inline int _esRereadServed(rx_solve *rx, rx_solving_options_ind *ind, const esRereadT &r) {
  int wh, c, wh100, whI, wh0;
  getWh(getEvid(ind, r.on), &wh, &c, &wh100, &whI, &wh0);
  if (wh0 != EVID0_REGULAR) return 0;
  // nonmem = TRUE re-reads at doses too: another infusion's stop moves with its
  // own parameters
  int raw = ind->ix[r.i], evid = getEvid(ind, raw);
  if (!rx->nonmem || isObs(evid)) return 1;
  int cmt;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  return !(getDose(ind, raw) < 0 || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF);
}

// the orders followed and the dosing tables of one record: alag(), f() and
// rate()/dur() of the first and second order, and the third-order ones
struct esRrTab {
  int ns, np, np2, n3, nslot;
  std::vector<double> d; // L1, F1, Q1, L2, F2, Q2
  std::vector<int> qp;   // calcSens2 -> calcSens index
  _esEv3Tr tr;
  esRrTab() { tr.buf = tr.bufL = NULL; }
  ~esRrTab() { _esEv3Free(&tr); }
  double *first(int k) { return d.data() + (size_t)k * ns * np; }
  double *second(int k) { return d.data() + (size_t)3 * ns * np + (size_t)k * ns * np * np2; }
};

// the orders the window switches of this solve carry
static inline void _esRrOrders(esRrTab &t, int id, double xout, double *y, int neq) {
  t.ns = _rxEsNState; t.np = _rxEsNParam; t.np2 = 0; t.n3 = 0;
  int np2 = _rxEsNParam2;
  if (np2 > 0 && _esNeed2(t.ns, t.np, np2) <= neq && dLagJacEs != NULL &&
      (_rxEsUseCalcJac ? calcJacEs != NULL : dydtEs != NULL)) {
    double *map = _esRhsQ(id, xout, y, t.ns, np2);
    if (map != NULL) {
      t.np2 = np2;
      rxMemResize(fixed, t.qp, np2);
      for (int q = 0; q < np2; q++) t.qp[q] = _esQToP(map, t.ns, t.np, np2, q);
      free(map);
    }
  }
  if (t.np2 > 0 && _esEv3On()) t.n3 = _rxEsNParam3;
  t.nslot = t.np * (1 + t.np2) + t.n3;
  rxMemAssign(fixed, t.d, (size_t)3 * t.ns * t.np * (1 + t.np2), 0.0);
}

// fill the tables as the record at sorted position pos reads them at time tm (a
// table writes only the rows that are not zero); kinds: 1 alag(), 2 f(), 4 rate()/dur()
static inline void _esRrRead(rx_solving_options_ind *ind, const esRereadT &r, esRrTab &t, int pos,
                             double tm, double *y, int kinds) {
  int id = ind->id;
  std::fill(t.d.begin(), t.d.end(), 0.0);
  _esEv3Free(&t.tr);
  if ((kinds & 1) && dLagEs != NULL) {
    ES_AT_POS(ind, pos, rxEsLag(dLagEs, id, tm, y, t.first(0)));
    if (t.np2 > 0 && d2LagEs != NULL) { ES_AT_POS(ind, pos, rxEsLag(d2LagEs, id, tm, y, t.second(0))); }
  }
  if (kinds & 2) {   // f() at the record the solve reads it (getAmtAtRecord())
    rxReadAt at(ind);
    at.dose(ind->ix[pos]);
    if (dFEs != NULL) { ES_AT_POS(ind, pos, dFEs(id, tm, y, t.first(1))); }
    if (t.np2 > 0 && d2FEs != NULL) { ES_AT_POS(ind, pos, d2FEs(id, tm, y, t.second(1))); }
  }
  if (kinds & 4) {
    ES_AT_POS(ind, pos, _esEv3WinQTables(r.isRate ? 2 : 3, id, tm, y, t.first(2), t.second(2)));
  }
  if (t.n3 > 0) {
    ES_AT_POS(ind, pos, _esEv3Load(&t.tr, id, tm, y, r.neq));
  }
}

// the jet of table `kind` (0 alag(), 1 f(), 2 rate()/dur()) of compartment c in slot s
static inline void _esRrSlot(const esRereadT &r, esRrTab &t, int kind, int s, int c, double *v) {
  int np = t.np, np2 = t.np2;
  for (int m = 0; m < 8; m++) v[m] = 0.0;
  if (s < np) {
    v[1] = t.first(kind)[c * np + s];
  } else if (s < np * (1 + np2)) {
    int p = (s - np) / np2, q = (s - np) % np2, qp = t.qp[q];
    if (qp < 0) return;
    v[1] = t.first(kind)[c * np + p];
    v[2] = t.first(kind)[c * np + qp];
    v[3] = t.second(kind)[((size_t)c * np + p) * np2 + q];
  } else if (t.tr.buf != NULL) {
    int s3 = s - np * (1 + np2), K = kind == 0 ? 1 : (kind == 1 ? 0 : (r.isRate ? 2 : 3));
    _esEv3Q(&t.tr, _esEv3Sl(&t.tr, s3), s3, c, t.first(kind), t.second(kind),
            kind == 0 ? t.tr.bufL : t.tr.buf, K, v);
  }
}

// the entry of the infusion started by r.on: what its start applied
static inline std::vector<double> _esRereadInit(rx_solving_options_ind *ind, const esRereadT &r,
                                                esRrTab &t, double *yp) {
  int cmt = r.cmt, posOn = getSortedPosition(ind, r.on);
  double *yOn = _esOnY(ind, posOn, yp, r.neq);
  double tOn = getAllTimes(ind, r.on), amt = getDose(ind, r.on), dur = 0.0;
  size_t len = _ES_RR_KEY + (size_t)t.nslot * _ES_RR_N * 8;
  std::vector<double> ev(len, 0.0);
  double *e = ev.data();
  e[0] = (double)ind->id; e[1] = _esOnSetup(ind); e[2] = (double)r.on;
  e[3] = ind->timeThread[r.on]; e[4] = (double)len;
  // alag() and f() as the start read them: its record type and dose history
  // (f() at another record's type would move with alag())
  int fIdx = ind->esFIdx;
  ind->esFIdx = posOn + 1;
  _esFStart fStart = _esFStartIn(ind);
  _esRrRead(ind, r, t, posOn, tOn, yOn, 7);
  if (!r.isRate) { ES_AT_POS(ind, posOn, dur = durEsFn(ind->id, cmt, amt, tOn, yOn)); }
  _esFStartOut(ind, fStart);
  ind->esFIdx = fIdx;
  for (int s = 0; s < t.nslot; s++) {
    double *A = _esRrJet(e, s, _ES_RR_A), *tau = _esRrJet(e, s, _ES_RR_TAU);
    double *R = _esRrJet(e, s, _ES_RR_R), *Q = _esRrJet(e, s, _ES_RR_Q);
    _esRrSlot(r, t, 0, s, cmt, tau);
    _esRrSlot(r, t, 1, s, cmt, A);
    _esRrSlot(r, t, 2, s, cmt, Q);
    for (int m = 1; m < 8; m++) {
      A[m] *= amt;
      _esRrJet(e, s, _ES_RR_T)[m] = tau[m];
    }
    Q[0] = r.isRate ? r.rOld : dur;
    if (r.isRate) {
      std::copy(Q, Q + 8, R);
    } else {
      A[0] = r.rOld * dur;
      _esJetDiv(A, Q, R);
    }
  }
  return ev;
}

// whether the rate() or dur() the record at r.j gives differs in any derivative
static inline int _esRereadDiffers(const esRereadT &r, esRrTab &t, double *e) {
  double now[8];
  for (int s = 0; s < t.nslot; s++) {
    _esRrSlot(r, t, 2, s, r.cmt, now);
    if (!std::equal(now + 1, now + 8, _esRrJet(e, s, _ES_RR_Q) + 1)) return 1;
  }
  return 0;
}

// one slot of the entry across the switch at tk (value tNow): updates it and
// gives the change d of the rate in force
static inline void _esRrSwitch(rx_solving_options_ind *ind, const esRereadT &r, double *e, int s,
                               const double *now, const double *tk, double *d) {
  double rNew = -ind->dose[r.on + 1];   // 0: a new duration that ends it now
  double *R = _esRrJet(e, s, _ES_RR_R), *P = _esRrJet(e, s, _ES_RR_P), *T = _esRrJet(e, s, _ES_RR_T);
  double *Q = _esRrJet(e, s, _ES_RR_Q), Rn[8] = {0.0}, dt[8], add[8];
  dt[0] = r.tNow - e[3];
  for (int m = 1; m < 8; m++) dt[m] = tk[m] - T[m];
  _esJetMul(R, dt, add);
  for (int m = 1; m < 8; m++) {
    P[m] += add[m];
    T[m] = tk[m];
    Q[m] = now[m];
  }
  if (rNew > 0.0 && r.isRate) {
    std::copy(now, now + 8, Rn);
    Rn[0] = rNew;
  } else if (rNew > 0.0) {
    double left[8], w[8];
    w[0] = ind->all_times[r.on + 1] - r.tNow;
    left[0] = rNew * w[0];
    for (int m = 1; m < 8; m++) {
      w[m] = _esRrJet(e, s, _ES_RR_TAU)[m] + now[m] - tk[m];
      left[m] = _esRrJet(e, s, _ES_RR_A)[m] - P[m];
    }
    _esJetDiv(left, w, Rn);
  }
  d[0] = rNew - r.rOld;
  for (int m = 1; m < 8; m++) d[m] = Rn[m] - R[m];
  std::copy(Rn, Rn + 8, R);
}

// d(t) of the record that re-reads, per slot (8 per slot): the infusion's own
// start arrives at its alag()-shifted time; 0 when the switch does not move.  Any
// other record re-reads it at its data time, also a dose with alag() = 0.
// *dtsCmt is its compartment
static inline int _esRereadDts(rx_solving_options_ind *ind, const esRereadT &r, esRrTab &t,
                               double *y, std::vector<double> &tk, int *dtsCmt) {
  int raw = ind->ix[r.i], evid = getEvid(ind, raw), moved = 0;
  *dtsCmt = -1;
  if (dLagEs == NULL || isObs(evid) || raw != r.on) return 0;
  int wh, cmt, wh100, whI, wh0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (cmt < 0 || cmt >= t.ns) return 0;
  *dtsCmt = cmt;
  _esRrRead(ind, r, t, r.i, getAllTimes(ind, raw), y, 1);
  for (int s = 0; s < t.nslot; s++) {
    _esRrSlot(r, t, 0, s, cmt, &tk[(size_t)8 * s]);
    for (int m = 1; m < 8; m++) moved |= tk[(size_t)8 * s + m] != 0.0;
  }
  return moved;
}

// the second-order rows of the switch: forcing, and where the switch moves the
// jumps with their Leibniz term
static inline void _esRrSecond(int id, const esRereadT &r, esRrTab &t, double *yp, double *IR,
                               const double *d, const double *tk, int moved, double *pre) {
  int ns = t.ns, np = t.np, np2 = t.np2, cmt = r.cmt, nj[2] = {r.neq, id};
  std::vector<double> post(r.neq, 0.0), jac((size_t)ns * ns, 0.0);
  if (moved && _rxEsUseCalcJac) calcJacEs(nj, r.tNow, yp, jac.data(), (unsigned int)ns);
  else if (moved) _esDydt(nj, r.tNow, yp, post.data());
  for (int p = 0; p < np; p++) {
    for (int q = 0; q < np2; q++) {
      if (t.qp[q] < 0) continue;
      size_t s = (size_t)8 * (np + p * np2 + q);
      const double *ds = d + s, *ts = tk + s;
      if (moved && pre != NULL) {
        _esWin2Leibniz(yp, np, np2, q, ns, p, cmt, ts[2], ds[1], jac.data(), post.data(), pre);
      }
      int c2 = _esIdx2(ns, np, np2, p, q, cmt);
      if (c2 < 0) continue;
      yp[c2] += -(ds[2] * ts[1] + ds[0] * ts[3]);
      IR[c2] += ds[3];
    }
  }
}

// the third-order rows of the switch (as _esEv3Win())
static inline void _esRrThird(rx_solving_options_ind *ind, const esRereadT &r, esRrTab &t, double *yp,
                              double *IR, const double *d, const double *tk, int moved, double *pre) {
  size_t first = (size_t)8 * t.np * (1 + t.np2);
  _esRrRead(ind, r, t, r.j, ind->timeThread[ind->ix[r.j]], yp, 0);
  if (t.tr.buf == NULL) return;
  double *y1 = moved ? _esEv3Copy(ind, yp, r.neq) : NULL;
  std::vector<double> tau(tk + first, tk + first + (size_t)8 * t.n3), g((size_t)8 * t.n3, 0.0);
  for (int s = 0; s < t.n3; s++) {
    tau[(size_t)8 * s] = 0.0;
    IR[_esEv3C(&t.tr, _esEv3Sl(&t.tr, s), 7, r.cmt)] += d[first + 8 * s + 7];
  }
  if (y1 != NULL && pre != NULL) {
    _esEv3Jump(&t.tr, ind->id, r.tNow, yp, pre + r.neq, pre + 2 * r.neq, y1, IR, r.neq, r.cmt,
               _ES_EV3_NONE, tau.data(), g.data(), -1, -1, ind);
  }
  if (y1 != NULL) free(y1);
}

// apply the re-read to the entry `e`
static inline void _esRereadApply(rx_solving_options_ind *ind, const esRereadT &r, esRrTab &t,
                                  double *e, const std::vector<double> &now, double *yp,
                                  double *InfusionRate) {
  int ns = t.ns, np = t.np, cmt = r.cmt, id = ind->id, dtsCmt;
  std::vector<double> tk((size_t)8 * t.nslot, 0.0), d((size_t)8 * t.nslot, 0.0);
  std::vector<double> defer((size_t)ns * np, 0.0);
  int moved = _esRereadDts(ind, r, t, yp, tk, &dtsCmt);
  double *pre = (moved && t.np2 > 0) ?
    _esInfusionDydtPre(id, r.tNow, yp, r.neq, InfusionRate, ind) : NULL;
  // modeledReread() has already changed the rate: the third order's pre side reads the old one
  if (pre != NULL && t.n3 > 0) pre[2 * r.neq + cmt] += ind->dose[r.on + 1] + r.rOld;
  for (int s = 0; s < t.nslot; s++) {
    tk[(size_t)8 * s] = r.tNow;
    _esRrSwitch(ind, r, e, s, &now[(size_t)8 * s], &tk[(size_t)8 * s], &d[(size_t)8 * s]);
  }
  e[3] = r.tNow;
  for (int p = 0; p < np; p++) {
    int slot = ns + p * ns + cmt;
    InfusionRate[slot] += d[(size_t)8 * p + 1];
    if (dtsCmt >= 0) {   // the switch itself moves
      _esApplyJumpRecordNonDosed(yp, defer.data(), ns, slot, dtsCmt, cmt,
                                 -d[(size_t)8 * p] * tk[(size_t)8 * p + 1]);
    }
  }
  if (t.np2 > 0) _esRrSecond(id, r, t, yp, InfusionRate, d.data(), tk.data(), moved, pre);
  if (t.n3 > 0) _esRrThird(ind, r, t, yp, InfusionRate, d.data(), tk.data(), moved, pre);
  if (dtsCmt >= 0) _esMoveDeferredToPending(ind, yp, defer.data(), ns, np, r.tNow);
  if (pre != NULL) free(pre);
}

// whether the re-reading compartment has sensitivity states and tables
static inline int _esRereadHasSens(const esRereadT &r) {
  if (r.cmt >= _rxEsNState || !_esDense(r.neq)) return 0;
  return r.isRate ? dRateEs != NULL : (dDurEs != NULL && durEsFn != NULL);
}

static inline void _esRereadKeep(const std::vector<double> &e, long k) {
  std::vector<double> &v = _esRr();
  if (k >= 0) {
    std::copy(e.begin(), e.end(), v.begin() + k);
    return;
  }
  // another subject (or the same one set up again): the kept entries are stale
  if (!v.empty() && (v[0] != e[0] || v[1] != e[1])) v.clear();
  v.insert(v.end(), e.begin(), e.end());
}

// whether the record at r.j gives other derivatives of rate()/dur() than the
// dose's record does
static inline int _esRereadTablesDiffer(rx_solving_options_ind *ind, const esRereadT &r, double *yp) {
  esRrTab t;
  _esRrOrders(t, ind->id, r.tNow, yp, r.neq);
  int posOn = getSortedPosition(ind, r.on);
  std::vector<double> at((size_t)8 * t.nslot, 0.0);
  _esRrRead(ind, r, t, posOn, getAllTimes(ind, r.on), _esOnY(ind, posOn, yp, r.neq), 4);
  for (int s = 0; s < t.nslot; s++) _esRrSlot(r, t, 2, s, r.cmt, &at[(size_t)8 * s]);
  _esRrRead(ind, r, t, r.j, ind->timeThread[ind->ix[r.j]], yp, 4);
  double now[8];
  for (int s = 0; s < t.nslot; s++) {
    _esRrSlot(r, t, 2, s, r.cmt, now);
    if (!std::equal(now + 1, now + 8, &at[(size_t)8 * s + 1])) return 1;
  }
  return 0;
}

// The state rate()/dur() are read at: a copy with the deferred jumps; at the
// infusion's own start, which arrives at its alag()-shifted time tau(p), with the
// total derivatives of y(tau(p), p) under the rate in force before this re-read
// (_esOnYTotal()).  A copy to free.
static inline double *_esRereadY(rx_solving_options_ind *ind, const esRereadT &r,
                                 double *yp, double *InfusionRate) {
  double *y = _esEv3Copy(ind, yp, r.neq);
  if (y == NULL || ind->ix[r.i] != r.on) return y;
  double rate = InfusionRate[r.cmt];
  InfusionRate[r.cmt] += ind->dose[r.on + 1] + r.rOld;
  _esOnYTotal(ind->id, r.tNow, r.tNow, y, InfusionRate, r.cmt, r.neq, ind);
  InfusionRate[r.cmt] = rate;
  return y;
}

// While this lives, yp is the true state: the sensitivity jumps still deferred are in it, and none are pending
struct _esWithPending {
  rx_solving_options_ind *ind;
  double *yp;
  std::vector<double> p0;
  _esWithPending(rx_solving_options_ind *i, double *y, int neq) : ind(i), yp(y) {
    if (!ind->esHasPending || ind->esPendingJump == NULL) return;
    // (the buffer holds the ODE states only; neq may count the extra compartments too)
    neq = std::min(neq, rxEffNeq(ind, ind->op ? ind->op : &op_global));
    rxMemAssign(fixed, p0, ind->esPendingJump, ind->esPendingJump + neq);
    for (size_t k = _rxEsNState; k < p0.size(); k++) yp[k] += p0[k];
    ind->esHasPending = 0;
  }
  ~_esWithPending() {
    if (p0.empty()) return;
    for (size_t k = _rxEsNState; k < p0.size(); k++) yp[k] -= p0[k];
    ind->esHasPending = 1;
  }
};

// read the record at r.j and, when it changes the infusion, apply it
static inline int _esRereadFollow(rx_solve *rx, rx_solving_options_ind *ind, const esRereadT &r,
                                  int moved, double *yp, double *InfusionRate) {
  double *y = _esRereadY(ind, r, yp, InfusionRate);
  if (y == NULL) return 0;
  esRrTab t;
  _esRrOrders(t, ind->id, r.tNow, y, r.neq);
  long k = _esRrFind(ind, r.on);
  std::vector<double> e = k >= 0 ?
    std::vector<double>(_esRr().begin() + k, _esRr().begin() + k + (long)_esRr()[k + 4]) :
    _esRereadInit(ind, r, t, y);
  _esRrRead(ind, r, t, r.j, ind->timeThread[ind->ix[r.j]], y, 4);
  free(y);
  if (!moved && !_esRereadDiffers(r, t, e.data())) return 0;
  if (!_esRereadServed(rx, ind, r)) {
    _esMtRefuseBit(ind, ind->op ? ind->op : &op_global, rxExtErrEsReread);
    return 0;
  }
  std::vector<double> now((size_t)8 * t.nslot, 0.0);
  for (int s = 0; s < t.nslot; s++) _esRrSlot(r, t, 2, s, r.cmt, &now[(size_t)8 * s]);
  {
    _esWithPending due(ind, yp, r.neq);
    _esRereadApply(ind, r, t, e.data(), now, yp, InfusionRate);
  }
  _esRereadKeep(e, k);
  return 1;
}

// Follow the re-read: 1 when the sensitivities' forcing changed.  A case that
// cannot be served stops the solve only when the rate or a derivative differs.
static inline int _esReread(rx_solve *rx, rx_solving_options_ind *ind, const esRereadT &r,
                            int moved, double *yp, double *InfusionRate) {
  if (!_esOn() || _rxEsNParam <= 0) return 0;
  if (_esRereadHasSens(r)) return _esRereadFollow(rx, ind, r, moved, yp, InfusionRate);
  if (moved) _esMtRefuseBit(ind, ind->op ? ind->op : &op_global, rxExtErrEsReread);
  return 0;
}

// Moving mtime(): a right-hand side switching at tau_k(p) (t >= tsw) jumps
// the sensitivities there.  With D = f(tau-) - f(tau+) and R_p(S; -/+) the
// first-order rows of the full right-hand side on either side,
//   S^p  += D tau_p
//   S^pq += tau_q (R_p(S-; -) - R_p(S+; +)) + tau_p (R_q(S-; -) - R_q(S-; +))
//           + tau_p tau_q dD/dt + D tau_pq,
// dD/dt = (f_t + J f-)(-) - (f_t + J f-)(+), f_t the time derivative between
// switches (dMtEs) and J f- a difference of two first-order rows (linear in
// S).  -/+ evaluate at tau -/+ a few ulps.  Buffer layout: .rxEventSensCLines().
//
// D is the jump of the whole right-hand side, so another switch within the
// window would add its jump to tau_k's.  Records at the same time whose tau
// moves exactly as tau_k does (equal first and second derivatives: the same
// switch time written twice) are one switch: the first of them jumps once for
// all, over a window covering every one.  Any other switch there (a record
// that moves differently or not at all, or a switch that is not a record,
// flagged by dMtEs) fails the solve (rxExtErrMtimeSame): the jump of each
// cannot be told apart.  (A right-hand-side covariate stepping at tau is
// refused below.)
static inline int _esMtSameD(double a, double b) {
  double m = fabs(a) > fabs(b) ? fabs(a) : fabs(b);
  return fabs(a - b) <= 1e-10 * m;
}

// Switches k >= rx->nMtime are thresholds on the dose clock (`tad() > 1`,
// tau_k = tlast() + g): _esClockArm() pushes one event for each of their times.
// They all have the EVID below: which of them switch is read from the table when it
// arrives, so their number is not limited (a record's EVID 10 + k is, to 90 mtime()).
#define RX_ES_CLOCK_EVID 99

// Number of switches in the dMt table, 0 when this solve has none to jump at
static inline int _esMtN(rx_solving_options_ind *ind, int neq, double t, double *yp) {
  int ns = _rxEsNState, np = _rxEsNParam;
  if (!_esOn() || dMtEs == NULL || dydtEs == NULL || _rxEsUseCalcJac ||
      ns <= 0 || np <= 0 || ns * (1 + np) > neq || ind->inLhs) return 0;
  double q[2] = {2.0, 0.0};
  dMtEs(ind->id, t, yp, q + 1);
  return (int) q[1];
}

// First-order derivatives, second-order ones and times of nMt switches
static inline size_t _esMtTimeOff(int nMt) {
  size_t np = _rxEsNParam, np2 = _rxEsNParam2;
  return nMt * np * (1 + np2) + _rxEsNState + np2;
}

// Doubles of the dMt table with its leading slot
static inline size_t _esMtTabSize(const rx_solve *rx, int nMt) {
  return _esMtTimeOff(nMt) + 2 * (size_t)nMt + 2 + 2 * (size_t)rx->npars +
    (size_t)_rxEsNParam * _rxEsNParam2 * _rxEsNState;
}

// The dMt table at t: a dose-clock time is read on the model's clock and used on the solver's
static inline void _esMtTab(rx_solve *rx, rx_solving_options_ind *ind, int nMt, double t,
                            double *yp, double *b) {
  dMtEs(ind->id, t, yp, b);
  double *tau = b + _esMtTimeOff(nMt);
  for (int j = rx->nMtime; j < nMt; j++) tau[j] -= ind->curShift;
}

// The first switch without a record of its own.  In a steady-state cycle, which runs from 0 to ii, no mtime() has one
// either: `t > p` switches there in every cycle.
static inline int _esClockFrom(const rx_solve *rx, const rx_solving_options_ind *ind) {
  return ind->doSS ? 0 : rx->nMtime;
}

// The table of the switches at t, with a leading slot as _esMtJump()'s; false when each has a record
static inline bool _esClockTab(rx_solve *rx, rx_solving_options_ind *ind, int neq, double t,
                               double *yp, std::vector<double> &b, int *nMt) {
  *nMt = _esMtN(ind, neq, t, yp);
  if (*nMt <= _esClockFrom(rx, ind)) return false;
  rxMemAssign(fixed, b, _esMtTabSize(rx, *nMt), 0.0);
  b[0] = ind->idx < 0 ? 1.0 : 0.0;
  _esMtTab(rx, ind, *nMt, t, yp, b.data() + 1);
  return true;
}

// Whether the right-hand side reads a covariate that varies between records (`reads`: the flags of the dMt
// table): its dc/dt is not in f_t
static inline int _esMtReadsSlope(const rx_solving_options *op, const double *reads, int npar) {
  for (int c = 0; op->do_par_cov && c < op->ncov; c++) {
    const int pj = op->par_cov[c] - 1;
    if (pj >= 0 && pj < npar && _esCovSlopes(op, c) && reads[pj] != 0.0) return 1;
  }
  return 0;
}

// d/dt of the physical right-hand side at t along dy/dt = v (ns), between the switches: f_t of the dMt table + J v.
// 0 (out untouched) when the model has no table that holds all of it.
static inline int _esMtDt(int id, double t, double *y, int neq, const double *v, double *out,
                          rx_solving_options_ind *ind) {
  const int nMt = _esMtN(ind, neq, t, y), np = _rxEsNParam;
  if (nMt <= 0 || _rxEsNParam2 <= 0) return 0;
  std::vector<double> b, jv;
  const rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  rxMemAssign(fixed, b, _esMtTabSize(rx, nMt), 0.0);
  rxMemAssign(fixed, jv, _rxEsNState, 0.0);
  if (!_esJv(id, t, y, _rxEsNState, neq, v, jv.data(), NULL, ind)) return 0;
  b[0] = 1.0;
  {
    // with the covariates that J v has just read there
    const int in = ind->_update_par_ptr_in;
    ind->_update_par_ptr_in = 1;
    rxDoseClockScope side(ind, t);
    dMtEs(id, t, y, b.data() + 1);
    ind->_update_par_ptr_in = in;
  }
  const double *ft = b.data() + 1 + (size_t)nMt * np * (1 + _rxEsNParam2);
  const double *reads = b.data() + 1 + _esMtTimeOff(nMt) + nMt + 1 + (size_t)np * _rxEsNParam2 * _rxEsNState;
  if (_esMtReadsSlope(ind->op ? ind->op : &op_global, reads, rx->npars)) return 0;
  for (int k = 0; k < _rxEsNState; k++) out[k] = ft[k] + jv[k];
  return 1;
}

// Whether switch k of the table b moves with a parameter
static inline int _esMtMoves(const double *b, int k, int nMt) {
  size_t np = _rxEsNParam, n2 = np * _rxEsNParam2, o2 = nMt * np;
  for (size_t p = k * np; p < (k + 1) * np; p++) if (b[p] != 0.0) return 1;
  // tau may be stationary in p (tau_p = 0) and still curve (tau_pq != 0)
  for (size_t r = o2 + k * n2; r < o2 + (k + 1) * n2; r++) if (b[r] != 0.0) return 1;
  return 0;
}

// Two times that are one switch time (computed in different ways, or before and after it moved with a dose)
static inline int _esClockSame(double a, double b) {
  return fabs(a - b) <= 1e-10 * std::max(1.0, fabs(b));
}

// In a steady-state cycle: the first time in [xp, xout) that a switch has, past the
// time `done` whose switches have jumped; xout when there is none
static inline double _esClockNext(rx_solve *rx, rx_solving_options_ind *ind, int neq, double xp,
                                  double xout, double done, double *yp) {
  std::vector<double> b;
  int nMt;
  if (!_esClockTab(rx, ind, neq, xp, yp, b, &nMt)) return xout;
  const double *tab = b.data() + 1, *tau = tab + _esMtTimeOff(nMt);
  double next = xout;
  for (int k = _esClockFrom(rx, ind); k < nMt; k++) {
    if (!_esMtMoves(tab, k, nMt) || !(tau[k] < next) || isSameTime(tau[k], xout)) continue;
    // (the jumps at `done` were those of every switch within _esClockSame() of it)
    if (tau[k] <= done || (R_FINITE(done) && _esClockSame(tau[k], done))) continue;
    if (tau[k] < xp && !isSameTime(tau[k], xp)) continue;
    next = tau[k];
  }
  return next;
}

extern "C" void updateExtraDoseGlobals(rx_solving_options_ind* ind); // rxData.cpp: the pool may have moved

// Whether an event for a switch at t is pending; a steady-state dose or a reset cancels the pushed ones
static inline int _esClockPushed(rx_solving_options_ind *ind, double t) {
  for (int j = 0; j < ind->extraDoseN[0]; j++) {
    if (ind->extraDoseEvid[j] == RX_ES_CLOCK_EVID && _esClockSame(ind->extraDoseTime[j], t) &&
        !isIgnoredExtraDose(ind, j)) return 1;
  }
  return 0;
}

// Whether a covariate that a switch time reads (`reads`: the flags of the dMt table) changes within the subject:
// tau and its derivatives then depend on where they are read
static inline int _esMtCovVaries(const rx_solving_options *op, const rx_solving_options_ind *ind,
                                 const double *reads, int npar) {
  for (int c = 0; op->do_par_cov && ind->cov_ptr != NULL && c < op->ncov; c++) {
    const int pj = op->par_cov[c] - 1;
    if (pj < 0 || pj >= npar || reads[pj] == 0.0) continue;
    const double *y = ind->cov_ptr + (size_t)ind->n_all_times_orig * c;
    double v0 = NA_REAL;
    for (int r = 0; r < ind->n_all_times_orig; r++) {
      if (ISNAN(y[r])) continue;
      if (ISNAN(v0)) v0 = y[r];
      else if (y[r] != v0) return 1;
    }
  }
  return 0;
}

// While this lives, the right-hand side reads the parameters put() last
struct _esCovHold {
  rx_solving_options_ind *ind;
  int in;
  std::vector<double> was;
  _esCovHold(rx_solving_options_ind *i, int npar) : ind(i), in(i->_update_par_ptr_in) {
    rxMemAssign(fixed, was, ind->par_ptr, ind->par_ptr + npar);
  }
  void put(const std::vector<double> &par) {
    std::copy(par.begin(), par.end(), ind->par_ptr);
    ind->_update_par_ptr_in = 1;
  }
  ~_esCovHold() {
    std::copy(was.begin(), was.end(), ind->par_ptr);
    ind->_update_par_ptr_in = in;
  }
};

// Whether a switch on the dose clock moves (`b`: the table at t) at the covariates of t or of any record: one that
// multiplies a parameter may be 0 now (`tad() > 1 + p*c`)
static inline int _esClockMovesAny(rx_solve *rx, rx_solving_options_ind *ind, int nMt, double t, double *yp,
                                   const std::vector<double> &b) {
  const rx_solving_options *op = rx->op;
  std::vector<double> now = b, par;
  rxMemAssign(fixed, par, ind->par_ptr, ind->par_ptr + rx->npars);
  _esCovHold hold(ind, rx->npars);
  for (int r = -1; r < ind->n_all_times_orig; r++) {
    for (int c = 0; r >= 0 && c < op->ncov; c++) {
      const double v = ind->cov_ptr[(size_t)ind->n_all_times_orig * c + r];
      if (op->par_cov[c] && !ISNAN(v)) par[op->par_cov[c] - 1] = v;
    }
    if (r >= 0) {
      hold.put(par);
      rxMemAssign(fixed, now, b.size(), 0.0);
      now[0] = 1.0;
      _esMtTab(rx, ind, nMt, t, yp, now.data() + 1);
    }
    for (int k = rx->nMtime; k < nMt; k++) {
      if (!ISNAN(now[1 + _esMtTimeOff(nMt) + k]) && _esMtMoves(now.data() + 1, k, nMt)) return 1;
    }
  }
  return 0;
}

// At t, after what sets the dose clock or cancels the pushed events (the first record, a dose, a reset): pushes the
// event of every dose-clock switch still to come
static inline void _esClockArm(rx_solve *rx, rx_solving_options_ind *ind, int neq, double t, double *yp) {
  std::vector<double> b;
  int nMt;
  if (ind->doSS || !_esClockTab(rx, ind, neq, t, yp, b, &nMt)) return;
  const double *tab = b.data() + 1, *tau = tab + _esMtTimeOff(nMt);
  const double *mtReads = tau + nMt + 1 + (size_t)_rxEsNParam * _rxEsNParam2 * _rxEsNState + rx->npars;
  // a covariate that changes may move a switch past its event, where _esMtJump() would not see it
  if (_esMtCovVaries(rx->op, ind, mtReads, rx->npars) && _esClockMovesAny(rx, ind, nMt, t, yp, b)) {
    _esMtRefuse(ind, rx->op);
    return;
  }
  for (int k = rx->nMtime; k < nMt; k++) {
    if (tau[k] > t && !isSameTime(tau[k], t) && _esMtMoves(tab, k, nMt) && !_esClockPushed(ind, tau[k])) {
      pushDosingEvent(tau[k], 0.0, RX_ES_CLOCK_EVID, ind);
      updateExtraDoseGlobals(ind);
    }
  }
}

// Whether a dose, stop or reset is still to be given at t.  A switch at the same time comes after it: a dose that
// restarts the clock takes the switch away (`tad() > 24` with doses 24 apart), a stop reads the clock from the left.
static inline int _esClockWaits(rx_solving_options_ind *ind, double t) {
  for (int j = ind->idx < 0 ? 0 : ind->idx + 1; j < ind->n_all_times; j++) {
    int raw = ind->ix[j];
    if (isSameTime(ind->timeThread[raw], t) && isDose(getEvid(ind, raw))) return 1;
  }
  for (int q = ind->idx < 0 ? ind->idxExtra + 1 : ind->idxExtra; q < ind->extraDoseN[0]; q++) {
    int j = ind->extraDoseTimeIdx[q];
    if (isSameTime(ind->extraDoseTime[j], t) && isDose(ind->extraDoseEvid[j]) && !isIgnoredExtraDose(ind, j)) return 1;
  }
  return 0;
}

static inline void _esMtJump(rx_solve *rx, rx_solving_options_ind *ind, int id,
                             int neq, double *yp, double xout, int k) {
  int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2, nMt = _esMtN(ind, neq, xout, yp);
  if (k < 0 || k >= nMt) return;
  _esWithPending due(ind, yp, neq);
  int npar = rx->npars;
  size_t o2 = (size_t)nMt * np, o3 = o2 + (size_t)nMt * np * np2, o4 = o3 + ns,
    o5 = o4 + np2, o6 = o5 + nMt, o7 = o6 + 1, o8 = o7 + (size_t)np * np2 * ns,
    o9 = o8 + npar, o10 = o9 + npar, nb = o10 + nMt;
  rx_solving_options *op = rx->op;
  int ncov = op->do_par_cov ? op->ncov : 0;
  // each buffer has a leading slot read by dMt as _dMtSave[-1]: 0 at the
  // record (its own covariates), 1 beside tau (the covariates at __t)
  double *b0 = (double*) rxMemCalloc(fixed, 3 * (nb + 1) + 6 * (size_t)neq + ncov, sizeof(double));
  if (b0 == NULL) return;
  double *b = b0 + 1, *bM = b + nb + 1, *bP = bM + nb + 1, *rM = bP + nb, *rP = rM + neq,
    *rPp = rP + neq, *yPre = rPp + neq, *a1 = yPre + neq, *a0 = a1 + neq, *cM = a0 + neq;
  for (int q = 0; q < np2; q++) b[o4 + q] = -1.0;
  for (size_t r = o7; r < o8; r++) b[r] = -1.0;
  b[-1] = ind->idx < 0 ? 1.0 : 0.0; // (a pushed event is no record)
  _esMtTab(rx, ind, nMt, xout, yp, b);
  double tau = b[o5 + k];
  if (b[o6] != 1.0 || !_esMtMoves(b, k, nMt)) { free(b0); return; }
  // a covariate in a moving modeled time must be constant within the subject:
  // otherwise tau and its derivatives depend on where they are read
  if (_esMtCovVaries(op, ind, b + o9, npar)) {
    _esMtRefuse(ind, op);
    free(b0);
    return;
  }
  double atau = fabs(tau) > 1.0 ? fabs(tau) : 1.0;
  if (!(fabs(tau - xout) <= 1e-10 * atau)) {
    _esMtRefuse(ind, op);
    free(b0);
    return;
  }
  // beyond every solver's same-time tolerance (isSameTimeDop), so tau -/+
  // reads the covariates there and not the record's
  // (and, with a dose clock in it, past the gap that rxDoseClockSide() moves the doses by)
  double dlt = nMt > rx->nMtime ? 4.0 * rxDoseClockGap(fabs(tau) + fabs(ind->curShift)) : 64.0 * DBL_EPSILON * atau,
    gLo = tau, gHi = tau;
  if (b[o10 + k] != 0.0) {
    _esMtRefuseBit(ind, op, rxExtErrMtimeSame);
    free(b0);
    return;
  }
  // the group is every record chained to tau_k by gaps within 2 dlt, so all
  // its members find the same group and its lowest index jumps for all
  for (int grow = 1; grow;) {
    grow = 0;
    for (int j = 0; j < nMt; j++) {
      double tj = b[o5 + j];
      if (j == k || (tj >= gLo && tj <= gHi) ||
          !(tj >= gLo - 2.0 * dlt && tj <= gHi + 2.0 * dlt)) continue;
      if (tj < gLo) gLo = tj;
      if (tj > gHi) gHi = tj;
      grow = 1;
    }
  }
  int first = k;
  for (int j = 0; j < nMt; j++) {
    double tj = b[o5 + j];
    if (j == k || !(tj >= gLo && tj <= gHi)) continue;
    int same = 1;
    for (int p = 0; p < np && same; p++) {
      same = _esMtSameD(b[(size_t)k * np + p], b[(size_t)j * np + p]);
      for (int q = 0; q < np2 && same; q++) {
        same = _esMtSameD(b[o2 + (size_t)k * np * np2 + (size_t)p * np2 + q],
                          b[o2 + (size_t)j * np * np2 + (size_t)p * np2 + q]);
      }
    }
    if (!same) {
      _esMtRefuseBit(ind, op, rxExtErrMtimeSame);
      free(b0);
      return;
    }
    if (j < first) first = j;
  }
  if (first < k) { free(b0); return; } // record first jumps for the group
  double tm = gLo - dlt, tp = gHi + dlt;
  bM[-1] = bP[-1] = 1.0;
  for (int q = 0; q < np2; q++) { bM[o4 + q] = -1.0; bP[o4 + q] = -1.0; }
  _esMtTab(rx, ind, nMt, tm, yp, bM);
  for (int c = 0; c < ncov; c++) cM[c] = ind->par_ptr[op->par_cov[c] - 1];
  _esMtTab(rx, ind, nMt, tp, yp, bP);
  // a right-hand-side covariate that steps at tau would add its own jump
  for (int c = 0; c < ncov; c++) {
    int pj = op->par_cov[c] - 1;
    if (pj >= 0 && pj < npar && b[o8 + pj] != 0.0 && !(cM[c] == ind->par_ptr[pj])) {
      _esMtRefuse(ind, op);
      free(b0);
      return;
    }
  }
  // tau read beside the switch must be the record's tau
  if (!(fabs(bM[o5 + k] - tau) <= 1e-10 * atau) || !(fabs(bP[o5 + k] - tau) <= 1e-10 * atau)) {
    _esMtRefuse(ind, op);
    free(b0);
    return;
  }
  int nj[2]; nj[0] = neq; nj[1] = id;
  _esDydt(nj, tm, yp, rM);
  _esDydt(nj, tp, yp, rP);
  // D = 0 leaves S^p alone, but the second-order rows can still jump
  int anyD = 0;
  for (int j = 0; j < ns; j++) anyD |= (rM[j] != rP[j]);
  if (!anyD && np2 <= 0) { free(b0); return; }
  memcpy(yPre, yp, (size_t)neq * sizeof(double));
  for (int p = 0; p < np; p++) {
    double tp_ = b[(size_t)k * np + p];
    if (tp_ == 0.0) continue;
    for (int j = 0; j < ns; j++) yp[ns + p * ns + j] += (rM[j] - rP[j]) * tp_;
  }
  if (np2 <= 0) { free(b0); return; }
  _esDydt(nj, tp, yp, rPp);
  // dD/dt, needed when some calcSens2 parameter also moves tau
  int needDt = 0;
  for (int q = 0; q < np2; q++) {
    int qp = (int) b[o4 + q];
    if (qp < 0 || qp >= np) {
      _esMtRefuse(ind, op);
      free(b0);
      return;
    }
    needDt |= (b[(size_t)k * np + qp] != 0.0);
  }
  double *dDdt = a1; // reused below once J f- is known
  if (needDt) {
    if (_esMtReadsSlope(op, b + o8, npar)) {
      _esMtRefuse(ind, op);
      free(b0);
      return;
    }
    double *jmv = (double*) rxMemCalloc(fixed, 2 * (size_t)ns, sizeof(double));
    if (jmv == NULL) { free(b0); return; }
    // J f- on either side from the first sensitivity rows: R_0(f-) - R_0(0)
    for (int side = 0; side < 2; side++) {
      double ts = side == 0 ? tm : tp;
      memcpy(a0, yPre, (size_t)neq * sizeof(double));
      for (int l = 0; l < ns; l++) a0[ns + l] = rM[l];
      _esDydt(nj, ts, a0, a1);
      for (int l = 0; l < ns; l++) jmv[side * ns + l] = a1[ns + l];
      for (int l = 0; l < ns; l++) a0[ns + l] = 0.0;
      _esDydt(nj, ts, a0, a1);
      for (int l = 0; l < ns; l++) jmv[side * ns + l] -= a1[ns + l];
    }
    for (int j = 0; j < ns; j++) {
      dDdt[j] = (bM[o3 + j] + jmv[j]) - (bP[o3 + j] + jmv[ns + j]);
    }
    free(jmv);
  }
  for (int q = 0; q < np2; q++) {
    int qp = (int) b[o4 + q];
    double tq_ = b[(size_t)k * np + qp];
    for (int p = 0; p < np; p++) {
      double tp_ = b[(size_t)k * np + p];
      double tpq = b[o2 + (size_t)k * np * np2 + (size_t)p * np2 + q];
      if (tp_ == 0.0 && tq_ == 0.0 && tpq == 0.0) continue;
      for (int j = 0; j < ns; j++) {
        int c2 = (int) b[o7 + ((size_t)p * np2 + q) * ns + j];
        if (c2 < 0 || c2 >= neq) continue;
        double v = (rM[j] - rP[j]) * tpq;
        if (tq_ != 0.0) v += tq_ * (rM[ns + p * ns + j] - rPp[ns + p * ns + j]);
        if (tp_ != 0.0) v += tp_ * (rM[ns + qp * ns + j] - rP[ns + qp * ns + j]);
        if (tp_ != 0.0 && tq_ != 0.0) v += tp_ * tq_ * dDdt[j];
        yp[c2] += v;
      }
    }
  }
  free(b0);
}

// The jumps of the switches without a record at t.  One that a later dose overtook has another time by now.
static inline void _esClockJump(rx_solve *rx, rx_solving_options_ind *ind, int id, int neq,
                                double *yp, double t) {
  std::vector<double> b;
  int nMt;
  if (!_esClockTab(rx, ind, neq, t, yp, b, &nMt)) return;
  for (int k = _esClockFrom(rx, ind); k < nMt; k++) {
    if (_esClockSame(b[1 + _esMtTimeOff(nMt) + k], t)) _esMtJump(rx, ind, id, neq, yp, t, k);
  }
}

// An observation record a dense driver may interpolate over.  An mtime()
// record (EVID 10-99) of an event-sensitivity solve is not one: _esMtJump()
// must run there (handleEvid1()) and the integration must restart from the
// jumped sensitivities, so the record is a stopping point like a dose.  The
// dense drivers and the delay() tcrit use this instead of isPassObs().
static inline int isPassObsEs(int evid) {
  return isPassObs(evid) &&
    !(evid >= 10 && evid <= 99 && _esOn() && dMtEs != NULL);
}

// With addlKeepsCov the covariates the right-hand side reads move with a lagged
// dose, so where they step at its arrival the step moves with alag(): a switch
// of the right-hand side at tau(p), the saltation of _esMtJump() with
// D = f(y, tau; covariates at ta) - f(y, tau; covariates at tb).  Both are read at
// tau, so a switch at a fixed time there is none of this jump.  It composes with the
// dose's own jump: (ta, tb) = (tau - d, tau) before the dose and (tau, tau + d) after it.

// The derivatives of the lag of the dose being handled, when the switch of its
// covariates has to be applied: a moved bolus or infusion start, the first of
// the doses arriving at its time
typedef struct {
  std::vector<double> L1, L2, LQ;
  std::vector<double> defer;   // first-order jump of the other compartments (_esMoveDeferredToPending())
  double *G;
  int cmt;
  int third;                   // the lag moves the step at third order
} _esLagCovT;

// The subject's parameters with the covariates of t
static inline std::vector<double> _esCovRead(int id, int neq, double t, double *y, int npar,
                                             rx_solving_options_ind *ind) {
  std::vector<double> f, par;
  int nj[2] = {neq, id};
  rxMemAssign(fixed, f, neq, 0.0);
  _esDydt(nj, t, y, f.data());   // (it reads its covariates into par_ptr)
  rxMemAssign(fixed, par, ind->par_ptr, ind->par_ptr + npar);
  return par;
}

static inline bool _esSameNum(double a, double b) {
  return a == b || (ISNAN(a) && ISNAN(b));
}

static inline bool _esSamePar(const std::vector<double> &a, const std::vector<double> &b) {
  return std::equal(a.begin(), a.end(), b.begin(), _esSameNum);
}

// Whether the right-hand side or its sensitivity rows differ at (t, y) between the two parameter sets; f0 has those of pa
static inline int _esCovDiffers(int *nj, double t, double *y, const std::vector<double> &pa, const std::vector<double> &pb,
                                _esCovHold &hold, std::vector<double> &f0, std::vector<double> &f1) {
  hold.put(pb);
  _esDydt(nj, t, y, f1.data());
  hold.put(pa);
  _esDydt(nj, t, y, f0.data());
  return !std::equal(f0.begin(), f0.end(), f1.begin(), _esSameNum);
}

// Whether the right-hand side or its sensitivity rows depend on which of the two parameter sets they read, at 16 times
// from t over `span`: along a path from y (Euler steps), and at states moved off y, as a read may be behind a condition
// on a state.  A condition none of these states meets is missed.
static inline int _esCovMatters(int id, int neq, const double *y, double t, double span, const std::vector<double> &pa,
                                const std::vector<double> &pb, rx_solving_options_ind *ind) {
  if (_esSamePar(pa, pb)) return 0;
  std::vector<double> path, ys, f0, f1;
  rxMemAssign(fixed, path, y, y + neq);
  rxMemAssign(fixed, f0, neq, 0.0);
  rxMemAssign(fixed, f1, neq, 0.0);
  int nj[2] = {neq, id};
  _esCovHold hold(ind, (int)pa.size());
  const double h = span / 16.0;
  for (int k = 0; k < 16; k++) {
    const double tk = t + (k + 0.5) * h;
    for (int m = 0; m < 5; m++) {
      rxMemAssign(fixed, ys, y, y + neq);
      for (int j = 0; j < _rxEsNState; j++) ys[j] += m == 4 ? 1.0 : m * (0.618 + 0.271 * j);
      if (_esCovDiffers(nj, tk, ys.data(), pa, pb, hold, f0, f1)) return 1;
    }
    // (f0 is the slope of the path after this call)
    if (_esCovDiffers(nj, tk, path.data(), pa, pb, hold, f0, f1)) return 1;
    for (int j = 0; j < neq; j++) path[j] += h * f0[j];
  }
  return 0;
}

// S^pq of the switch for every pair (p, q), q the q-th calcSens2 parameter
// (calcSens qp); R = the first-order rows of the right-hand side: fa, fb at S-
// and fbPost at S+
static inline void _esLagCovPairs(double *yp, int q, int qp, double tq, int cmt, const double *L1,
                                  const double *L2, const double *fa, const double *fb,
                                  const double *fbPost, const double *dDdt) {
  const int ns = _rxEsNState, np = _rxEsNParam, np2 = _rxEsNParam2;
  for (int p = 0; p < np; p++) {
    const double tp = L1[cmt * np + p], tpq = L2[cmt * (np * np2) + p * np2 + q];
    for (int k = 0; k < ns; k++) {
      double v = (fa[k] - fb[k]) * tpq + tq * (fa[ns + p * ns + k] - fbPost[ns + p * ns + k]) +
        tp * (fa[ns + qp * ns + k] - fb[ns + qp * ns + k]) + tp * tq * dDdt[k];
      _esAdd2(yp, ns, np, np2, p, q, k, v);
    }
  }
}

// Whether the two parameter sets give the same right-hand side at t and just beside it on the trajectory (slope fa)
static inline int _esLagCovSameNear(int *nj, double t, const double *y, const double *fa, const std::vector<double> &pa,
                                    const std::vector<double> &pb, _esCovHold &hold) {
  const double d = 1e-9 * fmax(1.0, fabs(t));
  std::vector<double> ys, f0, f1;
  rxMemAssign(fixed, f0, nj[0], 0.0);
  rxMemAssign(fixed, f1, nj[0], 0.0);
  for (int k = -1; k <= 1; k++) {
    rxMemAssign(fixed, ys, y, y + nj[0]);
    for (int j = 0; j < nj[0]; j++) ys[j] += k * d * fa[j];
    if (_esCovDiffers(nj, t + k * d, ys.data(), pa, pb, hold, f0, f1)) return 0;
  }
  return 1;
}

// S^p of the switch: (fa - fb) dtau_p
static inline void _esLagCovFirst(double *yp, _esLagCovT *s, const double *fa, const double *fb) {
  const int ns = _rxEsNState, np = _rxEsNParam;
  for (int p = 0; p < np; p++) {
    const double tp = s->L1[s->cmt * np + p];
    for (int k = 0; k < ns; k++) {
      _esApplyJumpRecordNonDosed(yp, s->defer.data(), ns, ns + p * ns + k, k, s->cmt, (fa[k] - fb[k]) * tp);
    }
  }
}

// S^pq of the switch for every pair: dDdt from the trajectory before it, which moves with fa
static inline void _esLagCovSecond(double *yp, int np2, const _esLagCovT *s, const double *fa, const double *fb,
                                   const double *fbPost, const double *dDdt, rx_solving_options_ind *ind) {
  const int ns = _rxEsNState, np = _rxEsNParam, cmt = s->cmt;
  const double *LQ = s->LQ.empty() ? NULL : s->LQ.data();
  for (int q = 0; q < np2; q++) {
    const int qp = _esQToP(s->G, ns, np, np2, q);
    const double tq = LQ != NULL ? LQ[cmt * np2 + q] : (qp >= 0 ? s->L1[cmt * np + qp] : 0.0);
    if (qp >= 0) {
      _esLagCovPairs(yp, q, qp, tq, cmt, s->L1.data(), s->L2.data(), fa, fb, fbPost, dDdt);
    } else if (tq != 0.0) {
      _esMtRefuseBit(ind, ind->op ? ind->op : &op_global, rxExtErrEsLagCov);
    }
  }
}

static inline void _esLagCovSwitch(int id, int neq, double *yp, double xout, double ta, double tb,
                                   _esLagCovT *s, rx_solving_options_ind *ind) {
  const int ns = _rxEsNState, np2 = s->G != NULL ? _rxEsNParam2 : 0;
  rx_solving_options *op = ind->op ? ind->op : &op_global;
  const rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  _esCovHold hold(ind, rx->npars);
  const std::vector<double> pa = _esCovRead(id, neq, ta, yp, rx->npars, ind);
  const std::vector<double> pb = _esCovRead(id, neq, tb, yp, rx->npars, ind);
  if (_esSamePar(pa, pb)) return;
  // no third-order rows of this jump
  if (s->third && _esCovMatters(id, neq, yp, xout, 1.0, pa, pb, ind)) {
    _esMtRefuseBit(ind, op, rxExtErrEsLagCov);
    return;
  }
  std::vector<double> buf;
  rxMemAssign(fixed, buf, (size_t)neq * 4 + 2 * (size_t)ns, 0.0);
  double *fa = buf.data(), *fb = fa + neq, *fbPost = fb + neq, *y0 = fbPost + neq, *dDdt = y0 + neq, *dfb = dDdt + ns;
  int nj[2] = {neq, id};
  hold.put(pa);
  _esDydt(nj, xout, yp, fa);
  hold.put(pb);
  _esDydt(nj, xout, yp, fb);
  // an adjoint does not transpose this jump
  if (op->adjoint) {
    if (!std::equal(fa, fa + neq, fb)) _esMtRefuseBit(ind, op, rxExtErrEsLagCov);
    return;
  }
  // (the difference in time below may reach a switch at a fixed time)
  if (_esLagCovSameNear(nj, xout, yp, fa, pa, pb, hold)) return;
  hold.put(pb);
  std::copy(yp, yp + neq, y0);
  _esLagCovFirst(yp, s, fa, fb);
  if (np2 <= 0) return;
  _esDydt(nj, xout, yp, fbPost);
  // dD/dtau along the trajectory, which moves with fa
  _esFdt(id, neq, xout, y0, fa, dfb, ind);
  hold.put(pa);
  _esFdt(id, neq, xout, y0, fa, dDdt, ind);
  for (int k = 0; k < ns; k++) dDdt[k] -= dfb[k];
  _esLagCovSecond(yp, np2, s, fa, fb, fbPost, dDdt, ind);
}

// The time of the next record that is not at xout, after (dir = 1) or before it (-1); NA when there is none
static inline double _esLagCovKnot(rx_solving_options_ind *ind, double xout, int dir) {
  for (int j = ind->idx + dir; j >= 0 && j < ind->n_all_times; j += dir) {
    const double t = ind->timeThread[ind->ix[j]];
    if (!isSameTime(t, xout)) return dir * (t - xout) > 0 ? t : NA_REAL;
  }
  return NA_REAL;
}

// Is the record being handled at a steady-state dose's own time?
static inline int _esLagCovAtSS(rx_solving_options_ind *ind) {
  const double at = getAllTimes(ind, ind->ix[ind->idx]);
  for (int j = 0; j < ind->ndoses; j++) {
    int wh, cmt, wh100, whI, wh0;
    getWh(getEvid(ind, ind->idose[j]), &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 > EVID0_REGULAR && getAllTimes(ind, ind->idose[j]) == at) return 1;
  }
  return 0;
}

// Whether the right-hand side reads an interpolated covariate that is not constant between the arrival and the
// next record before it (after = 0) or after it: a moving record then changes the covariate's path there, not only
// the time of a step.  The covariates next to the arrival are compared with those halfway.  A record of a
// steady-state dose's own time is left alone.
static inline int _esLagCovSloped(int id, int neq, double *yp, double xout, int after,
                                  rx_solving_options_ind *ind) {
  rx_solving_options *op = ind->op ? ind->op : &op_global;
  const rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  if (!_esCovVaries(op, ind) || _esLagCovAtSS(ind)) return 0;
  const double knot = _esLagCovKnot(ind, xout, after ? 1 : -1);
  if (ISNA(knot)) return 0;
  _esCovHold keep(ind, rx->npars);   // (puts the parameters back)
  const std::vector<double> parNear = _esCovRead(id, neq, xout + 1e-7 * (knot - xout), yp, rx->npars, ind);
  const std::vector<double> parHalf = _esCovRead(id, neq, xout + 0.5 * (knot - xout), yp, rx->npars, ind);
  return _esCovMatters(id, neq, yp, xout, knot - xout, parNear, parHalf, ind);
}

// Are the switch's jumps served for this solve at all?
static inline int _esLagCovActive(int neq, rx_solving_options_ind *ind) {
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  if (!_esOn() || !rx->addlKeepsCov || !(rx->needSort & needSortAlag)) return 0;
  if (dLagEs == NULL || dydtEs == NULL || _rxEsUseCalcJac) return 0;
  return _rxEsNParam > 0 && _esDense(neq);
}

// Is an earlier dose record at the same time (that one carries the switch)?
static inline int _esLagCovLater(rx_solving_options_ind *ind) {
  return ind->idx > 0 && ind->timeThread[ind->ix[ind->idx - 1]] == ind->timeThread[ind->ix[ind->idx]] &&
    isDose(getEvid(ind, ind->ix[ind->idx - 1]));
}

// The compartment of the dose record being handled when alag() can have moved
// it with its covariates and it is the first of the doses arriving at its
// time, else -1
static inline int _esLagCovCmt(int evid, int neq, rx_solving_options_ind *ind) {
  if (!_esLagCovActive(neq, ind)) return -1;
  if (ind->idx < 0 || ind->idx >= ind->n_all_times || !isDose(evid) || evid == 3 ||
      isIgnoredDose(ind, ind->ixds)) {
    return -1;
  }
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));   // (rxEsLag() reads it)
  if (ind->wh0 > EVID0_REGULAR || ind->cmt >= _rxEsNState || getDoseIndex(ind, ind->idx) < 0) return -1;
  return _esLagCovLater(ind) ? -1 : ind->cmt;
}

// Whether row `cmt` of a table with n columns has an entry that is not 0
static inline int _esRowSet(const std::vector<double> &L, int cmt, int n) {
  if (L.empty()) return 0;
  const auto l = L.begin() + (size_t)cmt * n;
  return std::any_of(l, l + n, [](double v) { return v != 0.0; });
}

// Whether the third derivatives of the lag of `cmt` are not all 0
static inline int _esLagCovThird(int id, double *yp, double xout, int cmt) {
  const int n3 = _esTlN3();
  if (n3 <= 0) return 0;
  std::vector<double> L3;
  rxMemAssign(fixed, L3, _esEv3Size(_rxEsNState, _rxEsNParam, n3), 0.0);
  rxEsLag((t_dLag) d3FEs, id, xout, yp, L3.data());
  return _esRowSet(L3, _rxEsNState + cmt, n3);   // (the alag() rows, as in _esTlSet())
}

static inline int _esLagCovDue(int evid, int neq, double *yp, double xout, int id,
                               rx_solving_options_ind *ind, _esLagCovT *s) {
  s->G = NULL;
  s->third = 0;
  s->cmt = _esLagCovCmt(evid, neq, ind);
  if (s->cmt < 0) return 0;
  const int ns = _rxEsNState, np = _rxEsNParam;
  int np2 = d2LagEs != NULL && dLagJacEs != NULL ? _rxEsNParam2 : 0;
  if (np2 > 0 && _esNeed2(ns, np, np2) > neq) np2 = 0;
  rxMemAssign(fixed, s->L1, (size_t)ns * np, 0.0);
  rxEsLag(dLagEs, id, xout, yp, s->L1.data());
  if (np2 > 0) {
    rxMemAssign(fixed, s->L2, (size_t)ns * np * np2, 0.0);
    rxEsLag(d2LagEs, id, xout, yp, s->L2.data());
  }
  if (np2 > 0 && dLagQEs != NULL) {
    rxMemAssign(fixed, s->LQ, (size_t)ns * np2, 0.0);
    rxEsLag(dLagQEs, id, xout, yp, s->LQ.data());
  }
  rxMemAssign(fixed, s->defer, (size_t)ns * np, 0.0);
  // (a lag that is stationary in p still moves the step at second and third order)
  if (!_esLagMoves(s->L1.data(), s->L2.data(), s->cmt, np, np2, np2 > 0) && !_esRowSet(s->LQ, s->cmt, np2) &&
      !_esLagCovThird(id, yp, xout, s->cmt)) {
    return 0;
  }
  s->third = _esTlN3() > 0;
  if (np2 > 0) s->G = _esRhsQ(id, xout, yp, ns, np2);
  return 1;
}

// One side of the arrival; the sensitivities still deferred are part of the state
static inline void _esLagCovSide(_esLagCovT *s, int after, int id, int neq, double *yp,
                                 double xout, rx_solving_options_ind *ind) {
  if (_esLagCovSloped(id, neq, yp, xout, after, ind)) {
    _esMtRefuseBit(ind, ind->op ? ind->op : &op_global, rxExtErrEsLagCov);
    return;
  }
  const double d = 64.0 * DBL_EPSILON * std::max(1.0, fabs(xout));
  _esWithPending due(ind, yp, neq);
  _esLagCovSwitch(id, neq, yp, xout, after ? xout : xout - d, after ? xout + d : xout, s, ind);
}

// handle_evid() of a dose with its dose-time sensitivities, for the records and
// the pushed (extra) doses alike
static inline int _esHandleEvid(int evid, int neqTl, int neq, int *BadDose, double *InfusionRate,
                                double *yp, double xout, int id, rx_solving_options_ind *ind) {
  // a pushed dose arrives at its own time, not at the next record's (as handle_evid())
  if (ind->idx < 0) xout = getAllTimes(ind, ind->idx);
  rx_solve *rx = ind->rx ? ind->rx : &rx_global;
  if (ind->idx < 0 && evid == RX_ES_CLOCK_EVID) {
    // a switch on the dose clock (_esClockArm())
    if (!_esClockWaits(ind, xout)) _esClockJump(rx, ind, id, neqTl, yp, xout);
    return 0;
  }
  // the step before the dose is one of the right-hand side with the clock from before it
  _esLagCovT cov;
  const int covDue = _esLagCovDue(evid, neq, yp, xout, id, ind, &cov);
  if (covDue) _esLagCovSide(&cov, 0, id, neq, yp, xout, ind);
  double *defer = _esTlPre(evid, neqTl, yp, xout, id, ind);
  int he = handle_evid(evid, neq, BadDose, InfusionRate, ind->dose, yp, xout, id, ind);
  if (covDue) {
    _esLagCovSide(&cov, 1, id, neq, yp, xout, ind);
    _esMoveDeferredToPending(ind, yp, cov.defer.data(), _rxEsNState, _rxEsNParam, xout);
    free(cov.G);
  }
  if (defer != NULL) {
    _esMoveDeferredToPending(ind, yp, defer, _rxEsNState, _rxEsNParam, xout);
    free(defer);
  }
  if ((isDose(evid) || ind->idx == 0) && _esMtN(ind, neqTl, xout, yp) > rx->nMtime) {
    if (!ind->doSS && !_esClockWaits(ind, xout)) _esClockJump(rx, ind, id, neqTl, yp, xout);
    _esClockArm(rx, ind, neqTl, xout, yp);
  }
  return he;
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
  _esSSLagKeep keepSSLag(getEvid(ind, ind->ix[ind->idx]));
  int he = _esHandleEvid(getEvid(ind, ind->ix[ind->idx]), neq[0] + op->extraCmt,
                         neq[0] + op->extraCmt, ind->BadDose, ind->InfusionRate,
                         yp, effectiveXout, neq[1], ind);
  int ev = getEvid(ind, ind->ix[ind->idx]);
  if (ev >= 10 && ev <= 99 && _esOn() && dMtEs != NULL && !ind->doSS) {
    _esMtJump(rx, ind, neq[1], neq[0] + op->extraCmt, yp, *xout, ev - 10);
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

// steady-state flag of getEvidFlag(); 0 when the record is not steady state
static inline int getEvidFlagSS(int cmt, double amt, double ii, double ss) {
	if (ss == 1.0 || ss == 3.0) {
		if (ii > 0.0) {
			if (cmt > 0) {
				return ss == 3.0 ? EVID0_SS3 : EVID0_SS;
			} else {
				return -2; // bad steady state 1
			}
		}
		if (ii == 0.0 && amt == 0.0) {
			if (cmt > 0) {
				return ss == 3.0 ? EVID0_SSINF3 : EVID0_SSINF;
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
	return 0;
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
	int ssFlag = getEvidFlagSS(cmt, amt, ii, ss);
	if (ssFlag != 0) return ssFlag;
	if (cmt < 0) {
		// turn off the compartment
		return EVID0_OFF;
	}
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
