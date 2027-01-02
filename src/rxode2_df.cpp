// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
// [[Rcpp::interfaces(r,cpp)]]
// [[Rcpp::depends(RcppArmadillo)]]
//#undef NDEBUG
#define STRICT_R_HEADER
#define NCMT 100
// NONMEM 7.1 has a max of 50 obesrrvations/individual
#define MAXIDS 500
#define NALL 500
#define NDOSES 50
//#define rxSolveT 1
// NONMEM nTHETA=20
// NONMEM nETA=30
// NONMEM nSIGMA=10

#define NPARS 60
#include <RcppArmadillo.h>
#include <Rmath.h>
#include <thread>
#include <string>
#include <vector>
#include <cstring>
#include <sys/stat.h>
#include <unistd.h>
#include <stdio.h>
#include <climits>
#include <cmath>
#include "checkmate.h"
#include <stdint.h>    // for uint64_t rather than unsigned long long
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseVer.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"
#include "timsort.h"
#define SORT gfx::timsort
#include "par_solve.h"
#include "rxomp.h"
#include "rxProtect.h"
#include <Rcpp.h>
#include "strncmp.h"
#include "rxode2_altrep.h"
#include "rxDfWalk.h"
#include "../inst/include/rxMemAlloc.h"
#define rxModelVars(a) rxModelVar_s(a)
#define min2( a , b )  ( (a) < (b) ? (a) : (b) )
void resetSolveLinB();
using namespace Rcpp;
using namespace arma;

#define _(String) (String)

#include "rxData.h"

// per-subject loop errors (par_solve.cpp): recorded in the loop, raised after it
extern "C" void rxParCatch(void);
extern "C" void rxParErrRaise(void);
extern "C" void rxParErrClear(void);

extern t_update_inis update_inis;
extern void calc_lhs(int cSub, double t, double *A, double *lhs);
extern "C" uint32_t getRxLastSeed(void);
extern "C" void setSeedEngLhs(uint32_t seed0, int solveid);

static inline bool rxEqIntBlockVal(int a, int b) {
  if (a == NA_INTEGER && b == NA_INTEGER) return true;
  return a == b;
}

static inline bool rxEqRealBlockVal(double a, double b) {
  if ((ISNA(a) || std::isnan(a)) && (ISNA(b) || std::isnan(b))) return true;
  return a == b;
}

static bool rxCanRepBySim(SEXP col, int rowsPerSim, int nsim) {
  if (rowsPerSim <= 0 || nsim <= 1 || ALTREP(col)) return false;
  if ((R_xlen_t)rowsPerSim * (R_xlen_t)nsim != XLENGTH(col)) return false;
  int type = TYPEOF(col);
  if (type == INTSXP || type == LGLSXP) {
    const int *p = INTEGER(col);
    for (int s = 1; s < nsim; ++s) {
      R_xlen_t off = (R_xlen_t)s * (R_xlen_t)rowsPerSim;
      for (int i = 0; i < rowsPerSim; ++i) {
        if (!rxEqIntBlockVal(p[i], p[off + i])) return false;
      }
    }
    return true;
  } else if (type == REALSXP) {
    const double *p = REAL(col);
    for (int s = 1; s < nsim; ++s) {
      R_xlen_t off = (R_xlen_t)s * (R_xlen_t)rowsPerSim;
      for (int i = 0; i < rowsPerSim; ++i) {
        if (!rxEqRealBlockVal(p[i], p[off + i])) return false;
      }
    }
    return true;
  } else if (type == STRSXP) {
    for (int s = 1; s < nsim; ++s) {
      R_xlen_t off = (R_xlen_t)s * (R_xlen_t)rowsPerSim;
      for (int i = 0; i < rowsPerSim; ++i) {
        if (STRING_ELT(col, i) != STRING_ELT(col, off + i)) return false;
      }
    }
    return true;
  }
  return false;
}

static SEXP rxRepFromFirstSim(SEXP col, int rowsPerSim, int nsim) {
  int type = TYPEOF(col);
  if (type == INTSXP) {
    IntegerVector base(rowsPerSim);
    memcpy(base.begin(), INTEGER(col), (size_t)rowsPerSim * sizeof(int));
    RObject out = rxode2_make_rep_int(base, nsim);
    Rf_copyMostAttrib(col, out);
    return wrap(out);
  } else if (type == LGLSXP) {
    LogicalVector base(rowsPerSim);
    memcpy(base.begin(), LOGICAL(col), (size_t)rowsPerSim * sizeof(int));
    RObject out = rxode2_make_rep_lgl(base, nsim);
    Rf_copyMostAttrib(col, out);
    return wrap(out);
  } else if (type == REALSXP) {
    NumericVector base(rowsPerSim);
    memcpy(base.begin(), REAL(col), (size_t)rowsPerSim * sizeof(double));
    RObject out = rxode2_make_rep_real(base, nsim);
    Rf_copyMostAttrib(col, out);
    return wrap(out);
  } else if (type == STRSXP) {
    CharacterVector base(rowsPerSim);
    for (int i = 0; i < rowsPerSim; ++i) {
      SET_STRING_ELT(base, i, STRING_ELT(col, i));
    }
    RObject out = rxode2_make_rep_str(base, nsim);
    Rf_copyMostAttrib(col, out);
    return wrap(out);
  }
  return R_NilValue;
}

// The historical candidate scan of rxDfInfusionStop(): the stop of the same rate
// and compartment, preferring the evid (or INFRM for a lagged ss start).
static inline int rxDfInfusionStopScan(rx_solving_options_ind *ind, int di_p,
                                       double curAmt, int curEvid, int ssLagged,
                                       int *dullRate) {
  int sameEvid = -1, loose = -1;
  for (int jjj = di_p; jjj < ind->ndoses; jjj++) {
    if (getDoseNumber(ind, jjj) != -curAmt) continue;
    int nWh = 0, nCmt = 0, nWh100 = 0, nWhI = 0, nWh0 = 0;
    int recJ = ind->idose[jjj];
    getWh(getEvid(ind, recJ), &nWh, &nCmt, &nWh100, &nWhI, &nWh0);
#pragma omp atomic write
    *dullRate = 0;
    if (nWhI != ind->whI || nCmt != ind->cmt) continue;
    if (ssLagged) {
      if (nWh0 == EVID0_INFRM) return recJ;
    } else if (getEvid(ind, recJ) == curEvid) {
      return recJ;
    }
    if (sameEvid == -1 && getEvid(ind, recJ) == curEvid) sameEvid = recJ;
    if (loose == -1) loose = recJ;
  }
  return sameEvid != -1 ? sameEvid : loose;
}

// Record that stops the fixed rate/duration infusion the output row `i` starts,
// or -1 when none is found.  In order of preference: the pairing etTrans()
// recorded (nlmixr2/rxode2#1348); the INFRM record, which is the stop of a
// steady-state dose into a compartment with a modeled alag() (see
// _rxTranslateSsLagDoseInto(), the one start whose stop carries a different
// evid); the first stop carrying the same evid, which is what the translator
// emits for every other start; and last the historical scan, which matches the
// rate type and compartment alone and so took the stop of a differently
// flagged infusion at the same rate into the same compartment.
static inline int rxDfInfusionStop(rx_solving_options_ind *ind, int i, int di_p,
                                   double curAmt, int *dullRate) {
  int cur = ind->ix[i];
  if (isInfusionUnpaired(ind, cur)) return -1;
  int mate = getInfusionMateRecord(ind, cur);
  // only a record AFTER this one can stop the infusion it starts, the same
  // guard the other readers of the pairing apply.  The walk reaches this with
  // a stop record of its own when a modeled alag() moves a later dose past it,
  // and the pairing then answers with that stop's start, which is earlier.
  if (mate != -1 && mate <= cur) mate = -1;
  if (mate != -1) {
#pragma omp atomic write
    *dullRate = 0;
    return mate;
  }
  int curEvid = getEvid(ind, cur);
  int wh = 0, cmt = 0, wh100 = 0, whI = 0, wh0 = 0;
  getWh(curEvid, &wh, &cmt, &wh100, &whI, &wh0);
  int ssLagged = (wh0 == EVID0_SS0 || wh0 == EVID0_SS20);
  return rxDfInfusionStopScan(ind, di_p, curAmt, curEvid, ssLagged, dullRate);
}

// The output-record walk: what rxode2_df() does at each record of a subject
// before it writes the row.  rxode2_df() uses it for its row count and its fill,
// and downstream packages get it through the function-pointer table, so the rows
// a package lays out from its own solve are rxSolve()'s rows.
#define RXDF_WALK_MAGIC 0x52584446
// The state (rxDfWalkState) and its queue of the doses a lagged steady state
// pushes are in rxDfWalk.h
static inline rxDfSsLagArrivals *rxDfWalkSsLag(rxDfWalkState *w) {
  return (rxDfSsLagArrivals*)(w + 1);
}

// The lagged steady-state records of a subject: each queues at most one
// regimen, so the walk never holds more pending at once (#2595)
static inline int rxDfWalkSsLagN(rx_solving_options_ind *ind) {
  int n = 0;
  for (int j = 0; j < ind->n_all_times; ++j) {
    int evid = getEvid(ind, j);
    if (!isDose(evid)) continue;
    int wh = 0, cmt = 0, wh100 = 0, whI = 0, wh0 = 0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) n++;
  }
  return n;
}

// The most lagged steady-state records any subject of the solve has
static inline int rxDfWalkSsLagMax(rx_solve *rx) {
  int n = 0, nSolve = (int)(rx->nsub * (rx->nsim > 0 ? rx->nsim : 1));
  for (int s = 0; s < nSolve; ++s) {
    int k = rxDfWalkSsLagN(&(rx->subjects[s]));
    if (k > n) n = k;
  }
  return n;
}

// With `state` NULL, the size the state needs: for `ind`, or for any subject of
// `rx` when `ind` is NULL.  Otherwise 1 when the state is set up for `ind`, 0
// when `stateSize` is too small for it.  `doDose` is rxSolve()'s
// code (-1 addDosing=NULL, 0 FALSE, 1 NA, 2 TRUE, 3 TRUE with subsetNonmem);
// `countOnly` walks without changing the subject, for counting rows.
extern "C" int rxDfWalkInit(void *state, int stateSize, rx_solve *rx,
                            rx_solving_options_ind *ind, int doDose, int countOnly) {
  if (state == NULL) {
    double cap = RXDF_SS_LAG_DEFAULT;
    if (ind != NULL) {
      cap = rxDfWalkSsLagN(ind);
    } else if (rx != NULL) {
      cap = rxDfWalkSsLagMax(rx);
    }
    return (int)rxDfWalkStateBytes(cap);
  }
  if (stateSize < (int)sizeof(rxDfWalkState)) return 0;
  int cap = (int)((stateSize - sizeof(rxDfWalkState)) / sizeof(rxDfSsLagArrivals));
  if (ind == NULL || cap < rxDfWalkSsLagN(ind)) return 0;
  rxDfWalkState *w = (rxDfWalkState*)state;
  w->magic = RXDF_WALK_MAGIC;
  w->doDose = 0;
  w->nmevid = 0;
  w->subsetEvid = 0;
  w->evid0 = 0;
  if (doDose == -1) {
    w->evid0 = 1;
  } else if (doDose == 2 || doDose == 3) {
    w->doDose = 1;
    w->nmevid = 1;
    w->subsetEvid = (doDose == 3);
  } else {
    w->doDose = doDose;
  }
  w->countOnly = countOnly;
  w->resetno = 0;
  w->evidPrev = 0;
  w->dullRate = w->dullDur = w->dullSS = w->dullIi = 1;
  w->rx = rx;
  w->ind = ind;
  w->nSsLag = 0;
  w->capSsLag = cap;
  return 1;
}

// Which of the rate, dur, ss and ii columns stayed empty (1) over the walk
extern "C" void rxDfWalkDull(const void *state, int *dull) {
  const rxDfWalkState *w = (const rxDfWalkState*)state;
  dull[0] = w->dullRate;
  dull[1] = w->dullDur;
  dull[2] = w->dullSS;
  dull[3] = w->dullIi;
}

// The NONMEM evid code of a dose record (and the dull flags it clears)
static inline int rxDfWalkNmEvidCode(rxDfWalkState *w, int evid, int whI, double curAmt) {
  if (evid == 3) return 3;
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) {
    w->dullRate = 0;
    return (whI == EVIDF_MODEL_RATE_OFF) ? -1 : -2;
  }
  if (whI == EVIDF_REPLACE) return 5;
  if (whI == EVIDF_MULT) return 6;
  if (curAmt > 0) {
    if (whI == EVIDF_INF_RATE || whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_RATE_ON) {
      w->dullRate = 0;
    } else if (whI == EVIDF_INF_DUR) {
      w->dullDur = 0;
    }
    return 1;
  }
  if (whI == EVIDF_INF_RATE) {
    w->dullRate = 0;
    return -10;
  }
  if (whI == EVIDF_INF_DUR) {
    w->dullDur = 0;
    return -20;
  }
  return 1;
}

// The NONMEM ss column of a dose record (and the dull flags it clears)
static inline double rxDfWalkNmSs(rxDfWalkState *w, int wh0) {
  switch (wh0) {
  case EVID0_SS2:
    w->dullSS = 0;
    return 2;
  case EVID0_SS:
    w->dullSS = 0;
    return 1;
  case 40:
    w->dullRate = 0;
    w->dullSS = 0;
    w->dullIi = 0;
    return 1;
  default:
    return 0;
  }
}

// The NONMEM evid, cmt and ss columns of dose record position i
static inline void rxDfWalkNmDose(rxDfWalkState *w, int evid, double curAmt, double *out) {
  int wh = 0, cmt = 0, wh100 = 0, whI = 0, wh0 = 0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  out[RXDF_OUT_EVID] = rxDfWalkNmEvidCode(w, evid, whI, curAmt);
  if (evid == 2 || evid == 3) {
    out[RXDF_OUT_CMT] = NA_REAL;
  } else if (wh0 == 30) {
    out[RXDF_OUT_CMT] = -cmt - 1;
  } else {
    out[RXDF_OUT_CMT] = cmt + 1;
  }
  out[RXDF_OUT_SS] = rxDfWalkNmSs(w, wh0);
  if (_rxIsSs3Evid(evid)) out[RXDF_OUT_SS] = 3;
}

// The amount of the record at position i: the record's own, so that a pushed
// record without an idose entry has one too.  A reset has none
static inline double rxDfRecordAmt(rx_solving_options_ind *ind, int i) {
  int rec = ind->ix[i];
  return getEvid(ind, rec) == 3 ? NA_REAL : getDose(ind, rec);
}

// The NONMEM amt, rate, dur and ii columns of dose record position i; takes
// the dose
static inline void rxDfWalkNmAmt(rxDfWalkState *w, int i, double *out) {
  rx_solving_options_ind *ind = w->ind;
  double curIi = getIi(ind, ind->ix[i]);
  if (curIi != 0) w->dullIi = 0;
  double curAmt = rxDfRecordAmt(ind, i);
  out[RXDF_OUT_II] = curIi;
  out[RXDF_OUT_AMT] = NA_REAL;
  out[RXDF_OUT_RATE] = NA_REAL;
  out[RXDF_OUT_DUR] = NA_REAL;
  switch (ind->whI) {
  case EVIDF_MODEL_RATE_ON:
    out[RXDF_OUT_AMT] = curAmt;
    out[RXDF_OUT_RATE] = -1.0;
    break;
  case EVIDF_MODEL_DUR_ON:
    out[RXDF_OUT_AMT] = curAmt;
    out[RXDF_OUT_RATE] = -2.0;
    break;
  case EVIDF_MODEL_RATE_OFF:
  case EVIDF_MODEL_DUR_OFF:
    break;
  case EVIDF_INF_DUR:
  case EVIDF_INF_RATE:
    if (curAmt >= 0) {
      double curDur = 0.0;
      int di = getDoseNumberFromIndexScan(ind, ind->ix[i]);
      int mateRec = rxDfInfusionStop(ind, i, di + 1, curAmt, &(w->dullRate));
      if (mateRec != -1) {
        curDur = getTime_(mateRec, ind) - getTime_(ind->ix[i], ind);
      }
      out[RXDF_OUT_AMT] = curAmt * curDur;
      if (ind->whI == EVIDF_INF_DUR) {
        out[RXDF_OUT_DUR] = curDur;
      } else {
        out[RXDF_OUT_RATE] = curAmt;
      }
    }
    break;
  default:
    out[RXDF_OUT_AMT] = curAmt;
  }
}

// Before record position i: a reset (EVID 3) record before it shifts time
static inline void rxDfWalkReset(rxDfWalkState *w, int i) {
  rx_solving_options_ind *ind = w->ind;
  if (!w->countOnly) ind->idx = i;
  if (w->evidPrev != 3) return;
  if (!w->countOnly) ind->curShift -= w->rx->maxShift;
  w->resetno++;
}

// Enter the pushed doses that arrived by `time` (unshifted) in the dose
// history, as the solve's handle_evid() does (#2587)
static inline void rxDfWalkSsLagApply(rxDfWalkState *w, double time) {
  rx_solving_options_ind *ind = w->ind;
  rx_solving_options *op = &op_global;
  rxDfSsLagArrivals *q = rxDfWalkSsLag(w);
  for (;;) {
    int k = -1;
    for (int j = 0; j < w->nSsLag; ++j) {
      double tj = q[j].t;
      if ((tj <= time || isSameTimeOp(tj, time)) && (k == -1 || tj < q[k].t)) k = j;
    }
    if (k == -1) return;
    rxDfSsLagArrivals *a = &(q[k]);
    double t = a->t + ind->curShift;
    if (ind->tlastS[a->cmt] != t) {
      ind->dosenum++;
      ind->tlast = t;
      ind->curDose = a->amt;
      ind->tlastS[a->cmt] = t;
      ind->curDoseS[a->cmt] = a->amt;
    }
    a->t += a->ii;
    if (--(a->n) == 0) q[k] = q[--(w->nSsLag)];
  }
}

// The modeled duration of a lagged steady-state record's infusion, from its
// companion start and stop, as handleSS() finds them; NA when not found
static inline double rxDfWalkSsLagModeledDur(rx_solving_options_ind *ind) {
  int b = handleTlastInlineDoseIndex(ind);
  if (b < 0 || b >= ind->ndoses) return NA_REAL;
  int bEvid = getEvid(ind, ind->idose[b]);
  double bDose = getDoseNumber(ind, b);
  int evid1 = bEvid - _rxRawFlg(bEvid) + EVID0_REGULAR;
  int evidOff = evid1 - 2*10000;
  int start = -1;
  for (int j = b + 1; j < ind->ndoses; ++j) {
    if (getIiNumber(ind, j) != 0.0) continue;
    int ev = getEvid(ind, ind->idose[j]);
    double d = getDoseNumber(ind, j);
    if (start == -1 && ev == evid1 && d == bDose) {
      start = j;
    } else if (ev == evidOff && d < 0.0) {
      if (start == -1) return NA_REAL;
      return getTime_(ind->idose[j], ind) - getTime_(ind->idose[start], ind);
    }
  }
  return NA_REAL;
}

// A steady-state dose record: a new steady state cancels the doses still to
// arrive (ss = 2 keeps them), and a lagged one with alag() > ii pushes the
// doses of its earlier intervals, which arrive after it (#2587)
static inline void rxDfWalkSsLagRecord(rxDfWalkState *w, double curT) {
  rx_solving_options_ind *ind = w->ind;
  int ss2 = ind->wh0 == EVID0_SS2 || ind->wh0 == EVID0_SS20;
  if (ind->wh0 == EVID0_SS || ind->wh0 == EVID0_SS0 || ind->wh0 == EVID0_SSINF ||
      (ss2 && w->rx->ss2cancelAllPending)) {
    w->nSsLag = 0;
  }
  rx_solving_options *op = &op_global;
  if (!(ind->wh0 == EVID0_SS0 || ind->wh0 == EVID0_SS20) ||
      ind->cmt < 0 || ind->cmt >= op->neq + op->extraCmt) return;
  double lag, ii;
  if (!rxSsLagSplit(ind, curT, &lag, &ii)) return;
  int overIi = (int)floor(lag / ii);
  double rem = lag - overIi * ii;
  if (overIi <= 0 || w->nSsLag >= w->capSsLag) return;
  double amt = getDoseIndex(ind, ind->idx), tinf = NA_REAL;
  if (!handleTlastInlineUpateDosingInformation(ind, &amt, &tinf) || !(amt > 0)) return;
  int modeled = ind->whI == EVIDF_MODEL_RATE_ON || ind->whI == EVIDF_MODEL_DUR_ON;
  int inf = modeled || ind->whI == EVIDF_INF_RATE || ind->whI == EVIDF_INF_DUR;
  if (modeled) tinf = rxDfWalkSsLagModeledDur(ind);
  // a modeled duration of 0 (its stop, after the companion start, doses 0) is
  // a bolus there
  if (ind->whI == EVIDF_MODEL_DUR_ON) {
    int b = handleTlastInlineDoseIndex(ind) + 2;
    if (b < ind->ndoses && getDoseNumber(ind, b) == 0.0) inf = 0;
  }
  // an infusion lasting ii is a constant rate: the solve pushes no starts
  if (inf && !ISNA(tinf) && isSameTimeOp(tinf, ii)) return;
  int n = overIi;
  // an infusion lagged a whole number of intervals starts its earliest dose
  // at the record (the record itself), the next one ii later
  if (inf && isSameTimeOp(rem, 0.0)) {
    rem = ii;
    n--;
  }
  if (n <= 0) return;
  rxDfSsLagArrivals *a = &(rxDfWalkSsLag(w)[w->nSsLag++]);
  a->t = curT + rem;
  a->ii = ii;
  a->amt = amt;
  a->n = n;
  a->cmt = ind->cmt;
}

// A dose record: its infusion type, the dull flags it clears and tlast
static inline void rxDfWalkDoseStart(rxDfWalkState *w, int evid, double *curT) {
  rx_solving_options_ind *ind = w->ind;
  getWh(evid, &(ind->wh), &(ind->cmt), &(ind->wh100), &(ind->whI), &(ind->wh0));
  switch (ind->whI) {
  case EVIDF_INF_RATE:
  case EVIDF_MODEL_DUR_ON:
  case EVIDF_MODEL_DUR_OFF:
  case EVIDF_MODEL_RATE_ON:
  case EVIDF_MODEL_RATE_OFF:
    w->dullRate = 0;
    break;
  case EVIDF_INF_DUR:
    w->dullDur = 0;
    break;
  }
  handleTlastInline(curT, ind);
  rxDfWalkSsLagRecord(w, *curT);
}

// addDosing = TRUE with subsetNonmem: whether the record is left out (an
// mtime() record, an infusion's modeled stop, a dose of no amount)
static inline bool rxDfWalkSubsetDrop(rxDfWalkState *w, int i, int evid) {
  if (isObs(evid) && evid >= 10) return true;
  if (!isDose(evid)) return false;
  int wh = 0, cmt = 0, wh100 = 0, whI = 0, wh0 = 0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) {
    w->dullRate = 0;
    return true;
  }
  if (whI == EVIDF_INF_RATE || whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON) {
    w->dullRate = 0;
  } else if (whI == EVIDF_INF_DUR) {
    w->dullDur = 0;
  }
  return rxDfRecordAmt(w->ind, i) <= 0;
}

// The resetno, evid, dose and time columns of the row at position i
static inline void rxDfWalkRowCols(rxDfWalkState *w, int i, int evid, double *out) {
  rx_solving_options_ind *ind = w->ind;
  out[RXDF_OUT_RESETNO] = w->resetno + 1;
  out[RXDF_OUT_EVID] = evid;
  if (w->doDose && w->nmevid && isObs(evid)) {
    out[RXDF_OUT_EVID] = (evid >= 10) ? evid + 91 : evid;
    out[RXDF_OUT_SS] = 0;
  } else if (w->doDose && w->nmevid) {
    rxDfWalkNmDose(w, evid, rxDfRecordAmt(ind, i), out);
    rxDfWalkNmAmt(w, i, out);
  } else if (w->doDose && !isObs(evid)) {
    out[RXDF_OUT_AMT] = rxDfRecordAmt(ind, i);
  }
  double t = getTime_(ind->ix[i], ind) + ind->curShift;
  if (evid == 3) {
    t -= w->rx->maxShift;
    if (fabs(t) < sqrt(DBL_EPSILON)) t = 0.0;
  }
  out[RXDF_OUT_TIME] = t;
}

// Check the walk state and output buffer, and reset the buffer
static inline bool rxDfWalkOutInit(rxDfWalkState *w, double *out, int nOut) {
  if (w == NULL || w->magic != RXDF_WALK_MAGIC) return false;
  if (out == NULL || nOut < RXDF_OUT_N) return false;
  for (int k = 0; k < RXDF_OUT_N; ++k) out[k] = NA_REAL;
  out[RXDF_OUT_SIMERR] = 0;
  out[RXDF_OUT_NEWIND] = 0;
  return true;
}

// Whether the record is an output row under addDosing
static inline int rxDfWalkOutRow(rxDfWalkState *w, int evid) {
  if (w->doDose) return 1;
  if (w->evid0 == 0) return isObs(evid);
  return w->evid0 == 1 && evid == 0;
}

// The row of simulated residuals after this record's
static inline int rxDfNextErr(bool updateErr, const double *out, int kk, int errNrow) {
  return (updateErr && out[RXDF_OUT_SIMERR] == 1.0) ? min2(kk + 1, errNrow - 1) : kk;
}

// Whether record position i only turns a compartment on for an evid 2 record of
// its row (rxOneRowAsPrev()), at which the outputs are evaluated
static inline bool rxDfWalkTurnOnOnly(rx_solving_options_ind *ind, int i) {
  if (rxOneRowKind(getEvid(ind, ind->ix[i])) != 1) return false;
  for (int j = i; rxOneRowAsPrev(ind, j); --j) {
    if (getEvid(ind, ind->ix[j - 1]) == 2) return true;
  }
  for (int j = i + 1; rxOneRowAsPrev(ind, j); ++j) {
    if (getEvid(ind, ind->ix[j]) == 2) return true;
  }
  return false;
}

// What the caller does with a record that is not an output row
static inline int rxDfWalkHidden(rx_solving_options_ind *ind, int i) {
  return rxDfWalkTurnOnOnly(ind, i) ? RXDF_SKIP : RXDF_LHS;
}

// Walk record position i (time order) of the subject; positions must be
// walked in order from 0.  Returns RXDF_SKIP, RXDF_LHS, RXDF_ROW or RXDF_KNOT
// (or RXDF_BAD) and fills out[0..RXDF_OUT_N-1].  The caller calls calc_lhs()
// for every record that is not RXDF_SKIP, writes a row for RXDF_ROW and sets the
// subject's newind to 2 when out[RXDF_OUT_NEWIND] is 1.
extern "C" int rxDfWalkStep(void *state, int i, double *out, int nOut) {
  rxDfWalkState *w = (rxDfWalkState*)state;
  if (!rxDfWalkOutInit(w, out, nOut)) return RXDF_BAD;
  rx_solving_options_ind *ind = w->ind;
  rxDfWalkReset(w, i);
  int evid = getEvid(ind, ind->ix[i]);
  w->evidPrev = evid;
  if (evid == 9) return RXDF_SKIP;
  double curT = w->countOnly ? NA_REAL : getTime_(ind->ix[i], ind);
  // the doses that arrived before a reset count, then it cancels the rest
  if (w->nSsLag > 0 && !w->countOnly) rxDfWalkSsLagApply(w, curT);
  if (evid == 3) w->nSsLag = 0;
  if (evid != 8 && isDose(evid) && !w->countOnly) rxDfWalkDoseStart(w, evid, &curT);
  out[RXDF_OUT_LHS_TIME] = curT;
  if (evid == 8) {
    out[RXDF_OUT_NEWIND] = 1;
    return RXDF_KNOT;
  }
  int outRow = rxDfWalkOutRow(w, evid);
  out[RXDF_OUT_SIMERR] = outRow;
  // a hidden record still advances newind, as in the solve (#1665)
  out[RXDF_OUT_NEWIND] = 1;
  if (w->subsetEvid && rxDfWalkSubsetDrop(w, i, evid)) return rxDfWalkHidden(ind, i);
  if (!outRow) return rxDfWalkHidden(ind, i);
  if (w->countOnly) return RXDF_ROW;
  rxDfWalkRowCols(w, i, evid, out);
  return RXDF_ROW;
}

extern "C" SEXP getDfLevels(const char *item, rx_solve *rx, R_xlen_t nrow) {
  int totN = rx->factorNames.n;
  int base = 0, curLen= rx->factorNs[0], curG=0;
  curLen= rx->factorNs[0];
  base += curLen;
  curLen = rx->factorNs[++curG];
  base += curLen;
  for (int i = 2; i < totN; ++i) {
    const char *curFactor = rx->factorNames.line[i];
    curLen = rx->factorNs[i];
    if (!strncmpci(item, curFactor, strlen(item))) {
      CharacterVector lvl(curLen);
      for (int j = 0; j < curLen; j++){
        SET_STRING_ELT(lvl, j,Rf_mkChar(rx->factors.line[base+j]));
      }
      IntegerVector val(Rcpp::no_init(nrow));
      Rf_setAttrib(val, R_LevelsSymbol, lvl);
      CharacterVector cls(1);
      SET_STRING_ELT(cls, 0, Rf_mkChar("factor"));
      Rf_setAttrib(val,R_ClassSymbol, cls);
      return val;
    }
    base += curLen;
  }
  NumericVector val(Rcpp::no_init(nrow));
  return wrap(val);
}

extern "C" void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);
extern int rxEtSensShift;

static inline void dfCountRowsForNmOutput(rx_solve *rx, int nsim, int nsub) {
  rx_solving_options_ind *ind;
  int ntimes, wh, cmt, wh100, whI, wh0, evid;
  int neq[2];
  rx->nr=0;
  for (int csim = 0; csim < nsim; csim++){
    for (int csub = 0; csub < nsub; csub++){
      neq[1] = csub+csim*nsub;
      ind = &(rx->subjects[neq[1]]);
      ind->id = neq[1];
      ntimes = ind->n_all_times;
      for (int i = 0; i < ntimes; i++){
        evid = getEvid(ind, ind->ix[i]);
        if (isHiddenEvid(evid)) continue; // not output in NONMEM
        if (isDose(evid)) {
          getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
          if (whI == EVIDF_MODEL_RATE_OFF  || whI == EVIDF_MODEL_DUR_OFF){
            continue;
          }
          if (rxDfRecordAmt(ind, i) <= 0) continue;
          rx->nr++;
        } else if (isObs(evid)) {
          rx->nr++;
        }
      }
    }
  }
}

extern "C" void setupFkeepCache();

// rxode2#1185: par_solve() prints each failed subject's reasons through the
// aggregator, which a model compiled under suppressMessages() silences
// (rxode2() records the setting when it compiles the model), so a
// non-converged inductive linearization also has to name itself in the
// condition the user sees -- the generic message gives no hint that 'hmax' is
// the knob.
static int rxDfIndLinNoConv(rx_solve *rx) {
  for (int solveid = 0; solveid < (int)(rx->nsub * rx->nsim); solveid++){
    if (rx->subjects[solveid].err & rxErrIndLinConverge) return 1;
  }
  return 0;
}

// Why rxode2_df() refuses the solve (an RXDF_REFUSE_* code), or
// RXDF_REFUSE_NONE when it lays the rows out (failed subjects NA-filled, with
// a warning).
static int rxDfRefusal(rx_solve *rx, rx_solving_options *op) {
  if (!op->badSolve) return RXDF_REFUSE_NONE;
  if (op->naTime) return RXDF_REFUSE_NA_TIME;
  // rxode2#1469: a model 'vv' cannot integrate is refused, not NA-filled
  for (int solveid = 0; solveid < (int)(rx->nsub * rx->nsim); solveid++){
    if (rx->subjects[solveid].err & rxErrVvNotPairs) return RXDF_REFUSE_VV;
  }
  if (rx->extraPushAbort) return RXDF_REFUSE_EXTRA_PUSH;
  if (rx->ssInfDurAbort == 2) return RXDF_REFUSE_SS_UNSUPPORTED;
  if (rx->ssInfDurAbort) return RXDF_REFUSE_SS_INF_DUR;
  // without an id, sim.id or resetno column no row could say which failed
  int nidCols = (rx->nsub > 1) + (rx->nsim > 1) + (rx->maxShift != 0.0);
  if (nidCols == 0) {
    return rxDfIndLinNoConv(rx) ? RXDF_REFUSE_INDLIN : RXDF_REFUSE_UNSOLVED;
  }
  return RXDF_REFUSE_NONE;
}

// Whether rxSolve() refuses the current solve rather than returning it (its
// RXDF_REFUSE_* code), so a package solving through rxode2 can hand the same
// problem to rxSolve() for its error
extern "C" int rxDfSolveRefused(rx_solve *rx) {
  return rxDfRefusal(rx, rx->op);
}

// Keep columns, as rxode2_df() makes them; shared with the rxDfKeep*() entry
// points downstream packages get through the function-pointer table.

// The typed column of keep item j (numeric, character, logical, factor or
// integer, with the data's attributes)
static SEXP rxDfKeepAlloc(int j, R_xlen_t n) {
  int curType = get_fkeepType(j);
  if (curType == 4) return assign_fkeepAttr(j, NumericVector(Rcpp::no_init(n)));
  if (curType == 1) return StringVector(n);
  if (curType == 5) return assign_fkeepAttr(j, LogicalVector(Rcpp::no_init(n)));
  IntegerVector cur(Rcpp::no_init(n));
  if (curType == 2) cur.attr("levels") = get_fkeepLevels(j);
  return assign_fkeepAttr(j, cur);
}

// An integer/logical keep value (`na` for a missing one)
static inline int rxDfKeepInt(double fv, int na) {
  return (ISNA(fv) || std::isnan(fv)) ? na : (int)(fv);
}

// A character keep value's 1-based level, 0 for NA
static inline int rxDfKeepStrIdx(double fv, int nLev) {
  int idx = (R_IsNA(fv) || std::isnan(fv)) ? 0 : (int)fv;
  if (idx < 0 || idx > nLev) idx = 0;
  return idx;
}

// The keep values of record position i of a subject whose data records start at
// internal row `fid`
static inline double rxDfKeepValue(int j, rx_solving_options_ind *ind, int fid, int i) {
  return get_fkeepRec(j, ind, fid, i);
}

// Set up the keep store for reading; returns the number of keep columns
extern "C" int rxDfKeepSetup(rx_solve *rx) {
  if (rx->nKeepF) setupFkeepCache();
  return rx->nKeepF;
}

// The first internal row of subject `solveid` (rxode2_df()'s curi)
extern "C" int rxDfKeepFirst(rx_solve *rx, int solveid) {
  int nsub = (int)rx->nsub;
  int first = (solveid / nsub) * nsub;
  int curi = 0;
  for (int s = first; s < solveid; ++s) curi += rx->subjects[s].n_all_times_orig;
  return curi;
}

// The keep values of the row at record position i, read at time t (the row's
// calc_lhs time) into out[0..nkeep-1]
extern "C" void rxDfKeepRow(rx_solve *rx, rx_solving_options_ind *ind, int solveid,
                            int fid, int i, double t, double *out) {
  int nkeep = rx->nKeepF;
  if (nkeep == 0) return;
  _update_par_ptr(t, solveid, rx, i);
  for (int j = 0; j < nkeep; ++j) out[j] = rxDfKeepValue(j, ind, fid, i);
}

// The keep columns from rxDfKeepRow() values (a numeric matrix, one row per
// output row): a named list typed as rxSolve() types them
extern "C" SEXP rxDfKeepCols(SEXP vals) {
  rx_solve *rx = &rx_global;
  int nkeep = rx->nKeepF;
  if (TYPEOF(vals) != REALSXP || Rf_ncols(vals) != nkeep) {
    (Rf_errorcall)(R_NilValue, "%s", _("keep values do not match the keep columns"));
  }
  rxProtect rx_protect;
  R_xlen_t n = Rf_nrows(vals);
  const double *v = REAL(vals);
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, nkeep));
  for (int j = 0; j < nkeep; ++j) {
    SEXP col = rxDfKeepAlloc(j, n);
    SET_VECTOR_ELT(ret, j, col);
    const double *vj = v + (R_xlen_t)j * n;
    switch (TYPEOF(col)) {
    case REALSXP:
      for (R_xlen_t r = 0; r < n; ++r) REAL(col)[r] = vj[r];
      break;
    case LGLSXP:
      for (R_xlen_t r = 0; r < n; ++r) LOGICAL(col)[r] = rxDfKeepInt(vj[r], NA_LOGICAL);
      break;
    case STRSXP: {
      SEXP lvl = rx_protect.protect(get_fkeepLevels(j));
      int nLev = Rf_length(lvl);
      for (R_xlen_t r = 0; r < n; ++r) {
        int idx = rxDfKeepStrIdx(vj[r], nLev);
        SET_STRING_ELT(col, r, idx == 0 ? NA_STRING : STRING_ELT(lvl, idx - 1));
      }
      break;
    }
    default:
      for (R_xlen_t r = 0; r < n; ++r) INTEGER(col)[r] = rxDfKeepInt(vj[r], NA_INTEGER);
    }
  }
  Rf_setAttrib(ret, R_NamesSymbol, get_fkeepn());
  return ret;
}

extern "C" int rxTteN(void);

SEXP rxode2_df(int doDose0, int doTBS, std::vector<int>& lvlI, bool isIdentity) {
  rx_solve *rx;
  rx = &rx_global;
  rx_solving_options *op = &op_global;

  int add_cov = rx->add_cov;
  int ncov = op->ncov;
  int ncov0 = rx->nCov0;
  int nkeep  = rx->nKeepF;
  int nlhs = op->nlhs;
  int nobs = rx->nobs - rx->nevid9;
  int nsim = (int)rx->nsim;
  int nall = rx->nall - rx->nevid9;
  int errNcol = rxGetErrsNcol();
  int errNrow = rxGetErrsNrow();

  if (op->nsvar != errNcol) {
    rxSolveFreeC();
    (Rf_errorcall)(R_NilValue, _("The simulated residual errors do not match the model specification (%d=%d)"),op->nsvar, errNcol);
  }
  int doDose;
  int evid0 = 0;
  int nmevid=0;
  int subsetEvid = 0;
  // rxSolve()'s code, for the record walk (doDose0 is rewritten below)
  const int doDoseWalk = doDose0;
  if (doDose0 == -1){
    nobs = rx->nobs2;
    doDose=0;
    evid0=1;
  } else if (doDose0 == 2 || doDose0 == 3){
    // rate dur ii ss
    doDose=1;
    nmevid=1;
    if (doDose0 == 3){
      subsetEvid=1;
      doDose0 = 2;
    }
  } else {
    doDose=doDose0;
  }
  int jj = 0;
  int nBadDose;
  int *BadDose;
  int *svar = rx->svar;
  int kk = 0;
  int wh, cmt, wh100, whI, wh0;
  int //dullEvid = 1,
    dullRate=1, dullDur=1,
    dullSS=1, dullIi=1;
  int nsub = (int)rx->nsub;
  IntegerVector rmState = rxStateIgnore(op->modNamePtr);
  int nPrnState =0;
  int i, j;
  int neq[2];
  double *scale;
  rx_solving_options_ind *ind;
  if (subsetEvid == 1){
    dfCountRowsForNmOutput(rx, nsim, nsub);
    if (rx->nr > (int64_t)INT_MAX) {
      rxSolveFreeC();
      (Rf_errorcall)(R_NilValue,
                     _("the output size (%lld rows) is too large for rxSolve to handle"),
                     (long long)rx->nr);
    }
  } else if (doDose == 1) {
    int64_t nrLong = (int64_t)nall * (int64_t)nsim;
    if (nrLong > (int64_t)INT_MAX) {
      rxSolveFreeC();
      (Rf_errorcall)(R_NilValue,
                     _("the output size (%lld rows) is too large for rxSolve to handle"),
                     (long long)nrLong);
    }
    rx->nr = nrLong;
  } else {
    // When evid_() pushed extra observation events during the solve, n_all_times grew beyond
    // n_all_times_orig, so we must count per-subject observations rather than using nobs*nsim.
    // For models without evid_() (indOwnAlloc=0), ix may not be fully initialised at this
    // point (sortInd runs during the solve pass, which may be skipped for neq==0 models),
    // so fall back to the nobs * nsim formula which is always correct in that case.
    bool anyPushed = false;
    for (int _cs = 0; _cs < nsim && !anyPushed; _cs++) {
      for (int _cb = 0; _cb < nsub && !anyPushed; _cb++) {
        if (rx->subjects[_cb + _cs * nsub].nPushedExtra > 0) anyPushed = true;
      }
    }
    int64_t nrLong;
    if (anyPushed) {
      // Count output rows from the grown n_all_times using the same predicate as subRowStart:
      // include doses when doDose==1, observations when doDose==0, etc.
      nrLong = 0;
      for (int _cs = 0; _cs < nsim; _cs++) {
        for (int _cb = 0; _cb < nsub; _cb++) {
          rx_solving_options_ind *_ind = &rx->subjects[_cb + _cs * nsub];
          for (int _i = 0; _i < _ind->n_all_times; _i++) {
            int _e = getEvid(_ind, _ind->ix[_i]);
            if (isObs(_e)) nrLong++;
          }
        }
      }
    } else {
      nrLong = (int64_t)nobs * (int64_t)nsim;
    }
    if (nrLong > (int64_t)INT_MAX) {
      rxSolveFreeC();
      (Rf_errorcall)(R_NilValue,
                     _("the output size (%lld rows) is too large for rxSolve to handle"),
                     (long long)nrLong);
    }
    rx->nr = nrLong;
  }
  scale = op->scale;
  neq[0] = op->neq;
  neq[1] = 0;
  for (i = 0; i < neq[0]; i++){
    nPrnState+= (1-rmState[i]);
  }
  // Mutiple ID data?
  int md = 0;
  if (rx->nsub > 1) md = 1;
  bool simSubjectPath = (rx->nsim > 1 && rx->nsub == 1);
  // Multiple simulation data?
  int sm = 0;
  if (rx->nsim > 1) sm = 1;
  int ncols =1+nPrnState + nlhs;
  int ncols2 = add_cov*(ncov+ncov0)+nkeep;
  int doseCols = 0;
  int nevid2col = 0;
  if (doDose){
    doseCols = 2;
  } else if (rx->hasEvid2 && doDose0 != -1) {
    // has evid=2 and not ignoring evid=2 (doDose != -1)
    nevid2col = 1;
  }
  int ms = 0;
  if (rx->maxShift != 0.0) ms = 1;
  int nidCols = md + sm + ms;
  int refusal = rxDfRefusal(rx, op);
  if (refusal != RXDF_REFUSE_NONE) rxSolveFreeC();
  switch (refusal) {
  case RXDF_REFUSE_NA_TIME: {
    int cmt = op->naTime/10;
    int errNo = op->naTime - 10*cmt;
    CharacterVector stateNames = rxStateNames(op->modNamePtr);
    if (errNo == rxErrNaTimeLag) {
      (Rf_errorcall)(R_NilValue,
                   _("'alag(%s)' and maybe more items produce NA (could depend on state values)"),
                   CHAR(STRING_ELT(stateNames, cmt)));
    } else if (errNo == rxErrNaTimeRate) {
      (Rf_errorcall)(R_NilValue,
                   _("'rate(%s)' and maybe more items produce NA (could depend on state values)"),
                   CHAR(STRING_ELT(stateNames, cmt)));
    } else if (errNo == rxErrNaTimeDur) {
      (Rf_errorcall)(R_NilValue,
                   _("'dur(%s)' and maybe more items produce NA (could depend on state values)"),
                   CHAR(STRING_ELT(stateNames, cmt)));
    } else if (errNo == rxErrNaTimeAmtI) {
      (Rf_errorcall)(R_NilValue,
                   _("'amt(%s)' calculation during infusion and maybe more items produce NA (could depend on state values)"),
                   CHAR(STRING_ELT(stateNames, cmt)));
    } else if (errNo == rxErrNaTimeAmt) {
      (Rf_errorcall)(R_NilValue,
                   _("'amt(%s)' calculation and maybe more items produce NA (could depend on state values)"),
                   CHAR(STRING_ELT(stateNames, cmt)));
    } else {
      (Rf_errorcall)(R_NilValue, _("NA time error %d"), errNo);
    }
    break;
  }
  case RXDF_REFUSE_VV:
    (Rf_errorcall)(R_NilValue, "%s",
                   _("method='vv' (Velocity Verlet) needs the ODE states ordered as coordinate-momentum pairs: with N=ceiling(nstates/2), d/dt(state i) must equal state N+i for i=1..N (an odd last coordinate must have d/dt()=0), and no infusion or turning off may change a coordinate's derivative; use another method"));
    break;
  case RXDF_REFUSE_EXTRA_PUSH:
    (Rf_errorcall)(R_NilValue,
      _("evid_() pushed more than maxExtra=%d events per individual; increase maxExtra in rxControl()/rxSolve()"),
      rx->maxExtra);
    break;
  case RXDF_REFUSE_SS_INF_DUR:
    (Rf_errorcall)(R_NilValue, "%s",
      _("specifying duration with a steady state constant infusion makes no sense"));
    break;
  case RXDF_REFUSE_SS_UNSUPPORTED:
    (Rf_errorcall)(R_NilValue, "%s",
      _("evid_() steady state needs 'ss' 1, 2 or 3 with 'ii' > 0, or a constant infusion ('ss' 1 or 3, 'ii' 0, 'amt' 0)"));
    break;
  case RXDF_REFUSE_INDLIN:
    (Rf_errorcall)(R_NilValue, "%s",
                   _("inductive linearization did not converge; loosen 'atol'/'rtol' or raise 'maxsteps'"));
    break;
  case RXDF_REFUSE_UNSOLVED:
    (Rf_errorcall)(R_NilValue, "%s", _("could not solve the system"));
    break;
  default:
    if (op->badSolve) {
      // some subjects failed; their rows are NA
      if (rxDfIndLinNoConv(rx)) {
        warning(_("some ID(s) did not converge the inductive linearization; These values are replaced with 'NA'; loosen 'atol'/'rtol' or raise 'maxsteps'"));
      } else {
        warning(_("some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'"));
      }
    }
  }
  // Pre-compute per-subject row counts before allocating output columns so
  // cov/keep columns can be sized to rowsPerSimUniform rather than rx->nr.
  int updateErr = (errNcol > 0) ? 1 : 0;
  int nsolve_df = nsim * nsub;
  std::vector<int> subRowStart(nsolve_df + 1, 0);
  std::vector<int> subKkStart(nsolve_df + 1, 0);
  std::vector<int> subCuriStart(nsolve_df + 1, 0);
  for (int _csim = 0; _csim < nsim; _csim++) {
    int _curi = 0;
    for (int _csub = 0; _csub < nsub; _csub++) {
      int _sid = _csim * nsub + _csub;
      subCuriStart[_sid] = _curi;
      _curi += rx->subjects[_sid].n_all_times_orig;
    }
  }
  // A countOnly walk writes only its own state and out buffer, so subjects are
  // counted independently; the totals are summed afterwards, in subject order.
  // One walk state per thread, its queue sized for every subject (#2595)
  int walkBytes = rxDfWalkInit(NULL, 0, rx, NULL, doDoseWalk, 0);
  std::vector<char> walkBuf;
  rxMemAssign(dfWalk, walkBuf, (size_t)walkBytes * (op->cores > 0 ? op->cores : 1), 0);
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(static) if (nsolve_df > 64)
#endif
  for (int _sid = 0; _sid < nsolve_df; _sid++) {
    rx_solving_options_ind *_sind = &rx->subjects[_sid];
    int _subRows = 0, _subKk = 0;
    int walkSlot = omp_get_thread_num();
    if (walkSlot < 0 || walkSlot >= op->cores) walkSlot = 0;
    void *_w = walkBuf.data() + (size_t)walkBytes * walkSlot;
    rxDfWalkInit(_w, walkBytes, rx, _sind, doDoseWalk, 1);
    double _wo[RXDF_OUT_N];
    for (int _ti = 0; _ti < _sind->n_all_times; _ti++) {
      int _wr = rxDfWalkStep(_w, _ti, _wo, RXDF_OUT_N);
      if (updateErr && _wo[RXDF_OUT_SIMERR] == 1.0) _subKk++;
      if (_wr == RXDF_SKIP || _wr == RXDF_KNOT) continue;
      if (_wr == RXDF_ROW) _subRows++;
    }
    subRowStart[_sid + 1] = _subRows;
    subKkStart[_sid + 1]  = _subKk;
  }
  for (int _sid = 0; _sid < nsolve_df; _sid++) {
    subRowStart[_sid + 1] += subRowStart[_sid];
    subKkStart[_sid + 1]  += subKkStart[_sid];
  }
  // subRowStart[nsolve_df] is the authoritative total row count; it uses the same
  // per-event predicate as the fill loop and correctly includes any extra events
  // pushed by evid_() that are not reflected in the nall/nobs estimates above.
  rx->nr = (int64_t)subRowStart[nsolve_df];
  bool uniformSimBlocks = false;
  int rowsPerSimUniform = 0;
  if (nsim > 1 && nsub > 0) {
    rowsPerSimUniform = subRowStart[nsub] - subRowStart[0];
    if (rowsPerSimUniform > 0) {
      uniformSimBlocks = true;
      for (int _sim = 1; _sim < nsim && uniformSimBlocks; _sim++) {
        int _from = _sim * nsub;
        int _rows = subRowStart[_from + nsub] - subRowStart[_from];
        if (_rows != rowsPerSimUniform) uniformSimBlocks = false;
      }
    }
  }
  // a tte() simulation re-times each simulated subject's own event records
  bool hasRuntimeEventMutation = rxTteN() > 0;
  for (int _sid = 0; _sid < nsolve_df && !hasRuntimeEventMutation; _sid++) {
    rx_solving_options_ind *_sind = &rx->subjects[_sid];
    if (_sind->nPushedExtra > 0) hasRuntimeEventMutation = true;
  }

  // Which id/sim.id slots the ALTREP block below replaces.  Decided once here,
  // from subRowStart (final above), and used both by the allocation loop and by
  // that block, so the two cannot disagree: a slot an ALTREP fills needs no
  // vector allocated for it at all.  nidCols is md + sm + ms, and only the
  // leading sim.id/id slots are ever replaced.
  bool altrepIdUniform = false;
  int altrepIdRows0 = 0;
  bool altrepIdSlot[3] = {false, false, false};
  if (nsolve_df > 1 && (md || sm)) {
    altrepIdRows0 = subRowStart[1] - subRowStart[0];
    if (altrepIdRows0 > 0) {
      altrepIdUniform = true;
      for (int _sid = 1; _sid < nsolve_df && altrepIdUniform; _sid++) {
        if (subRowStart[_sid + 1] - subRowStart[_sid] != altrepIdRows0) {
          altrepIdUniform = false;
        }
      }
    }
  }
  // the id column gets an ALTREP for integer ids that are 1:nsub, and for other
  // integer ids over more than one simulation; a character id keeps its vector
  bool altrepIdMd = altrepIdUniform && md && !lvlI.empty() &&
    (isIdentity || nsim > 1);
  if (altrepIdUniform) {
    int _slot = 0;
    if (sm) {
      altrepIdSlot[_slot] = true;
      _slot++;
    }
    if (altrepIdMd) altrepIdSlot[_slot] = true;
  }

  int ncol = ncols+ncols2+nidCols+doseCols+doTBS*4+5*nmevid*doDose+nevid2col;
  List df = List(ncol);
  // Allocate only the id/sim.id slots an ALTREP does not replace below.
  // Every column the fill loop writes in full is allocated with Rcpp::no_init:
  // Rcpp's default constructor zero-fills the whole vector serially, and the
  // parallel fill then overwrites every element of it.
  for (i = nidCols; i--;){
    if (i < 3 && altrepIdSlot[i]) continue;
    df[i] = IntegerVector(Rcpp::no_init((R_xlen_t)rx->nr));
  }
  i = nidCols;
  double *par_ptr;
  double *errs = rxGetErrs();
  if (doDose){
    //evid
    df[i++] = IntegerVector(Rcpp::no_init((R_xlen_t)rx->nr));
    if (nmevid){
      // cmt
      df[i++] = IntegerVector(Rcpp::no_init((R_xlen_t)rx->nr));
      // ss
      df[i++] = IntegerVector(Rcpp::no_init((R_xlen_t)rx->nr));
    }
    // amt
    df[i++] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
    if (nmevid) {
      // rate, dur, ii: the fill writes them right after amt, before time
      df[i++] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
      df[i++] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
      df[i++] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
    }
  } else if (nevid2col) {
    df[i++] = IntegerVector(Rcpp::no_init((R_xlen_t)rx->nr));
  }
  doseCols += nevid2col;
  CharacterVector paramNames = rxParamNames(op->modNamePtr);
  CharacterVector fkeepNames = get_fkeepn();
  CharacterVector lhsNames = rxLhsNames(op->modNamePtr);
  // time, after the dose columns (cmt, ss, rate, dur and ii under nmevid)
  int i0 = md + sm + ms + doseCols + 5*nmevid;
  df[i0] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
  i0++;

  // nlhs
  for (i = i0; i < i0+nlhs; i++){
    if (op->lhs_str[i-i0] == 1) {
      // factor; from string expression -- use whatever getDfLevels returns.
      // If no factor levels are registered (e.g. lhs_str corrupted by cens
      // memory overlap, or genuinely no levels), getDfLevels returns a
      // NumericVector; assigning it directly avoids a malformed factor.
      df[i] = getDfLevels(CHAR(STRING_ELT(lhsNames, i-i0)), rx, (R_xlen_t)rx->nr);
    } else {
      df[i] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
    }
  }
  i0+=nlhs;

  // Rest is numeric
  for (i = i0; i < ncols + doseCols + nidCols + 5*nmevid; i++){
    df[i] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
  }
  // These could be factors
  j = ncols + doseCols + nidCols + 5*nmevid;
  const char *charItem;
  int *par_cov = op->par_cov;
  SEXP tmp;
  for (i = 0; i < ncov*add_cov; i++){
    charItem =CHAR(STRING_ELT(paramNames, par_cov[i]-1));
    df[j++] = getDfLevels(charItem, rx, (R_xlen_t)rx->nr);
  }
  par_cov = rx->cov0;
  for (i = 0; i < ncov0*add_cov; i++){
    charItem =CHAR(STRING_ELT(paramNames, par_cov[i]));
    df[j++] = getDfLevels(charItem, rx, (R_xlen_t)rx->nr);
  }
  // The keep slots are allocated by rxDfKeepAlloc() just below, which knows
  // each keep item's real type; leave them empty here rather than allocating a
  // column that is replaced before anything reads it.
  for (i = 0; i < nkeep; i++){
    df[j++] = R_NilValue;
  }
  ncols += ncols2;
  // keep items (the same positions as the keep allocated by getDfLevels above;
  // use the same size here).
  j = 0;
  for (i = ncols + doseCols + nidCols + nmevid*5 - nkeep;
       i < ncols + doseCols + nidCols + nmevid*5;
       i++) {
    df[i] = rxDfKeepAlloc(j, (R_xlen_t)rx->nr);
    j++;
  }
  // tbs items
  for (i = ncols + doseCols + nidCols + nmevid*5;
       i < ncols + doseCols + nidCols + nmevid*5 + doTBS*4;
       i++) {
    df[i] = NumericVector(Rcpp::no_init((R_xlen_t)rx->nr));
  }
  // Now create the data frame
  // Pre-extract raw column data pointers -- safe as long as no R API calls
  // occur inside the parallel fill region below.
  // Note: strIdx below (a character keep's level indices) is R_alloc'd without
  // being initialised, as it was before the columns were: its rows are covered
  // by the same guard and writeLimit as the character keep column itself.
  std::vector<double*> colR(ncol, nullptr);
  std::vector<int*>    colI(ncol, nullptr);
  std::vector<int>     colType(ncol, 0);
  bool hasStrCol = false;
  for (int _c = 0; _c < ncol; _c++) {
    SEXP _col = VECTOR_ELT(df, _c);
    colType[_c] = TYPEOF(_col);
    switch (colType[_c]) {
    case REALSXP: colR[_c] = REAL(_col); break;
    case INTSXP:
    case LGLSXP:
      // Leave nullptr for ALTREP columns -- values are computed on-the-fly;
      // do not call INTEGER() which would materialise them.
      colI[_c] = ALTREP(_col) ? nullptr : INTEGER(_col);
      break;
    case STRSXP:  hasStrCol = true; break;
    default: break;
    }
  }
  // Pre-compute keep-column base df-index and build CHARSXP level caches for
  // any STRSXP keep columns.  SET_STRING_ELT is called directly inside the
  // OpenMP region (thread-safe when writing to disjoint row indices).
  int _jj_keep_base = ncols + doseCols + nidCols + nmevid*5 - nkeep;
  std::vector<SEXP *> strLevelCache(ncol, nullptr);
  std::vector<int>    strLevelCount(ncol, 0);
  std::vector<SEXP>   colSEXP(ncol, R_NilValue);
  std::vector<int *>  strIdx(ncol, nullptr);
  if (nkeep && hasStrCol) {
    for (int _j = 0; _j < nkeep; _j++) {
      int _jj = _jj_keep_base + _j;
      if (colType[_jj] == STRSXP) {
        colSEXP[_jj] = VECTOR_ELT(df, _jj);
        SEXP _lvl = get_fkeepLevels(_j);
        int _nLev = Rf_length(_lvl);
        strLevelCount[_jj] = _nLev;
        // 1-based: slot 0 = NA_STRING, slots 1..nLev = interned level CHARSXPs
        SEXP *_lc = (SEXP *)R_alloc(_nLev + 1, sizeof(SEXP));
        _lc[0] = NA_STRING;
        for (int _k = 0; _k < _nLev; _k++)
          _lc[_k + 1] = STRING_ELT(_lvl, _k);
        strLevelCache[_jj] = _lc;
        strIdx[_jj] = (int *)R_alloc((R_xlen_t)rx->nr, sizeof(int));
      }
    }
  }
  // Pre-compute LHS factor level counts for bounds checking in the fill loop.
  int _lhsColStart = nidCols + doseCols + 5*nmevid + 1; // +1 for time column
  std::vector<int> lhsLevelCount(nlhs, 0);
  for (int _lhsJ = 0; _lhsJ < nlhs; _lhsJ++) {
    if (op->lhs_str[_lhsJ] == 1) {
      SEXP _lhsCol = VECTOR_ELT(df, _lhsColStart + _lhsJ);
      SEXP _lvl = Rf_getAttrib(_lhsCol, R_LevelsSymbol);
      lhsLevelCount[_lhsJ] = (_lvl != R_NilValue) ? Rf_length(_lvl) : 0;
    }
  }
  // Use ALTREP compact sequences for id/sim.id when all subjects contribute
  // the same number of rows.  This avoids allocating and filling large integer
  // vectors for bookkeeping columns that are fully predictable.
  // Condition: nsolve_df > 0 and all per-solveid row counts are equal.
  bool useAltrepId = altrepIdUniform;
  {
    int rows0 = altrepIdRows0;
    if (useAltrepId) {
      bool mdFilled = false;
      int jj_alt = 0;
      if (sm) {
        int rows_per_sim = nsub * rows0;
        df[jj_alt] = rxode2_make_seqrep(nsim, rows_per_sim, (R_xlen_t)rx->nr);
        jj_alt++;
      }
      if (md) {
        if (altrepIdMd && isIdentity) {
          // Sequential integer IDs (1:nsub): seqrep or repint(seqrep, nsim).
          df[jj_alt] = rxode2_make_seqrep(nsub, rows0, (R_xlen_t)rx->nr);
          jj_alt++;
          mdFilled = true;
        } else if (altrepIdMd) {
          // Non-sequential integer IDs, multi-sim: build rep_int(base, nsim)
          // directly from lvlI.  Allocates only nsub*rows0 (one sim block) --
          // avoids the O(nr) fill + uniformity scan in the old rxData.cpp re-wrap.
          int baseLen = nsub * rows0;
          IntegerVector _bp(baseLen);
          for (int _s = 0; _s < nsub; _s++)
            for (int _r = 0; _r < rows0; _r++)
              _bp[_s * rows0 + _r] = lvlI[_s];
          RObject cur = rxode2_make_rep_int(_bp, nsim);
          df[jj_alt] = cur;
          jj_alt++;
          mdFilled = true;
        }
        // lvlI.empty() (character IDs): no ALTREP -- fill loop writes csub_par+1
        // and factor conversion in rxData.cpp attaches character levels.
        // !isIdentity && nsim==1: fill loop writes lvlI[csub_par] directly.
      }
      int jj_null = 0;
      if (sm) { colI[jj_null] = nullptr; jj_null++; }
      if (mdFilled) { colI[jj_null] = nullptr; }
    }
  }

  // Unified data-frame fill.  SET_STRING_ELT is called directly inside the
  // OpenMP region; it is safe because each thread writes to disjoint row indices.
  if (nkeep) setupFkeepCache();
  // In-model random draws (rxnorm() etc.) happen here, in calc_lhs(); seed each
  // subject by its position so they do not depend on the thread count (#1376).
  uint32_t seedDf = getRxLastSeed();
  // anything recorded before this loop was not raised by its own caller (a
  // parallel ind_solve() driver): only this loop's errors are raised below
  rxParErrClear();
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(dynamic,1)
#endif
    for (int solveid = 0; solveid < nsolve_df; solveid++) {
    try {
      setSeedEngLhs(seedDf, solveid);
      int csim     = solveid / nsub;
      int csub_par = solveid % nsub;
      int ii       = subRowStart[solveid];
      int kk       = (errNrow > 0) ? min2(subKkStart[solveid], errNrow - 1) : 0;
      int curi     = subCuriStart[solveid];
      int jj_p, j;
      // Shadow outer `ind` so that getSolve() macro works correctly.
      rx_solving_options_ind *ind = &(rx->subjects[solveid]);
      iniSubject(solveid, 1, ind, op, rx, update_inis);
      rxDrawTapeResumeLhs(ind);
      int ntimes_p    = ind->n_all_times;
      double *par_ptr_p = ind->par_ptr;
      int walkSlot = omp_get_thread_num();
      if (walkSlot < 0 || walkSlot >= op->cores) walkSlot = 0;
      void *w_p = walkBuf.data() + (size_t)walkBytes * walkSlot;
      rxDfWalkInit(w_p, walkBytes, rx, ind, doDoseWalk, 0);
      double o_p[RXDF_OUT_N];

      for (int i = 0; i < ntimes_p; i++) {
        int wr_p = rxDfWalkStep(w_p, i, o_p, RXDF_OUT_N);
        if (wr_p == RXDF_SKIP) {
          // a skipped output record still uses its simulated residuals
          kk = rxDfNextErr(updateErr, o_p, kk, errNrow);
          continue;
        }
        double curT = o_p[RXDF_OUT_LHS_TIME];
        if (wr_p == RXDF_KNOT) {
          // a lagged dose's knot is not output, but lag() of an lhs reads it
          if (nlhs) {
            rxDrawKeySet(ind, ind->ix[i], RX_DRAW_LHS);
            calc_lhs(solveid, curT, getSolve(i), ind->lhs);
            rxDrawKeyClear(ind);
          }
          // a record, as the solve counts it for newind
          ind->_newind = 2;
          continue;
        }
        if (updateErr) {
          for (j = 0; j < errNcol; j++) {
            par_ptr_p[svar[j]] = errs[errNrow*j + kk];
          }
          kk = rxDfNextErr(updateErr, o_p, kk, errNrow);
        }
        if (nlhs) {
          // replays the draws the solve made for this record (rxode2#1812)
          rxDrawKeySet(ind, ind->ix[i], RX_DRAW_LHS);
          calc_lhs(solveid, curT, getSolve(i), ind->lhs);
          rxDrawKeyClear(ind);
        }
        jj_p = 0;
        if (wr_p == RXDF_ROW) {
          if (sm) { if (colI[jj_p] != nullptr) colI[jj_p][ii] = csim + 1;                                   jj_p++; }
          if (md) {
            if (colI[jj_p] != nullptr) {
              colI[jj_p][ii] = lvlI.empty() ? csub_par + 1 : lvlI[csub_par];
            }
            jj_p++;
          }
          if (ms) { colI[jj_p][ii] = (int)o_p[RXDF_OUT_RESETNO]; jj_p++; }
          if (doDose) {
            colI[jj_p][ii] = (int)o_p[RXDF_OUT_EVID];
            jj_p++;
            if (nmevid) {
              // cmt, ss, then amt, rate, dur, ii
              colI[jj_p][ii] = ISNA(o_p[RXDF_OUT_CMT]) ? NA_INTEGER : (int)o_p[RXDF_OUT_CMT];
              jj_p++;
              colI[jj_p][ii] = (int)o_p[RXDF_OUT_SS];
              jj_p++;
              colR[jj_p][ii] = o_p[RXDF_OUT_AMT]; jj_p++;
              colR[jj_p][ii] = o_p[RXDF_OUT_RATE]; jj_p++;
              colR[jj_p][ii] = o_p[RXDF_OUT_DUR]; jj_p++;
              colR[jj_p][ii] = o_p[RXDF_OUT_II]; jj_p++;
            } else {
              colR[jj_p][ii] = o_p[RXDF_OUT_AMT];
              jj_p++;
            }
          } else if (nevid2col) {
            colI[jj_p][ii] = (int)o_p[RXDF_OUT_EVID]; jj_p++;
          }
          // time
          colR[jj_p][ii] = o_p[RXDF_OUT_TIME];
          jj_p++;
          // LHS
          if (nlhs) {
            for (j = 0; j < nlhs; j++) {
              if (op->lhs_str[j] == 1 && colType[jj_p] == INTSXP) {
                // Genuine factor column: write integer level index.
                int _lhsVal;
                if (ISNA(ind->lhs[j])) {
                  _lhsVal = NA_INTEGER;
                } else {
                  _lhsVal = (int)(ind->lhs[j]);
                  int _len = lhsLevelCount[j];
                  if (_lhsVal < 1 || _lhsVal > _len) _lhsVal = NA_INTEGER;
                }
                if (colI[jj_p] != nullptr) colI[jj_p][ii] = _lhsVal;
                jj_p++;
              } else {
                // Numeric column (including lhs_str==1 with no registered
                // factor levels -- getDfLevels returned NumericVector).
                if (colR[jj_p] != nullptr) colR[jj_p][ii] = ind->lhs[j];
                jj_p++;
              }
            }
          }
          // States
          if (nPrnState) {
            for (j = 0; j < neq[0]; j++) {
              if (!rmState[j]) {
                colR[jj_p][ii] = (getSolve(i))[j] / scale[j]; jj_p++;
              }
            }
          }
          // Covariates and keep
          int didUpdate_p = 0;
          if (add_cov*ncov > 0) {
            _update_par_ptr(curT, solveid, rx, ind->idx);
            didUpdate_p = 1;
            for (j = 0; j < add_cov*ncov; j++) {
              double tmpD = par_ptr_p[op->par_cov[j] - 1];
              if (colType[jj_p] == REALSXP) {
                colR[jj_p][ii] = tmpD;
              } else {
                colI[jj_p][ii] = (int)(tmpD);
              }
              jj_p++;
            }
          }
          if (add_cov*ncov0 > 0) {
            for (j = 0; j < add_cov*ncov0; j++) {
              if (colType[jj_p] == REALSXP) {
                colR[jj_p][ii] = ind->par_ptr[rx->cov0[j]];
              } else {
                colI[jj_p][ii] = (int)(ind->par_ptr[rx->cov0[j]]);
              }
              jj_p++;
            }
          }
          if (nkeep && didUpdate_p == 0) _update_par_ptr(curT, solveid, rx, ind->idx);
          for (j = 0; j < nkeep; j++) {
            double _fv = rxDfKeepValue(j, ind, curi, i);
            if (colType[jj_p] == REALSXP) {
              colR[jj_p][ii] = _fv;
            } else if (colType[jj_p] == STRSXP) {
              strIdx[jj_p][ii] = rxDfKeepStrIdx(_fv, strLevelCount[jj_p]);
            } else if (colType[jj_p] == LGLSXP) {
              colI[jj_p][ii] = rxDfKeepInt(_fv, NA_LOGICAL);
            } else {
              colI[jj_p][ii] = rxDfKeepInt(_fv, NA_INTEGER);
            }
            jj_p++;
          }
          if (doTBS) {
            colR[jj_p][ii] = ind->lambda; jj_p++;
            colR[jj_p][ii] = ind->yj; jj_p++;
            colR[jj_p][ii] = ind->logitLow; jj_p++;
            colR[jj_p][ii] = ind->logitHi; jj_p++;
          }
          ii++;
        }
        if (o_p[RXDF_OUT_NEWIND] == 1.0) ind->_newind = 2;
      }
      int dull_p[4];
      rxDfWalkDull(w_p, dull_p);
      if (!dull_p[0]) {
#pragma omp atomic write
        dullRate = 0;
      }
      if (!dull_p[1]) {
#pragma omp atomic write
        dullDur = 0;
      }
      if (!dull_p[2]) {
#pragma omp atomic write
        dullSS = 0;
      }
      if (!dull_p[3]) {
#pragma omp atomic write
        dullIi = 0;
      }
      if (updateErr) {
        for (j = 0; j < errNcol; j++) {
          par_ptr_p[svar[j]] = NA_REAL;
        }
      }
      ind->inLhs = 0;
    } catch (...) { rxParCatch(); }  // nothing leaves the OpenMP region
    } // end for (solveid)

    // Safely assign strings outside of OpenMP
    if (nkeep && hasStrCol) {
      for (int _j = 0; _j < nkeep; _j++) {
        int _jj = _jj_keep_base + _j;
        if (colType[_jj] == STRSXP && strIdx[_jj] != nullptr) {
          for (int _ii = 0; _ii < rx->nr; _ii++) {
            SET_STRING_ELT(colSEXP[_jj], _ii, strLevelCache[_jj][strIdx[_jj][_ii]]);
          }
        }
      }
    }

  rxParErrRaise();  // an error a subject recorded in the loop (par_solve.cpp)
  // Emit bad-dose warnings (R API not allowed inside the fill loop).
  for (int _csub = 0; _csub < nsub; _csub++) {
    rx_solving_options_ind *_ind = &(rx->subjects[_csub]); // csim==0 subjects
    nBadDose = _ind->nBadDose;
    BadDose  = _ind->BadDose;
    if (nBadDose) {
      for (i = 0; i < nBadDose; i++) {
        if (BadDose[i] > op->extraCmt) {
          // a number past the system is the data's own number shifted past the sensitivity compartments
          const int _shown = BadDose[i] > op->neq ? BadDose[i] - rxEtSensShift : BadDose[i];
          warning(_("dose to compartment %d ignored (not in system; 'id=%d')"), _shown, _csub+1);
        }
      }
    }
  }
  // Each simulation writes its own rows; a column that came out the same in
  // every simulation is then kept as one repeated block.  Which ones do cannot
  // be told beforehand: mtime(), alag(), modeled rate()/dur() and others move
  // the output times of a simulation, and with them the values read there.
  // Records added or moved during the solve: the columns stay materialized.
  if (uniformSimBlocks && !hasRuntimeEventMutation) {
    for (int _col = nidCols; _col < ncol; ++_col) {
      int _lhs = _col - _lhsColStart;
      int _state = _lhs - nlhs;
      // lhs and state columns are not compared
      if (_lhs >= 0 && _state < nPrnState) continue;
      SEXP cur = VECTOR_ELT(df, _col);
      if (rxCanRepBySim(cur, rowsPerSimUniform, nsim)) {
        SET_VECTOR_ELT(df, _col, rxRepFromFirstSim(cur, rowsPerSimUniform, nsim));
      }
    }
  }
  IntegerVector sexp_rownames = IntegerVector(2);
  sexp_rownames[0] = NA_INTEGER;
  sexp_rownames[1] = -(int)rx->nr;
  Rf_setAttrib(df, R_RowNamesSymbol, sexp_rownames);
  CharacterVector sexp_colnames = CharacterVector(ncol);
  jj = 0;
  if (sm){
    sexp_colnames[jj] = Rf_mkChar("sim.id");
    jj++;
  }
  // id
  if (md){
    sexp_colnames[jj] = Rf_mkChar("id");
    jj++;
  }
  if (ms) {
    sexp_colnames[jj] = Rf_mkChar("resetno");
    jj++;
  }

  if (doDose){
    sexp_colnames[jj] = Rf_mkChar("evid");
    jj++;
    if (nmevid){
      sexp_colnames[jj] = Rf_mkChar("cmt");
      jj++;
      sexp_colnames[jj] = Rf_mkChar("ss");
      jj++;
    }
    sexp_colnames[jj] = Rf_mkChar("amt");
    jj++;
    if (nmevid){
      sexp_colnames[jj] = Rf_mkChar("rate");
      jj++;
      sexp_colnames[jj] = Rf_mkChar("dur");
      jj++;
      sexp_colnames[jj] = Rf_mkChar("ii");
      jj++;
    }
  } else if (nevid2col) {
    sexp_colnames[jj] = Rf_mkChar("evid");
    jj++;
  }
  sexp_colnames[jj] = Rf_mkChar("time");
  jj++;

  // Put in LHS names
  for (i = 0; i < nlhs; i++){
    sexp_colnames[jj] = STRING_ELT(lhsNames,i);
    jj++;
  }
  // Put in state names
  CharacterVector stateNames = rxStateNames(op->modNamePtr);
  if (nPrnState){
    for (j = 0; j < neq[0]; j++){
      if (!rmState[j]){
        sexp_colnames[jj] = STRING_ELT(stateNames,j);
        jj++;
      }
    }
  }
  // Put in Cov names
  par_cov = op->par_cov;
  for (i = 0; i < ncov*add_cov; i++){
    SET_STRING_ELT(sexp_colnames,jj, STRING_ELT(paramNames, par_cov[i]-1));
    jj++;
  }
  par_cov = rx->cov0;
  for (i = 0; i < ncov0*add_cov; i++){
    SET_STRING_ELT(sexp_colnames,jj, STRING_ELT(paramNames, par_cov[i]));
    jj++;
  }
  for (i = 0; i < nkeep; i++){
    SET_STRING_ELT(sexp_colnames,jj, STRING_ELT(fkeepNames, i));
    jj++;
  }
  if (doTBS){
    SET_STRING_ELT(sexp_colnames, jj, Rf_mkChar("rxLambda"));
    jj++;
    SET_STRING_ELT(sexp_colnames, jj, Rf_mkChar("rxYj"));
    jj++;
    SET_STRING_ELT(sexp_colnames, jj, Rf_mkChar("rxLow"));
    jj++;
    SET_STRING_ELT(sexp_colnames, jj, Rf_mkChar("rxHi"));
    jj++;
  }
  Rf_setAttrib(df, R_NamesSymbol, sexp_colnames);
  List df2;
  if (nmevid) {
    int ncol2 = ncol - dullRate - dullDur-dullSS-dullIi;
    df2 = List(ncol2);
    CharacterVector sexp_colnames2 = CharacterVector(ncol2);
    jj = 0;
    kk = 0;
    if (sm){
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("sim.id"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    // id
    if (md){
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("id"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    if (ms) {
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("resetno"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++; kk++;
    }
    SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("evid"));
    SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
    jj++;kk++;
    SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("cmt"));
    SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
    jj++;kk++;
    if (dullSS){
      kk++;
    } else {
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("ss"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("amt"));
    SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
    jj++;kk++;
    if (dullRate){
      kk++;
    } else {
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("rate"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    if (dullDur){
      kk++;
    } else {
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("dur"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    if (dullIi){
      kk++;
    } else {
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("ii"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("time"));
    SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
    jj++;kk++;

    // Put in LHS names
    CharacterVector lhsNames2 = rxLhsNames(op->modNamePtr);
    for (i = 0; i < nlhs; i++){
      SET_STRING_ELT(sexp_colnames2, jj, STRING_ELT(lhsNames2,i));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    // Put in state names
    CharacterVector stateNames2 = rxStateNames(op->modNamePtr);
    if (nPrnState){
      for (j = 0; j < neq[0]; j++){
        if (!rmState[j]){
          SET_STRING_ELT(sexp_colnames2, jj, STRING_ELT(stateNames2,j));
          SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
          jj++;kk++;
        }
      }
    }
    // Put in Cov names
    CharacterVector paramNames2 = rxParamNames(op->modNamePtr);
    int *par_cov = op->par_cov;
    for (i = 0; i < ncov*add_cov; i++){
      SET_STRING_ELT(sexp_colnames2,jj, STRING_ELT(paramNames2, par_cov[i]-1));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    par_cov = rx->cov0;
    for (i = 0; i < ncov0*add_cov; i++){
      SET_STRING_ELT(sexp_colnames2,jj, STRING_ELT(paramNames2, par_cov[i]));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    for (i = 0; i < nkeep; i++){
      SET_STRING_ELT(sexp_colnames2,jj, STRING_ELT(fkeepNames, i));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++; kk++;
    }
    if (doTBS){
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("rxLambda"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("rxYj"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("rxLow"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
      SET_STRING_ELT(sexp_colnames2, jj, Rf_mkChar("rxHi"));
      SET_VECTOR_ELT(df2, jj, VECTOR_ELT(df, kk));
      jj++;kk++;
    }
    Rf_setAttrib(df2, R_NamesSymbol, sexp_colnames2);
    Rf_setAttrib(df2, R_RowNamesSymbol, sexp_rownames);
  } else {
    df2=df;
  }
  return wrap(df2);
}

// Test hook: solves the set-up solve (rxSolve(..., .setupOnly = 1L)), then walks
// every subject through the pointer table's slots 105-107, as a package linking
// to rxode2 does, and returns the rows' columns plus the dull flags.
extern "C" void par_solve(rx_solve *rx);
extern "C" SEXP _rxTestDfWalkSlots(SEXP ptrs, SEXP doDoseS) {
  typedef int (*init_t)(void *, int, rx_solve *, rx_solving_options_ind *, int, int);
  typedef int (*step_t)(void *, int, double *, int);
  typedef void (*dull_t)(const void *, int *);
  init_t init = (init_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 105));
  step_t step = (step_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 106));
  dull_t dullF = (dull_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 107));
  int doDose = Rf_asInteger(doDoseS);
  rx_solve *rx = &rx_global;
  rx_solving_options *op = &op_global;
  par_solve(rx);
  std::vector<double> col[RXDF_OUT_N];
  std::vector<int> id;
  int dull[4] = {1, 1, 1, 1};
  std::vector<char> buf((size_t)init(NULL, 0, rx, NULL, doDose, 0));
  double o[RXDF_OUT_N];
  for (int s = 0; s < (int)rx->nsub; ++s) {
    rx_solving_options_ind *ind = &(rx->subjects[s]);
    iniSubject(s, 1, ind, op, rx, update_inis);
    if (init(buf.data(), (int)buf.size(), rx, ind, doDose, 0) != 1) Rf_error("walk state rejected");
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (step(buf.data(), i, o, RXDF_OUT_N) != RXDF_ROW) continue;
      id.push_back(s + 1);
      for (int k = 0; k < RXDF_OUT_N; ++k) col[k].push_back(o[k]);
    }
    int d[4];
    dullF(buf.data(), d);
    for (int k = 0; k < 4; ++k) dull[k] = dull[k] && d[k];
  }
  List ret(RXDF_OUT_N + 2);
  CharacterVector nm(RXDF_OUT_N + 2);
  const char *names[RXDF_OUT_N] = {"lhsTime", "time", "resetno", "evid", "cmt", "ss", "amt",
                                   "rate", "dur", "ii", "simErr", "newind"};
  ret[0] = wrap(id);
  nm[0] = "id";
  for (int k = 0; k < RXDF_OUT_N; ++k) {
    ret[k + 1] = wrap(col[k]);
    nm[k + 1] = names[k];
  }
  ret[RXDF_OUT_N + 1] = IntegerVector::create(dull[0], dull[1], dull[2], dull[3]);
  nm[RXDF_OUT_N + 1] = "dull";
  ret.attr("names") = nm;
  return ret;
}

// Test hook: as _rxTestDfWalkSlots(), but returns the keep columns of the rows
// read through slots 108-111, and the getDfLevels() template (slot 112) of
// `lvlName` (NULL for none)
extern "C" SEXP _rxTestDfKeepSlots(SEXP ptrs, SEXP doDoseS, SEXP lvlName) {
  typedef int (*init_t)(void *, int, rx_solve *, rx_solving_options_ind *, int, int);
  typedef int (*step_t)(void *, int, double *, int);
  typedef int (*kset_t)(rx_solve *);
  typedef int (*kfirst_t)(rx_solve *, int);
  typedef void (*krow_t)(rx_solve *, rx_solving_options_ind *, int, int, int, double, double *);
  typedef SEXP (*kcols_t)(SEXP);
  typedef SEXP (*lvl_t)(const char *, rx_solve *, R_xlen_t);
  init_t init = (init_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 105));
  step_t step = (step_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 106));
  kset_t kset = (kset_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 108));
  kfirst_t kfirst = (kfirst_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 109));
  krow_t krow = (krow_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 110));
  kcols_t kcols = (kcols_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 111));
  lvl_t lvl = (lvl_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 112));
  int doDose = Rf_asInteger(doDoseS);
  rx_solve *rx = &rx_global;
  rx_solving_options *op = &op_global;
  par_solve(rx);
  int nkeep = kset(rx);
  std::vector<char> buf((size_t)init(NULL, 0, rx, NULL, doDose, 0));
  std::vector<double> row((size_t)nkeep + 1);
  double o[RXDF_OUT_N];
  int nr = 0;
  std::vector<std::vector<double> > cols((size_t)nkeep);
  for (int s = 0; s < (int)rx->nsub; ++s) {
    rx_solving_options_ind *ind = &(rx->subjects[s]);
    iniSubject(s, 1, ind, op, rx, update_inis);
    init(buf.data(), (int)buf.size(), rx, ind, doDose, 0);
    int fid = kfirst(rx, s);
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (step(buf.data(), i, o, RXDF_OUT_N) != RXDF_ROW) continue;
      krow(rx, ind, s, fid, i, o[RXDF_OUT_LHS_TIME], row.data());
      for (int j = 0; j < nkeep; ++j) cols[(size_t)j].push_back(row[(size_t)j]);
      nr++;
    }
  }
  rxProtect rx_protect;
  SEXP m = rx_protect.protect(Rf_allocMatrix(REALSXP, nr, nkeep));
  for (int j = 0; j < nkeep; ++j) {
    for (int r = 0; r < nr; ++r) REAL(m)[r + (R_xlen_t)j * nr] = cols[(size_t)j][(size_t)r];
  }
  SEXP keep = rx_protect.protect(kcols(m));
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(ret, 0, keep);
  if (!Rf_isNull(lvlName)) {
    SET_VECTOR_ELT(ret, 1, lvl(CHAR(STRING_ELT(lvlName, 0)), rx, 0));
  }
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(nm, 0, Rf_mkChar("keep"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("levels"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  return ret;
}

// Test hook: solves the set-up solve and returns slot 113's answer for it
extern "C" SEXP _rxTestDfRefusedSlot(SEXP ptrs) {
  typedef int (*refused_t)(rx_solve *);
  refused_t refused = (refused_t) R_ExternalPtrAddrFn(VECTOR_ELT(ptrs, 113));
  rx_solve *rx = &rx_global;
  par_solve(rx);
  return Rf_ScalarInteger(refused(rx));
}
