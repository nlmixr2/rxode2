#ifndef RXODE2_EVENT_TRANSLATE_H
#define RXODE2_EVENT_TRANSLATE_H

/* Result of translating one NONMEM/rxode2 event: 1 to 3 internal events.
 *
 * This header is shared by:
 *   src/etTran.cpp   - batch event-table translation
 *   inst/include/rxode2parseHandleEvid.h - runtime evid_() push
 */

/* Up to 5: an evid=4 reset plus a steady-state dose into a compartment with a
 * modeled alag(), which expands to four records (rxode2#1349). */
#define RX_TRANSLATED_EVENT_MAX 5

typedef struct {
  int    n;            /* number of output events, 1 to RX_TRANSLATED_EVENT_MAX:
                        * 1 bolus/obs/reset, 2 infusion start+stop, 3 evid=4
                        * reset + infusion start+stop, up to 5 for a reset plus
                        * a lagged steady-state infusion */
  int    evid[RX_TRANSLATED_EVENT_MAX];   /* internal rxode2 evid code(s) */
  double time[RX_TRANSLATED_EVENT_MAX];   /* event time(s) */
  double amt[RX_TRANSLATED_EVENT_MAX];    /* amounts (+amt/+rate, then -rate) */
  double ii[RX_TRANSLATED_EVENT_MAX];     /* ii values */
  int    isDose[RX_TRANSLATED_EVENT_MAX]; /* 1 if this event contributes an idose entry */
} rx_translated_event;

// EVID = 0; Observations
// EVID = 1; is illegal, but converted from NONMEM
// EVID = 2; Non-observation, possibly covariate
// EVID = 3; Reset ODE states to zero; Non-observation event
// EVID = 4; Reset and then dose event;  Illegal
// EVID = 8; Hidden covariate knot at a lagged dose's record time (not output)
// EVID = 9; Non-observation event to ini system at time zero; This is to set the INIs at the correct place.
// EVID = 10-99; mtime events (from ODE system)
// When EVID > 100
// EVID: ## # ## ##
//       c2 I c1 xx
// c2 = Compartment numbers over 100
//  I = Infusion Flag/ Special event flag
#define EVIDF_NORMAL 0

#define EVIDF_INF_RATE 1
#define EVIDF_INF_DUR  2

#define EVIDF_REPLACE  4
#define EVIDF_MULT     5

#define EVIDF_MODEL_DUR_ON   8
#define EVIDF_MODEL_DUR_OFF  6

#define EVIDF_MODEL_RATE_ON  9
#define EVIDF_MODEL_RATE_OFF 7
//      0 = no Infusion
//      1 = Infusion, AMT=rate (mg/hr for instance)
//      2 = Infusion, duration is fixed
//      4 = Replacement event
//      5 = Multiplication event
//      6 = Turn off modeled duration
//      7 = Turn off modeled rate compartment
//      8 = Duration is modeled, AMT=dose; Rate = AMT/(Modeled Duration) NONMEM RATE=-2
//      9 = Rate is modeled, AMT=dose; Duration = AMT/(Modeled Rate) NONMEM RATE=-1
// c1 = Compartment numbers below 99
// xx =  1, regular event (no lag time)
// xx =  2, An infusion/rate event that doesn't look for start/end of infusion AND does not apply lags
// xx =  8, possibly turn off steady state infusion with lag time (needed in case spans dur)
// xx =  9, steady state event SS=1 with lag time
// xx = 10, steady state event SS=1 (no lag)
// xx = 11, steady state event SS=3 (no lag); read as 10 by getWh()
// xx = 12, steady state event SS=3 with lag time; read as 9 by getWh()
// xx = 13, steady state constant infusion SS=3; read as 40 by getWh()
// xx = 19, steady state event at dose time (SS=2) with lag
// xx = 20, steady state event + last observed info (not lagged)
// xx = 21, steady state event at dose time (with absorption lag) + last observed info
// xx = 30, Turn off compartment
// xx = 40, Steady state constant infusion
// xx = 50, Phantom event, used for transit compartments
// xx = 60, Dose that does not track as a dose turn on system
// Steady state events need a II data item > 0
#define EVID0_REGULAR  1
#define EVID0_RATEADJ 2
#define EVID0_INFRM 8
#define EVID0_SS0 9
#define EVID0_SS 10
#define EVID0_SS3 11
#define EVID0_SS30 12
#define EVID0_SSINF3 13
#define EVID0_SS20 19
#define EVID0_SS2 20
#define EVID0_OFF 30
#define EVID0_SSINF 40
#define EVID0_PHANTOM 50
#define EVID0_ONDOSE 60

static inline void getWh(int evid, int *wh, int *cmt, int *wh100, int *whI, int *wh0) {
  *wh = evid;
  *cmt = 0;
  *wh100 = *wh / 100000;
  *whI   = *wh / 10000 - *wh100 * 10;
  *wh    = *wh - *wh100 * 100000 - (*whI - 1) * 10000;
  *wh0   = (*wh % 10000) / 100;
  *cmt   = *wh0 - 1 + *wh100 * 100;
  *wh0   = evid - *wh100 * 100000 - *whI * 10000 - *wh0 * 100;
  // ss = 3 (NONMEM) is ss = 1 seeded from the current state: everything but
  // handleSS() reads it as ss = 1 (rxode2#1728)
  if (evid >= 100 && *wh0 >= EVID0_SS3 && *wh0 <= EVID0_SSINF3) {
    *wh0 = (*wh0 == EVID0_SS3) ? EVID0_SS :
      ((*wh0 == EVID0_SS30) ? EVID0_SS0 : EVID0_SSINF);
  }
}

/* The flag of a translated record as written, before getWh() folds ss = 3 into ss = 1. */
static inline int _rxRawFlg(int evid) {
  return evid % 100;
}

/* Is this translated record an ss = 3 steady state? */
static inline int _rxIsSs3Evid(int evid) {
  int flg = _rxRawFlg(evid);
  return evid >= 100 && flg >= EVID0_SS3 && flg <= EVID0_SSINF3;
}

/* The ss = 3 form of a translated record carrying an ss = 1 flag (10, 9, 40). */
static inline int _rxSs3Evid(int evid) {
  if (evid < 100) return evid;
  int flg = _rxRawFlg(evid);
  int base = evid - flg;
  if (flg == EVID0_SS)    return base + EVID0_SS3;
  if (flg == EVID0_SS0)   return base + EVID0_SS30;
  if (flg == EVID0_SSINF) return base + EVID0_SSINF3;
  return evid;
}

/* The evid that orders records of one time: ss = 3 sorts as ss = 1, so the two
 * keep the order they came in (rxode2#3095). */
static inline int _rxSortEvid(int evid) {
  if (!_rxIsSs3Evid(evid)) return evid;
  int flg = _rxRawFlg(evid);
  return evid - flg + ((flg == EVID0_SS3) ? EVID0_SS :
                       ((flg == EVID0_SS30) ? EVID0_SS0 : EVID0_SSINF));
}

static inline int _rxEncodeEventCmt(int evid, int cmt) {
  int wh, oldCmt, wh100, whI, wh0;
  getWh(evid, &wh, &oldCmt, &wh100, &whI, &wh0);
  int cmt0 = cmt - 1;
  int cmt100 = cmt0 / 100;
  int cmt01 = cmt0 % 100 + 1;
  return cmt100 * 100000 + whI * 10000 + cmt01 * 100 + _rxRawFlg(evid);
}

/* Re-encode a translated event to a different compartment as a phantom
 * dose: the amount drives transit()/podo but is not added to the state.
 * Used when split() copies a bolus into a transitDose() compartment. */
static inline int _rxEncodeEventCmtPhantom(int evid, int cmt) {
  int wh, oldCmt, wh100, whI, wh0;
  getWh(evid, &wh, &oldCmt, &wh100, &whI, &wh0);
  int cmt0 = cmt - 1;
  int cmt100 = cmt0 / 100;
  int cmt01 = cmt0 % 100 + 1;
  return cmt100 * 100000 + whI * 10000 + cmt01 * 100 + EVID0_PHANTOM;
}

/* Re-encode a translated event to a different compartment as a plain
 * bolus: used when a phantom source is split and the target is not
 * itself a phantom compartment. */
static inline int _rxEncodeEventCmtRegular(int evid, int cmt) {
  int wh, oldCmt, wh100, whI, wh0;
  getWh(evid, &wh, &oldCmt, &wh100, &whI, &wh0);
  int cmt0 = cmt - 1;
  int cmt100 = cmt0 / 100;
  int cmt01 = cmt0 % 100 + 1;
  return cmt100 * 100000 + whI * 10000 + cmt01 * 100 + 1;
}

/* Dose flags a split can re-target: plain, lagged and steady-state
 * boluses (1/9/10/19/20). */
static inline int _rxIsSplittableFlg(int wh0) {
  return wh0 == 1 || wh0 == 9 || wh0 == 10 || wh0 == 19 || wh0 == 20;
}

/* Infusion flags a split can re-target: data infusions (RATE/DUR 1/2)
 * and modeled rate()/dur() starts and stops (8/9 and 7/6). */
static inline int _rxIsInfusionFlg(int whI) {
  return whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR ||
    whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_DUR_OFF ||
    whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_RATE_OFF;
}

static inline int _rxShouldSplitTranslatedBolus(int evid, int cmt, double amt, int splitCmt) {
  int wh, eventCmt, wh100, whI, wh0;
  getWh(evid, &wh, &eventCmt, &wh100, &whI, &wh0);
  if (splitCmt <= 0 || cmt != splitCmt || eventCmt + 1 != splitCmt || evid < 100 || amt <= 0.0) return 0;
  return whI == 0 && _rxIsSplittableFlg(wh0);
}

/* Re-encode a translated event to a different compartment AND infusion
 * flag; used when split() promotes a plain bolus record to a modeled
 * dur()/rate() infusion start or stop for a target compartment. */
static inline int _rxEncodeEventCmtInf(int evid, int cmt, int whInew) {
  int wh, oldCmt, wh100, whI, wh0;
  getWh(evid, &wh, &oldCmt, &wh100, &whI, &wh0);
  int cmt0 = cmt - 1;
  int cmt100 = cmt0 / 100;
  int cmt01 = cmt0 % 100 + 1;
  return cmt100 * 100000 + whInew * 10000 + cmt01 * 100 + _rxRawFlg(evid);
}

/* Can this translated record be split as an infusion?  Data-driven
 * infusions (RATE/DUR flags 1/2) and modeled rate()/dur() records
 * (flags 8/9) qualify, as do their stop records (flags 6/7 for modeled
 * stops; data-infusion stops carry the same flag with a negative amt),
 * so both members of a start/stop pair are re-targeted together. */
static inline int _rxShouldSplitTranslatedInfusion(int evid, int cmt, double amt, int splitCmt) {
  int wh, eventCmt, wh100, whI, wh0;
  getWh(evid, &wh, &eventCmt, &wh100, &whI, &wh0);
  if (splitCmt <= 0 || cmt != splitCmt || eventCmt + 1 != splitCmt || evid < 100 || amt == 0.0) return 0;
  if (!_rxIsInfusionFlg(whI)) return 0;
  return _rxIsSplittableFlg(wh0);
}

/* The steady-state flag carried by a dose, from its ss/ii/amt.  Shared so the
 * event table (src/etTran.cpp) and the runtime evid_() push
 * (_rxPushDose(), src/par_solve.cpp) cannot derive it differently. */
static inline int _rxDeriveFlg(int ss, double ii_val, double amt) {
  /* ss = 3 derives the ss = 1 flag; _rxSs3Evid() marks its records afterwards */
  if (ss == 3) ss = 1;
  if (ss == 1 && ii_val > 0)                 return EVID0_SS;
  if (ss == 2 && ii_val > 0)                 return EVID0_SS2;
  if (ss == 1 && ii_val == 0 && amt == 0.0)  return EVID0_SSINF;
  return EVID0_REGULAR;
}

/* Does 'addl' repeat this NONMEM evid?  An observation (0), an "other" record
 * (2) and a reset (3) are single events: etTran.cpp warns and ignores addl for
 * them (src/etTran.cpp, the 'addl' is ignored with ... warnings). */
static inline int _rxAddlApplies(int evid) {
  return !(evid == 0 || evid == 2 || evid == 3);
}

/* Number of occurrences a record expands to: itself plus its addl repeats. */
static inline int _rxAddlCount(double ii_val, int addl) {
  return (ii_val > 0.0 && addl > 0) ? addl + 1 : 1;
}

/* The flg and ii carried by occurrence 'rep' of an addl series (rep 0 is the
 * record itself, 1..addl its repeats), writing the ii to *iiOut.
 *
 * dropSs (etTrans()'s addlDropSs, always on for the push path): a repeat of a
 * steady-state record -- lagged (flg 9/19) or not (10/20) -- becomes a plain
 * dose, which also drops the lagged expansion since only flg 9/19 expands.  A
 * repeat never resets either: the caller translates evid 4 as its plain dose
 * for rep > 0, since the reset is emitted once, before the series.
 *
 * flg 40 is a constant infusion, which requires ii == 0 and so can never have
 * addl repeats; it is defined here only to keep the mapping total. */
static inline int _rxAddlOccurrence(int rep, int flg, double ii_val, int addl,
                                    int dropSs, double *iiOut) {
  int ssLike = (flg == EVID0_SS0 || flg == EVID0_SS20 || flg == EVID0_SS ||
                flg == EVID0_SS2 || flg == EVID0_SSINF);
  if (rep == 0) {
    *iiOut = ii_val;
    return flg;
  }
  if (dropSs && ssLike && flg != EVID0_SSINF) {
    *iiOut = 0.0;
    return EVID0_REGULAR;
  }
  *iiOut = ssLike ? ii_val : 0.0;
  return flg;
}

/* Whether the LAST record of occurrence 'rep' carries ii 0 rather than the
 * occurrence's own ii.  Only the first occurrence of a repeating, non
 * steady-state series does, which is where a repeated dose's ii stops meaning
 * anything: the repeats are already written out.  Its effect depends on the
 * dose shape -- a bolus is one record, so the bolus itself is zeroed, while an
 * infusion's last record is its off record, which carries ii 0 anyway and
 * leaves the on record's ii intact.  Shared so both engines reproduce it. */
static inline int _rxAddlZeroLastIi(int rep, int flg, double ii_val, int addl) {
  int ssLike = (flg == EVID0_SS0 || flg == EVID0_SS20 || flg == EVID0_SS ||
                flg == EVID0_SS2 || flg == EVID0_SSINF);
  return (rep == 0 && ii_val > 0.0 && addl > 0 && !ssLike);
}

/* Translate one NONMEM-style (evid 0-7) or classic rxode2 internal (evid>=100) event
 * into the rxode2 internal representation.
 *
 * Internal evid encoding (unchanged from existing rxode2 convention):
 *   internal_evid = cmt100*100000 + rateI*10000 + cmt99*100 + flg
 *   rateI: 0=bolus, 1=fixed rate, 2=fixed dur, 4=replace, 5=mult, 7=phantom, 8=model_dur, 9=model_rate
 *   flg:   1=regular, 10=SS1(ii>0), 20=SS2(ii>0), 40=SS1 const infusion
 *
 * For evid >= 100: passed through verbatim; isDose determined by flg = evid%100.
 * For evid == 0 or 2: observation row pushed, isDose=0.
 * For evid 1-7: translated from NONMEM semantics.
 */
/* Write the dose record into out->[k], plus its off record into out->[k+1] when
 * the dose needs one; returns the number of slots used (1 or 2).
 *
 * A fixed rate (rateI 1) or fixed duration (rateI 2) infusion stores the RATE as
 * its amount and is turned off by a -rate record at time + dur.  A modeled rate
 * (rateI 9) or modeled duration (rateI 8) stores the AMT instead and is turned
 * off by a companion record at the SAME time carrying the matching off rateI (7
 * and 6) and a regular flg -- updateRate()/updateDur() fill in that record's
 * rate and stop time once the model has been evaluated.  Either way the off
 * record has to sit immediately after the on record, which is what
 * handleTurnOnModeledRate()/handleTurnOnModeledDuration() and the
 * getDoseP1()/getAllTimesP1() macros require.
 *
 * flg 40 (a constant steady-state infusion) never turns off, modeled or not --
 * getTime__() skips the infusion-time calculation for that flg entirely, and
 * etTran.cpp emits no off record for it either.
 */
/* A steady-state dose into a compartment carrying a modeled alag() (flg 9 for
 * ss=1, 19 for ss=2).  The steady-state calculation itself must run UNLAGGED
 * -- getLag() (inst/include/rxode2parseGetTime.h) returns the unlagged time
 * for wh0 9/19 -- while the dose the subject actually receives is lagged, so
 * the record is expanded into an unlagged steady-state record plus the plain
 * flg-1 records that carry the lag.  Mirrors src/etTran.cpp's ssAtDoseTime
 * expansion exactly, in the same order (rxode2#1349):
 *
 *   bolus / replace / multiply : SS record, then the plain dose
 *   modeled rate or duration   : SS record, plain on, modeled off
 *   fixed rate or duration     : SS record, an INFRM (flg 8) off so the SS
 *                                record's own infusion is accounted for,
 *                                then the plain on/off pair
 *
 * The SS and INFRM records carry ii; the lagged plain records carry 0. */
static inline int
_rxTranslateSsLagDoseInto(rx_translated_event *out, int k, double time,
                          int cmt100, int cmt99, int rateI, int flg,
                          double amt, double useRate, double dur,
                          double ii_val) {
  int base = cmt100*100000 + cmt99*100;
  out->evid[k]   = base + rateI*10000 + flg;
  out->time[k]   = time;
  out->amt[k]    = (rateI == EVIDF_INF_RATE || rateI == EVIDF_INF_DUR) ? useRate : amt;
  out->ii[k]     = ii_val;
  out->isDose[k] = 1;
  if (rateI == EVIDF_INF_RATE || rateI == EVIDF_INF_DUR) {
    out->evid[k+1]   = base + rateI*10000 + EVID0_INFRM;
    out->time[k+1]   = time;
    out->amt[k+1]    = -useRate;
    out->ii[k+1]     = ii_val;
    out->isDose[k+1] = 1;
    out->evid[k+2]   = base + rateI*10000 + EVID0_REGULAR;
    out->time[k+2]   = time;
    out->amt[k+2]    = useRate;
    out->ii[k+2]     = 0.0;
    out->isDose[k+2] = 1;
    out->evid[k+3]   = base + rateI*10000 + EVID0_REGULAR;
    out->time[k+3]   = time + dur;
    out->amt[k+3]    = -useRate;
    out->ii[k+3]     = 0.0;
    out->isDose[k+3] = 1;
    return 4;
  }
  out->evid[k+1]   = base + rateI*10000 + EVID0_REGULAR;
  out->time[k+1]   = time;
  out->amt[k+1]    = amt;
  out->ii[k+1]     = 0.0;
  out->isDose[k+1] = 1;
  if (rateI == EVIDF_MODEL_RATE_ON || rateI == EVIDF_MODEL_DUR_ON) {
    int offI = (rateI == EVIDF_MODEL_RATE_ON) ? EVIDF_MODEL_RATE_OFF : EVIDF_MODEL_DUR_OFF;
    out->evid[k+2]   = base + offI*10000 + EVID0_REGULAR;
    out->time[k+2]   = time;
    out->amt[k+2]    = amt;
    out->ii[k+2]     = 0.0;
    out->isDose[k+2] = 1;
    return 3;
  }
  return 2;
}

/* A FIXED rate or duration infusion: its amount IS the rate. */
static inline int _rxIsFixedInf(int rateI) {
  return (rateI == EVIDF_INF_RATE || rateI == EVIDF_INF_DUR);
}

/* A MODELED rate or duration infusion: the model fills in the companion off
 * record once it has been evaluated. */
static inline int _rxIsModeledInf(int rateI) {
  return (rateI == EVIDF_MODEL_RATE_ON || rateI == EVIDF_MODEL_DUR_ON);
}

/* A steady-state constant infusion (flg 40) never turns off, so pairing it
 * with a duration -- modeled (rateI 8) or fixed (rateI 2) -- is meaningless
 * and is rejected (rxode2#1350); left alone it emits a rate-less record that
 * steady-states the compartment to zero.
 *
 * rateI 9 (modeled RATE) is legitimate at flg 40 -- it is the supported
 * spelling for a modeled constant infusion -- UNLESS it was reached via
 * infuseDur()'s duration slot (isDur set, meaning the caller wrote -1 into a
 * *duration*, NONMEM's "this was meant to be a modeled rate but landed in the
 * DUR column" mistake).  etTran.cpp rejects that same column mistake for the
 * event table; infuseDur() is the only push-path caller that can produce
 * rateI 9 with isDur set, since evid_()/infuse() always pass isDur 0. */
static inline int _rxSsInfWithDur(int rateI, int flg, int isDur) {
  return (flg == EVID0_SSINF &&
          (rateI == EVIDF_INF_DUR || rateI == EVIDF_MODEL_DUR_ON ||
           (rateI == EVIDF_MODEL_RATE_ON && isDur)));
}

static inline int
_rxTranslateDoseInto(rx_translated_event *out, int k, double time,
                     int cmt100, int cmt99, int rateI, int flg,
                     double amt, double useRate, double dur, double ii_val,
                     int isDur) {
  /* -1 tells the caller to reject the event rather than emit nonsense */
  if (_rxSsInfWithDur(rateI, flg, isDur)) return -1;
  if (flg == EVID0_SS0 || flg == EVID0_SS20) {
    return _rxTranslateSsLagDoseInto(out, k, time, cmt100, cmt99, rateI, flg,
                                     amt, useRate, dur, ii_val);
  }
  int base = cmt100*100000 + cmt99*100;
  out->evid[k]   = base + rateI*10000 + flg;
  out->time[k]   = time;
  out->amt[k]    = _rxIsFixedInf(rateI) ? useRate : amt;
  out->ii[k]     = ii_val;
  out->isDose[k] = 1;
  if (flg == EVID0_SSINF) return 1;  /* a constant infusion never turns off */
  if (_rxIsFixedInf(rateI)) {
    /* off at time + dur, taking the rate back off */
    out->evid[k+1]   = base + rateI*10000 + flg;
    out->time[k+1]   = time + dur;
    out->amt[k+1]    = -useRate;
    out->ii[k+1]     = 0.0;
    out->isDose[k+1] = 1;
    return 2;
  }
  if (_rxIsModeledInf(rateI)) {
    /* companion at the same time, filled in once the model is evaluated */
    int offI = (rateI == EVIDF_MODEL_RATE_ON) ? EVIDF_MODEL_RATE_OFF : EVIDF_MODEL_DUR_OFF;
    out->evid[k+1]   = base + offI*10000 + EVID0_REGULAR;
    out->time[k+1]   = time;
    out->amt[k+1]    = amt;
    out->ii[k+1]     = 0.0;
    out->isDose[k+1] = 1;
    return 2;
  }
  return 1;
}

/* One way this translator does NOT yet agree with etTran.cpp, only reachable
 * through the runtime evid_() push:
 *
 *   - A steady-state dose into a compartment carrying a modeled alag().
 *     etTran.cpp's ssAtDoseTime handling rewrites flg 10 -> 9 (and 20 -> 19) for
 *     such a compartment and expands the dose into a four record sequence (the
 *     flg 9 steady state start, an INFRM flg 8 record, then the lagged flg 1
 *     start and its stop).  flg 9 is not just bookkeeping -- getLag() returns
 *     the unlagged time for it.  A pushed dose gets the plain flg 10/20 pair,
 *     so its trajectory differs from the same regimen in the event table.
 *
 * A steady-state constant infusion (flg 40) carrying a duration, either
 * modeled (rate=-2) or fixed (isDur, which makes useRate = amt/dur), is
 * rejected below with out.n = -1 the same way etTran.cpp refuses it for the
 * event table (rxode2#1350) -- flg 40 never turns off (getTime__() skips the
 * infusion-time calculation for it and etTran.cpp emits no off record), so a
 * duration is meaningless and previously produced a lone flg 40 record with
 * no usable rate, silently steady-stating the compartment to zero.
 */
static inline rx_translated_event
_rxTranslateOneEvent(double time, int evid, int cmt, double amt,
                     double ii_val, int ss, double rate, int isDur,
                     int hasAlag) {
  rx_translated_event out;
  out.n = 0;
  for (int _i = 0; _i < RX_TRANSLATED_EVENT_MAX; ++_i) {
    out.evid[_i] = 0; out.time[_i] = 0; out.amt[_i] = 0;
    out.ii[_i] = 0; out.isDose[_i] = 0;
  }

  /* Classic rxode2 internal evid (>= 100): pass through verbatim.  A caller
   * can hand-encode this format directly (evid_()'s "evid" documents it as a
   * supported form), so the flg-40-plus-duration guard has to apply here too
   * -- otherwise a hand-encoded evid reproduces the exact silent-zero bug
   * this file otherwise rejects (rxode2#1350). */
  if (evid >= 100) {
    int _wh, _wCmt, _wh100, _whI, _flg;
    getWh(evid, &_wh, &_wCmt, &_wh100, &_whI, &_flg);
    if (_flg == EVID0_SSINF && (_whI == EVIDF_INF_DUR || _whI == EVIDF_MODEL_DUR_ON)) {
      out.n = -1;
      return out;
    }
    out.n         = 1;
    out.evid[0]   = evid;
    out.time[0]   = time;
    out.amt[0]    = amt;
    out.ii[0]     = ii_val;
    out.isDose[0] = (_flg == 1 || _flg == 10 || _flg == 20 || _flg == 40) ? 1 : 0;
    return out;
  }

  /* Compartment encoding.  A negative compartment turns that compartment off
   * (flg 30), the same signal etTran.cpp reads from a negative CMT column;
   * steady state is meaningless there, and etTran.cpp rejects the
   * combination outright. */
  int turnOff = (cmt < 0);
  if (turnOff) cmt = -cmt;
  int cmt100 = cmt / 100;
  int cmt99  = cmt % 100;

  /* rateI encoding (mirrors etTran.cpp) */
  int rateI = 0;
  double dur = 0.0, useRate = 0.0;
  if (rate > 0.0) {
    /* If isDur=1 and rate>0, rate carries fixed duration. */
    if (isDur) {
      rateI = 2;
      dur = rate;
      useRate = amt / dur;
    } else {
      rateI = 1;
      useRate = rate;
      dur = amt / rate;
    }
  }
  else if (rate == -1.0) { rateI = 9; }
  else if (rate == -2.0) { rateI = 8; }

  /* flg encoding (SS handling, mirrors etTran.cpp) */
  int flg = _rxDeriveFlg(ss, ii_val, amt);
  /* A steady-state dose into a compartment with a modeled alag() is marked
   * unlagged (flg 9/19) and expanded; etTran.cpp does the same rewrite from
   * mv[RxMv_alag] under ssAtDoseTime (rxode2#1349).  flg 1 and 40 are not
   * rewritten, matching etTran.cpp. */
  if (hasAlag) {
    if (flg == EVID0_SS)       flg = EVID0_SS0;
    else if (flg == EVID0_SS2) flg = EVID0_SS20;
  }
  if (turnOff) {
    /* n = -1 means "reject this event"; the caller decides how to report it.
     * Two things produce it: a steady state on a negative (turn-off)
     * compartment, here, and a constant-infusion steady state carrying a
     * duration, in _rxTranslateDoseInto(). */
    if (flg != EVID0_REGULAR) { out.n = -1; return out; }
    flg = EVID0_OFF;
    rateI = 0;
  }
  /* A FIXED rate/duration only makes an infusion out of a dose record;
   * etTran.cpp drops it to a bolus for every other evid (a modeled rate or
   * duration is kept, which is how a phantom infusion stays representable). */
  if (evid != 1 && evid != 4 &&
      (rateI == EVIDF_INF_RATE || rateI == EVIDF_INF_DUR)) {
    rateI = 0;
  }

  /* Switch on NONMEM evid */
  switch (evid) {
  case 0: case 2:
    /* Observation: one event, evid passes through */
    out.n         = 1;
    out.evid[0]   = evid;
    out.time[0]   = time;
    out.amt[0]    = amt;
    out.ii[0]     = ii_val;
    out.isDose[0] = 0;
    if (evid == 2 && !turnOff && cmt >= 1) {
      /* A zero dose turns the compartment back on, as etTran.cpp emits for an
       * EVID=2 row naming a real compartment.  Same encoding it uses
       * (cevid - flg + 60, where cevid carries flg 1), so the rate flag is
       * kept.  etTran.cpp also requires cmt <= baseSize; every compartment a
       * pushed evid_() can name is a declared state, so cmt >= 1 is the
       * reachable form of that test here. */
      out.evid[1]   = cmt100*100000 + rateI*10000 + cmt99*100 + 1 - flg +
        EVID0_ONDOSE;
      out.time[1]   = time;
      out.amt[1]    = 0.0;
      out.ii[1]     = 0.0;
      out.isDose[1] = 1;
      out.n         = 2;
    } else if (evid == 2 && turnOff) {
      /* a negative compartment turns it off instead */
      out.evid[0]   = cmt100*100000 + cmt99*100 + EVID0_OFF;
      out.amt[0]    = amt;
      out.isDose[0] = 1;
    }
    break;

  case 1:
    /* Dose: bolus or infusion */
    out.n = _rxTranslateDoseInto(&out, 0, time, cmt100, cmt99, rateI, flg,
                                 amt, useRate, dur, ii_val, isDur);
    break;

  case 7:
    /* Phantom/transit event.  A modeled rate/duration survives so the on/off
     * pair is emitted, matching etTran.cpp; a FIXED rate/duration is dropped
     * to a bolus, which is also what etTran.cpp does for any evid but 1/4. */
    {
      int phantomRateI = (rateI == EVIDF_MODEL_RATE_ON ||
                          rateI == EVIDF_MODEL_DUR_ON) ? rateI : 0;
      out.n = _rxTranslateDoseInto(&out, 0, time, cmt100, cmt99, phantomRateI,
                                   EVID0_PHANTOM, amt, useRate, dur, ii_val,
                                   isDur);
    }
    break;

  case 3:
    /* Reset */
    out.n         = 1;
    out.evid[0]   = 3;
    out.time[0]   = time;
    out.amt[0]    = 0.0;
    out.ii[0]     = 0.0;
    out.isDose[0] = 0;
    break;

  case 4:
    /* Reset + dose: the reset first, then the dose and any off record it needs */
    out.evid[0]   = 3;
    out.time[0]   = time;
    out.amt[0]    = 0.0;
    out.ii[0]     = 0.0;
    out.isDose[0] = 0;
    {
      int doseN = _rxTranslateDoseInto(&out, 1, time, cmt100, cmt99, rateI,
                                       flg, amt, useRate, dur, ii_val, isDur);
      out.n = (doseN < 0) ? -1 : 1 + doseN;
    }
    break;

  case 5:
    /* Replace.  Goes through the dose path so that a lagged steady state
     * (flg 9/19) expands the same way etTran.cpp expands it; for every other
     * flg this is the same single record as before. */
    out.n = _rxTranslateDoseInto(&out, 0, time, cmt100, cmt99, EVIDF_REPLACE,
                                 flg, amt, useRate, dur, ii_val, isDur);
    break;

  case 6:
    /* Multiply -- see case 5 */
    out.n = _rxTranslateDoseInto(&out, 0, time, cmt100, cmt99, EVIDF_MULT,
                                 flg, amt, useRate, dur, ii_val, isDur);
    break;

  default:
    break;
  }
  /* ss = 3: the steady-state record (not its lagged companions) is marked */
  if (ss == 3) {
    for (int _k = 0; _k < out.n; ++_k) out.evid[_k] = _rxSs3Evid(out.evid[_k]);
  }
  return out;
}

#endif /* RXODE2_EVENT_TRANSLATE_H */
