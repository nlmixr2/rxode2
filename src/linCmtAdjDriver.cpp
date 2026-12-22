// Driver of the linCmt costate sweep (rxode2lincmt::linCmtAdjSweep), see inst/include/rxode2LinCmtAdj.h.
#define STRICT_R_HEADERS
#define R_NO_REMAP
#define USE_FC_LEN_T
#include <cstddef>
#include "rxomp.h"
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2EventTranslate.h"
#include <R_ext/Rdynload.h>
extern "C" double getTime(int idx, rx_solving_options_ind *ind);
#include <atomic>
#include <cmath>
#include <vector>
#include <string>
#include <cstring>
#include <climits>
#include "linCmtAdjDriver.h"
#include "rxProtect.h"
#include "../inst/include/rxMemAlloc.h"

namespace {
// The layouts of rxode2lincmt's linCmtAdjApi.h and linCmtTape.h (plain C, rows read through linCmtAdjTapeRows)
struct LcArgs {
  int ncmt, oral, trans;
  const double *th;
  int nLane;
  const int *lane;
  int nSet, nObs;
  const int *obsRow;
  const double *seed;
  double *pbar, *rbar;
  int *tapeIdx;
  int nTape;
  int why;
};
struct LcRec { double dt, rd, rc; int ss; double tau, tinf, amt; int cmt; int carry; };
struct LcRow { LcRec rec; int idx; double before[4], after[4]; };

typedef void (*tapeFn_t)(struct rx_solving_options_ind_s *, int);
typedef const void *(*rowsFn_t)(struct rx_solving_options_ind_s *, int *);
typedef int (*sweepFn_t)(struct rx_solving_options_ind_s *, LcArgs *);
tapeFn_t lcTape = NULL;
rowsFn_t lcRows = NULL;
sweepFn_t lcSweep = NULL;
std::atomic<rxLcAdjCb_t> adjFn(NULL);
void *adjCtx = NULL;

// resolved afresh at every arming: a reloaded rxode2lincmt has its entry points elsewhere
void lcBind(void) {
  lcTape = (tapeFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTape");
  lcRows = (rowsFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTapeRows");
  lcSweep = (sweepFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjSweep");
}

int refuse(rxLcAdjReq *q, int why, const char *msg) {
  q->why = why;
  q->msg = msg;
  return 0;
}

// first tape row with record index > rec (the record's own row ends before its dose; the dose enters the next row)
int rowOf(const std::vector<int> &ti, int rec) {
  for (size_t k = 0; k < ti.size(); k++) if (ti[k] > rec) return (int)k;
  return -1;
}
}  // namespace

extern "C" {
int rxLcAdjActive(void) { return adjFn.load() != NULL; }

void rxode2LinCmtAdjSet(rxLcAdjCb_t fn, void *ctx) {
  adjCtx = ctx;
  // resolve rxode2lincmt's entry points here, on the calling (main) thread: rxLcAdjBegin() runs in the parallel
  // subject loop, which must only read the three function pointers
  if (fn != NULL) lcBind();
  adjFn.store(fn);
}

void rxLcAdjBegin(struct rx_solving_options_ind_s *ind) {
  if (adjFn.load() != NULL && lcTape != NULL) lcTape(ind, 1);
}

void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id) {
  rxLcAdjCb_t fn = adjFn.load();
  if (fn == NULL) return;
  fn(ind, id, adjCtx);
  if (lcTape != NULL) lcTape(ind, 0);
}
}

struct DoseIn {
  const double *dA, *dL, *dR, *dD;
};
static DoseIn doseIn(const rxLcAdjReq *q, int j) {
  const size_t o = (size_t)j * q->ncs;
  return DoseIn{q->dA ? q->dA + o : NULL, q->dLag ? q->dLag + o : NULL, q->dRate ? q->dRate + o : NULL,
                q->dDur ? q->dDur + o : NULL};
}
static double val(const double *v, int m) { return v ? v[m] : 0.0; }
// whether a dose input depends on any parameter (a row of zeros asks for nothing)
static bool dependsOn(const double *v, int ncs) {
  for (int m = 0; v != NULL && m < ncs; m++)
    if (v[m] != 0.0) return true;
  return false;
}

// the rate bars of a row on which a rate (central rc, depot rd) is on
static double rateBar(const LcRow &row, const double *rb) {
  return (row.rec.rc != 0.0 ? rb[4] : 0.0) + (row.rec.rd != 0.0 ? rb[5] : 0.0);
}

// the dose of record i of the subject's event order (extra doses, such as lagged ones, have a negative raw index)
static double recDose(const rx_solving_options_ind *ind, int raw) {
  return raw >= 0 ? ind->dose[raw] : ind->extraDoseDose[-1 - raw];
}
// the infusion stop records (a fixed infusion has +rate at its start and -rate at its stop; a stop sorts before a
// start at the same time), as positions in the event order
static std::vector<int> infStops(const rx_solving_options_ind *ind) {
  std::vector<int> st;
  for (int i = 0; i < ind->n_all_times; i++) {
    const int raw = ind->ix[i];
    if (getEvid(const_cast<rx_solving_options_ind *>(ind), raw) >= 10000 && recDose(ind, raw) < 0.0) st.push_back(i);
  }
  return st;
}

// whether another infusion record starts before record j's infusion stops (stop < 0: it never stops)
static bool infusionOverlaps(const rxLcAdjReq *q, int j, int stop) {
  for (int jj = 0; jj < q->nDose; jj++)
    if (jj != j && q->doseInf[jj] && q->doseRec[jj] > q->doseRec[j] && (stop < 0 || q->doseRec[jj] < stop)) return true;
  return false;
}

// the last row of an infusion starting at row k (record rec): up to its stop record when one follows (stop set), else
// while the rate stays on
static int infusionLastRow(const LcRow *rows, int nt, const std::vector<int> &ti, const std::vector<int> &stops,
                           int rec, int k, int &stop) {
  int ke = k;
  stop = -1;
  for (size_t s = 0; s < stops.size() && stop < 0; s++)
    if (stops[s] > rec) stop = stops[s];
  if (stop < 0) {
    while (ke + 1 < nt && (rows[ke + 1].rec.rd != 0.0 || rows[ke + 1].rec.rc != 0.0)) ke++;
  } else {
    while (ke + 1 < nt && ti[ke + 1] <= stop) ke++;
  }
  return ke;
}

// one infusion record: start bar of its first row, stop bar of the last row up to its stop record, rate bars of those
// rows. Another infusion starting before this one stops is not covered (two rates would add in the rows); a start
// where this one stops (the total rate changes at one time) is: the rows end at the stop record
static int chainInfusion(rxLcAdjReq *q, const LcRow *rows, int nt, const std::vector<int> &ti,
                         const std::vector<double> &rbar, const std::vector<int> &stops, int j, int k,
                         const DoseIn &d) {
  const bool ss = rows[k].rec.ss != 0;
  if (ss && dependsOn(d.dL, q->ncs)) return refuse(q, 23, "not covered: a lag time on a steady-state dose");
  if (rows[k].rec.rd == 0.0 && rows[k].rec.rc == 0.0)
    return refuse(q, 24, "not covered: an infusion record whose rate is not on the tape");
  int stop = -1;
  const int ke = infusionLastRow(rows, nt, ti, stops, q->doseRec[j], k, stop);
  if (stop >= 0 && rows[ke].rec.rd == 0.0 && rows[ke].rec.rc == 0.0)
    return refuse(q, 24, "not covered: an infusion record whose rate is not on the tape");
  if (infusionOverlaps(q, j, stop)) return refuse(q, 22, "not covered: overlapping infusions");
  double rBar = 0.0;
  for (int r = k; r <= ke; r++) rBar += rateBar(rows[r], &rbar[(size_t)r * 7]);
  const double sBar = rbar[(size_t)k * 7 + 2], eBar = rbar[(size_t)ke * 7 + 3];
  const double ssBar = ss ? rbar[(size_t)k * 7 + 6] : 0.0;  // the steady state moves with the duration
  for (int m = 0; m < q->ncs; m++)
    q->grad[m] += (sBar + eBar) * val(d.dL, m) + (eBar + ssBar) * val(d.dD, m) + rBar * val(d.dR, m);
  return 1;
}

// the row a dose record's bars sit on: a closed-form steady state has a zero-length row of its own record (after the
// record's advance row when carried), any other dose enters the first row after its record.  -1: after the last row;
// -2: that row is a later steady-state reset (ss = 1 replaces its record's advance row), which wipes the dose
static int doseRowOf(const LcRow *rows, int nt, const std::vector<int> &ti, int rec) {
  for (int r = nt - 1; r >= 0; r--)
    if (rows[r].idx == rec && rows[r].rec.ss != 0) return r;
  const int k = rowOf(ti, rec);
  return k >= 0 && rows[k].rec.ss != 0 && !rows[k].rec.carry ? -2 : k;
}

// the share of bolus j in the boluses entering tape row k: the row's lag bar is that of their sum (one landing time),
// and each bolus moves its own amount; 0 when several boluses there cancel (their sum's bar cannot be split)
static int bolusShare(const rx_solving_options_ind *ind, const rxLcAdjReq *q, const LcRow *rows, int nt,
                      const std::vector<int> &ti, int j, int k, double *share) {
  double tot = 0.0;
  int n = 0;
  for (int jj = 0; jj < q->nDose; jj++)
    if (!q->doseInf[jj] && doseRowOf(rows, nt, ti, q->doseRec[jj]) == k) {
      tot += recDose(ind, ind->ix[q->doseRec[jj]]);
      n++;
    }
  if (n <= 1) *share = 1.0;
  else if (tot != 0.0) *share = recDose(ind, ind->ix[q->doseRec[j]]) / tot;
  else return 0;
  return 1;
}

// the sweep reads a bolus's compartment off the amount it adds to row k: with a depot, a row where nothing arrives
// (f = 0) or boluses of different compartments arrive does not say whose dose bar the row holds
static bool bolusCmtKnown(const rx_solving_options_ind *ind, const rxLcAdjReq *q, const LcRow *rows, int nt,
                          const std::vector<int> &ti, int j, int k) {
  if (!q->oral || rows[k].rec.ss != 0) return true;  // a steady-state row carries its dose's compartment
  rx_solving_options_ind *in = const_cast<rx_solving_options_ind *>(ind);
  bool arrives = false;
  for (int c = 0; c < q->ncmt + q->oral; c++) {
    const double p = k > 0 ? rows[k - 1].after[c] : ind->linCmtIni[c], a = rows[k].before[c];
    if (std::fabs(a - p) > 1e-9 * std::fmax(std::fabs(a), std::fabs(p))) arrives = true;
  }
  const int ev = getEvid(in, ind->ix[q->doseRec[j]]);
  for (int jj = 0; jj < q->nDose; jj++)
    if (!q->doseInf[jj] && doseRowOf(rows, nt, ti, q->doseRec[jj]) == k && getEvid(in, ind->ix[q->doseRec[jj]]) != ev) return false;
  return arrives;
}

// one bolus record entering tape row k: the row's dose bar per unit amount, its share of the row's lag bar (0 with why
// set when not covered)
static int chainBolus(const rx_solving_options_ind *ind, rxLcAdjReq *q, const LcRow *rows, int nt,
                      const std::vector<int> &ti, const std::vector<double> &rbar, int j, int k, const DoseIn &d) {
  if (rows[k].rec.ss != 0 && dependsOn(d.dL, q->ncs))
    return refuse(q, 23, "not covered: a lag time on a steady-state dose");
  if ((d.dA != NULL || d.dL != NULL) && !bolusCmtKnown(ind, q, rows, nt, ti, j, k))
    return refuse(q, 25, "not covered: a bolus whose compartment the tape does not show");
  const double *rb = &rbar[(size_t)k * 7];
  double share = 1.0;
  if (d.dL != NULL && !bolusShare(ind, q, rows, nt, ti, j, k, &share))
    return refuse(q, 25, "not covered: a lag time on boluses that cancel at one time");
  const double lagBar = rb[1] * share;
  for (int m = 0; m < q->ncs; m++) q->grad[m] += rb[0] * val(d.dA, m) + lagBar * val(d.dL, m);
  return 1;
}

// the slot bars' chain into grad[ncs]
static void chainSlots(rxLcAdjReq *q, const std::vector<double> &pbar, int nSlot) {
  const int ncs = q->ncs;
  for (int m = 0; m < ncs; m++) q->grad[m] = 0.0;
  for (int s = 0; s < nSlot && q->dslot != NULL; s++)
    for (int m = 0; m < ncs; m++) q->grad[m] += pbar[s] * q->dslot[(size_t)s * ncs + m];
}

// the dose records' bars chained into grad[ncs] (0 with why set when not covered)
static int chainDoses(const rx_solving_options_ind *ind, rxLcAdjReq *q, const LcRow *rows, int nt,
                      const std::vector<int> &ti, const std::vector<double> &rbar) {
  const std::vector<int> stops = infStops(ind);
  for (int j = 0; j < q->nDose; j++) {
    const int k = doseRowOf(rows, nt, ti, q->doseRec[j]);
    if (k == -2 && q->doseInf[j]) return refuse(q, 25, "not covered: an infusion running into a steady-state reset");
    if (k < 0) continue;  // after the last observation, or wiped by a steady-state reset: no effect
    const DoseIn d = doseIn(q, j);
    if (q->doseInf[j]) {
      if (!chainInfusion(q, rows, nt, ti, rbar, stops, j, k, d)) return 0;
      continue;
    }
    if (!chainBolus(ind, q, rows, nt, ti, rbar, j, k, d)) return 0;
  }
  return 1;
}

// the chain of the sweep's bars into grad[ncs]: slots, then the dose records (0 with why set when not covered)
static int chainBars(const rx_solving_options_ind *ind, rxLcAdjReq *q, const LcRow *rows, int nt,
                     const std::vector<int> &ti, const std::vector<double> &pbar, const std::vector<double> &rbar,
                     int nSlot) {
  chainSlots(q, pbar, nSlot);
  return chainDoses(ind, q, rows, nt, ti, rbar);
}

// bolus records in the event order from lo (a row's own record: its dose enters after the row) up to before hi
static int bolusBetween(const rxLcAdjReq *q, int lo, int hi) {
  int n = 0;
  for (int j = 0; j < q->nDose; j++)
    if (!q->doseInf[j] && q->doseRec[j] >= lo && q->doseRec[j] < hi) n++;
  return n;
}

// the first record whose bolus row k's end amount does not hold (k = -1: none does): a row's own dose enters after
// it, except a steady-state row, which holds its own record's dose
static int firstAfterRow(const LcRow *rows, int k) {
  return k >= 0 ? rows[k].idx + (rows[k].rec.ss != 0) : -1;
}

// the central amount observation o sees when it has no tape row of its own (k: the last row up to it, -1 before the
// first): the boluses between row k and the next row land at the time of row k, so the amount is what row k ended
// with (before the first row: the initial amount) when they all follow the observation and what the next row starts
// from when they all precede it; 0 (why set) when the tape cannot tell (boluses on both sides, or before it with no
// row after them)
static int obsCenAmt(const rx_solving_options_ind *ind, rxLcAdjReq *q, const LcRow *rows, int nt, int k, int cen,
                     int obs, double *amt) {
  const int lo = firstAfterRow(rows, k), hi = k + 1 < nt ? rows[k + 1].idx : INT_MAX;
  const int pre = bolusBetween(q, lo, obs), post = bolusBetween(q, obs + 1, hi);
  if (post == 0 && k + 1 < nt) {
    *amt = rows[k + 1].before[cen];
    return 1;
  }
  if (pre == 0) {
    *amt = k >= 0 ? rows[k].after[cen] : ind->linCmtIni[cen];
    return 1;
  }
  if (k + 1 >= nt) return refuse(q, 25, "not covered: an observation behind a bolus at the time of the last tape row");
  return refuse(q, 25, "not covered: an observation between boluses at one time the tape does not separate");
}

// seeds on the central amount (and its lane sensitivities) and the direct 1/v1 term of C = A / v1 (0 with why set when
// an observation's amount is not on the tape)
static int buildSeed(const rx_solving_options_ind *ind, rxLcAdjReq *q, const LcRow *rows, int nt, int nA, int cen,
                     std::vector<double> &seed, std::vector<double> &direct) {
  const int nl1 = 1 + q->nLane;
  const double v1 = q->th[1];
  for (int o = 0; o < q->nObs; o++) {
    double *sd = &seed[((size_t)o * nA + cen) * nl1];
    sd[0] += q->wPred[o] / v1;
    for (int e = 0; e < q->nLane; e++) sd[1 + e] += q->wLane[(size_t)o * q->nLane + e];
    // an observation at the time of the row before it (an infusion stop, a bolus, another observation) has no row of
    // its own: the sweep seeds it on the last row up to it (before the first row, at the first record time, nothing
    // but this direct term depends on a slot there)
    int k = -1;
    for (int r = 0; r < nt && rows[r].idx <= q->obsRow[o]; r++) k = r;
    double cenAmt = 0.0;
    if (k >= 0 && rows[k].idx == q->obsRow[o]) cenAmt = rows[k].after[cen];
    else if (!obsCenAmt(ind, q, rows, nt, k, cen, q->obsRow[o], &cenAmt)) return 0;
    direct[1] -= q->wPred[o] * cenAmt / (v1 * v1);
  }
  return 1;
}

// every record index of the request is a record of the subject
static int recsOk(const rx_solving_options_ind *ind, rxLcAdjReq *q) {
  for (int o = 0; o < q->nObs; o++)
    if (q->obsRow[o] < 0 || q->obsRow[o] >= ind->n_all_times) return refuse(q, 1, "bad arguments");
  for (int j = 0; j < q->nDose; j++)
    if (q->doseRec[j] < 0 || q->doseRec[j] >= ind->n_all_times) return refuse(q, 1, "bad arguments");
  return 1;
}

// a reset, replace, multiply or compartment-off record sets amounts the sweep cannot tell from a dose
static bool setsAmounts(int ev) {
  if (ev == 3) return true;
  if (ev < 100) return false;
  int wh, cmt, wh100, whI, wh0;
  getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
  return whI == EVIDF_REPLACE || whI == EVIDF_MULT || wh0 == EVID0_OFF;
}

// what the driver does not serve, from the request and the records: a parameterization in which th[1] is not the
// central volume (trans 10: 1 / v = a + b + c; trans 11 with peripherals), and a record that sets amounts after a
// dose and before an observation (a reset before the first tape row is not seen by the sweep)
static int covered(const rx_solving_options_ind *ind, rxLcAdjReq *q) {
  if (q->trans == 10 || (q->trans == 11 && q->ncmt > 1))
    return refuse(q, 21, "not covered: a linCmt() parameterization without v as its second slot (trans 10, 11)");
  int last = -1;
  for (int o = 0; o < q->nObs; o++) last = q->obsRow[o] > last ? q->obsRow[o] : last;
  bool dosed = false;
  for (int i = 0; i < last; i++) {
    const int ev = getEvid(const_cast<rx_solving_options_ind *>(ind), ind->ix[i]);
    if (dosed && setsAmounts(ev)) return refuse(q, 26, "not covered: a reset, replace or multiply record after a dose");
    dosed = dosed || ev >= 100;
  }
  return 1;
}

static int checkReq(const rx_solving_options_ind *ind, rxLcAdjReq *q) {
  if (q->slotsTv) return refuse(q, 20, "not covered: time-varying linCmt slots (one slot set per subject only)");
  if (q->ncmt < 1 || q->ncmt > 3 || (q->oral != 0 && q->oral != 1) || q->nLane < 0 || q->nLane > 7 || q->ncs < 1 ||
      q->nObs < 0 || q->nDose < 0)
    return refuse(q, 1, "bad arguments");
  if (!recsOk(ind, q) || !covered(ind, q)) return 0;
  if (lcSweep == NULL) return refuse(q, 3, "rxode2lincmt has no adjoint sweep entry");
  return 1;
}

// an observation behind a bolus at the bolus's time has no row: the sweep seeds it on the row before the bolus, which
// misses the dose parameters' paths into that observation (a bolus listed after it at that time does not reach it; a
// steady-state dose's own row holds its dose)
static int checkObsAtDoses(rxLcAdjReq *q, const LcRow *rows, int nt) {
  for (int o = 0; o < q->nObs; o++) {
    int k = -1;
    for (int r = 0; r < nt && rows[r].idx <= q->obsRow[o]; r++) k = r;
    if (k >= 0 && rows[k].idx == q->obsRow[o]) continue;
    if (bolusBetween(q, firstAfterRow(rows, k), q->obsRow[o]) > 0)
      return refuse(q, 24, "not covered: an observation at the time of a dose whose parameters vary");
  }
  return 1;
}

// the sweep refused: its reason as the why code (0 with why set)
static int refuseSweep(rxLcAdjReq *q, const LcArgs &a) {
  static const char *m[] = {"", "the sweep refused its arguments",
                            "a dose in more than one compartment between two rows", "no tape"};
  return refuse(q, 30 + a.why, a.why >= 0 && a.why <= 3 ? m[a.why] : "sweep refused");
}

extern "C" int rxode2LinCmtAdjGrad(struct rx_solving_options_ind_s *ind, rxLcAdjReq *q) {
  q->why = 0;
  q->msg = "";
  if (!checkReq(ind, q)) return 0;
  const int nSlot = 2 * q->ncmt + q->oral, nA = q->ncmt + q->oral, cen = q->oral ? 1 : 0, nl1 = 1 + q->nLane;
  int nt = 0;
  const LcRow *rows = (const LcRow *) lcRows(ind, &nt);
  if (nt == 0)
    return refuse(q, 3,
                  "no tape: the subject was not solved with the tape on, or the tape refused a record it cannot follow "
                  "(an iterated or lagged steady state, a dose at a steady-state dose's time)");
  if ((q->dA || q->dLag || q->dRate || q->dDur) && !checkObsAtDoses(q, rows, nt)) return 0;
  std::vector<double> seed((size_t)q->nObs * nA * nl1, 0.0), pbar(nSlot, 0.0), rbar((size_t)nt * 7, 0.0);
  std::vector<int> ti(nt, 0);
  std::vector<double> direct(nSlot, 0.0);
  if (!buildSeed(ind, q, rows, nt, nA, cen, seed, direct)) return 0;
  LcArgs a = {q->ncmt, q->oral, q->trans, q->th, q->nLane, q->lane, 1, q->nObs, q->obsRow, seed.data(),
              pbar.data(), rbar.data(), ti.data(), 0, 0};
  if (!lcSweep(ind, &a)) return refuseSweep(q, a);
  if (a.nTape != nt) return refuse(q, 34, "tape rows and sweep rows differ");
  for (int s = 0; s < nSlot; s++) pbar[s] += direct[s];
  return chainBars(ind, q, rows, nt, ti, pbar, rbar, nSlot);
}

// ---- test hook (R helper .rxLinCmtAdjGrad): arms the callback with a request held in R vectors -------------------
namespace {
struct TestReq {
  std::vector<double> th, wPred, wLane, dslot, dA, dLag, dRate, dDur, grad;
  std::vector<int> obsRow, lane, doseRec, doseInf;
  rxLcAdjReq q;
  int ncs = 0, why = -1, nCalls = 0;
  std::string msg;
  std::vector<double> dump, dump2;  // per tape row: idx, rd, rc, ss
} tr;

template <class T> std::vector<T> vecOf(SEXP l, const char *nm);
template <> std::vector<double> vecOf<double>(SEXP l, const char *nm) {
  SEXP v = Rf_getAttrib(l, R_NamesSymbol);
  for (int i = 0; i < Rf_length(l); i++)
    if (!strcmp(CHAR(STRING_ELT(v, i)), nm)) {
      SEXP x = Rf_coerceVector(VECTOR_ELT(l, i), REALSXP);
      return std::vector<double>(REAL(x), REAL(x) + Rf_length(x));
    }
  return std::vector<double>();
}
template <> std::vector<int> vecOf<int>(SEXP l, const char *nm) {
  std::vector<double> d = vecOf<double>(l, nm);
  return std::vector<int>(d.begin(), d.end());
}
// an optional array is empty or has n values
bool sized(const std::vector<double> &v, size_t n) { return v.empty() || v.size() == n; }
// the spec's arrays have the sizes of the solved subject's records
bool specFits(const rxLcAdjReq &q) {
  const size_t nDc = (size_t)q.nDose * q.ncs, nSlot = 2 * (size_t)q.ncmt + (q.oral != 0);
  return (int)tr.wPred.size() == q.nObs && tr.wLane.size() == (size_t)q.nObs * q.nLane && tr.th.size() >= nSlot &&
         sized(tr.dslot, nSlot * q.ncs) && sized(tr.dA, nDc) && sized(tr.dLag, nDc) && sized(tr.dRate, nDc) &&
         sized(tr.dDur, nDc);
}
int testCb(struct rx_solving_options_ind_s *ind, int, void *) {
  tr.nCalls++;
  // the records of the solved subject: observations, dose records (lagged doses are their own records; the
  // infusion start has dose > 0, its stop dose < 0)
  tr.obsRow.clear(); tr.doseRec.clear(); tr.doseInf.clear();
  for (int i = 0; i < ind->n_all_times; i++) {
    int raw = ind->ix[i], ev = getEvid(ind, raw);
    tr.dump2.push_back(i); tr.dump2.push_back(ev); tr.dump2.push_back(getTime(raw, ind));
    if (ev == 0) tr.obsRow.push_back(i);
    else if (ev >= 10000) {
      if (recDose(ind, raw) > 0.0) { tr.doseRec.push_back(i); tr.doseInf.push_back(1); }
    } else if (ev >= 100) { tr.doseRec.push_back(i); tr.doseInf.push_back(0); }
  }
  rxLcAdjReq &q = tr.q;
  q.nObs = (int)tr.obsRow.size(); q.obsRow = tr.obsRow.data();
  q.nDose = (int)tr.doseRec.size(); q.doseRec = tr.doseRec.data(); q.doseInf = tr.doseInf.data();
  if (!specFits(q)) {
    tr.why = 1; tr.msg = "test hook: an array of the spec does not fit the solved records";
    return 0;
  }
  rxode2LinCmtAdjGrad(ind, &q);
  int nt = 0;
  const LcRow *rows = (const LcRow *) lcRows(ind, &nt);
  for (int k = 0; k < nt; k++) {
    tr.dump.push_back(rows[k].idx); tr.dump.push_back(rows[k].rec.rd);
    tr.dump.push_back(rows[k].rec.rc); tr.dump.push_back(rows[k].rec.ss);
  }
  tr.why = q.why;
  tr.msg = q.msg;
  return q.why == 0;
}
}  // namespace

extern "C" SEXP _rxTestLinCmtAdjArm(SEXP spec) {
  tr = TestReq();
  tr.th = vecOf<double>(spec, "th");
  tr.wPred = vecOf<double>(spec, "wPred");
  tr.wLane = vecOf<double>(spec, "wLane");
  tr.dslot = vecOf<double>(spec, "dslot");
  tr.dA = vecOf<double>(spec, "dA");
  tr.dLag = vecOf<double>(spec, "dLag");
  tr.dRate = vecOf<double>(spec, "dRate");
  tr.dDur = vecOf<double>(spec, "dDur");
  tr.lane = vecOf<int>(spec, "lane");
  std::vector<double> g = vecOf<double>(spec, "geo");  // ncmt oral trans ncs slotsTv
  if (g.size() < 5 || g[3] < 1 || tr.th.size() < 2) (Rf_error)("test hook: spec needs geo (5 values, ncs >= 1) and th");
  tr.ncs = (int)g[3];
  rxMemAssign(fixed, tr.grad, tr.ncs, 0.0);  // test-only request buffer
  rxLcAdjReq &q = tr.q;
  q = rxLcAdjReq();
  q.ncmt = (int)g[0]; q.oral = (int)g[1]; q.trans = (int)g[2]; q.ncs = tr.ncs; q.slotsTv = (int)g[4];
  q.th = tr.th.data();
  q.wPred = tr.wPred.data();
  q.nLane = (int)tr.lane.size(); q.lane = tr.lane.data(); q.wLane = tr.wLane.data();
  q.dslot = tr.dslot.empty() ? NULL : tr.dslot.data();
  q.dA = tr.dA.empty() ? NULL : tr.dA.data();
  q.dLag = tr.dLag.empty() ? NULL : tr.dLag.data();
  q.dRate = tr.dRate.empty() ? NULL : tr.dRate.data();
  q.dDur = tr.dDur.empty() ? NULL : tr.dDur.data();
  q.grad = tr.grad.data();
  rxode2LinCmtAdjSet(&testCb, NULL);
  return R_NilValue;
}

extern "C" SEXP _rxTestLinCmtAdjResult(void) {
  rxProtect rx_protect;
  rxode2LinCmtAdjSet(NULL, NULL);
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 7));
  SEXP g = rx_protect.protect(Rf_allocVector(REALSXP, tr.ncs));
  for (int i = 0; i < tr.ncs; i++) REAL(g)[i] = tr.grad[i];
  SET_VECTOR_ELT(ret, 0, g);
  SET_VECTOR_ELT(ret, 1, Rf_ScalarInteger(tr.why));
  SET_VECTOR_ELT(ret, 2, Rf_mkString(tr.msg.c_str()));
  SET_VECTOR_ELT(ret, 3, Rf_ScalarInteger(tr.nCalls));
  SEXP dm = rx_protect.protect(Rf_allocVector(REALSXP, tr.dump.size()));
  for (size_t i = 0; i < tr.dump.size(); i++) REAL(dm)[i] = tr.dump[i];
  SET_VECTOR_ELT(ret, 4, dm);
  SEXP dm2 = rx_protect.protect(Rf_allocVector(REALSXP, tr.dump2.size()));
  for (size_t i = 0; i < tr.dump2.size(); i++) REAL(dm2)[i] = tr.dump2[i];
  SET_VECTOR_ELT(ret, 5, dm2);
  // what this driver gets right, for callers that must not use an older one: rxode2lincmt's entry points are bound on
  // the calling thread, and an observation at the first record time keeps its direct volume term
  SEXP caps = rx_protect.protect(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(caps, 0, Rf_mkChar("mainBind"));
  SET_STRING_ELT(caps, 1, Rf_mkChar("firstObs"));
  SET_VECTOR_ELT(ret, 6, caps);
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 7));
  const char *n[] = {"grad", "why", "msg", "nCalls", "tape", "recs", "caps"};
  for (int i = 0; i < 7; i++) SET_STRING_ELT(nm, i, Rf_mkChar(n[i]));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  return ret;
}
