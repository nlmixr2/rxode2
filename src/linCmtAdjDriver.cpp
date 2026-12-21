// Driver of the linCmt costate sweep (rxode2lincmt::linCmtAdjSweep), see inst/include/rxode2LinCmtAdj.h.
#define STRICT_R_HEADERS
#define R_NO_REMAP
#define USE_FC_LEN_T
#include <cstddef>
#include "rxomp.h"
#include "../inst/include/rxode2.h"
#include <R_ext/Rdynload.h>
extern "C" double getTime(int idx, rx_solving_options_ind *ind);
#include <atomic>
#include <cmath>
#include <vector>
#include <string>
#include <cstring>
#include "linCmtAdjDriver.h"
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
struct LcRec { double dt, rd, rc; int ss; double tau, tinf, amt; int cmt; };
struct LcRow { LcRec rec; int idx; double before[4], after[4]; };

typedef void (*tapeFn_t)(struct rx_solving_options_ind_s *, int);
typedef const void *(*rowsFn_t)(struct rx_solving_options_ind_s *, int *);
typedef int (*sweepFn_t)(struct rx_solving_options_ind_s *, LcArgs *);
tapeFn_t lcTape = NULL;
rowsFn_t lcRows = NULL;
sweepFn_t lcSweep = NULL;
std::atomic<rxLcAdjCb_t> adjFn(NULL);
void *adjCtx = NULL;

bool lcBind(void) {
  if (lcSweep != NULL) return true;
  lcTape = (tapeFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTape");
  lcRows = (rowsFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjTapeRows");
  lcSweep = (sweepFn_t) R_GetCCallable("rxode2lincmt", "linCmtAdjSweep");
  return lcSweep != NULL;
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
  // subject loop, where the first lazy lcBind() would write the three function pointers from several threads
  if (fn != NULL) lcBind();
  adjFn.store(fn);
}

void rxLcAdjBegin(struct rx_solving_options_ind_s *ind) {
  if (adjFn.load() != NULL && lcBind()) lcTape(ind, 1);
}

void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id) {
  rxLcAdjCb_t fn = adjFn.load();
  if (fn == NULL) return;
  fn(ind, id, adjCtx);
  if (lcBind()) lcTape(ind, 0);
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

// the first infusion stop record after record t (-1: the infusion never stops)
static int infusionStop(const std::vector<int> &stops, int t) {
  for (size_t s = 0; s < stops.size(); s++)
    if (stops[s] > t) return stops[s];
  return -1;
}

// one infusion record: start bar of its first row, stop bar of the last row up to its stop record, rate bars of those
// rows. Another infusion starting before this one stops is not covered (two rates would add in the rows); a start
// where this one stops (the total rate changes at one time) is: the rows end at the stop record
static int chainInfusion(rxLcAdjReq *q, const LcRow *rows, int nt, const std::vector<int> &ti,
                         const double *rbar, double *grad, const std::vector<int> &stops, int j, int k,
                         const DoseIn &d) {
  if (rows[k].rec.ss != 0) return refuse(q, 23, "not covered: a modelled steady-state infusion");
  if (rows[k].rec.rd == 0.0 && rows[k].rec.rc == 0.0)
    return refuse(q, 24, "not covered: an infusion record whose rate is not on the tape");
  int ke = k;
  const int stop = infusionStop(stops, q->doseRec[j]);
  if (stop < 0) {
    while (ke + 1 < nt && (rows[ke + 1].rec.rd != 0.0 || rows[ke + 1].rec.rc != 0.0)) ke++;
  } else {
    while (ke + 1 < nt && ti[ke + 1] <= stop) ke++;
    if (rows[ke].rec.rd == 0.0 && rows[ke].rec.rc == 0.0)
      return refuse(q, 24, "not covered: an infusion record whose rate is not on the tape");
  }
  if (infusionOverlaps(q, j, stop)) return refuse(q, 22, "not covered: overlapping infusions");
  double rBar = 0.0;
  for (int r = k; r <= ke; r++) rBar += rateBar(rows[r], &rbar[(size_t)r * 7]);
  const double sBar = rbar[(size_t)k * 7 + 2], eBar = rbar[(size_t)ke * 7 + 3];
  for (int m = 0; m < q->ncs; m++)
    grad[m] += (sBar + eBar) * val(d.dL, m) + eBar * val(d.dD, m) + rBar * val(d.dR, m);
  return 1;
}

// the derivative of the a_l lane weights themselves: grad[m] += sum_o,l aSeed[o,l] sum_s g[o,s] d2slot[s,l,m]
static void secondOrderSlots(const rxLcAdjReq *q, double *grad, int nSlot, int set) {
  if (q->nEta < 1 || q->aSeed == NULL) return;
  const int ncs = q->ncs, nE = q->nEta;
  const double *as = q->aSeed + (size_t)set * q->nObs * nE;
  for (int o = 0; o < q->nObs; o++)
    for (int l = 0; l < nE; l++) {
      const double a = as[(size_t)o * nE + l];
      if (a == 0.0) continue;
      for (int s = 0; s < nSlot; s++) {
        const double w = a * q->g[(size_t)o * nSlot + s];
        const double *d2 = q->d2slot + ((size_t)s * nE + l) * ncs;
        for (int m = 0; m < ncs; m++) grad[m] += w * d2[m];
      }
    }
}

// the chain of a bolus dose (dose j, its row k) into grad[ncs]; 0 with why set when not covered
static int chainBolus(rxLcAdjReq *q, const LcRow *rows, const double *rbar, double *grad, int j, int k) {
  const DoseIn d = doseIn(q, j);
  if (rows[k].rec.ss != 0 && d.dL != NULL) return refuse(q, 23, "not covered: a lag time on a steady-state dose");
  const double *rb = &rbar[(size_t)k * 7];
  for (int m = 0; m < q->ncs; m++) grad[m] += rb[0] * val(d.dA, m) + rb[1] * val(d.dL, m);
  return 1;
}

// the slot bars' chain into grad[ncs]
static void firstOrderSlots(const rxLcAdjReq *q, const double *pbar, double *grad, int nSlot) {
  const int ncs = q->ncs;
  for (int s = 0; s < nSlot && q->dslot != NULL; s++)
    for (int m = 0; m < ncs; m++) grad[m] += pbar[s] * q->dslot[(size_t)s * ncs + m];
}

// the chain of every dose record into grad[ncs] (0 with why set when not covered)
static int chainDoses(rxLcAdjReq *q, const LcRow *rows, int nt, const std::vector<int> &ti,
                      const std::vector<int> &stops, const double *rbar, double *grad) {
  for (int j = 0; j < q->nDose; j++) {
    const int k = rowOf(ti, q->doseRec[j]);
    if (k < 0) continue;  // after the last observation: no effect
    if (q->doseInf[j]) {
      if (!chainInfusion(q, rows, nt, ti, rbar, grad, stops, j, k, doseIn(q, j))) return 0;
      continue;
    }
    if (!chainBolus(q, rows, rbar, grad, j, k)) return 0;
  }
  return 1;
}

// the chain of the sweep's bars into grad[ncs]: slots, then the dose records (0 with why set when not covered)
static int chainBars(rxLcAdjReq *q, const LcRow *rows, int nt, const std::vector<int> &ti,
                     const std::vector<int> &stops, const double *pbar, const double *rbar, double *grad, int nSlot,
                     int set) {
  const int ncs = q->ncs;
  for (int m = 0; m < ncs; m++) grad[m] = 0.0;
  firstOrderSlots(q, pbar, grad, nSlot);
  secondOrderSlots(q, grad, nSlot, set);
  return chainDoses(q, rows, nt, ti, stops, rbar, grad);
}

// the central amount at the observation at record idx (see buildSeed)
static double cenAmtAt(const LcRow *rows, int nt, int idx, int cen) {
  // an observation at the time of the row before it (an infusion stop, a bolus, another observation) has no row of
  // its own: its amount is what the last row up to it ended with, plus the dose that entered at that time
  int k = -1;
  for (int r = 0; r < nt && rows[r].idx <= idx; r++) k = r;
  // (before the first row, at the first record time: the amount the first row starts with)
  double cenAmt = k >= 0 ? rows[k].after[cen] : 0.0;
  if ((k < 0 || rows[k].idx != idx) && k + 1 < nt) cenAmt = rows[k + 1].before[cen];
  return cenAmt;
}

// seeds on the central amount (and its lane sensitivities) and the direct 1/v1 term of C = A / v1
static void buildSeed(const rxLcAdjReq *q, const LcRow *rows, int nt, int nA, int cen, int set, double *seed,
                      double *direct) {
  const double *wPred = q->wPred + (size_t)set * q->nObs;
  const double *wLane = q->wLane + (size_t)set * q->nObs * q->nLane;
  const int nl1 = 1 + q->nLane;
  const double v1 = q->th[1];
  for (int o = 0; o < q->nObs; o++) {
    double *sd = &seed[((size_t)o * nA + cen) * nl1];
    sd[0] += wPred[o] / v1;
    for (int e = 0; e < q->nLane; e++) sd[1 + e] += wLane[(size_t)o * q->nLane + e];
    direct[1] -= wPred[o] * cenAmtAt(rows, nt, q->obsRow[o], cen) / (v1 * v1);
  }
}

static int checkReq(rxLcAdjReq *q) {
  if (q->slotsTv) return refuse(q, 20, "not covered: time-varying linCmt slots (one slot set per subject only)");
  if (q->ncmt < 1 || q->ncmt > 3 || q->nLane < 0 || q->nLane > 7 || q->ncs < 1)
    return refuse(q, 1, "bad arguments");
  if (q->nEta > 0 && q->aSeed != NULL && (q->g == NULL || q->d2slot == NULL))
    return refuse(q, 2, "an aSeed needs g and d2slot");
  if (!lcBind()) return refuse(q, 3, "rxode2lincmt has no adjoint sweep entry");
  return 1;
}

// an observation behind a dose at the dose's time has no row: the seed sits on the row before the dose, which
// misses the dose parameters' paths into that observation
static int checkDoseObsRows(rxLcAdjReq *q, const LcRow *rows, int nt, int nA) {
  for (int o = 0; o < q->nObs; o++) {
    int k = -1;
    for (int r = 0; r < nt && rows[r].idx <= q->obsRow[o]; r++) k = r;
    if (k < 0 || k + 1 >= nt || rows[k].idx == q->obsRow[o]) continue;
    for (int j = 0; j < nA; j++)
      if (rows[k + 1].before[j] != rows[k].after[j])
        return refuse(q, 24, "not covered: an observation at the time of a dose whose parameters vary");
  }
  return 1;
}

// the refusal for a sweep that returned why (0: ok)
static int sweepRefusal(rxLcAdjReq *q, int why) {
  static const char *m[] = {"", "the sweep refused its arguments",
                            "a dose in more than one compartment between two rows", "no tape"};
  return refuse(q, 30 + why, why >= 0 && why <= 3 ? m[why] : "sweep refused");
}

extern "C" int rxode2LinCmtAdjGrad(struct rx_solving_options_ind_s *ind, rxLcAdjReq *q) {
  q->why = 0;
  q->msg = "";
  if (!checkReq(q)) return 0;
  const int nSlot = 2 * q->ncmt + q->oral, nA = q->ncmt + q->oral, cen = q->oral ? 1 : 0, nl1 = 1 + q->nLane;
  int nt = 0;
  const LcRow *rows = (const LcRow *) lcRows(ind, &nt);
  if (nt == 0) return refuse(q, 3, "no tape: the subject was not solved with the tape on");
  if ((q->dA || q->dLag || q->dRate || q->dDur) && !checkDoseObsRows(q, rows, nt, nA)) return 0;
  const int nS = q->nSet > 1 ? q->nSet : 1;   // seed sets: one costate pass each over the one tape
  const size_t sz = (size_t)q->nObs * nA * nl1;
  std::vector<double> seed(sz * nS, 0.0), pbar((size_t)nSlot * nS, 0.0), rbar((size_t)nt * 7 * nS, 0.0);
  std::vector<int> ti(nt, 0);
  std::vector<double> direct((size_t)nSlot * nS, 0.0);
  for (int s = 0; s < nS; s++) buildSeed(q, rows, nt, nA, cen, s, &seed[sz * s], &direct[(size_t)nSlot * s]);
  LcArgs a = {q->ncmt, q->oral, q->trans, q->th, q->nLane, q->lane, nS, q->nObs, q->obsRow, seed.data(),
              pbar.data(), rbar.data(), ti.data(), 0, 0};
  if (!lcSweep(ind, &a)) return sweepRefusal(q, a.why);
  if (a.nTape != nt) return refuse(q, 34, "tape rows and sweep rows differ");
  for (size_t i = 0; i < pbar.size(); i++) pbar[i] += direct[i];
  const std::vector<int> stops = infStops(ind);
  for (int s = 0; s < nS; s++)
    if (!chainBars(q, rows, nt, ti, stops, &pbar[(size_t)nSlot * s], &rbar[(size_t)nt * 7 * s],
                   q->grad + (size_t)s * q->ncs, nSlot, s))
      return 0;
  return 1;
}

// ---- test hook (R helper .rxLinCmtAdjGrad): arms the callback with a request held in R vectors -------------------
namespace {
struct TestReq {
  std::vector<double> th, wPred, wLane, dslot, aSeed, gFwd, d2slot, dA, dLag, dRate, dDur, grad;
  std::vector<int> obsRow, lane, doseRec, doseInf;
  rxLcAdjReq q;
  int ncs = 0, nSet = 1, why = -1, nCalls = 0;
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
int testCb(struct rx_solving_options_ind_s *ind, int id, void *) {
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
  if ((int)tr.wPred.size() != q.nObs * tr.nSet || (tr.dA.size() && (int)tr.dA.size() != q.nDose * q.ncs)) {
    tr.why = 1; tr.msg = "test hook: observation or dose count differs from the spec";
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
  tr.aSeed = vecOf<double>(spec, "aSeed");
  tr.gFwd = vecOf<double>(spec, "g");
  tr.d2slot = vecOf<double>(spec, "d2slot");
  tr.dA = vecOf<double>(spec, "dA");
  tr.dLag = vecOf<double>(spec, "dLag");
  tr.dRate = vecOf<double>(spec, "dRate");
  tr.dDur = vecOf<double>(spec, "dDur");
  tr.lane = vecOf<int>(spec, "lane");
  std::vector<double> g = vecOf<double>(spec, "geo");  // ncmt oral trans ncs slotsTv
  tr.ncs = (int)g[3];
  tr.nSet = g.size() > 5 && g[5] > 1 ? (int)g[5] : 1;
  rxMemAssign(fixed, tr.grad, (size_t)tr.ncs * tr.nSet, 0.0);  // test-only request buffer
  rxLcAdjReq &q = tr.q;
  q = rxLcAdjReq();
  q.ncmt = (int)g[0]; q.oral = (int)g[1]; q.trans = (int)g[2]; q.ncs = tr.ncs; q.slotsTv = (int)g[4]; q.nSet = tr.nSet;
  q.th = tr.th.data();
  q.wPred = tr.wPred.data();
  q.nLane = (int)tr.lane.size(); q.lane = tr.lane.data(); q.wLane = tr.wLane.data();
  q.dslot = tr.dslot.empty() ? NULL : tr.dslot.data();
  q.nEta = g.size() > 6 ? (int)g[6] : 0;
  q.aSeed = tr.aSeed.empty() ? NULL : tr.aSeed.data();
  q.g = tr.gFwd.empty() ? NULL : tr.gFwd.data();
  q.d2slot = tr.d2slot.empty() ? NULL : tr.d2slot.data();
  q.dA = tr.dA.empty() ? NULL : tr.dA.data();
  q.dLag = tr.dLag.empty() ? NULL : tr.dLag.data();
  q.dRate = tr.dRate.empty() ? NULL : tr.dRate.data();
  q.dDur = tr.dDur.empty() ? NULL : tr.dDur.data();
  q.grad = tr.grad.data();
  rxode2LinCmtAdjSet(&testCb, NULL);
  return R_NilValue;
}

extern "C" SEXP _rxTestLinCmtAdjResult(void) {
  rxode2LinCmtAdjSet(NULL, NULL);
  SEXP ret = PROTECT(Rf_allocVector(VECSXP, 7));
  SEXP g = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t)tr.ncs * tr.nSet));
  for (int i = 0; i < tr.ncs * tr.nSet; i++) REAL(g)[i] = tr.grad[i];
  SET_VECTOR_ELT(ret, 0, g);
  SET_VECTOR_ELT(ret, 1, Rf_ScalarInteger(tr.why));
  SET_VECTOR_ELT(ret, 2, Rf_mkString(tr.msg.c_str()));
  SET_VECTOR_ELT(ret, 3, Rf_ScalarInteger(tr.nCalls));
  SEXP dm = PROTECT(Rf_allocVector(REALSXP, tr.dump.size()));
  for (size_t i = 0; i < tr.dump.size(); i++) REAL(dm)[i] = tr.dump[i];
  SET_VECTOR_ELT(ret, 4, dm);
  SEXP dm2 = PROTECT(Rf_allocVector(REALSXP, tr.dump2.size()));
  for (size_t i = 0; i < tr.dump2.size(); i++) REAL(dm2)[i] = tr.dump2[i];
  SET_VECTOR_ELT(ret, 5, dm2);
  // what this driver's request struct serves, so a caller can tell an older driver (whose struct lacks the fields)
  SEXP caps = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(caps, 0, Rf_mkChar("nSet"));
  SET_STRING_ELT(caps, 1, Rf_mkChar("d2slot"));
  SET_VECTOR_ELT(ret, 6, caps);
  SEXP nm = PROTECT(Rf_allocVector(STRSXP, 7));
  const char *n[] = {"grad", "why", "msg", "nCalls", "tape", "recs", "caps"};
  for (int i = 0; i < 7; i++) SET_STRING_ELT(nm, i, Rf_mkChar(n[i]));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  UNPROTECT(6);
  return ret;
}
