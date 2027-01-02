// The dosing records of a subject for the reverse sweep of an adjoint, for every engine: what each record does to the
// state z = (x, T), T_a = dx/deta_a, and the reverse of it.  The forward solve moves the eta tangents T with the event
// sensitivities (eventSens = "jump", rxode2parseHandleEvid.h); this is the transpose of those jumps and of x's own.
//
// Which doses take part is not decided here: the solve writes down each dose and reset as it applies it (rxAdjLog, at
// ind->applied), and what its steady-state solve left running and pushed.  A dose that is not in that list (cancelled
// by a reset, a steady-state dose or a switched-off compartment) has no term, whatever the event table says of it.
// rxAdjRecList::build() walks the list once and is the only place that reads event identifiers.
// It turns each into (rxAdjRec)
//   a state map      x_c+ = g x_c-, and the same on T_{c,a} (g = 1 for a dose, 0 replaced or off, else the factor)
//   a parameter part b F_p e_c, b the amount (times x_c- for a multiply)
//   a time part      L_p (G_z f- - f+), when the record lands at a time that alag() moves
//   an input switch  sw = +1 / -1: the start / stop of the infusion win (no state map)
// and pairs the starts and stops as the forward solve does.  What runs at a reset, a steady-state dose or the switching
// off of its compartment ends there, at a time that no parameter moves; a steady-state dose then opens the infusions it
// left running, which have no start here (it is inside the period, so in its fixed point).  A dose pushed by the
// steady-state solve is an entry like a record: its modifiers are those of the steady-state record (src).
// The reverse uses these and not the kind of the record.
//
// The tables are the dose blocks of the expansion (dF, dlag, drate: state x parameter).  The row of state c has the
// first derivatives g_p, the row of T_{c,a} the mixed ones g_ap (.rxAdjointExpand()); the etas are the last
// parameters.  drate is d rate()/dp, or d(1/dur())/dp.
//
//   infusion of rate R into c over [t0 + L, t0 + L + D):  T_{c,a} has the input R_a between the two times, and at each
//     T_{c,a} -= dR tau_a   (dR = R, tau = L at the start; dR = -R, tau = L + D at the stop)
//   bolus A into c at t0 + L:  T_a += A F_a e_c + L_a (f(x-) - f(x+))
// (f with the input I = sum R of the infusions that run into each state: f_p is the model's derivative and I_p,
// inputs())
// and with lambda the costate after the event, S_a = lambda on T_a, J = f_x:
// An f() that is read at the landing time and changes there (time, a covariate) moves with the lag: F_p stands for
// F_p + F_t L_p and F_ap for F_ap + F_at L_p + F_tp L_a + F_tt L_a L_p + F_t L_ap (landRows()).  With f_t the change of
// f at a fixed state, the bolus also has mu += L_p v'(f_t- - f_t+).
//   input:   mu += int S_a[c] dt R_ap
//   switch:  mu -= S_a[c] (dR_p tau_a + dR tau_ap);  mu += tau_p (dR tau_a S_a'J[, c] - dR_a S_a[c])
//   bolus:   mu += A F_ap S_a[c] + L_ap S_a'(f- - f+) + v'(f_p- - f_p+) - (v'J+)[c] A F_p + L_p v'(J- - J+) f-
//            lambda_x += (J- - J+)' v,      v = sum_a L_a S_a
//
// An engine calls build(); then, knowing the states, read(E) and declined() (it refuses when there is a reason); then
// clear(nSet); in the sweep enter() for each part, quad() for each of its steps and reverse(E, i, t, y) for each record
// i with takes(i), last first; and close() for each set.  An engine that takes its sets one at a time gives each its
// own sums: open(k), then set0 =
// k before quad() and reverse().  E supplies (lsAdjEng in lsoda_adjoint.cpp; rk4sTanEng in rk4sTanJump.h, the one-step
// methods):
//   (i)   the state at a record.  before(i, y): y after record i in, before it out.  after(i, y): the state after all
//         records at its time.  f(i, post, t, y, out): the right-hand side of z with the input rates from before record
//         i and the on flags and dose history in force just before / after (post) it.  isOff(i, s, post): state s is
//         switched off then.
//         jac(t, y, J, post) and eachJ(J, s, fn(j, value)): the rows of the derivatives of f (j < nBase a state, else
//         the parameter j - nBase).  F(i), L(i): the dF block there, and the dlag block as the solve read alag() for
//         the record (NULL: no such block).  tab(i, tLand, t, h, rhs): all blocks (as lhs) at time t, with
// record i current, the state it lands on at tLand and the dose history h (NULL: the one after it).
// tabAt(t, y, post): the same at (t, y), as record i of the last tab()
// or
// reverse().  during(i, fn): runs fn with record i current and the dose history after it.  (The engine also builds
//         `lag`, adjLagRead.h.)  rhs: tab() is read for the right-hand side (2: with the covariates of record i,
//         as a steady state is), not for the dose's modifiers (3: those, with the covariates of its rate()/dur())
//   (ii)  the costate at a record.  nSet; val(k, s); mu(k), the gradient of set k; mapX(c, g): state c and its tangents
//         times g; addX(d): d (nSet x ns) added to the costate of x
//   (iii) the input quadrature: val on the weights of a step, handed to quad()
// A steady state z* is the state that one interval of its regimen brings back, z* = P(z*): the interval is a list of
// the
// same entries (rxAdjPer: the start, the stop and the infusions that run at its beginning, or the boluses), behind
// those
// of the solve in R, and the engine reverses it as it does the solve: reverse(E, i, phase, y) for each entry, quadPer()
// for the steps between them, with nu = (I - P_z')^-1 lambda, or with each term of its sum.  perClear() before, and
// perClose() after it.
// Not here, as they are not the jump of one record: the initial conditions put in place by a reset or at the first
// time.
#ifndef RX_ADJ_TAN_JUMP_H
#define RX_ADJ_TAN_JUMP_H
#include <climits>
#include "adjLagRead.h"
enum { rxTanFixRate = 0, rxTanFixDur, rxTanModRate, rxTanModDur };

// the tangent layout of the solved model: ns states, then nA blocks of ns tangents (off: nA = 0)
struct rxAdjTanLay {
  // nP: nA when a dosing modifier has an eta (the etas are the last parameters then), else 0.  The expansion says so
  // from
  // the model (op->adjoint & 16): a derivative that is 0 now, as at theta = 0 or eta = 0, tells nothing
  int ns = 0, nA = 0, np = 0, nP = 0;
  // use = false: a solve whose tangents this list does not serve
  rxAdjTanLay(int nBase, int np_, bool etaMod, bool use = true) : np(np_) {
    if (use && _rxEsActive && !_rxEsForeign && _rxEsPrOff == NULL && _rxEsNState > 0 && _rxEsNParam > 0 &&
        np_ > 0 && _rxEsNState * (1 + _rxEsNParam) == nBase) { ns = _rxEsNState; nA = _rxEsNParam; }
    if (etaMod) nP = nA;
  }
  bool on() const { return nA > 0; }
  int T(int a, int c) const { return ns + a * ns + c; }
  int pa(int a) const { return np - nA + a; }
  int of(int i) const { return i < ns || i >= T(nA, 0) ? i : (i - ns) % ns; }   // the state a tangent belongs to
};

// (these two run before the solve sorts the records: raw order)
// a multiply record in the subject's data (any: or a replace or compartment-off record)
static bool rxAdjHasMult(rx_solving_options_ind *ind, bool any = false) {
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, i), wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    if (isDose(ev) && (whI == EVIDF_MULT || (any && (whI == EVIDF_REPLACE || wh0 == EVID0_OFF)))) return true;
  }
  return false;
}
// whether every record is an observation, a bolus or a fixed infusion: without a dosing modifier no tangent jumps there
static bool rxAdjPlainDoses(rx_solving_options_ind *ind) {
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, i), wh, c, wh100, whI, wh0;
    if (isObs(ev)) continue;
    if (!isCmtDose(ev)) return false;
    getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    if (wh0 == EVID0_OFF || (whI != 0 && whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR)) return false;
  }
  return true;
}
// what a seeded solve does with the eta tangents, known before it starts
struct rxAdjTanUse {
  // Without a dosing modifier (op->adjoint & 8: the f() rows are zeros) and with plain doses only nothing jumps the
  // tangents: the solve is one without event sensitivities.  dosMod: the records have a term (without a modifier: a
  // replace, multiply or compartment-off record maps the tangents)
  bool plain, dosMod;
  rxAdjTanUse(const rx_solve *rx, const rx_solving_options *op, rx_solving_options_ind *ind) :
    plain((op->adjoint & 8) != 0 && rx->nMtime == 0 && rxAdjPlainDoses(ind)),
    dosMod(!plain && (op->adjDfOff >= 0 || op->adjDlagOff >= 0 || op->adjDrateOff >= 0 ||
                      ((op->adjoint & 4) != 0 && !rxAdjPlainDoses(ind)))) {}
  // why a subject whose model has tangents that no event sensitivity moves cannot be served (NULL: it can)
  const char *noJump(const rx_solving_options *op, rx_solving_options_ind *ind, const rxAdjTanLay &L) const {
    if ((op->adjoint & 4) == 0 || plain || L.on() || !rxAdjHasMult(ind, true)) return NULL;
    return "a replace, multiply or compartment-off record moves the eta tangents: "
      "every state needs one, in a model built with eventSens = \"jump\"";
  }
};
// why an engine that reverses no jump of the eta tangents (abs, cvodesadj) cannot serve the subject (NULL: it can)
static inline const char *rxAdjTanNone(const rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np) {
  if ((op->adjoint & 4) == 0) return NULL;
  const rxAdjTanLay L(nBase, np, (op->adjoint & 16) != 0);
  if (!(L.on() && L.nP > 0) && !rxAdjHasMult(ind, true)) return NULL;
  return "the eta tangents move at these dosing records, and this method has no jump for them";
}
// The solve holds the jumps of the tangents of the other compartments back until its next step (esPendingJump: an
// output at a lagged dose reads them before it).  y, a state between the records, gets them here
template <class V> static inline void rxAdjAddPending(const rx_solving_options_ind *ind, V &y) {
  if (!ind->esHasPending || ind->esPendingJump == NULL) return;
  for (size_t j = 0; j < y.size(); ++j) y[j] += ind->esPendingJump[j];
}

// the event sensitivities off on this thread for one solve
struct rxAdjTanQuiet {
  const int prev = _rxEsForeign;
  rxAdjTanQuiet(bool quiet) { if (quiet) _rxEsForeign = 1; }
  rxAdjTanQuiet(const rxAdjTanQuiet &) = delete;
  ~rxAdjTanQuiet() { _rxEsForeign = prev; }
};

// one infusion into c: rate R = R0 [F] over [t0, t0 + D), D = D0 [F], and what the sweep adds up of it, per set for
// each eta and then for x itself: q the input quadrature, s0 / j0 the costate and S_a'J[, c] at its start, s1 / j1 at
// its stop
// (nothing is added when no stop is applied)
struct rxAdjTanWin {
  int c = -1, kind = 0, rec = -1, recOff = -1;   // the records of its start and its stop (-1: no stop is applied)
  int hist = -1;                                 // the dose history its modifiers were read with (rxAdjHit)
  // the places in the applied order it starts at, and ends at: its stop, or what cancels it
  int from = -1, last = INT_MAX;
  double t0 = 0.0, t1 = R_PosInf;   // the times the input runs between (t1: also a record that cancels it)
  bool per = false;   // the infusion of a steady state's interval (rxAdjPer)
  bool pushed = false;   // one of a lagged steady-state dose: the solve runs it at a fixed rate and reads it once
  bool live = false;  // a parameter moves it (read())
  // the time f(), rate() and dur() are read at: the landing time for f() of a fixed duration (atLand), which moves with
  // the lag, else the dose's data time
  double tRead = 0.0;
  bool atLand = false;
  double R = 0.0, D = 0.0, F = 1.0, R0 = 0.0, D0 = 0.0;
  // R, D and the lag (L at the start, M at the stop, whose record alag() may be read at): first and mixed derivatives
  std::vector<double> R1, D1, R2, D2, L1, L2, M1, M2;
  std::vector<double> sums;   // per set q, s0, j0, s1, j1 (nA + 1 each), then the quadratures of the states more
  bool pair = false;          // the second-order rows (adjPairJump.h) read its quadratures, also of the states
  std::vector<int> more;      // more: the tangents of c among the base states
  size_t len(const rxAdjTanLay &L) const { return (size_t)nSum * (L.nA + 1) + more.size(); }   // (of one set)
  enum { Q = 0, S0, J0, S1, J1, nSum };
  // (data() + n: without more, that of nSum is the end)
  double *sum(const rxAdjTanLay &L, int k, int what) {
    return sums.data() + (size_t)k * len(L) + (size_t)what * (L.nA + 1);
  }
  void clear(const rxAdjTanLay &L, int nSet) {
    rxMemAssign(adjointSweep, sums, (size_t)nSet * len(L), 0.0);
  }
  void open(const rxAdjTanLay &L, int k) {
    const size_t n = len(L), i = (size_t)k * n;
    if (sums.size() < i + n) rxMemResize(adjointSweep, sums, i + n, 0.0);
    std::fill_n(sums.begin() + i, n, 0.0);
  }
  // first (p) and mixed (eta, p) derivatives of R and D from the rows of F and of rate() or 1/dur() (NULL: no block)
  void derivs(const rxAdjTanLay &L, const double *dF, const double *dW) {
    const int np = L.np, nT = c < L.ns ? L.nP : 0;
    rxMemAssign(adjointSweep, R1, np, 0.0); rxMemAssign(adjointSweep, D1, np, 0.0);
    rxMemAssign(adjointSweep, R2, (size_t)L.nA * np, 0.0); rxMemAssign(adjointSweep, D2, (size_t)L.nA * np, 0.0);
    const bool md = kind == rxTanModRate || kind == rxTanModDur;
    const double iW = !md ? 0.0 : kind == rxTanModRate ? 1.0 / R : D;
    auto f = [&](int s, int p) { return dF == NULL ? 0.0 : dF[(size_t)s * np + p]; };
    auto w = [&](int s, int p) { return dW == NULL || !md ? 0.0 : iW * dW[(size_t)s * np + p]; };
    // g = g0 F^x W^y (x 0 or 1; W is rate() or 1/dur()): R has x = 1 for a duration, y = 1 when modeled; D the others
    auto one = [&](bool x, double y, int p) { return (x ? f(c, p) + F * y * w(c, p) : y * w(c, p)); };
    auto two = [&](bool x, double y, int a, int p) {
      const int s = L.T(a, c), pa = L.pa(a);
      const double ww = y * w(s, p) + y * (y - 1.0) * w(c, pa) * w(c, p);
      return x ? f(s, p) + y * (f(c, pa) * w(c, p) + f(c, p) * w(c, pa)) + F * ww : ww;
    };
    const bool xR = kind == rxTanFixDur || kind == rxTanModDur;
    const double yR = md ? 1.0 : 0.0;
    for (int p = 0; p < np; ++p) {
      R1[p] = R0 * one(xR, yR, p); D1[p] = D0 * one(!xR, -yR, p);
      for (int a = 0; a < nT; ++a) {
        R2[(size_t)a * np + p] = R0 * two(xR, yR, a, p);
        D2[(size_t)a * np + p] = D0 * two(!xR, -yR, a, p);
      }
    }
  }
  void lagRows(const rxAdjTanLay &L, const double *dL, bool stop) {
    std::vector<double> &l1 = stop ? M1 : L1, &l2 = stop ? M2 : L2;
    rxMemAssign(adjointSweep, l1, dL + (size_t)c * L.np, dL + (size_t)(c + 1) * L.np);
    rxMemAssign(adjointSweep, l2, (size_t)L.nA * L.np, 0.0);
    for (int a = 0; c < L.ns && a < L.nP; ++a)
      std::copy_n(dL + (size_t)L.T(a, c) * L.np, L.np, l2.begin() + (size_t)a * L.np);
  }
  // an eta moves its start
  bool etaLag(const rxAdjTanLay &L) const {
    for (int a = 0; a < L.nP && !L1.empty(); ++a) if (L1[L.pa(a)] != 0.0) return true;
    return std::any_of(L2.begin(), L2.end(), [](double x) { return x != 0.0; });
  }
  bool moves() const {
    for (const std::vector<double> *v : {&R1, &D1, &R2, &D2, &L1, &L2, &M1, &M2})
      for (double z : *v) if (z != 0.0) return true;
    return false;
  }
  // set k's terms into mu
  void close(const rxAdjTanLay &L, int k, double *mu) const {
    const int np = L.np;
    auto l1 = [&](int p) { return L1.empty() ? 0.0 : L1[p]; };
    auto m1 = [&](int p) { return M1.empty() ? 0.0 : M1[p]; };
    const int x = L.nA;
    const double *q = &sums[(size_t)k * len(L)], *s0 = q + (x + 1), *j0 = s0 + (x + 1), *s1 = j0 + (x + 1),
      *j1 = s1 + (x + 1);
    for (int p = 0; p < np; ++p) mu[p] += q[x] * R1[p] + R * (s1[x] * (m1(p) + D1[p]) - s0[x] * l1(p));
    for (int a = 0; c < L.ns && a < L.nP; ++a) {
      const size_t r = (size_t)a * np, ia = a;
      const double La = l1(L.pa(a)), Ta = m1(L.pa(a)) + D1[L.pa(a)], Ra = R1[L.pa(a)];
      const double c0 = R * La * j0[ia] - Ra * s0[ia], c1 = Ra * s1[ia] - R * Ta * j1[ia];
      for (int p = 0; p < np; ++p) {
        const double Lap = L2.empty() ? 0.0 : L2[r + p], Map = M2.empty() ? 0.0 : M2[r + p];
        mu[p] += q[ia] * R2[r + p] - s0[ia] * (R1[p] * La + R * Lap) + l1(p) * c0 +
          s1[ia] * (R1[p] * Ta + R * (Map + D2[r + p])) + (m1(p) + D1[p]) * c1;
      }
    }
  }
};

// The doses and resets of one solve in the order they were applied.  The engine owns the log (with its other records of
// the solve, so that they are kept or moved together); the subject points at it while it is solved (rxAdjLog::On)
struct rxAdjHit {
  int raw, c;            // the raw record (negative: a pushed dose, -1 - j) and its compartment
  double t, rate, after; // when it was applied, the rate running there before it, and after it
  int push0, push1;      // the doses pushed before it, and at the end of its steady state (-1: it has none)
  int hist;              // the dose history its f(), rate() and dur() are read with (rxAdjLog::hist, -1: not kept)
  int ssHist;            // the same of the boluses of its steady state, which have themselves in it (-1: none)
  rxSsApplied ss;
  std::vector<int> more; // the raw records of the boluses that a steady state gives with it (splitBolus())
};
struct rxAdjLog : rxApplied {
  std::vector<rxAdjHit> hits;
  rxAdjHists hist;
  const rx_solving_options_ind *of = NULL;   // the subject whose solve it holds, once that has ended (NULL: none)
  rxAdjLog() : rxApplied{hit, 0, 0} {}
  static double rateAt(const rx_solving_options_ind *ind, int c) {
    return c >= 0 && c < op_global.neq ? ind->InfusionRate[c] : 0.0;
  }
  int keep(const rx_solving_options_ind *ind) {
    // (without a dF block an f() can still read the time of a dose that a lag moves: rxAdjRecList::clockF(); the pair
    // rows have no blocks)
    const rx_solve *rx = ind->rx != NULL ? ind->rx : &rx_global;
    const bool none = op_global.adjDfOff < 0 && op_global.adjDrateOff < 0 &&
      (rx->needSort & (needSortF | needSortRate | needSortDur)) == 0;
    return none ? -1 : hist.keep(ind);
  }
  static void hit(rxApplied *log, rx_solving_options_ind *ind, double t, const rxSsApplied *ss) {
    std::vector<rxAdjHit> &h = static_cast<rxAdjLog *>(log)->hits;
    if (ss != NULL) {
      if (h.empty()) return;
      h.back().push1 = ind->extraDoseN[0]; h.back().ss = *ss;
      h.back().ssHist = static_cast<rxAdjLog *>(log)->hist.keep(ind);
      rxMemAssign(adjointSweep, h.back().more, ss->more, ss->more + ss->nMore);
      return;
    }
    if (!h.empty()) h.back().after = rateAt(ind, h.back().c);   // (no rate changes between two of them)
    const int raw = ind->idx >= 0 ? ind->ix[ind->idx] : ind->idx, ev = getEvid(ind, raw);
    int wh, c = -1, wh100, whI, wh0;
    if (ev != 3) getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    const double rate = rateAt(ind, c);
    h.push_back({raw, c, t, rate, rate, ind->extraDoseN[0], -1, static_cast<rxAdjLog *>(log)->keep(ind), -1, {}, {}});
  }
  // on while one subject is solved, or until end(); a solve inside it can have a log of its own
  struct On {
    rxAdjLog &log; rx_solving_options_ind *ind; rxApplied *const prev;
    On(rxAdjLog &l, rx_solving_options_ind *i) : log(l), ind(i), prev(i->applied) {
      log.hits.clear(); log.hist.v.clear(); log.missed = 0; log.of = NULL; ind->applied = &log;
    }
    On(const On &) = delete;
    void end() {
      if (ind == NULL) return;
      if (!log.hits.empty()) log.hits.back().after = rateAt(ind, log.hits.back().c);
      log.of = ind; ind->applied = prev; ind = NULL;
    }
    ~On() { end(); }
  };
};

// what one record does (see the top)
struct rxAdjRec {
  int c = -1;                // the state it acts on (-1: not served here)
  double g = 1.0, b = 0.0;   // the state map, the amount
  double t = 0.0;            // the time it lands
  std::vector<double> D;     // the dF block along the landing time, when f() changes there (empty: the table's)
  bool timesX = false, lag = false;
  int sw = 0, win = -1;
  int seq = -1;              // its place in the applied order (a pushed dose comes behind all records in R)
  int src = -1;              // the record its modifiers are read at (a pushed dose: the steady-state one)
  int hist = -1;             // ... and the dose history (rxAdjHit)
  bool per = false;          // of a steady state's interval; its f() is read at the record, not where it lands
  // the lag of a steady state: the state it leaves is that much earlier in the interval (1), or lands that much later
  // as a whole (-1)
  int shift = 0;
  // an ss = 2 record that lands later as a whole adds the steady state between its two sides: this is the one before it
  // (the state map to the totals at the landing); rxAdjPer::out is the one after it, a shift of the state it leaves
  bool half = false;
};

// One interval [0, ii) of the regimen of a steady-state dose, from the state that the record leaves.  A dose that lands
// later, and an infusion, are inside it; the bolus of a record without a lag is in that state already: it ends the
// interval.  Without an interval (ii = 0): the constant infusion.
// The regimen itself does not know the lag L: X(s), s the time since a dose, is the same periodic solution at every
// lag,
// and the record leaves z = X(ii - L).  So nothing in the interval moves with L, and z has the one term of an entry
// that
// moves the whole state (shift): the time part - L_p f(z) of the rule at the top.  An ss = 1 record that lands later as
// a
// whole (whole: one in classic form) has the same term, f with the rates after it
struct rxAdjPer {
  struct Ev { double at; int sw, c, raw; bool end; int e; };   // (e: its entry in rxAdjRecList::R, -1: none)
  // the flag of its record, the place of that, the compartment, the infusion (win: in W)
  int wh0 = 0, rec = -1, c = -1, kind = -1, win = -1;
  int hist = -1;                               // the dose history that its boluses are read with (rxAdjHit::ssHist)
  double ii = 0.0, rate = 0.0, h0 = 0.0;       // the interval; the rate of one infusion; the time of the record
  int n0 = 0, nSh = 0;                         // the infusions that run at its start and at its end; in f of the shift
  double at0 = 0.0;                            // the time in the interval at which a dose lands
  int sh = -1;                                 // the entry of the lag (-1: none)
  int out = -1;                                // of an ss = 2 record that lands later as a whole (rxAdjRec::half)
  bool whole = false, lagged = false;          // the record itself lands later: nothing moves inside; else a dose in it
  bool now = false;                            // an infusion starts at the record: its jump is in the state it leaves
  bool timed = false;                          // an infusion of exactly ii with equations that read the time
  std::vector<Ev> ev;
  rxAdjPer() {}
  // h: a steady-state dose into c in place i, of this kind (-1: a bolus).  stopNow: when an infusion of the regimen
  // ends
  // at the time of the record, the solve does that after it (else that end is in the state the record leaves)
  rxAdjPer(const rxAdjHit &h, int i, int c_, int kind_, int w, bool stopNow) : wh0(w), rec(i), c(c_), kind(kind_),
    hist(h.ssHist) {
    lagged = wh0 == EVID0_SS0 || wh0 == EVID0_SS20;
    whole = !lagged; timed = kind >= 0 && h.ss.full == 2;
    if (kind >= 0) { rate = h.ss.rateOn; n0 = 1; }
    h0 = h.t;
    if (wh0 == EVID0_SSINF) return;
    ii = h.ss.ii;
    const double at = at0 = lagged ? phase(h.ss.lag, NULL) : 0.0;
    if (kind >= 0) {
      double off = phase(at + h.ss.dur, &n0);
      if (off == 0.0 && !stopNow) { off = ii; n0--; }
      ev.push_back({at, 1, c, h.ss.start, false, -1});
      ev.insert(off <= at ? ev.begin() : ev.end(), {off, -1, c, h.ss.stop, false, -1});
      return;
    }
    ev.push_back({lagged ? at : ii, 0, c, h.raw, !lagged, -1});
    for (int r : h.more) ev.push_back({lagged ? at : ii, 0, -1, r, !lagged, -1});
  }
  // (absolute: at the start of an interval, or of the solve, a relative tolerance is none)
  bool near(double a, double b) const { return fabs(a - b) <= 1e-12 * std::max(1.0, std::max(ii, fabs(h0))); }
  bool shifts() const { return sh >= 0 || out >= 0; }   // the state it leaves has the term of the lag
  double shiftTime() const { return whole ? h0 : ii - at0; }
  // The search for the steady state of a lagged dose runs from the time of a dose to that of the record before its
  // first interval: that stretch (false: none).  Its infusion starts there; its bolus is in the state it starts from
  bool head(rxAdjPer &H) const {
    if (!lagged || !(ii > 0.0)) return false;
    H = *this;
    H.sh = -1; H.lagged = false; H.at0 = 0.0; H.n0 = 0; H.ii = ii - at0;
    H.ev.clear();
    for (Ev v : ev) if (v.sw != 0 && v.at >= at0) { v.at -= at0; H.ev.push_back(v); }
    return true;
  }
  // the time since a dose, as the solve has it
  double clock(double t) const { return t < at0 ? t + ii - at0 : t - at0; }
  double phase(double t, int *n) const {   // t in [0, ii), and the intervals before it
    const double k = std::floor(t / ii + 1e-9), at = t - k * ii;
    if (n != NULL) *n = (int)k;
    return near(at, 0.0) ? 0.0 : at;
  }
};

// The tangents as plain states with records of their own, which the event table may sort before the record of their
// compartment: per such record its position and the tangent before it
struct rxAdjTanRecs { std::vector<int> i; std::vector<double> y; };
// The second-order rows of the entries (rxAdjPairRule), as the forward pass over an interval needs them
struct rxAdjPairs {
  typedef std::function<bool(int)> Off;                                            // state s is switched off
  typedef std::function<void(int, const std::function<void(int, double)> &)> Row;  // the entries of a row of J
  virtual ~rxAdjPairs() {}
  virtual bool on(int i) const = 0;   // a direction moves entry i
  virtual bool carries(int s) const = 0;   // a direction reads the solve's state s (else nothing does)
  virtual void rates(const rxAdjPer &P, int k, double *rate) const = 0;
  virtual void input(int q, int k, double *rate) const = 0;   // k times the infusion q
  virtual void forward(int i, const Off &off, const Row &row, std::vector<double> &y, double sc = 1.0) const = 0;
  // (H: the companion's second derivatives there, for the change of the right-hand side in time)
  virtual void unshift(int i, const double *F, const double *H, const Off &off, const Row &row,
                       std::vector<double> &y) const = 0;
};

struct rxAdjRecList {
  rx_solve *rx; rx_solving_options *op; rx_solving_options_ind *ind;
  int nBase; rxAdjTanLay L;
  bool winOk = false;                // the list describes the solve (never with tangent copies)
  bool copies = false;               // there are tangent copies: the engine's own terms serve them, not this list
  const rxAdjLog *log = NULL;        // what the solve applied
  const char *bad = NULL;            // why the subject cannot be served (NULL: no reason known)
  bool landed = false;               // tabAt() of a steady state's entry: that state has landed, the covariates move on
  int set0 = 0;                      // the set (of the infusions' sums) that the engine's set 0 is
  std::vector<rxAdjRec> R;           // per record, in solve order, then per pushed dose
  // the number of those (kept: nlmixr2est clears the subject's count of pushed doses before the sweep)
  int nDose = INT_MAX;
  std::vector<int> order;            // the entries of R that were applied, in that order
  std::vector<int> placeOf;          // how many of those are there once the solve applied so many (place())
  std::vector<rxAdjTanWin> W;        // the infusions
  // the infusions that run: while the list is walked (going, the oldest first), then in each part of the solve
  // (place()): those of part q are runW[runOff[q]] to runW[runOff[q + 1]]
  std::vector<int> going, runOff, runW;
  std::vector<double> size;          // per state, the sum of the rates started there (sameRate())
  std::vector<int> live;             // those a parameter moves
  std::vector<int> run;              // ... and run in the part runAt of the solve (enter())
  int runAt = -1;
  std::vector<int> stopOf, pos;      // per infusion the raw record of its stop (-1: none); raw record -> position
  std::vector<rxAdjHit> ss;          // the steady-state doses
  std::vector<rxAdjPer> P;           // ... and the interval of each
  std::vector<double> y, ym, yp, fm, df, v, G, JM, JP, ft;
  rxAdjLagRows lag;                  // the lag rows of each record, as the solve read them (built by the engine)
  const rxAdjPairs *pairs = NULL;    // the second-order rows (NULL: none)
  std::vector<char> skip;            // compartments whose records are no entries: tangents that have copies of a dose
  bool lagRows = false;              // a parameter or a direction can be in an alag()
  static constexpr const char *badReread =
    "a rate() or dur() that changes during its infusion: the solve reads it again (rateAtDoseTime, durAtDoseTime)";
  const char *why = NULL;            // why an f() or a right-hand side has no derivative at a landing time
  rxAdjRecList(rx_solve *rx_, rx_solving_options *op_, rx_solving_options_ind *ind_, int nBase_,
               const rxAdjTanLay &L_) :
    rx(rx_), op(op_), ind(ind_), nBase(nBase_), L(L_) {}
  // the same for another subject, with the buffers of this one
  void restart(rx_solve *rx_, rx_solving_options *op_, rx_solving_options_ind *ind_, int nBase_,
               const rxAdjTanLay &L_) {
    rx = rx_; op = op_; ind = ind_; nBase = nBase_; L = L_;
    winOk = copies = lagRows = false; bad = why = NULL; runAt = -1; nDose = INT_MAX;
    set0 = 0; pairs = NULL; skip.clear();
    R.clear(); W.clear(); ss.clear(); P.clear(); size.clear();
    for (std::vector<int> *v : {&order, &placeOf, &going, &runOff, &runW, &live, &run, &stopOf, &pos}) v->clear();
    for (std::vector<double> *v : {&y, &ym, &yp, &fm, &df, &this->v, &G, &JM, &JP, &ft, &lag.none}) v->clear();
    lag.row.clear(); lag.etaClock = false;
  }
  bool takes(int i) const { return i >= 0 && i < (int)R.size() && R[i].c >= 0 && (winOk || R[i].per); }
  const double *history(int h) const { return h < 0 ? NULL : log->hist.at(h); }
  const double *historyOf(int i) const { return i < (int)R.size() ? history(R[i].hist) : NULL; }   // (of entry i)

  // ---- the records ----
  static int kindOf(int whI) {
    switch (whI) {
    case EVIDF_INF_RATE: return rxTanFixRate;
    case EVIDF_INF_DUR: return rxTanFixDur;
    case EVIDF_MODEL_RATE_ON: return rxTanModRate;
    case EVIDF_MODEL_DUR_ON: return rxTanModDur;
    default: return -1;
    }
  }
  static constexpr const char *badRate =
    "the infusions the reversal knows do not add up to the infusion rates of the solve";
  bool isCopy(int raw) { const bool q = getIi(ind, raw) < 0.0; copies = copies || q; return q; }
  double timeOf(int raw) const { return raw >= 0 ? ind->timeThread[raw] : getAllTimes(ind, raw); }
  // a reset, a steady-state dose (c < 0) or the switching off of c at time t: what runs ends there
  void cut(double t, int c) {
    going.erase(std::remove_if(going.begin(), going.end(), [&](int w) {
      if (c >= 0 && W[w].c != c) return false;
      W[w].t1 = t; W[w].last = (int)order.size() - 1;
      return true;
    }), going.end());
  }
  // whether the rates r of the list's infusions into c are the rate of the solve there.  The solve adds the rates and
  // takes them out again: what is left of that is a rounding of the rates started, however small this one is
  bool sameRate(int c, double r, double rate) const {
    return fabs(r - rate) <= 1e-6 * (fabs(r) + fabs(rate)) + 1e-12 * (c < (int)size.size() ? size[c] : 0.0);
  }
  bool skips(int c) const { return c >= 0 && c < (int)skip.size() && skip[c]; }
  // the infusions running in c add up to the solve's own rate there
  bool ratesOk(const rxAdjHit &h) const {
    double r = 0.0;
    for (int w : going) if (W[w].c == h.c) r += W[w].R;
    return h.c < 0 || h.c >= (L.on() ? L.ns : nBase) || sameRate(h.c, r, h.rate);
  }
  // The part of the solve after n doses and resets, as a place in the applied order.  Not a time: the solve goes on
  // after a reset at an earlier one (handleEvid3()), and a dose of the reset's own time comes after that stretch
  int place(size_t n) const { return n < placeOf.size() ? placeOf[n] : (int)order.size(); }
  // fn(w) for each infusion that runs there
  template <class Fn> void eachRun(int at, Fn &&fn) const {
    if (at >= 0 && at + 1 < (int)runOff.size()) for (int q = runOff[at]; q < runOff[at + 1]; ++q) fn(runW[q]);
  }
  // these lists, once the ends are known
  void parts() {
    const int n = (int)order.size();
    auto each = [&](const rxAdjTanWin &w, auto &&fn) {
      for (int at = w.from + 1; !w.per && at <= std::min(w.last, n); ++at) fn(at);
    };
    rxMemAssign(adjointSweep, runOff, n + 2, 0);
    for (const rxAdjTanWin &w : W) each(w, [&](int at) { ++runOff[at + 1]; });
    for (int at = 0; at <= n; ++at) runOff[at + 1] += runOff[at];
    rxMemAssign(adjointSweep, runW, runOff[n + 1], 0);
    std::vector<int> to(runOff.begin(), runOff.end());
    for (size_t w = 0; w < W.size(); ++w) each(W[w], [&](int at) { runW[to[at]++] = (int)w; });
  }
  // the infusions of the list that run there add up to these rates in every compartment
  template <class V> bool ratesAt(int at, const V &rate) {
    const int n = std::min((int)rate.size(), L.on() ? L.ns : nBase);
    rxMemAssign(adjointSweep, fm, n, 0.0);
    eachRun(at, [&](int w) { if (W[w].c < n) fm[W[w].c] += W[w].R; });
    for (int c = 0; c < n; ++c) if (!skips(c) && !sameRate(c, fm[c], rate[c])) return false;
    return true;
  }
  // Opens an infusion of this kind into c at time t, given by the raw records on and stop.  rate, dur: as the solve ran
  // it, so that the modifiers are not read again (they may read the dose history, newind, ...); a fixed one's length is
  // that of its records
  // hist: the dose history the solve read them with
  void open(int c, int kind, int on, int stop, double t, double rate, double dur, int hist) {
    rxAdjTanWin w; w.c = c; w.hist = hist; w.rec = pos[on]; w.kind = kind; w.t0 = t; w.R = rate; w.D = dur;
    w.from = (int)order.size() - 1;
    w.atLand = kind == rxTanFixDur && !rx->doseAtRecord;
    w.tRead = w.atLand ? w.t0 : getAllTimes(ind, on);
    const double d = getDose(ind, on);
    switch (kind) {
    case rxTanFixRate: w.R0 = rate; w.D0 = fabs(rk4sFOnlyD0(ind, stop >= 0 ? stop : on)); break;
    case rxTanFixDur: w.R0 = d; w.F = rate / d; break;
    case rxTanModRate: w.R0 = rate; w.D0 = d / rate; w.F = d == 0.0 ? 1.0 : dur / w.D0; break;   // (0: constant)
    default: w.D0 = dur; w.R0 = d / dur; w.F = rate / w.R0;
    }
    if (size.size() <= (size_t)c) rxMemResize(adjointSweep, size, (size_t)c + 1, 0.0);
    size[c] += fabs(rate);
    going.push_back((int)W.size()); W.push_back(w); stopOf.push_back(stop);
  }
  // one of the infusions of the steady state of h, from the time t on: all have the one rate that the solve read.  A
  // fixed duration's f() is read where the regimen lands, not at the record or (a lag longer than ii) at this start
  void openSs(const rxAdjHit &h, int kind, double t) {
    open(h.c, kind, h.ss.start, h.ss.stop, t, h.ss.rateOn, h.ss.dur, h.hist);
    W.back().pushed = h.ss.lag > 0.0;
    if (h.ss.lag > 0.0 && W.back().atLand) W.back().tRead = h.t + h.ss.lag;
  }
  // the interval of the steady state of h, entry i, as entries
  void period(const rxAdjHit &h, int i) {
    rxAdjPer *Q = perAt(i);
    if (Q == NULL) return;
    if (Q->kind >= 0) {
      const bool con = Q->ii <= 0.0;
      Q->win = (int)W.size();
      open(Q->c, Q->kind, con ? h.raw : h.ss.start, con ? -1 : h.ss.stop, R[i].t + (Q->whole ? 0.0 : h.ss.lag), Q->rate,
           h.ss.dur, h.hist);
      W.back().per = true; going.pop_back();
    }
    for (rxAdjPer::Ev &v : Q->ev) {
      rxAdjRec e;
      e.per = true; e.c = v.c; e.t = R[i].t; e.src = R[i].src; e.sw = v.sw;
      if (v.sw != 0) e.win = Q->win;
      else { e.b = getDose(ind, v.raw); e.hist = Q->hist; }
      v.e = (int)R.size(); R.push_back(e);
    }
    shiftOf(h, i, *Q);
  }
  // the entry of the lag of that steady state
  void shiftOf(const rxAdjHit &h, int i, rxAdjPer &Q0) {
    rxAdjPer *Q = &Q0;
    // (the solve ends a constant infusion at its record: no rate after it)
    if (!lagRows) return;
    // (whole: with the infusion that ends at the record, whose stop is an entry of its own and moves with the lag too)
    Q->nSh = Q->kind < 0 || Q->ii <= 0.0 ? 0 :
      Q->whole ? (int)lround(h.ss.rate / h.ss.rateOn) + (h.ss.full != 0) : Q->n0;
    rxAdjRec e;
    e.per = true; e.shift = Q->whole ? -1 : 1; e.c = Q->c; e.t = R[i].t; e.src = R[i].src;
    // (one that the solve ran as a constant rate leaves a state that no lag moves)
    e.lag = Q->whole || h.ss.full == 0;
    const bool ss2 = Q->wh0 == EVID0_SS2;
    (ss2 ? Q->out : Q->sh) = (int)R.size();
    // (the side before it: of an ss = 1 record that lands later as a whole, for what keeps its value from there)
    if (ss2 || Q->whole) { R[i].c = Q->c; R[i].lag = R[i].half = true; }
    R.push_back(e);
  }
  rxAdjPer *perAt(int i) {   // the interval of the steady-state dose in place i (NULL: none)
    for (rxAdjPer &Q : P) if (Q.rec == i) return &Q;
    return NULL;
  }
  // the intervals of the steady states of a solve (also of one without a modifier)
  void periods(const rxAdjLog &log) {
    P.clear(); this->log = &log;
    if (log.of != ind) return;
    for (const rxAdjHit &h : log.hits) {
      if (h.push1 < 0 || h.raw < 0 || h.c < 0 || skips(h.c)) continue;
      int wh, c, wh100, whI, wh0; getWh(getEvid(ind, h.raw), &wh, &c, &wh100, &whI, &wh0);
      if (!rxAdjIsSs(wh0) || (kindOf(whI) >= 0 && getDose(ind, h.raw) < 0.0)) continue;   // (the stop of one)
      const int kind = asBolus(h, whI) ? -1 : kindOf(whI);
      P.push_back(rxAdjPer(h, getSortedPosition(ind, h.raw), c, kind, wh0, h.ss.full || pushedAt(h, h.t, -1.0)));
      for (rxAdjPer::Ev &v : P.back().ev) if (v.c < 0) getWh(getEvid(ind, v.raw), &wh, &v.c, &wh100, &whI, &wh0);
    }
  }
  // whether the steady-state solve of h pushed a start (sg = 1) or a stop (-1) at time t
  bool pushedAt(const rxAdjHit &h, double t, double sg) const {
    const double tol = 1e-12 * std::max(1.0, std::max(h.ss.ii, fabs(t)));   // (as rxAdjPer::near())
    for (int j = h.push0; j < h.push1; ++j) {
      const int cur = -1 - j;   // (these are macros that take a name, not an expression)
      int wh, c, wh100, whI, wh0; getWh(getEvid(ind, cur), &wh, &c, &wh100, &whI, &wh0);
      if (c == h.c && sg * getDose(ind, cur) > 0.0 && fabs(getAllTimes(ind, cur) - t) <= tol) return true;
    }
    return false;
  }
  // a modeled duration of 0: the solve gives it as a bolus
  bool asBolus(const rxAdjHit &h, int whI) const {
    return whI == EVIDF_MODEL_DUR_ON && h.ss.rateOn == 0.0 && !(h.ss.dur > 0.0);   // (with one: f() = 0)
  }
  // entry i starts an infusion of this kind into c
  bool start(int i, const rxAdjHit &h, int c, int kind, int whI) {
    const int raw = h.raw;
    const rxAdjHit *s = raw < 0 ? ssOf(raw) : NULL;
    int on = raw, stop = -1;
    if (s != NULL) { on = s->ss.start; stop = s->ss.stop; kind = kindOf(whIOf(on)); }
    else {
      const int e = getInfusionStopDoseNumber(ind, rx, op, raw, c, whI);
      if (e >= 0) stop = ind->idose[e];
      // (no duration; a stop of -0 is a window of rate 0, f() = 0: _esZeroWin())
      if (kind == rxTanModDur && stop >= 0 && getDose(ind, stop) == 0.0 && !_esZeroWin(getDose(ind, stop)))
        return jump(i, raw, c, 0);
    }
    if (isCopy(on) || (stop >= 0 && isCopy(stop))) return false;
    R[i].c = c; R[i].sw = 1; R[i].win = (int)W.size(); R[i].lag = true;
    if (s != NULL) openSs(*s, kind, R[i].t);
    else open(c, kind, on, stop, R[i].t, h.after - h.rate, stop < 0 ? 0.0 : timeOf(stop) - R[i].t, h.hist);
    return true;
  }
  // entry i is the stop of the first infusion into c that runs to the raw record key
  bool stopFirst(int i, int c, int key) {
    const auto q = std::find_if(going.begin(), going.end(), [&](int w) { return W[w].c == c && stopOf[w] == key; });
    if (q == going.end()) return false;
    W[*q].t1 = R[i].t; W[*q].last = R[i].seq;
    R[i].c = c; R[i].sw = -1; R[i].win = *q;
    going.erase(q);
    return true;
  }
  // entry i, the stop at the raw record or pushed dose raw
  bool stop(int i, int raw, int c) {
    const rxAdjHit *s = raw < 0 ? ssOf(raw) : NULL;
    const int key = s != NULL ? s->ss.stop : raw;
    if (isCopy(key)) return false;
    if (stopFirst(i, c, key)) { if (raw >= 0) W[R[i].win].recOff = i; return true; }
    if (getDose(ind, raw) != 0.0) bad = badRate;
    return true;
  }
  // entry i, not an infusion's: a bolus, replace or multiply; none: an evid = 7 record, a bolus of nothing
  bool jump(int i, int raw, int c, int whI, bool none = false) {
    if ((whI != 0 && whI != EVIDF_REPLACE && whI != EVIDF_MULT) || (raw >= 0 && getIi(ind, raw) < 0.0)) return true;
    rxAdjRec &r = R[i];
    const rxDoseReadAt rd(ind, r.src);
    const rxAdjHistAt hs(ind, history(r.hist));
    r.c = c; r.b = none ? 0.0 : getDose(ind, raw); r.lag = true; r.timesX = whI == EVIDF_MULT;
    r.g = whI == 0 ? 1.0 : whI == EVIDF_REPLACE ? 0.0 : getAmt(ind, ind->id, c, r.b, r.t, y.data());
    return true;
  }
  // the steady-state dose that pushed the dose raw (NULL: none)
  const rxAdjHit *ssOf(int raw) const {
    for (const rxAdjHit &h : ss) if (-1 - raw >= h.push0 && -1 - raw < h.push1) return &h;
    return NULL;
  }
  int whIOf(int raw) const {
    int wh, c, wh100, whI, wh0; getWh(getEvid(ind, raw), &wh, &c, &wh100, &whI, &wh0);
    return whI;
  }
  bool ssKnown(const rxSsApplied &s) { return s.start >= 0 && s.stop >= 0 && s.rateOn != 0.0 && !isCopy(s.stop); }
  // the constant infusion of a steady state without an interval, if any: it has no stop
  bool flatRate(const rxAdjHit &h, double t, int kind) {
    if (kind < 0 || h.ss.rate == 0.0) return true;
    if (kind == rxTanFixRate || kind == rxTanModRate) open(h.c, kind, h.raw, -1, t, h.ss.rate, 0.0, h.hist);
    return kind == rxTanFixRate || kind == rxTanModRate;
  }
  // a steady-state dose, entry i: ends what runs, and leaves infusions of its own running
  bool steady(const rxAdjHit &h, int i, int kind, bool constant) {
    const double t = R[i].t;
    if (kind >= 0 && getDose(ind, h.raw) < 0.0) return true;   // (the stop of one: nothing)
    if (h.push1 < 0) return false;
    cut(t, -1);
    ss.push_back(h);
    if (kind >= 0 && !constant && asBolus(h, whIOf(h.raw))) kind = -1;
    if (kind >= 0 && !constant && !ssKnown(h.ss)) return false;
    period(h, i);
    if (constant || kind < 0 || h.ss.rate == 0.0) return flatRate(h, t, kind);
    leaves(h, i, kind);
    return true;
  }
  // an entry at the record i that the steady state adds: into c, a start (sw = 1) of the infusion opened last, or none
  int added(int i, int c, int sw) {
    rxAdjRec e; e.t = R[i].t; e.src = R[i].src; e.c = c; e.sw = sw; e.lag = sw > 0;
    if (sw > 0) e.win = (int)W.size() - 1;
    e.seq = (int)order.size();
    if (sw > 0) W[e.win].from = e.seq;   // (it runs from this entry on, not from the record)
    order.push_back((int)R.size()); R.push_back(e);
    return order.back();
  }
  // whether entry i is one of those
  bool adds(int i) const { return i >= nDose && i < (int)R.size() && !R[i].per; }
  // the input rates before an entry that has no record of its own (false: it has)
  bool ownRates(int i, double *rate) {
    if (!R[i].per && !adds(i)) return false;
    std::fill_n(rate, nBase, 0.0);
    if (R[i].per) { const rxAdjPer *Q = perAt(srcOf(i)); perRates(*Q, Q->nSh, rate); return true; }
    eachRun(R[i].seq, [&](int q) {
      if (W[q].c >= nBase) return;
      if (pairs != NULL) pairs->input(q, 1, rate); else rate[W[q].c] += W[q].R;
    });
    return true;
  }
  // the infusions that the steady-state dose of entry i leaves running
  void leaves(const rxAdjHit &h, int i, int kind) {
    const double t = R[i].t;
    // One that lasts ii and that the solve ran as a constant rate (nothing moves its end): the one before it ends as it
    // starts, and the solve pushes no such stop.  With a lag they meet at the lagged start, where nothing moves
    const bool full = h.ss.full != 0, ends = full && h.ss.lag == 0.0;
    for (long n = lround(h.ss.rate / h.ss.rateOn) + ends; n > 0; --n)
      openSs(h, kind, t);
    if (ends) stopFirst(added(i, -1, 0), h.c, h.ss.stop);
    // one of them starts at this very time, and moves with the lag
    if ((ends || !full) && startsNow(h, t)) { added(i, h.c, 1); perAt(i)->now = true; }
  }
  // whether the regimen of h starts an infusion at the time t of the record (a lag of whole intervals) that the solve
  // did not push but left running.  (Without the lag flag, a record in classic form lands at its lagged time as a
  // whole: nothing moves inside the period)
  bool startsNow(const rxAdjHit &h, double t) const {
    int hw, hc, hw100, hwI, hw0; getWh(getEvid(ind, h.raw), &hw, &hc, &hw100, &hwI, &hw0);
    if (hw0 != EVID0_SS0 && hw0 != EVID0_SS20) return false;
    const double ii = h.ss.ii, k = ii > 0.0 ? std::round(h.ss.lag / ii) : -1.0;
    if (!lagRows || h.ss.rate == 0.0 || k < 0.0 || !isSameTime(t + h.ss.lag, t + k * ii)) return false;
    return !pushedAt(h, t, 1.0);
  }
  // the dose or reset h, entry i; false: the infusions cannot be described
  bool applied(const rxAdjHit &h, int i) {
    const int raw = h.raw, ev = getEvid(ind, raw);
    const rxAdjHit *s = raw < 0 ? ssOf(raw) : NULL;
    R[i].t = h.t; R[i].hist = h.hist; R[i].src = raw >= 0 ? i : s != NULL ? pos[s->raw] : -1;
    if (R[i].src < 0) return false;
    if (ev == 3) { cut(R[i].t, -1); return true; }
    int wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    const bool in = c >= 0 && c < nBase;
    if (bad == NULL && !ratesOk(h)) bad = badRate;
    if (wh0 == EVID0_OFF) { cut(R[i].t, c); if (in) { R[i].c = c; R[i].g = 0.0; } return true; }
    if (!isDose(ev) || wh0 == EVID0_INFRM) return true;
    if (!in) return true;   // (not a state of the reversal)
    return dose(h, i, c, wh0, whI);
  }
  // the dose of entry i into state c that applied() has checked, by its kind
  bool dose(const rxAdjHit &h, int i, int c, int wh0, int whI) {
    const int kind = kindOf(whI), raw = h.raw;
    if (rxAdjIsSs(wh0)) return steady(h, i, kind, wh0 == EVID0_SSINF);
    if (kind < 0 && whI != EVIDF_MODEL_RATE_OFF && whI != EVIDF_MODEL_DUR_OFF)
      return (wh0 != EVID0_REGULAR && wh0 != EVID0_PHANTOM) ||
        jump(i, raw, c, whI, wh0 == EVID0_PHANTOM && whI == EVIDF_NORMAL);
    return (kind >= 0 && getDose(ind, raw) > 0.0 ? start(i, h, c, kind, whI) : stop(i, raw, c));
  }
  // main = false: only the intervals of the steady states are entries, the engine has its own terms for the records
  void build(const rxAdjLog &log_, int eff, bool main = true) {
    const int n = ind->n_all_times;
    lagRows = lagRows || op->adjDlagOff >= 0;
    periods(log_);
    winOk = log->of == ind && !log->missed; copies = false;
    bad = winOk ? NULL : log->missed == 2 ? badReread :
      "the doses this solve applied were not recorded";
    nDose = n + ind->extraDoseN[0];
    rxMemAssign(adjointSweep, R, nDose, rxAdjRec());
    rxMemAssign(adjointSweep, pos, n, -1); rxMemAssign(adjointSweep, y, eff, 0.0);
    for (int i = 0; i < n; ++i) { pos[ind->ix[i]] = i; R[i].src = i; R[i].t = timeOf(ind->ix[i]); }
    for (const rxAdjHit &h : log->hits) {
      const int i = h.raw >= 0 ? pos[h.raw] : n - 1 - h.raw;
      placeOf.push_back((int)order.size());
      if (skips(h.c)) continue;
      R[i].seq = (int)order.size(); order.push_back(i);
      winOk = applied(h, i) && winOk;
    }
    if (winOk && !main) { winOk = false; bad = NULL; return; }
    if (!winOk) drop();
    parts();
  }
  // the solve cannot be described: no entry of an infusion or a steady state, and why
  void drop() {
    if (copies) bad = P.empty() ? NULL : "dosed copies of the tangents have no terms at a steady state";
    else if (bad == NULL) bad = "a dose the solve applied is of a kind the reversal does not know";
    W.clear(); going.clear(); ss.clear();
    for (rxAdjPer &Q : P) { Q.win = Q.sh = Q.out = -1; for (rxAdjPer::Ev &v : Q.ev) v.e = -1; }
    for (rxAdjRec &r : R) if (r.sw != 0 || r.half) { r.c = r.win = -1; r.sw = 0; r.half = false; }
  }
  // the rate right after the steady-state dose in place i, also of its infusions that end at that very time
  double ssRate(int i) const {
    double r = ssEnded(i);
    for (const rxAdjHit &h : ss) if (h.raw == ind->ix[i]) r += h.ss.rate;
    return r;
  }
  double ssEnded(int i) const {
    double r = 0.0;
    for (const rxAdjTanWin &w : W) if (!w.per && w.rec == i && w.t1 - w.t0 <= 1e-8) r += w.R;
    return r;
  }
  int srcOf(int i) const { return i >= 0 && i < (int)R.size() ? R[i].src : i; }

  // ---- the tables ----
  void readLag(rxAdjTanWin &w) {
    if (w.per) { w.lagRows(L, lag.none.data(), false); w.lagRows(L, lag.none.data(), true); return; }
    w.lagRows(L, lag.at(w.rec), false);
    w.lagRows(L, lag.at(lag.has(w.recOff) ? w.recOff : w.rec), true);   // (a stop may read alag() at its own record)
  }
  // adds to the dF block D the change of f() of c with its landing time: row: F_t, F_tt, F_tp; l: the lag rows
  void landAdd(std::vector<double> &D, const std::vector<double> &row, int c, const double *l) const {
    const int np = L.np, nT = c < L.ns ? L.nP : 0;
    const double *lc = l + (size_t)c * np;
    const double Ft = row[0], Ftt = nT > 0 ? row[1] : 0.0, *f1 = row.data() + 2;   // (f1: F_tp)
    for (int p = 0; p < np; ++p) D[(size_t)c * np + p] += Ft * lc[p];
    for (int a = 0; a < nT; ++a) {
      const int pa = L.pa(a);
      const size_t s = (size_t)L.T(a, c) * np;
      for (int p = 0; p < np; ++p) D[s + p] += f1[pa] * lc[p] + f1[p] * lc[pa] + Ftt * lc[pa] * lc[p] + Ft * l[s + p];
    }
  }
  // the dF block D of record i (into c) along its landing time, l its lag rows; false: f() does not change there.  why
  // is set when it changes in a way that has no derivative.  land: f() is read there; else at tRead, the data time of
  // the dose, and moves with the dose times that it reads alone; own: it reads that of its own record, which no lag
  // moves
  // (i: the record its modifiers are read at, hist: the dose history, t: when the dose lands)
  template <class E> bool landRows(E &eng, int i, int hist, double t, int c, const double *l, std::vector<double> &D,
                                   bool land, double tRead, bool own = false) {
    if (!(op->adjoint & 32) && op->ncov <= 0) return false;
    const int np = L.np, nT = c < L.ns ? L.nP : 0;
    const double *lc = l + (size_t)c * np, *q = eng.tab(i, t, tRead, history(hist), 0), *r = rxAdjTimeF(op, q, c);
    const double *set = r == NULL ? NULL : rxAdjTimeSet(op, r, land);
    if (!land && set == NULL) return false;
    if (own) {
      if ((int)r[0] & 8) why = "a steady-state bolus whose f() reads the time of another dose, which alag() moves";
      return false;
    }
    std::vector<double> A(ym.begin(), ym.begin() + nBase), row;
    if (set != NULL) rxMemAssign(adjointSweep, row, set, set + (nT > 0 ? 2 + np : 1));
    if (op->adjDfOff >= 0) rxMemAssign(adjointSweep, D, q + op->adjDfOff, q + op->adjDfOff + (size_t)nBase * np);
    else rxMemAssign(adjointSweep, D, (size_t)nBase * np, 0.0);
    rxMemResize(adjointSweep, A, rxEffNeq(ind, op), 0.0);
    const char *w = NULL;
    eng.during(i, [&] {
      const rxAdjHistAt hs(ind, history(hist));
      w = rxAdjFTimeWhy(rx, ind, i, c, tRead, A.data(), q, lc, land);
    });
    if (w != NULL) { why = w; return false; }
    if (std::all_of(row.begin(), row.end(), [](double x) { return x == 0.0; })) return false;
    landAdd(D, row, c, l);
    return true;
  }
  // the record whose dose into c set the time tl in the dose history, also one that a steady state pushed (-1: unknown)
  int setBy(int c, double tl) const {
    int j = rxAdjLagRows::setter(ind, c, tl);
    for (size_t q = 0; j < 0 && q < log->hits.size(); ++q) {
      const rxAdjHit &h = log->hits[q];
      if (h.raw < 0 && h.c == c && isSameTime(getAllTimes(ind, h.raw), tl)) j = srcOf(ind->n_all_times - 1 - h.raw);
    }
    return j;
  }
  // whether a record that no lag moves set it: an evid = 2 one, that of a lagged steady state
  bool still(int c, double tl) const { return rxAdjLagRows::setter(ind, c, tl, true) >= 0; }
  // whether a parameter moves some dose into c
  bool anyMoves(int c) const {
    for (int i = 0; i < (int)lag.row.size(); ++i) if (lag.has(i) && moves(c, lag.at(i))) return true;
    return false;
  }
  // setBy() of a time that a parameter may move (-2: none does)
  int clockOf(int c, double tl) const {
    if (c >= nBase || !R_FINITE(tl)) return -2;
    if (still(c, tl)) return -2;
    const int j = setBy(c, tl);
    return (j >= 0 ? moves(c, lag.at(j)) : anyMoves(c)) ? j : -2;
  }
  // A modifier of a dose into c and its derivatives (f: the row of c), read with the dose history h
  struct Clock { double v = 0.0; std::vector<double> f; };
  template <class E, class V, class B>
  Clock clockAt(E &eng, int i, double tLand, double tRead, int c, const std::vector<double> &h, V &&value, B &&block) {
    Clock k;
    const double *b = block(eng.tab(i, tLand, tRead, h.data(), 0));
    rxMemAssign(adjointSweep, k.f, L.np, 0.0);
    if (b != NULL) std::copy_n(b + (size_t)c * L.np, L.np, k.f.begin());
    eng.during(i, [&] {
      const rxDoseReadAt rd(ind, i);
      const rxAdjHistAt hs(ind, h.data());
      k.v = value();
    });
    return k;
  }
  // its block D (as the solve read it) with the derivatives (up - down) / 2d times the lag rows l of that time
  void clockAdd(std::vector<double> &D, int c, const Clock &up, const Clock &down, double d, const double *l) const {
    for (int a = -1; a < (c < L.ns ? L.nP : 0); ++a) {
      const double g = (a < 0 ? up.v - down.v : up.f[L.pa(a)] - down.f[L.pa(a)]) / (2.0 * d);
      for (int p = 0; p < L.np; ++p) D[(size_t)(a < 0 ? c : L.T(a, c)) * L.np + p] += g * l[p];
    }
  }
  // The derivative rows D of a modifier of entry i into c along the times of the other doses that it reads (tfirst(),
  // tafd(), ...), which move with their own lags: D gets the block with them (as it was when none does).  value():
  // the modifier, block(lhs): its rows; both are read again with the dose time moved, as alag() is (rxAdjLagRows)
  template <class E, class V, class B>
  void clock(E &eng, int i, int hist, double tLand, double tRead, int c, V &&value, B &&block, std::vector<double> &D) {
    if (op->adjDlagOff < 0 || c < 0 || c >= nBase || history(hist) == NULL) return;
    const int nc = lsAdjNc(ind, op);
    const std::vector<double> h0(history(hist), history(hist) + lsAdjDoseLen(nc));
    const double d = 1e-6 * std::max(1.0, fabs(tRead));
    for (int q = 0; q < 2 * nc; ++q) {   // (the times of the last doses, then of the first ones)
      const int c2 = q % nc, at = 4 + q, any = q < nc ? 0 : 1, j = clockOf(c2, h0[at]);
      if (j == -2) continue;
      auto moved = [&](double by) {
        std::vector<double> h(h0);
        if (h0[any] == h0[at]) h[any] += by;
        h[at] += by;
        return clockAt(eng, i, tLand, tRead, c, h, value, block);
      };
      const Clock up = moved(d), down = moved(-d);
      if (up.v == down.v && up.f == down.f) continue;   // (the value can rest where a derivative does not: eta = 0)
      if (j < 0 || etaMoves(c2, lag.at(j))) {
        why = "a dose whose f(), rate() or dur() reads the time of another dose, which an eta or an unknown lag moves";
        return;
      }
      if (D.empty()) {
        const double *b = block(eng.tab(i, tLand, tRead, h0.data(), 0));
        rxMemAssign(adjointSweep, D, (size_t)nBase * L.np, 0.0);
        if (b != NULL) std::copy_n(b, (size_t)nBase * L.np, D.begin());
      }
      clockAdd(D, c, up, down, d, lag.at(j) + (size_t)c2 * L.np);
    }
  }
  template <class E> void clockF(E &eng, int i, int hist, double tLand, double tRead, int c, std::vector<double> &D) {
    if ((rx->needSort & needSortF) == 0) return;
    std::vector<double> y(rxEffNeq(ind, op), 0.0);
    clock(eng, i, hist, tLand, tRead, c, [&] { return getAmt(ind, ind->id, c, 1.0, tRead, y.data()); },
          [&](const double *b) { return op->adjDfOff >= 0 ? b + op->adjDfOff : NULL; }, D);
  }
  // whether a data record during modeled infusion w gives other derivatives of its rate() or dur(), differs(i, t): the
  // solve reads it again there, also where the value is the same (adjRereadCheck())
  template <class Fn> bool rereadMoves(const rxAdjTanWin &w, Fn &&differs) const {
    if (w.per || w.pushed || (w.kind != rxTanModRate && w.kind != rxTanModDur) ||
        !modeledRereadKind(rx, w.kind == rxTanModDur ? MODELED_DUR : MODELED_RATE) ||
        (!(rx->needSort & needSortModeledVary) && op->ncov == 0)) return false;
    for (int i = w.rec + 1; i < ind->n_all_times; ++i) {
      if (!rereadDataRecord(ind, ind->ix[i])) continue;
      const double t = ind->timeThread[ind->ix[i]];
      const bool after = t > w.t1 || isSameTime(t, w.t1);
      if (after && !rx->nonmem) return false;
      if (differs(i, t)) return true;
      if (after) return false;   // (nonmem: the record that ends the interval is read)
    }
    return false;
  }
  template <class E> void readWin(E &eng, rxAdjTanWin &w, bool lagF) {
    std::vector<double> land, turn;
    if (lagF) {
      const double *l = lag.at(w.rec);
      eng.after(w.rec, ym);
      if (moves(w.c, l) && !landRows(eng, w.rec, w.hist, w.t0, w.c, l, land, w.atLand, w.tRead))
        land.clear();
      if (!moves(w.c, l)) clockF(eng, w.rec, w.hist, w.t0, w.tRead, w.c, land);
    }
    const bool isDur = w.kind == rxTanModDur;
    if (isDur || w.kind == rxTanModRate) {
      std::vector<double> y(rxEffNeq(ind, op), 0.0);
      clock(eng, w.rec, w.hist, w.t0, w.tRead, w.c, [&] {
        return isDur ? 1.0 / getDur(ind, ind->id, w.c, 1.0, w.tRead, y.data()) :
          getRate(ind, ind->id, w.c, 1.0, w.tRead, y.data()); },
        [&](const double *b) {
          return op->adjDrateOff >= 0 ? rxAdjDrateRow(op, b, nBase, L.np, 0, isDur) : NULL; }, turn);
    }
    // (its rate() or dur() reads the dose row, f() the record it expands to (addlKeepsCov alone, #2727))
    const int posR = (isDur || w.kind == rxTanModRate) && w.rec >= 0 && w.rec < ind->n_all_times ?
      getModeledCovPos(ind, ind->ix[w.rec]) : 0;
    const bool apart = posR > 0 && posR != w.rec + 1;
    if (apart && land.empty() && op->adjDfOff >= 0) {
      const double *b = eng.tab(w.rec, w.t0, w.tRead, history(w.hist), 0) + op->adjDfOff;
      rxMemAssign(adjointSweep, land, b, b + (size_t)nBase * L.np);
    }
    // (R and D are as the solve ran them: open())
    const double *l = eng.tab(w.rec, w.t0, w.tRead, history(w.hist), apart ? 3 : 0);
    const double *f = !land.empty() ? land.data() : op->adjDfOff >= 0 ? l + op->adjDfOff : NULL;
    std::vector<double> own;
    if (op->adjDrateOff >= 0) {
      const double *b = rxAdjDrateRow(op, l, nBase, L.np, w.c, isDur);
      rxMemAssign(adjointSweep, own, b, b + L.np);
    }
    w.derivs(L, f, !turn.empty() ? turn.data() :
             op->adjDrateOff >= 0 ? rxAdjDrateRow(op, l, nBase, L.np, 0, isDur) : NULL);
    if (!own.empty() && rereadMoves(w, [&](int i, double t) {
          const double *b = rxAdjDrateRow(op, eng.tab(i, t, t, NULL, 1), nBase, L.np, w.c, isDur);
          return !std::equal(own.begin(), own.end(), b);
        })) why = badReread;
  }
  // the dF block of entry i, read at its record (its covariates and dose history; the sweep has moved past them)
  template <class E> void readDf(E &eng, rxAdjRec &r, int i) {
    if (r.c < 0 || r.b == 0.0 || op->adjDfOff < 0) return;
    const double *f = eng.F(i);
    rxMemAssign(adjointSweep, r.D, f, f + (size_t)nBase * L.np);
  }
  // the times of other doses that the f() of an entry reads, when its own does not move (else landRows())
  template <class E> void readClock(E &eng, rxAdjRec &r) {
    if (r.b != 0.0 && r.sw == 0 && !moves(r.c, lag.at(r.src))) clockF(eng, r.src, r.hist, r.t, r.t, r.c, r.D);
  }
  // the parts of entry i that move with its lag
  template <class E> void readLanding(E &eng, int i, bool lagF) {
    rxAdjRec &r = R[i];
    const double *l = lag.at(r.src);
    if (!(r.lag || r.per) || (r.sw != 0 && !eng.isOff(i, r.c, false))) return;
    if (!moves(r.c, l)) return;
    if (r.lag) rhsSmooth(eng, i, l);
    if (!lagF || r.b == 0.0) return;
    eng.after(i, ym);
    std::vector<double> atLand;   // (f() changes where the dose lands: the block along the landing time)
    if (landRows(eng, r.src, r.hist, r.t, r.c, l, atLand, !r.per, r.t, r.per && r.sw == 0)) r.D.swap(atLand);
  }
  template <class E> void read(E &eng) {
    // (a companion has the f() rows only when a parameter is in f(); one that reads time moves with a lag without them)
    const bool lg = op->adjDlagOff >= 0, lagF = lg && (op->adjDfOff >= 0 || (rx->needSort & needSortF) != 0);
    live.clear(); run.clear(); runAt = -1; why = NULL;
    for (size_t q = 0; q < W.size(); ++q) {
      readWin(eng, W[q], lagF);
      if (lg) readLag(W[q]);
      W[q].live = (W[q].moves() || W[q].pair) && (winOk || W[q].per);
      if (W[q].live) live.push_back((int)q);
    }
    for (int i = 0; i < (int)R.size(); ++i) {
      rxAdjRec &r = R[i];
      if (!takes(i)) continue;
      readDf(eng, r, i);
      if (lagF) readClock(eng, r);
      if (lg) readLanding(eng, i, lagF);
    }
  }
  // whether the right-hand sides have a derivative in time where record i lands, if an eta moves it (rhsTime() reads
  // it)
  template <class E> void rhsSmooth(E &eng, int i, const double *l) {
    if (!(op->adjoint & 32) || !etaMoves(R[i].c, l)) return;
    const double *r = rxAdjTimeRhs(op, eng.tab(srcOf(i), R[i].t, R[i].t, NULL, 1));
    const char *w = r == NULL ? NULL : rxAdjTimeWhy(r, R[i].t, true);
    if (w != NULL) why = w;
  }
  // whether the duration of the infusion of a steady state's interval moves
  bool endMoves(const rxAdjPer &Q) const {
    if (Q.win < 0) return false;
    auto any = [](const std::vector<double> &v) {
      return std::any_of(v.begin(), v.end(), [](double x) { return x != 0.0; });
    };
    return any(W[Q.win].D1) || any(W[Q.win].D2);
  }
  // why the subject cannot be served (NULL: it can)
  const char *declined() {
    if (why != NULL) return why;
    if (bad != NULL) return bad;
    if (const char *w = flatTime()) return w;
    if (L.nP == 0 || (winOk && op->adjDlagOff < 0)) return NULL;
    if (!winOk) return "an eta in a dosing modifier with second-order rows needs dosed copies of the tangents";
    if (lag.etaClock) return "an eta moves a dose whose time (tad(), tlast(), ...) a later alag() reads";
    return NULL;
  }

  // ---- the reverse ----
  void clear(int nSet) { for (int w : live) W[w].clear(L, nSet); }
  // one more set, or an old one again: from zero
  void open(int k) { for (int w : live) if (!W[w].per) W[w].open(L, k); }
  // the sweep enters that part of the solve (place()): whether an infusion that a parameter moves runs there
  bool enter(int at) {
    if (at == runAt) return !run.empty();
    runAt = at; run.clear();
    eachRun(at, [&](int w) { if (W[w].live) run.push_back(w); });
    return !run.empty();
  }
  // a step of weight h there; val(k, s): its costate weights
  template <class V> void quad(double h, int nSet, V &&val) { for (int l : run) quadWin(W[l], h, nSet, val); }
  template <class V> void quadWin(rxAdjTanWin &w, double h, int nSet, V &&val) {
    eachSum(w, nSet, [&](double &q, int k, int s) { q += h * val(k, s); });
  }
  // fn(q, k, s): the sum q takes state s of set k
  template <class Fn> void eachSum(rxAdjTanWin &w, int nSet, Fn &&fn) {
    for (int k = 0; k < nSet; ++k) {
      double *q = w.sum(L, set0 + k, rxAdjTanWin::Q);
      fn(q[L.nA], k, w.c);
      for (int a = 0; w.c < L.ns && a < L.nP; ++a) fn(q[a], k, L.T(a, w.c));
      double *m = w.sum(L, set0 + k, rxAdjTanWin::nSum);
      for (size_t j = 0; j < w.more.size(); ++j) fn(m[j], k, w.more[j]);
    }
  }
  void close(int k, double *mu) const { for (int w : live) if (!W[w].per) W[w].close(L, k, mu); }
  // the same of a steady state's interval: n of its infusions run
  bool perLive(const rxAdjPer &Q) const { return Q.win >= 0 && W[Q.win].live; }
  template <class V> void quadPer(const rxAdjPer &Q, double n, int nSet, V &&val) {
    if (n != 0.0 && perLive(Q)) quadWin(W[Q.win], n, nSet, val);
  }
  // whether what happens in the interval moves with a parameter
  bool perMoves(const rxAdjPer &Q, bool withLag = false) const {
    return (withLag && Q.sh >= 0) || perLive(Q) || std::any_of(Q.ev.begin(), Q.ev.end(), [](const rxAdjPer::Ev &v) {
      return v.e >= 0 && v.sw == 0; });
  }
  // whether a constant state of an infusion that lasts ii has terms of its interval: its end or its rate moves, or the
  // record lands later as a whole
  bool flatMoves(const rxAdjPer &Q) const { return Q.ii > 0.0 && (perMoves(Q) || (Q.whole && Q.sh >= 0)); }
  // why the state of an infusion of exactly ii has no derivative: at a constant rate the equations that read the time
  // have no steady state, the solve's is the one at its record's time, and one with an end that moves is another
  const char *flatTime() const {
    return std::any_of(P.begin(), P.end(), [&](const rxAdjPer &Q) { return Q.timed && flatMoves(Q); }) ?
      "equations that read the time, with a steady-state infusion as long as ii whose rate or end a parameter moves" :
      NULL;
  }
  // whether entry i is a steady state whose two sides are entries of their own: what it leaves (rxAdjPer::sh, out), and
  // i, the side before it
  bool twoSided(int i) const { return takes(i) && R[i].half; }
  // whether an eta or a direction moves the lag entry of Q
  bool shiftEta(const rxAdjPer &Q) const {
    if (pairs != NULL) return pairs->on(Q.sh >= 0 ? Q.sh : Q.out);
    return Q.shifts() && lag.has(Q.rec) && etaMoves(Q.c, lag.at(Q.rec));
  }
  // the states that no direction reads (a solve can carry tangents of more pairs) have no jumps here: at Y instead
  void held(const std::vector<double> &Y, std::vector<double> &y) const {
    for (int s = 0; pairs != NULL && s < nBase; ++s) if (!pairs->carries(s)) y[s] = Y[s];
  }
  // the interval forward, as the event sensitivities of the solve move the tangents: the input rates while n of its
  // infusions run, and the jump of the tangents z at the entry i
  void perRates(const rxAdjPer &Q, int n, double *rate) const {
    if (Q.kind < 0 || Q.c >= nBase) return;
    std::fill_n(rate, nBase, 0.0);
    rate[Q.c] = n * Q.rate;
    if (pairs != NULL) { pairs->rates(Q, n, rate); return; }
    for (int a = 0; Q.win >= 0 && Q.c < L.ns && a < L.nP; ++a) rate[L.T(a, Q.c)] = n * W[Q.win].R1[L.pa(a)];
  }
  // takes the jump of an infusion that starts at the record out of its tangents y (added() is its entry)
  void perUnstart(const rxAdjPer &Q, double *y) const {
    const double *l = Q.now ? lag.at(Q.rec) : NULL;
    for (int a = 0; l != NULL && Q.c < L.ns && a < L.nP; ++a)
      y[L.T(a, Q.c)] += l[(size_t)Q.c * L.np + L.pa(a)] * Q.rate;
  }
  // takes the term of the lag out of the tangents y of the state that the record leaves (f: the right-hand side there)
  void perUnshift(const rxAdjPer &Q, const double *f, double *y) const {
    const double *l = lag.at(Q.rec);
    if (!R[Q.sh >= 0 ? Q.sh : Q.out].lag) return;
    for (int a = 0; Q.c < L.ns && a < L.nP; ++a)
      for (int s = 0; s < L.ns; ++s) y[L.T(a, s)] += l[(size_t)Q.c * L.np + L.pa(a)] * f[s];
  }
  void perJump(int i, double *z) const {
    const rxAdjRec &r = R[i];
    const double *D = r.D.empty() ? NULL : r.D.data();
    for (int a = 0; r.c < L.ns && a < L.nP; ++a) {
      const int p = L.pa(a);
      if (r.sw < 0) z[L.T(a, r.c)] += W[r.win].R * W[r.win].D1[p];
      if (r.sw == 0 && D != NULL) z[L.T(a, r.c)] += r.b * D[(size_t)r.c * L.np + p];
    }
  }
  void perClear(const rxAdjPer &Q, int nSet) { if (perLive(Q)) W[Q.win].clear(L, nSet); }
  void perClose(const rxAdjPer &Q, int k, double *mu) const { if (perLive(Q)) W[Q.win].close(L, k, mu); }
  // the parameter part: mu += b (the row of c in D times the costate of c, and its tangents' rows)
  template <class E> void parPart(E &eng, int c, const double *D, double b) {
    if (D == NULL || b == 0.0) return;
    for (int a = -1; a < (c < L.ns ? L.nP : 0); ++a) {
      const int s = a < 0 ? c : L.T(a, c);
      for (int k = 0; k < eng.nSet; ++k) {
        const double x = b * eng.val(k, s);
        if (x != 0.0) addRow(eng.mu(k), D, s, x);
      }
    }
  }
  // the input switch: the costate of c and of its tangents there, and S_a' J[, c].  J at the state of this record, as
  // another one at the same time may have changed it.  on: it switches c on (the time part then has the jump of the
  // tangents, in f before and after it)
  template <class E> void switchPart(E &eng, const rxAdjRec &r, double t, bool on) {
    rxAdjTanWin &w = W[r.win];
    auto S = [&](int k) { return w.sum(L, set0 + k, r.sw > 0 ? rxAdjTanWin::S0 : rxAdjTanWin::S1); };
    auto SJ = [&](int k) { return w.sum(L, set0 + k, r.sw > 0 ? rxAdjTanWin::J0 : rxAdjTanWin::J1); };
    const int nT = r.c < L.ns ? L.nP : 0;
    for (int k = 0; k < eng.nSet; ++k) S(k)[L.nA] += eng.val(k, r.c);
    if (nT > 0 && !on) eng.jac(t, ym.data(), JM, true);
    for (int k = 0; k < eng.nSet; ++k) for (int a = 0; a < nT; ++a) {
      double &sj = SJ(k)[a];
      S(k)[a] += eng.val(k, L.T(a, r.c));
      for (int s = 0; !on && s < L.ns; ++s) {
        const double x = eng.val(k, L.T(a, s));
        if (x != 0.0) eng.eachJ(JM, s, [&](int j, double d) { if (j == r.c) sj += d * x; });
      }
    }
  }
  // the time part on x and T: mu += lambda' df l, l the row of c; df = G_z f(ym) - f(yp), fm = f(ym)
  template <class E> void timePart(E &eng, const rxAdjRec &r, int i, double t, const double *l) {
    rxMemAssign(adjointSweep, fm, nBase, 0.0); rxMemAssign(adjointSweep, v, nBase, 0.0);
    if (!r.half) eng.f(i, true, t, yp.data(), v.data());
    if (!r.shift) eng.f(i, false, t, ym.data(), fm.data());
    df = fm; df[r.c] *= r.g;
    for (int a = 0; r.c < L.ns && a < L.nA; ++a) df[L.T(a, r.c)] *= r.g;
    for (int s = 0; s < nBase; ++s) df[s] -= v[s];
    for (int k = 0; k < eng.nSet; ++k) {
      double x = 0.0;
      for (int s = 0; s < nBase; ++s) if (df[s] != 0.0) x += df[s] * eng.val(k, s);
      double *mu = eng.mu(k);
      if (x != 0.0) for (int p = 0; p < L.np; ++p) mu[p] += x * l[p];
    }
  }
  // whether an eta moves the landing time of a record into c (l: the lag rows, NULL: it does not move)
  bool etaMoves(int c, const double *l) const {
    for (int a = 0; c < L.ns && a < L.nP && l != NULL; ++a) {
      if (l[(size_t)c * L.np + L.pa(a)] != 0.0) return true;
      for (int p = 0; p < L.np; ++p) if (l[(size_t)L.T(a, c) * L.np + p] != 0.0) return true;
    }
    return false;
  }
  // (a shift: that of the state it leaves)
  // ft = G f_t(ym) - f_t(yp) on x: the change of the jump with the landing time at fixed states (empty: none)
  template <class E> void rhsTime(E &eng, const rxAdjRec &r, int i, double t) {
    ft.clear();
    if (!(op->adjoint & 32)) return;
    const rxReadAt rd(ind, srcOf(i));
    landed = r.shift < 0;
    const double *q = rxAdjTimeRhs(op, eng.tabAt(t, ym.data(), false));
    if (q != NULL) {
      rxMemAssign(adjointSweep, ft, q + 2, q + 2 + L.ns);
      ft[r.c] *= r.g;
      if (r.half) {
        for (int s = 0; s < L.ns; ++s) if (eng.isOff(i, s, false)) ft[s] = 0.0;
        return;
      }
      q = rxAdjTimeRhs(op, eng.tabAt(t, yp.data(), true)) + 2;
      for (int s = 0; s < L.ns; ++s) ft[s] = (eng.isOff(i, s, false) ? 0.0 : ft[s])
          - (eng.isOff(i, s, true) ? 0.0 : q[s]);
      for (int s = 0; r.shift != 0 && s < L.ns; ++s) ft[s] = eng.isOff(i, s, true) ? 0.0 : r.shift * q[s];
    }
  }
  // whether a parameter moves the landing time of a record into c, or would with an eta (l as above)
  bool moves(int c, const double *l) const {
    const double *lc = l + (size_t)c * L.np;
    return etaMoves(c, l) || std::any_of(lc, lc + L.np, [](double q) { return q != 0.0; });
  }
  // mu += x times I_p, the input into c that runs both before and after record i (a start or stop at i: close())
  void inputs(int i, int c, double x, double *mu) const {
    if (R[i].per) {   // (a shift: those that run at the record)
      for (const rxAdjPer &Q : P) if ((Q.sh == i || Q.out == i) && Q.c == c && perLive(Q))
        for (int p = 0; p < L.np; ++p) mu[p] += x * Q.nSh * W[Q.win].R1[p];
      return;
    }
    eachRun(R[i].seq, [&](int q) {
      const rxAdjTanWin &w = W[q];
      if (!w.live || w.c != c || (R[i].seq >= w.last && !R[i].half)) return;   // (half: what ends there moves too)
      for (int p = 0; p < L.np; ++p) mu[p] += x * w.R1[p];
    });
  }
  // whether entry i has no right-hand side of state s after it (post) or before it
  template <class E> bool none(E &eng, const rxAdjRec &r, int i, int s, bool post) const {
    return (post ? r.half : r.shift != 0) || eng.isOff(i, s, post);
  }
  // v'(f_x-, f_p-) G_x - v'(f_x+, f_p+) G_x of one set into g and mu; returns (v'J+)[c]
  template <class E> double rowsPart(E &eng, const rxAdjRec &r, int i, double *g, double *mu) {
    double vJ = 0.0;
    for (int s = 0; s < L.ns; ++s) {
      if (v[s] == 0.0) continue;
      const double vm = none(eng, r, i, s, false) ? 0.0 : s == r.c ? r.g * v[s] : v[s];
      const double vp = none(eng, r, i, s, true) ? 0.0 : v[s];
      if (vm != vp) inputs(i, s, vm - vp, mu);
      eng.eachJ(JM, s, [&](int j, double d) {
        if (j >= nBase) mu[j - nBase] += vm * d; else if (j < L.ns) g[j] += vm * d; });
      eng.eachJ(JP, s, [&](int j, double d) {
        if (j >= nBase) mu[j - nBase] -= vp * d;
        else if (j < L.ns) { g[j] -= vp * d * (j == r.c ? r.g : 1.0); if (j == r.c) vJ += vp * d; } });
    }
    return vJ;
  }
  // the second-order part of the jump of the tangents (formulas at the top; row c of G_x is g times the unit row), one
  // set: the terms with a landing time that an eta moves.  Returns (v'J+)[c]
  template <class E> double etaPart(E &eng, const rxAdjRec &r, int i, int k, const double *l, double *g) {
    double *mu = eng.mu(k);
    for (int a = 0; a < L.nP; ++a) {
      const double La = l[(size_t)r.c * L.np + L.pa(a)], *Lap = l + (size_t)L.T(a, r.c) * L.np;
      double sf = 0.0;
      for (int s = 0; s < L.ns; ++s) { const double x = eng.val(k, L.T(a, s)); v[s] += La * x; sf += x * df[s]; }
      for (int p = 0; p < L.np; ++p) mu[p] += Lap[p] * sf;
    }
    double st = 0.0;
    for (size_t s = 0; s < ft.size(); ++s) st += v[s] * ft[s];
    if (st != 0.0) addRow(mu, l, r.c, st);
    return rowsPart(eng, r, i, g, mu);
  }
  // the same, the terms of a multiply, whose G_x moves with F: raw F_a x-_c in T_a, raw F_p T-_a and (with the lag) raw
  // F_p f-_c.  Returns the factor of F_p
  template <class E> double multPart(E &eng, const rxAdjRec &r, int k, const double *D, double *g) {
    double sT = v[r.c] * fm[r.c];
    for (int a = 0; a < L.nA; ++a) {
      const double x = eng.val(k, L.T(a, r.c));
      if (a < L.nP) g[r.c] += r.b * D[(size_t)r.c * L.np + L.pa(a)] * x;
      sT += x * ym[L.T(a, r.c)];
    }
    return r.b * sT;
  }
  // all of it, into mu and G (the part of lambda_x, to be added once the costate has been through G_x).  l, D: the lag
  // rows (NULL: the record does not move) and the dF block.  false: there is none
  template <class E> bool tangentPart(E &eng, const rxAdjRec &r, int i, double t, const double *l, const double *D) {
    if (!L.on() || r.c >= L.ns) return false;
    const bool mv = etaMoves(r.c, l), mult = r.timesX && D != NULL;
    if (!mv && !mult) return false;
    const double b = r.b * (r.timesX ? ym[r.c] : 1.0);
    rxMemAssign(adjointSweep, G, (size_t)eng.nSet * L.ns, 0.0);
    if (l == NULL) rxMemAssign(adjointSweep, fm, nBase, 0.0);
    if (mv) { eng.jac(t, ym.data(), JM, false); eng.jac(t, yp.data(), JP, true); rhsTime(eng, r, i, t); }
    for (int k = 0; k < eng.nSet; ++k) {
      double *g = &G[(size_t)k * L.ns], gf = 0.0;
      rxMemAssign(adjointSweep, v, L.ns, 0.0);
      const double vJ = mv ? etaPart(eng, r, i, k, l, g) : 0.0, sT = mult ? multPart(eng, r, k, D, g) : 0.0;
      for (int s = 0; s < L.ns; ++s) gf += g[s] * fm[s];
      addRow(eng.mu(k), l, r.c, gf);
      addRow(eng.mu(k), D, r.c, sT - vJ * b);
    }
    return true;
  }
  // mu += x times row s of the block B (NULL: none)
  void addRow(double *mu, const double *B, int s, double x) const {
    if (B != NULL) for (int p = 0; p < L.np; ++p) mu[p] += x * B[(size_t)s * L.np + p];
  }
  // the lag rows of record r (NULL: no parameter moves it)
  template <class E> const double *lagOf(E &eng, const rxAdjRec &r, int i) {
    const double *l = r.lag ? eng.L(i) : NULL;
    if (l == NULL) return NULL;
    return moves(r.c, l) ? l : NULL;
  }
  // record i at time t.  y: the state after it in, before it out
  template <class E> void reverse(E &eng, int i, double t, std::vector<double> &y) {
    const rxAdjRec &r = R[i];
    yp = y; eng.before(i, y); ym = y;
    const bool on = r.sw > 0 && eng.isOff(i, r.c, false);
    if (r.sw != 0 && W[r.win].live) switchPart(eng, r, t, on);
    const double *D = r.b == 0.0 ? NULL : r.D.empty() ? eng.F(i) : r.D.data(), *l = lagOf(eng, r, i);
    if (l != NULL) {
      const bool hist = r.sw > 0 && !on;   // (a start that leaves c on: only the dose history f reads moves with it)
      if (hist) ym = yp;
      timePart(eng, r, i, t, l + (size_t)r.c * L.np);
      if (hist) { ym = y; l = NULL; }
    }
    parPart(eng, r.c, D, r.b * (r.timesX ? ym[r.c] : 1.0));
    const bool tan = tangentPart(eng, r, i, t, l, D);
    if (r.g != 1.0) eng.mapX(r.c, r.g);
    if (tan) eng.addX(G.data());
  }
};
#endif
