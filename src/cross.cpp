#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cmath>
#include <cstdint>
#include <algorithm>
#include <string>
#include <vector>
#include <boost/math/tools/roots.hpp>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxMemAlloc.h"
#include "cross.h"

// Threshold crossings: crossing k is the k-th crossTime()/crossValue() call
// site of the model, crossTime(g, dir) the first time g reaches 0 (dir 1:
// rising, -1: falling, 0: either).  The record loop probes g at both ends of
// every solved interval, and watches the model's own evaluations of g while
// it integrates, and locates a crossing with toms748 on the re-integrated
// solution.
//
// Sensitivities: rxS() gives a crossing model frozen copies of its ODE states
// (rx_crossW<m>_<state>, d/dt = 0) and passes m to crossTime(g, dir, m, gW).
// At the crossing the copies, and the sensitivities of the copies, take the
// values of their source states, so gW (g on the copies) differentiates to
// dg/dp at the crossing; crossDot() supplies dg/dt there.
//
// A solve may evaluate other models than the one it was set up with
// (nlmixr2est swaps them): every crossing model registers its own functions
// and states when it loads, the record loop binds the one it solves, and the
// call sites are counted by the probes.

extern t_calc_lhs calc_lhs;
extern t_dydt dydt;

struct rxCrossState {
  double tau = NA_REAL;    // crossing time (NA until crossed)
  double gLast = NA_REAL;  // g at the last probe
  double dot = NA_REAL;    // dg/dt at the crossing (Inf: the time is fixed)
  int crossed = 0;
  int have = 0;            // gLast holds a probe
  int m = 0;               // frozen-state group of the call site (0: none)
  int pending = 0;         // freeze at the end of this interval
  double gRun = NA_REAL;   // the last g the solver was seen to evaluate, at tRun
  double tRun = NA_REAL;
  double cA = NA_REAL;     // the first crossing the solver was seen to step
  double cB = NA_REAL;     // over: g before it at cA, after it at cB
};

// A frozen state and its source (state indices)
struct rxCrossCopy {
  int m;
  int dst;
  int src;
};

static int _rxCrossN = 0;
static std::vector<std::vector<rxCrossState> > _rxCrossSt;

extern "C" int rxCrossN(void) {
  return _rxCrossN;
}


// The frozen states rx_crossW<m>_<name> (and every state whose name holds
// that prefix, e.g. its sensitivities) and the states they copy: the name
// without the prefix
static std::vector<rxCrossCopy> rxCrossCopiesOf(const std::vector<std::string> &state) {
  std::vector<rxCrossCopy> ret;
  const char *pre = "rx_crossW";
  size_t lp = strlen(pre);
  int n = (int)state.size();
  for (int i = 0; i < n; i++) {
    const std::string &nm = state[i];
    size_t p = nm.find(pre);
    if (p == std::string::npos) continue;
    size_t q = p + lp;
    int m = 0;
    while (q < nm.size() && isdigit((unsigned char)nm[q])) m = 10 * m + (nm[q++] - '0');
    if (m == 0 || q >= nm.size() || nm[q] != '_') continue;
    std::string src = nm.substr(0, p) + nm.substr(q + 1);
    for (int j = 0; j < n; j++) {
      if (src == state[j]) {
        ret.push_back(rxCrossCopy{m, i, j});
        break;
      }
    }
  }
  return ret;
}

// The functions and frozen-state map of a crossing model
struct rxCrossModel {
  DL_FUNC lsoda = NULL;   // dydt_liblsoda
  DL_FUNC dydt = NULL;
  t_calc_lhs lhs = NULL;
  int nlhs = 0;
  int nState = -1;
  std::vector<rxCrossCopy> copies;
};

// Every loaded crossing model registers itself (generated _rxCrossReg())
static std::vector<rxCrossModel> _rxCrossModels;

// The setup model of the solve (rxode2's global functions)
static rxCrossModel _rxCrossSetup;

extern "C" void _rxCrossRegister(int on, DL_FUNC lsoda, DL_FUNC dydtF, DL_FUNC lhs,
                                 int nlhs, const char **state, int n) {
  for (size_t i = 0; i < _rxCrossModels.size(); i++) {
    if (_rxCrossModels[i].dydt == dydtF) {
      _rxCrossModels.erase(_rxCrossModels.begin() + (long)i);
      break;
    }
  }
  if (!on) return;
  rxCrossModel m;
  m.lsoda = lsoda;
  m.dydt = dydtF;
  m.lhs = (t_calc_lhs)lhs;
  m.nlhs = nlhs;
  m.nState = n;
  std::vector<std::string> st(state, state + n);
  m.copies = rxCrossCopiesOf(st);
  _rxCrossModels.push_back(m);
}

// Set by rxSolve() from rxModelVars()$flags["nCross"]
extern "C" void rxCrossSetN(int n) {
  _rxCrossN = n < 0 ? 0 : n;
  _rxCrossSt.clear();
  _rxCrossSetup = rxCrossModel();
}

extern "C" void rxCrossSetCopies(SEXP state) {
  _rxCrossSetup = rxCrossModel();
  if (_rxCrossN == 0 || TYPEOF(state) != STRSXP) return;
  std::vector<std::string> st;
  for (int i = 0; i < Rf_length(state); i++) st.push_back(CHAR(STRING_ELT(state, i)));
  _rxCrossSetup.nState = (int)st.size();
  _rxCrossSetup.copies = rxCrossCopiesOf(st);
}

// The model the current thread is solving
static thread_local const rxCrossModel *_rxCrossCur = NULL;

// Bind the model whose dydt (or dydt_liblsoda) the record loop was given, with
// neq states; 0 when it cannot be probed safely (a model it does not know with
// another state count than the solve's setup model)
int rxCrossBind(DL_FUNC f, int neq) {
  _rxCrossCur = NULL;
  for (const rxCrossModel &m : _rxCrossModels) {
    if (f != NULL && (m.dydt == f || m.lsoda == f)) {
      if (m.nState != neq) return 0;
      _rxCrossCur = &m;
      return 1;
    }
  }
  if (neq != _rxCrossSetup.nState || calc_lhs == NULL) return 0;
  _rxCrossSetup.lhs = calc_lhs;
  _rxCrossSetup.dydt = (DL_FUNC)dydt;
  _rxCrossSetup.nlhs = getRxSolve2_()->op->nlhs;
  _rxCrossCur = &_rxCrossSetup;
  return 1;
}

// Sized once per rxSolve() setup, before any thread solves a subject; each
// subject's call sites are then only touched by the thread solving it
extern "C" void rxCrossAlloc(int nSize) {
  if (_rxCrossN == 0) return;
  rxMemAssign(crossState, _rxCrossSt, (size_t)(nSize > 0 ? nSize : 0),
              std::vector<rxCrossState>());
}

static rxCrossState *rxCrossGet(int subj, int k) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return NULL;
  std::vector<rxCrossState> &v = _rxCrossSt[(size_t)subj];
  if (k < 1 || (size_t)k > v.size()) return NULL;
  return &v[(size_t)(k - 1)];
}

// The subject has at least n call sites
static void rxCrossEnsure(int subj, int n) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return;
  std::vector<rxCrossState> &v = _rxCrossSt[(size_t)subj];
  if (v.size() < (size_t)n) rxMemResize(crossState, v, (size_t)n);
}

void rxCrossSubjectInit(int subj) {
  if (subj < 0 || (size_t)subj >= _rxCrossSt.size()) return;
  _rxCrossSt[(size_t)subj].clear();
}

// While the record loop integrates a subject's interval, the model's own
// evaluations of g (in dydt()) are watched, so a crossing that goes back
// between two records is still found
static thread_local int _rxCrossWatchSubj = -1;

void rxCrossWatch(int subj) {
  _rxCrossWatchSubj = subj;
}

// g0 -> g1 crosses 0 in the direction dir
static inline bool rxCrossTransition(double g0, double g1, double dir) {
  bool up = g0 < 0.0 && g1 >= 0.0, down = g0 > 0.0 && g1 <= 0.0;
  if (dir > 0) return up;
  if (dir < 0) return down;
  return up || down;
}

// A solver evaluation of g at t (in time order): the first crossing between
// two of them is a candidate
static inline void rxCrossSee(rxCrossState *st, double t, double g, double dir) {
  if (st->crossed || ISNAN(g) || ISNA(st->tRun) || t < st->tRun) return;
  if (ISNA(st->cB) && rxCrossTransition(st->gRun, g, dir)) {
    st->cA = st->tRun;
    st->cB = t;
  }
  st->gRun = g;
  st->tRun = t;
}

// One probe of the model: g, direction and frozen-state group of each call
// site (g is NaN for a call site the lhs did not reach)
struct rxCrossProbeVal {
  std::vector<double> v;
  int n = 0;
  double g(int k) const { return k <= n ? v[3 * (size_t)(k - 1)] : R_NaN; }
  double dir(int k) const { return k <= n ? v[3 * (size_t)(k - 1) + 1] : 0.0; }
  int m(int k) const { return k <= n ? (int)v[3 * (size_t)(k - 1) + 2] : 0; }
};

// While probing, _rxCross() records into this instead of returning a value
static thread_local rxCrossProbeVal *_rxCrossProbe = NULL;

// what & 15: 0 crossTime, 1 crossValue, 2 crossDot (dg/dt at the crossing),
// 3 crossBefore (1 until the crossing, then 0); what >> 4: frozen-state group
extern "C" double _rxCross(int cSub, double t, int what, int k, double g, double dir) {
  int w = what & 15;
  if (_rxCrossProbe != NULL) {
    if (k >= 1) {
      rxCrossProbeVal &p = *_rxCrossProbe;
      if (k > p.n) {
        rxMemResize(fixed, p.v, 3 * (size_t)k, R_NaN);
        for (int j = p.n; j < k; j++) p.v[3 * (size_t)j + 1] = p.v[3 * (size_t)j + 2] = 0.0;
        p.n = k;
      }
      p.v[3 * (size_t)(k - 1)] = g;
      p.v[3 * (size_t)(k - 1) + 1] = dir;
      p.v[3 * (size_t)(k - 1) + 2] = (double)(what >> 4);
    }
    return w == 1 ? g : NA_REAL;
  }
  rxCrossState *st = rxCrossGet(cSub, k);
  if (st != NULL && cSub == _rxCrossWatchSubj) rxCrossSee(st, t, g, dir);
  bool after = st != NULL && st->crossed && t >= st->tau;
  switch (w) {
  case 0: return after ? st->tau : NA_REAL;
  case 1: return after ? 0.0 : g;
  case 2: return after ? st->dot : NA_REAL;
  default: return after ? 0.0 : 1.0;
  }
}

// Probe the model at (t, y) through its lhs; no in-model random draws
// (inLhs = 0).  The subject gets a state for every call site seen.
static void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t,
                         double *y, rxCrossProbeVal &p) {
  const rxCrossModel &mod = *_rxCrossCur;
  static thread_local std::vector<double> lhs;
  rxMemResize(fixed, lhs, mod.nlhs > 0 ? (size_t)mod.nlhs : 1);
  p.n = 0;
  p.v.clear();
  int inLhs = ind->inLhs;
  ind->inLhs = 0;
  _rxCrossProbe = &p;
  mod.lhs(subj, t, y, lhs.data());
  _rxCrossProbe = NULL;
  ind->inLhs = inLhs;
  rxCrossEnsure(subj, p.n);
}

// dg/dt of crossing k at (tau, y): a central difference along the trajectory
// direction (dy/dt, 1)
static double rxCrossDot(rx_solving_options_ind *ind, int subj, int k, int neq,
                         double tau, const double *y) {
  std::vector<double> f(neq), yh(neq);
  rxCrossProbeVal p;
  std::copy(y, y + neq, yh.begin());
  int nq[2] = {neq, subj};
  ((t_dydt)_rxCrossCur->dydt)(nq, tau, yh.data(), f.data());
  double h = 6e-6 * std::max(fabs(tau), 1.0);
  for (int j = 0; j < neq; j++) yh[j] = y[j] + h * f[j];
  rxCrossProbe(ind, subj, tau + h, yh.data(), p);
  double gp = p.g(k);
  for (int j = 0; j < neq; j++) yh[j] = y[j] - h * f[j];
  rxCrossProbe(ind, subj, tau - h, yh.data(), p);
  return (gp - p.g(k)) / (2.0 * h);
}

// Frozen states of group m take their source values from y
static void rxCrossFreeze(int m, int neq, const double *y, double *out) {
  if (m <= 0 || _rxCrossCur->nState != neq) return;
  for (const rxCrossCopy &c : _rxCrossCur->copies) {
    if (c.m == m && c.dst < neq && c.src < neq) out[c.dst] = y[c.src];
  }
}

static bool rxCrossHasCopies(int m) {
  if (m <= 0) return false;
  for (const rxCrossCopy &c : _rxCrossCur->copies) {
    if (c.m == m) return true;
  }
  return false;
}

// At the start of an interval (after any dose at xs): a dose that moved g
// across crosses at xs, a fixed time.  The first probe of a subject only
// records g.
void rxCrossStart(rx_solving_options_ind *ind, int subj, int neq, double xs, double *ys) {
  static thread_local rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xs, ys, p);
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    double gk = p.g(k);
    if (st == NULL || st->crossed || ISNAN(gk)) continue;
    if (st->have && rxCrossTransition(st->gLast, gk, p.dir(k))) {
      st->crossed = 1;
      st->tau = xs;
      st->dot = R_PosInf;
      st->m = p.m(k);
      // the solver may not restart here: freeze at the end of the interval
      st->pending = rxCrossHasCopies(st->m);
    }
    st->gLast = gk;
    st->have = 1;
    if (ISNA(st->cB)) {
      st->gRun = gk;
      st->tRun = xs;
    }
  }
}

// Time in (xs, xout] where crossing k's g reaches 0 (g0 at xs, g1 at
// xout), from g re-integrated from ys
static double rxCrossRoot(rx_solving_options_ind *ind, int subj, int k, int neq,
                          double xs, const double *ys, double xout, double g0,
                          double g1, const rxTteInteg &integ) {
  std::vector<double> tmp(neq);
  rxCrossProbeVal p;
  auto f = [&](double t) {
    std::copy(ys, ys + neq, tmp.begin());
    integ(tmp.data(), xs, t);
    rxCrossProbe(ind, subj, t, tmp.data(), p);
    return p.g(k);
  };
  boost::uintmax_t maxIter = 100;
  boost::math::tools::eps_tolerance<double> tol(40);
  try {
    std::pair<double, double> r =
      boost::math::tools::toms748_solve(f, xs, xout, g0, g1, tol, maxIter);
    return 0.5 * (r.first + r.second);
  } catch (...) {
    // g is not continuous in t here: interpolate the end values
    return xs + (xout - xs) * g0 / (g0 - g1);
  }
}

// The candidate crossing in (xs, xout], confirmed on the re-integrated
// trajectory: *tA/*gA and *tB/*gB bracket it and yA is the state at *tA.  A
// candidate after xout is kept for a later interval; *used is set when the
// integrator was used.
static int rxCrossConfirm(rx_solving_options_ind *ind, int subj, int k, int neq,
                          rxCrossState *st, double xs, const double *ys, double xout,
                          double dir, double *tA, double *gA, double *tB, double *gB,
                          std::vector<double> &yA, const rxTteInteg &integ, int *used) {
  if (ISNA(st->cB) || st->cB > xout) return 0;
  double a = st->cA > xs ? st->cA : xs, b = st->cB;
  st->cA = st->cB = NA_REAL;
  if (!(b > a)) return 0;
  *used = 1;
  std::vector<double> yb(neq);
  rxCrossProbeVal p;
  std::copy(ys, ys + neq, yA.begin());
  double ga = st->gLast;
  if (a > xs) {
    integ(yA.data(), xs, a);
    rxCrossProbe(ind, subj, a, yA.data(), p);
    ga = p.g(k);
  }
  std::copy(yA.begin(), yA.end(), yb.begin());
  integ(yb.data(), a, b);
  rxCrossProbe(ind, subj, b, yb.data(), p);
  double gb = p.g(k);
  if (ISNAN(ga) || ISNAN(gb) || !rxCrossTransition(ga, gb, dir)) return 0;
  *tA = a;
  *gA = ga;
  *tB = b;
  *gB = gb;
  return 1;
}

// Crossing k at tau in (xs, xout]: dg/dt there, and the frozen states
static void rxCrossFound(rx_solving_options_ind *ind, int subj, int k, int neq,
                         rxCrossState *st, double xs, const double *ys, double xout,
                         double *yout, const rxTteInteg &integ) {
  std::vector<double> yStar(yout, yout + neq);
  if (st->tau < xout) {
    std::copy(ys, ys + neq, yStar.begin());
    integ(yStar.data(), xs, st->tau);
  }
  st->dot = rxCrossDot(ind, subj, k, neq, st->tau, yStar.data());
  if (!R_FINITE(st->dot) || st->dot == 0.0) st->dot = R_PosInf;
  rxCrossFreeze(st->m, neq, yStar.data(), yout);
}

// After the interval (xs, xout] is solved: locate the crossings in it.
// Returns 1 when the integrator was used or the state changed (it must
// restart).
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ) {
  rxCrossProbeVal p;
  rxCrossProbe(ind, subj, xout, yout, p);
  int used = 0;
  for (int k = 1; k <= p.n; k++) {
    rxCrossState *st = rxCrossGet(subj, k);
    if (st == NULL) continue;
    if (st->pending) {
      // crossed at xs by a dose: the frozen states take the values there
      rxCrossFreeze(st->m, neq, ys, yout);
      st->pending = 0;
      used = 1;
    }
    double g1 = p.g(k), dir = p.dir(k);
    if (st->crossed || ISNAN(g1)) continue;
    if (st->have) {
      // the first crossing: one the solver was seen to step over, else one
      // between the interval's ends
      double tA = xs, gA = st->gLast, tB = xout, gB = g1;
      std::vector<double> yA(ys, ys + neq);
      if (rxCrossConfirm(ind, subj, k, neq, st, xs, ys, xout, dir, &tA, &gA, &tB, &gB,
                         yA, integ, &used) ||
          rxCrossTransition(st->gLast, g1, dir)) {
        if (tA == xs) std::copy(ys, ys + neq, yA.begin());
        st->crossed = 1;
        st->m = p.m(k);
        st->tau = (gB == 0.0 || !(tB > tA)) ? tB :
          rxCrossRoot(ind, subj, k, neq, tA, yA.data(), tB, gA, gB, integ);
        rxCrossFound(ind, subj, k, neq, st, xs, ys, xout, yout, integ);
        used = 1;
      }
    }
    st->gLast = g1;
    st->have = 1;
    if (ISNA(st->cB)) {
      st->gRun = g1;
      st->tRun = xout;
    }
  }
  if (used && ind->delayHistOn) {
    // the root finding left the delay() history inside the interval
    std::vector<double> tmp(ys, ys + neq);
    integ(tmp.data(), xs, xout);
  }
  return used;
}
