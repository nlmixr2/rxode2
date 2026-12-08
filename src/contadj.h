#ifndef RXODE2_CONTADJ_H
#define RXODE2_CONTADJ_H
#include "rxProtect.h"
// Continuous seeded adjoint: the solver-agnostic forward history and the generic backward.
// #included at the end of rk4s.cpp.
//
// The forward is whatever solver the user chose, run unchanged.  While `.rxContAdj(1)` is on and a seeded
// solve is active, the solver's accepted steps are recorded for the leading nBase states (a "history"):
//   - dop853: the dense output of every step (rkContDopOut), liblsoda: the Nordsieck array (rkContPushLs),
//   - every other solver: its accepted step points (rkContAcc, one hook per solver family), interpolated by
//     quintic Hermite polynomials from (y, f, f') at both ends, f' = J f + df/dt.
// After the forward, rkContEnd integrates the continuous adjoint
//   lambda' = -J(y(t))^T lambda,  mu' = -F_p(y(t))^T lambda
// backward over each interval between records with the VJP companion on the interpolated primal, adds the
// observation seeds through the K-set driver (rk4sSeededSweep), treats a bolus or a constant infusion as the
// identity on lambda and a reset as a zeroing, and declines everything else (rk4sRefuse).
//
// The backward method of an interval is a property of the configuration (rkContBwdFor), never chosen while
// solving: an explicit Dormand-Prince 8(5,3) march on the forward's own step mesh; for an LSODA history the
// backward mirrors the forward's recorded method per step: a decoupled explicit march over Adams runs, a
// linearly implicit ROS3P march over BDF runs (rkContMarchMirror).

std::atomic<int> _rkContModeA(0);
static double _rkContTolFac = 1.0;
static int _rkContQuadErr = 1;
static double _rkContDecTol = 30.0;   // tolerance factor of the decoupled (LSODA Adams) march, on top of tolFac

// .rxContAdj(): the settings before the change (mode, tolFac, quadErr, decTol); NULL / NA leave one unchanged
extern "C" SEXP _rxode2_rxContAdj(SEXP modeS, SEXP tolS, SEXP quadS, SEXP decS) {
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(REALSXP, 4));
  REAL(r)[0] = (double)_rkContModeA.load(); REAL(r)[1] = _rkContTolFac; REAL(r)[2] = (double)_rkContQuadErr;
  REAL(r)[3] = _rkContDecTol;
  if (!Rf_isNull(decS) && R_FINITE(Rf_asReal(decS)) && Rf_asReal(decS) > 0.0) _rkContDecTol = Rf_asReal(decS);
  if (!Rf_isNull(modeS) && Rf_asInteger(modeS) != NA_INTEGER) _rkContModeA = Rf_asInteger(modeS);
  if (!Rf_isNull(tolS) && R_FINITE(Rf_asReal(tolS)) && Rf_asReal(tolS) > 0.0) _rkContTolFac = Rf_asReal(tolS);
  if (!Rf_isNull(quadS) && Rf_asInteger(quadS) != NA_INTEGER) _rkContQuadErr = Rf_asInteger(quadS);
  return r;
}
bool rkContModeOn(void) { return _rkContModeA.load() != 0; }
bool rkContSeeded(void) { return rk4sSeedActive(); }

// ---- forward history (solver-agnostic) ----
// A list of accepted steps [lo, hi] of the leading nb states.  Step type nq: -1 dop853's dense output
// rcont1..8 (8 nb doubles, origin t0, length h), -3 quintic Hermite c = [y0 f0 d0 y1 f1 d1] with d = f' = J f
// (6 nb), >= 0 LSODA's Nordsieck polynomial of order nq (nq + 1 nb).
struct rkContHist {
  int nb = 0;
  std::vector<double> lo, hi, t0, h, c, ih;   // ih: 1 / h
  std::vector<int> nq;
  std::vector<char> bdf;                      // LSODA: the step used the stiff (BDF) method
  std::vector<size_t> off;
  size_t nStep() const { return lo.size(); }
  void seal() { rxMemResize(adjointSweep, ih, h.size()); for (size_t i = 0; i < h.size(); ++i) ih[i] = 1.0 / h[i]; }
  void add(double a, double b, double o, double hh, int q, size_t nd, bool bd = false) {
    lo.push_back(a); hi.push_back(b); t0.push_back(o); h.push_back(hh); nq.push_back(q); bdf.push_back(bd);
    off.push_back(c.size()); rxMemResize(adjointSweep, c, c.size() + nd);
  }
  // y(t) (the first nc states, default all) from step a
  void eval(size_t a, double t, double *out, int nc = -1) const {
    const int nbo = nc < 0 ? nb : nc;
    const double *cp = &c[off[a]];
    const double s = (t - t0[a]) * ih[a];
    const int q = nq[a];
    if (q == -1) {
      const double s1 = 1.0 - s;
      const double *c1 = cp, *c2 = cp + nb, *c3 = cp + 2 * nb, *c4 = cp + 3 * nb, *c5 = cp + 4 * nb, *c6 = cp + 5 * nb,
        *c7 = cp + 6 * nb, *c8 = cp + 7 * nb;
      for (int i = 0; i < nbo; ++i)
        out[i] = c1[i] + s * (c2[i] + s1 * (c3[i] + s * (c4[i] + s1 * (c5[i] + s * (c6[i] + s1 * (c7[i] + s * c8[i]))))));
    } else if (q == -3) {
      const double s2 = s * s, s3 = s2 * s, s4 = s3 * s, s5 = s4 * s, hh = h[a];
      const double a0 = 1.0 - 10.0 * s3 + 15.0 * s4 - 6.0 * s5, a1 = hh * (s - 6.0 * s3 + 8.0 * s4 - 3.0 * s5),
        a2 = hh * hh * (0.5 * s2 - 1.5 * s3 + 1.5 * s4 - 0.5 * s5), a3 = 1.0 - a0,
        a4 = hh * (-4.0 * s3 + 7.0 * s4 - 3.0 * s5), a5 = hh * hh * (0.5 * s3 - s4 + 0.5 * s5);
      const double *y0 = cp, *f0 = cp + nb, *d0 = cp + 2 * nb, *y1 = cp + 3 * nb, *f1 = cp + 4 * nb, *d1 = cp + 5 * nb;
      for (int i = 0; i < nbo; ++i)
        out[i] = a0 * y0[i] + a1 * f0[i] + a2 * d0[i] + a3 * y1[i] + a4 * f1[i] + a5 * d1[i];
    } else {
      for (int i = 0; i < nbo; ++i) {
        double v = cp[(size_t)q * nb + i];
        for (int j = q - 1; j >= 0; --j) v = v * s + cp[(size_t)j * nb + i];
        out[i] = v;
      }
    }
  }
};

// ---- forward event recorder ----
// The plain forward's events (a hook around every record of the dop853 / liblsoda event loops) recorded as the
// discrete sweep's own event structures: rk4s_dose (the jump maps rk4sApplyEventJumps transposes), rk4s_infus (the
// infusion windows rk4sBuildInfusMaps turns into the in-window forcing and the moving-end transversality) and, per
// modeled-lag bolus, f(z-) - f(z+) (the exact moving-time term).  An event's step is its ordinal here; rkContEnd
// maps it to the knot of its time.
struct rkContEv {
  bool bad = false;
  const char *why = NULL;                   // the decline reason when bad
  int nb = 0, eff = 0, sub = -1, dfOff = -1, lagOff = -1, rateOff = -1;   // the layout's dose-modifier blocks
  t_dydt fn = NULL;                         // the model's dydt (f around the events)
  std::vector<double> evT;                  // time of every event ordinal
  std::vector<rk4s_dose> doses;
  std::vector<double> lagRow;               // per dose: f(z-) - f(z+) (nb values) or NaN
  std::vector<rk4s_infus> infus;
  std::vector<size_t> obsDose;              // per record: the doses recorded before it
  std::vector<double> recT;                 // per record: the time the forward used
  // the event in flight (Pre -> Post)
  int pLagCmt = -1, pLagWhI = 0, pLagWh0 = 0, pKey = -1, pOpen = -1, pBol = -1;
  double pIr = 0.0;
  std::vector<double> pFm, pFp, pZ;
  rxAdjVec y, dy;                           // rk4sModelF scratch
  size_t ord(double t) { evT.push_back(t); return evT.size() - 1; }
  void add(rk4s_dose d, int rec = -1) { d.idx = (int)doses.size(); d.rec = rec; doses.push_back(d); rxMemResize(adjointSweep, lagRow, doses.size() * (size_t)nb, R_NaN); }
};
// A converged steady-state dose (ss = 1 / 2, ss infusion, continuous infusion), noted by the forward loop
// (rkContSsResume) from handleSS's hand-off: the period it closes is re-solved in rkContEnd.
struct rkContSsEv {
  double t = 0.0;                      // dose time
  int rec = 0, cmt = -1;               // record index, dosed compartment
  int kind = 0;                        // 0 bolus period (ii), 1 two-phase infusion period, 2 constant state (f(z) + R e = 0)
  bool ss2 = false;                    // superposition: x += z0
  double ii = 0.0, dur = 0.0, dur2 = 0.0, rate = 0.0, rate2 = 0.0;
  int neq0 = 0, neq1 = 0;
  std::vector<double> z0, ref;         // the period's start state; the state it must return to (before a bolus)
  double T() const { return kind == 0 ? ii : dur + dur2; }
};
// the forward's ss clock: covariates are read at the dose record (ssTime, idx) while a period is re-solved or marched
struct rkContSsClock {
  rx_solving_options_ind *ind; int idx0; double t0;
  rkContSsClock(rx_solving_options_ind *i, const rkContSsEv &E) : ind(i), idx0(i->idx), t0(i->ssTime) { i->idx = E.rec; i->ssTime = E.t; }
  ~rkContSsClock() { ind->idx = idx0; ind->ssTime = t0; }
};

// The recording of one subject's forward (a thread solves one subject at a time).
struct rkContSink {
  rkContHist H;
  rkContEv ev;
  std::vector<rkContSsEv> ss;
  const char *ssBad = NULL;                   // a steady state this engine cannot differentiate (declines the subject)
  int nb = 0, kind = 0;                       // kind: 0 generic record loop / dop853, 2 liblsoda
  bool gen = false, nat = false;              // gen: inside a segment solve; nat: dop853's own dense output is the source
  bool stiffFwd = false;                      // a Rosenbrock / implicit-RK forward: its steps take the linearly implicit march (like LSODA's BDF steps)
  std::vector<double> tt, yy;                 // this segment's accepted step points
  long long nAcc = 0, natN = 0;               // step hooks fired (points / native steps) in this segment
  bool coarse = false;                        // a segment no step hook saw: no usable history
  int neq[2] = {0, 0}; int nOde = 0;
  t_dydt fn = NULL;
  // the dose-history state (tlast, tfirst, dose of tad() / tlast() / tafd() / dose() / podo(), total and per
  // compartment) after the records up to time dsT[k]: the backward evaluates the model with the state the
  // forward had in each interval, not the end-of-solve state
  std::vector<double> dsT, ds;
  int dsN = 0;                                // doubles per snapshot: 3 + 3 ncmt
};
// one recording per thread slot (the shared core's slot table: no thread-local storage)
static rkContSink *_rkSinkSlot[RXADJ_SLOTS] = {NULL};
static rkContSink *_rkSinkNone = NULL;        // a thread id past the slots: never records (rkContBegin)
static inline bool rkContSlotOk() { const int t = rk4sAdjTid(); return t >= 0 && t < RXADJ_SLOTS; }
static inline rkContSink *&rkContSinkRef() {
  const int t = rk4sAdjTid();
  return t >= 0 && t < RXADJ_SLOTS ? _rkSinkSlot[t] : _rkSinkNone;
}

// the model ind_dop() names for the ind_dop0() it calls (NULL: the installed model), per thread slot
bool rkContRecOn(void) { return rkContModeOn() && rkContSinkRef() != NULL; }   // the mode test first: a plain solve never looks up its slot
void rkContDrop(void) { delete rkContSinkRef(); rkContSinkRef() = NULL; }

// the dose-history state of ind as one snapshot: tlast, tfirst, curDose, then tlastS, tfirstS, curDoseS
static void rkContDoseGet(const rx_solving_options_ind *ind, int ncmt, double *o) {
  o[0] = ind->tlast; o[1] = ind->tfirst; o[2] = ind->curDose;
  std::copy(ind->tlastS, ind->tlastS + ncmt, o + 3);
  std::copy(ind->tfirstS, ind->tfirstS + ncmt, o + 3 + ncmt);
  std::copy(ind->curDoseS, ind->curDoseS + ncmt, o + 3 + 2 * ncmt);
}
static void rkContDoseSet(rx_solving_options_ind *ind, int ncmt, const double *o) {
  ind->tlast = o[0]; ind->tfirst = o[1]; ind->curDose = o[2];
  std::copy(o + 3, o + 3 + ncmt, ind->tlastS);
  std::copy(o + 3 + ncmt, o + 3 + 2 * ncmt, ind->tfirstS);
  std::copy(o + 3 + 2 * ncmt, o + 3 + 3 * ncmt, ind->curDoseS);
}
// after the records at time t: keep the dose-history state when it changed
void rkContDoseState(rx_solving_options_ind *ind, double t) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL) return;
  rx_solving_options *op = getRxSolve_()->op;
  const int ncmt = op->neq + op->extraCmt;
  if (ind->tlastS == NULL) return;
  std::vector<double> cur(3 + 3 * (size_t)ncmt);
  rkContDoseGet(ind, ncmt, cur.data());
  const size_t n = S->dsT.size();
  S->dsN = (int)cur.size();
  auto same = [](double a, double b) { return a == b || (ISNA(a) && ISNA(b)); };
  if (n > 0 && std::equal(cur.begin(), cur.end(), S->ds.begin() + (n - 1) * cur.size(), same)) { return; }
  S->dsT.push_back(t);
  S->ds.insert(S->ds.end(), cur.begin(), cur.end());
}
int rkContNrd(void) { return rkContSinkRef() != NULL ? rkContSinkRef()->nb : 0; }
// the solver's own dense output is the source (plain dop853)
bool rkContNative(void) { return rkContSinkRef() != NULL && rkContSinkRef()->nat; }

// the op a thread with its own adjoint layout solves on (rk4sOnLay)
struct rkContOp {
  rx_solving_options oc; rx_solving_options *p;
  explicit rkContOp(rx_solving_options *op) {
    rk4sAdjSt *t = rk4sAdjMine();
    if (t != NULL && t->layOn) { oc = *op; rxAdjLaySet(&oc, t->lay); p = &oc; } else p = op;
  }
};

// the generic loop's forward method m: a stiff family (its backward mirrors it); ros6 (32), iiic6 (35),
// radauiia5 (36): few long steps and no dense output, so the Hermite history of a stiff rate is too coarse
static void rkContFwdKind(rkContSink &S, int m) {
  S.stiffFwd = m == 13 || m == 31 || m == 32 || (m >= 33 && m <= 38) || m == 108;
  if (m == 32 || m == 35 || m == 36) S.coarse = true;
}

// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda); false: nothing to
// record (the mode is off or this is not a seeded solve).
bool rkContBegin(rx_solving_options *op0, rx_solving_options_ind *ind, int kind, int solveid, t_dydt model) {
  if (!rkContModeOn() || !rkContSlotOk()) return false;
  if (rkContSinkRef() != NULL) { delete rkContSinkRef(); rkContSinkRef() = NULL; }
  if (!rk4sSeedActive()) return false;
  rkContOp O(op0); rx_solving_options *op = O.p;
  const int nb = op->adjNbase;
  if (nb <= 0) return false;
  rkContSinkRef() = rxMemTag(adjointSweep, new rkContSink());
  rkContSink &S = *rkContSinkRef();
  S.nb = nb; S.H.nb = nb; S.kind = kind;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
  if (kind == 0) rkContFwdKind(S, op0->stiff);
  rkContEv &E = S.ev;
  E.nb = nb; E.eff = rxEffNeq(ind, op); E.sub = solveid; E.fn = model;
  E.dfOff = op->adjDfOff; E.lagOff = op->adjDlagOff; E.rateOff = op->adjDrateOff;
  rxMemAssign(adjointSweep, E.obsDose, (size_t)ind->n_all_times, 0); rxMemAssign(adjointSweep, E.recT, (size_t)ind->n_all_times, NAN);
  return true;
}

// ---- the generic producer ----
// start of one interval's solve (rxSegmentSolve): the model context and the first point
void rkContSegBegin(int *neq, t_dydt fn, double xp, const double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || S->kind != 0) return;
  S->gen = true;
  S->neq[0] = neq[0]; S->neq[1] = neq[1]; S->nOde = neq[0]; S->fn = fn;
  S->nAcc = 0;
  S->tt.clear(); S->yy.clear();
  S->tt.push_back(xp);
  S->yy.insert(S->yy.end(), yp, yp + S->nb);
}
// an accepted step boundary (t, y) of any solver; a time not past the last point is a rewound
// (composite) solve: its later points are dropped
void rkContAcc(double t, const double *y) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->gen) return;
  const double tol = 1e-13 * (1.0 + fabs(t));
  size_t n = S->tt.size();
  if (n > 1 && fabs(S->tt[n - 1] - t) <= tol) return;
  while (n > 1 && S->tt[n - 1] > t) { --n; }
  rxMemResize(adjointSweep, S->tt, n); rxMemResize(adjointSweep, S->yy, n * (size_t)S->nb);
  if (S->tt[n - 1] >= t) return;
  S->tt.push_back(t);
  S->yy.insert(S->yy.end(), y, y + S->nb);
  S->nAcc++;
}
// the same for a solver that hands over only n states of its state (the symplectic family reports its
// coordinate half): no history of the base states
void rkContAccN(double t, const double *y, int n) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->gen) return;
  if (n < S->nb) { S->coarse = true; return; }
  rkContAcc(t, y);
}
// the step points (tt, yy) as quintic Hermite steps: f and d = f' from the model at each point
static void rkContMaterialize(rkContSink &S) {
  const int nb = S.nb, n = std::max(S.nOde, nb);
  const size_t np = S.tt.size();
  if (np < 2) return;
  std::vector<double> yf((size_t)n + 2, 0.0), ff(yf.size(), 0.0), yp2(yf.size()), fp2(yf.size());
  std::vector<double> pf((size_t)nb), pd((size_t)nb), cf((size_t)nb), cd((size_t)nb);
  // f and d = df/dt along the solution (J f + f_t) at point k: a one-sided difference along (1, f), toward the
  // inside of the segment (a covariate may change at its ends), one more right-hand side
  auto at = [&](size_t k, std::vector<double> &f, std::vector<double> &d) {
    std::fill(yf.begin(), yf.end(), 0.0);
    std::copy(S.yy.begin() + k * nb, S.yy.begin() + (k + 1) * nb, yf.begin());
    const double t = S.tt[k];
    S.fn(S.neq, t, yf.data(), ff.data());
    for (int i = 0; i < nb; ++i) f[i] = ff[i];
    double fm = 0.0, ym = 1.0;
    for (int i = 0; i < nb; ++i) { fm = std::max(fm, std::fabs(f[i])); ym = std::max(ym, std::fabs(yf[i])); }
    const double tm = std::max(1.0, std::fabs(t));
    const double eps = (k + 1 == np ? -1.5e-8 : 1.5e-8) * (fm > 0.0 ? std::min(ym / fm, tm) : tm);
    yp2 = yf; for (int i = 0; i < nb; ++i) yp2[i] += eps * f[i];
    std::fill(fp2.begin(), fp2.end(), 0.0);
    S.fn(S.neq, t + eps, yp2.data(), fp2.data());
    for (int i = 0; i < nb; ++i) d[i] = (fp2[i] - f[i]) / eps;
  };
  at(0, pf, pd);
  rkContHist &H = S.H;
  for (size_t k = 1; k < np; ++k) {
    at(k, cf, cd);
    const double a = S.tt[k - 1], b = S.tt[k];
    if (b > a) {
      const size_t o = H.c.size();
      H.add(a, b, a, b - a, -3, 6 * (size_t)nb, S.stiffFwd);
      double *c = &H.c[o];
      const double *y0 = S.yy.data() + (k - 1) * nb, *y1 = S.yy.data() + k * nb;
      for (int i = 0; i < nb; ++i) { c[i] = y0[i]; c[nb + i] = pf[i]; c[2 * nb + i] = pd[i]; c[3 * nb + i] = y1[i]; c[4 * nb + i] = cf[i]; c[5 * nb + i] = cd[i]; }
    }
    pf.swap(cf); pd.swap(cd);
  }
}
// end of one interval's solve: the end point; the points become steps unless the solver pushed its own
void rkContSegEnd(double xout, const double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->gen) return;
  if (S->nAcc == 0 && S->natN == 0 && xout > S->tt[0]) S->coarse = true;
  rkContAcc(xout, yp);
  S->gen = false;
  if (S->natN == 0) rkContMaterialize(*S);
  S->natN = 0;
  S->tt.clear(); S->yy.clear();
}
// dop853's solout (iout 1: no dense stages): every accepted step end is a point
void rkContDopPt(long int nr, double xold, double x, double *y, int *nptr, dop853_ctx_t *ctx, void *ud, int *irtrn) {
  (void)nr; (void)xold; (void)nptr; (void)ctx; (void)ud; (void)irtrn;
  rkContAcc(x, y);
}
// dop853's dense output (rcont1..8), the native source
void rkContDopOut(long int nr, double xold, double x, double *y, int *nptr, dop853_ctx_t *ctx, void *ud, int *irtrn) {
  (void)nr; (void)y; (void)nptr; (void)ud; (void)irtrn;
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !(x != xold)) return;   // the interval's start point
  rkContHist &H = S->H; const int nb = H.nb;
  const size_t o = H.c.size();
  H.add(xold, x, xold, ctx->hout, -1, 8 * (size_t)nb);
  const double *rc[8] = {ctx->rcont1, ctx->rcont2, ctx->rcont3, ctx->rcont4, ctx->rcont5, ctx->rcont6, ctx->rcont7, ctx->rcont8};
  for (int k = 0; k < 8; ++k) std::copy(rc[k], rc[k] + nb, &H.c[o + (size_t)k * nb]);
  S->natN++;
}
// yh: 1-based Nordsieck array of the last accepted step (yh[j][i], j = 1..nq+1, i = 1..neq); meth: 1 Adams, 2 BDF
void rkContPushLs(double tn, double hu, double h, int nq, double **yh, int meth) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL) return;
  rkContHist &H = S->H; const int nb = H.nb;
  const size_t o = H.c.size();
  H.add(tn - hu, tn, tn, h, nq, (size_t)(nq + 1) * nb, meth == 2);
  for (int j = 0; j <= nq; ++j)
    for (int i = 0; i < nb; ++i) H.c[o + (size_t)j * nb + i] = yh[j + 1][i + 1];
}

// ---- the event hooks (par_solve.cpp: around every record of the dop853 / liblsoda loops) ----
// Pre: yp is the state before record i (time xout); Post: after it (handleEvid1 and the steady-state handler ran)
static void rkContEvDecline(rkContEv &E, const char *why) { E.bad = true; E.why = why; }
static bool rkContOkWhI(int whI) {
  return whI == EVIDF_NORMAL || whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR || whI == EVIDF_REPLACE || whI == EVIDF_MULT ||
    whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_DUR_OFF;
}
static bool rkContSsDose(int wh0) { return wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SSINF; }   // noted by rkContSsResume
static bool rkContOkWh0(int wh0) {
  return wh0 == EVID0_REGULAR || wh0 == EVID0_RATEADJ || wh0 == EVID0_INFRM || wh0 == EVID0_PHANTOM || rkContSsDose(wh0);
}
static void rkContEvPush(rx_solving_options_ind *ind, rkContEv &E, rk4s_dose &d, int i) { d.ni = ind->_newind; E.add(d, i); }
// a normal dose: a bolus, with f(z-) kept when its time may move
static void rkContEvBolus(rx_solving_options_ind *ind, rkContEv &E, int i, int raw, int ev, int wh0, int cmt, double xout, double *yp) {
  if (wh0 == EVID0_PHANTOM || !isDose(ev) || (E.dfOff < 0 && E.lagOff < 0)) return;
  const int nb = E.nb;
  rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.type = 0;
  d.amt = getDose(ind, raw); d.amtF = getAmt(ind, ind->id, cmt, d.amt, xout, yp);
  rkContEvPush(ind, E, d, i);
  if (E.lagOff >= 0) {   // f(z-) of a bolus whose time may move
    E.pBol = (int)E.doses.size() - 1;
    rxMemResize(adjointSweep, E.pFm, (size_t)nb); rxMemAssign(adjointSweep, E.pZ, yp, yp + nb);
    rk4sModelF(ind, E.sub, E.eff, nb, xout, E.pZ.data(), E.pFm.data(), E.y, E.dy, E.fn);
  }
}
// replace (x_c := F raw) or multiply (x_c *= F raw)
static void rkContEvSet(rx_solving_options_ind *ind, rkContEv &E, int i, int cmt, int whI, double xout, double *yp) {
  rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt;
  d.raw = getDoseIndex(ind, ind->idx);
  if (whI == EVIDF_REPLACE) { d.amt = 0.0; d.type = 5; }
  else { d.type = 6; d.pre = yp[cmt]; d.amt = getAmt(ind, ind->id, cmt, d.raw, xout, yp); }
  rkContEvPush(ind, E, d, i);
}
// a modeled rate()/dur() start (R is read after the event) or stop
static void rkContEvModeled(rx_solving_options_ind *ind, rkContEv &E, int raw, int cmt, int whI, double xout, double *yp) {
  const bool mOn = whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON;
  const bool mOff = whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF;
  if (E.rateOff >= 0 && mOn) {   // modeled rate()/dur() start: R is read after the event
    const double amtRaw = getDose(ind, raw), amt = getAmt(ind, ind->id, cmt, amtRaw, xout, yp);
    rk4s_infus f; f.onStep = E.ord(xout); f.offStep = (size_t)-1; f.cmt = cmt; f.R = 0.0; f.amt = amt; f.amtRaw = amtRaw;
    f.ni = ind->_newind; f.durMult = whI == EVIDF_MODEL_DUR_ON ? amt : 1.0; f.isDur = whI == EVIDF_MODEL_DUR_ON; f.key = rk4sInfusionStartKey(ind, raw);
    E.infus.push_back(f); E.pOpen = (int)E.infus.size() - 1;
  } else if (E.rateOff >= 0 && mOff) {
    const int w = rk4sInfusionCloseIdx(E.infus, cmt, false, rk4sInfusionStartKey(ind, raw));
    if (w >= 0) E.infus[w].offStep = E.ord(xout);
  }
}
// the reason an event record is not supported (NULL: ok)
static const char *rkContEvBad(int whI, int wh0) {
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) return "continuous adjoint: a steady state with a lag time";
  if (!rkContOkWhI(whI) || !rkContOkWh0(wh0)) return "continuous adjoint: an on/off record or an unsupported dose type";
  return NULL;
}
// an infusion start / stop: a lagged one moves its rate change with alag(); a fixed one carries the dF dual
static void rkContEvNoteInfus(rx_solving_options_ind *ind, rkContEv &E, int raw, int ev, int whI, int wh0) {
  if (E.lagOff < 0 && E.dfOff < 0) return;
  E.pLagCmt = rk4sInfusionEventCmt(ev, E.nb, false);
  if (E.pLagCmt >= 0) { E.pLagWhI = whI; E.pLagWh0 = wh0; E.pKey = rk4sInfusionStartKey(ind, raw); }
}
void rkContEvPre(rx_solving_options_ind *ind, int i, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL) return;
  rkContEv &E = S->ev;
  E.pLagCmt = -1; E.pOpen = -1; E.pBol = -1; E.pKey = -1;
  if (i < 0 || (size_t)i >= E.obsDose.size()) { rkContEvDecline(E, "continuous adjoint: event table grew"); return; }
  const int raw = ind->ix[i], ev = getEvid(ind, raw), nb = E.nb;
  E.obsDose[i] = E.doses.size(); E.recT[i] = xout;
  if (ev == 3) {   // a reset restores the initial condition
    rk4s_dose d; d.step = E.ord(xout); d.cmt = 0; d.amt = 0.0; d.type = 3;
    E.add(d);
    return;
  }
  if (isObs(ev)) return;
  if (ev >= 10 && ev <= 99) { rkContEvDecline(E, "continuous adjoint: mtime()"); return; }
  int wh, cmt, wh100, whI, wh0;
  getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
  const char *bad = rkContEvBad(whI, wh0);
  if (bad != NULL) { rkContEvDecline(E, bad); return; }
  if (cmt < 0 || cmt >= nb || rkContSsDose(wh0)) return;
  E.pIr = ind->InfusionRate[cmt];
  if (whI == EVIDF_NORMAL) { rkContEvBolus(ind, E, i, raw, ev, wh0, cmt, xout, yp); return; }
  if (whI == EVIDF_REPLACE || whI == EVIDF_MULT) { rkContEvSet(ind, E, i, cmt, whI, xout, yp); return; }
  rkContEvModeled(ind, E, raw, cmt, whI, xout, yp);
  rkContEvNoteInfus(ind, E, raw, ev, whI, wh0);
}
// the rate change of a lagged / fixed infusion start or stop, now that the record ran
static void rkContEvPostLag(rx_solving_options_ind *ind, rkContEv &E, double xout, double *yp) {
  const double dR = ind->InfusionRate[E.pLagCmt] - E.pIr;
  if (dR != 0.0 && E.lagOff >= 0 && E.pLagWh0 == EVID0_REGULAR) {
    rk4s_dose d; d.step = E.ord(xout); d.cmt = E.pLagCmt; d.amt = dR; d.type = 9;
    E.add(d);
  }
  if (dR != 0.0 && E.dfOff >= 0 && (E.pLagWhI == EVIDF_INF_RATE || E.pLagWhI == EVIDF_INF_DUR))
    rk4sFixedInfusionRecord(E.infus, ind, E.pLagCmt, E.pLagWhI == EVIDF_INF_DUR, dR, E.ord(xout), xout, yp, E.pKey, false);
  E.pLagCmt = -1;
}
void rkContEvPost(rx_solving_options_ind *ind, int i, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL) return;
  (void)i;
  rkContEv &E = S->ev;
  const int nb = E.nb;
  if (E.pOpen >= 0) {   // this window's own rate: the increment (overlapping windows share InfusionRate)
    rk4s_infus &f = E.infus[E.pOpen];
    f.R = ind->InfusionRate[f.cmt] - E.pIr;
    E.pOpen = -1;
  }
  if (E.pBol >= 0) {
    rxMemResize(adjointSweep, E.pFp, (size_t)nb);
    rk4sModelF(ind, E.sub, E.eff, nb, xout, yp, E.pFp.data(), E.y, E.dy, E.fn);
    for (int c = 0; c < nb; ++c) E.lagRow[(size_t)E.pBol * nb + c] = E.pFm[c] - E.pFp[c];
    E.pBol = -1;
  }
  if (E.pLagCmt >= 0) rkContEvPostLag(ind, E, xout, yp);
}

// the steady-state pre-solve must not enter the history (its cycles run on a 0..ii clock): recording is paused across
// it, and the converged event is noted from handleSS's hand-off (_adjSS*, par_solve.cpp: what the discrete fill reads)
// together with its marker among the recorded events (type 8: ss = 1 replaces the state, 10: ss = 2 adds a regimen)
void *rkContSsPause(void) { rkContSink *s = rkContSinkRef(); rkContSinkRef() = NULL; return s; }
// the state the period starts from: the ss = 2 peak, or the state at the dose
static void rkContSsZ0(rkContSsEv &E, const double *yp, bool ss2) {
  if (ss2) rxMemAssign(adjointSweep, E.z0, _adjSS2peak.begin(), _adjSS2peak.end()); else rxMemAssign(adjointSweep, E.z0, yp, yp + E.neq0);
}
// the converged steady-state event of the hand-off (_adjSS*): its kind, period or infusion; NULL or a reason
static const char *rkContSsKind(rkContSsEv &E, rx_solving_options_ind *ind, int rec, const double *yp, bool ss2) {
  const int n = E.neq0;
  if (_adjSSinfKind == 1) {
    E.kind = 1; E.cmt = _adjSSinfCmt; E.dur = _adjSSinfDur; E.dur2 = _adjSSinfDur2; E.rate = _adjSSinfRate; E.rate2 = _adjSSinfRate2;
    rkContSsZ0(E, yp, ss2);
    E.ref = E.z0;
  } else if (_adjSSinfKind == 2) {
    E.kind = 2; E.cmt = _adjSSinfCmt; E.rate = _adjSSinfRate;
    rkContSsZ0(E, yp, ss2);
  } else if (!ss2 && _adjSSbolusIi > 0.0) {
    E.kind = 0; E.ii = _adjSSbolusIi; rxMemAssign(adjointSweep, E.z0, yp, yp + n); rxMemAssign(adjointSweep, E.ref, ind->solveLast, ind->solveLast + n);
  } else if (ss2 && _adjSS2 && _adjSS2peak.size() >= (size_t)n && ind->ix[rec] >= 0 && getIi(ind, ind->ix[rec]) > 0.0) {
    E.kind = 0; E.ii = getIi(ind, ind->ix[rec]); rxMemResize(adjointSweep, E.z0, (size_t)n);
    for (int j = 0; j < n; ++j) E.z0[j] = yp[j] - ind->solveSave[j];
    rxMemAssign(adjointSweep, E.ref, _adjSS2peak.begin(), _adjSS2peak.begin() + n);
  } else return "continuous adjoint: an unsupported steady-state dose";
  if (E.kind == 1 && !(E.dur >= 0.0 && E.dur2 >= 0.0 && E.dur + E.dur2 > 0.0)) return "continuous adjoint: an unsupported steady-state infusion";
  return NULL;
}
void rkContSsResume(void *saved, rx_solving_options_ind *ind, int *neq, int rec, double t, const double *yp) {
  rkContSink *S = (rkContSink *)saved;
  rkContSinkRef() = S;
  if (S == NULL || S->ev.bad || S->ssBad != NULL) return;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, ind->ix[rec]), &wh, &cmt, &wh100, &whI, &wh0);
  const bool ss2 = wh0 == EVID0_SS2 || wh0 == EVID0_SS20;
  if (!(ss2 || wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SSINF)) return;   // an ordinary dose (handled in the loop)
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) { S->ssBad = "continuous adjoint: a steady state with a lag time"; return; }
  if (_adjSSinfModeled != 0 || rxSsHoldMask() != NULL) { S->ssBad = "continuous adjoint: a steady state with a modeled rate/duration or ssCmt"; return; }
  rkContSsEv E;
  E.t = t; E.rec = rec; E.cmt = cmt; E.ss2 = ss2; E.neq0 = neq[0]; E.neq1 = neq[1];
  S->ssBad = rkContSsKind(E, ind, rec, yp, ss2);
  if (S->ssBad != NULL) return;
  rkContEv &V = S->ev;
  rk4s_dose d; d.step = V.ord(t); d.cmt = E.cmt; d.amt = 0.0; d.type = ss2 ? 10 : 8; d.ev = (int)S->ss.size();
  V.add(d);
  S->ss.push_back(std::move(E));
}

// ---- pair terms ----
// The Hessian-vector (pair) quadratures of the seeded solve: for the directions W_a (rows of the sensitivity
// states plus the parameter unit vectors) the backward adds P_ab' = W_a' H^(lambda) W_b, H^ the Hessian of
// lambda' f.  Two routes over the same history: through the full companion (stage), and, when the
// directions' x rows are the leading states, through the x-only pair companion with the compiled sandwich
// (rk4sSandBuild / rk4sSandRun).  Needs the costate zero on every row without a known tangent; otherwise
// the subject's pair row is NaN.  No event terms (declined with the events that need them).
struct rkContPair {
  rk4sVjp pv, px;
  bool on = false, bad = false, pxOn = false;
  int nDir = 0, nBase = 0, pm = 0, hbU = 0, pmx = 0;
  std::vector<char> X;
  std::vector<double> Hd, Wu, Hv;
  std::vector<int> obsP, prog[2];   // observation records; sandwich programs (all / without the role-1 structural zeros)
  rk4sPairCtx pc;
  // the pair map fits the companion: each direction's parameter in its Hessian block, each tangent a state (on
  // the x-only route a leading one), and no tangent row (X) itself a tangent
  bool mapOk(const rk4sAdjSt &A) {
    rxMemAssign(adjointSweep, X, nBase, 0);
    for (int a = 0; a < nDir; ++a) {
      if (A.pairPar[a] >= pv.nh) return false;
      for (int c = 0; c < nBase; ++c) {
        const int ti = A.pairTan[a * nBase + c];
        if (ti >= nBase || (ti >= 0 && c >= hbU)) return false;
        if (ti >= 0) X[c] = 1;
      }
    }
    for (int a = 0; a < nDir; ++a)   // S rows are not themselves x rows
      for (int c = 0; c < nBase; ++c) { const int ti = A.pairTan[a * nBase + c]; if (ti >= 0 && X[ti]) return false; }
    return true;
  }
  // no direction's parameter moves the states' rates through the companion's dO block
  bool parFree(const rk4sAdjSt &A, double t0, const double *a0) {
    pv.evalW(t0, a0, NULL, NULL, -1);
    for (int a = 0; a < nDir; ++a) { const int pa = A.pairPar[a]; if (pa >= 0 && pv.dbuf[pv.dO + pa] != 0.0) return false; }
    return true;
  }
  // the work buffers and the output terms at the observations
  void bindOut(rx_solving_options *op, rx_solving_options_ind *ind, int cSub) {
    pm = hbU + pv.nh;
    rxMemAssign(adjointSweep, Hd, (size_t)pm * pm, 0.0); rxMemAssign(adjointSweep, Wu, (size_t)nDir * pm, 0.0);
    rxMemAssign(adjointSweep, Hv, pm, 0.0);
    if (pv.nOut > 0)
      for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) obsP.push_back(i);
    pc.done = true;
    rk4sFixedOut(obsP, cSub, [&](const double *seed, double *po, double *jd) { outTerms(op, ind, seed, po, jd); });
    if (!obsP.empty()) pc.outPairs = [this, op, ind](const double *seed, double *po) { outTerms(op, ind, seed, po, NULL); };
  }
  bool setup(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase_, int np, int eff, double t0, const double *a0) {
    const rk4sAdjSt &A = rk4sAdj();
    nBase = nBase_; nDir = rk4sSeedActive() ? A.pairNDir : 0;
    if (nDir == 0 || A.pairNBase != nBase || A.pairNRec > nBase) return on = false;
    pv.init(ind, cSub, nBase, np, eff, false);
    hbU = (pv.hb > 0 && pv.hb < nBase) ? pv.hb : nBase;
    on = pv.on && pv.hess && pv.hb == hbU && mapOk(A) && parFree(A, t0, a0);
    if (!on) return false;
    bindOut(op, ind, cSub);
    bindX(ind, cSub, np, eff);
    return true;
  }
  // The programs depend on the layout only (pair map, hb, nh, structural zeros), not on the subject:
  // the last pair is kept and copied, so a gradient builds them once, not per subject
  void sandPrograms(const rk4sAdjSt &A, const std::vector<int> &spOff, const std::vector<int> &spC,
                    const std::vector<int> &spT, const std::vector<char> &z0, const std::vector<char> &z1) {
    static std::mutex mtx;
    static std::vector<int> keyL, progL[2];
    std::vector<int> key = {hbU, pv.nh, nBase, nDir};
    key.insert(key.end(), A.pairPar.begin(), A.pairPar.begin() + nDir);
    key.insert(key.end(), A.pairTan.begin(), A.pairTan.begin() + (size_t)nDir * nBase);
    key.insert(key.end(), z1.begin(), z1.end());
    {
      std::lock_guard<std::mutex> lk(mtx);
      if (key == keyL) { prog[0] = progL[0]; prog[1] = progL[1]; return; }
    }
    rk4sSandBuild(A, hbU, pv.nh, spOff, spC, spT, z0, prog[0]);
    rk4sSandBuild(A, hbU, pv.nh, spOff, spC, spT, z1, prog[1]);
    std::lock_guard<std::mutex> lk(mtx);
    keyL.swap(key); progL[0] = prog[0]; progL[1] = prog[1];
  }
  // the x-only route: the pair companion over the leading hb states and its sandwich programs
  void bindX(rx_solving_options_ind *ind, int cSub, int np, int eff) {
    const rk4sAdjSt &A = rk4sAdj();
    if (!(hbU < nBase && hbU == pv.hb && px.bindPx(ind, cSub, hbU, np, pv.nh, eff))) return;
    std::vector<int> spOff(nDir + 1, 0), spC, spT;
    for (int d = 0; d < nDir; ++d) {
      spOff[d] = (int)spC.size();
      for (int c = 0; c < hbU; ++c) { const int ti = A.pairTan[d * nBase + c]; if (ti >= 0 && ti < nBase) { spC.push_back(c); spT.push_back(ti); } }
    }
    spOff[nDir] = (int)spC.size();
    const int nzH = rk4sHessN(hbU, pv.nh), zs = nzH + nDir * pm;
    std::vector<char> z0(nzH, 0), z1 = z0;
    if (A.kern[1].kcall != NULL && A.kern[1].n == px.n)
      for (int h : A.kern[1].hz) if (h >= 0 && h < nzH) z1[h] = 1;
    sandPrograms(A, spOff, spC, spT, z0, z1);
    rxMemResize(adjointSweep, px.dbuf, (size_t)px.hO + zs + 1, 0.0);   // room for the program's rows
    pxOn = true;
  }
  void expand(const double *H) {
    for (int r = 0; r < pm; ++r)
      for (int c = r; c < pm; ++c) Hd[(size_t)r * pm + c] = Hd[(size_t)c * pm + r] = H[rk4sPairK(r, c, pm)];
  }
  // the costate must be zero where the tangents are not known (x-only: past the leading hbU states)
  bool rowOk(int c) const { return hbU < nBase ? c < hbU : X[c] != 0; }   // a costate row the pair companion takes
  bool xOnly(const double *r) {
    for (int c = 0; c < nBase; ++c) if (!rowOk(c) && r[c] != 0.0) bad = true;
    return !bad;
  }
  // dense direction vectors over (z, hvp): out_a[c] = st[tan_a[c]] (+ e_pa)
  void dirs(const double *st, double *out) {
    const rk4sAdjSt &A = rk4sAdj();
    std::fill(out, out + (size_t)nDir * pm, 0.0);
    for (int a = 0; a < nDir; ++a) {
      double *w = &out[(size_t)a * pm];
      for (int c = 0; c < hbU; ++c) { const int ti = A.pairTan[a * nBase + c]; if (ti >= 0) w[c] = st[ti]; }
      const int pa = A.pairPar[a];
      if (pa >= 0 && pa < pv.nh) w[hbU + pa] = 1.0;
    }
  }
  // P += r' f''(u)[W_a, W_b] over the full companion
  void stage(double t, const double *u, const double *r, double *P) {
    if (!xOnly(r)) return;
    dirs(u, Wu.data());
    pv.evalW(t, u, r, NULL, -1);
    expand(&pv.dbuf[pv.hO]);
    for (int b = 0; b < nDir; ++b) {
      const double *wb = &Wu[(size_t)b * pm];
      for (int r0 = 0; r0 < pm; ++r0) { double v = 0; const double *hr = &Hd[(size_t)r0 * pm]; for (int c = 0; c < pm; ++c) v += hr[c] * wb[c]; Hv[r0] = v; }
      for (int a = 0; a <= b; ++a) { double v = 0; const double *wa = &Wu[(size_t)a * pm]; for (int c = 0; c < pm; ++c) v += wa[c] * Hv[c]; P[rk4sPairK(a, b, nDir)] += v; }
    }
  }
  // output terms at the observations (rk4sOutTerms; slice directions)
  void outTerms(rx_solving_options *op, rx_solving_options_ind *ind, const double *seed, double *po, double *jd) {
    rk4sOutTerms(pv, rk4sAdj(), op, ind, obsP, nBase, seed, po, jd);
  }
  // row += W' H^ W from the x-only companion's last call (its kernel role picks the program)
  void sandwich(rk4sVjp &v, const double *Y, double *row) {
    rk4sSandRun(prog[v.kw == 1 ? 1 : 0].data(), Y, v.dbuf.data() + v.hO, row);
  }
};

// ---- backward ----
struct rkContBwd {
  const rkContHist *H = NULL;
  size_t i0 = 0, i1 = 0, step = 0; double hg = 0.0;   // steps of the current interval, the step being marched, the step size carried
  // base states, parameters, backward state (lambda, mu, pairs); nA costate rows, nP pair quadratures; mode 0 the lean
  // VJP companion, 2 the pair set through the full companion, 3 through the x-only pair companion and the sandwich
  // nC cost-sets share one march (mode 0): z = (lambda_1 .. lambda_nC, mu_1 .. mu_nC), nA and np count all of them
  int nB = 0, np = 0, nz = 0, nA = 0, nP = 0, mode = 0, nC = 1;
  int e0 = 0, e1 = 0;                                 // rows of z that drive the step size
  rk4sVjp *vjp = NULL;
  rkContPair *pr = NULL;
  const rk4sInfusMaps *infM = NULL;                   // the infusion windows' forcing (modeled rate / dur / F)
  size_t kCur = 0;                                    // the knot interval being marched (infM's step)
  bool bad = false;
  bool dec = false; double sc = 1.0, tf = 1.0;        // decoupled march: error on the costate rows only, atol scaled by sc; tolerance factor tf
  double hgI = 0.0;                                   // implicit march: step size carried
  double lastT = NAN;                                 // time of the history evaluation in Y
  std::vector<double> Y, K, ys, zn, rt, at;           // primal, march stages, tolerances
  std::vector<double> W, Jc, ros;                     // implicit march: stage matrix, costate-column Jacobian, work vectors
  std::vector<int> piv;
};
typedef void (*rkContStepFn)(rkContBwd &, double ta, double tb, double *z);

// s = -t:  d lambda/ds = J^T lambda,  d mu/ds = F_p^T lambda,  d P/ds = W' H(lambda) W; linear in z, the primal from the history
static void rkContRhs(rkContBwd &B, double t, const double *z, double *f) {
  if (t != B.lastT) {
    const rkContHist &H = *B.H;
    size_t a = B.step;
    while (a > B.i0 && t < H.lo[a]) --a;
    while (a + 1 < B.i1 && t > H.hi[a]) ++a;
    B.step = a;
    H.eval(a, t, B.Y.data(), B.nB);
    B.lastT = t;
  }
  const int nA = B.nA, np = B.np;
  switch (B.mode) {
  case 0:
    std::fill(f + nA, f + nA + np, 0.0);
    B.vjp->evalCols(t, B.Y.data(), z, B.nC, f, f + nA);   // one history evaluation serves every set
    break;
  case 2: {
    std::fill(f + nA + np, f + B.nz, 0.0);
    B.pr->stage(t, B.Y.data(), z, f + nA + np);
    if (B.pr->bad) { B.bad = true; std::fill(f, f + B.nz, 0.0); return; }
    const double *d = B.pr->pv.dbuf.data();
    for (int j = 0; j < nA; ++j) f[j] = d[nA + j];
    for (int p = 0; p < np; ++p) f[nA + p] = d[2 * nA + p];
    break;
  }
  default: {   // 3
    rk4sVjp &v = B.pr->px;
    std::fill(f + nA, f + nA + np, 0.0);
    v.eval(t, B.Y.data(), z, NULL, f + nA);
    const double *d = v.dbuf.data();
    for (int j = 0; j < nA; ++j) f[j] = d[nA + j];
    double *row = f + nA + np;
    std::fill(row, row + B.nP, 0.0);
    B.pr->sandwich(v, B.Y.data(), row);
  }
  }
  if (B.infM != NULL) B.infM->forcing(B.kCur, z, nA, f + nA);   // modeled rate / dur / F in an infusion window
}

// the Dormand-Prince coefficients are dop853's own (one copy)
#include "dop853Tab.h"

// One step of size h from time t (s = -t) into zn; returns the scaled error (dop853's embedded estimate) of the
// rows e0..e1 (the quadratures: the gradient is what must meet the tolerance, and the costate where the primal
// is negligible is far more demanding than anything it feeds into the gradient).
// Only the costate block (the first nA entries) feeds the stages; the quadratures (mu, pairs) just accumulate the
// stage values, so their stage vectors are never formed.
// the 12 dop853 stages of a backward step of size h from t into B.K
static void rkContStages(rkContBwd &B, double t, double h, const double *z) {
  const int nB = B.nA, nz = B.nz;
  double *K = B.K.data(), *ys = B.ys.data();
  rkContRhs(B, t, z, K);
  for (int s = 1; s < 12; ++s) {
    for (int e = 0; e < nB; ++e) ys[e] = z[e];
    for (int i = 0; i < s; ++i) {
      const double a = h * DOP853_A[s][i];
      if (a != 0.0) { const double *k = K + (size_t)i * nz; for (int e = 0; e < nB; ++e) ys[e] += a * k[e]; }
    }
    rkContRhs(B, t - DOP853_C[s] * h, ys, K + (size_t)s * nz);
  }
}
// row e in the error test: the decoupled march tests the costate rows (atol scaled by its size) and the
// quadrature rows quadErr selects; its error scale from the old and new values a, b
static inline bool rkContErrRow(const rkContBwd &B, int e) {
  const bool in = e >= B.e0 && e < B.e1;
  return B.dec ? (e < B.nA || in) : in;
}
static inline double rkContErrSc(const rkContBwd &B, int e, double a, double b) {
  const bool cost = e < B.nA;
  return (B.dec && !cost ? 1.0 : B.tf) * (B.at[e] * (B.dec && cost ? B.sc : 1.0) + B.rt[e] * std::max(std::fabs(a), std::fabs(b)));
}
// the number of rows in the error test
static inline int rkContErrN(const rkContBwd &B) {
  return B.dec ? B.nA + (B.e1 > B.nA ? B.e1 - B.nA : 0) : B.e1 - B.e0;
}
static double rkContStep(rkContBwd &B, double t, double h, const double *z) {
  const int nz = B.nz;
  rkContStages(B, t, h, z);
  const double *K = B.K.data();
  static const int J[8] = {0, 5, 6, 7, 8, 9, 10, 11};
  const double *kp[8];
  double b8[8], e8[8];
  for (int j = 0; j < 8; ++j) { kp[j] = K + (size_t)J[j] * nz; b8[j] = DOP853_B[J[j]]; e8[j] = DOP853_E[J[j]]; }
  const double *k1 = kp[0], *k9 = kp[4], *k12 = kp[7];
  double *zn = B.zn.data();
  double e5 = 0.0, e3 = 0.0;
  for (int e = 0; e < nz; ++e) {
    double inc = 0.0, est = 0.0;
    for (int j = 0; j < 8; ++j) { inc += b8[j] * kp[j][e]; est += e8[j] * kp[j][e]; }
    zn[e] = z[e] + h * inc;
    if (!rkContErrRow(B, e)) continue;
    const double sk = rkContErrSc(B, e, z[e], zn[e]);
    const double r5 = est / sk, r3 = (inc - DOP853_BHH[0] * k1[e] - DOP853_BHH[1] * k9[e] - DOP853_BHH[2] * k12[e]) / sk;
    e5 += r5 * r5; e3 += r3 * r3;
  }
  double den = e5 + 0.01 * e3; if (den <= 0.0) den = 1.0;
  return std::fabs(h) * e5 / std::sqrt(den * rkContErrN(B));
}

// z (lambda, mu) from time tb down to ta: dop853 steps that never cross a forward step boundary (the
// history is only C0 there), one step per forward step unless the embedded error asks for smaller ones.
// The step size guess is carried (B.hg); the history gives the primal at every stage.
static void rkContMarch(rkContBwd &B, double ta, double tb, double *z) {
  const rkContHist &H = *B.H;
  const int nz = B.nz;
  if ((int)B.K.size() < 12 * nz) { rxMemResize(adjointSweep, B.K, 12 * (size_t)nz); rxMemResize(adjointSweep, B.ys, (size_t)nz); rxMemResize(adjointSweep, B.zn, (size_t)nz); }
  double t = tb;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double te = j == B.i0 ? ta : std::max(H.lo[j], ta);
    B.step = j;
    // equal substeps of at most the guess (or one step): no tiny remainder step
    auto equal = [&](double hg) { const double rem = t - te; return rem / std::max(1.0, std::ceil(rem / hg - 1e-9)); };
    double h = equal(B.hg > 0.0 ? B.hg : 1e300);
    int nAcc = 0;
    for (int guard = 0; t > te && guard < 100000; ++guard) {
      const double err = rkContStep(B, t, h, z);
      const double fac = std::max(0.2, std::min(5.0, 0.9 * std::pow(std::max(err, 1e-10), -0.125)));
      if (err <= 1.0) {
        std::copy(B.zn.begin(), B.zn.begin() + nz, z);
        t = t - h < te + 1e-12 * std::fabs(te) + 1e-300 ? te : t - h;
        ++nAcc;
        B.hg = t == te && nAcc == 1 ? 1e300 : h * fac;
        if (t > te) h = equal(h * fac);
      } else {
        if (!std::isfinite(err)) { B.bad = true; return; }
        h = equal(h * std::min(1.0, fac));
      }
    }
    if (t > te) { B.bad = true; return; }   // the step guard ran out
  }
}

// ---- LSODA histories: the backward mirrors the forward's recorded method ----
// Decoupled march over an Adams run: adaptive dop853 over the whole run, free of the forward's step boundaries
// (the history is evaluated by the cursor in rkContRhs); the error is that of the costate rows only, with the
// atol scaled by the costate's size and the tolerance factor decTol (the forward's own error is far above what
// dop853 resolves at its tolerance).  The step size guess is carried (B.hg).
static double rkContMaxAbs(const double *z, int n) {
  double m = 0.0;
  for (int j = 0; j < n; ++j) m = std::max(m, std::fabs(z[j]));
  return m;
}
static void rkContMarchDec(rkContBwd &B, double ta, double tb, double *z) {
  const int nz = B.nz;
  if ((int)B.K.size() < 12 * nz) { rxMemResize(adjointSweep, B.K, 12 * (size_t)nz); rxMemResize(adjointSweep, B.ys, (size_t)nz); rxMemResize(adjointSweep, B.zn, (size_t)nz); }
  const double m = rkContMaxAbs(z, B.nA);
  B.dec = true; B.tf = _rkContDecTol; B.sc = m > 0.0 ? m : 1.0; B.step = B.i1 - 1;
  double t = tb, h = B.hg > 0.0 && B.hg < 1e299 ? std::min(B.hg, tb - ta) : (tb - ta) / 2.0;
  for (int guard = 0; t > ta && guard < 100000; ++guard) {
    bool last = false;
    if (t - 1.01 * h < ta) { h = t - ta; last = true; }
    const double err = rkContStep(B, t, h, z);
    const double fac = std::max(0.2, std::min(5.0, 0.9 * std::pow(std::max(err, 1e-10), -0.125)));
    if (err <= 1.0) {
      std::copy(B.zn.begin(), B.zn.begin() + nz, z);
      t = last ? ta : t - h;
      B.hg = last ? std::max(B.hg < 1e299 ? B.hg : 0.0, h) : h * fac;
      if (!last) h *= fac;
    } else {
      if (!std::isfinite(err)) { B.bad = true; break; }
      h *= std::min(1.0, fac);
    }
    if (guard == 99999) B.bad = true;
  }
  B.dec = false; B.tf = 1.0;
}

// ROS3P's pieces.  J: the nz x nA costate columns of the linear right-hand side at s, by unit-vector calls (the
// pair companion takes costates on rows with a tangent only; the others stay zero); f0 = J z.  false: the
// right-hand side failed
static bool rkRos3Jac(rkContBwd &B, double s, const double *z, double *J, double *ze, double *f0, int nz, int nA) {
  std::fill(ze, ze + nz, 0.0);
  for (int j = 0; j < nA; ++j) {
    double *Jj = J + (size_t)j * nz;
    if (B.mode >= 2 && !B.pr->rowOk(j)) { std::fill(Jj, Jj + nz, 0.0); continue; }
    ze[j] = 1.0; rkContRhs(B, -s, ze, Jj); ze[j] = 0.0;
    if (B.bad) return false;
  }
  for (int i = 0; i < nz; ++i) {
    double a = 0.0;
    for (int j = 0; j < nA; ++j) a += J[(size_t)j * nz + i] * z[j];
    f0[i] = a;
  }
  return true;
}
// W = I - g h J_lam (nA x nA)
static void rkRos3W(double *W, const double *J, double gh, int nz, int nA) {
  for (int i = 0; i < nA; ++i)
    for (int j = 0; j < nA; ++j) W[(size_t)i * nA + j] = (i == j) - gh * J[(size_t)j * nz + i];
}
// r += c J kv
static void rkRos3Jmul(double *r, const double *J, const double *kv, double c, int nz, int nA) {
  for (int j = 0; j < nA; ++j) {
    const double a = c * kv[j];
    if (a == 0.0) continue;
    for (int i = 0; i < nz; ++i) r[i] += a * J[(size_t)j * nz + i];
  }
}
// k = (I - g h J)^-1 r: the costate rows by the LU, the quadrature rows by substitution
static void rkRos3Solve(rkContBwd &B, const double *W, const double *J, const double *r, double *k, double gh, int nz, int nA) {
  std::copy(r, r + nz, k);
  luSolve(W, nA, B.piv.data(), k);
  for (int i = nA; i < nz; ++i) {
    double a = 0.0;
    for (int j = 0; j < nA; ++j) a += J[(size_t)j * nz + i] * k[j];
    k[i] = r[i] + gh * a;
  }
}
// the order-3 solution into zt and the RMS error of the embedded order-2 one; all rows are error tested: ROS3P is
// not stiffly accurate, so a quadrature row can drift
static double rkRos3Err(const rkContBwd &B, const double *z, const double *k1, const double *k2, const double *k3, double *zt, int nz) {
  double err = 0.0;
  for (int i = 0; i < nz; ++i) {
    const double zn = z[i] + (2.0 * k1[i] + k3[i]) / 3.0;
    zt[i] = zn;
    const double sk = B.at[i] + B.rt[i] * std::max(std::fabs(z[i]), std::fabs(zn));
    const double e = (k1[i] - k2[i]) / (3.0 * sk);
    err += e * e;
  }
  return std::sqrt(err / nz);
}
// the length of the forward step that s = -t falls in: the embedded estimate (k1 - k2) / 3 vanishes for an
// autonomous linear costate (k2 = k1), so a step is also capped at it (the backward never steps past what the
// forward resolved)
static double rkRos3Cap(const rkContBwd &B, double s) {
  const rkContHist &H = *B.H;
  const double t = -s;
  size_t lo = B.i0, hi = B.i1;
  while (lo < hi) { const size_t m = (lo + hi) / 2; if (H.lo[m] < t) lo = m + 1; else hi = m; }
  const size_t j = lo > B.i0 ? lo - 1 : B.i0;
  return H.hi[j] - H.lo[j];
}
// the three stages of one step of size h at s: 0, 1 when I - g h J_lam is singular, -1 when the right-hand side failed
static int rkRos3Stages(rkContBwd &B, double s, double h, const double *z, double *k1, double *k2, double *k3) {
  const int nz = B.nz, nA = B.nA;
  const double g = 0.7886751345948129, g2 = g - 1.0, g3 = -1.0773502691896258, G21 = -1.0, G31 = -g, G32 = g3;
  double *f0 = &B.ros[0], *f1 = f0 + nz, *ft = f1 + nz, *r = k3 + nz, *zt = r + nz, *ze = zt + nz;
  double *J = B.Jc.data(), *W = B.W.data();
  if (!rkRos3Jac(B, s, z, J, ze, f0, nz, nA)) return -1;   // f linear: f0 = J z_lam
  const double d = 1e-3 * h;                                // f_s by a forward difference in s
  rkContRhs(B, -(s + d), z, ft);
  for (int i = 0; i < nz; ++i) ft[i] = (ft[i] - f0[i]) / d;
  rkRos3W(W, J, g * h, nz, nA);
  if (!luFactor(W, nA, B.piv.data())) return 1;
  for (int i = 0; i < nz; ++i) r[i] = h * f0[i] + g * h * h * ft[i];
  rkRos3Solve(B, W, J, r, k1, g * h, nz, nA);
  for (int i = 0; i < nz; ++i) zt[i] = z[i] + k1[i];
  rkContRhs(B, -(s + h), zt, f1);
  for (int i = 0; i < nz; ++i) r[i] = h * f1[i] + g2 * h * h * ft[i];
  rkRos3Jmul(r, J, k1, h * G21, nz, nA);
  rkRos3Solve(B, W, J, r, k2, g * h, nz, nA);
  for (int i = 0; i < nz; ++i) r[i] = h * f1[i] + g3 * h * h * ft[i];
  rkRos3Jmul(r, J, k1, h * G31, nz, nA); rkRos3Jmul(r, J, k2, h * G32, nz, nA);
  rkRos3Solve(B, W, J, r, k3, g * h, nz, nA);
  return 0;
}

// ROS3P (Lang and Verwer 2001: 3 stages, L-stable, order 3(2), exact Jacobian) for the linear costate system
// z' = f(s, z), s = -t.  J is the nz x nA block of the costate columns (nA unit-vector calls of the right-hand
// side); one LU of I - gamma h J_lam per step serves the three stages (linear: no Newton) and the quadrature
// rows are solved by substitution.  Integrates z over [sa, sb]; false when the step count or the step
// control runs out.
static bool rkContRos3(rkContBwd &B, double sa, double sb, double *z) {
  const int nz = B.nz, nA = B.nA;
  rxMemResize(adjointSweep, B.ros, 9 * (size_t)nz); rxMemResize(adjointSweep, B.Jc, (size_t)nz * nA);
  rxMemResize(adjointSweep, B.W, (size_t)nA * nA); rxMemResize(adjointSweep, B.piv, (size_t)nA);
  double *k1 = &B.ros[3 * (size_t)nz], *k2 = k1 + nz, *k3 = k2 + nz, *zt = k3 + 2 * nz;
  double s = sa, h = B.hgI > 0.0 ? B.hgI : sb - sa;
  if (h > sb - sa) h = sb - sa;
  const double eps = 16.0 * DBL_EPSILON * (1.0 + std::fabs(sb));
  int nrej = 0;
  const long mx = 100000;
  for (long it = 0; s < sb - eps; ++it) {
    if (it >= mx || nrej > 60) return false;
    { const double c = rkRos3Cap(B, s); if (c > 0.0 && h > c) h = c; }
    const double hq = h;
    if (s + 1.05 * h >= sb) h = sb - s;
    const int st = rkRos3Stages(B, s, h, z, k1, k2, k3);
    if (st < 0) return false;
    if (st > 0) { h *= 0.25; ++nrej; continue; }
    const double err = rkRos3Err(B, z, k1, k2, k3, zt, nz);
    if (!std::isfinite(err)) { h *= 0.1; ++nrej; continue; }
    const double fac = std::min(5.0, std::max(0.2, 0.9 * std::pow(std::max(err, 1e-10), -1.0 / 3.0)));
    if (err <= 1.0) { s += h; std::copy(zt, zt + nz, z); nrej = 0; h = std::max(hq, h * fac); }
    else { h *= std::min(1.0, fac); ++nrej; }
  }
  B.hgI = h;
  return true;
}
static void rkContMarchImp(rkContBwd &B, double ta, double tb, double *z) {
  B.step = B.i1 - 1;
  if (!rkContRos3(B, -tb, -ta, z)) B.bad = true;
}

// the mirror: split the interval's steps into runs of equal forward method (Adams: decoupled explicit, BDF:
// ROS3P) and march each run, from the end down, over the span of its steps
static void rkContMarchMirror(rkContBwd &B, double ta, double tb, double *z) {
  const rkContHist &H = *B.H;
  const size_t j0 = B.i0, j1 = B.i1;
  for (size_t jb = j1; jb > j0 && !B.bad; ) {
    const bool bd = H.bdf[jb - 1] != 0;
    size_t ja = jb - 1;
    while (ja > j0 && (H.bdf[ja - 1] != 0) == bd) --ja;
    B.i0 = ja; B.i1 = jb; B.lastT = NAN;
    (bd ? rkContMarchImp : rkContMarchDec)(B, ja == j0 ? ta : H.lo[ja], jb == j1 ? tb : H.lo[jb], z);
    jb = ja;
  }
  B.i0 = j0; B.i1 = j1;
}

// the static backward-method table: the stepper of a history.  A property of the configuration, never of the
// problem being solved: the forward's own mesh for dop853 and the other explicit histories, the mirror for LSODA and for the stiff families (ros4, implicit RK).
static rkContStepFn rkContBwdFor(const rkContHist &H) {
  return H.nStep() > 0 && (H.nq[0] >= 0 || H.bdf[0] != 0) ? rkContMarchMirror : rkContMarch;
}

static void rkContDeclined(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, const char *why) {
  rk4sRefuse(op, ind, nBase, np, op->adjSensOff, why);
}

// the static reasons to decline a subject (NULL: none)
static const char *rkContStaticWhy(const rx_solve *rx, const rx_solving_options *op, const rx_solving_options_ind *ind,
                                   const rkContSink &S) {
  if (S.coarse) return "continuous adjoint: the solver records no step history (or, for ros6, iiic6 and radauiia5, one too coarse for a stiff rate)";
  if (op->hasDelay) return "continuous adjoint: delay()";
  if (S.ev.bad) return S.ev.why;
  if (S.ssBad != NULL) return S.ssBad;
  if (ind->extraDoseN != NULL && ind->extraDoseN[0] > 0) {   // a steady-state infusion's rate switches are extra doses: identity jumps
    bool onlyInf = !S.ss.empty();
    for (int k = 0; onlyInf && k < ind->extraDoseN[0]; ++k) {
      int wh, cmt, wh100, whI, wh0;
      getWh(ind->extraDoseEvid[k], &wh, &cmt, &wh100, &whI, &wh0);
      onlyInf = whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR;
    }
    if (!onlyInf) return "continuous adjoint: extra (lagged / repeated) doses";
  }
  if (rx->nMtime > 0) return "continuous adjoint: mtime()";
  if (op->numLin + op->numLinSens + op->numLinCarry > 0) return "continuous adjoint: linCmt()";
  return NULL;
}

// a nonzero block of length len at offset off at dose record i, evaluated as the forward saw it there
// (calc_lhs refreshes the covariates of record ind->idx)
static bool rkContBlockAt(rx_solving_options_ind *ind, int cSub, int i, int off, size_t len, std::vector<double> &a) {
  ind->idx = i;
  calc_lhs(cSub, getTime(ind->ix[i], ind), a.data(), ind->lhs);
  for (size_t q = 0; q < len; ++q)
    if (ind->lhs[off + q] != 0.0) return true;
  return false;
}

// a modeled F, lag, rate, duration or dose-time delay: a nonzero block at any dose record (a steady state takes none)
static bool rkContModeled(const rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np, int eff) {
  std::vector<double> a(eff, 0.0);
  const int offs[4] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDtauOff};
  const int idx0 = ind->idx;
  bool modeled = false;
  for (int b = 0; b < 4 && !modeled; ++b) {
    if (offs[b] < 0) continue;
    const size_t len = (size_t)nBase * np * (b == 3 ? nBase : 1);
    for (int i = 0; i < ind->n_all_times && !modeled; ++i)
      modeled = isDose(getEvid(ind, ind->ix[i])) && rkContBlockAt(ind, cSub, i, offs[b], len, a);
  }
  ind->idx = idx0;
  return modeled;
}

// the subject's records on the backward's knots (the distinct record times)
struct rkContRecs {
  std::vector<double> tRec, knots;
  std::vector<size_t> boundary;      // knot of each record
  std::vector<char> resetAt;         // per knot
  std::vector<int> resetRec;         // reset records
  int nKnot = 0;
  size_t nStep() const { return nKnot > 0 ? (size_t)(nKnot - 1) : 0; }
  int knotOf(double t) const {
    const int k = (int)(std::lower_bound(knots.begin(), knots.end(), t - 16.0 * DBL_EPSILON * (1.0 + fabs(t))) - knots.begin());
    return k < nKnot ? k : nKnot - 1;
  }
};

// record times (the ones the forward used: a lagged dose's) and resets; the reason to decline a record the forward
// did not reach (NULL: none)
static const char *rkContScan(rx_solving_options_ind *ind, const rkContEv &E, rkContRecs &R, std::vector<char> &isReset) {
  const int nT = ind->n_all_times;
  rxMemAssign(adjointSweep, R.tRec, E.recT.begin(), E.recT.end());
  rxMemAssign(adjointSweep, isReset, (size_t)nT, 0);
  for (int i = 0; i < nT; ++i) {
    if (std::isnan(R.tRec[i])) return "continuous adjoint: a record the forward did not reach";
    if (getEvid(ind, ind->ix[i]) == 3) isReset[i] = 1;
  }
  return NULL;
}

// the knots, each record's knot, and the knots of resets
static void rkContKnots(rkContRecs &R, const std::vector<char> &isReset) {
  std::vector<double> k(R.tRec);
  std::sort(k.begin(), k.end());
  for (double t : k)
    if (R.knots.empty() || t - R.knots.back() > 16.0 * DBL_EPSILON * (1.0 + fabs(t))) R.knots.push_back(t);
  R.nKnot = (int)R.knots.size();
  const int nT = (int)R.tRec.size();
  rxMemAssign(adjointSweep, R.boundary, (size_t)nT, 0);
  rxMemAssign(adjointSweep, R.resetAt, R.nKnot > 0 ? (size_t)R.nKnot : 1, 0);
  for (int i = 0; i < nT; ++i) {
    R.boundary[i] = (size_t)R.knotOf(R.tRec[i]);
    if (isReset[i]) { R.resetAt[R.boundary[i]] = 1; R.resetRec.push_back(i); }
  }
}

// history range [sBeg, sEnd) of every knot interval; gap: no recorded steps (the forward did not integrate
// there, as up to a reset record: fine while the costate is zero there, a failure otherwise)
static void rkContRanges(const rkContHist &H, const rkContRecs &R, std::vector<size_t> &sBeg, std::vector<size_t> &sEnd,
                         std::vector<char> &gap) {
  const size_t nStep = R.nStep();
  rxMemAssign(adjointSweep, sBeg, nStep, 0); rxMemAssign(adjointSweep, sEnd, nStep, 0); rxMemAssign(adjointSweep, gap, nStep, 0);
  for (size_t k = 0; k < nStep; ++k) {
    const double ta = R.knots[k], tb = R.knots[k + 1];
    const double tolA = 16.0 * DBL_EPSILON * (1.0 + fabs(ta)), tolB = 16.0 * DBL_EPSILON * (1.0 + fabs(tb));
    const size_t a = (size_t)(std::lower_bound(H.hi.begin(), H.hi.end(), ta + tolA, [](double hi, double v) { return hi <= v; }) - H.hi.begin());
    const size_t b = (size_t)(std::lower_bound(H.lo.begin(), H.lo.end(), tb - tolB) - H.lo.begin());
    if (b <= a) { gap[k] = 1; continue; }
    sBeg[k] = a; sEnd[k] = b;
  }
}

// the initial condition's derivative with the covariates of the record it is set at: the first record, and
// each reset record (cmt(0) reads the reset record's covariates, #1587)
struct rkContDx0 {
  rxAdjVec ini;
  std::vector<rxAdjVec> reset;   // per reset record
  std::vector<int> resetIx;      // per knot: its reset, -1 none
  const double *iniP() const { return ini.empty() ? NULL : ini.data(); }
  const double *at(size_t knot) const { const rxAdjVec &d = reset[resetIx[knot]]; return d.empty() ? NULL : d.data(); }
  void build(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff, int nBase, int np, const rkContRecs &R) {
    const int idx0 = ind->idx;
    ind->idx = 0;
    rk4sIniDx0(op, ind, cSub, R.nKnot > 0 ? R.knots[0] : 0.0, eff, nBase, np, ini);
    rxMemResize(adjointSweep, reset, R.resetRec.size());
    rxMemAssign(adjointSweep, resetIx, R.nKnot > 0 ? (size_t)R.nKnot : 1, -1);
    for (size_t r = 0; r < R.resetRec.size(); ++r) {
      const int i = R.resetRec[r];
      ind->idx = i;
      rk4sIniDx0(op, ind, cSub, R.tRec[i], eff, nBase, np, reset[r]);
      resetIx[R.boundary[i]] = (int)r;
    }
    ind->idx = idx0;
  }
};

// the backward's tolerances for the active rows: each costate row from its state's, mu and the pair rows from
// state 0's, times tolFac; the rows that drive the step size (ROS3P tests every row)
static void rkContBwdTol(rkContBwd &B, const rx_solving_options *op, const rx_solving_options_ind *ind) {
  if ((int)B.rt.size() < B.nz) { rxMemResize(adjointSweep, B.rt, (size_t)B.nz); rxMemResize(adjointSweep, B.at, (size_t)B.nz); }
  const double fac = _rkContTolFac;
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  const int nr = B.nA / B.nC;
  for (int i = 0; i < B.nz; ++i) {
    const int si = i < B.nA ? i % nr : 0;
    B.rt[i] = fac * (rt2 != NULL ? rt2[si] : op->RTOL); B.at[i] = fac * (at2 != NULL ? at2[si] : op->ATOL);
  }
  B.e0 = _rkContQuadErr ? B.nA : 0; B.e1 = _rkContQuadErr ? B.nz : B.nA;
}

// the pair quadratures of the subject (a K-set pair set or the fixed pair route), when it qualifies
static void rkContPairSetup(rkContPair &pr, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase,
                            int np, int eff, const rkContRecs &R, const rkContHist &H) {
  if (rk4sAdj().pairNDir <= 0 || R.nKnot <= 0 || H.nStep() == 0) return;
  std::vector<double> y0(nBase, 0.0);
  H.eval(0, R.knots[0], y0.data(), nBase);
  pr.setup(op, ind, cSub, nBase, np, eff, R.knots[0], y0.data());
}

// ---- steady state ----
// The state z of a ss dose is the fixed point of its period map z = G(z, p) (bolus: G = Phi_ii + dose; infusion:
// Phi_off o Phi_on; continuous infusion: f(z) + R e = 0).  With lambda the costate at z (after the dose),
// nu = (I - M^T)^-1 lambda, M = dPhi/dz on the period (continuous infusion: nu = -J^-T lambda), and the gradient gains the
// period's backward quadrature from nu (mu += F_p^T nu over the period).  M^T e_j is one backward period march of the same
// engine; the period's history is a forward re-solve from z (dop853 at the subject's tolerances), so the gradient carries the
// ss solver's tolerance.  ss = 1 resets the state before the dose (lambda := 0), ss = 2 adds z.  (I - M^T) is factored once
// per event by the solver's own LU (luFactor).
struct rkContSsData {
  rkContHist H;                          // the period (kinds 0 / 1) or a constant state (kind 2)
  bool luOk = false;
  std::vector<double> A;                 // (I - M^T) or J^T, factored
  std::vector<int> piv;
};

// a constant state (kind 2): one flat step
static void rkContSsFlat(const rkContSsEv &E, int nb, rkContHist &Hp) {
  Hp.add(E.t, E.t + 1.0, E.t, 1.0, -3, 6 * (size_t)nb);
  double *c = &Hp.c[0];
  for (int i = 0; i < nb; ++i) { c[i] = E.z0[i]; c[nb + i] = 0.0; c[2 * nb + i] = 0.0; c[3 * nb + i] = E.z0[i]; c[4 * nb + i] = 0.0; c[5 * nb + i] = 0.0; }
  Hp.seal();
}
// the period's phases (one for a bolus period, on / off for an infusion) through dop853, recording into rkContSinkRef()
static const char *rkContSsPhases(const rkContSsEv &E, t_dydt fn, rx_solving_options *op, rx_solving_options_ind *ind, int nb,
                                  const double *rt2, const double *at2, int *neqv, std::vector<double> &y, std::vector<int> &ic, int nIr) {
  const char *err = NULL;
  double t = E.t;
  const int nPh = E.kind == 0 ? 1 : 2;
  for (int ph = 0; ph < nPh && err == NULL; ++ph) {
    const double d = E.kind == 0 ? E.ii : (ph == 0 ? E.dur : E.dur2);
    if (!(d > 0.0)) continue;
    if (E.kind == 1 && E.cmt >= 0 && E.cmt < nIr) ind->InfusionRate[E.cmt] = ph == 0 ? E.rate : E.rate2;
    double hNext = 0.0;
    const int idid = dop853Next(neqv, fn, t, y.data(), t + d, (double *)rt2, (double *)at2, 1, rkContDopOut, 2, NULL, DBL_EPSILON, 0, 0, 0, 0,
                                ind->HMAX, 0.0, op->mxstep > 0 ? op->mxstep : 100000, 1, -1, nb, ic.empty() ? NULL : ic.data(), (int)ic.size(), NULL, ind->id, NULL, &hNext);
    if (idid <= 0) err = "the steady-state period did not integrate";
    t += d;
  }
  return err;
}
// the forward's period re-solved into Sk (infusion rates zeroed and the dose clock set meanwhile); y ends at the period's end
static const char *rkContSsSolve(const rkContSsEv &E, t_dydt fn, rx_solving_options *op, rx_solving_options_ind *ind, int nb,
                                 const double *rt2, const double *at2, rkContSink &Sk, std::vector<double> &y) {
  const int n = E.neq0;
  int neqv[2] = {n, E.neq1};
  std::copy(E.z0.begin(), E.z0.begin() + n, y.begin());
  std::vector<int> ic;
  if (nb < n) { rxMemResize(adjointSweep, ic, (size_t)nb); for (int q = 0; q < nb; ++q) ic[q] = q; }
  const int nIr = op->neq + op->extraCmt;
  std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nIr);
  const int doSsSave = ind->doSS;
  rkContSsClock ssClock(ind, E);
  for (int q = 0; q < nIr; ++q) ind->InfusionRate[q] = 0.0;
  ind->doSS = 1;
  rkContSinkRef() = &Sk;
  const char *err = rkContSsPhases(E, fn, op, ind, nb, rt2, at2, neqv, y, ic, nIr);
  rkContSinkRef() = NULL;
  for (int q = 0; q < nIr; ++q) ind->InfusionRate[q] = irSave[q];
  ind->doSS = doSsSave;
  return err;
}
// the closing error in units of the forward's own ss convergence and solve tolerances (per state).  The ss test reads
// the state at the dose (ssRtol |ref| + ssAtol).  The two solutions of the period (the forward's cycles, this re-solve)
// each carry the local errors of their steps, rtol max(|y_k|, |y_k+1|) + atol per step, which the period map of a stable
// system does not expand: their difference is measured against the sum of those weights over the period's steps, not
// against the end value (a state near zero at the dose and large inside the period: a depot, or a tangent row that a
// seeded liblsoda forward leaves out of its error norms)
static double rkContSsMis(const rkContSsEv &E, rx_solving_options *op, rkContHist &Hp, const std::vector<double> &y, int nb,
                          const double *rt2, const double *at2) {
  double mis = 0.0;
  std::vector<double> w((size_t)nb, 0.0), y0(E.z0.begin(), E.z0.begin() + nb), y1((size_t)nb);
  for (size_t a = 0; a < Hp.nStep(); ++a) {
    if (a + 1 < Hp.nStep()) Hp.eval(a + 1, Hp.lo[a + 1], y1.data()); else std::copy(y.begin(), y.begin() + nb, y1.begin());
    for (int i = 0; i < nb; ++i) w[i] += rt2[i] * std::max(std::fabs(y0[i]), std::fabs(y1[i])) + at2[i];
    y0.swap(y1);
  }
  for (int i = 0; i < nb; ++i) {
    const double a = std::fabs(E.ref[i]);
    double tol = w[i];
    if (op->ssRtol != NULL && op->ssAtol != NULL && i < op->neq) tol += op->ssRtol[i] * a + op->ssAtol[i];
    if (tol > 0.0) mis = std::max(mis, std::fabs(y[i] - E.ref[i]) / tol);
  }
  return mis;
}
// the period's history [t, t + T] of the leading nb states; the closing error (in tolerance units) in mis; NULL or a reason
static const char *rkContSsPeriod(const rkContSsEv &E, t_dydt fn, rx_solving_options *op, rx_solving_options_ind *ind, int nb,
                                  rkContHist &Hp, double &mis) {
  mis = 0.0;
  Hp = rkContHist(); Hp.nb = nb;
  if (E.kind == 2) { rkContSsFlat(E, nb, Hp); return NULL; }
  rkContSink Sk; Sk.nb = nb; Sk.H.nb = nb; Sk.kind = 0;
  std::vector<double> y((size_t)E.neq0 + 4, 0.0);
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  if (rt2 == NULL || at2 == NULL) return "no tolerances";
  const char *err = rkContSsSolve(E, fn, op, ind, nb, rt2, at2, Sk, y);
  if (err != NULL) return err;
  Hp = std::move(Sk.H); Hp.nb = nb;
  if (Hp.nStep() == 0) return "an empty steady-state period";
  Hp.seal();
  mis = rkContSsMis(E, op, Hp, y, nb, rt2, at2);
  return NULL;
}

// one subject's backward over its history: the step transposes, resets and the window-start IC of the seeded
// sweep.  A failed backward makes the set's gradients NA (a partial quadrature is not a gradient)
struct rkContSweepT {
  rkContBwd &B;
  const rkContRecs &R;
  const rkContDx0 &D;
  const rkContSink &S;
  rkContPair &pr;
  const rx_solving_options *op;
  rx_solving_options_ind *ind;
  std::vector<size_t> sBeg, sEnd;
  std::vector<char> gap;
  std::vector<double> z, dsEnd;
  const rk4sInfusMaps *infM = NULL;   // the infusion windows (B.infM while marching the subject's own history)
  rkContStepFn bwd;
  int ncmt = 0, nBase = 0, np = 0, nPr = 0;
  bool failedBwd = false;   // per cover set: fin clears it
  bool anyFail = false;     // some interval of the subject failed: the subject is declined once
  rkContSweepT(rkContBwd &B_, const rkContRecs &R_, const rkContDx0 &D_, const rkContSink &S_, rkContPair &pr_,
               const rx_solving_options *op_, rx_solving_options_ind *ind_, int ncmt_)
    : B(B_), R(R_), D(D_), S(S_), pr(pr_), op(op_), ind(ind_), ncmt(ncmt_), nBase(B_.nB), np(B_.np) {
    nPr = pr.on ? rk4sPairN(pr.nDir) : 0;
    rkContRanges(*B.H, R, sBeg, sEnd, gap);
    rxMemAssign(adjointSweep, z, (size_t)(nBase + np + nPr), 0.0);
    rxMemAssign(adjointSweep, dsEnd, 3 + 3 * (size_t)ncmt, 0.0);
    rkContDoseGet(ind, ncmt, dsEnd.data());
    bwd = rkContBwdFor(*B.H);
  }
  // the dose-history state of the interval starting at ta: the last snapshot taken at or before it
  const double *dsAt(double ta) const {
    if (S.dsT.empty() || S.dsN != (int)dsEnd.size()) return dsEnd.data();
    const size_t k = (size_t)(std::upper_bound(S.dsT.begin(), S.dsT.end(), ta + 16.0 * DBL_EPSILON * (1.0 + fabs(ta))) - S.dsT.begin());
    return k == 0 ? dsEnd.data() : &S.ds[(k - 1) * dsEnd.size()];
  }
  // a failed interval: the set's costate and gradient are NA, and its pair row (prow, NULL: none) NaN
  void fail(std::vector<double> &lam, std::vector<double> &mu, double *prow = NULL) {
    failedBwd = anyFail = true;
    std::fill(lam.begin(), lam.begin() + nBase, NA_REAL);
    std::fill(mu.begin(), mu.begin() + np, NA_REAL);
    if (prow != NULL) std::fill(prow, prow + nPr, R_NaN);
  }
  bool allZero(const std::vector<double> &lam) const {
    for (int j = 0; j < nBase; ++j) if (lam[j] != 0.0) return false;
    return true;
  }
  // march the active rows of z (B.nA, np, B.nP, B.nC set) over interval k; false: the backward failed
  bool march(size_t k) {
    const double tb = R.knots[k + 1], ta = R.knots[k];
    B.i0 = sBeg[k]; B.i1 = sEnd[k]; B.kCur = k; B.lastT = NAN; B.bad = false;
    rkContBwdTol(B, op, ind);
    rkContDoseSet(ind, ncmt, dsAt(ta));
    bwd(B, ta, tb, z.data());
    rkContDoseSet(ind, ncmt, dsEnd.data());
    if (B.bad) return false;
    for (int i = 0; i < B.nA + B.np; ++i) if (!std::isfinite(z[i])) return false;   // costates and gradients
    return true;
  }
  // one march of (lam, mu) over the steps [i0, i1) of the history Hp between ta and tb (a steady-state period)
  bool marchOver(const rkContHist &Hp, double ta, double tb, std::vector<double> &lam, std::vector<double> &mu) {
    const rkContHist *H0 = B.H;
    B.H = &Hp; B.i0 = 0; B.i1 = Hp.nStep(); B.lastT = NAN; B.bad = false; B.step = 0; B.nA = nBase; B.nz = nBase + np; B.mode = 0; B.nP = 0;
    std::copy(lam.begin(), lam.begin() + nBase, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + nBase);
    rkContBwdTol(B, op, ind);
    rkContDoseSet(ind, ncmt, dsAt(ta));
    rkContBwdFor(Hp)(B, ta, tb, z.data());
    rkContDoseSet(ind, ncmt, dsEnd.data());
    B.H = H0;
    for (int i = 0; i < nBase + np; ++i) if (!std::isfinite(z[i])) return false;
    if (B.bad) return false;
    std::copy(z.begin(), z.begin() + nBase, lam.begin());
    std::copy(z.begin() + nBase, z.begin() + nBase + np, mu.begin());
    return true;
  }
  // J^T v and F_p^T v of the constant state (the right-hand side of the costate system on the flat history), in ff
  bool ssRhs(rkContSsData &D, double ta, const std::vector<double> &v, std::vector<double> &ff) {
    const int n = nBase;
    B.H = &D.H; B.i0 = 0; B.i1 = D.H.nStep(); B.step = 0; B.lastT = NAN; B.bad = false; B.nA = n; B.nz = n + np; B.mode = 0; B.nP = 0;
    std::vector<double> zz((size_t)(n + np), 0.0);
    std::copy(v.begin(), v.end(), zz.begin());
    rkContRhs(B, ta, zz.data(), ff.data());
    return !B.bad;
  }
  // the columns of (I - M^T) (or J^T) by unit costates, LU-factored into D
  bool ssFactor(const rkContSsEv &Ev, rkContSsData &D, double ta, double tb, std::vector<double> &ff) {
    const int n = nBase;
    std::vector<double> col((size_t)n), mt((size_t)np);
    rxMemAssign(adjointSweep, D.A, (size_t)n * n, 0.0); rxMemAssign(adjointSweep, D.piv, (size_t)n, 0);
    bool ok = true;
    for (int j = 0; ok && j < n; ++j) {
      std::fill(col.begin(), col.end(), 0.0); col[j] = 1.0;
      if (Ev.kind == 2) {
        ok = ssRhs(D, ta, col, ff);
        for (int i = 0; ok && i < n; ++i) D.A[(size_t)i * n + j] = ff[i];
      } else {
        std::fill(mt.begin(), mt.end(), 0.0);
        ok = marchOver(D.H, ta, tb, col, mt);
        for (int i = 0; ok && i < n; ++i) D.A[(size_t)i * n + j] = (i == j ? 1.0 : 0.0) - col[i];
      }
    }
    ok = ok && luFactor(D.A.data(), n, D.piv.data());
    D.luOk = ok;
    return ok;
  }
  // nu from the factored system, then mu += the period's quadrature (kind 2: F_p^T nu)
  bool ssSolve(const rkContSsEv &Ev, rkContSsData &D, double ta, double tb, const std::vector<double> &lam,
               std::vector<double> &nu, std::vector<double> &mu, std::vector<double> &ff) {
    const int n = nBase;
    if (Ev.kind == 2) for (int i = 0; i < n; ++i) nu[i] = -lam[i];
    luSolve(D.A.data(), n, D.piv.data(), nu.data());
    if (Ev.kind != 2) return marchOver(D.H, ta, tb, nu, mu);
    const bool ok = ssRhs(D, ta, nu, ff);   // f(z) + R e = 0: mu += F_p^T nu
    for (int p = 0; ok && p < np; ++p) mu[p] += ff[n + p];
    return ok;
  }
  // the transpose of the ss dose Ev (type 8 / 10): lam is the costate right after the dose.  nu solves (I - M^T) nu = lam
  // (a period) or J^T nu = -lam (a constant state), and mu gains the period's quadrature from nu.  ss = 1 replaces the
  // state: nothing flows to before it.
  void ssEvent(const rkContSsEv &Ev, rkContSsData &D, std::vector<double> &lam, std::vector<double> &mu) {
    if (failedBwd) return;
    if (allZero(lam)) { if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0); return; }
    const int n = nBase;
    const double ta = Ev.t, tb = Ev.t + Ev.T(), hgSave = B.hg;
    const rkContHist *Hsave = B.H;
    rkContSsClock ssClock(ind, Ev);   // covariates at the dose record, as in the forward's ss solve
    B.infM = NULL; B.hg = 0.0; B.nC = 1; B.np = np;
    std::vector<double> nu(lam), ff((size_t)(n + np));
    bool ok = D.luOk || ssFactor(Ev, D, ta, tb, ff);
    if (ok) ok = ssSolve(Ev, D, ta, tb, lam, nu, mu, ff);
    B.H = Hsave; B.infM = infM; B.hg = hgSave;
    if (!ok) { fail(lam, mu); return; }
    if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0);
  }
  // the set's pair row and companion: mode 0 the lean companion (no pair row), 2 the full one, 3 the x-only one
  // when the costate is on the leading states only.  NULL: no pair terms for this set (a costate on rows
  // without a tangent leaves the gradient and gives up the pair row)
  double *pairMode(const std::vector<double> &lam) {
    double *prow = pr.pc.row;   // the set that carries the pairs (its sweep points the row)
    if (prow != NULL && std::isnan(prow[0])) prow = NULL;   // pairs given up for this set
    if (prow != NULL && !pr.xOnly(lam.data())) { std::fill(prow, prow + nPr, R_NaN); prow = NULL; }
    pr.bad = false;
    B.mode = 0; B.nA = nBase; B.nP = 0;
    if (prow != NULL) {
      bool tail = true;
      for (int j = pr.hbU; tail && j < nBase; ++j) tail = lam[j] == 0.0;
      B.mode = pr.pxOn && tail ? 3 : 2;
      B.nA = B.mode == 3 ? pr.hbU : nBase; B.nP = nPr;
    }
    B.nz = B.nA + np + B.nP;
    return prow;
  }
  void step(size_t k, std::vector<double> &lam, std::vector<double> &mu) {
    if (failedBwd) { fail(lam, mu, pr.pc.row); return; }
    // a zero costate (before the first seed, after a reset) integrates to zero
    if (!(R.knots[k + 1] > R.knots[k]) || allZero(lam)) return;
    if (gap[k]) { fail(lam, mu, pr.pc.row); return; }
    double *prow = pairMode(lam);
    std::copy(lam.begin(), lam.begin() + B.nA, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + B.nA);
    std::fill(z.begin() + B.nA + np, z.begin() + B.nz, 0.0);
    if (!march(k)) { fail(lam, mu, prow); return; }
    std::copy(z.begin(), z.begin() + B.nA, lam.begin());
    std::copy(z.begin() + B.nA, z.begin() + B.nA + np, mu.begin());
    for (int q = 0; q < B.nP; ++q) prow[q] += z[B.nA + np + q];
  }
  // a BDF run of the LSODA mirror in interval k (a linearly implicit march with an LU over the costate rows)
  bool bdfIn(size_t k) const {
    const rkContHist &H = *B.H;
    if (H.bdf.empty()) return false;
    for (size_t j = sBeg[k]; j < sEnd[k]; ++j) if (H.bdf[j] != 0) return true;
    return false;
  }
  bool allZeroK(const std::vector<std::vector<double> > &L) const {
    for (const std::vector<double> &l : L) if (!allZero(l)) return false;
    return true;
  }
  // the costates and gradients of the nc sets out of z after a shared march (ok) or NA
  void unpackK(std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &M, int nc, bool ok) {
    for (int c = 0; c < nc; ++c) {
      if (!ok) { fail(L[c], M[c]); continue; }
      std::copy(z.begin() + (size_t)c * nBase, z.begin() + (size_t)(c + 1) * nBase, L[c].begin());
      std::copy(z.begin() + nc * nBase + (size_t)c * np, z.begin() + nc * nBase + (size_t)(c + 1) * np, M[c].begin());
    }
  }
  // the lean sets of one pass share one march: one history evaluation and one step control per stage, the
  // companion once per set (the set that carries the pairs, a single set, a gap and a BDF run take step)
  void stepK(size_t k, std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &M) {
    const int nc = (int)L.size();
    // (an interval with infusion-window forcing is per set too: the forcing is written for one costate)
    if (nc == 1 || pr.pc.row != NULL || gap[k] || bdfIn(k) || (infM != NULL && infM->active(k))) { for (int c = 0; c < nc; ++c) step(k, L[c], M[c]); return; }
    if (failedBwd) { for (int c = 0; c < nc; ++c) fail(L[c], M[c]); return; }
    if (!(R.knots[k + 1] > R.knots[k]) || allZeroK(L)) return;
    B.mode = 0; B.nP = 0; B.nC = nc; B.nA = nc * nBase; B.np = nc * np; B.nz = B.nA + B.np;
    if ((int)z.size() < B.nz) rxMemResize(adjointSweep, z, (size_t)B.nz);
    for (int c = 0; c < nc; ++c) {
      std::copy(L[c].begin(), L[c].begin() + nBase, z.begin() + (size_t)c * nBase);
      std::copy(M[c].begin(), M[c].begin() + np, z.begin() + B.nA + (size_t)c * np);
    }
    const bool ok = march(k);
    B.nC = 1; B.np = np; B.nA = nBase; B.nz = nBase + np;
    unpackK(L, M, nc, ok);
  }
  void fin(std::vector<double> &l, std::vector<double> &m) {
    if (!failedBwd) rk4sAddIni(D.iniP(), l.data(), m.data(), nBase, np);
    failedBwd = false;
  }
};

// ---- event maps ----
// The recorded events on the knot grid with the discrete sweep's own maps: dF/dp and dlag/dp per dose, the lag rows, the
// infusion windows (rk4sInfusMaps: the in-window forcing and the moving-end transversality).  Reset, bolus F and moving
// time, replace / multiply, the lagged rate change and the infusion end are rk4sApplyEventJumps and rk4sInfusMaps.
// whether a block (NULL: not modeled) is all zero
static bool rkContZero(const double *a, size_t n) {
  if (a == NULL) return true;
  for (size_t i = 0; i < n; ++i) if (a[i] != 0.0) return false;
  return true;
}

struct rkContEvMaps {
  std::vector<rk4s_dose> doses;
  std::vector<rk4s_infus> infus;
  std::vector<double> lagDf;                  // per dose f(z-) - f(z+) (NaN: none)
  rk4s_doseBlocks db;
  rk4sInfusMaps infM;
  const double *lagP() const { return lagDf.empty() ? NULL : lagDf.data(); }

  // the dose blocks as each dose record saw them: calc_lhs refreshes the covariates of record ind->idx, with the
  // record's own newind.  dF of a bolus / replace / multiply is kept per dose (db.dFd); a lag, a rate or duration block,
  // or an infusion's dF, that differs from the first-record block the maps were built from is not supported (false).
  static bool differs(rx_solving_options_ind *ind, int off, const double *ref, int len) {
    for (int q = 0; q < len; ++q) if (!(ind->lhs[off + q] == ref[q])) return true;
    return false;
  }
  // one dose record's blocks (calc_lhs at its covariates): kept per dose, or false when they differ from the first record's
  bool blockAtRecord(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, const rkContEv &E, int len, int i,
                     std::vector<double> &a, const std::vector<int> &doseOf, bool dF, bool dL, bool dR) {
    ind->idx = i; ind->_newind = i == 0 ? 1 : 2;
    calc_lhs(cSub, E.recT[i], a.data(), ind->lhs);
    if (doseOf[i] >= 0 && dF) rxMemAssign(adjointSweep, db.dFd[doseOf[i]], ind->lhs + op->adjDfOff, ind->lhs + op->adjDfOff + len);
    else if (dF && infM.dF != NULL && i > 0 && differs(ind, op->adjDfOff, infM.dF, len)) return false;
    if (i > 0 && ((dL && differs(ind, op->adjDlagOff, db.lag(), len)) || (dR && differs(ind, op->adjDrateOff, infM.dRate, len)))) return false;
    return true;
  }
  std::vector<int> doseOfRec(int nT) const {
    std::vector<int> doseOf(nT, -1);
    for (const rk4s_dose &d : doses) if (d.rec >= 0 && d.rec < nT && d.idx >= 0) doseOf[d.rec] = d.idx;
    return doseOf;
  }
  bool blocksAt(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, const rkContEv &E, int len) {
    if (!op->do_par_cov || op->ncov == 0) return true;
    const bool dF = op->adjDfOff >= 0, dL = op->adjDlagOff >= 0 && db.haveLag, dR = op->adjDrateOff >= 0 && infM.dRate != NULL;
    if (!dF && !dL && !dR) return true;
    const int nT = ind->n_all_times, idx0 = ind->idx, ni0 = ind->_newind;
    const std::vector<int> doseOf = doseOfRec(nT);
    if (dF) rxMemResize(adjointSweep, db.dFd, doses.size());
    std::vector<double> a(E.eff, 0.0);
    bool ok = true;
    for (int i = 0; i < nT && ok; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev) || ev == 3 || !isDose(ev)) continue;
      ok = blockAtRecord(op, ind, cSub, E, len, i, a, doseOf, dF, dL, dR);
    }
    ind->idx = idx0; ind->_newind = ni0;
    return ok;
  }
  // whether every jump is the identity (or a reset): no dose modifier, rate or duration block is nonzero and there is no
  // replace / multiply or steady state.  The pair terms and the jumps of the tangent rows (an S-jump) of the other
  // events are not in this engine: with pair directions such a subject declines.
  bool identity(int nBase, int np) const {
    for (const rk4s_dose &d : doses) if (d.type == 5 || d.type == 6 || d.type == 8 || d.type == 10) return false;
    std::vector<const std::vector<double> *> bl;
    for (int k = 0; k < 2; ++k) bl.push_back(&db.dF[k]);
    for (const std::vector<double> &v : db.dFd) bl.push_back(&v);
    bl.push_back(&db.dlag);
    for (const std::vector<double> *v : bl) for (double x : *v) if (x != 0.0) return false;
    const size_t len = (size_t)infM.nBlk * nBase * np;
    return rkContZero(infM.dRate, len) && rkContZero(infM.dF, len);
  }
  // whether the dose of compartment c moves with a parameter (dlag block c*np+p)
  static bool lagMoves(const double *dlag, int c, int np) {
    for (int p = 0; p < np; ++p) if (dlag[c * np + p] != 0.0) return true;
    return false;
  }
  // whether the model reads the dose-history state (tad, tlast, tfirst, dose, podo ...): its right-hand side at an
  // occupied state changes when that state is shifted
  static bool readsDoseHist(rkContEv &E, rx_solving_options_ind *ind, double t) {
    const int nb = E.nb, ncmt = getRxSolve_()->op->neq + getRxSolve_()->op->extraCmt;
    if (E.fn == NULL || ind->tlastS == NULL) return false;
    std::vector<double> y((size_t)nb, 0.0), f0((size_t)nb), f1((size_t)nb), keep(3 + 3 * (size_t)ncmt), mod;
    for (int i = 0; i < nb; ++i) y[i] = 1.0 + 0.37 * i;   // a state with every compartment occupied
    rkContDoseGet(ind, ncmt, keep.data());
    mod = keep;
    for (double &v : mod) if (!ISNAN(v)) v = 1.37 * v + 0.37;
    rk4sModelF(ind, E.sub, E.eff, nb, t, y.data(), f0.data(), E.y, E.dy, E.fn);
    rkContDoseSet(ind, ncmt, mod.data());
    rk4sModelF(ind, E.sub, E.eff, nb, t, y.data(), f1.data(), E.y, E.dy, E.fn);
    rkContDoseSet(ind, ncmt, keep.data());
    for (int i = 0; i < nb; ++i) if (f0[i] != f1[i] && !(ISNAN(f0[i]) && ISNAN(f1[i]))) return true;
    return false;
  }
  // a moved bolus needs f(z-) - f(z+): whether one has none recorded
  bool lagDfMissing(const double *dlag, const rkContRecs &R, int nBase, int np) const {
    if (dlag == NULL) return false;
    for (size_t di = 0; di < doses.size(); ++di) {
      const rk4s_dose &d = doses[di];
      if (d.type == 0 && d.step < (size_t)R.nKnot && lagMoves(dlag, d.cmt, np) && (lagDf.empty() || ISNAN(lagDf[di * nBase]))) return true;
    }
    return false;
  }
  bool obsAtMovingStop(rx_solving_options *op, rx_solving_options_ind *ind, const rkContRecs &R) const {
    std::vector<char> obsK((size_t)std::max(R.nKnot, 1), 0);
    for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) obsK[R.boundary[i]] = 1;
    for (const rk4s_infus &f : infus)
      if (f.offStep < obsK.size() && obsK[f.offStep] && (!f.fixed || db.haveLag || (!f.isDur && op->adjDfOff >= 0))) return true;
    return false;
  }
  // a modeled alag(): a replace / multiply into its compartment carries no lag transversality, and tad() / tlast() /
  // dose() read a dose time the forward moves (d tad / d lag is not in F_p)
  bool lagReadsHist(rkContEv &E, rx_solving_options_ind *ind, const double *dlag, int np, double t0) const {
    bool moved = false, rm = false;
    for (const rk4s_dose &d : doses) {
      if (d.type != 0 && d.type != 5 && d.type != 6) continue;
      const bool mv = dlag != NULL && lagMoves(dlag, d.cmt, np);
      moved = moved || mv; rm = rm || (mv && d.type != 0);
    }
    return rm || (moved && readsDoseHist(E, ind, t0));
  }
  // the maps of the recorded events of E on the knots of R; the reason to decline the subject (NULL: none)
  const char *build(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np, rkContEv &E,
                    const rkContRecs &R) {
    doses = E.doses;
    for (rk4s_dose &d : doses) d.step = (size_t)R.knotOf(E.evT[d.step]);
    infus = E.infus;
    for (rk4s_infus &f : infus) {
      f.onStep = (size_t)R.knotOf(E.evT[f.onStep]);
      if (f.offStep != (size_t)-1) f.offStep = (size_t)R.knotOf(E.evT[f.offStep]);
    }
    lagDf = E.lagRow;
    const double t0 = R.nKnot > 0 ? R.knots[0] : 0.0;
    std::vector<double> Ascr(E.eff, 0.0);
    db.fill(cSub, ind, op, t0, Ascr.data(), doses, op->adjDfOff, nBase * np);
    const double *dlag = db.lag();
    if (lagDfMissing(dlag, R, nBase, np))
      return "continuous adjoint: a modeled lag dose shares its time with another event of a kind this fill cannot split";
    rk4s_rec recT0; rxMemAssign(adjointSweep, recT0.t0, (size_t)1, t0);
    rk4sBuildInfusMaps(op, ind, cSub, recT0, infus, nBase, np, (size_t)R.nKnot, Ascr, infM);
    if (!blocksAt(op, ind, cSub, E, nBase * np))
      return "continuous adjoint: a modeled lag, rate or duration that varies between dose records";
    // an observation at the stop of an infusion whose end moves with the parameters (modeled rate / duration, a data rate
    // with a modeled F, or a modeled lag): the derivative there is one-sided
    if (obsAtMovingStop(op, ind, R))
      return "continuous adjoint: an observation at the stop of a moving infusion";
    if (lagReadsHist(E, ind, dlag, np, t0))
      return "continuous adjoint: a modeled lag with replace / multiply or tad() / tlast() / dose()";
    return NULL;
  }
};

// the reason to decline this subject (NULL: none): the static checks, the modeled doses, the records
static const char *rkContWhy(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff,
                             const rkContSink &S, rkContRecs &R) {
  const int nBase = op->adjNbase, np = op->adjNp;
  const char *why = rkContStaticWhy(rx, op, ind, S);
  if (why == NULL && !S.ss.empty() && rkContModeled(op, ind, cSub, nBase, np, eff))
    why = "continuous adjoint: a steady state with a modeled F, lag, rate or duration";
  std::vector<char> isReset;
  if (why == NULL) why = rkContScan(ind, S.ev, R, isReset);
  if (why == NULL) rkContKnots(R, isReset);
  return why;
}

// the steady-state doses: the period histories (forward re-solves); false (declined) when one does not close
static bool rkContSsHists(rkContSink &S, rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np,
                          std::vector<rkContSsData> &ssd) {
  for (size_t e = 0; e < S.ss.size(); ++e) {
    double mis = 0.0;
    const char *er = rkContSsPeriod(S.ss[e], S.ev.fn, op, ind, nBase, ssd[e].H, mis);
    if (er == NULL && !(mis <= 10.0)) er = "the steady-state period does not close (state not converged)";
    if (er != NULL) { rkContDeclined(op, ind, nBase, np, (std::string("continuous adjoint: ") + er).c_str()); return false; }
  }
  return true;
}

// the backward over the subject's history and the seeds (declines the subject when an interval cannot be stepped)
static void rkContSweep(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                        rkContSink &S_, const rkContRecs &R, rkContDx0 &D, rkContEvMaps &M, rk4sVjp &vjp, rkContPair &pr,
                        std::vector<rkContSsData> &ssd) {
  rkContSink *S = &S_;
  rkContBwd B;
  B.H = &S->H; B.nB = nBase; B.nA = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp; B.pr = &pr; B.infM = &M.infM;
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  rkContSweepT T(B, R, D, *S, pr, op, ind, rx->op->neq + rx->op->extraCmt);
  T.infM = &M.infM;
  // the events: an observation's seed passes the events recorded before it at its knot (seedJ); the costate then crosses
  // each knot's events, latest first, after the interval that starts there (interior)
  const rk4sSsFn ssFn = [&](const rk4s_dose &d, std::vector<double> &l, std::vector<double> &m) {
    T.ssEvent(S->ss[d.ev], ssd[d.ev], l, m);
  };
  auto jumps = [&](size_t n, std::vector<double> &l, std::vector<double> &m, size_t maxIdx) {
    if (M.doses.empty() || T.failedBwd) return;
    const double *dx0 = n < R.resetAt.size() && R.resetAt[n] ? D.at(n) : NULL;   // (a reset: its record's initial condition)
    rk4sApplyEventJumps(n, l, m, M.doses, M.db, nBase, np, NULL, dx0, maxIdx, M.lagP(), NULL, &ssFn);
  };
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, R.nStep(), nBase, np, R.boundary, dde, M.doses,
    [&](size_t k, std::vector<double> &l, std::vector<double> &m) { T.step(k, l, m); },
    [&](int i0, size_t s0, std::vector<double> &l, std::vector<double> &m) { jumps(s0, l, m, S->ev.obsDose[i0]); },
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) {
      M.infM.offBoundary(nn, l.data(), m);
      jumps(nn, l, m, (size_t)-1);
    },
    [&](std::vector<double> &l, std::vector<double> &m) { T.fin(l, m); },
    pr.on ? &pr.pc : NULL,
    [&](size_t k, std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &M2) { T.stepK(k, L, M2); });
  if (T.anyFail) rkContDeclined(op, ind, nBase, np, "continuous adjoint: the backward walk could not step an interval");
}

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(rkContSinkRef());
  rkContSinkRef() = NULL;
  if (!S) return;
  if (failed) return;
  rkContOp O(op0); rx_solving_options *op = O.p;
  rxAdjArenaScope _arena(op->cores);
  // the kernel contexts of this thread belong to the subject and parameters of an earlier solve (a thread solves
  // different subjects, and the same one with other parameters, from call to call): rk4sKernPrep would take the
  // cached "constant parameters" shortcut and keep them.  The discrete solve resets them per subject.
  for (int w = 0; w < RXADJ_KROLES; ++w) rk4sKst(w).which = -1;
  const int nBase = op->adjNbase, np = op->adjNp, eff = rxEffNeq(ind, op);
  S->H.seal();
  if (ind->err != 0 || ind->rc[0] < 0) return;
  rkContRecs R;
  const char *why = rkContWhy(rx, op, ind, cSub, eff, *S, R);
  if (why != NULL) { rkContDeclined(op, ind, nBase, np, why); return; }
  // the VJP companion: the backward only needs J^T lambda and F_p^T lambda (the VJP-only kernel)
  rk4sVjp vjp;
  vjp.init(ind, cSub, nBase, np, eff);
  if (!vjp.on) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: no VJP companion"); return; }
  vjp.lean = true;
  rkContEvMaps M;
  why = M.build(op, ind, cSub, nBase, np, S->ev, R);
  if (why != NULL) { rkContDeclined(op, ind, nBase, np, why); return; }
  const bool identity = M.identity(nBase, np);
  if (rk4sAdj().pairNDir > 0 && !identity) {   // (no pair terms and no tangent-row jumps for these events)
    rkContDeclined(op, ind, nBase, np, "continuous adjoint: an event jump (dose modifier, replace / multiply, steady state) with pair directions");
    return;
  }
  rkContPair pr;
  rkContPairSetup(pr, op, ind, cSub, nBase, np, eff, R, S->H);
  rkContDx0 D;
  D.build(op, ind, cSub, eff, nBase, np, R);
  std::vector<rkContSsData> ssd(S->ss.size());
  if (!rkContSsHists(*S, op, ind, nBase, np, ssd)) return;
  rkContSweep(rx, op, ind, cSub, nBase, np, *S, R, D, M, vjp, pr, ssd);
}

// pointer-table slot 133: an inert stub since the keep / replay store was removed (the table is append-only)
extern "C" void rxode2AdjKeep(int, t_dydt, int) {}
#endif  // RXODE2_CONTADJ_H
