// Exact discrete-adjoint driver for liblsoda (method="liblsodaadj", code 202):
// the exact reverse-mode transpose of liblsoda's Nordsieck multistep step map,
// filling the same rx__sens_<state>_BY_<param>__ columns as rk4s/dop853s/
// cvodesadj.  #included into par_solve.cpp (IN_PAR_SOLVE) so it sees calc_lhs/
// getSolve/rxEffNeq/the dydt globals and rk4s.cpp's luFactor/luSolveT.
//
// The transpose is a linear map in (J, F_p, h, el, nq), so per accepted step we
// record only (tn, h, nq, el[], converged y) and recompute J,F_p via calc_lhs;
// at an observation the costate is seeded by intdy^T on the bracketing step.
// Variable order/step and Adams<->BDF switches are handled automatically (el
// come from the elco table by order).  Interior event jumps chain Nordsieck
// segments via the re-init dual and the event jump dual dPhi/dy^T, with modeled
// f()/alag()/rate()/dur() dose-modifier duals accumulated into the parameter
// quadrature.  par_liblsodaadj runs subjects in parallel (thread_local
// buffers).
#ifdef IN_PAR_SOLVE

// recording hooks reuse liblsoda's common block (common.h, already #included by
// par_solve.cpp; no include guard, so do not re-include).

// One recorded accepted step: the linearisation point + step metadata + the
// post-step transition (order change + scaleh) that stoda applied before the next
// step / before an observation interpolated in this step's interval.
struct lsAdjStep {
  double tn, h;               // end-time and step size actually USED (hu)
  int nq;                     // order USED (nqu)
  double el[14];              // el[1..nq+1] for the USED order (from the elco table,
                              // NOT _rxC(el) which is already reset for the next step)
  std::vector<double> y;      // converged base states at tn (yh[1][1..nBase])
  // transition applied AFTER update, BEFORE step n+1 (and before any obs interp):
  //   dOrder = nq_next - nq  (+1 order increase adds a Nordsieck row = acor*rInc,
  //            -1 decrease drops the top row, 0 none; a method switch capped by
  //            maxordn/maxords can drop several rows); then scaleh: yh[j]*=rh^(j-1).
  int dOrder;                 // nq_next - nq  (+1, 0, or <= -1)
  double rh;                  // scaleh factor h_next/h_used (1 = no step change)
  double rInc;                // order-increase new-row factor el[nq+1]/(nq+1)
  int nqNext;                 // order after transition (= order liblsoda's intdy uses)
  double hNext;               // h after transition (= h liblsoda's intdy uses)
  int meth;                   // method USED this step (1 Adams / 2 BDF); Adams<->BDF
                              // switches change el only (recorded from elco), so the
                              // transpose needs no special handling -- kept for the
                              // self-check to confirm switches are actually exercised.
  int seg;                    // segment index (a fresh liblsoda init starts a segment)
};
// A segment is a maximal run of accepted steps between liblsoda re-initialisations.
// liblsoda resets ctx->state=1 after every interior dose/reset, so the
// Nordsieck history restarts at order 1 with a fresh (t0,y0,h0) at each event -- the
// trajectory is a chain of segments joined by state jumps.
// A state-jump event at a segment start, reconstructed from the event table:
//   0 additive bolus (dPhi/dy=I) | 3 reset (y:=inits, dPhi/dy=0) | 8 ss=1 (y:=Y_ss(p),
//   dPhi/dy=0, adds lambda^T dY_ss/dp) | 5 replace (y[cmt]:=val, row cmt 0) |
//   6 multiply (y[cmt]*=factor).  amt is the raw dose or value (modeled-F mu), amtF =
//   F*amt, the amount that lands (modeled-alag mu); pre is a multiply's pre-event
//   y[cmt] (rxAdjJumpPre).
//   ni is the newind the forward pass saw at a bolus (1 = the first record).
// amtF: F*amt of a bolus, the replaced value F*amt of a replace.  xm/xp: the base state before
// and after the event (set when a modeled alag() is present, for its lag term), empty when
// they are not known.
struct lsAdjEv { int type, cmt; double factor, amt, amtF; int ni = 2; double pre = 0.0; rxAdjHeapVec xm, xp; };

struct lsAdjSeg {
  double t0, h0;              // segment start time and its initial step h0
  std::vector<double> y0;     // base state at segment start (post-event, yh[1])
  size_t stepBegin, stepEnd;  // [begin,end) range into lsAdjSteps
  // the events at this segment's start time (the interior events that opened it)
  std::vector<lsAdjEv> ev;   // those events in forward order (empty for seg 0 without one)
  // Infusion duals per cmt (empty = none), summed over overlapping windows:
  //   infDurMult  in-window forcing mu += h*durMult*dR/dp[cmt]*w[cmt] per step
  //               (1 for rate(), F*amt for dur());
  //   infDfMult   dF forcing weight (raw amt/dur for dur() or a fixed dur);
  //   offFac      this segment STARTS at an infusion OFF boundary: transversality
  //               mu += offFac*dR/dp[cmt]*lam[cmt], offFac = -F*amt/R*durMult;
  //   offDfFac    dF off-boundary weight (raw amt for rate() or a fixed rate).
  // (per step, in a thread_local container: the arena's heap kind)
  rxAdjHeapVec infDurMult, infDfMult, offFac, offDfFac;
  rxAdjHeapVec infRate;  // InfusionRate[0..nBase) at segment start
  rxAdjHeapVec lagRate;  // rate change per cmt from a lagged infusion start/stop
                                // opening this segment -> mu += -dR*dlag/dp*lam[cmt].
};
// v[c] += x on a per-cmt infusion weight, allocated on first use
static inline void lsAdjAddW(rxAdjHeapVec &v, int nBase, int c, double x) {
  if (v.empty()) rxAdjAssign(v, nBase, 0.0);
  v[c] += x;
}

// Thread-local recording state (serial per subject; par is P6).
static thread_local bool                 lsAdjActive = false;
static thread_local int                  lsAdjNbase  = 0;
static thread_local std::vector<lsAdjStep> lsAdjSteps;
static thread_local std::vector<lsAdjSeg>  lsAdjSegs;
static thread_local rx_solving_options_ind *lsAdjInd = NULL;   // for the InfusionRate snapshot

extern "C" int lsAdjIsActive(void) { return lsAdjActive ? 1 : 0; }

// Called at every state==1 init (yh[1]=y0, yh[2]=h0*f(y0)) -- once at t0 and once
// after each interior event that reset the integrator -- opening a new segment.
extern "C" void lsAdjSetActive(int a) { lsAdjActive = (a != 0); }

extern "C" void lsAdjInitStep(struct lsoda_context_t *ctx) {
  if (!lsAdjActive) return;   // paused (e.g. during a steady-state pre-solve)
  if (!lsAdjSegs.empty()) lsAdjSegs.back().stepEnd = lsAdjSteps.size();  // close prev
  lsAdjSeg s;
  s.t0 = _rxC(tn);
  s.h0 = _rxC(h);
  s.y0.resize(lsAdjNbase);
  for (int i = 1; i <= lsAdjNbase; ++i) s.y0[i - 1] = _rxC(yh)[1][i];
  s.stepBegin = lsAdjSteps.size();
  s.stepEnd = lsAdjSteps.size();
  if (lsAdjInd != NULL) rxAdjAssign(s.infRate, lsAdjInd->InfusionRate, lsAdjInd->InfusionRate + lsAdjNbase);
  lsAdjSegs.push_back(std::move(s));
}

// Called after every accepted step.  At this point stoda has already run UPDATE +
// the post-step transition (methodswitch / orderswitch / scaleh), so _rxC(nq) /
// _rxC(h) / _rxC(el) describe the NEXT step -- we recover the USED order/step from
// _rxC(nqu) / _rxC(hu) and the USED el from the elco table (indexed by used order,
// which survives resetcoeff), and read the transition off (nqu,hu) -> (nq,h).
extern "C" void lsAdjPushStep(struct lsoda_context_t *ctx) {
  if (!lsAdjActive) return;   // paused (e.g. during a steady-state pre-solve)
  lsAdjStep s;
  s.tn = _rxC(tn);
  s.h  = _rxC(hu);
  s.nq = _rxC(nqu);
  // el for the USED order from the fixed elco table (el[i] = elco[nq][i]); _rxC(el)
  // has already been reset to the next step's order by resetcoeff.
  for (int j = 1; j <= s.nq + 1 && j < 14; ++j) s.el[j] = _rxC(elco)[s.nq][j];
  s.y.resize(lsAdjNbase);
  for (int i = 1; i <= lsAdjNbase; ++i) s.y[i - 1] = _rxC(yh)[1][i];
  s.nqNext = _rxC(nq);
  s.hNext  = _rxC(h);
  s.dOrder = s.nqNext - s.nq;
  s.rh     = s.hNext / s.h;
  s.rInc   = (s.dOrder == 1) ? s.el[s.nq + 1] / (double)(s.nq + 1) : 0.0;
  s.meth   = _rxC(mused);     // method used in this (just-accepted) step
  s.seg    = lsAdjSegs.empty() ? 0 : (int)(lsAdjSegs.size() - 1);
  lsAdjSteps.push_back(std::move(s));
}

// ---- stability of the transpose -------------------------------------------------
// The transpose of a step has the spectrum of the step.  An Adams step on a fast state
// below atol (h J_ii ~ -10) passes LSODA's error and stiffness tests, whose weighted
// norms ignore that state, while it is an unstable map on it; over many such steps the
// exact transpose amplifies that mode without bound and the sensitivities are far from
// the solution's (forward sensitivities, finite differences).  Per diagonal entry of J
// (a decoupled mode, invariant under the scaling of the states), a step with h J_ii
// below the real stability limit of its method and order adds the log of its scalar
// step's spectral radius to the mode's growth; above lsAdjGrowMax the subject is solved
// with dop853s instead.  A few such steps late in a dosing interval (growth < 1e2 on
// theo-like data) are reversed correctly and keep liblsodaadj.
//
// The scalar Nordsieck step at x = h lambda (order q, el[1..q+1]): PREDICT (Pascal),
// the converged corrector acor = (x zp0 - zp1) / (1 - x el1), rows += el acor; its
// spectral radius from its 2^nSq-th power (normalised squarings).
static double lsAdjStepRho(int q, const double *el, double x, int nSq) {
  const int n = q + 1;
  double P[14 * 14] = {0.0}, C[14 * 14], M[14 * 14];
  for (int j = 0; j < n; ++j) { P[j] = 1.0; for (int i = 1; i <= j; ++i) P[i * n + j] = P[i * n + j - 1] + P[(i - 1) * n + j - 1]; }
  const double d = 1.0 - x * el[1], g0 = x / d, g1 = -1.0 / d;
  for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) C[i * n + j] = P[i * n + j] + el[i + 1] * (g0 * P[j] + g1 * P[n + j]);
  double lg = 0.0;
  for (int s = 0; s <= nSq; ++s) {
    double mx = 0.0;
    for (int k = 0; k < n * n; ++k) mx = std::max(mx, fabs(C[k]));
    if (mx == 0.0) return 0.0;
    for (int k = 0; k < n * n; ++k) C[k] /= mx;
    lg += log(mx) / ldexp(1.0, s);
    if (s == nSq) break;
    for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) { double a = 0.0; for (int k = 0; k < n; ++k) a += C[i * n + k] * C[k * n + j]; M[i * n + j] = a; }
    std::copy(M, M + n * n, C);
  }
  return exp(lg);
}
// The real stability limit a of a method and order (stable for -a < x <= 0; infinity
// when stable on the whole negative axis, as BDF and Adams orders 1-2), once per thread
// per (order, el1), i.e. per LSODA method and order.
static double lsAdjStabLimit(int q, const double *el) {
  struct Lim { int q; double el1, a; };
  static thread_local Lim cache[32];
  static thread_local int nc = 0;
  for (int i = 0; i < nc; ++i) if (cache[i].q == q && cache[i].el1 == el[1]) return cache[i].a;
  const double rhoMax = 1.0 + 1e-3;
  double a = R_PosInf, xs = 0.0;
  for (double x = -1e-2; x > -1e8; x *= 1.5) {
    if (lsAdjStepRho(q, el, x, 16) <= rhoMax) { xs = x; continue; }
    double xu = x;   // bisect between the last stable and the first unstable point
    for (int it = 0; it < 40; ++it) { double m = 0.5 * (xs + xu); if (lsAdjStepRho(q, el, m, 16) <= rhoMax) xs = m; else xu = m; }
    a = -xs;
    break;
  }
  if (nc < 32) cache[nc++] = {q, el[1], a};
  return a;
}
static const double lsAdjGrowMax = 1e4;

// ---- backward transpose driver -------------------------------------------------

// Evaluate J (F_X) and F_p at (t, base state yBase) via calc_lhs, like cvodesadj.
// fx points to a row-major nBase x nBase block (fx[i*nBase+j] = df_i/dy_j); fp to
// nBase x np (fp[i*np+p] = df_i/dp_p).  Both alias into ind->lhs.
static inline void lsAdjEval(int cSub, double t, const double *yBase, int nBase,
                             int eff, int fxOff, int fpOff, double *A, double *lhs,
                             const double **fx, const double **fp) {
  for (int i = 0; i < eff; ++i) A[i] = 0.0;
  for (int i = 0; i < nBase; ++i) A[i] = yBase[i];
  calc_lhs(cSub, t, A, lhs);
  *fx = &lhs[fxOff];
  *fp = &lhs[fpOff];
}

// dF/dp (nBase*np at adjDfOff) for a segment's bolus as the forward pass saw it:
// a modeled f() may read newind, which is 1 at the subject's first record while
// the segment's J/F_p use the integration's 2.  Otherwise it is read from lhs as is
// (the returned pointer into lhs, filled by the following lsAdjEval).
static inline const double *lsAdjDoseDf(int cSub, rx_solving_options_ind *ind,
                                            rx_solving_options *op, const lsAdjSeg &Sg,
                                            int nBase, int np, int eff, double *A,
                                            double *lhs, rxAdjVec &out) {
  if (op->adjDfOff < 0) return NULL;
  bool first = false;   // only a bolus (also after an evid = 4 reset) sets ni
  for (size_t k = 0; k < Sg.ev.size(); ++k) first = first || Sg.ev[k].ni == 1;
  if (!first) return &lhs[op->adjDfOff];
  int ni0 = ind->_newind;
  for (int i = 0; i < eff; ++i) A[i] = 0.0;
  for (int i = 0; i < nBase; ++i) A[i] = Sg.y0[i];
  ind->_newind = 1;
  calc_lhs(cSub, Sg.t0, A, lhs);
  ind->_newind = ni0;
  rxAdjAssign(out, lhs + op->adjDfOff, lhs + op->adjDfOff + nBase * np);
  return out.data();
}

// F*amt for a bolus, with f() reading newind (ni) as the forward pass did.
static inline double lsAdjDoseAmtF(rx_solving_options_ind *ind, int ni, int cmt,
                                   double amt, double t, double *y) {
  int ni0 = ind->_newind;
  if (ni == 1) ind->_newind = 1;
  double ret = getAmt(ind, ind->id, cmt, amt, t, y);
  ind->_newind = ni0;
  return ret;
}

extern "C" void ind_liblsodaadj_0(rx_solve *rx, rx_solving_options *op, struct lsoda_opt_t opt,
                                  int solveid, t_dydt_liblsoda c_dydt_ll, t_dydt c_dydt,
                                  t_update_inis u_inis) {
  rxAdjArenaScope _adjArena(op->cores);   // this subject's backward work (src/rxAdjArena.h)
  int cSub = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[cSub]);
  int nBase = op->adjNbase;
  int np    = op->adjNp;
  int eff   = rxEffNeq(ind, op);
  int fxOff = op->adjFxOff, fpOff = op->adjFpOff, sensOff = op->adjSensOff;

  // ---- forward: run the ordinary liblsoda solve, with recording hooks on -------
  lsAdjSteps.clear();
  lsAdjSegs.clear();
  _lsSsKind = 0; _lsSsBolusIi = 0.0; _lsSsCmt = -1; _lsSsT = 0.0; _lsSsIdx = -1; _lsSsNi = 2;   // reset the sticky ss snapshot
  _lsSsY.clear();
  _lsSsFixed = 0; _lsSsFixW = 0.0; _lsSsFixW2 = 0.0;
  _lsSsDur = _lsSsDur2 = _lsSsRate = _lsSsRate2 = 0.0;
  lsAdjNbase = nBase;
  lsAdjActive = true;                 // ind_liblsoda0 installs the ctx hooks
  lsAdjInd = ind;
  ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
  lsAdjActive = false;
  lsAdjInd = NULL;

  // this subject's failure, not op->badSolve, which any subject's sets
  if (ind->rc[0] < 0 || ind->err != 0) return;
  if (lsAdjSteps.empty() || lsAdjSegs.empty()) {   // no step taken: still at the initial conditions
    rk4sIniOnlyFill(op, ind, cSub, nBase, np, sensOff);
    return;
  }
  lsAdjSegs.back().stepEnd = lsAdjSteps.size();     // close the final segment
  size_t nStep = lsAdjSteps.size();

  // A modeled alag() moves the landing time of a dose-like event, a state map x+ = g(x-), so
  // d(state)/d(lag) is g'(x-) f(x-) - f(x+) at the landing time (J*(x- - x+) is the same only
  // for a right-hand side linear in x; the replaced component of g'(x-) f(x-) is 0, the
  // multiplied one is factor * f_c(x-)): mu += w'(g'(x-) f(x-) - f(x+)) * dlag/dp[cmt], w the
  // costate of x+.  f is the solve's own dydt.
  auto lsAdjF = [&](double t, const double *x, double *f) {
    std::vector<double> a(eff, 0.0), r(eff, 0.0);
    for (int i = 0; i < nBase; ++i) a[i] = x[i];
    int neq[2] = {eff, cSub};
    c_dydt(neq, t, a.data(), r.data());
    for (int i = 0; i < nBase; ++i) f[i] = r[i];
  };
  // g = g'(x-) f(x-) - f(x+) for the event E at time t; false when its states are not known
  auto lsAdjLagG = [&](double t, const lsAdjEv &E, double *g) {
    if ((int)E.xm.size() != nBase || (int)E.xp.size() != nBase) return false;
    std::vector<double> fm(nBase), fp(nBase);
    lsAdjF(t, E.xm.data(), fm.data()); lsAdjF(t, E.xp.data(), fp.data());
    if (E.type == 5) fm[E.cmt] = 0.0;
    else if (E.type == 6) fm[E.cmt] *= E.factor;
    for (int i = 0; i < nBase; ++i) g[i] = fm[i] - fp[i];
    return true;
  };
  auto lsAdjLagMu = [&](const lsAdjEv &E, const double *lh, double t, const double *w, double *m) {
    const double *dlag = &lh[op->adjDlagOff];
    std::vector<double> g(nBase);
    if (!lsAdjLagG(t, E, g.data())) return;
    double sc = 0; for (int i = 0; i < nBase; ++i) sc += w[i] * g[i];
    for (int p = 0; p < np; ++p) m[p] += sc * dlag[E.cmt * np + p];
  };
  // x- of the event E given x+ (in place) when nothing better is known; a replace leaves 0
  auto lsAdjUndo = [&](const lsAdjEv &E, double *x) {
    if (E.cmt < 0 || E.cmt >= nBase) return;
    if (E.type == 0) x[E.cmt] -= E.amtF;
    else if (E.type == 5) x[E.cmt] = 0.0;
    else if (E.type == 6) x[E.cmt] = E.pre;
  };
  // The base state before / after each event of one time (for the lag term).  preState is the
  // state before the first event (the end of the last step), when the solve has one: the
  // events are replayed forward from it, so a replace, which loses the state it overwrote, is
  // exact.  Without it (or when the replay does not end at y, or a reset / ss = 1 dose is among
  // the events) the states are walked back from y, where a replace leaves 0 behind.
  auto lsAdjEvStates = [&](std::vector<lsAdjEv> &evs, const double *y, const double *preState) {
    std::vector<double> x(nBase);
    bool ok = preState != NULL;
    for (size_t k = 0; ok && k < evs.size(); ++k) ok = evs[k].type != 3 && evs[k].type != 8;
    if (ok) {
      for (int i = 0; i < nBase; ++i) x[i] = preState[i];
      for (size_t k = 0; k < evs.size(); ++k) {
        lsAdjEv &E = evs[k];
        rxAdjAssign(E.xm, x.data(), x.data() + nBase);
        if (E.type == 0) x[E.cmt] += E.amtF;
        else if (E.type == 5) x[E.cmt] = E.amtF;
        else if (E.type == 6) { E.pre = x[E.cmt]; x[E.cmt] *= E.factor; }
        rxAdjAssign(E.xp, x.data(), x.data() + nBase);
      }
      for (int i = 0; ok && i < nBase; ++i) ok = fabs(x[i] - y[i]) <= 1e-6 * (1.0 + fabs(y[i]));
    }
    if (ok) return;
    for (int i = 0; i < nBase; ++i) x[i] = y[i];
    for (size_t k = evs.size(); k-- > 0;) {
      lsAdjEv &E = evs[k];
      if (E.type == 3 || E.type == 8) break;
      rxAdjAssign(E.xp, x.data(), x.data() + nBase);
      lsAdjUndo(E, x.data());
      rxAdjAssign(E.xm, x.data(), x.data() + nBase);
    }
  };
  // The events at time t among the first `upTo` records, in the order the
  // forward solve applied them; y is the state at t, for a dose's F*amt.
  // Additive boluses (dPhi/dy=I) carry only their F/alag duals.
  // the subject's first record (newind == 1): slot 0, or 1 after the evid 9 start
  int _first = (rxNewindFirst(ind) == 2);
  // the state at the end of the step before index `nStepBefore`, when that step ends at time t
  // (the state the events at t act on)
  auto preAt = [&](double t, size_t nStepBefore) -> const double * {
    if (nStepBefore == 0 || nStepBefore > lsAdjSteps.size()) return NULL;
    const lsAdjStep &st = lsAdjSteps[nStepBefore - 1];
    return fabs(st.tn - t) <= 1e-8 * std::max(1.0, fabs(t)) ? st.y.data() : NULL;
  };
  auto lsEventsAt = [&](double t, int upTo, const double *y, const double *preState) {
    std::vector<lsAdjEv> evs;
    std::vector<double> _y(eff, 0.0);
    for (int c = 0; c < nBase; ++c) _y[c] = y[c];
    for (int i = 0; i < upTo; ++i) {
      int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev)) continue;
      if (fabs(ind->timeThread[ind->ix[i]] - t) > 1e-8) continue;
      if (ev == 3) { evs.push_back({3, -1, 1.0, 0.0, 0.0}); continue; }
      if (!isDose(ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_cmt < 0 || _cmt >= nBase) continue;
      if (_whI == 0 && _wh0 == EVID0_PHANTOM) continue;   // a phantom dose is not applied
      // an ss = 1 dose (a bolus, or an infusion's start, not its stop) replaces
      // the state with Y_ss(p)
      if ((_wh0 == EVID0_SS || _wh0 == EVID0_SSINF) && (_whI == 0 || getDose(ind, ind->ix[i]) > 0)) {
        evs.push_back({8, _cmt, 1.0, 0.0, 0.0});
        continue;
      }
      if (_wh0 == EVID0_SS || _wh0 == EVID0_SSINF) continue;
      if (_whI == 0) {
        double amt = getDose(ind, ind->ix[i]);
        int ni = 2 - (i == _first);
        evs.push_back({0, _cmt, 1.0, amt, lsAdjDoseAmtF(ind, ni, _cmt, amt, t, _y.data()), ni});
      } else if (_whI == EVIDF_REPLACE) {
        double raw = getDose(ind, ind->ix[i]);
        evs.push_back({5, _cmt, 0.0, raw, getAmt(ind, ind->id, _cmt, raw, t, _y.data())});
      } else if (_whI == EVIDF_MULT) {
        double raw = getDose(ind, ind->ix[i]);
        evs.push_back({6, _cmt, getAmt(ind, ind->id, _cmt, raw, t, _y.data()), raw, 0.0});
      }
      // (modeled rate/dur infusion on/off open a segment but are not a state jump;
      //  their dR/dp dual is reconstructed as windows below, not here.)
    }
    rxAdjJumpPre(evs, y, nBase);
    if (op->adjDlagOff >= 0) lsAdjEvStates(evs, y, preState);
    return evs;
  };
  // A replace (5) or multiply (6) transpose: its value v = F*amt adds
  // mu += lam[c] * dv/dp (amt*dF/dp, times the pre-event y[c] for a multiply),
  // then lam[c] := 0 or *= F*amt.  lhs holds calc_lhs at the event's time.
  auto lsAdjJumpDf = [&](const lsAdjEv &E, const double *lh, double *w, double *m) {
    int c = E.cmt;
    if (op->adjDfOff >= 0) {
      const double *dF = &lh[op->adjDfOff];
      double sc = (E.type == 6 ? E.pre : 1.0) * E.amt * w[c];
      for (int p = 0; p < np; ++p) m[p] += sc * dF[c * np + p];
    }
    if (E.type == 5) w[c] = 0.0;
    else w[c] *= E.factor;
  };
  // the events at each segment's start time (seg 0 included, for a modeled-F/lag
  // dose or a jump at t0)
  for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg)
    lsAdjSegs[sg].ev = lsEventsAt(lsAdjSegs[sg].t0, ind->n_all_times, lsAdjSegs[sg].y0.data(), preAt(lsAdjSegs[sg].t0, lsAdjSegs[sg].stepBegin));

  // An infusion start/stop opening a segment changes the rate into its cmt by the
  // jump in InfusionRate across the segment boundary.  A modeled alag() moves that
  // time; a modeled F scales a fixed-dur rate (forcing rawRate*dF over the window) or
  // stretches a fixed-rate window (amtRaw*dF at its off boundary).
  if (op->adjDlagOff >= 0 || op->adjDfOff >= 0) {
    // open fixed windows: cmt, start key, first segment, raw rate, fixed dur or rate
    struct lsFxWin { int cmt, key; size_t seg; double raw; bool isDur; };
    std::vector<lsFxWin> fxOpen;
    for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg) {
      lsAdjSeg &Sg = lsAdjSegs[sg];
      if ((int)Sg.infRate.size() != nBase) continue;
      for (int i = 0; i < ind->n_all_times; ++i) {
        if (fabs(ind->timeThread[ind->ix[i]] - Sg.t0) > 1e-8) continue;
        int ev = getEvid(ind, ind->ix[i]);
        int c = rk4sInfusionEventCmt(ev, nBase, true);
        if (c < 0) continue;
        double prev = (sg > 0 && (int)lsAdjSegs[sg - 1].infRate.size() == nBase) ? lsAdjSegs[sg - 1].infRate[c] : 0.0;
        double dR = Sg.infRate[c] - prev;
        int _wh, _c, _wh100, _whI, _wh0; getWh(ev, &_wh, &_c, &_wh100, &_whI, &_wh0);
        if (op->adjDlagOff >= 0 && _wh0 == EVID0_REGULAR && dR != 0.0) {
          if (Sg.lagRate.empty()) rxAdjAssign(Sg.lagRate, nBase, 0.0);
          Sg.lagRate[c] = dR;
        }
        if (op->adjDfOff < 0 || (_whI != EVIDF_INF_RATE && _whI != EVIDF_INF_DUR)) continue;
        std::vector<double> _y(eff, 0.0);
        for (int b = 0; b < nBase; ++b) _y[b] = Sg.y0[b];
        double f = getAmt(ind, ind->id, c, 1.0, Sg.t0, _y.data());
        if (f == 0.0) continue;
        double raw = getDose(ind, ind->ix[i]);   // the record's raw rate (negative at a stop)
        int key = rk4sInfusionStartKey(ind, ind->ix[i]);
        if (raw > 0.0) { fxOpen.push_back({c, key, sg, raw, _whI == EVIDF_INF_DUR}); continue; }
        // the window this stop closes: its own start, else the most recent one
        int wi = -1;
        for (size_t w = fxOpen.size(); w-- > 0;) {
          if (fxOpen[w].cmt != c) continue;
          if (key >= 0 && fxOpen[w].key == key) { wi = (int)w; break; }
          if (wi < 0) wi = (int)w;
        }
        if (wi < 0) continue;
        const lsFxWin W = fxOpen[wi];
        fxOpen.erase(fxOpen.begin() + wi);
        if (_whI == EVIDF_INF_DUR) {
          for (size_t s2 = W.seg; s2 < sg; ++s2) lsAdjAddW(lsAdjSegs[s2].infDfMult, nBase, c, W.raw);
        } else {
          lsAdjAddW(Sg.offDfFac, nBase, c, W.raw * (Sg.t0 - lsAdjSegs[W.seg].t0) / f);
        }
      }
    }
    // a fixed-dur window still open when the solve ends (its stop lies past the
    // last record solved) forces every remaining segment
    for (size_t w = 0; w < fxOpen.size(); ++w)
      if (fxOpen[w].isDur)
        for (size_t s2 = fxOpen[w].seg; s2 < lsAdjSegs.size(); ++s2) lsAdjAddW(lsAdjSegs[s2].infDfMult, nBase, fxOpen[w].cmt, fxOpen[w].raw);
  }

  // Reconstruct modeled rate()/dur() infusion windows for the dR/dp dual: pair each
  // ON event with its matching OFF and derive R = F*amt/(t_off-t_on).  Segments in
  // [t_on,t_off) get the in-window forcing; the segment at t_off gets the off-
  // boundary transversality.  durMult = 1 for rate(), F*amt for dur().  A modeled F
  // adds amtRaw/dur*dF to the dur() forcing and amtRaw*dF at the rate() off boundary
  // (t_off = t_on + F*amt/rate).
  bool hasInfusion = false;
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, ind->ix[i]);
    if (isObs(ev) || !isDose(ev)) continue;
    int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
    if (_whI == EVIDF_INF_RATE || _whI == EVIDF_INF_DUR ||
        _whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON ||
        _whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) hasInfusion = true;
    if ((_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) && _cmt >= 0 && _cmt < nBase && op->adjDrateOff >= 0) {
      double tOn = ind->timeThread[ind->ix[i]];
      double amtRaw = getDose(ind, ind->ix[i]);
      bool isDur = (_whI == EVIDF_MODEL_DUR_ON);
      // its OFF event: the record right after the start (as the forward solve pairs
      // them), else the next off time > tOn into the same cmt
      double tOff = R_PosInf;
      int ixOff = ind->ix[i] + 1;
      if (ixOff < ind->n_all_times) {
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(getEvid(ind, ixOff), &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) tOff = ind->timeThread[ixOff];
      }
      for (int j = 0; !R_FINITE(tOff) && j < ind->n_all_times; ++j) {
        int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) {
          double te = ind->timeThread[ind->ix[j]]; if (te > tOn + 1e-9) tOff = te;
        }
      }
      if (!R_FINITE(tOff) || tOff - tOn < 1e-12) continue;
      std::vector<double> _y(eff, 0.0);             // F evaluated at the window's start state
      for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg)
        if (fabs(lsAdjSegs[sg].t0 - tOn) < 1e-8) { for (int c = 0; c < nBase; ++c) _y[c] = lsAdjSegs[sg].y0[c]; break; }
      double amt = getAmt(ind, ind->id, _cmt, amtRaw, tOn, _y.data());
      double R = amt / (tOff - tOn);
      double durMult = isDur ? amt : 1.0;
      for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg) {
        double t0s = lsAdjSegs[sg].t0;
        if (t0s >= tOn - 1e-8 && t0s < tOff - 1e-8) {
          lsAdjAddW(lsAdjSegs[sg].infDurMult, nBase, _cmt, durMult);
          if (isDur) lsAdjAddW(lsAdjSegs[sg].infDfMult, nBase, _cmt, amtRaw / (tOff - tOn));
        } else if (fabs(t0s - tOff) < 1e-8) {
          lsAdjAddW(lsAdjSegs[sg].offFac, nBase, _cmt, -(amt / R) * durMult);
          if (!isDur) lsAdjAddW(lsAdjSegs[sg].offDfFac, nBase, _cmt, amtRaw);
        }
      }
    }
  }

  std::vector<double> A(eff, 0.0);
  std::vector<double> lamFlat, adjPred, adjAcor, w, Pmat;
  std::vector<int> piv;
  int maxRows = 2;
  for (size_t s = 0; s < nStep; ++s) maxRows = std::max(maxRows, std::max(lsAdjSteps[s].nq, lsAdjSteps[s].nqNext) + 1);
  lamFlat.assign((size_t)(maxRows + 2) * nBase, 0.0); // costate rows 1..maxRows (1-based)
  adjPred.assign((size_t)(maxRows + 2) * nBase, 0.0);
  adjAcor.assign(nBase, 0.0);
  std::vector<double> acorExtra(nBase, 0.0);
  w.assign(nBase, 0.0);
  Pmat.assign((size_t)nBase * nBase, 0.0);
  piv.assign(nBase, 0);
  std::vector<double> mu(np, 0.0);
  double *lhs = ind->lhs;

  // recorded steps whose transpose amplifies a mode without bound (see lsAdjStepRho):
  // solve the subject with dop853s (rk4s.cpp) instead
  {
    std::vector<double> grow(nBase, 0.0);
    bool unstable = false;
    for (size_t n = 0; n < nStep && !unstable; ++n) {
      const lsAdjStep &st = lsAdjSteps[n];
      const double a = lsAdjStabLimit(st.nq, st.el);
      if (!R_FINITE(a)) continue;
      const double *fx, *fp;
      lsAdjEval(cSub, st.tn, st.y.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx, &fp);
      for (int c = 0; c < nBase && !unstable; ++c) {
        const double x = st.h * fx[c * nBase + c];
        if (x < -a) { grow[c] += log(lsAdjStepRho(st.nq, st.el, x, 10)); unstable = grow[c] > log(lsAdjGrowMax); }
      }
    }
    if (unstable) {
      rx_solving_options opS = *op;
      opS.stiff = 200;   // dop853s
      int neqS[2] = {op->neq, 0};
      ind_rk4s_0(rx, &opS, cSub, neqS, c_dydt, u_inis);
      ind->op = op;      // (iniSubject pointed it at the local copy)
#pragma omp atomic
      lsAdjFallback_global++;   // warned after the solve
      // the solve flags it set on the copy belong to the solve
      if (opS.badSolve) {
#pragma omp atomic write
        op->badSolve = 1;
      }
      if (opS.naTimeInputWarn) {
#pragma omp atomic write
        op->naTimeInputWarn = 1;
      }
      return;
    }
  }

  // Transpose one recorded step n in place on lamFlat (TRANSITION^T -> STEP^T ->
  // BRIDGE^T), accumulating the parameter quadrature into mu.  hPrevEnd for the
  // rejection bridge is segment-aware: a segment's first step bridges from its
  // own init h0, not the previous segment's last step.
  // step n's linearization (J, F_p at its converged state in lhs) and the factored (I - h el1 J): what
  // every cover set's transpose of the step shares
  const double *fx = NULL, *fp = NULL;
  auto stepPrep = [&](size_t n) {
    const lsAdjStep &st = lsAdjSteps[n];
    lsAdjEval(cSub, st.tn, st.y.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx, &fp);
    for (int a = 0; a < nBase; ++a) for (int b = 0; b < nBase; ++b) Pmat[(size_t)a * nBase + b] = (a == b ? 1.0 : 0.0) - st.h * st.el[1] * fx[a * nBase + b];
    if (nBase > 0) luFactor(Pmat.data(), nBase, piv.data());
  };
  // transpose of the prepared step n on the Nordsieck costate lamFlat, its parameter quadrature into mu
  auto stepApply = [&](size_t n, std::vector<double> &lamFlat, std::vector<double> &mu) {
    const lsAdjStep &st = lsAdjSteps[n];
    int nq = st.nq; double h = st.h;
    // TRANSITION^T: scaleh^T then order^T
    std::fill(acorExtra.begin(), acorExtra.end(), 0.0);
    { int nqF = st.nqNext; double rp = 1.0;
      for (int j = 1; j <= nqF + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= st.rh; }
      if (st.dOrder == 1) { double *top = &lamFlat[(size_t)(nq + 2) * nBase]; for (int c = 0; c < nBase; ++c) { acorExtra[c] += st.rInc * top[c]; top[c] = 0.0; } }
      else if (st.dOrder == -1) { double *drop = &lamFlat[(size_t)(nq + 1) * nBase]; for (int c = 0; c < nBase; ++c) drop[c] = 0.0; }
    }
    // STEP^T: UPDATE^T -> CORRECT^T -> PREDICT^T
    for (int c = 0; c < nBase; ++c) adjAcor[c] = acorExtra[c];
    for (int j = 1; j <= nq + 1; ++j) { const double *lamj = &lamFlat[(size_t)j * nBase]; double *pj = &adjPred[(size_t)j * nBase]; double ej = st.el[j]; for (int c = 0; c < nBase; ++c) { pj[c] = lamj[c]; adjAcor[c] += ej * lamj[c]; } }
    for (int c = 0; c < nBase; ++c) w[c] = adjAcor[c];
    if (nBase > 0) luSolveT(Pmat.data(), nBase, piv.data(), w.data());
    double *p1 = &adjPred[(size_t)1 * nBase]; double *p2 = &adjPred[(size_t)2 * nBase];
    for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx[a * nBase + b] * w[a]; p1[b] += h * s; }
    for (int c = 0; c < nBase; ++c) p2[c] += -w[c];
    for (int p = 0; p < np; ++p) { double s = 0; for (int a = 0; a < nBase; ++a) s += fp[a * np + p] * w[a]; mu[p] += h * s; }
    // modeled rate()/dur() in-window forcing: inside the infusion the RHS gains +R, so
    // F_p[cmt] gains durMult*dR/dp -> mu += h*durMult*dR/dp[cmt]*w[cmt] (lhs holds the
    // calc_lhs at this step's y, incl. the rx__adjDrate block).
    { const lsAdjSeg &Sw = lsAdjSegs[st.seg];
      if (op->adjDrateOff >= 0 && !Sw.infDurMult.empty()) { const double *dR = &lhs[op->adjDrateOff];
        for (int ic = 0; ic < nBase; ++ic) { double dm = Sw.infDurMult[ic]; if (dm == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += h * dm * dR[ic * np + p] * w[ic]; } }
      if (op->adjDfOff >= 0 && !Sw.infDfMult.empty()) { const double *dF = &lhs[op->adjDfOff];
        for (int ic = 0; ic < nBase; ++ic) { double dfm = Sw.infDfMult[ic]; if (dfm == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += h * dfm * dF[ic * np + p] * w[ic]; } } }
    for (int j = 1; j <= nq; ++j) for (int i1 = nq; i1 >= j; --i1) { double *dst = &adjPred[(size_t)(i1 + 1) * nBase]; const double *src = &adjPred[(size_t)i1 * nBase]; for (int c = 0; c < nBase; ++c) dst[c] += src[c]; }
    std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
    for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; const double *pj = &adjPred[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] = pj[c]; }
    // BRIDGE^T (segment-aware)
    double hPrevEnd = (n == lsAdjSegs[st.seg].stepBegin) ? lsAdjSegs[st.seg].h0 : lsAdjSteps[n - 1].hNext;
    double rhB = h / hPrevEnd;
    if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= rhB; } }
  };
  auto stepTransposeN = [&](size_t n) { stepPrep(n); stepApply(n, lamFlat, mu); };
  // bracketing step in segment seg for time t: first step with tn >= t (clamp).
  auto bracketStep = [&](int seg, double t) -> size_t {
    size_t b = lsAdjSegs[seg].stepBegin, e = lsAdjSegs[seg].stepEnd, S = b;
    while (S < e && lsAdjSteps[S].tn < t - 1e-9) ++S;
    if (S >= e) S = e - 1;
    return S;
  };
  // seed costate at (step S, time t) by intdy^T with weight wSeed (state covector).
  auto seedCostate = [&](size_t S, double t, const std::vector<double> &wSeed, std::vector<double> &lamFlat) {   // added to lamFlat
    int nqSeed = lsAdjSteps[S].nqNext;
    double sS = (t - lsAdjSteps[S].tn) / lsAdjSteps[S].hNext;
    double sp = 1.0;
    for (int j = 0; j <= nqSeed; ++j) { double *lamj = &lamFlat[(size_t)(j + 1) * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] += sp * wSeed[c]; sp *= sS; }
  };

  // Backward sweep of one costate seed at (segIdx, time, wSeed) to t0, into mu.
  // Segments join at an event with an exact dual; the re-init yh0=[y0, h0*f(y0)]
  // couples rows 1 and 2, so the costate handed back is lam0[1] + h0*J(y0)^T*lam0[2]
  // (then the event jump's dPhi/dy^T).
  std::vector<double> wSeed(nBase);
  rxAdjVec dF1;                                     // first-record bolus dF/dp (newind = 1)
  rxAdjVec dx0V;                                   // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, lsAdjSegs[0].t0, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  // ss=1 steady-state IC term (built below, before any sweep runs)
  rk4sSsIc lsIc; bool lsMono = false; rk4s_rec lsSsRec;
  // continuous-infusion steady state: dY_ss/dp = -J^{-1} df/dp at Y_ss
  bool ssCont = false; std::vector<double> ssFXc, ssFP; std::vector<int> ssPiv;
  // lam^T dY_ss/dp of the subject's ss=1 steady state
  auto applySsIc = [&](std::vector<double> &lam, std::vector<double> &muA) {
    if (ssCont) {
      std::vector<double> w(lam.begin(), lam.begin() + nBase);   // w = J^{-T} lam
      luSolveT(ssFXc.data(), nBase, ssPiv.data(), w.data());
      for (int p = 0; p < np; ++p) { double v = 0; for (int j = 0; j < nBase; ++j) v += w[j] * ssFP[j * np + p]; muA[p] -= v; }
    }
    if (lsMono) lsIc.applyWindowIC(lam, muA);   // bolus / periodic-infusion monodromy
  };
  // The segment's head, after its steps are transposed: lamFlat -> the costate wSeed of its start state
  // and the events there.
  auto segHead = [&](int seg, std::vector<double> &lamFlat, std::vector<double> &wSeed, std::vector<double> &mu) {
      const lsAdjSeg &Sg = lsAdjSegs[seg];
      // lamFlat is now the costate of the segment's initial Nordsieck [y0, h0*f(y0)].
      const double *fx0, *fp0;
      const double *dFb = lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1);
      lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      const double *lam1 = &lamFlat[(size_t)1 * nBase];
      const double *lam2 = &lamFlat[(size_t)2 * nBase];
      // init quadrature: mu += h0 * lam2^T Fp(t0,y0)
      for (int p = 0; p < np; ++p) { double s = 0; for (int c = 0; c < nBase; ++c) s += fp0[c * np + p] * lam2[c]; mu[p] += Sg.h0 * s; }
      // costate of y0 (pre-Nordsieck-init): lam_y0 = lam1 + h0*J0^T lam2.
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx0[a * nBase + b] * lam2[a]; wSeed[b] = lam1[b] + Sg.h0 * s; }
      // modeled rate()/dur() OFF-boundary transversality: the off time t_on+amt/R shifts
      // with R -> mu += (-amt/R*durMult)*dR/dp[cmt]*lam_cmt(t_off).  (lhs holds calc_lhs
      // at this off segment's (t0,y0); lam_cmt(t_off) = lam_y0[cmt].)
      if (op->adjDrateOff >= 0 && !Sg.offFac.empty()) { const double *dR = &lhs[op->adjDrateOff];
        for (int oc = 0; oc < nBase; ++oc) { if (Sg.offFac[oc] == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += Sg.offFac[oc] * dR[oc * np + p] * wSeed[oc]; } }
      if (op->adjDfOff >= 0 && !Sg.offDfFac.empty()) { const double *dF = &lhs[op->adjDfOff];
        for (int oc = 0; oc < nBase; ++oc) { if (Sg.offDfFac[oc] == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += Sg.offDfFac[oc] * dF[oc * np + p] * wSeed[oc]; } }
      if (op->adjDlagOff >= 0 && !Sg.lagRate.empty()) { const double *dlag = &lhs[op->adjDlagOff];
        for (int c = 0; c < nBase; ++c) if (Sg.lagRate[c] != 0.0)
          for (int p = 0; p < np; ++p) mu[p] += -Sg.lagRate[c] * dlag[c * np + p] * wSeed[c]; }
      // The events at this segment's start, last first.  A dose adds its explicit-
      // parameter quadrature with the costate of its post-dose state (modeled F ->
      // mu += amt*dF/dp*lam[c]; alag -> mu += -F*amt*dlag/dp*(lam^T F_X[:,c])); a jump
      // maps the costate back through dPhi/dy^T (reset 0, replace[c] 0, multiply[c]
      // *factor).  A reset or an ss = 1 dose replaces the whole state, so the events
      // recorded before it do not reach later observations and the sweep stops
      // there.  At the window start the caller adds the ss=1 and initial-condition
      // terms with the costate left here.
      for (size_t k = Sg.ev.size(); k-- > 0;) {
        const lsAdjEv &E = Sg.ev[k];
        if (E.type == 0) {
          int c = E.cmt;
          if (op->adjDfOff >= 0) { const double *dF = E.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += E.amt * dF[c * np + p] * wSeed[c]; }
          if (op->adjDlagOff >= 0) lsAdjLagMu(E, lhs, Sg.t0, wSeed.data(), mu.data());
        } else if (E.type == 3) {             // reset restores the initial conditions
          if (seg > 0) {
            rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np);
            for (int b = 0; b < nBase; ++b) wSeed[b] = 0.0;
          }
          break;
        } else if (E.type == 8) {             // ss=1: the state becomes Y_ss(p)
          if (seg > 0) {
            applySsIc(wSeed, mu);
            for (int b = 0; b < nBase; ++b) wSeed[b] = 0.0;
          }
          break;
        } else if (E.type == 5 || E.type == 6) {   // value F*amt: mu += dvalue/dp*lam[c]
          if (op->adjDlagOff >= 0) lsAdjLagMu(E, lhs, Sg.t0, wSeed.data(), mu.data());   // w of x+, before the jump
          lsAdjJumpDf(E, lhs, wSeed.data(), mu.data());
        }
      }
  };
  auto sweepToStart = [&](int segIdx, double time) {
    for (int seg = segIdx; ; --seg) {
      size_t Sb = bracketStep(seg, time);
      std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
      seedCostate(Sb, time, wSeed, lamFlat);
      for (long n = (long)Sb; n >= (long)lsAdjSegs[seg].stepBegin; --n) stepTransposeN((size_t)n);
      segHead(seg, lamFlat, wSeed, mu);
      if (seg == 0) break;
      time = lsAdjSegs[seg].t0;
    }
  };

  // The segment the ss=1 steady state opened: 0 when it starts the window; an
  // interior one (any ss=1 kind) replaces the state there with Y_ss(p).
  int lsSsSeg = -1;
  if (_lsSsKind != 0)
    for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg)
      if (fabs(lsAdjSegs[sg].t0 - _lsSsT) < 1e-8) { lsSsSeg = (int)sg; break; }
  bool ssAtStart = (lsSsSeg == 0);
  // The steady state's starting state: the state right after the (last) ss dose,
  // before later same-time events; the snapshot needs an ss segment, or (an ss
  // dose at the last record time, after which no segment opens) an observation
  // there.  All stay put through the sweep, so this points at nBase values.
  const double *ssY0 = NULL;
  bool ssAtLast = false;
  if (lsSsSeg >= 0) {
    ssY0 = lsAdjSegs[lsSsSeg].y0.data();
  } else if (_lsSsKind != 0 && _lsSsT > lsAdjSegs.back().t0 + 1e-9) {
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (!isObs(getEvid(ind, ind->ix[i])) || fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;
      ssY0 = getSolve(i);
      ssAtLast = true;
      break;
    }
  }
  if (ssY0 != NULL && (int)_lsSsY.size() >= nBase) ssY0 = _lsSsY.data();
  if (lsSsSeg > 0) {
    std::vector<lsAdjEv> &E = lsAdjSegs[lsSsSeg].ev;
    bool has8 = false;
    for (size_t k = 0; k < E.size(); ++k) has8 = has8 || E[k].type == 8;
    if (!has8) E.insert(E.begin(), lsAdjEv{8, -1, 1.0, 0.0, 0.0});
  }
  // An ss = 1 fixed infusion longer than ii: the infusions of the n earlier
  // periods are still running at the ss time and end at t_ss + offTime + (k-1)*ii,
  // by pushed stops that are not event-table records.  Each carries the dF dual
  // of a fixed window: a fixed dur's forcing until its end, or a fixed rate's
  // off-boundary term (its end moves with F).
  if (lsSsSeg >= 0 && _lsSsKind == 1 && _lsSsFixed != 0 && op->adjDfOff >= 0 && _lsSsRate2 > 0.0 &&
      _lsSsRate > _lsSsRate2 && _lsSsCmt >= 0 && _lsSsCmt < nBase) {
    int c = _lsSsCmt;
    double r1 = _lsSsRate - _lsSsRate2, ii = _lsSsDur + _lsSsDur2;
    int n = (int)floor(_lsSsRate2 / r1 + 0.5);
    double full = _lsSsDur + n * ii;
    std::vector<double> _y(eff, 0.0);
    for (int b = 0; b < nBase; ++b) _y[b] = lsAdjSegs[lsSsSeg].y0[b];
    double f = getAmt(ind, ind->id, c, 1.0, _lsSsT, _y.data());
    if (f != 0.0)
      for (int k = 1; k <= n; ++k) {
        double tEnd = _lsSsT + _lsSsDur + (k - 1) * ii;
        for (size_t sg = (size_t)lsSsSeg; sg < lsAdjSegs.size(); ++sg) {
          if (lsAdjSegs[sg].t0 >= tEnd - 1e-8) {
            if (_lsSsFixed == 1 && fabs(lsAdjSegs[sg].t0 - tEnd) < 1e-8)
              lsAdjAddW(lsAdjSegs[sg].offDfFac, nBase, c, r1 * full / f);
            break;
          }
          if (_lsSsFixed == 2) lsAdjAddW(lsAdjSegs[sg].infDfMult, nBase, c, r1 / f);
        }
      }
  }
  // Continuous-infusion steady state (kind 2): that segment's y0 is the constant
  // Y_ss with dY_ss/dp = -J^{-1} df/dp, so its contribution per observation is
  // -(J^{-T} lam)^T df/dp.
  ssCont = (_lsSsKind == 2) && ssY0 != NULL && nBase > 0;
  if (ssCont) {
    const double *fx0, *fp0;
    lsAdjEval(cSub, _lsSsT, ssY0, nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    ssFXc.assign(fx0, fx0 + (size_t)nBase * nBase);
    ssFP.assign(fp0, fp0 + (size_t)nBase * np);
    ssPiv.resize(nBase);
    if (!luFactor(ssFXc.data(), nBase, ssPiv.data())) ssCont = false;   // singular J
  }

  // ss==1 bolus / fixed-rate finite infusion: the missing IC is the monodromy
  // fixed point S_ss = (I-M)^{-1}B of one steady-state period.  Re-record that
  // period from y0 with a dop853 tableau and reuse the shared rk4sSsIc series.
  if (!ssCont && ssY0 != NULL && op->adjoint && fxOff >= 0 && nBase > 0 && _lsSsKind == 1) {
    int neqOde = op->neq - op->numLin - op->numLinSens - op->numLinCarry;
    int neq2[2]; neq2[0] = eff; neq2[1] = cSub;
    rksTableau Tss = rksGetTableau(200);            // dop853 explicit tableau
    std::vector<double> y0(ssY0, ssY0 + nBase), ssScr;
    y0.resize(eff, 0.0);
    bool recorded = false; size_t lsSsOnSteps = 0;
    lsSsRec.ni = _lsSsNi; lsSsRec.ssT = _lsSsT; lsSsRec.ssIdx = _lsSsIdx;   // the ss solve's newind and clock
    rk4sNewindScope _ni(ind, lsSsRec);
    if (_lsSsBolusIi > 0.0) {                        // bolus: flow from peak over ii
      rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), 0.0, _lsSsBolusIi, &lsSsRec, ssScr);
      recorded = true;
    } else {                                         // periodic/large-dur infusion: two-phase from trough
      double savedR = ind->InfusionRate[_lsSsCmt], t = 0.0;
      if (_lsSsDur > 0.0) { ind->InfusionRate[_lsSsCmt] = _lsSsRate;
        rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), t, t + _lsSsDur, &lsSsRec, ssScr); t += _lsSsDur; }
      lsSsOnSteps = lsSsRec.nStep();
      if (_lsSsDur2 > 0.0) { ind->InfusionRate[_lsSsCmt] = _lsSsRate2;
        rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), t, t + _lsSsDur2, &lsSsRec, ssScr); }
      ind->InfusionRate[_lsSsCmt] = savedR;
      recorded = true;
    }
    if (recorded && lsSsRec.nStep() > 0) {
      std::vector<double> Asc(eff, 0.0);
      lsIc.build(cSub, ind, op, lsSsRec, fxOff, fpOff, eff, Asc,
                 &lsSsRec, NULL, NULL, NULL, NULL, NULL, NULL, NULL, Tss, nBase, np, 0);
      lsMono = lsIc.haveMono;
      // a fixed-rate/duration ss infusion with a modeled F: the period's dF terms
      if (lsMono && _lsSsBolusIi <= 0.0 && _lsSsFixed != 0) {
        rk4s_ss1Ev E; E.inf = true; E.infCmt = _lsSsCmt; E.onSteps = lsSsOnSteps;
        E.fixed = _lsSsFixed; E.fixW = _lsSsFixW; E.fixW2 = _lsSsFixW2;
        lsIc.haveWsFC = lsIc.makeForce(cSub, ind, op, lsSsRec, E, Asc, lsIc.wsFC, false);
      }
      // an ss bolus's bioavailability enters every period's dose (no separate
      // dose term here, so from the first)
      // (the last ss bolus at that time sets the steady state)
      if (lsMono && _lsSsBolusIi > 0.0) {
        int ssBCmt = -1; double ssBAmt = 0.0;
        for (int i = 0; i < ind->n_all_times; ++i) {
          int ev = getEvid(ind, ind->ix[i]);
          if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;
          int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_wh0 != EVID0_SS && _wh0 != EVID0_SSINF) continue;
          if (_whI == 0 && _cmt >= 0 && _cmt < nBase) { ssBCmt = _cmt; ssBAmt = getDose(ind, ind->ix[i]); }
          else if (_whI != 0 && getDose(ind, ind->ix[i]) > 0) ssBCmt = -1;   // a later ss infusion start
        }
        if (ssBCmt >= 0) {
          lsIc.loadDF(cSub, ind, op, _lsSsT, ssY0, Asc);
          if (!lsIc.dFv.empty()) { lsIc.fFrom = 0; lsIc.wsFCmt = ssBCmt; lsIc.wsFAmt = ssBAmt; }
        }
      }
    }
  }

  // An observation record's place in the sweep: its segment, and the events at its time that no
  // segment start carries (evAt).
  struct lsObs { int seg; double t; std::vector<lsAdjEv> evAt; };
  auto obsAt = [&](int i, double ti, const double *out) {
    lsObs O{0, ti, {}};
    for (int sgi = (int)lsAdjSegs.size() - 1; sgi >= 0; --sgi) { if (lsAdjSegs[sgi].t0 <= ti + 1e-9) { O.seg = sgi; break; } }
    // No segment opens after the events at the last record time, so an observation there
    // transposes the events recorded before it itself.
    if (lsAdjSegs[O.seg].t0 < ti - 1e-9) {
      O.evAt = lsEventsAt(ti, i, out, preAt(ti, lsAdjSteps.size()));
      bool has8 = false;
      for (size_t k = 0; k < O.evAt.size(); ++k) has8 = has8 || O.evAt[k].type == 8;
      if (ssAtLast && !has8 && fabs(ti - _lsSsT) < 1e-8) O.evAt.insert(O.evAt.begin(), lsAdjEv{8, -1, 1.0, 0.0, 0.0});
    }
    return O;
  };
  // A reset recorded before this observation but after its segment opened means liblsoda took no
  // step since the reset (e.g. an all-zero state): the observation reads the initial condition.
  auto atReset = [&](const lsObs &O, double tReset) { return tReset > lsAdjSegs[O.seg].t0 + 1e-9 && tReset < O.t - 1e-9; };
  // The covector wSeed (mu accumulates) through the events at the observation's time; false when
  // the sweep ends there (a reset or ss=1 dose at ti: its IC term was added).
  auto obsJump = [&](const lsObs &O, const double *out, std::vector<double> &wSeed, std::vector<double> &mu) {
    const double ti = O.t;
    const double *fxT, *fpT;
    if (O.evAt.empty()) return true;
    lsAdjEval(cSub, ti, out, nBase, eff, fxOff, fpOff, A.data(), lhs, &fxT, &fpT);
    for (size_t e = O.evAt.size(); e-- > 0;) {
      const lsAdjEv &E = O.evAt[e];
      if (E.type == 0) {
        int c = E.cmt;
        if (op->adjDfOff >= 0) { const double *dF = &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += E.amt * dF[c * np + p] * wSeed[c]; }
        if (op->adjDlagOff >= 0) lsAdjLagMu(E, lhs, ti, wSeed.data(), mu.data());
      } else if (E.type == 3) {
        rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np);
        return false;
      } else if (E.type == 8) {         // ss=1: the state is Y_ss(p)
        applySsIc(wSeed, mu);
        return false;
      } else if (E.type == 5 || E.type == 6) {
        if (op->adjDlagOff >= 0) lsAdjLagMu(E, lhs, ti, wSeed.data(), mu.data());
        lsAdjJumpDf(E, lhs, wSeed.data(), mu.data());
      }
    }
    return true;
  };
  // the window start t0: the steady-state or initial-condition term of the costate left in wSeed
  auto windowIc = [&](std::vector<double> &wSeed, std::vector<double> &mu) {
    if (ssAtStart) applySsIc(wSeed, mu);   // window-start steady-state IC term
    else rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np);   // window start t0
  };
  const bool seeded = rk4sSeedActive();
  if (seeded) {
    // One backward sweep for all cover sets: each observation's covector, through its coincident
    // events, is added to the set's Nordsieck costate at the observation's bracketing step as the
    // sweep passes it; at a segment head the costate of the segment's start is carried into the
    // previous segment the same way.  The sets share each step's linearization and factorization.
    struct lsSeed { size_t S; double t; int k; std::vector<double> w; };
    auto runSets = [&](const std::vector<int> &obsI, const std::vector<const double *> &cv, double *g) {
      const int nSet = (int)cv.size();
      std::vector<std::vector<double> > muK(nSet, std::vector<double>(np, 0.0)), lamK(nSet, lamFlat), carry(nSet, std::vector<double>(nBase, 0.0));
      std::vector<std::vector<lsSeed> > in(lsAdjSegs.size());
      std::vector<double> wS(nBase);
      double tReset = R_NegInf;
      for (int i = 0, o = 0; i < ind->n_all_times; ++i) {
        const int evI = getEvid(ind, ind->ix[i]);
        if (evI == 3) { tReset = ind->timeThread[ind->ix[i]]; continue; }
        if (evI != 0) continue;
        const lsObs O = obsAt(i, ind->timeThread[ind->ix[i]], getSolve(i));
        const bool rst = atReset(O, tReset);
        for (int k = 0; k < nSet; ++k) {
          for (int c = 0; c < nBase; ++c) wS[c] = cv[k][(size_t)o * nBase + c];
          if (rst) rk4sAddIni(dx0P, wS.data(), muK[k].data(), nBase, np);
          else if (obsJump(O, getSolve(i), wS, muK[k])) in[O.seg].push_back({bracketStep(O.seg, O.t), O.t, k, wS});
        }
        ++o;
      }
      double tCarry = 0.0;
      bool haveCarry = false;
      for (int seg = (int)lsAdjSegs.size() - 1; seg >= 0; --seg) {
        std::vector<lsSeed> &it = in[seg];
        if (haveCarry) for (int k = 0; k < nSet; ++k) it.push_back({bracketStep(seg, tCarry), tCarry, k, carry[k]});
        if (it.empty()) continue;
        std::stable_sort(it.begin(), it.end(), [](const lsSeed &a, const lsSeed &b) { return a.S > b.S; });
        for (int k = 0; k < nSet; ++k) std::fill(lamK[k].begin(), lamK[k].end(), 0.0);
        size_t at = 0;
        for (long n = (long)it[0].S; n >= (long)lsAdjSegs[seg].stepBegin; --n) {
          for (; at < it.size() && it[at].S == (size_t)n; ++at) seedCostate(it[at].S, it[at].t, it[at].w, lamK[it[at].k]);
          stepPrep((size_t)n);
          for (int k = 0; k < nSet; ++k) stepApply((size_t)n, lamK[k], muK[k]);
        }
        for (int k = 0; k < nSet; ++k) {
          segHead(seg, lamK[k], carry[k], muK[k]);
          if (seg == 0) windowIc(carry[k], muK[k]);
        }
        tCarry = lsAdjSegs[seg].t0; haveCarry = true;
      }
      for (int k = 0; k < nSet; ++k) std::copy(muK[k].begin(), muK[k].end(), g + (size_t)k * np);
    };
    auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
      runSets(obsI, std::vector<const double *>(1, cv.data()), g.data());
    };
    rk4sSeedRun(op, ind, cSub, nBase, np, NULL, runSet, runSets, true);
    return;
  }
  double tReset = R_NegInf;   // the latest reset recorded before the current record
  for (int i = 0; i < ind->n_all_times; ++i) {
    int evI = getEvid(ind, ind->ix[i]);
    if (evI == 3) { tReset = ind->timeThread[ind->ix[i]]; continue; }
    if (!isObs(evI)) continue;
    const lsObs O = obsAt(i, ind->timeThread[ind->ix[i]], getSolve(i));
    double *out = getSolve(i);
    if (atReset(O, tReset)) {
      for (int q = 0; q < nBase * np; ++q) out[sensOff + q] = dx0P ? dx0P[q] : 0.0;
      continue;
    }
    for (int k = 0; k < nBase; ++k) {
      std::fill(mu.begin(), mu.end(), 0.0);
      for (int c = 0; c < nBase; ++c) wSeed[c] = (c == k) ? 1.0 : 0.0;
      if (obsJump(O, out, wSeed, mu)) { sweepToStart(O.seg, O.t); windowIc(wSeed, mu); }
      for (int p = 0; p < np; ++p) out[sensOff + k * np + p] = mu[p];
    }
  }

  // ---- Self-check (RX_LSADJ_SELFCHECK=1): two replays on the same recorded
  // schedule -- adjoint vs forward-sensitivity replay (exact-transpose property)
  // and primal replay vs liblsoda's recorded y (step-map model).  Skipped for
  // infusion models (the replay dydt lacks the runtime infusion rate; validate
  // those vs dop853s).
  if (getenv("RX_LSADJ_SELFCHECK") && hasInfusion) {
    REprintf("[lsadj] self-check skipped (infusion forcing not modeled in the replay); validate vs dop853s\n");
  } else if (getenv("RX_LSADJ_SELFCHECK")) {
    int R = maxRows;
    std::vector<double> yhP((size_t)(R + 2) * nBase, 0.0);
    std::vector<double> YHS((size_t)(R + 2) * nBase * np, 0.0);
    std::vector<double> rhs((size_t)nBase * np), dac((size_t)nBase * np), P2(Pmat);
    std::vector<double> yPred(nBase), acor(nBase), fEval(eff, 0.0), Aw(eff, 0.0);
    std::vector<double> Sin((size_t)nBase * np, 0.0);   // incoming state sensitivity
    if (dx0P && !ssAtStart) for (size_t k = 0; k < (size_t)nBase * np; ++k) Sin[k] = dx0P[k];   // the initial conditions
    auto SX = [&](int row, int c){ return (size_t)row * nBase + c; };
    auto IDX = [&](int row, int c, int p){ return ((size_t)row * nBase + c) * np + p; };
    int neqP[2]; neqP[0] = eff; neqP[1] = cSub;
    double worstSens = 0.0, worstPrimal = 0.0;
    // obs -> bracketing flat step index (as in the backward)
    std::vector<int> obsIdx; std::vector<size_t> obsBrk;
    for (int i = 0; i < ind->n_all_times; ++i) if (isObs(getEvid(ind, ind->ix[i]))) {
      double ti = ind->timeThread[ind->ix[i]];
      int sg = 0; for (int s = (int)lsAdjSegs.size()-1; s >= 0; --s) { if (lsAdjSegs[s].t0 <= ti + 1e-9) { sg = s; break; } }
      size_t S = lsAdjSegs[sg].stepBegin, e = lsAdjSegs[sg].stepEnd;
      while (S < e && lsAdjSteps[S].tn < ti - 1e-9) ++S; if (S >= e) S = e - 1;
      obsIdx.push_back(i); obsBrk.push_back(S);
    }
    // forward replay, segment by segment (re-init the Nordsieck at each; carry the
    // state sensitivity Sin across the interior-event boundary).
    for (size_t sg = 0; sg < lsAdjSegs.size(); ++sg) {
      const lsAdjSeg &Sg = lsAdjSegs[sg];
      std::fill(yhP.begin(), yhP.end(), 0.0);
      std::fill(YHS.begin(), YHS.end(), 0.0);
      const double *fx0, *fp0;
      const double *dFb = lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1);
      lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      for (int c = 0; c < nBase; ++c) yhP[SX(1, c)] = Sg.y0[c];
      for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
      for (int c = 0; c < nBase; ++c) Aw[c] = Sg.y0[c];
      dydt(neqP, Sg.t0, Aw.data(), fEval.data());
      for (int c = 0; c < nBase; ++c) yhP[SX(2, c)] = Sg.h0 * fEval[c];
      // yh0 sens: row1 = dPhi/dy * Sin (event jump), row2 = h0*(J*row1 + Fp)
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = Sin[(size_t)c * np + p];
      // the events at the segment start, in forward order (as the backward's
      // transpose): reset -> dX0/dp, replace[c] -> 0, multiply[c] *= factor; a
      // modeled-F dose adds amt*dF/dp; a modeled alag shifts the dose time,
      // S+ = S- + (f(y-)-f(y+))*dlag/dp = S- - F*amt*F_X[:,c]*dlag/dp.
      for (size_t k = 0; k < Sg.ev.size(); ++k) {
        const lsAdjEv &E = Sg.ev[k];
        if (E.type == 3 && sg > 0) {
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = dx0P ? dx0P[c * np + p] : 0.0;
        } else if (E.type == 5 || E.type == 6) {
          const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
          for (int p = 0; p < np; ++p) {
            double v = (E.type == 6) ? E.factor * YHS[IDX(1, E.cmt, p)] : 0.0;
            if (dF) v += (E.type == 6 ? E.pre : 1.0) * E.amt * dF[E.cmt * np + p];
            YHS[IDX(1, E.cmt, p)] = v;
          }
          if (op->adjDlagOff >= 0) { const double *dlag = &lhs[op->adjDlagOff];
            std::vector<double> g(nBase);
            if (lsAdjLagG(Sg.t0, E, g.data()))
              for (int i = 0; i < nBase; ++i) for (int p = 0; p < np; ++p) YHS[IDX(1, i, p)] += g[i] * dlag[E.cmt * np + p]; }
        }
        else if (E.type == 0) {
          int c = E.cmt;
          if (op->adjDfOff >= 0) { const double *dF = E.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] += E.amt * dF[c * np + p]; }
          if (op->adjDlagOff >= 0) { const double *dlag = &lhs[op->adjDlagOff];
            std::vector<double> g(nBase);
            if (lsAdjLagG(Sg.t0, E, g.data()))
              for (int i = 0; i < nBase; ++i) for (int p = 0; p < np; ++p) YHS[IDX(1, i, p)] += g[i] * dlag[c * np + p]; }
        }
      }
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
        double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx0[c * nBase + b] * YHS[IDX(1, b, p)];
        YHS[IDX(2, c, p)] = Sg.h0 * (jr + fp0[c * np + p]);
      }
      for (size_t n = Sg.stepBegin; n < Sg.stepEnd; ++n) {
        const lsAdjStep &st = lsAdjSteps[n]; int nq = st.nq; double h = st.h, el1 = st.el[1];
        const double *fx, *fp; lsAdjEval(cSub, st.tn, st.y.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx, &fp);
        // BRIDGE scaleh (segment-aware hPrevEnd)
        { double hPrevEnd = (n == Sg.stepBegin) ? Sg.h0 : lsAdjSteps[n - 1].hNext;
          double rhB = h / hPrevEnd;
          if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) {
            for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] *= rp;
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] *= rp;
            rp *= rhB; } } }
        // PREDICT
        for (int j = nq; j >= 1; --j) for (int i1 = j; i1 <= nq; ++i1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(i1, c)] += yhP[SX(i1 + 1, c)];
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(i1, c, p)] += YHS[IDX(i1 + 1, c, p)];
        }
        for (int a = 0; a < nBase; ++a) for (int b = 0; b < nBase; ++b) P2[(size_t)a*nBase+b] = (a==b?1.0:0.0) - h*el1*fx[a*nBase+b];
        luFactor(P2.data(), nBase, piv.data());
        // CORRECT primal
        for (int c = 0; c < nBase; ++c) acor[c] = 0.0;
        for (int it = 0; it < 6; ++it) {
          for (int c = 0; c < nBase; ++c) yPred[c] = yhP[SX(1, c)] + el1 * acor[c];
          for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
          for (int c = 0; c < nBase; ++c) Aw[c] = yPred[c];
          dydt(neqP, st.tn, Aw.data(), fEval.data());
          std::vector<double> del(nBase);
          for (int c = 0; c < nBase; ++c) del[c] = h * fEval[c] - (yhP[SX(2, c)] + acor[c]);
          luSolve(P2.data(), nBase, piv.data(), del.data());
          double nd = 0; for (int c = 0; c < nBase; ++c) { acor[c] += del[c]; nd = std::max(nd, fabs(del[c])); }
          if (nd < 1e-14) break;
        }
        // CORRECT sensitivity
        for (int p = 0; p < np; ++p) for (int a = 0; a < nBase; ++a) {
          double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx[a*nBase+b]*YHS[IDX(1,b,p)];
          rhs[(size_t)a*np+p] = h*jr - YHS[IDX(2,a,p)] + h*fp[a*np+p];
        }
        for (int p = 0; p < np; ++p) { std::vector<double> col(nBase); for (int a=0;a<nBase;++a) col[a]=rhs[(size_t)a*np+p]; luSolve(P2.data(), nBase, piv.data(), col.data()); for (int a=0;a<nBase;++a) dac[(size_t)a*np+p]=col[a]; }
        // UPDATE
        for (int j = 1; j <= nq + 1; ++j) {
          for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] += st.el[j] * acor[c];
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] += st.el[j] * dac[(size_t)c*np+p];
        }
        for (int c = 0; c < nBase; ++c) worstPrimal = std::max(worstPrimal, fabs(yhP[SX(1, c)] - st.y[c]));
        // TRANSITION (order change + scaleh)
        if (st.dOrder == 1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(nq + 2, c)] = acor[c] * st.rInc;
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(nq + 2, c, p)] = dac[(size_t)c*np+p] * st.rInc;
        } else if (st.dOrder == -1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(nq + 1, c)] = 0.0;
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(nq + 1, c, p)] = 0.0;
        }
        { double rp = 1.0; for (int j = 1; j <= st.nqNext + 1; ++j) {
            for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] *= rp;
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] *= rp;
            rp *= st.rh;
          } }
        // obs bracketed by this step: extract at post-transition Nordsieck
        for (size_t oi = 0; oi < obsIdx.size(); ++oi) if (obsBrk[oi] == n) {
          int i = obsIdx[oi]; double ti = ind->timeThread[ind->ix[i]]; double sS = (ti - st.tn)/st.hNext;
          double *outc = getSolve(i);
          for (int k = 0; k < nBase; ++k) for (int p = 0; p < np; ++p) {
            double Sval = 0, sp = 1.0; for (int j = 0; j <= st.nqNext; ++j) { Sval += sp * YHS[IDX(j+1,k,p)]; sp *= sS; }
            worstSens = std::max(worstSens, fabs(Sval - outc[sensOff + k*np + p]));
          }
        }
      }
      // carry the state sensitivity to the next segment's start time (identity bolus)
      if (sg + 1 < lsAdjSegs.size()) {
        const lsAdjStep &sl = lsAdjSteps[Sg.stepEnd - 1];
        double sS = (lsAdjSegs[sg + 1].t0 - sl.tn) / sl.hNext;
        for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
          double v = 0, sp = 1.0; for (int j = 0; j <= sl.nqNext; ++j) { v += sp * YHS[IDX(j + 1, c, p)]; sp *= sS; }
          Sin[(size_t)c * np + p] = v;
        }
      }
    }
    int nSwitch = 0, maxNq = 1;
    for (size_t n = 0; n < nStep; ++n) { if (n > 0 && lsAdjSteps[n].meth != lsAdjSteps[n-1].meth) ++nSwitch; maxNq = std::max(maxNq, lsAdjSteps[n].nq); }
    REprintf("[lsadj] max|adjoint - discrete_forward_sens| = %.3e | primal_replay_err = %.3e | nStep=%zu nSeg=%zu maxOrder=%d methodSwitches=%d\n",
             worstSens, worstPrimal, nStep, lsAdjSegs.size(), maxNq, nSwitch);
  }
}

extern "C" void ind_liblsodaadj(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt, t_update_inis u_inis) {
  rx_solving_options *op = rx->op;
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0;
  opt.rtol = op->rtol2; opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep; opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN; opt.mxords = op->MXORDS;
  opt.h0 = op->H0; opt.hmax = op->hmax2; opt.hmin = op->HMIN; opt.hmxi = op->hmxi;
  // the right-hand side of the model being solved (the pool's slot), not the global of the model loaded last
  ind_liblsodaadj_0(rx, op, opt, solveid, dydt_lls, c_dydt, u_inis);
}

extern "C" void par_liblsodaadj(rx_solve *rx) {
  // Parallel across subjects (P6).  The recording buffers (lsAdjSteps/lsAdjSegs) are
  // thread_local, and each subject uses its own ind->lhs / getSolve() storage + its
  // own per-thread liblsoda ctx pool, so distinct-subject solves do not alias.  The
  // forward is the exact base liblsoda (ind_liblsoda0), already thread safe.
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim * nsub);
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0;
  opt.rtol = op->rtol2; opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep; opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN; opt.mxords = op->MXORDS;
  opt.h0 = op->H0; opt.hmax = op->hmax2; opt.hmin = op->HMIN; opt.hmxi = op->hmxi;
  int curTick = 0, cur = 0, abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(dynamic,1)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++) {
    int localAbort;
#pragma omp atomic read
    localAbort = abort;
    if (localAbort == 0) {
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      ind_liblsodaadj_0(rx, op, opt, _id, dydt_liblsoda, dydt, update_inis);   // par_*: the installed model
      if (displayProgress) {
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0)
#endif
        {
          curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
          int localAbort2;
#pragma omp atomic read
          localAbort2 = abort;
          if (localAbort2 == 0 && checkInterrupt()) { int nA = 1;
#pragma omp atomic write
            abort = nA; }
        }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  if (abort == 1) { op->abort = 1; par_progress(cur, nsolve, curTick, cores, t0, 1); }
  else if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
}

#endif // IN_PAR_SOLVE
