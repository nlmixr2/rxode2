// Exact discrete-adjoint driver for liblsoda (method="liblsodaadj", code 202):
// the exact reverse-mode transpose of liblsoda's Nordsieck multistep step map.  It
// fills the rx__sens_<state>_BY_<param>__ columns of an adjoint expansion, or, seeded
// (.rxAdjointSeeded()), returns the gradient of a scalar objective of the base states at
// the observations from one backward sweep per subject.  #included into par_solve.cpp
// (IN_PAR_SOLVE) so it sees calc_lhs/getSolve/rxEffNeq/the dydt globals and rk4s.cpp's
// sweeps and luFactor/luSolveT.
//
// The transpose is a linear map in (J, F_p, h, el, nq), so per accepted step we
// record only (tn, h, nq, el[], converged y) and recompute J,F_p via calc_lhs;
// at an observation the costate is seeded by intdy^T on the bracketing step.
// Variable order/step and Adams<->BDF switches are handled automatically (el
// come from the elco table by order).  Interior event jumps chain Nordsieck
// segments via the re-init dual and the event jump dual dPhi/dy^T, with modeled
// f()/alag()/rate()/dur() dose-modifier duals accumulated into the parameter
// quadrature.  The corrector of a liblsodaadj solve runs to roundoff (the polish of
// correction.c), so the recorded step is the exactly solved corrector map the
// transpose differentiates.  par_liblsodaadj runs subjects in parallel (thread_local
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
  //            < 0 drops the top rows, 0 none); then scaleh: yh[j]*=rh^(j-1).
  int dOrder;                 // nq_next - nq
  double rh;                  // scaleh factor h_next/h_used (1 = no step change)
  double rInc;                // order-increase new-row factor el[nq+1]/(nq+1)
  int nqNext;                 // order after transition (= order liblsoda's intdy uses)
  double hNext;               // h after transition (= h liblsoda's intdy uses)
  int meth;                   // method USED this step (1 Adams / 2 BDF); Adams<->BDF
                              // switches change el only (recorded from elco), so the
                              // transpose needs no special handling
  int seg;                    // segment index (a fresh liblsoda init starts a segment)
  double cs0 = 0.0, cs1 = 0.0;   // the covariate step scope it was taken in (lsCovScope)
};
// One state jump at a segment start: 0 additive bolus (dPhi/dy=I) | 3 reset (y:=inits,
// dPhi/dy=0) | 5 replace (y[cmt]:=val, row cmt 0) | 6 multiply (y[cmt]*=fac) | 7 / 8 an
// S-jump window start / stop (x continuous).
struct lsAdjJump {
  int type, cmt;
  double factor;             // applied F*amt: the bolus increment (0), the replaced value (5),
                             // the multiply factor alpha (6)
  double amt;                // raw amount (modeled F: d(F amt)/dp = amt dF/dp; alag)
  double xpre;               // y[cmt] just before this jump (multiply: S+ = alpha S- + xpre amt dF/dp)
  bool ss;                   // the ss=1 dose itself (its F enters every cycle)
  int ni = 2;                // the newind the forward saw at a bolus (1: the subject's first record)
  std::vector<double> dfl;   // bolus with a modeled lag: f(y-) - f(y+) (empty: not available)
  int rec = -1;              // S-jump event record (lsSJ.recs); 7 / 8: a window start / stop
};
// A segment is a maximal run of accepted steps between Nordsieck re-initialisations
// [y0, h0 f(y0)]: liblsoda's init at t0 and after each interior event (istateReset),
// and stoda's restart after >= 3 error failures (restart = true, no event).
struct lsAdjSeg {
  double t0, h0;              // segment start time and its initial step h0
  std::vector<double> y0;     // base state at segment start (post-event, yh[1])
  size_t stepBegin, stepEnd;  // [begin,end) range into lsAdjSteps
  bool restart;               // opened by stoda's error-failure restart
  double cs0 = 0.0, cs1 = 0.0;   // the covariate step scope of its init (lsCovScope)
  // state jumps applied at t0 before this segment's init, in forward order (all the
  // event records at one time fold into one segment; reconstructed from the table)
  std::vector<lsAdjJump> jumps;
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
  bool inf() const { return !infDurMult.empty() || !infDfMult.empty(); }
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

// Options (.rxLsodaAdjOpt): polish -1 liblsodaadj solves only, 0 never, 1 every
// liblsoda solve (inner and outer solves of a fit must agree); sched 1 records the
// schedule of the next liblsodaadj solve, 2 replays it (frozen steps, orders and
// methods, for finite differences of the computed solution; one subject, serial).
static int _lsAdjPolishMode = -1;
static int _lsAdjSchedMode = 0;
static int _lsAdjCheck = 0;
// blocks: polished solves of a forward-sensitivity system (x, S_1..S_q) with n x
// states (n > 0) use the block-diagonal chord matrix (prja.c prjaBlk); -1 (default)
// does so in liblsodaadj solves with x = the adjoint base, 0 never; c(n, q) fixes q
static int _lsAdjBlockNx = -1;
static int _lsAdjBlockQ = -1;
static std::vector<lsAdjStep> _lsAdjSchedSteps;   // the recorded schedule (sched = 1)
static std::vector<lsAdjSeg>  _lsAdjSchedSegs;
static std::atomic<long> _lsStPolN(0), _lsStPolF(0), _lsStPolBad(0), _lsStRestart(0), _lsStReplayBad(0),
  _lsStStep(0), _lsStPolFloor(0), _lsStSJ(0);
static double _lsStSens = 0.0, _lsStPrimal = 0.0, _lsStSwitch = 0.0, _lsStMaxOrder = 0.0;

// S-jump of the base tangents at events (rk4sSJump, the lean layout of a seeded solve with
// slice pair directions): loaded per subject by lsAdjCtxSetup when the driver asks
// (lsSJWant); lsAdjEvPre / lsAdjEvPost (ind_liblsoda0, around each event) apply it and keep
// one rk4sEvRec per event (all-times index in lsSJRecI); a window's on / off are the
// segments it opens / closes
static thread_local rk4sSJump lsSJ;
static thread_local bool lsSJWant = false;
static thread_local int lsSJSub = -1, lsSJNrec = 0;
static thread_local std::vector<int> lsSJRecI;
static thread_local rk4sSJEv lsSJE;   // the event's S-jump state (as rk4s's forward)
static thread_local int lsSJI = -1;

extern "C" void cfode(struct lsoda_context_t *ctx, int meth);
extern "C" void lsPolishStat(int nf, int conv) {
  _lsStPolN.fetch_add(1, std::memory_order_relaxed);
  _lsStPolF.fetch_add(nf, std::memory_order_relaxed);
  if (!conv) _lsStPolBad.fetch_add(1, std::memory_order_relaxed);
  if (conv == 2) _lsStPolFloor.fetch_add(1, std::memory_order_relaxed);
}

extern "C" int lsAdjIsActive(void) { return lsAdjActive ? 1 : 0; }
extern "C" void lsAdjSetActive(int a) { lsAdjActive = (a != 0); }

// yh[j] *= rh^(j-1), j = 2..nq+1 (scaleh)
static inline void lsAdjScaleRows(struct lsoda_context_t *ctx, int nq, double rh) {
  if (rh == 1.0) return;
  double r = 1.0;
  for (int j = 2; j <= nq + 1; ++j) { r *= rh; for (int i = 1; i <= ctx->neq; ++i) _rxC(yh)[j][i] *= r; }
}

// the leading nBase states of yh[1]
static inline void lsAdjRecY(struct lsoda_context_t *ctx, std::vector<double> &y) {
  y.resize(lsAdjNbase);
  for (int i = 1; i <= lsAdjNbase; ++i) y[i - 1] = _rxC(yh)[1][i];
}

// the covariate step scope f is evaluated in now; none while a steady state is solved
// (its covariates are read at ssTime)
static inline void lsAdjRecCs(struct lsoda_context_t *ctx, double &cs0, double &cs1) {
  double c[2];
  lsCovNow(c);
  const rx_solving_options_ind *ind = &(rx_global.subjects[((int *)ctx->data)[1]]);
  if (!ISNA(ind->ssTime)) c[0] = c[1] = 0.0;
  cs0 = c[0]; cs1 = c[1];
}

// close the last segment and open one at the current Nordsieck init
static void lsAdjOpenSeg(struct lsoda_context_t *ctx, bool restart) {
  if (!lsAdjSegs.empty()) lsAdjSegs.back().stepEnd = lsAdjSteps.size();
  lsAdjSeg s;
  s.t0 = _rxC(tn);
  s.h0 = _rxC(h);
  lsAdjRecY(ctx, s.y0);
  s.stepBegin = s.stepEnd = lsAdjSteps.size();
  s.restart = restart;
  lsAdjRecCs(ctx, s.cs0, s.cs1);
  if (lsAdjInd != NULL) rxAdjAssign(s.infRate, lsAdjInd->InfusionRate, lsAdjInd->InfusionRate + lsAdjNbase);
  lsAdjSegs.push_back(std::move(s));
}

// Called at every state==1 init (yh[1]=y0, yh[2]=h0*f(y0)) -- once at t0 and once
// after each interior event that reset the integrator -- opening a new segment.
extern "C" void lsAdjInitStep(struct lsoda_context_t *ctx) {
  if (!lsAdjActive) return;   // paused (e.g. during a steady-state pre-solve)
  if (ctx->common->adjForce != NULL) {   // replay: the recorded h0 of the next init segment
    size_t k = lsAdjSegs.size();
    while (k < _lsAdjSchedSegs.size() && _lsAdjSchedSegs[k].restart) ++k;
    if (k < _lsAdjSchedSegs.size()) {
      double h0 = _lsAdjSchedSegs[k].h0;
      lsAdjScaleRows(ctx, 1, h0 / _rxC(h));
      _rxC(h) = h0;
    } else {
      _lsStReplayBad.fetch_add(1);
    }
  }
  lsAdjOpenSeg(ctx, false);
}

// stoda's restart after >= 3 error failures: yh = [y(told), h f(y(told))], order 1.
// That is a fresh Nordsieck init without an event, so it opens a segment (or, before
// the segment's first accepted step, just replaces its h0).
extern "C" void lsAdjRestartStep(struct lsoda_context_t *ctx) {
  if (!lsAdjActive) return;
  _lsStRestart.fetch_add(1, std::memory_order_relaxed);
  if (!lsAdjSegs.empty() && lsAdjSegs.back().stepBegin == lsAdjSteps.size()) {
    lsAdjSegs.back().h0 = _rxC(h);
    return;
  }
  lsAdjOpenSeg(ctx, true);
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
  lsAdjRecY(ctx, s.y);
  s.nqNext = _rxC(nq);
  s.hNext  = _rxC(h);
  s.dOrder = s.nqNext - s.nq;
  s.rh     = s.hNext / s.h;
  s.rInc   = (s.dOrder == 1) ? s.el[s.nq + 1] / (double)(s.nq + 1) : 0.0;
  s.meth   = _rxC(mused);     // method used in this (just-accepted) step
  s.seg    = lsAdjSegs.empty() ? 0 : (int)(lsAdjSegs.size() - 1);
  lsAdjRecCs(ctx, s.cs0, s.cs1);
  lsAdjSteps.push_back(std::move(s));
}

// Schedule replay (stoda hooks): where 0 before an attempt sets the recorded
// method/order/step (and a recorded restart), 2 accepts the step, 1 applies the
// recorded transition after the update.  The cursor is the live recording.
// where 0: the recorded restart of step k, then its method, order and step
static void lsAdjForceAttempt(struct lsoda_context_t *ctx, size_t k, const lsAdjStep &r) {
  size_t g = lsAdjSegs.size();
  if (g < _lsAdjSchedSegs.size() && _lsAdjSchedSegs[g].restart && _lsAdjSchedSegs[g].stepBegin == k) {
    const int neq = ctx->neq;
    (*ctx->function)(_rxC(tn), _rxC(yh)[1] + 1, _rxC(savf) + 1, ctx->data);
    _rxC(h) = _lsAdjSchedSegs[g].h0;
    for (int i = 1; i <= neq; ++i) _rxC(yh)[2][i] = _rxC(h) * _rxC(savf)[i];
    _rxC(nq) = 1;
    lsAdjRestartStep(ctx);
  }
  if (_rxC(meth) != r.meth) {
    _lsStReplayBad.fetch_add(1);
    _rxC(meth) = r.meth; _rxC(miter) = r.meth == 2 ? 2 : 0;
    cfode(ctx, r.meth);
  }
  _rxC(nq) = r.nq;
  for (int j = 1; j <= r.nq + 1; ++j) _rxC(el)[j] = _rxC(elco)[r.nq][j];
  lsAdjScaleRows(ctx, r.nq, r.h / _rxC(h));
  _rxC(h) = r.h;
  _rxC(rc) = 1.0;
  _rxC(ipup) = _rxC(miter);
}
extern "C" int lsAdjForce(struct lsoda_context_t *ctx, int where) {
  if (!lsAdjActive) return 0;
  size_t k = lsAdjSteps.size();
  if (k >= _lsAdjSchedSteps.size()) { if (where == 0) _lsStReplayBad.fetch_add(1); return 0; }
  const lsAdjStep &r = _lsAdjSchedSteps[k];
  if (where == 2) return 1;
  if (where == 0) {
    lsAdjForceAttempt(ctx, k, r);
    return 0;
  }
  // where 1: transition
  const int neq = ctx->neq;
  if (r.dOrder == 1) for (int i = 1; i <= neq; ++i) _rxC(yh)[r.nq + 2][i] = _rxC(acor)[i] * r.rInc;
  _rxC(nq) = r.nqNext;
  for (int j = 1; j <= r.nqNext + 1; ++j) _rxC(el)[j] = _rxC(elco)[r.nqNext][j];
  if (k + 1 < _lsAdjSchedSteps.size() && _lsAdjSchedSteps[k + 1].meth != r.meth &&
      (_lsAdjSchedSteps[k + 1].seg == r.seg || _lsAdjSchedSegs[_lsAdjSchedSteps[k + 1].seg].restart)) {
    _rxC(meth) = _lsAdjSchedSteps[k + 1].meth; _rxC(miter) = _rxC(meth) == 2 ? 2 : 0;
  }
  lsAdjScaleRows(ctx, r.nqNext, r.hNext / _rxC(h));
  _rxC(h) = r.hNext;
  _rxC(ialth) = r.nqNext + 1;
  return 1;
}

// per-subject context set-up (ind_liblsoda0): recording hooks while the adjoint driver
// records, the polish and the error-norm states
// a steady-state dose in the subject's records
static bool lsIndHasSs(rx_solving_options_ind *ind) {
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, ind->ix[i]);
    if (!isDose(ev)) continue;
    int wh, cmt, wh100, whI, wh0; getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
    if (wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SS2 || wh0 == EVID0_SS20 || wh0 == EVID0_SSINF)
      return true;
  }
  return false;
}
// the subject's S-jump (after iniSubject); a steady-state subject declines it (bad) when a
// direction moves S, else keeps the plain event path
static void lsSJLoad(rx_solving_options *op, rx_solving_options_ind *ind) {
  lsSJRecI.clear(); lsSJE.k = 0; lsSJE.bol = -1;
  rk4sSJumpLoad(op, ind, lsSJSub, ind->all_times[0], rxEffNeq(ind, op), op->adjNbase, op->adjNp, lsSJ);
  if (lsSJ.on && lsIndHasSs(ind)) { lsSJ.bad = lsSJ.dep; lsSJ.on = false; }
}
// before event i (state yp at xout): z-, f(z-) and the rate of a recorded event; x- of a
// bolus that jumps S; events the S-jump does not cover mark the subject bad (as rk4s)
// a dose into c the S-jump covers (or need not cover)
static bool lsSJDoseOk(rx_solving_options_ind *ind, int i, int ev, int c, int whI, int wh0, int eff,
                       const double *yp) {
  if (!isDose(ev)) return true;
  if (!(lsSJ.at(c) || lsSJ.moves(c) || lsSJ.winAt(c))) return true;
  return lsSJE.dose(lsSJ, ind, i, c, whI, wh0, eff, yp);
}
extern "C" void lsAdjEvPre(rx_solving_options_ind *ind, rx_solving_options *op, int i, double xout,
                           const double *yp) {
  lsSJE.k = 0; lsSJE.bol = -1;
  if (!lsSJ.on) return;
  const int ev = getEvid(ind, ind->ix[i]);
  if (isObs(ev) || ev == 3) return;
  int wh, c, wh100, whI, wh0;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  const int nb = op->adjNbase, eff = rxEffNeq(ind, op);
  if (c < 0 || c >= nb) return;
  if (!lsSJDoseOk(ind, i, ev, c, whI, wh0, eff, yp)) {
    lsSJ.bad = true;
    return;
  }
  lsSJE.pre(lsSJ, ind, lsSJSub, eff, nb, lsSJNrec, xout, c, whI, isDose(ev), yp, ind->ix[i]);
  if (lsSJE.k) lsSJI = i;
}
// after event i: the S jump of a bolus, a window switch (S jumps, S forcing) and the record
extern "C" void lsAdjEvPost(rx_solving_options_ind *ind, rx_solving_options *op, int i, double xout, double *yp) {
  (void)i;
  if (!lsSJ.on) return;
  const int nb = op->adjNbase, eff = rxEffNeq(ind, op);
  lsSJE.jump(lsSJ, ind, lsSJSub, eff, nb, xout, yp);
  if (!lsSJE.k) return;
  rk4sEvRec r;
  bool keep = lsSJE.k == 1;
  const double dR = ind->InfusionRate[lsSJE.c] - lsSJE.ir;
  if (lsSJE.k == 2 && dR != 0.0) {
    if (!lsSJE.win(lsSJ, dR, xout, lsAdjSegs.size(), yp, ind->InfusionRate, r)) lsSJ.bad = true;
    else keep = true;
  }
  lsSJE.k = 0;
  if (!keep) return;
  lsSJE.fin(r, ind, lsSJSub, eff, nb, lsSJNrec, xout, yp);
  lsSJ.recs.push_back(r);
  lsSJRecI.push_back(lsSJI);
}

// block layout: lead = the adjoint base (else all states) split as (x, S_1..S_q);
// a slotted expansion's trailing rx__sens_* slots have zero derivative
static void lsAdjBlockLayout(struct lsoda_common_t *c, const int neq, rx_solving_options *op) {
  c->blkNx = c->blkQ = c->blkZ = c->blkWm = c->blkFull = 0;
  const bool adj = op->adjoint && op->adjNbase > 0 && op->adjNbase <= neq;
  const int lead = adj ? op->adjNbase : neq;
  const int nx = _lsAdjBlockNx > 0 ? _lsAdjBlockNx : (_lsAdjBlockNx < 0 && adj ? lead : 0);
  if (c->polish && nx > 0 && nx <= lead) {
    c->blkNx = nx;
    c->blkQ = lead / nx - 1;
    if (_lsAdjBlockNx > 0 && _lsAdjBlockQ >= 0 && _lsAdjBlockQ < c->blkQ) c->blkQ = _lsAdjBlockQ;
    const int nz = op->adjNbase * op->adjNp;
    if (adj && op->adjSensOff >= lead && op->adjSensOff + nz == neq) c->blkZ = nz;
    // off unless the block P costs at most half the full one's f calls: a large
    // general tail (e.g. higher-order forward states) gains nothing and loses couplings
    const int nt = neq - c->blkZ - nx * (1 + c->blkQ);
    if (2 * (nx + nt) > neq) c->blkNx = c->blkQ = c->blkZ = 0;
  }
}

extern "C" void lsAdjCtxSetup(struct lsoda_context_t *ctx, rx_solving_options *op, rx_solving_options_ind *ind) {
  const bool rec = lsAdjActive;
  if (rec && lsSJWant) lsSJLoad(op, ind);
  struct lsoda_common_t *c = ctx->common;
  c->adjInit = rec ? lsAdjInitStep : NULL;
  c->adjPush = rec ? lsAdjPushStep : NULL;
  c->adjRestart = rec ? lsAdjRestartStep : NULL;
  c->adjForce = (rec && _lsAdjSchedMode == 2) ? lsAdjForce : NULL;
  c->polish = (_lsAdjPolishMode == 1 || (_lsAdjPolishMode < 0 && rec)) ? 1 : 0;
  c->nErr = op->errNeq;
  c->polHl0 = 0.0;
  lsAdjBlockLayout(c, ctx->neq, op);
}

extern "C" SEXP _rxode2_rxLsodaAdjOpt(SEXP polishS, SEXP schedS, SEXP checkS, SEXP blocksS) {
  const int old[4] = {_lsAdjPolishMode, _lsAdjSchedMode, _lsAdjCheck, _lsAdjBlockNx};
  if (!Rf_isNull(blocksS) && Rf_asInteger(blocksS) != NA_INTEGER) {
    _lsAdjBlockNx = std::max(-1, Rf_asInteger(blocksS));
    _lsAdjBlockQ = Rf_length(blocksS) > 1 && INTEGER(blocksS)[1] != NA_INTEGER ? std::max(0, INTEGER(blocksS)[1]) : -1;
  }
  if (!Rf_isNull(polishS) && Rf_asInteger(polishS) != NA_INTEGER) _lsAdjPolishMode = Rf_asInteger(polishS);
  if (!Rf_isNull(schedS) && Rf_asInteger(schedS) != NA_INTEGER) _lsAdjSchedMode = Rf_asInteger(schedS);
  if (!Rf_isNull(checkS) && Rf_asInteger(checkS) != NA_INTEGER) _lsAdjCheck = Rf_asInteger(checkS);
  const int n = 16;
  SEXP ret = PROTECT(Rf_allocVector(REALSXP, n));
  double *r = REAL(ret);
  r[0] = old[0]; r[1] = old[1]; r[2] = old[2]; r[3] = old[3];
  r[4] = (double)_lsStPolN.exchange(0); r[5] = (double)_lsStPolF.exchange(0); r[6] = (double)_lsStPolBad.exchange(0);
  r[7] = (double)_lsStPolFloor.exchange(0); r[8] = (double)_lsStRestart.exchange(0);
  r[9] = (double)_lsStReplayBad.exchange(0); r[10] = _lsStSens; r[11] = _lsStPrimal;
  r[12] = (double)_lsStStep.exchange(0); r[13] = _lsStSwitch; r[14] = _lsStMaxOrder;
  r[15] = (double)_lsStSJ.exchange(0);
  _lsStSens = _lsStPrimal = _lsStSwitch = _lsStMaxOrder = 0.0;
  SEXP nm = PROTECT(Rf_allocVector(STRSXP, n));
  const char *nms[16] = {"polish", "sched", "check", "blocks", "polishSteps", "polishF", "polishBad",
    "polishFloor", "restarts", "replayBad", "checkSens", "checkPrimal", "steps", "methodSwitches", "maxOrder", "sjump"};
  for (int i = 0; i < n; ++i) SET_STRING_ELT(nm, i, Rf_mkChar(nms[i]));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  UNPROTECT(2);
  return ret;
}

// ---- backward transpose driver -------------------------------------------------

// Small dense LU (partial pivoting, column-major as LAPACK dgetrf) with the semantics of
// rk4s.cpp's luFactor / luSolveT (W x = b in the column-major view) / luSolve (W^T x = b),
// without LAPACK's blocked call overhead on these few-state systems.  An exactly zero pivot
// is handled as dgetf2 does: false (info > 0), every pivot still set and the factorization
// completed, so the solves divide by the zero (Inf / NaN, as with LAPACK) and never index
// with an unset pivot.
static inline bool lsLuF(double *W, int n, int *piv) {
  bool ok = true;
  for (int k = 0; k < n; ++k) {
    int p = k; double m = fabs(W[k + (size_t)k * n]);
    for (int i = k + 1; i < n; ++i) { const double v = fabs(W[i + (size_t)k * n]); if (v > m) { m = v; p = i; } }
    piv[k] = p + 1;
    if (W[p + (size_t)k * n] == 0.0) { ok = false; continue; }   // column k is zero from row k down
    if (p != k) for (int j = 0; j < n; ++j) std::swap(W[k + (size_t)j * n], W[p + (size_t)j * n]);
    const double d = 1.0 / W[k + (size_t)k * n];
    for (int i = k + 1; i < n; ++i) W[i + (size_t)k * n] *= d;
    for (int j = k + 1; j < n; ++j) {
      const double a = W[k + (size_t)j * n];
      if (a == 0.0) continue;
      for (int i = k + 1; i < n; ++i) W[i + (size_t)j * n] -= W[i + (size_t)k * n] * a;
    }
  }
  return ok;
}
static inline void lsLuN(const double *W, int n, const int *piv, double *b) {   // W x = b
  for (int k = 0; k < n; ++k) if (piv[k] - 1 != k) std::swap(b[k], b[piv[k] - 1]);
  for (int k = 0; k < n; ++k) { const double v = b[k]; if (v != 0.0) for (int i = k + 1; i < n; ++i) b[i] -= W[i + (size_t)k * n] * v; }
  for (int k = n - 1; k >= 0; --k) { b[k] /= W[k + (size_t)k * n]; const double v = b[k]; if (v != 0.0) for (int i = 0; i < k; ++i) b[i] -= W[i + (size_t)k * n] * v; }
}
static inline void lsLuT(const double *W, int n, const int *piv, double *b) {   // W^T x = b
  for (int k = 0; k < n; ++k) { double v = b[k]; for (int i = 0; i < k; ++i) v -= W[i + (size_t)k * n] * b[i]; b[k] = v / W[k + (size_t)k * n]; }
  for (int k = n - 1; k >= 0; --k) { double v = b[k]; for (int i = k + 1; i < n; ++i) v -= W[i + (size_t)k * n] * b[i]; b[k] = v; }
  for (int k = n - 1; k >= 0; --k) if (piv[k] - 1 != k) std::swap(b[k], b[piv[k] - 1]);
}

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

// F*amt for a bolus, with f() reading newind (ni) as the forward pass did.
static inline double lsAdjDoseAmtF(rx_solving_options_ind *ind, int ni, int cmt,
                                   double amt, double t, double *y) {
  int ni0 = ind->_newind;
  if (ni == 1) ind->_newind = 1;
  double ret = getAmt(ind, ind->id, cmt, amt, t, y);
  ind->_newind = ni0;
  return ret;
}
// dF/dp at (t, y) with f() reading newind = 1 (the subject's first record), into out; it
// leaves lhs at that newind, so callers evaluate the integration's lhs after it.
static inline void lsAdjDfFirst(int cSub, rx_solving_options_ind *ind, rx_solving_options *op,
                                double t, const double *y, int nBase, int np, int eff,
                                double *A, double *lhs, rxAdjVec &out) {
  int ni0 = ind->_newind;
  for (int i = 0; i < eff; ++i) A[i] = 0.0;
  for (int i = 0; i < nBase; ++i) A[i] = y[i];
  ind->_newind = 1;
  calc_lhs(cSub, t, A, lhs);
  ind->_newind = ni0;
  rxAdjAssign(out, lhs + op->adjDfOff, lhs + op->adjDfOff + nBase * np);
}

// NaN rx__sens_* slots (unseeded, when the row has them)
static void lsAdjNanSlots(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, int sensOff) {
  if (rk4sSeedActive() || sensOff < 0 || sensOff + nBase * np > rxEffNeq(ind, op)) return;
  for (int i = 0; i < ind->n_all_times; ++i) {
    if (!isObs(getEvid(ind, ind->ix[i]))) continue;
    double *out = getSolve(i);
    for (int q = 0; q < nBase * np; ++q) out[sensOff + q] = R_NaN;
  }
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
  const bool seeded = rk4sSeedActive();
  // the rx__sens_* slots of a slot-less expansion would be written past the row
  const bool slots = !seeded && sensOff >= 0 && sensOff + nBase * np <= eff;

  // the transpose chains segments at events: an event without a re-init
  // (istateReset = FALSE) is not in the recorded map
  if (!rx->istateReset) {
    rxSolveWarnPush(ind->id, "liblsodaadj needs istateReset = TRUE; its sensitivities are NaN");
    ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
    lsAdjNanSlots(op, ind, nBase, np, sensOff);
    return;
  }

  // ---- forward: run the ordinary liblsoda solve, with recording hooks on -------
  lsAdjSteps.clear();
  lsAdjSegs.clear();
  _lsSsKind = 0; _lsSsBolusIi = 0.0; _lsSsCmt = -1; _lsSsT = 0.0;   // reset the sticky ss snapshot
  _lsSsY.clear();
  _lsSsFixed = 0; _lsSsFixW = 0.0; _lsSsFixW2 = 0.0;
  _lsSsDur = _lsSsDur2 = _lsSsRate = _lsSsRate2 = 0.0;
  lsAdjNbase = nBase;
  // S-jump (lsSJLoad in the ctx set-up, for a seeded solve with slice pair directions whose
  // tangents are base states); the model f of its records; cleared on return
  struct lsSJScope {
    t_dydt d0;
    lsSJScope() : d0(_rxAdjLagDydt) {}
    ~lsSJScope() { _rxAdjLagDydt = d0; lsSJWant = false; lsSJ.on = lsSJ.bad = false; lsSJ.recs.clear(); }
  } _lsSJScope;
  lsSJ.on = lsSJ.bad = false; lsSJ.recs.clear(); lsSJ.wins.clear();
  lsSJWant = seeded && rk4sAdj().pairNDir > 0 && rk4sAdj().pairNRec == nBase;
  lsSJSub = cSub; lsSJNrec = nBase;
  if (lsSJWant) _rxAdjLagDydt = c_dydt;
  lsAdjActive = true;                 // ind_liblsoda0 installs the ctx hooks
  lsAdjInd = ind;
  ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
  lsAdjActive = false;
  lsAdjInd = NULL;
  lsSJWant = false;
  const bool sjOn = lsSJ.on;
  if (sjOn) _lsStSJ.fetch_add(1, std::memory_order_relaxed);
  if (sjOn && lsSJ.dep && ind->extraDoseN[0] > 0) lsSJ.bad = true;   // (doses outside the event loop)
  if (!lsAdjSegs.empty()) lsAdjSegs.back().stepEnd = lsAdjSteps.size();   // close the final segment
  _lsStStep.fetch_add((long)lsAdjSteps.size(), std::memory_order_relaxed);
  if (_lsAdjSchedMode == 1) { _lsAdjSchedSteps = lsAdjSteps; _lsAdjSchedSegs = lsAdjSegs; }

  // this subject's failure, not op->badSolve, which any subject's sets
  if (ind->rc[0] < 0 || ind->err != 0) return;
  // the transpose needs F_X / F_p (the dense lhs) and, unseeded, the output slots
  if ((!seeded && !slots) || fxOff < 0 || fpOff < 0) return;
  if (lsAdjSteps.empty() || lsAdjSegs.empty()) {   // no step taken: still at the initial conditions
    if (slots) rk4sIniOnlyFill(op, ind, cSub, nBase, np, sensOff);
    return;                                        // (seeded mode refuses it: ok = 0)
  }
  size_t nStep = lsAdjSteps.size();
  const int nSeg = (int)lsAdjSegs.size();

  // Reconstruct the jumps opening each segment from the records at its start time, in
  // the order the forward applied them (seg 0 included, for a modeled-F/lag dose or a
  // replace at t0).  Additive boluses (dPhi/dy=I) carry the modeled F/alag quadrature;
  // reset/replace/multiply get their exact dual.  An observation at that time reads the
  // state after the jumps sorted before it (obsJumpK).  A restart segment has no event.
  const int nAll = ind->n_all_times;
  const int first = (rxNewindFirst(ind) == 2);   // the subject's first record (newind == 1): slot 0, or 1 after the evid 9 start
  std::vector<int> obsJumpK(nAll, -1);
  // base rows of the model's f at (t, z) (other states 0); the infusion rate cancels in
  // a difference
  std::vector<double> mfY(eff, 0.0), mfD(eff, 0.0);
  auto lsModelF = [&](double t, const double *z, double *out) {
    std::fill(mfY.begin(), mfY.end(), 0.0);
    for (int b = 0; b < nBase; ++b) mfY[b] = z[b];
    int evSave = ind->_atEventTime, neqA[2] = {eff, cSub};
    c_dydt(neqA, t, mfY.data(), mfD.data());
    ind->_atEventTime = evSave;
    for (int b = 0; b < nBase; ++b) out[b] = mfD[b];
  };
  std::vector<int> recOfI(nAll, -1);   // S-jump record of an all-times index
  if (sjOn) for (size_t r = 0; r < lsSJRecI.size(); ++r) if (lsSJRecI[r] >= 0 && lsSJRecI[r] < nAll) recOfI[lsSJRecI[r]] = (int)r;
  for (int sg = 0; sg < nSeg; ++sg) {
    if (lsAdjSegs[sg].restart) continue;
    double t0 = lsAdjSegs[sg].t0;
    std::vector<lsAdjJump> &J = lsAdjSegs[sg].jumps;
    for (int i = 0; i < nAll; ++i) {
      int ev = getEvid(ind, ind->ix[i]);
      if (fabs(ind->timeThread[ind->ix[i]] - t0) > 1e-8) continue;
      if (isObs(ev)) { obsJumpK[i] = (int)J.size(); continue; }
      lsAdjJump jp = {-1, -1, 1.0, 0.0, 0.0, false};
      const int ri = recOfI[i];
      if (ri >= 0 && lsSJ.recs[ri].kind != 0) {   // window switch
        jp.type = lsSJ.recs[ri].kind == 1 ? 7 : 8; jp.cmt = lsSJ.recs[ri].cmt; jp.rec = ri;
        J.push_back(jp);
        continue;
      }
      jp.rec = ri;
      if (ev == 3) jp.type = 3;
      else if (isDose(ev)) {
        int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        if (_cmt < 0 || _cmt >= nBase) continue;
        // an ss=1 dose resets the state to its steady state: earlier jumps do not reach it
        // (an observation recorded before it reads the state before this time's events)
        if (_wh0 == EVID0_SS || _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF) {
          J.clear(); jp.ss = true;
          for (int i2 = 0; i2 < i; ++i2) if (obsJumpK[i2] >= 0 && fabs(ind->timeThread[ind->ix[i2]] - t0) <= 1e-8) obsJumpK[i2] = -2;
        }
        if (_whI == 0 && _wh0 == EVID0_PHANTOM) continue;   // a phantom dose is not applied
        const double raw = getDose(ind, ind->ix[i]);
        if (_whI == 0 && _wh0 == EVID0_OFF) { jp.type = 5; jp.cmt = _cmt; jp.factor = op->inits[_cmt]; }   // y[cmt] := fixed init
        else if (_whI == 0 || _whI == EVIDF_REPLACE || _whI == EVIDF_MULT) {
          jp.type = _whI == 0 ? 0 : (_whI == EVIDF_REPLACE ? 5 : 6);
          jp.cmt = _cmt; jp.amt = raw;
          if (_whI == 0) jp.ni = 2 - (i == first);
          jp.factor = lsAdjDoseAmtF(ind, jp.ni, _cmt, raw, t0, getSolve(i));
        }
        // (modeled rate/dur infusion on/off open a segment but are not a state jump;
        //  their dR/dp dual is reconstructed as windows below, not here.)
      }
      if (jp.type >= 0) J.push_back(jp);
    }
    // pre-jump values of the jumped compartments, undoing the jumps from y0 backwards
    // (a value a replace or reset erased is never read: its costate is 0 there)
    std::vector<double> yb(lsAdjSegs[sg].y0.begin(), lsAdjSegs[sg].y0.begin() + nBase);
    bool ybFull = true;   // yb is the whole state (no erased value undone yet)
    for (int k = (int)J.size() - 1; k >= 0; --k) {
      lsAdjJump &jp = J[k];
      if (jp.type == 3) { std::fill(yb.begin(), yb.end(), 0.0); ybFull = false; continue; }
      const int c = jp.cmt;
      if (jp.type == 0 && ybFull && op->adjDlagOff >= 0) {   // exact lag row f(y-) - f(y+)
        std::vector<double> fm(nBase), fq(nBase), ym(yb);
        ym[c] -= jp.factor;
        lsModelF(t0, yb.data(), fq.data());
        lsModelF(t0, ym.data(), fm.data());
        jp.dfl.resize(nBase);
        for (int b = 0; b < nBase; ++b) jp.dfl[b] = fm[b] - fq[b];
      }
      if (jp.type == 0) yb[c] -= jp.factor;
      else if (jp.type == 5) { yb[c] = 0.0; ybFull = false; }
      else if (jp.type == 6) { if (jp.factor != 0.0) yb[c] /= jp.factor; else { yb[c] = 0.0; ybFull = false; } }
      jp.xpre = yb[c];
    }
  }

  // S-jump: a moving bolus's lag row f(z-) - f(z+) from its record (+ the folded E_z f-:
  // S rows += L_a (J- - J+) f(z-)), and for a direction-dependent lag the x rows of J and
  // F_p at z-+ (rk4sSJump::Ev, its transpose); windows by segment
  bool sjFail = false;
  std::vector<std::vector<int> > segWin;
  if (sjOn) {
    rk4sSJump &sj = lsSJ;
    rxMemAssign(adjointSweep, sj.evIdx, sj.recs.size(), -1); sj.ev.clear();
    rk4sVjp sjv;
    bool sjvOn = false;
    std::vector<double> ek(nBase, 0.0);
    for (int sg = 0; sg < nSeg && !sjFail; ++sg)
      for (lsAdjJump &jp : lsAdjSegs[sg].jumps) {
        if (jp.type != 0 || jp.rec < 0) continue;
        const int c = jp.cmt;
        bool mv = sj.lagAt(c);
        for (int p = 0; !sj.dlag.empty() && p < np; ++p) mv = mv || sj.dlag[(size_t)c * np + p] != 0.0;
        if (!mv) continue;
        const rk4sEvRec &r = sj.recs[jp.rec];
        rxMemResize(adjointSweep, jp.dfl, nBase);
        for (int k = 0; k < nBase; ++k) jp.dfl[k] = r.fm[k] - r.fp[k];
        if (!sj.lagAt(c)) continue;
        if (!sjvOn) { sjv.init(ind, cSub, nBase, np, eff, false); sjvOn = true; }
        if (!sjv.on) { sjFail = true; break; }
        rk4sSJump::Ev E;
        rk4sSJEvBuild(sj, sjv, r, c, nBase, np, ek, jp.dfl.data(), E);
        sj.evIdx[jp.rec] = (int)sj.ev.size();
        sj.ev.push_back(E);
      }
    rxMemAssign(adjointSweep, segWin, nSeg, std::vector<int>());
    for (size_t w = 0; w < sj.wins.size(); ++w) {
      const rk4sWin &W = sj.wins[w];
      const size_t off = W.off == (size_t)-1 ? (size_t)nSeg : std::min(W.off, (size_t)nSeg);
      for (size_t g = W.on; g < off; ++g) segWin[g].push_back((int)w);
    }
  }

  // The segment the ss=1 steady state opened (the snapshot's time): 0 when it starts the
  // window; an interior one replaces the state there with Y_ss(p) (one ss time)
  int lsSsSeg = -1;
  if (_lsSsKind != 0)
    for (int sg = 0; sg < nSeg; ++sg)
      if (!lsAdjSegs[sg].restart && fabs(lsAdjSegs[sg].t0 - _lsSsT) < 1e-8) { lsSsSeg = sg; break; }
  const bool ssAtStart = lsSsSeg == 0;
  // an ss dose at the last record time opens no segment: its observations there read it
  const bool ssAtLast = _lsSsKind != 0 && lsSsSeg < 0 && (int)_lsSsY.size() >= nBase && _lsSsT > lsAdjSegs.back().t0 + 1e-9;
  const int ssSeg = lsSsSeg >= 0 ? lsSsSeg : 0;
  // the steady state's starting state (right after the ss dose, before later same-time events)
  const double ssT0 = ssAtLast ? _lsSsT : lsAdjSegs[ssSeg].t0;
  const double *ssY0 = ((int)_lsSsY.size() >= nBase && (lsSsSeg >= 0 || ssAtLast)) ? _lsSsY.data() : lsAdjSegs[ssSeg].y0.data();
  // An ss = 1 fixed infusion longer than ii: the infusions of the n earlier periods are
  // still running at the ss time and end at t_ss + offTime + (k-1)*ii, by pushed stops
  // that are not event-table records.  Each carries the dF dual of a fixed window: a
  // fixed dur's forcing until its end, or a fixed rate's off-boundary term.
  if (lsSsSeg >= 0 && _lsSsKind == 1 && _lsSsFixed != 0 && op->adjDfOff >= 0 && _lsSsRate2 > 0.0 &&
      _lsSsRate > _lsSsRate2 && _lsSsCmt >= 0 && _lsSsCmt < nBase && !(sjOn && lsSJ.winAt(_lsSsCmt))) {
    const int c = _lsSsCmt;
    const double r1 = _lsSsRate - _lsSsRate2, ii = _lsSsDur + _lsSsDur2;
    const int nEarly = (int)floor(_lsSsRate2 / r1 + 0.5);
    const double full = _lsSsDur + nEarly * ii;
    std::vector<double> _y(eff, 0.0);
    for (int b = 0; b < nBase; ++b) _y[b] = lsAdjSegs[lsSsSeg].y0[b];
    const double f = getAmt(ind, ind->id, c, 1.0, _lsSsT, _y.data());
    if (f != 0.0)
      for (int k = 1; k <= nEarly; ++k) {
        const double tEnd = _lsSsT + _lsSsDur + (k - 1) * ii;
        for (int sg = lsSsSeg; sg < nSeg; ++sg) {
          if (lsAdjSegs[sg].t0 >= tEnd - 1e-8) {
            if (_lsSsFixed == 1 && fabs(lsAdjSegs[sg].t0 - tEnd) < 1e-8 && !lsAdjSegs[sg].restart)
              lsAdjAddW(lsAdjSegs[sg].offDfFac, nBase, c, r1 * full / f);
            break;
          }
          if (_lsSsFixed == 2) lsAdjAddW(lsAdjSegs[sg].infDfMult, nBase, c, r1 / f);
        }
      }
  }

  // An infusion start/stop opening a segment changes the rate into its cmt by the
  // jump in InfusionRate across the segment boundary.  A modeled alag() moves that
  // time; a modeled F scales a fixed-dur rate (forcing rawRate*dF over the window) or
  // stretches a fixed-rate window (amtRaw*dF at its off boundary).
  if (op->adjDlagOff >= 0 || op->adjDfOff >= 0) {
    // open fixed windows: cmt, start key, first segment, raw rate, fixed dur or rate
    struct lsFxWin { int cmt, key; int seg; double raw; bool isDur; };
    std::vector<lsFxWin> fxOpen;
    int sgPrev = -1;   // the last event segment (restart segments open at no event)
    for (int sg = 0; sg < nSeg; ++sg) {
      lsAdjSeg &Sg = lsAdjSegs[sg];
      if (Sg.restart) continue;
      const int sgP = sgPrev;
      sgPrev = sg;
      if ((int)Sg.infRate.size() != nBase) continue;
      for (int i = 0; i < nAll; ++i) {
        if (fabs(ind->timeThread[ind->ix[i]] - Sg.t0) > 1e-8) continue;
        int ev = getEvid(ind, ind->ix[i]);
        int c = rk4sInfusionEventCmt(ev, nBase, true);
        if (c < 0 || (sjOn && lsSJ.winAt(c))) continue;
        double prev = (sgP >= 0 && (int)lsAdjSegs[sgP].infRate.size() == nBase) ? lsAdjSegs[sgP].infRate[c] : 0.0;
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
          for (int s2 = W.seg; s2 < sg; ++s2) lsAdjAddW(lsAdjSegs[s2].infDfMult, nBase, c, W.raw);
        } else {
          lsAdjAddW(Sg.offDfFac, nBase, c, W.raw * (Sg.t0 - lsAdjSegs[W.seg].t0) / f);
        }
      }
    }
    // a fixed-dur window still open when the solve ends (its stop lies past the
    // last record solved) forces every remaining segment
    for (size_t w = 0; w < fxOpen.size(); ++w)
      if (fxOpen[w].isDur)
        for (int s2 = fxOpen[w].seg; s2 < nSeg; ++s2) lsAdjAddW(lsAdjSegs[s2].infDfMult, nBase, fxOpen[w].cmt, fxOpen[w].raw);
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
    if ((_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) && _cmt >= 0 && _cmt < nBase && op->adjDrateOff >= 0 &&
        !(sjOn && lsSJ.winAt(_cmt))) {   // (S-jump windows carry their own terms)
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
      for (int sg = 0; sg < nSeg; ++sg) {
        double t0s = lsAdjSegs[sg].t0;
        if (t0s >= tOn - 1e-8 && t0s < tOff - 1e-8) {
          lsAdjAddW(lsAdjSegs[sg].infDurMult, nBase, _cmt, durMult);
          if (isDur && op->adjDfOff >= 0) lsAdjAddW(lsAdjSegs[sg].infDfMult, nBase, _cmt, amtRaw / (tOff - tOn));
        } else if (!lsAdjSegs[sg].restart && fabs(t0s - tOff) < 1e-8) {
          lsAdjAddW(lsAdjSegs[sg].offFac, nBase, _cmt, -(amt / R) * durMult);
          if (!isDur && op->adjDfOff >= 0) lsAdjAddW(lsAdjSegs[sg].offDfFac, nBase, _cmt, amtRaw);
        }
      }
    }
  }


  std::vector<double> A(eff, 0.0);
  int maxRows = 2;
  for (size_t s = 0; s < nStep; ++s) maxRows = std::max(maxRows, std::max(lsAdjSteps[s].nq, lsAdjSteps[s].nqNext) + 1);
  const size_t nRow = (size_t)(maxRows + 2) * nBase;
  std::vector<double> lamFlat(nRow, 0.0), adjPred(nRow, 0.0), adjAcor(nBase, 0.0), acorExtra(nBase, 0.0),
    w(nBase, 0.0), Pmat((size_t)nBase * nBase, 0.0);
  std::vector<int> piv(nBase, 0);
  double *lhs = ind->lhs;

  // S-jump window forcing of a quadrature node in segment seg (costate kb incl. its weight)
  std::vector<double> sjKb(nBase, 0.0);
  auto winQ = [&](int seg, const double *kb, std::vector<double> &mu) {
    if (!sjOn || seg < 0 || seg >= (int)segWin.size()) return;
    for (int wi : segWin[seg])
      rk4sWinForce(lsSJ, lsSJ.wins[wi], kb, nBase, mu.data(), NULL, 0);
  };
  auto winQw = [&](int seg, double h, const double *wv, std::vector<double> &mu) {
    if (!sjOn || seg < 0 || seg >= (int)segWin.size() || segWin[seg].empty()) return;
    for (int c = 0; c < nBase; ++c) sjKb[c] = h * wv[c];
    winQ(seg, sjKb.data(), mu);
  };

  // Per-step linearisation (F_X, F_p, the LU of P = I - h el1 F_X and the infusion
  // forcing block), evaluated once and shared by every sweep of the subject.
  const size_t nfx = (size_t)nBase * nBase, nfp = (size_t)nBase * np;
  const bool cache = (double)nStep * (2.0 * nfx + nfp) < 2.5e7;
  std::vector<double> cFx, cLu, cFp, cDr; std::vector<int> cPiv; std::vector<char> cHave;
  if (cache) { cFx.resize(nStep * nfx); cLu.resize(nStep * nfx); cFp.resize(nStep * nfp); cPiv.resize(nStep * nBase); cHave.assign(nStep, 0); }
  // the infusion forcing block of a step (nBase x np): row c = infDurMult[c] dR_c/dp +
  // infDfMult[c] dF_c/dp at the step's state (the in-window terms of F_p)
  std::vector<double> drRow(nfp, 0.0);
  auto segInf = [&](int sg) {
    const lsAdjSeg &S = lsAdjSegs[sg];
    return (op->adjDrateOff >= 0 && !S.infDurMult.empty()) || (op->adjDfOff >= 0 && !S.infDfMult.empty());
  };
  // the forcing block from lhs (calc_lhs at the step's state) into out
  auto fbFill = [&](int sg, const double *L, double *out) {
    const lsAdjSeg &S = lsAdjSegs[sg];
    std::fill(out, out + nfp, 0.0);
    if (op->adjDrateOff >= 0 && !S.infDurMult.empty())
      for (int c = 0; c < nBase; ++c) { const double dm = S.infDurMult[c]; if (dm == 0.0) continue;
        for (int p = 0; p < np; ++p) out[(size_t)c * np + p] += dm * L[op->adjDrateOff + c * np + p]; }
    if (op->adjDfOff >= 0 && !S.infDfMult.empty())
      for (int c = 0; c < nBase; ++c) { const double dfm = S.infDfMult[c]; if (dfm == 0.0) continue;
        for (int p = 0; p < np; ++p) out[(size_t)c * np + p] += dfm * L[op->adjDfOff + c * np + p]; }
  };
  // mu += hk * fb' wv (the forcing block against the stage costate)
  auto fbQuad = [&](const double *fb, double hk, const double *wv, std::vector<double> &mu) {
    for (int c = 0; c < nBase; ++c) { const double wc = hk * wv[c]; if (wc == 0.0) continue;
      for (int p = 0; p < np; ++p) mu[p] += fb[(size_t)c * np + p] * wc; }
  };
  auto stepLin = [&](size_t n, const double *&fx, const double *&fp, const double *&lu, const int *&pv,
                     const double *&dr) {
    const lsAdjStep &st = lsAdjSteps[n];
    lsCovScope _cs(true, st.cs0, st.cs1);
    const bool inf = segInf(st.seg);
    if (cache && cHave[n]) {
      fx = &cFx[n * nfx]; fp = &cFp[n * nfp]; lu = &cLu[n * nfx]; pv = &cPiv[n * nBase];
      dr = inf ? &cDr[n * nfp] : NULL;
      return;
    }
    const double *fx0, *fp0;
    lsAdjEval(cSub, st.tn, st.y.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    double *L = cache ? &cLu[n * nfx] : Pmat.data();
    int *P = cache ? &cPiv[n * nBase] : piv.data();
    const double he = st.h * st.el[1];
    for (size_t q = 0; q < nfx; ++q) L[q] = -he * fx0[q];
    for (int a = 0; a < nBase; ++a) L[(size_t)a * nBase + a] += 1.0;
    lsLuF(L, nBase, P);
    if (inf) fbFill(st.seg, lhs, drRow.data());
    if (cache) {
      std::copy(fx0, fx0 + nfx, &cFx[n * nfx]); std::copy(fp0, fp0 + nfp, &cFp[n * nfp]);
      if (inf) { if (cDr.empty()) cDr.assign(nStep * nfp, 0.0); std::copy(drRow.begin(), drRow.end(), &cDr[n * nfp]); }
      cHave[n] = 1;
      fx = &cFx[n * nfx]; fp = &cFp[n * nfp]; dr = inf ? &cDr[n * nfp] : NULL;
    } else {
      fx = fx0; fp = fp0; dr = inf ? drRow.data() : NULL;
    }
    lu = L; pv = P;
  };
  // the infusion forcing block at step st into out
  auto drAt = [&](const lsAdjStep &st, double *out) {
    lsCovScope _cs(true, st.cs0, st.cs1);
    for (int i = 0; i < eff; ++i) A[i] = 0.0;
    for (int i = 0; i < nBase; ++i) A[i] = st.y[i];
    calc_lhs(cSub, st.tn, A.data(), lhs);
    fbFill(st.seg, lhs, out);
  };
  // Transpose one recorded step n in place on lamFlat (TRANSITION^T -> STEP^T ->
  // BRIDGE^T), accumulating the parameter quadrature into mu.  hPrevEnd for the
  // rejection bridge is segment-aware: a segment's first step bridges from its
  // own init h0, not the previous segment's last step.
  auto stepTransposeN = [&](size_t n, std::vector<double> &mu) {
    const lsAdjStep &st = lsAdjSteps[n];
    int nq = st.nq; double h = st.h;
    const double *fx = NULL, *fp = NULL, *lu = NULL, *dr = NULL; const int *pv = NULL;
    stepLin(n, fx, fp, lu, pv, dr);
    // TRANSITION^T: scaleh^T then order^T
    std::fill(acorExtra.begin(), acorExtra.end(), 0.0);
    { int nqF = st.nqNext; double rp = 1.0;
      for (int j = 1; j <= nqF + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= st.rh; }
      if (st.dOrder == 1) { double *top = &lamFlat[(size_t)(nq + 2) * nBase]; for (int c = 0; c < nBase; ++c) { acorExtra[c] += st.rInc * top[c]; top[c] = 0.0; } }
    }
    // STEP^T: UPDATE^T -> CORRECT^T -> PREDICT^T
    for (int c = 0; c < nBase; ++c) adjAcor[c] = acorExtra[c];
    std::fill(adjPred.begin(), adjPred.end(), 0.0);
    for (int j = 1; j <= nq + 1; ++j) { const double *lamj = &lamFlat[(size_t)j * nBase]; double *pj = &adjPred[(size_t)j * nBase]; double ej = st.el[j]; for (int c = 0; c < nBase; ++c) { pj[c] = lamj[c]; adjAcor[c] += ej * lamj[c]; } }
    double *p1 = &adjPred[(size_t)1 * nBase]; double *p2 = &adjPred[(size_t)2 * nBase];
    for (int c = 0; c < nBase; ++c) w[c] = adjAcor[c];
    if (nBase > 0) lsLuN(lu, nBase, pv, w.data());
    for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx[a * nBase + b] * w[a]; p1[b] += h * s; }
    for (int c = 0; c < nBase; ++c) p2[c] += -w[c];
    for (int p = 0; p < np; ++p) { double s = 0; for (int a = 0; a < nBase; ++a) s += fp[a * np + p] * w[a]; mu[p] += h * s; }
    // modeled rate()/dur() in-window forcing: inside the infusion the RHS gains +R, so
    // F_p[cmt] gains durMult*dR/dp[cmt] -> mu += h*durMult*dR/dp[cmt]*w[cmt].
    if (dr != NULL) fbQuad(dr, h, w.data(), mu);
    winQw(st.seg, h, w.data(), mu);
    for (int j = 1; j <= nq; ++j) for (int i1 = nq; i1 >= j; --i1) { double *dst = &adjPred[(size_t)(i1 + 1) * nBase]; const double *src = &adjPred[(size_t)i1 * nBase]; for (int c = 0; c < nBase; ++c) dst[c] += src[c]; }
    std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
    for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; const double *pj = &adjPred[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] = pj[c]; }
    // BRIDGE^T (segment-aware)
    double hPrevEnd = (n == lsAdjSegs[st.seg].stepBegin) ? lsAdjSegs[st.seg].h0 : lsAdjSteps[n - 1].hNext;
    double rhB = h / hPrevEnd;
    if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= rhB; } }
  };
  // bracketing step in segment seg for time t: first step with tn >= t (clamp).
  auto bracketStep = [&](int seg, double t) -> size_t {
    size_t b = lsAdjSegs[seg].stepBegin, e = lsAdjSegs[seg].stepEnd, S = b;
    while (S < e && lsAdjSteps[S].tn < t - 1e-9) ++S;
    if (S >= e) S = e - 1;
    return S;
  };
  // intdy^T: a covector on y(t) read from step S's post-transition Nordsieck
  auto intdyT = [&](std::vector<double> &rows, size_t S, double t, const double *wv) {
    int nqSeed = lsAdjSteps[S].nqNext;
    double sS = (t - lsAdjSteps[S].tn) / lsAdjSteps[S].hNext, sp = 1.0;
    for (int j = 0; j <= nqSeed; ++j) { double *lamj = &rows[(size_t)(j + 1) * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] += sp * wv[c]; sp *= sS; }
  };

  // Observation -> where its value comes from: the start of the segment it opens
  // (after the obsK[i] jumps sorted before it), or the intdy of its bracketing step.
  // boundary = the sweep index it seeds before.
  std::vector<int> obsSeg(nAll, -1), obsK(nAll, 0); std::vector<char> obsStart(nAll, 0);
  std::vector<size_t> obsStep(nAll, 0), boundary(nAll, 0);
  for (int i = 0; i < nAll; ++i) {
    if (!isObs(getEvid(ind, ind->ix[i]))) continue;
    double ti = ind->timeThread[ind->ix[i]];
    int sg = 0;
    for (int s = nSeg - 1; s >= 0; --s) if (lsAdjSegs[s].t0 <= ti + 1e-9) { sg = s; break; }
    // an empty segment (no step before the end) reads its predecessor
    while (sg > 0 && lsAdjSegs[sg].stepBegin >= lsAdjSegs[sg].stepEnd) --sg;
    obsSeg[i] = sg;
    if (fabs(ti - lsAdjSegs[sg].t0) <= 1e-9 && obsJumpK[i] == -2 && sg > 0) {
      // recorded before an ss dose at this time: the previous segment's end (and the
      // events before it at this time, as tail events)
      int sp = sg - 1;
      while (sp > 0 && lsAdjSegs[sp].stepBegin >= lsAdjSegs[sp].stepEnd) --sp;
      obsSeg[i] = sp; obsStep[i] = bracketStep(sp, ti); boundary[i] = obsStep[i] + 1;
    } else if (fabs(ti - lsAdjSegs[sg].t0) <= 1e-9) {
      obsStart[i] = 1; boundary[i] = lsAdjSegs[sg].stepBegin + 1;
      const int nJ = (int)lsAdjSegs[sg].jumps.size();
      obsK[i] = (obsJumpK[i] < 0 || obsJumpK[i] > nJ) ? nJ : obsJumpK[i];
    }
    else { obsStep[i] = bracketStep(sg, ti); boundary[i] = obsStep[i] + 1; }
  }
  // Events applied after the state an observation reads was integrated: at the last
  // record time no segment opens after them, and liblsoda takes no step past a stepless
  // reset.  The observation transposes them itself (tailJ, in the order applied) and
  // reads the intdy at the first of them (obsT).  Seeded, only the observation records
  // (evid 0: rk4sSweeps seeds no other row) read them, and a record that changes no
  // state (a zero-amount bolus) is none of them: an evid 2 row after the last observation
  // is not a tail event of anything.
  std::vector<std::vector<lsAdjJump> > tailJ(nAll);
  std::vector<double> obsT(nAll, 0.0);
  bool anyTail = false;
  for (int i = 0; i < nAll; ++i) {
    if (!isObs(getEvid(ind, ind->ix[i]))) continue;
    const double ti = ind->timeThread[ind->ix[i]];
    obsT[i] = ti;
    if (obsStart[i]) continue;
    if (seeded && getEvid(ind, ind->ix[i]) != 0) continue;   // (not seeded)
    const double tS = lsAdjSegs[obsSeg[i]].t0;
    std::vector<lsAdjJump> J;
    double tF = ti;
    bool bad = false;
    for (int j = 0; j < i; ++j) {
      const int ev = getEvid(ind, ind->ix[j]);
      const double tj = ind->timeThread[ind->ix[j]];
      if (isObs(ev) || tj <= tS + 1e-9 || tj > ti + 1e-9) continue;
      lsAdjJump jp = {-1, -1, 1.0, 0.0, 0.0, false};
      jp.rec = recOfI[j];
      if (jp.rec >= 0 && lsSJ.recs[jp.rec].kind != 0) continue;   // a window switch: no state jump
      if (jp.rec >= 0) sjFail = true;   // (a tail bolus that jumps S: not transposed here)
      if (ev == 3) jp.type = 3;
      else if (isDose(ev)) {
        int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        if (_cmt < 0 || _cmt >= nBase) continue;
        const bool ss = _wh0 == EVID0_SS || _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF;
        if (ss) {   // the steady state replaces the state: earlier jumps do not reach it
          if (!ssAtLast || fabs(tj - _lsSsT) > 1e-8) { bad = true; break; }
          J.clear(); jp.ss = true; jp.cmt = _cmt; jp.type = 9;   // (9: the ss marker of a tail)
        }
        if (_whI == 0 && _wh0 == EVID0_PHANTOM) continue;
        const double raw = getDose(ind, ind->ix[j]);
        if (!jp.ss && _whI == 0 && _wh0 == EVID0_REGULAR && raw == 0.0) continue;   // (no state jump)
        if (_whI == 0 && _wh0 == EVID0_OFF) { jp.type = 5; jp.cmt = _cmt; jp.factor = op->inits[_cmt]; }
        else if (_whI == 0 || _whI == EVIDF_REPLACE || _whI == EVIDF_MULT) {
          jp.type = _whI == 0 ? 0 : (_whI == EVIDF_REPLACE ? 5 : 6);
          jp.cmt = _cmt; jp.amt = raw;
          if (_whI == 0) jp.ni = 2 - (j == first);
          jp.factor = lsAdjDoseAmtF(ind, jp.ni, _cmt, raw, tj, getSolve(j));
        }
      }
      if (jp.type < 0) continue;
      J.push_back(jp);
      tF = std::min(tF, tj);
      if (jp.ss && jp.type == 0) { lsAdjJump m = jp; m.type = 9; m.ss = true; J.insert(J.end() - 1, m); }
    }
    if (bad || J.empty()) continue;
    // pre-jump values, undoing the jumps from the observed state backwards
    std::vector<double> yb(getSolve(i), getSolve(i) + nBase);
    for (int k = (int)J.size() - 1; k >= 0; --k) {
      lsAdjJump &jp = J[k];
      if (jp.type == 3) { std::fill(yb.begin(), yb.end(), 0.0); continue; }
      const int c = jp.cmt;
      if (jp.type == 9) continue;
      if (jp.type == 0) yb[c] -= jp.factor;
      else if (jp.type == 5) yb[c] = 0.0;
      else if (jp.type == 6) yb[c] = jp.factor != 0.0 ? yb[c] / jp.factor : 0.0;
      jp.xpre = yb[c];
    }
    tailJ[i].swap(J);
    obsT[i] = tF;
    obsStep[i] = bracketStep(obsSeg[i], tF); boundary[i] = obsStep[i] + 1;
    anyTail = true;
  }

  // Sweep state: lamFlat, pending segment-start covectors per (segment, jumps before),
  // the segment-0 costate.
  std::vector<size_t> jOff(nSeg + 1, 0);
  for (int sg = 0; sg < nSeg; ++sg) jOff[sg + 1] = jOff[sg] + lsAdjSegs[sg].jumps.size() + 1;
  std::vector<double> pendY0(jOff[nSeg] * nBase, 0.0), wY0(nBase, 0.0), lamY0(nBase, 0.0);
  std::vector<size_t> pendStep; std::vector<std::vector<double> > pendRows;
  std::vector<int> stepSeg(nStep);
  for (int sg = 0; sg < nSeg; ++sg) for (size_t n = lsAdjSegs[sg].stepBegin; n < lsAdjSegs[sg].stepEnd; ++n) stepSeg[n] = sg;
  rxAdjVec dx0V;                         // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, lsAdjSegs[0].t0, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();

  auto resetSweep = [&]() {
    std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
    std::fill(pendY0.begin(), pendY0.end(), 0.0);
    pendStep.clear(); pendRows.clear();
  };
  std::function<void(std::vector<double> &, std::vector<double> &)> ssIcF;   // ssIc (below)
  // the tail events of observation i transposed (last first) into its seed: the bolus
  // F / alag quadratures (lhs at the observed state), reset / replace / multiply duals
  auto tailT = [&](int i, std::vector<double> &sd, std::vector<double> &mu) {
    const double *fx0, *fp0;
    const double ti = ind->timeThread[ind->ix[i]];
    lsAdjEval(cSub, ti, getSolve(i), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    const double *dFb = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
    const std::vector<lsAdjJump> &J = tailJ[i];
    for (int k = (int)J.size() - 1; k >= 0; --k) {
      const lsAdjJump &jp = J[k];
      const int c = jp.cmt;
      if (jp.type == 9) {   // the ss dose: lam^T dY_ss/dp, then the state is Y_ss
        if (ssIcF) ssIcF(sd, mu);
        std::fill(sd.begin(), sd.end(), 0.0);
        return;
      }
      if (jp.type == 0) {
        if (dFb != NULL) for (int p = 0; p < np; ++p) mu[p] += jp.amt * dFb[c * np + p] * sd[c];
        if (op->adjDlagOff >= 0) {
          const double *dlag = &lhs[op->adjDlagOff];
          double sc = 0; for (int b = 0; b < nBase; ++b) sc += sd[b] * fx0[b * nBase + c];
          for (int p = 0; p < np; ++p) mu[p] += -jp.factor * dlag[c * np + p] * sc;
        }
      } else if (jp.type == 3) {
        rk4sAddIni(dx0P, sd.data(), mu.data(), nBase, np);
        std::fill(sd.begin(), sd.end(), 0.0);
        return;
      } else if (jp.type == 5) {
        if (dFb != NULL) for (int p = 0; p < np; ++p) mu[p] += jp.amt * dFb[c * np + p] * sd[c];
        sd[c] = 0.0;
      } else if (jp.type == 6) {
        if (dFb != NULL) for (int p = 0; p < np; ++p) mu[p] += jp.xpre * jp.amt * dFb[c * np + p] * sd[c];
        sd[c] *= jp.factor;
      }
    }
  };
  // seed: observation i's covector (zeroed: the costate lives in lamFlat)
  auto seedJ = [&](int i, size_t s, std::vector<double> &seed, std::vector<double> &mu) {
    (void)s; (void)mu;
    if (obsSeg[i] < 0) { std::fill(seed.begin(), seed.end(), 0.0); return; }
    if (obsStart[i]) { double *py = &pendY0[(jOff[obsSeg[i]] + obsK[i]) * nBase]; for (int c = 0; c < nBase; ++c) py[c] += seed[c]; }
    else {
      if (!tailJ[i].empty()) tailT(i, seed, mu);
      intdyT(lamFlat, obsStep[i], obsT[i], seed.data());
    }
    std::fill(seed.begin(), seed.end(), 0.0);
  };
  auto stepT = [&](size_t n, std::vector<double> &lam, std::vector<double> &mu) {
    (void)lam;
    for (size_t q = 0; q < pendStep.size(); ++q) if (pendStep[q] == n) {
      for (size_t c = 0; c < nRow; ++c) lamFlat[c] += pendRows[q][c];
      pendStep[q] = (size_t)-1;
    }
    stepTransposeN(n, mu);
  };
  // Segment start (after its first step's transpose): lamFlat is the costate of the
  // initial Nordsieck [y0, h0 f(y0)] -> lam_y0 = lam1 + h0 J0^T lam2 (+ observations
  // of y0), the init quadrature, then the jumps at t0 transposed in reverse order (with
  // their quadratures and the observations sorted between them), then intdy^T into the
  // previous segment (segment 0: the window-start costate wY0).
  std::vector<double> sgFb(nfp, 0.0);   // segStart: its infusion forcing block
  rxAdjVec dF1;                         // segStart: a first-record bolus's dF/dp (newind = 1)
  auto segStart = [&](int seg, std::vector<double> &mu) {
    const lsAdjSeg &Sg = lsAdjSegs[seg];
    const double *fx0, *fp0;
    const double *lam1 = &lamFlat[(size_t)1 * nBase];
    const double *lam2 = &lamFlat[(size_t)2 * nBase];
    const int nJmp = (int)Sg.jumps.size();
    const double *pend = &pendY0[jOff[seg] * nBase];
    // a first-record bolus's dF/dp is read with newind = 1 (before the lhs of the init)
    bool firstB = false;
    for (const lsAdjJump &jp : Sg.jumps) firstB = firstB || jp.ni == 1;
    if (firstB && op->adjDfOff >= 0) lsAdjDfFirst(cSub, ind, op, Sg.t0, Sg.y0.data(), nBase, np, eff, A.data(), lhs, dF1);
    const bool cs = Sg.cs0 != Sg.cs1;
    {   // the init h0 f(y0), in the scope of the lsoda call that made it
      lsCovScope _cs(cs, Sg.cs0, Sg.cs1);
      lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      for (int p = 0; p < np; ++p) { double s = 0; for (int c = 0; c < nBase; ++c) s += fp0[c * np + p] * lam2[c]; mu[p] += Sg.h0 * s; }
      winQw(seg, Sg.h0, lam2, mu);   // (window forcing in h0 f(y0))
      if (segInf(seg)) {   // infusion forcing in h0 f(y0)
        fbFill(seg, lhs, sgFb.data());
        fbQuad(sgFb.data(), Sg.h0, lam2, mu);
      }
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx0[a * nBase + b] * lam2[a]; lamY0[b] = lam1[b] + Sg.h0 * s + pend[(size_t)nJmp * nBase + b]; }
    }
    // the jumps at t0 read the record's own covariates (the event code runs unscoped)
    if (cs) lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    const double *L = lhs;
    const double *dFb = op->adjDfOff >= 0 ? &L[op->adjDfOff] : NULL;
    std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
    // infusion OFF-boundary transversality: the off time t_on+F*amt/R shifts with R
    // (and F) -> mu += (-F*amt/R*durMult)*dR/dp[cmt]*lam_cmt(t_off) (+ offDfFac*dF/dp);
    // a lagged infusion start/stop moves the rate change: mu += -dR*dlag/dp*lam_cmt
    if (op->adjDrateOff >= 0 && !Sg.offFac.empty()) { const double *dR = &L[op->adjDrateOff];
      for (int oc = 0; oc < nBase; ++oc) { if (Sg.offFac[oc] == 0.0) continue;
        for (int p = 0; p < np; ++p) mu[p] += Sg.offFac[oc] * dR[oc * np + p] * lamY0[oc]; } }
    if (op->adjDfOff >= 0 && !Sg.offDfFac.empty()) { const double *dF = &L[op->adjDfOff];
      for (int oc = 0; oc < nBase; ++oc) { if (Sg.offDfFac[oc] == 0.0) continue;
        for (int p = 0; p < np; ++p) mu[p] += Sg.offDfFac[oc] * dF[oc * np + p] * lamY0[oc]; } }
    if (op->adjDlagOff >= 0 && !Sg.lagRate.empty()) { const double *dlag = &L[op->adjDlagOff];
      for (int c = 0; c < nBase; ++c) if (Sg.lagRate[c] != 0.0)
        for (int p = 0; p < np; ++p) mu[p] += -Sg.lagRate[c] * dlag[c * np + p] * lamY0[c]; }
    for (int k = nJmp - 1; k >= 0; --k) {
      const lsAdjJump &jp = Sg.jumps[k];
      const int c = jp.cmt;
      if (jp.type == 0 && c >= 0) {
        // event dPhi/dp explicit-parameter quadrature: modeled F -> mu += amt*dF/dp*lam[c];
        // alag -> mu += -amt*dlag/dp*(lam^T F_X[:,c]).
        // (lag: lam^T (f(y-) - f(y+)) dlag/dp, or its linearization -F amt lam^T F_X[:,c])
        double amt = jp.amt;
        if (dFb != NULL) { const double *dF = jp.ni == 1 ? dF1.data() : dFb; for (int p = 0; p < np; ++p) mu[p] += amt * dF[c * np + p] * lamY0[c]; }
        if (op->adjDlagOff >= 0) { const double *dlag = &L[op->adjDlagOff];
          double sc = 0;
          if (!jp.dfl.empty()) for (int i = 0; i < nBase; ++i) sc += lamY0[i] * jp.dfl[i];
          else { for (int i = 0; i < nBase; ++i) sc += lamY0[i] * fx0[i * nBase + c]; sc *= -jp.factor; }
          for (int p = 0; p < np; ++p) mu[p] += dlag[c * np + p] * sc; }
        if (sjOn) {   // the S jump: its p-terms and lambda_x += v'(J- - J+) (last)
          rk4s_dose d; d.cmt = c; d.amt = amt; d.type = 0;
          lsSJ.transpose(jp.rec >= 0 ? (size_t)jp.rec : (size_t)-1, d, lamY0, mu, dFb);
        }
      } else if ((jp.type == 7 || jp.type == 8) && jp.rec >= 0) {   // window switch (lambda continuous)
        rk4s_dose d; d.cmt = c; d.amt = 0.0; d.type = jp.type == 7 ? RK4S_DOSE_WIN_ON : RK4S_DOSE_WIN_OFF; d.ev = jp.rec;
        lsSJ.winTranspose(d, lamY0, mu);
      } else if (jp.type == 3) {   // reset: y := inits(p)
        rk4sAddIni(dx0P, lamY0.data(), mu.data(), nBase, np);
        std::fill(lamY0.begin(), lamY0.end(), 0.0);
      } else if (jp.type == 5 && c >= 0) {   // y[c] := F amt
        if (dFb != NULL) { const double *dF = dFb; for (int p = 0; p < np; ++p) mu[p] += jp.amt * dF[c * np + p] * lamY0[c]; }
        lamY0[c] = 0.0;
      } else if (jp.type == 6 && c >= 0) {   // y[c] *= F amt
        if (dFb != NULL) { const double *dF = dFb; for (int p = 0; p < np; ++p) mu[p] += jp.xpre * jp.amt * dF[c * np + p] * lamY0[c]; }
        lamY0[c] *= jp.factor;
      }
      for (int b = 0; b < nBase; ++b) lamY0[b] += pend[(size_t)k * nBase + b];
    }
    if (seg == 0) { wY0 = lamY0; return; }
    if (seg == lsSsSeg && ssIcF) {   // an interior ss=1: the state became Y_ss(p)
      ssIcF(lamY0, mu);
      std::fill(lamY0.begin(), lamY0.end(), 0.0);
    }
    size_t Sp = bracketStep(seg - 1, Sg.t0);
    if (Sp + 1 == Sg.stepBegin) {
      intdyT(lamFlat, Sp, Sg.t0, lamY0.data());
    } else {
      pendStep.push_back(Sp); pendRows.push_back(std::vector<double>(nRow, 0.0));
      intdyT(pendRows.back(), Sp, Sg.t0, lamY0.data());
    }
  };
  auto interior = [&](size_t n, std::vector<double> &lam, std::vector<double> &mu) {
    (void)lam;
    int sg = stepSeg[n];
    if (n == lsAdjSegs[sg].stepBegin) segStart(sg, mu);
  };

  // Continuous-infusion steady state (kind 2): seg-0 y0 is the constant Y_ss with
  // dY_ss/dp = -J^{-1} df/dp, so the missing IC contribution is -(J^{-T} lam)^T df/dp.
  bool ssContLL = (_lsSsKind == 2) && nBase > 0, ssJSing = false;
  std::vector<double> ssFXc, ssFP; std::vector<int> ssPiv;
  if (ssContLL) {
    const double *fx0, *fp0;
    lsAdjEval(cSub, ssT0, ssY0, nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    ssFXc.assign(fx0, fx0 + (size_t)nBase * nBase);
    ssFP.assign(fp0, fp0 + (size_t)nBase * np);
    ssPiv.resize(nBase);
    if (!luFactor(ssFXc.data(), nBase, ssPiv.data())) { ssContLL = false; ssJSing = true; }   // singular J: declined
  }

  // ss=1 bolus / fixed-rate finite infusion: re-record one period from y0 with a dop853
  // tableau and reuse the shared rk4sSsIc series (the monodromy fixed point).
  rk4sSsIc lsIc; bool lsMono = false; rk4s_rec lsSsRec;
  if (!ssContLL && op->adjoint && nBase > 0 && _lsSsKind == 1) {
    int neqOde = op->neq - op->numLin - op->numLinSens - op->numLinCarry;
    int neq2[2]; neq2[0] = eff; neq2[1] = cSub;
    rksTableau Tss = rksGetTableau(200);            // dop853 explicit tableau
    std::vector<double> y0(ssY0, ssY0 + nBase), ssScr;
    y0.resize(eff, 0.0);
    bool recorded = false; size_t lsSsOnSteps = 0;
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
          if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - ssT0) > 1e-8) continue;
          int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_wh0 != EVID0_SS && _wh0 != EVID0_SSINF) continue;
          if (_whI == 0 && _cmt >= 0 && _cmt < nBase) { ssBCmt = _cmt; ssBAmt = getDose(ind, ind->ix[i]); }
          else if (_whI != 0 && getDose(ind, ind->ix[i]) > 0) ssBCmt = -1;   // a later ss infusion start
        }
        if (ssBCmt >= 0) {
          lsIc.loadDF(cSub, ind, op, ssT0, ssY0, Asc);
          if (!lsIc.dFv.empty()) { lsIc.fFrom = 1; lsIc.wsFCmt = ssBCmt; lsIc.wsFAmt = ssBAmt; }   // (the window dose: its seg-0 jump)
        }
      }
    }
  }
  // the ss=1 steady-state terms of the costate lam just after the steady state
  // (lam^T dY_ss/dp): at the window start, or at an interior ss segment
  auto ssIc = [&](std::vector<double> &lam, std::vector<double> &mu) {
    if (ssContLL) {                       // continuous-infusion linear-solve IC term
      std::vector<double> wv(lam);
      luSolveT(ssFXc.data(), nBase, ssPiv.data(), wv.data());
      for (int p = 0; p < np; ++p) { double s = 0; for (int j = 0; j < nBase; ++j) s += wv[j] * ssFP[j * np + p]; mu[p] -= s; }
    }
    if (lsMono) lsIc.applyWindowIC(lam, mu);   // bolus / periodic-infusion monodromy IC
  };
  // window start: the steady-state or model initial-condition terms of lam(t0)
  auto fin = [&](std::vector<double> &lam, std::vector<double> &mu) {
    (void)lam;
    if (ssAtStart) ssIc(wY0, mu);
    else {   // window start t0 from the model initial conditions
      rk4sAddIni(dx0P, wY0.data(), mu.data(), nBase, np);
    }
    resetSweep();
  };

  ssIcF = ssIc;

  // cases the seeded transpose does not cover: declined (ok stays 0); the slot columns
  // keep their behaviour
  if (seeded) {
    const char *why = NULL;
    int nSs1 = 0; double tSs1 = R_NaN; bool ss2 = false, ssLag = false;
    for (int i = 0; i < nAll; ++i) {
      int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev) || !isDose(ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_wh0 == EVID0_SS0 || _wh0 == EVID0_SS20) ssLag = true;   // (the lagged ss split)
      if (_wh0 == EVID0_SS2 || _wh0 == EVID0_SS20) ss2 = true;
      else if ((_wh0 == EVID0_SS || _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF) &&
               (_whI == 0 || getDose(ind, ind->ix[i]) > 0.0)) {   // (not an infusion's off record)
        double ti = ind->timeThread[ind->ix[i]];
        if (nSs1 == 0 || ti != tSs1) { ++nSs1; tSs1 = ti; }
      }
    }
    if (op->hasDelay) why = "liblsodaadj has no delay() term";
    else if (ssLag) why = "liblsodaadj does not chain the lag advance of a lagged ss dose";
    else if (ss2 || nSs1 > 1) why = "liblsodaadj covers one ss=1 dose only (no ss=2 or second ss=1)";
    else if (nSs1 > 0 && _adjSSinfModeled < 0) why = "liblsodaadj does not cover a modeled ss infusion";
    else if (ssJSing) why = "singular Jacobian at the constant steady state";
    else if (lsSJ.bad || sjFail) why = "liblsodaadj's S-jump does not cover an event of this subject";
    else if (_lsSsKind == 1) why = "the seeded liblsodaadj has no exact steady-state term for an ss=1 bolus or periodic infusion";
    if (why != NULL) { rxSolveWarnPush(ind->id, "adjoint sensitivities declined: %s", why); return; }
  }
  if (seeded) {
    // one backward sweep, all observations at once (rk4sSweeps)
    rk4s_dde dde0; std::vector<rk4s_dose> noDoses;
    resetSweep();
    rk4sSweeps(op, ind, cSub, nStep, nBase, np, sensOff, boundary, dde0, noDoses, stepT, seedJ, interior, fin);
  } else {
    // rx__sens_* slots: one sweep per (observation, state)
    std::vector<double> mu(np, 0.0), seed(nBase), lam0(nBase, 0.0);
    for (int i = 0; i < nAll; ++i) {
      if (obsSeg[i] < 0) continue;
      double *out = getSolve(i);
      for (int k = 0; k < nBase; ++k) {
        std::fill(mu.begin(), mu.end(), 0.0);
        resetSweep();
        for (int c = 0; c < nBase; ++c) seed[c] = (c == k) ? 1.0 : 0.0;
        seedJ(i, boundary[i], seed, mu);
        for (size_t s = boundary[i]; s >= 1; --s) { stepT(s - 1, lam0, mu); interior(s - 1, lam0, mu); }
        fin(lam0, mu);
        for (int p = 0; p < np; ++p) out[sensOff + k * np + p] = mu[p];
      }
    }
  }

  // ---- Self-check (RX_LSADJ_SELFCHECK=1 or .rxLsodaAdjOpt(check = 1)): replays on
  // the recorded schedule with an exactly solved corrector -- the primal replay vs
  // liblsoda's recorded y (step-map model; roundoff when polished) and, with slots,
  // the adjoint vs the replay's forward sensitivities (exact-transpose property).
  // Both are relative to each column's largest magnitude.  Skipped for infusion
  // models (the replay dydt lacks the runtime infusion rate).
  const bool doCheck = !sjOn && !anyTail && lsSsSeg <= 0 && (_lsAdjCheck != 0 || getenv("RX_LSADJ_SELFCHECK") != NULL);
  if (doCheck && hasInfusion) {
    if (getenv("RX_LSADJ_SELFCHECK")) REprintf("[lsadj] self-check skipped (infusion forcing not modeled in the replay)\n");
  } else if (doCheck) {
    int R = maxRows;
    std::vector<double> yhP((size_t)(R + 2) * nBase, 0.0);
    std::vector<double> YHS((size_t)(R + 2) * nBase * np, 0.0);
    std::vector<double> rhs((size_t)nBase * np), dac((size_t)nBase * np), P2(Pmat);
    std::vector<double> yPred(nBase), acor(nBase), fEval(eff, 0.0), Aw(eff, 0.0);
    std::vector<double> Sin((size_t)nBase * np, 0.0);   // incoming state sensitivity
    auto SX = [&](int row, int c){ return (size_t)row * nBase + c; };
    auto IDX = [&](int row, int c, int p){ return ((size_t)row * nBase + c) * np + p; };
    int neqP[2]; neqP[0] = eff; neqP[1] = cSub;
    std::vector<double> yScale(nBase, 0.0), sScale((size_t)nBase * np, 0.0), sRep((size_t)nAll * nBase * np, 0.0);
    double worstPrimal = 0.0;
    for (size_t n = 0; n < nStep; ++n) for (int c = 0; c < nBase; ++c) yScale[c] = std::max(yScale[c], fabs(lsAdjSteps[n].y[c]));
    // forward replay, segment by segment (re-init the Nordsieck at each; carry the
    // state sensitivity Sin across the segment boundary).
    for (int sg = 0; sg < nSeg; ++sg) {
      const lsAdjSeg &Sg = lsAdjSegs[sg];
      std::fill(yhP.begin(), yhP.end(), 0.0);
      std::fill(YHS.begin(), YHS.end(), 0.0);
      const double *fx0, *fp0;
      rxAdjVec dF1c;   // a first-record bolus's dF/dp (newind = 1)
      bool firstB = false;
      for (const lsAdjJump &jp : Sg.jumps) firstB = firstB || jp.ni == 1;
      if (firstB && op->adjDfOff >= 0) lsAdjDfFirst(cSub, ind, op, Sg.t0, Sg.y0.data(), nBase, np, eff, A.data(), lhs, dF1c);
      lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      for (int c = 0; c < nBase; ++c) yhP[SX(1, c)] = Sg.y0[c];
      for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
      for (int c = 0; c < nBase; ++c) Aw[c] = Sg.y0[c];
      { lsCovScope _cs(true, Sg.cs0, Sg.cs1); dydt(neqP, Sg.t0, Aw.data(), fEval.data()); }
      for (int c = 0; c < nBase; ++c) yhP[SX(2, c)] = Sg.h0 * fEval[c];
      // yh0 sens: row1 = dPhi/dy * Sin (the jumps at t0 in order), row2 = h0*(J*row1 + Fp)
      if (sg == 0) std::fill(Sin.begin(), Sin.end(), 0.0);
      if (sg == 0 && _lsSsKind == 0 && dx0P) for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) Sin[(size_t)c * np + p] = dx0P[c * np + p];
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = Sin[(size_t)c * np + p];
      const int nJmp = (int)Sg.jumps.size();
      for (int k = 0; k <= nJmp; ++k) {
        for (int i = 0; i < nAll; ++i) if (obsSeg[i] == sg && obsStart[i] && obsK[i] == k)
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) sRep[((size_t)i * nBase + c) * np + p] = YHS[IDX(1, c, p)];
        if (k == nJmp) break;
        const lsAdjJump &jp = Sg.jumps[k];
        if (jp.type == 3) { for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = dx0P ? dx0P[c * np + p] : 0.0; }
        else if (jp.type == 5 && jp.cmt >= 0) { const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
          for (int p = 0; p < np; ++p) YHS[IDX(1, jp.cmt, p)] = dF ? jp.amt * dF[jp.cmt * np + p] : 0.0; }
        else if (jp.type == 6 && jp.cmt >= 0) { const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
          for (int p = 0; p < np; ++p) YHS[IDX(1, jp.cmt, p)] = jp.factor * YHS[IDX(1, jp.cmt, p)] + (dF ? jp.xpre * jp.amt * dF[jp.cmt * np + p] : 0.0); }
        else if (jp.type == 0 && jp.cmt >= 0) {
          // modeled F: y0[c] += F*amt -> dy0[c]/dp += amt*dF/dp.  modeled alag: the dose
          // time shifts -> S+ = S- + (f(y-)-f(y+))*dlag/dp = S- - amt*F_X[:,c]*dlag/dp.
          int c = jp.cmt; double amt = jp.amt;
          if (op->adjDfOff >= 0) { const double *dF = jp.ni == 1 ? dF1c.data() : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] += amt * dF[c * np + p]; }
          if (op->adjDlagOff >= 0) { const double *dlag = &lhs[op->adjDlagOff];
            for (int i = 0; i < nBase; ++i) for (int p = 0; p < np; ++p)
              YHS[IDX(1, i, p)] += (jp.dfl.empty() ? -jp.factor * fx0[i * nBase + c] : jp.dfl[i]) * dlag[c * np + p]; }
        }
      }
      if (Sg.cs0 != Sg.cs1) {   // the init row in its lsoda call's scope (the jumps above: unscoped)
        lsCovScope _cs(true, Sg.cs0, Sg.cs1);
        lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      }
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
        double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx0[c * nBase + b] * YHS[IDX(1, b, p)];
        YHS[IDX(2, c, p)] = Sg.h0 * (jr + fp0[c * np + p]);
      }
      for (size_t n = Sg.stepBegin; n < Sg.stepEnd; ++n) {
        const lsAdjStep &st = lsAdjSteps[n]; int nq = st.nq; double h = st.h, el1 = st.el[1];
        lsCovScope _csS(true, st.cs0, st.cs1);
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
        for (int it = 0; it < 8; ++it) {
          for (int c = 0; c < nBase; ++c) yPred[c] = yhP[SX(1, c)] + el1 * acor[c];
          for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
          for (int c = 0; c < nBase; ++c) Aw[c] = yPred[c];
          dydt(neqP, st.tn, Aw.data(), fEval.data());
          std::vector<double> del(nBase);
          for (int c = 0; c < nBase; ++c) del[c] = h * fEval[c] - (yhP[SX(2, c)] + acor[c]);
          luSolve(P2.data(), nBase, piv.data(), del.data());
          bool small = true;
          for (int c = 0; c < nBase; ++c) { acor[c] += del[c]; if (fabs(del[c]) > 1e-16 * (fabs(acor[c]) + yScale[c])) small = false; }
          if (small) break;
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
        for (int c = 0; c < nBase; ++c) if (yScale[c] > 0) worstPrimal = std::max(worstPrimal, fabs(yhP[SX(1, c)] - st.y[c]) / yScale[c]);
        // TRANSITION (order change + scaleh)
        if (st.dOrder == 1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(nq + 2, c)] = acor[c] * st.rInc;
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(nq + 2, c, p)] = dac[(size_t)c*np+p] * st.rInc;
        }
        { double rp = 1.0; for (int j = 1; j <= st.nqNext + 1; ++j) {
            for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] *= rp;
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] *= rp;
            rp *= st.rh;
          } }
        for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) sScale[(size_t)c * np + p] = std::max(sScale[(size_t)c * np + p], fabs(YHS[IDX(1, c, p)]));
        // obs bracketed by this step: extract at post-transition Nordsieck
        for (int i = 0; i < nAll; ++i) if (obsSeg[i] == sg && !obsStart[i] && obsStep[i] == n) {
          double sS = (ind->timeThread[ind->ix[i]] - st.tn) / st.hNext;
          for (int k = 0; k < nBase; ++k) for (int p = 0; p < np; ++p) {
            double Sval = 0, sp = 1.0; for (int j = 0; j <= st.nqNext; ++j) { Sval += sp * YHS[IDX(j+1,k,p)]; sp *= sS; }
            sRep[((size_t)i * nBase + k) * np + p] = Sval;
          }
        }
      }
      // carry the state sensitivity to the next segment's start time
      if (sg + 1 < nSeg) {
        const lsAdjStep &sl = lsAdjSteps[bracketStep(sg, lsAdjSegs[sg + 1].t0)];
        double sS = (lsAdjSegs[sg + 1].t0 - sl.tn) / sl.hNext;
        for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
          double v = 0, sp = 1.0; for (int j = 0; j <= sl.nqNext; ++j) { v += sp * YHS[IDX(j + 1, c, p)]; sp *= sS; }
          Sin[(size_t)c * np + p] = v;
        }
      }
    }
    double worstSens = 0.0;
    if (slots && _lsSsKind == 0) for (int i = 0; i < nAll; ++i) if (obsSeg[i] >= 0) {
      const double *outc = getSolve(i);
      for (int q = 0; q < nBase * np; ++q) if (sScale[q] > 0)
        worstSens = std::max(worstSens, fabs(sRep[(size_t)i * nBase * np + q] - outc[sensOff + q]) / sScale[q]);
    }
    int nSwitch = 0, maxNq = 1;
    for (size_t n = 0; n < nStep; ++n) { if (n > 0 && lsAdjSteps[n].meth != lsAdjSteps[n-1].meth) ++nSwitch; maxNq = std::max(maxNq, lsAdjSteps[n].nq); }
#pragma omp critical
    {
      _lsStSens = std::max(_lsStSens, worstSens); _lsStPrimal = std::max(_lsStPrimal, worstPrimal);
      _lsStSwitch += nSwitch; _lsStMaxOrder = std::max(_lsStMaxOrder, (double)maxNq);
    }
    if (getenv("RX_LSADJ_SELFCHECK"))
      REprintf("[lsadj] max|adjoint - discrete_forward_sens| = %.3e | primal_replay_err = %.3e (relative) | nStep=%zu nSeg=%d maxOrder=%d methodSwitches=%d\n",
               worstSens, worstPrimal, nStep, nSeg, maxNq, nSwitch);
  }
}

// c_dydt_ll: the caller's model (ind_solve: the model it was handed, not the last loaded one)
extern "C" void ind_liblsodaadj(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis) {
  rx_solving_options *op = rx->op;
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0;
  opt.rtol = op->rtol2; opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep; opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN; opt.mxords = op->MXORDS;
  opt.h0 = op->H0; opt.hmax = op->hmax2; opt.hmin = op->HMIN; opt.hmxi = op->hmxi;
  ind_liblsodaadj_0(rx, op, opt, solveid, dydt_liblsoda, c_dydt, u_inis);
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
      ind_liblsodaadj_0(rx, op, opt, _id, dydt_liblsoda, dydt, update_inis);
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
