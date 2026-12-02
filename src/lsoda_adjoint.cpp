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
// buffers).  A plain liblsodaadj solve can be kept and replayed as the forward of a later
// solve (keep / replay, below); a solve of a wider model can run LSODA on its leading block
// alone (split solves); the backward runs x-only or block by block when the base is a
// forward-sensitivity system (x, S_1, ..., S_q).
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
};
// One state jump at a segment start: 0 additive bolus (dPhi/dy=I) | 3 reset (y:=inits,
// dPhi/dy=0) | 5 replace (y[cmt]:=val, row cmt 0) | 6 multiply (y[cmt]*=fac).
struct lsAdjJump {
  int type, cmt;
  double factor;             // applied F*amt: the bolus increment (0), the replaced value (5),
                             // the multiply factor alpha (6)
  double amt;                // raw amount (modeled F: d(F amt)/dp = amt dF/dp; alag)
  double xpre;               // y[cmt] just before this jump (multiply: S+ = alpha S- + xpre amt dF/dp)
  bool ss;                   // the ss=1 dose itself (its F enters every cycle)
  int ni = 2;                // the newind the forward saw at a bolus (1: the subject's first record)
  std::vector<double> dfl;   // bolus with a modeled lag: f(y-) - f(y+) (empty: not available)
};
// A segment is a maximal run of accepted steps between Nordsieck re-initialisations
// [y0, h0 f(y0)]: liblsoda's init at t0 and after each interior event (istateReset),
// and stoda's restart after >= 3 error failures (restart = true, no event).
struct lsAdjSeg {
  double t0, h0;              // segment start time and its initial step h0
  std::vector<double> y0;     // base state at segment start (post-event, yh[1])
  size_t stepBegin, stepEnd;  // [begin,end) range into lsAdjSteps
  bool restart;               // opened by stoda's error-failure restart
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
static thread_local int                  lsAdjNrec   = 0;   // states recorded per step (>= nBase when kept)
static thread_local size_t lsKeepCapN = 0;   // keep: a kept record's steps with all y (cap)
static thread_local bool lsKeepOver = false;  // it passed the cap (not kept)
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
// blockMap (.rxLsodaAdjOpt(blockMap =)): the backward's layout of a pruned (x, S_1..S_q)
// adjoint base, b * nx + i per base state (block b, 0 = x; x row i); empty: (x, S_1..S_q)
// whole blocks.  The forward-sensitivity pruning drops the structurally zero rows of S_k.
static std::vector<int> _lsAdjBlockMap;
static std::vector<lsAdjStep> _lsAdjSchedSteps;   // the recorded schedule (sched = 1)
static std::vector<lsAdjSeg>  _lsAdjSchedSegs;
static std::atomic<long> _lsStPolN(0), _lsStPolF(0), _lsStPolBad(0), _lsStRestart(0), _lsStReplayBad(0),
  _lsStStep(0), _lsStPolFloor(0);
static double _lsStSens = 0.0, _lsStPrimal = 0.0, _lsStSwitch = 0.0, _lsStMaxOrder = 0.0;
// x-only and block backward (lsAdjXo: on by default; rxode2AdjKeep what 19, 0 the full
// backward only): steps of each, and the steps of a sweep with an x size that took the full
// path (a costate beyond the x rows); flushed per solve
static int _lsAdjXo = 1;
static std::atomic<long> _lsStXo(0), _lsStXoF(0), _lsStBlk(0);
extern "C" void lsAdjXoSet(int on) { _lsAdjXo = on != 0 ? 1 : 0; }
// split solves: LSODA's history != the slaved states' after a call; slaved f evaluations,
// slaved correctors not at roundoff, slaved chord matrices; split solves solved again unsplit
// (a slaved corrector not at roundoff in the solve); slaved correctors the Newton fallback
// brought to roundoff
static std::atomic<long> _lsStSplitMis(0), _lsStTailF(0), _lsStTailBad(0), _lsStTailP(0), _lsStTailRedo(0),
  _lsStTailFix(0);
// the split solves' slaved-corrector flag and the re-solve's no-split request (lsSplitSet):
// cleared at every liblsoda solve's start but the nested re-solve's (lsNestT, set just
// before that call and consumed here), so a longjmp out of it leaves neither behind
static thread_local int lsTailBadT = 0, lsNestT = 0;
static thread_local long lsNoSplitE = 0;
// trial solves (rxode2AdjKeep what 21): while set on this thread, a liblsodaadj solve that
// has no backward (not seeded, no sensitivity slots of an adjoint layout) runs as plain
// liblsoda: LSODA's own corrector, nothing recorded or kept.  A scope like what 18: it holds
// only within the what 17 epoch it was set in (lsPlainOn)
static thread_local long lsPlainE = 0;
static inline bool lsPlainOn();

extern "C" void cfode(struct lsoda_context_t *ctx, int meth);
extern "C" void lsPolishStat(int nf, int conv) {
  _lsStPolN.fetch_add(1, std::memory_order_relaxed);
  _lsStPolF.fetch_add(nf, std::memory_order_relaxed);
  if (!conv) _lsStPolBad.fetch_add(1, std::memory_order_relaxed);
  if (conv == 2) _lsStPolFloor.fetch_add(1, std::memory_order_relaxed);
}

extern "C" int lsAdjIsActive(void) { return lsAdjActive ? 1 : 0; }
extern "C" void lsAdjSetActive(int a) { lsAdjActive = (a != 0); }
// plain liblsoda: no recording left from a solve an error left
extern "C" void lsAdjPlainReset(void) {
  lsAdjActive = false;
  if (lsNestT) lsNestT = 0;
  else { lsNoSplitE = 0; lsTailBadT = 0; }
}

// yh[j] *= rh^(j-1), j = 2..nq+1 (scaleh)
static inline void lsAdjScaleRows(struct lsoda_context_t *ctx, int nq, double rh) {
  if (rh == 1.0) return;
  double r = 1.0;
  for (int j = 2; j <= nq + 1; ++j) { r *= rh; for (int i = 1; i <= ctx->neq; ++i) _rxC(yh)[j][i] *= r; }
}

// yh[1] of the leading lsAdjNrec states (>= nBase; fewer when the solve has fewer: the
// leading block of a split solve, whose trailing states lsTailRun appends)
static thread_local int lsAdjBlkNx = 0;   // the forward's block x size (blocks = -1)
static thread_local int lsSplitNY = 0;   // a split solve's recorded width (lsTailRun appends)
static inline void lsAdjRecY(struct lsoda_context_t *ctx, std::vector<double> &y) {
  const int n = std::min(ctx->neq, std::max(lsAdjNbase, std::min(lsAdjNrec, ctx->neq)));
  if (lsSplitOn) y.reserve((size_t)lsSplitNY);
  rxMemResize(adjointSweep, y, n);
  for (int i = 1; i <= n; ++i) y[i - 1] = _rxC(yh)[1][i];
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
  lsAdjSteps.push_back(std::move(s));
  if (lsKeepCapN != 0 && lsAdjSteps.size() >= lsKeepCapN) {   // a kept record past its cap:
    lsAdjNrec = lsAdjNbase; lsKeepCapN = 0; lsKeepOver = true;   // not kept, no more y
  }
}

// Schedule replay (stoda hooks): where 0 before an attempt sets the recorded
// method/order/step (and a recorded restart), 2 accepts the step, 1 applies the
// recorded transition after the update.  The cursor is the live recording.
// where 0: the recorded restart (if one begins at step k), method, order and step
static void lsAdjForceBefore(struct lsoda_context_t *ctx, const lsAdjStep &r, size_t k) {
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
    lsAdjForceBefore(ctx, r, k);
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
static void lsSplitMaybe(struct lsoda_context_t *ctx, rx_solving_options *op, rx_solving_options_ind *ind);
static void lsAdjCtxCommon(struct lsoda_context_t *ctx, rx_solving_options *op);
static void lsAdjBlockLayout(struct lsoda_common_t *c, rx_solving_options *op, const int neq);
extern "C" void lsAdjCtxSetup(struct lsoda_context_t *ctx, rx_solving_options *op, rx_solving_options_ind *ind) {
  lsSplitOn = false;
  lsAdjCtxCommon(ctx, op);
  lsSplitMaybe(ctx, op, ind);
}
static void lsAdjCtxCommon(struct lsoda_context_t *ctx, rx_solving_options *op) {
  const bool rec = lsAdjActive;
  struct lsoda_common_t *c = ctx->common;
  c->adjInit = rec ? lsAdjInitStep : NULL;
  c->adjPush = rec ? lsAdjPushStep : NULL;
  c->adjRestart = rec ? lsAdjRestartStep : NULL;
  c->adjForce = (rec && _lsAdjSchedMode == 2) ? lsAdjForce : NULL;
  c->polish = (!(!rec && lsPlainOn()) && (_lsAdjPolishMode == 1 || (_lsAdjPolishMode < 0 && rec))) ? 1 : 0;
  c->nErr = op->errNeq;
  c->polHl0 = 0.0;
  lsAdjBlockLayout(c, op, ctx->neq);
  lsAdjBlkNx = c->blkNx;
}
// block layout: lead = the adjoint base (else all states) split as (x, S_1..S_q);
// a slotted expansion's trailing rx__sens_* slots have zero derivative
static void lsAdjBlockSplit(struct lsoda_common_t *c, rx_solving_options *op, const int neq,
                            const bool adj, const int lead, const int nx) {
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
static void lsAdjBlockLayout(struct lsoda_common_t *c, rx_solving_options *op, const int neq) {
  c->blkNx = c->blkQ = c->blkZ = c->blkWm = c->blkFull = 0;
  const bool adj = op->adjoint && op->adjNbase > 0 && op->adjNbase <= neq;
  const int lead = adj ? op->adjNbase : neq;
  const int nx = _lsAdjBlockNx > 0 ? _lsAdjBlockNx : (_lsAdjBlockNx < 0 && adj ? lead : 0);
  if (c->polish && nx > 0 && nx <= lead) lsAdjBlockSplit(c, op, neq, adj, lead, nx);
}

extern "C" SEXP _rxode2_rxLsodaAdjOpt(SEXP polishS, SEXP schedS, SEXP checkS, SEXP blocksS, SEXP mapS) {
  const int old[4] = {_lsAdjPolishMode, _lsAdjSchedMode, _lsAdjCheck, _lsAdjBlockNx};
  if (!Rf_isNull(mapS) && TYPEOF(mapS) == INTSXP) rxMemAssign(adjointSweep, _lsAdjBlockMap, INTEGER(mapS), INTEGER(mapS) + Rf_length(mapS));
  if (!Rf_isNull(blocksS) && Rf_asInteger(blocksS) != NA_INTEGER) {
    _lsAdjBlockNx = std::max(-1, Rf_asInteger(blocksS));
    _lsAdjBlockQ = Rf_length(blocksS) > 1 && INTEGER(blocksS)[1] != NA_INTEGER ? std::max(0, INTEGER(blocksS)[1]) : -1;
  }
  if (!Rf_isNull(polishS) && Rf_asInteger(polishS) != NA_INTEGER) _lsAdjPolishMode = Rf_asInteger(polishS);
  if (!Rf_isNull(schedS) && Rf_asInteger(schedS) != NA_INTEGER) _lsAdjSchedMode = Rf_asInteger(schedS);
  if (!Rf_isNull(checkS) && Rf_asInteger(checkS) != NA_INTEGER) _lsAdjCheck = Rf_asInteger(checkS);
  const int n = 24;
  SEXP ret = PROTECT(Rf_allocVector(REALSXP, n));
  double *r = REAL(ret);
  r[0] = old[0]; r[1] = old[1]; r[2] = old[2]; r[3] = old[3];
  r[4] = (double)_lsStPolN.exchange(0); r[5] = (double)_lsStPolF.exchange(0); r[6] = (double)_lsStPolBad.exchange(0);
  r[7] = (double)_lsStPolFloor.exchange(0); r[8] = (double)_lsStRestart.exchange(0);
  r[9] = (double)_lsStReplayBad.exchange(0); r[10] = _lsStSens; r[11] = _lsStPrimal;
  r[12] = (double)_lsStStep.exchange(0); r[13] = _lsStSwitch; r[14] = _lsStMaxOrder;
  r[15] = (double)_lsStXo.load(); r[16] = (double)_lsStXoF.load();
  r[17] = (double)_lsStSplitMis.load(); r[18] = (double)_lsStTailF.load(); r[19] = (double)_lsStTailBad.load();
  r[20] = (double)_lsStTailP.load(); r[21] = (double)_lsStTailRedo.load(); r[22] = (double)_lsStTailFix.load();
  r[23] = (double)_lsStBlk.load();
  _lsStSens = _lsStPrimal = _lsStSwitch = _lsStMaxOrder = 0.0;
  SEXP nm = PROTECT(Rf_allocVector(STRSXP, n));
  const char *nms[24] = {"polish", "sched", "check", "blocks", "polishSteps", "polishF", "polishBad",
    "polishFloor", "restarts", "replayBad", "checkSens", "checkPrimal", "steps", "methodSwitches", "maxOrder",
    "xOnly", "xOnlyDense", "splitMis", "tailF", "tailBad", "tailP", "tailRedo", "tailFix", "blockSteps"};
  for (int i = 0; i < n; ++i) SET_STRING_ELT(nm, i, Rf_mkChar(nms[i]));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  UNPROTECT(2);
  return ret;
}

// ---- keep / replay of liblsoda solves -------------------------------
// A plain liblsodaadj solve of a keep model (rk4s.cpp's store control, rxode2AdjKeep)
// keeps what its forward recorded: the steps and segments (y of all its states), and per
// lsoda call its times, istate, start and end states and the parameters after it.  The
// record is copied into one of two per-thread hot scratch records and moves (swap) to the
// subject's slot once per subject run (when the thread moves on, or replay starts).  A later
// liblsodaadj solve (seeded or plain) whose key matches bitwise replays it: the event
// loop runs as usual, each lsoda call checks its times, istate and start state and takes
// the kept end state (and parameters), and the kept steps feed the backward.  Any
// mismatch solves the subject again without replay.  A recording of another model replays
// only when this model's f at the kept first and last steps equals the kept f bitwise.
// Slots per subject: 0-1 class 0 (inner solves: same parameters replace, else the older),
// 2 class 1.  Not kept: ss / on-off / ondose doses, delay(), mtime, alag refresh, linCmt,
// tte(), schedule replay / self-check, istateReset = FALSE.
// (rk4s.cpp's store control rk4sKeep*Ls, budget rk4sKeepAccN, forward-map ids rk4sFid: same unit)
extern "C" int rxTteN(void);

// a kept step: lsAdjStep without its y (the slot keeps all steps' y in one flat array,
// so keeping is two sequential copies and no allocation per step)
struct lsKeptStep {
  double tn, h, el[14], rh, rInc, hNext;
  int nq, dOrder, nqNext, meth, seg;
};
template <class D, class S> static inline void lsStepCopy(D &d, const S &s) {   // all but y
  d.tn = s.tn; d.h = s.h; memcpy(d.el, s.el, sizeof(d.el)); d.rh = s.rh; d.rInc = s.rInc; d.hNext = s.hNext;
  d.nq = s.nq; d.dOrder = s.dOrder; d.nqNext = s.nqNext; d.meth = s.meth; d.seg = s.seg;
}
struct lsKeptSlot {
  std::vector<lsKeptStep> steps;
  std::vector<double> yAll;   // y of step i at [i * nRec, (i + 1) * nRec)
  std::vector<lsAdjSeg> segs;
  std::vector<double> iv;     // per lsoda call: xp, tout, tcrit, t after
  std::vector<int> ivS;       // per lsoda call: istate before, after; steps, segments after
  std::vector<char> ivR;      // per lsoda call: its return (1 yh[1], 0 intdy at tout; lsTailRun)
  std::vector<double> ivY0, ivY, ivP;   // start, end state (nRec); parameters after (npars)
  std::vector<double> par, tol;         // key: par_ptr at t0; rtol, atol of the nRec states
  std::vector<double> dat;              // key: the subject's data (rxKeepDataPut)
  double d[8] = {0, 0, 0, 0, 0, 0, 0, 0};   // ATOL, RTOL, tolFactor, h0, hmax, hmin, hmxi
  int k[14] = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0};   // nRec, nErr, polish, blk x5, mx x4, nTimes, npars
  t_dydt model = NULL;
  uint64_t gen = 0;
  long long acc = 0;
  bool ok = false;
};
static inline bool lsBitEq(const double *a, const double *b, size_t n) {
  return n == 0 || memcmp(a, b, sizeof(double) * n) == 0;
}
// the store (adjKeep.h): records move by swap, with their budget shares; parameters compare bitwise
#include "adjKeep.h"
struct lsKeepPol {
  typedef lsKeptSlot Slot;
  enum { nSlot = 3 };
  static bool parEq(const double *a, const double *b, size_t n) { return lsBitEq(a, b, n); }
  static void move(Slot &S, Slot &T) {
    if (!(S.ok && S.gen > T.gen)) std::swap(S, T);
    T.ok = false;
  }
};
static adjKeepStore<lsKeepPol> _lsKs;
typedef adjKeepStore<lsKeepPol>::Sub lsKeptSub;
static std::atomic<uint64_t> _lsKeepGen(0);
static int _lsKeepVerify = 0;
// kept, replayed, missed, aborted, verified equal, verified different, extend replays
// (in replayed too), split solves
static std::atomic<long long> _lsKeepCnt[LS_KEEP_NSTAT];
static thread_local lsKeptSlot lsKeepT;                // this solve's record (key, calls)
static thread_local lsKeptSlot *lsKeepS = NULL;        // the slot it keeps into
// a new AGQ node slot : the record goes to K.nd[lsKeepNdC] of subject lsKeepNdSub, which
// lsKeepEnd creates only once the record passed the budget (lsKeepS = &lsKeepNdTmp until then)
static thread_local lsKeptSlot lsKeepNdTmp;
static thread_local int lsKeepNdSub = -1;
static thread_local size_t lsKeepNdC = 0;
static thread_local const lsKeptSlot *lsRepS = NULL;   // the slot it replays / verifies
static thread_local size_t lsRepIv = 0;
static thread_local t_dydt lsKeepModelT = NULL;        // set by ind_liblsodaadj_0
static thread_local int lsKeepAdjT = 0;
#define LS_KEEP_CAP ((size_t)1 << 20)   // doubles per kept solve, as rk4s

extern "C" void lsKeepReset(int n) {
  std::vector<lsKeptSub>((size_t)(n >= 0 ? n : 0)).swap(_lsKs.sub);
  std::vector<adjKeepStore<lsKeepPol>::Thr>(n >= 0 ? ADJ_KEEP_THR : 0).swap(_lsKs.thr);
}
extern "C" void lsKeepCommitAll(void) { _lsKs.commitAll(); }
extern "C" void lsKeepVerify(int on) { _lsKeepVerify = on; }
extern "C" double lsKeepBytes(void) {
  double b = 0;
  auto add = [&b](const lsKeptSlot &s) {
    b += (double)(s.steps.capacity() * sizeof(lsKeptStep) + s.segs.capacity() * sizeof(lsAdjSeg)) +
      8.0 * s.yAll.capacity();
    for (const lsAdjSeg &g : s.segs) b += 8.0 * g.y0.capacity();
    b += 8.0 * (s.iv.capacity() + s.ivY0.capacity() + s.ivY.capacity() + s.ivP.capacity() + s.par.capacity() +
                s.tol.capacity()) + 4.0 * s.ivS.capacity();
  };
  _lsKs.each(add);
  for (const lsKeptSub &K : _lsKs.sub) b += (double)(K.nd.capacity() * sizeof(lsKeptSlot));   // node slot headers
  return b;
}
extern "C" void lsKeepStats(double *r, int reset) {
  for (int i = 0; i < LS_KEEP_NSTAT - 8; ++i) r[i] = (double)(reset ? _lsKeepCnt[i].exchange(0) : _lsKeepCnt[i].load());
  // split / x-only counters (also in .rxLsodaAdjOpt, which a fit's option calls reset)
  std::atomic<long> *x[8] = {&_lsStSplitMis, &_lsStTailF, &_lsStTailBad, &_lsStTailP, &_lsStXo, &_lsStXoF,
                             &_lsStTailRedo, &_lsStTailFix};
  for (int i = 0; i < 8; ++i) r[LS_KEEP_NSTAT - 8 + i] = (double)(reset ? x[i]->exchange(0) : x[i]->load());
}
static inline void lsKeepCnt(int what) {
  _lsKeepCnt[what]++;
  if (what <= 3) rk4sKeepCntLs(what);
}

// keepable subject (the event code replays only plain records and stop times)
static bool lsKeepOk(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind) {
  return rx->istateReset && rxTteN() <= 0 && _lsAdjSchedMode == 0 && _lsAdjCheck == 0 &&
    rk4sKeepEvOk(rx, op, ind);
}
// the key of this solve (ctx after lsAdjCtxSetup) into T
static void lsKeyPut(lsKeptSlot &T, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                     struct lsoda_context_t *ctx) {
  const int n = ctx->neq;
  const struct lsoda_common_t *c = ctx->common;
  const struct lsoda_opt_t *o = ctx->opt;
  rxMemAssign(adjointSweep, T.par, ind->par_ptr, ind->par_ptr + rx->npars);
  rxMemResize(adjointSweep, T.tol, 2 * (size_t)n);
  for (int i = 0; i < n; ++i) { T.tol[i] = o->rtol[i]; T.tol[n + i] = o->atol[i]; }
  T.d[0] = op->ATOL; T.d[1] = op->RTOL; T.d[2] = ind->tolFactor; T.d[3] = o->h0; T.d[4] = o->hmax;
  T.d[5] = o->hmin; T.d[6] = o->hmxi; T.d[7] = 0;
  T.k[0] = n; T.k[1] = c->nErr; T.k[2] = c->polish;
  T.k[3] = c->blkNx; T.k[4] = c->blkQ; T.k[5] = c->blkZ; T.k[6] = c->blkWm; T.k[7] = c->blkFull;
  T.k[8] = o->mxstep; T.k[9] = o->mxhnil; T.k[10] = o->mxordn; T.k[11] = o->mxords;
  T.k[12] = ind->n_all_times; T.k[13] = rx->npars;
  rxKeepDataPut(rx, op, ind, T.dat);
  T.model = lsKeepModelT;   // the recording model (lsKeepEnd runs after lsKeepModelT is reset)
}
// opX != NULL: the extend key : par compared but at the masked entries (read by the
// trailing states alone) and the covariate entries (set from the data identity before every
// use), as rk4s's extend key (rk4sParEqM)
static inline bool lsKeyEq(const lsKeptSlot &s, const lsKeptSlot &T, const rx_solving_options *opX = NULL) {
  return s.ok && memcmp(s.k, T.k, sizeof(T.k)) == 0 && memcmp(s.d, T.d, sizeof(T.d)) == 0 &&
    s.par.size() == T.par.size() &&
    (opX != NULL ? rk4sParEqM(s.par.data(), T.par.data(), T.par.size(), opX) :
     lsBitEq(s.par.data(), T.par.data(), T.par.size())) &&
    s.tol.size() == T.tol.size() && lsBitEq(s.tol.data(), T.tol.data(), T.tol.size()) &&
    s.dat.size() == T.dat.size() && lsBitEq(s.dat.data(), T.dat.data(), T.dat.size());
}
// verify mode of an extend replay (lsVerX: the fresh split solve ran, lsKeepEnd returns 2 and
// the driver replays lsForceRepS and compares)
static thread_local bool lsVerX = false;
static thread_local const lsKeptSlot *lsForceRepS = NULL;
// ind_liblsoda0, after the ctx set-up: keep / replay / verify this solve?
static void lsKeepBegin(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int solveid,
                        struct lsoda_context_t *ctx) {
  lsKeepMode = 0; lsKeepS = NULL; lsKeepNdSub = -1; lsRepS = NULL; lsRepIv = 0; lsKeepCapN = 0; lsKeepOver = false; lsVerX = false;
  if (lsKeepModelT == NULL || !lsAdjActive || solveid < 0 || solveid >= (int)_lsKs.sub.size()) return;
  int cls = 0, xMode = 0;
  const int f = rk4sKeepCtlLs(lsKeepModelT, lsKeepAdjT, solveid, &cls, &xMode);
  if (f == 0) return;
  if (!lsKeepOk(rx, op, ind)) { if (f & 2) lsKeepCnt(2); return; }
  lsKeptSlot &T = lsKeepT;
  lsKeyPut(T, rx, op, ind, ctx);
  T.iv.clear(); T.ivS.clear(); T.ivY0.clear(); T.ivY.clear(); T.ivP.clear(); T.ivR.clear();
  lsKeptSub &K = _lsKs.sub[(size_t)solveid];
  const int tn = _lsKs.tid();
  _lsKs.ownFirst(rx, ind, solveid, tn);   // another thread's scratch of this subject first
  if (lsSplitOn) {
    // a split solve : an extend replay of a kept recording of its leading block, or a
    // fresh solve (not kept); verify mode solves fresh and then compares the replay with it
    if (lsForceRepS != NULL) { lsRepS = lsForceRepS; lsKeepMode = 4; return; }
    if (!(f & 2) || xMode < 1) return;
    const int fx = rk4sFidX(lsKeepModelT, T.k[0]);
    auto xOk = [&](const lsKeptSlot &s) {
      return fx != 0 && lsKeyEq(s, T, op) && !s.ivR.empty() && rk4sFid(s.model) == fx &&
        (lsRepS == NULL || s.gen > lsRepS->gen);
    };
    _lsKs.eachX(K, tn, solveid, [&](const lsKeptSlot &s) { if (xOk(s)) lsRepS = &s; });
    if (lsRepS != NULL) {
      if (_lsKeepVerify) { lsVerX = true; lsKeepMode = 1; } else lsKeepMode = 4;
      return;
    }
    lsKeepCnt(2);
    return;
  }
  if (f & 2) {
    // another model's recording replays only with the same nonzero forward-map id (fwdid:
    // equal operation trees, so the replay is bitwise a fresh solve of this model)
    const int fid = rk4sFid(lsKeepModelT);
    auto pick = [&](const lsKeptSlot &s) {
      if (lsRepS != NULL || !lsKeyEq(s, T)) return;
      if (s.model != lsKeepModelT && !(fid != 0 && rk4sFid(s.model) == fid)) return;
      lsRepS = &s;
    };
    _lsKs.eachSub(K, pick);   // its slots, then the AGQ node slots
    if (lsRepS != NULL) { lsKeepMode = _lsKeepVerify ? 1 : 2; return; }
    lsKeepCnt(2);
  }
  if (f & 1) {
    if (cls == 1) {
      lsKeepS = &K.s[2];
    } else if (cls >= 2) {   // an AGQ node : its own slot
      const size_t c = (size_t)(cls - 2);
      if (c >= ADJ_KEEP_NODES) return;
      if (K.nd.size() > c) lsKeepS = &K.nd[c];
      else { lsKeepNdTmp.acc = 0; lsKeepNdSub = solveid; lsKeepNdC = c; lsKeepS = &lsKeepNdTmp; }
    } else {
      lsKeepS = tn >= 0 ? &_lsKs.scratch(rx, solveid, tn) : &K.s[_lsKs.pick(K, T.par)];
    }
    lsAdjNrec = ctx->neq;   // all states' y (the inner records none otherwise)
    lsKeepCapN = LS_KEEP_CAP / ((size_t)ctx->neq + 24);
    lsKeepMode = 1;
  }
}

// ---- split solves: the leading block on LSODA, the trailing states slaved ------
// A liblsodaadj (polished) solve of a model registered with a leading block of nL states
// (rxode2AdjKeep what 17: a Laplace gradient model, (x, S_eta) then sigma; the
// leading lines never read a trailing state, its leading-state forward-map id certifies it)
// whose error norm covers exactly those nL states runs LSODA on the leading block alone (the
// solve of the narrower model: same steps, orders, polished correctors and chord matrices),
// and integrates the trailing states along its accepted steps with LSODA's own step map as
// the transpose differentiates it (lsAdjCheck's frozen schedule: bridge scaleh, predictor,
// the corrector solved to roundoff for the trailing block, update, order change and scaleh;
// intdy for an output).  The trailing states are a function of the recorded leading steps
// alone, so a kept (x, S_eta) recording replays the leading block bitwise and the same
// trailing integration runs on it (the extend replay, lsKeepMode 4): replayed and fresh
// solves are identical.  what 18: this thread's trailing states are zero (the caller's
// guarantee: zero start and zero right-hand side, e.g. Laplace's inner H with W = 0): no
// trailing work; a nonzero trailing start turns integration on from there.
static inline bool lsLuF(double *W, int n, int *piv);
static inline void lsLuN(const double *W, int n, const int *piv, double *b);
#define LS_SPLIT_N 8
static t_dydt _lsSplitM[LS_SPLIT_N];
static int _lsSplitN[LS_SPLIT_N];
// what 18 is a scope of the caller's; a longjmp out of it would leave it set on
// that thread, so it holds only within the what 17 epoch it was set in: every what 17 call
// (a caller's fit start / end) ends it on every thread
static std::atomic<long> _lsSplitEp(1);
static thread_local long lsTailZeroE = 0;   // the epoch what 18 was set in, 0 none
static bool _lsTailZeroG = false;            // what 24: every thread's (an AGQ node scope)
static inline bool lsPlainOn() { return lsPlainE != 0 && lsPlainE == _lsSplitEp.load(std::memory_order_relaxed); }
extern "C" void lsPlainSet(int on) { lsPlainE = on != 0 ? _lsSplitEp.load() : 0; }
// a split solve whose slaved corrector did not reach roundoff, not even by the Newton
// fallback (lsTailFix), solves again unsplit.  The no-split request (lsNoSplitE: the
// epoch it was set in, 0 none) holds only for that nested re-solve: every liblsoda solve that
// is not the re-solve clears it at its start (lsAdjPlainReset; lsNestT marks the nested
// entry), and it holds only within its what 17 epoch, so a longjmp out of the re-solve
// cannot leave split solves off on that thread
static inline bool lsNoSplitOn(void) { return lsNoSplitE != 0 && lsNoSplitE == _lsSplitEp.load(); }
// slaved corrector iterations (what 20; tests: n > 0 cap n, n < 0 cap -n and no Newton
// fallback, so a capped corrector solves again unsplit; 0 the default 24 with the fallback)
static int _lsTailCap = 24;
static bool _lsTailFixOn = true;
// the split-table slot of m (else the first free one, else -1)
static int lsSplitSlot(t_dydt m) {
  int j = -1;
  for (int i = 0; i < LS_SPLIT_N; ++i) {
    if (_lsSplitM[i] == m) return i;
    if (j < 0 && _lsSplitM[i] == NULL) j = i;
  }
  return j;
}
extern "C" void lsSplitSet(int what, t_dydt m, int n) {
  if (what == 20) { _lsTailCap = n > 0 ? n : (n < 0 ? -n : 24); _lsTailFixOn = n >= 0; return; }
  if (what == 18) { lsTailZeroE = n != 0 ? _lsSplitEp.load() : 0; return; }
  if (what == 24) { _lsTailZeroG = n != 0; return; }
  _lsSplitEp.fetch_add(1);
  lsTailZeroE = 0; lsNoSplitE = 0;
  if (m == NULL) { for (int i = 0; i < LS_SPLIT_N; ++i) { _lsSplitM[i] = NULL; _lsSplitN[i] = 0; } return; }
  const int j = lsSplitSlot(m);
  if (j < 0) return;
  _lsSplitM[j] = n > 0 ? m : NULL; _lsSplitN[j] = n > 0 ? n : 0;
}
static inline int lsSplitNOf(t_dydt m) {
  if (m == NULL) return 0;
  for (int i = 0; i < LS_SPLIT_N; ++i) if (_lsSplitM[i] == m) return _lsSplitN[i];
  return 0;
}
// the trailing states' Nordsieck history and corrector (rows 1..14 of nt values)
struct lsTailSt {
  int nL = 0, nt = 0, eff = 0, nY = 0;
  bool zero = false, hasP = false;
  _lsoda_f fn = NULL;
  void *data = NULL;
  double h = 0.0, tn = 0.0, hlP = 0.0;
  int nq = 1, slowN = 0;
  std::vector<double> yh, P, yW, dW, acor, y, r, ewt, f0, fp, rtol, atol;
  std::vector<int> piv;
  inline double *row(int j) { return yh.data() + (size_t)j * nt; }
};
static thread_local lsTailSt lsTail;
// LSODA's f on the leading block: the registered (wide) model at (y, trailing states as they
// are), its leading rows
static int lsSplitF(double t, double *y, double *ydot, void *data) {
  lsTailSt &T = lsTail;
  memcpy(T.yW.data(), y, sizeof(double) * T.nL);
  const int r = T.fn(t, T.yW.data(), T.dW.data(), data);
  memcpy(ydot, T.dW.data(), sizeof(double) * T.nL);
  return r;
}
// the trailing rows of f at (t, lead, yT) into T.dW + nL
static inline void lsTailF(lsTailSt &T, double t, const double *lead, const double *yT) {
  memcpy(T.yW.data(), lead, sizeof(double) * T.nL);
  memcpy(T.yW.data() + T.nL, yT, sizeof(double) * T.nt);
  T.fn(t, T.yW.data(), T.dW.data(), T.data);
  _lsStTailF.fetch_add(1, std::memory_order_relaxed);
}
// (a NaN entry gives NaN: never converged; fmax would drop it)
static inline double lsTailNorm(const lsTailSt &T, const double *v) {
  double m = 0.0;
  for (int i = 0; i < T.nt; ++i) {
    const double x = fabs(v[i]) * T.ewt[i];
    if (std::isnan(x)) return x;
    m = fmax(m, x);
  }
  return m;
}
static bool lsKeepOk(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind);
// ind_liblsoda0's ctx set-up: split this solve?  The ctx is prepared again for nL states.
static void lsSplitMaybe(struct lsoda_context_t *ctx, rx_solving_options *op, rx_solving_options_ind *ind) {
  if (!lsAdjActive || !ctx->common->polish || lsNoSplitOn()) return;
  const int nL = lsSplitNOf(lsKeepModelT);
  const int eff = rxEffNeq(ind, op);
  if (nL <= 0 || nL >= ctx->neq || ctx->neq != eff || ctx->common->nErr != nL) return;
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || !lsKeepOk(rx, op, ind)) return;
  lsTailSt &T = lsTail;
  T.fn = ctx->function; T.data = ctx->data;
  T.nL = nL; T.eff = eff; T.nt = eff - nL;
  lsAdjNrec = std::max(lsAdjNrec, nL);   // the leading states are recorded (a plain model: nBase 0)
  T.nY = std::max(lsAdjNbase, std::min(lsAdjNrec, eff));
  if (T.nY < nL) T.nY = nL;
  lsSplitNY = T.nY;
  T.zero = (lsTailZeroE != 0 && lsTailZeroE == _lsSplitEp.load()) || _lsTailZeroG; T.hasP = false; T.hlP = 0.0; T.slowN = 0;
  T.h = 0.0; T.tn = 0.0; T.nq = 1;
  const size_t nt = (size_t)T.nt;
  rxMemAssign(adjointSweep, T.yh, 15 * nt, 0.0);
  rxMemAssign(adjointSweep, T.yW, (size_t)eff, 0.0); rxMemAssign(adjointSweep, T.dW, (size_t)eff, 0.0);
  rxMemAssign(adjointSweep, T.acor, nt, 0.0); rxMemAssign(adjointSweep, T.y, nt, 0.0); rxMemAssign(adjointSweep, T.r, nt, 0.0); rxMemAssign(adjointSweep, T.ewt, nt, 1.0);
  rxMemAssign(adjointSweep, T.f0, nt, 0.0); rxMemAssign(adjointSweep, T.fp, nt, 0.0); rxMemAssign(adjointSweep, T.P, nt * nt, 0.0); rxMemAssign(adjointSweep, T.piv, nt, 0);
  rxMemResize(adjointSweep, T.rtol, nt); rxMemResize(adjointSweep, T.atol, nt);
  for (size_t i = 0; i < nt; ++i) { T.rtol[i] = ctx->opt->rtol[nL + i]; T.atol[i] = ctx->opt->atol[nL + i]; }
  // the trailing values LSODA's f evaluations see (never read by a leading row): the start
  memcpy(T.yW.data() + nL, getSolve(0) + nL, sizeof(double) * nt);
  const int id = ctx->common->id;
  ctx->neq = nL;
  lsoda_free(ctx);
  ctx->common = NULL;
  if (!lsoda_prepare(ctx, ctx->opt)) Rf_error("not enough memory for lsoda context");
  ctx->common->id = id;
  ctx->function = lsSplitF;
  lsAdjCtxCommon(ctx, op);
  lsSplitOn = true;
  _lsKeepCnt[7]++;
}
// the trailing Nordsieck history opens a segment: init (y0 = the call's start, yh2 = h0 f)
// or restart (y stays, yh2 = h0 f(y))
static void lsTailOpen(lsTailSt &T, lsAdjSeg &g, const double *yT0) {
  if (!g.restart) memcpy(T.row(1), yT0, sizeof(double) * T.nt);
  if (T.zero) for (int i = 0; i < T.nt; ++i) if (T.row(1)[i] != 0.0) { T.zero = false; break; }
  for (int j = 2; j <= 14; ++j) std::fill(T.row(j), T.row(j) + T.nt, 0.0);
  if (!T.zero) {
    lsTailF(T, g.t0, g.y0.data(), T.row(1));
    const double *f = T.dW.data() + T.nL;
    double *y2 = T.row(2);
    for (int i = 0; i < T.nt; ++i) y2[i] = f[i] * g.h0;
  }
  T.h = g.h0; T.tn = g.t0; T.nq = 1; T.hasP = false; T.slowN = 0;
  rxMemResize(adjointSweep, g.y0, (size_t)T.nY);
  for (int i = T.nL; i < T.nY; ++i) g.y0[i] = T.row(1)[i - T.nL];
}
// the chord matrix P = I - h el1 J_TT (J_TT by differences of the trailing columns at y,
// f(y) = f0), LU in place
static void lsTailP(lsTailSt &T, double t, const double *lead, double h, double hl) {
  const int nt = T.nt;
  double fac = lsTailNorm(T, T.f0.data());
  double r0 = 1000. * fabs(h) * ETA * (double)nt * fac;
  if (r0 == 0.) r0 = 1.;
  for (int j = 0; j < nt; ++j) {
    const double yj = T.y[j], d = fmax(SQRTETA * fabs(yj), r0 / T.ewt[j]);
    T.y[j] = yj + d;
    lsTailF(T, t, lead, T.y.data());
    T.y[j] = yj;
    const double *f = T.dW.data() + T.nL;
    for (int i = 0; i < nt; ++i) T.P[i + (size_t)j * nt] = (i == j ? 1.0 : 0.0) - hl * ((f[i] - T.f0[i]) / d);
  }
  T.hasP = lsLuF(T.P.data(), nt, T.piv.data());
  T.hlP = hl;
  _lsStTailP.fetch_add(1, std::memory_order_relaxed);
}
// the slaved corrector of one step again from the predictor y1 , when the chord
// iteration did not reach roundoff: Newton (a new chord matrix at every iterate), at most
// LS_TAIL_FIXN iterations, until the update reaches roundoff (the same test as the chord
// iteration) or stops shrinking within 100x of it.  The leading block (the inner model's
// solve, which the objective uses) stays as solved, and the trailing states come out at
// the corrector's fixed point, which the transpose differentiates: the gradient stays the
// derivative of the objective computed (an unsplit re-solve is the last resort, false)
#define LS_TAIL_FIXN 60
static bool lsTailFix(lsTailSt &T, const lsAdjStep &s, const double *y1, const double *y2, double nY1) {
  const int nt = T.nt;
  const double h = s.h, el1 = s.el[1], hl = h * el1;
  std::fill(T.acor.begin(), T.acor.end(), 0.0);
  memcpy(T.y.data(), y1, sizeof(double) * nt);
  double dPrev = 0.;
  for (int k = 0; k < LS_TAIL_FIXN; ++k) {
    lsTailF(T, s.tn, s.y.data(), T.y.data());
    memcpy(T.f0.data(), T.dW.data() + T.nL, sizeof(double) * nt);
    lsTailP(T, s.tn, s.y.data(), h, hl);
    for (int i = 0; i < nt; ++i) T.r[i] = h * T.f0[i] - (y2[i] + T.acor[i]);
    if (T.hasP) lsLuN(T.P.data(), nt, T.piv.data(), T.r.data());
    const double d = lsTailNorm(T, T.r.data());
    if (std::isnan(d)) return false;
    for (int i = 0; i < nt; ++i) { T.acor[i] += T.r[i]; T.y[i] = y1[i] + el1 * T.acor[i]; }
    const double tolR = 100. * ETA * fmax(nY1, lsTailNorm(T, T.y.data()));
    if (d <= tolR) return true;
    if (k >= 1 && d >= 0.5 * dPrev) return d <= 100. * tolR;   // stalled
    dPrev = d;
  }
  return false;
}
// one accepted step of the leading block (its y in s.y[0..nL)): the trailing states along it
static void lsTailStep(lsTailSt &T, lsAdjStep &s) {
  const int nt = T.nt, nq = s.nq;
  const double h = s.h, el1 = s.el[1], hl = h * el1;
  if (!T.zero) {
    // bridge scaleh (an error-failure / tcrit change of h since the last transition)
    const double rhB = h / T.h;
    if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) { double *v = T.row(j); for (int i = 0; i < nt; ++i) v[i] *= rp; rp *= rhB; } }
    for (int i = 0; i < nt; ++i) T.ewt[i] = 1.0 / (T.rtol[i] * fabs(T.row(1)[i]) + T.atol[i]);
    for (int j = nq; j >= 1; --j)
      for (int i1 = j; i1 <= nq; ++i1) { double *a = T.row(i1); const double *b = T.row(i1 + 1); for (int i = 0; i < nt; ++i) a[i] += b[i]; }
    const double *y1 = T.row(1), *y2 = T.row(2);
    // roundoff of the state : relative to the larger of the predicted value and the
    // iterate (a predicted row of exact zeros, e.g. a zero history at a segment start, gave 0),
    // with an absolute floor of roundoff on the tolerance scale (rtol |y| + atol: norm 1)
    const double nY1 = fmax(1.0, lsTailNorm(T, y1));
    std::fill(T.acor.begin(), T.acor.end(), 0.0);
    memcpy(T.y.data(), y1, sizeof(double) * nt);
    // a chord matrix kept while h el1 is close and the last steps contracted fast
    bool want = !T.hasP || fabs(hl / T.hlP - 1.) > 0.3 || T.slowN > 0;
    double dPrev = 0., rate = 0.;
    int k = 0, conv = 0, fresh = 0, nRef = 0;
    for (; k < _lsTailCap; ++k) {
      lsTailF(T, s.tn, s.y.data(), T.y.data());
      const double *f = T.dW.data() + T.nL;
      if (want && fresh == 0) {
        memcpy(T.f0.data(), f, sizeof(double) * nt);
        lsTailP(T, s.tn, s.y.data(), h, hl);
        fresh = 1;
        f = T.f0.data();
      }
      for (int i = 0; i < nt; ++i) T.r[i] = h * f[i] - (y2[i] + T.acor[i]);
      if (T.hasP) lsLuN(T.P.data(), nt, T.piv.data(), T.r.data());
      const double d = lsTailNorm(T, T.r.data());
      for (int i = 0; i < nt; ++i) { T.acor[i] += T.r[i]; T.y[i] = y1[i] + el1 * T.acor[i]; }
      const double tolR = 100. * ETA * fmax(nY1, lsTailNorm(T, T.y.data()));
      if (k >= 1 && dPrev > 0.) rate = d / dPrev;
      if (d <= tolR || (k >= 1 && rate < 0.5 && d * rate <= 0.5 * tolR)) { conv = 1; break; }
      // contracting slowly: a new chord matrix at the iterate (once)
      if (k >= 1 && rate > 0.2 && nRef < 3) { want = true; fresh = 0; ++nRef; }
      dPrev = d;
    }
    T.slowN = (k > 2 || !conv) ? 1 : 0;
    if (!conv) {
      _lsStTailBad.fetch_add(1, std::memory_order_relaxed);
      if (_lsTailFixOn && lsTailFix(T, s, y1, y2, nY1)) _lsStTailFix.fetch_add(1, std::memory_order_relaxed);
      else lsTailBadT = 1;
    }
    for (int j = 1; j <= nq + 1; ++j) { double *v = T.row(j); const double e = s.el[j]; for (int i = 0; i < nt; ++i) v[i] += e * T.acor[i]; }
  }
  rxMemResize(adjointSweep, s.y, (size_t)T.nY);
  for (int i = T.nL; i < T.nY; ++i) s.y[i] = T.row(1)[i - T.nL];
  if (!T.zero) {
    if (s.dOrder == 1) { double *v = T.row(nq + 2); for (int i = 0; i < nt; ++i) v[i] = T.acor[i] * s.rInc; }
    if (s.rh != 1.0) { double rp = 1.0; for (int j = 1; j <= s.nqNext + 1; ++j) { double *v = T.row(j); for (int i = 0; i < nt; ++i) v[i] *= rp; rp *= s.rh; } }
  }
  T.h = s.hNext; T.tn = s.tn; T.nq = s.nqNext;
}
// after one lsoda call (fresh, or replayed into lsAdjSteps / lsAdjSegs): the trailing states
// along the steps [ns0, ..) and segments [ng0, ..) it added, then their value at its return
// (yh[1] or intdy at t) into yp; yT0 = the trailing start of the call
static void lsTailRun(size_t ns0, size_t ng0, const double *yT0, double t, int retYh, double *yp) {
  lsTailSt &T = lsTail;
  size_t g = ng0;
  for (size_t i = ns0; ; ++i) {
    while (g < lsAdjSegs.size() && lsAdjSegs[g].stepBegin <= i) { lsTailOpen(T, lsAdjSegs[g], yT0); ++g; }
    if (i >= lsAdjSteps.size()) break;
    lsTailStep(T, lsAdjSteps[i]);
  }
  double *o = yp + T.nL;
  if (T.zero) { std::fill(o, o + T.nt, 0.0); return; }
  if (retYh) { memcpy(o, T.row(1), sizeof(double) * T.nt); return; }
  const double sS = (t - T.tn) / T.h;
  memcpy(o, T.row(T.nq + 1), sizeof(double) * T.nt);
  for (int j = T.nq - 1; j >= 0; --j) { const double *v = T.row(j + 1); for (int i = 0; i < T.nt; ++i) o[i] = v[i] + sS * o[i]; }
}

// one lsoda call of ind_liblsoda0 under keep (1: record), replay (2), an aborted replay (3:
// nothing; the solve is redone) or an extend replay (4: a split solve replays a kept
// recording of its leading block); a split solve then integrates its trailing states
// (lsTailRun) along the steps the call took or replayed
static void lsKeepTo0(struct lsoda_context_t *ctx, double *yp, double *t, double tout, double tcrit,
                      rx_solving_options_ind *ind) {
  const int n = ctx->neq;
  const int np = lsKeepT.k[13];
  const size_t ns0 = lsAdjSteps.size(), ng0 = lsAdjSegs.size();
  double yT0[64];
  std::vector<double> yT0v;
  double *yT = yT0;
  if (lsSplitOn) {
    const int nt = lsTail.nt;
    if (nt > 64) { rxMemAssign(adjointKeep, yT0v, yp + n, yp + n + nt); yT = yT0v.data(); }
    else memcpy(yT0, yp + n, sizeof(double) * nt);
  }
  if (lsKeepMode == 0 || lsKeepMode == 1) {
    lsKeptSlot &T = lsKeepT;
    if (lsKeepMode == 1) {
      T.iv.push_back(*t); T.iv.push_back(tout); T.iv.push_back(tcrit);
      T.ivS.push_back(ctx->state);
      T.ivY0.insert(T.ivY0.end(), yp, yp + n);
    }
    rxLsodaTo(ctx, yp, t, tout, tcrit, ind);
    if (lsKeepMode == 1) {
      T.iv.push_back(*t);
      T.ivS.push_back(ctx->state); T.ivS.push_back((int)lsAdjSteps.size()); T.ivS.push_back((int)lsAdjSegs.size());
      T.ivR.push_back((char)ctx->common->retYh);
      T.ivY.insert(T.ivY.end(), yp, yp + n);
      T.ivP.insert(T.ivP.end(), ind->par_ptr, ind->par_ptr + np);
    }
    if (lsSplitOn && ctx->state > 0) {
      lsTailRun(ns0, ng0, yT, *t, ctx->common->retYh, yp);
      // LSODA's history after the call is the one lsTailRun took (diagnostic)
      const struct lsoda_common_t *c = ctx->common;
      if (!lsAdjSteps.empty() && (c->tn != lsTail.tn || c->h != lsTail.h || c->nq != lsTail.nq))
        _lsStSplitMis.fetch_add(1, std::memory_order_relaxed);
    }
    return;
  }
  if (lsKeepMode == 2 || lsKeepMode == 4) {
    const lsKeptSlot &R = *lsRepS;
    const size_t k = lsRepIv++;
    if (4 * k + 3 < R.iv.size() && R.iv[4 * k] == *t && R.iv[4 * k + 1] == tout && R.iv[4 * k + 2] == tcrit &&
        R.ivS[4 * k] == ctx->state && lsBitEq(R.ivY0.data() + k * n, yp, n) &&
        (lsKeepMode == 2 || k < R.ivR.size())) {
      std::copy(R.ivY.begin() + k * n, R.ivY.begin() + (k + 1) * n, yp);
      *t = R.iv[4 * k + 3];
      ctx->state = R.ivS[4 * k + 1];
      if (lsKeepMode == 2) {
        std::copy(R.ivP.begin() + k * np, R.ivP.begin() + (k + 1) * np, ind->par_ptr);
        return;
      }
      // extend: the parameters after the call but the masked ones (only the trailing states
      // read them: this solve's own values), the call's steps and segments, the trailing states
      for (int i = 0; i < np; ++i) if (!std::binary_search(_rxKeepMask.begin(), _rxKeepMask.end(), i)) ind->par_ptr[i] = R.ivP[k * np + i];
      const int nR = R.k[0];
      const size_t s0 = k == 0 ? 0 : (size_t)R.ivS[4 * (k - 1) + 2], s1 = (size_t)R.ivS[4 * k + 2];
      const size_t g0 = k == 0 ? 0 : (size_t)R.ivS[4 * (k - 1) + 3], g1 = (size_t)R.ivS[4 * k + 3];
      rxMemResize(adjointKeep, lsAdjSteps, ns0 + (s1 - s0));
      for (size_t i = s0; i < s1; ++i) {
        lsAdjSteps[ns0 + i - s0].y.reserve((size_t)lsTail.nY);
        lsStepCopy(lsAdjSteps[ns0 + i - s0], R.steps[i]);
        rxMemAssign(adjointKeep, lsAdjSteps[ns0 + i - s0].y, R.yAll.data() + i * nR, R.yAll.data() + (i + 1) * nR);
      }
      for (size_t g = g0; g < g1; ++g) lsAdjSegs.push_back(R.segs[g]);
      lsTailRun(ns0, ng0, yT, *t, R.ivR[k], yp);
      return;
    }
    lsKeepMode = 3;
  }
  *t = tout;   // aborted: skip to the end, the subject is solved again
  ctx->state = 2;
}

// a verified replay: the fresh forward's record equals the kept one (leading nY states)
static bool lsKeepSame(const lsKeptSlot &R, const lsKeptSlot &T, int nY) {
  if (R.iv.size() != T.iv.size() || R.ivS.size() != T.ivS.size() || R.ivY.size() != T.ivY.size() ||
      R.ivP.size() != T.ivP.size() || R.steps.size() != lsAdjSteps.size() || R.segs.size() != lsAdjSegs.size())
    return false;
  if (!lsBitEq(R.iv.data(), T.iv.data(), T.iv.size()) || memcmp(R.ivS.data(), T.ivS.data(), 4 * T.ivS.size()) ||
      !lsBitEq(R.ivY0.data(), T.ivY0.data(), T.ivY0.size()) || !lsBitEq(R.ivY.data(), T.ivY.data(), T.ivY.size()) ||
      !lsBitEq(R.ivP.data(), T.ivP.data(), T.ivP.size())) return false;
  const int n = R.k[0];
  for (size_t i = 0; i < R.steps.size(); ++i) {
    const lsKeptStep &a = R.steps[i];
    const lsAdjStep &b = lsAdjSteps[i];
    const int m = std::min(nY, std::min(n, (int)b.y.size()));
    if (!lsBitEq(&a.tn, &b.tn, 1) || !lsBitEq(&a.h, &b.h, 1) || a.nq != b.nq || a.nqNext != b.nqNext ||
        a.meth != b.meth || a.seg != b.seg || !lsBitEq(&a.hNext, &b.hNext, 1) || !lsBitEq(&a.rh, &b.rh, 1) ||
        !lsBitEq(R.yAll.data() + i * n, b.y.data(), m) || (int)b.y.size() < nY) return false;
  }
  for (size_t i = 0; i < R.segs.size(); ++i) {
    const lsAdjSeg &a = R.segs[i], &b = lsAdjSegs[i];
    const int m = std::min(nY, (int)std::min(a.y0.size(), b.y0.size()));
    if (!lsBitEq(&a.t0, &b.t0, 1) || !lsBitEq(&a.h0, &b.h0, 1) || a.stepBegin != b.stepBegin ||
        a.stepEnd != b.stepEnd || a.restart != b.restart || !lsBitEq(a.y0.data(), b.y0.data(), m)) return false;
  }
  return true;
}

// ind_liblsodaadj_0 after its forward: 0 go on, 1 the replay aborted (solve again); need:
// the steps go on to the backward (replay: copied out), noKeep: not kept
static int lsKeepEnd(rx_solve *rx, rx_solving_options_ind *ind, int solveid, bool need, bool noKeep, int nY) {
  const int km = lsKeepMode;
  lsKeepMode = 0;
  if (km == 0) return 0;
  if (km == 3 || ((km == 2 || km == 4) && 4 * lsRepIv != lsRepS->iv.size())) {
    lsKeepCnt(3); lsRepS = NULL; lsForceRepS = NULL; return 1;
  }
  if (km == 4) {   // extend replay: lsAdjSteps / lsAdjSegs are built (lsKeepTo0)
    lsRepS = NULL;
    if (lsForceRepS == NULL) { lsKeepCnt(1); _lsKeepCnt[6]++; }
    return 0;
  }
  const bool good = ind->rc[0] >= 0 && ind->err == 0 && !lsAdjSegs.empty();
  if (km == 2) {
    const lsKeptSlot &R = *lsRepS;
    lsRepS = NULL;
    if (need) {
      const int n = R.k[0];
      rxMemResize(adjointKeep, lsAdjSteps, R.steps.size());
      for (size_t i = 0; i < R.steps.size(); ++i) { lsStepCopy(lsAdjSteps[i], R.steps[i]); rxMemAssign(adjointKeep, lsAdjSteps[i].y, R.yAll.data() + i * n, R.yAll.data() + i * n + nY); }
      lsAdjSegs = R.segs;
      for (lsAdjSeg &g : lsAdjSegs) rxMemResize(adjointKeep, g.y0, nY);
    }
    lsKeepCnt(1);
    return 0;
  }
  // km == 1: verify, or keep
  if (lsRepS != NULL && lsVerX) {   // extend: the driver replays it and compares
    lsVerX = false;
    if (!good) { lsKeepCnt(5); lsRepS = NULL; return 0; }
    lsForceRepS = lsRepS;
    lsRepS = NULL;
    return 2;
  }
  if (lsRepS != NULL) {
    lsKeepCnt(good && lsKeepSame(*lsRepS, lsKeepT, nY) ? 4 : 5);
    lsRepS = NULL;
    return 0;
  }
  lsKeptSlot *Sp = lsKeepS, &T = lsKeepT;
  lsKeepS = NULL;
  const int ndSub = lsKeepNdSub;
  lsKeepNdSub = -1;
  lsAdjNrec = lsAdjNbase;
  lsKeepCapN = 0;
  if (!good || noKeep || lsKeepOver) return 0;   // (S keeps what it held)
  // the record's widths, the per-solve cap and the budget first: a refusal leaves S's old
  // record valid with its budget share
  const size_t ns = lsAdjSteps.size();
  const int n = T.k[0];
  for (size_t i = 0; i < ns; ++i) if ((int)lsAdjSteps[i].y.size() != n) return 0;
  // every slot (subject or thread scratch) counts all its doubles against the budget
  long long nd = 0;
  for (const lsAdjStep &s : lsAdjSteps) nd += (long long)s.y.size() + 24;
  for (const lsAdjSeg &g : lsAdjSegs) nd += (long long)g.y0.size() + 8;
  nd += (long long)(T.iv.size() + T.ivY0.size() + T.ivY.size() + T.ivP.size() + T.ivS.size() / 2 +
                    T.par.size() + T.tol.size() + T.dat.size() + 2 * T.k[0]);
  if (!rk4sKeepAccN(Sp->acc, nd)) return 0;
  if (ndSub >= 0) {   // a new node slot: created now, with the budget share just taken
    lsKeptSlot &D = *_lsKs.node(_lsKs.sub[(size_t)ndSub], (int)lsKeepNdC);
    rk4sKeepAccN(D.acc, 0);   // (a slot made meanwhile: its share returns)
    D.acc = Sp->acc; Sp->acc = 0;
    Sp = &D;
  }
  lsKeptSlot &S = *Sp;
  S.ok = false;
  // copied flat into the hot thread scratch (no allocation once warm); the live record
  // keeps its own memory (a swap would hand it a cold older record to free and refill)
  rxMemResize(adjointKeep, S.steps, ns);
  rxMemResize(adjointKeep, S.yAll, ns * (size_t)n);
  for (size_t i = 0; i < ns; ++i) {
    lsStepCopy(S.steps[i], lsAdjSteps[i]);
    memcpy(S.yAll.data() + i * n, lsAdjSteps[i].y.data(), sizeof(double) * n);
  }
  S.segs = lsAdjSegs;
  S.iv.swap(T.iv); S.ivS.swap(T.ivS); S.ivY0.swap(T.ivY0); S.ivY.swap(T.ivY); S.ivP.swap(T.ivP); S.ivR.swap(T.ivR);
  S.par.swap(T.par); S.tol.swap(T.tol); S.dat.swap(T.dat);
  memcpy(S.d, T.d, sizeof(T.d)); memcpy(S.k, T.k, sizeof(T.k));
  S.model = T.model;
  S.gen = ++_lsKeepGen;
  S.ok = true;
  lsKeepCnt(0);
  return 0;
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
  lsAdjPlainReset();   // (a longjmp out of an earlier solve)
  int cSub = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[cSub]);
  int nBase = op->adjNbase;
  int np    = op->adjNp;
  int eff   = rxEffNeq(ind, op);
  int fxOff = op->adjFxOff, fpOff = op->adjFpOff, sensOff = op->adjSensOff;
  const bool seeded = rk4sSeedActive();
  // the rx__sens_* slots of a slot-less expansion would be written past the row
  const bool slots = !seeded && sensOff >= 0 && sensOff + nBase * np <= eff;
  const int adjK = (op->adjoint && (seeded || sensOff + nBase * np <= eff)) ? 1 : 0;
  // keep stats (rxAdjKeepStats): solve wall time while a keep store is armed
  struct lsKeepClock {
    bool on; int adj; std::chrono::steady_clock::time_point t0;
    explicit lsKeepClock(int a) : on(!_rxKs.sub.empty()), adj(a) { if (on) t0 = std::chrono::steady_clock::now(); }
    ~lsKeepClock() {
      if (on) rk4sKeepTimeLs(adj, (long long)std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now() - t0).count());
    }
  } _lsKeepClock(adjK);

  // the transpose chains segments at events: an event without a re-init
  // (istateReset = FALSE) is not in the recorded map
  if (!rx->istateReset) {
    rxSolveWarnPush(ind->id, "liblsodaadj needs istateReset = TRUE; its sensitivities are NaN");
    ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
    lsAdjNanSlots(op, ind, nBase, np, sensOff);
    return;
  }

  // a trial solve (what 21) with no backward: plain liblsoda, not recorded
  if (!seeded && lsPlainOn() && (!slots || nBase <= 0)) {
    ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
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
  lsAdjNrec = nBase;
  lsTailBadT = 0;
  auto lsFwd = [&]() {
    lsAdjActive = true;                 // ind_liblsoda0 installs the ctx hooks
    lsAdjInd = ind;
    // keep / replay (lsKeepBegin); a slot-less expansion's plain solve (as rk4s: the layout of
    // the last adjoint model can stay installed for the inner model) is plain
    lsKeepModelT = c_dydt;
    lsKeepAdjT = adjK;
    ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
    lsKeepModelT = NULL;
    lsAdjActive = false;
    lsAdjInd = NULL;
    lsSplitOn = false;
  };
  lsFwd();
  if (!lsAdjSegs.empty()) lsAdjSegs.back().stepEnd = lsAdjSteps.size();   // close the final segment
  if (lsKeepMode != 0) {
    const int nY = std::max(nBase, std::min(lsAdjNrec, eff));
    // a layout-less op (nBase 0: plain model) has slots but no backward: kept
    const int ke = lsKeepEnd(rx, ind, solveid, seeded || slots, seeded || (slots && nBase > 0), nY);
    if (ke == 1) {   // replay aborted
      _rxReplaySkip = true;
      lsNestT = 1;   // (keeps a no-split request of an enclosing re-solve)
      ind_liblsodaadj_0(rx, op, opt, solveid, c_dydt_ll, c_dydt, u_inis);
      _rxReplaySkip = false;
      return;
    }
    if (ke == 2) {   // verify an extend replay: replay it (lsForceRepS) and compare with the fresh solve
      std::vector<lsAdjStep> fSteps; std::vector<lsAdjSeg> fSegs;
      fSteps.swap(lsAdjSteps); fSegs.swap(lsAdjSegs);
      const size_t nRow = (size_t)ind->n_all_times * (size_t)eff;
      std::vector<double> fRows(ind->solve, ind->solve + nRow), fPar(ind->par_ptr, ind->par_ptr + rx->npars);
      const int fRc = ind->rc[0];
      lsAdjSteps.clear(); lsAdjSegs.clear();
      lsFwd();
      const int ke2 = lsKeepMode != 0 ? lsKeepEnd(rx, ind, solveid, true, true, nY) : 1;
      lsForceRepS = NULL;
      if (!lsAdjSegs.empty()) lsAdjSegs.back().stepEnd = lsAdjSteps.size();
      if (!fSegs.empty()) fSegs.back().stepEnd = fSteps.size();
      bool eq = ke2 == 0 && fRc == ind->rc[0] && fSteps.size() == lsAdjSteps.size() && fSegs.size() == lsAdjSegs.size() &&
        lsBitEq(fRows.data(), ind->solve, nRow) && lsBitEq(fPar.data(), ind->par_ptr, fPar.size());
      for (size_t i = 0; eq && i < fSteps.size(); ++i) {
        const lsAdjStep &a = fSteps[i], &b = lsAdjSteps[i];
        eq = lsBitEq(&a.tn, &b.tn, 1) && lsBitEq(&a.h, &b.h, 1) && a.nq == b.nq && a.nqNext == b.nqNext &&
          a.meth == b.meth && a.seg == b.seg && lsBitEq(&a.hNext, &b.hNext, 1) && lsBitEq(&a.rh, &b.rh, 1) &&
          lsBitEq(&a.rInc, &b.rInc, 1) && a.dOrder == b.dOrder && a.nq >= 0 && a.nq < 13 &&
          lsBitEq(a.el + 1, b.el + 1, (size_t)a.nq + 1) &&
          a.y.size() == b.y.size() && lsBitEq(a.y.data(), b.y.data(), a.y.size());
      }
      for (size_t i = 0; eq && i < fSegs.size(); ++i) {
        const lsAdjSeg &a = fSegs[i], &b = lsAdjSegs[i];
        eq = lsBitEq(&a.t0, &b.t0, 1) && lsBitEq(&a.h0, &b.h0, 1) && a.stepBegin == b.stepBegin &&
          a.stepEnd == b.stepEnd && a.restart == b.restart && a.y0.size() == b.y0.size() &&
          lsBitEq(a.y0.data(), b.y0.data(), a.y0.size());
      }
      lsKeepCnt(eq ? 4 : 5);
      if (ke2 != 0) {   // the replay did not run: the fresh solve goes on
        fSteps.swap(lsAdjSteps); fSegs.swap(lsAdjSegs);
        std::copy(fRows.begin(), fRows.end(), ind->solve);
        std::copy(fPar.begin(), fPar.end(), ind->par_ptr);
        ind->rc[0] = fRc;
      }
    }
  }
  if (lsTailBadT) {
    // a slaved corrector that did not reach roundoff: the transpose (P^T at the fixed point)
    // would not be this solve's map, so the subject solves again unsplit (the full polished
    // (x, S, sigma) solve, no replay), whose map the backward is exact for
    lsTailBadT = 0;
    _lsStTailRedo.fetch_add(1, std::memory_order_relaxed);
    lsNoSplitE = _lsSplitEp.load();
    lsNestT = 1;
    _rxReplaySkip = true;
    ind_liblsodaadj_0(rx, op, opt, solveid, c_dydt_ll, c_dydt, u_inis);
    _rxReplaySkip = false;
    lsNoSplitE = 0;
    return;
  }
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
  for (int sg = 0; sg < nSeg; ++sg) {
    if (lsAdjSegs[sg].restart) continue;
    double t0 = lsAdjSegs[sg].t0;
    std::vector<lsAdjJump> &J = lsAdjSegs[sg].jumps;
    for (int i = 0; i < nAll; ++i) {
      int ev = getEvid(ind, ind->ix[i]);
      if (fabs(ind->timeThread[ind->ix[i]] - t0) > 1e-8) continue;
      if (isObs(ev)) { obsJumpK[i] = (int)J.size(); continue; }
      lsAdjJump jp = {-1, -1, 1.0, 0.0, 0.0, false};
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
      _lsSsRate > _lsSsRate2 && _lsSsCmt >= 0 && _lsSsCmt < nBase) {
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
        if (c < 0) continue;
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

  // Per-step linearisation (F_X, F_p, the LU of P = I - h el1 F_X and the infusion
  // forcing block), evaluated once and shared by every sweep of the subject.
  const size_t nfx = (size_t)nBase * nBase, nfp = (size_t)nBase * np;
  const bool cache = (double)nStep * (2.0 * nfx + nfp) < 2.5e7;
  std::vector<double> cFx, cLu, cFp, cDr; std::vector<int> cPiv; std::vector<char> cHave, cLuHave;
  if (cache) { cFx.resize(nStep * nfx); cLu.resize(nStep * nfx); cFp.resize(nStep * nfp); cPiv.resize(nStep * nBase); cHave.assign(nStep, 0); cLuHave.assign(nStep, 0); }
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
  // F_X, F_p and the infusion forcing block of step n (cached per step: the sweeps of the
  // subject, the x-only and the block paths share them)
  auto stepEval = [&](size_t n, const double *&fx, const double *&fp, const double *&dr) {
    const lsAdjStep &st = lsAdjSteps[n];
    const bool inf = segInf(st.seg);
    if (cache && cHave[n]) {
      fx = &cFx[n * nfx]; fp = &cFp[n * nfp]; dr = inf ? &cDr[n * nfp] : NULL;
      return;
    }
    const double *fx0, *fp0;
    lsAdjEval(cSub, st.tn, st.y.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
    if (inf) fbFill(st.seg, lhs, drRow.data());
    if (cache) {
      std::copy(fx0, fx0 + nfx, &cFx[n * nfx]); std::copy(fp0, fp0 + nfp, &cFp[n * nfp]);
      if (inf) { if (cDr.empty()) cDr.assign(nStep * nfp, 0.0); std::copy(drRow.begin(), drRow.end(), &cDr[n * nfp]); }
      cHave[n] = 1;
      fx = &cFx[n * nfx]; fp = &cFp[n * nfp]; dr = inf ? &cDr[n * nfp] : NULL;
    } else {
      fx = fx0; fp = fp0; dr = inf ? drRow.data() : NULL;
    }
  };
  // ... and the LU of P^T = (I - h el1 F_X)^T
  auto stepLin = [&](size_t n, const double *&fx, const double *&fp, const double *&lu, const int *&pv,
                     const double *&dr) {
    const lsAdjStep &st = lsAdjSteps[n];
    stepEval(n, fx, fp, dr);
    if (cache && cLuHave[n]) { lu = &cLu[n * nfx]; pv = &cPiv[n * nBase]; return; }
    double *L = cache ? &cLu[n * nfx] : Pmat.data();
    int *P = cache ? &cPiv[n * nBase] : piv.data();
    const double he = st.h * st.el[1];
    for (size_t q = 0; q < nfx; ++q) L[q] = -he * fx[q];
    for (int a = 0; a < nBase; ++a) L[(size_t)a * nBase + a] += 1.0;
    lsLuF(L, nBase, P);
    if (cache) cLuHave[n] = 1;
    lu = L; pv = P;
  };
  // the infusion forcing block at step st into out
  auto drAt = [&](const lsAdjStep &st, double *out) {
    for (int i = 0; i < eff; ++i) A[i] = 0.0;
    for (int i = 0; i < nBase; ++i) A[i] = st.y[i];
    calc_lhs(cSub, st.tn, A.data(), lhs);
    fbFill(st.seg, lhs, out);
  };
  // Forward-sensitivity base (x, S_1, ..., S_q), S_k' = J_x S_k + f_pk: J is block lower
  // triangular and the x rows of F_X read x alone.  The size nx of x is the caller's
  // (.rxLsodaAdjOpt(blocks = nx), else the forward's block layout); the forward may drop its
  // own block P (a large tail), the base layout stays.
  //  - x-only: a costate that is zero beyond the first nx states stays so (P^T is block upper
  //    triangular), so the step needs the nx x nx block of F_X, its nx LU and the x rows of
  //    F_p alone, not the nBase LU; the numbers are the full path's (its LU never pivots outside
  //    the x block and the other rows multiply zero).
  //  - block: S_k's diagonal block is the rows / columns I_k of J_x (all of them, or fewer when
  //    the forward pruned the structurally zero rows of S_k, as .rxLsodaAdjOpt(blockMap =)
  //    gives), so P^T w = a is w_Sk = P_Ik^-T a_Sk, then w_x = P_x^-T (a_x + h el1 C^T w_S) with
  //    C^T w_S the x part of F_X^T [0; w_S]: the nx LU and the I_k sub-LUs instead of the nBase
  //    LU.  The layout is checked against the full F_X of the first step (else the full path).
  const int bNx = _lsAdjBlockNx > 0 ? _lsAdjBlockNx : lsAdjBlkNx;
  const bool bOk = bNx > 0 && nBase > bNx;
  std::vector<int> bBk, bXi;   // block and x row of each base state
  int bQ = 0;
  if (bOk) {
    rxMemAssign(adjointSweep, bBk, (size_t)nBase, -1); rxMemAssign(adjointSweep, bXi, (size_t)nBase, -1);
    const bool useMap = (int)_lsAdjBlockMap.size() == nBase;
    bool ok = useMap || nBase % bNx == 0;
    std::vector<char> seen;
    for (int r = 0; r < nBase && ok; ++r) {
      const int m = useMap ? _lsAdjBlockMap[r] : r;
      bBk[r] = m >= 0 ? m / bNx : -1; bXi[r] = m >= 0 ? m % bNx : -1;
      ok = m >= 0 && (r < bNx ? (bBk[r] == 0 && bXi[r] == r) : bBk[r] > 0);
      if (ok) {
        bQ = std::max(bQ, bBk[r]);
        if ((size_t)m >= seen.size()) rxMemResize(adjointSweep, seen, (size_t)m + 1, 0);
        ok = !seen[(size_t)m]; seen[(size_t)m] = 1;
      }
    }
    if (!ok) bQ = 0;
  }
  const int xoN0 = (_lsAdjXo && bOk) ? bNx : 0;   // x-only candidate size
  int blkOn = (_lsAdjXo && bOk && bQ >= 1) ? -1 : 0;   // -1 unchecked
  // block k's base positions (in base order), and whether it is the whole x set in order at
  // consecutive positions (then the nx LU solves it in place)
  std::vector<std::vector<int> > bPos((size_t)bQ + 1);
  for (int r = bNx; r < nBase && blkOn; ++r) bPos[(size_t)bBk[r]].push_back(r);
  std::vector<char> bFull((size_t)bQ + 1, 0);
  for (int k = 1; k <= bQ; ++k) {
    bool f = (int)bPos[k].size() == bNx;
    for (int i = 0; f && i < bNx; ++i) f = bXi[bPos[k][i]] == i && bPos[k][i] == bPos[k][0] + i;
    bFull[k] = f;
  }
  // the nx LU of P_x^T per step, shared by the x-only and the block paths: cxHave 1 built,
  // 2 the step's x rows of F_X read beyond x (neither path)
  const size_t nxx = (size_t)xoN0 * xoN0;
  std::vector<double> cxLu, xLuT, bSubAll; std::vector<int> cxPiv, xPivT, bSubPAll; std::vector<char> cxHave, bSubOk;
  std::vector<size_t> bSubOff, bSubPOff;
  std::vector<double> bTmp;
  if (xoN0 > 0) {
    if (cache) {
      rxMemAssign(adjointSweep, cxLu, nStep * nxx, 0.0); rxMemAssign(adjointSweep, cxPiv, nStep * (size_t)xoN0, 0);
      rxMemAssign(adjointSweep, cxHave, nStep, 0);
    } else {
      rxMemAssign(adjointSweep, xLuT, nxx, 0.0); rxMemAssign(adjointSweep, xPivT, (size_t)xoN0, 0);
    }
  }
  long xoSteps = 0, xoFull = 0, blkSteps = 0;   // x-only steps, full steps of such a sweep, block steps
  struct xoFlush {
    long &a, &b, &c;
    ~xoFlush() {
      if (a) _lsStXo.fetch_add(a, std::memory_order_relaxed);
      if (b) _lsStXoF.fetch_add(b, std::memory_order_relaxed);
      if (c) _lsStBlk.fetch_add(c, std::memory_order_relaxed);
    }
  } _xoFlush{xoSteps, xoFull, blkSteps};
  // step n's nx LU (false: its x rows read beyond x), with F_X, F_p and the forcing block
  auto stepLinX = [&](size_t n, const double *&fx, const double *&fp, const double *&dr,
                      const double *&lu, const int *&pv) -> bool {
    stepEval(n, fx, fp, dr);
    if (cache && cxHave[n] == 2) return false;
    if (cache && cxHave[n] == 1) { lu = &cxLu[n * nxx]; pv = &cxPiv[n * (size_t)xoN0]; return true; }
    for (int a = 0; a < xoN0; ++a)
      for (int b = xoN0; b < nBase; ++b)
        if (fx[(size_t)a * nBase + b] != 0.0) { if (cache) cxHave[n] = 2; return false; }
    const lsAdjStep &st = lsAdjSteps[n];
    const double he = st.h * st.el[1];
    double *L = cache ? &cxLu[n * nxx] : xLuT.data();
    int *P = cache ? &cxPiv[n * (size_t)xoN0] : xPivT.data();
    for (int j = 0; j < xoN0; ++j) for (int i = 0; i < xoN0; ++i) L[i + (size_t)j * xoN0] = -he * fx[(size_t)j * nBase + i];
    for (int a = 0; a < xoN0; ++a) L[(size_t)a * xoN0 + a] += 1.0;
    lsLuF(L, xoN0, P);
    if (cache) cxHave[n] = 1;
    lu = L; pv = P;
    return true;
  };
  // the layout against the full F_X of the first step: zero blocks exact, diagonal blocks
  // = J_x[I_k, I_k] to roundoff
  auto blkCheck = [&]() {
    const double *fx, *fp, *dr;
    stepEval(0, fx, fp, dr);
    bool ok = true;
    double sc = 0.0;
    for (int a = 0; a < bNx; ++a) for (int b = 0; b < bNx; ++b) sc = std::max(sc, fabs(fx[(size_t)a * nBase + b]));
    for (int r = 0; r < nBase && ok; ++r) {
      for (int c = bNx; c < nBase && ok; ++c) {
        const double v = fx[(size_t)r * nBase + c];
        if (bBk[c] != bBk[r]) ok = v == 0.0;
        else ok = fabs(v - fx[(size_t)bXi[r] * nBase + bXi[c]]) <= 1e-12 * (sc + 1e-300);
      }
    }
    blkOn = ok ? 1 : 0;
  };
  // the block P^-T solve into w (w_S by the diagonal blocks, then w_x), p1 += h F_X^T w,
  // p2 -= w, mu += h F_p^T w
  auto blkCorrT = [&](size_t n, const double *fx, const double *fp, const double *L, const int *pv_,
                      double *p1, double *p2, std::vector<double> &mu) {
    const lsAdjStep &st = lsAdjSteps[n];
    const double h = st.h, he = h * st.el[1];
    std::fill(w.begin(), w.end(), 0.0);
    // the pruned blocks' P_Ik LUs: per step, kept for every sweep (bSubOk)
    if (bSubOk.empty()) {
      rxMemAssign(adjointSweep, bSubOff, (size_t)bQ + 2, 0); rxMemAssign(adjointSweep, bSubPOff, (size_t)bQ + 2, 0);
      for (int k = 1; k <= bQ; ++k) {
        const size_t m = bFull[k] ? 0 : bPos[k].size();
        bSubOff[k + 1] = bSubOff[k] + m * m; bSubPOff[k + 1] = bSubPOff[k] + m;
      }
      rxMemAssign(adjointSweep, bSubAll, (cache ? nStep : 1) * bSubOff[bQ + 1], 0.0);
      rxMemAssign(adjointSweep, bSubPAll, (cache ? nStep : 1) * bSubPOff[bQ + 1], 0);
      rxMemAssign(adjointSweep, bSubOk, cache ? nStep : 1, 0);
    }
    const size_t bi = cache ? n : 0;
    double *sub = bSubAll.data() + bi * bSubOff[bQ + 1];
    int *subP = bSubPAll.data() + bi * bSubPOff[bQ + 1];
    const bool subHave = bSubOk[bi] != 0;
    for (int k = 1; k <= bQ; ++k) {
      const std::vector<int> &R = bPos[k];
      const int m = (int)R.size();
      if (bFull[k]) { for (int i = 0; i < m; ++i) w[R[i]] = adjAcor[R[i]]; lsLuN(L, bNx, pv_, &w[R[0]]); continue; }
      // P_Ik^T = I - he J_x[I_k, I_k]^T (column-major), its LU, then the solve
      double *S = sub + bSubOff[k];
      int *Pv = subP + bSubPOff[k];
      if (!subHave) {
        for (int j = 0; j < m; ++j) for (int i = 0; i < m; ++i)
          S[i + (size_t)j * m] = (i == j ? 1.0 : 0.0) - he * fx[(size_t)bXi[R[j]] * nBase + bXi[R[i]]];
        lsLuF(S, m, Pv);
      }
      rxMemResize(adjointSweep, bTmp, (size_t)m);
      for (int i = 0; i < m; ++i) bTmp[i] = adjAcor[R[i]];
      lsLuN(S, m, Pv, bTmp.data());
      for (int i = 0; i < m; ++i) w[R[i]] = bTmp[i];
    }
    bSubOk[bi] = cache ? 1 : 0;   // (without the cache the sub-LUs are rebuilt)
    // w_x: (I - he J_x^T) w_x = a_x + he C^T w_S, C^T w_S the x columns of F_X over the S rows
    for (int b = 0; b < bNx; ++b) {
      double v = 0.0;
      for (int a = bNx; a < nBase; ++a) v += fx[(size_t)a * nBase + b] * w[a];
      w[b] = adjAcor[b] + he * v;
    }
    lsLuN(L, bNx, pv_, w.data());
    for (int b = 0; b < nBase; ++b) { double v = 0; for (int a = 0; a < nBase; ++a) v += fx[(size_t)a * nBase + b] * w[a]; p1[b] += h * v; }
    for (int c = 0; c < nBase; ++c) p2[c] += -w[c];
    for (int p = 0; p < np; ++p) { double v = 0; for (int a = 0; a < nBase; ++a) v += fp[(size_t)a * np + p] * w[a]; mu[p] += h * v; }
  };
  // Transpose one recorded step n in place on lamFlat (TRANSITION^T -> STEP^T ->
  // BRIDGE^T), accumulating the parameter quadrature into mu.  hPrevEnd for the
  // rejection bridge is segment-aware: a segment's first step bridges from its
  // own init h0, not the previous segment's last step.
  auto stepTransposeN = [&](size_t n, std::vector<double> &mu) {
    const lsAdjStep &st = lsAdjSteps[n];
    int nq = st.nq; double h = st.h;
    const double *fx = NULL, *fp = NULL, *lu = NULL, *dr = NULL; const int *pv = NULL;
    // x-only: the costate must be zero beyond the first xo states (else this step takes the block
    // or the full path)
    int xo = xoN0;
    if (xo) {
      for (size_t r0 = 0; xo && r0 < nRow; r0 += (size_t)nBase) {
        const double *lr = &lamFlat[r0];
        for (int c = xo; c < nBase; ++c) if (lr[c] != 0.0) { xo = 0; break; }
      }
      if (xo && !stepLinX(n, fx, fp, dr, lu, pv)) xo = 0;
    }
    if (xoN0) { if (xo) ++xoSteps; else ++xoFull; }   // (a block step counts in both)
    // else the block path when the layout is one (checked once, on the first step it is needed)
    bool blk = false;
    if (!xo && blkOn < 0) blkCheck();
    if (!xo && blkOn > 0) blk = stepLinX(n, fx, fp, dr, lu, pv);
    if (blk) ++blkSteps;
    if (!xo && !blk) stepLin(n, fx, fp, lu, pv, dr);
    // an x-only step works on the costate's first xo columns (the rest stay zero)
    const int nC = xo ? xo : nBase;
    // TRANSITION^T: scaleh^T then order^T (x-only: the columns beyond xo of lamFlat, acorExtra,
    // adjAcor and adjPred are zero or never read, so only the first xo are set)
    std::fill(acorExtra.begin(), acorExtra.begin() + nC, 0.0);
    if (!xo) std::fill(acorExtra.begin() + nC, acorExtra.end(), 0.0);
    { int nqF = st.nqNext; double rp = 1.0;
      for (int j = 1; j <= nqF + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nC; ++c) lamj[c] *= rp; rp *= st.rh; }
      if (st.dOrder == 1) { double *top = &lamFlat[(size_t)(nq + 2) * nBase]; for (int c = 0; c < nC; ++c) { acorExtra[c] += st.rInc * top[c]; top[c] = 0.0; } }
    }
    // STEP^T: UPDATE^T -> CORRECT^T -> PREDICT^T
    for (int c = 0; c < nC; ++c) adjAcor[c] = acorExtra[c];
    if (!xo) {
      for (int c = nC; c < nBase; ++c) adjAcor[c] = acorExtra[c];
      std::fill(adjPred.begin(), adjPred.end(), 0.0);
    }
    for (int j = 1; j <= nq + 1; ++j) { const double *lamj = &lamFlat[(size_t)j * nBase]; double *pj = &adjPred[(size_t)j * nBase]; double ej = st.el[j]; for (int c = 0; c < nC; ++c) { pj[c] = lamj[c]; adjAcor[c] += ej * lamj[c]; } }
    double *p1 = &adjPred[(size_t)1 * nBase]; double *p2 = &adjPred[(size_t)2 * nBase];
    if (blk) {
      blkCorrT(n, fx, fp, lu, pv, p1, p2, mu);
    } else if (xo) {
      for (int c = 0; c < xo; ++c) w[c] = adjAcor[c];
      for (int c = xo; c < nBase; ++c) w[c] = 0.0;
      lsLuN(lu, xo, pv, w.data());
      for (int b = 0; b < xo; ++b) { double v = 0; for (int a = 0; a < xo; ++a) v += fx[(size_t)a * nBase + b] * w[a]; p1[b] += h * v; }
      for (int c = 0; c < xo; ++c) p2[c] += -w[c];
      for (int p = 0; p < np; ++p) { double v = 0; for (int a = 0; a < xo; ++a) v += fp[(size_t)a * np + p] * w[a]; mu[p] += h * v; }
    } else {
      for (int c = 0; c < nBase; ++c) w[c] = adjAcor[c];
      if (nBase > 0) lsLuN(lu, nBase, pv, w.data());
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx[a * nBase + b] * w[a]; p1[b] += h * s; }
      for (int c = 0; c < nBase; ++c) p2[c] += -w[c];
      for (int p = 0; p < np; ++p) { double s = 0; for (int a = 0; a < nBase; ++a) s += fp[a * np + p] * w[a]; mu[p] += h * s; }
    }
    // modeled rate()/dur() in-window forcing: inside the infusion the RHS gains +R, so
    // F_p[cmt] gains durMult*dR/dp[cmt] -> mu += h*durMult*dR/dp[cmt]*w[cmt].
    if (dr != NULL) fbQuad(dr, h, w.data(), mu);
    for (int j = 1; j <= nq; ++j) for (int i1 = nq; i1 >= j; --i1) { double *dst = &adjPred[(size_t)(i1 + 1) * nBase]; const double *src = &adjPred[(size_t)i1 * nBase]; for (int c = 0; c < nC; ++c) dst[c] += src[c]; }
    if (xo) { for (size_t r0 = 0; r0 < nRow; r0 += (size_t)nBase) std::fill(&lamFlat[r0], &lamFlat[r0] + nC, 0.0); }
    else std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
    for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; const double *pj = &adjPred[(size_t)j * nBase]; for (int c = 0; c < nC; ++c) lamj[c] = pj[c]; }
    // BRIDGE^T (segment-aware)
    double hPrevEnd = (n == lsAdjSegs[st.seg].stepBegin) ? lsAdjSegs[st.seg].h0 : lsAdjSteps[n - 1].hNext;
    double rhB = h / hPrevEnd;
    if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nC; ++c) lamj[c] *= rp; rp *= rhB; } }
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
    {   // the init h0 f(y0)
      lsAdjEval(cSub, Sg.t0, Sg.y0.data(), nBase, eff, fxOff, fpOff, A.data(), lhs, &fx0, &fp0);
      for (int p = 0; p < np; ++p) { double s = 0; for (int c = 0; c < nBase; ++c) s += fp0[c * np + p] * lam2[c]; mu[p] += Sg.h0 * s; }
      if (segInf(seg)) {   // infusion forcing in h0 f(y0)
        fbFill(seg, lhs, sgFb.data());
        fbQuad(sgFb.data(), Sg.h0, lam2, mu);
      }
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx0[a * nBase + b] * lam2[a]; lamY0[b] = lam1[b] + Sg.h0 * s + pend[(size_t)nJmp * nBase + b]; }
    }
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
  const bool doCheck = !anyTail && lsSsSeg <= 0 && (_lsAdjCheck != 0 || getenv("RX_LSADJ_SELFCHECK") != NULL);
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
      dydt(neqP, Sg.t0, Aw.data(), fEval.data());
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
