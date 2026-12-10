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
  // the corrector as liblsoda executed it: nIt function evaluations at the iterates it[k] (nBase each;
  // it[0] the predicted state); chord: Newton passes through the matrix P of snapshot pIdx (else
  // functional iteration)
  int nIt = 0, pIdx = -1; bool chord = false;
  std::vector<double> it;
};
// P = I - hl0 J(t, y) as liblsoda built it (prja): the chord iteration's matrix until the next rebuild
struct lsAdjP { double t, hl0; std::vector<double> y; };
// A segment is a maximal run of accepted steps between liblsoda re-initialisations.
// liblsoda resets ctx->state=1 after every interior dose/reset, so the
// Nordsieck history restarts at order 1 with a fresh (t0,y0,h0) at each event -- the
// trajectory is a chain of segments joined by state jumps.
// A state-jump event at a segment start, reconstructed from the event table:
//   0 additive bolus (dPhi/dy=I) | 3 reset (y:=inits, dPhi/dy=0) | 8 ss=1 (y:=Y_ss(p),
//   dPhi/dy=0, adds lambda^T dY_ss/dp) | 5 replace (y[cmt]:=val, row cmt 0) |
//   6 multiply (y[cmt]*=factor) | 9 ss=2 (y += Y_ss_new) | 20 compartment off (y[cmt]:=its initial value, a constant) | 21 phantom (no map).  amt is the raw dose or value (modeled-F mu), amtF =
//   F*amt, the amount that lands (modeled-alag mu); pre is a multiply's pre-event
//   y[cmt] (rxAdjJumpPre).
//   ni is the newind the forward pass saw at a bolus (1 = the first record).
//   rec: a bolus's own data record (its sorted position): the forward solve read the modeled alag() with that record's
//   covariates, whatever time the dose lands at.  amtFt: d(F*amt)/dt at the landing time through the covariates F reads
//   (not zero for an interpolated one): the landing time moves with a modeled lag, and F is read there.
struct lsAdjEv { int type, cmt; double factor, amt, amtF; int ni = 2; double pre = 0.0; bool ss2 = false; int rec = -1; double amtFt = 0.0; };   // ss2: an ss = 2 bolus (read as the bolus it is here)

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
  rxAdjHeapVec lagRec;   // per cmt: the sorted position of the record whose alag() moved that start/stop (-1: unknown)
  rxAdjHeapVec lagRate;  // rate change per cmt from a lagged infusion start/stop
                                // opening this segment -> mu += -dR*dlag/dp*lam[cmt].
  // what the model's right-hand side reads from the record state while this segment is integrated: the
  // compartments' on flags (a compartment switched off has d/dt = 0 and is read as 0) and the dose history
  // (tlast, tfirst, curDose, then per compartment; dosenum): the reversal evaluates with them, not the end
  // of the solve's
  rxAdjHeapVec onS, doseS;
  int dosenumS = 0;
};
// v[c] += x on a per-cmt infusion weight, allocated on first use
static inline void lsAdjAddW(rxAdjHeapVec &v, int nBase, int c, double x) {
  if (v.empty()) rxAdjAssign(v, nBase, 0.0);
  v[c] += x;
}

// the dose-history state of ind as one snapshot: tlast, tfirst, curDose, then tlastS, tfirstS, curDoseS
static inline void lsAdjDoseGet(const rx_solving_options_ind *ind, int nc, double *o) {
  o[0] = ind->tlast; o[1] = ind->tfirst; o[2] = ind->curDose;
  for (int i = 0; i < nc; ++i) { o[3 + i] = ind->tlastS[i]; o[3 + nc + i] = ind->tfirstS[i]; o[3 + 2 * nc + i] = ind->curDoseS[i]; }
}
static inline void lsAdjDoseSet(rx_solving_options_ind *ind, int nc, const double *o) {
  ind->tlast = o[0]; ind->tfirst = o[1]; ind->curDose = o[2];
  for (int i = 0; i < nc; ++i) { ind->tlastS[i] = o[3 + i]; ind->tfirstS[i] = o[3 + nc + i]; ind->curDoseS[i] = o[3 + 2 * nc + i]; }
}

// Thread-local recording state (serial per subject; par is P6).
// (one thread_local object: each access to a thread_local from a shared library is a call, so a hook takes one reference)
struct lsAdjTlsT {
  bool active = false; int nbase = 0;
  std::vector<lsAdjStep> steps; std::vector<lsAdjSeg> segs; std::vector<lsAdjP> ps;
  rx_solving_options_ind *ind = NULL;   // for the InfusionRate snapshot
  bool anyOff = false;                  // a compartment was switched off at some segment's start
  std::vector<double> curIt;            // the running corrector's iterates
  int curN = 0, curMiter = 0;
  bool passes = false;                  // record the corrector passes (a seeded solve, or the debugging switch)
  // known rows of a set of the next pass (rxode2AdjKnownRows): w[knDst[b * knM + i]] = sum_k knCoef[b * knPrev + k]
  // (the previous pass's set k's w)[knSrc[b * knM + i]]
  int knSet = -1, knBlk = 0, knM = 0, knPrev = 0;
  std::vector<int> knDst, knSrc; std::vector<double> knCoef;
  // the state right before each record's events (kept when a lag time reads a direction: lagPair)
  bool keepPre = false; std::vector<double> preT; std::vector<std::vector<double> > preY;
};
static thread_local lsAdjTlsT lsAdjTls;
// From the K-set callback, for set `set` of the pass it is about to return: the costate rows dst (nBlk x m states)
// are not integrated; they are the combination coef (nBlk x nPrev) of the previous pass's sets' rows src (the
// S blocks of the final FOCEI sweep are combinations of the x adjoints already swept).  The engine takes their
// per-step solves from the previous pass; nBlk <= 0 clears.  liblsodaadj's small-block reversal only: another
// engine ignores it, so the set's cover must hold those rows' seeds as well.
extern "C" void rxode2AdjKnownRows(int set, int nBlk, int m, const int *dst, const int *src, const double *coef, int nPrev) {
  lsAdjTlsT &T = lsAdjTls;
  T.knSet = -1; T.knBlk = 0;
  if (nBlk <= 0 || m <= 0 || nPrev <= 0 || dst == NULL || src == NULL || coef == NULL) return;
  T.knSet = set; T.knBlk = nBlk; T.knM = m; T.knPrev = nPrev;
  rxMemAssign(adjointSweep, T.knDst, dst, dst + (size_t)nBlk * m); rxMemAssign(adjointSweep, T.knSrc, src, src + (size_t)nBlk * m);
  rxMemAssign(adjointSweep, T.knCoef, coef, coef + (size_t)nBlk * nPrev);
}

// the corrector's function evaluations of the step being tried (a new corrector, m = 0, drops the last one's)
extern "C" void lsAdjIter(struct lsoda_context_t *ctx, const double *y, int m) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active || !T.passes) return;   // only a seeded solve (or the debugging switch) reverses the executed passes
  if (m == 0) { T.curN = 0; T.curMiter = _rxC(miter); }
  const size_t nb = (size_t)T.nbase;
  if (T.curIt.size() < (size_t)(T.curN + 1) * nb) rxMemResize(adjointSweep, T.curIt, (size_t)(T.curN + 1) * nb);
  for (size_t i = 0; i < nb; ++i) T.curIt[(size_t)T.curN * nb + i] = y[i + 1];
  ++T.curN;
}
extern "C" void lsAdjPrja(struct lsoda_context_t *ctx, const double *y) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active || !T.passes) return;
  lsAdjP P; P.t = _rxC(tn); P.hl0 = _rxC(h) * _rxC(el)[1];
  rxMemAssign(adjointSweep, P.y, y + 1, y + 1 + T.nbase);
  T.ps.push_back(std::move(P));
}

extern "C" int lsAdjIsActive(void) { return lsAdjTls.active ? 1 : 0; }
// the state the solve reached at a record, before the record's events are applied
extern "C" void lsAdjPreEvent(double t, const double *y, int n) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active || !T.keepPre) return;
  T.preT.push_back(t); T.preY.emplace_back(y, y + n);
}

// Called at every state==1 init (yh[1]=y0, yh[2]=h0*f(y0)) -- once at t0 and once
// after each interior event that reset the integrator -- opening a new segment.
extern "C" void lsAdjSetActive(int a) {
  lsAdjTlsT &T = lsAdjTls; T.active = (a != 0); }

extern "C" void lsAdjInitStep(struct lsoda_context_t *ctx) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active) return;   // paused (e.g. during a steady-state pre-solve)
  if (!T.segs.empty()) T.segs.back().stepEnd = T.steps.size();  // close prev
  lsAdjSeg s;
  s.t0 = _rxC(tn);
  s.h0 = _rxC(h);
  rxMemResize(adjointSweep, s.y0, T.nbase);
  for (int i = 1; i <= T.nbase; ++i) s.y0[i - 1] = _rxC(yh)[1][i];
  s.stepBegin = T.steps.size();
  s.stepEnd = T.steps.size();
  if (T.ind != NULL) rxAdjAssign(s.infRate, T.ind->InfusionRate, T.ind->InfusionRate + T.nbase);
  if (T.ind != NULL && T.ind->on != NULL) {
    rxAdjAssign(s.onS, (size_t)T.nbase, 1.0);
    for (int i = 0; i < T.nbase; ++i) if (!T.ind->on[i]) { T.anyOff = true; s.onS[i] = 0.0; }
  }
  if (T.ind != NULL && T.ind->tlastS != NULL) {
    const rx_solving_options *o = T.ind->op != NULL ? T.ind->op : &op_global;
    const int nc = o->neq + o->extraCmt;
    rxAdjAssign(s.doseS, (size_t)(3 + 3 * nc), 0.0);
    lsAdjDoseGet(T.ind, nc, s.doseS.data());
    s.dosenumS = T.ind->dosenum;
  }
  T.segs.push_back(std::move(s));
}

// Called after every accepted step.  At this point stoda has already run UPDATE +
// the post-step transition (methodswitch / orderswitch / scaleh), so _rxC(nq) /
// _rxC(h) / _rxC(el) describe the NEXT step -- we recover the USED order/step from
// _rxC(nqu) / _rxC(hu) and the USED el from the elco table (indexed by used order,
// which survives resetcoeff), and read the transition off (nqu,hu) -> (nq,h).
extern "C" void lsAdjPushStep(struct lsoda_context_t *ctx) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active) return;   // paused (e.g. during a steady-state pre-solve)
  lsAdjStep s;
  s.tn = _rxC(tn);
  s.h  = _rxC(hu);
  s.nq = _rxC(nqu);
  // el for the USED order from the fixed elco table (el[i] = elco[nq][i]); _rxC(el)
  // has already been reset to the next step's order by resetcoeff.
  for (int j = 1; j <= s.nq + 1 && j < 14; ++j) s.el[j] = _rxC(elco)[s.nq][j];
  rxMemResize(adjointSweep, s.y, T.nbase);
  for (int i = 1; i <= T.nbase; ++i) s.y[i - 1] = _rxC(yh)[1][i];
  s.nqNext = _rxC(nq);
  s.hNext  = _rxC(h);
  s.dOrder = s.nqNext - s.nq;
  s.rh     = s.hNext / s.h;
  s.rInc   = (s.dOrder == 1) ? s.el[s.nq + 1] / (double)(s.nq + 1) : 0.0;
  s.meth   = _rxC(mused);     // method used in this (just-accepted) step
  s.seg    = T.segs.empty() ? 0 : (int)(T.segs.size() - 1);
  s.nIt = T.curN; s.chord = T.curMiter != 0; s.pIdx = (int)T.ps.size() - 1;
  rxMemAssign(adjointSweep, s.it, T.curIt.begin(), T.curIt.begin() + (size_t)T.curN * T.nbase);
  T.steps.push_back(std::move(s));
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

// ---- small blocks ---------------------------------------------------------------
// With a Jacobian companion registered (rxode2AdjJacSet) a step's linearization is one companion call (every
// nonzero dF/dy, dF/dp entry) and the transposed solve (I - h el1 J)^T w = a runs over the diagonal blocks of
// J's pattern (its strongly connected components, sources first: for z = (x, dx/deta) every block is the x
// Jacobian's), equal blocks sharing one inverse; the products h J^T w and h F_p^T w go over the entries of the
// rows where w is nonzero.  Same arithmetic as the dense transpose up to the order of the sums.
#include <functional>
extern "C" int rxAdjJacGet(t_dydt *fn, int *nComp, const int **row, const int **col);
struct lsAdjSp {
  struct Ent { int k, a, b; };            // diagonal: (col local a, row local b); coupling: (col local a, row node b); by row: (target a: state, or nB + parameter)
  struct Blk { int off, m, d0, d1, o0, o1, ref, fO; };
  bool on = false;
  int nB = 0, np = 0, nz = 0, nComp = 0, cSub = 0, mMax = 0, nJ = 0;   // nB: the companion's base states (the leading states of the solve); nJ: its Jacobian states
  // rows of the second block at RXADJ_DROW + b (b: dF, dlag, drate, dx0): entry (state, parameter) of that dose /
  // initial-condition block, scattered into the lhs-style dense blocks (fill); gate: the buffer slot that
  // switches the rows no step reads (outputs, initial values) on, -1: the companion has none
  struct Ds { int k, b, i; };
  std::vector<Ds> ds;
  int gate = -1;
  double hl = 0.0;
  t_dydt fn = NULL;
  rx_solving_options_ind *ind = NULL;
  std::vector<int> node, onv, rowPtr, diagK;   // diagK: the entry dF_c/dy_c (-1: zero)
  std::vector<Blk> blk;
  std::vector<Ent> dg, of, rw;
  std::vector<double> buf, out, ir, Fm, M0, x;
  std::vector<double *> fac;
  // a dosing modifier's row (lsAdjPr reads them) out of range
  bool badModRow(const rk4sAdjSt &As, const int *q) const {
    const int j = q[0] - RXADJ_MROW;
    return j / RXADJ_MSTEP > 3 || j % RXADJ_MSTEP >= nB * (As.h2Nh + 3) || q[1] < nB || q[2] < q[1] || q[2] >= nB + As.h2Nh || q[3] < 0;
  }
  // a dose / initial-condition row out of range
  bool badDoseRow(const int *q) const {
    return q[0] > RXADJ_DROW + 3 || q[1] < 0 || q[1] >= nB || q[2] < nB || q[2] >= nB + np || q[3] < 0;
  }
  // the dose / initial-condition rows into ds; the number of states every call evaluates (-1: a row out of range)
  int jacDoseRows(const rk4sAdjSt &As) {
    int nUng = 0;   // the states every call evaluates come first
    for (size_t e = 0; e < As.h2.size() / 4; ++e) {
      const int *q = &As.h2[4 * e];
      if (q[0] >= RXADJ_MROW) {   // the dosing modifiers' rows, on request
        if (badModRow(As, q)) return -1;
        continue;
      }
      if (q[0] >= RXADJ_DROW) {
        if (badDoseRow(q)) return -1;
        ds.push_back({q[3], q[0] - RXADJ_DROW, q[1] * np + q[2] - nB});
      }
      if (q[0] < As.h2Nb || (q[0] >= RXADJ_DROW && q[0] < RXADJ_MROW)) nUng = std::max(nUng, q[3] + 1);
    }
    return nUng;
  }
  // every Jacobian entry is a base-state row and a state or parameter column with a value slot
  bool jacEntriesOk(const int *row, const int *col, const std::vector<int> &val) const {
    for (int k = 0; k < nz; ++k) if (row[k] < 0 || row[k] >= nB || col[k] < 0 || col[k] >= nB + np || val[k] < 0) return false;
    return true;
  }
  // the Jacobian's value slots and the companion's state counts; false when the layout is not usable
  bool jacLayout(const int *row, const int *col, int nBase, std::vector<int> &val) {
    const rk4sAdjSt &As = rk4sAdj();
    rxMemResize(adjointSweep, val, nz);
    for (int k = 0; k < nz; ++k) val[k] = As.jacVal.empty() ? k : As.jacVal[k];
    nJ = 0; int nH = 0;
    for (int k = 0; k < nz; ++k) nJ = std::max(nJ, val[k] + 1);
    for (size_t e = 0; e < As.h2.size() / 4; ++e) nH = std::max(nH, As.h2[4 * e + 3] + 1);
    nB = nComp - nJ - nH;
    if (nB <= 0 || nB > nBase) return false;
    const int nUng = jacDoseRows(As);
    if (nUng < 0) return false;
    gate = nH > nUng ? nB + nJ + nUng : -1;
    return jacEntriesOk(row, col, val);
  }
  // the strongly connected components of the state coupling (Tarjan) as blocks
  void sccBlocks(const int *row, const int *col, std::vector<int> &comp, std::vector<int> &loc) {
    std::vector<std::vector<int> > adj(nB);
    for (int k = 0; k < nz; ++k) if (col[k] < nB && col[k] != row[k]) adj[col[k]].push_back(row[k]);
    std::vector<int> idx(nB, -1), low(nB, 0), st;
    std::vector<char> onSt(nB, 0);
    int cnt = 0;
    std::function<void(int)> sc = [&](int v) {
      idx[v] = low[v] = cnt++; st.push_back(v); onSt[v] = 1;
      for (int w : adj[v]) {
        if (idx[w] < 0) { sc(w); low[v] = std::min(low[v], low[w]); }
        else if (onSt[w]) low[v] = std::min(low[v], idx[w]);
      }
      if (low[v] != idx[v]) return;
      Blk B; B.off = (int)node.size(); B.m = 0;
      for (;;) {
        const int w = st.back(); st.pop_back(); onSt[w] = 0;
        comp[w] = (int)blk.size(); node.push_back(w); ++B.m;
        if (w == v) break;
      }
      std::sort(node.begin() + B.off, node.end());
      for (int a = 0; a < B.m; ++a) loc[node[B.off + a]] = a;
      blk.push_back(B);
    };
    for (int v = 0; v < nB; ++v) if (idx[v] < 0) sc(v);
  }
  // an earlier block with the same diagonal pattern (shares its factorization), else b itself
  int blkRef(size_t b) const {
    const Blk &B = blk[b];
    for (size_t r = 0; r < b; ++r) {
      const Blk &Rb = blk[r];
      if (Rb.ref != (int)r || Rb.m != B.m || Rb.d1 - Rb.d0 != B.d1 - B.d0) continue;
      bool same = true;
      for (int e = 0; same && e < B.d1 - B.d0; ++e) same = dg[Rb.d0 + e].a == dg[B.d0 + e].a && dg[Rb.d0 + e].b == dg[B.d0 + e].b;
      if (same) return (int)r;
    }
    return (int)b;
  }
  // each block's diagonal and coupling entries and factor offset; returns the factor storage size
  int blkEntries(const int *row, const int *col, const std::vector<int> &val, const std::vector<int> &comp,
                 const std::vector<int> &loc) {
    int fO = 0;
    for (size_t b = 0; b < blk.size(); ++b) {
      Blk &B = blk[b];
      B.d0 = (int)dg.size();
      for (int k = 0; k < nz; ++k) if (col[k] < nB && comp[col[k]] == (int)b && comp[row[k]] == (int)b) dg.push_back({val[k], loc[col[k]], loc[row[k]]});
      B.d1 = (int)dg.size(); B.o0 = (int)of.size();
      std::sort(dg.begin() + B.d0, dg.end(), [](const Ent &x, const Ent &y) { return x.a != y.a ? x.a < y.a : x.b < y.b; });
      for (int k = 0; k < nz; ++k) if (col[k] < nB && comp[col[k]] == (int)b && comp[row[k]] != (int)b) of.push_back({val[k], loc[col[k]], row[k]});
      B.o1 = (int)of.size();
      mMax = std::max(mMax, B.m);
      B.ref = blkRef(b);
      B.fO = fO; fO += B.m * B.m;
    }
    return fO;
  }
  // the diagonal entries and the entries by row
  void rowEntries(const int *row, const int *col, const std::vector<int> &val) {
    rxMemAssign(adjointSweep, diagK, nB, -1);
    for (int k = 0; k < nz; ++k) if (row[k] == col[k]) diagK[row[k]] = val[k];
    rxMemAssign(adjointSweep, rowPtr, nB + 1, 0);
    for (int i = 0; i < nB; ++i) {
      for (int k = 0; k < nz; ++k) if (row[k] == i) rw.push_back({val[k], col[k], 0});
      rowPtr[i + 1] = (int)rw.size();
    }
  }
  bool init(rx_solving_options_ind *ind_, int cSub_, int nBase, int np_, int mainNeq) {
    const int *row = NULL, *col = NULL;
    nz = rxAdjJacGet(&fn, &nComp, &row, &col);
    np = np_; ind = ind_; cSub = cSub_;
    if (nz <= 0 || fn == NULL) return false;
    std::vector<int> val;
    if (!jacLayout(row, col, nBase, val)) return false;
    std::vector<int> comp(nB, -1), loc(nB, 0);
    sccBlocks(row, col, comp, loc);
    const int fO = blkEntries(row, col, val, comp, loc);
    rowEntries(row, col, val);
    setOwners(rk4sAdj());
    rxMemAssign(adjointSweep, Fm, fO, 0.0); rxMemAssign(adjointSweep, M0, (size_t)mMax * mMax, 0.0); rxMemAssign(adjointSweep, x, mMax, 0.0); rxMemAssign(adjointSweep, fac, blk.size(), NULL);
    rxMemAssign(adjointSweep, buf, nComp, 0.0); rxMemAssign(adjointSweep, out, nComp, 0.0); rxMemAssign(adjointSweep, ir, nComp, 0.0); rxMemAssign(adjointSweep, onv, nComp, 1);
    for (int i = 0; i < std::min(nB, mainNeq); ++i) onv[i] = ind->on[i];
    return on = true;
  }
  // the Jacobian entries at (t, y): entry k at J()[k]; the second-derivative states follow at H2()
  const double *J() const { return out.data() + nB; }
  const double *H2() const { return out.data() + nB + nJ; }
  // a later pass over the same steps reads a step's Jacobian states and block inverses back
  std::vector<double> snJ, snF; std::vector<int> snFac; std::vector<char> snOk; int fAll = 0;
  void snapInit(size_t nStep) { fAll = (int)Fm.size(); rxMemResize(adjointSweep, snJ, nStep * nJ); rxMemResize(adjointSweep, snF, nStep * fAll); rxMemResize(adjointSweep, snFac, nStep * blk.size()); rxMemAssign(adjointSweep, snOk, nStep, 0); }
  void snapSave(size_t n) {
    std::copy(out.begin() + nB, out.begin() + nB + nJ, snJ.begin() + n * nJ);
    std::copy(Fm.begin(), Fm.end(), snF.begin() + n * fAll);
    for (size_t b = 0; b < blk.size(); ++b) snFac[n * blk.size() + b] = (int)(fac[b] - Fm.data());
    snOk[n] = 1;
  }
  void snapLoad(size_t n, double hl_) {
    hl = hl_;
    std::copy(snJ.begin() + n * nJ, snJ.begin() + (n + 1) * nJ, out.begin() + nB);
    std::copy(snF.begin() + n * fAll, snF.begin() + (n + 1) * fAll, Fm.begin());
    for (size_t b = 0; b < blk.size(); ++b) fac[b] = Fm.data() + snFac[n * blk.size() + b];
  }
  // the dense J (nBase x nBase) and F_p (nBase x np) of the last eval
  void dense(std::vector<double> &fx, std::vector<double> &fp, int nBase) const {
    rxMemAssign(adjointSweep, fx, (size_t)nBase * nBase, 0.0); rxMemAssign(adjointSweep, fp, (size_t)nBase * np, 0.0);
    const double *Jv = J();
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) {
      const int t = rw[e].a;
      if (t < nB) fx[(size_t)i * nBase + t] = Jv[rw[e].k]; else fp[(size_t)i * np + (t - nB)] = Jv[rw[e].k];
    }
  }
  // The compartments' on flags of the segment being reversed (the solve's leading states, NULL: all on).  The
  // forward integrated d/dt_i = on_i f_i(x on): a switched-off compartment is held at 0 and read as 0, so the rows of
  // J and F_p (and of the second derivatives) of a switched-off compartment, and of every recorded tangent of it
  // (rowBase), are zero.  The columns need no scaling: the costate of a switched-off state feeds no other state's (its
  // row is zero) and is cut at the record that switched it off.  Slots shared by several entries (the tangents'
  // copies of the states' Jacobian) are scaled once, by the row of their first entry.
  const double *onCur = NULL;
  bool offCur = false;
  std::vector<int> rowBase, ownJ, ownH;   // the state a row is the tangent of (itself); the first row of each J / H slot (-1: none)
  void setOwners(const rk4sAdjSt &As) {
    rxMemAssign(adjointSweep, rowBase, nB, 0);
    for (int i = 0; i < nB; ++i) rowBase[i] = i;
    rxMemAssign(adjointSweep, ownJ, nJ, -1);
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) if (ownJ[rw[e].k] < 0) ownJ[rw[e].k] = i;
    int nH = 0;
    for (size_t e = 0; e < As.h2.size() / 4; ++e) nH = std::max(nH, As.h2[4 * e + 3] + 1);
    rxMemAssign(adjointSweep, ownH, nH, -1);
    for (size_t e = 0; e < As.h2.size() / 4; ++e) {
      const int *q = &As.h2[4 * e];
      if (q[0] < As.h2Nb && ownH[q[3]] < 0) ownH[q[3]] = q[0];   // an equation row (outputs and dose rows are not state rows)
    }
  }
  void setOn(const double *o) {
    onCur = NULL; offCur = false;
    if (o == NULL) return;
    for (int i = 0; i < nB; ++i) { onv[i] = o[i] != 0.0 ? 1 : 0; if (o[i] == 0.0) offCur = true; }
    if (offCur) onCur = o;
  }
  void scaleOn() {
    double *Jv = out.data() + nB;
    for (size_t k = 0; k < ownJ.size(); ++k) if (ownJ[k] >= 0 && onCur[rowBase[ownJ[k]]] == 0.0) Jv[k] = 0.0;
    double *Hv = out.data() + nB + nJ;
    for (size_t k = 0; k < ownH.size(); ++k) if (ownH[k] >= 0 && ownH[k] < nB && onCur[rowBase[ownH[k]]] == 0.0) Hv[k] = 0.0;
  }
  // ev: also the rows only observations and the window start read
  void eval(double t, const double *y, bool ev = false) {
    for (int i = 0; i < nB; ++i) buf[i] = y[i];
    if (gate >= 0) buf[gate] = ev ? 1.0 : 0.0;
    int *onSave = ind->on; double *irSave = ind->InfusionRate; const int evSave = ind->_atEventTime;
    ind->on = onv.data(); ind->InfusionRate = ir.data();
    int neqC[2] = {nComp, cSub};
    fn(neqC, t, buf.data(), out.data());
    ind->on = onSave; ind->InfusionRate = irSave; ind->_atEventTime = evSave;
    if (offCur) scaleOn();
  }
  // the last eval's blocks into lhs, dense as their readers expect them: dose / initial-condition block b at
  // off[b], J at off[4] (nBase x nBase), F_p at off[5] (-1: not there)
  int off[6] = {-1, -1, -1, -1, -1, -1}, nBaseL = 0;
  void fill(double *lhs) const {
    const double *H = H2(), *Jv = J();
    for (const Ds &d : ds) if (off[d.b] >= 0) lhs[off[d.b] + d.i] = H[d.k];
    if (off[4] < 0 || off[5] < 0) return;
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) {
      const int t = rw[e].a;
      if (t < nB) lhs[off[4] + (size_t)i * nBaseL + t] = Jv[rw[e].k]; else lhs[off[5] + (size_t)i * np + (t - nB)] = Jv[rw[e].k];
    }
  }
  static void lhsFill(void *ctx, double t, const double *y, double *lhs) { lsAdjSp *s = (lsAdjSp *)ctx; s->eval(t, y); s->fill(lhs); }
  // closed-form inverse of a 1x1 or 2x2 block
  static bool invSmall(const double *M, double *Mi, int N) {
    if (N == 1) { if (M[0] == 0.0) return false; Mi[0] = 1.0 / M[0]; return true; }
    const double det = M[0] * M[3] - M[1] * M[2];
    if (det == 0.0) return false;
    const double d = 1.0 / det;
    Mi[0] = M[3] * d; Mi[1] = -M[1] * d; Mi[2] = -M[2] * d; Mi[3] = M[0] * d;
    return true;
  }
  // the row p >= k with the largest |M[p][k]|; mx its magnitude
  static int pivot(const double *M, int N, int k, double &mx) {
    int p = k; mx = fabs(M[k * N + k]);
    for (int i = k + 1; i < N; ++i) { const double v = fabs(M[i * N + k]); if (v > mx) { mx = v; p = i; } }
    return p;
  }
  static bool inv(double *M, double *Mi, int N) {
    if (N <= 2) return invSmall(M, Mi, N);
    for (int i = 0; i < N * N; ++i) Mi[i] = 0.0;
    for (int i = 0; i < N; ++i) Mi[i * N + i] = 1.0;
    for (int k = 0; k < N; ++k) {
      double mx;
      const int p = pivot(M, N, k, mx);
      if (!(mx > 0.0)) return false;
      double *Mk = M + k * N, *Ik = Mi + k * N;
      if (p != k) for (int j = 0; j < N; ++j) { std::swap(Mk[j], M[p * N + j]); std::swap(Ik[j], Mi[p * N + j]); }
      const double d = 1.0 / Mk[k];
      for (int j = 0; j < N; ++j) { Mk[j] *= d; Ik[j] *= d; }
      for (int i = 0; i < N; ++i) {
        const double f = M[i * N + k];
        if (i == k || f == 0.0) continue;
        double *Mr = M + i * N, *Ir = Mi + i * N;
        for (int j = 0; j < N; ++j) { Mr[j] -= f * Mk[j]; Ir[j] -= f * Ik[j]; }
      }
    }
    return true;
  }
  // the inverses of the diagonal blocks of (I - hl J)^T; false: singular
  bool factor(double hl_) {
    hl = hl_;
    bool ok = true;   // a singular block does not stop the rest: solve() reads every block's inverse
    const double *Jv = J();
    for (size_t bi = 0; bi < blk.size(); ++bi) {
      const Blk &B = blk[bi];
      const Blk *Rb = &B;
      if (B.ref != (int)bi) {
        Rb = &blk[B.ref];
        for (int e = 0; e < B.d1 - B.d0; ++e) {
          const double v = Jv[dg[B.d0 + e].k], y = Jv[dg[Rb->d0 + e].k];
          if (v != y && !(fabs(v - y) <= 1e-13 * fabs(v))) { Rb = &B; break; }
        }
      }
      fac[bi] = Fm.data() + Rb->fO;
      if (Rb != &B) continue;
      const int m = B.m;
      double *M = M0.data();
      for (int i = 0; i < m * m; ++i) M[i] = 0.0;
      for (int i = 0; i < m; ++i) M[i * m + i] = 1.0;
      for (int e = B.d0; e < B.d1; ++e) M[dg[e].a * m + dg[e].b] -= hl * Jv[dg[e].k];
      if (!inv(M, fac[bi], m)) ok = false;
    }
    return ok;
  }
  // w = (I - hl J)^-T a over the blocks bk (in solve order; a and w are zero elsewhere)
  void solve(const double *a, double *w, const std::vector<int> &bk) {
    const double *Jv = J();
    for (int bi : bk) {
      const Blk &B = blk[bi];
      const int m = B.m; const int *nd = &node[B.off];
      bool nzr = false;
      for (int al = 0; al < m; ++al) { x[al] = a[nd[al]]; }
      for (int e = B.o0; e < B.o1; ++e) x[of[e].a] += hl * Jv[of[e].k] * w[of[e].b];
      for (int al = 0; al < m; ++al) if (x[al] != 0.0) { nzr = true; break; }
      if (!nzr) { for (int al = 0; al < m; ++al) w[nd[al]] = 0.0; continue; }
      const double *Mi = fac[bi];
      if (m == 1) { w[nd[0]] = Mi[0] * x[0]; continue; }
      for (int al = 0; al < m; ++al) {
        double v = 0.0;
        for (int k = 0; k < m; ++k) v += Mi[al * m + k] * x[k];
        w[nd[al]] = v;
      }
    }
  }
  // p1 += h J^T w, mu += h F_p^T w over the rows ac
  void prod(double h, const double *w, double *p1, double *mu, const int *ac, int na) const {
    const double *Jv = J();
    for (int ci = 0; ci < na; ++ci) {
      const int i = ac[ci];
      const double hw = h * w[i];
      if (hw == 0.0) continue;
      for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) {
        const int t = rw[e].a;
        if (t < nB) p1[t] += Jv[rw[e].k] * hw; else mu[t - nB] += Jv[rw[e].k] * hw;
      }
    }
  }
};

// ---- pair quadratures ----------------------------------------------------------
// The second-order tangent of the solve along directions (a, b) obeys the step recursion of a parameter tangent
// with the forcing g_ab = D2F[W_a, W_b] at the step's state, W_d = (the recorded tangent states of d, e_par[d]):
// its contraction with a set's seeds is the set's quadrature of g_ab, accumulated wherever F_p is.  g_ab for all
// pairs comes from the companion's second-derivative states (one call per step, shared by the sets); the outputs'
// D2G[W_a, W_b] at the observations and the initial values' second derivatives are the same contraction.
struct lsAdjPr {
  bool on = false, gOn = false;   // gOn: the output gradients [e3, e4) form the sets' covers from output seeds (pairs or not)
  int nSeed = 0;   // outputs with seeds (the first nOut also have second derivatives)
  int eM[5] = {0, 0, 0, 0, 0};   // [eM[k], eM[k + 1]): the rows of the dosing modifiers of kind k (RXADJ_MROW: f, lag, rate, dur)
  int eF0 = 0, eF1 = 0, eL1 = 0;   // (the bioavailability rows [eF0, eF1), the lag rows [eF1, eL1))
  int nB = 0, nVar = 0, nDir = 0, npr = 0, nOut = 0, e1 = 0, e2 = 0, e3 = 0, e4 = 0;   // entries: [0, e1) equations, [e1, e2) outputs, [e2, e3) initial values, [e3, e4) the outputs' gradients (row, state)
  const int *h2 = NULL, *tan = NULL;
  std::vector<int> dOff, dList, vOff, vList, mU;   // the directions with a tangent in variable v; the variables of direction d
  std::vector<double> W, M, P;
  std::vector<char> mOn;
  // the entry ranges e1..e4 (the dose rows past e4 are lsAdjSp's)
  void ranges(const rk4sAdjSt &A) {
    e4 = (int)(A.h2.size() / 4);
    while (e4 > 0 && h2[4 * (e4 - 1)] >= RXADJ_DROW) --e4;
    eM[0] = e4;
    for (int k = 0; k < 4; ++k)
      for (eM[k + 1] = eM[k]; eM[k + 1] < (int)(A.h2.size() / 4) && h2[4 * eM[k + 1]] >= RXADJ_MROW && h2[4 * eM[k + 1]] < RXADJ_MROW + (k + 1) * RXADJ_MSTEP; ++eM[k + 1]) {}
    eF0 = eM[0]; eF1 = eM[1]; eL1 = eM[2];
    for (e1 = 0; e1 < e4 && h2[4 * e1] < A.h2Nb; ++e1) {}
    for (e2 = e1; e2 < e4 && h2[4 * e2] < A.h2Nb + nOut; ++e2) {}
    for (e3 = e2; e3 < e4 && h2[4 * e3] < 2 * A.h2Nb + nOut; ++e3) {}
  }
  // rows in order; variables in range
  bool rowsOk(const rk4sAdjSt &A, int np) const {
    for (int e = 0; e < e4; ++e) {
      const int *q = h2 + 4 * e;
      if (q[1] < 0 || q[2] < q[1] || q[0] >= 2 * A.h2Nb + nOut + A.pairNOut || (e > 0 && q[0] < q[-4])) return false;
      if (e < e3 ? q[2] >= nVar : q[1] >= nB + np) return false;
    }
    return true;
  }
  // whether direction d has a tangent in variable v
  bool hasTan(const rk4sAdjSt &A, int d, int v) const {
    return v < nB ? tan[(size_t)d * nB + v] >= 0 : A.pairPar[d] == v - nB;
  }
  // dList/dOff: the directions with a tangent in each variable; vList/vOff: the variables of each direction
  void dirLists(const rk4sAdjSt &A) {
    rxMemAssign(adjointSweep, dOff, nVar + 1, 0);
    for (int v = 0; v < nVar; ++v) {
      for (int d = 0; d < nDir; ++d) if (hasTan(A, d, v)) dList.push_back(d);
      dOff[v + 1] = (int)dList.size();
    }
    rxMemAssign(adjointSweep, vOff, nDir + 1, 0);
    for (int d = 0; d < nDir; ++d) {
      for (int v = 0; v < nVar; ++v) if (hasTan(A, d, v)) vList.push_back(v);
      vOff[d + 1] = (int)vList.size();
    }
  }
  // the pair directions apply: a supported dependence and every tangent a recorded state
  static bool pairOk(const rk4sAdjSt &A, int nRec) {
    if (A.pairNDir <= 0 || A.h2Nb <= 0 || !(A.h2Dep == 0 || A.h2Dep == 2 || A.h2Dep == 3)) return false;
    for (int t : A.pairTan) if (t >= nRec) return false;
    return true;
  }
  bool init(const lsAdjSp &sp, int nRec) {
    const rk4sAdjSt &A = rk4sAdj();
    if (!sp.on || A.pairNBase != sp.nB || A.h2Nb < 0 || A.h2Nb > sp.nB) return false;
    nB = sp.nB; nVar = nB + A.h2Nh; nOut = A.h2NOut;
    if (nOut > A.pairNOut) return false;   // (the seeds may cover further, gradient-only outputs)
    nSeed = A.pairNOut;
    h2 = A.h2.data(); tan = A.pairTan.data();
    ranges(A);
    if (!rowsOk(A, sp.np)) return false;
    bool prOk = pairOk(A, nRec);
    gOn = A.pairSeedCover && (prOk || A.pairNDir <= 0);
    if (!prOk) return false;
    nDir = A.pairNDir; npr = rk4sPairN(nDir);
    dirLists(A);
    rxMemAssign(adjointSweep, W, (size_t)nDir * nVar, 1.0); rxMemAssign(adjointSweep, M, (size_t)nVar * nVar, 0.0); rxMemAssign(adjointSweep, P, (size_t)nDir * nVar, 0.0); rxMemAssign(adjointSweep, mOn, (size_t)nVar * nVar, 0);
    return on = true;
  }
  // the tangents at the state y: W[d][v] (the parameter components stay 1 where they are set)
  void setW(const double *y) {
    for (int d = 0; d < nDir; ++d) for (int v = 0; v < nB; ++v) { const int ti = tan[(size_t)d * nB + v]; W[(size_t)d * nVar + v] = ti >= 0 ? y[ti] : 0.0; }
  }
  // Several sets on one step: the equations' g_ab = D2F[W_a, W_b] once (G[pair * nB + row]), then one dot product
  // per set and pair (fillG, addG); a single set contracts the rows with its w first (quad)
  std::vector<double> G;
  void fillG(const double *H) {
    rxMemAssign(adjointSweep, G, (size_t)npr * nB, 0.0);
    for (int e = 0; e < e1; ++e) {
      const int *q = h2 + 4 * e; const int i = q[0], u = q[1], r = q[2];
      const double T = H[q[3]];
      if (T == 0.0) continue;
      for (int xa = dOff[u]; xa < dOff[u + 1]; ++xa) {
        const int da = dList[xa]; const double ta = T * W[(size_t)da * nVar + u];
        for (int xb = (u == r ? xa : dOff[r]); xb < dOff[r + 1]; ++xb) {
          const int db = dList[xb];
          const double v = ta * W[(size_t)db * nVar + r];
          G[(size_t)(da <= db ? rk4sPairK(da, db, nDir) : rk4sPairK(db, da, nDir)) * nB + i] += (u != r && da == db) ? 2.0 * v : v;
        }
      }
    }
  }
  void addG(double *row, double sc, const double *w, const int *ac, int na) const {
    for (int k = 0; k < npr; ++k) {
      const double *g = &G[(size_t)k * nB]; double sm = 0.0;
      for (int ci = 0; ci < na; ++ci) sm += w[ac[ci]] * g[ac[ci]];
      row[k] += sc * sm;
    }
  }
  // row[pair (a, b)] += sc * W_a' M W_b, M = sum_i w[i - row0] D2(row i) over the entries [ea, eb) (H: the companion's
  // states at the point of setW): the rows are contracted with w first, then the directions
  void quad(double *row, double sc, const double *w, int ea, int eb, int row0, const double *H) {
    mU.clear();
    for (int e = ea; e < eb; ++e) {
      const int *q = h2 + 4 * e;
      const double wi = w[q[0] - row0];
      if (wi == 0.0) continue;
      const double T = H[q[3]];
      if (T == 0.0) continue;
      const size_t k = (size_t)q[1] * nVar + q[2];
      if (!mOn[k]) { mOn[k] = 1; M[k] = 0.0; mU.push_back((int)k); }
      M[k] += wi * T;
    }
    if (mU.empty()) return;
    std::fill(P.begin(), P.end(), 0.0);
    for (int k : mU) {
      const int u = k / nVar, r = k % nVar; const double m = M[k];
      mOn[k] = 0;
      for (int x = dOff[r]; x < dOff[r + 1]; ++x) { const int d = dList[x]; P[(size_t)d * nVar + u] += m * W[(size_t)d * nVar + r]; }
      if (u != r) for (int x = dOff[u]; x < dOff[u + 1]; ++x) { const int d = dList[x]; P[(size_t)d * nVar + r] += m * W[(size_t)d * nVar + u]; }
    }
    for (int a = 0, k = 0; a < nDir; ++a) {
      const double *Wa = &W[(size_t)a * nVar];
      for (int b2 = a; b2 < nDir; ++b2, ++k) {
        const double *Pb = &P[(size_t)b2 * nVar]; double sm = 0.0;
        for (int x = vOff[a]; x < vOff[a + 1]; ++x) sm += Wa[vList[x]] * Pb[vList[x]];
        row[k] += sc * sm;
      }
    }
  }
};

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

// d(F*amt)/dt at time t through the covariates f() reads (fourth order: Richardson over central differences); 0 for a
// piecewise constant covariate.  A modeled lag moves the landing time, where f() is read.
static inline double lsAdjDoseAmtFt(rx_solving_options_ind *ind, int ni, int cmt, double amt, double t, double *y) {
  const double h = 1e-3 * (1.0 + fabs(t));
  auto d = [&](double hh) { return (lsAdjDoseAmtF(ind, ni, cmt, amt, t + hh, y) - lsAdjDoseAmtF(ind, ni, cmt, amt, t - hh, y)) / (2.0 * hh); };
  return (4.0 * d(0.5 * h) - d(h)) / 3.0;
}

extern int lsAdjUnver_global;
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
  // layout adjoint = 2: every derivative block is a row set of the Jacobian companion; the offsets (past the model's
  // lhs) say where their dense readers find them in the buffer that stands in for ind->lhs during the reversal
  const bool virt = op->adjoint == 2;
  const int fxV = fxOff, fpV = fpOff;
  if (virt) fxOff = fpOff = -1;

  // ---- forward: run the ordinary liblsoda solve, with recording hooks on -------
  lsAdjTlsT &T = lsAdjTls;
  T.steps.clear();
  T.segs.clear();
  T.anyOff = false;
  T.ps.clear(); T.curN = 0;
  _lsSsKind = 0; _lsSsBolusIi = 0.0; _lsSsBolusLag = -1.0; _lsSsInfLag = -1.0; _lsSsIs2 = 0; _lsSsCmt = -1; _lsSsT = 0.0; _lsSsIdx = -1; _lsSsNi = 2;   // reset the sticky ss snapshot
  _lsSsY.clear(); _lsSsAll.clear();
  _lsSsFixed = 0; _lsSsFixW = 0.0; _lsSsFixW2 = 0.0; _lsSsMdl = 0; _lsSsMdlAmt = _lsSsMdlAmtRaw = 0.0;
  _lsSsDur = _lsSsDur2 = _lsSsRate = _lsSsRate2 = 0.0;
  const bool lsSeeded = rk4sSeedActive();
  const char *lsDbg = getenv("RX_LSADJ_SELFCHECK");   // debugging; "converged" / "executed" force one transpose form
  const bool lsForce = lsDbg != NULL && (!strcmp(lsDbg, "converged") || !strcmp(lsDbg, "executed"));
  T.passes = lsSeeded || lsForce;
  // (the state before each record: kept for a lag time that reads a direction, and for a lagged compartment-off record)
  T.keepPre = (lsSeeded && rk4sAdj().h2Dep == 3) || op->adjDlagOff >= 0; T.preT.clear(); T.preY.clear();
  T.nbase = nBase;
  T.knSet = -1; T.knBlk = 0;
  T.active = true;                 // ind_liblsoda0 installs the ctx hooks
  T.ind = ind;
  ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
  T.active = false;
  T.ind = NULL;

  // (the thread's recording through plain references: every use of a thread_local in a shared library is a call)
  std::vector<lsAdjStep> &LSs = T.steps; std::vector<lsAdjSeg> &LSg = T.segs; std::vector<lsAdjP> &LSp = T.ps;
  // this subject's failure, not op->badSolve, which any subject's sets
  if (ind->rc[0] < 0 || ind->err != 0) return;
  if (LSs.empty() || LSg.empty()) {   // no step taken: still at the initial conditions
    rk4sIniOnlyFill(op, ind, cSub, nBase, np, sensOff);
    return;
  }
  LSg.back().stepEnd = LSs.size();     // close the final segment
  size_t nStep = LSs.size();

  // The events at time t among the first `upTo` records, in the order the
  // forward solve applied them; y is the state at t, for a dose's F*amt.
  // Additive boluses (dPhi/dy=I) carry only their F/alag duals.
  // the subject's first record (newind == 1): slot 0, or 1 after the evid 9 start
  int _first = (rxNewindFirst(ind) == 2);
  // ss = 2 for pair rows (a layout without parameters): the added regimen's steady state is a term at the dose's
  // place among the events (ssPair), and the costate goes through unchanged
  const bool lsSs2Ev = lsSeeded && rk4sAdj().pairNDir > 0 && np == 0;
  auto ss2Only = [&](double t) {   // a time with an ss = 2 dose and no ss = 1 dose
    bool a2 = false, a1 = false;
    for (const lsSsSnap &S : _lsSsAll) if (fabs(S.t - t) < 1e-8) { if (S.ss2) a2 = true; else a1 = true; }
    return lsSs2Ev && a2 && !a1;
  };
  auto lsEventsAt = [&](double t, int upTo, const double *y) {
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
      // a compartment switched off: x_c := its initial value (the record's whole state map; its right-hand side is held
      // at 0 until a dose or an evid = 2 record switches it on, which changes no state: the on flags are per segment)
      if (_wh0 == EVID0_OFF) { evs.push_back({20, _cmt, 0.0, 0.0, 0.0, 2, 0.0, false, i}); continue; }
      if (_whI == 0 && _wh0 == EVID0_PHANTOM) {   // a phantom dose is not applied: no state map (its time moves with a lag time)
        if (op->adjDlagOff >= 0) evs.push_back({21, _cmt, 1.0, 0.0, 0.0, 2, 0.0, false, i});
        continue;
      }
      // an ss = 1 dose (a bolus, or an infusion's start, not its stop) replaces
      // the state with Y_ss(p)
      if ((_wh0 == EVID0_SS || _wh0 == EVID0_SSINF || _wh0 == EVID0_SS0) && (_whI == 0 || getDose(ind, ind->ix[i]) > 0)) {
        evs.push_back({8, _cmt, 1.0, 0.0, 0.0});
        continue;
      }
      // an ss = 2 dose adds the added regimen's steady state to the state (type 9)
      if (!lsSs2Ev && (_wh0 == EVID0_SS2 || _wh0 == EVID0_SS20) && (_whI == 0 || getDose(ind, ind->ix[i]) > 0)) {
        evs.push_back({9, _cmt, 1.0, 0.0, 0.0});
        continue;
      }
      if (_wh0 == EVID0_SS || _wh0 == EVID0_SSINF || _wh0 == EVID0_SS0 || (!lsSs2Ev && (_wh0 == EVID0_SS20 || _wh0 == EVID0_SS2))) continue;   // an ss record into a lagged compartment (SS0) is not itself a dose: its plain record carries the lag
      if (_whI == 0) {
        double amt = getDose(ind, ind->ix[i]);
        int ni = 2 - (i == _first);
        evs.push_back({0, _cmt, 1.0, amt, lsAdjDoseAmtF(ind, ni, _cmt, amt, t, _y.data()), ni, 0.0, false, i});
        if (op->adjDfOff >= 0 && op->adjDlagOff >= 0 && op->ncov > 0) evs.back().amtFt = lsAdjDoseAmtFt(ind, ni, _cmt, amt, t, _y.data());
        evs.back().ss2 = _wh0 == EVID0_SS2 || _wh0 == EVID0_SS20;
      } else if (lsSs2Ev && _wh0 == EVID0_SS2 && getDose(ind, ind->ix[i]) > 0) {
        evs.push_back({0, _cmt, 1.0, 0.0, 0.0});   // an ss = 2 infusion's start: its place among the events (no jump of its own here)
        evs.back().ss2 = true;
      } else if (_whI == EVIDF_REPLACE) {
        evs.push_back({5, _cmt, 0.0, getDose(ind, ind->ix[i]), 0.0});
      } else if (_whI == EVIDF_MULT) {
        double raw = getDose(ind, ind->ix[i]);
        evs.push_back({6, _cmt, getAmt(ind, ind->id, _cmt, raw, t, _y.data()), raw, 0.0});
      }
      // (modeled rate/dur infusion on/off open a segment but are not a state jump;
      //  their dR/dp dual is reconstructed as windows below, not here.)
    }
    // the doses the steady-state solve pushed itself (a lag longer than ii: the earlier intervals' boluses arriving in this one)
    for (int j = 0; j < ind->extraDoseN[0]; ++j) {
      int cur = -1 - j;
      if (isIgnoredExtraDose(ind, j)) continue;
      int ev = getEvid(ind, cur);
      if (!isDose(ev) || fabs(getAllTimes(ind, cur) - t) > 1e-8) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_cmt < 0 || _cmt >= nBase || _whI != 0 || _wh0 != EVID0_REGULAR) continue;
      double amt = getDose(ind, cur);
      evs.push_back({0, _cmt, 1.0, amt, lsAdjDoseAmtF(ind, 2, _cmt, amt, t, _y.data()), 2});
    }
    rxAdjJumpPre(evs, y, nBase);
    return evs;
  };
  // A replace (5) or multiply (6) transpose: its value v = F*amt adds
  // mu += lam[c] * dv/dp (amt*dF/dp, times the pre-event y[c] for a multiply),
  // then lam[c] := 0 or *= F*amt.  lhs holds calc_lhs at the event's time.
  std::vector<std::vector<int> > lsFam;   // lsFam[c]: the pair tangents of c among the solve's states (filled with the pair rows)
  auto lsAdjJumpDf = [&](const lsAdjEv &E, const double *lh, double *w, double *m) {
    int c = E.cmt;
    if (op->adjDfOff >= 0) {
      const double *dF = &lh[op->adjDfOff];
      double sc = (E.type == 6 ? E.pre : 1.0) * E.amt * w[c];
      for (int p = 0; p < np; ++p) m[p] += sc * dF[c * np + p];
    }
    if (E.type == 5) w[c] = 0.0;
    else w[c] *= E.factor;
    // the recorded tangents of c (pair tangents: states of the solve) jump by the same linear map
    if (!lsFam.empty()) for (int m : lsFam[c]) { if (E.type == 5) w[m] = 0.0; else w[m] *= E.factor; }
  };
  // A lagged bolus moves the jump x- -> x+ along the time axis, so d(state)/d(lag) is
  // f(x-) - f(x+) at the landing time (not J*(x- - x+), which is the same only for a
  // right-hand side linear in x): mu += w'(f(x-) - f(x+)) * dlag/dp[cmt], w the costate
  // of x+.  f is the solve's own dydt.
  auto lsAdjF = [&](double t, const double *x, double *f) {
    std::vector<double> a(eff, 0.0), r(eff, 0.0);
    for (int i = 0; i < nBase; ++i) a[i] = x[i];
    int neq[2] = {eff, cSub};
    c_dydt(neq, t, a.data(), r.data());
    for (int i = 0; i < nBase; ++i) f[i] = r[i];
  };
  // g = f(x-) - f(x+) for the bolus E at time t
  auto lsAdjLagG = [&](double t, const double *xm, const double *xp, double *g) {
    std::vector<double> fm(nBase), fp(nBase);
    lsAdjF(t, xm, fm.data()); lsAdjF(t, xp, fp.data());
    for (int i = 0; i < nBase; ++i) g[i] = fm[i] - fp[i];
  };
  // (plus the amount that changes with time, d(F amt)/dt * w[c], for the dose's own dlag)
  auto lsAdjLagMu = [&](const lsAdjEv &E, const double *dlag, double t, const double *xm, const double *xp, const double *w, double *m) {
    std::vector<double> g(nBase);
    lsAdjLagG(t, xm, xp, g.data());
    double sc = E.amtFt * w[E.cmt]; for (int i = 0; i < nBase; ++i) sc += w[i] * g[i];
    for (int p = 0; p < np; ++p) m[p] += sc * dlag[E.cmt * np + p];
  };
  // x- of the event E given x+ (in place); a reset/ss event ends the walk
  auto lsAdjUndo = [&](const lsAdjEv &E, double *x) {
    if (E.cmt < 0 || E.cmt >= nBase) return;
    if (E.type == 0) x[E.cmt] -= E.amtF;
    else if (E.type == 5) x[E.cmt] = 0.0;
    else if (E.type == 6) x[E.cmt] = E.pre;
  };
  // the events at each segment's start time (seg 0 included, for a modeled-F/lag
  // dose or a jump at t0)
  for (size_t sg = 0; sg < LSg.size(); ++sg)
    LSg[sg].ev = lsEventsAt(LSg[sg].t0, ind->n_all_times, LSg[sg].y0.data());

  // An infusion start/stop opening a segment changes the rate into its cmt by the
  // jump in InfusionRate across the segment boundary.  A modeled alag() moves that
  // time; a modeled F scales a fixed-dur rate (forcing rawRate*dF over the window) or
  // stretches a fixed-rate window (amtRaw*dF at its off boundary).
  if (op->adjDlagOff >= 0 || op->adjDfOff >= 0) {
    // open fixed windows: cmt, start key, first segment, raw rate, fixed dur or rate
    struct lsFxWin { int cmt, key; size_t seg; double raw; bool isDur; };
    std::vector<lsFxWin> fxOpen;
    std::vector<std::pair<int, int> > lagKeyRec;   // an infusion's start key and the record that starts it: a stop moves with its start's lag
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      lsAdjSeg &Sg = LSg[sg];
      if ((int)Sg.infRate.size() != nBase) continue;
      for (int i = 0; i < ind->n_all_times; ++i) {
        if (fabs(ind->timeThread[ind->ix[i]] - Sg.t0) > 1e-8) continue;
        int ev = getEvid(ind, ind->ix[i]);
        if (!isObs(ev) && isDose(ev)) {   // a compartment switched off ends its running infusions here (their stops are then ignored): a fixed-dur window has forced up to this record, a fixed-rate one has no stretched end
          int _wo, _co, _wo100, _woI, _wo0; getWh(ev, &_wo, &_co, &_wo100, &_woI, &_wo0);
          if (_wo0 == EVID0_OFF) {
            for (size_t w = fxOpen.size(); w-- > 0;) {
              if (fxOpen[w].cmt != _co) continue;
              if (fxOpen[w].isDur) for (size_t s2 = fxOpen[w].seg; s2 < sg; ++s2) lsAdjAddW(LSg[s2].infDfMult, nBase, _co, fxOpen[w].raw);
              fxOpen.erase(fxOpen.begin() + w);
            }
            continue;
          }
        }
        int c = rk4sInfusionEventCmt(ev, nBase, true);
        if (c < 0) continue;
        double prev = (sg > 0 && (int)LSg[sg - 1].infRate.size() == nBase) ? LSg[sg - 1].infRate[c] : 0.0;
        double dR = Sg.infRate[c] - prev;
        int _wh, _c, _wh100, _whI, _wh0; getWh(ev, &_wh, &_c, &_wh100, &_whI, &_wh0);
        if (op->adjDlagOff >= 0 && _wh0 == EVID0_REGULAR && dR != 0.0) {
          if (Sg.lagRate.empty()) { rxAdjAssign(Sg.lagRate, nBase, 0.0); rxAdjAssign(Sg.lagRec, nBase, -1.0); }
          Sg.lagRate[c] = dR;
          // the lag was read at the start's record for a start; a stop is the start's lagged time plus the duration, with
          // alag() read at the stop's own record (rxControl(doseAtRecord = TRUE): at the start's)
          const int lagKey = rk4sInfusionStartKey(ind, ind->ix[i]);
          int lagAt = i;
          if (!(getDose(ind, ind->ix[i]) > 0.0)) {
            if (rx->doseAtRecord) {
              lagAt = -1;
              for (size_t w = lagKeyRec.size(); w-- > 0;) if (lagKeyRec[w].first == lagKey) { lagAt = lagKeyRec[w].second; break; }
            }
          } else {
            lagKeyRec.push_back(std::make_pair(lagKey, i));
          }
          Sg.lagRec[c] = lagAt;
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
          for (size_t s2 = W.seg; s2 < sg; ++s2) lsAdjAddW(LSg[s2].infDfMult, nBase, c, W.raw);
        } else {
          lsAdjAddW(Sg.offDfFac, nBase, c, W.raw * (Sg.t0 - LSg[W.seg].t0) / f);
        }
      }
    }
    // the infusion starts / stops the steady-state solve pushed itself (a lagged ss infusion): their times move with the lag too
    if (op->adjDlagOff >= 0)
      for (size_t sg = 0; sg < LSg.size(); ++sg) {
        lsAdjSeg &Sg = LSg[sg];
        if ((int)Sg.infRate.size() != nBase) continue;
        for (int j = 0; j < ind->extraDoseN[0]; ++j) {
          int cur = -1 - j;
          if (isIgnoredExtraDose(ind, j) || fabs(getAllTimes(ind, cur) - Sg.t0) > 1e-8) continue;
          // (a stop the ss solve keeps for itself is a rate-adjust record: any infusion flag counts here)
          int _wh, c, _wh100, _whI, _wh0; getWh(getEvid(ind, cur), &_wh, &c, &_wh100, &_whI, &_wh0);
          if (c < 0 || c >= nBase || (_whI != EVIDF_INF_RATE && _whI != EVIDF_INF_DUR)) continue;
          double prev = (sg > 0 && (int)LSg[sg - 1].infRate.size() == nBase) ? LSg[sg - 1].infRate[c] : 0.0;
          double dR = Sg.infRate[c] - prev;
          if (dR != 0.0) { if (Sg.lagRate.empty()) { rxAdjAssign(Sg.lagRate, nBase, 0.0); rxAdjAssign(Sg.lagRec, nBase, -1.0); } Sg.lagRate[c] = dR; }
        }
      }
    // a fixed-dur window still open when the solve ends (its stop lies past the
    // last record solved) forces every remaining segment
    for (size_t w = 0; w < fxOpen.size(); ++w)
      if (fxOpen[w].isDur)
        for (size_t s2 = fxOpen[w].seg; s2 < LSg.size(); ++s2) lsAdjAddW(LSg[s2].infDfMult, nBase, fxOpen[w].cmt, fxOpen[w].raw);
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
      // a compartment switched off inside the window ends it there: the end does not move with the parameters
      bool cutOff = false;
      for (int j = 0; j < ind->n_all_times; ++j) {
        const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        const double te = ind->timeThread[ind->ix[j]];
        if (_wh02 == EVID0_OFF && _cmt2 == _cmt && te > tOn + 1e-9 && te < tOff - 1e-9) { tOff = te; cutOff = true; }
      }
      if (!R_FINITE(tOff) || tOff - tOn < 1e-12) continue;
      std::vector<double> _y(eff, 0.0);             // F evaluated at the window's start state
      for (size_t sg = 0; sg < LSg.size(); ++sg)
        if (fabs(LSg[sg].t0 - tOn) < 1e-8) { for (int c = 0; c < nBase; ++c) _y[c] = LSg[sg].y0[c]; break; }
      double amt = getAmt(ind, ind->id, _cmt, amtRaw, tOn, _y.data());
      double R = amt / (tOff - tOn);
      double durMult = isDur ? amt : 1.0;
      for (size_t sg = 0; sg < LSg.size(); ++sg) {
        double t0s = LSg[sg].t0;
        if (t0s >= tOn - 1e-8 && t0s < tOff - 1e-8) {
          lsAdjAddW(LSg[sg].infDurMult, nBase, _cmt, durMult);
          if (isDur) lsAdjAddW(LSg[sg].infDfMult, nBase, _cmt, amtRaw / (tOff - tOn));
        } else if (!cutOff && fabs(t0s - tOff) < 1e-8) {
          lsAdjAddW(LSg[sg].offFac, nBase, _cmt, -(amt / R) * durMult);
          if (!isDur) lsAdjAddW(LSg[sg].offDfFac, nBase, _cmt, amtRaw);
        }
      }
    }
  }

  std::vector<double> A(eff, 0.0);
  std::vector<double> lamFlat, adjPred, adjAcor, w, Pmat;
  std::vector<int> piv;
  int maxRows = 2;
  for (size_t s = 0; s < nStep; ++s) maxRows = std::max(maxRows, std::max(LSs[s].nq, LSs[s].nqNext) + 1);
  lamFlat.assign((size_t)(maxRows + 2) * nBase, 0.0); // costate rows 1..maxRows (1-based)
  adjPred.assign((size_t)(maxRows + 2) * nBase, 0.0);
  adjAcor.assign(nBase, 0.0);
  std::vector<double> acorExtra(nBase, 0.0);
  w.assign(nBase, 0.0);
  Pmat.assign((size_t)nBase * nBase, 0.0);
  piv.assign(nBase, 0);
  std::vector<double> mu(np, 0.0);
  double *lhs = ind->lhs;

  // The transpose of a recorded step.  A seeded solve: the implicit-function form (I - h el1 J(y_accepted))^-T, the
  // transpose of the step's formula at its accepted state, except for a step on which liblsoda's corrector was
  // "converged" only in a norm that ignores an unresolved fast mode: (i) the step lies past the real stability limit
  // of its formula for some state c (h J_cc < -lsAdjStabLimit), or (ii) it is Adams-labelled with h J_cc < -5 and the
  // formula's converged scalar step keeps that mode (spectral radius above 1/2; BDF damps it).  Such a step is
  // transposed as executed, corrector pass by pass.  The solver the user chose is the one reversed: no other solver
  // is substituted.  A subject whose reversal still cannot be trusted is flagged by the check (ok = 0).
  // The per-observation (not seeded) interface keeps the implicit-function form on every step and the dop853s
  // fallback of a subject whose recorded Adams steps are unstable (lsAdjStepRho).
  // RX_LSADJ_SELFCHECK (debugging): prints the replay of the transposed map against the recorded solve;
  // "converged" / "executed" also force the implicit-function form / the executed passes on every step, record the
  // passes of a per-observation solve too, and skip its dop853s fallback (so the replay is of liblsoda's own steps).
  const int lsMode = lsDbg != NULL && !strcmp(lsDbg, "executed") ? 2 : (!lsSeeded || (lsDbg != NULL && !strcmp(lsDbg, "converged")) ? 1 : 0);
  const bool lsConv = lsMode != 2;
  const double lsP0 = 5.0, lsP1 = 0.5;
  lsAdjSp sp;   // the small-block transpose when a Jacobian companion is registered, otherwise the dense one
  sp.init(ind, cSub, nBase, np, eff);
  if (fxOff < 0 && (!sp.on || (_lsSsKind != 0 && !virt && np > 0))) {   // no dense J lhs: the companion gives J; the steady-state parameter terms need the lhs
    rk4sRefuse(op, ind, nBase, np, sensOff, !sp.on ? "the expansion has no Jacobian lhs and no Jacobian companion is registered" :
               "a steady-state dose needs the expansion's Jacobian lhs (jac = TRUE)");
    return;
  }
  if (_lsSsMdl < 0 || (_lsSsKind == 2 && _lsSsMdl != 0)) {   // overlapping / full-interval / continuous modeled infusions: no term yet
    rk4sRefuse(op, ind, nBase, np, sensOff, "a modeled rate()/dur() infusion at a large-duration, full-interval or continuous steady state is not supported");
    return;
  }
  std::vector<double> lhsV;
  struct LhsBack { rx_solving_options_ind *i; double *p; ~LhsBack() { i->lhs = p; rxAdjLhsFn = NULL; rxAdjLhsCtx = NULL; } } lhsBack{ind, ind->lhs};
  if (virt && sp.on) {
    const int o6[6] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDx0Off, fxV, fpV};
    int mx = 0;
    for (int b = 0; b < 6; ++b) { sp.off[b] = o6[b]; mx = std::max(mx, o6[b]); }
    sp.nBaseL = nBase;
    rxMemAssign(adjointSweep, lhsV, (size_t)mx + (size_t)nBase * std::max(nBase, np) + 1, 0.0);
    ind->lhs = lhs = lhsV.data();
    rxAdjLhsFn = lsAdjSp::lhsFill; rxAdjLhsCtx = &sp;
  }
  // J and F_p at (t, y), dense: from the lhs, or (an expansion without them) from the companion; the other lhs
  // blocks (dose duals) are evaluated when the model has any
  std::vector<double> fxD, fpD;
  const double *lsOnV = NULL;   // the current segment's on flags when one of its compartments is off
  auto evalJ = [&](double t, const double *y, const double **fxo, const double **fpo) {
    if (fxOff >= 0) {
      lsAdjEval(cSub, t, y, nBase, eff, fxOff, fpOff, A.data(), lhs, fxo, fpo);
      if (lsOnV != NULL) {   // the dense lhs blocks are the model's own: the on flags' scaling is not in them
        rxMemAssign(adjointSweep, fxD, *fxo, *fxo + (size_t)nBase * nBase); rxMemAssign(adjointSweep, fpD, *fpo, *fpo + (size_t)nBase * np);
        for (int i = 0; i < nBase; ++i) {
          for (int j = 0; j < nBase; ++j) fxD[(size_t)i * nBase + j] *= lsOnV[i];
          for (int p = 0; p < np; ++p) fpD[(size_t)i * np + p] *= lsOnV[i];
        }
        *fxo = fxD.data(); *fpo = fpD.data();
      }
      return;
    }
    if (virt) { sp.eval(t, y); sp.fill(lhs); sp.dense(fxD, fpD, nBase); *fxo = fxD.data(); *fpo = fpD.data(); return; }   // (no calc_lhs: nothing of the model's lhs is read)
    if (op->adjDfOff >= 0 || op->adjDlagOff >= 0 || op->adjDrateOff >= 0) {
      for (int i = 0; i < eff; ++i) A[i] = 0.0;
      for (int i = 0; i < nBase; ++i) A[i] = y[i];
      calc_lhs(cSub, t, A.data(), lhs);
    }
    sp.eval(t, y); sp.dense(fxD, fpD, nBase);
    *fxo = fxD.data(); *fpo = fpD.data();
  };
  // dlag/dp (nBase*np) of a bolus as the forward solve read its alag(): at the dose's own record (ind->idx there, no
  // time: its covariates), not at the landing time the segment's lhs holds.  Evaluating it moves lhs, so the segment's blocks are
  // evaluated again after, at (tBack, yBack), the point the caller's J and dose blocks belong to.
  // a covariate interpolated in time (linear, spline): the right-hand side then depends on time at a fixed state
  bool lsCovMoves = false;
  for (int k = 0; k < op->ncov; ++k) if (op->par_cov[k]) {
    int ip = op->par_cov_interp[k]; if (ip == -1) ip = op->is_locf;
    if (ip == 0 || ip >= 4) lsCovMoves = true;
  }
  std::vector<double> lgdKeep;
  auto lsAdjLagDual = [&](const lsAdjEv &E, double tBack, const double *yBack, rxAdjVec &out, const double **fx0, const double **fp0) -> const double * {
    if (op->adjDlagOff < 0) return NULL;
    if (E.rec < 0) return &lhs[op->adjDlagOff];   // (no record of its own: the segment's)
    const double *fxT, *fpT;
    lgdKeep = sp.out;   // (the companion's last evaluation: the pair rows read it)
    const int idx0 = ind->idx;
    ind->idx = E.rec;
    evalJ(NA_REAL, yBack, &fxT, &fpT);   // (the functional read the forward's alag() does: the record's covariates)
    ind->idx = idx0;
    rxAdjAssign(out, lhs + op->adjDlagOff, lhs + op->adjDlagOff + (size_t)nBase * np);
    evalJ(tBack, yBack, fx0, fp0);
    sp.out = lgdKeep;
    return out.data();
  };
  lsAdjPr pr; pr.init(sp, nBase);
  // The record state a segment was integrated with (its compartments' on flags and its dose history) put back on
  // the subject while its steps, its start and its observations are reversed; the solve's end state is restored
  // on return.  A subject with no switched-off compartment keeps the on flags as the solve ended.
  struct LsEnv {
    rx_solving_options_ind *i; int nb, nc; std::vector<int> on0; std::vector<double> d0; int dn0; int cur = -1;
    ~LsEnv() {
      for (int c = 0; c < nb && !on0.empty(); ++c) i->on[c] = on0[c];
      if (!d0.empty()) { lsAdjDoseSet(i, nc, d0.data()); i->dosenum = dn0; }
    }
  } lsEnv;
  lsEnv.i = ind; lsEnv.nb = nBase; lsEnv.dn0 = ind->dosenum;
  {
    const rx_solving_options *o = ind->op != NULL ? ind->op : op;
    lsEnv.nc = o->neq + o->extraCmt;
    if (ind->on != NULL) for (int c = 0; c < nBase; ++c) lsEnv.on0.push_back(ind->on[c]);
    if (ind->tlastS != NULL) { rxMemAssign(adjointSweep, lsEnv.d0, (size_t)(3 + 3 * lsEnv.nc), 0.0); lsAdjDoseGet(ind, lsEnv.nc, lsEnv.d0.data()); }
  }
  auto lsEnter = [&](int seg) {
    if (seg == lsEnv.cur || seg < 0 || seg >= (int)LSg.size()) return;
    lsEnv.cur = seg;
    const lsAdjSeg &Sg = LSg[seg];
    lsOnV = NULL;
    if (T.anyOff && !Sg.onS.empty()) {
      bool z = false;
      for (int c = 0; c < nBase; ++c) { ind->on[c] = Sg.onS[c] != 0.0 ? 1 : 0; if (!ind->on[c]) z = true; }
      if (z) lsOnV = Sg.onS.data();
      if (sp.on) sp.setOn(Sg.onS.data());
    }
    if (!Sg.doseS.empty()) { lsAdjDoseSet(ind, lsEnv.nc, Sg.doseS.data()); ind->dosenum = Sg.dosenumS; }
  };
  // The model's right-hand side (the base states) at (t, y) as segment sgi was integrated: its on flags, its infusion
  // rates and its dose history.
  auto lsRhs = [&](int sgi, double t, const double *y, double *f, int cShift = -1, double dShift = 0.0, const double *hist = NULL) {
    const int cur = lsEnv.cur;
    lsEnv.cur = -1; lsEnter(sgi);
    if (cShift >= 0) {   // the dose history of a compartment's last / first dose moved by dShift (a lag time moves them)
      const double tl = ind->tlastS[cShift], tf = ind->tfirstS[cShift];
      if (ind->tlast == tl) ind->tlast += dShift;
      if (ind->tfirst == tf) ind->tfirst += dShift;
      ind->tlastS[cShift] += dShift; ind->tfirstS[cShift] += dShift;
    }
    if (hist != NULL) lsAdjDoseSet(ind, lsEnv.nc, hist);   // (another dose history than the segment's)
    std::vector<double> yA(eff, 0.0), fA(eff, 0.0), irSave(ind->InfusionRate, ind->InfusionRate + nBase);
    for (int c = 0; c < nBase; ++c) yA[c] = y[c];
    const lsAdjSeg &S = LSg[sgi];
    if ((int)S.infRate.size() == nBase) for (int c = 0; c < nBase; ++c) ind->InfusionRate[c] = S.infRate[c];
    int neqD[2] = {eff, cSub};
    c_dydt(neqD, t, yA.data(), fA.data());
    for (int c = 0; c < nBase; ++c) { ind->InfusionRate[c] = irSave[c]; f[c] = fA[c]; }
    lsEnv.cur = -1; lsEnter(cur);
  };
  // A modeled lag time moves the dose history that tad(), tlast(), tafd() and podo()'s clock read: the time of a
  // lagged dose is t_dose + lag(p).  The Jacobian companion has no column for it, so the extra column of F_p of the
  // segments after such a dose is dtlast/dp = dlag_c/dp times df/dtlast_c, df/dtlast_c a central difference of the model's
  // right-hand side in the dose history (the quadrature mu += h w^T df/dtlast dlag/dp).
  std::vector<std::vector<double> > lsSegDl; std::vector<std::vector<int> > lsSegTl;
  if (op->adjDlagOff >= 0 && ind->tlastS != NULL) {
    std::vector<int> lsRecOf(nBase, -1);   // per compartment: the record of the dose that last set its history
    rxMemAssign(adjointSweep, lsSegDl, LSg.size(), std::vector<double>()); rxMemAssign(adjointSweep, lsSegTl, LSg.size(), std::vector<int>());
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      const lsAdjSeg &S = LSg[sg];
      for (const lsAdjEv &E : S.ev) if ((E.type == 0 || E.type == 21) && E.rec >= 0 && E.cmt >= 0 && E.cmt < nBase) lsRecOf[E.cmt] = E.rec;
      if (!S.lagRate.empty() && !S.lagRec.empty()) for (int c = 0; c < nBase; ++c) if (S.lagRate[c] > 0.0 && S.lagRec[c] >= 0.0) lsRecOf[c] = (int)S.lagRec[c];   // (an infusion's start sets the history too)
      if (S.doseS.empty()) continue;
      lsEnv.cur = -1; lsEnter((int)sg);
      const double *fx0, *fp0;
      evalJ(S.t0, S.y0.data(), &fx0, &fp0);
      const double *dl = &lhs[op->adjDlagOff];
      for (int c = 0; c < nBase && c < lsEnv.nc; ++c) {
        bool nz = false;
        for (int p = 0; p < np; ++p) nz = nz || dl[(size_t)c * np + p] != 0.0;
        if (nz && !ISNA(S.doseS[3 + c]) && R_FINITE(S.doseS[3 + c])) lsSegTl[sg].push_back(c);
      }
      if (!lsSegTl[sg].empty()) {
        rxMemAssign(adjointSweep, lsSegDl[sg], dl, dl + (size_t)nBase * np);
        // the dose that set a compartment's history read alag() at its own record: that record's covariates, not the segment's
        for (int c : lsSegTl[sg]) if (lsRecOf[c] >= 0) {
          const int idx0 = ind->idx;
          ind->idx = lsRecOf[c];
          evalJ(NA_REAL, S.y0.data(), &fx0, &fp0);
          ind->idx = idx0;
          for (int p = 0; p < np; ++p) lsSegDl[sg][(size_t)c * np + p] = lhs[op->adjDlagOff + (size_t)c * np + p];
        }
      }
    }
    lsEnv.cur = -1;
  }
  auto lsTlagQ = [&](int seg, double t, const double *y, const double *wq, double h, double *m) {
    if (lsSegTl.empty() || lsSegTl[seg].empty()) return;
    std::vector<double> fPl(nBase, 0.0), fMi(nBase, 0.0);
    const double d = 1e-6 * std::max(1.0, fabs(t));
    for (int c : lsSegTl[seg]) {
      lsRhs(seg, t, y, fPl.data(), c, d); lsRhs(seg, t, y, fMi.data(), c, -d);
      double sc = 0.0;
      for (int i = 0; i < nBase; ++i) sc += wq[i] * (fPl[i] - fMi[i]);
      sc *= h / (2.0 * d);
      if (sc != 0.0) for (int p = 0; p < np; ++p) m[p] += sc * lsSegDl[seg][(size_t)c * np + p];
    }
  };
  // Pair rows and events.  An event with a state map linear in the state and no dependence on a direction
  // (a bolus, replace, multiply, a record without a jump) has no second-order term: its tangents jump by the same
  // map (the forward's event sensitivities), so the costate of every recorded tangent of the compartment is
  // transposed with it (lsFam).  A steady state has the term ssPair forms.  Records whose first-order transpose
  // this reversal does not have (ss = 2, compartment off) give NA pair rows.
  bool prEvBad = false;
  if (pr.on) {
    rxMemAssign(adjointSweep, lsFam, nBase, std::vector<int>());
    for (int c = 0; c < pr.nB; ++c) {
      std::vector<int> &fm = lsFam[c];
      for (size_t at = (size_t)-1; at == (size_t)-1 || at < fm.size(); ++at) {
        const int v = at == (size_t)-1 ? c : fm[at];
        if (v >= pr.nB) continue;
        for (int d = 0; d < pr.nDir; ++d) {
          const int t = pr.tan[(size_t)d * pr.nB + v];
          if (t >= 0 && t != c && std::find(fm.begin(), fm.end(), t) == fm.end()) fm.push_back(t);
        }
      }
    }
    // a switched-off compartment's tangents are held with it: the rows of the equations of every tangent of c
    for (int c = 0; c < pr.nB; ++c) for (int m : lsFam[c]) if (m < sp.nB) sp.rowBase[m] = c;
    // (lagPair's second time derivative of the state is J f: covariates that are not piecewise constant add f_t)
    // (an infusion's moving start / stop reads the same z'' without the covariates' time derivative: not formed)
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev) || !isDose(ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_wh0 == EVID0_ONDOSE) continue;   // (switches a compartment on: no jump)
      if (_wh0 == EVID0_SS20) prEvBad = true;
      if (rk4sAdj().h2Dep == 3 && lsCovMoves && _whI != EVIDF_NORMAL && _whI != EVIDF_REPLACE && _whI != EVIDF_MULT) prEvBad = true;
      // ss = 2 adds the regimen's own steady state Y(p) to the state: the costate's map is the identity and the row
      // gains nu' Y_ab (ss2Pair).  Its first-order parameter term is not formed by this reversal, so only for a
      // layout without parameters (np = 0), and without dosing modifiers that read a direction
      if (_wh0 == EVID0_SS2 && (np > 0 || rk4sAdj().h2Dep != 0)) prEvBad = true;
      // only bioavailabilities read a direction: only the bolus term is formed (dosePair; an ss bolus's with zeta; a
      // replace record's, whose value is F amt)
      if (rk4sAdj().h2Dep == 2 && ((_whI != EVIDF_NORMAL && _whI != EVIDF_REPLACE) || _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF)) prEvBad = true;
      // every dosing modifier may read a direction: boluses (dosePair, lagPair; at steady state only when the lag
      // time reads none, ssPairBuild), infusions (infBuild) and replace records (dosePair), no multiply
      // (a compartment-off record is a constant map and a phantom record has no state map: neither reads a direction, if
      // no lag time does: it moves the dose-history time; an on record is a zero bolus)
      const bool noMap = _wh0 == EVID0_OFF || _wh0 == EVID0_ONDOSE || (_wh0 == EVID0_PHANTOM && _whI == EVIDF_NORMAL);
      if (rk4sAdj().h2Dep == 3 && (_whI == EVIDF_MULT ||
                                   !(_wh0 == EVID0_REGULAR || (_wh0 == EVID0_SS && _whI == EVIDF_NORMAL) || (noMap && pr.eL1 == pr.eF1)))) prEvBad = true;
    }
  }
  rk4sPairCtx lsPc; lsPc.done = pr.on; lsPc.all = pr.on || pr.gOn;
  double *prCur = NULL;                // the pair row of the set being transposed
  std::vector<double *> prK;           // the sets' pair rows of the pass (empty: none)
  bool prBad = false, prShared = false;
  std::vector<int> lsUns;
  double lsXexMin = 0.0;   // the most negative h J_cc over the steps transposed as executed (the check's gate)
  if (!lsSeeded && !lsForce) {
    std::vector<double> grow(nBase, 0.0);
    bool unstable = false;
    for (size_t n = 0; n < nStep && !unstable; ++n) {
      const lsAdjStep &st = LSs[n];
      const double a = lsAdjStabLimit(st.nq, st.el);
      if (!R_FINITE(a)) continue;
      lsEnter(st.seg);
      const double *fx, *fp;
      evalJ(st.tn, st.y.data(), &fx, &fp);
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
  bool spBad = false;   // a singular block: the subject's gradients are NA
  // the rule: is the prepared step transposed as executed
  auto ruleExec = [&](long) -> bool { return lsMode == 0 && !lsUns.empty(); };
  bool snapUse = false; // K-set passes: keep each step's Jacobian states and inverses for the next pass
  // the previous pass's per-step solves (per step and set, the companion's states) and segment-head rows 1, 2;
  // knW the known rows of the set being transposed (none: NULL)
  std::vector<double> wPrev, wNow, hPrev, hNow;
  // (a step transposed as executed has no single solve: the sets' whole costates before it are kept instead)
  std::vector<std::vector<double> > ePrev, eNow; std::vector<int> ePrevAt, eNowAt;
  int kPrev = 0; long execPrev = -1;
  const std::vector<int> *knRows = NULL; const double *knWsrc = NULL; int knSetNow = -1;
  // h J_cc of the prepared step (the companion's entries, else the dense J)
  auto hJcc = [&](size_t n, int c) -> double {
    if (sp.on) return (c < sp.nB && sp.diagK[c] >= 0) ? LSs[n].h * sp.J()[sp.diagK[c]] : 0.0;
    return LSs[n].h * fx[c * nBase + c];
  };
  auto stepPrep = [&](size_t n) {
    const lsAdjStep &st = LSs[n];
    lsEnter(st.seg);
    lsUns.clear();
    if (sp.on) {   // one companion call, the block inverses; the dense lhs only for a modeled infusion's duals
      if (snapUse && sp.snOk[n] && prK.empty()) sp.snapLoad(n, st.h * st.el[1]);
      else {
        sp.eval(st.tn, st.y.data());
        if (!sp.factor(st.h * st.el[1])) spBad = true;
        else if (snapUse) sp.snapSave(n);
      }
      const lsAdjSeg &Sw = LSg[st.seg];
      if ((op->adjDrateOff >= 0 && !Sw.infDurMult.empty()) || (op->adjDfOff >= 0 && !Sw.infDfMult.empty()))
        evalJ(st.tn, st.y.data(), &fx, &fp);
    } else {
      evalJ(st.tn, st.y.data(), &fx, &fp);
      for (int a = 0; a < nBase; ++a) for (int b = 0; b < nBase; ++b) Pmat[(size_t)a * nBase + b] = (a == b ? 1.0 : 0.0) - st.h * st.el[1] * fx[a * nBase + b];
      if (nBase > 0) luFactor(Pmat.data(), nBase, piv.data());
    }
    // the same rule on both paths: past the formula's stability limit, or (an Adams step; BDF damps what it does
    // not resolve) a mode the step does not resolve (x < -P0) that the converged formula keeps (spectral radius of
    // its scalar step above P1)
    const double aLim = lsAdjStabLimit(st.nq, st.el);
    for (int c = 0; c < nBase; ++c) {
      const double x = hJcc(n, c);
      if (R_FINITE(aLim) && x < -aLim) lsUns.push_back(c);
      else if (lsMode == 0 && st.meth == 1 && x < -lsP0 && lsAdjStepRho(st.nq, st.el, x, 10) > lsP1) lsUns.push_back(c);
    }
  };
  // transpose of the prepared step n on the Nordsieck costate lamFlat, its parameter quadrature into mu
  // In place on the Nordsieck costate of the set's nonzero states: lam holds the rows 0 .. maxRows + 1 of width na,
  // column ci the state ac[ci] (rows past the order are zero); bk the blocks of those states.
  std::vector<int> actAll(sp.on ? sp.nB : nBase), blkAll;   // (the companion's states: the others have no equation in it)
  for (size_t c = 0; c < actAll.size(); ++c) actAll[c] = (int)c;
  if (sp.on) { rxMemResize(adjointSweep, blkAll, sp.blk.size()); for (size_t b = 0; b < sp.blk.size(); ++b) blkAll[b] = (int)b; }
  std::vector<double> p1F(nBase, 0.0);
  double *wStore = NULL;   // where stepApply keeps the set's solve of the step
  std::fill(adjAcor.begin(), adjAcor.end(), 0.0); std::fill(w.begin(), w.end(), 0.0);
  std::function<void(int, double *, double, const double *)> prRate = [](int, double *, double, const double *) {};   // an infusion window's pair forcing (set below)
  auto stepApply = [&](size_t n, double *lam, int na, const int *ac, const std::vector<int> &bk, std::vector<double> &mu) {
    const lsAdjStep &st = LSs[n];
    lsEnter(st.seg);
    const int nq = st.nq; const double h = st.h;
    double *aA = adjAcor.data(), *wv = w.data();
    // TRANSITION^T: scaleh^T then order^T
    if (st.rh != 1.0) { double rp = st.rh;
      for (int j = 2; j <= st.nqNext + 1; ++j) { double *lamj = lam + (size_t)j * na; for (int ci = 0; ci < na; ++ci) lamj[ci] *= rp; rp *= st.rh; } }
    if (st.dOrder == 1) { double *top = lam + (size_t)(nq + 2) * na; for (int ci = 0; ci < na; ++ci) { aA[ac[ci]] = st.rInc * top[ci]; top[ci] = 0.0; } }
    else if (st.dOrder == -1) { double *drop = lam + (size_t)(nq + 1) * na; for (int ci = 0; ci < na; ++ci) drop[ci] = 0.0; }
    // STEP^T: UPDATE^T -> CORRECT^T -> PREDICT^T
    for (int j = 1; j <= nq + 1; ++j) { const double *lamj = lam + (size_t)j * na; const double ej = st.el[j]; for (int ci = 0; ci < na; ++ci) aA[ac[ci]] += ej * lamj[ci]; }
    double *p1 = lam + (size_t)1 * na, *p2 = lam + (size_t)2 * na;
    if (sp.on) {
      if (knRows != NULL) {   // the known rows' solves first: the integrated blocks read them through their couplings
        const lsAdjTlsT &Tk = lsAdjTls;
        const double *wp = &wPrev[n * (size_t)kPrev * sp.nB];
        for (int b = 0; b < Tk.knBlk; ++b) for (int i = 0; i < Tk.knM; ++i) {
          double v = 0.0; const int sI = Tk.knSrc[(size_t)b * Tk.knM + i];
          for (int k = 0; k < kPrev; ++k) { const double cf = Tk.knCoef[(size_t)b * kPrev + k]; if (cf != 0.0) v += cf * wp[(size_t)k * sp.nB + sI]; }
          wv[Tk.knDst[(size_t)b * Tk.knM + i]] = v;
        }
      }
      sp.solve(aA, wv, bk);
      sp.prod(h, wv, p1F.data(), mu.data(), ac, na);
      lsTlagQ(st.seg, st.tn, st.y.data(), wv, h, mu.data());
      if (knRows != NULL) { sp.prod(h, wv, p1F.data(), mu.data(), knRows->data(), (int)knRows->size()); for (int c : *knRows) p1F[c] = 0.0; }
      if (prCur != NULL) { if (prShared) pr.addG(prCur, h, wv, ac, na); else pr.quad(prCur, h, wv, 0, pr.e1, 0, sp.H2()); prRate(st.seg, prCur, h, wv); }
      for (int ci = 0; ci < na; ++ci) { const int c = ac[ci]; p1[ci] += p1F[c]; p1F[c] = 0.0; }
      if (wStore != NULL) std::copy(wv, wv + sp.nB, wStore);
      if (knRows != NULL) for (int c : *knRows) wv[c] = 0.0;
    } else {
      for (int c = 0; c < nBase; ++c) wv[c] = aA[c];
      if (nBase > 0) luSolveT(Pmat.data(), nBase, piv.data(), wv);
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx[a * nBase + b] * wv[a]; p1[b] += h * s; }
      for (int p = 0; p < np; ++p) { double s = 0; for (int a = 0; a < nBase; ++a) s += fp[a * np + p] * wv[a]; mu[p] += h * s; }
      lsTlagQ(st.seg, st.tn, st.y.data(), wv, h, mu.data());
    }
    for (int ci = 0; ci < na; ++ci) { const int c = ac[ci]; p2[ci] -= wv[c]; aA[c] = 0.0; }
    // modeled rate()/dur() in-window forcing: inside the infusion the RHS gains +R, so
    // F_p[cmt] gains durMult*dR/dp -> mu += h*durMult*dR/dp[cmt]*w[cmt] (lhs holds the
    // calc_lhs at this step's y, incl. the rx__adjDrate block).
    { const lsAdjSeg &Sw = LSg[st.seg];
      if (op->adjDrateOff >= 0 && !Sw.infDurMult.empty()) { const double *dR = &lhs[op->adjDrateOff];
        for (int ic = 0; ic < nBase; ++ic) { double dm = Sw.infDurMult[ic]; if (dm == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += h * dm * dR[ic * np + p] * wv[ic]; } }
      if (op->adjDfOff >= 0 && !Sw.infDfMult.empty()) { const double *dF = &lhs[op->adjDfOff];
        for (int ic = 0; ic < nBase; ++ic) { double dfm = Sw.infDfMult[ic]; if (dfm == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += h * dfm * dF[ic * np + p] * wv[ic]; } } }
    if (sp.on) for (int ci = 0; ci < na; ++ci) wv[ac[ci]] = 0.0;   // (w stays zero outside a set's states)
    for (int j = 1; j <= nq; ++j) for (int i1 = nq; i1 >= j; --i1) {
      double *dst = lam + (size_t)(i1 + 1) * na; const double *src = lam + (size_t)i1 * na;
      #pragma omp simd
      for (int ci = 0; ci < na; ++ci) dst[ci] += src[ci];
    }
    // BRIDGE^T (segment-aware)
    const double hPrevEnd = (n == LSg[st.seg].stepBegin) ? LSg[st.seg].h0 : LSs[n - 1].hNext;
    const double rhB = h / hPrevEnd;
    if (rhB != 1.0) { double rp = rhB; for (int j = 2; j <= nq + 1; ++j) { double *lamj = lam + (size_t)j * na; for (int ci = 0; ci < na; ++ci) lamj[ci] *= rp; rp *= rhB; } }
  };
  // The step as liblsoda executed it, for nSet Nordsieck costates at once: TRANSITION^T and UPDATE^T per set, then
  // the corrector passes in reverse (one J, F_p evaluation per recorded pass, shared by the sets): functional
  // iteration acor_k = h f(y_k) - z2, y_k+1 = z1 + el1 acor_k; chord acor_k+1 = acor_k + P^-1 (h f(y_k) - z2 - acor_k)
  // with liblsoda's own (possibly stale) P; then PREDICT^T and BRIDGE^T per set.
  std::vector<std::vector<double> > exPred, exA, exW;
  std::vector<double> exG(nBase), exR(nBase);
  int curP = -1;
  auto stepExec = [&](size_t n, std::vector<double> *const *lamP, std::vector<double> *const *muP, int nSet) {
    const lsAdjStep &st = LSs[n];
    lsEnter(st.seg);
    const int nq = st.nq; const double h = st.h, el1 = st.el[1];
    if ((int)exPred.size() < nSet) { rxMemResize(adjointSweep, exPred, nSet, adjPred); rxMemResize(adjointSweep, exA, nSet, adjAcor); rxMemResize(adjointSweep, exW, nSet, adjAcor); }
    for (int ks = 0; ks < nSet; ++ks) {
      std::vector<double> &lamFlat = *lamP[ks];
      double *a = exA[ks].data(), *pred = exPred[ks].data();
      for (int c = 0; c < nBase; ++c) { a[c] = 0.0; exW[ks][c] = 0.0; }
      { int nqF = st.nqNext; double rp = 1.0;
        for (int j = 1; j <= nqF + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= st.rh; }
        if (st.dOrder == 1) { double *top = &lamFlat[(size_t)(nq + 2) * nBase]; for (int c = 0; c < nBase; ++c) { a[c] += st.rInc * top[c]; top[c] = 0.0; } }
        else if (st.dOrder == -1) { double *drop = &lamFlat[(size_t)(nq + 1) * nBase]; for (int c = 0; c < nBase; ++c) drop[c] = 0.0; }
      }
      for (int j = 1; j <= nq + 1; ++j) { const double *lamj = &lamFlat[(size_t)j * nBase]; double *pj = &pred[(size_t)j * nBase]; const double ej = st.el[j]; for (int c = 0; c < nBase; ++c) { pj[c] = lamj[c]; a[c] += ej * lamj[c]; } }
    }
    if (st.chord && st.pIdx != curP) {   // liblsoda's P of this step (the same for a run of steps)
      const lsAdjP &Ps = LSp[st.pIdx];
      evalJ(Ps.t, Ps.y.data(), &fx, &fp);
      for (int i = 0; i < nBase; ++i) for (int b = 0; b < nBase; ++b) Pmat[(size_t)i * nBase + b] = (i == b ? 1.0 : 0.0) - Ps.hl0 * fx[i * nBase + b];
      luFactor(Pmat.data(), nBase, piv.data());
      curP = st.pIdx;
    }
    for (int k = st.nIt - 1; k >= 0; --k) {
      evalJ(st.tn, &st.it[(size_t)k * nBase], &fx, &fp);
      if (!prK.empty()) {   // the pair forcing at the pass's iterate
        const double *yk = &st.it[(size_t)k * nBase];
        if (fxOff >= 0) sp.eval(st.tn, yk);
        pr.setW(yk);
      }
      for (int ks = 0; ks < nSet; ++ks) {
        double *a = exA[ks].data(), *pred = exPred[ks].data(), *m = muP[ks]->data(), *ws = exW[ks].data();
        const double *r = a;
        if (st.chord) { for (int c = 0; c < nBase; ++c) exR[c] = a[c]; luSolveT(Pmat.data(), nBase, piv.data(), exR.data()); r = exR.data(); }
        double *p1 = &pred[(size_t)1 * nBase], *p2 = &pred[(size_t)2 * nBase];
        for (int b = 0; b < nBase; ++b) { double sm = 0.0; for (int i = 0; i < nBase; ++i) sm += fx[i * nBase + b] * r[i]; exG[b] = h * sm; }
        for (int p = 0; p < np; ++p) { double sm = 0.0; for (int i = 0; i < nBase; ++i) sm += fp[i * np + p] * r[i]; m[p] += h * sm; }
        lsTlagQ(st.seg, st.tn, &st.it[(size_t)k * nBase], r, h, m);
        if (!prK.empty()) pr.quad(prK[ks], h, r, 0, pr.e1, 0, sp.H2());
        for (int c = 0; c < nBase; ++c) { p2[c] -= r[c]; ws[c] += r[c]; p1[c] += exG[c]; }
        if (st.chord) { for (int c = 0; c < nBase; ++c) a[c] += (k > 0 ? el1 * exG[c] : 0.0) - r[c]; }
        else if (k > 0) { for (int c = 0; c < nBase; ++c) a[c] = el1 * exG[c]; }
      }
    }
    for (int ks = 0; ks < nSet; ++ks) {
      std::vector<double> &lamFlat = *lamP[ks];
      double *pred = exPred[ks].data(), *m = muP[ks]->data(); const double *w = exW[ks].data();
      if (!prK.empty()) prRate(st.seg, prK[ks], h, w);
      { const lsAdjSeg &Sw = LSg[st.seg];
        if (op->adjDrateOff >= 0 && !Sw.infDurMult.empty()) { const double *dR = &lhs[op->adjDrateOff];
          for (int ic = 0; ic < nBase; ++ic) { double dm = Sw.infDurMult[ic]; if (dm == 0.0) continue;
            for (int p = 0; p < np; ++p) m[p] += h * dm * dR[ic * np + p] * w[ic]; } }
        if (op->adjDfOff >= 0 && !Sw.infDfMult.empty()) { const double *dF = &lhs[op->adjDfOff];
          for (int ic = 0; ic < nBase; ++ic) { double dfm = Sw.infDfMult[ic]; if (dfm == 0.0) continue;
            for (int p = 0; p < np; ++p) m[p] += h * dfm * dF[ic * np + p] * w[ic]; } } }
      for (int j = 1; j <= nq; ++j) for (int i1 = nq; i1 >= j; --i1) { double *dst = &pred[(size_t)(i1 + 1) * nBase]; const double *src = &pred[(size_t)i1 * nBase]; for (int c = 0; c < nBase; ++c) dst[c] += src[c]; }
      std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
      for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; const double *pj = &pred[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] = pj[c]; }
      double hPrevEnd = (n == LSg[st.seg].stepBegin) ? LSg[st.seg].h0 : LSs[n - 1].hNext;
      double rhB = h / hPrevEnd;
      if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) { double *lamj = &lamFlat[(size_t)j * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] *= rp; rp *= rhB; } }
    }
  };
  long nExec = 0;   // steps transposed as executed under the rule
  auto stepTransposeN = [&](size_t n) {
    if (lsConv) {
      stepPrep(n);
      if (!ruleExec((long)n)) { stepApply(n, lamFlat.data(), (int)actAll.size(), actAll.data(), blkAll, mu); return; }
      curP = -1; ++nExec;
    }
    std::vector<double> *lp = &lamFlat, *mp = &mu;
    stepExec(n, &lp, &mp, 1);
  };
  // bracketing step in segment seg for time t: first step with tn >= t (clamp).
  auto bracketStep = [&](int seg, double t) -> size_t {
    size_t b = LSg[seg].stepBegin, e = LSg[seg].stepEnd, S = b;
    while (S < e && LSs[S].tn < t - 1e-9) ++S;
    if (S >= e) S = e - 1;
    return S;
  };
  // seed costate at (step S, time t) by intdy^T with weight wSeed (state covector).
  auto seedCostate = [&](size_t S, double t, const std::vector<double> &wSeed, std::vector<double> &lamFlat) {   // added to lamFlat
    int nqSeed = LSs[S].nqNext;
    double sS = (t - LSs[S].tn) / LSs[S].hNext;
    double sp = 1.0;
    for (int j = 0; j <= nqSeed; ++j) { double *lamj = &lamFlat[(size_t)(j + 1) * nBase]; for (int c = 0; c < nBase; ++c) lamj[c] += sp * wSeed[c]; sp *= sS; }
  };

  // Backward sweep of one costate seed at (segIdx, time, wSeed) to t0, into mu.
  // Segments join at an event with an exact dual; the re-init yh0=[y0, h0*f(y0)]
  // couples rows 1 and 2, so the costate handed back is lam0[1] + h0*J(y0)^T*lam0[2]
  // (then the event jump's dPhi/dy^T).
  std::vector<double> wSeed(nBase);
  rxAdjVec dF1;                                     // first-record bolus dF/dp (newind = 1)
  rxAdjVec dlE;                                     // a bolus's dlag/dp at its own record
  rxAdjVec dx0V;                                   // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, LSg[0].t0, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  // ss=1 steady-state IC term (built below, before any sweep runs)
  rk4sSsIc lsIc; bool lsMono = false; rk4s_rec lsSsRec;
  // continuous-infusion steady state: dY_ss/dp = -J^{-1} df/dp at Y_ss
  bool ssCont = false; std::vector<double> ssFXc, ssFP; std::vector<int> ssPiv;
  // A bolus whose bioavailability F reads a direction: the jump of z is amt (F e_c on x_c, dF/dp_d on the tangent of
  // c along d), at a fixed time, so the row gains nu(t+)' D2K[e_a, e_b] =
  // amt [nu_c D2F[e_a, e_b] + sum_d nu_tan(d, c) D2(dF/dp_d)[e_a, e_b]]   (the companion's rows RXADJ_MROW ..)
  std::vector<double> dpW, dpKeep;
  auto dosePair = [&](const lsAdjEv &E, double t, const double *y, const double *w, double *row) {
    if (row == NULL || pr.eF1 == pr.eF0 || E.cmt < 0 || E.cmt >= pr.nB || E.amt == 0.0) return;
    const int c = E.cmt, nh1 = pr.nVar - pr.nB + 3;
    rxMemAssign(adjointSweep, dpW, (size_t)pr.nB * nh1, 0.0);
    dpW[(size_t)c * nh1] = E.amt * w[c];
    for (int d = 0; d < pr.nDir; ++d) {
      const int m = pr.tan[(size_t)d * pr.nB + c], pd = rk4sAdj().pairPar[d];
      if (m >= 0 && m < pr.nB && pd >= 0 && pd < nh1 - 3) dpW[(size_t)c * nh1 + 1 + pd] += E.amt * w[m];
    }
    dpKeep = sp.out;
    { rk4sNewindScope _ni(ind, E.ni); sp.eval(t, y, true); }
    pr.quad(row, 1.0, dpW.data(), pr.eF0, pr.eF1, RXADJ_MROW, sp.H2());
    sp.out = dpKeep;
  };
  // A bolus whose landing time tau = t + lag(p) reads a direction.  With Z+- = z(tau(p)+-; p) and Z+ = K(Z-, p):
  //   z_ab+ = K_z z_ab- + D2K[dZ-_a, dZ-_b] + K_z (z'_a- tau_b + z'_b- tau_a + z''- tau_a tau_b + F- tau_ab)
  //                                         -     (z'_a+ tau_b + z'_b+ tau_a + z''+ tau_a tau_b + F+ tau_ab)
  // (dZ_a = z_a + F tau_a the total derivative, z'_a the tangent's rate, z'' = J F), and K of z = (x, S):
  // x+ = x- + b, S_l+ = S_l- + b_l + (f(x-) - f(x+)) tau_l.  The row gains nu+' of that forcing; the costate goes back by
  // nu- = K_z' nu+ = nu+ + (f_x(x-) - f_x(x+))' omega on x, omega = sum_l tau_l nu+_{S_l}.  The S rows' second
  // derivative reads f_x, D2f on both sides: with g = f(x-) - f(x+), Dg[a] = (z'_a + z'' tau_a)- - (same)+ on x,
  //   sum_l nu_{S_l}' D2(g tau_l) = sum_l tau_lab nu_{S_l}' g + omega_a' Dg[b] + omega_b' Dg[a]
  //                                 + omega' (D2f-[dZ-_a, dZ-_b] - D2f+[dZ+_a, dZ+_b]) - (omega' f_x(x+) e_c) b_ab.
  // The bioavailability's own terms (b_ab, b_lab) are dosePair's.  yM / yP: the solve's state before / after the
  // event (every state: the tangents among them); w: nu+ in, nu- out (also without a row: the costate's map is the
  // set's first-order transpose of the event).  false: it cannot be formed.
  std::vector<double> lgRec, lgO[2], lgF[2], lgZdd[2], lgZ[2], lgZd[2], lgL1, lgL2, lgW, lgOm, lgOmA, lgDg, lgNu, lgA, lgKeep;
  auto lagPair = [&](const lsAdjEv &E, double t, const double *yP, const double *irate, int nEv, double *w, double *row) -> bool {
    if (pr.eL1 == pr.eF1 || E.cmt < 0 || E.cmt >= pr.nB) return true;
    const int c = E.cmt, nb = pr.nB, nh = pr.nVar - pr.nB, nd = pr.nDir, nrw = nh + 3;
    const std::vector<int> &par = rk4sAdj().pairPar;
    lsAdjTlsT &Tp = lsAdjTls;
    lgKeep = sp.out;
    struct Back { lsAdjSp &s; std::vector<double> &k; ~Back() { s.out = k; } } back{sp, lgKeep};
    rk4sNewindScope _ni(ind, E.ni);
    // the lag's derivatives over the parameters (rows of c): gradient, second derivatives
    sp.eval(t, yP, true); lgO[1] = sp.out;
    const double *HP = lgO[1].data() + nb + sp.nJ;   // at the landing time
    // the lag time's own derivatives were read by the forward solve at the dose's record (its data time, its covariates)
    const double *HL = HP;
    if (E.rec >= 0) {
      const int idx0 = ind->idx;
      ind->idx = E.rec;
      sp.eval(NA_REAL, yP, true); lgRec = sp.out;   // (the functional read of alag(): the record's covariates)
      ind->idx = idx0;
      HL = lgRec.data() + nb + sp.nJ;
    }
    rxMemAssign(adjointSweep, lgL1, nh, 0.0); rxMemAssign(adjointSweep, lgL2, (size_t)nh * nh, 0.0);
    bool any = false;
    for (int e = pr.eF1; e < pr.eL1; ++e) {
      const int *q = pr.h2 + 4 * e; const int j = q[0] - RXADJ_MROW - RXADJ_MSTEP;
      if (j / nrw != c) continue;
      const double v = HL[q[3]]; const int u = q[1] - nb, r = q[2] - nb;
      if (j % nrw == nh + 1) { lgL1[u] = v; any = any || v != 0.0; }
      else if (j % nrw == 0) { lgL2[(size_t)u * nh + r] = v; lgL2[(size_t)r * nh + u] = v; any = true; }
      else if (j % nrw <= nh) any = true;
    }
    if (!any) return true;   // this compartment's lag reads no direction
    // the amount that lands reads a covariate that is interpolated where it lands, which the lag moves: its composite
    // second and third derivatives need the covariate's time derivatives of the companion's bioavailability rows
    // (not formed): no rows, not wrong ones
    if (lsCovMoves && pr.eF1 > pr.eF0) {
      std::vector<double> ye(eff, 0.0);
      std::copy(yP, yP + nBase, ye.begin());
      if (lsAdjDoseAmtFt(ind, E.ni, E.cmt, E.amt, t, ye.data()) != 0.0) return false;
    }
    if (nEv <= 0) return false;   // (an event of another kind at this time: the states between the events are not recorded)
    // the state before the bundle of events at this time (nEv boluses into this compartment: they land together and
    // add up, so they move as one): the first record at this time
    const double *yM = NULL; int cnt = 0;
    for (size_t i = 0; i < Tp.preT.size(); ++i) if (fabs(Tp.preT[i] - t) < 1e-8) { if (yM == NULL) yM = Tp.preY[i].data(); ++cnt; }
    if (cnt != nEv || (int)Tp.preY[0].size() < nBase) return false;
    std::vector<double> td(nd, 0.0);
    for (int d = 0; d < nd; ++d) {
      td[d] = par[d] >= 0 && par[d] < nh ? lgL1[par[d]] : 0.0;
      if (td[d] != 0.0) for (int v = 0; v < nb; ++v) if (pr.tan[(size_t)d * nb + v] < 0) return false;   // a tangent the solve does not carry
    }
    sp.eval(t, yM, false); lgO[0] = sp.out;
    // the solve's rates on both sides, with the infusions running at the event
    std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nBase), yA(eff, 0.0), fA(eff, 0.0);
    int neqD[2] = {eff, cSub};
    for (int s = 0; s < 2; ++s) {
      const double *y = s == 0 ? yM : yP;
      std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
      if (irate != NULL) std::copy(irate, irate + nBase, ind->InfusionRate);
      c_dydt(neqD, t, yA.data(), fA.data());
      std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
      rxMemAssign(adjointSweep, lgF[s], fA.begin(), fA.begin() + nBase);
      // z'' = J F (+ F_t: a covariate interpolated in time moves the right-hand side, fourth-order central differences
      // of the right-hand side in time) on the companion's states; the total derivatives dZ_d and the tangents' rates z'_d
      const double *Jv = lgO[s].data() + nb;
      rxMemAssign(adjointSweep, lgZdd[s], nb, 0.0); rxMemAssign(adjointSweep, lgZ[s], (size_t)nd * nb, 0.0); rxMemAssign(adjointSweep, lgZd[s], (size_t)nd * nb, 0.0);
      for (int i = 0; i < nb; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
        if (sp.rw[e].a < nb) lgZdd[s][i] += Jv[sp.rw[e].k] * lgF[s][sp.rw[e].a];
      if (lsCovMoves) {
        const double h = 1e-3 * (1.0 + fabs(t));
        std::vector<double> fp(eff, 0.0), fm(eff, 0.0), dh(nBase, 0.0);
        auto dRhs = [&](double hh) {
          for (int sg = 0; sg < 2; ++sg) {
            std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
            if (irate != NULL) std::copy(irate, irate + nBase, ind->InfusionRate);
            c_dydt(neqD, t + (sg == 0 ? hh : -hh), yA.data(), sg == 0 ? fp.data() : fm.data());
            std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
          }
        };
        dRhs(0.5 * h); for (int i = 0; i < nBase; ++i) dh[i] = 4.0 * (fp[i] - fm[i]) / h;   // 4 D(h/2) = 4 (f+ - f-) / h
        dRhs(h); for (int i = 0; i < nBase; ++i) dh[i] = (dh[i] - (fp[i] - fm[i]) / (2.0 * h)) / 3.0;
        for (int i = 0; i < nb; ++i) lgZdd[s][i] += dh[i];
      }
      for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v) {
        const int ti = pr.tan[(size_t)d * nb + v];
        lgZ[s][(size_t)d * nb + v] = (ti >= 0 ? y[ti] : 0.0) + lgF[s][v] * td[d];
        lgZd[s][(size_t)d * nb + v] = ti >= 0 ? lgF[s][ti] : 0.0;
      }
    }
    // omega = sum_l tau_l nu_{S_l}, omega_a = sum_l tau_la nu_{S_l}; the weights of the lag's own rows
    rxMemAssign(adjointSweep, lgOm, nb, 0.0); rxMemAssign(adjointSweep, lgOmA, (size_t)nd * nb, 0.0); rxMemAssign(adjointSweep, lgW, (size_t)nb * nrw, 0.0);
    for (int l = 0; l < nd; ++l) {
      if (par[l] < 0 || par[l] >= nh) continue;
      double cl = 0.0;
      for (int v = 0; v < nb; ++v) {
        const int m = pr.tan[(size_t)l * nb + v];
        if (m < 0 || m >= nb || w[m] == 0.0) continue;
        lgOm[v] += td[l] * w[m];
        cl += w[m] * (lgF[0][v] - lgF[1][v]);
        for (int a = 0; a < nd; ++a) if (par[a] >= 0 && par[a] < nh) lgOmA[(size_t)a * nb + v] += lgL2[(size_t)par[l] * nh + par[a]] * w[m];
      }
      lgW[(size_t)c * nrw + 1 + par[l]] += cl;
    }
    // nu- = nu+ + (J- - J+)' omega
    rxMemAssign(adjointSweep, lgNu, w, w + nb);
    for (int s = 0; s < 2; ++s) {
      const double *Jv = lgO[s].data() + nb; const double sg = s == 0 ? 1.0 : -1.0;
      for (int i = 0; i < nb; ++i) if (lgOm[i] != 0.0) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
        if (sp.rw[e].a < nb) lgNu[sp.rw[e].a] += sg * Jv[sp.rw[e].k] * lgOm[i];
    }
    // tau_ab (nu-' F- - nu+' F+) and the third-order lag terms: one contraction of the lag rows
    double sF = 0.0;
    for (int u = 0; u < nb; ++u) sF += lgNu[u] * lgF[0][u] - w[u] * lgF[1][u];
    lgW[(size_t)c * nrw] = sF;
    if (row == NULL) { std::copy(lgNu.begin(), lgNu.end(), w); return true; }
    pr.quad(row, 1.0, lgW.data(), pr.eF1, pr.eL1, RXADJ_MROW + RXADJ_MSTEP, HL);
    // - (omega' f_x(x+) e_c) b_ab: the bioavailability's second derivatives (b = amt F e_c)
    if (pr.eF1 > pr.eF0 && E.amt != 0.0) {
      double oj = 0.0; const double *Jv = lgO[1].data() + nb;
      for (int i = 0; i < nb; ++i) if (lgOm[i] != 0.0) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
        if (sp.rw[e].a == c) oj += Jv[sp.rw[e].k] * lgOm[i];
      rxMemAssign(adjointSweep, lgA, (size_t)nb * nrw, 0.0); lgA[(size_t)c * nrw] = -oj * E.amt;
      pr.quad(row, 1.0, lgA.data(), pr.eF0, pr.eF1, RXADJ_MROW, HP);
    }
    // omega' (D2f-[dZ-_a, dZ-_b] - D2f+[dZ+_a, dZ+_b])
    for (int s = 0; s < 2; ++s) {
      for (int d = 0; d < nd; ++d) std::copy(lgZ[s].begin() + (size_t)d * nb, lgZ[s].begin() + (size_t)(d + 1) * nb, pr.W.begin() + (size_t)d * pr.nVar);
      pr.quad(row, s == 0 ? 1.0 : -1.0, lgOm.data(), 0, pr.e1, 0, lgO[s].data() + nb + sp.nJ);
    }
    // Dg[d] = (z'_d + z'' tau_d)- - (the same)+
    rxMemAssign(adjointSweep, lgDg, (size_t)nd * nb, 0.0);
    for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v)
      lgDg[(size_t)d * nb + v] = (lgZd[0][(size_t)d * nb + v] + lgZdd[0][v] * td[d]) - (lgZd[1][(size_t)d * nb + v] + lgZdd[1][v] * td[d]);
    for (int a = 0, k = 0; a < nd; ++a) for (int b2 = a; b2 < nd; ++b2, ++k) {
      double sm = 0.0;
      const double *oa = &lgOmA[(size_t)a * nb], *ob = &lgOmA[(size_t)b2 * nb], *ga = &lgDg[(size_t)a * nb], *gb = &lgDg[(size_t)b2 * nb];
      const double *zaM = &lgZd[0][(size_t)a * nb], *zbM = &lgZd[0][(size_t)b2 * nb], *zaP = &lgZd[1][(size_t)a * nb], *zbP = &lgZd[1][(size_t)b2 * nb];
      for (int v = 0; v < nb; ++v) {
        sm += oa[v] * gb[v] + ob[v] * ga[v];
        sm += lgNu[v] * (zaM[v] * td[b2] + zbM[v] * td[a] + lgZdd[0][v] * td[a] * td[b2]);
        sm -= w[v] * (zaP[v] * td[b2] + zbP[v] * td[a] + lgZdd[1][v] * td[a] * td[b2]);
      }
      row[k] += sm;
    }
    std::copy(lgNu.begin(), lgNu.end(), w);
    return true;
  };
  // The boluses into one compartment at one time move together under a lag time (the compartment's alag() is one
  // value) and add up: they are one bundle for lagPair.  n: the bundle's boluses (every event at the time, none an
  // ss = 2 dose), amt their sum, last the index of the last of them.
  struct lsBundle { int n = 0; double amt = 0.0, amtFt = 0.0; size_t last = 0; };
  // the states before (XM) and after (XP) each of the events evs, walked back from the state x after all of them
  auto lsBundleXs = [&](const std::vector<lsAdjEv> &evs, const double *x, std::vector<double> &XM, std::vector<double> &XP) {
    XM = std::vector<double>(evs.size() * nBase, 0.0); XP = XM;
    std::vector<double> xw(x, x + nBase);
    for (size_t k = evs.size(); k-- > 0;) {
      std::copy(xw.begin(), xw.end(), XP.begin() + k * nBase);
      lsAdjUndo(evs[k], xw.data());
      std::copy(xw.begin(), xw.end(), XM.begin() + k * nBase);
    }
  };
  auto bundleOf = [&](const std::vector<lsAdjEv> &evs, size_t k) -> lsBundle {
    lsBundle b;
    for (size_t m = 0; m < evs.size(); ++m) {
      if (evs[m].type != 0 || evs[m].ss2 || evs[m].cmt != evs[k].cmt) return lsBundle();
      ++b.n; b.amt += evs[m].amt; b.amtFt += evs[m].amtFt; b.last = m;
    }
    return b;
  };
  // ---- infusions whose rate or times read a direction (h2Dep = 3) ----
  // In its window an infusion adds R(p) e_c to the right-hand side of x and dR/dp_l e_c to that of S_l: the pair
  // forcing gains R_ab on x_c and R_lab on the tangent of c along l, a plain sum over the window's steps (rateAdd).
  // At its start and stop the state is continuous (K = identity) and the right-hand side jumps; when that time
  // tau(p) moves (a lag, a modeled duration, a rate or bioavailability that sets the duration) the S rows of K are
  // S_l+ = S_l- - dR tau_l e_c (dR the rate change), and the row gains (the moving-time formula of lagPair)
  //   nu' { -(dR tau_l)_ab on the tangents of c  +  (z'_a- - z'_a+) tau_b + (z'_b- - z'_b+) tau_a
  //         + (z''- - z''+) tau_a tau_b + (F- - F+) tau_ab }.
  // Rates and times are composed from the modifiers' derivatives (the companion's rows) by the product / quotient
  // rules up to third order: fixed rate: R = rate, duration F amt / rate; fixed duration: R = F amt / dur; modeled
  // rate: R = rate(p), duration F amt / R; modeled duration: dur(p), R = F amt / dur; start t + lag, stop + duration.
  struct lsJet { double v = 0.0; std::vector<double> g, H, T; };
  const int jN = pr.on ? pr.nVar - pr.nB : 0;
  auto jetC = [&](lsJet &J, double v) { J.v = v; rxMemAssign(adjointSweep, J.g, jN, 0.0); rxMemAssign(adjointSweep, J.H, (size_t)jN * jN, 0.0); rxMemAssign(adjointSweep, J.T, (size_t)jN * jN * jN, 0.0); };
  auto jetRead = [&](int kind, int c, const double *H, lsJet &J) -> bool {
    const int nb = pr.nB, n = jN, st = n + 3; bool have = false;
    jetC(J, 0.0);
    for (int e = pr.eM[kind]; e < pr.eM[kind + 1]; ++e) {
      const int *q = pr.h2 + 4 * e; const int j = q[0] - RXADJ_MROW - kind * RXADJ_MSTEP;
      if (j / st != c) continue;
      const int m = j % st, u = q[1] - nb, r = q[2] - nb; const double v = H[q[3]];
      if (m == n + 2) { J.v = v; have = true; }
      else if (m == n + 1) J.g[u] = v;
      else if (m == 0) { J.H[(size_t)u * n + r] = v; J.H[(size_t)r * n + u] = v; }
      else { J.T[((size_t)(m - 1) * n + u) * n + r] = v; J.T[((size_t)(m - 1) * n + r) * n + u] = v; }
    }
    return have;
  };
  auto jetMul = [&](const lsJet &A, const lsJet &B, lsJet &C) {
    const int n = jN; jetC(C, A.v * B.v);
    for (int a = 0; a < n; ++a) {
      C.g[a] = A.g[a] * B.v + A.v * B.g[a];
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = A.H[(size_t)a * n + b] * B.v + A.g[a] * B.g[b] + A.g[b] * B.g[a] + A.v * B.H[(size_t)a * n + b];
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = A.T[((size_t)a * n + b) * n + c] * B.v + A.v * B.T[((size_t)a * n + b) * n + c] +
            A.H[(size_t)a * n + b] * B.g[c] + A.H[(size_t)a * n + c] * B.g[b] + A.H[(size_t)b * n + c] * B.g[a] +
            A.g[a] * B.H[(size_t)b * n + c] + A.g[b] * B.H[(size_t)a * n + c] + A.g[c] * B.H[(size_t)a * n + b];
      }
    }
  };
  auto jetInv = [&](const lsJet &A, lsJet &C) {
    const int n = jN; const double u = 1.0 / A.v, u2 = u * u, u3 = u2 * u, u4 = u3 * u; jetC(C, u);
    for (int a = 0; a < n; ++a) {
      C.g[a] = -A.g[a] * u2;
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = -A.H[(size_t)a * n + b] * u2 + 2.0 * A.g[a] * A.g[b] * u3;
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = -A.T[((size_t)a * n + b) * n + c] * u2 +
            2.0 * u3 * (A.H[(size_t)a * n + b] * A.g[c] + A.H[(size_t)a * n + c] * A.g[b] + A.H[(size_t)b * n + c] * A.g[a]) -
            6.0 * u4 * A.g[a] * A.g[b] * A.g[c];
      }
    }
  };
  auto jetAxpy = [&](double sc, const lsJet &A, lsJet &C) {   // C += sc A
    C.v += sc * A.v;
    for (size_t i = 0; i < A.g.size(); ++i) C.g[i] += sc * A.g[i];
    for (size_t i = 0; i < A.H.size(); ++i) C.H[i] += sc * A.H[i];
    for (size_t i = 0; i < A.T.size(); ++i) C.T[i] += sc * A.T[i];
  };
  auto jetFlat = [](const lsJet &A) { for (double x : A.g) if (x != 0.0) return false; for (double x : A.H) if (x != 0.0) return false; for (double x : A.T) if (x != 0.0) return false; return true; };
  struct lsInfEv { int seg, cmt; double sgn; lsJet R, tau; };   // a start (sgn 1) or stop (-1) at a segment's start
  struct lsRateF { int m; std::vector<double> v; };              // the window's forcing of state m, per pair
  std::vector<lsInfEv> infEv;
  std::vector<std::vector<lsRateF> > rateF;
  bool infBuilt = false;
  auto segAt = [&](double t) -> int { for (size_t sg = 0; sg < LSg.size(); ++sg) if (fabs(LSg[sg].t0 - t) < 1e-8) return (int)sg; return -1; };
  auto infBuild = [&]() {
    infBuilt = true;
    rxMemAssign(adjointSweep, rateF, LSg.size(), std::vector<lsRateF>());
    if (!pr.on || rk4sAdj().h2Dep != 3 || pr.eM[4] == pr.eM[0] || prEvBad) return;
    const int nb = pr.nB, n = jN, nd = pr.nDir;
    const std::vector<int> &par = rk4sAdj().pairPar;
    struct Win { int cmt, kind, key, ni; double tOn, tOff, raw; int rec; int recOff = -1; bool cut = false; };   // rec: the start's record (its alag() is read there); recOff: the stop's
    std::vector<Win> wins, open;
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ix = ind->ix[i], ev = getEvid(ind, ix);
      if (isObs(ev) || !isDose(ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_whI == EVIDF_NORMAL || _whI == EVIDF_REPLACE || _whI == EVIDF_MULT) continue;
      if (_wh0 != EVID0_REGULAR || _cmt < 0 || _cmt >= nb) { prEvBad = true; return; }   // an infusion record of a kind not reconstructed here
      const double t = ind->timeThread[ix], raw = getDose(ind, ix);
      const int ni = 2 - (i == _first);
      if (_whI == EVIDF_INF_RATE || _whI == EVIDF_INF_DUR) {
        const int key = rk4sInfusionStartKey(ind, ix);
        if (raw > 0.0) { open.push_back({_cmt, _whI, key, ni, t, R_PosInf, raw, i}); continue; }
        int wi = -1;   // the window this stop closes: its own start, else the most recent one
        for (size_t w = open.size(); w-- > 0;) {
          if (open[w].cmt != _cmt) continue;
          if (key >= 0 && open[w].key == key) { wi = (int)w; break; }
          if (wi < 0) wi = (int)w;
        }
        if (wi < 0) { prEvBad = true; return; }
        Win W = open[wi]; open.erase(open.begin() + wi);
        W.tOff = t; W.recOff = rx->doseAtRecord ? W.rec : i;   // (a stop is the start's lagged time plus the duration, alag() read at the stop's own record)
        wins.push_back(W);
      } else if (_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) {
        double tOff = R_PosInf;   // its stop: the record right after the start, else the next stop into the compartment
        const int ixOff = ix + 1;
        if (ixOff < ind->n_all_times) {
          int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(getEvid(ind, ixOff), &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
          if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) tOff = ind->timeThread[ixOff];
        }
        for (int j = 0; !R_FINITE(tOff) && j < ind->n_all_times; ++j) {
          const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
          int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
          if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt && ind->timeThread[ind->ix[j]] > t + 1e-9) tOff = ind->timeThread[ind->ix[j]];
        }
        if (!R_FINITE(tOff)) { prEvBad = true; return; }
        wins.push_back({_cmt, _whI, -1, ni, t, tOff, raw, i});
      }
    }
    for (const Win &W : open) wins.push_back(W);   // (still running when the solve ends)
    for (Win &W : wins) {   // a compartment switched off ends the windows into it there
      for (int j = 0; j < ind->n_all_times; ++j) {
        const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        const double te = ind->timeThread[ind->ix[j]];
        if (_wh02 == EVID0_OFF && _cmt2 == W.cmt && te > W.tOn + 1e-9 && te < W.tOff - 1e-9) { W.tOff = te; W.cut = true; }
      }
    }
    std::vector<double> keep = sp.out;
    for (const Win &W : wins) {
      const int c = W.cmt, sOn = segAt(W.tOn), sOff = R_FINITE(W.tOff) ? segAt(W.tOff) : -1;
      if (sOn < 0) continue;   // it starts at the last record time: nothing after it
      lsJet F, L, M, Fa, Mi, R, d, tOn, tOff;
      { rk4sNewindScope _ni(ind, W.ni); sp.eval(W.tOn, LSg[sOn].y0.data(), true); }
      const double *H = sp.H2();
      if (!jetRead(0, c, H, F)) jetC(F, 1.0);
      if (!jetRead(1, c, H, L)) jetC(L, 0.0);
      jetC(R, 0.0); jetC(d, 0.0);
      const bool mdl = W.kind == EVIDF_MODEL_RATE_ON || W.kind == EVIDF_MODEL_DUR_ON;
      if (mdl && !jetRead(W.kind == EVIDF_MODEL_RATE_ON ? 2 : 3, c, H, M)) { prEvBad = true; break; }
      // the lag time was read by the forward solve at the start's record (its covariates), the other rows at the landing
      if (W.rec >= 0) {
        const int idx0 = ind->idx;
        ind->idx = W.rec;
        { rk4sNewindScope _ni(ind, W.ni); sp.eval(NA_REAL, LSg[sOn].y0.data(), true); }
        ind->idx = idx0;
        if (!jetRead(1, c, sp.H2(), L)) jetC(L, 0.0);
      }
      lsJet Ls = L;   // the lag the stop moves with
      if (W.recOff >= 0 && W.recOff != W.rec) {
        const int idx0 = ind->idx;
        ind->idx = W.recOff;
        { rk4sNewindScope _ni(ind, W.ni); sp.eval(NA_REAL, LSg[sOn].y0.data(), true); }
        ind->idx = idx0;
        if (!jetRead(1, c, sp.H2(), Ls)) jetC(Ls, 0.0);
      }
      // the duration: the landing times' difference less the two lags' (they differ when a covariate changed between the records)
      const double durT = (W.tOff - W.tOn) - (Ls.v - L.v);
      if (W.kind == EVIDF_INF_RATE) {            // R = rate; duration F amt / rate
        R.v = W.raw;
        if (R_FINITE(W.tOff) && F.v != 0.0 && !W.cut) jetAxpy(durT / F.v, F, d);
      } else if (W.kind == EVIDF_INF_DUR) {      // R = F amt / dur; fixed duration
        jetAxpy(W.raw, F, R); d.v = durT;
      } else {                                   // modeled rate: R = rate(p), duration F amt / R; modeled duration: the converse
        jetInv(M, Mi); jetC(Fa, 0.0); jetAxpy(W.raw, F, Fa);
        if (W.kind == EVIDF_MODEL_RATE_ON) { R = M; jetMul(Fa, Mi, d); } else { d = M; jetMul(Fa, Mi, R); }
      }
      // the rate the solve used: a kind read wrongly here gives NA rows, not numbers
      { const double prev = sOn > 0 && (int)LSg[sOn - 1].infRate.size() == nBase ? LSg[sOn - 1].infRate[c] : 0.0;
        const double got = (int)LSg[sOn].infRate.size() == nBase ? LSg[sOn].infRate[c] - prev : R_NaN;
        if (LSg[sOn].ev.empty() && !(fabs(got - R.v) <= 1e-7 * std::max(1.0, fabs(R.v)))) { prEvBad = true; break; } }
      tOn = L; tOff = Ls;
      if (W.cut) jetC(tOff, W.tOff); else jetAxpy(1.0, d, tOff);   // (a cut window's end is a record's time)
      infEv.push_back({sOn, c, 1.0, R, tOn});
      if (sOff >= 0) infEv.push_back({sOff, c, -1.0, R, tOff});
      if (jetFlat(R)) continue;
      // the window's forcing: R_ab on c, R_lab on the tangent of c along l
      std::vector<lsRateF> fs;
      fs.push_back({c, std::vector<double>(pr.npr, 0.0)});
      for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k)
        if (par[a] >= 0 && par[a] < n && par[b] >= 0 && par[b] < n) fs[0].v[k] = R.H[(size_t)par[a] * n + par[b]];
      for (int l = 0; l < nd; ++l) {
        const int m = pr.tan[(size_t)l * nb + c];
        if (m < 0 || m >= nb || par[l] < 0 || par[l] >= n) continue;
        fs.push_back({m, std::vector<double>(pr.npr, 0.0)});
        for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k)
          if (par[a] >= 0 && par[a] < n && par[b] >= 0 && par[b] < n) fs.back().v[k] = R.T[((size_t)par[l] * n + par[a]) * n + par[b]];
      }
      for (size_t sg = 0; sg < LSg.size(); ++sg)
        if (LSg[sg].t0 >= W.tOn - 1e-8 && LSg[sg].t0 < W.tOff - 1e-8) rateF[sg].insert(rateF[sg].end(), fs.begin(), fs.end());
    }
    sp.out = keep;
  };
  // row += sc sum_m w[m] (the forcing of m in segment seg)
  auto rateAdd = [&](int seg, double *row, double sc, const double *w) {
    if (rateF.empty()) return;
    for (const lsRateF &f : rateF[seg]) {
      const double x = sc * w[f.m];
      if (x != 0.0) for (int k = 0; k < pr.npr; ++k) row[k] += x * f.v[k];
    }
  };
  // the start / stop terms of the infusions at segment seg's start (w: the costate there); false: cannot be formed
  auto infPair = [&](int seg, const double *w, double *row) -> bool {
    const int nb = pr.nB, n = jN, nd = pr.nDir;
    const std::vector<int> &par = rk4sAdj().pairPar;
    lsAdjTlsT &Tp = lsAdjTls;
    for (const lsInfEv &V : infEv) {
      if (V.seg != seg || jetFlat(V.tau)) continue;   // (a time that does not move: no term)
      const lsAdjSeg &Sg = LSg[seg];
      if (!Sg.ev.empty()) return false;               // (with a jump at the same time the states in between are not recorded)
      int nAt = 0;
      for (const lsInfEv &V2 : infEv) if (V2.seg == seg) ++nAt;
      const double *yM = NULL; int cnt = 0;
      for (size_t i = 0; i < Tp.preT.size(); ++i) if (fabs(Tp.preT[i] - Sg.t0) < 1e-8) { yM = Tp.preY[i].data(); ++cnt; }
      if (nAt != 1 || cnt != 1) return false;
      std::vector<double> td(nd, 0.0);
      for (int d = 0; d < nd; ++d) {
        td[d] = par[d] >= 0 && par[d] < n ? V.tau.g[par[d]] : 0.0;
        if (td[d] != 0.0) for (int v = 0; v < nb; ++v) if (pr.tan[(size_t)d * nb + v] < 0) return false;
      }
      lgKeep = sp.out;
      struct Back { lsAdjSp &s; std::vector<double> &k; ~Back() { s.out = k; } } back{sp, lgKeep};
      std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nBase), yA(eff, 0.0), fA(eff, 0.0);
      int neqD[2] = {eff, cSub};
      for (int s2 = 0; s2 < 2; ++s2) {
        const double *y = s2 == 0 ? yM : Sg.y0.data();
        const lsAdjSeg *Sr = s2 == 1 ? &Sg : (seg > 0 ? &LSg[seg - 1] : NULL);
        sp.eval(Sg.t0, y, false);
        std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
        if (Sr != NULL && (int)Sr->infRate.size() == nBase) std::copy(Sr->infRate.begin(), Sr->infRate.end(), ind->InfusionRate);
        else std::fill(ind->InfusionRate, ind->InfusionRate + nBase, 0.0);
        c_dydt(neqD, Sg.t0, yA.data(), fA.data());
        std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
        rxMemAssign(adjointSweep, lgF[s2], fA.begin(), fA.begin() + nBase);
        const double *Jv = sp.J();
        rxMemAssign(adjointSweep, lgZdd[s2], nb, 0.0); rxMemAssign(adjointSweep, lgZd[s2], (size_t)nd * nb, 0.0);
        for (int i = 0; i < nb; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
          if (sp.rw[e].a < nb) lgZdd[s2][i] += Jv[sp.rw[e].k] * lgF[s2][sp.rw[e].a];
        for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v) {
          const int ti = pr.tan[(size_t)d * nb + v];
          lgZd[s2][(size_t)d * nb + v] = ti >= 0 ? lgF[s2][ti] : 0.0;
        }
      }
      const int c = V.cmt; const double sg = V.sgn;
      for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k) {
        const int pa = par[a], pb = par[b];
        const bool ok = pa >= 0 && pa < n && pb >= 0 && pb < n;
        const double tab = ok ? V.tau.H[(size_t)pa * n + pb] : 0.0, Rab = ok ? V.R.H[(size_t)pa * n + pb] : 0.0;
        const double Ra = pa >= 0 && pa < n ? V.R.g[pa] : 0.0, Rb = pb >= 0 && pb < n ? V.R.g[pb] : 0.0;
        double sm = 0.0;
        for (int u = 0; u < nb; ++u) {
          if (w[u] == 0.0) continue;
          sm += w[u] * ((lgZd[0][(size_t)a * nb + u] - lgZd[1][(size_t)a * nb + u]) * td[b] + (lgZd[0][(size_t)b * nb + u] - lgZd[1][(size_t)b * nb + u]) * td[a] +
                        (lgZdd[0][u] - lgZdd[1][u]) * td[a] * td[b] + (lgF[0][u] - lgF[1][u]) * tab);
        }
        for (int l = 0; l < nd; ++l) {   // -(dR tau_l)_ab on the tangent of c along l
          const int m = pr.tan[(size_t)l * nb + c], pl = par[l];
          if (m < 0 || m >= nb || pl < 0 || pl >= n || w[m] == 0.0 || !ok) continue;
          sm -= w[m] * sg * (Rab * V.tau.g[pl] + Ra * V.tau.H[(size_t)pl * n + pb] + Rb * V.tau.H[(size_t)pl * n + pa] +
                             V.R.v * V.tau.T[((size_t)pl * n + pa) * n + pb]);
        }
        row[k] += sm;
      }
    }
    return true;
  };
  prRate = rateAdd;
  // ---- pair rows of a steady state: lam' d2 Y_ss / da db ----
  // Y_ss = Phi(Y_ss, p), Phi one period of the regimen, re-recorded from Y_ss with the dop853 tableau as the
  // first-order term's period is: every state of the solve, so its stage states hold the tangents along the period.
  // Then (I - M)' z = lam with M = Phi_y, and the term is z' D2Phi[W_a, W_b]: the pair quadrature of the period's
  // transposed stages started from z.  The constant state of a continuous infusion solves f(Y_ss, p) + R = 0: the
  // term is -(J^-T lam)' D2f[W_a, W_b] at Y_ss.  One per steady state of the subject (_lsSsAll), built on first
  // use: the companion's Jacobian and second-derivative states of every stage (one evaluation each), M' column by
  // column on the sparse Jacobian, the LU of I - M.
  struct lsSsP { int st = 0, bCmt = -1; double bAmt = 0.0; rk4s_rec rec; rksTableau tab; std::vector<double> pc, lu; std::vector<int> piv; };   // st: 0 not built, 1 ready, 2 cannot be formed
  std::vector<lsSsP> ssPs(_lsSsAll.size());
  std::vector<double> ssPk, ssPa, ssPmu;
  size_t ssPper = 0;
  // one transposed period on the companion's states: nu := M' nu; row (when given) += the stages' pair terms
  auto ssPeriodT = [&](const lsSsP &P, double *nu, double *row) {
    const int s = P.tab.s, nb = sp.nB; const size_t nq = (size_t)nBase;
    for (size_t nn = P.rec.nStep(); nn-- > 0;) {
      const double h = P.rec.h[nn];
      for (int i = 0; i < s; ++i) for (int j = 0; j < nb; ++j) ssPk[(size_t)i * nb + j] = h * P.tab.b[i] * nu[j];
      for (int i = s - 1; i >= 0; --i) {
        const double *kb = &ssPk[(size_t)i * nb];
        bool any = false;
        for (int j = 0; j < nb && !any; ++j) any = kb[j] != 0.0;
        if (!any) continue;
        std::copy(P.pc.begin() + (nn * s + i) * ssPper, P.pc.begin() + (nn * s + i + 1) * ssPper, sp.out.begin() + nb);
        if (row != NULL) { pr.setW(&P.rec.a[(nn * s + i) * nq]); pr.quad(row, 1.0, kb, 0, pr.e1, 0, sp.H2()); }
        std::fill(ssPa.begin(), ssPa.end(), 0.0);
        sp.prod(1.0, kb, ssPa.data(), ssPmu.data(), actAll.data(), nb);
        for (int j = 0; j < nb; ++j) nu[j] += ssPa[j];
        for (int js = 0; js < i; ++js) {
          const double aij = h * P.tab.A[i * s + js];
          if (aij != 0.0) { double *kj = &ssPk[(size_t)js * nb]; for (int j = 0; j < nb; ++j) kj[j] += aij * ssPa[j]; }
        }
      }
    }
  };
  // (addCmt, addAmt: an ss = 2 bolus's snapshot is the regimen's state before its dose, which the record then adds:
  // the period starts after it)
  auto ssPairBuild = [&](lsSsP &P, const lsSsSnap &S, int addCmt, double addAmt) {
    P.st = 2;
    if (!pr.on || (int)S.y.size() < nBase || prEvBad) return;
    const int nb = sp.nB;
    const double *y0 = S.y.data();
    ssPper = (size_t)(sp.gate >= 0 ? sp.gate : sp.nComp) - nb;   // the states every call evaluates
    rxMemAssign(adjointSweep, P.lu, (size_t)nb * nb, 0.0); rxMemAssign(adjointSweep, P.piv, nb, 0); rxMemAssign(adjointSweep, ssPa, nb, 0.0); rxMemAssign(adjointSweep, ssPmu, np + 1, 0.0);
    P.rec.ni = S.ni; P.rec.ssT = S.t; P.rec.ssIdx = S.idx;   // the ss solve's newind and clock
    if (S.kind == 2) {
      sp.eval(S.t, y0);
      const double *Jv = sp.J();
      for (int i = 0; i < nb; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
        if (sp.rw[e].a < nb) P.lu[(size_t)i * nb + sp.rw[e].a] = Jv[sp.rw[e].k];
      rxMemAssign(adjointSweep, P.pc, sp.out.begin() + nb, sp.out.begin() + nb + ssPper);
      if (luFactor(P.lu.data(), nb, P.piv.data())) P.st = 1;
      return;
    }
    // the period from Y_ss: the flow over ii from the state after an ss bolus; an ss infusion's two phases
    {
      int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
      int neq2[2]; neq2[0] = eff; neq2[1] = cSub;
      P.tab = rksGetTableau(200);            // dop853 explicit tableau
      std::vector<double> y(y0, y0 + nBase), scr, irSave(ind->InfusionRate, ind->InfusionRate + nBase);
      rxMemResize(adjointSweep, y, eff, 0.0);
      if (S.ss2 && S.bolusIi > 0.0 && addCmt >= 0 && addCmt < nBase) y[addCmt] += addAmt;
      rk4sNewindScope _ni(ind, P.rec);
      std::fill(ind->InfusionRate, ind->InfusionRate + nBase, 0.0);
      if (S.bolusIi > 0.0) rks_step_interval(ind, op, c_dydt, neq2, P.tab, neqOde, nBase, y.data(), 0.0, S.bolusIi, &P.rec, scr);
      else if (S.cmt >= 0 && S.cmt < nBase) {
        double t = 0.0;
        if (S.dur > 0.0) { ind->InfusionRate[S.cmt] = S.rate; rks_step_interval(ind, op, c_dydt, neq2, P.tab, neqOde, nBase, y.data(), t, t + S.dur, &P.rec, scr); t += S.dur; }
        if (S.dur2 > 0.0) { ind->InfusionRate[S.cmt] = S.rate2; rks_step_interval(ind, op, c_dydt, neq2, P.tab, neqOde, nBase, y.data(), t, t + S.dur2, &P.rec, scr); }
      }
      std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
    }
    const size_t N = P.rec.nStep();
    const int s = P.tab.s;
    if (N == 0 || s <= 0 || P.rec.composite || P.tab.rosenbrock || P.tab.implicitRK || P.rec.a.size() < N * s * (size_t)nBase) return;
    rxMemResize(adjointSweep, P.pc, N * s * ssPper); rxMemAssign(adjointSweep, ssPk, (size_t)s * nb, 0.0);
    {
      rk4sNewindScope _ni(ind, P.rec);
      for (size_t n = 0; n < N; ++n) for (int i = 0; i < s; ++i) {
        sp.eval(P.rec.t0[n] + P.tab.c[i] * P.rec.h[n], &P.rec.a[(n * s + i) * (size_t)nBase]);
        std::copy(sp.out.begin() + nb, sp.out.begin() + nb + ssPper, P.pc.begin() + (n * s + i) * ssPper);
      }
    }
    // the steady state's bolus (the last ss bolus at that time; an ss infusion has none)
    if (S.bolusIi > 0.0) for (int i = 0; i < ind->n_all_times; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - S.t) > 1e-8) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_wh0 != EVID0_SS && _wh0 != EVID0_SSINF) continue;
      if (_whI == 0 && _cmt >= 0 && _cmt < nBase) { P.bCmt = _cmt; P.bAmt = getDose(ind, ind->ix[i]); }
      else if (_whI != 0 && getDose(ind, ind->ix[i]) > 0) P.bCmt = -1;
    }
    if (P.bCmt >= 0 && pr.eM[2] > pr.eM[1]) {   // a lag time that reads a direction moves the period's dose: not formed
      lsJet L; std::vector<double> keep = sp.out;
      { rk4sNewindScope _ni(ind, P.rec); sp.eval(S.t, y0, true); }
      const bool mv = jetRead(1, P.bCmt, sp.H2(), L) && !jetFlat(L);
      sp.out = keep;
      if (mv) return;
    }
    // I - M, row j from M' e_j
    std::vector<double> nu(nb);
    for (int j = 0; j < nb; ++j) {
      std::fill(nu.begin(), nu.end(), 0.0); nu[j] = 1.0;
      ssPeriodT(P, nu.data(), NULL);
      for (int i = 0; i < nb; ++i) P.lu[(size_t)j * nb + i] = (i == j ? 1.0 : 0.0) - nu[i];
    }
    if (luFactor(P.lu.data(), nb, P.piv.data())) P.st = 1;
  };
  // the pair row of the steady state established at time t (ss2: of the regimen an ss = 2 dose added there)
  auto ssPair = [&](double t, const double *lam, double *row, bool ss2 = false, int addCmt = -1, double addAmt = 0.0) {
    int k = -1;
    for (size_t q = 0; q < _lsSsAll.size(); ++q) if (fabs(_lsSsAll[q].t - t) < 1e-8 && _lsSsAll[q].ss2 == ss2) k = (int)q;
    if (k < 0 || k >= (int)ssPs.size()) { prBad = true; return; }
    lsSsP &P = ssPs[k]; const lsSsSnap &S = _lsSsAll[k];
    if (P.st == 0) ssPairBuild(P, S, addCmt, addAmt);
    if (P.st != 1) { prBad = true; return; }
    const int nb = sp.nB;
    std::vector<double> z(lam, lam + nb);
    luSolveT(P.lu.data(), nb, P.piv.data(), z.data());
    if (S.kind == 2) {
      std::copy(P.pc.begin(), P.pc.end(), sp.out.begin() + nb);
      pr.setW(S.y.data()); pr.quad(row, -1.0, z.data(), 0, pr.e1, 0, sp.H2());
      return;
    }
    // the period's own dose is part of Phi: its bioavailability's term with zeta (on the ss solve's clock)
    if (P.bCmt >= 0) { rk4sNewindScope _ni(ind, P.rec); lsAdjEv E{0, P.bCmt, 1.0, P.bAmt, 0.0, S.ni}; dosePair(E, S.t, S.y.data(), z.data(), row); }
    ssPeriodT(P, z.data(), row);
  };
  // lam^T dY_ss/dp of the subject's ss=1 steady state (prow: and its pair row)
  auto applySsIc = [&](std::vector<double> &lam, std::vector<double> &muA, double *prow = NULL, double tSs = 0.0) {
    if (prow != NULL) ssPair(tSs, lam.data(), prow);
    if (ssCont) {
      std::vector<double> w(lam.begin(), lam.begin() + nBase);   // w = J^{-T} lam
      luSolveT(ssFXc.data(), nBase, ssPiv.data(), w.data());
      for (int p = 0; p < np; ++p) { double v = 0; for (int j = 0; j < nBase; ++j) v += w[j] * ssFP[j * np + p]; muA[p] -= v; }
    }
    if (lsMono) lsIc.applyWindowIC(lam, muA);   // bolus / periodic-infusion monodromy
  };
  // The segment's head, after its steps are transposed: lamFlat -> the costate wSeed of its start state
  // and the events there.
  // the initial values' second derivatives along the pairs: row += w' x0''_ab
  // (the entries read parameters only: the companion's states of any evaluation hold them)
  auto iniPair = [&](const double *w, double *row) { if (row != NULL) pr.quad(row, 1.0, w, pr.e2, pr.e3, rk4sAdj().h2Nb + pr.nOut, sp.H2()); };
  // The transpose of a compartment switched off (x_c := its initial value, a constant of the parameters unless the
  // model gives it one): the costate of c, and of the tangents recorded for c, does not pass back; a parameter-
  // dependent initial value takes the costate's term.  Its second-order term is zero (the map is constant).
  auto lsOffJump = [&](const lsAdjEv &E, double *w, double *m) {
    const int c = E.cmt;
    if (dx0P != NULL && w[c] != 0.0) for (int p = 0; p < np; ++p) m[p] += w[c] * dx0P[(size_t)c * np + p];
    w[c] = 0.0;
    if (!lsFam.empty()) for (int q : lsFam[c]) w[q] = 0.0;
  };
  // A compartment-off record is at its compartment's lagged time: a modeled alag() moves it with the parameters,
  // and the state after it moves with it by (phi_y f(y-) - f(y+)) dlag/dp, phi_y the record's map (row c of the
  // identity cut): mu += w^T (phi_y f- - f+) dlag_c/dp, the post-record costate w.
  auto lsOffLag = [&](int seg, const lsAdjEv &E, const double *w, double *m, bool full) {
    const lsAdjSeg &Sg = LSg[seg];
    const double *yM = NULL; int cnt = 0;
    for (size_t i = 0; i < T.preT.size(); ++i) if (fabs(T.preT[i] - Sg.t0) < 1e-8) { yM = T.preY[i].data(); ++cnt; }
    if (seg == 0 || cnt != 1) { spBad = true; return; }   // (several records at one time: the state between them is not recorded)
    std::vector<double> fM(nBase, 0.0), fP(nBase, 0.0);
    lsRhs(seg - 1, Sg.t0, yM, fM.data());
    lsRhs(seg, Sg.t0, Sg.y0.data(), fP.data());
    const int c = E.cmt;
    double sc = 0.0;
    for (int k = 0; k < nBase; ++k) if (full || k != c) sc += w[k] * (fM[k] - fP[k]);
    const double *fx0, *fp0;
    const double *dlag = lsAdjLagDual(E, Sg.t0, Sg.y0.data(), dlE, &fx0, &fp0);   // (at the record's own covariates)
    for (int p = 0; p < np; ++p) m[p] += sc * dlag[(size_t)c * np + p];
  };
  // The dose history (tlast, podo, ...) the right-hand side reads, before (hB) and after (hA) each record of evs, the
  // records at the start of segment seg, walked back from the segment's own history (empty: the model reads none, or
  // the history did not change).  A dose into a compartment sets that compartment's history, the first dose at the
  // time also the global entries; a later dose into a compartment that an earlier dose of the same time set changes
  // nothing the segment's history holds apart from it.
  auto lsHistWalk = [&](int seg, const std::vector<lsAdjEv> &evs, std::vector<std::vector<double> > &hA, std::vector<std::vector<double> > &hB) {
    rxMemAssign(adjointSweep, hA, evs.size(), std::vector<double>()); hB = hA;
    if (op->adjDlagOff < 0 || seg == 0 || lsSegTl.empty() || lsSegTl[seg].empty() || LSg[seg - 1].doseS.size() != LSg[seg].doseS.size()) return;
    std::vector<double> h(LSg[seg].doseS.begin(), LSg[seg].doseS.end());
    const double *b = LSg[seg - 1].doseS.data(); const int nc = lsEnv.nc;
    for (size_t e = evs.size(); e-- > 0;) {
      if (evs[e].type != 0 && evs[e].type != 21) continue;
      hA[e] = h;
      bool same = false, first = true;
      for (size_t m = 0; m < e; ++m) if (evs[m].type == 0 || evs[m].type == 21) { first = false; if (evs[m].cmt == evs[e].cmt) same = true; }
      if (!same) {
        const int c = evs[e].cmt;
        if (first) std::copy(b, b + h.size(), h.begin());
        else if (c >= 0 && c < nc) for (int k = 0; k < 3; ++k) h[3 + k * nc + c] = b[3 + k * nc + c];
      }
      hB[e] = h;
    }
  };
  // The one place the lag term of a record at a segment's start is formed: its time moves with dlag_c/dp, and the state
  // map and the dose history it sets move with it, so (a bolus, a phantom dose, an infusion's start)
  //   mu += (w^T (f(xm; hB) - f(xp; hA)) + d(F amt)/dt w_c) dlag_c/dp,
  // f the model's right-hand side at the state and the dose history before (xm, hB) and after (xp, hA) the record
  // (hB, hA NULL: the segment's), w the costate after it.  The state jump and the history jump are one difference, not
  // a sum of two at the state after.
  auto lsJumpLag = [&](int seg, const lsAdjEv &E, const double *xm, const double *xp, const double *hB, const double *hA, const double *w, double *m) {
    if (E.amtFt == 0.0 && xm == xp && hB == NULL && hA == NULL) return;
    const lsAdjSeg &Sg = LSg[seg];
    std::vector<double> fB(nBase, 0.0), fA(nBase, 0.0);
    lsRhs(seg, Sg.t0, xm, fB.data(), -1, 0.0, hB);
    lsRhs(seg, Sg.t0, xp, fA.data(), -1, 0.0, hA);
    double sc = E.amtFt * w[E.cmt];
    for (int i = 0; i < nBase; ++i) sc += w[i] * (fB[i] - fA[i]);
    if (sc == 0.0) return;
    const double *fx0, *fp0;
    const double *dlag = lsAdjLagDual(E, Sg.t0, Sg.y0.data(), dlE, &fx0, &fp0);   // (at the record's own covariates)
    for (int p = 0; p < np; ++p) m[p] += sc * dlag[(size_t)E.cmt * np + p];
  };
  auto segHead = [&](int seg, std::vector<double> &lamFlat, std::vector<double> &wSeed, std::vector<double> &mu, double *prow = NULL) {
      const lsAdjSeg &Sg = LSg[seg];
      lsEnter(seg);
      // lamFlat is now the costate of the segment's initial Nordsieck [y0, h0*f(y0)].
      const double *fx0, *fp0;
      const double *dFb = lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1);
      evalJ(Sg.t0, Sg.y0.data(), &fx0, &fp0);
      const double *lam1 = &lamFlat[(size_t)1 * nBase];
      const double *lam2 = &lamFlat[(size_t)2 * nBase];
      // init quadrature: mu += h0 * lam2^T Fp(t0,y0)
      for (int p = 0; p < np; ++p) { double s = 0; for (int c = 0; c < nBase; ++c) s += fp0[c * np + p] * lam2[c]; mu[p] += Sg.h0 * s; }
      lsTlagQ(seg, Sg.t0, Sg.y0.data(), lam2, Sg.h0, mu.data());
      if (prow != NULL) {
        if (fxOff >= 0) sp.eval(Sg.t0, Sg.y0.data());
        pr.setW(Sg.y0.data());
        pr.quad(prow, Sg.h0, lam2, 0, pr.e1, 0, sp.H2());
        rateAdd(seg, prow, Sg.h0, lam2);
        if (!Sg.ev.empty()) for (const lsAdjEv &E : Sg.ev) if (E.type == 9) prBad = true;   // no pair terms for an ss = 2 state jump of the first-order layout
      }
      // costate of y0 (pre-Nordsieck-init): lam_y0 = lam1 + h0*J0^T lam2.
      for (int b = 0; b < nBase; ++b) { double s = 0; for (int a = 0; a < nBase; ++a) s += fx0[a * nBase + b] * lam2[a]; wSeed[b] = lam1[b] + Sg.h0 * s; }
      if (prow != NULL && !infEv.empty() && !infPair(seg, wSeed.data(), prow)) prBad = true;   // an infusion's moving start / stop
      // modeled rate()/dur() OFF-boundary transversality: the off time t_on+amt/R shifts
      // with R -> mu += (-amt/R*durMult)*dR/dp[cmt]*lam_cmt(t_off).  (lhs holds calc_lhs
      // at this off segment's (t0,y0); lam_cmt(t_off) = lam_y0[cmt].)
      if (op->adjDrateOff >= 0 && !Sg.offFac.empty()) { const double *dR = &lhs[op->adjDrateOff];
        for (int oc = 0; oc < nBase; ++oc) { if (Sg.offFac[oc] == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += Sg.offFac[oc] * dR[oc * np + p] * wSeed[oc]; } }
      if (op->adjDfOff >= 0 && !Sg.offDfFac.empty()) { const double *dF = &lhs[op->adjDfOff];
        for (int oc = 0; oc < nBase; ++oc) { if (Sg.offDfFac[oc] == 0.0) continue;
          for (int p = 0; p < np; ++p) mu[p] += Sg.offDfFac[oc] * dF[oc * np + p] * wSeed[oc]; } }
      if (op->adjDlagOff >= 0 && !Sg.lagRate.empty()) {
        for (int c = 0; c < nBase; ++c) if (Sg.lagRate[c] != 0.0) {
          lsAdjEv Er{0, c, 1.0, 0.0, 0.0};
          Er.rec = Sg.lagRec.empty() ? -1 : (int)Sg.lagRec[c];   // (-1: no record known: the segment's)
          const double *dlag = lsAdjLagDual(Er, Sg.t0, Sg.y0.data(), dlE, &fx0, &fp0);
          for (int p = 0; p < np; ++p) mu[p] += -Sg.lagRate[c] * dlag[c * np + p] * wSeed[c];
        }
        if (Sg.ev.empty()) {   // an infusion's start also sets the dose history (a stop leaves it)
          std::vector<lsAdjEv> infSt; std::vector<std::vector<double> > iA, iB;
          for (int c = 0; c < nBase; ++c) if (Sg.lagRate[c] > 0.0) {
            lsAdjEv Er{21, c, 1.0, 0.0, 0.0};
            Er.rec = Sg.lagRec.empty() ? -1 : (int)Sg.lagRec[c];
            infSt.push_back(Er);
          }
          lsHistWalk(seg, infSt, iA, iB);
          for (size_t e = infSt.size(); e-- > 0;) if (!iB[e].empty()) lsJumpLag(seg, infSt[e], Sg.y0.data(), Sg.y0.data(), iB[e].data(), iA[e].data(), wSeed.data(), mu.data());
        } }
      // The events at this segment's start, last first.  A dose adds its explicit-
      // parameter quadrature with the costate of its post-dose state (modeled F ->
      // mu += amt*dF/dp*lam[c]; alag -> mu += lam^T (f(x-) - f(x+)) dlag/dp); a jump
      // maps the costate back through dPhi/dy^T (reset 0, replace[c] 0, multiply[c]
      // *factor).  A reset or an ss = 1 dose replaces the whole state, so the events
      // recorded before it do not reach later observations and the sweep stops
      // there.  At the window start the caller adds the ss=1 and initial-condition
      // terms with the costate left here.
      std::vector<double> xp(Sg.y0.begin(), Sg.y0.begin() + nBase), xm = xp;   // state after / before the event
      std::vector<std::vector<double> > hA, hB;   // the dose history after / before each event (empty: none to move)
      lsHistWalk(seg, Sg.ev, hA, hB);
      auto hp = [](const std::vector<double> &v) { return v.empty() ? (const double *)NULL : v.data(); };
      for (size_t k = Sg.ev.size(); k-- > 0;) {
        const lsAdjEv &E = Sg.ev[k];
        if (op->adjDlagOff >= 0) { xm = xp; lsAdjUndo(E, xm.data()); }
        const lsBundle bd = E.type == 0 ? bundleOf(Sg.ev, k) : lsBundle();
        if (bd.n > 1) {   // boluses into one compartment landing together (a lag time moves them as one)
          if (k != bd.last) continue;   // (done with the last of them, the first met here)
          for (size_t m = 0; m < Sg.ev.size(); ++m) dosePair(Sg.ev[m], Sg.t0, Sg.y0.data(), wSeed.data(), prow);
          lsAdjEv Es = E; Es.amt = bd.amt;
          if (lsSeeded && pr.eL1 > pr.eF1 && !lagPair(Es, Sg.t0, Sg.y0.data(), Sg.infRate.empty() ? NULL : Sg.infRate.data(), bd.n, wSeed.data(), prow)) prBad = spBad = true;
          std::vector<double> bXm, bXp; lsBundleXs(Sg.ev, Sg.y0.data(), bXm, bXp);   // each dose's own states before and after
          for (size_t m = 0; m < Sg.ev.size(); ++m) {
            const lsAdjEv &Em = Sg.ev[m]; const int c = Em.cmt;
            if (op->adjDfOff >= 0) { const double *dF = Em.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += Em.amt * dF[c * np + p] * wSeed[c]; }
            if (op->adjDlagOff >= 0) lsJumpLag(seg, Em, &bXm[m * nBase], &bXp[m * nBase], hp(hB[m]), hp(hA[m]), wSeed.data(), mu.data());
          }
          continue;
        }
        if (E.type == 0) {
          int c = E.cmt;
          if (E.ss2 && prow != NULL) ssPair(Sg.t0, wSeed.data(), prow, true, c, E.amtF);   // ss = 2: w' d2Y/da db of the added regimen's steady state
          dosePair(E, Sg.t0, Sg.y0.data(), wSeed.data(), prow);
          // (a seeded set's costate goes through the lagged bolus's map whether or not it has a pair row)
          if (lsSeeded && pr.eL1 > pr.eF1 && !lagPair(E, Sg.t0, Sg.y0.data(), Sg.infRate.empty() ? NULL : Sg.infRate.data(), Sg.ev.size() == 1 ? 1 : 0, wSeed.data(), prow)) prBad = spBad = true;
          if (op->adjDfOff >= 0) { const double *dF = E.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += E.amt * dF[c * np + p] * wSeed[c]; }
          if (op->adjDlagOff >= 0) {
            bool onChg = false;   // a dose that switches its compartment on: the right-hand side before and after differ by more than the added amount
            if (seg > 0 && LSg[seg - 1].onS.size() == Sg.onS.size()) for (size_t i = 0; i < Sg.onS.size(); ++i) onChg = onChg || LSg[seg - 1].onS[i] != Sg.onS[i];
            if (onChg) lsOffLag(seg, E, wSeed.data(), mu.data(), true);   // (its two right-hand sides have the on flags and the history of each side)
            else lsJumpLag(seg, E, xm.data(), xp.data(), hp(hB[k]), hp(hA[k]), wSeed.data(), mu.data());
          }
        } else if (E.type == 3) {             // reset restores the initial conditions
          if (seg > 0) {
            rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np);
            iniPair(wSeed.data(), prow);
            for (int b = 0; b < nBase; ++b) wSeed[b] = 0.0;
          }
          break;
        } else if (E.type == 8) {             // ss=1: the state becomes Y_ss(p)
          if (seg > 0) {
            applySsIc(wSeed, mu, prow, Sg.t0);
            for (int b = 0; b < nBase; ++b) wSeed[b] = 0.0;
          }
          break;
        } else if (E.type == 9) {             // ss=2: the state gains Y_ss_new(p); the costate goes on through it (the window start adds it in windowIc)
          if (seg > 0) applySsIc(wSeed, mu);
        } else if (E.type == 5 || E.type == 6) {   // value F*amt: mu += dvalue/dp*lam[c]
          if (E.type == 5) dosePair(E, Sg.t0, Sg.y0.data(), wSeed.data(), prow);   // (a replace sets x_c = F amt: the bolus's term)
          lsAdjJumpDf(E, lhs, wSeed.data(), mu.data());
        } else if (E.type == 21) {            // a phantom dose: no state map
          if (op->adjDlagOff >= 0) lsJumpLag(seg, E, xp.data(), xp.data(), hp(hB[k]), hp(hA[k]), wSeed.data(), mu.data());
        } else if (E.type == 20) {            // compartment off
          if (op->adjDlagOff >= 0) lsOffLag(seg, E, wSeed.data(), mu.data(), false);
          lsOffJump(E, wSeed.data(), mu.data());
        }
        xp = xm;
      }
  };
  auto sweepToStart = [&](int segIdx, double time) {
    for (int seg = segIdx; ; --seg) {
      size_t Sb = bracketStep(seg, time);
      std::fill(lamFlat.begin(), lamFlat.end(), 0.0);
      seedCostate(Sb, time, wSeed, lamFlat);
      for (long n = (long)Sb; n >= (long)LSg[seg].stepBegin; --n) stepTransposeN((size_t)n);
      segHead(seg, lamFlat, wSeed, mu);
      if (seg == 0) break;
      time = LSg[seg].t0;
    }
  };

  // The segment the ss=1 steady state opened: 0 when it starts the window; an
  // interior one (any ss=1 kind) replaces the state there with Y_ss(p).
  int lsSsSeg = -1;
  if (_lsSsKind != 0)
    for (size_t sg = 0; sg < LSg.size(); ++sg)
      if (fabs(LSg[sg].t0 - _lsSsT) < 1e-8) { lsSsSeg = (int)sg; break; }
  if (lsSsSeg >= 0 && ss2Only(LSg[lsSsSeg].t0)) lsSsSeg = -1;   // (an ss = 2 infusion: the state is not replaced there)
  bool ssAtStart = (lsSsSeg == 0);
  // The steady state's starting state: the state right after the (last) ss dose,
  // before later same-time events; the snapshot needs an ss segment, or (an ss
  // dose at the last record time, after which no segment opens) an observation
  // there.  All stay put through the sweep, so this points at nBase values.
  const double *ssY0 = NULL;
  bool ssAtLast = false;
  if (lsSsSeg >= 0) {
    ssY0 = LSg[lsSsSeg].y0.data();
  } else if (_lsSsKind != 0 && _lsSsT > LSg.back().t0 + 1e-9) {
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (!isObs(getEvid(ind, ind->ix[i])) || fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;
      ssY0 = getSolve(i);
      ssAtLast = true;
      break;
    }
  }
  if (ssY0 != NULL && (int)_lsSsY.size() >= nBase) ssY0 = _lsSsY.data();
  if (lsSsSeg > 0) {
    std::vector<lsAdjEv> &E = LSg[lsSsSeg].ev;
    bool has8 = false;
    for (size_t k = 0; k < E.size(); ++k) has8 = has8 || E[k].type == (_lsSsIs2 ? 9 : 8);
    if (!has8) E.insert(E.begin(), lsAdjEv{_lsSsIs2 ? 9 : 8, -1, 1.0, 0.0, 0.0});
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
    for (int b = 0; b < nBase; ++b) _y[b] = LSg[lsSsSeg].y0[b];
    double f = getAmt(ind, ind->id, c, 1.0, _lsSsT, _y.data());
    if (f != 0.0)
      for (int k = 1; k <= n; ++k) {
        double tEnd = _lsSsT + _lsSsDur + (k - 1) * ii;
        for (size_t sg = (size_t)lsSsSeg; sg < LSg.size(); ++sg) {
          if (LSg[sg].t0 >= tEnd - 1e-8) {
            if (_lsSsFixed == 1 && fabs(LSg[sg].t0 - tEnd) < 1e-8)
              lsAdjAddW(LSg[sg].offDfFac, nBase, c, r1 * full / f);
            break;
          }
          if (_lsSsFixed == 2) lsAdjAddW(LSg[sg].infDfMult, nBase, c, r1 / f);
        }
      }
  }
  // Continuous-infusion steady state (kind 2): that segment's y0 is the constant
  // Y_ss with dY_ss/dp = -J^{-1} df/dp, so its contribution per observation is
  // -(J^{-T} lam)^T df/dp.
  ssCont = (_lsSsKind == 2) && ssY0 != NULL && nBase > 0;
  if (ssCont) {
    const double *fx0, *fp0;
    evalJ(_lsSsT, ssY0, &fx0, &fp0);
    ssFXc.assign(fx0, fx0 + (size_t)nBase * nBase);
    ssFP.assign(fp0, fp0 + (size_t)nBase * np);
    ssPiv.resize(nBase);
    if (!luFactor(ssFXc.data(), nBase, ssPiv.data())) ssCont = false;   // singular J
  }

  // ss==1 bolus / fixed-rate finite infusion: the missing IC is the monodromy
  // fixed point S_ss = (I-M)^{-1}B of one steady-state period.  Re-record that
  // period from y0 with a dop853 tableau and reuse the shared rk4sSsIc series.
  if (!ssCont && ssY0 != NULL && op->adjoint && (fxOff >= 0 || virt) && nBase > 0 && _lsSsKind == 1) {
    int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
    int neq2[2]; neq2[0] = eff; neq2[1] = cSub;
    rksTableau Tss = rksGetTableau(200);            // dop853 explicit tableau
    std::vector<double> y0(ssY0, ssY0 + nBase), ssScr;
    y0.resize(eff, 0.0);
    bool recorded = false; size_t lsSsOnSteps = 0;
    lsSsRec.ni = _lsSsNi; lsSsRec.ssT = _lsSsT; lsSsRec.ssIdx = _lsSsIdx;   // the ss solve's newind and clock
    rk4sNewindScope _ni(ind, lsSsRec);
    // the dose of an ss bolus: the last one at that time sets the steady state
    if (_lsSsBolusIi <= 0.0) {
      // an ss infusion: one start per time.  Several (the copies of a split ss infusion, a tangent state's dose) would be ONE grouped
      // regimen, which the period record does not dose together: stop instead of a wrong gradient
      int nStart = 0;
      for (int i = 0; i < ind->n_all_times; ++i) {
        int ev = getEvid(ind, ind->ix[i]);
        if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;
        int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        if ((_wh0 == EVID0_SS || _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF) && _whI != 0 && getDose(ind, ind->ix[i]) > 0) ++nStart;
      }
      if (nStart > 1) {
        rk4sRefuse(op, ind, nBase, np, sensOff, "several steady-state infusions of one time (a grouped regimen, e.g. the copies of a split dose) are not recorded together");
        return;
      }
    }
    int ssBCmt = -1; double ssBAmt = 0.0;
    if (_lsSsBolusIi > 0.0) {
      for (int i = 0; i < ind->n_all_times; ++i) {
        int ev = getEvid(ind, ind->ix[i]);
        if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;
        int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        if (_wh0 != EVID0_SS && _wh0 != EVID0_SS0 && _wh0 != EVID0_SSINF && _wh0 != EVID0_SS2 && _wh0 != EVID0_SS20) continue;
        if (_whI == 0 && _cmt >= 0 && _cmt < nBase) { ssBCmt = _cmt; ssBAmt = getDose(ind, ind->ix[i]); }
        else if (_whI != 0 && getDose(ind, ind->ix[i]) > 0) ssBCmt = -1;   // a later ss infusion start
      }
    }
    std::vector<double> lagFd; size_t lagStep = 0;   // the dose's f jump(s) and step boundary(ies)
    std::vector<size_t> lagHookStep;
    if (_lsSsBolusIi > 0.0 && _lsSsBolusLag >= 0.0 && ssBCmt >= 0) {
      // lagged bolus: the record's state X0 is the periodic solution BEFORE the dose, which arrives lag later:
      // X0 = Phi_{ii-lag}(Phi_lag(X0) + dose).  Record that period (flow lag, dose, flow ii - lag).
      const double lag = _lsSsBolusLag;
      if (lag > 0.0) rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), 0.0, lag, &lsSsRec, ssScr);
      lagStep = lsSsRec.nStep();
      std::vector<double> fq(eff, 0.0), fp2(eff, 0.0);
      c_dydt(neq2, lag, y0.data(), fq.data());
      y0[ssBCmt] += getAmt(ind, ind->id, ssBCmt, ssBAmt, lag, y0.data());
      c_dydt(neq2, lag, y0.data(), fp2.data());
      rxMemAssign(adjointSweep, lagFd, nBase, 0.0); for (int j = 0; j < nBase; ++j) lagFd[j] = fp2[j] - fq[j];
      rxMemAssign(adjointSweep, lagHookStep, 1, lagStep);
      rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), lag, _lsSsBolusIi, &lsSsRec, ssScr);
      recorded = true;
    } else if (_lsSsBolusIi > 0.0 && _lsSsBolusLag >= 0.0) {
      rk4sRefuse(op, ind, nBase, np, sensOff, "a lagged steady-state bolus whose dose compartment is not found among the model states");
      return;
    } else if (_lsSsBolusIi > 0.0) {                 // bolus: flow from peak over ii
      rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), 0.0, _lsSsBolusIi, &lsSsRec, ssScr);
      recorded = true;
    } else if (_lsSsInfLag >= 0.0) {                 // lagged periodic infusion: events inside the period
      // The record's state X0 is the periodic one at phase 0; the infusion runs on [lag, lag + dur) of each period (and, when that
      // passes ii, on [0, lag + dur - ii) from the earlier dose).  Record the phases from X0 with a lag hook at each start / stop.
      const double ii = _lsSsDur + _lsSsDur2, lag = _lsSsInfLag, R = _lsSsRate, eps = 1e-12 * std::max(1.0, ii);
      bool fMoves = false;   // a modeled F of the dosed compartment moves the stop (fixed rate) or the rate (fixed dur)
      if (op->adjDfOff >= 0 && _lsSsCmt >= 0 && _lsSsCmt < nBase) {
        std::vector<double> yv(eff, 0.0); for (int j = 0; j < nBase; ++j) yv[j] = ssY0[j];
        calc_lhs(cSub, _lsSsT, yv.data(), ind->lhs);
        for (int p = 0; p < np; ++p) fMoves = fMoves || ind->lhs[op->adjDfOff + _lsSsCmt * np + p] != 0.0;
      }
      if (_lsSsRate2 != 0.0 || _lsSsDur <= 0.0 || _lsSsDur >= ii - eps || _lsSsCmt < 0 || _lsSsCmt >= nBase || _lsSsMdl != 0 || fMoves) {
        rk4sRefuse(op, ind, nBase, np, sensOff, "a lagged steady-state infusion that overlaps itself, or has a modeled rate()/dur() or F, has no term yet");
        return;
      }
      double tS = lag + _lsSsDur; bool wrap = tS > ii - eps; if (wrap) tS -= ii; if (tS < eps) tS = 0.0;
      std::vector<std::pair<double, double> > evs;           // (time in the period, rate change)
      evs.push_back(std::make_pair(lag, R)); evs.push_back(std::make_pair(tS, -R));
      std::stable_sort(evs.begin(), evs.end(), [](const std::pair<double, double> &a, const std::pair<double, double> &b) { return a.first < b.first; });
      double savedR = ind->InfusionRate[_lsSsCmt], cur = wrap ? R : 0.0, t = 0.0;
      for (size_t e = 0; e < evs.size(); ++e) {
        if (evs[e].first > t + eps) { ind->InfusionRate[_lsSsCmt] = cur;
          rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), t, evs[e].first, &lsSsRec, ssScr); t = evs[e].first; }
        lagHookStep.push_back(lsSsRec.nStep());
        rxMemResize(adjointSweep, lagFd, lagFd.size() + nBase, 0.0); lagFd[lagFd.size() - nBase + _lsSsCmt] = evs[e].second;   // f(after) - f(before) = dR e_c
        cur += evs[e].second;
      }
      if (ii > t + eps) { ind->InfusionRate[_lsSsCmt] = cur;
        rks_step_interval(ind, op, c_dydt, neq2, Tss, neqOde, nBase, y0.data(), t, ii, &lsSsRec, ssScr); }
      ind->InfusionRate[_lsSsCmt] = savedR;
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
    if (recorded && ((_lsSsBolusIi > 0.0 && _lsSsBolusLag >= 0.0) || (_lsSsBolusIi <= 0.0 && _lsSsInfLag >= 0.0))) {
      // a lagged period must close on the record's state (the periodic solution): a mismatch means the recorded map is not the
      // solve's own, and its fixed point would be wrong
      double dmax = 0.0, sc = 1e-300;
      for (int j = 0; j < nBase; ++j) { dmax = std::max(dmax, fabs(y0[j] - ssY0[j])); sc = std::max(sc, fabs(ssY0[j])); }
      if (dmax > 1e-3 * sc) {
        rk4sRefuse(op, ind, nBase, np, sensOff, "the steady-state period of a lagged dose does not close on the record's state");
        return;
      }
    }
    if (recorded && lsSsRec.nStep() > 0) {
      std::vector<double> Asc(eff, 0.0);
      lsIc.build(cSub, ind, op, lsSsRec, virt ? fxV : fxOff, virt ? fpV : fpOff, eff, Asc,
                 &lsSsRec, NULL, NULL, NULL, NULL, NULL, NULL, NULL, Tss, nBase, np, 0);
      lsMono = lsIc.haveMono;
      // a fixed-rate/duration ss infusion with a modeled F: the period's dF terms
      if (lsMono && _lsSsBolusIi <= 0.0 && (_lsSsFixed != 0 || _lsSsMdl > 0)) {
        rk4s_ss1Ev E; E.inf = true; E.infCmt = _lsSsCmt; E.onSteps = lsSsOnSteps;
        E.fixed = _lsSsFixed; E.fixW = _lsSsFixW; E.fixW2 = _lsSsFixW2;
        E.mdl = _lsSsMdl; E.mdlAmt = _lsSsMdlAmt; E.mdlAmtRaw = _lsSsMdlAmtRaw; E.rate = _lsSsRate;   // a modeled rate()/dur(): dR/dp forcing and the moving ON->OFF boundary
        lsIc.haveWsFC = lsIc.makeForce(cSub, ind, op, lsSsRec, E, Asc, lsIc.wsFC, true);
      }
      if (lsMono && _lsSsBolusIi <= 0.0 && _lsSsInfLag >= 0.0)   // the lagged infusion's start / stop times move with the lag
        lsIc.haveWsFC = lsIc.makeLagForce(cSub, ind, op, lsSsRec, _lsSsCmt, 0, 0.0, lagHookStep, lagFd, Asc, lsIc.wsFC);
      // an ss bolus's bioavailability enters every period's dose (no separate
      // dose term here, so from the first)
      if (lsMono && _lsSsBolusIi > 0.0 && _lsSsBolusLag >= 0.0 && ssBCmt >= 0) {
        // the lagged dose sits inside the period: its dF and its lag term enter at that boundary
        lsIc.haveWsFC = lsIc.makeLagForce(cSub, ind, op, lsSsRec, ssBCmt, lagStep, ssBAmt, lagHookStep, lagFd, Asc, lsIc.wsFC);
      } else if (lsMono && _lsSsBolusIi > 0.0 && ssBCmt >= 0) {
        lsIc.loadDF(cSub, ind, op, _lsSsT, ssY0, Asc);
        if (!lsIc.dFv.empty()) { lsIc.fFrom = 0; lsIc.wsFCmt = ssBCmt; lsIc.wsFAmt = ssBAmt; }
      }
    }
  }

  // An observation record's place in the sweep: its segment, and the events at its time that no
  // segment start carries (evAt).
  struct lsObs { int seg; double t; std::vector<lsAdjEv> evAt; };
  auto obsAt = [&](int i, double ti, const double *out) {
    lsObs O{0, ti, {}};
    for (int sgi = (int)LSg.size() - 1; sgi >= 0; --sgi) { if (LSg[sgi].t0 <= ti + 1e-9) { O.seg = sgi; break; } }
    // No segment opens after the events at the last record time, so an observation there
    // transposes the events recorded before it itself.
    if (LSg[O.seg].t0 < ti - 1e-9) {
      O.evAt = lsEventsAt(ti, i, out);
      bool has8 = false;
      for (size_t k = 0; k < O.evAt.size(); ++k) has8 = has8 || O.evAt[k].type == (_lsSsIs2 ? 9 : 8);
      if (ssAtLast && !has8 && fabs(ti - _lsSsT) < 1e-8 && !ss2Only(ti)) O.evAt.insert(O.evAt.begin(), lsAdjEv{_lsSsIs2 ? 9 : 8, -1, 1.0, 0.0, 0.0});
    }
    return O;
  };
  // A reset recorded before this observation but after its segment opened means liblsoda took no
  // step since the reset (e.g. an all-zero state): the observation reads the initial condition.
  auto atReset = [&](const lsObs &O, double tReset) { return tReset > LSg[O.seg].t0 + 1e-9 && tReset < O.t - 1e-9; };
  // The covector wSeed (mu accumulates) through the events at the observation's time; false when
  // the sweep ends there (a reset or ss=1 dose at ti: its IC term was added).
  auto obsJump = [&](const lsObs &O, const double *out, std::vector<double> &wSeed, std::vector<double> &mu, double *prow = NULL) {
    const double ti = O.t;
    const double *fxT, *fpT;
    if (O.evAt.empty()) return true;
    lsEnter(O.seg);
    evalJ(ti, out, &fxT, &fpT);
    std::vector<double> xp(out, out + nBase), xm = xp;   // state after / before the event
    for (size_t e = O.evAt.size(); e-- > 0;) {
      const lsAdjEv &E = O.evAt[e];
      if (op->adjDlagOff >= 0) { xm = xp; lsAdjUndo(E, xm.data()); }
      const lsBundle bd = E.type == 0 ? bundleOf(O.evAt, e) : lsBundle();
      if (bd.n > 1) {   // boluses into one compartment landing together (a lag time moves them as one)
        if (e != bd.last) continue;
        for (size_t m = 0; m < O.evAt.size(); ++m) dosePair(O.evAt[m], ti, out, wSeed.data(), prow);
        lsAdjEv Es = E; Es.amt = bd.amt;
        if (lsSeeded && pr.eL1 > pr.eF1 && !lagPair(Es, ti, out, NULL, bd.n, wSeed.data(), prow)) prBad = spBad = true;
        std::vector<double> bXm, bXp; lsBundleXs(O.evAt, out, bXm, bXp);   // each dose's own states before and after
        for (size_t m = 0; m < O.evAt.size(); ++m) {
          const lsAdjEv &Em = O.evAt[m]; const int c = Em.cmt;
          if (op->adjDfOff >= 0) { const double *dF = &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += Em.amt * dF[c * np + p] * wSeed[c]; }
          if (op->adjDlagOff >= 0) { const double *dlag = lsAdjLagDual(Em, ti, out, dlE, &fxT, &fpT);
            lsAdjLagMu(Em, dlag, ti, &bXm[m * nBase], &bXp[m * nBase], wSeed.data(), mu.data()); }
        }
        continue;
      }
      if (E.type == 0) {
        int c = E.cmt;
        if (E.ss2 && prow != NULL) ssPair(ti, wSeed.data(), prow, true, c, E.amtF);
        dosePair(E, ti, out, wSeed.data(), prow);
        if (lsSeeded && pr.eL1 > pr.eF1 && !lagPair(E, ti, out, NULL, O.evAt.size() == 1 ? 1 : 0, wSeed.data(), prow)) prBad = spBad = true;
        if (op->adjDfOff >= 0) { const double *dF = &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) mu[p] += E.amt * dF[c * np + p] * wSeed[c]; }
        if (op->adjDlagOff >= 0) { const double *dlag = lsAdjLagDual(E, ti, out, dlE, &fxT, &fpT);
          lsAdjLagMu(E, dlag, ti, xm.data(), xp.data(), wSeed.data(), mu.data()); }
      } else if (E.type == 3) {
        rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np);
        iniPair(wSeed.data(), prow);
        return false;
      } else if (E.type == 8) {         // ss=1: the state is Y_ss(p)
        applySsIc(wSeed, mu, prow, ti);
        return false;
      } else if (E.type == 9) {         // ss=2: the state gains Y_ss_new(p)
        applySsIc(wSeed, mu);
      } else if (E.type == 5 || E.type == 6) {
        if (E.type == 5) dosePair(E, ti, out, wSeed.data(), prow);
        lsAdjJumpDf(E, lhs, wSeed.data(), mu.data());
      } else if (E.type == 20) {
        lsOffJump(E, wSeed.data(), mu.data());
      }
      xp = xm;
    }
    return true;
  };
  // the window start t0: the steady-state or initial-condition term of the costate left in wSeed
  auto windowIc = [&](std::vector<double> &wSeed, std::vector<double> &mu, double *prow = NULL) {
    if (ssAtStart && _lsSsIs2) { applySsIc(wSeed, mu, prow, LSg[0].t0); rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np); iniPair(wSeed.data(), prow); }   // ss = 2 at the start: the initial conditions too
    else if (ssAtStart) applySsIc(wSeed, mu, prow, LSg[0].t0);   // window-start steady-state IC term
    else { rk4sAddIni(dx0P, wSeed.data(), mu.data(), nBase, np); iniPair(wSeed.data(), prow); }   // window start t0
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
      std::vector<std::vector<lsSeed> > in(LSg.size());
      std::vector<double> wS(nBase);
      std::vector<std::vector<double> *> lamPk(nSet), muPk(nSet);
      for (int k = 0; k < nSet; ++k) { lamPk[k] = &lamK[k]; muPk[k] = &muK[k]; }
      const long nExec0 = nExec;
      // pair rows of this pass (the K-set driver's, one per set): output terms at the observations here, the
      // quadratures along the sweep
      prK.clear(); prBad = false;
      if (pr.on && lsPc.row != NULL && !infBuilt) infBuild();
      if (pr.on && lsPc.row != NULL) {
        for (int k = 0; k < nSet; ++k) prK.push_back(lsPc.row + (size_t)k * pr.npr);
        lsEnter(0);
        sp.eval(LSg[0].t0, LSg[0].y0.data(), true);
      }
      auto prow = [&](int k) -> double * { return prK.empty() ? NULL : prK[k]; };
      double tReset = R_NegInf;
      for (int i = 0, o = 0; i < ind->n_all_times; ++i) {
        const int evI = getEvid(ind, ind->ix[i]);
        if (evI == 3) { tReset = ind->timeThread[ind->ix[i]]; continue; }
        if (evI != 0) continue;
        const lsObs O = obsAt(i, ind->timeThread[ind->ix[i]], getSolve(i));
        const bool rst = atReset(O, tReset);
        const bool seedCov = pr.gOn && lsPc.oseed != NULL;
        if (seedCov || (!prK.empty() && pr.nOut > 0 && lsPc.oseed != NULL)) {
          // (the outputs read the record's covariates, CMT of an endpoint among them)
          const int idx0 = ind->idx; ind->idx = i;
          lsEnter(O.seg);
          sp.eval(O.t, getSolve(i), true);
          ind->idx = idx0;
          if (pr.on) pr.setW(getSolve(i));
        }
        if (!prK.empty() && pr.nOut > 0 && lsPc.oseed != NULL) {   // sum_o seed_o D2G_o[W_a, W_b]
          const size_t nObsAll = obsI.size();
          for (int k = 0; k < nSet; ++k) pr.quad(prK[k], 1.0, lsPc.oseed + ((size_t)k * nObsAll + o) * pr.nSeed, pr.e1, pr.e2, rk4sAdj().h2Nb, sp.H2());
        }
        for (int k = 0; k < nSet; ++k) {
          for (int c = 0; c < nBase; ++c) wS[c] = cv[k][(size_t)o * nBase + c];
          if (seedCov) {   // the seeds' own cover and explicit terms: sum_o seed_o dG_o/d(y, p) (the companion's output gradients)
            const double *sk = lsPc.oseed + ((size_t)k * obsI.size() + o) * pr.nSeed, *Hv = sp.H2();
            for (int e = pr.e3; e < pr.e4; ++e) {
              const int *q = pr.h2 + 4 * e; const double v = sk[q[0] - 2 * rk4sAdj().h2Nb - pr.nOut] * Hv[q[3]];
              if (q[1] < sp.nB) wS[q[1]] += v; else muK[k][q[1] - sp.nB] += v;
            }
          }
          if (rst) { rk4sAddIni(dx0P, wS.data(), muK[k].data(), nBase, np); iniPair(wS.data(), prow(k)); }
          else if (obsJump(O, getSolve(i), wS, muK[k], prow(k))) {
            in[O.seg].push_back({bracketStep(O.seg, O.t), O.t, k, wS});
          }
        }
        ++o;
      }
      // each set's nonzero states: where a seed is nonzero, closed under the Jacobian's pattern (state i feeds
      // the costate of every state its right-hand side reads); a carried costate outside it widens it to all
      std::vector<std::vector<int> > actK(nSet, actAll), bkK(nSet, blkAll);
      std::vector<std::vector<double> > cK(nSet);
      // K-set passes over the same steps: keep the steps' linearizations and this pass's solves; a set with known
      // rows (rxode2AdjKnownRows) takes them from the previous pass's
      lsAdjTlsT &Tk = lsAdjTls;
      const bool keep = sp.on && lsConv && rk4sAdj().seedKFn != NULL;
      const long exec0 = nExec;
      int knK = -1; std::vector<int> knList;
      if (keep) {
        snapUse = true;
        if (sp.snOk.size() != nStep) sp.snapInit(nStep);
        rxMemAssign(adjointSweep, wNow, nStep * (size_t)nSet * sp.nB, 0.0); rxMemAssign(adjointSweep, hNow, LSg.size() * (size_t)nSet * 2 * sp.nB, 0.0);
        eNow.clear(); rxMemAssign(adjointSweep, eNowAt, nStep, -1);
        if (Tk.knSet >= 0 && Tk.knSet < nSet && Tk.knBlk > 0 && Tk.knPrev == kPrev && execPrev >= 0 &&
            wPrev.size() == nStep * (size_t)kPrev * sp.nB) {
          knK = Tk.knSet; knList = Tk.knDst;
          for (int c : Tk.knDst) if (c < 0 || c >= sp.nB) knK = -1;
          for (int c : Tk.knSrc) if (c < 0 || c >= sp.nB) knK = -1;
        }
      }
      if (sp.on && lsConv) {
        std::vector<char> mk(nBase);
        for (int k = 0; k < nSet; ++k) {
          std::fill(mk.begin(), mk.end(), 0);
          for (const std::vector<lsSeed> &sv : in) for (const lsSeed &sd : sv) if (sd.k == k) for (int c = 0; c < nBase; ++c) if (sd.w[c] != 0.0) mk[c] = 1;
          for (int c = sp.nB; c < nBase; ++c) if (mk[c]) spBad = true;   // a seed on a state the companion does not cover
          for (bool ch = true; ch;) {
            ch = false;
            for (int i = 0; i < sp.nB; ++i) if (mk[i])
              for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e) if (sp.rw[e].a < sp.nB && !mk[sp.rw[e].a]) { mk[sp.rw[e].a] = 1; ch = true; }
          }
          if (k == knK) {   // the known rows are whole blocks, taken out of the integrated ones
            std::vector<char> kn(sp.nB, 0);
            for (int c : knList) kn[c] = 1;
            for (size_t b = 0; b < sp.blk.size() && knK >= 0; ++b)
              for (int a = 1; a < sp.blk[b].m; ++a) if (kn[sp.node[sp.blk[b].off + a]] != kn[sp.node[sp.blk[b].off]]) knK = -1;
            if (knK >= 0) for (int c : knList) mk[c] = 0;
          }
          actK[k].clear();
          for (int c = 0; c < sp.nB; ++c) if (mk[c]) actK[k].push_back(c);
          bkK[k].clear();
          for (size_t b = 0; b < sp.blk.size(); ++b) if (mk[sp.node[sp.blk[b].off]]) bkK[k].push_back((int)b);
        }
      }
      double tCarry = 0.0;
      bool haveCarry = false;
      for (int seg = (int)LSg.size() - 1; seg >= 0; --seg) {
        std::vector<lsSeed> &it = in[seg];
        if (haveCarry) for (int k = 0; k < nSet; ++k) it.push_back({bracketStep(seg, tCarry), tCarry, k, carry[k]});
        if (it.empty()) continue;
        std::stable_sort(it.begin(), it.end(), [](const lsSeed &a, const lsSeed &b) { return a.S > b.S; });
        const size_t nRow = (size_t)maxRows + 2;
        for (int k = 0; k < nSet; ++k) { rxMemAssign(adjointSweep, cK[k], nRow * actK[k].size(), 0.0); }
        // the compact costates <-> the full ones (a step transposed as executed works on the full layout)
        auto expand = [&](int k) {
          const int na = (int)actK[k].size(); const int *ac = actK[k].data();
          std::fill(lamK[k].begin(), lamK[k].end(), 0.0);
          for (size_t j = 0; j < nRow; ++j) for (int ci = 0; ci < na; ++ci) lamK[k][j * nBase + ac[ci]] = cK[k][j * na + ci];
        };
        auto compress = [&](int k) {
          const int na = (int)actK[k].size(); const int *ac = actK[k].data();
          for (size_t j = 0; j < nRow; ++j) for (int ci = 0; ci < na; ++ci) cK[k][j * na + ci] = lamK[k][j * nBase + ac[ci]];
        };
        size_t at = 0;
        for (long n = (long)it[0].S; n >= (long)LSg[seg].stepBegin; --n) {
          for (; at < it.size() && it[at].S == (size_t)n; ++at) {   // intdy^T of the seed (seedCostate) on the compact rows
            const lsSeed &sd = it[at];
            const int na = (int)actK[sd.k].size(); const int *ac = actK[sd.k].data();
            const int nqSeed = LSs[sd.S].nqNext; const double sS = (sd.t - LSs[sd.S].tn) / LSs[sd.S].hNext;
            double spw = 1.0;
            for (int j = 0; j <= nqSeed; ++j) { double *row = cK[sd.k].data() + (size_t)(j + 1) * na; for (int ci = 0; ci < na; ++ci) row[ci] += spw * sd.w[ac[ci]]; spw *= sS; }
          }
          if (lsConv) {
            stepPrep((size_t)n);
            if (!prK.empty()) { pr.setW(LSs[(size_t)n].y.data()); prShared = nSet > 1; if (prShared) pr.fillG(sp.H2()); }
            if (ruleExec((long)n)) {
              curP = -1; ++nExec;
              for (int c = 0; c < nBase; ++c) lsXexMin = std::min(lsXexMin, hJcc((size_t)n, c));
              for (int k = 0; k < nSet; ++k) expand(k);
              if (keep) {
                eNowAt[(size_t)n] = (int)eNow.size(); eNow.emplace_back();
                for (int k = 0; k < nSet; ++k) eNow.back().insert(eNow.back().end(), lamK[k].begin(), lamK[k].end());
              }
              if (knK >= 0) {   // the known rows' costate before the step: the previous pass's combination
                const int ei = ePrevAt.size() == nStep ? ePrevAt[(size_t)n] : -1;
                if (ei < 0) spBad = true;
                else {
                  const size_t per = lamK[knK].size(); const double *ep = ePrev[(size_t)ei].data();
                  for (int b = 0; b < Tk.knBlk; ++b) for (int i = 0; i < Tk.knM; ++i) for (size_t j = 0; j < nRow; ++j) {
                    double v = 0.0; const int sI = Tk.knSrc[(size_t)b * Tk.knM + i];
                    for (int kk = 0; kk < kPrev; ++kk) v += Tk.knCoef[(size_t)b * kPrev + kk] * ep[(size_t)kk * per + j * nBase + sI];
                    lamK[knK][j * nBase + Tk.knDst[(size_t)b * Tk.knM + i]] = v;
                  }
                }
              }
              stepExec((size_t)n, lamPk.data(), muPk.data(), nSet);
              for (int k = 0; k < nSet; ++k) compress(k);
            } else {
              for (int k = 0; k < nSet; ++k) {
                prCur = prow(k); knRows = k == knK ? &knList : NULL;
                wStore = keep ? &wNow[((size_t)n * nSet + k) * sp.nB] : NULL;
                stepApply((size_t)n, cK[k].data(), (int)actK[k].size(), actK[k].data(), bkK[k], muK[k]);
              }
              prCur = NULL; knRows = NULL; wStore = NULL;
            }
          }
          else { for (int k = 0; k < nSet; ++k) expand(k); stepExec((size_t)n, lamPk.data(), muPk.data(), nSet); for (int k = 0; k < nSet; ++k) compress(k); }
        }
        for (int k = 0; k < nSet; ++k) expand(k);
        for (int k = 0; k < nSet; ++k) {
          if (keep) {   // rows 1, 2 at the segment's head: kept; a set's known rows are the previous pass's combination
            double *hs = &hNow[((size_t)seg * nSet + k) * 2 * sp.nB];
            if (k == knK) {
              const double *hp = &hPrev[(size_t)seg * kPrev * 2 * sp.nB];
              for (int b = 0; b < Tk.knBlk; ++b) for (int i = 0; i < Tk.knM; ++i) for (int j = 0; j < 2; ++j) {
                double v = 0.0; const int sI = Tk.knSrc[(size_t)b * Tk.knM + i];
                for (int kk = 0; kk < kPrev; ++kk) v += Tk.knCoef[(size_t)b * kPrev + kk] * hp[((size_t)kk * 2 + j) * sp.nB + sI];
                lamK[k][(size_t)(1 + j) * nBase + Tk.knDst[(size_t)b * Tk.knM + i]] = v;
              }
            }
            for (int j = 0; j < 2; ++j) for (int c = 0; c < sp.nB; ++c) hs[(size_t)j * sp.nB + c] = lamK[k][(size_t)(1 + j) * nBase + c];
          }
          segHead(seg, lamK[k], carry[k], muK[k], prow(k));
          if (seg == 0) windowIc(carry[k], muK[k], prow(k));
          else if (k == knK) { for (int c : knList) carry[k][c] = 0.0; }
          else if (actK[k].size() < (size_t)nBase) {
            size_t ci = 0;
            for (int c = 0; c < nBase; ++c) { while (ci < actK[k].size() && actK[k][ci] < c) ++ci; if (carry[k][c] != 0.0 && !(ci < actK[k].size() && actK[k][ci] == c)) { actK[k] = actAll; bkK[k] = blkAll; break; } }
          }
        }
        tCarry = LSg[seg].t0; haveCarry = true;
      }
      for (int k = 0; k < nSet; ++k) std::copy(muK[k].begin(), muK[k].end(), g + (size_t)k * np);
      { double *inf = rxAdjKFixInfoRow(cSub);   // diagnostics of the subject (the first call of its sweeps)
        if (inf != NULL && inf[0] != inf[0]) {
          long nCh = 0, nIt = 0;
          for (size_t n = 0; n < nStep; ++n) { if (LSs[n].chord) ++nCh; nIt += LSs[n].nIt; }
          inf[0] = (double)nStep; inf[1] = (double)nCh; inf[2] = (double)(nExec - nExec0); inf[3] = (double)nIt;
          inf[4] = lsXexMin; inf[5] = 0.0; inf[6] = 0.0; inf[7] = 0.0; } }
      if (spBad) for (size_t q = 0; q < (size_t)nSet * np; ++q) g[q] = NA_REAL;
      if (!prK.empty() && (prBad || spBad || prEvBad)) for (int k = 0; k < nSet; ++k) for (int q = 0; q < pr.npr; ++q) prK[k][q] = NA_REAL;
      prK.clear();
      if (keep) { wPrev.swap(wNow); hPrev.swap(hNow); ePrev.swap(eNow); ePrevAt.swap(eNowAt); kPrev = nSet; execPrev = nExec - exec0; }
      Tk.knSet = -1; Tk.knBlk = 0;
    };
    // The a-posteriori check (run when `check` is given to .rxAdjointSeeded()).  A subject with steps transposed as executed (past the formula's
    // stability limit on a mode the error control ignores) is checked: the reversal of one unit seed on each x state at
    // every observation gives d x_c(t_o) / d eta_l summed over the observations, and the forward solve of the same
    // solver carries exactly that (its tangent states).  The scaled difference |reversal - forward| / (the largest state's
    // sum_o |dx/deta_l|) above max(kappa tol, floor) flags the subject: its gradients become NA (the caller routes it to
    // the forward gradient) and it is counted for the warning after the solve.
    const double chkXG = 100.0, chkKappa = 0.3, chkFloor = 1e-7;   // the gate (h J_cc of an executed step), threshold max(chkKappa rtol, chkFloor)
    const bool chkOn = _rxAdjChkNE > 0 && _rxAdjChkNB == nBase;
    bool chkDone = false, chkBad = false;
    auto runChk = [&](const std::vector<int> &obsI) {   // true: the reversal is not trusted
      const int nE = _rxAdjChkNE;
      std::vector<int> xs;
      for (int c = 0; c < nBase; ++c) { bool h = false; for (int l = 0; l < nE; ++l) h = h || _rxAdjChkTan[(size_t)l + (size_t)nE * c] >= 0; if (h) xs.push_back(c); }
      if (xs.empty()) return false;
      int nObsRec = 0;
      for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) ++nObsRec;
      std::vector<std::vector<double> > cvU(xs.size(), std::vector<double>((size_t)nObsRec * nBase, 0.0));
      std::vector<const double *> cvP(xs.size());
      for (size_t k = 0; k < xs.size(); ++k) { for (int o = 0; o < nObsRec; ++o) cvU[k][(size_t)o * nBase + xs[k]] = 1.0; cvP[k] = cvU[k].data(); }
      std::vector<double> g2(xs.size() * (size_t)np, 0.0);
      double *rowSave = lsPc.row; lsPc.row = NULL;   // the check's sweeps carry no pair rows
      runSets(obsI, cvP, g2.data());
      lsPc.row = rowSave;
      std::vector<double> A((size_t)nE * xs.size(), 0.0), F((size_t)nE * xs.size(), 0.0);
      for (int i = 0; i < ind->n_all_times; ++i) {
        if (getEvid(ind, ind->ix[i]) != 0) continue;
        const double *yo = getSolve(i);
        for (size_t k = 0; k < xs.size(); ++k) for (int l = 0; l < nE; ++l) {
          const int ti = _rxAdjChkTan[(size_t)l + (size_t)nE * xs[k]];
          if (ti >= 0) { F[(size_t)l * xs.size() + k] += yo[ti]; A[(size_t)l * xs.size() + k] += fabs(yo[ti]); }
        }
      }
      double stat = 0.0;
      for (int l = 0; l < nE; ++l) {
        double sc = 0.0;
        for (size_t k = 0; k < xs.size(); ++k) sc = std::max(sc, A[(size_t)l * xs.size() + k]);
        if (!(sc > 0.0)) continue;
        for (size_t k = 0; k < xs.size(); ++k) {
          if (_rxAdjChkTan[(size_t)l + (size_t)nE * xs[k]] < 0) continue;
          const double d = fabs(g2[k * (size_t)np + _rxAdjChkPar[l]] - F[(size_t)l * xs.size() + k]) / sc;
          if (!(d <= stat)) stat = d;   // (NaN counts)
        }
      }
      const double thr = std::max(chkKappa * op->RTOL, chkFloor);
      double *inf = rxAdjKFixInfoRow(cSub);
      if (inf != NULL) { inf[5] = stat; inf[6] = thr; inf[7] = (stat > thr || stat != stat) ? 1.0 : 0.0; }
      return stat > thr || stat != stat;
    };
    auto runSetsChk = [&](const std::vector<int> &obsI, const std::vector<const double *> &cv, double *g) {
      const long e0 = nExec;
      double *rowK = pr.on ? lsPc.row : NULL;
      runSets(obsI, cv, g);
      auto naPairs = [&]() { if (rowK != NULL) for (size_t q = 0; q < cv.size() * (size_t)pr.npr; ++q) rowK[q] = NA_REAL; };
      if (!chkOn) {   // no check information: a subject with steps the check exists for is not verified
        if (!chkDone) {
          chkDone = true;
          if (nExec > e0 && lsXexMin < -chkXG) {
            double *inf = rxAdjKFixInfoRow(cSub);
            if (_rxAdjChkRaw) { if (inf != NULL) inf[7] = 2.0; }   // check = FALSE: the raw values, flagged in info
            else {
              chkBad = true;
              if (inf != NULL) inf[7] = 1.0;
#pragma omp atomic
              lsAdjUnver_global++;
            }
          }
        }
        if (chkBad) { for (size_t q = 0; q < cv.size() * (size_t)np; ++q) g[q] = NA_REAL; naPairs(); }
        return;
      }
      if (!chkDone) {
        chkDone = true;
        if (nExec > e0 && lsXexMin < -chkXG) {
          const long n1 = nExec;
          chkBad = runChk(obsI);
          nExec = n1;
          if (chkBad) {
#pragma omp atomic
            lsAdjFlag_global++;
          }
        }
      }
      if (chkBad) { for (size_t q = 0; q < cv.size() * (size_t)np; ++q) g[q] = NA_REAL; naPairs(); }
    };
    auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
      runSetsChk(obsI, std::vector<const double *>(1, cv.data()), g.data());
    };
    rk4sSeedRun(op, ind, cSub, nBase, np, lsPc.all ? &lsPc : NULL, runSet, runSetsChk, true);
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
    double worstSens = 0.0, worstPrimal = 0.0, worstGrow = 0.0, sensMax = 0.0;
    // obs -> bracketing flat step index (as in the backward)
    std::vector<int> obsIdx; std::vector<size_t> obsBrk;
    for (int i = 0; i < ind->n_all_times; ++i) if (isObs(getEvid(ind, ind->ix[i]))) {
      double ti = ind->timeThread[ind->ix[i]];
      int sg = 0; for (int s = (int)LSg.size()-1; s >= 0; --s) { if (LSg[s].t0 <= ti + 1e-9) { sg = s; break; } }
      size_t S = LSg[sg].stepBegin, e = LSg[sg].stepEnd;
      while (S < e && LSs[S].tn < ti - 1e-9) ++S; if (S >= e) S = e - 1;
      obsIdx.push_back(i); obsBrk.push_back(S);
    }
    // forward replay, segment by segment (re-init the Nordsieck at each; carry the
    // state sensitivity Sin across the interior-event boundary).
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      const lsAdjSeg &Sg = LSg[sg];
      lsEnter((int)sg);
      std::fill(yhP.begin(), yhP.end(), 0.0);
      std::fill(YHS.begin(), YHS.end(), 0.0);
      const double *fx0, *fp0;
      const double *dFb = lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1);
      evalJ(Sg.t0, Sg.y0.data(), &fx0, &fp0);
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
      // S+ = S- + (f(y-)-f(y+))*dlag/dp.
      // the state after / before each event (walked back from y0)
      std::vector<double> evXm(Sg.ev.size() * nBase), evXp(Sg.ev.size() * nBase), xw(Sg.y0.begin(), Sg.y0.begin() + nBase);
      for (size_t k = Sg.ev.size(); k-- > 0;) {
        std::copy(xw.begin(), xw.end(), evXp.begin() + k * nBase);
        lsAdjUndo(Sg.ev[k], xw.data());
        std::copy(xw.begin(), xw.end(), evXm.begin() + k * nBase);
      }
      for (size_t k = 0; k < Sg.ev.size(); ++k) {
        const lsAdjEv &E = Sg.ev[k];
        if (E.type == 3 && sg > 0) {
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = dx0P ? dx0P[c * np + p] : 0.0;
        } else if (E.type == 20) {
          for (int p = 0; p < np; ++p) YHS[IDX(1, E.cmt, p)] = dx0P ? dx0P[(size_t)E.cmt * np + p] : 0.0;
        } else if (E.type == 5 || E.type == 6) {
          const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
          for (int p = 0; p < np; ++p) {
            double v = (E.type == 6) ? E.factor * YHS[IDX(1, E.cmt, p)] : 0.0;
            if (dF) v += (E.type == 6 ? E.pre : 1.0) * E.amt * dF[E.cmt * np + p];
            YHS[IDX(1, E.cmt, p)] = v;
          }
        }
        else if (E.type == 0) {
          int c = E.cmt;
          if (op->adjDfOff >= 0) { const double *dF = E.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] += E.amt * dF[c * np + p]; }
          if (op->adjDlagOff >= 0) { const double *dlag = lsAdjLagDual(E, Sg.t0, Sg.y0.data(), dlE, &fx0, &fp0);
            std::vector<double> g(nBase); lsAdjLagG(Sg.t0, &evXm[k * nBase], &evXp[k * nBase], g.data());
            for (int i = 0; i < nBase; ++i) for (int p = 0; p < np; ++p) YHS[IDX(1, i, p)] += g[i] * dlag[c * np + p] + (i == c ? E.amtFt * dlag[c * np + p] : 0.0); }
        }
      }
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
        double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx0[c * nBase + b] * YHS[IDX(1, b, p)];
        YHS[IDX(2, c, p)] = Sg.h0 * (jr + fp0[c * np + p]);
      }
      for (size_t n = Sg.stepBegin; n < Sg.stepEnd; ++n) {
        const lsAdjStep &st = LSs[n]; int nq = st.nq; double h = st.h, el1 = st.el[1];
        const double *fx, *fp; evalJ(st.tn, st.y.data(), &fx, &fp);
        // BRIDGE scaleh (segment-aware hPrevEnd)
        { double hPrevEnd = (n == Sg.stepBegin) ? Sg.h0 : LSs[n - 1].hNext;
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
        if (!lsConv) {
          // the corrector as executed: primal and tangent pass by pass (the recorded number of passes; the chord
          // passes through liblsoda's own P)
          if (st.chord) {
            const lsAdjP &Ps = LSp[st.pIdx];
            const double *fxP, *fpP; evalJ(Ps.t, Ps.y.data(), &fxP, &fpP);
            for (int a = 0; a < nBase; ++a) for (int b2 = 0; b2 < nBase; ++b2) P2[(size_t)a*nBase+b2] = (a==b2?1.0:0.0) - Ps.hl0*fxP[a*nBase+b2];
            luFactor(P2.data(), nBase, piv.data());
          }
          std::vector<double> yk(nBase), dyk((size_t)nBase * np), col(nBase);
          for (int c = 0; c < nBase; ++c) { acor[c] = 0.0; yk[c] = yhP[SX(1, c)]; }
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) { dac[(size_t)c*np+p] = 0.0; dyk[(size_t)c*np+p] = YHS[IDX(1,c,p)]; }
          for (int k = 0; k < st.nIt; ++k) {
            for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
            for (int c = 0; c < nBase; ++c) Aw[c] = yk[c];
            dydt(neqP, st.tn, Aw.data(), fEval.data());
            const double *fxk, *fpk; evalJ(st.tn, yk.data(), &fxk, &fpk);
            for (int p = 0; p < np; ++p) for (int a = 0; a < nBase; ++a) {
              double jr = 0; for (int b2 = 0; b2 < nBase; ++b2) jr += fxk[a*nBase+b2]*dyk[(size_t)b2*np+p];
              rhs[(size_t)a*np+p] = h*(jr + fpk[a*np+p]) - YHS[IDX(2,a,p)] - (st.chord ? dac[(size_t)a*np+p] : 0.0);
            }
            if (st.chord) {
              for (int c = 0; c < nBase; ++c) col[c] = h * fEval[c] - (yhP[SX(2, c)] + acor[c]);
              luSolve(P2.data(), nBase, piv.data(), col.data());
              for (int c = 0; c < nBase; ++c) acor[c] += col[c];
              for (int p = 0; p < np; ++p) { for (int a=0;a<nBase;++a) col[a]=rhs[(size_t)a*np+p]; luSolve(P2.data(), nBase, piv.data(), col.data()); for (int a=0;a<nBase;++a) dac[(size_t)a*np+p]+=col[a]; }
            } else {
              for (int c = 0; c < nBase; ++c) acor[c] = h * fEval[c] - yhP[SX(2, c)];
              for (size_t q2 = 0; q2 < (size_t)nBase * np; ++q2) dac[q2] = rhs[q2];
            }
            for (int c = 0; c < nBase; ++c) yk[c] = yhP[SX(1, c)] + el1 * acor[c];
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) dyk[(size_t)c*np+p] = YHS[IDX(1,c,p)] + el1 * dac[(size_t)c*np+p];
          }
        }
        { double mx = 0.0; for (size_t q2 = 0; q2 < (size_t)nBase * np; ++q2) mx = std::max(mx, fabs(dac[q2])); worstGrow = std::max(worstGrow, mx); }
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
            sensMax = std::max(sensMax, fabs(Sval));
          }
        }
      }
      // carry the state sensitivity to the next segment's start time (identity bolus)
      if (sg + 1 < LSg.size()) {
        const lsAdjStep &sl = LSs[Sg.stepEnd - 1];
        double sS = (LSg[sg + 1].t0 - sl.tn) / sl.hNext;
        for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
          double v = 0, sp = 1.0; for (int j = 0; j <= sl.nqNext; ++j) { v += sp * YHS[IDX(j + 1, c, p)]; sp *= sS; }
          Sin[(size_t)c * np + p] = v;
        }
      }
    }
    int nSwitch = 0, maxNq = 1;
    for (size_t n = 0; n < nStep; ++n) { if (n > 0 && LSs[n].meth != LSs[n-1].meth) ++nSwitch; maxNq = std::max(maxNq, LSs[n].nq); }
    REprintf("[lsadj] max|adjoint - discrete_forward_sens| = %.3e | primal_replay_err = %.3e | nStep=%zu nSeg=%zu maxOrder=%d methodSwitches=%d\n",
             worstSens, worstPrimal, nStep, LSg.size(), maxNq, nSwitch);
    {   // what liblsoda executed: steps by method and corrector kind, passes, the largest |h el1 J_ii| per kind
      int nA = 0, nBd = 0, nAc = 0, nBf = 0, it1 = 0, it2 = 0, it3 = 0; double xA = 0.0, xB = 0.0;
      for (size_t n = 0; n < nStep; ++n) {
        const lsAdjStep &st = LSs[n];
        const double *fxk, *fpk; evalJ(st.tn, st.y.data(), &fxk, &fpk);
        double xm = 0.0; for (int c = 0; c < nBase; ++c) xm = std::max(xm, fabs(st.h * st.el[1] * fxk[c * nBase + c]));
        if (st.meth == 1) { ++nA; if (st.chord) ++nAc; xA = std::max(xA, xm); } else { ++nBd; if (!st.chord) ++nBf; xB = std::max(xB, xm); }
        if (st.nIt <= 1) ++it1; else if (st.nIt == 2) ++it2; else ++it3;
      }
      REprintf("[lsadj] Adams steps %d (chord-flagged %d, max |h el1 J_ii| %.3g) BDF steps %d (functional-flagged %d, max %.3g) passes 1/2/3+: %d/%d/%d | max|sens| %.3e max|d acor| %.3e | P rebuilds %zu\n",
               nA, nAc, xA, nBd, nBf, xB, it1, it2, it3, sensMax, worstGrow, LSp.size());
    }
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

#undef calc_lhs
#endif // IN_PAR_SOLVE
