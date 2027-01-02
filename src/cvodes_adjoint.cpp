// CVODE adjoint-sensitivity driver (method="cvodesadj"): self-managed dense
// primal + plain-CVODE backward.  Fills rx__sens_<state>_BY_<param>__ cols.
//
// #included into par_solve.cpp (guarded by IN_PAR_SOLVE) so it sees calc_lhs /
// iniSubject / getSolve / handle_evid / the dydt globals.  Uses plain CVODE
// (CV_BDF) for both sweeps and manages the adjoint ourselves (CVODES native ASA
// assumes one continuous forward integration, which rxode2's dose/reset events
// corrupt, so only plain CVODE is vendored).
//
//   FORWARD  : plain CVODE driven like the other rxode2 solvers (cloned from
//              dop5.cpp), stepping CV_ONE_STEP to record a dense per-segment
//              primal history (t, y, f).  A new segment begins at every
//              dose/reset so interpolation never blurs a jump.
//   BACKWARD : for each (observation t_i, base state k) integrate d(lambda)/dt =
//              -F_X^T lambda, d(mu)/dt = -F_p^T lambda from t_i down to t_0,
//              evaluating F_X/F_p on the interpolated primal.  mu(t_0) =
//              dy_k(t_i)/dp lands in the rx__sens_<k>_BY_<p>__ slots.
//
// For plain bolus / constant-rate infusion / reset the adjoint dose jump is the
// identity, so backward integration through dose times is correct; only F_X/F_p
// change.  Modeled-F/alag dose-parameter jumps are a later addition.
#ifdef IN_PAR_SOLVE

#include <cvode/cvode.h>
#include <cvode/cvode_ls.h>
#include <nvector/nvector_serial.h>
#include <sunmatrix/sunmatrix_dense.h>
#include <sunlinsol/sunlinsol_dense.h>
#include "adjRecCtx.h"
#include "ddeArrivalJump.h"

// ---- dense per-segment primal history (cubic-Hermite interpolation) ----
struct cvHist {
  int nBase = 0;
  std::vector<double> t;            // all recorded times, non-decreasing
  std::vector<double> y;            // row-major: entry*nBase + k
  std::vector<double> f;            // dydt at each entry, row-major
  std::vector<int> segStart;        // index in t[] where each smooth segment starts
  std::vector<int> segCx;           // each segment's record-state snapshot (rxAdjRecCtx)
  void newSeg() { segCx.push_back(segCx.empty() ? 0 : segCx.back()); segStart.push_back((int)t.size()); }
  // the segment holding tq: at a dose time the later (post-jump) segment
  int segAt(double tq) const {
    int s = 0;
    for (int si = 0; si < (int)segStart.size(); ++si) {
      if (t[segStart[si]] <= tq + 1e-12) s = si; else break;
    }
    return s;
  }
  int cxAt(double tq) const { return segCx.empty() ? 0 : segCx[segAt(tq)]; }
  void push(double tt, const double *yy, const double *ff) {
    t.push_back(tt);
    for (int k = 0; k < nBase; ++k) { y.push_back(yy[k]); f.push_back(ff[k]); }
  }
  // Interpolate the primal at tq into out[nBase].  Segment-aware: at a dose time
  // the later (post-jump) segment wins, matching rxode2's "state is post-dose".
  void interp(double tq, double *out) const {
    int ns = (int)segStart.size();
    if (ns == 0) { for (int k = 0; k < nBase; ++k) out[k] = 0.0; return; }
    int s = segAt(tq);
    int lo = segStart[s];
    int hi = (s + 1 < ns) ? segStart[s + 1] : (int)t.size();   // [lo, hi)
    if (hi - lo <= 1 || tq <= t[lo]) { for (int k = 0; k < nBase; ++k) out[k] = y[lo * nBase + k]; return; }
    if (tq >= t[hi - 1]) { for (int k = 0; k < nBase; ++k) out[k] = y[(hi - 1) * nBase + k]; return; }
    int a = lo, b = hi - 1;
    while (b - a > 1) { int m = (a + b) / 2; if (t[m] <= tq) a = m; else b = m; }
    double t0 = t[a], t1 = t[a + 1], h = t1 - t0;
    if (h <= 0) { for (int k = 0; k < nBase; ++k) out[k] = y[a * nBase + k]; return; }
    double th = (tq - t0) / h;
    double h00 = (2 * th * th * th) - (3 * th * th) + 1;
    double h10 = (th * th * th) - (2 * th * th) + th;
    double h01 = (-2 * th * th * th) + (3 * th * th);
    double h11 = (th * th * th) - (th * th);
    for (int k = 0; k < nBase; ++k)
      out[k] = h00 * y[a * nBase + k] + h10 * h * f[a * nBase + k] +
               h01 * y[(a + 1) * nBase + k] + h11 * h * f[(a + 1) * nBase + k];
  }
};

// ---- backward costate history for the delay() anticipating term ----
// One degree-7 record per backward step: 8 equispaced CVodeGetDky nodes of
// lambda on [lo, hi].  Records are appended in decreasing time.
struct cvLamHist {
  int n = 0;
  std::vector<double> lo, hi, v;    // v: (record*8 + node)*n + k
  void clear() { lo.clear(); hi.clear(); v.clear(); }
  // lambda at s into out[n]; false when no record covers s.
  bool eval(double s, double *out) const {
    int nr = (int)lo.size();
    if (nr == 0 || s > hi[0] || s < lo[nr - 1]) return false;
    int a = 0, b = nr - 1;            // lo[] is decreasing
    while (a < b) { int m = (a + b) / 2; if (lo[m] <= s) b = m; else a = m + 1; }
    double h = hi[a] - lo[a];
    const double *r = &v[(size_t)a * 8 * n];
    if (h <= 0.0) { for (int k = 0; k < n; ++k) out[k] = r[k]; return true; }
    double x = 7.0 * (s - lo[a]) / h, w[8];
    for (int m = 0; m < 8; ++m) {
      double l = 1.0;
      for (int q = 0; q < 8; ++q) if (q != m) l *= (x - q) / (double)(m - q);
      w[m] = l;
    }
    for (int k = 0; k < n; ++k) {
      double acc = 0.0;
      for (int m = 0; m < 8; ++m) acc += w[m] * r[m * n + k];
      out[k] = acc;
    }
    return true;
  }
};

struct cvFwdUser {   // forward RHS user data
  int *neq; t_dydt dydt; int nBase, eff;
  std::vector<double> A, DADT;
  rx_solving_options_ind *ind = NULL; rx_solving_options *op = NULL;
  N_Vector dky = NULL;              // delay() history samples (NULL: none)
  std::vector<double> nodes;        // 8 x eff
};
// An infusion window (time-based) for the cvodesadj rate and F duals.  amt is
// F*amt; durMult is 1 (rate) or F*amt (dur); amtRaw is the dose before F.  A
// fixed-rate/duration window (fixed) carries only the dF dual, weighted by dfW: the
// raw rate over a fixed-dur window, the raw amount at a fixed-rate off boundary.
// offSeq/offY: the off record's seq and evY slot.  blk: offset of the window's
// dR/dtheta and dF/dtheta rows of cmt (np each), read where its dose read them.
// cut: a reset ended it, at a time that does not move with the parameters.
// dfW of a dur() window: its rate over F, kept for a cut one.
// fOn: a fixed window's F at its dose.
struct cvInfus { double tOn, tOff; int cmt; double R, amt, durMult, amtRaw; bool isDur;
                 int offSeq = 0, offY = -1; bool fixed = false; double dfW = 0.0; int key = -1; int blk = -1;
                 bool cut = false; double fOn = 1.0; };

// whether F is the window into cmt, of that kind, that start key `key` opened
static inline bool cvInfusKeyed(const cvInfus &F, int cmt, bool fixed, int key) {
  return key >= 0 && F.key == key && F.fixed == fixed && F.cmt == cmt;
}

// Index of the open window into cmt that a stop with start key `key` closes (see
// rk4sInfusionStartKey()): the window with that key, else the most recent open
// one of the same kind, or -1 (also when a reset already ended the keyed one).
static inline int cvInfusCloseIdx(const std::vector<cvInfus> &infus, int cmt, bool fixed, bool isDur, int key) {
  int last = -1;
  for (size_t w = infus.size(); w-- > 0;) {
    const cvInfus &F = infus[w];
    if (F.cut && cvInfusKeyed(F, cmt, fixed, key)) return -1;
    if (F.fixed != fixed || F.cmt != cmt || F.tOff != R_PosInf || (fixed && F.isDur != isDur)) continue;
    if (key >= 0 && F.key == key) return (int)w;
    if (last < 0) last = (int)w;
  }
  return last;
}

// the window that the record raw (of event ev) closes as the stop of a modeled infusion, or -1
static inline int cvInfusStopIdx(const std::vector<cvInfus> &infus, rx_solving_options_ind *ind, int ev, int raw,
                                 int nBase) {
  if (isObs(ev)) return -1;
  int wh, c, wh100, whI, wh0;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  if ((whI != EVIDF_MODEL_RATE_OFF && whI != EVIDF_MODEL_DUR_OFF) || c < 0 || c >= nBase) return -1;
  return cvInfusCloseIdx(infus, c, false, false, rk4sInfusionStartKey(ind, raw));
}

// A reset at t cancels the running infusions: their open windows end there.
static inline void cvInfusCut(std::vector<cvInfus> &infus, double t) {
  for (size_t w = 0; w < infus.size(); ++w)
    if (infus[w].tOff == R_PosInf) { infus[w].tOff = t; infus[w].cut = true; }
}

// The factor of dF/dtheta in the rate of a dur() or fixed-dur window: its rate over F.
static inline double cvInfusRateF(const cvInfus &F) {
  if (F.fixed || F.cut) return F.dfW;   // (a cut window's tOff is not its own end)
  return F.amtRaw / (F.tOff - F.tOn);
}

// a dose record the solve did not apply: cancelled, e.g. by a reset before its lagged time (log holds what it applied),
// or a phantom one, which only the dose history sees
static inline bool cvDoseUnapplied(int ev, const rxAdjLog &log, size_t nHit) {
  if (!isDose(ev) || ev == 3) return false;
  int wh, c, wh100, whI, wh0;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  if (wh0 == EVID0_PHANTOM && whI == EVIDF_NORMAL) return true;
  return log.hits.size() == nHit && wh0 != EVID0_OFF;
}

struct cvBwdUser {   // backward RHS user data
  const cvHist *hist; int cSub, nBase, np, eff, fxOff, fpOff, drateOff, dfOff;
  const std::vector<cvInfus> *infus;   // for the in-window forcing quadrature
  double tMid = 0.0;   // middle of the piece being integrated: which windows force it
  const double *infBlk = NULL;         // the windows' dR/dF rows (cvInfus::blk)
  rxAdjRecCtx *cx = NULL;              // on flags / dose history of each history segment
  std::vector<double> A, yq;
  double *lhs;
  // delay() anticipating term: -F_Xd(t+tau)^T lambda(t+tau) for each delay tau
  bool dde = false;
  int fxdOff = -1, tauOff = -1;
  std::vector<double> taus;         // distinct delays
  double ti = 0.0;                  // observation time of this sweep
  long int mxstep = 0;              // steps allowed per backward interval
  cvLamHist lam;
  std::vector<double> lamTop, lamS, ant;
};

// Rounding-level tolerance for comparing times near t.
static inline double cvB_teps(double t) { return 16.0 * DBL_EPSILON * (1.0 + fabs(t)); }

// lambda at s for the anticipating term: 0 past the observation, the sweep's
// starting costate at it, otherwise the recorded costate (nearest end if s
// falls just outside the records).
static void cvB_lamAt(cvBwdUser *u, double s, double *out) {
  int n = u->nBase;
  double eps = cvB_teps(u->ti);
  if (s > u->ti + eps) { for (int k = 0; k < n; ++k) out[k] = 0.0; return; }
  if (u->lam.eval(s, out)) return;
  int nr = (int)u->lam.lo.size();
  if (nr == 0 || s >= u->lam.hi[0]) { for (int k = 0; k < n; ++k) out[k] = u->lamTop[k]; return; }
  const double *r = &u->lam.v[((size_t)(nr - 1) * 8) * n];   // node 0 of the lowest record
  for (int k = 0; k < n; ++k) out[k] = r[k];
}

// Sum over the delays of F_Xd(t+tau)^T lambda(t+tau) into u->ant.
static void cvB_anticipate(cvBwdUser *u, double t) {
  int n = u->nBase;
  double *A = u->A.data(), *yq = u->yq.data(), *ls = u->lamS.data();
  for (int j = 0; j < n; ++j) u->ant[j] = 0.0;
  for (size_t d = 0; d < u->taus.size(); ++d) {
    double tau = u->taus[d], s = t + tau;
    if (s > u->ti + cvB_teps(u->ti)) continue;
    cvB_lamAt(u, s, ls);
    u->hist->interp(s, yq);
    for (int i = 0; i < u->eff; ++i) A[i] = 0.0;
    for (int i = 0; i < n; ++i) A[i] = yq[i];
    // an off receiving compartment has d/dt = 0 (its row is 0); a delayed source
    // is read from its history, whatever its flag at s
    int k = u->hist->cxAt(s);
    u->cx->apply(k);
    calc_lhs(u->cSub, s, A, u->lhs);
    const double *fxd = &u->lhs[u->fxdOff], *tl = &u->lhs[u->tauOff];
    for (int i = 0; i < n; ++i)
      for (int j = 0; j < n; ++j)
        if (!u->cx->off(k, i) && fabs(tl[i * n + j] - tau) <= 1e-12 * (1.0 + tau))
          u->ant[j] += fxd[i * n + j] * ls[i];
  }
}

// Forward RHS: advance the nBase base states (the rx__sens_* compartments have
// d/dt=0); dydt reads/writes the full eff-wide state.
static int cvB_fwd(sunrealtype t, N_Vector y, N_Vector yd, void *ud) {
  cvFwdUser *u = (cvFwdUser *)ud;
  double *A = u->A.data(), *D = u->DADT.data();
  for (int i = 0; i < u->eff; ++i) A[i] = 0.0;
  for (int i = 0; i < u->nBase; ++i) A[i] = NV_Ith_S(y, i);
  u->dydt(u->neq, t, A, D);
  for (int i = 0; i < u->nBase; ++i) NV_Ith_S(yd, i) = D[i];
  return 0;
}

// Infusion forcing: inside a window the RHS gains +R, so F_p[c] += dR/dtheta ->
// d(mu_p)/dt += -dR/dtheta * lambda_c.
// A window is on or off for a whole piece (cvB_bwdWin() stops at every window end), so it is read at the
// piece's middle: at an end's own time the piece outside the window must not see the forcing.
static void cvB_infusForcing(cvBwdUser *u, N_Vector B, N_Vector Bd) {
  int n = u->nBase, np = u->np;
  for (size_t w = 0; w < u->infus->size(); ++w) {
    const cvInfus &F = (*u->infus)[w];
    if (u->tMid < F.tOn || u->tMid > F.tOff) continue;
    double lc = NV_Ith_S(B, F.cmt);
    const double *blk = &u->infBlk[F.blk];   // read at the dose, not at t
    if (u->drateOff >= 0 && !F.fixed) {   // dR/dtheta = durMult * drate
      for (int p = 0; p < np; ++p) NV_Ith_S(Bd, n + p) += -F.durMult * blk[p] * lc;
    }
    // a dur() or fixed-dur rate also moves with a modeled F
    if (u->dfOff >= 0 && F.isDur && F.tOff < R_PosInf && F.tOff > F.tOn) {
      double dfm = cvInfusRateF(F);
      for (int p = 0; p < np; ++p) NV_Ith_S(Bd, n + p) += -dfm * blk[np + p] * lc;
    }
  }
}

// Backward augmented RHS: B = [lambda(nBase), mu(np)];
//   d(lambda)/dt = -F_X^T lambda,   d(mu)/dt = -F_p^T lambda.
static int cvB_bwd(sunrealtype t, N_Vector B, N_Vector Bd, void *ud) {
  cvBwdUser *u = (cvBwdUser *)ud;
  int n = u->nBase, np = u->np;
  double *A = u->A.data(), *yq = u->yq.data();
  if (u->dde) cvB_anticipate(u, (double)t);
  u->hist->interp((double)t, yq);
  for (int i = 0; i < u->eff; ++i) A[i] = 0.0;
  for (int i = 0; i < n; ++i) A[i] = yq[i];
  // the on flags and dose history this piece was integrated with; an off
  // compartment has d/dt = 0 and reads as 0: its rows and columns are zero
  int k = u->hist->cxAt((double)t);
  u->cx->apply(k);
  calc_lhs(u->cSub, t, A, u->lhs);
  u->cx->zeroOff(k, n, np, &u->lhs[u->fxOff], &u->lhs[u->fpOff]);
  const double *fx = &u->lhs[u->fxOff];
  const double *fp = &u->lhs[u->fpOff];
  for (int j = 0; j < n; ++j) {
    double s = 0.0;
    for (int i = 0; i < n; ++i) s += fx[i * n + j] * NV_Ith_S(B, i);
    NV_Ith_S(Bd, j) = u->dde ? -s - u->ant[j] : -s;
  }
  for (int p = 0; p < np; ++p) {
    double s = 0.0;
    for (int i = 0; i < n; ++i) s += fp[i * np + p] * NV_Ith_S(B, i);
    NV_Ith_S(Bd, n + p) = -s;
  }
  if (u->infus) cvB_infusForcing(u, B, Bd);
  return 0;
}

// f = dydt at (t, base states yp) into D (eff wide; may be u->DADT).
static void cvB_rhs(cvFwdUser *u, double t, const double *yp, double *D) {
  double *A = u->A.data();
  for (int i = 0; i < u->eff; ++i) A[i] = 0.0;
  for (int i = 0; i < u->nBase; ++i) A[i] = yp[i];
  u->dydt(u->neq, t, A, D);
}

// Record the current (t, base states) plus f=dydt into the history segment.
static void cvB_record(cvHist *hist, cvFwdUser *u, double t, const double *yp) {
  double *D = u->DADT.data();
  cvB_rhs(u, t, yp, D);
  hist->push(t, yp, D);
}

// Record the last forward step into the delay() history as a degree-7 record
// sampled with CVodeGetDky.
static void cvB_delayRecord(void *mem, cvFwdUser *u) {
  rx_solving_options_ind *ind = u->ind;
  if (!ind->delayHistOn) return;
  sunrealtype tn, hu;
  if (CVodeGetCurrentTime(mem, &tn) < 0 || CVodeGetLastStep(mem, &hu) < 0) return;
  const double *qp[8];
  for (int m = 0; m < 8; ++m) {
    double *q = &u->nodes[(size_t)m * u->eff];
    double tm = (m == 7) ? (double)tn : (double)tn - (double)hu + (double)hu * m / 7.0;
    CVodeGetDky(mem, (sunrealtype)tm, 0, u->dky);
    for (int k = 0; k < u->nBase; ++k) q[k] = NV_Ith_S(u->dky, k);
    qp[m] = q;
  }
  rxDelayHistPushNodes(ind, u->op, (double)tn - (double)hu, (double)hu, qp);
}

// Step the forward primal from the integrator's current time to xout using
// CV_ONE_STEP, recording each accepted step into the current history segment.
// A CVode failure or the step guard fails the subject, which postSolve() then
// replaces with NA.
static void cvB_step(void *mem, cvFwdUser *u, N_Vector y, double *yp,
                     double xout, rx_solving_options_ind *ind, cvHist *hist, int mxstep) {
  for (int k = 0; k < u->nBase; ++k) NV_Ith_S(y, k) = yp[k];
  CVodeSetStopTime(mem, (sunrealtype)xout);
  sunrealtype tcur = 0.0;
  // one step per call (to record the history), so CVODE's own step limit never
  // applies: cap the steps per output interval at maxsteps like the other solvers
  int guard = 0, maxit = mxstep > 0 ? mxstep : 10000000;
  bool retried = false;
  while (true) {
    int flag = CVode(mem, (sunrealtype)xout, y, &tcur, CV_ONE_STEP);
    if (flag < 0 && !retried && u->dky != NULL) {
      // a step from a delay breakpoint (a kink in the solution) fails on the
      // history from before it: restart there once
      sunrealtype tn;
      if (CVodeGetCurrentTime(mem, &tn) >= 0 && CVodeGetDky(mem, tn, 0, u->dky) >= 0) {
        for (int k = 0; k < u->nBase; ++k) NV_Ith_S(y, k) = NV_Ith_S(u->dky, k);
        if (CVodeReInit(mem, tn, y) >= 0 && CVodeSetStopTime(mem, (sunrealtype)xout) >= 0) {
          retried = true;
          continue;
        }
      }
    }
    if (flag < 0) { if (ind->rc[0] == 0) ind->rc[0] = -2019; rxSolverFail(ind); return; }
    retried = false;
    for (int k = 0; k < u->nBase; ++k) yp[k] = NV_Ith_S(y, k);
    if (u->dky != NULL) cvB_delayRecord(mem, u);
    cvB_record(hist, u, (double)tcur, yp);
    if (flag == CV_TSTOP_RETURN || tcur >= xout) break;
    if (++guard > maxit) { if (ind->rc[0] == 0) ind->rc[0] = -2019; rxSolverFail(ind); return; }
  }
}

// Integrate the backward system from tFrom down to tEnd.  For a delay() model
// step one at a time (the step is capped at the smallest delay), recording the
// costate for the anticipating term, and restart at each breakpoint in
// (tEnd, tFrom) (descending `bps`) where the anticipated costate jumps.
static int cvB_bwdTo(void *bmem, N_Vector B, N_Vector dkyB, cvBwdUser *u,
                     double tFrom, double tEnd, const std::vector<double> &bps) {
  sunrealtype tret;
  if (!u->dde) {
    CVodeSetStopTime(bmem, (sunrealtype)tEnd);
    return (CVode(bmem, (sunrealtype)tEnd, B, &tret, CV_NORMAL) < 0) ? -1 : 1;
  }
  int n = u->nBase;
  double tCur = tFrom;
  size_t b = 0;
  while (true) {
    while (b < bps.size() && bps[b] >= tCur - cvB_teps(tCur)) ++b;
    bool isBp = (b < bps.size() && bps[b] > tEnd + cvB_teps(tEnd));
    double tgt = isBp ? bps[b] : tEnd;
    CVodeSetStopTime(bmem, (sunrealtype)tgt);
    long int nstep = 0;
    while (true) {
      if (u->mxstep > 0 && ++nstep > u->mxstep) return -1;
      int flag = CVode(bmem, (sunrealtype)tgt, B, &tret, CV_ONE_STEP);
      if (flag < 0) return -1;
      sunrealtype tn, hu;
      if (CVodeGetCurrentTime(bmem, &tn) < 0 || CVodeGetLastStep(bmem, &hu) < 0) return -1;
      double lo = (double)tn, hi = (double)tn - (double)hu;
      if (hi < lo) std::swap(lo, hi);
      u->lam.lo.push_back(lo); u->lam.hi.push_back(hi);
      for (int m = 0; m < 8; ++m) {
        CVodeGetDky(bmem, (sunrealtype)(lo + (hi - lo) * m / 7.0), 0, dkyB);
        for (int k = 0; k < n; ++k) u->lam.v.push_back(NV_Ith_S(dkyB, k));
      }
      if (flag == CV_TSTOP_RETURN || (double)tret <= tgt) break;
    }
    tCur = tgt;
    if (!isBp) return 1;
    if (CVodeReInit(bmem, (sunrealtype)tgt, B) < 0) return -1;
    ++b;
  }
}

// cvB_bwdTo() from tFrom down to tEnd in pieces that end at the infusion windows' starts and stops: the forcing
// jumps there, so the solver restarts and no step reads it across an end.
static int cvB_bwdWin(void *bmem, N_Vector B, N_Vector dkyB, cvBwdUser *u,
                      double tFrom, double tEnd, const std::vector<double> &bps) {
  while (true) {
    double lo = tEnd;
    const double hi = tFrom - cvB_teps(tFrom);
    for (const cvInfus &F : *u->infus) {
      if (F.tOn < hi && F.tOn > lo + cvB_teps(lo)) lo = F.tOn;
      if (F.tOff < hi && F.tOff > lo + cvB_teps(lo)) lo = F.tOff;
    }
    u->tMid = 0.5 * (tFrom + lo);
    if (cvB_bwdTo(bmem, B, dkyB, u, tFrom, lo, bps) < 0) return -1;
    if (lo == tEnd) return 1;
    if (CVodeReInit(bmem, (sunrealtype)lo, B) < 0) return -1;
    tFrom = lo;
  }
}

// Solve one subject: forward primal + record history, then backward per (obs, k).
// The factor of a multiply just applied at t (among the events ev from n0 on), as the solve read it: with this record
// in the dose history.  fm: the right-hand side before a replace (factor 0) or multiply, times it (NULL: not kept)
template <class Ev> static void cvMultFactor(rx_solving_options_ind *ind, std::vector<Ev> &ev, size_t n0, double *fm,
                                             double t, double *y) {
  for (size_t e = n0; e < ev.size(); ++e) {
    Ev &E = ev[e];
    if (E.type != 5 && E.type != 6) continue;
    if (E.type == 6) E.factor = getAmt(ind, ind->id, E.cmt, E.raw, t, y);
    if (fm != NULL) fm[E.cmt] *= E.factor;
  }
}
// abs and cvodesadj reverse no jump of the eta tangents: refuse (and say so) a subject whose tangents move
static bool rxAdjTanRefused(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, int sensOff) {
  const char *why = rxAdjTanNone(op, ind);
  if (why != NULL) rk4sRefuse(op, ind, nBase, np, sensOff, why);
  return why != NULL;
}
// no backward sweep after a failed forward solve (0) or a refused subject (1); -1: sweep
static int rxCvAdjStop(int badSolve, rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np,
                       int sensOff, const char *why) {
  if (badSolve) return 0;
  if (why != NULL) { rk4sRefuse(op, ind, nBase, np, sensOff, why); return 1; }
  return rxAdjTanRefused(op, ind, nBase, np, sensOff) ? 1 : -1;
}
// The dlag block of a dose as the solve read its alag(): liblsodaadj's (lsoda_adjoint.cpp, included after this file)
static const double *lsLagBlock(rx_solving_options *op, rx_solving_options_ind *ind, int i, double *A);

// A dose record's alag() rows as the solve read alag() for it, and df()/dt where that is read: a covariate or t that
// f() reads where the record lands moves with the lag.  By raw record; liblsodaadj's rows (lsLagBlock(),
// lsAdjDoseAmtFt())
struct cvLagRows {
  rx_solve *rx; rx_solving_options_ind *ind;
  int nBase, np;
  std::vector<int> of;        // the record's rows start at v[of] (-1: none)
  std::vector<double> ft, A;
  rxAdjVec v;
  const char *why = NULL;     // why there is no df()/dt
  cvLagRows(rx_solve *rx_, rx_solving_options_ind *ind_, int nBase_, int np_) :
    rx(rx_), ind(ind_), nBase(nBase_), np(np_) {
    rxMemAssign(adjointSweep, of, ind->n_all_times, -1);
    rxMemAssign(adjointSweep, ft, ind->n_all_times, 0.0);
  }
  // the record at sorted position pos, of event ev, applied at t (state after it: y)
  void dose(int pos, int ev, double t, double *y) {
    if (rx->op->adjDlagOff < 0 || !isDose(ev)) return;
    int wh, c, wh100, whI, wh0;
    getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    if (c < 0 || c >= nBase || wh0 == EVID0_OFF) c = rk4sInfusionEventCmt(ev, nBase);
    if (c < 0 || c >= nBase) return;
    const int raw = ind->ix[pos];
    rxMemAssign(adjointSweep, A, rxEffNeq(ind, rx->op), 0.0);
    std::copy(y, y + nBase, A.begin());
    const double *l = lsLagBlock(rx->op, ind, pos, A.data()) + (size_t)c * np;
    of[raw] = (int)v.size();
    rxAdjResize(v, v.size() + np);
    std::copy(l, l + np, v.begin() + of[raw]);
  }
  // df()/dt of a bolus, replace or multiply record, read only where it has such a term: a record whose f() is not read
  // where it lands (a stop, an infusion read at its data time) is no reason to refuse
  template <class Ev> void atLand(const std::vector<Ev> &ev, size_t n0, int pos, int raw, double t, double *y) {
    for (size_t e = n0; e < ev.size(); ++e) {
      const Ev &E = ev[e];
      if (has(raw) && ((E.type == 0 && E.factor != 0.0) || ((E.type == 5 || E.type == 6) && E.raw != 0.0)))
        ft[raw] = lsAdjDoseAmtFt(rx, ind, pos, E.cmt, 1.0, t, y, &why);
    }
  }
  bool has(int raw) const { return raw >= 0 && of[raw] >= 0; }
  // the time the f() of a fixed-rate or fixed-duration window is read at: where a fixed duration lands, else the data
  // time
  double fTime(bool isDur, int raw, double t) const { return isDur && !rx->doseAtRecord ? t : getAllTimes(ind, raw); }
  // An infusion's dF rows along alag(): dF/dtheta + df/dt dlag/dtheta.  A fixed duration reads f() where it lands, any
  // other infusion at its data time, where only the dose times that f() reads (tafd(), ...) move
  void land(double *dF, bool isDur, int pos, int raw, int c, double t, double *y) {
    if (!has(raw)) return;
    double dt = 0.0;
    if (isDur && !rx->doseAtRecord) {
      dt = lsAdjDoseAmtFt(rx, ind, pos, c, 1.0, t, y, &why);
    } else {
      const double tRead = getAllTimes(ind, raw);
      rxMemAssign(adjointSweep, A, rxEffNeq(ind, rx->op), 0.0);
      std::copy(y, y + nBase, A.begin());
      const rxDoseReadAt rd(ind, pos);
      calc_lhs(ind->id, tRead, A.data(), ind->lhs);
      const double *r = rxAdjTimeF(rx->op, ind->lhs, c);
      const double *s = r == NULL ? NULL : rxAdjTimeSet(rx->op, r, false);
      if (s == NULL) return;
      dt = s[0];
      const char *w = rxAdjFTimeWhy(rx, ind, pos, c, tRead, A.data(), ind->lhs, &v[of[raw]], false);
      if (w != NULL) why = w;
    }
    for (int p = 0; p < np; ++p) dF[p] += dt * v[of[raw] + p];
  }
  bool sameRow(int a, int b) const {
    return has(a) == has(b) && (!has(a) || std::equal(&v[of[a]], &v[of[a]] + np, &v[of[b]]));
  }
  // a record whose landing time moves with alag() of c: mu += -dlag_c/dtheta * lambda^T (F(x+) - g'(x-) F(x-)),
  // g the record's state map, and where it lands amt*f(t), which moves too
  void term(N_Vector B, int raw, const double *g, int c, double amt) const {
    if (!has(raw)) return;
    double sc = -amt * ft[raw] * NV_Ith_S(B, c);
    for (int i = 0; i < nBase; ++i) sc += NV_Ith_S(B, i) * g[i];
    for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += -v[of[raw] + p] * sc;
  }
  // a rate that changes by dR into c at a lagged time: mu += -dR * dlag_c/dtheta * lambda_c
  void rate(N_Vector B, int raw, double dR, int c) const {
    if (!has(raw)) return;
    const double lc = NV_Ith_S(B, c);
    for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += -dR * v[of[raw] + p] * lc;
  }
  void row(int raw, double *out) const {
    for (int p = 0; p < np; ++p) out[p] = has(raw) ? v[of[raw] + p] : 0.0;
  }
};

static int cvodesAdjSolveSubject(rx_solve *rx, rx_solving_options *op,
                                 rx_solving_options_ind *ind, int *neq, int istate0,
                                 t_dydt c_dydt, t_update_inis u_inis, SUNContext sunctx) {
  int i;
  int istate = istate0;
  void *ctx = NULL;
  int localBadSolve = 0;
  int cSub = neq[1];
  int nBase = op->adjNbase, np = op->adjNp, sensOff = op->adjSensOff;
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  double atol = op->ATOL > 0 ? rxIndTol(ind, op->ATOL) : 1e-8, rtol = op->RTOL > 0 ? rxIndTol(ind, op->RTOL) : 1e-6;

  cvFwdUser fu;
  fu.neq = neq; fu.dydt = c_dydt; fu.nBase = nBase; fu.eff = eff;
  fu.A.assign(eff, 0.0); fu.DADT.assign(eff, 0.0);
  fu.ind = ind; fu.op = op;

  // delay() history, as in ind_dop0_dense()
  ind->delayHistOn = op->hasDelay;
  ind->delayHistN  = 0;
  ind->delayT0     = getAllTimes(ind, 0);
  ind->delayMinT   = R_PosInf;
  ind->delayMaxT   = 0.0;
  ind->delayWarmed = 0;

  cvHist hist; hist.nBase = nBase;

  double xp = getAllTimes(ind, 0);
  double t0 = xp;
  double xout;

  // ---- forward integrator (plain BDF, no ASA) ----
  N_Vector y = N_VNew_Serial(nBase, sunctx);
  { double *y0 = getSolve(0); for (int k = 0; k < nBase; ++k) NV_Ith_S(y, k) = y0[k]; }
  void *mem = CVodeCreate(CV_BDF, sunctx);
  int ok = (mem != NULL);
  if (ok && CVodeInit(mem, cvB_fwd, (sunrealtype)xp, y) < 0) ok = 0;
  if (ok && CVodeSStolerances(mem, rtol, atol) < 0) ok = 0;
  if (ok && CVodeSetUserData(mem, (void *)&fu) < 0) ok = 0;
  SUNMatrix Amat = ok ? SUNDenseMatrix(nBase, nBase, sunctx) : NULL;
  SUNLinearSolver LS = ok ? SUNLinSol_Dense(y, Amat, sunctx) : NULL;
  if (ok && (!Amat || !LS || CVodeSetLinearSolver(mem, LS, Amat) < 0)) ok = 0;
  if (ok) CVodeSetMaxNumSteps(mem, (long int)(op->mxstep > 0 ? op->mxstep : 50000));
  if (ok && ind->delayHistOn) {
    // one RHS evaluation so delay() learns the smallest delay, which caps the
    // step so every lookup lands in recorded history
    cvB_rhs(&fu, xp, getSolve(0), fu.DADT.data());
    ind->delayWarmed = 1;
    if (R_FINITE(ind->delayMinT)) CVodeSetMaxStep(mem, (sunrealtype)rxDelayStepCap(ind));
    fu.dky = N_VNew_Serial(nBase, sunctx);
    fu.nodes.assign((size_t)8 * eff, 0.0);
    if (fu.dky == NULL) ok = 0;
  }
  if (!ok) {
    if (LS) SUNLinSolFree(LS);
    if (Amat) SUNMatDestroy(Amat);
    if (mem) CVodeFree(&mem);
    if (fu.dky) N_VDestroy(fu.dky);
    N_VDestroy(y);
    return 0;
  }

  // seq: forward processing order, which orders records sharing a time.
  int seq = 0;
  std::vector<double> obsT; std::vector<int> obsIx, obsSeq;
  std::vector<double> resetT;   // evid-3 reset times (costate jump: lambda := 0)
  std::vector<int> resetSeq;
  // replace (type 5: lambda[c]:=0) / multiply (type 6: lambda[c]*=factor) events;
  // the backward sweep stops at each and applies the transpose costate jump.
  // seq: forward processing order; y: offset in evY of the primal just after
  // this event's own jump (-1: none), so same-time events see their own state;
  // an additive bolus (type 0, factor = raw amt) follows it with its
  // vector-field jump F(y+)-F(y-); raw: a rate() off boundary's dose before F,
  // or a replace's or multiply's value before F; pre: a multiply's y[cmt]-.
  // w: a type 7's window in infusRec.
  struct cvEvent { double t; int cmt; int type; double factor; int seq; int y; double raw; double pre; int w = -1;
    int rec = -1; };   // (its raw record)
  rxAdjVec evY;   // at most 2 nBase per record, all from the arena
  rxAdjReserve(evY, (size_t)2 * nBase * ind->n_all_times);
  std::vector<cvEvent> evJumps;
  // state jumps (bolus, replace, multiply) for the dose jump of a
  // parameter-dependent delay
  // lag: a dose whose modeled alag() also moves its arrival
  struct cvJump { double t; int cmt; double dy; int seq; bool lag; int rec; };
  std::vector<cvJump> jumpRec;
  bool recJumps = op->hasDelay && op->adjDtauOff >= 0;
  std::vector<double> yPre(nBase);
  int _infusOnCmt = -1, _infusOnRaw = -1; double _infusOnPre = 0.0;
  int _lagRateCmt = -1, _lagRateWhI = 0, _lagRateKey = -1, _lagRateRaw = -1; double _lagRatePre = 0.0;   // infusion start/stop
  double *yp;
  hist.newSeg();   // segment 0 begins at t0
  // The on flags and dose history each history segment was integrated with
  // (the backward evaluates the model with them); seqCx: the snapshot after
  // each record, by seq.
  rxAdjRecCtx cx;
  cx.init(ind, op);
  hist.segCx.back() = cx.snap();
  std::vector<int> seqCx(1, hist.segCx.back());
  // after a record: a change of the record state without a new history
  // segment opens one (a segment opened at this time takes the new state)
  auto cxSync = [&](double tNow, const double *ypNow) {
    int k = cx.snap();
    while ((int)seqCx.size() <= seq) seqCx.push_back(k);
    seqCx[seq] = k;
    if (hist.segCx.back() == k) return;
    int ss = hist.segStart.back(), nt = (int)hist.t.size();
    if (ss == nt) { hist.segCx.back() = k; return; }
    if (ss == nt - 1 && isSameTime(hist.t[ss], tNow)) {
      hist.segCx.back() = k;
      cvB_rhs(&fu, tNow, &hist.y[(size_t)ss * nBase], fu.DADT.data());
      std::copy(fu.DADT.begin(), fu.DADT.begin() + nBase, hist.f.begin() + (size_t)ss * nBase);
      return;
    }
    hist.newSeg(); hist.segCx.back() = k;
    cvB_record(&hist, &fu, tNow, ypNow);
  };
  // a compartment-off record is refused (a solve error, not a wrong adjoint)
  // when its compartment has a modeled lag time (a lagged dose that lands
  // while it is off switches it on at a moving time), or ends a running infusion whose
  // modeled rate, duration or bioavailability windows are not reconstructed
  // past it; offRefused: before the record is applied
  std::vector<cvInfus> infusRec;   // modeled-rate infusion windows (rate dual)
  // each window's dR/dtheta and dF/dtheta rows of its cmt, read at its dose's time,
  // newind and state (the forward solve reads rate()/dur()/f() there)
  rxAdjHeapVec infBlk;
  auto infusBlk = [&](cvInfus &W, double t, const double *yNow) {
    W.blk = (int)infBlk.size();
    rxAdjResize(infBlk, infBlk.size() + 2 * (size_t)np, 0.0);
    double *A = fu.A.data();
    for (int q = 0; q < eff; ++q) A[q] = 0.0;
    for (int q = 0; q < nBase; ++q) A[q] = yNow[q];
    calc_lhs(cSub, t, A, ind->lhs);
    double *b = &infBlk[W.blk];
    if (op->adjDrateOff >= 0) std::copy_n(rxAdjDrateRow(op, ind->lhs, nBase, np, W.cmt, W.isDur), np, b);
    if (op->adjDfOff >= 0) std::copy_n(&ind->lhs[op->adjDfOff + W.cmt * np], np, b + np);
  };
  auto offRefused = [&](int c, double t, const double *yNow) {
    bool running = ind->InfusionRate[c] != 0.0;
    for (size_t w = 0; !running && w < infusRec.size(); ++w)
      running = infusRec[w].cmt == c && infusRec[w].tOff == R_PosInf;
    return rxAdjOffRefused(op, ind, cSub, t, yNow, c, nBase, np, eff, running);
  };
  auto adjRecRefuse = [&]() {
    rxErrSetExt(ind, rxExtErrAdjRecord);
    if (ind->rc[0] == 0) ind->rc[0] = -2021;
    localBadSolve = 1;
#pragma omp atomic write
    op->badSolve = 1;
  };
  cvLagRows lag(rx, ind, nBase, np);
  // Record boluses only when F or the lag time depends on a sensitivity
  // parameter (a non-zero dF or dlag block); otherwise they add no dual.
  bool bolusDuals = false;
  if (op->adjDfOff >= 0 || op->adjDlagOff >= 0) {
    std::vector<double> _a(eff, 0.0);
    calc_lhs(cSub, t0, _a.data(), ind->lhs);
    for (int q = 0; q < nBase * np && !bolusDuals; ++q) {
      if (op->adjDfOff >= 0 && ind->lhs[op->adjDfOff + q] != 0.0) bolusDuals = true;
      if (op->adjDlagOff >= 0 && ind->lhs[op->adjDlagOff + q] != 0.0) bolusDuals = true;
    }
  }

  // which doses the solve applies, as the other adjoints have it
  rxAdjLog applied;
  const rxAdjLog::On logOn(applied, ind);

  // ================= forward primal loop (cloned from dop5.cpp) =================
  for (i = 0; i < ind->n_all_times; i++) {
    ind->idx = i;
    ind->linSS = 0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    _growSolveIfNeeded(ind, op, i, 1);
    yp = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    int didEvent = 0;

    if (getEvid(ind, ind->ix[i]) != 3 && !isSameTime(xout, xp)) {
      if (ind->err) {
        ind->rc[0] = -1000;
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx)) {
          if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
            preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
            if (neqOde > 0) cvB_step(mem, &fu, y, yp, ind->extraDoseNewXout, ind, &hist, op->mxstep);
            copyLinCmt(neq, ind, op, yp);
            const char *err_msg = "cvodesadj failed";
            postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 10, true, ind, op, rx);
            if (*(ind->rc) < 0) localBadSolve = 1;
            xp = ind->extraDoseNewXout;
          }
          if (!localBadSolve) {
            int idx = ind->idx;
            int ixds = ind->ixds;
            int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1 - trueIdx;
            if (recJumps) std::copy(yp, yp + nBase, yPre.begin());
            int _xWh, _xCmt, _xWh100, _xWhI, _xWh0;
            getWh(ind->extraDoseEvid[trueIdx], &_xWh, &_xCmt, &_xWh100, &_xWhI, &_xWh0);
            bool _xOff = _xWh0 == EVID0_OFF && _xCmt >= 0 && _xCmt < nBase;   // a pushed compartment-off record
            if (_xOff && offRefused(_xCmt, ind->extraDoseNewXout, yp)) adjRecRefuse();
            handle_evid(ind->extraDoseEvid[trueIdx], neq[0],
                        ind->BadDose, ind->InfusionRate, ind->dose, yp, xout, neq[1], ind);
            ++seq;
            if (_xOff) evJumps.push_back({ind->extraDoseNewXout, _xCmt, 11, 0.0, seq, -1, 0.0, 0.0});
            if (recJumps) {
              for (int c = 0; c < nBase; ++c)
                if (yp[c] != yPre[c]) jumpRec.push_back({ind->extraDoseNewXout, c, yp[c] - yPre[c], seq, false, -1});
            }
            istate = 1;
            ind->ixds = ixds;
            ind->idx = idx;
            ind->idxExtra++;
            // state/rate jumped -> resume the forward from here and start a new
            // history segment.
            for (int k = 0; k < nBase; ++k) NV_Ith_S(y, k) = yp[k];
            CVodeReInit(mem, (sunrealtype)ind->extraDoseNewXout, y);
            hist.newSeg(); cvB_record(&hist, &fu, ind->extraDoseNewXout, yp);
            cxSync(ind->extraDoseNewXout, yp);
            didEvent = 0;
            xp = ind->extraDoseNewXout;
          }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          if (neqOde > 0) cvB_step(mem, &fu, y, yp, xout, ind, &hist, op->mxstep);
          copyLinCmt(neq, ind, op, yp);
          const char *err_msg = "cvodesadj failed";
          postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 10, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    if (!localBadSolve) {
      ind->idx = i;
      ++seq;
      const size_t _ev0 = evJumps.size(), _in0 = infusRec.size(), _hit0 = applied.hits.size();
      int _yOff = -1;   // evY slot to fill with this record's post-jump primal
      int _dfOff = -1;  // evY slot for an alag bolus's F(y+)-F(y-)
      double _tEv = xout;
      const int _iRec = i, _raw0 = ind->ix[i];   // (handleEvid1() may move i)
      int _evNow = getEvid(ind, ind->ix[i]);
      if (recJumps) std::copy(yp, yp + nBase, yPre.begin());
      // Record replace/multiply state jumps for the backward transpose jump.
      { int _ev = _evNow;
        if (op->adjDlagOff >= 0 || op->adjDfOff >= 0) {
          _lagRateCmt = rk4sInfusionEventCmt(_ev, nBase);
          if (_lagRateCmt >= 0) {
            int _wh, _c, _wh100, _wh0; getWh(_ev, &_wh, &_c, &_wh100, &_lagRateWhI, &_wh0);
            _lagRatePre = ind->InfusionRate[_lagRateCmt];
            _lagRateKey = rk4sInfusionStartKey(ind, ind->ix[i]);
            _lagRateRaw = ind->ix[i];
          }
        }
        if (isDose(_ev)) {
          int _wh, _cmt, _wh100, _whI, _wh0;
          getWh(_ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_cmt >= 0 && _cmt < nBase) {
            if (_wh0 == EVID0_OFF) {
              // compartment off: y_c := its initial value, a constant -> lambda_c := 0
              if (offRefused(_cmt, xout, yp)) adjRecRefuse();
              evJumps.push_back({xout, _cmt, 11, 0.0, seq, -1, 0.0, 0.0});
            } else if (_whI == EVIDF_REPLACE || _whI == EVIDF_MULT) {
              // the value F*raw: its f() term needs dF at the post-event primal
              double _raw = getDoseIndex(ind, ind->idx);
              if (op->adjDfOff >= 0 || op->adjDlagOff >= 0) {
                _yOff = (int)evY.size();
                rxAdjResize(evY, evY.size() + (op->adjDlagOff >= 0 ? 2 : 1) * nBase);
              }
              if (op->adjDlagOff >= 0) {   // g'(x-) F(x-): the replaced row 0, the multiplied row times a
                _dfOff = _yOff + nBase;
                cvB_rhs(&fu, xout, yp, fu.DADT.data());
                std::copy(fu.DADT.begin(), fu.DADT.begin() + nBase, evY.begin() + _dfOff);
              }
              evJumps.push_back({xout, _cmt, _whI == EVIDF_MULT ? 6 : 5, 0.0, seq, _yOff, _raw, yp[_cmt], -1,
                                 ind->ix[i]});
            } else if (_whI == 0 && _wh0 != EVID0_PHANTOM && bolusDuals) {   // a phantom dose is not applied
              // additive bolus: record the (lagged) dose time and raw amount so the
              // backward can add the modeled-F dual mu += amt*dF/dtheta*lambda_c and
              // the alag transversality mu += -dlag_c/dtheta*(lambda^T (F(y+)-F(y-))).
              _yOff = (int)evY.size(); _dfOff = _yOff + nBase;
              rxAdjResize(evY, evY.size() + 2 * nBase);
              cvB_rhs(&fu, xout, yp, fu.DADT.data());   // F(y-), differenced below
              std::copy(fu.DADT.begin(), fu.DADT.begin() + nBase, evY.begin() + _dfOff);
              evJumps.push_back({xout, _cmt, 0, getDose(ind, ind->ix[i]), seq, _yOff, 0.0, 0.0, -1, ind->ix[i]});
            } else if ((_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) && op->adjDrateOff >= 0) {
              // F*amt (amt, and durMult for dur()) is re-read with R after handleEvid1;
              // a copy over its source's window keeps this read of its own f()
              double _raw = getDose(ind, ind->ix[i]);
              double _amt = getAmt(ind, ind->id, _cmt, _raw, xout, yp);
              infusRec.push_back({xout, R_PosInf, _cmt, 0.0, _amt,
                                  (_whI == EVIDF_MODEL_DUR_ON) ? _amt : 1.0, _raw,
                                  _whI == EVIDF_MODEL_DUR_ON, 0, -1});
              infusRec.back().key = rk4sInfusionStartKey(ind, ind->ix[i]);
              _infusOnCmt = _cmt; _infusOnRaw = ind->ix[i];   // R captured after handleEvid1
              _infusOnPre = ind->InfusionRate[_cmt];
            }
          }
        } }
      if (getEvid(ind, ind->ix[i]) == 3) {
        // A reset wipes the state to its initial conditions, so dPhi/dy = 0
        // and the backward costate zeroes here.  Record before handleEvid3 mutates
        // xout.
        resetT.push_back(xout); resetSeq.push_back(seq);
        cvInfusCut(infusRec, xout);
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(istate), u_inis);
        didEvent = 1;
      } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
        handleSSDelay(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                      xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        istate = 1;
        xp = xout;
        didEvent = 1;
      }
      const bool _unapplied = cvDoseUnapplied(_evNow, applied, _hit0);
      if (_unapplied) {   // no term of it
        evJumps.erase(evJumps.begin() + _ev0, evJumps.end()); infusRec.erase(infusRec.begin() + _in0, infusRec.end());
        _infusOnCmt = -1; _lagRateCmt = -1;
      }
      // state jumps of a dose (not a steady state, which rebuilds the history)
      if (recJumps && didEvent && isCmtDose(_evNow) && !rxDelayIsSSDose(ind)) {
        int _wh, _cmt, _wh100, _whI, _wh0;
        getWh(_evNow, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        for (int c = 0; c < nBase; ++c)
          if (yp[c] != yPre[c])
            jumpRec.push_back({_tEv, c, yp[c] - yPre[c], seq,
                               !_rxIsInfusionFlg(_whI) && c == _cmt && op->adjDlagOff >= 0, _raw0});
      }
      // a modeled stop closes its window only once the solve applied it: a cancelled one would close a later window
      const int _wStop = _unapplied || op->adjDrateOff < 0 ? -1 : cvInfusStopIdx(infusRec, ind, _evNow, _raw0, nBase);
      if (_wStop >= 0) {
        infusRec[_wStop].tOff = xout; infusRec[_wStop].offSeq = seq;
        infusRec[_wStop].offY = _yOff = (int)evY.size(); rxAdjResize(evY, evY.size() + nBase);
      }
      cvMultFactor(ind, evJumps, _ev0, _dfOff < 0 ? NULL : &evY[_dfOff], xout, yp);
      lag.dose(_iRec, _evNow, xout, yp);
      lag.atLand(evJumps, _ev0, _iRec, _raw0, xout, yp);
      // Capture the modeled infusion rate R now that handleEvid1 has set it.
      if (_infusOnCmt >= 0 && !infusRec.empty()) {
        // this window's own rate: the increment, since an overlapping window
        // into the same cmt already contributes to InfusionRate
        cvInfus &W = infusRec.back();
        W.R = ind->InfusionRate[_infusOnCmt] - _infusOnPre;
        // F*amt as updateRate()/updateDur() read it, with this dose in the dose history
        if (_infusOnRaw >= 0 && !rxIiFOnly(getIi(ind, _infusOnRaw))) {
          W.amt = getModeledInfusionAmt(ind, _infusOnRaw, _infusOnCmt, yp);
          if (W.isDur) W.durMult = W.amt;
        }
        // dR/dF rows as rate()/dur() and f() were read: with the dose in the dose history, at its data time
        const double _tOn = getAllTimes(ind, _infusOnRaw);
        {
          const rxDoseReadAt rd(ind, _iRec);
          if (W.isDur) W.dfW = W.amtRaw / getDur(ind, ind->id, _infusOnCmt, 1.0, _tOn, yp);
          infusBlk(W, _tOn, yp);
        }
        lag.land(&infBlk[W.blk + np], false, _iRec, _raw0, _infusOnCmt, _tOn, yp);
        _infusOnCmt = -1;
      }
      if (_lagRateCmt >= 0) {   // type 9: the rate into cmt changes by factor at a lagged time
        double _dR = ind->InfusionRate[_lagRateCmt] - _lagRatePre;
        if (_dR != 0.0 && op->adjDlagOff >= 0) {
          if (_yOff < 0) { _yOff = (int)evY.size(); rxAdjResize(evY, evY.size() + nBase); }
          evJumps.push_back({xout, _lagRateCmt, 9, _dR, seq, _yOff, 0.0, 0.0, -1, _lagRateRaw});
        }
        // (with f() = 0 the rate of a fixed duration does not change, and its window still carries dF)
        if (op->adjDfOff >= 0 && (_lagRateWhI == EVIDF_INF_RATE || _lagRateWhI == EVIDF_INF_DUR)) {
          // fixed rate/dur: F scales a fixed-dur rate and stretches a fixed-rate window
          bool _isDur = (_lagRateWhI == EVIDF_INF_DUR);
          const double _tF = lag.fTime(_isDur, _lagRateRaw, xout);
          if (getDose(ind, _lagRateRaw) > 0.0) {   // the start (the stop record has the rate negated)
            double _f;
            { const rxDoseReadAt rd(ind, _iRec); _f = getAmt(ind, ind->id, _lagRateCmt, 1.0, _tF, yp); }
            cvInfus _w = {xout, R_PosInf, _lagRateCmt, _dR, 0.0, 0.0, 0.0, _isDur};
            _w.fixed = true; _w.dfW = _isDur ? getDose(ind, _lagRateRaw) : 0.0; _w.key = _lagRateKey; _w.fOn = _f;   // dfW: the raw rate
            { const rxDoseReadAt rd(ind, _iRec); infusBlk(_w, _tF, yp); }
            lag.land(&infBlk[_w.blk + np], _isDur, _iRec, _raw0, _lagRateCmt, xout, yp);
            infusRec.push_back(_w);
          } else {
            int _wi = cvInfusCloseIdx(infusRec, _lagRateCmt, true, _isDur, _lagRateKey);
            // no window to close: the stop came first (alag() read with other covariates), which is not reversed
            if (_wi < 0 && _dR != 0.0 && op->adjDlagOff >= 0)
              lag.why = "the infusions the reversal knows do not add up to the infusion rates of the solve";
            if (_wi >= 0) {
              cvInfus &F = infusRec[_wi];
              F.tOff = xout; F.offSeq = seq;
              if (_yOff < 0) { _yOff = (int)evY.size(); rxAdjResize(evY, evY.size() + nBase); }
              F.offY = _yOff;
              // F stretches the window's data-time length (handleInfusionItem()): t_off moves by it times dF
              if (!_isDur) {
                double _d0 = rk4sFOnlyD0(ind, _lagRateRaw);
                F.dfW = -_dR * (_d0 > 0.0 ? _d0 : (xout - F.tOn) / F.fOn);   // fOn: the F of the window's dose
              }
            }
          }
        }
        _lagRateCmt = -1;
      }
      // Resume the forward from the (possibly jumped) state and open a new segment.
      if (_yOff >= 0) std::copy(yp, yp + nBase, evY.begin() + _yOff);
      if (_dfOff >= 0) {
        cvB_rhs(&fu, xout, yp, fu.DADT.data());
        for (int k = 0; k < nBase; ++k) evY[_dfOff + k] = fu.DADT[k] - evY[_dfOff + k];
      }
      if (didEvent) {
        for (int k = 0; k < nBase; ++k) NV_Ith_S(y, k) = yp[k];
        CVodeReInit(mem, (sunrealtype)xout, y);
        hist.newSeg(); cvB_record(&hist, &fu, xout, yp);
      }
      cxSync(xout, yp);
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (!didEvent && rxModelHistRec) {
        // a d/dt() reading lag()/diff()/... steps here, once updateSolve() has
        // moved the lag on
        for (int k = 0; k < nBase; ++k) NV_Ith_S(y, k) = yp[k];
        CVodeReInit(mem, (sunrealtype)xout, y);
        hist.newSeg(); cvB_record(&hist, &fu, xout, yp);
      }
      if (isObs(getEvid(ind, ind->ix[i]))) { obsT.push_back(xout); obsIx.push_back(i); obsSeq.push_back(seq); }
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }

  if (LS) SUNLinSolFree(LS);
  if (Amat) SUNMatDestroy(Amat);
  if (mem) CVodeFree(&mem);
  if (fu.dky) N_VDestroy(fu.dky);
  N_VDestroy(y);

  // ================= backward sweep -> rx__sens_* output slots =================
  const int stop = rxCvAdjStop(localBadSolve, op, ind, nBase, np, sensOff, lag.why);
  if (stop >= 0) return stop;
  int nAug = nBase + np;
  cvBwdUser bu;
  bu.hist = &hist; bu.cSub = cSub; bu.nBase = nBase; bu.np = np; bu.eff = eff;
  bu.fxOff = op->adjFxOff; bu.fpOff = op->adjFpOff; bu.lhs = ind->lhs;
  bu.drateOff = op->adjDrateOff; bu.dfOff = op->adjDfOff; bu.infus = &infusRec; bu.cx = &cx;
  bu.infBlk = infBlk.data();
  // an event's terms read the model with the record state just after it
  auto cxEv = [&](const cvEvent &ev) {
    cx.apply(ev.seq >= 0 && ev.seq < (int)seqCx.size() ? seqCx[ev.seq] : hist.cxAt(ev.t));
  };
  auto lhsAt = [&](const cvEvent &ev, double t, double *A) {   // the blocks of the modifiers, for its record
    const rxDoseReadAt rd(ind, getSortedPosition(ind, ev.rec));
    calc_lhs(cSub, t, A, ind->lhs);
  };
  bu.A.assign(eff, 0.0); bu.yq.assign(nBase, 0.0);
  // Off-boundary transversality events (type 7): stop at each infusion off-time.
  for (size_t w = 0; w < infusRec.size(); ++w) {
    const cvInfus &F = infusRec[w];
    if (F.tOff == R_PosInf || F.cut || F.R == 0.0 || (F.fixed && F.isDur)) continue;
    evJumps.push_back({F.tOff, F.cmt, 7, F.fixed ? 0.0 : -(F.amt / F.R) * F.durMult,
                       F.offSeq, F.offY, F.fixed ? F.dfW : (F.isDur ? 0.0 : F.amtRaw), 0.0, (int)w});
  }

  N_Vector B = N_VNew_Serial(nAug, sunctx);
  void *bmem = CVodeCreate(CV_BDF, sunctx);
  int bok = (bmem != NULL);
  if (bok && CVodeInit(bmem, cvB_bwd, (sunrealtype)t0, B) < 0) bok = 0;  // re-init per solve below
  if (bok && CVodeSStolerances(bmem, rtol, atol) < 0) bok = 0;
  if (bok && CVodeSetUserData(bmem, (void *)&bu) < 0) bok = 0;
  SUNMatrix BM = bok ? SUNDenseMatrix(nAug, nAug, sunctx) : NULL;
  SUNLinearSolver BLS = bok ? SUNLinSol_Dense(B, BM, sunctx) : NULL;
  if (bok && (!BM || !BLS || CVodeSetLinearSolver(bmem, BLS, BM) < 0)) bok = 0;
  if (bok) CVodeSetMaxNumSteps(bmem, (long int)(op->mxstep > 0 ? op->mxstep : 50000));
  // delay(): the distinct delays (constant per subject) for the anticipating
  // term; the backward step is capped at the smallest so lambda(t+tau) is
  // already recorded.
  N_Vector dkyB = NULL;
  std::vector<double> tau0;         // delay matrix (i*nBase+j), 0: none
  if (bok && op->hasDelay && op->adjFxdOff >= 0 && op->adjTauOff >= 0) {
    // delays depend on parameters only; any state will do
    double *A = bu.A.data(), *y0 = getSolve(0);
    for (int q = 0; q < eff; ++q) A[q] = 0.0;
    for (int q = 0; q < nBase; ++q) A[q] = y0[q];
    calc_lhs(cSub, t0, A, ind->lhs);
    tau0.assign(ind->lhs + op->adjTauOff, ind->lhs + op->adjTauOff + nBase * nBase);
    for (size_t q = 0; q < tau0.size(); ++q) {
      double tq = tau0[q];
      if (!(tq > 0.0)) continue;
      bool seen = false;
      for (size_t d = 0; d < bu.taus.size(); ++d)
        if (fabs(bu.taus[d] - tq) <= 1e-12 * (1.0 + tq)) seen = true;
      if (!seen) bu.taus.push_back(tq);
    }
    if (!bu.taus.empty()) {
      bu.dde = true;
      bu.fxdOff = op->adjFxdOff; bu.tauOff = op->adjTauOff;
      bu.mxstep = (long int)(op->mxstep > 0 ? op->mxstep : 50000);
      bu.lam.n = nBase;
      bu.lamTop.assign(nBase, 0.0); bu.lamS.assign(nBase, 0.0); bu.ant.assign(nBase, 0.0);
      CVodeSetMaxStep(bmem, (sunrealtype)*std::min_element(bu.taus.begin(), bu.taus.end()));
      dkyB = N_VNew_Serial(nAug, sunctx);
      if (dkyB == NULL) bok = 0;
    }
  }

  rxAdjVec dx0V;                                    // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  // The backward from observation oi for nk starting costates: seedOf(k, lam) fills the costate of the
  // observed state (e_k, or a seed callback's covector), put(k, g) takes its gradient (np).  false: the
  // backward failed.
  auto obsSweep = [&](int oi, int nk, auto &&seedOf, auto &&put) -> bool {
    double ti = obsT[oi]; int si = obsSeq[oi];
    std::vector<double> seedV(nBase), gV(np);
    // A reset processed before the observation zeroes the costate (dy_k(ti)/dp
    // depends only on the post-reset window), so the sweep only needs to reach
    // the most recent such reset; below tReset the costate is 0 and mu is frozen.
    double tStop = t0; int stopSeq = 0, nReset = 0;   // nReset: that reset's number (0: the start)
    for (size_t r = 0; r < resetT.size(); ++r) if (resetSeq[r] < si) nReset = (int)r + 1;
    const double *dx0R = rk4sIniBlock(dx0P, nReset, nBase, np);
    for (size_t r = 0; r < resetT.size(); ++r)
      if (resetSeq[r] < si && resetSeq[r] > stopSeq) {
        tStop = resetT[r]; stopSeq = resetSeq[r];
      }
    // events processed between the reset and the observation (at either end's
    // time too), in reverse processing order: the backward stops at each and
    // applies the transpose costate jump.
    std::vector<int> segEv;
    for (size_t e = 0; e < evJumps.size(); ++e)
      if (evJumps[e].seq < si && evJumps[e].seq > stopSeq)
        segEv.push_back((int)e);
    gfx::timsort(segEv.begin(), segEv.end(),
                 [&](int a, int b) { return evJumps[a].seq > evJumps[b].seq; });
    // delay() breakpoints: the anticipated costate jumps where t + tau reaches
    // the observation or a replace/multiply costate jump.
    std::vector<double> bps;
    if (bu.dde) {
      for (size_t d = 0; d < bu.taus.size(); ++d) {
        bps.push_back(ti - bu.taus[d]);
        for (size_t s = 0; s < segEv.size(); ++s) {
          int ty = evJumps[segEv[s]].type;
          if (ty == 5 || ty == 6 || ty == 11) bps.push_back(evJumps[segEv[s]].t - bu.taus[d]);
        }
      }
      std::vector<double> keep;
      for (size_t q = 0; q < bps.size(); ++q)
        if (bps[q] > tStop && bps[q] < ti) keep.push_back(bps[q]);
      std::sort(keep.begin(), keep.end(), std::greater<double>());
      keep.erase(std::unique(keep.begin(), keep.end(),
                             [](double a, double b) { return fabs(a - b) <= cvB_teps(a); }),
                 keep.end());
      bps.swap(keep);
      bu.ti = ti;
    }
    for (int k = 0; bok && k < nk; ++k) {
      seedOf(k, seedV.data());
      for (int j = 0; j < nBase; ++j) NV_Ith_S(B, j) = seedV[j];
      for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) = 0.0;
      if (bu.dde) {
        bu.lam.clear();
        for (int j = 0; j < nBase; ++j) bu.lamTop[j] = seedV[j];
      }
      if (CVodeReInit(bmem, (sunrealtype)ti, B) < 0) { bok = 0; break; }
      // integrate ti -> each event (applying its costate jump) -> tStop; mu (the
      // quadrature) is a component of B, so it carries across the reinits.
      double tCur = ti;
      for (size_t s = 0; s < segEv.size() && bok; ++s) {
        double te = evJumps[segEv[s]].t;
        if (!isSameTime(te, tCur)) {   // events sharing a time jump in turn, without integrating
          if (cvB_bwdWin(bmem, B, dkyB, &bu, tCur, te, bps) < 0) { bok = 0; break; }
          tCur = te;
        }
        int c = evJumps[segEv[s]].cmt; int ty = evJumps[segEv[s]].type;
        cxEv(evJumps[segEv[s]]);
        if (ty == 11) {                                                // compartment off
          NV_Ith_S(B, c) = 0.0;
        } else if (ty == 5 || ty == 6) {                                      // replace, multiply
          // value v = F*raw: mu += lambda_c * dv/dtheta (raw*dF/dtheta, times
          // y_c- for a multiply), then lambda_c := 0 or *= F*raw
          const cvEvent &ev = evJumps[segEv[s]];
          if ((op->adjDfOff >= 0 || op->adjDlagOff >= 0) && ev.y >= 0) {
            double *yq = bu.yq.data(), *A = bu.A.data();
            std::copy(evY.begin() + ev.y, evY.begin() + ev.y + nBase, yq);
            for (int ii = 0; ii < eff; ++ii) A[ii] = 0.0;
            for (int ii = 0; ii < nBase; ++ii) A[ii] = yq[ii];
            lhsAt(ev, (double)te, A);
            if (op->adjDfOff >= 0) {
              const double *dFp = &ind->lhs[op->adjDfOff];
              double sc = (ty == 6 ? ev.pre : 1.0) * ev.raw * NV_Ith_S(B, c);
              for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += sc * dFp[c * np + p];
            }
            if (op->adjDlagOff >= 0) lag.term(B, ev.rec, &evY[ev.y + nBase], c, (ty == 6 ? ev.pre : 1.0) * ev.raw);
          }
          if (ty == 5) NV_Ith_S(B, c) = 0.0;
          else NV_Ith_S(B, c) *= ev.factor;
        } else if (ty == 0) {                                            // additive bolus duals
          // dF/dtheta and dlag at the primal just after this dose; lambda
          // unchanged (dPhi/dy=I).  factor = raw amt.
          double *yq = bu.yq.data(), *A = bu.A.data();
          const cvEvent &ev = evJumps[segEv[s]];
          if (ev.y >= 0) std::copy(evY.begin() + ev.y, evY.begin() + ev.y + nBase, yq);
          else hist.interp((double)te, yq);
          for (int ii = 0; ii < eff; ++ii) A[ii] = 0.0;
          for (int ii = 0; ii < nBase; ++ii) A[ii] = yq[ii];
          lhsAt(ev, (double)te, A);
          if (op->adjDfOff >= 0) {                                     // mu += amt*dF/dtheta*lambda_c
            const double *dFp = &ind->lhs[op->adjDfOff];
            double lc = NV_Ith_S(B, c);
            for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += ev.factor * dFp[c * np + p] * lc;
          }
          if (op->adjDlagOff >= 0) lag.term(B, ev.rec, &evY[ev.y + nBase], c, ev.factor);
        } else if (ty == 9) {                                          // lagged rate change
          lag.rate(B, evJumps[segEv[s]].rec, evJumps[segEv[s]].factor, c);
        } else {                                                       // ty==7: infusion off-boundary
          // mu += -(F*amt/R)*durMult * dR/dtheta * lambda_c(t_off) (factor), plus
          // amtRaw*dF/dtheta*lambda_c for rate(), whose t_off = t_on + F*amt/R (raw);
          // both blocks as the window's dose read them.
          const cvEvent &ev = evJumps[segEv[s]];
          const double *blk = &infBlk[infusRec[ev.w].blk];
          double fac = ev.factor, lc = NV_Ith_S(B, c);
          if (op->adjDrateOff >= 0 && fac != 0.0) {
            for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += fac * blk[p] * lc;
          }
          if (op->adjDfOff >= 0 && ev.raw != 0.0) {
            for (int p = 0; p < np; ++p) NV_Ith_S(B, nBase + p) += ev.raw * blk[np + p] * lc;
          }
        }
        if (CVodeReInit(bmem, (sunrealtype)te, B) < 0) { bok = 0; break; }
      }
      if (!bok) break;
      if (!isSameTime(tStop, tCur)) {
        if (cvB_bwdWin(bmem, B, dkyB, &bu, tCur, tStop, bps) < 0) { bok = 0; break; }
      }
      // tStop is t0 or a reset; either way the state there is the initial condition
      for (int p = 0; p < np; ++p) {
        double ini = 0.0;
        if (dx0R) for (int q = 0; q < nBase; ++q) ini += NV_Ith_S(B, q) * dx0R[q * np + p];
        gV[p] = NV_Ith_S(B, nBase + p) + ini;
      }
      // Parameter-dependent delay: a jump [y_j] at t_e (bolus, replace,
      // multiply) jumps delay(y_j, tau_ij), and so f_i, at xi = t_e + tau_ij:
      //   mu += -lambda_i(xi) [f_i(xi+) - f_i(xi-)] dtau_ij/dp,
      // the jump of f_i measured by rxDdeArrivalShares() (ddeArrivalJump.h).
      if (bu.dde && op->adjDtauOff >= 0) {
        double *A = bu.A.data(), *yq = bu.yq.data(), *ls = bu.lamS.data();
        struct cvArrival { int i, j; double xi, amt; int rec; bool lag; };
        std::vector<cvArrival> arr;
        for (size_t d = 0; d < jumpRec.size(); ++d) {
          const cvJump &bd = jumpRec[d];
          if (bd.seq >= si || bd.seq <= stopSeq) continue;
          for (int ii = 0; ii < nBase; ++ii) {
            double tau = tau0[ii * nBase + bd.cmt], xi = bd.t + tau;
            if (!(tau > 0.0) || xi > ti + cvB_teps(ti)) continue;
            bool merged = false;
            for (size_t q = 0; q < arr.size(); ++q)
              // (lagged jumps that move differently with the lags stay apart: each has its own dlag)
              if (arr[q].i == ii && arr[q].j == bd.cmt && arr[q].lag == bd.lag &&
                  (!bd.lag || lag.sameRow(arr[q].rec, bd.rec)) && isSameTime(arr[q].xi, xi)) {
                arr[q].amt += bd.dy;
                merged = true;
              }
            if (!merged) arr.push_back({ii, bd.cmt, xi, bd.dy, bd.rec, bd.lag});
          }
        }
        std::vector<rxDdeArrival> arrJ;
        for (size_t a = 0; a < arr.size(); ++a) arrJ.push_back({arr[a].i, arr[a].j, arr[a].xi, arr[a].amt});
        // the state at x, into A (the base states, the rest 0), with the on
        // flags and dose history in force at x
        auto stateAt = [&](double x) {
          hist.interp(x, yq);
          cx.apply(hist.cxAt(x));
          for (int q = 0; q < eff; ++q) A[q] = 0.0;
          for (int q = 0; q < nBase; ++q) A[q] = yq[q];
        };
        std::vector<double> fs(eff);
        auto rhsI = [&](double x, double off, int ii) {
          hist.interp(x, yq);
          cx.apply(hist.cxAt(x));
          ind->delayTOff = off;
          cvB_rhs(&fu, x, yq, fs.data());
          ind->delayTOff = 0.0;
          return fs[ii];
        };
        auto fxdRow = [&](double x, double off, int ii, double *row) {
          stateAt(x);
          ind->delayTOff = off;
          calc_lhs(cSub, x, A, ind->lhs);
          ind->delayTOff = 0.0;
          for (int q = 0; q < nBase; ++q) row[q] = ind->lhs[op->adjFxdOff + ii * nBase + q];
        };
        std::vector<double> share = rxDdeArrivalShares(arrJ, nBase, rhsI, fxdRow);
        std::vector<double> dlagv(np);
        for (size_t a = 0; a < arr.size(); ++a) {
          const cvArrival &ar = arr[a];
          // a modeled dose lag moves the arrival too: d(xi)/dp = dtau/dp + dlag_j/dp
          for (int p = 0; p < np; ++p) dlagv[p] = 0.0;
          if (ar.lag) lag.row(ar.rec, dlagv.data());
          stateAt(ar.xi);
          calc_lhs(cSub, ar.xi, A, ind->lhs);
          cvB_lamAt(&bu, ar.xi, ls);
          double li = ls[ar.i];
          const double *dt = &ind->lhs[op->adjDtauOff + (ar.i * nBase + ar.j) * np];
          for (int p = 0; p < np; ++p) gV[p] += -li * share[a] * (dt[p] + dlagv[p]);
        }
      }
      put(k, gV.data());
    }
    return bok != 0;
  };
  if (bok && rk4sSeedActive()) {
    // Seeded (.rxAdjointSeeded()): every term is linear in the costate, so the backward from each
    // observation starts at its covector and the gradients add up.  ok[cSub] is set by rk4sSeedRun().
    std::vector<int> obsOf(ind->n_all_times, -1);
    for (int oi = 0; oi < (int)obsIx.size(); ++oi) obsOf[obsIx[oi]] = oi;
    auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
      std::fill(g.begin(), g.end(), 0.0);
      for (int o = (int)obsI.size() - 1; o >= 0; --o) {
        const double *c = &cv[(size_t)o * nBase];
        // the backward starts at the covector scaled to unit size (CVODE's absolute tolerance applies to the
        // costate as it does to a unit seed); the gradient is scaled back, exact by linearity
        double sc = 0.0;
        bool fin = true;   // a non-finite covector declines the subject before any backward starts
        for (int j = 0; j < nBase; ++j) { fin = fin && std::isfinite(c[j]); sc = std::max(sc, fabs(c[j])); }
        const int oi = obsI[o] < (int)obsOf.size() ? obsOf[obsI[o]] : -1;
        if (fin && sc == 0.0) continue;
        bool done = fin && oi >= 0 &&
          obsSweep(oi, 1, [&](int, double *l) { for (int j = 0; j < nBase; ++j) l[j] = c[j] / sc; },
                   [&](int, const double *r) { for (int p = 0; p < np; ++p) g[p] += sc * r[p]; });
        if (!done) { std::fill(g.begin(), g.end(), R_NaN); return; }
      }
    };
    auto runSets = [&](const std::vector<int> &obsI, const std::vector<const double *> &cvs, double *g) {
      rxAdjVec cv((size_t)obsI.size() * nBase);
      std::vector<double> gk(np);
      for (size_t k = 0; k < cvs.size(); ++k) {
        std::copy(cvs[k], cvs[k] + cv.size(), cv.begin());
        runSet(obsI, cv, gk);
        std::copy(gk.begin(), gk.end(), g + k * np);
      }
    };
    rk4sSeedRun(op, ind, cSub, nBase, np, NULL, runSet, runSets, false);
  } else {
    for (int oi = (int)obsT.size() - 1; bok && oi >= 0; --oi) {
      double *out = getSolve(obsIx[oi]);
      obsSweep(oi, nBase, [&](int k, double *l) { for (int j = 0; j < nBase; ++j) l[j] = (j == k) ? 1.0 : 0.0; },
               [&](int k, const double *r) { for (int p = 0; p < np; ++p) out[sensOff + k * np + p] = r[p]; });
    }
  }

  cx.restore();
  if (B) N_VDestroy(B);
  if (dkyB) N_VDestroy(dkyB);
  if (BLS) SUNLinSolFree(BLS);
  if (BM) SUNMatDestroy(BM);
  if (bmem) CVodeFree(&bmem);
  return bok;
}

extern "C" void ind_cvodesadj_0(rx_solve *rx, rx_solving_options *op, int solveid,
                                int *neq, t_dydt c_dydt, t_update_inis u_inis) {
  rxAdjArenaScope _adjArena(op->cores);   // this subject's backward work (src/rxAdjArena.h)
  double tclk = rxSolveClock();
  neq[1] = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  neq[0] = rxEffNeq(ind, op);
  rxAdjLagLog lagLog;   // the solve's reads of alag(), as the other adjoints keep them
  const rxAdjLagLog::On lagReads(lagLog, ind, op->adjDlagOff >= 0);
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  ind->solvedIdx = 0;
  SUNContext sunctx = NULL;
  if (SUNContext_Create(SUN_COMM_NULL, &sunctx) != 0) {
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    rxSolverFail(ind);
    return;
  }
  if (!cvodesAdjSolveSubject(rx, op, ind, neq, 1, c_dydt, u_inis, sunctx)) {
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    rxSolverFail(ind);
    // a failed backward sweep leaves the subject's states and sensitivities
    // unusable: return NA, as a failed forward solve does
    int _i = 0; badSolveExit(_i); (void)_i;
  }
  SUNContext_Free(&sunctx);
  ind->solveTime += rxSolveClock() - tclk;
}

extern "C" void ind_cvodesadj(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis) {
  rx_solving_options *op = rx->op;
  int neq[2]; neq[0] = op->neq; neq[1] = 0;
  ind_cvodesadj_0(rx, op, solveid, neq, c_dydt, u_inis);
}

extern "C" void par_cvodesadj(rx_solve *rx) {
  // CVODES manages its own per-subject SUNContext; run serially for now.
  rx_solving_options *op = rx->op;
  int nsolve = (int)(rx->nsim * rx->nsub);
  uint32_t seed0 = getRxSeed1(1);
  for (int solveid = 0; solveid < nsolve; ++solveid) {
    int neq[2]; neq[0] = op->neq; neq[1] = 0;
    // rx->ordId walks positions (sortIds); the drivers take subject ids.
    int _id = rx->ordId[solveid] - 1;
    // this loop seeded nothing at all, so its subjects inherited whatever
    // stream was current -- seed per subject like every other par_*() loop
    setSeedEng1(seed0 + _id);
    ind_cvodesadj_0(rx, op, _id, neq, dydt, update_inis);
  }
  // close the per-subject seed block: the loop consumed nsolve seeds, not
  // cores, and the next solve must not re-use any of them
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
}

#endif // IN_PAR_SOLVE
