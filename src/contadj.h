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
// A plain solve of the armed keep model (rxode2AdjKeep) records the same history and keeps it per subject; a
// seeded solve whose inputs match (rkContKeyEq) takes each interval's end state and steps from the kept solve
// instead of solving it (rkContReplay, rkContLsReplay): the history is bitwise the recorded one.
// After the forward, rkContEnd integrates the continuous adjoint
//   lambda' = -J(y(t))^T lambda,  mu' = -F_p(y(t))^T lambda
// backward over each interval between records with the VJP companion on the interpolated primal, adds the
// observation seeds through the K-set driver (rk4sSeededSweep), treats a bolus or a constant infusion as the
// identity on lambda and a reset as a zeroing, and declines everything else (rk4sRefuse).
//
// The backward method of an interval is a property of the configuration (rkContBwdFor), never chosen while
// solving: an explicit Dormand-Prince 8(5,3) march on the forward's own step mesh (the generic walk); for an LSODA
// history the backward mirrors the forward's recorded method per step: a decoupled explicit march over Adams runs, a
// linearly implicit ROS3P march over BDF runs (rkContMarchMirror); with backward = "retrace" and a forward that
// recorded its stage data, the retrace plug-in of that forward (adjRetraceRK.h).

#include <map>

std::atomic<int> _rkContModeA(0);
static double _rkContTolFac = 1.0;
static int _rkContQuadErr = 1;
// the backward of a forward that recorded plug-in data: 2 retrace plug-in (default), 1 generic walk
static std::atomic<int> _rkContBwdMode(2);
static double _rkContDecTol = 30.0;   // tolerance factor of the decoupled (LSODA Adams) march, on top of tolFac

// .rxContAdj(): the settings before the change (mode, tolFac, quadErr, decTol, backward); NULL / NA leave one unchanged
extern "C" SEXP _rxode2_rxContAdj(SEXP modeS, SEXP tolS, SEXP quadS, SEXP decS, SEXP bwdS) {
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(REALSXP, 5));
  REAL(r)[0] = (double)_rkContModeA.load(); REAL(r)[1] = _rkContTolFac; REAL(r)[2] = (double)_rkContQuadErr;
  REAL(r)[3] = _rkContDecTol; REAL(r)[4] = (double)_rkContBwdMode.load();
  if (!Rf_isNull(decS) && R_FINITE(Rf_asReal(decS)) && Rf_asReal(decS) > 0.0) _rkContDecTol = Rf_asReal(decS);
  if (!Rf_isNull(bwdS) && Rf_asInteger(bwdS) != NA_INTEGER) _rkContBwdMode = Rf_asInteger(bwdS) == 1 ? 1 : 2;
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
// (6 nb), >= 0 LSODA's Nordsieck polynomial of order nq (nq + 1 nb), -4 a plug-in-only step: its start state
// (nb), no interpolant.  A plug-in that retraces the forward's own steps also gets a per-step record (ex, xw
// doubles per step, opaque to the core) and owns the history (plug).
struct rkContPlug;
struct rkContHist {
  int nb = 0;
  std::vector<double> ex; int xw = 0, xtab = -1; const rkContPlug *plug = NULL;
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
    if (q == -4) { for (int i = 0; i < nbo; ++i) out[i] = cp[i]; return; }   // plug-in-only step: its start state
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

// the tableau of a method code (rksGetTableau) with, per stage i, the later stages l (descending) whose a_li is nonzero
// and the stages that feed an earlier one: read by the plug-ins once per interval.  The cache belongs to the thread's
// recording (rkContSink) and the backward that reads it, so it is freed with them (no thread-local storage).
struct rkContTabView {
  rksTableau T;
  int s = 0;
  std::vector<int> off, l;
  std::vector<double> a;
  std::vector<char> cany;
  explicit rkContTabView(int code) : T(rksGetTableau(code)), s(T.s) {
    rxMemAssign(adjointSweep, off, s + 1, 0); rxMemAssign(adjointSweep, cany, s, 0);
    for (int i = 0; i < s; ++i) {
      off[i] = (int)l.size();
      for (int q = s - 1; q > i; --q) if (T.A[q * s + i] != 0.0) { l.push_back(q); a.push_back(T.A[q * s + i]); cany[q] = 1; }
    }
    off[s] = (int)l.size();
  }
};
struct rkContTabCache {
  std::map<int, rkContTabView> v;   // node based: references stay valid
  const rkContTabView &get(int code) { auto it = v.find(code); return it != v.end() ? it->second : v.emplace(code, rkContTabView(code)).first->second; }
};

// ---- the backward-step plug-ins: one registration point ----
// The core (adjoint ODE, seeds, jumps, declines) is written once; the backward step of one interval between
// records is the generic walk (rkContMarch) or the plug-in of a forward that recorded its own stage data.  A
// plug-in knows nothing about seeds, events or the history's interpolants: it gets one interval [ta, tb]
// (steps [i0, i1) of the history) and the packed costate z = (lambda, mu), and returns z at ta.  Each plug-in
// file registers itself once with rkContPlugAdd (adjRetraceRK.h is the only one so far).
struct rkContBwd;
struct rkContPlug {
  const char *name;
  // per-step record width (doubles) of the forward (kind, op, nb leading states; native: the solver records itself)
  // that this plug-in walks, 0 if it does not; *tab = its table id
  int (*recWidth)(int kind, const rx_solving_options *op, int nb, bool native, int *tab, rkContTabCache &tc);
  // can the plug-in walk the interval [ta, tb] (the recorded steps cover it and carry valid stage data)?  Asked
  // only for the intervals the backward visits; false fails the subject, there is no other method for a record
  bool (*avail)(const rkContBwd &B, double ta, double tb);
  void (*step)(rkContBwd &B, double ta, double tb, double *z);
};
static const rkContPlug *_rkContPlugs[4] = {NULL, NULL, NULL, NULL};
static void rkContPlugAdd(const rkContPlug *p) { for (int i = 0; i < 4; ++i) if (_rkContPlugs[i] == NULL) { _rkContPlugs[i] = p; return; } }

// the op a thread with its own adjoint layout solves on (rk4sOnLay)
struct rkContOp {
  rx_solving_options oc; rx_solving_options *p;
  explicit rkContOp(rx_solving_options *op) {
    rk4sAdjSt *t = rk4sAdjMine();
    if (t != NULL && t->layOn) { oc = *op; rxAdjLaySet(&oc, t->lay); p = &oc; } else p = op;
  }
};

// ---- forward event recorder ----
// The plain forward's events (a hook around every record of the dop853 / liblsoda event loops) recorded as the
// seeded sweep's own event structures: rk4s_dose (the jump maps rk4sApplyEventJumps transposes), rk4s_infus (the
// infusion windows rk4sBuildInfusMaps turns into the in-window forcing and the moving-end transversality) and, per
// modeled-lag bolus, f(z-) - f(z+) (the exact moving-time term).  An event's step is its ordinal here; rkContEnd
// maps it to the knot of its time.  Steady-state doses and the other record kinds the maps do not cover decline.
struct rkContEv {
  bool on = false, bad = false;
  const char *why = NULL;                   // the decline reason when bad
  int nb = 0, eff = 0, sub = -1;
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
  // S-jump of the tangent states (an eta in f() / alag() / rate() / dur()): the shared rk4sSJump / rk4sSJEv, applied to the
  // forward state at the events and kept as event records for the backward (rk4sSJBuildEv, rk4sEvPairs)
  rk4sSJump sj;
  rk4sSJEv sjE;
  int pDose = -1;                           // the bolus / replace / multiply dose recorded by this event's Pre
  std::vector<double> pRMz;                 // z- of a replace / multiply (its tangent rows S-): the S-jump record
  size_t ord(double t) { evT.push_back(t); return evT.size() - 1; }
};
// ---- the keep store ----
// One slot per subject: the history of a plain solve of the keep model, its solver calls (interval, end state,
// range of steps) and the key it was solved under.  Budget in doubles, charged on commit; the slots are tagged
// like the rest of the seeded engine's memory.
struct rkContIv { double xp = 0, xout = 0, tEnd = 0, tcrit = 0; size_t p0 = 0, p1 = 0; int st0 = 0, st1 = 0; };
struct rkContKept {
  bool ok = false, nat = false;
  t_dydt model = NULL;
  int nb = 0, nOde = 0, kind = 0;
  rkContHist H;
  std::vector<double> par, key, dat, endY;
  std::vector<rkContIv> iv;
  long long doubles() const { return (long long)(par.size() + key.size() + dat.size() + endY.size() + H.c.size() + H.ex.size() + 5 * H.lo.size() + 4 * iv.size()); }
};
#define RK_KEEP_CAP ((long long)1 << 24)       // doubles of one kept solve (128 MB)
#define RK_KEEP_BUDGET ((long long)1 << 25)    // doubles in all slots (256 MB)
#define RK_KEEP_FID 8
static std::vector<rkContKept> _rkKeep;        // per subject; empty: not armed
static t_dydt _rkKeepModel = NULL;
static std::atomic<bool> _rkKeepReplay(false);
static std::atomic<long long> _rkKeepAcc(0);   // doubles held by the slots
static std::atomic<long long> _rkKeepHit(0), _rkKeepMiss(0);   // seeded solves that found / did not find their kept solve
static t_dydt _rkFidM[RK_KEEP_FID];            // forward-map ids: models with the same nonzero id replay each other
static int _rkFid[RK_KEEP_FID];
static int rkContFid(t_dydt m) {
  for (int i = 0; i < RK_KEEP_FID; ++i) if (m != NULL && _rkFidM[i] == m) return _rkFid[i];
  return 0;
}
bool rkContKeepArmed(void) { return rkContModeOn() && !_rkKeep.empty(); }

// the data identity of a kept solve: everything of the subject's event table and covariates the forward
// reads, so a kept solve replays only for the same inputs
static void rkContDataPut(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, std::vector<double> &d) {
  const int n = ind->n_all_times_orig > 0 ? ind->n_all_times_orig : ind->n_all_times, nc = op->ncov;
  const bool cov = nc > 0 && ind->cov_ptr != NULL;
  d.clear();
  const double h[] = {(double)n, (double)nc, (double)cov, (double)rx->needSort, (double)op->do_par_cov,
                      (double)op->is_locf, (double)op->instant_backward, (double)op->keep_interp};
  d.insert(d.end(), h, h + sizeof(h) / sizeof(double));
  for (int k = 0; k < nc; ++k) d.push_back(op->par_cov != NULL ? (double)op->par_cov[k] : -1.0);
  const double sh[] = {(double)rx->nMtime, (double)rx->safeZero, (double)rx->safeLog, (double)rx->safePow, (double)rx->useStdPow};
  d.insert(d.end(), sh, sh + sizeof(sh) / sizeof(double));
  for (int k = 0; k < rx->nMtime && ind->mtime0 != NULL; ++k) d.push_back(ind->mtime0[k]);
  for (int i = 0; i < n; ++i) {
    d.push_back((double)ind->evid[i]); d.push_back(ind->ii[i]); d.push_back(ind->all_times[i]); d.push_back(ind->dose[i]);
  }
  if (cov) d.insert(d.end(), ind->cov_ptr, ind->cov_ptr + (size_t)nc * n);
}
// the solver and its tolerances
static void rkContKeyPut(rx_solving_options *op, rx_solving_options_ind *ind, int eff, std::vector<double> &k) {
  k.clear();
  const double h[] = {(double)op->stiff, (double)op->stiff2, op->H0, ind->HMAX, op->HMIN, (double)op->mxstep, ind->tolFactor,
                      (double)op->MXORDN, (double)op->MXORDS, (double)op->minSS, (double)op->maxSS, (double)op->strictSS,
                      op->infSSstep, (double)op->mxhnil, op->hmxi, (double)op->extraCmt, (double)eff};
  k.insert(k.end(), h, h + sizeof(h) / sizeof(double));
  for (int i = 0; i < eff; ++i) {   // initial values (inits=) and the steady-state tolerances
    k.push_back(op->inits != NULL ? op->inits[i] : 0.0);
    k.push_back(op->ssRtol != NULL ? op->ssRtol[i] : op->RTOL); k.push_back(op->ssAtol != NULL ? op->ssAtol[i] : op->ATOL);
  }
  const double *rt = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  for (int i = 0; i < eff; ++i) { k.push_back(rt != NULL ? rt[i] : op->RTOL); k.push_back(at != NULL ? at[i] : op->ATOL); }
}
static bool rkContSame(const std::vector<double> &a, const std::vector<double> &b) {
  return a.size() == b.size() && (a.empty() || memcmp(a.data(), b.data(), sizeof(double) * a.size()) == 0);
}
// the parameters match, the covariate slots excepted (the covariates are in the data identity)
static bool rkContParSame(const std::vector<double> &par, const rx_solving_options *op, const double *p) {
  for (size_t i = 0; i < par.size(); ++i) {
    bool cv = false;
    for (int k = 0; k < op->ncov && !cv; ++k) cv = op->par_cov != NULL && op->par_cov[k] == (int)i + 1;
    if (!cv && memcmp(&par[i], &p[i], sizeof(double)) != 0) return false;
  }
  return true;
}
// a kept solve of the same layout: states, history source and parameter count
static bool rkContKeptShape(const rkContKept &K, int nb, int kind, bool nat, int npars) {
  return K.ok && K.nb == nb && K.kind == kind && K.nat == nat && K.par.size() == (size_t)npars;
}
// the same forward map: the same model, or two with the same nonzero forward-map id
static bool rkContSameMap(t_dydt a, t_dydt b) {
  return a == b || (rkContFid(a) != 0 && rkContFid(a) == rkContFid(b));
}
// the kept solve of subject sid when it answers this solve (same forward map, parameters, data, solver)
static const rkContKept *rkContKeptFor(int sid, t_dydt model, int nb, int kind, bool nat, rx_solve *rx,
                                       rx_solving_options *op, rx_solving_options_ind *ind) {
  // an RHS forcing hook (rxRegisterDydtForce) is not part of the kept solve's identity; resample=: a donor's covariates
  if (!_rkKeepReplay.load() || rx->sample || sid < 0 || sid >= (int)_rkKeep.size() || rxDydtForceN() != 0) return NULL;
  const rkContKept &K = _rkKeep[(size_t)sid];
  if (!rkContKeptShape(K, nb, kind, nat, rx->npars) || !rkContSameMap(K.model, model)) return NULL;
  if (!rkContParSame(K.par, op, ind->par_ptr)) return NULL;
  std::vector<double> key, dat;
  rkContKeyPut(op, ind, rxEffNeq(ind, op), key);
  rkContDataPut(rx, op, ind, dat);
  return rkContSame(K.key, key) && rkContSame(K.dat, dat) ? &K : NULL;
}
// the steps [i0, i1) of a kept history appended to this solve's history
static void rkContAppendSteps(rkContHist &D, const rkContHist &K, size_t i0, size_t i1) {
  for (size_t a = i0; a < i1; ++a) {
    const size_t nd = (a + 1 < K.off.size() ? K.off[a + 1] : K.c.size()) - K.off[a];
    const size_t o = D.c.size();
    D.add(K.lo[a], K.hi[a], K.t0[a], K.h[a], K.nq[a], nd, K.bdf[a] != 0);
    std::copy(K.c.begin() + K.off[a], K.c.begin() + K.off[a] + nd, D.c.begin() + o);
    if (K.xw > 0) D.ex.insert(D.ex.end(), K.ex.begin() + a * (size_t)K.xw, K.ex.begin() + (a + 1) * (size_t)K.xw);   // plug-in stage record
  }
}

// The recording of one subject's forward (a thread solves one subject at a time).
// a converged steady-state dose (ss = 1 / 2, ss infusion, continuous infusion), noted by the forward loop
// (rkContSsResume) from handleSS's hand-off: the period it closes is re-solved in rkContEnd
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
struct rkContSink {
  rkContHist H;
  rkContEv ev;
  std::vector<rkContSsEv> ss;
  const char *ssBad = NULL;                   // a steady state this engine cannot differentiate (declines the subject)
  std::unique_ptr<rkContOp> O;                // the solve options of this thread's layout (the hooks read them)
  int nb = 0, kind = 0;                       // kind: 0 generic record loop / dop853, 2 liblsoda
  bool gen = false, nat = false;              // gen: inside a segment solve; nat: dop853's own dense output is the source
  bool stiffFwd = false;                      // a Rosenbrock / implicit-RK forward: its steps take the linearly implicit march (like LSODA's BDF steps)
  std::vector<double> tt, yy;                 // this segment's accepted step points
  long long nAcc = 0, natN = 0;               // step hooks fired (points / native steps) in this segment
  bool coarse = false;                        // a segment no step hook saw: no usable history
  int neq[2] = {0, 0}; int nOde = 0;
  t_dydt fn = NULL;
  std::vector<double> xbuf, yPrev;            // plug-in record: the solver's stage buffer (native), the last step's end state
  rkContTabCache tc;                          // tableau views of the plug-ins
  bool rec = false;                           // plug-in record rebuilt from the step points (explicit RK that is not dop853)
  bool keep = false;                          // a plain solve of the keep model: committed to the store at the end
  int sid = -1; t_dydt model = NULL;
  std::vector<rkContIv> iv;                   // keep: one record per solver call
  std::vector<double> endY;                   // keep: its end states
  const rkContKept *rep = NULL;               // replay source (NULL: solve), the next record, a miss after replayed calls
  size_t repI = 0; bool repMiss = false;
  size_t hs0 = 0; double lsT0 = 0.0;          // this call's first step, liblsoda's call start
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
static t_dydt _rkDopModelSlot[RXADJ_SLOTS] = {NULL};
void rkContDopModelSet(t_dydt m) { if (rkContSlotOk()) _rkDopModelSlot[rk4sAdjTid()] = m; }
t_dydt rkContDopModel(void) { return rkContSlotOk() ? _rkDopModelSlot[rk4sAdjTid()] : NULL; }
bool rkContRecOn(void) { return rkContModeOn() && rkContSinkRef() != NULL; }   // the mode test first: a plain solve never looks up its slot
// dop853 computes its dense output unless a plug-in walks the stages
bool rkContDense(void) { return rkContSinkRef() == NULL || rkContSinkRef()->H.xw <= 0; }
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

// the steady-state pre-solve must not enter the history (its cycles run on a 0..ii clock): recording is paused across
// it, and the converged event is noted from handleSS's hand-off (_adjSS*, par_solve.cpp: what the discrete fill reads)
// together with its marker among the recorded events (type 8: ss = 1 replaces the state, 10: ss = 2 adds a regimen)
extern "C" int rxModelTimeDep;
extern "C" int rxDydtForceN(void);
void *rkContSsPause(void) { rkContSink *s = rkContSinkRef(); rkContSinkRef() = NULL; return s; }
// the start state z0 of a ss = 2 period: its peak hand-off (an infusion) or the state at the dose
static void rkContSsZ0(rkContSsEv &E, bool ss2, int n, const double *yp) {
  if (ss2) rxMemAssign(adjointSweep, E.z0, _adjSS2peak.begin(), _adjSS2peak.end());
  else rxMemAssign(adjointSweep, E.z0, yp, yp + n);
}
// a ss bolus period: ss = 1 starts at the state and returns to the pre-dose one; ss = 2 adds a regimen
static bool rkContSsBolus(rkContSsEv &E, rx_solving_options_ind *ind, bool ss2, int n, int rec, const double *yp) {
  E.kind = 0;
  if (!ss2 && _adjSSbolusIi > 0.0) {
    E.ii = _adjSSbolusIi; rxMemAssign(adjointSweep, E.z0, yp, yp + n); rxMemAssign(adjointSweep, E.ref, ind->solveLast, ind->solveLast + n);
    return true;
  }
  if (!(ss2 && _adjSS2 && _adjSS2peak.size() >= (size_t)n && ind->ix[rec] >= 0 && getIi(ind, ind->ix[rec]) > 0.0)) return false;
  E.ii = getIi(ind, ind->ix[rec]); rxMemResize(adjointSweep, E.z0, n);
  for (int j = 0; j < n; ++j) E.z0[j] = yp[j] - ind->solveSave[j];
  rxMemAssign(adjointSweep, E.ref, _adjSS2peak.begin(), _adjSS2peak.begin() + n);
  return true;
}
// the converged ss event from handleSS's hand-off; NULL or the decline reason
static const char *rkContSsFill(rkContSsEv &E, rx_solving_options_ind *ind, int *neq, int rec, double t, int cmt, bool ss2,
                                const double *yp) {
  E.t = t; E.rec = rec; E.cmt = cmt; E.ss2 = ss2; E.neq0 = neq[0]; E.neq1 = neq[1];
  const int n = neq[0];
  if (_adjSSinfKind == 1) {
    E.kind = 1; E.cmt = _adjSSinfCmt; E.dur = _adjSSinfDur; E.dur2 = _adjSSinfDur2; E.rate = _adjSSinfRate; E.rate2 = _adjSSinfRate2;
    rkContSsZ0(E, ss2, n, yp);
    E.ref = E.z0;
    if (!(E.dur >= 0.0 && E.dur2 >= 0.0 && E.dur + E.dur2 > 0.0)) return "continuous adjoint: an unsupported steady-state infusion";
    return NULL;
  }
  if (_adjSSinfKind == 2) {
    E.kind = 2; E.cmt = _adjSSinfCmt; E.rate = _adjSSinfRate;
    rkContSsZ0(E, ss2, n, yp);
    return NULL;
  }
  if (!rkContSsBolus(E, ind, ss2, n, rec, yp)) return "continuous adjoint: an unsupported steady-state dose";
  return NULL;
}
// a ss dose this engine cannot differentiate (NULL: none)
static const char *rkContSsWhy(int wh0) {
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) return "continuous adjoint: a steady state with a lag time";
  // the forward's ss cycles run on their own clock, not the period [t, t + ii] re-solved here
  if (rxModelTimeDep || rxDydtForceN() > 0) return "continuous adjoint: a steady state in a model that reads time";
  if (_adjSSinfModeled != 0 || rxSsHoldMask() != NULL) return "continuous adjoint: a steady state with a modeled rate/duration or ssCmt";
  return NULL;
}
void rkContSsResume(void *saved, rx_solving_options_ind *ind, int *neq, int rec, double t, const double *yp) {
  rkContSink *S = (rkContSink *)saved;
  rkContSinkRef() = S;
  if (S == NULL || !S->ev.on || S->ssBad != NULL) return;   // (a kept plain solve records no events)
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, ind->ix[rec]), &wh, &cmt, &wh100, &whI, &wh0);
  const bool ss2 = wh0 == EVID0_SS2 || wh0 == EVID0_SS20;
  if (!(ss2 || wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SSINF)) return;   // an ordinary dose (handled in the loop)
  S->ssBad = rkContSsWhy(wh0);
  if (S->ssBad != NULL) return;
  rkContSsEv E;
  S->ssBad = rkContSsFill(E, ind, neq, rec, t, cmt, ss2, yp);
  if (S->ssBad != NULL) return;
  rkContEv &V = S->ev;
  rk4s_dose d; d.step = V.ord(t); d.cmt = E.cmt; d.amt = 0.0; d.type = ss2 ? 10 : 8; d.ev = (int)S->ss.size();
  V.doses.push_back(d); rxMemResize(adjointSweep, V.lagRow, V.doses.size() * (size_t)V.nb, R_NaN);
  S->ss.push_back(std::move(E));
}

// commit the finished plain solve to its slot, within the budget
static void rkContKeepCommit(rkContSink &S, rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, bool failed) {
  if (failed || ind->err != 0 || ind->rc[0] < 0 || S.sid < 0 || S.sid >= (int)_rkKeep.size()) return;
  rkContKept &K = _rkKeep[(size_t)S.sid];
  const long long old = K.ok ? K.doubles() : 0;
  K.ok = false;
  if (S.iv.empty()) { _rkKeepAcc.fetch_sub(old); K = rkContKept(); return; }   // nothing solved: nothing kept or charged
  rkContKept N;
  N.model = S.model; N.nb = S.nb; N.nOde = S.nOde; N.kind = S.kind; N.nat = S.nat || S.kind == 2;
  rxMemAssign(adjointSweep, N.par, ind->par_ptr, ind->par_ptr + rx->npars);
  rkContDataPut(rx, op, ind, N.dat);
  rkContKeyPut(op, ind, rxEffNeq(ind, op), N.key);
  N.H = std::move(S.H); N.iv = std::move(S.iv); N.endY = std::move(S.endY);
  // nothing integrated: nothing to keep (an uncharged slot, so the budget stays balanced)
  if (N.iv.empty()) { _rkKeepAcc.fetch_sub(old); K = rkContKept(); return; }
  const long long nd = N.doubles();
  long long cur = _rkKeepAcc.load();
  do { if (nd > RK_KEEP_CAP || cur - old + nd > RK_KEEP_BUDGET) { _rkKeepAcc.fetch_sub(old); K = rkContKept(); return; } }
  while (!_rkKeepAcc.compare_exchange_weak(cur, cur - old + nd));
  K = std::move(N);
  K.ok = true;
}
// the generic loop's forward method m: a stiff family (its backward mirrors it); ros6 (32), iiic6 (35),
// radauiia5 (36): few long steps and no dense output, so the Hermite history of a stiff rate is too coarse
static void rkContFwdKind(rkContSink &S, int m) {
  S.stiffFwd = m == 13 || m == 31 || m == 32 || (m >= 33 && m <= 38) || m == 108;
  if (m == 32 || m == 35 || m == 36) S.coarse = true;
}

// a plain solve the keep store records: subject solveid of the kept model, no delay() and no resampling, all states
static bool rkContKeepThis(const rx_solving_options *op0, rx_solving_options_ind *ind, int solveid, t_dydt model,
                           const rx_solve *rx) {
  if (_rkKeepModel == NULL || model != _rkKeepModel || op0->hasDelay || rx->sample) return false;
  // an RHS forcing hook (rxRegisterDydtForce) and a narrower solve (neqOverride) are not kept
  if (rxEffNeq(ind, op0) != op0->neq || rxDydtForceN() != 0) return false;
  return solveid >= 0 && solveid < (int)_rkKeep.size();
}
// a seeded solve: its event recorder, the S-jump of the tangent states (loaded before the solve, as the discrete
// fill does), and the kept solve it replays, if any (src: the keep store's key), with the hit / miss count
static void rkContEvBegin(rkContSink &S, int solveid, t_dydt model, t_dydt src, int kind, rx_solve *rx,
                          rx_solving_options *op, rx_solving_options_ind *ind) {
  rkContEv &E = S.ev;
  E.on = true; E.nb = S.nb; E.eff = rxEffNeq(ind, op); E.sub = solveid; E.sjE.fn = model;
  rxMemAssign(adjointSweep, E.obsDose, (size_t)ind->n_all_times, 0); rxMemAssign(adjointSweep, E.recT, (size_t)ind->n_all_times, NAN);
  if (ind->n_all_times > 0) rk4sSJumpLoad(op, ind, solveid, ind->all_times[0], E.eff, S.nb, op->adjNp, E.sj);
  // a kept solve carries no S-jump of the tangent states: such a subject solves instead of replaying
  if (!E.sj.on && !E.sj.rm) S.rep = rkContKeptFor(solveid, src, S.nb, kind, S.nat || kind == 2, rx, op, ind);
  if (S.rep != NULL && (S.rep->H.xw != S.H.xw || S.rep->H.xtab != S.H.xtab)) S.rep = NULL;   // another plug-in record
  if (!_rkKeep.empty()) (S.rep != NULL ? _rkKeepHit : _rkKeepMiss)++;
}

// the backward plug-in that walks the forward's own steps (fixed by the configuration and the method)
static void rkContPlugPick(rkContSink &S, int kind, rx_solving_options *op0) {
  for (int i = 0; i < 4 && _rkContPlugs[i] != NULL && S.H.plug == NULL; ++i) {
    const int w = _rkContPlugs[i]->recWidth(kind, op0, S.nb, S.nat, &S.H.xtab, S.tc);
    if (w > 0) { S.H.xw = w; S.H.plug = _rkContPlugs[i]; rxMemAssign(adjointSweep, S.xbuf, (size_t)w, 0.0); S.rec = kind == 0 && !S.nat; }
  }
}
// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda; model: its dydt, for the
// f around the events); false: nothing to record (the mode is off, or this is neither a seeded solve nor a plain solve
// of the armed keep model).  A seeded solve looks up the kept solve of its subject; the S-jump of the tangent states
// is loaded before the solve, as the discrete fill does.
bool rkContBegin(rx_solving_options *op0, rx_solving_options_ind *ind, int kind, int solveid, t_dydt model, rx_solve *rx) {
  if (!rkContModeOn() || !rkContSlotOk()) return false;
  if (rkContSinkRef() != NULL) { delete rkContSinkRef(); rkContSinkRef() = NULL; }
  const bool seeded = rk4sSeedActive();
  const t_dydt src = rxDydtSource(model);   // the keep store's key: the model as the caller named it
  const bool keep = !seeded && rkContKeepThis(op0, ind, solveid, src, rx);
  if (!seeded && !keep) return false;
  std::unique_ptr<rkContOp> O(new rkContOp(op0));
  rx_solving_options *op = O->p;
  const int nb = seeded ? op->adjNbase : rxEffNeq(ind, op);   // a keep solve: the states this solve integrates (neqOverride)
  if (nb <= 0) return false;
  rkContSinkRef() = rxMemTag(adjointSweep, new rkContSink());
  rkContSink &S = *rkContSinkRef();
  S.nb = nb; S.H.nb = nb; S.kind = kind; S.keep = keep; S.sid = solveid; S.model = src;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
  if (_rkContBwdMode.load() == 2) rkContPlugPick(S, kind, op0);   // the backward plug-in that walks this forward's own steps
  if (seeded) rkContEvBegin(S, solveid, model, src, kind, rx, op, ind);
  S.O = std::move(O);
  if (kind == 0) rkContFwdKind(S, op0->stiff);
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
  S->hs0 = S->H.nStep();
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
// the step points (tt, yy) of an explicit Runge-Kutta forward as plug-in-only steps (type -4: the start state) with
// their record: the stage arguments Y_1 .. Y_{s-1} of the method's own tableau, rebuilt from the step's start state
// and length (s - 1 right-hand sides per step).  The step end is checked against the recorded one to roundoff; a step
// the tableau does not reproduce (a solver step that is not one tableau step) gets a NaN record, which the plug-in's
// avail reports if the backward visits the step.
static void rkContMaterializeStages(rkContSink &S, const rksTableau &T) {
  const int nb = S.nb, n = std::max(S.nOde, nb), s = T.s;
  std::vector<double> yf((size_t)n + 2, 0.0), ff(yf.size(), 0.0), k((size_t)s * nb), Y((size_t)s * nb), y1((size_t)nb);
  rkContHist &H = S.H;
  for (size_t j = 1; j < S.tt.size(); ++j) {
    const double t0 = S.tt[j - 1], h = S.tt[j] - t0;
    if (!(h > 0.0)) continue;
    const double *y0 = &S.yy[(j - 1) * nb];
    std::copy(y0, y0 + nb, Y.begin());
    for (int i = 0; i < s; ++i) {
      if (i > 0) for (int e = 0; e < nb; ++e) {
        double v = 0.0;
        for (int l = 0; l < i; ++l) v += T.A[i * s + l] * k[(size_t)l * nb + e];
        Y[(size_t)i * nb + e] = y0[e] + h * v;
      }
      if (i == s - 1 && T.b[i] == 0.0) break;   // the last stage only matters when the step end uses it
      std::fill(yf.begin(), yf.end(), 0.0);
      std::copy(&Y[(size_t)i * nb], &Y[(size_t)i * nb] + nb, yf.begin());
      S.fn(S.neq, t0 + T.c[i] * h, yf.data(), ff.data());
      std::copy(ff.begin(), ff.begin() + nb, &k[(size_t)i * nb]);
    }
    bool ok = true;
    for (int e = 0; e < nb; ++e) {
      double v = 0.0;
      for (int i = 0; i < s; ++i) v += T.b[i] * k[(size_t)i * nb + e];
      const double ye = S.yy[j * nb + e];
      ok = ok && std::fabs(y0[e] + h * v - ye) <= 1e-12 * (std::fabs(ye) + std::fabs(y0[e])) + 1e-14;   // roundoff: another method of the same order fails it
    }
    const size_t o = H.c.size();
    H.add(t0, S.tt[j], t0, h, -4, (size_t)nb);
    std::copy(y0, y0 + nb, &H.c[o]);
    rxMemResize(adjointSweep, H.ex, H.ex.size() + (size_t)H.xw, NAN);
    if (ok) std::copy(Y.begin() + nb, Y.begin() + (size_t)s * nb, H.ex.end() - H.xw);
  }
}
// end of one interval's solve: the end point; the points become steps unless the solver pushed its own
void rkContSegEnd(double xout, const double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->gen) return;
  if (S->nAcc == 0 && S->natN == 0 && xout > S->tt[0]) S->coarse = true;
  rkContAcc(xout, yp);
  S->gen = false;
  if (S->natN == 0) {
    if (S->rec) rkContMaterializeStages(*S, S->tc.get(S->H.xtab).T);
    else rkContMaterialize(*S);
  }
  S->natN = 0;
  if (S->keep) {
    S->iv.push_back({S->tt.empty() ? xout : S->tt[0], xout, xout, 0.0, S->hs0, S->H.nStep(), 0, 0});
    S->endY.insert(S->endY.end(), yp, yp + S->nOde);
  }
  S->tt.clear(); S->yy.clear();
}
// the interval [xp, xout] of the generic record loop from the kept solve: its end state and steps instead
// of solving; false (and no replay from here on) when the kept solve has another interval here
bool rkContReplay(int *neq, double xp, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || S->rep == NULL || S->kind != 0) return false;
  const rkContKept &K = *S->rep;
  if (S->repI >= K.iv.size() || K.iv[S->repI].xp != xp || K.iv[S->repI].xout != xout || K.nOde != neq[0]) { S->rep = NULL; return false; }
  const rkContIv &v = K.iv[S->repI];
  S->nOde = neq[0];
  std::copy(K.endY.begin() + S->repI * (size_t)K.nOde, K.endY.begin() + (S->repI + 1) * (size_t)K.nOde, yp);
  rkContAppendSteps(S->H, K.H, v.p0, v.p1);
  S->repI++;
  return true;
}
// liblsoda (kind 2): one lsoda call.  1: replayed from the kept solve (y, t and the state set); 2: a miss after
// replayed calls (lsoda's own state is stale, the caller restarts it); 0: solve it
int rkContLsReplay(int stIn, double *yp, double *t, double tout, double tcrit, int n, int *stOut) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || S->kind != 2) return 0;
  S->nOde = n; S->hs0 = S->H.nStep(); S->lsT0 = *t;
  if (S->rep == NULL) return S->repMiss ? 2 : 0;
  const rkContKept &K = *S->rep;
  if (S->repI >= K.iv.size() || K.iv[S->repI].xp != *t || K.iv[S->repI].xout != tout || K.iv[S->repI].tcrit != tcrit ||
      K.iv[S->repI].st0 != stIn || K.nOde != n) {
    S->rep = NULL; S->repMiss = S->repI > 0;
    return S->repMiss ? 2 : 0;
  }
  const rkContIv &v = K.iv[S->repI];
  std::copy(K.endY.begin() + S->repI * (size_t)n, K.endY.begin() + (S->repI + 1) * (size_t)n, yp);
  rkContAppendSteps(S->H, K.H, v.p0, v.p1);
  *t = v.tEnd; *stOut = v.st1;
  S->repI++;
  return 1;
}
// a solved lsoda call of a plain keep solve
void rkContLsDone(int stIn, int stOut, const double *yp, double t, double tout, double tcrit, int n) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || S->kind != 2 || !S->keep) return;
  S->iv.push_back({S->lsT0, tout, t, tcrit, S->hs0, S->H.nStep(), stIn, stOut});
  S->endY.insert(S->endY.end(), yp, yp + n);
  S->nOde = n;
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
  if (S == NULL) return;
  if (!(x != xold)) { if (S->H.xw > 0) rxMemAssign(adjointSweep, S->yPrev, y, y + S->H.nb); return; }   // the interval's start point
  rkContHist &H = S->H; const int nb = H.nb;
  const size_t o = H.c.size();
  if (H.xw > 0) {   // a plug-in walks the forward's own stages: no dense output, the step keeps its start state and the record
    H.add(xold, x, xold, ctx->hout, -4, (size_t)nb);
    std::copy(S->yPrev.begin(), S->yPrev.begin() + nb, &H.c[o]);
    H.ex.insert(H.ex.end(), S->xbuf.begin(), S->xbuf.end());
    std::copy(y, y + nb, S->yPrev.begin());
    S->natN++;
    return;
  }
  H.add(xold, x, xold, ctx->hout, -1, 8 * (size_t)nb);
  const double *rc[8] = {ctx->rcont1, ctx->rcont2, ctx->rcont3, ctx->rcont4, ctx->rcont5, ctx->rcont6, ctx->rcont7, ctx->rcont8};
  for (int k = 0; k < 8; ++k) std::copy(rc[k], rc[k] + nb, &H.c[o + (size_t)k * nb]);
  S->natN++;
}
// dop853's stage-argument buffer for the plug-in record (NULL: not recording); dop853.c copies the 11 stage
// arguments Y_2..Y_12 (nb leading states each) of every step into it, rkContDopOut keeps the accepted step's copy
extern "C" double *rkContStgBuf(void (*solout)(void), int n, int *nbOut) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || S->H.xw <= 0 || !S->nat || solout != reinterpret_cast<void (*)(void)>(&rkContDopOut) || n < S->nb) return NULL;
  *nbOut = S->nb;
  return S->xbuf.data();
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
// a recorded dose of record i (its lag row NaN until a bolus fills it)
static void rkContEvPush(rkContEv &E, rx_solving_options_ind *ind, int i, rk4s_dose &d) {
  d.ni = ind->_newind; d.rec = i; d.idx = (int)E.doses.size();
  E.doses.push_back(d); rxMemResize(adjointSweep, E.lagRow, E.doses.size() * (size_t)E.nb, R_NaN);
}
// an event dose that is not a record's own (reset, window switch, lagged rate change)
static void rkContEvAdd(rkContEv &E, const rk4s_dose &d) {
  E.doses.push_back(d); rxMemResize(adjointSweep, E.lagRow, E.doses.size() * (size_t)E.nb, R_NaN);
}
// a steady-state dose: noted by rkContSsResume
static bool rkContEvSsDose(int wh0) { return wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SSINF; }
// the dose kinds the continuous core records
static bool rkContEvKindOk(int whI, int wh0) {
  const bool okI = whI == EVIDF_NORMAL || whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR || whI == EVIDF_REPLACE || whI == EVIDF_MULT ||
    whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_DUR_OFF;
  const bool ok0 = wh0 == EVID0_REGULAR || wh0 == EVID0_RATEADJ || wh0 == EVID0_INFRM || wh0 == EVID0_PHANTOM || rkContEvSsDose(wh0);
  return okI && ok0;
}
// S-jump: x- of a bolus that jumps S, z- / f(z-) / the rate of a recorded event (as ind_rk4s_0 and lsAdjEvPre)
static void rkContEvSJPre(rkContEv &E, rx_solving_options_ind *ind, int i, int ev, int raw, int cmt, int whI, int wh0,
                          bool rmEv, double xout, double *yp) {
  if (!E.sj.on) return;
  const bool jd = isDose(ev) && !rmEv && (E.sj.at(cmt) || E.sj.moves(cmt) || E.sj.winAt(cmt));
  if (jd && !E.sjE.dose(E.sj, ind, i, cmt, whI, wh0, E.eff, yp)) E.sj.bad = true;
  E.sjE.pre(E.sj, ind, E.sub, E.eff, E.nb, E.nb, xout, cmt, whI, isDose(ev), yp, raw);
}
// a bolus: its F (and f(z-) when its time may move)
static void rkContEvBolus(rkContEv &E, rx_solving_options_ind *ind, const rx_solving_options *op, int i, int raw, int cmt,
                          double xout, double *yp) {
  const int nb = E.nb;
  rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.type = 0;
  d.amt = getDose(ind, raw); d.amtF = getAmt(ind, ind->id, cmt, d.amt, xout, yp);
  rkContEvPush(E, ind, i, d); E.pDose = (int)E.doses.size() - 1;
  if (op->adjDlagOff < 0) return;
  E.pBol = (int)E.doses.size() - 1;   // f(z-) of a bolus whose time may move
  rxMemResize(adjointSweep, E.pFm, (size_t)nb); rxMemAssign(adjointSweep, E.pZ, yp, yp + nb);
  E.sjE.modelF(ind, E.sub, E.eff, nb, xout, E.pZ.data(), E.pFm.data());
}
// replace (x_c := F raw) or multiply (x_c *= F raw); rmEv: its z- is the S-jump record
static void rkContEvRM(rkContEv &E, rx_solving_options_ind *ind, int i, int cmt, int whI, bool rmEv, double xout, double *yp) {
  rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.raw = getDoseIndex(ind, ind->idx);
  if (whI == EVIDF_REPLACE) { d.amt = 0.0; d.type = 5; }
  else { d.type = 6; d.pre = yp[cmt]; d.amt = getAmt(ind, ind->id, cmt, d.raw, xout, yp); }
  rkContEvPush(E, ind, i, d); E.pDose = (int)E.doses.size() - 1;
  if (rmEv) rxMemAssign(adjointSweep, E.pRMz, yp, yp + E.nb);
}
// a modeled rate()/dur() window: its start (R is read after the event) or its stop
static void rkContEvModeled(rkContEv &E, rx_solving_options_ind *ind, int raw, int cmt, int whI, double xout, double *yp) {
  if (whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON) {
    const double amtRaw = getDose(ind, raw), amt = getAmt(ind, ind->id, cmt, amtRaw, xout, yp);
    const bool dur = whI == EVIDF_MODEL_DUR_ON;
    rk4s_infus f; f.onStep = E.ord(xout); f.offStep = (size_t)-1; f.cmt = cmt; f.R = 0.0; f.amt = amt; f.amtRaw = amtRaw;
    f.ni = ind->_newind; f.durMult = dur ? amt : 1.0; f.isDur = dur; f.key = rk4sInfusionStartKey(ind, raw);
    E.infus.push_back(f); E.pOpen = (int)E.infus.size() - 1;
  } else if (whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF) {
    const int w = rk4sInfusionCloseIdx(E.infus, cmt, false, rk4sInfusionStartKey(ind, raw));
    if (w >= 0) E.infus[w].offStep = E.ord(xout);
  }
}
// an infusion start / stop: a lagged one moves its rate change with alag(); a fixed one carries the dF dual
static void rkContEvRateMark(rkContEv &E, rx_solving_options_ind *ind, const rx_solving_options *op, int ev, int raw,
                             int whI, int wh0) {
  if (op->adjDlagOff < 0 && op->adjDfOff < 0) return;
  E.pLagCmt = rk4sInfusionEventCmt(ev, E.nb, false);
  if (E.pLagCmt >= 0) { E.pLagWhI = whI; E.pLagWh0 = wh0; E.pKey = rk4sInfusionStartKey(ind, raw); }
}
// a dose record of compartment cmt (Pre): its recorded event
static void rkContEvDose(rkContEv &E, rx_solving_options_ind *ind, const rx_solving_options *op, int i, int ev, int raw,
                         int cmt, int whI, int wh0, double xout, double *yp) {
  E.pIr = ind->InfusionRate[cmt];
  const bool rmEv = E.sj.rm && (whI == EVIDF_REPLACE || whI == EVIDF_MULT);
  rkContEvSJPre(E, ind, i, ev, raw, cmt, whI, wh0, rmEv, xout, yp);
  if (rkContEvSsDose(wh0)) return;
  if (whI == EVIDF_NORMAL) {
    if (wh0 != EVID0_PHANTOM && isDose(ev) && (op->adjDfOff >= 0 || op->adjDlagOff >= 0)) rkContEvBolus(E, ind, op, i, raw, cmt, xout, yp);
    return;
  }
  if (whI == EVIDF_REPLACE || whI == EVIDF_MULT) { rkContEvRM(E, ind, i, cmt, whI, rmEv, xout, yp); return; }
  if (op->adjDrateOff >= 0) rkContEvModeled(E, ind, raw, cmt, whI, xout, yp);
  rkContEvRateMark(E, ind, op, ev, raw, whI, wh0);
}
// Pre: yp is the state before record i (time xout); Post: after it (handleEvid1 and the steady-state handler ran)
void rkContEvPre(rx_solving_options_ind *ind, rx_solving_options *op0, int i, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->ev.on) return;
  (void)op0;
  const rx_solving_options *op = S->O->p;   // the thread's layout
  rkContEv &E = S->ev;
  E.pLagCmt = -1; E.pOpen = -1; E.pBol = -1; E.pKey = -1;
  E.sjE.bol = -1; E.sjE.k = 0; E.pDose = -1;
  if (i < 0 || (size_t)i >= E.obsDose.size()) { E.bad = true; E.why = "continuous adjoint: event table grew"; return; }
  const int raw = ind->ix[i], ev = getEvid(ind, raw);
  E.obsDose[i] = E.doses.size(); E.recT[i] = xout;
  if (ev == 3) {   // a reset restores the initial condition
    rk4s_dose d; d.step = E.ord(xout); d.cmt = 0; d.amt = 0.0; d.type = 3; d.rec = i;
    rkContEvAdd(E, d);
    return;
  }
  if (isObs(ev)) return;
  if (ev >= 10 && ev <= 99) { E.bad = true; E.why = "continuous adjoint: mtime()"; return; }
  int wh, cmt, wh100, whI, wh0;
  getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) { E.bad = true; E.why = "continuous adjoint: a steady state with a lag time"; return; }
  if (!rkContEvKindOk(whI, wh0)) { E.bad = true; E.why = "continuous adjoint: an on/off record or an unsupported dose type"; return; }
  if (cmt < 0 || cmt >= E.nb) return;
  rkContEvDose(E, ind, op, i, ev, raw, cmt, whI, wh0, xout, yp);
}
// Post of a replace / multiply: the tangent rows jump too (record: z-)
static void rkContEvPostRM(rkContEv &E, double xout, double *yp) {
  if (!E.sj.rm || E.pDose < 0 || E.pRMz.empty()) return;
  rk4s_dose &d = E.doses[E.pDose];
  E.sj.jumpRM(d.type, d.cmt, d.raw, d.amt, d.pre, yp);
  rk4sEvRec r; r.kind = 3; r.cmt = d.cmt; r.t = xout; r.zm.swap(E.pRMz);
  d.ev = (int)E.sj.recs.size();
  E.sj.recs.push_back(r);
  E.pRMz.clear();
}
// Post: the S-jump of the tangent states, the event's record (+ a window switch)
static void rkContEvPostSJ(rkContEv &E, rx_solving_options_ind *ind, double xout, double *yp) {
  if (!E.sj.on) return;
  const int nb = E.nb;
  rk4sSJEv &J = E.sjE;
  J.jump(E.sj, ind, E.sub, E.eff, nb, xout, yp);   // the bolus is in yp: jump S
  if (!J.k) return;
  rk4sEvRec r;
  const int evC = J.c;
  const double dR = ind->InfusionRate[evC] - J.ir;
  bool keep = J.k == 1 && E.pDose >= 0 && E.doses[E.pDose].ev < 0;
  int di = E.pDose;
  if (J.k == 2 && dR != 0.0) {
    const size_t ordn = E.ord(xout);
    if (!J.win(E.sj, dR, xout, ordn, yp, ind->InfusionRate, r)) E.sj.bad = true;   // unpaired
    else {
      rk4s_dose d; d.step = ordn; d.cmt = evC; d.amt = 0.0; d.type = r.kind == 1 ? RK4S_DOSE_WIN_ON : RK4S_DOSE_WIN_OFF;
      rkContEvAdd(E, d);
      di = (int)E.doses.size() - 1;
      keep = true;
    }
  } else if (J.k == 1 && !keep && E.sj.dirAt(evC)) E.sj.bad = true;
  if (keep) {
    J.fin(r, ind, E.sub, E.eff, nb, nb, xout, yp);
    E.doses[di].ev = (int)E.sj.recs.size();
    E.sj.recs.push_back(r);
  }
  J.k = 0;
}
// Post of an infusion start / stop: the lagged rate change, and a fixed infusion's dF record
static void rkContEvPostRate(rkContEv &E, rx_solving_options_ind *ind, const rx_solving_options *op, double xout, double *yp) {
  const double dR = ind->InfusionRate[E.pLagCmt] - E.pIr;
  if (dR != 0.0 && op->adjDlagOff >= 0 && E.pLagWh0 == EVID0_REGULAR) {
    rk4s_dose d; d.step = E.ord(xout); d.cmt = E.pLagCmt; d.amt = dR; d.type = 9;
    rkContEvAdd(E, d);
  }
  if (dR != 0.0 && op->adjDfOff >= 0 && (E.pLagWhI == EVIDF_INF_RATE || E.pLagWhI == EVIDF_INF_DUR))
    rk4sFixedInfusionRecord(E.infus, ind, E.pLagCmt, E.pLagWhI == EVIDF_INF_DUR, dR, E.ord(xout), xout, yp, E.pKey, false);
  E.pLagCmt = -1;
}
void rkContEvPost(rx_solving_options_ind *ind, rx_solving_options *op0, int i, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->ev.on) return;
  (void)op0; (void)i;
  const rx_solving_options *op = S->O->p;   // the thread's layout
  rkContEv &E = S->ev;
  const int nb = E.nb;
  rkContEvPostRM(E, xout, yp);
  rkContEvPostSJ(E, ind, xout, yp);
  if (E.pOpen >= 0) {   // this window's own rate: the increment (overlapping windows share InfusionRate)
    rk4s_infus &f = E.infus[E.pOpen];
    f.R = ind->InfusionRate[f.cmt] - E.pIr;
    E.pOpen = -1;
  }
  if (E.pBol >= 0) {
    rxMemResize(adjointSweep, E.pFp, (size_t)nb);
    E.sjE.modelF(ind, E.sub, E.eff, nb, xout, yp, E.pFp.data());
    for (int c = 0; c < nb; ++c) E.lagRow[(size_t)E.pBol * nb + c] = E.pFm[c] - E.pFp[c];
    E.pBol = -1;
  }
  if (E.pLagCmt >= 0) rkContEvPostRate(E, ind, op, xout, yp);
}

// ---- pair terms ----
// The Hessian-vector (pair) quadratures of the seeded solve: for the directions W_a (rows of the sensitivity
// states plus the parameter unit vectors) the backward adds P_ab' = W_a' H^(lambda) W_b, H^ the Hessian of
// lambda' f.  Two routes over the same history: through the full companion (stage), and, when the
// directions' x rows are the leading states, through the x-only pair companion with the compiled sandwich
// (rk4sSandBuild / rk4sSandRun).  Needs the costate zero on every row without a known tangent; otherwise
// the subject's pair row is NaN.  The second-order event terms (rk4sEvPairs: a direction in F, lag, rate, dur or an
// initial value, replace / multiply) are added at the knots of the events; the subject's pair rows are NaN, with one
// message, when an event cannot carry them (rk4sPairEvSetup).
struct rkContPair {
  rk4sVjp pv, px;
  rk4sPairEv pev;
  rk4sEvPairS evQ;
  bool on = false, bad = false, pxOn = false;
  int nDir = 0, nBase = 0, pm = 0, hbU = 0, pmx = 0;
  std::vector<char> X;
  std::vector<int> blkOff, blkIdx;   // the costate rows by block: the x rows, then each direction's tangent rows (blkOk: they cover every row once)
  bool blkOk = false;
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
  // the event terms of a direction a dosing modifier, lag, window or initial value reads; false (with a warning)
  // when they are not covered
  bool evOk(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff, int np, double t0, const double *a0,
            const std::vector<rk4s_dose> &doses, const rk4sSJump *sjB) {
    rk4sPairEvArgs EA;
    EA.op = op; EA.ind = ind; EA.cSub = cSub; EA.eff = eff; EA.nBase = nBase; EA.np = np; EA.nDir = nDir; EA.t0 = t0; EA.a0 = a0; EA.sjB = sjB;
    if (rk4sPairEvSetup(pev, pv, EA, doses)) return true;
    rxSolveWarnPush(ind->id, "continuous adjoint: the pair terms of this subject's events (a direction in a rate or duration, a lagged or multiplied dose without an event record, a steady-state dose) are not covered; pair rows are NaN");
    return false;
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
  // blkIdx / blkOff / blkOk from the pair's tangent map
  void blocks(const rk4sAdjSt &A) {
    blkIdx.clear(); rxMemAssign(adjointSweep, blkOff, 1, 0);   // d lambda/ds = J^T lambda + coupling, d mu_a/ds = J^T mu_a: block upper triangular
    for (int c = 0; c < hbU; ++c) blkIdx.push_back(c);
    blkOff.push_back(hbU);
    for (int a = 0; a < nDir; ++a) {
      const size_t b0 = blkIdx.size();
      for (int c = 0; c < hbU; ++c) { const int ti = A.pairTan[a * nBase + c]; if (ti >= 0) blkIdx.push_back(ti); }
      if (blkIdx.size() > b0) blkOff.push_back((int)blkIdx.size());
    }
    blkOk = hbU < nBase && (int)blkIdx.size() == nBase;
    if (blkOk) { std::vector<char> seen((size_t)nBase, 0); for (int i : blkIdx) { blkOk = blkOk && !seen[i]; seen[i] = 1; } }
  }
  bool setup(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase_, int np, int eff, double t0, const double *a0,
             const std::vector<rk4s_dose> &doses, const rk4sSJump *sjB) {
    const rk4sAdjSt &A = rk4sAdj();
    blkOk = false;
    nBase = nBase_; nDir = rk4sSeedActive() ? A.pairNDir : 0;
    if (nDir == 0 || A.pairNBase != nBase || A.pairNRec > nBase) return on = false;
    pv.init(ind, cSub, nBase, np, eff, false);
    hbU = (pv.hb > 0 && pv.hb < nBase) ? pv.hb : nBase;
    on = pv.on && pv.hess && pv.hb == hbU && mapOk(A) && evOk(op, ind, cSub, eff, np, t0, a0, doses, sjB);
    if (!on) return false;
    blocks(A);
    if (pev.on) evQ.init(&pev, &pv, sjB, nDir, nBase);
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
  // the event terms at knot n of the doses before maxIdx (the pair row of the set that carries the pairs)
  void evPairs(const std::vector<rk4s_dose> &doses, size_t n, const std::vector<double> &lamR, size_t maxIdx) {
    if (on && pev.on && pc.row != NULL) evQ.run(doses, n, lamR, maxIdx, pc.row);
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
  rkContTabCache *tc = NULL;                          // the recording's tableau views (plug-ins)
  const double *Yp = NULL;                            // a plug-in's recorded stage state, in place of the history's evaluation
  bool bad = false;
  bool dec = false; double sc = 1.0, tf = 1.0;        // decoupled march: error on the costate rows only, atol scaled by sc; tolerance factor tf
  double hgI = 0.0;                                   // implicit march: step size carried
  double lastT = NAN;                                 // time of the history evaluation in Y
  // infusion windows over the knot interval kCur: the maps' forcing (modeled rate / dur, F) and the S-jump windows
  // (winCur: their indices in sjW->wins), whose forcing is the quadrature of rk4sWinForce
  const rk4sInfusMaps *infM = NULL;
  const rk4sSJump *sjW = NULL;
  const std::vector<int> *winCur = NULL;
  size_t kCur = 0;
  std::vector<double> Y, K, ys, zn, rt, at, kbP;      // primal, march stages, tolerances, costate padded to nB rows
  std::vector<double> W, Jc, ros;                     // implicit march: stage matrix, costate-column Jacobian, work vectors
  std::vector<int> piv;
  std::vector<double> bLu, bV;                        // implicit march: the stage matrix's block LUs (rkContPair::blkIdx), a block's work vector
  std::vector<int> bPiv, bOwn, bPivOff, jxs, jqs;     // their pivots; the block of each costate row; the compiled Jacobian's column ranges
  std::vector<size_t> bLuOff;                         // each block's LU (a block equal to an earlier one shares its LU)
  const rk4sKern *jk = NULL; const double *jv = NULL; bool jkBlk = false;   // the compiled dense Jacobian, its values at the step, its block fit
};
typedef void (*rkContStepFn)(rkContBwd &, double ta, double tb, double *z);

// s = -t:  d lambda/ds = J^T lambda,  d mu/ds = F_p^T lambda,  d P/ds = W' H(lambda) W; linear in z, the primal from the history
// the in-window forcing of the quadratures: modeled rate / dur / F in a window (the maps'), and the S-jump windows
// (mu += lambda[c] R_p + lambda[S_ca] R_ap, and the pair row)
static void rkContForcing(rkContBwd &B, const double *z, double *f) {
  const int nA = B.nA, np = B.np;
  if (B.infM != NULL) B.infM->forcing(B.kCur, z, nA, f + nA);
  if (B.winCur == NULL || B.winCur->empty()) return;
  const double *kb = z;
  if (nA < B.nB) { std::copy(z, z + nA, B.kbP.begin()); std::fill(B.kbP.begin() + nA, B.kbP.end(), 0.0); kb = B.kbP.data(); }
  for (int w : *B.winCur) rk4sWinForce(*B.sjW, B.sjW->wins[w], kb, nA, f + nA, B.nP > 0 ? f + nA + np : NULL, rk4sAdj().pairNDir);
}
// the right-hand side at the state B.Yp (a plug-in's recorded stage) or, when that is NULL, B.Y (the history at t);
// linear in z, so it is also the stage map kbar -> (abar, mu, pair increments) of a plug-in: every mode, the window
// forcing and the pair rows of the core work for it unchanged
static void rkContRhsAt(rkContBwd &B, double t, const double *z, double *f) {
  const double *Yv = B.Yp != NULL ? B.Yp : B.Y.data();
  const int nA = B.nA, np = B.np;
  switch (B.mode) {
  case 0:
    std::fill(f + nA, f + nA + np, 0.0);
    B.vjp->evalCols(t, Yv, z, B.nC, f, f + nA);   // one history evaluation serves every set
    break;
  case 2: {
    std::fill(f + nA + np, f + B.nz, 0.0);
    B.pr->stage(t, Yv, z, f + nA + np);
    if (B.pr->bad) { B.bad = true; std::fill(f, f + B.nz, 0.0); return; }
    const double *d = B.pr->pv.dbuf.data();
    for (int j = 0; j < nA; ++j) f[j] = d[nA + j];
    for (int p = 0; p < np; ++p) f[nA + p] = d[2 * nA + p];
    break;
  }
  default: {   // 3
    rk4sVjp &v = B.pr->px;
    std::fill(f + nA, f + nA + np, 0.0);
    v.eval(t, Yv, z, NULL, f + nA);
    const double *d = v.dbuf.data();
    for (int j = 0; j < nA; ++j) f[j] = d[nA + j];
    double *row = f + nA + np;
    std::fill(row, row + B.nP, 0.0);
    B.pr->sandwich(v, Yv, row);
  }
  }
  rkContForcing(B, z, f);
}
static void rkContHistAt(rkContBwd &B, double t) {   // B.Y = the history at t
  if (t == B.lastT) return;
  const rkContHist &H = *B.H;
  size_t a = B.step;
  while (a > B.i0 && t < H.lo[a]) --a;
  while (a + 1 < B.i1 && t > H.hi[a]) ++a;
  B.step = a;
  H.eval(a, t, B.Y.data(), B.nB);
  B.lastT = t;
}
static void rkContRhs(rkContBwd &B, double t, const double *z, double *f) {
  rkContHistAt(B, t);
  rkContRhsAt(B, t, z, f);
}
// The costate system's matrix A(t) (nz x nA, column-major in J) in one call of the compiled dense Jacobian (rk4sVjp::jac), in place of
// nA unit-vector calls of the right-hand side.  Mode 0 without window / infusion forcing (which the unit calls would include) only;
// NULL when that does not hold.  *vals: the kernel's output (valid until the next call), indexed by the kernel's jcs / jrow / jk.
static const rk4sKern *rkContJacKern(const rkContBwd &B) {
  if (B.mode != 0 || B.nC != 1 || B.nA != B.nB || B.Yp != NULL || B.vjp == NULL) return NULL;
  if ((B.winCur != NULL && !B.winCur->empty()) || (B.infM != NULL && B.infM->active(B.kCur))) return NULL;
  return B.vjp->jacKern();
}
static const double *rkContJacAt(rkContBwd &B, double t, double *J) {
  rkContHistAt(B, t);
  const rk4sKern &k = rk4sAdj().kern[4];
  const double *o = B.vjp->jac(t, B.Y.data());
  std::fill(J, J + (size_t)B.nz * B.nA, 0.0);
  for (int c = 0; c < B.nA; ++c) for (int e = k.jcs[c]; e < k.jcs[c + 1]; ++e) J[(size_t)c * B.nz + k.jrow[e]] = o[k.jk[e]];
  return o;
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
  // (a retrace step has sized K on its own: the stage buffers are checked each)
  if ((int)B.K.size() < 12 * nz || (int)B.zn.size() < nz) { rxMemResize(adjointSweep, B.K, 12 * (size_t)nz); rxMemResize(adjointSweep, B.ys, (size_t)nz); rxMemResize(adjointSweep, B.zn, (size_t)nz); }
  double t = tb;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double te = j == B.i0 ? ta : std::max(H.lo[j], ta);
    B.step = j;
    rxAdjCovStepScope covStep(H.lo[j], H.hi[j] - H.lo[j]);   // a locf / nocb covariate at the step's end is the step's own value, as in the forward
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

// the retrace plug-ins: one file each, one registration point (rkContPlugAdd)
#include "adjRetraceRK.h"

// ---- LSODA histories: the backward mirrors the forward's recorded method ----
// Decoupled march over an Adams run: adaptive dop853 over the whole run, free of the forward's step boundaries
// (the history is evaluated by the cursor in rkContRhs); the error is that of the costate rows only, with the
// atol scaled by the costate's size and the tolerance factor decTol (the forward's own error is far above what
// dop853 resolves at its tolerance).  The step size guess is carried (B.hg).
// dop853 stays: the march is at its floor of ~3 steps per run (the Nordsieck history is only C0 at every forward step, so
// neither decTol (3 .. 3000) nor the quadrature tolerance moves the step count), and the cheaper explicit pairs (Dormand-Prince
// 5(4), Cash-Karp 5(4), Tsitouras 5(4), Bogacki-Shampine 3(2); 3-6 VJPs per step) need 1.5-30x the instructions at the same
// gradient agreement with the forward sensitivities (callgrind, theo and qs4).
static double rkContMaxAbs(const double *z, int n) {
  double m = 0.0;
  for (int j = 0; j < n; ++j) m = std::max(m, std::fabs(z[j]));
  return m;
}
// the decoupled march's stage buffers, each by its own size (a retrace step leaves K larger and ys / zn empty)
static void rkContDecBufs(rkContBwd &B, int nz) {
  if ((int)B.K.size() >= 12 * nz && (int)B.zn.size() >= nz) return;
  rxMemResize(adjointSweep, B.K, 12 * (size_t)nz); rxMemResize(adjointSweep, B.ys, (size_t)nz); rxMemResize(adjointSweep, B.zn, (size_t)nz);
}
static void rkContMarchDec(rkContBwd &B, double ta, double tb, double *z) {
  const int nz = B.nz;
  rkContDecBufs(B, nz);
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

// rkContRos3 helpers.  The compiled Jacobian's column ranges: per column c, jxs[c] starts the rows >= hx and jqs[c] the quadrature
// rows (>= nA); true when its nonzeros respect the block structure (B.bOwn), checked once since its structural zeros are fixed
static bool rkContJacSplit(rkContBwd &B, const rk4sKern *jk, int hx, bool blkOn) {
  const int nA = B.nA;
  rxMemResize(adjointSweep, B.jxs, (size_t)nA); rxMemResize(adjointSweep, B.jqs, (size_t)nA);
  for (int c = 0; c < nA; ++c) {
    int e = jk->jcs[c];
    while (e < jk->jcs[c + 1] && jk->jrow[e] < hx) ++e;
    B.jxs[c] = e;
    while (e < jk->jcs[c + 1] && jk->jrow[e] < nA) ++e;
    B.jqs[c] = e;
  }
  bool jkBlk = blkOn;
  for (int c = 0; jkBlk && c < nA; ++c)
    for (int e = B.jxs[c]; jkBlk && e < B.jqs[c]; ++e) jkBlk = B.bOwn[jk->jrow[e]] == B.bOwn[c];
  return jkBlk;
}
// y[row] += c A x over the rows of columns [j0, nA) in [lo(j), hi(j)): the nonzero entries (values jv) of the compiled Jacobian
static void rkContSpMul(const rk4sKern *jk, const double *jv, int nA, const double *x, double c, double *y,
                        const int *lo, const int *hi, int j0) {
  for (int j = j0; j < nA; ++j) {
    const double a = c * x[j];
    if (a == 0.0) continue;
    const int e0 = lo != NULL ? lo[j] : jk->jcs[j], e1 = hi != NULL ? hi[j] : jk->jcs[j + 1];
    for (int e = e0; e < e1; ++e) y[jk->jrow[e]] += a * jv[jk->jk[e]];
  }
}
// block b's matrix equals block c's (the tangent blocks repeat J_x): its LU is shared
static bool rkContBlkSame(const rkContPair *P, const double *J, int nz, int b, int c) {
  const int ob = P->blkOff[b], oc = P->blkOff[c], sz = P->blkOff[b + 1] - ob;
  if (P->blkOff[c + 1] - oc != sz) return false;
  for (int j = 0; j < sz; ++j) for (int i = 0; i < sz; ++i)
    if (J[(size_t)P->blkIdx[ob + j] * nz + P->blkIdx[ob + i]] != J[(size_t)P->blkIdx[oc + j] * nz + P->blkIdx[oc + i]]) return false;
  return true;
}
// ROS3P's pieces.  J: the nz x nA costate columns of the linear right-hand side at s, by unit-vector calls (the
// pair companion takes costates on rows with a tangent only; the others stay zero); f0 = J z.  false: the
// right-hand side failed
static bool rkRos3Jac(rkContBwd &B, double s, const double *z, double *J, double *ze, double *f0, int nz, int nA) {
  if (B.jk != NULL) {   // one call of the compiled dense Jacobian; f0 over its nonzeros
    B.jv = rkContJacAt(B, -s, J);
    std::fill(f0, f0 + nz, 0.0);
    rkContSpMul(B.jk, B.jv, nA, z, 1.0, f0, NULL, NULL, 0);
    return true;
  }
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
// The stage matrix I - g h J_lam of the lean system is block upper triangular (rkContPair::blkIdx): a direction's tangent
// rows depend on that direction's rows only, so it is factored per block (x rows, then each direction) instead of as one
// nA x nA matrix.  Whether the march can use the blocks; sizes their LUs and maps each costate row to its block.
static bool rkRos3BlkPrep(rkContBwd &B, int nA) {
  const rkContPair *P = B.pr;
  if (P == NULL || !P->blkOk || nA != B.nB || B.nC != 1) return false;
  const int nBlk = (int)P->blkOff.size() - 1;
  size_t nl = 0; int mx = 0;
  for (int b = 0; b < nBlk; ++b) { const int sz = P->blkOff[b + 1] - P->blkOff[b]; nl += (size_t)sz * sz; mx = std::max(mx, sz); }
  rxMemResize(adjointSweep, B.bLu, nl); rxMemResize(adjointSweep, B.bV, (size_t)mx);
  rxMemResize(adjointSweep, B.bPiv, (size_t)nA); rxMemResize(adjointSweep, B.bOwn, (size_t)nA);
  rxMemResize(adjointSweep, B.bLuOff, (size_t)nBlk); rxMemResize(adjointSweep, B.bPivOff, (size_t)nBlk);
  for (int b = 0; b < nBlk; ++b) for (int o = P->blkOff[b]; o < P->blkOff[b + 1]; ++o) B.bOwn[P->blkIdx[o]] = b;
  return true;
}
// the zero blocks are exact zeros of the companion's output (else the dense LU)
static bool rkRos3BlkStruct(const rkContBwd &B, const double *J, int nz, int nA) {
  if (B.jk != NULL) return B.jkBlk;   // (the kernel's structural zeros: checked once)
  const rkContPair *P = B.pr;
  const int nBlk = (int)P->blkOff.size() - 1;
  for (int b = 1; b < nBlk; ++b)
    for (int o = P->blkOff[b]; o < P->blkOff[b + 1]; ++o)
      for (int j = 0; j < nA; ++j) if (B.bOwn[j] != b && J[(size_t)j * nz + P->blkIdx[o]] != 0.0) return false;
  return true;
}
// an earlier block with its own LU whose matrix equals block b's (the tangent blocks repeat J_x), else -1
static int rkRos3BlkRep(const rkContBwd &B, const rkContPair *P, const double *J, int nz, int b) {
  for (int c = 0; c < b; ++c) if (B.bPivOff[c] == P->blkOff[c] && rkContBlkSame(P, J, nz, b, c)) return c;
  return -1;
}
// the LU of each diagonal block of I - gh J_lam (shared by equal blocks); false when one is singular
static bool rkRos3BlkFactor(rkContBwd &B, const double *J, double gh, int nz) {
  const rkContPair *P = B.pr;
  const int nBlk = (int)P->blkOff.size() - 1;
  size_t off = 0;
  for (int b = 0; b < nBlk; ++b) {
    const int o0 = P->blkOff[b], sz = P->blkOff[b + 1] - o0;
    const int rep = rkRos3BlkRep(B, P, J, nz, b);
    if (rep >= 0) { B.bLuOff[b] = B.bLuOff[rep]; B.bPivOff[b] = B.bPivOff[rep]; continue; }
    double *M = B.bLu.data() + off;
    for (int r = 0; r < sz; ++r)
      for (int c = 0; c < sz; ++c) M[(size_t)r * sz + c] = (r == c) - gh * J[(size_t)P->blkIdx[o0 + c] * nz + P->blkIdx[o0 + r]];
    if (!luFactor(M, sz, B.bPiv.data() + o0)) return false;
    B.bLuOff[b] = off; B.bPivOff[b] = o0;
    off += (size_t)sz * sz;
  }
  return true;
}
static void rkRos3BlkSolveOne(rkContBwd &B, int b, double *k) {
  const rkContPair *P = B.pr;
  const int o0 = P->blkOff[b], sz = P->blkOff[b + 1] - o0;
  double *v = B.bV.data();
  for (int r = 0; r < sz; ++r) v[r] = k[P->blkIdx[o0 + r]];
  luSolve(B.bLu.data() + B.bLuOff[b], sz, B.bPiv.data() + B.bPivOff[b], v);
  for (int r = 0; r < sz; ++r) k[P->blkIdx[o0 + r]] = v[r];
}
// k = W^-1 k by the blocks: the tangent blocks, then the x rows with the coupling moved to the right
static void rkRos3BlkSolve(rkContBwd &B, const double *J, double *k, double gh, int nz, int nA) {
  const rkContPair *P = B.pr;
  const int nBlk = (int)P->blkOff.size() - 1;
  for (int b = 1; b < nBlk; ++b) rkRos3BlkSolveOne(B, b, k);
  if (B.jk != NULL) { rkContSpMul(B.jk, B.jv, nA, k, gh, k, B.jk->jcs.data(), B.jxs.data(), P->blkOff[1]); rkRos3BlkSolveOne(B, 0, k); return; }
  for (int i = 0; i < P->blkOff[1]; ++i) {
    double a = 0.0;
    for (int j = P->blkOff[1]; j < nA; ++j) a += J[(size_t)j * nz + i] * k[j];
    k[i] += gh * a;
  }
  rkRos3BlkSolveOne(B, 0, k);
}
// k = (I - g h J)^-1 r: the lambda rows by the LU (by blocks when blk), the quadrature rows by substitution
static void rkRos3Solve(rkContBwd &B, const double *W, const double *J, const double *r, double *k, double gh, int nz, int nA,
                        bool blk) {
  std::copy(r, r + nz, k);
  if (blk) rkRos3BlkSolve(B, J, k, gh, nz, nA);
  else luSolve(W, nA, B.piv.data(), k);
  if (B.jk != NULL) { std::copy(r + nA, r + nz, k + nA); rkContSpMul(B.jk, B.jv, nA, k, gh, k, B.jqs.data(), NULL, 0); return; }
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
// I - g h J_lam's LU: by blocks when blk, else the dense one into W; false when singular
static bool rkRos3Factor(rkContBwd &B, double *W, const double *J, double gh, int nz, int nA, bool blk) {
  if (blk) return rkRos3BlkFactor(B, J, gh, nz);
  rkRos3W(W, J, gh, nz, nA);
  return luFactor(W, nA, B.piv.data());
}
// the three stages of one step of size h at s (blkOn: the stage matrix may be factored by blocks): 0, 1 when
// I - g h J_lam is singular, -1 when the right-hand side failed
static int rkRos3Stages(rkContBwd &B, double s, double h, const double *z, double *k1, double *k2, double *k3, bool blkOn) {
  const int nz = B.nz, nA = B.nA;
  const double g = 0.7886751345948129, g2 = g - 1.0, g3 = -1.0773502691896258, G21 = -1.0, G31 = -g, G32 = g3;
  double *f0 = &B.ros[0], *f1 = f0 + nz, *ft = f1 + nz, *r = k3 + nz, *zt = r + nz, *ze = zt + nz, *ra = ze + nz;
  double *J = B.Jc.data(), *W = B.W.data();
  if (!rkRos3Jac(B, s, z, J, ze, f0, nz, nA)) return -1;   // f linear: f0 = J z_lam
  const double d = 1e-3 * h;                                // f_s by a forward difference in s
  rkContRhs(B, -(s + d), z, ft);
  for (int i = 0; i < nz; ++i) ft[i] = (ft[i] - f0[i]) / d;
  const bool blk = blkOn && rkRos3BlkStruct(B, J, nz, nA);
  if (!rkRos3Factor(B, W, J, g * h, nz, nA, blk)) return 1;
  // k_i solves k_i = r_i + g h J k_i, so h J k_i = (k_i - r_i) / g: the later right-hand sides take it from the solves
  // (k and r are kept) instead of multiplying by J
  for (int i = 0; i < nz; ++i) ra[i] = r[i] = h * f0[i] + g * h * h * ft[i];
  rkRos3Solve(B, W, J, r, k1, g * h, nz, nA, blk);
  for (int i = 0; i < nz; ++i) zt[i] = z[i] + k1[i];
  rkContRhs(B, -(s + h), zt, f1);
  for (int i = 0; i < nz; ++i) r[i] = h * f1[i] + g2 * h * h * ft[i] + (G21 / g) * (k1[i] - ra[i]);
  std::copy(r, r + nz, f0);   // (f0 is free: r_2)
  rkRos3Solve(B, W, J, r, k2, g * h, nz, nA, blk);
  for (int i = 0; i < nz; ++i) r[i] = h * f1[i] + g3 * h * h * ft[i] + (G31 / g) * (k1[i] - ra[i]) + (G32 / g) * (k2[i] - f0[i]);
  rkRos3Solve(B, W, J, r, k3, g * h, nz, nA, blk);
  return 0;
}

// ROS3P (Lang and Verwer 2001: 3 stages, L-stable, order 3(2), exact Jacobian) for the linear costate system
// z' = f(s, z), s = -t.  J is the nz x nA block of the costate columns (nA unit-vector calls of the right-hand
// side); one LU of I - gamma h J_lam per step serves the three stages (linear: no Newton) and the quadrature
// rows are solved by substitution.  Integrates z over [sa, sb]; false when the step count or the step
// control runs out.
static bool rkContRos3(rkContBwd &B, double sa, double sb, double *z) {
  const int nz = B.nz, nA = B.nA;
  rxMemResize(adjointSweep, B.ros, 10 * (size_t)nz); rxMemResize(adjointSweep, B.Jc, (size_t)nz * nA);
  rxMemResize(adjointSweep, B.W, (size_t)nA * nA); rxMemResize(adjointSweep, B.piv, (size_t)nA);
  const bool blkOn = rkRos3BlkPrep(B, nA);
  B.jk = rkContJacKern(B); B.jv = NULL;   // the compiled dense Jacobian (one kernel call per step), when there is one
  B.jkBlk = B.jk != NULL && rkContJacSplit(B, B.jk, blkOn ? B.pr->blkOff[1] : 0, blkOn);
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
    const int st = rkRos3Stages(B, s, h, z, k1, k2, k3, blkOn);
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

// the static backward-method table: the stepper of a history.  A property of the configuration and of the
// recorded history, never of the problem being solved:
//   forward                                           backward = "retrace" (default)   backward = "generic"
//   explicit Runge-Kutta with a tableau (dop853, ...) retrace-RK                       generic walk
//   LSODA (liblsoda)                                  the mirror of its recorded steps  the mirror
//   Rosenbrock / implicit RK (ros4, radau, sdirk)     the mirror (linearly implicit march) the mirror
//   every other forward                               generic walk                     generic walk
// The retrace record is made (or not) when the forward starts (rkContBegin), so a history either has the stage
// data of every step or is walked by the generic table row; steps that cannot be retraced are reported, not walked.
struct rkContBwdRow { rkContStepFn step; const rkContPlug *plug; };
static rkContBwdRow rkContBwdFor(const rkContHist &H) {
  if (H.plug != NULL && H.xw > 0) return {H.plug->step, H.plug};
  return {H.nStep() > 0 && (H.nq[0] >= 0 || H.bdf[0] != 0) ? rkContMarchMirror : rkContMarch, NULL};
}

// whether the model reads the dose-history state (tad, tlast, tfirst, dose, podo ...): its right-hand side at an
// occupied state changes when that state is shifted
static bool rkContReadsDoseHist(rkContSink &S, rx_solving_options_ind *ind, double t) {
  rkContEv &E = S.ev;
  const int nb = S.nb, ncmt = getRxSolve_()->op->neq + getRxSolve_()->op->extraCmt;
  if (E.sjE.fn == NULL || ind->tlastS == NULL) return false;
  std::vector<double> y((size_t)nb, 0.0), f0((size_t)nb), f1((size_t)nb), keep(3 + 3 * (size_t)ncmt), mod;
  for (int i = 0; i < nb; ++i) y[i] = 1.0 + 0.37 * i;   // a state with every compartment occupied
  rkContDoseGet(ind, ncmt, keep.data());
  mod = keep;
  for (double &v : mod) if (!ISNAN(v)) v = 1.37 * v + 0.37;
  E.sjE.modelF(ind, E.sub, E.eff, nb, t, y.data(), f0.data());
  rkContDoseSet(ind, ncmt, mod.data());
  E.sjE.modelF(ind, E.sub, E.eff, nb, t, y.data(), f1.data());
  rkContDoseSet(ind, ncmt, keep.data());
  for (int i = 0; i < nb; ++i) if (f0[i] != f1[i] && !(ISNAN(f0[i]) && ISNAN(f1[i]))) return true;
  return false;
}
static void rkContDeclined(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, const char *why) {
  rk4sRefuse(op, ind, nBase, np, op->adjSensOff, why);
}

// ---- steady state ----
// The state z of a ss dose is the fixed point of its period map z = G(z, p) (bolus: G = Phi_ii + dose; infusion:
// Phi_off o Phi_on; continuous infusion: f(z) + R e = 0).  With lambda the costate at z (after the dose),
// nu = (I - M^T)^-1 lambda, M = dPhi/dz on the period (continuous infusion: nu = -J^-T lambda), and the gradient gains the
// period's backward quadrature from nu (mu += F_p^T nu over the period; the pair set adds its quadratures the same way).
// M^T e_j is one backward period march of the same engine; the period's history is a forward re-solve from z (dop853 at the
// subject's tolerances), so the gradient carries the ss solver's tolerance.  ss = 1 resets the state before the dose
// (lambda := 0), ss = 2 adds z.  (I - M^T) is factored once per event and costate size by the solver's own LU (luFactor).
struct rkContSsLu { bool ok = false; std::vector<double> A; std::vector<int> piv; };
struct rkContSsData {
  rkContHist H;                          // the period (kinds 0 / 1) or a constant state (kind 2)
  rkContSsLu lu[2];                      // (I - M^T) or J^T: all states, the pair set's leading states
};

// a constant state (kind 2): one flat step
static void rkContSsFlat(const rkContSsEv &E, int nb, rkContHist &Hp) {
  Hp.add(E.t, E.t + 1.0, E.t, 1.0, -3, 6 * (size_t)nb);
  double *c = &Hp.c[0];
  for (int i = 0; i < nb; ++i) { c[i] = E.z0[i]; c[nb + i] = 0.0; c[2 * nb + i] = 0.0; c[3 * nb + i] = E.z0[i]; c[4 * nb + i] = 0.0; c[5 * nb + i] = 0.0; }
  Hp.seal();
}
// the forward re-solve of one period from y (dop853 at the subject's tolerances, recording into the current sink):
// bolus kind 0 one phase of ii, infusion kind 1 the on and off phases; NULL or a reason
static const char *rkContSsSolve(const rkContSsEv &E, t_dydt fn, rx_solving_options_ind *ind, int nb, int nIr, long mxstep,
                                 const double *rt2, const double *at2, std::vector<double> &y) {
  int neqv[2] = {E.neq0, E.neq1};
  std::vector<int> ic;
  if (nb < E.neq0) { rxMemResize(adjointSweep, ic, nb); for (int q = 0; q < nb; ++q) ic[q] = q; }
  double t = E.t;
  const int nPh = E.kind == 0 ? 1 : 2;
  for (int ph = 0; ph < nPh; ++ph) {
    const double d = E.kind == 0 ? E.ii : (ph == 0 ? E.dur : E.dur2);
    if (!(d > 0.0)) continue;
    if (E.kind == 1 && E.cmt >= 0 && E.cmt < nIr) ind->InfusionRate[E.cmt] = ph == 0 ? E.rate : E.rate2;
    double hNext = 0.0;
    const int idid = dop853Next(neqv, fn, t, y.data(), t + d, (double *)rt2, (double *)at2, 1, rkContDopOut, 2, NULL, DBL_EPSILON, 0, 0, 0, 0,
                                ind->HMAX, 0.0, mxstep, 1, -1, nb, ic.empty() ? NULL : ic.data(), (int)ic.size(), NULL, ind->id, NULL, &hNext);
    if (idid <= 0) return "the steady-state period did not integrate";
    t += d;
  }
  return NULL;
}
// the forward's infusion rates and ss flag around a period re-solve (zero rates, doSS on), with its ss clock
struct rkContSsForward {
  rx_solving_options_ind *ind;
  std::vector<double> ir;
  int doSS;
  rkContSsClock clk;
  rkContSsForward(rx_solving_options_ind *i, const rkContSsEv &E, int nIr)
    : ind(i), ir(i->InfusionRate, i->InfusionRate + nIr), doSS(i->doSS), clk(i, E) {
    std::fill(i->InfusionRate, i->InfusionRate + nIr, 0.0);
    i->doSS = 1;
  }
  ~rkContSsForward() { std::copy(ir.begin(), ir.end(), ind->InfusionRate); ind->doSS = doSS; }
};
// the period's history [t, t + T] of the leading nb states; the closing error (relative to the state's size) in mis; NULL or a reason
static const char *rkContSsPeriod(const rkContSsEv &E, t_dydt fn, rx_solving_options *op, rx_solving_options_ind *ind, int nb,
                                  long mxstep, rkContHist &Hp, double &mis) {
  mis = 0.0;
  Hp = rkContHist(); Hp.nb = nb;
  if (E.kind == 2) { rkContSsFlat(E, nb, Hp); return NULL; }
  const int n = E.neq0;
  std::vector<double> y(E.z0.begin(), E.z0.begin() + n); rxMemResize(adjointSweep, y, (size_t)n + 4, 0.0);
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  if (rt2 == NULL || at2 == NULL) return "no tolerances";
  rkContSink Sk; Sk.nb = nb; Sk.H.nb = nb; Sk.kind = 0;
  const char *err;
  {
    rkContSsForward fw(ind, E, op->neq + op->extraCmt);
    rkContSinkRef() = &Sk;
    err = rkContSsSolve(E, fn, ind, nb, op->neq + op->extraCmt, mxstep, rt2, at2, y);
    rkContSinkRef() = NULL;
  }
  if (err != NULL) return err;
  Hp = std::move(Sk.H); Hp.nb = nb;
  if (Hp.nStep() == 0) return "an empty steady-state period";
  Hp.seal();
  double sc = 0.0, df = 0.0;
  for (int i = 0; i < nb; ++i) { sc = std::max(sc, std::fabs(E.ref[i])); df = std::max(df, std::fabs(y[i] - E.ref[i])); }
  mis = df / (sc + 1e-12);
  return NULL;
}

// The dose blocks as each dose record saw them: calc_lhs refreshes the covariates of record ind->idx, with the
// record's own newind.  dF of a bolus / replace / multiply is kept per dose (db.dFd); a lag, a rate or duration
// block, or an infusion's dF, that differs from the first-record block the maps were built from is not supported
// (false).  Nothing to do without covariates.
// one dose record's blocks (calc_lhs at the record) against the first record's (rkContDoseBlocksAt)
struct rkContBlockCk {
  const rx_solving_options *op;
  rx_solving_options_ind *ind;
  rk4s_doseBlocks &db;
  const rk4sInfusMaps &infM;
  int len;
  bool dF, dL, dR;
  rkContBlockCk(const rx_solving_options *op_, rx_solving_options_ind *ind_, rk4s_doseBlocks &db_, const rk4sInfusMaps &infM_, int len_)
    : op(op_), ind(ind_), db(db_), infM(infM_), len(len_) {
    dF = op->adjDfOff >= 0; dL = op->adjDlagOff >= 0 && db.haveLag; dR = op->adjDrateOff >= 0 && infM.dRate != NULL;
  }
  bool any() const { return dF || dL || dR; }
  bool differs(int off, const double *ref) const {
    for (int q = 0; q < len; ++q) if (!(ind->lhs[off + q] == ref[q])) return true;
    return false;
  }
  // record i (dose doseIx of the list, -1: none): keep its dF; false when a block that may not vary does
  bool rec(int i, int doseIx) {
    if (doseIx >= 0 && dF) rxMemAssign(adjointSweep, db.dFd[doseIx], ind->lhs + op->adjDfOff, ind->lhs + op->adjDfOff + len);
    else if (dF && infM.dF != NULL && i > 0 && differs(op->adjDfOff, infM.dF)) return false;
    if (i == 0) return true;
    return !((dL && differs(op->adjDlagOff, db.lag())) || (dR && differs(op->adjDrateOff, infM.dRate)));
  }
};
// per record: its dose in the list (bolus, replace, multiply, infusion record), -1 none
static void rkContDoseOf(const std::vector<rk4s_dose> &doses, int nT, std::vector<int> &doseOf) {
  rxMemAssign(adjointSweep, doseOf, (size_t)nT, -1);
  for (const rk4s_dose &d : doses) if (d.rec >= 0 && d.rec < nT && d.idx >= 0 && d.type != 3) doseOf[d.rec] = d.idx;
}
static bool rkContDoseBlocksAt(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, const std::vector<double> &recT,
                               const std::vector<rk4s_dose> &doses, int len, rk4s_doseBlocks &db, const rk4sInfusMaps &infM) {
  if (!op->do_par_cov || op->ncov == 0) return true;
  rkContBlockCk C(op, ind, db, infM, len);
  if (!C.any()) return true;
  const int nT = ind->n_all_times, idx0 = ind->idx, ni0 = ind->_newind;
  std::vector<int> doseOf;
  rkContDoseOf(doses, nT, doseOf);
  if (C.dF) rxMemAssign(adjointSweep, db.dFd, doses.size(), std::vector<double>());
  std::vector<double> a(rxEffNeq(ind, op), 0.0);
  bool ok = true;
  for (int i = 0; i < nT && ok; ++i) {
    const int ev = getEvid(ind, ind->ix[i]);
    if (isObs(ev) || ev == 3 || !isDose(ev)) continue;
    ind->idx = i; ind->_newind = i == 0 ? 1 : 2;
    calc_lhs(cSub, recT[i], a.data(), ind->lhs);
    ok = C.rec(i, doseOf[i]);
  }
  ind->idx = idx0; ind->_newind = ni0;
  return ok;
}

// extra (pushed) doses other than a steady-state infusion's rate switches (identity jumps of the costate)
static bool rkContExtraDoses(const rx_solving_options_ind *ind, const rkContSink &S) {
  if (ind->extraDoseN == NULL || ind->extraDoseN[0] <= 0) return false;
  if (S.ss.empty()) return true;
  for (int k = 0; k < ind->extraDoseN[0]; ++k) {
    int wh, cmt, wh100, whI, wh0;
    getWh(ind->extraDoseEvid[k], &wh, &cmt, &wh100, &whI, &wh0);
    if (whI != EVIDF_INF_RATE && whI != EVIDF_INF_DUR) return true;
  }
  return false;
}
// the static declines (NULL: none)
static const char *rkContStaticWhy(const rx_solve *rx, const rx_solving_options *op, const rx_solving_options_ind *ind,
                                   const rkContSink &S) {
  if (S.coarse) return "continuous adjoint: the solver records no step history (or, for ros6, iiic6 and radauiia5, one too coarse for a stiff rate)";
  if (S.ev.bad) return S.ev.why != NULL ? S.ev.why : "continuous adjoint: unsupported event";
  if (S.ssBad != NULL) return S.ssBad;
  if (op->hasDelay) return "continuous adjoint: delay()";
  if (rkContExtraDoses(ind, S)) return "continuous adjoint: extra (pushed) doses";
  if (rx->nMtime > 0) return "continuous adjoint: mtime()";
  if (op->numLin + op->numLinSens + op->numLinCarry > 0) return "continuous adjoint: linCmt()";
  return NULL;
}

// the knot grid: every record's time (the time the forward used); a record's knot and the doses recorded before it
struct rkContRecs {
  std::vector<double> knots;
  std::vector<size_t> boundary, boundaryDose;
  int nKnot = 0;
  size_t nStep() const { return nKnot > 0 ? (size_t)(nKnot - 1) : 0; }
  size_t knotOf(double t) const {
    const int k = (int)(std::lower_bound(knots.begin(), knots.end(), t - 16.0 * DBL_EPSILON * (1.0 + fabs(t))) - knots.begin());
    return (size_t)(k < nKnot ? k : nKnot - 1);
  }
  double t0() const { return nKnot > 0 ? knots[0] : 0.0; }
};
// the knot grid of the recorded times; NULL or the decline reason
static const char *rkContKnots(const rkContEv &E, int nT, rkContRecs &R) {
  for (int i = 0; i < nT; ++i)
    if (std::isnan(E.recT[i])) return "continuous adjoint: a record the forward did not reach";
  std::vector<double> kn(E.recT.begin(), E.recT.begin() + nT);
  std::sort(kn.begin(), kn.end());
  for (double t : kn)
    if (R.knots.empty() || t - R.knots.back() > 16.0 * DBL_EPSILON * (1.0 + fabs(t))) R.knots.push_back(t);
  R.nKnot = (int)R.knots.size();
  rxMemAssign(adjointSweep, R.boundary, (size_t)nT, 0); rxMemAssign(adjointSweep, R.boundaryDose, (size_t)nT, 0);
  for (int i = 0; i < nT; ++i) { R.boundary[i] = R.knotOf(E.recT[i]); R.boundaryDose[i] = E.obsDose[i]; }
  return NULL;
}
// the events on the knot grid: an event's step is its knot (doses, infusions and the S-jump windows)
static void rkContEvKnots(rkContEv &E, const rkContRecs &R, std::vector<rk4s_dose> &doses, std::vector<rk4s_infus> &infus,
                          bool sjOn) {
  doses = E.doses;
  for (rk4s_dose &d : doses) d.step = R.knotOf(E.evT[d.step]);
  infus = E.infus;
  for (rk4s_infus &f : infus) {
    f.onStep = R.knotOf(E.evT[f.onStep]);
    if (f.offStep != (size_t)-1) f.offStep = R.knotOf(E.evT[f.offStep]);
  }
  if (!sjOn) return;
  for (rk4sWin &W : E.sj.wins) {
    W.on = R.knotOf(E.evT[W.on]);
    if (W.off != (size_t)-1) W.off = R.knotOf(E.evT[W.off]);
  }
}
// history range of every knot interval; no recorded steps: the forward did not integrate there (a reset record is
// not solved up to), fine while the costate is zero there, a failure otherwise (gap)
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

// the event maps (the discrete sweep's own, on the knot grid): dF/dp, dlag/dp, the lag rows, the infusion windows
struct rkContEvMaps {
  std::vector<double> Ascr, lagDfV;
  rk4s_doseBlocks db;
  rk4sInfusMaps infM;
  std::vector<std::vector<int> > winL;   // the S-jump windows of each knot interval
  bool winOn = false;                    // an infusion into a window state takes the windows' forcing and moving end
  const double *lagDf() const { return lagDfV.empty() ? NULL : lagDfV.data(); }
  // a window-forced interval: the forcing is written for one costate
  bool forced(size_t k) const {
    return (!infM.fAny.empty() && infM.fAny[k]) || (winOn && k < winL.size() && !winL[k].empty());
  }
  const std::vector<int> *winAt(size_t k) const { return winOn && k < winL.size() ? &winL[k] : NULL; }
};
// a modeled F, lag, rate or duration moves a ss dose's state with the parameters (not covered); read at each ss
// dose's own record (its covariates), as the forward's ss solve did
static bool rkContSsMoves(const rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                          const std::vector<rkContSsEv> &ss, std::vector<double> &Ascr) {
  if (ss.empty()) return false;
  const int offs[4] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDtauOff};
  const int idx0 = ind->idx, ni0 = ind->_newind;
  bool moves = false;
  for (size_t e = 0; !moves && e < ss.size(); ++e) {
    ind->idx = ss[e].rec; ind->_newind = ss[e].rec == 0 ? 1 : 2;
    calc_lhs(cSub, ss[e].t, Ascr.data(), ind->lhs);
    for (int b = 0; !moves && b < 4; ++b) {
      if (offs[b] < 0) continue;
      const size_t len = (size_t)nBase * np * (b == 3 ? nBase : 1);
      for (size_t q = 0; !moves && q < len; ++q) moves = ind->lhs[offs[b] + q] != 0.0;
    }
  }
  ind->idx = idx0; ind->_newind = ni0;
  return moves;
}
static const char *rkContEvMapsBuild(rkContEvMaps &M, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff,
                                     int nBase, int np, const rkContRecs &R, const rkContEv &E, rk4sSJump *sj,
                                     std::vector<rk4s_dose> &doses, const std::vector<rk4s_infus> &infus, rk4sVjp &vjp,
                                     const std::vector<rkContSsEv> &ss) {
  rxMemAssign(adjointSweep, M.Ascr, (size_t)eff, 0.0);
  M.lagDfV = E.lagRow;
  M.db.fill(cSub, ind, op, R.t0(), M.Ascr.data(), doses, op->adjDfOff, nBase * np);
  if (rkContSsMoves(op, ind, cSub, nBase, np, ss, M.Ascr)) return "continuous adjoint: a steady state with a modeled F, lag, rate or duration";
  if (sj != NULL && !rk4sSJBuildEv(*sj, vjp, doses, M.db.lag(), M.lagDfV, nBase, np)) return "continuous adjoint: a moving dose without an event record";
  if (rk4sLagUnres(doses, M.db.lag(), M.lagDfV, (size_t)R.nKnot, nBase, np)) return rk4sLagWhy;
  M.winOn = sj != NULL && sj->win;
  std::vector<rk4s_infus> infusKeep;
  if (M.winOn) {
    for (const rk4s_infus &f : infus) if (!sj->winAt(f.cmt)) infusKeep.push_back(f);
    rk4sWinSteps(*sj, R.nStep(), M.winL);
  }
  rk4s_rec recT0; rxMemAssign(adjointSweep, recT0.t0, 1, R.t0());
  rk4sBuildInfusMaps(op, ind, cSub, recT0, M.winOn ? infusKeep : infus, nBase, np, (size_t)R.nKnot, M.Ascr, M.infM);
  if (!rkContDoseBlocksAt(op, ind, cSub, E.recT, doses, nBase * np, M.db, M.infM)) return "continuous adjoint: a modeled lag, rate or duration that varies between dose records";
  return NULL;
}
// an observation at the stop of an infusion whose end moves with the parameters (modeled rate / duration, a data
// rate with a modeled F, or a modeled lag): the derivative there is one-sided
static bool rkContObsAtMovingStop(const rx_solving_options *op, rx_solving_options_ind *ind, const rkContRecs &R,
                                  const std::vector<rk4s_infus> &infus, const rk4s_doseBlocks &db) {
  std::vector<char> obsK((size_t)std::max(R.nKnot, 1), 0);
  for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) obsK[R.boundary[i]] = 1;
  for (const rk4s_infus &f : infus) {
    if (f.offStep >= obsK.size() || !obsK[f.offStep]) continue;
    if (!f.fixed || db.haveLag || (!f.isDur && op->adjDfOff >= 0)) return true;
  }
  return false;
}
// whether a bolus, replace or multiply has a lag that moves (moved), and a replace / multiply does (rm)
static void rkContLagMoved(const std::vector<rk4s_dose> &doses, const rk4s_doseBlocks &db, int np, bool &moved, bool &rm) {
  if (db.lag() == NULL) return;
  for (const rk4s_dose &d : doses) {
    if (d.type != 0 && d.type != 5 && d.type != 6) continue;
    const bool mv = rk4sLagMoves(db.lag(), d.cmt, np);
    moved = moved || mv; rm = rm || (mv && d.type != 0);
  }
}
// a modeled alag(): a replace / multiply into its compartment carries no lag transversality, and tad() / tlast() /
// dose() read a dose time the forward moves (d tad / d lag is not in F_p); NULL or the decline reason
static const char *rkContLagWhy(rkContSink &S, rx_solving_options_ind *ind, const std::vector<rk4s_dose> &doses,
                                const rk4s_doseBlocks &db, int np, double t0) {
  bool moved = false, rm = false;
  rkContLagMoved(doses, db, np, moved, rm);
  if (rm || (moved && rkContReadsDoseHist(S, ind, t0)))
    return "continuous adjoint: a modeled lag with replace / multiply or tad() / tlast() / dose()";
  return NULL;
}
// the checks and maps before the backward: the knot grid, the events on it, the VJP companion, the S-jump of the
// tangent states (sjB, NULL: none) and the event maps; NULL or the decline reason
static const char *rkContPrep(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff,
                              rkContSink &S, rkContRecs &R, std::vector<rk4s_dose> &doses, std::vector<rk4s_infus> &infus,
                              rk4sVjp &vjp, rkContEvMaps &M, rk4sSJump *&sjB) {
  const int nBase = op->adjNbase, np = op->adjNp;
  rkContEv &E = S.ev;
  const char *why = rkContStaticWhy(rx, op, ind, S);
  if (why == NULL) why = rkContKnots(E, ind->n_all_times, R);
  if (why != NULL) return why;
  vjp.init(ind, cSub, nBase, np, eff);
  if (!vjp.on) return "continuous adjoint: no VJP companion";
  // the S-jump of the tangent states (a dosing modifier, lag or window quantity that reads a pair direction): the
  // forward applied it (rkContEvPost); its records are mapped to the knot grid like the other events
  if (E.sj.bad) return "continuous adjoint: an event the S-jump of the tangent states does not cover";
  sjB = (E.sj.on || E.sj.rm) ? &E.sj : NULL;
  rkContEvKnots(E, R, doses, infus, sjB != NULL);
  why = rkContEvMapsBuild(M, op, ind, cSub, eff, nBase, np, R, E, sjB, doses, infus, vjp, S.ss);
  if (why == NULL && rkContObsAtMovingStop(op, ind, R, infus, M.db))
    why = "continuous adjoint: an observation at the stop of a moving infusion";
  if (why == NULL) why = rkContLagWhy(S, ind, doses, M.db, np, R.t0());
  return why;
}

// the initial-condition derivative: at the first record, and at each reset record with that record's covariates
struct rkContDx0 {
  rxAdjVec ini;
  std::vector<rxAdjVec> reset;   // per reset record
  std::vector<int> resetIx;      // per knot: its reset, -1 none
  const double *iniP() const { return ini.empty() ? NULL : ini.data(); }
  // what a reset at knot restores (the first record's without a reset record there)
  const double *at(size_t knot) const {
    if (knot >= resetIx.size() || resetIx[knot] < 0) return iniP();
    const rxAdjVec &d = reset[resetIx[knot]];
    return d.empty() ? NULL : d.data();
  }
  void build(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff, int nBase, int np, const rkContRecs &R,
             const std::vector<rk4s_dose> &doses, const rkContEv &E) {
    const int idx0 = ind->idx;
    ind->idx = 0;
    rk4sIniDx0(op, ind, cSub, R.t0(), eff, nBase, np, ini);
    rxMemAssign(adjointSweep, resetIx, R.nKnot > 0 ? (size_t)R.nKnot : 1, -1);
    for (const rk4s_dose &d : doses) {
      if (d.type != 3 || d.rec < 0 || d.rec >= (int)E.recT.size() || d.step >= resetIx.size()) continue;
      ind->idx = d.rec;
      reset.emplace_back();
      rk4sIniDx0(op, ind, cSub, E.recT[d.rec], eff, nBase, np, reset.back());
      resetIx[d.step] = (int)reset.size() - 1;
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
                            int np, int eff, const rkContRecs &R, const rkContHist &H, const std::vector<rk4s_dose> &doses,
                            const rk4sSJump *sjB) {
  if (rk4sAdj().pairNDir <= 0 || R.nKnot <= 0 || H.nStep() == 0) return;
  std::vector<double> y0(nBase, 0.0);
  H.eval(0, R.knots[0], y0.data(), nBase);
  pr.setup(op, ind, cSub, nBase, np, eff, R.knots[0], y0.data(), doses, sjB);
}

// one subject's backward over its history: the step transposes, the events and the window-start IC of the seeded
// sweep.  The events: an observation's seed passes the events recorded before it at its knot (jumps from seedJ);
// the costate then crosses each knot's events, latest first, after the interval that starts there (interior).
// Reset, bolus F and moving time, replace / multiply, the lagged rate change and the infusion end are
// rk4sApplyEventJumps and rk4sInfusMaps (the discrete sweep's); the in-window forcing is the quadrature term of
// rkContRhs.  A failed backward makes the set's gradients NA (a partial quadrature is not a gradient).
struct rkContSweepT {
  rkContBwd &B;
  const rkContRecs &R;
  const rkContDx0 &D;
  const rkContSink &S;
  rkContPair &pr;
  rkContEvMaps &M;
  const std::vector<rk4s_dose> &doses;
  const rk4sSJump *sjB;
  const rx_solving_options *op;
  rx_solving_options_ind *ind;
  std::vector<size_t> sBeg, sEnd;
  std::vector<char> gap;
  std::vector<double> z, dsEnd;
  const rkContHist *H0;              // the subject's history (a steady-state period marches its own)
  std::vector<rkContSsData> ssd;     // per ss dose: its period and the factored (I - M^T) / J^T
  rk4sSsFn ssFn;                     // the ss dose transpose (rk4sApplyEventJumps)
  int ncmt = 0, nBase = 0, np = 0, nPr = 0;
  bool failedBwd = false;   // per cover set: fin clears it
  rkContSweepT(rkContBwd &B_, const rkContRecs &R_, const rkContDx0 &D_, const rkContSink &S_, rkContPair &pr_,
               rkContEvMaps &M_, const std::vector<rk4s_dose> &doses_, const rk4sSJump *sjB_,
               const rx_solving_options *op_, rx_solving_options_ind *ind_, int ncmt_)
    : B(B_), R(R_), D(D_), S(S_), pr(pr_), M(M_), doses(doses_), sjB(sjB_), op(op_), ind(ind_), ncmt(ncmt_),
      nBase(B_.nB), np(B_.np) {
    nPr = pr.on ? rk4sPairN(pr.nDir) : 0;
    rkContRanges(*B.H, R, sBeg, sEnd, gap);
    rxMemAssign(adjointSweep, z, (size_t)(nBase + np + nPr), 0.0);
    rxMemAssign(adjointSweep, dsEnd, 3 + 3 * (size_t)ncmt, 0.0);
    rkContDoseGet(ind, ncmt, dsEnd.data());
    H0 = B.H;
    ssFn = [this](const rk4s_dose &d, std::vector<double> &l, std::vector<double> &m) { ssJump(d, l, m); };
  }
  // the dose-history state of the interval starting at ta: the last snapshot taken at or before it
  const double *dsAt(double ta) const {
    if (S.dsT.empty() || S.dsN != (int)dsEnd.size()) return dsEnd.data();
    const size_t k = (size_t)(std::upper_bound(S.dsT.begin(), S.dsT.end(), ta + 16.0 * DBL_EPSILON * (1.0 + fabs(ta))) - S.dsT.begin());
    return k == 0 ? dsEnd.data() : &S.ds[(k - 1) * dsEnd.size()];
  }
  // a failed interval: the set's costate and gradient are NA, and its pair row (prow, NULL: none) NaN
  void fail(std::vector<double> &lam, std::vector<double> &mu, double *prow = NULL) {
    failedBwd = true;
    std::fill(lam.begin(), lam.begin() + nBase, NA_REAL);
    std::fill(mu.begin(), mu.begin() + np, NA_REAL);
    if (prow != NULL) std::fill(prow, prow + nPr, R_NaN);
  }
  bool allZero(const std::vector<double> &lam) const {
    for (int j = 0; j < nBase; ++j) if (lam[j] != 0.0) return false;
    return true;
  }
  // march the active rows of z (B.nA, np, B.nP, B.nC set) over the steps [i0, i1) of history Hp between ta and tb,
  // with the history's own stepper (a steady-state period is dop853's); false: failed
  bool marchH(const rkContHist *Hp, size_t i0, size_t i1, double ta, double tb) {
    B.H = Hp; B.i0 = i0; B.i1 = i1; B.lastT = NAN; B.bad = false;
    const rkContBwdRow bwd = rkContBwdFor(*Hp);
    if (bwd.plug != NULL && !bwd.plug->avail(B, ta, tb)) return false;   // an interval the plug-in cannot walk (visited only)
    rkContBwdTol(B, op, ind);
    rkContDoseSet(ind, ncmt, dsAt(ta));
    bwd.step(B, ta, tb, z.data());
    rkContDoseSet(ind, ncmt, dsEnd.data());
    return !B.bad && std::isfinite(z[0]);
  }
  // interval k of the subject's history with its windows (win)
  bool march(size_t k, const std::vector<int> *win) {
    B.kCur = k; B.winCur = win;
    return marchH(H0, sBeg[k], sEnd[k], R.knots[k], R.knots[k + 1]);
  }
  // one set's (lam, mu, pair row prow (NULL: discard)) march over [i0, i1) of Hp; false: failed (lam, mu unchanged)
  bool marchLam(const rkContHist *Hp, size_t i0, size_t i1, double ta, double tb, std::vector<double> &lam,
                std::vector<double> &mu, double *prow) {
    std::copy(lam.begin(), lam.begin() + B.nA, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + B.nA);
    std::fill(z.begin() + B.nA + np, z.begin() + B.nz, 0.0);
    if (!marchH(Hp, i0, i1, ta, tb)) return false;
    std::copy(z.begin(), z.begin() + B.nA, lam.begin());
    std::copy(z.begin() + B.nA, z.begin() + B.nA + np, mu.begin());
    if (prow != NULL) for (int q = 0; q < B.nP; ++q) prow[q] += z[B.nA + np + q];
    return true;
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
    B.kCur = k; B.winCur = M.winAt(k);
    if (!marchLam(H0, sBeg[k], sEnd[k], R.knots[k], R.knots[k + 1], lam, mu, prow)) fail(lam, mu, prow);
  }
  // a BDF run of the LSODA mirror in interval k (a linearly implicit march with an LU over the costate rows)
  bool bdfIn(size_t k) const {
    const rkContHist &H = *H0;
    if (H.bdf.empty()) return false;
    for (size_t j = sBeg[k]; j < sEnd[k]; ++j) if (H.bdf[j] != 0) return true;
    return false;
  }
  // the sets of interval k march one by one: a single set, the set that carries the pairs, a gap, a BDF run, a
  // window-forced interval and a plug-in history
  bool perSet(size_t k, int nc) const {
    return nc == 1 || pr.pc.row != NULL || gap[k] || bdfIn(k) || M.forced(k) || H0->plug != NULL;
  }
  bool allZeroK(const std::vector<std::vector<double> > &L) const {
    for (const std::vector<double> &l : L) if (!allZero(l)) return false;
    return true;
  }
  // the costates and gradients of the nc sets out of z after a shared march (ok) or NA
  void unpackK(std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &Mu, int nc, bool ok) {
    for (int c = 0; c < nc; ++c) {
      if (!ok) { fail(L[c], Mu[c]); continue; }
      std::copy(z.begin() + (size_t)c * nBase, z.begin() + (size_t)(c + 1) * nBase, L[c].begin());
      std::copy(z.begin() + nc * nBase + (size_t)c * np, z.begin() + nc * nBase + (size_t)(c + 1) * np, Mu[c].begin());
    }
  }
  // the lean sets of one pass share one march: one history evaluation and one step control per stage, the
  // companion once per set
  void stepK(size_t k, std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &Mu) {
    const int nc = (int)L.size();
    if (perSet(k, nc)) { for (int c = 0; c < nc; ++c) step(k, L[c], Mu[c]); return; }
    if (failedBwd) { for (int c = 0; c < nc; ++c) fail(L[c], Mu[c]); return; }
    if (!(R.knots[k + 1] > R.knots[k]) || allZeroK(L)) return;
    B.mode = 0; B.nP = 0; B.nC = nc; B.nA = nc * nBase; B.np = nc * np; B.nz = B.nA + B.np;
    if ((int)z.size() < B.nz) rxMemResize(adjointSweep, z, (size_t)B.nz);
    for (int c = 0; c < nc; ++c) {
      std::copy(L[c].begin(), L[c].begin() + nBase, z.begin() + (size_t)c * nBase);
      std::copy(Mu[c].begin(), Mu[c].begin() + np, z.begin() + B.nA + (size_t)c * np);
    }
    const bool ok = march(k, NULL);
    B.nC = 1; B.np = np; B.nA = nBase; B.nz = nBase + np;
    unpackK(L, Mu, nc, ok);
  }
  // the events of knot n recorded before maxIdx: their pair terms and transposes (a reset restores its own record's
  // initial condition)
  void jumps(size_t n, std::vector<double> &l, std::vector<double> &m, size_t maxIdx) {
    if (doses.empty()) return;
    pr.evPairs(doses, n, l, maxIdx);
    rk4sApplyEventJumps(n, l, m, doses, M.db, nBase, np, NULL, D.at(n), maxIdx, M.lagDf(), NULL, sjB, &ssFn);
  }
  // ---- steady-state doses (rkContSsEv): the transpose of the fixed point z = G(z, p) ----
  // the period histories (forward re-solves); NULL or the decline reason
  const char *ssPeriods(t_dydt fn, rx_solving_options *opw) {
    const long mxstep = opw->mxstep > 0 ? opw->mxstep : 100000;
    rxMemResize(adjointSweep, ssd, S.ss.size());
    for (size_t e = 0; e < S.ss.size(); ++e) {
      double mis = 0.0;
      const char *er = rkContSsPeriod(S.ss[e], fn, opw, ind, nBase, mxstep, ssd[e].H, mis);
      if (er == NULL && mis > 1e-3) er = "the steady-state period does not close (state not converged)";
      if (er != NULL) return er;
    }
    return NULL;
  }
  // the lean VJP over all states (the matrix columns; the pair companion takes only costates with a tangent)
  void ssLean() { B.mode = 0; B.nA = nBase; B.nP = 0; B.nz = nBase + np; }
  // the constant state's right-hand side at v (J^T v, F_p^T v, the pair quadratures) into ff
  bool ssRhs(const rkContSsEv &Ev, rkContSsData &Dd, const std::vector<double> &v, std::vector<double> &zz,
             std::vector<double> &ff) {
    B.H = &Dd.H; B.i0 = 0; B.i1 = Dd.H.nStep(); B.bad = false; B.lastT = NAN; B.step = 0;
    std::fill(zz.begin(), zz.end(), 0.0);
    std::copy(v.begin(), v.begin() + B.nA, zz.begin());
    rkContRhs(B, Ev.t, zz.data(), ff.data());
    return !B.bad;
  }
  // column j of (I - M^T) (a period: M^T e_j is one backward period march) or of J^T (a constant state)
  bool ssCol(const rkContSsEv &Ev, rkContSsData &Dd, rkContSsLu &L, int n, int j, std::vector<double> &zz,
             std::vector<double> &ff) {
    std::vector<double> col(nBase, 0.0), mtmp(np, 0.0);
    col[j] = 1.0;
    if (Ev.kind == 2) {
      if (!ssRhs(Ev, Dd, col, zz, ff)) return false;
      for (int i = 0; i < n; ++i) L.A[(size_t)i * n + j] = ff[i];
      return true;
    }
    if (!marchLam(&Dd.H, 0, Dd.H.nStep(), Ev.t, Ev.t + Ev.T(), col, mtmp, NULL)) return false;
    for (int i = 0; i < n; ++i) L.A[(size_t)i * n + j] = (i == j ? 1.0 : 0.0) - col[i];
    return true;
  }
  // factor (I - M^T) or J^T once per event and costate size n
  bool ssFactor(const rkContSsEv &Ev, rkContSsData &Dd, rkContSsLu &L, int n, std::vector<double> &zz,
                std::vector<double> &ff) {
    ssLean();
    rxMemAssign(adjointSweep, L.A, (size_t)n * n, 0.0); rxMemAssign(adjointSweep, L.piv, n, 0);
    bool ok = true;
    for (int j = 0; ok && j < n; ++j) ok = ssCol(Ev, Dd, L, n, j, zz, ff);
    L.ok = ok && luFactor(L.A.data(), n, L.piv.data());
    return L.ok;
  }
  // the pair companion takes costates on rows with a tangent only: nu on another row keeps the gradient and gives up
  // the pair row (NULL)
  double *ssPairOff(const std::vector<double> &nu, int n, double *prow) {
    if (prow == NULL) return NULL;
    for (int c = 0; c < n; ++c) {
      if ((pr.hbU < nBase ? c >= pr.hbU : !pr.X[c]) && nu[c] != 0.0) {
        std::fill(prow, prow + nPr, R_NaN);
        ssLean();
        return NULL;
      }
    }
    return prow;
  }
  // mu (and the pair row) gains the period's backward quadrature from nu (a constant state: F_p^T nu)
  bool ssQuad(const rkContSsEv &Ev, rkContSsData &Dd, const std::vector<double> &nu, std::vector<double> &mu,
              double *prow, std::vector<double> &zz, std::vector<double> &ff) {
    std::vector<double> col(nBase, 0.0);
    std::copy(nu.begin(), nu.end(), col.begin());
    if (Ev.kind != 2) return marchLam(&Dd.H, 0, Dd.H.nStep(), Ev.t, Ev.t + Ev.T(), col, mu, prow);
    if (!ssRhs(Ev, Dd, col, zz, ff)) return false;
    for (int p = 0; p < np; ++p) mu[p] += ff[B.nA + p];
    if (prow != NULL) for (int q = 0; q < B.nP; ++q) prow[q] += ff[B.nA + np + q];
    return true;
  }
  // nu solves (I - M^T) nu = lam or J^T nu = -lam, then the quadrature from nu
  bool ssSolve(const rkContSsEv &Ev, rkContSsData &Dd, std::vector<double> &lam, std::vector<double> &mu) {
    double *prow = pairMode(lam);
    const int n = B.nA;
    rkContSsLu &L = Dd.lu[n == nBase ? 0 : 1];
    std::vector<double> zz((size_t)(nBase + np + nPr), 0.0), ff(zz.size(), 0.0);   // the widest mode (lean widens B.nz past x-only)
    if (!L.ok) {
      if (!ssFactor(Ev, Dd, L, n, zz, ff)) return false;
      prow = pairMode(lam);   // back to the set's mode
    }
    std::vector<double> nu(lam.begin(), lam.begin() + n);
    if (Ev.kind == 2) for (int i = 0; i < n; ++i) nu[i] = -lam[i];
    luSolve(L.A.data(), n, L.piv.data(), nu.data());
    prow = ssPairOff(nu, n, prow);
    return ssQuad(Ev, Dd, nu, mu, prow, zz, ff);
  }
  // the transpose of ss dose marker d (type 8 / 10), lam the costate right after the dose; ss = 1 replaces the state:
  // nothing flows to before it
  void ssJump(const rk4s_dose &d, std::vector<double> &lam, std::vector<double> &mu) {
    if (failedBwd) return;
    const rkContSsEv &Ev = S.ss[d.ev];
    if (allZero(lam)) { if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0); return; }
    B.infM = NULL; B.winCur = NULL;   // no events inside a period
    const double hgSave = B.hg;
    B.hg = 0.0;
    bool ok;
    {
      rkContSsClock ssClock(ind, Ev);   // covariates at the dose record, as in the forward's ss solve
      ok = ssSolve(Ev, ssd[d.ev], lam, mu);
    }
    B.infM = &M.infM; B.hg = hgSave; B.H = H0;
    if (!ok) { fail(lam, mu, pr.pc.row); return; }
    if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0);
  }
  void interior(size_t nn, std::vector<double> &l, std::vector<double> &m) {
    M.infM.offBoundary(nn, l.data(), m);
    jumps(nn, l, m, (size_t)-1);
  }
  void fin(std::vector<double> &l, std::vector<double> &m) {
    if (pr.on && pr.pev.on && pr.pc.row != NULL) pr.pev.addX2(l.data(), pr.nDir, pr.pc.row);   // x0_ab
    rk4sAddIni(D.iniP(), l.data(), m.data(), nBase, np);
    failedBwd = false;
  }
};

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(rkContSinkRef());
  rkContSinkRef() = NULL;
  if (!S) return;
  if (S->keep) { rkContKeepCommit(*S, rx, op0, ind, failed); return; }
  if (failed) return;
  rx_solving_options *op = S->O->p;
  rxAdjArenaScope _arena(op->cores);
  // the kernel contexts of this thread belong to the subject and parameters of an earlier solve (a thread solves
  // different subjects, and the same one with other parameters, from call to call): rk4sKernPrep would take the
  // cached "constant parameters" shortcut and keep them.  The discrete solve resets them per subject.
  for (int w = 0; w < RXADJ_KROLES; ++w) rk4sKst(w).which = -1;
  const int nBase = op->adjNbase, np = op->adjNp, eff = rxEffNeq(ind, op);
  S->H.seal();
  if (ind->err != 0 || ind->rc[0] < 0) return;
  rkContRecs R;
  std::vector<rk4s_dose> doses;
  std::vector<rk4s_infus> infus;
  rk4sVjp vjp;
  rkContEvMaps M;
  rk4sSJump *sjB = NULL;
  const char *why = rkContPrep(rx, op, ind, cSub, eff, *S, R, doses, infus, vjp, M, sjB);
  if (why != NULL) { rkContDeclined(op, ind, nBase, np, why); return; }
  vjp.lean = true;   // the backward only needs J^T lambda and F_p^T lambda: the VJP-only kernel, not the full companion
  rkContPair pr;
  rkContPairSetup(pr, op, ind, cSub, nBase, np, eff, R, S->H, doses, sjB);
  rkContDx0 D;
  D.build(op, ind, cSub, eff, nBase, np, R, doses, S->ev);
  rkContBwd B;
  B.H = &S->H; B.nB = nBase; B.nA = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp; B.pr = &pr; B.tc = &S->tc;
  B.infM = &M.infM; B.sjW = M.winOn ? sjB : NULL; rxMemAssign(adjointSweep, B.kbP, (size_t)nBase, 0.0);
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  rkContSweepT T(B, R, D, *S, pr, M, doses, sjB, op, ind, rx->op->neq + rx->op->extraCmt);
  why = T.ssPeriods(S->ev.sjE.fn, op);
  if (why != NULL) { rkContDeclined(op, ind, nBase, np, (std::string("continuous adjoint: ") + why).c_str()); return; }
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, R.nStep(), nBase, np, R.boundary, dde, doses,
    [&](size_t k, std::vector<double> &l, std::vector<double> &m) { T.step(k, l, m); },
    [&](int i0, size_t s0, std::vector<double> &l, std::vector<double> &m) { T.jumps(s0, l, m, R.boundaryDose[i0]); },
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) { T.interior(nn, l, m); },
    [&](std::vector<double> &l, std::vector<double> &m) { T.fin(l, m); },
    pr.on ? &pr.pc : NULL,
    [&](size_t k, std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &Mu) { T.stepK(k, L, Mu); });
}

// ---- control: rxode2AdjKeep ----
// what: 0 free the store and the controls, 1 keep plain solves of `model` for n subjects, 2 replay on, 3 replay
// off, 10 forward-map id n of `model` (.rxAdjointFwdId; models with the same nonzero id replay each other)
// free the store and the controls
static void rkContKeepClear(void) {
  std::vector<rkContKept>().swap(_rkKeep);
  _rkKeepAcc = 0; _rkKeepModel = NULL; _rkKeepReplay = false; _rkKeepHit = 0; _rkKeepMiss = 0;
  for (int i = 0; i < RK_KEEP_FID; ++i) { _rkFidM[i] = NULL; _rkFid[i] = 0; }
}
// the forward-map id n of model (0 removes it): its slot, else a free one
static void rkContFidSet(t_dydt model, int n) {
  int j = -1;
  for (int i = 0; i < RK_KEEP_FID; ++i) {
    if (_rkFidM[i] == model) { j = i; break; }
    if (j < 0 && _rkFidM[i] == NULL) j = i;
  }
  if (j >= 0) { _rkFidM[j] = n != 0 ? model : NULL; _rkFid[j] = n; }
}
extern "C" void rxode2AdjKeep(int what, t_dydt model, int n) {
  if (what == 0 || what == 1) rkContKeepClear();
  if (what == 1 && model != NULL && n > 0) {
    _rkKeepModel = model;
    rxMemResize(adjointSweep, _rkKeep, (size_t)n);
  } else if (what == 2) _rkKeepReplay = _rkKeepModel != NULL;
  else if (what == 3) _rkKeepReplay = false;
  else if (what == 10 && model != NULL) rkContFidSet(model, n);
}
// .Call (R): rxode2AdjKeep with the model given by its trans (NULL: none); returns the kept doubles and the
// numbers of seeded solves that replayed and that did not
extern "C" SEXP _rxode2_rxAdjKeepR(SEXP whatS, SEXP trans, SEXP nS) {
  t_dydt fn = NULL;
  if (trans != R_NilValue && Rf_length(trans) >= 20) {
    fn = (t_dydt) R_GetCCallable(CHAR(STRING_ELT(trans, 0)), CHAR(STRING_ELT(trans, 3)));
  }
  rxode2AdjKeep(Rf_asInteger(whatS), fn, Rf_asInteger(nS));
  long long kd = 0;
  for (const rkContKept &K : _rkKeep) kd += K.ok ? K.doubles() : 0;
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(REALSXP, 3));
  REAL(r)[0] = (double)kd; REAL(r)[1] = (double)_rkKeepHit.load(); REAL(r)[2] = (double)_rkKeepMiss.load();
  return r;
}
#endif  // RXODE2_CONTADJ_H
