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
  long long doubles() const { return (long long)(par.size() + key.size() + dat.size() + endY.size() + H.c.size() + 5 * H.lo.size() + 4 * iv.size()); }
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
  }
}

// The recording of one subject's forward (a thread solves one subject at a time).
struct rkContSink {
  rkContHist H;
  int nb = 0, kind = 0;                       // kind: 0 generic record loop / dop853, 2 liblsoda
  bool gen = false, nat = false;              // gen: inside a segment solve; nat: dop853's own dense output is the source
  bool stiffFwd = false;                      // a Rosenbrock / implicit-RK forward: its steps take the linearly implicit march (like LSODA's BDF steps)
  std::vector<double> tt, yy;                 // this segment's accepted step points
  long long nAcc = 0, natN = 0;               // step hooks fired (points / native steps) in this segment
  bool coarse = false;                        // a segment no step hook saw: no usable history
  int neq[2] = {0, 0}; int nOde = 0;
  t_dydt fn = NULL;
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
// a seeded solve: the kept solve it replays, if any, and the hit / miss count
static void rkContReplayFor(rkContSink &S, int solveid, t_dydt model, int nb, int kind, rx_solve *rx,
                            rx_solving_options *op, rx_solving_options_ind *ind) {
  S.rep = rkContKeptFor(solveid, model, nb, kind, S.nat || kind == 2, rx, op, ind);
  if (!_rkKeep.empty()) (S.rep != NULL ? _rkKeepHit : _rkKeepMiss)++;
}

// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda); false: nothing to
// record (the mode is off, or this is neither a seeded solve nor a plain solve of the armed keep model).  A
// seeded solve looks up the kept solve of its subject.
bool rkContBegin(rx_solving_options *op0, rx_solving_options_ind *ind, int kind, int solveid, t_dydt model, rx_solve *rx) {
  if (!rkContModeOn() || !rkContSlotOk()) return false;
  if (rkContSinkRef() != NULL) { delete rkContSinkRef(); rkContSinkRef() = NULL; }
  const bool seeded = rk4sSeedActive();
  const bool keep = !seeded && rkContKeepThis(op0, ind, solveid, model, rx);
  if (!seeded && !keep) return false;
  rkContOp O(op0); rx_solving_options *op = O.p;
  const int nb = seeded ? op->adjNbase : rxEffNeq(ind, op);   // a keep solve: the states this solve integrates (neqOverride)
  if (nb <= 0) return false;
  rkContSinkRef() = rxMemTag(adjointSweep, new rkContSink());
  rkContSink &S = *rkContSinkRef();
  S.nb = nb; S.H.nb = nb; S.kind = kind; S.keep = keep; S.sid = solveid; S.model = model;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
  if (seeded) rkContReplayFor(S, solveid, model, nb, kind, rx, op, ind);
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
// end of one interval's solve: the end point; the points become steps unless the solver pushed its own
void rkContSegEnd(double xout, const double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->gen) return;
  if (S->nAcc == 0 && S->natN == 0 && xout > S->tt[0]) S->coarse = true;
  rkContAcc(xout, yp);
  S->gen = false;
  if (S->natN == 0) rkContMaterialize(*S);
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
    return;
  case 2: {
    std::fill(f + nA + np, f + B.nz, 0.0);
    B.pr->stage(t, B.Y.data(), z, f + nA + np);
    if (B.pr->bad) { B.bad = true; std::fill(f, f + B.nz, 0.0); return; }
    const double *d = B.pr->pv.dbuf.data();
    for (int j = 0; j < nA; ++j) f[j] = d[nA + j];
    for (int p = 0; p < np; ++p) f[nA + p] = d[2 * nA + p];
    return;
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
  if (ind->extraDoseN != NULL && ind->extraDoseN[0] > 0) return "continuous adjoint: extra (lagged / repeated) doses";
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

// a modeled F, lag, rate, duration or dose-time delay: a nonzero block at any dose record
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

// a dose the engine transposes: bolus or a data rate / duration of a regular, rate-adjusting, removing or
// phantom record
static bool rkContDoseOk(int ev) {
  int wh, cmt, wh100, whI, wh0;
  getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
  const bool kindOk = whI == EVIDF_NORMAL || whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR;
  const bool evOk = wh0 == EVID0_REGULAR || wh0 == EVID0_RATEADJ || wh0 == EVID0_INFRM || wh0 == EVID0_PHANTOM;
  return kindOk && evOk;
}

// the subject's records on the backward's knots (the distinct record times)
struct rkContRecs {
  std::vector<double> tRec, knots;
  std::vector<size_t> boundary;      // knot of each record
  std::vector<char> resetAt, obsAt;  // per knot
  std::vector<int> resetRec;         // reset records
  int nKnot = 0;
  size_t nStep() const { return nKnot > 0 ? (size_t)(nKnot - 1) : 0; }
  int knotOf(double t) const {
    const int k = (int)(std::lower_bound(knots.begin(), knots.end(), t - 16.0 * DBL_EPSILON * (1.0 + fabs(t))) - knots.begin());
    return k < nKnot ? k : nKnot - 1;
  }
};

// record times and resets; the reason to decline an unsupported dose (NULL: none)
static const char *rkContScan(rx_solving_options_ind *ind, rkContRecs &R, std::vector<char> &isReset) {
  const int nT = ind->n_all_times;
  rxMemAssign(adjointSweep, R.tRec, (size_t)nT, 0.0);
  rxMemAssign(adjointSweep, isReset, (size_t)nT, 0);
  for (int i = 0; i < nT; ++i) {
    const int ev = getEvid(ind, ind->ix[i]);
    R.tRec[i] = getTime(ind->ix[i], ind);
    if (ev == 3) isReset[i] = 1;
    else if (!isObs(ev) && isDose(ev) && !rkContDoseOk(ev))
      return "continuous adjoint: modeled rate/duration, replace, multiply, ss or an unsupported dose type";
  }
  return NULL;
}

// the knots, each record's knot, and the knots of resets and observations; the reason to decline an
// observation at a reset (NULL: none)
static const char *rkContKnots(rx_solving_options_ind *ind, rkContRecs &R, const std::vector<char> &isReset) {
  std::vector<double> k(R.tRec);
  std::sort(k.begin(), k.end());
  for (double t : k)
    if (R.knots.empty() || t - R.knots.back() > 16.0 * DBL_EPSILON * (1.0 + fabs(t))) R.knots.push_back(t);
  R.nKnot = (int)R.knots.size();
  const int nT = (int)R.tRec.size();
  rxMemAssign(adjointSweep, R.boundary, (size_t)nT, 0);
  rxMemAssign(adjointSweep, R.resetAt, R.nKnot > 0 ? (size_t)R.nKnot : 1, 0);
  rxMemAssign(adjointSweep, R.obsAt, R.nKnot > 0 ? (size_t)R.nKnot : 1, 0);
  for (int i = 0; i < nT; ++i) {
    R.boundary[i] = (size_t)R.knotOf(R.tRec[i]);
    if (isReset[i]) { R.resetAt[R.boundary[i]] = 1; R.resetRec.push_back(i); }
    if (getEvid(ind, ind->ix[i]) == 0) R.obsAt[R.boundary[i]] = 1;
  }
  for (int k2 = 0; k2 < R.nKnot; ++k2)
    if (R.resetAt[k2] && R.obsAt[k2]) return "continuous adjoint: an observation at a reset time";
  return NULL;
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
    B.i0 = sBeg[k]; B.i1 = sEnd[k]; B.lastT = NAN; B.bad = false;
    rkContBwdTol(B, op, ind);
    rkContDoseSet(ind, ncmt, dsAt(ta));
    bwd(B, ta, tb, z.data());
    rkContDoseSet(ind, ncmt, dsEnd.data());
    if (B.bad) return false;
    for (int i = 0; i < B.nA + B.np; ++i) if (!std::isfinite(z[i])) return false;   // costates and gradients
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
    if (nc == 1 || pr.pc.row != NULL || gap[k] || bdfIn(k)) { for (int c = 0; c < nc; ++c) step(k, L[c], M[c]); return; }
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
  // a reset restores the initial condition
  void interior(size_t nn, std::vector<double> &l, std::vector<double> &m) {
    if (nn >= R.resetAt.size() || !R.resetAt[nn] || failedBwd) return;
    rk4sAddIni(D.at(nn), l.data(), m.data(), nBase, np);
    std::fill(l.begin(), l.end(), 0.0);
  }
  void fin(std::vector<double> &l, std::vector<double> &m) {
    if (!failedBwd) rk4sAddIni(D.iniP(), l.data(), m.data(), nBase, np);
    failedBwd = false;
  }
};

// the reason to decline this subject (NULL: none): the static checks, the modeled doses, the records
static const char *rkContWhy(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int eff,
                             const rkContSink &S, rkContRecs &R) {
  const int nBase = op->adjNbase, np = op->adjNp;
  const char *why = rkContStaticWhy(rx, op, ind, S);
  if (why == NULL && rkContModeled(op, ind, cSub, nBase, np, eff))
    why = "continuous adjoint: modeled F, lag, rate, duration or delay";
  std::vector<char> isReset;
  if (why == NULL) why = rkContScan(ind, R, isReset);
  if (why == NULL) why = rkContKnots(ind, R, isReset);
  return why;
}

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(rkContSinkRef());
  rkContSinkRef() = NULL;
  if (!S) return;
  if (S->keep) { rkContKeepCommit(*S, rx, op0, ind, failed); return; }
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
  rkContPair pr;
  rkContPairSetup(pr, op, ind, cSub, nBase, np, eff, R, S->H);
  rkContDx0 D;
  D.build(op, ind, cSub, eff, nBase, np, R);
  rkContBwd B;
  B.H = &S->H; B.nB = nBase; B.nA = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp; B.pr = &pr;
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  rkContSweepT T(B, R, D, *S, pr, op, ind, rx->op->neq + rx->op->extraCmt);
  std::vector<rk4s_dose> noDoses;
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, R.nStep(), nBase, np, R.boundary, dde, noDoses,
    [&](size_t k, std::vector<double> &l, std::vector<double> &m) { T.step(k, l, m); },
    [&](int, size_t, std::vector<double> &, std::vector<double> &) {},
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) { T.interior(nn, l, m); },
    [&](std::vector<double> &l, std::vector<double> &m) { T.fin(l, m); },
    pr.on ? &pr.pc : NULL,
    [&](size_t k, std::vector<std::vector<double> > &L, std::vector<std::vector<double> > &M) { T.stepK(k, L, M); });
  if (T.anyFail) rkContDeclined(op, ind, nBase, np, "continuous adjoint: the backward walk could not step an interval");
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
