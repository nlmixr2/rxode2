// Continuous seeded adjoint: the solver-agnostic forward history and the generic backward.
// #included at the end of rk4s.cpp.
//
// The forward is whatever solver the user chose, run unchanged.  While `.rxContAdj(1)` is on and a seeded
// solve is active, the solver's accepted steps are recorded for the leading nBase states (a "history"):
//   - dop853: the dense output of every step (rkContDopOut), liblsoda: the Nordsieck array (rkContPushLs),
//   - every other solver: its accepted step points (rkContAcc, one hook per solver family), interpolated by
//     quintic Hermite polynomials from (y, f, f') at both ends.
// After the forward, rkContEnd integrates the continuous adjoint
//   lambda' = -J(y(t))^T lambda,  mu' = -F_p(y(t))^T lambda
// backward over each interval between records with the VJP companion on the interpolated primal, adds the
// observation seeds through the K-set driver (rk4sSeededSweep), treats a bolus or a constant infusion as the
// identity on lambda and a reset as a zeroing, and declines everything else (rk4sRefuse).
//
// The backward method of an interval is a property of the configuration (rkContBwdFor), never chosen while
// solving: here every history is walked by one explicit Dormand-Prince 8(5,3) march on the forward's own step
// mesh.

static std::atomic<int> _rkContModeA(0);
static double _rkContTolFac = 1.0;
static int _rkContQuadErr = 1;

// .rxContAdj(): the settings before the change (mode, tolFac, quadErr); NULL / NA leave one unchanged
extern "C" SEXP _rxode2_rxContAdj(SEXP modeS, SEXP tolS, SEXP quadS) {
  SEXP r = PROTECT(Rf_allocVector(REALSXP, 3));
  REAL(r)[0] = (double)_rkContModeA.load(); REAL(r)[1] = _rkContTolFac; REAL(r)[2] = (double)_rkContQuadErr;
  if (!Rf_isNull(modeS)) _rkContModeA = Rf_asInteger(modeS);
  if (!Rf_isNull(tolS) && R_FINITE(Rf_asReal(tolS)) && Rf_asReal(tolS) > 0.0) _rkContTolFac = Rf_asReal(tolS);
  if (!Rf_isNull(quadS) && Rf_asInteger(quadS) != NA_INTEGER) _rkContQuadErr = Rf_asInteger(quadS);
  UNPROTECT(1);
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
  std::vector<size_t> off;
  size_t nStep() const { return lo.size(); }
  void seal() { rxMemResize(adjointSweep, ih, h.size()); for (size_t i = 0; i < h.size(); ++i) ih[i] = 1.0 / h[i]; }
  void add(double a, double b, double o, double hh, int q, size_t nd) {
    lo.push_back(a); hi.push_back(b); t0.push_back(o); h.push_back(hh); nq.push_back(q);
    off.push_back(c.size()); c.resize(c.size() + nd);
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
struct rkContSink {
  rkContHist H;
  rkContEv ev;
  std::vector<rkContSsEv> ss;
  const char *ssBad = NULL;                   // a steady state this engine cannot differentiate (declines the subject)
  std::unique_ptr<rkContOp> O;                // the solve options of this thread's layout (the hooks read them)
  int nb = 0, kind = 0;                       // kind: 0 generic record loop / dop853, 2 liblsoda
  bool gen = false, nat = false;              // gen: inside a segment solve; nat: dop853's own dense output is the source
  std::vector<double> tt, yy;                 // this segment's accepted step points
  long long nAcc = 0, natN = 0;               // step hooks fired (points / native steps) in this segment
  bool coarse = false;                        // a segment no step hook saw: no usable history
  int neq[2] = {0, 0}; int nOde = 0;
  t_dydt fn = NULL;
};
// one recording per thread slot (the shared core's slot table: no thread-local storage)
static rkContSink *_rkSinkSlot[RXADJ_SLOTS] = {NULL};
static inline rkContSink *&rkContSinkRef() {
  const int t = rk4sAdjTid();
  return _rkSinkSlot[t >= 0 && t < RXADJ_SLOTS ? t : 0];
}

bool rkContRecOn(void) { return rkContSinkRef() != NULL; }
int rkContNrd(void) { return rkContSinkRef() != NULL ? rkContSinkRef()->nb : 0; }
// the solver's own dense output is the source (plain dop853)
bool rkContNative(void) { return rkContSinkRef() != NULL && rkContSinkRef()->nat; }

// the steady-state pre-solve must not enter the history (its cycles run on a 0..ii clock): recording is paused across
// it, and the converged event is noted from handleSS's hand-off (_adjSS*, par_solve.cpp: what the discrete fill reads)
// together with its marker among the recorded events (type 8: ss = 1 replaces the state, 10: ss = 2 adds a regimen)
void *rkContSsPause(void) { rkContSink *s = rkContSinkRef(); rkContSinkRef() = NULL; return s; }
void rkContSsResume(void *saved, rx_solving_options_ind *ind, int *neq, int rec, double t, const double *yp) {
  rkContSink *S = (rkContSink *)saved;
  rkContSinkRef() = S;
  if (S == NULL || S->ssBad != NULL) return;
  int wh, cmt, wh100, whI, wh0;
  getWh(getEvid(ind, ind->ix[rec]), &wh, &cmt, &wh100, &whI, &wh0);
  const bool ss2 = wh0 == EVID0_SS2 || wh0 == EVID0_SS20;
  if (!(ss2 || wh0 == EVID0_SS || wh0 == EVID0_SS0 || wh0 == EVID0_SSINF)) return;   // an ordinary dose (handled in the loop)
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) { S->ssBad = "continuous adjoint: a steady state with a lag time"; return; }
  if (_adjSSinfModeled != 0 || rxSsHoldMask() != NULL) { S->ssBad = "continuous adjoint: a steady state with a modeled rate/duration or ssCmt"; return; }
  rkContSsEv E;
  E.t = t; E.rec = rec; E.cmt = cmt; E.ss2 = ss2; E.neq0 = neq[0]; E.neq1 = neq[1];
  const int n = neq[0];
  if (_adjSSinfKind == 1) {
    E.kind = 1; E.cmt = _adjSSinfCmt; E.dur = _adjSSinfDur; E.dur2 = _adjSSinfDur2; E.rate = _adjSSinfRate; E.rate2 = _adjSSinfRate2;
    if (ss2) E.z0.assign(_adjSS2peak.begin(), _adjSS2peak.end()); else E.z0.assign(yp, yp + n);
    E.ref = E.z0;
  } else if (_adjSSinfKind == 2) {
    E.kind = 2; E.cmt = _adjSSinfCmt; E.rate = _adjSSinfRate;
    if (ss2) E.z0.assign(_adjSS2peak.begin(), _adjSS2peak.end()); else E.z0.assign(yp, yp + n);
  } else if (!ss2 && _adjSSbolusIi > 0.0) {
    E.kind = 0; E.ii = _adjSSbolusIi; E.z0.assign(yp, yp + n); E.ref.assign(ind->solveLast, ind->solveLast + n);
  } else if (ss2 && _adjSS2 && _adjSS2peak.size() >= (size_t)n && ind->ix[rec] >= 0 && getIi(ind, ind->ix[rec]) > 0.0) {
    E.kind = 0; E.ii = getIi(ind, ind->ix[rec]); E.z0.resize(n);
    for (int j = 0; j < n; ++j) E.z0[j] = yp[j] - ind->solveSave[j];
    E.ref.assign(_adjSS2peak.begin(), _adjSS2peak.begin() + n);
  } else { S->ssBad = "continuous adjoint: an unsupported steady-state dose"; return; }
  if (E.kind == 1 && !(E.dur >= 0.0 && E.dur2 >= 0.0 && E.dur + E.dur2 > 0.0)) { S->ssBad = "continuous adjoint: an unsupported steady-state infusion"; return; }
  rkContEv &V = S->ev;
  rk4s_dose d; d.step = V.ord(t); d.cmt = E.cmt; d.amt = 0.0; d.type = ss2 ? 10 : 8; d.ev = (int)S->ss.size();
  V.doses.push_back(d); V.lagRow.resize(V.doses.size() * (size_t)V.nb, R_NaN);
  S->ss.push_back(std::move(E));
}


// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda; model: its dydt, for the
// f around the events); false: nothing to record (the mode is off or this is not a seeded solve).  The S-jump of the
// tangent states is loaded before the solve, as the discrete fill does.
bool rkContBegin(rx_solving_options *op0, rx_solving_options_ind *ind, int kind, int solveid, t_dydt model) {
  if (rkContSinkRef() != NULL) { delete rkContSinkRef(); rkContSinkRef() = NULL; }
  if (!rkContModeOn() || !rk4sSeedActive()) return false;
  std::unique_ptr<rkContOp> O(new rkContOp(op0));
  rx_solving_options *op = O->p;
  if (op->adjNbase <= 0) return false;
  rkContSinkRef() = rxMemTag(adjointSweep, new rkContSink());
  rkContSink &S = *rkContSinkRef();
  S.nb = op->adjNbase; S.H.nb = S.nb; S.kind = kind;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
  rkContEv &E = S.ev;
  E.on = true; E.nb = S.nb; E.eff = rxEffNeq(ind, op); E.sub = solveid; E.sjE.fn = model;
  E.obsDose.assign((size_t)ind->n_all_times, 0); E.recT.assign((size_t)ind->n_all_times, NAN);
  if (ind->n_all_times > 0) rk4sSJumpLoad(op, ind, solveid, ind->all_times[0], E.eff, S.nb, op->adjNp, E.sj);
  S.O = std::move(O);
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
  S->tt.resize(n); S->yy.resize(n * (size_t)S->nb);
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
// the step points (tt, yy) as quintic Hermite steps: f from the model at each point, d = f' = J f by a
// forward difference along f (one more right-hand side)
static void rkContMaterialize(rkContSink &S) {
  const int nb = S.nb, n = std::max(S.nOde, nb);
  const size_t np = S.tt.size();
  if (np < 2) return;
  std::vector<double> yf((size_t)n + 2, 0.0), ff(yf.size(), 0.0), yp2(yf.size()), fp2(yf.size());
  std::vector<double> pf((size_t)nb), pd((size_t)nb), cf((size_t)nb), cd((size_t)nb);
  auto at = [&](size_t k, std::vector<double> &f, std::vector<double> &d) {
    std::fill(yf.begin(), yf.end(), 0.0);
    std::copy(S.yy.begin() + k * nb, S.yy.begin() + (k + 1) * nb, yf.begin());
    S.fn(S.neq, S.tt[k], yf.data(), ff.data());
    for (int i = 0; i < nb; ++i) f[i] = ff[i];
    double fm = 0.0, ym = 1.0;
    for (int i = 0; i < nb; ++i) { fm = std::max(fm, std::fabs(f[i])); ym = std::max(ym, std::fabs(yf[i])); }
    if (fm == 0.0) { for (int i = 0; i < nb; ++i) d[i] = 0.0; return; }
    const double eps = 1.5e-8 * ym / fm;
    yp2 = yf; for (int i = 0; i < nb; ++i) yp2[i] += eps * f[i];
    std::fill(fp2.begin(), fp2.end(), 0.0);
    S.fn(S.neq, S.tt[k], yp2.data(), fp2.data());
    for (int i = 0; i < nb; ++i) d[i] = (fp2[i] - f[i]) / eps;
  };
  at(0, pf, pd);
  rkContHist &H = S.H;
  for (size_t k = 1; k < np; ++k) {
    at(k, cf, cd);
    const double a = S.tt[k - 1], b = S.tt[k];
    if (b > a) {
      const size_t o = H.c.size();
      H.add(a, b, a, b - a, -3, 6 * (size_t)nb);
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
// yh: 1-based Nordsieck array of the last accepted step (yh[j][i], j = 1..nq+1, i = 1..neq)
void rkContPushLs(double tn, double hu, double h, int nq, double **yh) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL) return;
  rkContHist &H = S->H; const int nb = H.nb;
  const size_t o = H.c.size();
  H.add(tn - hu, tn, tn, h, nq, (size_t)(nq + 1) * nb);
  for (int j = 0; j <= nq; ++j)
    for (int i = 0; i < nb; ++i) H.c[o + (size_t)j * nb + i] = yh[j + 1][i + 1];
}

// ---- the event hooks (par_solve.cpp: around every record of the dop853 / liblsoda loops) ----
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
  const int raw = ind->ix[i], ev = getEvid(ind, raw), nb = E.nb;
  E.obsDose[i] = E.doses.size(); E.recT[i] = xout;
  if (ev == 3) {   // a reset restores the initial condition
    rk4s_dose d; d.step = E.ord(xout); d.cmt = 0; d.amt = 0.0; d.type = 3;
    E.doses.push_back(d); E.lagRow.resize(E.doses.size() * (size_t)nb, R_NaN);
    return;
  }
  if (isObs(ev)) return;
  if (ev >= 10 && ev <= 99) { E.bad = true; E.why = "continuous adjoint: mtime()"; return; }
  int wh, cmt, wh100, whI, wh0;
  getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
  const bool okI = whI == EVIDF_NORMAL || whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR || whI == EVIDF_REPLACE || whI == EVIDF_MULT ||
    whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_DUR_OFF;
  const bool ssDose = wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SSINF;   // noted by rkContSsResume
  const bool ok0 = wh0 == EVID0_REGULAR || wh0 == EVID0_RATEADJ || wh0 == EVID0_INFRM || wh0 == EVID0_PHANTOM || ssDose;
  if (wh0 == EVID0_SS0 || wh0 == EVID0_SS20) { E.bad = true; E.why = "continuous adjoint: a steady state with a lag time"; return; }
  if (!okI || !ok0) { E.bad = true; E.why = "continuous adjoint: an on/off record or an unsupported dose type"; return; }
  if (cmt < 0 || cmt >= nb) return;
  auto push = [&](rk4s_dose &d) { d.ni = ind->_newind; E.doses.push_back(d); E.lagRow.resize(E.doses.size() * (size_t)nb, R_NaN); };
  E.pIr = ind->InfusionRate[cmt];
  // S-jump: x- of a bolus that jumps S, z- / f(z-) / the rate of a recorded event (as ind_rk4s_0 and lsAdjEvPre)
  const bool rmEv = E.sj.rm && (whI == EVIDF_REPLACE || whI == EVIDF_MULT);
  if (E.sj.on) {
    if (isDose(ev) && !rmEv && (E.sj.at(cmt) || E.sj.moves(cmt) || E.sj.winAt(cmt)) && !E.sjE.dose(E.sj, ind, i, cmt, whI, wh0, E.eff, yp)) E.sj.bad = true;
    E.sjE.pre(E.sj, ind, E.sub, E.eff, nb, nb, xout, cmt, whI, isDose(ev), yp, raw);
  }
  if (ssDose) return;
  if (whI == EVIDF_NORMAL) {
    if (wh0 == EVID0_PHANTOM || !isDose(ev) || (op->adjDfOff < 0 && op->adjDlagOff < 0)) return;
    rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.type = 0;
    d.amt = getDose(ind, raw); d.amtF = getAmt(ind, ind->id, cmt, d.amt, xout, yp);
    push(d); E.pDose = (int)E.doses.size() - 1;
    if (op->adjDlagOff >= 0) {   // f(z-) of a bolus whose time may move
      E.pBol = (int)E.doses.size() - 1;
      E.pFm.resize((size_t)nb); E.pZ.assign(yp, yp + nb);
      E.sjE.modelF(ind, E.sub, E.eff, nb, xout, E.pZ.data(), E.pFm.data());
    }
    return;
  }
  if (whI == EVIDF_REPLACE) {   // x_c := F raw
    rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.amt = 0.0; d.type = 5; d.raw = getDoseIndex(ind, ind->idx);
    push(d); E.pDose = (int)E.doses.size() - 1;
    if (rmEv) E.pRMz.assign(yp, yp + nb);
    return;
  }
  if (whI == EVIDF_MULT) {      // x_c *= F raw
    rk4s_dose d; d.step = E.ord(xout); d.cmt = cmt; d.type = 6;
    d.raw = getDoseIndex(ind, ind->idx); d.xm = yp[cmt]; d.amt = getAmt(ind, ind->id, cmt, d.raw, xout, yp);
    push(d); E.pDose = (int)E.doses.size() - 1;
    if (rmEv) E.pRMz.assign(yp, yp + nb);
    return;
  }
  const bool mOn = whI == EVIDF_MODEL_RATE_ON || whI == EVIDF_MODEL_DUR_ON;
  const bool mOff = whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF;
  if (op->adjDrateOff >= 0 && mOn) {   // modeled rate()/dur() start: R is read after the event
    const double amtRaw = getDose(ind, raw), amt = getAmt(ind, ind->id, cmt, amtRaw, xout, yp);
    rk4s_infus f; f.onStep = E.ord(xout); f.offStep = (size_t)-1; f.cmt = cmt; f.R = 0.0; f.amt = amt; f.amtRaw = amtRaw;
    f.ni = ind->_newind; f.durMult = whI == EVIDF_MODEL_DUR_ON ? amt : 1.0; f.isDur = whI == EVIDF_MODEL_DUR_ON; f.key = rk4sInfusionStartKey(ind, raw);
    E.infus.push_back(f); E.pOpen = (int)E.infus.size() - 1;
  } else if (op->adjDrateOff >= 0 && mOff) {
    const int w = rk4sInfusionCloseIdx(E.infus, cmt, false, rk4sInfusionStartKey(ind, raw));
    if (w >= 0) E.infus[w].offStep = E.ord(xout);
  }
  // an infusion start / stop: a lagged one moves its rate change with alag(); a fixed one carries the dF dual
  if (op->adjDlagOff >= 0 || op->adjDfOff >= 0) {
    E.pLagCmt = rk4sInfusionEventCmt(ev, nb, false);
    if (E.pLagCmt >= 0) { E.pLagWhI = whI; E.pLagWh0 = wh0; E.pKey = rk4sInfusionStartKey(ind, raw); }
  }
}
void rkContEvPost(rx_solving_options_ind *ind, rx_solving_options *op0, int i, double xout, double *yp) {
  rkContSink *S = rkContSinkRef();
  if (S == NULL || !S->ev.on) return;
  (void)op0;
  const rx_solving_options *op = S->O->p;   // the thread's layout
  rkContEv &E = S->ev;
  const int nb = E.nb;
  (void)i;
  if (E.sj.rm && E.pDose >= 0 && !E.pRMz.empty()) {   // replace / multiply: the tangent rows jump too (record: z-)
    rk4s_dose &d = E.doses[E.pDose];
    E.sj.jumpRM(d.type, d.cmt, d.raw, d.amt, d.xm, yp);
    rk4sEvRec r; r.kind = 3; r.cmt = d.cmt; r.t = xout; r.zm.swap(E.pRMz);
    d.ev = (int)E.sj.recs.size();
    E.sj.recs.push_back(r);
    E.pRMz.clear();
  }
  if (E.sj.on) {   // the S-jump of the tangent states, the event's record (+ a window switch)
    rk4sSJEv &J = E.sjE;
    J.jump(E.sj, ind, E.sub, E.eff, nb, xout, yp);   // the bolus is in yp: jump S
    if (J.k) {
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
          E.doses.push_back(d); E.lagRow.resize(E.doses.size() * (size_t)nb, R_NaN);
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
  }
  if (E.pOpen >= 0) {   // this window's own rate: the increment (overlapping windows share InfusionRate)
    rk4s_infus &f = E.infus[E.pOpen];
    f.R = ind->InfusionRate[f.cmt] - E.pIr;
    E.pOpen = -1;
  }
  if (E.pBol >= 0) {
    E.pFp.resize((size_t)nb);
    E.sjE.modelF(ind, E.sub, E.eff, nb, xout, yp, E.pFp.data());
    for (int c = 0; c < nb; ++c) E.lagRow[(size_t)E.pBol * nb + c] = E.pFm[c] - E.pFp[c];
    E.pBol = -1;
  }
  if (E.pLagCmt >= 0) {
    const double dR = ind->InfusionRate[E.pLagCmt] - E.pIr;
    if (dR != 0.0 && op->adjDlagOff >= 0 && E.pLagWh0 == EVID0_REGULAR) {
      rk4s_dose d; d.step = E.ord(xout); d.cmt = E.pLagCmt; d.amt = dR; d.type = 9;
      E.doses.push_back(d); E.lagRow.resize(E.doses.size() * (size_t)nb, R_NaN);
    }
    if (dR != 0.0 && op->adjDfOff >= 0 && (E.pLagWhI == EVIDF_INF_RATE || E.pLagWhI == EVIDF_INF_DUR))
      rk4sFixedInfusionRecord(E.infus, ind, E.pLagCmt, E.pLagWhI == EVIDF_INF_DUR, dR, E.ord(xout), xout, yp, E.pKey, false);
    E.pLagCmt = -1;
  }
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
  std::vector<double> Hd, Wu, Hv;
  std::vector<int> obsP, prog[2];   // observation records; sandwich programs (all / without the role-1 structural zeros)
  rk4sPairCtx pc;
  bool setup(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase_, int np, int eff, double t0, const double *a0,
             const std::vector<rk4s_dose> &doses, const rk4sSJump *sjB) {
    const rk4sAdjSt &A = rk4sAdj();
    nBase = nBase_; nDir = rk4sSeedActive() ? A.pairNDir : 0;
    if (nDir == 0 || A.pairNBase != nBase || A.pairNRec > nBase) return on = false;
    pv.init(ind, cSub, nBase, np, eff, false);
    hbU = (pv.hb > 0 && pv.hb < nBase) ? pv.hb : nBase;
    on = pv.on && pv.hess && pv.hb == hbU;
    rxMemAssign(adjointSweep, X, nBase, 0);
    for (int a = 0; on && a < nDir; ++a) {
      if (A.pairPar[a] >= pv.nh) on = false;
      for (int c = 0; on && c < nBase; ++c) {
        const int ti = A.pairTan[a * nBase + c];
        if (ti >= nBase || (ti >= 0 && c >= hbU)) on = false; else if (ti >= 0) X[c] = 1;
      }
    }
    for (int a = 0; on && a < nDir; ++a)   // S rows are not themselves x rows
      for (int c = 0; on && c < nBase; ++c) { const int ti = A.pairTan[a * nBase + c]; if (ti >= 0 && X[ti]) on = false; }
    if (on) {   // the event terms of a direction a dosing modifier, lag, window or initial value reads
      rk4sPairEvArgs EA;
      EA.op = op; EA.ind = ind; EA.cSub = cSub; EA.eff = eff; EA.nBase = nBase; EA.np = np; EA.nDir = nDir; EA.t0 = t0; EA.a0 = a0; EA.sjB = sjB;
      if (!rk4sPairEvSetup(pev, pv, EA, doses)) {
        rxSolveWarnPush(ind->id, "continuous adjoint: the pair terms of this subject's events (a direction in a rate or duration, a lagged or multiplied dose without an event record, a steady-state dose) are not covered; pair rows are NaN");
        on = false;
      }
    }
    if (!on) return false;
    if (pev.on) evQ.init(&pev, &pv, sjB, nDir, nBase);
    pm = hbU + pv.nh;
    rxMemAssign(adjointSweep, Hd, (size_t)pm * pm, 0.0); rxMemAssign(adjointSweep, Wu, (size_t)nDir * pm, 0.0);
    rxMemAssign(adjointSweep, Hv, pm, 0.0);
    if (pv.nOut > 0)
      for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) obsP.push_back(i);
    pc.done = true;
    rk4sFixedOut(obsP, cSub, [&](const double *seed, double *po, double *jd) { outTerms(op, ind, seed, po, jd); });
    if (!obsP.empty()) pc.outPairs = [this, op, ind](const double *seed, double *po) { outTerms(op, ind, seed, po, NULL); };
    bindX(ind, cSub, np, eff);
    return true;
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
    rk4sSandBuild(A, hbU, pv.nh, spOff, spC, spT, z0, prog[0]);
    rk4sSandBuild(A, hbU, pv.nh, spOff, spC, spT, z1, prog[1]);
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
  bool xOnly(const double *r) {
    for (int c = 0; c < nBase; ++c) if ((hbU < nBase ? c >= hbU : !X[c]) && r[c] != 0.0) bad = true;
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
  int nB = 0, np = 0, nz = 0, nA = 0, nP = 0, mode = 0;
  rk4sVjp *vjp = NULL;
  rkContPair *pr = NULL;
  bool bad = false;
  double lastT = NAN;                                 // time of the history evaluation in Y
  // infusion windows over the knot interval kCur: the maps' forcing (modeled rate / dur, F) and the S-jump windows
  // (winCur: their indices in sjW->wins), whose forcing is the quadrature of rk4sWinForce
  const rk4sInfusMaps *infM = NULL;
  const rk4sSJump *sjW = NULL;
  const std::vector<int> *winCur = NULL;
  size_t kCur = 0;
  std::vector<double> Y, K, ys, zn, rt, at, kbP;      // primal, march stages, tolerances, costate padded to nB rows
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
    B.vjp->eval(t, B.Y.data(), z, f, f + nA);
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
  if (B.infM != NULL) B.infM->forcing(B.kCur, z, nA, f + nA);   // modeled rate / dur / F in a window
  if (B.winCur != NULL && !B.winCur->empty()) {   // S-jump windows: mu += lambda[c] R_p + lambda[S_ca] R_ap (and the pair row)
    const double *kb = z;
    if (nA < B.nB) { std::copy(z, z + nA, B.kbP.begin()); std::fill(B.kbP.begin() + nA, B.kbP.end(), 0.0); kb = B.kbP.data(); }
    for (int w : *B.winCur) rk4sWinForce(*B.sjW, B.sjW->wins[w], kb, nA, f + nA, B.nP > 0 ? f + nA + np : NULL, rk4sAdj().pairNDir);
  }
}

// the Dormand-Prince coefficients are dop853's own (one copy)
#include "dop853Tab.h"

// One step of size h from time t (s = -t) into zn; returns the scaled error (dop853's embedded estimate).
// Only the costate block (the first nA entries) feeds the stages; the quadratures (mu, pairs) just accumulate the
// stage values, so their stage vectors are never formed; the error test covers lambda and mu.
static double rkContStep(rkContBwd &B, double t, double h, const double *z) {
  const int nB = B.nA, nz = B.nz, nT = B.nA + B.np;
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
  static const int J[8] = {0, 5, 6, 7, 8, 9, 10, 11};
  const double *kp[8];
  double b8[8], e8[8];
  for (int j = 0; j < 8; ++j) { kp[j] = K + (size_t)J[j] * nz; b8[j] = DOP853_B[J[j]]; e8[j] = DOP853_E[J[j]]; }
  const double *k1 = kp[0], *k9 = kp[4], *k12 = kp[7];
  double *zn = B.zn.data();
  double e5 = 0.0, e3 = 0.0;
  for (int e = 0; e < nT; ++e) {
    double inc = 0.0, est = 0.0;
    for (int j = 0; j < 8; ++j) { inc += b8[j] * kp[j][e]; est += e8[j] * kp[j][e]; }
    zn[e] = z[e] + h * inc;
    const double sk = B.at[e] + B.rt[e] * std::max(std::fabs(z[e]), std::fabs(zn[e]));
    const double r5 = est / sk, r3 = (inc - DOP853_BHH[0] * k1[e] - DOP853_BHH[1] * k9[e] - DOP853_BHH[2] * k12[e]) / sk;
    e5 += r5 * r5; e3 += r3 * r3;
  }
  for (int e = nT; e < nz; ++e) {
    double inc = 0.0;
    for (int j = 0; j < 8; ++j) inc += b8[j] * kp[j][e];
    zn[e] = z[e] + h * inc;
  }
  double den = e5 + 0.01 * e3; if (den <= 0.0) den = 1.0;
  return std::fabs(h) * e5 / std::sqrt(den * nT);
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

// the static backward-method table: the stepper of a history.  A property of the configuration, never
// of the problem being solved; later rows (stiff, retraced) register here.
static rkContStepFn rkContBwdFor(const rkContHist &) { return rkContMarch; }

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

// the period's history [t, t + T] of the leading nb states; the closing error (relative to the state's size) in mis; NULL or a reason
static const char *rkContSsPeriod(const rkContSsEv &E, t_dydt fn, rx_solving_options *op, rx_solving_options_ind *ind, int nb,
                                  long mxstep, rkContHist &Hp, double &mis) {
  mis = 0.0;
  Hp = rkContHist(); Hp.nb = nb;
  if (E.kind == 2) {   // a constant state: one flat step
    Hp.add(E.t, E.t + 1.0, E.t, 1.0, -3, 6 * (size_t)nb);
    double *c = &Hp.c[0];
    for (int i = 0; i < nb; ++i) { c[i] = E.z0[i]; c[nb + i] = 0.0; c[2 * nb + i] = 0.0; c[3 * nb + i] = E.z0[i]; c[4 * nb + i] = 0.0; c[5 * nb + i] = 0.0; }
    Hp.seal();
    return NULL;
  }
  rkContSink Sk; Sk.nb = nb; Sk.H.nb = nb; Sk.kind = 0;
  const int n = E.neq0;
  int neqv[2] = {n, E.neq1};
  std::vector<double> y(E.z0.begin(), E.z0.begin() + n); y.resize((size_t)n + 4, 0.0);
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  if (rt2 == NULL || at2 == NULL) return "no tolerances";
  std::vector<int> ic;
  if (nb < n) { ic.resize(nb); for (int q = 0; q < nb; ++q) ic[q] = q; }
  const int nIr = op->neq + op->extraCmt;
  std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nIr);
  const int idxSave = ind->idx, doSsSave = ind->doSS; const double ssTimeSave = ind->ssTime;
  for (int q = 0; q < nIr; ++q) ind->InfusionRate[q] = 0.0;
  ind->idx = E.rec; ind->doSS = 1; ind->ssTime = E.t;
  const char *err = NULL;
  double t = E.t;
  rkContSinkRef() = &Sk;
  const int nPh = E.kind == 0 ? 1 : 2;
  for (int ph = 0; ph < nPh && err == NULL; ++ph) {
    const double d = E.kind == 0 ? E.ii : (ph == 0 ? E.dur : E.dur2);
    if (!(d > 0.0)) continue;
    if (E.kind == 1 && E.cmt >= 0 && E.cmt < nIr) ind->InfusionRate[E.cmt] = ph == 0 ? E.rate : E.rate2;
    double hNext = 0.0;
    const int idid = dop853Next(neqv, fn, t, y.data(), t + d, (double *)rt2, (double *)at2, 1, rkContDopOut, 2, NULL, DBL_EPSILON, 0, 0, 0, 0,
                                ind->HMAX, 0.0, mxstep, 1, -1, nb, ic.empty() ? NULL : ic.data(), (int)ic.size(), NULL, ind->id, NULL, &hNext);
    if (idid <= 0) err = "the steady-state period did not integrate";
    t += d;
  }
  rkContSinkRef() = NULL;
  for (int q = 0; q < nIr; ++q) ind->InfusionRate[q] = irSave[q];
  ind->idx = idxSave; ind->doSS = doSsSave; ind->ssTime = ssTimeSave;
  if (err != NULL) return err;
  Hp = std::move(Sk.H); Hp.nb = nb;
  if (Hp.nStep() == 0) return "an empty steady-state period";
  Hp.seal();
  double sc = 0.0, df = 0.0;
  for (int i = 0; i < nb; ++i) { sc = std::max(sc, std::fabs(E.ref[i])); df = std::max(df, std::fabs(y[i] - E.ref[i])); }
  mis = df / (sc + 1e-12);
  return NULL;
}

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(rkContSinkRef());
  rkContSinkRef() = NULL;
  if (!S || failed) return;
  (void)op0;
  rx_solving_options *op = S->O->p;
  rxAdjArenaScope _arena(op->cores);
  // the kernel contexts of this thread belong to the subject and parameters of an earlier solve (a thread solves
  // different subjects, and the same one with other parameters, from call to call): rk4sKernPrep would take the
  // cached "constant parameters" shortcut and keep them.  The discrete solve resets them per subject.
  for (int w = 0; w < 3; ++w) rk4sKst(w).which = -1;
  const int nBase = op->adjNbase, np = op->adjNp, eff = rxEffNeq(ind, op);
  S->H.seal();
  const rkContHist &H = S->H;
  if (ind->err != 0 || ind->rc[0] < 0) return;
  // ---- declines ----
  rkContEv &E = S->ev;
  if (S->coarse) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: the solver records no step history"); return; }
  if (E.bad) { rkContDeclined(op, ind, nBase, np, E.why != NULL ? E.why : "continuous adjoint: unsupported event"); return; }
  if (S->ssBad != NULL) { rkContDeclined(op, ind, nBase, np, S->ssBad); return; }
  if (op->hasDelay) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: delay()"); return; }
  if (ind->extraDoseN != NULL && ind->extraDoseN[0] > 0) {
    // a steady-state infusion pushes its rate switches as extra doses: identity jumps of the costate
    bool onlyInf = !S->ss.empty();
    for (int k = 0; onlyInf && k < ind->extraDoseN[0]; ++k) {
      int wh, cmt, wh100, whI, wh0;
      getWh(ind->extraDoseEvid[k], &wh, &cmt, &wh100, &whI, &wh0);
      onlyInf = whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR;
    }
    if (!onlyInf) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: extra (pushed) doses"); return; }
  }
  if (rx->nMtime > 0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: mtime()"); return; }
  if (op->numLin + op->numLinSens + op->numLinCarry > 0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: linCmt()"); return; }
  // ---- knots: every record's time (the time the forward used) and the recorded events at their knots ----
  const int nT = ind->n_all_times;
  for (int i = 0; i < nT; ++i)
    if (std::isnan(E.recT[i])) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: a record the forward did not reach"); return; }
  std::vector<double> knots(E.recT);
  std::sort(knots.begin(), knots.end());
  {
    std::vector<double> u;
    for (double t : knots)
      if (u.empty() || t - u.back() > 16.0 * DBL_EPSILON * (1.0 + fabs(t))) u.push_back(t);
    knots.swap(u);
  }
  const int nKnot = (int)knots.size();
  auto knotOf = [&](double t) {
    int k = (int)(std::lower_bound(knots.begin(), knots.end(), t - 16.0 * DBL_EPSILON * (1.0 + fabs(t))) - knots.begin());
    return k < nKnot ? k : nKnot - 1;
  };
  std::vector<size_t> boundary(nT, 0), boundaryDose(nT, 0);
  for (int i = 0; i < nT; ++i) { boundary[i] = (size_t)knotOf(E.recT[i]); boundaryDose[i] = E.obsDose[i]; }
  std::vector<rk4s_dose> doses(E.doses);              // an event's step is its knot
  for (rk4s_dose &d : doses) d.step = (size_t)knotOf(E.evT[d.step]);
  std::vector<rk4s_infus> infus(E.infus);
  for (rk4s_infus &f : infus) {
    f.onStep = (size_t)knotOf(E.evT[f.onStep]);
    if (f.offStep != (size_t)-1) f.offStep = (size_t)knotOf(E.evT[f.offStep]);
  }
  const size_t nStep = nKnot > 0 ? (size_t)(nKnot - 1) : 0;
  // history range of every knot interval
  std::vector<size_t> sBeg(nStep, 0), sEnd(nStep, 0);
  std::vector<char> gap(nStep, 0);
  for (size_t k = 0; k < nStep; ++k) {
    const double ta = knots[k], tb = knots[k + 1];
    const double tolA = 16.0 * DBL_EPSILON * (1.0 + fabs(ta)), tolB = 16.0 * DBL_EPSILON * (1.0 + fabs(tb));
    size_t a = (size_t)(std::lower_bound(H.hi.begin(), H.hi.end(), ta + tolA, [](double hi, double v) { return hi <= v; }) - H.hi.begin());
    size_t b = (size_t)(std::lower_bound(H.lo.begin(), H.lo.end(), tb - tolB) - H.lo.begin());
    // no recorded steps: the forward did not integrate here (a reset record is not solved up to);
    // fine while the costate is zero there, a failure otherwise
    if (b <= a) { gap[k] = 1; continue; }
    sBeg[k] = a; sEnd[k] = b;
  }
  // the VJP companion
  rk4sVjp vjp;
  vjp.init(ind, cSub, nBase, np, eff);
  if (!vjp.on) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: no VJP companion"); return; }
  rxAdjVec dx0V;
  rk4sIniDx0(op, ind, cSub, nKnot > 0 ? knots[0] : 0.0, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  // S-jump of the tangent states (a dosing modifier, lag or window quantity that reads a pair direction): the forward
  // applied it (rkContEvPost); its records are mapped to the knot grid like the other events
  rk4sSJump &sj = E.sj;
  if (sj.bad) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: an event the S-jump of the tangent states does not cover"); return; }
  const rk4sSJump *sjB = (sj.on || sj.rm) ? &sj : NULL;
  if (sjB != NULL)
    for (rk4sWin &W : sj.wins) {
      W.on = (size_t)knotOf(E.evT[W.on]);
      if (W.off != (size_t)-1) W.off = (size_t)knotOf(E.evT[W.off]);
    }
  // ---- event maps (the discrete sweep's own, on the knot grid): dF/dp, dlag/dp, the lag rows, the infusion windows ----
  std::vector<double> Ascr(eff, 0.0), lagDfV(E.lagRow);
  const double tEv0 = nKnot > 0 ? knots[0] : 0.0;
  rk4s_doseBlocks db;
  db.fill(cSub, ind, op, tEv0, Ascr.data(), doses, op->adjDfOff, nBase * np);
  if (!S->ss.empty()) {   // a modeled F, lag, rate or duration moves the ss state with the parameters: not covered
    calc_lhs(cSub, tEv0, Ascr.data(), ind->lhs);
    const int offs[4] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDtauOff};
    for (int b = 0; b < 4; ++b) {
      if (offs[b] < 0) continue;
      const size_t len = (size_t)nBase * np * (b == 3 ? nBase : 1);
      for (size_t q = 0; q < len; ++q)
        if (ind->lhs[offs[b] + q] != 0.0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: a steady state with a modeled F, lag, rate or duration"); return; }
    }
  }
  if (sjB != NULL && !rk4sSJBuildEv(sj, vjp, doses, db.lag(), lagDfV, nBase, np)) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: a moving dose without an event record"); return; }
  if (rk4sLagUnres(doses, db.lag(), lagDfV, (size_t)nKnot, nBase, np)) { rkContDeclined(op, ind, nBase, np, rk4sLagWhy); return; }
  const double *lagDf = lagDfV.empty() ? NULL : lagDfV.data();
  // an infusion into a window state (S-jump windows) takes the windows' forcing and moving end, not the maps'
  const bool winOn = sjB != NULL && sjB->win;
  std::vector<rk4s_infus> infusKeep;
  std::vector<std::vector<int> > winL;
  if (winOn) {
    for (const rk4s_infus &f : infus) if (!sjB->winAt(f.cmt)) infusKeep.push_back(f);
    rk4sWinSteps(*sjB, nStep, winL);
  }
  rk4sInfusMaps infM;
  {
    rk4s_rec recT0; recT0.t0.assign(1, tEv0);
    rk4sBuildInfusMaps(op, ind, cSub, recT0, winOn ? infusKeep : infus, nBase, np, (size_t)nKnot, Ascr, infM);
  }
  // the pair quadratures (a K-set pair set or the fixed pair route), when the subject qualifies
  rkContPair pr;
  if (rk4sAdj().pairNDir > 0 && nKnot > 0 && H.nStep() > 0) {
    std::vector<double> y0(nBase, 0.0);
    H.eval(0, knots[0], y0.data(), nBase);
    pr.setup(op, ind, cSub, nBase, np, eff, knots[0], y0.data(), doses, sjB);
  }
  const int nPr = pr.on ? rk4sPairN(pr.nDir) : 0;

  rkContBwd B;
  B.H = &H; B.nB = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp; B.pr = &pr;
  B.infM = &infM; B.sjW = winOn ? sjB : NULL; rxMemAssign(adjointSweep, B.kbP, (size_t)nBase, 0.0);
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  const int nzMax = nBase + np + nPr;
  rxMemAssign(adjointSweep, B.rt, (size_t)nzMax, 0.0); rxMemAssign(adjointSweep, B.at, (size_t)nzMax, 0.0);
  const rkContStepFn bwd = rkContBwdFor(H);
  const double fac = _rkContTolFac;
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  auto setTol = [&]() {   // lambda from its state's tolerances, mu from state 0 (the pair quadratures are not tested)
    for (int i = 0; i < B.nA + np; ++i) {
      const int si = i < B.nA ? i : 0;
      B.rt[i] = fac * (rt2 != NULL ? rt2[si] : op->RTOL); B.at[i] = fac * (at2 != NULL ? at2[si] : op->ATOL);
      if (i >= B.nA && !_rkContQuadErr) B.rt[i] = B.at[i] = 1e30;
    }
  };
  std::vector<double> z((size_t)nzMax);
  bool failedBwd = false;
  // the set's mode (lean, or the pair set through the full / x-only companion) for the costate lam; the pair row to
  // accumulate into (NULL: none)
  auto setMode = [&](const std::vector<double> &lam) -> double * {
    double *prow = pr.pc.row;   // the set that carries the pairs (its sweep points the row)
    if (prow != NULL && std::isnan(prow[0])) prow = NULL;   // pairs given up for this set
    if (prow != NULL && !pr.xOnly(lam.data())) {   // a costate on rows without a tangent: no pair terms, the gradient stays
      for (int q = 0; q < nPr; ++q) prow[q] = R_NaN;
      prow = NULL;
    }
    pr.bad = false;
    B.mode = 0; B.nA = nBase; B.nP = 0;
    if (prow != NULL) {
      bool tail = true;   // the x-only route needs the costate on the leading states only
      for (int j = pr.hbU; tail && j < nBase; ++j) tail = lam[j] == 0.0;
      B.mode = pr.pxOn && tail ? 3 : 2;
      B.nA = B.mode == 3 ? pr.hbU : nBase; B.nP = nPr;
    }
    B.nz = B.nA + np + B.nP;
    setTol();
    return prow;
  };
  auto fail = [&](std::vector<double> &lam) { failedBwd = true; for (int j = 0; j < nBase; ++j) lam[j] = NA_REAL; };
  // one backward march of (lambda, mu, pair quadratures) over the steps [i0, i1) of the history Hp between ta and tb;
  // prow: the pair row to add the quadratures to (NULL: discard them)
  auto march = [&](const rkContHist *Hp, size_t i0, size_t i1, double ta, double tb, std::vector<double> &lam,
                   std::vector<double> &mu, double *prow) -> bool {
    B.H = Hp; B.i0 = i0; B.i1 = i1; B.lastT = NAN; B.bad = false;
    std::copy(lam.begin(), lam.begin() + B.nA, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + B.nA);
    std::fill(z.begin() + B.nA + np, z.begin() + B.nz, 0.0);
    bwd(B, ta, tb, z.data());
    if (B.bad || !std::isfinite(z[0])) { fail(lam); return false; }
    std::copy(z.begin(), z.begin() + B.nA, lam.begin());
    std::copy(z.begin() + B.nA, z.begin() + B.nA + np, mu.begin());
    if (prow != NULL) for (int q = 0; q < B.nP; ++q) prow[q] += z[B.nA + np + q];
    return true;
  };
  auto stepT = [&](size_t k, std::vector<double> &lam, std::vector<double> &mu) {
    const double tb = knots[k + 1], ta = knots[k];
    if (!(tb > ta) || failedBwd) return;
    {   // a zero costate (before the first seed, after a reset) integrates to zero
      bool allZero = true;
      for (int j = 0; allZero && j < nBase; ++j) allZero = lam[j] == 0.0;
      if (allZero) return;
    }
    if (gap[k]) { fail(lam); return; }
    B.kCur = k; B.winCur = winOn && k < winL.size() ? &winL[k] : NULL;
    double *prow = setMode(lam);
    march(&H, sBeg[k], sEnd[k], ta, tb, lam, mu, prow);
  };
  // ---- steady-state doses: the period histories (forward re-solves) ----
  const long mxstep = op->mxstep > 0 ? op->mxstep : 100000;
  std::vector<rkContSsData> ssd(S->ss.size());
  for (size_t e = 0; e < S->ss.size(); ++e) {
    double mis = 0.0;
    const char *er = rkContSsPeriod(S->ss[e], E.sjE.fn, op, ind, nBase, mxstep, ssd[e].H, mis);
    if (er == NULL && mis > 1e-3) er = "the steady-state period does not close (state not converged)";
    if (er != NULL) { rkContDeclined(op, ind, nBase, np, (std::string("continuous adjoint: ") + er).c_str()); return; }
  }
  // the transpose of the ss dose marker d (type 8 / 10): lam is the costate right after the dose.  nu solves
  // (I - M^T) nu = lam (a period; M^T e_j is one backward period march) or J^T nu = -lam (a constant state), and
  // mu (and the pair row) gains the period's quadrature from nu.  ss = 1 replaces the state: nothing flows to before it.
  auto ssEvent = [&](const rk4s_dose &d, std::vector<double> &lam, std::vector<double> &mu) {
    if (failedBwd) return;
    const rkContSsEv &Ev = S->ss[d.ev];
    rkContSsData &D = ssd[d.ev];
    bool allZero = true;
    for (int j = 0; allZero && j < nBase; ++j) allZero = lam[j] == 0.0;
    if (allZero) { if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0); return; }
    double *prow = setMode(lam);
    B.infM = NULL; B.winCur = NULL;   // no events inside a period
    const double hgSave = B.hg;
    B.hg = 0.0;
    const int n = B.nA;
    rkContSsLu &L = D.lu[n == nBase ? 0 : 1];
    std::vector<double> nu(lam.begin(), lam.begin() + n), col(nBase, 0.0), mtmp(np, 0.0);
    const double ta = Ev.t, tb = Ev.t + Ev.T();
    const size_t ns = D.H.nStep();
    bool ok = true;
    // J^T e_k (kind 2) or M^T e_k (a period march) for the unit costates, on the lean VJP over all states (the pair
    // companion takes only costates on rows with a tangent); the first n rows are the matrix column
    auto lean = [&]() { B.mode = 0; B.nA = nBase; B.nP = 0; B.nz = nBase + np; setTol(); };
    std::vector<double> zz((size_t)B.nz, 0.0), ff((size_t)B.nz, 0.0);
    auto rhs = [&](const std::vector<double> &v) {   // the constant state's march right-hand side (J^T v, F_p^T v)
      B.H = &D.H; B.i0 = 0; B.i1 = ns; B.bad = false; B.lastT = NAN; B.step = 0;
      std::fill(zz.begin(), zz.end(), 0.0);
      std::copy(v.begin(), v.begin() + B.nA, zz.begin());
      rkContRhs(B, ta, zz.data(), ff.data());
      return !B.bad;
    };
    if (!L.ok) {
      lean();
      rxMemAssign(adjointSweep, L.A, (size_t)n * n, 0.0); rxMemAssign(adjointSweep, L.piv, n, 0);
      for (int j = 0; ok && j < n; ++j) {
        std::fill(col.begin(), col.end(), 0.0); col[j] = 1.0;
        if (Ev.kind == 2) {
          ok = rhs(col);
          for (int i = 0; ok && i < n; ++i) L.A[(size_t)i * n + j] = ff[i];
        } else {
          std::fill(mtmp.begin(), mtmp.end(), 0.0);
          ok = march(&D.H, 0, ns, ta, tb, col, mtmp, NULL);
          for (int i = 0; ok && i < n; ++i) L.A[(size_t)i * n + j] = (i == j ? 1.0 : 0.0) - col[i];
        }
      }
      ok = ok && luFactor(L.A.data(), n, L.piv.data());
      L.ok = ok;
      prow = setMode(lam);   // back to the set's mode
    }
    if (ok) {
      if (Ev.kind == 2) for (int i = 0; i < n; ++i) nu[i] = -lam[i];
      luSolve(L.A.data(), n, L.piv.data(), nu.data());
      if (prow != NULL)   // the pair companion takes costates on rows with a tangent only (the others are zero)
        for (int c = 0; c < n; ++c) if (pr.hbU < nBase ? c >= pr.hbU : !pr.X[c]) nu[c] = 0.0;
      std::fill(col.begin(), col.end(), 0.0); std::copy(nu.begin(), nu.end(), col.begin());
      if (Ev.kind == 2) {   // f(z) + R e = 0: mu += F_p^T nu
        ok = rhs(col);
        if (ok) {
          for (int p = 0; p < np; ++p) mu[p] += ff[n + p];
          if (prow != NULL) for (int q = 0; q < B.nP; ++q) prow[q] += ff[n + np + q];
        }
      } else {
        ok = march(&D.H, 0, ns, ta, tb, col, mu, prow);
      }
    }
    B.infM = &infM; B.hg = hgSave;
    if (!ok) { fail(lam); return; }
    if (!Ev.ss2) std::fill(lam.begin(), lam.end(), 0.0);
  };
  const std::function<void(const rk4s_dose &, std::vector<double> &, std::vector<double> &)> ssFn = ssEvent;
  rk4s_dde dde;
  // the events: an observation's seed passes the events recorded before it at its knot (seedJ); the costate then
  // crosses each knot's events, latest first, after the interval that starts there (interior).  Reset, bolus F and
  // moving time, replace / multiply, the lagged rate change and the infusion end are rk4sApplyEventJumps and
  // rk4sInfusMaps (the discrete sweep's); the in-window forcing is the quadrature term of rkContRhs.
  auto jumps = [&](size_t n, std::vector<double> &l, std::vector<double> &m, size_t maxIdx) {
    if (doses.empty()) return;
    pr.evPairs(doses, n, l, maxIdx);
    rk4sApplyEventJumps(n, l, m, doses, db, nBase, np, NULL, dx0P, maxIdx, lagDf, NULL, sjB, &ssFn);
  };
  rk4sSeededSweep(op, ind, cSub, nStep, nBase, np, boundary, dde, doses, stepT,
    [&](int i0, size_t s0, std::vector<double> &l, std::vector<double> &m) { jumps(s0, l, m, boundaryDose[i0]); },
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) {
      infM.offBoundary(nn, l.data(), m);
      jumps(nn, l, m, (size_t)-1);
    },
    [&](std::vector<double> &l, std::vector<double> &m) {
      if (pr.on && pr.pev.on && pr.pc.row != NULL) pr.pev.addX2(l.data(), pr.nDir, pr.pc.row);   // x0_ab
      rk4sAddIni(dx0P, l.data(), m.data(), nBase, np);
    },
    pr.on ? &pr.pc : NULL);
}
