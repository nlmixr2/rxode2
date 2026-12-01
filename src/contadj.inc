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
// solving: every history is walked by one explicit Dormand-Prince 8(5,3) march on the forward's own step
// mesh (the generic walk), or, with options(backward = "retrace") and a forward that recorded its stage data,
// by that forward's retrace plug-in (adjRetraceRK.inc).

static std::atomic<int> _rkContModeA(0);
static double _rkContTolFac = 1.0;
static int _rkContQuadErr = 1;
// the backward of a forward that recorded plug-in data: 2 retrace plug-in (default), 1 generic walk
static std::atomic<int> _rkContBwdMode(2);

// .rxContAdj(): the settings before the change (mode, tolFac, quadErr, backward); NULL / NA leave one unchanged
extern "C" SEXP _rxode2_rxContAdj(SEXP modeS, SEXP tolS, SEXP quadS, SEXP bwdS) {
  SEXP r = PROTECT(Rf_allocVector(REALSXP, 4));
  REAL(r)[0] = (double)_rkContModeA.load(); REAL(r)[1] = _rkContTolFac; REAL(r)[2] = (double)_rkContQuadErr;
  REAL(r)[3] = (double)_rkContBwdMode.load();
  if (!Rf_isNull(bwdS) && Rf_asInteger(bwdS) != NA_INTEGER) _rkContBwdMode = Rf_asInteger(bwdS) == 1 ? 1 : 2;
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
// (6 nb), >= 0 LSODA's Nordsieck polynomial of order nq (nq + 1 nb), -4 a plug-in-only step: its start state
// (nb), no interpolant.  A plug-in that retraces the forward's own steps also gets a per-step record (ex, xw
// doubles per step, opaque to the core) and owns the history (plug).
struct rkContPlug;
struct rkContHist {
  int nb = 0;
  std::vector<double> ex; int xw = 0, xtab = -1; const rkContPlug *plug = NULL;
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

// the tableau of a method code (rksGetTableau), cached per thread: the plug-ins read it once per interval.  A
// reference stays valid until two other codes are fetched on the same thread.
static const rksTableau &rksTableauCached(int method) {
  static thread_local std::unique_ptr<rksTableau> tab[2];
  static thread_local int code[2] = {INT_MIN, INT_MIN}, next = 0;
  for (int i = 0; i < 2; ++i) if (code[i] == method) return *tab[i];
  const int i = next; next ^= 1;
  if (!tab[i]) tab[i].reset(new rksTableau);
  *tab[i] = rksGetTableau(method); code[i] = method;
  return *tab[i];
}

// ---- the backward-step plug-ins: one registration point ----
// The core (adjoint ODE, seeds, jumps, declines) is written once; the backward step of one interval between
// records is the generic walk (rkContMarch) or the plug-in of a forward that recorded its own stage data.  A
// plug-in knows nothing about seeds, events or the history's interpolants: it gets one interval [ta, tb]
// (steps [i0, i1) of the history) and the packed costate z = (lambda, mu), and returns z at ta.  Each plug-in
// file registers itself once with rkContPlugAdd (adjRetraceRK.inc is the only one so far).
struct rkContBwd;
struct rkContPlug {
  const char *name;
  // per-step record width (doubles) of the forward (kind, op, nb leading states; native: the solver records itself)
  // that this plug-in walks, 0 if it does not; *tab = its table id
  int (*recWidth)(int kind, const rx_solving_options *op, int nb, bool native, int *tab);
  // can the plug-in walk the interval [ta, tb]?  (false declines the subject: there is no fallback)
  bool (*avail)(const rkContBwd &B, double ta, double tb);
  void (*step)(rkContBwd &B, double ta, double tb, double *z);
};
static const rkContPlug *_rkContPlugs[4] = {NULL, NULL, NULL, NULL};
static void rkContPlugAdd(const rkContPlug *p) { for (int i = 0; i < 4; ++i) if (_rkContPlugs[i] == NULL) { _rkContPlugs[i] = p; return; } }

// The recording of one subject's forward (a thread solves one subject at a time).
struct rkContSink {
  rkContHist H;
  int nb = 0, kind = 0;                       // kind: 0 generic record loop / dop853, 2 liblsoda
  bool gen = false, nat = false;              // gen: inside a segment solve; nat: dop853's own dense output is the source
  std::vector<double> tt, yy;                 // this segment's accepted step points
  long long nAcc = 0, natN = 0;               // step hooks fired (points / native steps) in this segment
  bool coarse = false;                        // a segment no step hook saw: no usable history
  int neq[2] = {0, 0}; int nOde = 0;
  t_dydt fn = NULL;
  std::vector<double> xbuf, yPrev;            // plug-in record: the solver's stage buffer (native), the last step's end state
  bool rec = false;                           // plug-in record rebuilt from the step points (explicit RK that is not dop853)
};
static thread_local rkContSink *_rkSink = NULL;

bool rkContRecOn(void) { return _rkSink != NULL; }
// dop853 computes its dense output unless a plug-in walks the stages
bool rkContDense(void) { return _rkSink == NULL || _rkSink->H.xw <= 0; }
int rkContNrd(void) { return _rkSink != NULL ? _rkSink->nb : 0; }
// the solver's own dense output is the source (plain dop853)
bool rkContNative(void) { return _rkSink != NULL && _rkSink->nat; }

// the op a thread with its own adjoint layout solves on (rk4sOnLay)
struct rkContOp {
  rx_solving_options oc; rx_solving_options *p;
  explicit rkContOp(rx_solving_options *op) {
    rk4sAdjSt *t = rk4sAdjMine();
    if (t != NULL && t->layOn) { oc = *op; rxAdjLaySet(&oc, t->lay); p = &oc; } else p = op;
  }
};

// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda); false: nothing to
// record (the mode is off or this is not a seeded solve)
bool rkContBegin(rx_solving_options *op0, int kind) {
  if (_rkSink != NULL) { delete _rkSink; _rkSink = NULL; }
  if (!rkContModeOn() || !rk4sSeedActive()) return false;
  rkContOp O(op0); rx_solving_options *op = O.p;
  if (op->adjNbase <= 0) return false;
  _rkSink = new rkContSink();
  rkContSink &S = *_rkSink;
  S.nb = op->adjNbase; S.H.nb = S.nb; S.kind = kind;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
  // the backward plug-in that walks this forward's own steps (fixed by the configuration and the forward's method)
  if (_rkContBwdMode.load() == 2)
    for (int i = 0; i < 4 && _rkContPlugs[i] != NULL && S.H.plug == NULL; ++i) {
      const int w = _rkContPlugs[i]->recWidth(kind, op0, S.nb, S.nat, &S.H.xtab);
      if (w > 0) { S.H.xw = w; S.H.plug = _rkContPlugs[i]; S.xbuf.assign((size_t)w, 0.0); S.rec = kind == 0 && !S.nat; }
    }
  return true;
}

// ---- the generic producer ----
// start of one interval's solve (rxSegmentSolve): the model context and the first point
void rkContSegBegin(int *neq, t_dydt fn, double xp, const double *yp) {
  rkContSink *S = _rkSink;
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
  rkContSink *S = _rkSink;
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
// the step points (tt, yy) of an explicit Runge-Kutta forward as plug-in-only steps (type -4: the start state) with
// their record: the stage arguments Y_1 .. Y_{s-1} of the method's own tableau, rebuilt from the step's start state
// and length (s - 1 right-hand sides per step).  The step end is checked against the recorded one; a step the
// tableau does not reproduce (a solver step that is not one tableau step) gets a NaN record and the subject is
// declined by the plug-in's avail.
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
      ok = ok && std::fabs(y0[e] + h * v - ye) <= 1e-8 * (std::fabs(ye) + std::fabs(y0[e])) + 1e-13;
    }
    const size_t o = H.c.size();
    H.add(t0, S.tt[j], t0, h, -4, (size_t)nb);
    std::copy(y0, y0 + nb, &H.c[o]);
    H.ex.resize(H.ex.size() + (size_t)H.xw, NAN);
    if (ok) std::copy(Y.begin() + nb, Y.begin() + (size_t)s * nb, H.ex.end() - H.xw);
  }
}
// end of one interval's solve: the end point; the points become steps unless the solver pushed its own
void rkContSegEnd(double xout, const double *yp) {
  rkContSink *S = _rkSink;
  if (S == NULL || !S->gen) return;
  if (S->nAcc == 0 && S->natN == 0 && xout > S->tt[0]) S->coarse = true;
  rkContAcc(xout, yp);
  S->gen = false;
  if (S->natN == 0) {
    if (S->rec) rkContMaterializeStages(*S, rksTableauCached(S->H.xtab));
    else rkContMaterialize(*S);
  }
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
  rkContSink *S = _rkSink;
  if (S == NULL) return;
  if (!(x != xold)) { if (S->H.xw > 0) S->yPrev.assign(y, y + S->H.nb); return; }   // the interval's start point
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
extern "C" double *rkContStgBuf(void *solout, int n, int *nbOut) {
  rkContSink *S = _rkSink;
  if (S == NULL || S->H.xw <= 0 || !S->nat || (void *)solout != (void *)&rkContDopOut || n < S->nb) return NULL;
  *nbOut = S->nb;
  return S->xbuf.data();
}
// yh: 1-based Nordsieck array of the last accepted step (yh[j][i], j = 1..nq+1, i = 1..neq)
void rkContPushLs(double tn, double hu, double h, int nq, double **yh) {
  rkContSink *S = _rkSink;
  if (S == NULL) return;
  rkContHist &H = S->H; const int nb = H.nb;
  const size_t o = H.c.size();
  H.add(tn - hu, tn, tn, h, nq, (size_t)(nq + 1) * nb);
  for (int j = 0; j <= nq; ++j)
    for (int i = 0; i < nb; ++i) H.c[o + (size_t)j * nb + i] = yh[j + 1][i + 1];
}

// ---- backward ----
struct rkContBwd {
  const rkContHist *H = NULL;
  size_t i0 = 0, i1 = 0, step = 0; double hg = 0.0;   // steps of the current interval, the step being marched, the step size carried
  int nB = 0, np = 0, nz = 0;                         // base states, parameters, backward state (lambda, mu)
  rk4sVjp *vjp = NULL;
  bool bad = false;
  double lastT = NAN;                                 // time of the history evaluation in Y
  std::vector<double> Y, K, ys, zn, rt, at;           // primal, march stages, tolerances
};
typedef void (*rkContStepFn)(rkContBwd &, double ta, double tb, double *z);

// s = -t:  d lambda/ds = J^T lambda,  d mu/ds = F_p^T lambda; linear in z, the primal from the history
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
  std::fill(f + B.nB, f + B.nB + B.np, 0.0);
  B.vjp->eval(t, B.Y.data(), z, f, f + B.nB);
}

// dop853's twelve stages (Dormand-Prince 8th order), row = stage, column = earlier stage
static const double kRkA[12][11] = {
  {0},
  {0.05260015195876773},
  {0.0197250569845379, 0.0591751709536137},
  {0.02958758547680685, 0, 0.08876275643042054},
  {0.2413651341592667, 0, -0.8845494793282861, 0.924834003261792},
  {0.037037037037037035, 0, 0, 0.17082860872947386, 0.12546768756682242},
  {0.037109375, 0, 0, 0.17025221101954405, 0.06021653898045596, -0.017578125},
  {0.03709200011850479, 0, 0, 0.17038392571223998, 0.10726203044637328, -0.015319437748624402, 0.008273789163814023},
  {0.6241109587160757, 0, 0, -3.3608926294469414, -0.868219346841726, 27.59209969944671, 20.154067550477894, -43.48988418106996},
  {0.47766253643826434, 0, 0, -2.4881146199716677, -0.590290826836843, 21.230051448181193, 15.279233632882423, -33.28821096898486, -0.020331201708508627},
  {-0.9371424300859873, 0, 0, 5.186372428844064, 1.0914373489967295, -8.149787010746927, -18.52006565999696, 22.739487099350505, 2.4936055526796523, -3.0467644718982196},
  {2.273310147516538, 0, 0, -10.53449546673725, -2.0008720582248625, -17.9589318631188, 27.94888452941996, -2.8589982771350235, -8.87285693353063, 12.360567175794303, 0.6433927460157636}};
static const double kRkC[12] = {0, 0.05260015195876773, 0.0789002279381516, 0.1183503419072274, 0.2816496580927726, 1.0 / 3.0, 0.25,
  0.3076923076923077, 0.6512820512820513, 0.6, 0.8571428571428571, 1.0};
static const double kRkB[12] = {0.054293734116568765, 0, 0, 0, 0, 4.450312892752409, 1.8915178993145003, -5.801203960010585,
  0.3111643669578199, -0.1521609496625161, 0.20136540080403034, 0.04471061572777259};
// embedded 5th / 3rd order error weights (dop853's er, bhh), by stage
static const double kRkE[12] = {0.1312004499419488073e-1, 0, 0, 0, 0, -0.1225156446376204441e1, -0.4957589496572501915,
  0.1664377182454986537e1, -0.3503288487499736817, 0.3341791187130174790, 0.8192320648511571247e-1, -0.2235530786388629526e-1};

// One step of size h from time t (s = -t) into zn; returns the scaled error (dop853's embedded estimate).
// Only the costate block (the first nB entries) feeds the stages; the quadratures (mu) just accumulate the
// stage values, so their stage vectors are never formed.
static double rkContStep(rkContBwd &B, double t, double h, const double *z) {
  const int nB = B.nB, nz = B.nz;
  double *K = B.K.data(), *ys = B.ys.data();
  rkContRhs(B, t, z, K);
  for (int s = 1; s < 12; ++s) {
    for (int e = 0; e < nB; ++e) ys[e] = z[e];
    for (int i = 0; i < s; ++i) {
      const double a = h * kRkA[s][i];
      if (a != 0.0) { const double *k = K + (size_t)i * nz; for (int e = 0; e < nB; ++e) ys[e] += a * k[e]; }
    }
    rkContRhs(B, t - kRkC[s] * h, ys, K + (size_t)s * nz);
  }
  static const int J[8] = {0, 5, 6, 7, 8, 9, 10, 11};
  const double *kp[8];
  double b8[8], e8[8];
  for (int j = 0; j < 8; ++j) { kp[j] = K + (size_t)J[j] * nz; b8[j] = kRkB[J[j]]; e8[j] = kRkE[J[j]]; }
  const double *k1 = kp[0], *k9 = kp[4], *k12 = kp[7];
  double *zn = B.zn.data();
  double e5 = 0.0, e3 = 0.0;
  for (int e = 0; e < nz; ++e) {
    double inc = 0.0, est = 0.0;
    for (int j = 0; j < 8; ++j) { inc += b8[j] * kp[j][e]; est += e8[j] * kp[j][e]; }
    zn[e] = z[e] + h * inc;
    const double sk = B.at[e] + B.rt[e] * std::max(std::fabs(z[e]), std::fabs(zn[e]));
    const double r5 = est / sk, r3 = (inc - 0.244094488188976377952755905512 * k1[e] - 0.733846688281611857341361741547 * k9[e] -
                                        0.220588235294117647058823529412e-1 * k12[e]) / sk;
    e5 += r5 * r5; e3 += r3 * r3;
  }
  double den = e5 + 0.01 * e3; if (den <= 0.0) den = 1.0;
  return std::fabs(h) * e5 / std::sqrt(den * nz);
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

// the retrace plug-ins: one file each, one registration point (rkContPlugAdd)
#include "adjRetraceRK.inc"

// the static backward-method table: the stepper of a history.  A property of the configuration and of the
// forward's method, never of the problem being solved:
//   forward                                           backward = "retrace" (default)   backward = "generic"
//   explicit Runge-Kutta with a tableau (dop853, ...) retrace-RK                       generic walk
//   every other forward                               generic walk                     generic walk
// A plug-in that cannot walk its interval declines the subject; there is no fallback to another method.
struct rkContBwdRow { rkContStepFn step; const rkContPlug *plug; };
static rkContBwdRow rkContBwdFor(const rkContHist &H) {
  if (H.plug != NULL && H.xw > 0 && _rkContBwdMode.load() == 2) return {H.plug->step, H.plug};
  return {rkContMarch, NULL};
}

static void rkContDeclined(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, const char *why) {
  rk4sRefuse(op, ind, nBase, np, op->adjSensOff, why);
}

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(_rkSink);
  _rkSink = NULL;
  if (!S || failed) return;
  rkContOp O(op0); rx_solving_options *op = O.p;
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
  if (S->coarse) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: the solver records no step history"); return; }
  if (op->hasDelay) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: delay()"); return; }
  if (ind->extraDoseN != NULL && ind->extraDoseN[0] > 0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: extra (lagged / repeated) doses"); return; }
  if (rx->nMtime > 0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: mtime()"); return; }
  if (op->numLin + op->numLinSens + op->numLinCarry > 0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: linCmt()"); return; }
  {
    // a modeled F, lag, rate, duration or dose-time delay: a nonzero block
    std::vector<double> a(eff, 0.0);
    calc_lhs(cSub, getAllTimes(ind, 0), a.data(), ind->lhs);
    const int offs[4] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDtauOff};
    for (int b = 0; b < 4; ++b) {
      if (offs[b] < 0) continue;
      const size_t len = (size_t)nBase * np * (b == 3 ? nBase : 1);
      for (size_t q = 0; q < len; ++q)
        if (ind->lhs[offs[b] + q] != 0.0) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: modeled F, lag, rate, duration or delay"); return; }
    }
  }
  // ---- records: knots, resets ----
  const int nT = ind->n_all_times;
  std::vector<double> tRec(nT);
  std::vector<char> isReset(nT, 0);
  for (int i = 0; i < nT; ++i) {
    const int ev = getEvid(ind, ind->ix[i]);
    tRec[i] = getTime(ind->ix[i], ind);
    if (ev == 3) { isReset[i] = 1; continue; }
    if (isObs(ev)) continue;
    if (!isDose(ev)) continue;
    int wh, cmt, wh100, whI, wh0;
    getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
    const bool ok = (whI == EVIDF_NORMAL || whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) &&
      (wh0 == EVID0_REGULAR || wh0 == EVID0_RATEADJ || wh0 == EVID0_INFRM || wh0 == EVID0_PHANTOM);
    if (!ok) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: modeled rate/duration, replace, multiply, ss or an unsupported dose type"); return; }
  }
  std::vector<double> knots(tRec);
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
  std::vector<size_t> boundary(nT, 0);
  std::vector<char> resetAt(nKnot > 0 ? nKnot : 1, 0), obsAt(nKnot > 0 ? nKnot : 1, 0);
  for (int i = 0; i < nT; ++i) {
    boundary[i] = (size_t)knotOf(tRec[i]);
    if (isReset[i]) resetAt[boundary[i]] = 1;
    if (getEvid(ind, ind->ix[i]) == 0) obsAt[boundary[i]] = 1;
  }
  for (int k = 0; k < nKnot; ++k)
    if (resetAt[k] && obsAt[k]) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: an observation at a reset time"); return; }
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

  rkContBwd B;
  B.H = &H; B.nB = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp;
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  rxMemAssign(adjointSweep, B.rt, (size_t)B.nz, 0.0); rxMemAssign(adjointSweep, B.at, (size_t)B.nz, 0.0);
  const rkContBwdRow bwd = rkContBwdFor(H);
  const double fac = _rkContTolFac;
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  for (int i = 0; i < B.nz; ++i) {   // lambda from its state's tolerances, the quadratures from state 0
    const int si = i < nBase ? i : 0;
    B.rt[i] = fac * (rt2 != NULL ? rt2[si] : op->RTOL); B.at[i] = fac * (at2 != NULL ? at2[si] : op->ATOL);
    if (i >= nBase && !_rkContQuadErr) B.rt[i] = B.at[i] = 1e30;
  }
  if (bwd.plug != NULL)   // the plug-in must be able to walk every interval (one decline, no fallback)
    for (size_t k = 0; k < nStep; ++k) {
      if (gap[k]) continue;
      B.i0 = sBeg[k]; B.i1 = sEnd[k];
      if (!bwd.plug->avail(B, knots[k], knots[k + 1])) {
        rkContDeclined(op, ind, nBase, np, "continuous adjoint: the forward's recorded steps cannot be retraced (backward = \"generic\" walks any history)");
        return;
      }
    }
  std::vector<double> z((size_t)B.nz);
  bool failedBwd = false;
  auto stepT = [&](size_t k, std::vector<double> &lam, std::vector<double> &mu) {
    const double tb = knots[k + 1], ta = knots[k];
    if (!(tb > ta) || failedBwd) return;
    {   // a zero costate (before the first seed, after a reset) integrates to zero
      bool allZero = true;
      for (int j = 0; allZero && j < nBase; ++j) allZero = lam[j] == 0.0;
      if (allZero) return;
    }
    if (gap[k]) { failedBwd = true; for (int j = 0; j < nBase; ++j) lam[j] = NA_REAL; return; }
    B.i0 = sBeg[k]; B.i1 = sEnd[k]; B.lastT = NAN; B.bad = false;
    std::copy(lam.begin(), lam.begin() + nBase, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + nBase);
    bwd.step(B, ta, tb, z.data());
    if (B.bad || !std::isfinite(z[0])) { failedBwd = true; for (int j = 0; j < nBase; ++j) lam[j] = NA_REAL; return; }
    std::copy(z.begin(), z.begin() + nBase, lam.begin());
    std::copy(z.begin() + nBase, z.end(), mu.begin());
  };
  std::vector<rk4s_dose> noDoses;
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, nStep, nBase, np, boundary, dde, noDoses, stepT,
    [&](int, size_t, std::vector<double> &, std::vector<double> &) {},
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) {
      if (nn < resetAt.size() && resetAt[nn]) {   // a reset restores the initial condition
        rk4sAddIni(dx0P, l.data(), m.data(), nBase, np);
        std::fill(l.begin(), l.end(), 0.0);
      }
    },
    [&](std::vector<double> &l, std::vector<double> &m) { rk4sAddIni(dx0P, l.data(), m.data(), nBase, np); });
}
