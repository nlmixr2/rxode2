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
// solving: here every history is walked by one explicit Dormand-Prince 8(5,3) march on the forward's own step
// mesh.

static std::atomic<int> _rkContModeA(0);
static double _rkContTolFac = 1.0;
static int _rkContQuadErr = 1;

// .rxContAdj(): the settings before the change (mode, tolFac, quadErr); NULL / NA leave one unchanged
extern "C" SEXP _rxode2_rxContAdj(SEXP modeS, SEXP tolS, SEXP quadS) {
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(REALSXP, 3));
  REAL(r)[0] = (double)_rkContModeA.load(); REAL(r)[1] = _rkContTolFac; REAL(r)[2] = (double)_rkContQuadErr;
  if (!Rf_isNull(modeS)) _rkContModeA = Rf_asInteger(modeS);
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
  std::vector<size_t> off;
  size_t nStep() const { return lo.size(); }
  void seal() { rxMemResize(adjointSweep, ih, h.size()); for (size_t i = 0; i < h.size(); ++i) ih[i] = 1.0 / h[i]; }
  void add(double a, double b, double o, double hh, int q, size_t nd) {
    lo.push_back(a); hi.push_back(b); t0.push_back(o); h.push_back(hh); nq.push_back(q);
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

bool rkContRecOn(void) { return rkContSinkRef() != NULL; }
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

// start recording this subject's forward (kind 0 generic record loop / dop853, 2 liblsoda); false: nothing to
// record (the mode is off or this is not a seeded solve)
bool rkContBegin(rx_solving_options *op0, int kind) {
  if (rkContSinkRef() != NULL) { delete rkContSinkRef(); rkContSinkRef() = NULL; }
  if (!rkContModeOn() || !rk4sSeedActive() || !rkContSlotOk()) return false;
  rkContOp O(op0); rx_solving_options *op = O.p;
  if (op->adjNbase <= 0) return false;
  rkContSinkRef() = rxMemTag(adjointSweep, new rkContSink());
  rkContSink &S = *rkContSinkRef();
  S.nb = op->adjNbase; S.H.nb = S.nb; S.kind = kind;
  S.nat = kind == 0 && op0->stiff == 0 && op0->stiff2 <= 0;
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

// ---- backward ----
struct rkContBwd {
  const rkContHist *H = NULL;
  size_t i0 = 0, i1 = 0, step = 0; double hg = 0.0;   // steps of the current interval, the step being marched, the step size carried
  int nB = 0, np = 0, nz = 0;                         // base states, parameters, backward state (lambda, mu)
  int e0 = 0, e1 = 0;                                 // rows of z that drive the step size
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

// the Dormand-Prince coefficients are dop853's own (one copy)
#include "dop853Tab.h"

// One step of size h from time t (s = -t) into zn; returns the scaled error (dop853's embedded estimate) of the
// rows e0..e1 (the quadrature: the gradient is what must meet the tolerance, and the costate where the primal
// is negligible is far more demanding than anything it feeds into the gradient).
// Only the costate block (the first nB entries) feeds the stages; the quadratures (mu) just accumulate the
// stage values, so their stage vectors are never formed.
static double rkContStep(rkContBwd &B, double t, double h, const double *z) {
  const int nB = B.nB, nz = B.nz;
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
  for (int e = 0; e < nz; ++e) {
    double inc = 0.0, est = 0.0;
    for (int j = 0; j < 8; ++j) { inc += b8[j] * kp[j][e]; est += e8[j] * kp[j][e]; }
    zn[e] = z[e] + h * inc;
    if (e < B.e0 || e >= B.e1) continue;
    const double sk = B.at[e] + B.rt[e] * std::max(std::fabs(z[e]), std::fabs(zn[e]));
    const double r5 = est / sk, r3 = (inc - DOP853_BHH[0] * k1[e] - DOP853_BHH[1] * k9[e] - DOP853_BHH[2] * k12[e]) / sk;
    e5 += r5 * r5; e3 += r3 * r3;
  }
  double den = e5 + 0.01 * e3; if (den <= 0.0) den = 1.0;
  return std::fabs(h) * e5 / std::sqrt(den * (B.e1 - B.e0));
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

// end of the subject's forward: the backward over its history and the seeds
void rkContEnd(rx_solve *rx, rx_solving_options *op0, rx_solving_options_ind *ind, int cSub, bool failed) {
  std::unique_ptr<rkContSink> S(rkContSinkRef());
  rkContSinkRef() = NULL;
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
    // a modeled F, lag, rate, duration or dose-time delay: a nonzero block at any dose record, evaluated as
    // the forward saw it there (calc_lhs refreshes the covariates of record ind->idx)
    std::vector<double> a(eff, 0.0);
    const int offs[4] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDtauOff};
    const int idx0 = ind->idx;
    bool modeled = false;
    for (int b = 0; b < 4 && !modeled; ++b) {
      if (offs[b] < 0) continue;
      const size_t len = (size_t)nBase * np * (b == 3 ? nBase : 1);
      for (int i = 0; i < ind->n_all_times && !modeled; ++i) {
        if (!isDose(getEvid(ind, ind->ix[i]))) continue;
        ind->idx = i;
        calc_lhs(cSub, getTime(ind->ix[i], ind), a.data(), ind->lhs);
        for (size_t q = 0; q < len && !modeled; ++q) modeled = ind->lhs[offs[b] + q] != 0.0;
      }
    }
    ind->idx = idx0;
    if (modeled) { rkContDeclined(op, ind, nBase, np, "continuous adjoint: modeled F, lag, rate, duration or delay"); return; }
  }
  // ---- records: knots, resets ----
  const int nT = ind->n_all_times;
  std::vector<double> tRec(nT);
  std::vector<char> isReset(nT, 0);
  std::vector<int> resetRec;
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
    if (isReset[i]) { resetAt[boundary[i]] = 1; resetRec.push_back(i); }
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
  vjp.lean = true;   // the backward only needs J^T lambda and F_p^T lambda: the VJP-only kernel, not the full companion
  // the initial condition's derivative with the covariates of the record it is set at: the first record, and
  // each reset record (cmt(0) reads the reset record's covariates, #1587)
  const int idxIni = ind->idx;
  auto dx0Of = [&](int rec, double t, rxAdjVec &v) {
    ind->idx = rec;
    rk4sIniDx0(op, ind, cSub, t, eff, nBase, np, v);
  };
  rxAdjVec dx0V;
  dx0Of(0, nKnot > 0 ? knots[0] : 0.0, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  std::vector<rxAdjVec> dx0R(resetRec.size());
  std::vector<int> resetIx(nKnot > 0 ? nKnot : 1, -1);
  for (size_t r = 0; r < resetRec.size(); ++r) {
    dx0Of(resetRec[r], tRec[resetRec[r]], dx0R[r]);
    resetIx[boundary[resetRec[r]]] = (int)r;
  }
  ind->idx = idxIni;

  rkContBwd B;
  B.H = &H; B.nB = nBase; B.np = np; B.nz = nBase + np; B.vjp = &vjp;
  rxMemAssign(adjointSweep, B.Y, (size_t)nBase, 0.0);
  rxMemAssign(adjointSweep, B.rt, (size_t)B.nz, 0.0); rxMemAssign(adjointSweep, B.at, (size_t)B.nz, 0.0);
  const rkContStepFn bwd = rkContBwdFor(H);
  const double fac = _rkContTolFac;
  const double *rt2 = ind->rtol2 != NULL ? ind->rtol2 : op->rtol2, *at2 = ind->atol2 != NULL ? ind->atol2 : op->atol2;
  for (int i = 0; i < B.nz; ++i) {   // lambda from its state's tolerances, the quadratures from state 0
    const int si = i < nBase ? i : 0;
    B.rt[i] = fac * (rt2 != NULL ? rt2[si] : op->RTOL); B.at[i] = fac * (at2 != NULL ? at2[si] : op->ATOL);
  }
  B.e0 = _rkContQuadErr ? nBase : 0; B.e1 = _rkContQuadErr ? B.nz : nBase;
  std::vector<double> z((size_t)B.nz);
  // the dose-history state of the interval starting at ta: the last snapshot taken at or before it
  const int ncmt = rx->op->neq + rx->op->extraCmt;
  std::vector<double> dsEnd(3 + 3 * (size_t)ncmt);
  rkContDoseGet(ind, ncmt, dsEnd.data());
  auto dsAt = [&](double ta) -> const double * {
    if (S->dsT.empty() || S->dsN != (int)dsEnd.size()) return dsEnd.data();
    const size_t k = (size_t)(std::upper_bound(S->dsT.begin(), S->dsT.end(), ta + 16.0 * DBL_EPSILON * (1.0 + fabs(ta))) - S->dsT.begin());
    return k == 0 ? dsEnd.data() : &S->ds[(k - 1) * dsEnd.size()];
  };
  // a failed interval: the set's costate and gradient are NaN (failedBwd is per cover set: fin clears it)
  bool failedBwd = false;
  auto fail = [&](std::vector<double> &lam, std::vector<double> &mu) {
    failedBwd = true;
    std::fill(lam.begin(), lam.end(), NA_REAL);
    std::fill(mu.begin(), mu.end(), NA_REAL);
  };
  auto stepT = [&](size_t k, std::vector<double> &lam, std::vector<double> &mu) {
    const double tb = knots[k + 1], ta = knots[k];
    if (!(tb > ta) || failedBwd) return;
    {   // a zero costate (before the first seed, after a reset) integrates to zero
      bool allZero = true;
      for (int j = 0; allZero && j < nBase; ++j) allZero = lam[j] == 0.0;
      if (allZero) return;
    }
    if (gap[k]) { fail(lam, mu); return; }
    B.i0 = sBeg[k]; B.i1 = sEnd[k]; B.lastT = NAN; B.bad = false;
    std::copy(lam.begin(), lam.begin() + nBase, z.begin());
    std::copy(mu.begin(), mu.begin() + np, z.begin() + nBase);
    rkContDoseSet(ind, ncmt, dsAt(ta));
    bwd(B, ta, tb, z.data());
    rkContDoseSet(ind, ncmt, dsEnd.data());
    if (B.bad || !std::isfinite(z[0])) { fail(lam, mu); return; }
    std::copy(z.begin(), z.begin() + nBase, lam.begin());
    std::copy(z.begin() + nBase, z.end(), mu.begin());
  };
  std::vector<rk4s_dose> noDoses;
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, nStep, nBase, np, boundary, dde, noDoses, stepT,
    [&](int, size_t, std::vector<double> &, std::vector<double> &) {},
    [&](size_t nn, std::vector<double> &l, std::vector<double> &m) {
      if (nn < resetAt.size() && resetAt[nn] && !failedBwd) {   // a reset restores the initial condition
        const rxAdjVec &d = dx0R[resetIx[nn]];
        rk4sAddIni(d.empty() ? NULL : d.data(), l.data(), m.data(), nBase, np);
        std::fill(l.begin(), l.end(), 0.0);
      }
    },
    [&](std::vector<double> &l, std::vector<double> &m) {
      if (!failedBwd) rk4sAddIni(dx0P, l.data(), m.data(), nBase, np);
      failedBwd = false;
    });
}
#endif  // RXODE2_CONTADJ_H
