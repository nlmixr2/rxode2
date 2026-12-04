#ifndef RXODE2_ADJRETRACERK_H
#define RXODE2_ADJRETRACERK_H
// adjRetraceRK.h -- "retrace" backward-step plug-in of the continuous seeded adjoint for EXPLICIT Runge-Kutta
// forwards.  #included by contadj.h; the single registration point is the last line (rkContPlugAdd).  The plug-in
// knows nothing about seeds, events or the history's interpolants: the core hands it one interval [ta, tb] (steps
// [B.i0, B.i1) of the history) and the packed costate z = (lambda, mu), and gets z at ta.
//
// Forward record, per accepted step (kept by the core with the step): the stage arguments Y_1 .. Y_{s-1} (nb leading
// states each; Y_0 is the step's start state, the step's first block); the step length h and start time t0 are the
// history's own; the tableau is rksGetTableau(200 + the forward's method code), the same tables as the discrete
// seeded adjoint.  dop853 writes its stage arguments itself (dop853.c, one copy per stage); every other explicit
// method has them rebuilt from the step's start state and length (rkContMaterializeStages).
//
// Backward step of one forward step: the transpose of x1 = x0 + h sum_i b_i f(t0 + c_i h, Y_i),
// Y_i = x0 + h sum_j a_ij f(Y_j), in the order of the discrete adjoint's step transpose:
//   kbar_i = h b_i lambda1 + sum_{l > i, descending} h a_li abar_l,  abar_i = J(Y_i)^T kbar_i,  mu += F_p(Y_i)^T kbar_i,
//   lambda0 = lambda1 + sum_i abar_i.
// J^T kbar and F_p^T kbar at a recorded stage state are one VJP companion call.  The backward is the exact adjoint of
// the computed forward steps, so it agrees with the discrete adjoint to roundoff and with the generic walk to tolerance.

// explicit Runge-Kutta forwards (not composites): the plain method code + 200 names the tableau.  rksGetTableau
// answers classical RK4 for a code without a tableau (bs, ab, ...): those forwards take the generic walk.
static int rkRetraceWidth(int kind, const rx_solving_options *op, int nb, bool, int *tab, rkContTabCache &tc) {
  if (kind != 0 || nb <= 0 || op->stiff < 0 || op->stiff >= 130 || op->stiff2 > 0) return 0;
  const rkContTabView &V = tc.get(200 + op->stiff);
  const rksTableau &T = V.T;
  if (T.s < 2 || T.rosenbrock || T.implicitRK) return 0;
  if (op->stiff != 6) {
    const rksTableau &rk4 = tc.get(206).T;
    if (T.s == rk4.s && std::memcmp(T.A, rk4.A, sizeof(T.A)) == 0 && std::memcmp(T.b, rk4.b, sizeof(T.b)) == 0) return 0;
  }
  *tab = 200 + op->stiff;
  return (T.s - 1) * nb;
}

static bool rkRetraceAvail(const rkContBwd &B, double ta, double tb) {
  const rkContHist &H = *B.H;
  if (H.xw <= 0 || H.xtab < 0 || B.i1 <= B.i0 || H.ex.size() != H.nStep() * (size_t)H.xw) return false;
  if ((B.tc->get(H.xtab).s - 1) * H.nb != H.xw) return false;
  // every step is one the plug-in can walk (a step the tableau does not reproduce has a NaN record)
  for (size_t j = B.i0; j < B.i1; ++j) if (H.nq[j] != -4 || !std::isfinite(H.ex[j * (size_t)H.xw])) return false;
  // the interval is exactly covered by the recorded steps
  const double e0 = 1e-9 * (1.0 + std::fabs(ta)), e1 = 1e-9 * (1.0 + std::fabs(tb));
  if (std::fabs(H.lo[B.i0] - ta) > e0 || std::fabs(H.hi[B.i1 - 1] - tb) > e1) return false;
  for (size_t j = B.i0; j + 1 < B.i1; ++j) if (std::fabs(H.hi[j] - H.lo[j + 1]) > e0) return false;
  return true;
}

// the interval's stage maps are the plain VJP (no window forcing): J^T kbar is read in place from the companion's buffer,
// mu and the pair row accumulate in z.  Mode 0 is the lean VJP; mode 3 the x-only companion plus the compiled sandwich.
static bool rkRetraceDirect(const rkContBwd &B) {
  const bool forced = B.infM != NULL && !B.infM->fAny.empty() && B.infM->fAny[B.kCur];
  return (B.mode == 0 || B.mode == 3) && B.nC == 1 && !forced && (B.winCur == NULL || B.winCur->empty());
}

// kbar_i = h (b_i lambda1 + sum_x a_x abar_(l_x)) over the later stages l_x feeding stage i; nA entries, a constant (unrolled,
// accumulated in registers) when NA > 0
template <int NA> static inline void rkRetraceKbar(double *__restrict__ kb, const double *lam1, double h, double bi, const double *ax,
                                                   const int *lx, int nl, const double *abar, int nA) {
  const int n = NA > 0 ? NA : nA;
  double loc[NA > 0 ? NA : 1];
  double *v = NA > 0 ? loc : kb;
#pragma omp simd
  for (int e = 0; e < n; ++e) v[e] = bi * lam1[e];
  for (int x = 0; x < nl; ++x) {
    const double a = ax[x], *r = abar + (size_t)lx[x] * n;
#pragma omp simd
    for (int e = 0; e < n; ++e) v[e] += a * r[e];
  }
#pragma omp simd
  for (int e = 0; e < n; ++e) kb[e] = h * v[e];
}

// stage map of one stage at (ti, Yi) from kbar kb: abar (returned; NULL when the core's map failed), and mu and the
// pair rows added into z.  direct: the VJP in place (J^T kbar stays in the companion's buffer)
static inline __attribute__((always_inline)) const double *rkRetraceMap(rkContBwd &B, rk4sVjp &V, bool direct, bool pairs,
                                                                         double ti, const double *Yi, double *kb, double *z,
                                                                         double *fs, int nA) {
  double *mu = z + nA;
  if (direct) {
    V.evalS(ti, Yi, kb, mu);
    if (pairs) B.pr->sandwich(V, Yi, mu + B.np);
    return V.dbuf.data() + nA;
  }
  B.Yp = Yi; rkContRhsAt(B, ti, kb, fs); B.Yp = NULL;
  if (B.bad) return NULL;
  for (int q = nA; q < B.nz; ++q) z[q] += fs[q];   // mu and the pair rows
  return fs;
}
// the backward step of every recorded step of the interval, last to first.  The stage map kbar -> (abar, mu, pair rows) is
// the core's right-hand side at the recorded stage state (rkContRhsAt), linear in kbar: the VJP in place when that is all
// the interval has, else the core's mode (pair companion, window forcing) unchanged.  NA > 0: nA is a compile-time constant.
template <int NA> static void rkRetraceStepN(rkContBwd &B, double *z) {
  const rkContHist &H = *B.H;
  const rkContTabView &C = B.tc->get(H.xtab);
  const rksTableau &T = C.T;
  const int s = C.s, nA = NA > 0 ? NA : B.nA, nz = B.nz, nb = H.nb;
  const bool direct = rkRetraceDirect(B), pairs = B.mode == 3;
  rk4sVjp &V = pairs ? B.pr->px : *B.vjp;
  // work: abar (one row per stage), the step's start costate, the general stage map's output, its kbar
  rxMemResize(adjointSweep, B.K, (size_t)(s + 2) * nA + (size_t)nz);
  double *abar = B.K.data(), *lam1 = abar + (size_t)s * nA, *fs = lam1 + nA, *kg = fs + nz;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double h = H.h[j], t0 = H.t0[j];
    const double *Y0 = &H.c[H.off[j]], *Ys = &H.ex[j * (size_t)H.xw];
    rxAdjCovStepScope covStep(t0, h);   // a locf / nocb covariate at the step's end is the step's own value, as in the forward
    V.stepBegin();
    for (int e = 0; e < nA; ++e) lam1[e] = z[e];
    for (int i = s - 1; i >= 0; --i) {
      if (T.b[i] == 0.0 && C.off[i + 1] == C.off[i]) {   // dead stage (kbar = 0: b_i = 0 and no later stage reads k_i)
        if (C.cany[i]) std::fill(abar + (size_t)i * nA, abar + (size_t)(i + 1) * nA, 0.0);   // abar_i = 0; B.K is shared work
        continue;
      }
      const int x0 = C.off[i], nl = C.off[i + 1] - x0;
      double *kb = direct ? V.buf.data() + V.nBase : kg;   // direct: kbar is built where the companion reads it
      rkRetraceKbar<NA>(kb, lam1, h, T.b[i], C.a.data() + x0, C.l.data() + x0, nl, abar, nA);
      const double *Yi = i == 0 ? Y0 : Ys + (size_t)(i - 1) * nb, ti = t0 + T.c[i] * h;
      const double *ab = rkRetraceMap(B, V, direct, pairs, ti, Yi, kb, z, fs, nA);
      if (ab == NULL) return;
      if (C.cany[i]) std::copy(ab, ab + nA, abar + (size_t)i * nA);
#pragma omp simd
      for (int e = 0; e < nA; ++e) z[e] += ab[e];
    }
  }
}

static void rkRetraceStep(rkContBwd &B, double, double, double *z) {
  switch (B.nA) {
  case 1: rkRetraceStepN<1>(B, z); break;
  case 2: rkRetraceStepN<2>(B, z); break;
  case 3: rkRetraceStepN<3>(B, z); break;
  case 4: rkRetraceStepN<4>(B, z); break;
  case 5: rkRetraceStepN<5>(B, z); break;
  case 6: rkRetraceStepN<6>(B, z); break;
  case 7: rkRetraceStepN<7>(B, z); break;
  case 8: rkRetraceStepN<8>(B, z); break;
  default: rkRetraceStepN<0>(B, z);
  }
}

static const rkContPlug _rkRetracePlug = {"retrace", rkRetraceWidth, rkRetraceAvail, rkRetraceStep};
static const struct rkRetraceRegister { rkRetraceRegister() { rkContPlugAdd(&_rkRetracePlug); } } _rkRetraceReg;   // the registration point
#endif  // RXODE2_ADJRETRACERK_H
