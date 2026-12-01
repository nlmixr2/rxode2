// adjRetraceRK.inc -- "retrace" backward-step plug-in of the continuous seeded adjoint for EXPLICIT Runge-Kutta
// forwards.  #included by contadj.inc; the single registration point is the last line (rkContPlugAdd).  The plug-in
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

#define RK_RETRACE_MAXNX 128   // nonzero entries a_li of a tableau: the step's column pointers live on the stack

// explicit Runge-Kutta forwards (not composites): the plain method code + 200 names the tableau.  rksGetTableau
// answers classical RK4 for a code without a tableau (bs, ab, ...): those forwards take the generic walk.
static int rkRetraceWidth(int kind, const rx_solving_options *op, int nb, bool, int *tab, rkContTabCache &tc) {
  if (kind != 0 || nb <= 0 || op->stiff < 0 || op->stiff >= 130 || op->stiff2 > 0) return 0;
  const rkContTabView &V = tc.get(200 + op->stiff);
  const rksTableau &T = V.T;
  if (T.s < 2 || T.rosenbrock || T.implicitRK || V.off[V.s] > RK_RETRACE_MAXNX) return 0;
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

// the interval's stage maps are the plain lean VJP (no window forcing, no pair rows): J^T kbar read in place from its buffer
static bool rkRetraceLean(const rkContBwd &B) {
  const bool forced = B.infM != NULL && !B.infM->fAny.empty() && B.infM->fAny[B.kCur];
  return B.mode == 0 && !forced && (B.winCur == NULL || B.winCur->empty());
}

// the backward step of every recorded step of the interval, last to first.  The stage map kbar -> (abar, mu, pair rows) is
// the core's right-hand side at the recorded stage state (rkContRhsAt), linear in kbar: the lean VJP in place when that is
// all the interval has, else the core's mode (pair companion, x-only kernel and sandwich, window forcing) unchanged.
static void rkRetraceStep(rkContBwd &B, double, double, double *z) {
  const rkContHist &H = *B.H;
  const rkContTabView &C = B.tc->get(H.xtab);
  const rksTableau &T = C.T;
  const int s = C.s, nA = B.nA, nz = B.nz, nb = H.nb, nx = C.off[s];
  const bool lean = rkRetraceLean(B);
  // work: abar (one row per stage), the stage costate kbar, the step's start costate, h a_li, the general stage map's output
  rxMemResize(adjointSweep, B.K, (size_t)(s + 2) * nA + (size_t)nx + (size_t)nz);
  double *abar = B.K.data(), *kb = abar + (size_t)s * nA, *lam1 = kb + nA, *hl = lam1 + nA, *fs = hl + nx;
  const double *lp[RK_RETRACE_MAXNX];
  for (int x = 0; x < nx; ++x) lp[x] = abar + (size_t)C.l[x] * nA;   // the later stages' abar rows, by column entry
  double *mu = z + nA;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double h = H.h[j], t0 = H.t0[j];
    const double *Y0 = &H.c[H.off[j]], *Ys = &H.ex[j * (size_t)H.xw];
    std::copy(z, z + nA, lam1);
    for (int x = 0; x < nx; ++x) hl[x] = h * C.a[x];
    for (int i = s - 1; i >= 0; --i) {
      const double hbi = h * T.b[i];
      const int x0 = C.off[i], nl = C.off[i + 1] - x0;
      const double *const *lq = lp + x0, *hx = hl + x0;
      for (int e = 0; e < nA; ++e) {
        double v = hbi * lam1[e];
        for (int x = 0; x < nl; ++x) v += hx[x] * lq[x][e];
        kb[e] = v;
      }
      const double *Yi = i == 0 ? Y0 : Ys + (size_t)(i - 1) * nb, ti = t0 + T.c[i] * h;
      const double *ab;
      if (lean) {
        B.vjp->eval(ti, Yi, kb, NULL, mu);   // J^T kbar stays in the companion's buffer
        ab = B.vjp->dbuf.data() + nA;
      } else {
        B.Yp = Yi; rkContRhsAt(B, ti, kb, fs); B.Yp = NULL;
        if (B.bad) return;
        for (int q = nA; q < nz; ++q) z[q] += fs[q];   // mu and the pair rows
        ab = fs;
      }
      if (C.cany[i]) std::copy(ab, ab + nA, abar + (size_t)i * nA);
      for (int e = 0; e < nA; ++e) z[e] += ab[e];
    }
  }
}

static const rkContPlug _rkRetracePlug = {"retrace", rkRetraceWidth, rkRetraceAvail, rkRetraceStep};
static const struct rkRetraceRegister { rkRetraceRegister() { rkContPlugAdd(&_rkRetracePlug); } } _rkRetraceReg;   // the registration point
