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

struct rkRetraceCols {   // per tableau: for stage i, the later stages l (descending) with a_li != 0
  int s = 0, code = INT_MIN;
  std::vector<int> off, l;
  std::vector<double> a;
  std::vector<char> cany;   // stage i feeds an earlier stage (its abar is needed later)
};

static const rkRetraceCols &rkRetraceColsFor(int code) {
  static thread_local rkRetraceCols C;
  if (C.code == code) return C;
  const rksTableau &T = rksTableauCached(code);
  C.code = code; C.s = T.s; C.off.assign(T.s + 1, 0); C.l.clear(); C.a.clear(); C.cany.assign(T.s, 0);
  for (int i = 0; i < T.s; ++i) {
    C.off[i] = (int)C.l.size();
    for (int l = T.s - 1; l > i; --l) if (T.A[l * T.s + i] != 0.0) { C.l.push_back(l); C.a.push_back(T.A[l * T.s + i]); C.cany[l] = 1; }
  }
  C.off[T.s] = (int)C.l.size();
  return C;
}

// explicit Runge-Kutta forwards (not composites): the plain method code + 200 names the tableau.  rksGetTableau
// answers classical RK4 for a code without a tableau (bs, ab, ...): those forwards take the generic walk.
static int rkRetraceWidth(int kind, const rx_solving_options *op, int nb, bool, int *tab) {
  if (kind != 0 || nb <= 0 || op->stiff < 0 || op->stiff >= 130 || op->stiff2 > 0) return 0;
  const rksTableau &T = rksTableauCached(200 + op->stiff);
  if (T.s < 2 || T.rosenbrock || T.implicitRK) return 0;
  if (op->stiff != 6) {
    static const rksTableau rk4 = rksGetTableau(206);
    if (T.s == rk4.s && std::memcmp(T.A, rk4.A, sizeof(T.A)) == 0 && std::memcmp(T.b, rk4.b, sizeof(T.b)) == 0) return 0;
  }
  *tab = 200 + op->stiff;
  return (T.s - 1) * nb;
}

static bool rkRetraceAvail(const rkContBwd &B, double ta, double tb) {
  const rkContHist &H = *B.H;
  if (H.xw <= 0 || H.xtab < 0 || B.i1 <= B.i0 || H.ex.size() != H.nStep() * (size_t)H.xw) return false;
  if ((rksTableauCached(H.xtab).s - 1) * H.nb != H.xw) return false;
  // every step is one the plug-in can walk (a step the tableau does not reproduce has a NaN record)
  for (size_t j = B.i0; j < B.i1; ++j) if (H.nq[j] != -4 || !std::isfinite(H.ex[j * (size_t)H.xw])) return false;
  // the interval is exactly covered by the recorded steps
  const double e0 = 1e-9 * (1.0 + std::fabs(ta)), e1 = 1e-9 * (1.0 + std::fabs(tb));
  if (std::fabs(H.lo[B.i0] - ta) > e0 || std::fabs(H.hi[B.i1 - 1] - tb) > e1) return false;
  for (size_t j = B.i0; j + 1 < B.i1; ++j) if (std::fabs(H.hi[j] - H.lo[j + 1]) > e0) return false;
  return true;
}

static void rkRetraceStep(rkContBwd &B, double, double, double *z) {
  const rkContHist &H = *B.H;
  const rksTableau &T = rksTableauCached(H.xtab);
  const rkRetraceCols &C = rkRetraceColsFor(H.xtab);
  const int s = T.s, nB = B.nB, nb = H.nb, nx = C.off[s];
  // work: abar (one row per stage that feeds an earlier one), the stage costate kbar, the step's start costate, h a_li
  rxMemResize(adjointSweep, B.K, (size_t)(s + 2) * nB + (size_t)nx);
  double *abar = B.K.data(), *kb = abar + (size_t)s * nB, *lam1 = kb + nB, *hl = lam1 + nB;
  static thread_local std::vector<const double *> lpv;
  if ((int)lpv.size() < nx) lpv.resize(nx);
  const double **lp = lpv.data();
  for (int x = 0; x < nx; ++x) lp[x] = abar + (size_t)C.l[x] * nB;   // the later stages' abar rows, by column entry
  double *mu = z + nB;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double h = H.h[j], t0 = H.t0[j];
    const double *Y0 = &H.c[H.off[j]], *Ys = &H.ex[j * (size_t)H.xw];
    std::copy(z, z + nB, lam1);
    for (int x = 0; x < nx; ++x) hl[x] = h * C.a[x];
    for (int i = s - 1; i >= 0; --i) {
      const double hbi = h * T.b[i];
      const int x0 = C.off[i], nl = C.off[i + 1] - x0;
      const double *const *lq = lp + x0, *hx = hl + x0;
      for (int e = 0; e < nB; ++e) {
        double v = hbi * lam1[e];
        for (int x = 0; x < nl; ++x) v += hx[x] * lq[x][e];
        kb[e] = v;
      }
      B.vjp->eval(t0 + T.c[i] * h, i == 0 ? Y0 : Ys + (size_t)(i - 1) * nb, kb, NULL, mu);   // J^T kbar stays in the companion's buffer
      const double *ab = B.vjp->dbuf.data() + nB;
      if (C.cany[i]) std::copy(ab, ab + nB, abar + (size_t)i * nB);
      for (int e = 0; e < nB; ++e) z[e] += ab[e];
    }
  }
}

static const rkContPlug _rkRetracePlug = {"retrace", rkRetraceWidth, rkRetraceAvail, rkRetraceStep};
static const struct rkRetraceRegister { rkRetraceRegister() { rkContPlugAdd(&_rkRetracePlug); } } _rkRetraceReg;   // the registration point
