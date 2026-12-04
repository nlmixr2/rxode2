#ifndef RXODE2_ADJRETRACESTIFF_H
#define RXODE2_ADJRETRACESTIFF_H
// adjRetraceStiff.h -- "retrace" backward-step plug-in of the continuous seeded adjoint for the STIFF families, walking the
// forward's own steps: implicit Runge-Kutta (sdirk43, radauiia5).  #included by contadj.h after adjRetraceRK.h; the single
// registration point is the last line (rkContPlugAdd).  As for the explicit plug-in, the core hands it one interval [ta, tb]
// (steps [B.i0, B.i1) of the history) and the packed costate z (lambda, mu, pair rows) and gets z at ta; the stage map
// (costate VJP, mu quadrature, pair rows, window forcing) is the core's rkContRhsAt at the recorded stage state, linear in the
// stage costate, so every mode and every number of costate sets work unchanged (all sets share the stage matrices).
//
// Forward record, per accepted step, written by the plain solver's own step routine (rkContStgU, ode_implicit_bridge.h): the
// converged stage states U_1..U_s (nb leading states each) and the step's end state (added by the core).  Nothing is recorded
// unless the sink is armed; there is no second forward.
//
// Backward step of one forward step (the transpose of  U_i = x0 + h sum_j A_ij f(U_j),  x1 = x0 + h sum_i b_i f(U_i);
// exact for the converged stages by the implicit-function theorem, whatever Newton iteration found them):
//   M^T z = h b (x) lambda1,  M_ij = delta_ij I - h A_ij J(U_i):   lambda0 = lambda1 + sum_i f_i,  f_i = J(U_i)^T z_i,  mu += F_p(U_i)^T z_i.
// J(U_i) (and F_p(U_i)) is read off the lean companion once per stage with the unit costates of the occupied rows (the cover's
// states; a closed block, the pair layout's tangent rows stay out) as columns, one wide call when the K-column kernel has room:
// the forward's own chord matrix is the Jacobian at the step start only, so it is not the transposed one.  A lower-triangular A
// (sdirk) solves the stages one by one, last first, with one small factorization each:
//   (I - h A_ii J_i)^T z_i = h b_i lambda1 + h sum_{j>i} A_ji f_j;
// a full A (radau) one coupled (s nb) system.  The factorizations are the small dense ones of rk4s.cpp (luFactor).

// the record: s stage states, then the end state
static int rkStiffWidth(int kind, const rx_solving_options *op, int nb, bool, int *tab, rkContTabCache &tc) {
  if (kind != 0 || nb <= 0 || op->stiff2 > 0 || op->hasDelay || op->numLin + op->numLinSens + op->numLinCarry > 0) return 0;
  if (op->stiff != 36 && op->stiff != 38) return 0;   // radauiia5, sdirk43
  *tab = 200 + op->stiff;
  return tc.get(*tab).s * nb;
}

static bool rkStiffAvail(const rkContBwd &B, double ta, double tb) {
  const rkContHist &H = *B.H;
  if (H.xw <= 0 || H.xtab < 0 || B.i1 <= B.i0 || H.ex.size() != H.nStep() * (size_t)H.xw) return false;
  if ((B.tc->get(H.xtab).s + 1) * H.nb != H.xw) return false;
  for (size_t j = B.i0; j < B.i1; ++j) if (H.nq[j] != -4 || !std::isfinite(H.ex[j * (size_t)H.xw])) return false;
  const double e0 = 1e-9 * (1.0 + std::fabs(ta)), e1 = 1e-9 * (1.0 + std::fabs(tb));
  if (std::fabs(H.lo[B.i0] - ta) > e0 || std::fabs(H.hi[B.i1 - 1] - tb) > e1) return false;
  for (size_t j = B.i0; j + 1 < B.i1; ++j) if (std::fabs(H.hi[j] - H.lo[j + 1]) > e0) return false;
  return true;
}

// The costate rows the stage matrices are read for: the rows idx[0..m) that carry a nonzero entry in some set (a gradient's
// cover rows are the states, the tangent rows of the pair layout stay zero), in[j] the mask over the nB states.  J(U) over these
// rows only is exact while no one of their rows of J has an entry outside them (closed block): rkStiffJac reports it, the step
// then takes every row.
static int rkStiffRows(const double *z, int nC, int nl, int nB, int *idx, int *in) {
  int m = 0;
  for (int j = 0; j < nB; ++j) in[j] = 0;
  for (int c = 0; c < nl; ++c) {
    bool nz = false;
    for (int k = 0; k < nC && !nz; ++k) nz = z[(size_t)k * nl + c] != 0.0;
    if (nz) { idx[m++] = c; in[c] = 1; }
  }
  return m;
}

// J(U)[idx, idx] and F_p(U)[idx, :] of the lean companion: column k of the wide call is (J^T e_idx[k], F_p^T e_idx[k]), i.e. row
// idx[k].  Returns 1 when such a row has an entry outside the rows, else 0.
static int rkStiffJac(rkContBwd &B, double t, const double *U, int m, const int *idx, const int *in, double *J, double *Fp) {
  const int nB = B.nB, np = B.vjp->np;
  rk4sVjp &v = *B.vjp;
  rxMemResize(adjointSweep, B.ros, (size_t)m * nB * 2 + (size_t)m * np);
  double *E = B.ros.data(), *oy = E + (size_t)m * nB, *op = oy + (size_t)m * nB;
  std::fill(E, E + (size_t)m * nB, 0.0);
  for (int k = 0; k < m; ++k) E[(size_t)k * nB + idx[k]] = 1.0;
  std::fill(op, op + (size_t)m * np, 0.0);
  v.evalCols(t, U, E, m, oy, op);
  for (int k = 0; k < m; ++k) {
    for (int j = 0; j < nB; ++j) if (!in[j] && oy[(size_t)k * nB + j] != 0.0) return 1;
    for (int k2 = 0; k2 < m; ++k2) J[(size_t)k * m + k2] = oy[(size_t)k * nB + idx[k2]];
  }
  if (Fp != NULL) std::copy(op, op + (size_t)m * np, Fp);
  return 0;
}

// The stage map of stage i for every set: f_i = J_i^T z_i over the m rows (fo, per set m entries) and, added to acc, mu and the
// pair rows.  Plain mode with no forcing: the matrices already read (J_i, F_p,i); else the core's right-hand side at the stage
// state, on the full-width costate.
static void rkStiffStageMap(rkContBwd &B, bool direct, double t, const double *Ui, const double *Ji, const double *Fpi, int m, const int *idx,
                            const double *zi, double *zs, double *fz, double *fo, double *acc) {
  const int nC = B.nC, nA = B.nA, np = B.np / nC, nz = B.nz, nl = nA / nC;
  if (direct) {
    for (int c = 0; c < nC; ++c) {
      const double *zc = zi + (size_t)c * m;
      double *fc = fo + (size_t)c * m, *mc = acc + nA + (size_t)c * np;
      for (int j = 0; j < m; ++j) fc[j] = 0.0;
      for (int a = 0; a < m; ++a) {
        const double za = zc[a];
        const double *Ja = Ji + (size_t)a * m, *Fa = Fpi + (size_t)a * np;
        for (int j = 0; j < m; ++j) fc[j] += Ja[j] * za;
        for (int p = 0; p < np; ++p) mc[p] += Fa[p] * za;
      }
    }
    return;
  }
  std::fill(zs, zs + nz, 0.0);
  for (int c = 0; c < nC; ++c) for (int k = 0; k < m; ++k) zs[(size_t)c * nl + idx[k]] = zi[(size_t)c * m + k];
  B.Yp = Ui;
  rkContRhsAt(B, t, zs, fz);   // fz[0:nA] = J^T z, then mu and the pair rows
  B.Yp = NULL;
  for (int c = 0; c < nC; ++c) for (int k = 0; k < m; ++k) fo[(size_t)c * m + k] = fz[(size_t)c * nl + idx[k]];
  for (int q = nA; q < nz; ++q) acc[q] += fz[q];
}

// one interval's walk: the sizes, the occupied rows (idx / in, m of them) and the work (see rkStiffSetup)
struct rkStiffW {
  const rksTableau *T = NULL;
  int s = 0, nC = 0, nA = 0, nz = 0, nB = 0, nl = 0, np = 0, m = 0;
  bool lowTri = true, direct = false;
  int *idx = NULL, *in = NULL;
  double *Jm = NULL, *Fm = NULL, *Nn = NULL, *zst = NULL, *fst = NULL, *accL = NULL, *acc = NULL, *zs = NULL, *fz = NULL, *rhs = NULL;
};
static bool rkStiffLowTri(const rksTableau &T) {
  for (int a = 0; a < T.s; ++a) for (int c = a + 1; c < T.s; ++c) if (T.A[a * T.s + c] != 0.0) return false;
  return true;
}
// work (sized for every row): stage Jacobians, F_p rows, the stage matrices (factored), the stage costates z_i and maps f_i of
// every set, the lambda accumulator, the full-width accumulator / stage map input and output; ints: pivots, rows, row mask.
// false: a zero costate (it stays zero)
static bool rkStiffSetup(rkContBwd &B, const double *z, rkStiffW &W) {
  const rksTableau &T = B.tc->get(B.H->xtab).T;
  W.T = &T; W.s = T.s; W.nC = B.nC; W.nA = B.nA; W.nz = B.nz; W.nB = B.nB; W.nl = B.nA / B.nC; W.np = B.np / B.nC;
  W.lowTri = rkStiffLowTri(T);
  const bool forced = B.infM != NULL && !B.infM->fAny.empty() && B.infM->fAny[B.kCur];
  W.direct = B.mode == 0 && !forced && (B.winCur == NULL || B.winCur->empty());
  const int s = W.s, nC = W.nC, nz = W.nz, nl = W.nl;
  const size_t nl2 = (size_t)nl * nl, sn = (size_t)s * nl, nF = (size_t)s * nl * W.np;
  rxMemResize(adjointSweep, B.W, (size_t)s * nl2 + nF + (W.lowTri ? (size_t)s * nl2 : sn * sn));
  rxMemResize(adjointSweep, B.Jc, 2 * (size_t)s * nC * nl + (size_t)nC * nl + 3 * (size_t)nz + sn);
  rxMemResize(adjointSweep, B.piv, (W.lowTri ? (size_t)s * nl : sn) + (size_t)nl + (size_t)W.nB);
  W.idx = B.piv.data() + (W.lowTri ? (size_t)s * nl : sn); W.in = W.idx + nl;
  W.m = rkStiffRows(z, nC, nl, W.nB, W.idx, W.in);
  if (W.m == 0) return false;
  W.Jm = B.W.data(); W.Fm = W.Jm + (size_t)s * nl2; W.Nn = W.Fm + nF;
  W.zst = B.Jc.data(); W.fst = W.zst + (size_t)s * nC * nl; W.accL = W.fst + (size_t)s * nC * nl; W.acc = W.accL + (size_t)nC * nl;
  W.zs = W.acc + nz; W.fz = W.zs + nz; W.rhs = W.fz + nz;
  return true;
}
// stage i's cached matrices (nc wide) into Jm / Fm over the nl leading rows; false when a leading row reaches past them
static bool rkStiffCacheStage(rkStiffW &W, const double *Ji, const double *Fi, int nc, int i) {
  const int nl = W.nl, np = W.np;
  for (int a = 0; a < nl; ++a) {
    for (int b = nl; b < nc; ++b) if (Ji[(size_t)a * nc + b] != 0.0) return false;
    std::copy(Ji + (size_t)a * nc, Ji + (size_t)a * nc + nl, W.Jm + ((size_t)i * nl + a) * nl);
    std::copy(Fi + (size_t)a * np, Fi + (size_t)a * np + np, W.Fm + ((size_t)i * nl + a) * np);
  }
  return true;
}
// the stage matrices of the leading nl rows are read once per step for every walk of the subject (the lean sets, the pair set:
// the pair walk's rows are a closed leading block of the lean walk's); true when step j's are in the cache
static bool rkStiffCacheGet(rkContBwd &B, rkStiffW &W, size_t j) {
  if (W.m != W.nl) return false;
  const int s = W.s, nl = W.nl, np = W.np;
  if (nl > B.sjn) {
    B.sjn = nl;
    rxMemAssign(adjointSweep, B.sjc, B.H->nStep() * (size_t)s * ((size_t)nl * nl + (size_t)nl * np), 0.0);
    rxMemAssign(adjointSweep, B.sjh, B.H->nStep(), 0);
  }
  if (!B.sjh[j]) return false;
  const int nc = B.sjn;
  const double *cj = &B.sjc[j * (size_t)s * ((size_t)nc * nc + (size_t)nc * np)];
  for (int i = 0; i < s; ++i)
    if (!rkStiffCacheStage(W, cj + (size_t)i * nc * nc, cj + (size_t)s * nc * nc + (size_t)i * nc * np, nc, i)) return false;
  return true;
}
// the rows become every leading row
static void rkStiffAllRows(rkStiffW &W) {
  W.m = W.nl;
  for (int k = 0; k < W.nB; ++k) W.in[k] = k < W.nl;
  for (int k = 0; k < W.nl; ++k) W.idx[k] = k;
}
// the stage matrices over the rows (a row that leaves them takes every row), kept for the next walk; false: B.bad
static bool rkStiffJacAll(rkContBwd &B, rkStiffW &W, size_t j, double h, double t0, const double *U) {
  const rkContHist &H = *B.H;
  for (bool again = true; again;) {
    again = false;
    for (int i = 0; i < W.s && !again; ++i) {
      const int m = W.m;
      if (rkStiffJac(B, t0 + W.T->c[i] * h, U + (size_t)i * H.nb, m, W.idx, W.in, W.Jm + (size_t)i * m * m, W.Fm + (size_t)i * m * W.np) == 0) continue;
      if (m == W.nl) { B.bad = true; return false; }   // not even the leading rows are closed: no costate this plug-in carries
      rkStiffAllRows(W);
      again = true;
    }
  }
  if (W.m == W.nl && B.sjn == W.nl) {   // keep them for the next walk (a cache of another width is left alone)
    const int s = W.s, nl = W.nl;
    double *cj = &B.sjc[j * (size_t)s * ((size_t)nl * nl + (size_t)nl * W.np)];
    std::copy(W.Jm, W.Jm + (size_t)s * nl * nl, cj);
    std::copy(W.Fm, W.Fm + (size_t)s * nl * W.np, cj + (size_t)s * nl * nl);
    B.sjh[j] = 1;
  }
  return true;
}
// stage i of a lower-triangular A: factor I - h A_ii J_i and solve its z_i for every set; false: singular (B.bad)
static bool rkStiffLowStage(rkContBwd &B, rkStiffW &W, const double *z, double h, int i) {
  const int m = W.m, s = W.s, nC = W.nC;
  const rksTableau &T = *W.T;
  const double *Ji = W.Jm + (size_t)i * m * m;
  double *Ni = W.Nn + (size_t)i * m * m;
  for (int a = 0; a < m; ++a) for (int b = 0; b < m; ++b) Ni[(size_t)a * m + b] = (a == b ? 1.0 : 0.0) - h * T.A[i * s + i] * Ji[(size_t)a * m + b];
  int *pv = B.piv.data() + (size_t)i * m;
  if (!luFactor(Ni, m, pv)) { B.bad = true; return false; }
  for (int c = 0; c < nC; ++c) {
    double *zi = W.zst + (size_t)i * nC * m + (size_t)c * m;
    for (int k = 0; k < m; ++k) zi[k] = h * T.b[i] * z[(size_t)c * W.nl + W.idx[k]];
    for (int l = i + 1; l < s; ++l) {
      const double ha = h * T.A[l * s + i];
      if (ha == 0.0) continue;
      const double *fl = W.fst + (size_t)l * nC * m + (size_t)c * m;
      for (int k = 0; k < m; ++k) zi[k] += ha * fl[k];
    }
    luSolveT(Ni, m, pv, zi);
  }
  return true;
}
// stage i's map (f_i, mu, pair rows); false: the right-hand side failed
static bool rkStiffMap(rkContBwd &B, rkStiffW &W, double h, double t0, const double *U, int i) {
  const int m = W.m;
  rkStiffStageMap(B, W.direct, t0 + W.T->c[i] * h, U + (size_t)i * B.H->nb, W.Jm + (size_t)i * m * m, W.Fm + (size_t)i * m * W.np, m,
                  W.idx, W.zst + (size_t)i * W.nC * m, W.zs, W.fz, W.fst + (size_t)i * W.nC * m, W.acc);
  return !B.bad;
}
// a lower-triangular A (sdirk): the stages one by one, last first
static bool rkStiffLowSolve(rkContBwd &B, rkStiffW &W, const double *z, double h, double t0, const double *U) {
  for (int i = W.s - 1; i >= 0; --i)
    if (!rkStiffLowStage(B, W, z, h, i) || !rkStiffMap(B, W, h, t0, U, i)) return false;
  return true;
}
// M = I - h A (x) J over the s m coupled rows
static void rkStiffFullMat(rkStiffW &W, double h) {
  const int s = W.s, m = W.m, sm = s * m;
  for (int i = 0; i < s; ++i)
    for (int a = 0; a < m; ++a)
      for (int jj = 0; jj < s; ++jj) {
        const double ha = h * W.T->A[i * s + jj], *Jr = W.Jm + ((size_t)i * m + a) * m;
        double *Mr = W.Nn + (size_t)(i * m + a) * sm + (size_t)jj * m;
        for (int b = 0; b < m; ++b) Mr[b] = (i == jj && a == b ? 1.0 : 0.0) - ha * Jr[b];
      }
}
// a full A (radau): one coupled system, M^T z_c = h b (x) lambda_c for every set
static bool rkStiffFullSolve(rkContBwd &B, rkStiffW &W, const double *z, double h, double t0, const double *U) {
  const int s = W.s, m = W.m, sm = s * m, nC = W.nC;
  rkStiffFullMat(W, h);
  if (!luFactor(W.Nn, sm, B.piv.data())) { B.bad = true; return false; }
  for (int c = 0; c < nC; ++c) {
    for (int i = 0; i < s; ++i) for (int k = 0; k < m; ++k) W.rhs[(size_t)i * m + k] = h * W.T->b[i] * z[(size_t)c * W.nl + W.idx[k]];
    luSolveT(W.Nn, sm, B.piv.data(), W.rhs);
    for (int i = 0; i < s; ++i) std::copy(W.rhs + (size_t)i * m, W.rhs + (size_t)(i + 1) * m, W.zst + (size_t)i * nC * m + (size_t)c * m);
  }
  for (int i = 0; i < s; ++i) if (!rkStiffMap(B, W, h, t0, U, i)) return false;
  return true;
}
// lambda0 = lambda1 + sum_i f_i; mu and the pair rows += their stage maps
static void rkStiffAccum(const rkStiffW &W, double *z) {
  const int m = W.m, nC = W.nC;
  for (int i = 0; i < W.s; ++i) for (int e = 0; e < nC * m; ++e) W.accL[e] += W.fst[(size_t)i * nC * m + e];
  for (int c = 0; c < nC; ++c) for (int k = 0; k < m; ++k) z[(size_t)c * W.nl + W.idx[k]] += W.accL[(size_t)c * m + k];
  for (int q = W.nA; q < W.nz; ++q) z[q] += W.acc[q];
}
// the backward step of every recorded step of the interval, last to first
static void rkStiffIrkStep(rkContBwd &B, double, double, double *z) {
  rkStiffW W;
  if (!rkStiffSetup(B, z, W)) return;   // a zero costate stays zero
  const rkContHist &H = *B.H;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double h = H.h[j], t0 = H.t0[j];
    const double *U = &H.ex[j * (size_t)H.xw];
    rxAdjCovStepScope covStep(t0, h);
    if (!rkStiffCacheGet(B, W, j) && !rkStiffJacAll(B, W, j, h, t0, U)) return;
    std::fill(W.acc, W.acc + W.nz, 0.0);
    std::fill(W.accL, W.accL + (size_t)W.nC * W.m, 0.0);
    if (!(W.lowTri ? rkStiffLowSolve(B, W, z, h, t0, U) : rkStiffFullSolve(B, W, z, h, t0, U))) return;
    rkStiffAccum(W, z);
  }
}

static const rkContPlug _rkStiffPlug = {"retrace-stiff", rkStiffWidth, rkStiffAvail, rkStiffIrkStep, true};
static const struct rkStiffRegister { rkStiffRegister() { rkContPlugAdd(&_rkStiffPlug); } } _rkStiffReg;   // the registration point
#endif  // RXODE2_ADJRETRACESTIFF_H
