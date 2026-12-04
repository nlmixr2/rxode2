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

// the backward step of every recorded step of the interval, last to first
static void rkStiffIrkStep(rkContBwd &B, double, double, double *z) {
  const rkContHist &H = *B.H;
  const rksTableau &T = B.tc->get(H.xtab).T;
  const int s = T.s, nC = B.nC, nA = B.nA, nz = B.nz, nB = B.nB, nl = nA / nC, np = B.np / nC;
  bool lowTri = true;
  for (int a = 0; a < s && lowTri; ++a) for (int c = a + 1; c < s; ++c) if (T.A[a * s + c] != 0.0) { lowTri = false; break; }
  const bool forced = B.infM != NULL && !B.infM->fAny.empty() && B.infM->fAny[B.kCur];
  const bool direct = B.mode == 0 && !forced && (B.winCur == NULL || B.winCur->empty());
  // work (sized for every row): stage Jacobians, F_p rows, the stage matrices (factored), the stage costates z_i and maps f_i of
  // every set, the lambda accumulator, the full-width accumulator / stage map input and output; ints: pivots, rows, row mask
  const size_t nl2 = (size_t)nl * nl, sn = (size_t)s * nl, nF = (size_t)s * nl * np;
  rxMemResize(adjointSweep, B.W, (size_t)s * nl2 + nF + (lowTri ? (size_t)s * nl2 : sn * sn));
  rxMemResize(adjointSweep, B.Jc, 2 * (size_t)s * nC * nl + (size_t)nC * nl + 3 * (size_t)nz + sn);
  rxMemResize(adjointSweep, B.piv, (lowTri ? (size_t)s * nl : sn) + (size_t)nl + (size_t)nB);
  int *idx = B.piv.data() + (lowTri ? (size_t)s * nl : sn), *in = idx + nl;
  int m = rkStiffRows(z, nC, nl, nB, idx, in);
  if (m == 0) return;   // a zero costate stays zero
  double *Jm = B.W.data(), *Fm = Jm + (size_t)s * nl2, *Nn = Fm + nF;
  double *zst = B.Jc.data(), *fst = zst + (size_t)s * nC * nl, *accL = fst + (size_t)s * nC * nl, *acc = accL + (size_t)nC * nl, *zs = acc + nz,
         *fz = zs + nz, *rhs = fz + nz;
  for (size_t j = B.i1; j-- > B.i0;) {
    const double h = H.h[j], t0 = H.t0[j];
    const double *U = &H.ex[j * (size_t)H.xw];
    rxAdjCovStepScope covStep(t0, h);
    // the stage matrices of the leading nl rows are read once per step for every walk of the subject (the lean sets, the pair set:
    // the pair walk's rows are a closed leading block of the lean walk's)
    const size_t nSt = H.nStep();
    bool cached = false;
    if (m == nl) {
      if (nl > B.sjn) { B.sjn = nl; rxMemAssign(adjointSweep, B.sjc, nSt * (size_t)s * ((size_t)nl * nl + (size_t)nl * np), 0.0); rxMemAssign(adjointSweep, B.sjh, nSt, 0); }
      const int nc = B.sjn;
      const double *cj = &B.sjc[j * (size_t)s * ((size_t)nc * nc + (size_t)nc * np)];
      if (B.sjh[j]) {
        cached = true;
        for (int i = 0; i < s && cached; ++i) {
          const double *Ji = cj + (size_t)i * nc * nc, *Fi = cj + (size_t)s * nc * nc + (size_t)i * nc * np;
          for (int a = 0; a < nl && cached; ++a) {
            for (int b = nl; b < nc; ++b) if (Ji[(size_t)a * nc + b] != 0.0) { cached = false; break; }
            std::copy(Ji + (size_t)a * nc, Ji + (size_t)a * nc + nl, Jm + ((size_t)i * nl + a) * nl);
            std::copy(Fi + (size_t)a * np, Fi + (size_t)a * np + np, Fm + ((size_t)i * nl + a) * np);
          }
        }
      }
    }
    for (bool again = !cached; again;) {   // the stage matrices over the rows; a row that leaves them takes every row
      again = false;
      for (int i = 0; i < s && !again; ++i) {
        const int rc = rkStiffJac(B, t0 + T.c[i] * h, U + (size_t)i * H.nb, m, idx, in, Jm + (size_t)i * m * m, Fm + (size_t)i * m * np);
        if (rc == 0) continue;
        if (m == nl) { B.bad = true; return; }   // not even the leading rows are closed: no costate this plug-in carries
        m = nl;
        for (int k = 0; k < nB; ++k) in[k] = k < nl;
        for (int k = 0; k < nl; ++k) idx[k] = k;
        again = true;
      }
      if (!again && m == nl && B.sjn == nl) {   // keep them for the next walk (a cache of another width is left alone)
        double *cj = &B.sjc[j * (size_t)s * ((size_t)nl * nl + (size_t)nl * np)];
        std::copy(Jm, Jm + (size_t)s * nl * nl, cj);
        std::copy(Fm, Fm + (size_t)s * nl * np, cj + (size_t)s * nl * nl);
        B.sjh[j] = 1;
      }
    }
    std::fill(acc, acc + nz, 0.0);
    std::fill(accL, accL + (size_t)nC * m, 0.0);
    auto lam = [&](int c, int k) { return z[(size_t)c * nl + idx[k]]; };
    if (lowTri) {
      for (int i = s - 1; i >= 0; --i) {
        const double *Ji = Jm + (size_t)i * m * m;
        double *Ni = Nn + (size_t)i * m * m;   // I - h A_ii J_i
        for (int a = 0; a < m; ++a) for (int b = 0; b < m; ++b) Ni[(size_t)a * m + b] = (a == b ? 1.0 : 0.0) - h * T.A[i * s + i] * Ji[(size_t)a * m + b];
        int *pv = B.piv.data() + (size_t)i * m;
        if (!luFactor(Ni, m, pv)) { B.bad = true; return; }
        for (int c = 0; c < nC; ++c) {
          double *zi = zst + (size_t)i * nC * m + (size_t)c * m;
          for (int k = 0; k < m; ++k) zi[k] = h * T.b[i] * lam(c, k);
          for (int l = i + 1; l < s; ++l) {
            const double ha = h * T.A[l * s + i];
            if (ha != 0.0) { const double *fl = fst + (size_t)l * nC * m + (size_t)c * m; for (int k = 0; k < m; ++k) zi[k] += ha * fl[k]; }
          }
          luSolveT(Ni, m, pv, zi);
        }
        rkStiffStageMap(B, direct, t0 + T.c[i] * h, U + (size_t)i * H.nb, Ji, Fm + (size_t)i * m * np, m, idx,
                        zst + (size_t)i * nC * m, zs, fz, fst + (size_t)i * nC * m, acc);
        if (B.bad) return;
      }
    } else {
      const int sm = s * m;
      for (int i = 0; i < s; ++i)
        for (int a = 0; a < m; ++a)
          for (int jj = 0; jj < s; ++jj) {
            const double ha = h * T.A[i * s + jj], *Jr = Jm + ((size_t)i * m + a) * m;
            double *Mr = Nn + (size_t)(i * m + a) * sm + (size_t)jj * m;
            for (int b = 0; b < m; ++b) Mr[b] = (i == jj && a == b ? 1.0 : 0.0) - ha * Jr[b];
          }
      if (!luFactor(Nn, sm, B.piv.data())) { B.bad = true; return; }
      for (int c = 0; c < nC; ++c) {   // M^T z_c = h b (x) lambda_c
        for (int i = 0; i < s; ++i) for (int k = 0; k < m; ++k) rhs[(size_t)i * m + k] = h * T.b[i] * lam(c, k);
        luSolveT(Nn, sm, B.piv.data(), rhs);
        for (int i = 0; i < s; ++i) std::copy(rhs + (size_t)i * m, rhs + (size_t)(i + 1) * m, zst + (size_t)i * nC * m + (size_t)c * m);
      }
      for (int i = 0; i < s; ++i) {
        rkStiffStageMap(B, direct, t0 + T.c[i] * h, U + (size_t)i * H.nb, Jm + (size_t)i * m * m, Fm + (size_t)i * m * np, m, idx,
                        zst + (size_t)i * nC * m, zs, fz, fst + (size_t)i * nC * m, acc);
        if (B.bad) return;
      }
    }
    for (int i = 0; i < s; ++i) for (int e = 0; e < nC * m; ++e) accL[e] += fst[(size_t)i * nC * m + e];
    for (int c = 0; c < nC; ++c) for (int k = 0; k < m; ++k) z[(size_t)c * nl + idx[k]] += accL[(size_t)c * m + k];
    for (int q = nA; q < nz; ++q) z[q] += acc[q];
  }
}

static const rkContPlug _rkStiffPlug = {"retrace-stiff", rkStiffWidth, rkStiffAvail, rkStiffIrkStep, true};
static const struct rkStiffRegister { rkStiffRegister() { rkContPlugAdd(&_rkStiffPlug); } } _rkStiffReg;   // the registration point
#endif  // RXODE2_ADJRETRACESTIFF_H
