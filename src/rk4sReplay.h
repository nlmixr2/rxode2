// The one-step adjoints reverse the steps of the objective's own solve (dop853, ros4): its kept record (rxStepRec.h)
// is taken interval by interval instead of solving the subject again.  Included by rk4s.cpp.
//
// A plain solve tests its states only (est's inner solve: the plain states and their eta tangents), so a recorded step
// is a proposal: the sensitivity of rxAdjComp.h goes along, and the steps are taken as long as its error stays within
// what the reversal's own solve allows (rxAdjCompTol a step, over all steps) and the method is stable on them.  d has
// the plain states only: the tangents are sensitivities that the solve did test.  Where that ends, the
// reversal's own solve goes on from the start of that step; the record's later intervals then start from other states
// and are solved too.  The companion's values at the stages, which the reversal reads, go to the record on the way.
#ifndef RK4S_REPLAY_H
#define RK4S_REPLAY_H
struct rk4sReplay {
  rxStepReplay rp;
  rk4sSpPat P; rk4sRosTen H;
  int nH = 0; void *sp = NULL;
  rxAdjComp C;                                     // the sensitivity, of the P.n plain states
  double sum = 0.0;                                // the scaled errors of the steps taken
  bool off = false;                                // some step was not taken: the gradient made steps of its own
  std::vector<double> kd, z, dHi, dLo, M, L, ft, cp;
  std::vector<int> piv;
  std::vector<double> v, u, y, f0, f1; double pr = 0.0;   // the power iteration of the stability cap (rks_rho_est)

  // whether the record of this subject at this point can be taken (sp: the companion; key: rxAdjSolveKey)
  bool open(int sub, int method, const std::vector<double> &key, void *spH, int nBase, int np) {
    rp.R = rxStepKeepGet(sub, method, key.data(), key.size());
    if (rp.R == NULL) return false;
    rk4sBlkLay blk;   // (no blocks, or not the plain states first: all states are one)
    blk.n = nBase; blk.nb = 1;
    if (spH != NULL && rk4sCompN(spH, nBase, np) < nBase) blk = rk4sBlkLayOf(nBase, spH);
    bool ok = spH != NULL && rp.R->nq == nBase && rp.R->ny == nBase && rk4sSpBlkPattern(spH, blk, np, P);
    if (ok && method == RX_STEP_REC_ROS4) {
      rk4sSpTen T;
      rk4sSpTenGet(spH, T);
      ok = rk4sRosTenLay(P, T, nBase, H);
      nH = T.nH;
    }
    if (!ok) { rp.R = NULL; return false; }
    sp = spH;
    C.nJ = rk4sSpRows(sp, P.n, C.rs, C.col, C.slot);
    C.jac = [spH](double t, double *yy) { rk4sSpEval(spH, t, yy); return rxAdjDeriv{rk4sSpJv(spH), NULL, NULL}; };
    return true;
  }
  // d of the step (t, h) with the stage states a, its new value in dHi: the scaled error
  double tryExplicit(const rksTableau &T, const rx_solving_options_ind *ind, double t, double h, const double *a,
                     int nq) {
    const int n = P.n, s = T.s;
    rxMemResize(adjointSweep, kd, (size_t)s * n);
    for (int i = 0; i < s; ++i) {
      rksAddTerms(T.A + i * s, i, h, n, C.d.data(), kd.data(), z.data());
      C.rhs(rksStageT(T, ind, t, T.c[i], h), const_cast<double *>(a + (size_t)i * nq), z.data(), &kd[(size_t)i * n]);
      C.takeStage(i);
    }
    rksAddTerms(T.b, s, h, n, C.d.data(), kd.data(), dHi.data());
    rksAddTerms(T.bhat, s, h, n, C.d.data(), kd.data(), dLo.data());
    const rksStepSys sys = {NULL, NULL, 0, &C, ind};
    return sys.err(C.d.data(), dHi.data(), dLo.data(), C.atol, C.rtol, T, h, kd.data());
  }
  // whether an explicit step of size h from the stage state a stays inside the method's stability region (T.stabArg
  // holds 0.85 times its radius, the margin of a step that is still to be made).  The companion holds J at a.
  bool stable(const rksTableau &T, rx_solving_options_ind *ind, t_dydt dydt, int *neq, double t, double h,
              const double *a, int nq) {
    if (!(T.stabRe > 0.0)) return true;
    double norm = 0.0;
    for (int i = 0; i < P.n; ++i) {
      double r = 0.0;
      for (int e = C.rs[i]; e < C.rs[i + 1]; ++e) if (C.col[e] < P.n) r += std::fabs(C.jv[C.slot[e]]);
      norm = std::max(norm, r);
    }
    const double hm = 0.85 * std::fabs(h);
    if (hm * norm <= *std::min_element(T.stabArg, T.stabArg + 91)) return true;   // (|lambda| <= the norm)
    if (v.empty()) {
      rxMemResize(adjointSweep, v, nq); rxMemResize(adjointSweep, u, nq); rxMemResize(adjointSweep, y, nq);
      rxMemResize(adjointSweep, f0, nq); rxMemResize(adjointSweep, f1, nq);
      double vn = 0.0;
      for (int m = 0; m < nq; ++m) { v[m] = (m & 1 ? -1.0 : 1.0) * (1.0 + 0.37 * m); vn += v[m] * v[m]; }
      for (double &x : v) x /= std::sqrt(vn);
    }
    double ang = 90.0;
    const double t0 = rksStageT(T, ind, t, 0.0, h);
    dydt(neq, t0, const_cast<double *>(a), f0.data());
    pr = 0.0;   // (an event may have moved the state)
    const double rho = rks_rho_est(dydt, neq, nq, nq, t0, a, f0.data(), v.data(), u.data(), &pr, y.data(), f1.data(), 3,
                                   &ang);
    return hm * rho <= (ang <= 90.0 ? T.stabArg[(int)ang] : 0.85 * T.stabRe);
  }
  // ... of a Rosenbrock step with the stage vectors g: the method on (y, d), whose matrix has J(y) for d and L =
  // d(J (d + w y) + F_p c)/dy between them.  The companion's second derivatives at the start go to hv
  double tryRos(const rksTableau &T, const rx_solving_options_ind *ind, double t, double h, const double *a,
                const double *g, int nq, bool nonAuto, std::vector<double> &hv) {
    const int n = P.n, s = T.s;
    rxMemResize(adjointSweep, kd, (size_t)s * n);
    rxMemAssign(adjointSweep, L, (size_t)n * n, 0.0);
    rxMemAssign(adjointSweep, M, (size_t)n * n, 0.0);
    rxMemResize(adjointSweep, piv, n);
    rxMemAssign(adjointSweep, ft, n, 0.0);
    double *y0 = const_cast<double *>(a);
    if (nonAuto) {
      double t1, t2; rksFtTimes(t, &t1, &t2, true);
      C.rhs(t1, y0, C.d.data(), dLo.data());
      C.rhs(t2, y0, C.d.data(), ft.data());
      for (int i = 0; i < n; ++i) ft[i] = (ft[i] - dLo[i]) / (t2 - t1);
    }
    for (int i = 0; i < s; ++i) {
      double *ki = &kd[(size_t)i * n];
      rksAddTerms(T.A + i * s, i, 1.0, n, C.d.data(), kd.data(), z.data());
      C.rhs(rksStageT(T, ind, t, T.c[i], h), const_cast<double *>(a + (size_t)i * nq), z.data(), ki);
      C.takeStage(i);
      if (i == 0) {
        const double *Hv = rk4sSpHv(sp);
        hv.insert(hv.end(), Hv, Hv + nH);
        if (!start(Hv, a, 1.0 / (h * T.gamma))) return R_PosInf;
      }
      const double *gi = g + (size_t)i * nq;
      for (int r = 0; r < n; ++r) {
        double x = ki[r] + h * T.rd[i] * ft[r];
        for (int c = 0; c < n; ++c) x += L[(size_t)r * n + c] * gi[c];
        ki[r] = x;
      }
      ros_stage_sum(ki, T.gam + i * s, 1.0 / h, kd.data(), i, n);
      luSolve(M.data(), n, piv.data(), ki);
    }
    rksAddTerms(T.b, s, 1.0, n, C.d.data(), kd.data(), dHi.data());
    double e = 0.0;   // (the last stage vector is ros4's error estimate)
    for (int i = 0; i < n; ++i) {
      const double r = kd[(size_t)(s - 1) * n + i] /
        (C.atol + C.rtol * std::max(std::fabs(C.d[i]), std::fabs(dHi[i])));
      e += r * r;
    }
    return std::sqrt(e / n);
  }
  // M = I / (h gamma) - J, factored, and L at the start state y, from the companion's values there
  bool start(const double *Hv, const double *y0, double invhg) {
    const int n = P.n;
    const double *J = C.jv.data();
    for (int i = 0; i < n; ++i) {
      M[(size_t)i * n + i] += invhg;
      for (int e = C.rs[i]; e < C.rs[i + 1]; ++e) if (C.col[e] < n && (C.on == NULL || C.on[i])) {
        M[(size_t)i * n + C.col[e]] -= J[C.slot[e]];
        L[(size_t)i * n + C.col[e]] += J[C.slot[e]] * C.w[C.col[e]];
      }
    }
    for (const rk4sRosTen::E &e : H.own) L[(size_t)e.a * n + e.c] += Hv[e.k] * (C.d[e.b] + C.w[e.b] * y0[e.b]);
    if (cp.empty()) {   // (the parameters with equal entries count together)
      rxMemAssign(adjointSweep, cp, (size_t)P.np, 0.0);
      for (int p = 0; p < P.np; ++p) cp[H.same[p]] += C.c[p];
    }
    for (const rk4sRosTen::E &e : H.par[0]) if (e.b < n) L[(size_t)e.a * n + e.b] += Hv[e.k] * cp[e.c];
    return luFactor(M.data(), n, piv.data());
  }
  // whether the reversal takes recorded step k (its sensitivity in dHi)
  bool passes(const rksTableau &T, rx_solving_options_ind *ind, t_dydt dydt, int *neq, size_t k, bool nonAuto,
              rk4s_rec *rec) {
    const rxStepRec &R = *rp.R;
    const size_t at = k * (size_t)R.s * R.nq;
    const double t = R.t0[k], h = R.h[k], *a = &R.a[at];
    const double err = T.rosenbrock ? tryRos(T, ind, t, h, a, &R.k[at], R.nq, nonAuto, rec->hv)
                                    : tryExplicit(T, ind, t, h, a, R.nq);
    // (the sum over the record's steps is bounded, not each one: their size was chosen for the states.  A limit per
    // step next to it was measured: it does not bound the error against solving again, and it loses most records)
    if (!(sum + err <= rxAdjCompTol * (double)R.nStep())) return false;
    sum += err;
    return T.rosenbrock || stable(T, ind, dydt, neq, t, h, a, R.nq);
  }
  // the record's interval [xp, xout] from the state y; false: it has none, or one of another form
  bool find(const rksTableau &T, int nAll, double xp, double xout, const double *yp, size_t &j) const {
    const rxStepRec &R = *rp.R;
    if (nAll != R.nq || R.s != T.s || !R.rows(nAll)) return false;
    j = rp.findSeg(xp, xout, nAll, yp);
    return j < R.seg.size() && R.holds(R.seg[j]);
  }
  // the sensitivity at the start of an interval: afresh at the first one and where an event may have moved the state
  void begin(rx_solving_options_ind *ind, const rx_solving_options *op, const double *yp) {
    const int n = P.n;
    C.on = ind->on;
    if (C.n == 0 || rk4sKeep == NULL || rk4sKeep->mode == 0)
      C.restart(ind, n, op->adjNp, yp, ind->atol2[0], ind->rtol2[0]);
    rxMemResize(adjointSweep, z, n); rxMemResize(adjointSweep, dHi, n); rxMemResize(adjointSweep, dLo, n);
  }
  // The recorded steps of [*xp, xout] into rec, y and *xp moved on.  true: the interval is done
  bool take(const rksTableau &T, rx_solving_options_ind *ind, rx_solving_options *op, t_dydt dydt, int *neq, int nAll,
            double *yp, double *xp, double xout, rk4s_rec *rec) {
    if (rp.R == NULL || off) return false;
    const rxStepRec &R = *rp.R;
    const int nq = R.nq;
    size_t j = 0;
    if (!find(T, nAll, *xp, xout, yp, j)) { off = true; return false; }
    begin(ind, op, yp);
    const bool nonAuto = T.rosenbrock && implicit_nonautonomous(ind, op, *xp, xout);
    const size_t sq = (size_t)R.s * nq, nJ = (size_t)C.nJ;
    rxStepSeg g = R.seg[j];
    const size_t n1 = g.n1, jv0 = rec->jv.size(), hv0 = rec->hv.size();
    double hMax = 0.0;
    for (g.n1 = g.n0; g.n1 < n1; ++g.n1) {
      if (!passes(T, ind, dydt, neq, g.n1, nonAuto, rec)) break;
      std::swap(C.d, dHi);
      rec->jv.insert(rec->jv.end(), C.jv.begin(), C.jv.begin() + (size_t)T.s * nJ);
      hMax = std::max(hMax, std::fabs(R.h[g.n1]));
    }
    struct { std::vector<double> &t0, &h, &a, &J, &k; } dst = {rec->t0, rec->h, rec->a, rec->J, rec->k};
    rp.appendSeg(dst, g);
    if (T.rosenbrock) rxMemResize(adjointSweep, rec->ftOn, rec->nStep(), nonAuto ? 1 : 0);
    rp.seg = j + 1;
    if (hMax > 0.0 && rk4sKeep != NULL) rk4sKeep->solved(hMax);
    if (g.n1 == n1) {
      std::copy_n(R.yEnd.data() + j * (size_t)nAll, nAll, yp);
      *xp = xout; ++rp.taken;
      return true;
    }
    off = true;   // the reversal's own steps from here on
    std::copy_n(&R.a[g.n1 * sq], nq, yp);
    *xp = R.t0[g.n1];
    rxMemResize(adjointSweep, rec->jv, jv0 + (g.n1 - g.n0) * (size_t)T.s * nJ);
    rxMemResize(adjointSweep, rec->hv, hv0 + (g.n1 - g.n0) * (size_t)nH);
    return false;
  }
  bool complete() const { return !off && rp.taken > 0; }
};
static thread_local rk4sReplay *rk4sReplayCur = NULL;   // of this subject's reversal (NULL: it solves for itself)
// the interval [*xp, xout] of a recorded solve from the kept record (true), or its first steps
static inline bool rk4sReplayTake(const rksTableau &T, rx_solving_options_ind *ind, rx_solving_options *op, t_dydt dydt,
                                  int *neq, int nAll, double *yp, double *xp, double xout, rk4s_rec *rec) {
  return rk4sReplayCur != NULL && rec != NULL && xout != *xp &&
    rk4sReplayCur->take(T, ind, op, dydt, neq, nAll, yp, xp, xout, rec);
}
// one subject's reversal: its kept record is open in it and spent at its end (a record is replayed once)
struct rk4sReplayScope {
  int sub; const rk4sReplay &R;
  rk4sReplayScope(rk4sReplay &R_, rx_solve *rx, const rx_solving_options *op, const rx_solving_options_ind *ind,
                  int sub_, const rksTableau &T, void *spH, bool pairs) : sub(sub_), R(R_) {
    const int method = T.dopErr ? RX_STEP_REC_DOP853 : T.plain ? RX_STEP_REC_ROS4 : 0;
    if (op->adjoint == 0 || pairs || method == 0 || op->stiff2 > 0 || op->hasDelay || !rxStepKeepAsk(8, sub)) return;
    std::vector<double> key;
    rxAdjSolveKey(key, rx, op, ind);
    if (R_.open(sub, method, key, spH, op->adjNbase, op->adjNp)) rk4sReplayCur = &R_;
  }
  ~rk4sReplayScope() { rk4sReplayCur = NULL; if (sub >= 0) rxStepKeepSpend(sub, R.complete()); }
};
#endif
