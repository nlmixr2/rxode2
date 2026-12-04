// Event machinery of the seeded adjoint shared by the engines that reverse a solve across dosing events (the
// continuous core, contadj.h): the forward S-jump state of one event (rk4sSJEv), the lagged-bolus event blocks
// and rows, the infusion-window forcing and pair terms, the loader of the tangent layout and event blocks, and the
// second-order event terms of the pair set.  Included once, by src/rk4s.cpp after adjSeed.h; the layouts and the
// tangent maps are in adjEvRec.h, the transposes are called by rk4sApplyEventJumps.
// One event's S-jump state in the forward pass: pre (z-, f(z-), the infusion rate before it), dose (a bolus into a
// jump state is pending), jump (it is in the state: move S), win (a window switch with its rate change), fin (the
// record with z+, f(z+)).  k: 1 a bolus that moves or jumps S, 2 an infusion window switch.
struct rk4sSJEv {
  int k = 0, c = -1, whI = 0, bol = -1, key = -1;   // key: a window switch's infusion start key
  double ir = 0.0, amt = 0.0;
  std::vector<double> zm, fm, xm, f1, f2, ftm;       // ftm: f_t(z-) (bolus records)
  t_dydt fn = NULL;                                 // the model's dydt (f around the events)
  rxAdjVec y, dy;                                   // rk4sModelF scratch
  void modelF(rx_solving_options_ind *ind, int sub, int eff, int nb, double t, const double *z, double *out) {
    rk4sModelF(ind, sub, eff, nb, t, z, out, y, dy, fn);
  }
  static bool inf(int whI) {
    return whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR || whI == EVIDF_MODEL_RATE_ON ||
      whI == EVIDF_MODEL_DUR_ON || whI == EVIDF_MODEL_RATE_OFF || whI == EVIDF_MODEL_DUR_OFF;
  }
  static bool ssLike(int wh0) {
    return wh0 == EVID0_SS0 || wh0 == EVID0_SS || wh0 == EVID0_SS20 || wh0 == EVID0_SS2 ||
      wh0 == EVID0_SSINF || wh0 == EVID0_PHANTOM || wh0 == EVID0_OFF || wh0 == EVID0_RATEADJ;
  }
  // the record kind of an event into state c (an infusion no window block covers: S bad)
  void pre(rk4sSJump &sj, rx_solving_options_ind *ind, int sub, int eff, int nb, int nRec, double t, int c,
           int whI, bool dose, const double *yp, int idx) {
    const bool in = inf(whI);
    key = -1;
    if (whI == 0 && dose && (sj.at(c) || sj.moves(c))) k = 1;
    else if (in && sj.winAt(c)) k = 2;
    else if (in && sj.dirAt(c)) { sj.bad = true; return; }
    if (!k) return;
    if (k == 2) key = rk4sInfusionStartKey(ind, idx);   // (pairs the stop with its own start)
    this->c = c; this->whI = whI; ir = ind->InfusionRate[c];
    rxMemAssign(adjointSweep, zm, yp, yp + nRec); rxMemResize(adjointSweep, fm, nb);
    modelF(ind, sub, eff, nb, t, zm.data(), fm.data());
    if (k == 1) ft(ind, sub, eff, nb, t, zm.data(), fm.data(), ftm);   // before the event: its own context
    else ftm.clear();
  }
  // f_t(z) at t, one-sided second order from the right (fz = f(z) at t); exactly 0 when f does not read t
  void ft(rx_solving_options_ind *ind, int sub, int eff, int nb, double t, const double *z, const double *fz,
          std::vector<double> &out) {
    const double h = 6.0554544523933395e-06 * std::max(1.0, fabs(t));   // cbrt(DBL_EPSILON)
    rxMemResize(adjointSweep, out, nb); rxMemResize(adjointSweep, f1, nb); rxMemResize(adjointSweep, f2, nb);
    modelF(ind, sub, eff, nb, t + h, z, f1.data());
    modelF(ind, sub, eff, nb, t + 2.0 * h, z, f2.data());
    for (int i = 0; i < nb; ++i) out[i] = (4.0 * f1[i] - 3.0 * fz[i] - f2[i]) / (2.0 * h);
  }
  // a dose into state c the S-jump covers: false (S bad) for an ss-like or non-bolus dose a
  // direction reaches; a bolus into a jump state is pending (jump)
  bool dose(const rk4sSJump &sj, rx_solving_options_ind *ind, int i, int c, int whI, int wh0, int eff,
            const double *yp) {
    if ((ssLike(wh0) || (whI != 0 && !(inf(whI) && sj.winAt(c)))) && sj.dirAt(c)) return false;
    if (whI == 0 && sj.at(c)) { bol = c; amt = getDose(ind, ind->ix[i]); rxMemAssign(adjointSweep, xm, yp, yp + eff); }
    return true;
  }
  // the pending bolus is in yp: jump S
  void jump(rk4sSJump &sj, rx_solving_options_ind *ind, int sub, int eff, int nb, double t, double *yp) {
    if (bol < 0) return;
    const bool lg = sj.lagAt(bol);
    if (lg) {
      rxMemResize(adjointSweep, f1, nb); rxMemResize(adjointSweep, f2, nb);
      modelF(ind, sub, eff, nb, t, xm.data(), f1.data());
      modelF(ind, sub, eff, nb, t, yp, f2.data());
    }
    sj.jump(bol, amt, lg ? f1.data() : NULL, lg ? f2.data() : NULL, yp);
    bol = -1;
  }
  // a window switch (k 2) with rate change dR into r (false: unpaired)
  bool win(rk4sSJump &sj, double dR, double t, size_t step, double *yp, double *rate, rk4sEvRec &r) const {
    const int wI = whI == EVIDF_MODEL_RATE_OFF ? EVIDF_MODEL_RATE_ON : whI == EVIDF_MODEL_DUR_OFF ? EVIDF_MODEL_DUR_ON : whI;
    return sj.winEvent(c, wI, dR, t, step, yp, rate, r, key);
  }
  // the record r at t (z+ = yp, f(z+))
  void fin(rk4sEvRec &r, rx_solving_options_ind *ind, int sub, int eff, int nb, int nRec, double t, const double *yp) {
    r.t = t; r.cmt = c;
    r.zm.swap(zm); r.fm.swap(fm);
    rxMemAssign(adjointSweep, r.zp, yp, yp + nRec); rxMemResize(adjointSweep, r.fp, nb);
    modelF(ind, sub, eff, nb, t, r.zp.data(), r.fp.data());
    r.ftd.clear();
    if (k != 1 || ftm.size() != (size_t)nb) return;
    std::vector<double> ftp;
    ft(ind, sub, eff, nb, t, r.zp.data(), r.fp.data(), ftp);
    rxMemResize(adjointSweep, r.ftd, nb);
    for (int i = 0; i < nb; ++i) r.ftd[i] = ftm[i] - ftp[i];
  }
};
// a lagged bolus's event block (S-jump, record r into state c): the dense x rows of J and
// F_p at z-+ and f- - f+ on them; the folded E_z f- into its lag row (+= L_a ((J- - J+) f(x-) + f_t- - f_t+))
static void rk4sSJEvBuild(const rk4sSJump &sj, rk4sVjp &vjp, const rk4sEvRec &r, int c, int nBase, int np,
                          std::vector<double> &ek, double *row, rk4sSJump::Ev &E) {
  const int nx = (int)sj.xs.size();
  rxMemAssign(adjointSweep, E.Jm, (size_t)nx * nBase, 0.0); E.Jp = E.Jm;
  rxMemAssign(adjointSweep, E.Pm, (size_t)nx * np, 0.0); E.Pp = E.Pm; rxMemAssign(adjointSweep, E.df, nx, 0.0);
  for (int i = 0; i < nx; ++i) {
    const int k = sj.xs[i];
    ek[k] = 1.0;
    vjp.eval(r.t, r.zm.data(), ek.data(), &E.Jm[(size_t)i * nBase], &E.Pm[(size_t)i * np]);
    vjp.eval(r.t, r.zp.data(), ek.data(), &E.Jp[(size_t)i * nBase], &E.Pp[(size_t)i * np]);
    ek[k] = 0.0;
    E.df[i] = r.fm[k] - r.fp[k];
  }
  for (int a = 0; a < sj.nA; ++a) {
    const double la = sj.La[(size_t)a * nBase + c];
    if (la == 0.0) continue;
    for (int i = 0; i < nx; ++i) {
      const int tk = sj.T(a, sj.xs[i]);
      if (tk < 0) continue;
      double v = r.ftd.empty() ? 0.0 : r.ftd[sj.xs[i]];   // d/dtau (f- - f+) = (J- - J+) f- + f_t- - f_t+
      for (int m = 0; m < nBase; ++m) v += (E.Jm[(size_t)i * nBase + m] - E.Jp[(size_t)i * nBase + m]) * r.fm[m];
      row[tk] += la * v;
    }
  }
}
// f(x-) - f(x+) per lagged bolus (doses x nBase, NaN row when not available): with only
// boluses at its step, x+ = the step's stage-0 state less the later boluses (F amt each,
// recorded order), x- = x+ - F amt e_c
static bool rk4sLagUnres(const std::vector<rk4s_dose> &doses, const double *dlag,
                         const std::vector<double> &lagDf, size_t nStep, int nBase, int np) {
  if (dlag == NULL) return false;
  for (size_t di = 0; di < doses.size(); ++di) {
    const rk4s_dose &d = doses[di];
    if (d.type != 0 || d.step >= nStep) continue;
    bool mv = false;
    for (int p = 0; p < np; ++p) mv = mv || dlag[d.cmt * np + p] != 0.0;
    if (mv && (lagDf.empty() || ISNAN(lagDf[di * nBase]))) return true;
  }
  return false;
}
static const char *rk4sLagWhy = "a modeled lag dose shares its time with another event of a kind this fill cannot split";
// Second-order event data of the pair sweep: the rx__adjEv_ lhs block right after the
// last adjoint lhs block (marker -(1000 nBase + nh) - 0.5), per base state k: F, F_m,
// F_mn, lag_m, lag_mn, x0_m, x0_mn (m, n over hvp), then per hvp a rate()/dur() flag.
struct rk4sPairEv {
  bool on = false, lagDir = false;
  int nh = 0, nb = 0, S = 0, end = -1;   // end: lhs offset after the block
  std::vector<double> v;
  bool load(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, double t0, int eff,
            int nBase, int np, int nh_) {
    int e = -1;
    auto blk = [&](int off, int len) { if (off >= 0 && off + len > e) e = off + len; };
    const int ns = nBase;
    blk(op->adjFxOff, ns * ns); blk(op->adjFpOff, ns * np); blk(op->adjDfOff, ns * np);
    blk(op->adjJpOff, ns * ns * np); blk(op->adjJyOff, ns * ns * ns);
    blk(op->adjFxdOff, ns * ns); blk(op->adjTauOff, ns * ns); blk(op->adjDtauOff, ns * ns * np);
    blk(op->adjDlagOff, ns * np); blk(op->adjDrateOff, ns * np); blk(op->adjDx0Off, ns * np);
    nh = nh_; nb = nBase; S = 1 + 3 * (nh + nh * nh);
    const int len = 1 + nBase * S + nh;
    if (e < 0 || e + len > op->nlhs) return false;
    std::vector<double> a(eff, 0.0);
    calc_lhs(cSub, t0, a.data(), ind->lhs);
    if (ind->lhs[e] != -(1000.0 * nBase + nh) - 0.5) return false;
    rxMemAssign(adjointSweep, v, ind->lhs + e + 1, ind->lhs + e + len);
    end = e + len;
    return on = true;
  }
  double F(int c) const { return v[c * S]; }
  double Fd(int c, int m) const { return v[c * S + 1 + m]; }
  double Fdd(int c, int m, int n) const { return v[c * S + 1 + nh + m * nh + n]; }
  double Ld(int c, int m) const { return v[c * S + 1 + nh + nh * nh + m]; }
  double Ldd(int c, int m, int n) const { return v[c * S + 1 + 2 * nh + nh * nh + m * nh + n]; }
  double Xd(int c, int m) const { return v[c * S + 1 + 2 * (nh + nh * nh) + m]; }
  double Xdd(int c, int m, int n) const { return v[c * S + 1 + 3 * nh + 2 * nh * nh + m * nh + n]; }
  bool rd(int m) const { return v[nb * S + m] != 0.0; }
  int par(int d) const { int p = rk4sAdj().pairPar[d]; return (p >= 0 && p < nh) ? p : -1; }
  // does a direction move a dose time into cmt c?
  bool lagAny(int c, int nDir) const {
    if (!on || c < 0 || c >= nb) return false;
    for (int a = 0; a < nDir; ++a) {
      int pa = par(a);
      if (pa < 0) continue;
      if (Ld(c, pa) != 0.0) return true;
      for (int b = 0; b < nDir; ++b) if (par(b) >= 0 && Ldd(c, pa, par(b)) != 0.0) return true;
    }
    return false;
  }
  bool lagDep(const std::vector<rk4s_dose> &doses, int nDir) const {
    for (const rk4s_dose &d : doses) if (d.type == 0 && lagAny(d.cmt, nDir)) return true;
    return false;
  }
  // pair event terms (rk4sEvPairs), row += per pair (a, b):
  // bolus / replace amt F_ab nu_c; initial value nu' x0_ab; a moving bolus time into c
  // G_a tau_b + G_b tau_a + q tau_a tau_b + df tau_ab (G_a = nu'(Sd-_a - Sd+_a))
  void addF2(int c, double amt, double lc, int nDir, double *row) const {
    for (int b = 0; b < nDir; ++b) for (int a = 0; a <= b; ++a) {
      int pa = par(a), pb = par(b);
      if (pa >= 0 && pb >= 0) row[rk4sPairK(a, b, nDir)] += amt * Fdd(c, pa, pb) * lc;
    }
  }
  void addX2(const double *l, int nDir, double *row) const {
    for (int b = 0; b < nDir; ++b) for (int a = 0; a <= b; ++a) {
      int pa = par(a), pb = par(b);
      if (pa < 0 || pb < 0) continue;
      double v = 0.0;
      for (int c = 0; c < nb; ++c) v += l[c] * Xdd(c, pa, pb);
      row[rk4sPairK(a, b, nDir)] += v;
    }
  }
  void lagPair(int c0, int nDir, const double *G, double q, double df, double *row) const {
    for (int b = 0; b < nDir; ++b) for (int a = 0; a <= b; ++a) {
      int pa = par(a), pb = par(b);
      double ta = pa >= 0 ? Ld(c0, pa) : 0.0, tb = pb >= 0 ? Ld(c0, pb) : 0.0;
      double tab = (pa >= 0 && pb >= 0) ? Ldd(c0, pa, pb) : 0.0;
      row[rk4sPairK(a, b, nDir)] += G[a] * tb + G[b] * ta + q * ta * tb + df * tab;
    }
  }
};
// window forcing of one quadrature node (costate kb incl. its weight; rows < nRows):
// mu += kb[c] R_p + kb[S_{c,a}] R_ap; pair row pr (NULL: none) += kb[c] R_ab
static inline void rk4sWinForce(const rk4sSJump &sj, const rk4sWin &W, const double *kb, int nRows,
                                double *mu, double *pr, int nDir) {
  const int c = W.cmt, nV = sj.nA + sj.np, np = sj.np;
  for (int p = 0; p < np; ++p) mu[p] += kb[c] * W.R1[sj.nA + p];
  for (int a = 0; a < sj.nA; ++a) {
    const int t = sj.T(a, c);
    if (t >= 0 && t < nRows && kb[t] != 0.0)
      for (int p = 0; p < np; ++p) mu[p] += kb[t] * W.R2[(size_t)a * nV + sj.nA + p];
  }
  if (pr != NULL && kb[c] != 0.0)
    for (int a = 0; a < sj.nA; ++a) for (int b = a; b < sj.nA; ++b) {
      const int da = sj.dir[a], db = sj.dir[b];
      pr[rk4sPairK(std::min(da, db), std::max(da, db), nDir)] += kb[c] * W.R2[(size_t)a * nV + b];
    }
}
// window switch pair term (x continuous, rate change dR into c), jc = (J'nu)_c at z+,
// lc = nu_c: nu'R_ab = jc dR ta tb - lc (dR_a tb + dR_b ta + dR tab)
static inline void rk4sWinPair(const rk4sSJump &sj, const rk4sEvRec &r, double jc, double lc, int nDir,
                               double *row) {
  const int nA = sj.nA;
  for (int a = 0; a < nA; ++a) for (int b = a; b < nA; ++b) {
    const double ta = r.tauA[a], tb = r.tauA[b];
    const double v = jc * r.dR * ta * tb - lc * (r.dRa[a] * tb + r.dRa[b] * ta + r.dR * r.tauAB[(size_t)a * nA + b]);
    const int da = sj.dir[a], db = sj.dir[b];
    row[rk4sPairK(std::min(da, db), std::max(da, db), nDir)] += v;
  }
}
// Load the S-jump of a subject solve (rx__adjEv_ block with its cross-derivative part):
// slice pair directions whose tangents are base states; off when no F/lag reads them
// the pair directions whose tangents are base states (a direction with no hvp parameter still jumps on replace /
// multiply)
static void rk4sSJDirs(const rk4sAdjSt &A, int nBase, std::vector<int> &dirs) {
  for (int d = 0; d < A.pairNDir; ++d) {
    if (A.pairPar[d] >= A.pairNh) continue;
    for (int k = 0; k < nBase; ++k) {
      int t = A.pairTan[(size_t)d * nBase + k];
      if (t >= 0 && t < nBase) { dirs.push_back(d); break; }
    }
  }
}
// the tangent layout of dirs (also without the event blocks: replace / multiply of the continuous core jump the rows)
static void rk4sSJLayout(const rk4sAdjSt &A, const std::vector<int> &dirs, int nBase, int np, rk4sSJump &sj) {
  sj.nb = nBase; sj.np = np; sj.nA = (int)dirs.size();
  rxMemAssign(adjointSweep, sj.tan, (size_t)sj.nA * nBase, -1);
  std::vector<char> isX(nBase, 0);
  for (int a = 0; a < sj.nA; ++a) {
    const int d = dirs[a];
    for (int k = 0; k < nBase; ++k) {
      int t = A.pairTan[(size_t)d * nBase + k];
      if (t >= 0 && t < nBase) { sj.tan[(size_t)a * nBase + k] = t; isX[k] = 1; }
    }
    sj.dir.push_back(d); sj.pa.push_back(A.pairPar[d] < 0 ? -1 : A.pairPar[d]);
  }
  for (int k = 0; k < nBase; ++k) if (isX[k]) sj.xs.push_back(k);
  sj.rm = true;   // the tangent layout is loaded: replace / multiply jump the rows too
}
// F_a, L_a of direction a (hvp pa) and its rows of the cross-derivative block at b0 (K states, then per state
// nh x np (F) and nh x np (lag)); false: a state out of range
static bool rk4sSJCrossDir(const rk4sPairEv &pev, const double *b0, int K, int a, int pa, int nh, int nBase, int np,
                           rk4sSJump &sj) {
  for (int k = 0; k < nBase; ++k) {
    sj.Fa[(size_t)a * nBase + k] = pev.Fd(k, pa);
    sj.La[(size_t)a * nBase + k] = pev.Ld(k, pa);
  }
  for (int q = 0; q < K; ++q) {
    int k = (int)b0[q];
    if (k < 0 || k >= nBase) return false;
    const double *b = b0 + K + (size_t)q * 2 * nh * np;
    for (int j = 0; j < np; ++j) {
      sj.FaP[((size_t)a * nBase + k) * np + j] = b[pa * np + j];
      sj.LaP[((size_t)a * nBase + k) * np + j] = b[nh * np + pa * np + j];
    }
  }
  return true;
}
// the cross-derivative block after the event block (marker, K, ...): Fa, La, FaP, LaP; -1 when absent or bad,
// else the lhs offset after it
static int rk4sSJCross(rx_solving_options *op, rx_solving_options_ind *ind, const rk4sPairEv &pev,
                       const std::vector<int> &dirs, int nh, int nBase, int np, rk4sSJump &sj) {
  const int e = pev.end;
  if (e + 2 > op->nlhs || ind->lhs[e] != -(1000.0 * nBase + nh) - 0.25) return -1;
  const int K = (int)ind->lhs[e + 1];
  if (K < 0 || e + 2 + K + K * 2 * nh * np > op->nlhs) return -1;
  rxMemAssign(adjointSweep, sj.Fa, (size_t)sj.nA * nBase, 0.0); sj.La = sj.Fa;
  rxMemAssign(adjointSweep, sj.FaP, (size_t)sj.nA * nBase * np, 0.0); sj.LaP = sj.FaP;
  const rk4sAdjSt &A = rk4sAdj();
  for (int a = 0; a < sj.nA; ++a) {
    const int pa = A.pairPar[dirs[a]];
    if (pa < 0) continue;                                // F, lag do not read it: zero rows
    if (!rk4sSJCrossDir(pev, ind->lhs + e + 2, K, a, pa, nh, nBase, np, sj)) return -1;
  }
  return e + 2 + K + K * 2 * nh * np;
}
// window block at e3 (infusion windows of states with f/alag/rate/dur): marker, K2, states, rows
static void rk4sSJWinBlock(rx_solving_options *op, rx_solving_options_ind *ind, int e3, int nh, int nBase,
                           rk4sSJump &sj) {
  rxMemAssign(adjointSweep, sj.wk, nBase, -1);
  if (e3 + 2 > op->nlhs || ind->lhs[e3] != -(1000.0 * nBase + nh) - 0.125) return;
  const int K2 = (int)ind->lhs[e3 + 1];
  if (K2 < 0 || e3 + 2 + K2 + (size_t)K2 * sj.S3 > (size_t)op->nlhs) return;
  for (int q = 0; q < K2; ++q) {
    int k = (int)ind->lhs[e3 + 2 + q];
    if (k < 0 || k >= nBase) { rxMemAssign(adjointSweep, sj.wk, nBase, -1); return; }
    sj.wk[k] = q;
  }
  rxMemAssign(adjointSweep, sj.wb, ind->lhs + e3 + 2 + K2, ind->lhs + e3 + 2 + K2 + (size_t)K2 * sj.S3);
  sj.win = true;
}
// whether window state c's F, lag or rate/dur reads a direction (returned) or only other parameters (anyP |=)
static bool rk4sSJWinDep(const rk4sSJump &sj, int c, int np, bool &anyP) {
  std::vector<double> F1, L1, Q1, F2, L2, Q2;
  sj.derivs(c, F1, L1, Q1, F2, L2, Q2);
  bool dc = false;
  for (int v = 0; v < sj.nA + np; ++v) {
    const bool nz = F1[v] != 0.0 || L1[v] != 0.0 || Q1[v] != 0.0;
    if (v < sj.nA) dc = dc || nz; else anyP = anyP || nz;
  }
  for (size_t i = 0; i < F2.size(); ++i) dc = dc || F2[i] != 0.0 || L2[i] != 0.0 || Q2[i] != 0.0;
  return dc;
}
// sj.dep / sj.on: a window state's F, lag or rate/dur that reads a direction also needs the S terms (dep); one that
// reads only other parameters still takes the window and record path (exact moving infusion boundaries, several
// events per step)
static void rk4sSJDeps(int nBase, int np, rk4sSJump &sj) {
  sj.on = true;
  bool any = false, anyP = false;
  for (int c = 0; c < nBase; ++c) any = any || sj.at(c);
  rxMemAssign(adjointSweep, sj.wdep, nBase, 0);
  for (int c = 0; sj.win && c < nBase; ++c) {
    if (sj.wk[c] < 0) continue;
    const bool dc = rk4sSJWinDep(sj, c, np, anyP);
    sj.wdep[c] = dc;
    any = any || dc;
  }
  sj.dep = any;
  sj.on = any || anyP;
}
static void rk4sSJumpLoad(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, double t0,
                          int eff, int nBase, int np, rk4sSJump &sj) {
  sj = rk4sSJump();
  const rk4sAdjSt &A = rk4sAdj();
  if (A.pairNDir == 0 || A.pairNBase != nBase) return;
  std::vector<int> dirs;
  rk4sSJDirs(A, nBase, dirs);
  if (dirs.empty()) return;
  rk4sSJLayout(A, dirs, nBase, np, sj);
  if (op->adjDfOff < 0) return;
  rk4sPairEv pev;
  if (!pev.load(op, ind, cSub, t0, eff, nBase, np, A.pairNh)) return;
  const int nh = A.pairNh;
  const int e3 = rk4sSJCross(op, ind, pev, dirs, nh, nBase, np, sj);
  if (e3 < 0) return;
  sj.nh = nh; sj.S1 = pev.S; sj.pv = pev.v;
  if (op->adjDlagOff >= 0) rxMemAssign(adjointSweep, sj.dlag, ind->lhs + op->adjDlagOff, ind->lhs + op->adjDlagOff + (size_t)nBase * np);
  sj.S3 = 3 + 3 * np + nh + nh * nh + nh * np;
  rk4sSJWinBlock(op, ind, e3, nh, nBase, sj);
  rk4sSJDeps(nBase, np, sj);
}
// Dense F_X (row-major) and F_p from the companion: J^T e_k is row k of J.
// rows k < nR of F_X and F_p (fp +=) through the companion: J' e_k, F_p' e_k
// ---- S-jump and event-pair machinery shared by the discrete fills and the continuous core (contadj.h) ----
// The lagged boluses' S-jump event blocks (sj.evIdx / sj.ev: dense x rows of J and F_p at z-+) and lag rows
// f(z-) - f(z+) (lagDfV, doses x nBase, created NaN when empty) from the forward's event records (d.ev).
// false: a moving bolus without a record that a direction reaches, or no VJP companion (the subject is declined).
// whether a bolus into c moves: its lag reads a direction or a parameter
static inline bool rk4sSJLagMoves(const rk4sSJump &sj, const double *dlagP, int c, int np) {
  if (sj.lagAt(c)) return true;
  if (dlagP == NULL) return false;
  for (int p = 0; p < np; ++p) if (dlagP[c * np + p] != 0.0) return true;
  return false;
}
static bool rk4sSJBuildEv(rk4sSJump &sj, rk4sVjp &vjp, const std::vector<rk4s_dose> &doses, const double *dlagP,
                          std::vector<double> &lagDfV, int nBase, int np) {
  rxMemAssign(adjointSweep, sj.evIdx, doses.size(), -1); sj.ev.clear();
  std::vector<double> ek(nBase, 0.0);
  for (size_t di = 0; di < doses.size(); ++di) {
    const rk4s_dose &d = doses[di];
    const int c = d.cmt;
    if (d.type != 0 || !(sj.at(c) || sj.moves(c))) continue;
    if (!rk4sSJLagMoves(sj, dlagP, c, np)) continue;
    if (d.ev < 0 || d.ev >= (int)sj.recs.size()) {
      if (sj.dirAt(c)) return false;
      continue;                                          // rk4sLagDf's row
    }
    const rk4sEvRec &r = sj.recs[d.ev];
    if (lagDfV.empty()) rxMemAssign(adjointSweep, lagDfV, doses.size() * (size_t)nBase, R_NaN);
    double *row = &lagDfV[di * nBase];
    for (int k = 0; k < nBase; ++k) row[k] = r.fm[k] - r.fp[k];
    if (!sj.lagAt(c)) continue;
    if (!vjp.on) return false;
    rk4sSJump::Ev E;
    rk4sSJEvBuild(sj, vjp, r, c, nBase, np, ek, row, E);
    sj.evIdx[di] = (int)sj.ev.size();
    sj.ev.push_back(E);
  }
  return true;
}
// per step (or knot interval) the S-jump windows open over it
static void rk4sWinSteps(const rk4sSJump &sj, size_t nStep, std::vector<std::vector<int> > &winAt) {
  rxMemAssign(adjointSweep, winAt, nStep, std::vector<int>());
  for (size_t w = 0; w < sj.wins.size(); ++w) {
    const rk4sWin &W = sj.wins[w];
    const size_t off = W.off == (size_t)-1 ? nStep : std::min(W.off, nStep);
    for (size_t n = W.on; n < off; ++n) winAt[n].push_back((int)w);
  }
}
// Whether the pair set carries the second-order event terms of this subject (rk4sEvPairs): loads the event block
// (pev) and declines (false) a direction that a rate()/dur() reads other than through an S-jump window, and a
// moving bolus time or a multiply into a state whose F reads a direction, without an event record to read z-+ from.
// vjp: a companion with the HVP kernel, a0 its state at t0.
struct rk4sPairEvArgs {
  rx_solving_options *op = NULL; rx_solving_options_ind *ind = NULL;
  int cSub = 0, eff = 0, nBase = 0, np = 0, nDir = 0;
  double t0 = 0.0;
  const double *a0 = NULL;
  const rk4sSJump *sjB = NULL;
};
// the event parameters a direction reaches (dep); false when none does
static bool rk4sPairEvDep(const rk4sVjp &vjp, int nDir, std::vector<char> &dep) {
  rxMemAssign(adjointSweep, dep, vjp.nh, 0);
  bool any = false;
  for (int d = 0; d < nDir; ++d) {
    const int pd = rk4sAdj().pairPar[d];
    if (pd >= 0 && pd < vjp.nh && vjp.dbuf[vjp.dO + pd] != 0.0) dep[pd] = any = true;
  }
  return any;
}
// whether a dose without an event record needs one (a lagged bolus, or a multiply whose F reads a direction)
static bool rk4sPairEvNeedsRec(rk4sPairEv &pev, const rk4s_dose &d, int nBase, int nDir) {
  if (d.cmt < 0 || d.cmt >= nBase || d.ev >= 0) return false;
  if (d.type == 0) return pev.lagAny(d.cmt, nDir);
  if (d.type != 6) return false;
  for (int a = 0; a < nDir; ++a) if (pev.par(a) >= 0 && pev.Fd(d.cmt, pev.par(a)) != 0.0) return true;
  return false;
}
static bool rk4sPairEvSetup(rk4sPairEv &pev, rk4sVjp &vjp, const rk4sPairEvArgs &A, const std::vector<rk4s_dose> &doses) {
  const int nBase = A.nBase, nDir = A.nDir;
  vjp.evalW(A.t0, A.a0, NULL, NULL, -1);
  std::vector<char> dep;
  if (!rk4sPairEvDep(vjp, nDir, dep)) return true;       // no direction reaches an event
  if (!pev.load(A.op, A.ind, A.cSub, A.t0, A.eff, nBase, A.np, vjp.nh)) return false;
  // a rate()/dur() reading a direction: the S-jump windows carry its terms
  const bool winPair = A.sjB != NULL && A.sjB->win && A.sjB->dep;
  for (int m = 0; m < vjp.nh; ++m) if (dep[m] && pev.rd(m) && !winPair) return false;
  pev.lagDir = pev.lagDep(doses, nDir);
  // z-+ and the tangents before the event come from its record; event terms at an ss dose are not covered
  for (const rk4s_dose &d : doses) if (d.type == 8 || d.type == 10 || rk4sPairEvNeedsRec(pev, d, nBase, nDir)) return false;
  return true;
}
// Event terms of the pair set at step n: mu+' R_ab of each base event there (doses before maxIdx, latest first, on
// a copy of the post-event costate lamR; row: the pair row):
//   bolus: amt F_ab e_c + (Sd-_a - Sd+_a) tau_b + (a <-> b) + (xdd- - xdd+) tau_a tau_b
//          + (f- - f+) tau_ab, Sd = f_x W + f_pa, xdd = f_x f + f_t (f_t from the record), E_x = I;
//   replace: raw F_ab; multiply (x_c *= raw F): x_c- raw F_ab + S_{c,a}- raw F_b + S_{c,b}- raw F_a;
//   reset: x0_ab, then mu = 0; window start / stop: rk4sWinPair.
// z-+, f(z-+) and the tangents before an event are the S-jump record's (rk4sSJump::recs).
// the recorded pre-event tangent at index ti (0 without a record or out of range)
static inline double rk4sRecZm(const rk4sEvRec *r, int ti) {
  return (r != NULL && ti >= 0 && ti < (int)r->zm.size()) ? r->zm[ti] : 0.0;
}
struct rk4sEvPairS {
  rk4sPairEv *pev = NULL; rk4sVjp *vjp = NULL; const rk4sSJump *sj = NULL;
  int nDir = 0, nBase = 0;
  std::vector<double> L, W, G, Wm, Mu;
  void init(rk4sPairEv *p, rk4sVjp *v, const rk4sSJump *s, int nd, int nb) {
    pev = p; vjp = v; sj = s; nDir = nd; nBase = nb;
    rxMemAssign(adjointSweep, L, nb, 0.0); rxMemAssign(adjointSweep, W, (size_t)nd * nb, 0.0);
    rxMemAssign(adjointSweep, G, nd, 0.0); rxMemAssign(adjointSweep, Wm, nb, 0.0);
  }
  double jvpDot(double t, const double *z, const double *w, int pk) {
    vjp->evalW(t, z, NULL, w, pk);
    double v = 0.0;
    for (int c = 0; c < nBase; ++c) v += L[c] * vjp->dbuf[vjp->jO + c];
    return v;
  }
  // the transposed tangent jump of a replace / multiply (S rows), on the working costate
  void transposeRM(const rk4s_dose &d) {
    if (sj == NULL || !sj->rm) return;
    rxMemAssign(adjointSweep, Mu, sj->np, 0.0);
    sj->transposeRM(d, L, Mu, NULL);
  }
  // multiply (x_c *= raw F): x_c- raw F_ab + S_{c,a}- raw F_b + S_{c,b}- raw F_a
  void multiplyPair(const rk4sAdjSt &A, const rk4s_dose &d, double *row) {
    const int c0 = d.cmt;
    const rk4sEvRec *r = (sj != NULL && d.ev >= 0) ? &sj->recs[d.ev] : NULL;
    for (int b = 0; b < nDir; ++b) for (int a = 0; a <= b; ++a) {
      const int pa = pev->par(a), pb = pev->par(b);
      if (pa < 0 && pb < 0) continue;
      const int ta = A.pairTan[a * nBase + c0], tb = A.pairTan[b * nBase + c0];
      const double sa = rk4sRecZm(r, ta), sb = rk4sRecZm(r, tb);
      // a direction without an hvp parameter still moves x- through its tangent
      double v = 0.0;
      if (pa >= 0 && pb >= 0) v += d.pre * pev->Fdd(c0, pa, pb);
      if (pb >= 0) v += sa * pev->Fd(c0, pb);
      if (pa >= 0) v += sb * pev->Fd(c0, pa);
      row[rk4sPairK(a, b, nDir)] += L[c0] * d.raw * v;
    }
  }
  // lagged bolus: the moving-time terms from the event record's z-+ and f(z-+)
  void lagBolusPair(const rk4sAdjSt &A, const rk4s_dose &d, double *row) {
    const rk4sEvRec &r = sj->recs[d.ev];
    const double *zp = r.zp.data(), *zm = r.zm.data();
    double df = 0.0;
    for (int c = 0; c < nBase; ++c) df += L[c] * (r.fm[c] - r.fp[c]);
    double q = jvpDot(r.t, zm, r.fm.data(), -1) - jvpDot(r.t, zp, r.fp.data(), -1);
    for (int c = 0; c < nBase && c < (int)r.ftd.size(); ++c) q += L[c] * r.ftd[c];   // + nu'(f_t- - f_t+)
    rk4sFillW(W.data(), A, nBase, zp, (int)r.zp.size());
    for (int a = 0; a < nDir; ++a) {
      const int pa = pev->par(a);
      for (int c = 0; c < nBase; ++c) {                  // slice: W- from the recorded z-
        const int ti = A.pairTan[a * nBase + c];
        Wm[c] = (ti >= 0 && ti < (int)r.zm.size()) ? zm[ti] : 0.0;
      }
      G[a] = jvpDot(r.t, zm, Wm.data(), pa) - jvpDot(r.t, zp, &W[(size_t)a * nBase], pa);
    }
    pev->lagPair(d.cmt, nDir, G.data(), q, df, row);
  }
  void run(const std::vector<rk4s_dose> &doses, size_t n, const std::vector<double> &lamR, size_t maxIdx, double *row);
};
inline void rk4sEvPairS::run(const std::vector<rk4s_dose> &doses, size_t n, const std::vector<double> &lamR, size_t maxIdx,
                      double *row) {
  const rk4sAdjSt &A = rk4sAdj();
  for (int c = 0; c < nBase; ++c) L[c] = lamR[c];
  for (size_t di = std::min(doses.size(), maxIdx); di-- > 0;) {
    const rk4s_dose &d = doses[di];
    if (d.step != n) continue;
    const int c0 = d.cmt;
    if (d.type == 5) {                                   // x_c := F raw: raw F_ab nu_c
      pev->addF2(c0, d.raw, L[c0], nDir, row);
      L[c0] = 0.0;
      transposeRM(d);
      continue;
    }
    if (d.type == 6) {
      multiplyPair(A, d, row);
      L[c0] *= d.amt;
      transposeRM(d);
      continue;
    }
    if (d.type == 3) {
      pev->addX2(L.data(), nDir, row);
      std::fill(L.begin(), L.end(), 0.0);
      continue;
    }
    if (d.type == RK4S_DOSE_WIN_ON || d.type == RK4S_DOSE_WIN_OFF) {
      // window switch (x continuous, rate change dR into c): nu'R_ab = (J'nu)_c dR ta tb - nu_c (dR_a tb + dR_b ta + dR tab)
      if (sj == NULL || d.ev < 0) continue;
      const rk4sEvRec &r = sj->recs[d.ev];
      std::fill(Wm.begin(), Wm.end(), 0.0);
      Wm[c0] = 1.0;
      rk4sWinPair(*sj, r, jvpDot(r.t, r.zp.data(), Wm.data(), -1), L[c0], nDir, row);
      continue;
    }
    if (d.type != 0) continue;
    pev->addF2(c0, d.amt, L[c0], nDir, row);
    if (pev->lagAny(c0, nDir)) lagBolusPair(A, d, row);   // z-+ and f(z-+) from the event record
    // the S-jump's costate update (lambda_x += v'(J- - J+)) before the earlier events
    if (sj != NULL) { rxMemAssign(adjointSweep, Mu, sj->np, 0.0); sj->transpose(di, d, L, Mu, NULL); }
  }
}
