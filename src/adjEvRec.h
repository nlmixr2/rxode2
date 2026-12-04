// Event jump records of the seeded adjoint (included once, by src/rk4s.cpp before
// rk4sApplyEventJumps).  An engine that reverses a solve across dosing events needs, per event,
// what the forward pass saw and how the tangents of the base states jump; these are the
// layouts, the forward maps and the transposes of the tangent jumps; rk4sApplyEventJumps
// (rk4s.cpp) calls the transposes.
// One event recorded by the forward pass (S-jump layout): base states and the model f
// (with the infusion rates of that time) just before and after it.  kind 0: bolus;
// 1/2: infusion window start/stop with rate change dR, tau_j = d tau/dp_j, the S jump's
// p-derivative dSp (nA x np) and, for the pair terms, tau_a, tau_ab, dR_a.
struct rk4sEvRec {
  double t = 0.0, dR = 0.0;
  int kind = 0, cmt = -1;
  std::vector<double> zm, zp, fm, fp, tauP, dSp, tauA, tauAB, dRa;
  std::vector<double> ftd;   // bolus: f_t(z-) - f_t(z+), each in its own side's context (empty: 0)
};
// An infusion window into a state with f()/alag()/rate()/dur() (S-jump layout): rate R
// over steps [on, off); R1/R2 its first (nA dirs, then np) and second (a x (dirs, np))
// derivatives; R1[a] is the forcing of the S_{c,a} state (its infusion rate).
struct rk4sWin {
  size_t on = 0, off = (size_t)-1;
  int cmt = -1, whI = 0, key = -1;   // key: the infusion's start key (rk4sInfusionStartKey)
  double R = 0.0, t1 = 0.0;
  std::vector<double> R1, R2;
};

// Engine jump of base-state tangents (S-jump): with slice pair directions whose tangents
// are base states (S_a = dx/dh_a, the slice layout), a bolus into c with F(h) and
// lag(h) moves them by  S_a += amt F_a e_c + (f(x-) - f(x+)) L_a  (first order,
// E_x = I, E_t = 0, f_t = 0), F_a = dF_c/dh_a, L_a = dlag_c/dh_a.  The transpose
// adds  mu += amt lS_a[c] dF_a/dp + (lS_a'(f- - f+)) dL_a/dp + v'(f_p- - f_p+)
// - (v'J+)_c amt dF_c/dp  and  lambda_x += v'(J- - J+),  v = sum_a L_a lS_a (x rows);
// the lag transversality reads the jumped f- (rk4s lagDf, folded E_z f-).
// Infusion windows (win): a start at t1 = t + lag and a stop at t2 = t1 + D move S by
// -R L_a e_c and +R t2_a e_c, and S_{c,a} gets the forcing R_a inside (an infusion rate
// of that state); F scales the duration (data rate, rate()) or the rate (data duration,
// dur()).  The transpose: mu += lambda'(F_z- - F_z+) tau_p + lS_a[c] dS_a/dp at the
// switches, and the in-window quadrature of kbar[c] R_p + kbar_Sa[c] R_ap.
struct rk4sSJump {
  bool on = false, bad = false, win = false, dep = false;   // dep: a direction moves S
  bool rm = false;                       // the tangent layout is loaded: replace / multiply jump the S rows (jumpRM)
  int nb = 0, np = 0, nA = 0, nh = 0, S1 = 0, S3 = 0;
  std::vector<int> tan, xs, pa, dir;     // nA x nb base index of S_{k,a} (-1 none); x rows; hvp, pair dir of a
  std::vector<double> Fa, La, FaP, LaP;  // nA x nb; nA x nb x np
  std::vector<double> pv;                // event block (rk4sPairEv layout): F, F_m, F_mn, L_m, L_mn per state
  std::vector<int> wk;                   // per state: row in wb (window block), -1 none
  std::vector<char> wdep;                // per state: a window quantity reads a direction
  std::vector<double> wb, dlag;          // window block rows (S3 each); dlag/dp (nb x np)
  std::vector<rk4sEvRec> recs;           // forward event records
  std::vector<rk4sWin> wins;
  struct Ev { std::vector<double> Jm, Jp, Pm, Pp, df; };   // rows over xs (lagged doses)
  std::vector<int> evIdx;                // per recorded dose: index into ev, -1 none
  std::vector<Ev> ev;
  int T(int a, int k) const { return tan[(size_t)a * nb + k]; }
  bool lagAt(int c) const {
    if (!on || c < 0 || c >= nb) return false;
    for (int a = 0; a < nA; ++a) {
      if (La[(size_t)a * nb + c] != 0.0) return true;
      for (int j = 0; j < np; ++j) if (LaP[((size_t)a * nb + c) * np + j] != 0.0) return true;
    }
    return false;
  }
  bool at(int c) const {
    if (!on || c < 0 || c >= nb) return false;
    if (lagAt(c)) return true;
    for (int a = 0; a < nA; ++a) {
      if (Fa[(size_t)a * nb + c] != 0.0) return true;
      for (int j = 0; j < np; ++j) if (FaP[((size_t)a * nb + c) * np + j] != 0.0) return true;
    }
    return false;
  }
  // a dose time into c moves with a parameter
  bool moves(int c) const {
    if (lagAt(c)) return true;
    for (int j = 0; !dlag.empty() && j < np; ++j) if (dlag[(size_t)c * np + j] != 0.0) return true;
    return false;
  }
  bool winAt(int c) const { return on && win && c >= 0 && c < nb && wk[c] >= 0; }
  bool dirAt(int c) const { return at(c) || (winAt(c) && wdep[c]); }
  // window block accessors (state c with wk[c] >= 0)
  const double *W(int c) const { return &wb[(size_t)wk[c] * S3]; }
  int kindQ(int c) const { return (int)W(c)[0]; }
  // first (v < nA: direction, else parameter v - nA) and second (a, v) derivatives of
  // F, lag and Q (rate or dur) of state c
  void derivs(int c, std::vector<double> &F1, std::vector<double> &L1, std::vector<double> &Q1,
              std::vector<double> &F2, std::vector<double> &L2, std::vector<double> &Q2) const {
    const int nV = nA + np;
    const double *w = W(c);
    const double *Fp = w + 3, *Lp = Fp + np, *Qp = Lp + np, *Qm = Qp + np, *Qmn = Qm + nh, *Qmj = Qmn + nh * nh;
    const double *pc = &pv[(size_t)c * S1];
    rxMemAssign(adjointSweep, F1, nV, 0.0); L1 = F1; Q1 = F1;
    rxMemAssign(adjointSweep, F2, (size_t)nA * nV, 0.0); L2 = F2; Q2 = F2;
    for (int a = 0; a < nA; ++a) {
      const int m = pa[a];
      if (m < 0) continue;                               // a direction no hvp parameter carries: F, lag, Q do not read it
      F1[a] = pc[1 + m]; L1[a] = pc[1 + nh + nh * nh + m]; Q1[a] = Qm[m];
      for (int b = 0; b < nA; ++b) {
        const int n = pa[b];
        if (n < 0) continue;
        F2[(size_t)a * nV + b] = pc[1 + nh + m * nh + n];
        L2[(size_t)a * nV + b] = pc[1 + 2 * nh + nh * nh + m * nh + n];
        Q2[(size_t)a * nV + b] = Qmn[m * nh + n];
      }
      for (int j = 0; j < np; ++j) {
        F2[(size_t)a * nV + nA + j] = FaP[((size_t)a * nb + c) * np + j];
        L2[(size_t)a * nV + nA + j] = LaP[((size_t)a * nb + c) * np + j];
        Q2[(size_t)a * nV + nA + j] = Qmj[m * np + j];
      }
    }
    for (int j = 0; j < np; ++j) { F1[nA + j] = Fp[j]; L1[nA + j] = Lp[j]; Q1[nA + j] = Qp[j]; }
  }
  // G = k F (Q NULL) or G = k F / Q: first and second derivatives from F's and Q's
  void ratio(double k, double F, const double *Q, const std::vector<double> &F1, const std::vector<double> &F2,
             const std::vector<double> &Q1, const std::vector<double> &Q2, std::vector<double> &G1,
             std::vector<double> &G2) const {
    const int nV = nA + np;
    rxMemAssign(adjointSweep, G1, nV, 0.0); rxMemAssign(adjointSweep, G2, (size_t)nA * nV, 0.0);
    if (Q == NULL) {
      for (int v = 0; v < nV; ++v) G1[v] = k * F1[v];
      for (size_t i = 0; i < G2.size(); ++i) G2[i] = k * F2[i];
      return;
    }
    const double q = *Q, q2 = q * q, q3 = q2 * q;
    for (int v = 0; v < nV; ++v) G1[v] = k * (F1[v] / q - F * Q1[v] / q2);
    for (int a = 0; a < nA; ++a)
      for (int v = 0; v < nV; ++v) {
        const size_t i = (size_t)a * nV + v;
        G2[i] = k * (F2[i] / q - (F1[a] * Q1[v] + F1[v] * Q1[a]) / q2 - F * Q2[i] / q2 +
                     2.0 * F * Q1[a] * Q1[v] / q3);
      }
  }
  // forward: S rows of y after the bolus (x- = y with x_c - amtF), fm/fp = f(x-), f(x+)
  void jump(int c, double amt, const double *fm, const double *fp, double *y) const {
    for (int a = 0; a < nA; ++a) {
      double fa = Fa[(size_t)a * nb + c], la = La[(size_t)a * nb + c];
      for (int k : xs) {
        int t = T(a, k);
        if (t < 0) continue;
        double v = k == c ? amt * fa : 0.0;
        if (la != 0.0 && fm) v += (fm[k] - fp[k]) * la;
        y[t] += v;
      }
    }
  }
  // forward window start (dR > 0) or stop at time t into c: the window's R and its
  // derivatives (start), the S jumps and S forcing, and the event record's p terms;
  // false when it cannot be paired.  key: the record's infusion start key (-1 unknown);
  // a stop closes the open window with its key
  bool winEvent(int c, int whI, double dR, double t, size_t step, double *y, double *rate, rk4sEvRec &r,
                int key = -1) {
    winDerivs d;
    derivs(c, d.F1, d.L1, d.Q1, d.F2, d.L2, d.Q2);
    d.F = W(c)[1]; d.Qv = W(c)[2];
    r.kind = dR > 0.0 ? 1 : 2; r.cmt = c; r.t = t; r.dR = dR;
    rxMemAssign(adjointSweep, r.tauP, np, 0.0); rxMemAssign(adjointSweep, r.dSp, (size_t)nA * np, 0.0);
    rxMemAssign(adjointSweep, r.tauA, nA, 0.0); rxMemAssign(adjointSweep, r.tauAB, (size_t)nA * nA, 0.0); rxMemAssign(adjointSweep, r.dRa, nA, 0.0);
    if (dR > 0.0) return winStart(c, whI, dR, t, step, y, rate, r, key, d);
    return winStop(c, dR, t, step, y, rate, r, key, d);
  }
  // the c-row derivatives of F, lag and Q a window event pairs with
  struct winDerivs {
    std::vector<double> F1, L1, Q1, F2, L2, Q2;
    double F = 0.0, Qv = 0.0;
  };
  // the opening window's R derivatives by how it was dosed; false when it cannot be paired
  bool winStartR(int c, const winDerivs &d, double dR, rk4sWin &nw) const {
    const int nV = nA + np;
    if (nw.whI == EVIDF_INF_RATE) { rxMemAssign(adjointSweep, nw.R1, nV, 0.0); rxMemAssign(adjointSweep, nw.R2, (size_t)nA * nV, 0.0); }
    else if (nw.whI == EVIDF_INF_DUR) {                    // R = F R0
      if (d.F == 0.0) return false;
      ratio(dR / d.F, d.F, NULL, d.F1, d.F2, d.Q1, d.Q2, nw.R1, nw.R2);
    } else if (nw.whI == EVIDF_MODEL_RATE_ON) {
      if (kindQ(c) != 1) return false;                     // Q is dur(c), not rate(c)
      nw.R1 = d.Q1; nw.R2 = d.Q2;
    } else if (nw.whI == EVIDF_MODEL_DUR_ON) {             // R = F A / Q
      if (kindQ(c) != 2 || d.F == 0.0 || d.Qv == 0.0) return false;
      ratio(dR * d.Qv / d.F, d.F, &d.Qv, d.F1, d.F2, d.Q1, d.Q2, nw.R1, nw.R2);
    } else return false;
    return true;
  }
  // forward window start at time t into c
  bool winStart(int c, int whI, double dR, double t, size_t step, double *y, double *rate, rk4sEvRec &r,
                int key, const winDerivs &d) {
    const int nV = nA + np;
    rk4sWin nw; nw.on = step; nw.cmt = c; nw.whI = whI; nw.R = dR; nw.t1 = t; nw.key = key;
    if (!winStartR(c, d, dR, nw)) return false;
    wins.push_back(nw);
    const rk4sWin *w = &wins.back();
    for (int j = 0; j < np; ++j) r.tauP[j] = d.L1[nA + j];
    for (int a = 0; a < nA; ++a) {
      r.tauA[a] = d.L1[a]; r.dRa[a] = w->R1[a];
      for (int b = 0; b < nA; ++b) r.tauAB[(size_t)a * nA + b] = d.L2[(size_t)a * nV + b];
      for (int j = 0; j < np; ++j)
        r.dSp[(size_t)a * np + j] = -(w->R1[nA + j] * d.L1[a] + dR * d.L2[(size_t)a * nV + nA + j]);
      const int tc = T(a, c);
      if (tc >= 0) { y[tc] += -dR * d.L1[a]; rate[tc] += w->R1[a]; }
    }
    return true;
  }
  // the open window of rate R into c that a stop closes; NULL when unknown
  rk4sWin *winOpen(int c, double R, int key) {
    if (key >= 0)                                          // the window this stop's start opened
      for (rk4sWin &q : wins)
        if (q.cmt == c && q.off == (size_t)-1 && q.key == key) {
          if (fabs(q.R - R) > 1e-10 * fabs(R)) return NULL;
          return &q;
        }
    rk4sWin *w = NULL;
    for (rk4sWin &q : wins)                                // else the earliest open window of rate R
      if (q.cmt == c && q.off == (size_t)-1 && fabs(q.R - R) <= 1e-10 * fabs(R)) {
        if (w == NULL) { w = &q; continue; }
        // two open windows of rate R that differ: the stop's own start is unknown
        if (q.t1 != w->t1 || q.whI != w->whI) return NULL;
      }
    return w;
  }
  // the window duration D's derivatives by how it was dosed; false when it cannot be paired
  bool winStopD(const rk4sWin &w, const winDerivs &d, double D, std::vector<double> &D1,
                std::vector<double> &D2) const {
    if (w.whI == EVIDF_INF_RATE) {                         // D = F D0
      if (d.F == 0.0) return false;
      ratio(D / d.F, d.F, NULL, d.F1, d.F2, d.Q1, d.Q2, D1, D2);
    } else if (w.whI == EVIDF_MODEL_RATE_ON) {             // D = F A / Q, Q = R
      if (d.F == 0.0 || d.Qv == 0.0) return false;
      ratio(D * d.Qv / d.F, d.F, &d.Qv, d.F1, d.F2, d.Q1, d.Q2, D1, D2);
    } else if (w.whI == EVIDF_MODEL_DUR_ON) { D1 = d.Q1; D2 = d.Q2; }
    return true;
  }
  // forward window stop at time t of c (rate R = -dR)
  bool winStop(int c, double dR, double t, size_t step, double *y, double *rate, rk4sEvRec &r,
               int key, const winDerivs &d) {
    const int nV = nA + np;
    const double R = -dR;
    rk4sWin *w = winOpen(c, R, key);
    if (w == NULL) return false;
    w->off = step;
    std::vector<double> D1(nV, 0.0), D2((size_t)nA * nV, 0.0);
    if (!winStopD(*w, d, t - w->t1, D1, D2)) return false;   // D = t2 - t1
    for (int j = 0; j < np; ++j) r.tauP[j] = d.L1[nA + j] + D1[nA + j];
    for (int a = 0; a < nA; ++a) {
      const double ta = d.L1[a] + D1[a];
      r.tauA[a] = ta; r.dRa[a] = -w->R1[a];
      for (int b = 0; b < nA; ++b) r.tauAB[(size_t)a * nA + b] = d.L2[(size_t)a * nV + b] + D2[(size_t)a * nV + b];
      for (int j = 0; j < np; ++j)
        r.dSp[(size_t)a * np + j] = w->R1[nA + j] * ta + R * (d.L2[(size_t)a * nV + nA + j] + D2[(size_t)a * nV + nA + j]);
      const int tc = T(a, c);
      if (tc >= 0) { y[tc] += R * ta; rate[tc] -= w->R1[a]; }
    }
    return true;
  }
  // replace (type 5: x_c := F raw) / multiply (type 6: x_c *= amt = F raw, pre = x_c-): S_{c,a} := raw F_a /
  // S_{c,a} amt + xm raw F_a on y (the S rows still hold S-)
  void jumpRM(int type, int c, double raw, double amt, double xm, double *y) const {
    for (int a = 0; a < nA; ++a) {
      const int t = T(a, c);
      if (t < 0) continue;
      const double fa = on ? Fa[(size_t)a * nb + c] : 0.0;
      y[t] = type == 5 ? raw * fa : y[t] * amt + xm * raw * fa;
    }
  }
  // the transpose of jumpRM (record r = the event's z-; dFdp NULL: no mu terms): lambda_S rows zeroed / scaled,
  // multiply: lambda_c += lambda_S raw F_a, mu += lambda_S (S- raw dF/dp + xm raw F_ap); replace: mu += lambda_S raw F_ap
  void transposeRM(const rk4s_dose &d, std::vector<double> &lamR, std::vector<double> &muR, const double *dFdp) const {
    const int c = d.cmt;
    for (int a = 0; a < nA; ++a) {
      const int t = T(a, c);
      if (t < 0) continue;
      const double l = lamR[t];
      if (l == 0.0) continue;
      const double *fap = on ? &FaP[((size_t)a * nb + c) * np] : NULL;
      if (d.type == 5) {
        if (fap) for (int j = 0; j < np; ++j) muR[j] += l * d.raw * fap[j];
        lamR[t] = 0.0;
      } else {
        const double sm = (d.ev >= 0 && d.ev < (int)recs.size()) ? recs[d.ev].zm[t] : 0.0;
        for (int j = 0; j < np; ++j)
          muR[j] += l * ((dFdp ? sm * d.raw * dFdp[c * np + j] : 0.0) + (fap ? d.pre * d.raw * fap[j] : 0.0));
        if (on) lamR[c] += l * d.raw * Fa[(size_t)a * nb + c];
        lamR[t] = l * d.amt;
      }
    }
  }
  void transpose(size_t di, const rk4s_dose &d, std::vector<double> &lamR, std::vector<double> &muR,
                 const double *dFdp) const {
    const int c = d.cmt;
    if (!at(c)) return;
    for (int a = 0; a < nA; ++a) {
      int t = T(a, c);
      double lc = t >= 0 ? lamR[t] : 0.0;
      if (lc != 0.0) for (int j = 0; j < np; ++j) muR[j] += d.amt * FaP[((size_t)a * nb + c) * np + j] * lc;
    }
    if (di >= evIdx.size() || evIdx[di] < 0) return;
    transposeEv(ev[evIdx[di]], d, lamR, muR, dFdp);
  }
  // the event block E's part of transpose (a lagged bolus with an S-jump record)
  void transposeEv(const Ev &E, const rk4s_dose &d, std::vector<double> &lamR, std::vector<double> &muR,
                   const double *dFdp) const {
    const int c = d.cmt;
    const int nx = (int)xs.size();
    std::vector<double> v(nx, 0.0);
    for (int a = 0; a < nA; ++a) {
      double la = La[(size_t)a * nb + c], s = 0.0;
      for (int i = 0; i < nx; ++i) {
        int t = T(a, xs[i]);
        double l = t >= 0 ? lamR[t] : 0.0;
        v[i] += la * l;
        s += l * E.df[i];
      }
      if (s != 0.0) for (int j = 0; j < np; ++j) muR[j] += s * LaP[((size_t)a * nb + c) * np + j];
    }
    std::vector<double> g(nb, 0.0);
    double gpc = 0.0;
    for (int i = 0; i < nx; ++i) {
      if (v[i] == 0.0) continue;
      for (int m = 0; m < nb; ++m) g[m] += v[i] * (E.Jm[(size_t)i * nb + m] - E.Jp[(size_t)i * nb + m]);
      gpc += v[i] * E.Jp[(size_t)i * nb + c];
      for (int j = 0; j < np; ++j) muR[j] += v[i] * (E.Pm[(size_t)i * np + j] - E.Pp[(size_t)i * np + j]);
    }
    if (dFdp && gpc != 0.0) for (int j = 0; j < np; ++j) muR[j] -= gpc * d.amt * dFdp[c * np + j];
    for (int m = 0; m < nb; ++m) lamR[m] += g[m];
  }
  // window start/stop: mu += lambda'(F_z- - F_z+) tau_p + sum_a lambda[S_{c,a}] dS_a/dp
  void winTranspose(const rk4s_dose &d, const std::vector<double> &lamR, std::vector<double> &muR) const {
    if (d.ev < 0 || d.ev >= (int)recs.size()) return;
    const rk4sEvRec &r = recs[d.ev];
    double sc = 0.0;
    for (int k = 0; k < nb; ++k) sc += lamR[k] * (r.fm[k] - r.fp[k]);
    for (int j = 0; j < np; ++j) muR[j] += sc * r.tauP[j];
    for (int a = 0; a < nA; ++a) {
      const int t = T(a, d.cmt);
      const double l = t >= 0 ? lamR[t] : 0.0;
      if (l != 0.0) for (int j = 0; j < np; ++j) muR[j] += l * r.dSp[(size_t)a * np + j];
    }
  }
};

// Test hook: the forward tangent jump of a bolus into state c (rk4sSJump::jump).  tanS
// nA x nb integers (row a, column k: the index in y of S_{k,a}, -1 none), faS / laS nA x nb
// (dF_c/dh_a and dlag_c/dh_a at column c), xsS the base states the jump reads, amt the
// dose, fmS / fpS f(x-) and f(x+); returns y after the jump.
// true when every integer of v lies in [lo, hi)
static inline bool rxAdjSJumpIntsIn(SEXP v, int lo, R_xlen_t hi) {
  const int *p = INTEGER(v);
  for (R_xlen_t i = 0; i < Rf_xlength(v); ++i)
    if (p[i] < lo || p[i] >= hi) return false;
  return true;
}
// true when tan / xs are integer (tan a matrix) and the rest are double
static inline bool rxAdjSJumpTypesOk(SEXP tanS, SEXP faS, SEXP laS, SEXP xsS, SEXP fmS, SEXP fpS, SEXP yS) {
  if (!Rf_isInteger(tanS) || !Rf_isMatrix(tanS) || !Rf_isInteger(xsS)) return false;
  SEXP dbl[5] = {faS, laS, fmS, fpS, yS};
  for (int i = 0; i < 5; ++i)
    if (!Rf_isReal(dbl[i])) return false;
  return true;
}
// type and dimension checks of the S-jump probe's arguments
static inline void rxAdjSJumpProbeCheck(SEXP tanS, SEXP faS, SEXP laS, SEXP xsS, int c, SEXP fmS, SEXP fpS,
                                        SEXP yS) {
  if (!rxAdjSJumpTypesOk(tanS, faS, laS, xsS, fmS, fpS, yS)) (Rf_error)("bad S-jump types");
  const int nA = Rf_nrows(tanS), nb = Rf_ncols(tanS);
  if (Rf_length(faS) != nA * nb || Rf_length(laS) != nA * nb || Rf_length(fmS) != nb || Rf_length(fpS) != nb)
    (Rf_error)("bad S-jump dimensions");
  // the jump indexes Fa/La by c, f by xs and y by tan: all in range
  if (c < 0 || c >= nb || !rxAdjSJumpIntsIn(xsS, 0, nb) || !rxAdjSJumpIntsIn(tanS, -1, Rf_xlength(yS)))
    (Rf_error)("bad S-jump dimensions");
}
extern "C" SEXP _rxode2_rxAdjSJumpProbe(SEXP tanS, SEXP faS, SEXP laS, SEXP xsS, SEXP cS, SEXP amtS,
                                        SEXP fmS, SEXP fpS, SEXP yS) {
  const int c = Rf_asInteger(cS);
  rxAdjSJumpProbeCheck(tanS, faS, laS, xsS, c, fmS, fpS, yS);
  const int nA = Rf_nrows(tanS), nb = Rf_ncols(tanS);
  rk4sSJump sj;
  sj.on = true; sj.nb = nb; sj.nA = nA; sj.np = 0;
  rxMemAssign(adjointSweep, sj.tan, (size_t)nA * nb, -1);
  rxMemAssign(adjointSweep, sj.Fa, (size_t)nA * nb, 0.0);
  rxMemAssign(adjointSweep, sj.La, (size_t)nA * nb, 0.0);
  for (int a = 0; a < nA; ++a)
    for (int k = 0; k < nb; ++k) {
      sj.tan[(size_t)a * nb + k] = INTEGER(tanS)[a + (size_t)k * nA];
      sj.Fa[(size_t)a * nb + k] = REAL(faS)[a + (size_t)k * nA];
      sj.La[(size_t)a * nb + k] = REAL(laS)[a + (size_t)k * nA];
    }
  rxMemAssign(adjointSweep, sj.xs, INTEGER(xsS), INTEGER(xsS) + Rf_length(xsS));
  rxProtect pr;
  SEXP r = pr.protect(Rf_duplicate(yS));
  sj.jump(c, Rf_asReal(amtS), REAL(fmS), REAL(fpS), REAL(r));
  return r;
}
