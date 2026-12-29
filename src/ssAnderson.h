// Anderson acceleration of the steady-state one-cycle map u -> P(u)
// (rxControl(ssMethod = "anderson"), nlmixr2/rxode2#1762).
//
// Anderson DG (1965). Iterative procedures for nonlinear integral equations.
// J ACM 12(4):547-560. doi:10.1145/321296.321305
// Walker HF, Ni P (2011). Anderson acceleration for fixed-point iterations.
// SIAM J Numer Anal 49(4):1715-1735. doi:10.1137/10078356X (the depth-m
// least-squares form solved by QR used here)
//
// The map acts on the whole state vector, forward-sensitivity states
// included, so the joint fixed point also gives the sensitivities of the
// steady state.  States whose ssAtol or ssRtol is not finite (tte()
// cumulative hazards, output sinks) take no part: they keep P(u).
#ifndef __RXODE2_SS_ANDERSON_H__
#define __RXODE2_SS_ANDERSON_H__

#include <vector>
#include <cmath>
#include <algorithm>

// history depth of the accelerator
#define RXSS_ANDERSON_DEPTH 5
// AA steps without cutting the smallest residual by RXSS_ANDERSON_PROGRESS
// before falling back to plain iteration (no periodic steady state, or one
// AA cannot reach)
#define RXSS_ANDERSON_STALL 20
#define RXSS_ANDERSON_PROGRESS 0.9
// a residual this many times the smallest one restarts the history
#define RXSS_ANDERSON_RESTART 10.0
// restarts before falling back to plain iteration
#define RXSS_ANDERSON_MAXRESTART 3
// divergence ceiling: an AA step longer than this many plain steps
// (a carryover ratio above 1 - 1/RXSS_ANDERSON_MAXRATIO, or none below 1 as
// with dosing above the elimination capacity) is rejected as a restart, and
// AA falls back once its iterate moves farther than this many first
// residuals.  It is lowered to 0.1/ssRtol: a state that only grows passes
// the relative test once it has moved 1/ssRtol of its (constant) residual.
// (Sensitivity states have higher ceilings and their own check, below.)
#define RXSS_ANDERSON_MAXRATIO 1e4
// A forward-sensitivity state of order d is a derivative of the order d-1
// steady state, so its distance to the fixed point can reach the order d+1
// power of a model state's (a double pole of the carryover for a first
// derivative: dose/(k^2 ii) against dose/(k ii)).  Its ceiling is
// RXSS_ANDERSON_MAXRATIO^(1 + d), d up to RXSS_ANDERSON_NCLASS - 1; the
// states of the model keep RXSS_ANDERSON_MAXRATIO.
#define RXSS_ANDERSON_NCLASS 4
// Those ceilings pass 0.1/ssRtol, so a sensitivity is also accepted only when
// its cycle residual, in units of the first accelerated cycle's tolerance, is
// at most one or has fallen to this share of the largest one seen: neither
// is relative to the value the accelerator moved the state to
#define RXSS_ANDERSON_SHRINK 0.01
// and, above RXSS_ANDERSON_FLOOR units, differs from the change of the cycle
// before by more than RXSS_ANDERSON_SAME of itself: a sensitivity that
// converges cuts or flips its change, one that grows repeats it.  Both hold
// for RXSS_ANDERSON_NSETTLED cycles in a row, as the last of a transient can
// hide the growth in one
#define RXSS_ANDERSON_SAME 0.9
#define RXSS_ANDERSON_FLOOR 0.1
#define RXSS_ANDERSON_NSETTLED 2
// A change below this share of the value is the round-off of a cycle: it can
// repeat exactly at the fixed point, and is not growth
#define RXSS_ANDERSON_ROUND 4e-15

class rxSsAnderson {
public:
  bool on = false;
  // the last cycle's input came from an AA step (not plain iteration)
  bool mixed = false;
  // AA gave up: the caller restarts plain iteration from start()
  bool fellBack = false;

  void init(int neq, const double *ssAtol, const double *ssRtol,
            const int *depth = NULL) {
    on = false;
    mixed = false;
    fellBack = false;
    hasSens = false;
    nStep = 0; settledAt = -2; nSettled = 0;
    idx.clear();
    cls.clear();
    for (int k = 0; k < neq; k++) {
      if (std::isfinite(ssAtol[k]) && std::isfinite(ssRtol[k])) {
        idx.push_back(k);
        int dk = depth == NULL || depth[k] < 0 ? 0 : depth[k];
        if (dk > 0) hasSens = true;
        cls.push_back(dk < RXSS_ANDERSON_NCLASS ? dk : RXSS_ANDERSON_NCLASS - 1);
      }
    }
    na = (int)idx.size();
    if (na == 0) return;
    rxMemAssign(fixed, fMax, na, 0.0);
    maxRatio = RXSS_ANDERSON_MAXRATIO;
    for (int j = 0; j < na; j++) {
      if (ssRtol[idx[j]] > 0.0 && 0.1/ssRtol[idx[j]] < maxRatio) {
        maxRatio = 0.1/ssRtol[idx[j]];
      }
    }
    ceilRatio[0] = maxRatio;
    for (int c = 1; c < RXSS_ANDERSON_NCLASS; c++) ceilRatio[c] = ceilRatio[c - 1]*maxRatio;
    m = RXSS_ANDERSON_DEPTH;
    dF.assign((size_t)m*na, 0.0);
    dG.assign((size_t)m*na, 0.0);
    fPrev.assign(na, 0.0);
    gPrev.assign(na, 0.0);
    gLast.assign(neq, 0.0);
    xPrev.assign(neq, 0.0);
    x0.assign(neq, 0.0);
    w.assign(na, 0.0);
    nHist = 0; head = 0; havePrev = false; haveX = false;
    std::fill(bestAt, bestAt + RXSS_ANDERSON_NCLASS, INFINITY);
    stall = 0; restarts = 0; top = 0; topMax = 0;
    nAll = neq;
    on = true;
  }

  // the input x of this cycle is settled: it moved by less than the
  // steady-state tolerance from the previous cycle's input.  Before the first
  // accelerated step the inputs are plain iterates, which the residual test
  // alone judges, as with ssMethod = "iterate"
  bool settled(const double *x, const double *yp,
               const double *ssAtol, const double *ssRtol) {
    if (!haveX) return true;
    if (!contracted(x, yp)) return false;
    for (int k = nAll; k--;) {
      if (ssRtol[k]*fabs(x[k]) + ssAtol[k] <= fabs(x[k] - xPrev[k])) return false;
    }
    if (!hasSens) return true;
    nSettled = settledAt == nStep - 1 ? nSettled + 1 : 1;
    settledAt = nStep;
    return nSettled >= RXSS_ANDERSON_NSETTLED;
  }

  // the last true cycle output P(x)
  const double *last() const { return gLast.data(); }

  // the input of the first accelerated cycle, where plain iteration
  // restarts after a fall back
  const double *start() const { return x0.data(); }

  // give up (eg. the dose budget is spent without converging); returns true
  // when AA was running, so the caller restarts plain iteration at start()
  bool giveUp() {
    if (!on || !haveX) return false;
    fallBack();
    return true;
  }

  // x is this cycle's input and g = P(x) its output (in yp); overwrite yp
  // with the next input.  Returns false once AA has fallen back to plain
  // iteration (fellBack; yp is then left as g).
  bool step(double *yp, const double *x,
            const double *ssAtol, const double *ssRtol) {
    if (!on) return false;
    nStep++;
    if (!haveX) std::copy(x, x + nAll, x0.begin());
    std::copy(x, x + nAll, xPrev.begin());
    haveX = true;
    std::copy(yp, yp + nAll, gLast.begin());
    mixed = false;
    std::vector<double> f(na), g(na);
    double r = 0.0;
    if (!residual(yp, x, ssAtol, ssRtol, f, g, r)) return fallBack();
    if (!havePrev) {
      for (int c = 0; c < RXSS_ANDERSON_NCLASS; c++) r0c[c] = rc[c];
    } else if (!travelOk(x)) {
      // total travel ceiling
      return fallBack();
    }
    pushHistory(f, g);
    int pr = progress(solveLevel());
    if (pr < 0) return fallBack();
    // diverging: drop the history and take a plain step
    if (pr > 0) return restart();
    if (nHist == 0) return true;
    std::vector<double> xn;
    if (!extrapolate(f, g, xn)) return true;
    // past the divergence ceiling: take the plain step instead
    if (!stepOk(xn, g)) return restart();
    applyStep(yp, g, xn);
    return true;
  }

private:
  // a sensitivity's one-cycle change |P(x) - x| has really shrunk: it is not
  // only small beside a value the accelerator extrapolated to
  // (RXSS_ANDERSON_SHRINK)
  bool contracted(const double *x, const double *yp) const {
    for (int j = 0; j < na; j++) {
      if (cls[j] == 0) continue;
      double f = yp[idx[j]] - x[idx[j]];
      double r = fabs(f)*w[j];
      if (r <= RXSS_ANDERSON_FLOOR || fabs(f) <= RXSS_ANDERSON_ROUND*fabs(yp[idx[j]])) continue;
      if (!(r <= 1.0 || r <= RXSS_ANDERSON_SHRINK*fMax[j])) return false;
      // (growth left over once a larger transient has died out)
      if (havePrev && fabs(f - fPrev[j]) <= RXSS_ANDERSON_SAME*fabs(f)) return false;
    }
    return true;
  }

  bool fallBack() {
    on = false;
    mixed = false;
    fellBack = true;
    return false;
  }

  // drop the history and take a plain step; too many restarts fall back
  bool restart() {
    if (++restarts > RXSS_ANDERSON_MAXRESTART) return fallBack();
    nHist = 0; head = 0;
    return true;
  }

  // the residual f = g - x of the accelerated states and its weighted norm
  // r; false when it is not finite
  bool residual(const double *yp, const double *x,
                const double *ssAtol, const double *ssRtol,
                std::vector<double> &f, std::vector<double> &g, double &r) {
    r = 0.0;
    for (int c = 0; c < RXSS_ANDERSON_NCLASS; c++) rc[c] = now[c] = 0.0;
    for (int j = 0; j < na; j++) {
      int k = idx[j];
      g[j] = yp[k];
      f[j] = yp[k] - x[k];
      if (!std::isfinite(g[j]) || !std::isfinite(f[j])) return false;
      // weights are fixed at the first step, so a state that only grows
      // (no steady state) cannot shrink its own residual
      if (!havePrev) w[j] = 1.0/(ssRtol[k]*fabs(g[j]) + ssAtol[k]);
      double d = f[j]*w[j];
      if (fabs(d) > fMax[j]) fMax[j] = fabs(d);
      r += d*d;
      rc[cls[j]] += d*d;
      double dn = f[j]/(ssRtol[k]*fabs(g[j]) + ssAtol[k]);
      now[cls[j]] += dn*dn;
    }
    r = sqrt(r);
    for (int c = 0; c < RXSS_ANDERSON_NCLASS; c++) rc[c] = sqrt(rc[c]);
    return true;
  }

  // the weighted distance of x from the first accelerated input is within
  // the ceiling of each class of states
  bool travelOk(const double *x) const {
    double t[RXSS_ANDERSON_NCLASS] = {0.0};
    for (int j = 0; j < na; j++) {
      double d = (x[idx[j]] - x0[idx[j]])*w[j];
      t[cls[j]] += d*d;
    }
    return withinCeilings(t, r0c);
  }

  // the accelerated step xn - g is within the ceiling of each class of
  // states, in units of the class's residual
  bool stepOk(const std::vector<double> &a, const std::vector<double> &b) const {
    double t[RXSS_ANDERSON_NCLASS] = {0.0};
    for (int j = 0; j < na; j++) {
      double d = (a[j] - b[j])*w[j];
      t[cls[j]] += d*d;
    }
    return withinCeilings(t, rc);
  }

  // class c is bounded by the residual of the classes up to c (a derivative
  // is driven by the lower orders, so its own residual may cross zero while
  // the model states are still far from the fixed point), and by at least
  // one tolerance unit (orders above 0 only)
  bool withinCeilings(const double *t, const double *res) const {
    double s = 0.0;
    for (int c = 0; c < RXSS_ANDERSON_NCLASS; c++) {
      s += res[c]*res[c];
      double lim = ceilRatio[c]*sqrt(s);
      if (c > 0 && lim < 1.0) lim = 1.0;
      if (!(sqrt(t[c]) <= lim)) return false;
    }
    return true;
  }

  void pushHistory(const std::vector<double> &f, const std::vector<double> &g) {
    if (havePrev) {
      double *df = &dF[(size_t)head*na];
      double *dg = &dG[(size_t)head*na];
      for (int j = 0; j < na; j++) {
        df[j] = f[j] - fPrev[j];
        dg[j] = g[j] - gPrev[j];
      }
      head = (head + 1) % m;
      if (nHist < m) nHist++;
    }
    std::copy(f.begin(), f.end(), fPrev.begin());
    std::copy(g.begin(), g.end(), gPrev.begin());
    havePrev = true;
  }

  // A derivative of order d depends on the orders below it only and shares
  // their carryover, so fitted all together the accelerator has a repeated
  // eigenvalue to resolve, which round-off does not allow for a slow
  // elimination.  The orders are therefore solved in turn: top is the lowest
  // order that is not within the tolerance, a step is fitted to the states up
  // to it (the higher ones follow with the same combination), and the returned
  // residual is theirs
  double solveLevel() {
    top = 0;
    if (!hasSens) return rc[0];
    double s = 0.0;
    for (int c = 0; c < RXSS_ANDERSON_NCLASS; c++) {
      s += rc[c]*rc[c];
      top = c;
      if (now[c] > 1.0) break;
    }
    // each order has its own restarts: the first steps of one can need some, as
    // its history was made while the orders below moved
    if (top > topMax) {
      topMax = top;
      restarts = 0;
      stall = 0;
    }
    return sqrt(s);
  }

  // weight of state j in the fit of a step
  double fitWeight(int j) const {
    return cls[j] > top ? 0.0 : w[j];
  }

  // -1 to fall back (stalled), 1 to restart (diverging), 0 to accelerate;
  // r is compared with the smallest one of the same top order.  With every
  // order within the tolerance, r is round-off and tells nothing
  int progress(double r) {
    double &best = bestAt[top];
    if (hasSens && now[top] <= 1.0) return 0;
    if (r < RXSS_ANDERSON_PROGRESS*best) {
      best = r;
      stall = 0;
    } else if (++stall > RXSS_ANDERSON_STALL) {
      return -1;
    }
    return (r > RXSS_ANDERSON_RESTART*best) ? 1 : 0;
  }

  // modified Gram-Schmidt of the weighted residual differences, newest
  // column first so a (nearly) dependent column dropped is an older one;
  // col lists the storage index of each kept column
  void orthogonalize(std::vector<double> &Q, std::vector<double> &R,
                     std::vector<int> &col) const {
    for (int t = 0; t < nHist; t++) {
      int c = (head - 1 - t + 2*m) % m;
      const double *df = &dF[(size_t)c*na];
      double *q = &Q[(size_t)col.size()*na];
      double n0 = 0.0;
      for (int j = 0; j < na; j++) {
        q[j] = df[j]*fitWeight(j);
        n0 += q[j]*q[j];
      }
      n0 = sqrt(n0);
      int nc = (int)col.size();
      for (int p = 0; p < nc; p++) {
        const double *qp = &Q[(size_t)p*na];
        double d = 0.0;
        for (int j = 0; j < na; j++) d += qp[j]*q[j];
        R[(size_t)p*nHist + nc] = d;
        for (int j = 0; j < na; j++) q[j] -= d*qp[j];
      }
      double nn = 0.0;
      for (int j = 0; j < na; j++) nn += q[j]*q[j];
      nn = sqrt(nn);
      if (!(nn > 1e-10*n0) || !(n0 > 0.0)) continue;
      for (int j = 0; j < na; j++) q[j] /= nn;
      R[(size_t)nc*nHist + nc] = nn;
      col.push_back(c);
    }
  }

  // weighted least squares min ||W(f - dF gamma)||, then xn = g - dG gamma for
  // every state, also for the orders that are not in the fit: a sum that a cycle
  // keeps, or a state that only collects what another one gives off, stays right
  // only when all states take the same combination of the earlier cycles;
  // false when no column is left (take the plain step)
  bool extrapolate(const std::vector<double> &f, const std::vector<double> &g,
                   std::vector<double> &xn) const {
    std::vector<double> Q((size_t)nHist*na), R((size_t)nHist*nHist, 0.0);
    std::vector<int> col;
    orthogonalize(Q, R, col);
    int nc = (int)col.size();
    if (nc == 0) return false;
    std::vector<double> gam(nc, 0.0);
    for (int p = 0; p < nc; p++) {
      const double *qp = &Q[(size_t)p*na];
      double d = 0.0;
      for (int j = 0; j < na; j++) d += qp[j]*f[j]*fitWeight(j);
      gam[p] = d;
    }
    for (int p = nc; p--;) {
      for (int s = p + 1; s < nc; s++) gam[p] -= R[(size_t)p*nHist + s]*gam[s];
      gam[p] /= R[(size_t)p*nHist + p];
    }
    xn = g;
    for (int p = 0; p < nc; p++) {
      const double *dg = &dG[(size_t)col[p]*na];
      for (int j = 0; j < na; j++) xn[j] -= gam[p]*dg[j];
    }
    return true;
  }

  // write the accelerated input, shortening the step so a non-negative
  // state stays non-negative
  void applyStep(double *yp, const std::vector<double> &g,
                 const std::vector<double> &xn) {
    double theta = 1.0;
    for (int j = 0; j < na; j++) {
      if (g[j] >= 0.0 && xn[j] < 0.0) {
        double t = 0.9*g[j]/(g[j] - xn[j]);
        if (t < theta) theta = t;
      }
    }
    for (int j = 0; j < na; j++) {
      yp[idx[j]] = g[j] + theta*(xn[j] - g[j]);
    }
    mixed = true;
  }

  std::vector<int> idx, cls;
  // per class of states: residual norm, first residual norm, ceiling ratio
  double rc[RXSS_ANDERSON_NCLASS] = {0.0}, r0c[RXSS_ANDERSON_NCLASS] = {0.0};
  // per class, the squared residual in units of the current values' tolerance
  double now[RXSS_ANDERSON_NCLASS] = {0.0};
  double ceilRatio[RXSS_ANDERSON_NCLASS] = {1e4, 1e8, 1e12, 1e16};
  int na = 0, nAll = 0, m = RXSS_ANDERSON_DEPTH;
  // ring buffers of the residual and output differences (column-major)
  std::vector<double> dF, dG;
  std::vector<double> fPrev, gPrev, gLast, xPrev, x0, w, fMax;
  int nHist = 0, head = 0;
  bool havePrev = false, haveX = false;
  double bestAt[RXSS_ANDERSON_NCLASS] = {0.0}, maxRatio = RXSS_ANDERSON_MAXRATIO;
  int stall = 0, restarts = 0, top = 0, topMax = 0;
  // cycles stepped, and the run of settled ones up to cycle settledAt
  bool hasSens = false;
  int nStep = 0, settledAt = -2, nSettled = 0;
};

#endif // __RXODE2_SS_ANDERSON_H__
