// The sensitivity that the step control of a recorded one-step solve sees.  #included into par_solve.cpp.
//
// The reversal of a method's steps is the method applied to the sensitivity equations on those steps, so it is as
// accurate as the steps are for a sensitivity; the error test of the states alone says nothing about that (at an
// equilibrium every step passes).  An adaptive method that records for an adjoint therefore always integrates one
// sensitivity along with the states and tests both: d, the derivative in the direction of a relative change w_i of
// every term's state y_i (the direction of a rate constant or a clearance),
//   d' = J(y) (d + w o y) + F_p(y) c,   d(0) and after each event: a displacement of every state,
// with the adjoint's own Jacobian, and c an absolute change of every requested parameter: the forcing of a parameter
// that is 0 (or of a state at 0) is in the error test too, at one set of sensitivity equations for all of them.  The
// equation is linear in d, and no state is ever evaluated away from the solution.  The states keep the method's own
// step formula.
#ifndef RX_ADJ_COMP_H
#define RX_ADJ_COMP_H
#include <cmath>
#include <functional>
// d is tested against this many times the tolerances: a gradient's error then stays near the one of the states, for
// about 1.5 times the work of the states' own steps (1: three times more accurate, twice the work)
static const double rxAdjCompTol = 4.0;
// the adjoint's derivatives at a point: J (n x n) and F_p (n x np) by rows; Jp = dJ/dp (n x n x np) or NULL
struct rxAdjDeriv { const double *J, *Fp, *Jp; };
struct rxAdjComp {
  int n = 0;                          // the recorded states (0: no interval solved yet)
  double atol = 0.0, rtol = 0.0;      // the solve's
  std::function<rxAdjDeriv(double t, double *y)> jac;       // of the engine that records
  std::vector<double> d, w, s, z, c;  // d, the weights, the states' scales, a solver's (y, d), the parameters' c
  // With a companion jac returns its nJ values as J, and row i of (J, F_p) is the entries rs[i] .. rs[i + 1] of (col,
  // slot), a column n + p the parameter p's.  A step's stage values (jv) are the ones the reversal reads: they go into
  // the record with the step.
  std::vector<int> rs, col, slot;
  const int *on = NULL;               // the compartments' on flags: the row of one that is off is zero
  int nJ = 0; const double *val = NULL;
  std::vector<double> jv, v;
  void takeStage(int i) {
    if (nJ == 0) return;
    if (jv.size() < (size_t)(i + 1) * nJ) rxMemResize(adjointSweep, jv, (size_t)(i + 1) * nJ);
    std::copy(val, val + nJ, jv.begin() + (size_t)i * nJ);
  }
  // the size from which on the solver resolves a state relatively; 1 when it only tests absolutely (rtol = 0)
  double relFloor() const { return rtol > 0.0 && R_FINITE(atol / rtol) ? atol / rtol : 1.0; }
  // The displacement of a state is what the subject brings into it: its value, its largest dose (an f() of 0 leaves it
  // empty while the sensitivity to f() is the dose), and the size from which on the solver resolves it relatively
  void restart(const rx_solving_options_ind *ind, int n_, int np, const double *y0, double atol_, double rtol_) {
    if (n == 0) {
      n = n_; atol = atol_; rtol = rtol_;
      rxMemResize(adjointSweep, w, n);
      rxMemResize(adjointSweep, s, n);
      // (unequal weights: an equal displacement of coupled states can itself be at rest)
      for (int i = 0; i < n; ++i) w[i] = 1.0 + 0.3 * fmod(0.618 * (i + 1), 1.0);
      std::fill(s.begin(), s.end(), relFloor());
      rxMemResize(adjointSweep, c, np);
      // (not w's sequence: w_0 y_0 J and c_0 F_p cancel for d/dt(y) = -p y at p = -c_0 / w_0, then -1)
      for (int p = 0; p < np; ++p) c[p] = 1.0 + 0.3 * fmod(0.414 * (p + 1), 1.0);
      for (int i = 0; i < ind->n_all_times; ++i) {
        const int ix = ind->ix[i], evid = getEvid(ind, ix);
        if (!isDose(evid)) continue;
        int wh, cmt, wh100, whI, wh0;
        getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
        const double a = fabs(getDose(ind, ix));
        if (cmt >= 0 && cmt < n && R_FINITE(a)) s[cmt] = std::max(s[cmt], a);
      }
    }
    rxMemResize(adjointSweep, d, n);
    for (int i = 0; i < n; ++i) d[i] = w[i] * (fabs(y0[i]) + s[i]);
  }
  // the solver's state (y0, d), y0 of nAll values
  double *open(const double *y0, int nAll) {
    rxMemResize(adjointSweep, z, (size_t)nAll + n);
    std::copy(y0, y0 + nAll, z.begin());
    std::copy(d.begin(), d.end(), z.begin() + nAll);
    return z.data();
  }
  // dd = d' at (y, d0)
  void rhs(double t, double *y, const double *d0, double *dd) {
    const rxAdjDeriv D = jac(t, y);
    const double *J = val = D.J, *Fp = D.Fp;
    const int np = (int)c.size();
    if (!rs.empty()) {
      if (v.size() < (size_t)n + np) rxMemResize(adjointSweep, v, (size_t)n + np);
      const int *cl = col.data(), *sl = slot.data();
      double *vp = v.data();
      for (int i = 0; i < n; ++i) vp[i] = d0[i] + w[i] * y[i];
      std::copy(c.begin(), c.end(), vp + n);
      for (int i = 0, e = 0; i < n; ++i) {
        double a = 0.0;
        for (const int e1 = rs[i + 1]; e < e1; ++e) a += J[sl[e]] * vp[cl[e]];
        dd[i] = (on == NULL || on[i]) && std::isfinite(a) ? a : 0.0;
      }
      return;
    }
    for (int i = 0; i < n; ++i, J += n, Fp += np) {
      double a = 0.0;
      for (int j = 0; j < n; ++j) a += J[j] * (d0[j] + w[j] * y[j]);
      for (int p = 0; p < np; ++p) a += Fp[p] * c[p];
      dd[i] = R_FINITE(a) ? a : 0.0;
    }
  }
  // the step eps of the difference (J(y + eps v) - J(y)) / eps, v = d0 + w o y
  double eps(const double *y, const double *d0) const {
    const double yMin = relFloor();
    double m = 0.0;
    for (int i = 0; i < n; ++i) m = std::max(m, fabs(d0[i] + w[i] * y[i]) / (fabs(y[i]) + yMin));
    return m > 0.0 && R_FINITE(m) ? sqrt(DBL_EPSILON) / m : 0.0;
  }
  // what an error of d_i is measured by (dop853's own norm: the tolerances themselves); dMax: the largest |d_i| of
  // the step
  double scale(double dMax) const { return rxAdjCompTol * (atol + rtol * dMax); }
};
#endif
