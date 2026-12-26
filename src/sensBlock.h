#ifndef RX_SENSBLOCK_H
#define RX_SENSBLOCK_H
// The linear systems of an implicit method on a forward-sensitivity model.
//
// The states are the n plain ones y and blocks s_S = rx__sens_<state>_BY_..., one per set S of one to three
// parameters.  The Jacobian is block lower triangular, and all of it follows from two n-column pieces:
//   - every diagonal block is f_y, the Jacobian of the plain states;
//   - C_S = d(s_S')/dy; and s_S' reads the block of a part T of S with the coefficient C_{S without T}
//     (d(s_ab')/d(s_a) = f_yy s_b + f_yb = C_b), once per way of taking T out of S.
// f_y comes from the model's df()/dy() lines (or the difference below without them), C from one central
// difference of dydt() per plain state.  One n x n factorization then solves every block in order.
//
// A Rosenbrock method keeps its order only with the exact Jacobian, so it takes C.  An implicit Runge-Kutta
// method iterates to the solution of its stages, which does not depend on the matrix: it leaves C out.
//
// A state that is zero for a parameter has no sensitivity state.  Its row in the block's system decouples
// from the others, so a zero in its place gives the solution of the smaller system.
#include <vector>
#include <cmath>
#include <cfloat>
#include <algorithm>
#include "../inst/include/rxMemAlloc.h"
#include "rxLsodaLay.h"

class rxSensBlk {
public:
  int n;                   // the plain states; 0: not a block system
  int N;                   // all states of the solve
  std::vector<double> J;   // calc_jac()'s matrix, stride N; f_y is its leading n x n block
  std::vector<double> C;   // N x n, the rows of the sensitivity states

  rxSensBlk() : n(0), N(0) {}

  // L: the model's layout, neq the states solved (they can stop before the model's last block)
  bool setup(const rxLsodaLay &L, int neq) {
    n = 0;
    if (L.npair < 0 || L.n <= 0 || neq <= L.n || neq > L.off[L.nb]) return false;
    lay = L;
    n = L.n;
    N = neq;
    rxMemResize(ros4Work, J, (size_t)N * N);
    rxMemResize(ros4Work, C, (size_t)N * n);
    rxMemResize(ros4Work, work, (size_t)3 * N + n);
    return true;
  }

  // f_y and, with `coupling`, C at (t, x); h is the step to be taken, f0 is dydt() there when known (or NULL).
  template <class CalcJac, class Dydt>
  void eval(CalcJac jac, Dydt dydt, int *neq, double t, double h, double *x, const double *f0, bool coupling) {
    if (jac != NULL) {
      std::fill(J.begin(), J.end(), 0.0);
      jac(neq, t, x, J.data(), (unsigned int)N);
    }
    if (jac == NULL || coupling) diff(dydt, neq, t, h, x, f0, jac == NULL);
  }

  // z <- W^{-1} z, W = c (I - s J): lu(v) solves with the plain states' block, scale = c s
  template <class Lu>
  void solve(double *z, double scale, Lu lu) {
    double *v = &work[(size_t)3 * N];
    lu(z);
    int p = 0;
    for (int b = 1; b < lay.nb && lay.off[b] < N; b++) {
      const int o = lay.off[b], e = std::min(lay.off[b + 1], N);
      while (p < lay.npair && lay.pair[4 * p] < b) p++;
      std::fill(v, v + n, 0.0);
      for (int r = o; r < e; r++) v[lay.row[r]] = z[r] + scale * coupled(r, p, b, z);
      lu(v);
      for (int r = o; r < e; r++) z[r] = v[lay.row[r]];
    }
  }

  // one block of a system without C: gather the block's rows of every stage (stride N) into v (stride n), solve
  template <class Lu>
  void solveStages(double *z, int nk, double *v, Lu lu) {
    for (int b = 0; b < lay.nb && lay.off[b] < N; b++) {
      const int o = lay.off[b], e = std::min(lay.off[b + 1], N);
      std::fill(v, v + (size_t)n * nk, 0.0);
      for (int k = 0; k < nk; k++)
        for (int r = o; r < e; r++) v[k * n + lay.row[r]] = z[k * N + r];
      lu(v);
      for (int k = 0; k < nk; k++)
        for (int r = o; r < e; r++) z[k * N + r] = v[k * n + lay.row[r]];
    }
  }

  // the whole N x N Jacobian, for a stepper with a solver of its own
  void expand(double *out) {
    std::fill(out, out + (size_t)N * N, 0.0);
    std::vector<double> &u = unit;
    rxMemResize(ros4Work, u, N);
    std::fill(u.begin(), u.end(), 0.0);
    for (int c = 0; c < N; c++) {
      u[c] = 1.0;
      int p = 0;
      for (int b = 0; b < lay.nb && lay.off[b] < N; b++) {
        while (p < lay.npair && lay.pair[4 * p] < b) p++;
        const bool diag = c >= lay.off[b] && c < lay.off[b + 1];
        for (int r = lay.off[b]; r < std::min(lay.off[b + 1], N); r++)
          out[(size_t)r * N + c] = diag ? J[(size_t)lay.row[r] * N + lay.row[c]] :
            b == 0 ? 0.0 : coupled(r, p, b, u.data());
      }
      u[c] = 0.0;
    }
  }

private:
  rxLsodaLay lay;
  std::vector<double> work, unit;

  // row r (of block b, whose pairs start at p) of the couplings times z
  double coupled(int r, int p, int b, const double *z) const {
    const double *c = &C[(size_t)r * n];
    double s = 0.0;
    for (int j = 0; j < n; j++) s += c[j] * z[j];
    for (; p < lay.npair && lay.pair[4 * p] == b; p++) {
      const int T = lay.pair[4 * p + 1], q = lay.pos[lay.pair[4 * p + 2] * n + lay.row[r]];
      if (q < 0) continue;  // that sensitivity is zero
      const double *co = &C[(size_t)q * n];
      double u = 0.0;
      for (int k = lay.off[T]; k < lay.off[T + 1]; k++) u += co[lay.row[k]] * z[k];
      s += lay.pair[4 * p + 3] * u;
    }
    return s;
  }

  // The columns of the plain states by central differences: a forward one is good to 1e-8 only, which shows in
  // the second-order sensitivities at tolerances of 1e-10.  A state moves by about |h f| over the step, which
  // the step resolves, so cbrt(eps) of max(|x|, |h f|) is a small change of it in any unit; a state at rest at
  // zero takes the size of the largest.
  template <class Dydt>
  void diff(Dydt dydt, int *neq, double t, double h, const double *x, const double *f0, bool plain) {
    double *y = &work[0], *f1 = &work[N], *f2 = &work[(size_t)2 * N];
    double *sc = &work[(size_t)3 * N];
    std::copy(x, x + N, y);
    if (f0 == NULL) {
      dydt(neq, t, y, f1);
      f0 = f1;
    }
    double big = 0.0;
    for (int j = 0; j < n; j++) {
      sc[j] = scaleOf(y[j], h * f0[j]);
      big = std::max(big, sc[j]);
    }
    if (big == 0.0) big = 1.0;
    for (int j = 0; j < n; j++) {
      const double yj = y[j], d = std::cbrt(DBL_EPSILON) * (sc[j] < DBL_EPSILON * big ? big : sc[j]);
      volatile double up = yj + d, dn = yj - d;
      y[j] = up;
      dydt(neq, t, y, f1);
      y[j] = dn;
      dydt(neq, t, y, f2);
      y[j] = yj;
      for (int r = plain ? 0 : n; r < N; r++) {
        const double v = (f1[r] - f2[r]) / (up - dn);
        if (r < n) J[(size_t)r * N + j] = v;
        else C[(size_t)r * n + j] = v;
      }
    }
  }
  static double scaleOf(double y, double hf) {
    double s = std::max(std::fabs(y), std::fabs(hf));
    return std::isfinite(s) ? s : 0.0;
  }
};
#endif
