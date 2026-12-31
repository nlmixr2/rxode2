#ifndef RX_SENSBLOCK_H
#define RX_SENSBLOCK_H
// The linear systems of an implicit method on a forward-sensitivity model.
//
// The states are the n plain ones y and blocks s_S = rx__sens_<state>_BY_..., one per set S of one to three
// parameters.  The Jacobian is block lower triangular, and all of it follows from two n-column pieces:
//   - every diagonal block is f_y, the Jacobian of the plain states;
//   - C_S = d(s_S')/dy; and s_S' reads the block of a part T of S with the coefficient C_{S without T}
//     (d(s_ab')/d(s_a) = f_yy s_b + f_yb = C_b), once per way of taking T out of S.
// f_y comes from the model's df()/dy() lines, C from one difference of dydt() per plain state.  One n x n
// factorization then solves every block in order.
//
// Which models: only one whose Jacobian lines are those of the plain states (trans["jac"] == "plain", see
// .rxJacPlainOnly() in R, which checks that the equations have this form before it writes such a Jacobian).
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
#include <utility>
#include "../inst/include/rxMemAlloc.h"
#include "../inst/include/rxTls.h"
#include "../inst/include/rxode2.h"
#include "rxLsodaLay.h"
#include "cross.h"

// The vectors of one block system
struct rxSensBlkBuf {
  std::vector<double> J;      // f_y, n x n by row
  std::vector<double> C;      // N x n, the rows of the sensitivity states
  std::vector<double> stage;  // the stepper's right-hand sides of one block
  std::vector<double> work, unit;
};

// This thread's vectors that no block system uses now.  A stepper lives for one interval, so its vectors are kept
// for the next; one that starts while another lives (a steady state) gets others.
inline std::vector<rxSensBlkBuf> &rxSensBlkFree(void) {
  RX_TLS_OBJ(static, std::vector<rxSensBlkBuf>, pool);
  return pool;
}

class rxSensBlk : public rxSensBlkBuf {
public:
  int n;                   // the plain states; 0: not a block system
  int N;                   // all states of the solve

  rxSensBlk() : n(0), N(0) {}
  ~rxSensBlk() {
    if (N > 0) rxSensBlkFree().push_back(std::move(buf()));
  }
  rxSensBlk(const rxSensBlk &) = delete;
  rxSensBlk &operator=(const rxSensBlk &) = delete;

  // L: the model's layout, neq the states solved (they can stop before the model's last block)
  bool setup(const rxLsodaLay &L, int neq) {
    n = 0;
    if (L.npair < 0 || L.n <= 0 || neq <= L.n || neq > L.off[L.nb]) return false;
    std::vector<rxSensBlkBuf> &pool = rxSensBlkFree();
    if (N == 0 && !pool.empty()) {
      buf() = std::move(pool.back());
      pool.pop_back();
    }
    lay = L;
    n = L.n;
    N = neq;
    rxMemResize(sensBlkWork, J, (size_t)n * n);
    rxMemResize(sensBlkWork, C, (size_t)N * n);
    rxMemResize(sensBlkWork, work, (size_t)4 * N + n);
    return true;
  }

  // f_y and, with `coupling`, C at (t, x)
  template <class CalcJac, class Dydt>
  void eval(CalcJac jac, Dydt dydt, int *neq, double t, double *x, rx_solving_options_ind *ind, bool coupling) {
    std::fill(J.begin(), J.end(), 0.0);
    jac(neq, t, x, J.data(), (unsigned int)n);
    if (coupling) diff(dydt, neq, t, x, ind);
  }

  // f_y into the rows of libode's Jacobian
  void copyJ(double **out) const {
    for (int r = 0; r < n; r++) std::copy(&J[(size_t)r * n], &J[(size_t)r * n] + n, out[r]);
  }

  // z <- W^{-1} z, W = c (I - s J): lu(v) solves with the plain states' block, scale = c s
  template <class Lu>
  void solve(double *z, double scale, Lu lu) {
    double *v = &work[(size_t)4 * N];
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
    rxMemResize(sensBlkWork, u, N);
    std::fill(u.begin(), u.end(), 0.0);
    for (int c = 0; c < N; c++) {
      u[c] = 1.0;
      int p = 0;
      for (int b = 0; b < lay.nb && lay.off[b] < N; b++) {
        while (p < lay.npair && lay.pair[4 * p] < b) p++;
        const bool diag = c >= lay.off[b] && c < lay.off[b + 1];
        for (int r = lay.off[b]; r < std::min(lay.off[b + 1], N); r++)
          out[(size_t)r * N + c] = diag ? J[(size_t)lay.row[r] * n + lay.row[c]] :
            b == 0 ? 0.0 : coupled(r, p, b, u.data());
      }
      u[c] = 0.0;
    }
  }

private:
  rxLsodaLay lay;
  rxSensBlkBuf &buf() { return *this; }
  bool haveF0 = false;  // dydt() at x is in work (diff())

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

  // C by differences of dydt(), good to second order in the step d: a first-order one shows in the second-order
  // sensitivities at tolerances of 1e-10.  The two points of a state are central, or both on one side of x: where a
  // central step would take it through zero (x^1.5, log(x)), and where dydt() has no finite value on one side.
  template <class Dydt>
  void diff(Dydt dydt, int *neq, double t, const double *x, rx_solving_options_ind *ind) {
    rxCrossUnwatch unwatch;  // these are no evaluations along the solution
    double *y = &work[0];
    std::copy(x, x + N, y);
    haveF0 = false;
    for (int j = 0; j < n; j++) {
      const double d = stepOf(y[j], ind->atol2 != NULL ? ind->atol2[j] : 0.0), s = y[j] < 0.0 ? -d : d;
      if ((std::fabs(y[j]) > d && column(dydt, neq, t, j, d, -d, ind)) || column(dydt, neq, t, j, s, 2.0 * s, ind) ||
          column(dydt, neq, t, j, -s, -2.0 * s, ind)) continue;
      for (int r = n; r < N; r++) C[(size_t)r * n + j] = 0.0;
    }
  }

  // cbrt(eps) of the state, and at least its absolute tolerance, below which the solve does not see it (a state at
  // rest at zero)
  static double stepOf(double y, double atol) {
    const double c = std::cbrt(DBL_EPSILON), d = std::max(c * std::fabs(y), atol);
    return d > 0.0 && std::isfinite(d) ? d : c;
  }

  // column j of C from dydt() at y_j + a and y_j + b, and at y_j unless a = -b; false when it is not finite
  template <class Dydt>
  bool column(Dydt dydt, int *neq, double t, int j, double a, double b, rx_solving_options_ind *ind) {
    double *y = &work[0], *f1 = &work[N], *f2 = &work[(size_t)2 * N], *f0 = &work[(size_t)3 * N];
    const int err = ind->err;
    const double yj = y[j];
    const bool central = a == -b;
    if (!central && !haveF0) {
      dydt(neq, t, y, f0);
      haveF0 = true;
    }
    volatile double y1 = yj + a, y2 = yj + b;
    y[j] = y1;
    dydt(neq, t, y, f1);
    y[j] = y2;
    dydt(neq, t, y, f2);
    y[j] = yj;
    bool ok = ind->err == err;
    ind->err = err;
    const double h1 = y1 - yj, h2 = y2 - yj;
    for (int r = n; r < N; r++) {
      const double v = central ? (f1[r] - f2[r]) / (h1 - h2) :
        ((f1[r] - f0[r]) * h2 / h1 - (f2[r] - f0[r]) * h1 / h2) / (h2 - h1);
      C[(size_t)r * n + j] = v;
      ok = ok && std::isfinite(v);
    }
    return ok;
  }
};
#endif
