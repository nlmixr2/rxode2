#ifndef RX_SENSBLOCK_H
#define RX_SENSBLOCK_H
// The linear systems of an implicit method on a forward-sensitivity model.
//
// The states are the n plain ones y and blocks s_S = rx__sens_<state>_BY_..., one per set S of one to three
// parameters.  The Jacobian is block lower triangular, and all of it follows from two n-column pieces:
//   - every diagonal block is f_y, the Jacobian of the plain states;
//   - C_S = d(s_S')/dy; and s_S' reads the block of a part T of S with the coefficient C_{S without T}
//     (d(s_ab')/d(s_a) = f_yy s_b + f_yb = C_b), once per way of taking T out of S.
// calc_jac() writes both from the model's df()/dy() lines, f_y in the rows of the plain states and C in those of the
// sensitivity states, and one n x n factorization then solves every block in order.
//
// Which models: only one whose Jacobian lines are these (trans["jac"] == "coupled", see .rxJacPlainOnly() in R,
// which checks that the equations have this form before .rxJacStateModel() writes such a Jacobian).
//
// A Rosenbrock method keeps its order only with the exact Jacobian, so it takes C.  An implicit Runge-Kutta
// method iterates to the solution of its stages, which does not depend on the matrix: its solveStages() does not
// read C.
//
// A state that is zero for a parameter has no sensitivity state.  Its row in the block's system decouples
// from the others, so a zero in its place gives the solution of the smaller system.
#include <vector>
#include <algorithm>
#include <utility>
#include "../inst/include/rxMemAlloc.h"
#include "../inst/include/rxTls.h"
#include "../inst/include/rxode2.h"
#include "rxLsodaLay.h"

// The vectors of one block system
struct rxSensBlkBuf {
  std::vector<double> J;      // by row, n wide: f_y, then C in the rows of the sensitivity states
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
    rxMemResize(sensBlkWork, J, (size_t)L.off[L.nb] * n);  // calc_jac() writes the rows of every state
    rxMemResize(sensBlkWork, work, (size_t)n);
    return true;
  }

  // f_y and C at (t, x).  A switched-off compartment reads as 0 and stands still, and so do its sensitivities (the
  // _ON factors of dydt()): its column, and the rows of the state and of its sensitivities, are 0.  A coupling that
  // is not finite here is one the model has (calc_jac() already gives 0 for a term with a zero sensitivity): it
  // stays, and the step fails.
  template <class CalcJac>
  void eval(CalcJac jac, int *neq, double t, double *x, rx_solving_options_ind *ind) {
    std::fill(J.begin(), J.end(), 0.0);
    jac(neq, t, x, J.data(), (unsigned int)n);
    for (int r = 0; r < N; r++)
      if (!ind->on[r] || !ind->on[lay.row[r]]) std::fill_n(&J[(size_t)r * n], n, 0.0);
    for (int j = 0; j < n; j++)
      if (!ind->on[j])
        for (int r = 0; r < N; r++) J[(size_t)r * n + j] = 0.0;
  }

  // f_y into the rows of libode's Jacobian
  void copyJ(double **out) const {
    for (int r = 0; r < n; r++) std::copy(&J[(size_t)r * n], &J[(size_t)r * n] + n, out[r]);
  }

  // z <- W^{-1} z, W = c (I - s J): lu(v) solves with the plain states' block, scale = c s
  template <class Lu>
  void solve(double *z, double scale, Lu lu) {
    double *v = work.data();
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

  // row r (of block b, whose pairs start at p) of the couplings times z
  double coupled(int r, int p, int b, const double *z) const {
    const double *c = &J[(size_t)r * n];
    double s = 0.0;
    for (int j = 0; j < n; j++) s += c[j] * z[j];
    for (; p < lay.npair && lay.pair[4 * p] == b; p++) {
      const int T = lay.pair[4 * p + 1], q = lay.pos[lay.pair[4 * p + 2] * n + lay.row[r]];
      if (q < 0) continue;  // that sensitivity is zero
      const double *co = &J[(size_t)q * n];
      double u = 0.0;
      for (int k = lay.off[T]; k < lay.off[T + 1]; k++) u += co[lay.row[k]] * z[k];
      s += lay.pair[4 * p + 3] * u;
    }
    return s;
  }
};
#endif
