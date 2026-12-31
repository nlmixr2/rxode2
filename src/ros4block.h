// rosenbrock4 stepper with a block solve for forward-sensitivity systems.
//
// Adapted from boost/numeric/odeint/stepper/rosenbrock4.hpp
// (Copyright 2011-2013 Karsten Ahnert, 2011-2012 Mario Mulansky, 2012
// Christoph Koke; Boost Software License, Version 1.0).  Same coefficients
// (but d4, see rxRosenbrock4Coefficients), stages, error estimate and dense
// output; it plugs into Boost's rosenbrock4_controller and
// rosenbrock4_dense_output.
//
// The Jacobian of a forward-sensitivity system [y, s_1, ..., s_K] (each s_k
// with the n states of y, in y's order) is block lower triangular with df/dy
// on every diagonal block.  W = I/(gamma h) - J then needs one n x n LU per
// step (block forward substitution) instead of the N x N one, N = n (1 + K).
// The system's Jacobian functor gives the layout (blkN, blkMax; see
// rxode2_system_ros4_second); each step checks the computed Jacobian has that
// structure; otherwise, and for every other model, the whole system is one
// block.  The factorization follows ublas::lu_factorize / lu_substitute
// operation for operation (without their expression templates), so plain
// solves are bitwise those of Boost's rosenbrock4.
//
// That path needs the whole analytic Jacobian.  When the names of the
// sensitivity states give the couplings (the usual case) the system functor
// has a rxSensBlk instead (sensBlock.h), which needs only df/dy of the plain
// states.
#ifndef RX_ROS4BLOCK_H
#define RX_ROS4BLOCK_H

#include <boost/numeric/odeint/stepper/rosenbrock4.hpp>
#include <boost/numeric/ublas/vector.hpp>
#include <boost/numeric/ublas/matrix.hpp>
#include <vector>
#include <algorithm>
#include <functional>
#include <cmath>
#include <cfloat>
#include "../inst/include/rxMemAlloc.h"
#include "rxStepRec.h"
#include "sensBlock.h"

// Boost's rosenbrock4 coefficients (Hairer & Wanner's RODAS4, rodas.f
// METH=1) with d4, the stage-4 weight of the df/dt term, as Hairer & Wanner
// give it, -0.0362: Boost has +0.0362, which only matters once df/dt is
// nonzero (a model reading t or an interpolated covariate) and then cuts the
// method to first order.
template <class Value>
struct rxRosenbrock4Coefficients
  : boost::numeric::odeint::default_rosenbrock_coefficients<Value> {
  typedef Value value_type;
  rxRosenbrock4Coefficients() : d4(static_cast<value_type>(-0.3620000000000023e-01)) {}
  const value_type d4;
};

// where a trial step's six stage states, Jacobian and six stage vectors go in the adjoint's step record (rxStepRec.h):
// its open tail, taken with the step by rxStepRecAccept().  No record is open: nothing happens.
struct ros4RecTrial {
  int nq = 0;
  double *a = NULL, *J = NULL, *g = NULL;
  ros4RecTrial(void *h, size_t n, const double *x, const double *jac) {
    if (h == NULL) return;
    a = rxStepRecTrial(h, &nq);
    rxStepRecTrialJK(h, (size_t)nq * nq, (size_t)6 * nq, &J, &g);
    std::copy(x, x + nq, a);
    for (int r = 0; r < nq; ++r) std::copy(jac + r * n, jac + r * n + nq, J + (size_t)r * nq);
  }
  template <class V> void put(double *to, int i, const V &v) const {
    if (to != NULL) std::copy(&v[0], &v[0] + nq, to + (size_t)i * nq);
  }
  template <class V> void stage(int i, const V &v) const { put(a, i, v); }
  template <class V> void k(int i, const V &v) const { put(g, i, v); }
};

class rxRosenbrock4 {
public:
  typedef double value_type;
  typedef boost::numeric::ublas::vector<double> state_type;
  typedef state_type deriv_type;
  typedef double time_type;
  typedef boost::numeric::ublas::matrix<double> matrix_type;
  typedef boost::numeric::odeint::initially_resizer resizer_type;
  typedef rxRosenbrock4Coefficients<double> rosenbrock_coefficients;
  typedef boost::numeric::odeint::stepper_tag stepper_category;
  typedef unsigned short order_type;
  typedef boost::numeric::odeint::state_wrapper<state_type> wrapped_state_type;
  typedef boost::numeric::odeint::state_wrapper<deriv_type> wrapped_deriv_type;
  typedef rxRosenbrock4 stepper_type;
  const static order_type stepper_order = rosenbrock_coefficients::stepper_order;
  const static order_type error_order = rosenbrock_coefficients::error_order;

  rxRosenbrock4() : m_n(0), m_bn(0), m_blk(NULL) {}

  void *stepRec = NULL;   // the open step record (rxStepRecHandle()) this solve's steps go to, if any

  order_type order() const { return stepper_order; }

  template <class System>
  void do_step(System system, const state_type &x, time_type t, state_type &xout,
               time_type dt, state_type &xerr) {
    typedef typename boost::numeric::odeint::unwrap_reference<System>::type system_type;
    system_type &sys = system;
    auto &deriv_func = sys.first;
    auto &jacobi_func = sys.second;
    const size_t n = x.size();
    m_blk = jacobi_func.blk;
    resize(n);
    prepare(deriv_func, jacobi_func, x, t, dt, n);
    // the adjoint asked for this solve's steps (rxStepRec.h): the trial's stage states, Jacobian and stage vectors
    // (an adjoint's model has no block system: its Jacobian lines are the whole Jacobian, rxJacPlainGiven())
    ros4RecTrial rec(m_blk == NULL ? stepRec : NULL, n, &x[0], m_jac.data().begin());
    for (size_t i = 0; i < n; ++i)
      m_g1[i] = m_dxdt[i] + dt * m_coef.d1 * m_dfdt[i];
    solve(m_g1);
    rec.k(0, m_g1);
    for (size_t i = 0; i < n; ++i)
      m_xtmp[i] = x[i] + m_coef.a21 * m_g1[i];
    rec.stage(1, m_xtmp);
    deriv_func(m_xtmp, m_dxdtnew, t + m_coef.c2 * dt);
    for (size_t i = 0; i < n; ++i)
      m_g2[i] = m_dxdtnew[i] + dt * m_coef.d2 * m_dfdt[i] + m_coef.c21 * m_g1[i] / dt;
    solve(m_g2);
    rec.k(1, m_g2);
    for (size_t i = 0; i < n; ++i)
      m_xtmp[i] = x[i] + m_coef.a31 * m_g1[i] + m_coef.a32 * m_g2[i];
    rec.stage(2, m_xtmp);
    deriv_func(m_xtmp, m_dxdtnew, t + m_coef.c3 * dt);
    for (size_t i = 0; i < n; ++i)
      m_g3[i] = m_dxdtnew[i] + dt * m_coef.d3 * m_dfdt[i] + (m_coef.c31 * m_g1[i] + m_coef.c32 * m_g2[i]) / dt;
    solve(m_g3);
    rec.k(2, m_g3);
    for (size_t i = 0; i < n; ++i)
      m_xtmp[i] = x[i] + m_coef.a41 * m_g1[i] + m_coef.a42 * m_g2[i] + m_coef.a43 * m_g3[i];
    rec.stage(3, m_xtmp);
    deriv_func(m_xtmp, m_dxdtnew, t + m_coef.c4 * dt);
    for (size_t i = 0; i < n; ++i)
      m_g4[i] = m_dxdtnew[i] + dt * m_coef.d4 * m_dfdt[i] + (m_coef.c41 * m_g1[i] + m_coef.c42 * m_g2[i] + m_coef.c43 * m_g3[i]) / dt;
    solve(m_g4);
    rec.k(3, m_g4);
    for (size_t i = 0; i < n; ++i)
      m_xtmp[i] = x[i] + m_coef.a51 * m_g1[i] + m_coef.a52 * m_g2[i] + m_coef.a53 * m_g3[i] + m_coef.a54 * m_g4[i];
    rec.stage(4, m_xtmp);
    deriv_func(m_xtmp, m_dxdtnew, t + dt);
    for (size_t i = 0; i < n; ++i)
      m_g5[i] = m_dxdtnew[i] + (m_coef.c51 * m_g1[i] + m_coef.c52 * m_g2[i] + m_coef.c53 * m_g3[i] + m_coef.c54 * m_g4[i]) / dt;
    solve(m_g5);
    rec.k(4, m_g5);
    for (size_t i = 0; i < n; ++i)
      m_xtmp[i] += m_g5[i];
    rec.stage(5, m_xtmp);
    deriv_func(m_xtmp, m_dxdtnew, t + dt);
    for (size_t i = 0; i < n; ++i)
      xerr[i] = m_dxdtnew[i] + (m_coef.c61 * m_g1[i] + m_coef.c62 * m_g2[i] + m_coef.c63 * m_g3[i] + m_coef.c64 * m_g4[i] + m_coef.c65 * m_g5[i]) / dt;
    solve(xerr);
    rec.k(5, xerr);
    std::transform(m_xtmp.begin(), m_xtmp.end(), xerr.begin(), xout.begin(), std::plus<double>());
  }

  template <class System>
  void do_step(System system, state_type &x, time_type t, time_type dt, state_type &xerr) {
    do_step(system, x, t, x, dt, xerr);
  }

  template <class System>
  void do_step(System system, const state_type &x, time_type t, state_type &xout, time_type dt) {
    if (m_x_err.size() != x.size()) rxMemResize(ros4Work, m_x_err, x.size(), false);
    do_step(system, x, t, xout, dt, m_x_err);
  }

  template <class System>
  void do_step(System system, state_type &x, time_type t, time_type dt) {
    if (m_x_err.size() != x.size()) rxMemResize(ros4Work, m_x_err, x.size(), false);
    do_step(system, x, t, dt, m_x_err);
  }

  void prepare_dense_output() {
    const size_t n = m_g1.size();
    for (size_t i = 0; i < n; ++i) {
      m_cont3[i] = m_coef.d21 * m_g1[i] + m_coef.d22 * m_g2[i] + m_coef.d23 * m_g3[i] + m_coef.d24 * m_g4[i] + m_coef.d25 * m_g5[i];
      m_cont4[i] = m_coef.d31 * m_g1[i] + m_coef.d32 * m_g2[i] + m_coef.d33 * m_g3[i] + m_coef.d34 * m_g4[i] + m_coef.d35 * m_g5[i];
    }
  }

  void calc_state(time_type t, state_type &x, const state_type &x_old, time_type t_old,
                  const state_type &x_new, time_type t_new) {
    const size_t n = m_g1.size();
    time_type dt = t_new - t_old;
    time_type s = (t - t_old) / dt;
    time_type s1 = 1.0 - s;
    for (size_t i = 0; i < n; ++i)
      x[i] = x_old[i] * s1 + s * (x_new[i] + s1 * (m_cont3[i] + s * m_cont4[i]));
  }

  template <class StateType>
  void adjust_size(const StateType &x) {
    resize(x.size());
    if (m_x_err.size() != x.size()) rxMemResize(ros4Work, m_x_err, x.size(), false);
  }

private:
  // f(t, x), df/dt, the Jacobian and the factorization of the step's matrix
  template <class DerivFunc, class JacobiFunc>
  void prepare(DerivFunc &deriv_func, JacobiFunc &jacobi_func, const state_type &x, time_type t,
               time_type dt, size_t n) {
    deriv_func(x, m_dxdt, t);
    if (m_blk != NULL) {
      m_blk->eval(jacobi_func.calc_jac, jacobi_func.dydt, jacobi_func.neq, t,
                  const_cast<double*>(&x[0]), jacobi_func.ind, true);
      for (size_t i = 0; i < n; ++i) m_dfdt[i] = 0.0;
    } else {
      jacobi_func(x, m_jac, t, m_dfdt);
    }
    if (jacobi_func.nonAuto) dfdtFd(deriv_func, jacobi_func.ind, x, t, n);
    if (m_blk != NULL) {
      m_bn = (size_t)m_blk->n;
      blockFactor(m_blk->J.data(), m_bn, m_bn, dt);
    } else if (!blockSetup(jacobi_func.blkN, jacobi_func.blkMax, n, dt)) {
      // one dense block
      m_bn = n;
      blockFactor(&m_jac.data()[0], n, n, dt);
    }
  }

  // df/dt for a model whose d/dt() can depend on time: a forward difference
  // in t from f(t, x), already in m_dxdt, using m_dxdtnew as scratch (rxFtTime1())
  template <class DerivFunc>
  void dfdtFd(DerivFunc &deriv_func, rx_solving_options_ind *ind, const state_type &x,
              time_type t, size_t n) {
    const double t1 = rxFtTime1(t), h = t1 - t;
    deriv_func(x, m_dxdtnew, t1);
    for (size_t i = 0; i < n; ++i) m_dfdt[i] = (m_dxdtnew[i] - m_dxdt[i]) / h;
    if (ind->err != 0)
      for (size_t i = 0; i < n; ++i) m_dfdt[i] = 0.0;
  }

  void resize(size_t n) {
    if (m_blk == NULL && m_jac.size1() != n) rxMemResize(ros4Work, m_jac, n, n, false);
    if (m_n == n) return;
    m_n = n;
    rxMemResize(ros4Work, m_dxdt, n, false); rxMemResize(ros4Work, m_dfdt, n, false); rxMemResize(ros4Work, m_dxdtnew, n, false);
    rxMemResize(ros4Work, m_xtmp, n, false);
    rxMemResize(ros4Work, m_g1, n, false); rxMemResize(ros4Work, m_g2, n, false); rxMemResize(ros4Work, m_g3, n, false);
    rxMemResize(ros4Work, m_g4, n, false); rxMemResize(ros4Work, m_g5, n, false);
    rxMemResize(ros4Work, m_cont3, n, false); rxMemResize(ros4Work, m_cont4, n, false);
  }

  // Block layout: N = bn (1 + K), 1 <= K < blkMax, J zero above the diagonal
  // blocks and every diagonal block equal to the leading one.  Then factor
  // M = I/(gamma dt) - J[0:bn, 0:bn] (partial pivoting) and keep the nonzero
  // entries left of each row's diagonal block.
  // J has the block layout: every diagonal block equal to the leading one, zero
  // above the diagonal blocks
  static bool blockLayoutOk(const double *J, size_t N, size_t bn) {
    for (size_t r = bn; r < N; ++r) {
      size_t b0 = (r / bn) * bn;
      const double *Jr = J + r * N;
      const double *J0 = J + (r - b0) * N;
      for (size_t c = 0; c < bn; ++c) if (!(Jr[b0 + c] == J0[c])) return false;
      for (size_t c = b0 + bn; c < N; ++c) if (Jr[c] != 0.0) return false;
    }
    for (size_t r = 0; r < bn; ++r) {
      const double *Jr = J + r * N;
      for (size_t c = bn; c < N; ++c) if (Jr[c] != 0.0) return false;
    }
    return true;
  }

  // M = I/(gamma dt) - J[0:bn, 0:bn], LU-factored in place with partial pivoting
  void blockFactor(const double *J, size_t N, size_t bn, double dt) {
    rxMemResize(ros4Work, m_M, bn * bn);
    rxMemResize(ros4Work, m_piv, bn);
    double cg = 1.0 / m_coef.gamma / dt;
    for (size_t r = 0; r < bn; ++r)
      for (size_t c = 0; c < bn; ++c)
        m_M[r * bn + c] = (r == c ? cg : 0.0) - J[r * N + c];
    for (size_t k = 0; k < bn; ++k) {
      size_t p = k;
      double mx = std::fabs(m_M[k * bn + k]);
      for (size_t r = k + 1; r < bn; ++r) {
        double v = std::fabs(m_M[r * bn + k]);
        if (v > mx) { mx = v; p = r; }
      }
      m_piv[k] = p;
      if (p != k)
        for (size_t c = 0; c < bn; ++c) std::swap(m_M[k * bn + c], m_M[p * bn + c]);
      // a zero pivot gives a non-finite stage, which the controller rejects
      double dInv = 1.0 / m_M[k * bn + k]; // as ublas::lu_factorize: dense ros4 stays bitwise
      for (size_t r = k + 1; r < bn; ++r) {
        double l = m_M[r * bn + k] * dInv;
        m_M[r * bn + k] = l;
        if (l != 0.0)
          for (size_t c = k + 1; c < bn; ++c) m_M[r * bn + c] -= l * m_M[k * bn + c];
      }
    }
  }

  // keep the nonzero entries left of each row's diagonal block
  void blockCollectLow(const double *J, size_t N, size_t bn) {
    rxMemAssign(ros4Work, m_lowStart, N - bn + 1, 0);
    m_lowCol.clear();
    m_lowVal.clear();
    // the most entries left of the diagonal blocks, so push_back never grows
    const size_t lowMax = (N - bn) * N / 2;
    if (m_lowVal.capacity() < lowMax) {
      rxMemTag(ros4Work, m_lowCol.reserve(lowMax));
      rxMemTag(ros4Work, m_lowVal.reserve(lowMax));
    }
    for (size_t r = bn; r < N; ++r) {
      size_t b0 = (r / bn) * bn;
      const double *Jr = J + r * N;
      for (size_t c = 0; c < b0; ++c) {
        if (Jr[c] != 0.0) { m_lowCol.push_back(c); m_lowVal.push_back(Jr[c]); }
      }
      m_lowStart[r - bn + 1] = m_lowCol.size();
    }
  }

  bool blockSetup(int blkN, int blkMax, size_t N, double dt) {
    if (blkN <= 0) return false;
    size_t bn = (size_t)blkN;
    if (N % bn != 0 || N / bn < 2 || N / bn > (size_t)blkMax) return false;
    const double *J = &m_jac.data()[0];
    if (!blockLayoutOk(J, N, bn)) return false;
    m_bn = bn;
    blockFactor(J, N, bn, dt);
    blockCollectLow(J, N, bn);
    return true;
  }

  // v <- M^{-1} v on bn entries starting at v
  void blockLu(double *v) const {
    const size_t bn = m_bn;
    // the factorization swaps whole rows (multipliers included), so every
    // swap is applied before the forward substitution
    for (size_t k = 0; k < bn; ++k)
      if (m_piv[k] != k) std::swap(v[k], v[m_piv[k]]);
    for (size_t k = 0; k < bn; ++k) {
      double s = v[k];
      for (size_t r = k + 1; r < bn; ++r) v[r] -= m_M[r * bn + k] * s;
    }
    for (size_t k = bn; k-- > 0;) {
      double s = v[k];
      for (size_t c = k + 1; c < bn; ++c) s -= m_M[k * bn + c] * v[c];
      v[k] = s / m_M[k * bn + k];
    }
  }

  // v <- W^{-1} v
  void solve(state_type &v) {
    double *z = &v[0];
    if (m_blk != NULL) {
      m_blk->solve(z, 1.0, [this](double *b) { blockLu(b); });
      return;
    }
    const size_t N = v.size(), bn = m_bn;
    blockLu(z);
    for (size_t b0 = bn; b0 < N; b0 += bn) {
      for (size_t r = b0; r < b0 + bn; ++r) {
        double s = z[r];
        for (size_t k = m_lowStart[r - bn]; k < m_lowStart[r - bn + 1]; ++k)
          s += m_lowVal[k] * z[m_lowCol[k]];
        z[r] = s;
      }
      blockLu(z + b0);
    }
  }

  matrix_type m_jac;
  deriv_type m_dfdt, m_dxdt, m_dxdtnew;
  state_type m_g1, m_g2, m_g3, m_g4, m_g5;
  state_type m_cont3, m_cont4;
  state_type m_xtmp;
  state_type m_x_err;
  const rosenbrock_coefficients m_coef;
  size_t m_n;
  size_t m_bn;
  rxSensBlk *m_blk;  // the block system of the step, or NULL
  std::vector<double> m_M;
  std::vector<size_t> m_piv;
  std::vector<size_t> m_lowStart, m_lowCol;
  std::vector<double> m_lowVal;
};

#endif // RX_ROS4BLOCK_H
