#ifndef ODEINTER_H
#define ODEINTER_H

#include "odeint_bsd.h"
#include <boost/numeric/odeint.hpp>
#include <vector>
#include <cmath>
#include <cfloat>
#include <algorithm>
#include <stdexcept>

// calc_jac() for a solver sized for the EFFECTIVE state count (a pred-mode neqOverride,
// rxode2.h rxEffNeq: neq[0] < op->neq).  The generated body is the one compiled for op->neq
// states: it writes every df/dy entry the model declares at [i*nrowpd + j], keyed by the
// compiled state index -- the sensitivity-state rows .rxJacStateModel() emits included --
// and reads the states those entries need.  So it gets a zero-padded full-size state and
// Jacobian, and the leading nOde block is copied out (as expm.cpp's indLinCalcJac: the
// dropped trailing states do not feed the leading block).  Without an override the body
// writes the caller's buffer directly, as before.
static inline void rxCalcJacEff(t_calc_jac fn, int *neq, double t, double *y, double *jac,
                                int nOde, int nAll) {
  if (neq[0] >= nAll || nOde <= 0) { fn(neq, t, y, jac, (unsigned int)nOde); return; }
  std::vector<double> yF((size_t)nAll, 0.0), jF((size_t)nAll * (size_t)nAll, 0.0);
  std::copy(y, y + nOde, yF.begin());
  fn(neq, t, yF.data(), jF.data(), (unsigned int)nAll);
  for (int i = 0; i < nOde; ++i)
    std::copy(jF.begin() + (size_t)i * nAll, jF.begin() + (size_t)i * nAll + nOde, jac + (size_t)i * nOde);
}

struct zero_copy_state {
    double* data_;
    size_t size_;
    std::vector<double> owned_data_;
    bool owned_;

    zero_copy_state() : data_(nullptr), size_(0), owned_(true) {}

    zero_copy_state(size_t size) : size_(size), owned_data_(size, 0.0), owned_(true) {
        data_ = owned_data_.data();
    }
    
    zero_copy_state(double* data, size_t size) : data_(data), size_(size), owned_(false) {}
    
    zero_copy_state(const zero_copy_state& other) : size_(other.size_), owned_(true) {
        if (other.size_ > 0 && other.data_) {
            owned_data_.assign(other.data_, other.data_ + other.size_);
            data_ = owned_data_.data();
        } else {
            data_ = nullptr;
        }
    }

    zero_copy_state& operator=(const zero_copy_state& other) {
        if (this != &other) {
            size_ = other.size_;
            if (owned_) {
                if (other.size_ > 0 && other.data_) {
                    owned_data_.assign(other.data_, other.data_ + other.size_);
                    data_ = owned_data_.data();
                } else {
                    owned_data_.clear();
                    data_ = nullptr;
                }
            } else {
                if (size_ > 0 && data_ && other.data_) {
                    std::copy(other.data_, other.data_ + size_, data_);
                }
            }
        }
        return *this;
    }

    ~zero_copy_state() {}

    typedef double value_type;
    typedef double* iterator;
    typedef const double* const_iterator;
    typedef double& reference;
    typedef const double& const_reference;

    double& operator[](size_t i) { return data_[i]; }
    const double& operator[](size_t i) const { return data_[i]; }
    
    double* begin() { return data_; }
    double* end() { return data_ + size_; }
    const double* begin() const { return data_; }
    const double* end() const { return data_ + size_; }
    
    size_t size() const { return size_; }
    
    void resize(size_t n) {
        if (size_ == n) return;
        if (owned_) {
            owned_data_.resize(n, 0.0);
            data_ = owned_data_.data();
            size_ = n;
        } else {
            // Cannot resize unowned state
        }
    }
};

namespace boost { namespace numeric { namespace odeint {
template<>
struct is_resizeable<zero_copy_state> {
    typedef std::true_type type;
    const static bool value = true;
};
}}}

namespace boost {
    template<> struct range_mutable_iterator<zero_copy_state> { typedef double* type; };
    template<> struct range_const_iterator<zero_copy_state> { typedef const double* type; };
}

struct rxode2_system {
    t_dydt dydt_;
    int* neq_;
    rx_solving_options_ind* ind_;
    bool cap_t_;
    double xout_;
    int sign_;

    rxode2_system(t_dydt dydt, int* neq, rx_solving_options_ind* ind, bool cap_t = false, double xout = 0.0, int sign = 1) 
        : dydt_(dydt), neq_(neq), ind_(ind), cap_t_(cap_t), xout_(xout), sign_(sign) {}

    template <class State, class Deriv>
    void operator()(const State& x, Deriv& dxdt, const double t) {
        dxdt.resize(x.size());
        if (ind_->err != 0) {
            for(size_t i=0; i<dxdt.size(); ++i) dxdt[i] = 0.0;
            return;
        }
        double teval = t;
        if (cap_t_) {
            if (sign_ == 1 && t > xout_ - 2.0e-7) {
                teval = xout_ - 2.0e-7;
                if (teval >= xout_) teval = xout_ - 3.0e-7;
            } else if (sign_ == -1 && t < xout_ + 2.0e-7) {
                teval = xout_ + 2.0e-7;
                if (teval <= xout_) teval = xout_ + 3.0e-7;
            }
        }
        dydt_(neq_, teval, const_cast<double*>(&x[0]), &dxdt[0]);
    }
};

// Forward-difference Jacobian of dydt, row-major (J[r*n + c] = df_r/dy_c), for a
// model whose analytic calc_jac is not available (see rxJacFor())
static inline void rxFdJac(t_dydt dydt, int *neq, double t, const double *x, double *J, int n,
                           rx_solving_options_ind *ind) {
  if (n <= 0) return;
  size_t nb = (size_t)(neq[0] > n ? neq[0] : n);
  std::vector<double> y(nb, 0.0), f0(nb, 0.0), f1(nb, 0.0);
  std::copy(x, x + n, y.begin());
  dydt(neq, t, y.data(), f0.data());
  for (int c = 0; c < n; c++) {
    double yc = y[c];
    double h = sqrt(DBL_EPSILON) * (fabs(yc) > 1.0 ? fabs(yc) : 1.0);
    y[c] = yc + h;
    h = y[c] - yc;
    dydt(neq, t, y.data(), f1.data());
    for (int r = 0; r < n; r++) J[(size_t)r * n + c] = (f1[r] - f0[r]) / h;
    y[c] = yc;
  }
  if (ind->err != 0) std::fill(J, J + (size_t)n * (size_t)n, 0.0);
}

struct rxode2_system_jac_second {
  rx_solving_options_ind *ind;
  t_calc_jac calc_jac;
  t_dydt dydt;
  int *neq;
  int neqOde;
  int nRowPd;
  int nAll;

  // neqOde_in is the number of ODE states, the size of the stepper's state and
  // Jacobian; neq_in[0] also counts linCmt() states, which those leave out.
  // With no calc_jac the Jacobian is a finite difference of dydt.  nAll_in =
  // op->neq, the count calc_jac() is compiled for (rxCalcJacEff)
  rxode2_system_jac_second(rx_solving_options_ind *ind_in, t_calc_jac calc_jac_in, t_dydt dydt_in,
                           int *neq_in, int neqOde_in, int nAll_in) :
    ind(ind_in), calc_jac(calc_jac_in), dydt(dydt_in), neq(neq_in), neqOde(neqOde_in), nAll(nAll_in) {
    nRowPd = neqOde; 
  }

  template<class StateType, class MatrixType>
  void operator()(const StateType& x, MatrixType& jacobi, const double t) const {
    // Same rationale as rxode2_system_ros4_second: calc_jac writes only the
    // structurally nonzero df/dy entries (a SPARSE analytic Jacobian, as the
    // adjoint / forward-sensitivity expansions emit).  Boost reuses this matrix
    // object across steps without clearing it, so zero it first to keep the
    // omitted entries from carrying stale values into the implicit solve.
    std::fill(&jacobi.data()[0], &jacobi.data()[0] + (size_t)neqOde * (size_t)neqOde, 0.0);
    if (calc_jac != NULL) {
      rxCalcJacEff(calc_jac, neq, t, const_cast<double*>(&x[0]), &jacobi.data()[0], neqOde, nAll);
    } else if (dydt != NULL) {
      rxFdJac(dydt, neq, t, &x[0], &jacobi.data()[0], neqOde, ind);
    }
  }
};

struct rxode2_system_ros4_second {
  rx_solving_options_ind *ind;
  t_calc_jac calc_jac;
  t_dydt dydt;
  int *neq;
  int neqOde;
  int nAll;
  
  // neqOde_in, dydt_in and nAll_in as for rxode2_system_jac_second
  rxode2_system_ros4_second(rx_solving_options_ind *ind_in, t_calc_jac calc_jac_in, t_dydt dydt_in,
                            int *neq_in, int neqOde_in, int nAll_in) :
    ind(ind_in), calc_jac(calc_jac_in), dydt(dydt_in), neq(neq_in), neqOde(neqOde_in), nAll(nAll_in) {
  }

  template<class StateType, class MatrixType, class DfdtType>
  void operator()(const StateType& x, MatrixType& jacobi, const double t, DfdtType& dfdt) const {
    // rxode2's calc_jac writes ONLY the nonzero df/dy entries (a sparse analytic
    // Jacobian -- e.g. the adjoint / forward-sensitivity expansions emit just the
    // structurally nonzero block and leave the rest implicitly zero).  Boost's
    // rosenbrock4 reuses this matrix object across steps and does NOT clear it,
    // so any entry calc_jac skips would keep a STALE value from a previous step
    // and corrupt the W = 1/(h*gamma) I - J solve (wrong steps / divergence).
    // Zero it first so the omitted entries are a true 0.
    std::fill(&jacobi.data()[0], &jacobi.data()[0] + (size_t)neqOde * (size_t)neqOde, 0.0);
    if (calc_jac != NULL) {
      rxCalcJacEff(calc_jac, neq, t, const_cast<double*>(&x[0]), &jacobi.data()[0], neqOde, nAll);
    } else if (dydt != NULL) {
      rxFdJac(dydt, neq, t, &x[0], &jacobi.data()[0], neqOde, ind);
    }
    
    // Set dfdt to zero because rxode2 doesn't calculate explicit time derivatives
    for(size_t i=0; i<dfdt.size(); ++i) {
      dfdt[i] = 0.0;
    }
  }
};

inline std::pair<rxode2_system, rxode2_system_ros4_second>
make_rxode2_system_ros4(rx_solving_options_ind* ind, t_dydt calc_dydt, t_calc_jac calc_jac, int* neq,
                        int neqOde, int nAll) {
    return std::make_pair(
        rxode2_system(calc_dydt, neq, ind),
        rxode2_system_ros4_second(ind, calc_jac, calc_dydt, neq, neqOde, nAll)
    );
}

// For implicit_euler, the Jacobian is called with 3 args: (state, matrix, time)
// rxode2_system_jac_second already has this signature.
inline std::pair<rxode2_system, rxode2_system_jac_second>
make_rxode2_system_iem(rx_solving_options_ind* ind, t_dydt calc_dydt, t_calc_jac calc_jac, int* neq,
                       int neqOde, int nAll) {
    return std::make_pair(
        rxode2_system(calc_dydt, neq, ind),
        rxode2_system_jac_second(ind, calc_jac, calc_dydt, neq, neqOde, nAll)
    );
}

// odeint's integrate_adaptive() for a controlled stepper, with the step size
// passed by reference: on return dt is the step to take next, the larger of
// the one the controller proposes after the last step and the one it
// proposed before that step was cut to end at t1 (unless the cut step was
// rejected).  The stepper is taken by
// value, as integrate_adaptive() takes it, so each call starts it afresh.
template <class Stepper, class System, class State, class Observer>
inline size_t rxIntegrateAdaptive(Stepper stepper, System sys, State &x,
                                  double t, double t1, double &dt, Observer obs) {
  using boost::numeric::odeint::detail::less_with_sign;
  boost::numeric::odeint::failed_step_checker failChecker;
  size_t count = 0;
  double dtCut = 0.0;
  while (less_with_sign(t, t1, dt)) {
    obs(x, t);
    if (less_with_sign(t1, t + dt, dt)) {
      dtCut = dt;
      dt = t1 - t;
    }
    boost::numeric::odeint::controlled_step_result res;
    do {
      res = stepper.try_step(sys, x, t, dt);
      // a rejected step: the step it was cut from was too large
      if (res == boost::numeric::odeint::fail) dtCut = 0.0;
      failChecker();
    } while (res == boost::numeric::odeint::fail);
    failChecker.reset();
    ++count;
  }
  obs(x, t);
  if (std::fabs(dtCut) > std::fabs(dt)) dt = dtCut;
  return count;
}

struct error_checker {
    rx_solving_options_ind *ind_;
    int* rc_;
    int max_steps_;
    int steps_;

    error_checker(rx_solving_options_ind* ind, int* rc, int max_steps) : ind_(ind), rc_(rc), max_steps_(max_steps), steps_(0) {}

    // Called after every accepted step: a step limit, or a state that is no
    // longer finite, is the solver's own failure.  A trial stage's
    // non-finite right-hand side is not: rosenbrock4's error control rejects
    // that step and retries a smaller one.
    template <class State>
    void operator()(const State& x, const double t) {
        steps_++;
        bool finite = true;
        for (auto it = x.begin(); it != x.end(); ++it) {
            if (!std::isfinite(*it)) {
                finite = false;
                break;
            }
        }
        if (steps_ > max_steps_ || !finite) {
            *rc_ = -2019;
            rxSolverFail(ind_);
        } else if (ind_->err != 0) {
            *rc_ = -2019;
        }
    }
};

#endif // ODEINTER_H
