#ifndef ODE_NONAUTONOMOUS_H_
#define ODE_NONAUTONOMOUS_H_

// Shared by the Rosenbrock drivers (libode's and odeint's ros4): whether
// their df/dt term can be nonzero over an interval.

#include <cfloat>
#include <cmath>
#include <vector>
#include "parQuarters.h"

// The second time of ros4's df/dt difference (libode's ode_dfdt_() step, sqrt(DBL_EPSILON) max(|t|, 1)), which the
// reversal of ros4's steps (rk4s.cpp) differentiates too
static inline double rxFtTime1(double t) {
  volatile double t1 = t + std::sqrt(DBL_EPSILON) * (std::fabs(t) > 1.0 ? std::fabs(t) : 1.0);
  return t1;
}

extern "C" int rxModelTimeDep;
extern "C" int rxModelClockDep;
extern "C" int rxDydtForceN(void);

// Whether d/dt() can change with time over [xp, xout]: the model reads time,
// a registered dydt forcing hook (which gets t) is installed, covariates are
// resampled (they can change anywhere inside an interval), or a linearly
// interpolated covariate changes (the parameters a quarter and three
// quarters of the way in differ, as the GPU methods check)
static inline bool implicit_nonautonomous(rx_solving_options_ind *ind,
                                          rx_solving_options *op,
                                          double xp, double xout) {
    if (rxModelTimeDep || rxDydtForceN() > 0) return true;
    if (op->ncov == 0) return false;
    rx_solve *rx = getRxSolve_();
    if (rx->sample) return true;
    int npar = rx->npars;
    std::vector<double> p0(npar);
    rxParAtQuarters(ind, rx, xp, xout, npar, p0.data());
    for (int j = 0; j < npar; j++) {
        if (p0[j] != ind->par_ptr[j]) return true;
    }
    return false;
}

#endif // ODE_NONAUTONOMOUS_H_
