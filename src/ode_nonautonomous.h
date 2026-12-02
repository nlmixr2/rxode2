#ifndef ODE_NONAUTONOMOUS_H_
#define ODE_NONAUTONOMOUS_H_

// Shared by the Rosenbrock drivers (libode's and odeint's ros4): whether
// their df/dt term can be nonzero over an interval.

#include <vector>

extern "C" int rxModelTimeDep;
extern "C" int rxDydtForceN(void);
extern "C" void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);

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
    double dt = xout - xp;
    std::vector<double> p0(npar);
    _update_par_ptr(xp + 0.25*dt, ind->id, rx, ind->idx);
    for (int j = 0; j < npar; j++) p0[j] = ind->par_ptr[j];
    _update_par_ptr(xp + 0.75*dt, ind->id, rx, ind->idx);
    for (int j = 0; j < npar; j++) {
        if (p0[j] != ind->par_ptr[j]) return true;
    }
    return false;
}

#endif // ODE_NONAUTONOMOUS_H_
