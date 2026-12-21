#ifndef PAR_QUARTERS_H_
#define PAR_QUARTERS_H_

// Shared by the GPU request builder and the Rosenbrock drivers: the parameters
// and covariates a quarter and three quarters of the way into an interval
// (inside it, away from the records at its ends, which may be doses carrying
// other covariates).

extern "C" void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);

// Copy the npar values at xp + 0.25*(xout - xp) into p0 and leave
// ind->par_ptr holding the values at xp + 0.75*(xout - xp)
static inline void rxParAtQuarters(rx_solving_options_ind *ind, rx_solve *rx,
                                   double xp, double xout, int npar, double *p0) {
  double dt = xout - xp;
  _update_par_ptr(xp + 0.25*dt, ind->id, rx, ind->idx);
  for (int j = 0; j < npar; j++) p0[j] = ind->par_ptr[j];
  _update_par_ptr(xp + 0.75*dt, ind->id, rx, ind->idx);
}

#endif // PAR_QUARTERS_H_
