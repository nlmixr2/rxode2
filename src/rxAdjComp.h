// The sensitivity that the step control of a recorded one-step solve sees.  #included into par_solve.cpp.
//
// The reversal of a method's steps is the method applied to the sensitivity equations on those steps, so it is as
// accurate as the steps are for a sensitivity; the error test of the states alone says nothing about that (at an
// equilibrium every step passes).  An adaptive method that records for an adjoint therefore always integrates one
// sensitivity along with the states and tests both: d, the derivative in the direction of a relative change w_i of
// every term's state y_i (the direction of a rate constant or a clearance),
//   d' = J (d + w o y),   d(0) and after each event: a displacement of every state,
// as the difference f(y + d + w o y) - f(y).  Its size is rxAdjCompRel times the derivative's.  The states keep the
// method's own step formula.
#ifndef RX_ADJ_COMP_H
#define RX_ADJ_COMP_H
#include <numeric>
static const double rxAdjCompRel = 1e-5;
// d is tested against this many times the tolerances: a gradient's error then stays near the one of the states, for
// about 1.5 times the work of the states' own steps (1: three times more accurate, twice the work)
static const double rxAdjCompTol = 4.0;
struct rxAdjComp {
  int n = 0;                          // the recorded states (0: no interval solved yet)
  double atolD = 0.0;                 // absolute tolerance of d
  double doseMax = 0.0;               // the subject's largest dose: the scale of the sensitivity of a state at 0
  std::vector<double> d, w, y, f, z;  // d, the weights, the displaced state and its f (full length), a solver's (y, d)
  void restart(const rx_solving_options_ind *ind, int n_, const double *y0, double atol) {
    if (n == 0) {
      n = n_;
      doseMax = 1.0;
      rxMemResize(adjointSweep, w, n);
      // (unequal weights: an equal displacement of coupled states can itself be at rest)
      for (int i = 0; i < n; ++i) w[i] = rxAdjCompRel * (1.0 + 0.3 * fmod(0.618 * (i + 1), 1.0));
      for (int i = 0; i < ind->n_all_times; ++i) {
        const int ix = ind->ix[i];
        const double a = isDose(getEvid(ind, ix)) ? fabs(getDose(ind, ix)) : 0.0;
        if (R_FINITE(a)) doseMax = std::max(doseMax, a);
      }
      atolD = std::max(atol * rxAdjCompRel / doseMax, DBL_MIN / DBL_EPSILON);
    }
    rxMemResize(adjointSweep, d, n);
    for (int i = 0; i < n; ++i) d[i] = w[i] * (y0[i] != 0.0 ? fabs(y0[i]) : 1.0);
  }
  // the solver's state (y0, d), y0 of nAll values
  double *open(const double *y0, int nAll) {
    rxMemResize(adjointSweep, z, (size_t)nAll + n);
    std::copy(y0, y0 + nAll, z.begin());
    std::copy(d.begin(), d.end(), z.begin() + nAll);
    return z.data();
  }
  // dy = f(y0), dd = d' at (y0, d0), y0 of nAll values
  template <class F> void rhs(F fn, int nAll, const double *y0, const double *d0, double *dy, double *dd) {
    rxMemResize(adjointSweep, y, nAll);
    rxMemResize(adjointSweep, f, nAll);
    std::copy(y0, y0 + nAll, y.begin());
    for (int i = 0; i < n; ++i) y[i] += d0[i] + w[i] * y0[i];
    fn(y.data(), f.data());
    fn(const_cast<double *>(y0), dy);   // (last: what the model leaves in the subject is of the solution)
    for (int i = 0; i < n; ++i) {
      dd[i] = f[i] - dy[i];
      if (!R_FINITE(dd[i])) dd[i] = 0.0;
    }
  }
  // what an error of d_i is measured by; dMax, yMax: the largest |d_i|, |y_i| of the step (a difference is not
  // resolved below the rounding error of what it is the difference of)
  double scale(double rtol, double dMax, double yMax) const {
    return rxAdjCompTol * (std::max(atolD, 16.0 * DBL_EPSILON * yMax) + rtol * dMax);
  }
};
#endif
