// Truncated residual draws for bounded (M2/M4) simulations
#ifndef __RXTRUNCZ_H__
#define __RXTRUNCZ_H__

#include <math.h>
#include <R_ext/Arith.h>
#include <Rmath.h>

// log lower-tail probability and its quantile; nu = 0 is the normal
static inline double _rxTruncP(double z, double nu) {
  return nu > 0.0 ? Rf_pt(z, nu, 1, 1) : Rf_pnorm5(z, 0.0, 1.0, 1, 1);
}

static inline double _rxTruncQ(double lp, double nu) {
  return nu > 0.0 ? Rf_qt(lp, nu, 1, 1) : Rf_qnorm5(lp, 0.0, 1.0, 1, 1);
}

// A bound of the data as a standardized residual; `none` when it does not
// bound the residual (not supplied, or outside the range of the transformation)
static inline double _rxTruncBound(double x, double none, double pred, double sd,
                                   double lambda, double yj, double low, double hi) {
  if (!R_FINITE(x)) return ISNAN(x) ? none : x;
  double z = (_powerD(x, lambda, (int)(yj), low, hi) - pred) / sd;
  return ISNAN(z) ? none : z;
}

// The standardized draw z (normal, or t with nu > 0) moved to the same quantile
// of its distribution truncated to [lower, upper], bounds on the scale of the
// data; pred and var are the mean and variance on the transformed scale.  The
// draw's own tail is used in logs, so it is accurate far from the bounds.
static inline double rxTruncZ(double z, double lower, double upper, double pred, double var,
                              double lambda, double yj, double low, double hi, double nu) {
  if (!(var > 0.0) || !R_FINITE(z) || !R_FINITE(pred)) return z;
  double sd = sqrt(var);
  double zl = _rxTruncBound(lower, R_NegInf, pred, sd, lambda, yj, low, hi);
  double zu = _rxTruncBound(upper, R_PosInf, pred, sd, lambda, yj, low, hi);
  if (zl == R_NegInf && zu == R_PosInf) return z;
  if (!(zl < zu)) return R_FINITE(zl) ? zl : zu;
  double s = 1.0;
  if (zl > 0.0 || (z > 0.0 && zu > 0.0)) {
    double tmp = zl;
    zl = -zu; zu = -tmp; z = -z;
    s = -1.0;
  }
  double lb = _rxTruncP(zu, nu);
  double r = zl == R_NegInf ? 0.0 : exp(_rxTruncP(zl, nu) - lb);
  double lp = _rxTruncP(z, nu);
  if (r > 0.0) lp = log(r + (1.0 - r) * exp(lp));
  double ret = _rxTruncQ(lb + lp, nu);
  if (!(ret > zl)) ret = zl;
  if (ret > zu) ret = zu;
  return s * ret;
}

#endif // __RXTRUNCZ_H__
