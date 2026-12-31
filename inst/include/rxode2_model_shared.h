#ifndef __rxode2_model_shared_H__
#define __rxode2_model_shared_H__
#include <rxode2.h>
#include <float.h>
#include "rxPresent.h"

/* Thread-safe Rprintf wrapper for generated model code.
 * On non-master OpenMP threads calling Rprintf directly crashes R on Windows
 * (R_MAIN must be accessed from the R thread only).  This wrapper suppresses
 * output on worker threads so the model can compile printf() statements
 * safely even when subjects are solved in parallel. */
#include <stdarg.h>
/* the format of a model's printf() is a string literal, so -Wformat checks its
 * arguments; R_PRINTF_FORMAT is R's (R_ext/Print.h) */
#ifndef R_PRINTF_FORMAT
#define R_PRINTF_FORMAT(M, N)
#endif
static inline void _rxPrintf(const char *fmt, ...) R_PRINTF_FORMAT(1, 2);
#ifdef _OPENMP
/* R's `match` macro breaks the `declare variant match(...)` pragma in LLVM's omp.h */
#pragma push_macro("match")
#undef match
#include <omp.h>
#pragma pop_macro("match")
static inline void _rxPrintf(const char *fmt, ...) {
  if (omp_get_thread_num() == 0) {
    va_list args;
    va_start(args, fmt);
    Rvprintf(fmt, args);
    va_end(args);
  }
}
#else
static inline void _rxPrintf(const char *fmt, ...) {
  va_list args;
  va_start(args, fmt);
  Rvprintf(fmt, args);
  va_end(args);
}
#endif

#define _evid getEvid(_ind, _ind->ix[_ind->idx])
#define amt (isDose(_evid) ?  getDose(_ind,_ind->ixds) : NA_REAL)
#define _rxIsObs ((double)(_evid == 0))
#define JAC_Rprintf _rxPrintf
#define _idx (_solveData->subjects[_cSub]).idx
#define JAC0_Rprintf if ((_solveData->subjects[_cSub]).jac_counter == 0) _rxPrintf
#define ODE_Rprintf _rxPrintf
#define ODE0_Rprintf if ((_solveData->subjects[_cSub]).dadt_counter == 0) _rxPrintf
#define LHS_Rprintf _rxPrintf
static inline double _safe_log_(double a, rx_solve *rx) {
  if (rx->safeLog == 2) {
    // Zero is a benign numerical touch (a prediction landing exactly on 0), so it keeps
    // the floor.  A NEGATIVE argument is a domain error: it must propagate as NaN rather
    // than the large finite log(DBL_EPSILON), which a likelihood written as -log(sigma)
    // otherwise reads as a +36 reward for an invalid sigma.
    if (a < 0) return R_NaN;
    return (a == 0) ? log(DBL_EPSILON) : log(a);
  } else if (rx->safeLog) {
    return (a <= 0) ? log(DBL_EPSILON) : log(a);
  } else {
    return log(a);
  }
}

#define _safe_log(a) _safe_log_(a, _solveData)
static inline double _div0_(double denom, rx_solve *rx) {
  if (rx->safeZero) {
    return (denom == 0.0) ? DBL_EPSILON : denom;
  } else {
    return denom;
  }
}
#define _div0(a) _div0_(a, _solveData)
#define factorial(a) exp(lgamma1p(a))
#define sign_exp(sgn, x)(((sgn) > 0.0) ? exp(x) : (((sgn) < 0.0) ? -exp(x) : 0.0))
// R_pow_di (R's arithmetic.c) for a finite x and a small exponent |n| <= 4, written out: the same multiplications in
// the same order, so the same bits. R_pow_di is a call into libR; with a constant n (the generated x^2, x^-2)
// this compiles to a few multiplications at any optimisation level
static inline double Rx_pow_di_small(double x, int n) {
  const int m = n < 0 ? -n : n;
  const double x2 = x * x;
  const double p = (m == 1) ? x : (m == 2) ? x2 : (m == 3) ? x * x2 : x2 * x2;
  return n < 0 ? 1.0 / p : p;
}
// R_pow_di, with the written-out form for a compile-time constant exponent -4 .. 4 (not 0) and a finite base
static inline double Rx_pow_di_inl(double x, int n) {
  if (__builtin_constant_p(n) && n != 0 && n >= -4 && n <= 4 && __builtin_isfinite(x)) return Rx_pow_di_small(x, n);
  return R_pow_di(x, n);
}
// A positive finite base and a fractional exponent: R_pow() returns pow() there and no option changes it, so the call
// into libR can be skipped (not on Windows, where R_pow() may use powl())
static inline int Rx_pow_is_libm(double a, double b) {
#ifdef _WIN32
  (void)a;
  (void)b;
  return 0;
#else
  return a > 0.0 && a <= DBL_MAX && b > -16.0 && b < 16.0 && b != (double)(int)b;
#endif
}
static inline double Rx_pow_(double a, double b, rx_solve *rx) {
  if (Rx_pow_is_libm(a, b)) return pow(a, b);
  double a0 = a;
  if (rx->safePow) {
    if (b < 0 && a == 0.0) {
      a0 = DBL_EPSILON;
    }
  }
  if (rx->useStdPow) {
    return pow(a0, b);
  } else if (b != 0.0 && b >= -16.0 && b <= 16.0 && b == (double)(int)b) {
    // an integer exponent (the generated code writes x^-2 as Rx_pow(x, -2)): repeated multiplication, not libm's pow;
    // R_pow_di forms x^|n| before 1/x^|n|, so a 0 or non-finite result (overflowed intermediate) goes to R_pow
    double r = Rx_pow_di_inl(a0, (int)b);
    if (r != 0.0 && R_FINITE(r)) return r;
    return R_pow(a0, b);
  } else {
    return R_pow(a0, b);
  }
}
#define Rx_pow(a, b) Rx_pow_(a, b, _solveData)
static inline double Rx_pow_di_(double a, double b, rx_solve *rx) {
  double a0 = a;
  if (rx->safePow) {
    if (b < 0 && a == 0.0) {
      a0 = DBL_EPSILON;
    }
  }
  if (rx->useStdPow) {
    return pow(a0, b);
  } else {
    return Rx_pow_di_inl(a0, (int)b);
  }
}
#define Rx_pow_di(a, b) Rx_pow_di_(a, b, _solveData)

// Names rxode2 accepts that C does not provide.  The parser takes these
// spellings (they are in .parseFuns, via the symengine tables in
// R/symengine.R) and codegen emits the rxode2 name verbatim as the C name, so
// without these the model parses and then fails to compile.
//
// ceiling() is what R users write for C's ceil(); it is locally constant and
// differentiates to 0 (.rxSElocallyConstant).  loggamma() is symengine's name
// for lgamma(), which symengine differentiates natively to polygamma(0, x),
// so it reaches C only when a model uses that spelling directly.
static inline double ceiling(double a) {
  return ceil(a);
}

// ifelse() reaches C verbatim from derivative text written straight into C
// (event sensitivities); only the selected branch is returned, so a NA in the
// other one does not leak (#2002)
static inline double ifelse(double c, double a, double b) {
  return c ? a : b;
}

static inline double loggamma(double a) {
  return lgamma(a);
}

// clamp(x, lo, hi): min(max(x, lo), hi); a NaN x passes through
static inline double _clamp(double x, double lo, double hi) {
  if (x <= lo) return lo;
  if (x >= hi) return hi;
  return x;
}
#define abs_log1p(x) (((x) + 1.0 > 0.0) ? log1p(x) : (((x) + 1.0 > 0.0) ? log1p(-x) : 0.0))
#define abs_log(x) ((&_solveData->safeZero && fabs(x) <= sqrt(DBL_EPSILON)) ? log(sqrt(DBL_EPSILON)) : (((x) > 0.0) ? log(x) ? (((x) == 0) ? 0.0 : log(-x))))
#define _IR (_ind->InfusionRate)
#define _ON (_ind->on)
#define _PP (_ind->par_ptr)
#define _PL (_ind->lhs)
#define _SR (INTEGER(stateRmS))
#define NEWIND ((double)_ind->_newind)
#define newind ((double)_ind->_newind)
#define rxFlag ((double)_ind->_rxFlag)
#define rxSsAdvance ((double)_ind->doSS)
#define rx_lambda_ _ind->lambda
#define rx_yj_ _ind->yj
#define rx_hi_ _ind->logitHi
#define rx_low_ _ind->logitLow
#define rxTBS(x, lm, yj, hi, low)  _powerD(x,  lm, (int)(yj), hi, low)
#define rxTBSi(x, lm, yj, hi, low) _powerDi(x,  lm, (int)(yj), hi, low)
#define rxTBSd(x, lm, yj, hi, low) _powerDD(x, lm, (int)(yj), hi, low)
#define rxTBSd2(x, lm, yj, hi, low) _powerDDD(x, lm, (int)(yj), hi, low)
#define rxTBSdL(x, lm, yj, hi, low) _powerDLambda(x, lm, (int)(yj), hi, low)
#define rxTBSdL2(x, lm, yj, hi, low) _powerDLambda2(x, lm, (int)(yj), hi, low)
#define rxTBSdLx(x, lm, yj, hi, low) _powerDLambdaX(x, lm, (int)(yj), hi, low)
#define normcdf(x) phi(x)
#define _getIndSim(id, val) (_ind->isIni == 1 ? \
                             (_ind->simIni[id] = (val)) : \
                             _ind->simIni[id])
#undef rbeta
#define rbeta(x, y) rxbeta(x, y)
#undef rnorm
#define rnorm(x,y) rxnorm(x,y)
#define rxnorm1(x) rxnorm(x, 1.0)
#define rnorm1(x) rxnorm(x, 1.0)
#define rxnormV1(x) rxnorm(x, 1.0)
#define rinorm1(id, x) rinorm(id, x, 1.0)
#define rinormV1(id, x) rinorm(id, x, 1.0)

// FIXME: need to use same scheme here
#define rnormV(x,y) rxnormV(x,y)
#define rnormV1(id, x) rxnormV(id, x, 1.0)

#undef rcauchy
#define rcauchy(x, y) rxcauchy(x,y)
#define rxcauchy1(x) rxcauchy(x, 1.0)
#define ricauchy1(id, x) ricauchy(id, x, 1.0)
#undef rchisq
#define rchisq(x) rxchisq(x)
#undef rexp
#define rexp(x) rxexp(x)
#undef rgamma
#define rgamma(x,y) rxgamma(x,y)
#define rgamma1(x) rxgamma(x,1.0)
#define rxgamma1(x) rxgamma(x,1.0)
#define rigamma1(id, x) rigamma(id, x,1.0)
#undef rgeom
#define rgeom(x) rxgeom(x)
#undef rpois
#define rpois(x) rxpois(x)
#undef runif
#define runif(x,y) rxunif(x,y)
#define runif1(x) rxunif(x,1.0)
#define rxunif1(x) rxunif(x,1.0)
#define riunif1(id, x) riunif(id, x,1.0)
#undef rweibull
#define rweibull(x,y) rxweibull(x,y)
#define rlnorm(x,y) rxlnorm(x,y)
#define rxlnorm1(x) rxlnorm( x, 1.0)
#define rxweibull1(x) rxweibull( x, 1.0)
#define riweibull1(id, x) riweibull( id, x, 1.0)
#define rweibull1(x) rxweibull( x, 1.0)
#define __llikSav _ind->llikSave
#define __llikSavX(i) _ind->llikSave + (int)(i)*rxLlikSaveSize
#define llikNorm(x, mu, sd) _llikNorm(__llikSav, x, mu, sd)
#define llikNormDmean(x, mu, sd) _llikNormDmean(__llikSav, x, mu, sd)
#define llikNormDsd(x, mu, sd) _llikNormDsd(__llikSav, x, mu, sd)
#define llikPois(x, l) _llikPois(__llikSav, x, l)
#define llikPoisDlambda(x, l) _llikPoisDlambda(__llikSav, x, l)
#define llikBinom(x, size, prob) _llikBinom(__llikSav, x, size, prob)
#define llikBinomDprob(x, size, prob) _llikBinomDprob(__llikSav, x, size, prob)
#define llikNbinom(x, size, prob) _llikNbinom(__llikSav, x, size, prob)
#define llikNbinomDprob(x, size, prob) _llikNbinomDprob(__llikSav, x, size, prob)
#define llikNbinomMu(x, size, mu) _llikNbinomMu(__llikSav, x, size, mu)
#define llikNbinomMuDmu(x, size, mu) _llikNbinomMuDmu(__llikSav, x, size, mu)
#define llikBeta(x, shape1, shape2) _llikBeta(__llikSav, x, shape1, shape2)
#define llikBetaDshape1(x, shape1, shape2) _llikBetaDshape1(__llikSav, x, shape1, shape2)
#define llikBetaDshape2(x, shape1, shape2) _llikBetaDshape2(__llikSav, x, shape1, shape2)
#define llikT(x, nu, mean, sd) _llikT(__llikSav, x, nu, mean, sd)
#define llikTDdf(x, nu, mean, sd) _llikTDdf(__llikSav, x, nu, mean, sd)
#define llikTDsd(x, nu, mean, sd) _llikTDsd(__llikSav, x, nu, mean, sd)
#define llikTDmean(x, nu, mean, sd) _llikTDmean(__llikSav, x, nu, mean, sd)
#define llikChisq(x, nu) _llikChisq(__llikSav, x, nu)
#define llikChisqDdf(x, nu) _llikChisqDdf(__llikSav, x, nu)
#define llikExp(x, rate) _llikExp(__llikSav, x, rate)
#define llikExpDrate(x, rate) _llikExpDrate(__llikSav, x, rate)
#define llikF(x, df1, df2) _llikF(__llikSav, x, df1, df2)
#define llikFDdf1(x, df1, df2) _llikFDdf1(__llikSav, x, df1, df2)
#define llikFDdf2(x, df1, df2) _llikFDdf2(__llikSav, x, df1, df2)
#define llikGeom(x, p) _llikGeom(__llikSav, x, p)
#define llikGeomDprob(x, p) _llikGeomDp(__llikSav, x, p)
#define llikUnif(x, alpha, beta) _llikUnif(__llikSav, x, alpha, beta)
#define llikUnifDalpha(x, alpha, beta) _llikUnifDalpha(__llikSav, x, alpha, beta)
#define llikUnifDbeta(x, alpha, beta) _llikUnifDbeta(__llikSav, x, alpha, beta)
#define llikWeibull(x, shape, scale) _llikWeibull(__llikSav, x, shape, scale)
#define llikWeibullDshape(x, shape, scale) _llikWeibullDshape(__llikSav, x, shape, scale)
#define llikWeibullDscale(x, shape, scale) _llikWeibullDscale(__llikSav, x, shape, scale)
#define llikGamma(x, shape, rate) _llikGamma(__llikSav, x, shape, rate)
#define llikGammaDshape(x, shape, rate) _llikGammaDshape(__llikSav, x, shape, rate)
#define llikGammaDrate(x, shape, rate) _llikGammaDrate(__llikSav, x, shape, rate)
#define llikCauchy(x, location, scale) _llikCauchy(__llikSav, x, location, scale)
#define llikCauchyDlocation(x, location, scale) _llikCauchyDlocation(__llikSav, x, location, scale)
#define llikCauchyDscale(x, location, scale) _llikCauchyDscale(__llikSav, x, location, scale)
#define llikXNorm(i, x, mu, sd) _llikNorm(__llikSavX(i), x, mu, sd)
#define llikXNormDmean(i, x, mu, sd) _llikNormDmean(__llikSavX(i), x, mu, sd)
#define llikXNormDsd(i, x, mu, sd) _llikNormDsd(__llikSavX(i), x, mu, sd)
#define llikXPois(i, x, l) _llikPois(__llikSavX(i), x, l)
#define llikXPoisDlambda(i, x, l) _llikPoisDlambda(__llikSavX(i), x, l)
#define llikXBinom(i, x, size, prob) _llikBinom(__llikSavX(i), x, size, prob)
#define llikXBinomDprob(i, x, size, prob) _llikBinomDprob(__llikSavX(i), x, size, prob)
#define llikXNbinom(i, x, size, prob) _llikNbinom(__llikSavX(i), x, size, prob)
#define llikXNbinomDprob(i, x, size, prob) _llikNbinomDprob(__llikSavX(i), x, size, prob)
#define llikXNbinomMu(i, x, size, mu) _llikNbinomMu(__llikSavX(i), x, size, mu)
#define llikXNbinomMuDmu(i, x, size, mu) _llikNbinomMuDmu(__llikSavX(i), x, size, mu)
#define llikXBeta(i, x, shape1, shape2) _llikBeta(__llikSavX(i), x, shape1, shape2)
#define llikXBetaDshape1(i, x, shape1, shape2) _llikBetaDshape1(__llikSavX(i), x, shape1, shape2)
#define llikXBetaDshape2(i, x, shape1, shape2) _llikBetaDshape2(__llikSavX(i), x, shape1, shape2)
#define llikXT(i, x, nu, mean, sd) _llikT(__llikSavX(i), x, nu, mean, sd)
#define llikXTDdf(i, x, nu, mean, sd) _llikTDdf(__llikSavX(i), x, nu, mean, sd)
#define llikXTDsd(i, x, nu, mean, sd) _llikTDsd(__llikSavX(i), x, nu, mean, sd)
#define llikXTDmean(i, x, nu, mean, sd) _llikTDmean(__llikSavX(i), x, nu, mean, sd)
#define llikXChisq(i, x, nu) _llikChisq(__llikSavX(i), x, nu)
#define llikXChisqDdf(i, x, nu) _llikChisqDdf(__llikSavX(i), x, nu)
#define llikXExp(i, x, rate) _llikExp(__llikSavX(i), x, rate)
#define llikXExpDrate(i, x, rate) _llikExpDrate(__llikSavX(i), x, rate)
#define llikXF(i, x, df1, df2) _llikF(__llikSavX(i), x, df1, df2)
#define llikXFDdf1(i, x, df1, df2) _llikFDdf1(__llikSavX(i), x, df1, df2)
#define llikXFDdf2(i, x, df1, df2) _llikFDdf2(__llikSavX(i), x, df1, df2)
#define llikXGeom(i, x, p) _llikGeom(__llikSavX(i), x, p)
#define llikXGeomDprob(i, x, p) _llikGeomDp(__llikSavX(i), x, p)
#define llikXUnif(i, x, alpha, beta) _llikUnif(__llikSavX(i), x, alpha, beta)
#define llikXUnifDalpha(i, x, alpha, beta) _llikUnifDalpha(__llikSavX(i), x, alpha, beta)
#define llikXUnifDbeta(i, x, alpha, beta) _llikUnifDbeta(__llikSavX(i), x, alpha, beta)
#define llikXWeibull(i, x, shape, scale) _llikWeibull(__llikSavX(i), x, shape, scale)
#define llikXWeibullDshape(i, x, shape, scale) _llikWeibullDshape(__llikSavX(i), x, shape, scale)
#define llikXWeibullDscale(i, x, shape, scale) _llikWeibullDscale(__llikSavX(i), x, shape, scale)
#define llikXGamma(i, x, shape, rate) _llikGamma(__llikSavX(i), x, shape, rate)
#define llikXGammaDshape(i, x, shape, rate) _llikGammaDshape(__llikSavX(i), x, shape, rate)
#define llikXGammaDrate(i, x, shape, rate) _llikGammaDrate(__llikSavX(i), x, shape, rate)
#define llikXCauchy(i, x, location, scale) _llikCauchy(__llikSavX(i), x, location, scale)
#define llikXCauchyDlocation(i, x, location, scale) _llikCauchyDlocation(__llikSavX(i), x, location, scale)
#define llikXCauchyDscale(i, x, location, scale) _llikCauchyDscale(__llikSavX(i), x, location, scale)

#define _pnorm1(x) pnorm(x, 0.0, 1.0, 1, 0)
#define _pnorm2(x, mu) pnorm(x, mu, 1.0, 1, 0)
#define _pnorm3(x, mu, sd) pnorm(x, mu, sd, 1, 0)
#define _qnorm1(x) qnorm(x, 0.0, 1.0, 1, 0)
#define _qnorm2(x, mu) qnorm(x, mu, 1.0, 1, 0)
#define _qnorm3(x, mu, sd) qnorm(x, mu, sd, 1, 0)
#define _dnorm1(x) dnorm(x, 0.0, 1.0, 0)
#define _dnorm2(x, mu) dnorm(x, mu, 1.0, 0)
#define _dnorm3(x, mu, sd) dnorm(x, mu, sd, 0)
#define norminv(x) qnorm(x, 0.0, 1.0, 1, 0)
#define probitt(x) qnorm(x, 0.0, 1.0, 1, 0)
#define _logit1(x) logit(x, 0.0, 1.0)

#define _probit1(x) probit(x, 0.0, 1.0)
#define _probit2(x, y) probit(x, y, 1.0)

#define _probitInv1(x) probitInv(x, 0.0, 1.0)
#define _probitInv2(x, y) probitInv(x, y, 1.0)

#define _logit2(x, y) logit(x, y, 1.0)
#define _expit1(x) expit(x, 0.0, 1.0)
#define _expit2(x, y) expit(x, y, 1.0)
#define _invLogit1(x) expit(x, 0.0, 1.0)
#define _invLogit2(x, y) expit(x, y, 1.0)
#define _logitInv1(x) expit(x, 0.0, 1.0)
#define _logitInv2(x, y) expit(x, y, 1.0)
#define _podo0() (_ind->curDose)
#define _podo00() (ISNA(_ind->curDose) ? 0 : _ind->curDose)
#define _podo1(x) (_ind->curDoseS[x])
#define _podo01(x) (ISNA(_ind->curDoseS[x]) ? 0 : _ind->curDoseS[x])

#define _dose0() (_ind->curDose)
#define _dose1(x) (_ind->curDoseS[x])
#define _dose00() (ISNA(_ind->curDose) ? 0 : _ind->curDose)
#define _dose01(x) (ISNA(_ind->curDoseS[x]) ? 0 : _ind->curDoseS[x])
#define _tad0() (t-_ind->tlast)
#define _tad1(x) (t-_ind->tlastS[x])
#define _tad00() (ISNA(_ind->tlast)? 0 : (t- _ind->tlast))
#define _tad01(x) (ISNA(_ind->tlastS[x]) ? 0 : (t- _ind->tlastS[x]))
#define _tafd0()  (t-_ind->tfirst)
#define _tafd00()  (ISNA(_ind->tfirst) ? 0 : (t- _ind->tfirst))
#define _tafd1(x) (t-_ind->tfirstS[x])
#define _tafd01(x) (ISNA(_ind->tfirstS[x]) ? 0 : (t- _ind->tfirstS[x]))
// d(tad0(x))/dt, d(tafd0(x))/dt: 1 once a dose landed, 0 before (event sensitivities)
#define _tadOn0() (ISNA(_ind->tlast) ? 0.0 : 1.0)
#define _tadOn1(x) (ISNA(_ind->tlastS[x]) ? 0.0 : 1.0)
#define _tafdOn0() (ISNA(_ind->tfirst) ? 0.0 : 1.0)
#define _tafdOn1(x) (ISNA(_ind->tfirstS[x]) ? 0.0 : 1.0)
#define _tlast0() _ind->tlast
#define _tlast1(x) _ind->tlastS[x]
#define _tlast00() (ISNA(_ind->tlast) ? 0 : _ind->tlast)
#define _tlast01(x) (ISNA(_ind->tlastS[x]) ? 0 : _ind->tlastS[x])
// dose-time sensitivity slot i of tlast()/tfirst() (rxode2parseHandleEvid.h)
#define _rxTlS(i) (_ind->esTlUsed = 1, (_ind->esTlS != NULL && (i) < _ind->esTlSCap) ? _ind->esTlS[i] : 0.0)
// the same slot read by an alag() derivative, which marks esTlUsed itself
// (.rxEventSensMarkHist())
#define _rxTlSL(i) ((_ind->esTlS != NULL && (i) < _ind->esTlSCap) ? _ind->esTlS[i] : 0.0)
#define _tfirst0()  _ind->tfirst
#define _tfirst00()  (ISNA(_ind->tfirst) ? 0 : _ind->tfirst)
#define _tfirst1(x) _ind->tfirstS[x]
#define _tfirst01(x) (ISNA(_ind->tfirstS[x]) ? 0 : _ind->tfirstS[x])
#define rxAlagLin(x) x
#define rxAlag1Lin(x) x
#define rxFLin(x) x
#define rxF1Lin(x) x
#define rxRateLin(x) x
#define rxRate1Lin(x) x
#define rxDurLin(x) x
#define rxDur1Lin(x) x
#undef rf
#define rf(x, y) rxf(x, y)
// int compareFactorVal(int val, const char *valStr, const char *cmpValue)
// equality_str2 : identifier_r ('!=' | '==' ) string;
#define cmt CMT
// one cap
#define Cmt CMT
#define cMt CMT
#define cmT CMT
// two cap
#define CMt CMT
#define CmT CMT
#define cMT CMT
#define _cmp2(val, valStr, type, cmpStr) (type ? _compareFactorVal(val, valStr, cmpStr) : !_compareFactorVal(val, valStr, cmpStr))
#define _cmp2d(val, valStr, type, cmpInt) (type ? _compareFactorInt(val, valStr, cmpInt) : !_compareFactorInt(val, valStr, cmpInt))
// equality_str1 : string ('!=' | '==' ) identifier_r; //type=1 is equal, type=0 not equal
#define _cmp1(cmpStr, type, val, valStr) (type ? _compareFactorVal(val, valStr, cmpStr) : !_compareFactorVal(val, valStr, cmpStr))
#define _cmp1d(cmpStr, type, val, cmpInt) (type ? _compareFactorInt(val, cmpStr, cmpInt) : !_compareFactorInt(val, cmpStr, cmpInt))

// Types for par pointers.r
typedef int (*rxode2_compareFactorVal_fn)(int val, const char *factor, const char *value);
typedef int (*rxode2_compareFactorInt_fn)(int val, const char *factor, int value);
typedef double (*rxode2_fn) (double x);
typedef double (*rxode2_ifn) (double x);
typedef double (*rxode2_fn2) (double x, double y);
typedef double (*rxode2_fn3) (double x, double y, double z);
typedef double (*rxode2_fn4) (double x, double y, double z, double w);
typedef double (*rxode2_fn5) (double x, double y, double z, double w,
                              double v);
typedef double (*rxode2_fn6) (double x, double y, double z, double w,
                              double v, double u);
typedef double (*rxode2_fn7) (double x, double y, double z, double w,
                              double v, double u, double t);
typedef double (*rxode2_fn8) (double x, double y, double z, double w,
                              double v, double u, double t, double s);
typedef double (*rxode2_fn9) (double x, double y, double z, double w,
                              double v, double u, double t, double s,
                              double r);
typedef double (*rxode2_fn10) (double x, double y, double z, double w,
                               double v, double u, double t, double s,
                               double r, double q);
typedef double (*rxode2_fn3i) (double x, double y, int i);
typedef double (*rxode2_fn2i) (double x, int i);
typedef int (*rxode2_fn0i) (void);
typedef double (*rxode2i_fn) (double x);
typedef double (*rxode2i_ifn) (double x);
typedef double (*rxode2i_fn2) (double x, double y);
typedef double (*rxode2i_fn3i) (double x, double y, int i);
typedef double (*rxode2i_fn2i) (double x, int i);

typedef int (*rxode2i2_fn0i) (int id);
typedef double (*rxode2i2_fn) (int id, double x);
typedef double (*rxode2i2_ifn) (int id, double x);
typedef double (*rxode2i2_fn2) (int id, double x, double y);
typedef double (*rxode2i2_fn3i) (int id, double x, double y, int i);
typedef double (*rxode2i2_fn2i) (int id, double x, int i);

typedef double (*rxode2_vec) (int val, rx_solve *rx, unsigned int id);
typedef double (*rxode2_val) (rx_solve *rx, unsigned int id);
typedef void (*rxode2_assign_ptr)(SEXP);
typedef void (*rxode2_ode_solver_old_c)(int *neq,double *theta,double *time,int *evid,int *ntime,double *inits,double *dose,double *ret,double *atol,double *rtol,int *stiff,int *transit_abs,int *nlhs,double *lhs,int *rc);

typedef void (*_rxRmModelLibType)(const char *inp);
typedef SEXP (*_rxGetModelLibType)(const char *s);
typedef  SEXP (*_rx_asgn) (SEXP objectSEXP);
typedef int(*_rxIsCurrentC_type)(SEXP);
typedef double(*_rxSumType)(double *, int, double *, int, int);
typedef double(*_udf_type)(const char *fun, int, const double *);

typedef void(*_simfun)(void);
typedef void(*_simfunI)(int);

typedef double(*_rxProdType)(double*, double*, int, int);

typedef double (*linCmtA_p) (rx_solve *rx, int id,
                             double _t,
                             int linCmt, int ncmt,
                             int oral0, int which,
                             int trans,
                             double p1, double v1,
                             double p2, double p3,
                             double p4, double p5,
                             // Oral parameters
                             double ka);

typedef double (*linCmtB_p) (rx_solve *rx, int id,
                             double _t, int linCmt,
                             int ncmt, int oral0,
                             int which1, int which2,
                             int trans,
                             double p1, double v1,
                             double p2, double p3,
                             double p4, double p5,
                             double ka);

/* A model call linCmtB(...) goes through _rxLcBsw (codegen.c defines the model's linCmtB name
   as a macro over it).  The second-order reads which1 = -20 (amount Hessian, which2 =
   row*49 + k*7 + l) and -21 (concentration Hessian, which2 = k*7 + l) are served from the block
   rxode2lincmt keeps for the individual's record: its first member (hessBlk, see linCmt.cpp)
   points at the record's m amount Hessians (n*n each) then the concentration Hessian, so a
   read is two loads.  The offset is compile-time arithmetic (shape and which2 are literals);
   NA where the read has no entry, as the call form answers.  *inl (rxLcInlinePtr) is 0 when
   the loaded rxode2lincmt has no such block: then the read is a call as well. */
static inline __attribute__((always_inline)) int _rxLcBswOff(int ncmt, int oral0, int which1, int which2) {
  const int m = ncmt + oral0, n = 2*ncmt + oral0;
  const int k = (which2 % 49) / 7, l = which2 % 7;
  if (which1 == -20) return (which2 >= 0 && which2 / 49 < m && k < n && l < n) ? (which2 / 49)*n*n + k + l*n : -1;
  return (which2 >= 0 && which2 < 49 && k < n && l < n) ? m*n*n + k + l*n : -1;
}
static inline __attribute__((always_inline)) double _rxLcBsw(const int *inl, linCmtB_p fn, rx_solve *rx, int id,
    double _t, int linCmt, int ncmt, int oral0, int which1, int which2, int trans,
    double p1, double v1, double p2, double p3, double p4, double p5, double ka) {
  if ((which1 == -20 || which1 == -21) && *inl) {
    const int off = _rxLcBswOff(ncmt, oral0, which1, which2);
    if (off < 0) return NA_REAL;
    const double *const *h = (const double *const *)rx->subjects[id].linCmtBind;
    return h == NULL ? NA_REAL : (*h)[off];
  }
  return fn(rx, id, _t, linCmt, ncmt, oral0, which1, which2, trans, p1, v1, p2, p3, p4, p5, ka);
}

typedef void (*_update_par_ptr_p)(double t, unsigned int id, rx_solve *rx, int idx);
// covariates only at the parameter positions p < nrd with rd[p] != 0
typedef void (*_update_par_ptr_rd_p)(double t, unsigned int id, rx_solve *rx, int idx,
                                     const unsigned char *rd, int nrd);
// record time PK-type statements read under nocb (rxode2#1429)
typedef double (*_rxPkTime_p)(double t, unsigned int id, rx_solve *rx);
// time f()/rate()/dur() read with nonmem = TRUE (rxode2#1583)
typedef double (*_rxDoseTime_p)(double t, unsigned int id, rx_solve *rx);
// time alag() reads with nonmem = TRUE (rxode2#1583)
typedef double (*_rxLagTime_p)(double t, unsigned int id, rx_solve *rx);

/* dydt forcing hook: generated model calls this at the end of its RHS (dydt) so a
   plugin can add forcing to state derivatives (e.g. b_j for NN-weight variational
   states).  neq[0]=nstate, neq[1]=cSub; y=states, dydt=DADT array to add into. */
typedef void (*_rxDydtForce_t)(int *neq, double t, double *y, double *dydt);
/* the number of registered hooks, read by a model at the end of every dydt (rxDydtForceNPtr) */
typedef const int *_rxConstIntP;
typedef _rxConstIntP (*_rxDydtForceNPtr_t)(void);
/* whether second-order linCmtB() reads may be served without a call (_rxLcBsw) */
typedef _rxConstIntP (*_rxLcInlinePtr_t)(void);

typedef double (*_getParCov_p)(unsigned int id, rx_solve *rx, int parNo, int idx);
typedef double (*_rxCovSlopeP_p)(double tt, unsigned int id, rx_solve *rx, int idxIn, int p, int order);
typedef void (*_rxEsFAtRec_p)(unsigned int id, rx_solve *rx, int raw);
typedef double (*_rxUpdateAtLag_p)(unsigned int id, rx_solve *rx, int idxIn);

typedef rx_solve *(*_getRxSolve_t)(void);

typedef double (*rxode2i_rxbinom) (int n, double prob);
typedef double (*rxode2i2_ribinom) (int id, int n, double prob);
typedef double (*rxode2_rxbinom) (int n, double prob);


typedef double (*rxode2_llikNormFun) (double *in, double x, double mean, double sd);
typedef double (*rxode2_llikPoisFun) (double *in, double x, double lambda);
typedef double (*rxode2_llikBinomFun) (double *in, double x, double size, double prob);
typedef double (*rxode2_llikBetaFun) (double *in, double x, double shape1, double shape2);
typedef double (*rxode2_llikTFun) (double *in, double x, double df, double mean, double sd);

typedef double (*rxode2_llikChisqFun) (double *in, double x, double df);
typedef double (*rxode2_llikExpFun) (double *in, double x, double rate);
typedef double (*rxode2_llikFFun) (double *in, double x, double df1, double df2);
typedef double (*rxode2_llikGeomFun) (double *in, double x, double p);
typedef double (*rxode2_llikUnifFun) (double *in, double x, double alpha, double beta);
typedef double (*rxode2_llikWeibullFun) (double *in, double x, double shape, double scale);
typedef double (*rxode2_llikGammaFun) (double *in, double x, double shape, double rate);
typedef double (*rxode2_llikCauchyFun) (double *in, double x, double location, double scale);

typedef void (*_setThreadInd_t) (int);
typedef int  (*_rxPushDose_t)(rx_solving_options_ind *, double,
                               double, int, double, int,
                               double, double, int, int, int);
// time-to-event helper: what 0 = sim, 1 = H0, 2 = tteTime, 3 = tteCount
typedef double (*_rxTte_t)(int, double, int, int, int, double);
// truncated draws: call site (-1 for an independent draw), df (0 normal, 1
// Cauchy), mean, sd, lower, upper and phi; _riTmv is the draw of a subject,
// without phi
typedef double (*_riTmv_t)(int, double, double, double, double, double);
#define _riTnorm(id, m, s, l, u) _riTmv(id, 0.0, m, s, l, u)
#define _riTt(id, df, m, s, l, u) _riTmv(id, df, m, s, l, u)
#define _riTcauchy(id, m, s, l, u) _riTmv(id, 1.0, m, s, l, u)
typedef double (*_rxTmv_t)(int, double, double, double, double, double, double);
#define _rxTnorm(m, s, l, u) _rxTmv(-1, 0.0, m, s, l, u, 0.0)
#define _rxTt(df, m, s, l, u) _rxTmv(-1, df, m, s, l, u, 0.0)
#define _rxTcauchy(m, s, l, u) _rxTmv(-1, 1.0, m, s, l, u, 0.0)
#define _rxTnormAr(k, m, s, l, u, p) _rxTmv(k, 0.0, m, s, l, u, p)
#define _rxTtAr(k, df, m, s, l, u, p) _rxTmv(k, df, m, s, l, u, p)
// threshold crossing: what 0 = crossTime, 1 = crossValue, 2 = crossDot,
// 3 = crossBefore, plus 16 * the frozen-state group; k the call site
typedef double (*_rxCross_t)(int, double, int, int, double, double);
#define _rxCross1(cSub, t, what, k, g) _rxCross(cSub, t, what, k, g, 0.0)
#define _rxCross3(cSub, t, what, k, g, dir, m) _rxCross(cSub, t, (what) + 16 * (int)(m), k, g, dir)
#define _rxCross4(cSub, t, what, k, g, dir, m, gw) ((void)(gw), _rxCross3(cSub, t, what, k, g, dir, m))
typedef void (*rxode2_assignFuns2_t)(rx_solve, rx_solving_options, t_F, t_LAG, t_RATE, t_DUR,t_calc_mtime, t_ME, t_IndF, t_getTime, t_locateTimeIndex, t_handle_evidL,t_getDur);

#endif // __rxode2_model_shared_H__
