// Sampling of the truncated draws of src/rxTmv.cpp, without the R API besides
// (pure) Rmath, so it may run on any thread
#ifndef __RXTMVSAMPLE_H__
#define __RXTMVSAMPLE_H__

#include <RcppArmadillo.h>
#include <threefry.h>
#include <boost/random/student_t_distribution.hpp>
#include <boost/random/normal_distribution.hpp>
#include "rxtrunc.h"

struct rxTmvRec {
  int site;
  double df, mean, sd, lower, upper, phi;
  double e; // previous residual of the site, for a draw made record by record
};

static inline double rxTmvUnif(sitmo::threefry &eng) {
  std::uniform_real_distribution<double> unif(0.0, 1.0);
  return unif(eng);
}

// Quantile of the t on [l, u] by the tail nearer to it: the sampler of
// rxRmvt() needs df >= 1
static double rxTmvQt(double df, double l, double u, sitmo::threefry &eng) {
  bool flip = l > 0.0;
  if (flip) {
    double tmp = l;
    l = -u;
    u = -tmp;
  }
  double pu = R::pt(u, df, 1, 1);
  double r = exp(R::pt(l, df, 1, 1) - pu);
  double x = R::qt(pu + log(r + (1.0 - r)*rxTmvUnif(eng)), df, 1, 1);
  x = std::min(std::max(x, l), u);
  return flip ? -x : x;
}

// One standardized draw on [l, u]; df = 0 is the normal
static double rxTmvStd(double df, double l, double u, sitmo::threefry &eng) {
  bool bounded = R_FINITE(l) || R_FINITE(u);
  if (df == 0.0) {
    if (bounded) return trandn(l, u, eng, 0.4, 2.05);
    boost::random::normal_distribution<double> d(0.0, 1.0);
    return d(eng);
  }
  if (!bounded) {
    boost::random::student_t_distribution<double> d(df);
    return d(eng);
  }
  double x = NA_REAL, one = 1.0;
  if (df >= 1.0) {
    arma::mat A(&x, 1, 1, false, true);
    if (rxRmvtOne(A, arma::vec(1, arma::fill::zeros), arma::mat(&one, 1, 1),
                  arma::vec(&l, 1), arma::vec(&u, 1), df, eng) && R_FINITE(x)) return x;
  }
  return rxTmvQt(df, l, u, eng);
}

// A record given the residual before it
static double rxTmvOne(const rxTmvRec &r, double ePrev, sitmo::threefry &eng) {
  double m = r.mean + r.phi*ePrev;
  double s = r.sd*sqrt(1.0 - r.phi*r.phi);
  if (!(s > 0.0)) return m;
  return m + s*rxTmvStd(r.df, (r.lower - m)/s, (r.upper - m)/s, eng);
}

// NaN bounds do not bound; false when nothing can be drawn
static bool rxTmvCheck(rxTmvRec &r) {
  if (ISNAN(r.lower)) r.lower = R_NegInf;
  if (ISNAN(r.upper)) r.upper = R_PosInf;
  return R_FINITE(r.mean) && R_FINITE(r.sd) && r.sd >= 0.0 && fabs(r.phi) < 1.0 &&
    r.lower < r.upper && r.df >= 0.0;
}

// Covariance of the residuals of rec[ix]
static arma::mat rxTmvCov(const std::vector<rxTmvRec> &rec, const std::vector<size_t> &ix) {
  int d = ix.size();
  arma::mat S(d, d, arma::fill::zeros);
  for (int i = 0; i < d; ++i) {
    const rxTmvRec &r = rec[ix[i]];
    for (int j = 0; j < i; ++j) {
      S.at(i, j) = S.at(j, i) = r.phi*S.at(i - 1, j);
    }
    S.at(i, i) = r.sd*r.sd*(1.0 - r.phi*r.phi);
    if (i > 0) S.at(i, i) += r.phi*r.phi*S.at(i - 1, i - 1);
  }
  return S;
}

// Joint draw of the block rec[ix] into val[ix]; a record without variance is its
// mean.  false on failure
static bool rxTmvJoint(const std::vector<rxTmvRec> &rec, const std::vector<size_t> &ix,
                       std::vector<double> &val, sitmo::threefry &eng) {
  arma::mat S = rxTmvCov(rec, ix);
  std::vector<arma::uword> keep;
  for (size_t i = 0; i < ix.size(); ++i) {
    if (S.at(i, i) > 0.0) {
      keep.push_back(i);
    } else {
      val[ix[i]] = rec[ix[i]].mean;
    }
  }
  int d = keep.size();
  if (d == 0) return true;
  arma::uvec k(keep);
  arma::mat Sk = S.submat(k, k);
  arma::vec sd = sqrt(Sk.diag());
  Sk /= sd*sd.t(); // the correlation, so records on other scales do not matter
  arma::vec l(d), u(d);
  for (int i = 0; i < d; ++i) {
    const rxTmvRec &r = rec[ix[keep[i]]];
    l[i] = (r.lower - r.mean)/sd[i];
    u[i] = (r.upper - r.mean)/sd[i];
  }
  arma::mat A(1, d);
  if (!rxRmvnOne(A, Sk, l, u, eng) || !A.is_finite()) return false;
  for (int i = 0; i < d; ++i) {
    val[ix[keep[i]]] = rec[ix[keep[i]]].mean + sd[i]*A[i];
  }
  return true;
}

// Draw of the block rec[ix] into val[ix], each record given the last
static void rxTmvSeq(const std::vector<rxTmvRec> &rec, const std::vector<size_t> &ix,
                     std::vector<double> &val, sitmo::threefry &eng) {
  double e = 0.0;
  for (size_t i : ix) {
    val[i] = rxTmvOne(rec[i], e, eng);
    e = val[i] - rec[i].mean;
  }
}

#endif // __RXTMVSAMPLE_H__
