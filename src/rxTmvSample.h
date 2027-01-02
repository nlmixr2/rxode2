// Sampling of the truncated draws of src/rxTmv.cpp, without the R API besides
// (pure) Rmath, so it may run on any thread
#ifndef __RXTMVSAMPLE_H__
#define __RXTMVSAMPLE_H__

#include <RcppArmadillo.h>
#include <threefry.h>
#include <boost/random/student_t_distribution.hpp>
#include <boost/random/normal_distribution.hpp>
#include "rxtrunc.h"

// What a record drawn given the ones before it needs of its block
struct rxTmvLast {
  bool has = false;
  double df = 0.0;
  double e = 0.0; // last residual
  double q = 0.0; // sum of the squared standardized innovations
  int k = 0;      // and their number
};

struct rxTmvRec {
  int site;
  double df, mean, sd, lower, upper, phi;
  rxTmvLast last;
  int idx; // record of the subject
};

// The same draw, so a joint draw made for one is valid for the other
static inline bool rxTmvSame(const rxTmvRec &a, const rxTmvRec &b) {
  return a.df == b.df && a.mean == b.mean && a.sd == b.sd && a.lower == b.lower &&
    a.upper == b.upper && a.phi == b.phi;
}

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

// Joins r to the block before it, or starts one.  A block has one df
static void rxTmvLink(rxTmvRec &r, rxTmvLast &last) {
  if (!last.has) r.phi = 0.0;
  if (r.phi == 0.0) {
    last = rxTmvLast();
    last.has = true;
    last.df = r.df;
  }
  r.df = last.df;
}

// A record given the ones before it.  For the t, their squared innovations
// change the scale and add to the df
static double rxTmvOne(const rxTmvRec &r, const rxTmvLast &last, sitmo::threefry &eng) {
  double m = r.mean + r.phi*last.e;
  double s = r.sd*sqrt(1.0 - r.phi*r.phi), df = r.df;
  if (!(s > 0.0)) return m;
  if (df > 0.0) {
    s *= sqrt((df + last.q)/(df + last.k));
    df += last.k;
  }
  return m + s*rxTmvStd(df, (r.lower - m)/s, (r.upper - m)/s, eng);
}

static void rxTmvNext(const rxTmvRec &r, double x, rxTmvLast &last) {
  double s = r.sd*sqrt(1.0 - r.phi*r.phi), e = x - r.mean;
  if (s > 0.0) {
    double z = (e - r.phi*last.e)/s;
    last.q += z*z;
    last.k++;
  }
  last.e = e;
}

// NaN bounds do not bound; false when nothing can be drawn
static bool rxTmvCheck(rxTmvRec &r) {
  if (ISNAN(r.lower)) r.lower = R_NegInf;
  if (ISNAN(r.upper)) r.upper = R_PosInf;
  return R_FINITE(r.mean) && R_FINITE(r.sd) && r.sd >= 0.0 && fabs(r.phi) < 1.0 &&
    r.lower < r.upper && r.df >= 0.0;
}

// Covariance (scale matrix for the t) of the residuals of rec[ix]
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

// Records of rec[ix] to draw.  One with sd = 0 follows from the residual before
// it, so it needs no draw (and would make the covariance singular)
static std::vector<arma::uword> rxTmvDrawn(const std::vector<rxTmvRec> &rec,
                                           const std::vector<size_t> &ix) {
  std::vector<arma::uword> keep;
  for (size_t i = 0; i < ix.size(); ++i) {
    if (rec[ix[i]].sd > 0.0) keep.push_back(i);
  }
  return keep;
}

// Joint draw of the records `keep` of the block rec[ix] into val[ix], the others
// computed from it.  false on failure
static bool rxTmvJoint(const std::vector<rxTmvRec> &rec, const std::vector<size_t> &ix,
                       const std::vector<arma::uword> &keep, std::vector<double> &val,
                       sitmo::threefry &eng) {
  arma::mat S = rxTmvCov(rec, ix);
  int d = keep.size();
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
  double df = rec[ix[0]].df;
  bool ok = df > 0.0 ? rxRmvtOne(A, arma::vec(d, arma::fill::zeros), Sk, l, u, df, eng) :
    rxRmvnOne(A, Sk, l, u, eng);
  if (!ok || !A.is_finite()) return false;
  for (int i = 0; i < d; ++i) {
    val[ix[keep[i]]] = rec[ix[keep[i]]].mean + sd[i]*A[i];
  }
  double e = 0.0;
  for (size_t i : ix) {
    const rxTmvRec &r = rec[i];
    if (!(r.sd > 0.0)) val[i] = r.mean + r.phi*e;
    e = val[i] - r.mean;
  }
  return true;
}

// Draw of the block rec[ix] into val[ix], each record given the last
static void rxTmvSeq(const std::vector<rxTmvRec> &rec, const std::vector<size_t> &ix,
                     std::vector<double> &val, sitmo::threefry &eng) {
  rxTmvLast last;
  for (size_t i : ix) {
    val[i] = rxTmvOne(rec[i], last, eng);
    rxTmvNext(rec[i], val[i], last);
  }
}

#endif // __RXTMVSAMPLE_H__
