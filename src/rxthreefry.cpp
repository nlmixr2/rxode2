#define USE_FC_LEN_T
//#undef NDEBUG
#define STRICT_R_HEADERS
#define min2( a , b )  ( (a) < (b) ? (a) : (b) )
#include <limits>
#include <RcppArmadillo.h>
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parse.h"
#include <threefry.h>
#include <R.h>
#include "checkmate.h"
#include "rxomp.h"
/* replace pkg as appropriate */
#define _(String) (String)
using namespace Rcpp;
using namespace arma;
#include "../inst/include/rxode2_as.h"
#include "threefry.h"
#include "../inst/include/rxode2random_fillVec.h"
#include "../inst/include/rxMemAlloc.h"

#include <boost/random/normal_distribution.hpp>
#include <boost/random/uniform_real_distribution.hpp>
#include <boost/random/negative_binomial_distribution.hpp>
#include <boost/random/binomial_distribution.hpp>
#include <boost/random/cauchy_distribution.hpp>
#include <boost/random/chi_squared_distribution.hpp>
#include <boost/random/exponential_distribution.hpp>
#include <boost/random/fisher_f_distribution.hpp>
#include <boost/random/gamma_distribution.hpp>
#include <boost/random/lognormal_distribution.hpp>
#include <boost/random/geometric_distribution.hpp>
#include <boost/random/poisson_distribution.hpp>
#include <boost/random/student_t_distribution.hpp>
#include <boost/random/weibull_distribution.hpp>

#include "rxnbinom.h"
#include "rxtrunc.h"
#include "rxDrawTape.h"

extern "C" {
  extern rx_solve rx_global;
  extern rx_solving_options op_global;
  extern rx_solving_options_ind *inds_thread;
}

extern "C" uint32_t getRxSeed1(int ncores);
extern "C" void setSeedEng1(uint32_t seed);
extern "C" void setRxSeedFinal(uint32_t seed);

arma::vec getLowerVec(int type, rx_solve* rx);
arma::vec getUpperVec(int type, rx_solve* rx);
arma::mat getArmaMat(int type, int csim, rx_solve* rx);

// C accessors into rx_globals (defined in rxData.cpp)
extern "C" {
  double* rxEtaPreGetOrAlloc(int nsolve_neta);
  double* rxGetEtaPre(void);
  void    rxEtaPreDeactivate(void);
  void    rxEtaPreFree(void);
  int     rxGetNOmega(void);
  int     rxIsZeroOmega(void);
}

//[[Rcpp::export]]
SEXP rxRmvn_(NumericMatrix A_, arma::rowvec mu, arma::mat sigma,
             int ncores=1, bool isChol=false) {
  int n = A_.nrow();
  int d = mu.n_elem;
  arma::mat ch;
  if (sigma.is_zero()){
    ch = sigma;
    for (int i = 0; i < d; ++i){
      for (int j = 0; j < n; ++j) {
        A_(j, i) = mu[i];
      }
    }
    return R_NilValue;
  } else {
    if (isChol){
      ch=arma::trimatu(sigma);
    } else {
      ch=arma::trimatu(arma::chol(sigma));
    }
  }

  if (n < 1) stop(_("n should be a positive integer"));
  if (ncores < 1) stop(_("'ncores' has to be greater than one"));
  if (d != (int)sigma.n_cols) stop("length(mu) != ncol(sigma)");
  if (d != (int)sigma.n_rows) stop("length(mu) != ncol(sigma)");
  if (d != (int)A_.ncol()) stop("length(mu) != ncol(A)");

  // Draw serially from one stream so the result does not depend on ncores
  // (#1376); only the transform below runs in parallel.
  {
    arma::mat A(A_.begin(), A_.nrow(), A_.ncol(), false, true);
    sitmo::threefry eng;
    eng.seed(getRxSeed1(1));
    boost::random::normal_distribution<> snorm(0.0, 1.0);
    for (int i = 0; i < n*d; ++i) {
      A[i] = snorm(eng);
    }
  }
#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif
    arma::mat A(A_.begin(), A_.nrow(), A_.ncol(), false, true);
    double acc;
    arma::rowvec work(d);
    if (d == 1){
      double sd = ch(0, 0);
#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
      for (int thread = 0; thread < ncores; ++thread) {
        for (int i = thread; i < n; i+=ncores) {
          A[i] = A[i]*sd+mu(0);
        }
      }
    } else {
#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
      for (int thread = 0; thread < ncores; ++thread) {
        for(int ir = thread; ir < n; ir += ncores) {
          for(int ic = d; ic--;) {
            acc = 0.0;
            for (int ii = 0; ii <= ic; ++ii) {
              acc += A.at(ir,ii) * ch.at(ii,ic);
            }
            work.at(ic) = acc;
          }
          work += mu;
          A(arma::span(ir), arma::span::all) = work;
        }
      }
#ifdef _OPENMP
    }
#endif
  }
  return R_NilValue;
}

void rxRmvn2_(arma::mat& A, arma::rowvec mu, arma::mat sigma,
              int ncores=1, bool isChol=false) {
  int n = A.n_rows;
  int d = mu.n_elem;
  arma::mat ch;
  if (sigma.is_zero()){
    ch = sigma;
  } else {
    if (isChol){
      ch=arma::trimatu(sigma);
    } else {
      ch=arma::trimatu(arma::chol(sigma));
    }
  }

  if (n < 1) stop(_("n should be a positive integer"));
  if (ncores < 1) stop(_("'ncores' has to be greater than one"));
  if (d != (int)sigma.n_cols) stop("length(mu) != ncol(sigma)");
  if (d != (int)sigma.n_rows) stop("length(mu) != ncol(sigma)");
  if (d != (int)A.n_cols) stop("length(mu) != ncol(A)");

  // Serial draw, as in rxRmvn_(), so the result does not depend on ncores
  {
    sitmo::threefry eng;
    eng.seed(getRxSeed1(1));
    boost::random::normal_distribution<> snorm(0.0, 1.0);
    for (int i = 0; i < n*d; ++i) {
      A[i] = snorm(eng);
    }
  }
#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif
    double acc;
    arma::rowvec work(d);
    if (d == 1){
      double sd = ch(0, 0);
#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
      for (int i = 0; i < n; i++){
        A[i] = A[i]*sd+mu(0);
      }
    } else {
#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
      for(int ir = 0; ir < n; ++ir){
        for(int ic = d; ic--;){
          acc = 0.0;
          for (int ii = 0; ii <= ic; ++ii){
            acc += A.at(ir,ii) * ch.at(ii,ic);
          }
          work.at(ic) = acc;
        }
        work += mu;
        A(arma::span(ir), arma::span::all) = work;
      }
    }
#ifdef _OPENMP
  }
#endif
}


// Adapted from https://github.com/cran/TruncatedNormal/blob/7364c5bc3f7c84d00eb4a767807b103b4232b648/R/ntail.R
double ntail(double l, double u, sitmo::threefry& eng){
  // samples a column vector of length=length(l)=length(u)
  // from the standard multivariate normal distribution,
  // truncated over the region [l,u], where l>0 and
  // l and u are column vectors;
  //  uses acceptance-rejection from Rayleigh distr;
  // method due to Marsaglia (1964);
  std::uniform_real_distribution<> unif(0.0, 1.0);
  double c=l*l/2.0;
  double f = expm1(c-u*u/2.0);
  double x =0.0;
  bool accept = true;
  while (accept){
    double tmp = unif(eng);
    x = c - log(1+unif(eng)*f); // sample using Rayleigh
    // Reject
    if (tmp*tmp*x <= c){ // accepted
      accept = false;
    }
  }
  // this Rayleigh transform can be delayed till the end
  return sqrt(2.0*x);
}

double tn(double l, double u, sitmo::threefry& eng, double tol = 2.05){
  // samples a column vector of length=length(l)=length(u)
  // from the standard multivariate normal distribution,
  // truncated over the region [l,u], where -a<l<u<a for some
  // 'a' and l and u are column vectors;
  // uses acceptance rejection and inverse-transform method;
  // tol=2.05 # controls switch between methods
  // # threshold can be tuned for maximum speed for each platform
  // case: abs(u-l)>tol, uses accept-reject from randn
  boost::random::normal_distribution<> rnorm(0.0, 1.0);
  std::uniform_real_distribution<> runif(0.0, 1.0);
  double x=0;
  if (fabs(u - l) > tol){
    x = rnorm(eng);
    while (x < l || x > u){
      x = rnorm(eng);
    }
  } else {
    double pl=R::pnorm(l, 0.0, 1.0, true, false);
    double pu=R::pnorm(u, 0.0, 1.0, true, false);
    x = R::qnorm(pl+(pu-pl)*runif(eng), 0.0, 1.0, true, false);
  }
  return x;
}

double trandn(double l, double u, sitmo::threefry& eng, double a=0.4,
              double tol = 2.05){
  // truncated normal generator
  // * efficient generator of a vector of length(l)=length(u)
  // from the standard multivariate normal distribution,
  // truncated over the region [l,u];
  // infinite values for 'u' and 'l' are accepted;
  // * Remark:
  // If you wish to simulate a random variable
  // 'Z' from the non-standard Gaussian N(m,s^2)
  // conditional on l<Z<u, then first simulate
  // X=trandn((l-m)/s,(u-m)/s) and set Z=m+s*X;
  //
  // Reference:
  // Z. I. Botev (2015),
  // "The Normal Law Under Linear Restrictions:
  //  Simulation and Estimation via Minimax Tilting", submitted to JRSS(B)
  // a=.4; # treshold for switching between methods
  // threshold can be tuned for maximum speed for each Matlab version
  // three cases to consider:
  double x=0;
  if (l > a){
    // case 1: a<l<u
    x = ntail(l, u, eng);
  } else if (u < -a){
    // case 2: l<u<-a
    x = -ntail(-u, -l, eng);
  } else {
    x = tn(l, u, eng, tol);
  }
  return x;
}

double lnNpr(double a,double b) {
  // computes ln(P(a<Z<b))
  // where Z~N(0,1) very accurately for any 'a', 'b'
  if (a > 0){
    double pa = R::pnorm(a, 0.0, 1.0, false, true);
    double pb = R::pnorm(b, 0.0, 1.0, false, true);
    return pa + log1p(-exp(pb-pa));
  }
  // case a < b < 0
  if (b < 0){
    double pa = R::pnorm(a, 0.0, 1.0, true, true);
    double pb = R::pnorm(b, 0.0, 1.0, true, true);
    return pb+log1p(-exp(pa-pb));
  }
  // case a<0<b
  double pa = R::pnorm(a, 0.0, 1.0, true, false);
  double pb = R::pnorm(b, 0.0, 1.0, false, false);
  return log1p(-pa-pb);
}

typedef struct {
  arma::mat Z;
  arma::vec p;
  arma::vec u;
} rx_mvnrnd;

rx_mvnrnd mvnrnd(int n, arma::mat& L, arma::vec& l,
                 arma::vec& u, arma::vec mu,
                 sitmo::threefry& eng,
                 double a=0.4, double tol = 2.05){
  // generates the proposals from the exponentially tilted
  // sequential importance sampling pdf;
  // output:    'logpr', log-likelihood of sample
  //              Z, random sample
  rx_mvnrnd ret;
  int d=l.n_elem; // Initialization
  mu[d-1]=0;
  arma::mat Z(d, n, arma::fill::zeros); // create array for variables
  arma::vec p(n, arma::fill::zeros);
  arma::vec uu(n, arma::fill::zeros);
  std::uniform_real_distribution<> unif(0.0, 1.0);
  for (int k = 0; k < d; ++k){
    //# compute matrix multiplication L*Z
    arma::vec col=trans(L(k,arma::span(0,k)) * Z.rows(0, k));
    //# compute limits of truncation
    arma::vec tl=l[k]-mu[k]-col;
    arma::vec tu=u[k]-mu[k]-col;
    //#simulate N(mu,1) conditional on [tl,tu]
    for (int j = n; j--;){
      Z(k,j) = mu[k] + trandn(tl[j], tu[j], eng, a, tol);
      // # update likelihood ratio
      p[j] += lnNpr(tl[j], tu[j]) + 0.5*mu[k]*mu[k] - mu[k]*Z(k,j);
      if (k == 0) uu[j] = -log(unif(eng));
    }
  }
  ret.Z = Z;
  ret.p = p;
  ret.u = uu;
  return ret;
}

//[[Rcpp::export]]
List rxMvnrnd(int n, arma::mat& L, arma::vec& l,
              arma::vec& u, arma::vec mu,
              double a=0.4, double tol = 2.05){
  uint32_t seed = getRxSeed1(1);
  sitmo::threefry eng;
  eng.seed(seed);
  rx_mvnrnd retI = mvnrnd(n, L, l, u, mu, eng,
                          a, tol);
  List ret(2);
  NumericVector po(retI.p.size());
  std::copy(retI.p.begin(), retI.p.end(), po.begin());
  ret[0] = po;
  ret[1] = wrap(retI.Z);
  ret.attr("names") = CharacterVector::create("logpr", "Z");
  return ret;
}

// Index k >= j of the smallest marginal probability for column j of cholperm
static int cholpermMinDim(const arma::mat& Sig, const arma::mat& L, const arma::vec& z,
                          const arma::vec& l, const arma::vec& u, int j, int d,
                          double eps) {
  arma::span I = span(j,d-1);
  arma::vec D = Sig.diag();
  arma::vec sv(1);
  if (j > 1){
    arma::vec r(j);
    std::fill_n(r.begin(), j, 1.0);
    sv = D(I) - (L(I, span(0, j-1)) % L(I, span(0, j-1))) * r;
  } else if (j == 1){
    sv =D(I)-L(I,0) % L(I,0);
  } else {
    sv = D(I);
  }
  for(int kk=sv.size(); kk--;){
    if (sv[kk] < 0) sv[kk] = sqrt(eps);
    else sv[kk] = sqrt(sv[kk]);
  }
  arma::vec tl;
  arma::vec tu;
  if (j == 0){
    tl = l(I)/sv;
    tu = u(I)/sv;
  } else {
    arma::vec colsV;
    if (j >1){
      colsV=L(I,span(0, j-1)) * z(span(0,j-1));
    } else {
      colsV=L(I,0)*z(0);
    }
    tl = (l(I) - colsV)/sv;
    tu = (u(I) - colsV)/sv;
  }
  double minPr=R_PosInf;
  int k=0;
  for (int kk = j; kk < d; ++kk){
    double pr = lnNpr(tl[kk-j], tu[kk-j]);
    if (pr < minPr) {
      minPr = pr;
      k = kk;
    }
  }
  return k;
}

// Column j of the Cholesky factor L; returns false when Sig is not PSD
static bool cholpermColumn(const arma::mat& Sig, arma::mat& L, int j, int d,
                           double eps) {
  arma::vec sv;
  if (j == 0){
    sv=Sig(j,j)-L(j,0) * L(j,0);
  } else {
    sv=Sig(j,j)-accu(L(j,span(0,j-1)) % L(j,span(0,j-1)));
  }
  if (sv(0) < -0.001) return false;
  if (sv(0) < 0) sv(0) =eps;
  L(j,j)= sqrt(sv(0));
  if (j >= d-1) return true;
  if (j > 1){
    L(span(j+1,d-1), j) = (Sig(span(j+1,d-1),j)-
                           L(span(j+1,d-1),span(0,j-1)) *
                           trans(L(j,span(0,(j-1))))) / L(j,j);
  } else if (j == 1){
    L(span(j+1,d-1),j) = (Sig(span(j+1,d-1),j)-
                          L(span(j+1,d-1),0) *
                          L(j,0)) / L(j,j);
  } else {
    L(span(j+1,d-1),j)=Sig(span((j+1),d-1),j)/L(j,j);
  }
  return true;
}

rx_cholperms cholpermCore(arma::mat Sig, const arma::vec& cl, const arma::vec& cu,
                          double eps, int& status){
  // #  Computes permuted lower Cholesky factor L for Sig
  // #  by permuting integration limit vectors l and u.
  // #  Outputs perm, such that Sig(perm,perm)=L%*%t(L).
  // #
  // # Reference:
  // #  Gibson G. J., Glasbey C. A., Elston D. A. (1994),
  // #  "Monte Carlo evaluation of multivariate normal integrals and
  // #  sensitivity to variate ordering",
  // #  In: Advances in Numerical Methods and Applications, pages 120--126
  status = 0;
  arma::vec l=cl;
  arma::vec u=cu;
  int d = l.n_elem;
  arma::uvec perm(d);
  std::iota(perm.begin(),perm.end(),0);
  arma::mat L(d,d, arma::fill::zeros);
  arma::vec z(d, arma::fill::zeros);
  for (int j = 0; j < d; ++j){
    // find smallest marginal dimension
    int k = cholpermMinDim(Sig, L, z, l, u, j, d, eps);
    // flip dimensions k-->j
    arma::uvec jk(2); jk(0) = j; jk(1) = k;
    arma::uvec kj(2); kj(0) = k; kj(1) = j;
    // update rows and cols of Sig
    Sig.rows(jk)=Sig.rows(kj);
    Sig.cols(jk)=Sig.cols(kj);
    // Update only rows of L.
    L.rows(jk) = L.rows(kj);
    // keep track of permutation
    perm(jk) = perm(kj);
    // update integration limits
    l(jk) = l(kj); u(jk) = u(kj);
    //construct L sequentially via Cholesky computation
    if (!cholpermColumn(Sig, L, j, d, eps)) {
      status = 1;
      rx_cholperms bad;
      return bad;
    }
    // find mean value, z(j), of truncated normal:
    arma::vec tl = (l(j) - L(j, span(0, j)) * z(span(0, j))) / L(j,j);
    arma::vec tu = (u(j) - L(j, span(0, j)) * z(span(0, j))) / L(j, j);
    double w = lnNpr(tl(0), tu(0));
    // 1/sqrt(2*pi) = M_1_SQRT_2PI
    z[j] = (exp(-0.5 * tl(0)*tl(0) - w) - exp(-0.5* tu(0) * tu(0) - w)) * M_1_SQRT_2PI;
  }
  rx_cholperms ret;
  ret.L = L;
  ret.l = l;
  ret.u = u;
  ret.perm=perm;
  return ret;
}

rx_cholperms cholperm(arma::mat Sig, arma::vec& cl, arma::vec& cu,
                      double eps=1e-10){
  int status = 0;
  rx_cholperms ret = cholpermCore(Sig, cl, cu, eps, status);
  if (status != 0) stop("'Sigma' is not positive semi-definite");
  return ret;
}

// Exported for testing
//[[Rcpp::export]]
List rxCholperm(arma::mat Sig, arma::vec l, arma::vec u,
                double eps=1e-10){
  rx_cholperms retI = cholperm(Sig, l, u, eps);
  List ret(4);
  NumericVector lI(retI.l.size());
  std::copy(retI.l.begin(),retI.l.end(), lI.begin());
  NumericVector uI(retI.u.size());
  std::copy(retI.u.begin(),retI.u.end(), uI.begin());
  IntegerVector permI(retI.perm.size());
  std::copy(retI.perm.begin(),retI.perm.end(), permI.begin());
  ret[0] = wrap(retI.L);
  ret[1] = lI;
  ret[2] = uI;
  ret[3] = permI;
  ret.attr("names") = CharacterVector::create("L", "l", "u", "perm");
  return ret;
}

typedef struct {
  arma::vec grad;
  arma::mat Jac;
} rx_gradpsi;

rx_gradpsi gradpsi(arma::vec y, arma::mat L, arma::vec l, arma::vec u,
                   int ncores=1){
  rx_gradpsi ret;
  //# implements grad_psi(x) to find optimal exponential twisting;
  //  # assume scaled 'L' with zero diagonal;
  int d = u.n_elem;
  arma::vec c(d,arma::fill::zeros);
  arma::vec x, mu;
  x = c; mu = x;
  if (d <= 1){
    stop(_("dimension wrong in 'gradpsi' (d=%d)"), d);
  }
  x(span(0, d-2)) = y(span(0, d-2));
  mu(span(0, d-2)) = y(span(d-1, 2*d-3));
  //
  // compute now ~l and ~u
  c(span(1, d-1)) = L(span(1,d-1), span(0, d-1)) * x;
  arma::vec lt = l - mu - c;
  arma::vec ut = u - mu - c;
  // compute gradients avoiding catastrophic cancellation
  arma::vec w(d);
  arma::vec pl(d);
  arma::vec pu(d);
  arma::vec P(d);
#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int j = thread; j < d; j += ncores) {
        w[j] = lnNpr(lt[j], ut[j]);
        pl[j] = exp(-0.5*lt[j]*lt[j] - w[j])*M_1_SQRT_2PI;
        pu[j] = exp(-0.5*ut[j]*ut[j] - w[j])*M_1_SQRT_2PI;
        P[j] = pl[j] - pu[j];
      }
    }
    arma::vec dfdx = -mu(span(0, d-2)) + trans(trans(P) * L(span(0, d-1), span(0, d-2)));
    arma::vec dfdm = mu - x + P;
    arma::vec grad(dfdx.size()+dfdm.size()-1);
    std::copy(dfdx.begin(),dfdx.end(), grad.begin());
    std::copy(dfdm.begin(),dfdm.end()-1, grad.begin()+dfdx.size());
    // here compute Jacobian matrix
#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int j = thread; j < d; j += ncores){
        if (!R_FINITE(lt[j])){
          lt[j] = 0;
        }
        if (!R_FINITE(ut[j])){
          ut[j] = 0;
        }
      }
    }
    arma::vec dP = -(P % P) + lt % pl - ut % pu; // dPdm
    arma::mat dPm(d, d);
    for (int j = d; j--;){
      std::copy(dP.begin(),dP.end(),dPm.begin()+d*j);
    }
    arma::mat DL = dPm % L;
    arma::mat mx = -eye(d, d) + DL;
    arma::mat xx = trans(L) * DL;
    arma::mat Jac;
    if (d > 2){
      mx = mx(span(0, d-2), span(0, d-2));
      xx = xx(span(0, d-2), span(0, d-2));
      Jac = join_cols(join_rows(xx,trans(mx)),
                      join_rows(mx, diagmat(1.0+dP(span(0, d-2)))));
    } else {
      mx = mx(0, 0);
      xx = xx(0, 0);
      Jac  = mat(2,2);
      Jac(0,0) = xx(0,0);
      Jac(1,0) = mx(0,0);
      Jac(0,1) = mx(0,0);
      Jac(1,1) = 1+dP(0);
    }
    ret.grad = grad;
    ret.Jac = Jac;
#ifdef _OPENMP
  }
#endif
  return ret;
}


// Exported for testing
//[[Rcpp::export]]
List rxGradpsi(arma::vec y, arma::mat L, arma::vec l, arma::vec u){
  rx_gradpsi retI = gradpsi(y, L, l, u);
  List ret(2);
  NumericVector lgrad(retI.grad.size());
  std::copy(retI.grad.begin(),retI.grad.end(), lgrad.begin());
  ret[1] = wrap(retI.Jac);
  ret[0] = lgrad;
  ret.attr("names") = CharacterVector::create("grad", "Jac");
  return ret;
}


// Newton iteration of the tilting parameter; false when it does not converge
static bool nleqCore(const arma::vec& l, const arma::vec& u, const arma::mat& L,
                     double tol, int maxiter, arma::vec& x){
  int d=l.n_elem;
  x.zeros(2*d-2); // initial point for Newton iteration
  double err=R_PosInf;
  int iter=0;
  while (err > tol){
    rx_gradpsi f=gradpsi(x,L,l,u);
    // Jac=f$Jac
    // grad=f$grad
    arma::vec del=solve(f.Jac,-f.grad, solve_opts::likely_sympd); // Newton correction
    x=x+del;
    err=accu(f.grad%f.grad);
    iter++;
    if (iter> maxiter) return false;
  }
  return true;
}

arma::vec nleq(arma::vec l, arma::vec u, arma::mat L, double tol= 1e-10, int maxiter=100){
  arma::vec x;
  if (!nleqCore(l, u, L, tol, maxiter, x)) {
    stop(_("covariance matrix is ill-conditioned and method failed (truncated mvn)"));
  }
  return x;
}

// Exported for testing
//[[Rcpp::export]]
NumericVector rxNleq(arma::vec l, arma::vec u, arma::mat L){
  arma::vec retA = nleq(l, u, L, 1e-10, 100);
  NumericVector ret(retA.n_elem);
  std::copy(retA.begin(),retA.end(),ret.begin());
  return ret;
}

double psy(arma::vec x,arma::mat L,arma::vec l, arma::mat u, arma::vec mu,
           int ncores = 1){
  double p=0;
  // implements psi(x,mu); assume scaled 'L' without diagonal;
  int d=u.n_elem;
  x.resize(d);
  x(d-1)=0;
  mu.resize(d);
  mu(d-1)=0;
  // compute now ~l and ~u
  arma::vec c = L*x;
  l=l-mu-c;
  u=u-mu-c;
#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int j = thread; j < d; j += ncores){
        p+= lnNpr(l[j], u[j]) + 0.5*mu[j]*mu[j]-x[j]*mu[j];
      }
    }
#ifdef _OPENMP
  }
#endif
  return p;
}
#define RXMVN_OK 0
#define RXMVN_NOT_PSD 1
#define RXMVN_NLEQ_FAIL 2
#define RXMVN_ACCEPT_FAIL 3 // no draw accepted
#define RXMVN_SHORT 4       // fewer draws accepted than asked for

typedef struct {
  int status;    // RXMVN_*
  bool singular; // a (near) singular covariance matrix
  bool slow;     // an acceptance probability below 0.001
} rx_mvnstatus;

// Truncated draws, one per row, without the R API, so it may run on any thread
static arma::mat mvrandnCore(const arma::vec& lin, const arma::vec& uin, const arma::mat& Sig,
                             int n, sitmo::threefry& eng, double a, double tol,
                             double nlTol, int nlMaxiter, int ncores, rx_mvnstatus& st){
  int d = lin.n_elem;
  st.status = RXMVN_OK;
  st.singular = false;
  st.slow = false;
  // Cholesky decomposition of matrix
  int cholStatus = 0;
  rx_cholperms outC=cholpermCore(Sig, lin, uin, 1e-10, cholStatus);
  if (cholStatus != 0) {
    st.status = RXMVN_NOT_PSD;
    return arma::mat();
  }
  arma::mat Lfull=outC.L;
  arma::vec l=outC.l;
  arma::vec u=outC.u;
  arma::vec D=Lfull.diag();
  st.singular = any(D < 1e-10);
  // rescale
  arma::mat L=Lfull.each_col()/D;
  u=u/D;
  l=l/D;
  L=L-eye(d, d); // remove diagonal
  // find optimal tilting parameter via non-linear equation solver
  arma::vec xmu;
  if (!nleqCore(l, u, L, nlTol, nlMaxiter, xmu)) {
    st.status = RXMVN_NLEQ_FAIL;
    return arma::mat();
  }
  // assign saddlepoint x* and mu*
  arma::vec x = xmu(span(0, d-2));
  arma::vec mu = xmu(span(d-1, 2*d-3));
  // compute psi star
  double psistar=psy(x,L,l,u,mu, ncores);
  //  start acceptance rejection sampling
  int iter=0;
  int accepted=0;

  arma::mat ret(d, n);
  while (accepted < n){
    rx_mvnrnd out = mvnrnd(n, L, l, u, mu, eng, a, tol);
    arma::vec logpr = out.p;
    arma::mat curZ  = out.Z;
    // idx=-log(runif(n))>(psistar-logpr); # acceptance tests
    for (int i = n; i--;){
      if (out.u[i] <= (psistar-logpr[i])) continue;
      arma::vec y = Lfull * curZ.col(i);
      if (all(outC.l < y) && all(outC.u > y)) {
        ret.col(accepted) = y;
        accepted++;
        if (accepted == n) break;
      }
    }
    iter++;
    if (iter == 1e3){
      st.slow = true;
    } else if (iter> 1e4){
      if (accepted == 0) {
        st.status = RXMVN_ACCEPT_FAIL;
        return arma::mat();
      }
      if (accepted < n) {
        st.status = RXMVN_SHORT;
        ret = ret.cols(0, accepted - 1);
      }
      break;
    }
  }
  // Undo the permutation: column perm[j] of the result is permuted dimension j
  ret = trans(ret);
  arma::mat ret2(ret.n_rows, ret.n_cols);
  ret2.cols(outC.perm) = ret;
  return ret2;
}

arma::mat mvrandn(arma::vec lin, arma::vec uin, arma::mat Sig, int n,
                  sitmo::threefry& eng, double a=0.4, double tol = 2.05,
                  double nlTol=1e-10, int nlMaxiter=100, int ncores=1){
  if (ncores < 1) stop(_("'ncores' has to be greater than one"));
  int d = lin.n_elem;
  if ((int)uin.n_elem != d) stop(_("'lower' and 'upper' must have the same number of elements."));
  if ((int)Sig.n_rows != d || (int)Sig.n_cols != d) stop(_("'sigma' must be a square matrix with the same dimension as 'upper' and 'lower'"));
  if (any(lin>uin)){
    stop(_("'lower' is bigger than 'upper' for at least one item"));
  }
  rx_mvnstatus st;
  arma::mat ret = mvrandnCore(lin, uin, Sig, n, eng, a, tol, nlTol, nlMaxiter, ncores, st);
  if (st.status == RXMVN_NOT_PSD) stop("'Sigma' is not positive semi-definite");
  if (st.singular) {
    Rf_warningcall(R_NilValue, "%s", _("truncated multivariate normal may fail as covariance matrix is singular"));
  }
  if (st.status == RXMVN_NLEQ_FAIL) {
    stop(_("covariance matrix is ill-conditioned and method failed (truncated mvn)"));
  }
  if (st.slow) {
    Rf_warningcall(R_NilValue, "%s", _("acceptance probability smaller than 0.001"));
  }
  if (st.status == RXMVN_ACCEPT_FAIL) stop(_("could not sample from truncated normal"));
  if (st.status == RXMVN_SHORT) {
    Rf_warningcall(R_NilValue, _("sample of size %d which is smaller than requested 'n' returned"), (int)ret.n_rows);
  }
  return ret;
}

bool rxRmvnOne(arma::mat& A, const arma::mat& S, const arma::vec& l, const arma::vec& u,
               sitmo::threefry& eng) {
  int d = A.n_cols;
  if (d == 1) {
    A[0] = trandn(l[0], u[0], eng);
    return true;
  }
  if (!l.is_finite() && !u.is_finite() && !any(l > R_NegInf) && !any(u < R_PosInf)) {
    arma::mat L;
    if (!arma::chol(L, S, "lower")) return false;
    boost::random::normal_distribution<double> snorm(0.0, 1.0);
    arma::vec z(d);
    for (int i = 0; i < d; ++i) z[i] = snorm(eng);
    A.row(0) = trans(L*z);
    return true;
  }
  rx_mvnstatus st;
  arma::mat ret = mvrandnCore(l, u, S, 1, eng, 0.4, 2.05, 1e-10, 100, 1, st);
  if (st.status != RXMVN_OK) return false;
  A = ret;
  return true;
}

static void rxMvrandnEng(arma::mat& A, const arma::rowvec& mu, const arma::mat& sigma,
                         const arma::vec& lower, const arma::vec& upper,
                         sitmo::threefry& eng, double a, double tol,
                         double nlTol, int nlMaxiter);

void rxMvrandn__(arma::mat& A,
                 arma::rowvec mu, arma::mat sigma, arma::vec lower,
                 arma::vec upper, int ncores=1,
                 double a=0.4, double tol = 2.05, double nlTol=1e-10, int nlMaxiter=100){
  int n = A.n_rows;
  int d = mu.n_elem;
  if (n < 1) stop(_("n should be a positive integer"));
  if (ncores < 1) stop(_("'ncores' has to be greater than one"));
  if (d != (int)sigma.n_cols) stop("length(mu) != ncol(sigma)");
  if (d != (int)sigma.n_rows) stop("length(mu) != ncol(sigma)");
  if (d != (int)A.n_cols) stop("length(mu) != ncol(A)");
  if (sigma.is_zero()) {
    if (d == 1) {
      for (int i = 0; i < n; ++i) A[i] = mu(0);
    } else {
      A.zeros();
      A.each_row() += mu;
    }
    return;
  }
  // One serial stream, so the draws do not depend on ncores (#1376)
  sitmo::threefry eng;
  eng.seed(getRxSeed1(1));
  rxMvrandnEng(A, mu, sigma, lower, upper, eng, a, tol, nlTol, nlMaxiter);
}

//[[Rcpp::export]]
arma::mat rxMvrandn_(NumericMatrix A_,
                     arma::rowvec mu, arma::mat sigma, arma::vec lower,
                     arma::vec upper, int ncores=1,
                     double a=0.4, double tol = 2.05, double nlTol=1e-10, int nlMaxiter=100){
  arma::mat A(A_.begin(), A_.nrow(), A_.ncol(), false, true);
  rxMvrandn__(A, mu, sigma, lower, upper, ncores, a, tol, nlTol, nlMaxiter);
  return A;
}

std::vector<sitmo::threefry> _eng;
// Engines reserved for the in-solve simeta()/simeps() resample; see
// simEngKey() for why they cannot share _eng.
std::vector<sitmo::threefry> _engSim;

// _eng and _engSim come from the same seed; keying the resample engines off a
// threefry draw instead of off `seed` itself keeps simeta()/simeps() from
// replaying the thread engines' stream.
static inline uint32_t simEngKey(uint32_t seed) {
  sitmo::threefry k;
  k.seed(seed);
  return (uint32_t)(k() & 0xffffffffU);
}

// Disjoint regions of one key's threefry stream: thread engine t of seedEng()
// starts at t << 48, so every thread shares one seed and seedEng() reserves the
// same number of seeds at any thread count; in-model draws start at 1 << 63
// (setSeedEngLhs()), clear of the solve's stream from the same key (#1376).
#define RX_THREAD_STREAM_SHIFT 48
#define RX_LHS_STREAM_OFFSET (1ULL << 63)

static inline void seedEngAt(sitmo::threefry& eng, uint32_t key,
                             unsigned long long offset) {
  eng.seed(key);
  if (offset != 0) eng.discard(offset);
}

extern "C" void seedEng(int ncores) {
  uint32_t seed = getRxSeed1(1);
  _eng.clear();
  _engSim.clear();
  for (int i= 0; i < ncores; i++) {
    unsigned long long offset = (unsigned long long)i << RX_THREAD_STREAM_SHIFT;
    sitmo::threefry eng0;
    seedEngAt(eng0, seed, offset);
    _eng.push_back(eng0);
    sitmo::threefry engSim0;
    seedEngAt(engSim0, simEngKey(seed), offset);
    _engSim.push_back(engSim0);
  }
  getRxSeed1(1);
}

extern "C" void setSeedEng1(uint32_t seed) {
  int thread = rx_get_thread(op_global.cores);
  (_eng[thread]).seed(seed);
  if (thread < (int)_engSim.size()) {
    (_engSim[thread]).seed(simEngKey(seed));
  }
}

// Seeds the in-model (calc_lhs) draws of `solveid` with the key the solve gave
// that subject (seed0 + id), at RX_LHS_STREAM_OFFSET so they neither replay the
// solve's stream nor advance the seed sequence (#1376).
extern "C" void setSeedEngLhs(uint32_t seed0, int solveid) {
  uint32_t key = seed0 + (uint32_t)solveid;
  int thread = rx_get_thread(op_global.cores);
  seedEngAt(_eng[thread], key, RX_LHS_STREAM_OFFSET);
  if (thread < (int)_engSim.size()) {
    seedEngAt(_engSim[thread], simEngKey(key), RX_LHS_STREAM_OFFSET);
  }
}

//' This seeds the engine based on the number of cores used in random number generation
//'
//' @param ncores is the number of cores to use.
//' @keywords internal
//' @return Nothing, called for side effects
//' @export
//' @examples
//' rxSeedEng()
//[[Rcpp::export]]
RObject rxSeedEng(int ncores = 1){
  seedEng(ncores);
  return R_NilValue;
}

extern rx_solving_options_ind **inds_threadSubj;
extern int inds_threadSubjN;

// The subject this thread is evaluating the model for, read in place: the one
// _setThreadInd() or _setIndPointersByThread() last named, or the thread's
// copy in inds_thread when no slot is allocated.
static inline rx_solving_options_ind *rxThreadInd() {
  int t = rx_get_thread(op_global.cores);
  if (t < inds_threadSubjN && inds_threadSubj[t] != NULL) return inds_threadSubj[t];
  return &inds_thread[t];
}

extern "C" uint32_t getRxLastSeed(void);

// A subject's solve-pass draws (rxode2#1812), see src/rxDrawTape.h.  Slot
// drawKey - 1 holds cnt[slot] draws starting at vals[off[slot]].
struct rxDrawTapeS {
  std::vector<double> vals;
  std::vector<int> off;
  std::vector<int> cnt;
  // eng[0]: calc_lhs() draws, the stream the output pass draws from
  // (setSeedEngLhs()), so a draw replayed there has the value it had before;
  // eng[1]: initial conditions and mtime(), a disjoint region of that stream.
  sitmo::threefry eng[2];
  bool seeded = false;
  bool lhsUsed = false;
};

// Estimated bytes of the tapes of `nInd` subjects with `nRec` records in all:
// a slot per record and context (RX_DRAW_*), each with its offset, count and
// one draw.
extern "C" double rxDrawTapeBytes(double nInd, double nRec) {
  return nInd * sizeof(rxDrawTapeS) +
    3.0 * (nRec + nInd) * (2.0 * sizeof(int) + sizeof(double));
}

extern "C" void rxDrawTapeReset(rx_solving_options_ind *ind) {
  ind->drawKey = 0;
  ind->drawPos = 0;
  rxDrawTapeS *tp = (rxDrawTapeS*)ind->drawTape;
  if (tp == NULL) return;
  tp->vals.clear();
  tp->off.clear();
  tp->cnt.clear();
  tp->seeded = false;
  tp->lhsUsed = false;
}

extern "C" void rxDrawTapeFree(rx_solving_options_ind *ind) {
  delete (rxDrawTapeS*)ind->drawTape;
  ind->drawTape = NULL;
  ind->drawKey = 0;
  ind->drawPos = 0;
}

// The output pass continues the calc_lhs() stream the solve pass used, so a
// draw it makes afresh does not repeat a recorded one.
extern "C" void rxDrawTapeResumeLhs(rx_solving_options_ind *ind) {
  rxDrawTapeS *tp = (rxDrawTapeS*)ind->drawTape;
  if (tp == NULL || !tp->lhsUsed) return;
  _eng[rx_get_thread(op_global.cores)] = tp->eng[0];
}

// Records draw `pos` of tape slot `slot`.  A slot's draws stay contiguous: one
// that is not the last recorded moves to the end before it grows.
static inline void rxDrawTapePut(rxDrawTapeS *tp, int slot, int pos, double v) {
  if (slot >= (int)tp->off.size()) {
    rxMemResize(drawTape, tp->off, slot + 1, -1);
    rxMemResize(drawTape, tp->cnt, slot + 1, 0);
  }
  if (tp->off[slot] < 0) {
    tp->off[slot] = (int)tp->vals.size();
    tp->cnt[slot] = 0;
  }
  if (pos != tp->cnt[slot]) return;
  if (tp->off[slot] + tp->cnt[slot] != (int)tp->vals.size()) {
    int o = tp->off[slot];
    tp->off[slot] = (int)tp->vals.size();
    for (int j = 0; j < tp->cnt[slot]; j++) {
      double w = tp->vals[o + j];
      rxMemTag(drawTape, tp->vals.push_back(w));
    }
  }
  rxMemTag(drawTape, tp->vals.push_back(v));
  tp->cnt[slot]++;
}

// A solve-pass draw from the subject's own stream for this slot's context.
template <typename F>
static inline double rxDrawTapeSolveDraw(rx_solving_options_ind *ind,
                                         rxDrawTapeS *tp, int slot, F draw) {
  if (!tp->seeded) {
    uint32_t k = getRxLastSeed() + (uint32_t)ind->id;
    seedEngAt(tp->eng[0], k, RX_LHS_STREAM_OFFSET);
    seedEngAt(tp->eng[1], k, RX_LHS_STREAM_OFFSET + (1ULL << 62));
    tp->seeded = true;
  }
  int e = (slot % 3 == RX_DRAW_LHS) ? 0 : 1;
  if (e == 0) tp->lhsUsed = true;
  int t = rx_get_thread(op_global.cores);
  sitmo::threefry save = _eng[t];
  _eng[t] = tp->eng[e];
  ind->inLhs = 1;
  double v = draw();
  ind->inLhs = 0;
  tp->eng[e] = _eng[t];
  _eng[t] = save;
  return v;
}

// Draws through draw(): replayed from the subject's tape under a key, else
// made in the output pass only (0 otherwise, as d/dt() sees them).
template <typename F>
static inline double rxTapeDraw(rx_solving_options_ind *ind, F draw) {
  int key = ind->drawKey;
  if (key == 0) return ind->inLhs ? draw() : 0.0;
  rxDrawTapeS *tp = (rxDrawTapeS*)ind->drawTape;
  if (tp == NULL) {
    tp = rxMemTag(drawTape, new rxDrawTapeS());
    ind->drawTape = tp;
  }
  int slot = key - 1;
  int pos = ind->drawPos++;
  if (slot < (int)tp->off.size() && tp->off[slot] >= 0 && pos < tp->cnt[slot]) {
    return tp->vals[tp->off[slot] + pos];
  }
  double v = ind->inLhs ? draw() : rxDrawTapeSolveDraw(ind, tp, slot, draw);
  rxDrawTapePut(tp, slot, pos, v);
  return v;
}

// For draws made outside this file (src/rxTmv.cpp)
extern "C" rx_solving_options_ind *rxCurThreadInd(void) {
  return rxThreadInd();
}

// 1 when the next draw of this record replays the subject's tape
extern "C" int rxTapeHas(rx_solving_options_ind *ind) {
  rxDrawTapeS *tp = (rxDrawTapeS*)ind->drawTape;
  int slot = ind->drawKey - 1;
  return tp != NULL && slot >= 0 && slot < (int)tp->off.size() && tp->off[slot] >= 0 &&
    ind->drawPos < tp->cnt[slot];
}

extern "C" double rxTapeDrawFn(rx_solving_options_ind *ind, double (*f)(void *), void *data) {
  return rxTapeDraw(ind, [&]() -> double { return f(data); });
}

// This thread's simeps()/simeta() stream, so a subject's records can be
// evaluated again with the same draws
extern "C" void rxEngSimSave(sitmo::threefry *eng, int restore) {
  int thread = rx_get_thread(op_global.cores);
  if (thread >= (int)_engSim.size()) return;
  if (restore) {
    _engSim[thread] = *eng;
  } else {
    *eng = _engSim[thread];
  }
}

static inline double _rxnbinom__(double size, double p) {
  boost::random::negative_binomial_distribution_r<> dist(size, p);
  return (double) dist(_eng[rx_get_thread(op_global.cores)]);
}

static inline double _rxnbinom_mu_(double size, double mu) {
  boost::random::negative_binomial_distribution_mu<> dist(size, mu);
  return (double) dist(_eng[rx_get_thread(op_global.cores)]);
}

extern "C" double rxnbinomMu(int size, double mu) {
  if (ISNA(size) || ISNA(mu)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    return _rxnbinom_mu_(size, mu);
  });
}

extern "C" double rinbinomMu(int id, int size, double mu){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(size) || ISNA(mu)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    ind->simIni[id] = _rxnbinom_mu_(size, mu);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
IntegerVector rxnbinomMu_(int size, double mu, int n, int ncores){
  IntegerVector ret(n);
  int n2 = ret.size();
  int *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; thread++) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = (int)_rxnbinom_mu_(size, mu);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxnbinom(int size, double prob) {
  if (ISNA(size) || ISNA(prob)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    return _rxnbinom__(size, prob);
  });
}

extern "C" double rinbinom(int id, int size, double prob){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(size) || ISNA(prob)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    ind->simIni[id] =  _rxnbinom__(size, prob);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
IntegerVector rxnbinom_(double size, double prob, int n, int ncores){
  IntegerVector ret(n);
  int n2 = ret.size();
  int *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; thread++) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = (int)_rxnbinom__(size, prob);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}


extern "C" double rxbinom(int n, double prob){
  if (ISNA(n) || ISNA(prob)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::binomial_distribution<int> d(n, prob);
    return (double)d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double ribinom(int id, int n, double prob){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(n) || ISNA(prob)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::binomial_distribution<int> d(n, prob);
    ind->simIni[id] = (double) d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
IntegerVector rxbinom_(int n0, double prob, int n, int ncores){
  IntegerVector ret(n);
  int n2 = ret.size();
  boost::random::binomial_distribution<int> d(n0, prob);
  int *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; thread++) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxcauchy(double location, double scale){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ISNA(location) || ISNA(scale)) return NA_REAL;
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::cauchy_distribution<double> d(location, scale);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double ricauchy(int id, double location, double scale){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(location) || ISNA(scale)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::cauchy_distribution<double> d(location, scale);
    ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxcauchy_(double location, double scale, int n, int ncores) {
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::cauchy_distribution<double> d(location, scale);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i+= ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxchisq(double df){
  if (ISNA(df)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    // Non central not supported in C++11
    boost::random::chi_squared_distribution<double> d(df);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double richisq(int id, double df){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(df)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    // Non central not supported in C++11
    boost::random::chi_squared_distribution<double> d(df);
    ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxchisq_(double df, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::chi_squared_distribution<double> d(df);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxexp(double rate){
  if (ISNA(rate)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::exponential_distribution<double> d(rate);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double riexp(int id, double rate){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(rate)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::exponential_distribution<double> d(rate);
    ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxexp_(double rate, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::exponential_distribution<double> d(rate);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxf(double df1, double df2) {
  if (ISNA(df1) || ISNA(df2)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::fisher_f_distribution<double> d(df1, df2);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double rif(int id, double df1, double df2){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(df1) || ISNA(df2)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::fisher_f_distribution<double> d(df1, df2);
    ind->simIni[id] =  d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxf_(double df1, double df2, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::fisher_f_distribution<double> d(df1, df2);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

double rxgamma(rx_solving_options_ind* ind, double shape, double rate){
  if (ISNA(shape) || ISNA(rate)) return NA_REAL;
  // R uses rate; C++ uses scale
  if (!ind->inLhs) return 0;
  boost::random::gamma_distribution<double> d(shape, 1.0/rate);
  return d(_eng[rx_get_thread(op_global.cores)]);
}

extern "C" double rxgamma(double shape, double rate){
  if (ISNA(shape) || ISNA(rate)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double { return rxgamma(ind, shape, rate); });
}

extern "C" double rigamma(int id, double shape, double rate) {
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(shape) || ISNA(rate)) {
      ind->simIni[id] = NA_REAL;
    } else {
      boost::random::gamma_distribution<double> d(shape, 1.0/rate);
      ind->simIni[id] =  d(_eng[rx_get_thread(op_global.cores)]);
    }
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxgamma_(double shape, double rate, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::gamma_distribution<double> d(shape, 1.0/rate);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}


// Lognormal.  Same shape as rxgamma above in every respect that matters:
// boost distribution, drawn from the SAME threefry engine indexed by thread, so
// it inherits the per-thread reproducibility rather than opening a second
// stream.  A distribution that is declarable with dist() has to be simulable
// too -- a model is written once and then both fitted and simulated from.
double rxlnorm(rx_solving_options_ind* ind, double meanlog, double sdlog){
  if (ISNA(meanlog) || ISNA(sdlog)) return NA_REAL;
  if (!ind->inLhs) return 0;
  boost::random::lognormal_distribution<double> d(meanlog, sdlog);
  return d(_eng[rx_get_thread(op_global.cores)]);
}

extern "C" double rxlnorm(double meanlog, double sdlog){
  if (ISNA(meanlog) || ISNA(sdlog)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double { return rxlnorm(ind, meanlog, sdlog); });
}

extern "C" double rilnorm(int id, double meanlog, double sdlog) {
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(meanlog) || ISNA(sdlog)) {
      ind->simIni[id] = NA_REAL;
    } else {
      boost::random::lognormal_distribution<double> d(meanlog, sdlog);
      ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
    }
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxlnorm_(double meanlog, double sdlog, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::lognormal_distribution<double> d(meanlog, sdlog);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" void _setThreadInd(int cid) {
  int t = rx_get_thread(op_global.cores);
  if (t < inds_threadSubjN) {
    inds_threadSubj[t] = &rx_global.subjects[cid];
  } else {
    inds_thread[t] = rx_global.subjects[cid];
  }
}

double rxbeta(rx_solving_options_ind* ind, double shape1, double shape2) {
  if (!ind->inLhs) return 0;
  // Efficient simulation when shape1 and shape2 are "large"
  // (p 658) Intro Prob Stats 8th Ed by Sheldon Ross
  double x = rxgamma(ind, shape1,1.0);
  return x/(x+rxgamma(ind, shape2, 1.0));
}

extern "C" double rxbeta(double shape1, double shape2) {
  if (ISNA(shape1) || ISNA(shape2)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double { return rxbeta(ind, shape1, shape2); });
}

extern "C" double ribeta(int id, double shape1, double shape2) {
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1) {
    if (ISNA(shape1) || ISNA(shape2)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    int inLhs = ind->inLhs;
    ind->inLhs = 1;
    ind->simIni[id] = rxbeta(ind, shape1, shape2);
    ind->inLhs = inLhs;
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxbeta_(double shape1, double shape2, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::gamma_distribution<double> d1(shape1, 1.0);
  boost::random::gamma_distribution<double> d2(shape2, 1.0);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        double x = d1(_eng[rx_get_thread(op_global.cores)]);
        retD[i] =  x/(x+d2(_eng[rx_get_thread(op_global.cores)]));
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxgeom(double prob){
  if (ISNA(prob)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::geometric_distribution<int> d(prob);
    return (double) d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double rigeom(int id, double prob){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(prob)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::geometric_distribution<int> d(prob);
    ind->simIni[id] = (double)d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
IntegerVector rxgeom_(double prob, int n, int ncores){
  IntegerVector ret(n);
  int n2 = ret.size();
  boost::random::geometric_distribution<int> d(prob);
  int *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxnorm(double mean, double sd){
  if (ISNA(mean) || ISNA(sd)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::normal_distribution<double> d(mean, sd);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

// Raw normal draw from the current thread's threefry engine, WITHOUT the inLhs
// solve-context gate that rxnorm() applies.  Exposed via the function-pointer
// table for downstream packages (nlmixr2est importance sampling) that seed a
// per-subject stream with setSeedEng1(seed0 + id) -- after setRxThreadId() sets
// the OpenMP thread id -- and then draw directly.
extern "C" double rxNormEng(double mean, double sd){
  if (ISNA(mean) || ISNA(sd)) return NA_REAL;
  boost::random::normal_distribution<double> d(mean, sd);
  return d(_eng[rx_get_thread(op_global.cores)]);
}

// Raw uniform(low, hi) draw from the current thread's threefry engine, the
// uniform peer of rxNormEng() (no inLhs solve-context gate).  Exposed via the
// function-pointer table so downstream packages can draw threefry uniforms from
// a seeded per-subject stream (setSeedEng1 + setRxThreadId), e.g. for MCMC
// accept/reject steps.
extern "C" double rxUnifEng(double low, double hi){
  if (ISNA(low) || ISNA(hi)) return NA_REAL;
  std::uniform_real_distribution<double> d(low, hi);
  return d(_eng[rx_get_thread(op_global.cores)]);
}

extern "C" double rinorm(int id, double mean, double sd) {
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(mean) || ISNA(sd)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::normal_distribution<double> d(mean, sd);
    ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxnorm_(double mean, double sd, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::normal_distribution<double> d(mean, sd);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores) {
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxpois(double lambda){
  if (ISNA(lambda)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::poisson_distribution<int> d(lambda);
    return (double)d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double ripois(int id, double lambda){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni == 1){
    if (ISNA(lambda)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::poisson_distribution<int> d(lambda);
    ind->simIni[id] = (double)d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
IntegerVector rxpois_(double lambda, int n, int ncores){
  IntegerVector ret(n);
  int n2 = ret.size();
  boost::random::poisson_distribution<int> d(lambda);
  int *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores) {
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxt_(double df){
  if (ISNA(df)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::student_t_distribution<double> d(df);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}

extern "C" double rit_(int id, double df){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind != NULL && ind->isIni == 1){
    if (ISNA(df)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::student_t_distribution<double> d(df);
    ind->simIni[id] =  d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxt__(double df, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::student_t_distribution<double> d(df);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores) {
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxunifmix(rx_solving_options_ind* ind) {
  std::uniform_real_distribution<double> d(0.0, 1.0);
  return d(_eng[rx_get_thread(op_global.cores)]);
}

double rxunif(rx_solving_options_ind* ind, double low, double hi) {
  if (ISNA(low) || ISNA(hi)) return NA_REAL;
  if (!ind->inLhs) return 0.0;
  if (low >= hi) return std::numeric_limits<double>::quiet_NaN();
  std::uniform_real_distribution<double> d(low, hi);
  return d(_eng[rx_get_thread(op_global.cores)]);
}
extern "C" double rxunif(double low, double hi) {
  if (ISNA(low) || ISNA(hi)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double { return rxunif(ind, low, hi); });
}

extern "C" double riunif(int id, double low, double hi) {
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind != NULL && ind->isIni == 1) {
    if (ISNA(low) || ISNA(hi)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    if (low >= hi) {
      ind->simIni[id] = std::numeric_limits<double>::quiet_NaN();
    } else {
      std::uniform_real_distribution<double> d(low, hi);
      ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
    }
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxunif_(double low, double hi, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  std::uniform_real_distribution<double> d(low, hi);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores) {
        if (low >= hi) {
          retD[i] = std::numeric_limits<double>::quiet_NaN();
        } else {
          retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
        }
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}

extern "C" double rxweibull(double shape, double scale) {
  if (ISNA(shape) || ISNA(scale)) return NA_REAL;
  rx_solving_options_ind* ind = rxThreadInd();
  return rxTapeDraw(ind, [&]() -> double {
    boost::random::weibull_distribution<double> d(shape, scale);
    return d(_eng[rx_get_thread(op_global.cores)]);
  });
}


extern "C" double riweibull(int id, double shape, double scale){
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->isIni) {
    if (ISNA(shape) || ISNA(scale)) {
      ind->simIni[id] = NA_REAL;
      return ind->simIni[id];
    }
    boost::random::weibull_distribution<double> d(shape, scale);
    ind->simIni[id] = d(_eng[rx_get_thread(op_global.cores)]);
  }
  return ind->simIni[id];
}

//[[Rcpp::export]]
NumericVector rxweibull_(double shape, double scale, int n, int ncores){
  NumericVector ret(n);
  int n2 = ret.size();
  boost::random::weibull_distribution<double> d(shape, scale);
  double *retD = ret.begin();

#ifdef _OPENMP
#pragma omp parallel num_threads(ncores) if(ncores > 1)
  {
#endif

#ifdef _OPENMP
#pragma omp for schedule(static)
#endif
    for (int thread = 0; thread < ncores; ++thread) {
      for (int i = thread; i < n2; i += ncores){
        retD[i] = d(_eng[rx_get_thread(op_global.cores)]);
      }
    }
#ifdef _OPENMP
  }
#endif
  return ret;
}


bool anyFinite(arma::vec v){
  for (int i = v.size(); i--;){
    if (R_FINITE(v[i])) return true;
  }
  return false;
}

//[[Rcpp::export]]
SEXP rxRmvn0(NumericMatrix& A_, arma::rowvec mu, arma::mat sigma,
             arma::vec lower, arma::vec upper, int ncores=1, bool isChol=false,
             double a=0.4, double tol = 2.05, double nlTol=1e-10, int nlMaxiter=100){
  bool trunc = false;
  if (anyFinite(lower)){
    trunc = true;
  } else if (anyFinite(upper)){
    trunc = true;
  }
  if (trunc){
    arma::mat sigma0 = sigma;
    if (isChol){
      sigma0 = trans(trimatu(sigma)) * trimatu(sigma);
    }
    IntegerVector dm = as<IntegerVector>(A_.attr("dim"));
    // int n = dm[0];
    arma::vec lower0 = fillVec(lower, dm[1]);
    arma::vec upper0 = fillVec(upper, dm[1]);
    arma::mat ret = rxMvrandn_(A_, mu, sigma0, lower0,
                               upper0, ncores, a, tol, nlTol,nlMaxiter);
    return R_NilValue;
  } else {
    return rxRmvn_(A_, mu, sigma, ncores, isChol);
  }
}

// Armadillo-only simulation (for simeta and simeps)
void rxRmvnA(arma::mat & A_, arma::rowvec & mu, arma::mat &sigma,
             arma::vec & lower, arma::vec & upper, int ncores=1, bool isChol=false,
             double a=0.4, double tol = 2.05, double nlTol=1e-10, int nlMaxiter=100){
  bool trunc = false;
  if (anyFinite(lower)){
    trunc = true;
  } else if (anyFinite(upper)){
    trunc = true;
  }
  if (trunc){
    arma::mat sigma0 = sigma;
    if (isChol){
      sigma0 = trans(trimatu(sigma)) * trimatu(sigma);
    }
    arma::vec lower0 = fillVec(lower, A_.n_cols);
    arma::vec upper0 = fillVec(upper, A_.n_cols);
    rxMvrandn__(A_, mu, sigma0, lower0,
                upper0, ncores, a, tol, nlTol,nlMaxiter);
  } else {
    rxRmvn2_(A_, mu, sigma, ncores, isChol);
  }
}

// Serial variant of rxRmvn2_() that draws from an already seeded engine.
static void rxRmvn2Eng(arma::mat& A, const arma::rowvec& mu, const arma::mat& sigma,
                       sitmo::threefry& eng, bool isChol=false) {
  int n = A.n_rows;
  int d = mu.n_elem;
  if (n < 1 || d < 1) return;
  arma::mat ch;
  if (sigma.is_zero()) {
    ch = sigma;
  } else if (isChol) {
    ch = arma::trimatu(sigma);
  } else {
    ch = arma::trimatu(arma::chol(sigma));
  }
  boost::random::normal_distribution<> snorm(0.0, 1.0);
  for (int i = 0; i < n*d; ++i) {
    A[i] = snorm(eng);
  }
  if (d == 1) {
    double sd = ch(0, 0);
    for (int i = 0; i < n; ++i) {
      A[i] = A[i]*sd + mu(0);
    }
  } else {
    arma::rowvec work(d);
    for (int ir = 0; ir < n; ++ir) {
      for (int ic = d; ic--;) {
        double acc = 0.0;
        for (int ii = 0; ii <= ic; ++ii) {
          acc += A.at(ir, ii) * ch.at(ii, ic);
        }
        work.at(ic) = acc;
      }
      work += mu;
      A(arma::span(ir), arma::span::all) = work;
    }
  }
}

// Serial variant of rxMvrandn__() that draws from an already seeded engine.
static void rxMvrandnEng(arma::mat& A, const arma::rowvec& mu, const arma::mat& sigma,
                         const arma::vec& lower, const arma::vec& upper,
                         sitmo::threefry& eng, double a=0.4, double tol=2.05,
                         double nlTol=1e-10, int nlMaxiter=100) {
  int n = A.n_rows;
  int d = mu.n_elem;
  if (n < 1 || d < 1) return;
  if (sigma.is_zero()) {
    if (d == 1) {
      for (int i = 0; i < n; ++i) A[i] = mu(0);
    } else {
      A.zeros();
      A.each_row() += mu;
    }
    return;
  }
  arma::vec low = lower - trans(mu);
  arma::vec up  = upper - trans(mu);
  if (d == 1) {
    double sd = sqrt(sigma(0, 0));
    double l = low(0)/sd;
    double u = up(0)/sd;
    for (int i = 0; i < n; ++i) {
      A[i] = sd*trandn(l, u, eng, a, tol) + mu(0);
    }
  } else {
    arma::mat ret = mvrandn(low, up, sigma, n, eng, a, tol, nlTol, nlMaxiter, 1);
    ret.each_row() += mu;
    // mvrandn() may return fewer rows than requested; the rest are NA
    A.fill(NA_REAL);
    A.rows(0, ret.n_rows - 1) = ret;
  }
}

// Armadillo-only simulation drawing from an already seeded engine; this is the
// in-solve counterpart of rxRmvnA().
static void rxRmvnAEng(arma::mat& A, const arma::rowvec& mu, const arma::mat& sigma,
                       arma::vec& lower, arma::vec& upper, sitmo::threefry& eng,
                       bool isChol=false, double a=0.4, double tol=2.05,
                       double nlTol=1e-10, int nlMaxiter=100) {
  bool trunc = anyFinite(lower) || anyFinite(upper);
  if (trunc) {
    arma::mat sigma0 = sigma;
    if (isChol) {
      sigma0 = trans(trimatu(sigma)) * trimatu(sigma);
    }
    arma::vec lower0 = fillVec(lower, A.n_cols);
    arma::vec upper0 = fillVec(upper, A.n_cols);
    rxMvrandnEng(A, mu, sigma0, lower0, upper0, eng, a, tol, nlTol, nlMaxiter);
  } else {
    rxRmvn2Eng(A, mu, sigma, eng, isChol);
  }
}

void simvar(double *out, int type, int csim, rx_solve* rx) {
  int n = 0;
  if (type == 0) { // eps
    n = rx->neps;
  } else {
    n = rx->neta;
  }
  arma::mat A(&out[0], 1, n, false, true);
  arma::vec lower = getLowerVec(type, rx);
  arma::vec upper = getUpperVec(type, rx);
  arma::rowvec mu(n, arma::fill::zeros);
  arma::mat sigma = getArmaMat(type, csim, rx);

  // simeta()/simeps() run inside the parallel solve, so the draw has to come
  // from this thread's engine (seeded on the main thread by seedEng() and
  // setSeedEng1()).  rxRmvnA() would re-seed with getRxSeed1(), which uses R's
  // RNG and must never be called from an OpenMP worker thread.
  int thread = rx_get_thread(op_global.cores);
  // FIXME? allow changing of a, tol nlTol and nlMaxiter?
  if (thread < 0 || thread >= (int)_engSim.size()) {
    // Not seeded; should not happen during a solve.  Use a per-thread stream
    // rather than reaching for R's RNG off the main thread.
    static thread_local sitmo::threefry engFallback;
    rxRmvnAEng(A, mu, sigma, lower, upper, engFallback, false, 0.4, 2.05, 1e-10, 100);
    return;
  }
  rxRmvnAEng(A, mu, sigma, lower, upper, _engSim[thread], false, 0.4, 2.05, 1e-10, 100);
}
// ---------------------------------------------------------------------------
// rxPreGenEta: pre-generate all nsolve * neta eta draws before the parallel
// solve loop.  Subjects then read from the buffer in simeta() without calling
// rxRmvnA() per subject -- eliminating per-subject Cholesky + draw overhead.
//
// Handles two cases:
//   nOmega == 1: single omega matrix -> generate all nsolve rows in one call
//   nOmega  > 1: per-simulation omega -> generate nsub rows per simulation
// ---------------------------------------------------------------------------
// Each initialization pass (iniSubject() running u_inis) is a new serial on
// its thread; only the first simeta() of a pass reads the subject's
// pre-generated row, so a retry inside the same pass draws a fresh one.
static thread_local unsigned int _etaPreIni = 0;
static thread_local unsigned int _etaPreSeen = 0;
extern "C" void rxEtaPreIniStart(void) { _etaPreIni++; }

// The pre-generated row for this subject, or NULL when this pass already read
// it (or there is no buffer).
static inline double *etaPreRow(rx_solve *rx, rx_solving_options_ind *ind) {
  double *pre = rxGetEtaPre();
  if (!pre || _etaPreSeen == _etaPreIni) return NULL;
  _etaPreSeen = _etaPreIni;
  return pre + (ptrdiff_t)(ind->id) * rx->neta;
}

extern "C" void rxPreGenEta(rx_solve *rx, int ncores) {
  if (rx->neta <= 0 || rxIsZeroOmega()) return;

  int nsolve = (int)((uint32_t)rx->nsim * (uint32_t)rx->nsub);
  int neta   = rx->neta;

  double *buf = rxEtaPreGetOrAlloc(nsolve * neta);
  if (!buf) return; // allocation failure -- fall back to per-subject draws

  arma::vec lower = getLowerVec(1, rx);
  arma::vec upper = getUpperVec(1, rx);
  arma::rowvec mu(neta, arma::fill::zeros);

  if (rxGetNOmega() == 1) {
    // All subjects share the same omega -- one big batch call
    arma::mat A(buf, nsolve, neta, false, true);
    arma::mat sigma = getArmaMat(1, 0, rx);
    rxRmvnA(A, mu, sigma, lower, upper, ncores, false, 0.4, 2.05, 1e-10, 100);
  } else {
    // Per-simulation omega: generate nsub rows for each simulation
    int nsub = (int)rx->nsub;
    int nsim = (int)rx->nsim;
    for (int csim = 0; csim < nsim; csim++) {
      double *ptr = buf + (ptrdiff_t)csim * nsub * neta;
      arma::mat A(ptr, nsub, neta, false, true);
      arma::mat sigma = getArmaMat(1, csim, rx);
      rxRmvnA(A, mu, sigma, lower, upper, 1, false, 0.4, 2.05, 1e-10, 100);
    }
  }
}

extern "C" void simeps(void) {
  rx_solve* rx = &rx_global;
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind->inLhs == 1) { // only change while calculating the lhs
    // In this case the par_ptr will be updated with the new values, but they are out of order
    arma::mat out(1, rx->neps);
    // ind->id  = csub+csim*nsub;
    int csim = std::floor(((double)ind->id)/((double)rx->nsub));
    simvar(&out[0], 0, csim, rx);
    int *svar = rx->svar;
    double *par_ptr = ind->par_ptr;
    for (int j=0; j < rx->neps; j++){
      // The error pointer is updated if needed
      par_ptr[svar[j]] = out[j];
    }
  }
}


extern "C" void simeta(void) {
  rx_solve* rx = &rx_global;
  rx_solving_options_ind* ind = rxThreadInd();
  if (ind != NULL && ind->isIni == 1) { // only initialize at beginning
    double *par_ptr = ind->par_ptr;
    double *row = etaPreRow(rx, ind);
    if (row) {
      // Fast path: read pre-generated row for this subject/sim
      for (int j = 0; j < rx->neta; j++) {
        par_ptr[rx->ovar[j]] = row[j];
      }
    } else {
      // Fallback: draw one MVN sample on the fly (legacy path, or zeroOmega)
      arma::mat out(1, rx->neta);
      int csim = (int)std::floor((double)(ind->id)/((double)rx->nsub));
      simvar(&out[0], 1, csim, rx);
      for (int j = 0; j < rx->neta; j++) {
        par_ptr[rx->ovar[j]] = out[j];
      }
    }
  }
}

// A uniform (0, 1) deviate from this thread's reserved simeta()/simeps()
// engine (see simvar()).
static inline double simUnif() {
  boost::random::uniform_real_distribution<double> d(0.0, 1.0);
  int thread = rx_get_thread(op_global.cores);
  if (thread < 0 || thread >= (int)_engSim.size()) {
    static thread_local sitmo::threefry engFallback;
    return d(engFallback);
  }
  return d(_engSim[thread]);
}

// x limited to the finite ones of lo and hi
static inline double simClamp(double x, double lo, double hi) {
  if (R_FINITE(lo) && x < lo) x = lo;
  if (R_FINITE(hi) && x > hi) x = hi;
  return x;
}

// A standard normal draw truncated to (a, b), on the log scale so a far-tail
// interval does not underflow.
static inline double simTruncStd(double a, double b) {
  double lpa = Rf_pnorm5(a, 0.0, 1.0, 1, 1);
  double lpb = Rf_pnorm5(b, 0.0, 1.0, 1, 1);
  // the interval is too narrow to resolve: take its near end
  if (lpb <= lpa) return R_FINITE(b) ? b : a;
  double u;
  do {
    u = simUnif();
  } while (u <= 0.0 || u >= 1.0);
  // log(pa + u * (pb - pa))
  double lp = lpb + log(u + (1.0 - u) * exp(lpa - lpb));
  return Rf_qnorm5(lp, 0.0, 1.0, 1, 1);
}

// A N(mu, sd^2) draw truncated to (lo, hi); `fallback` when it cannot be drawn.
static inline double simTruncNorm(double mu, double sd, double lo, double hi,
                                  double fallback) {
  if (sd == 0.0 || !R_FINITE(sd)) return simClamp(mu, lo, hi);
  // standardized bounds; an interval in the upper tail is mirrored into the
  // lower one, where the normal CDF does not round to 1
  double a = R_FINITE(lo) ? (lo - mu) / sd : R_NegInf;
  double b = R_FINITE(hi) ? (hi - mu) / sd : R_PosInf;
  bool flip = a > 0.0;
  if (flip) {
    double t = a;
    a = -b;
    b = -t;
  }
  double x = simTruncStd(a, b);
  if (x < a) x = a;
  if (x > b) x = b;
  if (!R_FINITE(x)) return fallback;
  return simClamp(mu + sd * (flip ? -x : x), lo, hi);
}

// Re-simulate only element `k` (0-based) of `cur` from the draw `z` of
// N(0, sigma) (type 0 eps, 1 eta): conditional on the other elements when
// sigma correlates k with them, so the covariance is honored; otherwise z[k].
// Unbounded, the conditional residual comes from z; with a finite bound, z is
// truncated jointly, so the value is drawn from the truncated conditional
// normal instead.
static inline double simOneCond(const double *z, const double *cur, int k,
                                int type, int csim, rx_solve* rx) {
  arma::mat sigma = getArmaMat(type, csim, rx);
  int n = sigma.n_rows;
  if (n == 1) return z[k];
  arma::uvec o(n - 1);
  for (int j = 0, i = 0; j < n; j++) if (j != k) o[i++] = j;
  arma::rowvec c = sigma.row(k);
  arma::rowvec co = c.cols(o);
  if (arma::all(co == 0.0)) return z[k];
  // regression weights, solved and kept on the correlation scale (wr), with
  // the conditioning values scaled by their sd, so widely different variances
  // neither look singular nor overflow
  arma::mat soo = sigma.submat(o, o);
  arma::vec d = arma::sqrt(soo.diag());
  d.elem(arma::find(d <= 0.0)).ones();
  arma::mat r = soo / (d * d.t());
  arma::vec rhs = co.t() / d;
  arma::vec wr;
  if (!arma::solve(wr, r, rhs, arma::solve_opts::no_approx)) {
    wr = arma::pinv(r) * rhs;
  }
  arma::vec lower = getLowerVec(type, rx);
  arma::vec upper = getUpperVec(type, rx);
  if (!anyFinite(lower) && !anyFinite(upper)) {
    double ret = z[k];
    for (int i = 0; i < n - 1; i++) {
      ret += wr[i] * ((cur[o[i]] - z[o[i]]) / d[i]);
    }
    return ret;
  }
  double mu = 0.0;
  for (int i = 0; i < n - 1; i++) mu += wr[i] * (cur[o[i]] / d[i]);
  double sd = sigma(k, k) - arma::dot(rhs, wr);
  sd = sd > 0.0 ? sqrt(sd) : 0.0;
  return simTruncNorm(mu, sd, lower[k], upper[k], z[k]);
}

// Where simeta(n)/simeps(n) index n lands once omega/sigma items are dropped
// before simulation: entry n-1 is the 1-based simulated column, 0 for a dropped
// one.  Empty when unknown.  Set on the main thread before a solve.
static std::vector<int> _simIdx[2];
extern "C" void rxSetSimIdx(int type, const int *idx, int n) {
  rxMemAssign(fixed, _simIdx[type], idx, idx + n);
}

// The 0-based simulated column for index n of type (0 eps, 1 eta), or -1.
static inline int simIdx(int type, int n, int nsim) {
  if (n < 1) return -1;
  const std::vector<int>& m = _simIdx[type];
  if (!m.empty()) {
    if (n > (int)m.size()) return -1;
    n = m[n - 1];
  }
  return (n >= 1 && n <= nsim) ? n - 1 : -1;
}

// simeps(n): re-simulate only EPS n (1-based); the others keep their values.
extern "C" void simepsI(int n) {
  rx_solve* rx = &rx_global;
  rx_solving_options_ind* ind = rxThreadInd();
  int k = simIdx(0, n, rx->neps);
  if (ind->inLhs == 1 && k >= 0) {
    arma::mat out(1, rx->neps);
    int csim = std::floor(((double)ind->id)/((double)rx->nsub));
    simvar(&out[0], 0, csim, rx);
    int *svar = rx->svar;
    double *par_ptr = ind->par_ptr;
    arma::vec cur(rx->neps);
    for (int j = 0; j < rx->neps; j++) cur[j] = par_ptr[svar[j]];
    par_ptr[svar[k]] = simOneCond(&out[0], &cur[0], k, 0, csim, rx);
  }
}

// simeta(n): re-simulate only ETA n (1-based); the others keep their values.
extern "C" void simetaI(int n) {
  rx_solve* rx = &rx_global;
  rx_solving_options_ind* ind = rxThreadInd();
  int k = simIdx(1, n, rx->neta);
  if (ind != NULL && ind->isIni == 1 && k >= 0) {
    double *par_ptr = ind->par_ptr;
    int csim = (int)std::floor((double)(ind->id)/((double)rx->nsub));
    arma::mat out(1, rx->neta);
    double *row = etaPreRow(rx, ind);
    if (row) {
      std::copy(row, row + rx->neta, &out[0]);
    } else {
      simvar(&out[0], 1, csim, rx);
    }
    arma::vec cur(rx->neta);
    for (int j = 0; j < rx->neta; j++) cur[j] = par_ptr[rx->ovar[j]];
    par_ptr[rx->ovar[k]] = simOneCond(&out[0], &cur[0], k, 1, csim, rx);
  }
}

// Fills A with multivariate normal (df=Inf) or t draws
static void rxRmvGen0(NumericMatrix& A, arma::rowvec& mu, arma::mat& sigma,
                      arma::vec& lower, arma::vec& upper, int ncores, bool isChol,
                      double a, double tol, double nlTol, int nlMaxiter, double df) {
  if (!R_FINITE(df)) {
    rxRmvn0(A, mu, sigma, lower, upper, ncores, isChol, a, tol, nlTol, nlMaxiter);
    return;
  }
  arma::mat A0(A.begin(), A.nrow(), A.ncol(), false, true);
  rxRmvt0(A0, mu, sigma, lower, upper, df, isChol, a, tol, nlTol, nlMaxiter);
}

// First (or only) scale matrix of rxRmvnSEXP/rxRmvtSEXP; validates a list of them
static NumericMatrix rxRmvGetSigma0(SEXP sigmaS, bool isSigmaList, List& sigmaList) {
  NumericMatrix sigma0;
  if (!isSigmaList) {
    qassertS(sigma0, "M", "sigma");
    if (Rf_isMatrix(sigmaS)) sigma0 = as<NumericMatrix>(sigmaS);
    return sigma0;
  }
  sigmaList = as<List>(sigmaS);
  if (sigmaList.size() == 0) {
    stop(_("when 'sigma' is a list, it has to have at least 1 element"));
  }
  if (!Rf_isMatrix(sigmaList[0])){
    stop(_("'sigma' must be a list of square symmetric matrices"));
  }
  qassertS(sigmaList[0], "M", "sigma[[0]]");
  sigma0 = as<NumericMatrix>(sigmaList[0]);
  int d  = sigma0.nrow();
  if (d != sigma0.ncol()) {
    stop("'sigma[[0]]' must a square matrix");
  }
  for (int i = sigmaList.size()-1; i--;){
    NumericMatrix sigmaTmp = as<NumericMatrix>(sigmaList[i]);
    if (d != sigmaTmp.nrow() || d != sigmaTmp.ncol()) {
      stop(_("'sigma' list element %d does not match dimension of first matrix"), i+1);
    }
  }
  return sigma0;
}

static CharacterVector rxRmvGetDimnames(NumericMatrix& sigma0) {
  CharacterVector dimnames;
  if (sigma0.hasAttribute("dimnames")){
    List curL = as<List>(sigma0.attr("dimnames"));
    if (!Rf_isNull(curL[0])){
      dimnames = as<CharacterVector>(curL[0]);
    } else {
      dimnames = as<CharacterVector>(curL[1]);
    }
  }
  return dimnames;
}

// mu (zeros when NULL); takes or checks the names against dimnames
static NumericVector rxRmvGetMu(SEXP muS, int d, CharacterVector& dimnames) {
  NumericVector muNV;
  if (Rf_isNull(muS)) {
    muNV = NumericVector(d);
    std::fill(muNV.begin(),muNV.end(), 0);
  } else if (qtest(muS, "I+")) {
    muNV = as<NumericVector>(muS);
  } else {
    qassertS(muS, "R+", "mu");
    muNV = as<NumericVector>(muS);
  }
  if (muNV.size() != d) {
    stop(_("'mu' length must match 'sigma' dimensions"));
  }
  if (!muNV.hasAttribute("names")) return muNV;
  if (dimnames.size() == 0) {
    dimnames = as<CharacterVector>(muNV.attr("names"));
    return muNV;
  }
  CharacterVector dimnames2 = as<CharacterVector>(muNV.attr("names"));
  if (dimnames2.size() != dimnames.size()) stop("malformed 'muNV' 'sigma'");
  for (int i = dimnames2.size(); i--;) {
    if (as<std::string>(dimnames[i]) != as<std::string>(dimnames2[i])) {
      stop("'mu' and 'sigma' names have to have the same order");
    }
  }
  return muNV;
}

// A bound recycled from length 1 to d
static NumericVector rxRmvGetBound(SEXP boundS, int d, const char* msg) {
  NumericVector in = as<NumericVector>(boundS);
  if (in.size() == 1) {
    NumericVector ret(d);
    std::fill(ret.begin(), ret.end(), in[0]);
    return ret;
  }
  if (in.size() != d) stop(msg);
  return in;
}

// Stacks n draws per element of a list of scale matrices
static NumericMatrix rxRmvGenList(List& sigmaList, int n, int d,
                                  arma::rowvec& mu, arma::vec& lower,
                                  arma::vec& upper, int ncores, bool isChol,
                                  double a, double tol, double nlTol,
                                  int nlMaxiter, double df) {
  int sListN = sigmaList.size();
  NumericMatrix retNM(n*sListN, d);
  for (int i = 0; i < sListN; ++i) {
    NumericMatrix Acur(n, d);
    arma::mat sigma=as<arma::mat>(sigmaList[i]);
    rxRmvGen0(Acur, mu, sigma, lower, upper, ncores, isChol,
              a, tol, nlTol, nlMaxiter, df);
    for (int j = 0; j < d; ++j) {
      std::copy(Acur.begin()  + n*j,
                Acur.begin()  + n*(j+1),
                retNM.begin() + n*sListN*j + i*n);
    }
  }
  return retNM;
}

static SEXP rxRmvGenSEXP(SEXP nS,
                         SEXP muS, SEXP sigmaS,
                         SEXP lowerS, SEXP upperS, SEXP ncoresS, SEXP isCholS,
                         SEXP keepNamesS,
                         SEXP aS, SEXP tolS, SEXP nlTolS, SEXP nlMaxiterS,
                         double df){
  bool isSigmaList = (TYPEOF(sigmaS) == VECSXP);
  List sigmaList;
  NumericMatrix A;
  int n=0;
  qassertS(aS, "R1[0,)", "a");
  double a = as<double>(aS);
  qassertS(tolS, "R1[0,)", "tol");
  double tol = as<double>(tolS);
  qassertS(nlTolS, "R1[0,)", "nlTol");
  double nlTol=as<double>(nlTolS);
  qassertS(nlMaxiterS, "X1[0,)", "nlMaxiter");
  int nlMaxiter=as<int>(nlMaxiterS);
  qassertS(lowerS, "R+", "lower");
  qassertS(ncoresS, "X1[1,)", "ncores");
  int ncores = as<int>(ncoresS);
  qassertS(isCholS, "B1", "isChol");
  bool isChol = as<bool>(isCholS);
  qassertS(keepNamesS, "B1", "keepNames");
  bool keepNames = as<bool>(keepNamesS);
  NumericMatrix sigma0 = rxRmvGetSigma0(sigmaS, isSigmaList, sigmaList);
  int d = sigma0.nrow();
  if (Rf_isMatrix(nS)) {
    A = as<NumericMatrix>(nS);
    n = A.nrow();
  } else {
    qassertS(nS, "X1[1,)", "n");
    n = as<int>(nS);
    A = NumericMatrix(n, d);
  }
  CharacterVector dimnames = rxRmvGetDimnames(sigma0);
  arma::rowvec mu = as<arma::rowvec>(rxRmvGetMu(muS, d, dimnames));
  NumericVector lowerNV = rxRmvGetBound(lowerS, d,
                                        "'lower' needs to match the dimension of 'mu' and 'sigma' or be 1");
  NumericVector upperNV = rxRmvGetBound(upperS, d,
                                        "'upper' needs to match the dimension of 'mu' and 'sigma' or be 1");
  for (int i = 0; i < d; ++i) {
    if (upperNV[i] <= lowerNV[i]) {
      stop("'upper[%d]' <= 'lower[%d]'", i+1, i+1);
    }
  }
  arma::vec lower = as<arma::vec>(lowerNV);
  arma::vec upper = as<arma::vec>(upperNV);
  if (isSigmaList) {
    A = rxRmvGenList(sigmaList, n, d, mu, lower, upper, ncores, isChol,
                     a, tol, nlTol, nlMaxiter, df);
  } else {
    arma::mat sigma=as<arma::mat>(sigma0);
    rxRmvGen0(A, mu, sigma, lower, upper, ncores, isChol,
              a, tol, nlTol, nlMaxiter, df);
  }
  if (keepNames && dimnames.size() > 0) {
    A.attr("dimnames") = List::create(R_NilValue, dimnames);
  }
  return as<SEXP>(A);
}

//[[Rcpp::export]]
SEXP rxRmvnSEXP(SEXP nS,
                SEXP muS, SEXP sigmaS,
                SEXP lowerS, SEXP upperS, SEXP ncoresS, SEXP isCholS,
                SEXP keepNamesS,
                SEXP aS, SEXP tolS, SEXP nlTolS, SEXP nlMaxiterS){
  BEGIN_RCPP
    return rxRmvGenSEXP(nS, muS, sigmaS, lowerS, upperS, ncoresS, isCholS,
                        keepNamesS, aS, tolS, nlTolS, nlMaxiterS, R_PosInf);
  END_RCPP
    }

//[[Rcpp::export]]
SEXP rxRmvtSEXP(SEXP nS,
                SEXP muS, SEXP sigmaS, SEXP dfS,
                SEXP lowerS, SEXP upperS, SEXP ncoresS, SEXP isCholS,
                SEXP keepNamesS,
                SEXP aS, SEXP tolS, SEXP nlTolS, SEXP nlMaxiterS){
  BEGIN_RCPP
    qassertS(dfS, "N1(0,]", "df");
  double df = as<double>(dfS);
  return rxRmvGenSEXP(nS, muS, sigmaS, lowerS, upperS, ncoresS, isCholS,
                      keepNamesS, aS, tolS, nlTolS, nlMaxiterS, df);
  END_RCPP
    }

static inline NumericVector rpp_h(int n, double& lambda, double& t0i, double &tmax){
  boost::random::exponential_distribution<double> d(lambda);
  double t0 = t0i;
  NumericVector ret(n);
  for (int i = 0; i < n; ++i){
    t0  += d(_eng[rx_get_thread(op_global.cores)]);
    if (t0 >= tmax){
      while (i < n){
        ret[i++] = tmax;
      }
    } else {
      ret[i] = t0;
    }
  }
  return ret;
}

static inline SEXP wrapRandom(NumericVector ret0, bool randomOrder){
  if (randomOrder){
    IntegerVector r0 = sample(ret0.size(), ret0.size(), false, R_NilValue, false);
    NumericVector ret(ret0.size());
    for (int i = r0.size(); i--;){
      ret[r0[i]] = ret0[i];
    }
    return wrap(ret);
  } else {
    return wrap(ret0);
  }
}

//[[Rcpp::export]]
NumericVector rpp_(SEXP nS, SEXP lambdaS, SEXP gammaS, SEXP probS, SEXP t0S, SEXP tmaxS,
                   SEXP randomOrderS) {
  double t0 = asDouble(t0S, "t0");
  double lambda = asDouble(lambdaS, "lambda");
  int n = asInt(nS, "n");
  bool randomOrder = asBool(randomOrderS, "randomOrder");
  double tmax = asDouble(tmaxS, "tmax");
  seedEng(1);
  if (Rf_isNull(probS)) {
    if (Rf_isNull(gammaS)){
      // Homogenous case
      return wrapRandom(rpp_h(n, lambda, t0, tmax), randomOrder);
    } else {
      double gamma = asDouble(gammaS, "gamma");
      if (gamma == 1.0){
        // Constant dropout
        return wrapRandom(rpp_h(n, lambda, t0, tmax), randomOrder);
      } else {
        int cur = 0;
        NumericVector ret(n);
        std::uniform_real_distribution<double> runif(0.0, 1.0);
        boost::random::exponential_distribution<double> rexp(lambda);
        double ttest;
        while (cur != n){
          ttest = t0 + rexp(_eng[rx_get_thread(op_global.cores)]);
          if (runif(_eng[rx_get_thread(op_global.cores)]) < gamma*pow(ttest/tmax , gamma-1.0)){
            if (ttest >= tmax){
              // Reached the maxumim event, fill with max.
              while (cur != n){
                ret[cur++] = tmax;
              }
            } else {
              ret[cur++] = ttest;
              t0 = ttest;
            }
          }
        }
        return wrapRandom(ret, randomOrder);
      }
    }
  } else {
    // Non homogenous case
    NumericVector ret(n);
    Function prob = as<Function>(probS);
    NumericVector s0;
    NumericVector p0;
    NumericVector u0;// = rxunif_(0.0, 1.0, 2*n, 1);
    if (p0.size() != s0.size()){
      stop(_("'prob' function should return a vector the same length as the input"));
    }
    int cur = 0;
    double tmaxf = t0;
    while (cur != n){
      s0 = rpp_h(2*n, lambda, tmaxf, tmax);
      p0 = prob(s0);
      u0 = rxunif_(0.0, 1.0, 2*n, 1);
      for (int i = 0; i < 2*n; i++){
        if (p0[i] < 0) stop("'prob' function should return values between 0 and 1");
        if (p0[i] > 1) stop("'prob' function should return values between 0 and 1");
        if (u0[i] < p0[i]) {
          double val = s0[i];
          if (val >= tmax){
            // Already reached the maximum event horizon fill with max.
            while (cur != n){
              ret[cur++] = s0[i];
            }
          } else {
            ret[cur++] = s0[i];
            tmaxf = s0[i];
            if (cur == n) break;
          }
        }
      }
    }
    return wrapRandom(ret, randomOrder);
  }
  return R_NilValue;
}


//[[Rcpp::export]]
double rxordSelect(double u, NumericVector cs) {
  unsigned int n = (unsigned int)(cs.size());
  double ret=0.0;
  for (unsigned int i = 0; i < n; i++) {
    if (ret < 1e-6) {
      if (u < cs[i]) {
        ret = (double)(i+1);
      }
    }
  }
  if (ret < 1e-6) ret = (double)(n+1);
  return ret;
}
