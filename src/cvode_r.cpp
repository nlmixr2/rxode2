#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include <Rcpp.h>
#include <atomic>

static std::atomic<int> g_cvodeLinSol(1);

extern "C" int getCvodeLinearSolver() {
  return g_cvodeLinSol.load(std::memory_order_relaxed);
}

// Jacobian band (rxControl(band=)) of the model rxSolve() solves, with its
// number of ODE states n; -1 = none (dense).  Set by rxSolve() for the solve.
static std::atomic<int> g_rxBandMl(-1);
static std::atomic<int> g_rxBandMu(-1);
static std::atomic<int> g_rxBandN(-1);

extern "C" int getRxBandMl() {
  return g_rxBandMl.load(std::memory_order_relaxed);
}

extern "C" int getRxBandMu() {
  return g_rxBandMu.load(std::memory_order_relaxed);
}

extern "C" int getRxBandN() {
  return g_rxBandN.load(std::memory_order_relaxed);
}

// Returns the previous c(ml, mu, n) so the caller can restore it.
extern "C" SEXP _rxode2_setRxBand(SEXP ml, SEXP mu, SEXP n) {
  Rcpp::IntegerVector ret = Rcpp::IntegerVector::create(getRxBandMl(), getRxBandMu(), getRxBandN());
  g_rxBandMl.store(Rf_asInteger(ml), std::memory_order_relaxed);
  g_rxBandMu.store(Rf_asInteger(mu), std::memory_order_relaxed);
  g_rxBandN.store(Rf_asInteger(n), std::memory_order_relaxed);
  return ret;
}

//' Set the CVODE linear solver
//'
//' @param type Integer: 1=dense (default), 2=band (dense when there is no band),
//'   3=gmres, 4=bicgstab, 5=tfqmr
//' @return NULL (invisibly)
//' @export
//' @keywords internal
// [[Rcpp::export]]
void setCvodeLinearSolver(int type) {
  g_cvodeLinSol.store(type, std::memory_order_relaxed);
}
