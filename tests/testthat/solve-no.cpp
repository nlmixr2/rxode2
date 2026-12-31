// rxode2IndSolveNo() of the first subject, found by its name in the pointer table as rxode2lincmt does
#include <Rcpp.h>
#include <rxode2ptr.h>
extern "C" {
iniRxode2ptr
}
typedef unsigned int (*no_f)(rx_solving_options_ind *);
// [[Rcpp::export]]
double solveNo(SEXP ptrs) {
  iniRxodePtrs0(ptrs);
  Rcpp::List p(ptrs);
  no_f no = (no_f) R_ExternalPtrAddrFn(p["rxode2IndSolveNo"]);
  return no(getSolvingOptionsInd(getRxSolve_(), 0));
}
