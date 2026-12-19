// Calls the kept-record control of the loaded rxode2 library (rxode2AdjKeepCtl, pointer slot 151) the way est does.
#include <Rcpp.h>
#include <dlfcn.h>
using namespace Rcpp;
typedef int (*fCtl)(int, int, const int *);
// [[Rcpp::export]]
int adjKeepCtlCall(std::string so, int what, int sub, Nullable<IntegerVector> lay) {
  void *lib = dlopen(so.c_str(), RTLD_LAZY | RTLD_NOLOAD);
  if (lib == NULL) stop("rxode2 library not loaded");
  fCtl f = (fCtl)dlsym(lib, "rxode2AdjKeepCtl");
  if (f == NULL) stop("entry missing");
  if (lay.isNull()) return f(what, sub, NULL);
  IntegerVector l(lay.get());
  return f(what, sub, l.begin());
}
