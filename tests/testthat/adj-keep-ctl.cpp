// Calls the kept-record control of the loaded rxode2 library (rxode2AdjKeepCtl, pointer slot 151) the way est does,
// and solves each subject through ind_solve(), est's individual solve (the path that keeps a record).
#include <Rcpp.h>
#include <R_ext/Rdynload.h>
#include <dlfcn.h>
#ifdef _OPENMP
#include <omp.h>
#endif
using namespace Rcpp;
typedef int (*fCtl)(int, int, const int *);
typedef void (*fIndSolve)(void *, unsigned int, DL_FUNC, DL_FUNC, DL_FUNC, DL_FUNC, DL_FUNC, int);
typedef void *(*fGetRx)(void);
typedef void *(*fGetOp)(void *);
typedef void (*fSwap)(void *, int *);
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
// ind_solve() of subjects 0 .. nsub - 1 of the solve set up last (rxSolve(.setupOnly = 1L)), with the model's functions
// (cores > 1: est's inner problem, one subject per thread; each thread asks for its own solve's record)
// plain >= 0: the forward method's code, as est's inner problem has it (rxSolve() gives a model with adjoint slots the
// method's adjoint partner: the layout is swapped for a plain solve and back)
// [[Rcpp::export]]
void adjKeepIndSolve(CharacterVector trans, int nsub, std::string so, int cores, int plain = -1) {
  std::string lib = as<std::string>(trans[0]);
  DL_FUNC dydt = R_GetCCallable(lib.c_str(), as<std::string>(trans[3]).c_str());
  DL_FUNC inis = R_GetCCallable(lib.c_str(), as<std::string>(trans[8]).c_str());
  DL_FUNC dydtL = R_GetCCallable(lib.c_str(), as<std::string>(trans[9]).c_str());
  DL_FUNC jdum = R_GetCCallable(lib.c_str(), as<std::string>(trans[10]).c_str());
  DL_FUNC dydtLL = R_GetCCallable(lib.c_str(), as<std::string>(trans[13]).c_str());
  fIndSolve is = (fIndSolve)R_GetCCallable("rxode2", "ind_solve");
  fGetRx gr = (fGetRx)R_GetCCallable("rxode2", "getRxSolve_");
  void *rx = gr();
  void *h = dlopen(so.c_str(), RTLD_LAZY | RTLD_NOLOAD);
  fCtl ctl = (fCtl)dlsym(h, "rxode2AdjKeepCtl");
  void *op = ((fGetOp)dlsym(h, "getSolvingOptions"))(rx);
  fSwap swap = (fSwap)dlsym(h, "rxode2AdjLayoutSwap");
  std::vector<int> lay(16, -1);
  lay[0] = 0; lay[14] = plain;
  if (plain >= 0) swap(op, lay.data());
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores) schedule(static, 1)
#endif
  for (int i = 0; i < nsub; ++i) {
    ctl(2, 1, NULL);
    is(rx, (unsigned int)i, dydtLL, dydtL, jdum, dydt, inis, 2);
    ctl(2, 0, NULL);
  }
  if (plain >= 0) swap(op, lay.data());
}
