// Drives the kept-record C entries of the loaded rxode2 library (rxStepRec.cpp) the way est's inner solve does:
// a solve that keeps its record, one that fails, a control call that lets the subject replay.
#include <Rcpp.h>
#include <dlfcn.h>
using namespace Rcpp;
typedef void (*fBegin)(int, int);
typedef void *(*fHandle)(void);
typedef void (*fSegBegin)(void *, double, const double *);
typedef void (*fAccept)(void *, double, double);
typedef void (*fSegEnd)(void *, double, const double *, int, int);
typedef void (*fEnd)(int, int);
typedef void (*fCtl)(int, int, const int *);
typedef int (*fAsk)(int, int);
static fBegin pBegin; static fHandle pHandle; static fSegBegin pSegBegin; static fAccept pAccept;
static fSegEnd pSegEnd; static fEnd pEnd; static fCtl pCtl; static fAsk pAsk;
// one subject's solve of two base states with one accepted step; ok = 0: the solve failed
static void solve(int sub, int ok) {
  const double y0[2] = {1.0, 0.0}, y1[2] = {0.5, 0.25};
  pBegin(2, 1);
  void *h = pHandle();
  pSegBegin(h, 0.0, y0);
  pAccept(h, 0.0, 1.0);
  pSegEnd(h, 1.0, y1, 2, 1);
  pEnd(sub, ok);
}
// [[Rcpp::export]]
IntegerVector stepRecPendingDrive(std::string so) {
  void *lib = dlopen(so.c_str(), RTLD_LAZY | RTLD_NOLOAD);
  if (lib == NULL) stop("rxode2 library not loaded");
  pBegin = (fBegin)dlsym(lib, "rxStepRecBegin"); pHandle = (fHandle)dlsym(lib, "rxStepRecHandle");
  pSegBegin = (fSegBegin)dlsym(lib, "rxStepRecSegBegin"); pAccept = (fAccept)dlsym(lib, "rxStepRecAccept");
  pSegEnd = (fSegEnd)dlsym(lib, "rxStepRecSegEnd"); pEnd = (fEnd)dlsym(lib, "rxStepRecEnd");
  pCtl = (fCtl)dlsym(lib, "rxStepKeepCtl"); pAsk = (fAsk)dlsym(lib, "rxStepKeepAsk");
  if (!pBegin || !pHandle || !pSegBegin || !pAccept || !pSegEnd || !pEnd || !pCtl || !pAsk) stop("entry missing");
  int lay[16] = {0}; lay[1] = 2;
  pCtl(0, 2, NULL); pCtl(1, 0, lay); pCtl(2, 1, NULL);
  IntegerVector out(6);
  solve(0, 1); out[0] = pAsk(5, 0);                      // kept
  solve(0, 0); out[1] = pAsk(5, 0);                      // failed solve: older record dropped
  pCtl(3, 0, lay); out[2] = pAsk(5, 0);                  // nothing stale flushed
  solve(0, 1); out[3] = pAsk(5, 0);                      // kept again
  pCtl(3, 0, lay); out[4] = pAsk(6, 0) > 0 ? 1 : 0;      // flushed
  solve(1, 1); solve(0, 0); out[5] = pAsk(5, 1);         // other subject kept
  pCtl(2, 0, NULL); pCtl(1, 0, NULL); pCtl(4, -1, NULL);
  return out;
}
