// Drives the kept-record C entries of the loaded rxode2 library (rxStepRec.cpp) the way est's inner solve does:
// a solve that keeps its record, one that fails, a control call that lets the subject replay.
#include <Rcpp.h>
#include <dlfcn.h>
#include <thread>
#include <future>
using namespace Rcpp;
typedef void (*fBegin)(int, int);
typedef void *(*fHandle)(void);
typedef void (*fSegBegin)(void *, double, const double *, int);
typedef void (*fAccept)(void *, double, double);
typedef void (*fSegEnd)(void *, double, const double *, int, int);
typedef void (*fEnd)(int, int);
typedef void (*fCtl)(int, int, const int *);
typedef int (*fAsk)(int, int);
typedef void (*fSpend)(int, bool);
typedef void (*fKey)(void *, int, const double *, int);
typedef void *(*fGet)(int, int, const double *, size_t);
static fKey pKey; static fGet pGet;
static const double key0[2] = {1.0, 2.0};
static int lay[16] = {0, 2};
static fBegin pBegin; static fHandle pHandle; static fSegBegin pSegBegin; static fAccept pAccept;
static fSegEnd pSegEnd; static fEnd pEnd; static fCtl pCtl; static fAsk pAsk; static fSpend pSpend;
// one subject's solve of two base states with one accepted step; ok = 0: the solve failed
static void solve(int sub, int ok) {
  const double y0[2] = {1.0, 0.0}, y1[2] = {0.5, 0.25};
  pBegin(2, 1);
  void *h = pHandle();
  pKey(h, 213, key0, 2);
  pSegBegin(h, 0.0, y0, 2);
  pAccept(h, 0.0, 1.0);
  pSegEnd(h, 1.0, y1, 2, 1);
  pEnd(sub, ok);
}
// resolve the entries of the loaded library; stops when one is missing
static void bindEntries(void *lib) {
  pBegin = (fBegin)dlsym(lib, "rxStepRecBegin"); pHandle = (fHandle)dlsym(lib, "rxStepRecHandle");
  pSegBegin = (fSegBegin)dlsym(lib, "rxStepRecSegBegin"); pAccept = (fAccept)dlsym(lib, "rxStepRecAccept");
  pSegEnd = (fSegEnd)dlsym(lib, "rxStepRecSegEnd"); pEnd = (fEnd)dlsym(lib, "rxStepRecEnd");
  pCtl = (fCtl)dlsym(lib, "rxStepKeepCtl"); pAsk = (fAsk)dlsym(lib, "rxStepKeepAsk");
  pSpend = (fSpend)dlsym(lib, "_Z15rxStepKeepSpendib");   // (rxStepKeepSpend(int, bool): C++)
  pKey = (fKey)dlsym(lib, "rxStepRecKey"); pGet = (fGet)dlsym(lib, "_Z13rxStepKeepGetiiPKdm");   // (C++)
  if (!pKey || !pGet) stop("key entry missing");
  if (!pBegin || !pHandle || !pSegBegin || !pAccept || !pSegEnd || !pEnd || !pCtl || !pAsk) stop("entry missing");
}
// keeping, failing, flushing and the threads that end or race while the record is kept
static void scenarioKeepAndFlush(IntegerVector &out) {
  solve(0, 1); out[0] = pAsk(5, 0);                      // kept
  solve(0, 0); out[1] = pAsk(5, 0);                      // failed solve: older record dropped
  pCtl(3, 0, lay); out[2] = pAsk(8, 0);                  // replay authorization flushed, nothing stale to replay
  solve(0, 1); out[3] = pAsk(5, 0);                      // kept again
  pCtl(3, 0, lay); out[4] = pAsk(8, 0);                  // authorization itself flushes the record (no query before)
  out[5] = pAsk(6, 0) > 0 ? 1 : 0;                       // bytes reported
  solve(1, 1); solve(0, 0); out[6] = pAsk(5, 1);         // other subject kept
  pCtl(3, 0, lay); out[7] = pAsk(8, 0);                  // subject 0's slot invalidated by the later failure
  // an older record held by another thread (pending there) is superseded by a failure here
  pCtl(0, 2, NULL);
  std::thread([] { solve(0, 1); }).join();
  solve(0, 0);
  pCtl(3, 0, lay); out[8] = pAsk(8, 0);
  // worker threads that ended leave no thread record behind
  int before = pAsk(9, 0);
  for (int i = 0; i < 6; ++i) std::thread([] { solve(1, 1); }).join();
  out[9] = pAsk(9, 0) - before;
  // the ended worker's pending record was handed to its slot
  pCtl(3, 1, lay); out[10] = pAsk(8, 1);
  // many threads ask the slot's validity while another publishes (a race detector would flag a plain bool)
  std::thread w([] { for (int i = 0; i < 200; ++i) { solve(0, 1); solve(1, 1); } });
  long sum = 0; for (int i = 0; i < 20000; ++i) sum += pAsk(5, 0);
  w.join();
  // ... and the ended writer's last record of subject 0 reached its slot
  pCtl(3, 0, lay); out[11] = sum >= 0 && pAsk(8, 0) == 1;
}
// a record handed out after a failure, a spent record and the method and point of a record
static void scenarioHandOut(IntegerVector &out) {
  // a record pending on a live thread is not reported kept once a later solve of the subject failed elsewhere
  pCtl(0, 2, NULL);
  std::promise<void> solved, failed; std::promise<int> asked;
  std::thread a([&] {
    solve(0, 1); solved.set_value(); failed.get_future().wait(); asked.set_value(pAsk(5, 0));
  });
  solved.get_future().wait(); solve(0, 0); failed.set_value();
  out[12] = asked.get_future().get(); a.join();
  // a record spent by the gradient is not replaced by an older one still pending on another thread
  out[13] = NA_INTEGER;
  if (pSpend != NULL) {
    pCtl(0, 2, NULL);
    std::promise<void> older, spent; std::promise<int> done;
    std::thread b([&] { solve(0, 1); older.set_value(); spent.get_future().wait(); solve(1, 1); done.set_value(0); });
    older.get_future().wait();
    solve(0, 1); solve(1, 1);   // a newer record of subject 0 reaches its slot ...
    pSpend(0, true); spent.set_value();   // ... and is replayed; then the older one is handed over
    done.get_future().get(); b.join();
    pCtl(3, 0, lay); out[13] = pAsk(8, 0);
  }
  // nor by the subject's own latest one, still pending when it was spent
  out[15] = NA_INTEGER;
  if (pSpend != NULL) {
    pCtl(0, 2, NULL); solve(0, 1); pSpend(0, false);
    pCtl(3, 0, lay); out[15] = pAsk(8, 0);
  }
  // an allowed record is handed out only to the method and point it was made at
  pCtl(0, 2, NULL); solve(0, 1); pCtl(3, 0, lay);
  const double key1[2] = {1.0, 2.5};
  out[14] = pGet(0, 213, key0, 2) != NULL && pGet(0, 236, key0, 2) == NULL && pGet(0, 213, key1, 2) == NULL;
}
// [[Rcpp::export]]
IntegerVector stepRecPendingDrive(std::string so) {
  void *lib = dlopen(so.c_str(), RTLD_LAZY | RTLD_NOLOAD);
  if (lib == NULL) stop("rxode2 library not loaded");
  bindEntries(lib);
  pCtl(0, 2, NULL); pCtl(1, 0, lay); pCtl(2, 1, NULL);
  IntegerVector out(16);
  scenarioKeepAndFlush(out);
  scenarioHandOut(out);
  pCtl(2, 0, NULL); pCtl(1, 0, NULL); pCtl(4, -1, NULL);
  return out;
}
