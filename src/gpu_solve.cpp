#ifdef IN_PAR_SOLVE
#include <chrono>
// Batched solving with the device integrators (methods gpuT54, gpuVern76,
// gpuRos54p and the device AutoSwitch composites, codes 110-114).
//
// Events stay on the host.  Each subject runs rxode2's per-subject loop
// (ind_euler_0()'s, with the same helpers) as a resumable state machine that
// stops whenever it needs y integrated over [xp, xout].  A round integrates
// every waiting subject at once: an OpenCL kernel launch (src/gpu_opencl.c)
// or, for the CPU backend, the same round built as host C (rxg_host_round()
// of the model's host library).  Then the subjects resume.
//
// Up to op->cores subjects are in flight, one per "slot".  A slot owns the
// per-thread scratch of _setIndPointersByThread() (rx_get_thread() returns
// the slot through setRxThreadId()), so a subject keeps its infusion rates,
// pending doses and random-number stream while it waits; op->cores is the
// batch size during this solve (R sets it) and the OpenMP team is
// rxGpuSolveCfg.threads.  Steady state integrates synchronously on the host
// with the same stepper (gpu_solveWith1Pt()).
#include "gpu_opencl.h"
#include "../inst/include/rxMemAlloc.h"

extern "C" void setRxThreadId(int id);
extern "C" void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);
extern "C" double _rxPkTime(double t, unsigned int id, rx_solve *rx);

#include "gpu_types.h"
#include "parQuarters.h"
#include "gpu_work.h"
#include "gpu_subject.h"

// One subject solved alone on the host (ind_solve(), eg nlmixr2's
// per-subject solves)
extern "C" void ind_gpu(rx_solve *rx, int solveid, t_dydt c_dydt,
                        t_update_inis u_inis) {
  (void)c_dydt; (void)u_inis;
  rx_solving_options *op = rx->op;
  if (!rxGpuSolveCfg.on || rxGpuSolveCfg.round == NULL) {
    // may run on a team thread: report through the subject, never R
    rx_solving_options_ind *ind = &(rx->subjects[solveid]);
    ind->rc[0] = -2019;
    return;
  }
  rxGpuWork local;
  rxGpuSolveAlone(rx, solveid, rxGpuOneWorkFor(op, local, rxGpuOneWork));
}

// Batched-solve counters for the benchmarks (.rxGpuSolveStats()): solves,
// rounds, requests, and seconds advancing subjects on the host and in rounds;
// gather (seconds collecting the requests into a round) is part of advance
static struct {
  double solves, rounds, requests, advance, round, gather;
} rxGpuStats = {0, 0, 0, 0, 0, 0};

extern "C" SEXP _rxode2_rxGpuSolveStats(SEXP reset) {
  // coerce before allocating: the result is not protected
  int doReset = Rf_asLogical(reset) == 1;
  SEXP ret = Rf_allocVector(REALSXP, 6);
  double *r = REAL(ret);
  r[0] = rxGpuStats.solves;
  r[1] = rxGpuStats.rounds;
  r[2] = rxGpuStats.requests;
  r[3] = rxGpuStats.advance;
  r[4] = rxGpuStats.round;
  r[5] = rxGpuStats.gather;
  if (doReset) rxGpuStats = {0, 0, 0, 0, 0, 0};
  return ret;
}

// Copy request row sr of src into row dr of dst
static void rxGpuCopyRow(rxGpuReq &dst, int dr, const rxGpuReq &src, int sr) {
  const int *d = rxGpuSolveCfg.dims;
  size_t a = (size_t)dr, b = (size_t)sr;
  memcpy(&dst.y[a*d[RXG_D_NEQ1]], &src.y[b*d[RXG_D_NEQ1]], sizeof(double)*d[RXG_D_NEQ1]);
  memcpy(&dst.rd[a*d[RXG_D_RD]], &src.rd[b*d[RXG_D_RD]], sizeof(double)*d[RXG_D_RD]);
  memcpy(&dst.ri[a*d[RXG_D_RI]], &src.ri[b*d[RXG_D_RI]], sizeof(int)*d[RXG_D_RI]);
  memcpy(&dst.p0[a*d[RXG_D_NPAR1]], &src.p0[b*d[RXG_D_NPAR1]], sizeof(double)*d[RXG_D_NPAR1]);
  memcpy(&dst.p1[a*d[RXG_D_NPAR1]], &src.p1[b*d[RXG_D_NPAR1]], sizeof(double)*d[RXG_D_NPAR1]);
  memcpy(&dst.pl[a*d[RXG_D_NLHS1]], &src.pl[b*d[RXG_D_NLHS1]], sizeof(double)*d[RXG_D_NLHS1]);
  memcpy(&dst.ir[a*d[RXG_D_NEQ1]], &src.ir[b*d[RXG_D_NEQ1]], sizeof(double)*d[RXG_D_NEQ1]);
  memcpy(&dst.on[a*d[RXG_D_NEQ1]], &src.on[b*d[RXG_D_NEQ1]], sizeof(int)*d[RXG_D_NEQ1]);
}

// from a catch (...): the subject on slot k threw (see RX_PAR_SUBJECT); the
// error is recorded for par_solve() to raise and the subject is failed
static void rxGpuSlotFailed(rx_solve *rx, rx_solving_options *op, rxGpuWork &w, int k) {
  rxParCatch();
  rxParSubjectFailed(&(rx->subjects[w.sub[k].id]), op);
}

#include "gpu_timeline.h"

// All subjects in batched rounds
// The rounds; returns 0, or 1 when an OpenCL round failed, which par_gpu()
// raises once the rounds have returned.  Its buffers are the reused
// rxGpuParWork, freed when the GPU setup is cleared.
static int par_gpu0(rx_solve *rx);

extern "C" void par_gpu(rx_solve *rx) {
  if (!rxGpuSolveCfg.on || rxGpuSolveCfg.round == NULL) {
    (Rf_errorcall)(R_NilValue, _("the GPU solver is not set up"));
  }
  if (par_gpu0(rx)) {
    // a subject's recorded error says more than the failed launch
    rxParErrRaise();
    (Rf_errorcall)(R_NilValue, _("an OpenCL round failed"));
  }
}

#include "gpu_rounds.h"


static int par_gpu0(rx_solve *rx) {
  rx_solving_options *op = rx->op;
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim * nsub);
  int nslot = rxGpuSlotCount(rx, nsolve);
  int threads = rxGpuSolveCfg.threads > 0 ? rxGpuSolveCfg.threads : 1;
  uint32_t seed0 = getRxSeed1(op->cores);
  rxGpuWork &w = rxGpuParWork;
  w.ensure(nslot, rxGpuSolveCfg.cl == NULL, true);
  std::vector<rxGpuSub> &sub = w.sub;
  int next = 0;
  for (int k = 0; k < nslot; k++) {
    sub[k].id = rx->ordId[next++] - 1;
    sub[k].st = RXGS_INIT;
    sub[k].req = 0;
    sub[k].row = -1;
    w.active[k] = 1;
  }
  rxGpuStats.solves++;
  int fail;
  if (rxGpuTlSolveOk(rx, nsolve, nslot, rxGpuSolveCfg.dims[RXG_D_NROW])) {
    fail = rxGpuTimelines(rx, op, w, nslot, nsolve, threads, seed0);
  } else {
    fail = rxGpuRounds(rx, op, w, nslot, nsolve, threads, seed0, next);
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  // the rest of the solve (output) runs on the real team, never wider than
  // the pools op->cores sized
  if (threads < op->cores) op->cores = threads;
  return fail;
}

#include "gpu_setup.h"

#endif // IN_PAR_SOLVE
