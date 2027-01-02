// The GPU solve's workspaces, and filling and integrating request rows on the host.
// Body of gpu_solve.cpp, #included once there.
#ifndef RXODE2_GPU_WORK_H
#define RXODE2_GPU_WORK_H

// par_gpu() runs on the main thread.  ind_solve() and steady state run one
// subject at a time on any thread: each thread slot has a workspace for each,
// sized at solve setup (rxGpuSolveWorkers()), since a steady-state leg runs
// inside an ind_solve() subject.  Everything is freed with the GPU setup and
// when the package unloads (rxGpuSolveFreeAll()).
static rxGpuWork rxGpuParWork;
static std::vector<rxGpuWork> rxGpuOneWork, rxGpuSsWork;

// One subject's workspace from pool: its thread slot's, or the caller's own
static rxGpuWork *rxGpuOneWorkFor(rx_solving_options *op, rxGpuWork &local,
                                  std::vector<rxGpuWork> &pool) {
  int t = rx_get_thread(op->cores);
  rxGpuWork *w = (t >= 0 && (size_t)t < pool.size()) ? &pool[(size_t)t] : &local;
  w->ensure(1, true, false);
  return w;
}

// Solve setup (single threaded): a workspace for each of n thread slots
extern "C" void rxGpuSolveWorkers(int n) {
  rxGpuSolveCfg.slots = n;
  if (n > 0 && (size_t)n > rxGpuOneWork.size()) rxMemResize(gpuSlotWork, rxGpuOneWork, (size_t)n);
  if (n > 0 && (size_t)n > rxGpuSsWork.size()) rxMemResize(gpuSlotWork, rxGpuSsWork, (size_t)n);
}

// Free every GPU solve buffer (clearing the setup, unloading the package)
extern "C" void rxGpuSolveFreeAll(void) {
  rxGpuParWork.release();
  std::vector<rxGpuWork>().swap(rxGpuOneWork);
  std::vector<rxGpuWork>().swap(rxGpuSsWork);
  std::vector<double>().swap(rxGpuSolveCfg.od);
  std::vector<int>().swap(rxGpuSolveCfg.oi);
  std::string().swap(rxGpuSolveCfg.key);
  rxGpuSolveCfg.on = 0;
  rxGpuSolveCfg.armed = 0;
  rxGpuSolveCfg.slots = 0;
  rxGpuSolveCfg.round = NULL;
  rxGpuSolveCfg.timeline = NULL;
  rxGpuSolveCfg.cl = NULL;
}

// Host bytes of a GPU solve with layout d (dims[RXG_D_NSUB] slots), for
// rxMemoryGpuComponents_(): out[0] the round's request buffers and subject
// table (gpuHostWork), out[1] the host build's integrator state per slot
// (gpuHostState; CPU backend only), out[2] the per-thread one-subject
// workspaces of ind_solve() and steady state (gpuSlotWork), out[3] the
// timeline rows and offsets (gpuTimeline; 0 without timelines)
extern "C" void rxGpuHostBytes(const int *d, int opencl, int threads, double *out) {
  const double rows = (double)d[RXG_D_NSUB];
  // y and ir (doubles) and on (ints) are state wide
  const double req = (2.0*d[RXG_D_NEQ1] + d[RXG_D_RD] + 2.0*d[RXG_D_NPAR1] +
                      d[RXG_D_NLHS1])*sizeof(double) +
    ((double)d[RXG_D_RI] + d[RXG_D_NEQ1])*sizeof(int);
  const double st = ((double)d[RXG_D_AD] + d[RXG_D_HHDR])*sizeof(double) +
    (double)d[RXG_D_AI]*sizeof(int) +
    (d[RXG_D_DELAY] ? (double)d[RXG_D_HCAP]*d[RXG_D_HREC]*sizeof(double) : 0.0);
  // q and q2, and the subject, active and map tables
  out[0] = rows*(2.0*req + sizeof(rxGpuSub) + 2.0*sizeof(int));
  out[1] = opencl ? 0.0 : rows*st;
  // rxGpuSolveWorkers(): two pools with a workspace per slot, each thread's
  // holding one row of requests and integrator state; and a timeline's
  // fallback (a subject solved alone) holds one more per thread while it runs
  out[2] = 2.0*(rows > threads ? rows : (double)threads)*sizeof(rxGpuWork) +
    (d[RXG_D_NROW] > 0 ? 3.0 : 2.0)*threads*(2.0*req + st);
  out[3] = d[RXG_D_NROW] > 0 ?
    (double)d[RXG_D_NROW]*req + (rows + 1.0)*sizeof(int) : 0.0;
}

// Parameters at the interval ends: the line through (1/4, a) and (3/4, b)
// at 0 and 1 when they differ (covType 1), else constant
static void rxGpuLinePar(rx_solving_options_ind *ind, int npar, double *p0,
                         double *p1) {
  for (int j = 0; j < npar; j++) {
    double a = p0[j], b = ind->par_ptr[j];
    if (a != b) {
      p0[j] = 1.5*a - 0.5*b;
      p1[j] = 1.5*b - 0.5*a;
    } else {
      p1[j] = a;
    }
  }
}

// delay() pre-history: the initial condition, as _rxDelayIni() reads it
static void rxGpuDelayIni(rx_solving_options_ind *ind, rx_solving_options *op,
                          int neq, double *rd) {
  for (int j = 0; j < neq; j++) {
    rd[RXGS_RD_INI + j] =
      (j < ind->delayIniN) ? ind->delayIni[j] : op->inits[j];
  }
}

// Fill request row r: subject state sub integrates yp from xp to xout
static void rxGpuFillReq(rxGpuReq &q, int r, int sub, int init, double h,
                         rx_solve *rx, rx_solving_options *op,
                         rx_solving_options_ind *ind, const double *yp,
                         double xp, double xout) {
  const int *d = rxGpuSolveCfg.dims;
  // the device layout bounds every row
  int neq = op->neq, npar = rx->npars, nlhs = op->nlhs;
  if (neq > d[RXG_D_NEQ1]) neq = d[RXG_D_NEQ1];
  if (npar > d[RXG_D_NPAR1]) npar = d[RXG_D_NPAR1];
  if (nlhs > d[RXG_D_NLHS1]) nlhs = d[RXG_D_NLHS1];
  // yp holds the subject's effective states (setIndNeqOverride(), as
  // nlmixr2est's prediction solves use); the states past them are not fed
  // back into the leading ones, so they start at zero and are discarded
  int eff = rxEffNeq(ind, op);
  if (eff > neq) eff = neq;
  double *y = &q.y[(size_t)r*d[RXG_D_NEQ1]];
  for (int j = 0; j < eff; j++) y[j] = yp[j];
  for (int j = eff; j < neq; j++) y[j] = 0.0;
  double *ir = &q.ir[(size_t)r*d[RXG_D_NEQ1]];
  int *on = &q.on[(size_t)r*d[RXG_D_NEQ1]];
  for (int j = 0; j < neq; j++) {
    ir[j] = ind->InfusionRate ? ind->InfusionRate[j] : 0.0;
    on[j] = ind->on ? ind->on[j] : 1;
  }
  double *pl = &q.pl[(size_t)r*d[RXG_D_NLHS1]];
  for (int j = 0; j < nlhs; j++) pl[j] = ind->lhs ? ind->lhs[j] : NA_REAL;
  // parameters and covariates a quarter and three quarters of the way in
  // (inside the interval, away from the records at its ends, which may be
  // doses carrying other covariates): different values mean linear
  // interpolation, extended to both ends (covType 1); equal values are
  // constant (locf, nocb, midpoint, or no change)
  double *p0 = &q.p0[(size_t)r*d[RXG_D_NPAR1]];
  double *p1 = &q.p1[(size_t)r*d[RXG_D_NPAR1]];
  rxParAtQuarters(ind, rx, xp, xout, npar, p0);
  rxGpuLinePar(ind, npar, p0, p1);
  int covType = 1;
  double *rd = &q.rd[(size_t)r*d[RXG_D_RD]];
  rd[RXGS_RD_T0] = xp;
  rd[RXGS_RD_T1] = xout;
  rd[RXGS_RD_H] = h;
  rd[RXGS_RD_SHIFT] = ind->curShift;
  rd[RXGS_RD_TPK] = _rxPkTime(0.5*(xp + xout) + ind->curShift, ind->id, rx);
  rd[RXGS_RD_LAMBDA] = ind->lambda;
  rd[RXGS_RD_YJ] = ind->yj;
  rd[RXGS_RD_HI] = ind->logitHi;
  rd[RXGS_RD_LOW] = ind->logitLow;
  // the subject's sticky tolerance factor (atolRtolFactorC_()), read every
  // request so a change between rounds applies to the next one
  rd[RXGS_RD_TOLF] = ind->tolFactor;
  // yp already holds the doses at the first time
  if (d[RXG_D_DELAY]) rxGpuDelayIni(ind, op, neq, rd);
  int *ri = &q.ri[(size_t)r*d[RXG_D_RI]];
  ri[RXGS_RI_SUB] = sub;
  ri[RXGS_RI_COV] = covType;
  ri[RXGS_RI_NONMEM] = rx->nonmem;
  ri[RXGS_RI_INIT] = init;
}

// One request integrated now on the host (steady state, ind_solve())
static int rxGpuHostOne(rxGpuReq &q, rxGpuHostState &st, double *yp,
                        int neq, double *h) {
  const int *d = rxGpuSolveCfg.dims;
  int n = 1, nt = 1;
  rxGpuSolveCfg.round(&n, &nt, RXG_HOST_ARGS(q, st));
  if (neq > d[RXG_D_NEQ1]) neq = d[RXG_D_NEQ1];
  for (int j = 0; j < neq; j++) yp[j] = q.y[j];
  if (h != NULL) *h = q.rd[RXGS_RD_H];
  return q.ri[RXGS_RI_ISTATE];
}

// _rxSolveOneInterval() of a GPU method: steady state and other synchronous
// integrations, with a fresh integrator state
extern "C" void gpu_solveWith1Pt(int *neq, double *yp, double *xp, double xout,
                                 int *istate, rx_solving_options *op,
                                 rx_solving_options_ind *ind) {
  if (!rxGpuSolveCfg.on || rxGpuSolveCfg.round == NULL) {
    *istate = -3;
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    return;
  }
  rx_solve *rx = getRxSolve_();
  if (rxGpuSolveCfg.dims[RXG_D_DELAY]) {
    // the delay() history would restart every interval
    rxSolveWarnPush(ind->id, "steady state is not supported with delay() by the GPU methods");
    *istate = -3;
    if (ind->rc[0] == 0) ind->rc[0] = -2019;
    return;
  }
  if (op->neq > 0) {
    rxGpuWork local;
    rxGpuWork *w = rxGpuOneWorkFor(op, local, rxGpuSsWork);
    rxGpuReq &q = w->q;
    rxGpuHostState &st = w->st;
    rxGpuFillReq(q, 0, 0, RXGS_INIT_ALL, 0.0, rx, op, ind, yp, *xp, xout);
    int r = rxGpuHostOne(q, st, yp, rxEffNeq(ind, op), NULL);
    if (r != 2) {
      *istate = r;
      if (ind->rc[0] == 0) ind->rc[0] = -2019;
      return;
    }
  }
  (void)neq; // neq[0] is rxEffNeq(ind, op)
  *xp = xout;
  *istate = 1;
}

#endif // RXODE2_GPU_WORK_H
