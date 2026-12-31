#ifdef IN_PAR_SOLVE
#undef min
#undef max
#include "odeinter.h"
#include "../inst/include/rxTls.h"
#include "adjRecCtx.h"

#include <array>

// AB coefficients [most-recent first]: c[0]*f_n + c[1]*f_{n-1} + ...
static const double ab_coef[8][8] = {
  // AB1 (Euler)
  {1.0, 0, 0, 0, 0, 0, 0, 0},
  // AB2
  {3.0/2, -1.0/2, 0, 0, 0, 0, 0, 0},
  // AB3
  {23.0/12, -4.0/3, 5.0/12, 0, 0, 0, 0, 0},
  // AB4
  {55.0/24, -59.0/24, 37.0/24, -3.0/8, 0, 0, 0, 0},
  // AB5
  {1901.0/720, -1387.0/360, 109.0/30, -637.0/360, 251.0/720, 0, 0, 0},
  // AB6
  {4277.0/1440, -2641.0/480, 4991.0/720, -3649.0/720, 959.0/480, -95.0/288, 0, 0},
  // AB7
  {198721.0/60480, -18637.0/2520, 235183.0/20160, -10754.0/945, 135713.0/20160, -5603.0/2520, 19087.0/60480, 0},
  // AB8
  {16083.0/4480, -1152169.0/120960, 242653.0/13440, -296053.0/13440, 2102243.0/120960, -115747.0/13440, 32863.0/13440, -5257.0/17280}
};

// -- discrete-adjoint recording (method="abs", code 208) --------------------------
// ab_do_steps re-initialises (RK4 startup + fresh f-history) on every call, so each
// call is a self-contained AB integration; calls chain only through y.  We record,
// per call, the ordered step list (y BEFORE each step, dt, and whether it was an
// RK4-startup step or an AB step) plus the call's start/end.  ab_adjoint.cpp reads
// these and runs the exact reverse-mode transpose.  Recompute J/F_p in the backward
// from the recorded y via calc_lhs (RK4 stages are recomputed, not recorded).
struct abRecStep { std::vector<double> y; double t, dt; int isRK4; };
// cx: the snapshot of the on flags and dose history the call was integrated with
// inf: the infusion rates running over the call (records fall only between calls)
struct abRecCall { size_t stepBegin, stepEnd; int order; double t0, t1; std::vector<double> yEnd; int cx = 0;
                   std::vector<double> inf; };
static thread_local bool                  abAdjActive = false;
static thread_local rxAdjRecCtx          *abAdjCx     = NULL;
RX_TLS_OBJ(static, std::vector<int>, abAdjRecCx);   // the snapshot after each record, by sorted position
static thread_local bool                  abAdjRefuse = false;   // expanded model: refuse unreversible records
static thread_local int                   abAdjNbase  = 0;
RX_TLS_OBJ(static, std::vector<abRecStep>, abAdjSteps);
RX_TLS_OBJ(static, std::vector<abRecCall>, abAdjCalls);
// delay() models: the record of the steps rk4s_dde reverses through the history (t0/h per step, the start and end
// states, the record-state snapshots); NULL when not recording
static thread_local rk4s_rec              *abAdjDde    = NULL;
// the base state just before each dose record (by sorted position) when a modeled alag() moves it (the lag term needs
// f(x-) at the landing time, and a replace has lost x-), or with delay() (the jump that arrives later)
RX_TLS_OBJ(static, std::vector<std::vector<double> >, abAdjPre);

static inline void abAdjSavePre(rx_solving_options *op, rx_solving_options_ind *ind, int i, const double *yp) {
  if (!abAdjActive || (op->adjDlagOff < 0 && !op->hasDelay) || !isDose(getEvid(ind, ind->ix[i]))) return;
  if ((int)abAdjPre.size() <= i) rxMemResize(adjointSweep, abAdjPre, i + 1);
  rxMemAssign(adjointSweep, abAdjPre[i], yp, yp + op->adjNbase);
}

// Direct Adams-Bashforth implementation using manual history management.
// Boost's adams_bashforth<N> has accuracy issues with zero_copy_state aliasing.
static inline void ab_do_steps(rx_solving_options_ind *ind, rx_solving_options *op, rxode2_system& sys, zero_copy_state& state, double xp, double xout) {
  int neq = state.size();
  if (neq == 0) return;
  int order = op->MXORDN;
  if (order < 1) order = 1;
  if (order > 8) order = 8;

  double t = xp;
  double dt = op->HMIN > 0.0 ? op->HMIN : 0.0001;
  if (dt <= 0.0) dt = 0.0001;
  if (fabs(xout - xp) / dt >= op->mxstep) {
      dt = fabs(xout - xp) / (double)(op->mxstep - 10);
  }
  int sign = (xout > xp) ? 1 : -1;
  dt = sign * dt;
  // delay(): no step is longer than the smallest delay, so every lookup reads recorded history
  if (ind->delayHistOn && R_FINITE(ind->delayMinT)) {
    double cap = rxDelayStepCap(ind);
    if (cap > 0.0 && fabs(dt) > cap) dt = sign * cap;
  }
  const double fp_tol = std::numeric_limits<double>::epsilon() * op->mxstep *
                        std::max(std::abs(xp), std::abs(xout));

  const double* c = ab_coef[order - 1];

  // Derivative history: hist[0] = most recent f, hist[1] = f_{n-1}, ...
  std::vector<std::vector<double>> hist(order, std::vector<double>(neq, 0.0));
  std::vector<double> ytmp(neq), k1(neq), k2(neq), k3(neq), k4(neq), dxdt(neq);

  // f(y) at tc into d; a delay() lookup at an end of the current step reads the history from that step's side
  // (rk4sDelaySide: 0 without delay())
  auto f_at = [&](double *yv, double *d, double tc) {
    double off = rk4sDelaySide(tc);
    if (off != 0.0) ind->delayTOff += off;
    { zero_copy_state xs(yv, neq), ds(d, neq); sys(xs, ds, tc); }
    if (off != 0.0) ind->delayTOff -= off;
  };
  // RK4 helper: advance y by one step.
  // f_at builds its zero_copy_state objects fresh each time -- assigning to a
  // non-owned state overwrites the pointed-to data, which would corrupt y.
  auto rk4_step = [&](std::vector<double>& y, double tc, double h) {
    f_at(y.data(), k1.data(), tc);
    for (int i = 0; i < neq; i++) ytmp[i] = y[i] + 0.5*h*k1[i];
    f_at(ytmp.data(), k2.data(), tc + 0.5*h);
    for (int i = 0; i < neq; i++) ytmp[i] = y[i] + 0.5*h*k2[i];
    f_at(ytmp.data(), k3.data(), tc + 0.5*h);
    for (int i = 0; i < neq; i++) ytmp[i] = y[i] + h*k3[i];
    f_at(ytmp.data(), k4.data(), tc + h);
    for (int i = 0; i < neq; i++) y[i] += h/6.0*(k1[i] + 2*k2[i] + 2*k3[i] + k4[i]);
  };
  std::vector<double> y0h(ind->delayHistOn ? neq : 0);

  // Copy current state into working vector
  std::vector<double> y(state.data_, state.data_ + neq);
  int initialized = 0;
  int steps_taken = 0;
  int max_steps = op->mxstep;

  // discrete-adjoint: open a call record (this whole ab_do_steps call = one segment).
  size_t _abCallBegin = 0;
  if (abAdjActive) _abCallBegin = abAdjSteps.size();
  // the record state this call is integrated with, for the delay() reverse
  if (abAdjActive && abAdjDde != NULL) rk4sCtxSnap(*abAdjDde, ind, abAdjNbase, op->neq + op->extraCmt);

  while ((sign > 0 && t < xout) || (sign < 0 && t > xout)) {
    double current_dt = dt;
    if ((sign > 0 && t + dt > xout) || (sign < 0 && t + dt < xout)) {
      current_dt = xout - t;
      if (std::abs(current_dt) <= fp_tol) break;
    }

    if (ind->err != 0) { ind->rc[0] = -2019; break; }

    // delay(): a step that ends on a delay breakpoint (where the history jumps) is an RK4 step, and the AB
    // history restarts after it
    bool land = false; double bp = 0.0;
    current_dt = rk4sDdeCap(ind, t, current_dt, &land, &bp);
    bool useRK4 = initialized < order - 1 || land;

    // record this step (y BEFORE it, dt, and its type) for the backward transpose.
    if (abAdjActive) {
      abRecStep _s; _s.t = t; _s.dt = current_dt; _s.isRK4 = useRK4 ? 1 : 0;
      _s.y.assign(y.begin(), y.begin() + abAdjNbase);
      abAdjSteps.push_back(std::move(_s));
      if (abAdjDde != NULL) { abAdjDde->t0.push_back(t); abAdjDde->h.push_back(current_dt); }
    }
    if (ind->delayHistOn) for (int m = 0; m < neq; ++m) y0h[m] = y[m];
    rk4sDelayStep _ds(ind, t, current_dt);

    // Evaluate f at current state
    f_at(y.data(), dxdt.data(), t);

    if (ind->err != 0) { ind->rc[0] = -2019; break; }

    if (land) {
      rk4_step(y, t, current_dt);
      initialized = 0;
    } else if (initialized < order - 1) {
      // Initialization: use RK4 to advance and build history.
      // Store at reversed position so that after all init steps and the first
      // shift, hist[0]=newest .. hist[order-1]=oldest (most-recent-first order).
      hist[order - 2 - initialized].assign(dxdt.begin(), dxdt.end());
      initialized++;
      rk4_step(y, t, current_dt);
    } else {
      // Shift history right to make room for the newest entry at hist[0].
      for (int i = order - 1; i > 0; i--) hist[i] = hist[i-1];
      hist[0].assign(dxdt.begin(), dxdt.end());

      // AB step
      for (int i = 0; i < neq; i++) {
        double sum = 0.0;
        for (int j = 0; j < order; j++) sum += c[j] * hist[j][i];
        y[i] += current_dt * sum;
      }
    }

    if (ind->delayHistOn) {   // the endpoint derivatives read the history from the step's side, as the stages do
      t_dydt _prev = rk4sDsDydt;
      rk4sDsDydt = sys.dydt_;
      rk4s_hist_push(ind, op, rk4sDydtSided, sys.neq_, neq, t, current_dt, y0h.data(), y.data());
      rk4sDsDydt = _prev;
    }
    t = land ? bp : t + current_dt;
    steps_taken++;
    // a state that is no longer finite (a non-finite right-hand side) is the
    // solver's failure, as is the step limit
    bool finite = true;
    for (int i = 0; i < neq; i++) {
      if (!std::isfinite(y[i])) {
        finite = false;
        break;
      }
    }
    if (steps_taken > max_steps || !finite) {
      ind->rc[0] = -2019;
      rxSolverFail(ind);
      break;
    }
    if (ind->err != 0) { ind->rc[0] = -2019; break; }
  }

  // discrete-adjoint: close the call record (start/end time, order, step range, end y).
  // It ends at the record time xout, which the accumulated t reaches within fp_tol.  An
  // interval within fp_tol takes no step but is still a call, so the backward sweep keeps
  // the events at its two ends apart, as the forward solve did.
  if (abAdjActive) {
    abRecCall _c; _c.stepBegin = _abCallBegin; _c.stepEnd = abAdjSteps.size();
    _c.order = order; _c.t0 = xp; _c.t1 = xout;
    _c.yEnd.assign(y.begin(), y.begin() + abAdjNbase);
    _c.inf = std::vector<double>(ind->InfusionRate, ind->InfusionRate + op->neq);
    if (abAdjCx != NULL) {                           // no record falls inside a call
      if (!abAdjCx->on()) abAdjCx->init(ind, op);
      _c.cx = abAdjCx->snap();
    }
    abAdjCalls.push_back(std::move(_c));
  }

  // Write result back to state (yp)
  std::copy(y.begin(), y.end(), state.data_);
}

extern "C" void ind_ab_0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
                            t_dydt c_dydt, t_update_inis u_inis) {
  double t0 = rxSolveClock();
  int i;
  int istate = 1;
  void* ctx = NULL;
  
  neq[1] = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[neq[1]]);
  int eff = rxEffNeq(ind, op);
  neq[0] = eff;
  
  double xout;
  int localBadSolve = 0;
  
  if (!iniSubject(neq[1], 0, ind, op, rx, u_inis)) return;
  
  double xp = getAllTimes(ind, 0);
  ind->solvedIdx = 0;
  
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  rxode2_system sys(c_dydt, neq, ind);
  // delay() history: every step is recorded (rk4s_hist_push); one right-hand side evaluation learns the
  // smallest delay, which caps the step
  ind->delayHistOn = op->hasDelay;
  ind->delayHistN  = 0;
  rk4sDdeReset();
  ind->delayT0     = xp;
  ind->delayMinT   = R_PosInf;
  ind->delayMaxT   = 0.0;
  ind->delayWarmed = 0;
  if (ind->delayHistOn && neqOde > 0) {
    std::vector<double> _wu(neq[0]);
    c_dydt(neq, xp, getSolve(0), _wu.data());
    ind->delayWarmed = 1;
  }
  double *yp;
  
  for(i = 0; i < ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
    _growSolveIfNeeded(ind, op, i, 1);
    yp   = getSolve(i);
    xout = ind->timeThread[ind->ix[i]];
    
    if (getEvid(ind, ind->ix[i]) != 3 && !isSameTime(xout, xp)) {
      if (ind->err){
        ind->rc[0] = -1000;
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx)) {
            if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
              preSolve(op, ind, xp, ind->extraDoseNewXout, yp);

              if (neqOde > 0) {
                  zero_copy_state state(yp, neqOde);
                  ab_do_steps(ind, op, sys, state, xp, ind->extraDoseNewXout);
              }

              copyLinCmt(neq, ind, op, yp);
              const char* err_msg = "ab failed";
              postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 7, true, ind, op, rx);
              if (*(ind->rc) < 0) localBadSolve = 1;
              xp = ind->extraDoseNewXout;
            }
            if (!localBadSolve && abAdjRefuse) {
              // a pushed compartment-off record: the backward reconstructs the
              // events from the event table only, so it would miss its costate
              // cut (an error, not a wrong adjoint)
              int _wx, _cx, _w100x, _wIx, _w0x;
              getWh(ind->extraDoseEvid[ind->extraDoseTimeIdx[ind->idxExtra]], &_wx, &_cx, &_w100x, &_wIx, &_w0x);
              if (_w0x == EVID0_OFF) {
                rxErrSetExt(ind, rxExtErrAdjRecord);
                if (ind->rc[0] == 0) ind->rc[0] = -2021;
                localBadSolve = 1;
#pragma omp atomic write
                op->badSolve = 1;
              }
            }
            if (!localBadSolve) {
              rxApplyNextExtraDose(ind, neq, yp, xout);
              istate = 1;
              xp = ind->extraDoseNewXout;
            }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          
          if (neqOde > 0) {
              zero_copy_state state(yp, neqOde);
              ab_do_steps(ind, op, sys, state, xp, xout);
          }
          
          copyLinCmt(neq, ind, op, yp);
          const char* err_msg = "ab failed";
          postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 7, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    // a compartment-off record of a compartment with a modeled lag time: a
    // lagged dose that lands while it is off switches it on at a moving time,
    // whose transversality is not reversed (an error, not a wrong adjoint)
    if (!localBadSolve && abAdjActive && op->adjDlagOff >= 0 && isDose(getEvid(ind, ind->ix[i]))) {
      int _wx, _cx, _w100x, _wIx, _w0x; getWh(getEvid(ind, ind->ix[i]), &_wx, &_cx, &_w100x, &_wIx, &_w0x);
      if (_w0x == EVID0_OFF && _cx >= 0 && _cx < op->adjNbase &&
          rxAdjOffRefused(op, ind, neq[1], xout, yp, _cx, op->adjNbase, op->adjNp, eff, false)) {
        rxErrSetExt(ind, rxExtErrAdjRecord);
        if (ind->rc[0] == 0) ind->rc[0] = -2021;
        localBadSolve = 1;
#pragma omp atomic write
        op->badSolve = 1;
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      abAdjSavePre(op, ind, i, yp);
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(istate), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        if (ind->delayHistOn) {   // a delay() model's steady state also records its history
          handleSSDelay(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                        xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        } else {
          handleSS(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                   xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        }
        istate = 1;
        xp = xout;
      }
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (abAdjActive && abAdjCx != NULL) {
        if (!abAdjCx->on()) abAdjCx->init(ind, op);
        int _k = abAdjCx->snap();
        while ((int)abAdjRecCx.size() <= i) abAdjRecCx.push_back(_k);
        abAdjRecCx[i] = _k;
      }
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_ab(rx_solve *rx, int solveid,
                          t_dydt c_dydt, t_update_inis u_inis){
  rx_solving_options *op = rx->op;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;
  ind_ab_0(rx, op, solveid, neq, c_dydt, u_inis);
}

extern "C" void par_ab(rx_solve *rx){
  rx_solving_options *op = rx->op;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim*nsub);
  
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(cores)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++){
    int neq[2];
    neq[0] = op->neq;
    neq[1] = 0;
    // rx->ordId walks positions (sortIds); the drivers take subject ids.
    int _id = rx->ordId[solveid] - 1;
    setSeedEng1(seed0 + _id);
    RX_PAR_SUBJECT(rx, op, _id, ind_ab_0(rx, op, _id, neq, dydt, update_inis);)
  }
  // close the per-subject seed block: the loop consumed nsolve seeds, not
  // cores, and the next solve must not re-use any of them
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
}

extern "C" void ab_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind) {
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;

  rxode2_system sys(dydt, neq, ind);

  if (neqOde > 0) {
      zero_copy_state state(yp, neqOde);
      ab_do_steps(ind, op, sys, state, *xp, xout);
      if (ind->rc[0] < 0) {
          *istate = -1;
          return;
      }
  }
  *xp = xout;
  *istate = 1;
}

#endif // IN_PAR_SOLVE
