#ifdef IN_PAR_SOLVE
#undef min
#undef max
#include "odeinter.h"
#include "odeintDense.h"
#include "ode_nonautonomous.h"
#include "ros4block.h"
#include "rxStepRec.h"

#include <boost/numeric/odeint/stepper/rosenbrock4.hpp>
#include <boost/numeric/odeint/stepper/rosenbrock4_controller.hpp>
#include <boost/numeric/odeint/stepper/rosenbrock4_dense_output.hpp>
#include <boost/numeric/ublas/vector.hpp>
#include <boost/numeric/ublas/matrix.hpp>


// ros4's system; with the model's analytic Jacobian, its sensitivity layout
// for the block solve
static inline std::pair<rxode2_system, rxode2_system_ros4_second>
rxRos4System(rx_solving_options_ind *ind, t_dydt c_dydt, t_calc_jac jac, int *neq, int neqOde) {
  auto sys = make_rxode2_system_ros4(ind, c_dydt, jac, neq, neqOde);
  if (jac != NULL) {
    const int *pl = rxRos4LayTls;  // a peer's own layout (ind_solve_peer())
    sys.second.blkN = pl != NULL ? pl[0] : rxRos4BlkN;
    sys.second.blkMax = pl != NULL ? pl[1] : rxRos4BlkMax;
  }
  return sys;
}

// One ros4 solve is a segment of the open step record (rxStepRec.h), its accepted steps go there; none is open: nothing
struct ros4Rec {
  void *h = rxStepRecHandle();
  template <class S> void operator()(S &, double t, double dt) const { if (h != NULL) rxStepRecAccept(h, t, dt); }
  void begin(double x0, const double *y, int n) const { if (h != NULL) rxStepRecSegBegin(h, x0, y, n); }
  void end(double x1, const double *y, int n, bool ok) const { if (h != NULL) rxStepRecSegEnd(h, x1, y, n, ok); }
};

extern "C" void ind_ros4_0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
                            t_dydt c_dydt, t_update_inis u_inis) {
  // delay() models solve on the dense segment driver, which records the
  // history on every step, toward observations and key events alike.
  if (op->hasDelay && op->useDense) {
    ind_dop0_dense(rx, op, solveid, neq, c_dydt, u_inis);
    return;
  }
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

  typedef boost::numeric::ublas::vector<double> state_type;
  typedef boost::numeric::ublas::matrix<double> matrix_type;
  typedef rxRosenbrock4 stepper_base_type;
  typedef boost::numeric::odeint::rosenbrock4_controller<stepper_base_type> error_stepper_type;
  error_stepper_type stepper(ind->atol2[0], ind->rtol2[0]);


  typedef boost::numeric::odeint::rosenbrock4_dense_output<error_stepper_type> dense_stepper_type;
  dense_stepper_type dense_stepper(stepper);
  bool stepper_initialized = false;
  rxStepKeeper keep; // how each segment starts
  keep.scalarTol = true;
  // ros4 restarts after a dose: on a stiff transient its L-stable step accepts
  // a kept step far longer than the relaxation it skips (Robertson)
  keep.acrossDoses = false;

  auto sys = rxRos4System(ind, c_dydt, rxJacFor(c_dydt), neq, neqOde);
  const bool stepRec = rxStepRecOpen(rx, op, ind, eff, 6, RX_STEP_REC_ROS4);
  const rxStepRecScope stepRecScope(solveid);
  const ros4Rec srec;
  stepper.stepper().stepRec = srec.h;
  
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
        ind->rc[0] = -1100;
        badSolveExit(i);
        localBadSolve = 1;
      } else {
        while (!localBadSolve &&
               handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                               xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx)) {
            if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
              preSolve(op, ind, xp, ind->extraDoseNewXout, yp);

              if (neqOde > 0) {
                  state_type state(neqOde);
                  double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
                    : keep.first((op->HMIN > 0.0) ? op->HMIN : 1e-4, op, ind, neq, neqOde,
                                 c_dydt, xp, yp);
                  if (ind->extraDoseNewXout < xp) dt = -dt;
                  sys.first.xout_ = ind->extraDoseNewXout;
                  sys.first.sign_ = (dt > 0) ? 1 : -1;
                  sys.second.nonAuto = implicit_nonautonomous(ind, op, xp, ind->extraDoseNewXout);
                  try {
                      std::copy(yp, yp + neqOde, state.begin());
                      srec.begin(xp, yp, neqOde);
                      rxIntegrateAdaptive(

                          stepper, sys, state, xp, ind->extraDoseNewXout, dt, error_checker(ind, ind->rc, op->mxstep),
                          srec);
                      srec.end(ind->extraDoseNewXout, &state[0], neqOde, !ind->err);
                      stepper_initialized = false;
                      keep.solved(fabs(dt));
                      if (!ind->err) std::copy(state.begin(), state.end(), yp);
                  } catch(const std::exception& e) {
                      if (ind->rc[0] == 0) ind->rc[0] = -2019;
                      rxSolverFail(ind);
                  }
              }

              copyLinCmt(neq, ind, op, yp);
              const char* err_msg = "ros4 failed";
              postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 11, true, ind, op, rx);
              if (*(ind->rc) < 0) localBadSolve = 1;
              xp = ind->extraDoseNewXout;
            }
            if (!localBadSolve) {
              rxApplyNextExtraDose(ind, neq, yp, xout);
              istate = 1;
              // the dose changed the state; restart the dense stepper from it
              stepper_initialized = false;
              keep.stateChanged();
              xp = ind->extraDoseNewXout;
            }
        }
        if (!localBadSolve && !isSameTime(xout, xp)) {
          preSolve(op, ind, xp, xout, yp);
          
          if (neqOde > 0) {
              state_type state(neqOde);
              double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
                : keep.first((op->HMIN > 0.0) ? op->HMIN : 1e-4, op, ind, neq, neqOde,
                             c_dydt, xp, yp);
              if (xout < xp) dt = -dt;
              sys.first.xout_ = xout;
              sys.first.sign_ = (dt > 0) ? 1 : -1;
              sys.second.nonAuto = implicit_nonautonomous(ind, op, xp, xout);
              try {
                  if (op->useDense && isPassObsEs(getEvid(ind, ind->ix[i]))) {
                    keep.reset();
                      if (!stepper_initialized) {
                          std::copy(yp, yp + neqOde, state.begin());
                          dense_stepper.initialize(state, xp, dt);

                          stepper_initialized = true;
                      }
                      if (xout > xp) {
                          while (dense_stepper.current_time() < xout) {
                              dense_stepper.do_step(sys);
                              if (ind->err) { if (ind->rc[0] == 0) ind->rc[0] = -2019; break; }
                          }
                      } else {
                          while (dense_stepper.current_time() > xout) {
                              dense_stepper.do_step(sys);
                              if (ind->err) { if (ind->rc[0] == 0) ind->rc[0] = -2019; break; }
                          }
                      }

                      if (!ind->err) {
                          dense_stepper.calc_state(xout, state);
                          std::copy(state.begin(), state.end(), yp);
                      }

                  } else {
                      std::copy(yp, yp + neqOde, state.begin());
                      srec.begin(xp, yp, neqOde);
                      rxIntegrateAdaptive(

                          stepper, sys, state, xp, xout, dt, error_checker(ind, ind->rc, op->mxstep), srec);
                      srec.end(xout, &state[0], neqOde, !ind->err);
                      stepper_initialized = false;
                      keep.solved(fabs(dt));
                      if (!ind->err) std::copy(state.begin(), state.end(), yp);
                  }
              } catch(const std::exception& e) {
                  if (ind->rc[0] == 0) ind->rc[0] = -2019;
                  rxSolverFail(ind);
              }
          }

          copyLinCmt(neq, ind, op, yp);
          const char* err_msg = "ros4 failed";
          postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 11, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(istate), u_inis);
        stepper_initialized = false;
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        handleSS(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                 xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        istate = 1;
        xp = xout;
        stepper_initialized = false;
      }
      keep.record(getEvid(ind, ind->ix[i]));
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  // Keep this subject's delay history: the output data frame recalculates lhs
  // after the solve (rxode2_df), so an lhs reading delay() still needs to
  // interpolate it.  rxFreeInd() releases it with the other per-subject
  // buffers; the next solve resets delayHistN and reuses the allocation.
  rxStepRecClose(stepRec, solveid, ind, localBadSolve);
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_ros4(rx_solve *rx, int solveid,
                          t_dydt c_dydt, t_update_inis u_inis){
  rx_solving_options *op = rx->op;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;
  ind_ros4_0(rx, op, solveid, neq, c_dydt, u_inis);
}

extern "C" void par_ros4(rx_solve *rx){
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
    RX_PAR_SUBJECT(rx, op, _id, ind_ros4_0(rx, op, _id, neq, dydt, update_inis);)
  }
  // close the per-subject seed block: the loop consumed nsolve seeds, not
  // cores, and the next solve must not re-use any of them
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
}

// One ros4 solve of [xp, xout] from the step *dt0 (0: the default start); *dt0 becomes the step to take next
void rxRos4Interval(int *neq, t_dydt c_dydt, t_calc_jac jac, double *yp, double *xp, double xout, double *dt0,
                    int *istate, rx_solving_options *op, rx_solving_options_ind *ind) {
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;

  

  typedef boost::numeric::ublas::vector<double> state_type;
  typedef boost::numeric::ublas::matrix<double> matrix_type;
  typedef rxRosenbrock4 stepper_base_type;
  typedef boost::numeric::odeint::rosenbrock4_controller<stepper_base_type> error_stepper_type;
  error_stepper_type stepper(ind->atol2[0], ind->rtol2[0], stepper_base_type());
  
  auto sys = rxRos4System(ind, c_dydt, jac, neq, neqOde);
  
  
  if (neqOde > 0) {
      state_type state(neqOde);
      double dt = (*dt0 > 0.0) ? *dt0 : (ind->autoHcur > 0.0) ? ind->autoHcur
                  : (op->HMIN > 0.0) ? op->HMIN : 1e-4;
      if (xout < *xp) dt = -dt;
      sys.first.xout_ = xout;
      sys.first.sign_ = (dt > 0) ? 1 : -1;
      sys.second.nonAuto = implicit_nonautonomous(ind, op, *xp, xout);
      const ros4Rec srec;
      stepper.stepper().stepRec = srec.h;
      try {
          std::copy(yp, yp + neqOde, state.begin());
          srec.begin(*xp, yp, neqOde);
          rxIntegrateAdaptive(stepper, sys, state, *xp, xout, dt, error_checker(ind, ind->rc, op->mxstep), srec);
          srec.end(xout, &state[0], neqOde, !ind->err);
          if (!ind->err) std::copy(state.begin(), state.end(), yp);
      } catch(const std::exception& e) {
          if (ind->rc[0] == 0) ind->rc[0] = -2019;
          rxSolverFail(ind);
          *istate = -1;
          return;
      }
      if (ind->rc[0] < 0 || ind->err) {
          *istate = -1;
          return;
      }
      *dt0 = std::fabs(dt);
  }
  *xp = xout;
  *istate = 1;
}

extern "C" void ros4_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate,
                                  rx_solving_options *op, rx_solving_options_ind *ind) {
  double dt0 = 0.0;
  rxRos4Interval(neq, dydt, rxJacFor(dydt), yp, xp, xout, &dt0, istate, op, ind);
}

// Solve one dense segment [xp, xout] with ros4 (see rxOdeintDenseSegment).
// The dop853+ros4 composite switches to it for a stiff segment and keeps
// filling observations and history continuously.
int rxRos4DenseSegment(rx_solve *rx, rx_solving_options *op, rx_solving_options_ind *ind,
                       int *neq, t_dydt c_dydt, double xp, double xout, double *yp,
                       int obs_first, int obs_last, int solveid) {
  (void) rx;
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  if (neqOde <= 0) { return 1; }
  double maxdt = rxDelayCapHmax(ind);
  if (maxdt < 0.0) maxdt = 0.0;

  typedef boost::numeric::ublas::vector<double> state_type;
  typedef rxRosenbrock4 stepper_base_type;
  typedef boost::numeric::odeint::rosenbrock4_controller<stepper_base_type> error_stepper_type;
  typedef boost::numeric::odeint::rosenbrock4_dense_output<error_stepper_type> dense_stepper_type;
  error_stepper_type stepper(ind->atol2[0], ind->rtol2[0], maxdt, stepper_base_type());
  dense_stepper_type dense_stepper(stepper);
  auto sys = rxRos4System(ind, c_dydt, rxJacFor(c_dydt), neq, neqOde);

  double dt = (ind->autoHcur > 0.0) ? ind->autoHcur : (op->HMIN > 0.0 ? op->HMIN : 1e-4);
  sys.first.xout_ = xout;
  sys.first.sign_ = (xout >= xp) ? 1 : -1;
  sys.second.nonAuto = implicit_nonautonomous(ind, op, xp, xout);
  // no step limit, as before the segment was shared
  return rxOdeintDenseSegment<dense_stepper_type, decltype(sys), state_type>(
    dense_stepper, sys, op, ind, neqOde, xp, xout, dt, yp, obs_first, obs_last, solveid,
    0);
}

#endif // IN_PAR_SOLVE
