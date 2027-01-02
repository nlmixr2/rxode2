#ifdef IN_PAR_SOLVE
#undef min
#undef max
#include "odeinter.h"
#include "odeintDense.h"
#include "ode_nonautonomous.h"
#include "ros4block.h"

#include <boost/numeric/odeint/stepper/rosenbrock4.hpp>
#include <boost/numeric/odeint/stepper/rosenbrock4_controller.hpp>
#include <boost/numeric/odeint/stepper/rosenbrock4_dense_output.hpp>
#include <boost/numeric/ublas/vector.hpp>
#include <boost/numeric/ublas/matrix.hpp>
#include <numeric>


// The largest step of ros4: the subject's hmax when the user gave one (a step limit taken from the data's spacing is
// none: ros4's error control chooses its own steps), 0 for no limit
extern double rxHmaxUserG;   // (rxData.cpp)
static inline double rxRos4Hmax(const rx_solving_options_ind *ind) {
  return rxHmaxUserG > 0.0 ? rxIndHmax(ind) : 0.0;
}

// ros4's system: a forward-sensitivity model with the plain states' Jacobian
// as a block system (blk, the caller's); one with the whole analytic Jacobian
// with its layout for the block solve of that
static inline std::pair<rxode2_system, rxode2_system_ros4_second>
rxRos4System(rx_solving_options_ind *ind, t_dydt c_dydt, t_calc_jac jac, int *neq, int neqOde, rxSensBlk &blk) {
  // (a Jacobian of the caller's own is not the installed model's)
  const bool block = jac == rxJacFor(c_dydt) && rxSensBlkSetup(blk, jac, neqOde);
  auto sys = make_rxode2_system_ros4(ind, c_dydt, jac, neq, neqOde);
  if (block) sys.second.blk = &blk;
  if (sys.second.blk == NULL && jac != NULL) {
    const int *pl = rxRos4LayTls;  // a peer's own layout (ind_solve_peer())
    sys.second.blkN = pl != NULL ? pl[0] : rxRos4BlkN;
    sys.second.blkMax = pl != NULL ? pl[1] : rxRos4BlkMax;
  }
  return sys;
}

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
  error_stepper_type stepper(ind->atol2[0], ind->rtol2[0], rxRos4Hmax(ind), stepper_base_type());


  typedef boost::numeric::odeint::rosenbrock4_dense_output<error_stepper_type> dense_stepper_type;
  dense_stepper_type dense_stepper(stepper);
  bool stepper_initialized = false;
  rxStepKeeper keep; // how each segment starts
  keep.scalarTol = true;
  // ros4 restarts after a dose: on a stiff transient its L-stable step accepts
  // a kept step far longer than the relaxation it skips (Robertson)
  keep.acrossDoses = false;

  rxSensBlk blk;
  auto sys = rxRos4System(ind, c_dydt, rxJacFor(c_dydt), neq, neqOde, blk);
  rxStepRecOpen(rx, op, ind, eff, RX_STEP_REC_ROS4);
  const rxStepRecScope stepRecScope(solveid);
  void *rec = stepper.stepper().stepRec = rxStepRecHandle();
  
  double *yp;
  
  rxCovSteps covSteps;
  for(i = 0; i < ind->n_all_times; i++) {
    ind->idx=i;
    ind->linSS=0;
    if (ind->mainSorted == 0) { covSteps.reset(); rxResortMainTimeline(ind, i); }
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
                      rxStepRecSegBegin(rec, xp, yp, neqOde);
                      rxIntegrateAdaptive(

                          stepper, sys, state, xp, ind->extraDoseNewXout, dt, error_checker(ind, ind->rc, op->mxstep),
                          rec);
                      rxStepRecSegEnd(rec, ind->extraDoseNewXout, &state[0], neqOde, !ind->err);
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
                  if (op->useDense && rxPassObs(rx, ind, i, covSteps)) {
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
                      rxStepRecSegBegin(rec, xp, yp, neqOde);
                      rxIntegrateAdaptive(

                          stepper, sys, state, xp, xout, dt, error_checker(ind, ind->rc, op->mxstep), rec);
                      rxStepRecSegEnd(rec, xout, &state[0], neqOde, !ind->err);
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
  rxStepRecClose(solveid, ind, localBadSolve);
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

// ros4 with the adjoint's sensitivity (rxAdjComp.h) in its error test: the system of z = (y, d), its Jacobian
// ((J(y), 0), (J'(y)[v] + J(y) W + J_p(y) c, J(y))), v = d + W y, and the stepper.  J'(y)[v] is a directional
// difference: an error in it, or none where J(y + eps v) does not exist, costs d some of its order, never the states
// anything.  One factorization of J(y)'s own blocks serves both
struct ros4CompRhs {
  rxode2_system sys; rxAdjComp *C; int nAll; double xout_ = 0.0; int sign_ = 1;
  template <class State, class Deriv> void operator()(const State &x, Deriv &dx, const double t) {
    if (sys.ind_->err != 0) { std::fill(dx.begin(), dx.end(), 0.0); return; }
    double *y = const_cast<double *>(&x[0]);
    C->rhs(t, y, &x[nAll], &dx[nAll]);
    sys.dydt_(sys.neq_, t, y, &dx[0]);
  }
};
struct ros4CompJac {
  rxode2_system_ros4_second sys; rxAdjComp *C; int nAll;
  rx_solving_options_ind *ind; int blkN = 0, blkMax = 0; bool nonAuto = true;
  t_calc_jac calc_jac = NULL; t_dydt dydt = NULL; int *neq = NULL; rxSensBlk *blk = NULL;   // no block system
  std::vector<double> J, y, f0, f1;
  // F_p(y) c of each row
  void forcing(double t, std::vector<double> &out) {
    const double *Fp = C->jac(t, y.data()).Fp;
    const int np = (int)C->c.size();
    for (int i = 0; i < C->n; ++i) out[i] = std::inner_product(C->c.begin(), C->c.end(), Fp + (size_t)i * np, 0.0);
  }
  // J_p(y) c = d(F_p c)/dy, which a model without dJ/dp has by differences of F_p only: ros4 needs it as it is, an
  // inexact Jacobian leaves it a method of order 1
  template <class State> void addForcing(const State &x, const double t, double *A) {
    const int n = C->n, N = nAll + n;
    rxMemResize(ros4Work, f0, n);
    rxMemResize(ros4Work, f1, n);
    std::copy(&x[0], &x[0] + nAll, y.begin());
    forcing(t, f0);
    for (int j = 0; j < n; ++j) {
      const double yj = y[j], del = std::sqrt(DBL_EPSILON) * std::max(std::fabs(yj), C->relFloor());
      y[j] = yj + del;
      forcing(t, f1);
      y[j] = yj;
      for (int i = 0; i < n; ++i) {
        const double h = (f1[i] - f0[i]) / del;
        if (R_FINITE(h)) A[(size_t)(nAll + i) * N + j] += h;
      }
    }
  }
  template <class State, class Matrix, class Dfdt> void operator()(const State &x, Matrix &jac, const double t,
                                                                   Dfdt &dfdt) {
    const int n = C->n, N = nAll + n;
    rxMemResize(ros4Work, J, (size_t)nAll * nAll);
    double *A = &jac.data()[0];
    std::fill(A, A + (size_t)N * N, 0.0);
    rxMemResize(ros4Work, y, nAll);
    std::copy(&x[0], &x[0] + nAll, y.begin());
    rxJacobianDense(sys.calc_jac, sys.dydt, sys.neq, t, y.data(), J.data(), nAll, ind);
    const double eps = C->eps(&x[0], &x[nAll]);
    for (int i = 0; i < n; ++i) y[i] += eps * (x[nAll + i] + C->w[i] * x[i]);
    const rxAdjDeriv D = C->jac(t, y.data());
    const int np = (int)C->c.size();
    for (int i = 0; i < nAll; ++i) std::copy(&J[(size_t)i * nAll], &J[(size_t)i * nAll] + nAll, A + (size_t)i * N);
    for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) {
      const double a = J[(size_t)i * nAll + j];
      double h = eps > 0.0 ? (D.J[(size_t)i * n + j] - a) / eps : 0.0;
      for (int p = 0; D.Jp != NULL && p < np; ++p) h += D.Jp[((size_t)i * n + j) * np + p] * C->c[p];
      A[(size_t)(nAll + i) * N + j] = (R_FINITE(h) ? h : 0.0) + a * C->w[j];
      A[(size_t)(nAll + i) * N + nAll + j] = a;
    }
    if (D.Jp == NULL) addForcing(x, t, A);
    std::fill(dfdt.begin(), dfdt.end(), 0.0);
  }
};
struct ros4CompStepper : rxRosenbrock4 {
  const rxAdjComp *C = NULL; int nAll = 0; double atol = 0.0, rtol = 0.0;   // the controller's tolerances
  template <class System> void do_step(System sys, const state_type &x, double t, state_type &xout, double dt,
                                       state_type &xerr) {
    rxRosenbrock4::do_step(sys, x, t, xout, dt, xerr);
    // (the controller averages over all: states and sensitivity each over their own number)
    const double N = (double)x.size(), sy = std::sqrt(N / nAll), sd = std::sqrt(N / C->n);
    for (int i = 0; i < nAll; ++i) xerr[i] *= sy;
    for (int i = 0; i < C->n; ++i) {
      const int q = nAll + i;
      const double m = std::max(std::fabs(x[q]), std::fabs(xout[q]));
      xerr[q] *= sd * (atol + rtol * m) / C->scale(m);
    }
  }
};

static inline double ros4FirstStep(double dt0, const rx_solving_options *op, const rx_solving_options_ind *ind) {
  if (dt0 > 0.0) return dt0;
  return ind->autoHcur > 0.0 ? ind->autoHcur : op->HMIN > 0.0 ? op->HMIN : 1e-4;
}
// One ros4 solve of [xp, xout] from the step *dt0 (0: the default start); *dt0 becomes the step to take next.
// comp: the sensitivity in the error test (NULL: a plain solve)
void rxRos4Interval(int *neq, t_dydt c_dydt, t_calc_jac jac, double *yp, double *xp, double xout, double *dt0,
                    int *istate, rx_solving_options *op, rx_solving_options_ind *ind,
                    rxAdjComp *comp) {
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  typedef boost::numeric::ublas::vector<double> state_type;
  using boost::numeric::odeint::rosenbrock4_controller;

  rxSensBlk blk;
  auto sys = rxRos4System(ind, c_dydt, jac, neq, neqOde, blk);
  if (neqOde > 0) {
      const double atol = ind->atol2[0], rtol = ind->rtol2[0];
      double dt = ros4FirstStep(*dt0, op, ind);
      if (xout < *xp) dt = -dt;
      sys.first.xout_ = xout;
      sys.first.sign_ = (dt > 0) ? 1 : -1;
      sys.second.nonAuto = implicit_nonautonomous(ind, op, *xp, xout);
      void *rec = rxStepRecHandle();
      // `stepper` over the interval from the state z0 (of which the first neqOde values are yp's)
      auto run = [&](auto stepper, auto system, const double *z0, size_t n) {
          state_type state(n);
          std::copy(z0, z0 + n, state.begin());
          if (rec != NULL) rxStepRecSegBegin(rec, *xp, yp, neqOde);
          rosenbrock4_controller<decltype(stepper)> ctl(atol, rtol, rxRos4Hmax(ind), stepper);
          ctl.stepper().stepRec = rec;
          rxIntegrateAdaptive(ctl, system, state, *xp, xout, dt, error_checker(ind, ind->rc, op->mxstep), rec);
          if (rec != NULL) rxStepRecSegEnd(rec, xout, &state[0], neqOde, !ind->err);
          if (ind->err) return;
          std::copy(state.begin(), state.begin() + neqOde, yp);
          if (comp != NULL) std::copy(state.begin() + neqOde, state.end(), comp->d.begin());
      };
      try {
          if (comp == NULL) run(rxRosenbrock4(), sys, yp, (size_t)neqOde);
          else {
              ros4CompStepper st; st.C = comp; st.nAll = neqOde; st.atol = atol; st.rtol = rtol;
              ros4CompJac J = {sys.second, comp, neqOde, ind};
              J.nonAuto = sys.second.nonAuto;
              J.blkN = sys.second.blkN > 0 ? sys.second.blkN : comp->n;
              J.blkMax = (neqOde + comp->n) / J.blkN;
              run(st, std::make_pair(ros4CompRhs{sys.first, comp, neqOde}, J), comp->open(yp, neqOde),
                  (size_t)neqOde + comp->n);
          }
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
  rxRos4Interval(neq, dydt, rxJacFor(dydt), yp, xp, xout, &dt0, istate, op, ind, NULL);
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
  rxSensBlk blk;
  auto sys = rxRos4System(ind, c_dydt, rxJacFor(c_dydt), neq, neqOde, blk);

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
