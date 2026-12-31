#ifdef IN_PAR_SOLVE
#undef min
#undef max
#include "odeinter.h"
#include <boost/numeric/odeint/integrate/integrate_const.hpp>
#include <boost/numeric/ublas/vector.hpp>
#include <boost/numeric/ublas/matrix.hpp>
#include <vector>


// iem's system, as a block system (blk, the caller's) where the model is one
static inline std::pair<rxode2_system, rxode2_system_jac_second>
rxIemSystem(rx_solving_options_ind *ind, t_dydt c_dydt, int *neq, int neqOde, rxSensBlk &blk) {
  t_calc_jac jac = rxJacFor(c_dydt);
  const bool block = rxSensBlkSetup(blk, jac, neqOde);
  auto sys = make_rxode2_system_iem(ind, c_dydt, jac, neq, neqOde);
  if (block) sys.second.blk = &blk;
  return sys;
}

extern "C" void ind_iem_0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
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

  typedef boost::numeric::ublas::vector<double> state_type;
  typedef boost::numeric::ublas::matrix<double> matrix_type;
  // implicit_euler is a fixed-step stepper; epsilon controls Newton convergence
  typedef boost::numeric::odeint::implicit_euler<double> stepper_type;
  stepper_type stepper(1e-6);

  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
  rxSensBlk blk;
  auto sys = rxIemSystem(ind, c_dydt, neq, neqOde, blk);
  state_type state(neqOde > 0 ? (size_t)neqOde : (size_t)1);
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
                  double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
                  : (op->HMIN > 0.0) ? op->HMIN : 1e-4;
                  if (dt <= 0.0) dt = 1e-4;
                  if (fabs(ind->extraDoseNewXout - xp) / dt >= (double)op->mxstep) {
                      dt = fabs(ind->extraDoseNewXout - xp) / (double)(op->mxstep - 10);
                  }
                  if (ind->extraDoseNewXout < xp) dt = -dt;
                  sys.first.xout_ = ind->extraDoseNewXout;
                  sys.first.sign_ = (dt > 0) ? 1 : -1;
                  try {
                      std::copy(yp, yp + neqOde, state.begin());
                      boost::numeric::odeint::integrate_const(
                          stepper, sys, state, xp, ind->extraDoseNewXout, dt,
                          error_checker(ind, ind->rc, op->mxstep));
                      if (!ind->err) std::copy(state.begin(), state.end(), yp);
                  } catch(const std::exception& e) {
                      if (ind->rc[0] == 0) ind->rc[0] = -2019;
                      istate = -1;
                  }
              }

              copyLinCmt(neq, ind, op, yp);
              const char* err_msg = "iem failed";
              postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 14, true, ind, op, rx);
              if (*(ind->rc) < 0) localBadSolve = 1;
              xp = ind->extraDoseNewXout;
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
              double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
                  : (op->HMIN > 0.0) ? op->HMIN : 1e-4;
              if (dt <= 0.0) dt = 1e-4;
              if (fabs(xout - xp) / dt >= (double)op->mxstep) {
                  dt = fabs(xout - xp) / (double)(op->mxstep - 10);
              }
              if (xout < xp) dt = -dt;
              sys.first.xout_ = xout;
              sys.first.sign_ = (dt > 0) ? 1 : -1;
              try {
                  std::copy(yp, yp + neqOde, state.begin());
                  boost::numeric::odeint::integrate_const(
                      stepper, sys, state, xp, xout, dt,
                      error_checker(ind, ind->rc, op->mxstep));
                  if (!ind->err) std::copy(state.begin(), state.end(), yp);
              } catch(const std::exception& e) {
                  if (ind->rc[0] == 0) ind->rc[0] = -2019;
                  istate = -1;
              }
          }

          copyLinCmt(neq, ind, op, yp);
          const char* err_msg = "iem failed";
          postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 14, true, ind, op, rx);
          if (*(ind->rc) < 0) localBadSolve = 1;
        }
        xp = xout;
      }
    }
    if (!localBadSolve){
      ind->idx = i;
      if (getEvid(ind, ind->ix[i]) == 3) {
        handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(istate), u_inis);
      } else if (handleEvid1(&i, rx, neq, yp, &xout)){
        handleSS(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                 xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx);
        istate = 1;
        xp = xout;
      }
      int _mtime_requeued = rxRetimeAfterRecord(rx, ind, yp, i, xout);
      updateSolve(ind, op, neq, xout, i, ind->n_all_times);
      if (_mtime_requeued) i--;
    }
    rxNewindAfterRecord(ind, i);
    ind->solvedIdx = i;
  }
  ind->solveTime += rxSolveClock() - t0;
}

extern "C" void ind_iem(rx_solve *rx, int solveid,
                          t_dydt c_dydt, t_update_inis u_inis){
  rx_solving_options *op = rx->op;
  int neq[2];
  neq[0] = op->neq;
  neq[1] = 0;
  ind_iem_0(rx, op, solveid, neq, c_dydt, u_inis);
}

extern "C" void par_iem(rx_solve *rx){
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
    RX_PAR_SUBJECT(rx, op, _id, ind_iem_0(rx, op, _id, neq, dydt, update_inis);)
  }
  // close the per-subject seed block: the loop consumed nsolve seeds, not
  // cores, and the next solve must not re-use any of them
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
}

extern "C" void iem_solveWith1Pt(int *neq, double *yp, double *xp, double xout,
 int *istate, rx_solving_options *op, rx_solving_options_ind *ind) {
  int eff = rxEffNeq(ind, op);
  int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;

  typedef boost::numeric::ublas::vector<double> state_type;
  typedef boost::numeric::odeint::implicit_euler<double> stepper_type;
  stepper_type stepper(1e-6);

  rxSensBlk blk;
  auto sys = rxIemSystem(ind, dydt, neq, neqOde, blk);

  if (neqOde > 0) {
      state_type state(neqOde);
      double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
                  : (op->HMIN > 0.0) ? op->HMIN : 1e-4;
      if (dt <= 0.0) dt = 1e-4;
      if (fabs(xout - *xp) / dt >= (double)op->mxstep) {
          dt = fabs(xout - *xp) / (double)(op->mxstep - 10);
      }
      if (xout < *xp) dt = -dt;
      sys.first.xout_ = xout;
      sys.first.sign_ = (dt > 0) ? 1 : -1;
      try {
          std::copy(yp, yp + neqOde, state.begin());
          boost::numeric::odeint::integrate_const(
              stepper, sys, state, *xp, xout, dt,
              error_checker(ind, ind->rc, op->mxstep));
          if (!ind->err) std::copy(state.begin(), state.end(), yp);
      } catch(const std::exception& e) {
          if (ind->rc[0] == 0) ind->rc[0] = -2019;
          *istate = -1;
          return;
      }
      if (ind->rc[0] < 0 || ind->err) {
          *istate = -1;
          return;
      }
  }
  *xp = xout;
  *istate = 1;
}

#endif // IN_PAR_SOLVE
