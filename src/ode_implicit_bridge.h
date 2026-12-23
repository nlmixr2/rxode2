#ifndef ODE_IMPLICIT_BRIDGE_H_
#define ODE_IMPLICIT_BRIDGE_H_

// RxImplicit<OdeSolver>: generic rxode2 bridge for all libode implicit methods.
// Overrides ode_fun() and ode_jac() so the Newton/Rosenbrock machinery inside
// OdeSolver::step_() dispatches through rxode2's dydt/calc_jac interfaces.
// The rxode2 bridge threads stage-specific evaluation times through libode's
// autonomous APIs so time-dependent models remain correct.

#include <stdexcept>
#include "rxSolveClock.h"
#include <vector>
#include <cmath>
#include <type_traits>
#include "ode/ode_rodas5p.h"
#include "ode/ode_radau_iia_5.h"

#include "ode_nonautonomous.h"
#include "rxStepRec.h"
#include "../inst/include/rxMemAlloc.h"

// the solvers that write their accepted steps for the adjoint (rxStepRec.h)
template <class OdeSolver>
inline constexpr bool rxImplicitRec = std::is_same<OdeSolver, ode::OdeRadauIIA5>::value;

template <class OdeSolver>
class RxImplicit : public OdeSolver {
    t_dydt                  dydt_;
    t_calc_jac              calc_jac_;
    int                    *full_neq_;
    rx_solving_options_ind *ind_;
    long unsigned           max_steps_;
    std::vector<double>     jac_flat_;
    double                  ode_eval_time_;
    double                  jac_eval_time_;
    bool                    has_ode_eval_time_;
    bool                    has_jac_eval_time_;
    void                   *rec_ = nullptr;   // the step record open on this thread (rxStepRec.h), if any
    std::vector<double>     y0_;              // ... and the recorded states at the start of a step

public:
    RxImplicit(t_dydt dydt, t_calc_jac jac, int *full_neq, int neqOde,
               rx_solving_options_ind *ind, double *yp, long unsigned max_steps)
        : OdeSolver((unsigned long)neqOde),
          dydt_(dydt), calc_jac_(jac), full_neq_(full_neq), ind_(ind),
          max_steps_(max_steps),
          jac_flat_((size_t)neqOde * (size_t)neqOde, 0.0),
          ode_eval_time_(0.0), jac_eval_time_(0.0),
          has_ode_eval_time_(false), has_jac_eval_time_(false)
    {
        // Use copy semantics: Newton-based IRK methods cache sol_ at
        // construction time, so set_sol_external would leave stale pointers.
        this->set_sol(yp);
    }

    // the accepted steps of this call go to the open step record as one segment; no record is open: nothing happens
    void rec_begin(double x0, const double *y) {
        rec_ = rxImplicitRec<OdeSolver> ? rxStepRecHandle() : nullptr;
        if (rec_ == nullptr) return;
        int nq = 0;
        rxStepRecTrial(rec_, &nq);
        rxMemResize(adjointSweep, y0_, (size_t)nq);
        rxStepRecSegBegin(rec_, x0, y, (int)this->neq_);
    }
    void rec_end(double x1, const double *y) {
        if (rec_ != nullptr) rxStepRecSegEnd(rec_, x1, y, (int)this->neq_, ind_->err == 0 && ind_->rc[0] >= 0);
    }

    // Prime dt_ before the first step so Newton functions see a nonzero dt.
    // OdeBase::step() sets dt_ only AFTER step_() returns, but Newton reads
    // *dt_ = &integrator_->dt_ DURING step_() -- so dt_=0 on step 1 without this.
    void prime_dt(double dt) { this->dt_ = dt; }

    // Override step_() to pre-set dt_ before the solver's step_() runs.
    // OdeBase::step() sets dt_ only AFTER step_() returns, but the Newton
    // bridge reads *dt_ during step_().  For adaptive methods (SDIRK43) dt
    // changes every step, so the lag would always give the wrong value.
    // Calling OdeSolver::step_() (non-virtual, scope-qualified) ensures the
    // concrete solver's step logic runs with dt_ correctly primed.
    void step_(double dt) override {
        this->dt_ = dt;
        if constexpr (rxImplicitRec<OdeSolver>) {
            if (rec_ != nullptr) { step_recorded(dt); return; }
        }
        OdeSolver::step_(dt);
    }

    // a step (the solver takes every step it tries) and its stage states, as the Newton solve left them
    void step_recorded(double dt) {
        const double t0 = this->t_;
        std::copy(this->sol_, this->sol_ + y0_.size(), y0_.begin());
        OdeSolver::step_(dt);
        int nq = 0;
        double *stages = rxStepRecTrial(rec_, &nq);
        this->stage_states(y0_.data(), dt, y0_.size(), stages);
        rxStepRecAccept(rec_, t0, dt);
    }

protected:
    void ode_fun(double * __restrict__ solin, double * __restrict__ fout) override {
        double eval_time = has_ode_eval_time_ ? ode_eval_time_ : this->t_;
        if (ind_->err != 0) {
            for (unsigned long i = 0; i < this->neq_; i++) fout[i] = 0.0;
            return;
        }
        dydt_(full_neq_, eval_time, solin, fout);
        for (unsigned long i = 0; i < this->neq_; i++) {
            if (!std::isfinite(fout[i])) {
                rxSolveDiagDydt(ind_->id, (int)this->neq_, eval_time, solin, fout);
                rxSolverFail(ind_);
                for (unsigned long j = 0; j < this->neq_; j++) fout[j] = 0.0;
                return;
            }
        }
    }

    void ode_jac(double *solin, double **Jout) override {
        if (calc_jac_ == NULL) {
            OdeSolver::ode_jac(solin, Jout);
            return;
        }
        double eval_time = has_jac_eval_time_ ? jac_eval_time_ :
            (has_ode_eval_time_ ? ode_eval_time_ : this->t_);
        std::fill(jac_flat_.begin(), jac_flat_.end(), 0.0);
        unsigned int nrowpd = (unsigned int)this->neq_;
        calc_jac_(full_neq_, eval_time, rxDydtState(full_neq_, solin), jac_flat_.data(), nrowpd);
        for (unsigned long r = 0; r < this->neq_; r++)
            for (unsigned long c = 0; c < this->neq_; c++)
                Jout[r][c] = jac_flat_[r * this->neq_ + c];
    }

    void after_step(double /*t*/) override {
        if (ind_->err != 0) throw std::runtime_error("implicit solver: ode error");
        if (this->nstep_ > max_steps_) {
            if (ind_->rc[0] == 0) ind_->rc[0] = -2019;
            rxSolverFail(ind_);
            throw std::runtime_error("implicit solver: max steps exceeded");
        }
    }

    void set_ode_eval_time(double t) override {
        ode_eval_time_ = t;
        has_ode_eval_time_ = true;
    }

    void clear_ode_eval_time() override {
        has_ode_eval_time_ = false;
    }

    void set_jac_eval_time(double t) override {
        jac_eval_time_ = t;
        has_jac_eval_time_ = true;
    }

    void clear_jac_eval_time() override {
        has_jac_eval_time_ = false;
    }
};

// -- Template helpers ---------------------------------------------------------

template <class OdeSolver>
static inline void implicit_do_steps(rx_solving_options_ind *ind, rx_solving_options *op,
                                      t_dydt c_dydt, t_calc_jac c_jac, int *neq, double *yp,
                                      double xp, double xout) {
    double tint = xout - xp;
    if (tint == 0.0) return;
    double dt = (ind->autoHcur > 0.0) ? ind->autoHcur
              : (op->HMIN > 0.0) ? op->HMIN : 0.01;
    if (dt <= 0.0) dt = 0.01;
    if (dt > std::fabs(tint)) dt = std::fabs(tint);
    if (tint < 0.0) dt = -dt;

    int neqOde = neq[0] - op->numLin - op->numLinSens - op->numLinCarry;

    RxImplicit<OdeSolver> solver(c_dydt, c_jac, neq, neqOde, ind, yp, (long unsigned)op->mxstep);
    solver.set_quiet(true);
    solver.set_t(xp);
    solver.prime_dt(std::fabs(dt));
    solver.set_abstol(ind->atol2 != NULL ? ind->atol2[0] : op->ATOL);
    solver.set_reltol(ind->rtol2 != NULL ? ind->rtol2[0] : op->RTOL);
    if constexpr (std::is_base_of<ode::OdeRosenbrock, OdeSolver>::value) {
        solver.set_nonautonomous(implicit_nonautonomous(ind, op, xp, xout));
    }
    solver.rec_begin(xp, yp);
    try {
        solver.solve_adaptive(std::fabs(tint), std::fabs(dt), true);
    } catch (...) {
        if (ind->rc[0] == 0) ind->rc[0] = -2019;
        rxSolverFail(ind);
    }
    // Copy final state back to yp (required because we used set_sol instead of
    // set_sol_external to avoid Newton bridge cache staleness).
    double *result = solver.get_sol();
    for (int i = 0; i < neqOde; i++) yp[i] = result[i];
    solver.rec_end(xout, yp);
}

// the kept step record of this subject's solve, for a solver that writes one
template <class OdeSolver>
static inline bool implicit_rec_open(rx_solve *rx, const rx_solving_options *op, rx_solving_options_ind *ind, int eff) {
    return rxImplicitRec<OdeSolver> && rxStepRecOpen(rx, op, ind, eff, 3, RX_STEP_REC_RADAU5);
}

template <class OdeSolver>
static void ind_implicit_0(rx_solve *rx, rx_solving_options *op, int solveid, int *neq,
                             t_dydt c_dydt, t_update_inis u_inis, const char *err_msg) {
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
    const bool stepRec = implicit_rec_open<OdeSolver>(rx, op, ind, eff);
    const rxStepRecScope stepRecScope(solveid);

    double xp = getAllTimes(ind, 0);
    ind->solvedIdx = 0;

    int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
    double *yp;

    for (i = 0; i < ind->n_all_times; i++) {
        ind->idx = i;
        ind->linSS = 0;
        if (ind->mainSorted == 0) rxResortMainTimeline(ind, i);
        _growSolveIfNeeded(ind, op, i, 1);
        yp   = getSolve(i);
        xout = ind->timeThread[ind->ix[i]];

        if (getEvid(ind, ind->ix[i]) != 3 && !isSameTime(xout, xp)) {
            if (ind->err) {
                ind->rc[0] = -1000;
                badSolveExit(i);
                localBadSolve = 1;
            } else {
                while (!localBadSolve &&
                       handleExtraDose(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
                                       xp, ind->id, &i, ind->n_all_times, &istate, op, ind, u_inis, ctx)) {
                    if (!localBadSolve && !isSameTime(ind->extraDoseNewXout, xp)) {
                        preSolve(op, ind, xp, ind->extraDoseNewXout, yp);
                        if (neqOde > 0)
                            implicit_do_steps<OdeSolver>(ind, op, c_dydt, rxJacFor(c_dydt), neq, yp, xp, ind->extraDoseNewXout);
                        copyLinCmt(neq, ind, op, yp);
                        postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 7, true, ind, op, rx);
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
                    if (neqOde > 0)
                        implicit_do_steps<OdeSolver>(ind, op, c_dydt, rxJacFor(c_dydt), neq, yp, xp, xout);
                    copyLinCmt(neq, ind, op, yp);
                    postSolve(neq, &istate, ind->rc, &i, yp, &err_msg, 7, true, ind, op, rx);
                    if (*(ind->rc) < 0) localBadSolve = 1;
                }
                xp = xout;
            }
        }
        if (!localBadSolve) {
            ind->idx = i;
            if (getEvid(ind, ind->ix[i]) == 3) {
                handleEvid3(ind, op, rx, neq, &xp, &xout, yp, &(istate), u_inis);
            } else if (handleEvid1(&i, rx, neq, yp, &xout)) {
                handleSSTte(neq, ind->BadDose, ind->InfusionRate, ind->dose, yp, xout,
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
    rxStepRecClose(stepRec, solveid, ind, localBadSolve);
    ind->solveTime += rxSolveClock() - t0;
}

#endif // ODE_IMPLICIT_BRIDGE_H_
