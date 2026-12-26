#ifndef ODE_GRK4A_BRIDGE_H_
#define ODE_GRK4A_BRIDGE_H_

// RxGRK4A: bridges rxode2's t_dydt / t_calc_jac interfaces into libode's OdeGRK4A.
// t_cur_ carries the stage time OdeGRK4A::step_() sets to dydt_ and calc_jac_.
// When calc_jac_ is NULL the base class finite-difference Jacobian is used.

#include "ode/ode_grk4a.h"
#include "odeinter.h"

class RxGRK4A : public ode::OdeGRK4A {
    t_dydt                  dydt_;
    t_calc_jac              calc_jac_;
    int                    *full_neq_;
    rx_solving_options_ind *ind_;
    double                  t_cur_;
    long unsigned           max_steps_;
    rxSensBlk               blk_; // the model's block system (blk_.n == 0: dense)

public:
    RxGRK4A(t_dydt dydt, t_calc_jac jac, int *full_neq, int neqOde,
             const rx_solving_options *op, rx_solving_options_ind *ind, double *yp, long unsigned max_steps)
        : ode::OdeGRK4A((unsigned long)neqOde),
          dydt_(dydt), calc_jac_(jac), full_neq_(full_neq), ind_(ind),
          t_cur_(0.0), max_steps_(max_steps)
    {
        set_sol_external(yp);
        if (rxSensBlkSetup(blk_, op, neqOde)) set_sens_block(&blk_);
    }

protected:
    void ode_fun(double * __restrict__ solin, double * __restrict__ fout) override {
        if (ind_->err != 0) {
            for (unsigned long i = 0; i < neq_; i++) fout[i] = 0.0;
            return;
        }
        dydt_(full_neq_, t_cur_, solin, fout);
        for (unsigned long i = 0; i < neq_; i++) {
            if (!std::isfinite(fout[i])) {
                rxSolveDiagDydt(ind_->id, (int)neq_, t_cur_, solin, fout);
                rxSolverFail(ind_);
                for (unsigned long j = 0; j < neq_; j++) fout[j] = 0.0;
                return;
            }
        }
    }

    void ode_jac(double *solin, double **Jout) override {
        if (blk_.n > 0) {
            blk_.eval(calc_jac_, dydt_, full_neq_, t_cur_, dt_, solin, NULL, true);
            for (int r = 0; r < blk_.n; r++)
                std::copy(&blk_.J[(size_t)r * blk_.N], &blk_.J[(size_t)r * blk_.N] + blk_.n, Jout[r]);
            return;
        }
        if (calc_jac_ == NULL) {
            // finite-difference fallback from OdeBase::ode_jac
            OdeGRK4A::ode_jac(solin, Jout);
            return;
        }
        // calc_jac fills a flat row-major buffer: JAC[row*NROWPD + col] = df_row/dy_col
        std::vector<double> flat(neq_ * neq_, 0.0);
        unsigned int nrowpd = (unsigned int)neq_;
        calc_jac_(full_neq_, t_cur_, rxDydtState(full_neq_, solin), flat.data(), nrowpd);
        for (unsigned long r = 0; r < neq_; r++)
            for (unsigned long c = 0; c < neq_; c++)
                Jout[r][c] = flat[r * neq_ + c];
    }

    // OdeGRK4A::step_() sets each stage's time through these hooks; between
    // stages f and the Jacobian take the step's start
    void set_ode_eval_time(double t) override { t_cur_ = t; }
    void clear_ode_eval_time() override { t_cur_ = t_; }
    void set_jac_eval_time(double t) override { t_cur_ = t; }
    void clear_jac_eval_time() override { t_cur_ = t_; }

    void after_step(double /*t*/) override {
        if (ind_->err != 0) throw std::runtime_error("grk4a: ode error");
        if (nstep_ > max_steps_) {
            if (ind_->rc[0] == 0) ind_->rc[0] = -2019;
            rxSolverFail(ind_);
            throw std::runtime_error("grk4a: max steps exceeded");
        }
    }
};

#endif // ODE_GRK4A_BRIDGE_H_
