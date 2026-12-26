#ifndef ODE_ROSENBROCK_H_
#define ODE_ROSENBROCK_H_

//! \file ode_rosenbrock.h

#include "ode_linalg.h"
#include "../sensBlock.h"

namespace ode {

//!Base class for Rosenbrock methods
class OdeRosenbrock {

    public:
        //!constructs
        /*!
        \param[in] neq size of ODE sytem
        \param[in] nk number of stages
        */
        OdeRosenbrock (unsigned long neq, int nk);
        //!destructs
        ~OdeRosenbrock ();
        //!whether f depends on t (df/dt is evaluated only then)
        void set_nonautonomous (bool b) { nonAuto_ = b; }
        //!solves a forward-sensitivity system block by block (NULL: dense)
        void set_sens_block (rxSensBlk *blk) { rosBlk_ = blk; }

    protected:
        //!df/dt at the start of the step (zero for an autonomous system)
        double *dT_;
        //!whether f may depend on t; true unless the caller says otherwise
        bool nonAuto_;
        //!forward-sensitivity system of the model, or NULL
        rxSensBlk *rosBlk_ = NULL;
        //!parameter multipying Jacobian or single diagonal gamma
        double gam;
        //!permutation array for LU factorization
        int *p_;
        //!right hand side of matrix equations
        double *rhs_;
        //!temporary sol vector
        double *soltemp_;
        //!stage derivatives
        double **k_;
        //!do necessary arithmetic with the Jacobian then lu factor it
        /*!
        \param[in] n size of Jacobian
        \param[in] Jac Jacobian matrix then LU decomposed Jacobian with modifications for Rosembrock stages
        \param[in] dt time step size
        \param[out] p permutation array for LU decomposition
        */
        void prep_jac (double **Jac, unsigned long n, double dt, int *p);
        //!solves a stage with prep_jac()'s factorization
        void solve_stage (double **LU, int *p, double *b, int n, double dt, double *out);

    private:
        //number of stages
        int nk_;
        std::vector<double> wBlk_;
};

} // namespace ode

#endif
