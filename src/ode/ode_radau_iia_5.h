#ifndef ODE_RADAU_IIA_5_H_
#define ODE_RADAU_IIA_5_H_

//! \file ode_radau_iia_5.h

#include "ode_adaptive.h"
#include "ode_irk.h"
#include "ode_newton_bridge.h"

namespace ode {

//forward declaration to set up Newton class
class OdeRadauIIA5;

//!Nonlinear system solver for OdeRadauIIA5
class NewtonRadauIIA5 : public OdeNewtonIRK<OdeRadauIIA5> {
    public:
        //!constructs
        /*!
        \param[in] neq size of ODE system
        \param[in] nnew size of Newton system
        \param[in] integrator pointer to OdeRadauIIA5 object
        */
        NewtonRadauIIA5 (unsigned long neq, unsigned long nnew, OdeRadauIIA5 *integrator) : OdeNewtonIRK (neq, nnew, integrator) {};
    private:
        void f_Newton (double *x, double *y);
        void J_Newton (double *x, double **J);
};

//!The fifth-order, L-stable, fully-implicit Radau IIA method with 3 stages
/*!
    + Hairer, E. & Wanner, G. Solving Ordinary Differential Equations II: Stiff and Differential-Algebraic Problems. (Springer, 1996)
*/
class OdeRadauIIA5 : public OdeAdaptive, private OdeIRK {
    //friends!
    friend class OdeNewtonBridge<OdeRadauIIA5>;
    friend class OdeNewtonIRK<OdeRadauIIA5>;

    public:
        //!constructs
        /*!
        \param[in] neq size of ODE sytem
        */
        OdeRadauIIA5 (unsigned long neq);

        //!destructs
        ~OdeRadauIIA5 ();

        //!returns a pointer to the solver's Newton system object
        NewtonRadauIIA5 *get_newton () { return(newton_); }

        //!the first nq states of the stage arguments of the step just taken (stage i: y0 + dt sum_j a_ij k_j); y0 comes
        //!in the first nq values of out, so the first stage is written last
        void stage_states (double dt, int nq, double *out) const {
            for (int i=nk_-1; i>=0; i--)
                for (int m=0; m<nq; m++)
                    out[i*nq+m] = out[m] + dt*(a[i][0]*k_[0][m] + a[i][1]*k_[1][m] + a[i][2]*k_[2][m]);
        }

    protected:
        double **a;
        double *b;
        NewtonRadauIIA5 *newton_;
        void step_ (double dt);
};

} // namespace ode

#endif
