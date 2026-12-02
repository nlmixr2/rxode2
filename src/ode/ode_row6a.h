#ifndef ODE_ROW6A_H_
#define ODE_ROW6A_H_

//! \file ode_row6a.h

#include "ode_linalg.h"
#include "ode_adaptive.h"
#include "ode_rosenbrock.h"

namespace ode {

//!6th order, A-stable Rosenbrock method
/*!
    + Kaps, Peter, and Gerhard Wanner. "A study of Rosenbrock-type methods of high order." Numerische Mathematik 38.2 (1981): 279-298.
*/
class OdeROW6A : public OdeAdaptive, protected OdeRosenbrock {

    public:
        //!constructs
        /*!
        \param[in] neq size of ODE sytem
        */
        OdeROW6A (unsigned long neq);
        ~OdeROW6A ();
        //!whether f can change with t over the next solve (adds the df/dt term)
        void set_nonautonomous (bool b) { nonAuto_ = b; }

    protected:
        //function for taking a single step
        void step_ (double dt);
        //coefficients
        double a21,
               a31, a32,
               a41, a42, a43,
               a51, a52, a53, a54,
               a61, a62, a63, a64, a65;
        double c21,
               c31, c32,
               c41, c42, c43,
               c51, c52, c53, c54,
               c61, c62, c63, c64, c65;
        double m1, m2, m3, m4, m5, m6;
        //stage times and df/dt weights of the equivalent ROW form, df/dt
        double al_[6], d_[6], *dT_;
        bool nonAuto_;

};

} // namespace ode

#endif
