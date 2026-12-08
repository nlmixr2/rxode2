#ifndef ODE_EMBEDDED_ROSENBROCK_H_
#define ODE_EMBEDDED_ROSENBROCK_H_

//! \file ode_embedded_rosenbrock.h

#include "ode_embedded.h"
#include "ode_rosenbrock.h"

namespace ode {

//!Rosenbrock method with an embedded lower-order error estimate
class OdeEmbeddedRosenbrock : public OdeEmbedded, protected OdeRosenbrock {

    public:
        //!constructs for neq equations, an order-`order` error estimate and nk stages
        OdeEmbeddedRosenbrock (unsigned long neq, int order, int nk) :
            OdeEmbedded (neq, true, order),
            OdeRosenbrock (neq, nk) {}
        using OdeRosenbrock::set_nonautonomous;
};

} // namespace ode

#endif
