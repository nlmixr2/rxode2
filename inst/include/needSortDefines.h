#ifndef __needSortDefines__
#define __needSortDefines__
#define needSortF 1
#define needSortAlag 2
#define needSortDur 4
#define needSortRate 8
// an alag() that reads an ODE state (or calls something impure): etTrans()
// stops the solve at the data time of every dose it lags
#define needSortAlagState 32
// an f() that reads an ODE state (or calls something impure): a fixed-rate
// infusion's stop is placed provisionally until its start has run
#define needSortFState 64
#endif // __needSortDefines__

