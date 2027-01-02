#ifndef __needSortDefines__
#define __needSortDefines__
#define needSortF 1
#define needSortAlag 2
#define needSortDur 4
#define needSortRate 8
// an alag() that may change at its dose's data time: it reads an ODE state,
// the dose history, another record, amt or an if/else (or calls something
// impure); etTrans() stops the solve at the data time of every dose it lags
#define needSortAlagState 32
// an f() that reads an ODE state (or calls something impure): a fixed-rate
// infusion's stop is placed provisionally until its start has run
#define needSortFState 64
// a rate() or dur() that reads a state, the time, the dose history or something
// not known to be a function of the parameters: its value can change between
// records even without a time-varying covariate
#define needSortModeledVary 128
#endif // __needSortDefines__

