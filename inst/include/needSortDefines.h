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
#endif // __needSortDefines__

