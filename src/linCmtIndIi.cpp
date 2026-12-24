// What rxode2lincmt asks about a dosing record; it finds the function by its name in the pointer table.
#define STRICT_R_HEADERS
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include "../inst/include/rxode2.h"
#include "../inst/include/rxode2parseHandleEvid.h"
#include "../inst/include/rxode2parseGetTime.h"

extern "C" {
// the dose interval of the record of the data raw
double rxode2IndIi(rx_solving_options_ind *ind, int raw) {
  return getIi(ind, raw);
}
// the number of the subject's solve (the output pass has that of the solve it reads): what is kept from a solve with
// another number is stale.  0: the model is only looked at (ssRateAt()), what it computes is no step of the solve
unsigned int rxode2IndSolveNo(rx_solving_options_ind *ind) {
  return ind->solveNo;
}
}
