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
}
