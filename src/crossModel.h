// Threshold crossings: the models the solver probes (crossModel.cpp).  A solve
// may evaluate other models than the one it was set up with (nlmixr2est swaps
// them): every crossing model registers its own functions and states when it
// loads and the record loop binds the one it solves.  Internal to rxode2.
#ifndef __RXODE2_CROSS_MODEL_H__
#define __RXODE2_CROSS_MODEL_H__

#include <vector>

// A frozen state and its source (state indices)
struct rxCrossCopy {
  int m;
  int dst;
  int src;
};

// The functions and frozen-state map of a crossing model
struct rxCrossModel {
  DL_FUNC lsoda = NULL;   // dydt_liblsoda
  DL_FUNC dydt = NULL;
  t_calc_lhs lhs = NULL;
  int nlhs = 0;
  int nState = -1;
  std::vector<rxCrossCopy> copies;
};

extern "C" int rxCrossN(void);
void rxCrossModelReset(void);
int rxCrossBind(DL_FUNC f, int neq);
const rxCrossModel *rxCrossCurrent(void);
void rxCrossFreeze(int m, int neq, const double *y, double *out);
bool rxCrossHasCopies(int m);

#endif
