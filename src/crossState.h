// Threshold crossings: per-subject crossing state and probing, shared by
// cross.cpp (store, probing, the model helper) and crossLocate.cpp (locating
// crossings).  Internal to rxode2.
#ifndef __RXODE2_CROSS_STATE_H__
#define __RXODE2_CROSS_STATE_H__

struct rxCrossState {
  double tau;    // crossing time (NA until crossed)
  double gLast;  // g at the last probe
  int crossed;
  int have;      // gLast holds a probe
};

rxCrossState *rxCrossGet(int subj, int k);
void rxCrossProbe(rx_solving_options_ind *ind, int subj, double t, double *y,
                  double *g, double *dir);

#endif
