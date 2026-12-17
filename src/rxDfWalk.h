#ifndef RXODE2_DF_WALK_H
#define RXODE2_DF_WALK_H
// The output-record walk's state (rxDfWalkInit() in src/rxode2_df.cpp), shared
// with the memory estimate (rxMemoryDfWalkComponents_()).  Include it after
// rxode2.h.
#include <stddef.h>

// The doses a lagged steady-state record with alag() > ii pushes in the solve,
// which arrive after it: `n` more, the next at `t` (unshifted), every `ii`
typedef struct {
  double t, ii, amt;
  int n, cmt;
} rxDfSsLagArrivals;

// The state header; its queue of `capSsLag` rxDfSsLagArrivals follows it
typedef struct {
  int magic;
  int doDose, nmevid, subsetEvid, evid0, countOnly;
  int di, resetno, evidPrev;
  int dullRate, dullDur, dullSS, dullIi;
  rx_solve *rx;
  rx_solving_options_ind *ind;
  int nSsLag, capSsLag;
} rxDfWalkState;

// Queue slots the state takes without the data to size it from
#define RXDF_SS_LAG_DEFAULT 16

// The bytes of a walk state whose queue holds `cap` regimens
static inline size_t rxDfWalkStateBytes(double cap) {
  return sizeof(rxDfWalkState) + (size_t)(cap > 0 ? cap : 0) * sizeof(rxDfSsLagArrivals);
}

#endif // RXODE2_DF_WALK_H
