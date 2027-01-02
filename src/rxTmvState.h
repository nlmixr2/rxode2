// Per-thread state of the joint draws of src/rxTmv.cpp
#ifndef __RXTMVSTATE_H__
#define __RXTMVSTATE_H__

#include "rxTmv.h"
#include "rxTmvSample.h"
#include "../inst/include/rxMemAlloc.h"

#define RXTMV_NONE 0
#define RXTMV_COLLECT 1
#define RXTMV_DRAW 2

// The block so far of each call site, for draws made one at a time
struct rxTmvPrev {
  int id = -1, idx = -1;
  std::vector<rxTmvLast> last;
};

struct rxTmvState {
  int mode = RXTMV_NONE;
  bool need = false;
  std::vector<rxTmvRec> rec;
  std::vector<double> val;
  std::vector<size_t> next; // next record to read, per call site
  std::vector<int> seq;     // sites whose joint draw does not hold
  rxTmvPrev prev;
};

// The block before this record at the call site
static rxTmvLast &rxTmvPrevLast(rxTmvPrev &p, rx_solving_options_ind *ind, int site) {
  if (p.id != ind->id || ind->idx < p.idx) p.last.clear();
  p.id = ind->id;
  p.idx = ind->idx;
  if (site >= (int)p.last.size()) rxMemResize(jointDraw, p.last, site + 1, rxTmvLast());
  return p.last[site];
}

#endif // __RXTMVSTATE_H__
