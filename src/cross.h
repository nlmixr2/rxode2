// Threshold crossings (crossTime()/crossValue()): per-subject crossing state
// and root finding (cross.cpp).  The record-loop side lives in par_solve.cpp
// beside the tte() hook; this header is internal to rxode2.
#ifndef __RXODE2_CROSS_H__
#define __RXODE2_CROSS_H__

#include "tte.h"

extern "C" int rxCrossN(void);
extern "C" void rxCrossSetN(int n);
void rxCrossSubjectInit(int subj);
void rxCrossWatch(int subj);
int rxCrossBind(DL_FUNC f, int neq);
void rxCrossStart(rx_solving_options_ind *ind, int subj, int neq, double xs, double *ys);
int rxCrossAfter(rx_solving_options_ind *ind, int subj, int neq, double xs,
                 const double *ys, double xout, double *yout,
                 const rxTteInteg &integ);

#endif
