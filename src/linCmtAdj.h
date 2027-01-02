#ifndef RX_LINCMT_ADJ_H
#define RX_LINCMT_ADJ_H
#include "../inst/include/rxode2LinCmtAdj.h"
#if defined(__cplusplus)
extern "C" {
#endif
void rxode2LinCmtAdjArm(rxLcAdjCb_t fn, void *ctx);
void rxode2LinCmtAdjArmThread(rxLcAdjCb_t fn, void *ctx);
int rxLcAdjActive(void);
void rxLcAdjBegin(struct rx_solving_options_ind_s *ind);
int rxode2LinCmtDoseRec(struct rx_solving_options_ind_s *ind, int at, double *f);
int rxode2LinCmtReread(struct rx_solving_options_ind_s *ind, int i, int on);
void rxLcAdjBefore(struct rx_solving_options_ind_s *ind);
void rxLcAdjAfter(struct rx_solving_options_ind_s *ind, double t, double *yp);
void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id);
#if defined(__cplusplus)
}
#endif
#endif
