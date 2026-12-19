#ifndef RX_LINCMT_ADJ_DRIVER_H
#define RX_LINCMT_ADJ_DRIVER_H
#include "../inst/include/rxode2LinCmtAdj.h"
extern "C" {
void rxode2LinCmtAdjSet(rxLcAdjCb_t fn, void *ctx);
int rxode2LinCmtAdjGrad(struct rx_solving_options_ind_s *ind, rxLcAdjReq *q);
int rxLcAdjActive(void);
void rxLcAdjBegin(struct rx_solving_options_ind_s *ind);
void rxLcAdjEnd(struct rx_solving_options_ind_s *ind, int id);
}
#endif
