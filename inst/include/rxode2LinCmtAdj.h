#ifndef RXODE2_LINCMT_ADJ_H
#define RXODE2_LINCMT_ADJ_H
/* The hook of the linCmt() costate sweep (rxode2lincmt).
 *
 * rxode2LinCmtAdjSet(cb, ctx), pointer slot 149 (named rxode2LinCmtAdjArm in .rxode2ptrs()), arms it before a solve:
 * every pure linCmt() subject then records its tape in rxode2lincmt while it solves, and after its last record
 * cb(ind, id, ctx) runs on the solver thread, where the caller sweeps the tape with rxode2lincmt's own entry points;
 * the tape is freed when cb returns.  The solve does not evaluate the model's outputs (ind->lhs) while the hook is
 * armed: a caller that wants them calls calc_lhs.
 * rxode2LinCmtAdjSet(NULL, NULL) disarms it, also after an error.  Call both from the main thread.
 * rxode2 never reads the tape, so its layout is rxode2lincmt's own. */
#if defined(__cplusplus)
extern "C" {
#endif
struct rx_solving_options_ind_s;
typedef int (*rxLcAdjCb_t)(struct rx_solving_options_ind_s *ind, int id, void *ctx);
#if defined(__cplusplus)
}
#endif
#endif
