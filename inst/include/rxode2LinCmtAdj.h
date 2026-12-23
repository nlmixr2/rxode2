#ifndef RXODE2_LINCMT_ADJ_H
#define RXODE2_LINCMT_ADJ_H
/* The hook of the linCmt() costate sweep (rxode2lincmt).
 *
 * rxode2LinCmtAdjArm(cb, ctx), pointer slot 149, arms it before a solve: every pure linCmt() subject then records its
 * tape in rxode2lincmt while it solves, and after its last record cb(ind, id, ctx) runs on the solver thread, where
 * the caller sweeps the tape with rxode2lincmt's own entry points; the tape is freed when cb returns.  The solve does
 * not evaluate the model's outputs (ind->lhs) while the hook is armed: a caller that wants them calls calc_lhs.
 * rxode2LinCmtAdjArm(NULL, NULL) disarms it, also after an error.  Call both from the main thread.
 * rxode2 never reads the tape, so its layout is rxode2lincmt's own.
 *
 * rxode2LinCmtDoseRec(ind, at, f), pointer slot 150 (rxode2lincmt finds it by name), says what the solve did with the
 * dosing record at sorted position at: *f is the f() it applied to a bolus, replace or multiply record, kept while the
 * subject was solved (1 in a model without dose parameters, NA for every other record); the return value is the record of the data that started the infusion this one stops, -1
 * when it stops none.  Call it on the thread that solves the subject, during its solve or in cb. */
#if defined(__cplusplus)
extern "C" {
#endif
struct rx_solving_options_ind_s;
typedef int (*rxLcAdjCb_t)(struct rx_solving_options_ind_s *ind, int id, void *ctx);
#if defined(__cplusplus)
}
#endif
#endif
