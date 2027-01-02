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
 * rxode2LinCmtAdjArmThread(cb, ctx), pointer slot 153, does the same for the solves of the calling thread only, so a
 * loop over the subjects can take the tape of one solve while its other solves, and those of the other threads, stay
 * ordinary solves.  The model of such a solve reads the value of linCmt() only: rxode2lincmt solves its rows for their
 * amounts (the tape is started with 2 instead of 1).  Arm and disarm it once on the main thread before a parallel loop
 * arms it.
 *
 * rxode2LinCmtDoseRec(ind, at, f), pointer slot 150 (rxode2lincmt finds it by name), says what the solve did with the
 * dosing record at sorted position at, as noted while the subject was solved.  It returns
 *   -2     the solve did not apply the record (a reset or a steady-state dose cancelled it); *f is NA;
 *   >= 0   the record is the stop of an infusion (given or modeled rate or duration): the record that started it;
 *   -1     the record was applied and stops no infusion, or its start is not known.
 * *f is the f() the solve applied to a bolus, replace or multiply record or to the start of an infusion (1 in a model
 * without dose parameters).  It is NA for the stop of an infusion and for a record that was not noted (a dose rxode2
 * pushed itself): not known, which is not
 * the same as not applied.  With no hook armed nothing is noted: *f is then f() read again at the record's time and
 * position (rxode2lincmt's forward sensitivities ask so), and no record is reported as -2.
 * Call it on the thread that solves the subject, during its solve or in cb.
 *
 * rxode2LinCmtReread(ind, i, on), pointer slot 157 (found by name as well): the infusion of a modeled rate() or dur()
 * that raw record on started runs after the record at sorted position i.  It returns the sorted position of the record
 * whose rate() or dur() it has from there on (i, or with nonmem = TRUE the next data record), or -1 when it is not
 * read again there.  For the start `on` of a fixed rate it returns the sorted position of `on` when the model has an
 * f(), which makes rxode2 time the stop by its start, alag() included, and else -1. */
#if defined(__cplusplus)
extern "C" {
#endif
struct rx_solving_options_ind_s;
typedef int (*rxLcAdjCb_t)(struct rx_solving_options_ind_s *ind, int id, void *ctx);
#if defined(__cplusplus)
}
#endif
#endif
