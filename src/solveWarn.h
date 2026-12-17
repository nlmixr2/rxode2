#ifndef __RXODE2_SOLVE_WARN_H__
#define __RXODE2_SOLVE_WARN_H__

#include "rxPrintfFormat.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Generic console-message aggregator for the ODE solver layer.

   Push: increment the counter for the message string `msg` and record
   `id` (an internal rxode2 subject id; -1 if not applicable) in a
   deduplicated set keyed by exact message text. The message text serves
   as the dedup key, so the right idiom is to pass a constant template
   string with %g/%d/%s placeholders rather than the rendered text -- that
   way "intdy -- t = %g illegal" with t=1.1 and t=2.3 collapse into one
   summary line instead of two.

   Flush: for every distinct message string seen since the last reset,
   print one summary line of the form
       [<msg>]: <count> warning(s) for subject(s): <id1>, <id2>, ..., (<N> more)
   and clear the buffers.  `maxIds` caps how many subject labels are listed.
   Each message keeps at most MAX_IDS (solveWarn.cpp) distinct solve ids
   (subject x simulation); past that, the count of the ones not listed is a
   lower bound, "(at least <N> more)".  The table holds MAX_MESSAGES distinct
   messages; when new ones arrived after it filled, the summary ends with
       [more than <MAX_MESSAGES> distinct messages]: <count> warning(s) not shown
   Prints nothing if no warnings accumulated.  Safe to call from serial code; uses an
   OpenMP critical region internally.  The last flush's lines, printed or
   silenced, are returned by _rxode2_rxSolveWarnLast() (R:
   .rxSolveWarnLast()); Reset clears them.

   Reset: drop all state without printing.

   Intended for non-stop warnings only. Anything that aborts the solve
   (Rf_error, hardfailure, etc.) must NOT route through this aggregator --
   those need to surface immediately, not be batched. */
void rxSolveWarnPush(int id, const char *msg, ...) R_PRINTF_FORMAT(2, 3);
/* As Push, and each "%%v" in `msg` marks a value of `stat` (in order) that is
   summarized rather than keyed on: the flushed line gives it as
   mean +/- sd (min/max) over the message's occurrences. */
void rxSolveWarnPushStat(int id, int nStat, const double *stat,
                         const char *msg, ...) R_PRINTF_FORMAT(4, 5);
/* As Push/PushStat, but kept when messages are silenced (getSilentErr()),
   where those are dropped: why a subject failed. */
void rxSolveWarnPushReason(int id, const char *msg, ...) R_PRINTF_FORMAT(2, 3);
void rxSolveWarnPushStatReason(int id, int nStat, const double *stat,
                               const char *msg, ...) R_PRINTF_FORMAT(4, 5);
void rxSolveWarnFlush(int maxIds);
void rxSolveWarnReset(void);

#ifdef __cplusplus
}
#endif

#endif
