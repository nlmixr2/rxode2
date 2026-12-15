#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "lsoda.h"
#include "lsoda_internal.h"
#include "common.h"
#include "prjaFd.h"
#include <stdio.h>
#include <stdlib.h>
#include "blas.h"
#include <R.h>
#include <Rinternals.h>

extern int rxLsodaBlkWork(const rxLsodaLay *L, int b);

/* block solve: every sensitivity block with its own (pruned) or the shared n x n factor */
static void rxLsodaBlkSolve(struct lsoda_context_t * ctx, double *y)
{
	const int n = _rxC(blkn);
	const rxLsodaLay *L = &_rxC(blk);
	dgesl0(_rxC(wm), n, _rxC(ipvt), y, 0);
	for (int b = 1; b < L->nb; b++) {
		const int m = L->off[b + 1] - L->off[b];
		const int o = (m == n) ? 0 : rxLsodaBlkWork(L, L->pat[b]);
		dgesl0(_rxC(wm) + o, m, _rxC(ipvt) + o, y + L->off[b], 0);
	}
}

int solsy(struct lsoda_context_t * ctx, double *y)

/*
   This routine manages the solution of the linear system arising from
   a chord iteration.  It is called if _rxC(miter) != 0.
   If _rxC(miter) is 2, it calls dgesl to accomplish this.
   If _rxC(miter) is 5, it calls dgbsl.

   y = the right-hand side vector on input, and the solution vector
       on output.
*/

{
	const int neq = ctx->neq;
	if (_rxC(miter) == 5) {
		const int ml = ctx->opt->bandMl, mu = ctx->opt->bandMu;
		dgbsl0(_rxC(wm)[1], 2 * ml + mu + 1, neq, ml, mu, _rxC(ipvt) + 1, y + 1);
		return 1;
	}
	if (_rxC(miter) != 2) {
		Rf_errorcall(R_NilValue, "liblsoda does not implement this. (solsy)");
	}
	if (_rxC(tri)) {
		rxLsodaTriSolve(ctx, y);
	} else if (_rxC(blkn)) {
		rxLsodaBlkSolve(ctx, y);
	} else {
		dgesl0(_rxC(wm), neq, _rxC(ipvt), y, 0);
	}
	return 1;

}
