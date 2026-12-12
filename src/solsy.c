#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "lsoda.h"
#include "lsoda_internal.h"
#include "common.h"
#include <stdio.h>
#include <stdlib.h>
#include "blas.h"
#include <R.h>
#include <Rinternals.h>

extern int rxLsodaBlkWork(const rxLsodaLay *L, int b);

/* dgesl0 (job 0) on the n x n factor in rows ro + 1.. and columns co + 1.. of a, with plain loops: the
   blocks are small and the call overhead of ddot0 would be most of the work */
static void rxLsodaLuSolve(double **a, int ro, int co, int n, const int *ipvt, double *b)
{
	for (int k = 1; k <= n; k++) {
		const double *r = a[ro + k] + co;
		double t = 0.;
		for (int i = 1; i < k; i++) t += r[i] * b[i];
		b[k] = (b[k] - t) / r[k];
	}
	for (int k = n - 1; k >= 1; k--) {
		const double *r = a[ro + k] + co + k;
		const double *x = b + k;
		double t = 0.;
		for (int i = 1; i <= n - k; i++) t += r[i] * x[i];
		b[k] += t;
		const int j = ipvt[k];
		if (j != k) {
			t = b[j];
			b[j] = b[k];
			b[k] = t;
		}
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
	if (_rxC(miter) == 2) {
		const int n = _rxC(blkn);
		const int nt = _rxC(tri);
		if (nt) {
			/* P d = r, P block lower triangular: d of block 0 (f_x), then each block from its rhs minus
			   its couplings to the blocks before it, solved with its pattern's factor */
			double **wm = _rxC(wm);
			const rxLsodaLay *L = &_rxC(blk);
			const int nb = L->nb;
			rxLsodaLuSolve(wm, 0, 0, nt, _rxC(ipvt), y);
			for (int b = 1; b < nb; b++) {
				const int o = L->off[b], m = L->off[b + 1] - o;
				for (int c = 0; c < b; c++) {
					if (!L->dep[b * nb + c]) continue;
					const int oc = L->off[c], mc = L->off[c + 1] - oc;
					const double *x = y + oc;
					for (int i = 1; i <= m; i++) {
						const double *r = wm[o + i] + oc;
						double t = 0.;
						for (int j = 1; j <= mc; j++) t += r[j] * x[j];
						y[o + i] -= t;
					}
				}
				const int pb = (m == nt) ? 0 : L->pat[b];
				const int op = L->off[pb];
				rxLsodaLuSolve(wm, op, op, m, _rxC(ipvt) + op, y + o);
			}
		} else if (n) {
			/* block solve: every sensitivity block with its own (pruned) or
			   the shared n x n factor */
			dgesl0(_rxC(wm), n, _rxC(ipvt), y, 0);
			const rxLsodaLay *L = &_rxC(blk);
			for (int b = 1; b < L->nb; b++) {
				const int m = L->off[b + 1] - L->off[b];
				const int o = (m == n) ? 0 : rxLsodaBlkWork(L, L->pat[b]);
				dgesl0(_rxC(wm) + o, m, _rxC(ipvt) + o, y + L->off[b], 0);
			}
		} else {
			dgesl0(_rxC(wm), neq, _rxC(ipvt), y, 0);
		}
	}
	return 1;

}
