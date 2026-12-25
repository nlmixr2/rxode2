#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <R.h>
#include <Rinternals.h>
#include "lsoda.h"
#include "common.h"
#include "lsoda_internal.h"
#include "prjaFd.h"

/* The block forward substitution through the factors prjaTri() (prjaTri.c) keeps in wm */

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

/* block b's right-hand side minus its coupling to the solved block c */
static void rxLsodaTriCouple(double **wm, const rxLsodaLay *L, int b, int c, double *y)
{
	const int o = L->off[b], m = rxLsodaTriM(L, b);
	const int oc = L->off[c], mc = rxLsodaTriM(L, c);
	const double *x = y + oc;
	for (int i = 1; i <= m; i++) {
		const double *r = wm[o + i] + oc;
		double t = 0.;
		for (int j = 1; j <= mc; j++) t += r[j] * x[j];
		y[o + i] -= t;
	}
}

/* P d = r, P block lower triangular: d of block 0 (f_x), then each block from its rhs minus its couplings to
   the blocks before it, solved with its pattern's factor */
void rxLsodaTriSolve(struct lsoda_context_t * ctx, double *y)
{
	double **wm = _rxC(wm);
	const rxLsodaLay *L = &_rxC(blk);
	const int nb = L->nb, n = _rxC(tri);
	rxLsodaLuSolve(wm, 0, 0, n, _rxC(ipvt), y);
	for (int b = 1; b < nb; b++) {
		for (int c = 0; c < b; c++)
			if (L->dep[b * nb + c]) rxLsodaTriCouple(wm, L, b, c, y);
		const int m = rxLsodaTriM(L, b);
		const int op = L->off[(m == n) ? 0 : L->pat[b]];
		rxLsodaLuSolve(wm, op, op, m, _rxC(ipvt) + op, y + L->off[b]);
	}
}
