#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <R.h>
#include <Rinternals.h>
#include <stdio.h>
#include <math.h>
#include <float.h>
#include "lsoda.h"
#include "blas.h"
#include "common.h"
#include "lsoda_internal.h"

#define _(String) (String)

#include "rxPrintfFormat.h"
void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);

/* Forward-sensitivity layout of the model's states, set when the model is
   loaded (rxData.cpp, rxLsodaSensLayout): the n plain states, then nb - 1
   blocks of sensitivities; block b is the states [rxLsodaOff[b],
   rxLsodaOff[b+1]), holding the rows rxLsodaRow[] (ascending) of the n
   original states, and rxLsodaPat[b] is the first block with the same rows. */
int rxLsodaN = 0, rxLsodaNb = 0;
int *rxLsodaOff = NULL, *rxLsodaRow = NULL, *rxLsodaPat = NULL;

/* The layout one solve uses: the globals above (the model the solve was set
   up for), or, while ind_solve_peer() solves another model, that model's own
   (rxLsodaLayTls, set and put back there; NULL = the globals). */
__thread const rxLsodaLay *rxLsodaLayTls = NULL;

static void rxLsodaLayCur(rxLsodaLay *L)
{
	if (rxLsodaLayTls != NULL) {
		*L = *rxLsodaLayTls;
	} else {
		L->n = rxLsodaN;
		L->nb = rxLsodaNb;
		L->off = rxLsodaOff;
		L->row = rxLsodaRow;
		L->pat = rxLsodaPat;
	}
}

/* The diagonal block of every sensitivity block is f_x restricted to the
   block's rows, so the chord matrix keeps only those blocks (a simplified
   Newton matrix: the residual still uses the full right-hand side).
   Returns n when the block solve applies to this context, else 0 (dense). */
static int rxLsodaBlkN(struct lsoda_context_t * ctx, rxLsodaLay *L)
{
	if (!ctx->opt->blockSens) return 0;
	rxLsodaLayCur(L);
	if (L->nb < 2 || L->n <= 0 || L->off[L->nb] != ctx->neq) return 0;
	return L->n;
}

/* Row offset (into wm and ipvt) of the factor of pruned block pattern b */
int rxLsodaBlkWork(const rxLsodaLay *L, int b)
{
	int o = L->n;
	for (int k = 1; k < b; k++) {
		const int m = L->off[k + 1] - L->off[k];
		if (L->pat[k] == k && m != L->n) o += m;
	}
	return o;
}

/* LU of each pruned block pattern: the principal submatrix of its rows,
   kept below the n x n factor.  Returns 0 on a singular block. */
static int rxLsodaBlkFactor(struct lsoda_context_t * ctx, const rxLsodaLay *L, int blkn)
{
	int ier;
	for (int b = 1; b < L->nb; b++) {
		const int m = L->off[b + 1] - L->off[b];
		if (L->pat[b] != b || m == blkn) continue;
		const int o = rxLsodaBlkWork(L, b), *K = L->row + L->off[b];
		for (int i = 1; i <= m; i++)
			for (int j = 1; j <= m; j++)
				_rxC(wm)[o + i][j] = _rxC(wm)[K[i - 1] + 1][K[j - 1] + 1];
		dgefa0(_rxC(wm) + o, m, _rxC(ipvt) + o, &ier);
		if (ier != 0)
			return 0;
	}
	return 1;
}

/* Columns 1..ncol of J by finite differencing, scaled by -hl0, into the
   rows 1..ncol of wm (J[i][j] = d f_i / d y_j). */
static void prjaFdJac(struct lsoda_context_t * ctx, double *y, int ncol, double hl0)
{
	const double fac0 = vmnorm0(ncol, _rxC(savf), _rxC(ewt));
	double r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) ncol) * fac0;
	if (r0 == 0.)
		r0 = 1.;
	for (int j = 1; j <= ncol; j++) {
		const double yj = y[j];
		double r = fmax(SQRTETA * fabs(yj), r0 / _rxC(ewt)[j]);
		/* With f and y subnormal, r0 / ewt underflows and -hl0 / r would
		   overflow; take the increment an f of exactly zero gets. */
		if (r < fmax(DBL_MIN, fabs(hl0) / DBL_MAX))
			r = fmax(SQRTETA * fabs(yj), 1. / _rxC(ewt)[j]);
		y[j] += r;
		const double fac = -hl0 / r;
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (int i = 1; i <= ncol; i++)
			_rxC(wm)[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
		y[j] = yj;
	}
	_rxC(nfe) += ncol;
}

/*
   prja is called by stoda to compute and process the matrix
   P = I - h * el[1] * J, where J is an approximation to the Jacobian
   computed by finite differencing (miter = 2; miter = 5 is not implemented).
   J, scaled by -h * el[1], is stored in wm, its norm (consistent with
   vmnorm) is saved in pdnorm, and J is overwritten by P and LU-factored.
   With the block solve (rxLsodaBlkN) only the n x n block of the original
   states is formed, plus the factor of each pruned block pattern.
*/
int prja(struct lsoda_context_t * ctx, double *y)
{
	rxLsodaLay lay;
	const int blkn = rxLsodaBlkN(ctx, &lay);
	_rxC(blkn) = blkn;
	if (blkn) _rxC(blk) = lay; /* solsy reads this copy */
	const int neq = blkn ? blkn : ctx->neq; /* columns and LU size */
	_rxC(nje)++;
	if (_rxC(miter) != 2) {
	  RSprintf(_("[prja] _rxC(miter) != 2\n"));
		return 0;
	}
	const double hl0 = _rxC(h) * _rxC(el)[1];
	prjaFdJac(ctx, y, neq, hl0);
	_rxC(pdnorm) = fnorm0(neq, _rxC(wm), _rxC(ewt)) / fabs(hl0);
	for (int i = 1; i <= neq; i++)
		_rxC(wm)[i][i] += 1.;
	if (blkn && !rxLsodaBlkFactor(ctx, &lay, blkn))
		return 0;
	int ier;
	dgefa0(_rxC(wm), neq, _rxC(ipvt), &ier);
	return ier == 0;
}				/* end prja   */
