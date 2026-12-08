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

/* The diagonal block of every sensitivity block is f_x restricted to the
   block's rows, so the chord matrix keeps only those blocks (a simplified
   Newton matrix: the residual still uses the full right-hand side).
   Returns n when the block solve applies to this context, else 0 (dense). */
int rxLsodaBlkN(struct lsoda_context_t * ctx)
{
	if (!ctx->opt->blockSens) return 0;
	if (rxLsodaNb < 2 || rxLsodaN <= 0 || rxLsodaOff[rxLsodaNb] != ctx->neq) return 0;
	return rxLsodaN;
}

/* Row offset (into wm and ipvt) of the factor of pruned block pattern b */
int rxLsodaBlkWork(int b)
{
	int o = rxLsodaN;
	for (int k = 1; k < b; k++) {
		const int m = rxLsodaOff[k + 1] - rxLsodaOff[k];
		if (rxLsodaPat[k] == k && m != rxLsodaN) o += m;
	}
	return o;
}

/* LU of each pruned block pattern: the principal submatrix of its rows,
   kept below the n x n factor.  Returns 0 on a singular block. */
static int rxLsodaBlkFactor(struct lsoda_context_t * ctx, int blkn)
{
	int ier;
	for (int b = 1; b < rxLsodaNb; b++) {
		const int m = rxLsodaOff[b + 1] - rxLsodaOff[b];
		if (rxLsodaPat[b] != b || m == blkn) continue;
		const int o = rxLsodaBlkWork(b), *K = rxLsodaRow + rxLsodaOff[b];
		for (int i = 1; i <= m; i++)
			for (int j = 1; j <= m; j++)
				_rxC(wm)[o + i][j] = _rxC(wm)[K[i - 1] + 1][K[j - 1] + 1];
		dgefa0(_rxC(wm) + o, m, _rxC(ipvt) + o, &ier);
		if (ier != 0)
			return 0;
	}
	return 1;
}

int prja(struct lsoda_context_t * ctx, double *y)
{
	int             i, ier, j;
	double          fac, hl0, r, r0, yj;
	const int neq0 = ctx->neq;
	const int blkn = rxLsodaBlkN(ctx);
	_rxC(blkn) = blkn;
	const int neq = blkn ? blkn : neq0; /* columns and LU size */
/*
   prja is called by stoda to compute and process the matrix
   P = I - _rxC(h) * _rxC(el)[1] * J, where J is an approximation to the Jacobian.
   Here J is computed by finite differencin.
   J, scaled by -_rxC(h) * _rxC(el)[1], is stored in _rxC(wm).  Then the norm of J ( the
   matrix norm consistent with the weihted max-norm on vectors given
   by vmnorm ) is computed, and J is overwritten by P.  P is then
   subjected to LU decomposition in preparation for later solution
   of linear systems with p as coefficient matrix.  This is done
   by defa if _rxC(miter) = 2, and by dgbfa if _rxC(miter) = 5.
*/
	_rxC(nje)++;
	hl0 = _rxC(h) * _rxC(el)[1];
/*
   If _rxC(miter) = 2, make neq calls to f to approximate J.
*/
	if (_rxC(miter) != 2) {
	  RSprintf(_("[prja] _rxC(miter) != 2\n"));
		return 0;
	}
	if (_rxC(miter) == 2) {
		fac = vmnorm0(neq, _rxC(savf), _rxC(ewt));
		r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) neq) * fac;
		if (r0 == 0.)
			r0 = 1.;
		for (j = 1; j <= neq; j++) {
			yj = y[j];
			r = fmax(SQRTETA * fabs(yj), r0 / _rxC(ewt)[j]);
			/* With f and y subnormal, r0 / ewt underflows and -hl0 / r would
			   overflow; take the increment an f of exactly zero gets. */
			if (r < fmax(DBL_MIN, fabs(hl0) / DBL_MAX))
				r = fmax(SQRTETA * fabs(yj), 1. / _rxC(ewt)[j]);
			y[j] += r;
			fac = -hl0 / r;
			(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
			for (i = 1; i <= neq; i++)
				_rxC(wm)[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
			y[j] = yj;
		}
		_rxC(nfe) += neq;
/*
   Compute norm of Jacobian.
*/
		_rxC(pdnorm) = fnorm0(neq, _rxC(wm), _rxC(ewt)) / fabs(hl0);
/*
   Add identity matrix.
*/
		for (i = 1; i <= neq; i++)
			_rxC(wm)[i][i] += 1.;
/*
   Do LU decomposition on P.
*/
		if (blkn && !rxLsodaBlkFactor(ctx, blkn))
			return 0;
		dgefa0(_rxC(wm), neq, _rxC(ipvt), &ier);
		if (ier != 0)
		return 0;
	}
	return 1;
}				/* end prja   */
