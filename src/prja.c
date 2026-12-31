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
#include "prjaFd.h"

#define _(String) (String)

#include "rxPrintfFormat.h"
void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);

/* Forward-sensitivity layout of the model's states, set when the model is
   loaded (rxData.cpp, rxLsodaSensLayout): the n plain states, then nb - 1
   blocks of sensitivities; block b is the states [rxLsodaOff[b],
   rxLsodaOff[b+1]), holding the rows rxLsodaRow[] (ascending) of the n
   original states, and rxLsodaPat[b] is the first block with the same rows. */
int rxLsodaN = 0, rxLsodaNb = 0;
int *rxLsodaOff = NULL, *rxLsodaRow = NULL, *rxLsodaPat = NULL, *rxLsodaDep = NULL, *rxLsodaCol = NULL;
int rxLsodaNcol = 0;
int *rxLsodaPair = NULL, *rxLsodaPos = NULL;
int rxLsodaNpair = -1;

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
	const double r0 = prjaR0(ctx, ncol);
	for (int j = 1; j <= ncol; j++) {
		const double yj = y[j];
		const double r = prjaInc(ctx, yj, j, r0, hl0);
		y[j] += r;
		const double fac = -hl0 / r;
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (int i = 1; i <= ncol; i++)
			_rxC(wm)[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
		y[j] = yj;
	}
	_rxC(nfe) += ncol;
}

/* column jj of the banded J (perturbed in a group), its rows in the band, into abd; y[jj] put back */
static void prjaBandCol(struct lsoda_context_t * ctx, double *y, double *abd, int jj, double r0, double hl0)
{
	const int neq = ctx->neq, ml = ctx->opt->bandMl, mu = ctx->opt->bandMu;
	const int lda = 2 * ml + mu + 1;
	const double yjj = _rxC(yh)[1][jj];
	y[jj] = yjj;
	const double fac = -hl0 / prjaInc(ctx, yjj, jj, r0, hl0);
	const int i1 = jj - mu > 1 ? jj - mu : 1;
	const int i2 = jj + ml < neq ? jj + ml : neq;
	for (int i = i1; i <= i2; i++)
		abd[(i - jj + ml + mu) + (jj - 1) * lda] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
}

/*
   miter 5: a banded J by ml + mu + 1 grouped differences (columns ml + mu + 1
   apart share no row), in LINPACK band storage at wm[1] with leading dimension
   2ml + mu + 1 (alloc_mem's wm rows are contiguous), factored by dgbfa0.
*/
static int prjaBand(struct lsoda_context_t * ctx, double *y, double hl0)
{
	const int neq = ctx->neq, ml = ctx->opt->bandMl, mu = ctx->opt->bandMu;
	const int mband = ml + mu + 1, lda = 2 * ml + mu + 1;
	const int mba = mband < neq ? mband : neq;
	double *abd = _rxC(wm)[1];
	const double r0 = prjaR0(ctx, neq);
	for (int i = lda * neq; i--;)
		abd[i] = 0.;
	for (int j = 1; j <= mba; j++) {
		for (int i = j; i <= neq; i += mband)
			y[i] = _rxC(yh)[1][i] + prjaInc(ctx, _rxC(yh)[1][i], i, r0, hl0);
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (int jj = j; jj <= neq; jj += mband) prjaBandCol(ctx, y, abd, jj, r0, hl0);
	}
	_rxC(nfe) += mba;
	_rxC(pdnorm) = bnorm0(abd, lda, neq, ml, mu, _rxC(ewt) + 1) / fabs(hl0);
	for (int j = 0; j < neq; j++)
		abd[(ml + mu) + j * lda] += 1.;
	int ier;
	dgbfa0(abd, lda, neq, ml, mu, _rxC(ipvt) + 1, &ier);
	return ier == 0;
}

/* P = I - hl0 J, dense or (rxLsodaBlkN) the n x n block and the pruned patterns' factors */
static int prjaDense(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L, double hl0)
{
	const int blkn = _rxC(blkn);
	const int neq = blkn ? blkn : ctx->neq; /* columns and LU size */
	prjaFdJac(ctx, y, neq, hl0);
	_rxC(pdnorm) = fnorm0(neq, _rxC(wm), _rxC(ewt)) / fabs(hl0);
	for (int i = 1; i <= neq; i++)
		_rxC(wm)[i][i] += 1.;
	if (blkn && !rxLsodaBlkFactor(ctx, L, blkn))
		return 0;
	int ier;
	dgefa0(_rxC(wm), neq, _rxC(ipvt), &ier);
	return ier == 0;
}

/*
   prja is called by stoda to compute and process the matrix
   P = I - h * el[1] * J, where J is an approximation to the Jacobian
   computed by finite differencing (miter = 2, or banded with miter = 5).
   J, scaled by -h * el[1], is stored in wm, its norm (consistent with
   vmnorm) is saved in pdnorm, and J is overwritten by P and LU-factored.
   With the block solve (rxLsodaBlkN) only the n x n block of the original
   states is formed, plus the factor of each pruned block pattern.
*/
int prja(struct lsoda_context_t * ctx, double *y)
{
	_rxC(nje)++;
	_rxC(blkn) = 0;
	_rxC(tri) = 0;
	if (_rxC(miter) == 5)
		return prjaBand(ctx, y, _rxC(h) * _rxC(el)[1]);
	if (_rxC(miter) != 2) {
	  RSprintf(_("[prja] _rxC(miter) != 2\n"));
		return 0;
	}
	const double hl0 = _rxC(h) * _rxC(el)[1];
	rxLsodaLay lay;
	_rxC(blkn) = rxLsodaBlkN(ctx, &lay);
	if (!_rxC(blkn)) _rxC(tri) = rxLsodaTriN(ctx, &lay);
	if (_rxC(blkn) || _rxC(tri)) _rxC(blk) = lay; /* solsy reads this copy */
	if (_rxC(tri)) return prjaTri(ctx, y, &lay, hl0);
	return prjaDense(ctx, y, &lay, hl0);
}				/* end prja   */
