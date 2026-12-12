#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <R.h>
#include <Rinternals.h>
#include <stdio.h>
#include <string.h>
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
int *rxLsodaOff = NULL, *rxLsodaRow = NULL, *rxLsodaPat = NULL, *rxLsodaDep = NULL, *rxLsodaCol = NULL;
int rxLsodaNcol = 0;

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
		L->dep = rxLsodaDep;
		L->col = rxLsodaCol;
		L->ncol = rxLsodaNcol;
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

/* The chord matrix keeps its block lower triangle (rxLsodaLay.dep): returns n when the matrix of this
   context has that shape, else 0 (dense).  Its diagonal blocks are all f_x (of the rows of the block), so
   only f_x is factored; solsy solves block by block. */
static int rxLsodaTriN(struct lsoda_context_t * ctx, rxLsodaLay *L)
{
	if (ctx->opt->blockSens) return 0;
	rxLsodaLayCur(L);
	if (L->dep == NULL || L->nb < 2 || L->n <= 0 || L->off[L->nb] != ctx->neq) return 0;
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

/* LU of f_x (block 0 of wm, I - h el1 f_x) and of each pruned pattern's principal submatrix, kept in the
   diagonal block of its first block.  Returns 0 on a singular block. */
static int rxLsodaTriFactor(struct lsoda_context_t * ctx, const rxLsodaLay *L)
{
	const int n = L->n;
	int ier;
	for (int b = 1; b < L->nb; b++) {
		const int m = L->off[b + 1] - L->off[b];
		if (L->pat[b] != b || m == n) continue;
		const int o = L->off[b], *K = L->row + o;
		for (int i = 1; i <= m; i++)
			for (int j = 1; j <= m; j++)
				_rxC(wm)[o + i][o + j] = _rxC(wm)[K[i - 1] + 1][K[j - 1] + 1];
	}
	dgefa0(_rxC(wm), n, _rxC(ipvt), &ier);
	if (ier != 0) return 0;
	for (int b = 1; b < L->nb; b++) {
		const int m = L->off[b + 1] - L->off[b];
		if (L->pat[b] != b || m == n) continue;
		const int o = L->off[b];
		double *rp[m + 1];
		for (int i = 1; i <= m; i++) rp[i] = _rxC(wm)[o + i] + o;
		dgefa0(rp, m, _rxC(ipvt) + o, &ier);
		if (ier != 0) return 0;
	}
	return 1;
}

/* Finite-difference increment of state j */
static inline double prjaInc(struct lsoda_context_t * ctx, double yj, int j, double r0, double hl0)
{
	double r = fmax(SQRTETA * fabs(yj), r0 / _rxC(ewt)[j]);
	/* With f and y subnormal, r0 / ewt underflows and -hl0 / r would
	   overflow; take the increment an f of exactly zero gets. */
	if (r < fmax(DBL_MIN, fabs(hl0) / DBL_MAX))
		r = fmax(SQRTETA * fabs(yj), 1. / _rxC(ewt)[j]);
	return r;
}

static double prjaR0(struct lsoda_context_t * ctx, int ncol)
{
	const double fac0 = vmnorm0(ncol, _rxC(savf), _rxC(ewt));
	double r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) ncol) * fac0;
	if (r0 == 0.)
		r0 = 1.;
	return r0;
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

/* the columns of the plain states (block 0): all rows, f_x and the blocks' couplings to the states */
static void prjaTriPlain(struct lsoda_context_t * ctx, double *y, int n, double r0, double hl0)
{
	const int N = ctx->neq;
	double **wm = _rxC(wm);
	for (int j = 1; j <= n; j++) {
		const double yj = y[j];
		const double r = prjaInc(ctx, y[j], j, r0, hl0);
		y[j] += r;
		const double fac = -hl0 / r;
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (int i = 1; i <= N; i++)
			wm[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
		y[j] = yj;
	}
}

/* the jj-th column of every block of colour g that has one, perturbed together: one right-hand side call;
   only the rows of the blocks that read the column are kept */
static void prjaTriGroupCol(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L,
                            int g, int jj, double r0, double hl0)
{
	const int nb = L->nb;
	double **wm = _rxC(wm);
	double sv[nb], fc[nb];
	for (int c = 1; c < nb; c++) {
		if (L->col[c] != g || jj > L->off[c + 1] - L->off[c]) continue;
		const int j = L->off[c] + jj;
		sv[c] = y[j];
		const double r = prjaInc(ctx, y[j], j, r0, hl0);
		y[j] += r;
		fc[c] = -hl0 / r;
	}
	(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
	for (int c = 1; c < nb; c++) {
		if (L->col[c] != g || jj > L->off[c + 1] - L->off[c]) continue;
		const int j = L->off[c] + jj;
		y[j] = sv[c];
		for (int b = c + 1; b < nb; b++) {
			if (!L->dep[b * nb + c]) continue;
			for (int i = L->off[b] + 1; i <= L->off[b + 1]; i++)
				wm[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fc[c];
		}
	}
}

/* the width of the widest block of colour g */
static int prjaTriWidth(const rxLsodaLay *L, int g)
{
	int mx = 0;
	for (int c = 1; c < L->nb; c++)
		if (L->col[c] == g && L->off[c + 1] - L->off[c] > mx) mx = L->off[c + 1] - L->off[c];
	return mx;
}

/* J of the block lower triangle, scaled by -hl0, into wm with the right-hand side calls it needs: the
   columns of block 0 (all rows: f_x and the blocks' couplings to the states), the columns of the blocks
   other blocks read (only those rows), the blocks of one colour together (they never meet in a row), and
   f_x copied into the diagonal blocks (rows and columns of the block). */
static void prjaTriJac(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L, double hl0)
{
	const int N = ctx->neq, nb = L->nb, n = L->n;
	const double r0 = prjaR0(ctx, N);
	double **wm = _rxC(wm);
	for (int i = 1; i <= N; i++)
		memset(wm[i] + 1, 0, sizeof(double) * (size_t) N);
	prjaTriPlain(ctx, y, n, r0, hl0);
	int ncall = n;
	for (int g = 0; g < L->ncol; g++) {
		const int mx = prjaTriWidth(L, g);
		for (int jj = 1; jj <= mx; jj++) prjaTriGroupCol(ctx, y, L, g, jj, r0, hl0);
		ncall += mx;
	}
	_rxC(nfe) += ncall;
	for (int b = 1; b < nb; b++) {
		const int o = L->off[b], m = L->off[b + 1] - o;
		const int *K = L->row + o;
		for (int i = 1; i <= m; i++)
			for (int j = 1; j <= m; j++)
				wm[o + i][o + j] = wm[K[i - 1] + 1][K[j - 1] + 1];
	}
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
	const double fac0 = vmnorm0(neq, _rxC(savf), _rxC(ewt));
	double r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) neq) * fac0;
	if (r0 == 0.)
		r0 = 1.;
	for (int i = lda * neq; i--;)
		abd[i] = 0.;
	for (int j = 1; j <= mba; j++) {
		for (int i = j; i <= neq; i += mband)
			y[i] = _rxC(yh)[1][i] + prjaInc(ctx, _rxC(yh)[1][i], i, r0, hl0);
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (int jj = j; jj <= neq; jj += mband) {
			const double yjj = _rxC(yh)[1][jj];
			y[jj] = yjj;
			const double fac = -hl0 / prjaInc(ctx, yjj, jj, r0, hl0);
			const int i1 = jj - mu > 1 ? jj - mu : 1;
			const int i2 = jj + ml < neq ? jj + ml : neq;
			for (int i = i1; i <= i2; i++)
				abd[(i - jj + ml + mu) + (jj - 1) * lda] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
		}
	}
	_rxC(nfe) += mba;
	_rxC(pdnorm) = bnorm0(abd, lda, neq, ml, mu, _rxC(ewt) + 1) / fabs(hl0);
	for (int j = 0; j < neq; j++)
		abd[(ml + mu) + j * lda] += 1.;
	int ier;
	dgbfa0(abd, lda, neq, ml, mu, _rxC(ipvt) + 1, &ier);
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
	rxLsodaLay lay;
	const int blkn = rxLsodaBlkN(ctx, &lay);
	int tri = blkn ? 0 : rxLsodaTriN(ctx, &lay);
	_rxC(blkn) = blkn;
	if (blkn || tri) _rxC(blk) = lay; /* solsy reads this copy */
	const int neq = blkn ? blkn : ctx->neq; /* columns and LU size */
	_rxC(nje)++;
	if (_rxC(miter) == 5) {
		_rxC(blkn) = 0;
		_rxC(tri) = 0;
		return prjaBand(ctx, y, _rxC(h) * _rxC(el)[1]);
	}
	if (_rxC(miter) != 2) {
	  RSprintf(_("[prja] _rxC(miter) != 2\n"));
		return 0;
	}
	const double hl0 = _rxC(h) * _rxC(el)[1];
	_rxC(tri) = tri;
	if (tri) {
		prjaTriJac(ctx, y, &lay, hl0);
	} else {
		prjaFdJac(ctx, y, neq, hl0);
	}
	_rxC(pdnorm) = fnorm0(neq, _rxC(wm), _rxC(ewt)) / fabs(hl0);
	if (tri) {
		for (int i = 1; i <= tri; i++)
			_rxC(wm)[i][i] += 1.;
		return rxLsodaTriFactor(ctx, &lay);
	}
	for (int i = 1; i <= neq; i++)
		_rxC(wm)[i][i] += 1.;
	if (blkn && !rxLsodaBlkFactor(ctx, &lay, blkn))
		return 0;
	int ier;
	dgefa0(_rxC(wm), neq, _rxC(ipvt), &ier);
	return ier == 0;
}				/* end prja   */
