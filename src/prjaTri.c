#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <R.h>
#include <Rinternals.h>
#include <string.h>
#include "lsoda.h"
#include "blas.h"
#include "common.h"
#include "lsoda_internal.h"
#include "prjaFd.h"

/* liblsoda's chord matrix of a forward-sensitivity model by its block lower triangle (rxLsodaLay.dep): the
   Jacobian with the right-hand side calls that structure needs, and one LU of f_x and of each pruned
   pattern (prjaTri); solsyTri.c solves with them. */

extern int rxLsodaN, rxLsodaNb, rxLsodaNcol;
extern int rxLsodaNpair;
extern int *rxLsodaPair, *rxLsodaPos;
extern int *rxLsodaOff, *rxLsodaRow, *rxLsodaPat, *rxLsodaDep, *rxLsodaCol;

/* The layout one solve uses: the globals (the model the solve was set up for), or, while ind_solve_peer()
   solves another model, that model's own (rxLsodaLayTls, set and put back there; NULL = the globals). */
__thread const rxLsodaLay *rxLsodaLayTls = NULL;

void rxLsodaLayInst(rxLsodaLay *L);
void rxLsodaLayCur(rxLsodaLay *L)
{
	if (rxLsodaLayTls != NULL) {
		*L = *rxLsodaLayTls;
		return;
	}
	rxLsodaLayInst(L);
}

/* the installed model's layout */
void rxLsodaLayInst(rxLsodaLay *L)
{
	L->n = rxLsodaN;
	L->nb = rxLsodaNb;
	L->off = rxLsodaOff;
	L->row = rxLsodaRow;
	L->pat = rxLsodaPat;
	L->dep = rxLsodaDep;
	L->col = rxLsodaCol;
	L->ncol = rxLsodaNcol;
	L->pair = rxLsodaPair;
	L->pos = rxLsodaPos;
	L->npair = rxLsodaNpair;
}

/* The chord matrix keeps its block lower triangle (rxLsodaLay.dep): returns n when the matrix of this
   context has that shape, else 0 (dense).  Its diagonal blocks are all f_x (of the rows of the block), so
   only f_x is factored; solsy solves block by block. */
int rxLsodaTriN(struct lsoda_context_t * ctx, rxLsodaLay *L)
{
	if (ctx->opt->blockSens) return 0;
	rxLsodaLayCur(L);
	if (L->dep == NULL || L->nb < 2 || L->n <= 0 || L->off[L->nb] != ctx->neq) return 0;
	return L->n;
}

/* the principal submatrix of block b's rows (of block 0), into b's diagonal block */
static void rxLsodaTriPatCopy(double **wm, const rxLsodaLay *L, int b)
{
	const int o = L->off[b], m = rxLsodaTriM(L, b), *K = L->row + o;
	for (int i = 1; i <= m; i++)
		for (int j = 1; j <= m; j++)
			wm[o + i][o + j] = wm[K[i - 1] + 1][K[j - 1] + 1];
}

/* LU of block b's diagonal block in place; 0 when singular */
static int rxLsodaTriPatFactor(struct lsoda_context_t * ctx, const rxLsodaLay *L, int b)
{
	const int o = L->off[b], m = rxLsodaTriM(L, b);
	double *rp[m + 1];
	int ier;
	for (int i = 1; i <= m; i++) rp[i] = _rxC(wm)[o + i] + o;
	dgefa0(rp, m, _rxC(ipvt) + o, &ier);
	return ier == 0;
}

/* LU of f_x (block 0 of wm, I - h el1 f_x) and of each pruned pattern's principal submatrix, kept in the
   diagonal block of its first block.  Returns 0 on a singular block. */
static int rxLsodaTriFactor(struct lsoda_context_t * ctx, const rxLsodaLay *L)
{
	int ier;
	for (int b = 1; b < L->nb; b++)
		if (rxLsodaTriOwnPat(L, b)) rxLsodaTriPatCopy(_rxC(wm), L, b);
	dgefa0(_rxC(wm), L->n, _rxC(ipvt), &ier);
	if (ier != 0) return 0;
	for (int b = 1; b < L->nb; b++)
		if (rxLsodaTriOwnPat(L, b) && !rxLsodaTriPatFactor(ctx, L, b)) return 0;
	return 1;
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

/* block c is of colour g and has a jj-th column */
static inline int prjaTriInGroup(const rxLsodaLay *L, int c, int g, int jj)
{
	return L->col[c] == g && jj <= rxLsodaTriM(L, c);
}

/* column j (of block c, perturbed with factor fac) into the rows of the blocks that read block c */
static void prjaTriStoreCol(struct lsoda_context_t * ctx, const rxLsodaLay *L, int c, int j, double fac)
{
	const int nb = L->nb;
	double **wm = _rxC(wm);
	for (int b = c + 1; b < nb; b++) {
		if (!L->dep[b * nb + c]) continue;
		for (int i = L->off[b] + 1; i <= L->off[b + 1]; i++)
			wm[i][j] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
	}
}

/* the jj-th column of every block of colour g that has one, perturbed together: one right-hand side call;
   only the rows of the blocks that read the column are kept */
static void prjaTriGroupCol(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L,
                            int g, int jj, double r0, double hl0)
{
	const int nb = L->nb;
	double sv[nb], fc[nb];
	for (int c = 1; c < nb; c++) {
		if (!prjaTriInGroup(L, c, g, jj)) continue;
		const int j = L->off[c] + jj;
		sv[c] = y[j];
		const double r = prjaInc(ctx, y[j], j, r0, hl0);
		y[j] += r;
		fc[c] = -hl0 / r;
	}
	(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
	for (int c = 1; c < nb; c++) {
		if (!prjaTriInGroup(L, c, g, jj)) continue;
		const int j = L->off[c] + jj;
		y[j] = sv[c];
		prjaTriStoreCol(ctx, L, c, j, fc[c]);
	}
}

/* the width of the widest block of colour g */
static int prjaTriWidth(const rxLsodaLay *L, int g)
{
	int mx = 0;
	for (int c = 1; c < L->nb; c++)
		if (L->col[c] == g && rxLsodaTriM(L, c) > mx) mx = rxLsodaTriM(L, c);
	return mx;
}

/* J of the block lower triangle, scaled by -hl0, into wm with the right-hand side calls it needs: the
   columns of block 0 (all rows: f_x and the blocks' couplings to the states), the columns of the blocks
   other blocks read (only those rows), the blocks of one colour together (they never meet in a row), and
   f_x copied into the diagonal blocks (rows and columns of the block). */
static void prjaTriJac(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L, double hl0)
{
	const int N = ctx->neq;
	const double r0 = prjaR0(ctx, N);
	double **wm = _rxC(wm);
	for (int i = 1; i <= N; i++)
		memset(wm[i] + 1, 0, sizeof(double) * (size_t) N);
	prjaTriPlain(ctx, y, L->n, r0, hl0);
	int ncall = L->n;
	for (int g = 0; g < L->ncol; g++) {
		const int mx = prjaTriWidth(L, g);
		for (int jj = 1; jj <= mx; jj++) prjaTriGroupCol(ctx, y, L, g, jj, r0, hl0);
		ncall += mx;
	}
	_rxC(nfe) += ncall;
	for (int b = 1; b < L->nb; b++) rxLsodaTriPatCopy(wm, L, b);
}

/* P = I - hl0 J of the block lower triangle: J, its norm (pdnorm), and the factors solsy uses.
   Returns 0 on a singular block. */
int prjaTri(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L, double hl0)
{
	prjaTriJac(ctx, y, L, hl0);
	_rxC(pdnorm) = fnorm0(ctx->neq, _rxC(wm), _rxC(ewt)) / fabs(hl0);
	for (int i = 1; i <= L->n; i++)
		_rxC(wm)[i][i] += 1.;
	return rxLsodaTriFactor(ctx, L);
}
