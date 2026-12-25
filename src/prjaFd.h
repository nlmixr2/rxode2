#ifndef __PRJAFD_H__
#define __PRJAFD_H__
/* Finite-difference helpers of the chord matrix (prja.c, prjaTri.c), and the block-triangular entry points
   (prjaTri.c) that prja() and solsy() call.  Include after lsoda.h, common.h and lsoda_internal.h. */
#include <math.h>
#include <float.h>
#include "blas.h"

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

/* The base increment of ncol differenced columns */
static inline double prjaR0(struct lsoda_context_t * ctx, int ncol)
{
	const double fac0 = vmnorm0(ncol, _rxC(savf), _rxC(ewt));
	double r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) ncol) * fac0;
	if (r0 == 0.)
		r0 = 1.;
	return r0;
}

/* the width of block b */
static inline int rxLsodaTriM(const rxLsodaLay *L, int b)
{
	return L->off[b + 1] - L->off[b];
}

/* block b is the first of a pruned pattern: it keeps that pattern's factor in its diagonal block */
static inline int rxLsodaTriOwnPat(const rxLsodaLay *L, int b)
{
	return L->pat[b] == b && rxLsodaTriM(L, b) != L->n;
}

void rxLsodaLayCur(rxLsodaLay *L);
int rxLsodaTriN(struct lsoda_context_t * ctx, rxLsodaLay *L);
int prjaTri(struct lsoda_context_t * ctx, double *y, const rxLsodaLay *L, double hl0);
void rxLsodaTriSolve(struct lsoda_context_t * ctx, double *y);
#endif
