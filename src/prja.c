#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <R.h>
#include <Rinternals.h>
#include <stdio.h>
#include <math.h>
#include "lsoda.h"
#include "blas.h"
#include "common.h"
#include "lsoda_internal.h"

#define _(String) (String)

#include "rxPrintfFormat.h"
void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);

/* weighted max-row norm of the block-diagonal h el1 J held in wm (before + I) */
static double prjaBlkNorm(double **wm, double *ewt, int nx, int lead, int nz, int ne)
{
	double an = 0.;
	for (int i = 1; i <= ne && i <= nz; i++) {
		double sum = 0.;
		if (i <= lead) {
			const int a = (i - 1) % nx + 1, off = i - a;
			for (int j = 1; j <= nx && off + j <= ne; j++) sum += fabs(wm[a][j]) / ewt[off + j];
		} else {
			for (int j = lead + 1; j <= nz && j <= ne; j++) sum += fabs(wm[i][j - lead]) / ewt[j];
		}
		an = fmax(an, sum * ewt[i]);
	}
	return an;
}

/* Block mode (see common.h): finite differences of the x columns (x rows only) and
   of the tail columns (tail rows only), nx + nt evaluations instead of neq; the
   couplings are dropped (the chord still converges to the same corrector root, at
   the rate of the diagonal blocks).  pdnorm is the norm of the block-diagonal J. */
static int prjaBlk(struct lsoda_context_t * ctx, double *y)
{
	const int neq = ctx->neq, nx = _rxC(blkNx), lead = nx * (1 + _rxC(blkQ));
	const int nz = neq - _rxC(blkZ), nt = nz - lead, ne = _rxNE;
	double **wm = _rxC(wm), *ewt = _rxC(ewt);
	int i, j, ier;
	_rxC(nje)++;
	const double hl0 = _rxC(h) * _rxC(el)[1];
	double fac = vmnorm0(ne, _rxC(savf), ewt);
	double r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) ne) * fac;
	if (r0 == 0.)
		r0 = 1.;
	for (j = 1; j <= nz; j++) {
		if (j > nx && j <= lead) continue;
		const int lo = j <= nx ? 1 : lead + 1, hi = j <= nx ? nx : nz, c = j <= nx ? j : j - lead;
		double yj = y[j], r = fmax(SQRTETA * fabs(yj), r0 / ewt[j]);
		y[j] += r;
		fac = -hl0 / r;
		(*ctx->function) (_rxC(tn), y + 1, _rxC(acor) + 1, ctx->data);
		for (i = lo; i <= hi; i++)
			wm[i][c] = (_rxC(acor)[i] - _rxC(savf)[i]) * fac;
		y[j] = yj;
		_rxC(nfe)++;
	}
	_rxC(pdnorm) = prjaBlkNorm(wm, ewt, nx, lead, nz, ne) / fabs(hl0);
	for (i = 1; i <= nx; i++) wm[i][i] += 1.;
	for (i = 1; i <= nt; i++) wm[lead + i][i] += 1.;
	_rxC(blkWm) = 1;
	dgefa0(wm, nx, _rxC(ipvt), &ier);
	if (ier != 0) return 0;
	if (nt > 0) {
		dgefa0(wm + lead, nt, _rxC(ipvt) + lead, &ier);
		if (ier != 0) return 0;
	}
	return 1;
}

int prja(struct lsoda_context_t * ctx, double *y)
{
	int             i, ier, j;
	if (_rxC(blkNx) > 0 && !_rxC(blkFull)) return prjaBlk(ctx, y);
	_rxC(blkWm) = _rxC(blkFull) = 0;
	double          fac, hl0, r, r0, yj;
	const int neq = ctx->neq;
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
		fac = vmnorm0(_rxNE, _rxC(savf), _rxC(ewt));
		r0 = 1000. * fabs(_rxC(h)) * ETA * ((double) _rxNE) * fac;
		if (r0 == 0.)
			r0 = 1.;
		for (j = 1; j <= neq; j++) {
			yj = y[j];
			r = fmax(SQRTETA * fabs(yj), r0 / _rxC(ewt)[j]);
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
		_rxC(pdnorm) = fnorm0(_rxNE, _rxC(wm), _rxC(ewt)) / fabs(hl0);
/*
   Add identity matrix.
*/
		for (i = 1; i <= neq; i++)
			_rxC(wm)[i][i] += 1.;
/*
   Do LU decomposition on P.
*/
		dgefa0(_rxC(wm), neq, _rxC(ipvt), &ier);
		if (ier != 0)
		return 0;
	}
	return 1;
}				/* end prja   */
