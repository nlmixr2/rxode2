#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#include <math.h>
#include "lsoda.h"
#include "common.h"
#include "blas.h"
#include "lsoda_internal.h"
#include "lsoda_rows.h"
#include "../inst/include/rxMemAlloc.h"
#include <stdlib.h>

void lsPolishStat(int nf, int conv);

/* P = I - h el1 J at the iterate (savf = f(y)) for the polish; full = 0 keeps the
   block form when set.  prja uses acor as scratch.  Returns the f count, -1 on a
   failed LU. */
static int lsodaPolishP(struct lsoda_context_t * ctx, double *y, int miter0, int full)
{
	const int neq = ctx->neq, blk = _rxC(blkNx);
	double *ac = _rxC(acor);
	double *keep = (double *) rxMemMalloc(fixed, (neq + 1) * sizeof(double));
	if (keep == NULL) return -1;
	for (int i = 1; i <= neq; i++) keep[i] = ac[i];
	_rxC(miter) = 2;
	if (full) _rxC(blkNx) = 0;
	int ok = prja(ctx, y);
	_rxC(blkNx) = blk;
	_rxC(miter) = miter0;
	for (int i = 1; i <= neq; i++) ac[i] = keep[i];
	free(keep);
	if (!ok) return -1;
	return blk > 0 && !full ? neq - _rxC(blkZ) - blk * _rxC(blkQ) : neq;
}

/* rebuild P at the iterate (block form unless fresh); a failed LU leaves no usable
   P.  Returns the f count, -1 on a failed LU. */
static int lsodaPolishRefresh(struct lsoda_context_t * ctx, double *y, int miter0, int fresh, double hl)
{
	int f = lsodaPolishP(ctx, y, miter0, fresh);
	if (f < 0) {
		if (miter0 != 0) _rxC(ipup) = miter0;
		_rxC(polHl0) = 0.;
		return -1;
	}
	if (miter0 == 0) {
		_rxC(polHl0) = hl;
	} else {
		_rxC(jcur) = 1;
		_rxC(rc) = 1.;
		_rxC(nslp) = _rxC(nst);
	}
	return f;
}

/* rebuild P when it contracts too slowly: once, then (block P) once more in full */
static int lsodaPolishWantP(int fresh, int blkWm, int k, int kF, double rate, double tolR,
			    double dPrev, int nP)
{
	const int slow = rate > 0.2 || log(tolR / dPrev) / log(rate) > nP;
	return (!fresh && k >= 1 && slow) || (fresh == 1 && blkWm && k >= kF + 2 && slow);
}

/* 1: converged, or the next increment (measured contraction rate) is below it;
   2: stalled near roundoff with a fresh full Newton P (the floor set by f's own
   rounding, cancellation in stiff terms), counted apart; 0: continue */
static int lsodaPolishConv(double d, double tolR, double rate, int k, int miter0, int fresh,
			   int blkWm, int kF)
{
	if (d <= tolR || ((k >= 1 || miter0 != 0) && rate < 0.5 && d * rate <= 0.5 * tolR))
		return 1;
	if (fresh && !blkWm && k >= kF + 2 && rate >= 0.5 && d <= 1e3 * tolR)
		return 2;
	return 0;
}

/* After LSODA's own test passes, iterate the corrector until the last increment
   is at roundoff over all states (the step is then the exactly solved corrector
   map).  The chord matrix (or functional iteration for Adams) is reused; when it
   contracts too slowly, P is rebuilt at the iterate (block form first, then full
   when the block form still contracts slowly).  y = yh1 + el1 acor on exit. */
static void lsodaPolish(struct lsoda_context_t * ctx, double *y)
{
	const int neq = ctx->neq;
	const double tolR = 100. * ETA * vmnorm0(neq, _rxC(yh)[1], _rxC(ewt));
	/* refresh P when more iterations than its f evaluations (block form: x and
	   tail columns only; at most 6) are predicted */
	int nP = _rxC(blkNx) > 0 ? neq - _rxC(blkZ) - _rxC(blkNx) * _rxC(blkQ) : neq;
	if (nP > 6) nP = 6;
	double dPrev = 0., rate = _rxC(crate);
	int k, nf = 0, conv = 0, fresh = 0, kF = 0;
	const int miter0 = _rxC(miter);
	const double hl = _rxC(h) * _rxC(el)[1];
	/* an Adams step reuses the polish P of an earlier one as a chord while h el1
	   is close; BDF steps use LSODA's own P (which then owns wm) */
	int chord = miter0 != 0 || (_rxC(polHl0) != 0. && fabs(hl / _rxC(polHl0) - 1.) < 0.3);
	if (miter0 != 0) _rxC(polHl0) = 0.;
	/* a reused Adams chord has no rate estimate yet: decide after one */
	if (miter0 == 0 && chord) rate = 1e-12;
	for (k = 0; k < 12; k++) {
		(*ctx->function) (_rxC(tn), y + 1, _rxC(savf) + 1, ctx->data);
		_rxC(nfe)++;
		nf++;
		if (lsodaPolishWantP(fresh, _rxC(blkWm), k, kF, rate, tolR, dPrev, nP)) {
			int f = lsodaPolishRefresh(ctx, y, miter0, fresh, hl);
			if (f < 0) break;
			nf += f;
			fresh++;
			kF = k;
			chord = 1;
		}
		lsodaCorrNewtonRhs(neq, y, _rxC(h), _rxC(savf), _rxC(yh)[2], _rxC(acor));
		if (chord) {
			_rxC(miter) = 2;
			solsy(ctx, y);
			_rxC(miter) = miter0;
		}
		double d = vmnorm0(neq, y, _rxC(ewt));
		lsodaCorrNewtonY(neq, _rxC(acor), y, _rxC(yh)[1], _rxC(el)[1]);
		if (k >= 1 && dPrev > 0.) rate = d / dPrev;
		conv = lsodaPolishConv(d, tolR, rate, k, miter0, fresh, _rxC(blkWm), kF);
		if (conv) break;
		if (!(rate < 0.99)) rate = 0.99;
		if (!(rate > 1e-12)) rate = 1e-12;
		dPrev = d;
	}
	lsPolishStat(nf, conv);
}

/* m is the correction count */
int correction(struct lsoda_context_t * ctx, double *y, double pnorm, double *del, double *delp, double told, int *m)
/*
   *corflag = 0 : corrector converged,
              1 : step size to be reduced, redo prediction,
              2 : corrector cannot converge, failure flag.
*/

{
	int             i;
	double          rm, rate, dcon;
	const int neq = ctx->neq;
/*
   Up to maxcor corrector iterations are taken.  A convergence test is
   made on the r.m.s. norm of each correction, weighted by the error
   weight vector _rxC(ewt).  The sum of the corrections is accumulated in the
   vector _rxC(acor)[i].  The _rxC(yh) array is not altered in the corrector loop.
*/

	*m = 0;
	rate = 0.;
	*del = 0.;
	for (i = 1; i <= neq; i++)
		y[i] = _rxC(yh)[1][i];
	(*ctx->function) (_rxC(tn), y + 1, _rxC(savf) + 1, ctx->data);
	_rxC(nfe)++;
/*
   If indicated, the matrix P = I - _rxC(h) * _rxC(el)[1] * J is reevaluated and
   preprocessed before starting the corrector iteration.  _rxC(ipup) is set
   to 0 as an indicator that this has been done.
*/
	while (1) {
		if (*m == 0) {
			if (_rxC(ipup) > 0) {
				int ierpj = prja(ctx, y);
				_rxC(jcur) = 1;
				_rxC(ipup) = 0;
				_rxC(rc) = 1.;
				_rxC(nslp) = _rxC(nst);
				_rxC(crate) = 0.7;
				if (!ierpj) {
					return corfailure(ctx, told);
				}
			}
			for (i = 1; i <= neq; i++)
				_rxC(acor)[i] = 0.;
		}		/* end if ( *m == 0 )   */
		if (_rxC(miter) == 0) {
/*
   In case of functional iteration, update y directly from
   the result of the last function evaluation.
*/
			lsodaCorrFunctional(neq, _rxC(savf), _rxC(h), _rxC(yh)[2], _rxC(acor), y);
			*del = vmnorm0(_rxNE, y, _rxC(ewt));
			lsodaCorrFunctionalY(neq, y, _rxC(yh)[1], _rxC(el)[1], _rxC(savf), _rxC(acor));
		}
		/* end functional iteration   */
		/*
		   In the case of the chord method, compute the corrector error,
		   and solve the linear system with that as right-hand side and
		   P as coefficient matrix.
		 */
		else {
			lsodaCorrNewtonRhs(neq, y, _rxC(h), _rxC(savf), _rxC(yh)[2], _rxC(acor));
			solsy(ctx, y);
			*del = vmnorm0(_rxNE, y, _rxC(ewt));
			lsodaCorrNewtonY(neq, _rxC(acor), y, _rxC(yh)[1], _rxC(el)[1]);
		}		/* end chord method   */
/*
   Test for convergence.  If *m > 0, an estimate of the convergence
   rate constant is stored in _rxC(crate), and this is used in the test.

   We first check for a change of iterates that is the size of
   roundoff error.  If this occurs, the iteration has converged, and a
   new rate estimate is not formed.
   In all other cases, force at least two iterations to estimate a
   local Lipschitz constant estimate for Adams method.
   On convergence, form _rxC(pdest) = local maximum Lipschitz constant
   estimate.  _rxC(pdlast) is the most recent nonzero estimate.
*/
		if (*del <= 100. * pnorm * ETA)
			break;
		if (*m != 0 || _rxC(meth) != 1) {
			if (*m != 0) {
				rm = 1024.0;
				if (*del <= (1024. * *delp))
					rm = *del / *delp;
				rate = fmax(rate, rm);
				_rxC(crate) = fmax(0.2 * _rxC(crate), rm);
			}
			double conit = 0.5 / (double) (_rxC(nq) + 2);
			dcon = *del * fmin(1., 1.5 * _rxC(crate)) / (_rxC(tesco)[_rxC(nq)][2] * conit);
			if (dcon <= 1.) {
				_rxC(pdest) = fmax(_rxC(pdest), rate / fabs(_rxC(h) * _rxC(el)[1]));
				if (_rxC(pdest) != 0.)
					_rxC(pdlast) = _rxC(pdest);
				break;
			}
		}
/*
   The corrector iteration failed to converge.
   If _rxC(miter) != 0 and the Jacobian is out of date, prja is called for
   the next try.   Otherwise the _rxC(yh) array is retracted to its values
   before prediction, and _rxC(h) is reduced, if possible.  If _rxC(h) cannot be
   reduced or mxncf failures have occured, exit with corflag = 2.
*/
		(*m)++;
		if (*m == MAXCOR || (*m >= 2 && *del > 2. * *delp)) {
			if (_rxC(miter) == 0 || _rxC(jcur) == 1) {
				if (_rxC(miter) == 0 || !_rxC(blkWm))
					return corfailure(ctx, told);
				/* a fresh block P failed: retry with the full one */
				_rxC(blkFull) = 1;
			}
			_rxC(ipup) = _rxC(miter);
/*
   Restart corrector if Jacobian is recomputed.
*/
			*m = 0;
			rate = 0.;
			*del = 0.;
			for (i = 1; i <= neq; i++)
				y[i] = _rxC(yh)[1][i];
			(*ctx->function) (_rxC(tn), y + 1, _rxC(savf) + 1, ctx->data);
			_rxC(nfe)++;
		}
/*
   Iterate corrector.
*/
		else {
			*delp = *del;
			(*ctx->function) (_rxC(tn), y + 1, _rxC(savf) + 1, ctx->data);
			_rxC(nfe)++;
		}
	}			/* end while   */
	if (_rxC(polish)) {
		lsodaPolish(ctx, y);
		if (*m == 0) *m = 1;
	}
	return 0;
}				/* end correction   */
