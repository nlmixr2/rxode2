#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define max( a , b )  ( (a) > (b) ? (a) : (b) )
#define min( a , b )  ( (a) < (b) ? (a) : (b) )

#define ETA 2.2204460492503131e-16
#define SQRTETA 1.4901161193847656e-08
#define CCMAX  0.3
#define MAXCOR 3
#define MSBP 20
#define MXNCF 10
#define RATIO 5.0

extern double   sm1[13];
/* newly added static variables */

#include "rxLsodaLay.h"

struct lsoda_common_t {
	int      id; /* rxode2 subject id; set per solve in ind_liblsoda0. Placed before
	                `memory` so lsoda_reset's memset (which starts after `memory`)
	                leaves it untouched between subjects sharing a pooled ctx. */
	/* Discrete-adjoint recording hooks (method="liblsodaadj").  NULL = off (the
	   normal solve).  adjInit is called once at the state==1 initialisation (yh
	   loaded: yh[1]=y0, yh[2]=h0*f(y0)); adjPush is called after every ACCEPTED
	   step (kflag==0).  Placed before `memory` so lsoda_reset preserves them; set
	   unconditionally per-subject in ind_liblsoda0 so a pooled ctx never leaks a
	   stale hook onto a following non-adjoint subject. */
	void (*adjInit)(struct lsoda_context_t *ctx);
	void (*adjPush)(struct lsoda_context_t *ctx);
	/* the corrector as executed: adjIter at every function evaluation of a corrector pass (m = 0: a new
	   corrector, y the predicted state; m > 0: iterate m), adjPrja before P is rebuilt at y */
	void (*adjIter)(struct lsoda_context_t *ctx, const double *y, int m);
	void (*adjPrja)(struct lsoda_context_t *ctx, const double *y);
	/* delay() history: called after every accepted step, like adjPush; set
	   per subject in ind_liblsoda0 (NULL = off). */
	void (*stepPush)(struct lsoda_context_t *ctx);
	/* the discrete adjoint's recording state, handed to its hooks (a thread_local read per hook call is a __tls_get_addr
	   call from a dlopen'd library); set with the hooks per subject in ind_liblsoda0 */
	void *adjUser;
	double **yh, **wm, *ewt, *savf, *acor;
	int     *ipvt;
#ifdef CFODE_STATIC
	/* the integrator coefficients are the precomputed tables (cfode_static.c), so
	   these point at shared constants rather than holding 13x14 and 13x4 arrays
	   recomputed per context.  Placed before `memory` so lsoda_reset's memset
	   does not NULL them: it clears arrays harmlessly, but a cleared pointer
	   would be dereferenced by any path that reads a coefficient before stoda's
	   jstart == 0 calls cfode again. */
	double (*elco)[14], (*tesco)[4];
#endif
	void * memory;

	/* static variables for lsoda() */

	double   h, hu, rc, tn;
	double   hfree; /* the step before it was last cut to end at tcrit */
	double   tsw, pdnorm;

	/* no static variable for prja(), solsy() */
	/* static variables for stoda() */

	double   crate, el[14];
#ifndef CFODE_STATIC
	double elco[13][14], tesco[13][4];
#endif
	double hold, rmax;
	double   pdest, pdlast;

	/* static variables for various vectors and the Jacobian. */

	int      ialth, ipup, nslp;
	int      icount, irflag;
	int      stiff; /* the method switch has found this problem stiff (read by opt->stiffRestart) */
	int      imxer;
	int      illin, nhnil, nslast,
					jcur, meth, mused, nq, nst,
					ncf, nfe, nje, nqu, miter;
	int      blkn; /* n of the block solve in use (0: dense), set by prja */
	int      tri; /* n of the block triangular solve in use (0: dense), set by prja */
	rxLsodaLay blk; /* the layout of that block solve (a copy), set by prja */
};
#define _rxC(x) (ctx->common->x)
