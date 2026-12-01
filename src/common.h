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
	/* delay() history: called after every accepted step, like adjPush; set
	   per subject in ind_liblsoda0 (NULL = off). */
	void (*stepPush)(struct lsoda_context_t *ctx);
	/* liblsodaadj (lsoda_adjoint.cpp): adjRestart after the >= 3 error-failure
	   restart (yh[2] = h f(y)); adjForce replays a recorded schedule (where 0
	   before an attempt, 1 after acceptance, 2 asks whether to accept).  polish:
	   corrector to roundoff (.rxLsodaAdjOpt); nErr: states the error norms cover
	   (0 = all). */
	void (*adjRestart)(struct lsoda_context_t *ctx);
	int (*adjForce)(struct lsoda_context_t *ctx, int where);
	int      polish, nErr;
	double   polHl0;  /* h el1 of the polish P kept in wm for Adams steps (0 none) */
	/* polish block mode (blkNx > 0): y = (x, S_1..S_blkQ, tail, blkZ zero-derivative
	   states), S_k' = J_x S_k + f_pk.  P keeps the diagonal blocks: one LU of
	   I - h el1 J_x (wm[1..nx][1..nx]) for x and every S_k, the tail's LU in
	   wm[lead+i][1..nt], identity on the zero states.  blkWm: wm holds this form;
	   blkFull: the next prja is full (a fresh block P failed LSODA's corrector). */
	int      blkNx, blkQ, blkZ, blkWm, blkFull;
	int      retYh;    /* the last return of lsoda(): 1 y = yh[1] (at tn / tcrit), 0 intdy at tout */
	double **yh, **wm, *ewt, *savf, *acor;
	int     *ipvt;
	void * memory;

	/* static variables for lsoda() */

	double   h, hu, rc, tn;
	double   tsw, pdnorm;

	/* no static variable for prja(), solsy() */
	/* static variables for stoda() */

	double   crate, el[14];
#ifdef CFODE_STATIC
	double (*elco)[14], (*tesco)[4];
#else
	double elco[13][14], tesco[13][4];
#endif
	double hold, rmax;
	double   pdest, pdlast;

	/* static variables for various vectors and the Jacobian. */

	int      ialth, ipup, nslp;
	int      icount, irflag;
	int      imxer;
	int      illin, nhnil, nslast,
					jcur, meth, mused, nq, nst,
					ncf, nfe, nje, nqu, miter;
};
#define _rxC(x) (ctx->common->x)
/* states the error / step-control norms cover */
#define _rxNE (_rxC(nErr) > 0 && _rxC(nErr) < ctx->neq ? _rxC(nErr) : ctx->neq)
