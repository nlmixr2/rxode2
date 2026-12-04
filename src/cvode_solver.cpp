// CVODE solver implementation using vendored SUNDIALS sources (from sundialr).
// Uses CVODE for plain ODE integration (no sensitivity analysis).
// This file has NO dependency on Rcpp, R, or Stan math headers.

#include "cvode_solver.h"

extern "C" int getCvodeBandMl();
extern "C" int getCvodeBandMu();

#include <stdlib.h>
#include <math.h>
#include <cvode/cvode.h>
#include <cvode/cvode_ls.h>
#include <nvector/nvector_serial.h>
#include <sunmatrix/sunmatrix_dense.h>
#include <sunlinsol/sunlinsol_dense.h>
#include <sunmatrix/sunmatrix_band.h>
#include <sunlinsol/sunlinsol_band.h>
#include <sunlinsol/sunlinsol_spgmr.h>
#include <sunlinsol/sunlinsol_spbcgs.h>
#include <sunlinsol/sunlinsol_sptfqmr.h>

struct cvode_ctx_t {
  void           *mem;
  SUNContext      sunctx;
  N_Vector        y;
  N_Vector        atol_v;
  N_Vector        dky;    // scratch for CVodeGetDky (dense output)
  SUNMatrix       A;
  SUNLinearSolver LS;
  sunindextype    neq;
  cvode_rhs_fn_t  rhs;
  void           *rhs_data;
  double          tret;   // time at end of last CV_ONE_STEP (dense output)
  long int        mxstep; // the per-call step limit (CV_ONE_STEP calls do not count against it)
};

static int cvode_rhs_wrapper(sunrealtype t, N_Vector y, N_Vector ydot,
                               void *user_data) {
  cvode_ctx_t *ctx = (cvode_ctx_t *)user_data;
  return ctx->rhs((double)t,
                  N_VGetArrayPointer(y),
                  N_VGetArrayPointer(ydot),
                  ctx->rhs_data);
}

static void cvode_ctx_free_internals(cvode_ctx_t *ctx) {
  if (ctx->LS)     { SUNLinSolFree(ctx->LS);      ctx->LS     = NULL; }
  if (ctx->A)      { SUNMatDestroy(ctx->A);        ctx->A      = NULL; }
  if (ctx->dky)    { N_VDestroy(ctx->dky);          ctx->dky    = NULL; }
  if (ctx->atol_v) { N_VDestroy(ctx->atol_v);      ctx->atol_v = NULL; }
  if (ctx->y)      { N_VDestroy(ctx->y);            ctx->y      = NULL; }
  if (ctx->mem)    { CVodeFree(&ctx->mem);          ctx->mem    = NULL; }
  if (ctx->sunctx) { SUNContext_Free(&ctx->sunctx); ctx->sunctx = NULL; }
}

// Create and attach the linear solver (and matrix) for lin_type; band uses the
// bandwidth set by rxSolve() and is dense when that is unknown or as wide as
// the system.  Returns 0, or -1 on failure.
static int cvode_ctx_linsol(cvode_ctx_t *ctx, int lin_type) {
  switch (lin_type) {
  case 3:
    ctx->LS = SUNLinSol_SPGMR(ctx->y, SUN_PREC_NONE, 0, ctx->sunctx);
    break;
  case 4:
    ctx->LS = SUNLinSol_SPBCGS(ctx->y, SUN_PREC_NONE, 0, ctx->sunctx);
    break;
  case 5:
    ctx->LS = SUNLinSol_SPTFQMR(ctx->y, SUN_PREC_NONE, 0, ctx->sunctx);
    break;
  case 2: {
    /* band when rxSolve() set the bandwidth, otherwise dense */
    sunindextype ml = getCvodeBandMl(), mu = getCvodeBandMu();
    if (ml >= 0 && mu >= 0 && ml + mu < ctx->neq - 1) {
      ctx->A  = SUNBandMatrix(ctx->neq, mu, ml, ctx->sunctx);
      if (!ctx->A) return -1;
      ctx->LS = SUNLinSol_Band(ctx->y, ctx->A, ctx->sunctx);
      break;
    }
  }
    /* fall through */
  default: /* 1: dense */
    ctx->A  = SUNDenseMatrix(ctx->neq, ctx->neq, ctx->sunctx);
    if (!ctx->A) return -1;
    ctx->LS = SUNLinSol_Dense(ctx->y, ctx->A, ctx->sunctx);
    break;
  }
  if (!ctx->LS) return -1;
  return CVodeSetLinearSolver(ctx->mem, ctx->LS, ctx->A) < 0 ? -1 : 0;
}

extern "C"
cvode_ctx_t *cvode_ctx_create(int neq, double *yp, double *atol, double rtol,
                               double t0, double hmin, double hmax, int mxstep,
                               cvode_rhs_fn_t rhs, void *rhs_data, int lin_type) {
  cvode_ctx_t *ctx = (cvode_ctx_t *)calloc(1, sizeof(cvode_ctx_t));
  if (!ctx) return NULL;

  ctx->rhs      = rhs;
  ctx->rhs_data = rhs_data;
  ctx->neq      = (sunindextype)neq;

  // SUNComm is int (non-MPI serial build); pass 0 not NULL to avoid -Wconversion-null
  if (SUNContext_Create(0, &ctx->sunctx) != 0) {
    free(ctx); return NULL;
  }

  ctx->y = N_VMake_Serial(ctx->neq, yp, ctx->sunctx);
  if (!ctx->y) { cvode_ctx_free_internals(ctx); free(ctx); return NULL; }

  ctx->mem = CVodeCreate(CV_BDF, ctx->sunctx);
  if (!ctx->mem) { cvode_ctx_free_internals(ctx); free(ctx); return NULL; }

  if (CVodeInit(ctx->mem, cvode_rhs_wrapper, (sunrealtype)t0, ctx->y) < 0) {
    cvode_ctx_free_internals(ctx); free(ctx); return NULL;
  }

  // Use ctx as user_data so cvode_rhs_wrapper can reach rhs and rhs_data.
  if (CVodeSetUserData(ctx->mem, (void *)ctx) < 0) {
    cvode_ctx_free_internals(ctx); free(ctx); return NULL;
  }

  ctx->atol_v = N_VNew_Serial(ctx->neq, ctx->sunctx);
  if (!ctx->atol_v) { cvode_ctx_free_internals(ctx); free(ctx); return NULL; }
  {
    double *av = N_VGetArrayPointer(ctx->atol_v);
    for (sunindextype k = 0; k < ctx->neq; k++) av[k] = atol[k];
  }

  if (CVodeSVtolerances(ctx->mem, (sunrealtype)rtol, ctx->atol_v) < 0) {
    cvode_ctx_free_internals(ctx); free(ctx); return NULL;
  }

  ctx->dky = N_VNew_Serial(ctx->neq, ctx->sunctx);
  if (!ctx->dky) { cvode_ctx_free_internals(ctx); free(ctx); return NULL; }

  ctx->tret = t0;

  if (hmin > 0.0) CVodeSetMinStep(ctx->mem, (sunrealtype)hmin);
  if (hmax > 0.0) CVodeSetMaxStep(ctx->mem, (sunrealtype)hmax);
  ctx->mxstep = (long int)(mxstep > 0 ? mxstep : 5000);
  CVodeSetMaxNumSteps(ctx->mem, ctx->mxstep);

  if (cvode_ctx_linsol(ctx, lin_type) < 0) {
    cvode_ctx_free_internals(ctx); free(ctx); return NULL;
  }

  return ctx;
}

extern "C"
void cvode_ctx_destroy(cvode_ctx_t *ctx) {
  if (!ctx) return;
  cvode_ctx_free_internals(ctx);
  free(ctx);
}

// Restarts allowed in one integration after a failed error or convergence
// test, each only from past the point the previous one started from.
#define CVODE_MAX_RESTARTS 10

// CVode(CV_NORMAL) to tout.  A long carried BDF run in a stiff stretch can fail
// its error test repeatedly at high order (step size collapsing) where a fresh
// order-1 start goes on, so on CV_ERR_FAILURE or CV_CONV_FAILURE re-initialise
// from the last accepted state y(tn), which CVode left in ctx->y, and continue.
// The stop time is kept across the re-initialisation.
bool rkContRecOn(void);                       // the continuous adjoint's history hooks (contadj.inc)
void rkContAcc(double t, const double *y);
// CVode(CV_NORMAL) to tout; recording the history, one step at a time with the last one interpolated to tout
static int cvode_go(cvode_ctx_t *ctx, double tout, sunrealtype *tret) {
  if (!rkContRecOn()) return CVode(ctx->mem, (sunrealtype)tout, ctx->y, tret, CV_NORMAL);
  int ret;
  // a carried context (no restart) may already have stepped past tout: interpolate in its last step
  sunrealtype tcur;
  if (CVodeGetCurrentTime(ctx->mem, &tcur) == CV_SUCCESS && tcur > (sunrealtype)tout) {
    if (CVodeGetDky(ctx->mem, (sunrealtype)tout, 0, ctx->y) == CV_SUCCESS) {
      *tret = (sunrealtype)tout;
      rkContAcc((double)*tret, N_VGetArrayPointer(ctx->y));
      return CV_SUCCESS;
    }
  }
  for (long int nst = 0;; ++nst) {
    if (nst >= ctx->mxstep) { ret = CV_TOO_MUCH_WORK; break; }   // the plain call's mxstep limit
    ret = CVode(ctx->mem, (sunrealtype)tout, ctx->y, tret, CV_ONE_STEP);
    if (ret < 0) break;
    if (*tret >= tout) {
      if (*tret > tout && CVodeGetDky(ctx->mem, (sunrealtype)tout, 0, ctx->y) < 0) { ret = CV_ILL_INPUT; break; }
      *tret = (sunrealtype)tout;
    }
    rkContAcc((double)*tret, N_VGetArrayPointer(ctx->y));
    if (*tret >= tout) break;
  }
  return ret;
}
static int cvode_ctx_run(cvode_ctx_t *ctx, double tout, sunrealtype *tret) {
  int ret = cvode_go(ctx, tout, tret);
  sunrealtype tlast = -INFINITY;
  for (int nr = 0; nr < CVODE_MAX_RESTARTS &&
         (ret == CV_ERR_FAILURE || ret == CV_CONV_FAILURE) && *tret > tlast; nr++) {
    tlast = *tret;
    if (CVodeReInit(ctx->mem, *tret, ctx->y) < 0) break;
    ret = cvode_go(ctx, tout, tret);
  }
  return ret;
}

extern "C"
int cvode_ctx_integrate(cvode_ctx_t *ctx, double *yp, double t0, double tout) {
  N_VSetArrayPointer(yp, ctx->y);
  if (CVodeReInit(ctx->mem, (sunrealtype)t0, ctx->y) < 0) return -1;
  // a stop time left by cvode_ctx_integrate_stop() must not cut this one short
  CVodeClearStopTime(ctx->mem);
  sunrealtype tret;
  int ret = cvode_ctx_run(ctx, tout, &tret);
  ctx->tret = (double)tret;
  return (ret >= 0) ? 1 : -1;
}

extern "C"
int cvode_ctx_integrate_stop(cvode_ctx_t *ctx, double *yp, double t0, double tout,
                             double tstop, int restart) {
  N_VSetArrayPointer(yp, ctx->y);
  if (restart && CVodeReInit(ctx->mem, (sunrealtype)t0, ctx->y) < 0) return -1;
  if (tstop < tout) tstop = tout;
  if (CVodeSetStopTime(ctx->mem, (sunrealtype)tstop) < 0) return -1;
  sunrealtype tret;
  int ret = cvode_ctx_run(ctx, tout, &tret);
  ctx->tret = (double)tret;
  // yp holds y(tout) only if CVODE returned at tout, or at a stop time within
  // roundoff of it (an infusion end computed as start + amt/rate)
  if (ret < 0 || fabs((double)tret - tout) > 1e-12 * fmax(fabs(tout), 1.0)) return -1;
  return 1;
}

extern "C"
void cvode_ctx_dense_reinit(cvode_ctx_t *ctx, double *yp, double t0) {
  N_VSetArrayPointer(yp, ctx->y);
  CVodeReInit(ctx->mem, (sunrealtype)t0, ctx->y);
  CVodeClearStopTime(ctx->mem);
  ctx->tret = t0;
}

extern "C"
double cvode_ctx_dense_current_time(const cvode_ctx_t *ctx) {
  return ctx->tret;
}

extern "C"
int cvode_ctx_dense_do_step(cvode_ctx_t *ctx, double *yp, double tout_dir) {
  N_VSetArrayPointer(yp, ctx->y);
  sunrealtype tret;
  int ret = CVode(ctx->mem, (sunrealtype)tout_dir, ctx->y, &tret, CV_ONE_STEP);
  if (ret < 0) return -1;
  ctx->tret = (double)tret;
  return 1;
}

extern "C"
int cvode_ctx_dense_calc_state(cvode_ctx_t *ctx, double t, double *yp) {
  if (CVodeGetDky(ctx->mem, (sunrealtype)t, 0, ctx->dky) < 0) return -1;
  double *d = N_VGetArrayPointer(ctx->dky);
  for (sunindextype i = 0; i < ctx->neq; i++) yp[i] = d[i];
  return 1;
}

extern "C"
int cvode_ctx_set_stop_time(cvode_ctx_t *ctx, double tstop) {
  return (CVodeSetStopTime(ctx->mem, (sunrealtype)tstop) < 0) ? -1 : 1;
}

extern "C"
int cvode_ctx_set_max_step(cvode_ctx_t *ctx, double hmax) {
  return (CVodeSetMaxStep(ctx->mem, (sunrealtype)(hmax > 0.0 ? hmax : 0.0)) < 0) ? -1 : 1;
}

extern "C"
int cvode_ctx_last_step(cvode_ctx_t *ctx, double *tn, double *h) {
  sunrealtype t, hu;
  if (CVodeGetCurrentTime(ctx->mem, &t) < 0) return -1;
  if (CVodeGetLastStep(ctx->mem, &hu) < 0) return -1;
  *tn = (double)t;
  *h  = (double)hu;
  return 1;
}

extern "C"
int cvode_ctx_restart(cvode_ctx_t *ctx) {
  sunrealtype tn, hu;
  if (CVodeGetCurrentTime(ctx->mem, &tn) < 0) return -1;
  if (CVodeGetLastStep(ctx->mem, &hu) < 0) return -1;
  // with no step accepted since the last (re)initialisation the step size may
  // still be zero, so CVodeGetDky would give NaN; ctx->y then still holds y(tn)
  if (hu != 0.0) {
    if (CVodeGetDky(ctx->mem, tn, 0, ctx->dky) < 0) return -1;
    N_VScale(1.0, ctx->dky, ctx->y);
  }
  if (CVodeReInit(ctx->mem, tn, ctx->y) < 0) return -1;
  ctx->tret = (double)tn;
  return 1;
}
