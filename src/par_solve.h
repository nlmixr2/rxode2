// -*- mode: c++; c-basic-offset: 2; tab-width: 2; indent-tabs-mode: nil; -*-
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#ifndef __PAR_SOLVE_H___
#define __PAR_SOLVE_H___

#define isSameTimeOp(xout, xp) (op->stiff == 0 ? isSameTimeDop(xout, xp) : isSameTime(xout, xp))
#ifndef min2
#define min2( a , b )  ( (a) < (b) ? (a) : (b) )
#endif

#if defined(__cplusplus)

extern "C" {
#endif

#include "../inst/include/rxode2.h"
#include "rxThreadData.h"
#include "rxode2lincmtLink.h"
#include "solveDiag.h"
#include "rxDrawTape.h"

void _update_par_ptr(double t, unsigned int id, rx_solve *rx, int idx);
// rxSolve(resetCancelsPending=) (rxData.cpp)
extern int resetCancelsPending_global;

void par_rkf78(rx_solve *rx);
// Marks the start of a u_inis() initialization pass (rxthreefry.cpp)
extern "C" void rxEtaPreIniStart(void);
extern "C" void ind_rkf78(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
void par_trapz(rx_solve *rx);
extern "C" void ind_trapz(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void trapz_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_ssp3(rx_solve *rx);
extern "C" void ind_ssp3(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void ssp3_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_rkf32(rx_solve *rx);
extern "C" void ind_rkf32(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void rkf32_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_rk43(rx_solve *rx);
extern "C" void ind_rk43(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void rk43_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_dop54(rx_solve *rx);
extern "C" void ind_dop54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void dop54_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_vern65(rx_solve *rx);
extern "C" void ind_vern65(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void vern65_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_vern76(rx_solve *rx);
extern "C" void ind_vern76(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void vern76_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_dop87(rx_solve *rx);
extern "C" void ind_dop87(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void dop87_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_vern98(rx_solve *rx);
extern "C" void ind_vern98(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void vern98_solveWith1Pt(int *neq, double *yp, double *xp, double xout, int *istate, rx_solving_options *op, rx_solving_options_ind *ind);
void par_rk4(rx_solve *rx);
extern "C" void ind_rk4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
void par_rk4s(rx_solve *rx);
extern "C" void ind_rk4s(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_cvodesadj(rx_solve *rx);
extern "C" void ind_cvodesadj(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_liblsodaadj(rx_solve *rx);
extern "C" void ind_liblsodaadj(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt, t_update_inis u_inis);
extern "C" void par_ab_adj(rx_solve *rx);
extern "C" void ind_ab_adj(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
void par_ck54(rx_solve *rx);
extern "C" void ind_ck54(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
void par_ab(rx_solve *rx);
extern "C" void ind_ab(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);
void par_abm(rx_solve *rx);
extern "C" void ind_abm(rx_solve *rx, int solveid,
                        t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_dop5(rx_solve *rx);

extern "C" void ind_dop5(rx_solve *rx, int solveid,
                         t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_bs(rx_solve *rx);

extern "C" void ind_bs(rx_solve *rx, int solveid,
                         t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_ros4(rx_solve *rx);
extern "C" void ind_ros4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_dros4(rx_solve *rx);
extern "C" void ind_dros4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_iem(rx_solve *rx);
extern "C" void ind_iem(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_sem(rx_solve *rx);
extern "C" void ind_sem(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_sb3a(rx_solve *rx);
extern "C" void ind_sb3a(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_sb3am4(rx_solve *rx);
extern "C" void ind_sb3am4(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_vv(rx_solve *rx);
extern "C" void ind_vv(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_mm(rx_solve *rx);
extern "C" void ind_mm(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_em(rx_solve *rx);
extern "C" void ind_em(rx_solve *rx, int solveid, t_dydt c_dydt, t_update_inis u_inis);

extern "C" void par_cvode(rx_solve *rx);
extern "C" void ind_cvode(rx_solve *rx, int solveid, t_update_inis u_inis);
extern "C" void cvode_solveWith1Pt(int *neq, double *yp, double *xp_ptr, double xout,
                                    int *istate, rx_solving_options *op,
                                    rx_solving_options_ind *ind, void *ctx_ptr);

	void sortInd(rx_solving_options_ind *ind);

  void _setIndPointersByThread(rx_solving_options_ind *ind);

  extern double maxAtolRtolFactor;

  // A tolerance of one subject: the solve's `base` times the subject's sticky
  // tolerance factor, loosened no further than maxAtolRtolFactor.  A base
  // already past that cap stays: a factor of 1 gives the base, and a held
  // ssAtol stays Inf.  Every solver reads tolerances this way (iniSubject()
  // makes ind->atol2 ... with it), so a retry after a loosened tolerance
  // changes the solve.
  static inline double rxIndTol(const rx_solving_options_ind *ind, double base) {
    return min2(base * ind->tolFactor, max2(maxAtolRtolFactor, base));
  }

  // The subject's evaluated linCmt() initial amounts (cmt(0) may depend on
  // its parameters and covariates), from a state x right after u_inis() and
  // before any dose: rxode2lincmt's per-origin decomposition keeps them out of
  // the doses (ind->linCmtIni).
  static inline void linCmtIniSet(rx_solving_options_ind *ind,
                                  rx_solving_options *op, const double *x) {
    if (op->numLin <= 0) return;
    for (int j = 0; j < RX_LINCMT_ORIGIN_MAX; ++j) {
      ind->linCmtIni[j] = (j < op->numLin && x != NULL) ? x[op->linOffset + j] : 0.0;
    }
  }

  // Forget every dose the per-origin decomposition of the linCmt() amounts
  // has attributed (linCmtB which1 = -9/-10, src/linCmt.cpp), so the next
  // advance starts from a system nothing has been given yet.  Both callers
  // mean exactly that: a fresh subject, and an EVID 3 reset, which
  // re-establishes the compartments from cmt(0) -- initial conditions, not a
  // dose, and so not something a delay moves.  Clearing `seeded` is what
  // tells that first advance to subtract the initial amounts
  // (ind->linCmtIni) rather than book them as a phantom dose.
  // The subject's solve starts: its subject-level values are recomputed on the
// model's first call (#1726).
extern "C" void rxSubjConstClear(rx_solving_options_ind *ind);
static inline void rxSubjConstReset(rx_solving_options_ind *ind) {
  rxSubjConstClear(ind);
}

static inline void linCmtOriginReset(rx_solving_options_ind *ind) {
    memset(ind->linCmtOrigin, 0, sizeof(ind->linCmtOrigin));
    memset(ind->linCmtOriginOut, 0, sizeof(ind->linCmtOriginOut));
    ind->linCmtOriginSeeded = 0;
    ind->linCmtOriginOutSeeded = 0;
    ind->linCmtOriginIdx = -1;
    ind->linCmtOriginSS = 0;
  }

  // newind during the solve (its dose functions and evid_() pushes included), as the output table has it
  static inline int rxNewindFirst(rx_solving_options_ind *ind) {
    return rxNewindAt(ind, 0);
  }
  // The same, for the order an mtime() requeue of slot 0 re-sorts into at the
  // top of the next iteration (reSortMainTimeline(); mtime records take their
  // new ind->mtime time there): does the evid 9 start record come first?
  static inline int rxNewindFirstResort(rx_solving_options_ind *ind) {
    int e9 = -1;
    for (int j = 0; j < ind->n_all_times; ++j) {
      if (getEvid(ind, ind->ix[j]) == 9) { e9 = ind->ix[j]; break; }
    }
    if (e9 < 0) return 1;
    double t9 = ind->timeThread[e9];
    for (int j = 0; j < ind->n_all_times; ++j) {
      int raw = ind->ix[j], ev = getEvid(ind, raw);
      if (raw == e9) continue;
      double tj = (ev >= 10 && ev <= 99) ? ind->mtime[ev - 10] : ind->timeThread[raw];
      if (tj < t9 || (tj == t9 && (ev == 3 || ev > 9))) return 1;
    }
    return 2;
  }
  // newind for the record after slot i; an mtime() requeue of slot 0 (i == -1)
  // runs slot 0 again.
  static inline void rxNewindAfterRecord(rx_solving_options_ind *ind, int i) {
    if (i < 0) ind->_newind = rxNewindFirstResort(ind);
    else ind->_newind = rxNewindAt(ind, i + 1);
  }
  // Is record `r` a dose whose record comes before the reset record `reset`?
  // (rxSolve(resetCancelsPending=TRUE), see cancelPendingPriorDoses())
  static inline int isPriorDoseRecord(rx_solving_options_ind *ind, int r,
                                      int reset, double tReset) {
    if (r < 0 || !isDose(getEvid(ind, r))) return 0;
    double tRec = getAllTimes(ind, r);
    return tRec < tReset || (tRec == tReset && r < reset);
  }
  // Ignore dose record `r` at the reset at ix position `pos`, with its
  // infusion's stop.
  static inline void ignoreDoseAtReset(rx_solving_options_ind *ind, rx_solve *rx,
                                       rx_solving_options *op, int r, int pos,
                                       int neq) {
    int l = getDoseNumberFromIndexAny(ind, r);
    if (l < 0) return;
    int wh, cmt, wh100, whI, wh0;
    getWh(getEvid(ind, r), &wh, &cmt, &wh100, &whI, &wh0);
    if (isInfusionStartRecord(wh0, whI) && cmt >= 0 && cmt < neq) {
      int e = getInfusionStopDoseNumber(ind, rx, op, r, cmt, whI);
      if (e >= 0) ignoreStopAfter(ind, pos, e);
    }
    pushIgnoredDose(l, ind);
  }
  // Was dose record `r` (a raw index) cancelled (put on the ignored list)?
  static inline int isIgnoredDoseRecord(rx_solving_options_ind *ind, int r) {
    int l = getDoseNumberFromIndexAny(ind, r);
    if (l < 0) return 0;
    for (int q = 0; q < ind->ignoredDosesN[0]; ++q) {
      if (ind->ignoredDoses[q] == l) return 1;
    }
    return 0;
  }
  // tend(): the largest record time of the subject as given.  Modeled
  // infusion stops (moved in place by updateDur()), mtime records (placed
  // by the model) and the hidden evid 9 start record are skipped.
  // Drop a deferred non-dosed dtau jump (event sensitivities); the buffer stays
  // zeroed when idle (the flush in preSolve re-zeros it after each use)
  static inline void esPendingClear(rx_solving_options_ind *ind, rx_solving_options *op) {
    ind->esHasPending = 0;
    ind->esPendingTau = NA_REAL;
    if (ind->esPendingJump != NULL) {
      memset(ind->esPendingJump, 0, rxEffNeq(ind, op)*sizeof(double));
    }
  }
  static inline void iniSubjectTend(rx_solving_options_ind *ind) {
    double tend = NA_REAL;
    for (int i = 0; i < ind->n_all_times_orig; ++i) {
      int evid = ind->evid[i];
      if (evid == 9 || (evid >= 10 && evid <= 99)) continue;
      if (evid >= 100) {
        int wh, cmt, wh100, whI, wh0;
        getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
        if (whI == EVIDF_MODEL_DUR_OFF || whI == EVIDF_MODEL_RATE_OFF) continue;
      }
      double t = ind->all_times[i];
      if (ISNAN(t)) continue;
      if (ISNAN(tend) || t > tend) tend = t;
    }
    ind->tend = tend;
  }
  // Final dose-tracking reset and sort of iniSubject()
  static inline void iniSubjectFinish(int inLhs, int ncmt,
                                      rx_solving_options_ind *ind,
                                      rx_solving_options *op) {
		ind->_newind = 1;
		ind->dosenum = 0;
		ind->tlast = NA_REAL;
		ind->tfirst = NA_REAL;
		ind->curDose = NA_REAL;
		if (inLhs == 0 || (inLhs == 1 && op->neq==0)) {
			ind->solved = -1;
		}
    if (inLhs == 0 || op->neq == 0) {
      // Sort for solving (inLhs==0), or for LHS-only models (neq==0) where no
      // ODE solver ran.  When inLhs==1 and neq>0 the ODE solve loop already ran
      // sortInd and may have re-sorted for state-dep lag; preserve that order so
      // getSolve(i) positions in rxode2_df agree with the solve loop.
      sortInd(ind);
      if (inLhs == 0) ind->_newind = rxNewindFirst(ind);
      // Note: op->badSolve is NOT checked here -- it is a shared global flag.
      // In parallel mode another thread's failed solve would prevent THIS
      // individual from initializing.  Bad-solve state is handled per-individual
      // via localBadSolve / *rc in the caller.
    }
    ind->mainSorted = 1;
		ind->ixds=ind->idx=0;
    if (ncmt) ind->pendingDosesN[0] = 0;
  }

// Every solve of a subject starts here, whatever its method: its number (rxode2IndSolveNo(), never 0)
static inline void rxSubjectSolveStart(int solveid, rx_solving_options_ind *ind) {
  rxSolveDiagClear(solveid);
  if (++ind->solveNo == 0) ind->solveNo = 1;
}

// the dosing-modifier table of the model ind_solve_peer() solves on this thread (par_solve.cpp), else NULL
extern thread_local rx_fn_pointers *rxPeerFnsTls;

	// The calculated variables before the first record of a subject
	static inline void rxLhsIni(rx_solving_options_ind *ind, rx_solving_options *op) {
		for (int j = op->nlhs; j--;) {
			// the default of a string is its first level
			ind->lhs[j] = (op->lhs_str[j] == 1) ? 1.0 : NA_REAL;
		}
	}


  // Records, for the adjoint, the covariates the call of u_inis() just above read
  // (reset: the next set; else the first of a new solve).  par_solve.cpp
  void rxAdjIniKeep(rx_solving_options_ind *ind, rx_solving_options *op, bool reset);

  // delay()'s pre-history after reset delayIniK (rxode2#2821): the n states y it
  // starts from become the ones in use (NULL: they stay as they are).  In data where a reset restarts time
  // each reset's are kept, with its delaySsT, for the passes after the solve.
  static inline void rxDelayIniStore(rx_solve *rx, rx_solving_options_ind *ind, const double *y, int n) {
    int k = (rx->maxShift != 0.0) ? ind->delayIniK + 1 : 0;
    int need = n + k * (n + 1);
    if (ind->delayIniCap < need) {
      double *_p = (double*)realloc(ind->delayIni, need * sizeof(double));
      if (_p == NULL) {
        ind->delayIniN = 0;
        return;
      }
      ind->delayIni = _p;
      ind->delayIniCap = need;
    }
    if (y != NULL) memcpy(ind->delayIni, y, n * sizeof(double));
    ind->delayIniN = n;
    if (k == 0) return;
    double *slot = ind->delayIni + n + (size_t)(k - 1) * (n + 1);
    memcpy(slot, ind->delayIni, n * sizeof(double));
    slot[n] = ind->delaySsT;
  }
  static inline double *rxDelayIniSlot(rx_solve *rx, rx_solving_options_ind *ind) {
    int n = ind->delayIniN, k = ind->delayIniK;
    if (rx->maxShift == 0.0 || n <= 0 || ind->delayIniCap < n + (k + 1) * (n + 1)) return NULL;
    return ind->delayIni + n + (size_t)k * (n + 1);
  }
  static inline void rxDelayIniLoad(rx_solve *rx, rx_solving_options_ind *ind) {
    double *slot = rxDelayIniSlot(rx, ind);
    if (slot == NULL) return;
    memcpy(ind->delayIni, slot, ind->delayIniN * sizeof(double));
    ind->delaySsT = slot[ind->delayIniN];
  }
  static inline void rxDelaySsTSet(rx_solve *rx, rx_solving_options_ind *ind, double t) {
    ind->delaySsT = t;
    double *slot = rxDelayIniSlot(rx, ind);
    if (slot != NULL) slot[ind->delayIniN] = t;
  }

	static inline int iniSubject(int solveid, int inLhs, rx_solving_options_ind *ind, rx_solving_options *op, rx_solve *rx,
															 t_update_inis u_inis) {
		ind->_rxFlag=1;
    // a new solve of this subject: drop diagnostics left by an earlier failure
    if (inLhs == 0) rxSubjectSolveStart(solveid, ind);
    ind->fns = rxPeerFnsTls != NULL ? rxPeerFnsTls : &(rx->fns);
    ind->op = op;
    ind->rx = rx;
    ind->linSS=0;
    ind->linSScmt=0;
    ind->linSSvar=0.0;
    ind->linSStau=0.0;
    ind->linSSbolusCmt=0;
    ind->linCmtAlast = NULL;
    ind->ssTime = NA_REAL;
    // before u_inis() and mtime(), which may read tend(); the output pass
    // keeps the solve pass's value (tte re-times records in place)
    if (inLhs == 0 || op->neq == 0 || ISNAN(ind->tend)) iniSubjectTend(ind);
    _setIndPointersByThread(ind);
    if (_esOn()) _esSSClear(0); // no armed ss dose of the last subject
    // This individual's sticky tolerance factor, applied to the thread-local
    // tolerance arrays.  Derived from the solve's base tolerances
    // (op->atol2 ...) rather than from what the arrays hold: they belong to
    // the THREAD, so they still carry the previous subject's loosening, and
    // scaling those would give this subject a tolerance that depends on what
    // ran before it.
    if (ind->atol2 != NULL && op->atol2 != NULL) {
      for (int _i = op->neq; _i--;) {
        ind->atol2[_i]  = rxIndTol(ind, op->atol2[_i]);
        ind->rtol2[_i]  = rxIndTol(ind, op->rtol2[_i]);
        ind->ssAtol[_i] = rxIndTol(ind, op->ssAtol[_i]);
        ind->ssRtol[_i] = rxIndTol(ind, op->ssRtol[_i]);
      }
    }
		for (int i=rxLlikSaveSize*op->nLlik; i--;) {
			ind->llikSave[i] = 0.0;
		}
		ind->ixds = ind->idx = ind->_update_par_ptr_in = 0; // reset dosing
    ind->covSeen = ind->covSame = 0; // constant-covariate scan
    ind->covSetRd = NULL;
    ind->nPushedExtra = 0; // reset per-solve evid_() push counter
    // Reset n_all_times to the original event-table size for the ODE solve
    // pass.  _rxPushDose() grows n_all_times during the solve; the LHS output
    // pass (inLhs==1) must see the grown count so that pushed events that
    // interleave with original observations are not silently dropped.
    if (inLhs == 0) {
      // and the pushed doses of the solve before leave idose with them
      if (ind->n_all_times > ind->n_all_times_orig) {
        int _k = 0;
        for (int _j = 0; _j < ind->ndoses; ++_j) {
          if (ind->idose[_j] < ind->n_all_times_orig) ind->idose[_k++] = ind->idose[_j];
        }
        ind->ndoses = _k;
      }
      ind->n_all_times = ind->n_all_times_orig;
    }
		ind->id=solveid;
    // In-model draws are kept from the solve pass to the output pass; a solve
    // (or an output pass with no solve before it) starts a fresh tape.
    if (inLhs == 0 || op->neq == 0) rxDrawTapeReset(ind);
    else rxDrawKeyClear(ind);
    // A solve's failure marks are its own: nothing else clears them between two
    // solves of one subject (nlmixr2est solves a subject again on the same ind)
    if (inLhs == 0 && ind->rc != NULL) {
      ind->rc[0] = 0;
      ind->err = 0;
      ind->errExt = 0;
    }
    // AutoSwitch state is per subject solve.  It lives here rather than in
    // setupRxInd() because op (and therefore the autoSwitch* controls) is only
    // known at solve time, and because ind structs are reused across the
    // solveids of a simulation.  inLhs==1 is the output pass, after the solve.
    if (inLhs == 0) {
      ind->autoMethod = (op->autoSwitchStiffFirst != 0) ? 1 : 0;
      ind->autoCount = 0;
      ind->autoLastSwitchIntervals = 0;
      ind->autoStiffHlamb = 0.0;
      ind->autoStiffIasti = 0;
      ind->autoStiffNonsti = 0;
      ind->autoStiffNaccpt = 0;
      ind->autoBackoff = 0;
    }
		ind->cacheME=0;
		ind->curShift=0.0;
    ind->delaySegT = R_NegInf;
    ind->delaySegNew = 0;
    ind->delayIniK = 0;
    ind->adjClkOn = 0;
    ind->adjClkT0 = R_PosInf;
    ind->adjClkT1 = R_NegInf;
    if (inLhs == 1) rxDelayIniLoad(rx, ind);
    if (inLhs == 0) ind->delaySsT = R_PosInf; // the output pass reads the solve's history
		rxSubjConstReset(ind);
		ind->lastIsSs2 = false;
    ind->idxLow=0;
    ind->idxHi=0;
    // Event ("jump") sensitivities: no deferred non-dosed dtau jump leaks across subjects
    esPendingClear(ind, op);
    if (ind->esTlS != NULL) memset(ind->esTlS, 0, (size_t)ind->esTlSCap*sizeof(double));
		// neq[0] = op->neq
    int ncmt = (op->neq + op->extraCmt);
		for (int j = ncmt; j--;) {
			ind->InfusionRate[j] = 0;
			ind->on[j] = 1;
			ind->tlastS[j] = NA_REAL;
			ind->tfirstS[j] = NA_REAL;
			ind->curDoseS[j] = NA_REAL;
		}
		ind->infDurOnN = 0;
		ind->inLhs = inLhs;
		rxLhsIni(ind, op);
		if ((inLhs == 0 && op->neq > 0) ||
				(inLhs == 1 && op->neq == 0 && (rx->nIndSim > 0 || (rx->simflg & 1) != 0 ))) {
      if (u_inis != NULL) {
        ind->isIni = 1;
        rxEtaPreIniStart();
        // Also can update individual random variables (if needed)
        // Use rxEffNeq() for the memcpy length: under a per-individual
        // neqOverride (predNeq < op->neq), the per-event buffer stride is
        // predNeq, so writing op->neq doubles into slot 0 would clobber the
        // start of slot 1 (which sits at offset predNeq, not op->neq).
        if (inLhs == 0) memcpy(ind->solve, op->inits, rxEffNeq(ind, op)*sizeof(double));
        rxDrawKeySet(ind, -1, RX_DRAW_INIS);
        u_inis(solveid, ind->solve); // Update initial conditions @ current time
        if (inLhs == 0 && op->adjoint) rxAdjIniKeep(ind, op, false);
        rxDrawKeyClear(ind);
        ind->isIni = 0;
      } else if (rx->nMtime && inLhs == 0 && op->neq > 0) {
        // No u_inis but state-dep mtime needs initial values in ind->solve
        memcpy(ind->solve, op->inits, rxEffNeq(ind, op)*sizeof(double));
      }
		}
    // The linCmt() initial amounts, as evaluated for this subject; kept for
    // the lhs pass, which does not re-run u_inis().
    if (inLhs == 0) {
      linCmtIniSet(ind, op, (u_inis != NULL || (rx->nMtime && op->neq > 0)) ?
                   ind->solve : op->inits);
    }
    // delay() pre-history is the evaluated x(0), not the literal op->inits
    // (rxode2#1441); slot 0 holds it now, before handle_evid adds any dose.
    if (inLhs == 0) {
      ind->delayIniN = 0;
      int _nIni = rxEffNeq(ind, op);
      if (op->hasDelay && u_inis != NULL && _nIni > 0) {
        rxDelayIniStore(rx, ind, ind->solve, _nIni);
      }
    }
    // Reset ind->linCmtSave -- the PER-THREAD linCmt() inter-event amount
    // ("alast") save buffer (gLinSave sliced by thread id in
    // getLinCmtSaveThread()), shared by every subject run on the same OpenMP
    // thread and never otherwise cleared.  This is a cross-subject leak: when
    // linCmt() takes its restore path (solvedIdx >= idx -- e.g. in the
    // pre-dose window a modeled alag() creates) it returns without rewriting
    // linCmtSave, and linSolve()/copyLinCmt() then copy the previous
    // subject's amounts into this subject's solve buffer, which later steps
    // use as Alast.  Wrong for every subject after the first on a thread
    // whenever cores < nSub.  Slot 0 of the per-subject advance buffer
    // (getAdvan(0)) needs no reset here: the op->inits memcpy above covers it,
    // and it must NOT be zeroed -- nonzero linCmt() initial amounts supplied
    // via inits= ride along in op->inits and are honored from slot 0.
    // Pure-ODE models (numLin == numLinSens == 0) are skipped -> ODE solves
    // are unchanged.
    if ((op->numLin + op->numLinSens) > 0 && ind->linCmtSave != NULL) {
      memset(ind->linCmtSave, 0,
             (size_t)(op->numLin + op->numLinSens) * sizeof(double));
    }
    // Restart the cumulative d(Alast_i)/d(eta) carry (linCmtB()'s
    // which1=-5/-6/-7 in rxode2lincmt): Alast starts at 0 for a fresh
    // subject, so its sensitivity does too.  The carry states in ind->solve
    // (op->numLinCarry) start from no row; the fixed ind->linCmtCarryT is
    // what an older rxode2lincmt uses.
    if ((op->numLin + op->numLinSens) > 0) {
      ind->linCmtCarryRow = -1;
      memset(ind->linCmtCarryT, 0, sizeof(ind->linCmtCarryT));
      ind->linCmtCarryTlast = NAN;
      ind->linCmtCarryVarying = 0;
      linCmtOriginReset(ind);
    }
    // Compute model times using ind->solve (which has user-specified inits after u_inis).
    // ind->solve is always a valid calloc'd pointer, unlike op->inits which may be unset.
    if (rx->nMtime) {
      if (inLhs == 0 || op->neq == 0) {
        // ODE solve pass (inLhs==0) or LHS-only model (neq==0): initialise mtime.
        // Compute mtime with actual initial state -> mtime_init[k].
        double *_initState = (inLhs == 0 && op->neq > 0) ? ind->solve : op->inits;
        // every evaluation of mtime() reuses the subject's same draws
        rxDrawKeySet(ind, -1, RX_DRAW_MTIME);
        if (ind->fns && ind->fns->mtime) ind->fns->mtime(solveid, ind->mtime, _initState);

        // Compute mtime with zero state -> base (state-independent) time mtime_base[k].
        // If base <= init, place event at base so the solver is forced to visit base,
        // then recomputeMtimeIfNeeded re-evaluates with actual state(base) and reschedules
        // to base + f(state(base)) >= base.  This is the correct semantics: state-dep offset
        // is evaluated at the trigger time, not at t=0.
        // If base > init (e.g. negative initial offset shifts event earlier), keep init
        // so the event fires at the correct earlier time (old behaviour preserved).
        double _baseMtime[90];
        rxDrawKeySet(ind, -1, RX_DRAW_MTIME); // replay from the first draw
        if (op->neq > 0) {
          double *_zeroState = new double[op->neq]();  // zero-initialised
          if (ind->fns && ind->fns->mtime) ind->fns->mtime(solveid, _baseMtime, _zeroState);
          delete[] _zeroState;
        } else {
          if (ind->fns && ind->fns->mtime) ind->fns->mtime(solveid, _baseMtime, _initState);
        }
        rxDrawKeyClear(ind);
        std::fill_n(ind->mtime0, rx->nMtime, R_NegInf);
        for (int k = 0; k < rx->nMtime; k++) {
          if (_baseMtime[k] <= ind->mtime[k]) {
            // Event is at or after the base time: place at base so solver visits it.
            ind->mtime[k] = _baseMtime[k];
          }
          // else: event is before base (negative offset); keep mtime_init (old behaviour).
          ind->mtime0[k] = ind->mtime[k];  // trigger = initial placement
        }
      }
      // else: LHS pass (inLhs==1, neq>0) -- preserve ind->mtime[k] set by the ODE
      // solve (including any recomputeMtimeIfNeeded updates).  getTime_ returns
      // ind->mtime[evid-10] so using the correct final time is essential for the
      // output dataframe to show the actual event time, not the trigger time.
    }
    iniSubjectFinish(inLhs, ncmt, ind, op);
		return 1;
	}
  // rxSolve(resetCancelsPending=TRUE): NONMEM cancels prior doses at a reset
  // (rxode2#1720).  A dose whose record comes before the reset at ix position
  // `pos` (an earlier record time, or the same time and translated first) but
  // that is processed after it -- a lagged dose -- is ignored, with its
  // infusion's stop; etTrans() already dropped the addl repeats.  A reset
  // pushed while solving is translated last, hence the record-time test.
  // The helpers isPriorDoseRecord()/ignoreDoseAtReset() are above iniSubject().
  // Is record `r` a co-timed copy of the steady-state reset record `reset`
  // (the same kind, amount and ii, as splitBolus() makes)?  Copies of one
  // record do not cancel each other (#1588).
  static inline int isSsResetSibling(rx_solving_options_ind *ind, int r, int reset) {
    int evR = getEvid(ind, reset), ev = getEvid(ind, r);
    if (!isDose(evR) || getAllTimes(ind, r) != getAllTimes(ind, reset)) return 0;
    int wh, cmt, wh100, whI, wh0, wh0R;
    getWh(evR, &wh, &cmt, &wh100, &whI, &wh0R);
    getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
    return wh0 == wh0R && getDose(ind, r) == getDose(ind, reset) &&
      getIi(ind, r) == getIi(ind, reset);
  }
  static inline void cancelPendingPriorDoses(rx_solving_options_ind *ind,
                                             rx_solve *rx, rx_solving_options *op,
                                             int pos, int neq) {
    if (!resetCancelsPending_global || pos < 0 || pos >= ind->n_all_times) return;
    int reset = ind->ix[pos];
    double tReset = getAllTimes(ind, reset);
    for (int k = pos + 1; k < ind->n_all_times; ++k) {
      int r = ind->ix[k];
      // a prior dose past the next reset is cancelled by that reset
      if (r >= 0 && getEvid(ind, r) == 3) break;
      if (isPriorDoseRecord(ind, r, reset, tReset) &&
          !isSsResetSibling(ind, r, reset)) {
        ignoreDoseAtReset(ind, rx, op, r, pos, neq);
      }
    }
  }
  // Turn every compartment on with no running infusion rate at a reset.
  static inline void resetInfusionRatesAndOn(rx_solving_options_ind *ind, int neq) {
    for (unsigned int j = neq; j--;) {
      ind->InfusionRate[j] = 0;
      ind->on[j] = 1;
      ind->cacheME=0;
    }
  }
  // Reset dose-tracking after time reset so tad is never negative post-reset.
  // Any dose that fires after this EVID=3 re-establishes tlast from scratch.
  static inline void resetDoseTracking(rx_solving_options_ind *ind,
                                       rx_solving_options *op) {
    int _ncmt = op->neq + op->extraCmt;
    for (int _j = _ncmt; _j--;) {
      ind->tlastS[_j]   = NA_REAL;
      ind->curDoseS[_j] = NA_REAL;
    }
    ind->tlast   = NA_REAL;
    ind->curDose = NA_REAL;
  }
  // Sort the pending extra doses by time, then evid, then push order.
  static inline void sortExtraDoses(rx_solving_options_ind *ind) {
    SORT(ind->extraDoseTimeIdx + ind->idxExtra, ind->extraDoseTimeIdx + ind->extraDoseN[0],
         [ind](int a, int b){
           double timea = ind->extraDoseTime[a],
             timeb = ind->extraDoseTime[b];
           if (timea == timeb) {
             int evida = ind->extraDoseEvid[a],
               evidb = ind->extraDoseEvid[b];
             if (evida == evidb){
               return a < b;
             }
             return evida < evidb;
           }
           return timea < timeb;
         });
  }
  // A reset record skips the extra-dose drain, so the pushed doses that arrived
  // since the last record (up to and at the reset) enter the dose history here,
  // as handle_evid() would enter them, before the reset cancels the rest (#2594)
  static inline void countExtraDosesBeforeReset(rx_solving_options_ind *ind,
                                                rx_solving_options *op,
                                                double xp, double xout) {
    if (ind->extraDoseN[0] <= ind->idxExtra) return;
    if (ind->extraSorted == 0) {
      sortExtraDoses(ind);
      ind->extraSorted = 1;
      ind->idxExtra = 0;
    }
    int idx = ind->idx, cmt = ind->cmt, wh = ind->wh, wh100 = ind->wh100,
      whI = ind->whI, wh0 = ind->wh0;
    for (int k = ind->idxExtra; k < ind->extraDoseN[0]; ++k) {
      int trueIdx = ind->extraDoseTimeIdx[k];
      double t = ind->extraDoseTime[trueIdx];
      if (!isSameTimeOp(t, xout) && t > xout) break;
      if ((!isSameTimeOp(t, xp) && t < xp) || isIgnoredExtraDose(ind, trueIdx)) continue;
      ind->idx = -1 - trueIdx;
      getWh(ind->extraDoseEvid[trueIdx], &(ind->wh), &(ind->cmt), &(ind->wh100),
            &(ind->whI), &(ind->wh0));
      handleTlastInline(&t, ind);
      ind->idxExtra = k + 1;
    }
    ind->idx = idx;
    ind->cmt = cmt;
    ind->wh = wh;
    ind->wh100 = wh100;
    ind->whI = whI;
    ind->wh0 = wh0;
  }
  // x(0) at a reset or steady-state record reads that record's covariates, as NONMEM
  // re-runs $PK on it (rxode2#1587); _inis() would reload them at t = 0.  A pushed
  // record has no values of its own and is read at its time.
  static inline void inisAtRecord(rx_solving_options_ind *ind, rx_solve *rx, int id,
                                  double *yp, t_update_inis u_inis) {
    int old = ind->_update_par_ptr_in;
    _update_par_ptr(ind->idx >= 0 ? NA_REAL : getAllTimes(ind, ind->idx), id, rx, ind->idx);
    ind->_update_par_ptr_in = 1;
    rxDrawKeySet(ind, ind->idx >= 0 ? ind->ix[ind->idx] : ind->idx, RX_DRAW_INIS);
    u_inis(id, yp);
    rxDrawKeyClear(ind);
    ind->_update_par_ptr_in = old;
  }

  // How far the reset record raw moves the model's time back.  Only resets of the
  // event table can restart time; a pushed one happens at the time it is given.
  static inline double rxResetShift(rx_solve *rx, rx_solving_options_ind *ind, int raw) {
    return raw < ind->n_all_times_orig ? rx->maxShift : 0.0;
  }
  // Is raw a record given at its time, not one that only marks where an infusion
  // stops (which can be past the reset that cancels it)?
  static inline bool rxIsGivenRecord(rx_solving_options_ind *ind, int raw) {
    int evid = getEvid(ind, raw);
    if (!isDose(evid)) return evid == 0 || evid == 2;
    int wh, cmt, wh100, whI, wh0;
    getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
    if (whI == EVIDF_MODEL_DUR_OFF || whI == EVIDF_MODEL_RATE_OFF) return false;
    return !((whI == EVIDF_INF_RATE || whI == EVIDF_INF_DUR) && getDose(ind, raw) < 0);
  }
  // Does the event-table reset raw restart time, that is come before a record
  // that precedes it?  All of them shift the records' clock when any does.
  static inline int rxResetRestarts(rx_solve *rx, rx_solving_options_ind *ind, int raw) {
    double t = getAllTimes(ind, raw) - rx->maxShift;
    for (int j = raw; j-- > 0;) {
      if (getEvid(ind, j) == 3) return t < getAllTimes(ind, j) && !isSameTime(t, getAllTimes(ind, j));
      if (!rxIsGivenRecord(ind, j)) continue;
      return t < getAllTimes(ind, j) && !isSameTime(t, getAllTimes(ind, j));
    }
    return 0;
  }
  // The delay() lookups change at reset raw (_rxDelayBeforeReset())
  static inline void rxDelaySegStart(rx_solve *rx, rx_solving_options_ind *ind, int raw) {
    if (!rx->op->hasDelay || rxResetShift(rx, ind, raw) == 0.0) return;
    ind->delaySegT = getAllTimes(ind, raw);
    ind->delaySegRaw = raw;
    ind->delaySegNew = rxResetRestarts(rx, ind, raw);
  }
  static inline void handleEvid3(rx_solving_options_ind *ind, rx_solving_options *op,
                                 rx_solve *rx, int *neq, double *xp, double *xout,
                                 double *yp, int *idid, t_update_inis u_inis) {
    rxAppliedAdd(ind, *xout);
    countExtraDosesBeforeReset(ind, op, *xp, *xout);
    ind->curShift -= rxResetShift(rx, ind, ind->ix[ind->idx]);
    rxDelaySegStart(rx, ind, ind->ix[ind->idx]);
    ind->delaySsT = R_PosInf;
    cancelRunningInfusionStops(ind, rx, op, ind->idx, neq[0], -1);
    dropInfDurOn(ind);
    cancelPendingPriorDoses(ind, rx, op, ind->idx, neq[0]);
    // the modeled steady-state off these mark was cancelled with the rest
    if (_esOn()) _esSSClear(0);
    resetInfusionRatesAndOn(ind, neq[0]);
    cancelInfusionsThatHaveStarted(ind, neq[1], *xout);
    cancelPendingDoses(ind, neq[1]);
    // nor do the lagged starts of steady-state infusions lasting ii (#2593)
    dropHistoryDoses(ind);
    memcpy(yp, op->inits, neq[0]*sizeof(double));
    // a reset record is not integrated up to, so preSolve() never flushed a jump
    // deferred at an earlier lagged landing: it belongs to the replaced state
    esPendingClear(ind, op);
    inisAtRecord(ind, rx, neq[1], yp, u_inis);
    if (op->adjoint) rxAdjIniKeep(ind, op, true);   // (its covariates are still on the subject)
    // the state was reset, so the integrator restarts
    *idid = 1;
    // the records keep the shifted clock after a reset that restarts time; only
    // curShift moves the model's time back (rxode2#2821)
    *xp = *xout;
    ind->linCmtAlast = yp ;
    if (op->hasDelay && ind->delayIniN > 0 && rxResetShift(rx, ind, ind->ix[ind->idx]) != 0.0) {
      ind->delayIniK++;
      rxDelayIniStore(rx, ind, ind->delaySegNew ? yp : NULL, ind->delayIniN);
    }
    linCmtIniSet(ind, op, yp);
    linCmtOriginReset(ind);
    ind->ixds++;
    resetDoseTracking(ind, op);
    _esTlReset(ind, neq[0]);
    // the reset cancelled the events of the switches that count from the first dose
    _esClockArm(rx, ind, neq[0] + op->extraCmt, *xout, yp);
  }

#if defined(__cplusplus)
}

// Whether a solver keeps its step across record evid: only a plain
// observation (0) or the time-0 placeholder (9).  An mtime() record (10-99)
// or an evid 2 record can mark a model-time or right-hand-side discontinuity,
// so the step restarts there as it does at a dose.
// The subject's own maximum step (hmax=NA: its mean time difference +
// hmaxSd*sd), 0 for no limit; never a dataset-wide value (#2120).
static inline double rxIndHmax(const rx_solving_options_ind *ind) {
  return (ind->HMAX > 0.0 && std::isfinite(ind->HMAX)) ? ind->HMAX : 0.0;
}

static inline bool rxKeepsStep(int evid) { return evid == 0 || evid == 9; }

// The kept step, within [hmin, hmax] (a bound <= 0 is no bound).
static inline double rxKeptStep(double h, double hmin, double hmax) {
  if (hmax > 0.0 && h > hmax) h = hmax;
  if (hmin > 0.0 && h < hmin) h = hmin;
  return h;
}

// The time scale of the state y with derivative f: ||y|| / ||f||, both RMS
// norms weighted by 1 / (atol + rtol |y|), or 0 when either norm is
// negligible.  scalarTol uses the first compartment's atol and rtol for
// every state, as dop5 and ros4 control their error; otherwise each state's
// own, as dop853 does.
static inline double rxStepScale(int n, const double *y, const double *f,
                                 rx_solving_options *op, rx_solving_options_ind *ind,
                                 bool scalarTol) {
  const double *atol = (ind->atol2 != NULL) ? ind->atol2 : op->atol2;
  const double *rtol = (ind->rtol2 != NULL) ? ind->rtol2 : op->rtol2;
  double d0 = 0.0, d1 = 0.0;
  for (int i = 0; i < n; i++) {
    int k = scalarTol ? 0 : i;
    double sk = ((atol != NULL) ? atol[k] : op->ATOL) +
      ((rtol != NULL) ? rtol[k] : op->RTOL) * fabs(y[i]);
    d0 += (y[i] / sk) * (y[i] / sk);
    d1 += (f[i] / sk) * (f[i] / sk);
  }
  if (n <= 0 || !(d0 > 1e-20 * n) || !(d1 > 1e-20 * n)) return 0.0;
  return sqrt(d0 / d1);
}

// How a one-step solver starts each segment.  solved() keeps the step its
// controller proposed at the end of a segment.  Across a plain observation
// record the next segment starts with that step; across a dose, an infusion
// edge or any other record or extra dose that changes the state or the
// dosing, with that step capped by 1/100 of the time scale of the state just
// after (rxStepScale(), where dop853's hinit() starts), so a large jump
// starts small; after an mtime() or evid 2 record, or with no step kept, the
// way the solver starts a solve.  A solver that sets acrossDoses false
// starts afresh after every record that is not a plain observation.
struct rxStepKeeper {
  double h = 0.0;
  int mode = 0; // 0 afresh, 1 the kept step, 2 the kept step capped
  bool acrossDoses = true;
  bool scalarTol = false; // see rxStepScale()
  std::vector<double> f;
  void solved(double hNext) {
    h = hNext;
    mode = (hNext > 0.0) ? 1 : 0;
  }
  void reset() { mode = 0; }
  void stateChanged() { if (mode != 0) mode = acrossDoses ? 2 : 0; }
  // after processing a record with this evid
  void record(int evid) {
    if (rxKeepsStep(evid)) return;
    if (evid == 2 || (evid >= 10 && evid <= 99)) {
      mode = 0;
    } else {
      stateChanged();
    }
  }
  // the first step of the segment from (t, y), or hDefault to start afresh;
  // nOde states, the right-hand side dydt called with neq as the solver calls it
  double first(double hDefault, rx_solving_options *op, rx_solving_options_ind *ind,
               int *neq, int nOde, t_dydt dydt, double t, double *y) {
    if (mode == 0 || h <= 0.0) return hDefault;
    double hk = h;
    if (mode == 2) {
      f.assign((size_t)(neq[0] > nOde ? neq[0] : nOde), 0.0);
      dydt(neq, t, y, f.data());
      double tau = 0.01 * rxStepScale(nOde, y, f.data(), op, ind, scalarTol);
      if (!(tau > 0.0)) return hDefault;
      if (tau < hk) hk = tau;
    }
    return rxKeptStep(hk, op->HMIN, ind->HMAX);
  }
};

// Returns 1 when the next extra dose lies in [xp, xout]; callers loop until it
// returns 0, since an extra dose left for the next interval falls before xp and
// is skipped.
static inline int handleExtraDose(int *neq,
                                  int *BadDose,
                                  double *InfusionRate,
                                  double *dose,
                                  double *yp,
                                  double xout, double xp, int id,
                                  int *i, int nx,
                                  int *istate,
                                  rx_solving_options *op,
                                  rx_solving_options_ind *ind,
                                  t_update_inis u_inis,
                                  void *ctx) {
  if (ind->extraDoseN[0] > ind->idxExtra) {
    if (ind->extraSorted == 0) {
      // only the pending doses are sorted; restarting from the first would apply
      // again a dose already given at xp (rxode2#2577)
      sortExtraDoses(ind);
      ind->extraSorted=1;
    }
    // Use "real" xout for handle_evid functions.
    int idx = ind->idx;
    int ixds = ind->ixds;
    int trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
    ind->idx = -1-trueIdx;
    double time = getAllTimes(ind, ind->idx);
    // bound before the increment; every extra dose can be before xp (e.g. two
    // modeled duration steady state doses tied at one time), and reading
    // extraDoseTimeIdx[extraDoseN[0]] then walks off the end of the pool
    while (!isSameTimeOp(time, xp) && time < xp && ind->idxExtra + 1 < ind->extraDoseN[0]) {
      ind->idxExtra++;
      trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
      ind->idx = -1-trueIdx;
      time = getAllTimes(ind, ind->idx);
    }
    if ((isSameTimeOp(time, xp) || time > xp) &&
        (isSameTimeOp(time, xout) || time <= xout)) {
      bool ignore = true;
      while (ignore && time <= xout) {
        ignore = isIgnoredExtraDose(ind, trueIdx) != 0;
        if (ignore) {
          ind->idxExtra++;
          if (ind->idxExtra < ind->extraDoseN[0]) {
            trueIdx = ind->extraDoseTimeIdx[ind->idxExtra];
            ind->idx = -1-trueIdx;
            time = getAllTimes(ind, ind->idx);
          } else {
            ind->idxExtra--;
            break;
          }
        } else {
          break;
        }
      }
      if (ignore) {
        ind->idx = idx;
        ind->ixds = ixds;
        return 0;
      } else {
        ind->extraDoseNewXout = time;
        ind->idx = idx;
        ind->ixds = ixds;
        // REprintf("time: %f; xp: %f; xout: %f; handleExtra\n", time, xp, xout);
        return 1;
      }
    }
    ind->idx = idx;
    ind->ixds = ixds;
    return 0;
  }
  return 0;
}

static inline void preSolve(rx_solving_options *op, rx_solving_options_ind *ind,
                            double &xp, double &xout, double *yp) {
  // Event ("jump") sensitivities: flush the deferred non-dosed dtau jump.  It is
  // recorded at a modeled-lag dose arrival time tau but withheld from yp so that
  // any output coincident with tau reports the pre-jump left limit for
  // compartments that did not receive the bolus.  This is the first integration
  // step that advances past tau (preSolve is only called when xout != xp), so
  // adding the jump here makes every t > tau see the post-jump value -- identical
  // to applying it at the dose event, since no integration occurred in between.
  // Invariant: a flush happens between any two distinct event times, so all
  // pending accumulation shares the single time esPendingTau.
  // Inside handleSS() the cycles and the lag tail run on the 0..ii cycle clock
  // while the dose that armed the jump carries the record's time, so a steady
  // state dose after another record (or a later one) never matched xp: the
  // jump of the non-dosed states was lost.  The first solve after a dose of
  // the steady state is where it applies.
  if (ind->esHasPending && ind->esPendingJump != NULL &&
      (ind->doSS || isSameTime(ind->esPendingTau, xp))) {
    int _n = rxEffNeq(ind, op);
    for (int j = _n; j--;) yp[j] += ind->esPendingJump[j];
    memset(ind->esPendingJump, 0, (size_t)_n*sizeof(double));
    ind->esHasPending = 0;
  }
  // First set the last values of time and compartment values
  if (op->numLin > 0) {
    // Every solve starts with solvedIdx = 0.  A first record later than the
    // start (a lag moved it) is advanced to like any other row; left at 0,
    // linCmt() would take row 0 as solved and lose its initial amounts.
    if (!ind->doSS && ind->idx == 0 && ind->solvedIdx == 0 && !isSameTime(xout, xp)) {
      ind->solvedIdx = -1;
    }
    ind->linCmtAlast = yp + op->linOffset;
    ind->tprior = xp + ind->curShift; // Set the time to the time to solve to.
    ind->tout   = xout + ind->curShift;
    // steady-state cycles re-solve the same row over 0..ii from a new state;
    // linCmtB()'s last-row memo is keyed on the row and time, not the state,
    // so drop it (#1585)
    if (ind->doSS) _p_linCmtBindFree(ind);
  }
  // NOTE: ind->_atEventTime is deliberately NOT set here.  evid_() is fired
  // once per record from updateSolve() (see par_solve.cpp) so that every
  // method -- ODE, linCmt() and indLin() alike -- pushes the event at the
  // record it was decided at.  Setting it here fired evid_() from dydt() at
  // the START of the next integration interval, i.e. after the solver had
  // already been asked to integrate past the pushed event's own time.
}


// An evid 2 row with a compartment becomes two records: one that turns the
// compartment on (EVID0_ONDOSE) and the evid 2 record.  1 for the first, 2 for
// the second, 0 for any other record.
static inline int rxOneRowKind(int evid) {
  if (evid == 2) return 2;
  if (!isDose(evid)) return 0;
  int wh = 0, cmt = 0, wh100 = 0, whI = 0, wh0 = 0;
  getWh(evid, &wh, &cmt, &wh100, &whI, &wh0);
  return wh0 == EVID0_ONDOSE;
}

// Whether sorted records i - 1 and i can be the two records of one row
static inline bool rxOneRowPair(rx_solving_options_ind *ind, int i) {
  if (i < 1 || i >= ind->n_all_times) return false;
  int kind = rxOneRowKind(getEvid(ind, ind->ix[i]));
  if (kind == 0) return false;
  int prev = rxOneRowKind(getEvid(ind, ind->ix[i - 1]));
  return prev != 0 && prev + kind < 4 &&
    isSameTime(getAllTimes(ind, ind->ix[i]), getAllTimes(ind, ind->ix[i - 1]));
}

// Whether sorted record i belongs to the same row as record i - 1.  The model's
// outputs are evaluated once for both: at both, lag() of a calculated variable
// at the second would read that row's own value.  Rows at one time can
// alternate (on, evid 2, on, evid 2): there every second record starts a row.
static inline bool rxOneRowAsPrev(rx_solving_options_ind *ind, int i) {
  if (!rxOneRowPair(ind, i)) return false;
  int j = i;
  while (rxOneRowPair(ind, j) &&
         rxOneRowKind(getEvid(ind, ind->ix[j])) != rxOneRowKind(getEvid(ind, ind->ix[j - 1]))) --j;
  return j == i || (i - j) % 2 == 1;
}

#endif

#endif
