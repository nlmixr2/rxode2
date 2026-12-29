#pragma once
#ifndef RXODE2_MEMORY_CALC_H
#define RXODE2_MEMORY_CALC_H

#include <stdint.h>

/* rxLlikSaveSize is defined in rxode2.h; provide a fallback so this header
   can be included in translation units that do not pull in the full rxode2
   header chain (e.g. standalone tests). */
#ifndef rxLlikSaveSize
#define rxLlikSaveSize 9
#endif

/* ---------------------------------------------------------------------------
 * Per-subject solver counters (rc, slvr, dadt, jac)
 *
 * Every right-hand side call increments its subject's dadt counter, so with
 * one counter per int the subjects a thread owns share cache lines with the
 * subjects of other threads and the line bounces between cores.  Each subject
 * gets its own 64-byte line instead: RX_CTR_LINE ints apart, the four counters
 * of one subject together at the start of the line.  The block is aligned with
 * rxCtrBase(), for which RX_CTR_TOTAL() reserves one line of slack.
 * --------------------------------------------------------------------------- */
#define RX_CTR_LINE 16 /* ints in a 64-byte cache line */
#define RX_CTR_RC   0
#define RX_CTR_SLVR 1
#define RX_CTR_DADT 2
#define RX_CTR_JAC  3
#define RX_CTR_TOTAL(nSize) ((int64_t)RX_CTR_LINE * ((int64_t)(nSize) + 1))

/* the first 64-byte boundary at or after p */
static inline int *rxCtrBase(int *p) {
  return (int*)(((uintptr_t)p + (uintptr_t)63) & ~(uintptr_t)63);
}

/* ---------------------------------------------------------------------------
 * rx_mem_layout
 *
 * Holds every intermediate element count produced by rxFillMemLayout().
 * Fields use the same names as the local variables in rxData.cpp so that
 * the two call-sites (rxData.cpp allocation and rxMemoryComponents_ estimate)
 * are directly comparable.
 *
 * All counts are in ELEMENTS, not bytes.  Multiply by sizeof(double) or
 * sizeof(int) as appropriate.
 * --------------------------------------------------------------------------- */
typedef struct {
  /* --- gsolve components (all double) --- */
  int64_t n0;          /* nall * state_size * nsim  -- ODE output matrix      */
  int64_t nlin;        /* linB * 7 * nsub * nsim    -- linCmt scratch          */
  int64_t nsave;       /* neq * cores               -- used x4 (Save/Last/Last2/EsPendingJump) */
  int64_t n2;          /* nMtime * nsub * nsim      -- mtime arrays            */
  int64_t n3a_c;       /* (neq + extraCmt) * cores  -- gTlastS/firstS/CurDose  */
  int64_t n4;          /* initsC.size()  (~ neq for estimates)                */
  int64_t n5_c;        /* nlhs * cores              -- per-thread LHS buffer   */
  int64_t n6;          /* scaleC.size()  (~ neq for estimates)                */
  int64_t n7;          /* nIndSim * nsub * nsim     -- per-individual sim info  */
  int64_t n8;          /* maxAllTimes * cores       -- per-thread time buffer   */
  int64_t n9;          /* (numLinSens+numLin)*cores -- linSens (FOCEi)          */
  int64_t n10;         /* neq * cores               -- linDummy                */
  int64_t n11;         /* 4 * neq * cores           -- per-thread tol arrays   */
  int64_t nmtime0_c;   /* nMtime * cores            -- per-thread mtime copy   */
  int64_t nllik_c;     /* rxLlikSaveSize * nLlik * cores -- llik save buffer   */
  int64_t gsolve_total;/* sum of all above -- passed directly to calloc        */
  int64_t n12;         /* nSubjConst * cores        -- subject-level values (rxMemLayoutSubjConst) */
  int64_t n12i;        /* RX_SC_IHEAD * cores + npars (gon) -- their int headers and the
                          per-solve kind of each parameter (rxMemLayoutSubjConst)      */

  /* --- gon components (all int) --- */
  int64_t nSize;       /* nsim * nsub                                          */
  int64_t n3;          /* neq * nSize               -- BadDose array            */
  int64_t gon_total;   /* n3a_c + n3 + RX_CTR_TOTAL(nSize) + nall*nsim (+ n12i) */
} rx_mem_layout;

/* ---------------------------------------------------------------------------
 * rxFillMemLayout
 *
 * Computes every element count and stores them in *out.
 *
 * Parameters that differ between the estimate path and the actual-alloc path:
 *   state_size  -- use state.size() in rxData.cpp; use neq for estimates
 *   n4_actual   -- use initsC.size() in rxData.cpp; use neq for estimates
 *   n6_actual   -- use scaleC.size() in rxData.cpp; use neq for estimates
 * --------------------------------------------------------------------------- */
static inline void rxFillMemLayout(
  int     neq,
  int     state_size,   /* state.size() from modVars -- equals neq for pure ODE */
  int     nlhs,
  int     nsim,
  int     cores,
  int     nMtime,
  int     extraCmt,
  int     linB,
  int     nLlik,
  int     nIndSim,
  int     nsub,
  int64_t nall,
  int     maxAllTimes,
  int     numLinSens,
  int     numLin,
  int64_t n4_actual,    /* initsC.size(); pass neq for estimates               */
  int64_t n6_actual,    /* scaleC.size(); pass neq for estimates               */
  rx_mem_layout *out)
{
  out->nSize     = (int64_t)nsim * nsub;
  out->n0        = nall * (int64_t)state_size * nsim;
  out->nlin      = (int64_t)linB * 7 * nsub * nsim;
  out->nsave     = (int64_t)neq * cores;
  out->n2        = (int64_t)nMtime * nsub * nsim;
  out->n3a_c     = ((int64_t)neq + extraCmt) * cores;
  out->n4        = n4_actual;
  out->n5_c      = (int64_t)nlhs * cores;
  out->nllik_c   = (int64_t)rxLlikSaveSize * nLlik * cores;
  out->n6        = n6_actual;
  out->n7        = (int64_t)nIndSim * nsub * nsim;
  out->n8        = (int64_t)maxAllTimes * cores;
  out->n9        = ((int64_t)numLinSens + numLin) * cores;
  out->n10       = (int64_t)neq * cores;
  out->n11       = (int64_t)4 * neq * cores;
  out->nmtime0_c = (int64_t)nMtime * cores;

  /* gsolve_total mirrors the calloc expression in rxData.cpp exactly */
  out->gsolve_total =
    out->n0        +
    out->nlin      +
    4 * out->nsave +  /* gSolveSave, gSolveLast, gSolveLast2, gEsPendingJump */
    out->n2        +
    out->n4        +
    out->n5_c      +
    out->n6        +
    out->n7        +
    out->n8        +
    out->n9        +
    out->n10       +
    out->n11       +
    out->nmtime0_c +
    (int64_t)5 * neq    +  /* ypNA + gatol2 + grtol2 + gssRtol + gssAtol    */
    3 * out->n3a_c      +  /* gTlastS, gTfirstS, gCurDoseS (each n3a_c); gIndSim counted via n7 */
    out->nllik_c;

  /* gon_total mirrors the calloc expression for _globals.gon in rxData.cpp */
  out->n12       = 0;
  out->n12i      = 0;
  out->n3        = (int64_t)neq * out->nSize;
  out->gon_total = out->n3a_c + out->n3 + RX_CTR_TOTAL(out->nSize) + nall * nsim;
}

/* ---------------------------------------------------------------------------
 * rxMemLayoutSubjConst
 *
 * Adds the values of the model lines computed once per subject (#1726) to
 * gsolve, after every other gsolve region: nSubjConst doubles per thread (a
 * subject's solve runs on one thread).  Call it right after rxFillMemLayout().
 * --------------------------------------------------------------------------- */
/* ints per thread: the subject filled for + 1, the keys compared per call,
   whether every unit is usable, and the individual's epoch it was filled in */
#define RX_SC_IHEAD 4
/* a block's first double names the model that filled it, so any model can run on any
   block (a caller's models each keep their own, rxSetIndCache) */
#define RXODE2_SUBJCONST_TAG 1
static inline void rxMemLayoutSubjConst(rx_mem_layout *out, int nSubjConst,
                                        int cores, int npars) {
  int c = cores > 0 ? cores : 1;
  out->n12 = (int64_t)nSubjConst * c;
  /* the kinds also serve the models a caller gives their own blocks */
  out->n12i = ((nSubjConst > 0) ? (int64_t)RX_SC_IHEAD * c : 0) + (npars > 0 ? npars : 0);
  out->gsolve_total += out->n12;
  out->gon_total += out->n12i;
}

/* ---------------------------------------------------------------------------
 * rxAdjWorkPerThread
 *
 * Doubles in one thread's slice of the adjoint backward-work arena, which
 * sits at the end of gsolve when the model carries an adjoint expansion
 * (op->adjNbase/op->adjNp > 0).  Each subject's backward pass bumps through
 * its thread's slice (src/rxAdjArena.h).  The per-period Jacobian tapes,
 * sized by the forward pass's step count, take the heap instead.
 * One slot is the slice's ownership word.  Per subject: nine nBase*np dual
 * vectors (two of them the infusion maps' dR/dp and dF/dp) and one neq state; per ss=1 dose (bounded by maxAllTimes): three
 * nBase*np vectors, its neq state and the RX_ADJ_VEC_HDR doubles of the
 * vector holding its steady state; per record: cvodesadj's post-event state
 * and bolus vector-field jump (2 nBase).
 * --------------------------------------------------------------------------- */
#define RX_ADJ_VEC_HDR 3  /* a std::vector, in doubles (asserted in src/rxAdjArena.h) */
static inline int64_t rxAdjWorkPerThread(int neq, int nBase, int np, int maxAllTimes) {
  if (nBase <= 0 || np <= 0) return 0;
  const int64_t nnp = (int64_t)nBase * np;
  return 1 + 9 * nnp + neq + (int64_t)maxAllTimes * (3 * nnp + neq + RX_ADJ_VEC_HDR + 2 * (int64_t)nBase);
}

/* ---------------------------------------------------------------------------
 * rx_ind_alloc / rxFillIndAllocTotal
 *
 * When op->indOwnAlloc is set, rxAllocInd() (src/rxData.cpp) gives every
 * individual its OWN dose/ii/all_times/timeThread/evid/ix/idose/solve arrays
 * instead of pointing them into the global buffers.  gsolve is still calloc'd
 * at gsolve_total, so its n0 region simply goes unused -- the per-individual
 * solve arrays are memory ON TOP of it, not instead of it.  An estimate that
 * ignores them undercounts, which is the direction that makes an
 * out-of-memory guard useless.
 *
 * op->indOwnAlloc is NOT the same as method="indLin"; it defaults to the
 * model's evid_ parser flag (dose-pushing models) and can be forced with
 * rxSolve(..., indOwnAlloc = TRUE).
 * --------------------------------------------------------------------------- */
#ifndef EVID_EXTRA_SIZE
#define EVID_EXTRA_SIZE 16
#endif

typedef struct {
  int64_t dbl;  /* doubles: solve + dose + ii + all_times + timeThread */
  int64_t i32;  /* ints:    evid + ix + idose                          */
} rx_ind_alloc;

/* Summed over every individual (nsub * nsim of them).  `nall` and `ndoses` are
   totals across all subjects for ONE simulation; the per-individual guard
   elements (+1) and the solve slack (EVID_EXTRA_SIZE) are charged per
   individual, matching rxAllocInd() exactly. */
static inline void rxFillIndAllocTotal(
  int     neq,
  int64_t nall,
  int64_t ndoses,
  int     nsub,
  int     nsim,
  rx_ind_alloc *out)
{
  int64_t nind = (int64_t)nsub * nsim;   /* individuals rxAllocInd() runs for */
  int64_t nat  = nall * nsim;            /* events across all of them         */
  int64_t nd   = ndoses * nsim;
  /* newSolve is neq * (nat + EVID_EXTRA_SIZE) per individual */
  out->dbl = (int64_t)neq * (nat + (int64_t)EVID_EXTRA_SIZE * nind) +
    /* newDose, newIi, newAT, newTT: each nat + 1 per individual */
    4 * (nat + nind);
  /* newEvid, newIx: each nat + 1 per individual; newIdose: nd + 1 */
  out->i32 = 2 * (nat + nind) + (nd + nind);
}

/* ---------------------------------------------------------------------------
 * rxDelayHistCap / rxLinCmtRateHistCap
 *
 * The two per-individual history buffers grow by DOUBLING rather than being
 * sized up front, so unlike everything above these cannot be mirrored from a
 * calloc expression: `delayHistCap` starts at 256 and doubles once per
 * accepted dense step, and how many of those a solve takes depends on
 * stiffness and tolerances, not on anything known before solving.
 *
 * These return a documented BOUND, not a mirror: the capacity the doubling
 * reaches at roughly one stored step per event, floored at the initial
 * allocation every individual takes as soon as it stores anything.  A stiff
 * solve taking many steps between outputs can still exceed it; an estimate
 * that guesses low is the useless kind, so round up rather than down.
 * --------------------------------------------------------------------------- */
static inline int64_t rxPow2AtLeast(int64_t n, int64_t start) {
  int64_t cap = start;
  while (cap < n && cap < ((int64_t)1 << 40)) cap *= 2;
  return cap;
}

/* Per individual, in DOUBLES.  n = events for that individual, nDelayState =
   the states delay() looks back on (op->nDelayState).  Stride is
   RX_DELAY_STRIDE(nDelayState) = 8*nDelayState + 3 (src/par_solve.cpp). */
static inline int64_t rxDelayHistCap(int64_t n, int nDelayState) {
  if (nDelayState <= 0) return 0;
  return rxPow2AtLeast(n, 256) * (8 * (int64_t)nDelayState + 3);
}

/* Per individual, in DOUBLES.  linCmtBRateSlot() grows to hold one row of
   `width` per output index (src/linCmt.cpp), starting at 64. */
static inline int64_t rxLinCmtRateHistCap(int64_t n, int width) {
  if (width <= 0) return 0;
  return rxPow2AtLeast(n, 64) * (int64_t)width;
}

#endif /* RXODE2_MEMORY_CALC_H */
