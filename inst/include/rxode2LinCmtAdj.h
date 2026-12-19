#ifndef RXODE2_LINCMT_ADJ_H
#define RXODE2_LINCMT_ADJ_H
/* Driver of the linCmt costate sweep (rxode2lincmt's linCmtAdjSweep) for one subject.
 *
 * (The two entry points are table slots 149-150 in rxode2ptr.h, as function pointers.)
 * Use: rxode2LinCmtAdjSet(cb, ctx) before a solve.  Every pure-linCmt subject then records its tape while
 * it solves; right after the forward solve cb(ind, id, ctx) runs on the solver thread and calls
 * rxode2LinCmtAdjGrad(ind, &req); the tape is freed afterwards.  rxode2LinCmtAdjSet(NULL, NULL) clears it
 * (also after an error).  All pointers are read only except grad, why and msg.
 *
 * Gradient: S = sum_o [ wPred_o * C_o + sum_e wLane_oe * dA_c(o)/dslot(lane_e) ], C = A_central / th[1]
 * (th[1] = v1, the central volume), over the cs parameters:
 *   grad[m] = sum_s pbar[s] dslot[s][m] + dose terms (below)
 * dslot[s*ncs+m] = d slot s / d cs_m (s in the theta layout p1 v1 [p2 p3 [p4 p5]] [ka]).
 * Second-order slot terms: lanes are A-level (dA_c/dslot, as wLane above), so an a'_l = dA_c/deta_l seed rides as
 * wLane_e = aSeed[o,l] dslot_e/deta_l.  The sweep freezes those weights; their own derivative is
 *   grad[set][m] += sum_o,l aSeed[set,o,l] sum_s g[o,s] d2slot[s,l,m]
 * (a contraction after the slot loop; aSeed entries equal to 0 add nothing, so an all-zero aSeed leaves grad
 * bit-identical to a request without these fields).  Only the slot part: derivatives of the dose records with
 * respect to eta (F, lag, rate, duration) are not included.
 * Dose records j (doseRec[j] = record index, doseInf[j] = 1 for an infusion) carry their own derivatives
 * over cs (arrays [nDose][ncs]; NULL = 0): dA (amount entering the compartment, bolus), dLag, dRate (the rate
 * the infusion runs at), dDur (its duration).
 * Not covered (why != 0, msg says why; nothing is returned in grad): time-varying slots (slotsTv), lag or
 * infusion modifiers on a steady-state dose, overlapping infusions, an observation record missing from the
 * tape, and the refusals of linCmtAdjSweep. */
#if defined(__cplusplus)
extern "C" {
#endif
struct rx_solving_options_ind_s;
typedef struct rxLcAdjReq_s {
  int ncmt, oral, trans;
  const double *th;
  int slotsTv;                       /* the caller says a slot varies in time: refused */
  int nSet;                          /* seed sets over the one tape (0 or 1 = one); */
                                     /* wPred, wLane and grad get a leading [nSet] */
  int nObs;
  const int *obsRow;
  const double *wPred;               /* [nSet][nObs] */
  int nLane;
  const int *lane;                   /* slot index of each eta lane */
  const double *wLane;               /* [nSet][nObs][nLane] */
  int ncs;
  const double *dslot;               /* [nSlot][ncs] */
  int nDose;
  const int *doseRec;
  const int *doseInf;
  const double *dA, *dLag, *dRate, *dDur;
  int nEta;                          /* second-order slot terms (all three NULL or nEta = 0: none): */
  const double *aSeed;               /* [nSet][nObs][nEta]  seed on a_l = dC/deta_l (its lane weights are */
                                     /*   aSeed * dslot_e/deta_l in wLane: the caller builds them, A level) */
  const double *g;                   /* [nObs][nSlot]  dA_c(o)/dslot_s: the lane values the weights multiply (A level, like wLane) */
  const double *d2slot;              /* [nSlot][nEta][ncs]  d(dslot_s/deta_l)/dcs_m */
  double *grad;                      /* out [nSet][ncs] */
  int why;                           /* out: 0 ok */
  const char *msg;                   /* out: reason when why != 0 */
} rxLcAdjReq;
typedef int (*rxLcAdjCb_t)(struct rx_solving_options_ind_s *ind, int id, void *ctx);
#if defined(__cplusplus)
}
#endif
#endif
