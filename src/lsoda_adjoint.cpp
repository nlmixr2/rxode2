// Exact discrete-adjoint driver for liblsoda (method="liblsodaadj", code 202):
// the exact reverse-mode transpose of liblsoda's Nordsieck multistep step map,
// filling the same rx__sens_<state>_BY_<param>__ columns as rk4s/dop853s/
// cvodesadj.  #included into par_solve.cpp (IN_PAR_SOLVE) so it sees calc_lhs/
// getSolve/rxEffNeq/the dydt globals and rk4s.cpp's luFactor/luSolveT.
//
// The transpose is a linear map in (J, F_p, h, el, nq), so per accepted step we
// record only (tn, h, nq, el[], converged y) and recompute J,F_p via calc_lhs;
// at an observation the costate is seeded by intdy^T on the bracketing step.
// Variable order/step and Adams<->BDF switches are handled automatically (el
// come from lsAdjElcoTab).  Interior event jumps chain Nordsieck
// segments via the re-init dual and the event jump dual dPhi/dy^T, with modeled
// f()/alag()/rate()/dur() dose-modifier duals accumulated into the parameter
// quadrature.  par_liblsodaadj runs subjects in parallel (thread_local
// buffers).
#ifdef IN_PAR_SOLVE

// recording hooks reuse liblsoda's common block (common.h, already #included by
// par_solve.cpp; no include guard, so do not re-include).

#include "rxStepRec.h"
// liblsoda's corrector coefficients el[1 .. nq + 1] of each method (1 Adams, 2 BDF) and order: constants (cfode), one
// table for every solve, so a recorded step points at its row
extern "C" void cfode(struct lsoda_context_t *ctx, int meth);
#ifdef CFODE_STATIC
// with the static tables the common block holds pointers, so the computing
// cfode() would write through them; point them at the tables instead
extern "C" void cfode_static(struct lsoda_context_t *ctx, int meth);
#define cfode cfode_static
#endif
struct lsAdjElcoT {
  double c[2][13][14];
  lsAdjElcoT() {
    std::unique_ptr<lsoda_common_t> cm(new lsoda_common_t());
    lsoda_context_t cx = {};
    cx.common = cm.get();
    for (int m = 0; m < 2; ++m) {
      cfode(&cx, m + 1);
      for (int q = 0; q < 13; ++q) for (int j = 0; j < 14; ++j)
        c[m][q][j] = q <= (m == 0 ? 12 : 5) ? cm->elco[q][j] : 0.0;
    }
  }
};
static inline const lsAdjElcoT &lsAdjElcoTab() { static const lsAdjElcoT t; return t; }
// One accepted step as the sweep reads it: the linearisation point + step metadata + the post-step transition (order
// change + scaleh) that stoda applied before the next step / before an observation interpolated in the step's interval.
// The steps live in the shared record (rxStepRec.h): step n is one block of k, [corrector iterates, the states at tn,
// lsMeta metadata], kEnd = where the block ends; lsAdjRec builds this view of it.
struct lsAdjSpan {
  const double *p = NULL;
  const double *data() const { return p; }
  const double &operator[](size_t i) const { return p[i]; }
};
struct lsAdjStep {
  double tn, h;               // end-time and step size actually USED (hu)
  int nq;                     // order USED (nqu)
  const double *el;           // el[1..nq+1] of the USED method and order (lsAdjElcoTab)
  lsAdjSpan y;                // converged base states at tn (yh[1][1..nBase])
  // transition applied AFTER update, BEFORE step n+1 (and before any obs interp):
  //   dOrder = nq_next - nq  (+1 order increase adds a Nordsieck row = acor*rInc,
  //            -1 decrease drops the top row, 0 none; a method switch capped by
  //            maxordn/maxords can drop several rows); then scaleh: yh[j]*=rh^(j-1).
  int dOrder;                 // nq_next - nq  (+1, 0, or <= -1)
  double rh;                  // scaleh factor h_next/h_used (1 = no step change)
  double rInc;                // order-increase new-row factor el[nq+1]/(nq+1)
  int nqNext;                 // order after transition (= order liblsoda's intdy uses)
  double hNext;               // h after transition (= h liblsoda's intdy uses)
  int meth;                   // method USED this step (1 Adams / 2 BDF); Adams<->BDF
                              // switches change el only (lsAdjElcoTab), so the
                              // transpose needs no special handling -- kept for the
                              // self-check to confirm switches are actually exercised.
  int seg;                    // segment index (a fresh liblsoda init starts a segment)
  int rec = 0;                // the place of the record it ran to: of two records at one time, whose covariates it read
  // the corrector as liblsoda executed it: nIt function evaluations at the iterates it[k] (nBase each;
  // it[0] the predicted state); chord: Newton passes through the matrix P of snapshot pIdx (else
  // functional iteration)
  int nIt = 0, pIdx = -1; bool chord = false;
  lsAdjSpan it;
};
static const size_t lsMeta = 13;   // tn, h, nq, nqNext, hNext, meth, seg, nIt, pIdx, chord, rh, rInc, rec
// P = I - hl0 J(t, y) as liblsoda built it (prja): the chord iteration's matrix until the next rebuild (a row of the
// record's J; pIdx: which row)
struct lsAdjP { double t, hl0; lsAdjSpan y; };
struct lsAdjRec {
  const rxStepRec &R; const size_t nb; const lsAdjElcoT &E;
  size_t nP() const { return R.J.size() / (nb + 2); }
  lsAdjP P(int i) const { const double *p = R.J.data() + (size_t)i * (nb + 2); return {p[0], p[1], {p + 2}}; }
  size_t size() const { return R.nStep(); }
  const double *meta(size_t n) const { return R.k.data() + R.kEnd[n] - lsMeta; }
  double tn(size_t n) const { return meta(n)[0]; }
  double hNext(size_t n) const { return meta(n)[4]; }
  int nq(size_t n) const { return (int)meta(n)[2]; }
  int nqNext(size_t n) const { return (int)meta(n)[3]; }
  lsAdjStep operator[](size_t n) const {
    const double *m = meta(n);
    lsAdjStep s;
    s.tn = m[0]; s.h = m[1]; s.nq = (int)m[2]; s.nqNext = (int)m[3]; s.hNext = m[4]; s.meth = (int)m[5];
    s.seg = (int)m[6]; s.nIt = (int)m[7]; s.pIdx = (int)m[8]; s.chord = m[9] != 0.0; s.rh = m[10]; s.rInc = m[11];
    s.rec = (int)m[12];
    s.dOrder = s.nqNext - s.nq; s.el = E.c[s.meth == 2][s.nq];
    s.y.p = m - nb; s.it.p = m - (size_t)(s.nIt + 1) * nb;
    return s;
  }
};
// A segment is a maximal run of accepted steps between liblsoda re-initialisations.
// liblsoda resets ctx->state=1 after every interior dose/reset, so the
// Nordsieck history restarts at order 1 with a fresh (t0,y0,h0) at each event -- the
// trajectory is a chain of segments joined by state jumps.
// A state-jump event at a segment start, reconstructed from the event table:
//   0 additive bolus (dPhi/dy=I) | 3 reset (y:=inits, dPhi/dy=0) | 8 ss=1 (y:=Y_ss(p),
//   dPhi/dy=0, adds lambda^T dY_ss/dp) | 5 replace (y[cmt]:=val, row cmt 0) |
//   6 multiply (y[cmt]*=factor) | 9 ss=2 (y += Y_ss_new) | 20 compartment off (y[cmt]:=its initial value, a constant) | 21 phantom (no map).  amt is the raw dose or value (modeled-F mu), amtF =
//   F*amt, the amount that lands (modeled-alag mu); pre is y[cmt] before a multiply, as the
//   solve kept it.
//   ni is the newind the forward pass saw at a bolus (1 = the first record).
//   rec: a bolus's own data record (its sorted position): the forward solve read the modeled alag() with that record's
//   covariates, whatever time the dose lands at.  amtFt: d(F*amt)/dt at the landing time through the covariates F reads
//   (not zero for an interpolated one): the landing time moves with a modeled lag, and F is read there.
#include "adjRecCtx.h"
#include "adjTanJump.h"
//   22 / 23: an infusion's start / stop of the record list (adjTanJump.h).
//   ss2: an ss = 2 bolus (read as the bolus it is here).
//   ssLag: an ss record (type 8 / 9) the lag moves as a whole.
//   ini: a reset's number (rk4sIniDx0()).
struct lsAdjEv {
  int type, cmt; double factor, amt, amtF; int ni = 2; double pre = 0.0; bool ss2 = false; int rec = -1;
  double amtFt = 0.0; bool ssLag = false; int ini = 0;
};

// an infusion window's term on a segment: window w (lsAdjWin) times a
struct lsAdjWB { int w; double a; };
typedef std::vector<lsAdjWB, rxAdjAlloc<lsAdjWB, true> > lsAdjWBV;   // the heap kind
struct lsAdjSeg {
  double h0;                  // the initial step
  double tP = 0.0;            // the start time (that of the reset, if one opened it), and the solver's own time there
  double tS = 0.0;
  // the place of the record it runs to, and how many doses and resets the solve had applied
  int rec = 0; size_t nHit = 0;
  double shift = 0.0;         // the model's clock there (ind->curShift)
  // read from the record's rxStepSeg when the sweep starts: start time (tP), [begin,end) steps, the state there
  // (post-event)
  double t0; size_t stepBegin, stepEnd; lsAdjSpan y0;
  // the events at this segment's start time (the interior events that opened it)
  std::vector<lsAdjEv> ev;   // those events in forward order (empty for seg 0 without one)
  // Infusion duals, one term per window, with the window's dR/dp and dF/dp rows of
  // its cmt as its dose read them (lsAdjWin):
  //   winR   in-window forcing mu += h*durMult*dR/dp*w[cmt] per step
  //          (1 for rate(), F*amt for dur());
  //   winF   dF forcing weight (raw amt/dur for dur() or a fixed dur);
  //   offWR  this segment STARTS at an infusion OFF boundary: transversality
  //          mu += offFac*dR/dp*lam[cmt], offFac = -F*amt/R*durMult;
  //   offWF  dF off-boundary weight (raw amt for rate() or a fixed rate).
  lsAdjWBV winR, winF, offWR, offWF;
  rxAdjHeapVec infRate;  // InfusionRate[0..nBase) at segment start
  rxAdjHeapVec stopAmt, stopRaw, offR;   // a net-zero tangent infusion stops here: the state jump -F*amt and -amt per cmt, the window's rate
  rxAdjHeapVec lagRec;   // per cmt: the sorted position of the record whose alag() moved that start/stop (-1: unknown)
  rxAdjHeapVec moveAmt, moveD0, moveCR, moveSrc, moveW;   // the stop-only copy of a fixed-rate window (an eta in f()) stops here: its bolus f(T) amt per cmt, the window length D0 and
                                           // the compartment whose f() moves the stop: mu -= (lam^T J[:,T]) bolus (D0 dF[src]/dp + CR dR[src]/dp)
  rxAdjHeapVec lagRate;  // rate change per cmt from a lagged infusion start/stop
                                // opening this segment -> mu += -dR*dlag/dp*lam[cmt].
  // what the model's right-hand side reads from the record state while this segment is integrated: the
  // compartments' on flags (a compartment switched off has d/dt = 0 and is read as 0) and the dose history
  // (tlast, tfirst, curDose, then per compartment, then dosenum): the reversal evaluates with them, not the end
  // of the solve's
  rxAdjHeapVec onS, doseS;
};
// window w's term on a segment: v[w] += a
static inline void lsAdjAddB(lsAdjWBV &v, int w, double a) {
  for (lsAdjWB &e : v) if (e.w == w) { e.a += a; return; }
  v.push_back({w, a});
}
// v[c] += x on a per-cmt infusion weight, allocated on first use
static inline void lsAdjAddW(rxAdjHeapVec &v, int nBase, int c, double x) {
  if (v.empty()) rxAdjAssign(v, nBase, 0.0);
  v[c] += x;
}

// What liblsoda keeps with its step record (rxStepRec::aux): the segments, the states before the events and, for a kept
// record (est: the last inner solve of a subject, replayed by the gradient solve at the same point), what the forward
// left in the subject
struct lsAux : rxStepAux {
  std::vector<lsAdjSeg> segs;
  // the state right before each record's events (kept when a lag time reads a direction: lagPair): time, sorted
  // position, state, infusion rates
  std::vector<double> preT; std::vector<int> preI; std::vector<std::vector<double> > preY, preR;
  std::vector<std::vector<int> > preOn;     // (and the on flags)
  // each modeled rate()/dur() start's F*amt as the forward solve read it (raw record, value)
  std::vector<int> amtI; std::vector<double> amtV;
  // of a kept record: the doses it applied, its reads of alag() and the covariates its initial conditions read
  // (rxAdjIniKeep())
  rxAdjLog log; rxAdjLagLog lagLog; std::vector<std::vector<double> > ini;
  std::shared_ptr<rxAdjRecList> jl;         // the list of them the sweep reverses (kept for its buffers)
  bool anyOff = false;                  // (lsAdjTlsT::anyOff of a kept record)
  std::vector<double> solve;            // the subject's solve table
  // the solver's position and dose-history words of the subject record, the infusion rates and compartment flags
  std::vector<uint64_t> words;
  std::vector<double> infRate, dose; std::vector<int> on;
  void clear() override { segs.clear(); preT.clear(); preI.clear(); preY.clear(); preR.clear();
    preOn.clear(); amtI.clear(); amtV.clear(); }
  size_t bytes() const override {
    size_t b = (preT.capacity() + solve.capacity() + words.capacity() + infRate.capacity() + dose.capacity()) * 8 +
      (preI.capacity() + on.capacity()) * sizeof(int) + segs.capacity() * sizeof(lsAdjSeg) +
      (preY.capacity() + preR.capacity()) * sizeof(std::vector<double>);
    for (const std::vector<double> &y : preY) b += y.capacity() * 8;
    for (const std::vector<double> &y : preR) b += y.capacity() * 8;
    for (const lsAdjSeg &S : segs) b += (S.infRate.capacity() + S.onS.capacity() + S.doseS.capacity()) * 8;
    return b;
  }
};

// Thread-local recording state (serial per subject; par is P6).
// (one thread_local object: each access to a thread_local from a shared library is a call, so a hook takes one reference)
struct lsAdjProbe;
struct lsAdjTlsT {
  bool active = false; int nbase = 0;
  bool mainRestart = false;   // a restart after a stiff stretch that did not take opt->stiffRestart
  rxStepRec *R = NULL; lsAux *A = NULL;  // the record being written or swept, and what liblsoda keeps with it
  size_t kHint = 0;                     // the size of the recent solves' k
  rx_solving_options_ind *ind = NULL;   // for the InfusionRate snapshot
  bool anyOff = false;                  // a compartment was switched off at some segment's start
  int curN = 0, curMiter = 0;
  bool passes = false;                  // record the corrector passes (a seeded solve, or the debugging switch)
  // rxode2AdjXComb: the model-state vectors of sets 0 .. xcN - 1 of the next pass are combinations of set xcSrc's block vectors
  int xcN = 0, xcSrc = -1, xcBlk = 0; std::vector<double> xcCoef;
  std::vector<char> tanCmt;   // the pair sweep's tangent states (see lsTanSet): no state kept before a record into one
  bool keepPre = false;       // keep the state before each record's events (lsAux::preT ..)
  rxAdjLog log;                             // the doses and resets it applied
  rxAdjLagLog lagLog;                       // its reads of alag()
  std::vector<double> key;                  // the solve's rxAdjSolveKey (scratch)
  lsAdjProbe *probe = NULL;                 // the resting states to displace (the second forward of a subject)
  double lip = 0.0;                         // that forward's largest |J_cc| in the current segment (0: not known)
};
RX_TLS_OBJ(static, lsAdjTlsT, lsAdjTls);

static int lsKeepLay[RXADJ_LAY_N] = {0};   // the layout of est's adjoint solve (rxode2AdjKeepCtl what = 1)
// the words of the subject record the forward writes (tlast .. tfirst, ixds, idx .. yj and the saved wh fields, the
// error and update flags, the extra-dose position, the low / high / prior / out times), as 8-byte words of the struct
// (word 86 is the timeThread pointer, a buffer of this solve: restoring a pointer kept from an earlier solve left the
// sweep reading freed memory -- a zero or garbage gradient after the next rxSolve moved the buffer)
static const int lsKeepWordRng[][2] = {{8, 12}, {32, 33}, {43, 56}, {59, 61}, {84, 86}, {87, 90}};
static_assert(sizeof(void *) != 8 ||   // (nothing is kept with 4-byte pointers: lsKeepSimple)
              (offsetof(rx_solving_options_ind, timeThread) == 86 * 8 &&
               offsetof(rx_solving_options_ind, idxLow) == 87 * 8 &&
               offsetof(rx_solving_options_ind, tout) == 89 * 8), "lsKeepWordRng: the kept words hold no pointer");
static void lsKeepSaveInd(lsAux &K, const rx_solving_options *op, rx_solving_options_ind *ind, int nBase) {
  K.words.clear();
  for (const int *r : lsKeepWordRng)
    for (int w = r[0]; w < r[1]; ++w) K.words.push_back(((const uint64_t *)ind)[w]);
  rxMemAssign(adjointSweep, K.infRate, ind->InfusionRate, ind->InfusionRate + nBase);
  rxMemAssign(adjointSweep, K.on, (size_t)nBase, 1);
  if (ind->on != NULL) for (int i = 0; i < nBase; ++i) K.on[(size_t)i] = ind->on[i];
  K.dose.clear();
  if (ind->tlastS != NULL) {
    const int nc = op->neq + op->extraCmt;
    rxMemAssign(adjointSweep, K.dose, lsAdjDoseLen(nc), 0.0);
    lsAdjDoseGet(ind, nc, K.dose.data());
  }
}
static void lsKeepLoadInd(const lsAux &K, const rx_solving_options *op, rx_solving_options_ind *ind, int nBase) {
  size_t k = 0;
  for (const int *r : lsKeepWordRng)
    for (int w = r[0]; w < r[1]; ++w) ((uint64_t *)ind)[w] = K.words[k++];
  std::copy(K.infRate.begin(), K.infRate.end(), ind->InfusionRate);
  if (ind->on != NULL) for (int i = 0; i < nBase; ++i) ind->on[i] = K.on[(size_t)i];
  if (ind->tlastS != NULL && !K.dose.empty()) lsAdjDoseSet(ind, op->neq + op->extraCmt, K.dose.data());
}
// a subject's covariates in a solve's key: a hash (FNV-1a, in two halves, each exact in a double) of every record's
// values, and how they are interpolated
static void lsKeyCov(std::vector<double> &key, const rx_solving_options *op, const rx_solving_options_ind *ind) {
  if (!op->do_par_cov || op->ncov <= 0 || ind->cov_ptr == NULL) return;
  uint64_t h = 14695981039346656037ULL;
  for (size_t q = 0; q < (size_t)op->ncov * (size_t)ind->n_all_times_orig; ++q) {
    uint64_t b; std::memcpy(&b, &ind->cov_ptr[q], sizeof(b));
    h = (h ^ b) * 1099511628211ULL; h ^= h >> 32;
  }
  for (double v : {(double)(h >> 32), (double)(h & 0xffffffffULL), (double)op->is_locf, (double)op->instant_backward})
    key.push_back(v);
  for (int k = 0; k < op->ncov; ++k) key.push_back((double)op->par_cov_interp[k]);
}
// what makes two solves of a subject the same one: the model, the state counts, the step control, the mixture component,
// the initial values, the subject's parameters, its covariates and its effective tolerances (its records and the other
// rxSolve() options are not compared: they are fixed until the next rxode2AdjKeepCtl(0, ..))
void rxAdjSolveKey(std::vector<double> &key, rx_solve *rx, const rx_solving_options *op,
                   const rx_solving_options_ind *ind) {
  key.clear();
  for (double v : {(double)std::hash<std::string>()(op->modNamePtr), (double)(op->neq + op->extraCmt),
                   (double)rxEffNeq(ind, op),   // (a narrower pred-model solve under setIndNeqOverride)
                   op->hmax2, op->HMIN, op->H0, (double)op->MXORDN, (double)op->MXORDS, (double)ind->mixest})
    key.push_back(v);
  for (int q = 0; op->inits != NULL && q < op->neq; ++q) key.push_back(op->inits[q]);
  for (int j = 0; j < rx->npars; ++j) {
    bool cov = false;   // (a covariate's value is the last record's: not a key)
    for (int k = 0; k < op->ncov && !cov; ++k) cov = op->par_cov[k] - 1 == j;
    key.push_back(cov || ind->par_ptr == NULL ? 0.0 : ind->par_ptr[j]);
  }
  lsKeyCov(key, op, ind);
  // the subject's tolerances as iniSubject makes them (its sticky tolFactor)
  for (const double *tol : {op->rtol2, op->atol2}) {
    for (int q = 0; tol != NULL && q < op->neq; ++q) key.push_back(min2(tol[q] * ind->tolFactor, maxAtolRtolFactor));
  }
}
// the subject's solve table span (the states of every record)
static size_t lsKeepSolveN(const rx_solving_options *op, const rx_solving_options_ind *ind) {
  int eff = rxEffNeq(ind, op);
  if (op->numLin > 0 && eff != op->neq) eff = op->neq;
  return (size_t)ind->n_all_times * (size_t)(eff + op->numLin);
}
// one record of a subject kept by lsKeepSimple(): a dose that is a plain, normal or fixed-rate/duration one
static bool lsKeepDoseOk(rx_solving_options_ind *ind, int i, int needSort) {
  int ev = getEvid(ind, ind->ix[i]);
  if (!isDose(ev)) return true;
  int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
  if (_wh0 > EVID0_REGULAR || _wh100 != 0) return false;
  if (_whI != EVIDF_NORMAL && _whI != EVIDF_INF_RATE && _whI != EVIDF_INF_DUR) return false;
  if (_whI == EVIDF_INF_RATE && (getIi(ind, ind->ix[i]) < 0.0 || (needSort & needSortF) != 0)) return false;
  return true;
}
// a subject with steady state, modeled lag / rate / duration, mtime(), a state lag, f() on a fixed-rate infusion or
// extra doses is not kept (its forward reorders or retimes events; replay keeps the sorted times iniSubject makes)
static bool lsKeepSimple(rx_solve *rx, const rx_solving_options *op, rx_solving_options_ind *ind) {
  if (sizeof(void *) != 8) return false;
  if (op->adjDlagOff >= 0 || !_lsSsAll.empty() || _lsSsKind != 0 || ind->extraDoseN[0] > 0) return false;
  if ((rx->needSort & needSortAlagState) != 0 || rx->nMtime > 0) return false;
  for (int i = 0; i < ind->n_all_times; ++i) {
    if (!lsKeepDoseOk(ind, i, rx->needSort)) return false;
  }
  return true;
}
// est's control of the kept forward records (rxStepRec.cpp): what = 0 size to sub subjects (0: the fit is over, all
// memory of the records is freed), 1 the adjoint layout of the solve (lay, NULL: off), 2 this thread's inner solves
// keep their record (sub 0 / 1), 3 subject sub may replay its record (lay non-NULL), 4 drop (sub < 0: all), 5 is
// subject sub's record kept, 6 its bytes, 7 did its last gradient solve replay.
// Inside a parallel loop only 2 and 5 may be called (each thread for the subject it solves); the others change or read
// every subject's record: from the main thread while no solve runs
extern "C" int rxode2AdjKeepCtl(int what, int sub, const int *lay) {
  if (what < 0 || what > 7) return -1;
  if (what >= 5) return rxStepKeepAsk(what, sub);
  if (what == 1 && lay != NULL) std::copy(lay, lay + RXADJ_LAY_N, lsKeepLay);
  rxStepKeepCtl(what, sub, lay);
  return 0;
}
// (retired: the two-pass form with known costate rows is gone; the call is kept for the pointer table and does nothing)
extern "C" void rxode2AdjKnownRows(int, int, int, const int *, const int *, const double *, int) {}

// From the K-set callback, for the pass it is about to return (the sweep on adjoints of the model states alone): the
// model-state vectors of seed sets 0 .. nRow - 1 are not swept; set k's is sum_l coef[k * nBlk + l] (seed set src's vector
// of declared block l).  Under the full Laplacian the Hessian-row adjoints are that combination of the log-determinant
// adjoints the gradient set carries anyway (w_k = sum_l H_kl rho_l).  A subject with a replace / multiply record sweeps
// them all the same (those maps act on one state of one block).  nRow <= 0 clears.
extern "C" void rxode2AdjXComb(int nRow, int src, int nBlk, const double *coef) {
  lsAdjTlsT &T = lsAdjTls;
  T.xcN = 0; T.xcSrc = -1; T.xcBlk = 0;
  if (nRow <= 0 || src < nRow || nBlk <= 0 || coef == NULL) return;
  T.xcN = nRow; T.xcSrc = src; T.xcBlk = nBlk;
  rxMemAssign(adjointSweep, T.xcCoef, coef, coef + (size_t)nRow * nBlk);
}

// n doubles of the record's k at pos, written in place (no zero fill); k grows when they would not fit
static inline size_t lsKPos(const rxStepRec &R) { return R.kEnd.empty() ? 0 : R.kEnd.back(); }
static inline double *lsKAt(rxStepRec &R, size_t pos, size_t n) {
  if (pos + n > R.k.size()) {
    const size_t m = (pos + n) + (pos + n) / 4;
    rxMemTag(adjointSweep, R.k.reserve(m));   // (exactly: resize() alone may double the buffer)
    rxMemResize(adjointSweep, R.k, m);
  }
  return R.k.data() + pos;
}
// the corrector's function evaluations of the step being tried (a new corrector, m = 0, drops the last one's)
extern "C" void lsAdjIter(struct lsoda_context_t *ctx, const double *y, int m) {
  lsAdjTlsT &T = *(lsAdjTlsT *)ctx->common->adjUser;
  if (!T.active) return;
  // An Adams step is limited to its stability region by at least this estimate (and the stiff method starts by it):
  // lsoda's own comes from the passes' differences and is lost near an equilibrium
  // (both: a pass that converges at rounding level leaves pdlast, which the limits read, as it was)
  if (T.lip > 0.0 && _rxC(meth) == 1) {
    if (_rxC(pdest) < T.lip) _rxC(pdest) = T.lip;
    if (_rxC(pdlast) < T.lip) _rxC(pdlast) = T.lip;
  }
  if (!T.passes) return;   // only a seeded solve (or the debugging switch) reverses the executed passes
  if (m == 0) { T.curN = 0; T.curMiter = _rxC(miter); }
  const size_t nb = (size_t)T.nbase;
  memcpy(lsKAt(*T.R, lsKPos(*T.R) + (size_t)T.curN * nb, nb), y + 1, nb * sizeof(double));
  ++T.curN;
}
extern "C" void lsAdjPrja(struct lsoda_context_t *ctx, const double *y) {
  lsAdjTlsT &T = *(lsAdjTlsT *)ctx->common->adjUser;
  if (!T.active || !T.passes) return;
  std::vector<double> &J = T.R->J;
  J.push_back(_rxC(tn)); J.push_back(_rxC(h) * _rxC(el)[1]);
  J.insert(J.end(), y + 1, y + 1 + T.nbase);
}

extern "C" int lsAdjIsActive(void) { return lsAdjTls.active ? 1 : 0; }
// the pair sweep's tangent states (a flag per base state): the sweep forms their dose jumps itself, so a record
// into one (the adjoint's copy of a tangent's dose in the same event table) is no event of the sweep
static std::vector<char> lsTanSet(int nBase) {
  std::vector<char> tan((size_t)(nBase > 0 ? nBase : 1), 0);
  if (rk4sSeedActive() && rk4sAdj().pairNDir > 0)
    for (int t : rk4sAdj().pairTan) if (t >= 0 && t < nBase) tan[(size_t)t] = 1;
  return tan;
}
static bool lsTanCmtIs(const std::vector<char> &tan, int c) {
  return c >= 0 && c < (int)tan.size() && tan[(size_t)c] != 0;
}
// the dose record of evid ev goes into a tangent state
static bool lsTanRec(const std::vector<char> &tan, int ev) {
  int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
  return lsTanCmtIs(tan, _cmt);
}
static bool lsDoseRec(const std::vector<char> &tan, int ev) { return isDose(ev) && !lsTanRec(tan, ev); }
// a dose record of the steady-state / modifier kind (evid >= 100, not a reset) into a state that is no tangent
static bool lsSsRec(const std::vector<char> &tan, int ev) { return ev != 3 && ev >= 100 && !lsTanRec(tan, ev); }
static bool lsInfCmtBad(const std::vector<char> &tan, int c) { return c < 0 || lsTanCmtIs(tan, c); }
// the state the solve reached at a record, before the record's events are applied
extern "C" void lsAdjPreEvent(double t, const double *y, int n, int rec) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active || !T.keepPre) return;
  if (T.ind != NULL && rec >= 0 && rec < T.ind->n_all_times &&
      lsTanRec(T.tanCmt, getEvid(T.ind, T.ind->ix[rec]))) return;
  T.A->preT.push_back(t); T.A->preI.push_back(rec); T.A->preY.emplace_back(y, y + n);
  if (T.ind != NULL) rxAdjAddPending(T.ind, T.A->preY.back());
  if (T.ind != NULL) T.A->preR.emplace_back(T.ind->InfusionRate, T.ind->InfusionRate + T.nbase);
  else T.A->preR.emplace_back();
  if (T.ind != NULL) T.A->preOn.emplace_back(T.ind->on, T.ind->on + T.nbase);
  else T.A->preOn.emplace_back();
}
// after a record's events: a modeled rate()/dur() start's F*amt, read as updateRate()/updateDur() read it (with this
// dose in the dose history, at its record and newind), for the window's weights
extern "C" void lsAdjPostEvent(int raw, double *y) {
  lsAdjTlsT &T = lsAdjTls;
  if (!T.active || T.ind == NULL || raw < 0) return;
  int _wh, _cmt, _wh100, _whI, _wh0; getWh(getEvid(T.ind, raw), &_wh, &_cmt, &_wh100, &_whI, &_wh0);
  if ((_whI != EVIDF_MODEL_RATE_ON && _whI != EVIDF_MODEL_DUR_ON) || _cmt < 0 || _cmt >= T.nbase) return;
  T.A->amtI.push_back(raw); T.A->amtV.push_back(getModeledInfusionAmt(T.ind, raw, _cmt, y));
}
extern "C" void *lsAdjUserPtr(void) { return &lsAdjTls; }   // the hooks' state (ctx->common->adjUser)

// where in the solve the segment s begins
static void lsAdjSegPlace(const lsAdjTlsT &T, lsAdjSeg &s) {
  s.shift = T.ind->curShift; s.rec = T.ind->idx; s.nHit = T.log.hits.size();
  // the solver restarts after a reset at an earlier time (handleEvid3()); the segment starts where the reset is
  if (s.nHit == 0 || s.shift == (T.A->segs.empty() ? 0.0 : T.A->segs.back().shift)) return;
  const rxAdjHit &h = T.log.hits.back();
  if (h.raw >= 0 && getEvid(T.ind, h.raw) == 3) s.tP = h.t;
}

// Called at every state==1 init (yh[1]=y0, yh[2]=h0*f(y0)) -- once at t0 and once
// after each interior event that reset the integrator -- opening a new segment.
extern "C" void lsAdjSetActive(int a) {
  lsAdjTlsT &T = lsAdjTls; T.active = (a != 0); }

// the open segment of the record ends with its last step
static void lsAdjSegClose(lsAdjTlsT &T) {
  rxStepRec &R = *T.R;
  if (T.A->segs.empty()) return;
  const bool any = R.nStep() > R.sn0;
  const double *m = any ? R.k.data() + lsKPos(R) - lsMeta : NULL;
  rxStepRecSegEnd(&R, any ? m[0] : R.sx0, any ? m - T.nbase : R.sy0.data(), T.nbase, 1);
}
extern "C" void lsAdjInitStep(struct lsoda_context_t *ctx) {
  lsAdjTlsT &T = *(lsAdjTlsT *)ctx->common->adjUser;
  if (_rxC(stiff) && !ctx->opt->stiffRestart) T.mainRestart = true;   // (also when paused: the solve is the same one)
  if (!T.active) return;   // paused (e.g. during a steady-state pre-solve)
  lsAdjSegClose(T);
  rxStepRecSegBegin(T.R, _rxC(tn), _rxC(yh)[1] + 1, T.nbase);
  lsAdjSeg s;
  s.tP = s.tS = _rxC(tn);
  if (T.ind != NULL) lsAdjSegPlace(T, s);
  s.h0 = _rxC(h);
  if (T.ind != NULL) rxAdjAssign(s.infRate, T.ind->InfusionRate, T.ind->InfusionRate + T.nbase);
  if (T.ind != NULL && T.ind->on != NULL) {
    rxAdjAssign(s.onS, (size_t)T.nbase, 1.0);
    for (int i = 0; i < T.nbase; ++i) if (!T.ind->on[i]) { T.anyOff = true; s.onS[i] = 0.0; }
  }
  if (T.ind != NULL && T.ind->tlastS != NULL) {
    const int nc = lsAdjNc(T.ind, &op_global);
    rxAdjAssign(s.doseS, lsAdjDoseLen(nc), 0.0);
    lsAdjDoseGet(T.ind, nc, s.doseS.data());
  }
  T.A->segs.push_back(std::move(s));
}

// Called after every accepted step.  At this point stoda has already run UPDATE +
// the post-step transition (methodswitch / orderswitch / scaleh), so _rxC(nq) /
// _rxC(h) / _rxC(el) describe the NEXT step -- we recover the USED order/step from
// _rxC(nqu) / _rxC(hu) and the USED el from lsAdjElcoTab, and read the transition off (nqu,hu) -> (nq,h).
extern "C" void lsAdjPushStep(struct lsoda_context_t *ctx) {
  lsAdjTlsT &T = *(lsAdjTlsT *)ctx->common->adjUser;
  if (!T.active) return;   // paused (e.g. during a steady-state pre-solve)
  rxStepRec &R = *T.R;
  const size_t nb = (size_t)T.nbase, k0 = lsKPos(R) + (size_t)T.curN * nb;   // (after this step's iterates)
  double *w = lsKAt(R, k0, nb + lsMeta), *m = w + nb;
  memcpy(w, _rxC(yh)[1] + 1, nb * sizeof(double));
  const int nq = _rxC(nqu), nqNext = _rxC(nq), meth = _rxC(mused);   // (order and method USED, order of the next step)
  m[0] = _rxC(tn); m[1] = _rxC(hu); m[2] = nq; m[3] = nqNext; m[4] = _rxC(h); m[5] = meth;
  m[6] = (double)R.seg.size();   // (the open segment: after the closed ones)
  m[7] = T.curN; m[8] = (double)(R.J.size() / (nb + 2)) - 1.0; m[9] = T.curMiter != 0;
  m[10] = m[4] / m[1];
  m[11] = nqNext - nq == 1 ? lsAdjElcoTab().c[meth == 2][nq][nq + 1] / (double)(nq + 1) : 0.0;
  m[12] = T.ind != NULL ? T.ind->idx : 0;
  R.kEnd.push_back(k0 + nb + lsMeta);
}

// ---- states at rest --------------------------------------------------------------
// The error test sees a state's own changes only: at or near an equilibrium (a dose with f() = 0, a baseline, a steady
// state until a covariate changes) every step and order passes, and the reversal of those steps is not accurate for the
// state's sensitivities.  A subject with such a state is solved again; in each segment where a state rests, a second
// lsoda context integrates (y, d), d the difference between the solution from a slightly displaced start and y, so that
// d (to first order the propagation of a sensitivity) has a say in step, order and method.  y itself follows the same
// step formula as before.
struct lsAdjProbe {
  std::vector<std::vector<int> > rest;      // per segment, in the order they open: its resting states
  std::vector<double> lip;                  // per segment: the largest |J_cc| (the Adams steps' stability)
  bool found = false;                       // some segment has one
  bool failed = false;                      // the displaced solve failed where the solution did not have to
  size_t seg = 0; bool on = false;          // segments opened so far; the current one is displaced
  double doseMax = 1.0;                     // the subject's largest dose: the scale of a sensitivity to f()
  int n = 0; _lsoda_f f = NULL; void *data = NULL;
  std::vector<double> z, zs, rtol, atol;
  double atolD = 0.0;
  struct lsoda_context_t ctx = {}; struct lsoda_opt_t opt = {};
  lsAdjProbe() {}
  lsAdjProbe(const lsAdjProbe &) = delete;
  lsAdjProbe &operator=(const lsAdjProbe &) = delete;
  ~lsAdjProbe() { if (ctx.common != NULL) lsoda_free(&ctx); }
};
static const double lsAdjProbeRel = 1e-4;   // the displacement, relative to the state (of a zero state: itself)

static int lsAdjProbeRhs(double t, double *z, double *dz, void *data) {
  lsAdjProbe &P = *(lsAdjProbe *)data;
  const int n = P.n;
  for (int i = 0; i < n; ++i) P.zs[i] = z[i] + z[n + i];
  P.f(t, P.zs.data(), dz + n, P.data);
  P.f(t, z, dz, P.data);   // (last: what the model leaves in the subject is of the solution)
  for (int i = 0; i < n; ++i) {
    dz[n + i] -= dz[i];
    if (!R_FINITE(dz[n + i])) dz[n + i] = 0.0;
    // (a difference is not resolved below the rounding error of what it is the difference of)
    P.atol[(size_t)n + i] = std::max(P.atolD, 16.0 * DBL_EPSILON * fabs(z[i]));
  }
  return 0;
}

// the start (state 1) of a segment with resting states: the displaced start and its tolerances
static bool lsAdjProbeStart(lsAdjProbe &P, struct lsoda_context_t *ctx, const double *y, const std::vector<int> &rest) {
  const int n = P.n = ctx->neq;
  P.f = ctx->function; P.data = ctx->data;
  rxMemAssign(adjointSweep, P.z, (size_t)2 * n, 0.0);
  rxMemAssign(adjointSweep, P.zs, (size_t)n, 0.0);
  rxMemAssign(adjointSweep, P.rtol, ctx->opt->rtol, ctx->opt->rtol + n);
  rxMemAssign(adjointSweep, P.atol, ctx->opt->atol, ctx->opt->atol + n);
  rxMemResize(adjointSweep, P.rtol, (size_t)2 * n);
  rxMemResize(adjointSweep, P.atol, (size_t)2 * n);
  double dMax = 0.0, aMin = R_PosInf;
  for (int c : rest) {
    // (unequal displacements: an equal one of coupled states can itself be at rest)
    const double w = 1.0 + 0.3 * fmod(0.618 * (c + 1), 1.0);
    const double d = lsAdjProbeRel * w * (y[c] != 0.0 ? fabs(y[c]) : 1.0);
    P.z[(size_t)n + c] = d;
    dMax = std::max(dMax, d);
  }
  // the tolerances of a sensitivity of the size of the dose, scaled to d
  for (int c : rest) aMin = std::min(aMin, P.atol[c]);
  P.atolD = std::max(aMin * dMax / P.doseMax, DBL_MIN / DBL_EPSILON);
  for (int i = 0; i < n; ++i) {
    P.rtol[(size_t)n + i] = std::max(P.rtol[i], 100.0 * DBL_EPSILON);
    P.atol[(size_t)n + i] = std::max(P.atolD, 16.0 * DBL_EPSILON * fabs(y[i]));
  }
  if (P.ctx.common != NULL) { lsoda_free(&P.ctx); P.ctx.common = NULL; }
  P.ctx.function = lsAdjProbeRhs; P.ctx.data = &P; P.ctx.neq = 2 * n; P.ctx.state = 1; P.ctx.error = NULL;
  P.opt = *ctx->opt; P.opt.rtol = P.rtol.data(); P.opt.atol = P.atol.data();
  if (!lsoda_prepare(&P.ctx, &P.opt)) return false;
  struct lsoda_common_t *c2 = P.ctx.common; const struct lsoda_common_t *c1 = ctx->common;
  c2->id = c1->id; c2->adjUser = c1->adjUser;
  c2->adjInit = c1->adjInit; c2->adjPush = c1->adjPush; c2->adjIter = c1->adjIter; c2->adjPrja = c1->adjPrja;
  return true;
}

// lsoda() of a recorded forward toward tout when the current segment is displaced (0: it is not, nothing done)
extern "C" int lsAdjProbeTo(struct lsoda_context_t *ctx, double *y, double *t, double tout) {
  lsAdjTlsT &T = *(lsAdjTlsT *)ctx->common->adjUser;
  if (!T.active || T.probe == NULL) return 0;
  lsAdjProbe &P = *T.probe;
  if (ctx->state == 1) {
    const size_t s = P.seg++;
    T.lip = s < P.lip.size() ? P.lip[s] : 0.0;
    P.on = s < P.rest.size() && !P.rest[s].empty() && lsAdjProbeStart(P, ctx, y, P.rest[s]);
  }
  if (!P.on) return 0;
  P.opt.itask = ctx->opt->itask; P.opt.tcrit = ctx->opt->tcrit;
  std::copy(y, y + P.n, P.z.begin());
  lsoda(&P.ctx, P.z.data(), t, tout);
  if (P.ctx.state <= 0) P.failed = true;
  std::copy(P.z.begin(), P.z.begin() + P.n, y);
  ctx->state = P.ctx.state;
  if (P.ctx.error != NULL) { if (ctx->error != NULL) free(ctx->error); ctx->error = P.ctx.error; P.ctx.error = NULL; }
  return 1;
}

// Whether the steps of segment S are too long for a displacement of state c while c itself says nothing about it: it
// has moved by less than 1 / few of what the displacement would have.  The displacement decays at a rate up to r (what
// is coupled to c has slower modes); tJump is the last time it got a new one, so that a fast mode is gone long after
// it.  The error of a step of order q for the worst mode, max_l exp(-l tau) (l h)^(q + 1) / (q + 1), is compared with
// few times the tolerance
static bool lsAdjRestBlind(const lsAdjRec &ST, const lsAdjSeg &S, int c, double r, double tJump, double rtol) {
  const double few = 100.0, top = fabs(S.y0[c]) / few;
  for (size_t k = S.stepBegin; r > 0.0 && k < S.stepEnd; ++k) {
    const lsAdjStep &st = ST[k];
    const double dy = fabs(st.y[c] - S.y0[c]), h = fabs(st.h), q1 = st.nq + 1, tau = std::max(st.tn - h - tJump, 0.0);
    if (dy > top) return false;
    const double l = r * tau > q1 ? q1 / tau : r;
    const bool still = dy <= top * std::min(l * fabs(st.tn - S.t0), 1.0);
    if (still && exp(-l * tau) * pow(l * h, q1) / q1 > few * rtol) return true;
  }
  return false;
}

// What lsAdjRestFind() carries from segment to segment
struct lsAdjRestScan {
  rx_solving_options_ind *ind; const int nBase, np; lsAdjProbe &P;
  // the states with a nonzero sensitivity so far, from the initial conditions, dose records, F_p and, through J, each
  // other
  std::vector<char> live;
  // |J| of the segment; the last time a state's sensitivities may have jumped without the state (its doses, the start, a
  // reset)
  std::vector<double> J, tJump;
  lsAdjRestScan(rx_solving_options_ind *i, int nBase_, int np_, const double *dx0, double t0, lsAdjProbe &p) :
    ind(i), nBase(nBase_), np(np_), P(p), live((size_t)nBase_, 0), J((size_t)nBase_ * nBase_),
    tJump((size_t)nBase_, t0) {
    if (dx0 != NULL) reach(dx0);
  }
  void reach(const double *d) {   // d: nBase x np derivatives to the parameters
    for (int q = 0; q < nBase * np; ++q) if (d[q] != 0.0) live[(size_t)(q / np)] = 1;
  }
  void dosed(int raw, double t0) {   // a dose record (raw < 0: one the model pushed) before the segment from t0
    const int ev = getEvid(ind, raw);
    if (isObs(ev) || !isDose(ev)) return;
    if (ev == 3) { std::fill(tJump.begin(), tJump.end(), t0); return; }
    int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
    if (_cmt < 0 || _cmt >= nBase) return;
    live[(size_t)_cmt] = 1; tJump[(size_t)_cmt] = t0;
    const double a = fabs(getDose(ind, raw));
    if (R_FINITE(a)) P.doseMax = std::max(P.doseMax, a);
  }
  void doses(double from, double to, double t0) {   // the records in (from, to]
    for (int i = 0; i < ind->n_all_times; ++i) {
      const double ti = ind->timeThread[ind->ix[i]];
      if (ti > from && ti <= to) dosed(ind->ix[i], t0);
    }
    for (int k = 0; k < ind->extraDoseN[0]; ++k) {
      const double ti = getAllTimes(ind, -1 - k);
      if (ti > from && ti <= to) dosed(-1 - k, t0);
    }
  }
  template <class EV> void jacMax(size_t sg, const lsAdjSeg &S, const lsAdjStep &L, EV &evalJ) {
    std::fill(J.begin(), J.end(), 0.0);   // |J| at the segment's start and end (its last step L)
    for (int e = 0; e < 2; ++e) {
      const double *fx, *fp;
      evalJ(e ? L.tn : S.t0, e ? L.y.data() : S.y0.data(), &fx, &fp);
      for (size_t q = 0; q < J.size(); ++q) J[q] = std::max(J[q], fabs(fx[q]));
      reach(fp);
    }
    for (int c = 0; c < nBase; ++c) P.lip[sg] = std::max(P.lip[sg], J[(size_t)c * nBase + c]);
  }
  void spread() {   // live through J
    for (bool more = true; more;) {
      more = false;
      for (int i = 0; i < nBase; ++i) for (int j = 0; j < nBase && !live[i]; ++j)
        if (live[j] && J[(size_t)i * nBase + j] != 0.0) { live[i] = 1; more = true; }
    }
  }
  void rests(size_t sg, const lsAdjRec &ST, const lsAdjSeg &S, const double *rtol) {
    for (int c = 0; c < nBase; ++c) {
      double r = 0.0;   // the response to a displacement of c
      for (int i = 0; i < nBase; ++i) r = std::max(r, J[(size_t)i * nBase + c]);
      if (live[c] && lsAdjRestBlind(ST, S, c, r, tJump[c], rtol[c])) P.rest[sg].push_back(c);
    }
    // (what a resting state feeds is moved by its sensitivities only)
    for (int c : P.rest[sg]) for (int i = 0; i < nBase; ++i)
      if (J[(size_t)i * nBase + c] != 0.0) tJump[(size_t)i] = std::max(tJump[(size_t)i], S.t0);
    P.found = P.found || !P.rest[sg].empty();
  }
};

// The states of each segment that a sensitivity can reach and whose rest leaves its steps unchecked (lsAdjRestBlind(),
// at the rate at which the right-hand side answers a displacement; the rest may end within the segment).
template <class EV, class EN>
static void lsAdjRestFind(lsAdjTlsT &T, rx_solving_options_ind *ind, int nBase, int np, const double *rtol,
                          const double *dx0, EV evalJ, EN enter, lsAdjProbe &P) {
  const std::vector<lsAdjSeg> &SG = T.A->segs;
  const lsAdjRec ST{*T.R, (size_t)nBase, lsAdjElcoTab()};
  rxMemAssign(adjointSweep, P.rest, SG.size(), std::vector<int>());
  rxMemAssign(adjointSweep, P.lip, SG.size(), 0.0);
  lsAdjRestScan scan(ind, nBase, np, dx0, SG.empty() ? 0.0 : SG[0].t0, P);
  double upTo = R_NegInf;
  for (size_t sg = 0; sg < SG.size(); ++sg) {
    const lsAdjSeg &S = SG[sg];
    // (data whose time restarts at a reset: every dose counts from there on)
    const double tEnd = sg > 0 && S.t0 < SG[sg - 1].t0 ? R_PosInf : std::max(upTo, S.t0 + 1e-8);
    scan.doses(upTo, tEnd, S.t0);
    upTo = tEnd;
    if (S.stepBegin >= S.stepEnd) continue;
    enter((int)sg);
    scan.jacMax(sg, S, ST[S.stepEnd - 1], evalJ);
    scan.spread();
    scan.rests(sg, ST, S, rtol);
  }
}

// ---- stability of the transpose -------------------------------------------------
// The transpose of a step has the spectrum of the step.  An Adams step on a fast state
// below atol (h J_ii ~ -10) passes LSODA's error and stiffness tests, whose weighted
// norms ignore that state, while it is an unstable map on it; over many such steps the
// exact transpose amplifies that mode without bound and the sensitivities are far from
// the solution's (forward sensitivities, finite differences).  Per diagonal entry of J
// (a decoupled mode, invariant under the scaling of the states), a step with h J_ii
// below the real stability limit of its method and order adds the log of its scalar
// step's spectral radius to the mode's growth; above lsAdjGrowMax the subject is solved
// with dop853s instead.  A few such steps late in a dosing interval (growth < 1e2 on
// theo-like data) are reversed correctly and keep liblsodaadj.
//
// The scalar Nordsieck step at x = h lambda (order q, el[1..q+1]): PREDICT (Pascal),
// the converged corrector acor = (x zp0 - zp1) / (1 - x el1), rows += el acor; its
// spectral radius from its 2^nSq-th power (normalised squarings).
static double lsAdjStepRho(int q, const double *el, double x, int nSq) {
  const int n = q + 1;
  double P[14 * 14] = {0.0}, C[14 * 14], M[14 * 14];
  for (int j = 0; j < n; ++j) { P[j] = 1.0; for (int i = 1; i <= j; ++i) P[i * n + j] = P[i * n + j - 1] + P[(i - 1) * n + j - 1]; }
  const double d = 1.0 - x * el[1], g0 = x / d, g1 = -1.0 / d;
  for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) C[i * n + j] = P[i * n + j] + el[i + 1] * (g0 * P[j] + g1 * P[n + j]);
  double lg = 0.0;
  for (int s = 0; s <= nSq; ++s) {
    double mx = 0.0;
    for (int k = 0; k < n * n; ++k) mx = std::max(mx, fabs(C[k]));
    if (mx == 0.0) return 0.0;
    for (int k = 0; k < n * n; ++k) C[k] /= mx;
    lg += log(mx) / ldexp(1.0, s);
    if (s == nSq) break;
    for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) { double a = 0.0; for (int k = 0; k < n; ++k) a += C[i * n + k] * C[k * n + j]; M[i * n + j] = a; }
    std::copy(M, M + n * n, C);
  }
  return exp(lg);
}
// The real stability limit a of a method and order (stable for -a < x <= 0; infinity
// when stable on the whole negative axis, as BDF and Adams orders 1-2), once per thread
// per (order, el1), i.e. per LSODA method and order.
struct lsAdjLimCache { struct Lim { int q; double el1, a, xu; bool hasXu; } c[32]; int n = 0; };
static double lsAdjStabLimit(int q, const double *el, lsAdjLimCache &lc) {
  for (int i = 0; i < lc.n; ++i) if (lc.c[i].q == q && lc.c[i].el1 == el[1]) return lc.c[i].a;
  const double rhoMax = 1.0 + 1e-3;
  double a = R_PosInf, xs = 0.0;
  for (double x = -1e-2; x > -1e8; x *= 1.5) {
    if (lsAdjStepRho(q, el, x, 16) <= rhoMax) { xs = x; continue; }
    double xu = x;   // bisect between the last stable and the first unstable point
    for (int it = 0; it < 40; ++it) { double m = 0.5 * (xs + xu); if (lsAdjStepRho(q, el, m, 16) <= rhoMax) xs = m; else xu = m; }
    a = -xs;
    break;
  }
  if (lc.n < 32) lc.c[lc.n++] = {q, el[1], a, 0.0, false};
  return a;
}
// The step-rho verdict of an Adams step on a mode with x = h J_ii < -x0 (rho > rhoU: unstable) is monotone in x
// (scanned for every order), so it is a threshold: the largest x of the unstable side, found once per (order, el1) by
// bisection down to adjacent doubles: `x <= xu` is lsAdjStepRho(q, el, x, 10) > rhoU (but for the rounding noise of
// lsAdjStepRho within a few ulp of xu).
static double lsAdjRhoThreshold(int q, const double *el, double x0, double rhoU, lsAdjLimCache &lc) {
  lsAdjStabLimit(q, el, lc);   // (makes the entry)
  int k = -1;
  for (int i = 0; i < lc.n; ++i) if (lc.c[i].q == q && lc.c[i].el1 == el[1]) k = i;
  if (k >= 0 && lc.c[k].hasXu) return lc.c[k].xu;
  double xu = -R_PosInf, xs = 0.0;   // xs: last stable point, xu: unstable point (or -Inf: none found)
  if (lsAdjStepRho(q, el, -x0, 10) > rhoU) xu = -x0;
  else {
    xs = -x0;
    for (double x = -x0 * 1.01; x > -1e9; x *= 1.01) {
      if (lsAdjStepRho(q, el, x, 10) <= rhoU) { xs = x; continue; }
      xu = x;
      break;
    }
    while (R_FINITE(xu) && std::nextafter(xs, -R_PosInf) != xu) {
      const double m = 0.5 * (xs + xu);
      if (lsAdjStepRho(q, el, m, 10) <= rhoU) xs = m; else xu = m;
    }
  }
  if (k >= 0) { lc.c[k].xu = xu; lc.c[k].hasXu = true; }
  return xu;
}
static lsAdjLimCache &lsAdjLimTls() { static thread_local lsAdjLimCache lc; return lc; }
static double lsAdjStabLimit(int q, const double *el) { return lsAdjStabLimit(q, el, lsAdjLimTls()); }
static const double lsAdjGrowMax = 1e4;

// ---- self-check report (RX_LSADJ_SELFCHECK) -------------------------------------
// R's API is not thread safe, so a subject solved on a worker thread keeps its report
// lines here (under a critical section) and the main thread prints them after the solve.
#include <cstdarg>
#include <string>
static std::string lsAdjSelfCheckBuf;
static void lsAdjSelfCheckAdd(const char *fmt, ...) R_PRINTF_FORMAT(1, 2);
static void lsAdjSelfCheckAdd(const char *fmt, ...) {
  char line[512];
  va_list args;
  va_start(args, fmt);
  vsnprintf(line, sizeof(line), fmt, args);
  va_end(args);
#ifdef _OPENMP
#pragma omp critical(lsAdjSelfCheck)
#endif
  {
    try { lsAdjSelfCheckBuf += line; } catch (...) {}   // out of memory drops the line; never throw out of the region
  }
}
// print and clear the kept report; a no-op inside a parallel region (a later serial call prints it)
static void lsAdjSelfCheckFlush(void) {
  if (omp_in_parallel()) return;
  std::string out;
#ifdef _OPENMP
#pragma omp critical(lsAdjSelfCheck)
#endif
  {
    out.swap(lsAdjSelfCheckBuf);
  }
  if (!out.empty()) REprintf("%s", out.c_str());
}

// ---- the Jacobian companion --------------------------------------------------------
// With a Jacobian companion registered (rxode2AdjJacSet) a step's linearization is one companion call: every
// nonzero dF/dy, dF/dp entry, the dose / initial-condition rows and (on request) the outputs' gradients.  The
// seeded sweep on adjoints of the model states alone (lsAdjX) reads its entries; the dense blocks the event
// code of the base layout reads are filled from them (fill, dense).
#include <deque>
#include <list>
#include <memory>
#include <functional>
#include <mutex>
#include <atomic>
#include <type_traits>
#ifndef _WIN32
#include <dlfcn.h>
#else
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#endif
extern "C" int rxAdjJacGet(t_dydt *fn, int *nComp, const int **row, const int **col);
// sweeps that got a block of subject-level values of their own, and those whose companion filled it (a test reads
// the counts, or switches the block off)
static std::atomic<int> lsAdjScCount(0);
static std::atomic<int> lsAdjScFilled(0);
static std::atomic<bool> lsAdjScOff(false);
extern "C" SEXP _rxode2_rxAdjScCtl(SEXP off, SEXP reset) {
  if (TYPEOF(off) == LGLSXP) lsAdjScOff = Rf_asLogical(off) == TRUE;
  if (Rf_asLogical(reset) == TRUE) { lsAdjScCount = 0; lsAdjScFilled = 0; }
  SEXP ret = Rf_allocVector(INTSXP, 2);
  INTEGER(ret)[0] = lsAdjScCount.load();
  INTEGER(ret)[1] = lsAdjScFilled.load();
  return ret;
}
struct lsAdjSp {
  struct Ent { int k, a, b; };            // diagonal: (col local a, row local b); coupling: (col local a, row node b); by row: (target a: state, or nB + parameter)
  bool on = false;
  int nB = 0, np = 0, nz = 0, nComp = 0, cSub = 0, nJ = 0;   // nB: the companion's base states (the leading states of the solve); nJ: its Jacobian states
  // rows of the second block at RXADJ_DROW + b (b: dF, dlag, drate, dx0): entry (state, parameter) of that dose /
  // initial-condition block, scattered into the lhs-style dense blocks (fill); gate: the buffer slot that
  // switches the rows no step reads (outputs, initial values) on, -1: the companion has none
  struct Ds { int k, b, i; };
  std::vector<Ds> ds;
  int gate = -1;
  t_dydt fn = NULL;
  rx_solving_options_ind *ind = NULL;
  std::vector<int> onv, rowPtr, rowMid, diagK;   // rowMid: the first entry of a row on a parameter (the entries on states come first)   // diagK: the entry dF_c/dy_c (-1: zero)
  std::vector<Ent> rw;
  std::vector<double> buf, out, ir;
  // a dosing modifier's row (lsAdjPr reads them) out of range
  bool badModRow(const rk4sAdjSt &As, const int *q) const {
    const int j = q[0] - RXADJ_MROW;
    return j / RXADJ_MSTEP > 3 || j % RXADJ_MSTEP >= nB * (As.h2Nh + 3) || q[1] < nB || q[2] < q[1] || q[2] >= nB + As.h2Nh || q[3] < 0;
  }
  // a dose / initial-condition row out of range
  bool badDoseRow(const int *q) const {
    if (q[0] == RXADJ_DROW + 4) return q[1] < 0 || q[2] < nB || q[2] >= nB + np || q[3] < 0;   // (the time rows: flat)
    const int nRow = (q[0] == RXADJ_DROW + 2 ? 2 : 1) * nB;   // (drate: a rate() and a dur() row per state)
    return q[0] > RXADJ_DROW + 4 || q[1] < 0 || q[1] >= nRow || q[2] < nB || q[2] >= nB + np || q[3] < 0;
  }
  // the dose / initial-condition rows into ds; the number of states every call evaluates (-1: a row out of range)
  int jacDoseRows(const rk4sAdjSt &As) {
    int nUng = 0;   // the states every call evaluates come first
    for (size_t e = 0; e < As.h2.size() / 4; ++e) {
      const int *q = &As.h2[4 * e];
      if (q[0] >= RXADJ_MROW) {   // the dosing modifiers' rows, on request
        if (badModRow(As, q)) return -1;
        continue;
      }
      if (q[0] >= RXADJ_DROW) {
        if (badDoseRow(q)) return -1;
        ds.push_back({q[3], q[0] - RXADJ_DROW, q[1] * np + q[2] - nB});
        if (q[0] == RXADJ_DROW + 4) nT = std::max(nT, ds.back().i + 1);
      }
      if (q[0] < As.h2Nb || (q[0] >= RXADJ_DROW && q[0] < RXADJ_MROW)) nUng = std::max(nUng, q[3] + 1);
    }
    return nUng;
  }
  // every Jacobian entry is a base-state row and a state or parameter column with a value slot
  bool jacEntriesOk(const int *row, const int *col, const std::vector<int> &val) const {
    for (int k = 0; k < nz; ++k) if (row[k] < 0 || row[k] >= nB || col[k] < 0 || col[k] >= nB + np || val[k] < 0) return false;
    return true;
  }
  // the Jacobian's value slots and the companion's state counts; false when the layout is not usable
  bool jacLayout(const int *row, const int *col, int nBase, std::vector<int> &val) {
    const rk4sAdjSt &As = rk4sAdj();
    rxMemResize(adjointSweep, val, nz);
    for (int k = 0; k < nz; ++k) val[k] = As.jacVal.empty() ? k : As.jacVal[k];
    nJ = 0; int nH = 0;
    for (int k = 0; k < nz; ++k) nJ = std::max(nJ, val[k] + 1);
    for (size_t e = 0; e < As.h2.size() / 4; ++e) nH = std::max(nH, As.h2[4 * e + 3] + 1);
    nB = nComp - nJ - nH;
    if (nB <= 0 || nB > nBase) return false;
    const int nUng = jacDoseRows(As);
    if (nUng < 0) return false;
    gate = nH > nUng ? nB + nJ + nUng : -1;
    return jacEntriesOk(row, col, val);
  }
  // the diagonal entries and the entries by row
  void rowEntries(const int *row, const int *col, const std::vector<int> &val) {
    rxMemAssign(adjointSweep, diagK, nB, -1);
    for (int k = 0; k < nz; ++k) if (row[k] == col[k]) diagK[row[k]] = val[k];
    rxMemAssign(adjointSweep, rowPtr, nB + 1, 0);
    for (int i = 0; i < nB; ++i) {
      for (int k = 0; k < nz; ++k) if (row[k] == i) rw.push_back({val[k], col[k], 0});
      rowMid.push_back((int)(std::stable_partition(rw.begin() + rowPtr[i], rw.end(), [&](const Ent &e) { return e.a < nB; }) - rw.begin()));
      rowPtr[i + 1] = (int)rw.size();
    }
  }
  // The companion's own block of subject-level values (rxode2's per-subject cache of its parameter-only lines, the
  // exp() of a parameter sum among them): the companion is never the solved model, so nothing enables it or
  // points the individual at a block of its own.  The block is new for every sweep (parameters do not change in
  // it); the companion's enable and size functions are found by the name of its dydt().
  std::vector<double> scD;
  std::vector<int> scI;
  int scN = 0;
  bool scFilled = false;
  // the enable and size functions of the companion that fn is the dydt() of, found by its symbol name (rx_<md5>__dydt:
  // a library of the same name is the same code); the last answer is kept, dlopen/dlsym are not for every sweep
  typedef void (*t_scEn)(int);
  typedef int (*t_scSz)(void);
  // the library of f and the prefix of its generated functions (nothing: not a model's dydt())
  struct ScLib { std::string pre, key, file; void *mod = NULL; };
  static bool scLocate(t_dydt f, ScLib &L) {
#ifndef _WIN32
    Dl_info di;
    if (!dladdr((void *)f, &di) || di.dli_sname == NULL || di.dli_fname == NULL) return false;
    const std::string nm = di.dli_sname;
    if (nm.size() <= 4 || nm.compare(nm.size() - 4, 4, "dydt") != 0) return false;
    L.pre = nm.substr(0, nm.size() - 4); L.key = nm; L.file = di.dli_fname;
    return true;
#else
    // no symbol name for an address here: the model's library is rx_<md5>_<arch>.dll and its functions are
    // prefixed rx_<md5>_<arch>_ (rxode2's libname and prefix)
    HMODULE hm = NULL;
    if (!GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                            (LPCSTR)f, &hm) || hm == NULL) return false;
    char path[MAX_PATH];
    if (GetModuleFileNameA(hm, path, MAX_PATH) == 0) return false;
    std::string base = path;
    const size_t sl = base.find_last_of("\\/");
    if (sl != std::string::npos) base = base.substr(sl + 1);
    const size_t dt = base.find_last_of('.');
    if (dt != std::string::npos) base = base.substr(0, dt);
    if (base.compare(0, 3, "rx_") != 0) return false;
    L.pre = base + "_"; L.key = L.pre; L.mod = (void *)hm;
    return true;
#endif
  }
  static void scSymbols(const ScLib &L, t_scEn &en, t_scSz &sz) {
    en = NULL; sz = NULL;
    const std::string e = L.pre + "subjConstEnable", z = L.pre + "subjConstSize";
#ifndef _WIN32
    void *h = dlopen(L.file.c_str(), RTLD_NOW | RTLD_NOLOAD);
    if (h == NULL) return;
    en = (t_scEn)dlsym(h, e.c_str());
    sz = (t_scSz)dlsym(h, z.c_str());
    dlclose(h);
#else
    en = (t_scEn)GetProcAddress((HMODULE)L.mod, e.c_str());
    sz = (t_scSz)GetProcAddress((HMODULE)L.mod, z.c_str());
#endif
  }
  // gen: the solve's generation, given to the companion's enable function only when it changes, under the lock
  // (every sweep of a solve runs this before its first companion call, so no thread reads the companion's
  // generation while another writes it)
  static bool scFind(t_dydt f, int gen, t_scEn &en, t_scSz &sz) {
    en = NULL; sz = NULL;
    ScLib L;
    if (!scLocate(f, L)) return false;
    static std::mutex mtx;
    static std::string lastNm;
    static t_dydt lastF = NULL;
    static t_scEn lastEn = NULL;
    static t_scSz lastSz = NULL;
    static int lastGen = -1;
    std::lock_guard<std::mutex> lk(mtx);
    if (f != lastF || L.key != lastNm) {
      lastF = f; lastNm = L.key; lastGen = -1;
      scSymbols(L, lastEn, lastSz);
    }
    if (lastEn != NULL && lastGen != gen) {
      lastEn(gen);
      lastGen = gen;
    }
    en = lastEn; sz = lastSz;
    return en != NULL && sz != NULL;
  }
  void scSetup() {
    scN = 0;
    if (lsAdjScOff.load()) return;
    t_scEn en = NULL;
    t_scSz sz = NULL;
    if (!scFind(fn, getRxSolve_()->subjConstGen, en, sz) || sz() <= 0) return;
    scN = sz();
    scFilled = false;
    lsAdjScCount++;
    rxMemAssign(adjointSweep, scD, scN, 0.0);
    rxMemAssign(adjointSweep, scI, RX_SC_IHEAD, 0);
  }
  bool init(rx_solving_options_ind *ind_, int cSub_, int nBase, int np_, int mainNeq) {
    const int *row = NULL, *col = NULL;
    nz = rxAdjJacGet(&fn, &nComp, &row, &col);
    np = np_; ind = ind_; cSub = cSub_;
    if (nz <= 0 || fn == NULL) return false;
    std::vector<int> val;
    if (!jacLayout(row, col, nBase, val)) return false;
    rowEntries(row, col, val);
    setOwners(rk4sAdj());
    rxMemAssign(adjointSweep, buf, nComp, 0.0); rxMemAssign(adjointSweep, out, nComp, 0.0); rxMemAssign(adjointSweep, ir, nComp, 0.0); rxMemAssign(adjointSweep, onv, nComp, 1);
    for (int i = 0; i < std::min(nB, mainNeq); ++i) onv[i] = ind->on[i];
    scSetup();
    return on = true;
  }
  // Without a registered companion: the same tables over an expansion's dense Jacobian lhs, every (i, j) and
  // (i, p) an entry; dfn fills them (J row-major with F_p appended to each row) at (t, y)
  std::function<void(double, const double *, double *)> dfn;
  bool initDense(rx_solving_options_ind *ind_, int cSub_, int nBase, int np_, std::function<void(double, const double *, double *)> f) {
    ind = ind_; cSub = cSub_; np = np_; nB = nBase; gate = -1;
    const int nx = nBase * nBase;   // the entries: J by rows, then F_p by rows
    nJ = nBase * (nBase + np); nz = nJ; nComp = nB + nJ;
    rxMemAssign(adjointSweep, diagK, nB, -1); rxMemAssign(adjointSweep, rowPtr, nB + 1, 0);
    rw.clear(); rowMid.clear(); ds.clear();
    for (int i = 0; i < nB; ++i) {
      for (int j = 0; j < nBase; ++j) rw.push_back({i * nBase + j, j, 0});
      rowMid.push_back((int)rw.size());
      for (int q = 0; q < np; ++q) rw.push_back({nx + i * np + q, nBase + q, 0});
      rowPtr[i + 1] = (int)rw.size(); diagK[i] = i * nBase + i;
    }
    rxMemAssign(adjointSweep, out, nComp, 0.0); rxMemAssign(adjointSweep, onv, nComp, 1);
    ownRows();
    dfn = f;
    return on = true;
  }
  // the Jacobian entries at (t, y): entry k at J()[k]; the second-derivative states follow at H2()
  const double *J() const { return out.data() + nB; }
  const double *H2() const { return out.data() + nB + nJ; }
  // the dense J (nBase x nBase) and F_p (nBase x np) of the last eval
  void dense(std::vector<double> &fx, std::vector<double> &fp, int nBase) const {
    rxMemAssign(adjointSweep, fx, (size_t)nBase * nBase, 0.0); rxMemAssign(adjointSweep, fp, (size_t)nBase * np, 0.0);
    const double *Jv = J();
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) {
      const int t = rw[e].a;
      if (t < nB) fx[(size_t)i * nBase + t] = Jv[rw[e].k]; else fp[(size_t)i * np + (t - nB)] = Jv[rw[e].k];
    }
  }
  // The compartments' on flags of the segment being reversed (the solve's leading states, NULL: all on).  The
  // forward integrated d/dt_i = on_i f_i(x on): a switched-off compartment is held at 0 and read as 0, so the rows of
  // J and F_p (and of the second derivatives) of a switched-off compartment, and of every recorded tangent of it
  // (rowBase), are zero.  The columns need no scaling: the costate of a switched-off state feeds no other state's (its
  // row is zero) and is cut at the record that switched it off.  Slots shared by several entries (the tangents'
  // copies of the states' Jacobian) are scaled once, by the row of their first entry.
  const double *onCur = NULL;
  bool offCur = false;
  std::vector<int> rowBase, ownJ, ownH;   // the state a row is the tangent of (itself); the first row of each J / H slot (-1: none)
  void ownRows() {
    rxMemAssign(adjointSweep, rowBase, nB, 0);
    for (int i = 0; i < nB; ++i) rowBase[i] = i;
    rxMemAssign(adjointSweep, ownJ, nJ, -1);
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) if (ownJ[rw[e].k] < 0) ownJ[rw[e].k] = i;
  }
  void setOwners(const rk4sAdjSt &As) {
    ownRows();
    int nH = 0;
    for (size_t e = 0; e < As.h2.size() / 4; ++e) nH = std::max(nH, As.h2[4 * e + 3] + 1);
    rxMemAssign(adjointSweep, ownH, nH, -1);
    for (size_t e = 0; e < As.h2.size() / 4; ++e) {
      const int *q = &As.h2[4 * e];
      if (q[0] < As.h2Nb && ownH[q[3]] < 0) ownH[q[3]] = q[0];   // an equation row (outputs and dose rows are not state rows)
    }
  }
  void setOn(const double *o) {
    onCur = NULL; offCur = false;
    if (o == NULL) return;
    for (int i = 0; i < nB; ++i) { onv[i] = o[i] != 0.0 ? 1 : 0; if (o[i] == 0.0) offCur = true; }
    if (offCur) onCur = o;
  }
  void scaleOn() {
    double *Jv = out.data() + nB;
    for (size_t k = 0; k < ownJ.size(); ++k) if (ownJ[k] >= 0 && onCur[rowBase[ownJ[k]]] == 0.0) Jv[k] = 0.0;
    double *Hv = out.data() + nB + nJ;
    for (size_t k = 0; k < ownH.size(); ++k) if (ownH[k] >= 0 && ownH[k] < nB && onCur[rowBase[ownH[k]]] == 0.0) Hv[k] = 0.0;
  }
  // ev: also the rows only observations and the window start read
  void eval(double t, const double *y, bool ev = false) {
    if (dfn) { dfn(t, y, out.data() + nB); if (offCur) scaleOn(); return; }
    for (int i = 0; i < nB; ++i) buf[i] = y[i];
    if (gate >= 0) buf[gate] = ev ? 1.0 : 0.0;
    int *onSave = ind->on; double *irSave = ind->InfusionRate; const int evSave = ind->_atEventTime;
    ind->on = onv.data(); ind->InfusionRate = ir.data();
    int neqC[2] = {nComp, cSub};
    double *scD0 = ind->subjConst; int *scI0 = ind->subjConstI; const int scN0 = ind->subjConstN;
    if (scN > 0) { ind->subjConst = scD.data(); ind->subjConstI = scI.data(); ind->subjConstN = scN; }
    fn(neqC, t, buf.data(), out.data());
    ind->subjConst = scD0; ind->subjConstI = scI0; ind->subjConstN = scN0;
    if (scN > 0 && !scFilled && scI[0] == cSub + 1) { scFilled = true; lsAdjScFilled++; }
    ind->on = onSave; ind->InfusionRate = irSave; ind->_atEventTime = evSave;
    if (offCur) scaleOn();
  }
  // the last eval's blocks into lhs, dense as their readers expect them: dose / initial-condition block b at
  // off[b], J at off[4] (nBase x nBase), F_p at off[5] (-1: not there)
  // offT: the time rows (block 4 of the dose rows, nT entries: rxAdjTimeF())
  int off[6] = {-1, -1, -1, -1, -1, -1}, nBaseL = 0, offT = -1, nT = 0;
  void fill(double *lhs) const {
    const double *H = H2(), *Jv = J();
    for (const Ds &d : ds) {
      const int o = d.b == 4 ? offT : off[d.b];
      if (o >= 0) lhs[o + d.i] = H[d.k];
    }
    if (off[4] < 0 || off[5] < 0) return;
    for (int i = 0; i < nB; ++i) for (int e = rowPtr[i]; e < rowPtr[i + 1]; ++e) {
      const int t = rw[e].a;
      if (t < nB) lhs[off[4] + (size_t)i * nBaseL + t] = Jv[rw[e].k]; else lhs[off[5] + (size_t)i * np + (t - nB)] = Jv[rw[e].k];
    }
  }
  static void lhsFill(void *ctx, double t, const double *y, double *lhs) { lsAdjSp *s = (lsAdjSp *)ctx; s->eval(t, y); s->fill(lhs); }
};
// J for the step control of a recorded steady-state period (rxAdjComp.h), of the companion
static std::function<rxAdjDeriv(double, double *)> lsCompJac(lsAdjSp &sp, int nBase) {
  return [&sp, nBase, J = std::vector<double>(), P = std::vector<double>()](double t, double *y) mutable {
    sp.eval(t, y);
    sp.dense(J, P, nBase);
    return rxAdjDeriv{J.data(), P.data(), NULL};
  };
}

// ---- pair quadratures ----------------------------------------------------------
// The second-order tangent of the solve along directions (a, b) obeys the step recursion of a parameter tangent
// with the forcing g_ab = D2F[W_a, W_b] at the step's state, W_d = (the recorded tangent states of d, e_par[d]):
// its contraction with a set's seeds is the set's quadrature of g_ab, accumulated wherever F_p is.  g_ab for all
// pairs comes from the companion's second-derivative states (one call per step, shared by the sets); the outputs'
// D2G[W_a, W_b] at the observations and the initial values' second derivatives are the same contraction.
struct lsAdjPr {
  bool on = false, gOn = false;   // gOn: the output gradients [e3, e4) form the sets' covers from output seeds (pairs or not)
  int nSeed = 0;   // outputs with seeds (the first nOut also have second derivatives)
  int eM[5] = {0, 0, 0, 0, 0};   // [eM[k], eM[k + 1]): the rows of the dosing modifiers of kind k (RXADJ_MROW: f, lag, rate, dur)
  int eF0 = 0, eF1 = 0, eL1 = 0;   // (the bioavailability rows [eF0, eF1), the lag rows [eF1, eL1))
  int nB = 0, nVar = 0, nDir = 0, npr = 0, nOut = 0, e1 = 0, e2 = 0, e3 = 0, e4 = 0;   // entries: [0, e1) equations, [e1, e2) outputs, [e2, e3) initial values, [e3, e4) the outputs' gradients (row, state)
  const int *h2 = NULL, *tan = NULL;
  std::vector<int> dOff, dList, vOff, vList;   // the directions with a tangent in variable v; the variables of d
  std::vector<double> W, M, WT, PT, acc;   // W[d][v]; WT, PT by variable (v * ndp + d), ndp = nDir rounded up to even
  // the table of the equation entries by cell (u, r): the cell and the companion slot of each entry, the next row's
  // first entry; setW's (W slot, y index) pairs and the gather of W into WT; the terms of PT's rows (by cell) and the
  // variables the cells touch, with each direction's list of them
  std::vector<int> eCell, eH, eNx, sDst, sSrc, gDst, gSrc, tRow, tOff, tC, tS, vLU, vOU, rOff, rEnd;
  std::vector<char> spS, rSp;   // sources with few directions (terms add per direction); the runs of a row's terms
  int nC = 0, ndp = 0;
  void (lsAdjPr::*fRows)() = NULL;   // rowsP and pairs for the width ndp
  void (lsAdjPr::*fPairs)(double *, double) = NULL;
  // the entry ranges e1..e4 (the dose rows past e4 are lsAdjSp's)
  void ranges(const rk4sAdjSt &A) {
    e4 = (int)(A.h2.size() / 4);
    while (e4 > 0 && h2[4 * (e4 - 1)] >= RXADJ_DROW) --e4;
    eM[0] = e4;
    for (int k = 0; k < 4; ++k)
      for (eM[k + 1] = eM[k]; eM[k + 1] < (int)(A.h2.size() / 4) && h2[4 * eM[k + 1]] >= RXADJ_MROW && h2[4 * eM[k + 1]] < RXADJ_MROW + (k + 1) * RXADJ_MSTEP; ++eM[k + 1]) {}
    eF0 = eM[0]; eF1 = eM[1]; eL1 = eM[2];
    for (e1 = 0; e1 < e4 && h2[4 * e1] < A.h2Nb; ++e1) {}
    for (e2 = e1; e2 < e4 && h2[4 * e2] < A.h2Nb + nOut; ++e2) {}
    for (e3 = e2; e3 < e4 && h2[4 * e3] < 2 * A.h2Nb + nOut; ++e3) {}
  }
  // rows in order; variables in range
  bool rowsOk(const rk4sAdjSt &A, int np) const {
    for (int e = 0; e < e4; ++e) {
      const int *q = h2 + 4 * e;
      if (q[1] < 0 || q[2] < q[1] || q[0] >= 2 * A.h2Nb + nOut + A.pairNOut || (e > 0 && q[0] < q[-4])) return false;
      if (e < e3 ? q[2] >= nVar : q[1] >= nB + np) return false;
    }
    return true;
  }
  // whether direction d has a tangent in variable v
  bool hasTan(const rk4sAdjSt &A, int d, int v) const {
    return v < nB ? tan[(size_t)d * nB + v] >= 0 : A.pairPar[d] == v - nB;
  }
  // dList/dOff: the directions with a tangent in each variable; vList/vOff: the variables of each direction
  void dirLists(const rk4sAdjSt &A) {
    rxMemAssign(adjointSweep, dOff, nVar + 1, 0);
    for (int v = 0; v < nVar; ++v) {
      for (int d = 0; d < nDir; ++d) if (hasTan(A, d, v)) dList.push_back(d);
      dOff[v + 1] = (int)dList.size();
    }
    rxMemAssign(adjointSweep, vOff, nDir + 1, 0);
    for (int d = 0; d < nDir; ++d) {
      for (int v = 0; v < nVar; ++v) if (hasTan(A, d, v)) vList.push_back(v);
      vOff[d + 1] = (int)vList.size();
    }
  }
  // the pair directions apply: a supported dependence and every tangent a recorded state
  static bool pairOk(const rk4sAdjSt &A, int nRec) {
    if (A.pairNDir <= 0 || A.h2Nb <= 0 || !(A.h2Dep == 0 || A.h2Dep == 2 || A.h2Dep == 3)) return false;
    for (int t : A.pairTan) if (t >= nRec) return false;
    return true;
  }
  bool init(const lsAdjSp &sp, int nRec) {
    const rk4sAdjSt &A = rk4sAdj();
    if (!sp.on || A.pairNBase != sp.nB || A.h2Nb < 0 || A.h2Nb > sp.nB) return false;
    nB = sp.nB; nVar = nB + A.h2Nh; nOut = A.h2NOut;
    if (nOut > A.pairNOut) return false;   // (the seeds may cover further, gradient-only outputs)
    nSeed = A.pairNOut;
    h2 = A.h2.data(); tan = A.pairTan.data();
    ranges(A);
    if (!rowsOk(A, sp.np)) return false;
    bool prOk = pairOk(A, nRec);
    gOn = A.pairSeedCover && (prOk || A.pairNDir <= 0);
    if (!prOk) return false;
    nDir = A.pairNDir; npr = rk4sPairN(nDir);
    dirLists(A);
    rxMemAssign(adjointSweep, W, (size_t)nDir * nVar, 1.0);
    ndp = (nDir + 1) & ~1;
    rxMemAssign(adjointSweep, acc, (size_t)ndp, 0.0);
    rxMemAssign(adjointSweep, WT, (size_t)nVar * ndp, 0.0); rxMemAssign(adjointSweep, PT, (size_t)nVar * ndp, 0.0);
    buildTables(A);
    return on = true;
  }
  // the per-call tables of quad (once): cells in order of first appearance, the variable lists
  void buildTables(const rk4sAdjSt &A) {
    const int nE = (int)(A.h2.size() / 4);
    std::vector<int> id((size_t)nVar * nVar, -1), cU, cR;
    rxMemAssign(adjointSweep, eCell, (size_t)nE, 0); rxMemAssign(adjointSweep, eH, (size_t)nE, 0);
    rxMemAssign(adjointSweep, eNx, (size_t)nE, 0);
    for (int e = 0; e < nE; ++e) {
      int u = h2[4 * e + 1], r = h2[4 * e + 2];
      if (u < 0 || u >= nVar || r < 0 || r >= nVar) u = r = 0;   // (an entry no quadrature reads)
      int &c = id[(size_t)u * nVar + r];
      if (c < 0) { c = (int)cU.size(); cU.push_back(u); cR.push_back(r); }
      eCell[e] = c; eH[e] = h2[4 * e + 3];
    }
    for (int e = nE - 1; e >= 0; --e) eNx[e] = (e + 1 < nE && h2[4 * e + 4] == h2[4 * e]) ? eNx[e + 1] : e + 1;
    nC = (int)cU.size();
    rxMemAssign(adjointSweep, M, (size_t)nC, 0.0);
    termTables(cU, cR);
    dirTables();
    pickWidth();
  }
  // the terms of each variable's row of PT in the order of the cells: PT[u] += m WT[r], PT[r] += m WT[u]
  void termTables(const std::vector<int> &cU, const std::vector<int> &cR) {
    std::vector<std::vector<int> > tm((size_t)nVar), ts((size_t)nVar);
    for (int c = 0; c < nC; ++c) {
      tm[cU[c]].push_back(c); ts[cU[c]].push_back(cR[c]);
      if (cU[c] != cR[c]) { tm[cR[c]].push_back(c); ts[cR[c]].push_back(cU[c]); }
    }
    tRow.clear(); rxMemAssign(adjointSweep, tOff, 1, 0); tC.clear(); tS.clear();
    for (int v = 0; v < nVar; ++v) {
      if (tm[v].empty()) continue;
      tRow.push_back(v);
      tC.insert(tC.end(), tm[v].begin(), tm[v].end()); tS.insert(tS.end(), ts[v].begin(), ts[v].end());
      tOff.push_back((int)tC.size());
    }
    termRuns();
  }
  // a source with a tangent in at most a quarter of the directions (the parameter variables: one) adds m WT[s][d] for
  // those only; the terms of a row in order, in runs of the same kind (the dense runs keep PT's row in registers)
  void termRuns() {
    rxMemAssign(adjointSweep, spS, (size_t)nVar, 0);
    for (int v = 0; v < nVar; ++v) spS[v] = 4 * (dOff[v + 1] - dOff[v]) <= ndp;
    rxMemAssign(adjointSweep, rOff, 1, 0); rEnd.clear(); rSp.clear();
    for (size_t i = 0; i < tRow.size(); ++i) {
      for (int q = tOff[i]; q < tOff[i + 1]; ++q) {
        if (q > tOff[i] && spS[tS[q]] == spS[tS[q - 1]]) continue;
        if (q > tOff[i]) rEnd.push_back(q);
        rSp.push_back(spS[tS[q]]);
      }
      rEnd.push_back(tOff[i + 1]); rOff.push_back((int)rEnd.size());
    }
  }
  // setW's and the gather's index pairs; the directions' tangent variables that a cell touches
  void dirTables() {
    std::vector<char> in((size_t)nVar, 0);
    for (int v : tRow) in[v] = 1;
    sDst.clear(); sSrc.clear(); gDst.clear(); gSrc.clear(); vLU.clear();
    rxMemAssign(adjointSweep, vOU, (size_t)nDir + 1, 0);
    for (int d = 0; d < nDir; ++d) {
      for (int x = vOff[d]; x < vOff[d + 1]; ++x) {
        const int v = vList[x];
        if (v >= nB) { WT[(size_t)v * ndp + d] = 1.0; }
        else {
          sDst.push_back(d * nVar + v); sSrc.push_back(tan[(size_t)d * nB + v]);
          gDst.push_back(v * ndp + d); gSrc.push_back(d * nVar + v);
        }
        if (in[v]) vLU.push_back(v);
      }
      vOU[d + 1] = (int)vLU.size();
    }
  }
  // the loops over the directions run at the compile-time width where there is one, two doubles to a register
  typedef double V2 __attribute__((vector_size(16)));
  static V2 ld2(const double *p) { V2 v; memcpy(&v, p, sizeof(V2)); return v; }
  static void st2(double *p, V2 v) { memcpy(p, &v, sizeof(V2)); }
  // the terms [q, qe) of one row run, added to the registers a
  template <int N> void denseRun(V2 *a, int &q, int qe) {
    for (; q < qe; ++q) {
      const double m = M[tC[q]]; const double *w1 = &WT[(size_t)tS[q] * N];
      if (N >= 8 && m == 0.0) continue;   // (a narrow row costs less than the branch)
      for (int j = 0; j < N / 2; ++j) a[j] += m * ld2(w1 + 2 * j);
    }
  }
  template <int N> void sparseRun(V2 *a, int &q, int qe) {
    double buf[N];
    for (int j = 0; j < N / 2; ++j) st2(buf + 2 * j, a[j]);
    for (; q < qe; ++q) if (M[tC[q]] != 0.0) addSparse(buf, M[tC[q]], tS[q], N);
    for (int j = 0; j < N / 2; ++j) a[j] = ld2(buf + 2 * j);
  }
  template <int N> void rowsPN() {
    for (size_t x = 0; x < gDst.size(); ++x) WT[gDst[x]] = W[gSrc[x]];
    for (size_t i = 0; i < tRow.size(); ++i) {
      V2 a[N / 2];
      for (int j = 0; j < N / 2; ++j) a[j] = V2{0.0, 0.0};
      int q = tOff[i];
      for (int ru = rOff[i]; ru < rOff[i + 1]; ++ru) {
        if (rSp[ru]) sparseRun<N>(a, q, rEnd[ru]);
        else denseRun<N>(a, q, rEnd[ru]);
      }
      for (int j = 0; j < N / 2; ++j) st2(&PT[(size_t)tRow[i] * N + 2 * j], a[j]);
    }
  }
  // buf[d] += m WT[s][d] over the directions with a tangent in s
  void addSparse(double *buf, double m, int s, int nd) {
    const double *w1 = &WT[(size_t)s * nd];
    for (int x = dOff[s]; x < dOff[s + 1]; ++x) buf[dList[x]] += m * w1[dList[x]];
  }
  template <int N> void pairsN(double *row, double sc) {
    double ac[N];
    for (int a = 0, k = 0; a < nDir; ++a) {
      V2 s[N / 2];
      for (int j = 0; j < N / 2; ++j) s[j] = V2{0.0, 0.0};
      for (int x = vOU[a]; x < vOU[a + 1]; ++x) {
        const double wa = WT[(size_t)vLU[x] * N + a]; const double *pv = &PT[(size_t)vLU[x] * N];
        for (int j = 0; j < N / 2; ++j) s[j] += wa * ld2(pv + 2 * j);
      }
      for (int j = 0; j < N / 2; ++j) st2(ac + 2 * j, s[j]);
      for (int b2 = a; b2 < nDir; ++b2, ++k) row[k] += sc * ac[b2];
    }
  }
  // any width: the same sums, one direction at a time
  void rowsPG() {
    const int nd = ndp; double *a = acc.data();
    for (size_t x = 0; x < gDst.size(); ++x) WT[gDst[x]] = W[gSrc[x]];
    for (size_t i = 0; i < tRow.size(); ++i) {
      for (int d = 0; d < nd; ++d) a[d] = 0.0;
      for (int q = tOff[i]; q < tOff[i + 1]; ++q) {
        const double m = M[tC[q]];
        if (m == 0.0) continue;
        if (spS[tS[q]]) { addSparse(a, m, tS[q], nd); continue; }
        const double *w1 = &WT[(size_t)tS[q] * nd];
        for (int d = 0; d < nd; d += 2) st2(a + d, ld2(a + d) + m * ld2(w1 + d));
      }
      for (int d = 0; d < nd; ++d) PT[(size_t)tRow[i] * nd + d] = a[d];
    }
  }
  void pairsG(double *row, double sc) {
    const int nd = ndp; double *ac = acc.data();
    for (int a = 0, k = 0; a < nDir; ++a) {
      const int b0 = a & ~1;
      for (int b2 = b0; b2 < nd; ++b2) ac[b2] = 0.0;
      for (int x = vOU[a]; x < vOU[a + 1]; ++x) {
        const double wa = WT[(size_t)vLU[x] * nd + a]; const double *pv = &PT[(size_t)vLU[x] * nd];
        for (int b2 = b0; b2 < nd; b2 += 2) st2(ac + b2, ld2(ac + b2) + wa * ld2(pv + b2));
      }
      for (int b2 = a; b2 < nDir; ++b2, ++k) row[k] += sc * ac[b2];
    }
  }
  void pickWidth() {
    typedef void (lsAdjPr::*RF)();
    typedef void (lsAdjPr::*PF)(double *, double);
    const RF rf[9] = {&lsAdjPr::rowsPG, &lsAdjPr::rowsPN<2>, &lsAdjPr::rowsPN<4>, &lsAdjPr::rowsPN<6>,
                      &lsAdjPr::rowsPN<8>, &lsAdjPr::rowsPN<10>, &lsAdjPr::rowsPN<12>, &lsAdjPr::rowsPN<14>,
                      &lsAdjPr::rowsPN<16>};
    const PF pf[9] = {&lsAdjPr::pairsG, &lsAdjPr::pairsN<2>, &lsAdjPr::pairsN<4>, &lsAdjPr::pairsN<6>,
                      &lsAdjPr::pairsN<8>, &lsAdjPr::pairsN<10>, &lsAdjPr::pairsN<12>, &lsAdjPr::pairsN<14>,
                      &lsAdjPr::pairsN<16>};
    const int k = ndp <= 16 ? ndp / 2 : 0;
    fRows = rf[k]; fPairs = pf[k];
  }
  // the tangents at the state y: W[d][v] (the parameter components stay 1 where they are set)
  void setW(const double *y) {
    for (size_t x = 0; x < sDst.size(); ++x) W[sDst[x]] = y[sSrc[x]];
  }
  // the same for several weight sets: the entries [ea, eb) contracted with the directions once, G[r * npr + pair] for the
  // r-th row that has entries, gRow[r] (less row0); a set's row then gains sum_r w(gRow[r]) G[r]
  std::vector<double> G; std::vector<int> gRow;
  void contract(int ea, int eb, int row0, const double *H) {
    gRow.clear();
    int at = -1; double *g = NULL;
    if (G.size() < (size_t)npr * nB) rxMemAssign(adjointSweep, G, (size_t)npr * nB, 0.0);
    for (int e = ea; e < eb; ++e) {
      const int *q = h2 + 4 * e, u = q[1], r = q[2];
      const double T = H[q[3]];
      if (T == 0.0) continue;
      if (q[0] != at) { at = q[0]; g = &G[gRow.size() * npr]; gRow.push_back(at - row0); for (int k = 0; k < npr; ++k) g[k] = 0.0; }
      for (int xa = dOff[u]; xa < dOff[u + 1]; ++xa) {
        const int da = dList[xa]; const double ta = T * W[(size_t)da * nVar + u];
        for (int xb = (u == r ? xa : dOff[r]); xb < dOff[r + 1]; ++xb) {
          const int db = dList[xb]; const double v = ta * W[(size_t)db * nVar + r];
          g[da <= db ? rk4sPairK(da, db, nDir) : rk4sPairK(db, da, nDir)] += (u != r && da == db) ? 2.0 * v : v;
        }
      }
    }
  }
  // row[pair (a, b)] += sc * W_a' M W_b, M = sum_i w(i - row0) D2(row i) over the entries [ea, eb) (H: the companion's
  // states at the point of setW): the rows are contracted with w first, then the directions
  // M[cell] = sum over the entries [ea, eb) of w(row) * H(entry)
  template <class Wf> void cells(Wf &&w, int ea, int eb, int row0, const double *H) {
    std::fill(M.begin(), M.end(), 0.0);
    for (int e = ea, en; e < eb; e = en) {
      en = std::min(eNx[e], eb);
      const double wi = w(h2[4 * e] - row0);
      if (wi == 0.0) continue;
      for (; e < en; ++e) M[eCell[e]] += wi * H[eH[e]];
    }
  }
  // row[pair (a, b)] += sc * W_a' M W_b, M = sum_i w(i - row0) D2(row i) over the entries [ea, eb) (H: the companion's
  // states at the point of setW): the rows are contracted with w first, then the directions
  template <class Wf> void quad(double *row, double sc, Wf &&w, int ea, int eb, int row0, const double *H) {
    cells(w, ea, eb, row0, H);
    (this->*fRows)();
    (this->*fPairs)(row, sc);
  }
};

// ---- row operations of a step's transpose ----------------------------------------
// On nT costate columns side by side (row j at cA + j * nT), the same for every column: TRANSITION^T and
// UPDATE^T (aC, nT: the adjoint of the corrector), then, after the solve, PREDICT^T (the Pascal matrix) and
// BRIDGE^T (hPrevEnd: the step size the previous step, or the segment's start, left).
// The Pascal sums and the aC sum run on a tile of columns whose rows (at most 13: the order is at most 12) stay in
// registers (two doubles per register; the order is a compile-time constant, so the row loops unroll): each
// column sees the same operations in the same order as the row-by-row loops, so the results are bit-identical.
typedef double lsAdjV2 __attribute__((vector_size(16)));
template <class V> static inline V lsAdjLd(const double *p) { V v; memcpy(&v, p, sizeof(V)); return v; }
template <class V> static inline void lsAdjSt(double *p, const V &v) { memcpy(p, &v, sizeof(V)); }
// PREDICT^T on the tile at p (row j at p + j * nT), then the rows j = 2 .. nq + 1 times sc[j] (sc: NULL = 1)
template <int NQ, class V>
static inline void lsAdjPascalTile(double *p, size_t nT, const double *sc) {
  V r[NQ + 2];
  _Pragma("GCC unroll 16") for (int j = 1; j <= NQ + 1; ++j) r[j] = lsAdjLd<V>(p + j * nT);
  _Pragma("GCC unroll 16") for (int j = 1; j <= NQ; ++j)
    _Pragma("GCC unroll 16") for (int i1 = NQ; i1 >= j; --i1) r[i1 + 1] += r[i1];
  if (sc != NULL) { _Pragma("GCC unroll 16") for (int j = 2; j <= NQ + 1; ++j) r[j] *= (V{} + sc[j]); }
  _Pragma("GCC unroll 16") for (int j = 1; j <= NQ + 1; ++j) lsAdjSt<V>(p + j * nT, r[j]);
}
template <int NQ>
static inline void lsAdjPascal(double *cA, size_t nT, const double *sc) {
  size_t c = 0;
  for (; c + 2 <= nT; c += 2) lsAdjPascalTile<NQ, lsAdjV2>(cA + c, nT, sc);
  for (; c < nT; ++c) lsAdjPascalTile<NQ, double>(cA + c, nT, sc);
}
// aC += sum_j el[j] row j (j = 1 .. nq + 1, in that order)
template <int NQ>
static inline void lsAdjSumRows(const double *cA, size_t nT, const double *el, double *aC) {
  size_t c = 0;
  for (; c + 4 <= nT; c += 4) {
    lsAdjV2 x = lsAdjLd<lsAdjV2>(aC + c), y = lsAdjLd<lsAdjV2>(aC + c + 2);
    _Pragma("GCC unroll 16") for (int j = 1; j <= NQ + 1; ++j) {
      const lsAdjV2 e = lsAdjV2{} + el[j];
      x += e * lsAdjLd<lsAdjV2>(cA + j * nT + c); y += e * lsAdjLd<lsAdjV2>(cA + j * nT + c + 2);
    }
    lsAdjSt<lsAdjV2>(aC + c, x); lsAdjSt<lsAdjV2>(aC + c + 2, y);
  }
  if (c + 2 <= nT) {
    lsAdjV2 x = lsAdjLd<lsAdjV2>(aC + c);
    _Pragma("GCC unroll 16") for (int j = 1; j <= NQ + 1; ++j)
      x += (lsAdjV2{} + el[j]) * lsAdjLd<lsAdjV2>(cA + j * nT + c);
    lsAdjSt<lsAdjV2>(aC + c, x);
    c += 2;
  }
  for (; c < nT; ++c) {
    double x = aC[c];
    _Pragma("GCC unroll 16") for (int j = 1; j <= NQ + 1; ++j) x += el[j] * cA[j * nT + c];
    aC[c] = x;
  }
}
typedef void (*lsAdjSumF)(const double *, size_t, const double *, double *);
typedef void (*lsAdjPascalF)(double *, size_t, const double *);
static const lsAdjSumF lsAdjSumTab[12] = {
  lsAdjSumRows<1>, lsAdjSumRows<2>, lsAdjSumRows<3>, lsAdjSumRows<4>, lsAdjSumRows<5>, lsAdjSumRows<6>,
  lsAdjSumRows<7>, lsAdjSumRows<8>, lsAdjSumRows<9>, lsAdjSumRows<10>, lsAdjSumRows<11>, lsAdjSumRows<12>};
static const lsAdjPascalF lsAdjPascalTab[12] = {
  lsAdjPascal<1>, lsAdjPascal<2>, lsAdjPascal<3>, lsAdjPascal<4>, lsAdjPascal<5>, lsAdjPascal<6>,
  lsAdjPascal<7>, lsAdjPascal<8>, lsAdjPascal<9>, lsAdjPascal<10>, lsAdjPascal<11>, lsAdjPascal<12>};
static inline void lsAdjRowsIn(const lsAdjStep &st, double *__restrict__ cA, int nTrun, double *__restrict__ aC) {
  const size_t nT = nTrun;
  const int nq = st.nq;
  if (st.rh != 1.0) {
    double rp = st.rh;
    for (int j = 2; j <= st.nqNext + 1; ++j) {
      double *lamj = cA + (size_t)j * nT;
      #pragma omp simd
      for (size_t c = 0; c < nT; ++c) lamj[c] *= rp;
      rp *= st.rh;
    }
  }
  if (st.dOrder == 1) {
    double *top = cA + (size_t)(nq + 2) * nT; const double ri = st.rInc;
    #pragma omp simd
    for (size_t c = 0; c < nT; ++c) { aC[c] = ri * top[c]; top[c] = 0.0; }
  } else {
    for (size_t c = 0; c < nT; ++c) aC[c] = 0.0;
    if (st.dOrder == -1) { double *drop = cA + (size_t)(nq + 1) * nT; for (size_t c = 0; c < nT; ++c) drop[c] = 0.0; }
  }
  lsAdjSumTab[std::min(nq, 12) - 1](cA, nT, st.el, aC);
}
static inline void lsAdjRowsOut(const lsAdjStep &st, double hPrevEnd, double *cA, int nTrun) {
  const size_t nT = nTrun;
  const int nq = st.nq;
  const double rhB = st.h / hPrevEnd;
  double scl[14];
  const double *sc = NULL;
  if (rhB != 1.0) {   // (most steps keep the size of the one before)
    scl[0] = scl[1] = 1.0;
    double rp = rhB;
    for (int j = 2; j <= nq + 1; ++j) { scl[j] = rp; rp *= rhB; }
    sc = scl;
  }
  lsAdjPascalTab[std::min(nq, 12) - 1](cA, nT, sc);
}

// ---- the step matrix: its inverse by columns, and that inverse times vectors -------
// n x n matrices; N is n at compile time for the small sizes, 0: n at run time.  Two doubles per register.
// y -= f * x (x and y do not overlap)
template <int N>
static inline void lsAdjRowSub(int nRun, double *y, double f, const double *x) {
  const int n = N > 0 ? N : nRun;
  const lsAdjV2 ff = lsAdjV2{} + f;
  int j = 0;
  _Pragma("GCC unroll 4") for (; j + 2 <= n; j += 2)
    lsAdjSt<lsAdjV2>(y + j, lsAdjLd<lsAdjV2>(y + j) - ff * lsAdjLd<lsAdjV2>(x + j));
  if (j < n) y[j] -= f * x[j];
}
// y += a * x, n at run time (y and x do not overlap)
static inline void lsAdjAxpy(int n, double *y, double a, const double *x) {
  const lsAdjV2 aa = lsAdjV2{} + a;
  int j = 0;
  for (; j + 2 <= n; j += 2) lsAdjSt<lsAdjV2>(y + j, lsAdjLd<lsAdjV2>(y + j) + aa * lsAdjLd<lsAdjV2>(x + j));
  if (j < n) y[j] += a * x[j];
}
// the row p >= k with the largest |M[p][k]|; mx its magnitude
static inline int lsAdjPivot(const double *M, int n, int k, double &mx) {
  int p = k; mx = fabs(M[k * n + k]);
  for (int i = k + 1; i < n; ++i) { const double v = fabs(M[i * n + k]); if (v > mx) { mx = v; p = i; } }
  return p;
}
// M (row major) overwritten by its inverse up to the column order piv (Gauss-Jordan in place, partial pivoting)
template <int N>
static bool lsAdjInvInPlace(int nRun, double *M, int *piv) {
  const int n = N > 0 ? N : nRun;
  for (int k = 0; k < n; ++k) {
    double mx, *Mk = M + k * n;
    const int p = piv[k] = lsAdjPivot(M, n, k, mx);
    if (!(mx > 0.0)) return false;
    if (p != k) std::swap_ranges(Mk, Mk + n, M + p * n);
    const double d = 1.0 / Mk[k];
    int j = 0;
    _Pragma("GCC unroll 4") for (; j + 2 <= n; j += 2)
      lsAdjSt<lsAdjV2>(Mk + j, lsAdjLd<lsAdjV2>(Mk + j) * (lsAdjV2{} + d));
    if (j < n) Mk[j] *= d;
    Mk[k] = d;   // (column k of the matrix is done: it holds column k of the inverse from here)
    for (int i = 0; i < n; ++i) {
      const double f = M[i * n + k];
      if (i == k || f == 0.0) continue;
      lsAdjRowSub<N>(n, M + i * n, f, Mk);
      M[i * n + k] = -f * d;   // (after the row: a store before it would stall the row's paired loads)
    }
  }
  return true;
}
// Mi = M', in tiles of two by two
template <int N>
static inline void lsAdjTranspose(int nRun, const double *__restrict__ M, double *__restrict__ Mi) {
  const int n = N > 0 ? N : nRun;
  int i = 0;
  for (; i + 2 <= n; i += 2) {
    const double *a = M + i * n, *b = a + n;
    int j = 0;
    _Pragma("GCC unroll 4") for (; j + 2 <= n; j += 2) {
      const lsAdjV2 x = lsAdjLd<lsAdjV2>(a + j), y = lsAdjLd<lsAdjV2>(b + j);
      lsAdjSt<lsAdjV2>(Mi + j * n + i, lsAdjV2{x[0], y[0]});
      lsAdjSt<lsAdjV2>(Mi + (j + 1) * n + i, lsAdjV2{x[1], y[1]});
    }
    if (j < n) { Mi[j * n + i] = a[j]; Mi[j * n + i + 1] = b[j]; }
  }
  if (i < n) for (int j = 0; j < n; ++j) Mi[j * n + i] = M[i * n + j];
}
template <int N>
static bool lsAdjInvBy(int n, double *M, double *Mi, int *piv) {
  if (!lsAdjInvInPlace<N>(n, M, piv)) return false;
  for (int k = n; k-- > 0;)   // the row swaps, undone as column swaps
    if (piv[k] != k) for (int i = 0; i < n; ++i) std::swap(M[i * n + k], M[i * n + piv[k]]);
  lsAdjTranspose<N>(n, M, Mi);
  return true;
}
// Mi = M^-1 by columns (Mi[j * n + i] is its entry (i, j)); M (row major) is overwritten; false: singular
static bool lsAdjInv(double *M, double *Mi, int n) {
  if (n == 1) { if (M[0] == 0.0) return false; Mi[0] = 1.0 / M[0]; return true; }
  if (n == 2) {
    const double det = M[0] * M[3] - M[1] * M[2];
    if (det == 0.0) return false;
    const double d = 1.0 / det;
    Mi[0] = M[3] * d; Mi[2] = -M[1] * d; Mi[1] = -M[2] * d; Mi[3] = M[0] * d;
    return true;
  }
  int pivS[16]; std::vector<int> pivL;
  int *piv = pivS;
  if (n > 16) { rxMemAssign(adjointSweep, pivL, n, 0); piv = pivL.data(); }
  switch (n) {
  case 3: return lsAdjInvBy<3>(n, M, Mi, piv);
  case 4: return lsAdjInvBy<4>(n, M, Mi, piv);
  case 5: return lsAdjInvBy<5>(n, M, Mi, piv);
  case 6: return lsAdjInvBy<6>(n, M, Mi, piv);
  case 7: return lsAdjInvBy<7>(n, M, Mi, piv);
  case 8: return lsAdjInvBy<8>(n, M, Mi, piv);
  default: return lsAdjInvBy<0>(n, M, Mi, piv);
  }
}
// w_v = Mi a_v for nv vectors (n doubles each, back to back), Mi by columns: each entry's sum runs over the columns
// kk = 0 .. n - 1 from 0.0
template <int N>
static inline void lsAdjMulVecsT(int nv, const double *__restrict__ Mi, const double *__restrict__ a,
                                 double *__restrict__ w) {
  for (int v = 0; v < nv; ++v, a += N, w += N) {
    lsAdjV2 x[N / 2 + 1]; double xl = 0.0;
    _Pragma("GCC unroll 8") for (int i = 0; i < N / 2; ++i) x[i] = lsAdjV2{};
    _Pragma("GCC unroll 8") for (int kk = 0; kk < N; ++kk) {
      const double *mk = Mi + kk * N;
      const lsAdjV2 ak = lsAdjV2{} + a[kk];
      _Pragma("GCC unroll 8") for (int i = 0; i < N / 2; ++i) x[i] += lsAdjLd<lsAdjV2>(mk + 2 * i) * ak;
      if constexpr (N % 2 == 1) xl += mk[N - 1] * a[kk];
    }
    _Pragma("GCC unroll 8") for (int i = 0; i < N / 2; ++i) lsAdjSt<lsAdjV2>(w + 2 * i, x[i]);
    if constexpr (N % 2 == 1) w[N - 1] = xl;
  }
}
static inline void lsAdjMulVecsG(int nv, int n, const double *__restrict__ Mi, const double *__restrict__ a,
                                 double *__restrict__ w) {
  for (int v = 0; v < nv; ++v, a += n, w += n) {
    for (int i = 0; i < n; ++i) w[i] = 0.0;
    for (int kk = 0; kk < n; ++kk) lsAdjRowSub<0>(n, w, -a[kk], Mi + (size_t)kk * n);
  }
}
static inline void lsAdjMulVecs(int nv, int n, const double *Mi, const double *a, double *w) {
  switch (n) {
  case 1: lsAdjMulVecsT<1>(nv, Mi, a, w); break;
  case 2: lsAdjMulVecsT<2>(nv, Mi, a, w); break;
  case 3: lsAdjMulVecsT<3>(nv, Mi, a, w); break;
  case 4: lsAdjMulVecsT<4>(nv, Mi, a, w); break;
  case 5: lsAdjMulVecsT<5>(nv, Mi, a, w); break;
  case 6: lsAdjMulVecsT<6>(nv, Mi, a, w); break;
  case 7: lsAdjMulVecsT<7>(nv, Mi, a, w); break;
  case 8: lsAdjMulVecsT<8>(nv, Mi, a, w); break;
  default: lsAdjMulVecsG(nv, n, Mi, a, w);
  }
}

// the positions with mask == 0, level by level (levels: vector ranges lvOff, n entries per vector): list, offsets
static void lsAdjMaskList(const std::vector<double> &mask, const std::vector<int> &lvOff, int n, std::vector<int> &mz,
                          std::vector<int> &mzOff) {
  mz.clear();
  for (size_t L = 0; L + 1 < lvOff.size(); ++L) {
    mzOff[L] = (int)mz.size();
    for (int c = lvOff[L] * n; c < lvOff[L + 1] * n; ++c) if (mask[c] == 0.0) mz.push_back(c);
  }
  mzOff[lvOff.size() - 1] = (int)mz.size();
}

// ---- adjoints of the model states alone -----------------------------------------
// The base states of a seeded solve in blocks that repeat the model states' layout (rxode2AdjPairSet, hess = 3):
// block 0 the n model states x, block 1 + d the declared copies (the tangents dx/deta_d, a contracted second-order
// state).  Every block's own Jacobian is f_x, so the costate of a seed set is one n-vector per block: a block's
// vector obeys the x adjoint's recursion, forced by the vectors of the blocks whose equations read it (the rows
// C = dF_block/d(other block), second derivatives of f along the tangents, which the companion returns as Jacobian
// entries).  The sweep carries those n-vectors side by side, factors (I - h el1 f_x) once per step and solves every
// vector against it.
struct lsAdjX {
  struct En { int k, i, j; };   // the companion's value slot; row position; column position or parameter
  bool on = false;
  int n = 0, nBk = 0, nB = 0, np = 0;   // model states; blocks (x is block 0); the companion's base states; parameters
  std::vector<int> blkOf, posOf, st;   // a base state's block and position; st[b * n + i]: the base state there (-1: none)
  std::vector<En> fx, fp, cp, dp;      // f_x; f_p; a block's rows on another block's states; a block's rows on parameters
  std::vector<int> cOff, dOff, ord, dk;   // cp of (row block rb, column block cb) at cOff[rb * nBk + cb]; dp of rb at dOff[rb]; the blocks, readers first; f_x's diagonal slots
  std::vector<double> M, Mi;
  std::vector<char> evl;   // [rb * nBk + cb]: an event's state map makes block rb's vector feed block cb's (empty: none does)
  bool rd(int rb, int cb) const { return cOff[(size_t)rb * nBk + cb + 1] > cOff[(size_t)rb * nBk + cb]; }
  bool feeds(int rb, int cb) const { return rb != cb && (rd(rb, cb) || (!evl.empty() && evl[(size_t)rb * nBk + cb])); }
  // the blocks, readers first: a block's vector is forced by the vectors of the blocks that read it
  bool order() {
    ord.clear();
    std::vector<char> done(nBk, 0);
    for (int it = 0; it < nBk; ++it) {
      int pick = -1;
      for (int b = nBk - 1; b >= 0 && pick < 0; --b) {
        if (done[b]) continue;
        bool ok = true;
        for (int rb = 0; rb < nBk; ++rb) if (!done[rb] && feeds(rb, b)) ok = false;
        if (ok) pick = b;
      }
      if (pick < 0) return false;
      done[pick] = 1; ord.push_back(pick);
    }
    return true;
  }
  // each base state's block and position, and the base state at each (block, position); false: not a block layout
  bool initBlocks(const rk4sAdjSt &A, int nDecl) {
    rxMemAssign(adjointSweep, blkOf, nB, 0); rxMemAssign(adjointSweep, posOf, nB, -1);
    for (int d = 0; d < nDecl; ++d) for (int v = 0; v < nB; ++v) {
      const int t = A.xBlk[(size_t)d * nB + v];
      if (t < 0) continue;
      if (t >= nB || blkOf[t] != 0) return false;
      blkOf[t] = d + 1;
    }
    n = 0;
    for (int c = 0; c < nB; ++c) if (blkOf[c] == 0) posOf[c] = n++;
    if (n == 0) return false;
    for (int d = 0; d < nDecl; ++d) for (int v = 0; v < nB; ++v) {
      const int t = A.xBlk[(size_t)d * nB + v];
      if (t < 0) continue;
      if (blkOf[v] != 0) return false;
      posOf[t] = posOf[v];
    }
    rxMemAssign(adjointSweep, st, (size_t)nBk * n, -1);
    for (int c = 0; c < nB; ++c) st[(size_t)blkOf[c] * n + posOf[c]] = c;
    return true;
  }
  // the companion's Jacobian entries by block: f_x and f_p of block 0, the cross-block and parameter rows of the
  // others; false: a model state's equation reads a copy
  bool initSplit(const lsAdjSp &sp, std::vector<int> &fxK, std::vector<char> &has,
                 std::vector<std::vector<En> > &cpB, std::vector<std::vector<En> > &dpB) {
    fx.clear(); fp.clear(); rxMemAssign(adjointSweep, dk, n, -1);
    for (int i = 0; i < nB; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e) {
      const int k = sp.rw[e].k, a = sp.rw[e].a, rb = blkOf[i], ri = posOf[i];
      if (a >= nB) { if (rb == 0) fp.push_back({k, ri, a - nB}); else dpB[rb].push_back({k, ri, a - nB}); continue; }
      const int cb = blkOf[a], cj = posOf[a];
      if (rb == cb) { has[((size_t)rb * n + ri) * n + cj] = 1; if (rb == 0) { fx.push_back({k, ri, cj}); fxK[(size_t)ri * n + cj] = k; if (ri == cj) dk[ri] = k; } }
      else if (rb == 0) return false;   // a model state's equation reads a copy
      else cpB[(size_t)rb * nBk + cb].push_back({k, ri, cj});
    }
    return true;
  }
  // a block's own Jacobian is f_x on the states it has, and a state x_i that reads x_j has a copy wherever x_j has
  bool initCheck(const std::vector<int> &fxK, const std::vector<char> &has) const {
    for (int b = 1; b < nBk; ++b) for (int i = 0; i < n; ++i) for (int j = 0; j < n; ++j) {
      const bool hi = st[(size_t)b * n + i] >= 0, hj = st[(size_t)b * n + j] >= 0, f = fxK[(size_t)i * n + j] >= 0;
      if (has[((size_t)b * n + i) * n + j] != (char)(f && hi && hj)) return false;
      if (f && hj && !hi) return false;
    }
    return true;
  }
  // cp and dp flattened with their offsets
  void initFlatten(const std::vector<std::vector<En> > &cpB, const std::vector<std::vector<En> > &dpB) {
    rxMemAssign(adjointSweep, cOff, (size_t)nBk * nBk + 1, 0); rxMemAssign(adjointSweep, dOff, nBk + 1, 0);
    cp.clear(); dp.clear();
    for (size_t q = 0; q < cpB.size(); ++q) { cp.insert(cp.end(), cpB[q].begin(), cpB[q].end()); cOff[q + 1] = (int)cp.size(); }
    for (int b = 0; b < nBk; ++b) { dp.insert(dp.end(), dpB[b].begin(), dpB[b].end()); dOff[b + 1] = (int)dp.size(); }
  }
  bool init(const lsAdjSp &sp, const rk4sAdjSt &A) {
    on = false; nB = sp.nB; np = sp.np;
    if (!sp.on) return false;
    const int nDecl = A.xNBlk;   // no blocks declared: every base state is a model state
    if (nDecl > 0 && (A.pairNBase != nB || A.xBlk.size() != (size_t)nDecl * nB)) return false;
    nBk = nDecl + 1;
    if (!initBlocks(A, nDecl)) return false;
    std::vector<int> fxK((size_t)n * n, -1);
    std::vector<char> has((size_t)nBk * n * n, 0);
    std::vector<std::vector<En> > cpB((size_t)nBk * nBk), dpB(nBk);
    if (!initSplit(sp, fxK, has, cpB, dpB) || !initCheck(fxK, has)) return false;
    initFlatten(cpB, dpB);
    evl.clear();
    if (!order()) return false;
    rxMemAssign(adjointSweep, M, (size_t)n * n, 0.0); rxMemAssign(adjointSweep, Mi, (size_t)n * n, 0.0);
    return on = true;
  }
  // out = f_x^-T at the state of the Jacobian entries Jv; false: singular. unread (a constant steady state): the
  // accumulators get -1 on the diagonal, as in rk4sSsIc::contFactor, and singular is a scaled test
  // unread, rest: rk4sSsUnread, rk4sSsRest; out holds the rows of the other states (false: none, or singular)
  bool invT(const double *Jv, std::vector<double> &out, std::vector<char> *unread = NULL,
            std::vector<char> *rest = NULL) {
    double *m = M.data();
    for (int i = 0; i < n * n; ++i) m[i] = 0.0;
    if (unread != NULL) {
      for (const En &e : fx) m[e.i * n + e.j] += Jv[e.k];
      *unread = rk4sSsUnread(m, n);
      std::vector<double> A(m, m + n * n);
      *rest = rk4sSsRest(A.data(), n, *unread);
      if (std::find(rest->begin(), rest->end(), 0) == rest->end()) return false;
      for (int i = 0; i < n * n; ++i) m[i] = 0.0;
      for (int i = 0; i < n; ++i) if ((*rest)[i]) m[i * n + i] = -1.0;
    }
    for (const En &e : fx) if (unread == NULL || !(*rest)[e.i]) m[e.j * n + e.i] += Jv[e.k];
    rxMemAssign(adjointSweep, out, (size_t)n * n, 0.0);
    return lsAdjInv(m, out.data(), n);
  }
  // Mi = (I - hl f_x)^-T; false: singular
  bool factor(const double *Jv, double hl) {
    double *m = M.data();
    for (int i = 0; i < n * n; ++i) m[i] = 0.0;
    for (int i = 0; i < n; ++i) m[i * n + i] = 1.0;
    for (const En &e : fx) m[e.j * n + e.i] -= hl * Jv[e.k];
    return lsAdjInv(m, Mi.data(), n);
  }
};

// ---- backward transpose driver -------------------------------------------------

// Evaluate J (F_X) and F_p at (t, base state yBase) via calc_lhs, like cvodesadj.
// fx points to a row-major nBase x nBase block (fx[i*nBase+j] = df_i/dy_j); fp to
// nBase x np (fp[i*np+p] = df_i/dp_p).  Both alias into ind->lhs.
static inline void lsAdjEval(int cSub, double t, const double *yBase, int nBase,
                             int eff, int fxOff, int fpOff, double *A, double *lhs,
                             const double **fx, const double **fp) {
  for (int i = 0; i < nBase; ++i) A[i] = yBase[i];
  for (int i = nBase; i < eff; ++i) A[i] = 0.0;
  calc_lhs(cSub, t, A, lhs);
  *fx = &lhs[fxOff];
  *fp = &lhs[fpOff];
}

// dF/dp (nBase*np at adjDfOff) for a segment's bolus as the forward pass saw it:
// a modeled f() may read newind, which is 1 at the subject's first record while
// the segment's J/F_p use the integration's 2.  Otherwise it is read from lhs as is
// (the returned pointer into lhs, filled by the following lsAdjEval).
static inline const double *lsAdjDoseDf(int cSub, rx_solving_options_ind *ind,
                                            rx_solving_options *op, const lsAdjSeg &Sg,
                                            int nBase, int np, int eff, double *A,
                                            double *lhs, rxAdjVec &out) {
  if (op->adjDfOff < 0) return NULL;
  bool first = false;   // only a bolus (also after an evid = 4 reset) sets ni
  for (size_t k = 0; k < Sg.ev.size(); ++k) first = first || Sg.ev[k].ni == 1;
  if (!first) return &lhs[op->adjDfOff];
  int ni0 = ind->_newind;
  for (int i = 0; i < eff; ++i) A[i] = 0.0;
  for (int i = 0; i < nBase; ++i) A[i] = Sg.y0[i];
  ind->_newind = 1;
  calc_lhs(cSub, Sg.t0, A, lhs);
  ind->_newind = ni0;
  rxAdjAssign(out, lhs + op->adjDfOff, lhs + op->adjDfOff + nBase * np);
  return out.data();
}

// the step of a time difference at t that ends short of the next breakpoint of the covariates' interpolation (a record
// time or a midpoint between two); onBreak: t is one (a one-sided stencil t .. t + k h)
static void lsAdjFtStep(rx_solving_options_ind *ind, double t, double scale, double *hOut, bool *onBreakOut) {
  double h = 1e-3 * (1.0 + fabs(t)), dist = R_PosInf, tp = NA_REAL;
  bool onBreak = false;
  for (int i = 0; i < ind->n_all_times; ++i) {
    double ti = getAllTimes(ind, ind->ix[i]);
    double cand[2] = {ti, ISNA(tp) ? ti : 0.5 * (tp + ti)};
    for (int c = 0; c < 2; ++c) {
      double dd = fabs(cand[c] - t);
      if (dd <= 1e-12 * (1.0 + fabs(t))) onBreak = true;
      else if (dd < dist) dist = dd;
    }
    tp = ti;
  }
  *hOut = std::min(h, scale * dist); *onBreakOut = onBreak;
}

// f() as a step covariate leaves it: whether it jumps at t (one that changes there and that f() reads)
static bool rxAdjFJumps(rx_solve *rx, rx_solving_options_ind *ind, int c, double t, double *y) {
  bool smooth = true;
  if (rx->addlKeepsCov) return false;   // (it reads the covariates of its record)
  for (int k = 0; smooth && k < rx->op->ncov; ++k) smooth = rxCovSmoothAt(t, rx, ind, k) != 0;
  if (smooth) return false;
  const double d = 1e-9 * (1.0 + fabs(t));
  const double a = getAmt(ind, ind->id, c, 1.0, t - d, y), b = getAmt(ind, ind->id, c, 1.0, t + d, y);
  return fabs(a - b) > 1e-6 * std::max(fabs(a), fabs(b));
}
// The dlag block of the dose in place i, in the context the solve read its alag() in (adjLagRead.h; with no such
// record: at
// the dose's record, no time); lhs is evaluated
static const double *lsLagBlock(rx_solving_options *op, rx_solving_options_ind *ind, int i, double *A) {
  const rxAdjLagRead *r = rxAdjLagLog::get(ind, ind->ix[i]);
  if (r != NULL) {
    const rxAdjLagAt at(ind, *r);
    calc_lhs(ind->id, r->t, A, ind->lhs);
  } else {
    const rxReadAt rd(ind, i);
    calc_lhs(ind->id, NA_REAL, A, ind->lhs);
  }
  return ind->lhs + op->adjDlagOff;
}
// Whether every dose of the subject lands under the lag derivatives lagRow, so that tad(), tlast(), ... at a landing
// time
// move with it; lhs is evaluated
static bool rxAdjOneLag(rx_solve *rx, rx_solving_options_ind *ind, const std::vector<double> &lagRow) {
  rx_solving_options *op = rx->op;
  const int np = op->adjNp;
  std::vector<double> A(rxEffNeq(ind, op), 0.0);
  bool one = true;
  for (int j = 0; one && j < ind->n_all_times; ++j) {
    const int ev = getEvid(ind, ind->ix[j]);
    if (isObs(ev) || !isDose(ev) || ev == 3 || isIgnoredDoseRecord(ind, ind->ix[j])) continue;
    int wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    if (wh0 == EVID0_OFF || (_rxIsInfusionFlg(whI) && getDose(ind, ind->ix[j]) <= 0.0)) continue;   // (no dose; a stop)
    if (c < 0 || c >= op->adjNbase) { one = false; break; }
    const double *l = lsLagBlock(op, ind, j, A.data()) + (size_t)c * np;
    for (int p = 0; p < np; ++p) one = one && l[p] == lagRow[p];
  }
  return one;
}
const char *rxAdjFTimeWhy(rx_solve *rx, rx_solving_options_ind *ind, int i, int c, double t, double *y,
                          const double *lhs, const double *lagRow, bool land) {
  const double *r = rxAdjTimeF(rx->op, lhs, c);
  if (r != NULL) {
    const char *why = rxAdjTimeWhy(r, t, false);
    if (why != NULL) return why;
    const std::vector<double> lag(lagRow, lagRow + rx->op->adjNp);
    if (((int)r[0] & 8) && !rxAdjOneLag(rx, ind, lag)) return "an f() that reads the time of another dose (tfirst(), "
      "tafd(), tlast(cmt), ...) needs the same lag derivatives for every dose of the subject";
  }
  if (!land) return NULL;
  const rxDoseReadAt rd(ind, i);
  return !rxAdjFJumps(rx, ind, c, t, y) ? NULL :
    "a dose that alag() moves lands where its f() is not smooth in time (a switch, a covariate's record)";
}

// d(F*amt)/dt at the landing time t of the dose in place i, through the time and the covariates that f() reads: a
// modeled
// lag moves t.  0 when no parameter moves it.  why: set when there is no such derivative.  lhs is evaluated
double lsAdjDoseAmtFt(rx_solve *rx, rx_solving_options_ind *ind, int i, int cmt, double amt, double t,
                      double *y, const char **why) {
  rx_solving_options *op = rx->op;
  const int np = op->adjNp;
  if (op->adjDlagOff < 0 || cmt < 0 || cmt >= op->adjNbase || amt == 0.0) return 0.0;
  if (!(op->adjoint & 32) && (op->ncov <= 0 || !(rx->needSort & needSortF))) return 0.0;
  std::vector<double> A(rxEffNeq(ind, op), 0.0), lag;
  std::copy(y, y + op->adjNbase, A.begin());
  const rxDoseReadAt rd(ind, i);
  const double *l = lsLagBlock(op, ind, i, A.data()) + (size_t)cmt * np;
  rxMemAssign(adjointSweep, lag, l, l + np);
  double ret = 0.0;
  if (std::any_of(lag.begin(), lag.end(), [](double q) { return q != 0.0; })) {
    calc_lhs(ind->id, t, A.data(), ind->lhs);
    const double *r = rxAdjTimeF(op, ind->lhs, cmt);
    if (r != NULL) ret = amt * r[2];
    const char *w = rxAdjFTimeWhy(rx, ind, i, cmt, t, A.data(), ind->lhs, lag.data(), true);
    if (w != NULL) *why = w;
  }
  return ret;
}

// whether the f() of the infusion record raw into c reads the time (land: its landing time, else its data time) or the
// dose history; lhs is evaluated
static bool rxAdjInfFMoves(rx_solving_options *op, rx_solving_options_ind *ind, int raw, int c, bool land, double *A) {
  calc_lhs(ind->id, land ? ind->timeThread[raw] : getAllTimes(ind, raw), A, ind->lhs);
  const double *r = rxAdjTimeF(op, ind->lhs, c), *s = r == NULL ? NULL : rxAdjTimeSet(op, r, land);
  return s != NULL && (s[0] != 0.0 || ((int)r[0] & 4));
}

const char *rxAdjInfTimeWhy(rx_solve *rx, rx_solving_options_ind *ind, int i) {
  rx_solving_options *op = rx->op;
  const int raw = ind->ix[i], ev = getEvid(ind, raw), np = op->adjNp;
  if (!(op->adjoint & 32) || isObs(ev) || !isDose(ev) || ev == 3) return NULL;
  int wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  const bool land = whI == EVIDF_INF_DUR && !rx->doseAtRecord;   // (else f() is read at the data time)
  if (rxAdjRecList::kindOf(whI) < 0 || c < 0 || c >= op->adjNbase || getDose(ind, raw) <= 0.0 ||
      isIgnoredDoseRecord(ind, raw)) return NULL;
  std::vector<double> A(rxEffNeq(ind, op), 0.0);
  const rxDoseReadAt rd(ind, i);
  const double *l = lsLagBlock(op, ind, i, A.data()) + (size_t)c * np;
  const bool moved = std::any_of(l, l + np, [](double q) { return q != 0.0; });
  return moved && rxAdjInfFMoves(op, ind, raw, c, land, A.data()) ?
    "the f() of an infusion reads the time or the dose history, which alag() moves" : NULL;
}

// The context of a steady-state period (rk4sNewindScope), also for the companion: the on flags its solve had
struct lsSsScope {
  const rk4sNewindScope own; lsAdjSp &sp; const std::vector<int> onv; const double *const cur; const bool off;
  lsSsScope(rx_solving_options_ind *ind, const rk4s_rec &R, lsAdjSp &sp_) :
    own(ind, R), sp(sp_), onv(sp_.onv), cur(sp_.onCur), off(sp_.offCur) {
    const double *on = adjSsOnAt(R.ssIdx);
    if (on != NULL && sp.on) sp.setOn(on);
  }
  lsSsScope(const lsSsScope &) = delete;
  ~lsSsScope() { sp.onv = onv; sp.onCur = cur; sp.offCur = off; }
};
// Do two ss doses differ in regimen (dose, interval, compartment, lag, infusion)?
static bool lsSsKeyDiffers(const lsSsSnap &F, const lsSsSnap &S) {
  return S.kind != F.kind || S.cmt != F.cmt || S.dcmt != F.dcmt || S.bolusIi != F.bolusIi || S.dur != F.dur ||
    S.dur2 != F.dur2 || S.rate != F.rate || S.rate2 != F.rate2 || S.amt != F.amt || S.lag != F.lag;
}
// Do two ss = 2 snapshots add the same regimen (and the same added steady state of the model states)?
static bool lsSs2Same(const lsSsSnap &F, const lsSsSnap &S, int nBase) {
  bool d = lsSsKeyDiffers(F, S) || (int)S.y.size() < nBase || (int)F.y.size() < nBase;
  for (int j = 0; !d && j < nBase; ++j) d = fabs(S.y[j] - F.y[j]) > 1e-9 * (1.0 + fabs(F.y[j]));
  return !d;
}

// one record per steady state the reversal applies (the first holds the regimen of the first ss dose; each ss = 2
// dose of another regimen has its own): the monodromy period, its stages' Jacobian entries and the dose's force terms
struct lsSsRecord : rxAdjPerRec {
  rk4sSsIc ic; rk4s_rec rec;
  std::vector<double> xssP, xssJ, MiS; std::vector<char> unread, rest;
  bool mono = false, cont = false;
  const lsSsSnap *snap = NULL;         // its snapshot (_lsSsAll, _lsSsOld)
  bool path = false;                   // a period of the search from its start (ssPath): it need not close on its state
  // when the short way does not hold (0: not tried): 1 (I - M)^-T of the model states in Mx, 2 the periods of the
  // search in
  // way, their records kept in W while they are small, -1 declined
  int st = 0; std::vector<double> Mx;
  rk4sSsPath way; std::vector<char> unB; std::vector<std::shared_ptr<lsSsRecord> > W;
  std::shared_ptr<lsSsRecord> head;   // a lagged bolus's stretch before them
  size_t bytes() const { return sizeof(*this) + (rec.a.size() + xssP.size() + yEnd.size()) * sizeof(double); }
  bool told = false;                   // the warning is given
  int nearSs = 0;                        // a constant state: 1 the steady state, -1 not reached
};
// whether the steady-state solve of the record in place i gave a snapshot of its own (no: another dose at that time
// solved it too, as it does the copies of a split dose, or replaced it)
static bool lsSsOwn(int i) {
  return i >= 0 && std::any_of(_lsSsAll.begin(), _lsSsAll.end(), [&](const lsSsSnap &S) { return S.idx == i; });
}
// whether the ss = 2 dose in place i has its state jump among these events already: one per steady state solved
static bool lsSs2Had(const std::vector<lsAdjEv> &evs, int i) {
  return !lsSsOwn(i) && std::any_of(evs.begin(), evs.end(), [](const lsAdjEv &E) { return E.type == 9; });
}
// the snapshot of the ss dose in place rec, or (no such) the last one of that time and kind; -1: none
static int lsSsSnapAt(double t, bool ss2, int rec) {
  int q = -1;
  const bool own = lsSsOwn(rec);
  for (size_t i = 0; i < _lsSsAll.size(); ++i)
    if (own ? _lsSsAll[i].idx == rec : fabs(_lsSsAll[i].t - t) < 1e-8 && _lsSsAll[i].ss2 == ss2) q = (int)i;
  return q;
}
// The steady-state dose of the first time that the sweep of its events ends at: the last ss = 1 dose (8), which
// replaces what was there, else 9 (ss = 2 ones only), else 0 (none is among the events); its record
static int lsSsFirst(const std::vector<lsAdjEv> &evs) {
  int first = 0;
  for (const lsAdjEv &E : evs) if (E.type == 8 || (E.type == 9 && first == 0)) first = E.type;
  return first;
}
static int lsSsRecOf(const std::vector<lsAdjEv> &evs) {
  for (size_t e = evs.size(); e-- > 0;) if (evs[e].type == 8) return evs[e].rec;
  return -1;
}
// refuses the subject unless the infusions of the list are the solve's input rates on every segment
static void lsRatesCheck(rxAdjRecList &jl, const std::vector<lsAdjSeg> &segs) {
  for (size_t s = 0; jl.winOk && s < segs.size(); ++s)
    if (!jl.ratesAt(jl.place(segs[s].nHit), segs[s].infRate)) jl.bad = rxAdjRecList::badRate;
}
// the record of the ss dose in place rec, or (-1) of that time and kind (the first one's when no other is built)
static size_t lsSsRecAt(const std::vector<int> &snapRec, bool is2, double t, int rec) {
  size_t r = 0;
  for (size_t q = 0; q < _lsSsAll.size(); ++q)
    if (rec >= 0 && _lsSsAll[q].idx == rec && snapRec[q] >= 0) return (size_t)snapRec[q];
  for (size_t q = 0; q < _lsSsAll.size(); ++q)
    if (snapRec[q] >= 0 && _lsSsAll[q].ss2 == is2 && fabs(_lsSsAll[q].t - t) < 1e-8) r = (size_t)snapRec[q];
  return r;
}
// the continuous-infusion steady state's term -J^{-T} (false: singular J)
template <class SP, class XK>
static void lsSsContInit(lsSsRecord &R, SP &sp, XK &xk, double t, const double *y, int nBase) {
  R.cont = _lsSsKind == 2 && y != NULL && nBase > 0;
  if (!R.cont) return;
  sp.eval(t, y);
  rxMemAssign(adjointSweep, R.xssJ, sp.J(), sp.J() + sp.nJ);
  R.cont = xk.invT(R.xssJ.data(), R.MiS, &R.unread, &R.rest);
}
// every other regimen gets a record (a repeat shares one)
template <class B>
static bool lsSsBuildMore(std::deque<lsSsRecord> &recs, std::vector<int> &snapRec, int nBase, bool share, B build) {
  bool ok = true;
  for (size_t q = 0; ok && q < _lsSsAll.size(); ++q) {
    const lsSsSnap &S = _lsSsAll[q];
    if (S.reg.kind == 0 || snapRec[q] >= 0 || (int)S.y0.size() < nBase) continue;
    for (size_t r = 0; share && r < q && snapRec[q] < 0; ++r)
      if (snapRec[r] >= 0 && _lsSsAll[r].ss2 == S.ss2 && lsSs2Same(_lsSsAll[r], S, nBase)) snapRec[q] = snapRec[r];
    if (snapRec[q] >= 0) continue;
    lsSsRegLoad(S.reg); _lsSsT = S.t; _lsSsIdx = S.idx; _lsSsNi = S.ni; _lsSsIs2 = S.ss2;
    recs.emplace_back(); recs.back().snap = &_lsSsAll[q];
    ok = build(recs.back(), S.y0.data());
    snapRec[q] = (int)recs.size() - 1;
  }
  return ok;
}
// the first record (of the snapshot of the first ss time, its own regimen) and the others; build(R, y0) fills a
// record from the regimen in the _lsSs* handoff (false: refused)
template <class B>
static bool lsSsBuildAll(std::deque<lsSsRecord> &recs, std::vector<int> &snapRec, int nBase, const double *ssY0,
                         bool share, B build) {
  lsSsReg keepReg; lsSsRegSave(keepReg);
  const double keepT = _lsSsT; const int keepIdx = _lsSsIdx, keepNi = _lsSsNi, keepIs2 = _lsSsIs2;
  const lsSsSnap *snap = NULL;
  for (size_t q = 0; q < _lsSsAll.size(); ++q)
    if (_lsSsAll[q].idx == _lsSsIdx && _lsSsAll[q].ss2 == (_lsSsIs2 != 0) && _lsSsAll[q].reg.kind != 0) {
      lsSsRegLoad(_lsSsAll[q].reg); snapRec[q] = 0;
      snap = &_lsSsAll[q];
    }
  recs.emplace_back(); recs.back().snap = snap;
  bool ok = build(recs.back(), ssY0) && lsSsBuildMore(recs, snapRec, nBase, share, build);
  lsSsRegLoad(keepReg); _lsSsT = keepT; _lsSsIdx = keepIdx; _lsSsNi = keepNi; _lsSsIs2 = keepIs2;
  return ok;
}

// what a kept record must share with the solve that replays it: the solve (rxAdjSolveKey), what is recorded, the sizes
static void lsKeepKey(lsAdjTlsT &T, rx_solve *rx, const rx_solving_options *op, const rx_solving_options_ind *ind,
                      int nBase) {
  rxAdjSolveKey(T.key, rx, op, ind);
  for (double v : {(double)T.passes, (double)T.keepPre, (double)nBase, (double)lsKeepSolveN(op, ind)})
    T.key.push_back(v);
}
// an inner solve keeps its record (not a subject lsKeepSimple declines, or one with a dose the forward cancelled:
// iniSubject clears that list, and replay does not restore it)
// T.mainRestart: not the steps a gradient solve would make (it restarts with opt.stiffRestart)
static bool lsKeepPut(lsAdjTlsT &T, rx_solve *rx, const rx_solving_options *op, rx_solving_options_ind *ind,
                      int nBase) {
  if (T.mainRestart || T.R->nStep() == 0 || !lsKeepSimple(rx, op, ind)) return false;
  if (ind->ignoredDosesN != NULL && ind->ignoredDosesN[0] > 0) return false;
  rxMemAssign(adjointSweep, T.A->solve, ind->solve, ind->solve + lsKeepSolveN(op, ind));
  lsKeepSaveInd(*T.A, op, ind, nBase);
  T.A->anyOff = T.anyOff;
  T.A->ini = _rxAdjIni.sets;
  std::swap(T.A->log, T.log); T.A->lagLog.swap(T.lagLog);
  lsKeepKey(T, rx, op, ind, nBase);
  rxStepRecKey(T.R, RX_STEP_REC_LSODA, T.key.data(), (int)T.key.size());
  std::vector<double, rxNoInit<double>> &k = T.R->k;
  rxMemResize(adjointSweep, k, lsKPos(*T.R));   // (a dropped corrector's rows)
  // (one long solve raises kHint for the ones after it: a kept record holds at most about twice what it uses)
  if (k.capacity() > 2 * k.size() + 1024) rxMemTag(adjointSweep, k.shrink_to_fit());
  return true;
}
// the recording of one forward solve; it ends with it, also when the solve throws (RX_PAR_SUBJECT catches that)
struct lsAdjRecording {
  lsAdjTlsT &T;
  lsAdjRecording(lsAdjTlsT &t, rx_solving_options_ind *ind) : T(t) { T.active = true; T.ind = ind; }
  ~lsAdjRecording() { T.active = false; T.ind = NULL; }
};
// The forward of ind_liblsodaadj_0: the solve (its steps go to the thread's record), or this very point's kept record.
// True: nothing more to do (the solve failed, or it was an inner solve that keeps its record and has no sweep to run).
static bool lsKeepForward(rx_solve *rx, rx_solving_options *op, struct lsoda_opt_t opt, int solveid,
                          t_dydt_liblsoda c_dydt_ll, t_update_inis u_inis, rx_solving_options_ind *ind, int cSub,
                          int nBase) {
  lsAdjTlsT &T = lsAdjTls;
  const bool stash = rxStepRecWant() != 0;
  rxStepRec *K = NULL;
  if (!stash && rxTteN() == 0 && rxStepKeepAsk(8, cSub)) {
    lsKeepKey(T, rx, op, ind, nBase);
    K = rxStepKeepGet(cSub, RX_STEP_REC_LSODA, T.key.data(), T.key.size());
  }
  // (iniSubject: what the forward starts with, pointers, sort, times)
  if (K != NULL && iniSubject(solveid, 0, ind, op, rx, u_inis)) {
    T.R = rxStepRecSweep(K); T.A = static_cast<lsAux *>(T.R->aux.get());
    rxStepKeepSpend(cSub, true);
    std::copy(T.A->solve.begin(), T.A->solve.end(), ind->solve);
    lsKeepLoadInd(*T.A, op, ind, nBase);
    T.anyOff = T.A->anyOff;
    std::swap(T.A->log, T.log); T.A->lagLog.swap(T.lagLog);
    T.log.of = ind;   // (the record is of this subject at this very point: rxStepKeepGet())
    _rxAdjIni.sets = T.A->ini;   // (the replay runs no reset, and its start not from this order of the records)
    return false;
  }
  // the repaired restart is for the recorded solve of a sweep; an inner solve that only keeps its record stays
  // bit-identical to liblsoda
  opt.stiffRestart = !stash;
  T.mainRestart = false;
  rxStepKeepSpend(cSub, false);   // spent, or about to be redone
  rxStepRecBegin(nBase, 1);
  rxStepRecScope close;
  T.R = (rxStepRec *)rxStepRecHandle();
  if (dynamic_cast<lsAux *>(T.R->aux.get()) == NULL) T.R->aux.reset(new lsAux());
  T.R->auxOn = true;
  T.A = static_cast<lsAux *>(T.R->aux.get());
  rxMemResize(adjointSweep, T.R->k, T.kHint);   // (its rows are written in place)
  {
    const lsAdjRecording on(T, ind);   // (ind_liblsoda0 installs the ctx hooks)
    const rxAdjLog::On applied(T.log, ind);
    T.lagLog.clear();
    ind_liblsoda0(rx, op, opt, solveid, c_dydt_ll, u_inis);
  }
  lsAdjSegClose(T);
  T.kHint = std::max(lsKPos(*T.R) + lsKPos(*T.R) / 16, T.kHint - T.kHint / 8);
  // this subject's failure, not op->badSolve, which any subject's sets
  const bool ok = ind->rc[0] >= 0 && ind->err == 0;
  if (stash) rxStepRecEnd(cSub, ok && lsKeepPut(T, rx, op, ind, nBase));
  else T.R = rxStepRecSweep(T.R);
  return stash || !ok;
}

// What the reverse of the records asks of this engine (adjTanJump.h, which describes each member); the solve and the
// sweep of ind_liblsodaadj_0 fill it in
struct lsAdjEng {
  const lsAdjSp *sp;
  int nSet = 0;
  std::function<void(int, std::vector<double> &)> before, after;
  std::function<void(int, bool, double, const double *, double *)> f;
  std::function<bool(int, int, bool)> isOff;
  std::function<void(double, const double *, std::vector<double> &)> jac;
  std::function<const double *(int)> F, L;
  std::function<const double *(int, double, double, const double *, int)> tab;
  std::function<const double *(double, const double *)> tabAt;
  std::function<void(int, const std::function<void()> &)> during;
  std::function<double(int, int)> val;
  std::function<double *(int)> mu;
  std::function<void(int, double)> mapX;
  std::function<void(const double *)> addX;
  template <class Fn> void eachJ(const std::vector<double> &J, int s, Fn &&fn) const {
    for (int e = sp->rowPtr[s]; e < sp->rowPtr[s + 1]; ++e) fn(sp->rw[e].a, J[sp->rw[e].k]);
  }
};
// The input quadratures of the list's infusions over a sweep: per infusion the sum over its steps of the entries of the
// step's vectors that the sets read, each entry once
struct lsWinSums {
  struct One { std::vector<int> at; std::vector<double> v; };
  std::vector<One> w;
  // T: the length of the vectors; idx(k, c, fn): fn(i, f) for each entry i of them that state c of set k reads
  template <class Idx> void init(rxAdjRecList &jl, int nSet, int T, Idx &&idx) {
    if (!jl.live.empty()) rxMemResize(adjointSweep, w, jl.W.size());
    for (int l : jl.live) if (!jl.W[l].per) {
      std::vector<char> on(T, 0);
      jl.eachSum(jl.W[l], nSet, [&](double &, int k, int c) { idx(k, c, [&](size_t i, double) { on[i] = 1; }); });
      for (int i = 0; i < T; ++i) if (on[i]) w[l].at.push_back(i);
      rxMemAssign(adjointSweep, w[l].v, T, 0.0);
    }
  }
  // a step of weight h in the part of the solve the list is in (rxAdjRecList::enter()), x its vectors
  void add(const rxAdjRecList &jl, double h, const double *x) {
    for (int l : jl.run) {
      double *v = w[l].v.data();
      for (int i : w[l].at) v[i] += h * x[i];
    }
  }
  // into the sums of the sets; val(v, k, c): state c of set k in the vectors v
  template <class Val> void end(rxAdjRecList &jl, int nSet, Val &&val) {
    for (size_t l = 0; l < w.size(); ++l) if (!w[l].at.empty())
      jl.quadWin(jl.W[l], 1.0, nSet, [&](int k, int c) { return val(w[l].v.data(), k, c); });
  }
};
// ---- a multiply record whose bioavailability reads a direction (the reversal's multPrep) ---------------------
// A multiply record x_c+ = m(p) x_c, m = raw F_c(p), whose F reads a direction.  With X = x_c-, S_d the recorded
// tangent of c along d, T_de the second-order tangent of it (recorded states of the state before the record),
// m_a = raw F_{par a}, m_ab = raw F_{par a, par b}:  S_d+ = m S_d + m_d X  and
// T_de+ = m T_de + m_d S_e + m_e S_d + m_de X.  The row gains nu+' D2K[W_a, W_b] =
//   raw [(n0 X + sum_d n_d S_d) F_ab + sum_d n_d X F_{d,ab}] + m_a G_b + m_b G_a + Q_a S_b + Q_b S_a
// (n0 = nu of x_c, n_d = nu of S_d, G_e = n0 S_e + sum_d n_d T_de, Q_e = sum_d n_d m_de), and the costate goes back
// by nu-_{x_c} = m nu+_{x_c} + sum_d m_d n_d.  The first part is doseX's contraction of the companion's F rows
// (dosePrep); the rest is rank-structured and formed per pair (multX).  lsMultPrep: 0 the F rows of c are absent (the
// first-order scaling of mapX is exact), 1 ready, -1 not formed (a tangent the second-order terms need is not
// carried)
struct lsMultT {
  int c = -1; double X = 0.0, raw = 0.0;
  std::vector<int> fam, famS;   // the directions whose tangent of c is a base state, and that state
  std::vector<double> m, m2, S, T;   // m_d, m_de, S_d, T_de (T by the family's index)
};
// the tangent of base-or-recorded state v along direction d (-1: none)
static inline int lsMultTan(const lsAdjPr &pr, int d, int v) {
  return v >= 0 && v < pr.nB ? pr.tan[(size_t)d * pr.nB + v] : -1;
}
// raw F_u (g1) and raw F_ur (g2) of compartment c's bioavailability rows, from H: the companion's states at the record
// (past the base states and the Jacobian)
static void lsMultRows(const lsAdjPr &pr, const double *H, double raw, int c, std::vector<double> &g1,
                       std::vector<double> &g2) {
  const int nb = pr.nB, nh = pr.nVar - nb, nrw = nh + 3;
  rxMemAssign(adjointSweep, g1, nh, 0.0); rxMemAssign(adjointSweep, g2, (size_t)nh * nh, 0.0);
  for (int e = pr.eF0; e < pr.eF1; ++e) {
    const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW, u = q[1] - nb, r = q[2] - nb;
    if (j / nrw != c || u < 0 || r < 0 || u >= nh || r >= nh) continue;
    if (j % nrw == nh + 1) g1[u] = raw * H[q[3]];
    else if (j % nrw == 0) g2[(size_t)u * nh + r] = g2[(size_t)r * nh + u] = raw * H[q[3]];
  }
}
// m_d, m_de, S_d and the family of c (false: a tangent the jump feeds is not carried); zp: the state before the record
static bool lsMultDirs(const lsAdjPr &pr, const std::vector<double> &zp, const std::vector<double> &g1,
                       const std::vector<double> &g2, int c, lsMultT &mlt) {
  const int nb = pr.nB, nd = pr.nDir, nh = pr.nVar - nb;
  const std::vector<int> &par = rk4sAdj().pairPar;
  auto pm = [&](int d) { return par[d] >= 0 && par[d] < nh ? par[d] : -1; };
  for (int d = 0; d < nd; ++d) {
    const int sd = lsMultTan(pr, d, c);
    mlt.m[d] = pm(d) >= 0 ? g1[pm(d)] : 0.0;
    if (mlt.m[d] != 0.0 && sd < 0) return false;   // (the tangent the jump S_d+ = .. + m_d X feeds is not carried)
    mlt.S[d] = sd >= 0 && sd < (int)zp.size() ? zp[sd] : 0.0;
    for (int e = 0; e < nd; ++e)
      mlt.m2[(size_t)d * nd + e] = pm(d) >= 0 && pm(e) >= 0 ? g2[(size_t)pm(d) * nh + pm(e)] : 0.0;
    if (sd >= 0 && sd < nb) { mlt.fam.push_back(d); mlt.famS.push_back(sd); }
  }
  return true;
}
// T_de of the family, by either order of the directions (false: needs a base tangent of a base tangent, or one that is
// carried by neither order)
static bool lsMultSecond(const lsAdjPr &pr, const std::vector<double> &zp, int c, lsMultT &mlt) {
  const int nb = pr.nB, nd = pr.nDir;
  auto zv = [&](int i) { return i >= 0 && i < (int)zp.size() ? zp[i] : 0.0; };
  for (int f = 0; f < (int)mlt.fam.size(); ++f) for (int e = 0; e < nd; ++e) {
    const int t1 = lsMultTan(pr, e, mlt.famS[f]), se = lsMultTan(pr, e, c), t2 = lsMultTan(pr, mlt.fam[f], se);
    if ((t1 >= 0 && t1 < nb) || (t2 >= 0 && t2 < nb)) return false;   // (fourth derivatives)
    if (t1 >= 0) mlt.T[(size_t)f * nd + e] = zv(t1);
    else if (t2 >= 0) mlt.T[(size_t)f * nd + e] = zv(t2);
    else if (se >= 0) return false;   // (both are carried, neither second-order tangent is)
  }
  return true;
}
// Tp: the recorded states before each record
static int lsMultPrep(const lsAdjPr &pr, const double *H, double raw, int c, int rec, const lsAux &Tp, int nBase,
                      lsMultT &mlt) {
  const int nd = pr.nDir;
  std::vector<double> g1, g2;
  lsMultRows(pr, H, raw, c, g1, g2);
  // the state before this record (the full state: the second-order tangents are not base states)
  const std::vector<double> *zp = NULL;
  for (size_t i = 0; i < Tp.preI.size() && zp == NULL; ++i) if (Tp.preI[i] == rec) zp = &Tp.preY[i];
  if (zp == NULL || (int)zp->size() < nBase || c >= (int)zp->size()) return -1;
  mlt.c = c; mlt.raw = raw; mlt.X = (*zp)[c];
  rxMemAssign(adjointSweep, mlt.m, nd, 0.0); rxMemAssign(adjointSweep, mlt.m2, (size_t)nd * nd, 0.0);
  rxMemAssign(adjointSweep, mlt.S, nd, 0.0); rxMemAssign(adjointSweep, mlt.T, (size_t)nd * nd, 0.0);
  mlt.fam.clear(); mlt.famS.clear();
  return lsMultDirs(pr, *zp, g1, g2, c, mlt) && lsMultSecond(pr, *zp, c, mlt) ? 1 : -1;
}

// x(0) of a subject that is solved twice: _inis() reads its covariates at t = 0 in the record order that the solve
// before left, so another forward (also the one-step one, when lsoda's steps are unstable) is given those of the first
struct lsAdjIni { t_update_inis f = NULL; bool start = false, again = false; std::vector<double> cov; };
RX_TLS_OBJ(static, lsAdjIni, lsAdjIniOf);
static void lsAdjIniRead(int id, double *y) {
  lsAdjIni &I = lsAdjIniOf;
  const rx_solving_options *op = rx_global.op;
  rx_solving_options_ind *ind = &(rx_global.subjects[id]);
  if (!I.start) { I.f(id, y); return; }   // (a reset: at its record)
  I.start = false;
  const int n = op->do_par_cov ? op->ncov : 0;
  if (!I.again) I.cov.clear();
  for (int k = 0; I.again && k < n; ++k) if (op->par_cov[k]) ind->par_ptr[op->par_cov[k] - 1] = I.cov[k];
  ind->cacheME = 0;
  const int in = ind->_update_par_ptr_in;
  if (I.again) ind->_update_par_ptr_in = 1;
  I.f(id, y);
  ind->_update_par_ptr_in = in;
  for (int k = 0; !I.again && k < n; ++k) I.cov.push_back(op->par_cov[k] ? ind->par_ptr[op->par_cov[k] - 1] : NA_REAL);
}

extern int lsAdjUnver_global;
// (probe.found on return: nothing reversed yet, the subject is to be solved again with `probe` in T.probe)
static void lsAdjSubject(rx_solve *rx, rx_solving_options *op, struct lsoda_opt_t opt,
                         int solveid, t_dydt_liblsoda c_dydt_ll, t_dydt c_dydt,
                         t_update_inis u_inis, lsAdjProbe &probe) {
  rxAdjArenaScope _adjArena(op->cores);   // this subject's backward work (src/rxAdjArena.h)
  int cSub = solveid; // subject id, not an rx->ordId position
  rx_solving_options_ind *ind = &(rx->subjects[cSub]);
  int nBase = op->adjNbase;
  int np    = op->adjNp;
  int eff   = rxEffNeq(ind, op);
  int fxOff = op->adjFxOff, fpOff = op->adjFpOff, sensOff = op->adjSensOff;
  // layout adjoint = 2: every derivative block is a row set of the Jacobian companion; the offsets (past the model's
  // lhs) say where their dense readers find them in the buffer that stands in for ind->lhs during the reversal
  const bool virt = (op->adjoint & 3) == 2;
  const int fxV = fxOff, fpV = fpOff;
  if (virt) fxOff = fpOff = -1;

  // ---- forward: run the ordinary liblsoda solve, with recording hooks on -------
  lsAdjTlsT &T = lsAdjTls;
  T.curN = 0; T.anyOff = false;
  _lsSsKind = 0; _lsSsBolusIi = 0.0; _lsSsBolusLag = -1.0; _lsSsInfLag = -1.0; _lsSsIs2 = 0; _lsSsCmt = -1; _lsSsT = 0.0; _lsSsIdx = -1; _lsSsNi = 2;   // reset the sticky ss snapshot
  _lsSsY.clear(); _lsSsAll.clear(); _lsSsOld.clear(); _adjSsOn.clear();
  _lsSsFixed = 0; _lsSsMdl = 0; _lsSsOver = _lsSsOverNow = 0;
      _lsSsMdlAmt = _lsSsMdlAmtRaw = 0.0;
  _lsSsDur = _lsSsDur2 = _lsSsRate = _lsSsRate2 = 0.0;
  const bool lsSeeded = rk4sSeedActive();
  const std::vector<char> lsTanCmt = lsTanSet(nBase);
  T.tanCmt = lsTanCmt;
  // this subject's outcome of the check (rxode2AdjCheckStat) is of this solve: a subject that returns early below, or needs
  // no check, must not keep the status an earlier solve left (the K-set driver is cleared only when it is set)
  if (lsSeeded) rxAdjChkStatPut(cSub, 0);
  const char *lsDbg = getenv("RX_LSADJ_SELFCHECK");   // debugging; "converged" / "executed" force one transpose form
  const bool lsForce = lsDbg != NULL && (!strcmp(lsDbg, "converged") || !strcmp(lsDbg, "executed"));
  T.passes = lsSeeded || lsForce;
  // the eta tangents, moved by the event sensitivities (adjTanJump.h)
  const rxAdjTanUse tanUse(rx, op, ind);
  const bool dosMod = tanUse.dosMod;
  const rxAdjTanQuiet tanQuiet(lsSeeded && tanUse.plain);
  const rxAdjTanLay tanL(nBase, np, (op->adjoint & 16) != 0);
  // (the state before each record: kept for a lag time that reads a direction, a multiply record whose F reads a
  // parameter, and for a lagged dose that switches a compartment on)
  T.keepPre = (lsSeeded && (rk4sAdj().h2Dep == 3 || rk4sAdj().h2Dep == 2)) || op->adjDlagOff >= 0 ||
    (op->adjDfOff >= 0 && rxAdjHasMult(ind));
  T.nbase = nBase;
  // (until the sweep has read it)
  const rxAdjLagLog::On lagReads(T.lagLog, ind, op->adjDlagOff >= 0 || rk4sAdj().h2Dep == 3);
  if (lsKeepForward(rx, op, opt, solveid, c_dydt_ll, u_inis, ind, cSub, nBase)) return;

  // (the thread's recording through plain references: every use of a thread_local in a shared library is a call)
  const lsAdjRec LSs{*T.R, (size_t)nBase, lsAdjElcoTab()}; std::vector<lsAdjSeg> &LSg = T.A->segs;
  if (LSs.size() == 0 || LSg.empty()) {   // no step taken: still at the initial conditions
    rk4sIniOnlyFill(op, ind, cSub, nBase, np, sensOff);
    return;
  }
  for (size_t i = 0; i < LSg.size(); ++i) {
    const rxStepSeg &g = T.R->seg[i];
    LSg[i].t0 = LSg[i].tP; LSg[i].stepBegin = g.n0; LSg[i].stepEnd = g.n1;
    LSg[i].y0.p = T.R->yStart.data() + i * (size_t)nBase;
  }
  size_t nStep = LSs.size();

  // The events at time t among the first `upTo` records, in the order the
  // forward solve applied them; y is the state at t, for a dose's F*amt.
  // Additive boluses (dPhi/dy=I) carry only their F/alag duals.
  // ss = 2 for pair rows (a layout without parameters): the added regimen's steady state is a term at the dose's
  // place among the events (ssPair), and the costate goes through unchanged
  const bool lsSs2Ev = lsSeeded && rk4sAdj().pairNDir > 0 && np == 0;
  auto ss2Only = [&](double t) {   // a time with an ss = 2 dose and no ss = 1 dose
    bool a2 = false, a1 = false;
    for (const lsSsSnap &S : _lsSsAll) if (fabs(S.t - t) < 1e-8) { if (S.ss2) a2 = true; else a1 = true; }
    return lsSs2Ev && a2 && !a1;
  };
  // The doses the solve applied and their reverse (adjTanJump.h); not with pair rows or tangent copies, nor without a
  // dosing modifier: those have the segment terms below
  if (T.A->jl) T.A->jl->restart(rx, op, ind, nBase, tanL);
  else T.A->jl.reset(new rxAdjRecList(rx, op, ind, nBase, tanL));
  rxAdjRecList &jl = *T.A->jl;
  // (with pair rows, the intervals of the steady states only)
  if (dosMod && np > 0) jl.build(T.log, eff, !(lsSeeded && rk4sAdj().pairNDir > 0));
  else jl.periods(T.log);
  lsRatesCheck(jl, LSg);
  const bool winOn = jl.winOk;
  // the state before record i as the solve reached it (NULL: not kept)
  auto preOfRec = [&](int i) -> const double * {
    for (size_t q = 0; q < T.A->preI.size() && i >= 0; ++q)
      if (T.A->preI[q] == i && (int)T.A->preY[q].size() >= nBase) return T.A->preY[q].data();
    return NULL;
  };
  // Whether the events at time t of segment sg (-1: of an observation) take the one in place i (from n_all_times on: a
  // pushed dose) at time te; prev: the segment before them (-1: none).  A record belongs to the first segment that
  // starts after it; a pushed dose within the tolerance of two (a stop that the steady-state solve pushed a rounding
  // error after its dose opens one) to the nearer, the earlier on a tie (#2388)
  auto lsTakes = [&](int i, double te, double t, int sg, int prev) {
    const double dt = fabs(te - t);
    if (dt > 1e-8) return false;
    const bool rec = i < ind->n_all_times;
    if (prev >= 0 && fabs(te - LSg[prev].t0) <= (rec ? 1e-8 : dt) && (!rec || i < LSg[prev].rec)) return false;
    if (sg < 0) return true;
    return rec ? i < LSg[sg].rec : sg + 1 >= (int)LSg.size() || !(fabs(te - LSg[sg + 1].t0) < dt);
  };
  auto lsEventsAt = [&](double t, int upTo, const double *y, int sg, int prev) {
    std::vector<lsAdjEv> evs;
    std::vector<double> _y;   // (filled at the first event)
    auto fillY = [&]() {
      if (!_y.empty()) return;
      rxMemAssign(adjointSweep, _y, eff, 0.0);
      std::copy_n(y, nBase, _y.begin());
    };
    for (int e = 0, nE = winOn ? (int)jl.order.size() : upTo; e < nE; ++e) {
      const int i = winOn ? jl.order[e] : e;
      // (an entry that a steady state added comes with its record, also when an observation of that time is before it)
      if ((i < ind->n_all_times ? i : jl.srcOf(i)) >= upTo) continue;
      if (!lsTakes(i, winOn ? jl.R[i].t : ind->timeThread[ind->ix[i]], t, sg, prev)) continue;
      fillY();
      const rxDoseReadAt rd(ind, jl.srcOf(i));   // (f() is read for this record)
      const rxAdjHistAt hs(ind, jl.historyOf(i));
      if (winOn && jl.takes(i) && jl.R[i].sw != 0) {
        evs.push_back({jl.R[i].sw > 0 ? 22 : 23, jl.R[i].c, 1.0, 0.0, 0.0}); evs.back().rec = i;
        continue;
      }
      if (winOn && jl.takes(i) && jl.R[i].g == 1.0 && !jl.R[i].timesX && !jl.R[i].half) {   // a bolus
        const rxAdjRec &r = jl.R[i];
        evs.push_back({0, r.c, 1.0, r.b, getAmt(ind, ind->id, r.c, r.b, t, _y.data()), ind->_newind, 0.0, false,
            i});
        continue;
      }
      if (i >= ind->n_all_times) continue;
      const int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev)) continue;
      if (ev == 3) { evs.push_back({3, -1, 1.0, 0.0, 0.0}); evs.back().ini = rk4sResetsTo(ind, i + 1); continue; }
      {
        // the stop of the F-only copy of a modeled-rate infusion (an eta in f()): a bolus f(T) amt at the stop (the start does nothing)
        int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
        if ((_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) && _cmt >= 0 && _cmt < nBase &&
            !lsTanCmtIs(lsTanCmt, _cmt) && rxIiFOnly(getIi(ind, ind->ix[i])) &&
            !isIgnoredDoseRecord(ind, ind->ix[i])) {   // (cancelled with its infusion)
          double amt = getDoseM1(ind, ind->ix[i]);
          evs.push_back({0, _cmt, 1.0, amt, getAmt(ind, ind->id, _cmt, amt, t, _y.data()), ind->_newind});
          continue;
        }
      }
      if (!lsDoseRec(lsTanCmt, ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_cmt < 0 || _cmt >= nBase) continue;
      // a compartment switched off: x_c := its initial value (the record's whole state map; its right-hand side is held
      // at 0 until a dose or an evid = 2 record switches it on, which changes no state: the on flags are per segment)
      if (_wh0 == EVID0_OFF) { evs.push_back({20, _cmt, 0.0, 0.0, 0.0}); evs.back().rec = i; continue; }
      // an evid = 2 record's zero dose switches its compartment on at its data time (no lag): no jump
      if (_wh0 == EVID0_ONDOSE) continue;
      if (_whI == 0 && _wh0 == EVID0_PHANTOM) {   // a phantom dose is not applied: no state map (its time moves with a lag time)
        if (op->adjDlagOff >= 0) { evs.push_back({21, _cmt, 1.0, 0.0, 0.0}); evs.back().rec = i; }
        continue;
      }
      // an ss = 1 dose (a bolus, or an infusion's start, not its stop) replaces
      // the state with Y_ss(p)
      if ((_wh0 == EVID0_SS || _wh0 == EVID0_SSINF || _wh0 == EVID0_SS0) && (_whI == 0 || getDose(ind, ind->ix[i]) > 0)) {
        evs.push_back({8, _cmt, 1.0, 0.0, 0.0});
        // a classic ss = 1 record (not split into SS0 + its dose) and a steady-state constant infusion land at their lagged
        // time as a whole
        evs.back().rec = i; evs.back().ssLag = _wh0 == EVID0_SS || _wh0 == EVID0_SSINF;
        continue;
      }
      // an ss = 2 dose adds the added regimen's steady state to the state (type 9)
      if (!lsSs2Ev && (_wh0 == EVID0_SS2 || _wh0 == EVID0_SS20) && (_whI == 0 || getDose(ind, ind->ix[i]) > 0)) {
        if (!lsSs2Had(evs, i)) {
          evs.push_back({9, _cmt, 1.0, 0.0, 0.0});
          evs.back().rec = i; evs.back().ssLag = _wh0 == EVID0_SS2;
        }
        continue;
      }
      if (_wh0 == EVID0_SS || _wh0 == EVID0_SSINF || _wh0 == EVID0_SS0 || (!lsSs2Ev && (_wh0 == EVID0_SS20 || _wh0 == EVID0_SS2))) continue;   // an ss record into a lagged compartment (SS0) is not itself a dose: its plain record carries the lag
      if (_whI == EVIDF_INF_RATE && getIi(ind, ind->ix[i]) < 0.0) {
        // the stop-only copy of a fixed-rate window: a bolus of rate * D0 at the stop (the start does nothing)
        double dose = getDose(ind, ind->ix[i]);
        if (dose < 0.0 && !isIgnoredDoseRecord(ind, ind->ix[i])) {
          double amt = -dose * rk4sFOnlyD0(ind, ind->ix[i]);
          evs.push_back({0, _cmt, 1.0, amt, getAmt(ind, ind->id, _cmt, amt, t, _y.data()), ind->_newind});
        }
        continue;
      }
      // a dose a reset cancelled (evid 3 or an ss dose, before or at its landing time) is not applied: no state map
      if ((_whI == 0 || _whI == EVIDF_REPLACE || _whI == EVIDF_MULT) && isIgnoredDoseRecord(ind, ind->ix[i])) continue;
      if (_whI == 0) {
        double amt = getDose(ind, ind->ix[i]);
        evs.push_back({0, _cmt, 1.0, amt, getAmt(ind, ind->id, _cmt, amt, t, _y.data()), ind->_newind, 0.0, false, i});
        evs.back().ss2 = _wh0 == EVID0_SS2 || _wh0 == EVID0_SS20;
      } else if (lsSs2Ev && _wh0 == EVID0_SS2 && getDose(ind, ind->ix[i]) > 0) {
        evs.push_back({0, _cmt, 1.0, 0.0, 0.0});   // an ss = 2 infusion's start: its place among the events (no jump of its own here)
        evs.back().ss2 = true;
      } else if (_whI == EVIDF_REPLACE) {
        double raw = getDose(ind, ind->ix[i]);
        evs.push_back({5, _cmt, 0.0, raw, getAmt(ind, ind->id, _cmt, raw, t, _y.data())}); evs.back().rec = i;
      } else if (_whI == EVIDF_MULT) {
        double raw = getDose(ind, ind->ix[i]);
        evs.push_back({6, _cmt, getAmt(ind, ind->id, _cmt, raw, t, _y.data()), raw, 0.0}); evs.back().rec = i;
      }
      // (modeled rate/dur infusion on/off open a segment but are not a state jump;
      //  their dR/dp dual is reconstructed as windows below, not here.)
    }
    // the doses the steady-state solve pushed itself (a lag longer than ii: the earlier intervals' boluses arriving in this one)
    for (int j = 0; !winOn && j < ind->extraDoseN[0]; ++j) {
      int cur = -1 - j;
      if (isIgnoredExtraDose(ind, j)) continue;
      int ev = getEvid(ind, cur);
      if (!isDose(ev) || !lsTakes(ind->n_all_times + j, getAllTimes(ind, cur), t, sg, prev)) continue;
      fillY();
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_cmt < 0 || _cmt >= nBase || _whI != 0 || _wh0 != EVID0_REGULAR) continue;
      double amt = getDose(ind, cur);
      const rxDoseReadAt rd(ind, cur);
      evs.push_back({0, _cmt, 1.0, amt, getAmt(ind, ind->id, _cmt, amt, t, _y.data()), 2});
    }
    for (lsAdjEv &E : evs) if (E.type == 6 && preOfRec(E.rec) != NULL) E.pre = preOfRec(E.rec)[E.cmt];
    return evs;
  };
  std::vector<std::vector<int> > lsFam;   // lsFam[c]: the pair tangents of c among the solve's states (filled with the pair rows)
  // the events at each segment's start time (seg 0 included, for a modeled-F/lag
  // dose or a jump at t0)
  for (size_t sg = 0; sg < LSg.size(); ++sg)
    LSg[sg].ev = lsEventsAt(LSg[sg].t0, ind->n_all_times, LSg[sg].y0.data(), (int)sg, (int)sg - 1);

  // Each infusion window's dose: its time, the segment whose start state it reads,
  // and cmt.  Its dR/dp and dF/dp rows are read there before the sweep
  // (lsWinRows), as the forward solve read rate()/dur()/f(), not at the step (#2475).
  // rec: its record's sorted position
  struct lsAdjWin { double t; int seg, cmt, rec; };
  std::vector<lsAdjWin, rxAdjAlloc<lsAdjWin, true> > lsWin;   // the heap kind
  auto lsWinAdd = [&](double t, int seg, int cmt, int rec) -> int {   // seg < 0: the last segment starting by t
    int s0 = seg;
    if (s0 < 0) { s0 = 0; for (size_t sg = 0; sg < LSg.size() && LSg[sg].t0 <= t + 1e-8; ++sg) s0 = (int)sg; }
    lsWin.push_back({t, s0, cmt, rec});
    return (int)lsWin.size() - 1;
  };

  // a reset or an ss = 1 dose at segment sg's start wipes the state there: a regular window's stop at that time moves
  // nothing
  // after it, whichever record comes first (#2388)
  auto lsSegWipes = [&](size_t sg) {
    for (const lsAdjEv &E : LSg[sg].ev) if (E.type == 3 || E.type == 8) return true;
    return false;
  };
  // An infusion start/stop opening a segment changes the rate into its cmt by the
  // jump in InfusionRate across the segment boundary.  A modeled alag() moves that
  // time; a modeled F scales a fixed-dur rate (forcing rawRate*dF over the window) or
  // stretches a fixed-rate window (amtRaw*dF at its off boundary).
  if (!winOn && (op->adjDlagOff >= 0 || op->adjDfOff >= 0)) {
    // open fixed windows: cmt, start key, first segment, raw rate, fixed dur or rate
    // win: its lsWin entry; f: its F at the start
    struct lsFxWin { int cmt, key; size_t seg; double raw; bool isDur; int win; double f; };
    std::vector<lsFxWin> fxOpen;
    // a record that ends the running infusions of c (-1: of every compartment; their stops are then ignored): a
    // fixed-dur
    // window opened before segment `open` has forced up to segment sg, a fixed-rate one has no stretched end
    auto fxCut = [&](int c, size_t sg, size_t open) {
      for (size_t w = fxOpen.size(); w-- > 0;) {
        const lsFxWin W = fxOpen[w];
        if ((c >= 0 && W.cmt != c) || W.seg >= open) continue;
        if (W.isDur) for (size_t s2 = W.seg; s2 < sg; ++s2) lsAdjAddB(LSg[s2].winF, W.win, W.raw);
        fxOpen.erase(fxOpen.begin() + w);
      }
    };
    std::vector<std::pair<int, int> > lagKeyRec;   // an infusion's start key and the record that starts it: a stop moves with its start's lag
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      lsAdjSeg &Sg = LSg[sg];
      if ((int)Sg.infRate.size() != nBase) continue;
      for (int i = 0; i < ind->n_all_times; ++i) {
        if (fabs(ind->timeThread[ind->ix[i]] - Sg.t0) > 1e-8) continue;
        int ev = getEvid(ind, ind->ix[i]);
        if (ev == 3) { fxCut(-1, sg, (size_t)-1); continue; }
        if (!isObs(ev) && isDose(ev)) {
          int _wo, _co, _wo100, _woI, _wo0; getWh(ev, &_wo, &_co, &_wo100, &_woI, &_wo0);
          if (_wo0 == EVID0_OFF) { fxCut(_co, sg, (size_t)-1); continue; }
          // a steady-state dose cancels the infusions that started before it, not those of its own group
          if (rk4sSsCancels(_wo0, _woI, getDose(ind, ind->ix[i]))) fxCut(-1, sg, sg);
        }
        int c = rk4sInfusionEventCmt(ev, nBase, true);
        if (lsInfCmtBad(lsTanCmt, c)) continue;
        double prev = (sg > 0 && (int)LSg[sg - 1].infRate.size() == nBase) ? LSg[sg - 1].infRate[c] : 0.0;
        double dR = Sg.infRate[c] - prev;
        int _wh, _c, _wh100, _whI, _wh0; getWh(ev, &_wh, &_c, &_wh100, &_whI, &_wh0);
        // (a classic ss = 2 infusion's start and stop, flag 20, land at their lagged time as a plain one's do)
        if (op->adjDlagOff >= 0 && (_wh0 == EVID0_REGULAR || _wh0 == EVID0_SS2) && dR != 0.0) {
          if (Sg.lagRate.empty()) { rxAdjAssign(Sg.lagRate, nBase, 0.0); rxAdjAssign(Sg.lagRec, nBase, -1.0); }
          Sg.lagRate[c] = dR;
          // the lag was read at the start's record for a start; a stop is the start's lagged time plus the duration, with
          // alag() read at the stop's own record (rxControl(doseAtRecord = TRUE): at the start's)
          const int lagKey = rk4sInfusionStartKey(ind, ind->ix[i]);
          int lagAt = i;
          if (!(getDose(ind, ind->ix[i]) > 0.0)) {
            if (rx->doseAtRecord) {
              lagAt = -1;
              for (size_t w = lagKeyRec.size(); w-- > 0;) if (lagKeyRec[w].first == lagKey) { lagAt = lagKeyRec[w].second; break; }
            }
          } else {
            lagKeyRec.push_back(std::make_pair(lagKey, i));
          }
          Sg.lagRec[c] = lagAt;
        }
        if (op->adjDfOff < 0 || (_whI != EVIDF_INF_RATE && _whI != EVIDF_INF_DUR)) continue;
        if (_whI == EVIDF_INF_RATE && getIi(ind, ind->ix[i]) < 0.0) continue;   // a stop-only copy: no window of its own
        std::vector<double> _y(eff, 0.0);
        for (int b = 0; b < nBase; ++b) _y[b] = Sg.y0[b];
        double f = getAmt(ind, ind->id, c, 1.0, Sg.t0, _y.data());
        if (f == 0.0) continue;
        double raw = getDose(ind, ind->ix[i]);   // the record's raw rate (negative at a stop)
        int key = rk4sInfusionStartKey(ind, ind->ix[i]);
        if (raw > 0.0) { fxOpen.push_back({c, key, sg, raw, _whI == EVIDF_INF_DUR,
            lsWinAdd(Sg.t0, (int)sg, c, i), f}); continue; }
        // F stretches a fixed-rate window's data-time length (handleInfusionItem()): t_off moves by it times dF
        const double d0 = rk4sFOnlyD0(ind, ind->ix[i]);
        // the window this stop closes: its own start, else the most recent one
        int wi = -1;
        for (size_t w = fxOpen.size(); w-- > 0;) {
          if (fxOpen[w].cmt != c) continue;
          if (key >= 0 && fxOpen[w].key == key) { wi = (int)w; break; }
          if (wi < 0) wi = (int)w;
        }
        if (wi < 0) continue;
        const lsFxWin W = fxOpen[wi];
        fxOpen.erase(fxOpen.begin() + wi);
        if (_whI == EVIDF_INF_DUR) {
          for (size_t s2 = W.seg; s2 < sg; ++s2) lsAdjAddB(LSg[s2].winF, W.win, W.raw);
        } else if (!lsSegWipes(sg)) {
          lsAdjAddB(Sg.offWF, W.win, W.raw * (d0 > 0.0 ? d0 : (Sg.t0 - LSg[W.seg].t0) / W.f));
        }
      }
    }
    // the infusion starts / stops the steady-state solve pushed itself (a lagged ss infusion): their times move with the lag too
    if (op->adjDlagOff >= 0)
      for (size_t sg = 0; sg < LSg.size(); ++sg) {
        lsAdjSeg &Sg = LSg[sg];
        if ((int)Sg.infRate.size() != nBase) continue;
        for (int j = 0; j < ind->extraDoseN[0]; ++j) {
          int cur = -1 - j;
          if (isIgnoredExtraDose(ind, j) || fabs(getAllTimes(ind, cur) - Sg.t0) > 1e-8) continue;
          // (a stop the ss solve keeps for itself is a rate-adjust record: any infusion flag counts here)
          int _wh, c, _wh100, _whI, _wh0; getWh(getEvid(ind, cur), &_wh, &c, &_wh100, &_whI, &_wh0);
          if (c < 0 || c >= nBase || (_whI != EVIDF_INF_RATE && _whI != EVIDF_INF_DUR)) continue;
          double prev = (sg > 0 && (int)LSg[sg - 1].infRate.size() == nBase) ? LSg[sg - 1].infRate[c] : 0.0;
          double dR = Sg.infRate[c] - prev;
          if (dR != 0.0) {   // (no record of its own: the lag dual is the segment's, lagRec stays -1)
            if (Sg.lagRate.empty()) { rxAdjAssign(Sg.lagRate, nBase, 0.0); rxAdjAssign(Sg.lagRec, nBase, -1.0); }
            Sg.lagRate[c] = dR;
          }
        }
      }
    // a fixed-dur window still open when the solve ends (its stop lies past the
    // last record solved) forces every remaining segment
    for (size_t w = 0; w < fxOpen.size(); ++w)
      if (fxOpen[w].isDur)
        for (size_t s2 = fxOpen[w].seg; s2 < LSg.size(); ++s2) lsAdjAddB(LSg[s2].winF, fxOpen[w].win, fxOpen[w].raw);
  }

  // Reconstruct modeled rate()/dur() infusion windows for the dR/dp dual: pair each
  // ON event with its matching OFF and derive R = F*amt/(t_off-t_on).  Segments in
  // [t_on,t_off) get the in-window forcing; the segment at t_off gets the off-
  // boundary transversality.  durMult = 1 for rate(), F*amt for dur().  A modeled F
  // adds amtRaw/dur*dF to the dur() forcing and amtRaw*dF at the rate() off boundary
  // (t_off = t_on + F*amt/rate).
  // A modeled infusion's stop that the forward solve ignored (a reset record cancelled the running infusion: an
  // evid = 3 or a steady-state dose zeroes every rate): the window ends at that record, which does not move.
  auto stopIgnored = [&](int offRaw) -> bool {
    return isIgnoredDoseRecord(ind, offRaw) != 0;
  };
  // the first record inside (tOn, tOff) that cancels the infusion of cmt, else -1
  auto resetAfter = [&](double tOn, double tOff, int cmt) -> double {
    double tc = -1.0;
    for (int j = 0; j < ind->n_all_times; ++j) {
      const int ej = getEvid(ind, ind->ix[j]);
      if (isObs(ej)) continue;
      const double te = ind->timeThread[ind->ix[j]];
      if (te <= tOn + 1e-9 || te >= tOff - 1e-9 || (tc >= 0.0 && te >= tc)) continue;
      int _w2, _c2, _w1002, _wI2, _w02; getWh(ej, &_w2, &_c2, &_w1002, &_wI2, &_w02);
      const bool ssDose = _w02 == EVID0_SS || _w02 == EVID0_SS2 || _w02 == EVID0_SS0 || _w02 == EVID0_SS20 ||
        _w02 == EVID0_SSINF;
      if (ej == 3 || (isDose(ej) && (ssDose || (_w02 == EVID0_OFF && _c2 == cmt)))) tc = te;
    }
    return tc;
  };
  // A modeled ss infusion as long as ii or longer (#2371) at tOn into cmt: the earlier periods' infusions still running
  // at the dose run into the window too, at the rate read there, and end by the stops the steady-state solve pushed
  // (the oldest at tOn + dur - over*ii), each moving with the duration; a later reset cuts them.
  auto lsSsLongWindows = [&](double tOn, int cmt, bool isDur, double amtRaw, int win) {
    for (const lsSsSnap &S : _lsSsAll) {
      const lsSsReg &G = S.reg;
      if (fabs(S.t - tOn) > 1e-8 || G.mdl <= 0 || G.over <= 0 || G.cmt != cmt || G.rate == 0.0) continue;
      const double amt = G.mdlAmt, R1 = G.rate / (G.over + 1), dur = amt / R1, ii = G.dur + G.dur2;
      const double durMult = isDur ? amt : 1.0;
      // (those ending at the dose itself, one as long as a multiple of ii, keep only the term of their moving stop
      // there)
      for (int k = G.over; k >= 1; --k) {
        double tOff = std::max(tOn, tOn + dur - k * ii);
        const double tc = resetAfter(tOn, tOff, cmt);
        const bool cut = tc >= 0.0;
        if (cut) tOff = tc;
        bool offDone = cut;
        for (size_t sg = 0; sg < LSg.size(); ++sg) {
          const double t0s = LSg[sg].t0;
          if (!offDone && fabs(t0s - tOff) < 1e-8) {
            lsAdjAddB(LSg[sg].offWR, win, -dur * durMult);
            if (!isDur) lsAdjAddB(LSg[sg].offWF, win, amtRaw);
            offDone = true;
          } else if (t0s >= tOn - 1e-8 && t0s < tOff - 1e-8) {
            lsAdjAddB(LSg[sg].winR, win, durMult);
            if (isDur) lsAdjAddB(LSg[sg].winF, win, amtRaw / dur);
          }
        }
      }
      return;
    }
  };
  bool hasInfusion = false;
  const bool mdWin = !winOn && op->adjDrateOff >= 0;
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, ind->ix[i]);
    if (isObs(ev) || !lsDoseRec(lsTanCmt, ev)) continue;
    int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
    if (_whI == EVIDF_INF_RATE || _whI == EVIDF_INF_DUR ||
        _whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON ||
        _whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) hasInfusion = true;
    if ((_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) && _cmt >= 0 && _cmt < nBase && mdWin &&
        rxIiFOnly(getIi(ind, ind->ix[i]))) {
      // the copy over the source's window with an infusion of its own (rate(T)): the forcing dr_T/dp over the window (a modeled duration's
      // rate is per unit raw amount); the window's end and the stop terms come from the move records below
      if (rxIiHasRate(getIi(ind, ind->ix[i])) && ind->ix[i] + 1 < ind->n_all_times) {
        double tOn = ind->timeThread[ind->ix[i]], tOff = ind->timeThread[ind->ix[i] + 1];
        double durMult = (_whI == EVIDF_MODEL_DUR_ON) ? getDose(ind, ind->ix[i]) : 1.0;
        const int win = lsWinAdd(tOn, -1, _cmt, i);
        for (size_t sg = 0; sg < LSg.size(); ++sg)
          if (LSg[sg].t0 >= tOn - 1e-8 && LSg[sg].t0 < tOff - 1e-8) lsAdjAddB(LSg[sg].winR, win, durMult);
      }
      continue;
    }
    if ((_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) && _cmt >= 0 && _cmt < nBase && mdWin) {
      double tOn = ind->timeThread[ind->ix[i]];
      double amtRaw = getDose(ind, ind->ix[i]);
      bool isDur = (_whI == EVIDF_MODEL_DUR_ON);
      // its OFF event: the record right after the start (as the forward solve pairs
      // them), else the next off time > tOn into the same cmt
      double tOff = R_PosInf;
      int ixOff = ind->ix[i] + 1, offRow = -1;
      if (ixOff < ind->n_all_times) {
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(getEvid(ind, ixOff), &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) { tOff = ind->timeThread[ixOff]; offRow = ixOff; }
      }
      for (int j = 0; !R_FINITE(tOff) && j < ind->n_all_times; ++j) {
        int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) {
          double te = ind->timeThread[ind->ix[j]]; if (te > tOn + 1e-9) { tOff = te; offRow = ind->ix[j]; }
        }
      }
      const double dur0 = tOff - tOn;   // the rate is F*amt/dur whichever record ends the window
      bool cutOff = false;
      // (an ss dose's own stop is always ignored: its regimen is a record of its own)
      if (_wh0 == EVID0_REGULAR && R_FINITE(tOff) && offRow >= 0 && stopIgnored(offRow)) {
        const double tc = resetAfter(tOn, tOff, _cmt);
        if (tc < 0.0) {
          rk4sRefuse(op, ind, nBase, np, sensOff,
                     "a modeled infusion's stop was cancelled by a record the sweep does not know");
          return;
        }
        tOff = tc; cutOff = true;
      // a reset or later ss dose cancels an ss dose's window too
      } else if (_wh0 != EVID0_REGULAR && R_FINITE(tOff)) {
        const double tc = resetAfter(tOn, tOff, _cmt);
        if (tc >= 0.0) { tOff = tc; cutOff = true; }
      }
      // a compartment switched off inside the window ends it there: the end does not move with the parameters

      for (int j = 0; j < ind->n_all_times; ++j) {
        const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        const double te = ind->timeThread[ind->ix[j]];
        if (_wh02 == EVID0_OFF && _cmt2 == _cmt && te > tOn + 1e-9 && te < tOff - 1e-9) { tOff = te; cutOff = true; }
      }
      if (!R_FINITE(tOff) || tOff - tOn < 1e-12) continue;
      std::vector<double> _y(eff, 0.0);             // F evaluated at the window's start state
      for (size_t sg = 0; sg < LSg.size(); ++sg)
        if (fabs(LSg[sg].t0 - tOn) < 1e-8) { for (int c = 0; c < nBase; ++c) _y[c] = LSg[sg].y0[c]; break; }
      // F*amt as the forward solve read it (lsAdjPostEvent()), else read at the window's start
      double amt = NA_REAL;
      for (size_t k = 0; k < T.A->amtI.size(); ++k) if (T.A->amtI[k] == ind->ix[i]) { amt = T.A->amtV[k]; break; }
      if (ISNA(amt)) amt = getAmt(ind, ind->id, _cmt, amtRaw, tOn, _y.data());
      double R = amt / dur0;
      double durMult = isDur ? amt : 1.0;
      const int win = lsWinAdd(tOn, -1, _cmt, i);
      for (size_t sg = 0; sg < LSg.size(); ++sg) {
        double t0s = LSg[sg].t0;
        if (t0s >= tOn - 1e-8 && t0s < tOff - 1e-8) {
          lsAdjAddB(LSg[sg].winR, win, durMult);
          if (isDur) lsAdjAddB(LSg[sg].winF, win, amtRaw / dur0);
        } else if (!cutOff && fabs(t0s - tOff) < 1e-8 && !lsSegWipes(sg)) {
          lsAdjAddB(LSg[sg].offWR, win, -(amt / R) * durMult);
          if (!isDur) lsAdjAddB(LSg[sg].offWF, win, amtRaw);
          if (offRow >= 0 && rxIiNetZero(getIi(ind, offRow))) {   // the stop of a net-zero tangent infusion: it takes -F*amt back
            lsAdjAddW(LSg[sg].stopAmt, nBase, _cmt, -amt);
            lsAdjAddW(LSg[sg].stopRaw, nBase, _cmt, -amtRaw);
            lsAdjAddW(LSg[sg].offR, nBase, _cmt, R);
          }
        }
      }
      lsSsLongWindows(tOn, _cmt, isDur, amtRaw, win);
    }
  }

  // the stop-only copies of fixed-rate windows (an eta in f()): the bolus at each stop moves with the stop, t_stop = t_on + F_src D0
  for (int i = 0; i < ind->n_all_times; ++i) {
    int ev = getEvid(ind, ind->ix[i]);
    if (isObs(ev) || !lsSsRec(lsTanCmt, ev) || isIgnoredDoseRecord(ind, ind->ix[i])) continue;
    int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
    double ii = getIi(ind, ind->ix[i]);
    if (_cmt < 0 || _cmt >= nBase) continue;
    double tS = ind->timeThread[ind->ix[i]], D0 = 0.0, CR = 0.0, bolusRaw = 0.0, RT = 0.0, moveW = 0.0;
    int src = -1;
    bool isDurRow = false;
    if (_whI == EVIDF_INF_RATE && ii < 0.0 && getDose(ind, ind->ix[i]) < 0.0) {
      D0 = rk4sFOnlyD0(ind, ind->ix[i]);
      src = (int)(-ii + 0.5) - 1;
      bolusRaw = -getDose(ind, ind->ix[i]) * D0;
    } else if ((_whI == EVIDF_MODEL_RATE_OFF || _whI == EVIDF_MODEL_DUR_OFF) && rxIiFOnly(ii)) {
      // the window of the source's modeled rate: t_stop - t_on = F_src A / R_src, d t_stop = (A dF_src - (t_stop - t_on) dR_src) / R_src;
      // of its modeled duration: d t_stop = d dur = -dur^2 d(1/dur)
      src = rxIiSrc(ii);
      isDurRow = (_whI == EVIDF_MODEL_DUR_OFF);
      double tOn = ind->timeThread[ind->ix[i] - 1];
      bolusRaw = getDoseM1(ind, ind->ix[i]);
      double win = tS - tOn;
      if (src >= 0 && src < nBase && win > 0.0) {
        std::vector<double> _y0(eff, 0.0);
        for (size_t sg = 0; sg < LSg.size(); ++sg) if (fabs(LSg[sg].t0 - tS) < 1e-8) { for (int b = 0; b < nBase; ++b) _y0[b] = LSg[sg].y0[b]; break; }
        double Rs = getAmt(ind, ind->id, src, bolusRaw, tOn, _y0.data()) / win;
        if (isDurRow) CR = -win * win;
        else if (Rs != 0.0) { D0 = bolusRaw / Rs; CR = -win / Rs; }
        RT = -getDose(ind, ind->ix[i]);   // the copy's own infusion rate over the window (0: it declares no rate())
        if (RT != 0.0) moveW = (isDurRow ? bolusRaw : 1.0) * win;
      }
    }
    if (src < 0 || src >= nBase || (D0 == 0.0 && CR == 0.0)) continue;
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      if (fabs(LSg[sg].t0 - tS) > 1e-8) continue;
      std::vector<double> _y(eff, 0.0);
      for (int b = 0; b < nBase; ++b) _y[b] = LSg[sg].y0[b];
      double amtF = getAmt(ind, ind->id, _cmt, bolusRaw, tS, _y.data()) - RT * (tS - ((_whI == EVIDF_INF_RATE) ? tS : ind->timeThread[ind->ix[i] - 1]));
      lsAdjAddW(LSg[sg].moveAmt, nBase, _cmt, amtF);
      if (moveW != 0.0) lsAdjAddW(LSg[sg].moveW, nBase, _cmt, moveW);
      lsAdjAddW(LSg[sg].moveD0, nBase, _cmt, D0);
      lsAdjAddW(LSg[sg].moveCR, nBase, _cmt, CR);
      lsAdjAddW(LSg[sg].moveSrc, nBase, _cmt, (double)src);
    }
  }

  std::vector<double> A(eff, 0.0);
  std::vector<double> Pmat;   // (the self-check's replay)
  std::vector<int> piv;
  int maxRows = 2;
  for (size_t s = 0; s < nStep; ++s) maxRows = std::max(maxRows, std::max(LSs.nq(s), LSs.nqNext(s)) + 1);
  Pmat.assign((size_t)nBase * nBase, 0.0);
  piv.assign(nBase, 0);
  double *lhs = ind->lhs;

  // The transpose of a recorded step.  A seeded solve: the implicit-function form (I - h el1 J(y_accepted))^-T, the
  // transpose of the step's formula at its accepted state, except for a step on which liblsoda's corrector was
  // "converged" only in a norm that ignores an unresolved fast mode: (i) the step lies past the real stability limit
  // of its formula for some state c (h J_cc < -lsAdjStabLimit), or (ii) it is Adams-labelled with h J_cc < -5 and the
  // formula's converged scalar step keeps that mode (spectral radius above 1/2; BDF damps it).  Such a step is
  // transposed as executed, corrector pass by pass.  The solver the user chose is the one reversed: no other solver
  // is substituted.  A subject whose reversal still cannot be trusted is flagged by the check (ok = 0).
  // The per-observation (not seeded) interface keeps the implicit-function form on every step and the dop853s
  // fallback of a subject whose recorded Adams steps are unstable (lsAdjStepRho).
  // RX_LSADJ_SELFCHECK (debugging): prints the replay of the transposed map against the recorded solve;
  // "converged" / "executed" also force the implicit-function form / the executed passes on every step, record the
  // passes of a per-observation solve too, and skip its dop853s fallback (so the replay is of liblsoda's own steps).
  const int lsMode = lsDbg != NULL && !strcmp(lsDbg, "executed") ? 2 : (!lsSeeded || (lsDbg != NULL && !strcmp(lsDbg, "converged")) ? 1 : 0);
  const bool lsConv = lsMode != 2;
  const double lsP0 = 5.0, lsP1 = 0.5;
  lsAdjSp sp;   // the small-block transpose when a Jacobian companion is registered, otherwise the dense one
  sp.init(ind, cSub, nBase, np, eff);
  if (fxOff < 0 && !sp.on) {   // no dense J lhs: the companion gives J
    rk4sRefuse(op, ind, nBase, np, sensOff, "the expansion has no Jacobian lhs and no Jacobian companion is registered");
    return;
  }
  // The steady-state record build reads F_X / F_p as lhs blocks.  An expansion with the dose blocks as lhs but no dense
  // J (jac = FALSE, vjp = TRUE) gets them from the companion: during the build a stand-in buffer (the model's lhs, then
  // F_X and F_p) is ind->lhs.
  const bool ssStand = fxOff < 0 && !virt && sp.on && _lsSsKind != 0;
  const int ssFx = virt ? fxV : (ssStand ? op->nlhs : fxOff), ssFp = virt ? fpV : (ssStand ? op->nlhs + nBase * nBase : fpOff);
  std::vector<double> lhsV;
  struct LhsBack { rx_solving_options_ind *i; double *p; ~LhsBack() { i->lhs = p; rxAdjLhsFn = NULL; rxAdjLhsCtx = NULL; } } lhsBack{ind, ind->lhs};
  if (virt && sp.on) {
    const int o6[6] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDx0Off, fxV, fpV};
    int mx = 0;
    sp.offT = (op->adjoint & 32) ? op->adjDlagOff + nBase * np : -1;
    for (int b = 0; b < 6; ++b) { sp.off[b] = o6[b]; mx = std::max(mx, o6[b]); }
    sp.nBaseL = nBase;
    rxMemAssign(adjointSweep, lhsV, (size_t)mx + (size_t)nBase * std::max(nBase, 2 * np) + sp.nT + 1, 0.0);
    ind->lhs = lhs = lhsV.data();
    rxAdjLhsFn = lsAdjSp::lhsFill; rxAdjLhsCtx = &sp;
  }
  // J and F_p at (t, y), dense: from the lhs, or (an expansion without them) from the companion; the other lhs
  // blocks (dose duals) are evaluated when the model has any
  std::vector<double> fxD, fpD;
  const double *lsOnV = NULL;   // the current segment's on flags when one of its compartments is off
  auto evalJ = [&](double t, const double *y, const double **fxo, const double **fpo) {
    if (fxOff >= 0) {
      lsAdjEval(cSub, t, y, nBase, eff, fxOff, fpOff, A.data(), lhs, fxo, fpo);
      if (lsOnV != NULL) {   // the dense lhs blocks are the model's own: the on flags' scaling is not in them
        rxMemAssign(adjointSweep, fxD, *fxo, *fxo + (size_t)nBase * nBase); rxMemAssign(adjointSweep, fpD, *fpo, *fpo + (size_t)nBase * np);
        for (int i = 0; i < nBase; ++i) {
          for (int j = 0; j < nBase; ++j) fxD[(size_t)i * nBase + j] *= lsOnV[i];
          for (int p = 0; p < np; ++p) fpD[(size_t)i * np + p] *= lsOnV[i];
        }
        *fxo = fxD.data(); *fpo = fpD.data();
      }
      return;
    }
    if (virt) { sp.eval(t, y); sp.fill(lhs); sp.dense(fxD, fpD, nBase); *fxo = fxD.data(); *fpo = fpD.data(); return; }   // (no calc_lhs: nothing of the model's lhs is read)
    if (op->adjDfOff >= 0 || op->adjDlagOff >= 0 || op->adjDrateOff >= 0) {
      for (int i = 0; i < eff; ++i) A[i] = 0.0;
      for (int i = 0; i < nBase; ++i) A[i] = y[i];
      calc_lhs(cSub, t, A.data(), lhs);
    }
    sp.eval(t, y); sp.dense(fxD, fpD, nBase);
    *fxo = fxD.data(); *fpo = fpD.data();
  };
  // a covariate interpolated in time (linear, spline): the right-hand side then depends on time at a fixed state
  bool lsCovMoves = false;
  for (int k = 0; k < op->ncov; ++k) if (op->par_cov[k]) {
    int ip = op->par_cov_interp[k]; if (ip == -1) ip = op->is_locf;
    if (ip == 0 || ip >= 4) lsCovMoves = true;
  }
  lsAdjPr pr; pr.init(sp, nBase);
  lsAdjX xk;   // the sweep on adjoints of the model states alone: every solve (seeded sets, or the per-observation unit seeds)
  if (!sp.on)   // an expansion with a dense Jacobian lhs: the sweep reads it through the companion's tables
    sp.initDense(ind, cSub, nBase, np, [&](double t, const double *y, double *o) {
      const double *fxo, *fpo;
      lsAdjEval(cSub, t, y, nBase, eff, fxOff, fpOff, A.data(), lhs, &fxo, &fpo);
      const size_t nx = (size_t)nBase * nBase, npx = (size_t)nBase * np;
      if (fpo == fxo + nx) { std::copy_n(fxo, nx + npx, o); return; }
      std::copy_n(fxo, nx, o);
      std::copy_n(fpo, npx, o + nx);
    });
  if (!xk.init(sp, rk4sAdj())) {
    if (nBase <= 0) return;   // a plain model (no adjoint expansion): the forward solve is all there is
    rk4sRefuse(op, ind, nBase, np, sensOff, "the declared blocks of the base states do not repeat the model states' layout");
    return;
  }
  // The record state a segment was integrated with (its compartments' on flags and its dose history) put back on
  // the subject while its steps, its start and its observations are reversed; the solve's end state is restored
  // on return.  A subject with no switched-off compartment keeps the on flags as the solve ended.
  struct LsEnv {
    rx_solving_options_ind *i; int nb, nc; std::vector<int> on0; std::vector<double> d0; int cur = -1;
    void back() {
      for (int c = 0; c < nb && !on0.empty(); ++c) i->on[c] = on0[c];
      if (!d0.empty()) lsAdjDoseSet(i, nc, d0.data());
      cur = -1;
    }
    ~LsEnv() { back(); }
  } lsEnv;
  lsEnv.i = ind; lsEnv.nb = nBase;
  lsEnv.nc = lsAdjNc(ind, op);
  if (ind->on != NULL) for (int c = 0; c < nBase; ++c) {
    lsEnv.on0.push_back(ind->on[c]);
    // (an off record at the last time opens no segment: the segments keep their own flags)
    if (!ind->on[c]) T.anyOff = true;
  }
  if (ind->tlastS != NULL) {
    rxMemAssign(adjointSweep, lsEnv.d0, lsAdjDoseLen(lsEnv.nc), 0.0);
    lsAdjDoseGet(ind, lsEnv.nc, lsEnv.d0.data());
  }
  auto lsEnter = [&](int seg) {
    if (seg == lsEnv.cur || seg < 0 || seg >= (int)LSg.size()) return;
    lsEnv.cur = seg;
    const lsAdjSeg &Sg = LSg[seg];
    lsOnV = NULL;
    if (T.anyOff && !Sg.onS.empty()) {
      bool z = false;
      for (int c = 0; c < nBase; ++c) { ind->on[c] = Sg.onS[c] != 0.0 ? 1 : 0; if (!ind->on[c]) z = true; }
      if (z) lsOnV = Sg.onS.data();
      if (sp.on) sp.setOn(Sg.onS.data());
    }
    if (!Sg.doseS.empty()) lsAdjDoseSet(ind, lsEnv.nc, Sg.doseS.data());
  };
  // The model's right-hand side (the base states) at (t, y) as segment sgi was integrated: its on flags, its infusion
  // rates and its dose history.
  auto lsRhs = [&](int sgi, double t, const double *y, double *f, int cShift = -1, double dShift = 0.0,
                   const double *hist = NULL, int what = 3) {
    const int cur = lsEnv.cur;
    lsEnv.cur = -1; lsEnter(sgi);
    // (a lag time moves the time of its last / first dose)
    if (cShift >= 0) rxAdjClockMove(ind, cShift, dShift, what);
    if (hist != NULL) lsAdjDoseSet(ind, lsEnv.nc, hist);   // (another dose history than the segment's)
    std::vector<double> yA(eff, 0.0), fA(eff, 0.0), irSave(ind->InfusionRate, ind->InfusionRate + nBase);
    for (int c = 0; c < nBase; ++c) yA[c] = y[c];
    const lsAdjSeg &S = LSg[sgi];
    if ((int)S.infRate.size() == nBase) for (int c = 0; c < nBase; ++c) ind->InfusionRate[c] = S.infRate[c];
    int neqD[2] = {eff, cSub};
    c_dydt(neqD, t, yA.data(), fA.data());
    for (int c = 0; c < nBase; ++c) { ind->InfusionRate[c] = irSave[c]; f[c] = fA[c]; }
    lsEnv.cur = -1; lsEnter(cur);
  };
  // the state before event E from y, the state after it: the record's own when the solve kept it, else undone from its map
  // the lag rows of each record, in the context the solve read its alag() in
  auto segBy = [&](double t) {   // the last segment that starts by t
    int s = 0;
    for (size_t q = 0; q < LSg.size() && LSg[q].t0 <= t + 1e-8; ++q) s = (int)q;
    return s;
  };
  if (op->adjDlagOff >= 0 && np > 0) {
    jl.lag.build(ind, op, nBase, np, tanL.ns, tanL.nP, [&](double t, int i) -> const double * {
      const double *fx, *fp;
      evalJ(t, LSg[segBy(ind->timeThread[ind->ix[i]])].y0.data(), &fx, &fp);
      return lhs + op->adjDlagOff;
    });
  }
  // the lag rows of a dose (no record of its own: the segment's)
  auto lagDual = [&](const lsAdjEv &E) -> const double * {
    return E.rec < 0 ? lhs + op->adjDlagOff : jl.lag.at(E.rec);
  };
  auto preState = [&](const lsAdjEv &E, std::vector<double> &y) {
    if (const double *x = preOfRec(E.rec)) { std::copy(x, x + nBase, y.begin()); return; }
    if (E.cmt < 0 || E.cmt >= nBase) return;
    if (E.type == 0) y[E.cmt] -= E.amtF; else if (E.type == 5 || E.type == 6) y[E.cmt] = E.pre;
  };
  // f (and J) evaluated on a segment have the input rates and on flags after all records at its start.  ownF: f with
  // those in force just before record rec (into c), or (post) its on flags just after it; offAt: state s is off then
  auto preOf = [&](int rec) -> int {
    for (size_t q = 0; q < T.A->preI.size() && rec >= 0; ++q)
      if (T.A->preI[q] == rec && (int)T.A->preOn[q].size() == nBase) return (int)q;
    return -1;
  };
  auto offAt = [&](int q, int c, int s, bool post) {
    const int b = tanL.of(s);   // (a tangent goes with its state)
    return q >= 0 && !T.A->preOn[q][b] && !(post && b == c);
  };
  auto ownF = [&](int sg, int rec, int c, double *f, bool post) {
    const int q = preOf(rec);
    const auto &ir = LSg[sg].infRate;
    if (q < 0) return;
    const bool rates = (int)ir.size() == nBase && (int)T.A->preR[q].size() == nBase;
    for (int s = 0; s < nBase; ++s) {
      if (rates) f[s] += T.A->preR[q][s] - ir[s];
      if (offAt(q, c, s, post)) f[s] = 0.0;
    }
  };
  // A bolus whose landing time moves with the parameters (a modeled lag): the state after it moves by
  // (g'(y-) f(y-) - f(y+)) dlag/dp.  df = g'(y-) f(y-) - f(y+) of the right-hand side of segment sgi (-F amt J[:, c] only
  // where it is linear in the dosed state); g' is 1 for a bolus, 0 at a replaced component and the factor at a multiplied
  // one.  y: the state after the event in, before it out.  hB, hA: the dose history before and after it (NULL: the
  // segment's on both sides)
  auto bolusJump = [&](int sgi, const lsAdjEv &E, double t, std::vector<double> &y, std::vector<double> &df, const double *hB = NULL, const double *hA = NULL) {
    std::vector<double> fP(nBase, 0.0);
    rxMemAssign(adjointSweep, df, nBase, 0.0);
    lsRhs(sgi, t, y.data(), fP.data(), -1, 0.0, hA);
    preState(E, y);
    lsRhs(sgi, t, y.data(), df.data(), -1, 0.0, hB);
    if (E.type == 0 || E.type == 5 || E.type == 6) {
      ownF(sgi, E.rec, E.cmt, fP.data(), true);
      ownF(sgi, E.rec, E.cmt, df.data(), false);
    }
    if (E.type == 9 && winOn) ownF(sgi, E.rec, E.cmt, df.data(), false);
    if (E.type == 5) df[E.cmt] = 0.0;
    else if (E.type == 6) df[E.cmt] *= E.factor;
    else if (E.type == 8) std::fill(df.begin(), df.end(), 0.0);   // (an ss = 1 record replaces every state: g' = 0)
    for (int i = 0; i < nBase; ++i) df[i] -= fP[i];
  };
  // the engine side of the record list
  lsAdjEng eng{&sp};
  int engSeg = 0;                            // the segment of the record
  const double *engHb = NULL, *engHa = NULL;   // the dose history before and after it (NULL: the segment's)
  for (int i = tanL.ns; i < tanL.T(tanL.nA, 0) && !sp.rowBase.empty(); ++i) sp.rowBase[i] = tanL.of(i);
  eng.isOff = [&](int i, int s, bool post) { return offAt(preOf(i), jl.R[i].c, s, post); };
  eng.f = [&](int i, bool post, double t, const double *y, double *out) {
    const rxReadAt rd(ind, jl.srcOf(i));
    const rxAdjRhsAt rhs(t);
    lsRhs(engSeg, t, y, out, -1, 0.0, post ? engHa : engHb);
    ownF(engSeg, i, jl.R[i].c, out, post);
    const auto &ir = LSg[engSeg].infRate;
    if (!jl.R[i].per || (int)ir.size() != nBase) return;   // (what an ss = 2 record leaves: its own infusions run)
    std::vector<double> own(nBase, 0.0);
    jl.perRates(*jl.perAt(jl.srcOf(i)), jl.perAt(jl.srcOf(i))->nSh, own.data());
    for (int s = 0; s < nBase; ++s) out[s] += own[s] - ir[s];
  };
  eng.after = [&](int i, std::vector<double> &y) {
    engSeg = segBy(jl.R[i].t);
    rxMemAssign(adjointSweep, y, LSg[engSeg].y0.data(), LSg[engSeg].y0.data() + nBase);
  };
  eng.tabAt = [&](double t, const double *y) -> const double * {
    if (virt) { sp.eval(t, y); sp.fill(lhs); return lhs; }
    std::fill(A.begin(), A.end(), 0.0);
    std::copy(y, y + nBase, A.begin());
    calc_lhs(cSub, t, A.data(), lhs);
    return lhs;
  };
  eng.during = [&](int i, const std::function<void()> &fn) {   // (as tab(), which leaves the subject there)
    lsEnv.cur = -1; lsEnter(segBy(ind->timeThread[ind->ix[i]]));
    const rxReadAt rd(ind, i);
    fn();
  };
  eng.tab = [&](int i, double tLand, double t, const double *h, int rhs) -> const double * {
    const int sg = segBy(tLand);
    const double *y0 = LSg[sg].y0.data();
    lsEnv.cur = -1; lsEnter(sg);   // its segment's on flags and dose history
    const rxReadAt at(ind, i);
    const rxAdjHistAt hs(ind, h);
    if (rhs == 2) ind->recCovPos = i + 1;
    if (rhs) return eng.tabAt(t, y0);
    const rxDoseReadAt rd(ind, i);
    return eng.tabAt(t, y0);
  };
  std::vector<double> dfRec;
  eng.F = [&](int i) -> const double * {   // (of an entry of the record list: rxAdjRecList::read())
    if (op->adjDfOff < 0) return NULL;
    const double *q = eng.tab(jl.srcOf(i), jl.R[i].t, jl.R[i].t, jl.historyOf(i), 0) + op->adjDfOff;
    rxMemAssign(adjointSweep, dfRec, q, q + (size_t)nBase * np);
    return dfRec.data();
  };
  // A modeled lag time moves the dose history that tad(), tlast(), tafd() and podo()'s clock read: the time of a
  // lagged dose is t_dose + lag(p).  The Jacobian companion has no column for it, so the extra column of F_p of the
  // segments after such a dose is dtlast/dp = dlag_c/dp times df/dtlast_c, df/dtlast_c a central difference of the model's
  // right-hand side in the dose history (the quadrature mu += h w^T df/dtlast dlag/dp).
  // (what: 1 the last dose's time, 2 the first's, 3 both, set by one dose)
  struct LsClock { int c, what; const double *dl; };
  std::vector<std::vector<LsClock> > lsSegTl;
  if (op->adjDlagOff >= 0 && np > 0 && ind->tlastS != NULL) {
    rxMemAssign(adjointSweep, lsSegTl, LSg.size(), std::vector<LsClock>());
    // the lag row of the dose into c that set the time tl (NULL: no parameter moves it)
    auto rowOf = [&](int c, double tl) -> const double * {
      if (ISNA(tl) || !R_FINITE(tl)) return NULL;
      const double *l = jl.lag.at(jl.setBy(c, tl)) + (size_t)c * np;
      return std::count(l, l + np, 0.0) == np ? NULL : l;
    };
    const int nc = std::min(nBase, lsEnv.nc);
    for (size_t sg = 0; sg < LSg.size(); ++sg) for (int c = 0; !LSg[sg].doseS.empty() && c < nc; ++c) {
      const double *l1 = rowOf(c, LSg[sg].doseS[4 + c]), *l2 = rowOf(c, LSg[sg].doseS[4 + lsEnv.nc + c]);
      if (l1 != NULL) lsSegTl[sg].push_back({c, l1 == l2 ? 3 : 1, l1});
      if (l2 != NULL && l1 != l2) lsSegTl[sg].push_back({c, 2, l2});
    }
  }
  // Pair rows and events.  An event with a state map linear in the state and no dependence on a direction
  // (a bolus, replace, multiply, a record without a jump) has no second-order term: its tangents jump by the same
  // map (the forward's event sensitivities), so the costate of every recorded tangent of the compartment is
  // transposed with it (lsFam).  A steady state has the term ssPair forms.  Records whose first-order transpose
  // this reversal does not have (ss = 2, compartment off) give NA pair rows.
  bool prEvBad = false;
  // a lag time that reads a direction: the tangents' equations jump by (f(x-) - f(x+)) tau_l, so at such a dose the
  // vector of the model states is fed by the tangents' vectors, whether or not the steps couple them
  // a multiply record on a compartment whose bioavailability F reads a direction: the tangents' jump
  // S_d+ = m S_d + m_d x feeds the costate of x_c, so the tangents' vectors feed the model states' vector there
  std::vector<int> multF;   // the compartments of such records
  if (pr.on && pr.eF1 > pr.eF0 && xk.nBk > 1) {
    const int nrwF = pr.nVar - pr.nB + 3;
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (isObs(ev) || _whI != EVIDF_MULT || _cmt < 0 || _cmt >= pr.nB) continue;
      for (int e = pr.eF0; e < pr.eF1; ++e)
        if ((pr.h2[4 * e] - RXADJ_MROW) / nrwF == _cmt) { multF.push_back(_cmt); break; }
    }
  }
  if (pr.on && xk.nBk > 1 && (pr.eL1 > pr.eF1 || !multF.empty())) {
    rxMemAssign(adjointSweep, xk.evl, (size_t)xk.nBk * xk.nBk, 0);
    for (int d = 0; d < pr.nDir; ++d) for (int v = 0; v < pr.nB; ++v) {
      const int m = pr.tan[(size_t)d * pr.nB + v];
      if (m < 0 || m >= pr.nB) continue;
      const size_t rb = (size_t)xk.blkOf[m] * xk.nBk;
      if (pr.eL1 > pr.eF1)
        for (int e = sp.rowPtr[v]; e < sp.rowPtr[v + 1]; ++e)
          if (sp.rw[e].a < sp.nB) xk.evl[rb + xk.blkOf[sp.rw[e].a]] = 1;
      if (std::find(multF.begin(), multF.end(), v) != multF.end()) xk.evl[rb + xk.blkOf[v]] = 1;
    }
    if (!xk.order()) {
      rk4sRefuse(op, ind, nBase, np, sensOff,
                 "the declared blocks of the base states do not follow from the tangents' jump at a lagged dose "
                 "or a multiply record");
      return;
    }
  }
  // so do the jumps of the tangents at the records (adjTanJump.h): one whose landing time an eta moves, and a multiply,
  // give the state's costate a part from the tangents' (addX)
  if (tanL.nP > 0 && xk.nBk > 1 && !jl.R.empty() && (op->adjDlagOff >= 0 || rxAdjHasMult(ind))) {
    rxMemAssign(adjointSweep, xk.evl, (size_t)xk.nBk * xk.nBk, 0);
    for (int a = 0; a < tanL.nA; ++a) for (int v = 0; v < tanL.ns; ++v) {
      char *from = &xk.evl[(size_t)xk.blkOf[tanL.T(a, v)] * xk.nBk];
      from[xk.blkOf[v]] = 1;
      for (int e = sp.rowPtr[v]; e < sp.rowPtr[v + 1]; ++e) if (sp.rw[e].a < tanL.ns) from[xk.blkOf[sp.rw[e].a]] = 1;
    }
    if (!xk.order()) {
      rk4sRefuse(op, ind, nBase, np, sensOff, "the declared blocks of the base states do not follow from the tangents' "
                 "jumps at a dose");
      return;
    }
  }
  if (pr.on) {
    rxMemAssign(adjointSweep, lsFam, nBase, std::vector<int>());
    for (int c = 0; c < pr.nB; ++c) {
      std::vector<int> &fm = lsFam[c];
      for (size_t at = (size_t)-1; at == (size_t)-1 || at < fm.size(); ++at) {
        const int v = at == (size_t)-1 ? c : fm[at];
        if (v >= pr.nB) continue;
        for (int d = 0; d < pr.nDir; ++d) {
          const int t = pr.tan[(size_t)d * pr.nB + v];
          if (t >= 0 && t != c && std::find(fm.begin(), fm.end(), t) == fm.end()) fm.push_back(t);
        }
      }
    }
    // a switched-off compartment's tangents are held with it: the rows of the equations of every tangent of c
    for (int c = 0; c < pr.nB; ++c) for (int m : lsFam[c]) if (m < sp.nB) sp.rowBase[m] = c;
    // (lagPair's second time derivative of the state is J f: covariates that are not piecewise constant add f_t)
    // (an infusion's moving start / stop reads the same z'' without the covariates' time derivative: not formed)
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      if (isObs(ev) || !lsDoseRec(lsTanCmt, ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_wh0 == EVID0_ONDOSE) continue;   // (switches a compartment on: no jump)
      if (_wh0 == EVID0_SS20) prEvBad = true;
      if (rk4sAdj().h2Dep == 3 && lsCovMoves && _whI != EVIDF_NORMAL && _whI != EVIDF_REPLACE && _whI != EVIDF_MULT) prEvBad = true;
      // ss = 2 adds the regimen's own steady state Y(p) to the state: the costate's map is the identity and the row
      // gains nu' Y_ab (ss2Pair).  Its first-order parameter term is not formed by this reversal, so only for a
      // layout without parameters (np = 0), and without dosing modifiers that read a direction
      if (_wh0 == EVID0_SS2 && (np > 0 || rk4sAdj().h2Dep != 0)) prEvBad = true;
      // only bioavailabilities read a direction: only the bolus term is formed (dosePair; an ss bolus's with zeta; a
      // replace record's, whose value is F amt; a multiply record's, multPrep, where it is reversed; exact when its
      // compartment's lag time reads none)
      if (rk4sAdj().h2Dep == 2 &&
          ((_whI != EVIDF_NORMAL && _whI != EVIDF_REPLACE && _whI != EVIDF_MULT) ||
           _wh0 == EVID0_SS0 || _wh0 == EVID0_SSINF)) prEvBad = true;
      // every dosing modifier may read a direction: boluses (dosePair, lagPair; at steady state only when the lag
      // time reads none, ssPairBuild), infusions (infBuild) and replace records (dosePair); a multiply
      // record only when its compartment's lag reads none (checked where it is reversed)
      // (a compartment-off record is a constant map and a phantom record has no state map: neither reads a direction, if
      // no lag time does: it moves the dose-history time; an on record is a zero bolus; a reset (evid 3) ends the
      // costate, iniX)
      const bool noMap = _wh0 == EVID0_OFF || _wh0 == EVID0_ONDOSE || (_wh0 == EVID0_PHANTOM && _whI == EVIDF_NORMAL);
      if (rk4sAdj().h2Dep == 3 &&
          !(ev == 3 || _wh0 == EVID0_REGULAR || (_wh0 == EVID0_SS && _whI == EVIDF_NORMAL) ||
            (noMap && pr.eL1 == pr.eF1))) prEvBad = true;
    }
  }
  rk4sPairCtx lsPc; lsPc.done = pr.on; lsPc.all = pr.on || pr.gOn;
  std::vector<double *> prK;           // the sets' pair rows of the pass (empty: none)
  bool prBad = false;
  std::vector<int> lsUns;
  double lsXexMin = 0.0;   // the most negative h J_cc over the steps transposed as executed (the check's gate)
  rxAdjVec dx0V;                                   // parameter-dependent initial conditions
  rk4sIniDx0(op, ind, cSub, eff, nBase, np, dx0V);
  const double *dx0P = dx0V.empty() ? NULL : dx0V.data();
  if (T.probe == NULL && !lsForce && np > 0 && op->numLin == 0 && !op->hasDelay && rxTteN() == 0) {
    const std::vector<int> onv0 = sp.onv;
    lsAdjRestFind(T, ind, nBase, np, ind->rtol2 != NULL ? ind->rtol2 : opt.rtol, dx0P, evalJ, lsEnter, probe);
    if (probe.found) return;
    // the subject as the solve left it, no segment's
    lsEnv.back(); lsOnV = NULL; sp.setOn(NULL); sp.onv = onv0;
  }
  if (!lsSeeded && !lsForce) {
    std::vector<double> grow(nBase, 0.0);
    bool unstable = false;
    for (size_t n = 0; n < nStep && !unstable; ++n) {
      const lsAdjStep &st = LSs[n];
      const double a = lsAdjStabLimit(st.nq, st.el);
      if (!R_FINITE(a)) continue;
      lsEnter(st.seg);
      const double *fx, *fp;
      evalJ(st.tn, st.y.data(), &fx, &fp);
      for (int c = 0; c < nBase && !unstable; ++c) {
        const double x = st.h * fx[c * nBase + c];
        if (x < -a) { grow[c] += log(lsAdjStepRho(st.nq, st.el, x, 10)); unstable = grow[c] > log(lsAdjGrowMax); }
      }
    }
    if (unstable) {
      rx_solving_options opS = *op;
      opS.stiff = 200;   // dop853s
      int neqS[2] = {op->neq, 0};
      lsAdjIniOf.start = lsAdjIniOf.again = true;
      ind_rk4s_0(rx, &opS, cSub, neqS, c_dydt, u_inis);
      ind->op = op;      // (iniSubject pointed it at the local copy)
#pragma omp atomic
      lsAdjFallback_global++;   // warned after the solve
      // the solve flags it set on the copy belong to the solve
      if (opS.badSolve) {
#pragma omp atomic write
        op->badSolve = 1;
      }
      if (opS.naTimeInputWarn) {
#pragma omp atomic write
        op->naTimeInputWarn = 1;
      }
      return;
    }
  }

  bool spBad = false;   // a singular block: the subject's gradients are NA
  // the rule: is the prepared step transposed as executed
  auto ruleExec = [&](long) -> bool { return lsMode == 0 && !lsUns.empty(); };
  long nExec = 0;   // steps transposed as executed under the rule
  // bracketing step in segment seg for time t: first step with tn >= t (clamp).
  auto bracketStep = [&](int seg, double t) -> size_t {
    size_t b = LSg[seg].stepBegin, e = LSg[seg].stepEnd, S = b;
    while (S < e && LSs.tn(S) < t - 1e-9) ++S;
    if (S >= e) S = e - 1;
    return S;
  };
  rxAdjVec dF1;                                     // first-record bolus dF/dp (newind = 1)
  for (lsSsSnap &S : _lsSsAll) rk4sSsDx0(op, ind, cSub, eff, nBase, np, S.search);
  for (lsSsSnap &S : _lsSsOld) rk4sSsDx0(op, ind, cSub, eff, nBase, np, S.search);
  // ss=1 steady-state IC term (built below, before any sweep runs)
  // continuous-infusion steady state: dY_ss/dp = -J^{-1} df/dp at Y_ss
  // The segment the ss=1 steady state opened: 0 when it starts the window; an
  // interior one (any ss=1 kind) replaces the state there with Y_ss(p).  (Not an earlier one of the same time: with a
  // model time before the first dose the solver goes back to it first)
  int lsSsSeg = -1;
  if (_lsSsKind != 0)
    for (size_t sg = 0; sg < LSg.size(); ++sg)
      if (fabs(LSg[sg].t0 - _lsSsT) < 1e-8 && LSg[sg].rec > _lsSsIdx) { lsSsSeg = (int)sg; break; }
  const bool ssOpens = lsSsSeg >= 0;   // (no segment opens after the last record, or when a reset is the next one)
  if (lsSsSeg >= 0 && ss2Only(LSg[lsSsSeg].t0)) lsSsSeg = -1;   // (an ss = 2 infusion: the state is not replaced there)
  bool ssAtStart = (lsSsSeg == 0);
  // The steady state's starting state: the state right after the (last) ss dose,
  // before later same-time events; the snapshot needs an ss segment, or (an ss
  // dose that opens no segment) an observation
  // there.  All stay put through the sweep, so this points at nBase values.
  const double *ssY0 = NULL;
  bool ssAtLast = false;
  if (lsSsSeg >= 0) {
    ssY0 = LSg[lsSsSeg].y0.data();
  } else if (_lsSsKind != 0 && !ssOpens) {
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (i <= _lsSsIdx || !isObs(getEvid(ind, ind->ix[i])) ||
          fabs(ind->timeThread[ind->ix[i]] - _lsSsT) > 1e-8) continue;   // (one before the dose does not have it)
      ssY0 = getSolve(i);
      ssAtLast = true;
      break;
    }
  }
  if (ssY0 != NULL && (int)_lsSsY.size() >= nBase) ssY0 = _lsSsY.data();
  if (lsSsSeg > 0) {
    std::vector<lsAdjEv> &E = LSg[lsSsSeg].ev;
    bool has8 = false;
    for (size_t k = 0; k < E.size(); ++k) has8 = has8 || E[k].type == (_lsSsIs2 ? 9 : 8);
    if (!has8) E.insert(E.begin(), lsAdjEv{_lsSsIs2 ? 9 : 8, -1, 1.0, 0.0, 0.0});
  }
  // An ss = 1 fixed infusion longer than ii: the infusions of the n earlier
  // periods are still running at the ss time and end at t_ss + offTime + (k-1)*ii,
  // by pushed stops that are not event-table records.  Each carries the dF dual
  // of a fixed window: a fixed dur's forcing until its end, or a fixed rate's
  // off-boundary term (its end moves with F).
  if (!winOn && lsSsSeg >= 0 && _lsSsKind == 1 && _lsSsFixed != 0 && op->adjDfOff >= 0 && _lsSsRate2 > 0.0 &&
      _lsSsRate > _lsSsRate2 && _lsSsCmt >= 0 && _lsSsCmt < nBase) {
    int c = _lsSsCmt;
    double r1 = _lsSsRate - _lsSsRate2, ii = _lsSsDur + _lsSsDur2;
    int n = (int)floor(_lsSsRate2 / r1 + 0.5);
    double full = _lsSsDur + n * ii;
    std::vector<double> _y(eff, 0.0);
    for (int b = 0; b < nBase; ++b) _y[b] = LSg[lsSsSeg].y0[b];
    double f = getAmt(ind, ind->id, c, 1.0, _lsSsT, _y.data());
    const int win = f != 0.0 ? lsWinAdd(_lsSsT, lsSsSeg, c, _lsSsIdx) : -1;
    if (f != 0.0)
      for (int k = 1; k <= n; ++k) {
        double tEnd = _lsSsT + _lsSsDur + (k - 1) * ii;
        for (size_t sg = (size_t)lsSsSeg; sg < LSg.size(); ++sg) {
          if (LSg[sg].t0 >= tEnd - 1e-8) {
            if (_lsSsFixed == 1 && fabs(LSg[sg].t0 - tEnd) < 1e-8)
              lsAdjAddB(LSg[sg].offWF, win, r1 * full / f);
            break;
          }
          if (_lsSsFixed == 2) lsAdjAddB(LSg[sg].winF, win, r1 / f);
        }
      }
  }
  // each infusion window's dR/dp and dF/dp rows of its cmt (np each), read at its dose (after
  // the last window is registered)
  rxAdjHeapVec lsWinRows;
  // the subject's record state as it was, after reads at other records
  const int ni0 = ind->_newind, idx0 = ind->idx, cur0 = lsEnv.cur;
  auto envBack = [&]() {
    ind->_newind = ni0; ind->idx = idx0;
    lsEnv.cur = -1;
    if (cur0 >= 0) lsEnter(cur0);
    else {   // no segment was entered: the solve's end state
      for (int c = 0; c < nBase && !lsEnv.on0.empty(); ++c) ind->on[c] = lsEnv.on0[c];
      if (!lsEnv.d0.empty()) lsAdjDoseSet(ind, lsEnv.nc, lsEnv.d0.data());
      lsOnV = NULL;
      if (sp.on && T.anyOff) sp.setOn(NULL);
    }
  };
  if (!lsWin.empty() && np > 0 && (op->adjDrateOff >= 0 || op->adjDfOff >= 0)) {
    rxAdjAssign(lsWinRows, lsWin.size() * 2 * (size_t)np, 0.0);
    for (size_t w = 0; w < lsWin.size(); ++w) {
      const lsAdjWin &W = lsWin[w];
      const double *y0 = LSg[W.seg].y0.data();
      lsEnv.cur = -1; lsEnter(W.seg);   // its segment's on flags and dose history
      const rxDoseReadAt rd(ind, W.rec);
      if (virt) { sp.eval(W.t, y0); sp.fill(lhs); }
      else {
        for (int q = 0; q < eff; ++q) A[q] = 0.0;
        for (int q = 0; q < nBase; ++q) A[q] = y0[q];
        calc_lhs(cSub, W.t, A.data(), lhs);
      }
      double *r = &lsWinRows[w * 2 * (size_t)np];
      if (op->adjDrateOff >= 0) {
        int wh, c0, wh100, whI, wh0;
        getWh(getEvid(ind, ind->ix[W.rec]), &wh, &c0, &wh100, &whI, &wh0);
        std::copy_n(rxAdjDrateRow(op, lhs, nBase, np, W.cmt, whI == EVIDF_MODEL_DUR_ON), np, r);
      }
      if (op->adjDfOff >= 0) std::copy(lhs + op->adjDfOff + (size_t)W.cmt * np,
          lhs + op->adjDfOff + (size_t)(W.cmt + 1) * np, r + np);
    }
    envBack();
  }
  if (rk4sAdj().pairNDir <= 0) {
    const char *why = tanUse.noJump(op, ind, tanL);
    if (why != NULL) { rk4sRefuse(op, ind, nBase, np, sensOff, why); return; }
  }
  if (np > 0 && op->adjDlagOff >= 0) {   // d(F amt)/dt of the doses that a lag moves (a record of the list has its own)
    const char *why = NULL;
    for (lsAdjSeg &S : LSg) for (lsAdjEv &E : S.ev)
      if ((E.type == 0 || E.type == 5 || E.type == 6) && E.rec >= 0 && !jl.takes(E.rec)) {
        lsEnv.cur = -1; lsEnter((int)(&S - &LSg[0]));
        const rxDoseReadAt rd(ind, E.rec);
        double *y0 = const_cast<double *>(S.y0.data());
        if (E.type == 0) E.amtF = getAmt(ind, ind->id, E.cmt, E.amt, S.t0, y0);   // (its own dose history)
        E.amtFt = lsAdjDoseAmtFt(rx, ind, E.rec, E.cmt, E.amt, S.t0, y0, &why);
      }
    for (int i = 0; why == NULL && i < ind->n_all_times; ++i) if (!jl.takes(i)) why = rxAdjInfTimeWhy(rx, ind, i);
    envBack();
    if (why != NULL) { rk4sRefuse(op, ind, nBase, np, sensOff, why); return; }
  }
  if (dosMod && np > 0) {
    if (!jl.R.empty() && jl.bad == NULL) jl.read(eng);
    const char *why = jl.declined();
    envBack();
    if (why != NULL) { rk4sRefuse(op, ind, nBase, np, sensOff, why); return; }
  }
  // window w's dR/dp (k = 0) or dF/dp (k = 1) row
  auto winRow = [&](int w, int k) -> const double * { return &lsWinRows[((size_t)w * 2 + k) * np]; };
  // the companion's F_X / F_p as lhs blocks of a stand-in buffer, for a record build
  struct SsStand {
    rx_solving_options_ind *i; lsAdjSp &sp; const bool on; double *p; std::vector<double> buf; int off[6], nb;
    SsStand(rx_solving_options_ind *ind, lsAdjSp &sp_, bool on_, int fx, int fpp, int nBase, int np) : i(ind),
      sp(sp_), on(on_), p(ind->lhs), nb(sp_.nBaseL) {
      std::copy(sp.off, sp.off + 6, off);
      if (!on) return;
      for (int b = 0; b < 4; ++b) sp.off[b] = -1;
      sp.off[4] = fx; sp.off[5] = fpp; sp.nBaseL = nBase;
      rxMemAssign(adjointSweep, buf, (size_t)fpp + (size_t)nBase * np + 1, 0.0);
      i->lhs = buf.data();
      rxAdjLhsFn = lsAdjSp::lhsFill; rxAdjLhsCtx = &sp;
    }
    ~SsStand() {
      if (!on) return;
      i->lhs = p; rxAdjLhsFn = NULL; rxAdjLhsCtx = NULL;
      std::copy(off, off + 6, sp.off); sp.nBaseL = nb;
    }
  };
  std::deque<lsSsRecord> lsSsRecs;
  // what the recorder of an interval asks of this engine
  struct PerEng {
    const rxAdjRecList &jl; lsAdjSp &sp; const rxAdjTanLay &L; const double *on;
    bool isOff(int s) const { return on != NULL && on[L.of(s)] == 0.0; }
    void jac(double t, const std::vector<double> &y, std::vector<double> &J) {
      sp.eval(t, y.data());
      rxMemAssign(adjointSweep, J, sp.J(), sp.J() + sp.nJ);
    }
  };
  // builds the record R of the steady state in the _lsSs* handoff (and ss time), the period starting at ssY0; false:
  // refused.  A constant infusion has the term -J^-T at its state, else the steady state is the fixed point of one
  // recorded period.  R.path: R.per is given (a stretch of the search)
  auto buildSsRecord = [&](lsSsRecord &R, const double *ssY0) -> bool {
    if (sp.on) R.rec.comp.jac = lsCompJac(sp, nBase);
    R.rec.ni = _lsSsNi; R.rec.ssT = _lsSsT; R.rec.ssIdx = _lsSsIdx;   // the ss solve's newind, clock and on flags
    if (!R.path) {
      const rxAdjPer *Q = jl.perAt(_lsSsIdx);
      if (Q != NULL) R.per = *Q;
    }
    const lsSsScope _ni(ind, R.rec, sp);
    const bool flat = _lsSsKind == 2 && !jl.flatMoves(R.per);   // (a duration of ii that moves: a period)
    if ((flat && R.per.sh < 0) || ssY0 == NULL || !op->adjoint || ssFx < 0 || nBase <= 0 || _lsSsKind == 0) {
      if (flat) lsSsContInit(R, sp, xk, _lsSsT, ssY0, nBase);
      return true;
    }
    if (!flat && !(R.per.ii > 0.0)) {
      rk4sRefuse(op, ind, nBase, np, sensOff, "the interval of a steady-state dose was not recorded");
      return false;
    }
    R.ic.init(op, ssFx, ssFp, eff, rksGetTableau(200), nBase, np);   // (dop853)
    std::vector<double> y0(ssY0, ssY0 + nBase);
    y0.resize(eff, 0.0);
    // (a period at rest is no more controlled than the window's steps are: its steps are capped, within a step count)
    struct HmaxBack { rx_solving_options_ind *i; double h; ~HmaxBack() { i->HMAX = h; } } hmaxBack{ind, ind->HMAX};
    if (T.probe != NULL) {
      const double lip = *std::max_element(T.probe->lip.begin(), T.probe->lip.end());
      const double cap = lip > 0.0 ? std::max(0.5 / lip, R.per.ii / 10000.0) : 0.0;
      if (cap > 0.0 && !(ind->HMAX > 0.0 && ind->HMAX < cap)) ind->HMAX = cap;
    }
    if (flat) R.per.ev.clear(), R.per.ii = 0.0;   // (only the state it leaves, for the lag)
    R.record(ind, op, c_dydt, cSub, eff, R.ic.Tss, jl, R.rec, y0, !R.path,
             PerEng{jl, sp, tanL, adjSsOnAt(R.rec.ssIdx)});
    if (flat) lsSsContInit(R, sp, xk, _lsSsT, R.y0.data(), nBase);   // (the tangents without the term of the lag)
    const int sN = R.ic.Tss.s;
    const size_t N = R.rec.nStep();
    R.mono = N > 0;
    rxMemAssign(adjointSweep, R.xssP, N * (size_t)sN * sp.nJ, 0.0);
    for (size_t k = 0; k < N; ++k) for (int i = 0; i < sN; ++i) {   // the stages' Jacobian entries
      sp.eval(rksStageT(R.ic.Tss, ind, R.rec.t0[k], R.ic.Tss.c[i], R.rec.h[k]), &R.rec.a[(k * sN + i) * nBase]);
      std::copy(sp.J(), sp.J() + sp.nJ, R.xssP.begin() + (k * sN + i) * (size_t)sp.nJ);
    }
    if (R.path || flat || (R.snap != NULL && !R.snap->search.met) || R.closes(y0)) return true;
    rk4sRefuse(op, ind, nBase, np, sensOff, rxAdjPerRec::open);
    return false;
  };
  std::vector<int> snapRec(_lsSsAll.size(), -1);   // each snapshot's record (ss = 1 ones, and what is not built: -1)
  {
    const SsStand stand(ind, sp, ssStand, ssFx, ssFp, nBase, np);
    const bool share = std::none_of(jl.P.begin(), jl.P.end(), [&](const rxAdjPer &Q) {
      return jl.perMoves(Q, true); });   // (repeats of a regimen have one record)
    if (!lsSsBuildAll(lsSsRecs, snapRec, nBase, ssY0, share, buildSsRecord)) return;
  }
  // ---- event terms on the sweep's vectors ----
  // What an event's second-order term needs besides the costate (the companion at the event, the solve's rates on both
  // sides, the modifiers' derivatives) is formed once per event (the ...Prep functions) and contracted with every seed
  // set's vectors in runSetsX.  lsPF: a pair forcing of base state m: a set's row gains (its costate of m) v[pair].
  struct lsPF { int m; std::vector<double> v; };
  // the Jacobian entries of column c: (value slot, row)
  std::vector<std::vector<std::pair<int, int> > > lsColE;
  auto lsCol = [&](int c) -> const std::vector<std::pair<int, int> > & {
    if (lsColE.empty()) {
      rxMemAssign(adjointSweep, lsColE, sp.nB, std::vector<std::pair<int, int> >());
      for (int i = 0; i < sp.nB; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e) if (sp.rw[e].a < sp.nB) lsColE[sp.rw[e].a].push_back(std::make_pair(sp.rw[e].k, i));
    }
    return lsColE[c];
  };
  // A bolus whose bioavailability F reads a direction: the jump of z is amt (F e_c on x_c, dF/dp_d on the tangent of
  // c along d), at a fixed time, so the row gains nu(t+)' D2K[e_a, e_b] =
  // amt [nu_c D2F[e_a, e_b] + sum_d nu_tan(d, c) D2(dF/dp_d)[e_a, e_b]]   (the companion's rows RXADJ_MROW ..)
  std::vector<double> dpO, dpKeep;   // the companion at the dose, as the forward read f()
  auto dosePrep = [&](const lsAdjEv &E, double t, const double *y) -> bool {
    if (pr.eF1 == pr.eF0 || E.cmt < 0 || E.cmt >= pr.nB || E.amt == 0.0) return false;
    dpKeep = sp.out;
    { rk4sNewindScope _ni(ind, E.ni); sp.eval(t, y, true); }
    dpO = sp.out; sp.out = dpKeep;
    return true;
  };
  // A bolus whose landing time tau = t + lag(p) reads a direction.  With Z+- = z(tau(p)+-; p) and Z+ = K(Z-, p):
  //   z_ab+ = K_z z_ab- + D2K[dZ-_a, dZ-_b] + K_z (z'_a- tau_b + z'_b- tau_a + z''- tau_a tau_b + F- tau_ab)
  //                                         -     (z'_a+ tau_b + z'_b+ tau_a + z''+ tau_a tau_b + F+ tau_ab)
  // (dZ_a = z_a + F tau_a the total derivative, z'_a the tangent's rate, z'' = J F), and K of z = (x, S):
  // x+ = x- + b, S_l+ = S_l- + b_l + (f(x-) - f(x+)) tau_l.  The row gains nu+' of that forcing; the costate goes back by
  // nu- = K_z' nu+ = nu+ + (f_x(x-) - f_x(x+))' omega on x, omega = sum_l tau_l nu+_{S_l}.  The S rows' second
  // derivative reads f_x, D2f on both sides: with g = f(x-) - f(x+), Dg[a] = (z'_a + z'' tau_a)- - (same)+ on x,
  //   sum_l nu_{S_l}' D2(g tau_l) = sum_l tau_lab nu_{S_l}' g + omega_a' Dg[b] + omega_b' Dg[a]
  //                                 + omega' (D2f-[dZ-_a, dZ-_b] - D2f+[dZ+_a, dZ+_b]) - (omega' f_x(x+) e_c) b_ab.
  // The bioavailability's own terms (b_ab, b_lab) are doseX's.  On the sweep's vectors omega is a combination of the
  // set's tangent vectors (lgT: state v, its tangent m along l) and only the vector of the model states moves.  All
  // that does not read the costate is formed here: the forcing that nu+ (lgG) and nu- - nu+ (lgGM) contract.
  // lagPrep: 0 this compartment's lag reads no direction, 1 ready, -1 cannot be formed.  yP: the state after every event
  // at this time; nEv > 1: a bundle of that many boluses (every event at the time), else a bolus among events of other kinds
  struct lsTan { int l, v, m; };
  // a direction the solve carries: some state has its tangent along it.  A tangent a carried direction lacks for a
  // state is structurally zero (the pruned second-order grid drops only those), and every reader below takes it as 0
  // (at a moving landing time only where the state's own rate is 0 too: lagPrep)
  auto dirCarried = [&](int d) {
    for (int v = 0; v < pr.nB; ++v) if (pr.tan[(size_t)d * pr.nB + v] >= 0) return true;
    return false;
  };
  std::vector<lsTan> lgT;
  std::vector<double> lgRec, lgO[2], lgF[2], lgZdd[2], lgZ[2], lgZd[2], lgL1, lgL2, lgTd, lgG, lgGM, lgKeep;
  bool lgRecOn = false;
  // compartment c's lag time has rows (it may read a direction)
  auto lagRows = [&](int c) {
    const int nrw = pr.nVar - pr.nB + 3;
    for (int e = pr.eF1; e < pr.eL1; ++e) if ((pr.h2[4 * e] - RXADJ_MROW - RXADJ_MSTEP) / nrw == c) return true;
    return false;
  };
  auto lagPrep = [&](const lsAdjEv &E, double t, const double *yP, const double *irate, int nEv) -> int {
    if (!pr.on || pr.eL1 == pr.eF1 || E.cmt < 0 || E.cmt >= pr.nB) return 0;
    const int c = E.cmt, nb = pr.nB, nh = pr.nVar - pr.nB, nd = pr.nDir, nrw = nh + 3;
    const std::vector<int> &par = rk4sAdj().pairPar;
    const lsAux &Tp = *lsAdjTls.A;
    // the states on both sides of the event and the rates then (a bolus changes none).  A bundle: before the first record
    // at this time and after them all.  A bolus among other events: its own record's, and the next record's at this time
    // (after the last, the state after them all); the events after it went back through the costate already
    const double *yM = NULL; bool stBad = false;
    if (nEv > 1) {
      int cnt = 0;
      for (size_t i = 0; i < Tp.preT.size(); ++i) if (fabs(Tp.preT[i] - t) < 1e-8) { if (yM == NULL) yM = Tp.preY[i].data(); ++cnt; }
      stBad = cnt != nEv || (int)Tp.preY[0].size() < nBase;
    } else {
      size_t at = Tp.preI.size();
      for (size_t i = 0; i < Tp.preI.size() && E.rec >= 0; ++i) if (Tp.preI[i] == E.rec && fabs(Tp.preT[i] - t) < 1e-8) { at = i; break; }
      stBad = at == Tp.preI.size() || (int)Tp.preY[at].size() < nBase;
      if (!stBad) {
        yM = Tp.preY[at].data();
        if (at < Tp.preR.size() && (int)Tp.preR[at].size() == nBase) irate = Tp.preR[at].data();
        if (at + 1 < Tp.preI.size() && fabs(Tp.preT[at + 1] - t) < 1e-8) {
          yP = Tp.preY[at + 1].data();
          stBad = (int)Tp.preY[at + 1].size() < nBase;
        }
      }
    }
    lgKeep = sp.out;
    struct Back { lsAdjSp &s; std::vector<double> &k; ~Back() { s.out = k; } } back{sp, lgKeep};
    rk4sNewindScope _ni(ind, E.ni);
    // the lag's derivatives over the parameters (rows of c): gradient, second derivatives
    sp.eval(t, yP, true); lgO[1] = sp.out;
    const double *HP = lgO[1].data() + nb + sp.nJ;   // at the landing time
    // the lag time's own derivatives were read by the forward solve at the dose's record (its data time, its covariates)
    const double *HL = HP; lgRecOn = false;
    const rxAdjLagRead *rd = E.rec >= 0 ? rxAdjLagLog::get(ind, ind->ix[E.rec]) : NULL;
    if (rd != NULL) {
      const rxAdjLagAt at(ind, *rd);
      sp.eval(rd->t, yP, true); lgRec = sp.out;
      HL = lgRec.data() + nb + sp.nJ; lgRecOn = true;
    }
    rxMemAssign(adjointSweep, lgL1, nh, 0.0); rxMemAssign(adjointSweep, lgL2, (size_t)nh * nh, 0.0);
    bool any = false;
    for (int e = pr.eF1; e < pr.eL1; ++e) {
      const int *q = pr.h2 + 4 * e; const int j = q[0] - RXADJ_MROW - RXADJ_MSTEP;
      if (j / nrw != c) continue;
      const double v = HL[q[3]]; const int u = q[1] - nb, r = q[2] - nb;
      if (j % nrw == nh + 1) { lgL1[u] = v; any = any || v != 0.0; }
      else if (j % nrw == 0) { lgL2[(size_t)u * nh + r] = v; lgL2[(size_t)r * nh + u] = v; any = true; }
      else if (j % nrw <= nh) any = true;
    }
    if (!any) return 0;   // this compartment's lag reads no direction
    // (an amount that reads a covariate interpolated where it lands: its rows are composed along the lag, fMove)
    if (stBad) return -1;
    rxMemAssign(adjointSweep, lgTd, nd, 0.0);
    std::vector<double> &td = lgTd;
    for (int d = 0; d < nd; ++d) {
      td[d] = par[d] >= 0 && par[d] < nh ? lgL1[par[d]] : 0.0;
      if (td[d] != 0.0 && !dirCarried(d)) return -1;   // a direction the solve does not carry
    }
    sp.eval(t, yM, false); lgO[0] = sp.out;
    // the solve's rates on both sides, with the infusions running at the event
    std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nBase), yA(eff, 0.0), fA(eff, 0.0);
    int neqD[2] = {eff, cSub};
    for (int s = 0; s < 2; ++s) {
      const double *y = s == 0 ? yM : yP;
      std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
      if (irate != NULL) std::copy(irate, irate + nBase, ind->InfusionRate);
      c_dydt(neqD, t, yA.data(), fA.data());
      std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
      rxMemAssign(adjointSweep, lgF[s], fA.begin(), fA.begin() + nBase);
      // z'' = J F (+ F_t: a covariate interpolated in time moves the right-hand side, fourth-order central differences
      // of the right-hand side in time) on the companion's states; the total derivatives dZ_d and the tangents' rates z'_d
      const double *Jv = lgO[s].data() + nb;
      rxMemAssign(adjointSweep, lgZdd[s], nb, 0.0); rxMemAssign(adjointSweep, lgZ[s], (size_t)nd * nb, 0.0); rxMemAssign(adjointSweep, lgZd[s], (size_t)nd * nb, 0.0);
      for (int i = 0; i < nb; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
        if (sp.rw[e].a < nb) lgZdd[s][i] += Jv[sp.rw[e].k] * lgF[s][sp.rw[e].a];
      if (lsCovMoves) {
        const double h = 1e-3 * (1.0 + fabs(t));
        std::vector<double> fp(eff, 0.0), fm(eff, 0.0), dh(nBase, 0.0);
        auto dRhs = [&](double hh) {
          for (int sg = 0; sg < 2; ++sg) {
            std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
            if (irate != NULL) std::copy(irate, irate + nBase, ind->InfusionRate);
            c_dydt(neqD, t + (sg == 0 ? hh : -hh), yA.data(), sg == 0 ? fp.data() : fm.data());
            std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
          }
        };
        dRhs(0.5 * h); for (int i = 0; i < nBase; ++i) dh[i] = 4.0 * (fp[i] - fm[i]) / h;   // 4 D(h/2) = 4 (f+ - f-) / h
        dRhs(h); for (int i = 0; i < nBase; ++i) dh[i] = (dh[i] - (fp[i] - fm[i]) / (2.0 * h)) / 3.0;
        for (int i = 0; i < nb; ++i) lgZdd[s][i] += dh[i];
      }
      for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v) {
        const int ti = pr.tan[(size_t)d * nb + v];
        if (ti < 0 && td[d] * lgF[s][v] != 0.0) return -1;   // (its total derivative F tau_d is not zero)
        lgZ[s][(size_t)d * nb + v] = (ti >= 0 ? y[ti] : 0.0) + lgF[s][v] * td[d];
        lgZd[s][(size_t)d * nb + v] = ti >= 0 ? lgF[s][ti] : 0.0;
      }
    }
    // the tangents among the base states; the forcing per direction pair
    lgT.clear();
    for (int l = 0; l < nd; ++l) if (par[l] >= 0 && par[l] < nh) for (int v = 0; v < nb; ++v) {
      const int m = pr.tan[(size_t)l * nb + v];
      if (m >= 0 && m < nb) lgT.push_back({l, v, m});
    }
    rxMemAssign(adjointSweep, lgGM, (size_t)nb * pr.npr, 0.0); rxMemAssign(adjointSweep, lgG, (size_t)nb * pr.npr, 0.0);
    auto zdTau = [&](int s, int a, int b, int v) { return lgZd[s][(size_t)a * nb + v] * td[b] + lgZd[s][(size_t)b * nb + v] * td[a] + lgZdd[s][v] * td[a] * td[b]; };
    auto dg = [&](int d, int v) { return (lgZd[0][(size_t)d * nb + v] + lgZdd[0][v] * td[d]) - (lgZd[1][(size_t)d * nb + v] + lgZdd[1][v] * td[d]); };
    for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k) {
      for (int v = 0; v < nb; ++v) { lgGM[(size_t)v * pr.npr + k] = zdTau(0, a, b, v); lgG[(size_t)v * pr.npr + k] += lgGM[(size_t)v * pr.npr + k] - zdTau(1, a, b, v); }
      for (const lsTan &x : lgT) {   // sum_l nu_{S_l}' (tau_la Dg[b] + tau_lb Dg[a])
        if (par[a] >= 0 && par[a] < nh) lgG[(size_t)x.m * pr.npr + k] += lgL2[(size_t)par[x.l] * nh + par[a]] * dg(b, x.v);
        if (par[b] >= 0 && par[b] < nh) lgG[(size_t)x.m * pr.npr + k] += lgL2[(size_t)par[x.l] * nh + par[b]] * dg(a, x.v);
      }
    }
    return 1;
  };
  // A multiply record whose F reads a direction (lsMultPrep): 0 the F rows of c are absent (the first-order scaling of
  // mapX is exact), 1 ready (dosePrep: the companion's F rows at the record), -1 not formed
  lsMultT mlt;
  auto multPrep = [&](const lsAdjEv &E, double t, const double *y) -> int {
    if (!pr.on || E.cmt < 0 || E.cmt >= pr.nB) return 0;
    const int nrw = pr.nVar - pr.nB + 3;
    bool anyF = false;
    for (int e = pr.eF0; e < pr.eF1; ++e) anyF = anyF || (pr.h2[4 * e] - RXADJ_MROW) / nrw == E.cmt;
    if (!anyF || E.amt == 0.0 || !dosePrep(E, t, y)) return 0;
    return lsMultPrep(pr, dpO.data() + pr.nB + sp.nJ, E.amt, E.cmt, E.rec, *lsAdjTls.A, nBase, mlt);
  };
  // The boluses into one compartment at one time move together under a lag time (the compartment's alag() is one
  // value) and add up: they are one bundle for lagPair.  n: the bundle's boluses (every event at the time, none an
  // ss = 2 dose), amt their sum, last the index of the last of them.
  struct lsBundle { int n = 0; double amt = 0.0, amtFt = 0.0; size_t last = 0; };
  auto bundleOf = [&](const std::vector<lsAdjEv> &evs, size_t k) -> lsBundle {
    lsBundle b;
    for (size_t m = 0; m < evs.size(); ++m) {
      if (evs[m].type != 0 || evs[m].ss2 || evs[m].cmt != evs[k].cmt) return lsBundle();
      ++b.n; b.amt += evs[m].amt; b.amtFt += evs[m].amtFt; b.last = m;
    }
    return b;
  };
  // ---- infusions whose rate or times read a direction (h2Dep = 3) ----
  // In its window an infusion adds R(p) e_c to the right-hand side of x and dR/dp_l e_c to that of S_l: the pair
  // forcing gains R_ab on x_c and R_lab on the tangent of c along l, a plain sum over the window's steps (rateAdd).
  // At its start and stop the state is continuous (K = identity) and the right-hand side jumps; when that time
  // tau(p) moves (a lag, a modeled duration, a rate or bioavailability that sets the duration) the S rows of K are
  // S_l+ = S_l- - dR tau_l e_c (dR the rate change), and the row gains (the moving-time formula of lagPair)
  //   nu' { -(dR tau_l)_ab on the tangents of c  +  (z'_a- - z'_a+) tau_b + (z'_b- - z'_b+) tau_a
  //         + (z''- - z''+) tau_a tau_b + (F- - F+) tau_ab }.
  // Rates and times are composed from the modifiers' derivatives (the companion's rows) by the product / quotient
  // rules up to third order: fixed rate: R = rate, duration F amt / rate; fixed duration: R = F amt / dur; modeled
  // rate: R = rate(p), duration F amt / R; modeled duration: dur(p), R = F amt / dur; start t + lag, stop + duration.
  struct lsJet { double v = 0.0; std::vector<double> g, H, T; };
  const int jN = pr.on ? pr.nVar - pr.nB : 0;
  auto jetC = [&](lsJet &J, double v) { J.v = v; rxMemAssign(adjointSweep, J.g, jN, 0.0); rxMemAssign(adjointSweep, J.H, (size_t)jN * jN, 0.0); rxMemAssign(adjointSweep, J.T, (size_t)jN * jN * jN, 0.0); };
  auto jetRead = [&](int kind, int c, const double *H, lsJet &J) -> bool {
    const int nb = pr.nB, n = jN, st = n + 3; bool have = false;
    jetC(J, 0.0);
    for (int e = pr.eM[kind]; e < pr.eM[kind + 1]; ++e) {
      const int *q = pr.h2 + 4 * e; const int j = q[0] - RXADJ_MROW - kind * RXADJ_MSTEP;
      if (j / st != c) continue;
      const int m = j % st, u = q[1] - nb, r = q[2] - nb; const double v = H[q[3]];
      if (m == n + 2) { J.v = v; have = true; }
      else if (m == n + 1) J.g[u] = v;
      else if (m == 0) { J.H[(size_t)u * n + r] = v; J.H[(size_t)r * n + u] = v; }
      else { J.T[((size_t)(m - 1) * n + u) * n + r] = v; J.T[((size_t)(m - 1) * n + r) * n + u] = v; }
    }
    return have;
  };
  auto jetMul = [&](const lsJet &A, const lsJet &B, lsJet &C) {
    const int n = jN; jetC(C, A.v * B.v);
    for (int a = 0; a < n; ++a) {
      C.g[a] = A.g[a] * B.v + A.v * B.g[a];
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = A.H[(size_t)a * n + b] * B.v + A.g[a] * B.g[b] + A.g[b] * B.g[a] + A.v * B.H[(size_t)a * n + b];
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = A.T[((size_t)a * n + b) * n + c] * B.v + A.v * B.T[((size_t)a * n + b) * n + c] +
            A.H[(size_t)a * n + b] * B.g[c] + A.H[(size_t)a * n + c] * B.g[b] + A.H[(size_t)b * n + c] * B.g[a] +
            A.g[a] * B.H[(size_t)b * n + c] + A.g[b] * B.H[(size_t)a * n + c] + A.g[c] * B.H[(size_t)a * n + b];
      }
    }
  };
  auto jetInv = [&](const lsJet &A, lsJet &C) {
    const int n = jN; const double u = 1.0 / A.v, u2 = u * u, u3 = u2 * u, u4 = u3 * u; jetC(C, u);
    for (int a = 0; a < n; ++a) {
      C.g[a] = -A.g[a] * u2;
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = -A.H[(size_t)a * n + b] * u2 + 2.0 * A.g[a] * A.g[b] * u3;
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = -A.T[((size_t)a * n + b) * n + c] * u2 +
            2.0 * u3 * (A.H[(size_t)a * n + b] * A.g[c] + A.H[(size_t)a * n + c] * A.g[b] + A.H[(size_t)b * n + c] * A.g[a]) -
            6.0 * u4 * A.g[a] * A.g[b] * A.g[c];
      }
    }
  };
  auto jetAxpy = [&](double sc, const lsJet &A, lsJet &C) {   // C += sc A
    C.v += sc * A.v;
    for (size_t i = 0; i < A.g.size(); ++i) C.g[i] += sc * A.g[i];
    for (size_t i = 0; i < A.H.size(); ++i) C.H[i] += sc * A.H[i];
    for (size_t i = 0; i < A.T.size(); ++i) C.T[i] += sc * A.T[i];
  };
  auto jetFlat = [](const lsJet &A) { for (double x : A.g) if (x != 0.0) return false; for (double x : A.H) if (x != 0.0) return false; for (double x : A.T) if (x != 0.0) return false; return true; };
  // A bolus amount whose bioavailability reads a covariate interpolated in time (linear, spline) lands at t + lag(p):
  // the amount is F(p, t + lag(p)), whose derivatives are the composite of the companion's rows F(p, s) at the landing
  // time s = t (their time derivatives up to third order: differences of the rows over a stencil that stays short of the
  // covariates' next breakpoint, one-sided at one, as lsAdjDoseAmtFt) with the lag's rows (read at the dose's record):
  // F + F_s D + F_ss D^2 / 2 + F_sss D^3 / 6, D = lag(p) - lag.  H: the companion's rows at (t, y), whose
  // bioavailability rows of the dosed compartment are replaced by the composite.  false: an entry of the composite has
  // no row (it is not formed)
  std::vector<double> fmKeep;
  auto fMove = [&](const lsAdjEv &E, double t, const double *y, double *H) -> bool {
    const int c = E.cmt;
    if (!pr.on || !lsCovMoves || pr.eF1 == pr.eF0 || pr.eL1 == pr.eF1 || c < 0 || c >= pr.nB || !lagRows(c)) return true;
    fmKeep = sp.out;
    struct Back { lsAdjSp &s; std::vector<double> &k; ~Back() { s.out = k; } } back{sp, fmKeep};
    rk4sNewindScope _ni(ind, E.ni);
    lsJet D, Fk[5], Fs, Fss, Fsss, D2, D3, Fh, tmp;
    {
      const int idx0 = ind->idx;
      if (E.rec >= 0) ind->idx = E.rec;
      sp.eval(E.rec >= 0 ? NA_REAL : t, y, true);   // (the lag as the forward read it: the record's covariates)
      ind->idx = idx0;
      jetRead(1, c, sp.out.data() + pr.nB + sp.nJ, D);
    }
    D.v = 0.0;
    if (jetFlat(D)) return true;
    double h; bool onBreak;
    lsAdjFtStep(ind, t, 0.2, &h, &onBreak);
    // stencil: t - 2h .. t + 2h, or t .. t + 4h at a breakpoint
    static const double wC[3][5] = {{1.0 / 12, -8.0 / 12, 0.0, 8.0 / 12, -1.0 / 12}, {-1.0 / 12, 16.0 / 12, -30.0 / 12, 16.0 / 12, -1.0 / 12},
                                    {-0.5, 1.0, 0.0, -1.0, 0.5}};
    static const double wF[3][5] = {{-25.0 / 12, 48.0 / 12, -36.0 / 12, 16.0 / 12, -3.0 / 12}, {35.0 / 12, -104.0 / 12, 114.0 / 12, -56.0 / 12, 11.0 / 12},
                                    {-2.5, 9.0, -12.0, 7.0, -1.5}};
    for (int k = 0; k < 5; ++k) {
      sp.eval(t + (onBreak ? k : k - 2) * h, y, true);
      jetRead(0, c, sp.out.data() + pr.nB + sp.nJ, Fk[k]);
    }
    lsJet *dk[3] = {&Fs, &Fss, &Fsss};
    for (int o = 0; o < 3; ++o) {
      jetC(*dk[o], 0.0);
      const double sc = 1.0 / (o == 0 ? h : o == 1 ? h * h : h * h * h);
      for (int k = 0; k < 5; ++k) jetAxpy((onBreak ? wF : wC)[o][k] * sc, Fk[k], *dk[o]);
    }
    // (rows that do not move in time: the amount reads no covariate that does, and the rows stay as they are)
    bool same = true;
    for (int k = 1; k < 5 && same; ++k) same = Fk[k].v == Fk[0].v && Fk[k].g == Fk[0].g && Fk[k].H == Fk[0].H && Fk[k].T == Fk[0].T;
    if (same) return true;
    // a landing close to a breakpoint shortens the step, and the k-th difference's roundoff grows as h^-k: bound what it
    // adds to the composite (eps |F| sum |w| / h^k along D^k / k!), and do not form a composite it would spoil
    auto jMax = [](const lsJet &A) { double m = fabs(A.v); for (double x : A.g) m = std::max(m, fabs(x)); for (double x : A.H) m = std::max(m, fabs(x));
                                      for (double x : A.T) m = std::max(m, fabs(x)); return m; };
    double fMax = 0.0, dMax = jMax(D), err = 0.0;
    for (int k = 0; k < 5; ++k) fMax = std::max(fMax, jMax(Fk[k]));
    for (int o = 0; o < 3; ++o) {
      double w = 0.0;
      for (int k = 0; k < 5; ++k) w += fabs((onBreak ? wF : wC)[o][k]);
      err += DBL_EPSILON * fMax * w * pow(dMax / h, o + 1) / (o == 0 ? 1.0 : o == 1 ? 2.0 : 6.0);
    }
    jetMul(D, D, D2); jetMul(D2, D, D3);
    jetRead(0, c, H, Fh);   // (the rows at the landing time: the stencil's center is that evaluation)
    jetMul(Fs, D, tmp); jetAxpy(1.0, tmp, Fh);
    jetMul(Fss, D2, tmp); jetAxpy(0.5, tmp, Fh);
    jetMul(Fsss, D3, tmp); jetAxpy(1.0 / 6.0, tmp, Fh);
    // write the composite into the rows, and read it back: an entry without a row is not formed
    const int n = jN, st = n + 3;
    for (int e = pr.eM[0]; e < pr.eM[1]; ++e) {
      const int *q = pr.h2 + 4 * e; const int j = q[0] - RXADJ_MROW;
      if (j / st != c) continue;
      const int m = j % st, u = q[1] - pr.nB, r = q[2] - pr.nB;
      H[q[3]] = m == n + 2 ? Fh.v : m == n + 1 ? Fh.g[u] : m == 0 ? Fh.H[(size_t)u * n + r] : Fh.T[((size_t)(m - 1) * n + u) * n + r];
    }
    if (err > 1e-7 * jMax(Fh)) return false;
    jetRead(0, c, H, tmp);
    double big = fabs(Fh.v), bad = fabs(tmp.v - Fh.v);
    const std::vector<double> *a[3] = {&Fh.g, &Fh.H, &Fh.T}, *b[3] = {&tmp.g, &tmp.H, &tmp.T};
    for (int o = 0; o < 3; ++o) for (size_t i = 0; i < a[o]->size(); ++i) { big = std::max(big, fabs((*a[o])[i])); bad = std::max(bad, fabs((*a[o])[i] - (*b[o])[i])); }
    return bad <= 1e-12 * std::max(1.0, big);
  };
  struct lsInfEv { int seg, cmt; double sgn; lsJet R, tau; };   // a start (sgn 1) or stop (-1) at a segment's start
  std::vector<lsInfEv> infEv;
  std::vector<std::vector<lsPF> > rateF;
  bool infBuilt = false;
  auto segAt = [&](double t) -> int { for (size_t sg = 0; sg < LSg.size(); ++sg) if (fabs(LSg[sg].t0 - t) < 1e-8) return (int)sg; return -1; };
  auto infBuild = [&]() {
    infBuilt = true;
    rxMemAssign(adjointSweep, rateF, LSg.size(), std::vector<lsPF>());
    if (!pr.on || rk4sAdj().h2Dep != 3 || pr.eM[4] == pr.eM[0] || prEvBad) return;
    const int nb = pr.nB, n = jN, nd = pr.nDir;
    const std::vector<int> &par = rk4sAdj().pairPar;
    // rec: the start's record (its alag() is read there); recOff: the stop's
    struct Win { int cmt, kind, key; double tOn, tOff, raw; int rec; int recOff = -1; bool cut = false; };
    std::vector<Win> wins, open;
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ix = ind->ix[i], ev = getEvid(ind, ix);
      if (isObs(ev) || !lsDoseRec(lsTanCmt, ev)) continue;
      int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
      if (_whI == EVIDF_NORMAL || _whI == EVIDF_REPLACE || _whI == EVIDF_MULT) continue;
      if (_wh0 != EVID0_REGULAR || _cmt < 0 || _cmt >= nb) { prEvBad = true; return; }   // an infusion record of a kind not reconstructed here
      const double t = ind->timeThread[ix], raw = getDose(ind, ix);
      if (_whI == EVIDF_INF_RATE || _whI == EVIDF_INF_DUR) {
        const int key = rk4sInfusionStartKey(ind, ix);
        if (raw > 0.0) { open.push_back({_cmt, _whI, key, t, R_PosInf, raw, i}); continue; }
        int wi = -1;   // the window this stop closes: its own start, else the most recent one
        for (size_t w = open.size(); w-- > 0;) {
          if (open[w].cmt != _cmt) continue;
          if (key >= 0 && open[w].key == key) { wi = (int)w; break; }
          if (wi < 0) wi = (int)w;
        }
        if (wi < 0) { prEvBad = true; return; }
        Win W = open[wi]; open.erase(open.begin() + wi);
        W.tOff = t; W.recOff = i;
        wins.push_back(W);
      } else if (_whI == EVIDF_MODEL_RATE_ON || _whI == EVIDF_MODEL_DUR_ON) {
        double tOff = R_PosInf;   // its stop: the record right after the start, else the next stop into the compartment
        const int ixOff = ix + 1;
        if (ixOff < ind->n_all_times) {
          int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(getEvid(ind, ixOff), &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
          if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt) tOff = ind->timeThread[ixOff];
        }
        for (int j = 0; !R_FINITE(tOff) && j < ind->n_all_times; ++j) {
          const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
          int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
          if ((_whI2 == EVIDF_MODEL_RATE_OFF || _whI2 == EVIDF_MODEL_DUR_OFF) && _cmt2 == _cmt && ind->timeThread[ind->ix[j]] > t + 1e-9) tOff = ind->timeThread[ind->ix[j]];
        }
        if (!R_FINITE(tOff)) { prEvBad = true; return; }
        wins.push_back({_cmt, _whI, -1, t, tOff, raw, i});
      }
    }
    for (const Win &W : open) wins.push_back(W);   // (still running when the solve ends)
    for (Win &W : wins) {   // a compartment switched off ends the windows into it there
      for (int j = 0; j < ind->n_all_times; ++j) {
        const int ej = getEvid(ind, ind->ix[j]); if (isObs(ej) || !isDose(ej)) continue;
        int _wh2, _cmt2, _wh1002, _whI2, _wh02; getWh(ej, &_wh2, &_cmt2, &_wh1002, &_whI2, &_wh02);
        const double te = ind->timeThread[ind->ix[j]];
        if (_wh02 == EVID0_OFF && _cmt2 == W.cmt && te > W.tOn + 1e-9 && te < W.tOff - 1e-9) { W.tOff = te; W.cut = true; }
      }
    }
    std::vector<double> keep = sp.out;
    // the lag of the record in place i, as the solve read it (kept when it has none)
    auto lagJet = [&](int i, int sg, int c, lsJet &J) {
      const rxAdjLagRead *r = rxAdjLagLog::get(ind, ind->ix[i]);
      if (r == NULL) return;
      const rxAdjLagAt at(ind, *r);
      sp.eval(r->t, LSg[sg].y0.data(), true);
      if (!jetRead(1, c, sp.H2(), J)) jetC(J, 0.0);
    };
    for (const Win &W : wins) {
      const int c = W.cmt, sOn = segAt(W.tOn), sOff = R_FINITE(W.tOff) ? segAt(W.tOff) : -1;
      if (sOn < 0) continue;   // it starts at the last record time: nothing after it
      lsJet F, L, M, Fa, Mi, R, d, tOn, tOff;
      { const rxDoseReadAt rd(ind, W.rec); sp.eval(W.tOn, LSg[sOn].y0.data(), true); }
      const double *H = sp.H2();
      if (!jetRead(0, c, H, F)) jetC(F, 1.0);
      if (!jetRead(1, c, H, L)) jetC(L, 0.0);
      jetC(R, 0.0); jetC(d, 0.0);
      const bool mdl = W.kind == EVIDF_MODEL_RATE_ON || W.kind == EVIDF_MODEL_DUR_ON;
      if (mdl && !jetRead(W.kind == EVIDF_MODEL_RATE_ON ? 2 : 3, c, H, M)) { prEvBad = true; break; }
      // the lag time was read by the forward solve at the start's record (its covariates), the other rows at the landing
      if (W.rec >= 0) {
        lagJet(W.rec, sOn, c, L);
      }
      lsJet Ls = L;   // the lag the stop moves with
      if (W.recOff >= 0) lagJet(W.recOff, sOn, c, Ls);
      // the duration: the landing times' difference less the two lags' (they differ when a covariate changed between the records)
      const double durT = (W.tOff - W.tOn) - (Ls.v - L.v);
      if (W.kind == EVIDF_INF_RATE) {            // R = rate; duration F amt / rate
        R.v = W.raw;
        if (R_FINITE(W.tOff) && F.v != 0.0 && !W.cut) jetAxpy(durT / F.v, F, d);
      } else if (W.kind == EVIDF_INF_DUR) {      // R = F amt / dur; fixed duration
        jetAxpy(W.raw, F, R); d.v = durT;
      } else {                                   // modeled rate: R = rate(p), duration F amt / R; modeled duration: the converse
        jetInv(M, Mi); jetC(Fa, 0.0); jetAxpy(W.raw, F, Fa);
        if (W.kind == EVIDF_MODEL_RATE_ON) { R = M; jetMul(Fa, Mi, d); } else { d = M; jetMul(Fa, Mi, R); }
      }
      // the rate the solve used: a kind read wrongly here gives NA rows, not numbers
      { const double prev = sOn > 0 && (int)LSg[sOn - 1].infRate.size() == nBase ? LSg[sOn - 1].infRate[c] : 0.0;
        const double got = (int)LSg[sOn].infRate.size() == nBase ? LSg[sOn].infRate[c] - prev : R_NaN;
        if (LSg[sOn].ev.empty() && !(fabs(got - R.v) <= 1e-7 * std::max(1.0, fabs(R.v)))) { prEvBad = true; break; } }
      tOn = L; tOff = Ls;
      if (W.cut) jetC(tOff, W.tOff); else jetAxpy(1.0, d, tOff);   // (a cut window's end is a record's time)
      infEv.push_back({sOn, c, 1.0, R, tOn});
      if (sOff >= 0) infEv.push_back({sOff, c, -1.0, R, tOff});
      if (jetFlat(R)) continue;
      // the window's forcing: R_ab on c, R_lab on the tangent of c along l
      std::vector<lsPF> fs;
      fs.push_back({c, std::vector<double>(pr.npr, 0.0)});
      for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k)
        if (par[a] >= 0 && par[a] < n && par[b] >= 0 && par[b] < n) fs[0].v[k] = R.H[(size_t)par[a] * n + par[b]];
      for (int l = 0; l < nd; ++l) {
        const int m = pr.tan[(size_t)l * nb + c];
        if (m < 0 || m >= nb || par[l] < 0 || par[l] >= n) continue;
        fs.push_back({m, std::vector<double>(pr.npr, 0.0)});
        for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k)
          if (par[a] >= 0 && par[a] < n && par[b] >= 0 && par[b] < n) fs.back().v[k] = R.T[((size_t)par[l] * n + par[a]) * n + par[b]];
      }
      for (size_t sg = 0; sg < LSg.size(); ++sg)
        if (LSg[sg].t0 >= W.tOn - 1e-8 && LSg[sg].t0 < W.tOff - 1e-8) rateF[sg].insert(rateF[sg].end(), fs.begin(), fs.end());
    }
    sp.out = keep;
  };
  // the start / stop terms of the infusions at segment seg's start, per base state and pair (infG, empty: none); false: cannot be formed
  std::vector<double> infG;
  auto infPrep = [&](int seg) -> bool {
    infG.clear();
    const int nb = pr.nB, n = jN, nd = pr.nDir;
    const std::vector<int> &par = rk4sAdj().pairPar;
    const lsAux &Tp = *lsAdjTls.A;
    for (const lsInfEv &V : infEv) {
      if (V.seg != seg || jetFlat(V.tau)) continue;   // (a time that does not move: no term)
      const lsAdjSeg &Sg = LSg[seg];
      if (!Sg.ev.empty()) return false;               // (with a jump at the same time the states in between are not recorded)
      int nAt = 0;
      for (const lsInfEv &V2 : infEv) if (V2.seg == seg) ++nAt;
      const double *yM = NULL; int cnt = 0;
      for (size_t i = 0; i < Tp.preT.size(); ++i) if (fabs(Tp.preT[i] - Sg.t0) < 1e-8) { yM = Tp.preY[i].data(); ++cnt; }
      if (nAt != 1 || cnt != 1) return false;
      std::vector<double> td(nd, 0.0);
      for (int d = 0; d < nd; ++d) {
        td[d] = par[d] >= 0 && par[d] < n ? V.tau.g[par[d]] : 0.0;
        if (td[d] != 0.0 && !dirCarried(d)) return false;
      }
      lgKeep = sp.out;
      struct Back { lsAdjSp &s; std::vector<double> &k; ~Back() { s.out = k; } } back{sp, lgKeep};
      std::vector<double> irSave(ind->InfusionRate, ind->InfusionRate + nBase), yA(eff, 0.0), fA(eff, 0.0);
      int neqD[2] = {eff, cSub};
      for (int s2 = 0; s2 < 2; ++s2) {
        const double *y = s2 == 0 ? yM : Sg.y0.data();
        const lsAdjSeg *Sr = s2 == 1 ? &Sg : (seg > 0 ? &LSg[seg - 1] : NULL);
        sp.eval(Sg.t0, y, false);
        std::fill(yA.begin(), yA.end(), 0.0); std::copy(y, y + nBase, yA.begin());
        if (Sr != NULL && (int)Sr->infRate.size() == nBase) std::copy(Sr->infRate.begin(), Sr->infRate.end(), ind->InfusionRate);
        else std::fill(ind->InfusionRate, ind->InfusionRate + nBase, 0.0);
        c_dydt(neqD, Sg.t0, yA.data(), fA.data());
        std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
        rxMemAssign(adjointSweep, lgF[s2], fA.begin(), fA.begin() + nBase);
        const double *Jv = sp.J();
        rxMemAssign(adjointSweep, lgZdd[s2], nb, 0.0); rxMemAssign(adjointSweep, lgZd[s2], (size_t)nd * nb, 0.0);
        for (int i = 0; i < nb; ++i) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
          if (sp.rw[e].a < nb) lgZdd[s2][i] += Jv[sp.rw[e].k] * lgF[s2][sp.rw[e].a];
        for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v) {
          const int ti = pr.tan[(size_t)d * nb + v];
          lgZd[s2][(size_t)d * nb + v] = ti >= 0 ? lgF[s2][ti] : 0.0;
        }
      }
      const int c = V.cmt; const double sg = V.sgn;
      rxMemAssign(adjointSweep, infG, (size_t)nb * pr.npr, 0.0);
      for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k) {
        const int pa = par[a], pb = par[b];
        const bool ok = pa >= 0 && pa < n && pb >= 0 && pb < n;
        const double tab = ok ? V.tau.H[(size_t)pa * n + pb] : 0.0, Rab = ok ? V.R.H[(size_t)pa * n + pb] : 0.0;
        const double Ra = pa >= 0 && pa < n ? V.R.g[pa] : 0.0, Rb = pb >= 0 && pb < n ? V.R.g[pb] : 0.0;
        for (int u = 0; u < nb; ++u)
          infG[(size_t)u * pr.npr + k] += (lgZd[0][(size_t)a * nb + u] - lgZd[1][(size_t)a * nb + u]) * td[b] + (lgZd[0][(size_t)b * nb + u] - lgZd[1][(size_t)b * nb + u]) * td[a] +
                                          (lgZdd[0][u] - lgZdd[1][u]) * td[a] * td[b] + (lgF[0][u] - lgF[1][u]) * tab;
        for (int l = 0; l < nd; ++l) {   // -(dR tau_l)_ab on the tangent of c along l
          const int m = pr.tan[(size_t)l * nb + c], pl = par[l];
          if (m < 0 || m >= nb || pl < 0 || pl >= n || !ok) continue;
          infG[(size_t)m * pr.npr + k] -= sg * (Rab * V.tau.g[pl] + Ra * V.tau.H[(size_t)pl * n + pb] + Rb * V.tau.H[(size_t)pl * n + pa] +
                                                V.R.v * V.tau.T[((size_t)pl * n + pa) * n + pb]);
        }
      }
    }
    return true;
  };
  // ---- pair rows of a steady state: lam' d2 Y_ss / da db ----
  // Y_ss = Phi(Y_ss, p), Phi one period of the regimen, re-recorded from Y_ss with the dop853 tableau (every state of
  // the solve, so its stage states hold the tangents along the period).  Then (I - M)' z = lam with M = Phi_y, and the
  // term is z' D2Phi[W_a, W_b]: the pair quadrature of the period's transposed stages started from z.  On the sweep's
  // vectors M' is block triangular and every diagonal block is the n x n monodromy of the model states alone: one
  // inverse (Mi), the vectors solved level by level, the coupling of a level from one more transposed period.  The
  // constant state of a continuous infusion solves f(Y_ss, p) + R = 0: the term is -(J^-T lam)' D2f[W_a, W_b] at Y_ss.
  // One per steady state of the subject (_lsSsAll), built on first use.
  struct lsSsP { int st = 0, bCmt = -1; double bAmt = 0.0; rk4s_rec rec; rksTableau tab; std::vector<double> pc, Mi;   // st: 0 not built, 1 ready, 2 cannot be formed; pc: the companion's states at every stage
                 double lag = -1.0; size_t lagStep = 0; std::vector<double> yLag; };   // a lagged bolus: its time in the period, the steps before it, the state after it
  std::vector<lsSsP> ssPs(_lsSsAll.size());
  size_t ssPper = 0;
  // An observation record's place in the sweep: its segment (-1: before the first, it reads the
  // initial conditions), and the events at its time that no segment start carries (evAt).
  struct lsObs { int seg; double t; std::vector<lsAdjEv> evAt; };
  auto obsAt = [&](int i, double ti, const double *out) {
    lsObs O{-1, ti, {}};   // (-1: before the solve's first segment, as a model time before the first dose is)
    for (int sgi = (int)LSg.size() - 1; sgi >= 0; --sgi) { if (LSg[sgi].t0 <= ti + 1e-9) { O.seg = sgi; break; } }
    // A segment opens after all the events at its time; an observation recorded before one of
    // them (tieOrder = "data") reads the state before that segment, as the previous one ends.
    if (O.seg >= 0 && fabs(LSg[O.seg].t0 - ti) <= 1e-9) {
      for (int j = i + 1; j < ind->n_all_times; ++j) {
        if (fabs(ind->timeThread[ind->ix[j]] - ti) > 1e-8) break;
        const int ej = getEvid(ind, ind->ix[j]);
        if (ej == 3 || isDose(ej)) { --O.seg; break; }
      }
    }
    // No segment opens after the events at the last record time, so an observation there (or
    // before the segment opened at its time) transposes the events recorded before it itself.
    if (O.seg < 0 || LSg[O.seg].t0 < ti - 1e-9) {
      // (a record just before ti that opened the segment is transposed there)
      O.evAt = lsEventsAt(ti, i, out, -1, O.seg);
      bool has8 = false;
      for (size_t k = 0; k < O.evAt.size(); ++k) has8 = has8 || O.evAt[k].type == (_lsSsIs2 ? 9 : 8);
      if (ssAtLast && !has8 && i > _lsSsIdx && fabs(ti - _lsSsT) < 1e-8 && !ss2Only(ti))
        O.evAt.insert(O.evAt.begin(), lsAdjEv{_lsSsIs2 ? 9 : 8, -1, 1.0, 0.0, 0.0});
    }
    return O;
  };
  // A reset recorded before this observation but after its segment opened means liblsoda took no
  // step since the reset (e.g. an all-zero state): the observation reads the initial condition.
  auto atReset = [&](const lsObs &O, double tReset) { return O.seg >= 0 && tReset > LSg[O.seg].t0 + 1e-9 && tReset < O.t - 1e-9; };
  const bool seeded = rk4sSeedActive();
  {
    // One backward sweep for all cover sets: each observation's covector, through its coincident events, is added
    // to the set's Nordsieck costate at the observation's bracketing step as the sweep passes it; at a segment
    // head the costate of the segment's start is carried into the previous segment the same way.
    // The sweep runs on adjoints of the model states alone (lsAdjX): every seed set's costate is one n-vector per
    // block that it reaches; vectors that nothing forces and whose seeds are equal are carried once (the tangent
    // blocks of the Hessian-row sets all hold the same adjoint).  All vectors sit side by side in one buffer: the row
    // operations run once over it, the solves share one inverse, h J^T w comes from the solve itself
    // ((I - h el1 J)^T w = a gives h J^T w = (w - a) / el1), and only the forcing between blocks and the parameter
    // quadratures are products with Jacobian entries.  Events, steady states and steps transposed as executed act
    // on the same vectors: a base state c of set k is entry posOf[c] of the set's vector of block blkOf[c].
    // onlyRec >= 0: the covers are of that one record alone (any observation-type record; the per-observation interface)
    auto runSetsX = [&](const std::vector<int> &obsI, const std::vector<const double *> &cv, double *g, int onlyRec) {
      typedef lsAdjX::En En;
      const int nSet = (int)cv.size(), n = xk.n, nBk = xk.nBk, nBx = xk.nB, nJ = sp.nJ;
      std::vector<std::vector<double> > muK(nSet, std::vector<double>(np, 0.0));
      const long nExec0 = nExec;
      const bool seedCov = pr.gOn && lsPc.oseed != NULL;
      const bool dosB = op->adjDfOff >= 0 || op->adjDlagOff >= 0 || op->adjDrateOff >= 0;
      // a plan: the carried vectors (by level: a vector follows the ones that force it), the forcing products
      // target t += C(row block -> column block)^T source s (by the source's level) and the quadrature products
      // set k's row += (a block's rows on the parameters)^T its vector
      struct XL { int t, s; const En *e0, *e1; };
      struct XQ { int a, k; const En *e0, *e1; };
      struct XPlan { int m = 0, nLev = 0, T = 0; std::vector<int> aOf, lvOff, lkOff; std::vector<XL> lk; std::vector<XQ> qd; std::vector<double> mask; bool maskOn = false;
        std::vector<int> mz, mzOff;   // the masked positions (mask == 0), by level
        int vN = 0; std::vector<int> vA; };   // the model-state vectors of sets 0 .. vN - 1 are combinations of the vectors vA (rxode2AdjXComb)
      lsAdjTlsT &Tx = lsAdjTls;
      // (the jump of the tangents at a lagged dose adds to the model states' vectors of every set: no combinations)
      const bool xcOk = Tx.xcN > 0 && !(tanL.on() && op->adjDlagOff >= 0);
      const int xcN = (xcOk && Tx.xcN <= nSet && Tx.xcSrc < nSet && Tx.xcBlk < nBk) ? Tx.xcN : 0;
      const int xcB = xcN > 0 ? Tx.xcBlk : 0, xcSrc = Tx.xcSrc;
      const double *xcC = Tx.xcCoef.data();
      if (xcB > 0) rxMemResize(adjointSweep, muK, nSet + xcB, std::vector<double>(np, 0.0));   // the block vectors' quadratures as model-state vectors
      // aOf: the vector of (set, block) before ordering (-1 none); lev: its level; def: the positions a vector has
      auto mkPlan = [&](XPlan &P, std::vector<int> aOf, const std::vector<int> &lev, const std::vector<std::vector<char> > &def, std::vector<int> &perm) {
        P.m = (int)lev.size(); P.T = P.m * n; P.nLev = 0;
        for (int a = 0; a < P.m; ++a) P.nLev = std::max(P.nLev, lev[a] + 1);
        rxMemAssign(adjointSweep, perm, P.m, 0); rxMemAssign(adjointSweep, P.lvOff, P.nLev + 1, 0); rxMemAssign(adjointSweep, P.lkOff, P.nLev + 1, 0);
        { int c = 0; for (int L = 0; L < P.nLev; ++L) { P.lvOff[L] = c; for (int a = 0; a < P.m; ++a) if (lev[a] == L) perm[a] = c++; } P.lvOff[P.nLev] = c; }
        for (size_t q = 0; q < aOf.size(); ++q) if (aOf[q] >= 0) aOf[q] = perm[aOf[q]];
        P.aOf.swap(aOf);
        rxMemAssign(adjointSweep, P.mask, P.T, 1.0); P.maskOn = false;
        for (int a = 0; a < P.m; ++a) for (int i = 0; i < n; ++i) if (!def[a][i]) { P.mask[(size_t)perm[a] * n + i] = 0.0; P.maskOn = true; }
        rxMemAssign(adjointSweep, P.mzOff, P.nLev + 1, 0);
        lsAdjMaskList(P.mask, P.lvOff, n, P.mz, P.mzOff);
        P.lk.clear(); P.qd.clear();
        for (int L = 0; L < P.nLev; ++L) {
          P.lkOff[L] = (int)P.lk.size();
          for (int k = 0; k < nSet; ++k) for (int rb = 0; rb < nBk; ++rb) {
            const int sa = P.aOf[(size_t)k * nBk + rb];
            if (sa < P.lvOff[L] || sa >= P.lvOff[L + 1]) continue;
            for (int b = 0; b < nBk; ++b) if (b != rb && xk.rd(rb, b) && P.aOf[(size_t)k * nBk + b] >= 0) P.lk.push_back({P.aOf[(size_t)k * nBk + b], sa, xk.cp.data() + xk.cOff[(size_t)rb * nBk + b], xk.cp.data() + xk.cOff[(size_t)rb * nBk + b + 1]});
          }
        }
        P.lkOff[P.nLev] = (int)P.lk.size();
        for (int k = 0; k < nSet; ++k) for (int b = 0; b < nBk; ++b) {
          const int a = P.aOf[(size_t)k * nBk + b];
          if (a < 0) continue;
          if (b == 0) { if (!xk.fp.empty()) P.qd.push_back({a, k, xk.fp.data(), xk.fp.data() + xk.fp.size()}); }
          else if (xk.dOff[b + 1] > xk.dOff[b]) P.qd.push_back({a, k, xk.dp.data() + xk.dOff[b], xk.dp.data() + xk.dOff[b + 1]});
        }
      };
      // set k's value on base state c in the vectors V (0 where the set has no vector there)
      // fn(i, f): valZ(P, V, k, c) is the sum of f V[i]
      auto idxZ = [&](const XPlan &P, int k, int c, auto &&fn) {
        const int a = c < nBx ? P.aOf[(size_t)k * nBk + xk.blkOf[c]] : -1;
        if (a >= 0) { fn((size_t)a * n + xk.posOf[c], 1.0); return; }
        if (k >= P.vN || c >= nBx || xk.blkOf[c] != 0) return;
        for (int l = 0; l < xcB; ++l) if (P.vA[l] >= 0) fn((size_t)P.vA[l] * n + xk.posOf[c], xcC[(size_t)k * xcB + l]);
      };
      auto valZ = [&](const XPlan &P, const double *V, int k, int c) -> double {
        double v = 0.0;
        idxZ(P, k, c, [&](size_t i, double f) { v += f * V[i]; });
        return v;
      };
      // f(c, value) over set k's values on the base states
      auto eachZ = [&](const XPlan &P, const double *V, int k, auto &&f) {
        for (int b = 0; b < nBk; ++b) {
          const int a = P.aOf[(size_t)k * nBk + b], *sb = &xk.st[(size_t)b * n];
          if (a < 0 && (b > 0 || k >= P.vN)) continue;
          for (int i = 0; i < n; ++i) if (sb[i] >= 0) f(sb[i], a < 0 ? valZ(P, V, k, sb[i]) : V[(size_t)a * n + i]);
        }
      };
      // A first-order term of an event: mq[k] += sc (sum_i a_i (set k's value on state c_i)) b, b a row over the parameters
      struct XA { int c; double v; };
      std::vector<XA> aJ;
      auto addQ = [&](const XPlan &P, const double *V, const std::vector<XA> &a, const double *b, double sc, std::vector<std::vector<double> > &mq) {
        if (sc == 0.0) return;
        for (int k = 0; k < nSet; ++k) {
          double x = 0.0;
          for (const XA &q : a) x += q.v * valZ(P, V, k, q.c);
          x *= sc;
          if (x != 0.0) { double *mk = mq[k].data(); for (int p = 0; p < np; ++p) mk[p] += x * b[p]; }
        }
      };
      auto addC = [&](const XPlan &P, const double *V, int c, const double *D, double sc, std::vector<std::vector<double> > &mq) {   // the row of state c in D (nBase x np)
        if (sc == 0.0) return;
        for (int k = 0; k < nSet; ++k) { const double x = sc * valZ(P, V, k, c); if (x != 0.0) { double *mk = mq[k].data(); for (int p = 0; p < np; ++p) mk[p] += x * D[(size_t)c * np + p]; } }
      };
      // a row r (np) of state c
      auto addR = [&](const XPlan &P, const double *V, int c, const double *r, double sc,
          std::vector<std::vector<double> > &mq) {
        if (sc == 0.0) return;
        for (int k = 0; k < nSet; ++k) { const double x = sc * valZ(P, V, k, c);
            if (x != 0.0) { double *mk = mq[k].data(); for (int p = 0; p < np; ++p) mk[p] += x * r[p]; } }
      };
      // the window terms of a list (k = 0: dR rows, 1: dF rows) on V, scaled by sc
      auto addWin = [&](const XPlan &P, const double *V, const lsAdjWBV &L, int k, double sc,
          std::vector<std::vector<double> > &mq) {
        if (lsWinRows.empty() || (k == 0 ? op->adjDrateOff : op->adjDfOff) < 0) return;
        for (const lsAdjWB &e : L) addR(P, V, lsWin[e.w].cmt, winRow(e.w, k), sc * e.a, mq);
      };
      auto colJ = [&](int c) -> const std::vector<XA> & {   // column c of the Jacobian last evaluated
        aJ.clear();
        if (c < nBx) for (const std::pair<int, int> &q : lsCol(c)) aJ.push_back({q.second, sp.J()[q.first]});
        return aJ;
      };
      // sc * (parameter rows)^T V into the sets' quadratures mq
      auto quadX = [&](const XPlan &P, double sc, const double *V, const double *Jv, std::vector<std::vector<double> > &mq) {
        for (const XQ &q : P.qd) {
          double *mk = mq[q.k].data(); const double *v = V + (size_t)q.a * n;
          for (const En *e = q.e0; e < q.e1; ++e) mk[e->j] += sc * Jv[e->k] * v[e->i];
        }
      };
      // out = J^T V (f_x^T on every vector, and the forcing products)
      auto jtX = [&](const XPlan &P, const double *V, const double *Jv, double *out) {
        for (int c = 0; c < P.T; ++c) out[c] = 0.0;
        for (const En &e : xk.fx) { const double v = Jv[e.k]; for (int a = 0; a < P.m; ++a) out[(size_t)a * n + e.j] += v * V[(size_t)a * n + e.i]; }
        for (const XL &l : P.lk) { double *ct = out + (size_t)l.t * n; const double *ws = V + (size_t)l.s * n; for (const En *e = l.e0; e < l.e1; ++e) ct[e->j] += Jv[e->k] * ws[e->i]; }
        if (P.maskOn) for (int c = 0; c < P.T; ++c) out[c] *= P.mask[c];
      };
      // W = the solve of every vector against Mi with the forcing of the vectors solved before it:
      // W_a = Mi (A_a + cf sum C^T W_s)   (a step: Mi = (I - hl f_x)^-T, cf = hl; J^T W = A: Mi = f_x^-T, cf = -1)
      std::vector<double> gX, rhsX(n, 0.0);
      auto solveX = [&](const XPlan &P, const double *Mi, double cf, const double *Jv, const double *Av, double *w) {
        if ((int)gX.size() < P.T) rxMemAssign(adjointSweep, gX, P.T, 0.0);
        double *gf = gX.data();
        for (int L = 0; L < P.nLev; ++L) {
          const int v0 = P.lvOff[L], nv = P.lvOff[L + 1] - v0;
          if (L == 0) lsAdjMulVecs(nv, n, Mi, Av + (size_t)v0 * n, w + (size_t)v0 * n);
          else {   // the level's right-hand sides: A + cf * (the forcing of the levels before), the forcing cleared
            if ((int)rhsX.size() < nv * n) rxMemAssign(adjointSweep, rhsX, (size_t)nv * n, 0.0);
            const double *av = Av + (size_t)v0 * n; double *gv = gf + (size_t)v0 * n, *rb = rhsX.data();
            for (int i = 0; i < nv * n; ++i) { rb[i] = av[i] + cf * gv[i]; gv[i] = 0.0; }
            lsAdjMulVecs(nv, n, Mi, rb, w + (size_t)v0 * n);
          }
          for (int x = P.mzOff[L]; x < P.mzOff[L + 1]; ++x) w[P.mz[x]] = 0.0;
          for (int q = P.lkOff[L]; q < P.lkOff[L + 1]; ++q) {
            const XL &l = P.lk[q]; double *gt = gf + (size_t)l.t * n; const double *ws = w + (size_t)l.s * n;
            for (const En *e = l.e0; e < l.e1; ++e) gt[e->j] += Jv[e->k] * ws[e->i];
          }
        }
      };
      // the companion at (t, y); blocks: also the dose blocks (dF, dlag, drate) in lhs
      auto evalD = [&](double t, const double *y, bool blocks) {
        if (blocks && !virt) { for (int i = 0; i < eff; ++i) A[i] = 0.0; for (int i = 0; i < nBase; ++i) A[i] = y[i]; calc_lhs(cSub, t, A.data(), lhs); }
        sp.eval(t, y);
        if (blocks && virt) sp.fill(lhs);
      };
      // pair rows of this pass (one per set): a set's step vector on the base layout is read from its vectors
      // the initial values' rows, per set of initial conditions (rk4sEachIni())
      std::vector<std::vector<double> > iniH;
      prK.clear(); prBad = false;
      if (pr.on && lsPc.row != NULL && !infBuilt) infBuild();
      if (pr.on && lsPc.row != NULL) {
        for (int k = 0; k < nSet; ++k) prK.push_back(lsPc.row + (size_t)k * pr.npr);
        lsEnter(0);
        if (pr.e3 > pr.e2) rk4sEachIni(ind, cSub, [&](int, const rk4sIniScope &at) {
          sp.eval(at.t, LSg[0].y0.data(), true);
          iniH.push_back(std::vector<double>(sp.H2(), sp.H2() + (sp.out.size() - nBx - nJ)));
        });
      }
      const bool prOn = !prK.empty();
      auto pairQ = [&](const XPlan &P, const double *V, double sc, int ea, int eb, int row0, const double *H) {
        if (nSet == 1) { pr.quad(prK[0], sc, [&](int c) { return valZ(P, V, 0, c); }, ea, eb, row0, H); return; }
        pr.contract(ea, eb, row0, H);
        for (int k = 0; k < nSet; ++k) {
          double *row = prK[k]; const double *g = pr.G.data();
          for (int c : pr.gRow) { const double x = sc * valZ(P, V, k, c); for (int q = 0; q < pr.npr; ++q) row[q] += x * g[q]; g += pr.npr; }
        }
      };
      // the pair forcings of a window (rateF) / of an event (per base state and pair) on every set's row
      auto pairF = [&](const XPlan &P, const double *V, double sc, int seg) {
        if (rateF.empty()) return;
        for (const lsPF &f : rateF[seg]) for (int k = 0; k < nSet; ++k) {
          const double x = sc * valZ(P, V, k, f.m);
          if (x != 0.0) for (int q = 0; q < pr.npr; ++q) prK[k][q] += x * f.v[q];
        }
      };
      auto pairG = [&](const XPlan &P, const double *V, const std::vector<double> &G, int k) {
        double *row = prK[k];
        eachZ(P, V, k, [&](int c, double x) { if (x != 0.0) { const double *g = &G[(size_t)c * pr.npr]; for (int q = 0; q < pr.npr; ++q) row[q] += x * g[q]; } });
      };
      // a bolus (or a replace) whose bioavailability reads a direction, on every set's row (dosePrep)
      std::vector<double> dpW;
      auto doseX = [&](const XPlan &P, const double *V, const lsAdjEv &E, double t, const double *y) {
        if (!dosePrep(E, t, y)) return;
        if (!fMove(E, t, y, dpO.data() + nBx + nJ)) { prBad = true; return; }
        const int c = E.cmt, nh1 = pr.nVar - pr.nB + 3;
        const std::vector<int> &par = rk4sAdj().pairPar;
        for (int k = 0; k < nSet; ++k) {
          rxMemAssign(adjointSweep, dpW, nh1, 0.0);
          dpW[0] = E.amt * valZ(P, V, k, c);
          for (int d = 0; d < pr.nDir; ++d) {
            const int m = pr.tan[(size_t)d * pr.nB + c];
            if (m >= 0 && m < pr.nB && par[d] >= 0 && par[d] < nh1 - 3) dpW[1 + par[d]] += E.amt * valZ(P, V, k, m);
          }
          pr.quad(prK[k], 1.0, [&](int j) { return j / nh1 == c ? dpW[j % nh1] : 0.0; }, pr.eF0, pr.eF1, RXADJ_MROW, dpO.data() + nBx + nJ);
        }
      };
      // a multiply record x+ = m x on c: exact with the first-order scaling lambda- = m lambda+ (mapX, on every set's
      // vectors and so on the pair rows) when F of c reads no direction (multPrep: else its terms) and neither does the
      // lag time of c (a moving record's time).  false: the lag time does, and its second-order terms are not formed
      auto multPlain = [&](int c) {
        const int nh1 = pr.nVar - pr.nB + 3;
        for (int e = pr.eF1; e < pr.eL1; ++e) if ((pr.h2[4 * e] - RXADJ_MROW - RXADJ_MSTEP) / nh1 == c) return false;
        return true;
      };
      // the multiply record's terms (multPrep, before mapX, on nu+): every set's pair row, and phi_k = sum_d m_d n_d
      // that the costate of x_c gains in multFeed (after mapX)
      std::vector<double> mxPhi, mxGv, mxQv;
      std::vector<char> mxDn;   // the vectors that gained their phi (sets with equal seeds share one)
      auto multX = [&](const XPlan &P, const double *V) {
        const int nd = pr.nDir, nh1 = pr.nVar - pr.nB + 3;
        const std::vector<int> &par = rk4sAdj().pairPar;
        rxMemAssign(adjointSweep, mxPhi, nSet, 0.0);
        for (int k = 0; k < nSet; ++k) {
          rxMemAssign(adjointSweep, dpW, nh1, 0.0);
          rxMemAssign(adjointSweep, mxGv, nd, 0.0); rxMemAssign(adjointSweep, mxQv, nd, 0.0);
          const double n0 = valZ(P, V, k, mlt.c);
          double s = n0 * mlt.X;
          for (int e = 0; e < nd; ++e) mxGv[e] = n0 * mlt.S[e];
          for (size_t f = 0; f < mlt.fam.size(); ++f) {
            const int d = mlt.fam[f];
            const double nf = valZ(P, V, k, mlt.famS[f]);
            if (nf == 0.0) continue;
            s += nf * mlt.S[d]; mxPhi[k] += mlt.m[d] * nf;
            if (par[d] >= 0 && par[d] < nh1 - 3) dpW[1 + par[d]] += mlt.raw * nf * mlt.X;
            for (int e = 0; e < nd; ++e) {
              mxGv[e] += nf * mlt.T[f * nd + e]; mxQv[e] += nf * mlt.m2[(size_t)d * nd + e];
            }
          }
          if (!prOn) continue;
          dpW[0] = mlt.raw * s;
          pr.quad(prK[k], 1.0, [&](int j) { return j / nh1 == mlt.c ? dpW[j % nh1] : 0.0; }, pr.eF0, pr.eF1, RXADJ_MROW,
                  dpO.data() + nBx + nJ);
          for (int a = 0; a < nd; ++a) for (int b = a; b < nd; ++b)
            prK[k][rk4sPairK(a, b, nd)] +=
                mlt.m[a] * mxGv[b] + mlt.m[b] * mxGv[a] + mxQv[a] * mlt.S[b] + mxQv[b] * mlt.S[a];
        }
      };
      auto multFeed = [&](const XPlan &P, double *V) {
        rxMemAssign(adjointSweep, mxDn, P.m, 0);
        for (int k = 0; k < nSet; ++k) {
          if (mxPhi[k] == 0.0) continue;
          const int a = P.aOf[(size_t)k * nBk + xk.blkOf[mlt.c]];
          if (a < 0) { prBad = true; continue; }   // (the set has no vector to feed)
          if (mxDn[a]) continue;
          mxDn[a] = 1; V[(size_t)a * n + xk.posOf[mlt.c]] += mxPhi[k];
        }
      };
      // the initial values of set r (rk4sIniDx0()): mu += V' dx0/dp (and their second derivatives along the pairs)
      struct XD { int r, c, p; double v; };
      std::vector<XD> dx0S;
      for (size_t q = 0; q < dx0V.size(); ++q)
        if (dx0V[q] != 0.0) dx0S.push_back({(int)(q / ((size_t)nBase * np)), (int)(q / np) % nBase, (int)(q % np),
            dx0V[q]});
      auto iniX = [&](const XPlan &P, const double *V, int r) {
        for (int k = 0; k < nSet; ++k) { double *mk = muK[k].data();
            for (const XD &d : dx0S) if (d.r == r) mk[d.p] += d.v * valZ(P, V, k, d.c); }
        if (prOn && !iniH.empty()) pairQ(P, V, 1.0, pr.e2, pr.e3, rk4sAdj().h2Nb + pr.nOut, iniH[r].data());
      };
      const int ini0 = rk4sResetsTo(ind, ind->n_all_times, LSg[0].t0);   // the last reset before the first segment
      // the steady state the subject starts from or is put on: mu += V' dY_ss/dp (on the vectors).
      // continuous infusion: -(J^-T V)' F_p at Y_ss; a periodic regimen: the series sum_j (M^T)^j V over the recorded
      // period's transposed explicit steps (the stage Jacobians' entries kept in ssJ), with the regimen's own terms
      // (bioavailability of the dose, the infusion's forcing and end, the lag hooks) as rk4sSsIc::periodT has them
      std::vector<double> ssW, ssNu, ssYb, ssKb, ssAb;
      std::vector<std::vector<double> > muS;
      // The steps sLo .. sHi - 1 of a recorded period on the vectors, transposed, last first (explicit stages; all of
      // them
      // by default).  Jt: the companion's Jacobian (and, for pair rows, second-derivative) states of every stage, strd
      // apart; mq: the parameter quadratures (NULL: none), with that of nRun infusions of Q; rows: the stages' pair
      // terms
      // into the sets' rows
      auto perT = [&](const XPlan &P, const rk4s_rec *R, const rksTableau &Tb, const double *Jt, size_t strd, double *nu,
                      std::vector<std::vector<double> > *mq, bool rows, size_t sHi = (size_t)-1, size_t sLo = 0,
                      const rxAdjPer *Q = NULL, int nRun = 0) {
        const int T = P.T, sN = Tb.s;
        rxMemAssign(adjointSweep, ssYb, T, 0.0); rxMemAssign(adjointSweep, ssAb, T, 0.0);
        rxMemAssign(adjointSweep, ssKb, (size_t)sN * T, 0.0);
        double *Yb = ssYb.data(), *ab = ssAb.data(), *K = ssKb.data();
        const bool input = mq != NULL && Q != NULL && nRun != 0 && jl.perLive(*Q);   // (an infusion that moves runs)
        for (size_t nn = std::min(R->nStep(), sHi); nn >= sLo + 1; --nn) {
          const size_t ns = nn - 1; const double h = R->h[ns];
          for (int c = 0; c < T; ++c) Yb[c] = nu[c];
          for (int i = 0; i < sN; ++i) {
            double *kb = K + (size_t)i * T; const double hb = h * Tb.b[i];
            for (int c = 0; c < T; ++c) kb[c] = hb * nu[c];
          }
          for (int i = sN - 1; i >= 0; --i) {
            const double *Js = Jt + (ns * sN + i) * strd, *kb = K + (size_t)i * T, *Ai = &Tb.A[i * sN];
            jtX(P, kb, Js, ab);
            if (mq != NULL) quadX(P, 1.0, kb, Js, *mq);
            if (input) jl.quadPer(*Q, nRun, nSet, [&](int k, int s) { return valZ(P, kb, k, s); });
            if (rows) { pr.setW(&R->a[(ns * sN + i) * (size_t)nBase]); pairQ(P, kb, 1.0, 0, pr.e1, 0, Js + nJ); }
            lsAdjAxpy(T, Yb, 1.0, ab);
            double *kj = K;
            for (int js = 0; js < i; ++js, kj += T) if (Ai[js] != 0.0) lsAdjAxpy(T, kj, h * Ai[js], ab);
          }
          for (int c = 0; c < T; ++c) nu[c] = Yb[c];
        }
      };
      // the recorded period of a steady state for its pair rows (addCmt, addAmt: an ss = 2 bolus's snapshot is the
      // regimen's state before its dose, which the record then adds: the period starts after it)
      auto ssPairBuild = [&](lsSsP &Q, const lsSsSnap &S, int addCmt, double addAmt) {
        Q.st = 2;
        if ((int)S.y.size() < nBase || prEvBad) return;
        const double *y0 = S.y.data();
        ssPper = (size_t)(sp.gate >= 0 ? sp.gate : sp.nComp) - nBx;   // the states every call evaluates
        Q.rec.ni = S.ni; Q.rec.ssT = S.t; Q.rec.ssIdx = S.idx;   // the ss solve's newind and clock
        if (S.kind == 2) {
          const lsSsScope _ni(ind, Q.rec, sp);
          sp.eval(S.t, y0);
          rxMemAssign(adjointSweep, Q.pc, sp.J(), sp.J() + ssPper);
          if (xk.invT(Q.pc.data(), Q.Mi)) Q.st = 1;
          return;
        }
        // the steady state's bolus (the last ss bolus at that time; an ss infusion has none)
        if (S.bolusIi > 0.0) for (int i = 0; i < ind->n_all_times; ++i) {
          const int ev = getEvid(ind, ind->ix[i]);
          if (isObs(ev) || !isDose(ev) || fabs(ind->timeThread[ind->ix[i]] - S.t) > 1e-8) continue;
          int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
          if (_wh0 != EVID0_SS && _wh0 != EVID0_SSINF) continue;
          if (_whI == 0 && _cmt >= 0 && _cmt < nBase) { Q.bCmt = _cmt; Q.bAmt = getDose(ind, ind->ix[i]); }
          else if (_whI != 0 && getDose(ind, ind->ix[i]) > 0) Q.bCmt = -1;
        }
        // A lagged regimen (alag() of the dosed compartment, as the first-order record): the snapshot is the periodic state
        // at the record's time, before the dose lands.  A bolus: flow lag, the dose, flow ii - lag (its pair term at the
        // dose, ssPairX); an infusion runs on [lag, lag + dur) of each period, and on [0, lag + dur - ii) from the earlier
        // dose when that passes ii.  An ss = 2 regimen and a bolus whose compartment is not found are not formed
        const bool lagged = S.lag >= 0.0;
        // (a lagged record sits at its landing time: the snapshot has its compartment and amount)
        if (lagged && S.bolusIi > 0.0) { Q.bCmt = S.dcmt >= 0 && S.dcmt < nBase ? S.dcmt : -1; Q.bAmt = S.amt; }
        if (lagged && (S.ss2 || (S.bolusIi > 0.0 && Q.bCmt < 0))) return;
        double iiI = 0.0, tS = 0.0; bool wrap = false;
        if (lagged && S.bolusIi <= 0.0) {
          iiI = S.dur + S.dur2;
          const double eps = 1e-12 * std::max(1.0, iiI);
          if ((S.rate2 == 0.0 && S.dur <= 0.0) || S.dur >= iiI - eps || S.lag >= iiI - eps || S.cmt < 0
              || S.cmt >= nBase) return;
          tS = S.lag + S.dur; wrap = tS > iiI - eps; if (wrap) tS -= iiI; if (tS < eps) tS = 0.0;
        }
        if (lagged && S.bolusIi > 0.0 && S.lag >= S.bolusIi) return;
        // the period from Y_ss: the flow over ii from the state after an ss bolus; an ss infusion's two phases
        {
          const int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
          int neq2[2]; neq2[0] = eff; neq2[1] = cSub;
          Q.tab = rksGetTableau(200);            // dop853 explicit tableau
          std::vector<double> y(y0, y0 + nBase), scr, irSave(ind->InfusionRate, ind->InfusionRate + nBase);
          rxMemResize(adjointSweep, y, eff, 0.0);
          if (S.ss2 && S.bolusIi > 0.0 && addCmt >= 0 && addCmt < nBase) y[addCmt] += addAmt;
          const lsSsScope _ni(ind, Q.rec, sp);
          std::fill(ind->InfusionRate, ind->InfusionRate + nBase, 0.0);
          if (lagged && S.bolusIi > 0.0) {
            Q.lag = S.lag;
            if (S.lag > 0.0) rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), 0.0, S.lag, &Q.rec, scr);
            Q.lagStep = Q.rec.nStep();
            y[Q.bCmt] += getAmt(ind, ind->id, Q.bCmt, Q.bAmt, S.lag, y.data());
            rxMemAssign(adjointSweep, Q.yLag, y.begin(), y.begin() + nBase);
            rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), S.lag, S.bolusIi, &Q.rec, scr);
          } else if (lagged) {
            const double eps = 1e-12 * std::max(1.0, iiI);
            // (time, rate change)
            std::pair<double, double> ch[2] = {std::make_pair(S.lag, S.rate - S.rate2),
                std::make_pair(tS, S.rate2 - S.rate)};
            if (ch[1].first < ch[0].first) std::swap(ch[0], ch[1]);
            // (rate2: the earlier infusions that run all through the period)
            double t = 0.0, cur = wrap ? S.rate : S.rate2;
            for (int e = 0; e < 3; ++e) {
              const double tE = e < 2 ? ch[e].first : iiI;
              if (tE > t + eps) { ind->InfusionRate[S.cmt] = cur; rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), t, tE, &Q.rec, scr); t = tE; }
              if (e < 2) cur += ch[e].second;
            }
          } else if (S.bolusIi > 0.0) rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), 0.0, S.bolusIi, &Q.rec, scr);
          else if (S.cmt >= 0 && S.cmt < nBase) {
            double t = 0.0;
            if (S.dur > 0.0) { ind->InfusionRate[S.cmt] = S.rate; rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), t, t + S.dur, &Q.rec, scr); t += S.dur; }
            if (S.dur2 > 0.0) { ind->InfusionRate[S.cmt] = S.rate2; rks_step_interval(ind, op, c_dydt, neq2, Q.tab, neqOde, nBase, y.data(), t, t + S.dur2, &Q.rec, scr); }
          }
          std::copy(irSave.begin(), irSave.end(), ind->InfusionRate);
          // a lagged period closes on the snapshot (the solve's periodic state): else the record is not the solve's map (as
          // for a bioavailability that reads a direction, whose regimen also doses the tangents' copies: not replayed here,
          // nlmixr2/rxode2#2193)
          if (lagged) {
            double dmax = 0.0, sc = 1e-300;
            for (int j = 0; j < nBase; ++j) { dmax = std::max(dmax, fabs(y[j] - y0[j])); sc = std::max(sc, fabs(y0[j])); }
            if (dmax > 1e-6 * sc) return;
          }
        }
        const size_t N = Q.rec.nStep();
        const int s = Q.tab.s;
        if (N == 0 || s <= 0 || Q.rec.composite || Q.tab.rosenbrock || Q.tab.implicitRK || Q.rec.a.size() < N * s * (size_t)nBase) return;
        rxMemResize(adjointSweep, Q.pc, N * s * ssPper);
        {
          const lsSsScope _ni(ind, Q.rec, sp);
          for (size_t q = 0; q < N; ++q) for (int i = 0; i < s; ++i) {
            sp.eval(rksStageT(Q.tab, ind, Q.rec.t0[q], Q.tab.c[i], Q.rec.h[q]), &Q.rec.a[(q * s + i) * (size_t)nBase]);
            std::copy(sp.J(), sp.J() + ssPper, Q.pc.begin() + (q * s + i) * ssPper);
          }
        }
        if (Q.bCmt >= 0 && pr.eM[2] > pr.eM[1]) {   // a lag time that reads a direction moves the period's dose: not formed
          lsJet L; std::vector<double> keep = sp.out;
          { const lsSsScope _ni(ind, Q.rec, sp); sp.eval(S.t, y0, true); }
          const bool mv = jetRead(1, Q.bCmt, sp.H2(), L) && !jetFlat(L);
          sp.out = keep;
          if (mv) return;
        }
        // (I - M)^-T of the model states: column a of M' from the unit vector a
        XPlan U; U.m = n; U.nLev = 1; U.T = n * n;
        std::vector<double> e((size_t)n * n, 0.0);
        for (int a = 0; a < n; ++a) e[(size_t)a * n + a] = 1.0;
        perT(U, &Q.rec, Q.tab, Q.pc.data(), ssPper, e.data(), NULL, false);
        double *mm = xk.M.data();
        for (int i = 0; i < n; ++i) for (int a = 0; a < n; ++a) mm[(size_t)i * n + a] = (i == a ? 1.0 : 0.0) - e[(size_t)a * n + i];
        rxMemAssign(adjointSweep, Q.Mi, (size_t)n * n, 0.0);
        if (lsAdjInv(mm, Q.Mi.data(), n)) Q.st = 1;
      };
      // the sets' pair rows of the steady state established at time t (ss2: of the regimen an ss = 2 dose added there)
      std::vector<double> ssZ, ssR;
      // z = (I - M')^-1 V over the vectors' levels (Mi: of the model states, by columns)
      // back(v): v := M' v, all of the interval
      auto ssLevX = [&](const XPlan &P, const double *Mi, const double *V, double *z, auto back) {
        for (int L = 0; L < P.nLev; ++L) {
          // what the solved levels feed this one
          if (L > 0) {
            rxMemAssign(adjointSweep, ssR, z, z + P.T);
            back(ssR.data());
          }
          for (int a = P.lvOff[L]; a < P.lvOff[L + 1]; ++a) for (int i = 0; i < n; ++i) {
            double x = 0.0;
            for (int j = 0; j < n; ++j) {
              x += Mi[(size_t)j * n + i] * (V[(size_t)a * n + j] + (L > 0 ? ssR[(size_t)a * n + j] : 0.0));
            }
            z[(size_t)a * n + i] = P.maskOn ? x * P.mask[(size_t)a * n + i] : x;
          }
        }
      };
      auto ssPairX = [&](const XPlan &P, const double *V, double t, bool ss2, int addCmt, double addAmt, int rec = -1) {
        const int q = lsSsSnapAt(t, ss2, rec);
        if (q < 0) { prBad = true; return; }
        lsSsP &Q = ssPs[q]; const lsSsSnap &S = _lsSsAll[q];
        if (Q.st == 0) { const std::vector<double> keep = sp.out; ssPairBuild(Q, S, addCmt, addAmt); sp.out = keep; }
        if (Q.st != 1) { prBad = true; return; }
        const int T = P.T;
        rxMemAssign(adjointSweep, ssZ, T, 0.0);
        double *z = ssZ.data();
        if (S.kind == 2) {
          solveX(P, Q.Mi.data(), -1.0, Q.pc.data(), V, z);
          pr.setW(S.y.data()); pairQ(P, z, -1.0, 0, pr.e1, 0, Q.pc.data() + nJ);
          return;
        }
        ssLevX(P, Q.Mi.data(), V, z, [&](double *v) {
          perT(P, &Q.rec, Q.tab, Q.pc.data(), ssPper, v, NULL, false); });
        // the period's own dose is part of Phi: its bioavailability's term with zeta (on the ss solve's clock); a lagged
        // dose's, with the costate where it lands
        if (Q.lag >= 0.0) {
          perT(P, &Q.rec, Q.tab, Q.pc.data(), ssPper, z, NULL, true, (size_t)-1, Q.lagStep);
          { const lsSsScope _ni(ind, Q.rec, sp); lsAdjEv E{0, Q.bCmt, 1.0, Q.bAmt, 0.0, S.ni};
              doseX(P, z, E, S.t + Q.lag, Q.yLag.data()); }
          perT(P, &Q.rec, Q.tab, Q.pc.data(), ssPper, z, NULL, true, Q.lagStep, 0);
          return;
        }
        if (Q.bCmt >= 0) { const lsSsScope _ni(ind, Q.rec, sp); lsAdjEv E{0, Q.bCmt, 1.0, Q.bAmt, 0.0, S.ni};
            doseX(P, z, E, S.t, S.y.data()); }
        perT(P, &Q.rec, Q.tab, Q.pc.data(), ssPper, z, NULL, true);
      };
      // The interval of R on the costates nu, transposed: its entries by the rule of the solve's records (eng, with the
      // states of the interval) and the steps between them.  mq: the parameter sums (NULL: not wanted)
      std::vector<std::vector<double> > ssNone, *ssMq = NULL;
      const XPlan *evP = NULL; double *evV = NULL;
      const lsSsRecord *ssR1 = NULL; const rxAdjPerRec::Ev *ssE = NULL;
      lsAdjEng engP;
      auto ssEntry = [&](const XPlan &P, const lsSsRecord &R, const rxAdjPerRec::Ev &E, int i, double *nu,
                         std::vector<std::vector<double> > *mq) {
        if (mq == NULL) rxMemAssign(adjointSweep, ssNone, nSet, std::vector<double>(np, 0.0));
        ssMq = mq != NULL ? mq : &ssNone; ssR1 = &R; ssE = &E; evP = &P; evV = nu;
        std::vector<double> y(E.z);
        jl.reverse(engP, i, E.t, y);
      };
      auto ssBack = [&](const XPlan &P, const lsSsRecord &R, double *nu, std::vector<std::vector<double> > *mq) {
        const rxAdjPer &Q = R.per;
        R.back([&](size_t hi, size_t lo, int nRun) {
          perT(P, &R.rec, R.ic.Tss, R.xssP.data(), (size_t)nJ, nu, mq, false, hi, lo, &Q, nRun);
        }, [&](const rxAdjPerRec::Ev &E, int i) { ssEntry(P, R, E, i, nu, mq); });
      };
      // the sums of the infusion of R from zero, and the term of its lag on the costates nu
      auto ssOpen = [&](const XPlan &P, const lsSsRecord &R, double *nu) {
        jl.perClear(R.per, nSet);
        if (R.per.sh >= 0 && !R.sh.y.empty()) ssEntry(P, R, R.sh, R.per.sh, nu, &muS);
      };
      // the sums of that infusion so far into muS, and from zero again
      auto ssClose = [&](const lsSsRecord &R) {
        for (int k = 0; k < nSet; ++k) jl.perClose(R.per, k, muS[k].data());
        jl.perClear(R.per, nSet);
      };
      // a seed on a state without a steady state (an accumulator)
      auto ssNoSs = [&](const XPlan &P, const double *V, const std::vector<char> &no) {
        bool any = false;
        for (int k = 0; k < nSet; ++k) for (int c = 0; c < nBx; ++c)
          if (no[c] && valZ(P, V, k, c) != 0.0) { std::fill(muS[k].begin(), muS[k].end(), R_NaN); any = true; }
        return any;
      };
      // whether the Newton step inv' res to the steady state is small (inv: the inverse transpose by columns, on the
      // model states)
      auto ssNearBy = [&](const lsSsRecord &R, const double *inv, const std::vector<double> &res) {
        std::vector<double> Y(nBase, 0.0), d(nBase, 0.0);
        for (int j = 0; j < n; ++j) if (!R.rest[j]) {
          const int c = xk.st[j];
          Y[c] = R.snap->y0[c];
          for (int i = 0; i < n; ++i) d[c] += inv[(size_t)j * n + i] * res[i];
        }
        return rk4sSsNear(op, Y.data(), d.data(), nBase);
      };
      auto ssContNear = [&](lsSsRecord &R) {
        const lsSsSnap &S = *R.snap;
        if (R.nearSs != 0 || S.cmt < 0 || S.cmt >= nBase) return R.nearSs >= 0;
        const std::vector<double> &Y0 = R.y0.empty() ? S.y0 : R.y0;
        std::vector<double> y(Y0.begin(), Y0.begin() + nBase), f(eff, 0.0), f2(eff, 0.0), res(n, 0.0);
        rxMemResize(adjointSweep, y, eff, 0.0);
        int neq2[2] = {eff, cSub};
        {
          rk4sSsPathScope sc(ind, eff);
          rk4s_rec at; at.ni = S.ni; at.ssT = S.t; at.ssIdx = S.idx;
          const lsSsScope _ni(ind, at, sp);
          c_dydt(neq2, 0.0, y.data(), f.data());
          c_dydt(neq2, rk4sSsOther(R.per.ii), y.data(), f2.data());
        }
        for (int i = 0; i < n; ++i) if (!R.rest[i]) res[i] = f2[xk.st[i]] - f[xk.st[i]];
        const bool still = ssNearBy(R, R.MiS.data(), res);   // (at that time too)
        f[S.cmt] += S.search.rate;
        for (int i = 0; i < n; ++i) if (!R.rest[i]) res[i] = f[xk.st[i]];
        R.nearSs = still && (S.search.byTol || ssNearBy(R, R.MiS.data(), res)) ? 1 : -1;
        return R.nearSs > 0;
      };
      // The sum over the period at Y_ss does not end: (I - M)^-1 when that exists (rk4sSsIc::exactRows)
      auto ssDirectInit = [&](lsSsRecord &R) {
        const lsSsSnap &S = *R.snap;
        XPlan U; U.m = n; U.nLev = 1; U.T = n * n;
        std::vector<double> e((size_t)n * n, 0.0), B((size_t)n * n);
        for (int a = 0; a < n; ++a) e[(size_t)a * n + a] = 1.0;
        perT(U, &R.rec, R.ic.Tss, R.xssP.data(), (size_t)nJ, e.data(), NULL, false);
        for (int a = 0; a < n * n; ++a) B[a] = (a % (n + 1) == 0 ? 1.0 : 0.0) - e[a];
        R.unread = rk4sSsUnread(B.data(), n);
        R.rest = rk4sSsRest(B.data(), n, R.unread);
        if (std::find(R.rest.begin(), R.rest.end(), 0) == R.rest.end()) return 2;
        double *mm = xk.M.data();
        for (int a = 0; a < n; ++a) for (int i = 0; i < n; ++i) mm[(size_t)i * n + a] = B[(size_t)a * n + i];
        rxMemAssign(adjointSweep, R.Mx, (size_t)n * n, 0.0);
        if (!lsAdjInv(mm, R.Mx.data(), n)) return 2;
        // the Newton step to the steady state
        std::vector<double> D(nBase, 0.0), res(n, 0.0);
        R.doseEnd(D);
        for (int i = 0; i < n; ++i) if (!R.rest[i]) res[i] = R.yEnd[xk.st[i]] + D[xk.st[i]] - R.y0[xk.st[i]];
        if (S.search.byTol || rk4sSsSteady(op, S.search, B.data(), n, ssNearBy(R, R.Mx.data(), res))) return 1;
        return S.search.n > 0 || rk4sSsAny(R.rest) ? 2 : -1;
      };
      auto ssDirect = [&](const XPlan &P, const double *V, lsSsRecord &R, double *nu) {
        std::vector<double> z(P.T, 0.0), v0(V, V + P.T);
        ssOpen(P, R, v0.data());
        ssLevX(P, R.Mx.data(), v0.data(), z.data(), [&](double *v) { ssBack(P, R, v, NULL); });
        jl.perClear(R.per, nSet);
        std::copy(z.begin(), z.end(), nu);
        ssBack(P, R, nu, &muS);
        std::fill(nu, nu + P.T, 0.0);
      };
      // the periods of the search (R.way), and their records while they take less than 64 MB
      auto ssWay = [&](lsSsRecord &R, auto record) -> bool {
        const lsSsSnap &S = *R.snap;
        if ((int)S.search.start.size() < nBase || (int)S.y0.size() < nBase) return false;
        // at the window's start another record before the dose makes the state before it not the initial one
        if (ssAtStart && S.t == LSg[0].t0 && rk4sSsAny(S.search.current))
          for (size_t e = 1; e < LSg[0].ev.size(); ++e)
            if (LSg[0].ev[e].type == 8 || LSg[0].ev[e].type == 9) return false;
        rxMemAssign(adjointSweep, R.unB, nBase, 0);
        for (int c = 0; c < nBx; ++c) R.unB[c] = R.unread[xk.posOf[c]];
        double rate = 0.0;
        std::vector<double> D(nBase, 0.0);
        if (S.reg.kind == 2) {
          for (const En &e : xk.fx) if (e.i == e.j) rate = std::max(rate, fabs(R.xssJ[e.k]));
        } else R.doseEnd(D);
        size_t used = 0;
        bool keep = true;
        auto next = [&](std::vector<double> &y, double len) {
          const std::shared_ptr<lsSsRecord> W = record(y, len);
          if (!W) return false;
          rxMemAssign(adjointSweep, y, W->yEnd.begin(), W->yEnd.begin() + nBase);
          used += W->bytes();
          keep = keep && used < ((size_t)64 << 20);
          if (keep) R.W.push_back(W); else R.W.clear();
          return true;
        };
        if ((S.reg.kind == 2) != (rate > 0.0)) return false;
        adjSsSearch from = S.search;
        R.head.reset();
        rxAdjPer H;
        if (R.per.head(H)) {
          R.head = record(from.start, 0.0, &H);
          if (!R.head) return false;
          from.start = R.head->yEnd;
        }
        auto reset = [&]() { R.W.clear(); used = 0; keep = true; return true; };
        return R.way.follow(op, from, D.data(), nBase, rate, R.unB, R.y0.empty() ? S.y0 : R.y0, next, reset);
      };
      // What was left out after R.way, transposed: the stretch rem, then the skip periods, on nu and the sums muS
      // together (rk4sSsLeft)
      auto ssPathLeft = [&](const XPlan &P, lsSsRecord &R, double *nu, auto record, auto back) -> bool {
        const rk4sSsPath &way = R.way;
        const std::vector<double> at(way.end.begin(), way.end.begin() + nBase);
        std::shared_ptr<lsSsRecord> W;
        if (way.rem > 0.0) {
          W = record(at, way.rem);
          if (!W) return false;
          back(*W, nu);
          ssClose(R);
        }
        if (way.skip <= 0) return true;
        W = record(at, way.skipLen);
        if (!W) return false;
        rk4sSsLeft rest;
        std::vector<double> z(P.T + muS.size() * (size_t)np);
        for (long long i = 1; i <= way.skip; ++i) {
          back(*W, nu);
          ssClose(R);
          std::copy(nu, nu + P.T, z.begin());
          for (size_t k = 0; k < muS.size(); ++k) std::copy(muS[k].begin(), muS[k].end(), z.begin() + P.T + k * np);
          if (!rest.jump(z, P.T, nBase, way.skip - i)) continue;
          std::copy(z.begin(), z.begin() + P.T, nu);
          for (size_t k = 0; k < muS.size(); ++k)
            std::copy(z.begin() + P.T + k * np, z.begin() + P.T + (k + 1) * np, muS[k].begin());
          break;
        }
        return true;
      };
      // ... else over the periods of the search from its own start (rk4sSsIc::pathS); nu: the costate at the start.
      // back(W, nu): the transpose of the period in W, with the terms it adds (here the first derivatives; another
      // `back`
      // can add the pair rows)
      auto ssPathRun = [&](const XPlan &P, const double *V, lsSsRecord &R, double *nu, auto back) -> bool {
        const lsSsSnap &S = *R.snap;
        const bool cont = S.reg.kind == 2;
        lsSsRegLoad(S.reg); _lsSsT = S.t; _lsSsIdx = S.idx; _lsSsNi = S.ni; _lsSsIs2 = S.ss2;
        if (cont) {
          _lsSsKind = 1;
        }
        const SsStand stand(ind, sp, ssStand, ssFx, ssFp, nBase, np);
        // the period from y (H: that stretch before the first one)
        auto record = [&](const std::vector<double> &y, double len, const rxAdjPer *H = NULL) {
          std::shared_ptr<lsSsRecord> W(new lsSsRecord);
          W->path = true;
          W->per = H != NULL ? *H : R.per;
          if (cont) {
            W->per.ii = len; W->per.kind = rxTanFixRate; W->per.c = S.cmt; W->per.rate = S.search.rate; W->per.n0 = 1;
          }
          if (!buildSsRecord(*W, y.data()) || !W->mono || (int)W->yEnd.size() < nBase) W.reset();
          return W;
        };
        if (R.way.y.empty() && !ssWay(R, record)) return false;
        std::vector<char> no(nBx);
        for (int c = 0; c < nBx; ++c) no[c] = R.unB[c] && !R.way.ends(c, R.y0.empty() ? S.y0[c] : R.y0[c]);
        if (ssNoSs(P, V, no)) rk4sSsPathWarn(ind);
        std::copy(V, V + P.T, nu);
        ssOpen(P, R, nu);
        const size_t N = R.way.y.size();
        std::shared_ptr<lsSsRecord> first;
        if (R.way.left() && !ssPathLeft(P, R, nu, record, back)) return false;
        for (size_t q = N; q-- > 0;) {
          const std::shared_ptr<lsSsRecord> W = R.W.empty() ? record(R.way.y[q], R.way.len[q]) : R.W[q];
          if (!W) return false;
          back(*W, nu);
          first = W;
        }
        if (R.head) back(*R.head, nu);
        // (the start still holds the dose)
        if (first) first->held(S.search.current, [&](const rxAdjPerRec::Ev &E, int i) {
          ssEntry(P, *first, E, i, nu, &muS); });
        return true;
      };
      // f() with the solve's own things put back: the companion's values, the lhs, the regimen handoff and the rates
      // are
      // the sweep's again afterwards; false: f() or a step in it failed
      auto ssFrame = [&](auto f) -> bool {
        const std::vector<double> outKeep = sp.out, lhsKeep(lhs, lhs + (virt ? lhsV.size() : (size_t)op->nlhs));
        lsSsReg reg; lsSsRegSave(reg);
        const double t0 = _lsSsT; const int i0 = _lsSsIdx, n0 = _lsSsNi, s0 = _lsSsIs2;
        bool ok;
        { rk4sSsPathScope sc(ind, eff); ok = f() && sc.ok(); }
        lsSsRegLoad(reg); _lsSsT = t0; _lsSsIdx = i0; _lsSsNi = n0; _lsSsIs2 = s0;
        std::copy(lhsKeep.begin(), lhsKeep.end(), lhs); sp.out = outKeep;
        return ok;
      };
      auto ssPath = [&](const XPlan &P, const double *V, lsSsRecord &R, double *nu) {
        rxMemAssign(adjointSweep, muS, muK.size(), std::vector<double>(np, 0.0));
        bool ok = false;
        const bool told = R.st < 0;
        // (the search of a constant infusion that a duration moves has no entries)
        if (R.snap != NULL && !told && !(R.snap->reg.kind == 2 && jl.flatMoves(R.per))) {
          auto back = [&](const lsSsRecord &W, double *z) { ssBack(P, W, z, &muS); };
          ok = ssFrame([&]() { return ssPathRun(P, V, R, nu, back); });
        }
        if (ok) return;
        if (!told || !R.told) rk4sSsPathWarn(ind);
        R.st = -1; R.told = true;
        std::fill(nu, nu + P.T, 0.0);
        for (std::vector<double> &m : muS) std::fill(m.begin(), m.end(), R_NaN);
      };
      // direct(V) on the states that have a row from the inverse; the costates on the others (R.rest) go back over the
      // search's periods.  nu: the costate at the start of the search
      auto ssMix = [&](const XPlan &P, const double *V, lsSsRecord &R, double *nu, auto direct) {
        std::vector<double> Vd(V, V + P.T), Vr(P.T, 0.0);
        bool any = false;
        for (size_t q = 0; q < P.aOf.size(); ++q) for (int i = 0; P.aOf[q] >= 0 && i < n; ++i) {
          const size_t at = (size_t)P.aOf[q] * n + i;
          if (R.rest[i] && Vd[at] != 0.0) { Vr[at] = Vd[at]; Vd[at] = 0.0; any = true; }
        }
        std::vector<double> back;
        if (any) {
          ssPath(P, Vr.data(), R, nu);
          ssClose(R);
          rxMemAssign(adjointSweep, back, nu, nu + P.T);
        }
        std::fill(nu, nu + P.T, 0.0);
        direct(Vd.data());
        if (any) std::copy(back.begin(), back.end(), nu);
      };
      // The costate at the start of the search goes to the initial conditions; into `before` for the states that start
      // from their value before the dose (NULL: the window's start, where that is the initial one)
      auto ssBefore = [&](const XPlan &P, const lsSsRecord &R, double *nu, double *before) {
        std::fill(before, before + P.T, 0.0);
        if (R.snap == NULL || (int)R.snap->search.current.size() < nBase) return;
        const std::vector<char> &cur = R.snap->search.current;
        for (size_t q = 0; q < P.aOf.size(); ++q) for (int i = 0; P.aOf[q] >= 0 && i < n; ++i) {
          const int c = xk.st[(q % nBk) * n + i]; const size_t at = (size_t)P.aOf[q] * n + i;
          if (c >= 0 && cur[c] && nu[at] != 0.0) { before[at] = nu[at]; nu[at] = 0.0; }
        }
      };
      auto ssIcX = [&](const XPlan &P, const double *V0, bool rows, double tSs, bool is2, double *before = NULL,
                       int rec = -1, lsSsRecord *R0 = NULL) {
        const int T = P.T;
        lsSsRecord &R = R0 != NULL ? *R0 : lsSsRecs[lsSsRecAt(snapRec, is2, tSs, rec)];
        if (R0 != NULL && prOn) prBad = true;   // (the pair rows know the last ss dose of a time only)
        else if (rows && prOn) ssPairX(P, V0, tSs, false, -1, 0.0);
        const std::vector<double> V(V0, V0 + T);   // (before can be V0)
        rxMemAssign(adjointSweep, ssNu, T, 0.0);
        rxMemAssign(adjointSweep, muS, muK.size(), std::vector<double>(np, 0.0));
        jl.perClear(R.per, nSet);
        double *nu = ssNu.data();
        if (R0 != NULL && !R.cont && !R.mono && (R.snap == NULL || R.snap->reg.kind != 2)) ssPath(P, V.data(), R, nu);
        else if (R.cont && (R.snap == NULL || ssContNear(R))) {
          ssMix(P, V.data(), R, nu, [&](const double *Vd) {
            rxMemAssign(adjointSweep, ssW, T, 0.0);
            std::vector<double> v(Vd, Vd + T);
            ssOpen(P, R, v.data());
            solveX(P, R.MiS.data(), -1.0, R.xssJ.data(), v.data(), ssW.data());
            // (the rest states have no row here)
            for (size_t q = 0; q < P.aOf.size(); ++q) for (int i = 0; P.aOf[q] >= 0 && i < n; ++i)
              if (R.rest[i]) ssW[(size_t)P.aOf[q] * n + i] = 0.0;
            quadX(P, -1.0, ssW.data(), R.xssJ.data(), muS);
            jl.quadPer(R.per, -1.0, nSet, [&](int k, int s) { return valZ(P, ssW.data(), k, s); });
          });
        } else if (R.mono) {
          std::copy(V.begin(), V.end(), nu);
          ssOpen(P, R, nu);
          rk4sSsSettle settle;
          // (the sum over the period holds at the fixed point only; once the other way is found, only that)
          int st = R.snap == NULL || R.snap->search.met ? 0 : -1;
          for (int git = 0; git < R.ic.maxGeo && st == 0 && R.st <= 0; ++git) {
            ssBack(P, R, nu, &muS);
            st = settle.next(nu, T);
          }
          if (st > 0) std::fill(nu, nu + T, 0.0);
          else {
            rxMemAssign(adjointSweep, muS, muK.size(), std::vector<double>(np, 0.0));
            if (R.snap != NULL && R.st == 0) R.st = ssDirectInit(R);
            if (R.snap != NULL && R.st == 1)
              ssMix(P, V.data(), R, nu, [&](const double *Vd) { ssDirect(P, Vd, R, nu); });
            else ssPath(P, V.data(), R, nu);
          }
        } else if (R.snap != NULL && R.snap->reg.kind == 2) ssPath(P, V.data(), R, nu);   // (singular, or not reached)
        if (before != NULL) ssBefore(P, R, nu, before);
        for (int k = 0; k < nSet; ++k) jl.perClose(R.per, k, muS[k].data());
        const std::vector<double> *own = R.snap == NULL || R.snap->search.dx0.empty() ? NULL : &R.snap->search.dx0;
        for (int k = 0; own == NULL && k < nSet; ++k)
          for (const XD &d : dx0S) if (d.r == 0) muS[k][d.p] += d.v * valZ(P, nu, k, d.c);
        for (size_t q = 0; own != NULL && q < own->size(); ++q) if ((*own)[q] != 0.0)
          for (int k = 0; k < nSet; ++k) muS[k][q % np] += (*own)[q] * valZ(P, nu, k, (int)(q / np));
        for (size_t k = 0; k < muK.size(); ++k) for (int p = 0; p < np; ++p) muK[k][p] += muS[k][p];
      };
      // The events at one time, last first, on the vectors V (a segment's start, or an observation at an event time): a dose's explicit-parameter terms
      // with the costate of its post-dose state, a jump's dPhi/dy^T.  inner: not the window start (a reset or
      // steady-state dose there replaces the state: its term is added and the costate ends, returns false)
      std::vector<char> evMk;
      // c and the recorded tangents of it: the states a replace, multiply or compartment-off record on c acts on
      auto inMap = [&](int c, int v) { 
        if (v == c || (c < tanL.ns && tanL.of(v) == c)) return true;
        return (!lsFam.empty() && std::find(lsFam[c].begin(), lsFam[c].end(), v) != lsFam[c].end());
      };
      auto mapX = [&](const XPlan &P, double *V, int c, double f) {
        if (c >= nBx) return;
        rxMemAssign(adjointSweep, evMk, P.m, 0);
        for (int k = 0; k < nSet; ++k) for (int b = 0; b < nBk; ++b) {
          const int a = P.aOf[(size_t)k * nBk + b];
          if (a < 0 || evMk[a]) continue;
          for (int i = 0; i < n; ++i) if (xk.st[(size_t)b * n + i] >= 0 && inMap(c, xk.st[(size_t)b * n + i])) { V[(size_t)a * n + i] *= f; evMk[a] = 1; }
        }
      };
      // a lag time that reads a direction, on the vectors: every set's pair row (with rows), then the model states'
      // vector through nu- = nu+ + (f_x(x-) - f_x(x+))' omega.  false: the term cannot be formed
      std::vector<double> lgOm(nBx, 0.0), lgD(nBx, 0.0), lgW, lgV;
      auto lagX = [&](const XPlan &P, double *V, const lsAdjEv &E, double t, const double *y, const double *irate, int nEv) -> bool {
        const int rc = lagPrep(E, t, y, irate, nEv);
        if (rc <= 0) return rc == 0;
        if (!fMove(E, t, y, lgO[1].data() + nBx + nJ)) return false;
        if (nEv <= 1) {   // (an infusion start or stop that moves at the same time: two moving times at once, not formed)
          const int sg = segAt(t);
          for (const lsInfEv &W : infEv) if (W.seg == sg && !jetFlat(W.tau)) return false;
        }
        // (the parameters' own terms of the jump need the mixed derivatives of the lag and the amount, which the companion
        // does not return: no first-order rows on a layout with parameters, not wrong ones)
        if (np > 0) spBad = true;
        const int c = E.cmt, nh = pr.nVar - pr.nB, nrw = nh + 3;
        const std::vector<int> &par = rk4sAdj().pairPar;
        const double *JM = lgO[0].data() + nBx, *JP = lgO[1].data() + nBx, *HP = JP + nJ, *HL = lgRecOn ? lgRec.data() + nBx + nJ : HP;
        rxMemAssign(adjointSweep, lgV, V, V + P.T); rxMemAssign(adjointSweep, evMk, P.m, 0);
        for (int k = 0; k < nSet; ++k) {
          std::fill(lgOm.begin(), lgOm.end(), 0.0); std::fill(lgD.begin(), lgD.end(), 0.0); rxMemAssign(adjointSweep, lgW, nrw, 0.0);
          for (const lsTan &x : lgT) {
            const double w = valZ(P, V, k, x.m);
            if (w == 0.0) continue;
            lgOm[x.v] += lgTd[x.l] * w;
            lgW[1 + par[x.l]] += w * (lgF[0][x.v] - lgF[1][x.v]);
          }
          for (int i = 0; i < nBx; ++i) if (lgOm[i] != 0.0) for (int e = sp.rowPtr[i]; e < sp.rowPtr[i + 1]; ++e)
            if (sp.rw[e].a < nBx) lgD[sp.rw[e].a] += (JM[sp.rw[e].k] - JP[sp.rw[e].k]) * lgOm[i];
          if (prOn) {
            double *row = prK[k];
            // tau_ab (nu-' F- - nu+' F+) and the third-order lag terms: one contraction of the lag rows
            double sF = 0.0;
            eachZ(P, V, k, [&](int v, double w) { sF += w * (lgF[0][v] - lgF[1][v]); });
            for (int v = 0; v < nBx; ++v) sF += lgD[v] * lgF[0][v];
            lgW[0] = sF;
            pr.quad(row, 1.0, [&](int j) { return j / nrw == c ? lgW[j % nrw] : 0.0; }, pr.eF1, pr.eL1, RXADJ_MROW + RXADJ_MSTEP, HL);
            if (pr.eF1 > pr.eF0 && E.amt != 0.0) {   // - (omega' f_x(x+) e_c) b_ab: the bioavailability's second derivatives (b = amt F e_c)
              double oj = 0.0;
              for (const std::pair<int, int> &q : lsCol(c)) oj += JP[q.first] * lgOm[q.second];
              pr.quad(row, -oj * E.amt, [&](int j) { return j == c * nrw ? 1.0 : 0.0; }, pr.eF0, pr.eF1, RXADJ_MROW, HP);
            }
            for (int s = 0; s < 2; ++s) {   // omega' (D2f-[dZ-_a, dZ-_b] - D2f+[dZ+_a, dZ+_b])
              for (int d = 0; d < pr.nDir; ++d) std::copy(lgZ[s].begin() + (size_t)d * nBx, lgZ[s].begin() + (size_t)(d + 1) * nBx, pr.W.begin() + (size_t)d * pr.nVar);
              pr.quad(row, s == 0 ? 1.0 : -1.0, [&](int i) { return lgOm[i]; }, 0, pr.e1, 0, lgO[s].data() + nBx + nJ);
            }
            pairG(P, V, lgG, k);
            for (int v = 0; v < nBx; ++v) if (lgD[v] != 0.0) for (int q = 0; q < pr.npr; ++q) row[q] += lgD[v] * lgGM[(size_t)v * pr.npr + q];
          }
          for (int b = 0; b < nBk; ++b) {
            const int a = P.aOf[(size_t)k * nBk + b];
            if (a < 0 || evMk[a]) continue;
            bool any = false;
            for (int i = 0; i < n; ++i) { const int v = xk.st[(size_t)b * n + i]; if (v >= 0 && lgD[v] != 0.0) { lgV[(size_t)a * n + i] += lgD[v]; any = true; } }
            if (any) evMk[a] = 1;
          }
        }
        std::copy(lgV.begin(), lgV.end(), V);
        return true;
      };
      // A dose at a segment's start (a bolus, a phantom dose, an infusion's start) also sets the dose history (tlast, podo,
      // ...) the right-hand side reads, at a time that moves with its lag.  The jump of the right-hand side at it is then
      // f(y-, history before) - f(y+, history after).  hEv: the history along the events of one time, last first (empty: the
      // model reads none); histBefore: evs[e] taken out of it (the first dose into a compartment at that time set it)
      std::vector<double> hEv, hBef;
      auto histBefore = [&](const std::vector<lsAdjEv> &evs, size_t e, int seg) {
        hBef = hEv;
        if (hEv.empty()) return;
        bool first = true;
        for (size_t m = 0; m < e; ++m) {
          if (evs[m].type != 0 && evs[m].type != 21 && evs[m].type != 22) continue;
          if (evs[m].cmt == evs[e].cmt) return;
          first = false;
        }
        const double *b = LSg[seg - 1].doseS.data(); const int nc = lsEnv.nc, c = evs[e].cmt;
        if (first) std::copy(b, b + hBef.size(), hBef.begin());
        else if (c >= 0 && c < nc) for (int k = 0; k < 3; ++k) hBef[4 + k * nc + c] = b[4 + k * nc + c];
        hBef[3] -= (double)(!first);   // (the first dose into its compartment here: counted in dosenum)
      };
      // the first-order terms of one bolus: the modeled F (mu += amt dF/dp nu_c) and lag (mu += (nu' (f- - f+) + d(F amt)/dt nu_c) dlag/dp)
      auto bolusF = [&](const XPlan &P, const double *V, const lsAdjEv &E, const double *dFb) {
        if (op->adjDfOff < 0) return;
        const double *dF = (E.ni == 1 && dFb != NULL) ? dFb : &lhs[op->adjDfOff];
        addC(P, V, E.cmt, dF, E.amt, muK);
      };
      std::vector<double> yEv, dfEv;   // the state along the events of one time, last first; a bolus's rate jump
      auto bolusL = [&](const XPlan &P, double *V, const std::vector<lsAdjEv> &evs, size_t e, double tBack,
                        const double *yBack, int sgi) {
        // yEv, hEv: the state and history after evs[e] in, before it out
        const lsAdjEv &E = evs[e];
        histBefore(evs, e, sgi);
        const double *dlag = lagDual(E);
        bool mv = false;
        for (int p = 0; p < np; ++p) mv = mv || dlag[(size_t)E.cmt * np + p] != 0.0;
        if (!mv) { preState(E, yEv); hEv = hBef; return; }
        bolusJump(sgi, E, tBack, yEv, dfEv, hBef.empty() ? NULL : hBef.data(), hEv.empty() ? NULL : hEv.data());
        hEv = hBef;
        aJ.clear();
        for (int i = 0; i < nBx; ++i) if (dfEv[i] != 0.0) aJ.push_back({i, dfEv[i]});
        addQ(P, V, aJ, dlag + (size_t)E.cmt * np, 1.0, muK);
        addC(P, V, E.cmt, dlag, E.amtFt, muK);
      };
      // the lag term of a replace / multiply whose landing time a modeled alag() moves:
      // mu += (nu' (g'(x-) f(x-) - f(x+)) + d(F amt)/dt nu_c (times x-_c for a multiply)) dlag/dp; yEv: x+ in, x- out
      auto replMultL = [&](const XPlan &P, const double *V, const lsAdjEv &E, double tBack, const double *yBack,
                           int sgi) -> bool {
        if (op->adjDlagOff < 0) { preState(E, yEv); return false; }
        const double *dlag = lagDual(E);
        bool mv = false;
        for (int p = 0; p < np; ++p) mv = mv || dlag[(size_t)E.cmt * np + p] != 0.0;
        if (!mv) { preState(E, yEv); return false; }
        const double *h = hEv.empty() ? NULL : hEv.data();
        bolusJump(sgi, E, tBack, yEv, dfEv, h, h);
        aJ.clear();
        for (int i = 0; i < nBx; ++i) if (dfEv[i] != 0.0) aJ.push_back({i, dfEv[i]});
        addQ(P, V, aJ, dlag + (size_t)E.cmt * np, 1.0, muK);
        addC(P, V, E.cmt, dlag, (E.type == 6 ? yEv[E.cmt] : 1.0) * E.amtFt, muK);
        return true;
      };
      // the lag term of a classic ss record that a modeled alag() moves as a whole: mu += (nu-' f(x-) - nu' f(x+))
      // dlag/dp
      // with nu, nu- the costates after and before the dose: here the part with nu; ssLagB adds the other one.  yEv:
      // x+ in,
      // x- out.  Its second-order moving-time terms are not formed: the pair rows are NA when the lag reads a direction.
      std::vector<double> ssFm, ssDl;
      auto ssLagB = [&](const XPlan &P, const double *V) {
        if (ssDl.empty()) return;
        aJ.clear();
        for (int i = 0; i < nBx; ++i) if (ssFm[i] != 0.0) aJ.push_back({i, ssFm[i]});
        addQ(P, V, aJ, ssDl.data(), 1.0, muK);
      };
      auto ssLagL = [&](const XPlan &P, const double *V, const lsAdjEv &E, double tBack, const double *yBack, int sgi,
                        bool lagMap, bool shifted = false) {
        ssDl.clear();
        if (!E.ssLag || op->adjDlagOff < 0 || E.cmt < 0 || E.cmt >= nBase) { preState(E, yEv); return; }
        if (lagMap) prBad = true;
        const double *dlag = lagDual(E);
        bool mv = false;
        for (int p = 0; p < np; ++p) mv = mv || dlag[(size_t)E.cmt * np + p] != 0.0;
        if (!mv) { preState(E, yEv); return; }
        const double *h = hEv.empty() ? NULL : hEv.data();
        lsAdjEv E1 = E, E2 = E;
        E1.type = 8; E2.type = 9;
        rxMemAssign(adjointSweep, ssDl, dlag + (size_t)E.cmt * np, dlag + (size_t)(E.cmt + 1) * np);
        std::vector<double> y1 = yEv, df1;
        bolusJump(sgi, E1, tBack, y1, df1, h, h);     // -f(x+)
        bolusJump(sgi, E2, tBack, yEv, ssFm, h, h);   // f(x-) - f(x+)
        const auto &ir = LSg[sgi].infRate;
        if (winOn && (int)ir.size() == nBase) for (std::vector<double> *d : {&df1, &ssFm}) {
          // f right after it with its own rates, not the segment's
          for (int c = 0; c < nBase; ++c) (*d)[c] += ir[c];
          (*d)[E.cmt] -= jl.ssRate(E.rec);
        }
        aJ.clear();
        for (int i = 0; i < nBx; ++i) {
          ssFm[i] -= df1[i];
          if (df1[i] != 0.0) aJ.push_back({i, df1[i]});
        }
        if (!shifted) addQ(P, V, aJ, ssDl.data(), 1.0, muK);
      };
      // the record of an ss = 1 dose that another one of the same time replaced (rec: its record in the data); without
      // its snapshot the costates are NaN
      std::list<std::pair<int, lsSsRecord> > ssOldRecs;
      auto ssOldRec = [&](int rec) -> lsSsRecord * {
        for (std::pair<int, lsSsRecord> &o : ssOldRecs) if (o.first == rec) return &o.second;
        ssOldRecs.emplace_back();
        ssOldRecs.back().first = rec;
        lsSsRecord &R = ssOldRecs.back().second;
        for (const lsSsSnap &S : _lsSsOld) if (S.idx == rec && rec >= 0) R.snap = &S;
        if (R.snap != NULL) ssFrame([&]() {
          const lsSsSnap &S = *R.snap;
          lsSsRegLoad(S.reg); _lsSsT = S.t; _lsSsIdx = S.idx; _lsSsNi = S.ni; _lsSsIs2 = 0;
          const SsStand stand(ind, sp, ssStand, ssFx, ssFp, nBase, np);
          if (!buildSsRecord(R, S.y0.data())) { R.mono = R.cont = false; R.st = -1; }
          return true;
        });
        return &R;
      };
      // the costate side of the record list's engine: the vectors V of plan P at the event E (time evT)
      const lsAdjEv *evE = NULL;
      double evT = 0.0;
      eng.nSet = nSet;
      eng.before = [&](int, std::vector<double> &y) { preState(*evE, y); };
      eng.val = [&](int k, int s) { return valZ(*evP, evV, k, s); };
      eng.mu = [&](int k) { return muK[k].data(); };
      eng.mapX = [&](int c, double g) { mapX(*evP, evV, c, g); };
      eng.addX = [&](const double *d) {
        rxMemAssign(adjointSweep, evMk, evP->m, 0);
        for (int k = 0; k < nSet; ++k) for (int b = 0; b < nBk; ++b) {
          const int a = evP->aOf[(size_t)k * nBk + b];
          if (a < 0 || evMk[a]) continue;
          for (int i = 0; i < n; ++i) {
            const int j = xk.st[(size_t)b * n + i];
            if (j >= 0 && j < tanL.ns) { evV[(size_t)a * n + i] += d[(size_t)k * tanL.ns + j]; evMk[a] = 1; }
          }
        }
      };
      eng.L = [&](int i) -> const double * {
        if (op->adjDlagOff < 0) return NULL;
        lsAdjEv E = *evE; E.rec = jl.srcOf(i);
        return lagDual(E);
      };
      std::vector<double> jacKeep;
      eng.jac = [&](double t, const double *y, std::vector<double> &J) {   // (at the record of evE)
        const rxReadAt rd(ind, jl.srcOf(evE->rec));
        const rxAdjRhsAt rhs(t);
        jacKeep = sp.out; sp.eval(t, y);
        rxMemAssign(adjointSweep, J, sp.J(), sp.J() + nJ);
        sp.out = jacKeep;
      };
      // the engine of the entries of a steady state's interval: the same costates, the interval's own states
      if (!jl.P.empty()) {
        engP = eng;
        engP.before = [&](int, std::vector<double> &y) { y = ssE->y; };
        engP.mu = [&](int k) { return (*ssMq)[k].data(); };
        engP.isOff = [&](int, int s, bool) {
          const double *on = adjSsOnAt(ssR1->rec.ssIdx);
          return on != NULL && on[tanL.of(s)] == 0.0;
        };
        engP.f = [&](int, bool, double, const double *, double *out) {
          std::copy(ssE->f.begin(), ssE->f.begin() + nBase, out);
        };
        engP.jac = [&](double, const double *y, std::vector<double> &J) {
          J = std::equal(y, y + nBase, ssE->y.begin()) ? ssE->J0 : ssE->J1;
        };
        engP.L = [&](int i) -> const double * { return op->adjDlagOff < 0 ? NULL : jl.lag.at(jl.srcOf(i)); };
        engP.tabAt = [&](double t, const double *y) -> const double * {
          const lsSsScope _ni(ind, ssR1->rec, sp);
          if (jl.landed) { ind->recCovPos = 0; ind->ssTime = NA_REAL; }
          return eng.tabAt(t, y);
        };
      }
      jl.clear(nSet);
      lsWinSums winSum;   // the input quadratures of the list's infusions
      // sgi: the segment of the events; head: they open it (else an observation at an event time inside it)
      auto eventsX = [&](const XPlan &P, double *V, const std::vector<lsAdjEv> &evs, const double *dFb, int sgi, bool head, bool inner, double tBack, const double *yBack) -> bool {
        const bool lagMap = lsSeeded && pr.on && pr.eL1 > pr.eF1;
        const int seg = head ? sgi : -1;
        const double *irate = head && !LSg[seg].infRate.empty() ? LSg[seg].infRate.data() : NULL;
        rxMemAssign(adjointSweep, yEv, yBack, yBack + nBase);
        bool rsHere = false;   // a reset among the events
        bool ssLater = false;  // an ss = 1 dose of this time, later in the record, is done
        for (const lsAdjEv &Em : evs) rsHere = rsHere || Em.type == 3;
        hEv.clear();
        if (seg > 0 && !lsSegTl.empty() && !lsSegTl[seg].empty() && LSg[seg - 1].doseS.size() == LSg[seg].doseS.size()) rxMemAssign(adjointSweep, hEv, LSg[seg].doseS.begin(), LSg[seg].doseS.end());
        for (size_t e = evs.size(); e-- > 0;) {
          const lsAdjEv &E = evs[e];
          const rxAdjPer *Qs = E.type == 9 && winOn ? jl.perAt(E.rec) : NULL;
          const bool half = Qs != NULL && Qs->out >= 0;
          evE = &E; evP = &P; evV = V; evT = tBack; engSeg = sgi;
          if (jl.takes(E.rec) && !half) {
            // (a start inside a segment that switches nothing on: the history there is not the segment's)
            const bool hist = E.type == 0 || (E.type == 22 && (head || eng.isOff(E.rec, E.cmt, false)));
            if (hist) histBefore(evs, e, sgi); else hBef = hEv;
            engHb = hBef.empty() ? NULL : hBef.data(); engHa = hEv.empty() ? NULL : hEv.data();
            jl.reverse(eng, E.rec, tBack, yEv);
            hEv = hBef;
            continue;
          }
          if (E.type == 0) {
            const lsBundle bd = bundleOf(evs, e);
            if (bd.n > 1) {   // boluses into one compartment landing together (a lag time moves them as one)
              if (e != bd.last) continue;   // (done with the last of them, the first met here)
              if (prOn) for (const lsAdjEv &Em : evs) doseX(P, V, Em, tBack, yBack);
              lsAdjEv Es = E; Es.amt = bd.amt;
              if (lagMap && !lagX(P, V, Es, tBack, yBack, irate, bd.n)) prBad = spBad = true;
              for (size_t m = evs.size(); m-- > 0;) { bolusF(P, V, evs[m], dFb); if (op->adjDlagOff >= 0) bolusL(P, V, evs, m, tBack, yBack, sgi); }
              continue;
            }
            // ss = 2: nu' d2Y/da db of the added regimen's steady state
            if (E.ss2 && prOn) ssPairX(P, V, tBack, true, E.cmt, E.amtF, E.rec);
            if (prOn) doseX(P, V, E, tBack, yBack);
            if (lagMap) {
              // a reset (or an ss record) at the landing time: not formed.  Other events there are taken where they sit among
              // the records; one that moves too (into this compartment, or under a lag time of its own with rows) is not formed
              bool other = rsHere;
              for (size_t m = 0; m < evs.size() && !other; ++m) other = m != e && (evs[m].type == 8 || evs[m].type == 9);
              for (size_t m = 0; m < evs.size() && !other && lagRows(E.cmt); ++m) {
                const lsAdjEv &Em = evs[m];
                if (m == e || !(Em.type == 0 || Em.type == 5 || Em.type == 6 || Em.type == 21)) continue;
                other = other || Em.cmt == E.cmt || lagRows(Em.cmt);
              }
              if (other || !lagX(P, V, E, tBack, yBack, irate, 1)) prBad = spBad = true;
            }
            bolusF(P, V, E, dFb);
            if (op->adjDlagOff < 0) continue;
            bolusL(P, V, evs, e, tBack, yBack, sgi);
          } else if (E.type == 3) {             // a reset restores the initial conditions
            if (inner) { iniX(P, V, E.ini); for (int c = 0; c < P.T; ++c) V[c] = 0.0; return false; }
            break;
          } else if (E.type == 8) {             // ss = 1: the state becomes Y_ss(p)
            // (one that lands later as a whole: the shift of its steady state, ssOpen())
            const rxAdjPer *Q = jl.perAt(E.rec);
            ssLagL(P, V, E, tBack, yBack, sgi, lagMap, Q != NULL && Q->whole && Q->sh >= 0);
            if (inner) {
              ssIcX(P, V, true, tBack, false, V, -1, ssLater ? ssOldRec(E.rec) : NULL);
              ssLater = true;
              bool on = false;   // (the search keeps something of the state before the dose)
              for (int c = 0; c < P.T; ++c) on = on || V[c] != 0.0;
              if (!on) return false;
              if (Q != NULL && jl.wholeEta(*Q)) {
                rk4sSsPathWarn(ind);
                for (std::vector<double> &m : muK) std::fill(m.begin(), m.end(), R_NaN);
              }
              ssLagB(P, V);
              continue;
            }
            break;
          } else if (E.type == 9) {             // ss = 2: the state gains Y_ss_new(p), the costate goes on through it
            if (seg >= 0) prBad = true;         // (no pair terms for it on a layout with parameters)
            engHb = engHa = hEv.empty() ? NULL : hEv.data();
            std::vector<double> yAft(yEv);
            if (half) jl.reverse(eng, Qs->out, tBack, yAft); else ssLagL(P, V, E, tBack, yBack, sgi, lagMap);
            // (also at the window's start: the costate goes on to the records before it and the initial conditions)
            if (inner || (seg == 0 && ssAtStart)) {
              std::vector<double> before(P.T, 0.0);
              ssIcX(P, V, !inner, tBack, true, before.data(), E.rec);
              for (int c = 0; c < P.T; ++c) V[c] += before[c];
            }
            evE = &E; evP = &P; evV = V;   // (those of its interval until here)
            if (half) jl.reverse(eng, E.rec, tBack, yEv); else ssLagB(P, V);
          } else if (E.type == 5 || E.type == 6) {
            const int mrc = E.type == 6 && pr.on ? multPrep(E, tBack, yBack) : 0;
            // (the lag of c reads a direction / a tangent the terms need is not carried)
            if (E.type == 6 && prOn && (mrc < 0 || !multPlain(E.cmt))) prBad = true;
            // (the first-order parameter terms of the tangents' jump are not formed)
            if (mrc > 0 && np > 0 && !mlt.fam.empty()) spBad = true;
            // (not formed: the costate of x_c lacks sum_d m_d nu_{S_d} and those parameter terms wherever a recorded
            // tangent of x_c has a costate)
            if (mrc < 0 && np > 0 && E.cmt < (int)lsFam.size())
              for (int k = 0; k < nSet && !spBad; ++k)
                for (int v : lsFam[E.cmt]) if (valZ(P, V, k, v) != 0.0) { spBad = true; break; }
            if (mrc > 0) multX(P, V);
            if (E.type == 5 && prOn) doseX(P, V, E, tBack, yBack);   // (a replace sets x_c = F amt: the bolus's term)
            replMultL(P, V, E, tBack, yBack, sgi);   // (nu of x+, before the map; yEv: the state before it out)
            if (op->adjDfOff >= 0) addC(P, V, E.cmt, &lhs[op->adjDfOff], (E.type == 6 ? E.pre : 1.0) * E.amt, muK);
            mapX(P, V, E.cmt, E.type == 5 ? 0.0 : E.factor);
            if (mrc > 0) multFeed(P, V);
          } else if (E.type == 21) {            // a phantom dose: no state map
            if (head && op->adjDlagOff >= 0) bolusL(P, V, evs, e, tBack, yBack, sgi);
          } else if (E.type == 20) {            // a compartment switched off: x_c := the solve's fixed initial value (a constant, not x_c(0)(p))
            mapX(P, V, E.cmt, 0.0);             // (at its data time: a lag time does not move it)
            preState(E, yEv);
          }
        }
        return true;
      };
      // A modeled lag time moves the dose history the right-hand side reads (tad(), tlast(), podo()'s clock), which the
      // companion has no column for: mu += h nu' df/dtlast_c dlag_c/dp per step, df/dtlast_c a central difference
      auto tlagOn = [&](int seg) { return !lsSegTl.empty() && !lsSegTl[seg].empty(); };
      auto tlagX = [&](const XPlan &P, int seg, double t, const double *y, const double *wq, double h) {
        std::vector<double> fPl(nBase, 0.0), fMi(nBase, 0.0);
        const double d = 1e-6 * std::max(1.0, fabs(t));
        for (const LsClock &k : lsSegTl[seg]) {
          lsRhs(seg, t, y, fPl.data(), k.c, d, NULL, k.what); lsRhs(seg, t, y, fMi.data(), k.c, -d, NULL, k.what);
          aJ.clear();
          for (int i = 0; i < nBx; ++i) if (fPl[i] != fMi[i]) aJ.push_back({i, fPl[i] - fMi[i]});
          addQ(P, wq, aJ, k.dl, h / (2.0 * d), muK);
        }
      };
      // a replace / multiply / compartment-off record acts on its compartment and the recorded tangents of it: vectors are
      // shared between blocks only when that is the same map on every block
      bool shareOk = true, mapEv = !xk.evl.empty();
      auto shareEv = [&](const std::vector<lsAdjEv> &evs) {
        for (const lsAdjEv &E : evs) {
          if (E.type != 5 && E.type != 6 && E.type != 20) continue;
          mapEv = true;
          if (E.cmt < 0 || E.cmt >= nBx) continue;
          for (int b = 0; b < nBk; ++b) { const int c = xk.st[(size_t)b * n + xk.posOf[E.cmt]]; if (c >= 0 && !inMap(E.cmt, c)) shareOk = false; }
        }
      };
      for (const lsAdjSeg &Sg : LSg) shareEv(Sg.ev);
      // the entries of each seeded output's gradient
      std::vector<int> oPtr;
      if (seedCov) {
        rxMemAssign(adjointSweep, oPtr, (size_t)pr.nSeed + 2, pr.e4);
        const int r0 = 2 * rk4sAdj().h2Nb + pr.nOut;
        for (int e = pr.e4 - 1; e >= pr.e3; --e) { const int r = pr.h2[4 * e] - r0; if (r >= 0 && r < pr.nSeed) oPtr[r] = e; }
        for (int r = pr.nSeed - 1; r >= 0; --r) if (oPtr[r] > oPtr[r + 1]) oPtr[r] = oPtr[r + 1];
        oPtr[pr.nSeed] = pr.e4;
      }
      // 1. the seeds: per observation that keeps one, every set's covector as one vector per block (plan P0)
      XPlan P0;
      { std::vector<int> aOf((size_t)nSet * nBk), lev((size_t)nSet * nBk, 0), bl(nBk, 0), perm;
        for (int b : xk.ord) for (int rb = 0; rb < nBk; ++rb) if (rb != b && xk.rd(rb, b)) bl[b] = std::max(bl[b], bl[rb] + 1);
        std::vector<std::vector<char> > def((size_t)nSet * nBk, std::vector<char>(n, 1));
        for (int k = 0; k < nSet; ++k) for (int b = 0; b < nBk; ++b) { aOf[(size_t)k * nBk + b] = k * nBk + b; lev[(size_t)k * nBk + b] = bl[b]; for (int i = 0; i < n; ++i) def[(size_t)k * nBk + b][i] = xk.st[(size_t)b * n + i] >= 0; }
        mkPlan(P0, aOf, lev, def, perm);
      }
      const int T0 = P0.T;
      struct XOb { int seg; size_t S; double t; };
      std::vector<XOb> ob; std::vector<double> sz;
      double tReset = R_NegInf;
      for (int i = 0, o = 0; i < ind->n_all_times; ++i) {
        const int evI = getEvid(ind, ind->ix[i]);
        if (evI == 3) { tReset = ind->timeThread[ind->ix[i]]; continue; }
        if (onlyRec >= 0 ? (i != onlyRec || !isObs(evI)) : evI != 0) continue;
        const lsObs O = obsAt(i, ind->timeThread[ind->ix[i]], getSolve(i));
        lsEnter(O.seg);
        const bool rst = atReset(O, tReset);
        shareEv(O.evAt);
        const bool prOut = prOn && pr.nOut > 0 && lsPc.oseed != NULL;
        if (seedCov || prOut) { const int idx0 = ind->idx; ind->idx = i; sp.eval(O.t, getSolve(i), true); ind->idx = idx0; }
        if (prOn) pr.setW(getSolve(i));
        if (prOut) for (int k = 0; k < nSet; ++k) { const double *sk = lsPc.oseed + ((size_t)k * obsI.size() + o) * pr.nSeed; pr.quad(prK[k], 1.0, [sk](int r) { return sk[r]; }, pr.e1, pr.e2, rk4sAdj().h2Nb, sp.H2()); }   // sum_o seed_o D2G_o[W_a, W_b]
        const size_t base = sz.size();
        rxMemResize(adjointSweep, sz, base + (size_t)T0, 0.0);
        double *Sx = sz.data() + base;
        for (int k = 0; k < nSet; ++k) {
          const double *ck = cv[k] + (size_t)o * nBase;
          for (int c = 0; c < nBase; ++c) if (ck[c] != 0.0) { if (c >= nBx) spBad = true; else Sx[(size_t)P0.aOf[(size_t)k * nBk + xk.blkOf[c]] * n + xk.posOf[c]] += ck[c]; }
          if (!seedCov) continue;
          const double *sk = lsPc.oseed + ((size_t)k * obsI.size() + o) * pr.nSeed, *Hv = sp.H2();
          for (int r = 0; r < pr.nSeed; ++r) {
            const double sv = sk[r];
            if (sv == 0.0) continue;
            for (int e = oPtr[r]; e < oPtr[r + 1]; ++e) {
              const int *q = pr.h2 + 4 * e; const double v = sv * Hv[q[3]];
              if (q[1] < nBx) Sx[(size_t)P0.aOf[(size_t)k * nBk + xk.blkOf[q[1]]] * n + xk.posOf[q[1]]] += v; else muK[k][q[1] - nBx] += v;
            }
          }
        }
        bool keepS = true;
        if (rst) { iniX(P0, Sx, rk4sResetsTo(ind, i)); keepS = false; }
        else if (!O.evAt.empty()) { evalD(O.t, getSolve(i), dosB); keepS = eventsX(P0, Sx, O.evAt, NULL, std::max(O.seg, 0), false, true, O.t, getSolve(i)); }
        // before the first segment: the initial conditions
        if (keepS && O.seg < 0) { iniX(P0, Sx, rk4sResetsTo(ind, i)); keepS = false; }
        if (keepS) ob.push_back({O.seg, bracketStep(O.seg, O.t), O.t}); else rxMemResize(adjointSweep, sz, base);
        ++o;
      }
      const size_t nOb = ob.size();
      // 2. the vectors of the sweep: one per (set, block) a seed reaches or that such a vector forces; vectors that
      //    nothing forces and whose seeds are equal are one
      XPlan P1; std::vector<double> seedA;
      {
        std::vector<int> aOf((size_t)nSet * nBk, -1), aLev, perm; std::vector<char> aFrc;
        std::vector<std::vector<double> > aSeed; std::vector<std::vector<char> > aDef; std::vector<int> aSeedBlk;
        std::vector<char> pres((size_t)nSet * nBk, 0);
        for (size_t u = 0; u < nOb; ++u) for (int q = 0; q < nSet * nBk; ++q) {
          if (pres[q]) continue;
          const double *z = &sz[u * T0 + (size_t)P0.aOf[q] * n];
          for (int i = 0; i < n; ++i) if (z[i] != 0.0) { pres[q] = 1; break; }
        }
        // the combination needs every model state's entry of the source's block vectors: a block with a pruned state
        // (a tangent that is identically zero has no state, so no adjoint) keeps the swept vectors
        bool xcFull = true;
        for (int l = 0; l < xcB; ++l) for (int i = 0; i < n; ++i) if (xk.st[(size_t)(1 + l) * n + i] < 0) xcFull = false;
        const int vN = (mapEv || !xcFull) ? 0 : xcN;
        for (int k = 0; k < nSet; ++k) for (int b : xk.ord) {
          const size_t q = (size_t)k * nBk + b;
          if (k < vN && b == 0) continue;   // a combination of the source set's block vectors
          bool forced = false;
          for (int rb = 0; rb < nBk; ++rb) if (pres[(size_t)k * nBk + rb] && xk.feeds(rb, b)) forced = true;
          if (forced) pres[q] = 1;
          if (!pres[q]) continue;
          const int *sb = &xk.st[(size_t)b * n]; const size_t zo = (size_t)P0.aOf[q] * n;
          int a = -1;
          for (size_t c = 0; !forced && c < aLev.size() && a < 0; ++c) {
            if (aFrc[c]) continue;
            bool same = true;
            for (size_t u = 0; u < nOb && same; ++u) {
              const double *z = &sz[u * T0 + zo], *y = &aSeed[c][u * n];
              for (int i = 0; i < n; ++i) if (sb[i] >= 0 && aDef[c][i] && z[i] != y[i]) { same = false; break; }
            }
            if (same && (shareOk || aSeedBlk[c] == b)) a = (int)c;
          }
          if (a < 0) {
            a = (int)aLev.size();
            int lev = 0;
            for (int rb = 0; rb < nBk; ++rb) if (rb != b && pres[(size_t)k * nBk + rb] && xk.rd(rb, b)) lev = std::max(lev, aLev[aOf[(size_t)k * nBk + rb]] + 1);
            aLev.push_back(lev); aSeedBlk.push_back(b); aFrc.push_back(forced ? 1 : 0);
            aSeed.push_back(std::vector<double>(nOb * (size_t)n, 0.0)); aDef.push_back(std::vector<char>(n, 0));
          }
          for (int i = 0; i < n; ++i) if (sb[i] >= 0 && !aDef[a][i]) {
            aDef[a][i] = 1;
            for (size_t u = 0; u < nOb; ++u) aSeed[a][u * n + i] = sz[u * T0 + zo + i];
          }
          aOf[q] = a;
        }
        mkPlan(P1, aOf, aLev, aDef, perm);
        if (vN > 0) {
          P1.vN = vN; rxMemAssign(adjointSweep, P1.vA, xcB, -1);
          for (int l = 0; l < xcB; ++l) {
            const int a = P1.aOf[(size_t)xcSrc * nBk + 1 + l];
            P1.vA[l] = a;
            if (a >= 0 && !xk.fp.empty()) P1.qd.push_back({a, nSet + l, xk.fp.data(), xk.fp.data() + xk.fp.size()});
          }
        }
        rxMemAssign(adjointSweep, seedA, nOb * (size_t)P1.T, 0.0);
        for (int a = 0; a < P1.m; ++a) for (size_t u = 0; u < nOb; ++u) std::copy(aSeed[a].begin() + u * n, aSeed[a].begin() + (u + 1) * n, seedA.begin() + u * P1.T + (size_t)perm[a] * n);
      }
      const int m = P1.m, T = P1.T;
      // 3. the sweep
      const size_t nRow = (size_t)maxRows + 2;
      std::vector<double> cA(nRow * (size_t)T, 0.0), aC(T, 0.0), W(T, 0.0), carry(T, 0.0), exR, exG, exWs, JvP, MiP;
      int curPx = -1;
      auto seedAt = [&](size_t S, double t, const double *sv) {
        const int nqSeed = LSs.nqNext(S); const double sS = (t - LSs.tn(S)) / LSs.hNext(S);
        double spw = 1.0;
        for (int j = 0; j <= nqSeed; ++j) {
          double *__restrict__ row = cA.data() + (size_t)(j + 1) * T;
          #pragma omp simd
          for (int c = 0; c < T; ++c) row[c] += spw * sv[c];
          spw *= sS;
        }
      };
      // a modeled rate / duration, a fixed infusion with a modeled F: the in-window forcing of the step vectors wv
      auto infX = [&](const lsAdjSeg &Sw, double h, const double *wv) {
        addWin(P1, wv, Sw.winR, 0, h, muK);
        addWin(P1, wv, Sw.winF, 1, h, muK);
      };
      lsAdjLimCache &limCache = lsAdjLimTls();   // the thread's stability limits per (order, el1), looked up once per sweep
      auto xStep = [&](size_t ns) {
        const lsAdjStep &st = LSs[ns];
        const double h = st.h, hl = st.h * st.el[1], el1 = st.el[1];
        const lsAdjSeg &Sw = LSg[st.seg];
        const bool inf = (op->adjDrateOff >= 0 && !Sw.winR.empty()) || (op->adjDfOff >= 0 && !Sw.winF.empty());
        const rxReadAt back(ind); ind->idx = st.rec;   // (as the solve had it)
        evalD(st.tn, st.y.data(), false);   // (the window rows are read at the dose: no blocks at the step)
        const double *Jv = sp.J();
        lsUns.clear();
        const double aLim = lsAdjStabLimit(st.nq, st.el, limCache);
        for (int i = 0; i < n; ++i) {
          if (xk.dk[i] < 0) continue;
          const double x = h * Jv[xk.dk[i]];
          if (x < -aLim) lsUns.push_back(i);   // (aLim = +Inf: never)
          else if (lsMode == 0 && st.meth == 1 && x < -lsP0 &&
                   x <= lsAdjRhoThreshold(st.nq, st.el, lsP0, lsP1, limCache)) lsUns.push_back(i);
        }
        double *c0 = cA.data(), *a = aC.data(), *w = W.data();
        double *__restrict__ p1 = c0 + (size_t)T, *__restrict__ p2 = c0 + (size_t)2 * T;
        if (lsMode == 2 || ruleExec((long)ns)) {
          // The step as liblsoda executed it (on the vectors): the corrector passes in reverse, one companion
          // call per recorded pass; functional iteration a_k = el1 h J(y_k)^T r, chord r = P^-T a through liblsoda's
          // own P (its Jacobian entries kept in JvP)
          if (lsMode != 2) {   // (the debugging switch that executes every step does not arm the check)
            ++nExec;
            for (int i = 0; i < n; ++i) if (xk.dk[i] >= 0) lsXexMin = std::min(lsXexMin, h * Jv[xk.dk[i]]);
          }
          if ((int)exR.size() < T) { rxMemAssign(adjointSweep, exR, T, 0.0); rxMemAssign(adjointSweep, exG, T, 0.0); rxMemAssign(adjointSweep, exWs, T, 0.0); }
          lsAdjRowsIn(st, c0, T, a);
          for (int c = 0; c < T; ++c) exWs[c] = 0.0;
          if (st.chord && st.pIdx != curPx) {
            const lsAdjP &Ps = LSs.P(st.pIdx);
            sp.eval(Ps.t, Ps.y.data());
            rxMemAssign(adjointSweep, JvP, sp.J(), sp.J() + nJ);
            if (!xk.factor(JvP.data(), Ps.hl0)) spBad = true;
            MiP = xk.Mi; curPx = st.pIdx;
          }
          for (int k = st.nIt - 1; k >= 0; --k) {
            evalD(st.tn, &st.it[(size_t)k * nBase], false);
            const double *r = a;
            if (st.chord) { solveX(P1, MiP.data(), LSs.P(st.pIdx).hl0, JvP.data(), a, exR.data()); r = exR.data(); }
            jtX(P1, r, Jv, exG.data());
            quadX(P1, h, r, Jv, muK);
            if (tlagOn(st.seg)) tlagX(P1, st.seg, st.tn, &st.it[(size_t)k * nBase], r, h);
            if (prOn) { pr.setW(&st.it[(size_t)k * nBase]); pairQ(P1, r, h, 0, pr.e1, 0, sp.H2()); }
            for (int c = 0; c < T; ++c) { const double gh = h * exG[c]; p2[c] -= r[c]; exWs[c] += r[c]; p1[c] += gh; exG[c] = gh; }
            if (st.chord) { for (int c = 0; c < T; ++c) a[c] += (k > 0 ? el1 * exG[c] : 0.0) - r[c]; }
            else if (k > 0) { for (int c = 0; c < T; ++c) a[c] = el1 * exG[c]; }
          }
          if (inf) infX(Sw, h, exWs.data());
          winSum.add(jl, h, exWs.data());
          if (prOn) pairF(P1, exWs.data(), h, st.seg);
          lsAdjRowsOut(st, (ns == Sw.stepBegin) ? Sw.h0 : LSs.hNext(ns - 1), c0, T);
          return;
        }
        if (!xk.factor(Jv, hl)) spBad = true;
        lsAdjRowsIn(st, c0, T, a);
        solveX(P1, xk.Mi.data(), hl, Jv, a, w);
        { const double r1 = 1.0 / el1;
          #pragma omp simd
          for (int c = 0; c < T; ++c) { p1[c] += (w[c] - a[c]) * r1; p2[c] -= w[c]; } }
        quadX(P1, h, w, Jv, muK);
        if (prOn) { pr.setW(st.y.data()); pairQ(P1, w, h, 0, pr.e1, 0, sp.H2()); pairF(P1, w, h, st.seg); }
        if (inf) infX(Sw, h, w);
        winSum.add(jl, h, w);
        if (tlagOn(st.seg)) tlagX(P1, st.seg, st.tn, st.y.data(), w, h);
        lsAdjRowsOut(st, (ns == Sw.stepBegin) ? Sw.h0 : LSs.hNext(ns - 1), c0, T);
      };
      // a segment's head (on the vectors): the costate of its start state into carry, the start's quadrature
      // and the terms of the events there; at the window start the steady-state or initial-condition term
      auto xHead = [&](int seg) {
        const lsAdjSeg &Sg = LSg[seg];
        const bool blocks = dosB && (!Sg.ev.empty() || !Sg.stopAmt.empty() || !Sg.lagRate.empty()
            || !Sg.moveAmt.empty());
        const double *dFb = blocks ? lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1) : NULL;
        {
          const rxReadAt back(ind); ind->idx = Sg.rec;
          evalD(Sg.tS, Sg.y0.data(), blocks);
        }
        const double *Jv = sp.J(), *l1 = cA.data() + (size_t)T, *l2 = cA.data() + (size_t)2 * T;
        const double h0 = Sg.h0;
        double *cr = carry.data();
        quadX(P1, h0, l2, Jv, muK);
        if (tlagOn(seg)) tlagX(P1, seg, Sg.tS, Sg.y0.data(), l2, h0);
        if (prOn) { pr.setW(Sg.y0.data()); pairQ(P1, l2, h0, 0, pr.e1, 0, sp.H2()); pairF(P1, l2, h0, seg); }
        jtX(P1, l2, Jv, cr);
        for (int c = 0; c < T; ++c) cr[c] = l1[c] + h0 * cr[c];
        if (prOn && !infEv.empty()) {   // an infusion's moving start / stop
          if (!infPrep(seg)) prBad = true;
          else if (!infG.empty()) for (int k = 0; k < nSet; ++k) pairG(P1, cr, infG, k);
        }
        const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
        addWin(P1, cr, Sg.offWR, 0, 1.0, muK);
        addWin(P1, cr, Sg.offWF, 1, 1.0, muK);
        for (int c = 0; c < nBase; ++c) {
          // a net-zero tangent infusion stops here (a state jump -F amt, a bolus at the window's stop): its amount moves with
          // F (mu += -amt dF/dp nu_c), its time with the stop, dt_stop/dp = (offFac dR/dp + offDfFac dF/dp) / R:
          // mu -= (nu' J[:,c]) jump dt_stop/dp
          if (!Sg.stopAmt.empty() && Sg.stopAmt[c] != 0.0) {
            if (dF != NULL) addC(P1, cr, c, dF, Sg.stopRaw[c], muK);
            const std::vector<XA> &jc = colJ(c); const double sc = -Sg.stopAmt[c] / Sg.offR[c];
            if (!lsWinRows.empty()) {
              if (op->adjDrateOff >= 0) for (const lsAdjWB &e : Sg.offWR) if (lsWin[e.w].cmt == c) addQ(P1, cr, jc,
                  winRow(e.w, 0), sc * e.a, muK);
              if (op->adjDfOff >= 0) for (const lsAdjWB &e : Sg.offWF) if (lsWin[e.w].cmt == c) addQ(P1, cr, jc,
                  winRow(e.w, 1), sc * e.a, muK);
            }
          }
          // the bolus a tangent copy gets at the stop of its source's window: less what the copy infused itself (W dr_T/dp), and it
          // moves with the stop: mu -= (nu' J[:,c]) bolus (D0 dF[src]/dp + CR dR[src]/dp)
          const double *dRm = op->adjDrateOff >= 0 ? &lhs[op->adjDrateOff] : NULL;
          if (dRm != NULL && !Sg.moveW.empty()) addC(P1, cr, c, dRm, -Sg.moveW[c], muK);
          if (!Sg.moveAmt.empty() && Sg.moveAmt[c] != 0.0) {
            const std::vector<XA> &jc = colJ(c); const size_t src = (size_t)(Sg.moveSrc[c] + 0.5) * np;
            if (dF != NULL) addQ(P1, cr, jc, dF + src, -Sg.moveAmt[c] * Sg.moveD0[c], muK);
            if (dRm != NULL) addQ(P1, cr, jc, dRm + src, -Sg.moveAmt[c] * Sg.moveCR[c], muK);
          }
        }
        std::vector<lsAdjEv> infSt;
        if (op->adjDlagOff >= 0 && !Sg.lagRate.empty())   // (the lag as read at the record that moved the start / stop)
          for (int c = 0; c < nBase; ++c) if (Sg.lagRate[c] != 0.0) {
            lsAdjEv Er{0, c, 1.0, 0.0, 0.0};
            Er.rec = Sg.lagRec.empty() ? -1 : (int)Sg.lagRec[c];   // (-1: no record known: the segment's)
            addC(P1, cr, c, lagDual(Er), -Sg.lagRate[c], muK);
            if (Sg.ev.empty() && Sg.lagRate[c] > 0.0) { infSt.push_back({21, c, 1.0, 0.0, 0.0}); infSt.back().rec = Er.rec; }   // (a start; a stop leaves the history)
          }
        if (!infSt.empty()) eventsX(P1, cr, infSt, dFb, seg, true, seg > 0, Sg.t0, Sg.y0.data());   // (an infusion's start sets the dose history as a bolus does)
        eventsX(P1, cr, Sg.ev, dFb, seg, true, seg > 0, Sg.t0, Sg.y0.data());
        if (seg != 0) return;
        if (ssAtStart && _lsSsIs2) {
          // (its ss = 2 doses are done, at their places; an ss = 1 dose before them replaces the state)
          const int first = lsSsFirst(Sg.ev);
          if (first != 9) ssIcX(P1, cr, true, Sg.t0, first == 0, NULL, lsSsRecOf(Sg.ev));
          if (first != 8) iniX(P1, cr, ini0);
        } else if (ssAtStart) ssIcX(P1, cr, true, Sg.t0, false);
        else iniX(P1, cr, ini0);
      };
      double tCarry = 0.0; bool haveCarry = false;
      size_t uHi = nOb;
      winSum.init(jl, nSet, P1.T, [&](int k, int c, auto &&fn) { idxZ(P1, k, c, fn); });
      for (int seg = (int)LSg.size() - 1; seg >= 0 && m > 0; --seg) {
        size_t u0 = uHi;
        while (u0 > 0 && ob[u0 - 1].seg == seg) --u0;
        if (u0 == uHi && !haveCarry) continue;
        lsEnter(seg);
        jl.enter(jl.place(LSg[seg].nHit));
        std::fill(cA.begin(), cA.end(), 0.0);
        const size_t Sc = haveCarry ? bracketStep(seg, tCarry) : 0;
        long nTop = haveCarry ? (long)Sc : -1;
        if (uHi > u0) nTop = std::max(nTop, (long)ob[uHi - 1].S);
        size_t u = uHi;
        for (long ns = nTop; ns >= (long)LSg[seg].stepBegin; --ns) {
          size_t ua = u;
          while (ua > u0 && ob[ua - 1].S == (size_t)ns) --ua;
          for (size_t q = ua; q < u; ++q) seedAt(ob[q].S, ob[q].t, &seedA[q * T]);
          u = ua;
          if (haveCarry && Sc == (size_t)ns) seedAt(Sc, tCarry, carry.data());
          xStep((size_t)ns);
        }
        xHead(seg);
        uHi = u0; tCarry = LSg[seg].t0; haveCarry = true;
      }
      winSum.end(jl, nSet, [&](const double *V, int k, int c) { return valZ(P1, V, k, c); });
      for (int k = 0; k < nSet; ++k) jl.close(k, muK[k].data());
      for (int k = 0; k < P1.vN; ++k) for (int l = 0; l < xcB; ++l) { const double cf = xcC[(size_t)k * xcB + l]; for (int p = 0; p < np; ++p) muK[k][p] += cf * muK[nSet + l][p]; }
      Tx.xcN = 0;
      for (int k = 0; k < nSet; ++k) std::copy(muK[k].begin(), muK[k].end(), g + (size_t)k * np);
      { double *inf = rxAdjKFixInfoRow(cSub);
        if (inf != NULL && inf[0] != inf[0]) {
          long nCh = 0, nIt = 0;
          for (size_t q = 0; q < nStep; ++q) { if (LSs[q].chord) ++nCh; nIt += LSs[q].nIt; }
          inf[0] = (double)nStep; inf[1] = (double)nCh; inf[2] = (double)(nExec - nExec0); inf[3] = (double)nIt;
          inf[4] = lsXexMin; inf[5] = 0.0; inf[6] = 0.0; inf[7] = 0.0; } }
      if (spBad) for (size_t q = 0; q < (size_t)nSet * np; ++q) g[q] = NA_REAL;
      if (prOn && (prBad || spBad || prEvBad)) for (int k = 0; k < nSet; ++k) for (int q = 0; q < pr.npr; ++q) prK[k][q] = NA_REAL;
      prK.clear();
    };
    // The a-posteriori check (run when `check` is given to .rxAdjointSeeded()).  A subject with steps transposed as executed (past the formula's
    // stability limit on a mode the error control ignores) is checked: the reversal of one unit seed on each x state at
    // every observation gives d x_c(t_o) / d eta_l summed over the observations, and the forward solve of the same
    // solver carries exactly that (its tangent states).  The scaled difference |reversal - forward| / (the largest state's
    // sum_o |dx/deta_l|) above max(kappa tol, floor) flags the subject: its gradients become NA (the caller routes it to
    // the forward gradient) and it is counted for the warning after the solve.
    const double chkXG = 100.0, chkKappa = 0.3, chkFloor = 1e-7;   // the gate (h J_cc of an executed step), threshold max(chkKappa rtol, chkFloor)
    const bool chkOn = _rxAdjChkNE > 0 && _rxAdjChkNB == nBase;
    bool chkDone = false, chkBad = false;
    auto runChk = [&](const std::vector<int> &obsI) {   // true: the reversal is not trusted
      const int nE = _rxAdjChkNE;
      std::vector<int> xs;
      for (int c = 0; c < nBase; ++c) { bool h = false; for (int l = 0; l < nE; ++l) h = h || _rxAdjChkTan[(size_t)l + (size_t)nE * c] >= 0; if (h) xs.push_back(c); }
      if (xs.empty()) return false;
      int nObsRec = 0;
      for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) ++nObsRec;
      std::vector<std::vector<double> > cvU(xs.size(), std::vector<double>((size_t)nObsRec * nBase, 0.0));
      std::vector<const double *> cvP(xs.size());
      for (size_t k = 0; k < xs.size(); ++k) { for (int o = 0; o < nObsRec; ++o) cvU[k][(size_t)o * nBase + xs[k]] = 1.0; cvP[k] = cvU[k].data(); }
      std::vector<double> g2(xs.size() * (size_t)np, 0.0);
      double *rowSave = lsPc.row; lsPc.row = NULL;   // the check's sweeps carry no pair rows
      const double *osSave = lsPc.oseed; lsPc.oseed = NULL;   // and only their own unit seeds, not the pass's output seeds
      runSetsX(obsI, cvP, g2.data(), -1);
      lsPc.row = rowSave; lsPc.oseed = osSave;
      std::vector<double> A((size_t)nE * xs.size(), 0.0), F((size_t)nE * xs.size(), 0.0);
      for (int i = 0; i < ind->n_all_times; ++i) {
        if (getEvid(ind, ind->ix[i]) != 0) continue;
        const double *yo = getSolve(i);
        for (size_t k = 0; k < xs.size(); ++k) for (int l = 0; l < nE; ++l) {
          const int ti = _rxAdjChkTan[(size_t)l + (size_t)nE * xs[k]];
          if (ti >= 0) { F[(size_t)l * xs.size() + k] += yo[ti]; A[(size_t)l * xs.size() + k] += fabs(yo[ti]); }
        }
      }
      double stat = 0.0;
      for (int l = 0; l < nE; ++l) {
        double sc = 0.0;
        for (size_t k = 0; k < xs.size(); ++k) sc = std::max(sc, A[(size_t)l * xs.size() + k]);
        if (!(sc > 0.0)) continue;
        for (size_t k = 0; k < xs.size(); ++k) {
          if (_rxAdjChkTan[(size_t)l + (size_t)nE * xs[k]] < 0) continue;
          const double d = fabs(g2[k * (size_t)np + _rxAdjChkPar[l]] - F[(size_t)l * xs.size() + k]) / sc;
          if (!(d <= stat)) stat = d;   // (NaN counts)
        }
      }
      const double thr = std::max(chkKappa * op->RTOL, chkFloor);
      double *inf = rxAdjKFixInfoRow(cSub);
      if (inf != NULL) { inf[5] = stat; inf[6] = thr; inf[7] = (stat > thr || stat != stat) ? 1.0 : 0.0; }
      return stat > thr || stat != stat;
    };
    auto runSetsChk = [&](const std::vector<int> &obsI, const std::vector<const double *> &cv, double *g) {
      const long e0 = nExec;
      double *rowK = pr.on ? lsPc.row : NULL;
      runSetsX(obsI, cv, g, -1);
      auto naPairs = [&]() { if (rowK != NULL) for (size_t q = 0; q < cv.size() * (size_t)pr.npr; ++q) rowK[q] = NA_REAL; };
      if (!chkOn) {   // no check information: a subject with steps the check exists for is not verified
        if (!chkDone) {
          chkDone = true;
          rxAdjChkStatPut(cSub, 0);
          if (nExec > e0 && lsXexMin < -chkXG) {
            double *inf = rxAdjKFixInfoRow(cSub);
            if (_rxAdjChkRaw) { rxAdjChkStatPut(cSub, 4); if (inf != NULL) inf[7] = 2.0; }   // check = FALSE: the raw values, flagged in info
            else {
              chkBad = true;
              rxAdjChkStatPut(cSub, 3);
              if (inf != NULL) inf[7] = 1.0;
#pragma omp atomic
              lsAdjUnver_global++;
            }
          }
        }
        if (chkBad) { for (size_t q = 0; q < cv.size() * (size_t)np; ++q) g[q] = NA_REAL; naPairs(); }
        return;
      }
      if (!chkDone) {
        chkDone = true;
        rxAdjChkStatPut(cSub, 0);
        if (nExec > e0 && lsXexMin < -chkXG) {
          const long n1 = nExec;
          chkBad = runChk(obsI);
          nExec = n1;
          rxAdjChkStatPut(cSub, chkBad ? 2 : 1);
          if (chkBad) {
#pragma omp atomic
            lsAdjFlag_global++;
          }
        }
      }
      if (chkBad) { for (size_t q = 0; q < cv.size() * (size_t)np; ++q) g[q] = NA_REAL; naPairs(); }
    };
    auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
      runSetsChk(obsI, std::vector<const double *>(1, cv.data()), g.data());
    };
    if (seeded) {
      rk4sSeedRun(op, ind, cSub, nBase, np, lsPc.all ? &lsPc : NULL, runSet, runSetsChk, true);
      return;
    }
    // The per-observation interface (the rx__sens slots of a plain solve): the nBase unit seeds of each observation
    // record are one pass of the same sweep; set k's quadratures are d y_k(t_i) / dp
    // (a state the companion does not cover is not seeded: its rows come back NA, the covered ones are unaffected)
    const int nCov = std::min(nBase, sp.nB);
    std::vector<double> cvU((size_t)nCov * nBase, 0.0), gU((size_t)nBase * np, NA_REAL);
    std::vector<const double *> cvP(nCov);
    for (int k = 0; k < nCov; ++k) { cvU[(size_t)k * nBase + k] = 1.0; cvP[k] = &cvU[(size_t)k * nBase]; }
    const std::vector<int> obs1(1, 0);
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (!isObs(getEvid(ind, ind->ix[i]))) continue;
      runSetsX(obs1, cvP, gU.data(), i);
      double *out = getSolve(i);
      for (int q = 0; q < nBase * np; ++q) out[sensOff + q] = gU[q];
    }
  }

  // ---- Self-check (RX_LSADJ_SELFCHECK=1): two replays on the same recorded
  // schedule -- adjoint vs forward-sensitivity replay (exact-transpose property)
  // and primal replay vs liblsoda's recorded y (step-map model).  Skipped for
  // infusion models (the replay dydt lacks the runtime infusion rate; validate
  // those vs dop853s).
  if (getenv("RX_LSADJ_SELFCHECK") && hasInfusion) {
    lsAdjSelfCheckAdd("[lsadj] self-check skipped (infusion forcing not modeled in the replay); validate vs dop853s\n");
  } else if (getenv("RX_LSADJ_SELFCHECK")) {
    int R = maxRows;
    std::vector<double> yhP((size_t)(R + 2) * nBase, 0.0);
    std::vector<double> YHS((size_t)(R + 2) * nBase * np, 0.0);
    std::vector<double> rhs((size_t)nBase * np), dac((size_t)nBase * np), P2(Pmat);
    std::vector<double> yPred(nBase), acor(nBase), fEval(eff, 0.0), Aw(eff, 0.0);
    std::vector<double> Sin((size_t)nBase * np, 0.0);   // incoming state sensitivity
    if (dx0P && !ssAtStart)   // the initial conditions
      std::copy_n(rk4sIniBlock(dx0P, rk4sResetsTo(ind, ind->n_all_times, LSg[0].t0), nBase, np), Sin.size(),
          Sin.begin());
    auto SX = [&](int row, int c){ return (size_t)row * nBase + c; };
    auto IDX = [&](int row, int c, int p){ return ((size_t)row * nBase + c) * np + p; };
    int neqP[2]; neqP[0] = eff; neqP[1] = cSub;
    double worstSens = 0.0, worstPrimal = 0.0, worstGrow = 0.0, sensMax = 0.0;
    // obs -> bracketing flat step index (as in the backward)
    std::vector<int> obsIdx; std::vector<size_t> obsBrk;
    for (int i = 0; i < ind->n_all_times; ++i) if (isObs(getEvid(ind, ind->ix[i]))) {
      double ti = ind->timeThread[ind->ix[i]];
      int sg = 0; for (int s = (int)LSg.size()-1; s >= 0; --s) { if (LSg[s].t0 <= ti + 1e-9) { sg = s; break; } }
      size_t S = LSg[sg].stepBegin, e = LSg[sg].stepEnd;
      while (S < e && LSs.tn(S) < ti - 1e-9) ++S; if (S >= e) S = e - 1;
      obsIdx.push_back(i); obsBrk.push_back(S);
    }
    // forward replay, segment by segment (re-init the Nordsieck at each; carry the
    // state sensitivity Sin across the interior-event boundary).
    for (size_t sg = 0; sg < LSg.size(); ++sg) {
      const lsAdjSeg &Sg = LSg[sg];
      lsEnter((int)sg);
      std::fill(yhP.begin(), yhP.end(), 0.0);
      std::fill(YHS.begin(), YHS.end(), 0.0);
      const double *fx0, *fp0;
      const double *dFb = lsAdjDoseDf(cSub, ind, op, Sg, nBase, np, eff, A.data(), lhs, dF1);
      evalJ(Sg.tS, Sg.y0.data(), &fx0, &fp0);
      for (int c = 0; c < nBase; ++c) yhP[SX(1, c)] = Sg.y0[c];
      for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
      for (int c = 0; c < nBase; ++c) Aw[c] = Sg.y0[c];
      dydt(neqP, Sg.tS, Aw.data(), fEval.data());
      for (int c = 0; c < nBase; ++c) yhP[SX(2, c)] = Sg.h0 * fEval[c];
      // yh0 sens: row1 = dPhi/dy * Sin (event jump), row2 = h0*(J*row1 + Fp)
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = Sin[(size_t)c * np + p];
      // the events at the segment start, in forward order (as the backward's
      // transpose): reset -> dX0/dp, replace[c] -> 0, multiply[c] *= factor; a
      // modeled-F dose adds amt*dF/dp; a modeled alag shifts the dose time,
      // S+ = S- + (f(y-)-f(y+))*dlag/dp (bolusJump).
      std::vector<std::vector<double> > dfB(Sg.ev.size());
      if (op->adjDlagOff >= 0) {
        std::vector<double> yE(Sg.y0.data(), Sg.y0.data() + nBase);
        for (size_t k = Sg.ev.size(); k-- > 0;) {
          const int ty = Sg.ev[k].type;
          if (ty == 0 || ty == 5 || ty == 6) bolusJump((int)sg, Sg.ev[k], Sg.t0, yE, dfB[k]); else preState(Sg.ev[k], yE);
        }
      }
      for (size_t k = 0; k < Sg.ev.size(); ++k) {
        const lsAdjEv &E = Sg.ev[k];
        if (E.type == 3 && sg > 0) {
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] = dx0P
              ? rk4sIniBlock(dx0P, E.ini, nBase, np)[c * np + p] : 0.0;
        } else if (E.type == 20) {
          for (int p = 0; p < np; ++p) YHS[IDX(1, E.cmt, p)] = 0.0;   // (the solve's fixed initial value: no dx0/dp)
        } else if (E.type == 5 || E.type == 6) {
          const double *dF = op->adjDfOff >= 0 ? &lhs[op->adjDfOff] : NULL;
          for (int p = 0; p < np; ++p) {
            double v = (E.type == 6) ? E.factor * YHS[IDX(1, E.cmt, p)] : 0.0;
            if (dF) v += (E.type == 6 ? E.pre : 1.0) * E.amt * dF[E.cmt * np + p];
            YHS[IDX(1, E.cmt, p)] = v;
          }
          if (op->adjDlagOff >= 0) { const double *dlag = lagDual(E);
            std::vector<double> g(dfB[k]);
            g[E.cmt] += (E.type == 6 ? E.pre : 1.0) * E.amtFt;
            for (int i = 0; i < nBase; ++i)
              for (int p = 0; p < np; ++p) YHS[IDX(1, i, p)] += g[i] * dlag[E.cmt * np + p]; }
        }
        else if (E.type == 0) {
          int c = E.cmt;
          if (op->adjDfOff >= 0) { const double *dF = E.ni == 1 ? dFb : &lhs[op->adjDfOff]; for (int p = 0; p < np; ++p) YHS[IDX(1, c, p)] += E.amt * dF[c * np + p]; }
          if (op->adjDlagOff >= 0) { const double *dlag = lagDual(E);
            for (int i = 0; i < nBase; ++i) for (int p = 0; p < np; ++p) YHS[IDX(1, i, p)] += (dfB[k][i] + (i == c ? E.amtFt : 0.0)) * dlag[c * np + p]; }
        }
      }
      for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
        double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx0[c * nBase + b] * YHS[IDX(1, b, p)];
        YHS[IDX(2, c, p)] = Sg.h0 * (jr + fp0[c * np + p]);
      }
      for (size_t n = Sg.stepBegin; n < Sg.stepEnd; ++n) {
        const lsAdjStep &st = LSs[n]; int nq = st.nq; double h = st.h, el1 = st.el[1];
        const double *fx, *fp; evalJ(st.tn, st.y.data(), &fx, &fp);
        // BRIDGE scaleh (segment-aware hPrevEnd)
        { double hPrevEnd = (n == Sg.stepBegin) ? Sg.h0 : LSs.hNext(n - 1);
          double rhB = h / hPrevEnd;
          if (rhB != 1.0) { double rp = 1.0; for (int j = 1; j <= nq + 1; ++j) {
            for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] *= rp;
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] *= rp;
            rp *= rhB; } } }
        // PREDICT
        for (int j = nq; j >= 1; --j) for (int i1 = j; i1 <= nq; ++i1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(i1, c)] += yhP[SX(i1 + 1, c)];
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(i1, c, p)] += YHS[IDX(i1 + 1, c, p)];
        }
        for (int a = 0; a < nBase; ++a) for (int b = 0; b < nBase; ++b) P2[(size_t)a*nBase+b] = (a==b?1.0:0.0) - h*el1*fx[a*nBase+b];
        luFactor(P2.data(), nBase, piv.data());
        // CORRECT primal
        for (int c = 0; c < nBase; ++c) acor[c] = 0.0;
        for (int it = 0; it < 6; ++it) {
          for (int c = 0; c < nBase; ++c) yPred[c] = yhP[SX(1, c)] + el1 * acor[c];
          for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
          for (int c = 0; c < nBase; ++c) Aw[c] = yPred[c];
          dydt(neqP, st.tn, Aw.data(), fEval.data());
          std::vector<double> del(nBase);
          for (int c = 0; c < nBase; ++c) del[c] = h * fEval[c] - (yhP[SX(2, c)] + acor[c]);
          luSolve(P2.data(), nBase, piv.data(), del.data());
          double nd = 0; for (int c = 0; c < nBase; ++c) { acor[c] += del[c]; nd = std::max(nd, fabs(del[c])); }
          if (nd < 1e-14) break;
        }
        // CORRECT sensitivity
        for (int p = 0; p < np; ++p) for (int a = 0; a < nBase; ++a) {
          double jr = 0; for (int b = 0; b < nBase; ++b) jr += fx[a*nBase+b]*YHS[IDX(1,b,p)];
          rhs[(size_t)a*np+p] = h*jr - YHS[IDX(2,a,p)] + h*fp[a*np+p];
        }
        for (int p = 0; p < np; ++p) { std::vector<double> col(nBase); for (int a=0;a<nBase;++a) col[a]=rhs[(size_t)a*np+p]; luSolve(P2.data(), nBase, piv.data(), col.data()); for (int a=0;a<nBase;++a) dac[(size_t)a*np+p]=col[a]; }
        if (!lsConv) {
          // the corrector as executed: primal and tangent pass by pass (the recorded number of passes; the chord
          // passes through liblsoda's own P)
          if (st.chord) {
            const lsAdjP &Ps = LSs.P(st.pIdx);
            const double *fxP, *fpP; evalJ(Ps.t, Ps.y.data(), &fxP, &fpP);
            for (int a = 0; a < nBase; ++a) for (int b2 = 0; b2 < nBase; ++b2) P2[(size_t)a*nBase+b2] = (a==b2?1.0:0.0) - Ps.hl0*fxP[a*nBase+b2];
            luFactor(P2.data(), nBase, piv.data());
          }
          std::vector<double> yk(nBase), dyk((size_t)nBase * np), col(nBase);
          for (int c = 0; c < nBase; ++c) { acor[c] = 0.0; yk[c] = yhP[SX(1, c)]; }
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) { dac[(size_t)c*np+p] = 0.0; dyk[(size_t)c*np+p] = YHS[IDX(1,c,p)]; }
          for (int k = 0; k < st.nIt; ++k) {
            for (int c = 0; c < eff; ++c) Aw[c] = 0.0;
            for (int c = 0; c < nBase; ++c) Aw[c] = yk[c];
            dydt(neqP, st.tn, Aw.data(), fEval.data());
            const double *fxk, *fpk; evalJ(st.tn, yk.data(), &fxk, &fpk);
            for (int p = 0; p < np; ++p) for (int a = 0; a < nBase; ++a) {
              double jr = 0; for (int b2 = 0; b2 < nBase; ++b2) jr += fxk[a*nBase+b2]*dyk[(size_t)b2*np+p];
              rhs[(size_t)a*np+p] = h*(jr + fpk[a*np+p]) - YHS[IDX(2,a,p)] - (st.chord ? dac[(size_t)a*np+p] : 0.0);
            }
            if (st.chord) {
              for (int c = 0; c < nBase; ++c) col[c] = h * fEval[c] - (yhP[SX(2, c)] + acor[c]);
              luSolve(P2.data(), nBase, piv.data(), col.data());
              for (int c = 0; c < nBase; ++c) acor[c] += col[c];
              for (int p = 0; p < np; ++p) { for (int a=0;a<nBase;++a) col[a]=rhs[(size_t)a*np+p]; luSolve(P2.data(), nBase, piv.data(), col.data()); for (int a=0;a<nBase;++a) dac[(size_t)a*np+p]+=col[a]; }
            } else {
              for (int c = 0; c < nBase; ++c) acor[c] = h * fEval[c] - yhP[SX(2, c)];
              for (size_t q2 = 0; q2 < (size_t)nBase * np; ++q2) dac[q2] = rhs[q2];
            }
            for (int c = 0; c < nBase; ++c) yk[c] = yhP[SX(1, c)] + el1 * acor[c];
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) dyk[(size_t)c*np+p] = YHS[IDX(1,c,p)] + el1 * dac[(size_t)c*np+p];
          }
        }
        { double mx = 0.0; for (size_t q2 = 0; q2 < (size_t)nBase * np; ++q2) mx = std::max(mx, fabs(dac[q2])); worstGrow = std::max(worstGrow, mx); }
        // UPDATE
        for (int j = 1; j <= nq + 1; ++j) {
          for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] += st.el[j] * acor[c];
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] += st.el[j] * dac[(size_t)c*np+p];
        }
        for (int c = 0; c < nBase; ++c) worstPrimal = std::max(worstPrimal, fabs(yhP[SX(1, c)] - st.y[c]));
        // TRANSITION (order change + scaleh)
        if (st.dOrder == 1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(nq + 2, c)] = acor[c] * st.rInc;
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(nq + 2, c, p)] = dac[(size_t)c*np+p] * st.rInc;
        } else if (st.dOrder == -1) {
          for (int c = 0; c < nBase; ++c) yhP[SX(nq + 1, c)] = 0.0;
          for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(nq + 1, c, p)] = 0.0;
        }
        { double rp = 1.0; for (int j = 1; j <= st.nqNext + 1; ++j) {
            for (int c = 0; c < nBase; ++c) yhP[SX(j, c)] *= rp;
            for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) YHS[IDX(j, c, p)] *= rp;
            rp *= st.rh;
          } }
        // obs bracketed by this step: extract at post-transition Nordsieck
        for (size_t oi = 0; oi < obsIdx.size(); ++oi) if (obsBrk[oi] == n) {
          int i = obsIdx[oi]; double ti = ind->timeThread[ind->ix[i]]; double sS = (ti - st.tn)/st.hNext;
          double *outc = getSolve(i);
          for (int k = 0; k < nBase; ++k) for (int p = 0; p < np; ++p) {
            double Sval = 0, sp = 1.0; for (int j = 0; j <= st.nqNext; ++j) { Sval += sp * YHS[IDX(j+1,k,p)]; sp *= sS; }
            worstSens = std::max(worstSens, fabs(Sval - outc[sensOff + k*np + p]));
            sensMax = std::max(sensMax, fabs(Sval));
          }
        }
      }
      // carry the state sensitivity to the next segment's start time (identity bolus)
      if (sg + 1 < LSg.size()) {
        const lsAdjStep &sl = LSs[Sg.stepEnd - 1];
        double sS = (LSg[sg + 1].t0 - sl.tn) / sl.hNext;
        for (int c = 0; c < nBase; ++c) for (int p = 0; p < np; ++p) {
          double v = 0, sp = 1.0; for (int j = 0; j <= sl.nqNext; ++j) { v += sp * YHS[IDX(j + 1, c, p)]; sp *= sS; }
          Sin[(size_t)c * np + p] = v;
        }
      }
    }
    int nSwitch = 0, maxNq = 1;
    for (size_t n = 0; n < nStep; ++n) { if (n > 0 && LSs[n].meth != LSs[n-1].meth) ++nSwitch; maxNq = std::max(maxNq, LSs[n].nq); }
    lsAdjSelfCheckAdd("[lsadj] max|adjoint - discrete_forward_sens| = %.3e | primal_replay_err = %.3e | nStep=%zu nSeg=%zu maxOrder=%d methodSwitches=%d\n",
             worstSens, worstPrimal, nStep, LSg.size(), maxNq, nSwitch);
    {   // what liblsoda executed: steps by method and corrector kind, passes, the largest |h el1 J_ii| per kind
      int nA = 0, nBd = 0, nAc = 0, nBf = 0, it1 = 0, it2 = 0, it3 = 0; double xA = 0.0, xB = 0.0;
      for (size_t n = 0; n < nStep; ++n) {
        const lsAdjStep &st = LSs[n];
        const double *fxk, *fpk; evalJ(st.tn, st.y.data(), &fxk, &fpk);
        double xm = 0.0; for (int c = 0; c < nBase; ++c) xm = std::max(xm, fabs(st.h * st.el[1] * fxk[c * nBase + c]));
        if (st.meth == 1) { ++nA; if (st.chord) ++nAc; xA = std::max(xA, xm); } else { ++nBd; if (!st.chord) ++nBf; xB = std::max(xB, xm); }
        if (st.nIt <= 1) ++it1; else if (st.nIt == 2) ++it2; else ++it3;
      }
      lsAdjSelfCheckAdd("[lsadj] Adams steps %d (chord-flagged %d, max |h el1 J_ii| %.3g) BDF steps %d (functional-flagged %d, max %.3g) passes 1/2/3+: %d/%d/%d | max|sens| %.3e max|d acor| %.3e | P rebuilds %zu\n",
               nA, nAc, xA, nBd, nBf, xB, it1, it2, it3, sensMax, worstGrow, LSs.nP());
    }
  }
}

extern "C" void ind_liblsodaadj_0(rx_solve *rx, rx_solving_options *op, struct lsoda_opt_t opt,
                                  int solveid, t_dydt_liblsoda c_dydt_ll, t_dydt c_dydt,
                                  t_update_inis u_inis) {
  lsAdjProbe probe;
  lsAdjIni &I = lsAdjIniOf;
  I.f = u_inis; I.start = true; I.again = false;
  const t_update_inis inis = u_inis != NULL ? lsAdjIniRead : NULL;
  lsAdjSubject(rx, op, opt, solveid, c_dydt_ll, c_dydt, inis, probe);
  if (!probe.found) return;
  struct probeOn {
    lsAdjTlsT &T;
    ~probeOn() { T.probe = NULL; T.lip = 0.0; }
  } on{lsAdjTls};
  on.T.probe = &probe;
  I.start = I.again = true;
  // the flags of the displaced solve on their own: the displacement can leave the solution's basin, and such a
  // failure is not the solve's.  The subject is then solved as before the probe (no segment displaced).
  rx_solving_options opP = *op;
  lsAdjSubject(rx, &opP, opt, solveid, c_dydt_ll, c_dydt, inis, probe);
  rx->subjects[solveid].op = op;
  if (probe.failed) {
    probe.rest.clear();
    probe.seg = 0;
    I.start = I.again = true;
    lsAdjSubject(rx, op, opt, solveid, c_dydt_ll, c_dydt, inis, probe);
    return;
  }
  if (opP.badSolve) {
#pragma omp atomic write
    op->badSolve = 1;
  }
  if (opP.naTimeInputWarn) {
#pragma omp atomic write
    op->naTimeInputWarn = 1;
  }
}

static struct lsoda_opt_t lsAdjOpt(const rx_solving_options *op) {
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0;
  opt.rtol = op->rtol2; opt.atol = op->atol2;
  opt.itask = 1;
  opt.mxstep = op->mxstep; opt.mxhnil = op->mxhnil;
  opt.mxordn = op->MXORDN; opt.mxords = op->MXORDS;
  opt.h0 = op->H0; opt.hmax = op->hmax2; opt.hmin = op->HMIN; opt.hmxi = op->hmxi;
  // no block-diagonal iteration matrix (lsodaSensBlock): the sweep transposes the full one; the default
  // block-triangular factoring of it (prja.c) still applies
  opt.blockSens = 0;
  return opt;
}

extern "C" void ind_liblsodaadj(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt,
                                  t_update_inis u_inis) {
  rx_solving_options *op = rx->op;
  struct lsoda_opt_t opt = lsAdjOpt(op);
  // the right-hand side of the model being solved (the pool's slot), not the global of the model loaded last
  ind_liblsodaadj_0(rx, op, opt, solveid, dydt_lls, c_dydt, u_inis);
  lsAdjSelfCheckFlush();
}

// An inner solve (est) that keeps its forward record for the gradient solve: the same forward on the adjoint layout of
// the gradient (a copy of the options carries it, as on a thread with its own layout), no sweep
extern "C" void ind_liblsodaadjKeep(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt,
                                    t_update_inis u_inis) {
  rx_solving_options o = *rx->op;
  struct opBack {   // iniSubject points the subject at the local copy
    rx_solve *rx; int id;
    ~opBack() { rx->subjects[id].op = rx->op; }
  } back{rx, solveid};
  rxAdjLaySet(&o, lsKeepLay);
  struct lsoda_opt_t opt = {0};
  opt.ixpr = 0;
  opt.rtol = o.rtol2; opt.atol = o.atol2;
  opt.itask = 1;
  opt.mxstep = o.mxstep; opt.mxhnil = o.mxhnil;
  opt.mxordn = o.MXORDN; opt.mxords = o.MXORDS;
  opt.h0 = o.H0; opt.hmax = o.hmax2; opt.hmin = o.HMIN; opt.hmxi = o.hmxi;
  opt.blockSens = 0;
  ind_liblsodaadj_0(rx, &o, opt, solveid, dydt_lls, c_dydt, u_inis);
  if (o.badSolve) {
#pragma omp atomic write
    rx->op->badSolve = 1;
  }
  if (o.abort) {
#pragma omp atomic write
    rx->op->abort = 1;
  }
}
// the liblsoda solve of ind_solve: an inner solve of est keeps its record when asked to (rxode2AdjKeepCtl)
// (not when the plain solve would differ from the adjoint's forward: a band or block-sensitivity iteration matrix,
// which the adjoint's forward never uses -- keeping a record must not change the inner solve; and a model with linCmt(),
// whose adjoint est does not use)
extern "C" void ind_liblsodaOrKeep(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls, t_dydt c_dydt,
                                   t_update_inis u_inis) {
  if (rxStepRecWant() != 0 && !rx->op->lsodaSensBlock && rx->op->numLin == 0) {
    rx_solving_options *op = rx->op;
    const int eff = rxEffNeq(&(rx->subjects[solveid]), op);   // (a peer in a larger model's pool has fewer)
    const int neqOde = eff - op->numLin - op->numLinSens - op->numLinCarry;
    int ml, mu;
    // (the layout is that of one model: a model with linCmt() compartments or fewer states is not it)
    if (op->numLin == 0 && lsKeepLay[1] <= neqOde && !rxBandFor(neqOde, &ml, &mu)) {
      ind_liblsodaadjKeep(rx, solveid, dydt_lls, c_dydt, u_inis);
      return;
    }
  }
  ind_liblsoda(rx, solveid, dydt_lls, u_inis);
}

extern "C" void par_liblsodaadj(rx_solve *rx) {
  // Parallel across subjects (P6).  The records (rxStepRec.cpp) and lsAdjTls are
  // thread_local, and each subject uses its own ind->lhs / getSolve() storage + its
  // own per-thread liblsoda ctx pool, so distinct-subject solves do not alias.  The
  // forward is the exact base liblsoda (ind_liblsoda0), already thread safe.
  rx_solving_options *op = &op_global;
#ifdef _OPENMP
  int cores = op->cores;
#else
  int cores = 1;
#endif
  uint32_t nsub = rx->nsub, nsim = rx->nsim;
  int nsolve = (int)(nsim * nsub);
  int displayProgress = (op->nDisplayProgress <= nsolve);
  clock_t t0 = clock();
  struct lsoda_opt_t opt = lsAdjOpt(op);
  int curTick = 0, cur = 0, abort = 0;
  uint32_t seed0 = getRxSeed1(cores);
#ifdef _OPENMP
#pragma omp parallel for num_threads(op->cores) schedule(dynamic,1)
#endif
  for (int solveid = 0; solveid < nsolve; solveid++) {
    int localAbort;
#pragma omp atomic read
    localAbort = abort;
    if (localAbort == 0) {
      // rx->ordId walks positions (sortIds); the drivers take subject ids.
      int _id = rx->ordId[solveid] - 1;
      setSeedEng1(seed0 + _id);
      RX_PAR_SUBJECT(rx, op, _id, ind_liblsodaadj_0(rx, op, opt, _id, dydt_liblsoda, dydt, update_inis);)   // par_*: the installed model
      if (displayProgress) {
#pragma omp critical
        cur++;
#ifdef _OPENMP
        if (omp_get_thread_num() == 0)
#endif
        {
          curTick = par_progress(cur, nsolve, curTick, cores, t0, 0);
          int localAbort2;
#pragma omp atomic read
          localAbort2 = abort;
          if (localAbort2 == 0 && checkInterrupt()) { int nA = 1;
#pragma omp atomic write
            abort = nA; }
        }
      }
    }
  }
  setRxSeedFinal(seed0 + (uint32_t)nsolve);
  lsAdjSelfCheckFlush();
  if (abort == 1) { op->abort = 1; par_progress(cur, nsolve, curTick, cores, t0, 1); }
  else if (displayProgress && curTick < 50) par_progress(nsolve, nsolve, curTick, cores, t0, 0);
}


// ---- the one-step engines on a companion-only expansion (layout adjoint = 2, src/rk4s.cpp) ------------------------
// ind_rk4s_0 reads the dense J / F_p (and dose, dJ/dtheta, dJ/dy) blocks from ind->lhs after its calc_lhs calls.  For
// this layout they are rows of the Jacobian companion: a stand-in buffer replaces ind->lhs for the solve and the
// companion's rows (lsAdjSp, as liblsodaadj reads them) are scattered into it after every calc_lhs (rxAdjLhsFn).
// dJ/dtheta and dJ/dy (stiff methods) are the companion's second-derivative rows (equation, state, state or parameter).
#include "rk4sBlk.h"
struct rk4sSpHold {
  lsAdjSp sp;
  struct Ten { int k, jp, jy; };
  std::vector<Ten> ten;
  std::vector<double> lhsV;
  // output seed o, target (a state, or nBase + parameter), the companion state of the gradient entry
  struct Cov { int o, to, k; };
  std::vector<Cov> cov;
  bool hooked = true;   // false: only the output covers are read (the model carries its dense lhs)
  // the dose history (lsAdjDoseGet) the forward solve had at each observation record, so an output's explicit terms
  // (tad(), tlast() ...) read the record's history, not the end of the solve's
  std::vector<int> snapRec; std::vector<double> snapV; int snapNc = 0, nSnap = 0;
  void snapAlloc(const rx_solving_options_ind *i) {
    int n = 0;
    for (int k = 0; k < i->n_all_times; ++k) n += getEvid(i, i->ix[k]) == 0;
    rxMemAssign(adjointSweep, snapRec, (size_t)n, 0);
    snapV.clear();
  }
  // the output gradients (rows 2 h2Nb + nOut ..): the covers and explicit terms of output seeds (rk4sSpCover)
  void covList() {
    const rk4sAdjSt &As = rk4sAdj();
    for (size_t e = 0; As.pairSeedCover && e < As.h2.size() / 4; ++e) {
      const int *q = &As.h2[4 * e];
      const int o = q[0] - 2 * As.h2Nb - As.h2NOut;
      // the target is a state or nBase + a parameter: anything else would write past cov / mu
      if (q[0] < RXADJ_DROW && o >= 0 && o < As.pairNOut && q[1] >= 0 && q[1] < nB + np) cov.push_back({o, q[1], q[3]});
    }
  }
  rx_solving_options_ind *ind = NULL; double *lhsSave = NULL;
  int jpOff = -1, jyOff = -1, nB = 0, np = 0;
  static void hook(void *c, double t, const double *y, double *lhs) {
    rk4sSpHold *h = (rk4sSpHold *)c;
    h->sp.eval(t, y);
    h->sp.fill(lhs);
    if (!h->ten.empty()) {
      const double *H = h->sp.H2();
      for (const Ten &e : h->ten) { if (e.jp >= 0) lhs[e.jp] = H[e.k]; if (e.jy >= 0) lhs[e.jy] = H[e.k]; }
    }
  }
};
static thread_local rk4sSpHold *rk4sSpCur = NULL;   // this thread's open companion
// the second-derivative entries (dJ/dy at jyOff, dJ/dtheta at jpOff) the companion fills
static void rk4sSpTenList(rk4sSpHold *h, int nBase, int np) {
  const rk4sAdjSt &As = rk4sAdj();
  for (size_t e = 0; e < As.h2.size() / 4; ++e) {
    const int *q = &As.h2[4 * e];
    if (q[0] < 0 || q[0] >= nBase || q[0] >= As.h2Nb || q[1] >= nBase) continue;
    const int i = q[0], u = q[1], r = q[2];
    if (r < nBase) {
      if (h->jyOff < 0) continue;
      h->ten.push_back({q[3], -1, h->jyOff + (i * nBase + u) * nBase + r});
      if (u != r) h->ten.push_back({q[3], -1, h->jyOff + (i * nBase + r) * nBase + u});
    } else if (r < nBase + np && h->jpOff >= 0) {
      h->ten.push_back({q[3], h->jpOff + (i * nBase + u) * np + (r - nBase), -1});
    }
  }
}
extern "C" void *rk4sSpOpen(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np, int eff) {
  if (rxAdjLhsFn != NULL) return NULL;   // a liblsodaadj reversal already holds the hook
  std::unique_ptr<rk4sSpHold> h(new rk4sSpHold());
  if (!h->sp.init(ind, cSub, nBase, np, eff) || h->sp.nB != nBase) return NULL;
  const int o6[6] = {op->adjDfOff, op->adjDlagOff, op->adjDrateOff, op->adjDx0Off, op->adjFxOff, op->adjFpOff};
  int mx = std::max(op->nlhs, 0);
  for (int b = 0; b < 6; ++b) {   // (drate, b = 2: rate() rows, then dur() rows)
    h->sp.off[b] = o6[b]; mx = std::max(mx, o6[b] + nBase * std::max(nBase, (b == 2 ? 2 : 1) * np));
  }
  if (op->adjoint & 32) {   // (the time rows, right after the dlag block)
    h->sp.offT = op->adjDlagOff + nBase * np;
    mx = std::max(mx, h->sp.offT + h->sp.nT);
  }
  h->sp.nBaseL = nBase;
  h->jpOff = op->adjJpOff; h->jyOff = op->adjJyOff; h->nB = nBase; h->np = np;
  h->snapAlloc(ind);
  if (h->jpOff >= 0) mx = std::max(mx, h->jpOff + nBase * nBase * np);
  if (h->jyOff >= 0) mx = std::max(mx, h->jyOff + nBase * nBase * nBase);
  if (h->jpOff >= 0 || h->jyOff >= 0) rk4sSpTenList(h.get(), nBase, np);
  h->covList();
  rxMemAssign(adjointSweep, h->lhsV, (size_t)mx + 1, 0.0);
  h->ind = ind; h->lhsSave = ind->lhs;
  rk4sSpCur = h.get();
  ind->lhs = h->lhsV.data();
  rxAdjLhsFn = rk4sSpHold::hook; rxAdjLhsCtx = h.get();
  return h.release();
}
// A model that carries its dense derivative blocks (adjoint = 1) keeps its lhs: only the output seeds' covers read the
// companion (rk4sSpCover)
extern "C" void *rk4sSpCoverOpen(rx_solving_options_ind *ind, int cSub, int nBase, int np, int eff) {
  std::unique_ptr<rk4sSpHold> h(new rk4sSpHold());
  if (!h->sp.init(ind, cSub, nBase, np, eff) || h->sp.nB != nBase) return NULL;
  h->nB = nBase; h->np = np; h->ind = ind; h->hooked = false;
  h->snapAlloc(ind);
  h->covList();
  rk4sSpCur = h.get();
  return h.release();
}
// the block layout declared for the solve (rxode2AdjPairSet, hess = 3) on the companion's base states; false: none
bool rk4sSpLay(void *p, rk4sBlkLay &l) {
  const lsAdjSp &sp = ((rk4sSpHold *)p)->sp;
  const rk4sAdjSt &A = rk4sAdj();
  if (A.xNBlk <= 0 || A.pairNBase != sp.nB || A.xBlk.size() != (size_t)A.xNBlk * sp.nB) return false;
  lsAdjX X; X.nB = sp.nB; X.nBk = A.xNBlk + 1;
  if (!X.initBlocks(A, A.xNBlk)) return false;
  l.n = X.n; l.nb = X.nBk; l.at = X.st;
  return true;
}
// how many of the states that row a of block 0 reads (m0: its x-x slots) block r has
static int rk4sSpBlkReads(int r, int a, const std::vector<int> &m0, const rk4sSpPat &P) {
  int n0 = 0;
  for (int b = 0; b < P.n; ++b) n0 += m0[(size_t)a * P.n + b] >= 0 && P.at[(size_t)r * P.n + b] >= 0;
  return n0;
}
// row a of block r into the pattern P (m0: block 0's x-x slots), or false when it is not block structured
static bool rk4sSpBlkRow(const lsAdjSp &sp, int r, int a, const std::vector<int> &m0, rk4sSpPat &P) {
  const int n = P.n, i = r * n + a, row = P.at[i];
  // a missing tangent is structurally zero only when its state reads no state the block has
  if (row < 0) return rk4sSpBlkReads(r, a, m0, P) == 0;
  int nd = 0;
  for (int e = sp.rowPtr[row]; e < sp.rowPtr[row + 1]; ++e) {
    const int t = sp.rw[e].a, k = sp.rw[e].k;
    if (t >= sp.nB) { P.fpRow.push_back(i); P.fpP.push_back(t - sp.nB); P.fpK.push_back(k); P.fpB.push_back(r);
      continue; }
    const int c = P.pos[t] / n, b = P.pos[t] % n;
    if (c == 0) {
      if (r == 0) { P.fxA.push_back(i); P.fxJ.push_back(b); P.fxK.push_back(k); }
      else { P.cpRow.push_back(i); P.cpJ.push_back(b); P.cpK.push_back(k); P.cpB.push_back(r); }
    } else if (c == r) {
      const int k0 = m0[(size_t)a * n + b];
      if (k0 < 0) return false;
      if (k0 != k) { P.dgK.push_back(k); P.dgK0.push_back(k0); }  // other slot: checked on the values
      ++nd;
    } else return false;
  }
  return r == 0 || nd == rk4sSpBlkReads(r, a, m0, P);
}
// F_p by block and parameter (rows ascending).  Parameters with the same column in the same value slots (a theta and
// the eta it is added to) are one: fpSame names the first of them, the others have no entries.
static void rk4sSpFpCols(rk4sSpPat &P) {
  const int np = P.np;
  std::vector<std::vector<std::pair<int, int> > > col((size_t)np);   // (row, slot)
  for (size_t t = 0; t < P.fpRow.size(); ++t) col[P.fpP[t]].push_back({P.fpRow[t], P.fpK[t]});
  P.fpSame = std::vector<int>((size_t)np);
  for (int p = 0; p < np; ++p) P.fpSame[p] = (int)(std::find(col.begin(), col.begin() + p, col[p]) - col.begin());
  P.fqS.clear(); P.fqA.clear(); P.fqK.clear();
  P.fqS.push_back(0);
  for (int r = 0; r < P.nb; ++r) for (int p = 0; p < np; ++p) {
    for (const std::pair<int, int> &e : col[p]) if (P.fpSame[p] == p && e.first / P.n == r) {
      P.fqA.push_back(e.first - r * P.n); P.fqK.push_back(e.second);
    }
    P.fqS.push_back((int)P.fqA.size());
  }
}
// the row pointers of the cp list and F_p's columns (entries are listed by ascending row)
static void rk4sSpRowPtr(rk4sSpPat &P, size_t nB) {
  rxMemAssign(adjointSweep, P.cpRS, nB + 1, 0);
  for (int a : P.cpRow) P.cpRS[a + 1]++;
  for (size_t a = 0; a < nB; ++a) P.cpRS[a + 1] += P.cpRS[a];
  rk4sSpFpCols(P);
}
// the layout's places: at (place -> state, -1: left out) and its inverse pos
static void rk4sSpPlaces(rk4sSpPat &P, const rk4sBlkLay &l, int nB) {
  const int nP = l.n * l.nb;
  P.at = l.at; P.pos = std::vector<int>((size_t)nB, -1); P.ordered = l.at.empty();
  if (P.ordered) { P.at = std::vector<int>((size_t)nP); std::iota(P.at.begin(), P.at.end(), 0); }
  for (int j = 0; j < nP; ++j) if (P.at[j] >= 0) P.pos[P.at[j]] = j;
}
// the block pattern of a companion-only z = (x, dx/deta) model in the layout l from the companion's rows, or false when
// the entries are not block structured.  Rows and columns of the pattern are the layout's places (l.n * l.nb).
bool rk4sSpBlkPattern(void *p, const rk4sBlkLay &l, int np, rk4sSpPat &P) {
  if (p == NULL) return false;
  const lsAdjSp &sp = ((rk4sSpHold *)p)->sp;
  const int n = l.n, nP = l.n * l.nb;
  if ((l.at.empty() && sp.nB != nP) || sp.np != np || sp.rowPtr.size() != (size_t)sp.nB + 1) return false;
  P = rk4sSpPat(); P.n = n; P.nb = l.nb; P.np = np; P.nJ = sp.nJ;
  rk4sSpPlaces(P, l, sp.nB);
  // block 0's x-x entries (a, b) -> slot; every other block's diagonal entries must be the same set
  std::vector<int> m0((size_t)n * n, -1);
  for (int i = 0; i < n; ++i) for (int e = sp.rowPtr[P.at[i]]; e < sp.rowPtr[P.at[i] + 1]; ++e) {
    const int t = sp.rw[e].a;
    if (t >= sp.nB) continue;
    if (P.pos[t] >= n) return false;   // block 0 couples to no sensitivity block
    m0[(size_t)i * n + P.pos[t]] = sp.rw[e].k;
  }
  for (int r = 0; r < l.nb; ++r) for (int a = 0; a < n; ++a) {
    if (!rk4sSpBlkRow(sp, r, a, m0, P)) return false;
  }
  rk4sSpRowPtr(P, (size_t)nP);
  return true;
}
// the second-derivative entries (dJ/dtheta, dJ/dy) as lhs-style indices with their value slots
void rk4sSpTenGet(void *p, rk4sSpTen &T) {
  const rk4sSpHold *h = (rk4sSpHold *)p;
  T = rk4sSpTen();
  for (const rk4sSpHold::Ten &e : h->ten) {
    T.nH = std::max(T.nH, e.k + 1);
    if (e.jp >= 0) { T.jpQ.push_back(e.jp - h->jpOff); T.jpK.push_back(e.k); }
    if (e.jy >= 0) { T.jyQ.push_back(e.jy - h->jyOff); T.jyK.push_back(e.k); }
  }
}
const double *rk4sSpHv(void *p) { return ((rk4sSpHold *)p)->sp.H2(); }
// the stage Jacobian values (nJ) of the last companion call
const double *rk4sSpJv(void *p) { return ((rk4sSpHold *)p)->sp.J(); }
// the companion's values at (t, y) alone: rxAdjCalcLhs's hook without the dense fill
void rk4sSpEval(void *p, double t, const double *y) { ((rk4sSpHold *)p)->sp.eval(t, y); }
// The cover and explicit terms of one observation's output seeds: cov[state] += sum_o seed_o dG_o/d state,
// mu[p] += sum_o seed_o dG_o/d p at the record's state z (the record's covariates are read); 0 without a companion
// (fresh = 0: the values of the last call, made at the same record)
extern "C" int rk4sSpCover(int rec, double t, const double *z, const double *seed, double *cov, double *mu, int fresh) {
  rk4sSpHold *h = rk4sSpCur;
  if (h == NULL) return 0;
  if (fresh) {
    const int idx0 = h->ind->idx; h->ind->idx = rec;
    // the dose history of this record, not the final one
    std::vector<double> dEnd;
    auto sr = std::lower_bound(h->snapRec.begin(), h->snapRec.begin() + h->nSnap, rec);
    const bool haveD = sr != h->snapRec.begin() + h->nSnap && *sr == rec;
    const size_t dl = lsAdjDoseLen(h->snapNc);
    if (haveD) {
      rxMemAssign(adjointSweep, dEnd, dl, 0.0);
      lsAdjDoseGet(h->ind, h->snapNc, dEnd.data());
      lsAdjDoseSet(h->ind, h->snapNc, &h->snapV[(size_t)(sr - h->snapRec.begin()) * dl]);
    }
    h->sp.eval(t, z, true);
    if (haveD) lsAdjDoseSet(h->ind, h->snapNc, dEnd.data());
    h->ind->idx = idx0;
  }
  const double *H = h->sp.H2();
  for (const rk4sSpHold::Cov &c : h->cov) {
    if (seed[c.o] == 0.0) continue;   // a zero seed adds nothing (0 * a non-finite derivative would be NaN)
    const double v = seed[c.o] * H[c.k];
    if (c.to < h->nB) cov[c.to] += v; else mu[c.to - h->nB] += v;
  }
  return 1;
}
// the forward solve's dose history at observation record rec (nc: compartments the history is kept for)
extern "C" void rk4sSpObsSnap(void *p, rx_solving_options_ind *ind, int rec, int nc) {
  if (p == NULL || ind->tlastS == NULL) return;
  rk4sSpHold *h = (rk4sSpHold *)p;
  const size_t dl = 5 + 3 * (size_t)nc;
  if (h->nSnap >= (int)h->snapRec.size()) return;
  if (h->snapNc != nc || h->snapV.empty()) {
    h->snapNc = nc;
    rxMemAssign(adjointSweep, h->snapV, h->snapRec.size() * dl, 0.0);
  }
  h->snapRec[h->nSnap] = rec;
  lsAdjDoseGet(ind, nc, &h->snapV[(size_t)h->nSnap * dl]);
  ++h->nSnap;
}
extern "C" void rk4sSpClose(void *p) {
  if (p == NULL) return;
  rk4sSpHold *h = (rk4sSpHold *)p;
  if (h->hooked) { h->ind->lhs = h->lhsSave; rxAdjLhsFn = NULL; rxAdjLhsCtx = NULL; }
  rk4sSpCur = NULL;
  delete h;
}

#undef calc_lhs
#endif // IN_PAR_SOLVE
