// The record state the right-hand side reads between records -- the
// compartments' on flags and the dose history of tad(), tlast(), tafd(),
// podo(), dose() and dosenum() -- kept for the adjoint drivers whose backward
// pass evaluates the model on a recording (cvodesadj, abs), so each recorded
// piece is evaluated with the state the forward integrated it with, not the
// end-of-solve state.
//
// #included into par_solve.cpp (through cvodes_adjoint.cpp / ab_adjoint.cpp).
#ifndef RXODE2_ADJRECCTX_H
#define RXODE2_ADJRECCTX_H

struct rxAdjRecCtx {
  int nc = 0;                       // compartments (on flags, per-compartment history)
  size_t len = 0;                   // doubles per snapshot
  std::vector<double> v;            // snapshot k: nc on flags, tlast, tfirst, curDose, dosenum, tlastS, tfirstS, curDoseS
  std::vector<double> end;          // the end-of-solve state, put back by restore()
  std::vector<double> scr;          // snap()'s scratch
  int cur = -1;                     // the snapshot on the subject (-1: its own state)
  bool anyOff = false;              // some snapshot has a compartment off
  rx_solving_options_ind *ind = NULL;

  bool on() const { return ind != NULL; }
  void init(rx_solving_options_ind *ind_, rx_solving_options *op) {
    v.clear(); end.clear(); cur = -1; anyOff = false; ind = NULL;
    nc = op->neq + op->extraCmt;
    if (nc <= 0 || ind_->on == NULL || ind_->tlastS == NULL) return;
    ind = ind_;
    len = (size_t)nc + 5 + 3 * (size_t)nc;
  }
  void get(double *o) const {
    for (int i = 0; i < nc; ++i) o[i] = ind->on[i] ? 1.0 : 0.0;
    double *d = o + nc;
    d[0] = ind->tlast; d[1] = ind->tfirst; d[2] = ind->curDose; d[3] = (double)ind->dosenum;
    std::copy(ind->tlastS, ind->tlastS + nc, d + 4);
    std::copy(ind->tfirstS, ind->tfirstS + nc, d + 4 + nc);
    std::copy(ind->curDoseS, ind->curDoseS + nc, d + 4 + 2 * nc);
    d[4 + 3 * nc] = ind->curShift;
  }
  void set(const double *o) {
    for (int i = 0; i < nc; ++i) ind->on[i] = o[i] != 0.0;
    const double *d = o + nc;
    ind->tlast = d[0]; ind->tfirst = d[1]; ind->curDose = d[2]; ind->dosenum = (int)d[3];
    std::copy(d + 4, d + 4 + nc, ind->tlastS);
    std::copy(d + 4 + nc, d + 4 + 2 * nc, ind->tfirstS);
    std::copy(d + 4 + 2 * nc, d + 4 + 3 * nc, ind->curDoseS);
    ind->curShift = d[4 + 3 * nc];
  }
  // the snapshot of the subject's current state: the last one when nothing changed since
  int snap() {
    if (ind == NULL) return 0;
    if (scr.size() != len) rxMemResize(adjointSweep, scr, len);
    get(scr.data());
    const size_t n = v.size() / len;
    auto same = [](double a, double b) { return a == b || (ISNA(a) && ISNA(b)); };
    if (n > 0 && std::equal(scr.begin(), scr.end(), v.begin() + (n - 1) * len, same)) return (int)n - 1;
    for (int i = 0; i < nc; ++i) if (scr[i] == 0.0) anyOff = true;
    v.insert(v.end(), scr.begin(), scr.end());
    return (int)n;
  }
  // put snapshot k on the subject (the first call keeps the end state for restore())
  void apply(int k) {
    if (ind == NULL || k == cur || k < 0 || (size_t)(k + 1) * len > v.size()) return;
    if (cur < 0) { rxMemResize(adjointSweep, end, len); get(end.data()); }
    set(&v[(size_t)k * len]);
    cur = k;
  }
  void restore() {
    if (ind == NULL || cur < 0) return;
    set(end.data());
    cur = -1;
  }
  // compartment c is off in snapshot k
  bool off(int k, int c) const {
    if (ind == NULL || !anyOff || k < 0 || c >= nc || (size_t)(k + 1) * len > v.size()) return false;
    return v[(size_t)k * len + c] == 0.0;
  }
  // zero the rows and columns of the compartments off in snapshot k: fx (nb x nb, row-major), fp (nb x np)
  void zeroOff(int k, int nb, int np, double *fx, double *fp) const {
    if (ind == NULL || !anyOff) return;
    for (int c = 0; c < nb; ++c) {
      if (!off(k, c)) continue;
      for (int j = 0; j < nb; ++j) { fx[c * nb + j] = 0.0; fx[j * nb + c] = 0.0; }
      if (fp != NULL) for (int p = 0; p < np; ++p) fp[c * np + p] = 0.0;
    }
  }
  ~rxAdjRecCtx() { restore(); }
};

extern "C" void rxAdjCovAtRecord(int on);
// Reads the derivatives of f(), alag(), rate() and dur() as the solve reads these for the record in place i, while
// it lives: every adjoint uses this one, so that a dose has its own covariates also next to another record of its time
struct rxAdjReadAt {
  rx_solving_options_ind *ind; const int idx, newind;
  rxAdjReadAt(rx_solving_options_ind *ind_, int i) : ind(ind_), idx(ind_->idx), newind(ind_->_newind) {
    ind->idx = i; ind->_newind = i == (rxNewindFirst(ind) == 2) ? 1 : 2; rxAdjCovAtRecord(1);
  }
  rxAdjReadAt(const rxAdjReadAt &) = delete;
  ~rxAdjReadAt() { rxAdjCovAtRecord(0); ind->idx = idx; ind->_newind = newind; }
};

// The derivative row of compartment c's modeled infusions in the lhs: d rate(c)/dp, or d(1/dur(c))/dp for a dose of
// modeled duration.  A compartment may have both, each dose reads its own (.rxAdjointExpand()).
static inline const double *rxAdjDrateRow(const rx_solving_options *op, const double *lhs, int nBase, int np, int c,
                                          bool isDur) {
  return lhs + op->adjDrateOff + (size_t)(isDur ? nBase + c : c) * np;
}

// The time rows of an expansion (.rxAdjointTimeRows(), op->adjoint & 32), right after the dlag block of lhs: a header
// (m, w, mr), w entries per state (kind, distance to a switch, then rxAdjTimeSet()), and
// with mr > 0 kind, distance and f_t of the mr model states.  NULL: f() of c (the right-hand sides) does not move
static inline const double *rxAdjTimeF(const rx_solving_options *op, const double *lhs, int c) {
  if (!(op->adjoint & 32) || op->adjDlagOff < 0) return NULL;
  const double *b = lhs + op->adjDlagOff + (size_t)op->adjNbase * op->adjNp;
  if (c < 0 || c >= (int)b[0]) return NULL;
  b += 3 + (size_t)c * (size_t)b[1];
  return b[0] != 0.0 ? b : NULL;
}
// F_t (and with an eta in a modifier F_tt and F_tp) in row r: along the landing time (land), or of an f() read at the
// data
// time of its dose, which moves with the dose times it reads alone (NULL: it reads none)
static inline const double *rxAdjTimeSet(const rx_solving_options *op, const double *r, bool land) {
  if (land) return r + 2;
  return ((int)r[0] & 2) ? r + 2 + ((op->adjoint & 16) ? 2 + op->adjNp : 1) : NULL;
}
static inline const double *rxAdjTimeRhs(const rx_solving_options *op, const double *lhs) {
  if (!(op->adjoint & 32) || op->adjDlagOff < 0) return NULL;
  const double *b = lhs + op->adjDlagOff + (size_t)op->adjNbase * op->adjNp;
  return b[2] > 0.0 ? b + 3 + (size_t)b[0] * (size_t)b[1] : NULL;
}
// why the time derivatives in row r of f() (rhs: of a right-hand side) say nothing at the landing time t (NULL: they
// do)
static inline const char *rxAdjTimeWhy(const double *r, double t, bool rhs) {
  if ((int)r[0] & 4) return rhs ? "a right-hand side at a dose that alag() moves has no written derivative in time" :
    "the f() of a dose that alag() moves has no written derivative in time";
  if (r[1] <= 1e-10 * (1.0 + fabs(t))) return rhs ?
    "a dose that alag() moves lands where a right-hand side is not smooth in time (a switch, a covariate's record)" :
    "a dose that alag() moves lands where its f() is not smooth in time (a switch, a covariate's record)";
  return NULL;
}
extern "C" int rxCovSmoothAt(double t, rx_solve *rx, rx_solving_options_ind *ind, int k);
double lsAdjDoseAmtF(rx_solving_options_ind *ind, int ni, int cmt, double amt, double t, double *y);
// why the time rows of f() cannot be used for the dose in place i into c, which a parameter moves (NULL: they can): f()
// jumps at the landing time t with a step covariate, the rows say so, or f() reads the time of another dose of the
// subject, which moves otherwise.  lhs: the blocks at t.  land: f() is read at the landing time
const char *rxAdjFTimeWhy(rx_solve *rx, rx_solving_options_ind *ind, int i, int ni, int c, double t, double *y,
                          const double *lhs, const double *lagRow, bool land);
// why an infusion that no window of rxAdjRecList serves cannot be reversed: a lag moves what its f() reads (NULL: not
// so)
const char *rxAdjInfTimeWhy(rx_solve *rx, rx_solving_options_ind *ind, int i);

// Whether a compartment-off record into c at (t, y) carries terms cvodesadj and
// abs do not reverse: c has a modeled lag time (a lagged dose that lands while
// c is off switches it on at a time that moves with it), or it ends a
// running infusion (running) into c whose rate, duration or f() depends on a
// sensitivity parameter.  The blocks are read at the record's own state.
static inline bool rxAdjOffRefused(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, double t,
                                   const double *y, int c, int nBase, int np, int eff, bool running) {
  if (op->adjDlagOff < 0 && (!running || (op->adjDfOff < 0 && op->adjDrateOff < 0))) return false;
  std::vector<double> a(eff, 0.0);
  std::copy(y, y + nBase, a.begin());
  calc_lhs(cSub, t, a.data(), ind->lhs);
  for (int p = 0; p < np; ++p) {
    if (op->adjDlagOff >= 0 && ind->lhs[op->adjDlagOff + c * np + p] != 0.0) return true;
    if (!running) continue;
    if (op->adjDfOff >= 0 && ind->lhs[op->adjDfOff + c * np + p] != 0.0) return true;
    for (int d = 0; op->adjDrateOff >= 0 && d < 2; ++d)
      if (rxAdjDrateRow(op, ind->lhs, nBase, np, c, d == 1)[p] != 0.0) return true;
  }
  return false;
}

#endif // RXODE2_ADJRECCTX_H
