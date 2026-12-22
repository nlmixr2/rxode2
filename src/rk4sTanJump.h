// The one-step methods as an engine of the dosing records' reverse (adjTanJump.h): the state, input rates, on flags and
// dose history around each record, kept by the solve, and the costate of the set being reversed.  What a record does,
// and the reverse of it, is in rxAdjRecList only.  Every method of ind_rk4s_0 uses it: the sweeps meet it as type 13
// entries of the dose records (rk4sApplyEventJumps), in the step's infusion forcing (rk4sInfusMaps) and at their end.
// Included once, by rk4s.cpp.
#ifndef RK4S_TAN_JUMP_H
#define RK4S_TAN_JUMP_H

struct rk4sTanEng : rk4sTan {
  // an evaluation at a record: every set of a sweep (and every pass) asks for the same ones
  struct Memo { int what; double t; std::vector<double> y, out; };
  struct Rec {
    int pre = -1, post = -1, last = 0;   // the snapshots before and after it; the last record at its time
    std::vector<double> y, z, ir, F, L;  // the state before and after it, the input rates before it; its table blocks
    std::vector<Memo> memo;
  };

  rx_solve *rx; rx_solving_options *op; rx_solving_options_ind *ind;
  int cSub, eff, nBase, np, nSet = 1;
  t_dydt dydt;
  bool on;                          // the records of this solve go through the list
  bool left = false;                // (see leave())
  rxAdjRecList jl;
  rxAdjRecCtx cx;
  std::vector<Rec> rec;
  std::vector<int> onOf;            // (rk4sOnOf)
  std::vector<double> segT;         // per step, the time of the record its interval starts at
  std::vector<char> inWin;          // per step, whether an infusion that a parameter moves runs
  std::vector<const double *> slot; // the quadratures that have sums in the list (NULL: free)
  std::vector<double> A;
  std::vector<double> *lam = NULL; double *muP = NULL; int cur = -1;

  rk4sTanEng(rx_solve *rx_, rx_solving_options *op_, rx_solving_options_ind *ind_, int cSub_, int eff_, t_dydt dydt_,
             bool on_, const rxAdjTanLay &L) :
    rx(rx_), op(op_), ind(ind_), cSub(cSub_), eff(eff_), nBase(op_->adjNbase), np(op_->adjNp), dydt(dydt_), on(on_),
    jl(rx_, op_, ind_, op_->adjNbase, L) {
    if (on) cx.init(ind, op);
    for (int s = 0; L.on() && s < nBase; ++s) onOf.push_back(L.of(s));
    if (L.on()) rk4sOnOf = onOf.data();
  }
  rk4sTanEng(const rk4sTanEng &) = delete;
  ~rk4sTanEng() { rk4sOnOf = NULL; }
  // (whether the list takes the subject's infusions is known for sure at the end of the solve only, see finish())
  bool leave() override {
    if (!on) return false;
    for (int i = 0; i < ind->n_all_times; ++i) {
      int ev = getEvid(ind, i), wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
      if (isDose(ev) && rxAdjRecList::isSs(wh0)) return false;
    }
    return left = true;
  }

  // ---- the solve: around record i ----
  void before(int i, const double *y) {
    if (!on || isObs(getEvid(ind, ind->ix[i]))) return;
    if ((int)rec.size() < ind->n_all_times) rec.resize(ind->n_all_times);
    rec[i].y.assign(y, y + nBase); rxAdjAddPending(ind, rec[i].y);
    rec[i].ir.assign(ind->InfusionRate, ind->InfusionRate + nBase);
    rec[i].pre = cx.snap();
  }
  // n0: where the record's own entries in doses begin
  void after(int i, const double *y, std::vector<rk4s_dose> &doses, size_t n0, size_t step) {
    if (!on || isObs(getEvid(ind, ind->ix[i]))) return;
    rec[i].z.assign(y, y + nBase); rxAdjAddPending(ind, rec[i].z);
    rec[i].post = cx.snap();
    rk4s_dose d; d.step = step; d.cmt = -1; d.amt = 0.0; d.type = 13; d.src = i; d.n0 = n0;
    doses.push_back(d);
  }
  // takes what the list serves out of the engine's own records
  void take(std::vector<rk4s_dose> &doses, std::vector<rk4s_infus> &infus) const {
    for (rk4s_dose &d : doses) {
      if (d.type != 13) continue;
      if (jl.takes(d.src)) for (rk4s_dose *q = &doses[d.n0]; q != &d; ++q) q->type = -1;
      else d.type = -1;
    }
    if (jl.winOk) infus.clear();
  }
  void setLast() {
    const int n = (int)rec.size();
    auto when = [&](int i) { return ind->timeThread[ind->ix[i]]; };
    for (int i = n, l = n; i-- > 0;) {   // (l: the last one seen, of the records that act)
      if (rec[i].z.empty()) continue;
      rec[i].last = l < n && fabs(when(l) - when(i)) <= 1e-8 ? rec[l].last : i;
      l = i;
    }
  }
  // the end of the solve: makes the list.  Returns why the subject cannot be served (NULL: it can)
  const char *finish(const std::vector<size_t> &boundary, std::vector<rk4s_dose> &doses,
                     std::vector<rk4s_infus> &infus) {
    if (!on) return NULL;
    rec.resize(ind->n_all_times);
    jl.build(eff, rxNewindFirst(ind) == 2);
    if (!jl.winOk && left) return "a dose pushed by the model during the solve next to a cancelled infusion";
    take(doses, infus);
    setLast();
    jl.read(*this);
    windows(boundary);
    return jl.declined(*this);
  }
  void windows(const std::vector<size_t> &boundary) {
    if (jl.live.empty()) return;
    for (int i = 1; i < ind->n_all_times; ++i)
      rxMemResize(adjointSweep, segT, boundary[i], ind->timeThread[ind->ix[i - 1]]);
    rxMemAssign(adjointSweep, inWin, segT.size(), 0);
    for (size_t n = 0; n < segT.size(); ++n)
      for (int w : jl.live) if (segT[n] >= jl.W[w].t0 - 1e-8 && segT[n] < jl.W[w].t1 - 1e-8) inWin[n] = 1;
  }

  // ---- the sweep of one set ----
  void select(const std::vector<double> &mu) {   // its sums in the list
    size_t q = std::find(slot.begin(), slot.end(), mu.data()) - slot.begin();
    if (q == slot.size()) {
      q = std::find(slot.begin(), slot.end(), (const double *)NULL) - slot.begin();
      if (q == slot.size()) slot.push_back(NULL);
      slot[q] = mu.data();
      jl.open((int)q);
    }
    jl.set0 = (int)q;
  }
  void reverse(int i, std::vector<double> &lam_, std::vector<double> &mu_) override {
    select(mu_);
    lam = &lam_; muP = mu_.data(); cur = i;
    std::vector<double> y = rec[i].z;
    jl.reverse(*this, i, jl.R[i].t, y);
  }
  bool forces(size_t n) const override { return n < inWin.size() && inWin[n]; }
  void quad(size_t n, const double *w, std::vector<double> &mu) override {
    if (!forces(n)) return;
    select(mu);
    jl.quad(segT[n], 1.0, 1, [&](int, int s) { return w[s]; });
  }
  void close(std::vector<double> &mu) override {
    const size_t q = std::find(slot.begin(), slot.end(), mu.data()) - slot.begin();
    if (q == slot.size()) return;
    jl.set0 = 0; jl.close((int)q, mu.data());
    slot[q] = NULL;
  }

  // ---- the engine's members (described in adjTanJump.h) ----
  double val(int, int s) const { return (*lam)[s]; }
  double *mu(int) const { return muP; }
  void mapX(int c, double g) {
    (*lam)[c] *= g;
    for (int a = 0; c < jl.L.ns && a < jl.L.nA; ++a) (*lam)[jl.L.T(a, c)] *= g;
  }
  void addX(const double *d) { for (int j = 0; j < jl.L.ns; ++j) (*lam)[j] += d[j]; }
  void before(int i, std::vector<double> &y) const { y = rec[i].y; }
  void after(int i, std::vector<double> &y) const { y = rec[rec[i].last].z; }
  bool isOff(int i, int s, bool post) const { return cx.off(post ? rec[i].post : rec[i].pre, jl.L.of(s)); }
  // runs g with record i current and snapshot k (on flags, dose history) on the subject
  template <class G> void at(int i, int k, G &&g) {
    const int idx0 = ind->idx, ni0 = ind->_newind, ev0 = ind->_atEventTime;
    ind->idx = i; ind->_newind = jl.ni(i);
    cx.apply(k);
    g();
    cx.restore();
    ind->idx = idx0; ind->_newind = ni0; ind->_atEventTime = ev0;
  }
  // the evaluation what of record i at (t, y) that eval(out) makes, once
  template <class G> const std::vector<double> &once(int i, int what, double t, const double *y, G &&eval) {
    std::vector<Memo> &memo = rec[i].memo;
    for (const Memo &m : memo)
      if (m.what == what && m.t == t && std::equal(m.y.begin(), m.y.end(), y)) return m.out;
    memo.push_back({what, t, std::vector<double>(y, y + nBase), std::vector<double>()});
    eval(memo.back().out);
    return memo.back().out;
  }
  void f(int i, bool post, double t, const double *y, double *out) {
    const std::vector<double> &r = once(i, post, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(y, y + nBase, A.begin());
      rxMemAssign(adjointSweep, o, eff, 0.0);
      std::vector<double> ir(ind->InfusionRate, ind->InfusionRate + nBase);
      std::copy(rec[i].ir.begin(), rec[i].ir.end(), ind->InfusionRate);
      int neq[2] = {eff, cSub};
      at(i, post ? rec[i].post : rec[i].pre, [&] { dydt(neq, t, A.data(), o.data()); });
      std::copy(ir.begin(), ir.end(), ind->InfusionRate);
      for (int s = 0; s < nBase; ++s) if (isOff(i, s, post)) o[s] = 0.0;
    });
    std::copy(r.begin(), r.begin() + nBase, out);
  }
  // J: the rows f_x of every state, then the rows f_p
  void jac(double t, const double *y, std::vector<double> &J) {
    const size_t nx = (size_t)nBase * nBase;
    J = once(cur, 2, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, o, nx + (size_t)nBase * np, 0.0);
      rxMemAssign(adjointSweep, A, eff, 0.0);
      at(cur, rec[cur].post, [&] {
        rk4s_eval_jac(cSub, t, y, nBase, np, op->adjFxOff, op->adjFpOff, A.data(), eff, ind, &o[0], &o[nx]); });
    });
  }
  template <class Fn> void eachJ(const std::vector<double> &J, int s, Fn &&fn) const {
    const double *x = &J[(size_t)s * nBase], *p = &J[(size_t)nBase * nBase + (size_t)s * np];
    for (int j = 0; j < nBase; ++j) if (x[j] != 0.0) fn(j, x[j]);
    for (int j = 0; j < np; ++j) if (p[j] != 0.0) fn(nBase + j, p[j]);
  }
  const double *tab(int i, int hist, double, double t) {
    const int r = rec[i].last;
    rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(rec[r].z.begin(), rec[r].z.end(), A.begin());
    at(i, hist < 0 ? rec[r].post : rec[hist].pre, [&] { calc_lhs(cSub, t, A.data(), ind->lhs); });
    return ind->lhs;
  }
  // a block of the table of record i, kept: at its landing time, or as alag() is read
  const double *block(int i, std::vector<double> &b, int off, int hist, double t) {
    if (off < 0) return NULL;
    if (b.empty()) { const double *l = tab(i, hist, t, t) + off; b.assign(l, l + (size_t)nBase * np); }
    return b.data();
  }
  const double *F(int i) { return block(i, rec[i].F, op->adjDfOff, -1, jl.R[i].t); }
  const double *L(int i) { return block(i, rec[i].L, op->adjDlagOff, rxAdjLagRec(ind, i), NA_REAL); }
};
#endif
