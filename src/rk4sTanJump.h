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
    int pre = -1, post = -1, last = 0;   // the snapshots before and after it; the last one applied at its time
    // the state and the input rates before (y, ir) and after it (z, ia); its dF block
    std::vector<double> y, z, ir, ia, F;
    std::vector<Memo> memo;
  };

  rx_solve *rx; rx_solving_options *op; rx_solving_options_ind *ind;
  int cSub, eff, nBase, np, nSet = 1;
  t_dydt dydt;
  bool on;                          // the records of this solve go through the list
  bool rows;                        // it has a dosing modifier (without `on`: only the steady states use the list)
  bool left = false;                // (see leave())
  rxAdjRecList jl;
  rxAdjRecCtx cx;
  std::vector<Rec> rec, pushed;     // per entry of the list (jl.R); during the solve the pushed doses apart
  rxAdjLog hits;                    // the doses and resets the solve applied
  std::unique_ptr<rxAdjLog::On> log;
  // per dosing record or pushed dose: the first step after it, and how many of them were applied by then
  std::vector<std::pair<size_t, size_t> > marks;
  std::vector<int> onOf;            // (rk4sOnOf)
  std::vector<int> segAt;           // per step, the part of the solve it is in (rxAdjRecList::place())
  std::vector<const double *> slot; // the quadratures that have sums in the list (NULL: free)
  std::vector<double> A;
  std::vector<double> *lam = NULL; double *muP = NULL; int cur = -1;

  rk4sTanEng(rx_solve *rx_, rx_solving_options *op_, rx_solving_options_ind *ind_, int cSub_, int eff_, t_dydt dydt_,
             bool on_, bool rows_, const rxAdjTanLay &L) :
    rx(rx_), op(op_), ind(ind_), cSub(cSub_), eff(eff_), nBase(op_->adjNbase), np(op_->adjNp), dydt(dydt_),
    on(on_), rows(rows_),
    jl(rx_, op_, ind_, op_->adjNbase, L) {
    if (op->adjoint != 0) log.reset(new rxAdjLog::On(hits, ind));
    if (rows) cx.init(ind, op);
    for (int s = 0; L.on() && s < nBase; ++s) onOf.push_back(L.of(s));
    if (L.on()) rk4sOnOf = onOf.data();
  }
  rk4sTanEng(const rk4sTanEng &) = delete;
  ~rk4sTanEng() { rk4sOnOf = NULL; }
  // (whether the list is complete is known at the end of the solve only, see finish())
  bool leave() override { return left = on; }

  // ---- the solve: around the record in place i, or (-1 - j) the pushed dose j ----
  bool acts(int i) const { return rows && (i < 0 || !isObs(getEvid(ind, ind->ix[i]))); }
  void before(int i, const double *y) {
    if (!acts(i)) return;
    std::vector<Rec> &v = i < 0 ? pushed : rec;
    const size_t q = i < 0 ? -1 - i : i;
    if (v.size() <= q) rxMemResize(adjointSweep, v, std::max(q + 1, i < 0 ? q + 1 : (size_t)ind->n_all_times));
    rxMemAssign(adjointSweep, v[q].y, y, y + nBase); rxAdjAddPending(ind, v[q].y);
    rxMemAssign(adjointSweep, v[q].ir, ind->InfusionRate, ind->InfusionRate + nBase);
    v[q].pre = cx.snap();
  }
  // n0: where the record's own entries in doses begin
  void after(int i, const double *y, std::vector<rk4s_dose> &doses, size_t n0, size_t step) {
    if (!acts(i)) return;
    for (size_t q = n0; q < doses.size(); ++q) doses[q].rec = i < 0 ? ind->n_all_times - 1 - i : i;
    Rec &r = i < 0 ? pushed[-1 - i] : rec[i];
    rxMemAssign(adjointSweep, r.z, y, y + nBase); rxAdjAddPending(ind, r.z);
    rxMemAssign(adjointSweep, r.ia, ind->InfusionRate, ind->InfusionRate + nBase);
    r.post = cx.snap();
    if (!on) return;
    marks.push_back({step, hits.hits.size()});
    rk4s_dose d; d.step = step; d.cmt = -1; d.amt = 0.0; d.type = 13; d.src = i; d.n0 = n0;
    doses.push_back(d);
  }
  // what the steady-state solve of the record in place i did (NULL: it is none, or gave no infusion)
  const rxAdjHit *ssNow(int i) const {
    const rxAdjHit *h = hits.hits.empty() ? NULL : &hits.hits.back();
    return h != NULL && h->raw == ind->ix[i] && h->push1 >= 0 && h->ss.rateOn > 0.0 && h->ss.ii > 0.0 ? h : NULL;
  }
  // the entry of the list that stands for the record or pushed dose of d, whose own entries go away (own = false)
  int entryOf(const rk4s_dose &d, bool &own) const {
    const int n = ind->n_all_times, i = d.src < 0 ? n - 1 - d.src : d.src;
    own = !jl.takes(i);
    if (!jl.winOk || d.src < 0) { own = own && !jl.winOk; return i; }
    const int ev = getEvid(ind, ind->ix[i]);
    int wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
    // a reset and a steady state are the engine's; what the latter ends or starts are entries behind those of the
    // solve (the first one of them stands for all, see reverse())
    own = ev == 3 || rxAdjIsSs(wh0);
    for (int e = n + (int)pushed.size(); own && ev != 3 && e < (int)jl.R.size(); ++e)
      if (jl.R[e].src == i && !jl.R[e].per) return e;
    return i;
  }
  // the entries q to d of a steady-state record that lands later as a whole: ss = 1 has the shift of its steady state
  // (rxAdjPer); ss = 2 has an entry of the list for each of its two sides
  void whole(rk4s_dose *q, const rk4s_dose *d) {
    const rxAdjPer *Q = jl.perAt(d->src);
    for (; Q != NULL && Q->whole && q != d; ++q) {
      if (q->type == 8) q->shifted = Q->sh >= 0;
      if (q->type == 10 && Q->out >= 0) { q->out = Q->out; q->src = d->src; q->ssLag = false; }
      if (q->type == 9 && Q->out >= 0) q->type = -1;   // (the start of its infusion: in those two)
    }
  }
  // takes what the list serves, or the solve did not apply, out of the engine's own records
  void take(std::vector<rk4s_dose> &doses, std::vector<rk4s_infus> &infus) {
    for (rk4s_dose &d : doses) {
      if (d.type != 13) continue;
      if (jl.winOk) whole(&doses[d.n0], &d);
      bool own; d.src = entryOf(d, own);
      if (!own) for (rk4s_dose *q = &doses[d.n0]; q != &d; ++q) q->type = -1;
      if (!jl.takes(d.src) || jl.R[d.src].half) d.type = -1;
    }
    if (jl.winOk) infus.clear();
  }
  // the states of the entries, in the order of the list
  void entries() {
    const size_t n = ind->n_all_times;
    rxMemResize(adjointSweep, rec, n);
    rxMemResize(adjointSweep, pushed, ind->extraDoseN[0]);
    std::move(pushed.begin(), pushed.end(), std::back_inserter(rec));
    // (the end of an infusion at a steady-state dose: right after it)
    for (size_t e = rec.size(); e < jl.R.size(); ++e) {
      Rec r = rec[jl.R[e].src]; r.y = r.z; r.pre = r.post;
      rec.push_back(r);
    }
    for (size_t i = 0; i < rec.size(); ++i) rec[i].last = (int)i;
    int l = -1;   // the one after it
    for (size_t q = jl.order.size(); q-- > 0;) {
      const int i = jl.order[q];
      if (rec[i].z.empty()) continue;
      // (the solve goes on after a reset, also to a dose of the same time)
      const bool reset = i < (int)n && getEvid(ind, ind->ix[i]) == 3;
      if (!reset && l >= 0 && fabs(jl.R[l].t - jl.R[i].t) <= 1e-8) rec[i].last = rec[l].last;
      l = i;
    }
  }
  // the end of the solve, of nStep steps: makes the list.  Returns why the subject cannot be served (NULL: it can)
  const char *finish(size_t nStep, std::vector<rk4s_dose> &doses, std::vector<rk4s_infus> &infus) {
    log.reset();
    if (rows) jl.build(hits, eff, on); else jl.periods(hits);
    if (!on) return ssOnly();
    if (jl.bad != NULL) return jl.bad;
    if (!jl.winOk && left) return
        "a dose pushed by the model during the solve next to a cancelled or lagged steady-state infusion";
    entries();
    for (int i : jl.order)   // (after the last one that was applied at a time)
      if (jl.winOk && rec[i].last == i && !rec[i].ia.empty() && !jl.ratesAt(jl.R[i].seq + 1, rec[i].ia))
        return jl.badRate;
    take(doses, infus);
    table();
    windows(nStep);
    return jl.declined();
  }
  // a solve whose records do not go through the list: only its steady states do
  const char *ssOnly() {
    if (rows) {
      if (!jl.P.empty() && jl.bad != NULL) return jl.bad;
      entries();
      if (!jl.P.empty()) table();
      if (const char *why = jl.flatTime()) return why;
    }
    return !jl.L.on() || rxAdjPlainDoses(ind) ? NULL :
      "a dose pushed by the model during the solve moves the eta tangents";
  }
  void table() {
    if (op->adjDlagOff >= 0) jl.lag.build(ind, op, nBase, np, jl.L.ns, jl.L.nP,
                                              [&](double t, int i) -> const double * {
      stateAfter(i);
      calc_lhs(cSub, t, A.data(), ind->lhs);
      return ind->lhs + op->adjDlagOff;
    });
    jl.read(*this);
  }
  void windows(size_t nStep) {
    if (jl.live.empty()) return;
    rxMemAssign(adjointSweep, segAt, nStep, 0);
    for (size_t m = 0; m < marks.size(); ++m)
      for (size_t n = marks[m].first; n < (m + 1 < marks.size() ? marks[m + 1].first : nStep); ++n)
        segAt[n] = jl.place(marks[m].second);
    rxMemAssign(adjointSweep, inWin, nStep, 0);
    for (size_t n = 0; n < nStep; ++n) inWin[n] = jl.enter(segAt[n]);
  }

  // ---- the sweep of one set ----
  void select(const std::vector<double> &mu) {   // its sums in the list
    if ((size_t)jl.set0 < slot.size() && slot[jl.set0] == mu.data()) return;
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
    lam = &lam_; muP = mu_.data();
    // (a steady state can add two entries, the end of an infusion and the next start: entryOf() has the first)
    int e = i;
    // (a caller that reads the outputs before the sweep has cleared the subject's own count of pushed doses)
    if (i >= (int)ind->n_all_times + (int)pushed.size() && !jl.R[i].per)
      while (e + 1 < (int)jl.R.size() && jl.R[e + 1].src == jl.R[i].src && !jl.R[e + 1].per) ++e;
    for (; e >= i; --e) {
      cur = e;
      std::vector<double> y = rec[e].z;
      jl.reverse(*this, e, jl.R[e].t, y);
    }
  }
  // the entry i of a steady state's interval (rec: the recorded interval, e: its states)
  const rk4s_rec *perR = NULL; const rxAdjPerRec::Ev *pe = NULL;
  void perReverse(const rk4s_rec &r, const rxAdjPerRec::Ev &e, int i, std::vector<double> &lam_,
                  std::vector<double> &mu_) {
    lam = &lam_; muP = mu_.data(); cur = i; perR = &r; pe = &e;
    std::vector<double> y = e.z;
    jl.reverse(*this, i, e.t, y);
    pe = NULL;
  }
  bool isOff(int s) const { return !rk4sIsOn(ind, s); }   // (while an interval is recorded: the flags of its solve)
  void jac(double t, const std::vector<double> &y, std::vector<double> &J) {
    rxMemAssign(adjointSweep, J, (size_t)nBase * (nBase + np), 0.0);
    std::vector<double> a(eff, 0.0);
    rk4s_eval_jac(cSub, t, y.data(), nBase, np, op->adjFxOff, op->adjFpOff, a.data(), eff, ind, &J[0],
                  &J[(size_t)nBase * nBase]);
  }
  void quad(size_t n, const double *w, std::vector<double> &mu) override {
    select(mu);
    jl.enter(segAt[n]);
    jl.quad(1.0, 1, [&](int, int s) { return w[s]; });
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
  void before(int i, std::vector<double> &y) const { y = pe != NULL ? pe->y : rec[i].y; }
  void after(int i, std::vector<double> &y) const { y = rec[rec[i].last].z; }
  bool isOff(int i, int s, bool post) const {
    if (pe == NULL) return cx.off(post ? rec[i].post : rec[i].pre, jl.L.of(s));
    const double *on = adjSsOnAt(perR->ssIdx);
    return on != NULL && on[jl.L.of(s)] == 0.0;
  }
  // runs g with the record of entry i current and snapshot k (on flags, dose history) on the subject
  template <class G> void at(int i, int k, G &&g) {
    const rxReadAt rd(ind, jl.srcOf(i));
    const int ev0 = ind->_atEventTime;
    cx.apply(k);
    g();
    cx.restore();
    ind->_atEventTime = ev0;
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
    if (pe != NULL) { std::copy_n(pe->f.begin(), nBase, out); return; }
    const std::vector<double> &r = once(i, post, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(y, y + nBase, A.begin());
      rxMemAssign(adjointSweep, o, eff, 0.0);
      std::vector<double> ir(ind->InfusionRate, ind->InfusionRate + nBase);
      std::copy(rec[i].ir.begin(), rec[i].ir.end(), ind->InfusionRate);
      if (const rxAdjPer *Q = jl.R[i].per ? jl.perAt(jl.R[i].src) : NULL) {   // (what an ss = 2 record leaves)
        std::fill_n(ind->InfusionRate, nBase, 0.0);
        jl.perRates(*Q, Q->nSh, ind->InfusionRate);
      }
      int neq[2] = {eff, cSub};
      at(i, post ? rec[i].post : rec[i].pre, [&] { const rxAdjRhsAt rhs(t); dydt(neq, t, A.data(), o.data()); });
      std::copy(ir.begin(), ir.end(), ind->InfusionRate);
      for (int s = 0; s < nBase; ++s) if (isOff(i, s, post)) o[s] = 0.0;
    });
    std::copy(r.begin(), r.begin() + nBase, out);
  }
  // J: the rows f_x of every state, then the rows f_p
  void jac(double t, const double *y, std::vector<double> &J) {
    const size_t nx = (size_t)nBase * nBase;
    if (pe != NULL) { J = std::equal(y, y + nBase, pe->y.begin()) ? pe->J0 : pe->J1; return; }
    J = once(cur, 2, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, o, nx + (size_t)nBase * np, 0.0);
      rxMemAssign(adjointSweep, A, eff, 0.0);
      at(cur, rec[cur].post, [&] {
        const rxAdjRhsAt rhs(t);
        rk4s_eval_jac(cSub, t, y, nBase, np, op->adjFxOff, op->adjFpOff, A.data(), eff, ind, &o[0], &o[nx]); });
      for (int s = 0; s < nBase; ++s) if (isOff(cur, s, true)) {   // (held in the solve)
        std::fill_n(&o[(size_t)s * nBase], nBase, 0.0);
        std::fill_n(&o[nx + (size_t)s * np], np, 0.0);
      }
    });
  }
  template <class Fn> void eachJ(const std::vector<double> &J, int s, Fn &&fn) const {
    const double *x = &J[(size_t)s * nBase], *p = &J[(size_t)nBase * nBase + (size_t)s * np];
    for (int j = 0; j < nBase; ++j) if (x[j] != 0.0) fn(j, x[j]);
    for (int j = 0; j < np; ++j) if (p[j] != 0.0) fn(nBase + j, p[j]);
  }
  // the state after all records at the time of record i, into A
  void stateAfter(int i) {
    rxMemAssign(adjointSweep, A, eff, 0.0);
    std::copy(rec[rec[i].last].z.begin(), rec[rec[i].last].z.end(), A.begin());
  }
  const double *histOf(int i) const override { return jl.historyOf(i); }
  const double *tab(int i, double, double t, const double *h, int rhs) override {
    stateAfter(i);
    at(i, rec[rec[i].last].post, [&] {
      const rxAdjCovStepScope none(t, 0.0);   // (at the record, not inside the step being reversed)
      const rxAdjHistAt hs(ind, h);
      if (rhs == 2) ind->recCovPos = jl.srcOf(i) + 1;
      if (rhs) { calc_lhs(cSub, t, A.data(), ind->lhs); return; }
      const rxDoseReadAt rd(ind, jl.srcOf(i));
      calc_lhs(cSub, t, A.data(), ind->lhs); });
    return ind->lhs;
  }
  const double *tabAt(double t, const double *y) {
    rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(y, y + nBase, A.begin());
    if (pe != NULL) {
      rk4sNewindScope _ni(ind, *perR);
      if (jl.landed) { ind->recCovPos = 0; ind->ssTime = NA_REAL; }
      calc_lhs(cSub, t, A.data(), ind->lhs);
      return ind->lhs;
    }
    at(cur, rec[cur].post, [&] { const rxAdjRhsAt rhs(t); calc_lhs(cSub, t, A.data(), ind->lhs); });
    return ind->lhs;
  }
  template <class G> void during(int i, G &&g) { at(i, rec[rec[i].last].post, g); }
  // the dF block of record i at its landing time, kept; its dlag block as the solve read alag()
  const double *F(int i) override {
    std::vector<double> &b = rec[i].F;
    if (op->adjDfOff < 0) return NULL;
    if (b.empty()) {
      const double *l = tab(i, jl.R[i].t, jl.R[i].t, histOf(i), 0) + op->adjDfOff;
      rxMemAssign(adjointSweep, b, l, l + (size_t)nBase * np);
    }
    return b.data();
  }
  const double *L(int i) const { return op->adjDlagOff < 0 ? NULL : jl.lag.at(jl.srcOf(i)); }
};
#endif
