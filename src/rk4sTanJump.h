// The one-step methods as an engine of the dosing records' reverse (adjTanJump.h): the state, input rates, on flags and
// dose history around each record, kept by the solve, and the costate of the set being reversed.  What a record does,
// and the reverse of it, is in rxAdjRecList only.  Every method of ind_rk4s_0 uses it: the sweeps meet it as type 13
// entries of the dose records (rk4sApplyEventJumps), in the step's infusion forcing (rk4sInfusMaps) and at their end.
// Included once, by rk4s.cpp.
#ifndef RK4S_TAN_JUMP_H
#define RK4S_TAN_JUMP_H

// The pair rows of a one-step sweep: the rule of the records (rxAdjPairRule) and the companion's second derivatives.
// Every sum of a sweep has its pair row behind the gradient (rk4sPairLen()).  H: the second-derivative entries at
// (t, y)
struct rk4sTanEng;
struct rk4sPairs : rxAdjPairs {
  int npr = 0;
  size_t nH = 0;
  virtual void start(rk4sTanEng &E) = 0;                              // the terms of the list
  virtual void finish(double *row) = 0;                               // the end of a sweep
  virtual void reverse(rk4sTanEng &E, int i, double t, const std::vector<double> &y) = 0;   // entry i, before the list
  virtual void feed(std::vector<double> &lam) const = 0;              // ... and after it
  virtual void close(int q, int k, double *row) const = 0;            // the infusion q
  virtual int own(int s) const = 0;                                   // the model state a tangent belongs to
  virtual const double *eval(double t, const double *y) = 0;          // H, also of what is only there on request
  virtual void quad(const double *y, const double *H, const double *w, double sc, double *row) = 0;
  virtual void jt(const double *w, double *out) const = 0;            // J'w at the last eval()
  // the outputs' second derivatives with the output seeds sd, the initial values' with the costate lam
  virtual void out(const double *y, const double *H, const double *sd, double *row) = 0;
  virtual void ini(const double *y, const double *H, const double *lam, double *row) = 0;
};
static thread_local rk4sTanEng *rk4sPairCur = NULL;   // the engine of the sweep under way, when it has pair rows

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
  rxAdjTanRecs tan;                 // (with pair rows)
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
  std::unique_ptr<rk4sPairs> pairs;            // the second-order rows (NULL: none)
  const rk4s_rec *recM = NULL;                 // the steps of the solve
  std::vector<std::pair<int, rksTableau> > tabs;   // the methods they were taken with (the first one: the solve's)

  rk4sTanEng(rx_solve *rx_, rx_solving_options *op_, rx_solving_options_ind *ind_, int cSub_, int eff_, t_dydt dydt_,
             bool on_, bool rows_, const rxAdjTanLay &L, bool pair) :
    rx(rx_), op(op_), ind(ind_), cSub(cSub_), eff(eff_), nBase(op_->adjNbase), np(op_->adjNp), dydt(dydt_),
    on(on_ || pair), rows(rows_ || pair),   // (the pair rows need every record)
    jl(rx_, op_, ind_, op_->adjNbase, L) {
    if (op->adjoint != 0) log.reset(new rxAdjLog::On(hits, ind));
    if (rows) cx.init(ind, op);
    for (int s = 0; L.on() && s < nBase; ++s) onOf.push_back(L.of(s));
    if (L.on()) rk4sOnOf = onOf.data();
  }
  rk4sTanEng(const rk4sTanEng &) = delete;
  ~rk4sTanEng() { rk4sOnOf = NULL; rk4sPairCur = NULL; }
  // false: there are none
  bool setPairs(rk4sPairs *p, const rk4s_rec *r, const rksTableau &T) {
    pairs.reset(p); recM = r; rosOn = p != NULL;
    if (p == NULL) return false;
    tabs.push_back({-1, T});
    for (int s = 0; s < nBase; ++s) onOf.push_back(p->own(s));
    rk4sOnOf = onOf.data(); rk4sPairCur = this;
    return true;
  }
  int of(int s) const { return onOf.empty() ? s : onOf[s]; }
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
  // the entries q to d of a steady-state record that lands later as a whole: the list has an entry for each of its two
  // sides (the one of the state that ss = 1 leaves is in its steady state: rxAdjPer)
  void whole(rk4s_dose *q, const rk4s_dose *d) {
    const rxAdjPer *Q = jl.perAt(d->src);
    for (; Q != NULL && Q->whole && q != d; ++q) {
      if (q->type == 8 && Q->sh >= 0) { q->src = d->src; q->ssLag = false; }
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
  // the records of the tangents themselves
  void ownRecs() {
    for (int i = 0; i < ind->n_all_times; ++i) {
      const int ev = getEvid(ind, ind->ix[i]);
      int wh, c, wh100, whI, wh0; getWh(ev, &wh, &c, &wh100, &whI, &wh0);
      if (!isDose(ev) || !jl.skips(c) || c >= nBase || rec[i].y.empty()) continue;
      tan.i.push_back(i); tan.y.push_back(rec[i].y[c]);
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
    if (pairs != NULL) {
      pairs->start(*this); jl.pairs = pairs.get();
      ownRecs();
    }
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
    if (jl.live.empty() && pairs == NULL) return;
    rxMemAssign(adjointSweep, segAt, nStep, 0);
    for (size_t m = 0; m < marks.size(); ++m)
      for (size_t n = marks[m].first; n < (m + 1 < marks.size() ? marks[m + 1].first : nStep); ++n)
        segAt[n] = jl.place(marks[m].second);
    rxMemAssign(adjointSweep, inWin, nStep, 0);
    for (size_t n = 0; n < nStep; ++n) inWin[n] = jl.enter(segAt[n]) || pairs != NULL;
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
    while (jl.adds(i) && jl.adds(e + 1) && jl.R[e + 1].src == jl.R[i].src) ++e;
    for (; e >= i; --e) {
      cur = e;
      one(e, jl.R[e].t, rec[e].z);
    }
  }
  // the entry i of a steady state's interval (rec: the recorded interval, e: its states)
  const rk4s_rec *perR = NULL; const rxAdjPerRec::Ev *pe = NULL;
  void perReverse(const rk4s_rec &r, const rxAdjPerRec::Ev &e, int i, std::vector<double> &lam_,
                  std::vector<double> &mu_) {
    lam = &lam_; muP = mu_.data(); cur = i; perR = &r; pe = &e;
    one(i, e.t, e.z);
    pe = NULL;
  }
  void one(int i, double t, std::vector<double> y) {
    const bool pr = pairs != NULL && pairs->on(i);
    if (pr) pairs->reverse(*this, i, t, y);
    jl.reverse(*this, i, t, y);
    if (pr) pairs->feed(*lam);
  }
  // ---- the pair rows of the steps ----
  const rksTableau &tableau(const rk4s_rec &r, size_t n) {
    if (!r.composite) return tabs[0].second;
    for (const std::pair<int, rksTableau> &t : tabs) if (t.first == r.method[n]) return t.second;
    tabs.push_back({r.method[n], rksGetTableau(r.method[n])});
    return tabs.back().second;
  }
  static const double *stageState(const rk4s_rec &r, size_t n, int i, int s, int nB) {
    return r.composite ? &r.a[r.aOff[n] + (size_t)i * nB] : &r.a[(n * s + i) * (size_t)nB];
  }
  // H at stage i of step n of r, kept for the other sets and costates (keep: the last step only)
  std::vector<std::vector<double> > Hk; const rk4s_rec *Hr = NULL; std::vector<double> Ht; size_t HrN = (size_t)-1;
  const double *stageH(const rk4s_rec &r, size_t n, int i, double t, const double *y) {
    const bool all = &r != recM;      // (an interval is transposed many times)
    const size_t N = all ? r.nStep() : 1, s = tabs[0].second.s, at = all ? n * s + i : (size_t)i;
    if (Hr != &r || (all ? Ht.empty() || Ht[0] != r.t0[0] || Hk.size() != N * s || HrN != r.nStep() : HrN != n)) {
      Hk.clear(); Hr = &r; HrN = all ? r.nStep() : n; rxMemAssign(adjointSweep, Ht, 1, r.t0[0]);
    }
    if (Hk.size() <= at) rxMemResize(adjointSweep, Hk, std::max(N * s, at + 1));
    if (Hk[at].empty()) {
      const double *H = pairs->eval(t, y);
      rxMemAssign(adjointSweep, Hk[at], H, H + pairs->nH);
    }
    return Hk[at].data();
  }
  // the subject as in step n of r: a step of the solve, or of a steady state's interval (its clock and on flags)
  struct StepAt {
    std::unique_ptr<rk4sNewindScope> ss; const rk4sStepScope at;
    const rxAdjCovStepScope in;   // (a step covariate at an end of the step has the value inside it)
    StepAt(const rk4sTanEng &E, const rk4s_rec &r, size_t n, double t) :
      ss(&r != E.recM ? new rk4sNewindScope(E.ind, r) : NULL), at(&r, n, E.ind, t), in(r.t0[n], r.h[n]) {}
  };
  void stagePair(const rk4s_rec &r, size_t n, int i, const double *w, std::vector<double> &mu) {
    const rksTableau &T = tableau(r, n);
    if (T.rosenbrock) return;         // (rosPair)
    const double t = rksStageT(T, ind, r.t0[n], T.c[i], r.h[n]), *y = stageState(r, n, i, T.s, nBase);
    const StepAt at(*this, r, n, t);
    pairs->quad(y, stageH(r, n, i, t, y), masked(w), 1.0, mu.data() + np);
  }
  std::vector<double> wM;
  const double *masked(const double *w) {   // (a compartment that is off keeps its value)
    rxMemAssign(adjointSweep, wM, w, w + nBase);
    for (int s = 0; s < nBase; ++s) if (!rk4sIsOn(ind, s)) wM[s] = 0.0;
    return wM.data();
  }
  // the rates F of the states z at time t of step n, with the infusions that run there (Q: nRun of that interval's)
  void rates(size_t n, double t, const std::vector<double> &z, const rxAdjPer *Q, int nRun, std::vector<double> &F) {
    std::vector<double> ir(ind->InfusionRate, ind->InfusionRate + nBase);
    std::fill(ind->InfusionRate, ind->InfusionRate + nBase, 0.0);
    rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(z.begin(), z.end(), A.begin());
    rxMemAssign(adjointSweep, F, eff, 0.0);
    int neq[2] = {eff, cSub};
    dydt(neq, t, A.data(), F.data());
    std::copy(ir.begin(), ir.end(), ind->InfusionRate);
    if (Q != NULL && Q->win >= 0) pairs->input(Q->win, nRun, F.data());
    if (Q == NULL) jl.eachRun(segAt[n], [&](int q) { pairs->input(q, 1, F.data()); });
    for (int s = 0; s < nBase; ++s) if (!rk4sIsOn(ind, s)) F[s] = 0.0;
  }
  // A Rosenbrock step has the derivative of J in its stages, which for the pair rows would be a third derivative of the
  // model: D2f[W_a, W_b] is an input of the step instead, the quadratic through its values at the start, the middle and
  // the end, with the weights that the stages gave them (rosStage(), which stay bounded in a stiff step).  Q: the step
  // is of that interval, with nRun of its infusions
  void rosPair(const rk4s_rec &r, size_t n, std::vector<double> &mu, const rxAdjPer *Q = NULL, int nRun = 0) {
    const rksTableau &T = tableau(r, n);
    if (!T.rosenbrock || rosV.empty()) return;
    const double h = r.h[n], t0 = r.t0[n], *k = r.composite ? &r.k[r.kOff[n]] : &r.k[(n * T.s) * (size_t)nBase];
    const StepAt at(*this, r, n, t0);
    const double *y0 = stageState(r, n, 0, T.s, nBase);
    std::vector<double> y1(y0, y0 + nBase), ym(nBase);
    for (int i = 0; i < T.s; ++i) for (int s = 0; s < nBase; ++s) y1[s] += T.b[i] * k[(size_t)i * nBase + s];
    rosMid(n, T, t0, h, k, y0, y1, Q, nRun, ym);
    const double *z[3] = {y0, ym.data(), y1.data()}, x[3] = {rksStageT(T, ind, t0, 0, h), t0 + 0.5 * h,
      rksStageT(T, ind, t0, 1, h)};
    for (int e = 0; e < 3; ++e)
      pairs->quad(z[e], pairs->eval(x[e], z[e]), masked(&rosV[(size_t)e * nBase]), 1.0, mu.data() + np);
    std::fill(rosV.begin(), rosV.end(), 0.0);
  }
  // the state in the middle of that step: ros4's own dense output, else the Hermite interpolant
  void rosMid(size_t n, const rksTableau &T, double t0, double h, const double *k, const double *y0,
              const std::vector<double> &y1, const rxAdjPer *Q, int nRun, std::vector<double> &ym) {
    for (int s = 0; s < nBase; ++s) ym[s] = 0.5 * (y0[s] + y1[s]);
    if (T.plain) {   // (Hairer & Wanner's d2 + d3 / 2)
      static const double d[5] = {0.1012623508344586e+02 - 0.5 * 0.6762803392801253e+00,
        -0.7487995877610167e+01 + 0.5 * 0.6087714651680015e+01, -0.3480091861555747e+02 + 0.5 * 0.1643084320892478e+02,
        -0.7992771707568823e+01 + 0.5 * 0.2476722511418386e+02, 0.1025137723295662e+01 - 0.5 * 0.6594389125716872e+01};
      for (int i = 0; i < 5; ++i) for (int s = 0; s < nBase; ++s) ym[s] += 0.25 * d[i] * k[(size_t)i * nBase + s];
      return;
    }
    std::vector<double> f[2];
    rates(n, rksStageT(T, ind, t0, 0, h), std::vector<double>(y0, y0 + nBase), Q, nRun, f[0]);
    rates(n, rksStageT(T, ind, t0, 1, h), y1, Q, nRun, f[1]);
    for (int s = 0; s < nBase; ++s) ym[s] += h / 8.0 * (f[0][s] - f[1][s]);
  }
  void ros(size_t n, std::vector<double> &mu) override { if (pairs != NULL) rosPair(*recM, n, mu); }
  // the constant steady state y with the costate w = J^-T lam
  void constPair(const rk4s_rec &r, const double *y, const double *w, std::vector<double> &mu) {
    const rk4sNewindScope _ni(ind, r);
    pairs->quad(y, pairs->eval(0.0, y), masked(w), -1.0, mu.data() + np);
  }

  bool isOff(int s) const { return !rk4sIsOn(ind, s); }   // (while an interval is recorded: the flags of its solve)
  void jac(double t, const std::vector<double> &y, std::vector<double> &J) {
    rxMemAssign(adjointSweep, J, (size_t)nBase * (nBase + np), 0.0);
    std::vector<double> a(eff, 0.0);
    rk4s_eval_jac(cSub, t, y.data(), nBase, np, op->adjFxOff, op->adjFpOff, a.data(), eff, ind, &J[0],
                  &J[(size_t)nBase * nBase]);
  }
  const double *hessAt(double t, const std::vector<double> &y) { return pairs->eval(t, y.data()); }
  rxAdjPairs::Row rowsOf(const std::vector<double> &J) const {
    return [this, &J](int s, const std::function<void(int, double)> &fn) { eachJ(J, s, fn); };
  }
  void quad(size_t n, const double *w, std::vector<double> &mu, int i) override {
    select(mu);
    if (pairs != NULL) stagePair(*recM, n, i, w, mu);
    jl.enter(segAt[n]);
    jl.quad(1.0, 1, [&](int, int s) { return w[s]; });
  }
  void close(std::vector<double> &mu) override {
    const size_t q = std::find(slot.begin(), slot.end(), mu.data()) - slot.begin();
    if (q == slot.size()) return;
    jl.set0 = 0; jl.close((int)q, mu.data());
    for (int l : jl.live) if (pairs != NULL && !jl.W[l].per) pairs->close(l, (int)q, mu.data() + np);
    if (pairs != NULL) pairs->finish(mu.data() + np);
    slot[q] = NULL;
  }

  // ---- the engine's members (described in adjTanJump.h) ----
  double val(int, int s) const { return (*lam)[s]; }
  double *mu(int) const { return muP; }
  void mapX(int c, double g) {
    (*lam)[c] *= g;
    for (int a = 0; c < jl.L.ns && a < jl.L.nA; ++a) (*lam)[jl.L.T(a, c)] *= g;
    for (int s = 0; pairs != NULL && s < nBase; ++s) if (s != c && of(s) == c) (*lam)[s] *= g;
  }
  void addX(const double *d) { for (int j = 0; j < jl.L.ns; ++j) (*lam)[j] += d[j]; }
  void before(int i, std::vector<double> &y) const { y = pe != NULL ? pe->y : rec[i].y; }
  void after(int i, std::vector<double> &y) const { y = rec[rec[i].last].z; }
  const rxAdjTanRecs *tanRecs() const { return pe != NULL ? NULL : &tan; }
  bool isOff(int i, int s, bool post) const {
    if (pe == NULL) return cx.off(post ? rec[i].post : rec[i].pre, of(s));
    const double *on = adjSsOnAt(perR->ssIdx);
    return on != NULL && on[of(s)] == 0.0;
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
    if (pe != NULL) { std::copy_n((post && !pe->f1.empty() ? pe->f1 : pe->f).begin(), nBase, out); return; }
    const std::vector<double> &r = once(i, post, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(y, y + nBase, A.begin());
      rxMemAssign(adjointSweep, o, eff, 0.0);
      std::vector<double> ir(ind->InfusionRate, ind->InfusionRate + nBase);
      std::copy(rec[i].ir.begin(), rec[i].ir.end(), ind->InfusionRate);
      jl.ownRates(i, ind->InfusionRate);
      int neq[2] = {eff, cSub};
      at(i, post ? rec[i].post : rec[i].pre, [&] { const rxAdjRhsAt rhs(t); dydt(neq, t, A.data(), o.data()); });
      std::copy(ir.begin(), ir.end(), ind->InfusionRate);
      for (int s = 0; s < nBase; ++s) if (isOff(i, s, post)) o[s] = 0.0;
    });
    std::copy(r.begin(), r.begin() + nBase, out);
  }
  // J: the rows f_x of every state, then the rows f_p
  void jac(double t, const double *y, std::vector<double> &J, bool post) {
    const size_t nx = (size_t)nBase * nBase;
    if (pe != NULL) { J = std::equal(y, y + nBase, pe->y.begin()) ? pe->J0 : pe->J1; return; }
    J = once(cur, 2 + post, t, y, [&](std::vector<double> &o) {
      rxMemAssign(adjointSweep, o, nx + (size_t)nBase * np, 0.0);
      rxMemAssign(adjointSweep, A, eff, 0.0);
      at(cur, post ? rec[cur].post : rec[cur].pre, [&] {
        const rxAdjRhsAt rhs(t);
        rk4s_eval_jac(cSub, t, y, nBase, np, op->adjFxOff, op->adjFpOff, A.data(), eff, ind, &o[0], &o[nx]); });
      for (int s = 0; s < nBase; ++s) if (isOff(cur, s, post)) {   // (held in the solve)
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
      if (rhs == 1 || rhs == 2) { calc_lhs(cSub, t, A.data(), ind->lhs); return; }
      const int src = jl.srcOf(i);
      const rxDoseReadAt rd(ind, src);
      const int pos = rhs == 3 && src >= 0 && src < ind->n_all_times ? getModeledCovPos(ind, ind->ix[src]) : 0;
      if (pos > 0) ind->recCovPos = pos;
      calc_lhs(cSub, t, A.data(), ind->lhs); });
    return ind->lhs;
  }
  const double *tabAt(double t, const double *y, bool post) {
    rxMemAssign(adjointSweep, A, eff, 0.0); std::copy(y, y + nBase, A.begin());
    if (pe != NULL) {
      rk4sNewindScope _ni(ind, *perR);
      if (jl.landed) { ind->recCovPos = 0; ind->ssTime = NA_REAL; }
      calc_lhs(cSub, t, A.data(), ind->lhs);
      return ind->lhs;
    }
    at(cur, post ? rec[cur].post : rec[cur].pre, [&] {
      const rxAdjRhsAt rhs(t); calc_lhs(cSub, t, A.data(), ind->lhs); });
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
  // the members that the second-order rows ask for (adjPairJump.h)
  double *row(int) const { return muP + np; }
  std::vector<double> Hm;
  void keepH(double t, const double *y) {
    const double *H = pairs->eval(t, y);
    rxMemAssign(adjointSweep, Hm, H, H + pairs->nH);
  }
  void hess(double t, const double *y, std::vector<double> &J, std::vector<double> &H, bool post) {
    if (pe != NULL) {
      const rk4sNewindScope _ni(ind, *perR);
      if (jl.landed) { ind->recCovPos = 0; ind->ssTime = NA_REAL; }
      jac(t, std::vector<double>(y, y + nBase), J); keepH(t, y);
    } else {
      jac(t, y, J, post);
      at(cur, post ? rec[cur].post : rec[cur].pre, [&] { const rxAdjRhsAt rhs(t); keepH(t, y); });
    }
    H = Hm;
  }
  const double *mods(int i, double, double t, const double *h) {
    stateAfter(i);
    const std::vector<double> y(A.begin(), A.begin() + nBase);
    at(i, rec[rec[i].last].post, [&] {
      const rxAdjRhsAt dose(t, -1);
      const rxAdjHistAt hs(ind, h);
      const rxDoseReadAt rd(ind, jl.srcOf(i));
      keepH(t, y.data());
    });
    return Hm.data();
  }
  const double *lagMods(int i) {
    const rxAdjLagRead *r = i < ind->n_all_times ? rxAdjLagLog::get(ind, ind->ix[i]) : NULL;
    if (r == NULL) return NULL;
    stateAfter(i);
    const std::vector<double> y(A.begin(), A.begin() + nBase);
    const rxAdjLagAt at(ind, *r);
    const rxAdjRhsAt dose(r->t, -1);
    keepH(r->t, y.data());
    return Hm.data();
  }
  const double *L(int i) const { return op->adjDlagOff < 0 ? NULL : jl.lag.at(jl.srcOf(i)); }
};
static int rk4sPairLen(void) { return rk4sPairCur != NULL ? rk4sPairCur->pairs->npr : 0; }
static void rk4sPairIni(int r, const double *lam, double *mu, const std::vector<double> *cov) {
  if (rk4sPairCur == NULL) return;
  rk4sTanEng &E = *rk4sPairCur;
  rx_solving_options_ind *ind = E.ind;
  const int want = r >= 0 ? r : 0;
  auto add = [&](int k, const rk4sIniScope &at) {
    if (k != want) return;
    const std::vector<double> y(E.rec.empty() || E.rec[0].y.empty() ? std::vector<double>(E.nBase, 0.0) : E.rec[0].y);
    E.pairs->ini(y.data(), E.pairs->eval(at.t, y.data()), lam, mu + E.np);
  };
  if (cov != NULL) add(want, rk4sIniScope(ind, E.cSub, -1, cov));
  else rk4sEachIni(ind, E.cSub, add);
}
#endif
