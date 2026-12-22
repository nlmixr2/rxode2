// The alag() that moves each record, for the reverse of its landing time.
// The solve may read alag() of a record more than once (as it sorts the records, at the record's data time, at a steady
// state), at another record (an infusion's stop), and with any dose history (tad(), podo(), dose(), dosenum(), ...).
// Which read gave the time is not decided here: the solve writes it down (rx_solving_options_ind.lagLog) and the
// derivative rows are evaluated in that context.
#ifndef RX_ADJ_LAG_READ_H
#define RX_ADJ_LAG_READ_H
#include <memory>

static inline bool rxAdjIsSs(int wh0) {
  return wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SS0 || wh0 == EVID0_SS20 || wh0 == EVID0_SSINF;
}
// The compartment that the record in place i doses (off: whose dose time it sets where no lag moves it, an
// evid = 2 record or that of a lagged steady state), or -1
static inline int rxAdjDoseCmt(rx_solving_options_ind *ind, int i, bool off = false) {
  const int ev = getEvid(ind, ind->ix[i]);
  int wh, c, wh100, whI, wh0;
  if (!isDose(ev) || ev == 3) return -1;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  if (off) return wh0 == EVID0_OFF || wh0 == EVID0_ONDOSE || wh0 == EVID0_SS0 || wh0 == EVID0_SS20 ? c : -1;
  return wh0 == EVID0_OFF ? -1 : c;
}

// the dose history of ind (rxDoseHistGet()), then the clock a reset moves (curShift: the model's time is the solve's
// time plus it)
static inline size_t lsAdjDoseLen(int nc) { return 5 + 3 * (size_t)nc; }
static inline void lsAdjDoseGet(const rx_solving_options_ind *ind, int nc, double *o) {
  rxDoseHistGet(ind, nc, o);
  o[4 + 3 * nc] = ind->curShift;
}
static inline void lsAdjDoseSet(rx_solving_options_ind *ind, int nc, const double *o) {
  rxDoseHistSet(ind, nc, o);
  ind->curShift = o[4 + 3 * nc];
}
// the number of compartments ind keeps a dose history for (op: the options when ind has none)
static inline int lsAdjNc(const rx_solving_options_ind *ind, const rx_solving_options *op) {
  const rx_solving_options *o = ind->op != NULL ? ind->op : op;
  return o->neq + o->extraCmt;
}
// moves the time of c's last (what & 1) and first (what & 2) dose in the history by d
static inline void rxAdjClockMove(rx_solving_options_ind *ind, int c, double d, int what) {
  if (what & 1) { if (ind->tlast == ind->tlastS[c]) ind->tlast += d; ind->tlastS[c] += d; }
  if (what & 2) { if (ind->tfirst == ind->tfirstS[c]) ind->tfirst += d; ind->tfirstS[c] += d; }
}

// Histories kept during a solve, one for all reads between two doses
struct rxAdjHists {
  std::vector<std::vector<double> > v;
  int keep(const rx_solving_options_ind *ind) {   // that of ind now; returns its place
    const int nc = lsAdjNc(ind, &op_global);
    std::vector<double> h(lsAdjDoseLen(nc));
    lsAdjDoseGet(ind, nc, h.data());
    // (by its bytes: NA is a value here)
    if (v.empty() || memcmp(v.back().data(), h.data(), h.size() * sizeof(double)) != 0) v.push_back(h);
    return (int)v.size() - 1;
  }
  const double *at(int k) const { return k < 0 ? NULL : v[k].data(); }
};
// The subject with the dose history h, while this lives (NULL: its own)
struct rxAdjHistAt {
  rx_solving_options_ind *ind; const int nc; std::vector<double> was;
  rxAdjHistAt(rx_solving_options_ind *i, const double *h) : ind(i), nc(lsAdjNc(i, &op_global)) {
    if (h == NULL) return;
    rxMemAssign(adjointSweep, was, lsAdjDoseLen(nc), 0.0);
    lsAdjDoseGet(ind, nc, was.data());
    lsAdjDoseSet(ind, nc, h);
  }
  rxAdjHistAt(const rxAdjHistAt &) = delete;
  ~rxAdjHistAt() { if (!was.empty()) lsAdjDoseSet(ind, nc, was.data()); }
};

// one read: the raw record alag() was read at, newind, the time, the dose history and the covariates.  (These cannot be
// read again later: a record without a value takes its neighbours', and a lag moves the records)
struct rxAdjLagRead { int rec = -1, hist = -1, newind = 2; double t = 0.0; std::vector<double> cov; };
struct rxAdjLagAt;
// The engine owns it for the length of one subject's solve and sweep; the subject points at it (rxAdjLagLog::On)
struct rxAdjLagLog : rxLagLog {
  std::vector<rxAdjLagRead> of;             // per raw record
  rxAdjHists hist;
  rxAdjLagRead last;
  std::unique_ptr<rxAdjLagAt> at;           // RX_LAG_ENTER
  rxAdjLagLog();
  ~rxAdjLagLog();
  rxAdjLagLog(rxAdjLagLog &&) noexcept;
  static rxAdjLagLog *on(const rx_solving_options_ind *ind) { return static_cast<rxAdjLagLog *>(ind->lagLog); }
  // the read that timed the raw record of ind (NULL: none did, or there is no list)
  static const rxAdjLagRead *get(const rx_solving_options_ind *ind, int raw) {
    return ind->lagLog == NULL ? NULL : on(ind)->get(raw);
  }
  void read(rx_solving_options_ind *ind, double t) {
    last = rxAdjLagRead();
    if (ind->idx < 0 || ind->idx >= ind->n_all_times) return;
    last.rec = ind->ix[ind->idx]; last.t = t; last.newind = ind->_newind;
    for (int k = 0; k < op_global.ncov; ++k)
      last.cov.push_back(op_global.par_cov[k] ? ind->par_ptr[op_global.par_cov[k] - 1] : NA_REAL);
    last.hist = hist.keep(ind);
  }
  void clear() { of.clear(); hist.v.clear(); last = rxAdjLagRead(); }
  void swap(rxAdjLagLog &o) { of.swap(o.of); hist.v.swap(o.hist.v); }   // (with a kept record of the solve)
  // the read that timed the raw record (NULL: none did)
  const rxAdjLagRead *get(int raw) const {
    return raw >= 0 && raw < (int)of.size() && of[raw].rec >= 0 ? &of[raw] : NULL;
  }
  void timed(rx_solving_options_ind *ind, int raw, const rxAdjLagRead *r) {
    if (raw >= 0 && r != NULL && r->rec >= 0) {
      const rxAdjLagRead v = *r;
      while (raw >= (int)of.size()) of.push_back(rxAdjLagRead());
      of[raw] = v;
    }
    last = rxAdjLagRead();
  }
  static double hook(rxLagLog *log, rx_solving_options_ind *ind, int what, int raw, double t);
  // on while one subject is solved and reversed (not without rows of alag())
  struct On {
    rx_solving_options_ind *ind; rxLagLog *const prev;
    On(rxAdjLagLog &L, rx_solving_options_ind *i, bool on) : ind(i), prev(i->lagLog) { ind->lagLog = on ? &L : NULL; }
    On(const On &) = delete;
    ~On() { ind->lagLog = prev; }
  };
};

// The subject as alag() was read for the read r, while this lives.  What is evaluated then, at the time r.t, keeps the
// covariates of the read
struct rxAdjLagAt {
  rx_solving_options_ind *ind;
  const rxReadAt at; const rxAdjHistAt hist; const int in;
  std::vector<double> cov;
  rxAdjLagAt(rx_solving_options_ind *i, const rxAdjLagRead &r) :
    ind(i), at(i, getSortedPosition(i, r.rec)), hist(i, rxAdjLagLog::on(i)->hist.at(r.hist)),
    in(i->_update_par_ptr_in) {
    ind->_newind = r.newind;
    cov = r.cov; swapCov();
    ind->_update_par_ptr_in = 1;
  }
  void swapCov() {
    for (size_t k = 0; k < cov.size(); ++k)
      if (op_global.par_cov[k]) std::swap(cov[k], ind->par_ptr[op_global.par_cov[k] - 1]);
    ind->cacheME = 0;
  }
  rxAdjLagAt(const rxAdjLagAt &) = delete;
  ~rxAdjLagAt() {
    swapCov();
    ind->_update_par_ptr_in = in; ind->covSetRd = NULL;
  }
};

inline rxAdjLagLog::rxAdjLagLog() : rxLagLog{hook} {}
inline rxAdjLagLog::~rxAdjLagLog() {}
inline rxAdjLagLog::rxAdjLagLog(rxAdjLagLog &&) noexcept = default;
inline double rxAdjLagLog::hook(rxLagLog *log, rx_solving_options_ind *ind, int what, int raw, double t) {
  rxAdjLagLog &L = *static_cast<rxAdjLagLog *>(log);
  switch (what) {
  case RX_LAG_READ: L.read(ind, t); break;
  case RX_LAG_TIMED: L.timed(ind, raw, &L.last); break;
  case RX_LAG_FOLLOWS: L.timed(ind, raw, L.get((int)t)); break;
  case RX_LAG_ENTER: {
    const rxAdjLagRead *r = L.get(raw);
    if (r == NULL) return NA_REAL;
    L.at.reset(new rxAdjLagAt(ind, *r));
    return r->t;
  }
  default: L.at.reset();
  }
  return NA_REAL;
}

// The dlag block (nBase x np) of each record, in solve order, in the context the solve read its alag() in
struct rxAdjLagRows {
  std::vector<std::vector<double> > row;   // empty: the record is not timed by a lag
  std::vector<double> none;                // zeros
  bool etaClock = false;                   // an alag() reads the time of a dose that an eta moves: no mixed row
  const double *at(int i) const { return has(i) ? row[i].data() : none.data(); }
  bool has(int i) const { return i >= 0 && i < (int)row.size() && !row[i].empty(); }
  // the place of the dose that set the time tl in the history of c (-1: none of the records).  A reset moves the clock
  // of the history (ind->curShift)
  // (off: as for rxAdjDoseCmt())
  static int setter(rx_solving_options_ind *ind, int c, double tl, bool off = false) {
    double shift = 0.0;
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (getEvid(ind, ind->ix[i]) == 3) shift -= rxResetShift(&rx_global, ind, ind->ix[i]);
      if (rxAdjDoseCmt(ind, i, off) == c && (off || getDose(ind, ind->ix[i]) > 0.0) &&
          isSameTime(ind->timeThread[ind->ix[i]] + shift, tl)) return i;
    }
    return -1;
  }
  // alag() of a record into c, and the row of c in the dlag block (with eta tangents only; the etas are last), with the
  // time of an earlier dose moved up and down
  struct Moved {
    double v[2]; std::vector<double> e[2];
    bool same() const { return v[0] == v[1] && e[0] == e[1]; }
    // whether the derivatives before the etas' (from eta0 on) move
    bool row(int eta0) const {
      return !e[0].empty() && !std::equal(e[0].begin(), e[0].begin() + eta0, e[1].begin());
    }
  };
  // clock() for the dose in place j into c2: its row times the differences m over 2 d
  void clockAdd(int i, int c, int j, int c2, int np, int ns, int nT, int eta0, double d, const Moved &m) {
    const double *l = at(j) + (size_t)c2 * np, g = (m.v[0] - m.v[1]) / (2.0 * d);
    // (a mixed derivative of that dose's lag counts too: it can be nonzero where the lag's own to an eta is 0)
    // (all it adds is a product with the clock's own derivatives, to anything but an eta)
    const int nM = c2 < ns && (g != 0.0 || m.row(eta0)) ? nT : 0;
    for (int a = 0; a < nM; ++a) {
      const double *b = at(j) + (size_t)(ns + a * ns + c2) * np;
      etaClock = etaClock || std::any_of(b, b + np, [](double x) { return x != 0.0; });
    }
    for (int p = 0; p < np; ++p) {
      row[i][(size_t)c * np + p] += g * l[p];
      for (int a = 0; a < nT; ++a)
        row[i][(size_t)(ns + a * ns + c) * np + p] += (m.e[0][eta0 + a] - m.e[1][eta0 + a]) / (2.0 * d) * l[p];
      etaClock = etaClock || (p >= eta0 && l[p] != 0.0);
    }
  }
  // alag() of record i (into c) reads the time of an earlier dose (tad(), tlast(), tafd(), ...), which moves with that
  // dose's own lag: adds d alag / d time (a central difference) times its row, and to the rows of the nP eta tangents
  // of c (state ns + a ns + c) the same of d alag / d eta, which ev() gives
  template <class Ev> void clock(rx_solving_options_ind *ind, int i, int c, int nBase, int np, int ns, int nP,
                                 const rxAdjLagRead &r, double *y, Ev &&ev) {
    if (r.hist < 0 || ind->fns == NULL || ind->fns->lag == NULL) return;
    const double d = 1e-6 * std::max(1.0, fabs(r.t));
    const int nT = c < ns ? nP : 0, eta0 = np - nP;
    Moved m;
    for (int c2 = 0; c2 < nBase; ++c2) for (int what = 1; what <= 2; ++what) {
      const double tl = what == 1 ? ind->tlastS[c2] : ind->tfirstS[c2];
      if (ISNA(tl) || !R_FINITE(tl)) continue;
      for (int s = 0; s < 2; ++s) {
        const double t0 = what == 1 ? ind->tlast : ind->tfirst;
        rxAdjClockMove(ind, c2, s ? -d : d, what);
        m.v[s] = ind->fns->lag(ind->id, c, r.t, y);
        if (nT > 0) {
          const double *b = ev(r.t, i) + (size_t)c * np;
          rxMemAssign(adjointSweep, m.e[s], b, b + np);
        }
        if (what == 1) { ind->tlastS[c2] = tl; ind->tlast = t0; } else { ind->tfirstS[c2] = tl; ind->tfirst = t0; }
      }
      const int j = m.same() ? -1 : setter(ind, c2, tl);
      if (j >= 0) clockAdd(i, c, j, c2, np, ns, nT, eta0, d, m);
    }
  }
  // ev(t, i): the dlag block at time t, at the state record i lands on.  ns, nP: the model's states and the etas with
  // tangents, the last parameters (rxAdjTanLay)
  template <class Ev> void build(rx_solving_options_ind *ind, const rx_solving_options *op, int nBase, int np, int ns,
                                 int nP, Ev &&ev) {
    rxMemAssign(adjointSweep, row, ind->n_all_times, std::vector<double>());
    rxMemAssign(adjointSweep, none, (size_t)nBase * np, 0.0);
    std::vector<double> y(op->neq + op->extraCmt + 1, 0.0);
    for (int i = 0; i < ind->n_all_times; ++i) {
      const rxAdjLagRead *r = rxAdjLagLog::get(ind, ind->ix[i]);
      const int c = rxAdjDoseCmt(ind, i);
      if (r == NULL || c < 0 || c >= nBase) continue;
      const rxAdjLagAt at(ind, *r);
      const double *l = ev(r->t, i);
      rxMemAssign(adjointSweep, row[i], l, l + (size_t)nBase * np);
      clock(ind, i, c, nBase, np, ns, nP, *r, y.data(), ev);
    }
  }
};
#endif
