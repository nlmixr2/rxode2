// The alag() that moves each record, for the reverse of its landing time.
// The solve may read alag() of a record more than once (as it sorts the records, at the record's data time, at a steady
// state), at another record (an infusion's stop), and with any dose history (tad(), podo(), dose(), dosenum(), ...).
// Which read gave the time is not decided here: the solve writes it down (rx_solving_options_ind.lagRead) and the
// derivative rows are evaluated in that context.
#ifndef RX_ADJ_LAG_READ_H
#define RX_ADJ_LAG_READ_H
#include <memory>
extern "C" void _update_par_ptr(double tt, unsigned int id, rx_solve *rx, int idxIn);

static inline bool rxAdjIsSs(int wh0) {
  return wh0 == EVID0_SS || wh0 == EVID0_SS2 || wh0 == EVID0_SS0 || wh0 == EVID0_SS20 || wh0 == EVID0_SSINF;
}
// The compartment that the record in place i doses, or -1
static inline int rxAdjDoseCmt(rx_solving_options_ind *ind, int i) {
  const int ev = getEvid(ind, ind->ix[i]);
  int wh, c, wh100, whI, wh0;
  if (!isDose(ev) || ev == 3) return -1;
  getWh(ev, &wh, &c, &wh100, &whI, &wh0);
  return wh0 == EVID0_OFF ? -1 : c;
}

// the dose-history state of ind as one snapshot: tlast, tfirst, curDose, then tlastS, tfirstS, curDoseS, then dosenum
static inline void lsAdjDoseGet(const rx_solving_options_ind *ind, int nc, double *o) {
  o[3 + 3 * nc] = (double)ind->dosenum;
  o[0] = ind->tlast; o[1] = ind->tfirst; o[2] = ind->curDose;
  for (int i = 0; i < nc; ++i) {
    o[3 + i] = ind->tlastS[i]; o[3 + nc + i] = ind->tfirstS[i]; o[3 + 2 * nc + i] = ind->curDoseS[i];
  }
}
static inline void lsAdjDoseSet(rx_solving_options_ind *ind, int nc, const double *o) {
  ind->dosenum = (int)o[3 + 3 * nc];
  ind->tlast = o[0]; ind->tfirst = o[1]; ind->curDose = o[2];
  for (int i = 0; i < nc; ++i) {
    ind->tlastS[i] = o[3 + i]; ind->tfirstS[i] = o[3 + nc + i]; ind->curDoseS[i] = o[3 + 2 * nc + i];
  }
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

// one read: the raw record alag() was read at (its covariates, newind and addl parent), its time, its dose history
struct rxAdjLagRead { int rec = -1, hist = -1; double t = 0.0; };
struct rxAdjLagLog {
  std::vector<rxAdjLagRead> of;             // per raw record
  std::vector<std::vector<double> > hist;   // the histories (one for all reads between two doses)
  rxAdjLagRead last;
  static rxAdjLagLog &tls() { static thread_local rxAdjLagLog L; return L; }
  void read(rx_solving_options_ind *ind, double t) {
    last = rxAdjLagRead();
    if (ind->idx < 0 || ind->idx >= ind->n_all_times) return;
    last.rec = ind->ix[ind->idx]; last.t = t;
    if (ind->tlastS == NULL) return;
    const int nc = lsAdjNc(ind, &op_global);
    std::vector<double> h((size_t)(4 + 3 * nc));
    lsAdjDoseGet(ind, nc, h.data());
    // (by its bytes: NA is a value here)
    if (hist.empty() || memcmp(hist.back().data(), h.data(), h.size() * sizeof(double)) != 0) hist.push_back(h);
    last.hist = (int)hist.size() - 1;
  }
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
  static double hook(rx_solving_options_ind *ind, int what, int raw, double t);
  // on while one subject is solved (not without rows of alag())
  struct On {
    rx_solving_options_ind *ind;
    On(rx_solving_options_ind *i, bool on) : ind(i) {
      rxAdjLagLog &L = tls();
      L.of.clear(); L.hist.clear(); L.last = rxAdjLagRead();
      if (on) ind->lagRead = hook;
    }
    On(const On &) = delete;
    ~On() { ind->lagRead = NULL; }
  };
};

// The subject as alag() was read for the read r, while this lives.  The covariates are read here once, by record; what
// is evaluated then keeps them, at the time r.t
struct rxAdjLagAt {
  rx_solving_options_ind *ind;
  const int nc, idx, ni, par, in;
  const double shift;
  std::vector<double> keep;
  rxAdjLagAt(rx_solving_options_ind *i, const rx_solving_options *op, const rxAdjLagRead &r) :
    ind(i), nc(lsAdjNc(i, op)), idx(i->idx), ni(i->_newind), par(i->lagParent), in(i->_update_par_ptr_in),
    shift(i->curShift) {
    const rxAdjLagLog &L = rxAdjLagLog::tls();
    if (r.hist >= 0) {
      rxMemAssign(adjointSweep, keep, (size_t)(4 + 3 * nc), 0.0);
      lsAdjDoseGet(ind, nc, keep.data());
      lsAdjDoseSet(ind, nc, L.hist[r.hist].data());
    }
    ind->idx = getSortedPosition(ind, r.rec);
    ind->_newind = getLagNewind(ind);
    ind->lagParent = getAddlParentPosition(ind) + 1;
    ind->curShift = 0.0;
    _update_par_ptr(NA_REAL, ind->id, &rx_global, ind->idx);
    ind->lagParent = 0;
    ind->_update_par_ptr_in = 1;
  }
  rxAdjLagAt(const rxAdjLagAt &) = delete;
  ~rxAdjLagAt() {
    ind->_update_par_ptr_in = in; ind->covSetRd = NULL;
    ind->idx = idx; ind->_newind = ni; ind->lagParent = par; ind->curShift = shift;
    if (!keep.empty()) lsAdjDoseSet(ind, nc, keep.data());
  }
};

inline double rxAdjLagLog::hook(rx_solving_options_ind *ind, int what, int raw, double t) {
  static thread_local std::unique_ptr<rxAdjLagAt> at;
  rxAdjLagLog &L = tls();
  switch (what) {
  case RX_LAG_READ: L.read(ind, t); break;
  case RX_LAG_TIMED: L.timed(ind, raw, &L.last); break;
  case RX_LAG_FOLLOWS: L.timed(ind, raw, L.get((int)t)); break;
  case RX_LAG_ENTER: {
    const rxAdjLagRead *r = L.get(raw);
    if (r == NULL) return NA_REAL;
    at.reset(new rxAdjLagAt(ind, &op_global, *r));
    return r->t;
  }
  default: at.reset();
  }
  return NA_REAL;
}

// The dlag block (nBase x np) of each record, in solve order, in the context the solve read its alag() in
struct rxAdjLagRows {
  std::vector<std::vector<double> > row;   // empty: the record is not timed by a lag
  std::vector<double> none;                // zeros
  // the steady-state solve read alag() with another dose history than the timeline did for the dose that lands: the
  // steady state's term has one lag only
  bool ssSplit = false;
  bool etaClock = false;                   // an alag() reads the time of a dose that an eta moves: no mixed row
  const double *at(int i) const { return has(i) ? row[i].data() : none.data(); }
  bool has(int i) const { return i >= 0 && i < (int)row.size() && !row[i].empty(); }
  // the place of the dose that set the time tl in the history of c (-1: none of the records).  A reset moves the clock
  // of the history (ind->curShift)
  static int setter(rx_solving_options_ind *ind, int c, double tl) {
    double shift = 0.0;
    for (int i = 0; i < ind->n_all_times; ++i) {
      if (getEvid(ind, ind->ix[i]) == 3) shift -= rx_global.maxShift;
      if (rxAdjDoseCmt(ind, i) == c && getDose(ind, ind->ix[i]) > 0.0 &&
          isSameTime(ind->timeThread[ind->ix[i]] + shift, tl)) return i;
    }
    return -1;
  }
  // alag() of record i (into c) reads the time of an earlier dose (tad(), tlast(), tafd(), ...), which moves with that
  // dose's own lag: adds d alag / d time (a central difference) times its row
  void clock(rx_solving_options_ind *ind, int i, int c, int nBase, int np, int eta0, const rxAdjLagRead &r, double *y) {
    if (r.hist < 0 || ind->fns == NULL || ind->fns->lag == NULL) return;
    const double d = 1e-6 * std::max(1.0, fabs(r.t));
    for (int c2 = 0; c2 < nBase; ++c2) for (int what = 1; what <= 2; ++what) {
      const double tl = what == 1 ? ind->tlastS[c2] : ind->tfirstS[c2];
      if (ISNA(tl) || !R_FINITE(tl)) continue;
      const double t0 = what == 1 ? ind->tlast : ind->tfirst;
      double v[2];
      for (int s = 0; s < 2; ++s) {
        rxAdjClockMove(ind, c2, s ? -d : d, what);
        v[s] = ind->fns->lag(ind->id, c, r.t, y);
        if (what == 1) { ind->tlastS[c2] = tl; ind->tlast = t0; } else { ind->tfirstS[c2] = tl; ind->tfirst = t0; }
      }
      const int j = v[0] == v[1] ? -1 : setter(ind, c2, tl);
      if (j < 0) continue;
      const double *l = at(j) + (size_t)c2 * np, g = (v[0] - v[1]) / (2.0 * d);
      for (int p = 0; p < np; ++p) {
        row[i][(size_t)c * np + p] += g * l[p];
        etaClock = etaClock || (p >= eta0 && l[p] != 0.0);
      }
    }
  }
  // ev(t, i): the dlag block at time t, at the state record i lands on.  eta0: the first parameter that is an eta
  template <class Ev> void build(rx_solving_options_ind *ind, const rx_solving_options *op, int nBase, int np, int eta0,
                                 Ev &&ev) {
    rxMemAssign(adjointSweep, row, ind->n_all_times, std::vector<double>());
    rxMemAssign(adjointSweep, none, (size_t)nBase * np, 0.0);
    std::vector<double> y(op->neq + op->extraCmt + 1, 0.0);
    for (int i = 0; i < ind->n_all_times; ++i) {
      const rxAdjLagRead *r = rxAdjLagLog::tls().get(ind->ix[i]);
      const int c = rxAdjDoseCmt(ind, i);
      if (r == NULL || c < 0 || c >= nBase) continue;
      const rxAdjLagAt at(ind, op, *r);
      const double *l = ev(r->t, i);
      rxMemAssign(adjointSweep, row[i], l, l + (size_t)nBase * np);
      clock(ind, i, c, nBase, np, eta0, *r, y.data());
    }
    for (int i = 0; i < ind->n_all_times; ++i) ssSplit = ssSplit || splits(ind, i, np);
  }
  // whether record i triggers a steady state whose lag has another row than that of a dose given with it
  bool splits(rx_solving_options_ind *ind, int i, int np) const {
    int wh, c, wh100, whI, wh0;
    getWh(getEvid(ind, ind->ix[i]), &wh, &c, &wh100, &whI, &wh0);
    if (!has(i) || (wh0 != EVID0_SS0 && wh0 != EVID0_SS20)) return false;
    const double t = getAllTimes(ind, ind->ix[i]);
    for (int j = 0; j < ind->n_all_times; ++j) {
      if (j == i || !has(j) || rxAdjDoseCmt(ind, j) != c || !isSameTime(getAllTimes(ind, ind->ix[j]), t)) continue;
      for (int p = 0; p < np; ++p) {
        const double a = row[i][(size_t)c * np + p], b = row[j][(size_t)c * np + p];
        if (fabs(a - b) > 1e-10 * (fabs(a) + fabs(b))) return true;
      }
    }
    return false;
  }
};
static const char *const rxAdjLagSsWhy = "an alag() that reads the dose history (dosenum(), podo(), tad(), ...) is read "
  "differently by the steady-state solve and by the dose that follows it";
#endif
