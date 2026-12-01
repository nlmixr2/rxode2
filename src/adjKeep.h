// The keep stores' shared machinery: rk4s.cpp's and lsoda_adjoint.cpp's (both in
// par_solve.cpp's unit).  Per subject P::nSlot slots (0-1: class 0, the inner solves) and AGQ
// node slots nd (class c >= 2 keeps into nd[c - 2]); per thread two scratch slots that stay hot
// while the thread solves one subject, the finished subject's record going to its slot once
// (commit).  own: the thread whose scratch holds the subject (-1 none); lk guards that commit
// (by its thread moving on, or by the next thread solving the subject).
// P: Slot (par, gen, ok), nSlot, parEq(a, b, n) (equal parameters) and move(S, T) (scratch T
// to subject slot S unless S is newer; T is dropped).
#ifndef ADJKEEP_H
#define ADJKEEP_H
#define ADJ_KEEP_THR 256
#define ADJ_KEEP_NODES 4096   // node slots per subject
template <class P> struct adjKeepStore {
  typedef typename P::Slot Slot;
  struct Sub { Slot s[P::nSlot]; std::vector<Slot> nd; std::atomic<int> own{-1}, lk{0}; };
  struct Thr {
    Slot s[2]; std::atomic<int> sub[2];
    Thr() { sub[0] = -1; sub[1] = -1; }
  };
  std::vector<Sub> sub;
  std::vector<Thr> thr;
  // this thread's scratch (-1: none)
  int tid() const {
    int tn = getRxThreadId();
    if (tn < 0) tn = omp_get_thread_num();
    return tn >= 0 && tn < (int)thr.size() ? tn : -1;
  }
  static void lock(Sub &K) {
    while (K.lk.exchange(1, std::memory_order_acquire))
      while (K.lk.load(std::memory_order_relaxed)) {}
  }
  static void unlock(Sub &K) { K.lk.store(0, std::memory_order_release); }
  // slot 0 or 1 for a record with parameters par: the one with the same parameters, else the older
  static int pick(const Sub &K, const std::vector<double> &par) {
    int d = K.s[0].gen <= K.s[1].gen ? 0 : 1;
    for (int i = 0; i < 2; ++i)
      if (K.s[i].ok && K.s[i].par.size() == par.size() && P::parEq(K.s[i].par.data(), par.data(), par.size()))
        d = i;
    return d;
  }
  // scratch T's record of subject s to its slot: the scratch whose parameters equal the
  // subject's current ones (its last installed eta), else the latest (the subject's lock held,
  // or serial)
  void commit(Thr &T, int s, const double *par, int npars) {
    int c = -1;
    for (int i = 0; i < 2; ++i) {
      if (T.sub[i] != s || !T.s[i].ok) continue;
      if (par != NULL && T.s[i].par.size() == (size_t)npars && P::parEq(T.s[i].par.data(), par, npars)) {
        c = i; break;
      }
      if (c < 0 || T.s[i].gen > T.s[c].gen) c = i;
    }
    // T.sub is cleared only after the move: a thread that finds its scratch's
    // subject already gone (-1) writes into the scratch without the subject's lock,
    // so it must not see -1 while a stealing thread is still moving the record
    if (c >= 0 && s >= 0 && s < (int)sub.size()) {
      Sub &K = sub[(size_t)s];
      P::move(K.s[pick(K, T.s[c].par)], T.s[c]);
    }
    T.sub[0] = T.sub[1] = -1;
  }
  // serial: every thread's scratch to its slots
  void commitAll() {
    rx_solve *rx = getRxSolve_();
    for (Thr &t : thr) {
      const int s0 = t.sub[0], s = s0 >= 0 ? s0 : (int)t.sub[1];
      if (s < 0) continue;
      const bool okSub = rx != NULL && s < (int)(rx->nsub * rx->nsim);
      commit(t, s, okSub ? rx->subjects[s].par_ptr : NULL, okSub ? rx->npars : 0);
      if (s < (int)sub.size()) sub[(size_t)s].own = -1;
    }
  }
  // thread tn's scratch of subject s to its slot, if it still holds it
  void commitOwn(int s, int tn, const double *par, int npars) {
    Sub &K = sub[(size_t)s];
    Thr &T = thr[(size_t)tn];
    lock(K);
    if (K.own.load(std::memory_order_relaxed) == tn) {
      commit(T, s, par, npars);
      K.own.store(-1, std::memory_order_relaxed);
    } else {   // committed already (stolen)
      for (std::atomic<int> &x : T.sub) if (x == s) x = -1;
    }
    unlock(K);
  }
  // before thread tn solves subject s: another thread's scratch of s to its slot
  void ownFirst(rx_solve *rx, rx_solving_options_ind *ind, int s, int tn) {
    const int o = sub[(size_t)s].own.load(std::memory_order_acquire);
    if (o >= 0 && o != tn) commitOwn(s, o, ind->par_ptr, rx->npars);
  }
  // thread tn's scratch that keeps subject s: the thread's last subject is committed first (it
  // moved on); a scratch without a good record of s, else the older one
  Slot &scratch(rx_solve *rx, int s, int tn) {
    Thr &T = thr[(size_t)tn];
    const int s0 = T.sub[0], prev = s0 >= 0 ? s0 : (int)T.sub[1];
    if (prev >= 0 && prev != s && prev < (int)sub.size())
      commitOwn(prev, tn, rx->subjects[prev].par_ptr, rx->npars);
    const bool g0 = T.sub[0] == s && T.s[0].ok, g1 = T.sub[1] == s && T.s[1].ok;
    const int i = (g0 && g1) ? (T.s[0].gen <= T.s[1].gen ? 0 : 1) : (g0 ? 1 : 0);
    if (T.sub[i] != s) T.s[i].ok = false;   // another subject's (committed) record
    T.sub[i] = s;
    sub[(size_t)s].own.store(tn, std::memory_order_release);
    return T.s[i];
  }
  // node slot c of K (grown on demand); NULL past ADJ_KEEP_NODES
  static Slot *node(Sub &K, int c) {
    if (c >= ADJ_KEEP_NODES) return NULL;
    if (K.nd.size() <= (size_t)c) rxMemResize(adjointSweep, K.nd, (size_t)c + 1);
    return &K.nd[(size_t)c];
  }
  // f(slot) on K's slots, then its node slots (a same-width replay's candidates)
  template <class F> static void eachSub(const Sub &K, F f) {
    for (const Slot &x : K.s) f(x);
    for (const Slot &x : K.nd) f(x);
  }
  // f(slot) on K's slots, its node slots (a node's narrow solve), then thread tn's scratch
  // of subject s (an extend replay's candidates)
  template <class F> void eachX(const Sub &K, int tn, int s, F f) const {
    for (const Slot &x : K.s) f(x);
    for (const Slot &x : K.nd) f(x);
    if (tn < 0) return;
    const Thr &T = thr[(size_t)tn];
    for (int i = 0; i < 2; ++i) if (T.sub[i] == s) f(T.s[i]);
  }
  // f(slot) on every slot
  template <class F> void each(F f) const {
    for (const Sub &K : sub) eachSub(K, f);
    for (const Thr &T : thr) for (const Slot &x : T.s) f(x);
  }
};
#endif
