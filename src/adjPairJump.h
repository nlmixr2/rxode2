// The second-order (pair) rows at the dosing records of rxAdjRecList (adjTanJump.h), for every engine.
// The sweep's base states z are the model states x, tangents S_l = dx/dh_l of some of the directions h, and others; the
// solve carries their tangents z_a along every direction.  At a record that lands at tau(h) the solve maps
//   x+ = G x- + B e_c     (G: 1 but for row c, there m; bolus m = 1, replace m = 0, multiply m = raw F, off m = 0)
// and S_l+ is the derivative of that along l at a fixed time, S_l+ = G S_l- + (B_l + m_l X) e_c + g tau_l with X = x-_c
// and g = G f- - f+.  The second derivative is z_ab+ = K_z z_ab- + Q_ab.  A sweep adds nu+' Q_ab to the pair rows and
// goes on with nu- = K_z' nu+.  With F the rates of z on a side, U_a = z_a- + F- tau_a, z'_a the rate of z_a,
// z'' = (dF/dz) F and P_ab = z'_a tau_b + z'_b tau_a + z'' tau_a tau_b + F tau_ab:
//   Q_ab  = G P-_ab - P+_ab,  on x_c also  m_a U_b + m_b U_a + m_ab X + B_ab
//   on S_l also   tau_lab g + tau_la g_b + tau_lb g_a + tau_l (g_ab + J- P-_ab ..),  g_a the total derivative of g,
//                 and the derivatives along a, b of (B_l + m_l X) e_c
// These are the terms of the forward second-order event sensitivities (eventSens = "jump").  A start or stop of an
// infusion changes the input by dI(h): it is in f+.  In between, an input R(h) into c adds int nu_c R_ab and
// int nu_{S_l,c} R_lab.  The lag of a steady state (rxAdjRec::shift) has the + side alone, the state before one that is
// added (rxAdjRec::half) the - side alone.
// tau, m, B and R come from the derivatives of the dosing modifiers (rows RXADJ_MROW of the Jacobian companion).
// An f() that reads the times of other doses (tad(), tfirst(), ...) moves with the lag of each of them (clocks()).
#ifndef RX_ADJ_PAIR_JUMP_H
#define RX_ADJ_PAIR_JUMP_H

// a function of the n parameters that the directions move: value, first to third derivatives; with weights w (n x n,
// adjContract.h) also C, the fourth ones summed with those over two of their places
struct rxAdjJet {
  int n = 0; double v = 0.0;
  std::vector<double> g, H, T, C;
  static const double *&weights() { static thread_local const double *w = NULL; return w; }
  rxAdjJet() {}
  rxAdjJet(int n_, double v_) : n(n_), v(v_) {
    rxMemAssign(adjointSweep, g, n, 0.0); rxMemAssign(adjointSweep, H, (size_t)n * n, 0.0);
    rxMemAssign(adjointSweep, T, (size_t)n * n * n, 0.0);
    if (weights() != NULL) rxMemAssign(adjointSweep, C, (size_t)n * n, 0.0);
  }
  double h(int a, int b) const { return H[(size_t)a * n + b]; }
  double t(int a, int b, int c) const { return T[((size_t)a * n + b) * n + c]; }
  bool flat() const {
    for (const std::vector<double> *x : {&g, &H, &T, &C}) for (double d : *x) if (d != 0.0) return false;
    return true;
  }
  bool same(const rxAdjJet &A) const { return g == A.g && H == A.H && T == A.T && C == A.C; }
  bool finite() const {
    for (const std::vector<double> *x : {&g, &H, &T, &C}) for (double d : *x) if (!R_FINITE(d)) return false;
    return R_FINITE(v);
  }
  rxAdjJet &add(double sc, const rxAdjJet &A) {
    v += sc * A.v;
    for (size_t i = 0; i < g.size(); ++i) g[i] += sc * A.g[i];
    for (size_t i = 0; i < H.size(); ++i) H[i] += sc * A.H[i];
    for (size_t i = 0; i < T.size(); ++i) T[i] += sc * A.T[i];
    for (size_t i = 0; i < C.size() && i < A.C.size(); ++i) C[i] += sc * A.C[i];
    return *this;
  }
  // C of phi(A)
  void fourth(const rxAdjJet &A, const double *d) {
    const double *w = weights();
    std::vector<double> u(n, 0.0), c3(n, 0.0), hu(n, 0.0), wh((size_t)n * n, 0.0);
    double c2 = 0.0, s = 0.0;
    for (int k = 0; k < n; ++k) for (int l = 0; l < n; ++l) {
      const double x = w[(size_t)k * n + l];
      u[k] += x * A.g[l]; c2 += x * A.h(k, l);
      for (int a = 0; a < n; ++a) { c3[a] += x * A.t(k, l, a); wh[(size_t)k * n + a] += x * A.h(l, a); }
    }
    for (int k = 0; k < n; ++k) { s += A.g[k] * u[k]; for (int a = 0; a < n; ++a) hu[a] += A.h(a, k) * u[k]; }
    for (int a = 0; a < n; ++a) for (int b = 0; b < n; ++b) {
      double tu = 0.0, hh = 0.0;
      for (int k = 0; k < n; ++k) { tu += A.t(k, a, b) * u[k]; hh += A.h(a, k) * wh[(size_t)k * n + b]; }
      const double gg = A.g[a] * A.g[b], x = A.h(a, b);
      C[(size_t)a * n + b] = d[1] * A.C[(size_t)a * n + b] + d[4] * s * gg +
        d[2] * (c3[a] * A.g[b] + c3[b] * A.g[a] + 2.0 * tu + c2 * x + 2.0 * hh) +
        d[3] * (c2 * gg + s * x + 2.0 * (hu[a] * A.g[b] + hu[b] * A.g[a]));
    }
  }
  // C of A B
  void fourthProduct(const rxAdjJet &A, const rxAdjJet &B) {
    const double *w = weights();
    for (int a = 0; a < n; ++a) for (int b = 0; b < n; ++b) {
      double x = A.v * B.C[(size_t)a * n + b] + A.C[(size_t)a * n + b] * B.v;
      for (int k = 0; k < n; ++k) for (int l = 0; l < n; ++l)
        x += w[(size_t)k * n + l] * (fourthMixed(A, B, k, l, a, b) + fourthMixed(B, A, k, l, a, b) +
          A.h(k, l) * B.h(a, b) + A.h(a, b) * B.h(k, l) + A.h(k, a) * B.h(l, b) + A.h(l, b) * B.h(k, a) +
          A.h(k, b) * B.h(l, a) + A.h(l, a) * B.h(k, b));
      C[(size_t)a * n + b] = x;
    }
  }
  // the terms of A B_klab with one derivative on A
  static double fourthMixed(const rxAdjJet &A, const rxAdjJet &B, int k, int l, int a, int b) {
    return A.g[k] * B.t(l, a, b) + A.g[l] * B.t(k, a, b) + A.g[a] * B.t(k, l, b) + A.g[b] * B.t(k, l, a);
  }
  rxAdjJet times(double sc) const { return rxAdjJet(n, 0.0).add(sc, *this); }
  // phi(A), with the derivatives d[0 .. 4] of phi at A.v
  static rxAdjJet of(const rxAdjJet &A, const double *d) {
    const int n = A.n;
    rxAdjJet C(n, d[0]);
    for (int a = 0; a < n; ++a) {
      C.g[a] = d[1] * A.g[a];
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = d[1] * A.h(a, b) + d[2] * A.g[a] * A.g[b];
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = d[1] * A.t(a, b, c) + d[3] * A.g[a] * A.g[b] * A.g[c] +
            d[2] * (A.h(a, b) * A.g[c] + A.h(a, c) * A.g[b] + A.h(b, c) * A.g[a]);
      }
    }
    if (weights() != NULL) C.fourth(A, d);
    return C;
  }
  rxAdjJet inv() const {
    const double u = 1.0 / v, d[5] = {u, -u * u, 2.0 * u * u * u, -6.0 * u * u * u * u, 24.0 * u * u * u * u * u};
    return of(*this, d);
  }
  rxAdjJet operator*(const rxAdjJet &B) const {   // (term by term: the factors can differ by many orders of magnitude)
    const rxAdjJet &A = *this;
    rxAdjJet C(n, v * B.v);
    for (int a = 0; a < n; ++a) {
      C.g[a] = v * B.g[a] + g[a] * B.v;
      for (int b = 0; b < n; ++b) {
        C.H[(size_t)a * n + b] = v * B.h(a, b) + A.h(a, b) * B.v + g[a] * B.g[b] + g[b] * B.g[a];
        for (int c = 0; c < n; ++c)
          C.T[((size_t)a * n + b) * n + c] = v * B.t(a, b, c) + A.t(a, b, c) * B.v +
            g[a] * B.h(b, c) + g[b] * B.h(a, c) + g[c] * B.h(a, b) +
            A.h(b, c) * B.g[a] + A.h(a, c) * B.g[b] + A.h(a, b) * B.g[c];
      }
    }
    if (weights() != NULL) C.fourthProduct(A, B);
    return C;
  }
};

// The state that each of the nBase states of the solve is a tangent of, first or second order (itself: of none).  A
// compartment that is switched off holds its tangents too
template <class Pr> std::vector<int> rxAdjPairOwner(const Pr &pr, int nBase) {
  std::vector<int> of;
  for (int i = 0; i < nBase; ++i) of.push_back(i);
  for (int q = 0; q < pr.nDir * pr.nB; ++q) if (pr.tan[q] >= 0) of[pr.tan[q]] = q % pr.nB;
  for (int i = 0; i < nBase; ++i) of[i] = of[of[i]];
  for (int i = 0; i < pr.nB; ++i) if (pr.sumOf(i) >= 0) of[pr.sumOf(i)] = i;   // (a sum of tangents)
  return of;
}

// y: the state before the record rec of c; the tangents of c (own: the state each belongs to) in it become those before
// their part of it, the first multiply record of each at that time.  false: that cannot be told, or (moves: a direction
// moves the time of rec) all tangents have a part, whose terms are not formed
struct rxAdjPreTan {
  rx_solving_options_ind *ind; const rxAdjTanRecs &T; const int rec;
  int cmt = -1, whI = 0;   // of the last same()
  // record i is a dose at the time of rec
  bool same(int i) {
    const int ev = getEvid(ind, ind->ix[i]);
    if (isObs(ev) || fabs(ind->timeThread[ind->ix[i]] - ind->timeThread[ind->ix[rec]]) > 1e-8) return false;
    int wh, wh100, wh0;
    getWh(ev, &wh, &cmt, &wh100, &whI, &wh0);
    return true;
  }
  bool maps(int i) { return same(i) && (whI == EVIDF_MULT || whI == EVIDF_REPLACE); }
  bool first(int c) {
    for (int i = 0; i < rec; ++i) if (maps(i) && cmt == c) return false;
    return true;
  }
  bool any() { return std::any_of(T.i.begin(), T.i.end(), [&](int i) { return same(i); }); }
  // the tangent v
  bool one(int v, bool ok, double &y) {
    bool moved = false;
    for (size_t q = 0; q < T.i.size(); ++q) {
      if (!same(T.i[q]) || cmt != v) continue;
      if (maps(T.i[q])) { y = T.y[q]; return ok; }
      moved = moved || T.i[q] < rec;
    }
    return !moved;
  }
  bool operator()(int c, const std::vector<int> &own, bool moves, std::vector<double> &y) {
    if (T.i.empty() || rec < 0 || rec >= ind->n_all_times) return true;
    if (moves) return !any();
    const bool ok = first(c);
    for (int v = 0; v < (int)std::min(own.size(), y.size()); ++v)
      if (v != c && own[own[v]] == c && !one(v, ok, y[v])) return false;
    return true;
  }
};

// Pr: the tables of the pairs (lsAdjPr: nB base states, nDir directions, tan[d nB + v] the solve's state that holds the
// tangent of v along d, h2 the rows of the companion's second derivatives, eM those of the modifiers).
// A right-hand side that reads the time adds f_t to z'' and the derivatives along (state, time) to f_ab.
// The engine E has, next to what rxAdjRecList asks for (before(), f(), isOff(), val(), eachJ()),
//   hess(t, y, J, H, post)  the companion's Jacobian and second-derivative entries at (t, y), just before / after it
//   mods(i, tLand, t, h)  its second-derivative entries at time t with record i current, the state where it lands and
//                      the dose history h (NULL: the one after it)
//   tanRecs()          the tangents' own records (NULL: none)
//   lagMods(i)         ... as the solve read alag() for record i (NULL: it did not)
//   row(k)             the pair row of set k; addZ(d) adds d (nSet x nB) to the costates of the base states
template <class Pr> struct rxAdjPairRule : rxAdjPairs {
  const Pr &pr; rxAdjRecList &jl;
  const std::vector<int> &par;
  int n = 0, nb = 0, nd = 0, npr = 0;
  struct Tan { int l, v, m; };   // the base state m is the tangent of the base state v along l
  std::vector<Tan> tans;
  struct Tan2 { int a, q; Tan u; };   // the solve's state q is the tangent along a of the base state u.m
  std::vector<Tan2> tan2;        // (once, also when the tangent of S_l along a and that of S_a along l are one state)
  std::vector<int> own;          // per base state: the state it is a tangent of (itself: none)
  struct Term { bool on = false, mult = false; int c = -1; rxAdjJet tau, m, B; };
  std::vector<Term> R;           // per entry of the list
  std::vector<rxAdjJet> W;       // per infusion: its rate
  const char *none = NULL;       // why the subject has no pair rows (read())
  const char *noneCon = NULL;    // ... or the contracted set has none (weigh())
  bool again = false;            // the rows are read once more
  const char *bad = NULL;        // ... or those of the sweep that reverses this record have none
  const char *said = NULL;       // the last one that was warned of
  rxAdjPairRule(const Pr &p, rxAdjRecList &l, const std::vector<int> &par_) : pr(p), jl(l), par(par_) {}

  int tan(int d, int v) const { return v >= 0 && v < nb ? pr.tan[(size_t)d * nb + v] : -1; }
  int pm(int d) const { return par[d] >= 0 && par[d] < n ? par[d] : -1; }
  double g(const rxAdjJet &A, int a) const { return pm(a) < 0 ? 0.0 : A.g[pm(a)]; }
  double h(const rxAdjJet &A, int a, int b) const { return pm(a) < 0 || pm(b) < 0 ? 0.0 : A.h(pm(a), pm(b)); }
  double t(const rxAdjJet &A, int a, int b, int c) const {
    return pm(a) < 0 || pm(b) < 0 || pm(c) < 0 ? 0.0 : A.t(pm(a), pm(b), pm(c));
  }
  template <class Fn> void pairs(Fn &&fn) const {
    for (int a = 0, k = 0; a < nd; ++a) for (int b = a; b < nd; ++b, ++k) fn(a, b, k);
  }

  // ---- the modifiers ----
  // the derivatives of the modifier of this kind (0 f, 1 lag, 2 rate, 3 dur, then the time rows of f) of c in H
  // (none: v0)
  rxAdjJet mod(int kind, int c, const double *H, double v0) const {
    rxAdjJet J(n, v0);
    const int st = n + 3;
    for (int e = pr.eM[kind]; H != NULL && e < pr.eM[kind + 1]; ++e) {
      const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW - kind * RXADJ_MSTEP;
      if (j / st != c) continue;
      const int m = j % st, u = q[1] - nb, r = q[2] - nb;
      const double v = H[q[3]];
      if (m == n + 2) J.v = v;
      else if (m == n + 1) J.g[u] = v;
      else if (m == 0) J.H[(size_t)u * n + r] = J.H[(size_t)r * n + u] = v;
      else J.T[((size_t)(m - 1) * n + u) * n + r] = J.T[((size_t)(m - 1) * n + r) * n + u] = v;
    }
    if (kind < 4 && H != NULL && rxAdjJet::weights() != NULL) fourths(kind, c, H, J);
    return J;
  }
  // the fourth derivatives, summed with the weights: a row has two of the places, an entry the others, in order
  void fourths(int kind, int c, const double *H, rxAdjJet &J) const {
    const double *w = rxAdjJet::weights();
    for (int e = pr.eM[12 + kind]; e < pr.eM[13 + kind]; ++e) {
      const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW - (12 + kind) * RXADJ_MSTEP;
      if (j / (n * n) != c) continue;
      int p[4] = {j % (n * n) / n, j % n, q[1] - nb, q[2] - nb};
      do J.C[(size_t)p[2] * n + p[3]] += w[(size_t)p[0] * n + p[1]] * H[q[3]]; while (std::next_permutation(p, p + 4));
    }
  }
  // whether a contracted direction moves A
  bool etas(const rxAdjJet &A) const {
    for (int l = 0; l < pr.con; ++l) for (int a = 0; pm(l) >= 0 && a < n; ++a) {
      if (A.g[pm(l)] != 0.0 || A.h(pm(l), a) != 0.0) return true;
      for (int b = 0; b < n; ++b) if (A.t(pm(l), a, b) != 0.0) return true;
    }
    // (the fourth ones are summed over two contracted places)
    return std::any_of(A.C.begin(), A.C.end(), [](double d) { return d != 0.0; });
  }
  // whether f() of c (eq: its equation) reads the time, by the model and the data, not by a value at a time: the
  // flags row holds 8 for each way f() does, 1024 for each way the equation does (contracted expansions)
  bool readsTime(int c, const double *H, bool eq) const {
    const int v = (int)mod(7, c, H, 0.0).v;
    return eq ? v >= 1024 : (v & 1023) >= 8;
  }
  // whether the modifier of this kind of c reads one of the directions [0, d1), by the model: it has a gradient row
  bool inModel(int kind, int c, int d1) const {
    for (int e = pr.eM[kind]; e < pr.eM[kind + 1]; ++e) {
      const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW - kind * RXADJ_MSTEP;
      if (j / (n + 3) != c || j % (n + 3) != n + 1) continue;
      for (int d = 0; d < d1; ++d) if (pm(d) == q[1] - nb) return true;
    }
    return false;
  }
  // whether a contracted direction is in the f() or the alag() of c
  bool contractedIn(int c) const { return inModel(0, c, pr.con) || inModel(1, c, pr.con); }
  // alag() of c as read for record i (own: for this one, if it was)
  template <class E> rxAdjJet lagOf(E &eng, int i, int c, int own = -1) {
    if (i < 0 || pr.eM[2] == pr.eM[1]) return rxAdjJet(n, 0.0);
    const double *H = own >= 0 ? eng.lagMods(own) : NULL;
    return mod(1, c, H != NULL ? H : eng.lagMods(i), 0.0);
  }
  // whether what the distance rows of this kind are of jumps at the time t
  bool jumps(int kind, int c, const double *H, double t) const {
    return fabs(mod(kind, c, H, 1.0).v) <= 1e-12 * (1.0 + fabs(t));
  }
  // f() of c, of a dose that moves with the lag jet L and reads it where it lands (land), at t, from its rows H:
  // F + F_t D + F_tt D^2 / 2 + F_ttt D^3 / 6, along which the dose history moves too
  rxAdjJet fRows(int c, const double *H, const rxAdjJet &L, bool land, double t) {
    rxAdjJet F = mod(0, c, H, 1.0);
    // (the fourth derivatives of the time rows are not formed: by the model, not by what they are at this time)
    if (rxAdjJet::weights() != NULL && land && readsTime(c, H, false) && inModel(1, c, nd) && contractedIn(c))
      bad = contractedTime;
    if (L.flat() || !land) return F;
    if ((int)mod(7, c, H, 0.0).v & 2) bad = "an f() whose derivative in time is not written";
    if (jumps(8, c, H, t)) bad = "a dose that a direction moves lands where its f() is not smooth in time";
    const rxAdjJet r[3] = {mod(4, c, H, 0.0), mod(5, c, H, 0.0), mod(6, c, H, 0.0)};
    return along(F, r, L);
  }
  // F + r_1 D + r_2 D^2 / 2 + r_3 D^3 / 6, D = L - L(now)
  rxAdjJet along(rxAdjJet F, const rxAdjJet *r, const rxAdjJet &L) const {
    rxAdjJet D(L), P(n, 1.0);
    D.v = 0.0;
    double fac = 1.0;
    for (int k = 1; k <= 3; ++k) { P = P * D; fac /= k; F.add(fac, r[k - 1] * P); }
    return F;
  }
  // the times of the dose history h that a modifier reads and that do not move with L, by their lag jet
  struct Clock { rxAdjJet L; std::vector<int> at; };
  // whether a contracted direction is in a lag of the doses of those times
  bool contractedIn(const std::vector<Clock> &K) const {
    const int nc = lsAdjNc(jl.ind, jl.op);
    for (const Clock &x : K) for (int q : x.at) if (inModel(1, (q - 4) % nc, pr.con)) return true;
    return false;
  }
  // h with those times moved by d
  static std::vector<double> moved(const std::vector<double> &h, const std::vector<int> &at, int nc, double d) {
    std::vector<double> g(h);
    for (int q : at) {
      if (q < 4) { g[q] = h[q] + d; continue; }
      const int any = q < 4 + nc ? 0 : 1;   // (the time of the last dose, of the first one)
      if (h[any] == h[q]) g[any] = h[any] + d;
      g[q] = h[q] + d;
    }
    return g;
  }
  static constexpr double clockStep = 4e-3;
  // the step for the times `at`, read at t: well inside what is left to t, where sqrt(tad()) has a singularity
  static double stepOf(const std::vector<double> &h, const std::vector<int> &at, double t) {
    double d = clockStep;
    for (int q : at) if (fabs(t - h[q]) > 1e-9) d = std::min(d, std::max(fabs(t - h[q]) / 40.0, clockStep / 8.0));
    return d;
  }
  // the lag jet of the dose into c that set the time tl (0: that of record none)
  template <class E> rxAdjJet lagAt(E &eng, int c, double tl, int none) {
    const int j = jl.setBy(c, tl);
    if (jl.still(c, tl) || (j >= 0 && j == none)) return rxAdjJet(n, 0.0);
    if (j < 0) bad = "a dosing modifier that reads the time of a dose without a record";
    return lagOf(eng, j, c);
  }
  // value(): the modifier, of record i, with the history on the subject; jet(h): its derivatives with the history h
  // (the value can rest where they do not: a coefficient that is 0); own: the times that this record set stand
  // still (its steady state reads f() at the record, right after its own doses)
  template <class E, class V, class G>
  std::vector<Clock> clocks(E &eng, int i, int hist, const rxAdjJet &L, V &&value, G &&jet, bool own = false) {
    std::vector<Clock> K;
    const double *h0 = jl.history(hist);
    if (h0 == NULL) return K;
    const int nc = lsAdjNc(jl.ind, jl.op);
    const std::vector<double> h(h0, h0 + lsAdjDoseLen(nc));
    auto at = [&](const std::vector<double> &g) {
      double v = 0.0;
      eng.during(i, [&] {
        const rxDoseReadAt rd(jl.ind, i);
        const rxAdjHistAt hs(jl.ind, g.data());
        v = value();
      });
      return v;
    };
    const double v0 = at(h);
    const rxAdjJet J0 = jet(h);
    auto differs = [&](const std::vector<double> &g) { return at(g) != v0 || !jet(g).same(J0); };
    auto reads = [&](const std::vector<int> &q) {   // (both sides: it can be at an extremum or at a kink)
      return differs(moved(h, q, nc, clockStep)) || differs(moved(h, q, nc, -clockStep)); };
    std::vector<rxAdjJet> last[2];   // of the dose that is the last, the first of all
    for (int q = 4; q < 4 + 2 * nc; ++q) {
      const int c = (q - 4) % nc;
      if (c >= nb || !R_FINITE(h[q])) continue;
      if (!reads({q})) continue;
      const rxAdjJet M = lagAt(eng, c, h[q], own ? i : -1);
      const int any = (q - 4) / nc;
      if (h[any] == h[q]) last[any].push_back(M);
      if (h[any] == h[q] && !last[any][0].same(M) && reads({any}))
        bad = "a dosing modifier that reads the time of the last or first dose, where two doses land that move apart";
      if (M.same(L)) continue;
      auto k = std::find_if(K.begin(), K.end(), [&](const Clock &x) { return x.L.same(M); });
      if (k == K.end()) { K.push_back({M, {}}); k = K.end() - 1; }
      k->at.push_back(q);
    }
    return K;
  }
  // rows(h): the jet of a modifier with the history h, which moves with L; the times K[k ..] move with their own lags
  // (central differences of its rows, of order 6: it is an expression, not a solve)
  template <class Fn>
  rxAdjJet clocked(Fn &&rows, const std::vector<Clock> &K, size_t k, const std::vector<double> &h, const rxAdjJet &L,
                   double t) {
    if (k == K.size()) return rows(h);
    static const double w[3][4] = {{0.0, 45.0 / 60.0, -9.0 / 60.0, 1.0 / 60.0},
      {-490.0 / 180.0, 270.0 / 180.0, -27.0 / 180.0, 2.0 / 180.0}, {0.0, -13.0 / 8.0, 1.0, -1.0 / 8.0}};
    const int nc = lsAdjNc(jl.ind, jl.op);
    const double step = stepOf(h, K[k].at, t);
    const rxAdjJet F = clocked(rows, K, k + 1, h, L, t);
    rxAdjJet r[3] = {F.times(0.0), F.times(w[1][0]), F.times(0.0)};
    for (int m = 1; m <= 3; ++m) for (double s : {1.0, -1.0}) {
      const rxAdjJet G = clocked(rows, K, k + 1, moved(h, K[k].at, nc, s * m * step), L, t);
      r[0].add(s * w[0][m], G); r[1].add(w[1][m], G); r[2].add(s * w[2][m], G);
    }
    double u = 1.0;
    for (rxAdjJet &x : r) { u /= step; x = x.times(u); }
    return along(F, r, rxAdjJet(K[k].L).add(-1.0, L));
  }
  // f() of the dose of record i into c that lands at tLand (land: it is read there), read at t with the history hist,
  // whose times move with ref unless they have a lag of their own.  own: as for clocks()
  static constexpr const char *contractedTime =
    "a contracted direction in the f() or the lag of a dose that moves, with an f() that reads the time";
  template <class E> rxAdjJet fOf(E &eng, int i, int hist, int c, const rxAdjJet &L, bool land, const rxAdjJet &ref,
                                  double tLand, double t, bool own = false) {
    const double *h0 = jl.history(hist), *H = eng.mods(i, tLand, t, h0);
    if (h0 == NULL || !((int)mod(7, c, H, 0.0).v & 1)) return fRows(c, H, L, land, t);
    std::vector<double> y(rxEffNeq(jl.ind, jl.op), 0.0);
    const std::vector<Clock> K = clocks(eng, i, hist, ref, [&] {
      return getAmt(jl.ind, jl.ind->id, c, 1.0, t, y.data()); },
      [&](const std::vector<double> &g) { return mod(0, c, eng.mods(i, tLand, t, g.data()), 1.0); }, own);
    const std::vector<double> h(h0, h0 + lsAdjDoseLen(lsAdjNc(jl.ind, jl.op)));
    const rxAdjJet F = clocked(
      [&](const std::vector<double> &g) { return fRows(c, eng.mods(i, tLand, t, g.data()), L, land, t); },
      K, 0, h, ref, t);
    if (rxAdjJet::weights() != NULL && !K.empty() && (contractedIn(c) || contractedIn(K))) bad = contractedTime;
    if (!F.finite()) bad = "an f() that has no derivative in the time of a dose just before it";
    return F;
  }
  // the rate of an infusion of the list and its duration
  template <class E> void window(E &eng, const rxAdjTanWin &w, rxAdjJet &Rt, rxAdjJet &D) {
    const rxAdjJet L = lagOf(eng, w.rec, w.c), O0(n, 0.0);   // (also in a steady state: its f() is read where it lands)
    const rxAdjJet F = fOf(eng, w.rec, w.hist, w.c, L, w.atLand, w.atLand ? L : O0, w.t0, w.tRead);
    const double *H = eng.mods(w.rec, w.t0, w.tRead, jl.history(w.hist));   // (of the last evaluation)
    const bool isRate = w.kind == rxTanModRate, mdl = isRate || w.kind == rxTanModDur;
    const rxAdjJet M = mod(isRate ? 2 : 3, w.c, H, isRate ? w.R : w.D);
    if (mdl && ((int)mod(7, w.c, H, 0.0).v & 4)) {
      std::vector<double> y(rxEffNeq(jl.ind, jl.op), 0.0);
      const int id = jl.ind->id;
      if (!clocks(eng, w.rec, w.hist, O0, [&] { return isRate ? getRate(jl.ind, id, w.c, 1.0, w.tRead, y.data()) :
              getDur(jl.ind, id, w.c, 1.0, w.tRead, y.data()); }, [&](const std::vector<double> &g) {
              return mod(isRate ? 2 : 3, w.c, eng.mods(w.rec, w.t0, w.tRead, g.data()), 0.0); }).empty())
        bad = "a rate() or dur() that reads the time of a dose that a direction moves";
    }
    if (mdl && jl.rereadMoves(w, [&](int i, double t) {
          return !mod(isRate ? 2 : 3, w.c, eng.mods(i, t, t, NULL), M.v).same(M); })) bad = rxAdjRecList::badReread;
    const double amt = w.R0 * w.D0;
    switch (w.kind) {
    case rxTanFixRate: Rt = rxAdjJet(n, w.R); D = F.times(w.D0); return;
    case rxTanFixDur: Rt = F.times(w.R0); D = rxAdjJet(n, w.D); return;
    default: break;
    }
    // (R and D have the product amt F; a constant infusion has no duration)
    const rxAdjJet O = w.D > 0.0 ? (F * M.inv()).times(amt) : O0;
    Rt = isRate ? M : O; D = isRate ? O : M;
  }
  // before the list reads its own rows: it adds up the quadratures of the infusions with `more`
  template <class E> void read(E &eng) {
    rows(eng);
    none = bad;
  }
  // what weigh() left is of the pass before
  void unweigh() {
    for (rxAdjJet &A : W) A.C.clear();
    noneCon = NULL;
  }
  // the modifiers once more, with the weights w of a contracted set (n x n over the parameters), known with the seeds
  template <class E> void weigh(E &eng, const double *w) {
    if (none != NULL || pr.eM[4] == pr.eM[0]) return;
    rxAdjJet::weights() = w; again = true; bad = NULL;
    rows(eng);
    rxAdjJet::weights() = NULL; again = false;
    noneCon = bad; bad = none;
  }
  // the tangents whose costates w adds up beside that of its state
  void summed(rxAdjTanWin &w) const {
    for (const Tan &x : tans) if (x.v == w.c) w.more.push_back(x.m);
    if (pr.con > 0 && pr.sumOf(w.c) >= 0) w.more.push_back(pr.sumOf(w.c));
  }
  // whether a contracted direction moves a record or an infusion
  bool etaMoves() const {
    return std::any_of(W.begin(), W.end(), [&](const rxAdjJet &A) { return etas(A); }) ||
      std::any_of(R.begin(), R.end(), [&](const Term &x) {
        return x.c >= 0 && (etas(x.tau) || etas(x.m) || etas(x.B)); });
  }
  template <class E> void rows(E &eng) {
    layout();
    for (const rxAdjTanWin &w : jl.W) W.push_back(rxAdjJet(n, w.R));
    if (pr.eM[4] == pr.eM[0]) { rxMemResize(adjointSweep, R, jl.R.size()); return; }   // (no modifier)
    std::vector<rxAdjJet> D(jl.W.size());
    for (size_t q = 0; q < jl.W.size(); ++q) if (jl.W[q].c < nb) {
      rxAdjTanWin &w = jl.W[q];
      window(eng, w, W[q], D[q]);
      w.pair = !W[q].flat() || pr.con > 0;   // (its fourth derivatives are not known yet: weigh())
      if (w.pair && !again) summed(w);
    }
    for (size_t i = 0; i < jl.R.size(); ++i) {
      R.emplace_back();
      if (jl.R[i].c >= 0 && jl.R[i].c < nb) term(eng, (int)i, D);
    }
  }
  void layout() {
    n = pr.nVar - pr.nB; nb = pr.nB; nd = pr.nDir; npr = pr.npr;
    tans.clear(); own.clear(); R.clear(); W.clear();
    for (int v = 0; v < nb; ++v) own.push_back(v);
    for (int l = 0; l < nd; ++l) for (int v = 0; pm(l) >= 0 && v < nb; ++v) {
      const int m = tan(l, v);
      if (m >= 0 && m < nb) { tans.push_back({l, v, m}); own[m] = v; }
    }
    tan2.clear();
    for (const Tan &u : tans) for (int a = 0; a < nd; ++a) {
      const int q = tan(a, u.m);
      if (q >= 0 && std::none_of(tan2.begin(), tan2.end(), [q](const Tan2 &z) { return z.q == q; }))
        tan2.push_back({a, q, u});
    }
  }
  // whether the time of the entry moves with the lag
  static bool lands(const rxAdjRec &r) { return r.lag && !(r.per && r.shift == 0); }
  template <class E> void term(E &eng, int i, const std::vector<rxAdjJet> &D) {
    const rxAdjRec &r = jl.R[i];
    Term &x = R[i];
    x.c = r.c; x.m = rxAdjJet(n, r.g); x.B = rxAdjJet(n, 0.0);
    if (r.sw < 0) {
      const rxAdjTanWin &w = jl.W[r.win];
      x.tau = D[r.win];
      if (!w.per) x.tau.add(1.0, lagOf(eng, w.rec, r.c, w.recOff));
    } else x.tau = lands(r) ? lagOf(eng, r.src, r.c) : rxAdjJet(n, 0.0);
    if (r.sw == 0 && r.b != 0.0) {
      const rxAdjJet F = fOf(eng, r.src, r.hist, r.c, x.tau, !r.per, x.tau, r.t, r.t, r.per);
      if (r.timesX) { x.m = F.times(r.b); x.mult = !x.m.flat(); x.m.v = r.g; } else x.B = F.times(r.b);
    }
    x.on = !(x.tau.flat() && x.B.flat() && !x.mult);
    for (int d = 0; d < nd; ++d) if (tan(d, r.c) < 0 && (g(x.B, d) != 0.0 || g(x.m, d) != 0.0))
      bad = "a direction in the f() of a dose whose tangent the solve does not carry";
  }
  bool carries(int s) const override {
    return s < nb || std::find(pr.tan, pr.tan + (size_t)nd * nb, s) != pr.tan + (size_t)nd * nb;
  }
  bool on(int i) const override { return i >= 0 && i < (int)R.size() && R[i].on; }

  // ---- one record ----
  struct Side {
    std::vector<double> ft, ftg;                  // f_t and its gradient (nb x nVar), when there are any
    std::vector<double> F, J, H, z1, z2, P, f2;   // rates; companion; F_a (nd x nb), z'', P_ab and f_ab (nb x npr)
    std::vector<char> off;
  } sd[2];
  // per set, whether reverse() met a costate on a tangent that the record moves (2: whose part of the others' is not
  // formed)
  std::vector<char> seeded;
  std::vector<double> U, Y, WV, Q, g0, g1, y0, y1, dz;
  // fn(q, k): the infusions q that run before (post = 0) or after entry i, k of each
  template <class Fn> void running(int i, int post, Fn &&fn) const {
    const rxAdjRec &r = jl.R[i];
    if (r.per) {
      if (r.shift == 0) { if (post) fn(r.win, r.sw); return; }   // (the others: the same on both sides)
      for (const rxAdjPer &P : jl.P) if ((P.sh == i || P.out == i) && P.win >= 0) fn(P.win, P.nSh);
      return;
    }
    // (in the part of the solve right before or after the record: rxAdjRecList::eachRun())
    jl.eachRun(r.seq + post, [&](int q) { if (jl.W[q].c < nb) fn(q, 1); });
  }
  // the entries of the second derivatives of the base equations along the vectors V (nd x nb, and the parameters)
  void second(const std::vector<double> &V, Side &S) {
    const int nV = pr.nVar;
    rxMemAssign(adjointSweep, WV, (size_t)nd * nV, 0.0);
    for (int d = 0; d < nd; ++d) {
      std::copy_n(V.begin() + (size_t)d * nb, nb, WV.begin() + (size_t)d * nV);
      if (pm(d) >= 0) WV[(size_t)d * nV + nb + pm(d)] = 1.0;
    }
    for (int e = 0; e < pr.e1; ++e) {
      const int *q = pr.h2 + 4 * e, i = q[0], u = q[1], r = q[2];
      const double v = S.H[q[3]];
      if (v == 0.0 || S.off[i] || r >= nV) continue;   // (r = nV: a first derivative, adjContract.h)
      pairs([&](int a, int b, int k) {
        const double *A = &WV[(size_t)a * nV], *B = &WV[(size_t)b * nV];
        S.f2[(size_t)i * npr + k] += v * (A[u] * B[r] + (u != r ? A[r] * B[u] : 0.0));
      });
    }
  }
  // f_t of the base states (it adds to z''), and its terms of the second derivative along the landing time
  void timeRows(Side &S, double t, bool shift) {
    const int nV = pr.nVar, st = n + 3;
    S.ft.clear(); S.ftg.clear();
    for (int e = pr.eM[9]; e < pr.eM[12]; ++e) {
      const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW - 9 * RXADJ_MSTEP, k = j / RXADJ_MSTEP;
      const int s = (j % RXADJ_MSTEP) / st, m = (j % RXADJ_MSTEP) % st;
      const double v = S.H[q[3]];
      if (S.off[s]) continue;
      if (k == 2) {
        if (!shift && fabs(v) <= 1e-12 * (1.0 + fabs(t)))
          bad = "a dose that a direction moves lands where a right-hand side has no derivative in time";
        continue;
      }
      if (S.ft.empty()) {
        rxMemAssign(adjointSweep, S.ft, 2 * (size_t)nb, 0.0); rxMemAssign(adjointSweep, S.ftg, (size_t)nb * nV, 0.0);
      }
      if (m == n + 2) S.ft[(size_t)k * nb + s] = v;
      else if (k == 0) S.ftg[(size_t)s * nV + q[1]] = v;
    }
    if (shift && !S.ft.empty() && std::any_of(S.ft.begin(), S.ft.end(), [](double d) { return d != 0.0; }))
      bad = "a direction moves the lag or a stop of a steady state whose equations read the time";
    for (int s = 0; !S.ft.empty() && s < nb; ++s) S.z2[s] += S.ft[s];
  }
  void timePart(const Term &x, Side &S) {   // (after second(): WV)
    const int nV = pr.nVar;
    if (S.ft.empty()) return;
    std::vector<double> d(nd);
    for (int s = 0; s < nb; ++s) {
      for (int a = 0; a < nd; ++a) {
        d[a] = 0.0;
        for (int u = 0; u < nV; ++u) d[a] += S.ftg[(size_t)s * nV + u] * WV[(size_t)a * nV + u];
      }
      pairs([&](int a, int b, int k) {
        const double ta = g(x.tau, a), tb = g(x.tau, b);
        S.f2[(size_t)s * npr + k] += ta * d[b] + tb * d[a] + S.ft[(size_t)nb + s] * ta * tb + S.ft[s] * h(x.tau, a, b);
      });
    }
  }
  // J v on the base states (rows that are off: 0)
  template <class E> void times(E &eng, const Side &S, const double *v, double *out, int inc = 1) {
    for (int s = 0; s < nb; ++s) if (!S.off[s])
      eng.eachJ(S.J, s, [&](int j, double d) { if (j < nb) out[(size_t)s * inc] += d * v[(size_t)j * inc]; });
  }
  template <class E>
  void side(E &eng, int i, int post, double t, const std::vector<double> &y, std::vector<double> &V) {
    Side &S = sd[post];
    const rxAdjJet &L = R[i].tau;
    const bool none = post ? jl.R[i].half : jl.R[i].shift != 0;   // (no such side)
    rxMemAssign(adjointSweep, S.F, y.size(), 0.0); rxMemAssign(adjointSweep, S.z1, (size_t)nd * nb, 0.0);
    rxMemAssign(adjointSweep, S.z2, nb, 0.0); rxMemAssign(adjointSweep, S.P, (size_t)nb * npr, 0.0);
    rxMemAssign(adjointSweep, S.f2, (size_t)nb * npr, 0.0); rxMemAssign(adjointSweep, S.off, nb, 1);
    if (!none) rhs(eng, i, post, t, y);
    rxMemAssign(adjointSweep, V, (size_t)nd * nb, 0.0);
    for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v) {
      const int q = tan(d, v);
      const size_t at = (size_t)d * nb + v;
      S.z1[at] = (q >= 0 ? S.F[q] : 0.0) + S.z2[v] * g(L, d);
      V[at] = (q >= 0 ? y[q] : 0.0) + S.F[v] * g(L, d);
    }
    if (!none) {
      second(V, S); timePart(R[i], S);
      running(i, post, [&](int q, int k) {
        const int c = jl.W[q].c;
        if (!S.off[c]) pairs([&](int a, int b, int p) { S.f2[(size_t)c * npr + p] += k * h(W[q], a, b); });
      });
    }
    pairs([&](int a, int b, int k) {
      const double ta = g(L, a), tb = g(L, b), tab = h(L, a, b);
      const double *za = &S.z1[(size_t)a * nb], *zb = &S.z1[(size_t)b * nb];
      for (int v = 0; v < nb; ++v)
        S.P[(size_t)v * npr + k] = za[v] * tb + zb[v] * ta - S.z2[v] * ta * tb + S.F[v] * tab;
    });
  }
  // whether entry i of a steady state moves something inside its interval (else only the time at which a bolus lands)
  bool inRegimen(int i) const {
    return jl.R[i].shift >= 0 || std::any_of(jl.P.begin(), jl.P.end(), [i](const rxAdjPer &P) {
      return (P.sh == i || P.out == i) && P.win >= 0; });
  }
  // the rates and their derivatives at y
  template <class E> void rhs(E &eng, int i, int post, double t, const std::vector<double> &y) {
    Side &S = sd[post];
    for (int s = 0; s < nb; ++s) S.off[s] = eng.isOff(i, own[own[s]], post != 0);
    eng.f(i, post != 0, t, y.data(), S.F.data());
    // (f has the inputs from before the record; a shift: those that run)
    for (int q = 0; post && jl.R[i].shift == 0 && q < 2; ++q) running(i, q, [&](int w, int k) {
      if (!S.off[jl.W[w].c]) inputTo(W[w], q ? k : -k, jl.W[w].c, S.F.data()); });
    eng.hess(t, y.data(), S.J, S.H, post != 0);
    times(eng, S, S.F.data(), S.z2.data());
    timeRows(S, t, jl.R[i].per && inRegimen(i));
  }
  // sc times the input A into c, on the rates of c and of its tangents
  void inputTo(const rxAdjJet &A, double sc, int c, double *F) const {
    F[c] += sc * A.v;
    for (int a = 0; a < nd; ++a) if (tan(a, c) >= 0) F[tan(a, c)] += sc * g(A, a);
    for (const Tan2 &x : tan2) if (x.u.v == c) F[x.q] += sc * h(A, x.u.l, x.a);
  }
  // Q of entry i at time t between the states ym and yp
  template <class E> void jump(E &eng, int i, double t, const std::vector<double> &ym, const std::vector<double> &yp) {
    const Term &x = R[i];
    const int c = x.c;
    const bool mv = !x.tau.flat();
    const double X = ym[c], m = x.m.v;
    auto G = [&](int v) { return own[v] == c || v == c ? m : 1.0; };
    rxMemAssign(adjointSweep, Q, (size_t)nb * npr, 0.0);
    if (mv) { side(eng, i, 1, t, yp, Y); side(eng, i, 0, t, ym, U); }
    else {
      rxMemAssign(adjointSweep, U, (size_t)nd * nb, 0.0);
      for (int d = 0; d < nd; ++d) for (int v = 0; v < nb; ++v)
        if (tan(d, v) >= 0) U[(size_t)d * nb + v] = ym[tan(d, v)];
    }
    auto Ua = [&](int a, int v) { return U[(size_t)a * nb + v]; };
    // the derivatives of m x_v along a, b (of a base state v that m scales)
    auto mU = [&](int a, int b, int v) {
      return !x.mult ? 0.0 : g(x.m, a) * Ua(b, v) + g(x.m, b) * Ua(a, v) + h(x.m, a, b) * ym[v];
    };
    pairs([&](int a, int b, int k) {
      double *q = &Q[k];
      if (mv) for (size_t v = 0; v < (size_t)nb; ++v)
        q[v * npr] = G((int)v) * sd[0].P[v * npr + k] - sd[1].P[v * npr + k];
      q[(size_t)c * npr] += mU(a, b, c) + h(x.B, a, b);
      for (const Tan &y : tans) if (y.v == c) {
        double &o = q[(size_t)y.m * npr];
        o += t3(x, y.l, a, b, X, Ua(a, c), Ua(b, c)) + mU(a, b, y.m);
      }
    });
    if (mv) moving(eng, x, c, X);
  }
  // the derivatives along a, b of B_l + m_l X (Xa, Xb: of X)
  double t3(const Term &x, int l, int a, int b, double X, double Xa, double Xb) const {
    return t(x.B, l, a, b) + (!x.mult ? 0.0 : t(x.m, l, a, b) * X + h(x.m, l, a) * Xb + h(x.m, l, b) * Xa);
  }
  // the terms of g tau_l on the tangents
  template <class E> void moving(E &eng, const Term &x, int c, double X) {
    const Side &A = sd[0], &B = sd[1];
    const double m = x.m.v;
    auto G = [&](int v) { return v == c ? m : 1.0; };
    rxMemAssign(adjointSweep, g0, nb, 0.0); rxMemAssign(adjointSweep, g1, (size_t)nd * nb, 0.0);
    for (int v = 0; v < nb; ++v) {
      g0[v] = G(v) * A.F[v] - B.F[v];
      for (int a = 0; a < nd; ++a)
        g1[(size_t)a * nb + v] = G(v) * A.z1[(size_t)a * nb + v] - B.z1[(size_t)a * nb + v] +
          (v == c ? g(x.m, a) * A.F[c] : 0.0);
    }
    // J- P- and J+ (G P- + the second derivatives of the map of x), on x
    std::vector<double> jm((size_t)nb * npr, 0.0), jp((size_t)nb * npr, 0.0), w(A.P);
    pairs([&](int a, int b, int k) {
      double &o = w[(size_t)c * npr + k];
      o = m * o + h(x.B, a, b);
      if (x.mult) o += g(x.m, a) * U[(size_t)b * nb + c] + g(x.m, b) * U[(size_t)a * nb + c] + h(x.m, a, b) * X;
    });
    for (int k = 0; k < npr; ++k) {
      times(eng, A, &A.P[k], &jm[k], npr);
      times(eng, B, &w[k], &jp[k], npr);
    }
    for (const Tan &y : tans) {
      const double tl = g(x.tau, y.l), ml = y.v == c ? g(x.m, y.l) : 0.0;
      pairs([&](int a, int b, int k) {
        const size_t at = (size_t)y.v * npr + k;
        double g2 = G(y.v) * (A.f2[at] + jm[at]) - B.f2[at] - jp[at];
        if (y.v == c && x.mult)
          g2 += h(x.m, a, b) * A.F[c] + g(x.m, a) * A.z1[(size_t)b * nb + c] + g(x.m, b) * A.z1[(size_t)a * nb + c];
        Q[(size_t)y.m * npr + k] += g0[y.v] * t(x.tau, y.l, a, b) + g1[(size_t)a * nb + y.v] * h(x.tau, y.l, b) +
          g1[(size_t)b * nb + y.v] * h(x.tau, y.l, a) + tl * g2 + ml * A.P[(size_t)c * npr + k];
      });
    }
  }
  // Entry i at time t, before the list reverses it: the pair rows.  dz: what the costates of the base states gain once
  // they have been through G; y: the state after it
  // (y1 and y0 of an entry that a steady state adds: its record leaves the jumps of the tangents at all of them)
  template <class E> void sides(E &eng, int i, double t) {
    std::vector<double> J;
    eng.jac(t, y1.data(), J, true);
    const Row row = [&](int s, const std::function<void(int, double)> &fn) { eng.eachJ(J, s, fn); };
    const Off off = [&](int s) { return eng.isOff(i, s, true); };
    int e = i;
    while (e + 1 < (int)jl.R.size() && jl.adds(e + 1) && jl.R[e + 1].src == jl.R[i].src) ++e;
    for (; e > i; --e) forward(e, off, row, y1, -1.0);
    y0 = y1;
    forward(i, off, row, y0, -1.0);
  }
  template <class E> void reverse(E &eng, int i, double t, const std::vector<double> &y) {
    y1 = y; y0 = y; eng.before(i, y0); bad = none;
    jl.landed = jl.R[i].shift < 0;
    if (jl.adds(i)) sides(eng, i, t);
    else if (jl.R[i].shift == 0 && (R[i].mult || moves(i)) && !preTan(eng.tanRecs(), i, y0))
      bad = "a record of a state whose tangents have records of their own at that time";
    jump(eng, i, t, y0, y1);
    rxMemAssign(adjointSweep, dz, (size_t)eng.nSet * nb, 0.0);
    rxMemAssign(adjointSweep, seeded, eng.nSet, 0);
    for (int k = 0; k < eng.nSet; ++k) reverseSet(eng, i, k);
  }
  template <class E> void reverseSet(E &eng, int i, int k) {
    if (pr.con > 0 && k == pr.con + 1) return;   // (the contracted set: adjConJump.h)
    double *row = pr.con > 0 && k > pr.con ? NULL : eng.row(k);
    for (int v = 0; row != NULL && v < nb; ++v) {
      const double z = eng.val(k, v), *q = &Q[(size_t)v * npr];
      if (z != 0.0) for (int p = 0; p < npr; ++p) row[p] += z * q[p];
    }
    for (const Tan &u : tans) if (feedOf(eng, R[i], u, eng.val(k, u.m), &dz[(size_t)k * nb])) seeded[k] = 1;
    if (deep(eng, i, k)) seeded[k] = 2;
    fail(bad != NULL || seeded[k] < 2 ? bad :
         "a costate on a second-order tangent of a dose that a direction moves", row);
  }
  // no pair row for this reason (NULL: there is one)
  void fail(const char *why, double *row) {
    if (why == NULL || row == NULL) return;
    if (why != said) rxSolveWarnPush(jl.ind->id, "second-order adjoint rows not formed: %s", why);
    said = why;
    std::fill_n(row, npr, NA_REAL);
  }
  // the end of a sweep: the pair row of a subject that has none
  void finish(double *row) { fail(none, row); }
  // y, the state before record i: its tangents become those before their own part of the record
  bool preTan(const rxAdjTanRecs *T, int i, std::vector<double> &y) const {
    return T == NULL || rxAdjPreTan{jl.ind, *T, jl.srcOf(i)}(R[i].c, own, moves(i), y);
  }
  // whether set k has a costate on the tangent of a tangent that entry i moves: its terms have fourth derivatives
  template <class E> bool deep(E &eng, int i, int k) const {
    return std::any_of(tans.begin(), tans.end(), [&](const Tan &u) {
      return own[u.v] != u.v && (own[u.v] == R[i].c || moves(i)) && eng.val(k, u.m) != 0.0; });
  }
  // what the costate z of the tangent u gives those of x (d: a set's part of dz); false: nothing
  template <class E> bool feedOf(E &eng, const Term &x, const Tan &u, double z, double *d) {
    const bool at = u.v == x.c;
    const double w = z * g(x.tau, u.l), gv = at ? x.m.v : 1.0;
    if (z == 0.0 || (!at && x.tau.flat())) return false;
    if (at) d[x.c] += z * g(x.m, u.l);
    if (w == 0.0) return true;
    if (!sd[0].off[u.v]) eng.eachJ(sd[0].J, u.v, [&](int j, double q) { if (j < nb) d[j] += w * gv * q; });
    if (!sd[1].off[u.v]) eng.eachJ(sd[1].J, u.v, [&](int j, double q) {
      if (j < nb) d[j] -= w * q * (j == x.c ? x.m.v : 1.0); });
    return true;
  }
  bool moves(int i) const { return !R[i].tau.flat(); }   // a direction moves its time
  bool feeds() const { return std::any_of(dz.begin(), dz.end(), [](double d) { return d != 0.0; }); }

  // ---- the infusions ----
  void close(int q, int k, double *row) const {
    rxAdjTanWin &w = jl.W[q];
    if (!w.pair || row == NULL) return;
    const double *s = w.sum(jl.L, k, rxAdjTanWin::Q), *more = w.sum(jl.L, k, rxAdjTanWin::nSum);
    pairs([&](int a, int b, int p) {
      row[p] += s[jl.L.nA] * h(W[q], a, b);
      size_t j = 0;
      for (const Tan &x : tans) if (x.v == w.c) row[p] += more[j++] * t(W[q], x.l, a, b);
      if (pr.con > 0 && k == pr.con + 1 && !W[q].C.empty())
        row[p] += contracted(q, w, pr.sumOf(w.c) >= 0 ? more[j] : 0.0, a, b);
    });
  }
  // the contracted set's part of an infusion: the fourth derivatives of its rate, and as at a step the third ones with
  // the costates of the directions' sets (z: the sum of the costate on the contracted state)
  double contracted(int q, rxAdjTanWin &w, double z, int a, int b) const {
    if (pm(a) < 0 || pm(b) < 0) return 0.0;
    const rxAdjJet &A = W[q];
    auto dual = [&](int c, int d) {
      double s = 0.0;
      for (int k = 0; k < pr.con; ++k) for (int l = 0; l < pr.con; ++l) s += pr.weight(k, l) * t(A, k, l, d);
      return s == 0.0 ? 0.0 : s * w.sum(jl.L, c < pr.con ? c : c + 2, rxAdjTanWin::Q)[jl.L.nA];
    };
    return z * A.C[(size_t)pm(a) * n + pm(b)] + dual(a, b) + dual(b, a);
  }
  // ---- the interval of a steady state, forward ----
  void rates(const rxAdjPer &P, int k, double *rate) const override {   // (they are 0 but for P.c)
    if (P.win >= 0 && jl.W[P.win].pair) { rate[P.c] = 0.0; input(P.win, k, rate); }
  }
  void input(int q, int k, double *rate) const override { inputTo(W[q], k, jl.W[q].c, rate); }
  // sc times the jump of the tangents at entry i of an interval, whose time only a duration moves, or at one that a
  // steady state adds; J at y
  void forward(int i, const Off &off, const Row &eachJ, std::vector<double> &y, double sc = 1.0) const override {
    const Term &x = R[i];
    const int c = x.c;
    if (!x.on) return;
    const rxAdjJet in = jl.R[i].sw != 0 ? W[jl.R[i].win].times(jl.R[i].sw) : rxAdjJet(n, 0.0);
    const double dI = in.v;
    for (int a = 0; a < nd; ++a) if (tan(a, c) >= 0) y[tan(a, c)] += sc * (g(x.B, a) - dI * g(x.tau, a));
    for (const Tan2 &z : tan2) {
      const Tan &u = z.u;
      const double tt = dI * g(x.tau, u.l) * g(x.tau, z.a);
      if (tt != 0.0 && !off(own[u.v])) eachJ(u.v, [&](int j, double d) { if (j == c) y[z.q] += sc * d * tt; });
      if (u.v == c)
        y[z.q] += sc * (h(x.B, u.l, z.a) - g(in, u.l) * g(x.tau, z.a) - g(in, z.a) * g(x.tau, u.l) -
                        dI * h(x.tau, u.l, z.a));
    }
  }
  // the state y that the record leaves without the term of the lag, F and J there
  void unshift(int i, const double *F, const double *H, const Off &off, const Row &eachJ,
               std::vector<double> &y) const override {
    if (!on(i)) return;
    const rxAdjJet &L = R[i].tau;
    std::vector<double> z2(nb, 0.0);
    for (int v = 0; v < nb; ++v) if (!off(own[own[v]]))
      eachJ(v, [&](int j, double d) { if (j < nb) z2[v] += d * F[j]; });
    for (int e = pr.eM[9]; e < pr.eM[10]; ++e) {   // (f_t: timeRows())
      const int *q = pr.h2 + 4 * e, j = q[0] - RXADJ_MROW - 9 * RXADJ_MSTEP;
      if (j % (n + 3) == n + 2 && !off(own[own[j / (n + 3)]])) z2[j / (n + 3)] += H[q[3]];
    }
    for (int a = 0; a < nd; ++a) for (int v = 0; v < nb; ++v)
      if (own[v] == v && tan(a, v) >= 0) y[tan(a, v)] += F[v] * g(L, a);
    for (const Tan2 &z : tan2) {
      const int v = z.u.v, q = tan(z.a, v);
      y[z.q] += F[z.u.m] * g(L, z.a) + h(L, z.u.l, z.a) * F[v] +
        g(L, z.u.l) * ((q >= 0 ? F[q] : 0.0) + z2[v] * g(L, z.a));
    }
  }
};
#endif
