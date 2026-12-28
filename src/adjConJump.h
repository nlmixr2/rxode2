// The jump of a contracted second-order state (adjContract.h) at a dosing record, and what it adds to the pair row of
// its set.  Included by lsoda_adjoint.cpp.
//
// A record is one more relation of the solve, x+ = Phi(x-, h), and s+ = sum_kl W_kl x_kl+ follows from it as S_k+ does.
// Phi = flow back over D o G o flow over D: D = tau(h) - tau, 0 at the point of evaluation, G the state map
// x_c := m(h) x_c + B(h) of the record, and a flow over D is sum_i D^i / i! x^(i), exact to the order that is read.
// All is done on (x, S_1 .. S_q, s) at once, a lifted number: the product of two of these has the parts
//   (uv)_k = u_k v + u v_k,   (uv)_s = u_s v + u v_s + 2 sum_kl W_kl u_k v_l
// and each part has its first derivatives along the directions and its second ones along their pairs.  Those of x- are
// 0 where the solve does not carry them (the rest is K_z z_ab-, the costate's own way back); so are the tangents of
// s-, and F_b, what is left of s_b+, joins C_a'F_b as at the steps (adjContract.h).
// When a contracted direction moves the record, s+ reads x- and S- through it: the transpose of that comes from unit
// directions beside the others.
#ifndef RX_ADJ_CON_JUMP_H
#define RX_ADJ_CON_JUMP_H

template <class Rule, class E> struct lsAdjConJump {
  struct Num { std::vector<double> v, a, p; };      // values; along the directions; along their pairs
  struct View { const double *x, *h; };             // a vector over the model states and the parameters (h NULL: 0)
  typedef std::vector<lsAdjCon::Ent> Ents;
  lsAdjCon &C; Rule &R; E &eng; const int i;
  const int n, q, m, N, nd, npr;                    // model states; contracted directions; blocks; positions; pairs
  int nA = 0;                                       // the directions, then the unit ones
  bool etas = false;                                // a contracted direction moves the record
  std::vector<int> pos;                             // a base state's position (block n + state), -1: none of these
  std::vector<double> J, H, H3, eh, YU, YV;         // the companion at the side that is worked on
  std::vector<char> off;
  lsAdjConJump(lsAdjCon &c, Rule &r, E &e, int i_) :
    C(c), R(r), eng(e), i(i_), n(c.n), q(c.q), m(c.q + 2), N(m * n), nd(r.nd), npr(r.npr), pos(r.nb, -1), off(N, 0) {
    for (int o = 0; o < N; ++o) if (base(o) >= 0) pos[base(o)] = o;
  }
  int base(int o) const { return o / n <= q ? C.st[o] : C.sumAt(o % n); }
  Num num(int len) const {
    Num x;
    rxMemAssign(adjointSweep, x.v, len, 0.0); rxMemAssign(adjointSweep, x.a, (size_t)len * nA, 0.0);
    rxMemAssign(adjointSweep, x.p, (size_t)len * npr, 0.0);
    return x;
  }
  // a function of the parameters as a lifted number
  Num lift(const rxAdjJet &A) const {
    Num x = num(m);
    x.v[0] = A.v;
    for (int a = 0; a < nd; ++a) x.a[a] = R.g(A, a);
    R.pairs([&](int a, int b, int k) { x.p[k] = R.h(A, a, b); });
    for (int l = 0; l < q; ++l) {
      x.v[1 + l] = R.g(A, l);
      for (int a = 0; a < nd; ++a) x.a[(size_t)(1 + l) * nA + a] = R.h(A, l, a);
      R.pairs([&](int a, int b, int k) { x.p[(size_t)(1 + l) * npr + k] = R.t(A, l, a, b); });
      for (int k = 0; k < q; ++k) {
        const double w = C.W[(size_t)k * q + l];
        x.v[1 + q] += w * R.h(A, k, l);
        for (int a = 0; a < nd; ++a) x.a[(size_t)(1 + q) * nA + a] += w * R.t(A, k, l, a);
      }
    }
    R.pairs([&](int a, int b, int k) {
      const int u = R.pm(a), v = R.pm(b);
      if (!A.C.empty() && u >= 0 && v >= 0) x.p[(size_t)(1 + q) * npr + k] = A.C[(size_t)u * A.n + v];
    });
    return x;
  }
  bool contracted(const Num &x) const {   // (a part of a block behind the first)
    auto any = [&](const std::vector<double> &z, int len) {
      return std::any_of(z.begin() + len, z.end(), [](double d) { return d != 0.0; }); };
    return any(x.v, 1) || any(x.a, nA) || any(x.p, npr);
  }
  // o += u X, u with one state per block, X with nx (into the states [i0, i0 + nx) of o)
  void mul(const Num &u, const Num &X, int nx, int i0, Num &o) const {
    term(u, X, nx, i0, o, 0, 0, 0, 1.0);
    for (int b = 1; b < m; ++b) { term(u, X, nx, i0, o, b, 0, b, 1.0); term(u, X, nx, i0, o, 0, b, b, 1.0); }
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l)
      term(u, X, nx, i0, o, 1 + k, 1 + l, 1 + q, 2.0 * C.W[(size_t)k * q + l]);
  }
  void term(const Num &u, const Num &X, int nx, int i0, Num &o, int bu, int bx, int bo, double cf) const {
    const double uv = cf * u.v[bu], *ua = &u.a[(size_t)bu * nA], *up = &u.p[(size_t)bu * npr];
    for (int s = 0; s < nx; ++s) {
      const size_t x = (size_t)bx * nx + s, y = (size_t)bo * (o.v.size() / m) + i0 + s;
      const double xv = cf * X.v[x], *xa = &X.a[x * nA], *xp = &X.p[x * npr];
      double *oa = &o.a[y * nA], *op = &o.p[y * npr];
      o.v[y] += uv * X.v[x];
      for (int a = 0; a < nA; ++a) oa[a] += ua[a] * xv + uv * xa[a];
      R.pairs([&](int a, int b, int k) { op[k] += up[k] * xv + uv * xp[k] + cf * (ua[a] * xa[b] + ua[b] * xa[a]); });
    }
  }
  // o[inc r] += J z over the rows
  void jac(const double *z, double *o, int inc) const {
    for (int r = 0; r < N; ++r) if (base(r) >= 0 && !off[r])
      eng.eachJ(J, base(r), [&](int j, double d) {
        if (j < R.nb && pos[j] >= 0) o[(size_t)r * inc] += d * z[(size_t)pos[j] * inc]; });
  }
  // o[inc (row0 + r)] += sc D2[u, v] of the entries' rows
  void ent(const Ents &E2, const std::vector<double> &Hv, int row0, View u, View v, double sc, double *o,
           int inc) const {
    auto at = [&](const View &z, int c) { return c < n ? z.x[c] : z.h != NULL ? z.h[c - n] : 0.0; };
    for (const lsAdjCon::Ent &e : E2) {
      const int r = row0 + e.i, a = C.cell[e.c].u, b = C.cell[e.c].r;
      if (off[r] || base(r) < 0) continue;
      o[(size_t)r * inc] += sc * Hv[e.k] * (at(u, a) * at(v, b) + (a != b ? at(u, b) * at(v, a) : 0.0));
    }
  }
  // ... of all rows, u and v over all positions (and the parameters)
  void bil(View u, View v, double *o, int inc) {
    ent(C.ex, H, 0, u, v, 1.0, o, inc);
    ent(C.es, H, n, u, v, 1.0, o, inc);
    ent(C.eg, H, (1 + q) * n, u, v, 1.0, o, inc);
    for (int b = 1; b < m; ++b) {
      ent(C.ex, H, b * n, {u.x + b * n, NULL}, v, 1.0, o, inc);
      ent(C.ex, H, b * n, u, {v.x + b * n, NULL}, 1.0, o, inc);
    }
    rxMemAssign(adjointSweep, YU, (size_t)q * n, 0.0); rxMemAssign(adjointSweep, YV, (size_t)q * n, 0.0);
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l) for (int s = 0; s < n; ++s) {
      const double w = C.W[(size_t)k * q + l];
      YU[(size_t)l * n + s] += w * u.x[(size_t)(1 + k) * n + s];
      YV[(size_t)l * n + s] += w * v.x[(size_t)(1 + k) * n + s];
    }
    for (int l = 0; l < q; ++l) {
      const View yu{&YU[(size_t)l * n], NULL}, yv{&YV[(size_t)l * n], NULL};
      for (const lsAdjCon::Ent &e : C.es) if (e.i / n == l) {
        const Ents one(1, {e.i % n, e.c, e.k});
        ent(one, H, (1 + q) * n, yu, v, 2.0, o, inc); ent(one, H, (1 + q) * n, u, yv, 2.0, o, inc);
      }
      ent(C.ex, H, (1 + q) * n, {u.x + (1 + l) * n, NULL}, yv, 2.0, o, inc);
    }
  }
  // the vectors of the directions of X, one after another, and their parameters
  std::vector<double> cols(const std::vector<double> &a, int nc) const {
    std::vector<double> z((size_t)nc * N);
    for (int c = 0; c < nc; ++c) for (int o = 0; o < N; ++o) z[(size_t)c * N + o] = a[(size_t)o * nc + c];
    return z;
  }
  View dir(const std::vector<double> &z, int a, bool par = true) const {
    return {&z[(size_t)a * N], par && a < nd ? &eh[(size_t)a * C.nh] : NULL}; }

  // ---- one side ----
  double t = 0.0;
  Num D, mj, B;              // the time that the record moves by, and its state map
  Num Z, r1;                 // the state there; its rates: the part that does not move with Z
  std::vector<double> ft;    // ... and their change in time
  // the values y that the solve has there
  void begin(const std::vector<double> &y, int post) {
    start(y);
    r1 = num(N);
    rates(y, post);
  }
  void rates(const std::vector<double> &y, int post) {
    auto &S = R.sd[post];
    rxMemAssign(adjointSweep, S.F, y.size(), 0.0); rxMemAssign(adjointSweep, S.z2, R.nb, 0.0);
    rxMemAssign(adjointSweep, S.off, R.nb, 1);
    R.rhs(eng, i, post, t, y);
    J = S.J; H = S.H;
    rxMemAssign(adjointSweep, ft, N, 0.0);
    std::vector<double> jz((size_t)N * nA, 0.0);
    for (int o = 0; o < N; ++o) off[o] = S.off[C.st[o % n]];
    for (int a = 0; a < nd; ++a) jac(&Z.a[a], &jz[a], nA);
    for (int o = 0; o < N; ++o) if (base(o) >= 0 && !off[o]) {
      r1.v[o] = S.F[base(o)];
      if (!S.ft.empty()) ft[o] = S.ft[base(o)];
      for (int a = 0; a < nd && o / n <= q; ++a) {
        const int d = R.tan(a, base(o));
        r1.a[(size_t)o * nA + a] = (d >= 0 ? S.F[d] : 0.0) - jz[(size_t)o * nA + a];
      }
    }
    own(y);
    if (etas && timeInEquations(S.H))
      R.bad = "a contracted direction moves a dose where a right-hand side reads the time";
    inputs(post);
    if (etas) third(y, post);
  }
  // whether the equation of a state that is on reads the time
  bool timeInEquations(const std::vector<double> &h) const {
    for (int s = 0; s < n; ++s) if (!off[s] && R.readsTime(C.st[s], h.data(), true)) return true;
    return false;
  }
  // the rates of s and of its tangents, from its equation
  void own(const std::vector<double> &y) {
    std::vector<double> ds(N, 0.0);   // (s is what its tangents say, not the solve's own)
    for (int o = (1 + q) * n; o < N; ++o) if (base(o) >= 0) ds[o] = Z.v[o] - y[base(o)];
    jac(ds.data(), r1.v.data(), 1);
    for (const lsAdjCon::Ent &e : C.hg) for (int a = 0; a < nd; ++a) {
      const size_t o = (size_t)(1 + q) * n + e.i;
      if (R.pm(a) == e.c - R.nb && !off[o]) r1.a[o * nA + a] += H[e.k];
    }
  }
  // the inputs: those of x and S_l are in the rates, but for the second derivatives
  void inputs(int post) {
    R.running(i, post, [&](int w, int k) {
      const int c = C.pos[R.jl.W[w].c];
      if (c < 0 || off[c]) return;
      const Num I = lift(R.W[w]);
      for (int b = 0; b < m; ++b) {
        const size_t o = (size_t)b * n + c;
        if (base((int)o) < 0) continue;
        if (b > q) r1.v[o] += k * I.v[b];
        for (int a = 0; b > q && a < nd; ++a) r1.a[o * nA + a] += k * I.a[(size_t)b * nA + a];
        for (int p = 0; p < npr; ++p) r1.p[o * npr + p] += k * I.p[(size_t)b * npr + p];
      }
    });
  }
  // the third derivatives of the rows of x along (F, ., .): the second ones, which are expressions, differentiated
  // along F (central differences of order 6)
  void third(const std::vector<double> &y, int post) {
    double r = 1.0;
    for (int s = 0; s < n; ++s) r = std::max(r, fabs(r1.v[s]) / (1.0 + fabs(Z.v[s])));
    const double h = 4e-3 / r, w[4] = {0.0, 45.0 / 60.0, -9.0 / 60.0, 1.0 / 60.0};
    rxMemAssign(adjointSweep, H3, H.size(), 0.0);
    std::vector<double> z(y), J1, H1;
    for (int k = 1; k <= 3; ++k) for (double sg : {1.0, -1.0}) {
      for (int s = 0; s < n; ++s) z[C.st[s]] = y[C.st[s]] + sg * k * h * r1.v[s];
      eng.hess(t, z.data(), J1, H1, post != 0);
      for (size_t e = 0; e < H3.size(); ++e) H3[e] += sg * w[k] / h * H1[e];
    }
  }
  // sum_i D^i / i! x^(i) of the state Z, but for i = 0
  Num flow() {
    const int nOrd = etas ? 4 : 2;
    Num X[5];
    X[1] = r1;
    const std::vector<double> za = cols(Z.a, nA), zp = cols(Z.p, npr);
    const View F{r1.v.data(), NULL};
    for (int a = 0; a < nA; ++a) jac(&Z.a[a], &X[1].a[a], nA);
    R.pairs([&](int a, int b, int k) {
      bil(dir(za, a), dir(za, b), &X[1].p[k], npr); jac(&Z.p[k], &X[1].p[k], npr); });
    X[2] = num(N);
    X[2].v = ft;
    jac(F.x, X[2].v.data(), 1);
    if (etas) higher(X, za, zp, F);
    Num T = X[nOrd];
    for (int o = nOrd; o > 0; --o) {
      Num P = num(N);
      mul(D, T, n, 0, P);
      T = P;
      for (std::vector<double> *z : {&T.v, &T.a, &T.p}) for (double &d : *z) d /= o;
      if (o > 1) add(T, X[o - 1], 1.0);
    }
    return T;
  }
  // x'' .. x'''' with what a fourth-order composite reads of each
  void higher(Num *X, const std::vector<double> &za, const std::vector<double> &zp, View F) {
    const std::vector<double> fa = cols(X[1].a, nA);
    X[3] = num(N); X[4] = num(N);
    const View G{X[2].v.data(), NULL};
    for (int a = 0; a < nA; ++a) { bil(dir(za, a), F, &X[2].a[a], nA); jac(&X[1].a[a], &X[2].a[a], nA); }
    R.pairs([&](int a, int b, int k) {
      double *o = &X[2].p[k];
      ent(C.ex, H3, 0, dir(za, a), dir(za, b), 1.0, o, npr);
      bil(dir(zp, k, false), F, o, npr); bil(dir(za, a), dir(fa, b, false), o, npr);
      bil(dir(za, b), dir(fa, a, false), o, npr); jac(&X[1].p[k], o, npr);
    });
    bil(F, F, X[3].v.data(), 1); jac(X[2].v.data(), X[3].v.data(), 1);
    for (int a = 0; a < nA; ++a) {
      double *o = &X[3].a[a];
      ent(C.ex, H3, 0, F, dir(za, a), 1.0, o, nA);
      for (int k = 0; k < 2; ++k) bil(F, dir(fa, a, false), o, nA);
      bil(dir(za, a), G, o, nA); jac(&X[2].a[a], o, nA);
    }
    ent(C.ex, H3, 0, F, F, 1.0, X[4].v.data(), 1);
    for (int k = 0; k < 3; ++k) bil(F, G, X[4].v.data(), 1);
    jac(X[3].v.data(), X[4].v.data(), 1);
  }
  static void add(Num &o, const Num &x, double sc) {
    for (size_t k = 0; k < o.v.size(); ++k) o.v[k] += sc * x.v[k];
    for (size_t k = 0; k < o.a.size(); ++k) o.a[k] += sc * x.a[k];
    for (size_t k = 0; k < o.p.size(); ++k) o.p[k] += sc * x.p[k];
  }

  // the record's own functions; the directions, and the unit ones when a contracted direction moves it
  void lifted(const typename Rule::Term &x) {
    nA = nd;
    D = lift(x.tau); mj = lift(x.m); B = lift(x.B);
    D.v[0] = 0.0;
    etas = contracted(D) || contracted(mj) || contracted(B);
    if (etas) { nA = nd + (1 + q) * n; D = lift(x.tau); mj = lift(x.m); B = lift(x.B); D.v[0] = 0.0; }
    rxMemAssign(adjointSweep, eh, (size_t)nd * C.nh, 0.0);
    for (int a = 0; a < nd; ++a) if (R.pm(a) >= 0) eh[(size_t)a * C.nh + R.pm(a)] = 1.0;
  }
  // The record between the states ym and yp: the pair row of the contracted set, and dz, what the costates of the
  // states before it gain once they have been through G
  void run(double t_, const std::vector<double> &ym, const std::vector<double> &yp, double *row, double *dz) {
    const auto &x = R.R[i];
    const rxAdjRec &r = R.jl.R[i];
    const bool mv = !x.tau.flat();
    const int c = C.pos[x.c];
    t = t_;
    if (c < 0) return;
    lifted(x);
    if (!mv) start(ym); else if (r.shift == 0) begin(ym, 0); else before(yp);
    for (int o = 0; o < nA - nd; ++o) if (base(o) >= 0) Z.a[(size_t)o * nA + nd + o] = 1.0;
    Num y = Z;
    if (mv && r.shift == 0) add(y, flow(), 1.0);
    map(y, c);
    if (mv && !r.half) after(y, yp);
    rowOf(y, row);
    back(y, c, x.m.v, dz);
  }
  // y before the flow back, and the state yp after it
  void after(Num &y, const std::vector<double> &yp) {
    begin(yp, 1);
    const std::vector<double> v = Z.v;
    // (D is 0: each pass has one order more right)
    for (int k = 0; k < 4; ++k) { Num z = y; add(z, flow(), -1.0); Z = z; Z.v = v; }
    y = Z;
  }
  // dz from the unit directions
  void back(const Num &y, int c, double m, double *dz) const {
    for (int o = 0; o < nA - nd; ++o) {
      if (base(o) < 0) continue;
      double s = -(o % n == c ? m : 1.0) * eng.val(q + 1, base(o));
      for (int u = 0; u < N; ++u) if (base(u) >= 0) s += eng.val(q + 1, base(u)) * y.a[(size_t)u * nA + nd + o];
      dz[base(o)] += s;
    }
  }
  // The shift of a steady state: the state before it is not one of the solve, and follows from that after it, y
  void before(const std::vector<double> &y) {
    begin(y, 1);
    add(Z, flow(), 1.0);
    std::fill(Z.p.begin(), Z.p.end(), 0.0);
    std::fill(Z.a.begin() + (size_t)(1 + q) * n * nA, Z.a.end(), 0.0);
  }
  // the state y as a lifted number
  void start(const std::vector<double> &y) {
    Z = num(N);
    for (int o = 0; o < N; ++o) if (base(o) >= 0) Z.v[o] = o / n <= q ? y[base(o)] : C.sigma(y.data(), o % n);
    for (int o = 0; o < (1 + q) * n; ++o) for (int a = 0; a < nd; ++a) {
      const int d = base(o) < 0 ? -1 : R.tan(a, base(o));
      if (d >= 0) Z.a[(size_t)o * nA + a] = y[d];
    }
  }
  // x_c := m x_c + B
  void map(Num &y, int c) const {
    Num X = num(m), P = B;
    auto part = [&](Num &to, const Num &from, bool out) {   // (of c, from or into y)
      for (int b = 0; b < m; ++b) {
        const size_t o = (size_t)b * n + c, f = out ? (size_t)b : o, g = out ? o : (size_t)b;
        to.v[g] = from.v[f];
        std::copy_n(&from.a[f * nA], nA, &to.a[g * nA]); std::copy_n(&from.p[f * npr], npr, &to.p[g * npr]);
      }
    };
    part(X, y, false);
    mul(mj, X, 1, 0, P);
    part(y, P, true);
  }
  void rowOf(const Num &y, double *row) {
    if (row == NULL) return;
    for (int o = 0; o < N; ++o) {
      const double z = base(o) >= 0 ? eng.val(q + 1, base(o)) : 0.0;
      for (int k = 0; z != 0.0 && k < npr; ++k) row[k] += z * y.p[(size_t)o * npr + k];
    }
    for (int s = 0; s < n; ++s) if (C.sumAt(s) >= 0) R.pairs([&](int a, int b, int k) {
      const double *f = &y.a[((size_t)(1 + q) * n + s) * nA];
      row[k] += eng.val(C.setOf(a), C.xAt(s)) * f[b] + eng.val(C.setOf(b), C.xAt(s)) * f[a];
    });
  }
};
// a pass begins (con.begin()): the records' functions with its weights.  again: reads the intervals of the steady
// states once more, which were read with the solve's own contracted states.  false: that refused the subject
template <class Rule, class E, class F>
static bool lsConWeigh(const lsAdjCon &con, Rule &prj, E &eng, F &&again) {
  prj.unweigh();
  if (!con.on || con.none != NULL || prj.jl.R.empty() || prj.jl.bad != NULL) return true;
  prj.weigh(eng, con.Wp.data());
  return prj.jl.P.empty() || !prj.etaMoves() || again();
}
// entry i of the record list, for the contracted set, after the rule has had the others
template <class Rule, class E> static void lsConRecord(lsAdjCon &con, Rule &prj, E &eng, int i, double t) {
  const int k = con.q + 1;
  double *row = con.on && con.none == NULL ? eng.row(k) : NULL;
  if (row == NULL) return;
  lsAdjConJump<Rule, E> J(con, prj, eng, i);
  J.run(t, prj.y0, prj.y1, row, &prj.dz[(size_t)k * prj.nb]);
  prj.seeded[k] = J.etas;
  prj.fail(prj.bad != NULL ? prj.bad : prj.noneCon, row);
}
// the end of a pass: the sets without a pair row, and why
template <class Rule>
static void lsConFinish(const lsAdjCon &con, Rule &prj, const std::vector<double *> &to, int npr) {
  for (size_t k = 0; k < to.size(); ++k) {
    prj.finish(to[k]);
    if ((int)k >= con.nRow((int)to.size())) std::fill_n(to[k], npr, NA_REAL);
  }
  if (con.on) prj.fail(con.none != NULL ? con.none : prj.noneCon, to[con.q + 1]);
}
#endif
