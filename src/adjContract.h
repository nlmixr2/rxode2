// The contracted second-order set of a seeded sweep (the exact outer Hessian of a Laplace fit): the pair rows of
//   sum_kl W_kl d2 J / dh_k dh_l   (k, l the first q directions, W symmetric)
// next to those of the sets dJ/dh_k, from the products that those form anyway.  Included by lsoda_adjoint.cpp.
//
// The base states are z = (x, S_1 .. S_q, S_q+1 .. S_q+p, s): the model states, their tangents along every direction,
// and s = sum_kl W_kl x_kl; the blocks of rxode2AdjPairSet(hess = 3) in that order.  The seed sets: l < q seeds
// dJ/dh_l, set q seeds J, set q + 1 the contraction, set q + 2 + j seeds dJ/dh_(q+j) (no pair rows: its costate is
// read).
// With mu, mu_l, rho the costates of x in the sets q, l and q + 1, Z the tangents of (x, h) and X_l those of S_l:
//   M  = mu'f''                    A_l = mu_l'f'' + mu'D2(S_l')       (over (x, h))
//   set l:      X + X',  X = Z'(A_l Z / 2 + M X_l)
//   set q + 1:  X + X',  X = Z'A Z / 2 + sum_l Y_l'(2 A_l Z + M X_l) + C'F,   Y_l = sum_k W_lk X_k
//     A = rho'f'' + sum_l rho_l'D2(S_l') + mu'D2(s'), the derivatives of s' over (x, h) alone
// The tangents s_b of s are not states: they enter linearly, through the costate's forcing, so the part of the pair
// (a, b) that reads s_b is C_a'F_b, C_a the costate of x in the set of direction a and F_b the forcing of s_b (by
// duality).  A dosing record is a relation as a step is: adjConJump.h.  s itself is read as that sum of the tangents
// of S_l, which the solve moves at every record (sigma(), lsAdjSp::sums).
#ifndef RX_ADJ_CONTRACT_H
#define RX_ADJ_CONTRACT_H

struct lsAdjCon {
  struct Ent { int i, c, k; };    // row (a state's position), cell or variable, value slot
  struct Cell { int u, r; };      // over the positions of x, then the parameters
  bool on = false;
  int n = 0, q = 0, p = 0, nh = 0;   // model states; contracted directions; the further ones; parameters
  const lsAdjPr *pr = NULL;
  std::vector<int> st;               // [b n + i]: the base state of block b (as lsAdjX)
  std::vector<int> pos;              // a base state's position when it is a model state, else -1
  std::vector<Cell> cell;
  std::vector<int> cx, cp, cc;       // the cells of two model states, of one and a parameter, of two parameters
  std::vector<Ent> ex, es, eg;       // second derivatives of the rows of x, of S_l (row l n + i), of s
  struct Third { int k, x, k3; };    // the second derivative in slot k of a row of x, along the state x: slot k3
  std::vector<Third> th;
  std::vector<Ent> jg, hg, ig;       // first derivatives of s' (over base states; over the parameters), of s(0)
  std::vector<double> W, Wp;         // q x q; the same over the parameters (nh x nh)
  const char *none = NULL;           // why the contracted set has no pair row
  std::vector<double> m0, al, a4, XS, YS, G, N, U, F, X4, X, cs;
  int xAt(int i) const { return st[i]; }
  int tanAt(int l, int i) const { return st[(size_t)(1 + l) * n + i]; }
  int sumAt(int i) const { return st[(size_t)(1 + q + p) * n + i]; }
  // a variable of the second-derivative table as a position; -1: not one of (x, h)
  int posOf(int v) const { return v < pr->nB ? pos[v] : n + v - pr->nB; }
  int varOf(int u) const { return u < n ? st[u] : pr->nB + u - n; }

  // s of the model state i from the state y of the solve: a sum of tangents that it carries.  Its own s is not read:
  // no record moves that along a contracted direction
  double sigma(const double *y, int i) const {
    double s = 0.0;
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l) {
      const int v = tanAt(l, i), d = v < 0 ? -1 : pr->tan[(size_t)k * pr->nB + v];
      if (d >= 0) s += W[(size_t)k * q + l] * y[d];
    }
    return s;
  }
  // false: a contracted set is asked for and the blocks are not its
  bool init(const lsAdjSp &sp, const lsAdjPr &P, const lsAdjX &xk) {
    const int nCon = rk4sAdj().pairCon;
    on = false; none = NULL;
    if (nCon <= 0) return true;
    if (!P.on || xk.nBk < nCon + 2 || P.nDir != xk.nBk - 2) return false;
    pr = &P; n = xk.n; q = nCon; p = xk.nBk - 2 - q; nh = P.nVar - P.nB; st = xk.st;
    for (int d = 0; d < q + p; ++d) for (int i = 0; i < n; ++i)   // (S_d is the tangent of x along d)
      if (P.tan[(size_t)d * P.nB + st[i]] != tanAt(d, i)) return false;
    for (int k = 0; k < q; ++k) if (rk4sAdj().pairPar[k] < 0 || rk4sAdj().pairPar[k] >= nh) return false;
    rxMemAssign(adjointSweep, pos, P.nB, -1);
    for (int i = 0; i < n; ++i) pos[st[i]] = i;
    entries(sp, xk);
    const size_t nd = P.ndp, nr = (size_t)n * nd, nx = (size_t)q * n * nd;
    rxMemAssign(adjointSweep, m0, cell.size(), 0.0); rxMemAssign(adjointSweep, al, cell.size(), 0.0);
    rxMemAssign(adjointSweep, a4, cell.size(), 0.0);
    rxMemAssign(adjointSweep, XS, nx, 0.0); rxMemAssign(adjointSweep, YS, nx, 0.0);
    rxMemAssign(adjointSweep, G, nr, 0.0); rxMemAssign(adjointSweep, N, nr, 0.0);
    rxMemAssign(adjointSweep, U, (size_t)n * nd, 0.0); rxMemAssign(adjointSweep, F, (size_t)n * nd, 0.0);
    rxMemAssign(adjointSweep, X4, nd * nd, 0.0); rxMemAssign(adjointSweep, X, nd * nd, 0.0);
    rxMemAssign(adjointSweep, W, (size_t)q * q, 0.0); rxMemAssign(adjointSweep, Wp, (size_t)nh * nh, 0.0);
    rxMemAssign(adjointSweep, cs, (size_t)(2 * q + 2) * n, 0.0);
    return on = true;
  }
  // a record that a direction moves gives the costates of x and S_l a part from those of s
  void feeds(lsAdjX &xk, bool moves) const {
    for (int i = 0; on && moves && i < n; ++i) if (sumAt(i) >= 0)
      for (int b = 0; b <= q; ++b) xk.evl[(size_t)xk.blkOf[sumAt(i)] * xk.nBk + b] = 1;
  }
  // the entries by kind.  Those of S_l over another tangent repeat f'' (they are formed from M)
  void entries(const lsAdjSp &sp, const lsAdjX &xk) {
    std::vector<int> id((size_t)(n + nh) * (n + nh), -1);
    cell.clear(); ex.clear(); es.clear(); eg.clear(); th.clear(); jg.clear(); hg.clear(); ig.clear();
    cx.clear(); cp.clear(); cc.clear();
    for (int i = 0; i < n; ++i) seconds(ex, st[i], i, id);
    thirds();
    for (int l = 0; l < q; ++l) for (int i = 0; i < n; ++i) seconds(es, tanAt(l, i), l * n + i, id);
    for (int i = 0; i < n; ++i) {
      const int s = sumAt(i);
      if (s < 0) continue;
      seconds(eg, s, i, id);
      firsts(hg, 0, pr->e1, s, i);
      firsts(ig, pr->e2, pr->e3, rk4sAdj().h2Nb + pr->nOut + s, i);
      for (int e = sp.rowPtr[s]; e < sp.rowPtr[s + 1]; ++e)
        if (sp.rw[e].a < pr->nB && xk.blkOf[sp.rw[e].a] != 1 + q + p) jg.push_back({i, sp.rw[e].a, sp.rw[e].k});
    }
  }
  // the second derivatives over (x, h) of the equation of the base state s (-1: none), as the entries of row i
  void seconds(std::vector<Ent> &E, int s, int i, std::vector<int> &id) {
    for (int e = 0; e < pr->e1; ++e) {
      const int *h = pr->h2 + 4 * e;
      if (h[0] != s || h[2] == pr->nVar) continue;
      const int u = posOf(h[1]), r = posOf(h[2]);
      if (u < 0 || r < 0) continue;
      int &c = id[(size_t)u * (n + nh) + r];
      if (c < 0) {   // (u <= r: the model states come first)
        c = (int)cell.size();
        cell.push_back({u, r});
        (r < n ? cx : u < n ? cp : cc).push_back(c);
      }
      E.push_back({i, c, h[3]});
    }
  }
  // the third derivatives of the rows of x (table rows of kind 16: 512 row + state), once per slot of the second
  // ones: entries with one slot are one expression
  void thirds() {
    std::vector<char> seen;
    for (const Ent &e : ex) {
      if (e.k >= (int)seen.size()) rxMemResize(adjointSweep, seen, e.k + 1, 0);
      if (seen[e.k]) continue;
      seen[e.k] = 1;
      for (int t = pr->eM[16]; t < pr->eM[17]; ++t) {
        const int *h = pr->h2 + 4 * t, j = h[0] - RXADJ_MROW - 16 * RXADJ_MSTEP;
        if (j / 512 != st[e.i] || posOf(h[1]) != cell[e.c].u || posOf(h[2]) != cell[e.c].r) continue;
        const int x = pos[j % 512];
        if (x >= 0) th.push_back({e.k, x, h[3]});
      }
    }
  }
  // the first derivatives over the parameters in the table's row `row`, among [e0, e1)
  void firsts(std::vector<Ent> &E, int e0, int e1, int row, int i) const {
    for (int e = e0; e < e1; ++e) {
      const int *h = pr->h2 + 4 * e;
      if (h[0] == row && h[2] == pr->nVar) E.push_back({i, h[1], h[3]});
    }
  }
  // W = A^-1 / 2 (A: as rxode2AdjXComb() was given it; false: it has no inverse, and W is 0)
  static bool finite(const std::vector<double> &A) {
    return std::all_of(A.begin(), A.end(), [](double d) { return R_FINITE(d); });
  }
  // the reciprocal condition (1-norm) of A with each row and column scaled by the square root of its largest entry,
  // so that the units of the directions do not count.  Ai: A^-1
  double rcond(const std::vector<double> &A, const std::vector<double> &Ai) const {
    std::vector<double> d(q, 0.0);
    for (int k = 0; k < q; ++k) {
      for (int l = 0; l < q; ++l) d[k] = std::max(d[k], fabs(A[(size_t)k * q + l]));
      d[k] = sqrt(d[k]);
    }
    double a = 0.0, ai = 0.0;
    for (int l = 0; l < q; ++l) {
      double s = 0.0, si = 0.0;
      for (int k = 0; k < q; ++k) {
        s += fabs(A[(size_t)k * q + l]) / (d[k] * d[l]);
        si += fabs(Ai[(size_t)l * q + k]) * (d[k] * d[l]);
      }
      a = std::max(a, s); ai = std::max(ai, si);
    }
    return 1.0 / (a * ai);
  }
  bool weights(const std::vector<double> &A) {
    std::fill(W.begin(), W.end(), 0.0); std::fill(Wp.begin(), Wp.end(), 0.0);
    if ((int)A.size() != q * q || !finite(A)) return false;
    std::vector<double> M(A), Mi((size_t)q * q, 0.0);
    // (an elimination can leave a rounding error as the last pivot of a singular matrix; a zero row gives NaN)
    if (!lsAdjInv(M.data(), Mi.data(), q) || !(rcond(A, Mi) > 16.0 * q * DBL_EPSILON)) return false;
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l)
      W[(size_t)k * q + l] = 0.25 * (Mi[(size_t)k * q + l] + Mi[(size_t)l * q + k]);
    if (!finite(W)) { std::fill(W.begin(), W.end(), 0.0); return false; }
    const std::vector<int> &par = rk4sAdj().pairPar;   // (init(): each is one of the parameters)
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l)
      Wp[(size_t)par[k] * nh + par[l]] = W[(size_t)k * q + l];
    return true;
  }
  // a pass of nSet sets begins, with the matrix A of rxode2AdjXComb(); rows: it has pair rows.  sums: the contracted
  // states as the companion is to read them.  false: the pass's sets are not this one's
  bool begin(int nSet, bool rows, int nA, const std::vector<double> &A, std::vector<lsAdjSp::Sum> &sums) {
    sums.clear(); none = NULL;
    std::fill(W.begin(), W.end(), 0.0); std::fill(Wp.begin(), Wp.end(), 0.0);
    on = rk4sAdj().pairCon > 0 && rows;
    if (!on) return true;
    if (nSet != q + 2 + p) return on = false;
    if (!weights(nA == q ? A : std::vector<double>())) {
      none = nA == q ? "the matrix of a contracted set's weights has no inverse" :
        "a contracted set without the matrix of its weights";
      return true;
    }
    for (int i = 0; i < n; ++i) if (sumAt(i) >= 0) for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l) {
      const int v = tanAt(l, i), d = v < 0 ? -1 : pr->tan[(size_t)k * pr->nB + v];
      sums.push_back({sumAt(i), d, W[(size_t)k * q + l]});
    }
    return true;
  }
  // sc times the pair rows of the sets 0 .. nSet - 1 from the table's rows [ea, eb) (the equations, row0 = 0, or the
  // initial values), val(k, c): the vector of set k on the base state c
  template <class Vf> void quads(lsAdjPr &P, Vf &&val, int nSet, const std::vector<double *> &to, double sc, int ea,
                                 int eb, int row0, const double *H, int nJ) {
    if (on && row0 == 0) { rows(val, sc, H - nJ, H, to); return; }
    for (int k = 0; k < nRow(nSet); ++k)
      P.quad(to[k], sc, [&](int c) { return val(k, c); }, ea, eb, row0, H);
    if (on) ini(val, sc, H, to[q + 1]);
  }
  static void add(double *x, double m, const double *y, int nd) {
    for (int d = 0; d < nd; d += 2) lsAdjPr::st2(x + d, lsAdjPr::ld2(x + d) + m * lsAdjPr::ld2(y + d));
  }
  const double *Z(int u) const { return &pr->WT[(size_t)varOf(u) * pr->ndp]; }
  // O += V'(g G + h N)
  template <int ND> void outer(double *O, const double *V, double g, double h) const {
    const int nd = ND > 0 ? ND : pr->ndp, D = pr->nDir;
    for (int u = 0; u < n; ++u) {
      const double *Vu = V + (size_t)u * nd, *Gu = &G[(size_t)u * nd], *Nu = &N[(size_t)u * nd];
      for (int a = 0; a < D; ++a) {
        const double w = Vu[a];
        if (w == 0.0) continue;
        double *o = O + (size_t)a * nd;
        const double wg = w * g, wh = w * h;
        for (int d = 0; d < nd; d += 2)
          lsAdjPr::st2(o + d, lsAdjPr::ld2(o + d) + wg * lsAdjPr::ld2(Gu + d) + wh * lsAdjPr::ld2(Nu + d));
      }
    }
  }
  // R = A V over the cells of x with x (V: a row per model state)
  template <int ND> void times(std::vector<double> &R, const std::vector<double> &A, const double *V) const {
    const int nd = ND > 0 ? ND : pr->ndp;
    std::fill(R.begin(), R.end(), 0.0);
    double *R0 = R.data();
    for (int c : cx) {
      const int u = cell[c].u, r = cell[c].r;
      if (A[c] == 0.0) continue;
      add(R0 + (size_t)u * nd, A[c], V + (size_t)r * nd, nd);
      if (u != r) add(R0 + (size_t)r * nd, A[c], V + (size_t)u * nd, nd);
    }
  }
  // O += g V'A over the cells of a model state with a parameter: the tangent of a parameter is a unit vector, so each
  // is one row of O, a direction's of that parameter
  template <int ND> void units(double *O, double g, const std::vector<double> &A, const double *V) const {
    const int nd = ND > 0 ? ND : pr->ndp;
    for (int c : cp) {
      const int v = varOf(cell[c].r);
      if (A[c] == 0.0) continue;
      for (int x = pr->dOff[v]; x < pr->dOff[v + 1]; ++x)
        add(O + (size_t)pr->dList[x] * nd, g * A[c], V + (size_t)cell[c].u * nd, nd);
    }
  }
  // O += the cells of two parameters (half of each on the diagonal: the rows are X + X')
  void pairsPar(double *O, const std::vector<double> &A) const {
    for (int c : cc) {
      const int u = varOf(cell[c].u), r = varOf(cell[c].r);
      const double m = u == r ? 0.5 * A[c] : A[c];
      for (int x = pr->dOff[r]; m != 0.0 && x < pr->dOff[r + 1]; ++x)
        pr->addSparse(O + (size_t)pr->dList[x] * pr->ndp, m, u, pr->ndp);
    }
  }
  // O += Z'(A Z / 2 + h N); G = A Z over the cells of x with x
  template <int ND> void square(double *O, const std::vector<double> &A, double h = 0.0) {
    if (!cx.empty()) { times<ND>(G, A, U.data()); outer<ND>(O, U.data(), 0.5, h); }
    units<ND>(O, 1.0, A, U.data());
    pairsPar(O, A);
  }
  // the tangents of S_l (XS) and their combinations with W (YS)
  template <int ND> void second() {
    const int nd = ND > 0 ? ND : pr->ndp;
    std::fill(YS.begin(), YS.end(), 0.0);
    for (int l = 0; l < q; ++l) for (int i = 0; i < n; ++i) {
      double *x = &XS[((size_t)l * n + i) * nd];
      const int s = tanAt(l, i);
      if (s < 0) { std::fill_n(x, nd, 0.0); continue; }
      std::copy_n(&pr->WT[(size_t)s * nd], nd, x);
      for (int k = 0; k < q; ++k) add(&YS[((size_t)k * n + i) * nd], W[(size_t)k * q + l], x, nd);
    }
  }
  static void cellsAdd(std::vector<double> &A, const std::vector<Ent> &E, const double *H, const double *w) {
    for (const Ent &e : E) A[e.c] += w[e.i] * H[e.k];
  }
  // the costates of set k on the blocks [b0, b1), one after another; val(k, c): that on the base state c
  template <class Vf> const double *costate(Vf &&val, int k, int b0, int b1) {
    for (int i = b0 * n; i < b1 * n; ++i) cs[i - b0 * n] = st[i] >= 0 ? val(k, st[i]) : 0.0;
    return cs.data();
  }
  int setOf(int a) const { return a < q ? a : a + 2; }
  int sets(int xcN) const { return none == NULL ? xcN : 0; }   // those that are combinations of its vectors
  int nRow(int nSet) const { return on ? q + 2 : nSet; }   // the sets with pair rows
  // C_a'F_b: C the costates of x in the directions' sets
  template <int ND, class Vf> void dual(Vf &&val) {
    const int nd = ND > 0 ? ND : pr->ndp;
    for (int i = 0; i < n; ++i) for (int a = 0; a < pr->nDir; ++a) {
      const double w = val(setOf(a), xAt(i));
      if (w != 0.0) add(&X4[(size_t)a * nd], w, &F[(size_t)i * nd], nd);
    }
  }
  // the forcing of the tangents of s from its first derivatives over the parameters
  void parForce(const std::vector<Ent> &E, const double *H) {
    for (const Ent &e : E) pr->addSparse(&F[(size_t)e.i * pr->ndp], H[e.k], e.c, pr->ndp);
  }
  // sc times the pair rows of the equations at one point: the tangents as pr->setW() left them, the companion's
  // Jacobian J and second derivatives H there
  template <int ND, class Vf>
  void rowsN(Vf &&val, double sc, const double *J, const double *H, const std::vector<double *> &rows) {
    const int nd = ND > 0 ? ND : pr->ndp;
    second<ND>();
    std::fill(m0.begin(), m0.end(), 0.0); std::fill(a4.begin(), a4.end(), 0.0); std::fill(X4.begin(), X4.end(), 0.0);
    cellsAdd(m0, ex, H, costate(val, q, 0, 1));
    const double *w = costate(val, q + 1, 0, 1 + q);
    cellsAdd(a4, ex, H, w); cellsAdd(a4, es, H, w + n);
    cellsAdd(a4, eg, H, costate(val, q + 1, 1 + q + p, 2 + q + p));
    for (int u = 0; u < n; ++u) std::copy_n(Z(u), nd, &U[(size_t)u * nd]);
    size_t e = 0;
    for (int l = 0; l < q; ++l) {
      std::fill(al.begin(), al.end(), 0.0);
      cellsAdd(al, ex, H, costate(val, l, 0, 1));
      const double *wl = costate(val, l, 1 + l, 2 + l);
      for (; e < es.size() && es[e].i < (l + 1) * n; ++e) al[es[e].c] += wl[es[e].i - l * n] * H[es[e].k];
      const double *Xl = &XS[(size_t)l * n * nd], *Yl = &YS[(size_t)l * n * nd];
      std::fill(X.begin(), X.end(), 0.0);
      times<ND>(N, m0, Xl);   // (N = M X_l)
      square<ND>(X.data(), al, 1.0);
      units<ND>(X.data(), 1.0, m0, Xl);
      if (!cx.empty()) outer<ND>(X4.data(), Yl, 2.0, 1.0);
      units<ND>(X4.data(), 2.0, al, Yl);
      pr->addPairs(rows[l], sc, X.data(), nd);
    }
    std::fill(X.begin(), X.end(), 0.0);
    square<ND>(X.data(), m0);
    pr->addPairs(rows[q], sc, X.data(), nd);
    square<ND>(X4.data(), a4);
    std::fill(F.begin(), F.end(), 0.0);
    for (const Ent &g : jg) add(&F[(size_t)g.i * nd], J[g.k], &pr->WT[(size_t)g.c * nd], nd);
    parForce(hg, H);
    dual<ND>(val);
    pr->addPairs(rows[q + 1], sc, X4.data(), nd);
  }
  template <class Vf>
  void rows(Vf &&val, double sc, const double *J, const double *H, const std::vector<double *> &to) {
    switch (pr->ndp) {
    case 2: rowsN<2>(val, sc, J, H, to); return;
    case 4: rowsN<4>(val, sc, J, H, to); return;
    case 6: rowsN<6>(val, sc, J, H, to); return;
    case 8: rowsN<8>(val, sc, J, H, to); return;
    default: rowsN<0>(val, sc, J, H, to);
    }
  }
  // the part of the initial value of s that its tangents have (the rest: lsAdjPr::quad())
  template <class Vf> void ini(Vf &&val, double sc, const double *H, double *row) {
    if (ig.empty()) return;
    std::fill(F.begin(), F.end(), 0.0); std::fill(X4.begin(), X4.end(), 0.0);
    parForce(ig, H);
    dual<0>(val);
    pr->addPairs(row, sc, X4.data(), pr->ndp);
  }
};
#endif
