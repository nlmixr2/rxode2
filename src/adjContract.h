// The contracted second-order set of a seeded sweep (the exact outer Hessian of a Laplace fit): the pair rows of
//   sum_kl W_kl d2 J / dh_k dh_l   (k, l the first q directions, W symmetric)
// next to those of the sets dJ/dh_k, from the products that those form anyway.  Included by lsoda_adjoint.cpp.
//
// The base states are z = (x, S_1 .. S_q, S_q+1 .. S_q+p, s): the model states, their tangents along every direction,
// and s = sum_kl W_kl x_kl; the blocks of rxode2AdjPairSet(hess = 3) in that order.  The seed sets: l < q seeds
// dJ/dh_l, set q seeds J, set q + 1 the contraction, set q + 2 + j seeds dJ/dh_(q+j) (no pair rows: its costate is read).
// With mu, mu_l, rho the costates of x in the sets q, l and q + 1, Z the tangents of (x, h) and X_l those of S_l:
//   M  = mu'f''                    A_l = mu_l'f'' + mu'D2(S_l')       (over (x, h))
//   set l:      X + X',  X = Z'(A_l Z / 2 + M X_l)
//   set q + 1:  X + X',  X = Z'A Z / 2 + sum_l Y_l'(2 A_l Z + M X_l) + C'G,   Y_l = sum_k W_lk X_k
//     A = rho'f'' + sum_l rho_l'D2(S_l') + mu'D2(s'), the derivatives of s' over (x, h) alone
// The tangents s_b of s are not states: they enter linearly, through the costate's forcing, so the part of the pair (a, b)
// that reads s_b is C_a'G_b, C_a the costate of x in the set of direction a and G_b the forcing of s_b (by duality).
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
  std::vector<Ent> ex, es, eg;       // second derivatives of the rows of x, of S_l (row l n + i), of s
  std::vector<Ent> jg, hg, ig;       // first derivatives of s' (over base states; over the parameters), of s(0)
  std::vector<double> W;             // q x q
  std::vector<double> m0, al, a4, XS, YS, G, N, U, F, X4, X;
  int nSet() const { return q + 2 + p; }
  int xAt(int i) const { return st[i]; }
  int tanAt(int l, int i) const { return st[(size_t)(1 + l) * n + i]; }
  int sumAt(int i) const { return st[(size_t)(1 + q + p) * n + i]; }
  // a variable of the second-derivative table as a position; -1: not one of (x, h)
  int posOf(int v) const { return v < pr->nB ? pos[v] : n + v - pr->nB; }
  int varOf(int u) const { return u < n ? st[u] : pr->nB + u - n; }

  bool init(const lsAdjSp &sp, const lsAdjPr &P, const lsAdjX &xk, int nCon) {
    on = false;
    if (nCon <= 0 || !P.on || xk.nBk < nCon + 2 || P.nDir != xk.nBk - 2) return false;
    pr = &P; n = xk.n; q = nCon; p = xk.nBk - 2 - q; nh = P.nVar - P.nB; st = xk.st;
    rxMemAssign(adjointSweep, pos, P.nB, -1);
    for (int i = 0; i < n; ++i) pos[st[i]] = i;
    entries(sp, xk);
    const size_t nd = P.ndp, nr = (size_t)(n + nh) * nd, nx = (size_t)q * n * nd;
    rxMemAssign(adjointSweep, m0, cell.size(), 0.0); rxMemAssign(adjointSweep, al, cell.size(), 0.0);
    rxMemAssign(adjointSweep, a4, cell.size(), 0.0);
    rxMemAssign(adjointSweep, XS, nx, 0.0); rxMemAssign(adjointSweep, YS, nx, 0.0);
    rxMemAssign(adjointSweep, G, nr, 0.0); rxMemAssign(adjointSweep, N, nr, 0.0);
    rxMemAssign(adjointSweep, U, (size_t)n * nd, 0.0); rxMemAssign(adjointSweep, F, (size_t)n * nd, 0.0);
    rxMemAssign(adjointSweep, X4, nd * nd, 0.0); rxMemAssign(adjointSweep, X, nd * nd, 0.0);
    rxMemAssign(adjointSweep, W, (size_t)q * q, 0.0);
    return on = true;
  }
  // the entries by kind.  Those of S_l over another tangent repeat f'' (they are formed from M)
  void entries(const lsAdjSp &sp, const lsAdjX &xk) {
    const int i0 = rk4sAdj().h2Nb + pr->nOut;
    std::vector<int> id((size_t)(n + nh) * (n + nh), -1);
    cell.clear(); ex.clear(); es.clear(); eg.clear(); jg.clear(); hg.clear(); ig.clear();
    for (int b = 0; b <= 1 + q + p; ++b) for (int i = 0; i < n; ++i) {
      const int s = st[(size_t)b * n + i];
      if (s < 0 || (b > q && b <= q + p)) continue;
      const bool sum = b == 1 + q + p;
      for (int e = 0; e < pr->e1; ++e) {
        const int *h = pr->h2 + 4 * e;
        if (h[0] != s) continue;
        if (h[2] == pr->nVar) { if (sum) hg.push_back({i, h[1], h[3]}); continue; }
        const int u = posOf(h[1]), r = posOf(h[2]);
        if (u < 0 || r < 0) continue;
        int &c = id[(size_t)u * (n + nh) + r];
        if (c < 0) { c = (int)cell.size(); cell.push_back({u, r}); }
        (b == 0 ? ex : sum ? eg : es).push_back({b == 0 || sum ? i : (b - 1) * n + i, c, h[3]});
      }
      if (!sum) continue;
      for (int e = pr->e2; e < pr->e3; ++e) {
        const int *h = pr->h2 + 4 * e;
        if (h[0] - i0 == s && h[2] == pr->nVar) ig.push_back({i, h[1], h[3]});
      }
      for (int e = sp.rowPtr[s]; e < sp.rowPtr[s + 1]; ++e)
        if (sp.rw[e].a < pr->nB && xk.blkOf[sp.rw[e].a] != b) jg.push_back({i, sp.rw[e].a, sp.rw[e].k});
    }
  }
  // W = A^-1 / 2 (A: as rxode2AdjXComb() was given it; false: it has no inverse, and W is 0)
  bool weights(const std::vector<double> &A) {
    std::fill(W.begin(), W.end(), 0.0);
    if ((int)A.size() != q * q) return false;
    std::vector<double> M(A), Mi((size_t)q * q, 0.0);
    if (!lsAdjInv(M.data(), Mi.data(), q)) return false;
    for (int k = 0; k < q; ++k) for (int l = 0; l < q; ++l) W[(size_t)k * q + l] = 0.25 * (Mi[(size_t)k * q + l] + Mi[(size_t)l * q + k]);
    return true;
  }
  static void add(double *x, double m, const double *y, int nd) {
    for (int d = 0; d < nd; d += 2) lsAdjPr::st2(x + d, lsAdjPr::ld2(x + d) + m * lsAdjPr::ld2(y + d));
  }
  // O += V'(g G + h N) over the rows of x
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
  // the tangents of the parameters are units: their rows of G / 2 + h N
  template <int ND> void outerPar(double *O, double h) const {
    const int nd = ND > 0 ? ND : pr->ndp;
    for (int a = 0; a < pr->nDir; ++a) {
      if (pr->pX[a] >= pr->nVar) continue;
      const size_t at = (size_t)(n + pr->pX[a] - pr->nB) * nd;
      add(O + (size_t)a * nd, 0.5, &G[at], nd);
      if (h != 0.0) add(O + (size_t)a * nd, h, &N[at], nd);
    }
  }
  const double *Z(int u) const { return &pr->WT[(size_t)varOf(u) * pr->ndp]; }
  // G = A Z, A by its cells
  template <int ND> void timesZ(const std::vector<double> &A) {
    const int nd = ND > 0 ? ND : pr->ndp;
    std::fill(G.begin(), G.end(), 0.0);
    auto one = [&](int u, int r, double m) {
      double *g = &G[(size_t)u * nd];
      if (r < n) add(g, m, Z(r), nd); else pr->addSparse(g, m, varOf(r), nd);
    };
    for (size_t c = 0; c < cell.size(); ++c) {
      if (A[c] == 0.0) continue;
      one(cell[c].u, cell[c].r, A[c]);
      if (cell[c].u != cell[c].r) one(cell[c].r, cell[c].u, A[c]);
    }
  }
  // N = M X_l
  template <int ND> void timesX(const double *Xl) {
    const int nd = ND > 0 ? ND : pr->ndp;
    std::fill(N.begin(), N.end(), 0.0);
    for (size_t c = 0; c < cell.size(); ++c) {
      const int u = cell[c].u, r = cell[c].r;
      if (m0[c] == 0.0) continue;
      if (r < n) add(&N[(size_t)u * nd], m0[c], Xl + (size_t)r * nd, nd);
      if (u != r && u < n) add(&N[(size_t)r * nd], m0[c], Xl + (size_t)u * nd, nd);
    }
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
  static void cellsAdd(std::vector<double> &A, const std::vector<Ent> &E, const double *H, const std::vector<double> &w,
                       size_t w0 = 0) {
    for (const Ent &e : E) A[e.c] += w[w0 + e.i] * H[e.k];
  }
  // val(k, c): the costate of set k on the base state c (0 for c < 0)
  template <class Vf> std::vector<double> costate(Vf &&val, int k, int b) const {
    std::vector<double> v(n, 0.0);
    for (int i = 0; i < n; ++i) if (st[(size_t)b * n + i] >= 0) v[i] = val(k, st[(size_t)b * n + i]);
    return v;
  }
  int setOf(int a) const { return a < q ? a : a + 2; }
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
  // sc times the pair rows of the equations at one point: the tangents as pr->setW() left them, the companion's Jacobian J
  // and second derivatives H there
  template <int ND, class Vf> void rowsN(Vf &&val, double sc, const double *J, const double *H, const std::vector<double *> &rows) {
    const int nd = ND > 0 ? ND : pr->ndp;
    second<ND>();
    std::fill(m0.begin(), m0.end(), 0.0); std::fill(a4.begin(), a4.end(), 0.0); std::fill(X4.begin(), X4.end(), 0.0);
    cellsAdd(m0, ex, H, costate(val, q, 0));
    cellsAdd(a4, ex, H, costate(val, q + 1, 0));
    cellsAdd(a4, eg, H, costate(val, q + 1, 1 + q + p));
    std::vector<double> w((size_t)q * n, 0.0), wr(w);
    for (int l = 0; l < q; ++l) {
      const std::vector<double> a = costate(val, l, 1 + l), b = costate(val, q + 1, 1 + l);
      std::copy(a.begin(), a.end(), w.begin() + (size_t)l * n); std::copy(b.begin(), b.end(), wr.begin() + (size_t)l * n);
    }
    cellsAdd(a4, es, H, wr);
    size_t e = 0;
    for (int l = 0; l < q; ++l) {
      std::fill(al.begin(), al.end(), 0.0);
      cellsAdd(al, ex, H, costate(val, l, 0));
      for (; e < es.size() && es[e].i < (l + 1) * n; ++e) al[es[e].c] += w[es[e].i] * H[es[e].k];
      timesZ<ND>(al);
      timesX<ND>(&XS[(size_t)l * n * nd]);
      std::fill(X.begin(), X.end(), 0.0);
      outerZ<ND>(X.data(), 1.0);
      pr->addPairs(rows[l], sc, X.data(), nd);
      outer<ND>(X4.data(), &YS[(size_t)l * n * nd], 2.0, 1.0);
    }
    timesZ<ND>(m0);
    std::fill(X.begin(), X.end(), 0.0);
    outerZ<ND>(X.data(), 0.0);
    pr->addPairs(rows[q], sc, X.data(), nd);
    timesZ<ND>(a4);
    outerZ<ND>(X4.data(), 0.0);
    std::fill(F.begin(), F.end(), 0.0);
    for (const Ent &g : jg) add(&F[(size_t)g.i * nd], J[g.k], &pr->WT[(size_t)g.c * nd], nd);
    parForce(hg, H);
    dual<ND>(val);
    pr->addPairs(rows[q + 1], sc, X4.data(), nd);
  }
  // O += Z'(G / 2 + h N)
  template <int ND> void outerZ(double *O, double h) {
    const int nd = ND > 0 ? ND : pr->ndp;
    for (int u = 0; u < n; ++u) std::copy_n(Z(u), nd, &U[(size_t)u * nd]);
    outer<ND>(O, U.data(), 0.5, h);
    outerPar<ND>(O, h);
  }
  template <class Vf> void rows(Vf &&val, double sc, const double *J, const double *H, const std::vector<double *> &to) {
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
