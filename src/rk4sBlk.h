// Block form of the one-step transposes for the order-1 model z = (x, dx/deta):
// n plain states, then nb - 1 blocks of n first-order sensitivities.  J(z) is block
// lower triangular, every diagonal block equals f_x and block k >= 1 depends on x and
// block k only, so J^T u needs only the first n columns of J (n x n for f_x, n x n for
// each coupling C_k) and a block (set k, block) whose costate is zero stays zero.
#ifndef RK4S_BLK_H
#define RK4S_BLK_H
#include <vector>
#include <string>
#include <cmath>
#include <cstddef>
#include "../inst/include/rxMemAlloc.h"

// The stack compiles at -O2, which does not vectorize before gcc 12.  The loops below are plain double loops (no
// reduction is reordered, no contraction without FMA hardware flags): vectorized they give the scalar results.
#pragma GCC push_options
#pragma GCC optimize("O3")

extern int rxAdjBlkN, rxAdjBlkNb;   // set at model load (rxData.cpp); 0 = not a block layout

struct rk4sBlkLay {
  int n = 0, nb = 0;
  bool on() const { return n > 0 && nb > 1; }
};
static inline rk4sBlkLay rk4sBlkDetect(int nBase, bool sparse = false) {
  rk4sBlkLay l;
  // n = 2 stays dense: the block bookkeeping costs more than the n^2 products it saves
  // (the companion-only route reads the pattern and shares its value slots: n = 2 is cheap there too)
  if (rxAdjBlkN >= (sparse ? 2 : 3) && rxAdjBlkNb > 1 && rxAdjBlkN * rxAdjBlkNb == nBase) {
    l.n = rxAdjBlkN; l.nb = rxAdjBlkNb;
  }
  return l;
}
// the sensitivity state s of plain state x: its parameter suffix, kept from the first state (first) of the block and
// compared on the others
static inline bool rk4sBlkSuffixOk(const std::string &s, const std::string &x, bool first, std::string &suf0) {
  const std::string a = "rx__sens_" + x + "_BY_", b = "rx_as_" + x + "_";
  std::string suf;
  if (s.rfind(a, 0) == 0) suf = "A" + s.substr(a.size());
  else if (s.rfind(b, 0) == 0) suf = "B" + s.substr(b.size());
  else return false;
  if (first) { suf0 = suf; return true; }
  return suf == suf0;
}
// the model's state names -> (n, nb): leading plain states, then whole blocks named
// rx__sens_<x>_BY_<p>__ or rx_as_<x>_<p> (same <p> through a block)
static inline void rk4sBlkLayoutFromNames(const std::vector<std::string> &st, int &nOut, int &nbOut) {
  nOut = nbOut = 0;
  const int ns = (int)st.size();
  auto isSens = [](const std::string &s) { return s.rfind("rx__sens_", 0) == 0 || s.rfind("rx_as_", 0) == 0; };
  int n = 0;
  while (n < ns && !isSens(st[n])) n++;
  if (n == 0 || n == ns) return;
  int nb = 1;
  for (int b0 = n; b0 + n <= ns; b0 += n, nb++) {
    std::string suf0;
    bool ok = true;
    for (int i = 0; i < n && ok; i++) ok = rk4sBlkSuffixOk(st[b0 + i], st[i], i == 0, suf0);
    if (!ok) break;
  }
  if (nb < 2) return;
  nOut = n; nbOut = nb;
}

// the dense nBase x nBase Jacobian j (row-major) has the block form: every diagonal block is
// f_x (to round-off) and the blocks right of the first block column, off the diagonal, are zero
static inline bool rk4sBlkCheck(const rk4sBlkLay &l, int nBase, const double *j) {
  const int n = l.n;
  for (int r = 0; r < l.nb; ++r) {
    for (int c = 1; c < l.nb; ++c) {
      for (int a = 0; a < n; ++a) for (int b = 0; b < n; ++b) {
        const double v = j[(size_t)(r * n + a) * nBase + c * n + b];
        if (r == c) {
          const double w = j[(size_t)a * nBase + b];
          if (std::fabs(v - w) > 1e-9 * (1.0 + std::fabs(w))) return false;
        } else if (v != 0.0) return false;
      }
    }
  }
  return true;
}
// scratch + the batched explicit-RK transpose of one step for S sets
struct rk4sBlkScratch {
  std::vector<double> abar, Ybar, kbar;
  std::vector<char> act;
};
// abar (nBase) = J^T kb, blocks flagged in act; fc = first n columns of J (nBase x n row-major)
static inline void rk4sBlkJT(int n, int nb, const double *fc, const double *kb, const char *act, double *abar) {
  for (int j = 0; j < n * nb; ++j) abar[j] = 0.0;
  for (int r = 0; r < nb; ++r) {
    if (!act[r]) continue;
    for (int ii = 0; ii < n; ++ii) {
      const double v = kb[r * n + ii];
      const double *row = fc + (size_t)(r * n + ii) * n;
      for (int j = 0; j < n; ++j) abar[j] += row[j] * v;
    }
    if (r >= 1) {
      double *ab = abar + r * n;
      for (int ii = 0; ii < n; ++ii) {
        const double v = kb[r * n + ii];
        const double *row = fc + (size_t)ii * n;
        for (int j = 0; j < n; ++j) ab[j] += row[j] * v;
      }
    }
  }
}

// Entries of F_X's first n columns and of F_p that are exactly zero at every stage of every
// step of this subject (structural zeros of the generated model, lhs constants) need no work:
// lists of the others.  Diagonal copies of f_x are applied to every active block.
struct rk4sBlkPat {
  int n = 0, nb = 0, np = 0;
  std::vector<char> fc, fp;                     // nonzero seen
  std::vector<int> fxA, fxJ, cpRow, cpJ, cpB, fpRow, fpP, fpB;
  void init(const rk4sBlkLay &l, int np_) {
    n = l.n; nb = l.nb; np = np_;
    rxMemAssign(adjointSweep, fc, (size_t)n * nb * n, 0);
    rxMemAssign(adjointSweep, fp, (size_t)n * nb * np, 0);
  }
  void add(const double *fcv, const double *fpv) {
    for (size_t i = 0; i < fc.size(); ++i) if (fcv[i] != 0.0) fc[i] = 1;
    for (size_t i = 0; i < fp.size(); ++i) if (fpv[i] != 0.0) fp[i] = 1;
  }
  void finish() {
    fxA.clear(); fxJ.clear(); cpRow.clear(); cpJ.clear(); cpB.clear(); fpRow.clear(); fpP.clear(); fpB.clear();
    for (int a = 0; a < n * nb; ++a) for (int j = 0; j < n; ++j) if (fc[(size_t)a * n + j]) {
      if (a < n) { fxA.push_back(a); fxJ.push_back(j); }
      else { cpRow.push_back(a); cpJ.push_back(j); cpB.push_back(a / n); }
    }
    for (int a = 0; a < n * nb; ++a) for (int p = 0; p < np; ++p) if (fp[(size_t)a * np + p]) {
      fpRow.push_back(a); fpP.push_back(p); fpB.push_back(a / n);
    }
  }
};
// abar = J^T kb over the active blocks; mu += F_p^T kb, for a pattern P (fxA/fxJ: block 0's x-x entries, cpRow/cpJ/cpB:
// the coupling entries, fpRow/fpP/fpB: F_p's) whose entry values val(kind, t) reads (kind 0 x-x, 1 coupling, 2 F_p)
template <class Pat, class Val>
static inline void rk4sBlkApplyT(const Pat &P, Val val, const double *kb, const char *act, double *abar, double *mu) {
  const int n = P.n, nb = P.nb, nBase = n * nb;
  for (int j = 0; j < nBase; ++j) abar[j] = 0.0;
  const size_t nfx = P.fxA.size();
  for (size_t t = 0; t < nfx; ++t) {
    const int a = P.fxA[t], j = P.fxJ[t]; const double v = val(0, t);
    for (int b = 0; b < nb; ++b) if (act[b]) abar[b * n + j] += v * kb[b * n + a];
  }
  const size_t ncp = P.cpRow.size();
  for (size_t t = 0; t < ncp; ++t) {
    if (act[P.cpB[t]]) abar[P.cpJ[t]] += val(1, t) * kb[P.cpRow[t]];
  }
  const size_t nfp = P.fpRow.size();
  for (size_t t = 0; t < nfp; ++t) {
    if (act[P.fpB[t]]) mu[P.fpP[t]] += val(2, t) * kb[P.fpRow[t]];
  }
}
// the dense pattern's values: f_x's first n columns (fc) and F_p (fp)
static inline void rk4sBlkApply(const rk4sBlkPat &P, const double *fc, const double *fp, const double *kb,
                                const char *act, double *abar, double *mu) {
  const int n = P.n, np = P.np;
  rk4sBlkApplyT(P, [&](int k, size_t t) {
    return k == 0 ? fc[(size_t)P.fxA[t] * n + P.fxJ[t]] :
      k == 1 ? fc[(size_t)P.cpRow[t] * n + P.cpJ[t]] : fp[(size_t)P.fpRow[t] * np + P.fpP[t]];
  }, kb, act, abar, mu);
}

// The same pattern read from a Jacobian companion's sparse rows (the one-step engines on a companion-only
// expansion): entries of J's first n columns and of F_p as slots into the companion's value vector Jv (the
// slot is shared by equal entries, so the diagonal blocks equal f_x by construction).  No dense matrix is
// built and no block check runs per step: rk4sSpBlkPattern (end of lsoda_adjoint.cpp) checks the structure once.
struct rk4sSpPat {
  int n = 0, nb = 0, np = 0, nJ = 0;
  std::vector<int> fxA, fxJ, fxK, cpRow, cpJ, cpK, cpB, fpRow, fpP, fpK, fpB;
};
// the companion's second-derivative entries (stiff methods): dJ/dtheta entry q = (i*nB + u)*np + p, dJ/dy entry
// q = (i*nB + u)*nB + r, each with its slot k in the companion's second-derivative values (nH of them)
struct rk4sSpTen { int nH = 0; std::vector<int> jpQ, jpK, jyQ, jyK; };
// the companion pattern's values: slots of the companion's value vector Jv
static inline void rk4sBlkApplyJ(const rk4sSpPat &P, const double *Jv, const double *kb,
                                 const char *act, double *abar, double *mu) {
  rk4sBlkApplyT(P, [&](int k, size_t t) { return Jv[k == 0 ? P.fxK[t] : k == 1 ? P.cpK[t] : P.fpK[t]]; },
                kb, act, abar, mu);
}

// df/dy at a step's start state as the transposed dose jumps read it: the dense matrix (row-major, NULL: not kept), the
// first bn columns of the block form, or a companion's values through the sparse pattern
struct rk4sFx0 {
  const double *fx = NULL, *fc = NULL, *jv = NULL;
  const rk4sSpPat *sp = NULL;
  int bn = 0;
  rk4sFx0(const double *dense) : fx(dense) {}
  rk4sFx0(const double *cols, int n) : fc(cols), bn(n) {}
  rk4sFx0(const rk4sSpPat &P, const double *Jv) : jv(Jv), sp(&P), bn(P.n) {}
  bool on() const { return fx != NULL || fc != NULL || jv != NULL; }
  // lam^T F_X[:, c]; in the block forms a column of block r >= 1 has only the rows of f_x's copy in that block
  double colDot(const double *lam, int nBase, int c) const {
    double sc = 0.0;
    if (fx != NULL) {
      for (int i = 0; i < nBase; ++i) sc += lam[i] * fx[i * nBase + c];
      return sc;
    }
    const int r = c / bn, j = c % bn;
    const double *lr = lam + r * bn;
    if (fc != NULL) {
      const int nRow = r == 0 ? nBase : bn;
      for (int i = 0; i < nRow; ++i) sc += lr[i] * fc[i * bn + j];
      return sc;
    }
    for (size_t e = 0; e < sp->fxA.size(); ++e) if (sp->fxJ[e] == j) sc += lr[sp->fxA[e]] * jv[sp->fxK[e]];
    if (r == 0) {
      for (size_t e = 0; e < sp->cpRow.size(); ++e) if (sp->cpJ[e] == j) sc += lam[sp->cpRow[e]] * jv[sp->cpK[e]];
    }
    return sc;
  }
};

// One explicit-RK step transposed for F sets at once on the companion's value vectors (sets innermost,
// interleaved: entry j of set k at j*F + k).  Y: in the costates lambda, out the costates of the step's start;
// MU (np x F) accumulates F_p^T kb; stage i's kb is formed when stage i is reached
// (kb_i = h b_i lambda + sum_{l>i} h A[l][i] abar_l), the same terms in the same order
// as pushing abar_l into the earlier stages, and each set sees the operations of the single-set pass in its order.
// FT > 0: F is a compile-time constant (the inner loops unroll), FT = 0: Fr.
// Stage kb_i of rk4sSpSetsStep: h b_i Y0 + sum_{l>i} h A[l][i] abar_l (Nf values)
static inline void rk4sSpSetsKb(int sN, int i, const double *A, const double *b, double h, size_t Nf,
                                const double *Y0, const double *AB, double *KB) {
  const double hb = h * b[i];
  for (size_t j = 0; j < Nf; ++j) KB[j] = hb * Y0[j];
  for (int l = sN - 1; l > i; --l) {
    const double a = A[(size_t)l * sN + i];
    if (a == 0.0) continue;
    const double c = h * a; const double *al = AB + (size_t)l * Nf;
    for (size_t j = 0; j < Nf; ++j) KB[j] += c * al[j];
  }
}
// The transposed Jacobian of one stage applied to KB for F sets: ab += J_x^T kb, MU += F_p^T kb
template <int FT>
static inline void rk4sSpSetsJt(const rk4sSpPat &P, int Fr, const double *jv, const double *KB, double *ab,
                                double *MU) {
  const int F = FT > 0 ? FT : Fr;
  const int n = P.n, nb = P.nb;
  const size_t nfx = P.fxA.size();
  for (size_t t = 0; t < nfx; ++t) {
    const int a = P.fxA[t], jc = P.fxJ[t]; const double v = jv[P.fxK[t]];
    for (int bl = 0; bl < nb; ++bl) {
      double *d = ab + ((size_t)bl * n + jc) * F; const double *sr = KB + ((size_t)bl * n + a) * F;
      for (int k = 0; k < F; ++k) d[k] += v * sr[k];
    }
  }
  const size_t ncp = P.cpRow.size();
  for (size_t t = 0; t < ncp; ++t) {
    const double v = jv[P.cpK[t]]; double *d = ab + (size_t)P.cpJ[t] * F;
    const double *sr = KB + (size_t)P.cpRow[t] * F;
    for (int k = 0; k < F; ++k) d[k] += v * sr[k];
  }
  const size_t nfp = P.fpRow.size();
  for (size_t t = 0; t < nfp; ++t) {
    const double v = jv[P.fpK[t]]; double *d = MU + (size_t)P.fpP[t] * F;
    const double *sr = KB + (size_t)P.fpRow[t] * F;
    for (int k = 0; k < F; ++k) d[k] += v * sr[k];
  }
}
template <int FT>
static void rk4sSpSetsStep(const rk4sSpPat &P, int sN, const double *A, const double *b, double h,
                           const double *const *Jv, int Fr, double *Y, double *MU, double *Y0, double *AB, double *KB) {
  const int F = FT > 0 ? FT : Fr;
  const size_t N = (size_t)P.n * P.nb, Nf = N * F;
  for (size_t j = 0; j < Nf; ++j) Y0[j] = Y[j];
  for (int i = sN - 1; i >= 0; --i) {
    rk4sSpSetsKb(sN, i, A, b, h, Nf, Y0, AB, KB);
    double *ab = AB + (size_t)i * Nf;
    for (size_t j = 0; j < Nf; ++j) ab[j] = 0.0;
    rk4sSpSetsJt<FT>(P, Fr, Jv[i], KB, ab, MU);
    for (size_t j = 0; j < Nf; ++j) Y[j] += ab[j];
  }
}
static inline void rk4sSpSets(const rk4sSpPat &P, int sN, const double *A, const double *b, double h,
                              const double *const *Jv, int F, double *Y, double *MU, double *Y0, double *AB,
                                double *KB) {
  switch (F) {
  case 2: rk4sSpSetsStep<2>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  case 3: rk4sSpSetsStep<3>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  case 4: rk4sSpSetsStep<4>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  case 5: rk4sSpSetsStep<5>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  case 6: rk4sSpSetsStep<6>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  default: rk4sSpSetsStep<0>(P, sN, A, b, h, Jv, F, Y, MU, Y0, AB, KB); break;
  }
}

// W^T x = b for nc right-hand sides at once: row i of B at B + i*ldb, columns 0..nc-1 (dgetrs's steps; row swaps,
// unit lower, upper; each column sees the operations luSolveT does)
static inline void rk4sLuSolveTMulti(const double *W, int n, const int *piv, double *B, int ldb, int nc) {
  for (int i = 0; i < n; ++i) {
    const int ip = piv[i] - 1;
    if (ip != i) {
      double *x = B + (size_t)i * ldb, *y = B + (size_t)ip * ldb;
      for (int q = 0; q < nc; ++q) { const double t = x[q]; x[q] = y[q]; y[q] = t; }
    }
  }
  // eliminate row k from rows [i0, i1) with the factors in column k of W
  auto elim = [&](int k, int i0, int i1) {
    const double *c = W + (size_t)k * n, *bk = B + (size_t)k * ldb;
    for (int i = i0; i < i1; ++i) {
      const double f = c[i]; double *bi = B + (size_t)i * ldb;
      for (int q = 0; q < nc; ++q) bi[q] -= bk[q] * f;
    }
  };
  for (int k = 0; k < n; ++k) elim(k, k + 1, n);
  for (int k = n - 1; k >= 0; --k) {
    double *bk = B + (size_t)k * ldb;
    const double d = W[(size_t)k * n + k];
    for (int q = 0; q < nc; ++q) bk[q] /= d;
    elim(k, 0, k);
  }
}
// dst += a * src over the active blocks (flat when all are active)
static inline void rk4sBlkAxpy(double *__restrict dst, const double *__restrict src, double a, int n, int nb,
                               const char *act, bool all) {
  if (all) { const int m = n * nb; for (int j = 0; j < m; ++j) dst[j] += a * src[j]; return; }
  for (int r = 0; r < nb; ++r) if (act[r]) for (int j = r * n; j < (r + 1) * n; ++j) dst[j] += a * src[j];
}
#pragma GCC pop_options
#endif
