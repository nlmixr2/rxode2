// Block form of the one-step transposes for the order-1 model z = (x, dx/deta):
// n plain states, then nb - 1 blocks of n first-order sensitivities.  J(z) is block
// lower triangular, every diagonal block equals f_x and block k >= 1 depends on x and
// block k only, so J^T u needs only the first n columns of J (n x n for f_x, n x n for
// each coupling C_k) and a block (set k, block) whose costate is zero stays zero.
#ifndef RK4S_BLK_H
#define RK4S_BLK_H
#include <vector>
#include <algorithm>
#include <type_traits>
#include <string>
#include <cmath>
#include <cstddef>
#include <cstring>
#include "../inst/include/rxMemAlloc.h"

// The stack compiles at -O2, which does not vectorize before gcc 12: the hot loops below work on two doubles to a
// register themselves.  Every entry sees the operations of the plain loop in its order (no contraction without FMA
// hardware flags), so the results are those of the scalar loops.
typedef double rk4sV2 __attribute__((vector_size(16)));
static inline rk4sV2 rk4sLd(const double *p) { rk4sV2 v; std::memcpy(&v, p, sizeof(v)); return v; }
static inline void rk4sSt(double *p, rk4sV2 v) { std::memcpy(p, &v, sizeof(v)); }
// out = c0 y + sum_q c[q] p[q] over m values, the nt terms added one after another (out may be y)
static inline void rk4sSumTerms(double *out, int m, double c0, const double *y, int nt, const double *c,
                                const double *const *p) {
  int j = 0;
  for (; j + 4 <= m; j += 4) {
    rk4sV2 a = c0 * rk4sLd(y + j), b = c0 * rk4sLd(y + j + 2);
    for (int q = 0; q < nt; ++q) { a += c[q] * rk4sLd(p[q] + j); b += c[q] * rk4sLd(p[q] + j + 2); }
    rk4sSt(out + j, a); rk4sSt(out + j + 2, b);
  }
  if (j + 2 <= m) {
    rk4sV2 a = c0 * rk4sLd(y + j);
    for (int q = 0; q < nt; ++q) a += c[q] * rk4sLd(p[q] + j);
    rk4sSt(out + j, a);
    j += 2;
  }
  for (; j < m; ++j) {
    double a = c0 * y[j];
    for (int q = 0; q < nt; ++q) a += c[q] * p[q][j];
    out[j] = a;
  }
}

extern int rxAdjBlkN, rxAdjBlkNb;   // set at model load (rxData.cpp); 0 = not a block layout

struct rk4sBlkLay {
  int n = 0, nb = 0;
  // at[b * n + a]: the base state that is block b's copy of state a, -1 none (the tangent is structurally zero);
  // empty: the states are in this order and none is missing
  std::vector<int> at;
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
// act: the blocks of the costate lam with a nonzero entry, block 0 on when any is; false: lam is zero
static inline bool rk4sBlkActive(int n, int nb, const double *lam, char *act) {
  bool any = false;
  for (int b = 0; b < nb; ++b) {
    act[b] = std::any_of(lam + b * n, lam + (b + 1) * n, [](double v) { return v != 0.0; });
    any = any || act[b];
  }
  if (any) act[0] = 1;
  return any;
}
// whether every one of the nb flags is set
static inline bool rk4sBlkAll(const char *act, int nb) {
  for (int b = 0; b < nb; ++b) if (!act[b]) return false;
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
  std::vector<int> at, pos;   // the layout's base states (-1: none) and each base state's place in it
  bool ordered = true;        // ... they are the base states in their own order
  std::vector<int> fxA, fxJ, fxK, cpRow, cpJ, cpK, cpB, fpRow, fpP, fpK, fpB;
  // the same entries by column, as the lanes read them (rows ascend): column j's of f_x are fjS[j] .. fjS[j + 1] of
  // (row fjA, slot fjK), block r's coupling to state j cjS[r * n + j] .. of (row within the block cjA, slot cjK)
  std::vector<int> fjS, fjA, fjK, cjS, cjA, cjK;
  // F_p by parameter: block r, parameter p has the entries fqS[r * np + p] .. fqS[r * np + p + 1] of fqA (row within
  // the block) and fqK (value slot), rows ascending; none when p's column is the one of an earlier parameter, fpSame[p]
  std::vector<int> fqS, fqA, fqK, fpSame;
  // diagonal-block entries of blocks >= 1 that sit in another slot than block 0's equal entry (dgK[i] against dgK0[i]):
  // the sweep uses block 0's slot for every block, so the values are compared when the stage Jacobians are read
  std::vector<int> dgK, dgK0;
};
static inline bool rk4sSpDiagEq(const rk4sSpPat &P, const double *Jv) {
  for (size_t i = 0; i < P.dgK.size(); ++i) {
    const double v = Jv[P.dgK[i]], w = Jv[P.dgK0[i]];
    if (std::fabs(v - w) > 1e-9 * (1.0 + std::fabs(w))) return false;
  }
  return true;
}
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
    if (fc != NULL) {
      const int r = c / bn, j = c % bn, nRow = r == 0 ? nBase : bn;
      for (int i = 0; i < nRow; ++i) sc += lam[r * bn + i] * fc[i * bn + j];
      return sc;
    }
    if (c >= (int)sp->pos.size()) return 0.0;   // (a state past the companion's: a recorded tangent)
    const int r = sp->pos[c] / bn, j = sp->pos[c] % bn;
    for (size_t e = 0; e < sp->fxA.size(); ++e) if (sp->fxJ[e] == j) {
      const int i = sp->at[(size_t)r * bn + sp->fxA[e]];
      if (i >= 0) sc += lam[i] * jv[sp->fxK[e]];
    }
    if (r == 0) {
      for (size_t e = 0; e < sp->cpRow.size(); ++e)
        if (sp->cpJ[e] == j) sc += lam[sp->at[sp->cpRow[e]]] * jv[sp->cpK[e]];
    }
    return sc;
  }
};

// Lane form of one explicit-RK step transposed for S sets on the companion's value vectors.  The block-0 vectors of
// the active sets are the first lanes (lane ai is the ai-th active set; MU, np x A2, holds their F_p^T kb sums, set ai
// at p * A2 + ai).  The vectors of blocks >= 1 are linear and autonomous (J_x only), so the active (set, block)
// vectors that are proportional to each other are one class, one lane swept once, after the block-0 lanes (the FOCEI
// sets: every Hessian-row set carries the same vector in its block, so those q vectors are one; the full set's
// blocks join it only where they are multiples of it).  A member (set, block r, class a, factor c) is c times its
// class's vector: its coupling into its set's block 0 (C_r^T) and its F_p^T sum are those of the class's lane,
// scaled by c, and the vector written back is c times the class's.  State j of lane q is at j * L2 + q (L2 = A2 +
// number of classes), so one entry of J reads its value once for all lanes.  Equal vectors have c = 1 and are
// bit-identical to their class's; proportional ones differ by rounding only (the test is rk4sLaneTol).  F_p^T is
// formed once per step over the stages, so its sums differ from the single-set pass by rounding only.
struct rk4sLaneScr {
  std::vector<double> Y, Y0, KB, AB, MU, MJ, G;   // KB: the stage kb of every stage (stage i at i * m)
  struct Mem { int r, cls, ai; double c; };   // a member: block r of the active set ai is c times class cls's vector
  std::vector<Mem> mem;                       // ordered by block
  std::vector<int> setOf, clsSet, clsBlk;   // set of each block-0 lane; (set, block) holding each class's vector
  std::vector<int> gOff;                    // the start of each block's members in mem
  std::vector<double> clsNorm;
  int L2 = 0, m = 0;                        // lanes, and values of one stage, of the last step
  std::vector<char> act;
  std::vector<double> lamP; std::vector<const double *> lamQ;   // the costates in the layout's order
};
static const int rk4sMaxTerms = 40;   // the terms of a stage sum: at most twice the stages of a tableau
static const double rk4sLaneTol = 1e-14;   // proportional: |v_j - c ref_j| <= tol |v_j| in every component
// the lanes of the active flags act (S x nb, block 0 of an active set is on): setOf, classes and members filled; the
// number of lanes returned, A the number of active sets
// the class of the vector v of block r of set k among the classes so far (a new one when none fits): its factor in c
static inline int rk4sLaneClass(int n, int r, int k, const double *v, const double *const *lamS, rk4sLaneScr &w,
                                double &c) {
  for (int q = 0; q < (int)w.clsSet.size(); ++q) {
    if (!(w.clsNorm[q] > 0.0)) continue;   // (a zero or underflowed reference norm gives no factor)
    const double *ref = lamS[w.clsSet[q]] + (size_t)w.clsBlk[q] * n;
    double d = 0.0;
    for (int j = 0; j < n; ++j) d += v[j] * ref[j];
    const double cq = d / w.clsNorm[q];
    int j = 0;   // (a small component beside a large one counts as much; a NaN fails)
    while (j < n && std::fabs(v[j] - cq * ref[j]) <= rk4sLaneTol * std::fabs(v[j])) ++j;
    if (j == n) { c = cq; return q; }
  }
  double d = 0.0;
  for (int j = 0; j < n; ++j) d += v[j] * v[j];
  w.clsSet.push_back(k); w.clsBlk.push_back(r); w.clsNorm.push_back(d);
  c = 1.0;
  return (int)w.clsSet.size() - 1;
}
static inline int rk4sLaneBuild(int S, int nb, int n, const char *act, const double *const *lamS,
                                rk4sLaneScr &w, int &A) {
  w.setOf.clear(); w.mem.clear(); w.clsSet.clear(); w.clsBlk.clear(); w.clsNorm.clear();
  std::vector<int> &ai = w.gOff;   // (index among the active sets; the block starts below)
  rxMemAssign(adjointSweep, ai, (size_t)S, -1);
  A = 0;
  for (int k = 0; k < S; ++k) if (act[(size_t)k * nb]) { ai[k] = A++; w.setOf.push_back(k); }
  for (int r = 1; r < nb; ++r) for (int k = 0; k < S; ++k) {
    if (!act[(size_t)k * nb + r]) continue;
    double c = 1.0;
    const int a = rk4sLaneClass(n, r, k, lamS[k] + (size_t)r * n, lamS, w, c);
    w.mem.push_back({r, a, ai[k], c});
  }
  w.gOff.clear();   // the members of block r (they are in block order): mem[gOff[r]] .. mem[gOff[r + 1]]
  for (int r = 0, i = 0; r <= nb; ++r) {
    while (i < (int)w.mem.size() && w.mem[i].r < r) ++i;
    w.gOff.push_back(i);
  }
  return A + (int)w.clsSet.size();
}
// stage kb: h b_i Y0 + sum_{l>i} h A[l][i] abar_l over m values (the order of the pushes into the earlier stages)
static inline void rk4sLaneKb(int sN, int i, const double *A, const double *b, double h, int m,
                              const double *Y0, const double *AB, double *KB) {
  double c[rk4sMaxTerms]; const double *p[rk4sMaxTerms]; int nt = 0;
  for (int l = sN - 1; l > i; --l) {
    const double a = A[(size_t)l * sN + i];
    if (a != 0.0) { c[nt] = h * a; p[nt++] = AB + (size_t)l * m; }
  }
  rk4sSumTerms(KB, m, h * b[i], Y0, nt, c, p);
}
// f(K), K the compile-time constant n when 1 <= n <= MAX, else 0 (any count): the innermost loops' lengths
template <int MAX, int K = 1, class F>
static inline void rk4sWithCount(int n, F f) {
  if constexpr (K > MAX) f(std::integral_constant<int, 0>());
  else if (n == K) f(std::integral_constant<int, K>());
  else rk4sWithCount<MAX, K + 1>(n, f);
}
// ab[state j][q0 .. q0 + LT) += sum over j's entries of jv[k] kb[state a][the same lanes]: the lanes stay in registers
template <int LT>
static inline void rk4sLaneFx(const rk4sSpPat &P, const double *jv, const double *kb, double *ab, int L2, int q0) {
  const int *S = P.fjS.data(), *A = P.fjA.data(), *K = P.fjK.data();
  for (int j = 0; j < P.n; ++j) {
    double *d = ab + (size_t)j * L2 + q0;
    rk4sV2 x[LT / 2 + 1]; double y = 0.0;
    for (int u = 0; u < LT / 2; ++u) x[u] = rk4sLd(d + 2 * u);
    if (LT % 2) y = d[LT - 1];
    for (int t = S[j]; t < S[j + 1]; ++t) {
      const double v = jv[K[t]], *sr = kb + (size_t)A[t] * L2 + q0;
      for (int u = 0; u < LT / 2; ++u) x[u] += v * rk4sLd(sr + 2 * u);
      if (LT % 2) y += v * sr[LT - 1];
    }
    for (int u = 0; u < LT / 2; ++u) rk4sSt(d + 2 * u, x[u]);
    if (LT % 2) d[LT - 1] = y;
  }
}
// the entries of J_x and the coupling of one stage over all lanes: ab += J_x^T kb.  The coupling goes by entry for
// each block: a member's class lane (kb at lane A2 + class) times C_r, with the member's factor, into the block-0 lane
// of the member's set
// f(NU, u0, n) for a block's nm members, n of them from u0 on: all when nm <= 3 (NU = nm), else 8 at a time (NU = 0)
template <class F>
static inline void rk4sLaneMembers(int nm, F f) {
  if (nm > 3) for (int u0 = 0; u0 < nm; u0 += 8) f(std::integral_constant<int, 0>(), u0, std::min(nm - u0, 8));
  else if (nm > 0) rk4sWithCount<3>(nm, [&](auto NU) { f(NU, 0, nm); });
}
template <int NU>
static inline void rk4sLaneCpl(const rk4sSpPat &P, int L2, int A2, int r, const double *jv, const rk4sLaneScr::Mem *mb,
                               int nm, const double *kb, double *ab) {
  const int n = P.n, NN = NU > 0 ? NU : nm;
  int ai[8], cl[8]; double cc[8];
  for (int u = 0; u < NN; ++u) { ai[u] = mb[u].ai; cl[u] = A2 + mb[u].cls; cc[u] = mb[u].c; }
  const int *S = &P.cjS[(size_t)r * n], *A = P.cjA.data(), *K = P.cjK.data();
  for (int j = 0; j < n; ++j) {
    if (S[j] == S[j + 1]) continue;
    double f[8] = {0, 0, 0, 0, 0, 0, 0, 0};
    for (int e = S[j]; e < S[j + 1]; ++e) {
      const double v = jv[K[e]], *sr = kb + (size_t)A[e] * L2;
      for (int u = 0; u < NN; ++u) f[u] += v * sr[cl[u]];
    }
    double *d = ab + (size_t)j * L2;
    for (int u = 0; u < NN; ++u) d[ai[u]] += cc[u] * f[u];
  }
}
// ... every block's members (kb and ab may be one array: the classes' lanes are read, the sets' lanes written)
static inline void rk4sLaneCplAll(const rk4sSpPat &P, int L2, int A2, const double *jv, const rk4sLaneScr &w,
                                  const double *kb, double *ab) {
  for (int r = 1; r < P.nb; ++r)
    rk4sLaneMembers(w.gOff[r + 1] - w.gOff[r], [&](auto NU, int u0, int nm) {
      rk4sLaneCpl<NU>(P, L2, A2, r, jv, &w.mem[w.gOff[r] + u0], nm, kb, ab);
    });
}
static inline void rk4sLaneJx(const rk4sSpPat &P, int L2, int A2, const double *jv, const rk4sLaneScr &w,
                              const double *__restrict kb, double *__restrict ab) {
  for (int q0 = 0; q0 < L2; q0 += 12)
    rk4sWithCount<12>(std::min(L2 - q0, 12), [&](auto L) { rk4sLaneFx<L>(P, jv, kb, ab, L2, q0); });
  rk4sLaneCplAll(P, L2, A2, jv, w, kb, ab);
}
// mu += F_p^T kb of every stage of a step (KBA: stage i's kb at i * m; Jv[i]: its companion values).  F_p only
// feeds mu, so it is formed after the stage recursion: each entry's indices are read once for all stages and
// lanes.  Block 0's lanes are the sets in order (contiguous in MU); the other blocks go by parameter, two lanes at a
// time, the sums kept in registers over the entries and stages (stage sN - 1 first).
template <int LT>
static inline void rk4sLaneFp0(const rk4sSpPat &P, int sN, int L2, int A2, int m, const double *const *Jv,
                               const double *KBA, double *mu) {
  const int L = LT > 0 ? LT : A2;
  const int *fqS = P.fqS.data(), *fqA = P.fqA.data(), *fqK = P.fqK.data();
  for (int p = 0; p < P.np; ++p) for (int t = fqS[p]; t < fqS[p + 1]; ++t) {
    double *__restrict d = mu + (size_t)p * A2;
    const double *__restrict sr = KBA + (size_t)fqA[t] * L2;
    const int k = fqK[t];
    for (int i = sN - 1; i >= 0; --i) {
      const double v = Jv[i][k];
      for (int q = 0; q < L; ++q) d[q] += v * sr[(size_t)i * m + q];
    }
  }
}
template <int NU>
static inline void rk4sLaneFpMem(const rk4sSpPat &P, int sN, int L2, int A2, int m, const double *const *Jv,
                                 const rk4sLaneScr::Mem *mb, int nm, int r, const double *KBA, double *mu) {
  const int np = P.np, NN = NU > 0 ? NU : nm;
  const int *fqS = P.fqS.data(), *fqA = P.fqA.data(), *fqK = P.fqK.data();
  int ai[8], cl[8]; double cc[8];
  for (int u = 0; u < NN; ++u) { ai[u] = mb[u].ai; cl[u] = A2 + mb[u].cls; cc[u] = mb[u].c; }
  for (int p = 0; p < np; ++p) {
    if (P.fpSame[p] != p) continue;
    double f[8] = {0, 0, 0, 0, 0, 0, 0, 0};
    for (int t = fqS[(size_t)r * np + p]; t < fqS[(size_t)r * np + p + 1]; ++t) {
      const int k = fqK[t];
      const double *sr = KBA + (size_t)fqA[t] * L2;
      for (int i = sN - 1; i >= 0; --i) {
        const double v = Jv[i][k];
        for (int u = 0; u < NN; ++u) f[u] += v * sr[(size_t)i * m + cl[u]];
      }
    }
    for (int u = 0; u < NN; ++u) mu[(size_t)p * A2 + ai[u]] += cc[u] * f[u];
  }
}
static inline void rk4sLaneFp(const rk4sSpPat &P, int sN, int L2, int A2, int m, const double *const *Jv,
                              const rk4sLaneScr &w, const double *KBA, double *mu) {
  rk4sWithCount<16>(A2, [&](auto L) { rk4sLaneFp0<L>(P, sN, L2, A2, m, Jv, KBA, mu); });
  for (int r = 1; r < P.nb; ++r)
    rk4sLaneMembers(w.gOff[r + 1] - w.gOff[r], [&](auto NU, int u0, int nm) {
      rk4sLaneFpMem<NU>(P, sN, L2, A2, m, Jv, &w.mem[w.gOff[r] + u0], nm, r, KBA, mu);
    });
}
// the costates lam (one per set, in the layout's order) of the lanes into Y
static inline void rk4sLaneIn(const rk4sSpPat &P, int L2, int A2, const rk4sLaneScr &w, const double *const *lam,
                              double *Y) {
  for (int q = 0; q < L2; ++q) {   // (a class's lane is its first member's vector)
    const double *v = q < A2 ? lam[w.setOf[q]] : lam[w.clsSet[q - A2]] + (size_t)w.clsBlk[q - A2] * P.n;
    for (int j = 0; j < P.n; ++j) Y[(size_t)j * L2 + q] = v[j];
  }
}
// active set ai's vector in base-state order from the lanes Y (states of the layout only)
static inline void rk4sLaneOut(const rk4sSpPat &P, int L2, int A2, const rk4sLaneScr &w, int ai, const double *Y,
                               double *out) {
  const int n = P.n;
  auto put = [&](int r, int q, double c) {
    for (int j = 0; j < n; ++j) {
      const int i = P.at[(size_t)r * n + j];
      if (i >= 0) out[i] = c == 0.0 ? 0.0 : c * Y[(size_t)j * L2 + q];
    }
  };
  put(0, ai, 1.0);
  for (int r = 1; r < P.nb; ++r) {
    const rk4sLaneScr::Mem *x = NULL;
    for (int u = w.gOff[r]; u < w.gOff[r + 1] && x == NULL; ++u) if (w.mem[u].ai == ai) x = &w.mem[u];
    if (x != NULL) put(r, A2 + x->cls, x->c); else put(r, 0, 0.0);
  }
}
// the stage costate kb of stage i of the last step, active set ai
static inline void rk4sLaneStageKb(const rk4sSpPat &P, const rk4sLaneScr &w, int i, int ai, double *kb) {
  rk4sLaneOut(P, w.L2, (int)w.setOf.size(), w, ai, w.KB.data() + (size_t)i * w.m, kb);
}
// the sets' costates in the layout's order (w.lamQ; a missing state has none) and their active blocks (w.act)
static inline void rk4sLaneGather(const rk4sSpPat &P, int S, std::vector<double> *const *lamS, rk4sLaneScr &w) {
  const int nP = P.n * P.nb;
  rxMemResize(adjointSweep, w.act, (size_t)S * P.nb);
  rxMemResize(adjointSweep, w.lamQ, (size_t)S);
  if (!P.ordered) rxMemAssign(adjointSweep, w.lamP, (size_t)S * nP, 0.0);
  for (int k = 0; k < S; ++k) {
    const double *lam = lamS[k]->data();
    w.lamQ[k] = lam;
    if (!P.ordered) {
      double *q = &w.lamP[(size_t)k * nP];
      for (int j = 0; j < nP; ++j) if (P.at[j] >= 0) q[j] = lam[P.at[j]];
      w.lamQ[k] = q;
    }
    rk4sBlkActive(P.n, P.nb, w.lamQ[k], &w.act[(size_t)k * P.nb]);
  }
}
// the sets' lanes for a step of sN stages: their costates in w.Y0, w.MU zeroed; the number of sets with a costate
static inline int rk4sLaneBegin(const rk4sSpPat &P, int sN, int S, std::vector<double> *const *lamS, rk4sLaneScr &w) {
  int A2 = 0;
  rk4sLaneGather(P, S, lamS, w);
  w.L2 = rk4sLaneBuild(S, P.nb, P.n, w.act.data(), w.lamQ.data(), w, A2);
  w.m = P.n * w.L2;
  if (A2 == 0) return 0;
  const size_t m = (size_t)w.m;
  rxMemResize(adjointSweep, w.Y, m); rxMemResize(adjointSweep, w.KB, (size_t)sN * m);
  rxMemResize(adjointSweep, w.Y0, m); rxMemResize(adjointSweep, w.AB, (size_t)sN * m);
  rxMemAssign(adjointSweep, w.MU, (size_t)P.np * A2, 0.0);
  rk4sLaneIn(P, w.L2, A2, w, w.lamQ.data(), w.Y0.data());
  return A2;
}
// the step's costates (w.Y) and parameter sums (w.MU) back to the sets
static inline void rk4sLaneEnd(const rk4sSpPat &P, const rk4sLaneScr &w, int A2, std::vector<double> *const *lamS,
                               std::vector<double> *const *muS) {
  for (int ai = 0; ai < A2; ++ai) {
    rk4sLaneOut(P, w.L2, A2, w, ai, w.Y.data(), lamS[w.setOf[ai]]->data());
    double *mu = muS[w.setOf[ai]]->data();
    for (int p = 0; p < P.np; ++p) mu[p] += w.MU[(size_t)P.fpSame[p] * A2 + ai];
  }
}
// One step for the S sets (lam, mu per set); a set without costate is left as it is (w.setOf: the others).
// Jv[i]: stage i's companion values.
static inline void rk4sLaneStep(const rk4sSpPat &P, int sN, const double *A, const double *b, double h,
                                const double *const *Jv, int S, std::vector<double> *const *lamS,
                                std::vector<double> *const *muS, rk4sLaneScr &w) {
  const int A2 = rk4sLaneBegin(P, sN, S, lamS, w), L2 = w.L2, m = w.m;
  if (A2 == 0) return;
  for (int i = sN - 1; i >= 0; --i) {
    double *kbi = w.KB.data() + (size_t)i * m;
    rk4sLaneKb(sN, i, A, b, h, m, w.Y0.data(), w.AB.data(), kbi);
    double *abi = w.AB.data() + (size_t)i * m;
    for (int j = 0; j < m; ++j) abi[j] = 0.0;
    rk4sLaneJx(P, L2, A2, Jv[i], w, kbi, abi);
  }
  double one[rk4sMaxTerms]; const double *p[rk4sMaxTerms];
  for (int i = 0; i < sN; ++i) { one[i] = 1.0; p[i] = w.AB.data() + (size_t)i * m; }
  rk4sSumTerms(w.Y.data(), m, 1.0, w.Y0.data(), sN, one, p);
  rk4sLaneFp(P, sN, L2, A2, m, Jv, w, w.KB.data(), w.MU.data());
  rk4sLaneEnd(P, w, A2, lamS, muS);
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
// The second-derivative entries of a Rosenbrock step (its matrix reads theta and the step's start state through J)
// in the lanes' places.  Entry (row a, column b) of J multiplies k_b (b: the base state).  own: c lies in a's own
// block, listed for block 0 and equal in every block (rk4sRosTenLay() checks the places, rk4sRosTenEq() the values of
// other slots); cross: a in block r, c in block 0
struct rk4sRosTen {
  struct E { int a, b, c, k, g = 0; };   // a, c: the row within the block; k: the slot of the value; g: its pair
  std::vector<E> own;
  std::vector<std::vector<E> > cross, par;   // by block r (cross: r >= 1); par: c is the parameter
  std::vector<std::pair<int, int> > pair;   // the pairs (a, b) of all entries, those with b in block 0 first (n0)
  int n0 = 0;
  std::vector<std::pair<int, int> > eq;      // slots of blocks >= 1 that have to hold the value of block 0's slot
  std::vector<int> same;               // the first parameter with the entries of p (the others have none in par)
};
// the parameters with equal entries (a theta and the eta added to it) share those of the first
static inline void rk4sRosParSame(int np, rk4sRosTen &H) {
  std::vector<std::vector<int> > col((size_t)np);
  for (size_t r = 0; r < H.par.size(); ++r) for (const rk4sRosTen::E &e : H.par[r])
    for (int v : {(int)r, e.a, e.b, e.k}) col[e.c].push_back(v);
  H.same.clear();
  for (int p = 0; p < np; ++p) H.same.push_back((int)(std::find(col.begin(), col.begin() + p, col[p]) - col.begin()));
  for (std::vector<rk4sRosTen::E> &v : H.par)
    v.erase(std::remove_if(v.begin(), v.end(), [&](const rk4sRosTen::E &e) { return H.same[e.c] != e.c; }), v.end());
}
// the entries' pairs (a, b), numbered
static inline void rk4sRosPairs(const rk4sSpPat &P, rk4sRosTen &H) {
  H.pair.clear();
  auto each = [&](auto fn) {
    for (rk4sRosTen::E &e : H.own) fn(e);
    for (std::vector<std::vector<rk4sRosTen::E> > *l : {&H.cross, &H.par})
      for (std::vector<rk4sRosTen::E> &v : *l) for (rk4sRosTen::E &e : v) fn(e);
  };
  for (int pass = 0; pass < 2; ++pass) {
    each([&](rk4sRosTen::E &e) {
      if ((P.pos[e.b] < P.n) != (pass == 0)) return;
      const std::pair<int, int> p(e.a, e.b);
      e.g = (int)(std::find(H.pair.begin(), H.pair.end(), p) - H.pair.begin());
      if (e.g == (int)H.pair.size()) H.pair.push_back(p);
    });
    if (pass == 0) H.n0 = (int)H.pair.size();
  }
}
// one entry dJ[a, b]/dy_c of block r >= 1 or, first, of block 0 into the lists; false: the lanes would not serve it
static inline bool rk4sRosAdd(const rk4sSpPat &P, int a, int b, int c, int k, rk4sRosTen &H, std::vector<int> &nOwn) {
  const int n = P.n, r = P.pos[a] / n, ra = P.pos[a] % n, bc = P.pos[c] / n, rc = P.pos[c] % n;
  if (r == 0) {
    H.own.push_back({ra, b, rc, k, 0});
    return bc == 0 && P.pos[b] < n;
  }
  if (bc == 0) { H.cross[r].push_back({ra, b, rc, k, 0}); return true; }
  const auto e0 = std::find_if(H.own.begin(), H.own.end(), [&](const rk4sRosTen::E &e) {
    return e.a == ra && e.b == b && e.c == rc; });
  if (bc != r || e0 == H.own.end()) return false;
  if (e0->k != k) H.eq.push_back({k, e0->k});
  ++nOwn[r];
  return true;
}
// The lists of the companion's entries T; false when some block's own entries are not block 0's
static inline bool rk4sRosTenLay(const rk4sSpPat &P, const rk4sSpTen &T, int nBase, rk4sRosTen &H) {
  const int n = P.n;
  H = rk4sRosTen();
  rxMemResize(adjointSweep, H.cross, (size_t)P.nb); rxMemResize(adjointSweep, H.par, (size_t)P.nb);
  std::vector<int> nOwn((size_t)P.nb, 0);
  for (size_t t = 0; t < T.jpQ.size(); ++t) {
    const int ab = T.jpQ[t] / P.np, a = P.pos[ab / nBase];
    H.par[a / n].push_back({a % n, ab % nBase, T.jpQ[t] % P.np, T.jpK[t], 0});
  }
  rk4sRosParSame(P.np, H);
  for (int pass = 0; pass < 2; ++pass) for (size_t t = 0; t < T.jyQ.size(); ++t) {
    const int c = T.jyQ[t] % nBase, ab = T.jyQ[t] / nBase;
    if ((P.pos[ab / nBase] < n) == (pass == 0) && !rk4sRosAdd(P, ab / nBase, ab % nBase, c, T.jyK[t], H, nOwn))
      return false;   // (block 0 first)
  }
  for (int r = 1; r < P.nb; ++r) {   // none is missing where the block has both states
    const auto both = [&](const rk4sRosTen::E &e) {
      return P.at[(size_t)r * n + e.a] >= 0 && P.at[(size_t)r * n + e.c] >= 0; };
    if (nOwn[r] != (int)std::count_if(H.own.begin(), H.own.end(), both)) return false;
  }
  rk4sRosPairs(P, H);
  return true;
}
static inline bool rk4sRosTenEq(const rk4sRosTen &H, const double *Hv) {
  return std::all_of(H.eq.begin(), H.eq.end(), [&](const std::pair<int, int> &e) {
    return std::fabs(Hv[e.first] - Hv[e.second]) <= 1e-9 * (1.0 + std::fabs(Hv[e.second])); });
}
// What the step's matrix reads, transposed: every entry of H adds H_e G_e to row c (own, cross: w.Y; par: w.MJ), G_e =
// sum_i k_i[b] R_i[row a] over the stages, formed once for each pair (a, b) on all lanes (b in a block r >= 1: on the
// classes' lanes, which are the ones that read it)
static inline void rk4sLaneRosTen(const rk4sSpPat &P, const rk4sRosTen &H, int sN, int A2, int nBase, const double *Hv,
                                  const double *k, rk4sLaneScr &w) {
  const int L2 = w.L2, m = w.m;
  rxMemResize(adjointSweep, w.G, H.pair.size() * L2);
  double c[rk4sMaxTerms]; const double *p[rk4sMaxTerms];
  for (int g = 0; g < (int)H.pair.size(); ++g) {
    const int from = g < H.n0 ? 0 : A2;
    for (int i = 0; i < sN; ++i) {
      c[i] = k[(size_t)i * nBase + H.pair[g].second];
      p[i] = w.KB.data() + (size_t)i * m + (size_t)H.pair[g].first * L2 + from;
    }
    // data() + n, not &w.G[n]: without a class from is L2, and the last pair's sum starts at the end of G
    rk4sSumTerms(w.G.data() + (size_t)g * L2 + from, L2 - from, c[0], p[0], sN - 1, c + 1, p + 1);
  }
  auto all = [&](const std::vector<rk4sRosTen::E> &E, int nm, double *D, int ds) {   // lane by lane
    for (const rk4sRosTen::E &e : E) {
      const double v = Hv[e.k], *G = &w.G[(size_t)e.g * L2]; double *d = D + (size_t)e.c * ds;
      int q = 0;
      for (; q + 2 <= nm; q += 2) rk4sSt(d + q, rk4sLd(d + q) + v * rk4sLd(G + q));
      if (q < nm) d[q] += v * G[q];
    }
  };
  all(H.own, L2, w.Y.data(), L2);
  all(H.par[0], A2, w.MJ.data(), A2);
  for (int r = 1; r < P.nb; ++r) for (int u = w.gOff[r]; u < w.gOff[r + 1]; ++u) {   // (a member's class to its set)
    const rk4sLaneScr::Mem &x = w.mem[u];
    const double *G = w.G.data() + A2 + x.cls; double *Y = w.Y.data() + x.ai, *J = w.MJ.data() + x.ai;
    for (const rk4sRosTen::E &e : H.cross[r]) Y[(size_t)e.c * L2] += (Hv[e.k] * x.c) * G[(size_t)e.g * L2];
    for (const rk4sRosTen::E &e : H.par[r]) J[(size_t)e.c * A2] += (Hv[e.k] * x.c) * G[(size_t)e.g * L2];
  }
}
// One Rosenbrock step transposed for the S sets on the lanes of rk4sLaneStep().  W is block lower triangular with
// M = I / (h gamma) - f_x on its diagonal (M, piv: factored), so a stage solves the classes' lanes, adds their
// coupling at the step's start (Jv[0]) to the sets' block-0 lanes and solves those.  Y: the tableau (A, b, gam);
// Hv, k: the companion's second-derivative values at the start, the stage vectors.  w.KB keeps the solved costates.
template <class Tab>
static inline void rk4sLaneRos(const rk4sSpPat &P, const rk4sRosTen &H, const Tab &T, double h, const double *M,
                               const int *piv, const double *const *Jv, const double *Hv, const double *k, int nBase,
                               int S, std::vector<double> *const *lamS, std::vector<double> *const *muS,
                               rk4sLaneScr &w) {
  const int sN = T.s, A2 = rk4sLaneBegin(P, sN, S, lamS, w), L2 = w.L2, m = w.m, np = P.np;
  if (A2 == 0) return;
  rxMemAssign(adjointSweep, w.MJ, (size_t)np * A2, 0.0);
  std::copy(w.Y0.data(), w.Y0.data() + m, w.Y.data());
  double *Y = w.Y.data();
  for (int i = sN - 1; i >= 0; --i) {
    double *R = w.KB.data() + (size_t)i * m, *U = w.AB.data() + (size_t)i * m;
    double c[rk4sMaxTerms]; const double *p[rk4sMaxTerms]; int nt = 0;
    auto term = [&](double v, const double *x) { if (v != 0.0) { c[nt] = v; p[nt++] = x; } };
    for (int l = sN - 1; l > i; --l) {
      term(T.gam[(size_t)l * sN + i] / h, w.KB.data() + (size_t)l * m);
      term(T.A[(size_t)l * sN + i], w.AB.data() + (size_t)l * m);
    }
    rk4sSumTerms(R, m, T.b[i], w.Y0.data(), nt, c, p);
    if (L2 > A2) rk4sLuSolveTMulti(M, P.n, piv, R + A2, L2, L2 - A2);
    rk4sLaneCplAll(P, L2, A2, Jv[0], w, R, R);
    rk4sLuSolveTMulti(M, P.n, piv, R, L2, A2);
    for (int j = 0; j < m; ++j) U[j] = 0.0;
    rk4sLaneJx(P, L2, A2, Jv[i], w, R, U);
    for (int j = 0; j < m; ++j) Y[j] += U[j];
  }
  rk4sLaneRosTen(P, H, sN, A2, nBase, Hv, k, w);
  rk4sLaneFp(P, sN, L2, A2, m, Jv, w, w.KB.data(), w.MU.data());
  rk4sLaneEnd(P, w, A2, lamS, muS);
  for (int ai = 0; ai < A2; ++ai) {
    double *mu = muS[w.setOf[ai]]->data();
    for (int p = 0; p < np; ++p) mu[p] += w.MJ[(size_t)H.same[p] * A2 + ai];
  }
}
// dst += a * src over the active blocks (flat when all are active)
static inline void rk4sBlkAxpy(double *__restrict dst, const double *__restrict src, double a, int n, int nb,
                               const char *act, bool all) {
  if (all) { const int m = n * nb; for (int j = 0; j < m; ++j) dst[j] += a * src[j]; return; }
  for (int r = 0; r < nb; ++r) if (act[r]) for (int j = r * n; j < (r + 1) * n; ++j) dst[j] += a * src[j];
}
#endif
