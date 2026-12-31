// One period of a steady state, reversed: nu := M^T nu and its parameter sums mu += B^T nu.  The reversal is linear in
// the costate, so the period is reversed once for each state that a costate reaches (row k of M and B: from the unit
// costate of state k), whatever the number of periods, of costates and of seed sets.  Shared by the adjoint engines.
#ifndef RX_ADJ_SS_PERIOD_H
#define RX_ADJ_SS_PERIOD_H
#include <vector>
#include <algorithm>
#include "../inst/include/rxMemAlloc.h"
struct rxAdjSsPeriod {
  int n = 0, nMu = 0;                 // the states, the parameter sums
  std::vector<double> M, B; std::vector<char> have;
  void clear() { have.clear(); }      // (another period)
  // row k: the image of unit costate k and its parameter sums
  void put(int k, const double *image, const double *sums) {
    if (have.empty()) {
      rxMemAssign(adjointSweep, have, (size_t)n, 0);
      rxMemAssign(adjointSweep, M, (size_t)n * n, 0.0); rxMemAssign(adjointSweep, B, (size_t)n * nMu, 0.0);
    }
    std::copy(image, image + n, M.begin() + (size_t)k * n);
    std::copy(sums, sums + nMu, B.begin() + (size_t)k * nMu);
    have[k] = 1;
  }
  // row k, made by reverse(nu, mu): the period transposed on the costate nu (a unit one here), its sums added to mu
  template <class F> void row(int k, F reverse) {
    if (!have.empty() && have[k]) return;
    std::vector<double> nu((size_t)n, 0.0), mu((size_t)nMu, 0.0);
    nu[k] = 1.0;
    reverse(nu, mu);
    put(k, nu.data(), mu.data());
  }
  // to += z row k of M
  void mul(int k, double z, double *to) const {
    for (int i = 0; i < n; ++i) to[i] += z * M[(size_t)k * n + i];
  }
  // to[0 .. m - 1] += w times the sums lo .. lo + m - 1 of every row (w[k] != 0 only where the row is made)
  void sums(const double *w, int lo, int m, double *to) const {
    for (int k = 0; k < n; ++k) if (w[k] != 0.0) for (int p = 0; p < m; ++p)
      to[p] += w[k] * B[(size_t)k * nMu + lo + p];
  }
  // the series w = sum_j (M^T)^j nu, its sums w B into mu; settled(nu) after each period: 1 the costate is gone, -1 it
  // stays or decays too slowly, 0 neither yet.  The last answer is returned (0: not within maxPer periods)
  template <class F, class S> int series(std::vector<double> &nu, std::vector<double> &mu, int maxPer, F reverse,
                                         S settled) {
    std::vector<double> w((size_t)n, 0.0), next((size_t)n);
    int st = 0;
    for (int j = 0; j < maxPer && st == 0; ++j) {
      std::fill(next.begin(), next.end(), 0.0);
      for (int k = 0; k < n; ++k) {
        if (nu[k] == 0.0) continue;
        row(k, reverse);
        w[k] += nu[k];
        mul(k, nu[k], next.data());
      }
      nu.swap(next);
      st = settled(nu);
    }
    sums(w.data(), 0, nMu, mu.data());
    return st;
  }
};
#endif
