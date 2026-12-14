// The jump of a delay() right-hand side when a jumped state arrives through its
// delay, shared by the delay() adjoints (cvodesadj, the rk4s fills).
#ifndef RXODE2_DDE_ARRIVAL_JUMP_H
#define RXODE2_DDE_ARRIVAL_JUMP_H
#include <vector>
#include <cmath>
#include <cfloat>

// A jump amt in state j that reaches f_i through delay(y_j, tau_ij) at t = xi.
struct rxDdeArrival { int i, j; double xi, amt; };

// Collects into grp the unused arrivals into the same f_i as arr[a] chained
// within 4 dlt of it, marking them used; xlo/xhi get the group's first/last xi.
static inline void rxDdeArrivalGroup(const std::vector<rxDdeArrival> &arr, size_t a, double dlt,
                                     std::vector<char> &used, std::vector<size_t> &grp,
                                     double &xlo, double &xhi) {
  int ii = arr[a].i;
  grp.clear();
  grp.push_back(a);
  used[a] = 1;
  for (size_t g = 0; g < grp.size(); ++g)
    for (size_t q = a + 1; q < arr.size(); ++q)
      if (!used[q] && arr[q].i == ii && fabs(arr[q].xi - arr[grp[g]].xi) <= 4.0 * dlt) {
        grp.push_back(q);
        used[q] = 1;
      }
  xlo = xhi = arr[a].xi;
  for (size_t g = 0; g < grp.size(); ++g) {
    xlo = fmin(xlo, arr[grp[g]].xi);
    xhi = fmax(xhi, arr[grp[g]].xi);
  }
}

// Gives each group member its linearized share lin[g] plus the rest of the jump
// split by size (all of it for a single arrival).
static inline void rxDdeArrivalSplit(const std::vector<size_t> &grp, const std::vector<double> &lin,
                                     double jump, std::vector<double> &share) {
  double lsum = 0.0, labs = 0.0;
  for (size_t g = 0; g < grp.size(); ++g) {
    lsum += lin[g];
    labs += fabs(lin[g]);
  }
  for (size_t g = 0; g < grp.size(); ++g) {
    double w = (labs > 0.0) ? fabs(lin[g]) / labs : 1.0 / (double)grp.size();
    share[grp[g]] = lin[g] + (jump - lsum) * w;
  }
}

// Each arrival's share of the jump f_i(xi+) - f_i(xi-).  The jump is measured
// at t = xi by moving only the delay lookups, with a stencil that cancels their
// smooth part, so it is exact for a nonlinear f.  Arrivals into one f_i closer
// than the stencil are measured together: each keeps its linearized share
// F_Xd_ij amt, F_Xd averaged over both sides, and the rest of the jump is split
// by size (all of it for a single arrival).
//   rhsI(x, off, i): f_i at t = x with every delay lookup moved by off;
//   fxdRow(x, off, i, row): row[j] = F_Xd_ij there.
template <class RhsI, class FxdRow>
static inline std::vector<double> rxDdeArrivalShares(const std::vector<rxDdeArrival> &arr, int nBase,
                                                     RhsI rhsI, FxdRow fxdRow) {
  std::vector<double> share(arr.size(), 0.0), row(nBase > 0 ? nBase : 1, 0.0);
  std::vector<char> used(arr.size(), 0);
  std::vector<size_t> grp;
  for (size_t a = 0; a < arr.size(); ++a) {
    if (used[a]) continue;
    int ii = arr[a].i;
    // one-sided extrapolations err by O(dlt^2 f''): keep dlt only clear of the
    // roundoff in t
    double dlt = fmax(1e-8, 1e4 * DBL_EPSILON * fabs(arr[a].xi));
    double xi, xhi;
    rxDdeArrivalGroup(arr, a, dlt, used, grp, xi, xhi);
    // f_i extrapolated from the left to the first arrival and from the right to
    // the last one
    double jump = 2.0 * rhsI(xi, xhi - xi + dlt, ii) - rhsI(xi, xhi - xi + 2.0 * dlt, ii) -
      2.0 * rhsI(xi, -dlt, ii) + rhsI(xi, -2.0 * dlt, ii);
    std::vector<double> lin(grp.size(), 0.0);
    for (int side = 0; side < 2; ++side) {
      fxdRow(xi, (side == 0) ? -dlt : xhi - xi + dlt, ii, row.data());
      for (size_t g = 0; g < grp.size(); ++g) lin[g] += 0.5 * row[arr[grp[g]].j] * arr[grp[g]].amt;
    }
    rxDdeArrivalSplit(grp, lin, jump, share);
  }
  return share;
}

#endif  // RXODE2_DDE_ARRIVAL_JUMP_H
