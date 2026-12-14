// The jump of a delay() right-hand side when a jumped state arrives through its
// delay, shared by the delay() adjoints (cvodesadj, the rk4s fills).
#ifndef RXODE2_DDE_ARRIVAL_JUMP_H
#define RXODE2_DDE_ARRIVAL_JUMP_H
#include <vector>
#include <cmath>
#include <cfloat>

// A jump amt in state j that reaches f_i through delay(y_j, tau_ij) at t = xi.
struct rxDdeArrival { int i, j; double xi, amt; };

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
  for (size_t a = 0; a < arr.size(); ++a) {
    if (used[a]) continue;
    int ii = arr[a].i;
    // one-sided extrapolations err by O(dlt^2 f''): keep dlt only clear of the
    // roundoff in t
    double dlt = fmax(1e-8, 1e4 * DBL_EPSILON * fabs(arr[a].xi));
    std::vector<size_t> grp(1, a);
    used[a] = 1;
    for (size_t g = 0; g < grp.size(); ++g)
      for (size_t q = a + 1; q < arr.size(); ++q)
        if (!used[q] && arr[q].i == ii && fabs(arr[q].xi - arr[grp[g]].xi) <= 4.0 * dlt) {
          grp.push_back(q);
          used[q] = 1;
        }
    double xi = arr[a].xi, xhi = arr[a].xi;
    for (size_t g = 0; g < grp.size(); ++g) {
      xi = fmin(xi, arr[grp[g]].xi);
      xhi = fmax(xhi, arr[grp[g]].xi);
    }
    // f_i extrapolated from the left to the first arrival and from the right to
    // the last one
    double jump = 2.0 * rhsI(xi, xhi - xi + dlt, ii) - rhsI(xi, xhi - xi + 2.0 * dlt, ii) -
      2.0 * rhsI(xi, -dlt, ii) + rhsI(xi, -2.0 * dlt, ii);
    std::vector<double> lin(grp.size(), 0.0);
    for (int side = 0; side < 2; ++side) {
      fxdRow(xi, (side == 0) ? -dlt : xhi - xi + dlt, ii, row.data());
      for (size_t g = 0; g < grp.size(); ++g) lin[g] += 0.5 * row[arr[grp[g]].j] * arr[grp[g]].amt;
    }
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
  return share;
}

#endif  // RXODE2_DDE_ARRIVAL_JUMP_H
