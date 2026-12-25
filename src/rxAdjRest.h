// States at rest in a recorded forward solve (#3082), one answer for every adjoint that reverses the solver's own steps
// (liblsodaadj, ros4s) or
// takes error-controlled steps of its own (dop853s, ...).  #included into par_solve.cpp.
//
// The error test sees a state's own changes only: at an equilibrium (a dose with f() = 0, a baseline) every step and
// order passes, and the reversal of those steps is not accurate for the state's sensitivities.  A subject with such a
// state is solved again; where a state rests, the solver integrates (y, d), d the difference between the solution from
// a slightly displaced start and y, so that d (to first order the propagation of a sensitivity) has a say in the
// step.  y itself follows the same step formula as before.
#ifndef RX_ADJ_REST_H
#define RX_ADJ_REST_H
// what lsAdjRestFind() found
struct lsAdjRest {
  std::vector<std::vector<int> > rest;      // per segment, in the order they open: its resting states
  std::vector<double> lip;                  // per segment: the largest |J_cc| (the Adams steps' stability)
  bool found = false;                       // some segment has one
  double doseMax = 1.0;                     // the subject's largest dose: the scale of a sensitivity to f()
};
static const double lsAdjProbeRel = 1e-4;   // the displacement, relative to the state (of a zero state: itself)

// the displaced companion of one segment: z = (y, d) and its tolerances
struct lsAdjPair {
  int n = 0;
  std::vector<double> z, zs, rtol, atol;
  double atolD = 0.0, sc = 1.0;            // sc: z holds sc * d
  // the start: the states `rest` of y displaced; rt, at: the n tolerances of y; doseMax: lsAdjRest's
  void start(double doseMax, int n_, const double *y, const double *rt, const double *at,
             const std::vector<int> &rest) {
    n = n_;
    rxMemAssign(adjointSweep, z, (size_t)2 * n, 0.0);
    rxMemAssign(adjointSweep, zs, (size_t)n, 0.0);
    rxMemAssign(adjointSweep, rtol, rt, rt + n);
    rxMemAssign(adjointSweep, atol, at, at + n);
    rxMemResize(adjointSweep, rtol, (size_t)2 * n);
    rxMemResize(adjointSweep, atol, (size_t)2 * n);
    std::copy(y, y + n, z.begin());
    double dMax = 0.0, aMin = R_PosInf;
    for (int c : rest) {
      // (unequal displacements: an equal one of coupled states can itself be at rest)
      const double w = 1.0 + 0.3 * fmod(0.618 * (c + 1), 1.0);
      const double d = lsAdjProbeRel * w * (y[c] != 0.0 ? fabs(y[c]) : 1.0);
      z[(size_t)n + c] = d;
      dMax = std::max(dMax, d);
    }
    // the tolerances of a sensitivity of the size of the dose, scaled to d
    for (int c : rest) aMin = std::min(aMin, atol[c]);
    atolD = std::max(aMin * dMax / doseMax, DBL_MIN / DBL_EPSILON);
    for (int i = 0; i < n; ++i) {
      rtol[(size_t)n + i] = std::max(rtol[i], 100.0 * DBL_EPSILON);
      floorAt(i, y[i]);
    }
  }
  // z = (y, sc d) instead, sc such that the tolerance of y, the same for every state, serves d as well
  void oneTol() {
    sc = atol[0] / atolD;
    for (int i = n; i < 2 * n; ++i) z[i] *= sc;
  }
  // (a difference is not resolved below the rounding error of what it is the difference of)
  void floorAt(int i, double y) { atol[(size_t)n + i] = std::max(atolD, 16.0 * DBL_EPSILON * fabs(y)); }
  // d/dt z from the model's f(y, dy)
  template <class F> void rhs(F f, double *x, double *dx) {
    for (int i = 0; i < n; ++i) zs[i] = x[i] + x[n + i] / sc;
    f(zs.data(), dx + n);
    f(x, dx);   // (last: what the model leaves in the subject is of the solution)
    for (int i = 0; i < n; ++i) {
      dx[n + i] = (dx[n + i] - dx[i]) * sc;
      if (!R_FINITE(dx[n + i])) dx[n + i] = 0.0;
      floorAt(i, x[i]);
    }
  }
};

// The resting states of each segment that a sensitivity can reach: a state whose recorded changes stay within its
// relative tolerance while the right-hand side would answer a displacement of it.  live: the states with a nonzero
// sensitivity so far, from the initial conditions, dose records, F_p and, through J, from each other.
// V, the record: segments 0 .. nSeg() - 1 with start time t0(sg) and state y0(sg), whose steps begin(sg) ..
// end(sg) - 1 end at tn(k) in the state y(sg, k).
template <class REC, class EV, class EN>
static void lsAdjRestFind(const REC &V, rx_solving_options_ind *ind, int nBase, int np, const double *rtol,
                          const double *dx0, EV evalJ, EN enter, lsAdjRest &P) {
  size_t nSeg = 0;   // the segments up to the last one with a still state
  rxMemAssign(adjointSweep, P.rest, V.nSeg(), std::vector<int>());
  rxMemAssign(adjointSweep, P.lip, V.nSeg(), 0.0);
  for (size_t sg = 0; sg < V.nSeg(); ++sg) {
    for (int c = 0; c < nBase && V.begin(sg) < V.end(sg); ++c) {
      bool still = true;
      const double y0 = V.y0(sg)[c], tol = rtol[c] * fabs(y0);
      for (size_t k = V.begin(sg); still && k < V.end(sg); ++k) still = fabs(V.y(sg, k)[c] - y0) <= tol;
      if (still) { P.rest[sg].push_back(c); nSeg = sg + 1; }
    }
  }
  if (nSeg == 0) return;
  // |J| at the segment's start and end
  auto jacMax = [&](size_t sg, std::vector<double> &J, std::vector<char> *live) {
    const size_t kE = V.end(sg) - 1;
    enter((int)sg);
    std::fill(J.begin(), J.end(), 0.0);
    for (int e = 0; e < 2; ++e) {
      const double *fx, *fp;
      evalJ(e ? V.tn(kE) : V.t0(sg), e ? V.y(sg, kE) : V.y0(sg), &fx, &fp);
      for (size_t q = 0; q < J.size(); ++q) J[q] = std::max(J[q], fabs(fx[q]));
      for (int q = 0; live != NULL && q < nBase * np; ++q) if (fp[q] != 0.0) (*live)[(size_t)(q / np)] = 1;
    }
    for (int c = 0; c < nBase; ++c) P.lip[sg] = std::max(P.lip[sg], J[(size_t)c * nBase + c]);
  };
  std::vector<char> live((size_t)nBase, 0);
  for (int q = 0; dx0 != NULL && q < nBase * np; ++q) if (dx0[q] != 0.0) live[(size_t)(q / np)] = 1;
  std::vector<double> J((size_t)nBase * nBase);
  auto dosed = [&](int raw) {   // a dose record (raw < 0: one the model pushed)
    const int ev = getEvid(ind, raw);
    if (isObs(ev) || !isDose(ev)) return;
    int _wh, _cmt, _wh100, _whI, _wh0; getWh(ev, &_wh, &_cmt, &_wh100, &_whI, &_wh0);
    if (_cmt < 0 || _cmt >= nBase) return;
    live[(size_t)_cmt] = 1;
    const double a = fabs(getDose(ind, raw));
    if (R_FINITE(a)) P.doseMax = std::max(P.doseMax, a);
  };
  double upTo = R_NegInf;
  for (size_t sg = 0; sg < nSeg; ++sg) {
    // (data whose time restarts at a reset: every dose counts from there on)
    const double tEnd = sg > 0 && V.t0(sg) < V.t0(sg - 1) ? R_PosInf : std::max(upTo, V.t0(sg) + 1e-8);
    for (int i = 0; i < ind->n_all_times; ++i) {
      const double ti = ind->timeThread[ind->ix[i]];
      if (ti > upTo && ti <= tEnd) dosed(ind->ix[i]);
    }
    for (int k = 0; k < ind->extraDoseN[0]; ++k) {
      const double ti = getAllTimes(ind, -1 - k);
      if (ti > upTo && ti <= tEnd) dosed(-1 - k);
    }
    upTo = tEnd;
    if (V.begin(sg) >= V.end(sg)) continue;
    jacMax(sg, J, &live);
    const double span = fabs(V.tn(V.end(sg) - 1) - V.t0(sg));
    for (bool more = true; more;) {
      more = false;
      for (int i = 0; i < nBase; ++i) for (int j = 0; j < nBase && !live[i]; ++j)
        if (live[j] && J[(size_t)i * nBase + j] != 0.0) { live[i] = 1; more = true; }
    }
    std::vector<int> &R = P.rest[sg];
    R.erase(std::remove_if(R.begin(), R.end(), [&](int c) {
      double r = 0.0;   // the response to a displacement of c
      for (int i = 0; i < nBase; ++i) r = std::max(r, J[(size_t)i * nBase + c]);
      return !live[c] || !(r * span > 1e-3);
    }), R.end());
    P.found = P.found || !R.empty();
  }
  for (size_t sg = nSeg; P.found && sg < V.nSeg(); ++sg)
    if (V.begin(sg) < V.end(sg)) jacMax(sg, J, NULL);
}
#endif
