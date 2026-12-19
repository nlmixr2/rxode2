// The replay of a kept record (rxStepReplay::take, header only) refuses a start state that differs in any component.
#include <Rcpp.h>
#include "../../src/rxStepRec.h"
using namespace Rcpp;
struct Dst { int s = 1, nq = 1; std::vector<double> t0, h, a, J, k; };
// [[Rcpp::export]]
IntegerVector stepRecReplayDrive() {
  rxStepRec r; r.s = 1; r.nq = 1; r.ny = 2;
  r.t0 = {0.0}; r.h = {1.0}; r.a = {1.0};
  r.seg.push_back({0.0, 1.0, 0, 1});
  const double ys0[2] = {1.0, 0.0}, ye[2] = {0.5, 0.25};
  r.yStart.assign(ys0, ys0 + 2); r.yEnd.assign(ye, ye + 2);
  IntegerVector out(3);
  { Dst d; rxStepReplay p; p.R = &r; double y[2] = {9, 9}; const double ys[2] = {1.0, 0.0};
    out[0] = p.take(d, 0.0, 1.0, y, 2, ys) && y[1] == 0.25; }       // same state: taken
  { Dst d; rxStepReplay p; p.R = &r; double y[2] = {9, 9}; const double ys[2] = {1.0, 7.0};
    out[1] = !p.take(d, 0.0, 1.0, y, 2, ys) && y[1] == 9.0; }       // second component differs: refused, y untouched
  out[2] = r.bytes() >= 8 * (r.yStart.capacity() + r.yEnd.capacity()) + sizeof(rxStepSeg);   // segment storage counted
  return out;
}
