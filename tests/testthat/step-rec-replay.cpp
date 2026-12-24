// The replay of a kept record (rxStepReplay::take, header only) refuses a start state that differs in any component.
#include <Rcpp.h>
#include "../../src/rxStepRec.h"
using namespace Rcpp;
struct Dst { int s = 1, nq = 1; std::vector<double> t0, h, a, J, k; };
static const double ys0[2] = {1.0, 0.0}, ye[2] = {0.5, 0.25};
static const double ys1[2] = {0.5, 0.25}, ye1[2] = {0.2, 0.1};
// the record of one step over [0, 1]: the take and the storage checks
static void replayTakes(IntegerVector &out) {
  rxStepRec r; r.s = 1; r.nq = 1; r.ny = 2;
  r.t0 = {0.0}; r.h = {1.0}; r.a = {1.0};
  r.seg.push_back({0.0, 1.0, 0, 1});
  r.yStart.assign(ys0, ys0 + 2); r.yEnd.assign(ye, ye + 2);
  { Dst d; rxStepReplay p; p.R = &r; double y[2] = {9, 9}; const double ys[2] = {1.0, 0.0};
    out[0] = p.take(d, 0.0, 1.0, y, 2, ys) && y[1] == 0.25; }       // same state: taken
  { Dst d; rxStepReplay p; p.R = &r; double y[2] = {9, 9}; const double ys[2] = {1.0, 7.0};
    out[1] = !p.take(d, 0.0, 1.0, y, 2, ys) && y[1] == 9.0; }       // second component differs: refused, y untouched
  out[2] = r.bytes() >= 8 * (r.yStart.capacity() + r.yEnd.capacity()) + sizeof(rxStepSeg);   // segment storage counted
}
// the record above with a second step and segment [1, 2]
static void two(rxStepRec &q) {
  q.s = 1; q.nq = 1; q.ny = 2; q.t0 = {0.0, 1.0}; q.h = {1.0, 1.0}; q.a = {1.0, 0.5};
  q.seg.push_back({0.0, 1.0, 0, 1}); q.seg.push_back({1.0, 2.0, 1, 2});
  q.yStart.assign(ys0, ys0 + 2); q.yStart.insert(q.yStart.end(), ys1, ys1 + 2);
  q.yEnd.assign(ye, ye + 2); q.yEnd.insert(q.yEnd.end(), ye1, ye1 + 2);
}
// refusals: records with a missing segment, or short or miscounted storage
static void replayRefusals(IntegerVector &out) {
  // a segment that does not match is skipped and the replay goes on from a later one that does
  { rxStepRec r2; two(r2); Dst d; rxStepReplay p; p.R = &r2; double y[2] = {9, 9};
    bool miss = !p.take(d, 0.5, 1.0, y, 2, ys0);                    // no such segment: a miss
    out[3] = miss && p.take(d, 1.0, 2.0, y, 2, ys1) && y[0] == 0.2 && d.h.size() == 1 && d.a[0] == 0.5 &&
      !p.complete(); }
  // a record with a Jacobian shorter than one block per step is refused, not read past its end
  { rxStepRec r3; two(r3); r3.J = {1.0};   // two steps would need 2 nq^2 = 2 values
    Dst d; rxStepReplay p; p.R = &r3; double y[2] = {9, 9};
    out[4] = p.take(d, 0.0, 1.0, y, 2, ys0) && !p.take(d, 1.0, 2.0, y, 2, ys1) && p.failed; }
  // a record with fewer start states than segments is refused before any start state is compared
  { rxStepRec r4; two(r4); r4.yStart.resize(2);
    Dst d; rxStepReplay p; p.R = &r4; double y[2] = {9, 9};
    out[5] = !p.take(d, 0.0, 1.0, y, 2, ys0) && p.failed && y[0] == 9.0; }
  // stage vectors two blocks wide per step (kc = 2 n s nq) are refused, not sliced at one block per step
  { rxStepRec r5; two(r5); r5.k = {1.0, 2.0, 3.0, 4.0}; r5.kc = 4;
    Dst d; rxStepReplay p; p.R = &r5; double y[2] = {9, 9};
    out[6] = !p.take(d, 0.0, 1.0, y, 2, ys0) && p.failed; }
  // a Jacobian count other than one nq^2 block per accepted step (jc) is refused
  { rxStepRec r6; two(r6); r6.J = {1.0, 2.0, 3.0}; r6.jc = 3;
    Dst d; rxStepReplay p; p.R = &r6; double y[2] = {9, 9};
    out[7] = !p.take(d, 0.0, 1.0, y, 2, ys0) && p.failed; }
}
static void replayKey(IntegerVector &out) {
  // the key: the method, every value and the length must match; a record without one matches nothing
  { rxStepRec r7; const double k1[2] = {1.0, 2.0}, k2[2] = {1.0, 2.5};
    bool none = !r7.keyIs(0, k1, 0);
    r7.method = 213; r7.key.assign(k1, k1 + 2);
    bool ok = none && r7.keyIs(213, k1, 2) && !r7.keyIs(236, k1, 2) && !r7.keyIs(213, k2, 2) && !r7.keyIs(213, k1, 1);
    r7.clear();
    out[8] = ok && !r7.keyIs(213, k1, 2); }
}
// [[Rcpp::export]]
IntegerVector stepRecReplayDrive() {
  IntegerVector out(9);
  replayTakes(out);
  replayRefusals(out);
  replayKey(out);
  return out;
}
