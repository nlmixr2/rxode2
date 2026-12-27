#define USE_FC_LEN_T
#define STRICT_R_HEADERS
// Truncated draws of a model, by the samplers of rxRmvn() and rxRmvt().
// rxTnorm(), rxTt() and rxTcauchy() are independent draws.  rxTnormAr() and
// rxTtAr() are one draw per subject from a multivariate normal or t truncated to each record's bounds, with
//   e[i] = phi[i]*e[i-1] + sd[i]*sqrt(1 - phi[i]^2)*z[i],  x[i] = mean[i] + e[i]
// so a record with phi = 0 starts a block that is drawn apart from the rest.
#include <atomic>
#include <RcppArmadillo.h>
#include <threefry.h>
#include "rxomp.h"
#include "rxTmvState.h"
#include "rxTmv.h"
#include "../inst/include/rxTls.h"

extern "C" rx_solving_options op_global;
extern std::vector<sitmo::threefry> _eng;
extern "C" rx_solving_options_ind *rxCurThreadInd(void);
extern "C" int rxTapeHas(rx_solving_options_ind *ind);
extern "C" double rxTapeDrawFn(rx_solving_options_ind *ind, double (*f)(void *), void *data);

// Longest block drawn jointly: the cost grows with its cube
#define RXTMV_MAX_JOINT 500

RX_TLS_OBJ(static, rxTmvState, _tmv);

// Blocks not drawn jointly since rxTmvFallbacks() last cleared it
static std::atomic<int> _tmvFallback(0);

static inline sitmo::threefry &rxTmvEng(void) {
  return _eng[rx_get_thread(op_global.cores)];
}

static void rxTmvBlock(rxTmvState &s, std::vector<size_t> &ix, sitmo::threefry &eng) {
  if (ix.empty()) return;
  bool ok = false;
  std::vector<arma::uword> keep = rxTmvDrawn(s.rec, ix);
  if (keep.size() > 1) {
    try {
      ok = keep.size() <= RXTMV_MAX_JOINT && rxTmvJoint(s.rec, ix, keep, s.val, eng);
    } catch (...) {
      ok = false;
    }
    if (!ok) _tmvFallback++;
  }
  if (!ok) rxTmvSeq(s.rec, ix, s.val, eng);
  ix.clear();
}

extern "C" int rxTmvFallbacks(void) {
  return _tmvFallback.exchange(0);
}

extern "C" void rxTmvStart(void) {
  _tmv.mode = RXTMV_NONE;
  _tmv.need = false;
  _tmv.prev.id = -1;
}

extern "C" int rxTmvNeedCollect(void) {
  return _tmv.need;
}

extern "C" void rxTmvCollect(void) {
  _tmv.mode = RXTMV_COLLECT;
  _tmv.need = false;
  _tmv.rec.clear();
}

// Draws the records of one rxTnormAr() or rxTtAr() call, block by block
static void rxTmvDrawSite(rxTmvState &s, int site, sitmo::threefry &eng) {
  std::vector<size_t> ix;
  rxTmvLast last;
  for (size_t i = 0; i < s.rec.size(); ++i) {
    rxTmvRec &r = s.rec[i];
    if (r.site != site) continue;
    bool ok = rxTmvCheck(r);
    if (!ok || r.phi == 0.0) rxTmvBlock(s, ix, eng);
    if (!ok) continue;
    last.has = !ix.empty();
    rxTmvLink(r, last);
    rxMemTag(jointDraw, ix.push_back(i));
  }
  rxTmvBlock(s, ix, eng);
}

extern "C" void rxTmvDraw(void) {
  rxTmvState &s = _tmv;
  int nSite = 0;
  for (const rxTmvRec &r : s.rec) nSite = std::max(nSite, r.site + 1);
  rxMemAssign(jointDraw, s.val, s.rec.size(), NA_REAL);
  rxMemAssign(jointDraw, s.next, nSite, 0);
  rxMemAssign(jointDraw, s.seq, nSite, 0);
  s.prev.id = -1;
  for (int site = 0; site < nSite; ++site) rxTmvDrawSite(s, site, rxTmvEng());
  s.mode = RXTMV_DRAW;
}

// Estimated bytes per thread of a subject's records and the covariance, its
// factor and the Newton system of their joint draw
extern "C" double rxTmvBytes(double maxRec, int cores) {
  double d = std::min(maxRec, (double)RXTMV_MAX_JOINT);
  return cores*(maxRec*(sizeof(rxTmvRec) + sizeof(double) + sizeof(size_t)) +
                16.0*d*d*sizeof(double));
}

static double rxTmvDrawRec(void *data) {
  rxTmvRec *r = (rxTmvRec*)data;
  return rxTmvOne(*r, r->last, rxTmvEng());
}

// A draw made while solving, when the later records are not known yet: given
// the records before it
static double rxTmvDrawPrev(rxTmvState &s, rx_solving_options_ind *ind, rxTmvRec &r) {
  rxTmvLast &last = rxTmvPrevLast(s.prev, ind, r.site);
  if (!rxTmvCheck(r)) {
    last = rxTmvLast();
    return NA_REAL;
  }
  rxTmvLink(r, last);
  r.last = last;
  double x = rxTapeDrawFn(ind, rxTmvDrawRec, &r);
  rxTmvNext(r, x, last);
  return x;
}

// The joint draw of this record.  When its arguments are not the ones collected
// (they depend on another joint draw), the site is drawn record by record
static double rxTmvReplay(rxTmvState &s, rx_solving_options_ind *ind, rxTmvRec &r) {
  if (r.site >= (int)s.next.size()) {
    rxMemResize(jointDraw, s.next, r.site + 1, s.rec.size());
    rxMemResize(jointDraw, s.seq, r.site + 1, 0);
  }
  size_t &i = s.next[r.site];
  while (i < s.rec.size() && (s.rec[i].site != r.site || s.rec[i].idx < r.idx)) i++;
  rxTmvLast &last = rxTmvPrevLast(s.prev, ind, r.site);
  if (!rxTmvCheck(r)) {
    last = rxTmvLast();
    return NA_REAL;
  }
  rxTmvLink(r, last);
  double x;
  if (!s.seq[r.site] && i < s.rec.size() && s.rec[i].idx == r.idx && rxTmvSame(s.rec[i], r)) {
    x = s.val[i++];
  } else {
    if (!s.seq[r.site]) _tmvFallback++;
    s.seq[r.site] = 1;
    x = rxTmvOne(r, last, rxTmvEng());
  }
  rxTmvNext(r, x, last);
  return x;
}

// site < 0 is an independent draw, else the number of a rxTnormAr() or rxTtAr() call
extern "C" double _rxTmv(int site, double df, double mean, double sd,
                         double lower, double upper, double phi) {
  rx_solving_options_ind *ind = rxCurThreadInd();
  if (!ind->inLhs && ind->drawKey == 0) return 0.0; // as other draws in d/dt()
  rxTmvState &s = _tmv;
  rxTmvRec r = {site, df, mean, sd, lower, upper, phi, rxTmvLast(), ind->idx};
  if (site < 0) return rxTmvCheck(r) ? rxTapeDrawFn(ind, rxTmvDrawRec, &r) : NA_REAL;
  if (ind->inLhs && s.mode == RXTMV_COLLECT) {
    rxMemTag(jointDraw, s.rec.push_back(r));
    return mean;
  }
  if (ind->inLhs && s.mode == RXTMV_DRAW) return rxTmvReplay(s, ind, r);
  if (ind->inLhs && !rxTapeHas(ind)) {
    s.need = true;
    return mean;
  }
  return rxTmvDrawPrev(s, ind, r);
}

// The subject's draw `id`, made when it is initialized and kept for its records
extern "C" double _riTmv(int id, double df, double mean, double sd,
                         double lower, double upper) {
  rx_solving_options_ind *ind = rxCurThreadInd();
  if (ind->isIni == 1) {
    rxTmvRec r = {-1, df, mean, sd, lower, upper, 0.0, rxTmvLast(), ind->idx};
    ind->simIni[id] = rxTmvCheck(r) ? rxTmvDrawRec(&r) : NA_REAL;
  }
  return ind->simIni[id];
}
