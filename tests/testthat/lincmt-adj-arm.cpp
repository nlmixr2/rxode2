// Arms the hook of the linCmt() costate sweep (rxode2LinCmtAdj.h) through the pointer table, as nlmixr2est does.
#include <Rcpp.h>
#include <rxode2ptr.h>
extern "C" {
iniRxode2ptr
}
typedef const void *(*rows_f)(rx_solving_options_ind *, int *);
static rows_f tapeRows = NULL;
static std::vector<int> calls, rows;
static std::vector<double> recs;  // of subject 0, per dosing record: time, f(), record of the start, its time
// only the number of tape rows is read: their layout is rxode2lincmt's own
static int cb(rx_solving_options_ind *ind, int id, void *ctx) {
  int n = 0;
  tapeRows(ind, &n);
  calls[(size_t)id]++;
  rows[(size_t)id] = ctx == &calls ? n : -1;
  if (id != 0) return 0;
  for (int at = 0; at < getIndNallTimes(ind); ++at) {
    const int raw = getIndIx(ind, at);
    if (getIndEvid(ind, raw) < 100) continue;
    double f = NA_REAL;
    const int on = rxode2LinCmtDoseRec(ind, at, &f);
    recs.insert(recs.end(), {getTime(raw, ind), f, (double)on, on < 0 ? NA_REAL : getTime(on, ind)});
  }
  return 0;
}
// [[Rcpp::export]]
void adjArm(SEXP ptrs, int nsub, bool thread = false) {
  iniRxodePtrs0(ptrs);
  tapeRows = (rows_f) R_GetCCallable("rxode2lincmt", "linCmtAdjTapeRows");
  calls.assign((size_t)nsub, 0);
  rows.assign((size_t)nsub, 0);
  recs.clear();
  (thread ? rxode2LinCmtAdjArmThread : rxode2LinCmtAdjArm)(cb, &calls);
}
// [[Rcpp::export]]
Rcpp::List adjDisarm() {
  rxode2LinCmtAdjArm(NULL, NULL);
  rxode2LinCmtAdjArmThread(NULL, NULL);
  Rcpp::NumericMatrix r(4, (int)(recs.size() / 4), recs.begin());
  Rcpp::rownames(r) = Rcpp::CharacterVector::create("time", "f", "on", "start");
  return Rcpp::List::create(Rcpp::_["calls"] = calls, Rcpp::_["rows"] = rows, Rcpp::_["recs"] = Rcpp::transpose(r));
}
