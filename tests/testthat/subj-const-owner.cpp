// Adversarial test of the subject-level value cache: two models with the same
// parameters run alternately on ONE individual and ONE attached block.
#include <Rcpp.h>
#include <rxode2.h>
using namespace Rcpp;
typedef rx_solve *(*getRxSolve_f)(void);
typedef rx_solving_options_ind *(*getInd_f)(rx_solve *, int);
typedef void *(*enable_f)(SEXP);
typedef void (*setcache_f)(rx_solving_options_ind *, double *, int, int *);
typedef void (*clear_f)(rx_solving_options_ind *);
typedef int (*iniE_f)(int, int, rx_solving_options_ind *, rx_solving_options *, rx_solve *, t_update_inis);
static void *ptrOf(List p, const char *nm) {
  CharacterVector n = p.names();
  for (int i = 0; i < n.size(); ++i) if (std::string(n[i]) == nm) return (void *)R_ExternalPtrAddrFn(p[i]);
  stop("no pointer %s", nm);
}
struct M { t_dydt dydt; t_calc_lhs lhs; t_set_solve ss; };
static M getM(CharacterVector tr) {
  const char *lib = CHAR(STRING_ELT(tr, 0));
  M m;
  m.dydt = (t_dydt)R_GetCCallable(lib, CHAR(STRING_ELT(tr, 3)));
  m.lhs = (t_calc_lhs)R_GetCCallable(lib, CHAR(STRING_ELT(tr, 5)));
  m.ss = (t_set_solve)R_GetCCallable(lib, CHAR(STRING_ELT(tr, 11)));
  return m;
}
// ops: 2*model + kind (0 = dydt, 1 = calc_lhs); attach: 1 = the block is
// attached like nlmixr2est's pool (rxSetIndCache), 0 = rxode2's thread slice.
// pars: the individual's parameters (par_ptr order)
// [[Rcpp::export]]
NumericMatrix advRun(List p, CharacterVector trA, CharacterVector trB, int nBlock,
                     IntegerVector ops, NumericVector pars, int attach, double x0) {
  getRxSolve_f getRx = (getRxSolve_f)ptrOf(p, "rxode2getRxSolve_");
  getInd_f getInd = (getInd_f)ptrOf(p, "getSolvingOptionsInd");
  enable_f en = (enable_f)ptrOf(p, "rxode2rxSubjConstEnable");
  setcache_f setc = (setcache_f)ptrOf(p, "rxode2rxSetIndCache");
  clear_f clr = (clear_f)ptrOf(p, "rxode2rxSubjConstClear");
  rx_solve *rx = getRx();
  rx_solving_options_ind *ind = &(rx->subjects[0]); (void)getInd;
  M mod[2] = {getM(trA), getM(trB)};
  SEXP trs[2] = {trA, trB};
  for (int k = 0; k < 2; ++k) {
    mod[k].ss(rx);
    void *f = en(trs[k]);
    (void)f;
  }
  std::vector<double> D((size_t)nBlock, 0.0);
  std::vector<int> I(16, 0);
  if (attach) setc(ind, D.data(), nBlock, I.data());
  {
    // a solve of the individual as model A: the pointers are set and the epoch moves on
    const char *lib = CHAR(STRING_ELT(trA, 0));
    typedef void (*ind_solve_f)(rx_solve *, unsigned int, t_dydt_liblsoda, t_dydt_lsoda_dum, t_jdum_lsoda, t_dydt, t_update_inis, int);
    ind_solve_f isv = (ind_solve_f)ptrOf(p, "rxode2indSolve");
    mod[0].ss(rx);
    isv(rx, 0, (t_dydt_liblsoda)R_GetCCallable(lib, CHAR(STRING_ELT(trA, 13))),
        (t_dydt_lsoda_dum)R_GetCCallable(lib, CHAR(STRING_ELT(trA, 9))),
        (t_jdum_lsoda)R_GetCCallable(lib, CHAR(STRING_ELT(trA, 10))), mod[0].dydt,
        (t_update_inis)R_GetCCallable(lib, CHAR(STRING_ELT(trA, 8))), 2);
  }
  for (int i = 0; i < (int)pars.size(); ++i) ind->par_ptr[i] = pars[i];
  NumericMatrix out(ops.size(), 4);
  int neq[2] = {1, 0};
  double y[4] = {x0, 0, 0, 0}, yd[4];
  double lhs[16];
  for (int i = 0; i < ops.size(); ++i) {
    int k = ops[i] / 2, kind = ops[i] % 2;
    mod[k].ss(rx);
    yd[0] = lhs[0] = lhs[1] = lhs[2] = NA_REAL;
    if (kind == 0) mod[k].dydt(neq, 1.0, y, yd);
    else mod[k].lhs(0, 1.0, y, lhs);
    out(i, 0) = yd[0]; out(i, 1) = lhs[0]; out(i, 2) = lhs[1]; out(i, 3) = lhs[2];
  }
  // D and I are freed on return: detach them
  if (attach) setc(ind, NULL, 0, NULL);
  return out;
}
