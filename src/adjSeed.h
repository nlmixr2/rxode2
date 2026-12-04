// Seeded adjoint core shared by every engine that reverses a subject's forward solve
// (included once, by src/rk4s.cpp).  After a subject's forward solve a callback returns
// one covector per observation over the base states; an engine then writes
// sum_o cover_o . dY(t_o)/dp for that subject.  This file holds what no engine
// transposes: the callback registry, the per-thread state, refusal.
//
// The setting is per-solve adjoint state: one process-global copy, and a copy per
// thread slot for a thread between rxode2AdjTlsBegin() and rxode2AdjTlsEnd().
struct rk4sAdjSt {
  rxAdjSeedFn_t seedFn = NULL; void *seedCtx = NULL; double *seedOut = NULL; int *seedOk = NULL;
  bool on = false;      // slot copy in use
  bool layOn = false;   // slot copy only: lay replaces the op's layout for the subject solve
  int lay[RXADJ_LAY_N] = {0};
};
// Slots are indexed by the thread's rxode2 id (setRxThreadId(), else the OpenMP
// thread number) and hold heap copies, so there is no thread-local storage.  A slot
// is written only by its own thread; rxode2AdjTlsFreeAll() frees them at unload.
#define RXADJ_SLOTS 1024
static rk4sAdjSt _rxAdjG;
static rk4sAdjSt *_rxAdjSlot[RXADJ_SLOTS] = {NULL};
static inline int rk4sAdjTid() {
#ifdef _OPENMP
  int t = getRxThreadId();
  return t >= 0 ? t : omp_get_thread_num();
#else
  return 0;
#endif
}
// this thread's slot copy, NULL when it has none in use
static inline rk4sAdjSt *rk4sAdjMine() {
  const int t = rk4sAdjTid();
  if (t < 0 || t >= RXADJ_SLOTS) return NULL;
  rk4sAdjSt *s = _rxAdjSlot[t];
  return (s != NULL && s->on) ? s : NULL;
}
static inline rk4sAdjSt &rk4sAdj() { rk4sAdjSt *s = rk4sAdjMine(); return s != NULL ? *s : _rxAdjG; }

// Seeded scalar adjoint (rxode2AdjSeedSet, rxode2.h): after a subject's forward solve
// the callback returns one covector per observation (evid 0) over the base states; the
// engine writes sum_o cover_o . dY(t_o)/dp to out[cSub*np] and sets ok[cSub] = 1.
extern "C" void rxode2AdjSeedSet(rxAdjSeedFn_t fn, void *ctx, double *out, int *ok) {
  rk4sAdjSt &A = rk4sAdj();
  A.seedFn = fn; A.seedCtx = ctx; A.seedOut = out; A.seedOk = ok;
}
static inline bool rk4sSeedActive() {
  const rk4sAdjSt &A = rk4sAdj();
  return A.seedFn != NULL && A.seedOut != NULL;
}

// Per-thread adjoint state: from rxode2AdjTlsBegin() to rxode2AdjTlsEnd() the
// setters and the solves on the calling thread use its own copy (inherit != 0:
// starting from the global one, else empty), so a caller's team can run seeded
// subject solves (ind_solve on each thread) with different callbacks and layouts.
// Returns 0 (the thread keeps the global state) when its id is past the slots.
extern "C" int rxode2AdjTlsBegin(int inherit) {
  const int t = rk4sAdjTid();
  if (t < 0 || t >= RXADJ_SLOTS) return 0;
  rk4sAdjSt *s = _rxAdjSlot[t];
  if (s == NULL) s = _rxAdjSlot[t] = rxMemTag(adjointSweep, new rk4sAdjSt());
  if (inherit) *s = _rxAdjG; else *s = rk4sAdjSt();
  s->layOn = false;
  s->on = true;
  return 1;
}
extern "C" void rxode2AdjTlsEnd(void) {
  const int t = rk4sAdjTid();
  if (t < 0 || t >= RXADJ_SLOTS || _rxAdjSlot[t] == NULL) return;
  *_rxAdjSlot[t] = rk4sAdjSt();   // drop callbacks and buffers (on = false)
}
// R_unload_rxode2 (no solve runs then): free the slot copies
extern "C" void rxode2AdjTlsFreeAll(void) {
  for (int t = 0; t < RXADJ_SLOTS; ++t) {
    delete _rxAdjSlot[t];
    _rxAdjSlot[t] = NULL;
  }
}
extern "C" void rxAdjLayGet(const rx_solving_options *op, int *lay);
extern "C" void rxAdjLaySet(rx_solving_options *op, const int *lay);
// rxode2AdjLayoutSwap on a thread with its own state: exchange lay with the thread's
// layout (initially op's); 0 when the thread has none (the swap then goes to op)
extern "C" int rk4sAdjTlsLaySwap(const rx_solving_options *op, int *lay) {
  rk4sAdjSt *t = rk4sAdjMine();
  if (t == NULL) return 0;
  int cur[RXADJ_LAY_N];
  if (t->layOn) std::copy(t->lay, t->lay + RXADJ_LAY_N, cur); else rxAdjLayGet(op, cur);
  std::copy(lay, lay + RXADJ_LAY_N, t->lay);
  std::copy(cur, cur + RXADJ_LAY_N, lay);
  t->layOn = true;
  return 1;
}
// a thread with its own adjoint layout solves on a copy of op carrying it; the solve's
// failure flags go back to op
template <class Solve>
static inline void rk4sOnLay(rx_solving_options *op, Solve solve) {
  rk4sAdjSt *t = rk4sAdjMine();
  if (t == NULL || !t->layOn) { solve(op); return; }
  rx_solving_options o = *op;
  rxAdjLaySet(&o, t->lay);
  solve(&o);
  if (o.badSolve) {
#pragma omp atomic write
    op->badSolve = 1;
  }
  if (o.abort) {
#pragma omp atomic write
    op->abort = 1;
  }
}

// The seed callback's inputs for a subject: its observation records (evid 0; other
// isObs() records carry no data), obsI their indices, their times and solved states
static void rk4sObsData(rx_solving_options *op, rx_solving_options_ind *ind, std::vector<int> &obsI,
                        rxAdjVec &tObs, rxAdjVec &zObs) {
  for (int i = 0; i < ind->n_all_times; ++i) if (getEvid(ind, ind->ix[i]) == 0) obsI.push_back(i);
  const int nObs = (int)obsI.size(), neq = rxEffNeq(ind, op);
  rxAdjAssign(tObs, (size_t)nObs, 0.0);
  rxAdjAssign(zObs, (size_t)nObs * neq, 0.0);
  for (int o = 0; o < nObs; ++o) {
    tObs[o] = getTime(ind->ix[obsI[o]], ind);
    const double *z = getSolve(obsI[o]);
    for (int q = 0; q < neq; ++q) zObs[(size_t)o * neq + q] = z[q];
  }
}
// The scalar callback's covectors (nObs x nBase) for the observation records obsI;
// false when the callback refuses the subject
static bool rk4sSeedCover(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase,
                          std::vector<int> &obsI, rxAdjVec &cover) {
  rxAdjVec tObs, zObs;
  rk4sObsData(op, ind, obsI, tObs, zObs);
  const int nObs = (int)obsI.size(), neq = rxEffNeq(ind, op);
  rxAdjAssign(cover, (size_t)nObs * nBase, 0.0);
  const rk4sAdjSt &A = rk4sAdj();
  return A.seedFn(cSub, nObs, tObs.data(), zObs.data(), neq, cover.data(), nBase, A.seedCtx) == 0;
}

// NaN rx__sens_* slots (unseeded, when the row has them)
static void rk4sNanSlots(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np, int sensOff) {
  if (rk4sSeedActive() || sensOff < 0 || sensOff + nBase * np > rxEffNeq(ind, op)) return;
  for (int i = 0; i < ind->n_all_times; ++i) {
    if (!isObs(getEvid(ind, ind->ix[i]))) continue;
    double *out = getSolve(i);
    for (int q = 0; q < nBase * np; ++q) out[sensOff + q] = R_NaN;
  }
}
// Refuse the subject's adjoint: a seeded ok stays 0 (no callback), the slots are NaN
static void rk4sRefuse(rx_solving_options *op, rx_solving_options_ind *ind, int nBase, int np,
                       int sensOff, const char *why) {
  rxSolveWarnPush(ind->id, "adjoint sensitivities declined: %s", why);
  rk4sNanSlots(op, ind, nBase, np, sensOff);
}

// ---- R-callable hooks (src/init.c; .rxAdjointSeeded() and the tests) ----
// Fixed covers (.rxAdjointSeeded): subject cSub's nObs x nBase rows (row-major) from
// off[cSub].  The covers and results are R vectors kept alive (R_PreserveObject)
// between the set and the get.
static SEXP _rxAdjSeedFixedKeep = NULL;   // list(cover, off, grad, ok, nObs)
static const double *_rxAdjSeedFixedCover = NULL;
static const int *_rxAdjSeedFixedOff = NULL;
static int *_rxAdjSeedFixedNobs = NULL;
static int _rxAdjSeedFixedNsub = 0, _rxAdjSeedFixedNp = 0;
static R_xlen_t _rxAdjSeedFixedLen = 0;
static int rxAdjSeedFixedFn(int cSub, int nObs, const double *tObs, const double *zObs,
                            int neq, double *cover, int nBase, void *ctx) {
  (void)tObs; (void)zObs; (void)neq; (void)ctx;
  // an engine writes out[cSub*np..] with its own np: refuse a subject or np the buffers
  // were not sized for, and a cover block of the wrong size
  if (cSub < 0 || cSub >= _rxAdjSeedFixedNsub) return 1;
  // op_global, not getRxSolve_(), which writes rx_global from the solver threads
  if (op_global.adjNp != _rxAdjSeedFixedNp) return 1;
  _rxAdjSeedFixedNobs[cSub] = nObs;
  const R_xlen_t off = _rxAdjSeedFixedOff[cSub], n = (R_xlen_t)nObs * nBase;
  const R_xlen_t end = cSub + 1 < _rxAdjSeedFixedNsub ? (R_xlen_t)_rxAdjSeedFixedOff[cSub + 1] : _rxAdjSeedFixedLen;
  if (end - off != n || off < 0 || end > _rxAdjSeedFixedLen) return 1;
  std::copy(_rxAdjSeedFixedCover + off, _rxAdjSeedFixedCover + end, cover);
  return 0;
}
static void rxAdjSeedFixedClear(void) {
  rxode2AdjSeedSet(NULL, NULL, NULL, NULL);
  if (_rxAdjSeedFixedKeep != NULL) R_ReleaseObject(_rxAdjSeedFixedKeep);
  _rxAdjSeedFixedKeep = NULL;
  _rxAdjSeedFixedCover = NULL; _rxAdjSeedFixedOff = NULL; _rxAdjSeedFixedNobs = NULL;
  _rxAdjSeedFixedNsub = 0; _rxAdjSeedFixedNp = 0; _rxAdjSeedFixedLen = 0;
}
// coverS: the covers of all subjects (double); offS: each subject's first element
// (integer, 0-based); npS: the expansion's sensitivity parameters
extern "C" SEXP _rxode2_rxAdjSeedFixedSet(SEXP coverS, SEXP offS, SEXP npS) {
  if (TYPEOF(coverS) != REALSXP || TYPEOF(offS) != INTSXP) {
    Rf_error("the seeded adjoint covers need double values and integer offsets");
  }
  rxAdjSeedFixedClear();
  rxProtect rx_protect;
  const int nsub = Rf_length(offS), np = Rf_asInteger(npS);
  SEXP grad = rx_protect.protect(Rf_allocMatrix(REALSXP, np, nsub));
  SEXP ok = rx_protect.protect(Rf_allocVector(INTSXP, nsub));
  SEXP nObs = rx_protect.protect(Rf_allocVector(INTSXP, nsub));
  std::fill(REAL(grad), REAL(grad) + (R_xlen_t)np * nsub, 0.0);
  std::fill(INTEGER(ok), INTEGER(ok) + nsub, 0);
  std::fill(INTEGER(nObs), INTEGER(nObs) + nsub, -1);
  SEXP keep = rx_protect.protect(Rf_allocVector(VECSXP, 5));
  SET_VECTOR_ELT(keep, 0, coverS);
  SET_VECTOR_ELT(keep, 1, offS);
  SET_VECTOR_ELT(keep, 2, grad);
  SET_VECTOR_ELT(keep, 3, ok);
  SET_VECTOR_ELT(keep, 4, nObs);
  R_PreserveObject(keep);
  _rxAdjSeedFixedKeep = keep;
  _rxAdjSeedFixedCover = REAL(coverS);
  _rxAdjSeedFixedOff = INTEGER(offS);
  _rxAdjSeedFixedNobs = INTEGER(nObs);
  _rxAdjSeedFixedNsub = nsub;
  _rxAdjSeedFixedNp = np;
  _rxAdjSeedFixedLen = Rf_xlength(coverS);
  rxode2AdjSeedSet(rxAdjSeedFixedFn, NULL, REAL(grad), INTEGER(ok));
  return R_NilValue;
}
// list(grad = np x nsub, ok, nObs = the observations the engine saw); turns the
// mode off
extern "C" SEXP _rxode2_rxAdjSeedFixedGet(void) {
  rxProtect rx_protect;
  SEXP keep = _rxAdjSeedFixedKeep;
  if (keep == NULL) {
    rxode2AdjSeedSet(NULL, NULL, NULL, NULL);
    return R_NilValue;
  }
  SEXP ret = rx_protect.protect(Rf_allocVector(VECSXP, 3));
  SEXP nm = rx_protect.protect(Rf_allocVector(STRSXP, 3));
  SET_VECTOR_ELT(ret, 0, VECTOR_ELT(keep, 2));
  SET_VECTOR_ELT(ret, 1, VECTOR_ELT(keep, 3));
  SET_VECTOR_ELT(ret, 2, VECTOR_ELT(keep, 4));
  SET_STRING_ELT(nm, 0, Rf_mkChar("grad"));
  SET_STRING_ELT(nm, 1, Rf_mkChar("ok"));
  SET_STRING_ELT(nm, 2, Rf_mkChar("nObs"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  rxAdjSeedFixedClear();
  return ret;
}

// R helpers of the test hooks: a named list, an element of a list by name
static SEXP rk4sNamedList(rxProtect &pr, int n, const char **nm, const SEXP *x) {
  SEXP r = pr.protect(Rf_allocVector(VECSXP, n)), s = pr.protect(Rf_allocVector(STRSXP, n));
  for (int i = 0; i < n; ++i) { SET_VECTOR_ELT(r, i, x[i]); SET_STRING_ELT(s, i, Rf_mkChar(nm[i])); }
  Rf_setAttrib(r, R_NamesSymbol, s);
  return r;
}
static SEXP rk4sTlsEl(SEXP l, const char *nm) {
  SEXP n = Rf_getAttrib(l, R_NamesSymbol);
  for (int i = 0; i < Rf_length(l); ++i) if (!strcmp(CHAR(STRING_ELT(n, i)), nm)) return VECTOR_ELT(l, i);
  return R_NilValue;
}

// ---- test engine ----
// Not an adjoint: a stand-in for an engine that exercises the registry, the covers and
// the per-thread state without any step transpose.  For subject cSub it asks the seed
// callback for the covers and writes out[cSub*np + p] = (p + 1) sum_o cover_o . z_o,
// z_o the solved base states at observation o, then sets ok[cSub] = 1, as an engine does.
static void rk4sProbeEngine(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np) {
  if (!rk4sSeedActive() || nBase <= 0 || np <= 0) return;
  std::vector<int> obsI;
  rxAdjVec cover;
  if (!rk4sSeedCover(op, ind, cSub, nBase, obsI, cover)) return;
  double s = 0.0;
  for (size_t o = 0; o < obsI.size(); ++o) {
    const double *z = getSolve(obsI[o]);
    for (int j = 0; j < nBase; ++j) s += cover[o * nBase + j] * z[j];
  }
  const rk4sAdjSt &A = rk4sAdj();
  for (int p = 0; p < np; ++p) A.seedOut[(size_t)cSub * np + p] = (p + 1) * s;
  if (A.seedOk != NULL) A.seedOk[cSub] = 1;
}
// Serial: the probe engine on every subject of the set-up solve, solved plain, on the
// global seed setting (rxAdjSeedFixedSet then rxAdjSeedFixedGet around it).  layS: NULL
// or a layout (RXADJ_LAY_N ints) the engine sees, swapped into the options around it.
extern "C" SEXP _rxode2_rxAdjProbe(SEXP layS) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL || rxSolveIsSetup() == 0) Rf_error("no set-up solve");
  rx_solving_options *op = rx->op;
  const int nsolve = (int)(rx->nsim * rx->nsub);
  const bool lOn = !Rf_isNull(layS) && Rf_length(layS) == RXADJ_LAY_N;
  assignFuns();
  for (int i = 0; i < nsolve; ++i) {
    const int id = rxDriveTeamId(rx, i);
    ind_solve(rx, (unsigned int)id, dydt_liblsoda, dydt_lsoda_dum, jdum_lsoda, dydt, update_inis, global_jt);
    int lay[RXADJ_LAY_N];
    if (lOn) { std::copy(INTEGER(layS), INTEGER(layS) + RXADJ_LAY_N, lay); rxode2AdjLayoutSwap(op, lay); }
    rk4sProbeEngine(op, &(rx->subjects[id]), id, op->adjNbase, op->adjNp);
    if (lOn) rxode2AdjLayoutSwap(op, lay);
  }
  return R_NilValue;
}

// Per-thread probe (rxode2AdjTlsBegin / rxode2AdjTlsEnd).  specs[[id + 1]]:
// list(cover = one subject's covers, row-major nObs x nBase, np, lay = NULL or the
// RXADJ_LAY_N layout of that thread).  Each subject is solved plain on a team thread
// that gives itself its own seed callback and layout, as an estimation package's
// inner problems do (setRxThreadId, ind_solve per subject); the probe engine runs on
// the thread's layout.  Returns per subject list(grad (np), ok, nObs, tid, lay: the
// layout the engine saw).
struct rk4sTlsSub {
  std::vector<double> cov, grad;
  int np = 0, nBase = 0, ok = 0, nObs = -1, id = 0, tid = 0, seen[RXADJ_LAY_N] = {0};
  bool layOn = false;
  int lay[RXADJ_LAY_N] = {0};
};
static int rk4sTlsCb(int cSub, int nObs, const double *tObs, const double *zObs, int neq,
                     double *cover, int nBase, void *ctx) {
  (void)tObs; (void)zObs; (void)neq;
  rk4sTlsSub &S = *(rk4sTlsSub *)ctx;
  if (cSub != S.id || nBase != S.nBase || S.cov.size() != (size_t)nObs * nBase) return 1;
  S.nObs = nObs;
  std::copy(S.cov.begin(), S.cov.end(), cover);
  return 0;
}
// Reads one subject's spec (cover, np, optional lay) for _rxode2_rxAdjTlsDrive
static void rk4sTlsReadSpec(SEXP e, int i, int nsolve, rk4sTlsSub &s) {
  SEXP v;
  s.id = i;
  v = rk4sTlsEl(e, "cover"); rxMemAssign(adjointSweep, s.cov, REAL(v), REAL(v) + Rf_length(v));
  s.np = Rf_asInteger(rk4sTlsEl(e, "np"));
  v = rk4sTlsEl(e, "lay");
  if (!Rf_isNull(v)) {
    if (Rf_length(v) != RXADJ_LAY_N) Rf_error("lay length");
    s.layOn = true; std::copy(INTEGER(v), INTEGER(v) + RXADJ_LAY_N, s.lay);
    s.nBase = s.lay[1];
  }
  rxMemAssign(adjointSweep, s.grad, (size_t)nsolve * s.np, 0.0);
}
// Thread count for _rxode2_rxAdjTlsDrive: at least 1, at most op->cores
static int rk4sTlsThreads(SEXP nThreadsS, rx_solving_options *op) {
  int nt = Rf_asInteger(nThreadsS);
  if (nt < 1) nt = 1;
  if (op->cores > 0 && nt > op->cores) nt = op->cores;
  return nt;
}
// Solves one subject of _rxode2_rxAdjTlsDrive under its own seed and layout
static void rk4sTlsSolveOne(rx_solve *rx, rx_solving_options *op, rk4sTlsSub &s, int id,
                            int inherit, int *okv) {
#ifdef _OPENMP
  s.tid = omp_get_thread_num();
#endif
  // a thread past the slots would set the global seed to this call's buffers
  if (!rxode2AdjTlsBegin(inherit)) return;
  rxode2AdjSeedSet(rk4sTlsCb, &s, s.grad.data(), okv);
  int lay[RXADJ_LAY_N];
  if (s.layOn) { std::copy(s.lay, s.lay + RXADJ_LAY_N, lay); rxode2AdjLayoutSwap(op, lay); }
  ind_solve(rx, (unsigned int)id, dydt_liblsoda, dydt_lsoda_dum, jdum_lsoda, dydt, update_inis, global_jt);
  rk4sOnLay(op, [&](rx_solving_options *o) {
    std::copy(&o->adjoint, &o->adjoint + 1, s.seen);
    s.seen[1] = o->adjNbase; s.seen[2] = o->adjNp;
    // s.grad holds np per subject: a layout with another np is not probed
    if (o->adjNp == s.np) rk4sProbeEngine(o, &(rx->subjects[id]), id, o->adjNbase, o->adjNp);
  });
  if (s.layOn) rxode2AdjLayoutSwap(op, lay);
  rxode2AdjTlsEnd();
}
// Per-subject result list of _rxode2_rxAdjTlsDrive
static SEXP rk4sTlsResult(std::vector<rk4sTlsSub> &S, const std::vector<int> &okv) {
  const int nsolve = (int)S.size();
  rxProtect pr;
  SEXP ret = pr.protect(Rf_allocVector(VECSXP, nsolve));
  for (int i = 0; i < nsolve; ++i) {
    rk4sTlsSub &s = S[i];
    SEXP x[5];
    x[0] = pr.protect(Rf_allocVector(REALSXP, s.np));
    std::copy(s.grad.begin() + (size_t)i * s.np, s.grad.begin() + (size_t)(i + 1) * s.np, REAL(x[0]));
    x[1] = pr.protect(Rf_ScalarInteger(okv[i]));
    x[2] = pr.protect(Rf_ScalarInteger(s.nObs));
    x[3] = pr.protect(Rf_ScalarInteger(s.tid));
    x[4] = pr.protect(Rf_allocVector(INTSXP, 3));
    std::copy(s.seen, s.seen + 3, INTEGER(x[4]));
    const char *nm[5] = {"grad", "ok", "nObs", "tid", "seen"};
    SET_VECTOR_ELT(ret, i, rk4sNamedList(pr, 5, nm, x));
  }
  return ret;
}
extern "C" SEXP _rxode2_rxAdjTlsDrive(SEXP specs,SEXP nThreadsS, SEXP inheritS) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL || rxSolveIsSetup() == 0) Rf_error("no set-up solve");
  rx_solving_options *op = rx->op;
  const int nsolve = (int)(rx->nsim * rx->nsub);
  if (Rf_length(specs) != nsolve) Rf_error("one spec per subject");
  const int nt = rk4sTlsThreads(nThreadsS, op), inherit = Rf_asInteger(inheritS);
  std::vector<rk4sTlsSub> S(nsolve);
  for (int i = 0; i < nsolve; ++i) rk4sTlsReadSpec(VECTOR_ELT(specs, i), i, nsolve, S[i]);
  std::vector<int> okv(nsolve, 0);
  assignFuns();
#ifdef _OPENMP
#pragma omp parallel num_threads(nt)
#endif
  {
#ifdef _OPENMP
    setRxThreadId(omp_get_thread_num());
#pragma omp for schedule(static, 1)
#endif
    for (int pos = 0; pos < nsolve; ++pos) {
      const int id = rxDriveTeamId(rx, pos);
      rk4sTlsSolveOne(rx, op, S[id], id, inherit, okv.data());
    }
#ifdef _OPENMP
    setRxThreadId(-1);
#endif
  }
  return rk4sTlsResult(S, okv);
}
// Test hook: the set-up solve's global adjoint layout (RXADJ_LAY_N ints)
extern "C" SEXP _rxode2_rxAdjOpLay(void) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->op == NULL) return R_NilValue;
  rxProtect pr;
  SEXP r = pr.protect(Rf_allocVector(INTSXP, RXADJ_LAY_N));
  rxAdjLayGet(rx->op, INTEGER(r));
  return r;
}
