// Seeded adjoint core shared by every engine that reverses a subject's forward solve
// (included once, by src/rk4s.cpp).  After a subject's forward solve a callback returns
// one covector per observation over the base states; an engine then writes
// sum_o cover_o . dY(t_o)/dp for that subject.  This file holds what no engine
// transposes: the callback registry, the per-thread state, refusal.
//
// The setting is per-solve adjoint state: one process-global copy, and a copy per
// thread slot for a thread between rxode2AdjTlsBegin() and rxode2AdjTlsEnd().
#define RXADJ_KROLES 4
// plain adjoint kernel registration (rxode2AdjVjpKernelSet, below)
struct rk4sKern {
  rxAdjKSet_t kset = NULL, pset = NULL; rxAdjKCall_t kcall = NULL, pcall = NULL;
  // optional: the calling thread's kernel context and a call on it (kcall without its
  // thread-local lookup)
  void *(*kctx)(void) = NULL; void (*kcallc)(void *c, double t, double *y, double *dy) = NULL;
  int npar = 0, nh = 0, n = 0;
  bool quadAll = true; std::vector<int> quad;   // else only these quadratures are nonzero
  int quadLo = -1, quadHi = -1;                 // quad as the range [quadLo, quadHi) (-1: not one)
  std::vector<int> hz;   // structurally zero packed H^ entries (pair kernel)
  // the model parameters it (and its pre kernel) reads (else all): rk4sCovConst looks at
  // their covariates only
  bool useOn = false; std::vector<int> use;
  // role 2 only: a compact layout, map[k] = the full companion state of kernel state k,
  // of a full companion with mapN states (a solve on another companion must not read it
  // through this map)
  std::vector<int> map; int mapN = -1;
};
// Seeded scalar adjoint (rxode2AdjSeedSet, rxode2.h): after a subject's forward
// solve the callback returns one covector per observation (evid 0) over the base
#define RXADJ_DROW 1048576
// rows RXADJ_MROW + kind RXADJ_MSTEP + c (h2Nh + 3) + m of the same table, kind 0 .. 3 = bioavailability, lag time,
// modeled rate, modeled duration of state c: the second derivatives over the h2Nh parameters of the modifier (m = 0)
// and of its derivative along parameter m - 1 (m = 1 .. h2Nh), its gradient (m = h2Nh + 1, entries (u, u)) and its
// value (m = h2Nh + 2).  h2Dep = 2: only bioavailabilities read a direction and none reads a state (a bolus's term);
// h2Dep = 3: the four kinds are there, none reads a state and the equations do not read time (moving event times,
// infusions)
#define RXADJ_MROW (RXADJ_DROW + 16)
#define RXADJ_MSTEP 262144
struct rk4sAdjSt {
  rxAdjSeedFn_t seedFn = NULL; void *seedCtx = NULL; double *seedOut = NULL; int *seedOk = NULL;
  // K-set driver (rxode2AdjSeedKSet)
  rxAdjSeedKFn_t seedKFn = NULL; void *seedKCtx = NULL; int seedKMax = 0;
  // VJP companions: full (with the second-order block), VJP-only (lean) and x-only pair
  t_dydt vjpFn = NULL, vjpFnLean = NULL, vjpFnPx = NULL;
  int vjpN = 0, vjpNLean = 0, vjpNPx = 0, pxHb = 0;
  // plain kernels by role: 0 VJP-only (lean), 1 x-only pair, 2 the full companion's output block, 3 the lean
  // companion over several costate columns (one call per stage for all of them)
  rk4sKern kern[RXADJ_KROLES];
  // pair configuration (rxode2AdjPairSet); the fixed-seed route's rows (rxAdjPairFixedSet)
  int pairNDir = 0, pairNBase = 0, pairNh = 0, pairNOut = 0, pairNRec = 0, pairNsub = 0, pairHess = 0;
  bool pairSeedCover = false;   // hess = 2: the output seeds also give their cover (the companion's output gradients)
  std::vector<int> pairTan, pairPar, pairNObs;
  // the blocks of the base states that repeat the model states' layout (rxode2AdjPairSet with hess = 3):
  // xBlk[d * pairNBase + v] = the base state that is block d's copy of base state v (-1: none); liblsodaadj
  // then sweeps adjoints of the model states alone
  std::vector<int> xBlk; int xNBlk = 0;
  std::vector<size_t> pairOff;
  std::vector<double> pairOut, pairSeed, pairPOut, pairJdot;
  // Jacobian companion (.rxAdjointJacText): registered -> liblsodaadj's small-block reversal
  t_dydt jacFn = NULL; int jacN = 0;
  std::vector<int> jacRow, jacCol;
  // its optional second block (rxode2AdjJac2Set): jacVal[k] the companion state of entry k; h2 = (row, u, r,
  // state) per nonzero second derivative of the leading h2Nb equations, h2NOut outputs and h2Nb initial values
  // over (base states, h2Nh parameters); h2Dep: a dosing modifier reads one of those parameters
  // rows RXADJ_DROW + b: entry (state, nBase + parameter) of the dose / initial-condition block b (dF, dlag, drate, dx0)
  std::vector<int> jacVal, h2;
  int h2Nb = 0, h2Nh = 0, h2NOut = 0, h2Dep = 0;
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
// engine writes sum_o cover_o . dY(t_o)/dp to out[cSub*np] and sets ok[cSub] to whether it is finite.
extern "C" void rxode2AdjSeedSet(rxAdjSeedFn_t fn, void *ctx, double *out, int *ok) {
  rk4sAdjSt &A = rk4sAdj();
  A.seedFn = fn; A.seedCtx = ctx; A.seedOut = out; A.seedOk = ok;
}
#define _rxAdjKern (rk4sAdj().kern)
// K-set driver (rxode2AdjSeedKSet, rxode2.h); when set it takes precedence over the seed
// Per-subject outcome of liblsodaadj's a-posteriori check in the current seeded solve (rxode2AdjCheckStat); only a subject
// that needs the check has an entry: 1 verified, 2 failed, 3 needs it and no check information was given, 4 raw (check = FALSE)
static std::map<int, int> _rxAdjChkStat;
static inline void rxAdjChkStatPut(int sub, int v) {
#pragma omp critical(rxAdjChkStat)
  _rxAdjChkStat[sub] = v;
}
extern "C" void rxode2AdjSeedKSet(rxAdjSeedKFn_t fn, void *ctx, int kMax) {
  rk4sAdjSt &A = rk4sAdj();
  if (fn != NULL) _rxAdjChkStat.clear();
  A.seedKFn = fn; A.seedKCtx = ctx; A.seedKMax = fn == NULL ? 0 : (kMax < 1 ? 1 : kMax);
}
static inline bool rk4sSeedActive() {
  const rk4sAdjSt &A = rk4sAdj();
  return A.seedKFn != NULL || (A.seedFn != NULL && A.seedOut != NULL);
}

// Test hook: is a seed callback registered (process-global state, or this thread's own)?
extern "C" SEXP _rxode2_rxAdjSeedRegistered(void) { return Rf_ScalarLogical(rk4sSeedActive()); }

// VJP companion (.rxAdjointVjpModel): its dydt at (Y, v, 0) gives (J^T v, F_p^T v)
static std::atomic<long> _rxAdjVjpUsed(0);   // subjects reversed through the companion
extern "C" int rxDydtForceN(void);
extern "C" void rxode2AdjVjpSet(t_dydt fn, int nComp) {
  rk4sAdjSt &A = rk4sAdj();
  A.vjpFn = fn; A.vjpN = (fn == NULL) ? 0 : nComp;
}
// a compiled companion's dydt from its trans, bound (assignFuns); NULL: none
static t_dydt rk4sCompDydt(SEXP trans) {
  if (trans == R_NilValue || Rf_length(trans) < 20) return NULL;
  const char *lib = CHAR(STRING_ELT(trans, 0));
  t_dydt fn = (t_dydt) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 3)));
  typedef void (*t_af)(void);
  t_af af = (t_af) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 19)));
  if (fn == NULL || af == NULL) return NULL;
  af();
  return fn;
}
// resolve a compiled companion from its trans and bind it; NULL unregisters
extern "C" void rxode2AdjVjpSetModel(SEXP trans, int nComp) { rxode2AdjVjpSet(rk4sCompDydt(trans), nComp); }
// VJP-only companion of the same expansion: the K-set driver reverses the sets without
// pairs through it (the full companion evaluates every block on every call)
extern "C" void rxode2AdjVjpLeanSet(t_dydt fn, int nComp) {
  rk4sAdjSt &A = rk4sAdj();
  A.vjpFnLean = fn; A.vjpNLean = (fn == NULL) ? 0 : nComp;
}
// Jacobian companion: its dydt at Y gives, after the base states, the nz entries dF_row / d(state col, or
// parameter col - nBase).  NULL unregisters
extern "C" void rxode2AdjJacSet(t_dydt fn, int nComp, int nz, const int *row, const int *col) {
  rk4sAdjSt &A = rk4sAdj();
  A.jacFn = fn; A.jacN = (fn == NULL) ? 0 : nComp;
  A.jacRow.clear(); A.jacCol.clear(); A.jacVal.clear(); A.h2.clear(); A.h2Nb = A.h2Nh = A.h2NOut = A.h2Dep = 0;
  if (fn == NULL || nz <= 0) { A.jacFn = NULL; return; }
  rxMemAssign(adjointSweep, A.jacRow, row, row + nz); rxMemAssign(adjointSweep, A.jacCol, col, col + nz);
}
// after rxode2AdjJacSet: val[k] the companion state (after the base states) of Jacobian entry k (NULL: k), and
// the second-derivative block that follows the Jacobian states: h2 = nH x (row, u, r, state); rows 0 .. nb - 1
// the leading equations, then nOut outputs, then nb initial values; variables: the base states, then nh
// parameters (the pair configuration's par indices); dep != 0: pair rows are not available (NaN)
extern "C" void rxode2AdjJac2Set(const int *val, int nH, const int *h2, int nb, int nh, int nOut, int dep) {
  rk4sAdjSt &A = rk4sAdj();
  if (A.jacFn == NULL) return;
  if (val != NULL) rxMemAssign(adjointSweep, A.jacVal, val, val + A.jacRow.size());
  if (h2 != NULL && nH > 0) rxMemAssign(adjointSweep, A.h2, h2, h2 + (size_t)4 * nH);
  A.h2Nb = nb; A.h2Nh = nh; A.h2NOut = nOut; A.h2Dep = dep;
}
// the registration, for the engines outside this file: the number of entries (0: none)
extern "C" int rxAdjJacGet(t_dydt *fn, int *nComp, const int **row, const int **col) {
  const rk4sAdjSt &A = rk4sAdj();
  if (A.jacFn == NULL) return 0;
  *fn = A.jacFn; *nComp = A.jacN; *row = A.jacRow.data(); *col = A.jacCol.data();
  return (int)A.jacRow.size();
}
// x-only pair companion: VJP over the leading hb states plus their scalar Hessian over
// (hb states, hvp); a pair-set stage whose costate is zero beyond hb uses it
extern "C" void rxode2AdjVjpPairXSet(t_dydt fn, int nComp, int hb) {
  rk4sAdjSt &A = rk4sAdj();
  A.vjpFnPx = fn; A.vjpNPx = (fn == NULL) ? 0 : nComp; A.pxHb = (fn == NULL) ? 0 : hb;
}
// plain adjoint kernels (device code as host C): which 0 replaces the VJP-only
// companion, 1 the x-only pair companion, 2 the output block of the full companion, 3 the lean companion's
// costate-column kernel.
// Parameter-only terms are hoisted into a pre kernel whose derivatives are the hoisted
// values; the kernel's parameters are the model's followed by them.  Per stage the
// parameters are updated at t as the generated dydt does, and the pre kernel reruns only
// when they change.
extern "C" void rxode2AdjVjpKernelSet(int which, rxAdjKSet_t kset, rxAdjKCall_t kcall, rxAdjKSet_t pset,
                                      rxAdjKCall_t pcall, int npar, int nh, int nComp) {
  if (which < 0 || which >= RXADJ_KROLES) return;
  rk4sKern &k = _rxAdjKern[which];
  k.kset = kset; k.kcall = kcall; k.pset = pset; k.pcall = pcall;
  k.npar = kset == NULL ? 0 : npar; k.nh = nh; k.n = kset == NULL ? 0 : nComp;
  k.quadAll = true; k.quad.clear(); k.quadLo = k.quadHi = -1; k.hz.clear(); k.kctx = NULL; k.kcallc = NULL;
  k.use.clear(); k.useOn = false; k.map.clear(); k.mapN = -1;
}
// dims[3] >= 0: the kernel keeps only the dims[4..] quadratures (0-based); returns the
// position after that segment
static int rk4sKernQuadDims(rk4sKern &kk, const int *di, int nd) {
  if (nd > 3 && di[3] >= 0 && nd >= 4 + di[3]) {
    kk.quadAll = false;
    rxMemAssign(adjointSweep, kk.quad, di + 4, di + 4 + di[3]);
    const std::vector<int> &q = kk.quad;
    bool rng = !q.empty() && q[0] >= 0;
    for (size_t i = 1; rng && i < q.size(); ++i) rng = q[i] == q[0] + (int)i;
    kk.quadLo = rng ? q[0] : -1;
    kk.quadHi = rng ? q[0] + (int)q.size() : -1;
  }
  return 4 + (nd > 3 && di[3] > 0 ? di[3] : 0);
}
// position after an optional c(n, n entries) segment at pos
static inline int rk4sKernSegEnd(const int *di, int nd, int pos) {
  return pos + 1 + (nd > pos && di[pos] > 0 ? di[pos] : 0);
}
// (role 2) c(n, the full companion state of each kernel state, the full companion's state
// count) at mp
static void rk4sKernMapDims(rk4sKern &kk, const int *di, int nd, int mp) {
  if (nd > mp && di[mp] == kk.n && nd >= mp + 2 + di[mp]) {
    rxMemAssign(adjointSweep, kk.map, di + mp + 1, di + mp + 1 + di[mp]);
    kk.mapN = di[mp + 1 + di[mp]];
  }
}
// the optional dims segments after npar, nh, nComp
static void rk4sKernDims(rk4sKern &kk, int w, const int *di, int nd) {
  // c(nz, the structurally zero packed H^ entries)
  const int hp = rk4sKernQuadDims(kk, di, nd);
  if (nd > hp && di[hp] > 0 && nd >= hp + 1 + di[hp])
    rxMemAssign(adjointSweep, kk.hz, di + hp + 1, di + hp + 1 + di[hp]);
  // c(nu, the model parameters the kernel reads, 0-based)
  const int up = rk4sKernSegEnd(di, nd, hp);
  if (nd > up && di[up] >= 0 && nd >= up + 1 + di[up]) {
    rxMemAssign(adjointSweep, kk.use, di + up + 1, di + up + 1 + di[up]);
    kk.useOn = true;
  }
  if (w == 2) rk4sKernMapDims(kk, di, nd, rk4sKernSegEnd(di, nd, up));
}
extern "C" SEXP _rxode2_rxAdjVjpKernelSetR(SEXP whichS, SEXP fns, SEXP dims) {
  // fns: list(kset, kcall, pset, pcall, NULL, kctx, kcallc) native symbol pointers or NULL;
  // dims: npar, nh, nComp, then the optional segments below
  int w = Rf_asInteger(whichS);
  if (Rf_isNull(fns) || Rf_length(fns) < 4) { rxode2AdjVjpKernelSet(w, NULL, NULL, NULL, NULL, 0, 0, 0); return R_NilValue; }
  DL_FUNC f[4];
  for (int i = 0; i < 4; ++i) f[i] = R_ExternalPtrAddrFn(VECTOR_ELT(fns, i));
  rxode2AdjVjpKernelSet(w, (rxAdjKSet_t)f[0], (rxAdjKCall_t)f[1], (rxAdjKSet_t)f[2], (rxAdjKCall_t)f[3],
                        INTEGER(dims)[0], INTEGER(dims)[1], INTEGER(dims)[2]);
  if (w < 0 || w >= RXADJ_KROLES) return R_NilValue;
  rk4sKern &kk = _rxAdjKern[w];
  rk4sKernDims(kk, w, INTEGER(dims), Rf_length(dims));
  if (Rf_length(fns) >= 7 && !Rf_isNull(VECTOR_ELT(fns, 5)) && !Rf_isNull(VECTOR_ELT(fns, 6))) {
    kk.kctx = (void *(*)(void))R_ExternalPtrAddrFn(VECTOR_ELT(fns, 5));
    kk.kcallc = (void (*)(void *, double, double *, double *))R_ExternalPtrAddrFn(VECTOR_ELT(fns, 6));
  }
  return R_NilValue;
}
extern "C" void _update_par_ptr(double tt, unsigned int id, rx_solve *rx, int idxIn);
// per-thread kernel state: the parameters the contexts were set for
// (gen, epoch: the solve's generation and the subject's epoch it was filled in, so a
// new solve or subject initialization refills it)
struct rk4sKernState {
  std::vector<double> par, kpar, z, hz;
  int which = -1, gen = -1, epoch = -1;
  const void *ind = NULL, *kf = NULL;
  double shift = 0.0;
  bool cst = false;
};
// one per role: the roles a sweep alternates between (VJP and pair companions in one step)
// keep their parameters (each kernel has its own per-thread context)
// slot table (no thread-local storage): this thread's state of each role
static rk4sKernState _rxKstG[RXADJ_KROLES];
static rk4sKernState *_rxKstSlot[RXADJ_SLOTS] = {NULL};
static rk4sKernState &rk4sKst(int which) {
  const int t = rk4sAdjTid();
  if (t < 0 || t >= RXADJ_SLOTS) return _rxKstG[which];
  if (_rxKstSlot[t] == NULL) _rxKstSlot[t] = rxMemTag(adjointSweep, new rk4sKernState[RXADJ_KROLES]);
  return _rxKstSlot[t][which];
}
// the subject's covariates among the parameters kernel kk reads are the same at every
// record: its parameters cannot move
static bool rk4sCovConst(rx_solving_options_ind *ind, rx_solve *rx, const rk4sKern &kk) {
  rx_solving_options *op = rx->op;
  if (!op->do_par_cov) return true;
  if (rx->sample) return false;
  const int n = ind->n_all_times_orig;
  for (int k = 0; k < op->ncov; ++k) {
    const int pc = op->par_cov[k] - 1;
    if (!op->par_cov[k] || pc >= kk.npar ||
        (kk.useOn && std::find(kk.use.begin(), kk.use.end(), pc) == kk.use.end())) continue;
    const double *y = ind->cov_ptr + (size_t)n * k;
    for (int i = 1; i < n; ++i) if (!(y[i] == y[0])) return false;
  }
  return true;
}
static inline void rk4sKernPrep(int which, rx_solving_options_ind *ind, int cSub, double t, const int *on) {
  const rk4sKern &k = _rxAdjKern[which];
  rk4sKernState &S = rk4sKst(which);
  rx_solve *rx = getRxSolve_();
  // constant parameters within this subject solve (a new solve or subject start refills)
  const bool same = S.which == which && S.ind == ind && S.kf == (const void *)k.kcall &&
    S.shift == ind->curShift && S.gen == rx->subjConstGen && S.epoch == ind->subjConstEpoch;
  if (S.cst && same) return;
  _update_par_ptr(t, (unsigned int)cSub, rx, ind->idx);
  const double *pp = ind->par_ptr;
  if (same && (int)S.par.size() == k.npar && std::equal(pp, pp + k.npar, S.par.begin())) return;
  S.which = which; S.ind = ind; S.kf = (const void *)k.kcall; S.shift = ind->curShift;
  S.gen = rx->subjConstGen; S.epoch = ind->subjConstEpoch;
  S.cst = rk4sCovConst(ind, rx, k);
  rxMemAssign(adjointSweep, S.par, pp, pp + k.npar);
  rxMemAssign(adjointSweep, S.kpar, pp, pp + k.npar);
  if (k.nh > 0) {
    std::vector<int> on1(k.nh, 1);
    rxMemAssign(adjointSweep, S.z, k.nh, 0.0); rxMemAssign(adjointSweep, S.hz, k.nh, 0.0);
    k.pset(pp, on1.data(), ind->curShift);
    k.pcall(t, S.z.data(), S.hz.data());
    S.kpar.insert(S.kpar.end(), S.hz.begin(), S.hz.end());
  }
  k.kset(S.kpar.data(), on, ind->curShift);
}
// a companion's dydt through its registered plain kernel (role 0: VJP-only, 1: x-only
// pair), so that companion needs no compiled model; NaN when that role is unset
static inline void rk4sKernCompDydt(int w, int *neq, double t, double *y, double *dy) {
  const rk4sKern &k = _rxAdjKern[w];
  rx_solve *rx = getRxSolve_();
  if (k.kcall == NULL || rx == NULL) {
    for (int i = 0; i < neq[0]; ++i) dy[i] = R_NaN;
    return;
  }
  int cSub = neq[1];
  rx_solving_options_ind *ind = &(rx->subjects[cSub]);
  rk4sKernPrep(w, ind, cSub, t, ind->on);
  k.kcall(t, y, dy);
}
extern "C" void rxode2AdjKernDydt0(int *neq, double t, double *y, double *dy) { rk4sKernCompDydt(0, neq, t, y, dy); }
extern "C" void rxode2AdjKernDydt1(int *neq, double t, double *y, double *dy) { rk4sKernCompDydt(1, neq, t, y, dy); }
extern "C" void rxode2AdjKernNoop(void) {}
static void rk4sPairOff(rk4sAdjSt &A) {
  A.pairNDir = 0; A.pairNsub = 0; A.pairHess = 0; A.pairSeedCover = false;
  A.xBlk.clear(); A.xNBlk = 0;
  A.pairOut.clear(); A.pairSeed.clear(); A.pairPOut.clear(); A.pairJdot.clear();
  A.pairNObs.clear(); A.pairOff.clear();
}
// Pair quadratures: for direction pairs a <= b, the pair row gets the sum over reverse
// stages of W_a' H(kb) W_b (H the (y, hvp) Hessian of kb' F, kb the stage costate, W_d
// the base-state tangent along d -- recorded state tan[d][c], -1 zero -- plus e_par[d]).
// kind is reserved (0 for every direction); nRec is the recorded stage width (nBase).
// nOut companion outputs add their second-order terms at the observations.  nDir = 0 with hess = 2: no pairs,
// the K sets' covers come from nOut output seeds per observation (the companion's output gradients).  nDir <= 0
// turns it off.  hess = 3 (after a pair configuration, which it keeps, or alone, then as nDir = 0 with hess = 2): tan (nDir x nBase) declares the blocks of the base
// states that repeat the model states' layout (the eta tangents, a contracted second-order state): tan[d][v] is
// the base state that is block d's copy of base state v, -1 none (par, kind, nRec, nh are not read).
// hess = 3: the states' blocks, on top of a pair configuration set before it, else with output seeds only
static inline void rk4sPairSetBlocks(rk4sAdjSt &A, const int *tan, int nDir, int nBase, int nOut) {
  A.xBlk.clear(); A.xNBlk = 0;
  if (nDir <= 0 || nBase <= 0 || tan == NULL) return;
  if (A.pairNDir <= 0) { rk4sPairOff(A); A.pairNBase = nBase; if (nOut > 0) { A.pairNOut = nOut; A.pairSeedCover = true; } }
  else if (A.pairNBase != nBase) return;
  rxMemAssign(adjointSweep, A.xBlk, tan, tan + (size_t)nDir * nBase); A.xNBlk = nDir;
}
// true when kind is NULL or every direction's kind is 0
static inline bool rk4sPairKindOk(const int *kind, int nDir) {
  for (int d = 0; kind != NULL && d < nDir; ++d) if (kind[d] != 0) return false;
  return true;
}
extern "C" void rxode2AdjPairSet(const int *tan, const int *par, const int *kind, int nDir, int nBase,
                                 int nRec, int nh, int nOut, int hess) {
  rk4sAdjSt &A = rk4sAdj();
  if (hess == 3) {
    rk4sPairSetBlocks(A, tan, nDir, nBase, nOut);
    return;
  }
  rk4sPairOff(A);
  if (nDir == 0 && hess == 2 && nBase > 0 && nOut > 0) {   // output seeds only (K sets without pairs)
    A.pairNBase = nBase; A.pairNOut = nOut; A.pairSeedCover = true;
    return;
  }
  if (nDir <= 0 || nBase <= 0 || nh < 0 || nOut < 0 || tan == NULL || par == NULL) return;
  if (!rk4sPairKindOk(kind, nDir)) return;
  rxMemAssign(adjointSweep, A.pairTan, tan, tan + (size_t)nDir * nBase);
  rxMemAssign(adjointSweep, A.pairPar, par, par + nDir);
  A.pairNBase = nBase; A.pairNRec = nRec; A.pairNh = nh; A.pairNOut = nOut;
  A.pairNDir = nDir; A.pairHess = hess != 0; A.pairSeedCover = hess == 2;
}
static inline int rk4sPairN(int nDir) { return nDir * (nDir + 1) / 2; }
static inline int rk4sPairK(int a, int b, int nDir) { return a * nDir - a * (a - 1) / 2 + (b - a); }
// companion size: Y, L, Q, Wy, Wp, Oy, Op, J, Dep, then per output ojv, ohvY, ohvP
static inline int rk4sCompN(int nBase, int np, int nh, int nOut) {
  return 2 * nBase + np + 3 * nBase + 3 * nh + nOut * (1 + nBase + nh);
}
// optional scalar Hessian of L' F over (leading hb states, hvp), upper triangle, after
// the output block; rk4sHessNb gives hb (0 none, -1 not this layout)
static inline int rk4sHessN(int hb, int nh) { int m = hb + nh; return m * (m + 1) / 2; }
static inline int rk4sHessNb(int n, int nBase, int np, int nh, int nOut) {
  int d = n - rk4sCompN(nBase, np, nh, nOut);
  if (d == 0) return 0;
  for (int k = 1; k <= nBase; ++k) if (d == rk4sHessN(k, nh)) return k;
  return -1;
}
static inline bool rk4sCompOk(int n, int nBase, int np, int nh, int nOut) {
  return rk4sHessNb(n, nBase, np, nh, nOut) >= 0;
}

// One transposed stage through the companion; with the second-order block also the HVP
// of L' F along (Wy, Wp), the JVP and the output block.  The companion's functions are
// taken from the adjoint state once, at init.
struct rk4sVjp {
  bool on = false, hvp = false, hess = false, lean = false, px = false;
  int nBase = 0, np = 0, n = 0, cSub = 0, nh = 0, nOut = 0, nLean = 0;
  int wO = 0, oO = 0, jO = 0, dO = 0, gO = 0, hO = 0, hb = 0;   // offsets; hb Hessian states
  t_dydt fn = NULL, fnLean = NULL;
  rx_solving_options_ind *ind = NULL;
  // plain kernel of the current role (-1: the compiled companion); fixRole >= 0 pins one
  // (kKey: the state it was resolved for, -1 to resolve again)
  int kKey = -1, kw = -1, fixRole = -1;
  std::vector<double> buf, dbuf, ir, bufK, dbufK;   // bufK: the K-column kernel's buffers
  std::vector<int> onv, onK;
  // buffers of the n-wide call; onv from ind->on below lim
  void alloc(int lim) {
    rxMemAssign(adjointSweep, buf, n, 0.0); rxMemAssign(adjointSweep, dbuf, n, 0.0);
    rxMemAssign(adjointSweep, ir, n, 0.0); rxMemAssign(adjointSweep, onv, n, 1);
    for (int i = 0; i < lim; ++i) onv[i] = ind->on[i];
  }
  void bind(rx_solving_options_ind *ind_, int cSub_, int nBase_, int np_, int nh_, int nOut_) {
    ind = ind_; cSub = cSub_; nBase = nBase_; np = np_; nh = nh_; nOut = nOut_;
    wO = 2 * nBase + np; oO = wO + nBase + nh; jO = oO + nBase + nh; dO = jO + nBase; gO = dO + nh;
    hO = gO + nOut * (1 + nBase + nh);
    hb = rk4sHessNb(n, nBase, np, nh, nOut);
  }
  void init(rx_solving_options_ind *ind_, int cSub_, int nBase_, int np_, int mainNeq, bool count = true) {
    const rk4sAdjSt &A = rk4sAdj();
    fn = A.vjpFn; n = A.vjpN;
    // a second-order block (at least 3*nBase more states) leaves the VJP prefix unchanged
    int ex = n - 2 * nBase_ - np_;
    on = fn != NULL && (ex == 0 || ex >= 3 * nBase_) && rxDydtForceN() == 0;
    hvp = on && A.pairNDir > 0 && A.pairNBase == nBase_ && rk4sCompOk(n, nBase_, np_, A.pairNh, A.pairNOut);
    hess = hvp && A.pairHess && rk4sHessNb(n, nBase_, np_, A.pairNh, A.pairNOut) > 0;
    if (!on) return;
    if (count) _rxAdjVjpUsed.fetch_add(1, std::memory_order_relaxed);
    fnLean = A.vjpFnLean; nLean = A.vjpNLean;
    bind(ind_, cSub_, nBase_, np_, hvp ? A.pairNh : 0, hvp ? A.pairNOut : 0);
    alloc(std::min(nBase, mainNeq));
  }
  // x-only pair companion over the leading hb states: Y, L, Q, then the scalar Hessian
  bool bindPx(rx_solving_options_ind *ind_, int cSub_, int hb_, int np_, int nh_, int mainNeq) {
    const rk4sAdjSt &A = rk4sAdj();
    if (A.vjpFnPx == NULL || A.pxHb != hb_ || A.vjpNPx != 2 * hb_ + np_ + rk4sHessN(hb_, nh_)) return false;
    on = true; px = true; fn = A.vjpFnPx; n = A.vjpNPx; fnLean = NULL; nLean = 0;
    ind = ind_; cSub = cSub_; nBase = hb_; np = np_; nh = nh_; nOut = 0;
    hb = hb_; hO = 2 * hb_ + np_;
    alloc(std::min(hb, mainNeq));
    return true;
  }
  int pick() const {
    if (fixRole >= 0) return fixRole;
    const rk4sAdjSt &A = rk4sAdj();
    if (px) return (A.kern[1].kcall != NULL && A.kern[1].n == n) ? 1 : -1;
    if (lean && nLean <= n) {
      if (A.kern[0].kcall != NULL && A.kern[0].n == nLean) return 0;
      if (fnLean != NULL) return -1;
    }
    return (A.kern[0].kcall != NULL && A.kern[0].n == n) ? 0 : -1;
  }
  void call(double t) {
    const int key = (int)px | ((int)lean << 1);
    if (key != kKey) { kKey = key; kw = pick(); }
    if (kw >= 0) {   // kernels read their own context, not ind->on / InfusionRate
      rk4sKernPrep(kw, ind, cSub, t, onv.data());
      rk4sAdj().kern[kw].kcall(t, buf.data(), dbuf.data());
      return;
    }
    // the dydt indexes on/InfusionRate by its own states and resets _atEventTime
    int *onSave = ind->on; double *irSave = ind->InfusionRate; int evSave = ind->_atEventTime;
    ind->on = onv.data(); ind->InfusionRate = ir.data();
    const bool useLean = lean && fnLean != NULL && nLean <= n;
    int neqC[2] = {useLean ? nLean : n, cSub};
    (useLean ? fnLean : fn)(neqC, t, buf.data(), dbuf.data());
    ind->on = onSave; ind->InfusionRate = irSave; ind->_atEventTime = evSave;
  }
  // outY (NULL: left in dbuf at nBase) = J(Y)^T v ; outP (+=) F_p(Y)^T v
  void eval(double t, const double *Y, const double *v, double *outY, double *outP) {
    double *b = buf.data();
    std::memcpy(b, Y, sizeof(double) * nBase);
    std::memcpy(b + nBase, v, sizeof(double) * nBase);
    call(t);
    const double *d = dbuf.data();
    if (outY) std::memcpy(outY, d + nBase, sizeof(double) * nBase);
    for (int p = 0; p < np; ++p) outP[p] += d[2 * nBase + p];
  }
  // nc costate columns v + c nBase at one Y: outY + c nBase = J(Y)^T v_c, outP + c np (+=) F_p(Y)^T v_c.  Through
  // the kernel of the K-column text (role 3) when one is registered for this layout, nc columns per call at
  // most K (the rest of a call zero); else column by column.
  void evalCols(double t, const double *Y, const double *v, int nc, double *outY, double *outP) {
    if (nc <= 1) { eval(t, Y, v, outY, outP); return; }   // (no kernel lookup on the single-set path)
    const rk4sKern &k = rk4sAdj().kern[3];
    const int w = nBase + np, K = (k.kcall != NULL && !px && w > 0) ? (k.n - nBase) / w : 0;
    if (K <= 1 || k.n != nBase + K * w) {
      for (int c = 0; c < nc; ++c) eval(t, Y, v + (size_t)c * nBase, outY + (size_t)c * nBase, outP + (size_t)c * np);
      return;
    }
    rxMemResize(adjointSweep, bufK, (size_t)k.n); rxMemResize(adjointSweep, dbufK, (size_t)k.n);
    rxMemAssign(adjointSweep, onK, (size_t)k.n, 1);   // the kernel's state flags: the base states' as the lean kernel's
    std::copy(onv.begin(), onv.begin() + nBase, onK.begin());
    for (int c0 = 0; c0 < nc; c0 += K) {
      const int m = std::min(K, nc - c0);
      double *b = bufK.data();
      std::fill(b, b + k.n, 0.0);
      std::memcpy(b, Y, sizeof(double) * nBase);
      std::memcpy(b + nBase, v + (size_t)c0 * nBase, sizeof(double) * nBase * m);
      rk4sKernPrep(3, ind, cSub, t, onK.data());
      k.kcall(t, b, dbufK.data());
      const double *d = dbufK.data() + nBase;
      std::memcpy(outY + (size_t)c0 * nBase, d, sizeof(double) * nBase * m);
      for (int c = 0; c < m; ++c) for (int p = 0; p < np; ++p) outP[(size_t)(c0 + c) * np + p] += d[(size_t)K * nBase + (size_t)c * np + p];
    }
  }
  // second-order call at Y with costate v (NULL: 0) along (wy, wp), wp NULL: e_pk
  // (pk < 0: no parameter part); results in dbuf (Oy at oO, Op at oO+nBase, J at jO)
  void evalW(double t, const double *Y, const double *v, const double *wy, int pk,
             const double *wp = NULL) {
    for (int i = 0; i < nBase; ++i) {
      buf[i] = Y[i]; buf[nBase + i] = v ? v[i] : 0.0; buf[wO + i] = wy ? wy[i] : 0.0;
    }
    for (int k = 0; k < nh; ++k) buf[wO + nBase + k] = wp ? wp[k] : ((k == pk) ? 1.0 : 0.0);
    call(t);
  }
};
// Second-order call of the registered companion for subject cSub at (t, y), costate v
// (NULL: 0) along (wy, wp) into c; false when no companion of this layout is registered.
static bool rk4sCompEval(rk4sVjp &c, int cSub, int nBase, int np, int nh, int nOut, double t,
                         const double *y, const double *v, const double *wy, const double *wp) {
  const rk4sAdjSt &A = rk4sAdj();
  if (A.vjpFn == NULL || !rk4sCompOk(A.vjpN, nBase, np, nh, nOut)) return false;
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || cSub < 0 || cSub >= rx->nsub * rx->nsim) return false;
  c.on = true; c.fn = A.vjpFn; c.n = A.vjpN; c.lean = false; c.px = false; c.kKey = -1;
  c.bind(&(rx->subjects[cSub]), cSub, nBase, np, nh, nOut);
  if ((int)c.buf.size() != c.n) c.alloc(0);
  c.evalW(t, y, v, wy, -1, wp);
  return true;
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
    delete[] _rxKstSlot[t];
    _rxKstSlot[t] = NULL;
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
  // no callback registered (a plain solve that reached the seeded sweep): the subject is declined, the
  // pointer is never called
  if (A.seedFn == NULL) {
    rxSolveWarnPush(ind->id, "adjoint sensitivities declined: no seed callback is registered");
    return false;
  }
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

// The explicit fill's pair state for rk4sSweeps (see there)
struct rk4sPairCtx {
  double *row = NULL;
  bool lean = false, done = false;
  // all: the engine's runSets fills a pair row for every set of a pass the callback marks with pairSet = -2
  // (row then holds K rows, output terms included); oseed: that pass's output seeds (K x nObs x nOut)
  bool all = false; const double *oseed = NULL;
  std::function<void(const double *, double *)> outPairs;
};
// W from the pair tangents: direction d's row c is st[ti] for its tangent index ti (0 unless 0 <= ti < lim)
static inline void rk4sFillW(double *W, const rk4sAdjSt &A, int nBase, const double *st, int lim) {
  for (int d = 0; d < A.pairNDir; ++d)
    for (int c = 0; c < nBase; ++c) {
      int ti = A.pairTan[d * nBase + c];
      W[d * nBase + c] = (ti >= 0 && ti < lim) ? st[ti] : 0.0;
    }
}
// Pair output terms: the companion's output block only, its plain kernel (role 2, the
// same layout with the other blocks 0) when registered, else the full companion
struct rk4sOutRole {
  rk4sVjp &p; const int f0;
  explicit rk4sOutRole(rk4sVjp &p_) : p(p_), f0(p_.fixRole) {
    if (f0 < 0 && !p.px && _rxAdjKern[2].kcall != NULL && _rxAdjKern[2].n == p.n) { p.fixRole = 2; p.kKey = -1; }
  }
  ~rk4sOutRole() { if (p.fixRole != f0) { p.fixRole = f0; p.kKey = -1; } }
};
// A compact out kernel (map: its states' full companion positions): only the states its
// output lines read and the output block itself are loaded / stored per call; the
// inputs are the full layout's (as evalW sets them), the g block is read back by map
struct rk4sOutCmp {
  bool on = false;
  std::vector<double> cb, cdb;
  std::vector<int> onC, gIdx, srcK, srcI;   // per kernel state: 0 constant, 1 Y, 2 Wy, 3 Wp
  // evalW's input source of companion position f; any other state keeps the companion
  // buffer's value
  void src(const rk4sVjp &pv, int nBase, int nh, int k, int f) {
    if (f < nBase) { srcK[k] = 1; srcI[k] = f; }
    else if (f < 2 * nBase) cb[k] = 0.0;
    else if (f >= pv.wO && f < pv.wO + nBase) { srcK[k] = 2; srcI[k] = f - pv.wO; }
    else if (f >= pv.wO + nBase && f < pv.wO + nBase + nh) { srcK[k] = 3; srcI[k] = f - pv.wO - nBase; }
    else cb[k] = pv.buf[f];
  }
  void init(const rk4sVjp &pv, const rk4sKern &ko, int nBase, int nh, int gL) {
    // (only on the companion the map was made for: the same state count)
    on = pv.fixRole < 0 && !pv.px && ko.kcall != NULL && !ko.map.empty() && (int)ko.map.size() == ko.n &&
      ko.mapN == pv.n;
    for (int k = 0; on && k < ko.n; ++k) on = ko.map[k] >= 0 && ko.map[k] < pv.n;
    if (!on) return;
    rxMemAssign(adjointSweep, cb, ko.n, 0.0); rxMemAssign(adjointSweep, cdb, ko.n, 0.0);
    rxMemAssign(adjointSweep, onC, ko.n, 1); rxMemAssign(adjointSweep, gIdx, gL, -1);
    rxMemAssign(adjointSweep, srcK, ko.n, 0); rxMemAssign(adjointSweep, srcI, ko.n, 0);
    for (int k = 0; k < ko.n; ++k) {
      const int f = ko.map[k];
      onC[k] = pv.onv[f];
      const int r = f - pv.gO;
      if (r >= 0 && r < gL) gIdx[r] = k;
      src(pv, nBase, nh, k, f);
    }
  }
  // evalW's inputs (by position) for direction wy, parameter pk
  void load(int n, const double *sv, const double *wy, int pk) {
    for (int k = 0; k < n; ++k) {
      const int sk = srcK[k];
      if (sk == 1) cb[k] = sv[srcI[k]];
      else if (sk == 2) cb[k] = wy[srcI[k]];
      else if (sk == 3) cb[k] = srcI[k] == pk ? 1.0 : 0.0;
    }
  }
};
// each direction's nonzero rows of W (x and its own tangent)
static inline void rk4sOutNz(const std::vector<double> &W, int nDir, int nBase,
                             std::vector<int> &wNz, std::vector<int> &wOff) {
  int nzN = 0;
  for (int a = 0; a < nDir; ++a) {
    for (int c = 0; c < nBase; ++c) if (W[(size_t)a * nBase + c] != 0.0) wNz[nzN++] = c;
    wOff[(size_t)a + 1] = nzN;
  }
}
// po += sum_k sk_k . D2G_k[W_a, W_b] for a <= b (the pair sums run over W_a's nonzero rows)
template <class GF>
static inline void rk4sOutPairAdd(const rk4sAdjSt &A, const std::vector<double> &W, const std::vector<int> &wNz,
                                  const std::vector<int> &wOff, int nBase, int nOut, int nh, int nDir,
                                  int b, const double *sk, double *po, GF G) {
  for (int a = 0; a <= b; ++a) {
    double v = 0.0;
    const double *wa = &W[a * nBase];
    const int pa = A.pairPar[a];
    for (int k = 0; k < nOut; ++k) {
      if (sk[k] == 0.0) continue;
      double d = 0.0;
      for (int x = wOff[a]; x < wOff[a + 1]; ++x) d += wa[wNz[x]] * G(nOut + k * nBase + wNz[x]);
      if (pa >= 0 && pa < nh) d += G(nOut + nOut * nBase + k * nh + pa);
      v += sk[k] * d;
    }
    po[rk4sPairK(a, b, nDir)] += v;
  }
}
// Pair output terms at the observation records obsP: po (npr) += sum_o seed_o . D2G[W_a,
// W_b] (seed NULL: none), jd (NULL: none) the outputs' derivatives along each direction
static void rk4sOutTerms(rk4sVjp &pv, const rk4sAdjSt &A, rx_solving_options *op, rx_solving_options_ind *ind,
                         const std::vector<int> &obsP, int nBase, const double *seed, double *po, double *jd) {
  const int nOut = pv.nOut, nh = pv.nh, nDir = A.pairNDir;
  std::vector<double> W((size_t)nDir * nBase);
  rk4sOutRole outRole(pv);
  const rk4sKern &ko = _rxAdjKern[2];
  rk4sOutCmp C;
  C.init(pv, ko, nBase, nh, nOut * (1 + nBase + nh));
  // the g block's entry r: the compact kernel's output (structurally absent: 0) or the
  // full companion's
  const double *gF = NULL;
  auto G = [&](int r) -> double { return gF != NULL ? gF[r] : (C.gIdx[r] >= 0 ? C.cdb[C.gIdx[r]] : 0.0); };
  const int idx0 = ind->idx;
  std::vector<int> wNz, wOff;
  rxMemResize(adjointSweep, wNz, (size_t)nDir * nBase); rxMemAssign(adjointSweep, wOff, (size_t)nDir + 1, 0);
  for (size_t o = 0; o < obsP.size(); ++o) {
    const int i = obsP[o];
    const double *sv = getSolve(i);
    const double tO = getTime(ind->ix[i], ind);
    rk4sFillW(W.data(), A, nBase, sv, nBase);
    rk4sOutNz(W, nDir, nBase, wNz, wOff);
    ind->idx = i;   // the record's own covariates (same-time records differ)
    for (int b = 0; b < nDir; ++b) {
      if (C.on) {
        // evalW's inputs (by position), then the compact kernel on the states it reads
        C.load(ko.n, sv, &W[b * nBase], A.pairPar[b]);
        rk4sKernPrep(2, ind, pv.cSub, tO, C.onC.data());
        ko.kcall(tO, C.cb.data(), C.cdb.data());
        gF = NULL;
      } else {
        pv.evalW(tO, sv, NULL, &W[b * nBase], A.pairPar[b]);
        gF = &pv.dbuf[pv.gO];
      }
      if (jd) for (int k = 0; k < nOut; ++k) jd[(o * nDir + b) * nOut + k] = G(k);
      if (po) rk4sOutPairAdd(A, W, wNz, wOff, nBase, nOut, nh, nDir, b, seed + o * nOut, po, G);
    }
  }
  ind->idx = idx0;
}

// the fixed-seed route's output terms (rxAdjPairFixedSet), filled at once: outT(seed, po, jd)
// with the subject's seeds and rows by subject offset
template <class OutT>
static void rk4sFixedOut(const std::vector<int> &obsP, int cSub, OutT outT) {
  const rk4sAdjSt &A = rk4sAdj();
  if (obsP.empty() || A.seedKFn != NULL || cSub >= (int)A.pairNObs.size() ||
      (int)obsP.size() != A.pairNObs[cSub]) return;
  const int npr = rk4sPairN(A.pairNDir), nOut = A.pairNOut;
  const size_t off = A.pairOff[cSub];
  const double *seed = A.pairPOut.empty() ? NULL : A.pairSeed.data() + off * nOut;
  double *jd = A.pairJdot.empty() ? NULL : const_cast<double *>(A.pairJdot.data()) + off * (size_t)nOut * A.pairNDir;
  double *po = seed ? const_cast<double *>(A.pairPOut.data()) + (size_t)cSub * npr : NULL;
  if (po) for (int k = 0; k < npr; ++k) po[k] = 0.0;
  outT(seed, po, jd);
}

// Straight-line program of the slice-direction sandwich W' H^ W over the packed scalar Hessian H^
// of L'F on the leading hb states plus nh parameter rows (m = hb + nh): spOff/spC/spT list each
// direction's (row, tangent index) entries, zH marks structurally zero H^ entries.  The program
// is five groups of integer records, run by rk4sSandRun against the stage vector stg.
// rk4sSandBuild's inputs and its five record groups
struct rk4sSandCtx {
  const rk4sAdjSt &A;
  int hbv, nhv, nDir, m, nz, zs;
  const std::vector<int> &spOff, &spC, &spT;
  const std::vector<char> &zH;
  std::vector<std::vector<int> > r1, rG, p0, p1, pG;
  int pk(int r, int c) const { return r <= c ? rk4sPairK(r, c, m) : rk4sPairK(c, r, m); }
  bool nzH(int h) const { return h >= 0 && !zH[h]; }
  int parRow(int p) const { return (p >= 0 && p < nhv) ? hbv + p : -1; }
};
// record o + t: one term into one, several (count first) into grp
static inline void rk4sSandPush(std::vector<int> o, const std::vector<int> &t, std::vector<std::vector<int> > &one,
                                std::vector<std::vector<int> > &grp) {
  if (t.size() != 2) o.push_back((int)t.size() / 2);
  o.insert(o.end(), t.begin(), t.end());
  (t.size() == 2 ? one : grp).push_back(o);
}
// the rows (H^ W_b) direction b's pairs read: need (m) marks them
static void rk4sSandNeed(const rk4sSandCtx &c, int b, std::vector<int> &need) {
  std::fill(need.begin(), need.end(), 0);
  for (int a = 0; a <= b; ++a) {
    for (int x = c.spOff[a]; x < c.spOff[a + 1]; ++x) need[c.spC[x]] = 1;
    const int pv = c.parRow(c.A.pairPar[a]);
    if (pv >= 0) need[pv] = 1;
  }
}
// direction b's row records; sb (m): each row's slot in V (-1: the row is +0)
static void rk4sSandRows(rk4sSandCtx &c, int b, const std::vector<int> &need, int *sb) {
  const int pbv = c.parRow(c.A.pairPar[b]);
  for (int r = 0; r < c.m; ++r) {
    sb[r] = -1;
    if (!need[r]) continue;
    const int h0 = pbv >= 0 && c.nzH(c.pk(r, pbv)) ? c.pk(r, pbv) : -1;
    std::vector<int> t;
    for (int x = c.spOff[b]; x < c.spOff[b + 1]; ++x)
      if (c.nzH(c.pk(r, c.spC[x]))) { t.push_back(c.pk(r, c.spC[x])); t.push_back(c.spT[x]); }
    if (t.empty()) { sb[r] = h0; continue; }
    sb[r] = c.nz + b * c.m + r;
    rk4sSandPush({sb[r], h0 >= 0 ? h0 : c.zs}, t, c.r1, c.rG);
  }
}
// the pair records (a, b), a <= b, from direction b's row slots sb
static void rk4sSandPairs(rk4sSandCtx &c, int b, const int *sb) {
  for (int a = 0; a <= b; ++a) {
    const int pv = c.parRow(c.A.pairPar[a]), sl = pv >= 0 ? sb[pv] : -1;
    std::vector<int> t;
    for (int x = c.spOff[a]; x < c.spOff[a + 1]; ++x)
      if (sb[c.spC[x]] >= 0) { t.push_back(c.spT[x]); t.push_back(sb[c.spC[x]]); }
    std::vector<int> o = {rk4sPairK(a, b, c.nDir), sl >= 0 ? sl : c.zs};
    if (t.empty()) c.p0.push_back(o);
    else rk4sSandPush(o, t, c.p1, c.pG);
  }
}
static void rk4sSandBuild(const rk4sAdjSt &A, int hbv, int nhv, const std::vector<int> &spOff,
                          const std::vector<int> &spC, const std::vector<int> &spT, const std::vector<char> &zH,
                          std::vector<int> &pg) {
  const int nDir = A.pairNDir, m = hbv + nhv, nz = rk4sHessN(hbv, nhv);
  rk4sSandCtx c{A, hbv, nhv, nDir, m, nz, nz + nDir * m, spOff, spC, spT, zH, {}, {}, {}, {}, {}};
  std::vector<int> slot((size_t)nDir * m), need(m);
  for (int b = 0; b < nDir; ++b) {
    int *sb = &slot[(size_t)b * m];
    rk4sSandNeed(c, b, need);
    rk4sSandRows(c, b, need, sb);
    rk4sSandPairs(c, b, sb);
  }
  std::vector<std::vector<int> > &r1 = c.r1, &rG = c.rG, &p0 = c.p0, &p1 = c.p1, &pG = c.pG;
  pg.clear();
  for (auto *g : {&r1, &rG, &p0, &p1, &pG}) {
    pg.push_back((int)g->size());
    for (const std::vector<int> &o : *g) pg.insert(pg.end(), o.begin(), o.end());
  }
}
// row (npr) += W' H^ W for the Hessian block V (the companion's, with room for the program's rows)
static inline void rk4sSandRun(const int *pg, const double *__restrict__ stg, double *__restrict__ V, double *__restrict__ row) {
  for (int j = *pg++; j > 0; --j, pg += 4) V[pg[0]] = V[pg[1]] + V[pg[2]] * stg[pg[3]];
  for (int j = *pg++; j > 0; --j) {
    const int dst = pg[0], nt = pg[2];
    double v = V[pg[1]];
    pg += 3;
    for (int t = 0; t < nt; ++t, pg += 2) v += V[pg[0]] * stg[pg[1]];
    V[dst] = v;
  }
  for (int j = *pg++; j > 0; --j, pg += 2) row[pg[0]] += V[pg[1]];
  for (int j = *pg++; j > 0; --j, pg += 4) row[pg[0]] += V[pg[1]] + stg[pg[2]] * V[pg[3]];
  for (int j = *pg++; j > 0; --j) {
    const int k = pg[0], nt = pg[2];
    double v = V[pg[1]];
    pg += 3;
    for (int t = 0; t < nt; ++t, pg += 2) v += stg[pg[0]] * V[pg[1]];
    row[k] += v;
  }
}

// Seeded: every term is linear in the costate, so one sweep sums the observations'
// covectors, each added at its own step (latest first); the window-start IC is left
// to the caller (fin).  nSet cover sets (cover[k]: nObs x nBase) share the sweep: their
// costates (lam[k], mu[k]) are independent, only the step transposes may share work.
template <class StepK, class SeedJ, class Interior>
static void rk4sSeedMerged(size_t nStep, int nBase, int np, const std::vector<size_t> &boundary,
                           const std::vector<int> &obsI, const std::vector<const double *> &cover,
                           std::vector<std::vector<double> > &lam, std::vector<std::vector<double> > &mu,
                           StepK stepK, SeedJ seedJ, Interior interior) {
  const int nObs = (int)obsI.size(), nSet = (int)cover.size();
  std::vector<int> ord(nObs);
  for (int o = 0; o < nObs; ++o) ord[o] = o;
  auto stepOf = [&](int o) { size_t b = boundary[obsI[o]]; return b < nStep ? b : nStep; };
  std::stable_sort(ord.begin(), ord.end(), [&](int a, int b) { return stepOf(a) > stepOf(b); });
  std::vector<double> seed(nBase);
  for (int k = 0; k < nSet; ++k) {
    std::fill(lam[k].begin(), lam[k].begin() + nBase, 0.0);
    std::fill(mu[k].begin(), mu[k].begin() + np, 0.0);
  }
  // (no costate above the latest observation's step)
  int at = 0;
  for (size_t st = (nObs > 0 ? stepOf(ord[0]) : 0) + 1; st-- > 0;) {
    for (; at < nObs && stepOf(ord[at]) == st; ++at) {
      const int o = ord[at];
      for (int k = 0; k < nSet; ++k) {
        for (int j = 0; j < nBase; ++j) seed[j] = cover[k][(size_t)o * nBase + j];
        seedJ(obsI[o], st, seed, mu[k]);
        for (int j = 0; j < nBase; ++j) lam[k][j] += seed[j];
      }
    }
    if (st == 0) break;
    stepK(st - 1, lam, mu);
    for (int k = 0; k < nSet; ++k) interior(st - 1, lam[k], mu[k]);
  }
}

// Fixed-seed route (rk4sSeededSweep, scalar callback): one cover set; runSet(obsI, cv, g)
// sweeps it into g (np)
template <class RunSet>
static void rk4sSeedFixedSet(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                             rk4sPairCtx *pc, RunSet &runSet) {
  std::vector<int> obsI;
  rxAdjVec cover;
  if (!rk4sSeedCover(op, ind, cSub, nBase, obsI, cover)) return;
  rk4sAdjSt &A = rk4sAdj();
  const bool pairs = A.pairNDir > 0, done = pc != NULL && pc->done;
  const int npr = pairs ? rk4sPairN(A.pairNDir) : 0;
  // the fixed-seed route's pair row (rxAdjPairFixedSet), NaN when this engine does not
  // cover the subject's pairs
  double *row = (pairs && cSub < A.pairNsub && A.pairOut.size() >= (size_t)(cSub + 1) * npr) ?
    A.pairOut.data() + (size_t)cSub * npr : NULL;
  if (row != NULL) std::fill(row, row + npr, done ? 0.0 : R_NaN);
  if (pc != NULL) { pc->row = done ? row : NULL; pc->lean = false; }
  std::vector<double> g(np, 0.0);
  runSet(obsI, cover, g);
  if (pc != NULL) pc->row = NULL;
  std::copy(g.begin(), g.end(), A.seedOut + (size_t)cSub * np);
  bool fin = true;   // a backward that could not walk leaves a non-finite gradient: the subject is not ok
  for (double v : g) fin = fin && std::isfinite(v);
  if (A.seedOk != NULL) A.seedOk[cSub] = fin;
}
template <class RunSet, class RunSets>
static void rk4sSeedKSets(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                          rk4sPairCtx *pc, RunSet &runSet, RunSets &runSets, bool merge);

// Seeded route of an engine whose own sweep runs one cover set per call: runSet(obsI, cv, g) sweeps the
// set cv (nObs x nBase) into g (np); the scalar callback gives one set, the K-set driver passes of
// sets, and with merge runSets(obsI, cvs, g) sweeps the sets without pairs together.  Sets ok[cSub].
template <class RunSet, class RunSets>
static void rk4sSeedRun(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                        rk4sPairCtx *pc, RunSet &runSet, RunSets &runSets, bool merge) {
  if (rk4sAdj().seedKFn == NULL) rk4sSeedFixedSet(op, ind, cSub, nBase, np, pc, runSet);
  else rk4sSeedKSets(op, ind, cSub, nBase, np, pc, runSet, runSets, merge);
}
// The seeded backward sweep of an engine.  stepT(n, lam, mu) transposes step n,
// seedJ(i, step, lam, mu) applies record i's coincident jumps to its seed,
// interior(n, lam, mu) the events inside step n, fin(lam, mu) the window-start IC.
// The seed callback's covectors are added at their observation's step (boundary[i], by
// record), and the sweep stops where the callback does: the scalar callback gives one
// cover set; the K-set driver passes of K sets over the one forward solve, each pass
// seeing the previous one's gradients and pair rows.  With delay() (dde.active) each
// observation gets its own sweep.
// pc: the engine's pair state.  The sweep points pc->row at the pair row of the set that
// carries the pairs (NULL in the others), sets pc->lean for a K-set set without pairs,
// and reads pc->done (the engine covers this subject's pair terms) and pc->outPairs
// (its output terms).  An engine without pairs passes NULL: its pair rows are NaN.
// One reset sweep from record i's step: its covector is in lam (mu accumulates), the window-start IC
// by fin.  The per-observation and the seeded route run this same sweep.
template <class StepT, class SeedJ, class Interior, class Fin>
static inline void rk4sSweepFrom(size_t from, int i, std::vector<double> &lam, std::vector<double> &mu, rk4s_dde &dde,
                                 const std::vector<rk4s_dose> &doses, StepT &stepT, SeedJ &seedJ, Interior &interior,
                                 Fin &fin) {
  seedJ(i, from, lam, mu);
  dde.beginSweep(from, lam);
  for (size_t nn = from; nn >= 1; --nn) {
    stepT(nn - 1, lam, mu); dde.applyStep(nn - 1, lam); interior(nn - 1, lam, mu);
  }
  dde.applyDoseJumps(mu, doses);
  fin(lam, mu);
}
struct rk4sNoBatch {};   // the engine transposes one set per call
template <class StepT, class SeedJ, class Interior, class Fin, class StepK = rk4sNoBatch>
static void rk4sSeededSweep(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, size_t nStep,
                            int nBase, int np, const std::vector<size_t> &boundary,
                            rk4s_dde &dde, const std::vector<rk4s_dose> &doses,
                            StepT stepT, SeedJ seedJ, Interior interior, Fin fin,
                            rk4sPairCtx *pc = NULL, StepK stepK = StepK()) {
  if (!rk4sSeedActive()) return;
  std::vector<double> lam(nBase), mu(np);
  // one reset sweep from record i's step, costate lam, mu accumulated
  auto sweep = [&](int i) { rk4sSweepFrom(boundary[i], i, lam, mu, dde, doses, stepT, seedJ, interior, fin); };
  // the sets' step transposes: the engine's batched one, or its single one set by set
  auto stepKf = [&](size_t n, std::vector<std::vector<double> > &l, std::vector<std::vector<double> > &m) {
    if constexpr (std::is_same<StepK, rk4sNoBatch>::value) { for (size_t k = 0; k < l.size(); ++k) stepT(n, l[k], m[k]); }
    else stepK(n, l, m);
  };
  // cover sets cv[k] (nObs x nBase) through one sweep (no delay()): their gradients into g (np each)
  auto runSets = [&](const std::vector<int> &obsI, const std::vector<const double *> &cv, double *g) {
    const size_t nSet = cv.size();
    std::vector<std::vector<double> > lamK(nSet, std::vector<double>(nBase)), muK(nSet, std::vector<double>(np));
    rk4sSeedMerged(nStep, nBase, np, boundary, obsI, cv, lamK, muK, stepKf, seedJ, interior);
    for (size_t k = 0; k < nSet; ++k) { fin(lamK[k], muK[k]); std::copy(muK[k].begin(), muK[k].end(), g + k * np); }
  };
  // one cover set into g (np)
  auto runSet = [&](const std::vector<int> &obsI, const rxAdjVec &cv, std::vector<double> &g) {
    if (dde.active) {
      std::fill(g.begin(), g.end(), 0.0);
      for (size_t o = 0; o < obsI.size(); ++o) {
        for (int j = 0; j < nBase; ++j) lam[j] = cv[o * nBase + j];
        for (int p = 0; p < np; ++p) mu[p] = 0.0;
        sweep(obsI[o]);
        for (int p = 0; p < np; ++p) g[p] += mu[p];
      }
    } else {
      runSets(obsI, std::vector<const double *>(1, cv.data()), g.data());
    }
  };
  rk4sSeedRun(op, ind, cSub, nBase, np, pc, runSet, runSets, !dde.active);
}
// The backward over a subject's observations, shared by every fill: with a seed set the one seeded
// sweep (rk4sSeededSweep), else for each observation record and base state k a reset sweep from the
// record's step with covector e_k, its gradient written to the rx__sens_ slot out[sensOff + k*np + p].
template <class StepT, class SeedJ, class Interior, class Fin, class StepK = rk4sNoBatch>
static void rk4sObsSweeps(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, size_t nStep, int nBase,
                          int np, int sensOff, const std::vector<size_t> &boundary, rk4s_dde &dde,
                          const std::vector<rk4s_dose> &doses, StepT stepT, SeedJ seedJ, Interior interior, Fin fin,
                          StepK stepK = StepK()) {
  if (rk4sAdj().pairNDir > 0) {
    // the one-step engines carry no pair state (pc = NULL below): refuse instead of returning NaN pair rows with ok = 1
    rk4sRefuse(op, ind, nBase, np, sensOff, "pair quadratures are not computed by this adjoint method");
    return;
  }
  if (rk4sSeedActive()) {
    rk4sSeededSweep(op, ind, cSub, nStep, nBase, np, boundary, dde, doses, stepT, seedJ, interior, fin, NULL, stepK);
    return;
  }
  std::vector<double> lam(nBase), mu(np);
  for (int i = 0; i < ind->n_all_times; ++i) {
    if (!isObs(getEvid(ind, ind->ix[i]))) continue;
    double *out = getSolve(i);
    for (int k = 0; k < nBase; ++k) {
      std::fill(lam.begin(), lam.end(), 0.0); lam[k] = 1.0;
      std::fill(mu.begin(), mu.end(), 0.0);
      rk4sSweepFrom(boundary[i], i, lam, mu, dde, doses, stepT, seedJ, interior, fin);
      for (int p = 0; p < np; ++p) out[sensOff + k * np + p] = mu[p];
    }
  }
}
// K-set driver: point the pair context at set k's zeroed pair row (pk) or none
static inline void rk4sSeedKPairRow(rk4sPairCtx *pc, bool pk, bool lean, int nOut, std::vector<double> &prow,
                                    std::vector<double> &porow, rxAdjVec &oseed) {
  if (pk) {
    std::fill(prow.begin(), prow.end(), 0.0);
    if (nOut && pc != NULL && pc->outPairs) {
      std::fill(porow.begin(), porow.end(), 0.0);
      pc->outPairs(oseed.data(), porow.data());
    }
  }
  if (pc != NULL) { pc->row = pk ? prow.data() : NULL; pc->lean = lean; }
}
// K-set driver: sweep one pass's K cover sets into grad (K x np); set pkSet (-1: none)
// fills the pair row.  Returns true when the pair row was filled
template <class RunSet>
static bool rk4sSeedKPass(int K, int pkSet, int pairSet, rk4sPairCtx *pc, int nOut, const std::vector<int> &obsI,
                          const rxAdjVec &cover, rxAdjVec &cv, std::vector<double> &g, std::vector<double> &grad,
                          std::vector<double> &prow, std::vector<double> &porow, rxAdjVec &oseed, RunSet &runSet) {
  const size_t len = cv.size(), np = g.size();
  for (int k = 0; k < K; ++k) {
    rk4sSeedKPairRow(pc, k == pkSet, k != pairSet, nOut, prow, porow, oseed);
    std::copy(cover.begin() + (size_t)k * len, cover.begin() + (size_t)(k + 1) * len, cv.begin());
    runSet(obsI, cv, g);
    std::copy(g.begin(), g.end(), grad.begin() + (size_t)k * np);
  }
  if (pc != NULL) { pc->row = NULL; pc->lean = false; }
  return pkSet >= 0 && pkSet < K;
}
// K-set driver without delay(): the set that carries the pairs (pkSet, -1: none) runs alone
// through runSet, the others share one sweep through runSets(obsI, cvs, g).  Returns true
// when the pair row was filled
template <class RunSet, class RunSets>
static bool rk4sSeedKPassMerged(int K, int pkSet, int pairSet, rk4sPairCtx *pc, int nOut,
                                const std::vector<int> &obsI, const rxAdjVec &cover, rxAdjVec &cv,
                                std::vector<double> &g, std::vector<double> &grad, std::vector<double> &prow,
                                std::vector<double> &porow, rxAdjVec &oseed, RunSet &runSet, RunSets &runSets) {
  const size_t len = cv.size(), np = g.size();
  const bool havePair = pkSet >= 0 && pkSet < K;
  if (havePair) {
    rk4sSeedKPairRow(pc, true, pkSet != pairSet, nOut, prow, porow, oseed);
    std::copy(cover.begin() + (size_t)pkSet * len, cover.begin() + (size_t)(pkSet + 1) * len, cv.begin());
    runSet(obsI, cv, g);
    std::copy(g.begin(), g.end(), grad.begin() + (size_t)pkSet * np);
  }
  std::vector<int> rest;
  std::vector<const double *> cvs;
  for (int k = 0; k < K; ++k) {
    if (k == pkSet) continue;
    rest.push_back(k);
    cvs.push_back(cover.data() + (size_t)k * len);
  }
  if (!rest.empty()) {
    if (pc != NULL) { pc->row = NULL; pc->lean = true; }
    std::vector<double> gs(rest.size() * np);
    runSets(obsI, cvs, gs.data());
    for (size_t r = 0; r < rest.size(); ++r) {
      std::copy(gs.begin() + r * np, gs.begin() + (r + 1) * np, grad.begin() + (size_t)rest[r] * np);
    }
  }
  if (pc != NULL) { pc->row = NULL; pc->lean = false; }
  return havePair;
}
static inline bool rk4sAllFinite(const std::vector<double> &x) {
  for (double v : x) {
    if (!std::isfinite(v)) return false;
  }
  return true;
}
// asks the K-set callback for the next pass's cover sets (at most kMax, the size cover was given)
static inline int rk4sSeedKAsk(rk4sAdjSt &A, int kMax, int cSub, int pass, int nPrev, std::vector<double> &grad,
                               bool havePair, std::vector<double> &prow, std::vector<double> &porow, int nOut,
                               int nObs, rxAdjVec &tObs, rxAdjVec &zObs, int neq, int nBase, int np,
                               rxAdjVec &cover, rxAdjVec &oseed, int *pairSet) {
  int K = A.seedKFn(cSub, pass, nPrev, nPrev ? grad.data() : NULL, havePair ? prow.data() : NULL,
                    havePair && nOut ? porow.data() : NULL, nObs, tObs.data(), zObs.data(), neq,
                    nBase, np, cover.data(), nOut ? oseed.data() : NULL, pairSet, A.seedKCtx);
  return K > kMax ? kMax : K;
}
// every one of the K sets with its pair row, one sweep
template <class RunSets>
static inline void rk4sSeedKAllPairs(int K, int nObs, int nBase, int nOut, rk4sPairCtx *pc,
                                     const std::vector<int> &obsI, rxAdjVec &cover, rxAdjVec &oseed,
                                     std::vector<double> &prow, std::vector<double> &grad, RunSets &runSets) {
  std::vector<const double *> cvs(K);
  for (int k = 0; k < K; ++k) cvs[k] = cover.data() + (size_t)k * nObs * nBase;
  std::fill(prow.begin(), prow.end(), 0.0);
  pc->row = prow.data(); pc->oseed = nOut ? oseed.data() : NULL;
  runSets(obsI, cvs, grad.data());
  pc->row = NULL;
}
// one pass of K cover sets (rk4sSeedKSets); true when a pair row was formed
template <class RunSet, class RunSets>
static bool rk4sSeedKRunPass(int K, int pkSet, int pairSet, bool all, bool merge, int nObs, int nBase, int nOut,
                             rk4sPairCtx *pc, const std::vector<int> &obsI, rxAdjVec &cover, rxAdjVec &cv,
                             rxAdjVec &oseed, std::vector<double> &g, std::vector<double> &grad,
                             std::vector<double> &prow, std::vector<double> &porow, RunSet &runSet, RunSets &runSets) {
  if (!all) {
    // the set that carries the pairs runs alone; without delay() the others share one sweep
    if (merge) return rk4sSeedKPassMerged(K, pkSet, pairSet, pc, nOut, obsI, cover, cv, g, grad, prow, porow, oseed, runSet, runSets);
    return rk4sSeedKPass(K, pkSet, pairSet, pc, nOut, obsI, cover, cv, g, grad, prow, porow, oseed, runSet);
  }
  pc->oseed = nOut ? oseed.data() : NULL;   // (an engine that forms covers from output seeds reads them in every pass)
  bool havePair = true;
  if (pairSet == -2) {   // every set with its pair row, one sweep
    rk4sSeedKAllPairs(K, nObs, nBase, nOut, pc, obsI, cover, oseed, prow, grad, runSets);
  } else {
    havePair = rk4sSeedKRunPass(K, pkSet, pairSet, false, merge, nObs, nBase, nOut, pc, obsI, cover, cv, oseed,
                                g, grad, prow, porow, runSet, runSets);
  }
  pc->oseed = NULL;
  return havePair;
}
// The covers and explicit parameter terms of the K sets' output seeds (nObs x nOut each) at the observations:
// sum_o seed_o dG_o/d(state, parameter), the companion's output gradients (rk4sSpCover, lsoda_adjoint.cpp).  false when
// the engine holds no companion.
extern "C" int rk4sSpCover(int rec, double t, const double *z, const double *seed, double *cov, double *mu);
static bool rk4sSeedOutCover(int K, int nObs, int nBase, int np, int neq, const std::vector<int> &obsI,
                             const rxAdjVec &tObs, const rxAdjVec &zObs, const rxAdjVec &oseed, int nOut,
                             rxAdjVec &cover, rxAdjVec &exMu) {
  std::fill(exMu.begin(), exMu.begin() + (size_t)K * np, 0.0);
  for (int k = 0; k < K; ++k)
    for (int o = 0; o < nObs; ++o) {
      if (!rk4sSpCover(obsI[o], tObs[o], &zObs[(size_t)o * neq], &oseed[((size_t)k * nObs + o) * nOut],
                       &cover[((size_t)k * nObs + o) * nBase], &exMu[(size_t)k * np])) return false;
    }
  return true;
}
// outCov: form the output seeds' covers (rk4sSeedOutCover); false, with a warning, when the engine cannot
static bool rk4sSeedOutCoverOk(bool outCov, int id, int K, int nObs, int nBase, int np, int neq,
                               const std::vector<int> &obsI, const rxAdjVec &tObs, const rxAdjVec &zObs,
                               const rxAdjVec &oseed, int nOut, rxAdjVec &cover, rxAdjVec &exMu) {
  if (!outCov || rk4sSeedOutCover(K, nObs, nBase, np, neq, obsI, tObs, zObs, oseed, nOut, cover, exMu)) return true;
  rxSolveWarnPush(id, "adjoint sensitivities declined: output seeds need the Jacobian companion with its output gradients");
  return false;
}
// outCov: add the output seeds' explicit parameter terms exMu to the K sets' gradients
static inline void rk4sSeedAddExMu(bool outCov, std::vector<double> &grad, const rxAdjVec &exMu, int K, int np) {
  if (!outCov) return;
  for (size_t q = 0; q < (size_t)K * np; ++q) grad[q] += exMu[q];
}
// K-set driver (rk4sSeededSweep): passes of cover sets over the one forward solve until
// the callback stops; runSet(obsI, cv, g) sweeps one cover set into g (np), and with merge
// (no delay()) runSets sweeps the sets without pairs together
// The pair / output-seed mode of one rk4sSeedKSets call
struct rk4sSeedKMode {
  bool pairs, done, all, outCov;
  int npr, nOut;
};
static inline rk4sSeedKMode rk4sSeedKModeOf(const rk4sAdjSt &A, const rk4sPairCtx *pc) {
  rk4sSeedKMode m;
  m.pairs = A.pairNDir > 0;
  m.done = pc != NULL && pc->done;
  m.npr = m.pairs ? rk4sPairN(A.pairNDir) : 0;
  m.all = (m.pairs || A.pairSeedCover) && pc != NULL && pc->all;
  // an engine without pair state (the one-step engines) forms the covers of output seeds itself (rk4sSpCover)
  m.outCov = pc == NULL && A.pairSeedCover && A.pairNOut > 0 && !m.pairs;
  m.nOut = (m.pairs || m.all || m.outCov) ? A.pairNOut : 0;
  return m;
}
template <class RunSet, class RunSets>
static void rk4sSeedKSets(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                          rk4sPairCtx *pc, RunSet &runSet, RunSets &runSets, bool merge) {
  std::vector<int> obsI;
  rxAdjVec tObs, zObs;
  rk4sObsData(op, ind, obsI, tObs, zObs);
  rk4sAdjSt &A = rk4sAdj();
  const rk4sSeedKMode md = rk4sSeedKModeOf(A, pc);
  const bool pairs = md.pairs, done = md.done, all = md.all, outCov = md.outCov;
  const int npr = md.npr, nOut = md.nOut;
  const int nObs = (int)obsI.size(), neq = rxEffNeq(ind, op), kMax = A.seedKMax;
  // the output seeds cover the set: an engine that cannot apply them would return the cover's gradient alone (also
  // for output seeds without pairs, rxode2AdjPairSet(nDir = 0, hess = 2); outCov: the engine applies those)
  if (A.pairSeedCover && !all && !outCov) return;
  // (a callback may fill every set's seeds and pair rows, pairSet -2, whether or not the engine takes them)
  const int kAll = (pairs || all || outCov) ? kMax : 1;
  rxAdjVec cover((size_t)kMax * nObs * nBase), cv((size_t)nObs * nBase), oseed((size_t)kAll * nObs * nOut);
  rxAdjVec exMu((size_t)(outCov ? kMax : 0) * np);   // the output seeds' explicit parameter terms, per set
  std::vector<double> grad, g(np), prow((size_t)kAll * npr), porow(npr);
  int nPrev = 0;
  bool havePair = false;
  for (int pass = 0;; ++pass) {
    int pairSet = -1;
    std::fill(cover.begin(), cover.end(), 0.0);
    std::fill(oseed.begin(), oseed.end(), 0.0);
    const int K = rk4sSeedKAsk(A, kMax, cSub, pass, nPrev, grad, havePair, prow, porow, nOut, nObs, tObs, zObs,
                               neq, nBase, np, cover, oseed, &pairSet);
    if (K <= 0) break;
    rxMemAssign(adjointSweep, grad, (size_t)K * np, 0.0);
    const int pkSet = pairs && done ? pairSet : -1;
    // declined: the subject stays not ok (the callback is not told)
    if (!rk4sSeedOutCoverOk(outCov, ind->id, K, nObs, nBase, np, neq, obsI, tObs, zObs, oseed, nOut, cover, exMu)) break;
    havePair = rk4sSeedKRunPass(K, pkSet, pairSet, all, merge, nObs, nBase, nOut, pc, obsI, cover, cv, oseed,
                                g, grad, prow, porow, runSet, runSets);
    rk4sSeedAddExMu(outCov, grad, exMu, K, np);
    // a pass with a non-finite gradient (a backward that could not walk) stops here: the callback is not told
    if (!rk4sAllFinite(grad)) break;
    nPrev = K;
  }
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
  // op_global, not getRxSolve_(), which writes rx_global from the solver threads; a thread with its own
  // layout (rxode2AdjLayoutSwap) solves with that layout's np
  const rk4sAdjSt *ts = rk4sAdjMine();
  if ((ts != NULL && ts->layOn ? ts->lay[2] : op_global.adjNp) != _rxAdjSeedFixedNp) return 1;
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

// R helpers of the test hooks: an element of a list by name
static SEXP rk4sTlsEl(SEXP l, const char *nm) {
  SEXP n = Rf_getAttrib(l, R_NamesSymbol);
  for (int i = 0; i < Rf_length(l); ++i) if (!strcmp(CHAR(STRING_ELT(n, i)), nm)) return VECTOR_ELT(l, i);
  return R_NilValue;
}

static SEXP rk4sRowMat(rxProtect &pr, const double *x, int nr, int nc) {
  SEXP g = pr.protect(Rf_allocMatrix(REALSXP, nr, nc));
  for (int i = 0; i < nr; ++i) for (int k = 0; k < nc; ++k) REAL(g)[i + (size_t)k * nr] = x[(size_t)i * nc + k];
  return g;
}
static SEXP rk4sVecList(rxProtect &pr, const std::vector<std::vector<double> > &v) {
  SEXP r = pr.protect(Rf_allocVector(VECSXP, (R_xlen_t)v.size()));
  for (size_t i = 0; i < v.size(); ++i) {
    // set into the protected list at once: no protect per element
    SET_VECTOR_ELT(r, i, Rf_allocVector(REALSXP, (R_xlen_t)v[i].size()));
    std::copy(v[i].begin(), v[i].end(), REAL(VECTOR_ELT(r, i)));
  }
  return r;
}
static SEXP rk4sIntVec(rxProtect &pr, const std::vector<int> &v) {
  SEXP r = pr.protect(Rf_allocVector(INTSXP, (R_xlen_t)v.size()));
  std::copy(v.begin(), v.end(), INTEGER(r));
  return r;
}
static SEXP rk4sNamedList(rxProtect &pr, int n, const char **nm, const SEXP *x) {
  SEXP r = pr.protect(Rf_allocVector(VECSXP, n)), s = pr.protect(Rf_allocVector(STRSXP, n));
  for (int i = 0; i < n; ++i) { SET_VECTOR_ELT(r, i, x[i]); SET_STRING_ELT(s, i, Rf_mkChar(nm[i])); }
  Rf_setAttrib(r, R_NamesSymbol, s);
  return r;
}
// .Call entries of the companion setters (.rxAdjointSeeded); rxAdjVjpSetModel returns
// the subjects reversed through the companion since the last call
extern "C" SEXP _rxode2_rxAdjVjpSetModel(SEXP trans, SEXP nS) {
  rxode2AdjVjpSetModel(trans, Rf_asInteger(nS));
  return Rf_ScalarInteger((int)_rxAdjVjpUsed.exchange(0));
}
extern "C" SEXP _rxode2_rxAdjVjpLeanSetModel(SEXP trans, SEXP nS) {
  rxode2AdjVjpLeanSet(rk4sCompDydt(trans), Rf_asInteger(nS));
  return R_NilValue;
}
extern "C" SEXP _rxode2_rxAdjJacSetModel(SEXP trans, SEXP nS, SEXP row, SEXP col) {
  rxode2AdjJacSet(rk4sCompDydt(trans), Rf_asInteger(nS), Rf_length(row), INTEGER(row), INTEGER(col));
  return R_NilValue;
}
// val: the entries' companion states; h2: 4 x nH (row, u, r, state); dim = c(nb, nh, nOut, dep)
extern "C" SEXP _rxode2_rxAdjJac2SetModel(SEXP val, SEXP h2, SEXP dim) {
  if (Rf_length(dim) < 4) (Rf_error)("the second-derivative block needs 4 dimensions");
  if (Rf_length(val) && (size_t)Rf_length(val) != rk4sAdj().jacRow.size())
    (Rf_error)("`jac$val` needs one entry per Jacobian entry (%d), not %d", (int)rk4sAdj().jacRow.size(),
               Rf_length(val));
  if (Rf_length(h2) % 4 != 0) (Rf_error)("the second-derivative block needs 4 integers per entry");
  const int *d = INTEGER(dim);
  rxode2AdjJac2Set(Rf_length(val) ? INTEGER(val) : NULL, Rf_length(h2) / 4, Rf_length(h2) ? INTEGER(h2) : NULL, d[0], d[1], d[2], d[3]);
  return R_NilValue;
}
extern "C" SEXP _rxode2_rxAdjVjpPairXSetModel(SEXP trans, SEXP nS, SEXP hbS) {
  rxode2AdjVjpPairXSet(rk4sCompDydt(trans), Rf_asInteger(nS), Rf_asInteger(hbS));
  return R_NilValue;
}
// R-level K-set hook (.rxAdjointSeeded(passes = )): fixed covers per pass and set;
// results by (pass, set, subject)
static std::vector<double> _rxAdjKFixCov, _rxAdjKFixSeed, _rxAdjKFixGrad, _rxAdjKFixPair, _rxAdjKFixPairOut;
static std::vector<int> _rxAdjKFixK, _rxAdjKFixKoff, _rxAdjKFixPairSet, _rxAdjKFixOff, _rxAdjKFixOk, _rxAdjKFixNObs;
static int _rxAdjKFixNp = 0, _rxAdjKFixNb = 0, _rxAdjKFixNOut = 0, _rxAdjKFixNpr = 0;
// per subject diagnostics of the liblsodaadj reversal (RXADJ_NINFO columns, see lsoda_adjoint.cpp), NaN until written
#define RXADJ_NINFO 8
static std::vector<double> _rxAdjKFixInfo;
static inline double *rxAdjKFixInfoRow(int cSub) { return (cSub >= 0 && (size_t)(cSub + 1) * RXADJ_NINFO <= _rxAdjKFixInfo.size()) ? &_rxAdjKFixInfo[(size_t)cSub * RXADJ_NINFO] : NULL; }
static std::vector<double> _rxAdjKFixPairK;   // pair rows by (pass set, subject) of the passes with pairSet = -2
static bool _rxAdjKFixSeedBad = false;   // output seeds were given but not at a usable size
// keep subject cSub's results of pass p0 (gradients, pair terms)
static void rxAdjKFixStore(int cSub, int p0, int nPrev, const double *grad, const double *pair,
                           const double *pairOut, int np, int nsub) {
  for (int k = 0; k < nPrev && k < _rxAdjKFixK[p0]; ++k)
    std::copy(grad + (size_t)k * np, grad + (size_t)(k + 1) * np,
              _rxAdjKFixGrad.begin() + ((size_t)(_rxAdjKFixKoff[p0] + k) * nsub + cSub) * np);
  if (pair && _rxAdjKFixNpr && _rxAdjKFixPairSet[p0] == -2) {
    for (int k = 0; k < nPrev && k < _rxAdjKFixK[p0]; ++k)
      std::copy(pair + (size_t)k * _rxAdjKFixNpr, pair + (size_t)(k + 1) * _rxAdjKFixNpr,
                _rxAdjKFixPairK.begin() + ((size_t)(_rxAdjKFixKoff[p0] + k) * nsub + cSub) * _rxAdjKFixNpr);
    return;
  }
  if (pair && _rxAdjKFixNpr) std::copy(pair, pair + _rxAdjKFixNpr, _rxAdjKFixPair.begin() + (size_t)cSub * _rxAdjKFixNpr);
  if (pairOut && _rxAdjKFixNpr)
    std::copy(pairOut, pairOut + _rxAdjKFixNpr, _rxAdjKFixPairOut.begin() + (size_t)cSub * _rxAdjKFixNpr);
}
// outSeed holds nObs x the pair configuration's nOut (rk4sSeededSweep); -1 on a mismatch
static int rxAdjKFixCopySeed(int off, int nObs, double *outSeed) {
  if (_rxAdjKFixSeed.empty()) return 0;
  if (_rxAdjKFixNOut != rk4sAdj().pairNOut) return -1;
  // data() + n, not &v[n]: the last subject's end offset equals size(), which operator[] rejects under _GLIBCXX_ASSERTIONS
  const double *seed = _rxAdjKFixSeed.data();
  std::copy(seed + (size_t)off * _rxAdjKFixNOut, seed + (size_t)(off + nObs) * _rxAdjKFixNOut, outSeed);
  return 0;
}
// pass's K cover sets of the subject rows [off, off + nObs) into cover (set-major)
static void rxAdjKFixCopyCovers(int pass, int K, int off, int nObs, int nBase, int tot, double *cover) {
  for (int k = 0; k < K; ++k) {
    const double *src = _rxAdjKFixCov.data() + ((size_t)(_rxAdjKFixKoff[pass] + k) * tot + off) * nBase;   // data() + n: a subject without observations in the last set starts at size()
    std::copy(src, src + (size_t)nObs * nBase, cover + (size_t)k * nObs * nBase);
  }
}
// pass's K output-seed sets (every set with its pair row), set-major like the covers; -1 on a size mismatch
static int rxAdjKFixCopyAllSeeds(int pass, int K, int off, int nObs, int tot, double *outSeed) {
  const int nO = rk4sAdj().pairNOut, nPass = (int)_rxAdjKFixK.size();
  if (_rxAdjKFixSeed.empty()) return _rxAdjKFixSeedBad ? -1 : 0;   // none given: zero seeds (outSeed is zeroed)
  if (_rxAdjKFixSeed.size() != (size_t)(_rxAdjKFixKoff[nPass - 1] + _rxAdjKFixK[nPass - 1]) * tot * nO) return -1;
  for (int k = 0; k < K; ++k) {
    const double *src = _rxAdjKFixSeed.data() + ((size_t)(_rxAdjKFixKoff[pass] + k) * tot + off) * nO;
    std::copy(src, src + (size_t)nObs * nO, outSeed + (size_t)k * nObs * nO);
  }
  return 0;
}
static int rxAdjSeedKFixedFn(int cSub, int pass, int nPrev, const double *grad, const double *pair,
                             const double *pairOut, int nObs, const double *tObs, const double *zObs,
                             int neq, int nBase, int np, double *cover, double *outSeed, int *pairSet,
                             void *ctx) {
  (void)tObs; (void)zObs; (void)neq; (void)ctx;
  const int nsub = (int)_rxAdjKFixOk.size(), nPass = (int)_rxAdjKFixK.size();
  if (cSub < 0 || cSub >= nsub || np != _rxAdjKFixNp || nBase != _rxAdjKFixNb) return -1;
  const int off = _rxAdjKFixOff[cSub];
  if (pass == 0) {
    _rxAdjKFixNObs[cSub] = nObs;
    if (nObs != _rxAdjKFixOff[cSub + 1] - off) return -1;
  } else {
    rxAdjKFixStore(cSub, pass - 1, nPrev, grad, pair, pairOut, np, nsub);
  }
  if (pass >= nPass) { _rxAdjKFixOk[cSub] = 1; return 0; }   // every pass done (a declined solve stops before)
  const int K = _rxAdjKFixK[pass], tot = _rxAdjKFixOff[nsub];
  rxAdjKFixCopyCovers(pass, K, off, nObs, nBase, tot, cover);
  *pairSet = _rxAdjKFixPairSet[pass];
  if (outSeed && *pairSet == -2) return rxAdjKFixCopyAllSeeds(pass, K, off, nObs, tot, outSeed) < 0 ? -1 : K;
  if (outSeed && *pairSet >= 0 && rxAdjKFixCopySeed(off, nObs, outSeed) < 0) return -1;
  return K;
}
// fills _rxAdjKFixKoff (first set of each pass); returns the set count, kMax the largest K
static int rxAdjKFixSetKoff(int nPass, int *kMax) {
  rxMemAssign(adjointSweep, _rxAdjKFixKoff, nPass, 0);
  int nSet = 0;
  for (int p = 0; p < nPass; ++p) {
    _rxAdjKFixKoff[p] = nSet;
    nSet += _rxAdjKFixK[p];
    if (_rxAdjKFixK[p] > *kMax) *kMax = _rxAdjKFixK[p];
  }
  return nSet;
}
// the seeds fill the driver's nObs x nOut buffer: kept only at that width (one set or every set)
static void rxAdjKFixSetSeed(SEXP seedS, int tot, int nSet, int nOut) {
  _rxAdjKFixSeed.clear(); _rxAdjKFixNOut = 0; _rxAdjKFixSeedBad = false;
  if (Rf_isNull(seedS) || nOut <= 0) return;
  const R_xlen_t len = Rf_xlength(seedS), one = (R_xlen_t)tot * nOut;
  if (len != one && len != (R_xlen_t)nSet * one) { _rxAdjKFixSeedBad = true; return; }
  rxMemAssign(adjointSweep, _rxAdjKFixSeed, REAL(seedS), REAL(seedS) + len);
  _rxAdjKFixNOut = nOut;
}
// coverS: flat covers, set-major over all passes, each set tot x nBase rows (subjects
// stacked); kS sets per pass; offS subject row offsets (nsub + 1); pairSetS per pass (-1
// none); seedS output seeds (tot x nOut) of the pair set or NULL
extern "C" SEXP _rxode2_rxAdjSeedKFixedSet(SEXP coverS, SEXP kS, SEXP offS, SEXP npS, SEXP pairSetS, SEXP seedS) {
  rxode2AdjSeedKSet(NULL, NULL, 0);   // off until the new buffers are consistent (an error below leaves it off)
  const int nPass = Rf_length(kS), nsub = Rf_length(offS) - 1, np = Rf_asInteger(npS);
  if (nPass <= 0 || nsub <= 0 || Rf_length(pairSetS) != nPass) Rf_error("bad K-set covers");
  rxMemAssign(adjointSweep, _rxAdjKFixK, INTEGER(kS), INTEGER(kS) + nPass);
  int kMax = 1;
  const int nSet = rxAdjKFixSetKoff(nPass, &kMax);
  rxMemAssign(adjointSweep, _rxAdjKFixOff, INTEGER(offS), INTEGER(offS) + nsub + 1);
  const int tot = _rxAdjKFixOff[nsub];
  if (tot <= 0 || nSet <= 0 || Rf_xlength(coverS) % ((R_xlen_t)nSet * tot) != 0) Rf_error("bad K-set cover size");
  _rxAdjKFixNb = (int)(Rf_xlength(coverS) / ((R_xlen_t)nSet * tot));
  rxMemAssign(adjointSweep, _rxAdjKFixCov, REAL(coverS), REAL(coverS) + Rf_xlength(coverS));
  rxMemAssign(adjointSweep, _rxAdjKFixPairSet, INTEGER(pairSetS), INTEGER(pairSetS) + nPass);
  _rxAdjKFixNp = np;
  const rk4sAdjSt &A = rk4sAdj();
  rxAdjKFixSetSeed(seedS, tot, nSet, A.pairNOut);
  _rxAdjKFixNpr = A.pairNDir > 0 ? rk4sPairN(A.pairNDir) : 0;
  rxMemAssign(adjointSweep, _rxAdjKFixGrad, (size_t)nSet * nsub * np, R_NaN);
  rxMemAssign(adjointSweep, _rxAdjKFixPair, (size_t)nsub * _rxAdjKFixNpr, R_NaN);
  rxMemAssign(adjointSweep, _rxAdjKFixPairOut, (size_t)nsub * _rxAdjKFixNpr, R_NaN);
  rxMemAssign(adjointSweep, _rxAdjKFixPairK, (size_t)nSet * nsub * _rxAdjKFixNpr, R_NaN);
  rxMemAssign(adjointSweep, _rxAdjKFixOk, nsub, 0);
  rxMemAssign(adjointSweep, _rxAdjKFixInfo, (size_t)nsub * RXADJ_NINFO, R_NaN);
  rxMemAssign(adjointSweep, _rxAdjKFixNObs, nsub, -1);
  rxode2AdjSeedKSet(rxAdjSeedKFixedFn, NULL, kMax);
  return R_NilValue;
}
// list(grad = flat (set, subject, np), pair, pairOut = nsub x npr, ok, nObs); turns the K-set
// driver off
extern "C" SEXP _rxode2_rxAdjSeedKFixedGet(void) {
  rxProtect rx_protect;
  rxode2AdjSeedKSet(NULL, NULL, 0);
  const int nsub = (int)_rxAdjKFixOk.size(), npr = _rxAdjKFixNpr;
  SEXP g = rx_protect.protect(Rf_allocVector(REALSXP, (R_xlen_t)_rxAdjKFixGrad.size()));
  std::copy(_rxAdjKFixGrad.begin(), _rxAdjKFixGrad.end(), REAL(g));
  SEXP pk = rx_protect.protect(Rf_allocVector(REALSXP, (R_xlen_t)_rxAdjKFixPairK.size()));
  std::copy(_rxAdjKFixPairK.begin(), _rxAdjKFixPairK.end(), REAL(pk));
  SEXP x[7] = {g, rk4sRowMat(rx_protect, _rxAdjKFixPair.data(), nsub, npr),
               rk4sRowMat(rx_protect, _rxAdjKFixPairOut.data(), nsub, npr), rk4sIntVec(rx_protect, _rxAdjKFixOk),
               rk4sIntVec(rx_protect, _rxAdjKFixNObs), rk4sRowMat(rx_protect, _rxAdjKFixInfo.data(), nsub, RXADJ_NINFO), pk};
  const char *nm[7] = {"grad", "pair", "pairOut", "ok", "nObs", "info", "pairK"};
  SEXP ret = rk4sNamedList(rx_protect, 7, nm, x);
  _rxAdjKFixPairK.clear();

  _rxAdjKFixCov.clear(); _rxAdjKFixSeed.clear(); _rxAdjKFixGrad.clear(); _rxAdjKFixPair.clear();
  _rxAdjKFixPairOut.clear(); _rxAdjKFixOk.clear(); _rxAdjKFixNObs.clear(); _rxAdjKFixInfo.clear();
  return ret;
}
// A-posteriori check of the liblsodaadj reversal (.rxAdjointSeeded(check = )): chkTan nE x nBase (column-major) 0-based recorded-state
// index of the tangent dx_c/deta_l of the forward solve (-1 none; the column c is the x state), chkPar the parameter index of eta_l.
// Read-only during a solve.  NULL clears it.
// rxode2AdjCheckStat(): the outcome of every subject of the last seeded solve (cleared when a driver is set): status[i] is 0 for
// a subject that needed no check, else 1 verified, 2 failed, 3 needed it with no check information, 4 returned unverified
// (check = FALSE).  Returns the number of subjects that needed it.
extern "C" int rxode2AdjCheckStat(int nsub, int *status) {
  int n = 0;
  for (int i = 0; i < nsub; ++i) status[i] = 0;
  for (std::map<int, int>::const_iterator it = _rxAdjChkStat.begin(); it != _rxAdjChkStat.end(); ++it) {
    if (it->second > 0) ++n;
    if (it->first >= 0 && it->first < nsub) status[it->first] = it->second;
  }
  return n;
}
extern "C" SEXP _rxode2_rxAdjLsCheckStat(SEXP nsubS) {
  const int nsub = Rf_asInteger(nsubS);
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(INTSXP, nsub > 0 ? nsub : 0));
  if (nsub > 0) rxode2AdjCheckStat(nsub, INTEGER(r));
  return r;
}
static std::vector<int> _rxAdjChkTan, _rxAdjChkPar;
static int _rxAdjChkNE = 0, _rxAdjChkNB = 0, _rxAdjChkRaw = 0;   // _rxAdjChkRaw: check = FALSE, the unverified values are returned
// The same, for a C caller (slot 138): tan[l + nE * c] as above, nB recorded states; tan NULL clears it
extern "C" void rxode2AdjCheckSet(const int *tan, const int *par, int nE, int nB) {
  _rxAdjChkTan.clear(); _rxAdjChkPar.clear(); _rxAdjChkNE = 0; _rxAdjChkNB = 0; _rxAdjChkRaw = 0;
  if (tan == NULL || par == NULL || nE <= 0 || nB <= 0) return;
  _rxAdjChkNE = nE; _rxAdjChkNB = nB;
  rxMemAssign(adjointSweep, _rxAdjChkTan, tan, tan + (size_t)nE * nB);
  rxMemAssign(adjointSweep, _rxAdjChkPar, par, par + nE);
}
extern "C" SEXP _rxode2_rxAdjLsCheckSet(SEXP tanS, SEXP parS) {
  _rxAdjChkTan.clear(); _rxAdjChkPar.clear(); _rxAdjChkNE = 0; _rxAdjChkNB = 0; _rxAdjChkRaw = 0;
  if (Rf_isLogical(tanS) && Rf_length(tanS) == 1 && LOGICAL(tanS)[0] == 0) { _rxAdjChkRaw = 1; return R_NilValue; }
  if (Rf_isNull(tanS) || Rf_isNull(parS)) return R_NilValue;
  const int nE = Rf_length(parS);
  if (nE <= 0 || Rf_length(tanS) % nE != 0) Rf_error("bad check map");
  _rxAdjChkNE = nE; _rxAdjChkNB = Rf_length(tanS) / nE;
  rxMemAssign(adjointSweep, _rxAdjChkTan, INTEGER(tanS), INTEGER(tanS) + Rf_length(tanS));   // [l + nE * c]
  rxMemAssign(adjointSweep, _rxAdjChkPar, INTEGER(parS), INTEGER(parS) + nE);
  return R_NilValue;
}
// the declared blocks of the base states (nBlk x nBase, -1: no copy) for .rxAdjointSeeded(jac = list(blk = )), after its
// pairs; NULL clears them
extern "C" SEXP _rxode2_rxAdjBlkSet(SEXP blkS) {
  if (Rf_isNull(blkS)) { rxode2AdjPairSet(NULL, NULL, NULL, 0, 0, 0, 0, 0, 3); return R_NilValue; }
  const int nBlk = Rf_nrows(blkS), nBase = Rf_ncols(blkS), *t = INTEGER(blkS);
  std::vector<int> tan((size_t)nBlk * nBase);
  for (int b = 0; b < nBlk; ++b) for (int c = 0; c < nBase; ++c) tan[(size_t)b * nBase + c] = t[b + c * nBlk];
  rxode2AdjPairSet(tan.data(), NULL, NULL, nBlk, nBase, nBase, 0, 0, 3);
  return R_NilValue;
}
// The per-subject observation offsets, the NaN output-Jacobian rows and the output seeds of the R-level pair hook
static void rxAdjPairFixedOut(rk4sAdjSt &A, int nsub, int nOut, int nDir, SEXP nObsS, SEXP seedS) {
  rxMemAssign(adjointSweep, A.pairNObs, INTEGER(nObsS), INTEGER(nObsS) + nsub);
  rxMemAssign(adjointSweep, A.pairOff, nsub + 1, 0);
  for (int i = 0; i < nsub; ++i) A.pairOff[i + 1] = A.pairOff[i] + (size_t)A.pairNObs[i];
  const size_t tot = A.pairOff[nsub];
  rxMemAssign(adjointSweep, A.pairJdot, tot * nOut * nDir, R_NaN);
  if (!Rf_isNull(seedS) && (size_t)Rf_length(seedS) == tot * nOut) {
    rxMemAssign(adjointSweep, A.pairSeed, REAL(seedS), REAL(seedS) + Rf_length(seedS));
    rxMemAssign(adjointSweep, A.pairPOut, A.pairOut.size(), R_NaN);
  }
}
// The R-level pair hook asks for output seeds only (no pair directions, hess = 2, outputs present)
static inline bool rxAdjPairSeedsOnly(int nDir, int nsub, SEXP dimS) {
  return nDir == 0 && nsub > 0 && Rf_length(dimS) == 4 && INTEGER(dimS)[3] == 2 && INTEGER(dimS)[2] > 0;
}
// R-level pair hook (.rxAdjointSeeded(pairs = )): tan nDir x nBase (column-major) 0-based
// recorded-state indices, -1 none; dimS = c(nRec, nh, nOut, hess); nObsS per subject;
// seedS the flat output seeds (subjects stacked, nObs x nOut row-major) or NULL.  The
// rows start NaN.
extern "C" SEXP _rxode2_rxAdjPairFixedSet(SEXP tanS, SEXP parS, SEXP dimS, SEXP nsubS, SEXP nObsS, SEXP seedS) {
  const int nDir = Rf_length(parS), nsub = Rf_asInteger(nsubS);
  rk4sAdjSt &A = rk4sAdj();
  rk4sPairOff(A);
  if (rxAdjPairSeedsOnly(nDir, nsub, dimS)) {
    // output seeds only: no pair rows, the K sets' covers come from the seeds (rxode2AdjPairSet with nDir = 0, hess = 2)
    rxode2AdjPairSet(NULL, NULL, NULL, 0, INTEGER(dimS)[0], INTEGER(dimS)[0], 0, INTEGER(dimS)[2], 2);
    return R_NilValue;
  }
  if (nDir <= 0 || nsub <= 0 || Rf_length(tanS) % nDir != 0 || Rf_length(dimS) != 4) return R_NilValue;
  const int nBase = Rf_length(tanS) / nDir;
  const int *t = INTEGER(tanS), *dm = INTEGER(dimS);
  if (nBase <= 0 || dm[1] < 0 || dm[2] < 0) return R_NilValue;
  std::vector<int> tan((size_t)nDir * nBase);
  for (int b = 0; b < nDir; ++b)
    for (int c = 0; c < nBase; ++c) tan[(size_t)b * nBase + c] = t[b + c * nDir];
  rxode2AdjPairSet(tan.data(), INTEGER(parS), NULL, nDir, nBase, dm[0], dm[1], dm[2], dm[3]);
  A.pairNsub = nsub;
  const int npr = rk4sPairN(nDir);
  rxMemAssign(adjointSweep, A.pairOut, (size_t)nsub * npr, R_NaN);
  if (dm[2] > 0 && Rf_length(nObsS) == nsub) rxAdjPairFixedOut(A, nsub, dm[2], nDir, nObsS, seedS);
  return R_NilValue;
}
// list(pair = nsub x npairs, pairOut (NULL without seeds), jdot (per subject, NULL
// without outputs)); turns pair mode off
extern "C" SEXP _rxode2_rxAdjPairFixedGet(void) {
  rxProtect rx_protect;
  rk4sAdjSt &A = rk4sAdj();
  const int nsub = A.pairNDir > 0 ? A.pairNsub : 0, npr = nsub ? rk4sPairN(A.pairNDir) : 0;
  SEXP x[3] = {rk4sRowMat(rx_protect, A.pairOut.data(), nsub, npr), R_NilValue, R_NilValue};
  if (!A.pairPOut.empty()) x[1] = rk4sRowMat(rx_protect, A.pairPOut.data(), nsub, npr);
  if (!A.pairJdot.empty() && (int)A.pairNObs.size() == nsub && nsub > 0) {
    const size_t per = A.pairJdot.size() / A.pairOff[nsub];
    std::vector<std::vector<double> > jd(nsub);
    for (int i = 0; i < nsub; ++i)
      rxMemAssign(adjointSweep, jd[i], A.pairJdot.begin() + A.pairOff[i] * per, A.pairJdot.begin() + A.pairOff[i + 1] * per);
    x[2] = rk4sVecList(rx_protect, jd);
  }
  const char *nm[3] = {"pair", "pairOut", "jdot"};
  SEXP ret = rk4sNamedList(rx_protect, 3, nm, x);
  rk4sPairOff(A);
  return ret;
}
// R-level hook (.rxAdjointOutHvp): the companion's output block, JVP and HVP at each
// observation at fixed (wy, wp, v), no reverse sweep; per observation ojv, ohvY, ohvP,
// y, J, Oy, Op
static std::vector<double> _rxAdjOutFixedW;                 // wy (nBase), wp (nh), v (nBase)
static std::vector<std::vector<double> > _rxAdjOutFixedRes;
static int _rxAdjOutFixedDim[4] = {0, 0, 0, 0};             // nBase, np, nh, nOut
static int rxAdjOutFixedFn(int cSub, int nObs, const double *tObs, const double *zObs,
                           int neq, double *cover, int nBase, void *ctx) {
  (void)cover; (void)ctx;
  if (cSub < 0 || cSub >= (int)_rxAdjOutFixedRes.size() || nBase != _rxAdjOutFixedDim[0]) return 1;
  const int np = _rxAdjOutFixedDim[1], nh = _rxAdjOutFixedDim[2], nOut = _rxAdjOutFixedDim[3];
  const int w = nOut * (1 + nBase + nh) + 3 * nBase + nh;
  const double *wy = _rxAdjOutFixedW.data(), *wp = wy + nBase, *v = wp + nh;
  std::vector<double> &r = _rxAdjOutFixedRes[cSub];
  rxMemAssign(adjointSweep, r, (size_t)nObs * w, NA_REAL);
  rk4sVjp cg;
  for (int o = 0; o < nObs; ++o) {
    const double *y = zObs + (size_t)o * neq;
    double *ro = &r[(size_t)o * w];
    // output block (ojv, ohvY, ohvP): G_k along (wy, wp) and its Hessian times (wy, wp)
    if (!rk4sCompEval(cg, cSub, nBase, np, nh, nOut, tObs[o], y, NULL, wy, wp)) continue;
    if (nOut > 0) std::copy(&cg.dbuf[cg.gO], &cg.dbuf[cg.gO] + (size_t)nOut * (1 + nBase + nh), ro);
    double *rr = ro + nOut * (1 + nBase + nh);
    for (int c = 0; c < nBase; ++c) rr[c] = y[c];
    rk4sCompEval(cg, cSub, nBase, np, nh, nOut, tObs[o], y, v, wy, wp);
    for (int c = 0; c < nBase; ++c) { rr[nBase + c] = cg.dbuf[cg.jO + c]; rr[2 * nBase + c] = cg.dbuf[cg.oO + c]; }
    for (int m = 0; m < nh; ++m) rr[3 * nBase + m] = cg.dbuf[cg.oO + nBase + m];
  }
  return 1;
}
extern "C" SEXP _rxode2_rxAdjOutHvpFixed(SEXP wS, SEXP dimS, SEXP nsubS) {
  // dimS = c(nBase, np, nh, nOut); NULL wS returns the results and turns it off
  rxProtect rx_protect;
  if (Rf_isNull(wS)) {
    SEXP ret = rk4sVecList(rx_protect, _rxAdjOutFixedRes);
    _rxAdjOutFixedRes.clear();
    rxode2AdjSeedSet(NULL, NULL, NULL, NULL);
    return ret;
  }
  for (int i = 0; i < 4; ++i) _rxAdjOutFixedDim[i] = INTEGER(dimS)[i];
  rxMemAssign(adjointSweep, _rxAdjOutFixedW, REAL(wS), REAL(wS) + Rf_length(wS));
  rxMemResize(adjointSweep, _rxAdjOutFixedW, 2 * _rxAdjOutFixedDim[0] + _rxAdjOutFixedDim[2], 0.0);
  rxMemAssign(adjointSweep, _rxAdjOutFixedRes, Rf_asInteger(nsubS), std::vector<double>());
  static double dummyOut[1]; static int dummyOk[1];
  rxode2AdjSeedSet(rxAdjOutFixedFn, NULL, dummyOut, dummyOk);
  return R_NilValue;
}

// Test hook: re-solve every subject of the set-up solve (rxSolve(.setupOnly = 1L)) in an
// OpenMP team of nThreads, each subject on its thread's own adjoint state
// (rxode2AdjTlsBegin(inherit)) with its own seed, covers, pair configuration and layout.
// specs[[id + 1]]: list(cover = flat, lay = NULL or the RXADJ_LAY_N layout) for the
// scalar seed (cover nObs x nBase row-major), or with k = sets per pass, pairSet = per
// pass, seed = nObs x nOut or NULL, nBase, pair = NULL or list(tan = nDir x nBase
// direction-major, par, dim = c(nRec, nh, nOut, hess)) the K-set driver (cover set-major,
// each set nObs x nBase).  gLay: NULL or a layout put into the global op for the drive.

// ---- test engine ----
// Not an adjoint: a stand-in for an engine that exercises the registry, the covers and
// the per-thread state without any step transpose.  For subject cSub it asks the seed
// callback for the covers and writes out[cSub*np + p] = (p + 1) sum_o cover_o . z_o,
// z_o the solved base states at observation o, then sets ok[cSub] = 1, as an engine does.
static void rk4sProbeEngine(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np) {
  if (!rk4sSeedActive() || rk4sAdj().seedFn == NULL || nBase <= 0 || np <= 0) return;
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

// The set-up solve a per-thread driver runs on, one spec per subject; *nt is clamped to the cores
static rx_solve *rk4sDriveSetup(SEXP specs, SEXP nThreadsS, int *nsolve, int *nt) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->subjects == NULL || rx->op == NULL || rxSolveIsSetup() == 0) Rf_error("no set-up solve");
  *nsolve = (int)(rx->nsim * rx->nsub);
  if (Rf_length(specs) != *nsolve) Rf_error("one spec per subject");
  *nt = Rf_asInteger(nThreadsS);
  if (*nt < 1) *nt = 1;
  if (rx->op->cores > 0 && *nt > rx->op->cores) *nt = rx->op->cores;
  return rx;
}
// Solves each subject of a per-thread driver on its own team thread: solveOne(id)
template <class SolveOne>
static void rk4sDriveTeam(rx_solve *rx, int nsolve, int nt, SolveOne solveOne) {
#ifdef _OPENMP
#pragma omp parallel num_threads(nt)
#endif
  {
#ifdef _OPENMP
    setRxThreadId(omp_get_thread_num());
#pragma omp for schedule(static, 1)
#endif
    for (int pos = 0; pos < nsolve; ++pos) solveOne(rxDriveTeamId(rx, pos));
#ifdef _OPENMP
    setRxThreadId(-1);
#endif
  }
  (void)nt;
}
// A per-thread driver's return value: result(pr, i) for every subject
template <class Result>
static SEXP rk4sDriveCollect(int nsolve, Result result) {
  rxProtect pr;
  SEXP ret = pr.protect(Rf_allocVector(VECSXP, nsolve));
  for (int i = 0; i < nsolve; ++i) { rxProtect prI; SET_VECTOR_ELT(ret, i, result(prI, i)); }
  return ret;
}
// The scalar seed callback of a test subject (Sub: id, nBase, cov, nObs): its covers
template <class Sub>
static int rk4sCoverCb(int cSub, int nObs, const double *tObs, const double *zObs, int neq,
                       double *cover, int nBase, void *ctx) {
  (void)tObs; (void)zObs; (void)neq;
  Sub &S = *(Sub *)ctx;
  if (cSub != S.id || nBase != S.nBase || S.cov.size() != (size_t)nObs * nBase) return 1;
  S.nObs = nObs;
  std::copy(S.cov.begin(), S.cov.end(), cover);
  return 0;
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
static void rk4sTlsParse(SEXP e, rk4sTlsSub &s, int i, int nsolve) {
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
static SEXP rk4sTlsResult(rxProtect &pr, const rk4sTlsSub &s, int i, int ok) {
  SEXP x[5];
  x[0] = pr.protect(Rf_allocVector(REALSXP, s.np));
  std::copy(s.grad.begin() + (size_t)i * s.np, s.grad.begin() + (size_t)(i + 1) * s.np, REAL(x[0]));
  x[1] = pr.protect(Rf_ScalarInteger(ok));
  x[2] = pr.protect(Rf_ScalarInteger(s.nObs));
  x[3] = pr.protect(Rf_ScalarInteger(s.tid));
  x[4] = pr.protect(Rf_allocVector(INTSXP, 3));
  std::copy(s.seen, s.seen + 3, INTEGER(x[4]));
  const char *nm[5] = {"grad", "ok", "nObs", "tid", "seen"};
  return rk4sNamedList(pr, 5, nm, x);
}
// Solves one subject of _rxode2_rxAdjTlsDrive under its own seed and layout
static void rk4sTlsSolveOne(rx_solve *rx, rx_solving_options *op, rk4sTlsSub &s, int id,
                            int inherit, int *okv) {
#ifdef _OPENMP
  s.tid = omp_get_thread_num();
#endif
  // a thread past the slots would set the global seed to this call's buffers
  if (!rxode2AdjTlsBegin(inherit)) return;
  rxode2AdjSeedSet(rk4sCoverCb<rk4sTlsSub>, &s, s.grad.data(), okv);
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
extern "C" SEXP _rxode2_rxAdjTlsDrive(SEXP specs, SEXP nThreadsS, SEXP inheritS) {
  int nsolve, nt;
  rx_solve *rx = rk4sDriveSetup(specs, nThreadsS, &nsolve, &nt);
  rx_solving_options *op = rx->op;
  const int inherit = Rf_asInteger(inheritS);
  std::vector<rk4sTlsSub> S(nsolve);
  for (int i = 0; i < nsolve; ++i) rk4sTlsParse(VECTOR_ELT(specs, i), S[i], i, nsolve);
  std::vector<int> okv(nsolve, 0);
  assignFuns();
  rk4sDriveTeam(rx, nsolve, nt, [&](int id) { rk4sTlsSolveOne(rx, op, S[id], id, inherit, okv.data()); });
  return rk4sDriveCollect(nsolve, [&](rxProtect &pr, int i) { return rk4sTlsResult(pr, S[i], i, okv[i]); });
}
// ---- Euler test engine ----
// Euler step grid: m equal substeps per interval from t0 to each observation time;
// boundary[i] is the step count reached at observation record i.
static void rk4sEulerGrid(rx_solving_options_ind *ind, const std::vector<int> &obsI, const rxAdjVec &tObs,
                        double t0, int m, std::vector<double> &ts, std::vector<double> &hs,
                        std::vector<size_t> &boundary) {
  rxMemAssign(adjointSweep, ts, 1, t0); hs.clear();
  rxMemAssign(adjointSweep, boundary, ind->n_all_times, 0);
  for (size_t o = 0; o < obsI.size(); ++o) {
    const double h = (tObs[o] - ts.back()) / m;
    for (int j = 0; j < m; ++j) { hs.push_back(h); ts.push_back(ts.back() + h); }
    boundary[obsI[o]] = hs.size();
  }
}
// forward Euler states at the nodes: f from the solved model's own right-hand side
static void rk4sEulerNodes(rx_solving_options_ind *ind, int cSub, int nBase, int eff, const double *z0,
                         const std::vector<double> &ts, const std::vector<double> &hs,
                         std::vector<double> &Z) {
  const size_t nStep = hs.size();
  std::vector<double> y(eff, 0.0), dy(eff, 0.0);
  rxMemAssign(adjointSweep, Z, (nStep + 1) * nBase, 0.0);
  std::copy(z0, z0 + nBase, Z.begin());
  for (size_t n = 0; n < nStep; ++n) {
    std::fill(y.begin(), y.end(), 0.0);
    std::copy(Z.begin() + n * nBase, Z.begin() + (n + 1) * nBase, y.begin());
    int evSave = ind->_atEventTime, neqA[2] = {eff, cSub};
    dydt(neqA, ts[n], y.data(), dy.data());
    ind->_atEventTime = evSave;
    for (int j = 0; j < nBase; ++j) Z[(n + 1) * nBase + j] = Z[n * nBase + j] + hs[n] * dy[j];
  }
}
// An exact discrete adjoint of the explicit Euler scheme, written against the shared
// core only (the VJP companion, the sweep driver, the K-set protocol).  It exists so the
// core is exercised end to end in this tree: forward Euler with m substeps per interval
// between t0 and the observation times, transposed one step at a time with
// (J^T v, F_p^T v) from the registered companion; no events.  The gradient of
// sum_o cover_o . z_Euler(t_o) in the parameters is then exact for that scheme.
// With pc given, every step adds its width to the pair row of the set that carries the
// pairs, which tests the K-set routing of pair rows.
static void rk4sEulerEngine(rx_solving_options *op, rx_solving_options_ind *ind, int cSub, int nBase, int np,
                          const double *z0, double t0, int m, bool pairRows) {
  if (!rk4sSeedActive() || nBase <= 0 || np <= 0 || m < 1) return;
  const int eff = rxEffNeq(ind, op);
  std::vector<int> obsI;
  rxAdjVec tObs, zObs;
  rk4sObsData(op, ind, obsI, tObs, zObs);
  std::vector<double> ts, hs;
  std::vector<size_t> boundary;
  rk4sEulerGrid(ind, obsI, tObs, t0, m, ts, hs, boundary);
  const size_t nStep = hs.size();
  rk4sVjp vjp;
  vjp.init(ind, cSub, nBase, np, eff);
  if (!vjp.on) return;
  std::vector<double> Z;
  rk4sEulerNodes(ind, cSub, nBase, eff, z0, ts, hs, Z);
  rk4sPairCtx pc;
  pc.done = pairRows && rk4sAdj().pairNDir > 0;
  const int npr = pc.done ? rk4sPairN(rk4sAdj().pairNDir) : 0;
  std::vector<double> tmp(nBase), q(np);
  auto stepT = [&](size_t n, std::vector<double> &lam, std::vector<double> &mu) {
    std::fill(q.begin(), q.end(), 0.0);
    vjp.eval(ts[n], &Z[n * nBase], lam.data(), tmp.data(), q.data());
    for (int j = 0; j < nBase; ++j) lam[j] += hs[n] * tmp[j];
    for (int p = 0; p < np; ++p) mu[p] += hs[n] * q[p];
    if (pc.row != NULL) for (int k = 0; k < npr; ++k) pc.row[k] += hs[n];
  };
  std::vector<rk4s_dose> noDoses;
  rk4s_dde dde;
  rk4sSeededSweep(op, ind, cSub, nStep, nBase, np, boundary, dde, noDoses, stepT,
    [&](int, size_t, std::vector<double> &, std::vector<double> &) {},
    [&](size_t, std::vector<double> &, std::vector<double> &) {},
    [&](std::vector<double> &, std::vector<double> &) {}, &pc);
}
// Per-thread Euler drive.  specs[[id + 1]]: list(cover = flat, set-major, each set
// nObs x nBase row-major; k = sets per pass; pairSet = per pass; np; nBase; z0; t0; m;
// pair = NULL or list(tan = nDir x nBase direction-major, par)).  Each subject is solved
// plain on a team thread with its own seed state (K-set callback, pair configuration),
// then the Euler engine runs.  The companion registered before the call is inherited.
// Returns per subject list(grad = flat (set, np) over the passes, pair, ok, nObs, tid).
struct rk4sEulSub {
  std::vector<double> cov, grad, pair, z0;
  std::vector<int> k, koff, pairSet, tan, par;
  int np = 0, nBase = 0, nSet = 0, kMax = 1, m = 1, ok = 0, nObs = -1, id = 0, tid = 0;
  double t0 = 0.0;
  bool pairOn = false, scalar = false;
};
static int rk4sEulCb(int cSub, int pass, int nPrev, const double *grad, const double *pair,
                   const double *pairOut, int nObs, const double *tObs, const double *zObs,
                   int neq, int nBase, int np, double *cover, double *outSeed, int *pairSet,
                   void *ctx) {
  (void)tObs; (void)zObs; (void)neq; (void)pairOut; (void)outSeed;
  rk4sEulSub &S = *(rk4sEulSub *)ctx;
  const int nPass = (int)S.k.size();
  if (cSub != S.id || np != S.np || nBase != S.nBase) return pass == 0 ? -1 : 0;
  if (pass == 0) {
    if ((size_t)S.nSet * nObs * nBase != S.cov.size()) return -1;
    S.nObs = nObs;
    rxMemAssign(adjointSweep, S.grad, (size_t)S.nSet * np, R_NaN);
  } else {
    const int p0 = pass - 1;
    for (int k = 0; k < nPrev && k < S.k[p0]; ++k)
    std::copy(grad + (size_t)k * np, grad + (size_t)(k + 1) * np, S.grad.begin() + (size_t)(S.koff[p0] + k) * np);
    if (pair && S.pairOn) rxMemAssign(adjointSweep, S.pair, pair, pair + S.par.size() * (S.par.size() + 1) / 2);
  }
  if (pass >= nPass) { S.ok = 1; return 0; }   // every pass done (a declined solve stops before)
  const int K = S.k[pass];
  std::copy(S.cov.begin() + (size_t)S.koff[pass] * nObs * nBase,
          S.cov.begin() + (size_t)(S.koff[pass] + K) * nObs * nBase, cover);
  *pairSet = S.pairSet[pass];
  return K;
}
static void rk4sEulParse(SEXP e, rk4sEulSub &s, int i) {
  SEXP v;
  s.id = i;
  v = rk4sTlsEl(e, "cover"); rxMemAssign(adjointSweep, s.cov, REAL(v), REAL(v) + Rf_length(v));
  v = rk4sTlsEl(e, "k"); rxMemAssign(adjointSweep, s.k, INTEGER(v), INTEGER(v) + Rf_length(v));
  v = rk4sTlsEl(e, "pairSet"); rxMemAssign(adjointSweep, s.pairSet, INTEGER(v), INTEGER(v) + Rf_length(v));
  if (s.k.empty() || s.pairSet.size() != s.k.size()) Rf_error("bad k / pairSet");
  rxMemAssign(adjointSweep, s.koff, s.k.size(), 0);
  for (size_t p = 0; p < s.k.size(); ++p) { s.koff[p] = s.nSet; s.nSet += s.k[p]; if (s.k[p] > s.kMax) s.kMax = s.k[p]; }
  s.np = Rf_asInteger(rk4sTlsEl(e, "np")); s.nBase = Rf_asInteger(rk4sTlsEl(e, "nBase"));
  v = rk4sTlsEl(e, "z0"); rxMemAssign(adjointSweep, s.z0, REAL(v), REAL(v) + Rf_length(v));
  if (Rf_length(v) != s.nBase) Rf_error("z0 length");
  s.t0 = Rf_asReal(rk4sTlsEl(e, "t0")); s.m = Rf_asInteger(rk4sTlsEl(e, "m"));
  s.scalar = Rf_asLogical(rk4sTlsEl(e, "scalar")) == TRUE;
  SEXP pr = rk4sTlsEl(e, "pair");
  if (!Rf_isNull(pr)) {
    s.pairOn = true;
    v = rk4sTlsEl(pr, "tan"); rxMemAssign(adjointSweep, s.tan, INTEGER(v), INTEGER(v) + Rf_length(v));
    v = rk4sTlsEl(pr, "par"); rxMemAssign(adjointSweep, s.par, INTEGER(v), INTEGER(v) + Rf_length(v));
    if (s.tan.size() != s.par.size() * (size_t)s.nBase) Rf_error("pair tan");
  }
}
static SEXP rk4sEulResult(rxProtect &pr, rk4sEulSub &s, int i, const std::vector<double> &outAll,
                        const std::vector<int> &okAll) {
  SEXP x[5];
  if (s.scalar) {
    x[0] = pr.protect(Rf_allocVector(REALSXP, s.np));
    std::copy(outAll.begin() + (size_t)i * s.np, outAll.begin() + (size_t)(i + 1) * s.np, REAL(x[0]));
    s.ok = okAll[i];
  } else {
    x[0] = pr.protect(Rf_allocVector(REALSXP, (R_xlen_t)s.grad.size()));
    std::copy(s.grad.begin(), s.grad.end(), REAL(x[0]));
  }
  x[1] = pr.protect(Rf_allocVector(REALSXP, (R_xlen_t)s.pair.size()));
  std::copy(s.pair.begin(), s.pair.end(), REAL(x[1]));
  x[2] = pr.protect(Rf_ScalarInteger(s.ok));
  x[3] = pr.protect(Rf_ScalarInteger(s.nObs));
  x[4] = pr.protect(Rf_ScalarInteger(s.tid));
  const char *nm[5] = {"grad", "pair", "ok", "nObs", "tid"};
  return rk4sNamedList(pr, 5, nm, x);
}
extern "C" SEXP _rxode2_rxAdjEulerDrive(SEXP specs, SEXP nThreadsS) {
  int nsolve, nt;
  rx_solve *rx = rk4sDriveSetup(specs, nThreadsS, &nsolve, &nt);
  rx_solving_options *op = rx->op;
  std::vector<rk4sEulSub> S(nsolve);
  for (int i = 0; i < nsolve; ++i) rk4sEulParse(VECTOR_ELT(specs, i), S[i], i);
  assignFuns();
  // the scalar route's out / ok rows are indexed by solve id (the engine contract)
  const int npAll = S[0].np;
  for (int i = 1; i < nsolve; ++i) if (S[i].np != npAll) (Rf_error)("every spec needs the same np");
  std::vector<double> outAll((size_t)nsolve * npAll, R_NaN);
  std::vector<int> okAll(nsolve, 0);
  rk4sDriveTeam(rx, nsolve, nt, [&](int id) {
    rk4sEulSub &s = S[id];
#ifdef _OPENMP
    s.tid = omp_get_thread_num();
#endif
    // a thread past the slots would set the global seed to this call's buffers
    if (!rxode2AdjTlsBegin(1)) return;
    if (s.scalar) rxode2AdjSeedSet(rk4sCoverCb<rk4sEulSub>, &s, outAll.data(), okAll.data());
    else rxode2AdjSeedKSet(rk4sEulCb, &s, s.kMax);
    if (s.pairOn) {
      std::vector<int> kind(s.par.size(), 0);
      rxode2AdjPairSet(s.tan.data(), s.par.data(), kind.data(), (int)s.par.size(), s.nBase, s.nBase, 0, 0, 0);
    }
    ind_solve(rx, (unsigned int)id, dydt_liblsoda, dydt_lsoda_dum, jdum_lsoda, dydt, update_inis, global_jt);
    rk4sEulerEngine(op, &(rx->subjects[id]), id, s.nBase, s.np, s.z0.data(), s.t0, s.m, s.pairOn);
    rxode2AdjTlsEnd();
  });
  return rk4sDriveCollect(nsolve, [&](rxProtect &pr, int i) { return rk4sEulResult(pr, S[i], i, outAll, okAll); });
}
// Test hook: the set-up solve's global adjoint layout (RXADJ_LAY_N ints)
extern "C" SEXP _rxode2_rxAdjOpLay(void) {
  rx_solve *rx = getRxSolve_();
  if (rx == NULL || rx->op == NULL) return R_NilValue;
  rxProtect rx_protect;
  SEXP r = rx_protect.protect(Rf_allocVector(INTSXP, RXADJ_LAY_N));
  rxAdjLayGet(rx->op, INTEGER(r));
  return r;
}
