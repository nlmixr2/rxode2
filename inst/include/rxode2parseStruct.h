// Extra event slots pre-allocated in ind->solve / indOwnAllocN to absorb
// _rxPushDose growth without requiring a solve-buffer realloc mid-integration.
#ifndef EVID_EXTRA_SIZE
#define EVID_EXTRA_SIZE 16
#endif

typedef struct sbuf {
  char *s;        /* curr print buffer */
  int sN;
  int o;                        /* offset of print buffer */
} sbuf;

typedef struct vLines {
  char *s;
  int sN;
  int o;
  int n;
  int nL;
  char **line;
  int *lProp;
  int *lType;
  int *os;
} vLines;

#define rxode2naTimeInputIgnore 1
#define rxode2naTimeInputWarn   2
#define rxode2naTimeInputError  3

/* stateProp bit marking an ODE state referenced by delay(state, T).  Must match
   propDelay in src/tran.h. */
#define rxDelayStateProp 262144

struct rx_solving_options_ind_s;
typedef struct rx_solving_options_ind_s rx_solving_options_ind;

struct rx_solve_s;
typedef struct rx_solve_s rx_solve;

typedef double (*t_F)(int _cSub,  int _cmt, double _amt, double t, double *y);
typedef double (*t_LAG)(int _cSub,  int _cmt, double t, double *y);
typedef double (*t_RATE)(int _cSub,  int _cmt, double _amt, double t, double *y);
typedef double (*t_DUR)(int _cSub,  int _cmt, double _amt, double t, double *y);
// Event ("jump") sensitivities: total derivatives of the modeled alag / F
// fractions wrt each first-order sensitivity parameter, written into a flat
// per-subject buffer indexed (cmt0 * nSensParam + paramIdx).  Fill-all-states in
// one call (like Lag/F fill all _alag/_f), evaluated at the supplied state y.
typedef void (*t_dLag)(int _cSub, double t, double *y, double *_dLagSave);
typedef void (*t_dF)(int _cSub, double t, double *y, double *_dFSave);
typedef void (*t_dRate)(int _cSub, double t, double *y, double *_dRateSave);
typedef void (*t_dDur)(int _cSub, double t, double *y, double *_dDurSave);

typedef void (*t_calc_mtime)(int cSub, double *mtime, double *y);

typedef void (*t_ME)(int _cSub, double _t, double t, double *_mat, const double *__zzStateVar__);
typedef void (*t_IndF)(int _cSub, double _t, double t, double *_mat, const double *__zzStateVar__);

typedef double (*t_getTime)(int idx, rx_solving_options_ind *ind);
typedef int (*t_locateTimeIndex)(double obs_time,  rx_solving_options_ind *ind);
typedef int (*t_handle_evidL)(int evid, double *yp, double xout, int id, rx_solving_options_ind *ind) ;
typedef double (*t_getDur)(int l, rx_solving_options_ind *ind, int backward, unsigned int *p);

typedef struct {
  t_F f;
  t_LAG lag;
  t_RATE rate;
  t_DUR dur;
  t_calc_mtime mtime;
  t_ME me;
  t_IndF indf;
  t_getTime gettime;
  t_locateTimeIndex timeindex;
  t_handle_evidL handleEvid;
  t_getDur getdur;
} rx_fn_pointers;

typedef struct {
  // These options should not change based on an individual solve
  int badSolve;
  int naTime;
  int naTimeInput;
  int naTimeInputWarn;
  double ATOL; //absolute error
  double RTOL; //relative error
  double H0;
  double HMIN;
  int mxstep;
  int MXORDN;
  int MXORDS;
  //
  int nlhs;
  int neq;
  int stiff;
  int ncov;
  char modNamePtr[1000];
  int *par_cov;
  int *par_cov_interp;
  int *lhs_str;

  double *inits;
  double *scale;
  bool do_par_cov;
  // approx fun options
  int is_locf;
  int instant_backward;
  int keep_interp;
  int cores;
  int doesRandom;
  int extraCmt;
  double hmax2; // Determined by diff
  double *rtol2;
  double *atol2;
  double *ssRtol;
  double *ssAtol;
  int *indLin;
  int indLinN;
  double indLinPhiTol;
  int indLinPhiM;
  int indLinMatExpType;
  int indLinMatExpOrder;
  int indLinStepSearch; // 0 = none, 1 = secant, 2 = exact
  int indLinMaxIter;
  int indLinRichardson; // 1 = Richardson-extrapolate to third order
  int nDisplayProgress;
  int ncoresRV;
  int isChol;
  int nsvar;
  int abort;
  int minSS;
  int maxSS;
  int doIndLin;
  int strictSS;
  double infSSstep;
  int mxhnil;
  double hmxi;
  int nLlik;
  int numLinSens;
  int numLin;
  int depotLin;
  int linOffset;
  int ssSolved;
  int useDense;
  int hasDelay; /* model uses delay() -- record dense history for DDE lookups */
  int nDelayState; /* number of ODE states delay() looks back on (history columns) */
  int *delayState; /* [nDelayState] their ODE state indices (history column -> state) */
  int *delayCol;   /* [neq] ODE state index -> history column, -1 if not delayed */
  int indOwnAlloc;
  int cvodeLinSolver;
  int    stiff2;                /* secondary method code (stiff); 0 = no autoswitch */
  int    autoSwitchMaxStiff;    /* consecutive stiff detections before switching (default 10) */
  int    autoSwitchMaxNonstiff; /* consecutive nonstiff detections before switching back (default 3) */
  int    autoSwitchStiffFirst;  /* start with stiff algorithm (default 0 = FALSE) */
  double autoSwitchNonstifftol; /* stiffness ratio threshold in non-stiff mode (default 0.9) */
  double autoSwitchStifftol;    /* non-stiffness ratio threshold in stiff mode (default 0.9) */
  double autoSwitchDtfac;       /* dt multiplier on switch-to-stiff; divides on switch-back (default 2.0) */
  int    autoSwitchSwitchMax;   /* min intervals after a switch before switch-back allowed (default 5) */
  /* --- discrete-adjoint (rk4s and other `<base>s` methods) layout --- */
  int    adjoint;               /* 0 = off; 1 = in-engine discrete-adjoint mode */
  int    adjNbase;              /* number of base ODE states (stepped forward) */
  int    adjNp;                 /* number of adjoint parameters (calcSens count) */
  int    adjFxOff;              /* lhs index where F_X block starts (row-major i*ns+j) */
  int    adjFpOff;              /* lhs index where F_p block starts (i*np+p) */
  int    adjDfOff;              /* lhs index where dF/dtheta block starts (k*np+p); -1 if none */
  int    adjJpOff;              /* lhs index where dJ/dtheta block starts ((i*ns+j)*np+p); -1 if none (Rosenbrock) */
  int    adjJyOff;              /* lhs index where dJ/dy=f'' block starts ((i*ns+j)*ns+c); -1 if none (Rosenbrock nonlinear) */
  int    adjFxdOff;             /* lhs index where DDE delayed-Jacobian F_Xd block starts (i*ns+j); -1 if no delay() */
  int    adjTauOff;             /* lhs index where DDE delay-duration tau block starts (i*ns+j); -1 if no delay() */
  int    adjDtauOff;            /* lhs index where DDE dtau/dp block starts ((i*ns+j)*np+p); -1 if no delay() (dose-jump) */
  int    adjDlagOff;           /* lhs index where dlag/dtheta block starts (k*np+p); -1 if no modeled alag() (transversality) */
  int    adjDrateOff;          /* lhs index where drate/dtheta block starts (k*np+p); -1 if no modeled rate() (infusion dual) */
  int    adjSensOff;            /* solve-vector index where rx__sens_* output slots begin */
  int    cmtCov;               /* covariate index (into par_cov/cov_ptr) of the CMT covariate, cached at setup; -1 if the model has no CMT covariate (single endpoint) */
  int    indLinIteration;      /* method="indLin" substep scheme: 0 picard, 1 newton, 2 exprb, 3 auto (stiffness-gated) */
  int    indLinJac;            /* forcing Jacobian source: 0 auto, 1 symbolic (calc_jac - A), 2 finite difference */
  int    indLinForcing;        /* forcing over a substep: 0 constant, 1 linear ramp between its endpoint values */
  /* Bitmask over the linCmt() block's physical compartments (bit c = block
     index c, 0 = depot when oral) of those carrying a modeled alag().  Set at
     solve setup from the model's stateProp; read by linCmtBdoseTime()
     (which1 = -3) to tell whether every dose reaching the linear system
     really does share one delay (nlmixr2/rxode2#1119, #1237).  0 when the
     model declares no modeled alag() on a linCmt() compartment. */
  int    linCmtLagMask;
  /* Bitmask over the same block of the compartments whose DOSE the model
     moves or scales -- a modeled alag() (propAlag) or f() (propF).  Gates the
     per-origin decomposition of the linCmt() amounts that answers the
     PER-COMPARTMENT dose-time and bioavailability sensitivities
     (linCmtB which1 = -9 / -10, src/linCmt.cpp).  Tracking costs one extra
     kernel evaluation per origin per step, so a model that cannot use it
     pays nothing.  Superset of linCmtLagMask. */
  int    linCmtOriginMask;
  /* linCmt() carry states (rxode2lincmt's linCmtB which1 = -5/-6/-7): the
     last numLinCarry states, after the linCmt() sensitivities, so
     linOffset and every integrator's ODE count leave them out like the
     rest of the linCmt() block.  Appended for downstream binaries. */
  int    numLinCarry;
  /* discrete adjoint: lhs index where the d(initial condition)/dtheta block
     starts (k*np+p); -1 if no initial condition depends on a calcSens
     parameter.  Appended last so every earlier field keeps its offset. */
  int    adjDx0Off;
  /* liblsoda block solve for forward-sensitivity models (rxControl(lsodaSensBlock=)); appended last */
  int    lsodaSensBlock;
  /* covariate index + 1 (0: none) of the DV, CENS and LIMIT covariates: an observation's own
     columns, which no dose record has.  Appended last. */
  int    obsCov[3];
  /* rxControl(ssReset=TRUE): an ss = 1 steady state starts from the initial
     conditions (rxode2#1728); appended last */
  int    ssReset;
} rx_solving_options;


// What handleSS() did at a steady-state dose, for the list of applied doses (rx_solving_options_ind.applied)
typedef struct {
  int start, stop;        // the raw records of the regimen's infusion (-1: none)
  double ii, lag, dur;    // its interval, the lag of its doses and the infusion's duration
  double rate, rateOn;    // the rate left running in its compartment and that of one infusion
  int full;               // its infusion lasts the interval, and the solve ran it as a constant rate (2: the equations
                          // read the time)
  const int *more; int nMore;   // the raw records of the boluses given with it (splitBolus())
} rxSsApplied;

// The list of the doses and resets of one solve, in the order they were applied: this is its head, the owner of the
// list keeps the entries behind it (src/adjTanJump.h, rxAdjLog)
typedef struct rxApplied_s {
  // a dose or reset (at ind->idx) is applied at time t (ss NULL), or handleSS() ended for the last one
  void (*add)(struct rxApplied_s *log, struct rx_solving_options_ind_s *ind, double t, const rxSsApplied *ss);
  // an infusion changed without an entry: the list does not describe this solve (2: it would have changed in a plain
  // solve, adjRereadCheck())
  int missed;
  int rhs;                // the event sensitivities evaluate the right-hand side at a record (_esDydt())
} rxApplied;

// Which read of alag() timed which record: the head of the list, its owner keeps the reads behind it (src/adjLagRead.h,
// rxAdjLagLog)
#define RX_LAG_READ 0      // the solve read alag() at the time t
#define RX_LAG_TIMED 1     // that read gave the record `raw` its time
#define RX_LAG_FOLLOWS 2   // the record `raw` moves with the record (int)t
// puts the subject back as alag() was read for `raw`; returns that time (NA: it was not read)
#define RX_LAG_ENTER 3
#define RX_LAG_LEAVE 4     // undoes RX_LAG_ENTER
typedef struct rxLagLog_s {
  double (*call)(struct rxLagLog_s *log, struct rx_solving_options_ind_s *ind, int what, int raw, double t);
} rxLagLog;

struct rx_solving_options_ind_s {
  double bT;
  int *slvr_counter;
  int *dadt_counter;
  int *jac_counter;
  double *InfusionRate;
  int *BadDose;
  int nBadDose;
  double HMAX; // Determined by diff
  double tlast;
  double curDose;
  int dosenum;
  double tfirst;
  double *tlastS;
  double *curDoseS;
  double *tfirstS;
  double podo;
  double *podoS;
  double *par_ptr; // both time changing and time invariant
  double *dose;
  double *ii;
  double *solve;
  double *mtime;
  double *mtime0;    // initial sort-time mtime values; sentinel R_NegInf = already fired
  double *solveSave;
  double *solveLast;
  double *solveLast2;
  double *lhs;
  int  *evid;
  int *rc;
  double *cov_ptr;
  int *cov_sample;
  // a b
  // 1 4
  // 2 5
  // 3 6
  int n_all_times;
  int n_all_times_orig;
  int nevid2;
  int ixds;
  int ndoses;
  double *all_times;
  int *ix;
  double *dv;
  double *limit;
  int *cens;
  int *idose;
  int *on;
  int idosen;
  int id;
  int idReal;
  int sim;
  int idx;
  int solvedIdx;
  double ylow;
  double yhigh;
  double logitHi;
  double logitLow;
  double lambda;
  double yj;
  // Saved info
  int wh;
  int wh100;
  int cmt;
  int whI;
  int wh0;
  int doSS;
  int allCovWarn;
  int wrongSSDur;
  int _newind;
  int _rxFlag;
  int err;
  int solved;
  double *linCmtSave;
  double *linCmtAlast;
  double *linCmtDummy;
  int linCmt;
  int cacheME;
  int inLhs;
  double solveTime;
  double curShift;
  double *simIni;
  int isIni;
  int _update_par_ptr_in;
  int badIni;
  double *llikSave;
  // Add pointers for drifting atol/rtol values during optimization
  double *rtol2;
  double *atol2;
  double *ssRtol;
  double *ssAtol;
  // ignored and pending doses
  int *ignoredDoses;
  int *ignoredDosesN;
  int *ignoredDosesAllocN;
  int *pendingDoses;
  int *pendingDosesN;
  int *pendingDosesAllocN;
  // extra doses
  int *extraDoseTimeIdx;
  int *extraDoseN;
  int *extraDoseAllocN;
  double *extraDoseTime;
  int *extraDoseEvid;
  double *extraDoseDose;
  double extraDoseNewXout;
  int idxExtra; // extra idx
  int extraSorted; // extra sorted?
  int mainSorted;  // 0 = main ix[] needs re-sort after runtime rate/dur/mtime update
  //double *extraDoseIi; // ii doses unsupported
  bool lastIsSs2;
  double *timeThread;
  int idxLow;
  int idxHi;
  double tprior;
  double tout;
  // This *DDtStateVar pointer is for the dydt solution
  // This is made so that `linCmtA` and `linCmtB` can
  // insert the solution when needed.
  // This is the state values for the current solve. These can also be
  // updated by the `linCmtA` and `linCmtB` functions.
  int linSS;
  int linSScmt;
  int linSSbolusCmt;
  double linSStau;
  double linSSvar;
  double ssTime;
  double* linH;
  // This indicates what the linear compartment is being calculated when calculating
  // the optimized H value.
  //
  // -1: Indicates this is the function value, not a parameter to optimize H for
  // -2: Indicates there is no optimization of the H value
  //
  // Otherwise this represents the index of the sensitivity parameter
  // that is being optimized for; This is related to the number of
  // parameters that request derivatives.
  //
  //
  int linCmtHparIndex;
  // When optimizing the H value, this is the value of H that is being optimized.
  double linCmtH;
  // When optimizing the H value, the function value of the linear
  // compartment volume is stored in the `linCmtHV` variable:
  double linCmtHV;

  // Add mixture estimate flag
  int mixest;

  // Add mixture uniform variable
  double mixunif;

  // Per-individual sticky tolerance factor; initialized to 1.0 by
  // setupRxInd() at first allocation and intentionally NOT reset on
  // subsequent calls so that any loosening applied via atolRtolFactor_()
  // or setIndTolFactor() persists across re-solves for stiff individuals.
  double tolFactor;

  // Per-individual neq override; -1 means use op->neq (default).  Set
  // via setIndNeqOverride()/getIndNeqOverride() so that downstream
  // packages (e.g. nlmixr2est's predOde / shi21EtaGeneral) can solve
  // with a different neq for a single individual without mutating the
  // shared op->neq from a parallel worker thread.  Cleared by
  // restoring -1.
  int neqOverride;

  // When 1, this individual owns its dose/ii/all_times/solve arrays
  // (independently malloc'd, not pointers into the global buffer)
  int indOwnAlloc;
  int indOwnAllocN;     // allocated capacity for event arrays (>= n_all_times)
  int solveAllocN;      // allocated capacity for ind->solve in units of events (neq doubles each)
  int idoseOwnAllocN;   // allocated capacity for idose (>= ndoses)
  int _atEventTime;     // set at an evid_() firing record; consumed once in calc_lhs
  int nPushedExtra;      // count of events pushed via evid_() for this individual this solve
  int    autoMethod;             /* 0 = using primary (non-stiff), 1 = using secondary (stiff) */
  int    autoCount;              /* positive = consecutive stiff detections; negative = nonstiff */
  double autoHcur;               /* current suggested step size for autoswitch (tracks dtfac scaling) */
  int    autoLastSwitchIntervals; /* intervals elapsed since last permanent method switch */
  // Delay differential equation (DDE) dense history.  Each record stores the
  // dop853 dense-output coefficients for one accepted step so that delay()
  // can interpolate any past state.  Layout per record (stride doubles):
  //   rcont1[0..neq-1], rcont2[..], ..., rcont8[..], xold, h
  double *delayHist;       /* flat ring/grow buffer, or NULL when unused */
  int     delayHistN;      /* number of step records currently stored */
  int     delayHistCap;    /* capacity in records */
  int     delayHistStride; /* doubles per record (8*neq+2 dop853, 4*neq+2 ros4) */
  int     delayHistNeq;    /* neq used when building records */
  int     delayHistType;   /* 0 = dop853 dense (rcont), 1 = ros4 cubic samples */
  int     delayHistOn;     /* 1 while recording is active for this subject */
  double  delayT0;         /* initial time; history before this is the IC */
  double  delayMinT;       /* smallest delay duration seen; caps the step size */
  int     delayWarmed;     /* 1 once the RHS has been evaluated to learn delays */
  // linCmtB(which1 = -3) (the dose-time/moving-boundary sensitivity, see
  // src/linCmt.cpp) needs the infusion rate at output time, but
  // ind->InfusionRate is only maintained while solving -- rxode2_df.cpp's
  // output pass clears it (nlmixr2/rxode2#1236).  linCmtB() records the live
  // rate here, once per output index, while it is actually being solved
  // (mirroring how the amounts themselves are cached via getAdvan()/Alast);
  // linCmtBdoseTime() reads it back on a re-query (the output pass, or any
  // backward re-query of an already-solved index) instead of the
  // (by-then-cleared) live rate.  Flat idx-major layout: idx*linCmtRateHistW
  // + j, j in [0, linCmtRateHistW).  Kept after the solve (freed with the
  // subject) so the output pass can still read it, like delayHist above.
  double *linCmtRateHist;   /* flat idx-indexed rate history, or NULL when unused */
  int     linCmtRateHistCap; /* capacity in idx slots */
  int     linCmtRateHistW;   /* doubles per idx slot (op->numLin); realloc if changed */
  // Cumulative sensitivity carry state for the linCmt()-time-varying-covariate
  // fix (project_lincmt_timevarying_covariate_bug): d(Alast_i)/d(eta), one
  // column per carried (linCmt-parameter, eta) pair, one row per linCmt()
  // compartment (up to 4, ncmt+oral0 <= 3+1). Up to RX_LINCMT_CARRY_MAXPAIRS
  // simultaneous pairs (8 covers an eta on every one of the 7 linCmt()
  // parameters plus one spare; ~256 bytes/subject, still tiny). Fixed flat,
  // row-major, stride RX_LINCMT_CARRY_MAXPAIRS regardless of the model's
  // actual m so iniSubject() can reset it without needing to know m --
  // linCmtB(which1=-5/-6/-7, src/linCmt.cpp) only ever reads/writes the top
  // m rows. The model-build layer (nlmixr2est's carry codegen) must enforce
  // the pair cap BEFORE emitting code; linCmtB itself guards an out-of-range
  // pair index by returning NA (visible poison, never an out-of-bounds
  // write). Reset to all-zero each subject (Alast starts at 0, so
  // d(Alast_0)/d(eta) = 0), mirroring how linCmtSave is reset above.
  // Opt-in: unused unless a model actually requests which1=-5/-6/-7.
#define RX_LINCMT_CARRY_MAXPAIRS 8
  double linCmtCarryT[4*RX_LINCMT_CARRY_MAXPAIRS];
  // Time of this subject's previous which1=-5 carry advance.  calc_lhs fires
  // exactly once per event row in solve order (dose rows included, output
  // filtering notwithstanding), but in the post-solve lhs pass ind->tprior is
  // stale (frozen at the solve's final interval), so the -5 advance derives
  // its interval dt from its OWN previous invocation time instead.  NAN =
  // no prior advance (first row -> dt 0, harmless: the carry state is 0).
  double linCmtCarryTlast;
  // Runtime per-subject fast path for the which1=-5 carry advance: while this
  // subject's theta vector (p1..ka as passed to -5) has been IDENTICAL on
  // every row of the CURRENT solve pass, the carried recurrence telescopes to
  // G*J (the production constant-theta Jacobian is exact there), so the
  // advance's m forward-mode transition-matrix passes can be skipped and the
  // carry/tracker columns left un-multiplied -- the emitted -7 adds then
  // accumulate G*(J_i - J_{i-1}), which sums to exactly G*J_n.  Within-pass
  // only by construction: both fields reset at iniSubject(), which fires
  // before every lhs walk, so etas changing BETWEEN inner iterations never
  // enter the comparison.  0 = no row seen this pass, 1 = constant so far,
  // 2 = variation seen (slow path for the rest of the pass).
  double linCmtCarryPrevTheta[7];
  int linCmtCarryVarying;
  // Event ("jump") sensitivities: deferred moving-boundary jump for non-dosed
  // compartments.  At a modeled-lag dose the sensitivity of a compartment that
  // does NOT receive the bolus has a genuine jump discontinuity at the arrival
  // time tau; its reported value at an output coincident with tau must be the
  // pre-jump left limit (matching the reported left-continuous state), while
  // t > tau must see the post-jump value.  handle_evid accumulates the non-dosed
  // jump here instead of into yp; preSolve flushes it into yp at the first step
  // that advances past tau.  Per-thread slice of _globals.gEsPendingJump.
  double *esPendingJump;   /* per-thread neq buffer, or NULL when unused */
  double  esPendingTau;    /* event time the pending jump belongs to */
  int     esHasPending;    /* 1 while a deferred jump is waiting to be flushed */
  rx_fn_pointers *fns;
  rx_solving_options *op;
  rx_solve *rx;
  // AutoSwitch: dop853's stiffness-probe state, carried across the per-interval
  // dop853() calls of one subject solve (dop853_stiff_t, src/dop853.h).  The
  // probe is per interval, so without this the accepted-step count and the
  // verdict counters restart every few steps and the detector can never reach
  // its limit.  Reset per subject solve in iniSubject().
  //
  // APPENDED AT THE END ON PURPOSE: everything above keeps its offset, so a
  // downstream object file built against an older copy of this header still
  // finds every field it knows about where it expects it.
  double   autoStiffHlamb;  /* h*rho(J) estimate carried between intervals */
  long int autoStiffIasti;  /* consecutive stiff verdicts */
  long int autoStiffNonsti; /* clean verdicts since the last stiff one */
  long int autoStiffNaccpt; /* accepted steps across the subject's intervals */
  int      autoBackoff;     /* re-probe wait multiplier while on the secondary */
  // linCmtB()'s per-INDIVIDUAL carried state (rxode2lincmt's linCmt.cpp): the theta-keyed
  // window of hoisted closed-form constants and the last-row value memo.  Both
  // are state whose value ACROSS calls is the whole point, so they belong to
  // the individual rather than to whichever thread happens to be running it --
  // owned by a thread they had to be keyed on the subject id and were thrown
  // away whenever another individual landed on the same slot.  Pure scratch
  // (the kernel work matrices and object, in rxode2lincmt) stays per thread; only the
  // carried state is here.
  //
  // Opaque on purpose: this is a C header and the state holds C++ members.
  // Allocated on first touch inside the solve and released with the subject in
  // rxFreeInd(), the same lifecycle linCmtRateHist and delayHist above use.
  void    *linCmtBind;      /* linCmtBind*, or NULL before first touch */
  // Per-ORIGIN decomposition of the linCmt() amounts: row q holds the part of
  // the amount vector that arrived through doses into linCmt block
  // compartment q.  The system is linear, so the rows sum to the amounts, and
  // each row obeys the same dynamics as the amounts with the regimen
  // restricted to compartment q -- which is exactly what the PER-COMPARTMENT
  // dose-time sensitivity needs: delaying only compartment q's doses gives
  // dA/dL_q = -(M A^(q) + r^(q)) (linCmtB which1 = -9), and scaling only its
  // dose gives dA/dF_q = A^(q)/F_q (which1 = -10).  That answers the
  // mixed-route regimen -- a lagged depot alongside an unlagged central --
  // which the single shared delay of which1 = -3 has to refuse
  // (nlmixr2/rxode2#1119 part B, #1237).
  //
  // Fixed stride RX_LINCMT_ORIGIN_MAX regardless of the model's actual
  // m = ncmt + oral0 so iniSubject() can reset it without knowing m:
  // linCmtOrigin[q*RX_LINCMT_ORIGIN_MAX + j].  Only rows/cols < m are used.
  // Opt-in: maintained only when op->linCmtOriginMask is nonzero.
#define RX_LINCMT_ORIGIN_MAX 4
  double  linCmtOrigin[RX_LINCMT_ORIGIN_MAX*RX_LINCMT_ORIGIN_MAX];
  int     linCmtOriginSeeded; /* 0 until this subject's first advance seeded it */
  // linCmtOrigin above is the decomposition at the START of the row
  // linCmtOriginIdx names -- the analogue of Alast -- and linCmtOriginOut is
  // the advanced result for that row.  They have to be separate because a
  // model that mixes linCmt() with ODEs re-enters linCmtB() many times WITHIN
  // one row (dydt fires at every internal solver step), so the advance must be
  // a pure function of the row's entry state, exactly as the amounts are a
  // pure function of Alast.  The last call for the row wins, which is the same
  // convention copyLinCmt() applies to the amounts (it evaluates dydt once at
  // ind->tout and copies what that produced).  linCmtOriginIdx = -1 means no
  // row has been advanced for this subject yet.
  double  linCmtOriginOut[RX_LINCMT_ORIGIN_MAX*RX_LINCMT_ORIGIN_MAX];
  int     linCmtOriginOutSeeded;
  int     linCmtOriginIdx;
  /* ind->linSS the row named by linCmtOriginIdx was advanced under.  A
     steady-state linCmt() record runs its SS solve and the normal advance
     that follows it at the SAME idx (handleSSbolus(), src/par_solve.cpp), so
     idx alone does not identify the row -- keying on both keeps the normal
     advance building on the SS result instead of discarding it. */
  int     linCmtOriginSS;
  // Per-idx history of the above, kept for the same reason linCmtRateHist is:
  // the output pass re-queries an already-solved index after the live state
  // has moved on.  Flat idx-major, idx*linCmtOriginHistW + k.
  double *linCmtOriginHist;   /* flat idx-indexed origin history, or NULL when unused */
  int     linCmtOriginHistCap; /* capacity in idx slots */
  int     linCmtOriginHistW;   /* doubles per idx slot (m*RX_LINCMT_ORIGIN_MAX) */
  // Fixed rate/duration infusion pairing recorded by etTrans(): infPair[i] is
  // the offset from record i to the record that starts/stops the same
  // infusion, 0 when none is recorded.  NULL unless the start/stop scans would
  // pair this subject's infusions wrongly (nlmixr2/rxode2#1348).  Covers the
  // first n_all_times_orig records; pushed doses are never recorded here.
  int    *infPair;
  // Nonzero for a record that is not a data record (an addl repeat or a record
  // a dose expands to), recorded by etTrans() only for a model whose PK-type
  // statements read `time`, whose f()/alag()/rate()/dur() may, or that has
  // modeled rates or durations; NULL otherwise.  _rxPkTime() skips these with
  // rxControl(nonmem = TRUE) (rxode2#1429).  2 marks the dose of an addl
  // repeat, for _rxDoseTime(), and 2 + n one whose dose record is n records
  // back, for _rxLagTime() (rxode2#1583).  Covers the first n_all_times_orig
  // records.  RX_NOT_DATA is added to every record that lag() does not count.
#define RX_NOT_DATA 0x40000000
#define rxPkSkipVal(ind, raw) ((ind)->pkSkip[raw] & ~RX_NOT_DATA)
  int    *pkSkip;
  // delay() pre-history: this subject's evaluated initial state (after the
  // x(0) <- expr assignments, before any dose), captured by iniSubject() for a
  // delay() model so a parameter or computed x(0) is honored (rxode2#1441).
  // Kept after the solve for the output pass; freed in rxFreeInd().
  double *delayIni;
  int     delayIniCap; /* allocated length of delayIni */
  int     delayIniN;   /* valid entries; 0 = use op->inits */
  // Steady-state delay() history (rxode2#1447): while handleSS() iterates a
  // delay() model each sub-solve records history on a continuous virtual
  // clock; delayTOff (virtual - solver time) is added to every delay() lookup
  // and every recorded step.  0 outside the steady-state solve.
  double  delayTOff;
  double  delaySSClock; /* virtual time reached by the steady-state solve */
  int     delaySS;      /* 1 while handleSS() records delay() history */
  double  delaySSii;    /* dosing interval of that steady state (0 = constant) */
  double  delayMaxT;    /* largest delay duration seen */
  // Fixed-duration infusions in progress: (stop record, rate its start added,
  // then the rate's forward sensitivities) entries, so the stop removes what
  // its start added rather than re-evaluating a state-dependent f()
  // (rxode2#1568).  Owned by the subject, freed in rxFreeInd().
  double *infDurOn;
  int     infDurOnCap; /* allocated doubles in infDurOn */
  int     infDurOnN;   /* entries in use */
  int     infDurOnKey; /* 1 + the stop record pushInfDurOn() files under (0 = the dose's own mate) */
  double  ssFOff;      /* handleSS(): how much later than the record f() of a lagged ss infusion is read (its lag) */
  // 1 + the sorted position of the record whose covariates a time-based
  // covariate update reads, whatever time it is at (0 = match by time):
  // getAmtAtRecord() reads f() at a record's data time with its covariates.
  int     recCovPos;
  // For a record a dose row expands to (a steady-state companion, an
  // infusion's stop), the offset to the record standing in for that dose row
  // (negative), recorded by etTrans(); 0 for every other record, NULL when
  // there are none.  The record-based covariate reads of such a record read
  // its dose row.  Covers the first n_all_times_orig records.
  int    *doseRow;
  // Solve row of the linCmt() carry in use (the record last advanced by
  // linCmtB which1 = -5), -1 before any; reset in iniSubject().  The carry
  // itself is in ind->solve (op->numLinCarry).
  int     linCmtCarryRow;
  // For an addl repeat that does not keep its covariates (addlKeepsCov =
  // FALSE), the offset from the repeat to the record of the dose it repeats
  // (negative), recorded by etTrans(); 0 for every other record, NULL when
  // there are none.  getLag() evaluates a repeat's alag() with that record's
  // nocb covariates, as NONMEM does for ALAG1.  Covers the first
  // n_all_times_orig records.
  int    *addlParent;
  // While getLag() evaluates an addl repeat's alag(): 1 + the sorted position
  // of the dose record it repeats, whose covariates a nocb covariate is read
  // at; 0 otherwise.
  int    lagParent;
  // While the event sensitivities read a derivative of f(): 1 + the data
  // record whose f() the solve read with getAmtAtRecord() (a fixed-rate
  // infusion's start, for its stop); 0 otherwise (_rxEsFAtRec())
  int    esFRec;
  // 1 + the sorted index of a data-rate or data-duration infusion's start, while
  // its stop's event sensitivities read f() at that start (_esFStartIn()); 0 otherwise
  int    esFIdx;
  // Values of the model lines computed once per subject (#1726): the solving
  // thread's slice of gsolve, set with the other per-thread pointers; NULL when
  // the model has none.  subjConstN doubles.
  double *subjConst;
  int     subjConstN;
  // A block the caller gave this individual for the model it runs next
  // (rxSetIndCache: nlmixr2est's ODE pool models each have their own); used
  // in place of the thread's slice from the next subject initialization on.
  double *subjConstUser;
  int     subjConstUserN;
  // The number of solves of this subject so far (iniSubject()), by which
  // rxode2lincmt knows a new one from the output pass, a reset or a record
  // solved again; 0 while the solve only looks at the model's rates.  It
  // takes the padding before the next pointer, so no field moves and an
  // installed package keeps working.
  unsigned int solveNo;
  // The int header of the block (RX_SC_IHEAD ints: the subject it was filled
  // for + 1, 0 = not filled; the step covariates compared per call), from the
  // end of the gon arena, or the caller's.
  int    *subjConstI;
  int    *subjConstUserI;
  // Bumped by every subject initialization and rxSubjConstClear(): a block
  // filled before the latest one is stale for every model, so each pool
  // model's own block is invalidated without the caller tracking them.
  int     subjConstEpoch;
  // 1 + the rx_get_thread() slot of the thread this subject was last set up
  // on (_setIndPointersByThread()), 0 = none: code called per record (eg
  // linCmt()) can index its per-thread pools without a thread-local read.
  int     solveThread;
  // Covariates (the first 64) found to hold one value in every record of this
  // subject, scanned on first use by _update_par_ptr() and cleared by every
  // subject initialization: covSeen = scanned, covSame = constant.
  unsigned long long covSeen;
  unsigned long long covSame;
  // The covariate read set (_rxRd of a compiled dydt/jac) whose constant covariates
  // are already in par_ptr; _update_par_ptr_rd() then returns without a scan.  NULL
  // after every subject initialization.
  const unsigned char *covSetRd;
  int     covSetNrd;
  // Extended solve-error reasons (rxExtErr* bits, rxode2dataErr.h); set with
  // rxErrSetExt(), which also sets err's rxErrExt bit, and cleared with err.
  int    errExt;
  // In-model random draws (rxnorm() ...) made while solving, kept so the
  // output pass reuses them (rxode2#1812).  drawTape is opaque (C++ state in
  // src/rxthreefry.cpp), freed in rxFreeInd(); drawKey names the record and
  // context being evaluated (0 = none, see src/rxDrawTape.h) and drawPos the
  // next draw within it.
  void   *drawTape;
  int    drawKey;
  int    drawPos;
  // Event ("jump") sensitivities: the dose-time sensitivities tlast()/tfirst()
  // (tad()/tafd()) read in the sensitivity right-hand side as _rxTlS(i), set
  // at each dose (handle_evid) and reset in iniSubject().  Owned by the
  // subject, freed in rxFreeInd().
  double *esTlS;
  int     esTlSCap;    /* allocated doubles in esTlS */
  int     esTlUsed;    /* set by the right-hand side when it reads esTlS */
  // The subject's evaluated linCmt() initial amounts (cmt(0), which may
  // depend on its parameters and covariates): the linCmt() block of the
  // state right after u_inis() and before any dose, set in iniSubject() and
  // again at an EVID 3 reset.  rxode2lincmt keeps them out of the per-origin
  // decomposition (linCmtB which1 = -9/-10/-11).
  double  linCmtIni[RX_LINCMT_ORIGIN_MAX];
  // tend(): the largest time among the subject's records as given (addl
  // repeats included; pushed doses, modeled infusion stops and mtime records
  // excluded), set in iniSubject() on the solve pass; NA with no records.
  double  tend;
  // ind_solve_peer(): the compartments (0 .. cmtOwn - 1) the solving model gives its own dosing modifiers; the
  // others are sensitivity states it integrates by itself, whose records in a table another model built it
  // does not read (0: every compartment, every ordinary solve).  Set and put back by ind_solve_impl().
  int     cmtOwn;
  // handleSS(): 1 while f() of a lagged ss infusion is read at its lagged start
  // (ind->ssFOff), also for a lag of 0
  int     ssFLag;
  // The list this solve writes the doses and resets it applies to; not a cancelled dose, one into a compartment the
  // model does not have, nor the doses of the steady-state cycles.  NULL: nobody reads one
  rxApplied *applied;
  // The list this solve writes its reads of alag() to.  NULL: nobody reads one
  rxLagLog *lagLog;
  // an alag() that reads a state, with event sensitivities: the state each dose record's lag was last read with
  // (op->neq doubles for each of the lagYN records in the ascending lagYRaw, NaN: none), which the derivatives of
  // that alag() read again at the arrival (rxEsLag()).  Freed in rxFreeInd().
  double *lagY;
  int    *lagYRaw;
  int     lagYN;
  int     lagYCap;     /* records they have room for */
  // delay() history after an event-table reset in data where a reset restarts
  // time (rxode2#2821).  delaySegT: the last such reset on the records' clock
  // (-Inf before any), where the lookups that reach before it change;
  // delaySegNew: 1 when it restarted time.  delaySsT: the start of the history
  // a steady state after it rebuilt (Inf without one).  delayIniK: these
  // resets so far; delayIni also keeps the pre-history state and the delaySsT
  // after each (rxDelayIniStore()).
  double  delaySegT;
  double  delaySsT;
  int     delaySegNew;
  int     delaySegRaw; // the record of that reset
  int     delayIniK;
  // The adjoint sweeps' clock (rxAdjClockFind(), rxode2#2821): the resets around
  // the last time looked up; adjClkT0 > adjClkT1 before any.
  double  adjClkT0;
  double  adjClkT1;
  int     adjClkN;
  int     adjClkNew;
  int     adjClkRaw;
  int     adjClkOn; // 1 in the backward sweeps: the forward solve keeps its own clock
};

// rxControl(linCmtScale=) gives RX_LINCMT_SCALE_N entries (the `len = 7` it
// checks in R/rxsolve.R): one finite-difference scale per linCmt() parameter,
// p1, v1, p2, p3, p4, p5, ka; 0 is no scaling
#define RX_LINCMT_SCALE_N 7

typedef struct rx_solve_s {
  rx_solving_options_ind *subjects;
  rx_solving_options *op;
  uint32_t nsub;
  uint32_t nsim;
  int neta;
  int neps;
  int nIndSim;
  int simflg;
  uint32_t nall;
  int nevid9;
  int nobs; // isObs() observations
  int nobs2; // evid=0 observations
  int64_t nr; // int64_t because nobs*nsim can exceed INT_MAX in VPC with many subjects/timepoints/sims
  int add_cov;
  int matrix;
  int needSort;
  int nMtime;
  double stateTrimU;
  double stateTrimL;
  int nCov0;
  int *cov0;
  int nKeepF;
  int istateReset;
  int cens;
  int limit;
  int safeZero;
  int safeLog;
  int safePow;
  int sumType;
  int prodType;
  vLines factors;
  vLines factorNames;
  int factorNs[500];
  int hasFactors;
  int maxAllTimes;
  int *ordId;
  double *ypNA;
  bool sample;
  int *par_sample;
  double maxShift;
  int maxwhile;
  int whileexit;
  int *svar;
  int *ovar;
  int hasEvid2;
  int useStdPow;
  bool ss2cancelAllPending;
  int npars;
  int ndiff;
  int sensType;
  double sensH;
  // Transition-matrix propagation of the sequential row Jacobian: 1 = auto
  // (engage where the row gap repeats, see linCmtSeqTailJac), 0 = off (the
  // tail's own operation order).  Both evaluate the same exact closed form.
  int linCmtSensPhi;
  // Whether the model reads raw amount-Jacobian rows
  // (linCmtB(which1 >= 0, which2 >= 0)); parse-time metadata -- the
  // sequential evaluator writes the full Jacobian block either way.
  int linCmtBraw;
  int linB;

  // flag to determine if the linear compartment model has first order
  // absorption as in oral models
  int linCmtOral0;

  // number of linear compartments in model
  int linCmtNcmt;

  double linCmtGillFtol;
  int linCmtGillK;
  double linCmtGillStep;
  double linCmtGillRtol;

  double linCmtShiErr;
  int linCmtShiMax;
  double *linCmtScale; // RX_LINCMT_SCALE_N entries

  int linCmtHcmt; // linear compartments used for H optimization
  int linCmtHmeanI; // Type of sum for each individual time point
  int linCmtHmeanO; // Type of sum for overall H optimization

  double linCmtSuspect; // What value is close enough to zero to request more der accuracy.
  int linCmtForwardMax; // Maximum number of forward steps to take with forward differences

  // Add mixture number flag
  int mixnum;
  int input_mixnum;

  // Maximum number of events that evid_() may push per individual per solve.
  // 0 = unlimited.  Exceeding the limit aborts the individual with NA output.
  int maxExtra;
  // Set to 1 (atomically) when any individual exceeds maxExtra; checked after
  // the solve completes to emit an error.
  int extraPushAbort;
  // Set to 1 (atomically) when evid_()/infuse()/infuseDur() push a steady-state
  // constant infusion (flg 40) paired with a duration (modeled rate=-2 or fixed
  // dur); checked after the solve completes to emit an error, mirroring the
  // rejection etTran.cpp already applies to the same combination in the event
  // table (rxode2#1350).  Set to 2 for a pushed steady state that would be a
  // plain dose: an 'ss' other than 0/1/2, or 'ii' 0 off a constant infusion
  // (rxode2#1728).
  int ssInfDurAbort;
  int *splitBolus;
  int splitBolusN;
  int *splitInfusionBolus;
  int splitInfusionBolusN;
  int *splitBolusInfusion;
  int splitBolusInfusionN;
  rx_fn_pointers fns;
  // rxControl(nonmem=TRUE): PK-type statements read the record time
  // (_rxPkTime(), rxode2#1429)
  int nonmem;
  // rxControl(addlKeepsCov=TRUE): a dose moved by alag() carries its record's
  // covariates; otherwise they are imputed at its actual dosing time (#1584)
  int addlKeepsCov;
  // hidden knots (evid 8) at lagged doses' record times, counted in nobs
  int nknot;
  // rxControl(rateAtDoseTime=TRUE): a modeled rate keeps the value read at its
  // dose; otherwise it is re-read at each data record (rxode2#1586)
  int rateAtDoseTime;
  // rxControl(durAtDoseTime=TRUE): the same for a modeled duration
  int durAtDoseTime;
  // rxControl(doseAtRecord=TRUE): a dose's f(), alag(), rate() and dur(), and
  // the covariates of the records it expands to, are read at its own data
  // record, as NONMEM reads them; otherwise each record reads its own
  int doseAtRecord;
  // rxControl(addlCovAtTime=TRUE): an addl repeat that does not keep its
  // covariates reads a record at its own time (the value in effect then);
  // otherwise only the records before it, as NONMEM does
  int addlCovAtTime;
  // doubles per thread kept for the subject-level values (#1726): the solved
  // model's, or the sum of every model registered in the pool
  int nSubjConst;
  // this solve's generation: a model reads its slice only when it was given
  // its offset for this generation (rxSubjConstSetup)
  int subjConstGen;
  // per parameter, for this solve: 0 holds for the subject, 1 a step-
  // interpolated (locf, nocb, midpoint) time-varying covariate, 2 changes at
  // every call (a smooth covariate or a residual variable drawn per record)
  int *subjConstParKind;
} rx_solve;

typedef void (*rxode2_assignFuns2_t)(rx_solve, rx_solving_options, t_F, t_LAG, t_RATE, t_DUR,t_calc_mtime, t_ME, t_IndF, t_getTime, t_locateTimeIndex, t_handle_evidL,t_getDur);

static inline void sNull(sbuf *sbb) {
  sbb->s = NULL;
  sbb->sN=0;
  sbb->o=0;
}

static inline void lineNull(vLines *sbb) {
  sbb->s = NULL;
  sbb->lProp = NULL;
  sbb->lType = NULL;
  sbb->line = NULL;
  sbb->os = NULL;
  sbb->sN = 0;
  sbb->nL = 0;
  sbb->n  = 0;
  sbb->o  = 0;
}
