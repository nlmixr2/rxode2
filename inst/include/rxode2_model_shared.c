_getRxSolve_t _getRxSolve_;
_simfun simeps;
_simfun simeta;
_simfunI simepsI;
_simfunI simetaI;

_udf_type _evalUdf = NULL;
rx_solve *_solveData = NULL;
rxode2_assign_ptr _assign_ptr = NULL;
_rxRmModelLibType _rxRmModelLib = NULL;
_rxGetModelLibType _rxGetModelLib = NULL;
rxode2_ode_solver_old_c _old_c = NULL;
rxode2_fn0i _ptrid=NULL;
_rxIsCurrentC_type _rxIsCurrentC=NULL;
_rxSumType _sumPS = NULL;
_rxProdType _prodPS = NULL;

rxode2_fn0i _prodType = NULL;
rxode2_fn0i _sumType = NULL;

_update_par_ptr_p _update_par_ptr=NULL;
_update_par_ptr_rd_p _update_par_ptr_rd=NULL;
_rxPkTime_p _rxPkTime=NULL;
_rxDoseTime_p _rxDoseTime=NULL;
_rxLagTime_p _rxLagTime=NULL;
_getParCov_p _getParCov=NULL;
_rxCovSlopeP_p _rxCovSlopeP=NULL;
_rxUpdateAtLag_p _rxUpdateAtLag=NULL;
_rxEsFAtRec_p _rxEsFAtRec=NULL;
_setThreadInd_t _setThreadInd=NULL;
_rxPushDose_t _rxPushDose=NULL;
_rxTte_t _rxTte=NULL;
_rxCross_t _rxCross=NULL;
_rxDydtForce_t _rxDydtForceCb=NULL;
_rxConstIntP _rxDydtForceNp=NULL;
_rxConstIntP _rxLcInlineP=NULL;
linCmtA_p linCmtA;
linCmtB_p linCmtB;
_rx_asgn _rxode2_rxAssignPtr =NULL;
_rx_asgn _rxQr =NULL;

rxode2_fn phi;
rxode2_fn ReLU;
rxode2_fn dReLU;
rxode2_fn GELU;
rxode2_fn dGELU;
rxode2_fn d2GELU;
rxode2_fn d3GELU;
rxode2_fn d4GELU;
rxode2_fn softplus;
rxode2_fn dsoftplus;
rxode2_fn d2softplus;
rxode2_fn d3softplus;
rxode2_fn d4softplus;
rxode2_fn SELU;
rxode2_fn dSELU;
rxode2_fn lReLU;
rxode2_fn dlReLU;
rxode2_fn Swish;
rxode2_fn dSwish;

rxode2_fn2 PReLU;
rxode2_fn2 dPReLU;
rxode2_fn2 dPReLUa;
rxode2_fn2 dPReLUa1;

rxode2_fn2 ELU;
rxode2_fn2 dELU;
rxode2_fn2 d2ELU;
rxode2_fn2 d2aELU;
rxode2_fn2 dELUa;
rxode2_fn2 d2ELUa;

rxode2_fn3 logit;
rxode2_fn3 expit;
rxode2_fn3 probitInv;
rxode2_fn3 probit;
rxode2_fn2 gammap;
rxode2_fn2 gammaq;
rxode2_fn2 lowergamma;
rxode2_fn2 uppergamma;
rxode2_fn2 gammapInv;
rxode2_fn2 gammapDer;
rxode2_fn2 gammapInva;
rxode2_fn2 gammaqInv;
rxode2_fn2 gammaqInva;

/* inverse CDFs for declared non-normal random effects */
rxode2_fn phiU;
rxode2_fn2 gammapDera;
rxode2_fn3 ibeta;
rxode2_fn3 ibetaDer;
rxode2_fn3 ibetaInv;
rxode2_fn3 ibetaDera;
rxode2_fn3 ibetaDerb;
rxode2_fn2 studentTDen;
rxode2_fn2 studentTCdf;
rxode2_fn2 studentTCdfDnu;
rxode2_fn2 studentTInv;

/* eta shape transforms */
rxode2_fn2 exprelD;
rxode2_fn2 etaBoxCox;
rxode2_fn2 etaJohnDraper;
rxode2_fn2 etaYeoJohnson;
rxode2_fn3 absPowLog;
rxode2_fn2 etaHeavyTail;
rxode2_fn3 etaLogit;
rxode2_fn3 etaSinhAsinh;
rxode2_fn3 etaTukeyGH;

rxode2_fn2 rxnorm;
rxode2i_rxbinom rxbinom;
rxode2i_rxbinom rxnbinom;
rxode2i_rxbinom rxnbinomMu;
rxode2_fn2 rxcauchy;
rxode2_fn rxchisq;
rxode2_fn rxexp;
rxode2_fn2 rxf;
rxode2_ifn rxgeom;
rxode2_fn2 rxgamma;
rxode2_fn2 rxbeta;
rxode2_ifn rxpois;
rxode2_fn rxt_;
rxode2_fn2 rxunif;
rxode2_fn2 rxweibull;
rxode2_fn2 rxlnorm;

rxode2i2_fn2 rinorm;
rxode2i2_ribinom ribinom;
rxode2i2_ribinom rinbinom;
rxode2i2_ribinom rinbinomMu;
rxode2i2_fn2 ricauchy;
rxode2i2_fn richisq;
rxode2i2_fn riexp;
rxode2i2_fn2 rif;
rxode2i2_ifn rigeom;
rxode2i2_fn2 rigamma;
rxode2i2_fn2 ribeta;
rxode2i2_ifn ripois;
rxode2i2_fn rit_;
rxode2i2_fn2 riunif;
rxode2i2_fn2 riweibull;

rxode2_llikNormFun _llikNorm;
rxode2_llikNormFun _llikNormDmean;
rxode2_llikNormFun _llikNormDsd;

rxode2_llikPoisFun _llikPois;
rxode2_llikPoisFun _llikPoisDlambda;

rxode2_llikBinomFun _llikBinom;
rxode2_llikBinomFun _llikBinomDprob;

rxode2_llikBinomFun _llikNbinom;
rxode2_llikBinomFun _llikNbinomDprob;

rxode2_llikBinomFun _llikNbinomMu;
rxode2_llikBinomFun _llikNbinomMuDmu;

rxode2_llikBetaFun _llikBeta;
rxode2_llikBetaFun _llikBetaDshape1;
rxode2_llikBetaFun _llikBetaDshape2;

rxode2_llikTFun _llikT;
rxode2_llikTFun _llikTDdf;
rxode2_llikTFun _llikTDmean;
rxode2_llikTFun _llikTDsd;

rxode2_llikChisqFun _llikChisq;
rxode2_llikChisqFun _llikChisqDdf;

rxode2_llikExpFun _llikExp;
rxode2_llikExpFun _llikExpDrate;

rxode2_llikFFun _llikF;
rxode2_llikFFun _llikFDdf1;
rxode2_llikFFun _llikFDdf2;

rxode2_llikGeomFun _llikGeom;
rxode2_llikGeomFun _llikGeomDp;

rxode2_llikUnifFun _llikUnif;
rxode2_llikUnifFun _llikUnifDalpha;
rxode2_llikUnifFun _llikUnifDbeta;

rxode2_llikWeibullFun _llikWeibull;
rxode2_llikWeibullFun _llikWeibullDshape;
rxode2_llikWeibullFun _llikWeibullDscale;

rxode2_llikGammaFun _llikGamma;
rxode2_llikGammaFun _llikGammaDshape;
rxode2_llikGammaFun _llikGammaDrate;

rxode2_llikCauchyFun _llikCauchy;
rxode2_llikCauchyFun _llikCauchyDlocation;
rxode2_llikCauchyFun _llikCauchyDscale;


rxode2_compareFactorVal_fn _compareFactorVal;
rxode2_compareFactorInt_fn _compareFactorInt;

static double _prod(double *input, double *p, int type, int n, ...){
  va_list valist;
  va_start(valist, n);
  for (unsigned int i = 0; i < n; i++){
    input[i] = va_arg(valist, double);
  }
  va_end(valist);
  return _prodPS(input, p, n, type);
}

static double _udf(const char *funName, double *input, int n, ...) {
  if (n == -42) (Rf_error)("%s", "this has a ui user function that cannot be called directly");
  va_list valist;
  va_start(valist, n);
  for (unsigned int i = 0; i < n; i++){
    input[i] = va_arg(valist, double);
  }
  va_end(valist);
  return _evalUdf(funName, n, input);
}

static double _sum(double *input, double *pld, int m, int type, int n, ...){
  va_list valist;
  va_start(valist, n);
  for (unsigned int i = 0; i < n; i++){
    input[i] = va_arg(valist, double);
  }
  va_end(valist);
  double ret = _sumPS(input, n, pld, m, type);
  if (type == 2 && m < 0){
    for (int i = -m; i--;){
      pld[i] = 0.0;
    }
  }
  return ret;
}

static double _sign(unsigned int n, ...) {
  va_list valist;
  va_start(valist, n);
  double s = 1;
  for (unsigned int i = 0; i < n; i++) {
    s = sign(va_arg(valist, double))*s;
    if (s == 0){
      break;
    }
  }
  va_end(valist);
  return s;
}

static double _mix(int _cSub, unsigned int n,  ...) {
  rx_solving_options_ind* ind = &(_solveData->subjects[_cSub]);
  va_list valist;
  double ret = NA_REAL;
  double p = 0.0;
  // In the case of simulating, mixunif is sampled once per patient
  double u = ind->mixunif;
  if (u >= 1.0) {
    // In this case, the mixest is assigned
    ind->mixest = u;
    u = 0;
    int found = 0;
    double v = 0.0;
    va_start(valist, n);
    for (unsigned int i = 0; i < n-1; i+= 2) {
      v = va_arg(valist, double);
      p += va_arg(valist, double);
      if (found == 0) {
        if (trunc(i*0.5 + 1) == trunc(ind->mixest)) {
          // This is the mixture selected
          ret = v;
          found = 1;
          ind->mixunif = u + (p - u)*0.5;
        }
        u = p;
      }
    }
    v = va_arg(valist, double); // other possibility
    if (found == 0) {
      ind->mixunif = u + (1.0 - u)*0.5;
      ret = v;
    }
    va_end(valist);
    return ret;
  } else {
    int found = 0;
    double v = 0.0;
    va_start(valist, n);
    for (unsigned int i = 0; i < n-1; i+= 2) {
      v = va_arg(valist, double);
      p += va_arg(valist, double);
      if (found == 0) {
        if (u < p) {
          ret = v;
          ind->mixest = i*0.5 + 1; // 1-based index
          found = 1;
        }
      }
    }
    v = va_arg(valist, double); // other possibility
    if (found == 0) {
      ind->mixest = _solveData->mixnum;
      ret = v;
    }
    va_end(valist);
    return ret;
  }
}


static __attribute__((unused)) double _rxord(int _cSub, unsigned int n,  ...) {
  rx_solving_options_ind* ind = &(_solveData->subjects[_cSub]);
  if (!ind->inLhs && ind->drawKey == 0) {
    return 1.0;
  }
  va_list valist;
  va_start(valist, n);
  double ret = 1.0;
  double p = 0.0;
  double u = rxunif(0.0, 1.0);
  int found = 0;
  for (unsigned int i = 0; i < n; i++) {
    p += va_arg(valist, double);
    if (!found) {
      if (u < p) {
        ret = (double)(i+1);
        found = 1;
      }
    }
  }
  if (!found) ret =(double)(n+1);
  va_end(valist);
  return ret;
}

static __attribute__((unused)) double _max(unsigned int n, ...) {
  va_list valist;
  va_start(valist, n);
  double mx = NA_REAL;
  double tmp = 0;
  if (n >= 1){
    mx = va_arg(valist, double);
    for (unsigned int i = 1; i < n; i++) {
      tmp = va_arg(valist, double);
      if (tmp>mx) mx=tmp;
    }
    va_end(valist);
  }
  return mx;
}

static __attribute__((unused)) double _min(unsigned int n, ...){
  va_list valist;
  va_start(valist, n);
  double mn = NA_REAL;
  double tmp = 0;
  if (n >= 1){
    mn = va_arg(valist, double);
    for (unsigned int i = 1; i < n; i++){
      tmp = va_arg(valist, double);
      if (tmp<mn) mn=tmp;
    }
    va_end(valist);
  }
  return mn;
}

static void _obs(int _cSub, double _curTime, unsigned int n,  ...) {
  rx_solving_options_ind* _ind = &(_solveData->subjects[_cSub]);
  if (_ind->inLhs) {
    return; // only push observations in ode solving
  }
  va_list valist;
  va_start(valist, n);
  double _t;
  for (unsigned int i = 0; i < n; i++) {
    _t = va_arg(valist, double);
    // push observations after time
    _rxPushDose(_ind, _curTime,
                _curTime + _t, 0, 0, 1, 0, 0, 0, 0, 0);
  }
  va_end(valist);
  return;
}

static __attribute__((unused)) double _transit4P(int cmt, double t, unsigned int id, double n, double mtt, double bio){
  double nd = (double) n;
  double ktr = (nd+1)/mtt;
  double lktr = _safe_log(nd+1)-_safe_log(mtt);
  double tlast = _solveData->subjects[id].tlastS[cmt];
  double dose = _solveData->subjects[id].curDoseS[cmt];
  if (ISNA(dose)) dose = 0.0;
  if (ISNA(tlast)) tlast = 0.0;
  double tad = (t-tlast);
  return exp(_safe_log(bio*dose)+lktr+n*(lktr+_safe_log(tad))-ktr*(tad)-lgamma1p(nd));
}

static __attribute__((unused)) double _transit3P(int cmt, double t, unsigned int id, double n, double mtt){
  double nd = (double) n;
  double ktr = (nd+1)/mtt;
  double lktr = _safe_log(nd+1)-_safe_log(mtt);
  double tlast = _solveData->subjects[id].tlastS[cmt];
  if (ISNA(tlast)) tlast = 0.0;
  double tad = t-tlast;
  double podo = _solveData->subjects[id].curDoseS[cmt];
  if (ISNA(podo)) podo = 0.0;
  return exp(_safe_log(podo)+lktr+n*(lktr+_safe_log(tad))-ktr*(tad)-lgamma1p(nd));
}

// delay(state, T): value of ODE state `i` at time (t - T), used for delay
// differential equations (Monolix delay() semantics).  Before the start of
// integration the constant initial-condition history is returned.  Otherwise
// the value is interpolated from the per-subject dense history recorded by the
// solver, using the same 8th-order Dormand-Prince interpolant as dop853's
// contd8(), so delayed states are obtained to the full accuracy of the solve.
// Subject's evaluated initial state x(0) (rxode2#1441), else the literal one.
static inline double _rxDelayIni(rx_solving_options_ind *_ind, int i) {
  if (i < _ind->delayIniN) return _ind->delayIni[i];
  return _solveData->op->inits[i];
}
// Lagged time t - T on the delay history's clock; also learns the smallest and
// largest delays.  While handleSS() iterates (rxode2#1447) the clock is virtual
// (delayTOff) and a delay longer than the dosing interval reads the previous
// interval (the periodic orbit) rather than the start-up transient; for a
// constant steady state (ii = 0) any recent interval (half the smallest delay).
static inline double _rxDelayTd(rx_solving_options_ind *_ind, double t, double T) {
  if (T > 0.0 && T < _ind->delayMinT) _ind->delayMinT = T;
  if (T > _ind->delayMaxT) _ind->delayMaxT = T;
  double td = t + _ind->delayTOff - T;
  if (_ind->delaySS) {
    double ii = _ind->delaySSii > 0.0 ? _ind->delaySSii : 0.5 * _ind->delayMinT;
    if (ii > 0.0 && isfinite(ii) && T > ii) td += ii * (floor(T / ii) - 1.0);
  }
  return td;
}
// Side of a dose's jump that a read exactly at the dose time (t = t_dose + T)
// takes.  The dose modifiers f(), alag(), rate() and dur() and their event
// sensitivities (_rxFlag 4-7; 5 for the event-sensitivity derivatives, except
// dMt, 8, and dLagJac, 12) read the left limit, the pre-dose value, as the
// dose they define is evaluated before it is given.  Every other read (the ODE
// right-hand side, Jacobian, outputs) reads the right limit, the post-dose
// value, except at the history start (the pre-history).  The left limit allows
// the rounding of t - T, which cancels, so it is sized from the operands; -1
// asks for the right limit.
static inline double _rxDelayTol(rx_solving_options_ind *_ind, double t, double T,
                                 double td) {
  if (_ind->_rxFlag < 4 || _ind->_rxFlag > 7) return -1.0;  // right limit
  double a = fmax(fabs(t + _ind->delayTOff), fabs(T));
  return 64.0 * DBL_EPSILON * fmax(1.0, fmax(a, fabs(td)));
}
// Before the history (the pre-history), including its start.
static inline int _rxDelayPre(rx_solving_options_ind *_ind, double td, double tol) {
  return td <= _ind->delayT0 + fmax(tol, 0.0);
}
// Record of the history step holding td: the last with t_old <= td.  For the
// left limit (tol >= 0), a td on (within tol of) a step start that the
// previous step reaches (ends on, or overshoots) reads the previous step, at
// no later than its end (*td is clamped there).
static inline double *_rxDelayRec(double *hist, int nrec, int stride, double *td,
                                  double tol) {
  int lo = 0, hi = nrec - 1;
  while (lo < hi) {
    int mid = (lo + hi + 1) / 2;
    if (hist[(size_t) mid * stride + (stride - 3)] <= *td) lo = mid; else hi = mid - 1;
  }
  if (tol >= 0.0 && lo > 0) {
    double start = hist[(size_t) lo * stride + (stride - 3)];
    double *prev = hist + (size_t) (lo - 1) * stride;
    double end = prev[stride - 3] + prev[stride - 2];
    if (*td - start <= tol && prev[stride - 2] > 0.0 && end >= start - tol) {
      if (*td > end) *td = end;
      return prev;
    }
  }
  return hist + (size_t) lo * stride;
}
// forward declaration of the model's non-constant pre-history (past()); the
// default (no past()) returns the constant initial condition.
static __attribute__((unused)) double _rxPast(int _cSub, int _cmt, double __t, double *__zzStateVar__);
// _rxPast() sets _rxFlag (its own line-evaluation mode); a dose modifier's
// (4-7) is restored, as it picks the side of its later delay() reads.
static inline double _rxDelayPast(rx_solving_options_ind *_ind, int i, double td) {
  int flag = _ind->_rxFlag;
  double v = _rxPast(_ind->id, i, td, (double*)0);
  if (flag >= 4 && flag <= 7) _ind->_rxFlag = flag;
  return v;
}
static __attribute__((unused)) double _rxDelay(rx_solving_options_ind *_ind, int i, double t, double T) {
  // also learns the smallest delay so the solver can cap its step size and
  // never step over the delay (keeping the lagged time inside recorded history)
  double td = _rxDelayTd(_ind, t, T);
  double tol = _rxDelayTol(_ind, t, T, td);
  if (!_ind->delayHistOn || _ind->delayHistN == 0 || _rxDelayPre(_ind, td, tol)) {
    return _rxDelayPast(_ind, i, td);   // pre-history: user past() or constant IC
  }
  int n = _ind->delayHistNeq;
  int stride = _ind->delayHistStride;
  double *hist = _ind->delayHist;
  // History stores only the states delay() looks back on; map this state's ODE
  // index to its compact history column.
  int col = _solveData->op->delayCol[i];
  if (col < 0) {
    return _rxDelayPast(_ind, i, td);   // defensive: past() or constant IC
  }
  // Records are sorted by increasing step start time (xold) and cover
  // contiguous intervals [xold, xold+h].  _rxDelayRec() finds the step holding
  // td (at a step boundary, the side _rxDelayTol() picks); its dense polynomial
  // interpolates td (extrapolating slightly when td falls in the in-progress,
  // not-yet-recorded step, i.e. a delay below the current step size).
  // t_old, h and the per-record solver type are stored in the last three slots
  // of every record, regardless of solver, so the bracketing search and the
  // interpolation dispatch are uniform even when a solve mixes dop853 and ros4
  // steps (the dense AutoSwitch composite).
  double *rec = _rxDelayRec(hist, _ind->delayHistN, stride, &td, tol);
  double xold = rec[stride - 3];
  double h    = rec[stride - 2];
  double s  = (td - xold) / h;
  if (rec[stride - 1] == 1.0) {
    // ros4 dense output is a cubic; reconstruct it from the four samples
    // stored at s = 0, 1/3, 2/3, 1 via Lagrange interpolation.
    double L0 = -4.5 * (s - 1.0/3.0) * (s - 2.0/3.0) * (s - 1.0);
    double L1 = 13.5 * s * (s - 2.0/3.0) * (s - 1.0);
    double L2 = -13.5 * s * (s - 1.0/3.0) * (s - 1.0);
    double L3 = 4.5 * s * (s - 1.0/3.0) * (s - 2.0/3.0);
    return L0 * rec[0 * n + col] + L1 * rec[1 * n + col] +
           L2 * rec[2 * n + col] + L3 * rec[3 * n + col];
  }
  // dop853 8th-order dense interpolant (same polynomial as contd8())
  double s1 = 1.0 - s;
  return rec[0 * n + col] + s * (rec[1 * n + col] + s1 * (rec[2 * n + col] +
         s * (rec[3 * n + col] + s1 * (rec[4 * n + col] + s * (rec[5 * n + col] +
         s1 * (rec[6 * n + col] + s * rec[7 * n + col]))))));
}

// n-th (1-3) time-derivative of the pre-history past() at td = t - T:
// fourth-order one-sided differences, backward, or forward near the start of the
// history, so only times in [t0 - T, t0], where past() is defined, are read.
// Exactly 0 for the constant initial-condition history.
static __attribute__((unused)) double _rxPastD(rx_solving_options_ind *_ind, int i, double td, double T, int n) {
  static const double w[3][7] = {
    {25.0, -48.0, 36.0, -16.0, 3.0, 0.0, 0.0},
    {45.0, -154.0, 214.0, -156.0, 61.0, -10.0, 0.0},
    {49.0, -232.0, 461.0, -496.0, 307.0, -104.0, 15.0}};
  static const double den[3] = {12.0, 12.0, 8.0};
  static const double h0[3] = {1e-3, 3e-3, 1e-2};
  double h = h0[n - 1] * fmax(1.0, 1e-3 * fabs(td));
  if (T > 0.0 && h > T / 12.0) h = T / 12.0;  // the stencil fits in half of T
  if (td - (n + 3) * h < _ind->delayT0 - T) h = -h;
  int flag = _ind->_rxFlag;  // _rxPast() sets its own
  double f0 = _rxPast(_ind->id, i, td, (double*)0);
  double sum = 0.0;
  // the weights sum to 0: differences from f0 keep a constant history exact
  for (int k = 1; k < 4 + n; k++) {
    sum += w[n - 1][k] * (_rxPast(_ind->id, i, td - k * h, (double*)0) - f0);
  }
  _ind->_rxFlag = flag;
  double hn = h;
  for (int k = 1; k < n; k++) hn *= h;
  return sum / (den[n - 1] * hn);
}

// rxDelayD(state, T): time-derivative d/dt'[state(t')] at t' = t - T, i.e. the
// derivative of the dense history interpolant.  Used by the forward-sensitivity
// machinery for parameter-dependent delays (delay durations that depend on an
// estimated parameter).  Before the start of integration it is the derivative
// of past(), 0 for the constant initial condition.
static __attribute__((unused)) double _rxDelayD(rx_solving_options_ind *_ind, int i, double t, double T) {
  double td = _rxDelayTd(_ind, t, T);
  double tol = _rxDelayTol(_ind, t, T, td);
  if (!_ind->delayHistOn || _ind->delayHistN == 0 || _rxDelayPre(_ind, td, tol)) {
    return _rxPastD(_ind, i, td, T, 1);
  }
  int n = _ind->delayHistNeq;
  int stride = _ind->delayHistStride;
  double *hist = _ind->delayHist;
  int col = _solveData->op->delayCol[i];
  if (col < 0) {
    return _rxPastD(_ind, i, td, T, 1);
  }
  double *rec = _rxDelayRec(hist, _ind->delayHistN, stride, &td, tol);
  double xold = rec[stride - 3];
  double h    = rec[stride - 2];
  double s  = (td - xold) / h;
  if (rec[stride - 1] == 1.0) {
    // derivative of the ros4 cubic Lagrange interpolant (nodes 0,1/3,2/3,1)
    double a = s - 1.0/3.0, b = s - 2.0/3.0, c = s - 1.0;
    double L0d = -4.5 * (b*c + a*c + a*b);
    double L1d = 13.5 * (b*c + s*c + s*b);
    double L2d = -13.5 * (a*c + s*c + s*a);
    double L3d = 4.5 * (a*b + s*b + s*a);
    return (L0d * rec[0 * n + col] + L1d * rec[1 * n + col] +
            L2d * rec[2 * n + col] + L3d * rec[3 * n + col]) / h;
  }
  // derivative of the dop853 8th-order interpolant: dy/dt' = (1/h) dy/ds,
  // computed from the same nested (Horner) form as _rxDelay by carrying the
  // value and its s-derivative together through each level (s1 = 1 - s).
  double s1 = 1.0 - s;
  double c0 = rec[0*n+col], c1 = rec[1*n+col], c2 = rec[2*n+col], c3 = rec[3*n+col];
  double c4 = rec[4*n+col], c5 = rec[5*n+col], c6 = rec[6*n+col], c7 = rec[7*n+col];
  double a6 = c6 + s * c7,    a6d = c7;
  double a5 = c5 + s1 * a6,   a5d = -a6 + s1 * a6d;
  double a4 = c4 + s * a5,    a4d = a5 + s * a5d;
  double a3 = c3 + s1 * a4,   a3d = -a4 + s1 * a4d;
  double a2 = c2 + s * a3,    a2d = a3 + s * a3d;
  double a1 = c1 + s1 * a2,   a1d = -a2 + s1 * a2d;
  double yd = a1 + s * a1d;   // d/ds of (c0 + s*a1)
  return yd / h;
}

// rxDelayD2(state, T): second time-derivative d^2/dt'^2[state(t')] at t' = t - T,
// i.e. the second derivative of the dense history interpolant.  Used by the
// second-order forward sensitivities of parameter-dependent delays.  Before the
// start of integration, the derivative of past().
static __attribute__((unused)) double _rxDelayD2(rx_solving_options_ind *_ind, int i, double t, double T) {
  double td = _rxDelayTd(_ind, t, T);
  double tol = _rxDelayTol(_ind, t, T, td);
  if (!_ind->delayHistOn || _ind->delayHistN == 0 || _rxDelayPre(_ind, td, tol)) {
    return _rxPastD(_ind, i, td, T, 2);
  }
  int n = _ind->delayHistNeq;
  int stride = _ind->delayHistStride;
  double *hist = _ind->delayHist;
  int col = _solveData->op->delayCol[i];
  if (col < 0) return _rxPastD(_ind, i, td, T, 2);
  double *rec = _rxDelayRec(hist, _ind->delayHistN, stride, &td, tol);
  double xold = rec[stride - 3];
  double h    = rec[stride - 2];
  double s  = (td - xold) / h;
  if (rec[stride - 1] == 1.0) {
    // second derivative of the ros4 cubic Lagrange interpolant (linear in s):
    // for a cubic (s-a)(s-b)(s-c), d^2/ds^2 = 6s - 2(a+b+c).
    double L0dd = -4.5 * (6.0 * s - 4.0);            // nodes 1/3,2/3,1 -> sum 2
    double L1dd = 13.5 * (6.0 * s - 10.0 / 3.0);     // nodes 0,2/3,1   -> sum 5/3
    double L2dd = -13.5 * (6.0 * s - 8.0 / 3.0);     // nodes 0,1/3,1   -> sum 4/3
    double L3dd = 4.5 * (6.0 * s - 2.0);             // nodes 0,1/3,2/3 -> sum 1
    return (L0dd * rec[0 * n + col] + L1dd * rec[1 * n + col] +
            L2dd * rec[2 * n + col] + L3dd * rec[3 * n + col]) / (h * h);
  }
  // second derivative of the dop853 8th-order interpolant: d^2y/dt'^2 =
  // (1/h^2) d^2y/ds^2, carrying value, first and second s-derivatives through
  // the same nested Horner form (d^2/ds^2 of c+s*A = 2A'+s*A''; of c+s1*A =
  // -2A'+s1*A'').
  double s1 = 1.0 - s;
  double c0 = rec[0*n+col], c1 = rec[1*n+col], c2 = rec[2*n+col], c3 = rec[3*n+col];
  double c4 = rec[4*n+col], c5 = rec[5*n+col], c6 = rec[6*n+col], c7 = rec[7*n+col];
  double a6 = c6 + s * c7,    a6d = c7,            a6dd = 0.0;
  double a5 = c5 + s1 * a6,   a5d = -a6 + s1 * a6d, a5dd = -2.0 * a6d + s1 * a6dd;
  double a4 = c4 + s * a5,    a4d = a5 + s * a5d,   a4dd = 2.0 * a5d + s * a5dd;
  double a3 = c3 + s1 * a4,   a3d = -a4 + s1 * a4d, a3dd = -2.0 * a4d + s1 * a4dd;
  double a2 = c2 + s * a3,    a2d = a3 + s * a3d,   a2dd = 2.0 * a3d + s * a3dd;
  double a1 = c1 + s1 * a2,   a1d = -a2 + s1 * a2d, a1dd = -2.0 * a2d + s1 * a2dd;
  (void) a1;
  double ydd = 2.0 * a1d + s * a1dd;   // d^2/ds^2 of (c0 + s*a1)
  return ydd / (h * h);
}

// rxDelayD3(state, T): third time-derivative d^3/dt'^3[state(t')] at t' = t - T.
// Used by the third-order forward sensitivities of parameter-dependent delays
// (breaking-point jump terms).  Before the start of integration, the derivative
// of past().
static __attribute__((unused)) double _rxDelayD3(rx_solving_options_ind *_ind, int i, double t, double T) {
  double td = _rxDelayTd(_ind, t, T);
  double tol = _rxDelayTol(_ind, t, T, td);
  if (!_ind->delayHistOn || _ind->delayHistN == 0 || _rxDelayPre(_ind, td, tol)) {
    return _rxPastD(_ind, i, td, T, 3);
  }
  int n = _ind->delayHistNeq;
  int stride = _ind->delayHistStride;
  double *hist = _ind->delayHist;
  int col = _solveData->op->delayCol[i];
  if (col < 0) return _rxPastD(_ind, i, td, T, 3);
  double *rec = _rxDelayRec(hist, _ind->delayHistN, stride, &td, tol);
  double xold = rec[stride - 3];
  double h    = rec[stride - 2];
  double s  = (td - xold) / h;
  if (rec[stride - 1] == 1.0) {
    // third derivative of the ros4 cubic Lagrange interpolant is constant
    // (6 * leading coefficient); any higher derivative is 0.
    return (-27.0 * rec[0 * n + col] + 81.0 * rec[1 * n + col] +
            -81.0 * rec[2 * n + col] + 27.0 * rec[3 * n + col]) / (h * h * h);
  }
  // third derivative of the dop853 8th-order interpolant: d^3y/dt'^3 =
  // (1/h^3) d^3y/ds^3, carrying value + first/second/third s-derivatives
  // (d^3/ds^3 of c+s*A = 3A''+s*A'''; of c+s1*A = -3A''+s1*A''').
  double s1 = 1.0 - s;
  double c0 = rec[0*n+col], c1 = rec[1*n+col], c2 = rec[2*n+col], c3 = rec[3*n+col];
  double c4 = rec[4*n+col], c5 = rec[5*n+col], c6 = rec[6*n+col], c7 = rec[7*n+col];
  double a6 = c6 + s * c7,   a6d = c7,             a6dd = 0.0,                  a6ddd = 0.0;
  double a5 = c5 + s1 * a6,  a5d = -a6 + s1 * a6d, a5dd = -2.0*a6d + s1*a6dd,   a5ddd = -3.0*a6dd + s1*a6ddd;
  double a4 = c4 + s * a5,   a4d = a5 + s * a5d,   a4dd = 2.0*a5d + s*a5dd,     a4ddd = 3.0*a5dd + s*a5ddd;
  double a3 = c3 + s1 * a4,  a3d = -a4 + s1 * a4d, a3dd = -2.0*a4d + s1*a4dd,   a3ddd = -3.0*a4dd + s1*a4ddd;
  double a2 = c2 + s * a3,   a2d = a3 + s * a3d,   a2dd = 2.0*a3d + s*a3dd,     a2ddd = 3.0*a3dd + s*a3ddd;
  double a1 = c1 + s1 * a2,  a1d = -a2 + s1 * a2d, a1dd = -2.0*a2d + s1*a2dd,   a1ddd = -3.0*a2dd + s1*a2ddd;
  (void) a1; (void) a1d;
  double yddd = 3.0 * a1dd + s * a1ddd;   // d^3/ds^3 of (c0 + s*a1)
  return yddd / (h * h * h);
}

void _assignFuns0(void) {
  _evalUdf = (_udf_type) R_GetCCallable("rxode2", "_rxode2_evalUdf");
  _getRxSolve_ = (_getRxSolve_t) R_GetCCallable("rxode2","getRxSolve_");
  _assign_ptr=(rxode2_assign_ptr) R_GetCCallable("rxode2","rxode2_assign_fn_pointers");
  _rxRmModelLib=(_rxRmModelLibType) R_GetCCallable("rxode2","rxRmModelLib");
  _rxGetModelLib=(_rxGetModelLibType) R_GetCCallable("rxode2","rxGetModelLib");
  _rxode2_rxAssignPtr=(_rx_asgn)R_GetCCallable("rxode2","_rxode2_rxAssignPtr");
  _rxQr=(_rx_asgn)R_GetCCallable("rxode2","_rxode2_rxQr");
  _rxIsCurrentC = (_rxIsCurrentC_type)R_GetCCallable("rxode2","rxIsCurrentC");
  _sumPS  = (_rxSumType) R_GetCCallable("PreciseSums","PreciseSums_sum_r");
  _prodPS = (_rxProdType) R_GetCCallable("PreciseSums","PreciseSums_prod_r");
  _prodType=(rxode2_fn0i)R_GetCCallable("PreciseSums", "PreciseSums_prod_get");
  _sumType=(rxode2_fn0i)R_GetCCallable("PreciseSums", "PreciseSums_sum_get");
  _ptrid=(rxode2_fn0i)R_GetCCallable("rxode2", "rxode2_current_fn_pointer_id");
  _compareFactorVal=(rxode2_compareFactorVal_fn) R_GetCCallable("rxode2", "compareFactorVal");
  _compareFactorInt=(rxode2_compareFactorInt_fn) R_GetCCallable("rxode2", "compareFactorInt");
  _update_par_ptr = (_update_par_ptr_p) R_GetCCallable("rxode2","_update_par_ptr");
  _update_par_ptr_rd = (_update_par_ptr_rd_p) R_GetCCallable("rxode2","_update_par_ptr_rd");
  _rxPkTime = (_rxPkTime_p) R_GetCCallable("rxode2","_rxPkTime");
  _rxDoseTime = (_rxDoseTime_p) R_GetCCallable("rxode2","_rxDoseTime");
  _rxLagTime = (_rxLagTime_p) R_GetCCallable("rxode2","_rxLagTime");
  _getParCov = (_getParCov_p) R_GetCCallable("rxode2","_getParCov");
  _rxCovSlopeP = (_rxCovSlopeP_p) R_GetCCallable("rxode2","_rxCovSlopeP");
  _rxUpdateAtLag = (_rxUpdateAtLag_p) R_GetCCallable("rxode2","_rxUpdateAtLag");
  _rxEsFAtRec = (_rxEsFAtRec_p) R_GetCCallable("rxode2","_rxEsFAtRec");
  _setThreadInd = (_setThreadInd_t) R_GetCCallable("rxode2","_setThreadInd");
  _rxPushDose   = (_rxPushDose_t)   R_GetCCallable("rxode2","_rxPushDose");
  _rxTte        = (_rxTte_t)        R_GetCCallable("rxode2","_rxTte");
  _rxCross      = (_rxCross_t)      R_GetCCallable("rxode2","_rxCross");
  _rxDydtForceCb= (_rxDydtForce_t)  R_GetCCallable("rxode2","rxCallDydtForce");
  _rxDydtForceNp= ((_rxDydtForceNPtr_t) R_GetCCallable("rxode2","rxDydtForceNPtr"))();
  _rxLcInlineP = ((_rxLcInlinePtr_t) R_GetCCallable("rxode2","rxLcInlinePtr"))();
  // dynamic start
  // Flags, read by inst/tools/workaround.R to build the translation tables
  // (defaults threadSafe=1, gpuSafe=0): a trailing '// gpuSafe' marks a
  // function with a device (OpenCL) version in inst/include/rxode2gpu, and
  // '// threadSafe=0' one that is not thread safe.  Builtin functions (C math
  // and rxode2.h, not registered here) with a device version:
  // builtin gpuSafe: round beta digamma trigamma logspace_add logspace_sub
  // builtin gpuSafe: fmax2 fmin2 fsign fprec fround ftrunc erfinv dabs dabs2
  // builtin gpuSafe: abs1 dabs1 phiU probit probitInv rxTBS rxTBSi rxTBSd
  // builtin gpuSafe: rxTBSd2 rxTBSdL rxTBSdL2 rxTBSdLx gammap gammaq gammapDer
  // builtin gpuSafe: gammapInv gammapInva gammaqInv gammaqInva lowergamma
  // builtin gpuSafe: uppergamma gammapDera ibeta ibetaDer ibetaInv ibetaDera
  // builtin gpuSafe: ibetaDerb studentTDen studentTCdf studentTCdfDnu
  // builtin gpuSafe: studentTInv lgamma abs acos acosh asin asinh atan atan2
  // builtin gpuSafe: atanh cos cosh erf erfc exp gamma log sin sinh sqrt tan
  // builtin gpuSafe: tanh floor ceil ceiling trunc sign max min logit expit
  // builtin gpuSafe: gammafn lgammafn loggamma log1p expm1 factorial lfactorial
  // builtin gpuSafe: lgamma1p log10 log2 phi normcdf fabs pow R_pow R_pow_di
  // builtin gpuSafe: Rx_pow_di Rx_pow is.nan is.na is.finite is.infinite ! ==
  // builtin gpuSafe: != >= <= < > && || & |
  linCmtA=(linCmtA_p)R_GetCCallable("rxode2", "linCmtA");
  linCmtB=(linCmtB_p)R_GetCCallable("rxode2", "linCmtB");
  rxnorm = (rxode2i_fn2)R_GetCCallable("rxode2", "rxnorm");
  rxbinom = (rxode2i_rxbinom)R_GetCCallable("rxode2","rxbinom");
  rxnbinom = (rxode2i_rxbinom)R_GetCCallable("rxode2","rxnbinom");
  rxnbinomMu = (rxode2i_rxbinom)R_GetCCallable("rxode2","rxnbinomMu");
  rxcauchy = (rxode2_fn2)R_GetCCallable("rxode2","rxcauchy") ;
  rxchisq = (rxode2_fn)R_GetCCallable("rxode2","rxchisq") ;
  rxexp = (rxode2_fn)R_GetCCallable("rxode2","rxexp");
  rxf = (rxode2_fn2)R_GetCCallable("rxode2","rxf");
  rxgeom = (rxode2_ifn)R_GetCCallable("rxode2","rxgeom");
  rxgamma = (rxode2_fn2)R_GetCCallable("rxode2","rxgamma");
  rxbeta = (rxode2_fn2)R_GetCCallable("rxode2","rxbeta");
  rxpois = (rxode2_ifn)R_GetCCallable("rxode2","rxpois");
  rxt_ = (rxode2_fn)R_GetCCallable("rxode2","rxt_");
  rxunif = (rxode2_fn2)R_GetCCallable("rxode2","rxunif");
  rxweibull = (rxode2_fn2)R_GetCCallable("rxode2","rxweibull");
  rxlnorm = (rxode2_fn2)R_GetCCallable("rxode2","rxlnorm");
  rinorm = (rxode2i2_fn2)R_GetCCallable("rxode2", "rinorm");
  ribinom = (rxode2i2_ribinom)R_GetCCallable("rxode2","ribinom");
  rinbinom = (rxode2i2_ribinom)R_GetCCallable("rxode2","rinbinom");
  rinbinomMu = (rxode2i2_ribinom)R_GetCCallable("rxode2","rinbinomMu");
  ricauchy = (rxode2i2_fn2)R_GetCCallable("rxode2","ricauchy");
  richisq = (rxode2i2_fn)R_GetCCallable("rxode2","richisq");
  riexp = (rxode2i2_fn)R_GetCCallable("rxode2","riexp");
  rif = (rxode2i2_fn2)R_GetCCallable("rxode2","rif");
  rigeom = (rxode2i2_ifn)R_GetCCallable("rxode2","rigeom");
  rigamma = (rxode2i2_fn2)R_GetCCallable("rxode2","rigamma");
  ribeta = (rxode2i2_fn2)R_GetCCallable("rxode2","ribeta");
  ripois = (rxode2i2_ifn)R_GetCCallable("rxode2","ripois");
  rit_ = (rxode2i2_fn)R_GetCCallable("rxode2","rit_");
  riunif = (rxode2i2_fn2)R_GetCCallable("rxode2","riunif");
  riweibull = (rxode2i2_fn2)R_GetCCallable("rxode2","riweibull");
  ReLU = (rxode2_fn)R_GetCCallable("rxode2","ReLU"); // gpuSafe
  dReLU = (rxode2_fn)R_GetCCallable("rxode2","dReLU"); // gpuSafe
  GELU = (rxode2_fn)R_GetCCallable("rxode2","GELU"); // gpuSafe
  dGELU = (rxode2_fn)R_GetCCallable("rxode2","dGELU"); // gpuSafe
  d2GELU = (rxode2_fn)R_GetCCallable("rxode2","d2GELU"); // gpuSafe
  d3GELU = (rxode2_fn)R_GetCCallable("rxode2","d3GELU"); // gpuSafe
  d4GELU = (rxode2_fn)R_GetCCallable("rxode2","d4GELU"); // gpuSafe
  softplus = (rxode2_fn)R_GetCCallable("rxode2","softplus"); // gpuSafe
  dsoftplus = (rxode2_fn)R_GetCCallable("rxode2","dsoftplus"); // gpuSafe
  d2softplus = (rxode2_fn)R_GetCCallable("rxode2","d2softplus"); // gpuSafe
  d3softplus = (rxode2_fn)R_GetCCallable("rxode2","d3softplus"); // gpuSafe
  d4softplus = (rxode2_fn)R_GetCCallable("rxode2","d4softplus"); // gpuSafe
  SELU = (rxode2_fn)R_GetCCallable("rxode2","SELU"); // gpuSafe
  dSELU = (rxode2_fn)R_GetCCallable("rxode2","dSELU"); // gpuSafe
  lReLU = (rxode2_fn)R_GetCCallable("rxode2","lReLU"); // gpuSafe
  dlReLU = (rxode2_fn)R_GetCCallable("rxode2","dlReLU"); // gpuSafe
  Swish = (rxode2_fn)R_GetCCallable("rxode2","Swish"); // gpuSafe
  dSwish = (rxode2_fn)R_GetCCallable("rxode2","dSwish"); // gpuSafe
  PReLU = (rxode2_fn2)R_GetCCallable("rxode2","PReLU"); // gpuSafe
  dPReLU = (rxode2_fn2)R_GetCCallable("rxode2","dPReLU"); // gpuSafe
  dPReLUa = (rxode2_fn2)R_GetCCallable("rxode2","dPReLUa"); // gpuSafe
  dPReLUa1 = (rxode2_fn2)R_GetCCallable("rxode2","dPReLUa1"); // gpuSafe
  ELU = (rxode2_fn2)R_GetCCallable("rxode2","ELU"); // gpuSafe
  dELU = (rxode2_fn2)R_GetCCallable("rxode2","dELU"); // gpuSafe
  d2ELU = (rxode2_fn2)R_GetCCallable("rxode2","d2ELU"); // gpuSafe
  d2aELU = (rxode2_fn2)R_GetCCallable("rxode2","d2aELU"); // gpuSafe
  dELUa = (rxode2_fn2)R_GetCCallable("rxode2","dELUa"); // gpuSafe
  d2ELUa = (rxode2_fn2)R_GetCCallable("rxode2","d2ELUa"); // gpuSafe
  phi = (rxode2_fn)R_GetCCallable("rxode2","phi"); // gpuSafe

  gammap = (rxode2_fn2) R_GetCCallable("rxode2","gammap"); // gpuSafe
  gammaq = (rxode2_fn2) R_GetCCallable("rxode2","gammaq"); // gpuSafe
  gammapInv = (rxode2_fn2) R_GetCCallable("rxode2","gammapInv"); // gpuSafe
  gammapInva = (rxode2_fn2) R_GetCCallable("rxode2","gammapInva"); // gpuSafe
  gammaqInv = (rxode2_fn2) R_GetCCallable("rxode2","gammaqInv"); // gpuSafe
  gammaqInva = (rxode2_fn2) R_GetCCallable("rxode2","gammaqInva"); // gpuSafe
  uppergamma = (rxode2_fn2) R_GetCCallable("rxode2","uppergamma"); // gpuSafe
  lowergamma = (rxode2_fn2) R_GetCCallable("rxode2","lowergamma"); // gpuSafe
  gammapDer  = (rxode2_fn2) R_GetCCallable("rxode2","gammapDer"); // gpuSafe
  phiU = (rxode2_fn) R_GetCCallable("rxode2","phiU"); // gpuSafe
  gammapDera = (rxode2_fn2) R_GetCCallable("rxode2","gammapDera"); // gpuSafe
  ibeta = (rxode2_fn3) R_GetCCallable("rxode2","ibeta"); // gpuSafe
  ibetaDer = (rxode2_fn3) R_GetCCallable("rxode2","ibetaDer"); // gpuSafe
  ibetaInv = (rxode2_fn3) R_GetCCallable("rxode2","ibetaInv"); // gpuSafe
  ibetaDera = (rxode2_fn3) R_GetCCallable("rxode2","ibetaDera"); // gpuSafe
  ibetaDerb = (rxode2_fn3) R_GetCCallable("rxode2","ibetaDerb"); // gpuSafe
  studentTDen = (rxode2_fn2) R_GetCCallable("rxode2","studentTDen"); // gpuSafe
  studentTCdf = (rxode2_fn2) R_GetCCallable("rxode2","studentTCdf"); // gpuSafe
  studentTCdfDnu = (rxode2_fn2) R_GetCCallable("rxode2","studentTCdfDnu"); // gpuSafe
  studentTInv = (rxode2_fn2) R_GetCCallable("rxode2","studentTInv"); // gpuSafe
  exprelD = (rxode2_fn2) R_GetCCallable("rxode2","exprelD");
  etaBoxCox = (rxode2_fn2) R_GetCCallable("rxode2","etaBoxCox");
  etaJohnDraper = (rxode2_fn2) R_GetCCallable("rxode2","etaJohnDraper");
  etaYeoJohnson = (rxode2_fn2) R_GetCCallable("rxode2","etaYeoJohnson");
  absPowLog = (rxode2_fn3) R_GetCCallable("rxode2","absPowLog");
  etaHeavyTail = (rxode2_fn2) R_GetCCallable("rxode2","etaHeavyTail");
  etaLogit = (rxode2_fn3) R_GetCCallable("rxode2","etaLogit");
  etaSinhAsinh = (rxode2_fn3) R_GetCCallable("rxode2","etaSinhAsinh");
  etaTukeyGH = (rxode2_fn3) R_GetCCallable("rxode2","etaTukeyGH");
  logit = (rxode2_fn3) R_GetCCallable("rxode2", "logit"); // gpuSafe
  probit = (rxode2_fn3) R_GetCCallable("rxode2", "probit"); // gpuSafe
  expit = (rxode2_fn3) R_GetCCallable("rxode2", "expit"); // gpuSafe
  probitInv = (rxode2_fn3) R_GetCCallable("rxode2", "probitInv"); // gpuSafe
  simeta =(_simfun) R_GetCCallable("rxode2", "simeta");
  simeps =(_simfun) R_GetCCallable("rxode2", "simeps");
  simetaI =(_simfunI) R_GetCCallable("rxode2", "simetaI");
  simepsI =(_simfunI) R_GetCCallable("rxode2", "simepsI");

  _llikNorm=(rxode2_llikNormFun) R_GetCCallable("rxode2ll","rxLlikNorm");
  _llikNormDmean=(rxode2_llikNormFun) R_GetCCallable("rxode2ll","rxLlikNormDmean");
  _llikNormDsd=(rxode2_llikNormFun) R_GetCCallable("rxode2ll","rxLlikNormDsd");

  _llikPois        = (rxode2_llikPoisFun) R_GetCCallable("rxode2ll","rxLlikPois");
  _llikPoisDlambda = (rxode2_llikPoisFun) R_GetCCallable("rxode2ll","rxLlikPoisDlambda");

  _llikBinom = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikBinom");
  _llikBinomDprob = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikBinomDprob");

  _llikNbinom = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikNbinom");
  _llikNbinomDprob = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikNbinomDprob");

  _llikNbinomMu = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikNbinomMu");
  _llikNbinomMuDmu = (rxode2_llikBinomFun) R_GetCCallable("rxode2ll", "rxLlikNbinomMuDmu");

  _llikBeta = (rxode2_llikBetaFun)   R_GetCCallable("rxode2ll", "rxLlikBeta");
  _llikBetaDshape1 = (rxode2_llikBetaFun) R_GetCCallable("rxode2ll", "rxLlikBetaDshape1");
  _llikBetaDshape2 = (rxode2_llikBetaFun) R_GetCCallable("rxode2ll", "rxLlikBetaDshape2");

  _llikT = (rxode2_llikTFun)   R_GetCCallable("rxode2ll", "rxLlikT");
  _llikTDdf = (rxode2_llikTFun) R_GetCCallable("rxode2ll", "rxLlikTDdf");
  _llikTDmean = (rxode2_llikTFun) R_GetCCallable("rxode2ll", "rxLlikTDmean");
  _llikTDsd = (rxode2_llikTFun) R_GetCCallable("rxode2ll", "rxLlikTDsd");
  _llikChisq    = (rxode2_llikChisqFun) R_GetCCallable("rxode2ll", "rxLlikChisq");
  _llikChisqDdf = (rxode2_llikChisqFun) R_GetCCallable("rxode2ll", "rxLlikChisqDdf");

  _llikExp    = (rxode2_llikExpFun) R_GetCCallable("rxode2ll", "rxLlikExp");
  _llikExpDrate = (rxode2_llikExpFun) R_GetCCallable("rxode2ll", "rxLlikExpDrate");

  _llikF    = (rxode2_llikFFun) R_GetCCallable("rxode2ll", "rxLlikF");
  _llikFDdf1 = (rxode2_llikFFun) R_GetCCallable("rxode2ll", "rxLlikFDdf1");
  _llikFDdf2 = (rxode2_llikFFun) R_GetCCallable("rxode2ll", "rxLlikFDdf2");

  _llikGeom    = (rxode2_llikGeomFun) R_GetCCallable("rxode2ll", "rxLlikGeom");
  _llikGeomDp  = (rxode2_llikGeomFun) R_GetCCallable("rxode2ll", "rxLlikGeomDp");

  _llikUnif        = (rxode2_llikUnifFun) R_GetCCallable("rxode2ll", "rxLlikUnif");
  _llikUnifDalpha  = (rxode2_llikUnifFun) R_GetCCallable("rxode2ll", "rxLlikUnifDalpha");
  _llikUnifDbeta   = (rxode2_llikUnifFun) R_GetCCallable("rxode2ll", "rxLlikUnifDbeta");

  _llikWeibull        = (rxode2_llikWeibullFun) R_GetCCallable("rxode2ll", "rxLlikWeibull");
  _llikWeibullDshape  = (rxode2_llikWeibullFun) R_GetCCallable("rxode2ll", "rxLlikWeibullDshape");
  _llikWeibullDscale   = (rxode2_llikWeibullFun) R_GetCCallable("rxode2ll", "rxLlikWeibullDscale");

  _llikGamma        = (rxode2_llikGammaFun) R_GetCCallable("rxode2ll", "rxLlikGamma");
  _llikGammaDshape  = (rxode2_llikGammaFun) R_GetCCallable("rxode2ll", "rxLlikGammaDshape");
  _llikGammaDrate   = (rxode2_llikGammaFun) R_GetCCallable("rxode2ll", "rxLlikGammaDrate");

  _llikCauchy        = (rxode2_llikCauchyFun) R_GetCCallable("rxode2ll", "rxLlikCauchy");
  _llikCauchyDlocation  = (rxode2_llikCauchyFun) R_GetCCallable("rxode2ll", "rxLlikCauchyDlocation");
  _llikCauchyDscale   = (rxode2_llikCauchyFun) R_GetCCallable("rxode2ll", "rxLlikCauchyDscale");
  // dynamic stop
  _solveData = _getRxSolve_();
}

void _assignFuns(void) {
  // Re-initialize if rxode2 was reloaded: the registered function pointer will
  // differ from the one stored at last init, revealing a stale _solveData.
  if (_assign_ptr == NULL ||
      _assign_ptr != (rxode2_assign_ptr)R_GetCCallable("rxode2","rxode2_assign_fn_pointers")){
    _assignFuns0();
  }
}

void __assignFuns2(rx_solve rx,
                   rx_solving_options op,
                   t_F f,
                   t_LAG lag,
                   t_RATE rate,
                   t_DUR dur,
                   t_calc_mtime mtime,
                   t_ME me,
                   t_IndF indf,
                   t_getTime gettime,
                   t_locateTimeIndex timeindex,
                   t_handle_evidL handleEvid,
                   t_getDur getdur) {
  // assign start
  // Always look up via R_GetCCallable so that a reloaded rxode2 (new address)
  // is used rather than a stale static pointer from a previous load session.
  rxode2_assignFuns2_t rxode2parse_assignFuns2 = (rxode2_assignFuns2_t)(R_GetCCallable("rxode2", "_rxode2_assignFuns2"));
  rxode2parse_assignFuns2(rx, op, f, lag, rate, dur, mtime, me, indf, gettime, timeindex, handleEvid, getdur);
  // assign stop
}
