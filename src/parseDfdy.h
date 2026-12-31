// (df, dy) -> index into tb.df/tb.dy, so adding a pair does not scan every
// earlier pair (that made a long Jacobian text quadratic).  Filled lazily from
// tb.df/tb.dy; dfdyHashReset() when they are reset.
static int *_dfdyHash = NULL;
static int _dfdyHashCap = 0, _dfdyHashN = 0;

static inline void dfdyHashReset(void) {
  if (_dfdyHash != NULL) R_Free(_dfdyHash);
  _dfdyHash = NULL;
  _dfdyHashCap = 0;
  _dfdyHashN = 0;
}

static inline unsigned int dfdyHashKey(int df, int dy) {
  return ((unsigned int)df * 2654435761u) ^ ((unsigned int)dy * 40503u + 0x9e3779b9u);
}

static inline void dfdyHashPut(int i) {
  unsigned int m = (unsigned int)_dfdyHashCap - 1u;
  unsigned int k = dfdyHashKey(tb.df[i], tb.dy[i]) & m;
  while (_dfdyHash[k] >= 0) {
    int j = _dfdyHash[k];
    if (tb.df[j] == tb.df[i] && tb.dy[j] == tb.dy[i]) return;
    k = (k + 1u) & m;
  }
  _dfdyHash[k] = i;
}

static inline void dfdyHashSync(void) {
  if (tb.ndfdy < _dfdyHashN) dfdyHashReset();
  if (2 * (tb.ndfdy + 1) > _dfdyHashCap) {
    int cap = 1024;
    while (cap < 2 * (tb.ndfdy + 1)) cap *= 2;
    if (_dfdyHash != NULL) R_Free(_dfdyHash);
    _dfdyHash = rxMemTag(fixed, R_Calloc(cap, int));
    for (int k = 0; k < cap; k++) _dfdyHash[k] = -1;
    _dfdyHashCap = cap;
    _dfdyHashN = 0;
  }
  for (; _dfdyHashN < tb.ndfdy; _dfdyHashN++) dfdyHashPut(_dfdyHashN);
}

// index of the first (df, dy) pair, or -1
static inline int dfdyHashFind(int df, int dy) {
  dfdyHashSync();
  unsigned int m = (unsigned int)_dfdyHashCap - 1u;
  unsigned int k = dfdyHashKey(df, dy) & m;
  while (_dfdyHash[k] >= 0) {
    int j = _dfdyHash[k];
    if (tb.df[j] == df && tb.dy[j] == dy) return j;
    k = (k + 1u) & m;
  }
  return -1;
}

// Parsing df(a)/dy(b)
static inline int handleRhsDf(nodeInfo ni, char *name, int i, D_ParseNode *xpn, int *ii, int *found) {
  if (nodeHas(dfdy_rhs) && i == 2){
    // Continuation statement
    switch(sbPm.lType[sbPm.n]){
    case FBIO:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("bioavailability cannot depend on Jacobian values"));
      break;
    case ALAG:
      updateSyntaxCol();
      trans_syntax_error_report_fn("absorption lag-time cannot depend on Jacobian values");
      break;
    case RATE:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based rate cannot depend on Jacobian values"));
      break;
    case DUR:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based duration cannot depend on Jacobian values"));
      break;
    case TMAT0:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based matricies cannot depend on Jacobian values"));
      break;
    default: {
      char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
      aType(TJAC);
      sAppendN(&sbDt, "__PDStateVar_", 13);
      doDot(&sbDt, v);
      sAppendN(&sbDt, "_SeP_", 5);
      sAppend(&sbt,"df(%s)/dy(",v);
      if (new_de(v, 0)) {
        updateSyntaxCol();
        sPrint(&_gbuf,_("d/dt(%s) needs to be defined before using a Jacobians for this state"),v);
        trans_syntax_error_report_fn(_gbuf.s);
      } else {
        sAppend(&sb, "__PDStateVar__[__DDT%d__*(__NROWPD__)+",tb.id);
      }
    }
    }
    found_jac=1;
    return 1;
  }
  return 0;
}

static inline int handleLhsDf(nodeInfo ni, char *name, int i, D_ParseNode *xpn, int *ii, int *found) {
  if ((nodeHas(dfdy)) && i == 2) {
    found_jac = 1;
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (!strncmp(v, "rx__sens_", 9)) jac_sensRow = 1;
    // New statement
    aType(TJAC);
    // A Jacobian entry df(state)/dy(var) is an integration-time expression, so
    // delay()/rxDelayD() are valid here too (e.g. d f/d(param) = delay(state,T)).
    tb.curDdt = 1;
    sb.o = 0; sbDt.o = 0;
    sbt.o = 0;
    sAppendN(&sbDt, "__PDStateVar_", 13);
    doDot(&sbDt, v);
    sAppendN(&sbDt, "_SeP_", 5);
    sAppend(&sbt,"df(%s)/dy(",v);
    if (new_de(v, 0)){
      updateSyntaxCol();
      sPrint(&_gbuf,_("d/dt(%s) needs to be defined before using a Jacobians for this state"),v);
      trans_syntax_error_report_fn(_gbuf.s);
    } else {
      // the state's index (__DDTn__), not its parse order: a state named before
      // its d/dt() (eg by an initial condition) is reordered
      sAppend(&sb,"__PDStateVar__[__DDT%d__*(__NROWPD__)+",tb.id);
    }
    new_or_ith(v);
    tb.cdf = tb.ix;
    /* Free(v); */
    return 1;
  }
  return 0;
}

static inline void handleDyThetaEta(nodeInfo ni, char *name, int i, D_ParseNode *xpn, int *ii, int *found, char *v) {
  *ii = 0;
  if (strstr(v,"THETA[") != NULL){
    good_jac=0;
    sPrint(&_gbuf,"_THETA_%.*s_",(int)(strlen(v))-7,v+6);
    sAppend(&sbt, "%s)",v);
    sAppendN(&sb, "0]", 2);
    sAppend(&sbDt, "%s__",_gbuf.s);
    *ii = 1;
  } else if (strstr(v,"ETA[") != NULL) {
    good_jac=0;
    sPrint(&_gbuf,"_ETA_%.*s_",(int)(strlen(v))-5,v+4);
    sAppend(&sbt, "%s)",v);
    sAppendN(&sb, "0]",2);
    sAppend(&sbDt, "%s__",_gbuf.s);
    *ii = 1;
  } else {
    if (!strncmp(v, "rx__sens_", 9)) jac_sens = 1;
    doDot(&sbDt, v);
    sAppendN(&sbDt, "__", 2);
    sAppend(&sbt, "%s)",v);
    new_or_ith(v);
    if (tb.lh[tb.ix] == isState){
      new_de(v, 0);
      sAppend(&sb, "__DDT%d__]",tb.id);
    } else {
      sAppendN(&sb, "0]",2);
      good_jac = 0;
    }
  }
}

static inline int handleDy(nodeInfo ni, char *name, int i, D_ParseNode *xpn, int *ii, int *found) {
  if ((nodeHas(dfdy) || nodeHas(dfdy_rhs)) && i == 4){
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    handleDyThetaEta(ni, name, i, xpn, ii, found, v);
    if (nodeHas(dfdy)){
      // If this is an assign append the = and add some information about the df/dy
      aAppendN(" = ", 3);
      sAppendN(&sbt ,"=", 1);
      if (*ii == 1){
        // df(state)/dy(THETA[n]) or dy(ETA[n]): _gbuf holds the synthetic
        // name (_THETA_n_ / _ETA_n_).  Unlike the identifier form -- which the
        // tree walk already registered before this point -- that name is not a
        // symbol yet, so new_or_ith() leaves tb.ix = -2.  Storing that into
        // tb.dy[] makes assertCorrectDfDy() read tb.ss.line[-2] (out of
        // bounds).  Register it and take its index, as handleIdentifier() does.
        if (new_or_ith(_gbuf.s)) {
          addSymbolStr(_gbuf.s);
          tb.ix = NV - 1;
        }
      } else {
        new_or_ith(v);
      }
      *found = dfdyHashFind(tb.cdf, tb.ix);
      *ii = (*found < 0) ? tb.ndfdy : *found;
      if (*found < 0){
        // df/dy/sdfdy are indexed by the number of df()/dy() pairs, which is
        // independent of the number of symbols: grow them on their own.
        if (tb.ndfdy + 1 > tb.allocDfdy) {
          int oldDfdy = tb.allocDfdy;
          tb.allocDfdy += MXDER;
          tb.df = rxMemTag(fixed, R_Realloc(tb.df, tb.allocDfdy, int));
          tb.dy = rxMemTag(fixed, R_Realloc(tb.dy, tb.allocDfdy, int));
          tb.sdfdy = rxMemTag(fixed, R_Realloc(tb.sdfdy, tb.allocDfdy, int));
          memset(tb.df + oldDfdy, 0, MXDER*sizeof(int));
          memset(tb.dy + oldDfdy, 0, MXDER*sizeof(int));
          memset(tb.sdfdy + oldDfdy, 0, MXDER*sizeof(int));
        }
        tb.df[tb.ndfdy] = tb.cdf;
        tb.dy[tb.ndfdy] = tb.ix;
        tb.ndfdy = tb.ndfdy+1;
        tb.cdf = -1;
      }
    }
    return 1;
  }
  return 0;
}

static inline int handleJac(nodeInfo ni, char *name, int i, D_ParseNode *xpn, int *ii, int *found) {
  return handleRhsDf(ni, name, i, xpn, ii, found)  ||
    handleLhsDf(ni, name, i, xpn, ii, found) ||
    handleDy(ni, name, i, xpn, ii, found);
}
