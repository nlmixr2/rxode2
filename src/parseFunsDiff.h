
static inline int isDiffFunction(transFunctions *tf) {
  // lag0()/lead0()/diff0() behave like lag()/lead()/diff() but return 0 instead
  // of NA on the first record (no prior value); tf->is0 flags this.
  if (!strcmp("lag0", tf->v)) { tf->is0 = 1; return 1; }
  if (!strcmp("lead0", tf->v)) { tf->is0 = 1; tf->isLead = 1; return 1; }
  if (!strcmp("diff0", tf->v)) { tf->is0 = 1; tf->isDiff = 1; return 1; }
  return !strcmp("lag", tf->v) || (tf->isLead = !strcmp("lead", tf->v)) ||
    (tf->isDiff = !strcmp("diff", tf->v)) ||
    (tf->isFirst = !strcmp("first", tf->v)) ||
    (tf->isLast = !strcmp("last", tf->v));
}
static inline int getFunctionNargs(transFunctions *tf, int node){
  int ii = d_get_number_of_children(d_get_child(tf->pn,node))+1;
  if (ii == 1) {
    D_ParseNode *xpn = d_get_child(tf->pn, node-1);
    char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (allSpaces(v2)) {
      return 0;
    }
  }
  return ii;
}

static inline int assertCorrectDiffArgs(transFunctions *tf, int nargs, int *lagNo) {
  if (nargs != 1 && (tf->isFirst || tf->isLast)) {
    updateSyntaxCol();
    sPrint(&_gbuf, _("'%s' takes 1 argument %s(parameter), you have %d"),
	   tf->v, tf->v, nargs);
    trans_syntax_error_report_fn(_gbuf.s);
    return 1;
  }
  if (!(tf->isFirst || tf->isLast)) {
    if (!(nargs == 1 || nargs == 2)) {
      updateSyntaxCol();
      sPrint(&_gbuf, _("'%s' takes 1-2 arguments %s(parameter, k), you have %d"),
	     tf->v, tf->v, nargs);
      trans_syntax_error_report_fn(_gbuf.s);
      return 1;
    }
    // Check lag
    if (nargs == 2) {
      D_ParseNode *xpn = d_get_child(tf->pn, 3);
      char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
      // v2 is the second-argument region including its leading separator (eg
      // ",1" or ", 1"); toInt(v2+1) skips that separator.  The gate must allow
      // the no-space form ",1" (length 2), otherwise lagNo stays 0 and the
      // normalized-text (sbt) emission for lag()/diff() is dropped.
      if (strlen(v2) > 1){
	*lagNo = toInt(v2+1);
	if (tf->isLead && *lagNo != NA_INTEGER) *lagNo = -*lagNo;
      }
      if (*lagNo == NA_INTEGER){
	updateSyntaxCol();
	sPrint(&_gbuf, _("'%s(parameter, k)' requires k to be an integer"), tf->v);
	trans_syntax_error_report_fn(_gbuf.s);
	return 1;
      } else if (tf->isDiff && *lagNo <= 0){
	updateSyntaxCol();
	sPrint(&_gbuf, _("'%s(parameter, k)' requires k to be an integer >= 1"), tf->v);
	trans_syntax_error_report_fn(_gbuf.s);
	return 1;
      }
    }
  }
  return 0;
}

// Record the lag of the variable v2 in tb.lag.  time/t is not a symbol: it
// uses the record times (tb.lagTime) and *v2 becomes "t".  Any other name
// that is not a model variable (reserved names, constants) is a syntax error.
static inline int setDiffLag(transFunctions *tf, char **v2, int lagNo) {
  if (!rxstrcmpi("time", *v2) || !strcmp("t", *v2)) {
    *v2 = (char*)"t";
    tb.lagTime = 1;
    return 0;
  }
  int ix = -1;
  if (new_or_ith(*v2)){
    addSymbolStr(*v2);
    ix = NV-1;
  } else if (tb.ix >= 0) {
    ix = tb.ix;
  }
  if (ix >= 0) {
    // lag(x, 0) is x: it does not undo another lag of x.  The rxCovSlope()
    // sentinel (RX_LAG_SLOPE) neither overwrites a real lag nor is a history depth.
    if (lagNo != 0 && (lagNo != RX_LAG_SLOPE || tb.lag[ix] == 0)) tb.lag[ix] = lagNo;
    if (lagNo != RX_LAG_SLOPE && lagNo > tb.lagMax[ix]) tb.lagMax[ix] = lagNo;
    if (lagNo < 0) tb.lagFwd[ix] = 1; // NA_INTEGER for first()/last()
  } else {
    updateSyntaxCol();
    sPrint(&_gbuf, _("'%s()' cannot be applied to '%s'"), tf->v, *v2);
    trans_syntax_error_report_fn(_gbuf.s);
    return 1;
  }
  return 0;
}

// rxCovSlope(cov, n): the n-th derivative in time of the covariate as the solve interpolates it (_rxCovSlopeP(), which
// describes n); written by the adjoint expansion, not by users.  It shares the per-parameter macros of lag()
static inline int handleFunctionCovSlope(transFunctions *tf) {
  if (strcmp("rxCovSlope", tf->v)) return 0;
  int n = NA_INTEGER;
  if (getFunctionNargs(tf, 3) == 2) {
    D_ParseNode *npn = d_get_child(tf->pn, 3);
    char *vn = (char*)rc_dup_str(npn->start_loc.s, npn->end);
    if (strlen(vn) > 1) n = toInt(vn + 1);
  }
  if (n == NA_INTEGER || n < 0) {
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'rxCovSlope(covariate, n)' takes a covariate and an integer"));
    return 1;
  }
  D_ParseNode *xpn = d_get_child(tf->pn, 2);
  char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
  tb.fn = 0;
  const int bad = setDiffLag(tf, &v2, RX_LAG_SLOPE);
  tb.fn = 1;
  if (bad) return 1;
  sAppendN(&sb, "rxCovSlope_", 11); sAppendN(&sbDt, "rxCovSlope_", 11);
  doDot2(&sb, &sbDt, v2);
  sAppend(&sb, "(%d)", n); sAppend(&sbDt, "(%d)", n);
  sAppend(&sbt, "rxCovSlope(%s,%d)", v2, n);
  tf->i[0] = 4;   // (the arguments are written)
  tf->depth[0] = 1;
  return 1;
}

static inline int handleFunctionDiff(transFunctions *tf) {
  if (isDiffFunction(tf)) {
    int nargs = getFunctionNargs(tf, 3);
    // lag(par, 1) => lag_par(1)
    // lag(par) => lag_par(1)
    // Header what lag_par means.
    char *v2;
    int lagNo =0;
    D_ParseNode *xpn;
    if (assertCorrectDiffArgs(tf, nargs, &lagNo)) return 1;
    switch(nargs) {
    case 1:
      xpn = d_get_child(tf->pn, 2);
      v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
      lagNo=0;
      tb.fn=0;
      lagNo = 1;
      if (tf->isLead) lagNo=-1;
      if (tf->isFirst || tf->isLast) lagNo=NA_INTEGER;
      if (setDiffLag(tf, &v2, lagNo)) {tb.fn=1; return 1;}
      tb.fn=1;
      sAppend(&sb,"%s_", tf->v);
      sAppend(&sbDt,"%s_", tf->v);
      doDot2(&sb, &sbDt, v2);
      sAppendN(&sb, "1(", 2);
      sAppendN(&sbDt, "1(", 2);
      sAppend(&sbt, "%s(", tf->v);
      break;
    case 2:
      // Check lag(x, 1);  Its OK with lhs, but nothing else is...
      xpn = d_get_child(tf->pn, 2);
      v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
      tb.fn=0;
      if (setDiffLag(tf, &v2, lagNo)) {tb.fn=1; return 1;}
      tb.fn=1;
      if (lagNo == 0){
        // lag(x, 0) is x
        doDot2(&sb, &sbDt, v2);
        sAppend(&sbt, "%s", v2);
        /* Free(v2); */
	/* Free(tf->v); */
	tf->i[0] = 4;// skip next arguments
	tf->depth[0]=1;
	return 1;
      } else {
	skipDouble=1;
	sAppend(&sb,   "%s_", tf->v);
	sAppend(&sbDt,   "%s_", tf->v);
	doDot2(&sb, &sbDt, v2);
	sAppendN(&sb,   "(", 1);
	sAppendN(&sbDt,   "(", 1);
	sAppend(&sbt,  "%s(", tf->v);
      }
      break;
    default:

      break;
    }
    tf->i[0]     = 1;// Parse next arguments
    tf->depth[0] =1;
    return 1;
  }
  return 0;
}

// The deepest lag of a calculated variable: every step is an lhs slot
#define RX_LAG_LHS_MAX 1000

// lhs only holds the previous record, so a calculated variable v lagged by k > 1
// records gets the lhs slots rx_hist1_v .. rx_hist<k-1>_v: v one record further
// back each (written in calc_lhs(), read by the lag macros in printLhsLag()).
static inline void addLagHistSlots(void) {
  int n = NV, lho = 0;
  tb.fn = 0;
  // after every other lhs, in consecutive order: tb.lhi may repeat an order
  // already used, once a `~` reassignment has lowered it
  for (int i = 0; i < n; i++) {
    if (tb.lho[i] > lho) lho = tb.lho[i];
  }
  for (int i = 0; i < n; i++) {
    int lh = tb.lh[i], k = tb.lagMax[i];
    if (k < 2 || tb.lagHist[i] != 0 ||
        !(lh == isLHS || lh == isLHSstr || lh == isLhsStateExtra)) continue;
    if (k > RX_LAG_LHS_MAX) {
      sPrint(&_bufw, _("lhs '%s': a lag of more than %d records is not supported"),
             tb.ss.line[i], RX_LAG_LHS_MAX);
      trans_syntax_error_report_fn0(_bufw.s);
      continue;
    }
    tb.lagHist[i] = NV;
    for (int j = 1; j < k; j++) {
      sPrint(&_bufw, "rx_hist%d_%s", j, tb.ss.line[i]);
      if (!new_or_ith(_bufw.s)) {
        sPrint(&_bufw2, _("'%s' is reserved for the lag of '%s'"), _bufw.s, tb.ss.line[i]);
        trans_syntax_error_report_fn0(_bufw2.s);
        tb.lagHist[i] = 0;
        return;
      }
      addSymbolStr(_bufw.s);
      tb.lh[NV-1] = isLHS;
      tb.lho[NV-1] = ++lho;
      tb.lagHist[NV-1] = -1;
    }
  }
}
