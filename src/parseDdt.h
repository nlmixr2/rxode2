static inline int new_de(const char *s, int fromWhere) {
  int i;
  parseAllowAssignOrState(s);
  for (i=0; i<tb.de.n; i++) {
    if (!strcmp(tb.de.line[i], s)) {
      tb.id = i;
      if (tb.didx[tb.id] == 0) {
        // Since cmt() can add fake compartments for dvids,
        // distinguish between compartments added by cmt() and d/dt()
        if (fromWhere == fromDDT) {
          tb.didx[tb.id] = tb.didxn;
          tb.didxn++;
          if (strncmp(s, "rx__sens_", 9) == 0) {
            tb.sensi++;
          }
        } else if (fromWhere == fromCMT) {
          tb.didx[tb.id] = -tb.didxn;
          tb.didxn++;
          /* Only count sensitivity states in matExp models: in regular ODE models
           * with calcSens=, cmt() is followed by d/dt() for the same state, which
           * already increments tb.sensi via the fromDDT path.  Counting here too
           * would double-count and corrupt the normState / sens allocation sizes. */
          if (tb.isMexp && strncmp(s, "rx__sens_", 9) == 0) {
            tb.sensi++;
          }
        }
      } else if (fromWhere == fromDDT && tb.didx[tb.id] < 0) {
        tb.didx[tb.id] = -tb.didx[tb.id];  // flag that the cmt() also has d/dt()
        if (strncmp(s, "rx__sens_", 9) == 0) {
          tb.sensi++;
        }
      }
      return 0;
    }
  }
  if (tb.de.n + 1 > tb.allocD){
    tb.allocD+=MXDER;
    tb.di=R_Realloc(tb.di, tb.allocD, int);
    tb.didx = R_Realloc(tb.didx, tb.allocD, int);
    tb.dprop = R_Realloc(tb.dprop, tb.allocD, int);
    tb.idi=R_Realloc(tb.idi, tb.allocD, int);
    tb.idu=R_Realloc(tb.idu, tb.allocD, int);
    tb.dvid=R_Realloc(tb.dvid, tb.allocD, int);
    // R_Realloc does not zero; the first block is R_Calloc'd and read as 0
    int oldD = tb.allocD - MXDER;
    memset(tb.di + oldD, 0, MXDER*sizeof(int));
    memset(tb.didx + oldD, 0, MXDER*sizeof(int));
    memset(tb.dprop + oldD, 0, MXDER*sizeof(int));
    memset(tb.idi + oldD, 0, MXDER*sizeof(int));
    memset(tb.idu + oldD, 0, MXDER*sizeof(int));
    memset(tb.dvid + oldD, 0, MXDER*sizeof(int));
  }
  return 1;
}

static inline int isCmtLhsStatement(nodeInfo ni, char *name, char *v) {
  int hasLhs = 0;
  if (nodeHas(cmt_statement)) {
    new_or_ith(v);
    if (tb.lh[tb.ix] || tb.ini[tb.ix]){
      hasLhs=1;
      // A variable assigned before its cmt() (cp <- 5; cmt(cp)) is an
      // assigned variable from here on: a constant is not a parameter with a
      // default value (ini 2).  A state that d/dt() or x(0) declared keeps its
      // initial value, written before or after the cmt().
      if (tb.lh[tb.ix] != isState) tb.ini[tb.ix]=2;
    }
    if (tb.hasDepotCmt != -1 && !strcmp("depot", v)){
      tb.hasDepotCmt = -1;
    } else if (tb.hasCentralCmt != -1 && !strcmp("central", v)){
      tb.hasCentralCmt = -1;
    }
  } else if (tb.hasDepotCmt == 0 && !strcmp("depot", v)){
    tb.hasDepotCmt = 1;
  } else if (tb.hasCentralCmt == 0 && !strcmp("central", v)){
    tb.hasCentralCmt = 1;
  }
  return hasLhs;
}

static inline int add_deCmtProp(nodeInfo ni, char *name, char *v, int hasLhs, int fromWhere) {
  if (hasLhs == fromCMTprop) { // 1 only
    if (tb.lh[tb.ix] == isSuppressedLHS || tb.lh[tb.ix] == 29) {
      tb.lh[tb.ix] = 29;
    } else {
      tb.lh[tb.ix] = isLhsStateExtra;
    }
    new_or_ith(v);
    return 1;
  }
  return 0;
}

// Does the model assign the variable at `ix`, so that it cannot be a state?
// A constant assignment is a parameter with a default value (ini 1, not an
// x(0)); isLhsStateExtra is an assigned variable that cmt() declared.  A
// suppressed `~` assignment counts too (isSuppressedLHS, or 29 once cmt()
// declared it): later reads of the variable would see the assignment, not
// the state.  The operator of d/dt(x) ~ ... is not visited, so a suppressed
// derivative leaves the state's lh alone.
static inline int isAssignedNotState(int ix) {
  return (tb.ini[ix] == 1 && tb.ini0[ix] == 0) ||
    tb.lh[ix] == isLHS || tb.lh[ix] == isLHSparam || tb.lh[ix] == isLhsStateExtra ||
    tb.lh[ix] == isSuppressedLHS || tb.lh[ix] == 29;
}

static inline void errAssignedState(const char *v) {
  updateSyntaxCol();
  sPrint(&_gbuf,_("cannot assign state variable %s; For initial condition assignment use '%s(0) = #'."),v,v);
  trans_syntax_error_report_fn0(_gbuf.s);
}

static inline int add_deState(nodeInfo ni, char *name, char *v, int hasLhs, int fromWhere) {
  if (new_or_ith(v)) {
    addSymbolStr(v);
    new_or_ith(v);
  }
  if (isAssignedNotState(tb.ix)) errAssignedState(v);
  tb.lh[tb.ix] = isState;
  return 1;
}

static inline void add_de(nodeInfo ni, char *name, char *v, int hasLhs, int fromWhere) {
  // A reserved name has no symbol slot to mark as a state; refuse it without
  // adding it, leaving tb.id on the free slot new_de() made room for.
  if (!cmtNameOk(v)) {
    tb.id = tb.de.n;
    return;
  }
  tb.statei++;
  tb.id=tb.de.n;
  if (fromWhere == fromCMTprop && !nodeHas(cmt_statement)) {
    if (!new_assign_str(v)) {
      updateSyntaxCol();
      sPrint(&_gbuf,"'%s' was already declared as a string variable",v);
      trans_syntax_error_report_fn(_gbuf.s);
    }
  }
  int tmp = add_deCmtProp(ni, name, v, hasLhs, fromWhere) ||
    add_deState(ni, name, v, hasLhs, fromWhere);
  (void) tmp;
  tb.di[tb.de.n] = tb.ix;
  // Since cmt() can add fake compartments for dvids, distinguish
  // between them in the location indicator
  if (fromWhere == fromDDT) {
    // if added from d/dt() count it as the next compartment
    tb.didx[tb.de.n] = tb.didxn;
    tb.didxn++;
    if (strncmp(v, "rx__sens_", 9) == 0) {
      tb.sensi++;
    }
  } else if (fromWhere == fromCMT) {
    // if added from cmt() count it as the next compartment
    tb.didx[tb.de.n] = -tb.didxn;
    tb.didxn++;
    /* Only count in matExp models; see comment in new_de. */
    if (tb.isMexp && strncmp(v, "rx__sens_", 9) == 0) {
      tb.sensi++;
    }
  }
  addLine(&(tb.de),"%s",v);
}

// The state (de index) whose sensitivity `v` is (rx__sens_<state>_BY_...,
// first or second order, or a tangent rx_as_<state>_<parameter> of the
// adjoint), or -1.  The longest declared state name wins.
static inline int sensBaseDe(const char *v) {
  const bool as = strncmp(v, "rx_as_", 6) == 0;
  if (!as && strncmp(v, "rx__sens_", 9) != 0) return -1;
  const char *r = v + (as ? 6 : 9), *sep = as ? "_" : "_BY_";
  int best = -1;
  size_t bestN = 0;
  for (int j = 0; j < tb.de.n; j++) {
    const char *s = tb.de.line[j];
    size_t n = strlen(s);
    if (n > bestN && strncmp(s, "rx__sens_", 9) != 0 && strncmp(s, "rx_as_", 6) != 0 &&
        strncmp(r, s, n) == 0 && strncmp(r + n, sep, strlen(sep)) == 0) {
      best = j;
      bestN = n;
    }
  }
  return best;
}

// Set (rxAdjCompParseSet) while an adjoint Jacobian companion is translated: only there are the slots below plain
// outputs.  A user model may name a state rx__jac_1__ and keeps its on / infusion-rate wrapper.
static int rxAdjCompParse = 0;

SEXP _rxode2_rxAdjCompParseSet(SEXP on) {
  rxAdjCompParse = Rf_asLogical(on) == TRUE;
  return R_NilValue;
}

// A Jacobian (rx__jac_<k>__) or second-derivative (rx__h2_<k>__) slot of a Jacobian companion
static inline int isAdjCompSlot(const char *v) {
  return rxAdjCompParse && (strncmp(v, "rx__jac_", 8) == 0 || strncmp(v, "rx__h2_", 7) == 0);
}

// The left-hand side and opening of the code line of d/dt(v) (the right-hand side follows)
static inline void appendDdtHead(const char *v) {
  int sensBase = sensBaseDe(v);
  if (isAdjCompSlot(v)) {
    // a Jacobian / second-derivative slot of an adjoint companion is a plain output: the engine evaluates the
    // companion with every such slot on and no infusion, so the on / infusion-rate wrapper only costs
    sAppend(&sb, "__DDtStateVar__[__DDT%d__] = (", tb.id);
    sAppend(&sbDt, "__DDtStateVar_%d__ = (", tb.id);
  } else if (sensBase >= 0) {
    sAppend(&sb, "__DDtStateVar__[__DDT%d__] = ((double)(_ON[__DDT%d__]))*((double)(_ON[__DDT%d__]))*(",
            tb.id, tb.id, sensBase);
    sAppend(&sbDt, "__DDtStateVar_%d__ = ((double)(_ON[__DDT%d__]))*((double)(_ON[__DDT%d__]))*(",
            tb.id, tb.id, sensBase);
    if (tb.idu[tb.id] == 0) {
      sAppend(&sb, "_IR[__DDT%d__] ", tb.id);
      sAppend(&sbDt, "_IR[__DDT%d__] ", tb.id);
    }
  } else if (tb.idu[tb.id] == 0){
    sAppend(&sb, "__DDtStateVar__[__DDT%d__] = ((double)(_ON[__DDT%d__]))*(_IR[__DDT%d__] ", tb.id, tb.id, tb.id);
    sAppend(&sbDt, "__DDtStateVar_%d__ = ((double)(_ON[__DDT%d__]))*(_IR[__DDT%d__] ", tb.id, tb.id, tb.id);
  } else {
    sAppend(&sb, "__DDtStateVar__[__DDT%d__] = ((double)(_ON[__DDT%d__]))*(", tb.id, tb.id);
    sAppend(&sbDt, "__DDtStateVar_%d__ = ((double)(_ON[__DDT%d__]))*(", tb.id, tb.id);
  }
}

static inline int handleDdtAssign(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn) {
  if (nodeHas(derivative) && i==2) {
    tb.hasDdt = 1;
    tb.curDdt = 1; // entering a d/dt() RHS (delay()/rxDelayD() are only valid here)
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (!new_or_ith(v)) {
      if (tb.ix >= 0 &&
          (tb.lh[tb.ix] == isSuppressedLHSstr ||
           tb.lh[tb.ix] == isLHSstr)) {
        updateSyntaxCol();
        sPrint(&_gbuf,"'%s' cannot be a derivative and string variable", v);
        trans_syntax_error_report_fn(_gbuf.s);
      }
    }
    if (new_de(v, fromDDT)) {
      add_de(ni, name, v, 0, fromDDT);
    } else if (!new_or_ith(v) && isAssignedNotState(tb.ix)) {
      // a compartment that cmt() declared (cp = central/v; cmt(cp)) reaches
      // its d/dt() here, past add_deState()
      errAssignedState(v);
    }
    new_or_ith(v);
    tb.lastDdt = tb.id;
    /* printf("de[%d]->%s[%d]\n",tb.id,v,tb.ix); */
    sb.o =0; sbDt.o =0;
    // A sensitivity state rx__sens_<state>_BY_... is frozen while <state> is
    // switched off (EVID 2, CMT < 0): <state> then stays at its initial value
    // whatever the parameters, so its sensitivities have zero derivative.
    appendDdtHead(v);
    tb.idu[tb.id]=1;
    aType(TDDT);
    aProp(tb.id);
    sbt.o=0;
    sAppend(&sbt, "d/dt(%s)", v);
    /* Free(v); */
    xpn = d_get_child(pn,4);
    v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (!strcmp("~",v)){
      tb.idi[tb.id] = 1;
      sAppendN(&sbt, "~", 1);
    } else {
      // Don't switch idi back to 0; Once the state is ignored,
      // keep it ignored.
      sAppendN(&sbt, "=", 1);
    }
    // the right-hand side is added to the infusion rate (or opens the
    // parenthesis); any sign belongs to the expression itself
    aAppendN("+ ", 2);
    return 1;
  }
  return 0;
}

static inline int handleDdtRhs(nodeInfo ni, char *name, D_ParseNode *xpn) {
  if (nodeHas(der_rhs)) {
    switch(sbPm.lType[sbPm.n]){
    case TMTIME:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("modeling times cannot depend on state values"));
      break;
    case FBIO:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("bioavailability cannot depend on state values"));
      break;
    case ALAG:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("absorption lag-time cannot depend on state values"));
      break;
    case RATE:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based rate cannot depend on state values"));
      break;
    case DUR:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based duration cannot depend on state values"));
      break;
    case TMAT0:
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("model-based matricies cannot depend on state values"));
    default:
      {
	updateSyntaxCol();
	char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
	if (new_de(v, 0)){
	  /* sPrint(&buf2,"d/dt(%s)",v); */
	  updateSyntaxCol();
	  sPrint(&_gbuf,"Tried to use d/dt(%s) before it was defined",v);
	  updateSyntaxCol();
	  trans_syntax_error_report_fn(_gbuf.s);
	} else {
	  if (sbPm.lType[sbPm.n] == TJAC){
	    sAppend(&sb,   "__DDtStateVar_%d__", tb.id);
	    sAppend(&sbDt, "__DDtStateVar_%d__", tb.id);
	  } else {
	    sAppend(&sb,   "__DDtStateVar__[__DDT%d__]", tb.id);
	    sAppend(&sbDt, "__DDtStateVar_%d__", tb.id);
	    aType(TDDT);
	  }
	  aProp(tb.id);
	  sAppend(&sbt, "d/dt(%s)", v);
	}
      }
    }
    return 1;
  }
  return 0;
}

static inline int finalizeLineDdt(nodeInfo ni, char *name) {
  if (nodeHas(derivative)){
    addLine(&sbPm,     "%s);\n", sb.s);
    addLine(&sbPmDt,   "%s);\n", sbDt.s);
    sAppend(&sbNrm, "%s;\n", sbt.s);
    addLine(&sbNrmL, "%s;\n", sbt.s);
    ENDLINE;
    return 1;
  }
  return 0;
}
