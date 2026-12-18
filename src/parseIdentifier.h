////////////////////////////////////////////////////////////////////////////////
// Parsing pieces

// Start recording the statement about to be parsed: `target` is the symbol it
// assigns (kind 0) or the compartment its indLin() forcing is for (kind 1).
// Statements are kept in source order and replayed in genModelVars, so a later
// unconditional assignment simply overwrites what an earlier one established.
static inline int pushIndLinStmt(int target, int kind) {
  if (tb.stmtN + 1 > tb.stmtAlloc) {
    tb.stmtAlloc += MXSYM;
    tb.stmtT  = R_Realloc(tb.stmtT,  tb.stmtAlloc, int);
    tb.stmtK  = R_Realloc(tb.stmtK,  tb.stmtAlloc, int);
    tb.stmtC  = R_Realloc(tb.stmtC,  tb.stmtAlloc, int);
    tb.stmtR0 = R_Realloc(tb.stmtR0, tb.stmtAlloc, int);
    tb.stmtRn = R_Realloc(tb.stmtRn, tb.stmtAlloc, int);
  }
  tb.stmtT[tb.stmtN]  = target;
  tb.stmtK[tb.stmtN]  = kind;
  tb.stmtC[tb.stmtN]  = (tb.nCond > 0);
  tb.stmtR0[tb.stmtN] = tb.stmtRefN;
  tb.stmtRn[tb.stmtN] = 0;
  return tb.stmtN++;
}

// Remember that the statement being parsed reads symbol `symbolIx`.  Only
// right-hand sides count: an indLin() forcing (its left-hand side is consumed
// before tb.curIndLin is set) or the part of an assignment after its `=`.
static inline void recordIndLinRef(int symbolIx) {
  if (tb.curStmt < 0 || symbolIx < 0) return;
  if (tb.curIndLin == 0 && !(tb.curLhs >= 0 && tb.didEq == 1)) return;
  for (int i = tb.stmtR0[tb.curStmt]; i < tb.stmtRefN; ++i) {
    if (tb.stmtRef[i] == symbolIx) return;
  }
  if (tb.stmtRefN + 1 > tb.stmtRefAlloc) {
    tb.stmtRefAlloc += MXSYM;
    tb.stmtRef = R_Realloc(tb.stmtRef, tb.stmtRefAlloc, int);
  }
  tb.stmtRef[tb.stmtRefN++] = symbolIx;
  tb.stmtRn[tb.curStmt]++;
}

// Line tags for the subject-level lines (#1726): a reserved name other than an
// M_ constant (t, time, amt, tlast, newind, rxFlag, mix*, ...), THETA[]/ETA[],
// or a name the printer maps to solver state makes the line time-varying.
static inline void scTagIdentifier(int symbolIx, const char *value) {
  if (symbolIx < 0) {
    if (!tb.fn && strncmp(value, "M_", 2) &&
        (isReservedVariable(value) || strchr(value, '[') != NULL)) {
      scMarkTime();
    }
    return;
  }
  if (!rxstrcmpi("CMT", value) || isTbsVar(value)) scMarkTime();
  scRecordRead(symbolIx);
}

static inline void handleIdentifier(nodeInfo ni, char *name, char *value) {
  // Handles identifiers, add it as a symbol if needed (a dose-time
  // sensitivity slot is not a symbol; it changes at each dose, so its line is
  // never subject-level).
  if (isIdentifier(ni, name) && rxIsTlSlot(value)) {
    tb.hasTlS = 1;
    scMarkTime();
    return;
  }
  if (isIdentifier(ni, name)) {
    int symbolIx;
    if (new_or_ith(value)){
      // If it is new, add it
      addSymbolStr(value);
      symbolIx = NV-1;
      tb.interp[NV-1] = tb.interpC;
      // Ignored variables
      if (isTbsVar(value)){
        // If it is Transform both sides, suppress printouts
        tb.lh[NV-1] = isSuppressedParam; // Suppress param printout.
      }
    } else {
      symbolIx = tb.ix;
      if (isDefiningParameterRecursively(value)){
        // This is x = x*exp(matt)
        // lhs defined in terms of a parameter
        if (tb.lag[tb.ix] != 0) {
          // Self-reference only through lag()/lead()/diff() (eg an AR(1) recurrence
          // b = phi*lag(b,1) + innov): the reference reads the PREVIOUS record's
          // stored lhs value, not the current uninitialized one, so this is a legal
          // first-order recurrence -- keep it a normal lhs (printLhsLag reads _PL).
        } else if (tb.lh[tb.ix] == isSuppressedLHS){
          tb.lh[tb.ix] = notLHS;
        } else {
          tb.lh[tb.ix] = isLHSparam;
          if (tb.lho[tb.ix] == 0) {
            tb.lho[tb.ix] = tb.lhi++;
          }
        }
      }
    }
    // A no-op outside an indLin() forcing / an assignment right-hand side; it
    // only feeds modelVars$indLin$wIndLin.
    recordIndLinRef(symbolIx);
    scTagIdentifier(symbolIx, value);
  } else if (nodeHas(relational_op)) {
    // Relational operators include assignments
    // These secondary assignments are not supported
    if (!strcmp("<-", value) ||
        !strcmp("->", value)) {
      sPrint(&_gbuf,"assignment '%s' not allowed in this context", value);
      updateSyntaxCol();
      trans_syntax_error_report_fn(_gbuf.s);
    }
  }
}

static inline void handleOperatorsOrPrintingIdentifiers(int depth, print_node_fn_t fn, void *client_data,
                                                        nodeInfo ni, char *name, char *value) {
  if (isOperatorOrPrintingIdentifier(ni, name))
    fn(depth, name, value, client_data);
  // spline/pchip are interpolation keywords, but stay usable as the name of a
  // user function: print the keyword token there as the identifier it replaces
  if (tb.fn == 2 && (!strcmp("spline", name) || !strcmp("pchip", name)))
    fn(depth, "identifier", value, client_data);
  if (!strcmp("=", name)){
    tb.didEq=1;
    fn(depth, name, value, client_data);
  }

  // Operator synonyms
  if (!strcmp("<-",name)){
    if (tb.didEq) {
      updateSyntaxCol();
      trans_syntax_error_report_fn0(_("repeat assignment not allowed"));
    }
    aAppendN(" =", 2);
    sAppendN(&sbt, "=", 1);
    tb.didEq=1;
  } else if (!strcmp("~",name)){
    // Suppress LHS calculation with ~
    aAppendN(" =", 2);
    sAppendN(&sbt, "~", 1);
    tb.lh[tb.ix] = isSuppressedLHS; // Suppress LHS printout.
    if (tb.lho[tb.ix] != 0) {
      tb.lho[tb.ix] = 0;
      if (tb.lhi > 1) tb.lhi--; //lho must be 0 for missing and 1, 2, 3 etc
    }
    tb.didEq=1;
  } else if (!strcmp("=", name)){
    tb.didEq=1;
  } else if (!strcmp("|",name)){
    aAppendN(" ||", 3);
    sAppendN(&sbt, "||", 2);
  } else if (!strcmp("&",name)){
    aAppendN(" &&", 3);
    sAppendN(&sbt, "&&", 2);
  }
}

static inline int handleTheta(nodeInfo ni, char *name, D_ParseNode *xpn) {
  if (nodeHas(theta)){
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    sPrint(&_gbuf,"_THETA_%s_",v);
    int ii = strtoimax(v,NULL,10);
    if (ii > tb.maxtheta){
      tb.maxtheta =ii;
    }
    if (new_or_ith(_gbuf.s)){
      addSymbolStr(_gbuf.s);
    }
    scRecordName(_gbuf.s);
    sAppend(&sb,"_THETA_%s_",v);
    sAppend(&sbDt,"_THETA_%s_",v);
    sAppend(&sbt,"THETA[%s]",v);
    /* Free(v); */
    return 1;
  }
  return 0;
}

static inline int handleEta(nodeInfo ni, char *name, D_ParseNode *xpn) {
  if (nodeHas(eta)){
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    int ii = strtoimax(v,NULL,10);
    if (ii > tb.maxeta){
      tb.maxeta =ii;
    }
    sPrint(&_gbuf,"_ETA_%s_",v);
    if (new_or_ith(_gbuf.s)){
      addSymbolStr(_gbuf.s);
    }
    scRecordName(_gbuf.s);
    sAppend(&sb, "_ETA_%s_",v);
    sAppend(&sbDt, "_ETA_%s_",v);
    sAppend(&sbt,"ETA[%s]",v);
    /* Free(v); */
    return 1;
  }
  return 0;
}

static inline void handleSafeZero(nodeInfo ni, char *name, int i, int *safe_zero, D_ParseNode *xpn) {
  if (nodeHas(mult_part)){
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (i == 0){
      if (!strcmp("/",v)){
        aAppendN("_div0(", 6);
        *safe_zero = 1;
      } else {
        *safe_zero = 0;
      }
    }
    if (i == 1){
      if (*safe_zero){
        aAppendN(")", 1);
      }
      *safe_zero = 0;
    }
    /* Free(v); */
  }
}
