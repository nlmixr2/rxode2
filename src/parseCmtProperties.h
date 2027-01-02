static inline int handleCmtPropertyFbio(nodeInfo ni, char *name, char *v) {
  if (nodeHas(fbio)){
    sb.o=0;sbDt.o=0; sbt.o=0;
    if ((tb.dprop[tb.id] & propF) == 0) {
      tb.dprop[tb.id] += propF;
    }
    sAppend(&sb, "_f[__DDT%d__] = ", tb.id);
    sAppend(&sbDt, "_f[__DDT%d__] = ", tb.id);
    sAppend(&sbt, "f(%s)=", v);
    tb.curPropN=tb.id;
    if (foundF == 0) needSort |= 1; // & 1 when F (or mtime())
    foundF=1;
    aType(FBIO);
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyAlag(nodeInfo ni, char *name, char *v) {
  if (nodeHas(alag)) {
    sb.o=0;sbDt.o=0; sbt.o=0;
    if ((tb.dprop[tb.id] & propAlag) == 0) {
      tb.dprop[tb.id] += propAlag;
    }
    sAppend(&sb, "_alag[__DDT%d__] = ", tb.id);
    sAppend(&sbDt, "_alag[__DDT%d__] = ", tb.id);
    sAppend(&sbt, "alag(%s)=", v);
    tb.curPropN=tb.id;
    if (foundLag == 0) needSort |= 2; // & 2 when alag
    foundLag=1;
    aType(ALAG);
    int lagP = tb.id+1;
    int found = 0;
    for (int i = 0; i < tb.alagn; ++i) {
      if (tb.alag[i] == lagP) {
        found = 1;
        break;
      }
    }
    if (found == 0) {
      tb.alag[tb.alagn] = lagP;
      tb.alagn++;
    }
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyDur(nodeInfo ni, char *name, char *v) {
  if (nodeHas(dur)) {
    if ((tb.dprop[tb.id] & propDur) == 0) {
      tb.dprop[tb.id] += propDur;
    }
    sb.o=0;sbDt.o=0; sbt.o=0;
    sAppend(&sb, "_dur[__DDT%d__] = ", tb.id);
    sAppend(&sbDt, "_dur[__DDT%d__] = ", tb.id);
    sAppend(&sbt, "dur(%s)=", v);
    tb.curPropN=tb.id;
    if (foundDur == 0) needSort |= 4; // & 4 when dur
    foundDur=1;
    aType(DUR);
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyRate(nodeInfo ni, char *name, char *v) {
  if (nodeHas(rate)){
    sb.o=0;sbDt.o=0; sbt.o=0;
    if ((tb.dprop[tb.id] & propRate) == 0) {
      tb.dprop[tb.id] += propRate;
    }
    sAppend(&sb, "_rate[__DDT%d__] = ", tb.id);
    sAppend(&sbDt, "_rate[__DDT%d__] = ", tb.id);
    sAppend(&sbt, "rate(%s)=", v);
    tb.curPropN=tb.id;
    if (foundRate == 0) needSort |= 8; // & 8 when rate
    foundRate=1;
    aType(RATE);
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyPast(nodeInfo ni, char *name, char *v, D_ParseNode *pn) {
  if (nodeHas(past)) {
    sb.o=0;sbDt.o=0; sbt.o=0;
    if ((tb.dprop[tb.id] & propPast) == 0) {
      tb.dprop[tb.id] += propPast;
    }
    // second argument (delay duration tau); captured as source text so the
    // normalized model round-trips past(state,tau)=expr and R can match it to
    // the corresponding delay(state,tau).
    D_ParseNode *xpnTau = d_get_child(pn, 4);
    char *tau = (char*)rc_dup_str(xpnTau->start_loc.s, xpnTau->end);
    sAppend(&sb, "_past[__DDT%d__] = ", tb.id);
    sAppend(&sbDt, "_past[__DDT%d__] = ", tb.id);
    sAppend(&sbt, "past(%s,%s)=", v, tau);
    tb.curPropN=tb.id;
    if (foundPast == 0) needSort |= 16; // & 16 when past
    foundPast=1;
    aType(PAST);
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyIndLin(nodeInfo ni, char *name, char *v) {
  if (nodeHas(indLin_prop)){
    sb.o=0;sbDt.o=0; sbt.o=0;
    tb.hasIndLinProp = 1;
    // Sized from `v`, not a fixed buffer: `v` is a compartment name, and
    // rxSensMatExp() names a second-order sensitivity compartment
    // `rx__sens_<state>_BY_<p>_BY_<q>__`, which passes 150 bytes with ordinary
    // parameter names.  snprintf() into a fixed buffer truncated silently, so
    // two distinct compartments could share one C symbol -- one forcing
    // overwriting the other in a model that still compiled.
    //
    // A copy rather than a pointer into `_gbuf`: `new_or_ith()` below writes
    // `_gbuf` on its interpolation-clash path, which would realloc it out from
    // under the name that is about to be registered.
    size_t lhsN = strlen(v) + 11;
    char *lhsVar = R_alloc(lhsN, sizeof(char));
    snprintf(lhsVar, lhsN, "rx_indLin_%s", v);
    if (new_or_ith(lhsVar)) {
      addSymbolStr(lhsVar);
      new_or_ith(lhsVar);
    }
    tb.lh[tb.ix] = isLHS;
    if (tb.lho[tb.ix] == 0) {
      tb.lho[tb.ix] = tb.lhi++;
    }
    // doDot2(), not a plain sAppend(): the compartment name can carry a `.`
    // (`rx__sens_central_BY_eta.cl__`, from a sensitivity wrt a dotted
    // parameter), and everything else that names this variable -- its
    // declaration, its `_PL[]` read, and codegen's `_matf[] +=` line -- writes
    // it through doDot() as `_DoT_`.  Emitting the raw name here left the
    // assignment referring to an undeclared identifier, which C then read as a
    // struct member access.
    doDot2(&sb, &sbDt, lhsVar);
    sAppendN(&sb, " = ", 3);
    sAppendN(&sbDt, " = ", 3);
    sAppend(&sbt, "indLin(%s)=", v);
    aType(TASSIGN);
    // the line assigns rx_indLin_<v>, not the symbol whose index the compartment has
    aProp(tb.ix);
    scMarkLhs(tb.ix);
    scMarkTime(); // (never computed once per subject)
    // The forcing's right-hand side is parsed next; record the symbols it
    // reads so wIndLin can report the state-dependent forcings.  Cleared in
    // finalizeLine() / by ENDLINE.
    tb.curIndLin = tb.id + 1;
    tb.curStmt = pushIndLinStmt(tb.id, 1);
    return 1;
  }
  return 0;
}

static inline int handleCmtPropertyCmtOrder(nodeInfo ni, char *name, char *v) {
  if (nodeHas(cmt_statement)) {
    sb.o=0; sbDt.o=0; sbt.o=0;
    //sAppend(&sbt, "cmt(%s)", v);
    sAppend(&sbNrm, "cmt(%s);\n", v);
    addLine(&sbNrmL, "cmt(%s);\n", v);
    return 1;
  }
  return 0;
}

// A compartment property statement (f(), alag(), dur(), rate(), past(),
// indLin()) or a cmt() statement; *isCmt is set for the latter.
static inline int isCmtPropertyNode(nodeInfo ni, char *name, int *isCmt) {
  *isCmt = 0;
  if (nodeHas(fbio) || nodeHas(alag) || nodeHas(dur) || nodeHas(rate) ||
      nodeHas(past) || nodeHas(indLin_prop)) {
    return 1;
  }
  return (*isCmt = nodeHas(cmt_statement));
}

static inline int handleCmtProperty(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn) {
  int isCmt = 0;
  if (i == 2 && isCmtPropertyNode(ni, name, &isCmt)) {
    char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    if (!cmtNameOk(v)) return 1;
    int hasLhs=isCmtLhsStatement(ni, name, v);
    int from = (isCmt || nodeHas(indLin_prop)) ? fromCMT : fromCMTprop;
    int didxn = tb.didxn;
    if (new_de(v, from)){
      add_de(ni, name, v, hasLhs, from);
      aProp(tb.de.n);
    } else {
      new_or_ith(v);
      aProp(tb.ix);
      /* printf("de[%d]->%s[%d]\n",tb.id,v,tb.ix); */
    }
    // a cmt() that numbers the compartment stays in the normalized model, also
    // when splitBolus(), f() etc named it before
    if (tb.didxn != didxn) handleCmtPropertyCmtOrder(ni, name, v);
    int tmp = handleCmtPropertyFbio(ni, name, v) ||
      handleCmtPropertyAlag(ni, name, v) ||
      handleCmtPropertyDur(ni, name, v) ||
      handleCmtPropertyRate(ni, name, v) ||
      handleCmtPropertyPast(ni, name, v, pn) ||
      handleCmtPropertyIndLin(ni, name, v);
    (void) tmp;
    return 1;
  }
  return 0;
}

static inline int handleRemainingAssignmentsIniProp(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn, char *v) {
  if ((rx_syntax_allow_ini && nodeHas(ini)) || nodeHas(ini0)) {
    sb.o =0; sbDt.o =0;
    /* aAppendN("(__0__)", 7); */
    aType(TINI);
    doDot2(&sb, &sbDt, v);
    if (nodeHas(ini) && !new_de(v, fromCMTprop)) {
      if (tb.idu[tb.id] == 0) {
        new_or_ith(v);
        if (tb.lh[tb.ix] == isSuppressedLHS || tb.lh[tb.ix] == 29){
          tb.lh[tb.ix] = 29;
        } else {
          tb.lh[tb.ix] = isLhsStateExtra;
        }
      } else {
        updateSyntaxCol();
        sPrint(&_gbuf,"Cannot assign state variable %s; For initial condition assigment use '%s(0) ='",v,v);
        trans_syntax_error_report_fn(_gbuf.s);
      }
    } else if (nodeHas(ini0) && !new_de(v, fromCMTprop) &&
               (tb.dprop[tb.id] & prop0) == 0) {
      // x(0) of a compartment cmt() declared: record it, so that without a
      // d/dt(x) it is refused as in any other order ("'x(0)' present...")
      // rather than emitted as an assignment of the constant
      tb.dprop[tb.id] += prop0;
    }
    return 1;
  }
  return 0;
}

static inline void handleRemainingAssignmentsRestProp(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn, char *v) {
  sb.o = 0; sbDt.o = 0;
  doDot2(&sb, &sbDt, v);
  if (!new_de(v, fromCMTprop)) {
    if (tb.idu[tb.id] == 0){
      // Change to 19 for LHS w/stateExtra
      new_or_ith(v);
      if (tb.lh[tb.ix] == isSuppressedLHS || tb.lh[tb.ix] == 29){
        tb.lh[tb.ix] = 29;
      } else {
        tb.lh[tb.ix] = isLhsStateExtra;
      }
    } else {
      sPrint(&_gbuf,"Cannot assign state variable %s; For initial condition assigment use '%s(0) ='",v,v);
      updateSyntaxCol();
      trans_syntax_error_report_fn(_gbuf.s);
    }
  }
  aType(TASSIGN);
}

static inline int handleRemainingAssignmentsCalcPropMtime(nodeInfo ni, char *name){
  if (nodeHas(mtime)){
    if (tb.lho[tb.ix] == 0) {
      tb.lho[tb.ix] = tb.lhi++;
    }
    tb.lh[tb.ix] = isLHS;
    // one time per variable, also when it is declared again: the generated code writes one
    if (tb.mtime[tb.ix] != 1) nmtime++;
    tb.mtime[tb.ix] = 1;
    return 1;
  }
  return 0;
}


static inline int handleRemainingAssignmentsCalcPropComplexAssign(nodeInfo ni, char *name, D_ParseNode *pn, char *v) {
  if (nodeHas(assignment)  || (!rx_syntax_allow_ini && nodeHas(ini))) {
    // The right-hand side is parsed next; remember what it assigns so an
    // indLin() forcing can be traced through it (see recordIndLinRef()).
    // Cleared by ENDLINE.
    tb.curLhs = tb.ix;
    tb.curStmt = (tb.ix >= 0) ? pushIndLinStmt(tb.ix, 0) : -1;
    if (tb.ix >= 0) scMarkLhs(tb.ix);
    if (tb.ix+1 == NV && tb.NEnd != NV){
      // New assignment
      tb.ixL = tb.ix;
      tb.lh[tb.ix] = isLHS;
      if (!strcmp(v, "rxdummyLhs")) {
        tb.dummyLhs = 1;
      } else if (tb.lho[tb.ix] == 0) {
        tb.lho[tb.ix] = tb.lhi++;
      }
    } else if (tb.ix < 0){
      if (!strcmp("rxlin___", v)) {
        tb.ixL=-1;
      } else {
        sPrint(&_gbuf,"cannot assign protected variable '%s'",v);
        updateSyntaxCol();
        trans_syntax_error_report_fn(_gbuf.s);
      }
    } else {
      if (tb.lh[tb.ix] == isLHSstr ||
          tb.lh[tb.ix] == isSuppressedLHSstr) {
        D_ParseNode *xpn = d_get_child(pn, 2);
        const char* v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
        double d = 0.0;
        int nd = sscanf(v2, "%lf", &d);
        if (nd == 1) {
          if (v2[0] == '-') return 1;
          if (round(d) != d) {
            errorStrAssign(v);
            return 0;
          } else {
            new_assign_str(v);
            int cur = round(d);
            if (cur < 1 || cur > tb.sin[tb.id]) {
              errorStrAssign(v);
              return 0;
            }
          }
        }
      } else if (tb.lh[tb.ix] == notLHS){
        tb.lh[tb.ix] = isLHSparam;
        if (tb.lho[tb.ix] == 0) tb.lho[tb.ix] = tb.lhi++;
      } else {
        tb.lh[tb.ix] = isLHS;
        if (!strcmp(v, "rxdummyLhs")) {
          tb.dummyLhs = 1;
        } else if (tb.lho[tb.ix] == 0) {
          tb.lho[tb.ix] = tb.lhi++;
        }
      }
      tb.ixL=-1;
    }
    return 1;
  }
  return 0;
}


static inline int handleRemainingAssignmentsCalcPropIni(nodeInfo ni, char *name, D_ParseNode *pn, char *v) {
  if (tb.ix < 0) {
    sPrint(&_gbuf,"cannot assign protected variable '%s'",v);
    updateSyntaxCol();
    trans_syntax_error_report_fn(_gbuf.s);
    return 0;
  } else {
    if (nodeHas(ini) || nodeHas(ini0)) {
      D_ParseNode *xpn;
      double d;
      if (tb.lh[tb.ix] == isLHSstr ||
          tb.lh[tb.ix] == isSuppressedLHSstr) {
        if (nodeHas(ini0)) {
          sPrint(&_gbuf,"cannot have initial conditions for string variable '%s'",v);
          updateSyntaxCol();
          trans_syntax_error_report_fn(_gbuf.s);
          return 0;
        } else {
          xpn = d_get_child(pn, 2);
          /* Free(v); */
          const char* v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
          sscanf(v2, "%lf", &d);
          if (round(d) != d) {
            errorStrAssign(v);
            return 0;
          } else {
            new_assign_str(v); // get the tb.id
            int cur = round(d);
            if (cur < 1 || cur > tb.sin[tb.id]) {
              errorStrAssign(v);
              return 0;
            }
          }
        }
        return 1;
      } else if (tb.ini[tb.ix] == 0) {
        // If there is only one initialzation call, then assume
        // this is a parameter with an initial value.
        tb.ini[tb.ix] = 1;
        if (nodeHas(ini0)){
          tb.ini0[tb.ix] = 1;
          if (new_de(v, fromCMTprop)) {
            add_de(ni, name, v, 0, fromCMTprop);
          }
          if ((tb.dprop[tb.id] & prop0) == 0) {
            tb.dprop[tb.id] += prop0;
          }
          xpn = d_get_child(pn, 3);
          /* Free(v); */
          v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
          sscanf(v, "%lf", &d);
          tb.iniv[tb.ix] = d;
          tb.ini_i++;
        } else {
          tb.ini0[tb.ix] = 0;
          if (tb.lh[tb.ix] == isLhsStateExtra) {
            // cmt() declared it before this constant (cmt(cp); cp <- 5): an
            // assigned variable, not a parameter with a default value, as
            // isCmtLhsStatement() makes a constant assigned before its cmt()
            tb.ini[tb.ix] = 2;
          } else if (strncmp(v,"rx_",3)==0){
            tb.lh[tb.ix] = isLHS;
            if (tb.lho[tb.ix] == 0) {
              tb.lho[tb.ix] = tb.lhi++;
            }
          } else {
            xpn = d_get_child(pn, 2);
            /* Free(v); */
            v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
            sscanf(v, "%lf", &d);
            tb.iniv[tb.ix] = d;
            tb.ini_i++;
          }
        }
        /* Free(v); */
        return 1;
      } else {
        // There is more than one call to this variable, it is a
        // conditional variable
        /* Rprintf("Duplicate %s; %d %d\n", v, tb.lh[tb.ix], tb.ini0[tb.ix]); */
        if (tb.lh[tb.ix] != isLHS){
          tb.lh[tb.ix] = isLHS;

          if (!strcmp(v, "rxdummyLhs")) {
            tb.dummyLhs = 1;
          } else if (tb.lho[tb.ix] == 0) {
            tb.lho[tb.ix] = tb.lhi++;
          }
          if (nodeHas(ini0) && tb.ini0[tb.ix] == 1){
            sPrint(&_gbuf,"cannot have conditional initial conditions for '%s'",v);
            updateSyntaxCol();
            trans_syntax_error_report_fn(_gbuf.s);
          } else if (tb.ini0[tb.ix] == 1){
            tb.iniv[tb.ix] = NA_REAL;
            tb.ini_i--;
          } else if (tb.ini[tb.ix] == 1){
            tb.iniv[tb.ix] = NA_REAL;
            tb.ini_i--;
          }
        }
        tb.ini0[tb.ix] = 0;
      }
    }
  }
  return 0;
}

static inline int handleRemainingAssignmentsCalcProps(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn, char *v) {
  if (!handleRemainingAssignmentsIniProp(ni, name, i, pn, xpn, v)){
    handleRemainingAssignmentsRestProp(ni, name, i, pn, xpn, v);
  }
  new_or_ith(v);
  aProp(tb.ix);
  if (!(handleRemainingAssignmentsCalcPropMtime(ni, name) ||
        handleRemainingAssignmentsCalcPropComplexAssign(ni, name, pn, v))) {
    return handleRemainingAssignmentsCalcPropIni(ni, name, pn, v);
  }
  return 0;
}

static inline int finalizeLineParam(nodeInfo ni, char *name) {
  if (nodeHas(param_statement)) {
    sbDt.o = 0; sbt.o = 0;
    sAppend(&sbNrm, "param%s;\n", sbt.s);
    addLine(&sbNrmL, "param%s;\n", sbt.s);
    ENDLINE;
    return 1;
  }
  return 0;
}

static inline int finalizeLineInterp(nodeInfo ni, char *name) {
  if (nodeHas(interp_statement)) {
    sbDt.o = 0; sbt.o = 0;
    switch(tb.interpC) {
    case 1: // linear
      sAppend(&sbNrm, "linear%s;\n", sbt.s);
      addLine(&sbNrmL, "linear%s;\n", sbt.s);
      break;
    case 2: // locf
      sAppend(&sbNrm, "locf%s;\n", sbt.s);
      addLine(&sbNrmL, "locf%s;\n", sbt.s);
      break;
    case 3: //nocb
      sAppend(&sbNrm, "nocb%s;\n", sbt.s);
      addLine(&sbNrmL, "nocb%s;\n", sbt.s);
      break;
    case 4: // midpoint
      sAppend(&sbNrm, "midpoint%s;\n", sbt.s);
      addLine(&sbNrmL, "midpoint%s;\n", sbt.s);
      break;
    case 5: // spline
      sAppend(&sbNrm, "spline%s;\n", sbt.s);
      addLine(&sbNrmL, "spline%s;\n", sbt.s);
      break;
    case 6: // pchip
      sAppend(&sbNrm, "pchip%s;\n", sbt.s);
      addLine(&sbNrmL, "pchip%s;\n", sbt.s);
      break;
    }
    tb.interpC=0; // reset to default
    ENDLINE;
    return 1;
  }
  return 0;
}
