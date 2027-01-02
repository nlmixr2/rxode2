static inline int handleFunctionIsNan(transFunctions *tf) {
  if (!strcmp("is.nan", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    D_ParseNode *xpn = d_get_child(tf->pn, 2);
    char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    int allSpace=allSpaces(v2);
    /* Free(v2); */
    if (ii != 1 || (ii == 1 && allSpace)) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'is.nan' takes 1 argument"));
    }
    sAppendN(&sb, "isnan", 5);
    sAppendN(&sbDt, "isnan", 5);
    sAppendN(&sbt, "is.nan", 6);
    return 1;
  }
  return 0;
}

static inline int handleFunctionIsNa(transFunctions *tf) {
  if (!strcmp("is.na", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    D_ParseNode *xpn = d_get_child(tf->pn, 2);
    char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    int allSpace=allSpaces(v2);
    /* Free(v2); */
    if (ii != 1 || (ii == 1 && allSpace)) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'is.na' takes 1 argument"));
    }
    sAppendN(&sb, "ISNA", 4);
    sAppendN(&sbDt, "ISNA", 4);
    sAppendN(&sbt, "is.na", 5);
    return 1;
  }
  return 0;
}

static inline int handleFunctionIsFinite(transFunctions *tf) {
  if (!strcmp("is.finite", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    D_ParseNode *xpn = d_get_child(tf->pn, 2);
    char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    int allSpace=allSpaces(v2);
    /* Free(v2); */
    if (ii != 1 || (ii == 1 && allSpace)) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'is.finite' takes 1 argument"));
    }
    sAppendN(&sb, "R_FINITE", 8);
    sAppendN(&sbDt, "R_FINITE", 8);
    sAppendN(&sbt, "is.finite", 9);
    return 1;
  }
  return 0;
}

static inline int handleFunctionIsInfinite(transFunctions *tf) {
  if (!strcmp("is.infinite", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    D_ParseNode *xpn = d_get_child(tf->pn, 2);
    char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
    int allSpace=allSpaces(v2);
    /* Free(v2); */
    if (ii != 1 || (ii == 1 && allSpace)) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'is.infinite' takes 1 argument"));
    }
    if (sbt.o > 0 && sbt.s[sbt.o-1] == '!'){
      sb.o--;sbDt.o--;
      sAppendN(&sb, "R_FINITE", 8);
      sAppendN(&sbDt, "R_FINITE", 8);
    } else {
      sAppendN(&sb, "!R_FINITE", 9);
      sAppendN(&sbDt, "!R_FINITE", 9);
    }
    sAppendN(&sbt, "is.infinite", 11);
    return 1;
  }
  return 0;
}

// The only argument of the call as a name, NULL when it is anything else
static inline char *functionNameArg(transFunctions *tf) {
  D_ParseNode *xpn = d_get_child(tf->pn, 2);
  char *v = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
  if (d_get_number_of_children(d_get_child(tf->pn, 3)) != 0) return NULL;
  if (!isalpha((unsigned char)v[0]) && v[0] != '.') return NULL;
  for (const char *p = v; *p; p++) {
    if (!isalnum((unsigned char)*p) && *p != '.' && *p != '_') return NULL;
  }
  return v;
}

// Make `name` an input of the model that is read by its parameter slot, whose
// index codegen.c defines as _rxPresPar_<name>; 0 when it cannot be one.
static inline int registerSlotInput(const char *name, int kind) {
  int fn = tb.fn;
  tb.fn = 0;
  int isNew = new_or_ith(name);
  int ix = tb.ix;
  tb.fn = fn;
  if (isNew) {
    addSymbolStr((char*)name);
    ix = NV - 1;
  }
  if (ix < 0) return 0;
  tb.present[ix] = kind;
  return 1;
}

static inline int slotInputError(transFunctions *tf) {
  updateSyntaxCol();
  trans_syntax_error_report_fn(_gbuf.s);
  tf->i[0] = tf->nch;
  return 1;
}

// present(x): 1 when the data, iCov or params supply x, 0 otherwise.  It reads
// the raw parameter slot, never the model variable, which the model may reassign.
static inline int handleFunctionPresent(transFunctions *tf) {
  if (strcmp("present", tf->v)) return 0;
  char *v = functionNameArg(tf);
  if (v == NULL) {
    sPrint(&_gbuf, "%s", _("'present' takes 1 argument, the name of a covariate or parameter"));
    return slotInputError(tf);
  }
  if (!rxstrcmpi("CMT", v)) v = "CMT"; // stored under this name
  if (!registerSlotInput(v, inputPresent)) {
    sPrint(&_gbuf, _("'present()' cannot be applied to '%s'"), v);
    return slotInputError(tf);
  }
  aAppendN("_rxPresent(_PP[_rxPresPar_", 26);
  doDot2(&sb, &sbDt, v);
  aAppendN("])", 2);
  sAppend(&sbt, "present(%s)", v);
  tf->i[0] = tf->nch; // the argument is a name, not an expression
  tf->depth[0] = 1;
  return 1;
}

// rxControl(option): the value of a numeric or logical rxSolve() option.  The
// solve puts it in the slot of the parameter `rxControl.<option>`.
static inline int handleFunctionControl(transFunctions *tf) {
  if (strcmp("rxControl", tf->v)) return 0;
  char *v = functionNameArg(tf);
  if (v == NULL) {
    sPrint(&_gbuf, "%s", _("'rxControl' takes 1 argument, the name of an rxSolve() option"));
    return slotInputError(tf);
  }
  sbuf par;
  sNull(&par);
  sIni(&par);
  sPrint(&par, "rxControl.%s", v);
  int ok = registerSlotInput(par.s, inputControl);
  if (ok) {
    aAppendN("(_PP[_rxPresPar_", 16);
    doDot2(&sb, &sbDt, par.s);
    aAppendN("])", 2);
    sAppend(&sbt, "rxControl(%s)", v);
  }
  sFree(&par);
  tf->i[0] = tf->nch;
  tf->depth[0] = 1;
  return 1;
}
