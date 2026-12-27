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

// present(x): 1 when the data, iCov or params supply x, 0 otherwise.  It reads
// the raw parameter slot (never the model variable, which the model may
// reassign), whose index codegen.c defines as _rxPresPar_<x>.
static inline int handleFunctionPresent(transFunctions *tf) {
  if (strcmp("present", tf->v)) return 0;
  D_ParseNode *xpn = d_get_child(tf->pn, 2);
  char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
  int ok = d_get_number_of_children(d_get_child(tf->pn, 3)) == 0 &&
    (isalpha((unsigned char)v2[0]) || v2[0] == '.');
  for (const char *p = v2; ok && *p; p++) {
    ok = isalnum((unsigned char)*p) || *p == '.' || *p == '_';
  }
  if (!ok) {
    updateSyntaxCol();
    trans_syntax_error_report_fn(_("'present' takes 1 argument, the name of a covariate or parameter"));
    tf->i[0] = tf->nch;
    return 1;
  }
  int fn = tb.fn;
  tb.fn = 0;
  int isNew = new_or_ith(v2);
  int ix = tb.ix;
  tb.fn = fn;
  if (isNew) {
    addSymbolStr(v2);
    ix = NV - 1;
  }
  if (ix < 0) {
    updateSyntaxCol();
    sPrint(&_gbuf, _("'present()' cannot be applied to '%s'"), v2);
    trans_syntax_error_report_fn(_gbuf.s);
    tf->i[0] = tf->nch;
    return 1;
  }
  tb.present[ix] = 1;
  sAppendN(&sb, "_rxPresent(_PP[_rxPresPar_", 26);
  sAppendN(&sbDt, "_rxPresent(_PP[_rxPresPar_", 26);
  doDot2(&sb, &sbDt, v2);
  sAppendN(&sb, "])", 2);
  sAppendN(&sbDt, "])", 2);
  sAppend(&sbt, "present(%s)", v2);
  tf->i[0] = tf->nch; // the argument is a name, not an expression
  tf->depth[0] = 1;
  return 1;
}
