// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
static inline void handleFunctionPnormError(transFunctions *tf) {
  if (tf->isPnorm) {
    trans_syntax_error_report_fn(_("'pnorm' in rxode2 takes 1-3 arguments pnorm(q, mean, sd)"));
  } else if (!strcmp("qnorm", tf->v)) {
    trans_syntax_error_report_fn(_("'qnorm' in rxode2 takes 1-3 arguments qnorm(p, mean, sd)"));
  } else {
    trans_syntax_error_report_fn(_("'dnorm' in rxode2 takes 1-3 arguments dnorm(x, mean, sd)"));
  }
}

static inline int handleFunctionPnorm(transFunctions *tf) {
  if ((tf->isPnorm = !strcmp("pnorm", tf->v)) ||
      !strcmp("qnorm", tf->v) || !strcmp("dnorm", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    int bad = ii > 3;
    if (ii == 1) {
      D_ParseNode *xpn = d_get_child(tf->pn, 2);
      char *v2 = (char*)rc_dup_str(xpn->start_loc.s, xpn->end);
      bad = allSpaces(v2);
      /* Free(v2); */
    }
    if (bad) {
      updateSyntaxCol();
      handleFunctionPnormError(tf);
    } else {
      sAppend(&sb, "_%s%d(", tf->v, ii);
      sAppend(&sbDt,"_%s%d(", tf->v, ii);
      sAppend(&sbt, "%s(", tf->v);
    }
    tf->i[0] = 1;// Parse next arguments
    tf->depth[0]=1;
    return 1;
  }
  return 0;
}

static inline int handleFunctionTransit(transFunctions *tf) {
  if (!strcmp("transit", tf->v)) {
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    tb.doseHist = 1; // reads podo() and tad()
    if (ii == 2){
      sAppend(&sb,   "_transit3P(%d, t, _cSub, ", tb.lastDdt);
      sAppend(&sbDt, "_transit3P(%d, t, _cSub, ", tb.lastDdt);
      sAppendN(&sbt,"transit(", 8);
    } else if (ii == 3){
      sAppend(&sb,   "_transit4P(%d, t, _cSub, ", tb.lastDdt);
      sAppend(&sbDt, "_transit4P(%d, t, _cSub, ", tb.lastDdt);
      sAppendN(&sbt,"transit(", 8);
    } else {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'transit' takes 2-3 arguments transit(n, mtt, bio)"));
    }
    tf->i[0] = 1;// Parse next arguments
    tf->depth[0] = 1;
    return 1;
  }
  return 0;
}


// Whether tf->v is r<dist>, rx<dist> or ri<dist>; sets tf->isInd for ri<dist>.
static inline int isRandomFamily(transFunctions *tf, const char *r, const char *rx,
                                 const char *ri) {
  if (!strcmp(r, tf->v) || !strcmp(rx, tf->v)) return 1;
  if (!strcmp(ri, tf->v)) {
    tf->isInd = 1;
    return 1;
  }
  return 0;
}

static inline int isRxnormOrRelatedNode(transFunctions *tf) {
  return (tf->isNorm = isRandomFamily(tf, "rnorm", "rxnorm", "rinorm")) ||
    (tf->isNormV = isRandomFamily(tf, "rnormV", "rxnormV", "rinormV")) ||
    (tf->isCauchy = isRandomFamily(tf, "rcauchy", "rxcauchy", "ricauchy")) ||
    (tf->isF = isRandomFamily(tf, "rf", "rxf", "rif")) ||
    (tf->isGamma = isRandomFamily(tf, "rgamma", "rxgamma", "rigamma")) ||
    (tf->isBeta = isRandomFamily(tf, "rbeta", "rxbeta", "ribeta")) ||
    (tf->isUnif = isRandomFamily(tf, "runif", "rxunif", "riunif")) ||
    (tf->isWeibull = isRandomFamily(tf, "rweibull", "rxweibull", "riweibull")) ||
    (tf->isLnorm = isRandomFamily(tf, "rlnorm", "rxlnorm", "rilnorm"));
}

static inline int assertCorrectRxnormArgs2(transFunctions *tf, int nargs) {
  if (nargs != 2) {
    if (tf->isF) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rif'/'rxf'/'rf' takes 2 arguments 'rxf(df1, df2)'"));
      return 1;
    }
    if (tf->isBeta) {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'ribeta'/'rxbeta'/'rbeta' takes 2 arguments 'rxbeta(shape1, shape2)'"));
      return 1;
    }
  }
  return 0;
}

static inline int assertCorrectRxnormArgs12(transFunctions *tf, int nargs) {
  if (!(nargs == 1 || nargs == 2)) {
    if (tf->isGamma){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rigamma'/'rxgamma'/'rgamma' takes 1-2 arguments 'rxgamma(shape, rate)'"));
      return 1;
    }
    if (tf->isWeibull){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'riweibull'/'rxweibull'/'rweibull' takes 1-2 arguments 'rxweibull(shape, scale)'"));
      return 1;
    }
    if (tf->isLnorm){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rilnorm'/'rxlnorm'/'rlnorm' takes 1-2 arguments 'rxlnorm(meanlog, sdlog)'"));
      return 1;
    }
  }
  return 0;
}

static inline int assertCorrectRxnormArgs02(transFunctions *tf, int nargs) {
  if (nargs > 2) {
    updateSyntaxCol();
    if (tf->isNormV) {
      trans_syntax_error_report_fn(_("'rinormV'/'rxnormV'/'rnormV' takes 0-2 arguments 'rxnormV(mean, sd)'"));
      return 1;
    }
    if (tf->isNorm){
      trans_syntax_error_report_fn(_("'rinorm'/'rxnorm'/'rnorm' takes 0-2 arguments 'rxnorm(mean, sd)'"));
      return 1;
    }
    if (tf->isUnif){
      trans_syntax_error_report_fn(_("'riunif'/'rxunif'/'runif' takes 0-2 arguments 'rxunif(min, max)'"));
      return 1;
    }
    if (tf->isCauchy) {
      trans_syntax_error_report_fn(_("'ricauchy'/'rxcauchy'/'rcauchy' takes 0-2 arguments 'rxcauchy(location, scale)'"));
      return 1;
    }
  }
  return 0;
}

static inline int assertCorrectRxnormArgs(transFunctions *tf, int nargs) {
  return assertCorrectRxnormArgs2(tf, nargs) ||
    assertCorrectRxnormArgs12(tf, nargs) ||
    assertCorrectRxnormArgs02(tf, nargs);
}

static inline int handleFunctionRxnorm(transFunctions *tf) {
  if (isRxnormOrRelatedNode(tf)) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int nargs = getFunctionNargs(tf, 3);
    if (assertCorrectRxnormArgs(tf, nargs)) return 1;
    switch (nargs) {
    case 0:
      if (tf->isInd) {
        // rxnorm()
        sAppend(&sb,"%s((double)%d, 0.0, 1.0",  tf->v, tb.nInd);
        sAppend(&sbDt,"%s((double)%d, 0.0, 1.0", tf->v, tb.nInd++);
        foundF0=1;
      } else {
        sAppend(&sb,"%s(0.0, 1.0", tf->v);
        sAppend(&sbDt,"%s(0.0, 1.0", tf->v);
      }
      sAppend(&sbt, "%s(", tf->v);
      break;
    case 1:
      if (tf->isInd) {
        sAppend(&sb,"%s1((double)%d,", tf->v, tb.nInd);
        sAppend(&sbDt,"%s1((double)%d,", tf->v, tb.nInd++);
        foundF0=1;
      } else {
        sAppend(&sb,"%s1((double)", tf->v);
        sAppend(&sbDt,"%s1((double)", tf->v);
      }
      sAppend(&sbt, "%s(", tf->v);
      break;
    case 2:
      if (tf->isInd){
        foundF0=1;
        sAppend(&sb,"%s((double)%d, ", tf->v, tb.nInd);
        sAppend(&sbDt,"%s((double)%d, ", tf->v, tb.nInd++);
      } else {
        sAppend(&sb,"%s((double)", tf->v);
        sAppend(&sbDt,"%s((double)", tf->v);
      }
      sAppend(&sbt, "%s(", tf->v);
    }
    tf->i[0] = 1;// Parse next arguments
    tf->depth[0]=1;
    return 1;
  }
  return 0;
}

// Truncated draws (src/rxTmv.cpp).  ri<dist> draws are numbered with the other
// individual draws, rxTnormAr() and rxTtAr() by call site.
typedef enum {truncRecord, truncInd, truncAr} truncDrawKind;

typedef struct {
  const char *fn;
  int nargs;
  truncDrawKind kind;
  const char *usage;
} truncDraw;

static inline const truncDraw *findTruncDraw(const char *v) {
  static const truncDraw f[] = {
    {"rxTnorm", 4, truncRecord, "rxTnorm(mean, sd, lower, upper)"},
    {"rxTt", 5, truncRecord, "rxTt(df, mean, sd, lower, upper)"},
    {"rxTcauchy", 4, truncRecord, "rxTcauchy(location, scale, lower, upper)"},
    {"riTnorm", 4, truncInd, "riTnorm(mean, sd, lower, upper)"},
    {"riTt", 5, truncInd, "riTt(df, mean, sd, lower, upper)"},
    {"riTcauchy", 4, truncInd, "riTcauchy(location, scale, lower, upper)"},
    {"rxTnormAr", 5, truncAr, "rxTnormAr(mean, sd, lower, upper, phi)"},
    {"rxTtAr", 6, truncAr, "rxTtAr(df, mean, sd, lower, upper, phi)"},
    {NULL, 0, truncRecord, NULL}
  };
  for (int k = 0; f[k].fn != NULL; ++k) {
    if (!strcmp(f[k].fn, v)) return &f[k];
  }
  return NULL;
}

static inline int handleFunctionTruncDraw(transFunctions *tf) {
  const truncDraw *f = findTruncDraw(tf->v);
  if (f == NULL) return 0;
  if (tb.thread != 0) tb.thread = 2;
  tb.rng = 1; scMarkTime();
  if (functionNodeNargs(tf->pn) != f->nargs) {
    updateSyntaxCol();
    sPrint(&_gbuf, _("'%s' takes %d arguments '%s'"), f->fn, f->nargs, f->usage);
    trans_syntax_error_report_fn(_gbuf.s);
    return 1;
  }
  if (f->kind == truncRecord) {
    sAppend(&sb, "_%s((double)", f->fn);
    sAppend(&sbDt, "_%s((double)", f->fn);
  } else {
    int id = f->kind == truncAr ? tb.nTnormAr++ : tb.nInd++;
    if (f->kind == truncInd) foundF0 = 1;
    sAppend(&sb, "_%s(%d, (double)", f->fn, id);
    sAppend(&sbDt, "_%s(%d, (double)", f->fn, id);
  }
  sAppend(&sbt, "%s(", f->fn);
  tf->i[0] = 1;// Parse next arguments
  tf->depth[0]=1;
  return 1;
}

static inline int isRchisqOrRelatedNode(transFunctions *tf) {
  return !strcmp("rchisq", tf->v) ||
    !strcmp("rxchisq", tf->v) ||
    (tf->isInd = !strcmp("richisq", tf->v)) ||
    (tf->isExp = (!strcmp("rxexp", tf->v) ||
                  !strcmp("rexp", tf->v) ||
                  (tf->isInd = !strcmp("riexp", tf->v)))) ||
    (tf->isT = (!strcmp("rxt", tf->v) ||
                !strcmp("rt", tf->v) ||
                (tf->isInd = !strcmp("rit", tf->v))));
}

static inline int assertCorrectRxchisqArgs(transFunctions *tf, int nargs) {
  if (tf->isExp) {
    if (nargs > 1) {
      sPrint(&_gbuf, _("'%s' takes 0-1 argument"), tf->v);
      updateSyntaxCol();
      trans_syntax_error_report_fn(_gbuf.s);
      return 1;
    }
    return 0;
  }
  if (nargs != 1) {
    sPrint(&_gbuf, _("'%s' takes 1 argument"), tf->v);
    updateSyntaxCol();
    trans_syntax_error_report_fn(_gbuf.s);
    return 1;
  }
  return 0;
}

static inline int handleFunctionRchisq(transFunctions *tf) {
  if (isRchisqOrRelatedNode(tf)) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int nargs = getFunctionNargs(tf, 3);
    if (assertCorrectRxchisqArgs(tf, nargs)) return 1;
    switch(nargs){
    case 0:
      if (tf->isInd) {
        sAppend(&sb,"%s((double) %d, 1.0", tf->v, tb.nInd);
        sAppend(&sbDt,"%s((double) %d, 1.0", tf->v, tb.nInd++);
        foundF0=1;
      } else {
        sAppend(&sb,"%s(1.0", tf->v);
        sAppend(&sbDt,"%s(1.0", tf->v);
      }
      sAppend(&sbt, "%s(", tf->v);
      break;
    case 1:
      if (tf->isT){
        if (tf->isInd) {
          sAppend(&sb,"rit_((double) %d, ", tb.nInd);
          sAppend(&sbDt,"rit_((double) %d, ", tb.nInd++);
          foundF0=1;
          sAppendN(&sbt, "rit(", 4);
        } else {
          sAppendN(&sb,"rxt_(", 5);
          sAppendN(&sbDt,"rxt_(", 5);
          sAppendN(&sbt, "rxt(", 4);
        }
      } else {
        if (tf->isInd) {
          sAppend(&sb,"%s((double)%d, ", tf->v, tb.nInd);
          sAppend(&sbDt,"%s((double)%d, ", tf->v, tb.nInd++);
          foundF0=1;
        } else {
          sAppend(&sb,"%s((double)", tf->v);
          sAppend(&sbDt,"%s((double)", tf->v);
        }
        sAppend(&sbt, "%s(", tf->v);
      }
      break;
    }
    tf->i[0] = 1;// Parse next arguments
    tf->depth[0]=1;
    return 1;
  }
  return 0;
}

static inline int isRgeomOrRelated(transFunctions *tf) {
  return (!strcmp("rxgeom", tf->v) ||
          !strcmp("rgeom", tf->v) ||
          (tf->isInd = !strcmp("rigeom", tf->v)) ||
          (tf->isPois= !strcmp("rxpois", tf->v) ||
           !strcmp("rpois", tf->v) ||
           (tf->isInd = !strcmp("ripois", tf->v))));
}

static inline int assertCorrectGeomArgs(transFunctions *tf, int nargs) {
  if (nargs != 1) {
    updateSyntaxCol();
    if (tf->isPois){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'ripois'/'rxpois'/'rpois' takes 1 argument 'rxpois(lambda)'"));
    } else {
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rigeom'/'rxgeom'/'rgeom' takes 1 argument 'rxgeom(prob)'"));
    }
    return 1;
  }
  return 0;
}

static inline int handleFunctionRgeom(transFunctions *tf) {
  if (isRgeomOrRelated(tf)) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int nargs = getFunctionNargs(tf, 3);
    if (assertCorrectGeomArgs(tf, nargs)) return 1;
    if (tf->isInd) {
      sAppend(&sb, "(double)%s(%d, ", tf->v, tb.nInd);
      sAppend(&sbDt, "(double)%s(%d, ", tf->v, tb.nInd++);
      foundF0=1;
    } else {
      sAppend(&sb, "(double)%s(", tf->v);
      sAppend(&sbDt, "(double)%s(", tf->v);
    }
    sAppend(&sbt, "%s(", tf->v);
    tf->i[0] = 1;// Parse next arguments
    tf->depth[0]=1;
    return 1;
  }
  return 0;
}

static inline int handleFunctionRbinom(transFunctions *tf) {
  if (!strcmp("rbinom", tf->v) ||
      !strcmp("rxbinom", tf->v) ||
      (tf->isInd = !strcmp("ribinom", tf->v))) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    if (ii != 2){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'ribinom'/'rbinom'/'rxbinom' takes 2 arguments 'rxbinom(size, prob)'"));
    } else {
      if (tf->isInd){
        sAppend(&sb,   "ribinom(%d, (int)" , tb.nInd);
        sAppend(&sbDt, "ribinom(%d, (int)", tb.nInd++);
        sAppendN(&sbt, "ribinom(", 8);
      } else {
        aAppendN("rxbinom((int)", 13);
        sAppendN(&sbt, "rxbinom(", 8);
      }
    }
    tf->i[0]     = 1;// Parse next arguments
    tf->depth[0] =1;
    return 1;
  }
  return 0;
}

static inline int handleFunctionRnbinomMu(transFunctions *tf) {
  if (!strcmp("rnbinomMu", tf->v) ||
      !strcmp("rxnbinomMu", tf->v) ||
      (tf->isInd = !strcmp("rinbinomMu", tf->v))) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    if (ii != 2){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rinbinomMu'/'rnbinomMu'/'rxnbinomMu' takes 2 arguments 'rxnbinomMu(size, mu)'"));
    } else {
      if (tf->isInd){
        sAppend(&sb,   "rinbinomMu(%d, (int)" , tb.nInd);
        sAppend(&sbDt, "rinbinomMu(%d, (int)", tb.nInd++);
        sAppendN(&sbt, "rinbinomMu(", 10);
      } else {
        aAppendN("rxnbinomMu((int)", 16);
        sAppendN(&sbt, "rxnbinomMu(", 11);
      }
    }
    tf->i[0]     = 1;// Parse next arguments
    tf->depth[0] =1;
    return 1;
  }
  return 0;
}

static inline int handleFunctionRnbinom(transFunctions *tf) {
  if (!strcmp("rnbinom", tf->v) ||
      !strcmp("rxnbinom", tf->v) ||
      (tf->isInd = !strcmp("rinbinom", tf->v))) {
    if (tb.thread != 0) tb.thread = 2;
    tb.rng = 1; scMarkTime();
    int ii = d_get_number_of_children(d_get_child(tf->pn,3))+1;
    if (ii != 2){
      updateSyntaxCol();
      trans_syntax_error_report_fn(_("'rinbinom'/'rnbinom'/'rxnbinom' takes 2 arguments 'rxnbinom(size, prob)'"));
    } else {
      if (tf->isInd){
        sAppend(&sb,   "rinbinom(%d, (int)" , tb.nInd);
        sAppend(&sbDt, "rinbinom(%d, (int)", tb.nInd++);
        sAppendN(&sbt, "rinbinom(", 9);
      } else {
        aAppendN("rxnbinom((int)", 14);
        sAppendN(&sbt, "rxnbinom(", 9);
      }
    }
    tf->i[0]     = 1;// Parse next arguments
    tf->depth[0] =1;
    return 1;
  }
  return 0;
}
