// -*- mode: C++; c-indent-level: 2; c-basic-offset: 2; indent-tabs-mode: nil; -*-
// Code generation for the subject-level model lines (#1726).
//
// The candidate units of subjConst.h are evaluated by _rxSubjConst() into the
// block the individual points to (ind->subjConst, layout in scLayout()), with
// its int header (ind->subjConstI: the subject it was filled for + 1, and the
// step covariates compared per call).  A model uses it only when enabled for
// the current solve through <prefix>subjConstEnable(), which stores the
// solve's generation: rxode2 enables the model it solves, and a caller running
// other models on the same solve enables each and points the individual at
// that model's own block (rxSetIndCache).  The header is cleared at subject
// initialization (rxSubjConstClear), so the values are filled on the model's
// first call for the subject; a caller that changes the parameters clears it.
// Per call the only other check is the step-interpolated (locf, nocb,
// midpoint) time-varying covariates the units read: a change refills it.
// Each candidate unit is emitted as
//
//   if (_sc != NULL && _sc[ok]) { x = _sc[v]; ... } else { <the lines> }
//
// so a unit reading a covariate interpolated smoothly in this solve (linear,
// spline, pchip: its ok flag is 0) runs per call as before.
#ifndef __CODEGENSUBJCONST_H__
#define __CODEGENSUBJCONST_H__

#include "parseSubjConst.h"
#include "subjConst.h"

static int _scOn = 0;        // this model has subject-level units
static int _scSize = 0;      // doubles per thread (the int header is in gon)
static int _scNKey = 0;
static int _scNCand = 0;
static int _scNUnit = 0;     // candidate units; the parts (subjConstHoist.h) follow them
static int _scHVal = 0;      // first value slot of the parts
static sbuf _scHLine;        // a line with its parts read from the block
static int _scHLineOn = 0;
static int *_scKeyPar = NULL; // key j -> its _PP index
static int *_scKeyOf = NULL;  // _PP index -> key j, -1 when not a key
static int *_scK = NULL;      // unit -> candidate index, -1 when not one
static int *_scVal = NULL;    // unit -> first value slot
static int *_scSame = NULL;   // unit -> its sbPm and sbPmDt lines are the same
static int _scFetched = 0;    // the function being written fetched _sc
// Line where a group of cached units is split, so code emitted between
// scCgLineClose() and scCgLineOpen() there runs on every path (-1: none).
static int _scGroupBreak = -1;

static inline void scCgFree(void) {
  R_Free(_scKeyPar);
  R_Free(_scKeyOf);
  R_Free(_scK);
  R_Free(_scVal);
  R_Free(_scSame);
  scInfoFree();
  if (_scHLineOn) sFree(&_scHLine);
  _scHLineOn = 0;
  _scNUnit = _scHVal = 0;
  _scOn = _scSize = _scNKey = _scNCand = _scFetched = 0;
  _scGroupBreak = -1;
}

// the key of leaf parameter p, added when it is new
static inline void scCgAddKey(int p, int *nk) {
  if (_scKeyOf[p] >= 0) return;
  _scKeyOf[p] = *nk;
  _scKeyPar[(*nk)++] = p;
}

static inline void scCgSetup(void) {
  scCgFree();
  scClassify(scEnabled());
  int nVal;
  scLayout(&_scNKey, &_scNCand, &nVal);
  if (_scNCand == 0) return;
  _scSize = 2 * _scNKey + _scNCand + nVal + 1; // + the owner tag
  int npar = 0;
  for (int k = 0; k < NV; ++k) {
    if (scInfo.parIdx[k] >= 0) npar++;
  }
  _scKeyPar = rxMemTag(fixed, R_Calloc(_scNKey + 1, int));
  _scKeyOf = rxMemTag(fixed, R_Calloc(npar + 1, int));
  for (int p = 0; p <= npar; ++p) _scKeyOf[p] = -1;
  int nu = scInfo.nUnit;
  _scK = rxMemTag(fixed, R_Calloc(nu + 1, int));
  _scVal = rxMemTag(fixed, R_Calloc(nu + 1, int));
  _scSame = rxMemTag(fixed, R_Calloc(nu + 1, int));
  int nk = 0, k = 0, v = 2 * _scNKey + _scNCand;
  for (int u = 0; u < nu; ++u) {
    _scK[u] = -1;
    if (!scInfo.uCand[u]) continue;
    _scK[u] = k++;
    _scVal[u] = v;
    v += scInfo.uOutN[u];
    for (int j = 0; j < scInfo.uLeafN[u]; ++j) {
      scCgAddKey(scInfo.leafPar[scInfo.uLeaf0[u] + j], &nk);
    }
    _scSame[u] = 1;
    for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
      if (strcmp(sbPm.line[l], sbPmDt.line[l])) _scSame[u] = 0;
    }
  }
  _scNUnit = k;
  _scHVal = v;
  for (int h = 0; h < scHoist.n; ++h) {
    for (int j = 0; j < scHoist.it[h].leafN; ++j) {
      scCgAddKey(scInfo.leafPar[scHoist.it[h].leaf0 + j], &nk);
    }
  }
  sIni(&_scHLine);
  _scHLineOn = 1;
  _scOn = 1;
}

// append part h's text
static inline void scCgPartText(sbuf *sb, int h) {
  sAppend(sb, "%.*s", scHoist.it[h].len, scHoist.txt.s + scHoist.it[h].a);
}

// Write [from, node's end) of a parsed line, node i's parts read from the block;
// returns the position written up to.
static int scCgPartNode(scParT *P, int u, int i, int from) {
  scNodeT *x = &P->nd[i];
  int h = x->root ? scHoistFind(u, P->s + x->a, x->b - x->a) : -1;
  if (h >= 0) {
    sAppend(&_scHLine, "%.*s((_sc != NULL && _sc[%d] != 0.0) ? _sc[%d] : (", x->a - from, P->s + from,
            2 * _scNKey + _scNUnit + h, _scHVal + h);
    scCgPartText(&_scHLine, h);
    sAppend(&_scHLine, "%s", "))");
    return x->b;
  }
  // the children are linked last first
  int n = 0;
  for (int k = x->kid; k >= 0; k = P->nd[k].next) n++;
  for (int j = n - 1; j >= 0; --j) {
    int k = P->nd[i].kid;
    for (int m = 0; m < j; ++m) k = P->nd[k].next;
    from = scCgPartNode(P, u, k, from);
  }
  return from;
}

// Line i as this function writes it: its subject-level parts are read from the
// block, computed in place when the block does not hold them.
static inline const char *scCgPartLine(int i, const char *line) {
  if (!_scFetched || scHoist.n == 0 || !scHoistable(sbPm.lType[i]) || !scHoistAny(scInfo.unit[i])) return line;
  scParT P;
  memset(&P, 0, sizeof(P));
  int r = scParseLine(&P, line);
  if (r >= 0) {
    sClear(&_scHLine);
    int at = scCgPartNode(&P, scInfo.unit[i], r, 0);
    sAppend(&_scHLine, "%s", line + at);
  }
  R_Free(P.nd);
  return r >= 0 ? _scHLine.s : line;
}

// After the extraC.h include: the slot setter and the slice fetch.
static inline void scCgHeader(const char *prefix) {
  if (!_scOn) {
    // every model can be enabled; one without values keeps none
    sAppend(&sbOut, "void %ssubjConstEnable(int gen) { (void)gen; }\n", prefix);
    sAppend(&sbOut, "int %ssubjConstSize(void) { return 0; }\n", prefix);
    return;
  }
  sAppend(&sbOut, "#include <string.h>\n#include <stdint.h>\n");
  sAppend(&sbOut, "// values of the subject-level model lines (#1726): the solve this\n"
          "// model is enabled for\n"
          "static int _rxScGen = -1;\n"
          "void %ssubjConstEnable(int gen) {\n  _rxScGen = gen;\n}\n"
          "// the doubles of a block this model fills (a caller that calls the model's dydt() itself attaches one)\n"
          "int %ssubjConstSize(void) {\n  return %d;\n}\n"
          "static void _rxSubjConst(int _cSub, double *_sc, int *_si, const char *_ch);\n"
          "// the block's first double names the model that filled it (the address of\n"
          "// this model's _rxScGen), at the same place whatever the model's layout;\n"
          "// a block another model filled is neither read nor refilled while it is\n"
          "// current, whoever attached it.  The values follow the tag.\n"
          "static inline __attribute__((always_inline)) double *_rxScGet(int _cSub,\n"
          "    rx_solving_options_ind *_ind, int _lhs) {\n"
          "  double *_tag = _ind->subjConst;\n"
          "  int *_si = _ind->subjConstI;\n"
          "  if (_tag == NULL || _si == NULL || _rxScGen != _solveData->subjConstGen ||\n"
          "      _ind->subjConstN < %d) return NULL;\n"
          "  double *_sc = _tag + 1;\n"
          "  const double _me = (double)(uintptr_t)&_rxScGen;\n"
          "  // the int header: the subject filled for + 1 (0: not filled), the step\n"
          "  // covariates compared per call, and whether every unit is usable\n"
          "  // filled for another subject, or before the individual's latest\n"
          "  // initialization or clear (its epoch): the subject's first call since\n"
          "  // evaluates the lines itself and marks the header (- subject - 1); the\n"
          "  // second fills, so a subject the model is called once for pays no fill\n"
          "  if (_si[0] != _cSub + 1 || _si[3] != _ind->subjConstEpoch) {\n"
          "    // a model's output pass may run on the block a caller attached for\n"
          "    // another model (nlmixr2est's pool): it only reads such a block\n"
          "    if (_lhs && _ind->subjConstUser != NULL) return NULL;\n"
          "    if (_tag[0] != _me || _si[0] != -_cSub - 1 || _si[3] != _ind->subjConstEpoch) {\n"
          "      _tag[0] = _me;\n      _si[0] = -_cSub - 1;\n      _si[3] = _ind->subjConstEpoch;\n      return NULL;\n    }\n"
          "    _rxSubjConst(_cSub, _sc, _si, NULL);\n  } else if (_tag[0] != _me) {\n    return NULL;\n  }",
          prefix, prefix, _scSize, _scSize);
  if (_scNKey > 0) {
    // a changed step covariate refills only the units that read it
    sAppend(&sbOut, " else if (_si[1] > 0) {\n"
            "    const double *_pp = _ind->par_ptr;\n"
            "    char _ch[%d];\n    int _any = 0;\n", _scNKey);
    for (int j = 0; j < _scNKey; ++j) {
      sAppend(&sbOut, "    _ch[%d] = (_sc[%d] > 0.0 && memcmp(_sc + %d, _pp + %d, sizeof(double)));\n"
              "    _any |= _ch[%d];\n", j, _scNKey + j, j, _scKeyPar[j], j);
    }
    sAppend(&sbOut, "    if (_any) _rxSubjConst(_cSub, _sc, _si, _ch);\n  }");
  }
  sAppend(&sbOut, "\n  return _sc;\n}\n");
}

// The functions that fetch the values: the model's own dydt(), calc_jac(),
// calc_lhs() and inis().  Not _rxPast(), which delay() calls from inside dydt()
// at another time, and not the functions rxode2 always takes from the solved
// model (F, Lag, Rate, Dur, mtime, ME, IndF): they also run inside the solves
// of other models on the same solve (nlmixr2est's ODE pool), whose own
// individual cache the individual then points to.
static inline int scCgUses(int show_ode) {
  return _scOn && !_rxgDev &&
    (show_ode == ode_dydt || show_ode == ode_jac || show_ode == ode_lhs ||
     show_ode == ode_ini);
}

// Whether the function emits a line of a cached unit; one that does not
// (eg F/Lag/Rate/Dur in most models) skips the fetch.
// Whether the function's slice (codegenSlice.h, options(rxode2.fullOpt))
// keeps a line of cached unit u; every line when it is not sliced.
static inline int scCgUnitKept(int u, int show_ode) {
  for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
    if (!cslEmitted(show_ode, l)) continue;
    if (_cslKeep == NULL || _cslKeep[l]) return 1;
  }
  return 0;
}

static inline int scCgNeeded(int show_ode) {
  // the slice this function keeps; the model loop computes the same one
  cslForFunction(show_ode);
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if ((_scK[u] >= 0 || scHoistAny(u)) && scCgUnitKept(u, show_ode)) return 1;
  }
  return 0;
}

// The values a function fetches assign every output of a kept unit
static inline void scCgUseOuts(int show_ode, int *use) {
  if (!scCgUses(show_ode)) return;
  cslForFunction(show_ode);
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_scK[u] < 0 || !scCgUnitKept(u, show_ode)) continue;
    for (int k = 0; k < scInfo.uOutN[u]; ++k) use[scInfo.outSym[scInfo.uOut0[u] + k]] = 1;
  }
}

// The variables _rxSubjConst() names: its units' lines and outputs
static inline int *scCgUseFill(void) {
  if (_cgKeepAll || !_csl.ok) return NULL;
  int *idf = cslZeros(_csl.h.n);
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_scK[u] < 0) continue;
    for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) cslMarkLine(l, idf);
  }
  sClear(&_scHLine);
  for (int h = 0; h < scHoist.n; ++h) {
    scCgPartText(&_scHLine, h);
    sAppend(&_scHLine, "%s", ";");
  }
  cslMarkText(_scHLine.s, idf);
  int *use = cslUseOfIds(idf);
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_scK[u] < 0) continue;
    for (int k = 0; k < scInfo.uOutN[u]; ++k) use[scInfo.outSym[scInfo.uOut0[u] + k]] = 1;
  }
  return use;
}

// In a function's preamble, after the parameters are loaded.
static inline void scCgFetch(int show_ode) {
  _scFetched = 0;
  if (!scCgUses(show_ode) || !scCgNeeded(show_ode)) return;
  sAppend(&sbOut, "  double *_sc = _rxScGet(_cSub, _ind, %d);\n  (void)_sc;\n"
          "  int _scAll = (_sc != NULL) ? _ind->subjConstI[2] : 0;\n  (void)_scAll;\n",
          show_ode == ode_lhs);
  _scFetched = 1;
}

static inline int scCgWrapUnit(int u, int show_ode) {
  // a unit the function's slice drops gets no branch or loads
  if (!_scFetched || _scK[u] < 0 || !scCgUnitKept(u, show_ode)) return 0;
  int pm = (show_ode == ode_dydt || show_ode == ode_mexp ||
            show_ode == ode_indLinVec);
  return pm || _scSame[u];
}

static inline void scCgAssignOuts(int u, const char *fmt) {
  for (int k = 0; k < scInfo.uOutN[u]; ++k) {
    sAppend(&sbOut, "    ");
    doDot(&sbOut, tb.ss.line[scInfo.outSym[scInfo.uOut0[u] + k]]);
    sAppend(&sbOut, fmt, _scVal[u] + k);
  }
}

// whether unit u (wrapped) continues the group of unit u - 1
static inline int scCgSameGroup(int u, int show_ode) {
  return u > 0 && u < scInfo.nUnit && scCgWrapUnit(u - 1, show_ode) &&
    scCgWrapUnit(u, show_ode) && scInfo.uStart[u] != _scGroupBreak;
}

// Before line i of the model loop: close the unit that ended on line i - 1
// and open the one that starts on line i.  A run of consecutive cached units
// is one group: when every unit is usable (_scAll) the group loads all its
// values under one branch; otherwise each unit checks its own ok flag.
static inline void scCgLineClose(int i, int show_ode) {
  if (!_scFetched) return;
  if (i > 0) {
    int u = scInfo.unit[i - 1];
    if (scInfo.uEnd[u] == i - 1 && scCgWrapUnit(u, show_ode)) {
      sAppend(&sbOut, "  }\n");
      if (!scCgSameGroup(u + 1, show_ode)) {
        sAppend(&sbOut, "  }\n"); // the group
      }
    }
  }
}

static inline void scCgLineOpen(int i, int show_ode) {
  if (!_scFetched) return;
  if (i < sbPm.n) {
    int u = scInfo.unit[i];
    if (scInfo.uStart[u] == i && scCgWrapUnit(u, show_ode) &&
        !scCgSameGroup(u, show_ode)) {
      sAppend(&sbOut, "  if (_scAll) {\n");
      for (int g = u; g == u || scCgSameGroup(g, show_ode); ++g) {
        scCgAssignOuts(g, " = _sc[%d];\n");
      }
      sAppend(&sbOut, "  } else {\n");
    }
    if (scInfo.uStart[u] == i && scCgWrapUnit(u, show_ode)) {
      sAppend(&sbOut, "  if (_sc != NULL && _sc[%d] != 0.0) {\n",
              2 * _scNKey + _scK[u]);
      scCgAssignOuts(u, " = _sc[%d];\n");
      sAppend(&sbOut, "  } else {\n");
    }
  }
}

static inline void scCgLine(int i, int show_ode) {
  scCgLineClose(i, show_ode);
  scCgLineOpen(i, show_ode);
}

// Open a static int table of _rxSubjConst(); the caller writes the entries and closes it.
static inline void scCgTabOpen(const char *name) {
  sAppend(&sbOut, "  static const int %s[] = {", name);
}

// The tables of _rxSubjConst(): each key's _PP index (_kPar), each candidate
// unit's number of keys (_uN) and the units' keys one after another (_uKey).
static inline void scCgWriteTabs(void) {
  scCgTabOpen("_kPar");
  for (int j = 0; j < _scNKey; ++j) sAppend(&sbOut, "%d,", _scKeyPar[j]);
  sAppend(&sbOut, "0};\n");
  scCgTabOpen("_uN");
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_scK[u] >= 0) sAppend(&sbOut, "%d,", scInfo.uLeafN[u]);
  }
  for (int h = 0; h < scHoist.n; ++h) sAppend(&sbOut, "%d,", scHoist.it[h].leafN);
  sAppend(&sbOut, "0};\n");
  scCgTabOpen("_uKey");
  for (int u = 0; u < scInfo.nUnit; ++u) {
    if (_scK[u] < 0) continue;
    for (int j = 0; j < scInfo.uLeafN[u]; ++j) {
      sAppend(&sbOut, "%d,", _scKeyOf[scInfo.leafPar[scInfo.uLeaf0[u] + j]]);
    }
  }
  for (int h = 0; h < scHoist.n; ++h) {
    for (int j = 0; j < scHoist.it[h].leafN; ++j) {
      sAppend(&sbOut, "%d,", _scKeyOf[scInfo.leafPar[scHoist.it[h].leaf0 + j]]);
    }
  }
  sAppend(&sbOut, "0};\n");
}

// The keys' kinds and values and, per candidate unit, its ok flag and whether
// this call refills it (_rf).  Loops over tables: written out per unit, the
// tests were most of the C compile of a model with many units.
//
// Each leaf parameter's kind for this solve (rx->subjConstParKind): a
// step-interpolated time-varying covariate (locf, nocb, midpoint) is a key
// compared per call; one that changes at every call (smooth covariate,
// residual variable) makes the units that read it per-call ones.  With
// rxode2.subjConstCovKey = FALSE a step covariate counts as per call too.
static inline void scCgWriteMarks(void) {
  scCgWriteTabs();
  sAppend(&sbOut, "  int _nKey = 0, _all = 1;\n"
          "  char _rfB[%d];\n"
          "  const int *_pk = _solveData->subjConstParKind;\n"
          "  for (int _j = 0; _j < %d; ++_j) {\n"
          "    if (_ch == NULL) {\n"
          "      int _kind = (_pk == NULL) ? 2 : _pk[_kPar[_j]];\n%s"
          "      _sc[%d + _j] = (_kind == 1) ? 1.0 : (_kind == 2) ? -1.0 : 0.0;\n"
          "      if (_kind == 1) _nKey++;\n    }\n"
          "    // the key values: all of them on a full fill, the changed ones otherwise\n"
          "    if (_ch == NULL || _ch[_j]) _sc[_j] = _PP[_kPar[_j]];\n  }\n",
          _scNCand, _scNKey,
          scCovKeyEnabled() ? "" : "      if (_kind == 1) _kind = 2;\n", _scNKey);
  sAppend(&sbOut, "  for (int _u = 0, _d = 0; _u < %d; ++_u) {\n"
          "    int _ok = 1, _new = (_ch == NULL);\n"
          "    for (int _e = _d + _uN[_u]; _d < _e; ++_d) {\n"
          "      _ok &= (_sc[%d + _uKey[_d]] >= 0.0);\n"
          "      if (_ch != NULL) _new |= _ch[_uKey[_d]];\n    }\n"
          "    _sc[%d + _u] = _ok ? 1.0 : 0.0;\n"
          "    if (_u < %d) _all &= _ok;\n"
          "    _rfB[_u] = (char)(_ok && _new);\n  }\n",
          _scNCand, _scNKey, 2 * _scNKey, _scNUnit);
}

// The parts first used by unit u, after every unit before it.
static inline void scCgFillParts(int u, int *h) {
  for (; *h < scHoist.n && scHoist.it[*h].unit == u; ++*h) {
    sAppend(&sbOut, "  if (_rf[%d]) {\n    _sc[%d] = ", _scNUnit + *h, _scHVal + *h);
    scCgPartText(&sbOut, *h);
    sAppend(&sbOut, "%s", ";\n  }\n");
  }
}

// _rxSubjConst(): fill the subject's slice.
static inline void scCgWriteFn(void) {
  if (!_scOn) return;
  _ckFnAt = sbOut.o;
  _ckBodyAt = _ckEnd = -1;
  sAppend(&sbOut, "// subject-level model lines (#1726)\n"
          "static void _rxSubjConst(int _cSub, double *_sc, int *_si, const char *_ch) {\n"
          "  int _itwhile = 0;\n  (void)_itwhile;\n  double t = 0.0;\n  (void)t;\n"
          "  rx_solving_options_ind *_ind = &(_solveData->subjects[_cSub]);\n");
  _cgUse = scCgUseFill();
  prnt_vars(print_double, 0, "", "\n", ode_subjConst);
  if (maxSumProdN > 0 || SumProdLD > 0) {
    int mx = maxSumProdN;
    if (SumProdLD > mx) mx = SumProdLD;
    sAppend(&sbOut, "  double _p[%d], _input[%d];\n  double _pld[%d];\n", mx, mx, mx);
    sAppend(&sbOut, "  for (int ddd=%d; ddd--;){_p[ddd]=_input[ddd]=_pld[ddd]=0.0;}\n", mx);
    sAppend(&sbOut, "  (void)_p;\n  (void)_input;\n  (void)_pld;\n");
  }
  if (maxUdf > 0) {
    sAppend(&sbOut, "  double __udf[%d];\n  (void)__udf;\n", maxUdf);
  }
  prnt_vars(print_void, 0, "", "\n", ode_subjConst);
  prnt_vars(print_lastLhsValue, 0, "", "\n", 12);
  prnt_vars(print_populateParameters, 1, "", "\n", ode_subjConst);
  _cgUse = NULL;
  scCgWriteMarks();
  // only the per-unit blocks may be cut into parts (ckApply): the marks are short loops over tables
  sAppend(&sbOut, "  char *_rf = _rfB;\n");
  _ckBodyAt = sbOut.o;
  int part = 0;
  for (int u = 0; u < scInfo.nUnit; ++u) {
    scCgFillParts(u, &part);
    if (_scK[u] < 0) continue;
    int ok = 2 * _scNKey + _scK[u];
    sAppend(&sbOut, "  if (_sc[%d] != 0.0) {\n    if (_rf[%d]) {\n", ok, _scK[u]);
    for (int l = scInfo.uStart[u]; l <= scInfo.uEnd[u]; ++l) {
      sAppend(&sbOut, "  %s", sbPm.line[l]);
    }
    for (int k = 0; k < scInfo.uOutN[u]; ++k) {
      sAppend(&sbOut, "    _sc[%d] = ", _scVal[u] + k);
      doDot(&sbOut, tb.ss.line[scInfo.outSym[scInfo.uOut0[u] + k]]);
      sAppend(&sbOut, ";\n");
    }
    // unchanged: its values, for the units after it that are refilled
    sAppend(&sbOut, "    } else {\n");
    scCgAssignOuts(u, " = _sc[%d];\n");
    sAppend(&sbOut, "    }\n  }\n");
  }
  _ckEnd = sbOut.o;
  sAppend(&sbOut, "  if (_ch != NULL) return;\n"
          "  _si[3] = _ind->subjConstEpoch;\n"
          "  _si[2] = _all;\n  _si[1] = _nKey;\n  _si[0] = _cSub + 1;\n}\n");
  ckApply("subj", 0);
}

#endif // __CODEGENSUBJCONST_H__
