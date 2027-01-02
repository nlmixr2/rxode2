#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <sys/stat.h>
#include <fcntl.h>
#include <stdio.h>
#include <string.h>
#include <stdint.h>   /* dj: import intptr_t */
//#include "ode.h"
#include "../inst/include/rxode2.h"
#include "rxSbufFormat.h"
#include "getOption.h"
#include "parseLinCmt.h"
#include "tran.h"
#include "../inst/include/rxMemAlloc.h"
#include "../inst/include/needSortDefines.h"
#include "genModelVars.h"
#include "print_node.h"
#include <errno.h>
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rmath.h>
#define _(String) (String)

// change the name of the iniDparser pointer
#define iniDparserPtr _rxode2_iniDparserPtr

#include <dparserPtr.h>

dparserPtrIni

/* dparser before 1.3.2 shared one static vector across dparse() calls, so
   parsing on several threads at once crashed (#1427).  Set at load. */
int rxDparserParallel = 0;

/* set the flag from a non-NA logical; returns the previous value */
SEXP _rxode2_rxDparserParallel(SEXP set) {
  int old = rxDparserParallel;
  if (TYPEOF(set) == LGLSXP && Rf_xlength(set) == 1 && LOGICAL(set)[0] != NA_LOGICAL) {
    rxDparserParallel = LOGICAL(set)[0];
  }
  return Rf_ScalarLogical(old);
}


#include "tran.g.d_parser.h"

#define MXSYM 50000
#define MXDER 5000
#define MXLEN 12000
/* #define SBUF_MXBUF 5 */
#define MXLINE 100
/* #define MXLINE 5 */

#include <string.h>
#include <stdlib.h>
#include <stddef.h>

#if (__STDC_VERSION__ >= 199901L)
#include <stdint.h>
#endif

void RSprintf(const char *format, ...);

// from mkdparse_tree.h
typedef void (print_node_fn_t)(int depth, char *token_name, char *token_value, void *client_data);

int syntaxErrorExtra = 0;
int isEsc=0;
int fullPrint = 0;
const char *lastStr;
int lastStrLoc=0;

SEXP _goodFuns;
static int _gfCap = 0;
static char **_gfKey = NULL;

static inline unsigned int gfHash(const char *s) {
  unsigned int h = 2166136261u;
  for (; *s; s++) h = (h ^ (unsigned char)(*s)) * 16777619u;
  return h;
}

// hash set of _goodFuns, rebuilt (own copies) right after each assignment
void rxGoodFunsBuild(void) {
  int n = Rf_length(_goodFuns), cap = 64;
  while (cap <= 2 * n) cap *= 2;
  if (_gfKey != NULL) {
    for (int j = 0; j < _gfCap; j++) if (_gfKey[j] != NULL) R_Free(_gfKey[j]);
    R_Free(_gfKey);
  }
  _gfKey = rxMemTag(fixed, R_Calloc(cap, char *));
  _gfCap = cap;
  for (int j = 0; j < n; j++) {
    const char *k = CHAR(STRING_ELT(_goodFuns, j));
    unsigned int m = (unsigned int)cap - 1u, i = gfHash(k) & m;
    while (_gfKey[i] != NULL && strcmp(_gfKey[i], k)) i = (i + 1u) & m;
    if (_gfKey[i] == NULL) {
      size_t l = strlen(k);
      _gfKey[i] = rxMemTag(fixed, R_Calloc(l + 1, char));
      memcpy(_gfKey[i], k, l + 1);
    }
  }
}

// is s one of _goodFuns?  (instead of a scan per printed node)
int rxGoodFun(const char *s) {
  if (_gfKey == NULL) return 0;
  unsigned int m = (unsigned int)_gfCap - 1u, i = gfHash(s) & m;
  while (_gfKey[i] != NULL) {
    if (!strcmp(_gfKey[i], s)) return 1;
    i = (i + 1u) & m;
  }
  return 0;
}

// rxImpureFun() names (and their C spellings) for the subject-level tags
SEXP _rxScImpure = NULL;
// rc_dup_str() copies: each its own allocation, so a copy held while more are
// made stays valid (a vLines buffer moves when it grows, which left an
// earlier copy dangling)
static char **_dupStr = NULL;
static int _dupStrN = 0, _dupStrCap = 0;
static void dupStrFree(void) {
  for (int i = 0; i < _dupStrN; i++) R_Free(_dupStr[i]);
  R_Free(_dupStr);
  _dupStr = NULL;
  _dupStrN = _dupStrCap = 0;
}

int rx_syntax_error = 0, rx_suppress_syntax_info=0;

extern D_ParserTables parser_tables_rxode2parse;

unsigned int found_jac = 0, nmtime=0;
int rx_syntax_allow_ini = 1,
  maxSumProdN = 0, SumProdLD = 0, good_jac=1, jac_sens=0, jac_sensRow=0, extraCmt=0,
  maxUdf=0;

sbuf s_inits;

symtab tb;

static inline void addSymbolStr(char *value) {
  if (strcmp("CMT", value) && !rxstrcmpi("CMT", value)) {
    addSymbolStr("CMT");
    return;
  }
  addLine(&(tb.ss),"%s",value);
  if (tb.depotN == -1 && !strcmp("depot", value)) {
    tb.depotN = NV-1;
  } else if (tb.centralN && !strcmp("central", value)){
    tb.centralN = NV-1;
  }
}


sbuf sb, sbDt; /* buffer w/ current parsed & translated line */
sbuf sbt, sbt2;

sbuf firstErr;


int firstErrD=0;

vLines sbPm, sbPmDt, sbNrmL;
vLines sbNrmL2;
vLines sbDoseArgVar, sbDoseArgCtx;
sbuf sbNrm;
sbuf sbExtra;
vLines depotLines, centralLines;

// Owned copies: codegen reads md5/me_code in a later .Call, after the argument
// CHARSXPs they came from may have been collected (#1421).
const char *model_prefix = NULL;
const char *me_code = NULL;
const char *md5 = NULL;
int badMd5 = 0;

static void setOwnedStr(const char **dst, const char *src) {
  size_t n = strlen(src) + 1;
  char *cp = (char*)malloc(n);
  if (cp == NULL) (Rf_error)("out of memory copying parser string");
  memcpy(cp, src, n);
  if (*dst != NULL) free((void*)(*dst));
  *dst = cp;
}

static void freeOwnedStr(const char **dst) {
  if (*dst != NULL) free((void*)(*dst));
  *dst = NULL;
}
int foundF=0,foundLag=0, foundRate=0, foundDur=0, foundPast=0, foundF0=0, needSort=0;

sbuf sbOut;

int lastSyntaxErrorLine=0;
void updateSyntaxCol(void);

#include "parseVars.h"
#include "parseSubjConst.h"

char *gBuf;
int gBufFree=0;
int gBufLast = 0;
// set once a model line has been echoed, so gBufLast ends that line
int gBufLastPrinted = 0;
D_Parser *curP=NULL;
D_ParseNode *_pn = 0;

void freeP(void){
  if (_pn){
    free_D_ParseTreeBelow(curP,_pn);
    free_D_ParseNode(curP,_pn);
  }
  _pn=0;
  if (curP != NULL){
    free_D_Parser(curP);
  }
  curP = NULL;
}

int skipDouble=0;

int depotAttr=0, centralAttr=0;

sbuf _gbuf, _mv;

static inline int new_de(const char *s, int fromWhere);
static inline int handleRemainingAssignmentsCalcProps(nodeInfo ni, char *name, int i, D_ParseNode *pn, D_ParseNode *xpn, char *v);
static inline int finalizeLineDdt(nodeInfo ni, char *name);
static inline int finalizeLineParam(nodeInfo ni, char *name);
static inline int finalizeLineInterp(nodeInfo ni, char *name);
static inline int isCmtLhsStatement(nodeInfo ni, char *name, char *v);
//static inline int add_deCmtProp(nodeInfo ni, char *name, char *v, int hasLhs, int fromWhere);
static inline void add_de(nodeInfo ni, char *name, char *v, int hasLhs, int fromWhere);

#include "parseAllowAssign.h"
#include "parseFuns.h"
#include "parseLogical.h"
#include "parseIdentifier.h"
#include "parseIndLin.h"
#include "parseAssignStr.h"
#include "parseLevels.h"
#include "parseStatements.h"
#include "parseDfdy.h"
#include "parseCmtProperties.h"
#include "parseDdt.h"
#include "rxProtect.h"

static inline int parseNodePossiblySkipRecursion(nodeInfo ni, char *name, D_ParseNode *pn, D_ParseNode *xpn,
						 int *i, int nch, int *depth) {
  if (isSkipChild(ni, name, *i))  return 1;

  // Inductive linearization matrices
  handleIndLinMat0(ni, name);
  handleIndLinMatf(ni, name);
  // Determine if this is a function and change depth flag if needed
  setFunctionFlag(ni, name, *i, depth);
  if (handleIfElse(ni, name, *i) ||
      // simeta()/simeps()
      handleSimFunctions(ni, name, i, nch, pn) ||
      handleObsStatement(ni, name, i, nch, pn) ||
      handleSplitBolusStatement(ni, name, i, nch, pn) ||
      handleSplitInfusionStatement(ni, name, i, nch, pn) ||
      handleSplitInfusionBolusStatement(ni, name, i, nch, pn) ||
      handleSplitBolusInfusionStatement(ni, name, i, nch, pn) ||
      handleTransitDoseStatement(ni, name, i, nch, pn) ||
      handleInfusionIntoStatement(ni, name, i, nch, pn) ||
      // evid_() dose-push
      handleEvidStatement(ni, name, i, nch, pn) ||
      handleBolusStatement(ni, name, i, nch, pn) ||
      handleInfuseStatement(ni, name, i, nch, pn) ||
      handleInfuseDurStatement(ni, name, i, nch, pn) ||
      handleReplaceStatement(ni, name, i, nch, pn) ||
      handleResetStatement(ni, name, i, nch, pn) ||
      handleMatExpStatement(ni, name, i, nch, pn) ||
      handleMultiplyStatement(ni, name, i, nch, pn) ||
      handlePhantomStatement(ni, name, i, nch, pn) ||
      handleStringEqualityStatements(ni, name, *i, xpn) ||
      handleDvidStatement(ni, name, xpn, pn) ||
      handleStartInterpStatement(ni, name, i, xpn, pn) ||
      handleFunctions(ni, name, i, depth, nch, xpn, pn) ||
      handleTheta(ni, name, xpn) ||
      handleEta(ni, name, xpn)) return 1;
  return 0;
}

static inline int parseNodeAfterRecursion(nodeInfo ni, char *name, D_ParseNode *pn, D_ParseNode *xpn,
					  int *i, int nch, int *depth, int *safe_zero,
					  int *ii, int *found, int *isWhile) {
  handleSafeZero(ni, name, *i, safe_zero, xpn);  // protect against divide by zeros
  if (handlePrintf(ni, name, *i, xpn) ||
      handleJac(ni, name, *i, xpn, ii, found) ||
      handleLogicalExpr(ni, name, *i, pn, xpn, isWhile) ||
      handleCmtProperty(ni, name, *i, pn, xpn) ||
      handleDdtAssign(ni, name, *i, pn, xpn) ||
      handleDdtRhs(ni, name, xpn) ||
      handleStrAssign(ni, name, *i, pn, xpn) ||
      handleLevelsStr(ni, name, *i, pn, xpn) ||
      handleLevelsStr1(ni, name, *i, pn, xpn)) return 1;
  if (*i==0 && nodeHas(power_expression)) {
    aAppendN(",", 1);
    sAppendN(&sbt, "^", 1);
  } else if (*i==0 && nodeHas(mod_expression)) {
    aAppendN(",", 1);
    sAppendN(&sbt, "%%", 2);
  }
  handleRemainingAssignments(ni, name, *i, pn, xpn);
  return 0;
}

// Precedence-chain nonterminals (logical_or_expression ... primary_expression and
// their subrules) that no handler reacts to: walking one only resets tb.fn before
// each child (setFunctionFlag) and visits its children, so do just that.
static D_Symbol *_chainSym = NULL;
static signed char *_chainIs = NULL;
static unsigned int _chainN = 0;

static inline int isChainName(const char *name) {
  static const char *base[] = {"logical_or_expression", "logical_and_expression",
    "equality_expression", "relational_expression", "additive_expression",
    "multiplicative_expression", "unary_expression", "exponent_expression",
    "primary_expression"};
  if (!strcmp(name, "equality_expression0")) return 1;
  for (int k = 0; k < (int)(sizeof(base)/sizeof(base[0])); k++) {
    size_t n = strlen(base[k]);
    if (!strncmp(name, base[k], n) && (name[n] == 0 || (name[n] == '_' && name[n + 1] == '_'))) return 1;
  }
  return 0;
}

static inline int isChainSym(D_ParserTables pt, int sym) {
  if (_chainSym != pt.symbols || _chainN != pt.nsymbols) {
    if (_chainIs != NULL) R_Free(_chainIs);
    _chainIs = rxMemTag(fixed, R_Calloc(pt.nsymbols, signed char));
    for (unsigned int k = 0; k < pt.nsymbols; k++) _chainIs[k] = -1;
    _chainSym = pt.symbols;
    _chainN = pt.nsymbols;
  }
  if (sym < 0 || (unsigned int)sym >= _chainN) return 0;
  if (_chainIs[sym] < 0) {
    _chainIs[sym] = (pt.symbols[sym].kind != D_SYMBOL_STRING &&
                     pt.symbols[sym].kind != D_SYMBOL_REGEX &&
                     pt.symbols[sym].kind != D_SYMBOL_TOKEN &&
                     isChainName(pt.symbols[sym].name)) ? 1 : 0;
  }
  return _chainIs[sym];
}

void wprint_parsetree(D_ParserTables pt, D_ParseNode *pn, int depth, print_node_fn_t fn, void *client_data) {
  if (isChainSym(pt, pn->symbol)) {
    int nch0 = d_get_number_of_children(pn);
    for (int k = 0; k < nch0; k++) {
      tb.fn = 0;
      wprint_parsetree(pt, d_get_child(pn, k), depth, fn, client_data);
    }
    return;
  }
  char *name = (char*)pt.symbols[pn->symbol].name;
  nodeInfo ni;
  niReset(&ni);
  int nch = d_get_number_of_children(pn), i, ii, found, safe_zero = 0;
  char *value = (char*)rc_dup_str(pn->start_loc.s, pn->end);
  // Add symbol, check/flag if recursive
  handleIdentifier(ni, name, value);
  // Add (double) in front of function arguments
  handleFunctionArguments(name, depth);
  // print/change identifier/operator and change operator information (if needed)
  handleOperatorsOrPrintingIdentifiers(depth, fn, client_data, ni, name, value);
  if (handleLevelStr(ni, name, value)) return;
  if (nch != 0) {
    int isWhile=0;
    // param()/params() and the interpolation statements (locf()/linear()/
    // nocb()/midpoint()) build their normalized text by appending to sbt and
    // read it back in finalizeLineParam()/finalizeLineInterp().  Unlike an
    // assignment, neither resets sbt when the statement starts, so following an
    // assignment they spliced that line's text into their own -- e.g.
    // "y=z*a;param(a,c);" normalized to "paramy=z*a(a,c);", which no longer
    // parses (nlmixr2/rxode2#1279).
    if (nodeHas(param_statement) || nodeHas(interp_statement)) {
      sClear(&sb); sClear(&sbDt); sClear(&sbt);
    }
    if (nodeHas(power_expression)) {
      aAppendN("Rx_pow(", 7);
    } else if (nodeHas(mod_expression)) {
      aAppendN("fmod(", 5);
    }
    for (i = 0; i < nch; i++) {
      D_ParseNode *xpn = d_get_child(pn, i);
      if (parseNodePossiblySkipRecursion(ni, name, pn, xpn, &i, nch, &depth)) continue;
      // close the last (double)( argument cast before the call's own ')'
      if (depth == FN_ARG_WRAP && i == nch - 1 && nodeHas(function)) {
        aAppendN(")", 1);
      }
      // Recursively parse tree
      wprint_parsetree(pt, xpn, depth, fn, client_data);
      parseNodeAfterRecursion(ni, name, pn, xpn, &i, nch, &depth, &safe_zero,
			      &ii, &found, &isWhile);
    }
    finalizeLine(ni, name, pn, isWhile, i);
  }
}

void err_msg(int chk, const char *msg, int code)
{
  if(!chk) {
    parseFree(0);
    _rxode2parse_unprotect();
    Rf_errorcall(R_NilValue, "%s",msg);
  }
}

sbuf _bufw, _bufw2;

void parseFreeLast(void) {
  if (gBufFree) R_Free(gBuf);
  sFree(&sbOut);
  freeP();
  sFree(&_bufw);
  sFree(&_bufw2);
  freeOwnedStr(&model_prefix);
  freeOwnedStr(&me_code);
  freeOwnedStr(&md5);
}

sbuf sbErr1;
sbuf sbErr2;

void parseFree(int last) {
  sFree(&sb);
  sFree(&sbDt);
  sFree(&sbt);
  sFree(&sbt2);
  sFree(&sbNrm);
  sFree(&sbExtra);
  sFree(&s_inits);
  sFree(&_bufw);
  sFree(&_bufw2);
  sFree(&firstErr);
  sFree(&_gbuf);
  sFree(&_mv);
  sFree(&sbErr1);
  sFree(&sbErr2);
  lineFree(&sbPm);
  lineFree(&sbPmDt);
  lineFree(&sbNrmL);
  lineFree(&sbNrmL2);
  lineFree(&sbDoseArgVar);
  lineFree(&sbDoseArgCtx);
  lineFree(&(tb.ss));
  symHashReset();
  dfdyHashReset();
  lineFree(&(tb.de));
  lineFree(&(tb.str));
  lineFree(&(tb.strVal));
  lineFree(&(tb.strCmp));
  lineFree(&(tb.strCmpVal));
  lineFree(&depotLines);
  lineFree(&centralLines);
  dupStrFree();
  linCmtGenFree(&_linCmtGenStruct);
  R_Free(tb.lh);
  // tb.lho is R_Calloc'd beside tb.lh in reset(); freeing one and not the other
  // leaked MXSYM*sizeof(int) on every model parse (~200 KB, invisible to gc()).
  R_Free(tb.lho);
  R_Free(tb.interp);
  R_Free(tb.lag);
  R_Free(tb.alag);
  R_Free(tb.splitBolus);
  R_Free(tb.splitInfusion);
  R_Free(tb.splitInfusionBolus);
  R_Free(tb.splitBolusInfusion);
  R_Free(tb.transitDose);
  R_Free(tb.infusionInto);
  R_Free(tb.infIntoAll);
  R_Free(tb.ini);
  R_Free(tb.mtime);
  R_Free(tb.iniv);
  R_Free(tb.ini0);
  R_Free(tb.di);
  R_Free(tb.didx);
  R_Free(tb.dprop);
  R_Free(tb.stmtT);
  R_Free(tb.stmtK);
  R_Free(tb.stmtC);
  R_Free(tb.stmtR0);
  R_Free(tb.stmtRn);
  R_Free(tb.stmtRef);
  R_Free(tb.lnTime);
  R_Free(tb.lnR0);
  R_Free(tb.lnRn);
  R_Free(tb.lnLhs);
  R_Free(tb.lnRef);
  R_Free(tb.spC);
  R_Free(tb.spElse);
  R_Free(tb.spE);
  R_Free(tb.spW);
  R_Free(tb.spStack);
  R_Free(tb.si);
  R_Free(tb.sin);
  R_Free(tb.strValI);
  R_Free(tb.strValII);
  R_Free(tb.strCmpN);
  R_Free(tb.strCmpValI);
  R_Free(tb.idi);
  R_Free(tb.if0);
  R_Free(tb.isi);
  R_Free(tb.idu);
  R_Free(tb.dvid);
  R_Free(tb.df);
  R_Free(tb.dy);
  R_Free(tb.sdfdy);
  freeP();
  if (last){
    parseFreeLast();
  }
}

SEXP _rxode2_parseFreeSexp(SEXP last) {
  parseFree(INTEGER(last)[0]);
  return R_NilValue;
}

char *alagLinCmtLine = NULL;
char *fLinCmtLine = NULL;
char *durLinCmtLine = NULL;
char *rateLinCmtLine = NULL;

char *alag1LinCmtLine = NULL;
char *f1LinCmtLine = NULL;
char *rate1LinCmtLine = NULL;
char *dur1LinCmtLine = NULL;

SEXP _rxode2_resetUdf(void);

void reset(void) {
  // Reset sb/sbt string buffers
  parseFree(0);
  sIniTo(&_bufw, 1024);
  sIniTo(&_bufw2, 2100);
  sIniTo(&sb, MXSYM);
  sIniTo(&sbDt, MXDER);
  sIniTo(&sbt, SBUF_MXBUF);
  sIniTo(&sbt2, SBUF_MXBUF);
  sIniTo(&sbNrm, SBUF_MXBUF);
  sIniTo(&sbExtra,SBUF_MXBUF);
  sIniTo(&_gbuf, 1024);
  sIniTo(&sbErr1, SBUF_MXBUF);
  sIniTo(&sbErr2, SBUF_MXBUF);
  sIni(&_mv);
  sClear(&_mv);
  sIniTo(&firstErr, SBUF_MXBUF);
  firstErrD=0;

  sIniTo(&s_inits, MXSYM);

  lineIni(&sbPm);
  lineIni(&sbPmDt);
  lineIni(&sbNrmL);
  lineIni(&sbDoseArgVar);
  lineIni(&sbDoseArgCtx);
  lineIni(&depotLines);
  lineIni(&centralLines);
  dupStrFree();

  lineIni(&(tb.ss));
  symHashReset();
  dfdyHashReset();
  lineIni(&(tb.de));
  lineIni(&(tb.str));

  tb.lh		= R_Calloc(MXSYM, int);
  tb.lho    = R_Calloc(MXSYM, int);
  tb.interp	= R_Calloc(MXSYM, int);
  tb.interpC= 0;
  tb.lhi    = 1;
  tb.ini	= R_Calloc(MXSYM, int);
  tb.mtime	= R_Calloc(MXSYM, int);
  tb.iniv	= R_Calloc(MXSYM, double);
  tb.ini0	= R_Calloc(MXSYM, int);
  tb.di		= R_Calloc(MXDER, int);
  tb.didx   = R_Calloc(MXDER, int);
  tb.dprop  = R_Calloc(MXDER, int);
  tb.stmtT   = R_Calloc(MXSYM, int);
  tb.stmtK   = R_Calloc(MXSYM, int);
  tb.stmtC   = R_Calloc(MXSYM, int);
  tb.stmtR0  = R_Calloc(MXSYM, int);
  tb.stmtRn  = R_Calloc(MXSYM, int);
  tb.stmtRef = R_Calloc(MXSYM, int);
  tb.lnTime  = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.lnR0    = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.lnRn    = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.lnLhs   = rxMemTag(fixed, R_Calloc(MXSYM, int));
  for (int _i = 0; _i < MXSYM; ++_i) tb.lnLhs[_i] = -1;
  tb.lnRef   = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.spC     = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.spElse  = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.spE     = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.spW     = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.spStack = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.didxn  = 1;
  tb.si     = R_Calloc(MXDER, int);
  tb.sin    = R_Calloc(MXDER, int);
  tb.idi	= R_Calloc(MXDER, int);
  tb.if0	= rxMemTag(fixed, R_Calloc(MXDER, int));
  tb.strValI= R_Calloc(MXDER, int);
  tb.strValII= R_Calloc(MXDER, int);
  tb.strCmpN= R_Calloc(MXDER, int);
  tb.strCmpValI= R_Calloc(MXDER, int);
  tb.isi    = R_Calloc(MXDER, int);
  tb.idu	= R_Calloc(MXDER, int);
  tb.lag	= R_Calloc(MXSYM, int);
  tb.alag   = R_Calloc(MXSYM, int);
  tb.alagn  = 0;
  tb.splitBolus = R_Calloc(MXSYM, int);
  tb.splitBolusN = 0;
  tb.splitInfusion = R_Calloc(MXSYM, int);
  tb.splitInfusionN = 0;
  tb.splitInfusionBolus = R_Calloc(MXSYM, int);
  tb.splitInfusionBolusN = 0;
  tb.splitBolusInfusion = R_Calloc(MXSYM, int);
  tb.splitBolusInfusionN = 0;
  tb.transitDose = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.transitDoseN = 0;
  tb.infusionInto = rxMemTag(fixed, R_Calloc(MXSYM, int));
  tb.infusionIntoN = 0;
  tb.infIntoAll = NULL;
  tb.infIntoAllN = 0;
  tb.dvid	= R_Calloc(MXDER, int);
  tb.thread     = 1; // Thread safe flag
  tb.gpu        = 1; // GPU safe flag
  tb.dvidn      = 0;
  tb.ix		= 0;
  tb.id         = 0;
  tb.fn		= 0;
  tb.ixL        = -1;
  tb.didEq      = 0;
  tb.NEnd       = -1;
  tb.pos_de	= 0;
  tb.ini_i	= 0;
  tb.statei	= 0;
  tb.nExtra     = 0;
  tb.sensi	= 0;
  tb.li		= 0;
  tb.sli	= 0;
  tb.pi		= 0;
  tb.isPi       = 0;
  tb.isNA       = 0;
  tb.lagTime    = 0;
  tb.linCmt     = 0;
  tb.linCmtCmt  = 0;
  tb.linCmtN    = -100;
  tb.linCmtFlg  = 0;
  tb.df		= R_Calloc(MXDER, int);
  tb.dy		= R_Calloc(MXDER, int);
  tb.sdfdy	= R_Calloc(MXDER, int);
  tb.cdf	= 0;
  tb.ndfdy	= 0;
  tb.maxtheta   = 0;
  tb.hasCmt     = 0;
  tb.maxeta     = 0;
  tb.hasDepotCmt = 0;
  tb.hasCentralCmt = 0;
  tb.hasKa      = 0;
  tb.allocNV	= MXSYM;
  tb.allocDfdy	= MXDER;
  tb.allocD	= MXDER;
  tb.allocS = MXDER;
  tb.allocSV = MXDER;
  tb.allocSC = MXDER;
  tb.allocSCV = MXDER;
  tb.matn	= 0;
  tb.matnf	= 0;
  tb.ncmt	= 0;
  tb.ndiff  = 0;
  tb.linCmtBraw = 0;
  tb.linCmtCarryN = 0;
  tb.linB	= 0;
  tb.curPropN	= 0;
  tb.depotN	= -1;
  tb.centralN	= -1;
  tb.nwhile     = 0;
  tb.lvlStr     = 0;
  tb.dummyLhs   = 0;
  tb.nInd       = 0;
  tb.simflg     = 0;
  tb.rng        = 0;
  tb.nLlik      = 0;
  tb.nInvCdf    = 0;
  tb.hasMix     = 0;
  tb.mixSel     = 0;
  tb.evid_      = 0;
  tb.isMexp     = 0;
  tb.hasDdt     = 0;
  tb.curDdt     = 0;
  tb.hasIndLinProp = 0;
  tb.stmtN      = 0;
  tb.stmtAlloc  = MXSYM;
  tb.stmtRefN   = 0;
  tb.stmtRefAlloc = MXSYM;
  tb.curStmt    = -1;
  tb.curIndLin  = 0;
  tb.curLhs     = -1;
  tb.nCond      = 0;
  tb.lnAlloc    = MXSYM;
  tb.lnRefN     = 0;
  tb.lnRefAlloc = MXSYM;
  tb.inCond     = 0;
  tb.spN        = 0;
  tb.spAlloc    = MXSYM;
  tb.spStackN   = 0;
  tb.hasDelay   = 0;
  tb.nCross     = 0;
  tb.doseHist   = 0;
  tb.histRec    = 0;
  tb.strCmpCurCov = NULL;
  tb.strCmpCurStr = NULL;
  tb.strCmpCurType = -1;

  // Reset Arrays
  // Reset integers
  NV		= 0;

  // reset globals
  good_jac = 1;
  jac_sens = 0;
  jac_sensRow = 0;
  found_jac = 0;
  rx_syntax_error = 0;
  rx_suppress_syntax_info=0;
  rx_syntax_allow_ini = 1;

  maxSumProdN = 0;
  SumProdLD = 0;
  skipDouble = 0;

  foundDur=0;
  foundF0=0;
  nmtime=0;
  syntaxErrorExtra=0;
  lastSyntaxErrorLine=0;
  foundF=0;
  foundLag=0;
  foundRate=0;
  foundPast=0;
  gBufLast=0;
  gBufLastPrinted=0;
  lastStrLoc=0;
  lastSyntaxErrorLine=0;
  needSort=0;
  nmtime=0;
  syntaxErrorExtra=0;
  extraCmt=0;

  // reset extra lines from linCmt()
  alagLinCmtLine = NULL;
  fLinCmtLine = NULL;
  durLinCmtLine = NULL;
  rateLinCmtLine = NULL;

  alag1LinCmtLine = NULL;
  f1LinCmtLine = NULL;
  rate1LinCmtLine = NULL;
  dur1LinCmtLine = NULL;
  _rxode2_resetUdf();
}

static void rxSyntaxError(struct D_Parser *ap);

// Is `var` the name of one of the model's state variables?
static inline int dfDyIsState(const char *var) {
  int j;
  for (j=0; j<tb.de.n; j++) {                       /* name state vars */
    if (!strcmp(var, tb.ss.line[tb.di[j]])) return 1;
  }
  return 0;
}

// Is `var` a parameter, ie is dfdy entry `i` a df(State)/dy(Parameter)?  Records
// that on tb.sdfdy[i] when it is.
static inline int dfDyIsParameter(int i, const char *var) {
  int j, islhs;
  for (j=0; j<NV; j++) {
    islhs = tb.lh[j];
    // islhs, not tb.lh[i]: i is a df()/dy() pair index, and tb.lh is sized by
    // the symbols, so it read past the end once the pairs outnumbered them.
    if (islhs>1 && islhs != isLhsStateExtra) continue; /* is a state var */
    if ((islhs != 1 || tb.ini[j] == 1) && !strcmp(var, tb.ss.line[j])){
      tb.sdfdy[i] = 1;
      return 1;
    }
  }
  return 0;
}

static inline void assertCorrectDfDy(void) {
  char *num, *den, bufe[2048];
  int i;
  for (i=0; i<tb.ndfdy; i++) {                     /* name state vars */
    // A df()/dy() whose numerator or denominator never resolved to a symbol
    // (e.g. a re-parsed df(state)/dy(THETA[n]) Jacobian where the THETA index
    // was not registered) leaves tb.df[i]/tb.dy[i] negative; indexing
    // tb.ss.line with it reads out of bounds and crashes.  Such an entry
    // cannot be validated, so skip it rather than segfault.
    if (tb.df[i] < 0 || tb.df[i] >= NV || tb.dy[i] < 0 || tb.dy[i] >= NV) {
      continue;
    }
    num=tb.ss.line[tb.df[i]];
    den=tb.ss.line[tb.dy[i]];
    if (!dfDyIsState(num)){
      snprintf(bufe, 2048, NOSTATE,num,den,num);
      trans_syntax_error_report_fn0(bufe);
    }
    // Now the dy(); it may name either a state or a parameter
    if (!dfDyIsState(den) && !dfDyIsParameter(i, den)){
      snprintf(bufe,2048,NOSTATEVAR,den,den,den);
      trans_syntax_error_report_fn0(bufe);
    }
  }
}

// Does a matExp() rate constant (k_<a>_<b>) or indLin() forcing name
// compartment `name`?
static inline int mexpCmtHasRates(const char *name) {
  char cmt1[100], cmt2[100];
  for (int j = 0; j < NV; j++) {
    const char *s = tb.ss.line[j];
    if (parse_micro_constant(s, cmt1, cmt2) &&
        (!strcmp(cmt1, name) || !strcmp(cmt2, name))) {
      return 1;
    }
    if (!strncmp(s, "rx_indLin_", 10) && !strcmp(s + 10, name)) return 1;
  }
  return 0;
}

// Is `name` a string variable (s = "a", s ~ "a" or levels(s) <- ...)?
static inline int mexpIsStrVar(const char *name) {
  for (int j = 0; j < tb.str.n; j++) {
    if (!strcmp(tb.str.line[j], name)) return 1;
  }
  return 0;
}

// Is `name` a variable that the model assigns with a suppressed `~` (lh
// isSuppressedLHS, or 29 once cmt() declared it)?
static inline int mexpIsSuppressedLhs(const char *name) {
  if (new_or_ith(name) || tb.ix < 0) return 0;
  return tb.lh[tb.ix] == isSuppressedLHS || tb.lh[tb.ix] == 29;
}

// Mark which matExp() compartments are states.  A matExp() model has no
// d/dt(), so a compartment that a rate constant or an indLin() forcing moves
// amount through is a state, and the ODE parser's refusals of a d/dt() apply to
// it: a string variable (handleDdtAssign()), or a variable assigned with `=` or
// given a constant value (add_deState()).  A suppressed `~` assignment is
// refused too: later reads of the variable would see the assignment, not the
// state.  (A compartment that only a rate constant declares has already been
// through add_deState(), or, for a suppressed `~` variable, add_deCmtProp().)
// Any other cmt() of a variable the model assigns (cp = central/v; cmt(cp)) is
// an algebraic variable with a compartment number, as in an ODE model, so it
// stays out of the rate matrix.
// A variable assigned with `=`, given a constant, or assigned with a suppressed
// `~` (29: a suppressed `~` assignment followed by cmt(), add_deCmtProp(); no
// named constant exists for it).  isLhsStateExtra is a variable assigned before
// its cmt() (add_deCmtProp()), so it counts whichever of the two comes first.
static inline int mexpAssigned(int ix, int lh) {
  return (tb.ini[ix] == 1 && tb.ini0[ix] == 0) ||
    lh == isLHS || lh == isLHSparam || lh == isLhsStateExtra ||
    lh == isSuppressedLHS || lh == 29;
}

// A compartment a rate constant moves amount through is a state: refuse a
// string variable or an assigned one
static inline void mexpRefuseRateCmt(const char *name, int ix, int lh) {
  if (mexpIsStrVar(name)) {
    updateSyntaxCol();
    sPrint(&_gbuf, "'%s' cannot be a derivative and string variable", name);
    trans_syntax_error_report_fn0(_gbuf.s);
  } else if (mexpAssigned(ix, lh)) {
    updateSyntaxCol();
    sPrint(&_gbuf, _("cannot assign state variable %s; For initial condition assignment use '%s(0) = #'."),
           name, name);
    trans_syntax_error_report_fn0(_gbuf.s);
  }
}

static inline void mexpMarkStates(void) {
  for (int i = 0; i < tb.de.n; i++) {
    const char *name = tb.de.line[i];
    int ix = tb.di[i];
    int lh = tb.lh[ix];
    // only the generated sensitivity compartments (rx__sens_*) are exempt; a
    // user compartment may start with "rx" too (rxn = central/v; cmt(rxn))
    int notRx = strncmp(name, "rx__", 4) != 0;
    if (notRx && mexpCmtHasRates(name)) {
      mexpRefuseRateCmt(name, ix, lh);
    } else if (notRx &&
               (mexpAssigned(ix, lh) || lh == isLHSstr || lh == isSuppressedLHSstr)) {
      continue;
    }
    tb.didx[i] = abs(tb.didx[i]);
    tb.idu[i] = 1;
  }
}

// infusionInto(cmt, target) pair k: both compartments need a d/dt(); a compartment is the
// source of at most one directive and never also a target.  Returns 0 after reporting.
static inline int infusionIntoPairOk(int k, int nPair) {
  int s = tb.infusionInto[2 * k] - 1, d = tb.infusionInto[2 * k + 1] - 1;
  if (tb.idu[s] != 1 || tb.idu[d] != 1) {
    sPrint(&_gbuf, _("'infusionInto(%s, %s)' needs a d/dt() for both compartments"),
           tb.de.line[s], tb.de.line[d]);
    trans_syntax_error_report_fn0(_gbuf.s);
    return 0;
  }
  for (int m = 0; m < nPair; ++m) {
    int s2 = tb.infusionInto[2 * m] - 1, d2 = tb.infusionInto[2 * m + 1] - 1;
    if (m != k && (s2 == s || s2 == d || d2 == s)) {
      sPrint(&_gbuf, _("'%s' is in more than one 'infusionInto()' as a source, or is both a source and a target"),
             s2 == d ? tb.de.line[d] : tb.de.line[s]);
      trans_syntax_error_report_fn0(_gbuf.s);
      return 0;
    }
  }
  return 1;
}

// the de index of rx__sens_<dest><rest>, or -1
static inline int infusionIntoSensDe(const char *dest, const char *rest) {
  size_t nd = strlen(dest);
  for (int q = 0; q < tb.de.n; ++q) {
    const char *nm = tb.de.line[q];
    if (strncmp(nm, "rx__sens_", 9) == 0 && strncmp(nm + 9, dest, nd) == 0 &&
        strcmp(nm + 9 + nd, rest) == 0) return q;
  }
  return -1;
}

// the pair of sensitivity state j (rx__sens_<cmt>_BY_... -> rx__sens_<target>_BY_...) when
// <cmt> is a source; returns 0 after reporting a missing counterpart
static inline int infusionIntoAddSens(int j, int nPair, int *n) {
  int b = sensBaseDe(tb.de.line[j]);
  if (b < 0) return 1;
  for (int k = 0; k < nPair; ++k) {
    if (tb.infIntoAll[2 * k] != b) continue;
    const char *dest = tb.de.line[tb.infIntoAll[2 * k + 1]];
    int found = infusionIntoSensDe(dest, tb.de.line[j] + 9 + strlen(tb.de.line[b]));
    if (found < 0 || tb.idu[j] != 1 || tb.idu[found] != 1) {
      sPrint(&_gbuf, _("'infusionInto()': the sensitivity '%s' has no counterpart for '%s'"),
             tb.de.line[j], dest);
      trans_syntax_error_report_fn0(_gbuf.s);
      return 0;
    }
    tb.infIntoAll[2 * *n] = j;
    tb.infIntoAll[2 * *n + 1] = found;
    (*n)++;
  }
  return 1;
}

// Checks the infusionInto() directives and fills tb.infIntoAll with their de pairs, then the
// pairs of their sensitivity states, which the dydt and the event sweep move the same way.
static inline void assertInfusionInto(void) {
  int nPair = tb.infusionIntoN / 2;
  R_Free(tb.infIntoAll);
  tb.infIntoAllN = 0;
  if (nPair == 0) return;
  if (tb.isMexp) {
    trans_syntax_error_report_fn0(_("'infusionInto()' cannot be used in a matExp() model"));
    return;
  }
  // the GPU kernel has no input-port forwarding
  tb.gpu = 0;
  for (int k = 0; k < nPair; ++k) {
    if (!infusionIntoPairOk(k, nPair)) return;
  }
  tb.infIntoAll = rxMemTag(fixed, R_Calloc(2 * (nPair + tb.de.n), int));
  for (int k = 0; k < 2 * nPair; ++k) tb.infIntoAll[k] = tb.infusionInto[k] - 1;
  int n = nPair;
  for (int j = 0; j < tb.de.n; ++j) {
    if (!infusionIntoAddSens(j, nPair, &n)) return;
  }
  tb.infIntoAllN = n;
}

void trans_internal(const char* parse_file, int isStr){
  freeP();
  curP = new_D_Parser(&parser_tables_rxode2parse, sizeof(D_ParseNode_User));
  curP->save_parse_tree = 1;
  curP->error_recovery = 1;
  curP->initial_scope = NULL;
  curP->syntax_error_fn = rxSyntaxError;
  if (isStr){
    if (gBufFree) R_Free(gBuf);
    // Should be able to use gBuf directly, but I believe it cause
    // problems with R's garbage collection, so duplicate the string.
    gBuf = (char*)(parse_file);
    gBufFree=0;
  } else {
    if (gBufFree) R_Free(gBuf);
    gBuf = rc_sbuf_read(parse_file);
    gBufFree=1;
    err_msg((intptr_t) gBuf, "error: empty buf for FILE_to_parse\n", -2);
  }
  sFree(&sbNrm);
  sFree(&sbExtra);
  sIniTo(&sbNrm, SBUF_MXBUF);
  sIniTo(&sbExtra, SBUF_MXBUF);
  lineIni(&sbPm);
  lineIni(&sbPmDt);
  lineIni(&sbNrmL);
  lineIni(&sbDoseArgVar);
  lineIni(&sbDoseArgCtx);
  // do not free these, they remain until next parse for quick parsing of linCmt() models
  lineIni(&depotLines);
  lineIni(&centralLines);

  /* TODO(long-term): switch to udparse() once dparser-R ships a version that
   * exports that symbol to CRAN.  udparse() accepts an unsigned int for
   * buf_len, eliminating the silent (int)strlen truncation on inputs >= INT_MAX
   * bytes.  Track at https://github.com/nlmixr2/dparser-R */
  _pn= dparse(curP, gBuf, (int)strlen(gBuf));
  if (!_pn || curP->syntax_errors) {
    rx_syntax_error = 1;
  } else {
    wprint_parsetree(parser_tables_rxode2parse, _pn, 0, wprint_node, NULL);
    // Determine Jacobian vs df/dvar
    assertCorrectDfDy();

    if (tb.isMexp && tb.hasDdt) {
      trans_syntax_error_report_fn0("Matrix exponential models cannot be used with any ODEs");
    }
    if (tb.hasIndLinProp && !tb.isMexp) {
      trans_syntax_error_report_fn0("indLin() cannot be used without matExp() defined in the model");
    }
    assertAdaptiveDosingArgsDeclared();
    assertInfusionInto();
    nodeInfo dummyNi;
    niReset(&dummyNi);
    for (int j = 0; j < NV; j++) {
      char cmt1[100];
      char cmt2[100];
      if (parse_micro_constant(tb.ss.line[j], cmt1, cmt2)) {
        if (!strcmp(cmt1, cmt2)) {
          updateSyntaxCol();
          trans_syntax_error_report_fn0("transfer from a compartment to itself (e.g., k_cmt1_cmt1) is not allowed");
        }
        if (tb.isMexp) {
          // A reserved or forbidden name (time, pi, id, evid, ...) has no
          // symbol slot to mark as a state, so add_de() would write outside
          // the symbol tables.
          if (!cmtNameOk(cmt1) || !cmtNameOk(cmt2)) continue;
          // A suppressed `~` variable is declared as cmt() declares an
          // assigned variable (add_deCmtProp(), lh 29), so mexpMarkStates()
          // still sees the assignment and refuses it.
          if (new_de(cmt1, fromCMT)) {
            add_de(dummyNi, "matExp", cmt1, mexpIsSuppressedLhs(cmt1) ? fromCMTprop : 0, fromCMT);
          }
          if (new_de(cmt2, fromCMT)) {
            add_de(dummyNi, "matExp", cmt2, mexpIsSuppressedLhs(cmt2) ? fromCMTprop : 0, fromCMT);
          }
        }
      }
    }
    if (tb.isMexp) {
      for (int i = 0; i < tb.de.n; i++) {
        const char *name = tb.de.line[i];
        if (strncmp(name, "rx", 2) != 0) {
          if (strchr(name, '_') != NULL || strchr(name, '.') != NULL) {
            updateSyntaxCol();
            trans_syntax_error_report_fn0("compartments in matrix exponential models cannot contain '_' or '.' unless they start with 'rx'");
          }
        }
      }
      tb.statei = tb.de.n;
      mexpMarkStates();
      // Has to come after the loop above: that is what registers the
      // compartments, so the state list is not complete until it has run.
      assertNoStateDependentMicro();
    }
  }
}


SEXP _rxode2parse_preserve(SEXP x);
static inline int setupTrans(SEXP parse_file, SEXP prefix, SEXP model_md5, SEXP parseStr,
                             SEXP isEscIn, SEXP inME, SEXP goodFuns, SEXP fullPrintIn) {
  /* claimed for the whole parse, and released by _rxode2parse_unprotect() --
     see the comment on _rxode2parse_preserve() in codegen.c for why this
     cannot be a PROTECT */
  _goodFuns = _rxode2parse_preserve(goodFuns);
  rxGoodFunsBuild();
  {
    rxProtectGuard;
    SEXP ns = rxP(R_FindNamespace(rxP(Rf_mkString("rxode2"))));
    SEXP call = rxP(Rf_lang1(Rf_install(".rxScImpureNames")));
    SEXP res = rxP(Rf_eval(call, ns));
    _rxScImpure = (TYPEOF(res) == STRSXP) ? _rxode2parse_preserve(res) : NULL;
    rxUPAll();
  }
  // Make sure buffers are initialized.
  isEsc=INTEGER(isEscIn)[0];
  fullPrint=INTEGER(fullPrintIn)[0];

  int isStr =INTEGER(parseStr)[0];
  reset();
  rx_suppress_syntax_info = R_get_option("rxode2.suppress.syntax.info",0);
  rx_syntax_allow_ini  = R_get_option("rxode2.syntax.allow.ini",1);
  set_d_use_r_headers(0);
  set_d_rdebug_grammar_level(0);
  set_d_verbose_level(0);

  if (Rf_isString(prefix) && Rf_length(prefix) == 1){
    setOwnedStr(&model_prefix, CHAR(STRING_ELT(prefix,0)));
  } else {
    _rxode2parse_unprotect();
    err_trans("model prefix must be specified");
  }

  if (Rf_isString(inME) && Rf_length(inME) == 1){
    setOwnedStr(&me_code, CHAR(STRING_ELT(inME,0)));
  } else {
    freeP();
    _rxode2parse_unprotect();
    err_trans("extra ME code must be specified");
  }

  if (Rf_isString(model_md5) && Rf_length(model_md5) == 1){
    setOwnedStr(&md5, CHAR(STRING_ELT(model_md5,0)));
    badMd5 = 0;
    if (strlen(md5)!= 32){
      badMd5=1;
    }
  } else {
    setOwnedStr(&md5, "");
    badMd5=1;
  }
  return isStr;
}

static inline void finalizeSyntaxError(void) {
  if (rx_syntax_error){
    if(!rx_suppress_syntax_info){
      if (gBuf[gBufLast] != '\0'){
	// skip the newline ending the last echoed line; when only a post-parse
	// error (no line echoed yet) was reported, start at the first character
	if (gBufLastPrinted) gBufLast++;
	RSprintf("\n:%03d: ", lastSyntaxErrorLine);
	for (; gBuf[gBufLast] != '\0'; gBufLast++){
	  if (gBuf[gBufLast] == '\n'){
	    RSprintf("\n:%03d: ", ++lastSyntaxErrorLine);
	  } else{
	    RSprintf("%c", gBuf[gBufLast]);
	  }
	}
      }
      if (isEsc){
	RSprintf("\n\033[1m================================================================================\033[0m\n");
      }
      else {
	RSprintf("\n================================================================================\n");
      }
    }
    if (firstErrD == 1) {
      firstErrD=0;
      _rxode2parse_unprotect();
      err_trans(firstErr.s);
    } else {
      _rxode2parse_unprotect();
      err_trans("syntax errors (see above)");
    }
  }
}

void _rxode2parse_assignTranslation(SEXP df);
SEXP getRxode2ParseDf(void);

SEXP _rxode2_trans(SEXP parse_file, SEXP prefix, SEXP model_md5, SEXP parseStr,
                   SEXP isEscIn, SEXP inME, SEXP goodFuns, SEXP fullPrintIn){
  rxProtectGuard;
  const char *in = NULL;
  _rxode2parse_assignTranslation(getRxode2ParseDf());
  int isStr = setupTrans(parse_file, prefix, model_md5, parseStr, isEscIn, inME, goodFuns, fullPrintIn);
  in = CHAR(STRING_ELT(parse_file,0));
  trans_internal(in, isStr);
  if (foundLag && !rx_syntax_error && rxAlagReadsState()) {
    needSort |= needSortAlagState;
  }
  if (!rx_syntax_error && tb.de.n > 0) {
    int hist = tb.lagTime;
    for (int i = 0; i < NV && !hist; i++) hist = tb.lag[i] != 0;
    tb.histRec = hist && rxDdtReadsHist();
  }
  if (foundF && !rx_syntax_error && rxFReadsState()) {
    needSort |= needSortFState;
  }
  if ((foundRate || foundDur) && !rx_syntax_error && rxModeledVaries()) {
    needSort |= needSortModeledVary;
  }
  SEXP lst = rxP(generateModelVars());
  if (rx_syntax_error) {
    rxUP(1);
  }
  finalizeSyntaxError();
  rxUP(1);
  _rxode2parse_unprotect();
  return lst;
}

#include "subjConst.h"

// The subject-level classification (#1726) of the model parsed last, for tests.
SEXP _rxode2_rxSubjConstInfo(void) {
  rxProtectGuard;
  if (!sbPm.o) {
    _rxode2parse_unprotect();
    err_trans("model no longer loaded in memory");
  }
  scClassify(1);
  int nu = scInfo.nUnit;
  SEXP lines = rxP(Rf_allocVector(STRSXP, sbPm.n));
  SEXP unit = rxP(Rf_allocVector(INTSXP, sbPm.n));
  for (int i = 0; i < sbPm.n; ++i) {
    SET_STRING_ELT(lines, i, Rf_mkChar(sbPm.line[i]));
    INTEGER(unit)[i] = scInfo.unit[i] + 1;
  }
  SEXP cand = rxP(Rf_allocVector(LGLSXP, nu));
  SEXP out = rxP(Rf_allocVector(VECSXP, nu));
  SEXP leaf = rxP(Rf_allocVector(VECSXP, nu));
  for (int u = 0; u < nu; ++u) {
    LOGICAL(cand)[u] = scInfo.uCand[u];
    SEXP o = rxP(Rf_allocVector(STRSXP, scInfo.uOutN[u]));
    for (int k = 0; k < scInfo.uOutN[u]; ++k) {
      SET_STRING_ELT(o, k, Rf_mkChar(tb.ss.line[scInfo.outSym[scInfo.uOut0[u] + k]]));
    }
    SET_VECTOR_ELT(out, u, o);
    SEXP l = rxP(Rf_allocVector(STRSXP, scInfo.uLeafN[u]));
    for (int k = 0; k < scInfo.uLeafN[u]; ++k) {
      int p = scInfo.leafPar[scInfo.uLeaf0[u] + k];
      for (int v = 0; v < NV; ++v) {
        if (scInfo.parIdx[v] == p) {
          SET_STRING_ELT(l, k, Rf_mkChar(tb.ss.line[v]));
          break;
        }
      }
    }
    SET_VECTOR_ELT(leaf, u, l);
    rxUP(2);
  }
  SEXP ret = rxP(Rf_allocVector(VECSXP, 7));
  SEXP nm = rxP(Rf_allocVector(STRSXP, 7));
  SEXP ltime = rxP(Rf_allocVector(LGLSXP, sbPm.n));
  SEXP ltype = rxP(Rf_allocVector(INTSXP, sbPm.n));
  for (int i = 0; i < sbPm.n; ++i) {
    LOGICAL(ltime)[i] = tb.lnTime[i];
    INTEGER(ltype)[i] = sbPm.lType[i];
  }
  SET_VECTOR_ELT(ret, 5, ltime);
  SET_STRING_ELT(nm, 5, Rf_mkChar("time"));
  SET_VECTOR_ELT(ret, 6, ltype);
  SET_STRING_ELT(nm, 6, Rf_mkChar("type"));
  SET_VECTOR_ELT(ret, 0, lines);
  SET_STRING_ELT(nm, 0, Rf_mkChar("line"));
  SET_VECTOR_ELT(ret, 1, unit);
  SET_STRING_ELT(nm, 1, Rf_mkChar("unit"));
  SET_VECTOR_ELT(ret, 2, cand);
  SET_STRING_ELT(nm, 2, Rf_mkChar("cand"));
  SET_VECTOR_ELT(ret, 3, out);
  SET_STRING_ELT(nm, 3, Rf_mkChar("out"));
  SET_VECTOR_ELT(ret, 4, leaf);
  SET_STRING_ELT(nm, 4, Rf_mkChar("leaf"));
  Rf_setAttrib(ret, R_NamesSymbol, nm);
  scInfoFree();
  rxUPAll();
  return ret;
}

SEXP _rxode2_parseModel(SEXP type){
  rxProtectGuard;
  if (!sbPm.o){
    _rxode2parse_unprotect();
    err_trans("model no longer loaded in memory");
  }
  int iT = INTEGER(type)[0];
  SEXP pm;
  switch (iT){
  case 1:
    pm = rxP(Rf_allocVector(STRSXP, sbPmDt.n));
    for (int i = 0; i < sbPmDt.n; i++){
      SET_STRING_ELT(pm, i, Rf_mkChar(sbPmDt.line[i]));
    }
    break;
  default:
    pm = rxP(Rf_allocVector(STRSXP, sbPm.n));
    for (int i = 0; i < sbPm.n; i++){
      SET_STRING_ELT(pm, i, Rf_mkChar(sbPm.line[i]));
    }
    break;
  }
  rxUP(1);
  return pm;
}

SEXP _rxode2_codeLoaded(void){
  rxProtectGuard;
  SEXP pm = rxP(Rf_allocVector(INTSXP, 1));
  if (!sbPm.o || !sbNrm.o){
    INTEGER(pm)[0]=0;
  } else {
    INTEGER(pm)[0]=1;
  }
  rxUP(1);
  return pm;
}

SEXP _rxode2_isLinCmt(void) {
  rxProtectGuard;
  SEXP ret = rxP(Rf_allocVector(INTSXP, 1));
  INTEGER(ret)[0]=tb.linCmt;
  rxUP(1);
  return ret;
}

// Vectorized R interface to isReservedName(); see .rxIsReservedName()
SEXP _rxode2_rxIsReservedName(SEXP inSEXP) {
  rxProtectGuard;
  if (TYPEOF(inSEXP) != STRSXP) {
    (Rf_error)(_("'x' must be a character vector"));
  }
  int n = Rf_length(inSEXP);
  SEXP ret = rxP(Rf_allocVector(LGLSXP, n));
  for (int i = 0; i < n; ++i) {
    SEXP cur = STRING_ELT(inSEXP, i);
    if (cur == NA_STRING) {
      LOGICAL(ret)[i] = NA_LOGICAL;
    } else {
      LOGICAL(ret)[i] = isReservedName(CHAR(cur)) ? 1 : 0;
    }
  }
  rxUP(1);
  return ret;
}

#include "parseSyntaxErrors.h"

////////////////////////////////////////////////////////////////////////////////
// linCmtParse

// Taken from dparser and changed to use R_Calloc
char * rc_dup_str(const char *s, const char *e) {
  lastStr=s;
  int l;
  if (e) {
    ptrdiff_t diff = e - s;
    if (diff < 0 || diff > (ptrdiff_t)INT_MAX) {
      (Rf_error)(_("string segment too long in rc_dup_str"));
    }
    l = (int)diff;
  } else {
    size_t sLen = strlen(s);
    if (sLen > (size_t)INT_MAX) {
      (Rf_error)(_("string too long in rc_dup_str"));
    }
    l = (int)sLen;
  }
  syntaxErrorExtra=min(l-1, 40);
  if (_dupStrN == _dupStrCap) {
    _dupStrCap = _dupStrCap ? 2 * _dupStrCap : 64;
    _dupStr = rxMemTag(fixed, R_Realloc(_dupStr, _dupStrCap, char *));
  }
  char *c = rxMemTag(fixed, R_Calloc(l + 1, char));
  memcpy(c, s, (size_t)l);
  c[l] = '\0';
  _dupStr[_dupStrN++] = c;
  return c;
}

void transIniNull(void) {
  sNull(&(s_inits));
  lineNull(&(tb.ss));
  symHashReset();
  dfdyHashReset();
  lineNull(&(tb.de));
  lineNull(&(tb.str));
  lineNull(&(tb.strVal));
  lineNull(&(tb.strCmp));
  lineNull(&(tb.strCmpVal));
  sNull(&(sb));
  sNull(&(sbDt));
  sNull(&(sbt));
  sNull(&(sbt2));
  sNull(&(firstErr));
  sNull(&(sbNrm));
  sNull(&(sbExtra));
  sNull(&(sbOut));
  lineNull(&(sbPm));
  lineNull(&(sbPmDt));
  lineNull(&(sbNrmL));
  lineNull(&(sbNrmL2));
  lineNull(&(sbDoseArgVar));
  lineNull(&(sbDoseArgCtx));
  lineNull(&(depotLines));
  lineNull(&(centralLines));
  sNull(&(_gbuf));
  sNull(&(_mv));
  sNull(&(_bufw));
  sNull(&(_bufw2));
  _dupStr = NULL;
  _dupStrN = _dupStrCap = 0;
}

#include "parseLinCmtApplyCmts.h"
