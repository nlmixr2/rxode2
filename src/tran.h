#ifndef __TRAN_H__
#define __TRAN_H__
#include <stdio.h>
#include <ctype.h>
#include <string.h>
#include <errno.h>
extern int needSort;
int rxAlagReadsState(void);
int rxDdtReadsHist(void);
int rxFReadsState(void);
int rxModeledVaries(void);
SEXP rxSolveVars(void);
void updateSyntaxCol(void);
void trans_syntax_error_report_fn(char *err);
void parseFree(int last);
#include "rxPrintfFormat.h"
void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);

// rx__tls_<n>__: internal dose-time sensitivity slot n (C: _rxTlS(n)); returns
// the number of digits, 0 when `s` is not such a name
static inline int rxIsTlSlot(const char *s) {
  if (strncmp(s, "rx__tls_", 8) != 0) return 0;
  int n = 0;
  while (s[8 + n] >= '0' && s[8 + n] <= '9') n++;
  return (n > 0 && !strcmp(s + 8 + n, "__")) ? n : 0;
}

SEXP _rxode2parse_trans(SEXP parse_file, SEXP prefix, SEXP model_md5, SEXP parseStr,
                        SEXP isEscIn, SEXP inME, SEXP goodFuns, SEXP fullPrintIn);

// tb.lag of a variable that only rxCovSlope() reads: it needs the macros of lag(), but reads no other record
#define RX_LAG_SLOPE INT_MAX
typedef struct symtab {
  vLines ss; // Symbol string or symbol lines
  /* char ss[64*MXSYM]; */                     /* symbol string: all vars*/
  vLines de;             /* symbol string: all Des*/
  vLines str; /* symbol string: all assigned string variables*/
  vLines strVal; /* symbol string for rxode2 assigned strings */
  int *strValI; /* which variable is assigned a string */
  int *strValII; /* The number that the string is assigned (what C sees) */
  vLines strCmp; /* symbol string: compared covariates in first-seen order */
  vLines strCmpVal; /* compared strings in first-seen order */
  int *strCmpN; /* number of compared strings per covariate */
  int *strCmpValI; /* which covariate index each compared string belongs to */
  const char *strCmpCurCov; /* current comparison covariate while parsing */
  const char *strCmpCurStr; /* current comparison string while parsing */
  int strCmpCurType; /* current string comparison operator while parsing */
  int lhi; // ith for lhs
  int *lho; /* lhs order */
  int *lh;        /*
lhs symbols?
=0 not LHS
=1 LHS
=9 if a state var;
=10 if suppressed lhs;
=11 suppress parameter printout;
=19 is LHS with stateExtra
=29
=70 LHS + param
*/
  int *interp;  // Interpolation flag:
  // 0, = default via any declaration including param()
  // 1 = linear via linear() or lin()
  // 2 = constant/locf  via constant() or locf()
  // 3 = nocb via nocb()
  // 4 = midpoint via midpoint()
  // 5 = natural cubic spline via spline()
  // 6 = monotone cubic Hermite via pchip()
  int interpC;// = 0; // current interpolation method
  int *ini;        /* initial variable assignment =2 if there are two assignments */
  int *mtime;
  double *iniv;        /* Initial values */
  int *ini0;        /* state initial variable assignment =2 if there are two assignments */
  int *di;        /* ith of state vars */
  int *didx;
  int *dprop;  /* property of state vars */
  int didxn; /* nth of declared states */
  int *si;      /* ith of string vars */
  int *sin;      /* n values in each string var */
  int *idi;       /* should ith state variable be ignored 0/1 */
  int *if0;       /* does inis() assign the ith state (a non-numeric x(0))? */
  int *isi;      /* should ith string variable be ignored 0/1 */
  int *idu;       /* Has the ith state been used in a derivative expression? */
  int *lag;  // Lag number (if present)
  int *alag; // absorption lag compartments seen
  int alagn;
  int *dvid;
  int dvidn;
  int ix;                       /* ith of curr symbol */
  int id;                       /* ith of curr symbol */
  int fn;                     /* curr symbol a fn?*/
  int ixL;// New assignment index
  int didEq;
  int NEnd;
  int pos_de;
  int ini_i; // #ini
  int statei; // # states
  int nExtra;
  int sensi;
  int li; // # lhs
  int sli; // # suppressed lhs
  int pi; // # param
  int isPi; // # pi?
  int isNA; // # pi?
  int lagTime; // lag()/lead()/diff()/first()/last() of time?
  int linCmt; // Unparsed linear compartment
  int linCmtCmt; // Are all non linear-system compartments derived from cmt()
  int linCmtN; // Unparsed linear compartment
  int linCmtFlg;
  // Save Jacobian information
  int *df;
  int *dy;
  int *sdfdy;
  int cdf;
  int ndfdy;
  int maxtheta;
  int hasCmt;
  int maxeta;
  int hasDepotCmt;
  int hasCentralCmt;
  int hasKa;
  int allocS;
  int allocNV;
  int allocDfdy;
  int allocSV;
  int allocSC;
  int allocSCV;
  int allocD;
  int matn;
  int matnf;
  int ncmt;
  int linB;
  int ndiff; // flag of the linCmtB derivatives requested
  int linCmtBraw; // model reads raw linCmtB amount-Jacobian rows (which1 >= 0)
  int linCmtCarryN; // linCmt() carry states: m * the carry pairs the model uses
  // curPropN
  int curPropN;
  int depotN;
  int centralN;
  // linCmt extras
  int nwhile;
  int nInd;
  int simflg;
  int rng;                    /* model may draw random numbers (keeps _setThreadInd() per call) */
  int nInvCdf;                /* root-finding inverse CDF call sites, for the memo */
  int thread;
  int gpu; // 1 when the model can run as device (OpenCL) code
  int lastDdt;
  int nLlik;
  int lvlStr;
  int dummyLhs;
  int hasMix; // Has mixture function
  int mixSel; // Component count declared by rx_mixsel_<k>_<n>_ selectors
  int evid_; // pushing evid_() flag
  int *splitBolus; // source then target de indexes (+1)
  int splitBolusN;
  int *splitInfusion; // source then target de indexes (+1)
  int splitInfusionN;
  int *splitInfusionBolus; // source then target de indexes (+1)
  int splitInfusionBolusN;
  int *splitBolusInfusion; // source then target de indexes (+1)
  int splitBolusInfusionN;
  int *transitDose; // de indexes (+1) of phantom-dose compartments
  int transitDoseN;
  int *infusionInto; // source then target de indexes (+1), one pair per infusionInto()
  int infusionIntoN;
  int *infIntoAll; // 0-based de index pairs: the directives' pairs then their sensitivity-state pairs
  int infIntoAllN; // number of pairs in infIntoAll
  int isMexp;
  int hasDdt;
  int curDdt; // currently parsing the RHS of a d/dt() statement
  int hasIndLinProp;
  // Every assignment and every indLin(state) <- expr forcing, in source order,
  // with the symbols its right-hand side reads.  Replayed in genModelVars to
  // report which states carry a state-dependent forcing (wIndLin).
  int *stmtT; // target: symbol index (stmtK 0) or de index (stmtK 1)
  int *stmtK; // 0 = ordinary assignment, 1 = indLin() forcing
  int *stmtC; // inside an if/while/ifelse block, so it may not run
  int *stmtR0; // first stmtRef index
  int *stmtRn; // number of stmtRef entries
  int stmtN;
  int stmtAlloc;
  int *stmtRef; // symbols read, grouped by statement
  int stmtRefN;
  int stmtRefAlloc;
  int curStmt; // statement being parsed, -1 outside one
  int curIndLin; // 1 + de index while parsing an indLin() RHS, 0 otherwise
  int curLhs; // symbol index being assigned, -1 outside an assignment
  int nCond; // depth of the enclosing if/while/ifelse blocks
  int hasDelay; // Has delay() function (delay differential equation)
  // Per sbPm line (#1726): whether it reads time or anything impure, and the
  // symbols it reads (its right-hand side, or the condition it opens).
  int *lnTime;
  int *lnR0; // first lnRef index
  int *lnRn; // number of lnRef entries
  int *lnLhs; // the symbol the line assigns, -1 when none
  int lnAlloc;
  int *lnRef;
  int lnRefN;
  int lnRefAlloc;
  int inCond; // parsing an if/while/ifelse condition
  // if/while/ifelse blocks as sbPm line spans: condition line, else line (-1
  // without one), closing line and whether it is a while loop
  int *spC;
  int *spElse;
  int *spE;
  int *spW;
  int spN;
  int spAlloc;
  int *spStack; // open blocks, innermost last
  int spStackN;
  int nCross; // crossTime()/crossValue() call sites (threshold crossings)
  int histRec; // d/dt() reads lag()/diff()/lead()/first()/last(), which step at every record
  int doseHist; // reads a dose history that changes with every dose (tad(), tlast(), podo(), dosenum(), transit(), ...)
} symtab;

extern symtab tb;

static inline int parse_micro_constant(const char *name, char *cmt1, char *cmt2) {
  int non_depleting = 0;
  char name_copy[256];
  int len = (int)strlen(name);
  if (len >= 256) return 0;
  strcpy(name_copy, name);

  if (len > 3 && strcmp(name_copy + len - 3, "_nd") == 0) {
    non_depleting = 1;
    name_copy[len - 3] = '\0';
  } else if (len > 3 && strcmp(name_copy + len - 3, ".nd") == 0) {
    non_depleting = 1;
    name_copy[len - 3] = '\0';
  }

  // Check for dot separator: k.cmt1.cmt2 or K.cmt1.cmt2
  if ((name_copy[0] == 'k' || name_copy[0] == 'K') && name_copy[1] == '.') {
    const char *first_dot = name_copy + 1;
    const char *second_dot = strchr(first_dot + 1, '.');
    if (second_dot && second_dot != first_dot + 1 && *(second_dot + 1) != '\0') {
      if (strchr(second_dot + 1, '.') == NULL) {
        int len1 = (int)(second_dot - (first_dot + 1));
        if (len1 < 100) {
          memcpy(cmt1, first_dot + 1, len1);
          cmt1[len1] = '\0';
          int len2 = (int)strlen(second_dot + 1);
          if (len2 < 100) {
            strcpy(cmt2, second_dot + 1);
            return non_depleting ? 2 : 1;
          }
        }
      }
    }
  }
  // Check for underscore separator: k_cmt1_cmt2 or K_cmt1_cmt2
  if ((name_copy[0] == 'k' || name_copy[0] == 'K') && name_copy[1] == '_') {
    // 1. Try to match against existing compartments in tb.de.line
    for (int i = 0; i < tb.de.n; i++) {
      const char *c1 = tb.de.line[i];
      int len1 = (int)strlen(c1);
      if (strncmp(name_copy + 2, c1, len1) == 0 && name_copy[2 + len1] == '_') {
        const char *c2_start = name_copy + 2 + len1 + 1;
        // Verify c2_start is also a registered compartment
        for (int j = 0; j < tb.de.n; j++) {
          const char *c2 = tb.de.line[j];
          if (strcmp(c2_start, c2) == 0) {
            if (len1 < 100 && strlen(c2) < 100) {
              strcpy(cmt1, c1);
              strcpy(cmt2, c2);
              return non_depleting ? 2 : 1;
            }
          }
        }
      }
    }
    // 2. Fallback: if there is exactly one more underscore in name (e.g. k_depot_central)
    const char *first_us = name_copy + 1;
    const char *second_us = strchr(first_us + 1, '_');
    if (second_us && second_us != first_us + 1 && *(second_us + 1) != '\0') {
      if (strchr(second_us + 1, '_') == NULL) {
        int len1 = (int)(second_us - (first_us + 1));
        if (len1 < 100) {
          memcpy(cmt1, first_us + 1, len1);
          cmt1[len1] = '\0';
          int len2 = (int)strlen(second_us + 1);
          if (len2 < 100) {
            strcpy(cmt2, second_us + 1);
            return non_depleting ? 2 : 1;
          }
        }
      }
    }
  }
  return 0;
}

extern vLines depotLines;
extern vLines centralLines;
extern vLines sbPm, sbPmDt, sbNrmL;
// scratch line buffer used to rewrite sbNrmL (see mergeNormParamStatements)
extern vLines sbNrmL2;
// Identifiers seen inside an adaptive dosing argument, and a description of
// where each came from.  Checked once the whole model has been parsed, since
// the variable may be assigned further down (see #1231).
extern vLines sbDoseArgVar, sbDoseArgCtx;

#define FBIO 1
#define ALAG 2
#define RATE 3
#define DUR 4
#define TINI 5
#define TLOGIC 6
#define PODE0 7
#define PJAC 8
#define PJAC0 9
#define PODE 10
#define PPRN 11
#define TDDT 12
#define TJAC 13
#define TF0 14
#define PLHS 15
#define PFPRN 16
#define TASSIGN 17
#define TMTIME 18
#define TMAT0 19
#define TMATF 20
#define TLIN 21
#define TNONE 22
#define TEVID 23
#define PAST 24

// new de type
#define fromDDT 2
#define fromCMTprop 1
#define fromCMT 3

#define NEEDSEMI _("lines need to end with ';'\n     to match R's handling of line endings set 'options(rxode2.syntax.require.semicolon = FALSE)'")
#define NOSTATE _("defined 'df(%s)/dy(%s)', but '%s' is not a state")
#define NOSTATEVAR _("defined 'df(%s)/dy(%s)', but '%s' is not a state or variable")
#define ODEFIRST _("ODEs compartment 'd/dt(%s)' must be defined before changing/accessing its properties (f/alag/rate/dur/tad/tafd)\nIf you want to change this set 'options(rxode2.syntax.require.ode.first = FALSE).\nBe warned this may number compartments based on first occurance of property or ODE")
#define ZERODVID _("'dvid()' cannot have zeros in it")
#define ONEDVID _("rxode2 only supports one dvid() statement per model")

typedef struct nodeInfo {
  int alag;
  int assignment;
  int assign_str;
  int levels_str;
  int levels_str1;
  int constant;
  int der_rhs;
  int derivative;
  int dfdy;
  int dfdy_rhs;
  int dur;
  int end_statement;
  int eta;
  int factorial;
  int factorial_exp;
  int fbio;
  int function;
  int function_name;
  int identifier;
  int identifier_r;
  int identifier_r_no_output;
  int ini0;
  int ini0f;
  int ini;
  int jac;
  int jac_rhs;
  int lfactorial;
  int lfactorial_exp;
  int max;
  int min;
  int mtime;
  int mult_part;
  int power_expression;
  /* int print_command; */
  int printf_statement;
  int prod;
  int rate;
  int past;
  int selection_statement;
  int selection_statement__9;
  int break_statement;
  int sign;
  int sum;
  int theta0;
  int theta0_noout;
  int theta;
  int cmt_statement;
  int splitBolus_statement;
  int splitInfusion_statement;
  int splitInfusionBolus_statement;
  int splitBolusInfusion_statement;
  int transitDose_statement;
  int infusionInto_statement;
  int param_statement;
  int interp_statement;
  int dvid_statementI;
  int ifelse;
  int ifelse_statement;
  int mat0;
  int matF;
  int equality_str1;
  int equality_str2;
  int simfun_statement;
  int obs_statement;
  int evid_statement;
  int bolus_statement;
  int infuse_statement;
  int infuseDur_statement;
  int reset_statement;
  int replace_statement;
  int multiply_statement;
  int phantom_statement;
  int relational_op;
  int string;
  int mod_expression;
  int indLin_prop;
  int matExp_statement;
} nodeInfo;

static inline void niReset(nodeInfo *ni){
  ni->indLin_prop = -1;
  ni->matExp_statement = -1;
  ni->mtime = -1;
  ni->alag = -1;
  ni->assignment = -1;
  ni->assign_str = -1;
  ni->levels_str = -1;
  ni->levels_str1 = -1;
  ni->constant = -1;
  ni->der_rhs = -1;
  ni->derivative = -1;
  ni->dfdy = -1;
  ni->dfdy_rhs = -1;
  ni->dur = -1;
  ni->end_statement = -1;
  ni->eta = -1;
  ni->factorial = -1;
  ni->factorial_exp = -1;
  ni->fbio = -1;
  ni->function = -1;
  ni->function_name=-1;
  ni->identifier = -1;
  ni->identifier_r = -1;
  ni->identifier_r_no_output = -1;
  ni->ini = -1;
  ni->ini0 = -1;
  ni->ini0f = -1;
  ni->jac = -1;
  ni->jac_rhs = -1;
  ni->lfactorial = -1;
  ni->lfactorial_exp = -1;
  ni->max = -1;
  ni->min = -1;
  ni->mult_part = -1;
  ni->power_expression = -1;
  /* ni->print_command = -1; */
  ni->printf_statement = -1;
  ni->prod = -1;
  ni->rate = -1;
  ni->past = -1;
  ni->selection_statement = -1;
  ni->selection_statement__9 = -1;
  ni->break_statement = -1;
  ni->sign = -1;
  ni->sum = -1;
  ni->theta = -1;
  ni->theta0 = -1;
  ni->theta0_noout = -1;
  ni->cmt_statement = -1;
  ni->splitBolus_statement = -1;
  ni->splitInfusion_statement = -1;
  ni->splitInfusionBolus_statement = -1;
  ni->splitBolusInfusion_statement = -1;
  ni->transitDose_statement = -1;
  ni->infusionInto_statement = -1;
  ni->param_statement = -1;
  ni->interp_statement = -1;
  ni->dvid_statementI = -1;
  ni->ifelse = -1;
  ni->ifelse_statement=-1;
  ni->mat0 = -1;
  ni->matF = -1;
  ni->equality_str1 = -1;
  ni->equality_str2 = -1;
  ni->simfun_statement = -1;
  ni->obs_statement = -1;
  ni->evid_statement = -1;
  ni->bolus_statement = -1;
  ni->infuse_statement = -1;
  ni->infuseDur_statement = -1;
  ni->reset_statement = -1;
  ni->multiply_statement = -1;
  ni->phantom_statement = -1;
  ni->replace_statement = -1;
  ni->relational_op = -1;
  ni->string = -1;
  ni->mod_expression = -1;
}

#define STRINGIFY(...) STRINGIFY_AUX(__VA_ARGS__)
#define STRINGIFY_AUX(...) #__VA_ARGS__

#define NIB(what) ni.what
#define nodeHas(what) (NIB(what) == -1 ? (NIB(what) = !strcmp(STRINGIFY(what), name)) : NIB(what))

extern sbuf sbOut;

#define notLHS 0
#define isLHS 1
#define isLHSstr 100
#define isState 9
#define isSuppressedLHS 10
#define isSuppressedLHSstr 110
#define isSuppressedParam 11
#define isLhsStateExtra 19
#define isLHSparam 70

extern sbuf _gbuf, _mv;

#define SBPTR sb.s+sb.o
#define NV tb.ss.n

extern char *gBuf;
extern int gBufFree;
extern int gBufLast;
extern int gBufLastPrinted;

extern int maxSumProdN, SumProdLD, foundF0, foundF, foundLag, foundRate, foundDur,
  foundPast, good_jac, jac_sens, jac_sensRow, extraCmt, badMd5, maxUdf;
extern unsigned int found_jac, nmtime;
// The df()/dy() lines give the whole Jacobian; or, in a model with sensitivity states, none of them is by such a state
// (jac_sens: some line is): the block Jacobian (sensBlock.h), "coupled" with rows of sensitivity states
// (jac_sensRow, marked rx__jacBlock__), else "plain".
#define rxJacGiven() (found_jac == 1 && good_jac == 1)
#define rxJacPlainGiven() (rxJacGiven() && tb.sensi > 0 && !jac_sens && !rxAdjointLines())
// an adjoint expansion (.rxAdjointExpand()): its sensitivity states have d/dt() = 0, so the lines of the plain states
// are the whole Jacobian
static inline int rxAdjointLines(void) {
  for (int i = 0; i < NV; i++) if (!strcmp(tb.ss.line[i], "rx__adjFX_0_0__")) return 1;
  return 0;
}

extern sbuf sbNrm;

#define max(a,b) (a)>(b) ? (a):(b)
#define min(a,b) (a)<(b) ? (a):(b)

void err_msg(int chk, const char *msg, int code);

extern const char *md5;
extern const char *model_prefix;
extern const char *me_code;

void reset(void);
char * rc_dup_str(const char *s, const char *e);

void trans_syntax_error_report_fn(char *err);
void trans_syntax_error_report_fn0(char *err);

extern sbuf _bufw, _bufw2;
extern sbuf sb, sbDt; /* buffer w/ current parsed & translated line */
extern sbuf sbt;


#define ENDLINE tb.ixL=-1; tb.didEq=0; tb.NEnd=NV; tb.curLhs=-1; tb.curStmt=-1;

#define aAppendN(str, len) sAppendN(&sb, str, len); sAppendN(&sbDt, str, len);
#define aProp(prop) curLineProp(&sbPm, prop); curLineProp(&sbPmDt, prop); curLineProp(&sbNrmL, prop);
#define aType(type) curLineType(&sbPm, type); curLineType(&sbPmDt, type); curLineType(&sbNrmL, type);

// One unsigned index, no leading zero, terminated by '_'.  Advances *sp past
// the terminator; returns 0 (and leaves *sp alone) when the text is anything
// else.
static inline int mixSelIdx(const char **sp) {
  const char *p = *sp;
  int k = 0;
  if (*p < '1' || *p > '9') return 0; // no leading zero, no empty index
  for (; *p >= '0' && *p <= '9'; p++) {
    k = k*10 + (*p - '0');
    if (k > 100000) return 0;         // implausible; not a selector
  }
  if (*p != '_') return 0;
  *sp = p + 1;
  return k;
}

// A mix() call that has been through symengine comes back with the call
// expanded to one selector per component, named rx_mixsel_<k>_<n>_ -- "the
// k-th of n components".  The TOTAL is spelled out rather than inferred from
// the largest k present, because a component whose expression folds to zero
// (any sensitivity of a mixture w.r.t. an eta that only one component uses)
// drops its selector out of the expression entirely.
//
// Returns k (>= 1), or 0 when the name is an ordinary variable; when it is a
// selector and nTot is non-NULL, *nTot is set to n.
static inline int mixSelNum(const char *s, int *nTot) {
  if (strncmp(s, "rx_mixsel_", 10)) return 0;
  const char *p = s + 10;
  int k = mixSelIdx(&p);
  if (k == 0) return 0;
  int n = mixSelIdx(&p);
  if (n == 0 || *p != '\0') return 0; // rx_mixsel_<k>_<n>_ and nothing more
  if (k > n) return 0;
  if (nTot != NULL) *nTot = n;
  return k;
}

static inline int toInt(char *v2){
  errno = 0;
  char *v3 = v2;
  char *endptr = NULL;
  long lagNoL = strtol(v3, &endptr, 10);
  int lagNo;
  if (errno == 0 && v3 && !*endptr){
    lagNo = (int)(lagNoL);
  } else {
    lagNo = NA_INTEGER;
  }
  errno=0;
  return lagNo;
}

static inline int allSpaces(char *v2) {
  int iii=0;
  int allSpace=1;
  while(v2[iii] != '\0'){
    if (!isspace(v2[iii])){
      allSpace=0;
      break;
    }
    iii++;
  }
  return allSpace;
}

void parseFree(int last);

#define err_trans(chr) Rf_errorcall(R_NilValue, "%s", _(chr));

void _rxode2parse_unprotect(void);

char *getLine (char *src, int line, int *lloc);

#define prop0     1
#define propF     2
#define propAlag  4
#define propRate  8
#define propDur   16
// tad
#define propTad   32
#define propTad0  64
// tafd
#define propTafd  128
#define propTafd0 256
// tlast
#define propTlast 512
#define propTlast0 1024
// tfirst
#define propTfirst 2048
#define propTfirst0 4096
// podo and dose
#define propPodo 8192
#define propDose 16384

#define propPodo0 32768
#define propDose0 65536
// compartment name referenced as a dose target (bolus/infuse/etc.) in a linCmt model;
// not an ODE state -- prevents false conflict with addLinCmt's dprop==0 check
#define propDoseRef 131072
// ODE state referenced by delay(state, T): the solver records dense delay
// history only for states carrying this bit.  Must match rxDelayStateProp in
// inst/include/rxode2parseStruct.h.
#define propDelay 262144
// ODE state carrying a user-specified non-constant delay() pre-history via
// past(state, tau) <- expr.
#define propPast 524288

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

#endif // __TRAN_H__
