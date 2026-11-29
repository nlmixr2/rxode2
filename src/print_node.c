#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include "print_node.h"
#include "tran.h"

extern SEXP _goodFuns;

// Terminals translated to a different C spelling
static inline int wprintSpecialValue(char *value) {
  return nodeTime(value) ||
    nodeCmt(value) ||
    nodeAmt(value) ||
    nodeTlast(value) ||
    nodePtr(value) ||
    nodeTlS(value) ||
    nodeIsObs(value) ||
    nodeNaN(value) ||
    nodeNA(value) ||
    nodeInf(value) ||
    nodeMixnum(value) ||
    nodeMixest(value) ||
    nodeMixunif(value) ||
    nodeMixSel(value);
}

// Function names translated to a different C function
static inline int wprintSpecialFun(char *value) {
  return nodeFunGamma(value) ||
    nodeFunLfactorial(value) ||
    nodeFunLog(value) ||
    nodeFunAbs(value) ||
    nodeFunLinCmt(value) ||
    nodeFunLinCmtA(value) ||
    nodeFunLinCmtB(value);
}

// A variable sharing a function's name gets a prefix so C sees a variable
static inline void wprintNotFunPrefix(char *value) {
  for (int j = Rf_length(_goodFuns); j--;){
    if (!strcmp(CHAR(STRING_ELT(_goodFuns, j)),value)) {
      aAppendN("_rxNotFun_", 10);
      return;
    }
  }
}

// Keep 'a - -b' / 'a + +b' from becoming the C '--' / '++' operators
static inline void wprintSignSpace(char *value) {
  if (value[0] != '-' && value[0] != '+') return;
  if (sb.o > 0 && sb.s[sb.o-1] == value[0]) sPut(&sb, ' ');
  if (sbDt.o > 0 && sbDt.s[sbDt.o-1] == value[0]) sPut(&sbDt, ' ');
}

// Copy the terminal, translating '.' in identifiers to '_DoT_'
static inline void wprintValue(char *value, int isId) {
  for (int i = 0; i < (int)strlen(value); i++){
    if (value[i] == '.' && isId){
      aAppendN("_DoT_", 5);
      sAppendN(&sbt, ".", 1);
    } else {
      sPut(&sb, value[i]);
      sPut(&sbDt, value[i]);
      sPut(&sbt, value[i]);
    }
  }
}

// Identifiers whose C reads solver state (exact case, then any case)
static const char *_rxgStateIds[] = {"CMT", "rx__PTR__", "rx__isObs__",
  "newind", "NEWIND", "rxFlag", "rxSsAdvance", NULL};
static const char *_rxgStateIdsI[] = {"amt", "tlast", "mixnum", "mixest",
  "mixunif", NULL};

static inline int rxgIsStateIdentifier(char *value) {
  for (int k = 0; _rxgStateIds[k] != NULL; k++) {
    if (!strcmp(_rxgStateIds[k], value)) return 1;
  }
  for (int k = 0; _rxgStateIdsI[k] != NULL; k++) {
    if (!rxstrcmpi(_rxgStateIdsI[k], value)) return 1;
  }
  return mixSelNum(value, NULL) != 0 || rxIsTlSlot(value) != 0;
}

// Identifiers whose C reads solver state make the model not GPU safe
static inline void rxgNoteIdentifier(const char *name, char *value) {
  if (tb.gpu == 0) return;
  if (strcmp(name, "identifier") && strcmp(name, "identifier_r")) return;
  if (rxgIsStateIdentifier(value)) tb.gpu = 0;
}

void wprint_node(int depth, char *name, char *value, void *client_data) {
  (void)depth; (void)client_data;
  nodeInfo ni;
  niReset(&ni);
  rxgNoteIdentifier(name, value);
  if (wprintSpecialValue(value)) return;
  if (nodeHas(identifier)) {
    if (wprintSpecialFun(value)) return;
  } else {
    wprintNotFunPrefix(value);
  }
  wprintSignSpace(value);
  wprintValue(value, nodeHas(identifier_r));
}
