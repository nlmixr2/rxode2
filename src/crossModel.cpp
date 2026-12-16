#define R_NO_REMAP
#define USE_FC_LEN_T
#define STRICT_R_HEADERS
#include <cstring>
#include "../inst/include/rxTls.h"
#include <string>
#include <vector>
#include "../inst/include/rxode2.h"
#include "crossModel.h"

extern t_calc_lhs calc_lhs_global;
void dydt(int *neq, double t, double *A, double *DADT); // par_solve.cpp dispatcher
extern t_dydt_liblsoda dydt_liblsoda;

// The frozen states rx_crossW<m>_<name> (and every state whose name holds
// that prefix, e.g. its sensitivities) and the states they copy: the name
// without the prefix
static std::vector<rxCrossCopy> rxCrossCopiesOf(const std::vector<std::string> &state) {
  std::vector<rxCrossCopy> ret;
  const char *pre = "rx_crossW";
  size_t lp = strlen(pre);
  int n = (int)state.size();
  for (int i = 0; i < n; i++) {
    const std::string &nm = state[i];
    size_t p = nm.find(pre);
    if (p == std::string::npos) continue;
    size_t q = p + lp;
    int m = 0;
    while (q < nm.size() && isdigit((unsigned char)nm[q])) m = 10 * m + (nm[q++] - '0');
    if (m == 0 || q >= nm.size() || nm[q] != '_') continue;
    std::string src = nm.substr(0, p) + nm.substr(q + 1);
    for (int j = 0; j < n; j++) {
      if (src == state[j]) {
        ret.push_back(rxCrossCopy{m, i, j});
        break;
      }
    }
  }
  return ret;
}

// Every loaded crossing model registers itself (generated _rxCrossReg())
static std::vector<rxCrossModel> _rxCrossModels;

// The setup model of the solve (rxode2's global functions)
static rxCrossModel _rxCrossSetup;

extern "C" void _rxCrossRegister(int on, DL_FUNC lsoda, DL_FUNC dydtF, DL_FUNC lhs,
                                 int nlhs, const char **state, int n) {
  for (size_t i = 0; i < _rxCrossModels.size(); i++) {
    if (_rxCrossModels[i].dydt == dydtF) {
      _rxCrossModels.erase(_rxCrossModels.begin() + (long)i);
      break;
    }
  }
  if (!on) return;
  rxCrossModel m;
  m.lsoda = lsoda;
  m.dydt = dydtF;
  m.lhs = (t_calc_lhs)lhs;
  m.nlhs = nlhs;
  m.nState = n;
  std::vector<std::string> st(state, state + n);
  m.copies = rxCrossCopiesOf(st);
  _rxCrossModels.push_back(m);
}


extern "C" void rxCrossSetCopies(SEXP state) {
  _rxCrossSetup = rxCrossModel();
  if (rxCrossN() == 0 || TYPEOF(state) != STRSXP) return;
  std::vector<std::string> st;
  for (int i = 0; i < Rf_length(state); i++) st.push_back(CHAR(STRING_ELT(state, i)));
  _rxCrossSetup.nState = (int)st.size();
  _rxCrossSetup.copies = rxCrossCopiesOf(st);
}

// The model the current thread is solving
static thread_local const rxCrossModel *_rxCrossCur = NULL;

const rxCrossModel *rxCrossCurrent(void) {
  return _rxCrossCur;
}

void rxCrossModelReset(void) {
  _rxCrossSetup = rxCrossModel();
}

// Bind the model whose dydt (or dydt_liblsoda) the record loop was given, with
// neq states; 0 when it cannot be probed safely (a model it does not know with
// another state count than the solve's setup model)
int rxCrossBind(DL_FUNC f, int neq) {
  _rxCrossCur = NULL;
  for (const rxCrossModel &m : _rxCrossModels) {
    if (f != NULL && (m.dydt == f || m.lsoda == f)) {
      if (m.nState != neq) return 0;
      _rxCrossCur = &m;
      return 1;
    }
  }
  // otherwise only the setup model itself, through rxode2's own functions; each
  // thread binds its own copy
  if (f == NULL || (f != (DL_FUNC)dydt && f != (DL_FUNC)dydt_liblsoda) ||
      neq != _rxCrossSetup.nState || calc_lhs_global == NULL) return 0;
  RX_TLS_OBJ(static, rxCrossModel, local);
  local = _rxCrossSetup;
  local.lhs = calc_lhs_global;
  local.dydt = (DL_FUNC)dydt;
  local.nlhs = getRxSolve2_()->op->nlhs;
  _rxCrossCur = &local;
  return 1;
}

// Frozen states of group m take their source values from y
// returns 1 when any changed
int rxCrossFreeze(int m, int neq, const double *y, double *out) {
  if (m <= 0 || _rxCrossCur->nState != neq) return 0;
  int changed = 0;
  for (const rxCrossCopy &c : _rxCrossCur->copies) {
    if (c.m != m || c.dst >= neq || c.src >= neq || out[c.dst] == y[c.src]) continue;
    out[c.dst] = y[c.src];
    changed = 1;
  }
  return changed;
}

bool rxCrossHasCopies(int m) {
  if (m <= 0) return false;
  for (const rxCrossCopy &c : _rxCrossCur->copies) {
    if (c.m == m) return true;
  }
  return false;
}
