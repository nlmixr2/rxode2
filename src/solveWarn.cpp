#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#define STRICT_R_HEADERS

#include "rxomp.h"
#include "solveWarn.h"

#include <cmath>
#include <cstdarg>
#include <cstdio>
#include <map>
#include <set>
#include <string>
#include <vector>

#define _(String) (String)

#include <R.h>
#include <Rinternals.h>
#include "rxProtect.h"

#include "rxPrintfFormat.h"
extern "C" int getSilentErr(void);
extern "C" void RSprintf(const char *format, ...) R_PRINTF_FORMAT(1, 2);
extern "C" const char *rxGetId(int id);
extern "C" const char *rxGetIdSim(int id, int *sim);

/* Aggregator state. Keyed by exact message string so any caller can plug
   in their own template and have its repeats coalesced. Mutation is gated
   by an OpenMP critical section named `rxSolveWarn` so the hot Push path
   inside parallel solves can be called concurrently from many threads
   without corrupting the buffers. The critical-region overhead is far
   cheaper than the formatted RSprintf calls it replaces -- the warning
   rate may be high during sticky-recalc but never as high as the per-step
   solver hot path.

   MAX_MESSAGES caps the number of distinct message strings tracked at
   once (a push of a new message past it is counted, and the flush reports
   the count); MAX_IDS caps the distinct-subject set per message (an id
   past it is not stored, and the flush prints a lower bound for the ids
   it did not list). Both bound memory; both also bound the per-flush print
   length. The caps are deliberately generous -- overflow under normal
   workloads is a sign something pathological is happening, not a routine
   case to optimise. */
static const std::size_t MAX_MESSAGES = 64;
static const std::size_t MAX_IDS = 256;

// Running mean/variance (Welford's method) with the range of one value a
// message summarizes rather than keys on
struct WarnStat {
  int n;
  double mean, m2, mn, mx;
  WarnStat() : n(0), mean(0.0), m2(0.0), mn(0.0), mx(0.0) {}
  void add(double x) {
    n++;
    if (n == 1) {
      mn = mx = x;
    } else {
      if (x < mn) mn = x;
      if (x > mx) mx = x;
    }
    double d = x - mean;
    mean += d / n;
    m2 += d * (x - mean);
  }
};

struct WarnEntry {
  int count;
  std::set<int> ids;
  std::vector<WarnStat> stats;
  bool idsFull; // an id arrived after `ids` reached MAX_IDS
  WarnEntry() : count(0), idsFull(false) {}
};

static std::map<std::string, WarnEntry> g_warn;
// The lines the last flush gave, printed or not (silenced); read by
// _rxode2_rxSolveWarnLast() so a test can check a failed subject's reasons.
static std::vector<std::string> g_lastLines;
/* pushes of a new message while the table was full, since the last flush */
static int g_dropped = 0;

// marker left in a message's key by "%%v" in its format; replaced at flush by
// the summary of the matching value
#define WARN_STAT_MARK "%v"

extern "C" void rxSolveWarnReset(void) {
#ifdef _OPENMP
#pragma omp critical(rxSolveWarn)
#endif
  {
    g_warn.clear();
    g_dropped = 0;
  }
  // a solve that stops before its flush must not show the last one's lines
  g_lastLines.clear();
}

static void rxSolveWarnPushV(int id, int nStat, const double *stat,
                             const char *msg0, va_list args) {
  char msg[1024];
  vsnprintf(msg, 1023, msg0, args);
  std::string key(msg);
  std::map<std::string, WarnEntry>::iterator it = g_warn.find(key);
  if (it == g_warn.end()) {
    if (g_warn.size() >= MAX_MESSAGES) {
      g_dropped++;
      return;
    }
    it = g_warn.insert(std::make_pair(key, WarnEntry())).first;
    it->second.stats.resize(nStat);
  }
  WarnEntry &e = it->second;
  e.count++;
  if (id >= 0) {
    if (e.ids.size() < MAX_IDS) {
      e.ids.insert(id);
    } else if (e.ids.find(id) == e.ids.end()) {
      e.idsFull = true;
    }
  }
  int nUse = (int)e.stats.size() < nStat ? (int)e.stats.size() : nStat;
  for (int k = 0; k < nUse; k++) e.stats[k].add(stat[k]);
}

// Keep one push under the lock.  Out of memory while keeping the text: drop
// the line, never throw out of the critical section (and so out of the OpenMP
// region).
static void rxSolveWarnPushLocked(int id, int nStat, const double *stat,
                                  const char *msg0, va_list args) {
#ifdef _OPENMP
#pragma omp critical(rxSolveWarn)
#endif
  {
    try {
      rxSolveWarnPushV(id, nStat, stat, msg0, args);
    } catch (...) {
    }
  }
}

extern "C" void rxSolveWarnPush(int id, const char *msg0, ...) {
  if (msg0 == NULL || getSilentErr() != 0) return;
  va_list args;
  va_start(args, msg0);
  rxSolveWarnPushLocked(id, 0, NULL, msg0, args);
  va_end(args);
}

extern "C" void rxSolveWarnPushStat(int id, int nStat, const double *stat,
                                    const char *msg0, ...) {
  if (msg0 == NULL || getSilentErr() != 0) return;
  va_list args;
  va_start(args, msg0);
  rxSolveWarnPushLocked(id, nStat, stat, msg0, args);
  va_end(args);
}

// As rxSolveWarnPush()/rxSolveWarnPushStat(), kept even when messages are
// silenced: why a subject failed, which .rxSolveWarnLast() returns
extern "C" void rxSolveWarnPushReason(int id, const char *msg0, ...) {
  if (msg0 == NULL) return;
  va_list args;
  va_start(args, msg0);
  rxSolveWarnPushLocked(id, 0, NULL, msg0, args);
  va_end(args);
}

extern "C" void rxSolveWarnPushStatReason(int id, int nStat, const double *stat,
                                          const char *msg0, ...) {
  if (msg0 == NULL) return;
  va_list args;
  va_start(args, msg0);
  rxSolveWarnPushLocked(id, nStat, stat, msg0, args);
  va_end(args);
}

// one summarized value: itself when seen once, else mean +/- sd (min/max)
static std::string rxSolveWarnStatStr(const WarnStat &st) {
  char buf[128];
  if (st.n <= 1) {
    snprintf(buf, sizeof(buf), "%g", st.mean);
  } else {
    snprintf(buf, sizeof(buf), "%g +/- %g (%g/%g)", st.mean,
             std::sqrt(st.m2 / (st.n - 1)), st.mn, st.mx);
  }
  return std::string(buf);
}

// the message with each marker replaced by its value's summary, in order
static std::string rxSolveWarnMsg(const std::string &key, const WarnEntry &e) {
  if (e.stats.empty()) return key;
  std::string out;
  std::size_t pos = 0;
  std::size_t k = 0;
  const std::size_t markLen = sizeof(WARN_STAT_MARK) - 1;
  while (k < e.stats.size()) {
    std::size_t f = key.find(WARN_STAT_MARK, pos);
    if (f == std::string::npos) break;
    out.append(key, pos, f - pos);
    out.append(rxSolveWarnStatStr(e.stats[k++]));
    pos = f + markLen;
  }
  out.append(key, pos, std::string::npos);
  return out;
}

// append printf-formatted text to `out`
static void rxSolveWarnAppend(std::string &out, const char *fmt, ...) R_PRINTF_FORMAT(2, 3);
static void rxSolveWarnAppend(std::string &out, const char *fmt, ...) {
  char buf[1200];
  va_list args;
  va_start(args, fmt);
  vsnprintf(buf, sizeof(buf), fmt, args);
  va_end(args);
  out.append(buf);
}

extern "C" void rxSolveWarnFlush(int maxIds) {
  if (maxIds < 1) maxIds = 1;
  /* Snapshot under the lock so the print loop runs without holding it.
     R's console writer isn't thread-safe; we expect flush to be called
     from serial code, but the critical region is cheap and bounds the
     race against a stray concurrent Push. */
  std::map<std::string, WarnEntry> snap;
  int dropped = 0;
#ifdef _OPENMP
#pragma omp critical(rxSolveWarn)
#endif
  {
    snap.swap(g_warn);
    dropped = g_dropped;
    g_dropped = 0;
  }
  std::vector<std::string> lines;
  for (std::map<std::string, WarnEntry>::const_iterator it = snap.begin();
       it != snap.end(); ++it) {
    const WarnEntry &e = it->second;
    const std::string msg = rxSolveWarnMsg(it->first, e);
    int nIds = (int)e.ids.size();
    int nShow = (nIds < maxIds) ? nIds : maxIds;
    std::string line = "[" + msg + "]: ";
    rxSolveWarnAppend(line, "%d warning(s)", e.count);
    if (nIds > 0) {
      line.append(_(" for subject(s): "));
      int k = 0;
      for (std::set<int>::const_iterator iit = e.ids.begin();
           iit != e.ids.end() && k < nShow; ++iit, ++k) {
        if (k > 0) line.append(", ");
        /* rxGetIdSim resolves the internal solve index to the user's subject
           id via the global factor table, and to the simulation that solve
           belongs to when there is more than one.  When the table isn't
           populated (e.g. nlmixr2est estimation that didn't call
           rxSetIdLvlFactors, or an older nlmixr2est) no label exists; fall
           back to the 1-based internal index so the message stays honest and
           non-misleading rather than printing a bare "Unknown".  Ask for the
           label rather than string-comparing rxGetId()'s result: "Unknown" is
           a legal subject id, and a dataset that uses it must still print
           it. */
        int sim = 1;
        const char *idStr = rxGetIdSim(*iit, &sim);
        if (idStr == NULL) {
          rxSolveWarnAppend(line, _("internal #%d"), *iit + 1);
        } else if (sim > 1) {
          line.append(idStr);
          rxSolveWarnAppend(line, _(" (sim %d)"), sim);
        } else {
          line.append(idStr);
        }
      }
      if (e.idsFull) {
        /* at least one id beyond the MAX_IDS stored was seen */
        rxSolveWarnAppend(line, _(", ... (at least %d more)"), nIds + 1 - nShow);
      } else if (nIds > nShow) {
        rxSolveWarnAppend(line, _(", ... (%d more)"), nIds - nShow);
      }
    }
    lines.push_back(line);
  }
  if (dropped > 0) {
    std::string line;
    rxSolveWarnAppend(line, _("[more than %d distinct messages]: %d warning(s) not shown"),
                      (int)MAX_MESSAGES, dropped);
    lines.push_back(line);
  }
  // RSprintf prints nothing when silenced (getSilentErr())
  for (std::size_t i = 0; i < lines.size(); i++) RSprintf("%s\n", lines[i].c_str());
  g_lastLines.swap(lines);
}

// The lines of the last flush, as a character vector
extern "C" SEXP _rxode2_rxSolveWarnLast(void) {
  rxProtect rx_protect;
  SEXP ret = rx_protect.protect(Rf_allocVector(STRSXP, (R_xlen_t)g_lastLines.size()));
  for (std::size_t i = 0; i < g_lastLines.size(); i++) {
    SET_STRING_ELT(ret, (R_xlen_t)i, Rf_mkChar(g_lastLines[i].c_str()));
  }
  return ret;
}

// Drop the last flush's lines; rxSolve() does so before it dispatches, so a
// solve that stops before its flush shows none
extern "C" SEXP _rxode2_rxSolveWarnLastClear(void) {
  g_lastLines.clear();
  return R_NilValue;
}
