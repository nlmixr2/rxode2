// codegenChunk.h -- split a very long generated function into several smaller
// static functions, so that the C compiler's time grows linearly with the model.
//
// gcc's optimization passes are superlinear in the size of one function.  The
// outer forward-sensitivity model of a large FOCEI fit puts thousands of
// statements into dydt(), calc_lhs() and _rxSubjConst(); here the finished text
// of such a function is cut at statement boundaries into chunks that are called
// one after the other.  What a chunk shares with the others lives in a small
// struct of the calling function; a variable only one chunk touches is a local of
// that chunk (a value read from the solver's arrays is loaded there); the
// function's other locals (_tPK, _sc, ...) are passed by value, or kept in the
// struct when the statements assign them.  The statements themselves are
// unchanged, so the values are bitwise the same.  A function that is not
// understood (preprocessor lines, declarations or a return between the
// statements, ...) is left as it was.

#include "../inst/include/rxMemAlloc.h"

// bytes of statements in one chunk, and the size of a function that is cut.  Cutting
// costs a little run time (the values that cross a chunk go through memory), and the
// compile time of a function only starts to grow faster than its size above a few
// hundred KB of statements, so a function below 240000 bytes stays whole.
static int _ckTarget = 24000;
static int _ckMin = 240000;

static int _ckFnAt = -1;    // start of the function text in sbOut
static int _ckBodyAt = -1;  // first model statement
static int _ckEnd = -1;     // end of the last statement that may move

typedef struct ckIt {
  const char *p;
  const char *e;
  int member;
} ckIt;

static inline int ckIdStart(char c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}

static inline int ckDigit(char c) {
  return c >= '0' && c <= '9';
}

static inline int ckIdChar(char c) {
  return ckIdStart(c) || ckDigit(c);
}

static inline int ckSpace(char c) {
  return c == ' ' || c == '\t' || c == '\n' || c == '\r';
}

// p is at a quote: the character after the literal
static const char *ckSkipQuoted(const char *p, const char *e) {
  char c = *p;
  for (p++; p < e && *p != c; ++p) {
    if (*p == '\\' && p + 1 < e) p++;
  }
  return p + 1;
}

static const char *ckSkipLine(const char *p, const char *e) {
  while (p < e && *p != '\n') p++;
  return p;
}

static const char *ckSkipBlock(const char *p, const char *e) {
  for (p += 2; p + 1 < e && !(p[0] == '*' && p[1] == '/'); ++p) {}
  return p + 2;
}

static inline int ckExpSign(char c, char prev) {
  return (c == '+' || c == '-') && (prev == 'e' || prev == 'E' || prev == 'p' || prev == 'P');
}

static int ckNumStart(const char *p, const char *e) {
  return ckDigit(*p) || (*p == '.' && p + 1 < e && ckDigit(p[1]));
}

static const char *ckSkipNumber(const char *p, const char *e) {
  for (p++; p < e && (ckIdChar(*p) || *p == '.' || ckExpSign(*p, p[-1])); ++p) {}
  return p;
}

static inline int ckAt(const char *p, const char *e, char a, char b) {
  return p + 1 < e && p[0] == a && p[1] == b;
}

// Literals, comments, numbers: the position after them, or NULL for other text
static const char *ckSkipOther(ckIt *it, const char *p, const char *e) {
  if (*p == '"' || *p == '\'') {
    it->member = 0;
    return ckSkipQuoted(p, e);
  }
  if (ckAt(p, e, '/', '/')) return ckSkipLine(p, e);
  if (ckAt(p, e, '/', '*')) return ckSkipBlock(p, e);
  if (ckNumStart(p, e)) {
    it->member = 0;
    return ckSkipNumber(p, e);
  }
  return NULL;
}

// One token at p; an identifier that is not a member name is returned in id/len.
// The result is the position after the token.
static const char *ckStep(ckIt *it, const char *p, const char *e, const char **id, int *len) {
  const char *q = ckSkipOther(it, p, e);
  if (q != NULL) return q;
  if (*p == '.') {
    it->member = 1;
    return p + 1;
  }
  if (ckAt(p, e, '-', '>')) {
    it->member = 1;
    return p + 2;
  }
  if (!ckIdStart(*p)) {
    if (!ckSpace(*p)) it->member = 0;
    return p + 1;
  }
  for (q = p; q < e && ckIdChar(*q); ++q) {}
  if (!it->member) {
    *id = p;
    *len = (int)(q - p);
  }
  it->member = 0;
  return q;
}

// next identifier that is not a member name, outside strings, comments and numbers
static const char *ckNext(ckIt *it, int *len) {
  const char *id = NULL;
  while (it->p < it->e && id == NULL) it->p = ckStep(it, it->p, it->e, &id, len);
  return id;
}

// append [s, s+n) (the text is writable: it is cut short for the copy)
static void ckPut(sbuf *sb, char *s, int n) {
  if (n <= 0) return;
  char sv = s[n];
  s[n] = '\0';
  sAppendN(sb, s, n);
  s[n] = sv;
}

// copy [p, e) with the identifiers in `sh` written as prefix + name
static void ckRewrite(sbuf *sb, char *p, char *e, cslHash *sh, const char *prefix) {
  ckIt it = {p, e, 0};
  char *cur = p;
  int len;
  const char *id;
  while ((id = ckNext(&it, &len)) != NULL) {
    if (cslId(sh, id, len, 0) < 0) continue;
    ckPut(sb, cur, (int)(id - cur));
    sAppend(sb, "%s", prefix);
    cur = (char*)id;
  }
  ckPut(sb, cur, (int)(e - cur));
}

static int ckWord(const char *p, const char *e, const char *w) {
  size_t n = strlen(w);
  return (size_t)(e - p) >= n && !strncmp(p, w, n) && (p + n == e || !ckIdChar(p[n]));
}

static int ckTypeWord(const char *p, const char *e) {
  static const char *w[] = {"double", "int", "const", "unsigned", "long", "char", "float",
                            "short", "static", "size_t", "SEXP", "rx_solving_options_ind", NULL};
  for (int i = 0; w[i] != NULL; ++i) if (ckWord(p, e, w[i])) return 1;
  return 0;
}

// pat occurs in [l, le)
static int ckHas(const char *l, const char *le, const char *pat) {
  size_t n = strlen(pat);
  for (; l + n <= le; ++l) if (!strncmp(l, pat, n)) return 1;
  return 0;
}

static const char *ckBlanks(const char *p, const char *le) {
  while (p < le && (*p == ' ' || *p == '\t')) p++;
  return p;
}

// the name of a declaration: the position after the type words and stars
static const char *ckDeclName(const char *p, const char *le, const char **ns) {
  while (p < le) {
    while (p < le && (*p == ' ' || *p == '\t' || *p == '*')) p++;
    if (p >= le || !ckIdStart(*p)) return NULL;
    const char *w = p;
    while (p < le && ckIdChar(*p)) p++;
    if (!ckTypeWord(w, p)) {
      *ns = w;
      return p;
    }
  }
  return NULL;
}

// the declaration holds one name only: "= ...;" or ";" follow it
static int ckDeclSimple(const char *p, const char *le) {
  p = ckBlanks(p, le);
  if (p >= le || (*p != '=' && *p != ';')) return 0;
  int par = 0;
  for (; p < le && *p != ';'; ++p) {
    if (*p == '(' || *p == '[') par++;
    else if (*p == ')' || *p == ']') par--;
    else if (*p == '"') p = ckSkipQuoted(p, le) - 1;
    else if (*p == ',' && par == 0) return 0;
  }
  return 1;
}

// A declaration line "  type [*]name [= ...];".  simple: one name, no array
static int ckDecl(const char *l, const char *le, const char **ts, const char **te,
                  const char **ns, int *nl, int *simple) {
  const char *p = ckBlanks(l, le);
  if (p >= le || !ckTypeWord(p, le)) return 0;
  *ts = p;
  p = ckDeclName(p, le, ns);
  if (p == NULL || p >= le) return 0;
  *nl = (int)(p - *ns);
  const char *t = *ns;
  while (t > *ts && (t[-1] == ' ' || t[-1] == '\t')) t--;
  *te = t;
  *simple = ckDeclSimple(p, le);
  return 1;
}

static const char *ckLineEnd(const char *p, const char *e) {
  const char *q = (const char*)memchr(p, '\n', e - p);
  return q == NULL ? e : q;
}

// "  double NAME = NA_REAL;" or "  double  NAME;": a model variable's declaration
static int ckVarDecl(const char *l, const char *le, const char **ns, int *nl, int *init) {
  if (le - l < 10 || strncmp(l, "  double ", 9)) return 0;
  const char *p = l + 9;
  while (p < le && *p == ' ') p++;
  if (p >= le || !ckIdStart(*p)) return 0;
  *ns = p;
  while (p < le && ckIdChar(*p)) p++;
  *nl = (int)(p - *ns);
  *init = (le - p == 11 && !strncmp(p, " = NA_REAL;", 11));
  return *init || (le - p == 1 && *p == ';');
}

// "  (void)NAME;"
static int ckVoidLine(const char *l, const char *le, const char **ns, int *nl) {
  if (le - l < 10 || strncmp(l, "  (void)", 8) || le[-1] != ';') return 0;
  *ns = l + 8;
  *nl = (int)(le - l - 9);
  for (int i = 0; i < *nl; ++i) if (!ckIdChar((*ns)[i])) return 0;
  return *nl > 0;
}

// an identifier a value read from the solver's arrays may name
static int ckLoadWord(const char *id, int len) {
  static const char *w[] = {"__zzStateVar__", "_ON", "_PP", "double", NULL};
  for (int i = 0; w[i] != NULL; ++i) if (ckWord(id, id + len, w[i])) return 1;
  return (len > 5 && !strncmp(id, "_LHS_", 5)) || (len > 5 && !strncmp(id, "__DDT", 5));
}

// the text up to the last character is one expression that only names the solver's arrays
static int ckLoadOnly(const char *p, const char *le) {
  for (const char *q = p; q < le - 1; ++q) if (*q == ';' || *q == '"') return 0;
  ckIt it = {p, le, 0};
  int len;
  const char *id;
  while ((id = ckNext(&it, &len)) != NULL) if (!ckLoadWord(id, len)) return 0;
  return 1;
}

// "  NAME = RHS;" where RHS only reads the solver's arrays: a chunk can load the value itself
static int ckPopLine(const char *l, const char *le, const char **ns, int *nl) {
  if (le - l < 6 || l[0] != ' ' || l[1] != ' ' || !ckIdStart(l[2]) || le[-1] != ';') return 0;
  const char *p = l + 2;
  *ns = p;
  while (p < le && ckIdChar(*p)) p++;
  *nl = (int)(p - *ns);
  p = ckBlanks(p, le);
  if (p + 1 >= le || *p != '=' || p[1] == '=') return 0;
  return ckLoadOnly(p + 1, le);
}

typedef struct ckCutSt {
  int depth;
  char lastSig;
  const char *last;
} ckCutSt;

// a statement ended before p: -1 when what follows cannot move, 0 no cut here, 1 cut, 2 end
static int ckCutHere(const char *p, const char *e, const char *last, int target) {
  const char *q = p + 1;
  while (q < e && ckSpace(*q)) q++;
  if (q >= e) return 2;
  if (ckTypeWord(q, e) || ckWord(q, e, "return") || ckWord(q, e, "goto")) return -1;
  return (ckWord(q, e, "else") || p + 1 - last < target) ? 0 : 1;
}

// the statement text at p, one step; NULL when it cannot move
static const char *ckCutStep(ckCutSt *s, const char *p, const char *e) {
  char c = *p;
  if (c == '"' || c == '\'') {
    s->lastSig = c;
    return ckSkipQuoted(p, e);
  }
  if (ckAt(p, e, '/', '/')) return ckSkipLine(p, e);
  if (ckAt(p, e, '/', '*')) return ckSkipBlock(p, e);
  if (c == '#') return NULL;
  if (c == '{' || c == '}') {
    s->depth += c == '{' ? 1 : -1;
    s->lastSig = c;
    return s->depth < 0 ? NULL : p + 1;
  }
  if (!ckSpace(c)) s->lastSig = c;
  return p + 1;
}

// Cuts of the statements [r, e) into chunks of about `target` bytes: statement
// boundaries outside every brace.  Returns the number of cuts or -1 when the
// text holds something that cannot be moved into another function.
static int ckCuts(const char *r, const char *e, int target, cslVec *cuts) {
  ckCutSt s = {0, ';', r};
  const char *p = r;
  while (p < e) {
    if (*p == '\n' && s.depth == 0 && (s.lastSig == ';' || s.lastSig == '}')) {
      int h = ckCutHere(p, e, s.last, target);
      if (h < 0) return -1;
      if (h == 2) break;
      if (h == 1) {
        cslVecPush(cuts, (int)(p + 1 - r));
        s.last = p + 1;
      }
    }
    p = ckCutStep(&s, p, e);
    if (p == NULL) return -1;
  }
  return s.depth == 0 ? cuts->n : -1;
}

// the last identifier of each comma separated parameter
static int ckParams(const char *p, const char *e, const char **ns, int *nl, int mx) {
  int n = 0;
  const char *s = p;
  for (const char *q = p; q <= e; ++q) {
    if (q < e && *q != ',') continue;
    const char *t = q;
    while (t > s && !ckIdChar(t[-1])) t--;
    const char *u = t;
    while (u > s && ckIdChar(u[-1])) u--;
    if (u == t || n >= mx) return -1;
    ns[n] = u;
    nl[n++] = (int)(t - u);
    s = q + 1;
  }
  return n;
}

typedef struct ckVar {
  const char *name;
  int len;
  const char *decl;  // declaration line
  int declLen;
  int init;
  int nUse;          // chunks that use it
  int assigned;      // a chunk assigns it
  int outside;       // a line that stays in the function names it
  int shared;
  const char *pop;   // the line that loads it from the solver's arrays, or NULL
} ckVar;

typedef struct ckCtx {
  const char *name;
  int len;
  const char *type;
  int typeLen;
  int simple;
  int used;
  int mut;           // assigned by the statements: lives in the struct
  const char *init;  // initial value ("= ..." without the "="), or NULL
  int initLen;
  const char *line;  // the declaration line
} ckCtx;

// Everything known about the function being cut
typedef struct ckSt {
  const char *kind;
  int hot;
  int fnAt;
  char *T, *E, *B, *R;    // function, its end, statements start, statements end
  char *pro, *proEnd;     // lines copied into every chunk
  const char *ps, *pe;    // the parameter list
  const char *pn[32];
  int pl[32];
  int nPar;
  int hasWas;
  cslHash vh, hh, ch, sh; // variables, header names, other locals, struct members
  ckVar *vars;
  int nv, nvCap;
  ckCtx *ctx;
  int nc, ncCap;
  cslVec cuts;
  int nChunk;
  unsigned char *use;
  int nShared;
  int keepLoads;          // the statements may change the parameters (delay): loads stay in the function
} ckSt;

static int ckDbg(int k, const char *kind) {
  if (getenv("RXODE2_CK_DEBUG")) REprintf("ck bail %d (%s)\n", k, kind);
  return 0;
}

// a line that ends the lines copied into every chunk: the thread set-up or a declaration
static int ckProEnds(const char *l, const char *le) {
  const char *ns;
  int nl, init;
  return ckHas(l, le, "ThreadInd(") || ckHas(l, le, "->_rxFlag") || ckVarDecl(l, le, &ns, &nl, &init);
}

// the function's text: opening brace, parameter list, lines copied into the chunks
static int ckLocate(ckSt *s, int fnAt, int bodyAt, int endAt) {
  s->T = sbOut.s + fnAt;
  s->E = sbOut.s + sbOut.o;
  s->B = sbOut.s + bodyAt;
  s->R = sbOut.s + endAt;
  char *brace = (char*)memchr(s->T, '{', s->B - s->T);
  if (brace == NULL) return 0;
  char *close = brace;
  while (close > s->T && close[-1] != ')') close--;
  if (close == s->T) return 0;
  s->pe = close - 1;
  s->ps = s->pe;
  while (s->ps > s->T && *s->ps != '(') s->ps--;
  if (*s->ps != '(') return 0;
  s->nPar = ckParams(s->ps + 1, s->pe, s->pn, s->pl, 32);
  if (s->nPar < 0) return 0;
  s->pro = s->proEnd = brace + 1;
  for (char *l = s->pro; l < s->B;) {
    char *le = (char*)ckLineEnd(l, s->B);
    if (ckProEnds(l, le)) break;
    l = le + 1;
    s->proEnd = l;
  }
  return s->proEnd != s->pro && s->proEnd < s->B;
}

static void ckAddVar(ckSt *s, const char *l, const char *le, const char *ns, int nl, int init) {
  if (s->nv == s->nvCap) {
    ckVar *nvars = (ckVar*)rxMemRalloc(fixed, 2 * s->nvCap, sizeof(ckVar));
    memcpy(nvars, s->vars, s->nv * sizeof(ckVar));
    s->vars = nvars;
    s->nvCap *= 2;
  }
  s->vars[s->nv] = (ckVar){ns, nl, l, (int)(le - l), init, 0, 0, 0, 0, NULL};
  cslId(&s->vh, ns, nl, 1);
  s->nv++;
}

static void ckAddCtx(ckSt *s, const char *ts, const char *te, const char *ns, int nl, int simple,
                     const char *init, int initLen, const char *line) {
  if (s->nc == s->ncCap) {
    ckCtx *nctx = (ckCtx*)rxMemRalloc(fixed, 2 * s->ncCap, sizeof(ckCtx));
    memcpy(nctx, s->ctx, s->nc * sizeof(ckCtx));
    s->ctx = nctx;
    s->ncCap *= 2;
  }
  s->ctx[s->nc] = (ckCtx){ns, nl, ts, (int)(te - ts), simple, 0, 0, init, initLen, line};
  cslId(&s->ch, ns, nl, 1);
  s->nc++;
}

// the end of one declarator: the next top-level ',' or ';' (or le)
static const char *ckDeclEnd(const char *q, const char *le) {
  int par = 0;
  for (; q < le && !((*q == ',' || *q == ';') && par == 0); ++q) {
    if (*q == '(' || *q == '[' || *q == '{') par++;
    else if (*q == ')' || *q == ']' || *q == '}') par--;
    else if (*q == '"' || *q == '\'') q = ckSkipQuoted(q, le) - 1;
  }
  return q;
}

// One declarator after its name: p is after the name.  Returns the terminating ',' or ';'
// (or le); the initial value is "= ..." without the "=", and simple is 0 for an array.
static const char *ckDeclarator(const char *p, const char *le, const char **init, int *initLen,
                                int *simple) {
  const char *q = ckBlanks(p, le);
  *simple = !(q < le && *q == '[');
  *init = NULL;
  *initLen = 0;
  const char *b = (q < le && *q == '=' && q + 1 < le && q[1] != '=') ? q + 1 : NULL;
  q = ckDeclEnd(q, le);
  if (b != NULL) {
    *init = ckBlanks(b, le);
    *initLen = (int)(q - *init);
  }
  return q;
}

// "type a = 1, b, c = 2;": every name is one local (declarators after a pointer are not understood)
static int ckAddDecl(ckSt *s, const char *ts, const char *te, const char *ns, int nl,
                     const char *l, const char *le) {
  int ptr = 0;  // a later declarator may be a pointer: not understood
  for (;;) {
    const char *init;
    int initLen, simple;
    if (cslId(&s->ch, ns, nl, 0) >= 0) return 0;
    const char *q = ckDeclarator(ns + nl, le, &init, &initLen, &simple);
    ckAddCtx(s, ts, te, ns, nl, simple && !ptr, init, initLen, l);
    if (q >= le || *q != ',') return 1;
    q = ckBlanks(q + 1, le);
    ptr = ptr || (te > ts && te[-1] == '*');
    if (q < le && *q == '*') {
      ptr = 1;
      q = ckBlanks(q + 1, le);
    }
    if (q >= le || !ckIdStart(*q)) return 0;
    ns = q;
    while (q < le && ckIdChar(*q)) q++;
    nl = (int)(q - ns);
  }
}

// one declaration line before the statements; 0 when it is not understood
static int ckDeclLine(ckSt *s, char *l, char *le) {
  const char *ts, *te, *ns;
  int nl, simple, init;
  if (ckVarDecl(l, le, &ns, &nl, &init)) {
    if (cslId(&s->vh, ns, nl, 0) >= 0) return 0;
    ckAddVar(s, l, le, ns, nl, init);
  } else if (ckDecl(l, le, &ts, &te, &ns, &nl, &simple)) {
    if (nl == 15 && !strncmp(ns, "_wasAtEventTime", 15)) {
      s->hasWas = 1;
    } else if (cslId(&s->hh, ns, nl, 0) < 0) {
      return ckAddDecl(s, ts, te, ns, nl, l, le);
    }
  }
  return 1;
}

// the declared variables and other locals; 0 when the declarations are not understood
static int ckDeclared(ckSt *s) {
  const char *ts, *te, *ns;
  int nl, simple;
  for (char *l = s->pro; l < s->proEnd;) {
    char *le = (char*)ckLineEnd(l, s->B);
    if (ckDecl(l, le, &ts, &te, &ns, &nl, &simple)) cslId(&s->hh, ns, nl, 1);
    l = le + 1;
  }
  for (int i = 0; i < s->nPar; ++i) cslId(&s->hh, s->pn[i], s->pl[i], 1);
  for (char *l = s->proEnd; l < s->B;) {
    char *le = (char*)ckLineEnd(l, s->B);
    if (!ckDeclLine(s, l, le)) return 0;
    l = le + 1;
  }
  return s->nv > 0;
}

// the token before q is assigned: "=", "++", "--", "+=" ...
static int ckAssigned(const char *q, const char *b) {
  q = ckBlanks(q, b);
  if (q + 1 >= b) return 0;
  if (q[0] == '=') return q[1] != '=';
  if ((q[0] == '+' || q[0] == '-') && q[1] == q[0]) return 1;
  return q[1] == '=' && strchr("+-*/%&|^", q[0]) != NULL;
}

// the header macros that name CMT
static int ckCmtAlias(const char *id, int len) {
  static const char *w[] = {"_CMT", "cmt", "Cmt", "cMt", "cmT", "CMt", "CmT", "cMT", NULL};
  for (int i = 0; w[i] != NULL; ++i) if (ckWord(id, id + len, w[i])) return 1;
  return 0;
}

// a name that cannot move: scratch arrays and the header macros that name the variables
static int ckScratch(const char *id, int len) {
  return (len >= 6 && !strncmp(id, "_SYNC_", 6)) || ckCmtAlias(id, len) ||
    ckWord(id, id + len, "_p") || ckWord(id, id + len, "_input") ||
    ckWord(id, id + len, "_pld") || ckWord(id, id + len, "__udf");
}

// where the statements of chunk k use the variables; 0 when they cannot be moved
static int ckUsageOf(ckSt *s, int k, char *a, char *b) {
  ckIt it = {a, b, 0};
  int len;
  const char *id;
  while ((id = ckNext(&it, &len)) != NULL) {
    int v = cslId(&s->vh, id, len, 0);
    int asg = ckAssigned(it.p, b);
    if (ckScratch(id, len)) return 0;
    if (v >= 0) {
      unsigned char *u = s->use + (size_t)v * s->nChunk + k;
      s->vars[v].nUse += !*u;
      *u = 1;
      if (asg) s->vars[v].assigned = 1;
      continue;
    }
    int c = cslId(&s->ch, id, len, 0);
    if (c < 0) continue;
    s->ctx[c].used = 1;
    if (asg) s->ctx[c].mut = 1;
    if (!s->ctx[c].simple) return 0;
  }
  return 1;
}

static char *ckChunkA(ckSt *s, int k) {
  return k == 0 ? s->B : s->B + s->cuts.v[k - 1];
}

static char *ckChunkB(ckSt *s, int k) {
  return k == s->nChunk - 1 ? s->R : s->B + s->cuts.v[k];
}

static int ckUsage(ckSt *s) {
  s->use = (unsigned char*)rxMemRalloc(fixed, (size_t)s->nv * s->nChunk, 1);
  memset(s->use, 0, (size_t)s->nv * s->nChunk);
  for (int k = 0; k < s->nChunk; ++k) {
    if (!ckUsageOf(s, k, ckChunkA(s, k), ckChunkB(s, k))) return 0;
  }
  return 1;
}

static void ckMarkOutside(ckSt *s, char *l, char *le) {
  ckIt it = {l, le, 0};
  int len;
  const char *id;
  while ((id = ckNext(&it, &len)) != NULL) {
    int v = cslId(&s->vh, id, len, 0);
    if (v >= 0) s->vars[v].outside = 1;
  }
}

// a line before the statements: a variable it names is shared, except the line
// that loads it from the solver's arrays (a chunk loads it itself)
static void ckOutsideLine(ckSt *s, char *l, char *le) {
  const char *ns;
  int nl, init, v;
  if (l >= s->proEnd && (ckVarDecl(l, le, &ns, &nl, &init) || ckVoidLine(l, le, &ns, &nl))) return;
  if (l >= s->proEnd && !s->keepLoads && ckPopLine(l, le, &ns, &nl) &&
      (v = cslId(&s->vh, ns, nl, 0)) >= 0 && s->vars[v].pop == NULL) {
    s->vars[v].pop = l;
    return;
  }
  ckMarkOutside(s, l, le);
}

static void ckOutside(ckSt *s) {
  for (char *l = s->pro; l < s->B;) {
    char *le = (char*)ckLineEnd(l, s->B);
    ckOutsideLine(s, l, le);
    l = le + 1;
  }
  for (char *l = s->R; l < s->E;) {
    char *le = (char*)ckLineEnd(l, s->E);
    ckMarkOutside(s, l, le);
    l = le + 1;
  }
}

// which variables are in the struct
static void ckShare(ckSt *s) {
  // the names of one declaration line move together
  for (int c = 0; c < s->nc; ++c) {
    if (!s->ctx[c].mut) continue;
    for (int d = 0; d < s->nc; ++d) if (s->ctx[d].line == s->ctx[c].line) s->ctx[d].mut = 1;
  }
  for (int c = 0; c < s->nc; ++c) {
    if (!s->ctx[c].mut) continue;
    cslId(&s->sh, s->ctx[c].name, s->ctx[c].len, 1);
    s->nShared++;
  }
  for (int v = 0; v < s->nv; ++v) {
    ckVar *x = &s->vars[v];
    int own = x->pop != NULL && !x->assigned;
    x->shared = x->outside || (x->nUse > 1 && !own);
    if (!x->shared) continue;
    cslId(&s->sh, x->name, x->len, 1);
    s->nShared++;
  }
}

static void ckEmitStruct(ckSt *s, sbuf *nb) {
  sAppend(nb, "\n// %s() in %d parts: the variables of more than one part\ntypedef struct {\n",
          s->kind, s->nChunk);
  for (int v = 0; v < s->nv; ++v) {
    if (s->vars[v].shared) sAppend(nb, "  double %.*s;\n", s->vars[v].len, s->vars[v].name);
  }
  for (int c = 0; c < s->nc; ++c) {
    ckCtx *x = &s->ctx[c];
    if (x->mut) sAppend(nb, "  %.*s %.*s;\n", x->typeLen, x->type, x->len, x->name);
  }
  if (s->nShared == 0) sAppend(nb, "  char _none;\n");
  sAppend(nb, "} _rxCk_%s_t;\n", s->kind);
}

// the locals chunk k declares: the variables only it (or a load) feeds
static void ckEmitLocals(ckSt *s, sbuf *nb, int k) {
  for (int v = 0; v < s->nv; ++v) {
    ckVar *x = &s->vars[v];
    if (x->shared || !s->use[(size_t)v * s->nChunk + k]) continue;
    ckPut(nb, (char*)x->decl, x->declLen + 1);
    if (x->pop != NULL) ckPut(nb, (char*)x->pop, (int)(ckLineEnd(x->pop, s->B) - x->pop) + 1);
  }
}

static void ckEmitChunk(ckSt *s, sbuf *nb, int k) {
  sAppend(nb, "static void\n#if defined(__GNUC__) || defined(__clang__)\n__attribute__((noinline%s))\n#endif\n"
          "_rxCk_%s_%d(%.*s", s->hot ? ", hot" : "", s->kind, k, (int)(s->pe - s->ps - 1), s->ps + 1);
  sAppend(nb, ", _rxCk_%s_t *__restrict__ _c", s->kind);
  if (s->hasWas) sAppend(nb, ", int _wasAtEventTime");
  for (int c = 0; c < s->nc; ++c) {
    ckCtx *x = &s->ctx[c];
    if (!x->used || x->mut) continue;
    sAppend(nb, ", %.*s%s%.*s", x->typeLen, x->type, x->type[x->typeLen - 1] == '*' ? "" : " ",
            x->len, x->name);
  }
  sAppend(nb, ")\n{\n");
  ckPut(nb, s->pro, (int)(s->proEnd - s->pro));
  sAppend(nb, "  (void)_ind;\n  (void)_cSub;\n");
  ckEmitLocals(s, nb, k);
  ckRewrite(nb, ckChunkA(s, k), ckChunkB(s, k), &s->sh, "_c->");
  sAppend(nb, "}\n");
}

// a line of the function's own text, before the statements; 1 when it is dropped
static int ckDropped(ckSt *s, sbuf *nb, char *l, char *le) {
  const char *ts, *te, *ns;
  int nl, simple, init, v;
  if (l < s->proEnd) return 0;
  if (ckVarDecl(l, le, &ns, &nl, &init)) {
    if (init && cslId(&s->sh, ns, nl, 0) >= 0) sAppend(nb, "  _s.%.*s = NA_REAL;\n", nl, ns);
    return 1;
  }
  if (ckDecl(l, le, &ts, &te, &ns, &nl, &simple) && (v = cslId(&s->ch, ns, nl, 0)) >= 0 &&
      s->ctx[v].mut) {
    // lives in the struct: keep its initial value
    for (int c = 0; c < s->nc; ++c) {
      ckCtx *x = &s->ctx[c];
      if (x->line == l && x->init != NULL) sAppend(nb, "  _s.%.*s = %.*s;\n", x->len, x->name, x->initLen, x->init);
    }
    return 1;
  }
  if (ckVoidLine(l, le, &ns, &nl)) return 1;
  return ckPopLine(l, le, &ns, &nl) && (v = cslId(&s->vh, ns, nl, 0)) >= 0 &&
    s->vars[v].pop == l && !s->vars[v].shared;
}

static void ckEmitCall(ckSt *s, sbuf *nb, int k) {
  sAppend(nb, "  _rxCk_%s_%d(", s->kind, k);
  for (int i = 0; i < s->nPar; ++i) sAppend(nb, "%s%.*s", i ? ", " : "", s->pl[i], s->pn[i]);
  sAppend(nb, ", &_s");
  if (s->hasWas) sAppend(nb, ", _wasAtEventTime");
  for (int c = 0; c < s->nc; ++c) {
    if (s->ctx[c].used && !s->ctx[c].mut) sAppend(nb, ", %.*s", s->ctx[c].len, s->ctx[c].name);
  }
  sAppend(nb, ");\n");
}

static void ckEmitMain(ckSt *s, sbuf *nb) {
  ckPut(nb, s->T, (int)(s->pro - s->T));
  sAppend(nb, "\n  _rxCk_%s_t _s;\n", s->kind);
  for (char *l = s->pro; l < s->B;) {
    char *le = (char*)ckLineEnd(l, s->B);
    if (!ckDropped(s, nb, l, le)) {
      ckRewrite(nb, l, le, &s->sh, "_s.");
      sAppend(nb, "\n");
    }
    l = le + 1;
  }
  for (int k = 0; k < s->nChunk; ++k) ckEmitCall(s, nb, k);
  ckRewrite(nb, s->R, s->E, &s->sh, "_s.");
}

static void ckInit(ckSt *s, const char *kind, int hot, int fnAt) {
  memset(s, 0, sizeof(ckSt));
  s->kind = kind;
  s->hot = hot;
  s->fnAt = fnAt;
  cslHashInit(&s->vh, 1024);
  cslHashInit(&s->hh, 64);
  cslHashInit(&s->ch, 64);
  cslHashInit(&s->sh, 1024);
  s->nvCap = 256;
  s->ncCap = 32;
  s->vars = (ckVar*)rxMemRalloc(fixed, s->nvCap, sizeof(ckVar));
  s->ctx = (ckCtx*)rxMemRalloc(fixed, s->ncCap, sizeof(ckCtx));
}

// Analyze the function; 0 when it stays as it is
static int ckPlan(ckSt *s, int bodyAt, int endAt) {
  if (!ckLocate(s, s->fnAt, bodyAt, endAt)) return ckDbg(3, s->kind);
  if (!ckDeclared(s)) return ckDbg(10, s->kind);
  // delay() (_rxPast) and a pushed dose (_rxPushDose(); obs() through _obs(): getLag() of
  // the model's alag()) refresh the parameters while the function runs: the values read at its
  // start stay the ones every statement sees
  s->keepLoads = ckHas(s->B, s->R, "_rxDelay") || ckHas(s->B, s->R, "_rxPushDose") ||
    ckHas(s->B, s->R, "_obs(");
  int nCut = ckCuts(s->B, s->R, _ckTarget, &s->cuts);
  if (nCut < 1) return ckDbg(11, s->kind);
  s->nChunk = nCut + 1;
  if (!ckUsage(s)) return ckDbg(12, s->kind);
  ckOutside(s);
  ckShare(s);
  return 1;
}

// option rxode2.chunk.bytes: the bytes of statements in one chunk (0: never cut)
static void ckSetTarget(void) {
  _ckTarget = 24000;
  _ckMin = 240000;
#if defined(__FP_FAST_FMA) && !defined(__clang__)
  // gcc fuses a*b+c across the statements of one function (-ffp-contract=fast) but not
  // across a function call: a cut would change the last bit.  Only an explicit option cuts.
  _ckTarget = 0;
#endif
  SEXP o = Rf_GetOption1(Rf_install("rxode2.chunk.bytes"));
  if (Rf_length(o) != 1) return;
  double d = TYPEOF(o) == REALSXP ? REAL(o)[0] : TYPEOF(o) == INTSXP ? INTEGER(o)[0] : -1.0;
  if (!R_FINITE(d) || d < 0.0 || d > 1e9) return;
  _ckTarget = (int)d;
  _ckMin = 2 * _ckTarget;
}

// A function that is going to be cut: close the block of the key lines at each of the
// offsets `brk` and open a new one, so that the pieces can be moved apart.  A function that
// stays whole keeps the exact text it always had.
static void ckBreakBlocks(cslVec *brk) {
  if (_ckFnAt < 0 || _ckBodyAt < _ckFnAt || _ckEnd < _ckBodyAt || _ckEnd > sbOut.o) return;
  if (_cgKeepAll || _rxgDev || brk->n == 0) return;
  ckSetTarget();
  if (_ckTarget <= 0 || _ckEnd - _ckBodyAt < _ckMin) return;
  static const char brkTxt[] = "  }\n  if (_ch == NULL) {\n";
  sbuf nb;
  sNull(&nb);
  sIni(&nb);
  int cur = _ckFnAt;
  for (int i = 0; i < brk->n; ++i) {
    sAppendN(&nb, sbOut.s + cur, brk->v[i] - cur);
    sAppendN(&nb, brkTxt, (int)sizeof(brkTxt) - 1);
    cur = brk->v[i];
  }
  sAppendN(&nb, sbOut.s + cur, sbOut.o - cur);
  _ckEnd += brk->n * ((int)sizeof(brkTxt) - 1);
  sbOut.o = _ckFnAt;
  sbOut.s[_ckFnAt] = '\0';
  sAppendN(&sbOut, nb.s, nb.o);
  sFree(&nb);
}

// Cut the function written to sbOut since _ckFnAt into chunk functions
static void ckApply(const char *kind, int hot) {
  int fnAt = _ckFnAt, bodyAt = _ckBodyAt, endAt = _ckEnd;
  _ckFnAt = _ckBodyAt = _ckEnd = -1;
  if (fnAt < 0 || bodyAt < fnAt || endAt < bodyAt || endAt > sbOut.o) return;
  // a user C macro can name a model variable the statements never name
  if (_cgKeepAll || _rxgDev) return;
  ckSetTarget();
  if (_ckTarget <= 0 || endAt - bodyAt < _ckMin) return;
  ckSt s;
  ckInit(&s, kind, hot, fnAt);
  if (!ckPlan(&s, bodyAt, endAt)) return;
  sbuf nb;
  sNull(&nb);
  sIni(&nb);
  ckEmitStruct(&s, &nb);
  for (int k = 0; k < s.nChunk; ++k) ckEmitChunk(&s, &nb, k);
  ckEmitMain(&s, &nb);
  sbOut.o = fnAt;
  sbOut.s[fnAt] = '\0';
  sAppendN(&sbOut, nb.s, nb.o);
  sFree(&nb);
}
