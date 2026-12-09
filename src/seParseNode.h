/*
 * seParseNode.h -- read a parse node: its name, the source text it spans, and
 * whether it is a particular literal.
 *
 * Every grammar in the package answers these the same way; only the parser
 * tables that name the symbols differ, so they are the argument.  What is NOT
 * here is nodeHas(): its memo struct is one field per production, so it is
 * necessarily per grammar (see seFromSEnode.h / rxToSEnode.h).
 */
#ifndef __SE_PARSE_NODE_H__
#define __SE_PARSE_NODE_H__

#include "seFromSEarena.h"
#include "../inst/include/rxMemAlloc.h"

static const char *seNodeNameT(D_ParserTables *t, D_ParseNode *pn) {
  return (const char*) t->symbols[pn->symbol].name;
}

/* the source span the node covers, trimmed of surrounding whitespace; no
   allocation */
static size_t seNodeSpan(D_ParseNode *pn, const char **start) {
  const char *b = pn->start_loc.s, *e = pn->end;
  while (b < e && (*b == ' ' || *b == '\t' || *b == '\n')) b++;
  while (e > b && (e[-1] == ' ' || e[-1] == '\t' || e[-1] == '\n')) e--;
  *start = b;
  return (size_t)(e - b);
}

/* the source text the node spans, trimmed of surrounding whitespace */
static const char *seNodeTextOf(seCtx *ctx, D_ParseNode *pn) {
  const char *b;
  size_t n = seNodeSpan(pn, &b);
  return seDup(ctx, b, n);
}

/* The table index of the production `name`, or -1.  Called once per
   production at init; the walk then compares node->symbol to it. */
static int seProdIdT(D_ParserTables *t, const char *name) {
  unsigned int i;
  for (i = 0; i < t->nsymbols; i++) {
    if (t->symbols[i].kind == D_SYMBOL_NTERM &&
        strcmp(t->symbols[i].name, name) == 0) {
      return (int) i;
    }
  }
  return -1;
}

/* literals are matched on the first character of the symbol name */
static int seIsLitT(D_ParserTables *t, D_ParseNode *pn, char c) {
  return seNodeNameT(t, pn)[0] == c;
}

/* An arg_list is left recursive -- `a, b, c` parses as `((a, b), c)` -- so the
   arguments come out of the tree rightmost first.  Walk down the left spine
   pushing each right-hand argument, then pop, and they land in source order.
   Returns the count, or -1 if there are more arguments than `max` (or than the
   fixed spine depth), which the caller treats as "decline". */
#define SE_ARGS_MAX_DEPTH 32
static int seArgsFlattenT(D_ParserTables *t, D_ParseNode *pn,
                          D_ParseNode **args, int max) {
  /* the spine stack: fixed for the usual small calls, else as long as `max` */
  D_ParseNode *stack0[SE_ARGS_MAX_DEPTH];
  int cap = max > SE_ARGS_MAX_DEPTH ? max : SE_ARGS_MAX_DEPTH;
  D_ParseNode **stack = cap > SE_ARGS_MAX_DEPTH ?
    (D_ParseNode **) rxMemMalloc(fixed, sizeof(D_ParseNode *) * (size_t) cap) : stack0;
  int top = 0, n = 0;
  if (stack == NULL) return -1;
  for (;;) {
    if (d_get_number_of_children(pn) == 3 &&
        seIsLitT(t, d_get_child(pn, 1), ',')) {
      if (top >= cap) { n = -1; break; }
      stack[top++] = d_get_child(pn, 2);
      pn = d_get_child(pn, 0);
      continue;
    }
    break;
  }
  if (n == 0) {
    if (n >= max) n = -1;
    else {
      args[n++] = pn;             /* leftmost */
      while (top > 0) {
        if (n >= max) { n = -1; break; }
        args[n++] = stack[--top];
      }
    }
  }
  if (stack != stack0) free(stack);
  return n;
}

/* the number of arguments in an arg_list (its left spine plus one) */
static int seArgsCountT(D_ParserTables *t, D_ParseNode *pn) {
  int n = 1;
  while (d_get_number_of_children(pn) == 3 && seIsLitT(t, d_get_child(pn, 1), ',')) {
    n++;
    pn = d_get_child(pn, 0);
  }
  return n;
}

#endif /* __SE_PARSE_NODE_H__ */
