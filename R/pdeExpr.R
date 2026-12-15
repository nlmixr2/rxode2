## rxPde(): expanding expressions of gridded values into cell expressions.

.rxPdeStop <- function(...) {
  stop(..., call. = FALSE)
}

## A gridded variable or grid coordinate written as a bare name.
.rxPdeExprName <- function(e, env, ctx) {
  .s <- as.character(e)
  if (.s %in% names(env$vars)) {
    .g <- env$vars[[.s]]
    if (is.null(ctx) || ctx$grid != .g) {
      .rxPdeStop(
        "'",
        .s,
        "' is defined on grid '",
        .g,
        "'; use ",
        .s,
        "[",
        .g,
        " = value] or integrate(",
        .s,
        ", ",
        .g,
        ") here"
      )
    }
    return(as.name(.rxPdeSym(.s, ctx$i)))
  }
  if (.s %in% names(env$grids)) {
    if (is.null(ctx) || ctx$grid != .s) {
      .rxPdeStop("the grid coordinate '", .s, "' is only defined in an equation on that grid")
    }
    return(str2lang(.rxPdeCenter(env$grids[[.s]], ctx$i)))
  }
  e
}

## C[x] or C[x = value]
.rxPdeExprIndex <- function(e, env, ctx) {
  .v <- as.character(e[[2]])
  .g <- env$vars[[.v]]
  .nm <- names(e)[3]
  if (!is.null(.nm) && .nm != "") {
    if (.nm != .g) {
      .rxPdeStop("'", .v, "' is on grid '", .g, "', not '", .nm, "'")
    }
    return(str2lang(.rxPdeInterp(.v, env$grids[[.g]], e[[3]], env$bc[[.v]], .rxPdeDeparse(e))))
  }
  if (!identical(e[[3]], as.name(.g))) {
    .rxPdeStop("'", .v, "' is indexed as ", .v, "[", .g, "] or ", .v, "[", .g, " = value]")
  }
  .rxPdeExprName(e[[2]], env, ctx)
}

## integrate(expr, x)
.rxPdeExprIntegrate <- function(e, env) {
  if (length(e) != 3L || !is.name(e[[3]]) || !(as.character(e[[3]]) %in% names(env$grids))) {
    .rxPdeStop("use integrate(expr, <grid>): ", .rxPdeDeparse(e))
  }
  .g <- env$grids[[as.character(e[[3]])]]
  .terms <- vapply(
    seq_len(.g$n),
    function(i) {
      .rxPdeDeparse(.rxPdeExpr(e[[2]], env, list(grid = .g$name, i = i)))
    },
    character(1)
  )
  str2lang(paste0(.g$h, "*(", .rxPdeSum(.terms), ")"))
}

## Sum of term texts, grouped in parenthesized chunks of at most `chunk` terms
## (recursively) so the parsed expression stays shallow for deparse().
.rxPdeSum <- function(terms, chunk = 256L) {
  while (length(terms) > chunk) {
    .grp <- split(terms, ceiling(seq_along(terms) / chunk))
    terms <- vapply(.grp, function(t) paste0("(", paste(t, collapse = " + "), ")"), character(1), USE.NAMES = FALSE)
  }
  paste(terms, collapse = " + ")
}

## Method of a first-derivative operator call.
.rxPdeD1Method <- function(e, fn) {
  if (length(e) == 2L) {
    return("backward")
  }
  .method <- e[[3]]
  if (length(e) > 3L || !is.character(.method) || !(.method %in% c("backward", "forward", "central"))) {
    .rxPdeStop("use ", fn, "(<variable>) or ", fn, "(<variable>, \"backward\"|\"forward\"|\"central\")")
  }
  .method
}

## dx(C) / d2x(C)
.rxPdeExprOp <- function(e, env, ctx, fn, op) {
  if (length(e) < 2L || !is.name(e[[2]]) || !(as.character(e[[2]]) %in% names(env$vars))) {
    .rxPdeStop("'", fn, "()' needs a variable on grid '", op$grid, "': ", .rxPdeDeparse(e))
  }
  .v <- as.character(e[[2]])
  if (env$vars[[.v]] != op$grid) {
    .rxPdeStop("'", .v, "' is not on grid '", op$grid, "'")
  }
  if (is.null(ctx) || ctx$grid != op$grid) {
    .rxPdeStop("'", fn, "()' is only defined in an equation on grid '", op$grid, "'")
  }
  .g <- env$grids[[op$grid]]
  if (op$order == 2L) {
    if (length(e) != 2L) {
      .rxPdeStop("'", fn, "()' takes one argument")
    }
    return(str2lang(.rxPdeD2(.v, .g, ctx$i, env$bc[[.v]])))
  }
  str2lang(.rxPdeD1(.v, .g, ctx$i, env$bc[[.v]], .rxPdeD1Method(e, fn)))
}

## Expand an expression.  `ctx` is NULL outside a gridded equation, or
## list(grid = <grid name>, i = <cell>) inside one.
.rxPdeExpr <- function(e, env, ctx) {
  if (is.name(e)) {
    return(.rxPdeExprName(e, env, ctx))
  }
  if (!is.call(e)) {
    return(e)
  }
  .fn <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  if (.fn == "[" && length(e) == 3L && is.name(e[[2]]) && as.character(e[[2]]) %in% names(env$vars)) {
    return(.rxPdeExprIndex(e, env, ctx))
  }
  if (.fn == "integrate") {
    return(.rxPdeExprIntegrate(e, env))
  }
  .op <- env$ops[[.fn]]
  if (!is.null(.op)) {
    return(.rxPdeExprOp(e, env, ctx, .fn, .op))
  }
  .args <- as.list(e)
  for (.j in seq_along(.args)[-1]) {
    if (!identical(.args[[.j]], quote(expr = )) && !is.null(.args[[.j]])) {
      .args[.j] <- list(.rxPdeExpr(.args[[.j]], env, ctx))
    }
  }
  as.call(.args)
}

## TRUE when expression `e` uses anything that needs expanding.
.rxPdeUses <- function(e, env) {
  .n <- all.names(e)
  any(.n %in% c(names(env$vars), names(env$grids), names(env$ops), "integrate"))
}
