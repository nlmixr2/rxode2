## Expansion of model expressions on grids (gridded names, indexing,
## integrate() and difference operators), for R/pde.R.

.rxPdeStop <- function(...) {
  stop(..., call. = FALSE)
}

## A gridded variable or grid coordinate written as a bare name.
.rxPdeExprName <- function(e, env, ctx) {
  .s <- as.character(e)
  if (.s %in% names(env$vars)) {
    .g <- env$vars[[.s]]
    if (!all(.g %in% names(ctx))) {
      .rxPdeStop(
        "'",
        .s,
        "' is defined on grid",
        if (length(.g) > 1L) "s",
        " ",
        .rxPdeGridList(.g),
        "; use ",
        .s,
        "[",
        paste0(.g, " = value", collapse = ", "),
        "] or integrate(",
        .s,
        ", ",
        paste(.g, collapse = ", "),
        ") here"
      )
    }
    return(as.name(.rxPdeCell(.s, ctx[.g])))
  }
  if (.s %in% names(env$grids)) {
    if (!(.s %in% names(ctx))) {
      .rxPdeStop("the grid coordinate '", .s, "' is only defined in an equation on that grid")
    }
    return(str2lang(.rxPdeCenter(env$grids[[.s]], ctx[[.s]])))
  }
  e
}

## C[x], C[x = value], C[x, y], C[x = value, y], ...
.rxPdeExprIndex <- function(e, env, ctx) {
  .v <- as.character(e[[2]])
  .gn <- env$vars[[.v]]
  .a <- as.list(e)[-(1:2)]
  .nm <- names(.a)
  if (is.null(.nm)) {
    .nm <- rep("", length(.a))
  }
  .usage <- paste0(
    "'",
    .v,
    "' is indexed as ",
    .v,
    "[",
    paste(.gn, collapse = ", "),
    "] or with values like ",
    .v,
    "[",
    .gn[1],
    " = value]"
  )
  .point <- list()
  .cur <- character(0)
  for (.k in seq_along(.a)) {
    if (.nm[.k] != "") {
      if (!(.nm[.k] %in% .gn)) {
        .rxPdeStop("'", .v, "' is on grid ", .rxPdeGridList(.gn), ", not '", .nm[.k], "'")
      }
      if (.nm[.k] %in% names(.point)) {
        .rxPdeStop(.usage)
      }
      .point[.nm[.k]] <- list(.a[[.k]])
    } else if (is.name(.a[[.k]]) && as.character(.a[[.k]]) %in% .gn) {
      .cur <- c(.cur, as.character(.a[[.k]]))
    } else {
      .rxPdeStop(.usage)
    }
  }
  .all <- c(.cur, names(.point))
  if (anyDuplicated(.all) || !setequal(.all, .gn)) {
    .rxPdeStop(.usage)
  }
  if (length(.point) == 0L) {
    return(.rxPdeExprName(e[[2]], env, ctx))
  }
  if (!all(.cur %in% names(ctx))) {
    .rxPdeStop("'", .rxPdeDeparse(e), "' is only defined in an equation on grid ", .rxPdeGridList(.cur))
  }
  ## one list(k, w) per grid; the product gives the interpolation terms
  .what <- .rxPdeDeparse(e)
  .ax <- lapply(.gn, function(g) {
    if (g %in% .cur) list(k = ctx[[g]], w = 1) else .rxPdeInterpW(env$grids[[g]], .point[[g]], .what)
  })
  names(.ax) <- .gn
  ## a point on an edge keeps that edge's value at the corners
  .order <- .gn[order(vapply(.ax, function(x) length(x$k) != 1L, logical(1)))]
  .ki <- as.matrix(expand.grid(lapply(.ax, function(x) seq_along(x$k)), KEEP.OUT.ATTRS = FALSE))
  .terms <- vapply(
    seq_len(nrow(.ki)),
    function(r) {
      .idx <- vapply(.gn, function(g) as.integer(.ax[[g]]$k[.ki[r, g]]), integer(1))
      .w <- prod(vapply(.gn, function(g) .ax[[g]]$w[.ki[r, g]], numeric(1)))
      .val <- .rxPdeGenVal(.v, env, .idx, .order)
      if (nrow(.ki) == 1L) .val else paste0(.rxPdeNum(.w), "*", .val)
    },
    character(1)
  )
  if (length(.terms) == 1L) {
    return(str2lang(.terms))
  }
  str2lang(paste0("(", paste(.terms, collapse = " + "), ")"))
}

## integrate(expr, x) or integrate(expr, x, y)
.rxPdeExprIntegrate <- function(e, env, ctx) {
  .a <- as.list(e)[-(1:2)]
  .ok <- length(e) >= 3L &&
    all(vapply(.a, function(x) is.name(x) && as.character(x) %in% names(env$grids), logical(1)))
  if (!.ok) {
    .rxPdeStop("use integrate(expr, <grid>) or integrate(expr, <grid>, <grid>): ", .rxPdeDeparse(e))
  }
  .gn <- vapply(.a, as.character, character(1))
  if (anyDuplicated(.gn)) {
    .rxPdeStop("integrate() over a grid more than once: ", .rxPdeDeparse(e))
  }
  .cells <- .rxPdeCells(.gn, env)
  .terms <- lapply(
    seq_len(nrow(.cells)),
    function(r) {
      .c <- ctx
      .c[.gn] <- .cells[r, .gn]
      .rxPdeExpr(e[[2]], env, .c)
    }
  )
  .gs <- env$grids[.gn]
  .h <- if (all(vapply(.gs, function(g) g$num, logical(1)))) {
    .rxPdeNum(prod(vapply(.gs, function(g) (g$to - g$from) / g$n, numeric(1))))
  } else {
    paste(vapply(.gs, function(g) g$h, character(1)), collapse = "*")
  }
  ## a call, not pasted text, so deparse() keeps each term's precedence
  call("*", str2lang(.h), call("(", .rxPdeSum(.terms)))
}

## Sum of term calls as a call tree grouped in parenthesized chunks of at
## most `chunk` terms (recursively), so deparse() stays shallow on large grids.
.rxPdeSum <- function(terms, chunk = 256L) {
  .add <- function(x) Reduce(function(a, b) call("+", a, b), x)
  while (length(terms) > chunk) {
    .grp <- split(terms, ceiling(seq_along(terms) / chunk))
    terms <- lapply(.grp, function(t) call("(", .add(t)))
  }
  .add(terms)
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
  .gn <- env$vars[[.v]]
  if (!(op$grid %in% .gn)) {
    .rxPdeStop("'", .v, "' is not on grid '", op$grid, "'")
  }
  if (!all(.gn %in% names(ctx))) {
    .rxPdeStop("'", fn, "()' is only defined in an equation on grid ", .rxPdeGridList(.gn))
  }
  .ax <- .rxPdeAxis(.v, env, ctx, op$grid)
  if (op$order == 2L) {
    if (length(e) != 2L) {
      .rxPdeStop("'", fn, "()' takes one argument")
    }
    return(str2lang(.rxPdeD2(.ax)))
  }
  str2lang(.rxPdeD1(.ax, .rxPdeD1Method(e, fn)))
}

## Expand an expression.  `ctx` is NULL outside a gridded equation, or the
## cell indices named by grid inside one.
.rxPdeExpr <- function(e, env, ctx) {
  if (is.name(e)) {
    return(.rxPdeExprName(e, env, ctx))
  }
  if (!is.call(e)) {
    return(e)
  }
  .fn <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  if (.fn == "[" && length(e) >= 3L && is.name(e[[2]]) && as.character(e[[2]]) %in% names(env$vars)) {
    return(.rxPdeExprIndex(e, env, ctx))
  }
  if (.fn == "integrate") {
    return(.rxPdeExprIntegrate(e, env, ctx))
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

## TRUE when expression `e` uses anything that needs expanding, other than
## the grid coordinates in `allow`.
.rxPdeUses <- function(e, env, allow = character(0)) {
  .n <- all.names(e)
  .allow <- setdiff(allow, names(env$vars))
  any(.n %in% setdiff(c(names(env$vars), names(env$grids), names(env$ops), "integrate"), .allow))
}

