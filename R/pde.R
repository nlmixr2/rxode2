## Method-of-lines expansion of 1-D and 2-D partial differential equations.
##
## A model that declares `grid(x, from, to, n)` is rewritten, before it is
## parsed, into plain ODE states `C_1 ... C_n` (cell-centered finite volumes of
## width h = (to - from)/n), or `C_i_j` for a state on two grids; see `?rxPde`
## for the syntax.

#' Partial differential equations (method of lines) in rxode2 models
#'
#' A model that declares one or more grids with `grid()` may write partial
#' differential equations on one grid or on two of them; before parsing, they are expanded into
#' ordinary ODE states by the method of lines, so solving, sensitivities and
#' estimation see a normal ODE model.
#'
#' The grid `grid(x, from = 0, to = 1, n = 50)` splits `[from, to]` into `n`
#' cells of width `h = (to - from)/n` (finite volumes) with centers
#' `from + (i - 0.5)*h`.  `from` and `to` may be numbers or expressions of
#' model parameters; `n` must be a positive integer constant or, in a model
#' with `ini()`, the name of a fixed `ini()` value (`nx <- fix(50)`) that
#' `ini(nx = 100)` can change (the size is fixed when the model is built, so
#' passing `nx` to `rxSolve()` does not change it).  The grid name cannot be
#' `t` or `time`.  Supported statements and operators are:
#'
#' - `d/dt(C[x]) = rhs` declares the gridded state `C`, expanded into states
#'   `C_1, ..., C_n`.  Inside `rhs`, `C[x]` (or the bare `C`) is the value in
#'   the current cell and `x` is the cell center.
#' - `C[x](0) = expr` sets the initial condition of every cell (`expr` may use
#'   `x`).
#' - `r[x] <- expr` defines a gridded intermediate variable `r_1, ..., r_n`.
#' - `d2x(C)` is the second derivative (central difference); `dx(C)` is the
#'   first derivative as an upwind finite-volume difference for flow towards
#'   increasing `x`; `dx(C, "forward")` is upwind for flow towards decreasing
#'   `x` and `dx(C, "central")` is a central difference.  For a grid named `a`
#'   these are `d2a()` and `da()`.
#' - `d/dt(C[x, y]) = rhs` declares a state on two grids, expanded into states
#'   `C_i_j` (cell `i` of `x`, cell `j` of `y`, with `i` varying fastest).
#'   `d2x(C)`, `d2y(C)`, `dx(C)` and `dy(C)` act along one grid; `C[x, y](0)`
#'   and `r[x, y] <- expr` work as in one dimension, and a variable on one of
#'   the grids (`r[y]`) may be used in its equations.
#' - `value(C, x = 0) = g` is a fixed-value (Dirichlet) boundary condition at
#'   the boundary `x = 0` (which must be `from` or `to`), used by `d2x()`,
#'   central `dx()` and point values at that edge; an upwind `dx()` uses it
#'   only at its inflow edge.  `g` cannot use gridded values; for a state on
#'   two grids it may use the other grid's coordinate (`value(C, x = 0) =
#'   sin(y)`).
#' - `flux(C, x = 0) = q` adds an inward flux `q` (amount per unit length per
#'   time, or per unit edge length on two grids) through the boundary; the difference operators then use a zero
#'   gradient there.  A boundary without a condition has zero gradient
#'   (no flux).
#' - `integrate(C, x)` is the total over the grid (`h` times the cell sum); its
#'   first argument may be an expression of gridded values.  For a state on
#'   two grids, `integrate(C, x, y)` is the total over both, while
#'   `integrate(C, x)` is a value on `y` (for example `m[y] <- integrate(C,
#'   x)`).
#' - `C[x = 0.5]` is the value at a point, interpolated linearly between cell
#'   centers and the boundary values; on two grids, `C[x = 0.5, y = 1]` is
#'   bilinear and `C[x = 0.5, y]` is the value on the current `y` cell.
#'
#' Doses go to individual cells by their state names (for example
#' `cmt = "C_1"`); a cell holds a concentration, so a dose `amt` adds
#' `amt * h` to `integrate()` (`amt * h_x * h_y` on two grids).
#'
#' @param model model text
#' @return the model text with every grid expanded into ODE states; text
#'   without a `grid()` declaration is returned unchanged
#' @author Matthew L. Fidler
#' @family Model definition
#' @export
#' @examples
#' cat(rxPde("
#'   grid(x, from = 0, to = 1, n = 4)
#'   d/dt(C[x]) = D * d2x(C) - k * C[x]
#'   flux(C, x = 0) = kin
#'   tot = integrate(C, x)
#' "))
rxPde <- function(model) {
  checkmate::assertCharacter(model, any.missing = FALSE)
  .model <- paste(model, collapse = "\n")
  if (!.rxPdeMaybe(.model)) {
    return(.model)
  }
  .rxPdeExpand(.model)
}

## Fast pre-check: only text with a statement starting with grid( is expanded.
.rxPdeMaybe <- function(text) {
  length(text) == 1L &&
    !is.na(text) &&
    grepl("(^|[\n;{])[ \t]*grid[ \t]*[(]", text, perl = TRUE)
}

## Expand model text, or a file name holding one, when it declares a grid.
## Returns NULL when there is nothing to expand.
.rxPdeModelText <- function(model) {
  if (!is.character(model) || length(model) != 1L || is.na(model)) {
    return(NULL)
  }
  .text <- model
  if (!grepl("\n", model, fixed = TRUE) && file.exists(model)) {
    .text <- paste(readLines(model, warn = FALSE), collapse = "\n")
  }
  if (!.rxPdeMaybe(.text)) {
    return(NULL)
  }
  .rxPdeExpand(.text)
}

## Format a number for generated code.
.rxPdeNum <- function(x) {
  format(x, digits = 15, scientific = FALSE, trim = TRUE)
}

.rxPdeDeparse <- function(e) {
  paste(deparse(e, width.cutoff = 500L), collapse = " ")
}

## A numeric constant when `e` has no variables, otherwise the expression.
.rxPdeConst <- function(e) {
  if (is.numeric(e)) {
    return(as.numeric(e))
  }
  if (is.call(e) && length(all.vars(e)) == 0L) {
    .v <- try(eval(e, baseenv()), silent = TRUE)
    if (is.numeric(.v) && length(.v) == 1L) {
      return(as.numeric(.v))
    }
  }
  e
}

.rxPdeGridDef <- function(e) {
  .f <- function(name, from, to, n) NULL
  .mc <- try(match.call(.f, e), silent = TRUE)
  if (inherits(.mc, "try-error")) {
    stop("'grid()' takes (name, from, to, n): ", .rxPdeDeparse(e), call. = FALSE)
  }
  .mc <- as.list(.mc)[-1]
  if (!all(c("name", "from", "to", "n") %in% names(.mc))) {
    stop("'grid()' needs name, from, to and n: ", .rxPdeDeparse(e), call. = FALSE)
  }
  if (!is.name(.mc$name)) {
    stop("the grid name must be a variable name: ", .rxPdeDeparse(e), call. = FALSE)
  }
  .name <- as.character(.mc$name)
  if (.name %in% c("t", "time")) {
    stop("a grid cannot be named '", .name, "'", call. = FALSE)
  }
  .n <- .rxPdeConst(.mc$n)
  if (!is.numeric(.n) || length(.n) != 1L || is.na(.n) || .n < 1 || .n != round(.n)) {
    stop("'n' in grid(", .name, ") must be a positive integer constant or a fixed ini() value", call. = FALSE)
  }
  .from <- .rxPdeConst(.mc$from)
  .to <- .rxPdeConst(.mc$to)
  .num <- is.numeric(.from) && is.numeric(.to)
  if (.num && .to <= .from) {
    stop("grid(", .name, ") needs 'to' > 'from'", call. = FALSE)
  }
  .h <- if (.num) {
    .rxPdeNum((.to - .from) / .n)
  } else {
    paste0("(((", .rxPdeDeparse(.mc$to), ") - (", .rxPdeDeparse(.mc$from), "))/", .n, ")")
  }
  .h2 <- if (.num) {
    .rxPdeNum(((.to - .from) / .n)^2)
  } else {
    paste0("(", .h, ")^2")
  }
  list(name = .name, n = as.integer(.n), from = .from, to = .to, num = .num, h = .h, h2 = .h2)
}

## Text of the center of cell i (i = 0 and n + 1 are the boundaries).
.rxPdeCenter <- function(g, i) {
  if (i == 0L || i == g$n + 1L) {
    .b <- if (i == 0L) g$from else g$to
    return(if (is.numeric(.b)) .rxPdeNum(.b) else paste0("(", .rxPdeDeparse(.b), ")"))
  }
  if (g$num) {
    return(.rxPdeNum(g$from + (i - 0.5) * (g$to - g$from) / g$n))
  }
  paste0("(", .rxPdeDeparse(g$from), " + ", .rxPdeNum(i - 0.5), "*", g$h, ")")
}

## Which boundary ("left"/"right") a value denotes, for grid g.
.rxPdeSide <- function(g, b, what) {
  .b <- .rxPdeConst(b)
  .same <- function(bound) {
    if (is.numeric(.b) && is.numeric(bound)) isTRUE(all.equal(.b, bound)) else identical(.b, bound)
  }
  if (.same(g$from)) {
    return("left")
  }
  if (.same(g$to)) {
    return("right")
  }
  stop(what, ": the boundary must be ", g$name, " = from or ", g$name, " = to of its grid", call. = FALSE)
}

## Statement kind: list(kind, op, lhs, rhs) or NULL for a non-assignment.
.rxPdeStatement <- function(e) {
  if (!is.call(e) || !(as.character(e[[1]]) %in% c("=", "<-", "~")) || length(e) != 3L) {
    return(NULL)
  }
  list(op = as.character(e[[1]]), lhs = e[[2]], rhs = e[[3]])
}

## Gridded variable written as C[x] or C[x, y]: list(var, grid) with the grid
## names in order, or NULL.
.rxPdeIndexed <- function(e, grids) {
  if (!is.call(e) || !identical(e[[1]], as.name("[")) || length(e) < 3L || !is.name(e[[2]])) {
    return(NULL)
  }
  .a <- as.list(e)[-(1:2)]
  if (!is.null(names(.a)) && any(names(.a) != "")) {
    return(NULL)
  }
  if (!all(vapply(.a, is.name, logical(1)))) {
    return(NULL)
  }
  .g <- vapply(.a, as.character, character(1))
  if (!all(.g %in% names(grids))) {
    return(NULL)
  }
  if (anyDuplicated(.g)) {
    stop("a gridded variable cannot repeat a grid: ", .rxPdeDeparse(e), call. = FALSE)
  }
  if (length(.g) > 2L) {
    stop("a gridded variable has at most two grids: ", .rxPdeDeparse(e), call. = FALSE)
  }
  list(var = as.character(e[[2]]), grid = .g)
}

## Gridded state of d/dt(C[x]), or NULL.
.rxPdeDdtLhs <- function(lhs, grids) {
  if (
    is.call(lhs) &&
      identical(lhs[[1]], as.name("/")) &&
      length(lhs) == 3L &&
      identical(lhs[[2]], as.name("d")) &&
      is.call(lhs[[3]]) &&
      identical(lhs[[3]][[1]], as.name("dt")) &&
      length(lhs[[3]]) == 2L
  ) {
    return(.rxPdeIndexed(lhs[[3]][[2]], grids))
  }
  NULL
}

## Gridded state of C[x](0) or C(0), or NULL.
.rxPdeIniLhs <- function(lhs, grids, vars) {
  if (is.call(lhs) && length(lhs) == 2L && is.numeric(lhs[[2]]) && isTRUE(lhs[[2]] == 0)) {
    .f <- lhs[[1]]
    .ix <- .rxPdeIndexed(.f, grids)
    if (!is.null(.ix)) {
      return(.ix)
    }
    if (is.name(.f) && as.character(.f) %in% names(vars)) {
      return(list(var = as.character(.f), grid = vars[[as.character(.f)]]))
    }
  }
  NULL
}

## flux(C, x = b) / value(C, x = b) boundary condition, or NULL.
.rxPdeBcLhs <- function(lhs) {
  if (
    is.call(lhs) &&
      is.name(lhs[[1]]) &&
      as.character(lhs[[1]]) %in% c("flux", "value") &&
      length(lhs) == 3L &&
      is.name(lhs[[2]])
  ) {
    .nm <- names(lhs)
    if (is.null(.nm) || .nm[3] == "") {
      stop(
        "'",
        as.character(lhs[[1]]),
        "()' needs a named boundary, e.g. ",
        as.character(lhs[[1]]),
        "(",
        as.character(lhs[[2]]),
        ", x = 0)",
        call. = FALSE
      )
    }
    return(list(
      type = as.character(lhs[[1]]),
      var = as.character(lhs[[2]]),
      grid = .nm[3],
      at = lhs[[3]]
    ))
  }
  NULL
}

## Name of the cell of `var` with indices `idx` (one per grid, in grid order).
.rxPdeCell <- function(var, idx) {
  paste(c(var, idx), collapse = "_")
}

## Cells of variables on grids `gn` as a matrix, one row per cell, with the
## first grid varying fastest.
.rxPdeCells <- function(gn, env) {
  .n <- lapply(gn, function(g) seq_len(env$grids[[g]]$n))
  names(.n) <- gn
  as.matrix(expand.grid(.n, KEEP.OUT.ATTRS = FALSE))
}

## Expanded boundary condition of `v` on grid `a`, side `side`, of kind
## `type`, along the edge cell given by `ctx` (the indices on its other
## grids), or NULL.
.rxPdeBcAt <- function(env, v, a, side, ctx, type) {
  .b <- env$bc[[v]][[a]][[side]]
  if (is.null(.b) || .b$type != type) {
    return(NULL)
  }
  .other <- setdiff(env$vars[[v]], a)
  .ctx <- if (length(.other) == 0L) NULL else ctx[.other]
  .expr <- if (.rxPdeUses(.b$rhs, env)) .rxPdeDeparse(.rxPdeExpr(.b$rhs, env, .ctx)) else .b$expr
  list(type = .b$type, expr = .expr)
}

## One axis of gridded variable v at cell ctx: the grid, the index along it,
## the symbol of cell k along it, and its fixed-value boundaries there.
.rxPdeAxis <- function(v, env, ctx, a) {
  .idx <- ctx[env$vars[[v]]]
  list(
    g = env$grids[[a]],
    i = ctx[[a]],
    sym = function(k) {
      .c <- .idx
      .c[[a]] <- k
      .rxPdeCell(v, .c)
    },
    bc = list(
      left = .rxPdeBcAt(env, v, a, "left", .idx, "value"),
      right = .rxPdeBcAt(env, v, a, "right", .idx, "value")
    )
  )
}

## Difference stencils along axis `ax` (from .rxPdeAxis()).
.rxPdeD2 <- function(ax) {
  .g <- ax$g
  .n <- .g$n
  .i <- ax$i
  .c <- ax$sym(.i)
  .bc <- ax$bc
  if (.i > 1L && .i < .n) {
    return(paste0("(", ax$sym(.i - 1L), " - 2*", .c, " + ", ax$sym(.i + 1L), ")/", .g$h2))
  }
  ## h * (face gradient) on the right and left faces
  .r <- if (.i < .n) {
    paste0(ax$sym(.i + 1L), " - ", .c)
  } else if (!is.null(.bc$right) && .bc$right$type == "value") {
    paste0("2*((", .bc$right$expr, ") - ", .c, ")")
  } else {
    NULL
  }
  .l <- if (.i > 1L) {
    paste0(.c, " - ", ax$sym(.i - 1L))
  } else if (!is.null(.bc$left) && .bc$left$type == "value") {
    paste0("2*(", .c, " - (", .bc$left$expr, "))")
  } else {
    NULL
  }
  if (is.null(.r) && is.null(.l)) {
    return("0")
  }
  .num <- if (is.null(.l)) {
    paste0("(", .r, ")")
  } else if (is.null(.r)) {
    paste0("(-(", .l, "))")
  } else {
    paste0("((", .r, ") - (", .l, "))")
  }
  paste0(.num, "/", .g$h2)
}

.rxPdeD1 <- function(ax, method) {
  .n <- ax$g$n
  .bcv <- function(side, edge) {
    .b <- ax$bc[[side]]
    if (!is.null(.b) && .b$type == "value") paste0("(", .b$expr, ")") else edge
  }
  ## value on face j + 1/2 (j = 0..n)
  .face <- function(j) {
    if (j == 0L) {
      if (method == "forward") ax$sym(1L) else .bcv("left", ax$sym(1L))
    } else if (j == .n) {
      if (method == "backward") ax$sym(.n) else .bcv("right", ax$sym(.n))
    } else {
      switch(
        method,
        backward = ax$sym(j),
        forward = ax$sym(j + 1L),
        central = paste0("(", ax$sym(j), " + ", ax$sym(j + 1L), ")/2")
      )
    }
  }
  .r <- .face(ax$i)
  .l <- .face(ax$i - 1L)
  if (identical(.r, .l)) {
    return("0")
  }
  paste0("((", .r, ") - (", .l, "))/", ax$g$h)
}

## Interpolation weights of the constant point `at` on grid g: positions k
## (0 and n + 1 are the boundaries, 1..n the cell centers) and weights w.
.rxPdeInterpW <- function(g, at, what) {
  .at <- .rxPdeConst(at)
  if (!is.numeric(.at)) {
    .rxPdeStop(what, ": the point must be a numeric constant")
  }
  if (!g$num) {
    .rxPdeStop(what, ": point values need a grid with numeric 'from' and 'to'")
  }
  if (.at < g$from || .at > g$to) {
    .rxPdeStop(what, ": the point is outside the grid")
  }
  .h <- (g$to - g$from) / g$n
  .pos <- c(g$from, g$from + (seq_len(g$n) - 0.5) * .h, g$to)
  .j <- findInterval(.at, .pos, rightmost.closed = TRUE)
  .w <- (.at - .pos[.j]) / (.pos[.j + 1L] - .pos[.j])
  if (isTRUE(all.equal(.w, 0))) {
    return(list(k = .j - 1L, w = 1))
  }
  if (isTRUE(all.equal(.w, 1))) {
    return(list(k = .j, w = 1))
  }
  list(k = c(.j - 1L, .j), w = c(1 - .w, .w))
}

## Value of `v` at position idx (named by its grids, 0..n + 1 per grid): a
## cell, or a fixed boundary value at an edge; a boundary without one takes
## the nearest cell (zero gradient).  At a corner the first grid of `order`
## with a fixed value wins.
.rxPdeGenVal <- function(v, env, idx, order = env$vars[[v]]) {
  .gn <- env$vars[[v]]
  .clamp <- idx
  for (.a in .gn) {
    .clamp[[.a]] <- min(max(idx[[.a]], 1L), env$grids[[.a]]$n)
  }
  for (.a in order) {
    .k <- idx[[.a]]
    if (.k == 0L || .k == env$grids[[.a]]$n + 1L) {
      ## a corner reads the edge value at the boundary coordinate
      .b <- .rxPdeBcAt(env, v, .a, if (.k == 0L) "left" else "right", idx, "value")
      if (!is.null(.b)) {
        return(paste0("(", .b$expr, ")"))
      }
    }
  }
  .rxPdeCell(v, .clamp[.gn])
}

.rxPdeStop <- function(...) {
  stop(..., call. = FALSE)
}

.rxPdeGridList <- function(gn) {
  paste0("'", gn, "'", collapse = ", ")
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
  .sum <- Reduce(function(a, b) call("+", a, b), .terms)
  call("*", str2lang(.h), call("(", .sum))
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

## Grids and their difference operators.
.rxPdeSetupGrids <- function(env, gridExprs) {
  env$grids <- list()
  env$ops <- list()
  for (.e in gridExprs) {
    .g <- .rxPdeGridDef(.e)
    if (!is.null(env$grids[[.g$name]])) {
      .rxPdeStop("grid '", .g$name, "' is declared twice")
    }
    env$grids[[.g$name]] <- .g
    env$ops[[paste0("d", .g$name)]] <- list(grid = .g$name, order = 1L)
    env$ops[[paste0("d2", .g$name)]] <- list(grid = .g$name, order = 2L)
  }
  invisible(env)
}

## Record a gridded state (d/dt(C[x])) or gridded lhs (r[x] <- ...).
.rxPdeAddVar <- function(env, ix, state) {
  .v <- ix$var
  .g <- env$vars[[.v]]
  .grid <- paste(ix$grid, collapse = ", ")
  if (state && !is.null(.g)) {
    .rxPdeStop("'", .v, "' is defined more than once as a gridded state or variable")
  }
  if (!state && .v %in% env$states) {
    .rxPdeStop("'", .v, "' is a gridded state and cannot also be assigned as ", .v, "[", .grid, "]")
  }
  if (!is.null(.g) && !identical(.g, ix$grid)) {
    .rxPdeStop("'", .v, "' is assigned on grids '", paste(.g, collapse = ", "), "' and '", .grid, "'")
  }
  if (state) {
    env$states <- c(env$states, .v)
  }
  env$vars[[.v]] <- ix$grid
  invisible(env)
}

## Kind of one statement (pass 1); records gridded variables and boundary
## conditions in `env`.
.rxPdeClassify <- function(e, env) {
  .st <- .rxPdeStatement(e)
  if (is.null(.st)) {
    return("")
  }
  .ix <- .rxPdeDdtLhs(.st$lhs, env$grids)
  if (!is.null(.ix)) {
    .rxPdeAddVar(env, .ix, TRUE)
    return("ddt")
  }
  .ix <- .rxPdeIndexed(.st$lhs, env$grids)
  if (!is.null(.ix)) {
    .rxPdeAddVar(env, .ix, FALSE)
    return("lhs")
  }
  .bc <- .rxPdeBcLhs(.st$lhs)
  if (!is.null(.bc)) {
    .bc$rhs <- .st$rhs
    env$bcs[[length(env$bcs) + 1L]] <- .bc
    return("bc")
  }
  ""
}

## Check one boundary condition and store it in env$bc[[var]][[grid]].
.rxPdeAddBc <- function(bc, env) {
  .what <- paste0(bc$type, "(", bc$var, ", ", bc$grid, " = ", .rxPdeDeparse(bc$at), ")")
  if (!(bc$var %in% env$states)) {
    .rxPdeStop(.what, ": '", bc$var, "' is not a gridded state (d/dt(", bc$var, "[x]))")
  }
  .gn <- env$vars[[bc$var]]
  if (!(bc$grid %in% .gn)) {
    .rxPdeStop(.what, ": '", bc$var, "' is on grid ", .rxPdeGridList(.gn))
  }
  .side <- .rxPdeSide(env$grids[[bc$grid]], bc$at, .what)
  if (!is.null(env$bc[[bc$var]][[bc$grid]][[.side]])) {
    .rxPdeStop(.what, ": a boundary has only one condition")
  }
  if (bc$type == "value" && .rxPdeUses(bc$rhs, env, allow = setdiff(.gn, bc$grid))) {
    .rxPdeStop(.what, ": a fixed boundary value cannot use gridded values")
  }
  if (is.null(env$bc[[bc$var]])) {
    env$bc[[bc$var]] <- list()
  }
  if (is.null(env$bc[[bc$var]][[bc$grid]])) {
    env$bc[[bc$var]][[bc$grid]] <- list()
  }
  env$bc[[bc$var]][[bc$grid]][[.side]] <- list(type = bc$type, rhs = bc$rhs, expr = .rxPdeDeparse(bc$rhs))
  invisible(env)
}

## Names a statement assigns (x <- ..., d/dt(x) = ...), including inside
## if/else blocks.
.rxPdeAssigned <- function(e) {
  if (!is.call(e)) {
    return(character(0))
  }
  .st <- .rxPdeStatement(e)
  if (!is.null(.st)) {
    .l <- .st$lhs
    if (is.name(.l)) {
      return(as.character(.l))
    }
    if (
      is.call(.l) &&
        identical(.l[[1]], as.name("/")) &&
        length(.l) == 3L &&
        is.call(.l[[3]]) &&
        length(.l[[3]]) == 2L &&
        is.name(.l[[3]][[2]])
    ) {
      return(as.character(.l[[3]][[2]]))
    }
    return(character(0))
  }
  unlist(lapply(as.list(e)[-1], .rxPdeAssigned))
}

## Expanded names must not clash with names the model assigns or with other
## gridded variables; other references (f(C_1), C_1(0), ...) are allowed.
.rxPdeCheckClash <- function(exprs, env) {
  .new <- unlist(lapply(names(env$vars), function(v) {
    .cells <- .rxPdeCells(env$vars[[v]], env)
    apply(.cells, 1, function(idx) .rxPdeCell(v, idx))
  }))
  .clash <- c(
    intersect(.new, unique(unlist(lapply(exprs, .rxPdeAssigned)))),
    intersect(.new, names(env$vars)),
    .new[duplicated(.new)]
  )
  env$cells <- .new
  if (length(.clash) > 0L) {
    .rxPdeStop(
      "the expanded grid variable(s) ",
      paste(unique(.clash), collapse = ", "),
      " clash with names already in the model"
    )
  }
  invisible(env)
}

## A statement outside the grid equations: kept verbatim unless it uses
## gridded values.
.rxPdeEmitOther <- function(e, src, env) {
  if (!.rxPdeUses(e, env)) {
    return(src)
  }
  .st <- .rxPdeStatement(e)
  if (is.null(.st)) {
    return(.rxPdeDeparse(.rxPdeExpr(e, env, NULL)))
  }
  paste(.rxPdeDeparse(.rxPdeExpr(.st$lhs, env, NULL)), .st$op, .rxPdeDeparse(.rxPdeExpr(.st$rhs, env, NULL)))
}

.rxPdeExpand <- function(text) {
  .exprs <- try(parse(text = text, keep.source = TRUE), silent = TRUE)
  if (inherits(.exprs, "try-error")) {
    .rxPdeStop(
      "a model with grid() must be R syntax to expand its partial differential equations:\n",
      attr(.exprs, "condition")$message
    )
  }
  .src <- vapply(attr(.exprs, "srcref"), function(s) paste(as.character(s), collapse = "\n"), character(1))
  .exprs <- as.list(.exprs)
  .isGrid <- vapply(.exprs, function(e) is.call(e) && identical(e[[1]], as.name("grid")), logical(1))
  if (!any(.isGrid)) {
    return(text)
  }
  .env <- new.env(parent = emptyenv())
  .rxPdeSetupGrids(.env, .exprs[.isGrid])
  .env$vars <- list()
  .env$states <- character(0)
  .env$bcs <- list()
  .env$bc <- list()
  .kind <- rep("grid", length(.exprs))
  .kind[!.isGrid] <- vapply(.exprs[!.isGrid], .rxPdeClassify, character(1), env = .env)
  ## initial conditions can only be recognized once the gridded states are known
  .isIni <- vapply(
    .exprs,
    function(e) {
      .st <- .rxPdeStatement(e)
      !is.null(.st) && !is.null(.rxPdeIniLhs(.st$lhs, .env$grids, .env$vars))
    },
    logical(1)
  )
  .kind[.kind == "" & .isIni] <- "ini"
  for (.bc in .env$bcs) {
    .rxPdeAddBc(.bc, .env)
  }
  .rxPdeCheckClash(.exprs, .env)
  .out <- lapply(seq_along(.exprs), function(k) {
    switch(
      .kind[k],
      grid = character(0),
      bc = character(0),
      ddt = ,
      lhs = ,
      ini = .rxPdeEmitCells(.exprs[[k]], .env, .kind[k]),
      .rxPdeEmitOther(.exprs[[k]], .src[k], .env)
    )
  })
  paste(unlist(.out), collapse = "\n")
}

## Inward boundary fluxes of state v at cell ctx, as text added to its d/dt().
.rxPdeFluxSrc <- function(v, env, ctx) {
  .src <- character(0)
  for (.a in env$vars[[v]]) {
    .g <- env$grids[[.a]]
    for (.side in c("left", "right")) {
      .edge <- if (.side == "left") 1L else .g$n
      if (ctx[[.a]] != .edge) {
        next
      }
      .b <- .rxPdeBcAt(env, v, .a, .side, ctx, "flux")
      if (!is.null(.b)) {
        .src <- c(.src, paste0(" + (", .b$expr, ")/", .g$h))
      }
    }
  }
  .src
}

## Emit the cell statements of a gridded d/dt(), lhs or initial condition.
.rxPdeEmitCells <- function(e, env, kind) {
  .st <- .rxPdeStatement(e)
  .ix <- switch(
    kind,
    ddt = .rxPdeDdtLhs(.st$lhs, env$grids),
    lhs = .rxPdeIndexed(.st$lhs, env$grids),
    ini = .rxPdeIniLhs(.st$lhs, env$grids, env$vars)
  )
  .v <- .ix$var
  if (!is.null(env$vars[[.v]]) && !identical(env$vars[[.v]], .ix$grid)) {
    .rxPdeStop(
      "'",
      .v,
      "' is on grid ",
      .rxPdeGridList(env$vars[[.v]]),
      ", not ",
      .rxPdeGridList(.ix$grid),
      ": ",
      .rxPdeDeparse(.st$lhs)
    )
  }
  .cells <- .rxPdeCells(.ix$grid, env)
  if (is.null(env$vars[[.v]])) {
    ## cells written out by hand must not be another gridded variable's cells
    .new <- apply(.cells, 1, function(idx) .rxPdeCell(.v, idx))
    .clash <- intersect(.new, env$cells)
    if (length(.clash) > 0L) {
      .rxPdeStop(
        "the initial condition ",
        .rxPdeDeparse(.st$lhs),
        " sets ",
        paste(.clash, collapse = ", "),
        ", cells of another gridded variable"
      )
    }
  }
  vapply(
    seq_len(nrow(.cells)),
    function(r) {
      .ctx <- .cells[r, ]
      names(.ctx) <- colnames(.cells)
      .rhs <- .rxPdeDeparse(.rxPdeExpr(.st$rhs, env, .ctx))
      .s <- .rxPdeCell(.v, .ctx)
      if (kind == "ddt") {
        .src <- .rxPdeFluxSrc(.v, env, .ctx)
        if (length(.src) > 0L) {
          .rhs <- paste0("(", .rhs, ")", paste(.src, collapse = ""))
        }
        return(paste0("d/dt(", .s, ") ", .st$op, " ", .rhs))
      }
      if (kind == "ini") {
        return(paste0(.s, "(0) ", .st$op, " ", .rhs))
      }
      paste0(.s, " ", .st$op, " ", .rhs)
    },
    character(1)
  )
}

## Grid name of a model line `grid(name, ...)` (arguments in any order), or
## NULL for any other line.
.rxPdeGridName <- function(line) {
  if (!is.call(line) || !identical(line[[1]], as.name("grid"))) {
    return(NULL)
  }
  .mc <- try(match.call(function(name, from, to, n) NULL, line), silent = TRUE)
  if (inherits(.mc, "try-error") || !is.name(.mc$name)) {
    return(NULL)
  }
  as.character(.mc$name)
}

## TRUE for a model line `grid(name, ...)`.
.rxPdeIsGridLine <- function(line) {
  !is.null(.rxPdeGridName(line))
}

## Line of the model's `grid()` with the same name as the piped one, or -1L to
## append a new grid.
.rxPdeGridModelLine <- function(line, rxui) {
  .name <- .rxPdeGridName(line)
  .w <- which(vapply(
    rxui$lstExpr,
    function(e) identical(.rxPdeGridName(e), .name),
    logical(1)
  ))
  if (length(.w) == 0L) {
    return(-1L)
  }
  .w[1]
}

## Expand the grids of a `{` block of model lines (before code that re-prints
## calls positionally, like .rxPrune()); other blocks are returned unchanged.
.rxPdeExpandBlock <- function(x) {
  .lines <- as.list(x)[-1]
  if (!any(vapply(.lines, .rxPdeIsGridLine, logical(1)))) {
    return(x)
  }
  .txt <- .rxPdeExpand(paste(vapply(.lines, deparse1, character(1)), collapse = "\n"))
  str2lang(paste0("{\n", .txt, "\n}"))
}

## Grid size `n` set by a fixed ini() constant: the model line keeps the
## constant's name in the "rxPdeN" attribute while its `n` holds the value, so
## every model built from the ui sees a number and `ini()` piping can update it.

## The ini() value of the grid size `nm`.
.rxPdeIniN <- function(nm, iniDf) {
  .w <- which(iniDf$name == nm & !is.na(iniDf$ntheta))
  if (length(.w) != 1L) {
    return(NULL)
  }
  if (!isTRUE(iniDf$fix[.w])) {
    stop("the grid size '", nm, "' must be fixed in ini(): ", nm, " <- fix(", iniDf$est[.w], ")", call. = FALSE)
  }
  iniDf$est[.w]
}

## A grid line with its `n` resolved from ini(), or the line unchanged.
.rxPdeIniGridLine <- function(line, iniDf) {
  if (!.rxPdeIsGridLine(line)) {
    return(line)
  }
  .mc <- as.list(match.call(function(name, from, to, n) NULL, line))[-1]
  .nm <- attr(line, "rxPdeN")
  if (is.null(.nm) && is.name(.mc$n)) {
    .nm <- as.character(.mc$n)
  }
  if (is.null(.nm)) {
    return(line)
  }
  .n <- .rxPdeIniN(.nm, iniDf)
  if (is.null(.n)) {
    return(line)
  }
  .mc$n <- .n
  .ret <- .rxPdeGridCall(.mc)
  attr(.ret, "rxPdeN") <- .nm
  .ret
}

## `grid(name, from = , to = , n = )` from matched arguments.
.rxPdeGridCall <- function(mc) {
  as.call(c(list(quote(grid), mc$name), mc[c("from", "to", "n")]))
}

## Resolve the ini() grid sizes of model lines (a list or a `{` call).
.rxPdeIniGrid <- function(lines, iniDf) {
  .block <- is.call(lines) && identical(lines[[1]], quote(`{`))
  .lines <- if (.block) as.list(lines)[-1] else lines
  if (!any(vapply(.lines, .rxPdeIsGridLine, logical(1)))) {
    return(lines)
  }
  if (!is.data.frame(iniDf)) {
    iniDf <- as.data.frame(iniDf)
  }
  .lines <- lapply(.lines, .rxPdeIniGridLine, iniDf = iniDf)
  if (.block) {
    return(as.call(c(list(quote(`{`)), .lines)))
  }
  .lines
}

## Mark the parsed grid lines of `env$lstExpr` whose size came from ini(), by
## grid name, as in the resolved model block `x`.
.rxPdeIniGridTag <- function(env, x) {
  .lines <- as.list(x)[-1]
  .grid <- vapply(
    .lines,
    function(l) {
      .nm <- attr(l, "rxPdeN")
      if (is.null(.nm)) NA_character_ else .rxPdeGridName(l)
    },
    character(1)
  )
  .w <- which(!is.na(.grid))
  if (length(.w) == 0L) {
    return(invisible())
  }
  .size <- setNames(vapply(.lines[.w], attr, character(1), which = "rxPdeN"), .grid[.w])
  .lst <- env$lstExpr
  for (.i in seq_along(.lst)) {
    .g <- .rxPdeGridName(.lst[[.i]])
    if (!is.null(.g) && .g %in% names(.size)) {
      attr(.lst[[.i]], "rxPdeN") <- .size[[.g]]
    }
  }
  env$lstExpr <- .lst
  invisible()
}

## ini() names used as grid sizes in model lines.
.rxPdeIniGridNames <- function(lines) {
  unlist(lapply(lines, function(l) attr(l, "rxPdeN")), use.names = FALSE)
}

## Model lines with ini() grid sizes written by name again (for printing and
## re-parsing the model function).
.rxPdeIniGridRestore <- function(lines) {
  lapply(lines, function(l) {
    .nm <- attr(l, "rxPdeN")
    if (is.null(.nm)) {
      return(l)
    }
    .mc <- as.list(match.call(function(name, from, to, n) NULL, l))[-1]
    .mc$n <- as.name(.nm)
    .rxPdeGridCall(.mc)
  })
}

## TRUE when an ini() grid size of the ui no longer matches its ini() value.
.rxPdeIniGridChanged <- function(rxui) {
  .lines <- if (is.environment(rxui)) get0("lstExpr", envir = rxui, inherits = FALSE)
  if (!is.list(.lines)) {
    return(FALSE)
  }
  for (.l in .lines) {
    if (!is.null(attr(.l, "rxPdeN")) && !identical(.rxPdeIniGridLine(.l, rxui$iniDf), .l)) {
      return(TRUE)
    }
  }
  FALSE
}

## Parse the ui again, in place, when ini() changed a grid size (the states
## change with it).
.rxPdeIniGridRebuild <- function(rxui) {
  if (!.rxPdeIniGridChanged(rxui)) {
    return(invisible())
  }
  .new <- rxUiDecompress(rxui$fun())
  # the ui keeps its own user functions and name
  for (.i in setdiff(ls(envir = .new, all.names = TRUE), c("meta", "modelName"))) {
    assign(.i, get(.i, envir = .new), envir = rxui)
  }
  invisible()
}

## ini() names a grid line uses as its size (tagged or still written by name).
.rxPdeIniGridUsed <- function(lines) {
  unlist(
    lapply(lines, function(l) {
      if (!.rxPdeIsGridLine(l)) {
        return(NULL)
      }
      .nm <- attr(l, "rxPdeN")
      if (!is.null(.nm)) {
        return(.nm)
      }
      .n <- match.call(function(name, from, to, n) NULL, l)$n
      if (is.name(.n)) as.character(.n) else NULL
    }),
    use.names = FALSE
  )
}

## Drop the ini() grid sizes in `before` that no grid line of the ui uses any
## more (eg after piping a grid with a numeric size).
.rxPdeIniGridDrop <- function(rxui, before) {
  for (.v in setdiff(before, .rxPdeIniGridUsed(rxui$lstExpr))) {
    .removeVariableFromIniDf(.v, rxui)
  }
  invisible()
}
