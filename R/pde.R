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


.rxPdeStop <- function(...) {
  stop(..., call. = FALSE)
}

.rxPdeGridList <- function(gn) {
  paste0("'", gn, "'", collapse = ", ")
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
