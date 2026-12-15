## Method-of-lines expansion of 1-D partial differential equations.
##
## A model that declares `grid(x, from, to, n)` is rewritten, before it is
## parsed, into plain ODE states `C_1 ... C_n` (cell-centered finite volumes of
## width h = (to - from)/n); see `?rxPde` for the syntax.

#' Partial differential equations (method of lines) in rxode2 models
#'
#' A model that declares a one-dimensional grid with `grid()` may write
#' partial differential equations on it; before parsing, they are expanded into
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
#' - `value(C, x = 0) = g` is a fixed-value (Dirichlet) boundary condition at
#'   the boundary `x = 0` (which must be `from` or `to`), used by `d2x()`,
#'   central `dx()` and point values at that edge; an upwind `dx()` uses it
#'   only at its inflow edge.  `g` cannot use gridded values.
#' - `flux(C, x = 0) = q` adds an inward flux `q` (amount per unit length per
#'   time) through the boundary; the difference operators then use a zero
#'   gradient there.  A boundary without a condition has zero gradient
#'   (no flux).
#' - `integrate(C, x)` is the total over the grid (`h` times the cell sum); its
#'   first argument may be an expression of gridded values.
#' - `C[x = 0.5]` is the value at a point, interpolated linearly between cell
#'   centers and the boundary values.
#'
#' Doses go to individual cells by their state names (for example
#' `cmt = "C_1"`); a cell holds a concentration, so a dose `amt` adds
#' `amt * h` to `integrate()`.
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
  .rxPdeExpandFlux(.env)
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

## Emit the n cell statements of a gridded d/dt(), lhs or initial condition.
.rxPdeEmitCells <- function(e, env, kind) {
  .st <- .rxPdeStatement(e)
  .ix <- switch(
    kind,
    ddt = .rxPdeDdtLhs(.st$lhs, env$grids),
    lhs = .rxPdeIndexed(.st$lhs, env$grids),
    ini = .rxPdeIniLhs(.st$lhs, env$grids, env$vars)
  )
  .v <- .ix[["var"]]
  .g <- env$grids[[.ix[["grid"]]]]
  .bc <- env$bc[[.v]]
  vapply(
    seq_len(.g$n),
    function(i) {
      .rhs <- .rxPdeDeparse(.rxPdeExpr(.st$rhs, env, list(grid = .g$name, i = i)))
      .s <- .rxPdeSym(.v, i)
      if (kind == "ddt") {
        .src <- character(0)
        if (i == 1L && !is.null(.bc$left) && .bc$left$type == "flux") {
          .src <- c(.src, paste0(" + (", .bc$left$expr, ")/", .g$h))
        }
        if (i == .g$n && !is.null(.bc$right) && .bc$right$type == "flux") {
          .src <- c(.src, paste0(" + (", .bc$right$expr, ")/", .g$h))
        }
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
