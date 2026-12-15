## rxPde(): recording a model's grids, gridded variables and boundaries, and checking expanded names for clashes.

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

