## rxPde(): recognizing grid statements and recording gridded variables and boundaries.

## Statement kind: list(kind, op, lhs, rhs) or NULL for a non-assignment.
.rxPdeStatement <- function(e) {
  if (!is.call(e) || !(as.character(e[[1]]) %in% c("=", "<-", "~")) || length(e) != 3L) {
    return(NULL)
  }
  list(op = as.character(e[[1]]), lhs = e[[2]], rhs = e[[3]])
}

## Name of a gridded variable written as C[x], or NULL.
.rxPdeIndexed <- function(e, grids) {
  if (
    is.call(e) &&
      identical(e[[1]], as.name("[")) &&
      length(e) == 3L &&
      is.name(e[[2]]) &&
      is.name(e[[3]]) &&
      is.null(names(e)[3]) &&
      as.character(e[[3]]) %in% names(grids)
  ) {
    return(c(var = as.character(e[[2]]), grid = as.character(e[[3]])))
  }
  NULL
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
      return(c(var = as.character(.f), grid = vars[[as.character(.f)]]))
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
  .v <- ix[["var"]]
  .g <- env$vars[[.v]]
  if (state && !is.null(.g)) {
    .rxPdeStop("'", .v, "' is defined more than once as a gridded state or variable")
  }
  if (!state && .v %in% env$states) {
    .rxPdeStop("'", .v, "' is a gridded state and cannot also be assigned as ", .v, "[", ix[["grid"]], "]")
  }
  if (!is.null(.g) && .g != ix[["grid"]]) {
    .rxPdeStop("'", .v, "' is assigned on grids '", .g, "' and '", ix[["grid"]], "'")
  }
  if (state) {
    env$states <- c(env$states, .v)
  }
  env$vars[[.v]] <- ix[["grid"]]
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

## Check one boundary condition and store it in env$bc.
.rxPdeAddBc <- function(bc, env) {
  .what <- paste0(bc$type, "(", bc$var, ", ", bc$grid, " = ", .rxPdeDeparse(bc$at), ")")
  if (!(bc$var %in% env$states)) {
    .rxPdeStop(.what, ": '", bc$var, "' is not a gridded state (d/dt(", bc$var, "[x]))")
  }
  if (env$vars[[bc$var]] != bc$grid) {
    .rxPdeStop(.what, ": '", bc$var, "' is on grid '", env$vars[[bc$var]], "'")
  }
  .side <- .rxPdeSide(env$grids[[bc$grid]], bc$at, .what)
  .cur <- env$bc[[bc$var]]
  if (is.null(.cur)) {
    .cur <- list()
  }
  if (!is.null(.cur[[.side]])) {
    .rxPdeStop(.what, ": a boundary has only one condition")
  }
  if (bc$type == "value" && .rxPdeUses(bc$rhs, env)) {
    .rxPdeStop(.what, ": a fixed boundary value cannot use gridded values")
  }
  .cur[[.side]] <- list(type = bc$type, rhs = bc$rhs, expr = .rxPdeDeparse(bc$rhs))
  env$bc[[bc$var]] <- .cur
  invisible(env)
}

## Expand gridded values in flux() conditions, once every value() is known.
.rxPdeExpandFlux <- function(env) {
  for (.v in names(env$bc)) {
    for (.side in names(env$bc[[.v]])) {
      .b <- env$bc[[.v]][[.side]]
      if (.b$type == "flux" && .rxPdeUses(.b$rhs, env)) {
        env$bc[[.v]][[.side]]$expr <- .rxPdeDeparse(.rxPdeExpr(.b$rhs, env, NULL))
      }
    }
  }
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
    .rxPdeSym(v, seq_len(env$grids[[env$vars[[v]]]]$n))
  }))
  .clash <- c(
    intersect(.new, unique(unlist(lapply(exprs, .rxPdeAssigned)))),
    intersect(.new, names(env$vars)),
    .new[duplicated(.new)]
  )
  if (length(.clash) > 0L) {
    .rxPdeStop(
      "the expanded grid variable(s) ",
      paste(.clash, collapse = ", "),
      " clash with names already in the model"
    )
  }
  invisible(env)
}
