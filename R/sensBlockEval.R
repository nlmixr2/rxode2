## Evaluates the d/dt() lines of a model in R, for the check of the block form
## (.rxSensBlockForm()).

## The C names in a normalized model, and R's functions that do not work element by element
.rxEvalVecFun <- list(
  Rx_pow = function(x, y) x^y,
  Rx_pow_di = function(x, y) x^y,
  R_pow = function(x, y) x^y,
  R_pow_di = function(x, y) x^y,
  pow = function(x, y) x^y,
  fabs = function(x) abs(x),
  max = function(...) pmax(...),
  min = function(...) pmin(...),
  sum = function(...) Reduce(`+`, list(...)),
  prod = function(...) Reduce(`*`, list(...)),
  `&&` = function(e1, e2) e1 & e2,
  `||` = function(e1, e2) e1 | e2,
  # away from its switch, like the smoothed steps of .rxEvalDdt()'s tanh()
  abs1 = function(x) abs(x),
  dabs = function(x) sign(x),
  dabs1 = function(x) sign(x),
  dabs2 = function(x) 0 * x,
  # a derivative read back, or a loop: not evaluated
  dt = function(...) stop("not evaluated"),
  `while` = function(...) stop("not evaluated")
)

#' Is this the argument of the `tanh()` that smooths a step?
#'
#' The derivatives of comparisons are written with `tanh(k*(a - b))`
#' (`.rxD$rxGt` and the like, `k` is `.rxD$..k`); any other `tanh()` is the
#' model's own.
#'
#' @param e expression
#' @param def environment with the expressions of the `rx_expr_` temporaries
#' @param depth temporaries that may still be followed
#' @return logical; `TRUE` when every term but the constants has the factor `k`
#' @noRd
.rxIsStepArg <- function(e, def, depth = 20L) {
  if (is.numeric(e)) {
    return(isTRUE(e == .rxD$..k))
  }
  if (is.name(e)) {
    .e <- def[[as.character(e)]]
    return(depth > 0L && !is.null(.e) && .rxIsStepArg(.e, def, depth - 1L))
  }
  .op <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
  if (length(e) == 2L) {
    return(.op %in% c("(", "-", "+") && .rxIsStepArg(e[[2L]], def, depth))
  }
  switch(
    .op,
    `*` = .rxIsStepArg(e[[2L]], def, depth) || .rxIsStepArg(e[[3L]], def, depth),
    `+` = ,
    `-` = {
      .term <- Filter(Negate(is.numeric), as.list(e)[-1L])
      length(.term) > 0L && all(vapply(.term, .rxIsStepArg, logical(1), def = def, depth = depth))
    },
    FALSE
  )
}

#' A comparison that can be taken the other way round
#'
#' The key is the distance of the two sides, so that `a > b`, `b < a` and
#' `a <= b` have the same one and turn round together.
#'
#' @param op the operator
#' @param side as in `.rxEvalDdt()`
#' @return function of the two sides
#' @noRd
.rxCompareFun <- function(op, side) {
  .op <- get(op, envir = baseenv())
  .eq <- op %in% c("==", "!=")
  function(e1, e2) {
    .key <- if (is.numeric(e1) && is.numeric(e2)) {
      format(abs(e1[1L] - e2[1L]), digits = 10L)
    } else {
      paste(sort(c(as.character(e1[1L]), as.character(e2[1L]))), collapse = " ")
    }
    .key <- paste(if (.eq) "==" else ">", .key)
    assign(.key, TRUE, envir = side$seen)
    .ret <- .op(e1, e2)
    if (.key %in% side$flip) !.ret else .ret
  }
}

#' Right-hand sides of the d/dt() lines on vectors of states
#'
#' @param st statements of the model, from `.rxSensBlockBranches()`
#' @param state state names
#' @param x matrix of the states' values, one row per state; the first two
#'   columns differ in the sensitivities only
#' @param side list: `branch`, the branch each `if` and `ifelse()` takes, by its
#'   number; `flip`, the keys of the comparisons that are taken the other way
#'   round; and `seen`, an environment that receives the keys of all of them
#' @param range range of the values the parameters, covariates and times take
#' @return matrix like `x`, or `NULL` when a state has no equation
#' @noRd
.rxEvalDdt <- function(st, state, x, side, range) {
  .fun <- list2env(.rxEvalVecFun, parent = asNamespace("rxode2"))
  .fun$ifelse <- function(test, yes, no) if (side$branch[test]) yes else no
  for (.f in .rxCompareOps) {
    assign(.f, .rxCompareFun(.f, side), envir = .fun)
  }
  # a smoothed step is taken away from its switch, where both sides of an identity mean the same (sign() has the
  # derivative 1 - tanh(x)^2 = 0 too); it never reads a sensitivity
  .def <- new.env(parent = emptyenv())
  .fun$tanh <- function(x) {
    if (.rxIsStepArg(substitute(x), .def) && (length(x) < 2L || isTRUE(x[1L] == x[2L]))) sign(x) else base::tanh(x)
  }
  .const <- new.env(parent = emptyenv())
  # functions whose value does not follow the current state: a number of their own while the states move
  for (.f in c(.rxToSEDualVarFunction, "delay", "crossTime", "crossDot", "crossBefore")) {
    assign(
      .f,
      eval(bquote(function(...) .value(paste(.(.f), deparse1(substitute(list(...))))))),
      envir = .fun
    )
  }
  .i <- 3L * nrow(x)
  .value <- function(key) {
    if (is.null(.const[[key]])) {
      .i <<- .i + 1L
      assign(key, .rxSensBlockNum(.i, range), envir = .const)
    }
    .const[[key]]
  }
  .env <- new.env(parent = .fun)
  for (.v in setdiff(all.vars(as.call(c(quote(`{`), st))), state)) {
    # THETA[], ETA[] and the like are vectors
    assign(.v, .value(.v), envir = .env)
  }
  for (.v in intersect(c("THETA", "ETA"), ls(.env))) {
    assign(.v, .rxSensBlockNum(nrow(x) * 5 + match(.v, c("THETA", "ETA")) * 1e4 + seq_len(5000), range), envir = .env)
  }
  for (.k in seq_along(state)) {
    assign(state[.k], x[.k, ], envir = .env)
  }
  .ddt <- new.env(parent = emptyenv())
  .run <- function(s) {
    if (!is.call(s)) {
      return(invisible(NULL))
    }
    .op <- as.character(s[[1L]])[1L]
    if (.op == "{") {
      for (.s in as.list(s)[-1L]) {
        .run(.s)
      }
    } else if (.op == "if") {
      if (side$branch[s[[2L]]]) {
        .run(s[[3L]])
      } else if (length(s) == 4L) {
        .run(s[[4L]])
      }
    } else if (.op == "while") {
      stop("not evaluated")
    } else if (.op %in% c("=", "<-", "~") && length(s) == 3L) {
      if (is.name(s[[2L]])) {
        if (startsWith(as.character(s[[2L]]), "rx_expr_")) {
          assign(as.character(s[[2L]]), s[[3L]], envir = .def)
        }
        # one that cannot be evaluated matters only to an equation that reads it, which then is not finite
        assign(as.character(s[[2L]]), tryCatch(eval(s[[3L]], .env), error = function(e) NULL), envir = .env)
      } else if (.rxIsDdtLhs(s[[2L]])) {
        assign(as.character(s[[2L]][[3L]][[2L]]), eval(s[[3L]], .env), envir = .ddt)
      }
    }
    invisible(NULL)
  }
  for (.s in st) {
    .run(.s)
  }
  if (!all(state %in% ls(.ddt, all.names = TRUE))) {
    return(NULL)
  }
  .n <- ncol(x)
  t(vapply(state, function(s) rep_len(as.numeric(.ddt[[s]]), .n), numeric(.n)))
}
