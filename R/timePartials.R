#' Every call of the functions `fns` in a symengine expression
#'
#' @param e symengine expression.
#' @param fns function names.
#' @param acc the calls found so far, named by their text.
#' @return `acc` with the outermost calls of `e` added.
#' @noRd
.rxSeCalls <- function(e, fns, acc = list()) {
  if (is.numeric(e)) {
    return(acc)
  }
  if (symengine::get_type(e) == "FunctionSymbol") {
    .nm <- as.character(e)
    if (sub("\\(.*$", "", .nm) %in% fns) {
      acc[[.nm]] <- e
      return(acc)
    }
  }
  .a <- symengine::get_args(e)
  for (.i in seq_along(.a)) {
    acc <- .rxSeCalls(.a[[.i]], fns, acc)
  }
  acc
}

# comparisons and logicals as rxToSE() writes them: constant between two switches
.rxTimeCmp <- c("rxGt", "rxLt", "rxGeq", "rxLeq", "rxEq", "rxNeq", "rxAnd", "rxOr", "rxNot")

# step functions, constant between two jumps as well
.rxTimeStep <- c("floor", "ceil", "ceiling", "round", "trunc", "sign")

# the functions of the dose history (tad() and tafd() load as t - tlast() and t - tfirst())
.rxTimeHist <- c("tlast", "tfirst", "tad0", "tafd0", "tlast0", "tfirst0")

#' Functions of the time that symengine cannot differentiate, written with ones it can
#'
#' `ifelse(c, a, b)` is `c a + (1 - c) b`, `a %% b` is `a - b trunc(a / b)` and `abs(a)` is `a` or `-a`.
#' @noRd
.rxTimeRewrite <- function(e) {
  .a <- symengine::Symbol("rx_tpA_")
  .b <- symengine::Symbol("rx_tpB_")
  # (filled in by substitution: the text of a number has fewer digits than the number)
  .fill <- function(.t, .x) {
    .t <- symengine::subs(symengine::S(.t), .a, .x[[1L]])
    if (length(.x) > 1L) symengine::subs(.t, .b, .x[[2L]]) else .t
  }
  repeat {
    .c <- .rxSeCalls(e, c("ifelse", "rxMod", "abs0", "abs"))
    if (length(.c) == 0L) {
      return(e)
    }
    .x <- symengine::get_args(.c[[1L]])
    .x <- lapply(seq_along(.x), function(.i) .x[[.i]])
    .to <- switch(
      sub("\\(.*$", "", names(.c)[1L]),
      ifelse = .x[[1L]] * .x[[2L]] + (1 - .x[[1L]]) * .x[[3L]],
      rxMod = .x[[1L]] - .x[[2L]] * .fill("trunc(rx_tpA_/rx_tpB_)", .x),
      (2 * .fill("rxGt(rx_tpA_, 0)", .x) - 1) * .x[[1L]]
    )
    e <- symengine::subs(e, .c[[1L]], .to)
  }
}

#' Placeholders for the calls of some functions
#'
#' @param e symengine expression.
#' @param fns function names.
#' @param prefix start of the placeholders' names.
#' @return list: `e`, the calls `call` (the longest first: one may contain another) and
#'   their placeholders `ph`.
#' @noRd
.rxTimeHold <- function(e, fns, prefix) {
  .c <- .rxSeCalls(e, fns)
  .c <- .c[order(-nchar(names(.c)))]
  .p <- lapply(seq_along(.c), function(.i) symengine::Symbol(sprintf("%s%d_", prefix, .i)))
  for (.i in seq_along(.c)) {
    e <- symengine::subs(e, .c[[.i]], .p[[.i]])
  }
  list(e = e, call = .c, ph = .p)
}

#' The calls back for their placeholders
#' @noRd
.rxTimeRelease <- function(e, hold) {
  for (.i in rev(seq_along(hold$call))) {
    e <- symengine::subs(e, hold$ph[[.i]], hold$call[[.i]])
  }
  e
}

#' Time derivatives of a model expression, without a step size
#'
#' The first `order` derivatives in time of a dosing modifier (`f()`, `alag()`,
#' `rate()`, `dur()`) or of a right-hand side.  A comparison and a step function
#' (`floor()`, ...) are constant between two jumps, and so is a covariate: an interpolated
#' one adds its slope at run time.
#'
#' @param sym symengine expression (an entry of the [.rxLoadPrune()] environment).
#' @param order number of derivatives.
#' @param history what the dose history does.  `"moves"`: `tlast()` and `tfirst()` move
#'   with the time, as for a dose read where it lands when every dose has the same lag
#'   derivatives, so `tad()`, `tad0()` and `tafd0()` are constant.  `"fixed"`: the dose
#'   times stay, so `tad0()` and `tafd0()` have slope 1 (from the first dose on: the
#'   caller sees to it that there is one).  `"only"`: the dose times move and the time
#'   stays, as for a modifier read at the dose's record.
#' @return list: `d`, the derivatives (symengine expressions; `NULL` when the expression
#'   does not change in time, `NA` when a derivative cannot be written: a function without
#'   a known one), and `history`, whether the expression reads the dose history.
#' @noRd
.rxTimePartials <- function(sym, order = 1L, history = c("moves", "fixed", "only")) {
  history <- match.arg(history)
  .no <- list(d = NULL, history = FALSE)
  if (!inherits(sym, "Basic")) {
    return(.no)
  }
  .h <- .rxSeCalls(sym, .rxTimeHist)
  .hist <- length(.h) > 0L
  .time <- intersect(.rxEventSensFreeSyms(sym), c("t", "time", "rx_time_pk"))
  if (!.hist && length(.time) == 0L) {
    return(.no)
  }
  .c <- .rxTimeHold(.rxTimeRewrite(sym), c(.rxTimeCmp, .rxTimeStep), "rx_tpC")
  .h <- .rxTimeHold(.c$e, .rxTimeHist, "rx_tpH")
  .e <- .h$e
  .fn <- sub("\\(.*$", "", names(.h$call))
  # (tlast0() and tfirst0() are 0 before the first dose and a dose time after it)
  if (history != "fixed" && any(.fn %in% c("tlast0", "tfirst0"))) {
    return(list(d = NA, history = TRUE))
  }
  .at <- .fn %in% c("tlast", "tfirst")
  .since <- .fn %in% c("tad0", "tafd0")
  # what moves with the time, and what against it
  .up <- c(if (history != "only") lapply(.time, symengine::Symbol), .h$ph[if (history == "fixed") .since else .at])
  .down <- if (history == "only") .h$ph[.since]
  .d <- vector("list", order)
  for (.o in seq_len(order)) {
    .s <- symengine::S(0)
    for (.v in .up) {
      .s <- .s + symengine::D(.e, .v)
    }
    for (.v in .down) {
      .s <- .s - symengine::D(.e, .v)
    }
    # an unknown function has no written derivative
    if (grepl("Derivative(", as.character(.s), fixed = TRUE)) {
      return(list(d = NA, history = .hist))
    }
    .e <- .s
    .d[[.o]] <- .rxTimeRelease(.rxTimeRelease(.s, .h), .c)
  }
  if (.rxSEisZero(.d[[1L]])) {
    .d <- NULL
  }
  list(d = .d, history = .hist)
}

#' A number that changes when a comparison or a step function of an expression jumps
#'
#' @param sym symengine expression.
#' @return symengine expression, `NULL` when there is none.
#' @noRd
.rxTimeJump <- function(sym) {
  if (!inherits(sym, "Basic")) {
    return(NULL)
  }
  .c <- .rxSeCalls(.rxTimeRewrite(sym), c(.rxTimeCmp, .rxTimeStep))
  if (length(.c) == 0L) {
    return(NULL)
  }
  .s <- symengine::S(0)
  for (.i in seq_along(.c)) {
    .s <- .s + 1.618^(.i - 1L) * .c[[.i]]
  }
  .s
}
