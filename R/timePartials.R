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

# the functions of the dose history (tad() and tafd() load as t - tlast() and t - tfirst())
.rxTimeHist <- c("tlast", "tfirst", "tad0", "tafd0", "tlast0", "tfirst0")

#' ifelse() of a comparison as a sum, which symengine can differentiate
#' @noRd
.rxTimeIfelse <- function(e) {
  repeat {
    .c <- .rxSeCalls(e, "ifelse")
    if (length(.c) == 0L) {
      return(e)
    }
    .a <- symengine::get_args(.c[[1L]])
    e <- symengine::subs(e, .c[[1L]], .a[[1L]] * .a[[2L]] + (1 - .a[[1L]]) * .a[[3L]])
  }
}

#' Time derivatives of a model expression, without a step size
#'
#' The first `order` derivatives in time of a dosing modifier (`f()`, `alag()`,
#' `rate()`, `dur()`) or of a right-hand side.  A comparison is constant (between two
#' switches), and so is a covariate: an interpolated one adds its slope at run time.
#'
#' @param sym symengine expression (an entry of the [.rxLoadPrune()] environment).
#' @param order number of derivatives.
#' @param history what the dose history does.  `"moves"`: `tlast()` and `tfirst()` move
#'   with the time, as for a dose read where it lands when every dose has the same lag
#'   derivatives, so `tad()`, `tad0()` and `tafd0()` are constant.  `"fixed"`: the dose
#'   times stay, so `tad0()` and `tafd0()` have slope 1 (from the first dose on: the
#'   caller sees to it that there is one).
#' @return list: `d`, the derivatives (symengine expressions; `NULL` when the expression
#'   does not change in time, `NA` when a derivative cannot be written), and `history`,
#'   whether the expression reads the dose history.
#' @noRd
.rxTimePartials <- function(sym, order = 1L, history = c("moves", "fixed")) {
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
  .e <- .rxTimeIfelse(sym)
  .c <- .rxSeCalls(.e, .rxTimeCmp)
  .pc <- lapply(seq_along(.c), function(.i) symengine::Symbol(sprintf("rx_tpC%d_", .i)))
  for (.i in seq_along(.c)) {
    .e <- symengine::subs(.e, .c[[.i]], .pc[[.i]])
  }
  .h <- .rxSeCalls(.e, .rxTimeHist)
  .ph <- lapply(seq_along(.h), function(.i) symengine::Symbol(sprintf("rx_tpH%d_", .i)))
  for (.i in seq_along(.h)) {
    .e <- symengine::subs(.e, .h[[.i]], .ph[[.i]])
  }
  .fn <- sub("\\(.*$", "", names(.h))
  # (tlast0() and tfirst0() are 0 before the first dose and a dose time after it)
  if (history == "moves" && any(.fn %in% c("tlast0", "tfirst0"))) {
    return(list(d = NA, history = TRUE))
  }
  .mv <- c(
    lapply(.time, symengine::Symbol),
    .ph[.fn %in% if (history == "moves") c("tlast", "tfirst") else c("tad0", "tafd0")]
  )
  .d <- vector("list", order)
  for (.o in seq_len(order)) {
    .s <- symengine::S(0)
    for (.v in .mv) {
      .s <- .s + symengine::D(.e, .v)
    }
    # an unknown function has no written derivative
    if (grepl("Derivative(", as.character(.s), fixed = TRUE)) {
      return(list(d = NA, history = .hist))
    }
    .e <- .s
    .b <- .s
    for (.i in seq_along(.h)) {
      .b <- symengine::subs(.b, .ph[[.i]], .h[[.i]])
    }
    for (.i in seq_along(.c)) {
      .b <- symengine::subs(.b, .pc[[.i]], .c[[.i]])
    }
    .d[[.o]] <- .b
  }
  if (.rxSEisZero(.d[[1L]])) {
    .d <- NULL
  }
  list(d = .d, history = .hist)
}
