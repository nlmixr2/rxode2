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

#' Left minus right side of every comparison in calls of `.rxTimeCmp`
#' @noRd
.rxTimeSides <- function(calls) {
  .r <- list()
  for (.i in seq_along(calls)) {
    .a <- symengine::get_args(calls[[.i]])
    if (sub("\\(.*$", "", names(calls)[.i]) %in% c("rxAnd", "rxOr", "rxNot")) {
      for (.j in seq_along(.a)) {
        .r <- c(.r, .rxTimeSides(.rxSeCalls(.a[[.j]], .rxTimeCmp)))
      }
    } else {
      .r[[length(.r) + 1L]] <- .a[[1L]] - .a[[2L]]
    }
  }
  .r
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
#'   `"dose"`: only the dose times move, as for an `f()` that is read at the dose's data time (a fixed rate).
#' @param covs names of covariates that may move in time: the n-th derivative of the i-th is the symbol
#'   `rx_tpV<i>_<n>_` in the result.
#' @return list: `d`, the derivatives (symengine expressions; `NULL` when the expression
#'   does not change in time, `NA` when a derivative cannot be written), `history`,
#'   whether the expression reads the dose history, `kink`, the differences of the two sides of the comparisons that
#'   change in time (0: at the switch), and `covs`, the numbers of the covariates it reads.
#' @noRd
.rxTimePartials <- function(sym, order = 1L, history = c("moves", "fixed", "dose"), covs = character(0)) {
  history <- match.arg(history)
  .no <- list(d = NULL, history = FALSE)
  if (!inherits(sym, "Basic")) {
    return(.no)
  }
  .h <- .rxSeCalls(sym, .rxTimeHist)
  .hist <- length(.h) > 0L
  .free <- .rxEventSensFreeSyms(sym)
  .time <- intersect(.free, c("t", "time", "rx_time_pk"))
  .iv <- which(.rxSEres(covs) %in% .free)
  if (!.hist && length(.time) == 0L && length(.iv) == 0L) {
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
  if (history != "fixed" && any(.fn %in% c("tlast0", "tfirst0"))) {
    return(list(d = NA, history = TRUE))
  }
  # what moves, and how fast
  .last <- .fn %in% c("tlast", "tfirst")
  .rate <- switch(history, moves = as.integer(.last), fixed = as.integer(!.last), dose = ifelse(.last, 1L, -1L))
  .mv <- c(if (history != "dose") lapply(.time, symengine::Symbol), .ph[.rate != 0L])
  .rate <- c(if (history != "dose") rep(1L, length(.time)), .rate[.rate != 0L])
  .sl <- function(.i, .n) symengine::Symbol(sprintf("rx_tpV%d_%d_", .i, .n))
  # the derivative along the landing time of an expression with the slopes of the covariates up to the n-th
  .dt <- function(.x, .n) {
    .s <- symengine::S(0)
    for (.i in seq_along(.mv)) {
      .s <- .s + .rate[.i] * symengine::D(.x, .mv[[.i]])
    }
    for (.i in if (history != "dose") .iv) {
      .s <- .s + symengine::D(.x, symengine::Symbol(.rxSEres(covs[.i]))) * .sl(.i, 1L)
      for (.k in seq_len(.n)) {
        .s <- .s + symengine::D(.x, .sl(.i, .k)) * .sl(.i, .k + 1L)
      }
    }
    .s
  }
  .kink <- list()
  for (.x in .rxTimeSides(.c)) {
    for (.i in seq_along(.h)) {
      .x <- symengine::subs(.x, .h[[.i]], .ph[[.i]])
    }
    if (!.rxSEisZero(.dt(.x, 0L))) {
      for (.i in seq_along(.h)) {
        .x <- symengine::subs(.x, .ph[[.i]], .h[[.i]])
      }
      .kink[[length(.kink) + 1L]] <- .x
    }
  }
  .d <- vector("list", order)
  for (.o in seq_len(order)) {
    .s <- .dt(.e, .o - 1L)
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
  list(d = .d, history = .hist, kink = .kink, covs = .iv)
}

#' Interpolated covariates an adjoint expansion takes along in time: every parameter of the model that is not in
#' `calcSens` nor a `THETA[]` / `ETA[]` (whether it is one, and moves, is known at run time)
#' @noRd
.rxAdjointTimeCovs <- function(object, calcSens) {
  .p <- rxode2::rxModelVars(object)$params
  .p[!grepl("^(THETA|ETA)(\\[[0-9]+\\]|_[0-9]+_)$", .p) & !(.p %in% calcSens) & !(.rxSensNameSE(.p) %in% calcSens)]
}

#' Rows of an adjoint expansion for a dose that `alag()` moves in time
#'
#' One flat block (`rxAdjTimeF()`, `rxAdjTimeRhs()` in src/adjRecCtx.h read it): the header `m`, `w`, `mr`; per state
#' `1..m` the `w` entries kind (0: `f()` does not move; 1: it does; + 2: through the dose history; + 4: its derivative
#' cannot be written; + 8: it reads another dose than the one it is for), distance to a switch, `F_t` and, with `nEta`,
#' `F_tt` and `F_tp` for each `calcSens`, and these once more for an `f()` read at the data time of the dose, along the
#' dose history alone (when an `f()` reads it); then, with `mr` > 0, kind and distance of the right-hand side and its `f_t` for each of the `mr` model states.
#' @param model pruned model environment
#' @param st base states
#' @param nEta number of model states (they lead `st`) when an eta is in a dosing modifier, else 0
#' @return the texts of the entries, none when nothing moves
#' @noRd
.rxAdjointTimeRows <- function(model, st, calcSens, covs, nEta = 0L) {
  .txt <- function(.e, .off) {
    .r <- rxode2::rxFromSE(.e)
    for (.i in seq_along(covs)) {
      for (.n in 1:3) {
        .r <- gsub(sprintf("rx_tpV%d_%d_", .i, .n), sprintf("rxCovSlope(%s,%d)", covs[.i], .n + .off), .r, fixed = TRUE)
      }
    }
    .r
  }
  .dist <- function(.p, .off) {
    .k <- c(
      vapply(.p$kink, function(.e) paste0("abs(", rxode2::rxFromSE(.e), ")"), ""),
      sprintf("rxCovSlope(%s,%d)", covs[.p$covs], .off)
    )
    if (length(.k) == 0L) {
      "1"
    } else if (length(.k) == 1L) {
      .k
    } else {
      paste0("min(", paste(.k, collapse = ","), ")")
    }
  }
  .eta <- nEta > 0L
  .st <- if (.eta) st[seq_len(nEta)] else st
  .fs <- lapply(.st, function(.s) .rxAdjointGet(model, "rx_f_", .s, "_"))
  .calls <- lapply(.fs, function(.e) if (inherits(.e, "Basic")) names(.rxSeCalls(.e, .rxTimeHist)))
  .dir <- c("moves", if (any(lengths(.calls) > 0L)) "dose")
  .w <- 2L + length(.dir) * if (.eta) 2L + length(calcSens) else 1L
  # the derivatives along one direction
  .set <- function(.p) {
    if (!is.list(.p$d)) {
      return(rep("0", (.w - 2L) / length(.dir)))
    }
    c(
      .txt(.p$d[[1L]], 10L),
      if (.eta) {
        c(
          .txt(.p$d[[2L]], 10L),
          vapply(calcSens, function(.q) .txt(symengine::D(.p$d[[1L]], .rxSEres(.q)), 10L), "", USE.NAMES = FALSE)
        )
      }
    )
  }
  .f <- lapply(seq_along(.st), function(.k) {
    .p <- lapply(.dir, function(.h) .rxTimePartials(.fs[[.k]], if (.eta) 2L else 1L, .h, covs))
    .no <- any(vapply(.p, function(.x) identical(.x$d, NA), NA))
    .kink <- do.call(c, lapply(.p, `[[`, "kink"))
    .hist <- length(.calls[[.k]]) > 0L
    if (!.no && !.hist && !any(vapply(.p, function(.x) is.list(.x$d), NA)) && length(.kink) == 0L) {
      return(NULL)
    }
    # the solve books a dose before it reads its f(): the last dose is the dose itself
    .own <- grepl(paste0("^(tlast|tad)0?\\((NaN|NA|", .rxSEres(.st[.k]), ")?\\)$"), .calls[[.k]])
    c(
      as.character(1L + 2L * .hist + 4L * .no + 8L * !all(.own)),
      if (.no) "1" else .dist(list(kink = .kink, covs = .p[[1L]]$covs), 10L),
      unlist(lapply(.p, .set))
    )
  })
  .m <- max(0L, which(lengths(.f) > 0L))
  .r <- NULL
  if (.eta) {
    .p <- lapply(st[seq_len(nEta)], function(.s) {
      .rxTimePartials(.rxAdjointGet(model, "rx__d_dt_", .s, "__"), 1L, "fixed", covs)
    })
    .no <- any(vapply(.p, function(.x) identical(.x$d, NA), NA))
    if (.no || any(vapply(.p, function(.x) is.list(.x$d) || length(.x$kink) > 0L, NA))) {
      .all <- list(kink = do.call(c, lapply(.p, `[[`, "kink")), covs = unique(unlist(lapply(.p, `[[`, "covs"))))
      .r <- c(
        if (.no) "5" else "1",
        .dist(.all, 0L),
        vapply(.p, function(.x) if (is.list(.x$d)) .txt(.x$d[[1L]], 0L) else "0", "")
      )
    }
  }
  if (.m == 0L && is.null(.r)) {
    return(character(0))
  }
  .f[lengths(.f) == 0L] <- list(rep("0", .w))
  c(as.character(c(.m, .w, if (is.null(.r)) 0L else nEta)), unlist(.f[seq_len(.m)]), .r)
}

#' The covariates of `events` that a solve interpolates in time (linear, spline or pchip)
#' @noRd
.rxAdjointMovingCovs <- function(object, events, covsInterpolation = NULL) {
  .mv <- rxode2::rxModelVars(object)
  .p <- intersect(.mv$params, names(as.data.frame(events)))
  .step <- c("locf", "nocb", "midpoint")
  .all <- !is.null(covsInterpolation) && !(as.character(covsInterpolation)[1L] %in% .step)
  .own <- stats::setNames(as.character(.mv$interp), names(.mv$interp))[.p]
  .p[(is.na(.own) | .own == "default") & .all | .own %in% c("linear", "spline", "pchip")]
}

#' Refuse a `rate()` or `dur()` that reads the dose history of a dose that `alag()` moves: it is read at the data time, so
#' the lag is in it, and no row has that derivative
#' @noRd
.rxAdjointHistoryRate <- function(model, st) {
  for (.s in st) {
    for (.w in c("rate", "dur")) {
      .e <- .rxAdjointGet(model, "rx_", .w, "_", .s, "_")
      if (
        inherits(.e, "Basic") &&
          !is.null(.rxAdjointGet(model, "rx_lag_", .s, "_")) &&
          length(.rxSeCalls(.e, .rxTimeHist)) > 0L
      ) {
        stop(
          sprintf("the discrete adjoint does not support a %s(%s) that reads the dose history (tad0(), ...) ", .w, .s),
          "together with an alag(); use sensMethod=\"forward\"",
          call. = FALSE
        )
      }
    }
  }
}
