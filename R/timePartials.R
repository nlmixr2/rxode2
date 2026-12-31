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

# whether a branch of ifelse() is the one taken
.rxTimeSide <- c("rx_tpI", "rx_tpN")

# the functions of the dose history (tad() and tafd() load as t - tlast() and t - tfirst())
.rxTimeHist <- c("tlast", "tfirst", "tad0", "tafd0", "tlast0", "tfirst0")

#' Functions of the time that symengine cannot differentiate, written with ones it can
#'
#' `ifelse(c, a, b)` is `rx_tpI(c) a + rx_tpN(c) b` (1 and 0, 0 and 1: [.rxTimeBranch()]),
#' `a %% b` is `a - b trunc(a / b)` and `abs(a)` is `a` or `-a`.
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
      ifelse = .fill("rx_tpI(rx_tpA_)", .x[1L]) * .x[[2L]] + .fill("rx_tpN(rx_tpA_)", .x[1L]) * .x[[3L]],
      rxMod = .x[[1L]] - .x[[2L]] * .fill("trunc(rx_tpA_/rx_tpB_)", .x),
      (2 * .fill("rxGt(rx_tpA_, 0)", .x) - 1) * .x[[1L]]
    )
    e <- symengine::subs(e, .c[[1L]], .to)
  }
}

#' The branch markers of [.rxTimeRewrite()] as `ifelse(c, 1, 0)` and `ifelse(c, 0, 1)`
#'
#' [rxFromSE()] takes what they multiply into the branch, so one that is not taken is not evaluated.
#' @noRd
.rxTimeBranch <- function(e) {
  repeat {
    .c <- .rxSeCalls(e, .rxTimeSide)
    if (length(.c) == 0L) {
      return(e)
    }
    .t <- if (startsWith(names(.c)[1L], "rx_tpI")) "ifelse(rx_tpA_, 1, 0)" else "ifelse(rx_tpA_, 0, 1)"
    .t <- symengine::subs(symengine::S(.t), symengine::Symbol("rx_tpA_"), symengine::get_args(.c[[1L]])[[1L]])
    e <- symengine::subs(e, .c[[1L]], .t)
  }
}

#' A derivative with each branch marker as a factor of one branch only
#'
#' Its square, or the product with the marker of the other branch, would keep a branch that is not taken.
#' @param e symengine expression with the placeholders of `hold`.
#' @param hold the [.rxTimeHold()] of the markers.
#' @return `e`, for each condition `rx_tpI(c)` times `e` with it true plus `rx_tpN(c)` times `e` with it false.
#' @noRd
.rxTimeSplit <- function(e, hold) {
  .nm <- names(hold$call)
  .side <- which(sub("\\(.*$", "", .nm) %in% .rxTimeSide)
  .cond <- substring(.nm, nchar("rx_tpI") + 1L)
  .free <- .rxEventSensFreeSyms(e)
  .side <- .side[vapply(.side, function(.i) as.character(hold$ph[[.i]]) %in% .free, NA)]
  if (length(.side) == 0L) {
    return(e)
  }
  .same <- which(.cond == .cond[.side[1L]] & seq_along(.nm) %in% .side)
  .at <- function(.on) {
    .r <- e
    for (.i in .same) {
      .r <- symengine::subs(.r, hold$ph[[.i]], symengine::S(as.integer(startsWith(.nm[.i], .on))))
    }
    .rxTimeSplit(.r, hold)
  }
  .c <- symengine::get_args(hold$call[[.same[1L]]])[[1L]]
  .f <- function(.t) symengine::subs(symengine::S(.t), symengine::Symbol("rx_tpA_"), .c)
  .yes <- .at("rx_tpI")
  .no <- .at("rx_tpN")
  # (a marker in a denominator: the side without a value stays guarded by its ifelse())
  if (any(grepl("\\b(zoo|nan|inf|oo)\\b", c(as.character(.yes), as.character(.no)), ignore.case = TRUE))) {
    return(e)
  }
  .f("rx_tpI(rx_tpA_)") * .yes + .f("rx_tpN(rx_tpA_)") * .no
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

#' What the comparisons and step functions of `calls` jump on, those inside another one as well
#' @return list of lists: `arg`, the expression, and `dist`, 0 where it makes the call jump
#' @noRd
.rxTimeSides <- function(calls) {
  .r <- list()
  .half <- symengine::S("1/2")
  .off <- function(.x, .t) .x - symengine::subs(symengine::S(.t), symengine::Symbol("rx_tpA_"), .x)
  for (.i in seq_along(calls)) {
    .a <- symengine::get_args(calls[[.i]])
    .fn <- sub("\\(.*$", "", names(calls)[.i])
    # (the condition of an ifelse() is usually a comparison, with sides of its own)
    .in <- .fn %in% .rxTimeSide && length(.rxSeCalls(.a[[1L]], c(.rxTimeCmp, .rxTimeStep))) > 0L
    if (!.in && !(.fn %in% c("rxAnd", "rxOr", "rxNot"))) {
      .x <- if (.fn %in% .rxTimeCmp) .a[[1L]] - .a[[2L]] else .a[[1L]]
      .dist <- if (.fn %in% c("floor", "ceil", "ceiling", "trunc")) {
        .off(.x, "floor(rx_tpA_ + 1/2)")
      } else if (.fn == "round") {
        .off(.x, "floor(rx_tpA_)") - .half
      } else {
        .x
      }
      .r[[length(.r) + 1L]] <- list(arg = .x, dist = .dist)
    }
    for (.j in seq_along(.a)) {
      .r <- c(.r, .rxTimeSides(.rxSeCalls(.a[[.j]], c(.rxTimeCmp, .rxTimeStep))))
    }
  }
  .r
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
#' @param covs names of covariates that may move in time: the n-th derivative of the i-th is the symbol
#'   `rx_tpV<i>_<n>_` in the result.
#' @return list: `d`, the derivatives (symengine expressions; `NULL` when the expression
#'   does not change in time, `NA` when a derivative cannot be written: a function without
#' a known one), `history`, whether the expression reads the dose history, `kink`, the jumps that move in time:
#'   `dist`, the distance (0: at one), and `rate`, how fast one on covariates alone moves (0: no jump),
#'   `covs`, the numbers of the covariates it reads, and `covNo`, those of them that it reads
#'   through a function without a known derivative.
#' @noRd
.rxTimePartials <- function(sym, order = 1L, history = c("moves", "fixed", "only"), covs = character(0)) {
  history <- match.arg(history)
  .no <- list(d = NULL, history = FALSE)
  if (!inherits(sym, "Basic")) {
    return(.no)
  }
  .h <- .rxSeCalls(sym, .rxTimeHist)
  .hist <- length(.h) > 0L
  .free <- .rxEventSensFreeSyms(sym)
  .time <- intersect(.free, c("t", "time", "rx_time_pk"))
  .iv <- if (history != "only") which(.rxSEres(covs) %in% .free)
  if (!.hist && length(.time) == 0L && length(.iv) == 0L) {
    return(.no)
  }
  .c <- .rxTimeHold(.rxTimeRewrite(sym), c(.rxTimeCmp, .rxTimeStep, .rxTimeSide), "rx_tpC")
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
  .noD <- function(.x) grepl("Derivative(", as.character(.x), fixed = TRUE)
  .cv <- lapply(.iv, function(.i) symengine::Symbol(.rxSEres(covs[.i])))
  .bad <- vapply(.cv, function(.v) .noD(symengine::D(.e, .v)), NA)
  .sl <- function(.i, .n) symengine::Symbol(sprintf("rx_tpV%d_%d_", .iv[.i], .n))
  # the derivative of an expression with the slopes of the covariates up to the n-th
  .dt <- function(.x, .n) {
    .s <- symengine::S(0)
    for (.v in .up) {
      .s <- .s + symengine::D(.x, .v)
    }
    for (.v in .down) {
      .s <- .s - symengine::D(.x, .v)
    }
    for (.i in which(!.bad)) {
      .s <- .s + symengine::D(.x, .cv[[.i]]) * .sl(.i, 1L)
      for (.k in seq_len(.n)) {
        .s <- .s + symengine::D(.x, .sl(.i, .k)) * .sl(.i, .k + 1L)
      }
    }
    .s
  }
  .kink <- list()
  for (.x in .rxTimeSides(.c$call)) {
    .in <- .rxTimeHold(.x$arg, c(.rxTimeCmp, .rxTimeStep, .rxTimeSide), "rx_tpC")
    .a <- .in$e
    for (.i in seq_along(.h$call)) {
      .a <- symengine::subs(.a, .h$call[[.i]], .h$ph[[.i]])
    }
    if (!.rxSEisZero(.dt(.a, 0L))) {
      # one on covariates alone jumps only while they move
      .on <- c(.time, vapply(.h$ph, as.character, ""))
      .s <- if (!any(.on %in% .rxEventSensFreeSyms(.a))) .dt(.a, 0L)
      .s <- if (!is.null(.s) && !.noD(.s)) .rxTimeBranch(.rxTimeRelease(.s, .in))
      .kink[[length(.kink) + 1L]] <- list(dist = .rxTimeBranch(.x$dist), rate = .s)
    }
  }
  .d <- vector("list", order)
  for (.o in seq_len(order)) {
    .s <- .dt(.e, .o - 1L)
    # an unknown function has no written derivative
    if (.noD(.s)) {
      return(list(d = NA, history = .hist))
    }
    .e <- .s
    if (order > 1L) {
      .s <- .rxTimeSplit(.s, .c)
    }
    .d[[.o]] <- .rxTimeBranch(.rxTimeRelease(.rxTimeRelease(.s, .h), .c))
  }
  if (.rxSEisZero(.d[[1L]])) {
    .d <- NULL
  }
  list(d = .d, history = .hist, kink = .kink, covs = .iv, covNo = .iv[.bad])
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
  .rxTimeBranch(.s)
}

#' The slopes of interpolated covariates in the text of time derivatives (`.rxTimePartials()`)
#' @param off offset of the order in `rxCovSlope()`: 10 as the `f()` of a dose reads them
#' @param rhs offset of the symbols `rx_tpW<i>_<n>_`: 0 as a right-hand side reads them
#' @noRd
.rxTimeSlopes <- function(text, covs, off = 10L, rhs = 0L) {
  for (.i in seq_along(covs)) {
    # (rx_tpM<i>_<n>_: whether the covariate moves in time, as f() (30) or a right-hand side (31) reads it)
    for (.n in 0:1) {
      text <- gsub(
        sprintf("rx_tpM%d_%d_", .i, .n),
        sprintf("rxCovSlope(%s,%d)", covs[.i], 30L + .n),
        text,
        fixed = TRUE
      )
    }
    for (.n in 0:4) {
      for (.w in c("V", "W")) {
        text <- gsub(
          sprintf("rx_tp%s%d_%d_", .w, .i, .n),
          sprintf("rxCovSlope(%s,%d)", covs[.i], .n + if (.w == "V") off else rhs),
          text,
          fixed = TRUE
        )
      }
    }
  }
  text
}

#' The time rows of the dosing modifiers and of the equations for the Jacobian companion's pair block
#'
#' Only where a modifier can move a dose or a stop.  Further `mods` of `.rxAdjointHvpText()`, each a list by state.
#' @param mods the modifiers `f`, `lag`, `rate`, `dur`.
#' @param rhs the right-hand sides.
#' @param covs the parameters that may be covariates interpolated in time.
#' @param over the states a contracted second-order set sums over (`NULL`: none).  The flags then also count the ways
#'   an expression reads the time: 8 each for `f()`, 1024 each for the equation.
#' @return `NULL` without a modifier, else the first to third time derivative of `f()`; its flags (1: it reads the
#'   dose history, 2: a derivative cannot be written, 4: `rate()` or `dur()` reads the dose history); a number that
#'   is 0 where it jumps (all these with an `alag()` only); for an equation its first and second time derivative; and
#'   a number that is 0 where it jumps (or its derivative cannot be written, or it reads the dose history).
#' @noRd
.rxAdjTimeMods <- function(mods, rhs, covs, over = NULL) {
  .r <- lapply(1:8, function(.k) stats::setNames(vector("list", length(rhs)), names(rhs)))
  # (without an alag() a stop can move still, with the f(), rate() or dur() of its infusion: the equations' rows only)
  .lag <- any(vapply(mods[[2L]], inherits, NA, "Basic"))
  if (!.lag && !any(vapply(unlist(mods, recursive = FALSE), inherits, NA, "Basic"))) {
    return(NULL)
  }
  .old <- .rxSEstate$stepZeroD
  .rxSEstate$stepZeroD <- TRUE
  on.exit(.rxSEstate$stepZeroD <- .old)
  # the slopes as a right-hand side reads them
  .own <- function(.e) {
    for (.v in grep("^rx_tpV", .rxEventSensFreeSyms(.e), value = TRUE)) {
      .e <- symengine::subs(.e, symengine::Symbol(.v), symengine::Symbol(sub("V", "W", .v, fixed = TRUE)))
    }
    .e
  }
  .dist <- function(.p) {
    .d <- NULL
    for (.k in .p$kink) {
      .x <- .k$dist
      if (!is.null(.k$rate)) {
        # (no jump where the covariates stand still)
        .s <- symengine::subs(symengine::S("rxEq(rx_tpA_, 0)"), symengine::Symbol("rx_tpA_"), .k$rate)
        .x <- .s + (1 - .s) * .x
      }
      .d <- if (is.null(.d)) .x else .d * .x
    }
    for (.i in .p$covs) {
      .x <- symengine::Symbol(sprintf("rx_tpV%d_0_", .i))
      .d <- if (is.null(.d)) .x else .d * .x
    }
    .d
  }
  # by the expression alone: 1 for the time itself, and one symbol per covariate (.rxTimeSlopes()) that may move it
  .reads <- function(.e, .history, .n) {
    if (!inherits(.e, "Basic")) {
      return(symengine::S(0))
    }
    .r <- symengine::S(1L * !is.null(.rxTimePartials(.e, 1L, .history)$d))
    for (.i in which(.rxSEres(covs) %in% .rxEventSensFreeSyms(.e))) {
      .r <- .r + symengine::Symbol(sprintf("rx_tpM%d_%d_", .i, .n))
    }
    .r
  }
  for (.s in names(rhs)) {
    .flags <- symengine::S(0)
    if (.lag) {
      .hist <- any(vapply(mods[3:4], function(.m) .rxTimePartials(.m[[.s]])$history, NA))
      .p <- .rxTimePartials(mods[[1L]][[.s]], 3L, "moves", covs)
      .no <- identical(.p$d, NA) || length(.p$covNo) > 0L
      if (is.list(.p$d) && !.no) {
        for (.k in 1:3) {
          .r[[.k]][[.s]] <- .p$d[[.k]]
        }
      }
      .flags <- symengine::S(1L * .p$history + 2L * .no + 4L * .hist)
      if (length(over)) {
        .flags <- .flags + 8L * .reads(mods[[1L]][[.s]], "moves", 0L)
      }
      .r[[5L]][.s] <- list(.dist(.p))
    }
    if (.s %in% over) {
      .flags <- .flags + 1024L * .reads(rhs[[.s]], "fixed", 1L)
    }
    if (!.rxSEisZero(.flags)) {
      .r[[4L]][[.s]] <- .flags
    }
    .p <- .rxTimePartials(rhs[[.s]], 2L, "fixed", covs)
    if (.p$history || identical(.p$d, NA) || length(.p$covNo) > 0L) {
      .r[[8L]][[.s]] <- symengine::S(0)
    } else if (is.list(.p$d)) {
      for (.k in 1:2) {
        .r[[5L + .k]][[.s]] <- .own(.p$d[[.k]])
      }
      .d <- .dist(.p)
      if (!is.null(.d)) {
        .r[[8L]][[.s]] <- .own(.d)
      }
    }
  }
  .r
}

#' Interpolated covariates an adjoint expansion takes along in time: every parameter of the model that is not in
#' `calcSens` nor a `THETA[]` / `ETA[]` (whether it is one, and moves, is known at run time)
#' @noRd
.rxAdjointTimeCovs <- function(object, calcSens) {
  .p <- rxode2::rxModelVars(object)$params
  .p[
    !grepl("^(THETA|ETA)(\\[[0-9]+\\]|_[0-9]+_)$", .p) &
      !(.p %in% c(calcSens, "pi")) &
      !(.rxSensNameSE(.p) %in% calcSens)
  ]
}

#' Rows of an adjoint expansion for a dose that `alag()` moves in time
#'
#' One flat block (`rxAdjTimeF()`, `rxAdjTimeRhs()` in src/adjRecCtx.h read it): the header `m`, `w`, `mr`; per state
#' `1..m` the `w` entries kind (0: `f()` does not move; 1: it does; + 2: through the dose history; + 4: its derivative
#' cannot be written; + 8: it reads another dose than the one it is for), distance to a switch, `F_t` and, with `nEta`,
#' `F_tt` and `F_tp` for each `calcSens`, and these once more for an `f()` read at the data time of the dose, along the
#' dose history alone (when an `f()` reads it); then, with `mr` > 0, kind and distance of the right-hand side
#' and its `f_t` for each of the `mr` model states.
#' @param model pruned model environment
#' @param st base states
#' @param nEta number of model states (they lead `st`) when an eta is in a dosing modifier, else 0
#' @return the texts of the entries, none when nothing moves
#' @noRd
.rxAdjointTimeRows <- function(model, st, calcSens, covs, nEta = 0L) {
  # (a comparison has a derivative of 0 here, as in the forward event sensitivities)
  .old <- .rxSEstate$stepZeroD
  .rxSEstate$stepZeroD <- TRUE
  on.exit(.rxSEstate$stepZeroD <- .old)
  .txt <- function(.e, .off) {
    .r <- rxode2::rxFromSE(.e)
    .rxTimeSlopes(.r, covs, .off)
  }
  .dist <- function(.p, .off) {
    # (taken apart first: rxFromSE() leaves `$` masked)
    .d <- lapply(.p$kink, `[[`, "dist")
    .rate <- lapply(.p$kink, `[[`, "rate")
    .d <- vapply(.d, function(.e) paste0("abs(", rxode2::rxFromSE(.e), ")"), "")
    .rate <- vapply(.rate, function(.e) if (is.null(.e)) "" else .txt(.e, .off), "")
    .k <- c(
      ifelse(.rate == "", .d, sprintf("max(%s,((%s)==0))", .d, .rate)),
      sprintf("rxCovSlope(%s,%d)", covs[.p$covs], .off),
      # (no derivative along this one: only where it does not move)
      sprintf("(rxCovSlope(%s,%d)==0)", covs[.p$covNo], .off + 1L)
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
  .dir <- c("moves", if (any(lengths(.calls) > 0L)) "only")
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
    if (
      !.no &&
        !.hist &&
        !any(vapply(.p, function(.x) is.list(.x$d), NA)) &&
        length(.kink) == 0L &&
        length(.p[[1L]]$covNo) == 0L
    ) {
      return(NULL)
    }
    # the solve books a dose before it reads its f(): the last dose is the dose itself
    .esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", .rxSEres(.st[.k]))
    .own <- grepl(paste0("^(tlast|tad)0?\\((NaN|NA|", .esc, ")?\\)$"), .calls[[.k]])
    c(
      as.character(1L + 2L * .hist + 4L * .no + 8L * !all(.own)),
      if (.no) "1" else .dist(list(kink = .kink, covs = .p[[1L]]$covs, covNo = .p[[1L]]$covNo), 10L),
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
    if (.no || any(vapply(.p, function(.x) is.list(.x$d) || length(.x$kink) + length(.x$covNo) > 0L, NA))) {
      .all <- list(
        kink = do.call(c, lapply(.p, `[[`, "kink")),
        covs = unique(unlist(lapply(.p, `[[`, "covs"))),
        covNo = unique(unlist(lapply(.p, `[[`, "covNo")))
      )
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

#' Refuse a `rate()` or `dur()` that reads the dose history of a dose that `alag()` moves: it is read at the
#' data time, so
#' the lag is in it, and no row has that derivative.  An f() reading tlast0()/tfirst0() of a compartment whose
#' alag() depends on a sensitivity parameter gave NaN: refused the same way
#' @noRd
.rxAdjointHistoryRate <- function(model, st, calcSens) {
  for (.s in st) {
    .rxAdjointHistoryF(model, .s, calcSens)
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

#' @noRd
.rxAdjointHistoryF <- function(model, .s, calcSens) {
  .f <- .rxAdjointGet(model, "rx_f_", .s, "_")
  .lag <- .rxAdjointGet(model, "rx_lag_", .s, "_")
  if (
    inherits(.f, "Basic") &&
      !is.null(.lag) &&
      length(.rxSeCalls(.f, c("tlast0", "tfirst0"))) > 0L &&
      any(vapply(calcSens, function(.p) .rxAdjointDStr(.lag, .p) != "0", NA))
  ) {
    stop(
      sprintf("the discrete adjoint does not support a f(%s) that reads tlast0()/tfirst0() ", .s),
      "together with an alag() that depends on a sensitivity parameter; use sensMethod=\"forward\"",
      call. = FALSE
    )
  }
}
