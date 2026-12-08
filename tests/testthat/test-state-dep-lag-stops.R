rxTest({
  # The hidden stops (internal evid 8) etTrans() adds at the data time of each
  # dose a state-dependent alag() lags, and the needSort mark that asks for them
  test_that("rxModelVars() marks an alag() that reads a state", {
    .base <- "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * central\n"
    .bit <- function(.txt, .b = .base) bitwAnd(rxModelVars(paste0(.b, .txt))$needSort, 32L)
    # a state read directly, through another variable, in a condition, or
    # possibly by an impure call
    expect_identical(.bit("alag(depot) <- 0.2 + 0.01 * central"), 32L)
    expect_identical(.bit("x <- 0.01 * central\nalag(depot) <- 0.2 + x"), 32L)
    expect_identical(.bit("if (central > 1) {\n lg <- 1\n} else {\n lg <- 0.5\n}\nalag(depot) <- lg"), 32L)
    expect_identical(.bit("alag(depot) <- exp(tlag + 0.1 * rxnorm())"), 32L)
    expect_identical(.bit("alag(depot) <- ifelse(central > 1, 1, 0.5)"), 32L)
    expect_identical(.bit("alag(depot) <- 0.1 + 0.001 * delay(central, 1)"), 32L)
    .lin <- "ka <- exp(tka)\ncl <- exp(tcl)\nv <- exp(tv)\ncp <- linCmt()\n"
    expect_identical(.bit("alag(depot) <- 0.1 + 0.001 * cp", .lin), 32L)
    expect_identical(.bit("alag(depot) <- 0.1", .lin), 0L)
    expect_identical(.bit("alag(depot) <- exp(tlag)", .lin), 0L)
    expect_identical(.bit("alag(depot) <- 0.1 * WT / 70", .lin), 0L)
    # a parameter given a value in the model
    expect_identical(.bit("li <- 0\nalag(depot) <- li"), 0L)
    # with an mtime() after it, the lag keeps both its marks
    .ns <- rxModelVars(paste0(.base, "alag(depot) <- 0.2 + 0.01 * central\nmtime(mt) <- 2"))$needSort
    expect_identical(bitwAnd(.ns, 34L), 34L)
    # no state: a covariate, a constant, a parameter, time, or a state read by
    # a line the lag does not use
    expect_identical(.bit("alag(depot) <- 0.6 * WT / 70"), 0L)
    expect_identical(.bit("alag(depot) <- 0.6"), 0L)
    expect_identical(.bit("alag(depot) <- exp(tlag)"), 0L)
    expect_identical(.bit("alag(depot) <- 0.1 + 0.01 * t"), 0L)
    expect_identical(.bit("x <- central\nalag(depot) <- exp(tlag)"), 0L)
    expect_identical(.bit("k2 <- k"), 0L)
  })

  test_that("the hidden stops of a state-dependent alag(), and of a model saved without the mark", {
    .obs <- c(1, 3, 4, 6, 7, 8, 10, 14)
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      alag(a) <- s
    })
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, rate = 0, ii = 3, addl = 1),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0, ii = 0, addl = 0)
    )
    .stops <- function(.mv, .keep) {
      .t <- etTrans(.d, .mv, addlKeepsCov = .keep)
      .t$TIME[.t$EVID == 8L]
    }
    .mv <- rxModelVars(.m)
    expect_identical(bitwAnd(.mv$needSort, 32L), 32L)
    # one stop at the data time of every lagged dose, under either setting,
    # and once only when a translated table is translated again
    for (.keep in c(FALSE, TRUE)) {
      expect_identical(.stops(.mv, .keep), c(2, 5), label = paste("addlKeepsCov", .keep))
      .t <- etTrans(.d, .mv, addlKeepsCov = .keep)
      .t2 <- etTrans(as.data.frame(.t), .mv, addlKeepsCov = .keep)
      expect_identical(.t2$TIME[.t2$EVID == 8L], c(2, 5), label = paste("again, addlKeepsCov", .keep))
    }
    # model variables saved before the mark keep the stops a covariate knot
    # makes: the dose record's own time, with addlKeepsCov = FALSE only
    .old <- .mv
    .old$needSort <- bitwAnd(.mv$needSort, bitwNot(32L))
    expect_identical(.stops(.old, FALSE), 2)
    expect_identical(.stops(.old, TRUE), numeric(0))
  })

  test_that("a state-lag stop at a covariate knot's time keeps the knot's covariates", {
    # the repeat into a at 5 needs a stop for its lag, and the dose into b at
    # 5 a covariate knot carrying WT = 90; c integrates WT
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      d/dt(b) <- 0
      d/dt(c) <- WT
      alag(a) <- s
      alag(b) <- s
    })
    .obs <- c(1, 3, 4, 6, 7)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, ii = 3, addl = 1, WT = 70),
      data.frame(id = 1, time = 5, evid = 1, cmt = "b", amt = 10, ii = 0, addl = 0, WT = 90),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, ii = 0, addl = 0, WT = ifelse(.obs < 5, 70, 90))
    )
    .mv <- rxModelVars(.m)
    .old <- .mv
    .old$needSort <- bitwAnd(.mv$needSort, bitwNot(32L))
    .knots <- function(.t) data.frame(TIME = .t$TIME[.t$EVID == 8L], WT = .t$WT[.t$EVID == 8L])
    .t <- etTrans(.d, .mv)
    # one stop per data time, each with the covariates the covariate knots
    # carry without the mark, also when the table is translated again
    expect_identical(.knots(.t)$TIME, c(2, 5))
    expect_identical(.knots(.t)$WT, c(70, 90))
    expect_identical(.knots(.t), .knots(etTrans(.d, .old)))
    expect_identical(.knots(etTrans(as.data.frame(.t), .mv)), .knots(.t))
    # a table translated with addlKeepsCov = TRUE holds the stops without
    # covariates; translated again with FALSE, with the stops read before the
    # doses at the same time, they take the doses' covariates
    .tTrue <- as.data.frame(etTrans(.d, .mv, addlKeepsCov = TRUE))
    expect_true(all(is.na(.knots(.tTrue)$WT)))
    .tTrue <- .tTrue[order(.tTrue$ID, .tTrue$TIME, .tTrue$EVID != 8L), ]
    expect_identical(.knots(etTrans(.tTrue, .mv, addlKeepsCov = FALSE)), .knots(.t))
    .s <- rxSolve(.m, .d, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    expect_equal(.s$c, 70 * pmin(.obs, 5) + 90 * pmax(.obs - 5, 0), tolerance = 1e-8)
    .s4 <- 4 * exp(-0.5 * c(2, 5, 5))
    expect_equal(.s$a, 10 * ((.obs >= 2 + .s4[1]) + (.obs >= 5 + .s4[2])))
    expect_equal(.s$b, 10 * (.obs >= 5 + .s4[3]))
  })

  test_that("a state-dependent alag() stops at a modeled rate() or dur() infusion's data time", {
    # a modeled infusion's stop is timed from its lagged start, so it moves
    # with the start like a fixed-rate or fixed-duration infusion's does
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      alag(a) <- s
      dur(a) <- 2
      rate(a) <- 5
    })
    .obs <- c(1, 3, 6, 8, 10, 14)
    .mk <- function(.rate, .dur, .evid = 1, .addl = 1, .ss = 0) {
      rbind(
        data.frame(
          id = 1,
          time = 2,
          evid = .evid,
          cmt = "a",
          amt = 10,
          rate = .rate,
          dur = .dur,
          ii = 3,
          addl = .addl,
          ss = .ss
        ),
        data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0, dur = 0, ii = 0, addl = 0, ss = 0)
      )
    }
    .mv <- rxModelVars(.m)
    .old <- .mv
    .old$needSort <- bitwAnd(.mv$needSort, bitwNot(32L))
    .stops <- function(.d, .mv1, .keep) {
      .t <- etTrans(.d, .mv1, addlKeepsCov = .keep)
      .t$TIME[.t$EVID == 8L]
    }
    .cases <- list(
      "modeled dur" = list(d = .mk(-2, 0), stops = c(2, 5)),
      "modeled rate" = list(d = .mk(-1, 0), stops = c(2, 5)),
      "ss modeled dur" = list(d = .mk(-2, 0, .addl = 0, .ss = 1), stops = 2),
      "fixed rate" = list(d = .mk(5, 0), stops = c(2, 5)),
      "fixed dur" = list(d = .mk(0, 2), stops = c(2, 5))
    )
    for (.cn in names(.cases)) {
      .d <- .cases[[.cn]]$d
      .want <- .cases[[.cn]]$stops
      for (.keep in c(FALSE, TRUE)) {
        .lab <- paste(.cn, "addlKeepsCov", .keep)
        expect_identical(.stops(.d, .mv, .keep), .want, label = .lab)
        # the same records written with rxode2 evid codes, without the stops
        .t <- as.data.frame(etTrans(.d, .old, addlKeepsCov = .keep))
        expect_identical(.stops(.t[.t$EVID != 8L, ], .mv, .keep), .want, label = paste(.lab, "rxode2 evid"))
      }
      # without the mark: the covariate knot at the dose record's own time
      expect_identical(.stops(.d, .old, FALSE), 2, label = paste(.cn, "unmarked"))
      expect_identical(.stops(.d, .old, TRUE), numeric(0), label = paste(.cn, "unmarked addlKeepsCov"))
    }
    # each infusion moves its start and stop together and runs whole
    for (.d in list(.mk(0, 2), .mk(-2, 0), .mk(-1, 0))) {
      .s <- rxSolve(.m, .d, addlKeepsCov = TRUE, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      expect_equal(.s$a[length(.obs)], 20, tolerance = 1e-10)
    }
  })

  test_that("a state-dependent alag() stops at a replacement or multiplication to 0 or less", {
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      alag(a) <- s
    })
    .mv <- rxModelVars(.m)
    .o <- data.frame(id = 1, time = c(1, 20), evid = 0, cmt = "a", amt = 0)
    for (.ev in c(5, 6)) {
      for (.amt in c(0, -2)) {
        .lab <- paste("evid", .ev, "amt", .amt)
        .d <- rbind(.o, data.frame(id = 1, time = 2, evid = .ev, cmt = "a", amt = .amt))
        .t <- etTrans(.d, .mv, addlKeepsCov = TRUE)
        expect_identical(.t$TIME[.t$EVID == 8L], 2, label = .lab)
        # the same dose written with an rxode2 evid code, without the stop
        .t <- as.data.frame(.t)
        .t <- etTrans(.t[.t$EVID != 8L, ], .mv, addlKeepsCov = TRUE)
        expect_identical(.t$TIME[.t$EVID == 8L], 2, label = paste(.lab, "rxode2 evid"))
      }
    }
  })
})
