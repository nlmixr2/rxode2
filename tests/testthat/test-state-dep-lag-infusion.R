rxTest({
  # Fixed-rate infusions of 10 at rate 5 into a and b, which lose nothing: each
  # rises linearly over its two lagged hours, then holds all 10.  alag() reads
  # s at the dose's data time; the initial value of s, 4, would delay every
  # dose by 4 (a by s, b by s / 2).
  .sdlModel <- rxode2({
    s(0) <- 4
    d/dt(s) <- -0.5 * s
    d/dt(a) <- 0
    d/dt(b) <- 0
    alag(a) <- s
    alag(b) <- s / 2
  })
  .sdlInf <- function(t, on) pmin(pmax(t - on, 0) * 5, 10)
  .sdlDose <- function(time, cmt, amt = 10, rate = 5, ii = 0, addl = 0) {
    data.frame(id = 1, time = time, evid = 1, cmt = cmt, amt = amt, rate = rate, ii = ii, addl = addl)
  }
  .sdlObs <- function(obs) {
    data.frame(id = 1, time = obs, evid = 0, cmt = "a", amt = 0, rate = 0, ii = 0, addl = 0)
  }
  .sdlMethods <- list(
    list(method = "liblsoda"),
    list(method = "lsoda"),
    list(method = "lsode"),
    list(method = "dop853"),
    list(method = "dop853", dense = TRUE),
    list(method = "cvode"),
    list(method = "cvode", dense = TRUE),
    list(method = "rk4"),
    list(method = "ros4"),
    list(method = "dop5")
  )
  # solves d with every method and both doseAtRecord settings and checks a and
  # b against their closed forms, and that all of each dose is infused
  .sdlCheck <- function(.d, .obs, .a, .b, .lab, .methods = .sdlMethods, ...) {
    for (.m1 in .methods) {
      for (.dar in c(FALSE, TRUE)) {
        .l <- paste(.lab, .m1$method, if (isTRUE(.m1$dense)) "dense", "doseAtRecord", .dar)
        .s <- do.call(
          rxSolve,
          c(
            list(.sdlModel, .d, doseAtRecord = .dar, atol = 1e-10, rtol = 1e-10, returnType = "data.frame", ...),
            .m1
          )
        )
        expect_equal(.s$a, .a, tolerance = 1e-7, label = paste(.l, "a"))
        expect_equal(.s$b, .b, tolerance = 1e-7, label = paste(.l, "b"))
        expect_equal(
          c(.s$a[length(.obs)], .s$b[length(.obs)]),
          c(.a[length(.obs)], .b[length(.obs)]),
          tolerance = 1e-12,
          label = paste(.l, "infused")
        )
      }
    }
  }

  test_that("a state-dependent alag() moves a fixed-rate infusion's start and stop together", {
    .obs <- c(1, 3, 4, 5, 6, 7, 10)
    .none <- 0 * .obs
    .s <- function(t) 4 * exp(-0.5 * t)
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .none,
      "one infusion"
    )
    # a bolus of 6 into s at t = 0 makes s(2) differ from both the initial
    # value (4) and the value in the first output row (10)
    .sdlCheck(
      rbind(.sdlDose(0, "s", 6, 0), .sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + 10 * exp(-1)),
      .none,
      "after a bolus into s"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)) + .sdlInf(.obs, 3 + .s(3)),
      .none,
      "overlapping infusions"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "b"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .sdlInf(.obs, 3 + .s(3) / 2),
      "two compartments"
    )
  })

  test_that("a state-dependent alag() of an addl repeat of a fixed-rate infusion", {
    # A model whose alag() reads a state stops at the data time of every dose
    # it lags, addl repeats and addlKeepsCov = TRUE included, and reads the
    # lag there from the state at that time
    .s <- function(t) 4 * exp(-0.5 * t)
    .d <- .sdlDose(2, "a", ii = 3, addl = 1)
    # with and without observations at the dose times; dense dop853 does not
    # stop at an observation, so it is checked without them only
    .noDense <- .sdlMethods[!vapply(.sdlMethods, function(.x) isTRUE(.x$dense) && .x$method == "dop853", logical(1))]
    .grids <- list(
      list(obs = c(1, 2, 3, 4, 5, 6, 7, 8, 10, 14), methods = .noDense, lab = "records at the dose times"),
      list(obs = c(1, 3, 4, 6, 7, 8, 10, 14), methods = .sdlMethods, lab = "no records at the dose times")
    )
    for (.g in .grids) {
      for (.keep in c(FALSE, TRUE)) {
        .sdlCheck(
          rbind(.d, .sdlObs(.g$obs)),
          .g$obs,
          .sdlInf(.g$obs, 2 + .s(2)) + .sdlInf(.g$obs, 5 + .s(5)),
          0 * .g$obs,
          paste(.g$lab, "addlKeepsCov", .keep),
          .methods = .g$methods,
          addlKeepsCov = .keep
        )
      }
    }
  })

  test_that("a state-dependent alag() of a dose with an rxode2 evid stops at its data time", {
    # evid 201: a bolus into a, the second state; no covariates on the record
    .s <- function(t) 4 * exp(-0.5 * t)
    .obs <- c(1, 3, 4, 6, 7, 8, 10, 14)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 201L, amt = 10, ii = 3, addl = 1),
      data.frame(id = 1, time = .obs, evid = 0L, amt = 0, ii = 0, addl = 0)
    )
    .on <- c(2 + .s(2), 5 + .s(5))
    .exact <- 10 * ((.obs >= .on[1]) + (.obs >= .on[2]))
    for (.m1 in .sdlMethods) {
      for (.keep in c(FALSE, TRUE)) {
        .s1 <- do.call(
          rxSolve,
          c(list(.sdlModel, .d, addlKeepsCov = .keep, atol = 1e-10, rtol = 1e-10, returnType = "data.frame"), .m1)
        )
        expect_equal(.s1$a, .exact, label = paste(.m1$method, if (isTRUE(.m1$dense)) "dense", "addlKeepsCov", .keep))
      }
    }
  })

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
    .d <- rbind(.sdlDose(2, "a", rate = 0, ii = 3, addl = 1), .sdlObs(.obs))
    .stops <- function(.mv, .keep) {
      .t <- etTrans(.d, .mv, addlKeepsCov = .keep)
      .t$TIME[.t$EVID == 8L]
    }
    .mv <- rxModelVars(.sdlModel)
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

  test_that("a fixed-duration infusion's start and stop move with its state-dependent alag()", {
    # s decays from 4, so s(2) = 4 * exp(-1); the infusion into b runs 2 at rate 5
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- 0
      d/dt(b) <- 0
      alag(a) <- s
      alag(b) <- s
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 20)
    .inf <- data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2)
    .bol <- data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, dur = 0)
    .at2 <- data.frame(id = 1, time = 2, evid = 0, cmt = "a", amt = 0, dur = 0)
    .o <- data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, dur = 0)
    .cases <- list(
      "infusion" = rbind(.o, .inf),
      "infusion and bolus" = rbind(.o, .inf, .bol),
      "infusion and record" = rbind(.o, .inf, .at2)
    )
    for (.cn in names(.cases)) {
      for (.keep in c(FALSE, TRUE)) {
        for (.dar in c(FALSE, TRUE)) {
          .lab <- paste(.cn, "addlKeepsCov", .keep, "doseAtRecord", .dar)
          .s <- rxSolve(
            .m,
            .cases[[.cn]],
            addlKeepsCov = .keep,
            doseAtRecord = .dar,
            atol = 1e-10,
            rtol = 1e-10,
            returnType = "data.frame"
          )
          .s <- .s[.s$time %in% .obs, ]
          # the lag is read at the dose's data time, s(2)
          .start <- 2 + 4 * exp(-1)
          # the infusion keeps its duration, so it delivers its whole amount
          expect_equal(.s$b, pmin(pmax(.obs - .start, 0) * 5, 10), tolerance = 1e-7, label = .lab)
        }
      }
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

  test_that("a fixed-duration infusion solves as the same fixed-rate infusion under a state-dependent alag()", {
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(a) <- -0.1 * a
      alag(a) <- s
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 10, 14, 20)
    .mk <- function(.rate, .dur, .evid = 1, .addl = 1, .ss = 0, .at2 = FALSE) {
      .z <- data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0, dur = 0, ii = 0, addl = 0, ss = 0)
      .d <- rbind(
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
        .z
      )
      if (.at2) {
        .d <- rbind(.d, transform(.z[1, ], time = 2))
      }
      .d
    }
    .cases <- list(
      "addl" = list(),
      "ss" = list(.addl = 0, .ss = 1),
      "evid 4" = list(.evid = 4),
      "record at the dose" = list(.at2 = TRUE)
    )
    for (.cn in names(.cases)) {
      for (.keep in c(FALSE, TRUE)) {
        for (.dar in c(FALSE, TRUE)) {
          .sv <- function(.rate, .dur) {
            .s <- rxSolve(
              .m,
              do.call(.mk, c(list(.rate, .dur), .cases[[.cn]])),
              addlKeepsCov = .keep,
              doseAtRecord = .dar,
              atol = 1e-10,
              rtol = 1e-10,
              returnType = "data.frame"
            )
            .s$a[.s$time %in% .obs & !duplicated(.s$time)]
          }
          expect_equal(
            .sv(0, 2),
            .sv(5, 0),
            tolerance = 1e-10,
            label = paste(.cn, "addlKeepsCov", .keep, "doseAtRecord", .dar)
          )
        }
      }
    }
  })

  test_that("a fixed-duration infusion's stop is its state-dependent start plus the duration", {
    # the lag also reads a covariate that changes at the stop's data time (4)
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(b) <- 0
      alag(b) <- s * wt
    })
    .obs <- c(1, 3, 4, 5, 6, 7, 8, 20)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2, wt = 1),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "b", amt = 0, dur = 0, wt = ifelse(.obs < 4, 1, 2))
    )
    .start <- 2 + 4 * exp(-1)
    for (.keep in c(FALSE, TRUE)) {
      for (.dar in c(FALSE, TRUE)) {
        .s <- rxSolve(
          .m,
          .d,
          addlKeepsCov = .keep,
          doseAtRecord = .dar,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )
        .s <- .s[.s$time %in% .obs, ]
        expect_equal(
          .s$b,
          pmin(pmax(.obs - .start, 0) * 5, 10),
          tolerance = 1e-7,
          label = paste("addlKeepsCov", .keep, "doseAtRecord", .dar)
        )
      }
    }
  })

  test_that("a state-lagged fixed-duration infusion reads f() covariates by addlKeepsCov", {
    # wt is 1 before 3, 2 from 3 and 4 from 5; the infusion's data time is 2
    # and its lagged start 2 + s(2) = 3.47
    .m <- rxode2({
      s(0) <- 4
      d/dt(s) <- -0.5 * s
      d/dt(b) <- 0
      alag(b) <- s
      f(b) <- wt
    })
    .d <- rbind(
      data.frame(id = 1, time = c(0, 3, 5), evid = 2, cmt = "b", amt = 0, dur = 0, wt = c(1, 2, 4)),
      data.frame(id = 1, time = 2, evid = 1, cmt = "b", amt = 10, dur = 2, wt = 1),
      data.frame(id = 1, time = c(3.6, 5.3, 6, 8), evid = 0, cmt = "b", amt = 0, dur = 0, wt = c(2, 4, 4, 4))
    )
    for (.keep in c(TRUE, FALSE)) {
      .s <- rxSolve(.m, .d, addlKeepsCov = .keep, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      .s <- .s[!duplicated(.s$time), ]
      .b <- setNames(.s$b, .s$time)
      # addlKeepsCov = TRUE reads wt at the data time (1), FALSE at the lagged
      # start (2)
      expect_equal(unname((.b["5.3"] - .b["3.6"]) / 1.7), if (.keep) 5 else 10, tolerance = 1e-7)
      # the stop removes the rate its start added
      expect_equal(unname(.b["8"] - .b["6"]), 0, tolerance = 1e-7)
    }
  })
})
