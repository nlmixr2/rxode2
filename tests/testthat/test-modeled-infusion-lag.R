rxTest({
  # A modeled rate()/dur() infusion into a, which loses nothing, stops one
  # duration after its lagged start.  alag(a) <- s reads a decaying state at
  # the dose's data time, addl repeats and addlKeepsCov = TRUE included.
  .mil <- function(.lag) {
    rxode2(paste0(
      "s(0) <- 4\nd/dt(s) <- -0.5 * s\nd/dt(a) <- 0\n",
      "alag(a) <- ", .lag, "\ndur(a) <- 2\nrate(a) <- 5"
    ))
  }
  .milInf <- function(t, on) pmin(pmax(t - on, 0) * 5, 10)
  .milMethods <- list(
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
  # no record at a dose's data time or at a start or stop
  .milObs <- c(1, 3, 4.5, 6.5, 7.5, 9.5, 10.5, 14)
  .milData <- function(.rate, .addl) {
    rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, rate = .rate, ii = 3 * .addl, addl = .addl),
      data.frame(id = 1, time = .milObs, evid = 0, cmt = "a", amt = 0, rate = 0, ii = 0, addl = 0)
    )
  }
  # checks a against its closed form and that each dose is infused whole
  .milCheck <- function(.m, .d, .on, .keep, .lab) {
    .exact <- Reduce(`+`, lapply(.on, function(.x) .milInf(.milObs, .x)))
    for (.m1 in .milMethods) {
      .l <- paste(.lab, .m1$method, if (isTRUE(.m1$dense)) "dense", "addlKeepsCov", .keep)
      .s <- do.call(
        rxSolve,
        c(list(.m, .d, addlKeepsCov = .keep, atol = 1e-10, rtol = 1e-10, returnType = "data.frame"), .m1)
      )
      expect_equal(.s$a, .exact, tolerance = 1e-7, label = .l)
      expect_equal(.s$a[length(.milObs)], 10 * length(.on), tolerance = 1e-10, label = paste(.l, "infused"))
    }
  }

  test_that("a modeled infusion with a state-dependent lag stops one duration after its start", {
    .m <- .mil("s")
    .on <- function(t) t + 4 * exp(-0.5 * t)
    for (.rate in c(-1, -2)) {
      .lab <- if (.rate == -1) "rate()" else "dur()"
      for (.keep in c(FALSE, TRUE)) {
        .milCheck(.m, .milData(.rate, 0), .on(2), .keep, paste(.lab, "one dose"))
        .milCheck(.m, .milData(.rate, 1), .on(c(2, 5)), .keep, paste(.lab, "addl"))
      }
    }
  })

  test_that("a modeled infusion with a state-dependent lag written with rxode2 evid codes", {
    # the translated records carry no covariates and no stops; translated
    # again, each start still reads the lag at its data time
    .m <- .mil("s")
    .mv <- rxModelVars(.m)
    .old <- .mv
    .old$needSort <- bitwAnd(.mv$needSort, bitwNot(32L))
    .on <- function(t) t + 4 * exp(-0.5 * t)
    for (.rate in c(-1, -2)) {
      .d <- as.data.frame(etTrans(.milData(.rate, 1), .old, addlKeepsCov = TRUE))
      .d <- .d[.d$EVID != 8L, c("ID", "TIME", "EVID", "AMT", "II")]
      names(.d) <- tolower(names(.d))
      for (.keep in c(FALSE, TRUE)) {
        .milCheck(.m, .d, .on(c(2, 5)), .keep, paste(if (.rate == -1) "rate()" else "dur()", "rxode2 evid"))
      }
    }
  })

  test_that("a modeled infusion with a lag that reads no state is unchanged", {
    .m <- .mil("0.5")
    for (.rate in c(-1, -2)) {
      for (.keep in c(FALSE, TRUE)) {
        .milCheck(.m, .milData(.rate, 1), c(2.5, 5.5), .keep, if (.rate == -1) "rate()" else "dur()")
      }
    }
  })

  test_that("a modeled infusion with a state-dependent lag after a reset and with two subjects", {
    .m <- rxode2(paste0(
      "s(0) <- s0\nd/dt(s) <- -0.5 * s\nd/dt(a) <- 0\n",
      "alag(a) <- s\ndur(a) <- 2\nrate(a) <- 5"
    ))
    .obs <- c(1, 3, 4.5, 6.5, 7.5, 9.5, 11, 12.5, 14.5, 16.5, 20)
    # the reset empties a and restarts s from s0
    .d <- rbind(
      data.frame(id = 1, time = c(2, 12), evid = 1, cmt = "a", amt = 10, rate = -2),
      data.frame(id = 1, time = 10, evid = 3, cmt = "a", amt = 0, rate = 0),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0)
    )
    .d <- .d[order(.d$time), ]
    .s <- rxSolve(.m, .d, c(s0 = 4), atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    .exact <- ifelse(.obs < 10, .milInf(.obs, 2 + 4 * exp(-1)), .milInf(.obs, 12 + 4 * exp(-1)))
    expect_equal(.s$a, .exact, tolerance = 1e-7)
    # each dose infused whole, before the reset and at the end
    expect_equal(.s$a[.obs %in% c(9.5, 20)], c(10, 10), tolerance = 1e-10)
    # two subjects with their own s0, on two threads
    .d2 <- rbind(
      data.frame(id = 1:2, time = 2, evid = 1, cmt = "a", amt = 10, rate = -2),
      data.frame(id = rep(1:2, each = length(.obs)), time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0)
    )
    for (.keep in c(FALSE, TRUE)) {
      .s2 <- rxSolve(
        .m,
        .d2,
        data.frame(id = 1:2, s0 = c(4, 2)),
        addlKeepsCov = .keep,
        cores = 2,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      .on <- 2 + c(4, 2) * exp(-1)
      expect_equal(.s2$a, c(.milInf(.obs, .on[1]), .milInf(.obs, .on[2])), tolerance = 1e-7, label = .keep)
      expect_equal(.s2$a[.s2$time == 20], c(10, 10), tolerance = 1e-10, label = paste(.keep, "infused"))
    }
  })

  test_that("a modeled infusion with a covariate-dependent lag is unchanged", {
    # L changes after the start, before the stop
    .m <- rxode2({
      d/dt(a) <- 0
      alag(a) <- L
      dur(a) <- 2
    })
    .obs <- c(1, 3, 4.5, 6.5, 7.5, 9.5)
    .d <- rbind(
      data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, rate = -2, L = 1),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0, L = ifelse(.obs < 3.5, 1, 0.2))
    )
    for (.m1 in .milMethods) {
      .l <- paste(.m1$method, if (isTRUE(.m1$dense)) "dense")
      .s <- do.call(rxSolve, c(list(.m, .d, returnType = "data.frame"), .m1))
      expect_equal(.s$a, .milInf(.obs, 3), tolerance = 1e-7, label = .l)
      # L missing on the dose record is filled from the record before it
      .dn <- .d
      .dn$L[1] <- NA
      .dn$L[.dn$time == 1] <- 0.7
      .s <- do.call(rxSolve, c(list(.m, .dn, returnType = "data.frame"), .m1))
      expect_equal(.s$a, .milInf(.obs, 2.7), tolerance = 1e-7, label = paste(.l, "NA covariate"))
    }
  })

  test_that("a modeled infusion whose covariate lag changes before its start is unchanged", {
    # the lag, start and stop all read L at the dose's data time.  L changes
    # inside the lag (a record there, locf) or only toward a later record
    # (linear interpolation)
    .m <- rxode2({
      d/dt(a) <- 0
      alag(a) <- L
      dur(a) <- 2
      rate(a) <- 5
    })
    .cases <- list(
      list(obs = c(1, 2.5, 3.5, 4.5, 5.5, 6.5, 9.5), interp = "locf"),
      list(obs = c(1, 4, 6.5, 9.5), interp = "linear")
    )
    for (.c in .cases) {
      for (.rate in c(-1, -2)) {
        .d <- rbind(
          data.frame(id = 1, time = 2, evid = 1, cmt = "a", amt = 10, rate = .rate, L = 1),
          data.frame(id = 1, time = .c$obs, evid = 0, cmt = "a", amt = 0, rate = 0, L = ifelse(.c$obs <= 2, 1, 0.2))
        )
        for (.m1 in .milMethods) {
          .l <- paste(.c$interp, if (.rate == -1) "rate()" else "dur()", .m1$method, if (isTRUE(.m1$dense)) "dense")
          .s <- do.call(
            rxSolve,
            c(
              list(
                .m,
                .d,
                covsInterpolation = .c$interp,
                atol = 1e-10,
                rtol = 1e-10,
                returnType = "data.frame"
              ),
              .m1
            )
          )
          expect_equal(.s$a, .milInf(.c$obs, 3), tolerance = 1e-7, label = .l)
          expect_equal(.s$a[length(.c$obs)], 10, tolerance = 1e-10, label = paste(.l, "infused"))
        }
      }
    }
  })
})
