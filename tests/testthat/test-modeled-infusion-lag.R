rxTest({
  # A modeled rate()/dur() infusion of 10 into a, which loses nothing, lasts
  # 2 h from where its lag placed its start.  With alag(a) <- s, s decaying
  # from 4, the lag is read at the dose's data time where the solve stops
  # there (the data record's hidden record with addlKeepsCov = FALSE) and
  # from the initial state otherwise; the stop comes 2 h after the start.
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
  # no record at a dose's data time (2, 5) or at the start or stop times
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

  test_that("a modeled infusion with a state-dependent lag stops 2 h after its start", {
    .m <- .mil("s")
    .s2 <- 2 + 4 * exp(-1)
    for (.rate in c(-1, -2)) {
      .lab <- if (.rate == -1) "rate()" else "dur()"
      .milCheck(.m, .milData(.rate, 0), .s2, FALSE, paste(.lab, "one dose"))
      .milCheck(.m, .milData(.rate, 0), 6, TRUE, paste(.lab, "one dose"))
      .milCheck(.m, .milData(.rate, 1), c(.s2, 9), FALSE, paste(.lab, "addl"))
      .milCheck(.m, .milData(.rate, 1), c(6, 9), TRUE, paste(.lab, "addl"))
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
    # a reset at 10 empties a and starts s again from s0; the second dose's
    # lag is read 2 h after the reset
    .d <- rbind(
      data.frame(id = 1, time = c(2, 12), evid = 1, cmt = "a", amt = 10, rate = -2),
      data.frame(id = 1, time = 10, evid = 3, cmt = "a", amt = 0, rate = 0),
      data.frame(id = 1, time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0)
    )
    .d <- .d[order(.d$time), ]
    .s <- rxSolve(.m, .d, c(s0 = 4), atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    .exact <- ifelse(.obs < 10, .milInf(.obs, 2 + 4 * exp(-1)), .milInf(.obs, 12 + 4 * exp(-1)))
    expect_equal(.s$a, .exact, tolerance = 1e-7)
    # two subjects with their own s0, solved on two threads
    .d2 <- rbind(
      data.frame(id = 1:2, time = 2, evid = 1, cmt = "a", amt = 10, rate = -2),
      data.frame(id = rep(1:2, each = length(.obs)), time = .obs, evid = 0, cmt = "a", amt = 0, rate = 0)
    )
    .s2 <- rxSolve(
      .m,
      .d2,
      data.frame(id = 1:2, s0 = c(4, 2)),
      cores = 2,
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame"
    )
    expect_equal(.s2$a, c(.milInf(.obs, 2 + 4 * exp(-1)), .milInf(.obs, 2 + 2 * exp(-1))), tolerance = 1e-7)
  })

  test_that("a modeled infusion with a covariate-dependent lag is unchanged", {
    # L is 1 at the dose (t = 2) and 0.2 from t = 3.5, before the stop; the
    # start reads L at the dose record and the stop follows 2 h later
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
})
