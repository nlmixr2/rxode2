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
})
