rxTest({
  # A classic ss = 2 fixed-duration record moved as a whole by its lag: the lag terms take
  # the rates before the record without its own rate and f() sensitivity forcing (#2864)
  test_that("second-order lag terms leave out the record's own f() forcing", {
    .txt <- "
      param(eka, ecl)
      f(central) <- exp(ecl)
      alag(central) <- exp(-0.3 + eka)
      d/dt(central) <- -0.1*central*(1 + central/(50 + central))
    "
    .p <- c(eka = 0.1, ecl = 0)
    .solve <- function(m, p, dur) {
      .ev <- rbind(
        data.frame(time = c(0, 5, 5 + dur), evid = c(101, 20120, 20120), amt = c(50, 30, -30), ii = c(0, 12, 0)),
        data.frame(time = c(6.1, 7.6, 11, 21.5, 26, 40), evid = 0, amt = 0, ii = 0)
      )
      as.data.frame(rxSolve(
        m,
        p,
        .ev[order(.ev$time), ],
        atol = 1e-11,
        rtol = 1e-11,
        ssAtol = 1e-11,
        ssRtol = 1e-11,
        maxSS = 10000L
      ))
    }
    .m1 <- rxode2(.txt, calcSens = names(.p))
    .m2 <- rxode2(.txt, calcSens = names(.p), calcSens2 = names(.p))
    .h <- c(0, 1e-4)
    # shorter than ii, and longer, with two of its infusions running at the record
    for (.dur in c(2, 15)) {
      .s <- .solve(.m2, .p, .dur)
      .fd <- (.solve(.m1, .p + .h, .dur)$rx__sens_central_BY_eka__ -
        .solve(.m1, .p - .h, .dur)$rx__sens_central_BY_eka__) /
        2e-4
      expect_equal(.s$rx__sens_central_BY_eka_BY_ecl__, .fd, tolerance = 1e-6, label = paste("dur", .dur))
      expect_equal(.s$rx__sens_central_BY_ecl_BY_eka__, .fd, tolerance = 1e-6, label = paste("dur", .dur))
    }
  })
})
