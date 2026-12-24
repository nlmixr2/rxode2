rxTest({
  # Forward event sensitivities of f() read the covariates the way f() does: a
  # bolus at the time the dose arrives, not at the dose record (with a modeled
  # alag() and a covariate that changes between the record and the arrival,
  # d(f)/dp used the record's value); with doseAtRecord a data infusion, and
  # always a modeled rate()/dur(), at the dose record.  One dose, no addl.
  .ev <- .esCovEv(c(1, 2, 2.5, 4, 5, 8, 12))
  .ob <- .ev$time[.ev$evid == 0]

  test_that("d(f)/dp reads the covariates as f() does, with a lag", {
    # linear, spline and pchip: the covariate also moves with the arrival time,
    # which the lag column carries through its slope there
    for (.ci in .esCovInterp) {
      expect_lt(max(.esCovFirst("base", .ev, .ob, covsInterpolation = .ci)), 1e-6, label = .ci)
      expect_lt(max(.esCovFirst("tw", .ev, .ob, covsInterpolation = .ci)), 1e-6, label = paste("alag() reads it", .ci))
    }
  })

  test_that("f() reading the covariate without a lag stays right", {
    for (.ci in .esCovInterp) {
      expect_lt(max(.esCovFirst("nolag", .ev, .ob, covsInterpolation = .ci)), 1e-6, label = .ci)
    }
  })

  test_that("doseAtRecord: a lagged data infusion's d(f)/dp reads as f() does", {
    # a data duration, and a data rate (f() moves the stop): no observation at
    # the end of the duration (5)
    for (.k in c("dur", "rate")) {
      .evi <- .ev
      .evi[[.k]] <- c(if (.k == "dur") 2 else 160, rep(0, 7))
      for (.dar in c(FALSE, TRUE)) {
        for (.ci in c("locf", "linear")) {
          .e <- .esCovFirst(
            if (.dar) "base1" else "base",
            .evi,
            setdiff(.ob, 5),
            doseAtRecord = .dar,
            covsInterpolation = .ci
          )
          expect_lt(max(.e), 1e-6, label = paste(.k, .dar, .ci))
        }
      }
    }
  })

  test_that("a lagged modeled rate()/dur() infusion: d(f)/dp reads the start record, as f() does", {
    # mrateWT: rate() reads the covariate too (locf, nocb and linear: a rate()
    # reading a spline or pchip covariate is not exact yet)
    for (.k in c("mdur", "mrate", "mrateWT")) {
      .evm <- .ev
      .evm$time[6] <- 4.5
      .evm$rate <- c(if (.k == "mdur") -2 else -1, rep(0, 7))
      for (.dar in c(FALSE, TRUE)) {
        for (.ci in c("locf", "nocb", "linear")) {
          # mrateWT: the second-order model cannot follow a rate re-read while it runs
          .e <- .esCovFirst(
            .k,
            .evm,
            .evm$time[.evm$evid == 0],
            doseAtRecord = .dar,
            covsInterpolation = .ci,
            rateAtDoseTime = TRUE,
            durAtDoseTime = TRUE
          )
          expect_lt(max(.e), 1e-6, label = paste(.k, .dar, .ci))
        }
      }
    }
  })
})
