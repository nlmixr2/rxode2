rxTest({
  # Higher-order forward event sensitivities of f() read the covariates as f()
  # does (dF, d2F and d3F at the arrival), while the rows of a lag that reads a
  # covariate keep the dose record's (d3F read as alag() reads), and so do the
  # rate() rows of d3F; two doses, no addl.  The first-order checks are in
  # test-event-sens-covariate-at-record.R.
  .ev <- .esCovEv(c(1, 2, 2.5, 4, 6.5, 8, 9.5, 12))
  .ev$evid[.ev$time == 8] <- 1
  .ev$amt[.ev$time == 8] <- 160
  .ev$cmt[.ev$time == 8] <- "depot"
  .ob <- .ev$time[.ev$evid == 0]

  for (.nm in c("base", "tw", "mrate", "mdur")) {
    test_that(paste("second and third order:", .nm), {
      .evi <- .ev
      if (.nm %in% c("mrate", "mdur")) {
        .evi$rate <- ifelse(.evi$evid == 1, if (.nm == "mrate") -1 else -2, 0)
      }
      for (.ci in .esCovInterp) {
        .w <- .esCovHigher(.nm, .evi, .ob, covsInterpolation = .ci)
        expect_gt(.w[["n2"]], 0)
        expect_gt(.w[["n3"]], 0)
        expect_lt(.w[["second"]], 1e-6, label = paste(.nm, .ci, "second order"))
        expect_lt(.w[["third"]], 1e-6, label = paste(.nm, .ci, "third order"))
      }
    })
  }

  test_that("second and third order: rate() reading the covariate (its rows of d3F)", {
    # one dose; locf, nocb and linear (a rate() reading a spline or pchip
    # covariate is not exact yet)
    .ev1 <- .esCovEv(c(1, 2, 2.5, 4, 6.5, 8, 9.5, 12), rate = -1)
    for (.ci in c("locf", "nocb", "linear")) {
      .w <- .esCovHigher("mrateWT", .ev1, .ev1$time[.ev1$evid == 0], covsInterpolation = .ci, rateAtDoseTime = TRUE)
      expect_gt(.w[["n3"]], 0)
      expect_lt(.w[["second"]], 1e-6, label = paste(.ci, "second order"))
      expect_lt(.w[["third"]], 1e-6, label = paste(.ci, "third order"))
    }
  })
})
