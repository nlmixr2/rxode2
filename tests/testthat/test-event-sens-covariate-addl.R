rxTest({
  # f() of a lagged dose and its addl repeats reads the covariates as the solve
  # does: imputed at the arrival (addlKeepsCov = FALSE) or the dose record's
  # (addlKeepsCov = TRUE), for every interpolation, with or without doseAtRecord
  # (which a bolus does not use); a linear/spline/pchip covariate moves with the
  # arrival, so the lag column carries its slope
  .ev <- .esCovEv(ii = 4, addl = 2)
  # no observation at an arrival (3, 7, 11): the state has a kink there
  .ob <- .ev$time[.ev$evid == 0]

  test_that("an addl bolus with a lag: f() read at the arrival or the dose record", {
    for (.akc in c(FALSE, TRUE)) {
      for (.ci in .esCovInterp) {
        for (.dar in c(FALSE, TRUE)) {
          .e <- .esCovFirst("base", .ev, .ob, addlKeepsCov = .akc, covsInterpolation = .ci, doseAtRecord = .dar)
          expect_lt(max(.e), 1e-6, label = paste("addlKeepsCov", .akc, .ci, "doseAtRecord", .dar))
        }
      }
    }
  })

  test_that("an addl bolus whose alag() reads the covariate too", {
    for (.akc in c(FALSE, TRUE)) {
      for (.ci in .esCovInterp) {
        .e <- .esCovFirst("tw", .ev, .ob, addlKeepsCov = .akc, covsInterpolation = .ci)
        expect_lt(max(.e), 1e-6, label = paste("addlKeepsCov", .akc, .ci))
      }
    }
  })

  test_that("THETA[n] in alag(), dotted names and a covariate named like a constant", {
    .evE <- .ev
    .evE$E <- .evE$WT
    for (.ci in .esCovInterp) {
      expect_lt(max(.esCovFirst("names", .evE, .ob, covsInterpolation = .ci)), 1e-6, label = .ci)
    }
  })
})
