rxTest({
  # second and third order of f() reading a covariate for a lagged infusion
  # with an addl repeat: a data duration (f() at the arrival; its stop's window
  # reads f() as the start did), a data rate and a modeled rate() (f() at the
  # dose record), a modeled dur() and rate() (f() at the dose record; their
  # stop reads f() as the start did), for each addlKeepsCov
  .kinds <- list(
    ddur = list(model = "base", dose = list(dur = 2)),
    drate = list(model = "base", dose = list(rate = 160)),
    mdur = list(model = "mdur", dose = list(rate = -2)),
    mrate = list(model = "mrate", dose = list(rate = -1))
  )
  .obs <- c(1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14)

  for (.k in names(.kinds)) {
    test_that(paste("second and third order, a lagged addl infusion:", .k), {
      .ev <- do.call(.esCovEv, c(list(.obs, ii = 4, addl = 1), .kinds[[.k]]$dose))
      for (.akc in c(FALSE, TRUE)) {
        for (.ci in .esCovInterp) {
          .w <- .esCovHigher(.kinds[[.k]]$model, .ev, .obs, covsInterpolation = .ci, addlKeepsCov = .akc)
          .lab <- paste(.k, .ci, "addlKeepsCov", .akc)
          expect_gt(.w[["n3"]], 0)
          expect_lt(.w[["second"]], 1e-6, label = paste(.lab, "second order"))
          expect_lt(.w[["third"]], 1e-6, label = paste(.lab, "third order"))
        }
      }
    })
  }
})
