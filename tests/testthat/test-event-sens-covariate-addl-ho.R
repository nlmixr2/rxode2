rxTest({
  # second and third order of f() reading a covariate through a modeled lag,
  # with addl repeats: the covariate's first to third time derivatives at the
  # arrival (exact for linear, spline and pchip) for each addlKeepsCov
  .ev <- .esCovEv(ii = 4, addl = 2)
  .ob <- .ev$time[.ev$evid == 0]

  for (.akc in c(FALSE, TRUE)) {
    test_that(paste("second and third order, addlKeepsCov =", .akc), {
      for (.ci in .esCovInterp) {
        for (.nm in c("base", "tw")) {
          .w <- .esCovHigher(.nm, .ev, .ob, addlKeepsCov = .akc, covsInterpolation = .ci)
          .lab <- paste(.nm, .ci)
          expect_gt(.w[["n2"]], 0)
          expect_gt(.w[["n3"]], 0)
          expect_lt(.w[["second"]], 1e-6, label = paste(.lab, "second order"))
          expect_lt(.w[["third"]], 1e-6, label = paste(.lab, "third order"))
        }
      }
    })
  }
})
