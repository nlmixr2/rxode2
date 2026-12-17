rxTest({
  # A state named `E` is symengine's constant `E` (M_E): the dose-history
  # functions of the sensitivity model must keep it a state.
  test_that("dose-history functions of a state named E survive calcSens", {
    for (.f in c("tlast", "tlast0", "tfirst", "tad", "tad0", "tafd", "tafd0")) {
      .m <- rxode2(
        paste0("ka <- exp(tka + eta_ka)\nd/dt(E) <- -ka*E\nx <- ", .f, "(E)"),
        calcSens = "eta_ka", calcJac = TRUE
      )
      .s <- rxSolve(.m, et(amt = 1, cmt = "E") |> et(0:3), c(tka = -1, eta_ka = 0))
      .ref <- rxSolve(
        rxode2(paste0("ka <- exp(tka + eta_ka)\nd/dt(E) <- -ka*E\nx <- ", .f, "(E)")),
        et(amt = 1, cmt = "E") |> et(0:3),
        c(tka = -1, eta_ka = 0)
      )
      expect_equal(.s$x, .ref$x, info = .f)
      # S = d E / d eta_ka = -t * ka * exp(-ka t) at ka = exp(-1)
      .ka <- exp(-1)
      expect_equal(.s$rx__sens_E_BY_eta_ka__, -.s$time * .ka * exp(-.ka * .s$time), tolerance = 1e-5, info = .f)
    }
  })
})
