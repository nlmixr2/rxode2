rxTest({
  # A state named `E` is symengine's constant `E` (M_E): the dose-history
  # functions of the sensitivity model must keep it a state.
  test_that("dose-history functions of a state named E survive calcSens", {
    for (.f in c(
      "tlast",
      "tlast0",
      "tfirst",
      "tad",
      "tad0",
      "tafd",
      "tafd0",
      "tfirst0",
      "dose",
      "dose0",
      "podo",
      "podo0"
    )) {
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
  test_that("bare podo() after d/dt(E) and delay(E, T) survive calcSens", {
    .ev <- et(amt = 1, cmt = 1) |> et(seq(0, 4, by = 0.5))
    .p <- c(tka = -1, eta_ka = 0)
    .m <- rxode2("ka <- exp(tka + eta_ka)\nd/dt(E) <- -ka*E\nx <- podo()", calcSens = "eta_ka")
    expect_equal(rxSolve(.m, .ev, .p)$x, rep(1, 9))
    .sE <- rxSolve(rxode2("ka <- exp(tka + eta_ka)\nd/dt(E) <- -ka*delay(E, 1)", calcSens = "eta_ka"), .ev, .p)
    .sA <- rxSolve(rxode2("ka <- exp(tka + eta_ka)\nd/dt(A) <- -ka*delay(A, 1)", calcSens = "eta_ka"), .ev, .p)
    expect_equal(.sE$E, .sA$A)
    expect_equal(.sE$rx__sens_E_BY_eta_ka__, .sA$rx__sens_A_BY_eta_ka__)
  })
  test_that("transit() into a state named E survives calcSens", {
    .ev <- et(amt = 1, cmt = 1) |> et(seq(0.5, 6, by = 0.5))
    .p <- c(tka = -1, eta_ka = 0, mtt = 2)
    for (.tr in c("transit(3, mtt)", "transit(3, mtt, 0.8)")) {
      .sE <- rxSolve(
        rxode2(paste0("ka <- exp(tka + eta_ka)\nd/dt(E) <- ", .tr, " - ka*E"), calcSens = "eta_ka"),
        .ev,
        .p
      )
      .sA <- rxSolve(
        rxode2(paste0("ka <- exp(tka + eta_ka)\nd/dt(A) <- ", .tr, " - ka*A"), calcSens = "eta_ka"),
        .ev,
        .p
      )
      expect_equal(.sE$E, .sA$A, info = .tr)
      expect_equal(.sE$rx__sens_E_BY_eta_ka__, .sA$rx__sens_A_BY_eta_ka__, info = .tr)
    }
  })
})
