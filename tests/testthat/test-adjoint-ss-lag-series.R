rxTest({
  # A periodic steady state with an estimated lag, decaying slowly: the series over the periods is long, and the period
  # is transposed once for it (rxAdjSsPeriod).  The adjoint gradient against the forward sensitivities
  .txt <- paste0(
    "cl <- exp(tcl); v <- exp(tv); q <- exp(tq); vp <- exp(tvp)\n",
    "rate(center) <- exp(tr)\nalag(center) <- exp(tlag)\n",
    "d/dt(center) <- -(cl + q)/v*center + q/vp*peri\n",
    "d/dt(peri) <- q/v*center - q/vp*peri\n"
  )
  .p <- c(tcl = 1, tv = 3.4, tq = 0.8, tvp = 3.6, tr = 3.6, tlag = -0.9)
  .obs <- c(1.1, 2.3, 4.6, 7.1, 10.3, 13.2, 17.7, 25.3, 31.1, 37.7, 47.3)

  test_that("steady state with a lag: adjoint gradient against the forward sensitivities", {
    .ev <- et(amt = 100, rate = -1, ss = 1, ii = 12, addl = 1, cmt = "center") |> et(.obs)
    .fwd <- rxSolve(
      rxode2(.txt, calcSens = names(.p)),
      .ev,
      params = .p,
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 1000,
      returnType = "data.frame"
    )
    .adj <- rxSolveAdjointRk4(
      .txt,
      .ev,
      params = .p,
      calcSens = names(.p),
      method = "liblsodaadj",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 1000
    )
    for (.s in c("center", "peri")) {
      for (.n in names(.p)) {
        .col <- paste0("rx__sens_", .s, "_BY_", .n, "__")
        .ref <- .fwd[[.col]]
        expect_equal(.adj[[.col]], .ref, tolerance = 1e-7, label = .col)
      }
    }
  })
})
