rxTest({
  test_that("eventSens = 'fd' replace / multiply / turn-off records act on the sensitivities", {
    txt <- "d/dt(depot) <- -ka*depot; d/dt(central) <- ka*depot - cl*central"
    mj <- rxode2(txt, calcSens = c("ka", "cl"), eventSens = "jump")
    mf <- rxode2(txt, calcSens = c("ka", "cl"), eventSens = "fd")
    p <- c(ka = 0.5, cl = 0.1)
    for (ev in list(
      et(amt = 100) |> et(amt = 30, time = 4, evid = 5, cmt = "central"),
      et(amt = 100) |> et(amt = 0.5, time = 4, evid = 6, cmt = "central"),
      et(amt = 100) |> et(time = 4, evid = 2, cmt = "-central")
    )) {
      ev <- ev |> et(seq(0.5, 10, by = 0.5))
      sj <- rxSolve(mj, p, ev, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      sf <- rxSolve(mf, p, ev, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      expect_equal(sf, sj, tolerance = 1e-6)
    }
  })
})
