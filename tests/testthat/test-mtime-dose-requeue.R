rxTest({
  # rxode2#1663: a state-dependent mtime() requeued at a dose's time applied
  # the dose a second time
  test_that("mtime() requeued at a dose time applies the dose once", {
    mB <- rxode2({
      central(0) <- 10
      d / dt(central) <- -0.1 * central
      mtime(tm) <- 1 + 0.1 * central
    })
    tObs <- c(0, 0.5, 1, 2, 4)
    ev <- et(amt = 100, time = 1) |> et(tObs)
    expected <- 10 * exp(-0.1 * tObs) + ifelse(tObs >= 1, 100 * exp(-0.1 * (tObs - 1)), 0)
    for (m in c("liblsoda", "dop853", "rk4")) {
      s <- rxSolve(mB, ev, method = m, atol = 1e-10, rtol = 1e-10)
      s <- s[s$time %in% tObs, ]
      expect_equal(s$central, expected, tolerance = 1e-5, label = m)
    }
    # the mtime() record lands where the post-dose state puts it
    s <- rxSolve(mB, et(amt = 100, time = 1) |> et(seq(0, 20, by = 2)))
    tm <- 1 + 0.1 * (10 * exp(-0.1) + 100)
    expect_true(any(abs(s$time - tm) < 1e-6))
  })
})
