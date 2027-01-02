suppressMessages(library(rxode2))

rxTest({
  test_that("rxSolveAdjoint() gives the alag() column for every arrival time (#3269)", {
    m <- rxode2("d/dt(a) = -0.3 * a\nalag(a) = 3 * k")
    ## 3 * 0.1 is one ulp above the grid point 0.3
    for (k in c(0.1, 0.2, 0.05)) {
      s <- rxSolveAdjoint(m, c(k = k), et(amt = 1) |> et(c(1, 2)), calcSens = "k")
      expect_equal(s$rx__sens_a_BY_k__, 0.9 * exp(-0.3 * (c(1, 2) - 3 * k)), tolerance = 1e-6)
    }
    ## the value before a later arrival is read at the arrival, not 0.01 before it
    s <- rxSolveAdjoint(m, c(k = 0.1), et(amt = 1) |> et(amt = 1, time = 5) |> et(c(6, 8)), calcSens = "k")
    t <- c(6, 8)
    expect_equal(s$rx__sens_a_BY_k__, 0.9 * (exp(-0.3 * (t - 0.3)) + exp(-0.3 * (t - 5.3))), tolerance = 1e-6)
  })

  test_that("rxSolveAdjoint() differentiates every addl dose of f() and alag()", {
    ev <- et(amt = 1, ii = 5, addl = 1) |> et(c(6, 8))
    t <- c(6, 8)
    m <- rxode2("d/dt(a) = -0.3 * a\nf(a) = k")
    s <- rxSolveAdjoint(m, c(k = 1), ev, calcSens = "k")
    expect_equal(s$rx__sens_a_BY_k__, exp(-0.3 * t) + exp(-0.3 * (t - 5)), tolerance = 1e-6)
    m <- rxode2("d/dt(a) = -0.3 * a\nalag(a) = 3 * k")
    s <- rxSolveAdjoint(m, c(k = 0.1), ev, calcSens = "k")
    expect_equal(s$rx__sens_a_BY_k__, 0.9 * (exp(-0.3 * (t - 0.3)) + exp(-0.3 * (t - 5.3))), tolerance = 1e-6)
  })
})
