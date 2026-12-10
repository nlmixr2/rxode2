rxTest({
  # rxode2#1662: alag() reads the newind of the dose's own record, and the dose
  # row reports the time the solve used
  mA <- rxode2({
    d / dt(depot) <- -depot
    alag(depot) <- ifelse(newind <= 1, 0.5, 2)
    ni <- newind
  })
  tObs <- c(1, 7, 7.5, 8.5, 9)
  # first dose lands at 0.5 (newind 1), the second at 6 + 2 = 8 (newind 2)
  expected <- 100 * exp(-(tObs - 0.5)) + ifelse(tObs >= 8, 100 * exp(-(tObs - 8)), 0)

  checkSolve <- function(ev, method) {
    s <- as.data.frame(rxSolve(mA, ev, addDosing = TRUE, method = method, atol = 1e-10, rtol = 1e-10))
    expect_false(is.unsorted(s$time), label = method)
    expect_equal(s$time[s$evid == 1], c(0.5, 8), label = method)
    expect_equal(s$depot[s$evid == 0], expected, tolerance = 1e-6, label = method)
  }

  test_that("second dose record reads newind 2 in alag()", {
    ev <- et(amt = 100, time = 0) |> et(amt = 100, time = 6) |> et(tObs)
    for (m in c("liblsoda", "dop853")) {
      checkSolve(ev, m)
    }
  })

  test_that("addl repeat reads newind 2 in alag()", {
    ev <- et(amt = 100, time = 0, ii = 6, addl = 1) |> et(tObs)
    for (m in c("liblsoda", "dop853")) {
      checkSolve(ev, m)
    }
  })
})
