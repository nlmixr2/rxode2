rxTest({
  test_that("liblsoda stops at the pushed doses of a delay() model", {
    # A steady-state infusion with a long lag time pushes its own starts and
    # stops.  With the second or a later one pending, the index macros (no
    # parentheses) read before the array, liblsoda stepped past the dose and
    # then failed with "illegal input" when it had to go back to it.
    m <- rxode2({
      d/dt(depot) <- -1.1 * depot
      d/dt(x) <- 1.1 * depot - 0.4 * x + 0.3 * delay(x, 0.1)
      alag(depot) <- 14
    })
    e <- et(amt = 100, rate = 10, ii = 12, ss = 1, cmt = "depot") |>
      et(c(1, 6, 11.9, 14, 20))
    ref <- rxSolve(m, e, atol = 1e-12, rtol = 1e-12)
    for (tol in c(1e-4, 1e-6, 1e-8, 1e-10)) {
      expect_no_warning(s <- rxSolve(m, e, method = "liblsoda", dense = TRUE, atol = tol, rtol = tol))
      expect_equal(s$x, ref$x, tolerance = 100 * tol)
      expect_equal(s$depot, ref$depot, tolerance = 100 * tol)
    }
  })
})
