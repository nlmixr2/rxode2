rxTest({
  test_that("a Rosenbrock step starting at a model time takes the branch after it", {
    m <- rxode2("mtime(m1) = 1.7
    mtime(m2) = 6.1
    d/dt(depot) = -1.35*depot
    d/dt(central) = 1.35*depot*(1 + (t > m1)) - 0.135*central*(1 + 2*(t > m2))")
    ev <- et(amt = 100, cmt = "depot") |>
      et(c(1, 3, 6, 7, 9, 12, 24))
    ref <- rxSolve(m, ev, method = "dop853", atol = 1e-12, rtol = 1e-12)$central
    for (me in c("ros6", "ros43", "ros54p")) {
      expect_equal(rxSolve(m, ev, method = me, atol = 1e-8, rtol = 1e-8)$central, ref, tolerance = 1e-6, info = me)
    }
  })
})
