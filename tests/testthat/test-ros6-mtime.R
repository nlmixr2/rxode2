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

  test_that("a rate guarded at time 0 is read at 0, not at a subnormal time next to it", {
    .m <- rxode2("h = 1\nif (t > 0) h = sin(t)*sin(t)/(t*t)\nd/dt(x) = -lam*h*x\nx(0) = 1")
    .e <- et(c(0, 0.5, 1, 4))
    .ref <- rxSolve(.m, c(lam = 0.3), .e, method = "dop853", atol = 1e-12, rtol = 1e-12)$x
    for (.me in c("ros6", "ros43", "ros54p")) {
      .x <- rxSolve(.m, c(lam = 0.3), .e, method = .me, atol = 1e-8, rtol = 1e-8)$x
      expect_equal(.x, .ref, tolerance = 1e-6, info = .me)
    }
  })
})
