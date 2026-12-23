rxTest({
  test_that("sensitivities of an initial condition that reads another state", {
    skip_if_not_installed("symengine")
    txt <- "d/dt(a) <- -0.1*a\nd/dt(b) <- -0.2*b\na(0) <- 10*k\nb(0) <- 2*a + k\n"
    s <- rxode2(txt, calcSens = "k", eventSens = "jump")
    x <- rxSolve(s, c(k = 1), et(c(0.4, 3, 10)), returnType = "data.frame")
    # b(0) = 21 k
    expect_equal(x$rx__sens_b_BY_k__, 21 * exp(-0.2 * x$time), tolerance = 1e-6)
  })
})
