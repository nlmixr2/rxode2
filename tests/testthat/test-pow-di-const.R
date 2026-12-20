test_that("constant small integer powers in a model agree with R's `^`", {
  skip_on_cran()
  mod <- rxode2({
    p2 <- x^2
    p3 <- x^3
    p4 <- x^4
    m1 <- x^-1
    m2 <- x^-2
    m3 <- x^-3
    m4 <- x^-4
    p5 <- x^5
  })
  xs <- c(0.3, 1, 2.5, -1.7, 1e-3, 40, -0.4, 1e100, -1e100, Inf, -Inf, NaN)
  for (x in xs) {
    s <- rxSolve(mod, params = c(x = x), events = et(0), returnType = "data.frame")
    ref <- c(x^2, x^3, x^4, x^-1, x^-2, x^-3, x^-4, x^5)
    got <- unlist(s[1, c("p2", "p3", "p4", "m1", "m2", "m3", "m4", "p5")])
    expect_equal(unname(got[1:8]), ref, tolerance = 1e-13, info = paste("x =", x))
    # exact: R_pow_di's multiplication order (finite, non-overflowing results only)
    if (is.finite(x) && abs(x) < 1e50 && abs(x) > 1e-50) {
      x2 <- x * x
      exact <- c(x2, x * x2, x2 * x2, 1 / x, 1 / x2, 1 / (x * x2), 1 / (x2 * x2))
      expect_identical(unname(got[1:7]), exact, info = paste("x =", x))
    }
  }
})
