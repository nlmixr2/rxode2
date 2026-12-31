test_that("constant small integer powers in a model agree with R's `^`", {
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
    expect_equal(unname(got), ref, tolerance = 1e-13, info = paste("x =", x))
  }
})

test_that("a fractional power agrees with R's `^` for every kind of base", {
  mod <- rxode2({
    c1 <- x^0.75
    c2 <- x^-0.5
    v1 <- x^p
  })
  xs <- c(1e-300, 1e-3, 0.3, 1, 2.5, 40, 1e100, 1.7e308, 0, -1.7, Inf, NaN)
  ps <- c(0.75, -0.5, 1 / 3, 2.5, -15.5, 17.5, 3, 20, 0)
  # Windows' R_pow() may use long double arithmetic, as `^` does
  for (p in ps) {
    s <- rxSolve(mod, params = data.frame(x = xs, p = p), events = et(0), safePow = FALSE, returnType = "data.frame")
    expect_identical(s$c1, xs^0.75, info = paste("p =", p))
    expect_identical(s$c2, xs^-0.5, info = paste("p =", p))
    if (p == 3) {
      expect_equal(s$v1, xs^p, tolerance = 1e-13)
    } else {
      expect_identical(s$v1, xs^p, info = paste("p =", p))
    }
  }
  # a zero base with a negative power still follows safePow
  s <- rxSolve(mod, params = c(x = 0, p = -0.5), events = et(0), returnType = "data.frame")
  expect_equal(s$v1, .Machine$double.eps^-0.5)
})
