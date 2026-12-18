rxTest({
  # d/dx ifelse(c, yes, no) is ifelse(c, d(yes), d(no)): the untaken branch's
  # derivative (NaN/Inf there) must never be multiplied by the 0 indicator
  test_that("ifelse() derivative is NaN-safe in the untaken branch", {
    .s <- rxS("y <- ifelse(x > 0, exp(eta*x), log1p(eta*x))")
    .d <- eval(parse(text = 'assign("rxTmpD", with(.s, D(y, eta)), envir=.s)'))
    .f0 <- function(x, eta) ifelse(x > 0, exp(eta * x), log1p(eta * x))
    for (.route in c(TRUE, FALSE)) {
      withr::local_options(rxode2.symengineC = .route)
      .txt <- rxFromSE(.d)
      .f <- function(x, eta) eval(parse(text = .txt))
      # x = 1, eta = -3: the untaken log1p(-3) is NaN
      expect_true(is.finite(.f(1, -3)))
      expect_equal(.f(1, -3), exp(-3))
      # x = 1, eta = -1: the untaken derivative x/(1+eta*x) divides by 0
      expect_equal(.f(1, -1), exp(-1))
      # x = -0.5, eta = 0.5: the taken branch is log1p(eta*x)
      h <- 1e-6
      fd <- (.f0(-0.5, 0.5 + h) - .f0(-0.5, 0.5 - h)) / (2 * h)
      expect_equal(.f(-0.5, 0.5), fd, tolerance = 1e-6)
      # x = -2, eta = 1: the model itself is NaN there, its derivative x/(1+eta*x) is 2
      expect_equal(.f(-2, 1), 2)
      # the untaken exp() branch gets no say either
      expect_equal(.f(0.5, 0.2), 0.5 * exp(0.1))
    }
  })

  test_that("an ifelse() indicator times a factor moves the factor into the branch", {
    for (.route in c(TRUE, FALSE)) {
      withr::local_options(rxode2.symengineC = .route)
      expect_equal(rxFromSE("Derivative(ifelse(c, a, b), a)"), "ifelse(c, 1, 0)")
      expect_equal(rxFromSE("Derivative(ifelse(c, a, b), b)"), "ifelse(c, 0, 1)")
      expect_equal(rxFromSE("rxGt(a, 0)*k"), "(a>0)*k")
      expect_equal(rxFromSE("ifelse(c, 1, 0)*d"), "ifelse(c, d, 0)")
      expect_equal(rxFromSE("k*ifelse(c, 0, a + b)"), "ifelse(c, 0, k*(a+b))")
      expect_equal(rxFromSE("ifelse(c, 2, 0)*d"), "ifelse(c, 2*d, 0)")
      expect_equal(rxFromSE("ifelse(c, 0, 1)/eta"), "ifelse(c, 0, 1/eta)")
      expect_equal(rxFromSE("-ifelse(c, 0, 1)/eta"), "ifelse(c, 0, -(1/eta))")
      expect_equal(rxFromSE("-ifelse(c, 1, 0)*d"), "ifelse(c, -d, 0)")
      expect_equal(rxFromSE("ifelse(c, 0, x)/(1 + x*eta)"), "ifelse(c, 0, x/(1+x*eta))")
      # commas and parentheses inside the pieces
      expect_equal(
        rxFromSE("ifelse(max(a, b) > 0, beta(x, y), 0)*d"),
        "ifelse((max(a,b)>0), (beta(x,y))*d, 0)"
      )
      # a denominator ifelse() is left alone: 1/0 there is the model's own
      expect_equal(rxFromSE("d/ifelse(c, 1, 0)"), "d/ifelse(c, 1, 0)")
    }
  })
})
