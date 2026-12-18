test_that("derivatives of comparisons and of an ifelse() condition drop out of a compound expression", {
  skip_if_not_installed("symengine")
  .s <- rxS("y = ifelse(x*z > 1, exp(x*z), 3*x)")
  .d1 <- eval(parse(text = 'assign(".d1", with(.s, D(y, x)), envir = .s)'))
  .d2 <- eval(parse(text = 'assign(".d2", with(.s, D(D(y, x), x)), envir = .s)'))
  .t1 <- rxFromSE(.d1)
  .t2 <- rxFromSE(.d2)
  for (.t in c(.t1, .t2)) {
    expect_false(grepl("Subs|Derivative|tanh", .t))
  }
  Rx_pow_di <- function(a, n) a^n
  .f <- function(.txt, x, z) eval(parse(text = .txt))
  # away from the switch point x*z == 1: ifelse(c, da, db)
  expect_equal(.f(.t1, 2, 3), 3 * exp(6))
  expect_equal(.f(.t1, 0.1, 3), 3)
  expect_equal(.f(.t2, 2, 3), 9 * exp(6))
  expect_equal(.f(.t2, 0.1, 3), 0)
})

test_that("the first and second derivative text agrees with finite differences away from the switch", {
  .s <- rxS("y = ifelse(x*z > 1, exp(x*z), 3*x)")
  .d1 <- eval(parse(text = 'assign(".d1", with(.s, D(y, x)), envir = .s)'))
  .d2 <- eval(parse(text = 'assign(".d2", with(.s, D(D(y, x), x)), envir = .s)'))
  .t1 <- rxFromSE(.d1)
  .t2 <- rxFromSE(.d2)
  .y <- function(x, z) ifelse(x * z > 1, exp(x * z), 3 * x)
  Rx_pow_di <- function(a, n) a^n
  .f <- function(.txt, x, z) eval(parse(text = .txt))
  .h <- 1e-4
  for (.x in c(0.1, 0.2, 2, 2.5)) {
    .fd1 <- (.y(.x + .h, 3) - .y(.x - .h, 3)) / (2 * .h)
    expect_equal(.f(.t1, .x, 3), .fd1, tolerance = 1e-5)
    .fd2 <- (.f(.t1, .x + .h, 3) - .f(.t1, .x - .h, 3)) / (2 * .h)
    expect_equal(.f(.t2, .x, 3), .fd2, tolerance = 1e-4)
  }
})
