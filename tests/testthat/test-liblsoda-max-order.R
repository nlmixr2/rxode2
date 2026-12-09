rxTest({
  # check_opt() in the bundled liblsoda used to reset the maximum Adams and BDF
  # orders to 12 and 5 at every (re)start, so rxControl(maxordn=, maxords=) was
  # ignored with method = "liblsoda".
  .nonstiff <- rxode2({
    d/dt(a) <- -ka * a
    d/dt(b) <- ka * a - ke * b
    d/dt(c) <- ke * b - 0.1 * c
  })
  .stiff <- rxode2({
    d/dt(y1) <- -0.04 * y1 + 1e4 * y2 * y3
    d/dt(y2) <- 0.04 * y1 - 1e4 * y2 * y3 - 3e7 * y2^2
    d/dt(y3) <- 3e7 * y2^2
  })
  .et1 <- et(amt = 100, cmt = "a") |> et(seq(0.5, 24, by = 0.5))
  .et2 <- et(0, 40, length.out = 30)
  .p1 <- c(ka = 1.3, ke = 0.4)
  .i2 <- c(y1 = 1, y2 = 0, y3 = 0)

  .s1 <- function(...) {
    rxSolve(.nonstiff, .p1, .et1, method = "liblsoda", rtol = 1e-4, atol = 1e-6, ...)
  }
  .s2 <- function(...) {
    rxSolve(.stiff, .et2, inits = .i2, method = "liblsoda", rtol = 1e-4, atol = 1e-8, ...)
  }

  test_that("liblsoda honours maxordn", {
    .d <- as.data.frame(.s1())
    .def <- as.data.frame(.s1(maxordn = 12L, maxords = 5L))
    expect_identical(.d, .def)
    .lo <- as.data.frame(.s1(maxordn = 2L))
    expect_false(isTRUE(all.equal(.lo$c, .d$c, tolerance = 0)))
    ## a lower order needs smaller steps: still accurate against a tight reference
    .ref <- as.data.frame(rxSolve(.nonstiff, .p1, .et1, method = "dop853", rtol = 1e-12, atol = 1e-14))
    expect_lt(max(abs(.lo$c - .ref$c)), 0.05)
    expect_lt(max(abs(.lo$a - .ref$a)), 0.05)
  })

  test_that("liblsoda honours maxords", {
    .d <- as.data.frame(.s2())
    .lo <- as.data.frame(.s2(maxords = 2L))
    expect_false(isTRUE(all.equal(.lo$y1, .d$y1, tolerance = 0)))
    .ref <- as.data.frame(rxSolve(.stiff, .et2, inits = .i2, method = "liblsoda", rtol = 1e-12, atol = 1e-14))
    expect_lt(max(abs(.lo$y1 - .ref$y1)), 1e-3)
    expect_lt(max(abs(.lo$y3 - .ref$y3)), 1e-3)
  })
})
