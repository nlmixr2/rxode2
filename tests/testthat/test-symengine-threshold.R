rxTest({
  skip_if_not_installed("symengine")
  # derivative text of `y` for THETA[3], to the order `n`
  .dTxt <- function(cond, n = 1L) {
    .s <- rxS(paste0("y <- THETA[1] + THETA[2]*", cond))
    .d <- .s$y
    for (.i in seq_len(n)) {
      .d <- symengine::D(.d, "THETA_3_")
    }
    rxFromSE(.d)
  }
  .val <- function(txt, x, th, z = 1) {
    eval(str2lang(txt), list(x = x, z = z, THETA = th, Rx_pow_di = function(x, n) x^n))
  }

  test_that("an estimated threshold keeps the derivative of the smooth step", {
    .th <- c(1, 2, 4.2)
    .step <- function(u) 0.5 + 0.5 * tanh(10 * u)
    .h <- 1e-4
    .x <- c(3, 4, 4.15, 4.3, 5)
    .cases <- list(
      "(x <= THETA[3])" = function(p) .step(p - .x),
      "(x < THETA[3])" = function(p) .step(p - .x),
      "(x > THETA[3])" = function(p) .step(.x - p),
      "(THETA[3] >= x)" = function(p) .step(p - .x),
      "(2*x <= THETA[3])" = function(p) .step(p - 2 * .x),
      "(x <= THETA[3]^2/4)" = function(p) .step(p^2 / 4 - .x),
      "(!(x > THETA[3]))" = function(p) .step(p - .x),
      "(x <= THETA[3] && z > 0)" = function(p) .step(p - .x),
      "(x <= THETA[3] || z > 2)" = function(p) .step(p - .x),
      "ifelse(x <= THETA[3], 3, 1)" = function(p) 1 + 2 * .step(p - .x)
    )
    for (.n in names(.cases)) {
      .f <- .cases[[.n]]
      .d1 <- 2 * (.f(4.2 + .h) - .f(4.2 - .h)) / (2 * .h)
      .d2 <- 2 * (.f(4.2 + .h) - 2 * .f(4.2) + .f(4.2 - .h)) / .h^2
      expect_equal(.val(.dTxt(.n), .x, .th), .d1, tolerance = 1e-4, info = .n)
      expect_equal(.val(.dTxt(.n, 2L), .x, .th), .d2, tolerance = 1e-4, info = .n)
    }
  })

  test_that("the shared sub-expressions of a gradient model keep it too", {
    .th <- c(1, 2, 1.44)
    .x <- c(3, 4, 4.15, 4.3, 5)
    for (.c in c(
      "(x <= exp(THETA[3]))",
      "(!(x > THETA[3]))",
      "(x <= exp(THETA[3]) && z > 0)",
      "ifelse(x <= exp(THETA[3]), 3, 1)"
    )) {
      .y <- rxS(paste0("y <- THETA[1] + THETA[2]*", .c))$y
      .d <- symengine::D(.y, "THETA_3_")
      .sh <- .rxSeShare(list(.d, .y), "rx_thr_")
      .env <- list(x = .x, z = 1, THETA_1_ = .th[1], THETA_2_ = .th[2], THETA_3_ = .th[3])
      .env <- list2env(c(.env, list(THETA = .th, Rx_pow_di = function(x, n) x^n)))
      for (.l in .sh$defs) {
        eval(str2lang(sub("~", "<-", .l, fixed = TRUE)), .env)
      }
      .v <- eval(str2lang(.sh$text[1]), .env)
      expect_true(any(.v != 0), info = .c)
      expect_equal(.v, .val(.dTxt(.c), .x, .th), info = .c)
    }
  })

  test_that("every other comparison has a derivative of 0", {
    for (.c in c(
      "(x <= THETA[3] + ETA[1])",
      "(x - THETA[3] <= 0)",
      "(THETA[3]^2*1e30 <= 0)",
      "(t >= THETA[3])",
      "(x == THETA[3])",
      "(sin(x) <= THETA[3])"
    )) {
      expect_identical(.dTxt(.c), "0", info = .c)
    }
    # continuous, so exact without a term at the switch
    expect_false(grepl("tanh", .dTxt("max(x, THETA[3])")))
    expect_equal(.val(.dTxt("max(x, THETA[3])"), c(4, 5), c(1, 2, 4.2)), c(2, 0))
    # the event-sensitivity tables take 0 for a threshold as well
    .s <- rxS("y <- (x <= THETA[3])")
    .y <- .s$y
    .d <- symengine::D(.y, "THETA_3_")
    expect_identical(.rxEventSensFromSE(.d), "0")
    expect_match(rxFromSE(.d), "tanh")
  })

  test_that("a condition without an estimated threshold adds no text", {
    .z <- "Subs(Derivative(ifelse(_xi_1, a*b, c), _xi_1), (_xi_1), (rxLeq(1e+30*x, 0.0)))"
    expect_identical(rxFromSE(.z), "0")
  })
})
