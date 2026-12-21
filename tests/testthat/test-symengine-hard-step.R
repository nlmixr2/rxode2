rxTest({
  skip_if_not_installed("symengine")
  .rxEvalTxt <- function(txt, env) {
    env$Rx_pow_di <- function(x, n) x^n
    eval(parse(text = txt), env)
  }
  .guard <- paste0(
    "f <- a*exp(eta)\nr <- pe*sqrt(f^2)\n",
    "g <- ifelse(r*1e30 <= 0, 1, ifelse(r*1e30 < 1e-8*1e30, 1e-4, r))\ny <- g*f"
  )
  .hardTab <- function() ls(.rxSEstate$hardTab, all.names = TRUE)

  test_that("a 1e30-scaled guard is constant for symengine and restored in the text", {
    .s <- rxS(.guard)
    .y <- .s$y
    .d1 <- symengine::D(.y, "eta")
    .d3 <- symengine::D(symengine::D(.d1, "eta"), "eta")
    expect_false(grepl("Derivative(rx", as.character(.d3), fixed = TRUE))
    expect_false(grepl("rxLeq", as.character(.d3), fixed = TRUE))
    expect_false(grepl("rxLt", as.character(.d3), fixed = TRUE))
    .t3 <- rxFromSE(.d3)
    .v <- rxFromSE(.y)
    for (.t in c(.t3, .v)) {
      expect_false(grepl("rx_hs_", .t, fixed = TRUE))
      expect_true(grepl("1e+30", .t, fixed = TRUE))
    }
    # both guards are back: the inner (<) and the outer (<=)
    expect_true(grepl("<=", .v, fixed = TRUE))
    expect_true(grepl("<1e+22", .v, fixed = TRUE))
    # a = 5e-9 is below the floor 1e-8: g = 1e-4 and y = 1e-4 * a, the third derivative is the same
    .e <- function() list2env(list(a = 5e-9, pe = 1, eta = 0))
    expect_equal(.rxEvalTxt(.v, .e()), 5e-13)
    expect_equal(.rxEvalTxt(.t3, .e()), 5e-13)
    # a = 0 is the zero branch: g = 1, y = 0
    .z <- list2env(list(a = 0, pe = 1, eta = 0))
    expect_equal(.rxEvalTxt(.v, .z), 0)
    # above the floor g = r = pe*|f|: y = f*|f|, third derivative 8 a^2 (eta = 0)
    .u <- function() list2env(list(a = 2, pe = 1, eta = 0))
    expect_equal(.rxEvalTxt(.v, .u()), 4)
    expect_equal(.rxEvalTxt(.t3, .u()), 32)
  })

  test_that("only the guard's form is constant: both operands, an inequality", {
    .d <- function(m, v) {
      .s <- rxS(m)
      .y <- .s$y
      symengine::D(.y, v)
    }
    # the other operand is a symbol: its derivative is kept
    .g <- .d("y <- x*1e30 <= p", "p")
    expect_match(as.character(.g), "Derivative(", fixed = TRUE)
    expect_false(grepl("rx_hs_", as.character(.g), fixed = TRUE))
    .g <- .d("y <- x*1e30 <= p*1e30", "p")
    expect_match(as.character(.g), "Derivative(", fixed = TRUE)
    expect_false(grepl("rx_hs_", as.character(.g), fixed = TRUE))
    # the first operand is not scaled by exactly 1e30, or is not a product
    .g <- .d("y <- x*1e20 <= 0", "x")
    expect_match(as.character(.g), "Derivative(", fixed = TRUE)
    expect_false(grepl("rx_hs_", as.character(.g), fixed = TRUE))
    .g <- .d("y <- (x + 1) <= 0", "x")
    expect_match(as.character(.g), "Derivative(", fixed = TRUE)
    expect_false(grepl("rx_hs_", as.character(.g), fixed = TRUE))
    # an equality is not a guard
    .g <- .d("y <- x*1e30 == 0", "x")
    expect_false(grepl("rx_hs_", as.character(.g), fixed = TRUE))
    expect_match(as.character(.g), "Derivative(", fixed = TRUE)
    # the guard's form is constant, whatever its operator
    for (.op in c("<", "<=", ">", ">=")) {
      .s <- rxS(paste0("y <- x*1e30 ", .op, " 0"))
      .y <- .s$y
      .g <- symengine::D(.y, "x")
      expect_identical(as.character(.g), "0", info = .op)
    }
  })

  test_that("placeholders cannot collide with names or each other", {
    # a model symbol called rx_hs_1 (the old placeholder) is an ordinary name
    .s <- rxS("y <- ifelse(rx_hs_1*1e30 <= 0, 1, 2)*q")
    .y <- .s$y
    .t <- rxFromSE(.y)
    expect_equal(.t, "q*ifelse((1e+30*rx_hs_1<=0), 1, 2)")
    # a longer name that contains a placeholder-like prefix is left alone
    .s <- rxS("g <- ifelse(x*1e30 <= 0, 1, 2)\ny <- g*rx_hs_zz + rx_hs_zz2")
    .y <- .s$y
    .t <- rxFromSE(.y)
    expect_match(.t, "rx_hs_zz2", fixed = TRUE)
    expect_match(.t, "(^|[^A-Za-z0-9_.])rx_hs_zz($|[^A-Za-z0-9_.])")
    # the same comparison is the same placeholder; two comparisons are two
    .rxSEhardReset()
    rxS("a <- ifelse(x*1e30 <= 0, 1, 2)\nb <- ifelse(x*1e30 <= 0, 3, 4)\nc <- ifelse(x*1e30 < 0, 3, 4)")
    expect_length(.hardTab(), 2L)
  })

  test_that("a long comparison is not limited by the 10000 byte name limit", {
    .m <- "u0 <- x\n"
    for (.i in 1:10) {
      .m <- paste0(.m, "u", .i, " <- sin(u", .i - 1L, ") + cos(u", .i - 1L, ")\n")
    }
    .m <- paste0(.m, "y <- ifelse(u10*1e30 <= 0, 1, u10)")
    .s <- rxS(.m)
    .y <- .s$y
    .t <- rxFromSE(.y)
    expect_false(grepl("rx_hs_", .t, fixed = TRUE))
    expect_gt(nchar(.t), 10000L)
    expect_true(all(nchar(.hardTab()) < 40L))
  })

  test_that("an environment loaded earlier survives the next translation session", {
    .s1 <- rxS("g <- ifelse(x*1e30 <= 0, 1, 2)\ny <- q*g")
    rxSymEngineCacheReset()
    rxS("h <- ifelse(z*1e30 < 0, 3, 4)")
    rxSymEngineCacheReset()
    .y <- .s1$y
    .t <- rxFromSE(.y)
    expect_false(grepl("rx_hs_", .t, fixed = TRUE))
    expect_match(.t, "1e+30*x", fixed = TRUE)
  })

  test_that("a guard inside crossTime() keeps the states the crossing freezes", {
    .txt <- paste0(
      "d/dt(x) = 1; x(0) = 0; ",
      "tc = crossTime(x - p*(1 + (x*1e30 > 4e30)), 1)"
    )
    .s <- rxS(.txt)
    .tc <- .s$tc
    .t <- rxFromSE(.tc)
    expect_false(grepl("rx_hs_", .t, fixed = TRUE))
    # the frozen copy of the state is in the guard
    expect_match(.t, "rx_crossW1_x", fixed = TRUE)
    expect_match(.t, "1e+30*rx_crossW1_x", fixed = TRUE)
  })
})

rxTest({
  skip_if_not_installed("symengine")

  test_that("a guard on a sum (the rx_r_ variance) is constant too", {
    .s <- rxS("y <- ifelse((a + b^2)*1e30 <= 0, 1, a + b^2)")
    .y <- .s$y
    .d <- symengine::D(.y, "b")
    expect_false(grepl("Derivative(rx", as.character(.d), fixed = TRUE))
    expect_false(grepl("rx_hs_", rxFromSE(.d), fixed = TRUE))
  })

  test_that("free-symbol queries and the alag() renames see inside a guard", {
    .s <- rxS("y <- q*(WT*1e30 > 70e30) + 0*t\nz <- ifelse(t*1e30 >= 2e30, 1, 2)")
    .y <- .s$y
    expect_true(all(c("WT", "q") %in% .rxEventSensFreeSyms(.y)))
    .z <- .s$z
    expect_true("t" %in% .rxEventSensFreeSyms(.z))
    .l <- .rxEventSensLagAtDose(.y)
    .t <- rxFromSE(.l)
    expect_match(.t, "rxEsAtDose_WT", fixed = TRUE)
    expect_false(grepl("(^|[^_A-Za-z])WT", .t))
    # alag() reads t at the dose record, inside a guard as well
    .lz <- .rxEventSensLagAtDose(.z)
    .t <- rxFromSE(.lz)
    expect_match(.t, "1e+30*rxEsAtDoseTime", fixed = TRUE)
    expect_false(grepl("(^|[^_A-Za-z])t([^_A-Za-z]|$)", .t))
  })

  test_that("a guard is a known condition inside its own ifelse() branches", {
    .s <- rxS("y <- ifelse(x*1e30 <= 0, ifelse(x*1e30 <= 0, a, b), c)")
    .y <- .s$y
    .t <- rxFromSE(.y)
    expect_false(grepl("(^|[^_A-Za-z])b([^_A-Za-z]|$)", .t))
    expect_match(.t, "1e+30*x", fixed = TRUE)
  })

  test_that("the right-hand side's switch times include one inside a guard", {
    .s <- rxS("d/dt(x) <- -k*x*(1 + ((x - (t >= 2))*1e30 <= 0))")
    .sw <- .rxEventSensFixedSwitch(.s, "x", character(0))
    expect_false(is.null(.sw))
    expect_equal(eval(str2lang(.sw$expr[1])), 2)
  })

  test_that("forward sensitivities of a model with a guard compile and solve", {
    .m <- rxode2(
      "d/dt(x) = -k*x*(1 + (x*1e30 <= 0.5e30)); x(0) = 1",
      calcSens = TRUE
    )
    .txt <- rxNorm(.m)
    expect_false(grepl("rx_hs_", .txt, fixed = TRUE))
    expect_match(.txt, "rx__sens_x_BY_k__", fixed = TRUE)
    # x crosses 0.5 at tau = log(2)/k, where the rate doubles; the switch is held
    # constant (no jump in tau), so after it S = exp(-2k(t - tau))*(-tau/2 - (t - tau))
    .s <- rxSolve(.m, c(k = 0.5), et(c(1, 2, 3)), atol = 1e-12, rtol = 1e-12)
    .tau <- log(2) / 0.5
    .tt <- c(2, 3)
    .an <- c(-exp(-0.5), exp(-(.tt - .tau)) * (-.tau / 2 - (.tt - .tau)))
    expect_equal(.s$rx__sens_x_BY_k__, .an, tolerance = 1e-6)
  })
})
