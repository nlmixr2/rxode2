rxTest({
  # rxControl(ssMethod = "anderson") with forward-sensitivity states: the steady state of a sensitivity is the
  # derivative of the model's, which for a slow elimination sits up to (1/(ii*k))^2 times farther from the first cycles
  # than a first-cycle residual, so the divergence ceiling of the accelerator is per order of the state.  Before, the
  # accelerator gave up at once and plain iteration needed thousands of doses (and stopped short of the steady state).
  .txt <- "
    ka <- 1.2
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - cl / v * center
    cp <- center / v
  "
  .pars <- c(cl = 2e-4, v = 30)
  .times <- c(1, 4, 12, 24)
  .ev <- et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.times, cmt = "center")
  # closed form of the amount in the central compartment at a steady state, ka = 1.2
  .center <- function(cl, v = 30, ii = 24, ka = 1.2, dose = 100) {
    .k <- cl / v
    dose * ka / (ka - .k) * (exp(-.k * .times) / (1 - exp(-.k * ii)) - exp(-ka * .times) / (1 - exp(-ka * ii)))
  }

  test_that("the sensitivity states of a slow elimination reach the steady state within a few hundred doses", {
    .m <- rxode2(.txt, calcSens = c("cl", "v"))
    expect_true(any(grepl("^rx__sens_", rxModelVars(.m)$state)))
    .solve <- function(...) {
      as.data.frame(rxSolve(.m, .pars, .ev, atol = 1e-12, rtol = 1e-12, maxSS = 300L, ...))
    }
    # plain iteration does not get there
    expect_warning(.solve(ssMethod = "iterate"), "maxSS")
    expect_no_warning(.aa <- .solve(ssMethod = "anderson"))
    expect_equal(.aa$center, .center(2e-4), tolerance = 1e-5)
    # the sensitivity of the amount to cl is the derivative of the closed form
    .h <- 2e-7
    .d <- (.center(2e-4 + .h) - .center(2e-4 - .h)) / (2 * .h)
    expect_equal(.aa$rx__sens_center_BY_cl__, .d, tolerance = 1e-4)
  })

  test_that("a model without sensitivities is unchanged", {
    .m <- rxode2(.txt)
    .aa <- as.data.frame(rxSolve(.m, .pars, .ev, atol = 1e-12, rtol = 1e-12, maxSS = 300L, ssMethod = "anderson"))
    expect_equal(.aa$center, .center(2e-4), tolerance = 1e-5)
  })

  test_that("a steady-state infusion with sensitivity states reaches the steady state within a few hundred doses", {
    .m <- rxode2(.txt, calcSens = c("cl", "v"))
    .evi <- et(amt = 100, cmt = "center", ii = 24, ss = 1, dur = 2) |> et(.times, cmt = "center")
    # closed form of the amount in the central compartment at a steady state of an infusion into it
    .cenI <- function(cl, v = 30, ii = 24, dur = 2, dose = 100) {
      .k <- cl / v
      .r <- dose / dur
      .a0 <- .r / .k * (1 - exp(-.k * dur)) * exp(-.k * (ii - dur)) / (1 - exp(-.k * ii))
      ifelse(
        .times <= dur,
        .a0 * exp(-.k * .times) + .r / .k * (1 - exp(-.k * .times)),
        (.a0 * exp(-.k * dur) + .r / .k * (1 - exp(-.k * dur))) * exp(-.k * (.times - dur))
      )
    }
    .solve <- function(...) {
      as.data.frame(rxSolve(.m, .pars, .evi, atol = 1e-12, rtol = 1e-12, maxSS = 300L, ...))
    }
    expect_warning(.solve(ssMethod = "iterate"), "maxSS")
    expect_no_warning(.aa <- .solve(ssMethod = "anderson"))
    expect_equal(.aa$center, .cenI(2e-4), tolerance = 1e-5)
    .h <- 2e-7
    .d <- (.cenI(2e-4 + .h) - .cenI(2e-4 - .h)) / (2 * .h)
    expect_equal(.aa$rx__sens_center_BY_cl__, .d, tolerance = 1e-4)
  })

  test_that("third-order sensitivity states of a slow elimination reach the steady state", {
    .m <- rxode2(.txt, calcSens = "cl", calcSens2 = "cl", calcSens3 = "cl")
    expect_true(any(grepl("_BY_cl_BY_cl_BY_cl__$", rxModelVars(.m)$state)))
    .ev3 <- et(amt = 100, cmt = "center", ii = 24, ss = 1) |> et(.times, cmt = "center")
    .e <- quote(100 * exp(-cl / 30 * t) / (1 - exp(-cl / 30 * 24)))
    .d3 <- D(D(D(.e, "cl"), "cl"), "cl")
    .ref <- vapply(.times, function(t) eval(.d3, list(cl = 2e-4, t = t)), numeric(1))
    # the third derivative of a slow elimination sits ~(1/(ii*k))^3 residuals from the first cycles: with the default
    # ssRtol = 1e-6 the stop test leaves a platform-dependent 1e-4 relative error, so the steady state is asked for
    # to 1e-8 (the accelerator and the closed-form reference are unchanged)
    .aa <- as.data.frame(rxSolve(
      .m,
      .pars,
      .ev3,
      atol = 1e-12,
      rtol = 1e-12,
      maxSS = 300L,
      ssMethod = "anderson",
      ssRtol = 1e-8
    ))
    expect_equal(.aa$rx__sens_center_BY_cl_BY_cl_BY_cl__, .ref, tolerance = 1e-4)
  })

  test_that("a sensitivity whose own residual crosses zero in the first cycles does not stop the accelerator", {
    # the first-order sensitivity of x' = p*a - p*k*x under a bolus every 24 h has a zero first-cycle increment at
    # the 10th dose while the model state is still far from the steady state
    .m <- rxode2("d/dt(center) <- p * 77.93736025792045 - p * (0.1 / 24) * center", calcSens = "p")
    .ev <- et(amt = 100, cmt = "center", ii = 24, ss = 1) |> et(24)
    expect_no_warning(
      .aa <- as.data.frame(rxSolve(.m, c(p = 1), .ev, atol = 1e-12, rtol = 1e-12, maxSS = 100L, ssMethod = "anderson"))
    )
    .x <- function(p) {
      .k <- 0.1 / 24
      .c <- 77.93736025792045 / .k
      .E <- exp(-p * .k * 24)
      .c + 100 * .E / (1 - .E)
    }
    .h <- 1e-4
    expect_equal(.aa$center, .x(1), tolerance = 1e-6)
    expect_equal(.aa$rx__sens_center_BY_p__, (.x(1 + .h) - .x(1 - .h)) / (2 * .h), tolerance = 1e-5)
  })
})
