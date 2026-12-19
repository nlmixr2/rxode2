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
})
