rxTest({
  # A steady-state fixed-duration infusion lasting exactly ii: a constant rate only
  # while f() reads the same value at every start (#2864)
  .t0 <- 2400
  .ii <- 24
  .obs <- .t0 + c(1.3, 5.2, 12.4, 23.3, 25.2, 30.7, 40.6, 240)

  .solve <- function(m, ev, params = NULL) {
    as.data.frame(rxSolve(
      m,
      ev,
      params = params,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 10000L
    ))
  }

  .ss <- function(cmt) {
    et(time = .t0, amt = 100, dur = .ii, cmt = cmt, ss = 1, ii = .ii) |> et(.obs)
  }
  .rep <- function(cmt, n = 60) {
    et(time = .t0 - n * .ii, amt = 100, dur = .ii, cmt = cmt, addl = n, ii = .ii) |> et(.obs)
  }

  test_that("an infusion lasting ii whose first rate has no steady state still reaches its own", {
    # 100/24 per h exceeds vmax = 3 until f() falls
    .m <- rxode2(
      "
      f(central) <- 1/(1 + central/20)
      d/dt(central) <- -3*central/(5 + central)
    "
    )
    expect_no_warning(.s <- .solve(.m, .ss("central")))
    .r <- .solve(.m, .rep("central"))
    expect_equal(.s$central, .r$central, tolerance = 1e-6)
  })

  test_that("an f() that switches on a state after the first interval is read at each start", {
    .m <- rxode2(
      "
      f(depot) <- 1 + (central > 39)
      d/dt(depot) <- -0.8*depot
      d/dt(central) <- 0.8*depot - central/10
    "
    )
    .s <- .solve(.m, .ss("depot"))
    .r <- .solve(.m, .rep("depot"))
    expect_equal(.s$central, .r$central, tolerance = 1e-6)
  })

  test_that("a covariate effect of 0 keeps its sensitivity for an infusion lasting ii", {
    .txt <- "
      f(depot) <- 1 + fc*central/(50 + central)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - central / 10
    "
    .p <- c(ka = 0.8, fc = 0)
    .m <- rxode2(.txt)
    .up <- .solve(.m, .ss("depot"), params = .p + c(0, 1e-4))
    .dn <- .solve(.m, .ss("depot"), params = .p - c(0, 1e-4))
    .s <- .solve(rxode2(.txt, calcSens = "fc"), .ss("depot"), params = .p)
    expect_equal(.s$rx__sens_central_BY_fc__, (.up$central - .dn$central) / 2e-4, tolerance = 1e-5)
  })

  test_that("a constant-rate solve that is not kept does not warn", {
    # f() falls only after the first interval, and the first rate has no steady state
    .m <- rxode2(
      "
      f(central) <- 1/(1 + (central > 60)*(central - 60)/60)
      d/dt(central) <- -3*central/(5 + central)
    "
    )
    expect_no_warning(.s <- .solve(.m, .ss("central")))
    .r <- .solve(.m, .rep("central", 100))
    expect_equal(.s$central, .r$central, tolerance = 1e-5)
  })

  test_that("an infusion lasting ii reads f() after the steady state resets its state", {
    .m <- rxode2(
      "
      enz(0) <- 1
      f(central) <- enz
      d/dt(enz) <- 0.1 - 0.1*enz
      d/dt(central) <- -0.1*central
    "
    )
    # enz is 1.6 at the dose, and 1 once reset to its initial condition
    .ev <- et(time = 0, amt = 1, cmt = "enz") |>
      et(time = 5, amt = 100, dur = .ii, cmt = "central", ss = 1, ii = .ii) |>
      et(c(6, 25))
    expect_equal(.solve(.m, .ev)$central, rep(100 / 24 / 0.1, 2), tolerance = 1e-6)
  })

  test_that("an f() of 0 keeps its sensitivity for an infusion lasting ii", {
    for (.f in c("fc", "fc*(1 + central/(50 + central))")) {
      .txt <- paste0(
        "f(depot) <- ",
        .f,
        "\nd/dt(depot) <- -0.8*depot\nd/dt(central) <- 0.8*depot - central/10\n"
      )
      .s <- .solve(rxode2(.txt, calcSens = "fc"), .ss("depot"), params = c(fc = 0))
      expect_equal(.s$rx__sens_depot_BY_fc__[1:4], rep(100 / 24 / 0.8, 4), tolerance = 1e-6)
      expect_equal(.s$rx__sens_central_BY_fc__[1:4], rep(100 / 24 / 0.1, 4), tolerance = 1e-6)
      expect_equal(.s$rx__sens_depot_BY_fc__[8], 0, tolerance = 1e-6)
    }
  })
})
