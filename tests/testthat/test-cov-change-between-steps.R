# liblsoda, lsoda and bdf read the right-hand side at their step ends only: they
# stop wherever a covariate changes course, so no change is stepped over
rxTest({
  meth <- c("liblsoda", "lsoda", "bdf", "dop853", "liblsodaadj")
  mod <- rxode2("d/dt(central) = R - cl / v * central; cp = central / v")
  par <- c(cl = 1, v = 10)
  times <- c(0, 1, 6, 6.25, 6.5, 12, 24)
  # covariates that are zero but for a short stretch between two records
  data <- data.frame(time = times, evid = 0, amt = 0, R = c(0, 0, 200, 0, 0, 0, 0))

  # the area under R read at the times after 6 h, cp at 12 h by quadrature
  exact <- function(interp, t = times, y = data$R) {
    f <- switch(
      interp,
      locf = stats::approxfun(t, y, method = "constant", f = 0, ties = "ordered"),
      nocb = stats::approxfun(t, y, method = "constant", f = 1, ties = "ordered"),
      linear = stats::approxfun(t, y),
      midpoint = function(x) {
        i <- findInterval(x, t, all.inside = TRUE)
        (y[i] + y[i + 1]) / 2
      }
    )
    sum(vapply(
      which(t[-length(t)] < 12),
      function(i) {
        stats::integrate(function(x) f(x) * exp(-0.1 * (12 - x)), t[i] + 1e-9, t[i + 1] - 1e-9)$value
      },
      numeric(1)
    )) /
      10
  }

  for (interp in c("locf", "nocb", "linear", "midpoint")) {
    test_that(paste("a short", interp, "covariate change is not stepped over"), {
      for (m in meth) {
        s <- rxSolve(mod, par, data, covsInterpolation = interp, method = m, returnType = "data.frame")
        expect_equal(s$cp[s$time == 12], exact(interp), tolerance = 1e-4, info = m)
      }
    })
  }

  test_that("an interval of 0.01 h after a covariate change reads its own record", {
    d <- data.frame(time = c(0, 1, 1.01), evid = c(1, 0, 0), amt = c(50, 0, 0), WT = c(.85, 1.28, .85))
    one <- rxode2("cl = .4558 * WT; d/dt(central) = -cl / 3 * central")
    exact <- 50 * exp(-.4558 / 3 * cumsum(c(.85, 1.28 * .01)))
    for (m in meth) {
      s <- rxSolve(one, NULL, d, method = m, covsInterpolation = "locf", returnType = "data.frame")
      expect_equal(s$central, exact, tolerance = 1e-5, info = m)
    }
  })

  test_that("dense output does not interpolate over a covariate change", {
    for (m in c("liblsoda", "dop853", "bs", "dop5", "ros4", "cvode")) {
      s <- rxSolve(mod, par, data, method = m, dense = TRUE, returnType = "data.frame")
      expect_equal(s$cp[s$time == 12], exact("locf"), tolerance = 1e-4, info = m)
    }
  })

  test_that("a change at a lagged dose's data time, between the records, is seen", {
    lagged <- rxode2("d/dt(central) = R - cl / v * central; cp = central / v; alag(central) = 30")
    d <- data.frame(time = times, evid = c(0, 0, 1, 0, 0, 0, 0), amt = c(0, 0, 1, 0, 0, 0, 0), R = data$R)
    for (m in meth) {
      s <- rxSolve(lagged, par, d, method = m, returnType = "data.frame")
      expect_equal(s$cp[s$time == 12], exact("locf"), tolerance = 1e-4, info = m)
    }
  })

  test_that("only covariates the solve reads stop the solver", {
    vars <- function(m) attr(rxModelVars(m)$flags, "solveVars")
    used <- vars(rxode2("
      cl2 <- cl * (1 + x)
      if (flag > 0) k <- cl2 else k <- 1
      d/dt(a) <- -k * a
      rate(a) <- r
      f(a) <- fa
      y <- a * out
    "))
    expect_true(all(c("cl", "x", "flag", "r", "fa") %in% used))
    expect_false("out" %in% used)
    # an output-only covariate changes neither the steps nor the states
    out <- rxode2("d/dt(central) <- -0.1 * central; y <- central * wt")
    d <- data.frame(time = c(0, 1, 2.5, 7, 24), evid = c(1, 0, 0, 0, 0), amt = c(100, 0, 0, 0, 0), wt = 1:5)
    for (m in meth) {
      s <- rxSolve(out, NULL, d, method = m, covsInterpolation = "locf", returnType = "data.frame")
      d$wt <- 1
      ref <- rxSolve(out, NULL, d, method = m, covsInterpolation = "locf", returnType = "data.frame")
      d$wt <- 1:5
      expect_identical(s$central, ref$central, info = m)
    }
  })

  test_that("a model parsed before the solveVars attribute still stops", {
    old <- rxode2("d/dt(central) = R - cl / v * central; cp = central / v")
    mv <- old$rxDll$modVars
    attr(mv$flags, "solveVars") <- NULL
    old$rxDll$modVars <- mv
    expect_null(attr(rxModelVars(old)$flags, "solveVars"))
    s <- rxSolve(old, par, data, covsInterpolation = "locf", returnType = "data.frame")
    expect_equal(s$cp[s$time == 12], exact("locf"), tolerance = 1e-4)
  })
})
