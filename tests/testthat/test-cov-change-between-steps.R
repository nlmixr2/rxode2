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

  test_that("a change at the last data time is seen when a lagged dose arrives after it", {
    m <- rxode2("d/dt(a) = x; alag(a) = 0.5")
    d <- data.frame(time = c(0, 2, 2.25), evid = c(0, 1, 0), amt = c(0, 1, 0), x = c(1, 0, 100))
    for (mt in meth) {
      s <- rxSolve(m, NULL, d, method = mt, addDosing = TRUE, hmax = 1, returnType = "data.frame")
      expect_equal(s$a[nrow(s)], 28, tolerance = 1e-5, info = mt)
    }
  })

  test_that("a linear covariate's ramp between two records is not stepped over", {
    m <- rxode2("d/dt(a) = x * (1 - x)")
    d <- data.frame(time = c(0, 1, 1.5, 3), evid = 0, x = c(0, 0, 1, 1))
    for (mt in meth) {
      s <- rxSolve(m, NULL, d, method = mt, covsInterpolation = "linear", returnType = "data.frame")
      expect_equal(s$a, c(0, 0, 1, 1) / 12, tolerance = 1e-4, info = mt)
    }
  })

  test_that("the delay() history is kept up to a reset", {
    m <- rxode2("d/dt(a) = x; d/dt(b) = delay(a, 1)")
    d <- data.frame(time = c(0, 1, 2, 2.5), evid = c(0, 0, 3, 0), amt = 0, x = c(0, 1, 1, 1))
    for (dense in c(TRUE, FALSE)) {
      s <- rxSolve(m, NULL, d, method = "dop853", dense = dense, returnType = "data.frame")
      expect_equal(s$b[nrow(s)], 0.125, tolerance = 1e-4, info = dense)
    }
  })

  test_that("a resampled midpoint covariate has its interval's value at a stop", {
    m <- rxode2("d/dt(a) = (x > 1.5)")
    d <- data.frame(id = rep(1:2, each = 5), time = rep(c(0, 1, 1.5, 2, 3), 2), evid = 0, x = rep(c(0, 0, 2, 1, 1), 2))
    for (mt in c("liblsoda", "lsoda")) {
      s <- rxSolve(
        m,
        NULL,
        d,
        resample = TRUE,
        covsInterpolation = "midpoint",
        method = mt,
        maxsteps = 20,
        returnType = "data.frame"
      )
      expect_equal(s$a, rep(0, nrow(s)), info = mt)
    }
  })

  test_that("a jump at every record does not add up the errors of the restarts", {
    n <- 1440
    d <- data.frame(
      time = (0:n) / 60,
      evid = c(1, rep(0, n)),
      amt = c(100, rep(0, n)),
      WT = 70 + cumsum(withr::with_seed(5, rnorm(n + 1))) / 5
    )
    m <- rxode2("d/dt(depot) = -1.2 * depot; d/dt(center) = 1.2 * depot - 2.7 * (WT / 70)^0.75 / 31 * center")
    one <- function(...) rxSolve(m, NULL, d, covsInterpolation = "locf", returnType = "data.frame", ...)
    ref <- one(method = "dop853", atol = 1e-13, rtol = 1e-13, maxsteps = 500000L)
    s <- one()
    k <- ref$center > 1
    expect_lt(max(abs(s$center[k] / ref$center[k] - 1)), 5e-5)
  })

  test_that("liblsoda starts with the requested hini", {
    m <- rxode2("d/dt(a) = -x * a; a(0) = 100")
    for (x in list(1, c(1, 1, 2, 1))) {
      d <- data.frame(time = c(0, 1, 2, 5), evid = 0, x = x)
      one <- function(hini) {
        rxSolve(m, NULL, d, method = "liblsoda", covsInterpolation = "locf", hini = hini, returnType = "data.frame")$a
      }
      expect_false(identical(one(1e-7), one(0)))
      expect_equal(one(1e-7), one(0), tolerance = 1e-4)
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

  test_that("THETA[n], ETA[n] and CMT columns stop the solver", {
    d <- data.frame(time = c(0, 6, 6.25, 12), evid = 0, x = c(0, 200, 0, 0))
    exact <- 2000 * (1 - exp(-0.025))
    for (n in c("THETA[1]", "ETA[1]")) {
      m <- rxode2(paste0("d/dt(a) <- ", n, " - 0.1 * a"))
      s <- rxSolve(m, NULL, setNames(d, c("time", "evid", n)), covsInterpolation = "locf", returnType = "data.frame")
      expect_equal(s$a[3], exact, tolerance = 1e-5, info = n)
    }
    m <- rxode2("
      k <- 0
      if (CMT == 2) k <- 200
      d/dt(a) <- k - 0.1 * a
      d/dt(b) <- 0
    ")
    s <- rxSolve(
      m,
      NULL,
      data.frame(time = d$time, evid = 0, CMT = c(1, 2, 1, 1)),
      covsInterpolation = "locf",
      returnType = "data.frame"
    )
    expect_equal(s$a[3], exact, tolerance = 1e-5)
  })

  test_that("past() reads a covariate at the time of the history", {
    m <- rxode2("
      d/dt(b) <- -0.5 * b
      d/dt(a) <- delay(b, 8)
      b(0) <- 1
      past(b, 8) <- cl
    ")
    d <- data.frame(time = 0:6, evid = 0, cl = 1:7)
    s <- rxSolve(m, NULL, d, covsInterpolation = "locf", returnType = "data.frame")
    expect_equal(s$a, 0:6, tolerance = 1e-5)
  })

  test_that("no observation is stepped over in 400 subjects with close observations", {
    d <- withr::with_seed(
      3093,
      do.call(
        rbind,
        lapply(1:400, function(i) {
          time <- c(0, cumsum(runif(100, 0.1, 0.3)))
          rin <- numeric(101)
          rin[sample(20:90, 1)] <- 200
          data.frame(id = i, time = time, evid = 0, rin = rin)
        })
      )
    )
    # exact: rin holds from its record to the next one (locf)
    exact <- unlist(lapply(unname(split(d, d$id)), function(s) {
      h <- diff(s$time)
      a <- Reduce(
        function(a, j) a * exp(-0.1 * h[j]) + s$rin[j] / 0.1 * (1 - exp(-0.1 * h[j])),
        seq_along(h),
        0,
        accumulate = TRUE
      )
      as.numeric(a)
    }))
    m <- rxode2("d/dt(central) <- rin - 0.1 * central")
    s <- rxSolve(m, NULL, d, covsInterpolation = "locf", returnType = "data.frame")
    expect_equal(s$central, unname(exact), tolerance = 1e-5)
  })
})
