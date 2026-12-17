rxTest({
  # A Rosenbrock step on a right-hand side that depends on time needs its
  # stages at the method's stage times and the df/dt term (Hairer & Wanner
  # II, IV.7); without either, ros4, ros43 and ros6 are first order there.
  # Closed forms: y' = cos(t) gives sin(t); y' = t - y with y(0) = 0 gives
  # t - 1 + exp(-t), whether t is read directly or from a linearly
  # interpolated covariate, and a bolus A at td adds A*exp(-(t - td)).
  rosCos <- rxode2({
    d / dt(y) <- cos(t)
  })
  rosLin <- rxode2({
    d / dt(y) <- t - y
  })
  rosCov <- rxode2({
    d / dt(y) <- x - y
  })
  rosTimes <- seq(0.25, 4, by = 0.25)
  rosLinExact <- function(t) t - 1 + exp(-t)
  rosCovData <- data.frame(id = 1L, time = c(0, rosTimes), evid = 0L, x = c(0, rosTimes))
  # observed order on y' = t - y from the error ratio over two halvings of
  # the step, h to h/4, chosen so both errors sit well above round-off.  With
  # tolerances this loose and hmin above the interval, each observation
  # interval is one step.
  rosOrder <- function(method, h) {
    .err <- vapply(
      c(h, h / 4),
      function(.h) {
        .s <- rxSolve(
          rosLin,
          et(seq(.h, 2, by = .h)),
          c(y = 0),
          method = method,
          atol = 1e3,
          rtol = 1e3,
          hmin = 10,
          returnType = "data.frame"
        )
        abs(.s$y[nrow(.s)] - rosLinExact(2))
      },
      numeric(1)
    )
    log2(.err[1] / .err[2]) / 2
  }

  for (.m in c("ros4", "ros43", "ros6", "ros54p")) {
    test_that(paste(.m, "matches the closed forms when the right-hand side depends on time"), {
      .cos <- rxSolve(
        rosCos,
        et(rosTimes),
        c(y = 0),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      expect_lt(max(abs(.cos$y - sin(rosTimes))), 1e-9)
      .lin <- rxSolve(
        rosLin,
        et(rosTimes),
        c(y = 0),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      expect_lt(max(abs(.lin$y - rosLinExact(rosTimes))), 1e-9)
      .cov <- rxSolve(
        rosCov,
        rosCovData,
        c(y = 0),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        covsInterpolation = "linear",
        returnType = "data.frame"
      )
      .cov <- .cov[.cov$time > 0, ]
      expect_identical(.cov$time, rosTimes)
      expect_lt(max(abs(.cov$y - rosLinExact(rosTimes))), 1e-9)
    })

    test_that(paste(.m, "restarts correctly at a dose inside a time-dependent solve"), {
      .ev <- et(amt = 5, time = 1.3, cmt = "y") |> et(rosTimes)
      .s <- rxSolve(rosLin, .ev, c(y = 0), method = .m, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      .exact <- rosLinExact(.s$time) + ifelse(.s$time >= 1.3, 5 * exp(-(.s$time - 1.3)), 0)
      expect_identical(.s$time, rosTimes)
      expect_lt(max(abs(.s$y - .exact)), 1e-9)
    })

    test_that(paste(.m, "gives an autonomous model the same results with the df/dt path on"), {
      # the second model reads t, so the solve takes the df/dt path, but its
      # f does not change with t: the path must add exactly nothing
      .aut <- rxode2({
        d / dt(y) <- -0.3 * y
      })
      .tdep <- rxode2({
        d / dt(y) <- -0.3 * y + 0 * sin(t)
      })
      .a <- rxSolve(.aut, et(rosTimes), c(y = 10), method = .m, returnType = "data.frame")
      .b <- rxSolve(.tdep, et(rosTimes), c(y = 10), method = .m, returnType = "data.frame")
      expect_identical(.b$y, .a$y)
    })
  }

  test_that("ros4, ros43 and ros6 keep their order when the right-hand side depends on time", {
    expect_lt(abs(rosOrder("ros4", 0.05) - 4), 0.25)
    expect_lt(abs(rosOrder("ros43", 0.05) - 4), 0.25)
    expect_lt(abs(rosOrder("ros6", 0.2) - 6), 0.25)
  })

  # The discrete-adjoint Rosenbrock methods (#1962) take the same stage times
  # and df/dt term, in the forward step and in its transpose.  With
  # y' = t - k*y, k = 1, the sensitivity has a closed form too:
  # dy/dk = 2 - t - (2 + t)*exp(-t), and a bolus A at td adds
  # -A*(t - td)*exp(-(t - td)).
  rosSensExact <- function(t) 2 - t - (2 + t) * exp(-t)
  rosAdj <- function(txt, ev, method, ..., inits = c(y = 0)) {
    .s <- rxSolveAdjointRk4(
      txt,
      ev,
      params = c(k = 1),
      calcSens = "k",
      method = method,
      inits = inits,
      returnType = "data.frame",
      ...
    )
    # a missing state or sensitivity column, or an empty solve, would compare nothing
    stopifnot(nrow(.s) > 0L, all(c("y", "rx__sens_y_BY_k__") %in% names(.s)))
    .s
  }
  rosAdjLin <- "d/dt(y) = t - k*y"
  # observed order of y and of dy/dk, as rosOrder()
  rosAdjOrder <- function(method, h) {
    .err <- vapply(
      c(h, h / 4),
      function(.h) {
        .s <- rosAdj(rosAdjLin, et(seq(.h, 2, by = .h)), method, atol = 1e3, rtol = 1e3, hmin = 10)
        .n <- nrow(.s)
        c(abs(.s$y[.n] - rosLinExact(2)), abs(.s$rx__sens_y_BY_k__[.n] - rosSensExact(2)))
      },
      numeric(2)
    )
    log2(.err[, 1] / .err[, 2]) / 2
  }

  for (.m in c("ros4s", "ros43s", "ros6s")) {
    test_that(paste(.m, "matches the closed forms and sensitivities when the right-hand side depends on time"), {
      .cos <- rosAdj("d/dt(y) = (k + 1)*cos(t)", et(rosTimes), .m, atol = 1e-10, rtol = 1e-10)
      expect_identical(.cos$time, rosTimes)
      expect_lt(max(abs(.cos$y - 2 * sin(rosTimes))), 1e-9)
      expect_lt(max(abs(.cos$rx__sens_y_BY_k__ - sin(rosTimes))), 1e-9)
      .lin <- rosAdj(rosAdjLin, et(rosTimes), .m, atol = 1e-10, rtol = 1e-10)
      expect_identical(.lin$time, rosTimes)
      expect_lt(max(abs(.lin$y - rosLinExact(rosTimes))), 1e-9)
      expect_lt(max(abs(.lin$rx__sens_y_BY_k__ - rosSensExact(rosTimes))), 1e-9)
      .cov <- rosAdj(
        "d/dt(y) = x - k*y",
        rosCovData,
        .m,
        atol = 1e-10,
        rtol = 1e-10,
        covsInterpolation = "linear"
      )
      .cov <- .cov[.cov$time > 0, ]
      expect_identical(.cov$time, rosTimes)
      expect_lt(max(abs(.cov$y - rosLinExact(rosTimes))), 1e-9)
      expect_lt(max(abs(.cov$rx__sens_y_BY_k__ - rosSensExact(rosTimes))), 1e-9)
    })

    test_that(paste(.m, "restarts correctly at a dose inside a time-dependent solve"), {
      .ev <- et(amt = 5, time = 1.3, cmt = "y") |> et(rosTimes)
      .s <- rosAdj(rosAdjLin, .ev, .m, atol = 1e-10, rtol = 1e-10)
      .dt <- .s$time - 1.3
      .after <- .s$time >= 1.3
      expect_identical(.s$time, rosTimes)
      expect_lt(max(abs(.s$y - rosLinExact(.s$time) - ifelse(.after, 5 * exp(-.dt), 0))), 1e-9)
      expect_lt(
        max(abs(.s$rx__sens_y_BY_k__ - rosSensExact(.s$time) - ifelse(.after, -5 * .dt * exp(-.dt), 0))),
        1e-9
      )
    })

    test_that(paste(.m, "gives an autonomous model the same results with the df/dt path on"), {
      .a <- rosAdj("d/dt(y) = -k*y", et(rosTimes), .m, inits = c(y = 10))
      .b <- rosAdj("d/dt(y) = -k*y + 0*sin(t)", et(rosTimes), .m, inits = c(y = 10))
      expect_identical(.a$time, rosTimes)
      expect_gt(min(abs(.a$rx__sens_y_BY_k__)), 0)
      expect_identical(.b$y, .a$y)
      expect_identical(.b$rx__sens_y_BY_k__, .a$rx__sens_y_BY_k__)
    })
  }

  test_that("ros4s, ros43s and ros6s keep their order (and their sensitivities') when the right-hand side depends on time", {
    expect_lt(max(abs(rosAdjOrder("ros4s", 0.05) - 4)), 0.25)
    # ros43s: y as ros43 at h = 0.05; dy/dk from h = 0.2, its h/4 error at
    # h = 0.05 already sitting near round-off
    expect_lt(abs(rosAdjOrder("ros43s", 0.05)[1] - 4), 0.25)
    expect_lt(abs(rosAdjOrder("ros43s", 0.2)[2] - 4), 0.25)
    expect_lt(max(abs(rosAdjOrder("ros6s", 0.2) - 6)), 0.25)
  })
})
