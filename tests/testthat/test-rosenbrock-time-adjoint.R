rxTest({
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
  # observed order of y and of dy/dk, as rosOrder() in test-rosenbrock-time.R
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
