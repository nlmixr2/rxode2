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
})
