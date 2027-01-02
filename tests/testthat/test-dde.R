rxTest({
  # Delay differential equations: delay(state, T) gives the value of `state`
  # at the past time t - T (Monolix semantics).

  ## Classic linear DDE  y'(t) = -delay(y, 1),  history y(t) = 1 for t <= 0.
  ## Method of steps gives the exact piecewise solution:
  ##   [0,1]: y = 1 - t
  ##   [1,2]: y = t^2/2 - 2t + 3/2
  .exact <- function(t) ifelse(t <= 1, 1 - t, t^2 / 2 - 2 * t + 3 / 2)

  .dde <- rxode2({
    y(0) <- 1
    d/dt(y) <- -delay(y, 1)
  })

  test_that("delay() parses and round-trips in the normalized model", {
    expect_true(grepl("delay(y,1)", rxNorm(.dde), fixed = TRUE))
    expect_equal(unname(rxModelVars(.dde)$flags[["hasDelay"]]), 1L)
  })

  test_that("delay()/rxDelayD() are valid off a d/dt() line (keyed to the delayed state)", {
    ## delay()'s history slot is keyed to the DELAYED STATE (its first argument),
    ## whose per-state __DDT__ define is emitted model-wide -- so delay() is valid
    ## anywhere the state is, not only on a d/dt() right-hand side.  This lets the
    ## discrete-adjoint machinery use delay() in plain lhs (rx__adjFP_*) assignments.
    expect_s3_class(
      suppressMessages(rxode2({
      d/dt(y) <- -y
      y(0) <- 10
      z <- delay(y, 1)
    })),
      "rxode2"
    )
    expect_s3_class(
      suppressMessages(rxode2({
      d/dt(y) <- -y
      y(0) <- 10
      z <- rxDelayD(y, 1)
    })),
      "rxode2"
    )
    ## the delayed model still reports hasDelay so the dense-history path engages
    .m <- rxode2({
      d/dt(y) <- -y
      y(0) <- 10
      z <- delay(y, 1)
    })
    expect_equal(unname(rxModelVars(.m)$flags[["hasDelay"]]), 1L)
  })

  test_that("delay() at a dose's breaking point: f() pre-dose, outputs post-dose (#2754)", {
    ## at t = t_dose + T the dose modifiers (f(), alag(), ...) read the value
    ## just before the dose; outputs and the ODE read the value after it
    ## (at the history start, the pre-history; see #1140)
    .f <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        f(y2) <- delay(y, tau)
        dl <- delay(y, tau)
        ddl <- rxDelayD(y, tau)
        ddl2 <- rxDelayD2(y, tau)
      })
    }
    .pre <- 100 * exp(-0.3 * 4)
    .post <- .pre + 100
    ## ros4, dop5 and bs overshoot the dose time and interpolate back
    for (.m in c("dop853", "dop853+ros4", "ros4", "dop5", "bs", "liblsoda")) {
      for (.tau in c(2, 0.7)) {
        .e <- et(amt = 100, time = 0, cmt = "y") |>
          et(amt = 100, time = 4, cmt = "y") |>
          et(amt = 1, time = 4 + .tau, cmt = "y2") |>
          et(c(.tau + 1, .tau + 4, .tau + 4.5))
        .s <- rxSolve(.f, .e, params = c(tau = .tau), method = .m, returnType = "data.frame")
        expect_equal(.s$dl[2], .post, tolerance = 1e-6, info = .m)
        expect_equal(.s$ddl[2], -0.3 * .post, tolerance = 1e-5, info = .m)
        expect_equal(.s$ddl2[2], 0.09 * .post, tolerance = 5e-3, info = .m)
        expect_equal(.s$dl[3], .post * exp(-0.3 * 0.5), tolerance = 1e-6, info = .m)
        expect_equal(.s$y2[3], .pre, tolerance = 1e-6, info = .m)
      }
    }
    .g <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        f(y2) <- delay(y, tau)
      })
    }
    ## alag(), dur() and rxDelayD() in f() read the pre-dose side as well
    .gm <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        d/dt(y3) <- 0
        d/dt(y4) <- 0
        alag(y2) <- delay(y, 2) / 100
        dur(y3) <- delay(y, 2) / 100
        f(y4) <- -rxDelayD(y, 2)
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 4, cmt = "y") |>
      et(amt = 1, time = 6, cmt = "y2") |>
      et(amt = 1, time = 6, cmt = "y3", rate = -2) |>
      et(amt = 1, time = 6, cmt = "y4") |>
      et(6.5)
    .s <- rxSolve(.gm, .e, returnType = "data.frame")
    expect_equal(.s$y2, 1)
    expect_equal(.s$y3, 1, tolerance = 1e-6)
    expect_equal(.s$y4, 0.3 * .pre, tolerance = 1e-5)
    ## rate(): the value that starts an infusion is read pre-dose; a running
    ## infusion's re-read at a record holds from it on, post-dose like the ODE
    .gr <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        rate(y2) <- delay(y, 2) + 1
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 4, cmt = "y") |>
      et(amt = 1, time = 6, cmt = "y2", rate = -1) |>
      et(6.02)
    .s <- rxSolve(.gr, .e, returnType = "data.frame")
    expect_equal(.s$y2, (.pre + 1) * 0.02, tolerance = 1e-4)
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 4, cmt = "y") |>
      et(amt = 1000, time = 3, cmt = "y2", rate = -1) |>
      et(c(6, 7))
    .s <- rxSolve(.gr, .e, returnType = "data.frame")
    expect_equal(diff(.s$y2), .post + 1, tolerance = 1e-4)
    ## nonmem: the value read at a record holds over the interval it ends
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 4, cmt = "y") |>
      et(amt = 1000, time = 3, cmt = "y2", rate = -1) |>
      et(c(5, 6, 7))
    .s <- rxSolve(.gr, .e, nonmem = TRUE, returnType = "data.frame")
    expect_equal(.s$y2[2] - .s$y2[1], .pre + 1, tolerance = 1e-4)
    ## a first dose off time zero, read through a rounded t - T
    .e <- et(amt = 100, time = 0.1, cmt = "y") |>
      et(amt = 1, time = 0.1 + 0.2, cmt = "y2") |>
      et(0.5)
    .s <- rxSolve(.g, .e, params = c(tau = 0.2), returnType = "data.frame")
    expect_equal(.s$y2, 0)
    ## a long delay: t - T rounds on the scale of T, not of t - T
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 0.2, cmt = "y") |>
      et(amt = 1, time = 10000.2, cmt = "y2") |>
      et(10001)
    .s <- rxSolve(.g, .e, params = c(tau = 10000), returnType = "data.frame")
    expect_equal(.s$y2, 100 * exp(-0.3 * 0.2), tolerance = 1e-6)
    ## a past() pre-history read earlier in f() leaves the later delay() on
    ## the pre-dose side
    .gp <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        f(y2) <- delay(y, 50) + delay(y, 2)
        past(y, 50) <- 0
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "y") |>
      et(amt = 100, time = 4, cmt = "y") |>
      et(amt = 1, time = 6, cmt = "y2") |>
      et(7)
    .s <- rxSolve(.gp, .e, returnType = "data.frame")
    expect_equal(.s$y2, .pre, tolerance = 1e-6)
    ## steady state: dose times inside the periodic history and after it
    .trough <- 100 * exp(-0.3 * 24) / (1 - exp(-0.3 * 24))
    for (.m in c("dop853", "ros4")) {
      for (.tau in c(24, 36, 48, 60)) {
        .t2 <- c(.tau - 24, .tau + 24)
        .t2 <- .t2[.t2 > 0]
        .e <- et(amt = 100, time = 0, cmt = "y", ss = 1, ii = 24, addl = 4) |>
          et(amt = 1, time = .t2, cmt = "y2") |>
          et(120)
        .s <- rxSolve(.g, .e, params = c(tau = .tau), method = .m, returnType = "data.frame")
        expect_equal(.s$y2, length(.t2) * .trough, tolerance = 1e-5, info = paste(.m, .tau))
      }
    }
    ## an interval that binary floating point does not hold exactly: f() reads
    ## the trough, an output the peak, at a copy's dose time
    .gs <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(y2) <- 0
        f(y2) <- delay(y, 1.4)
        dl <- delay(y, 1.4)
      })
    }
    .tr7 <- 100 * exp(-0.21) / (1 - exp(-0.21))
    .e <- et(amt = 100, time = 0.3, cmt = "y", ss = 1, ii = 0.7, addl = 4) |>
      et(amt = 1, time = 1, cmt = "y2") |>
      et(c(1, 1.05))
    for (.m in c("dop853", "ros4")) {
      .s <- rxSolve(.gs, .e, method = .m, returnType = "data.frame")
      expect_equal(.s$dl[1], .tr7 + 100, tolerance = 1e-5, info = .m)
      expect_equal(.s$y2[2], .tr7, tolerance = 1e-5, info = .m)
    }
    ## the ODE right-hand side reads the post-dose side: a step starting on
    ## the breaking point integrates the delayed dose (not stepped over)
    .h <- function() {
      ini({
        k <- 0.3
      })
      model({
        d/dt(y) <- -k * y
        d/dt(z) <- delay(y, tau)
      })
    }
    .e <- et(amt = 100, time = -2000, cmt = "y") |>
      et(amt = 100, time = -1000, cmt = "y") |>
      et(c(0, 5))
    for (.m in c("dop853", "ros4", "rk4s", "ab")) {
      .s <- suppressWarnings(rxSolve(.h, .e, params = c(tau = 1000), method = .m, returnType = "data.frame"))
      expect_equal(diff(.s$z), 100 / 0.3 * (1 - exp(-1.5)), tolerance = 1e-4, info = .m)
    }
    .e <- et(amt = 100, time = 0, cmt = "y") |> et(c(1000, 1005))
    for (.m in c("dop853", "ros4")) {
      .s <- rxSolve(.h, .e, params = c(tau = 1000), method = .m, returnType = "data.frame")
      expect_equal(diff(.s$z), 100 / 0.3 * (1 - exp(-1.5)), tolerance = 1e-4, info = .m)
    }
  })

  test_that("delay()'s first argument must be an ODE state, not a parameter", {
    ## delay() interpolates the dense history of a differential state, so its
    ## first argument must have a d/dt() defined.  Passing a parameter
    ## (kel here) used to be silently swallowed as an algebraic compartment;
    ## it must error instead.
    expect_error(
      rxode2({
      d/dt(central) <- -kel * central + delay(kel, 5)
      conc <- central / v
    }),
      "syntax error"
    )
    expect_output(
      try(
        rxode2({
        d/dt(central) <- -kel * central + delay(kel, 5)
        conc <- central / v
      }),
        silent = TRUE
      ),
      "must be an ODE state"
    )
    ## the same expression with a genuine state is fine
    expect_s3_class(
      rxode2({
      d/dt(central) <- -kel * central + kel * delay(central, 5)
      conc <- central / v
    }),
      "rxode2"
    )
  })

  test_that("delay differential equation matches the analytic solution", {
    .tt <- seq(0, 2, by = 0.1)
    .s <- rxSolve(.dde, et(.tt), atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s$y - .exact(.s$time))) < 1e-6)
  })

  test_that("delay models default to the dense dop853+ros4 composite", {
    .tt <- seq(0, 2, by = 0.5)
    ## no method specified -> auto dense dop853+ros4
    .s <- rxSolve(.dde, et(.tt), atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s$y - .exact(.s$time))) < 1e-6)
    ## explicit dop853 also works (dense enabled automatically)
    .s2 <- rxSolve(.dde, et(.tt), method = "dop853", atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s2$y - .exact(.s2$time))) < 1e-6)
    ## explicit composite works
    .s3 <- rxSolve(.dde, et(.tt), method = "dop853+ros4", atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s3$y - .exact(.s3$time))) < 1e-6)
  })

  test_that("small delays (below the natural step size) stay accurate", {
    ## y'(t) = -delay(y, 0.5), history 1.  Method of steps:
    ##   [0,0.5]:   y = 1 - t
    ##   [0.5,1]:   y = t^2/2 - 1.5 t + 1.125
    .exact05 <- function(t) {
      ifelse(t <= 0.5, 1 - t, t^2 / 2 - 1.5 * t + 1.125)
    }
    .dde05 <- rxode2({
      y(0) <- 1
      d/dt(y) <- -delay(y, 0.5)
    })
    .tt <- seq(0, 1, by = 0.1)
    ## an intentionally huge hmax must be overridden by the delay step cap
    .s <- rxSolve(.dde05, et(.tt), atol = 1e-10, rtol = 1e-10, hmax = 100)
    expect_true(max(abs(.s$y - .exact05(.tt))) < 1e-6)
  })

  test_that("delay models reject solvers that cannot record dense history", {
    .tt <- seq(0, 2, by = 0.5)
    expect_error(rxSolve(.dde, et(.tt), method = "lsoda"), "dense")
  })

  test_that("delay models solve with the dense dop5 and bs paths (#1599)", {
    .tt <- seq(0, 2, by = 0.1)
    for (.m in c("dop5", "bs")) {
      .s <- rxSolve(.dde, et(.tt), method = .m, atol = 1e-10, rtol = 1e-10)
      expect_true(max(abs(.s$y - .exact(.tt))) < 1e-5, label = .m)
      ## the step cap (the delay) needs far more than maxsteps steps
      expect_error(
        suppressMessages(suppressWarnings(
          rxSolve(.dde, et(c(0, 2)), method = .m, maxsteps = 3)
        )),
        "could not solve"
      )
    }
    ## doses, an infusion and a steady state between observations: every
    ## interval must record history, so dop5/bs/ros4 agree with dop853
    .pk <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * delay(depot, 0.7) - kel * central
      ka <- 1.2
      kel <- 0.3
    })
    .ev <- et(amt = 10, ii = 6, ss = 1, cmt = "depot") |>
      et(amt = 5, time = 3.3, cmt = "depot") |>
      et(amt = 4, time = 7.1, rate = 2, cmt = "central") |>
      et(seq(0, 12, by = 1))
    .ref <- rxSolve(.pk, .ev, method = "dop853", atol = 1e-10, rtol = 1e-10)
    for (.m in c("dop5", "bs", "ros4")) {
      .s <- rxSolve(.pk, .ev, method = .m, atol = 1e-10, rtol = 1e-10)
      expect_equal(.s$central, .ref$central, tolerance = 1e-5, label = .m)
      expect_equal(.s$depot, .ref$depot, tolerance = 1e-5, label = .m)
    }
  })

  test_that("delay models solve with cvode (#1599)", {
    .tt <- seq(0, 2, by = 0.1)
    .s <- rxSolve(.dde, et(.tt), method = "cvode", atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s$y - .exact(.tt))) < 1e-6)
    ## dense = FALSE still records the history
    .s <- rxSolve(.dde, et(.tt), method = "cvode", dense = FALSE, atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s$y - .exact(.tt))) < 1e-6)
    .pk <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * delay(depot, 0.7) - kel * central
      ka <- 1.2
      kel <- 0.3
    })
    .ev <- et(amt = 10, ii = 6, ss = 1, cmt = "depot") |>
      et(amt = 5, time = 3.3, cmt = "depot") |>
      et(amt = 4, time = 7.1, rate = 2, cmt = "central") |>
      et(seq(0, 12, by = 1)) |>
      et(id = 1:3)
    .ref <- rxSolve(.pk, .ev, method = "dop853", atol = 1e-10, rtol = 1e-10)
    .s <- rxSolve(.pk, .ev, method = "cvode", atol = 1e-10, rtol = 1e-10)
    expect_equal(.s$central, .ref$central, tolerance = 1e-6)
    expect_equal(.s$depot, .ref$depot, tolerance = 1e-6)
    .s2 <- rxSolve(.pk, .ev, method = "cvode", atol = 1e-10, rtol = 1e-10, cores = 2)
    expect_equal(as.data.frame(.s2), as.data.frame(.s))
    ## observations on the breakpoints (dose time + k * tau), where the
    ## solution has a kink
    .bp <- rxode2({
      d/dt(central) <- -0.3 * delay(central, 2)
    })
    .s <- rxSolve(.bp, et(amt = 10, cmt = "central") |> et(0:6), method = "cvode", atol = 1e-10, rtol = 1e-10)
    expect_equal(.s$central, c(10, 10, 10, 7, 4, 1.45, -0.2), tolerance = 1e-7)
    ## the step cap (the delay) needs far more than maxsteps steps
    expect_error(
      suppressMessages(suppressWarnings(
        rxSolve(.dde, et(c(0, 2)), method = "cvode", maxsteps = 3)
      )),
      "could not solve"
    )
  })

  test_that("delay models solve with liblsoda when dense = TRUE (#1599)", {
    .bp <- rxode2({
      d/dt(central) <- -0.3 * delay(central, 2)
    })
    ## observations on the breakpoints (dose time + k * tau)
    .s <- rxSolve(
      .bp,
      et(amt = 10, cmt = "central") |> et(0:6),
      method = "liblsoda",
      dense = TRUE,
      atol = 1e-10,
      rtol = 1e-10
    )
    expect_equal(.s$central, c(10, 10, 10, 7, 4, 1.45, -0.2), tolerance = 1e-7)
    .pk <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * delay(depot, 0.7) - kel * central
      ka <- 1.2
      kel <- 0.3
    })
    .ev <- et(amt = 10, ii = 6, ss = 1, cmt = "depot") |>
      et(amt = 5, time = 3.3, cmt = "depot") |>
      et(amt = 4, time = 7.1, rate = 2, cmt = "central") |>
      et(seq(0, 12, by = 1)) |>
      et(id = 1:3)
    .ref <- rxSolve(.pk, .ev, method = "cvode", atol = 1e-10, rtol = 1e-10)
    .s <- rxSolve(.pk, .ev, method = "liblsoda", dense = TRUE, atol = 1e-10, rtol = 1e-10)
    expect_equal(.s$central, .ref$central, tolerance = 1e-6)
    expect_equal(.s$depot, .ref$depot, tolerance = 1e-6)
    .s2 <- rxSolve(.pk, .ev, method = "liblsoda", dense = TRUE, atol = 1e-10, rtol = 1e-10, cores = 2)
    expect_equal(as.data.frame(.s2), as.data.frame(.s))
    ## without dense = TRUE liblsoda switches to "dop853+ros4"
    .d <- rxSolve(.pk, .ev, method = "liblsoda", atol = 1e-10, rtol = 1e-10)
    .c <- rxSolve(.pk, .ev, method = "dop853+ros4", dense = TRUE, atol = 1e-10, rtol = 1e-10)
    expect_equal(as.data.frame(.d), as.data.frame(.c))
  })

  test_that("stiff delay models solve with the dense ros4 path", {
    .tt <- seq(0, 2, by = 0.1)
    ## ros4 dense output is recorded and interpolated for delay(); the linear
    ## DDE must match the analytic solution on the ros4 path too
    .s <- rxSolve(.dde, et(.tt), method = "ros4", atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s$y - .exact(.tt))) < 1e-5)

    ## a genuinely stiff DDE that overwhelms dop853 (too many steps) solves
    ## fine with ros4
    .stiff <- rxode2({
      y(0) <- 1
      d/dt(y) <- -1e5 * (y - delay(y, 0.2)) - delay(y, 0.2)
    })
    .ss <- rxSolve(.stiff, et(seq(0, 3, by = 0.5)), method = "ros4")
    expect_false(any(is.na(.ss$y)))
    expect_true(all(.ss$y > 0))
  })

  test_that("delay() works with an expression for the delay duration", {
    .m <- rxode2({
      tau <- 0.5
      y(0) <- 2
      d/dt(y) <- -delay(y, tau * 2)
    })
    ## delay duration is 1; on [0,1] history is constant 2 so y' = -2, y = 2 - 2t
    .s <- rxSolve(.m, et(seq(0, 1, by = 0.25)), atol = 1e-10, rtol = 1e-10)
    expect_equal(.s$y, 2 - 2 * .s$time, tolerance = 1e-6)
  })

  test_that("the dop853+ros4 composite switches to ros4 mid-solve for stiff DDEs", {
    ## A very stiff delay model that pure dop853 cannot handle (too many steps).
    .st <- rxode2({
      y(0) <- 1
      d/dt(y) <- -1e5 * (y - delay(y, 0.2)) - delay(y, 0.2)
    })
    .ev <- et(seq(0, 3, by = 0.5))
    ## pure dop853 fails on this stiff problem ...
    expect_error(rxSolve(.st, .ev, method = "dop853"))
    ## ... but the composite default solves it by switching to ros4, matching
    ## the pure ros4 solution.  Both are compared at a tight tolerance: over
    ## 0-3 this solution moves by only ~1.5e-4, so at the default tolerances
    ## the two discretizations differ by more than the whole variation and the
    ## comparison says nothing.  They converge on each other as the tolerance
    ## tightens, which is the actual claim.
    .comp <- rxSolve(.st, .ev, atol = 1e-10, rtol = 1e-10)
    .ros <- rxSolve(.st, .ev, method = "ros4", atol = 1e-10, rtol = 1e-10)
    expect_false(any(is.na(.comp$y)))
    expect_equal(.comp$y, .ros$y, tolerance = 1e-4)

    ## Mixed stiffness: non-stiff early (dop853), very stiff after t=1.5 (ros4).
    ## The composite must switch mid-solve and mix dop853/ros4 dense history.
    .mix <- rxode2({
      kk <- 0.5 + 1e5 / (1 + exp(-(t - 1.5) * 40))
      y(0) <- 1
      d/dt(y) <- -kk * (y - delay(y, 0.2)) - delay(y, 0.2)
    })
    .evm <- et(seq(0, 3, by = 0.25))
    expect_error(rxSolve(.mix, .evm, method = "dop853")) # dop853 alone fails
    .cm <- rxSolve(.mix, .evm) # composite switches
    .rm <- rxSolve(.mix, .evm, method = "ros4")
    expect_false(any(is.na(.cm$y)))
    expect_equal(.cm$y, .rm$y, tolerance = 1e-3)
  })

  test_that("multi-subject DDE solves keep per-subject history isolated", {
    .tt <- seq(0, 2, by = 0.25)
    .ev <- et(.tt)
    .ev$id <- 1
    .e3 <- do.call(
      rbind,
      lapply(1:3, function(i) {
        d <- .ev
        d$id <- i
        d
      })
    )
    .s3 <- rxSolve(.dde, .e3, atol = 1e-10, rtol = 1e-10)
    expect_true(max(abs(.s3$y - .exact(.s3$time))) < 1e-6)
  })

  test_that("a delayed-logistic DDE solves without error", {
    ## Hutchinson's equation: N'(t) = r N (1 - N(t-tau)/K)
    .log <- rxode2({
      r <- 0.5
      K <- 10
      tau <- 1
      N(0) <- 2
      d/dt(N) <- r * N * (1 - delay(N, tau) / K)
    })
    .s <- rxSolve(.log, et(seq(0, 20, by = 0.5)))
    expect_false(any(is.na(.s$N)))
    expect_true(all(.s$N > 0))
  })

  test_that("dense history is recorded only for the states delay() looks back on", {
    ## delay() references the SECOND state; the first state is not delayed.  The
    ## solver records dense history only for delayed states (propDelay bit in
    ## stateProp), so this exercises the compaction + the state-index -> history
    ## column map in _rxDelay.  The delayed state's trajectory must match the
    ## same equation solved on its own.
    .two <- rxode2({
      d/dt(a) <- -a
      d/dt(b) <- -0.5 * b + 0.3 * delay(b, 1)
      a(0) <- 5
      b(0) <- 1
    })
    .one <- rxode2({
      d/dt(b) <- -0.5 * b + 0.3 * delay(b, 1)
      b(0) <- 1
    })
    ## stateProp carries the delay bit only on the delayed state (b, index 1).
    .sp <- rxModelVars(.two)$stateProp
    expect_equal(bitwAnd(.sp[1], 262144L), 0L) # a: not delayed
    expect_equal(bitwAnd(.sp[2], 262144L), 262144L) # b: delayed
    .ev <- et(seq(0, 10, by = 0.5))
    .s2 <- rxSolve(.two, .ev, atol = 1e-10, rtol = 1e-10)
    .s1 <- rxSolve(.one, .ev, atol = 1e-10, rtol = 1e-10)
    ## the compacted column maps back to the right state: b matches the
    ## standalone solve, and the undelayed state a still decays as exp(-t).
    expect_true(max(abs(.s2$b - .s1$b)) < 1e-6)
    expect_true(max(abs(.s2$a - 5 * exp(-.s2$time))) < 1e-5)
  })

  test_that("param-dependent delay: forward-sens dose-induced jump matches FD", {
    # .rxDelaySensJump reproduces the dose-induced breaking-point jump in the
    # 1st-order tau-sensitivity as a modeled-lag/F bolus on the sens compartment
    # (no runtime break events).  Assemble base + smooth sens + the alag/f lines,
    # compare the AUTO-WIRED forward sensitivity d/dtau to finite diffs.
    base <- "d/dt(central) = -k * delay(central, tau)"
    p <- c(k = 0.3, tau = 2)
    ev <- et(amt = 10, cmt = "central") %>% et(seq(0.7, 15, by = 1.7))
    # the build auto-emits the alag()/f() jump lines on the sens compartment
    .m <- rxode2::rxode2(base, calcSens = c("k", "tau"))
    expect_true(any(grepl(
      "alag(rx__sens_central_BY_tau__)=tau",
      strsplit(rxode2::rxNorm(.m), "\n")[[1]],
      fixed = TRUE
    )))
    # and rxSolve auto-adds the mirroring sens-compartment dose -> jump captured
    sj <- as.data.frame(rxode2::rxSolve(.m, ev, params = p, method = "dop853", atol = 1e-10, rtol = 1e-10, cores = 1))
    ex <- rxode2::.rxAdjointExpand(base, c("k", "tau"))
    madj <- rxode2::rxode2(ex$text)
    sb <- function(pp) {
      as.data.frame(rxode2::rxSolve(
        madj,
        ev,
        params = pp,
        method = "dop853",
        atol = 1e-10,
        rtol = 1e-10,
        cores = 1
      ))$central
    }
    # A dose-induced delay breaking point puts a KINK in central(tau), so a
    # central difference straddling it is O(1)-noisy and gets WORSE as h->0 (h=1e-3
    # lands right in that regime -> ~6e-3; h=1e-2 averages over the kink -> ~7e-4).
    # Use the well-conditioned h to validate the analytic sensitivity.
    hh <- 1e-2
    pp <- p
    pm <- p
    pp["tau"] <- pp["tau"] + hh
    pm["tau"] <- pm["tau"] - hh
    fd <- (sb(pp) - sb(pm)) / (2 * hh)
    expect_lt(max(abs(sj[["rx__sens_central_BY_tau__"]] - fd)), 5e-3)
  })

  test_that("an lhs reading delay() is reported correctly in the output (#1140)", {
    # The output data frame recalculates lhs after the solve; the delay history
    # used to be freed at the end of each subject's solve, so such an lhs
    # reported the constant pre-history (0) at every record even though the
    # delayed value drove the ODE.
    .m <- rxode2("a = 0.5 * delay(x, tau)\nd/dt(x) = -k * x + a")
    .ev <- et(amt = 10, cmt = "x") %>% et(seq(0, 24, by = 0.5))
    # tau = 2 lands t - tau on the output grid, so a[t] must match 0.5 * x[t - 2]
    .check <- function(.s) {
      .d <- as.data.frame(.s)
      # at t = tau the lookup time equals the solve start (td <= delayT0), so
      # the boundary record still legitimately reports the pre-history (0)
      expect_equal(.d$a[.d$time <= 2], rep(0, sum(.d$time <= 2)), tolerance = 1e-12)
      # match the delayed lookup by time rather than a row offset
      .j <- match(.d$time - 2, .d$time)
      .i <- which(.d$time > 2)
      expect_equal(.d$a[.i], 0.5 * .d$x[.j[.i]], tolerance = 1e-6)
    }
    .check(rxSolve(.m, c(k = 0.3, tau = 2), .ev)) # dop853+ros4 default
    .check(rxSolve(.m, c(k = 0.3, tau = 2), .ev, method = "ros4")) # stiff path
    # multi-subject parallel solve: each subject keeps its own history
    .p <- data.frame(k = seq(0.1, 0.9, length.out = 4), tau = 2)
    .d <- rxSolve(.m, .p, .ev, cores = 2)
    for (.di in split(as.data.frame(.d), .d$sim.id)) {
      .check(.di)
    }
  })

  test_that("delay()/past() models with an if/else block solve (#1151)", {
    # rxNorm() emits `}` and `else` on separate top-level lines, which is only
    # valid R inside a `{ }` block; .rxDelayTerms()/.rxPastTerms()/.rxModelDefs()
    # used to parse the bare normalized text and choke on the `else`.
    .m <- rxode2({
      if (FLAG == 1) {
        kx <- 0
      } else {
        kx <- 5
      }
      d/dt(A1) <- 1 - kg * A1
      d/dt(A2) <- kx * delay(A1, tau1)
    })
    .dt <- .rxDelayTerms(.m)
    expect_equal(.dt$state, "A1")
    expect_equal(.dt$tau, "tau1")
    expect_null(.rxPastTerms(.m))
    # branch assignments are collected as a conservative (rhs1)+(rhs2) union
    expect_equal(.rxModelDefs(.m), c(kx = "(0)+(5)"))

    # past() line alongside the if/else still catalogs at the top level
    .mp <- rxode2({
      if (FLAG == 1) {
        kx <- 0
      } else {
        kx <- 5
      }
      past(A1, tau1) <- 7
      kel <- kg * 2
      d/dt(A1) <- 1 - kg * A1
      d/dt(A2) <- kx * delay(A1, tau1)
    })
    .pt <- .rxPastTerms(.mp)
    expect_equal(.pt[[1L]]$state, "A1")
    expect_equal(.pt[[1L]]$tau, "tau1")
    expect_equal(.pt[[1L]]$expr, "7")
    expect_equal(.rxModelDefs(.mp), c(kx = "(0)+(5)", kel = "kg * 2"))

    # end-to-end solve of the issue reproducer
    f <- function() {
      ini({
        kg <- 0.4
        k4 <- 0.3
        tau1 <- 5
        prop.sd <- 0.1
      })
      model({
        if (FLAG == 1) {
          kx <- 0
        } else {
          kx <- 5
        }
        d/dt(A1) <- 1 - kg * A1
        d/dt(A2) <- k4 * A1 - kx * delay(A1, tau1)
        cp <- A2
        cp ~ prop(prop.sd)
      })
    }
    .ev <- et(seq(0, 20, by = 1))
    .ev$FLAG <- 1
    .s <- suppressWarnings(rxSolve(rxode2(f), .ev))
    expect_true(all(is.finite(.s$cp)))

    # and with an explicit past() history line
    .s2 <- suppressWarnings(rxSolve(.mp, c(kg = 0.4, tau1 = 5), .ev))
    expect_true(all(is.finite(.s2$A2)))
  })

  test_that("past() inside an if/else branch is rejected, not silently skipped (#1151)", {
    # a conditional past() is invisible to the top-level scan and its C emission
    # would leave the history undefined on the other branch
    .m <- rxode2({
      if (FLAG == 1) {
        past(A1, tau1) <- 7
      } else {
        past(A1, tau1) <- 5
      }
      d/dt(A1) <- 1 - kg * A1
      d/dt(A2) <- delay(A1, tau1)
    })
    expect_error(.rxValidatePast(.m), "top level")
    .ev <- et(seq(0, 10, by = 1))
    .ev$FLAG <- 1
    expect_error(suppressWarnings(rxSolve(.m, c(kg = 0.4, tau1 = 5), .ev)), "top level")
  })

  test_that("a delay duration alias assigned inside if/else is still validated (#1151)", {
    # tau resolves through a branch assignment; the sensitivity-parameter check
    # must still see the dependence
    .m <- rxode2({
      if (FLAG == 1) {
        tau1 <- exp(ltau)
      } else {
        tau1 <- 1
      }
      d/dt(A1) <- 1 - kg * A1
      d/dt(A2) <- delay(A1, tau1)
    })
    expect_error(.rxDelayValidateTau(.m, "ltau"), "not yet supported")
    expect_true(.rxDelayValidateTau(.m, "kg"))
  })
})
