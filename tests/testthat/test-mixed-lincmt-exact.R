rxTest({
  test_that("a mixed linCmt() + ODE model reads the linCmt amount at the current time", {
    # d/dt(eff) uses the linCmt() central amount; the same model written as
    # three ODEs is the truth.  The amount must be the one at the time of each
    # right-hand-side call, so the answer cannot depend on the observation grid.
    ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    mix <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
    .dose <- function(scen, cmt) {
      .l <- function(...) {
        .a <- list(...)
        if (!is.null(cmt)) {
          .a$cmt <- cmt
        }
        do.call(et, .a)
      }
      switch(
        scen,
        bolus = .l(amt = 100, time = 0),
        infusion = .l(amt = 100, rate = 25, time = 0),
        twodose = .l(amt = 100, time = 0) |>
          et(amt = 60, time = 2, cmt = if (is.null(cmt)) "depot" else cmt)
      )
    }
    for (scen in c("bolus", "infusion", "twodose")) {
      for (obs in list(seq(0.25, 24, by = 0.25), seq(1, 24, by = 4), 24)) {
        ref <- rxSolve(ode, p, .dose(scen, "depot") |> et(obs), atol = 1e-12, rtol = 1e-12)
        for (meth in c("liblsoda", "lsoda", "dop853", "ros4")) {
          got <- rxSolve(mix, p, .dose(scen, NULL) |> et(obs), method = meth, atol = 1e-12, rtol = 1e-12)
          expect_equal(got$eff, ref$eff, tolerance = 1e-7, info = paste(scen, length(obs), meth))
        }
      }
    }
  })

  test_that("a mixed linCmt() + ODE model starts a steady state on the ODE periodic solution", {
    ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    mix <- rxode2({
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
    obs <- c(1, 6, 12, 13, 30)
    for (ii in c(12, 24)) {
      for (rate in c(0, 25)) {
        .d <- function(cmt) {
          .a <- list(amt = 100, time = 0, ii = ii, ss = 1, addl = 1)
          if (rate > 0) {
            .a$rate <- rate
          }
          if (!is.null(cmt)) {
            .a$cmt <- cmt
          }
          do.call(et, .a) |> et(obs)
        }
        ref <- rxSolve(ode, p, .d("depot"), atol = 1e-12, rtol = 1e-12)
        for (meth in c("liblsoda", "dop853")) {
          got <- rxSolve(mix, p, .d(NULL), method = meth, atol = 1e-12, rtol = 1e-12)
          expect_equal(got$eff, ref$eff, tolerance = 1e-6, info = paste(ii, rate, meth))
        }
      }
    }
  })

  test_that("a linCmt() amount used above the linCmt() line is the amount at t too", {
    ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    mix <- rxode2({
    d/dt(eff) <- ke0 * (central / v - eff)
    cp <- linCmt(ka, cl, v)
  })
    p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
    obs <- seq(1, 24, by = 4)
    ref <- rxSolve(ode, p, et(amt = 100, time = 0, cmt = "depot") |> et(obs), atol = 1e-12, rtol = 1e-12)
    got <- rxSolve(mix, p, et(amt = 100, time = 0) |> et(obs), atol = 1e-12, rtol = 1e-12)
    expect_equal(got$eff, ref$eff, tolerance = 1e-7)
  })

  test_that("the hoisted linCmt() runs outside cached subject-level lines and with the final arguments", {
    ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- ke0 * (central / v - eff)
  })
    p0 <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
    obs <- seq(1, 24, by = 4)
    ref <- rxSolve(ode, p0, et(amt = 100, time = 0, cmt = "depot") |> et(obs), atol = 1e-12, rtol = 1e-12)
    p <- c(ka = 0.5, cl = 1, v0 = 5, ke0 = 0.3, w = 2)
    .solve <- function(m) {
      rxSolve(m, p, et(amt = 100, time = 0) |> et(obs), atol = 1e-12, rtol = 1e-12)
    }
    # v comes from subject-level lines; the hoist sits between two of them
    mix <- rxode2({
    vv <- v0
    v <- vv * w
    kk <- ke0 * 1
    d/dt(eff) <- kk * (central / v - eff)
    cp <- linCmt(ka, cl, v)
  })
    expect_equal(.solve(mix)$eff, ref$eff, tolerance = 1e-7)
    # v assigned in an if/else above the read
    mix <- rxode2({
    if (w > 1) {
      v <- v0 * w
    } else {
      v <- v0
    }
    d/dt(eff) <- ke0 * (central / v - eff)
    cp <- linCmt(ka, cl, v)
  })
    expect_equal(.solve(mix)$eff, ref$eff, tolerance = 1e-7)
    # v reassigned below the read: linCmt() cannot be given its final v there,
    # so that read keeps the interval-start amount, with a warning
    expect_warning(
      rxode2({
      v <- v0
      d/dt(eff) <- ke0 * (central / v - eff)
      v <- v * w
      cp <- linCmt(ka, cl, v)
    }),
      "above the linCmt\\(\\) line"
    )
    # an output-only line reading an amount is not part of dydt either
    expect_warning(
      rxode2({
        v <- v0
        x <- central / v
        v <- v * w
        cp <- linCmt(ka, cl, v)
        d/dt(eff) <- ke0 * (cp - eff)
      }),
      NA
    )
    # an f() line reading an amount above linCmt() is not part of dydt
    expect_warning(
      rxode2({
      f(eff) <- 1 / (1 + central)
      v <- v0 * w
      d/dt(eff) <- ke0 * (central / v - eff)
      cp <- linCmt(ka, cl, v)
    }),
      NA
    )
  })

  test_that("an IV and a two-compartment mixed linCmt() model read the amounts at t", {
    obs <- seq(1, 24, by = 4)
    .cmp <- function(ode, mix, p, cmt) {
      ref <- rxSolve(ode, p, et(amt = 100, time = 0, cmt = cmt) |> et(obs), atol = 1e-12, rtol = 1e-12)
      got <- rxSolve(mix, p, et(amt = 100, time = 0) |> et(obs), atol = 1e-12, rtol = 1e-12)
      expect_equal(got$eff, ref$eff, tolerance = 1e-7)
    }
    # IV: central is linCmtSave[0]
    .cmp(
      rxode2({
      d/dt(central) <- -cl / v * central
      d/dt(eff) <- ke0 * (central / v - eff)
    }),
      rxode2({
      cp <- linCmt(cl, v)
      d/dt(eff) <- ke0 * (central / v - eff)
    }),
      c(cl = 1, v = 10, ke0 = 0.3),
      "central"
    )
    # two compartments, oral: the effect reads peripheral1 (linCmtSave[2])
    .cmp(
      rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - (cl + q) / v * central + q / vp * peripheral1
      d/dt(peripheral1) <- q / v * central - q / vp * peripheral1
      d/dt(eff) <- ke0 * (peripheral1 / vp - eff)
    }),
      rxode2({
      cp <- linCmt(ka, cl, v, q, vp)
      d/dt(eff) <- ke0 * (peripheral1 / vp - eff)
    }),
      c(ka = 0.5, cl = 1, v = 10, q = 2, vp = 20, ke0 = 0.3),
      "depot"
    )
  })

  test_that("an ODE state named like a compartment linCmt() lacks is the user's own", {
    # one-compartment IV linCmt(): peripheral1 is an ordinary ODE state
    mix <- rxode2({
    cp <- linCmt(cl, v)
    d/dt(peripheral1) <- k12 * cp * v - k21 * peripheral1
    d/dt(eff) <- ke0 * (peripheral1 - eff)
  })
    ode <- rxode2({
    d/dt(central) <- -cl / v * central
    cp <- central / v
    d/dt(peripheral1) <- k12 * cp * v - k21 * peripheral1
    d/dt(eff) <- ke0 * (peripheral1 - eff)
  })
    p <- c(cl = 1, v = 10, k12 = 0.1, k21 = 0.2, ke0 = 0.3)
    obs <- seq(1, 24, by = 4)
    ref <- rxSolve(ode, p, et(amt = 100, time = 0, cmt = "central") |> et(obs), atol = 1e-12, rtol = 1e-12)
    got <- rxSolve(mix, p, et(amt = 100, time = 0) |> et(obs), atol = 1e-12, rtol = 1e-12)
    expect_equal(got$peripheral1, ref$peripheral1, tolerance = 1e-7)
    expect_equal(got$eff, ref$eff, tolerance = 1e-7)
  })

  test_that("the hoisted linCmt() keeps its left-hand side; linCmt() in d/dt() and an amount read on the linCmt() line are at t", {
    ode <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      d/dt(eff) <- ke0 * (central / v - eff)
    })
    p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3, k2 = 0.2)
    obs <- seq(1, 24, by = 4)
    ref <- rxSolve(ode, p, et(amt = 100, time = 0, cmt = "depot") |> et(obs), atol = 1e-12, rtol = 1e-12)
    .solve <- function(m) {
      rxSolve(m, p, et(amt = 100, time = 0) |> et(obs), atol = 1e-12, rtol = 1e-12)
    }
    # c2 is 0 where d/dt(eff) reads it, though linCmt() is hoisted above
    mix <- rxode2({
      c2 <- 0
      d/dt(eff) <- ke0 * (central / v - eff) + c2
      c2 <- linCmt(ka, cl, v)
    })
    expect_equal(.solve(mix)$eff, ref$eff, tolerance = 1e-7)
    # linCmt() called inside a d/dt(); another d/dt() reads central
    mix <- rxode2({
      d/dt(e2) <- k2 * (linCmt(ka, cl, v) - e2)
      d/dt(eff) <- ke0 * (central / v - eff)
    })
    expect_equal(.solve(mix)$eff, ref$eff, tolerance = 1e-7)
    # the linCmt() statement reads the amount it computes: dc stays 0
    mix <- rxode2({
      dc <- linCmt(ka, cl, v) - central / v
      d/dt(eff) <- ke0 * dc
    })
    expect_equal(.solve(mix)$eff, rep(0, length(obs)), tolerance = 1e-9)
  })
})
