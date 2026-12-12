rxTest({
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
