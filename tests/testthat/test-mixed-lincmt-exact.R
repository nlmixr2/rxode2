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
  # v reassigned below the read: linCmt() cannot be given its final v there
  expect_error(
    rxode2({
      v <- v0
      d/dt(eff) <- ke0 * (central / v - eff)
      v <- v * w
      cp <- linCmt(ka, cl, v)
    }),
    "above the linCmt\\(\\) line"
  )
})
