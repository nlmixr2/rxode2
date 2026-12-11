rxTest({
  # linCmtSens = "linCmtB" solves the same mixed model as linCmtA: the ODE reads
  # the linCmt() amounts, and the linCmt() sensitivities, at the time of each
  # right-hand-side call.
  .p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)

  test_that("a linCmtB() mixed model reads the amounts at t, as linCmtA() does", {
    mA <- rxode2({
      cp <- linCmt(ka, cl, v)
      d/dt(eff) <- ke0 * (central / v - eff)
    })
    mB <- rxode2(
      {
        cp <- linCmt(ka, cl, v)
        d/dt(eff) <- ke0 * (central / v - eff)
      },
      linCmtSens = "linCmtB"
    )
    for (obs in list(seq(0.25, 24, by = 0.25), seq(1, 24, by = 4), 24)) {
      for (meth in c("liblsoda", "dop853")) {
        a <- rxSolve(mA, .p, et(amt = 100) |> et(obs), method = meth, atol = 1e-12, rtol = 1e-12)
        b <- rxSolve(mB, .p, et(amt = 100) |> et(obs), method = meth, atol = 1e-12, rtol = 1e-12)
        expect_equal(b$eff, a$eff, tolerance = 1e-8, info = paste(length(obs), meth))
      }
    }
  })

  test_that("a linCmtB() mixed model starts a steady state on the same periodic solution, linCmt() above or below", {
    mods <- list(
      below = function(sens) {
        rxode2(
          {
            cp <- linCmt(ka, cl, v)
            d/dt(eff) <- ke0 * (central / v - eff)
          },
          linCmtSens = sens
        )
      },
      above = function(sens) {
        rxode2(
          {
            d/dt(eff) <- ke0 * (central / v - eff)
            cp <- linCmt(ka, cl, v)
          },
          linCmtSens = sens
        )
      }
    )
    obs <- c(1, 6, 12, 13, 30)
    for (form in names(mods)) {
      mA <- mods[[form]]("linCmtA")
      mB <- mods[[form]]("linCmtB")
      for (rate in c(0, 25)) {
        .a <- list(amt = 100, ii = 12, ss = 1, addl = 1)
        if (rate > 0) {
          .a$rate <- rate
        }
        ev <- do.call(et, .a) |> et(obs)
        a <- rxSolve(mA, .p, ev, atol = 1e-12, rtol = 1e-12)
        b <- rxSolve(mB, .p, ev, atol = 1e-12, rtol = 1e-12)
        expect_equal(b$eff, a$eff, tolerance = 1e-8, info = paste(form, rate))
      }
    }
  })

  test_that("an ODE reading a linCmtB() sensitivity reads it at t", {
    # int_0^24 d(central)/d(cl) dt by a finite difference of the ODE model
    ode <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      d/dt(auc) <- central
    })
    .auc <- function(cl) {
      p <- .p
      p["cl"] <- cl
      s <- rxSolve(ode, p, et(amt = 100, cmt = "depot") |> et(24), atol = 1e-12, rtol = 1e-12)
      s$auc[nrow(s)]
    }
    h <- 1e-5
    ref <- (.auc(1 + h) - .auc(1 - h)) / (2 * h)
    mB <- rxode2(
      {
        cp <- linCmt(ka, cl, v)
        d/dt(s1) <- rx__sens_central_BY_p1
      },
      linCmtSens = "linCmtB"
    )
    for (obs in list(seq(0.25, 24, by = 0.25), seq(4, 24, by = 4), 24)) {
      b <- rxSolve(mB, .p, et(amt = 100) |> et(obs), atol = 1e-12, rtol = 1e-12)
      expect_equal(b$s1[nrow(b)], ref, tolerance = 1e-6, info = length(obs))
    }
  })

  test_that("a pure linCmtB() model gets no amount refresh", {
    m <- rxode2(
      {
        cp <- linCmt(ka, cl, v)
      },
      linCmtSens = "linCmtB"
    )
    expect_false(any(grepl("linCmtSave[", capture.output(summary(rxC(m))), fixed = TRUE)))
  })
})
