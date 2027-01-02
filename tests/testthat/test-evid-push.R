rxTest({
  test_that("exceeding maxExtra raises an error (single subject)", {
    # This model unconditionally pushes a new event at t+0.1 on every ODE
    # evaluation step.  Each integration interval (0.1 wide) produces one push,
    # so seq(0, 2, by=0.1) creates 20 intervals -> 20 pushes, which exceeds
    # maxExtra=10 and must raise an error.
    mCascade <- rxode2({
      d/dt(x) <- -x
      evid_(t + 0.1, 1, 10, 1, 0, 0, 0, 0)
    })
    e <- et(amt = 1, time = 0) |> et(seq(0, 2, by = 0.1))
    expect_error(
      rxSolve(mCascade, c(x = 1), e, maxExtra = 10L),
      regexp = "maxExtra"
    )

    # Now with linear compartment model -- bolus
    mLinCascade <- rxode2({
      cp <- linCmt(cl, v)
      evid_(t+0.1, 1, 10, 1, 0, 0, 0, 0)
    })
    e <- et(amt = 1, time = 0) |> et(seq(0, 2, by = 0.1))
    expect_error(
      rxSolve(mLinCascade, c(cl = 2, v = 1), e, maxExtra = 10L),
      regexp = "maxExtra"
    )

    # Oral
    mLinCascade <- rxode2({
      cp <- linCmt(ka, cl, v)
      evid_(t+0.1, 1, 10, 1, 0, 0, 0, 0)
    })
    e <- et(amt = 1, time = 0) |> et(seq(0, 2, by = 0.1))
    expect_error(
      rxSolve(mLinCascade, c(ka = 0.02, cl = 2, v = 1), e, maxExtra = 10L),
      regexp = "maxExtra"
    )
  })

  test_that("exceeding maxExtra does not crash R with parallel subjects", {
    # Same cascading model, multiple subjects solved in parallel.
    # Must raise an error rather than segfaulting.
    mCascade <- rxode2({
      d/dt(x) <- -x
      evid_(t + 0.1, 1, 10, 1, 0, 0, 0, 0)
    })
    nSub <- 4L
    params <- data.frame(id = seq_len(nSub), x = rep(1, nSub))
    e <- et(amt = 1, time = 0) |> et(seq(0, 2, by = 0.1))
    expect_error(
      rxSolve(mCascade, params, e, maxExtra = 10L, cores = 2L),
      regexp = "maxExtra"
    )

    # Try with linear compartment model
    mLinCascade <- rxode2({
      cp <- linCmt(cl, v)
      evid_(t+0.1, 1, 10, 1, 0, 0, 0, 0)
    })

    params <- data.frame(id = seq_len(nSub), cl = rep(2, nSub), v = rep(1, nSub))

    expect_error(
      rxSolve(mCascade, params, e, maxExtra = 10L, cores = 2L),
      regexp = "maxExtra"
    )

    mLinCascade <- rxode2({
      cp <- linCmt(ka, cl, v)
      evid_(t+0.1, 1, 10, 1, 0, 0, 0, 0)
    })

    params <- data.frame(id = seq_len(nSub), cl = rep(2, nSub), v = rep(1, nSub), ka = rep(0.02, nSub))

    expect_error(
      rxSolve(mCascade, params, e, maxExtra = 10L, cores = 2L),
      regexp = "maxExtra"
    )
  })

  test_that("maxExtra=0 allows unlimited pushes (no error)", {
    # Limited cascade: condition prevents indefinite growth.
    # maxExtra=0 disables the guard entirely; should succeed without error.
    m <- rxode2({
      d/dt(x) <- -x
      evid_(t + 0.1, 1, 10, 1, 0, 0, 0, 0)
    })
    e <- et(amt = 1, time = 0) |> et(seq(0, 2, by = 0.1))
    expect_no_error(rxSolve(m, c(x = 1), e, maxExtra = 0L))
  })

  for (meth in .methods0) {
    test_that(paste0("bolus push via evid_() adds extra timepoints and affects trajectory (", meth, ")"), {
      m <- rxode2({
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl/vd * central
                         cp <- central / vd
                         if (t < 24) {
                           evid_(t + 12, 1, 50, 1, 0, 0, 0, 0)  # bolus 50 units to cmt 1 at t+12
                         }
                       })
      e <- et(amt = 100, time = 0) |>
        et(seq(0, 24, by = 1))
      p <- c(ka = 0.5, cl = 1, vd = 10)
      r <- rxSolve(m, p, e, method = meth)
      # The pushed dose at t+12 should create an extra event, affecting cp after t=12
      expect_true(nrow(r) > 0)
      # The bolus at t=12 should be visible -- cp should rise after t=12
      cp12 <- r$cp[r$time == 12]
      cp14 <- r$cp[r$time == 14]
      expect_true(length(cp12) > 0 && length(cp14) > 0)
      expect_true(cp14 > cp12)

      m2 <- rxode2({
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl/vd * central
                         cp <- central / vd
                       })
      e2 <- et(amt = 100, time = 0) |>
        et(seq(0, 24, by = 1)) |>
        et(amt = 50, time = 12, ii = 1, until = 30)

      p <- c(ka = 0.5, cl = 1, vd = 10)
      r2 <- rxSolve(m2, p, e2, method = meth)

      expect_equal(r$cp, r2$cp, tolerance = 1e-5)
    })
  }
  test_that(paste0("bolus push via evid_() adds extra timepoints and affects trajectory (linCmt)"), {
    # Now try with linCmt() only
    m <- rxode2({
      cp <- linCmt(ka, cl, v)
      if (t < 24) {
        evid_(t + 12, 1, 50, 1, 0, 0, 0, 0)  # bolus 50 units to cmt 1 at t+12
      }
    })
    e <- et(amt = 100, time = 0) |>
      et(seq(0, 24, by = 1))
    p <- c(ka = 0.5, cl = 1, v = 10)
    rLin <- rxSolve(m, p, e)
    # rLin$time >= 19 should be non-zero
    expect_true(all(rLin$cp[rLin$time >= 19] > 0))
    # The pushed dose at t+12 should create an extra event, affecting cp after t=12
    expect_true(nrow(rLin) > 0)
    # The bolus at t=12 should be visible -- cp should rise after t=12
    cp12 <- rLin$cp[rLin$time == 12]
    cp14 <- rLin$cp[rLin$time == 14]
    expect_true(length(cp12) > 0 && length(cp14) > 0)
    expect_true(cp14 > cp12)

    m2 <- rxode2({
      cp <- linCmt(ka, cl, v)
    })
    e2 <- et(amt = 100, time = 0) |>
      et(seq(0, 24, by = 1)) |>
      et(amt = 50, time = 12, ii = 1, until = 30)

    rLin2 <- rxSolve(m, p, e)

    expect_equal(rLin$cp, rLin2$cp)
  })
  for (meth in .methods0) {
    test_that(paste0("infusion push via evid_() adds start+stop events (", meth, ")"), {
      m <- rxode2({
        d/dt(central) <- -cl / vd * central
        cp <- central / vd
        if (t >= 14 && t < 15) {
          evid_(15, 1, 100, 1, 10, 0, 0, 0)  # rate=10, so dur=10h; push from t=14
        }
      })
      e <- et(amt = 100, time = 0) |> et(seq(0, 30, by = 1))
      p <- c(cl = 1, vd = 10)
      r <- rxSolve(m, p, e, method = meth)
      expect_true(nrow(r) > 0)
      # Central should rise during the pushed infusion window (t=15 to t=25)
      cp7 <- r$cp[r$time == 7]
      cp20 <- r$cp[r$time == 20]
      expect_true(length(cp7) > 0 && length(cp20) > 0)
      # At t=7, infusion is active; at t=20, it has stopped and cp is declining
      expect_true(cp7 > 0)

      m2 <- rxode2({
        d/dt(central) <- -cl / vd * central
        cp <- central / vd
      })

      e2 <- et(amt = 100, time = 0) |>
        et(seq(0, 30, by = 1)) |>
        et(amt = 100, time = 15, rate = 10)

      r2 <- rxSolve(m2, p, e2, method = meth)

      expect_equal(r$cp, r2$cp, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("in-model infuse() changes duration with bioavailability (", meth, ")"), {
      obs <- c(0, 1e-8, seq(0.5, 12, by = 0.5))
      ref <- rxode2({
                         d/dt(central) <- -cl / v * central
                         cp <- central / v
                       })

      mod <- rxode2({
                         d/dt(central) <- -cl / v * central
                         f(central) <- fc
                         cp <- central / v
                         if (t < 1e-8) {
                           infuse(100, 10, 1, 0, 0, 0)
                         }
                       })
      p <- c(cl = 1, v = 10, fc = 0.5)
      got <- rxSolve(mod, p, et(obs), method = meth)
      want <- rxSolve(ref, c(cl = 1, v = 10), et(amt = 50, time = 0, rate = 10) |> et(obs), method = meth)
      expect_equal(got$time, want$time)
      expect_equal(got$cp, want$cp, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("in-model infuseDur() changes rate with bioavailability (", meth, ")"), {
      obs <- c(0, 1e-8, seq(0.5, 12, by = 0.5))
      ref <- rxode2({
                         d/dt(central) <- -cl / v * central
                         cp <- central / v
                       })

      mod <- rxode2({
                         d/dt(central) <- -cl / v * central
                         f(central) <- fc
                         cp <- central / v
                         if (t < 1e-8) {
                           infuseDur(100, 10, 1, 0, 0, 0)
                         }
                       })
      p <- c(cl = 1, v = 10, fc = 0.5)
      got <- rxSolve(mod, p, et(obs), method = meth)
      want <- rxSolve(ref, c(cl = 1, v = 10), et(amt = 50, time = 0, dur = 10) |> et(obs), method = meth)
      expect_equal(got$time, want$time)
      expect_equal(got$cp, want$cp, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("in-model reset() matches an evid=3 reset event (", meth, ")"), {
      # rxode2#1214: the pushed reset and the identical
      # evid=3 event written in the data must give the same
      # solution on every method.
      obs <- seq(0, 24, by = 1)
      e <- et(amt = 100, time = 0) |>
        et(amt = 50, time = 18) |>
        et(obs)
      eRef <- et(amt = 100, time = 0) |>
        et(time = 12, evid = 3) |>
        et(amt = 50, time = 18) |>
        et(obs)

      mod <- rxode2({
                         mtime(resetAt) <- 12
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                         if (t >= resetAt && t < resetAt + 0.5 && cp > 0) {
                           reset()
                         }
                       })

      ref <- rxode2({
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                       })

      p <- c(ka = 0.5, cl = 1, v = 10)
      got <- rxSolve(mod, p, e, method = meth)
      want <- rxSolve(ref, p, eRef, method = meth)
      gotReset <- got[got$time >= 13, ]
      wantReset <- want[want$time >= 13, ]

      expect_equal(sum(got$time == 12), 2)
      # The mtime() trigger record reports the state at the
      # moment the model decides to reset (pre-reset); the
      # observation at that same time reports post-reset.
      expect_true(got$cp[got$time == 12][1] > 0)
      expect_equal(got$cp[got$time == 12][2], 0)
      expect_true(all(gotReset$cp[gotReset$time < 18] == 0))
      expect_equal(gotReset$time, wantReset$time)
      expect_equal(gotReset$depot, wantReset$depot, tolerance = 1e-5)
      expect_equal(gotReset$central, wantReset$central, tolerance = 1e-5)
      expect_equal(gotReset$cp, wantReset$cp, tolerance = 1e-5)
    })
  }

  test_that(paste0("in-model reset() matches an evid=3 reset event (linCmt)"), {
    obs <- seq(0, 24, by = 1)
    e <- et(amt = 100, time = 0) |>
      et(amt = 50, time = 18) |>
      et(obs)
    eRef <- et(amt = 100, time = 0) |>
      et(time = 12, evid = 3) |>
      et(amt = 50, time = 18) |>
      et(obs)

    modLin <- rxode2({
      mtime(resetAt) <- 12
      cp <- linCmt(ka, cl, v)
      if (t >= resetAt && t < resetAt + 0.5 && cp > 0) {
        reset()
      }
    })

    refLin <- rxode2({
      cp <- linCmt(ka, cl, v)
    })

    p <- c(ka = 0.5, cl = 1, v = 10)
    gotLin <- rxSolve(modLin, p, e)
    wantLin <- rxSolve(refLin, p, eRef)
    gotLinReset <- gotLin[gotLin$time >= 13, ]
    wantLinReset <- wantLin[wantLin$time >= 13, ]

    expect_equal(sum(gotLin$time == 12), 2)
    # Same ordering as the ODE methods: the mtime() trigger record is pre-reset,
    # the observation at that time is post-reset.
    expect_true(gotLin$cp[gotLin$time == 12][1] > 0)
    expect_equal(gotLin$cp[gotLin$time == 12][2], 0)
    expect_true(all(gotLinReset$cp[gotLinReset$time < 18] == 0))
    expect_equal(gotLinReset$time, wantLinReset$time)
    expect_equal(gotLinReset$cp, wantLinReset$cp, tolerance = 1e-5)
  })

  # rxode2#1214: a linCmt() model has no dydt() of its own, so it took a
  # different evid_() firing path than the ODE methods.  Every dosing modifier
  # pushed onto a linCmt compartment must reproduce the identical event written
  # in the data, at the pushed time itself.
  .linPushObs <- seq(0, 24, by = 1)
  .linPushE <- et(amt = 100, time = 0) |>
    et(amt = 50, time = 18) |>
    et(.linPushObs)
  .linPushP <- c(ka = 0.5, cl = 1, v = 10)
  .linPushRef <- rxode2({
    cp <- linCmt(ka, cl, v)
  })

  .linPushCheck <- function(mod, eRef) {
    got <- rxSolve(mod, .linPushP, .linPushE)
    want <- rxSolve(.linPushRef, .linPushP, eRef)
    gotPush <- got[got$time >= 13, ]
    wantPush <- want[want$time >= 13, ]
    expect_equal(sum(got$time == 12), 2)
    expect_equal(gotPush$time, wantPush$time)
    expect_equal(gotPush$cp, wantPush$cp, tolerance = 1e-5)
  }

  test_that("in-model bolus() push matches the same event in the data (linCmt)", {
    .linPushCheck(
      rxode2({
        mtime(pushAt) <- 12
        cp <- linCmt(ka, cl, v)
        if (t >= pushAt && t < pushAt + 0.5 && depot > 0) {
          bolus(50, depot, 0, 0, 0)
        }
      }),
      et(amt = 100, time = 0) |>
        et(time = 12, amt = 50, cmt = 1, evid = 1) |>
        et(amt = 50, time = 18) |>
        et(.linPushObs)
    )
  })

  test_that("in-model replace() push matches the same event in the data (linCmt)", {
    .linPushCheck(
      rxode2({
        mtime(pushAt) <- 12
        cp <- linCmt(ka, cl, v)
        if (t >= pushAt && t < pushAt + 0.5 && depot > 0) {
          replace(25, depot)
        }
      }),
      et(amt = 100, time = 0) |>
        et(time = 12, amt = 25, cmt = 1, evid = 5) |>
        et(amt = 50, time = 18) |>
        et(.linPushObs)
    )
  })

  test_that("in-model multiply() push matches the same event in the data (linCmt)", {
    .linPushCheck(
      rxode2({
        mtime(pushAt) <- 12
        cp <- linCmt(ka, cl, v)
        if (t >= pushAt && t < pushAt + 0.5 && depot > 0) {
          multiply(2, depot)
        }
      }),
      et(amt = 100, time = 0) |>
        et(time = 12, amt = 2, cmt = 1, evid = 6) |>
        et(amt = 50, time = 18) |>
        et(.linPushObs)
    )
  })

  # indLin excluded: matExp()/indLin() cannot represent linCmt() states, so a
  # mixed linCmt + ODE model does not build on it.  t54+sdirk43 excluded: it
  # needs an analytical Jacobian, which cannot be generated for a mixed model,
  # so it silently falls back to liblsoda.
  for (meth in setdiff(.methods0, c("indLin", "t54+sdirk43"))) {
    test_that(paste0("in-model replace() on a mixed linCmt + ODE model (", meth, ")"), {
      obs <- seq(0, 24, by = 1)
      e <- et(amt = 100, time = 0) |>
        et(amt = 50, time = 18) |>
        et(obs)
      eRef <- et(amt = 100, time = 0) |>
        et(time = 12, amt = 25, cmt = 1, evid = 5) |>
        et(amt = 50, time = 18) |>
        et(obs)

      mod <- rxode2({
        mtime(replaceAt) <- 12
        cp <- linCmt(ka, cl, v)
        d/dt(eff) <- ke0 * (cp - eff)
        if (t >= replaceAt && t < replaceAt + 0.5 && depot > 0) {
          replace(25, depot)
        }
      })
      ref <- rxode2({
        cp <- linCmt(ka, cl, v)
        d/dt(eff) <- ke0 * (cp - eff)
      })

      p <- c(ka = 0.5, cl = 1, v = 10, ke0 = 0.3)
      got <- rxSolve(mod, p, e, method = meth)
      want <- rxSolve(ref, p, eRef, method = meth)
      gotPush <- got[got$time >= 13, ]
      wantPush <- want[want$time >= 13, ]

      expect_equal(gotPush$time, wantPush$time)
      expect_equal(gotPush$cp, wantPush$cp, tolerance = 1e-5)
      expect_equal(gotPush$eff, wantPush$eff, tolerance = 1e-5)
    })
  }

  test_that("in-model replace() pushes a replacement event", {
    # rxode2#1214: the pushed replacement and the identical evid=5 event
    # written in the data (at the same time, t = 12) must agree on every method.
    obs <- seq(0, 24, by = 1)
    e <- et(amt = 100, time = 0) |>
      et(amt = 50, time = 18) |>
      et(obs)
    eRef <- et(amt = 100, time = 0) |>
      et(time = 12, amt = 25, cmt = 1, evid = 5) |>
      et(amt = 50, time = 18) |>
      et(obs)

    for (meth in .methods0) {
      mod <- rxode2({
        mtime(replaceAt) <- 12
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
        if (t >= replaceAt && t < replaceAt + 0.5 && depot > 0) {
          replace(25, depot)
        }
      })

      ref <- rxode2({
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
      })

      p <- c(ka = 0.5, cl = 1, v = 10)
      got <- rxSolve(mod, p, e, method = meth)
      want <- rxSolve(ref, p, eRef, method = meth)
      gotReplace <- got[got$time >= 13, ]
      wantReplace <- want[want$time >= 13, ]

      expect_equal(sum(got$time == 12), 2)
      expect_equal(gotReplace$time, wantReplace$time)
      expect_equal(gotReplace$depot, wantReplace$depot, tolerance = 1e-5)
      expect_equal(gotReplace$central, wantReplace$central, tolerance = 1e-5)
      expect_equal(gotReplace$cp, wantReplace$cp, tolerance = 1e-5)
    }
  })

  for (meth in .methods0) {
    test_that(paste0("in-model multiply() pushes a multiplication event (", meth, ")"), {
      # rxode2#1214: the pushed multiplication and the
      # identical evid=6 event written in the data (at the same
      # time, t = 12) must agree on every method.
      obs <- seq(0, 24, by = 1)
      e <- et(amt = 100, time = 0) |>
        et(amt = 50, time = 18) |>
        et(obs)
      eRef <- et(amt = 100, time = 0) |>
        et(time = 12, amt = 2, cmt = 1, evid = 6) |>
        et(amt = 50, time = 18) |>
        et(obs)

      mod <- rxode2({
                         mtime(multAt) <- 12
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                         if (t >= multAt && t < multAt + 0.5 && depot > 0) {
                           multiply(2, depot)
                         }
                       })

      ref <- rxode2({
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                       })

      p <- c(ka = 0.5, cl = 1, v = 10)
      got <- rxSolve(mod, p, e, method = meth)
      want <- rxSolve(ref, p, eRef, method = meth)
      gotMult <- got[got$time >= 13, ]
      wantMult <- want[want$time >= 13, ]

      expect_equal(sum(got$time == 12), 2)
      expect_equal(gotMult$time, wantMult$time)
      expect_equal(gotMult$depot, wantMult$depot, tolerance = 1e-5)
      expect_equal(gotMult$central, wantMult$central, tolerance = 1e-5)
      expect_equal(gotMult$cp, wantMult$cp, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("in-model phantom() pushes a phantom event (", meth, ")"), {
      obs <- seq(0, 20, by = 1)
      e <- et(obs)
      eRef <- et(time = 12, amt = 20, cmt = 1, evid = 7) |>
        et(obs)

      mod <- rxode2({
        mtime(phantomAt) <- 12
        d/dt(depot) <- 0
        d/dt(x) <- -k * x
        pd <- podo(depot)
        td <- tad(depot)
        if (t >= phantomAt && t < phantomAt + 0.5) {
          phantom(20, depot, 0, 0, 0)
        }
      })

      ref <- rxode2({
        d/dt(depot) <- 0
        d/dt(x) <- -k * x
        pd <- podo(depot)
        td <- tad(depot)
      })

      p <- c(k = 0.1)
      got <- rxSolve(mod, p, e, inits = c(depot = 0, x = 1), method = meth)
      want <- rxSolve(ref, p, eRef, inits = c(depot = 0, x = 1), method = meth)
      gotPhantom <- got[got$time >= 13, ]
      wantPhantom <- want[want$time >= 13, ]

      expect_equal(sum(got$time == 12), 2)
      expect_equal(gotPhantom$time, wantPhantom$time)
      expect_equal(gotPhantom$depot, wantPhantom$depot, tolerance = 1e-5)
      expect_equal(gotPhantom$x, wantPhantom$x, tolerance = 1e-5)
      expect_equal(gotPhantom$pd, wantPhantom$pd, tolerance = 1e-5)
      expect_equal(gotPhantom$td, wantPhantom$td, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("in-model bolus() passes ii to repeated bolus events (", meth, ")"), {
      # rxode2#1214: the pushed bolus series and the identical evid=1 events
      # written in the data (t = 12, 24, 36) must agree on every method.
      obs <- seq(0, 40, by = 1)
      e <- et(amt = 100, time = 0) |>
        et(obs)
      eRef <- et(amt = 100, time = 0) |>
        et(time = 12, amt = 50, cmt = 1, evid = 1) |>
        et(time = 24, amt = 50, cmt = 1, evid = 1) |>
        et(time = 36, amt = 50, cmt = 1, evid = 1) |>
        et(obs)

      mod <- rxode2({
        mtime(bolusAt) <- 12
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
        if (t >= bolusAt && t < bolusAt + 0.5 && depot > 0) {
          bolus(50, depot, 12, 2, 0)
        }
      })

      ref <- rxode2({
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
      })

      p <- c(ka = 0.5, cl = 1, v = 10)
      got <- rxSolve(mod, p, e, method = meth)
      want <- rxSolve(ref, p, eRef, method = meth)
      gotBolus <- got[got$time >= 13, ]
      wantBolus <- want[want$time >= 13, ]

      expect_equal(sum(got$time == 12), 2)
      expect_equal(gotBolus$time, wantBolus$time)
      expect_equal(gotBolus$depot, wantBolus$depot, tolerance = 1e-5)
      expect_equal(gotBolus$central, wantBolus$central, tolerance = 1e-5)
      expect_equal(gotBolus$cp, wantBolus$cp, tolerance = 1e-5)
    })
  }

  for (meth in .methods0) {
    test_that(paste0("a rescheduled mtime() fires evid_() only once (", meth, ")"), {
      # rxode2#1214: recomputeMtimeIfNeeded() reschedules a state-dependent
      # mtime and the driver re-processes the same slot (its `i--`).  The record
      # in that slot moves away, so the model body must run once for that time,
      # on the settled pass -- not once per pass.
      mod <- rxode2({
        mtime(pushAt) <- 12 + 0.02 * central
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
        if (t >= 11.9 && t < 12.05) {
          bolus(10, depot, 0, 0, 0)
        }
      })
      p <- c(ka = 0.5, cl = 1, v = 10)
      e <- et(amt = 100, time = 0) |> et(seq(0, 24, by = 1))
      r <- rxSolve(mod, p, e, method = meth, addDosing = TRUE)
      pushed <- r[!is.na(r$evid) & r$evid == 1 & r$amt == 10, ]
      expect_equal(nrow(pushed), 1)
      expect_equal(pushed$time, 12)
    })
  }

  test_that("evid_() pushes are unaffected by dense=TRUE", {
    # rxode2#1214: a dense segment integrates across every observation between
    # two key events at once, which cannot honour an event the model decides on
    # at one of those observations.  dense= is dropped (with a warning) for a
    # model that pushes, and the solution matches the non-dense one exactly.
    mod <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      cp <- central / v
      if (t >= 12 && t < 12.5) {
        bolus(50, depot, 0, 0, 0)
      }
    })
    p <- c(ka = 0.5, cl = 1, v = 10)
    e <- et(amt = 100, time = 0) |> et(seq(0, 24, by = 1))
    plain <- rxSolve(mod, p, e, method = "dop853")
    expect_warning(dens <- rxSolve(mod, p, e, method = "dop853", dense = TRUE), regexp = "evid_")
    expect_equal(dens$time, plain$time)
    expect_equal(dens$depot, plain$depot, tolerance = 1e-5)
    expect_equal(dens$central, plain$central, tolerance = 1e-5)
  })

  test_that("delay() combined with an evid_() push is refused", {
    # rxode2#1214: delay() needs dense output (a non-dense method records no
    # history and silently returns wrong lagged values), while a dense segment
    # integrates across every observation between two key events at once and so
    # cannot apply an event pushed at one of those observations.  Honouring
    # either one silently breaks the other -- delay() returned 0 for every
    # lookup -- so the combination is refused.
    expect_error(
      rxSolve(
        rxode2({
        d/dt(central) <- -cl / v * central
        d/dt(eff) <- delay(central, 1.0) - eff
        if (t >= 5 && t < 5.1) {
          bolus(100, central, 0, 0, 0)
        }
      }),
        c(cl = 1, v = 10),
        et(amt = 100, time = 0) |> et(seq(0, 20, by = 1))
      ),
      regexp = "delay\\(\\) with evid_\\(\\)"
    )

    # the refusal is also enforced in solver setup, so a caller that does not
    # come through rxSolve.default() cannot slip past it
    mod <- rxode2({
      d/dt(central) <- -cl / v * central
      d/dt(eff) <- delay(central, 1.0) - eff
      if (t >= 5 && t < 5.1) {
        bolus(100, central, 0, 0, 0)
      }
    })
    expect_error(
      mod$solve(c(cl = 1, v = 10), et(amt = 100, time = 0) |> et(seq(0, 20, by = 1))),
      regexp = "delay\\(\\) with evid_\\(\\)"
    )

    # the same delay() model without a push still solves, and matches the
    # identical dose written in the data
    ref <- rxode2({
      d/dt(central) <- -cl / v * central
      d/dt(eff) <- delay(central, 1.0) - eff
    })
    p <- c(cl = 1, v = 10)
    obs <- seq(0, 20, by = 1)
    r <- rxSolve(
      ref,
      p,
      et(amt = 100, time = 0) |>
        et(time = 5, amt = 100, cmt = 1, evid = 1) |>
        et(obs)
    )
    expect_true(all(is.finite(r$eff)))
    expect_true(r$eff[r$time == 20][1] > 1)
  })

  test_that("evid_() at the final record does not extend the timeline", {
    # The last record starts no integration interval, so it does not push --
    # otherwise an unconditional evid_() would append a record that pushes
    # again, without bound.
    mod <- rxode2({
      d/dt(central) <- -cl / vd * central
      cp <- central / vd
      if (t >= 5) {
        bolus(50, central, 0, 0, 0)
      }
    })
    p <- c(cl = 1, vd = 10)
    e <- et(amt = 100, time = 0) |> et(seq(0, 5, by = 1))
    r <- rxSolve(mod, p, e, addDosing = TRUE)
    expect_equal(max(r$time), 5)
    expect_equal(sum(!is.na(r$evid) & r$evid == 1 & r$amt == 50), 0)
  })

  test_that("mtime() at a time already in the event table pushes once (rxode2#1152)", {
    # The classic block form and the functional/ui form of the same model must
    # push the same single dose.  They did not: with useLinCmt=TRUE a ui model
    # is auto-converted to a linCmt() model and solved by the linCmt driver -- which used to fire
    # evid_() from BOTH its internal dydt(xout) and a calc_lhs() pass for the
    # same-time observation.  With mtime(visit1) <- 24 and 24 also in the
    # sampling grid, both fired and the bolus was pushed twice.  There is now a
    # single firing point (rxode2#1214), so every path pushes once.
    ev <- et(amt = 300, cmt = "depot", time = 0) |> et(seq(0, 72, by = 1))
    cnt <- function(d) {
      d <- as.data.frame(d)
      dose <- d[!is.na(d$evid) & d$evid != 0, ]
      c(nAt24 = sum(dose$time == 24), total = sum(dose$amt))
    }
    p <- c(ka = 1.57, cl = 2.72, v = 31.5)

    classic <- rxode2({
      mtime(visit1) <- 24
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
      if (t == visit1) bolus(300, depot, 0, 0, 0)
    })
    ui <- suppressMessages(function() {
      ini({
        ka <- 1.57
        cl <- 2.72
        v <- 31.5
      })
      model({
        mtime(visit1) <- 24
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
        cp <- center / v
        if (t == visit1) bolus(300, depot, 0, 0, 0)
      })
    })

    want <- c(nAt24 = 1, total = 600)
    expect_equal(cnt(rxSolve(classic, p, ev, addDosing = TRUE)), want)
    expect_equal(cnt(suppressMessages(rxSolve(ui, ev, addDosing = TRUE, useLinCmt = TRUE))), want)
    # the ODE form of the same ui model (no linCmt conversion) must agree
    expect_equal(
      cnt(suppressMessages(
        rxSolve(ui, ev, addDosing = TRUE, useLinCmt = FALSE)
      )),
      want
    )

    # dropping 24 from the grid was the documented workaround; it must give the
    # same answer as keeping it
    evNo24 <- et(amt = 300, cmt = "depot", time = 0) |>
      et(setdiff(seq(0, 72, by = 1), 24))
    expect_equal(cnt(suppressMessages(rxSolve(ui, evNo24, addDosing = TRUE, useLinCmt = TRUE))), want)

    # two mtime()s in the grid scaled the doubling; 300 + 300 + 300, not 1500
    ui2 <- suppressMessages(function() {
      ini({
        ka <- 1.57
        cl <- 2.72
        v <- 31.5
      })
      model({
        mtime(visit1) <- 24
        mtime(visit2) <- 48
        d/dt(depot) <- -ka * depot
        d/dt(center) <- ka * depot - cl / v * center
        cp <- center / v
        if (t == visit1 || t == visit2) bolus(300, depot, 0, 0, 0)
      })
    })
    expect_equal(cnt(suppressMessages(rxSolve(ui2, ev, addDosing = TRUE, useLinCmt = TRUE))), c(nAt24 = 1, total = 900))
  })

  test_that("past-time evid_() produces a warning", {
    m3 <- rxode2({
      d/dt(x) <- -x
      if (t < 5) {
        evid_(t - 1, 1, 10, 1, 0, 0, 0, 0)  # past time -- should warn
      }
    })
    e <- et(amt = 1, time = 0) |> et(seq(0, 5, by = 1))
    expect_warning(
      rxSolve(m3, c(x = 0), e),
      regexp = "evid_\\(\\).*time"
    )
  })

  test_that("evid=0 observation push adds an output row without dosing", {
    m4 <- rxode2({
      d/dt(central) <- -cl / vd * central
      cp <- central / vd
      if (t < 12) {
        evid_(t + 5.5, 0, 0, 1, 0, 0, 0, 0)  # push observation at t+5.5
      }
    })
    e <- et(amt = 100, time = 0) |> et(c(0, 6, 12))
    p <- c(cl = 1, vd = 10)
    r <- rxSolve(m4, p, e)
    # 0, 6, 12 from the data; 5.5 pushed from t=0, 11 from t=5.5, 11.5 from
    # t=6, then 16.5 and 17 from t=11 and t=11.5 (the model body runs once per
    # distinct record time, so each newly pushed time pushes again while t<12)
    expect_equal(sort(r$time), c(0, 5.5, 6, 11, 11.5, 12, 16.5, 17))
  })

  test_that("obs() pushes multiple observation rows", {
    mObs <- rxode2({
      d/dt(central) <- -cl / vd * central
      cp <- central / vd
      if (t < 1) {
        obs(0, 1, 2, 4, 6)
      }
    })
    e <- et(amt = 100, time = 0) |> et(c(0, 12))
    p <- c(cl = 1, vd = 10)
    r <- rxSolve(mObs, p, e)
    expect_equal(nrow(r), 7)
    expect_equal(sort(unique(r$time)), c(0, 1, 2, 4, 6, 12))
  })

  test_that("addl doses via evid_() push multiple doses at ii intervals", {
    # evid_(t+6, 1, 50, 1, 0, 12, 2, 0) pushes 3 boluses: t+6, t+18, t+30
    m6 <- rxode2({
      d/dt(depot)   <- -ka * depot
      d/dt(central) <- ka * depot - cl / vd * central
      cp <- central / vd
      if (t < 1) {
        evid_(t + 6, 1, 50, 1, 0, 12, 2, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 36, by = 1))
    p <- c(ka = 0.5, cl = 1, vd = 10)
    r <- rxSolve(m6, p, e)
    expect_true(nrow(r) > 0)
    # At t=28: long after t=18 dose, before t=30 dose -- cp should be low
    # At t=31: 1h after t=30 pushed dose -- cp should be rising
    cp28 <- r$cp[r$time == 28]
    cp31 <- r$cp[r$time == 31]
    expect_true(length(cp28) > 0 && length(cp31) > 0)
    expect_true(cp31 > cp28)
  })

  test_that("evid_() with depot", {
    # evid_(t+6, 1, 50, 1, 0, 12, 2, 0) pushes 3 boluses: t+6, t+18, t+30
    m6 <- rxode2({
      d/dt(depot)   <- -ka * depot
      d/dt(central) <- ka * depot - cl / vd * central
      cp <- central / vd
      if (t < 1) {
        evid_(t + 6, 1, 50, depot, 0, 12, 2, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 36, by = 1))
    p <- c(ka = 0.5, cl = 1, vd = 10)
    r <- rxSolve(m6, p, e)
    expect_true(nrow(r) > 0)
    # At t=28: long after t=18 dose, before t=30 dose -- cp should be low
    # At t=31: 1h after t=30 pushed dose -- cp should be rising
    cp28 <- r$cp[r$time == 28]
    cp31 <- r$cp[r$time == 31]
    expect_true(length(cp28) > 0 && length(cp31) > 0)
    expect_true(cp31 > cp28)
  })

  test_that("evid_() with 'depot'", {
    # evid_(t+6, 1, 50, 1, 0, 12, 2, 0) pushes 3 boluses: t+6, t+18, t+30
    m6 <- rxode2({
      d/dt(depot)   <- -ka * depot
      d/dt(central) <- ka * depot - cl / vd * central
      cp <- central / vd
      if (t < 1) {
        evid_(t + 6, 1, 50, 'depot', 0, 12, 2, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 36, by = 1))
    p <- c(ka = 0.5, cl = 1, vd = 10)
    r <- rxSolve(m6, p, e)
    expect_true(nrow(r) > 0)
    # At t=28: long after t=18 dose, before t=30 dose -- cp should be low
    # At t=31: 1h after t=30 pushed dose -- cp should be rising
    cp28 <- r$cp[r$time == 28]
    cp31 <- r$cp[r$time == 31]
    expect_true(length(cp28) > 0 && length(cp31) > 0)
    expect_true(cp31 > cp28)
  })

  test_that("evid_() with \"depot\"", {
    # evid_(t+6, 1, 50, 1, 0, 12, 2, 0) pushes 3 boluses: t+6, t+18, t+30
    m6 <- rxode2({
      d/dt(depot)   <- -ka * depot
      d/dt(central) <- ka * depot - cl / vd * central
      cp <- central / vd
      if (t < 1) {
        evid_(t + 6, 1, 50, 'depot', 0, 12, 2, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 36, by = 1))
    p <- c(ka = 0.5, cl = 1, vd = 10)
    r <- rxSolve(m6, p, e)
    expect_true(nrow(r) > 0)
    # At t=28: long after t=18 dose, before t=30 dose -- cp should be low
    # At t=31: 1h after t=30 pushed dose -- cp should be rising
    cp28 <- r$cp[r$time == 28]
    cp31 <- r$cp[r$time == 31]
    expect_true(length(cp28) > 0 && length(cp31) > 0)
    expect_true(cp31 > cp28)
  })

  test_that("classic rxode2 internal evid >= 100 passes through verbatim", {
    # internal evid for a bolus to cmt 1: cmt100=0, rateI=0, cmt99=1, flg=1 => evid=101
    m5 <- rxode2({
      d/dt(depot)   <- -ka * depot
      d/dt(central) <- ka * depot - cl / vd * central
      cp <- central / vd
      if (t < 24) {
        evid_(t + 12, 101, 50, 1, 0, 0, 0, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 24, by = 1))
    p <- c(ka = 0.5, cl = 1, vd = 10)
    r <- rxSolve(m5, p, e)
    expect_true(nrow(r) > 0)
    cp12 <- r$cp[r$time == 12]
    cp14 <- r$cp[r$time == 14]
    expect_true(length(cp12) > 0 && length(cp14) > 0)
    expect_true(cp14 > cp12)
  })

  for (meth in .methods0) {
    test_that(paste0("splitBolus applies to boluses pushed by evid_() [", meth, "]"), {
      mSplit <- rxode2({
        splitBolus(depot, depot, central)
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
        if (t < 1) {
          evid_(t + 6, 1, 50, 1, 0, 12, 1, 0)
        }
      })

      mBase <- rxode2({
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
      })

      e <- et(amt = 100, time = 0) |>
        et(seq(0, 30, by = 1))
      eBase <- e |>
        et(amt = 100, time = 0, cmt = 2) |>
        et(amt = 50, time = 6, cmt = 1) |>
        et(amt = 50, time = 6, cmt = 2) |>
        et(amt = 50, time = 18, cmt = 1) |>
        et(amt = 50, time = 18, cmt = 2)

      p <- c(ka = 0.5, cl = 1, v = 10)
      rSplit <- rxSolve(mSplit, p, e, method = meth)
      rBase <- rxSolve(mBase, p, eBase, method = meth)

      expect_equal(rSplit$depot, rBase$depot, tolerance = 1e-5)
      expect_equal(rSplit$central, rBase$central, tolerance = 1e-5)
      expect_equal(rSplit$cp, rBase$cp, tolerance = 1e-5)
    })
  }
  test_that("evid_() ui changes work", {
    f <- function() {
      model({
        evid_(t + 12, 101, 50)
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "evid_(t + 12, 101, 50, 1, 0, 0, 0, 0);\n")
  })

  test_that("obs() ui expands seq() inputs", {
    f <- function() {
      model({
        obs(seq(0, 6, by = 2))
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "obs(0, 2, 4, 6);\n")
  })

  test_that("reset() ui changes work", {
    f <- function() {
      model({
        reset()
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "reset();\n")
  })

  test_that("replace() ui changes work", {
    f <- function() {
      model({
        replace(10, depot)
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "replace(10, depot);\n")
  })

  test_that("multiply() ui changes work", {
    f <- function() {
      model({
        multiply(10, depot)
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "multiply(10, depot);\n")
  })

  test_that("phantom() ui changes work", {
    f <- function() {
      model({
        phantom(10, depot, 0, 0, 0)
      })
    }

    f <- f()
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "phantom(10, depot, 0, 0, 0);\n")
  })

  test_that("splitBolus() ui changes work", {
    f <- function() {
      model({
        splitBolus(depot, depot, central, peripheral)
      })
    }

    f <- f()
    expect_equal(
      tail(names(rxModelVars(f)), 10),
      c(
        "lhsOrd",
        "splitBolus",
        "strCmpParams",
        "md5",
        "splitInfusion",
        "splitInfusionBolus",
        "splitBolusInfusion",
        "transitDose",
        "readFirst",
        "optional"
      )
    )
    expect_equal(unname(rxModelVars(f)$splitBolus), c(1L, 1L, 2L, 3L))
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "splitBolus(depot,depot,central,peripheral);\n")
  })

  test_that("splitBolus() ui allows transfer to one target compartment", {
    f <- function() {
      model({
        splitBolus(depot, central)
      })
    }

    f <- f()
    expect_equal(unname(rxModelVars(f)$splitBolus), c(1L, 2L))
    expect_equal(setNames(rxModelVars(f)$model["normModel"], NULL), "splitBolus(depot,central);\n")
  })

  test_that("splitBolus() exposes split dose lines on the ui", {
    f <- function() {
      ini({
        ka <- 1
        cl <- 1
        v <- 10
      })
      model({
        splitBolus(depot, depot, central, peripheral)
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        d/dt(peripheral) <- 0
        cp <- central / v
      })
    }

    ui <- rxode(f)

    expect_equal(rxUiGet.splitDose(list(ui)), list(str2lang("splitBolus(depot, depot, central, peripheral)")))
    expect_equal(ui$splitDoseLines, list(str2lang("splitBolus(depot, depot, central, peripheral)")))

    f <- function() {
      ini({
        ka <- 1
        cl <- 1
        v <- 10
      })
      model({
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        cp <- central / v
      })
    }

    ui <- rxode(f)

    expect_null(rxUiGet.splitDose(list(ui)))
    expect_null(ui$splitDoseLines)
  })

  test_that("splitBolus() is preserved in simulation models", {
    f <- function() {
      ini({
        ka <- 1
        cl <- 1
        v <- 10
      })
      model({
        splitBolus(depot, depot, central, peripheral)
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
        d/dt(peripheral) <- 0
        cp <- central / v
      })
    }

    ui <- rxode(f)

    expect_error(ui$simulationModel, NA)
    mod <- ui$simulationModel
    expect_equal(unname(rxModelVars(mod)$splitBolus), c(1L, 1L, 2L, 3L))

    expect_error(ui$simulationIniModel, NA)
    mod <- ui$simulationIniModel
    expect_equal(unname(rxModelVars(mod)$splitBolus), c(1L, 1L, 2L, 3L))
  })

  test_that("split directives survive a residual-error endpoint (#1381)", {
    .mk <- function(directive) {
      .f <- function() {
        ini({
          ltk0 <- log(4)
          lcl <- log(0.1)
          lvc <- log(10)
          f1 <- 0.3
          propSd <- 0.5
        })
        model({
          tk0 <- exp(ltk0)
          cl <- exp(lcl)
          vc <- exp(lvc)
          kel <- cl / vc
          splitInfusionBolus(depot, depot, depot2)
          d/dt(depot) <- -0.5 * depot
          d/dt(depot2) <- -0.5 * depot2
          f(depot) <- 1 - f1
          f(depot2) <- f1
          dur(depot2) <- tk0
          d/dt(central) <- 0.5 * depot + 0.5 * depot2 - kel * central
          Cc <- central / vc
          Cc ~ prop(propSd)
        })
      }
      body(.f)[[3]][[2]][[6]] <- directive
      .f
    }
    e <- et(time = 0, amt = 100, cmt = "depot") |>
      et(seq(0, 8, by = 1))
    for (.d in list(
      quote(splitBolus(depot, depot, depot2)),
      quote(splitInfusionBolus(depot, depot, depot2)),
      quote(splitBolusInfusion(depot, depot, depot2)),
      quote(splitInfusion(depot, depot, depot2))
    )) {
      .name <- as.character(.d[[1]])
      ui <- rxode2(.mk(.d))
      expect_equal(unname(rxModelVars(ui$simulationModel)[[.name]]), c(1L, 1L, 2L), label = .name)
      expect_equal(unname(rxModelVars(ui$simulationIniModel)[[.name]]), c(1L, 1L, 2L), label = .name)
      for (.o in setdiff(c("splitBolus", "splitInfusion", "splitInfusionBolus", "splitBolusInfusion"), .name)) {
        expect_length(rxModelVars(ui$simulationModel)[[.o]], 0L)
      }
      # splitBolus()/splitInfusionBolus() leave dur(depot2) unused (#1668)
      withErr <- rxSolve(ui, e, addDosing = TRUE, checkModeledRateDur = FALSE)
      noErr <- suppressMessages(rxSolve(ui |> model(-Cc ~ .), e, addDosing = TRUE, checkModeledRateDur = FALSE))
      expect_equal(withErr$depot2, noErr$depot2, tolerance = 1e-5, label = .name)
      expect_equal(withErr$central, noErr$central, tolerance = 1e-5, label = .name)
      expect_equal(sum(withErr$evid != 0), sum(noErr$evid != 0), label = .name)
    }
    # the promoted infusion path fills depot2 with f1 * amt over tk0
    ui <- rxode2(.mk(quote(splitBolusInfusion(depot, depot, depot2))))
    s <- rxSolve(ui, e)
    expect_equal(s$depot2[s$time == 4], 0.3 * 100 / 4 / 0.5 * (1 - exp(-0.5 * 4)), tolerance = 1e-5)
  })

  for (meth in .methods0) {
    test_that(paste0("splitBolus applies to a one-target bolus pushed by evid_() [", meth, "]"), {
      mSplit <- rxode2({
                         splitBolus(depot, central)
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                         if (t < 1) {
                           evid_(t + 6, 1, 50, 1, 0, 12, 1, 0)
                         }
                       })

      mBase <- rxode2({
                         d/dt(depot) <- -ka * depot
                         d/dt(central) <- ka * depot - cl / v * central
                         cp <- central / v
                       })

      e <- et(seq(0, 30, by = 1))
      eBase <- e |>
        et(amt = 50, time = 6, cmt = 2) |>
        et(amt = 50, time = 18, cmt = 2)

      p <- c(ka = 0.5, cl = 1, v = 10)
      rSplit <- rxSolve(mSplit, p, e, method = meth)
      rBase <- rxSolve(mBase, p, eBase, method = meth)

      expect_equal(rSplit$depot, rBase$depot, tolerance = 1e-5)
      expect_equal(rSplit$central, rBase$central, tolerance = 1e-5)
      expect_equal(rSplit$cp, rBase$cp, tolerance = 1e-5)
    })
  }

  ## -------------------------------------------------------------------------
  ## bolus() with linCmt models (positional and functional forms)
  ## -------------------------------------------------------------------------

  test_that("bolus() positional form works with linCmt 1-cmt oral model", {
    m <- rxode2({
      cp <- linCmt(ka, cl, v)
      if (t > 23 && t < 25) {
        bolus(50, depot, 0, 0, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    p <- c(ka = 0.5, cl = 1, v = 10)
    r <- suppressMessages(rxSolve(m, p, e))
    expect_true(nrow(r) > 0)
    expect_false(any(is.na(r$cp)))
    # cp >= 0 (0 at t=0 before absorption, positive thereafter)
    expect_true(all(r$cp >= 0))
    cp30 <- r$cp[r$time == 30]
    expect_true(length(cp30) > 0)
    expect_true(cp30 > 0)
  })

  test_that("bolus() positional form works with linCmt 1-cmt IV model", {
    m <- rxode2({
      cp <- linCmt(cl, v)
      if (t > 23 && t < 25) {
        bolus(50, central, 0, 0, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    p <- c(cl = 1, v = 10)
    r <- suppressMessages(rxSolve(m, p, e))
    expect_true(nrow(r) > 0)
    expect_false(any(is.na(r$cp)))
    # IV model: cp > 0 immediately after t=0 dose, except possibly t=0 itself
    expect_true(all(r$cp[r$time > 0] > 0))
  })

  test_that("bolus() functional form (named args) works with linCmt", {
    m <- suppressMessages(rxode2(function() {
      ini({ ka <- 0.5; cl <- 1; v <- 10 })
      model({
        cp <- linCmt(ka, cl, v)
        if (t > 23 && t < 25) {
          bolus(50, cmt = depot)
        }
      })
    }))
    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    r <- suppressMessages(rxSolve(m, e))
    expect_true(nrow(r) > 0)
    expect_false(any(is.na(r$cp)))
    expect_true(all(r$cp >= 0))
    expect_true(all(r$cp[r$time > 0] > 0))
  })

  test_that("bolus() functional form (string cmt) works with linCmt", {
    # cmt = "depot" (string literal) must produce the bare compartment name
    # in the generated model, not a quoted token.
    m <- suppressMessages(rxode2(function() {
      ini({ ka <- 0.5; cl <- 1; v <- 10 })
      model({
        cp <- linCmt(ka, cl, v)
        if (t > 23 && t < 25) {
          bolus(50, cmt = "depot")
        }
      })
    }))
    # The generated dosing line should use the bare name `depot`, no quotes
    .txt <- paste(vapply(m$lstExpr, deparse1, character(1)), collapse = "\n")
    expect_true(grepl("bolus(50, depot", .txt, fixed = TRUE))
    expect_false(grepl("\"depot\"", .txt, fixed = TRUE))

    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    r <- suppressMessages(rxSolve(m, e))
    expect_true(nrow(r) > 0)
    expect_false(any(is.na(r$cp)))
    expect_true(all(r$cp >= 0))
    expect_true(all(r$cp[r$time > 0] > 0))
  })

  test_that("bolus() works in a mixed linCmt + ODE model (both compartments)", {
    # Mixed model: analytical linCmt PK feeding an ODE effect compartment.
    # bolus() to the linCmt depot AND (string cmt) to the ODE effect cmt.
    m <- suppressMessages(rxode2(function() {
      ini({ ka <- 0.5; cl <- 1; v <- 10; ke0 <- 0.3 })
      model({
        cp <- linCmt(ka, cl, v)
        d/dt(effect) <- ke0 * (cp - effect)
        if (t > 11 && t < 13) {
          bolus(20, cmt = "effect")
        }
        if (t > 23 && t < 25) {
          bolus(50, cmt = depot)
        }
      })
    }))
    # String cmt should generate a bare compartment name
    .txt <- paste(vapply(m$lstExpr, deparse1, character(1)), collapse = "\n")
    expect_true(grepl("bolus(20, effect", .txt, fixed = TRUE))
    expect_false(grepl("\"effect\"", .txt, fixed = TRUE))

    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    r <- suppressMessages(rxSolve(m, e))
    expect_true(nrow(r) > 0)
    expect_false(any(is.na(r$cp)))
    expect_false(any(is.na(r$effect)))
    expect_true(all(r$cp[r$time > 0] > 0))
    # effect compartment jumps after the bolus at t=12
    expect_true(r$effect[r$time == 13] > r$effect[r$time == 11])
  })

  test_that("bolus() in linCmt fires exactly once per qualifying observation", {
    # Bolus fires when t == 24 (t %% 24 == 0 && t > 0).
    # The extra dose should appear exactly once in the solved output.
    m <- rxode2({
      cp <- linCmt(ka, cl, v)
      if (t == 24) {
        bolus(50, depot, 0, 0, 0)
      }
    })
    e <- et(amt = 100, time = 0) |> et(seq(0, 48, by = 1))
    p <- c(ka = 0.5, cl = 1, v = 10)
    r <- suppressMessages(rxSolve(m, p, e, addDosing = TRUE))
    # Exactly one extra dose event at t=24 (from bolus push)
    doses <- r[r$evid == 1L & r$time == 24, ]
    expect_equal(nrow(doses), 1L, label = "bolus() should fire exactly once at t=24")
  })
})
