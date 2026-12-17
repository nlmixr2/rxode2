rxTest({
  test_that("state-dep alag uses initial state at sort phase (not NA)", {
    # alag(depot) = central * 0.1
    # central=0 -> lag=0; central=5 -> lag=0.5 hours
    mod <- rxode2({
      alag(depot) <- central * 0.1
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - kel * central
    })
    et <- et(amt = 100) |> et(seq(0, 24, by = 1))
    s0 <- rxSolve(mod, et, c(ka = 0.5, kel = 0.2), inits = c(depot = 0, central = 0))
    s5 <- rxSolve(mod, et, c(ka = 0.5, kel = 0.2), inits = c(depot = 0, central = 5))
    # Previously produced NA due to ypNA placeholder; now should work
    expect_false(any(is.na(s0$central)))
    expect_false(any(is.na(s5$central)))
    # Different initial lag -> different trajectories
    expect_false(isTRUE(all.equal(s0$central, s5$central)))
  })

  test_that("dur(cmt) <- state with constant alag: stop event at absolute lagged time", {
    # alag=0.5, dur=state-dep -> absolute stop = (t + 0.5) + dur(central)
    mod <- rxode2({
      alag(depot) <- 0.5
      dur(depot) <- central * 0.1 + 1.0
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - kel * central
    })
    et <- et(amt = 100, rate = -2) |> et(seq(0, 24, by = 1))
    s <- rxSolve(mod, et, c(ka = 0.5, kel = 0.2), inits = c(depot = 0, central = 3))
    expect_false(any(is.na(s$central)))
    expect_false(any(is.na(s$depot)))
  })

  test_that("state-dep alag: runtime refresh updates lag for multiple doses", {
    mod <- rxode2({
      alag(depot) <- central * 0.1
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - kel * central
    })
    et <- et() |>
      et(amt = 100, time = 0) |>
      et(amt = 100, time = 6) |>
      et(seq(0, 24, by = 1))
    # State changes between doses -> lag differs for second dose; no NA
    s <- rxSolve(mod, et, c(ka = 0.5, kel = 0.2), inits = c(depot = 0, central = 5))
    expect_false(any(is.na(s$central)))
  })

  test_that("state-dep alag: a dose's lag reads the state at the dose's data time, dense dop853 too", {
    # the first dose (t = 0) fires at 0.5; the second (t = 2) at 2.5 + 0.01 * central(2)
    mod <- rxode2({
      alag(depot) <- 0.5 + 0.01 * central
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - k * central
    })
    .cen <- function(t, tf) ifelse(t >= tf, 100 / 0.9 * (exp(-0.1 * (t - tf)) - exp(-(t - tf))), 0)
    .obs <- c(1, 2, 3, 4, 6)
    .exact <- .cen(.obs, 0.5) + .cen(.obs, 2.5 + 0.01 * .cen(2, 0.5))
    .ev <- et(amt = 100, time = 0, cmt = "depot") |> et(amt = 100, time = 2, cmt = "depot") |> et(.obs)
    for (.keep in c(FALSE, TRUE)) {
      for (.dense in c(FALSE, TRUE)) {
        s <- rxSolve(
          mod,
          .ev,
          c(ka = 1, k = 0.1),
          method = "dop853",
          dense = .dense,
          addlKeepsCov = .keep,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )
        expect_equal(s$central, .exact, tolerance = 1e-7, label = paste("addlKeepsCov", .keep, "dense", .dense))
      }
    }
  })

  test_that("a lag of the dose history is read at the dose's data time (#1965)", {
    # dosenum() is 0 at the first dose and 1 at the second, so they fire at 1
    # and 4 + 2 = 6, with no record at either data time
    .obs <- c(1, 3, 5, 5.5, 6, 7, 8)
    .ref <- rxSolve(
      rxode2({
        d/dt(depot) <- -depot
        d/dt(central) <- depot - 0.2 * central
      }),
      et(amt = 100, time = 1, cmt = "depot") |> et(amt = 100, time = 6, cmt = "depot") |> et(.obs),
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame"
    )$central
    .m <- rxode2({
      alag(depot) <- 1 + dosenum()
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
    })
    expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L)
    .ev <- et(amt = 100, time = 0, cmt = "depot") |> et(amt = 100, time = 4, cmt = "depot") |> et(.obs)
    for (.dense in c(FALSE, TRUE)) {
      .s <- rxSolve(
        .m,
        .ev,
        method = "dop853",
        dense = .dense,
        addlKeepsCov = TRUE,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )
      expect_equal(.s$central, .ref, tolerance = 1e-7, label = paste("dense", .dense))
    }
  })

  test_that("dense output reads a lag of what changes between records as the record-by-record solve does (#1965)", {
    .d <- data.frame(
      id = 1,
      time = c(0, 3, 4, 4, 5, 6, 7, 8),
      amt = c(100, 0, 20, 0, 0, 0, 0, 0),
      evid = c(1, 0, 1, 0, 0, 0, 0, 0),
      cmt = 1
    )
    for (.lag in c(
      "1 + 0.01 * podo0()",
      "1 + 0.1 * tlast0()",
      "1 + 0.1 * tad0()",
      "1 + 0.1 * lag0(t)",
      "tt <- t\nalag(depot) <- 1 + 0.1 * lag0(tt)",
      "xx <- 1\nif (t > 3.5) {\nxx <- 2\n}\nalag(depot) <- xx"
    )) {
      .txt <- if (grepl("alag", .lag, fixed = TRUE)) .lag else paste0("alag(depot) <- ", .lag)
      .m <- rxode2(paste0(.txt, "\nd/dt(depot) <- -depot\nd/dt(central) <- depot - 0.2 * central"))
      expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L, label = .lag)
      .s <- lapply(c(FALSE, TRUE), function(.dense) {
        rxSolve(
          .m,
          .d,
          method = "dop853",
          dense = .dense,
          addlKeepsCov = TRUE,
          atol = 1e-10,
          rtol = 1e-10,
          returnType = "data.frame"
        )$central
      })
      expect_equal(.s[[2]], .s[[1]], tolerance = 1e-7, label = .lag)
    }
    .m <- rxode2({
      alag(depot) <- 0.05 * amt
      d/dt(depot) <- -depot
    })
    expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L)
    for (.lag in c("1 + 0 * t", "lagp", "1 + 0.1 * WT")) {
      .m <- rxode2(paste0("alag(depot) <- ", .lag, "\nd/dt(depot) <- -depot"))
      expect_equal(bitwAnd(rxModelVars(.m)$needSort, 32L), 0L, label = .lag)
    }
  })

  test_that("an alag() of the dose history, another record or transit() is marked (#1965)", {
    .tr <- rxode2({
      tr <- transit(3, 1)
      alag(depot) <- 1 + 0.01 * tr
      d/dt(depot) <- -depot
    })
    expect_true(bitwAnd(rxModelVars(.tr)$needSort, 32L) != 0L)
    for (.lag in c(
      "lag(t)",
      "lead(t)",
      "diff(t)",
      "first(t)",
      "last(t)",
      "lag(WT)",
      "tafd0()",
      "tfirst0()",
      "dose0()",
      "tad0(depot)",
      "podo()"
    )) {
      .m <- rxode2(paste0("alag(depot) <- 1 + 0.01 * ", .lag, "\nd/dt(depot) <- -depot"))
      expect_true(bitwAnd(rxModelVars(.m)$needSort, 32L) != 0L, label = .lag)
    }
  })

  test_that("state-dep alag: dose fires at dosing_time + state_value (constant lag, numeric)", {
    # Use d/dt(state_val)=0 so lag = state_val stays constant -> analytically verifiable.
    # With ka=0.5 (mono-exp depot), depot(t) after a dose at t_fire = 100*exp(-0.5*(t-t_fire)).
    # dose1 raw_t=0, lag=state_val -> fires at t=state_val.
    # dose2 raw_t=3, lag=state_val -> fires at t=3+state_val.
    # At each obs time, depot = sum of contributions from fired doses.
    mod <- rxode2({
      alag(depot) <- state_val
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - kel * central
      d/dt(state_val) <- 0
    })
    params <- c(ka = 0.5, kel = 0.2)
    et2dose <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 100, time = 3, cmt = "depot") |>
      et(seq(0, 10, by = 1))

    for (sv in c(0, 1, 2)) {
      s <- rxSolve(mod, et2dose, params, inits = c(depot = 0, central = 0, state_val = sv))
      t_fire1 <- sv # dose1 fires at t=sv
      t_fire2 <- 3 + sv # dose2 fires at t=3+sv
      for (tobs in seq(0, 10)) {
        expected <- 0
        if (tobs >= t_fire1) {
          expected <- expected + 100 * exp(-0.5 * (tobs - t_fire1))
        }
        if (tobs >= t_fire2) {
          expected <- expected + 100 * exp(-0.5 * (tobs - t_fire2))
        }
        got <- s$depot[s$time == tobs]
        expect_equal(got, expected, tolerance = 1e-3, label = sprintf("state_val=%d, t=%d: depot", sv, tobs))
      }
    }
  })
})
