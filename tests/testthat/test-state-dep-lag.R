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

  # Fixed-rate infusions of 10 at rate 5 into a and b, which lose nothing: each
  # rises linearly over its two lagged hours, then holds all 10.  alag() reads
  # s at the dose's data time; the initial value of s, 4, would delay every
  # dose by 4 (a by s, b by s / 2).
  .sdlModel <- rxode2({
    s(0) <- 4
    d/dt(s) <- -0.5 * s
    d/dt(a) <- 0
    d/dt(b) <- 0
    alag(a) <- s
    alag(b) <- s / 2
  })
  .sdlInf <- function(t, on) pmin(pmax(t - on, 0) * 5, 10)
  .sdlDose <- function(time, cmt, amt = 10, rate = 5, ii = 0, addl = 0) {
    data.frame(id = 1, time = time, evid = 1, cmt = cmt, amt = amt, rate = rate, ii = ii, addl = addl)
  }
  .sdlObs <- function(obs) {
    data.frame(id = 1, time = obs, evid = 0, cmt = "a", amt = 0, rate = 0, ii = 0, addl = 0)
  }
  .sdlMethods <- list(
    list(method = "liblsoda"),
    list(method = "lsoda"),
    list(method = "lsode"),
    list(method = "dop853"),
    list(method = "dop853", dense = TRUE),
    list(method = "cvode"),
    list(method = "cvode", dense = TRUE),
    list(method = "rk4"),
    list(method = "ros4"),
    list(method = "dop5")
  )
  # solves d with every method and both doseAtRecord settings and checks a and
  # b against their closed forms, and that all of each dose is infused
  .sdlCheck <- function(.d, .obs, .a, .b, .lab, .methods = .sdlMethods, ...) {
    for (.m1 in .methods) {
      for (.dar in c(FALSE, TRUE)) {
        .l <- paste(.lab, .m1$method, if (isTRUE(.m1$dense)) "dense", "doseAtRecord", .dar)
        .s <- do.call(
          rxSolve,
          c(
            list(.sdlModel, .d, doseAtRecord = .dar, atol = 1e-10, rtol = 1e-10, returnType = "data.frame", ...),
            .m1
          )
        )
        expect_equal(.s$a, .a, tolerance = 1e-7, label = paste(.l, "a"))
        expect_equal(.s$b, .b, tolerance = 1e-7, label = paste(.l, "b"))
        expect_equal(
          c(.s$a[length(.obs)], .s$b[length(.obs)]),
          c(.a[length(.obs)], .b[length(.obs)]),
          tolerance = 1e-12,
          label = paste(.l, "infused")
        )
      }
    }
  }

  test_that("a state-dependent alag() moves a fixed-rate infusion's start and stop together", {
    .obs <- c(1, 3, 4, 5, 6, 7, 10)
    .none <- 0 * .obs
    .s <- function(t) 4 * exp(-0.5 * t)
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .none,
      "one infusion"
    )
    # a bolus of 6 into s at t = 0 makes s(2) differ from both the initial
    # value (4) and the value in the first output row (10)
    .sdlCheck(
      rbind(.sdlDose(0, "s", 6, 0), .sdlDose(2, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + 10 * exp(-1)),
      .none,
      "after a bolus into s"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "a"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)) + .sdlInf(.obs, 3 + .s(3)),
      .none,
      "overlapping infusions"
    )
    .sdlCheck(
      rbind(.sdlDose(2, "a"), .sdlDose(3, "b"), .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)),
      .sdlInf(.obs, 3 + .s(3) / 2),
      "two compartments"
    )
  })

  test_that("a state-dependent alag() of an addl repeat of a fixed-rate infusion", {
    # The lag is read again only where the solve stops at a dose's data time: a
    # record there, or the hidden record addlKeepsCov = FALSE adds at a data
    # record's dose time.  It reads the state there with either addlKeepsCov.
    # Elsewhere a dose keeps the lag of the sort phase, from the initial state,
    # as a bolus does.  Either way each infusion runs for its whole 2 h.
    .s <- function(t) 4 * exp(-0.5 * t)
    .d <- .sdlDose(2, "a", ii = 3, addl = 1)
    .obs <- c(1, 2, 3, 4, 5, 6, 7, 8, 10, 14)
    # dense dop853 does not stop at an observation, so it is checked below only
    .stops <- .sdlMethods[!vapply(.sdlMethods, function(.x) isTRUE(.x$dense) && .x$method == "dop853", logical(1))]
    for (.keep in c(FALSE, TRUE)) {
      .sdlCheck(
        rbind(.d, .sdlObs(.obs)),
        .obs,
        .sdlInf(.obs, 2 + .s(2)) + .sdlInf(.obs, 5 + .s(5)),
        0 * .obs,
        paste("records at the dose times, addlKeepsCov", .keep),
        .methods = .stops,
        addlKeepsCov = .keep
      )
    }
    .obs <- c(1, 3, 4, 6, 7, 8, 10, 14)
    .sdlCheck(
      rbind(.d, .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + .s(2)) + .sdlInf(.obs, 5 + 4),
      0 * .obs,
      "no records at the dose times, addlKeepsCov FALSE",
      addlKeepsCov = FALSE
    )
    .sdlCheck(
      rbind(.d, .sdlObs(.obs)),
      .obs,
      .sdlInf(.obs, 2 + 4) + .sdlInf(.obs, 5 + 4),
      0 * .obs,
      "no records at the dose times, addlKeepsCov TRUE",
      addlKeepsCov = TRUE
    )
  })
})
