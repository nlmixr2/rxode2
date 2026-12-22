rxTest({
  # A modeled alag() that reads the dose history times each dose with the
  # history from before it; the jump event sensitivities read it there too (#2528)
  .tol <- 1e-10
  .p <- c(tka = log(0.5), eta_f = 0.2)
  .cs <- c("eta_f", "tka")
  .evDoses <- et(time = 1, amt = 100, cmt = "depot") |>
    et(time = 7, amt = 200, cmt = "depot") |>
    et(time = 13, amt = 50, cmt = "depot") |>
    et(seq(0.13, 24, 0.41))
  # observations at the repeats' record times, where the solve re-times them
  .evAddl <- et(time = 1, amt = 100, ii = 6, addl = 2, cmt = "depot") |>
    et(sort(c(7, 13, seq(0.13, 24, 0.41))))

  .model <- function(lag) {
    paste0(
      "ka <- exp(tka)\nalag(depot) <- ",
      lag,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
  }

  .check <- function(lag, ev, txt = .model(lag)) {
    .txt <- txt
    .plain <- rxode2(.txt)
    .jump <- rxode2(.txt, calcSens = .cs)
    .sl <- function(m, pp, ...) {
      rxSolve(m, pp, ev, atol = .tol, rtol = .tol, ...)
    }
    .s <- .sl(.jump, .p, atolSens = .tol, rtolSens = .tol)
    for (.n in .cs) {
      .h <- 1e-5
      .a <- .p
      .b <- .p
      .a[.n] <- .a[.n] + .h
      .b[.n] <- .b[.n] - .h
      .fd <- (.sl(.plain, .a)$central - .sl(.plain, .b)$central) / (2 * .h)
      expect_equal(
        .s[[paste0("rx__sens_central_BY_", .n, "__")]],
        .fd,
        tolerance = 1e-5,
        label = paste0(lag, ": d(central)/d(", .n, ")")
      )
    }
  }

  test_that("alag() reading podo0() has lag sensitivities matching finite differences", {
    .check("exp(eta_f + 0.002*podo0())", .evDoses)
    .check("exp(eta_f + 0.002*podo0())", .evAddl)
  })

  test_that("second-order sensitivities of an alag() reading podo0() match finite differences", {
    .txt <- .model("exp(eta_f + 0.002*podo0())")
    .m1 <- rxode2(.txt, calcSens = .cs)
    .m2 <- rxode2(.txt, calcSens = .cs, calcSens2 = .cs)
    .sl <- function(m, pp) {
      rxSolve(m, pp, .evDoses, atol = .tol, rtol = .tol, atolSens = .tol, rtolSens = .tol)
    }
    .s <- .sl(.m2, .p)
    .h <- 1e-5
    .a <- .p
    .b <- .p
    .a["eta_f"] <- .a["eta_f"] + .h
    .b["eta_f"] <- .b["eta_f"] - .h
    for (.n in .cs) {
      .col <- paste0("rx__sens_central_BY_", .n, "__")
      .fd <- (.sl(.m1, .a)[[.col]] - .sl(.m1, .b)[[.col]]) / (2 * .h)
      .nm2 <- c(
        paste0("rx__sens_central_BY_", .n, "_BY_eta_f__"),
        paste0("rx__sens_central_BY_eta_f_BY_", .n, "__")
      )
      .nm2 <- intersect(.nm2, names(.s))[1]
      expect_equal(.s[[.nm2]], .fd, tolerance = 1e-5, label = .nm2)
    }
  })

  test_that("alag() reading dose0() has lag sensitivities matching finite differences", {
    .check("exp(eta_f + 0.002*dose0())", .evDoses)
    .check("exp(eta_f + 0.002*dose0())", .evAddl)
  })

  # dose 1 arrives at about 2.2, after dose 2's record time (2)
  .evOverlap <- et(time = 1, amt = 100, cmt = "depot") |>
    et(time = 2, amt = 200, cmt = "depot") |>
    et(seq(0.13, 12, 0.41))

  test_that("a dose arriving between a lagged dose's record time and its arrival is refused", {
    .m <- rxode2(.model("exp(eta_f + 0.002*podo0())"), calcSens = .cs)
    expect_output(
      expect_error(rxSolve(.m, .p, .evOverlap), "could not solve"),
      "between a lagged dose's record time and its arrival"
    )
  })

  test_that("the refusal also sees overlapping doses in a subject with a reset", {
    .m <- rxode2(.model("exp(eta_f + 0.002*podo0())"), calcSens = .cs)
    .ev <- .evOverlap |> et(time = 15, evid = 3) |> et(seq(15.2, 20, 0.41))
    expect_output(
      expect_error(rxSolve(.m, .p, .ev), "could not solve"),
      "between a lagged dose's record time and its arrival"
    )
  })

  test_that("an infusion whose alag() reads the dose history is refused", {
    .m <- rxode2(.model("exp(eta_f + 0.002*podo0())"), calcSens = .cs)
    .ev <- et(time = 1, amt = 100, rate = 50, cmt = "depot") |>
      et(time = 10, amt = 200, rate = 50, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    expect_output(
      expect_error(rxSolve(.m, .p, .ev), "could not solve"),
      "for an infusion"
    )
  })

  test_that("a steady-state dose whose alag() reads the dose history is refused", {
    .m <- rxode2(.model("exp(eta_f + 0.002*podo0())"), calcSens = .cs)
    .ev <- et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 10, amt = 200, cmt = "depot", ss = 1, ii = 12) |>
      et(seq(0.13, 48, 0.41))
    expect_output(
      expect_error(rxSolve(.m, .p, .ev)),
      "a steady-state dose"
    )
  })

  test_that("doses landing together share the history from before the first", {
    .ev <- et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 1, amt = 50, cmt = "depot") |>
      et(time = 7, amt = 200, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    .check("exp(eta_f + 0.002*podo0())", .ev)
  })

  test_that("a dose into a compartment whose own alag() does not read the history is not refused", {
    # an infusion into central, which has no alag()
    .ev <- et(time = 1, amt = 100, cmt = "depot") |>
      et(time = 7, amt = 200, rate = 100, cmt = "central") |>
      et(time = 13, amt = 50, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    .check("exp(eta_f + 0.002*podo0())", .ev)
    # overlapping depot doses with a constant depot lag; central's lag reads the history
    .txt <- paste0(
      "ka <- exp(tka)\nalag(depot) <- exp(eta_f)\n",
      "alag(central) <- exp(eta_f + 0.001*podo0())\n",
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
    .check("two lags", .evOverlap, .txt)
  })

  test_that("overlapping lagged doses whose alag() does not read the dose history are solved", {
    .check("exp(eta_f)", .evOverlap)
  })
})
