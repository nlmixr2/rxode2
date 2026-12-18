rxTest({
  # A lagged steady-state modeled infusion whose rate()/dur()/f() reads the
  # dose history (podo0(), tlast0()): the solve and its jump event
  # sensitivities read it with the dose in the history (#2576)
  .tol <- 1e-12
  .p0 <- c(eta_f = 0.1, tka = log(0.8))

  .txt <- function(line, lag) {
    paste0(
      "ka <- exp(tka)\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      line,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
  }

  .solve <- function(m, ev, p, ...) {
    as.data.frame(rxSolve(
      m,
      p,
      ev,
      atol = .tol,
      rtol = .tol,
      atolSens = .tol,
      rtolSens = .tol,
      ssAtol = .tol,
      ssRtol = .tol,
      maxSS = 10000L,
      ...
    ))
  }

  .ssEv <- function(rate, ii = 12, ss = 1) {
    et(time = 1, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = ii) |>
      et(seq(0.13, 12, 0.37))
  }

  .states <- c("depot", "central")

  # central differences (Richardson) of fn(p), a matrix with one column per state
  .cd <- function(fn, p, n) {
    .d <- function(h) {
      .a <- p
      .b <- p
      .a[n] <- .a[n] + h
      .b[n] <- .b[n] - h
      (fn(.a) - fn(.b)) / (2 * h)
    }
    (4 * .d(5e-5) - .d(1e-4)) / 3
  }

  .cols <- function(s, nm) {
    vapply(nm, function(.n) s[[.n]], numeric(nrow(s)))
  }

  # sensitivities up to `order` against central differences of the order below
  .check <- function(line, ev, lag = "0.3", order = 1, ...) {
    .t <- .txt(line, lag)
    .cs <- names(.p0)
    .mods <- list(
      rxode2(.t),
      rxode2(.t, calcSens = .cs),
      if (order >= 2) rxode2(.t, calcSens = .cs, calcSens2 = .cs),
      if (order >= 3) rxode2(.t, calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
    )
    .s <- .solve(.mods[[order + 1]], ev, .p0, ...)
    .nm <- function(by) {
      if (length(by) == 0) {
        return(.states)
      }
      paste0("rx__sens_", .states, "_BY_", paste(by, collapse = "_BY_"), "__")
    }
    .by <- as.matrix(expand.grid(rep(list(.cs), order), stringsAsFactors = FALSE))
    for (.i in seq_len(nrow(.by))) {
      .b <- .by[.i, ]
      .lo <- .b[-order]
      .ref <- .cd(
        function(p) .cols(.solve(.mods[[order]], ev, p, ...), .nm(.lo)),
        .p0,
        .b[order]
      )
      .fw <- .cols(.s, .nm(.b))
      expect_lt(
        max(abs(.fw - .ref)) / max(abs(.ref)),
        1e-6,
        label = paste(line, paste(.b, collapse = ","))
      )
    }
  }

  .durPodo <- "dur(depot) <- exp(eta_f + 0.004*podo0())"
  .ratePodo <- "rate(depot) <- 50*exp(eta_f + 0.004*podo0())"

  test_that("lagged steady state reads rate()/dur() with its dose, as repeated doses do", {
    for (.lag in c("0", "0.3")) {
      for (.c in list(
        c(.durPodo, -2),
        c(.ratePodo, -1),
        # 0 only while sorting, before any dose: still an infusion
        c("dur(depot) <- 2*podo0()/100", -2),
        # and 0 only once the dose is in the history: a bolus
        c("dur(depot) <- 2*(1 - podo0()/100)", -2)
      )) {
        .m <- rxode2(.txt(.c[1], .lag))
        .r <- as.numeric(.c[2])
        .ss <- .solve(.m, .ssEv(.r), .p0)
        .rep <- suppressWarnings(.solve(
          .m,
          et(time = 1 - 12 * 60, amt = 100, rate = .r, cmt = "depot", addl = 60, ii = 12) |>
            et(seq(0.13, 12, 0.37)),
          .p0
        ))
        # the steady state starts at its record
        .w <- .ss$time > 1
        expect_equal(.ss$central[.w], .rep$central[.w], tolerance = 1e-6, label = paste(.c[1], .lag))
      }
    }
  })

  test_that("lagged steady-state rate()/dur()/f() reading the dose history: first order", {
    .check(.durPodo, .ssEv(-2))
    .check(.ratePodo, .ssEv(-1))
    .check("dur(depot) <- exp(eta_f + 0.1*tlast0())", .ssEv(-2))
    .check("rate(depot) <- 50*exp(eta_f + 0.1*tlast0())", .ssEv(-1))
    .check("f(depot) <- exp(eta_f + 0.004*podo0())\nrate(depot) <- 50*exp(tka)", .ssEv(-1))
    .check("f(depot) <- exp(eta_f + 0.004*podo0())\ndur(depot) <- exp(tka) + 1", .ssEv(-2))
    .check(
      "dur(depot) <- exp(eta_f + 0.1*tlast0())",
      .ssEv(-2),
      durAtDoseTime = TRUE,
      rateAtDoseTime = TRUE
    )
  })

  test_that("zero lag, lag past ii, ss = 2 and dur > ii", {
    .check(.durPodo, .ssEv(-2), lag = "0")
    .check(.durPodo, .ssEv(-2), lag = "14")
    .check(
      .durPodo,
      .ssEv(-2) |> et(time = 7, amt = 50, rate = -2, cmt = "depot", ss = 2, ii = 12)
    )
    .check("dur(depot) <- 8*exp(eta_f + 0.004*podo0())", .ssEv(-2, ii = 6))
  })

  test_that("another compartment's dose history, dosed before the lagged arrival", {
    .ev <- function(rate) {
      et(time = 0.5, amt = 20, cmt = "central") |>
        et(time = 1, amt = 100, rate = rate, cmt = "depot", ss = 1, ii = 12) |>
        et(time = 1.1, amt = 40, cmt = "central") |>
        et(seq(0.13, 12, 0.37))
    }
    .check("rate(depot) <- 50*exp(eta_f + 0.004*podo0(central))", .ev(-1))
    .check("dur(depot) <- exp(eta_f + 0.1*tlast0(central))", .ev(-2))
    .check("rate(depot) <- 50*exp(eta_f + 0.004*podo0(central))", .ev(-1), order = 3)
  })

  test_that("lagged steady-state data duration or rate whose f() reads the dose history", {
    .ev <- function(...) {
      et(time = 0.5, amt = 20, cmt = "central") |>
        et(time = 1, amt = 100, cmt = "depot", ss = 1, ii = 12, ...) |>
        et(time = 1.1, amt = 40, cmt = "central") |>
        et(seq(0.13, 12, 0.37))
    }
    .f <- "f(depot) <- exp(eta_f + 0.004*podo0(central))"
    .check(.f, .ev(dur = 2), order = 2)
    .check(.f, .ev(rate = 40), order = 2)
  })

  test_that("an alag() moved by a parameter keeps its own tables", {
    # tka moves the lag, so its rows are nonzero at every order
    .check(.durPodo, .ssEv(-2), lag = "exp(tka - 1.5)", order = 2)
    .check(.ratePodo, .ssEv(-1), lag = "exp(tka - 1.5)", order = 2)
  })

  test_that("ss = 2 while the first regimen's windows are still open", {
    .check(
      "dur(depot) <- 8*exp(eta_f + 0.004*podo0())",
      et(time = 1, amt = 100, rate = -2, cmt = "depot", ss = 1, ii = 12) |>
        et(time = 3, amt = 50, rate = -2, cmt = "depot", ss = 2, ii = 12) |>
        et(seq(0.13, 24, 0.37))
    )
  })

  test_that("ss = 2 doses whose earlier windows close in between", {
    # the third dose drops the first's finished entry, moving the second's history
    .check(
      .durPodo,
      et(time = 1, amt = 100, rate = -2, cmt = "depot", ss = 1, ii = 12) |>
        et(time = 2, amt = 50, rate = -2, cmt = "depot", ss = 2, ii = 12) |>
        et(time = 3.2, amt = 70, rate = -2, cmt = "depot", ss = 2, ii = 12) |>
        et(seq(0.13, 12, 0.37))
    )
  })

  test_that("two subjects with different dose histories, solved in parallel", {
    .ev <- rbind(
      data.frame(
        id = 1L,
        time = c(0.5, 1, seq(0.13, 12, 0.37)),
        amt = c(20, 100, rep(0, 33)),
        rate = c(0, -1, rep(0, 33)),
        ii = c(0, 12, rep(0, 33)),
        ss = c(0, 1, rep(0, 33)),
        evid = c(1, 1, rep(0, 33)),
        cmt = c("central", "depot", rep("central", 33))
      ),
      data.frame(
        id = 2L,
        time = c(0.7, 1.5, seq(0.13, 12, 0.37)),
        amt = c(60, 80, rep(0, 33)),
        rate = c(0, -1, rep(0, 33)),
        ii = c(0, 12, rep(0, 33)),
        ss = c(0, 1, rep(0, 33)),
        evid = c(1, 1, rep(0, 33)),
        cmt = c("central", "depot", rep("central", 33))
      )
    )
    .check("rate(depot) <- 50*exp(eta_f + 0.004*podo0(central))", .ev, cores = 2L)
  })

  test_that("lagged steady-state rate()/dur()/f() reading the dose history: second order", {
    .check(.durPodo, .ssEv(-2), order = 2)
    .check(.ratePodo, .ssEv(-1), order = 2)
    .check(
      "f(depot) <- exp(eta_f + 0.1*tlast0())\nrate(depot) <- 50*exp(tka)",
      .ssEv(-1),
      order = 2
    )
    .check(
      "f(depot) <- exp(eta_f + 0.1*tlast0())\ndur(depot) <- exp(tka) + 1",
      .ssEv(-2),
      order = 2
    )
  })

  test_that("lagged steady-state rate()/dur()/f() reading the dose history: third order", {
    .check(.durPodo, .ssEv(-2), order = 3)
    .check(
      "f(depot) <- exp(eta_f + 0.1*tlast0())\nrate(depot) <- 50*exp(tka)",
      .ssEv(-1),
      order = 3
    )
  })
})
