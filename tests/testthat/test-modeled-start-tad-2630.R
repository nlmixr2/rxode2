rxTest({
  # A lagged modeled rate()/dur() read at its start sees its own dose in the
  # history at its data time, so tad0() is 0 there as without a lag (#2630)
  .tol <- 1e-10
  .p0 <- c(eta_f = 0.1, tka = log(0.8))
  .lag <- 0.3

  .txt <- function(line, lag) {
    paste0(
      "ka <- exp(tka)\n",
      if (lag != 0) paste0("alag(depot) <- ", lag, "\n"),
      line,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
  }

  .solve <- function(m, ev, p = .p0, ...) {
    as.data.frame(suppressWarnings(rxSolve(
      m,
      p,
      ev,
      atol = .tol,
      rtol = .tol,
      atolSens = .tol,
      rtolSens = .tol,
      ...
    )))
  }

  # 60 repeated doses; the lagged regimen samples `shift` later
  .ev <- function(rate, shift = 0) {
    et(time = 0, amt = 100, rate = rate, cmt = "depot", addl = 59, ii = 12) |>
      et(seq(0.13, 720, 0.37) + shift)
  }

  .lines <- list(
    c("dur(depot) <- exp(eta_f + 0.004*tad0())", -2),
    c("rate(depot) <- 50*exp(eta_f + 0.004*tad0())", -1),
    # 0 once the dose is in the history: a bolus, with or without the lag
    c("dur(depot) <- exp(eta_f)*2*tad0()/12", -2)
  )

  test_that("a lagged modeled start reads tad0() as the unlagged one does", {
    for (.c in .lines) {
      .r <- as.numeric(.c[2])
      for (.sens in c(FALSE, TRUE)) {
        .mk <- function(lag) {
          if (.sens) {
            rxode2(.txt(.c[1], lag), calcSens = names(.p0))
          } else {
            rxode2(.txt(.c[1], lag))
          }
        }
        .a <- .solve(.mk(0), .ev(.r))
        .b <- .solve(.mk(.lag), .ev(.r, .lag))
        expect_false(anyNA(.b$central), label = .c[1])
        .cols <- setdiff(names(.a), c("time", "ka"))
        for (.n in .cols) {
          expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-6, label = paste(.c[1], .sens, .n))
        }
      }
    }
  })

  test_that("a lagged modeled start reads tad0() as the unlagged one does: third order", {
    .cs <- names(.p0)
    .ev10 <- function(rate, shift = 0) {
      et(time = 0, amt = 100, rate = rate, cmt = "depot", addl = 9, ii = 12) |>
        et(seq(0.13, 120, 0.37) + shift)
    }
    for (.c in list(
      .lines[[1]],
      .lines[[2]],
      c("f(depot) <- exp(eta_f + 0.004*tad0())\ndur(depot) <- exp(tka) + 1", -2)
    )) {
      .r <- as.numeric(.c[2])
      .mk <- function(lag) {
        rxode2(.txt(.c[1], lag), calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
      }
      .a <- .solve(.mk(0), .ev10(.r))
      .b <- .solve(.mk(.lag), .ev10(.r, .lag))
      for (.n in setdiff(names(.a), c("time", "ka"))) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-6, label = paste(.c[1], .n))
      }
    }
  })

  test_that("lagged modeled start reading tad0(): sensitivities match central differences", {
    # the sensitivities keep the rate read at the start, as these controls do
    .solveS <- function(m, ev, p = .p0) {
      .solve(m, ev, p, durAtDoseTime = TRUE, rateAtDoseTime = TRUE)
    }
    # the first dose's tafd0() is 0 at its start too
    for (.c in c(.lines, list(c("dur(depot) <- exp(eta_f)*(2 + tafd0()/100)", -2)))) {
      .r <- as.numeric(.c[2])
      .ev0 <- .ev(.r, .lag)
      .m <- rxode2(.txt(.c[1], .lag))
      .s <- .solveS(rxode2(.txt(.c[1], .lag), calcSens = names(.p0)), .ev0)
      for (.n in names(.p0)) {
        .d <- function(h) {
          .a <- .p0
          .b <- .p0
          .a[.n] <- .a[.n] + h
          .b[.n] <- .b[.n] - h
          (.solveS(.m, .ev0, .a)$central - .solveS(.m, .ev0, .b)$central) / (2 * h)
        }
        .ref <- (4 * .d(5e-5) - .d(1e-4)) / 3
        .fw <- .s[[paste0("rx__sens_central_BY_", .n, "__")]]
        expect_lt(max(abs(.fw - .ref)) / max(1, abs(.ref)), 1e-5, label = paste(.c[1], .n))
      }
    }
  })
  test_that("a dose into another compartment inside the lag window leaves the start's own tad0() at 0", {
    .b <- "alag(depot) <- 0.3\nka <- 0.8\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    .ev <- et(time = 0, amt = 100, rate = -2, cmt = "depot") |>
      et(time = 0.1, amt = 10, cmt = "central") |>
      et(seq(0.05, 12, 0.05))
    .f <- function(line) {
      .solve(rxode2(paste0(line, "\n", .b)), .ev, c(), durAtDoseTime = TRUE)$central
    }
    .ref <- .f("dur(depot) <- 1")
    expect_equal(.f("dur(depot) <- 1 + tad0()"), .ref, tolerance = 1e-8)
    expect_equal(.f("dur(depot) <- 1 + tafd0(depot)"), .ref, tolerance = 1e-8)
    expect_equal(.f("dur(depot) <- 1 + tad0(depot)"), .ref, tolerance = 1e-8)
  })

  test_that("a parameter-dependent lag: sensitivities of a dur() reading tad0()", {
    .t <- paste0(
      "ka <- exp(tka)\nalag(depot) <- exp(tlag)\n",
      "dur(depot) <- exp(eta_f + 0.04*tad0())\n",
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
    .p <- c(eta_f = 0.1, tka = log(0.8), tlag = log(0.3))
    .ev <- et(time = 0, amt = 100, rate = -2, cmt = "depot", addl = 9, ii = 12) |>
      et(seq(0.13, 120, 0.37))
    .sv <- function(m, p) .solve(m, .ev, p, durAtDoseTime = TRUE)
    .m <- rxode2(.t)
    .s <- .sv(rxode2(.t, calcSens = names(.p)), .p)
    for (.n in names(.p)) {
      .d <- function(h) {
        .a <- .p
        .b <- .p
        .a[.n] <- .a[.n] + h
        .b[.n] <- .b[.n] - h
        (.sv(.m, .a)$central - .sv(.m, .b)$central) / (2 * h)
      }
      .ref <- (4 * .d(5e-5) - .d(1e-4)) / 3
      .fw <- .s[[paste0("rx__sens_central_BY_", .n, "__")]]
      expect_lt(max(abs(.fw - .ref)) / max(1, abs(.ref)), 1e-5, label = .n)
    }
  })
  test_that("a lagged start whose lag rounds still reads tad0() as exactly 0", {
    .b <- "ka <- 0.8\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    .ev <- et(time = 0.3, amt = 100, rate = -2, cmt = "depot") |> et(seq(1.25, 12, 0.05))
    .bolus <- et(time = 0.3, amt = 100, cmt = "depot") |> et(seq(1.25, 12, 0.05))
    .lag <- "alag(depot) <- 0.9\n"
    .a <- .solve(rxode2(paste0(.lag, "dur(depot) <- 2*tad0()/12\n", .b)), .ev, c())
    .r <- .solve(rxode2(paste0(.lag, .b)), .bolus, c())
    expect_equal(.a$central, .r$central, tolerance = 1e-8)
  })
  test_that("the history is restored after the start reads, for either lag sign", {
    # the right-hand side reads tad0()/tafd0() after the start
    .ode <- paste0(
      "ka <- 0.8\nd/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10 + 0.01*tad0() + 0.001*tafd0()\n"
    )
    .obs <- seq(0.05, 40, 0.05)
    .evM <- et(time = 1, amt = 100, rate = -2, cmt = "depot", addl = 2, ii = 12) |> et(.obs)
    .evD <- et(time = 1, amt = 100, dur = 1, cmt = "depot", addl = 2, ii = 12) |> et(.obs)
    for (.lag in c("0.3", "-0.3")) {
      .l <- paste0("alag(depot) <- ", .lag, "\n")
      for (.dar in c(FALSE, TRUE)) {
        .a <- .solve(
          rxode2(paste0(.l, "dur(depot) <- 1 + 0.1*tad0()\n", .ode)),
          .evM,
          c(),
          durAtDoseTime = TRUE,
          doseAtRecord = .dar
        )
        .r <- .solve(rxode2(paste0(.l, .ode)), .evD, c(), durAtDoseTime = TRUE, doseAtRecord = .dar)
        expect_equal(.a$central, .r$central, tolerance = 1e-8, label = paste(.lag, .dar))
      }
    }
  })
  test_that("a lag longer than ii: each start reads its own dose's tad0() as 0", {
    .b <- "alag(depot) <- 15\nka <- 0.8\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    .obs <- seq(0.05, 60, 0.05)
    .a <- .solve(
      rxode2(paste0("dur(depot) <- 1 + tad0()\n", .b)),
      et(time = 0, amt = 100, rate = -2, cmt = "depot", ii = 12, addl = 2) |> et(.obs),
      c(),
      durAtDoseTime = TRUE
    )
    .r <- .solve(
      rxode2(.b),
      et(time = 0, amt = 100, dur = 1, cmt = "depot", ii = 12, addl = 2) |> et(.obs),
      c(),
      durAtDoseTime = TRUE
    )
    expect_equal(.a$central, .r$central, tolerance = 1e-8)
  })
  test_that("a lagged modeled start after a reset reads tad0() as 0", {
    .b <- "alag(depot) <- 0.3\nka <- 0.8\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    .obs <- seq(0.05, 30, 0.05)
    .ev <- function(...) {
      et(time = 0, amt = 100, cmt = "depot") |>
        et(time = 5, evid = 3) |>
        et(time = 6, amt = 100, cmt = "depot", ii = 12, addl = 1, ...) |>
        et(.obs)
    }
    .a <- .solve(rxode2(paste0("dur(depot) <- 1 + tad0()\n", .b)), .ev(rate = -2), c(), durAtDoseTime = TRUE)
    .r <- .solve(rxode2(.b), .ev(dur = 1), c(), durAtDoseTime = TRUE)
    expect_equal(.a$central, .r$central, tolerance = 1e-8)
  })
})
