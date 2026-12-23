rxTest({
  # The stop of an infusion takes f(), alag() and their derivatives from where the solve read them: f() at the start's
  # record with the dose history that start left, alag() at the record that timed the stop.  First and second order
  # against central differences of the model without sensitivities.
  .obs <- c(0.4, 1.13, 2.21, 3.33, 4.71, 6.17, 8.23, 10.41, 13.7, 17.9)
  .ctl <- list(method = "dop853", atol = 1e-12, rtol = 1e-12)
  .cent <- function(ev, ...) et(ev, cmt = "cent", ...)
  .withWT <- function(ev, obs = .obs) {
    .e <- as.data.frame(ev |> et(obs))
    .e$WT <- 6 + 3 * sin(1.7 * .e$time)
    .e
  }
  .expectFd <- function(txt, p, ev, ..., out = "cent") {
    .m <- rxode2(txt)
    .s <- rxode2(txt, calcSens = names(p), calcSens2 = names(p), eventSens = "jump")
    .solve <- function(m, p) as.data.frame(do.call(rxSolve, c(list(m, p, ev), .ctl, list(...))))
    .y <- function(...) {
      .d <- c(...)
      p[names(.d)] <- p[names(.d)] + .d
      .solve(.m, p)[[out]]
    }
    .g <- .solve(.s, p)
    # reading the start's dose history must leave the solve's own
    expect_equal(.g[[out]], .y(), tolerance = 1e-10)
    .err <- function(a, b) max(abs(a - b)) / max(abs(b), 1e-3)
    .at <- function(n, d) stats::setNames(d, n)
    for (.i in names(p)) {
      .h <- 1e-5
      .fd <- (.y(.at(.i, .h)) - .y(.at(.i, -.h))) / (2 * .h)
      expect_lt(.err(.g[[sprintf("rx__sens_%s_BY_%s__", out, .i)]], .fd), 1e-7, label = .i)
      .h <- 3e-4
      .fd <- (.y(.at(.i, .h)) - 2 * .y() + .y(.at(.i, -.h))) / .h^2
      expect_lt(.err(.g[[sprintf("rx__sens_%s_BY_%s_BY_%s__", out, .i, .i)]], .fd), 1e-5, label = paste(.i, .i))
    }
  }
  .txt <- function(f, lag = "exp(tlag) * (1 + 0.05 * WT)", more = "") {
    paste0("d/dt(cent) <- -exp(tcl) * cent\n", f, "alag(cent) <- ", lag, "\n", more)
  }
  .p <- c(tlag = -0.7, tcl = -1.2, tf = -0.1)
  .rate <- function(...) .cent(et(), amt = 100, rate = 20, ...)
  .dur <- function(...) .cent(et(), amt = 100, dur = 4, ...)

  test_that("a stop with a covariate in alag(): overlap, addl, steady state, reset", {
    .f <- "f(cent) <- exp(tf)\n"
    .ev <- list(
      overlap = .rate() |> .cent(amt = 100, rate = 20, time = 2),
      addl = .rate(ii = 3, addl = 2),
      ss1 = .rate(ii = 12, ss = 1),
      ss2 = .rate(ii = 12, ss = 1) |> .cent(amt = 50, rate = 40, ii = 12, ss = 2, time = 4),
      reset = .rate() |> et(time = 3, evid = 3) |> .cent(amt = 100, rate = 20, time = 7)
    )
    for (.n in names(.ev)) {
      .expectFd(.txt(.f), .p, .withWT(.ev[[.n]]))
    }
    # alag() read at the dose record
    .expectFd(.txt(""), .p[1:2], .withWT(.ev$addl), doseAtRecord = TRUE)
  })

  test_that("f() reads the dose history of the start, not of a dose given while the infusion runs", {
    .in <- function(ev) ev |> .cent(amt = 50, time = 2) |> .withWT()
    for (.hist in c("tad0()", "tlast0() / 9", "0.1 * dosenum()", "0.01 * podo()")) {
      .f <- paste0("f(cent) <- exp(tf * (1 - 0.3 * ", .hist, "))\n")
      # without a lag no dose time moves
      .t0 <- sub("alag[^\n]*\n", "", .txt(.f))
      .expectFd(.t0, .p[c("tcl", "tf")], .in(.rate()))
      .expectFd(.t0, .p[c("tcl", "tf")], .in(.dur()))
    }
  })

  test_that("doses after the stop still count from the whole history", {
    .f <- "f(cent) <- exp(tf) * (1 + 0.1 * dosenum())\n"
    .expectFd(.txt(.f), .p, .withWT(.rate() |> .cent(amt = 10, time = 2) |> .cent(amt = 10, time = 9)))
    .expectFd(.txt(.f), .p, .withWT(.cent(et(), amt = 100, rate = 40, ii = 2, addl = 3)))
  })

  test_that("a data-duration stop reads f() at the time its start landed", {
    .f <- "f(cent) <- exp(tf) * (1 + 0.02 * t)\n"
    .expectFd(.txt(.f), .p, .withWT(.dur()))
    .expectFd(.txt(.f), .p, .withWT(.dur() |> .cent(amt = 50, time = 2)))
  })

  test_that("the stop of an infusion the model pushes takes its start's alag() too", {
    .push <- "if (t == 2) evid_(t, 1, 100, 1, 20, 0, 0, 0)\n"
    .expectFd(.txt("f(cent) <- exp(tf)\n", more = .push), .p, .withWT(et(), c(.obs, 2)))
  })

  test_that("two compartments with their own lag and the same rate", {
    .two <- paste0(
      "d/dt(cent) <- -exp(tcl) * cent + 0.3 * per\nd/dt(per) <- -0.3 * per\n",
      "f(cent) <- exp(tf)\nf(per) <- exp(-tf) * 0.8\n",
      "alag(cent) <- exp(tlag) * (1 + 0.05 * WT)\nalag(per) <- exp(0.5 * tlag) * (1 + t / 20)\n"
    )
    .ev <- .rate() |>
      et(amt = 100, rate = 20, cmt = "per") |>
      .cent(amt = 100, rate = 20, time = 2.3) |>
      et(amt = 100, rate = 20, cmt = "per", time = 1.1)
    .expectFd(.two, .p, .withWT(.ev))
  })

  test_that("another compartment first dosed while the infusion runs does not change the start's history", {
    .ev <- .rate() |> et(amt = 10, time = 1, cmt = "per") |> et(.obs)
    for (.hist in c("tfirst0(per)", "tafd0(per)")) {
      .t <- paste0(
        "d/dt(cent) <- -exp(tcl) * cent\nd/dt(per) <- -0.3 * per\nalag(per) <- 0.5\n",
        "f(cent) <- exp(tf) * (1 + 0.1 * ",
        .hist,
        ")\n"
      )
      .expectFd(.t, .p[c("tcl", "tf")], .ev)
    }
  })

  test_that("tad0() of another compartment moves with a steady-state dose's lag", {
    .t <- paste0(
      "d/dt(cent) <- -exp(tcl) * cent\nd/dt(per) <- -0.1 * per\nalag(cent) <- exp(tlag)\n",
      "f(cent) <- exp(tf) * (1 + 0.1 * tad0(per))\n"
    )
    .ev <- et(amt = 10, time = 1, cmt = "per") |>
      .cent(amt = 100, dur = 2, time = 5, ii = 6, ss = 1) |>
      et(c(5.3, 6.6, 7.9, 9, 11.1, 14, 20))
    .expectFd(.t, .p, .ev, ssAtol = 1e-12, ssRtol = 1e-12)
  })

  test_that("the earlier interval's bolus of a steady state with a lag beyond ii records its dose time", {
    .t <- .txt("f(cent) <- exp(tf) * (1 + 0.1 * tad0())\n", lag = "exp(tlag)")
    .ev <- .cent(et(), amt = 100, time = 24, ii = 6, ss = 1) |> et(c(24.4, 25.5, 26.5, 31.3, 33, 40))
    .expectFd(.t, c(tlag = log(8), tcl = -1.6, tf = -0.1), .ev)
  })

  test_that("an alag() that reads the dose history, with an f() that does too", {
    .t <- .txt("f(cent) <- exp(tf) * (1 + 0.1 * tad0())\n", lag = "exp(tlag + 0.05 * tlast0())")
    .expectFd(
      .t,
      c(tlag = 0, tcl = -1.6, tf = -0.1),
      .cent(et(), amt = 100, time = 1) |>
        .cent(amt = 100, time = 6) |>
        et(.obs)
    )
  })

  test_that("the stop of a pushed infusion reads alag() where its start did", {
    .t <- paste0(
      "d/dt(cent) <- 0\nf(cent) <- 0.8\nalag(cent) <- p * (1 + t / 10)\n",
      "if (t == 2) evid_(t, 1, 100, 1, 20, 0, 0, 0)\n"
    )
    .s <- rxode2(.t, calcSens = "p", eventSens = "jump")
    .r <- as.data.frame(do.call(
      rxSolve,
      c(list(.s, c(p = 0.5), et(c(1, 2, 8.23, 10.41, 13.7))), .ctl, list(addDosing = FALSE))
    ))
    # the amount delivered does not depend on the lag
    expect_equal(.r$rx__sens_cent_BY_p__[.r$time > 8], c(0, 0, 0))
  })

  test_that("third order: tad0() of another compartment moves with the dose's lag", {
    .t <- paste0(
      "d/dt(depot) <- -depot\nd/dt(cent) <- depot - 0.1 * cent\nalag(depot) <- exp(tlag)\n",
      "f(depot) <- exp(-0.05 * tad0(cent))\n"
    )
    .ev <- et(amt = 10, time = 1, cmt = "cent") |>
      et(amt = 100, time = 4, cmt = "depot") |>
      et(c(5.5, 6.3, 8, 11))
    .s3 <- rxode2(.t, calcSens = "tlag", calcSens2 = "tlag", calcSens3 = "tlag", eventSens = "jump")
    .s2 <- rxode2(.t, calcSens = "tlag", calcSens2 = "tlag", eventSens = "jump")
    .solve <- function(m, d) as.data.frame(do.call(rxSolve, c(list(m, c(tlag = 0.2 + d), .ev), .ctl)))
    .h <- 1e-5
    .fd <- (.solve(.s2, .h)$rx__sens_cent_BY_tlag_BY_tlag__ - .solve(.s2, -.h)$rx__sens_cent_BY_tlag_BY_tlag__) /
      (2 * .h)
    expect_equal(.solve(.s3, 0)$rx__sens_cent_BY_tlag_BY_tlag_BY_tlag__, .fd, tolerance = 1e-6)
  })

  test_that("a pushed bolus records its dose time and the dose history at its own time", {
    .ev <- .cent(et(), amt = 100, time = 24, ii = 6, ss = 1) |> et(c(24.4, 25.5, 26.5, 31.3, 33, 40))
    for (.f in c("1 + 0.1 * dosenum()", "1 + 0.01 * tfirst0()")) {
      # .expectFd() also compares the states with those of the model without sensitivities
      .t <- .txt(paste0("f(cent) <- ", .f, "\n"), lag = "exp(tlag)")
      .expectFd(.t, c(tlag = log(8), tcl = -1.6), .ev)
    }
  })

  test_that("a kept infusion start does not carry over to the next solve", {
    .ev <- .rate() |> .cent(amt = 50, time = 2) |> et(c(.obs))
    .a <- rxode2(
      "d/dt(cent) <- -exp(tcl) * cent\nf(cent) <- exp(tf * (1 + 0.1 * tad0()))",
      calcSens = c("tcl", "tf"),
      eventSens = "jump"
    )
    .b <- rxode2(
      "d/dt(cent) <- -2 * exp(tcl) * cent\nalag(cent) <- exp(tlag)",
      calcSens = c("tcl", "tlag"),
      eventSens = "jump"
    )
    .solve <- function(m, p, cores) {
      as.data.frame(rxSolve(m, p, .ev, cores = cores, method = "dop853", atol = 1e-12, rtol = 1e-12))
    }
    .pa <- data.frame(tcl = c(-1.2, -1), tf = c(-0.1, 0.1))
    .pb <- data.frame(tcl = c(-1.4, -0.9), tlag = c(-0.7, -0.5))
    for (.cores in 1:2) {
      .first <- .solve(.b, .pb, .cores)
      .a1 <- .solve(.a, .pa, .cores)
      expect_identical(.solve(.b, .pb, .cores), .first)
      expect_identical(.solve(.a, .pa, .cores), .a1)
    }
  })

  test_that("third order: tlast0() of the dose's own compartment moves with its lag", {
    .t <- "d/dt(cent) <- -0.2 * cent\nalag(cent) <- exp(tlag)\nf(cent) <- 1 + 0.01 * tlast0()\n"
    .ev <- .cent(et(), amt = 100, time = 1) |> .cent(amt = 100, time = 13) |> et(c(.obs, 24.3))
    .m <- rxode2(.t)
    .s <- rxode2(.t, calcSens = "tlag", calcSens2 = "tlag", calcSens3 = "tlag", eventSens = "jump")
    .y <- function(d) as.data.frame(do.call(rxSolve, c(list(.m, c(tlag = d), .ev), .ctl)))$cent
    .h <- 3e-3
    .fd <- (.y(2 * .h) - 2 * .y(.h) + 2 * .y(-.h) - .y(-2 * .h)) / (2 * .h^3)
    .g <- as.data.frame(do.call(rxSolve, c(list(.s, c(tlag = 0), .ev), .ctl)))
    expect_equal(.g$rx__sens_cent_BY_tlag_BY_tlag_BY_tlag__, .fd, tolerance = 1e-4)
  })
})
