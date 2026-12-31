rxTest({
  # A steady-state modeled rate()/dur() reading tad0() or t is re-read at each
  # data record after its dose, as the same regimen given as repeated doses is
  # (#2629)
  .t0 <- 721
  .obs <- .t0 + seq(0.13, 24, 0.37)

  .mod <- function(line) {
    rxode2(paste0(
      "ka <- 0.8\n",
      line,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    ))
  }

  .solve <- function(m, ev, ...) {
    as.data.frame(rxSolve(
      m,
      ev,
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      maxSS = 10000L,
      ...
    ))
  }

  .ss <- function(m, rate, ss = 1, ...) {
    .solve(
      m,
      et(time = .t0, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = 12) |>
        et(.obs),
      ...
    )
  }

  .rep <- function(m, rate, ...) {
    .solve(
      m,
      et(time = .t0 - 12 * 60, amt = 100, rate = rate, cmt = "depot", addl = 60, ii = 12) |>
        et(.obs),
      ...
    )
  }

  .cases <- list(
    # one window per interval
    c("rate(depot) <- 50*exp(0.01*tad0())", -1),
    c("dur(depot) <- 2 + 0.01*tad0()", -2),
    # the window is the whole interval at the dose
    c("dur(depot) <- 12 + 0.5*tad0()", -2),
    c("rate(depot) <- 100/12*exp(0.05*tad0())", -1)
  )

  test_that("a steady-state modeled rate()/dur() reading tad0() matches repeated doses", {
    for (.method in c("liblsoda", "lsoda", "dop853")) {
      for (.c in .cases) {
        .m <- .mod(.c[1])
        .r <- as.numeric(.c[2])
        .s <- .ss(.m, .r, method = .method)
        .p <- .rep(.m, .r, method = .method)
        .w <- .s$time > .t0
        expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7, label = paste(.method, .c[1]))
        expect_equal(.s$depot[.w], .p$depot[.w], tolerance = 1e-7, label = paste(.method, .c[1]))
        # the re-read changes the solve: the rate at the dose alone differs
        .a <- .ss(.m, .r, method = .method, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
        expect_false(isTRUE(all.equal(.s$central[.w], .a$central[.w], tolerance = 1e-4)), label = paste(.method, .c[1]))
      }
    }
  })

  test_that("a steady-state modeled infusion longer than ii re-reads the earlier ones it leaves running", {
    for (.method in c("liblsoda", "dop853")) {
      for (.c in list(
        c("rate(depot) <- 5*exp(0.01*tad0())", -1),
        c("rate(depot) <- 4*exp(0.05*tad0())", -1),
        c("dur(depot) <- 20 + 0.1*tad0()", -2),
        # shortened, so the earlier ones stop at the record that reads it
        c("dur(depot) <- 30 - 0.2*tad0()", -2),
        # twice ii at the dose
        c("dur(depot) <- 24 + 0.1*tad0()", -2),
        # shortened so the earlier ones stop, then lengthened again
        c("dur(depot) <- 30 - 20*(tad0() >= 4)*(tad0() < 8)", -2)
      )) {
        .m <- .mod(.c[1])
        .r <- as.numeric(.c[2])
        .s <- .ss(.m, .r, method = .method)
        .p <- .rep(.m, .r, method = .method)
        .w <- .s$time > .t0
        expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7, label = paste(.method, .c[1]))
        expect_equal(.s$depot[.w], .p$depot[.w], tolerance = 1e-7, label = paste(.method, .c[1]))
      }
    }
  })

  test_that("a plain dose during the earlier infusions of a long steady state re-reads them", {
    .m <- .mod("rate(depot) <- 5*exp(0.01*tad0())")
    .s <- .solve(
      .m,
      et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = 12) |>
        et(time = .t0 + 6, amt = 100, rate = -1, cmt = "depot") |>
        et(.obs)
    )
    .p <- .solve(
      .m,
      et(time = .t0 - 12 * 60, amt = 100, rate = -1, cmt = "depot", addl = 60, ii = 12) |>
        et(time = .t0 + 6, amt = 100, rate = -1, cmt = "depot") |>
        et(.obs)
    )
    .w <- .s$time > .t0
    expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7)
  })

  test_that("a record at an earlier infusion's stop does not apply that stop twice", {
    # the dose lasts 30: the earlier ones stop at 6 and 18 after it, and the
    # record at 6 moves the stop at 18
    .m <- .mod("rate(depot) <- 100/30 + (4 - 100/30)*(tad0() >= 6)")
    .o <- .t0 + c(1, 3, 6, 7, 10, 16, 18, 20, 30, 40)
    for (.method in c("liblsoda", "lsoda", "dop853")) {
      .s <- .solve(
        .m,
        et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = 12) |> et(.o),
        method = .method
      )
      .p <- .solve(
        .m,
        et(time = .t0 - 12 * 60, amt = 100, rate = -1, cmt = "depot", addl = 60, ii = 12) |> et(.o),
        method = .method
      )
      .w <- .s$time > .t0
      expect_equal(.s$depot[.w], .p$depot[.w], tolerance = 1e-7, label = .method)
      expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7, label = .method)
    }
  })

  test_that("nonmem = TRUE re-reads the earlier infusions of a steady state longer than ii", {
    .m <- .mod(paste0("rate(depot) <- 5*exp(0.01*tad0()*(t > ", .t0 + 0.01, "))"))
    .s <- .ss(.m, -1, nonmem = TRUE)
    .ev <- rbind(
      data.frame(id = 1, time = .t0 - 12 * (60:0), amt = 100, rate = -1, cmt = "depot", evid = 1),
      data.frame(id = 1, time = .obs, amt = 0, rate = 0, cmt = "central", evid = 0)
    )
    .p <- .solve(.m, .ev, nonmem = TRUE)
    .p <- .p[.p$time > .t0, ]
    .w <- .s$time > .t0
    expect_equal(.s$central[.w], .p$central, tolerance = 1e-7)
  })

  test_that("a later ss = 1 dose stops re-reading the earlier infusions it cancels", {
    .m <- .mod("rate(depot) <- 5*exp(0.01*tad0())")
    .ev <- et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = 12) |>
      et(time = .t0 + 6, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = 12) |>
      et(.obs)
    .s <- .solve(.m, .ev)
    .k <- .solve(.m, et(time = .t0 + 6, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = 12) |> et(.obs))
    .w <- .s$time > .t0 + 6
    expect_equal(.s$central[.w], .k$central[.w], tolerance = 1e-7)
  })

  test_that("a steady-state modeled rate() reading t is re-read after its dose", {
    # the repeated doses read t at each dose; the steady state assumes every
    # dose is the one at its record, so the reference reads t from that dose on
    .ref <- .mod(paste0("rate(depot) <- 50 + 0.01*(", .t0, " + tad0())"))
    .m <- .mod("rate(depot) <- 50 + 0.01*t")
    .s <- .ss(.m, -1)
    .p <- .rep(.ref, -1)
    .w <- .s$time > .t0
    expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7)
  })

  test_that("nonmem = TRUE re-reads a steady-state modeled rate() from the next data record", {
    # the rate varies only after the dose, so the repeated doses' earlier
    # intervals run at the dose's rate, as the steady state assumes
    .m <- .mod(paste0("rate(depot) <- 50*exp(0.01*tad0()*(t > ", .t0 + 0.01, "))"))
    .s <- .ss(.m, -1, nonmem = TRUE)
    .ev <- rbind(
      data.frame(id = 1, time = .t0 - 12 * (60:0), amt = 100, rate = -1, cmt = "depot", evid = 1),
      data.frame(id = 1, time = .obs, amt = 0, rate = 0, cmt = "central", evid = 0)
    )
    .p <- .solve(.m, .ev, nonmem = TRUE)
    .p <- .p[.p$time > .t0, ]
    .w <- .s$time > .t0
    expect_equal(.s$central[.w], .p$central, tolerance = 1e-7)
    expect_equal(.s$depot[.w], .p$depot, tolerance = 1e-7)
  })

  test_that("a later ss = 1 dose or reset cancels the infusion that runs to its own stop", {
    for (.c in .cases) {
      .m <- .mod(.c[1])
      .r <- as.numeric(.c[2])
      .first <- et(time = .t0, amt = 100, rate = .r, cmt = "depot", ss = 1, ii = 12)
      .s <- .solve(.m, .first |> et(time = .t0 + 1, amt = 100, rate = .r, cmt = "depot", ss = 1, ii = 12) |> et(.obs))
      .k <- .solve(.m, et(time = .t0 + 1, amt = 100, rate = .r, cmt = "depot", ss = 1, ii = 12) |> et(.obs))
      .w <- .s$time > .t0 + 1
      expect_equal(.s$central[.w], .k$central[.w], tolerance = 1e-7, label = .c[1])
      .s <- .solve(.m, .first |> et(time = .t0 + 1, evid = 3) |> et(.obs))
      .w <- .s$time > .t0 + 1
      expect_equal(.s$depot[.w], rep(0, sum(.w)), label = .c[1])
      expect_equal(.s$central[.w], rep(0, sum(.w)), label = .c[1])
      # turning the compartment off ends the infusion, and its stop removes nothing
      .s <- .solve(.m, .first |> et(time = .t0 + 1, cmt = "-depot", evid = 2) |> et(.obs))
      .w <- .s$time > .t0 + 1
      expect_equal(.s$depot[.w], rep(0, sum(.w)), label = .c[1])
      # an evid = 4 dose: as that dose alone
      .s <- .solve(.m, .first |> et(time = .t0 + 1, amt = 100, rate = .r, cmt = "depot", evid = 4) |> et(.obs))
      .k <- .solve(.m, et(time = .t0 + 1, amt = 100, rate = .r, cmt = "depot") |> et(.obs))
      .w <- .s$time > .t0 + 1
      expect_equal(.s$central[.w], .k$central[.w], tolerance = 1e-7, label = .c[1])
    }
  })

  test_that("event sensitivities keep the steady-state infusion at its dose's rate", {
    for (.c in .cases) {
      .t <- paste0("ka <- 0.8\n", .c[1], "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n")
      .r <- as.numeric(.c[2])
      .m <- rxode2(.t, calcSens = "ka")
      # the sensitivities cannot follow a re-read in the periodic regimen
      expect_error(.ss(.m, .r))
      .s <- .ss(.m, .r, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      .a <- .ss(.mod(.c[1]), .r, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      expect_equal(.s$central, .a$central, tolerance = 1e-7, label = .c[1])
    }
  })

  test_that("ss = 2 re-reads its modeled rate() added to a running regimen", {
    .m <- .mod("rate(depot) <- 50*exp(0.01*tad0())")
    # the model is linear: the ss = 2 regimen adds to the bolus given before it
    .bolus <- et(time = .t0 - 3, amt = 50, cmt = "central", ss = 1, ii = 24)
    .s <- .solve(
      .m,
      .bolus |> et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 2, ii = 12) |> et(.obs)
    )
    .b <- .solve(.m, .bolus |> et(.obs))
    .i <- .ss(.m, -1)
    expect_equal(.s$central, .b$central + .i$central, tolerance = 1e-7)
  })

  test_that("rateAtDoseTime/durAtDoseTime keep the steady state at the dose's rate", {
    for (.c in .cases) {
      .m <- .mod(.c[1])
      .r <- as.numeric(.c[2])
      .s <- .ss(.m, .r, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      .p <- .rep(.m, .r, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      .k <- .ss(.mod(sub("tad0\\(\\)", "0", .c[1])), .r)
      .w <- .s$time > .t0
      expect_equal(.s$central[.w], .p$central[.w], tolerance = 1e-7, label = .c[1])
      expect_equal(.s$central[.w], .k$central[.w], tolerance = 1e-7, label = .c[1])
    }
  })
})
