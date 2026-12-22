rxTest({
  # A steady-state fixed-duration infusion whose f() reads a state: the infusions
  # pushed after the cycles run at the rate their start reads, so the solve is
  # that of the same regimen given as repeated doses, with calcSens too (#2864)
  .t0 <- 1440
  .ii <- 24
  # no observation is at a start or a stop
  .obs <- .t0 + c(1.3, 5.2, 12.4, 23.3, 25.2, 30.7, 40.6, 240)

  .mod <- function(lag = NULL, sens = NULL, f = "1 + 0.5*central/(50 + central)") {
    .txt <- paste0(
      "ka <- 0.8\nf(depot) <- ",
      f,
      "\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
    if (is.null(sens)) rxode2(.txt) else rxode2(.txt, calcSens = sens)
  }

  .solve <- function(m, ev, ...) {
    .args <- utils::modifyList(
      list(atol = 1e-10, rtol = 1e-10, ssAtol = 1e-10, ssRtol = 1e-10, maxSS = 10000L),
      list(...)
    )
    as.data.frame(do.call(rxSolve, c(list(m, ev), .args)))
  }

  .ss <- function(dur, ss = 1) {
    et(time = .t0, amt = 100, dur = dur, cmt = "depot", ss = ss, ii = .ii) |> et(.obs)
  }

  .rep <- function(dur) {
    et(time = .t0 - 60 * .ii, amt = 100, dur = dur, cmt = "depot", addl = 60, ii = .ii) |>
      et(.obs)
  }

  # the steady state against repeated doses, without and with calcSens
  .expectRepeated <- function(dur, lag = NULL, ..., ss = 1) {
    .m <- .mod(lag)
    .r <- .solve(.m, .rep(dur), ...)
    for (.sens in list(NULL, "ka")) {
      .s <- .solve(if (is.null(.sens)) .m else .mod(lag, .sens), .ss(dur, ss), ...)
      .label <- paste("dur", dur, "lag", format(lag), "calcSens", format(.sens))
      expect_equal(.s$depot, .r$depot, tolerance = 1e-6, label = paste(.label, "depot"))
      expect_equal(.s$central, .r$central, tolerance = 1e-6, label = paste(.label, "central"))
      expect_equal(.s$depot[length(.obs)], 0, tolerance = 1e-6, label = paste(.label, "end"))
    }
  }

  test_that("the reproducer gives the same states with and without calcSens", {
    .ev <- et(time = 1440, amt = 100, dur = 3, cmt = "depot", ss = 1, ii = 24) |>
      et(1440 + c(5, 12, 240))
    .f <- "1 + 0.1*central/100"
    .s <- .solve(.mod(f = .f), .ev)
    expect_equal(.s$depot, c(7.7523, 0.0287, 0), tolerance = 1e-3)
    expect_equal(.solve(.mod(f = .f, sens = "ka"), .ev)$depot, .s$depot, tolerance = 1e-6)
  })

  test_that("an infusion shorter than ii matches repeated doses", {
    # lag: none, 0, one window, a window ending at the dose, one split by it, ii,
    # longer than ii, and more than twice ii
    for (.lag in list(NULL, 0, 2, 21, 22, 24, 30, 50)) {
      .expectRepeated(3, .lag)
    }
  })

  test_that("it does with the other solvers, ss = 2 and anderson", {
    for (.method in c("lsoda", "dop853")) {
      for (.lag in list(NULL, 2, 22)) {
        .expectRepeated(3, .lag, method = .method)
      }
    }
    for (.lag in list(NULL, 2, 22)) {
      .expectRepeated(3, .lag, ss = 2)
      .expectRepeated(3, .lag, ssMethod = "anderson")
    }
  })

  test_that("an infusion longer than ii matches repeated doses", {
    # each stop ends the oldest infusion still running
    for (.dur in c(30, 48, 53)) {
      for (.lag in list(NULL, 2, 22, 24, 30)) {
        .expectRepeated(.dur, .lag)
      }
    }
    for (.lag in list(NULL, 2, 22)) {
      .expectRepeated(30, .lag, method = "dop853")
      .expectRepeated(30, .lag, ss = 2)
      .expectRepeated(30, .lag, ssMethod = "anderson")
    }
  })

  test_that("an unconverged steady state still ends its infusions", {
    for (.dur in c(3, 30)) {
      for (.sens in list(NULL, "ka")) {
        expect_warning(
          .s <- .solve(.mod(2, .sens), .ss(.dur), minSS = 4L, maxSS = 5L),
          "maxSS"
        )
        expect_equal(.s$depot[length(.obs)], 0, tolerance = 1e-6)
      }
    }
  })

  test_that("sensitivities of an infusion lasting ii or longer match central differences", {
    .txt <- "
      f(depot) <- 1 + fc*central/(50 + central)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - central / 10
    "
    .p <- c(ka = 0.8, fc = 0.5)
    .m <- rxode2(.txt)
    .at <- function(m, p, dur) .solve(m, .ss(dur), params = p)
    .ms <- rxode2(.txt, calcSens = names(.p))
    for (.dur in c(.ii, 30)) {
      .s <- .at(.ms, .p, .dur)
      for (.n in names(.p)) {
        .h <- 1e-4 * (names(.p) == .n)
        .up <- .at(.m, .p + .h, .dur)
        .dn <- .at(.m, .p - .h, .dur)
        for (.v in c("depot", "central")) {
          expect_equal(
            .s[[paste0("rx__sens_", .v, "_BY_", .n, "__")]],
            (.up[[.v]] - .dn[[.v]]) / 2e-4,
            tolerance = 1e-5,
            label = paste(.v, .n, .dur)
          )
        }
      }
    }
  })

  test_that("linCmt() cycles an infusion whose f() reads a compartment", {
    # its closed form reads f() once
    .m <- rxode2(
      "
      f(central) <- 1 + 0.5*central/(50 + central)
      cp <- linCmt(cl, v)
    "
    )
    .p <- c(cl = 0.5, v = 10)
    .ev <- function(...) et(amt = 100, dur = 3, cmt = "central", ii = .ii, ...) |> et(.obs)
    .s <- .solve(.m, .ev(time = .t0, ss = 1), params = .p)
    .r <- .solve(.m, .ev(time = .t0 - 60 * .ii, addl = 60), params = .p)
    expect_equal(.s$cp, .r$cp, tolerance = 1e-6)
  })

  test_that("a stop removes its own infusion's rate when another shares the compartment", {
    .txt <- "
      ka <- 0.8
      f(depot) <- 1 + 0.5*central/(50 + central)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - central / 10
    "
    .o <- .t0 + c(1, 3, 4.9, 5.1, 7, 9.9, 10.1, 12, 20, 200)
    # an ss = 2 regimen whose dose arrives while the ss = 1 infusion runs
    .ev <- et(time = .t0, amt = 100, dur = 10, cmt = "depot", ss = 1, ii = .ii) |>
      et(time = .t0 + 2, amt = 30, dur = 3, cmt = "depot", ss = 2, ii = .ii) |>
      et(.o)
    .s <- .solve(rxode2(.txt), .ev)
    expect_equal(.s$depot[10], 0, tolerance = 1e-6)
    .c <- .solve(rxode2(.txt, calcSens = "ka"), .ev)
    expect_equal(.c$depot, .s$depot, tolerance = 1e-6)
    expect_equal(.c$central, .s$central, tolerance = 1e-6)
  })

  test_that("it does with a constant f() and regimens given at the same time", {
    .m <- .mod(f = "1")
    for (.dur in c(10, 24, 48)) {
      for (.method in c("liblsoda", "lsoda", "dop853")) {
        .ev <- .ss(.dur) |> et(time = .t0, amt = 30, dur = 3, cmt = "depot", ss = 2, ii = .ii)
        .s <- .solve(.m, .ev, method = .method)
        expect_equal(.s$depot[length(.obs)], 0, tolerance = 1e-6, label = paste(.dur, .method))
      }
    }
  })

  test_that("an infusion lasting ii matches repeated doses", {
    for (.lag in list(NULL, 0, 2, 22, 24, 30, 50)) {
      .expectRepeated(.ii, .lag)
    }
    for (.lag in list(NULL, 2)) {
      .expectRepeated(.ii, .lag, method = "dop853")
      .expectRepeated(.ii, .lag, ss = 2)
      .expectRepeated(.ii, .lag, ssMethod = "anderson")
    }
  })

  test_that("an infusion lasting ii whose first rate has no steady state still reaches its own", {
    # 100/24 per h exceeds vmax = 3 until f() falls
    .m <- rxode2(
      "
      f(central) <- 1/(1 + central/20)
      d/dt(central) <- -3*central/(5 + central)
    "
    )
    .ev <- function(...) et(amt = 100, dur = .ii, cmt = "central", ii = .ii, ...) |> et(.obs)
    expect_no_warning(.s <- .solve(.m, .ev(time = .t0, ss = 1)))
    .r <- .solve(.m, .ev(time = .t0 - 60 * .ii, addl = 60))
    expect_equal(.s$central, .r$central, tolerance = 1e-6)
  })

  test_that("an f() that switches on a state after the first interval is read at each start", {
    .m <- .mod(f = "1 + (central > 39)")
    .s <- .solve(.m, .ss(.ii))
    .r <- .solve(.m, .rep(.ii))
    expect_equal(.s$central, .r$central, tolerance = 1e-6)
  })

  test_that("a covariate effect of 0 keeps its sensitivity for an infusion lasting ii", {
    .txt <- "
      f(depot) <- 1 + fc*central/(50 + central)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - central / 10
    "
    .p <- c(ka = 0.8, fc = 0)
    .m <- rxode2(.txt)
    .up <- .solve(.m, .ss(.ii), params = .p + c(0, 1e-4))
    .dn <- .solve(.m, .ss(.ii), params = .p - c(0, 1e-4))
    .s <- .solve(rxode2(.txt, calcSens = "fc"), .ss(.ii), params = .p)
    expect_equal(.s$rx__sens_central_BY_fc__, (.up$central - .dn$central) / 2e-4, tolerance = 1e-5)
  })

  test_that("a constant-rate solve that is not kept does not warn", {
    # f() falls only after the first interval, and the first rate has no steady state
    .m <- rxode2(
      "
      f(central) <- 1/(1 + (central > 60)*(central - 60)/60)
      d/dt(central) <- -3*central/(5 + central)
    "
    )
    .ev <- function(...) et(amt = 100, dur = .ii, cmt = "central", ii = .ii, ...) |> et(.obs)
    expect_no_warning(.s <- .solve(.m, .ev(time = .t0, ss = 1)))
    .r <- .solve(.m, .ev(time = .t0 - 100 * .ii, addl = 100))
    expect_equal(.s$central, .r$central, tolerance = 1e-5)
  })

  test_that("an infusion lasting ii reads f() after the steady state resets its state", {
    .m <- rxode2(
      "
      enz(0) <- 1
      f(central) <- enz
      d/dt(enz) <- 0.1 - 0.1*enz
      d/dt(central) <- -0.1*central
    "
    )
    # enz is 1.6 at the dose, and 1 once reset to its initial condition
    .ev <- et(time = 0, amt = 1, cmt = "enz") |>
      et(time = 5, amt = 100, dur = .ii, cmt = "central", ss = 1, ii = .ii) |>
      et(c(6, 25))
    expect_equal(.solve(.m, .ev)$central, rep(100 / 24 / 0.1, 2), tolerance = 1e-6)
  })

  test_that("an f() of 0 keeps its sensitivity for an infusion lasting ii", {
    for (.f in c("fc", "fc*(1 + central/(50 + central))")) {
      .txt <- paste0(
        "f(depot) <- ",
        .f,
        "\nd/dt(depot) <- -0.8*depot\nd/dt(central) <- 0.8*depot - central/10\n"
      )
      .s <- .solve(rxode2(.txt, calcSens = "fc"), .ss(.ii), params = c(fc = 0))
      expect_equal(.s$rx__sens_depot_BY_fc__[1:4], rep(100 / 24 / 0.8, 4), tolerance = 1e-6)
      expect_equal(.s$rx__sens_central_BY_fc__[1:4], rep(100 / 24 / 0.1, 4), tolerance = 1e-6)
      expect_equal(.s$rx__sens_depot_BY_fc__[8], 0, tolerance = 1e-6)
    }
  })
})
