rxTest({
  # A steady-state modeled infusion whose rate(), dur() or f() reads a state:
  # each cycle's infusion lasts as its own start read it, so the steady state is
  # the one repeated doses reach (#2638)
  .t0 <- 721
  .ii <- 24

  .mod <- function(window, lag = NULL, ...) {
    rxode2(
      paste0(
        "ka <- 0.8\n",
        window,
        "\n",
        if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
        "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
      ),
      ...
    )
  }

  .solve <- function(m, ev, ...) {
    .args <- utils::modifyList(
      list(
        rateAtDoseTime = TRUE,
        durAtDoseTime = TRUE,
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-10,
        ssRtol = 1e-10,
        maxSS = 5000L
      ),
      list(...)
    )
    as.data.frame(do.call(rxSolve, c(list(m, et(ev, .t0 + c(0, 1, 5, 12, 23, 30, 47, 240))), .args)))
  }

  .ss <- function(rate = -1, ss = 1) {
    et(time = .t0, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = .ii)
  }

  .repeated <- function(rate = -1, n = 80) {
    et(time = .t0 - n * .ii, amt = 100, rate = rate, cmt = "depot", addl = n, ii = .ii)
  }

  .expectRepeated <- function(m, label, rate = -1, ss = 1, n = 80, ...) {
    .s <- .solve(m, .ss(rate, ss), ...)
    .p <- .solve(m, .repeated(rate, n), ...)
    for (.c in setdiff(names(.s), "time")) {
      expect_equal(.s[[.c]], .p[[.c]], tolerance = 1e-6, label = paste(label, .c))
    }
  }

  # shorter than ii, longer, longer only before the cycles, longer only after
  # them, and as long as ii before them
  .rates <- c(
    "10 + 0.1*central",
    "2 + 0.05*central",
    "3 + 0.05*central",
    "8 - 0.08*central",
    "100/24 + 0.02*central"
  )

  test_that("a modeled rate() reading a state reaches the repeated doses' steady state", {
    for (.r in .rates) {
      # no lag, within ii, a multiple of ii, longer than ii
      for (.lag in list(NULL, 2, 24, 30)) {
        .expectRepeated(.mod(paste("rate(depot) <-", .r), .lag), paste(.r, "lag", format(.lag)))
      }
    }
  })

  test_that("a modeled dur() or f() reading a state does too", {
    for (.lag in list(NULL, 30)) {
      for (.d in c("5 + 0.1*central", "20 + 0.2*central", "40 - 0.3*central", "(central < 5)*4")) {
        .expectRepeated(
          .mod(paste("dur(depot) <-", .d), .lag),
          paste("dur", .d, "lag", format(.lag)),
          rate = -2
        )
      }
      for (.r in c(3, 10)) {
        .expectRepeated(
          .mod(paste0("rate(depot) <- ", .r, "\nf(depot) <- 1/(1 + 0.01*central)"), .lag),
          paste("f(), rate", .r, "lag", format(.lag))
        )
      }
    }
  })

  test_that("solving methods, ss = 2 and 3, and a fixed number of doses agree", {
    for (.r in .rates[1:2]) {
      .m <- .mod(paste("rate(depot) <-", .r))
      for (.method in c("lsoda", "dop853", "ros4")) {
        .expectRepeated(.m, paste(.r, .method), method = .method)
      }
      .expectRepeated(.m, paste(.r, "ss = 2"), ss = 2)
      .expectRepeated(.m, paste(.r, "ss = 3"), ss = 3)
      .expectRepeated(.m, paste(.r, "anderson"), ssMethod = "anderson")
      .expectRepeated(.m, paste(.r, "5 doses"), n = 5, minSS = 5L, maxSS = 5L)
    }
    .expectRepeated(
      .mod("rate(depot) <- 100/24 + 0.02*central"),
      "first dur = ii, 1 dose",
      n = 1,
      minSS = 1L,
      maxSS = 1L
    )
    # re-read at each data record, the infusion runs to its own stop
    .expectRepeated(.mod("rate(depot) <- 10 + 0.1*central"), "re-read", rateAtDoseTime = FALSE)
  })

  test_that("linCmt() and delay() models agree", {
    .lin <- function(rate) {
      rxode2(paste0("ka <- 0.8\ncl <- 1\nv <- 10\nrate(depot) <- ", rate, "\ncc <- linCmt(ka, cl, v)\n"))
    }
    .expectRepeated(.lin("10 + 0.1*central"), "linCmt short")
    .expectRepeated(.lin("2 + 0.05*central"), "linCmt long")
    .m <- rxode2(
      "ka <- 0.8\nrate(depot) <- 10 + 0.1*central\nd/dt(depot) <- -ka*depot
      d/dt(central) <- ka*depot - delay(central, 1)/20 - central/20"
    )
    .expectRepeated(.m, "delay")
    .expectRepeated(.m, "delay, 5 doses", n = 5, minSS = 5L, maxSS = 5L)
  })

  test_that("a dur() that is 0 before the cycles is not kept as a bolus", {
    for (.lag in list(NULL, 0, 2, 30)) {
      for (.d in c("0.2*central", "2*central")) {
        .m <- .mod(paste("dur(depot) <-", .d), .lag)
        # infusions of over 3 intervals settle slowly
        .expectRepeated(.m, paste("dur", .d, "lag", format(.lag)), rate = -2, n = 320)
      }
    }
    .m <- .mod("dur(depot) <- 0.2*central")
    .expectRepeated(.m, "dur 0, ss = 2", rate = -2, ss = 2)
    .expectRepeated(.m, "dur 0, 5 doses", rate = -2, n = 5, minSS = 5L, maxSS = 5L)
    # an initial condition wipes the first dose
    .m0 <- rxode2(
      "ka <- 0.8\ndur(depot) <- 0.2*central\ndepot(0) <- 0
      d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - central/10"
    )
    .expectRepeated(.m0, "dur 0, depot(0)", rate = -2, n = 5, minSS = 5L, maxSS = 5L)
    # so does ssReset in an ODE compartment, but not in linCmt()
    .expectRepeated(.m, "dur 0, ssReset", rate = -2, n = 5, minSS = 5L, maxSS = 5L, ssReset = TRUE)
    .m <- rxode2("ka <- 0.8\ncl <- 1\nv <- 10\ndur(depot) <- 0.2*central\ncc <- linCmt(ka, cl, v)\n")
    for (.reset in c(TRUE, FALSE)) {
      .expectRepeated(.m, "linCmt dur 0", rate = -2, n = 5, minSS = 5L, maxSS = 5L, ssReset = .reset)
    }
    # a lagged one is given after the dose record, with the last cycle's window:
    # the doses before it are counted until it arrives
    .m <- .mod("dur(depot) <- 0.2*central", 2)
    .s <- .solve(.m, .ss(-2), minSS = 5L, maxSS = 5L)
    .p <- .solve(.m, .repeated(-2, 5))
    expect_equal(.s$central[1:2], .p$central[1:2], tolerance = 1e-6)
    # always 0: a bolus
    .expectRepeated(.mod("dur(depot) <- 0*central"), "dur always 0", rate = -2)
  })

  test_that("a constant infusion or a bolus that is its own steady state is not kept", {
    # as long as ii from an empty system and at the constant infusion's state
    .m <- .mod("rate(depot) <- 100/24*(1 + (central > 10)*(central < 40))")
    .expectRepeated(.m, "rate, first dur = ii")
    # 0 from an empty system and at the bolus regimen's state
    .m <- .mod("dur(depot) <- 50*((central > 5)*(central < 11) + (central > 15))", 2)
    .expectRepeated(.m, "dur, first dur = 0", rate = -2, n = 320)
  })

  test_that("a modeled rate() whose f() is 0 before the cycles is not a bolus", {
    for (.lag in list(NULL, 2)) {
      .m <- .mod("rate(depot) <- 10\nf(depot) <- 1 - (central > 200)", .lag)
      .ev <- et(.ss(), time = .t0 - 0.1, amt = 500, cmt = "central")
      .s <- .solve(.m, .ev)
      .p <- .solve(.m, .repeated())
      expect_equal(.s$central, .p$central, tolerance = 1e-6, label = paste("lag", format(.lag)))
      expect_equal(.s$depot, .p$depot, tolerance = 1e-6, label = paste("lag", format(.lag)))
    }
  })

  test_that("an unconverged steady state still stops every infusion", {
    .m <- .mod("rate(depot) <- 2 + 0.05*central")
    expect_warning(.s <- .solve(.m, .ss(), minSS = 2L, maxSS = 3L), "maxSS")
    expect_equal(.s$depot[.s$time == .t0 + 240], 0, tolerance = 1e-6)
  })

  test_that("a dose that reads dur() = 0 leaves no earlier infusion running", {
    # durations 30, 0, 30 and 0: the last start is a bolus in a running infusion
    .m <- .mod("dur(depot) <- (central < 25)*30")
    for (.at in c(TRUE, FALSE)) {
      .s <- .solve(.m, .ss(-2), minSS = 3L, maxSS = 3L, durAtDoseTime = .at)
      expect_equal(.s$depot[.s$time == .t0 + 240], 0, tolerance = 1e-6)
    }
  })

  test_that("ss = 2 adds the regimen's steady state to the state before it", {
    .prior <- et(time = .t0 - 5, amt = 50, cmt = "central")
    for (.r in .rates[1:2]) {
      .m <- .mod(paste("rate(depot) <-", .r))
      .s <- .solve(.m, et(.prior, time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 2, ii = .ii))
      .s1 <- .solve(.m, .ss())
      .s0 <- .solve(.m, .prior)
      expect_equal(.s$central[1], .s1$central[1] + .s0$central[1], tolerance = 1e-6, label = .r)
      expect_equal(.s$depot[8], 0, tolerance = 1e-6, label = .r)
    }
  })

  test_that("a rate() that is not positive at a cycle's state is refused", {
    .m <- .mod("rate(depot) <- 5 - 0.5*central")
    expect_error(suppressWarnings(.solve(.m, .ss())))
    # also when the first duration is ii
    for (.lag in list(NULL, 2)) {
      expect_error(suppressWarnings(.solve(.mod("rate(depot) <- 100/24 - 0.5*central", .lag), .ss())))
    }
  })

  test_that("event sensitivities agree with repeated doses and central differences", {
    .h <- 1e-4
    .diff <- function(m, ev) {
      (.solve(m, ev, params = c(ka = 0.8 + .h))$central - .solve(m, ev, params = c(ka = 0.8 - .h))$central) / (2 * .h)
    }
    .cases <- list(
      list("rate(depot) <- 10 + 0.1*ka*central", NULL, -1),
      list("rate(depot) <- 10 + 0.1*ka*central", 2, -1),
      list("rate(depot) <- 2 + 0.05*ka*central", NULL, -1),
      list("rate(depot) <- 2 + 0.05*ka*central", 30, -1),
      list("dur(depot) <- 20 + 0.2*ka*central", NULL, -2)
    )
    for (.c in .cases) {
      .m <- .mod(.c[[1]], .c[[2]], calcSens = "ka")
      .label <- paste(.c[[1]], "lag", format(.c[[2]]))
      .expectRepeated(.m, .label, rate = .c[[3]])
      .s <- .solve(.m, .ss(.c[[3]]))
      expect_equal(.s$rx__sens_central_BY_ka__, .diff(.m, .ss(.c[[3]])), tolerance = 1e-5, label = .label)
    }
  })

  test_that("a start given up when the window moves leaves no sensitivity jump", {
    # durations 20, 0, ...: the start that finds the move is a lagged bolus
    .m <- rxode2(
      "ka <- 0.8\ndur(depot) <- (central < 25)*20\nalag(depot) <- tlag
      d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - central/50",
      calcSens = "tlag"
    )
    .s <- .solve(.m, .ss(-2), params = c(tlag = 2), minSS = 3L, maxSS = 3L)
    .p <- .solve(.m, .repeated(-2, 3), params = c(tlag = 2))
    # until the lagged dose arrives (the depot is empty by then)
    for (.c in c("central", "rx__sens_central_BY_tlag__")) {
      expect_equal(.s[[.c]][1:2], .p[[.c]][1:2], tolerance = 1e-6, label = .c)
    }
  })
})
