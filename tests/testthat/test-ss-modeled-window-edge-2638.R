rxTest({
  # Steady-state modeled windows that start at 0 or ii, are refused, or do not converge (#2638)
  test_that("a dur() that is 0 before the cycles is not kept as a bolus", {
    for (.lag in list(NULL, 0, 2, 30)) {
      for (.d in c("0.2*central", "2*central")) {
        .m <- .ssWinMod(paste("dur(depot) <-", .d), .lag)
        # infusions of over 3 intervals settle slowly
        .ssWinExpect(.m, paste("dur", .d, "lag", format(.lag)), rate = -2, n = 320)
      }
    }
    .m <- .ssWinMod("dur(depot) <- 0.2*central")
    .ssWinExpect(.m, "dur 0, ss = 2", rate = -2, ss = 2)
    .ssWinExpect(.m, "dur 0, 5 doses", rate = -2, n = 5, minSS = 5L, maxSS = 5L)
    # an initial condition wipes the first dose
    .m0 <- rxode2(
      "ka <- 0.8\ndur(depot) <- 0.2*central\ndepot(0) <- 0
      d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - central/10"
    )
    .ssWinExpect(.m0, "dur 0, depot(0)", rate = -2, n = 5, minSS = 5L, maxSS = 5L)
    # so does ssReset in an ODE compartment, but not in linCmt()
    .ssWinExpect(.m, "dur 0, ssReset", rate = -2, n = 5, minSS = 5L, maxSS = 5L, ssReset = TRUE)
    .m <- rxode2("ka <- 0.8\ncl <- 1\nv <- 10\ndur(depot) <- 0.2*central\ncc <- linCmt(ka, cl, v)\n")
    for (.reset in c(TRUE, FALSE)) {
      .ssWinExpect(.m, "linCmt dur 0", rate = -2, n = 5, minSS = 5L, maxSS = 5L, ssReset = .reset)
    }
    # a lagged one is given after the dose record, with the last cycle's window:
    # the doses before it are counted until it arrives
    .m <- .ssWinMod("dur(depot) <- 0.2*central", 2)
    .s <- .ssWinSolve(.m, .ssWinDose(-2), minSS = 5L, maxSS = 5L)
    .p <- .ssWinSolve(.m, .ssWinRepeated(-2, 5))
    expect_equal(.s$central[1:2], .p$central[1:2], tolerance = 1e-6)
    # always 0: a bolus
    .ssWinExpect(.ssWinMod("dur(depot) <- 0*central"), "dur always 0", rate = -2)
  })

  test_that("a constant infusion or a bolus that is its own steady state is not kept", {
    # as long as ii from an empty system and at the constant infusion's state
    .m <- .ssWinMod("rate(depot) <- 100/24*(1 + (central > 10)*(central < 40))")
    .ssWinExpect(.m, "rate, first dur = ii")
    # 0 from an empty system and at the bolus regimen's state
    .m <- .ssWinMod("dur(depot) <- 50*((central > 5)*(central < 11) + (central > 15))", 2)
    .ssWinExpect(.m, "dur, first dur = 0", rate = -2, n = 320)
  })

  test_that("a modeled rate() whose f() is 0 before the cycles is not a bolus", {
    for (.lag in list(NULL, 2)) {
      .m <- .ssWinMod("rate(depot) <- 10\nf(depot) <- 1 - (central > 200)", .lag)
      .ev <- et(.ssWinDose(), time = .ssWinT0 - 0.1, amt = 500, cmt = "central")
      .s <- .ssWinSolve(.m, .ev)
      .p <- .ssWinSolve(.m, .ssWinRepeated())
      expect_equal(.s$central, .p$central, tolerance = 1e-6, label = paste("lag", format(.lag)))
      expect_equal(.s$depot, .p$depot, tolerance = 1e-6, label = paste("lag", format(.lag)))
    }
  })

  test_that("an unconverged steady state still stops every infusion", {
    .m <- .ssWinMod("rate(depot) <- 2 + 0.05*central")
    expect_warning(.s <- .ssWinSolve(.m, .ssWinDose(), minSS = 2L, maxSS = 3L), "maxSS")
    expect_equal(.s$depot[.s$time == .ssWinT0 + 240], 0, tolerance = 1e-6)
  })

  test_that("a dose that reads dur() = 0 leaves no earlier infusion running", {
    # durations 30, 0, 30 and 0: the last start is a bolus in a running infusion
    .m <- .ssWinMod("dur(depot) <- (central < 25)*30")
    for (.at in c(TRUE, FALSE)) {
      .s <- .ssWinSolve(.m, .ssWinDose(-2), minSS = 3L, maxSS = 3L, durAtDoseTime = .at)
      expect_equal(.s$depot[.s$time == .ssWinT0 + 240], 0, tolerance = 1e-6)
    }
  })

  test_that("a rate() that is not positive at a cycle's state is refused", {
    .m <- .ssWinMod("rate(depot) <- 5 - 0.5*central")
    expect_error(suppressWarnings(.ssWinSolve(.m, .ssWinDose())))
    # also when the first duration is ii
    for (.lag in list(NULL, 2)) {
      expect_error(suppressWarnings(.ssWinSolve(.ssWinMod("rate(depot) <- 100/24 - 0.5*central", .lag), .ssWinDose())))
    }
  })

  test_that("a start given up when the window moves leaves no sensitivity jump", {
    # durations 20, 0, ...: the start that finds the move is a lagged bolus
    .m <- rxode2(
      "ka <- 0.8\ndur(depot) <- (central < 25)*20\nalag(depot) <- tlag
      d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - central/50",
      calcSens = "tlag"
    )
    .s <- .ssWinSolve(.m, .ssWinDose(-2), params = c(tlag = 2), minSS = 3L, maxSS = 3L)
    .p <- .ssWinSolve(.m, .ssWinRepeated(-2, 3), params = c(tlag = 2))
    # until the lagged dose arrives (the depot is empty by then)
    for (.c in c("central", "rx__sens_central_BY_tlag__")) {
      expect_equal(.s[[.c]][1:2], .p[[.c]][1:2], tolerance = 1e-6, label = .c)
    }
  })
})
