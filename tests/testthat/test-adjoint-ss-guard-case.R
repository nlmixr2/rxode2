rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .p <- c(ka = 1.2, k = 0.2)

  test_that("the adjoint ss guards read NONMEM-style upper-case columns", {
    .up <- data.frame(
      ID = 1,
      TIME = c(0, 1, 6, 12),
      AMT = c(100, 0, 0, 0),
      EVID = c(1, 0, 0, 0),
      SS = c(1, 0, 0, 0),
      II = c(12, 0, 0, 0),
      CMT = "depot"
    )
    expect_error(
      rxSolveAdjointRk4(.txt, .up, params = .p, calcSens = names(.p), method = "rk4s", minSS = 3, maxSS = 3),
      "fixed number of doses \\(minSS = maxSS\\)"
    )
    # abs carries no steady-state term
    expect_error(
      rxSolveAdjointRk4(.txt, .up, params = .p, calcSens = names(.p), method = "abs", hmin = 0.001),
      "adjoint sensitivities do not yet support this steady-state (ss) case",
      fixed = TRUE
    )
    # an ss = 2 infusion needs an interval: RATE and II decide
    .inf <- .up
    .inf$SS <- c(2, 0, 0, 0)
    .inf$RATE <- c(10, 0, 0, 0)
    .inf$II <- 0
    expect_error(
      rxSolveAdjointRk4(.txt, .inf, params = .p, calcSens = names(.p), method = "rk4s"),
      "adjoint sensitivities do not yet support this steady-state (ss) case",
      fixed = TRUE
    )
    # and with one it is solved
    .inf$II <- c(12, 0, 0, 0)
    expect_error(
      rxSolveAdjointRk4(.txt, .inf, params = .p, calcSens = names(.p), method = "rk4s"),
      NA
    )
    # an evid = 0 record with an amount and no DV is a dose
    .amt <- data.frame(TIME = 0, DV = c(NA, 1), AMT = c(100, 0), EVID = 0, SS = c(1, 0), II = c(12, 0), CMT = "depot")
    expect_error(
      rxSolveAdjointRk4(.txt, .amt, params = .p, calcSens = names(.p), method = "rk4s"),
      "adjoint sensitivities do not yet support this steady-state (ss) case",
      fixed = TRUE
    )
    # the solve ignores an ss on a record of evid 2 or 3, or 0 without an amount
    .obs <- .up
    .obs$SS <- 0
    .rk <- function(e) {
      # (warns that an ss is ignored with evid 2 and 3)
      suppressWarnings(
        rxSolveAdjointRk4(.txt, e, params = .p, calcSens = names(.p), method = "rk4s", minSS = 3, maxSS = 3)
      )
    }
    for (.evid in c(0, 2, 3)) {
      .obs$EVID[2] <- .evid
      .ss <- .obs
      .ss$SS[2] <- 1
      expect_equal(.rk(.ss), .rk(.obs))
      expect_equal(.rk(as.et(.ss)), .rk(.obs))
    }
  })

  test_that("the adjoint ss guard sees the ss column an imported event table hides", {
    # every record at one time: the backward fill never reaches the steady state
    .up <- data.frame(ID = 1, TIME = 0, AMT = c(100, 0), EVID = c(1, 0), SS = c(1, 0), II = c(12, 0), CMT = "depot")
    for (.e in list(.up, as.et(.up))) {
      expect_error(
        rxSolveAdjointRk4(.txt, .e, params = .p, calcSens = names(.p), method = "rk4s"),
        "adjoint sensitivities do not yet support this steady-state (ss) case",
        fixed = TRUE
      )
    }
  })

  test_that("the adjoint ss guards read an event table given as params, and an imported one with delay()", {
    .up <- data.frame(TIME = c(0, 1, 6), AMT = c(100, 0, 0), EVID = c(1, 0, 0), SS = c(1, 0, 0), II = c(12, 0, 0))
    .m <- .rxAdjointModel(.txt, names(.p), stiff = FALSE)$model
    expect_error(
      rxSolve(.m, .up, .p, method = "abs", hmin = 0.001),
      "adjoint sensitivities do not yet support this steady-state (ss) case",
      fixed = TRUE
    )
    .dtxt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*delay(center, 0.5)"
    expect_error(
      rxSolveAdjointRk4(.dtxt, as.et(.up), params = .p, calcSens = names(.p), method = "dop853s"),
      "do not yet support a steady-state (ss) dose into a delay() model",
      fixed = TRUE
    )
  })
})
