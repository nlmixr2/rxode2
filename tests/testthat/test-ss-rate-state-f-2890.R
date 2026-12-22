rxTest({
  # A steady-state infusion with its rate in the data whose f() reads a state:
  # each cycle's infusion lasts F times its duration with F read at its own
  # start, as repeated doses are (#2890)
  .f <- "f(depot) <- 1/(1 + 0.01*central)"

  test_that("the steady state is the one repeated doses reach", {
    # shorter than ii, longer, and as long as ii before the cycles
    for (.rate in c(10, 3, 1.5, 100 / 24)) {
      # no lag, within ii, a multiple of ii, longer than ii
      for (.lag in list(NULL, 0, 2, 24, 30)) {
        .ssWinExpect(.ssWinMod(.f, .lag), paste("rate", .rate, "lag", format(.lag)), rate = .rate, n = 160)
      }
    }
    # longer than ii only after some cycles
    .ssWinExpect(.ssWinMod("f(depot) <- 0.8 + 0.02*central"), "crosses ii", rate = 5, n = 160)
  })

  test_that("an f() that is 0 or has no value before the cycles is not a bolus", {
    .flip <- "f(depot) <- (central < 5)"
    .ssWinExpect(.ssWinMod(.flip), "0 in some cycles", rate = 10, n = 5, minSS = 5L, maxSS = 5L)
    # a lagged dose arrives with the last cycle's window, so compare until it does
    .m <- .ssWinMod(.flip, 2)
    .s <- .ssWinSolve(.m, .ssWinDose(10), minSS = 5L, maxSS = 5L)
    .p <- .ssWinSolve(.m, .ssWinRepeated(10, 5))
    expect_equal(.s$central[1:2], .p$central[1:2], tolerance = 1e-6)
    for (.lag in list(NULL, 2)) {
      .m <- .ssWinMod("f(depot) <- 1 - (central > 200)", .lag)
      .ev <- et(.ssWinDose(10), time = .ssWinT0 - 0.1, amt = 500, cmt = "central")
      .s <- .ssWinSolve(.m, .ev)
      .p <- .ssWinSolve(.m, .ssWinRepeated(10))
      expect_equal(.s$central, .p$central, tolerance = 1e-6)
      expect_equal(.s$depot, .p$depot, tolerance = 1e-6)
    }
    # no dose at all
    .s <- .ssWinSolve(.ssWinMod("f(depot) <- 0"), .ssWinDose(10))
    expect_equal(.s$central, rep(0, 8))
  })

  test_that("solving methods, ss = 2 and 3, and a fixed number of doses agree", {
    .m <- .ssWinMod(.f)
    for (.rate in c(10, 3)) {
      for (.method in c("lsoda", "dop853", "ros4")) {
        .ssWinExpect(.m, paste(.rate, .method), rate = .rate, method = .method)
      }
      .ssWinExpect(.m, paste(.rate, "ss = 2"), rate = .rate, ss = 2)
      .ssWinExpect(.m, paste(.rate, "ss = 3"), rate = .rate, ss = 3)
      .ssWinExpect(.m, paste(.rate, "5 doses"), rate = .rate, n = 5, minSS = 5L, maxSS = 5L)
    }
  })

  test_that("the dose history is the one a fixed-duration infusion leaves", {
    # the cycles start neither the dose early nor count it again; 100/ii lasts ii
    .hist <- function(f, lag) {
      .ssWinMod(paste0(f, "\nd/dt(n) <- dosenum()\nd/dt(a) <- tad0(depot)"), lag)
    }
    for (.lag in list(NULL, 5)) {
      for (.rate in c(10, 100 / 24)) {
        .want <- .ssWinSolve(
          .hist("f(depot) <- 1", .lag),
          et(
            time = .ssWinT0,
            amt = 100,
            dur = 100 / .rate,
            cmt = "depot",
            ss = 1,
            ii = .ssWinIi
          )
        )
        for (.fun in c("f(depot) <- 1", .f)) {
          .s <- .ssWinSolve(.hist(.fun, .lag), .ssWinDose(.rate))
          .label <- paste(.fun, .rate, "lag", format(.lag))
          expect_equal(diff(.s$n), diff(.want$n), tolerance = 1e-6, label = paste(.label, "dosenum()"))
          expect_equal(diff(.s$a), diff(.want$a), tolerance = 1e-6, label = paste(.label, "tad0()"))
        }
      }
    }
  })

  test_that("a linCmt() model agrees", {
    .m <- rxode2("ka <- 0.8\ncl <- 1\nv <- 10\nf(depot) <- 1/(1 + 0.01*central)\ncc <- linCmt(ka, cl, v)\n")
    for (.rate in c(10, 3)) {
      .ssWinExpect(.m, paste("linCmt", .rate), rate = .rate)
    }
  })

  test_that("an f() that does not read a state keeps its steady state", {
    for (.lag in list(NULL, 2, 30)) {
      for (.rate in c(10, 3, 80 / 24)) {
        .ssWinExpect(.ssWinMod("f(depot) <- 0.8", .lag), paste("rate", .rate, "lag", format(.lag)), rate = .rate)
      }
    }
  })

  test_that("a negative f() that reads no state takes its amount away in every cycle", {
    .p <- .ssWinSolve(.ssWinMod("f(depot) <- -0.5"), .ssWinRepeated(10, 40))
    # also when the f() of another compartment reads one
    for (.fun in c("f(depot) <- -0.5", "f(depot) <- -0.5\nf(central) <- 1/(1 + 0.01*central)")) {
      .s <- .ssWinSolve(.ssWinMod(.fun), .ssWinDose(10))
      expect_lt(.s$central[1], 0)
      expect_equal(.s$central[1], .p$central[1], tolerance = 1e-3, info = .fun)
    }
  })

  test_that("a first f() that is enormous does not stop the cycles", {
    # 1/central is 1/eps in an empty system, then the infusions add up
    for (.fun in c("f(depot) <- 1/central", "f(depot) <- 1/max(0, central)")) {
      .m <- .ssWinMod(.fun)
      suppressWarnings(.s <- .ssWinSolve(.m, .ssWinDose(10), minSS = 5L, maxSS = 5L))
      suppressWarnings(.p <- .ssWinSolve(.m, .ssWinRepeated(10, 5)))
      expect_equal(.s$central[1], .p$central[1], tolerance = 1e-6, info = .fun)
      expect_gt(.s$central[1], 50)
    }
  })

  test_that("overlapping infusions of unconverged cycles keep their own start's sensitivities", {
    .m <- .ssWinMod("f(depot) <- 1/(1 + 0.01*ka*central)", calcSens = "ka")
    .s <- .ssWinSolve(.m, .ssWinDose(3), minSS = 5L, maxSS = 5L)
    .p <- .ssWinSolve(.m, .ssWinRepeated(3, 5))
    # up to the dose: the infusions still running then share the newest start's
    expect_equal(.s$rx__sens_central_BY_ka__[1], .p$rx__sens_central_BY_ka__[1], tolerance = 1e-6)
  })

  test_that("event sensitivities agree with repeated doses and central differences", {
    .h <- 1e-4
    .fk <- "f(depot) <- 1/(1 + 0.01*ka*central)"
    for (.case in list(list(10, NULL), list(10, 2), list(3, NULL), list(3, 30), list(100 / 24, NULL))) {
      .m <- .ssWinMod(.fk, .case[[2]], calcSens = "ka")
      .label <- paste("rate", .case[[1]], "lag", format(.case[[2]]))
      .ssWinExpect(.m, .label, rate = .case[[1]], n = 160)
      .ev <- .ssWinDose(.case[[1]])
      .fd <- (.ssWinSolve(.m, .ev, params = c(ka = 0.8 + .h))$central -
        .ssWinSolve(.m, .ev, params = c(ka = 0.8 - .h))$central) /
        (2 * .h)
      expect_equal(.ssWinSolve(.m, .ev)$rx__sens_central_BY_ka__, .fd, tolerance = 1e-5, label = .label)
    }
  })
})
