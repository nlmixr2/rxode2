rxTest({
  # A steady-state modeled infusion whose rate(), dur() or f() reads a state:
  # each cycle's infusion lasts as its own start read it, so the steady state is
  # the one repeated doses reach (#2638)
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
        .ssWinExpect(.ssWinMod(paste("rate(depot) <-", .r), .lag), paste(.r, "lag", format(.lag)))
      }
    }
  })

  test_that("a modeled dur() or f() reading a state does too", {
    for (.lag in list(NULL, 30)) {
      for (.d in c("5 + 0.1*central", "20 + 0.2*central", "40 - 0.3*central", "(central < 5)*4")) {
        .ssWinExpect(
          .ssWinMod(paste("dur(depot) <-", .d), .lag),
          paste("dur", .d, "lag", format(.lag)),
          rate = -2
        )
      }
      for (.r in c(3, 10)) {
        .ssWinExpect(
          .ssWinMod(paste0("rate(depot) <- ", .r, "\nf(depot) <- 1/(1 + 0.01*central)"), .lag),
          paste("f(), rate", .r, "lag", format(.lag))
        )
      }
    }
  })

  test_that("solving methods, ss = 2 and 3, and a fixed number of doses agree", {
    for (.r in .rates[1:2]) {
      .m <- .ssWinMod(paste("rate(depot) <-", .r))
      for (.method in c("lsoda", "dop853", "ros4")) {
        .ssWinExpect(.m, paste(.r, .method), method = .method)
      }
      .ssWinExpect(.m, paste(.r, "ss = 2"), ss = 2)
      .ssWinExpect(.m, paste(.r, "ss = 3"), ss = 3)
      .ssWinExpect(.m, paste(.r, "anderson"), ssMethod = "anderson")
      .ssWinExpect(.m, paste(.r, "5 doses"), n = 5, minSS = 5L, maxSS = 5L)
    }
    .ssWinExpect(
      .ssWinMod("rate(depot) <- 100/24 + 0.02*central"),
      "first dur = ii, 1 dose",
      n = 1,
      minSS = 1L,
      maxSS = 1L
    )
    # re-read at each data record, the infusion runs to its own stop
    .ssWinExpect(.ssWinMod("rate(depot) <- 10 + 0.1*central"), "re-read", rateAtDoseTime = FALSE)
  })

  test_that("linCmt() and delay() models agree", {
    .lin <- function(rate) {
      rxode2(paste0("ka <- 0.8\ncl <- 1\nv <- 10\nrate(depot) <- ", rate, "\ncc <- linCmt(ka, cl, v)\n"))
    }
    .ssWinExpect(.lin("10 + 0.1*central"), "linCmt short")
    .ssWinExpect(.lin("2 + 0.05*central"), "linCmt long")
    .m <- rxode2(
      "ka <- 0.8\nrate(depot) <- 10 + 0.1*central\nd/dt(depot) <- -ka*depot
      d/dt(central) <- ka*depot - delay(central, 1)/20 - central/20"
    )
    .ssWinExpect(.m, "delay")
    .ssWinExpect(.m, "delay, 5 doses", n = 5, minSS = 5L, maxSS = 5L)
  })

  test_that("ss = 2 adds the regimen's steady state to the state before it", {
    .prior <- et(time = .ssWinT0 - 5, amt = 50, cmt = "central")
    for (.r in .rates[1:2]) {
      .m <- .ssWinMod(paste("rate(depot) <-", .r))
      .s <- .ssWinSolve(.m, et(.prior, time = .ssWinT0, amt = 100, rate = -1, cmt = "depot", ss = 2, ii = .ssWinIi))
      .s1 <- .ssWinSolve(.m, .ssWinDose())
      .s0 <- .ssWinSolve(.m, .prior)
      expect_equal(.s$central[1], .s1$central[1] + .s0$central[1], tolerance = 1e-6, label = .r)
      expect_equal(.s$depot[8], 0, tolerance = 1e-6, label = .r)
    }
  })

  test_that("event sensitivities agree with repeated doses and central differences", {
    .h <- 1e-4
    .diff <- function(m, ev) {
      (.ssWinSolve(m, ev, params = c(ka = 0.8 + .h))$central - .ssWinSolve(m, ev, params = c(ka = 0.8 - .h))$central) /
        (2 * .h)
    }
    .cases <- list(
      list("rate(depot) <- 10 + 0.1*ka*central", NULL, -1),
      list("rate(depot) <- 10 + 0.1*ka*central", 2, -1),
      list("rate(depot) <- 2 + 0.05*ka*central", NULL, -1),
      list("rate(depot) <- 2 + 0.05*ka*central", 30, -1),
      list("dur(depot) <- 20 + 0.2*ka*central", NULL, -2)
    )
    for (.c in .cases) {
      .m <- .ssWinMod(.c[[1]], .c[[2]], calcSens = "ka")
      .label <- paste(.c[[1]], "lag", format(.c[[2]]))
      .ssWinExpect(.m, .label, rate = .c[[3]])
      .s <- .ssWinSolve(.m, .ssWinDose(.c[[3]]))
      expect_equal(.s$rx__sens_central_BY_ka__, .diff(.m, .ssWinDose(.c[[3]])), tolerance = 1e-5, label = .label)
    }
  })
})
