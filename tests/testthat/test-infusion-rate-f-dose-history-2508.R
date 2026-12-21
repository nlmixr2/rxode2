rxTest({
  # A fixed-rate infusion's stop is t0 + lag + F*dur.  Its f() is read with the
  # dose counted, as a bolus, a fixed-duration infusion and a modeled
  # rate()/dur() read it, so dosenum(), podo() and tlast() see the dose
  # (rxode2#2508).
  .ev <- function(rate) {
    et(amt = 100, cmt = "depot", time = 1, rate = rate) |>
      et(amt = 100, cmt = "depot", time = 20, rate = rate) |>
      et(seq(0, 40, by = 1))
  }

  test_that("a fixed-rate infusion's f() sees its dose in dosenum() (rxode2#2508)", {
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- 1 + 0.5*dosenum()\n")
    .mr <- rxode2("d/dt(depot) <- 0\nf(depot) <- 1 + 0.5*dosenum()\nrate(depot) <- 20\n")
    .bolus <- as.data.frame(rxSolve(.m, .ev(0)))$depot
    .modeled <- as.data.frame(rxSolve(.mr, .ev(-1), rateAtDoseTime = TRUE))$depot
    for (.meth in c("liblsoda", "lsoda", "dop853", "indLin")) {
      .fixed <- as.data.frame(rxSolve(.m, .ev(20), method = .meth))$depot
      expect_equal(.fixed[c(12, 41)], c(150, 350), info = .meth)
      expect_equal(.fixed[41], .bolus[41], info = .meth)
      expect_equal(.fixed, .modeled, tolerance = 1e-6, info = .meth)
    }
  })

  test_that("a fixed-rate infusion's f() sees its dose in podo() and tlast()", {
    # podo() of an infusion is its rate
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- podo()/20\n")
    .s <- as.data.frame(rxSolve(.m, .ev(20)))
    expect_equal(.s$depot[c(5, 12, 41)], c(60, 100, 200))
    .m2 <- rxode2("d/dt(depot) <- 0\nf(depot) <- 1 + tlast()/20\n")
    .s2 <- as.data.frame(rxSolve(.m2, .ev(20)))
    expect_equal(.s2$depot[c(12, 41)], c(105, 305))
  })

  test_that("addl repeats and a lagged fixed-rate infusion read f() with their dose", {
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- 1 + 0.5*dosenum()\nalag(depot) <- 2\n")
    .e <- et(amt = 100, cmt = "depot", time = 1, rate = 20, ii = 20, addl = 1) |>
      et(seq(0, 50, by = 1))
    .s <- as.data.frame(rxSolve(.m, .e))
    expect_equal(.s$depot[c(14, 51)], c(150, 350))
  })

  test_that("the forward sensitivity of a dose-history f() matches finite differences", {
    .mod <- "
      ka <- exp(tka)
      f(depot) <- exp(eta_f + 0.02*tlast())
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - central / 10
    "
    .p <- c("eta_f", "tka")
    .th <- c(tka = log(0.5), eta_f = 0.2)
    .mj <- rxode2(.mod, calcSens = .p)
    .mfd <- rxode2(.mod, calcSens = .p, eventSens = "fd")
    .e <- et(time = 1, amt = 100, rate = 40, cmt = "depot") |>
      et(time = 12, amt = 200, rate = 40, cmt = "depot") |>
      et(seq(0.13, 24, 0.41))
    .sj <- rxSolve(.mj, .e, .th)
    .h <- 1e-5
    for (.sp in .p) {
      .pp <- .th
      .pp[.sp] <- .pp[.sp] + .h
      .pm <- .th
      .pm[.sp] <- .pm[.sp] - .h
      .sP <- rxSolve(.mfd, .e, .pp)
      .sM <- rxSolve(.mfd, .e, .pm)
      for (.st in c("depot", "central")) {
        .fd <- (.sP[[.st]] - .sM[[.st]]) / (2 * .h)
        expect_equal(.sj[[paste0("rx__sens_", .st, "_BY_", .sp, "__")]], .fd, tolerance = 1e-4, info = paste(.st, .sp))
      }
    }
  })
})
