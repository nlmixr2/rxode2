rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A lagged modeled rate()/dur() and its f() are read at the dose record, not
  # at the lagged start, as updateRate()/updateDur() read them (#2504).
  test_that("one-step adjoint: a lagged time-dependent modeled rate()/dur() matches central differences", {
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nalag(depot) <- 2\n"
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .evRate <- et(amt = 100, cmt = "depot", time = 6, rate = -1) |> et(.obs)
    .evDur <- et(amt = 100, cmt = "depot", time = 6, rate = -2) |> et(.obs)
    .evWt <- data.frame(
      id = 1,
      time = c(0, .obs[1:2], 6, .obs[3], 8, .obs[4:8]),
      amt = c(0, 0, 0, 100, 0, 0, rep(0, 5)),
      rate = c(0, 0, 0, -1, 0, 0, rep(0, 5)),
      evid = c(0, 0, 0, 1, 0, 0, rep(0, 5)),
      cmt = "depot",
      WT = c(70, 70, 70, 70, 80, 90, rep(90, 5))
    )
    .evWtDur <- .evWt
    .evWtDur$rate[.evWtDur$evid == 1] <- -2
    .cases <- list(
      rate = list(m = "rate(depot) <- r*(1 + 0.02*t)", ev = .evRate),
      dur = list(m = "dur(depot) <- 50/r*(1 + 0.02*t)", ev = .evDur),
      rateF = list(m = "rate(depot) <- r*(1 + 0.02*t)\nf(depot) <- fb*(1 + 0.05*t)", ev = .evRate),
      durF = list(m = "dur(depot) <- 50/r*(1 + 0.02*t)\nf(depot) <- fb*(1 + 0.05*t)", ev = .evDur),
      rateCov = list(m = "rate(depot) <- r*WT/70", ev = .evWt),
      rateCovRec = list(m = "rate(depot) <- r*WT/70\nf(depot) <- fb*WT/70", ev = .evWt, rec = TRUE),
      durCovRec = list(m = "dur(depot) <- 50/r*WT/70\nf(depot) <- fb*WT/70", ev = .evWtDur, rec = TRUE),
      addl = list(
        m = "rate(depot) <- r*(1 + 0.02*t)",
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -1, addl = 2, ii = 12) |> et(.obs)
      )
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$m)
      .p <- c(ka = 1.2, k = 0.2, r = 20)
      if (grepl("fb", .txt)) {
        .p <- c(.p, fb = 0.8)
      }
      .ev <- .cases[[.nm]]$ev
      .rec <- isTRUE(.cases[[.nm]]$rec)
      .fd <- .adjFd(.txt, .ev, .p, rateAtDoseTime = TRUE, durAtDoseTime = TRUE, doseAtRecord = .rec)
      # cvodesadj and liblsodaadj read dR/dtheta at the dose only with #2475
      for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          rateAtDoseTime = TRUE,
          durAtDoseTime = TRUE,
          doseAtRecord = .rec
        ))
        for (.n in names(.fd)) {
          expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .m, .n))
        }
      }
    }
  })
})
