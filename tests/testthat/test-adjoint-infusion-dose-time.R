rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An infusion window's dR/dtheta and dF/dtheta are read at its dose, where the
  # forward solve reads rate()/dur()/f() (durAtDoseTime/rateAtDoseTime = TRUE), not
  # at the integrator step or backward time (#2475).
  .adjDoseTimeMethods <- c("cvodesadj", "liblsodaadj")

  test_that("a time-dependent modeled rate()/dur() or f() at an infusion matches Richardson differences", {
    skip_on_cran()
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
    .fT <- "f(depot) <- expit(tf + 0.05*t)\n"
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .cases <- list(
      modeledRate = list(
        m = "rate(depot) <- r*(1 + 0.02*t)",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", rate = -1) |> et(amt = 60, cmt = "depot", time = 12, rate = -1) |> et(.obs)
      ),
      # two windows into one compartment that overlap, each with its own dose's row
      modeledRateOverlap = list(
        m = "rate(depot) <- r*(1 + 0.05*t)",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 0, rate = -1) |>
          et(amt = 80, cmt = "depot", time = 2, rate = -1) |>
          et(c(1, 2.2, 3.5, 5.3, 7.4, 9.2, 12.3, 20.1))
      ),
      modeledDur = list(
        m = "dur(depot) <- 50/r*(1 + 0.02*t)",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -2) |> et(.obs)
      ),
      modeledDurNewind = list(
        m = "dur(depot) <- 50/r*(1 + 0.3*(newind > 1))",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -2) |> et(.obs)
      ),
      # the first record: newind == 1 at the dose, 2 at every later step
      modeledDurNewindFirst = list(
        m = "dur(depot) <- 50/r*(1 + 0.3*(newind > 1))",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 0, rate = -2) |> et(.obs)
      ),
      # a covariate whose value changes at a record tied with the dose: the dose's
      covTied = list(
        m = "dur(depot) <- 50/(r*x)",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = data.frame(
          id = 1,
          time = c(0, 6, 6, 10, 20),
          evid = c(0, 1, 0, 0, 0),
          amt = c(0, 100, 0, 0, 0),
          rate = c(0, -2, 0, 0, 0),
          cmt = "depot",
          x = c(1, 1, 5, 5, 5)
        )
      ),
      # the dose history (with this dose counted) as the forward solve read it
      modeledDurDosenum = list(
        m = "dur(depot) <- 50/r*(1 + 0.2*dosenum())",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 1, rate = -2) |>
          et(amt = 60, cmt = "depot", time = 12, rate = -2) |>
          et(.obs)
      ),
      modeledRateDosenum = list(
        m = "rate(depot) <- r*(1 + 0.2*dosenum())",
        p = c(ka = 1.2, k = 0.2, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 1, rate = -1) |>
          et(amt = 60, cmt = "depot", time = 12, rate = -1) |>
          et(.obs)
      ),
      modeledRateF = list(
        m = paste0(.fT, "rate(depot) <- r*(1 + 0.02*t)"),
        p = c(ka = 1.2, k = 0.2, tf = 0.4, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -1) |> et(.obs)
      ),
      modeledDurF = list(
        m = paste0(.fT, "dur(depot) <- 50/r*(1 + 0.02*t)"),
        p = c(ka = 1.2, k = 0.2, tf = 0.4, r = 20),
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -2) |> et(.obs)
      ),
      fixedRateF = list(
        m = .fT,
        p = c(ka = 1.2, k = 0.2, tf = 0.4),
        ev = et(amt = 100, cmt = "depot", time = 6, rate = 20) |> et(.obs)
      ),
      fixedDurF = list(
        m = .fT,
        p = c(ka = 1.2, k = 0.2, tf = 0.4),
        ev = et(amt = 100, cmt = "depot", time = 6, dur = 3) |> et(.obs)
      )
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$m)
      .p <- .cases[[.nm]]$p
      .ev <- .cases[[.nm]]$ev
      .fd <- .adjFd(.txt, .ev, .p, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      for (.m in .adjDoseTimeMethods) {
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          rateAtDoseTime = TRUE,
          durAtDoseTime = TRUE
        ))
        for (.n in names(.fd)) {
          expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .m, .n))
        }
      }
    }
  })
})
