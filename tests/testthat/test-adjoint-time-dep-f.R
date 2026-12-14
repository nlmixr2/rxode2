rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A modeled f() that reads t: each dose's dF/dtheta is read at its own time (#2265).
  test_that("one-step adjoint: a time-dependent f() at a bolus, replace or multiply matches central differences", {
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\n"
    .p <- c(ka = 1.2, k = 0.2, tf = 0.4)
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .cases <- list(
      bolus = list(
        f = "f(depot) <- expit(tf + 0.01*t)",
        ev = et(amt = 100, cmt = "depot", time = 6) |> et(.obs)
      ),
      twoBoluses = list(
        f = "f(depot) <- expit(tf + 0.01*t)",
        ev = et(amt = 100, cmt = "depot") |> et(amt = 50, time = 6, cmt = "depot") |> et(.obs)
      ),
      replace = list(
        f = "f(center) <- expit(tf + 0.05*t)",
        ev = et(amt = 100, cmt = "depot") |> et(amt = 7, time = 6, cmt = "center", evid = 5) |> et(.obs)
      ),
      multiply = list(
        f = "f(center) <- expit(tf + 0.05*t)",
        ev = et(amt = 100, cmt = "depot") |> et(amt = 0.5, time = 6, cmt = "center", evid = 6) |> et(.obs)
      )
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$f)
      .ev <- .cases[[.nm]]$ev
      .fd <- .adjFd(.txt, .ev, .p)
      for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10
        ))
        for (.n in names(.fd)) {
          expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .m, .n))
        }
      }
    }
  })

  # An infusion window reads its dF/dtheta and dR/dtheta at its own start (#2265).
  test_that("one-step adjoint: a time-dependent f() or rate() at an infusion matches central differences", {
    .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- expit(tf + 0.05*t)\n"
    .p <- c(ka = 1.2, k = 0.2, tf = 0.4, r = 20)
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .cases <- list(
      rate = list(m = "", ev = et(amt = 100, cmt = "depot", time = 6, rate = 20) |> et(.obs)),
      dur = list(m = "", ev = et(amt = 100, cmt = "depot", time = 6, dur = 3) |> et(.obs)),
      twoWindows = list(
        m = "",
        ev = et(amt = 100, cmt = "depot", rate = 20) |> et(amt = 50, cmt = "depot", time = 6, dur = 3) |> et(.obs)
      ),
      modeledRate = list(
        m = "rate(depot) <- r*(1 + 0.02*t)",
        ev = et(amt = 100, cmt = "depot", rate = -1) |> et(amt = 60, cmt = "depot", time = 12, rate = -1) |> et(.obs)
      ),
      modeledDur = list(
        m = "dur(depot) <- 50/r*(1 + 0.02*t)",
        ev = et(amt = 100, cmt = "depot", time = 6, rate = -2) |> et(.obs)
      )
    )
    for (.nm in names(.cases)) {
      .txt <- paste0(.base, .cases[[.nm]]$m)
      .pp <- if (.cases[[.nm]]$m == "") .p[1:3] else .p
      .ev <- .cases[[.nm]]$ev
      .fd <- .adjFd(.txt, .ev, .pp, rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .pp,
          calcSens = names(.pp),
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

  # The earlier periods' infusions an ss = 1 infusion longer than ii carries in read
  # f() at the ss dose's time (#2265).
  test_that("one-step adjoint: a time-dependent f() at an ss = 1 rate infusion longer than ii matches central differences", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- expit(tf + 0.05*t)"
    .p <- c(ka = 1.2, k = 0.2, tf = 0.4)
    .ev <- et(amt = 100, cmt = "depot", ii = 6, ss = 1, rate = 8) |> et(c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40))
    .fd <- .adjFd(.txt, .ev, .p)
    for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
      .a <- as.data.frame(rxSolveAdjointRk4(
        .txt,
        .ev,
        params = .p,
        calcSens = names(.p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      ))
      for (.n in names(.fd)) {
        expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.m, .n))
      }
    }
  })

  # An ss = 1 period reads its dose's dF/dtheta at the dose record's time (#2265).
  test_that("one-step adjoint: a time-dependent f() at an ss = 1 dose after time 0 matches central differences", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- expit(tf + 0.01*t)"
    .p <- c(ka = 1.2, k = 0.2, tf = 0.4)
    .obs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
    .evs <- list(
      interiorBolus = et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ii = 12, ss = 1) |>
        et(.obs),
      firstBolus = et(amt = 100, cmt = "depot", time = 6, ii = 12, ss = 1, addl = 2) |> et(.obs),
      interiorDur = et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ii = 12, ss = 1, dur = 2) |>
        et(.obs),
      interiorRate = et(amt = 50, cmt = "depot") |>
        et(amt = 100, cmt = "depot", time = 6, ii = 12, ss = 1, rate = 40) |>
        et(.obs)
    )
    for (.nm in names(.evs)) {
      .ev <- .evs[[.nm]]
      .fd <- .adjFd(.txt, .ev, .p)
      for (.m in c("rk4s", "dop853s", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .a <- as.data.frame(rxSolveAdjointRk4(
          .txt,
          .ev,
          params = .p,
          calcSens = names(.p),
          method = .m,
          atol = 1e-10,
          rtol = 1e-10,
          ssAtol = 1e-13,
          ssRtol = 1e-13,
          maxSS = 50000
        ))
        for (.n in names(.fd)) {
          expect_equal(.a[[.n]], .fd[[.n]], tolerance = 1e-6, label = paste(.nm, .m, .n))
        }
      }
    }
  })
})
