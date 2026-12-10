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
})
