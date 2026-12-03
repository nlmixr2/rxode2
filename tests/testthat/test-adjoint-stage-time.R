rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The implicit and Rosenbrock drivers of the discrete adjoint evaluate each
  # stage at its own time (t + c_i h), and the Rosenbrock ones add the df/dt
  # term of a right-hand side that changes with time, as rxode2's ros4 does;
  # the transpose differentiates the same stages.  A linearly interpolated
  # covariate and a model reading t, per column against Richardson finite
  # differences.
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
  .obs <- c(1, 2, 4, 6, 8, 11, 13, 16, 24)
  # (two data doses: at an addl dose time a linearly interpolated covariate reads the previous
  # record's value, which also moves the plain solvers; that is a separate issue)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", time = 12) |> et(.obs))
  .ev$id <- 1L
  .ev$WT <- 70 * (1 + 0.05 * .ev$time)
  .cases <- list(
    covariate = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central",
    time = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(1 + 0.05*t)^wcl/exp(lv)*central"
  )
  for (.cn in names(.cases)) {
    for (.ip in c("locf", "linear")) {
      if (.cn == "time" && .ip == "locf") {
        next
      }
      test_that(paste("discrete adjoint: stiff stages read their own time,", .cn, .ip), {
        skip_on_cran()
        .txt <- .cases[[.cn]]
        .ref <- .adjFd(.txt, .ev, .p, covsInterpolation = .ip)
        .sc <- max(abs(unlist(.ref)))
        for (.m in c("ros4s", "ros43s", "ros6s", "radauiia5s", "sdirk43s", "dop853s+ros4s")) {
          .a <- rxSolveAdjointRk4(
            .txt,
            .ev,
            params = .p,
            calcSens = names(.p),
            method = .m,
            atol = 1e-10,
            rtol = 1e-10,
            covsInterpolation = .ip
          )
          for (.s in names(.ref)) {
            expect_lt(
              max(abs(.a[[.s]] - .ref[[.s]])) / max(abs(.ref[[.s]]), 1e-3 * .sc),
              1e-6,
              label = paste(.m, .s)
            )
          }
        }
      })
    }
  }
})
