rxTest({
  # A Rosenbrock step reads f at each stage's own time and adds the h^2 gamma_i df/dt term when the
  # right-hand side changes with time (a model reading t, or a changing linearly interpolated
  # covariate); ros43 (GRK4A) and ros6 (ROW6A) against a tight dop853 reference.  They agree to
  # ~1e-12; without the df/dt term ros43 is ~1.5e-7 off, so the bound is 1e-9.
  .p <- c(ka = 1.2, cl = 3, v = 30, wcl = 0.75)
  .obs <- c(1, 2, 4, 6, 8, 11, 13, 16, 24)
  .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", time = 12) |> et(.obs))
  .ev$id <- 1L
  .ev$WT <- 70 * (1 + 0.05 * .ev$time)
  .mods <- list(
    time = "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - cl*(1 + 0.05*t)^wcl/v*central",
    covariate = "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - cl*(WT/70)^wcl/v*central"
  )
  for (.nm in names(.mods)) {
    test_that(paste("ros43 and ros6 follow a right-hand side that changes with time,", .nm), {
      .m <- rxode2(.mods[[.nm]])
      .solve <- function(.meth, .tol) {
        as.data.frame(rxSolve(.m, .p, .ev, method = .meth, atol = .tol, rtol = .tol, covsInterpolation = "linear"))
      }
      .ref <- .solve("dop853", 1e-12)
      for (.meth in c("ros43", "ros6")) {
        .s <- .solve(.meth, 1e-10)
        for (.st in c("depot", "central")) {
          expect_lt(max(abs(.s[[.st]] - .ref[[.st]])) / max(abs(.ref[[.st]])), 1e-9, label = paste(.meth, .st))
        }
      }
    })
  }
})
