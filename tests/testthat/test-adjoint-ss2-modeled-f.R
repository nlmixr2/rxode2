rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An ss = 2 bolus into a compartment with a modeled f(): the added state is the peak of the dose's regimen, peak = F amt + Phi(peak), so the
  # period is recorded with F * amt and the dose's bioavailability enters the added state's sensitivity at every power of the period map.
  .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- expit(tf)"
  .p <- c(ka = 1.2, k = 0.2, tf = 0.4)
  .ev <- et(amt = 50, cmt = "depot") |>
    et(amt = 100, cmt = "depot", time = 6, ss = 2, ii = 24) |>
    et(c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1))

  .check <- function(.txt, .ev) {
    .ref <- .adjFd(.txt, .ev, .p)
    for (.m in c("rk4s", "ros4s", "radauiia5s", "dop853s", "dop853s+ros4s")) {
      .a <- rxSolveAdjointRk4(
        .txt,
        .ev,
        params = .p,
        calcSens = names(.p),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        hmin = if (.m == "rk4s") 0.001 else 0,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      for (.cn in names(.ref)) {
        expect_lt(max(abs(.a[[.cn]] - .ref[[.cn]])), 1e-6, label = paste(.m, .cn))
      }
    }
  }

  test_that("an ss = 2 dose with a modeled f() matches central differences in every one-step driver", {
    .check(.txt, .ev)
  })

  test_that("an ss = 2 dose's f() is read at the dose's own time, as the forward steady state reads it", {
    .check(sub("expit(tf)", "expit(tf + 0.01*t)", .txt, fixed = TRUE), .ev)
  })
})
