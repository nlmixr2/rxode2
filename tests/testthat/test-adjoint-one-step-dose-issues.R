rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # Gradients of the one-step discrete adjoint engines against Richardson central
  # differences of a tight dop853 solve of the same model.
  .osTxt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .osP <- c(ka = 1.2, k = 0.2)
  .osObs <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 30, 40)
  .osMethods <- c("dop853s", "ros4s", "radauiia5s")

  .osGrad <- function(txt, ev, p, method) {
    rxSolveAdjointRk4(
      txt,
      ev,
      params = p,
      calcSens = names(p),
      method = method,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 50000
    )
  }

  .osCheck <- function(txt, ev, p, label, tol = 1e-6, methods = .osMethods) {
    .fd <- .adjFd(txt, ev, p)
    for (.meth in methods) {
      .a <- .osGrad(txt, ev, p, .meth)
      for (.cn in names(.fd)) {
        expect_lt(
          max(abs(.a[[.cn]] - .fd[[.cn]])) / max(abs(.fd[[.cn]]), 1),
          tol,
          label = paste(label, .meth, .cn)
        )
      }
    }
  }

  # a bolus at a nonzero time reads dF/dtheta of a time-dependent f() at the dose
  # time, not at the first step
  test_that("a bolus into a time-dependent f() at a nonzero time (#2265)", {
    .txt <- paste0(.osTxt, "\nf(depot) <- expit(tf + 0.01*t)")
    .p <- c(ka = 1.2, k = 0.2, tf = 0.4)
    .ev <- et(amt = 100, cmt = "depot", time = 6) |> et(.osObs)
    .osCheck(.txt, .ev, .p, "f(t) bolus")
    .ev <- et(amt = 100, cmt = "depot") |>
      et(amt = 60, cmt = "depot", time = 9) |>
      et(.osObs)
    .osCheck(.txt, .ev, .p, "f(t) two boluses")
  })
})
