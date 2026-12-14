rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The adjoint's delayed-state term is the exact transpose of the steps'
  # history lookups, so the error does not depend on the step size: the
  # default adaptive steps and a small step cap agree with the difference.
  .txt <- "d/dt(central) <- -k * delay(central, tau)"
  .p <- c(k = 0.3, tau = 2)
  .ev <- et(amt = 10, cmt = "central") |> et(seq(0.7, 15, by = 1.7))
  .m <- rxode2(.txt)
  .h <- 1e-6
  .pu <- .p
  .pd <- .p
  .pu["k"] <- .pu["k"] + .h
  .pd["k"] <- .pd["k"] - .h
  .truth <- (rxSolve(.m, .ev, params = .pu, method = "dop853", atol = 1e-13, rtol = 1e-13)$central -
    rxSolve(.m, .ev, params = .pd, method = "dop853", atol = 1e-13, rtol = 1e-13)$central) /
    (2 * .h)
  .adj <- rxode2(.rxAdjointExpand(.txt, "k")$text)
  .errAt <- function(meth, hmax) {
    .s <- as.data.frame(rxSolve(
      .adj,
      .ev,
      params = .p,
      method = meth,
      atol = 1e-10,
      rtol = 1e-10,
      hmax = hmax,
      hmin = if (meth == "rk4s" && hmax == 0) 0.01 else 0,
      cores = 1
    ))
    max(abs(.s$rx__sens_central_BY_k__ - .truth))
  }

  test_that("the one-step delay() adjoint is exact at every step size", {
    for (.meth in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
      for (.hmax in c(0, 0.1, 0.0125)) {
        expect_lt(.errAt(.meth, .hmax), 1e-4, label = paste(.meth, .hmax))
      }
    }
  })
})
