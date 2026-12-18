rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # A switched-off compartment has d/dt = 0, so its row of df/dy is zero.  The
  # frozen Jacobian of a Rosenbrock step must be exact or the step loses its order.
  test_that("plain ros4 is accurate on a model with an off compartment", {
    .m <- rxode2("
d/dt(central) <- -(cl/v)*central - (q/v)*central + (q/vp)*periph
d/dt(periph) <- (q/v)*central*exp(-0.1*t) - (q/vp)*periph")
    .p <- c(cl = 1.1, v = 5, q = 0.8, vp = 7)
    .rec <- function(e, t, cmt) e |> et(time = t, amt = 0, evid = 2, cmt = cmt)
    .ev <- et(amt = 100, cmt = "central") |>
      .rec(3, "-periph") |>
      .rec(6, "periph") |>
      et(c(0.5, 1, 2, 3.5, 4, 5, 5.5, 8, 10, 12))
    .s <- function(meth, tol) {
      as.data.frame(rxSolve(.m, .ev, .p, method = meth, atol = tol, rtol = tol))
    }
    .ref <- .s("liblsoda", 1e-12)
    .r <- .s("ros4", 1e-8)
    .err <- function(v) max(abs(.r[[v]] - .ref[[v]]) / pmax(1, abs(.ref[[v]])))
    expect_lt(.err("central"), 5e-8)
    expect_lt(.err("periph"), 5e-8)
  })
})
