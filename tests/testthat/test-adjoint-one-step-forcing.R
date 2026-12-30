# The sensitivity in the error test of a recorded one-step solve sees the forcing by a parameter, also where the
# parameter (or the state it multiplies) is 0; ros4 and ros4s keep a user's hmax and share one df/dt difference.
rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .grad <- function(txt, t, p, method, ..., tol = 1e-10) {
    rxSolveAdjointRk4(txt, et(t), params = c(p = p), calcSens = "p", method = method, atol = tol, rtol = tol, ...)
  }

  test_that("a parameter at 0: a constant state still has a sensitivity that moves", {
    # d x(1) / dp = (1 - cos(10)) / 10
    for (.m in c("ros4s", "dop853s", "dop5s", "dop853s+ros4s")) {
      .a <- .grad("d/dt(x) = p*sin(10*t)", c(0, 1), 0, .m)
      expect_equal(.a$rx__sens_x_BY_p__[2], (1 - cos(10)) / 10, tolerance = 1e-8, label = .m)
    }
  })
})
