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

  test_that("ros4 and ros4s do not step over a pulse that hmax resolves", {
    .txt <- "d/dt(x) = p*exp(-10000*(t-0.4)^2)"
    .ref <- sqrt(pi) / 100
    .a <- .grad(.txt, c(0, 1), 1, "ros4s", hmax = 0.001, tol = 1e-9)
    expect_equal(.a$x[2], .ref, tolerance = 1e-6)
    expect_equal(.a$rx__sens_x_BY_p__[2], .ref, tolerance = 1e-6)
    .m <- rxode2(.txt)
    .r <- rxSolve(.m, c(p = 1), et(c(0, 1)), method = "ros4", hmax = 0.001, atol = 1e-9, rtol = 1e-9)
    expect_equal(.r$x[2], .ref, tolerance = 1e-6)
  })

  test_that("ros4s differentiates the df/dt difference ros4 takes", {
    # a switch at the start: the difference at time 0 is part of the step
    .a <- .grad("d/dt(x) = p*(t>0)", c(0, 1e-4), 0, "ros4s", tol = 1e-8)
    expect_equal(.a$rx__sens_x_BY_p__[2], 1e-4, tolerance = 1e-3)
  })

  test_that("a failure of liblsodaadj's displaced solve does not fail the solve", {
    # at rest at 0; a displaced start beyond the unstable equilibrium 1e-6 blows up
    .a <- .grad("d/dt(x) = p-x+1e6*x*x", c(0, 1), 0, "liblsodaadj", hmin = 1e-6, maxsteps = 500, tol = 1e-8)
    expect_equal(.a$x, c(0, 0))
    expect_equal(.a$rx__sens_x_BY_p__[2], 1 - exp(-1), tolerance = 0.02)
  })

  test_that("a parameter at 0 with a Jacobian companion: the forcing is in the error test", {
    .x <- .rxAdjointExpand("d/dt(x) = p*sin(10*t)\n", "p", slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .ev <- as.data.frame(et(c(0, 1)))
    .ev$id <- 1L
    .r <- .rxAdjointSeeded(
      .m,
      c(p = 0),
      .ev,
      NULL,
      .x$np,
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(matrix(c(0, 1), 2, 1))),
      jac = .jac
    )
    expect_equal(.r$grad[[1]][[1]][1, 1], (1 - cos(10)) / 10, tolerance = 1e-8, ignore_attr = TRUE)
  })
})
