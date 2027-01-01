# With addlKeepsCov a covariate step moves with a lagged dose: its jump in the forward sensitivities.
rxTest({
  .ev <- data.frame(time = c(0, 1, 3), evid = c(0, 1, 0), amt = c(0, 1, 0), wt = c(1, 3, 3))
  .slv <- function(txt, p, ev, how = "locf", three = FALSE, st = "a", ...) {
    .m <- rxode2(txt, calcSens = "p", calcSens2 = "p", calcSens3 = if (three) "p")
    .s <- rxSolve(
      .m,
      c(p = p),
      ev,
      addlKeepsCov = TRUE,
      covsInterpolation = how,
      atol = 1e-12,
      rtol = 1e-12,
      returnType = "data.frame",
      ...
    )
    list(
      a = .s[[st]],
      s1 = .s[[paste0("rx__sens_", st, "_BY_p__")]],
      s2 = .s[[paste0("rx__sens_", st, "_BY_p_BY_p__")]]
    )
  }

  test_that("the covariate step of a lagged dose is no other jump", {
    skip_on_cran()
    # a switch at a fixed time where the dose lands
    .s <- .slv("alag(a) = p\nd/dt(a) = (t > 1)", 1, et(amt = 1) |> et(c(0.5, 2)))
    expect_equal(c(.s$a[2], .s$s1[2], .s$s2[2]), c(2, 0, 0), tolerance = 1e-6)
    # a(3) = 2.125 - p^2/2: the right-hand side is the same on both sides of the step, its time derivative is not
    .ev$wt <- c(0, 1, 1)
    .s <- .slv("alag(a) = 0.5 + p\nd/dt(a) = wt*(t - 1.5)", 0, .ev)
    expect_equal(c(.s$a[2], .s$s1[2], .s$s2[2]), c(2.125, 0, -1), tolerance = 1e-6)
  })

  test_that("a covariate step beside an interpolated covariate that changes elsewhere", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 3, 4, 5), evid = c(0, 1, 0, 0, 0), amt = c(0, 1, 0, 0, 0))
    .e$wt <- c(1, 3, 3, 3, 3)
    .e$z <- c(2, 2, 2, 2, 7)
    .s <- .slv("param(wt, z, p)\nlocf(wt)\nlinear(z)\nalag(a) = 0.5 + p\nd/dt(a) = wt + z", 0, .e)
    expect_equal(c(.s$s1[2], .s$s2[2]), c(-2, 0), tolerance = 1e-6)
  })

  test_that("a covariate step with a right-hand side that reads the time", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 1.9, 3, 4), evid = c(0, 1, 0, 0, 0), amt = c(0, 1, 0, 0, 0), wt = c(1, 3, 2, 2, 5))
    .h <- 1e-5
    for (.how in c("locf", "nocb", "midpoint")) {
      for (.r in c("t", "tad0()")) {
        .f <- function(p) .slv(paste0("alag(a) = 0.5 + p\nd/dt(a) = -a*wt*(1 + 0.1*", .r, ")"), p, .e, .how)
        .s <- .f(0.1)
        .u <- .f(0.1 + .h)
        .d <- .f(0.1 - .h)
        expect_equal(.s$s1, (.u$a - .d$a) / (2 * .h), tolerance = 1e-6, info = paste(.how, .r))
        expect_equal(.s$s2, (.u$s1 - .d$s1) / (2 * .h), tolerance = 1e-6, info = paste(.how, .r))
      }
    }
  })

  test_that("an output at the arrival has the sensitivities from before the covariate step", {
    skip_on_cran()
    .e <- data.frame(time = c(0, 1, 1.5, 3), evid = c(0, 1, 0, 0), amt = c(0, 1, 0, 0), wt = c(1, 3, 3, 3), cmt = "a")
    .s <- .slv("alag(a) = 0.5 + p\nd/dt(a) = 0\nd/dt(b) = wt", 0, .e, st = "b")
    expect_equal(.s$s1, c(0, 0, -2), tolerance = 1e-6)
  })

  test_that("what the covariate step does not support fails the solve", {
    skip_on_cran()
    # the slope after the dose matters, but not at a = 2
    .ev$wt <- c(0, 0, 2)
    expect_error(
      suppressWarnings(.slv("alag(a) = 0.5 + p\nd/dt(a) = (a - 2)*wt", 0, .ev, "linear")),
      "could not solve"
    )
    # third order, also when only the third derivative of the lag is not 0
    .ev$wt <- c(1, 3, 3)
    for (.lag in c("0.5 + p", "0.5 + p^3")) {
      .txt <- paste0("alag(a) = ", .lag, "\nd/dt(a) = wt")
      expect_error(suppressWarnings(.slv(.txt, 0, .ev, three = TRUE)), "could not solve")
    }
    .ev$wt <- 2
    expect_equal(.slv("alag(a) = 0.5 + p\nd/dt(a) = wt", 0, .ev, three = TRUE)$s1[2], 0, tolerance = 1e-6)
    # also when the step is 0 at these parameters, but not its derivatives
    .e <- data.frame(time = c(0, 1, 3), evid = c(0, 1, 0), amt = c(0, 1, 0), wt = c(0, 1, 1), cmt = "a")
    .txt <- "alag(a) = 1 + p\nd/dt(a) = 0\nd/dt(b) = p^2*wt"
    expect_error(suppressWarnings(.slv(.txt, 0, .e, three = TRUE, st = "b")), "could not solve")
  })
})
