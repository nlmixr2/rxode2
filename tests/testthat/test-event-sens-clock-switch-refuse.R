# What has no jump at a switch on the dose clock: the model warns or the solve fails (#3251).
rxTest({
  .slv <- function(m, p, ev, ...) {
    as.data.frame(rxSolve(m, p, ev, returnType = "data.frame", atol = 1e-12, rtol = 1e-12, ...))
  }
  # the solve fails with a message
  .fails <- function(m, p, ev, msg, ...) {
    .out <- capture.output(expect_error(suppressWarnings(.slv(m, p, ev, ...)), "could not solve"))
    expect_true(any(grepl(msg, .out, fixed = TRUE)))
  }

  test_that("a fixed switch on the dose clock that falls on a moving one fails the solve", {
    skip_on_cran()
    .m <- rxode2("d/dt(a) = (tad0() > p) + (tad0() > 1)", calcSens = "p")
    .fails(.m, c(p = 1), et(amt = 1) |> et(3), "falls at the same time and does not move with it")
    # and as close as the jump reads beside it
    .fails(.m, c(p = 1 + 4e-13), et(amt = 1) |> et(3), "falls at the same time and does not move with it")
    .s <- .slv(.m, c(p = 1.5), et(amt = 1) |> et(3))
    expect_equal(.s$rx__sens_a_BY_p__[nrow(.s)], -1, tolerance = 1e-7)
  })

  test_that("a threshold with a covariate that changes fails the solve, also when it passes its event", {
    skip_on_cran()
    .ev <- data.frame(time = c(0, 0.5, 1.5, 2), evid = c(1, 0, 0, 0), amt = c(1, 0, 0, 0), wt = c(3, 1, 1, 1))
    .m <- rxode2("d/dt(a) = (tad() > p*wt)", calcSens = "p")
    .fails(.m, c(p = 1), .ev, "a covariate in the modeled time that changes", covsInterpolation = "locf")
    # also when the covariate is 0 at the dose, so that the threshold does not move there
    .ev$wt <- c(0, 1, 1, 1)
    .m0 <- rxode2("d/dt(a) = (tad() > 1 + p*wt)", calcSens = "p")
    .fails(.m0, c(p = 1), .ev, "a covariate in the modeled time that changes", covsInterpolation = "locf")
    .ev$wt <- 1
    expect_equal(.slv(.m, c(p = 1), .ev, covsInterpolation = "locf")$rx__sens_a_BY_p__[3], -1, tolerance = 1e-7)
  })

  test_that("without a jump for the switch, the model warns", {
    skip_on_cran()
    # eventSens = "fd" keeps the smoothed step
    expect_warning(
      expect_warning(rxode2("d/dt(a) = tad0() > p", calcSens = "p", eventSens = "fd"), "no exact switch time"),
      "has no jump"
    )
    expect_warning(
      rxode2("alag(a) = p\nd/dt(a) = tad0() > 1", calcSens = "p", eventSens = "fd"),
      "has no jump"
    )
    # second order with delay(): the threshold is named as written
    expect_warning(
      rxode2("d/dt(a) = tad0() > p\nd/dt(b) = delay(a, 1)", calcSens = "p", calcSens2 = "p"),
      "tad0()>p",
      fixed = TRUE
    )
  })
})
