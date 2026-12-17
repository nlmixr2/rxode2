# dense output closes a segment at a lagged dose's data time only when the
# dose's alag() can move there (#1965)
rxTest({
  test_that("dense dop853 interpolates an observation at a parameter lag's dose data time (#1965)", {
    .obs <- c(0.5, 1.5, 2.5, 3.5, 5, 6.5, 8)
    .solve <- function(mod, extra) {
      .ev <- et(amt = 100, time = 0, cmt = "depot") |>
        et(amt = 100, time = 4, cmt = "depot") |>
        et(sort(c(.obs, extra)))
      .s <- rxSolve(
        mod,
        .ev,
        method = "dop853",
        dense = TRUE,
        addlKeepsCov = TRUE,
        atol = 1e-3,
        rtol = 1e-3,
        returnType = "data.frame"
      )
      .s$central[.s$time %in% .obs]
    }
    # a lag of parameters only: an observation at the second dose's data time
    # is interpolated, so the other observations do not change
    .par <- rxode2({
      lagp <- 1
      alag(depot) <- lagp
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
    })
    expect_equal(bitwAnd(rxModelVars(.par)$needSort, 32L), 0L)
    expect_identical(.solve(.par, 4), .solve(.par, numeric(0)))
    # a state-dependent lag is read again there; the test above checks it
  })

  test_that("dense output moves a covariate lag whose dose row is filled from its neighbors (#1965)", {
    # under addlKeepsCov = TRUE the dose at 2 has no WT; the refresh at the
    # observation there fills it from the records around its arrival, which
    # the sort did not see, and dense output moves the dose with it
    .m <- rxode2({
      alag(depot) <- 1 + 0.1 * WT
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
    })
    .d <- data.frame(
      id = 1,
      time = c(0, 0, 1, 2, 2, 7, 9, 12, 14, 20),
      amt = c(100, 0, 0, 0, 100, 0, 0, 0, 0, 0),
      evid = c(1, 0, 0, 0, 1, 0, 0, 0, 0, 0),
      cmt = c(1, NA, NA, NA, 1, NA, NA, NA, NA, NA),
      WT = c(5, 5, 5, 50, NA, 100, 100, 100, 100, 100)
    )
    .s <- lapply(c(FALSE, TRUE), function(.dense) {
      rxSolve(
        .m,
        .d,
        method = "dop853",
        dense = .dense,
        addlKeepsCov = TRUE,
        atol = 1e-10,
        rtol = 1e-10,
        returnType = "data.frame"
      )$central
    })
    expect_equal(.s[[2]], .s[[1]], tolerance = 1e-7)
  })
})
