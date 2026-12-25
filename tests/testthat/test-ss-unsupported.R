rxTest({
  # An unsupported steady-state request is not silently a plain dose
  # (#1867, #1728).
  .m <- rxode2({
    d/dt(central) <- -0.1 * central
  })
  .ssData <- function(ss, ii, amt = 100, rate = 0) {
    data.frame(
      id = 1,
      time = c(0, 0, 1),
      evid = c(0, 1, 0),
      amt = c(0, amt, 0),
      rate = c(0, rate, 0),
      cmt = 1,
      ss = c(0, ss, 0),
      ii = c(0, ii, 0)
    )
  }
  .central1 <- function(d) {
    .s <- rxSolve(.m, d, returnType = "data.frame")
    .s$central[.s$time == 1]
  }

  test_that("an 'ss' other than 0, 1, 2 or 3 warns with its rows", {
    for (.ss in c(4L, 5L, 99L)) {
      expect_warning(
        .v <- .central1(.ssData(.ss, 12)),
        "'ss' other than 0, 1, 2 or 3 is not supported.*\nrows: 2"
      )
      expect_equal(.v, 100 * exp(-0.1), tolerance = 1e-5)
    }
  })

  test_that("a steady state with ii = 0 that is not a constant infusion warns", {
    for (.ss in 1:3) {
      expect_warning(
        .central1(.ssData(.ss, 0)),
        "steady state with 'ii' 0 needs 'amt' 0.*\nrows: 2"
      )
    }
    expect_warning(
      .central1(.ssData(1, 0, amt = 100, rate = 10)),
      "steady state with 'ii' 0"
    )
  })

  test_that("supported steady states and evid 2 rows do not warn", {
    expect_no_warning(.central1(.ssData(0, 0)))
    expect_no_warning(.central1(.ssData(NA, 0)))
    expect_no_warning(.central1(.ssData(1, 12)))
    expect_no_warning(.central1(.ssData(2, 12)))
    expect_no_warning(.central1(.ssData(3, 12)))
    expect_no_warning(.central1(.ssData(3, 0, amt = 0, rate = 10)))
    expect_no_warning(.central1(.ssData(1, 0, amt = 0, rate = 10)))
    .obs <- .ssData(0, 0)
    .obs$ss <- 99
    .obs <- .obs[-2, ]
    expect_no_warning(.central1(.obs))
  })

  test_that("an unsupported steady state pushed by evid_() errs", {
    .push <- function(ss, ii) {
      rxode2(sprintf(
        "d/dt(central) <- -0.1*central\nif (t < 1e-8) evid_(0, 1, 100, 1, 0, %d, 0, %d)",
        ii, ss
      ))
    }
    .ev <- et(c(0, 1))
    expect_error(rxSolve(.push(2, 0), .ev), "evid_\\(\\) steady state needs")
    expect_error(rxSolve(.push(1, 0), .ev), "evid_\\(\\) steady state needs")
    .s <- rxSolve(.push(1, 12), .ev)
    expect_equal(.s$central[.s$time == 1], 100 * exp(-0.1) / (1 - exp(-1.2)), tolerance = 1e-4)
  })
})
