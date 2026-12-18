rxTest({
  # A steady-state modeled rate() reading a state: the infusion pushed after the
  # cycles stops with the rate its start added, so the solve after the dose is
  # the steady-state cycle and the infusion ends (#2636)
  .t0 <- 721
  .ii <- 24

  .mod <- function(lag = NULL, sens = FALSE) {
    .txt <- paste0(
      "ka <- 0.8\nrate(depot) <- 10 + 0.1*central\n",
      if (!is.null(lag)) paste0("alag(depot) <- ", lag, "\n"),
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
    if (sens) rxode2(.txt, calcSens = "ka") else rxode2(.txt)
  }

  .solve <- function(m, ...) {
    as.data.frame(rxSolve(
      m,
      et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = .ii) |>
        et(c(.t0, .t0 + .ii, .t0 + 10 * .ii)),
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      maxSS = 10000L,
      ...
    ))
  }

  .expectPeriodic <- function(s, cols, label) {
    for (.c in cols) {
      expect_equal(s[[.c]][2], s[[.c]][1], tolerance = 1e-6, label = paste(label, .c))
    }
    expect_equal(s$depot[3], 0, tolerance = 1e-6, label = paste(label, "depot after"))
  }

  test_that("the reproducer's infusion ends", {
    .m <- .mod()
    .s <- rxSolve(
      .m,
      et(time = .t0, amt = 100, rate = -1, cmt = "depot", ss = 1, ii = .ii) |>
        et(.t0 + seq(0.13, 24, 0.37)),
      rateAtDoseTime = TRUE
    )
    expect_lt(min(.s$depot), 1e-3)
  })

  test_that("a steady-state modeled rate() reading a state stops at its own rate", {
    # lag: none, one window split by the dose (lag + dur < ii, lag > ii - dur),
    # longer than ii, a multiple of ii
    for (.lag in list(NULL, 2, 23, 30, 24)) {
      .m <- .mod(.lag)
      for (.method in c("liblsoda", "lsoda", "dop853")) {
        for (.rad in c(TRUE, FALSE)) {
          .s <- .solve(.m, method = .method, rateAtDoseTime = .rad)
          .label <- paste("lag", format(.lag), .method, .rad)
          .expectPeriodic(.s, c("depot", "central"), .label)
        }
      }
    }
  })

  test_that("event sensitivities: the steady-state modeled rate() stops at its own rate", {
    for (.lag in list(NULL, 23)) {
      .s <- .solve(.mod(.lag, sens = TRUE))
      .cols <- grep("^(depot|central|rx__sens_)", names(.s), value = TRUE)
      expect_true(any(grepl("^rx__sens_", .cols)))
      .expectPeriodic(.s, .cols, paste("sens lag", format(.lag)))
    }
  })
})
