rxTest({
  # The rxControl(ssReset = TRUE) reset keeps the first dose of an ss = 1 bolus,
  # so minSS = maxSS fixes the number of doses (rxode2#2891)
  .ii <- 24
  .t0 <- 240
  .solve <- function(m, ev, ...) {
    rxSolve(
      m,
      et(ev, .t0 + c(1, 5, 12)),
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame",
      ...
    )
  }
  .ss <- function(m, n, cmt = "depot", rate = 0, ss = 1, ...) {
    .e <- et(time = .t0, amt = 100, rate = rate, cmt = cmt, ss = ss, ii = .ii)
    .solve(m, .e, minSS = n, maxSS = n, ssReset = TRUE, ...)
  }
  .rep <- function(m, n, cmt = "depot", rate = 0) {
    .e <- et(time = .t0 - n * .ii, amt = 100, rate = rate, cmt = cmt, addl = n, ii = .ii)
    .solve(m, .e)
  }
  .mod <- function(...) {
    rxode2(paste(
      c(
        "ka <- 0.8",
        ...,
        "d/dt(depot) <- -ka * depot",
        "d/dt(central) <- ka * depot - central / 10"
      ),
      collapse = "\n"
    ))
  }

  test_that("ssReset = TRUE gives minSS = maxSS bolus doses", {
    for (.lag in c(0, 2)) {
      .m <- .mod(if (.lag > 0) paste0("alag(depot) <- ", .lag))
      for (.n in c(2, 3, 5)) {
        for (.s in 1:3) {
          expect_equal(.ss(.m, .n, ss = .s), .rep(.m, .n), tolerance = 1e-7)
        }
      }
      expect_equal(
        .ss(.m, 3, cmt = "central", method = "dop853"),
        .rep(.m, 3, cmt = "central"),
        tolerance = 1e-7
      )
    }
  })

  test_that("ssReset = TRUE keeps the first dose of a modeled dur() of 0", {
    for (.lag in c(0, 2)) {
      .m <- .mod("dur(depot) <- 0", if (.lag > 0) paste0("alag(depot) <- ", .lag))
      expect_equal(.ss(.m, 3, rate = -2), .rep(.m, 3, rate = -2), tolerance = 1e-7)
    }
  })

  test_that("ssReset = TRUE starts from the initial conditions, not the state", {
    .m <- .mod(NULL)
    .e <- et(time = .t0 - 30, amt = 500, cmt = "depot") |>
      et(time = .t0, amt = 100, cmt = "depot", ss = 1, ii = .ii)
    expect_equal(
      .solve(.m, .e, minSS = 2, maxSS = 2, ssReset = TRUE),
      .rep(.m, 2),
      tolerance = 1e-7
    )
  })

  test_that("ssReset = TRUE keeps the first dose's event sensitivities", {
    .m <- rxode2(
      "alag(depot) <- tl
       f(depot) <- fd
       d/dt(depot) <- -ka * depot
       d/dt(central) <- ka * depot - ke * central",
      calcSens = c("tl", "fd", "ke")
    )
    .p <- c(tl = 2, fd = 0.7, ke = 0.1, ka = 0.8)
    .e <- et(time = .t0, amt = 100, cmt = "depot", ss = 1, ii = .ii)
    .get <- function(reset) {
      .solve(.m, .e, params = .p, minSS = 2, maxSS = 2, ssReset = reset)
    }
    # nothing precedes the dose, so the reset changes nothing
    expect_equal(.get(TRUE), .get(FALSE), tolerance = 1e-8)
  })
})
