rxTest({
  # A lagged steady-state dose whose modeled dur() is 0 is a bolus, and gives as
  # many doses as a plain lagged bolus (rxode2#2891)
  .ii <- 24
  .t0 <- 240
  .tobs <- .t0 + c(0, 1, 5, 12)
  .ode <- "
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - central / 10
  "
  .mod <- function(dur, lag, body = .ode) {
    rxode2(paste0("ka <- 0.8\nalag(depot) <- ", lag, "\n", dur, "\n", body))
  }
  .solve <- function(m, ev, ...) {
    rxSolve(
      m,
      et(ev, .tobs),
      atol = 1e-10,
      rtol = 1e-10,
      returnType = "data.frame",
      ...
    )
  }
  # n doses fixed with minSS = maxSS
  .ss <- function(m, n, rate = -2, ss = 1, ...) {
    .e <- et(time = .t0, amt = 100, rate = rate, cmt = "depot", ss = ss, ii = .ii)
    .solve(m, .e, minSS = n, maxSS = n, ...)$central
  }
  # n doses before the one at .t0
  .rep <- function(m, n) {
    .e <- et(time = .t0 - n * .ii, amt = 100, rate = -2, cmt = "depot", addl = n, ii = .ii)
    .solve(m, .e)$central
  }

  test_that("a lagged modeled dur() of 0 gives minSS = maxSS doses", {
    for (.dur in c("dur(depot) <- 0", "dur(depot) <- 0 * central")) {
      .m <- .mod(.dur, 2)
      for (.n in c(2, 3, 5)) {
        for (.s in 1:3) {
          expect_equal(.ss(.m, .n, ss = .s), .rep(.m, .n), tolerance = 1e-7)
        }
      }
      expect_equal(.ss(.m, 3, method = "dop853"), .rep(.m, 3), tolerance = 1e-7)
      # the starting state is reset before the first dose
      expect_equal(.ss(.m, 3, ssReset = TRUE), .rep(.m, 3), tolerance = 1e-7)
    }
  })

  test_that("a lagged modeled dur() of 0 matches a plain lagged bolus", {
    for (.lag in c(2, 24, 30, 50)) {
      .m <- .mod("dur(depot) <- 0", .lag)
      .p <- .mod("", .lag)
      for (.s in 1:3) {
        expect_equal(.ss(.m, 3, ss = .s), .ss(.p, 3, rate = 0, ss = .s), tolerance = 1e-7)
      }
    }
  })

  test_that("a lagged modeled dur() of 0 counts its doses with linCmt()", {
    .lin <- "cl <- 1\nv <- 10\ncp <- linCmt(cl, v, ka)"
    .m <- .mod("dur(depot) <- 0", 2, .lin)
    .get <- function(ev, ...) .solve(.m, ev, ...)$cp
    for (.n in c(2, 3)) {
      .s <- et(time = .t0, amt = 100, rate = -2, cmt = "depot", ss = 1, ii = .ii)
      .r <- et(time = .t0 - .n * .ii, amt = 100, rate = -2, cmt = "depot", addl = .n, ii = .ii)
      expect_equal(.get(.s, minSS = .n, maxSS = .n), .get(.r), tolerance = 1e-7)
    }
  })
})
