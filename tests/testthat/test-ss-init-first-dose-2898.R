rxTest({
  # a state(0) <- expression is evaluated again at a steady-state bolus, after
  # the first dose has been given (rxode2#2898)
  .mod <- function(ini, ...) {
    rxode2(paste(c("a0 <- 50 * b", ini, "d/dt(depot) <- -0.02 * depot"), collapse = "\n"), ...)
  }
  .solve <- function(m, ev, ...) {
    rxSolve(m, ev, c(b = 1), atol = 1e-10, rtol = 1e-10, returnType = "data.frame", ...)
  }
  .ss <- function(ss, time = 0) {
    et(time = time, amt = 100, cmt = "depot", ss = ss, ii = 24) |> et(time + 5)
  }

  test_that("an expression x(0) keeps the first dose of a steady-state bolus", {
    .m1 <- .mod("depot(0) <- 50")
    .m2 <- .mod("depot(0) <- a0")
    for (.ss in 1:2) {
      for (.n in c(2, 3)) {
        expect_equal(
          .solve(.m2, .ss(.ss), minSS = .n, maxSS = .n)$depot,
          .solve(.m1, .ss(.ss), minSS = .n, maxSS = .n)$depot,
          tolerance = 1e-7
        )
      }
    }
    # x(0) restarts the state, then come the three doses
    expect_equal(
      .solve(.m2, .ss(1, 30), minSS = 3, maxSS = 3)$depot,
      .solve(.m2, .ss(1), minSS = 3, maxSS = 3)$depot,
      tolerance = 1e-7
    )
  })

  test_that("an expression x(0) keeps the first dose's event sensitivities", {
    .m <- rxode2(
      "a0 <- 50 * b
       f(depot) <- fd
       alag(depot) <- tl
       depot(0) <- a0
       d/dt(depot) <- -ka * depot
       d/dt(central) <- ka * depot - 0.1 * central",
      calcSens = c("b", "fd")
    )
    .p <- c(b = 1, fd = 0.7, tl = 1, ka = 0.02)
    .e <- et(time = 30, amt = 100, cmt = "depot", ss = 1, ii = 24) |> et(c(33, 40))
    .get <- function(p) {
      rxSolve(.m, .e, p, minSS = 3, maxSS = 3, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    }
    .s <- .get(.p)
    for (.n in c("b", "fd")) {
      .h <- 1e-5 * .p[[.n]]
      .u <- .d <- .p
      .u[.n] <- .u[.n] + .h
      .d[.n] <- .d[.n] - .h
      for (.st in c("depot", "central")) {
        expect_equal(
          .s[[paste0("rx__sens_", .st, "_BY_", .n, "__")]],
          (.get(.u)[[.st]] - .get(.d)[[.st]]) / (2 * .h),
          tolerance = 1e-5,
          info = paste(.n, .st)
        )
      }
    }
  })
})
