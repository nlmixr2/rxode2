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

  test_that("x(0) is set from the state before the first dose", {
    .ana <- function(x0, n) x0 * exp(-0.02 * ((n - 1) * 24 + 5)) + 100 * sum(exp(-0.02 * (24 * (seq_len(n) - 1) + 5)))
    # reads a state that has no x(0) of its own
    .m <- rxode2("depot(0) <- 50 * b + 0.5 * central\nd/dt(depot) <- -0.02 * depot\nd/dt(central) <- 0 * central")
    .e <- et(time = 0, amt = 40, cmt = "central") |>
      et(time = 30, amt = 100, cmt = "depot", ss = 1, ii = 24) |>
      et(35)
    expect_equal(.solve(.m, .e, minSS = 3, maxSS = 3)$depot, .ana(70, 4), tolerance = 1e-7)
    # reads the dosed state: without the dose in it
    .m <- rxode2("central(0) <- 0.5 * depot + 0 * b\nd/dt(depot) <- 0 * depot\nd/dt(central) <- 0 * central")
    .e <- et(time = 0, amt = 10, cmt = "depot") |>
      et(time = 30, amt = 100, cmt = "depot", ss = 1, ii = 24) |>
      et(35)
    expect_equal(.solve(.m, .e, minSS = 3, maxSS = 3)$central, 5, tolerance = 1e-7)
  })

  test_that("the lag jumps belong to the restarted state, with a fixed dose count and addl", {
    # x(0) on every state: a steady state dose at 30 equals one at 0
    .txt <- "f(depot) <- fd
      alag(depot) <- tl
      depot(0) <- 50 * b
      central(0) <- 3 * b * b
      d/dt(depot) <- -12 * depot / (30 + depot)
      d/dt(central) <- 12 * depot / (30 + depot) - 0.1 * central - 0.002 * central * central"
    .p <- c(b = 1.1, fd = 0.7, tl = 1)
    .m1 <- rxode2(.txt, calcSens = names(.p))
    .m2 <- rxode2(.txt, calcSens = names(.p), calcSens2 = names(.p))
    .get <- function(m, t0, ...) {
      .e <- et(time = t0, amt = 100, cmt = "depot", ss = 1, ii = 12, ...) |> et(t0 + c(3, 6, 10, 20))
      .r <- rxSolve(m, .e, .p, minSS = 2, maxSS = 2, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      # (b, b) of depot has no x(0) line of its own: its restart is rxode2#2977's
      .r[, names(.r) != "time" & !grepl("_BY_b_BY_b__", names(.r))]
    }
    for (.addl in c(0, 2)) {
      expect_equal(.get(.m1, 30, addl = .addl), .get(.m1, 0, addl = .addl), tolerance = 1e-7)
      expect_equal(.get(.m2, 30, addl = .addl), .get(.m2, 0, addl = .addl), tolerance = 1e-7)
    }
    # 1 and 4 threads
    .e <- et(time = 30, amt = 100, cmt = "depot", ss = 1, ii = 12) |>
      et(c(33, 40)) |>
      et(id = 1:40)
    .d <- data.frame(b = seq(0.5, 2, length.out = 40), fd = 0.7, tl = 1)
    .run <- function(n) {
      rxSolve(.m1, .e, .d, minSS = 2, maxSS = 2, cores = n, returnType = "data.frame")
    }
    expect_identical(.run(1L), .run(4L))
  })
})
