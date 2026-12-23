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

  # event sensitivities against central differences
  .fd <- function(m, ev, p, sts, ...) {
    .get <- function(q) {
      rxSolve(m, ev, q, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", ...)
    }
    .s <- .get(p)
    for (.n in names(p)[paste0("rx__sens_", sts[1], "_BY_", names(p), "__") %in% names(.s)]) {
      .h <- 1e-5 * p[[.n]]
      .u <- .d <- p
      .u[.n] <- .u[.n] + .h
      .d[.n] <- .d[.n] - .h
      .u <- .get(.u)
      .d <- .get(.d)
      for (.st in sts) {
        expect_equal(
          .s[[paste0("rx__sens_", .st, "_BY_", .n, "__")]],
          (.u[[.st]] - .d[[.st]]) / (2 * .h),
          tolerance = 2e-5,
          info = paste(.n, .st)
        )
      }
    }
    invisible(.s)
  }

  test_that("redoing the dose keeps the jumps of an earlier record at its time", {
    .m <- rxode2(
      "alag(b) <- tl
       a(0) <- 5 * k
       d/dt(a) <- -0.1 * a
       d/dt(b) <- -0.2 * b
       d/dt(c) <- 0.2 * b",
      calcSens = c("tl", "k")
    )
    # b arrives at 30, before the steady-state record of a
    .e <- et(time = 29, amt = 50, cmt = "b") |>
      et(time = 30, amt = 100, cmt = "a", ss = 1, ii = 12) |>
      et(c(33, 35))
    .s <- .fd(.m, .e, c(tl = 1, k = 1), c("a", "b"))
    # all of b's dose ends in c, whenever it arrives before 30 (central
    # differences cross the tie at tl = 1, so compare with 0)
    expect_equal(.s$rx__sens_c_BY_tl__, c(0, 0), tolerance = 1e-8)
  })

  test_that("ssReset = TRUE keeps the first dose with an expression x(0)", {
    .m <- .mod("depot(0) <- a0")
    expect_equal(
      .solve(.m, .ss(1), minSS = 3, maxSS = 3, ssReset = TRUE),
      .solve(.m, .ss(1), minSS = 3, maxSS = 3, ssReset = FALSE),
      tolerance = 1e-7
    )
  })

  test_that("a modeled dur() keeps its start jumps with an expression x(0)", {
    .m <- rxode2(
      "dur(depot) <- r
       alag(depot) <- tl
       central(0) <- 5 * b
       d/dt(depot) <- -ka * depot
       d/dt(central) <- ka * depot - 0.1 * central",
      calcSens = c("tl", "b")
    )
    .e <- et(time = 30, amt = 100, cmt = "depot", ss = 1, ii = 24, rate = -2) |>
      et(c(33, 40))
    .fd(.m, .e, c(tl = 1, b = 1, r = 3, ka = 0.3), c("depot", "central"))
  })

  test_that("the redone dose reads f() at its time when it moves with alag()", {
    # z(0) has drifted by the record, so x(0) is set there and the dose redone
    .m <- rxode2(
      "f(depot) <- 0.5 + 0.1 * t
       alag(depot) <- tl
       z(0) <- 5 * k
       d/dt(depot) <- -0.1 * depot
       d/dt(z) <- -z",
      calcSens = c("tl", "k")
    )
    .e <- et(time = 4, amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(c(8, 12))
    .fd(.m, .e, c(tl = 1, k = 1), "depot", ssAtDoseTime = FALSE, minSS = 1, maxSS = 1)
  })

  test_that("a linCmt() compartment with an expression x(0) keeps its dose under ssReset", {
    .solve <- function(x0, ...) {
      .m <- rxode2(paste0("cl <- 4; v <- 20; ka <- 1; depot(0) <- ", x0, "; cp <- linCmt()"))
      .e <- et(time = 0, amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(5)
      rxSolve(.m, .e, c(b = 1), minSS = 2, maxSS = 2, returnType = "data.frame", ...)$cp
    }
    for (.reset in c(FALSE, TRUE)) {
      expect_equal(.solve("50 * b", ssReset = .reset), .solve("50", ssReset = FALSE), tolerance = 1e-7)
    }
  })

  test_that("the lag jump of a moving dose starts from x(0), which does not move", {
    # x(0) reading a parameter, a state, and one that the dose does not go into
    for (.x0 in c("depot(0) <- 50 * b", "depot(0) <- 5 * b + 0.3 * z", "z(0) <- 5 * b")) {
      .m <- rxode2(paste0(
        "alag(depot) <- tl\n", .x0, "\nd/dt(depot) <- 2 - ka * depot + 0 * b\n",
        "d/dt(z) <- 0.1 * depot - 0.3 * z + 1"
      ), calcSens = "tl")
      .e <- et(time = 4, amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(c(8, 17))
      .fd(
        .m,
        .e,
        c(tl = 1, b = 1, ka = 0.2),
        c("depot", "z"),
        ssAtDoseTime = FALSE,
        minSS = 2,
        maxSS = 2,
        ssReset = TRUE
      )
    }
    # ssReset = FALSE, where x(0) sets the only state that depends on the lag
    .m <- rxode2("alag(depot) <- tl\ndepot(0) <- 50 * b\nd/dt(depot) <- -ka * depot + 0 * b",
                 calcSens = c("tl", "b"))
    .e <- et(time = 4, amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(8)
    .fd(.m, .e, c(tl = 1, b = 1, ka = 0.2), "depot", ssAtDoseTime = FALSE, minSS = 1, maxSS = 1, ssReset = FALSE)
  })

  test_that("the dose given again after ssReset has no jump from the state before", {
    # a constant x(0), which gives the reset state a right-hand side
    .m <- rxode2("alag(depot) <- tl\ndepot(0) <- 50\nd/dt(depot) <- -ka * depot", calcSens = "tl")
    .e <- et(time = 4, amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(8)
    .fd(.m, .e, c(tl = 1, ka = 0.2), "depot", ssAtDoseTime = FALSE, minSS = 1, maxSS = 1, ssReset = TRUE)
  })

  test_that("a dose into a turned-off compartment starts from the reset state", {
    .m <- rxode2("alag(depot) <- tl\nz(0) <- 5 * k\nd/dt(depot) <- kin - ka * depot\nd/dt(z) <- -z + 0 * k",
                 calcSens = c("tl", "k"))
    .e <- et(time = 0, amt = 1, cmt = "depot") |>
      et(time = 1, cmt = "-depot", evid = 2) |>
      et(time = 4, amt = 100, cmt = "depot", ss = 1, ii = 12) |>
      et(8)
    .fd(
      .m,
      .e,
      c(tl = 1, k = 1, kin = 20, ka = 0.1),
      "depot",
      ssAtDoseTime = FALSE,
      minSS = 1,
      maxSS = 1,
      ssReset = TRUE
    )
  })
})
