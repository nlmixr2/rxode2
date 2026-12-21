rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # A delay() lookup after an evid = 3 reset can read the time between the last
  # record and the reset, so every method integrates (and records) up to it
  .txt <- "d/dt(a) <- -k*a\nd/dt(b) <- delay(a, 3) - kb*b"
  .m <- rxode2(.txt)
  .p <- c(k = 0.2, kb = 0.5)
  .t <- c(10.5, 11, 12, 12.7, 13, 14, 16)
  # b after the reset at 10: driven by a on (7, 10), which has no observation
  .exact <- function(t, k = .p[["k"]], kb = .p[["kb"]]) {
    .on <- function(t) {
      100 * exp(3 * k) / (kb - k) * (exp(-k * t) - exp(-k * 10 - kb * (t - 10)))
    }
    ifelse(t <= 13, .on(t), .on(13) * exp(-kb * (t - 13)))
  }
  .ev <- function(obs = numeric(0), dose = et(amt = 100, cmt = "a")) {
    if (length(obs) > 0L) {
      dose <- dose |> et(obs)
    }
    dose |> et(time = 10, evid = 3) |> et(.t)
  }
  .after <- function(m, ev, col = "b", ...) {
    .r <- as.data.frame(rxSolve(m, ev, params = .p, ...))
    .r[[col]][.r$time > 10]
  }

  test_that("the history before a reset is recorded without observations there", {
    for (.meth in c("dop853", "dop853+ros4", "dop5", "bs", "ros4", "liblsoda", "cvode", "ab", "rk4s", "dop853s")) {
      .tol <- if (.meth %in% c("ros4", "bs")) 1e-6 else 1e-8
      for (.obs in list(numeric(0), c(1, 4))) {
        expect_equal(
          .after(.m, .ev(.obs), method = .meth, dense = TRUE, atol = .tol, rtol = .tol),
          .exact(.t),
          tolerance = 1e-4,
          info = paste(.meth, length(.obs))
        )
      }
    }
  })

  test_that("the GPU methods record the history before a reset", {
    skip_on_cran()
    for (.meth in c("gpuT54", "gpuRos54p")) {
      expect_equal(
        .after(.m, .ev(), method = .meth, gpuBackend = "cpu", atol = 1e-8, rtol = 1e-8),
        .exact(.t),
        tolerance = 1e-4,
        info = .meth
      )
    }
  })

  test_that("the adjoint sensitivities carry the history before a reset", {
    .h <- 1e-6
    .dk <- (.exact(.t, k = .p[["k"]] + .h) - .exact(.t, k = .p[["k"]] - .h)) / (2 * .h)
    .dkb <- (.exact(.t, kb = .p[["kb"]] + .h) - .exact(.t, kb = .p[["kb"]] - .h)) / (2 * .h)
    for (.meth in c("rk4s", "dop853s", "ros4s", "radauiia5s", "abs", "cvodesadj")) {
      .r <- as.data.frame(rxSolveAdjointRk4(
        .txt,
        .ev(),
        params = .p,
        calcSens = names(.p),
        method = .meth,
        atol = 1e-8,
        rtol = 1e-8,
        hmin = if (.meth %in% c("rk4s", "abs")) 0.02 else 0
      ))
      .r <- .r[.r$time > 10, ]
      expect_equal(.r$b, .exact(.t), tolerance = 1e-4, info = .meth)
      # the backward sweep of cvodesadj stops at the reset
      if (.meth != "cvodesadj") {
        expect_equal(.r$rx__sens_b_BY_k__, .dk, tolerance = 1e-3, info = .meth)
      }
      expect_equal(.r$rx__sens_b_BY_kb__, .dkb, tolerance = 1e-3, info = .meth)
    }
  })

  test_that("a stop pushed by a steady-state infusion is applied before the reset", {
    # the infusion ends at 8, after the last observation and before the reset
    .dose <- et(amt = 100, rate = 12.5, ii = 24, ss = 1, cmt = "a")
    .ref <- .after(.m, .ev(c(1, 8, 9, 9.5), .dose), method = "dop853", atol = 1e-10, rtol = 1e-10)
    for (.meth in c("dop853", "liblsoda", "cvode", "rk4s")) {
      expect_equal(
        .after(.m, .ev(1, .dose), method = .meth, dense = TRUE, atol = 1e-9, rtol = 1e-9),
        .ref,
        tolerance = 1e-5,
        info = .meth
      )
    }
  })

  test_that("a tte() model records the history before a reset, without events there", {
    .f <- function() {
      ini({
        k <- 0.2
        kb <- 0.5
      })
      model({
        d/dt(a) <- -k * a
        d/dt(b) <- delay(a, 3) - kb * b
        ev ~ tte(0.3)
      })
    }
    .e <- et(amt = 100, cmt = "a") |>
      et(2, cmt = "b") |>
      et(time = 10, evid = 3) |>
      et(.t, cmt = "b") |>
      et(c(0, 20), cmt = "ev") |>
      et(id = 1:20)
    .r <- withr::with_seed(42, as.data.frame(rxSolve(.f, .e, atol = 1e-10, rtol = 1e-10)))
    .b <- .r[.r$time %in% .t, ]
    expect_true(nrow(.b) > 0)
    expect_equal(.b$b, .exact(.b$time), tolerance = 1e-5)
    expect_false(any(.r$time > 2 & .r$time < 10))
  })

  test_that("a crossing before a reset is located in a delay() model", {
    .mc <- rxode2(paste0(.txt, "\ntc <- crossTime(a - 50, -1)"))
    .bolus <- et(amt = 100, cmt = "a")
    expect_equal(.after(.mc, .ev(1), "tc", atol = 1e-10, rtol = 1e-10)[1], log(2) / 0.2, tolerance = 1e-6)
    # the crossing follows an infusion stop pushed at 8
    .inf <- et(amt = 100, rate = 12.5, ii = 24, ss = 1, cmt = "a")
    .ref <- .after(.mc, .ev(c(1, 8, 9), .inf), "tc", atol = 1e-10, rtol = 1e-10)
    expect_gt(.ref[1], 8.01)
    expect_equal(.after(.mc, .ev(1, .inf), "tc", atol = 1e-10, rtol = 1e-10), .ref, tolerance = 1e-6)
  })

  test_that("doses pushed before a reset are counted once", {
    # b reads the doses' history; the infusion stop at 8 (or at the reset) is pushed
    .md <- rxode2(paste0(.txt, "\nnd <- dosenum()\ntl <- tad()"))
    for (.rate in c(12.5, 10)) {
      .inf <- et(amt = 100, rate = .rate, ii = 24, ss = 1, cmt = "a")
      for (.meth in c("dop853", "liblsoda", "cvode", "rk4s")) {
        for (.col in c("nd", "tl")) {
          expect_equal(
            .after(.md, .ev(1, .inf), .col, method = .meth, dense = TRUE),
            .after(.md, .ev(c(1, 8, 9), .inf), .col, method = .meth, dense = TRUE),
            info = paste(.meth, .rate, .col)
          )
        }
      }
    }
  })
})
