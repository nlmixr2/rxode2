rxTest({
  # An alag() that reads tlast()/tad()/tfirst()/tafd() moves with the earlier
  # doses' lag: the jump event sensitivities carry d(alag)/d(tlast)*tau_p (#2537)
  .tol <- 1e-10
  .p <- c(tka = log(0.5), eta_f = 0.2)
  .cs <- c("eta_f", "tka")
  .ev <- et(time = 1, amt = 100, cmt = "depot") |>
    et(time = 7, amt = 200, cmt = "depot") |>
    et(time = 13, amt = 50, cmt = "depot") |>
    et(seq(0.13, 24, 0.41))

  .model <- function(lag) {
    paste0(
      "ka <- exp(tka)\nalag(depot) <- ",
      lag,
      "\nd/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - central / 10\n"
    )
  }
  .sl <- function(m, pp, ...) {
    rxSolve(m, pp, .ev, atol = .tol, rtol = .tol, ...)
  }
  .fd <- function(m, n, col) {
    .h <- 1e-5
    .a <- .p
    .b <- .p
    .a[n] <- .a[n] + .h
    .b[n] <- .b[n] - .h
    (.sl(m, .a, atolSens = .tol, rtolSens = .tol)[[col]] -
      .sl(m, .b, atolSens = .tol, rtolSens = .tol)[[col]]) /
      (2 * .h)
  }

  .check <- function(lag) {
    .txt <- .model(lag)
    .plain <- rxode2(.txt)
    .s <- .sl(rxode2(.txt, calcSens = .cs), .p, atolSens = .tol, rtolSens = .tol)
    for (.n in .cs) {
      expect_equal(
        .s[[paste0("rx__sens_central_BY_", .n, "__")]],
        .fd(.plain, .n, "central"),
        tolerance = 1e-5,
        label = paste0(lag, ": d(central)/d(", .n, ")")
      )
    }
  }

  test_that("alag() reading tlast()/tad() has lag sensitivities matching finite differences", {
    .check("exp(eta_f + 0.01*tlast0())")
    .check("exp(eta_f + 0.01*tad0())")
  })

  test_that("alag() reading tfirst()/tafd() has lag sensitivities matching finite differences", {
    .check("exp(eta_f + 0.01*tfirst0())")
    .check("exp(eta_f + 0.01*tafd0())")
  })

  # tlast(depot) names a state without reading it: not a state-dependent lag
  test_that("alag() reading tlast(state)/tad(state) has lag sensitivities matching finite differences", {
    .check("exp(eta_f + 0.01*tlast0(depot))")
    .check("exp(eta_f + 0.01*tad0(depot))")
    .check("exp(eta_f + 0.01*tfirst0(depot))")
    .check("exp(eta_f + 0.01*tafd0(depot))")
  })

  # alag(b) reads the dose time of a, alag(c) that of b: only alag(a) reads
  # a parameter directly
  test_that("chained alag() dose-time reads have lag sensitivities matching finite differences", {
    .txt <- paste0(
      "ka <- exp(tka)\nalag(a) <- exp(eta_f)\nalag(b) <- 1 + 0.05*tlast0(a)\n",
      "alag(c) <- 1 + 0.05*tlast0(b)\n",
      "d/dt(a) <- -ka * a\nd/dt(b) <- -ka * b\nd/dt(c) <- -ka * c\n",
      "d/dt(central) <- ka * (a + b + c) - central / 10\n"
    )
    .evC <- et(time = 1, amt = 100, cmt = "a") |>
      et(time = 4, amt = 200, cmt = "b") |>
      et(time = 8, amt = 50, cmt = "c") |>
      et(time = 12, amt = 100, cmt = "a") |>
      et(time = 15, amt = 100, cmt = "b") |>
      et(time = 19, amt = 100, cmt = "c") |>
      et(seq(0.13, 30, 0.41))
    .plain <- rxode2(.txt)
    .s <- rxSolve(rxode2(.txt, calcSens = .cs), .p, .evC, atol = .tol, rtol = .tol, atolSens = .tol, rtolSens = .tol)
    for (.n in .cs) {
      .h <- 1e-5
      .a <- .p
      .b <- .p
      .a[.n] <- .a[.n] + .h
      .b[.n] <- .b[.n] - .h
      .fd <- (rxSolve(.plain, .a, .evC, atol = .tol, rtol = .tol)$central -
        rxSolve(.plain, .b, .evC, atol = .tol, rtol = .tol)$central) /
        (2 * .h)
      expect_equal(.s[[paste0("rx__sens_central_BY_", .n, "__")]], .fd, tolerance = 1e-5)
    }
  })

  test_that("alag() linear in tlast() has lag sensitivities matching finite differences", {
    .check("exp(eta_f) + 0.05*tlast0()")
  })

  test_that("second-order lag sensitivities of an alag() reading tlast() match finite differences", {
    .txt <- .model("exp(eta_f + 0.01*tlast0())")
    .s1 <- rxode2(.txt, calcSens = .cs)
    .s <- .sl(rxode2(.txt, calcSens = .cs, calcSens2 = .cs), .p, atolSens = .tol, rtolSens = .tol)
    for (.a in .cs) {
      for (.b in .cs) {
        .col <- paste0("rx__sens_central_BY_", .a, "_BY_", .b, "__")
        if (!(.col %in% names(.s))) {
          .col <- paste0("rx__sens_central_BY_", .b, "_BY_", .a, "__")
        }
        expect_equal(
          .s[[.col]],
          .fd(.s1, .b, paste0("rx__sens_central_BY_", .a, "__")),
          tolerance = 1e-4,
          label = paste0("d2(central)/d(", .a, ")/d(", .b, ")")
        )
      }
    }
  })

  test_that("third-order sensitivities of an alag() reading tlast() are refused", {
    expect_error(
      rxode2(.model("exp(eta_f + 0.01*tlast0())"), calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs),
      "third-order"
    )
  })
})
