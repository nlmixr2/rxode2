rxTest({
  # The right-hand side's dose()/podo() of a fixed-rate or fixed-duration
  # infusion is its amount, the value the lhs reports (#2592)
  .mod <- function(extra) {
    rxode2(paste0(
      "
      ",
      extra,
      "
      ddx <- dose()
      if (is.na(ddx)) ddx <- -1
      ddc <- dose(depot)
      if (is.na(ddc)) ddc <- -1
      pdx <- podo()
      if (is.na(pdx)) pdx <- -1
      d/dt(depot) <- -0.5 * depot
      d/dt(cdd) <- ddx
      d/dt(cdc) <- ddc
      d/dt(cpd) <- pdx
      "
    ))
  }
  .rhsLhs <- function(m, e, pars, h) {
    s <- suppressWarnings(rxSolve(m, e, pars, atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
    n <- nrow(s)
    list(
      s = s,
      n = n,
      dd = diff(s$cdd) / h,
      dc = diff(s$cdc) / h,
      pd = diff(s$cpd) / h
    )
  }
  .expectSame <- function(r, lbl, amt = NULL) {
    n <- r$n
    expect_equal(r$dd, r$s$ddx[-n], tolerance = 1e-6, label = lbl)
    expect_equal(r$dc, r$s$ddc[-n], tolerance = 1e-6, label = lbl)
    expect_equal(r$pd, r$s$pdx[-n], tolerance = 1e-6, label = lbl)
    if (!is.null(amt)) {
      .d <- r$s$ddx[-n]
      expect_true(all(.d == -1 | abs(.d - amt) < 1e-6), label = lbl)
      expect_true(any(abs(.d - amt) < 1e-6), label = lbl)
    }
  }
  h <- 0.05
  ms <- list(
    data = .mod(""),
    rate = .mod("rate(depot) <- 60"),
    dur = .mod("dur(depot) <- 2"),
    lag = .mod("alag(depot) <- lag"),
    lagRate = .mod("alag(depot) <- lag\nrate(depot) <- 60"),
    lagDur = .mod("alag(depot) <- lag\ndur(depot) <- 2"),
    f = .mod("f(depot) <- 0.5")
  )
  .cases <- list(
    list(lbl = "duration", m = "data", lm = "lag", args = list(dur = 2)),
    list(lbl = "rate", m = "data", lm = "lag", args = list(rate = 60)),
    list(lbl = "modeled rate", m = "rate", lm = "lagRate", args = list(rate = -1)),
    list(lbl = "modeled duration", m = "dur", lm = "lagDur", args = list(rate = -2))
  )

  test_that("repeated infusions: the right-hand side's dose() is the amount the lhs reports", {
    for (.c in .cases) {
      e <- do.call(et, c(list(amt = 120, cmt = "depot", ii = 12, addl = 3, time = 0), .c$args)) |>
        et(seq(0, 40, by = h))
      .expectSame(.rhsLhs(ms[[.c$m]], e, c(lag = 0), h), .c$lbl, 120)
      for (lag in c(0.4, 5)) {
        .lbl <- paste(.c$lbl, "lag", lag)
        .expectSame(.rhsLhs(ms[[.c$lm]], e, c(lag = lag), h), .lbl, 120)
      }
    }
    # f() scales the rate of a fixed-duration infusion and the duration of a
    # fixed-rate one; dose() keeps the dose's amount
    for (.a in list(list(dur = 2), list(rate = 60))) {
      e <- do.call(et, c(list(amt = 120, cmt = "depot", ii = 12, addl = 3, time = 0), .a)) |>
        et(seq(0, 40, by = h))
      .expectSame(.rhsLhs(ms$f, e, NULL, h), paste("f()", names(.a)), 120)
    }
  })

  test_that("a steady-state infusion: the right-hand side's dose() is the amount the lhs reports", {
    for (.c in .cases) {
      e <- do.call(et, c(list(amt = 120, cmt = "depot", ss = 1, ii = 12, time = 0), .c$args)) |>
        et(seq(0, 30, by = h))
      .expectSame(.rhsLhs(ms[[.c$m]], e, NULL, h), .c$lbl, 120)
    }
  })

  test_that("a lagged steady-state infusion: the right-hand side's dose() is the amount the lhs reports", {
    for (lag in c(0.4, 5, 11)) {
      for (.c in .cases) {
        .lbl <- paste(.c$lbl, "lag", lag)
        e <- do.call(et, c(list(amt = 120, cmt = "depot", ss = 1, ii = 12, time = 0), .c$args)) |>
          et(seq(0, lag + 14, by = h))
        .expectSame(.rhsLhs(ms[[.c$lm]], e, c(lag = lag), h), .lbl, 120)
      }
    }
  })

  test_that("two infusions starting together: both sides keep the first one's amount", {
    e <- et(amt = 120, dur = 2, cmt = "depot", time = 0) |>
      et(amt = 30, dur = 3, cmt = "depot", time = 0) |>
      et(seq(0, 10, by = h))
    .expectSame(.rhsLhs(ms$data, e, NULL, h), "same time")
  })

  test_that("an infusion pushed while solving: the right-hand side's dose() is its amount", {
    for (.push in c("infuseDur(100, 2, 1, 0, 0, 0)", "infuse(100, 50, 1, 0, 0, 0)")) {
      m <- rxode2(paste0(
        "
        ddx <- dose()
        if (is.na(ddx)) ddx <- -1
        d/dt(depot) <- -0.5 * depot
        d/dt(cdd) <- ddx
        if (t <= 0) ",
        .push,
        "
        "
      ))
      s <- rxSolve(m, et(seq(0, 6, by = h)), atol = 1e-12, rtol = 1e-12)
      .rdd <- diff(s$cdd) / h
      .after <- s$time[-nrow(s)] >= h
      expect_equal(.rdd[.after], rep(100, sum(.after)), tolerance = 1e-6, label = .push)
      expect_equal(.rdd[.after], s$ddx[-nrow(s)][.after], tolerance = 1e-6, label = .push)
    }
  })

  test_that("transit() of an infusion takes its amount, as of a bolus", {
    m <- rxode2({
      d/dt(depot) <- transit(3, 2, 1) - depot
    })
    .t <- c(0.5, 1, 1.5, 2)
    inf <- rxSolve(m, et(amt = 100, rate = 50, cmt = "depot") |> et(.t), atol = 1e-12, rtol = 1e-12)
    bol <- rxSolve(m, et(amt = 100, cmt = "depot") |> et(.t), atol = 1e-12, rtol = 1e-12)
    # the runs differ only by the infusion against the bolus entering depot
    expect_equal(inf$depot - bol$depot, 50 * (1 - exp(-.t)) - 100 * exp(-.t), tolerance = 1e-6)
  })
})
