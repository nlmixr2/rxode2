rxTest({
  # A steady-state infusion shorter than ii with alag() = 0 enters the
  # right-hand side's dose history, as it does without an alag() line (#2610)
  .rhsLhs <- function(m, e, pars, h) {
    s <- suppressWarnings(rxSolve(m, e, pars, atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
    n <- nrow(s)
    list(
      s = s,
      dn = diff(s$cdn) / h,
      tl = diff(s$ctl) / h,
      dd = diff(s$cdd) / h,
      n = n
    )
  }
  .mod <- function(lag, extra = "") {
    rxode2(paste0(
      "alag(depot) <- ",
      lag,
      "\n",
      extra,
      "
      d/dt(depot) <- -0.5 * depot
      d/dt(cdn) <- dosenum()
      d/dt(ctl) <- tlast0(depot)
      d/dt(cdd) <- dose()
      dn <- dosenum()
      tl <- tlast0(depot)
      dd <- dose()
      "
    ))
  }
  .expectRhsLhs <- function(r, lbl) {
    n <- r$n
    expect_equal(r$dn, r$s$dn[-n], tolerance = 1e-6, label = lbl)
    expect_equal(r$tl, r$s$tl[-n], tolerance = 1e-6, label = lbl)
    expect_equal(r$dd, r$s$dd[-n], tolerance = 1e-6, label = lbl)
  }

  test_that("the right-hand side counts a steady-state infusion shorter than ii with alag() = 0", {
    h <- 0.05
    ms <- list(
      zero = .mod("0"),
      par = .mod("lag"),
      rate = .mod("lag", "rate(depot) <- 60"),
      dur = .mod("lag", "dur(depot) <- 2")
    )
    .cases <- list(
      list(lbl = "duration", m = "par", args = list(dur = 2)),
      list(lbl = "rate", m = "par", args = list(rate = 60)),
      list(lbl = "literal zero", m = "zero", args = list(dur = 2)),
      list(lbl = "modeled rate", m = "rate", args = list(rate = -1)),
      list(lbl = "modeled duration", m = "dur", args = list(rate = -2))
    )
    for (ss in 1:2) {
      for (.c in .cases) {
        .lbl <- paste(.c$lbl, "ss", ss)
        e <- do.call(et, c(list(amt = 120, cmt = "depot", ss = ss, ii = 12, time = 0), .c$args)) |>
          et(seq(0, 20, by = h))
        r <- .rhsLhs(ms[[.c$m]], e, c(lag = 0), h)
        .expectRhsLhs(r, .lbl)
        expect_equal(r$dn, rep(1, r$n - 1), tolerance = 1e-6, label = .lbl)
        expect_equal(r$dd, rep(120, r$n - 1), tolerance = 1e-6, label = .lbl)
      }
    }
  })

  test_that("the right-hand side counts a steady-state infusion longer than ii with alag() = 0", {
    h <- 0.05
    ms <- list(
      zero = .mod("0"),
      par = .mod("lag"),
      rate = .mod("lag", "rate(depot) <- 6"),
      dur = .mod("lag", "dur(depot) <- 20")
    )
    .cases <- list(
      list(lbl = "duration 20", m = "par", args = list(dur = 20)),
      list(lbl = "duration 30", m = "par", args = list(dur = 30)),
      list(lbl = "rate", m = "par", args = list(rate = 6)),
      list(lbl = "literal zero", m = "zero", args = list(dur = 20)),
      list(lbl = "modeled rate", m = "rate", args = list(rate = -1)),
      list(lbl = "modeled duration", m = "dur", args = list(rate = -2))
    )
    for (ss in 1:2) {
      for (.c in .cases) {
        .lbl <- paste(.c$lbl, "ss", ss)
        e <- do.call(et, c(list(amt = 120, cmt = "depot", ss = ss, ii = 12, time = 0), .c$args)) |>
          et(seq(0, 20, by = h))
        r <- .rhsLhs(ms[[.c$m]], e, c(lag = 0), h)
        .expectRhsLhs(r, .lbl)
        expect_equal(r$dn, rep(1, r$n - 1), tolerance = 1e-6, label = .lbl)
        expect_equal(r$dd, rep(120, r$n - 1), tolerance = 1e-6, label = .lbl)
      }
    }
  })

  test_that("a second zero-lag steady-state infusion counts at its own record", {
    h <- 0.05
    m <- .mod("lag")
    for (dur in c(2, 20)) {
      e <- et(amt = 120, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 0) |>
        et(amt = 60, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 10) |>
        et(seq(0, 20, by = h))
      r <- .rhsLhs(m, e, c(lag = 0), h)
      n <- r$n
      .t <- r$s$time[-n]
      # the second ss = 1 record resets the integrated states over the step into it
      .k <- abs(.t - (10 - h)) > h / 2
      .a <- .t > 10 + h / 2
      expect_equal(r$dn[.k], r$s$dn[-n][.k], tolerance = 1e-6, label = dur)
      expect_equal(r$tl[.k], r$s$tl[-n][.k], tolerance = 1e-6, label = dur)
      expect_equal(r$dn[.a], rep(2, sum(.a)), tolerance = 1e-6, label = dur)
      expect_equal(r$tl[.a], rep(10, sum(.a)), tolerance = 1e-6, label = dur)
    }
  })

  test_that("a later dose counts once more after a zero-lag steady-state infusion", {
    h <- 0.05
    m <- .mod("lag")
    e <- et(amt = 120, dur = 2, cmt = "depot", ss = 1, ii = 12, time = 0) |>
      et(amt = 60, dur = 2, cmt = "depot", time = 12) |>
      et(seq(0, 20, by = h))
    r <- .rhsLhs(m, e, c(lag = 0), h)
    n <- r$n
    # dose() of the later infusion differs with an alag() line, steady state or not
    expect_equal(r$dn, r$s$dn[-n], tolerance = 1e-6)
    expect_equal(r$tl, r$s$tl[-n], tolerance = 1e-6)
    .t <- r$s$time[-r$n]
    expect_equal(r$dn[.t < 12 - h / 2], rep(1, sum(.t < 12 - h / 2)), tolerance = 1e-6)
    expect_equal(r$dn[.t > 12 + h / 2], rep(2, sum(.t > 12 + h / 2)), tolerance = 1e-6)
  })

  test_that("a lag of a multiple of ii still leaves the earlier interval's start out", {
    h <- 0.05
    m <- .mod("lag")
    for (dur in c(2, 20)) {
      e <- et(amt = 120, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 0) |>
        et(seq(0, 20, by = h))
      r <- .rhsLhs(m, e, c(lag = 12), h)
      n <- r$n
      expect_equal(r$dn, r$s$dn[-n], tolerance = 1e-6, label = dur)
      expect_equal(r$tl, r$s$tl[-n], tolerance = 1e-6, label = dur)
    }
  })
})
