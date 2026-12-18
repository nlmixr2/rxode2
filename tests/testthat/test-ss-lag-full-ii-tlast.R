rxTest({
  # A lagged steady-state infusion lasting ii runs as a constant rate; its own
  # lagged start still enters the right-hand side's dose history (#2593)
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
  .mod <- function(extra) {
    rxode2(paste0(
      "
      alag(depot) <- lag
      ",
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

  test_that("the right-hand side records the lagged start of a steady-state infusion lasting ii", {
    h <- 0.05
    ms <- list(data = .mod(""), rate = .mod("rate(depot) <- 10"), dur = .mod("dur(depot) <- 12"))
    .cases <- list(
      list(lbl = "duration", m = "data", args = list(dur = 12)),
      list(lbl = "rate", m = "data", args = list(rate = 10)),
      list(lbl = "modeled rate", m = "rate", args = list(rate = -1)),
      list(lbl = "modeled duration", m = "dur", args = list(rate = -2))
    )
    for (lag in c(5, 24, 30.4)) {
      for (.c in .cases) {
        .lbl <- paste(.c$lbl, "lag", lag)
        e <- do.call(et, c(list(amt = 120, cmt = "depot", ss = 1, ii = 12, time = 0), .c$args)) |>
          et(seq(0, lag + 10, by = h))
        r <- .rhsLhs(ms[[.c$m]], e, c(lag = lag), h)
        n <- r$n
        expect_equal(r$dn, r$s$dn[-n], tolerance = 1e-6, label = .lbl)
        expect_equal(r$tl, r$s$tl[-n], tolerance = 1e-6, label = .lbl)
        # the arrival itself; dose() before it is #2592
        .after <- r$s$time[-n] >= lag
        expect_equal(r$dd[.after], r$s$dd[-n][.after], tolerance = 1e-6, label = .lbl)
        expect_equal(r$tl[.after], rep(lag, length(r$tl[.after])), tolerance = 1e-6, label = .lbl)
        expect_equal(r$dd[.after], rep(120, length(r$dd[.after])), tolerance = 1e-6, label = .lbl)
      }
    }
  })

  test_that("a later steady state cancels the lagged start of an infusion lasting ii", {
    h <- 0.05
    m <- .mod("")
    for (dur in c(2, 12)) {
      e <- et(amt = 120, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 0) |>
        et(amt = 60, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 3) |>
        et(seq(0, 20, by = h))
      r <- .rhsLhs(m, e, c(lag = 5), h)
      .t <- r$s$time[-r$n]
      # only the later record's own arrival, at 8
      expect_equal(r$dn[.t < 8 - h / 2], rep(0, length(r$dn[.t < 8 - h / 2])), tolerance = 1e-6, label = dur)
      expect_equal(r$dn[.t > 8 + h / 2], rep(1, length(r$dn[.t > 8 + h / 2])), tolerance = 1e-6, label = dur)
      expect_equal(r$tl[.t > 8 + h / 2], rep(8, length(r$tl[.t > 8 + h / 2])), tolerance = 1e-6, label = dur)
    }
    # so does a reset, whether or not it cancels the prior records (dose() is NA after it)
    m3 <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -0.5 * depot
      d/dt(cdn) <- dosenum()
    })
    for (rcp in c(FALSE, TRUE)) {
      for (dur in c(2, 12)) {
        e <- et(amt = 120, dur = dur, cmt = "depot", ss = 1, ii = 12, time = 0) |>
          et(time = 2, evid = 3) |>
          et(seq(0, 20, by = h))
        s <- suppressWarnings(rxSolve(
          m3,
          e,
          c(lag = 5),
          atol = 1e-12,
          rtol = 1e-12,
          maxSS = 200,
          minSS = 100,
          resetCancelsPending = rcp
        ))
        .rdn <- diff(s$cdn) / h
        expect_equal(.rdn, rep(0, length(.rdn)), tolerance = 1e-6, label = paste(rcp, dur))
      }
    }
    # as does ss = 2 with ss2cancelAllPending = TRUE
    e <- et(amt = 120, dur = 12, cmt = "depot", ss = 1, ii = 12, time = 0) |>
      et(amt = 60, dur = 12, cmt = "depot", ss = 2, ii = 12, time = 3) |>
      et(seq(0, 20, by = h))
    s <- suppressWarnings(rxSolve(
      m3,
      e,
      c(lag = 5),
      atol = 1e-12,
      rtol = 1e-12,
      maxSS = 200,
      minSS = 100,
      ss2cancelAllPending = TRUE
    ))
    .rdn <- diff(s$cdn) / h
    .t <- s$time[-nrow(s)]
    expect_equal(.rdn[.t < 8 - h / 2], rep(0, sum(.t < 8 - h / 2)), tolerance = 1e-6)
    expect_equal(.rdn[.t > 8 + h / 2], rep(1, sum(.t > 8 + h / 2)), tolerance = 1e-6)
    # ss = 2 keeps it
    e <- et(amt = 120, dur = 12, cmt = "depot", ss = 1, ii = 12, time = 0) |>
      et(amt = 60, dur = 12, cmt = "depot", ss = 2, ii = 12, time = 3) |>
      et(seq(0, 20, by = h))
    r <- .rhsLhs(m, e, c(lag = 5), h)
    n <- r$n
    .t <- r$s$time[-n]
    expect_equal(r$dn[.t > 8 + h / 2], rep(2, sum(.t > 8 + h / 2)), tolerance = 1e-6)
    expect_equal(r$dn, r$s$dn[-n], tolerance = 1e-6)
    expect_equal(r$tl, r$s$tl[-n], tolerance = 1e-6)
  })
})
