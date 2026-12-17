rxTest({
  # With alag() > ii the steady state pushes the doses of its earlier
  # intervals, which arrive after the record; the lhs reads them as the
  # right-hand side does (#2587)
  test_that("lhs tlast()/tad()/dose() see the doses a lagged steady state pushes when alag() > ii", {
    .model <- function(kind) {
      rxode2(sprintf(
        "
        ka <- exp(tka)
        alag(depot) <- lag
        %s
        d/dt(depot) <- -ka * depot * (1 + 0.1 * (t - tlast0(depot)))
        d/dt(central) <- ka * depot - 0.2 * central - 0.02 * (t - tlast0(depot)) * central
        tl <- tlast0(depot)
        ta <- tad()
        dd <- dose()
        dn <- dosenum()
        ",
        switch(kind, rate = "rate(depot) <- 50", dur = "dur(depot) <- 2", "")
      ))
    }
    pars <- c(tka = log(1.1), lag = 30.4)
    t0 <- 744
    obs <- seq(t0 + 0.3, t0 + 40, by = 0.7)
    .cases <- list(
      bolus = list(kind = "", args = list()),
      dur = list(kind = "", args = list(dur = 2)),
      rate = list(kind = "", args = list(rate = 50)),
      modeledRate = list(kind = "rate", args = list(rate = -1)),
      modeledDur = list(kind = "dur", args = list(rate = -2))
    )
    for (.n in names(.cases)) {
      .c <- .cases[[.n]]
      m <- .model(.c$kind)
      .d <- function(...) do.call(et, c(list(...), .c$args))
      e <- .d(amt = 100, cmt = "depot", ss = 1, ii = 12, time = t0) |> et(obs)
      eref <- .d(amt = 100, cmt = "depot", ii = 12, addl = 70, time = t0 - 720) |> et(obs)
      s <- rxSolve(m, e, pars, atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
      r <- rxSolve(m, eref, pars, atol = 1e-11, rtol = 1e-11)
      r <- r[r$time >= t0, ]
      expect_equal(s$tl, r$tl, label = .n)
      expect_equal(s$ta, r$ta, label = .n)
      expect_equal(s$dd, r$dd, label = .n)
      expect_equal(s$central, r$central, tolerance = 1e-7, label = .n)
      # the record and the two pushed doses (6.4 and 18.4 after it) before its own
      expect_equal(diff(s$dn[c(1, 10, 27, 44)]), c(1, 1, 1), label = .n)
    }
  })

  test_that("a later steady state cancels the pushed doses of a lagged one with alag() > ii", {
    m <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -depot * (1 + 0.1 * (t - tlast0(depot)))
      d/dt(central) <- depot - 0.2 * central
      tl <- tlast0(depot)
      dd <- dose()
    })
    t0 <- 744
    obs <- seq(t0 + 0.3, t0 + 40, by = 0.7)
    e <- et(amt = 100, cmt = "depot", ss = 1, ii = 12, time = t0 - 24) |>
      et(amt = 50, cmt = "depot", ss = 1, ii = 12, time = t0) |>
      et(obs)
    eref <- et(amt = 50, cmt = "depot", ii = 12, addl = 70, time = t0 - 720) |> et(obs)
    s <- rxSolve(m, e, c(lag = 30.4), atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
    r <- rxSolve(m, eref, c(lag = 30.4), atol = 1e-11, rtol = 1e-11)
    r <- r[r$time >= t0, ]
    expect_equal(s$tl, r$tl)
    expect_equal(s$dd, r$dd)
    # the right-hand side, through dosenum(), counts the pushed doses as the lhs does
    m2 <- rxode2({
      alag(depot) <- 30.4
      d/dt(depot) <- -depot
      d/dt(cum) <- dosenum()
      dn <- dosenum()
    })
    # cum has no steady state
    s2 <- suppressWarnings(rxSolve(
      m2,
      et(amt = 100, cmt = "depot", ss = 1, ii = 12, time = 0) |> et(c(1, 7, 19, 31, 43)),
      atol = 1e-10,
      rtol = 1e-10
    ))
    expect_equal(s2$dn, c(1, 2, 3, 4, 4))
    expect_equal(s2$cum[5] - s2$cum[1], 5.4 + 2 * 12 + 3 * 12 + 4 * 12.6, tolerance = 1e-6)
  })

  test_that("lhs tlast() and dosenum() follow the right-hand side for every steady-state kind with alag() > ii", {
    # the right-hand side integrates them, so its increments over a grid give
    # the values it saw; the lhs reports them at the grid points
    m <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -0.5 * depot
      d/dt(cdn) <- dosenum()
      d/dt(ctl) <- tlast0(depot)
      dn <- dosenum()
      tl <- tlast0(depot)
    })
    h <- 0.05
    .cases <- list(
      list(lbl = "bolus", lag = 30.4, ii = 12, args = list()),
      list(lbl = "bolus, lag a multiple of ii", lag = 24, ii = 12, args = list()),
      # the arrival lands a rounding error after 0.7, which the solve takes as 0.7
      list(lbl = "bolus, arrival at an observation", lag = 6.7, ii = 6, args = list()),
      list(lbl = "infusion", lag = 30.4, ii = 12, args = list(dur = 2)),
      list(lbl = "infusion, lag a multiple of ii", lag = 24, ii = 12, args = list(dur = 2)),
      list(lbl = "infusion, arriving during the previous one", lag = 30.4, ii = 12, args = list(dur = 8)),
      list(lbl = "infusion longer than ii", lag = 30.4, ii = 12, args = list(dur = 20)),
      list(lbl = "infusion longer than ii, lag a multiple of ii", lag = 24, ii = 12, args = list(dur = 20)),
      list(lbl = "fixed rate", lag = 30.4, ii = 12, args = list(rate = 50)),
      # a constant rate: the solve pushes no starts
      list(lbl = "infusion lasting ii", lag = 30.4, ii = 12, args = list(amt = 120, dur = 12))
    )
    for (.c in .cases) {
      .args <- utils::modifyList(list(amt = 100, cmt = "depot", ss = 1, ii = .c$ii, time = 0), .c$args)
      # up to the record's own lagged dose
      obs <- seq(0, .c$lag - h, by = h)
      e <- do.call(et, .args) |> et(obs)
      s <- suppressWarnings(rxSolve(m, e, c(lag = .c$lag), atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
      n <- nrow(s)
      expect_equal(diff(s$cdn) / h, s$dn[-n], tolerance = 1e-6, label = .c$lbl)
      expect_equal(diff(s$ctl) / h, s$tl[-n], tolerance = 1e-6, label = .c$lbl)
    }
  })

  test_that("a modeled infusion lasting ii pushes no starts with alag() > ii", {
    h <- 0.05
    for (.k in c("dur", "rate")) {
      m <- rxode2(sprintf(
        "
        alag(depot) <- 30.4
        %s
        d/dt(depot) <- -0.5 * depot
        d/dt(cdn) <- dosenum()
        dn <- dosenum()
        ",
        if (.k == "dur") "dur(depot) <- 12" else "rate(depot) <- 10"
      ))
      e <- et(amt = 120, cmt = "depot", ss = 1, ii = 12, rate = if (.k == "dur") -2 else -1, time = 0) |>
        et(seq(0, 30.3, by = h))
      s <- suppressWarnings(rxSolve(m, e, atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
      n <- nrow(s)
      expect_equal(diff(s$cdn) / h, s$dn[-n], tolerance = 1e-6, label = .k)
      expect_equal(max(s$dn), 1, label = .k)
    }
  })

  test_that("a modeled duration of 0 with alag() a multiple of ii replays as a bolus", {
    h <- 0.05
    m <- rxode2({
      alag(depot) <- 24
      dur(depot) <- 0
      d/dt(depot) <- -0.5 * depot
      d/dt(cdn) <- dosenum()
      d/dt(ctl) <- tlast0(depot)
      dn <- dosenum()
      tl <- tlast0(depot)
    })
    e <- et(amt = 100, cmt = "depot", ss = 1, ii = 12, rate = -2, time = 0) |> et(seq(0, 23.9, by = h))
    s <- suppressWarnings(rxSolve(m, e, atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
    n <- nrow(s)
    expect_equal(diff(s$cdn) / h, s$dn[-n], tolerance = 1e-6)
    expect_equal(diff(s$ctl) / h, s$tl[-n], tolerance = 1e-6)
  })

  test_that("a reset counts the pushed doses that arrived before it and cancels the rest", {
    m <- rxode2({
      alag(depot) <- 30.4
      d/dt(depot) <- -depot
      d/dt(cdn) <- dosenum()
      dn <- dosenum()
    })
    e <- et(amt = 100, cmt = "depot", ss = 1, ii = 12, time = 0) |>
      et(time = 10, evid = 3) |>
      et(c(1, 9, 11, 13, 25))
    s <- suppressWarnings(rxSolve(m, e, maxSS = 200))
    # 6.4 arrived before the reset at 10; 18.4 is cancelled
    expect_equal(s$dn, c(1, 2, 2, 2, 2))
    expect_equal(diff(s$cdn[3:5]), c(2 * 2, 2 * 12), tolerance = 1e-6)
  })

  test_that("lhs dosenum() and tlast() replay more than 16 overlapping lagged steady states (#2595)", {
    # 20 ss = 2 records 0.7 apart, each pushing doses 6.4 and 18.4 after it,
    # leave all 20 regimens with an arrival pending from t = 13.3 to 18.4
    m <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -0.5 * depot
      d/dt(cdn) <- dosenum()
      d/dt(ctl) <- tlast0(depot)
      dn <- dosenum()
      tl <- tlast0(depot)
    })
    h <- 0.05
    .recT <- 0.7 * (0:19)
    e <- et(amt = 100, cmt = "depot", ss = 2, ii = 12, time = .recT) |> et(seq(0, 30, by = h))
    s <- suppressWarnings(rxSolve(m, e, c(lag = 30.4), atol = 1e-12, rtol = 1e-12, maxSS = 200, minSS = 100))
    n <- nrow(s)
    # leave out the grid steps next to a record, where its steady state jumps
    # the integrated states
    .rec <- function(t) vapply(t, function(x) any(abs(x - .recT) < 1e-8), logical(1))
    ok <- !.rec(s$time[-1]) & !.rec(s$time[-n])
    expect_equal((diff(s$cdn) / h)[ok], s$dn[-n][ok], tolerance = 1e-6)
    expect_equal((diff(s$ctl) / h)[ok], s$tl[-n][ok], tolerance = 1e-6)
    # the records, their first pushed doses and the second ones by t = 30
    expect_equal(s$dn[n], 20 + 20 + 17)
    # each thread walks with its own state
    e4 <- et(amt = 100, cmt = "depot", ss = 2, ii = 12, time = .recT, id = 1:4) |>
      et(seq(0, 30, by = h), id = 1:4)
    s4 <- suppressWarnings(rxSolve(
      m,
      e4,
      c(lag = 30.4),
      atol = 1e-12,
      rtol = 1e-12,
      maxSS = 200,
      minSS = 100,
      cores = 2
    ))
    for (.id in 1:4) {
      expect_equal(s4$dn[s4$id == .id], s$dn)
      expect_equal(s4$tl[s4$id == .id], s$tl)
    }
  })
})
