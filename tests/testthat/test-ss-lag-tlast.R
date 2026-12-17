rxTest({
  # Before a lagged steady-state dose arrives, the regimen's previous dose
  # arrived one interval earlier: tlast()/tad() read it, so a model reading them
  # matches the regimen given as repeated doses (#1920)
  test_that("tlast()/tad() between a lagged steady-state record and its dose", {
    m <- rxode2({
      ka <- exp(tka)
      alag(depot) <- lag
      d/dt(depot) <- -ka * depot * (1 + 0.1 * (t - tlast0(depot)))
      d/dt(central) <- ka * depot - 0.2 * central - 0.02 * (t - tlast0(depot)) * central
      tl <- tlast0(depot)
      ta <- tad()
    })
    pars <- c(tka = log(1.1), lag = 0.4)
    t0 <- 744
    obs <- seq(t0 + 0.3, t0 + 24, by = 0.7)
    for (.dur in c(0, 2)) {
      .d <- function(...) if (.dur > 0) et(..., dur = .dur) else et(...)
      e <- .d(amt = 100, cmt = "depot", ss = 1, ii = 12, time = t0) |> et(obs)
      eref <- .d(amt = 100, cmt = "depot", ii = 12, addl = 60, time = t0 - 720) |> et(obs)
      s <- rxSolve(m, e, pars, atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
      r <- rxSolve(m, eref, pars, atol = 1e-11, rtol = 1e-11)
      r <- r[r$time >= t0, ]
      expect_equal(s$tl[1], t0 + 0.4 - 12, label = paste("dur", .dur))
      expect_equal(s$ta[1], 12 - 0.4 + 0.3, label = paste("dur", .dur))
      expect_equal(s$tl, r$tl, label = paste("dur", .dur))
      expect_equal(s$central, r$central, tolerance = 1e-7, label = paste("dur", .dur))
    }
  })

  test_that("a lagged steady state with a modeled rate or duration keeps the record's tlast()", {
    # its cycles dose through the companion record
    for (.kind in c("rate", "dur")) {
      m <- rxode2(sprintf(
        "
        ka <- exp(tka)
        alag(depot) <- lag
        %s(depot) <- %s
        d/dt(depot) <- -ka * depot * (1 + 0.1 * (t - tlast0(depot)))
        d/dt(central) <- ka * depot - 0.2 * central - 0.02 * (t - tlast0(depot)) * central
        tl <- tlast0(depot)
        ",
        .kind,
        if (.kind == "rate") "50" else "2"
      ))
      pars <- c(tka = log(1.1), lag = 0.4)
      t0 <- 744
      obs <- seq(t0 + 0.3, t0 + 24, by = 0.7)
      .r <- if (.kind == "rate") -1 else -2
      e <- et(amt = 100, cmt = "depot", ss = 1, ii = 12, time = t0, rate = .r) |> et(obs)
      eref <- et(amt = 100, cmt = "depot", ii = 12, addl = 60, time = t0 - 720, rate = .r) |> et(obs)
      s <- rxSolve(m, e, pars, atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
      r <- rxSolve(m, eref, pars, atol = 1e-11, rtol = 1e-11)
      r <- r[r$time >= t0, ]
      expect_equal(s$tl, r$tl, label = .kind)
      expect_equal(s$central, r$central, tolerance = 1e-7, label = .kind)
    }
  })

  test_that("an ss = 2 lagged record keeps a later dose of the earlier regimen in tlast()", {
    m <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
      tl <- tlast0()
      dd <- dose()
    })
    e <- et(amt = 100, cmt = "depot", time = 20) |>
      et(amt = 50, cmt = "depot", ss = 2, ii = 12, time = 24) |>
      et(c(24.1, 25))
    s <- rxSolve(m, e, c(lag = 0.4))
    # the earlier dose arrived at 20.4, after the ss = 2 regimen's 12.4
    expect_equal(s$tl, c(20.4, 24.4))
    expect_equal(s$dd, c(100, 50))
  })

  test_that("tafd() and dosenum() of a lagged steady-state record are unchanged", {
    m <- rxode2({
      alag(depot) <- lag
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
      ta <- tafd()
      dn <- dosenum()
    })
    ms <- rxode2(
      "
      alag(depot) <- exp(tlag + eta)
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central
      dn <- dosenum()
      ",
      calcSens = "eta"
    )
    for (.ss in 1:2) {
      e <- et(amt = 100, cmt = "depot", ss = .ss, ii = 12, time = 0) |> et(c(0.3, 5))
      s <- rxSolve(m, e, c(lag = 0.4))
      # a steady state has no first dose: tafd() counts from the record
      expect_equal(s$ta, c(0.3, 5))
      expect_equal(s$dn, c(1, 2))
      # counted once in a forward-sensitivity solve too
      expect_equal(rxSolve(ms, e, c(tlag = log(0.4), eta = 0))$dn, c(1, 2))
    }
  })

  test_that("a lagged steady-state infusion reads its own start when the lag passes ii", {
    # the earlier record's start arrives after the later record
    m <- rxode2({
      alag(depot) <- 30
      dd <- dose(depot)
      if (is.na(dd)) dd <- 0
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central - 0.001 * dd * central
    })
    obs <- seq(1464.5, 1530, by = 1.5)
    for (.ss in 1:2) {
      e <- et(amt = 100, rate = 10, cmt = "depot", ss = 1, ii = 24, time = 1440) |>
        et(amt = 200, rate = 10, cmt = "depot", ss = .ss, ii = 24, time = 1464) |>
        et(obs)
      s <- rxSolve(m, e, atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
      expect_equal(s$dd[1], 200, label = paste("ss", .ss))
      if (.ss == 1) {
        eref <- et(amt = 200, rate = 10, cmt = "depot", ii = 24, addl = 60, time = 24) |> et(obs)
        r <- rxSolve(m, eref, atol = 1e-11, rtol = 1e-11)
        r <- r[r$time >= 1464, ]
        expect_equal(s$central, r$central, tolerance = 1e-7)
      }
    }
  })

  test_that("a lagged steady state's cycles dose the regimen's amount", {
    # whatever dose the record keeps before its own arrives (ss = 2 keeping a
    # later dose, or ss = 1 whose previous arrival falls on an earlier dose's
    # time, which the record replaces)
    m <- rxode2({
      alag(depot) <- lag
      dd <- dose(depot)
      if (is.na(dd)) dd <- 0
      d/dt(depot) <- -depot
      d/dt(central) <- depot - 0.2 * central - 0.001 * dd * central
    })
    obs <- seq(744.1, 767, by = 0.9)
    for (.ss in 1:2) {
      .t1 <- if (.ss == 2) 740 else 732
      e <- et(amt = 100, cmt = "depot", time = .t1) |>
        et(amt = 50, cmt = "depot", ss = .ss, ii = 12, time = 744) |>
        et(obs)
      s <- rxSolve(m, e, c(lag = 0.4), atol = 1e-11, rtol = 1e-11, minSS = 1000, maxSS = 2000)
      # ss = 2 adds the steady state of 50 every 12 to the earlier dose's
      # course; ss = 1 replaces it
      eref <- et(amt = 50, cmt = "depot", ii = 12, addl = 60, time = 24) |> et(obs)
      r <- rxSolve(m, eref, c(lag = 0.4), atol = 1e-11, rtol = 1e-11)
      r <- r[r$time >= 744, ]
      if (.ss == 1) {
        expect_equal(s$central, r$central, tolerance = 1e-7)
        expect_equal(s$dd[1], 50)
      } else {
        expect_true(all(s$central[s$time > 744.4] > r$central[s$time > 744.4]))
      }
    }
  })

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
})
