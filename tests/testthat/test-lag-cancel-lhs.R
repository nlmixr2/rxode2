rxTest({
  # A lagged dose cancelled before it arrives (by a reset, a later ss = 1, or
  # ss = 2 with ss2cancelAllPending) leaves the dose history of the lhs too, as
  # it does the right-hand side's (#2611)
  .mod <- function(extra) {
    rxode2(paste0(
      "
      alag(depot) <- lag
      ",
      extra,
      "
      d/dt(depot) <- -0.5 * depot
      d/dt(central) <- -0.1 * central
      d/dt(cdn) <- 50 * (dosenum() - cdn)
      d/dt(ctl) <- 50 * (tlast0() - ctl)
      dn <- dosenum()
      tl <- tlast0()
      "
    ))
  }
  .ms <- list(data = .mod(""), rate = .mod("rate(depot) <- 60"), dur = .mod("dur(depot) <- 2"))
  .kinds <- list(
    bolus = list(m = "data", a = list()),
    dur = list(m = "data", a = list(dur = 2)),
    rate = list(m = "data", a = list(rate = 60)),
    mrate = list(m = "rate", a = list(rate = -1)),
    mdur = list(m = "dur", a = list(rate = -2)),
    durii = list(m = "data", a = list(dur = 12))
  )
  # the right-hand side's dosenum()/tlast0() (relaxed into cdn/ctl) against the lhs
  .check <- function(k, ss, cx, rcp, lag, tObs) {
    .k <- .kinds[[k]]
    .args <- c(list(amt = 120, cmt = "depot", time = 0), .k$a)
    if (ss > 0) {
      .args <- c(.args, list(ss = ss, ii = 12))
    }
    e <- do.call(et, .args)
    e <- switch(
      cx,
      evid3 = et(e, time = 2, evid = 3),
      evid4 = et(e, amt = 10, cmt = "central", time = 2, evid = 4),
      et(e, amt = 10, cmt = "central", time = 2, ss = ifelse(cx == "ss1", 1, 2), ii = 12)
    )
    e <- et(e, tObs)
    s <- suppressWarnings(rxSolve(
      .ms[[.k$m]],
      e,
      c(lag = lag),
      atol = 1e-10,
      rtol = 1e-10,
      resetCancelsPending = rcp,
      ss2cancelAllPending = (cx == "ss2all"),
      addDosing = FALSE
    ))
    .lbl <- paste(k, "ss", ss, cx, "rcp", rcp, "lag", lag)
    expect_equal(s$cdn, s$dn, tolerance = 1e-4, label = .lbl)
    expect_equal(s$ctl, s$tl, tolerance = 1e-4, label = .lbl)
    s
  }

  test_that("a cancelled lagged dose leaves the lhs dose history (#2611)", {
    for (k in names(.kinds)) {
      for (ss in 0:2) {
        for (cx in c("evid3", "evid4", "ss1", "ss2all", "ss2")) {
          for (rcp in c(FALSE, TRUE)) {
            # an ss = 2 dose lasting ii keeps its arrival out of the right-hand
            # side's history (#2593)
            if (k == "durii" && ss > 0 && cx == "ss2") {
              next
            }
            .check(k, ss, cx, rcp, 5, c(1.9, 4.5, 6.5, 9.5))
          }
        }
      }
    }
  })

  test_that("which lagged doses a reset cancels (#2611)", {
    # a plain lagged dose only with resetCancelsPending; the lagged start of a
    # steady-state infusion always
    s <- .check("bolus", 0, "evid3", TRUE, 5, c(4.5, 6.5))
    expect_equal(s$dn, c(0, 0))
    s <- .check("bolus", 0, "evid3", FALSE, 5, c(4.5, 6.5))
    expect_equal(s$dn, c(0, 1))
    s <- .check("dur", 1, "evid3", FALSE, 5, c(4.5, 6.5))
    expect_equal(s$dn, c(0, 0))
    # plain ss = 2 keeps it
    s <- .check("dur", 1, "ss2", TRUE, 5, c(4.5, 6.5))
    expect_equal(s$dn, c(1, 2))
    # a dose that arrived before the reset is not cancelled
    s <- .check("dur", 1, "ss1", TRUE, 1, c(1.9, 4.5))
    expect_equal(s$dn, c(1, 2))
    # and with a lag past ii
    for (k in c("bolus", "dur", "mrate")) {
      .check(k, 0, "evid3", TRUE, 15, c(1.9, 9.5, 16.5))
      .check(k, 1, "ss1", TRUE, 15, c(1.9, 9.5, 16.5))
    }
  })

  test_that("lagged and repeated cancel records (#2611)", {
    m <- rxode2({
      alag(depot) <- lag
      alag(depot2) <- lag2
      d/dt(depot) <- -0.5 * depot
      d/dt(depot2) <- -0.5 * depot2
      d/dt(central) <- -0.1 * central
      d/dt(cdn) <- 500 * (dosenum() - cdn)
      d/dt(ctl) <- 500 * (tlast0() - ctl)
      dn <- dosenum()
      tl <- tlast0()
    })
    .run <- function(e, ..., tObs = c(1.9, 4.5, 6.8, 9.5, 11.5), tl = TRUE) {
      .lbl <- paste(deparse(list(...)), collapse = "")
      s <- suppressWarnings(rxSolve(
        m,
        et(e, tObs),
        c(lag = 5, lag2 = 4),
        atol = 1e-10,
        rtol = 1e-10,
        addDosing = FALSE,
        ...
      ))
      expect_equal(s$cdn, s$dn, tolerance = 1e-4, label = .lbl)
      if (tl) {
        expect_equal(s$ctl, s$tl, tolerance = 1e-4, label = .lbl)
      }
      s
    }
    .cases <- list(
      # a lagged constant ss = 1 infusion is itself a lagged cancel record
      et(amt = 0, rate = 10, ss = 1, cmt = "depot", time = 0) |>
        et(amt = 100, cmt = "depot", time = 1) |>
        et(time = 2, evid = 3),
      et(amt = 100, ss = 1, ii = 12, cmt = "depot", time = 0) |>
        et(amt = 100, cmt = "depot", time = 1) |>
        et(time = 2, evid = 3),
      et(amt = 0, rate = 10, ss = 1, cmt = "depot", time = 0) |>
        et(amt = 100, dur = 2, ss = 1, ii = 12, cmt = "depot2", time = 1.5) |>
        et(time = 2, evid = 3),
      et(amt = 100, dur = 2, ss = 1, ii = 12, cmt = "depot2", time = 0) |>
        et(time = 1, evid = 3) |>
        et(amt = 0, rate = 10, ss = 1, cmt = "depot", time = 1.5),
      # two cancel records
      et(amt = 100, dur = 2, cmt = "depot", time = 0) |>
        et(time = 1, evid = 3) |>
        et(time = 2, evid = 3),
      et(amt = 100, dur = 2, cmt = "depot", time = 1.5, ss = 1, ii = 12) |>
        et(time = 1, evid = 3) |>
        et(amt = 10, cmt = "central", time = 3, ss = 1, ii = 12),
      # a dose and a reset at the same time, in both orders
      et(amt = 100, cmt = "depot", time = 2) |> et(time = 2, evid = 3),
      et(time = 2, evid = 3) |> et(amt = 100, cmt = "depot", time = 2),
      # ss = 3, addl and evid = 4
      et(amt = 100, dur = 2, cmt = "depot", time = 0, ss = 1, ii = 12) |>
        et(amt = 10, cmt = "central", time = 2, ss = 3, ii = 12),
      et(amt = 100, dur = 2, cmt = "depot", time = 0, ii = 3, addl = 3) |>
        et(time = 4, evid = 3),
      et(amt = 100, rate = 50, cmt = "depot", time = 0, ss = 2, ii = 12) |>
        et(amt = 10, cmt = "central", time = 2, evid = 4),
      # a cancel record at the arrival: the arrival is given first, except at
      # a reset
      et(amt = 100, dur = 2, ss = 1, ii = 12, cmt = "depot", time = 0) |>
        et(amt = 10, dur = 1, ss = 1, ii = 12, cmt = "central", time = 5),
      # co-timed steady-state infusions into one compartment
      et(amt = 100, dur = 2, ss = 1, ii = 12, cmt = "depot", time = 0) |>
        et(amt = 50, dur = 2, ss = 2, ii = 12, cmt = "depot", time = 0)
    )
    for (e in .cases) {
      for (rcp in c(TRUE, FALSE)) {
        for (sadt in c(TRUE, FALSE)) {
          for (tie in c("evid", "data")) {
            .run(
              e,
              resetCancelsPending = rcp,
              ssAtDoseTime = sadt,
              tieOrder = tie,
              ss2cancelAllPending = TRUE
            )
          }
        }
      }
    }
    # a reset at the arrival cancels it; with tieOrder = "data" the arrival
    # comes first (the lhs keeps tlast() past a reset)
    e <- et(amt = 100, dur = 2, ss = 1, ii = 12, cmt = "depot", time = 0) |>
      et(time = 5, evid = 3)
    for (rcp in c(TRUE, FALSE)) {
      s <- .run(e, resetCancelsPending = rcp)
      expect_equal(s$dn, rep(0, 5))
      s <- .run(e, resetCancelsPending = rcp, tieOrder = "data", tl = FALSE)
      expect_equal(s$dn, c(0, 0, 1, 1, 1))
    }
    # the lhs of a dosing record and of several subjects
    e <- .cases[[3]]
    s <- .run(e)
    .obs <- c(1.9, 4.5, 6.8, 9.5, 11.5)
    d1 <- as.data.frame(et(e, .obs))
    d2 <- as.data.frame(et(.cases[[2]], .obs))
    d1$id <- 1L
    d2$id <- 2L
    .cols <- union(names(d1), names(d2))
    d1[setdiff(.cols, names(d1))] <- NA
    d2[setdiff(.cols, names(d2))] <- NA
    e2 <- rbind(d1[, .cols], d2[, .cols])
    s2 <- suppressWarnings(rxSolve(m, e2, c(lag = 5, lag2 = 4), atol = 1e-10, rtol = 1e-10, cores = 2))
    expect_equal(s2$cdn, s2$dn, tolerance = 1e-4)
    expect_equal(s2$dn[s2$id == 1], s$dn)
    s3 <- suppressWarnings(rxSolve(m, et(e, c(1.9, 4.5, 6.8, 9.5, 11.5)), c(lag = 5, lag2 = 4), addDosing = TRUE))
    expect_equal(s3$dn[s3$evid == 0], s$dn)
  })
})
