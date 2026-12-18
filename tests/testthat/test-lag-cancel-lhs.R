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
})
