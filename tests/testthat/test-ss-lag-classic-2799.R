rxTest({
  # a plain start of the same rate written after a repeating stop can take
  # the stop that, in time order, is the ss start's: the table then solves as
  # it does written out row by row (rxode2#2799)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .h <- .h[.h$evid %% 100 != 1, ]
  .at <- function(r, t, ...) transform(r, time = r$time + t, ...)
  # each row with addl written out as its repeats, in place
  .expand <- function(d) {
    do.call(
      rbind,
      lapply(seq_len(nrow(d)), function(i) {
        .r <- d[i, ]
        if (.r$addl == 0) {
          return(.r)
        }
        .ii <- if (.r$evid %% 100 == 1) 0 else .r$ii
        do.call(rbind, lapply(0:.r$addl, function(k) transform(.r, time = .r$time + k * .r$ii, ii = .ii, addl = 0)))
      })
    )
  }
  .s <- transform(.st, ii = 24, addl = 2)
  .late <- .at(.sp, 24, ii = 24, addl = 2)
  test_that("a same-rate start written after a repeating stop does not keep its pairing", {
    for (.extra in list(
      rbind(.at(.st, 1), .sp),
      rbind(.at(.st, 1), .at(.sp, 2)),
      rbind(.at(.st, 3), .at(.sp, -1)),
      # the plain stop is past the ss start's first repeat
      rbind(.at(.st, 1), .at(.sp, 20)),
      # only the stop's addl repeat takes another start
      rbind(.st, .at(.st, 1), .at(.sp, -3, ii = 2, addl = 1)),
      # the plain starts and stops repeat by addl
      rbind(.at(.st, 1, ii = 2, addl = 1), .at(.sp, -3, ii = 2, addl = 1))
    )) {
      .d <- rbind(.h, .s, .late, .extra)
      expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("a same-rate start before the ss start, stopped after its repeating stop", {
    .d <- rbind(.at(.h, 10), .at(.s, 10), .at(.late, 10), .at(.st, 5), .at(.sp, 45))
    expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
    expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
  })
  test_that("the reading does not depend on where the other start is written", {
    for (.d in list(
      # an earlier start with no stop
      rbind(.at(.h, 10), .at(.s, 10), .at(.late, 10), .at(.st, 5)),
      # the plain infusion written before the ss rows
      rbind(.at(.st, 1), .sp, .h, .s, .late),
      rbind(.at(.st, 5), .at(.sp, 45), .at(.h, 10), .at(.s, 10), .at(.late, 10)),
      # another ss start that does not repeat, with a stop row that does
      rbind(.h, .s, .late, .h, .st, .at(.st, 4), .at(.sp, -3, ii = 4, addl = 1))
    )) {
      expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("two provisional pairings read the same in either row order", {
    # the ss records and start of hand table p from t0, repeating every `by`,
    # with a stop row at stopAt repeating alike
    .grp <- function(p, t0, by, stopAt) {
      .s0 <- .at(p[p$evid %% 100 == 1 & p$amt > 0, ], t0)
      .s0$ii <- by
      .s0$addl <- 2
      .p0 <- p[p$evid %% 100 == 1 & p$amt < 0, ]
      .p0$time <- stopAt
      .p0$ii <- by
      .p0$addl <- 2
      rbind(.at(p[p$evid %% 100 != 1, ], t0), .s0, .p0)
    }
    .hand <- function(by) {
      transform(.ssLagHand(.m, transform(.ssLagDose("drate", 100, 1), ii = by)), addl = 0)
    }
    .ga <- .grp(.hand(24), 10, 24, 40)
    .gb <- .grp(.hand(12), 12, 12, 26)
    .p <- rbind(.at(.st, 5), .at(.sp, 30))
    .first <- .ssLagSolve(.m, rbind(.ga, .gb, .p), .o)
    expect_true(all(is.finite(.first)))
    expect_equal(.ssLagSolve(.m, rbind(.gb, .ga, .p), .o), .first, tolerance = 1e-5)
    expect_equal(.first, .ssLagSolve(.m, .expand(rbind(.ga, .gb, .p)), .o), tolerance = 1e-5)
  })
  test_that("a plain infusion before an evid=3 reset does not cross a later ss pairing", {
    # in time order before the reset, it ends before the ss start
    .reset <- transform(.st, time = 0, amt = 0, evid = 3)
    .occ2 <- rbind(.at(.h, 10), .at(.s, 10), .at(.late, 10), .o)
    .occ2 <- .occ2[order(.occ2$time), ]
    .solve <- function(d) {
      .r <- suppressMessages(suppressWarnings(rxSolve(.m, d, returnType = "data.frame")))
      .r$central[.r$resetno == 2]
    }
    .got <- .solve(rbind(.at(.st, 20), .at(.sp, 20), .reset, .occ2))
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .solve(rbind(transform(.o[1, ], time = 25), .reset, .occ2)), tolerance = 1e-5)
  })
  # the records of an ss dose of amt repeating every `by` from t0 (addl
  # times), with one stop row at stopAt repeating stopAddl times
  .ss <- function(amt, by, t0, addl, stopAt, stopAddl = 0) {
    .p <- transform(.ssLagHand(.m, transform(.ssLagDose("drate", amt, 1), ii = by)), addl = 0)
    .s0 <- .p[.p$evid %% 100 == 1 & .p$amt > 0, ]
    .s0$time <- t0
    .s0$ii <- if (addl > 0) by else 0
    .s0$addl <- addl
    .p0 <- .p[.p$evid %% 100 == 1 & .p$amt < 0, ]
    .p0$time <- stopAt
    .p0$ii <- if (stopAddl > 0) by else 0
    .p0$addl <- stopAddl
    rbind(.at(.p[.p$evid %% 100 != 1, ], t0), .s0, .p0)
  }
  test_that("a pair settled at read is left out, however its stops are written", {
    .a <- .ss(280, 12, 10, 2, 24, 2)
    .p <- rbind(transform(.st, time = 12), transform(.sp, time = 20))
    .one <- rbind(.ss(420, 48, 5, 1, 26, 1), .a, .p)
    .two <- rbind(.ss(420, 48, 5, 1, 26), transform(.sp, time = 74), .a, .p)
    .want <- .ssLagSolve(.m, .expand(.one), .o)
    expect_true(all(is.finite(.want)))
    expect_equal(.ssLagSolve(.m, .one, .o), .want, tolerance = 1e-5)
    expect_equal(.ssLagSolve(.m, .two, .o), .want, tolerance = 1e-5)
  })
  test_that("co-timed provisional pairings read as written out when one drops", {
    .a <- .ss(600, 24, 0, 2, 30, 2)
    .b <- .ss(280, 12, 0, 2, 14, 2)
    .p <- rbind(transform(.st, time = 1), transform(.sp, time = 20))
    .q <- rbind(transform(.st, time = 1), transform(.sp, time = 25))
    .p0 <- rbind(transform(.st, time = 0), transform(.sp, time = 9))
    .c <- .ss(140, 12, 0, 2, 14, 2)
    .a1 <- .ss(600, 24, 1, 2, 40, 2)
    .q2 <- rbind(transform(.st, time = 2), transform(.sp, time = 25))
    for (.d in list(
      rbind(.a, .b, .p),
      rbind(.b, .a, .p),
      # a plain start co-timed with both, written first
      rbind(.p0, .a, .ss(400, 12, 0, 2, 20, 2), .q),
      # a third pairing drops while the co-timed two stay provisional
      rbind(.ss(400, 12, 0, 2, 20, 2), .c, .a1, .q2)
    )) {
      expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("three provisional pairings read as written out when one drops", {
    .c <- .ss(600, 24, 0, 2, 30, 2)
    .b <- .ss(280, 12, 1, 2, 15, 2)
    .a <- .ss(1200, 48, 2, 1, 62, 1)
    .p <- rbind(transform(.st, time = 4), transform(.sp, time = 35))
    for (.d in list(rbind(.c, .b, .a, .p), rbind(.a, .b, .c, .p))) {
      expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("a settled series' repeats are ranked once a pairing drops", {
    .c <- .ss(400, 24, 0, 2, 20, 2)
    .a <- .ss(600, 24, 25, 2, 55, 2)
    .b <- .ss(140, 5, 30, 2, 37, 2)
    .p <- rbind(transform(.st, time = 32), transform(.sp, time = 34))
    for (.d in list(rbind(.c, .a, .b, .p), rbind(.c, .b, .a, .p))) {
      expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
      expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
    }
  })
  test_that("a dropped pairing before an evid=3 reset leaves the next occasion alone", {
    .reset <- transform(.st, time = 0, amt = 0, evid = 3)
    .occ2 <- rbind(.ss(40, 12, 0, 2, 2, 2), .ss(600, 24, 3, 2, 33, 2), .o)
    .occ2 <- .occ2[order(.occ2$time), ]
    .solve <- function(d) {
      .r <- suppressMessages(suppressWarnings(rxSolve(.m, d, returnType = "data.frame")))
      .r[.r$resetno == 2, "central"]
    }
    .occ1 <- rbind(
      transform(.st, time = 0, ii = 12, addl = 1),
      transform(.sp, time = 2, ii = 12, addl = 1),
      .ss(600, 24, 10, 2, 40, 2),
      transform(.o[1, ], time = 100)
    )
    .occ1 <- .occ1[order(.occ1$time), ]
    .got <- .solve(rbind(.occ1, .reset, .occ2))
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .solve(rbind(transform(.o[1, ], time = 100), .reset, .occ2)), tolerance = 1e-5)
  })
  test_that("a start left open by an evid=3 reset does not take a later ss stop", {
    .reset <- transform(.st, time = 0, amt = 0, evid = 3)
    .occ2 <- rbind(.ss(600, 24, 10, 2, 40, 2), .o)
    .occ2 <- .occ2[order(.occ2$time), ]
    .solve <- function(d) {
      .r <- suppressMessages(suppressWarnings(rxSolve(.m, d, returnType = "data.frame")))
      .r[.r$resetno == 2 & .r$time < 60, "central"]
    }
    # a plain infusion that ended, and a start left open, before the reset;
    # only the ss dose's own pairing is checked, as the existing pairing
    # still gives its later repeats to the open start (rxode2#2820)
    .got <- .solve(rbind(
      transform(.st, time = 20),
      transform(.sp, time = 25),
      transform(.st, time = 50),
      .reset,
      .occ2
    ))
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .solve(rbind(transform(.o[1, ], time = 50), .reset, .occ2)), tolerance = 1e-5)
  })
  test_that("a later ss record keeps its own stop when an earlier plain start is open", {
    # an ss stop row's repeats close the earliest open start, as written out
    # (nothing here is paired provisionally)
    .s2 <- .at(rbind(.h, .st), 12)
    .d <- rbind(.h, .s, .at(.st, 10), transform(.sp, ii = 24, addl = 2), .s2, .at(.sp, 9), .at(.sp, 35))
    expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
    expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
  })
  test_that("an infusion longer than ii with a plain infusion in its first interval", {
    # either start could own either stop: the table reads as written out
    .a <- .ssLagAddl(.m, .ssLagDose("drate", 600, 1))
    .d <- rbind(.a, .at(.st, 1), .at(.sp, -2))
    expect_true(all(is.finite(.ssLagSolve(.m, .d, .o))))
    expect_equal(.ssLagSolve(.m, .d, .o), .ssLagSolve(.m, .expand(.d), .o), tolerance = 1e-5)
  })
  # the classic records of an ss dose row repeating every 12 by addl
  .every12 <- function(d) {
    .hb <- transform(.ssLagHand(.m, d), addl = 0)
    .rep <- .hb$ii == 0 & .hb$evid %% 100 == 1
    .hb$ii[.rep] <- 12
    .hb$addl[.rep] <- 2
    .hb
  }
  .oData <- transform(.ssLagObs, addl = 0, time = .ssLagObs$time * 3)
  test_that("a twin series' own stop repeats do not withdraw the pairing", {
    # the twin repeats every 12: its stop repeats close its own starts, as
    # its infusion lasts 2, or 14 (longer than its ii), from 0 or from 3
    .a <- .ssLagDose("drate", 600, 1)
    for (.b in list(
      transform(.ssLagDose("drate", 40, 2), ii = 12),
      transform(.ssLagDose("drate", 280, 2), ii = 12),
      transform(.ssLagDose("drate", 280, 2), ii = 12, time = 3)
    )) {
      .want <- .ssLagSolve(.m, transform(rbind(.a, .b), addl = 2), .oData)
      expect_true(all(is.finite(.want)))
      for (.order in list(c(1, 2), c(2, 1))) {
        .d <- list(.ssLagAddl(.m, .a), .every12(.b))[.order]
        expect_equal(.ssLagSolve(.m, do.call(rbind, .d), .o), .want, tolerance = 1e-5)
      }
    }
    # nor when an earlier plain start is open at the twin's stop repeat
    .b <- transform(.ssLagDose("drate", 40, 2), ii = 12)
    .p <- transform(.st, time = 10)
    .d <- rbind(.ssLagAddl(.m, .a), .p, .every12(.b), transform(.sp, time = 40))
    .want <- .ssLagSolve(
      .m,
      rbind(transform(rbind(.a, .b), addl = 2), transform(.a, time = 10, ss = 0, ii = 0, addl = 0)),
      .oData
    )
    expect_equal(.ssLagSolve(.m, .d, .o), .want, tolerance = 1e-5)
  })
})
