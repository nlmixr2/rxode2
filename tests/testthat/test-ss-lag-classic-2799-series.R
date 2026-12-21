rxTest({
  # several hand-encoded ss series of one rate: a provisional pairing is kept
  # only when time order agrees, as the table reads written out row by row,
  # with the pairs settled at read and evid=3 occasions taken into account
  # (rxode2#2799)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .ss <- function(...) .ssLagSeries(.m, ...)
  # a plain infusion from `from` to `to`
  .plain <- function(from, to) rbind(transform(.st, time = from), transform(.sp, time = to))
  test_that("two provisional pairings read the same in either row order", {
    .ga <- .ss(100, 24, 10, 2, 40, 2)
    .gb <- .ss(100, 12, 12, 2, 26, 2)
    .first <- .ssLagSolve(.m, rbind(.ga, .gb, .plain(5, 30)), .o)
    expect_equal(.ssLagSolve(.m, rbind(.gb, .ga, .plain(5, 30)), .o), .first, tolerance = 1e-5)
    .ssLagExpectWritten(.m, rbind(.ga, .gb, .plain(5, 30)), .o)
  })
  test_that("a pair settled at read is left out, however its stops are written", {
    .a <- .ss(280, 12, 10, 2, 24, 2)
    .one <- rbind(.ss(420, 48, 5, 1, 26, 1), .a, .plain(12, 20))
    .two <- rbind(.ss(420, 48, 5, 1, 26), transform(.sp, time = 74), .a, .plain(12, 20))
    .ssLagExpectWritten(.m, .one, .o)
    expect_equal(.ssLagSolve(.m, .two, .o), .ssLagSolve(.m, .one, .o), tolerance = 1e-5)
  })
  test_that("co-timed provisional pairings read as written out when one drops", {
    .a <- .ss(600, 24, 0, 2, 30, 2)
    .b <- .ss(280, 12, 0, 2, 14, 2)
    for (.d in list(
      rbind(.a, .b, .plain(1, 20)),
      rbind(.b, .a, .plain(1, 20)),
      # a plain start co-timed with both, written first
      rbind(.plain(0, 9), .a, .ss(400, 12, 0, 2, 20, 2), .plain(1, 25)),
      # a third pairing drops while the co-timed two stay provisional
      rbind(.ss(400, 12, 0, 2, 20, 2), .ss(140, 12, 0, 2, 14, 2), .ss(600, 24, 1, 2, 40, 2), .plain(2, 25))
    )) {
      .ssLagExpectWritten(.m, .d, .o)
    }
  })
  test_that("three provisional pairings read as written out when one drops", {
    .c <- .ss(600, 24, 0, 2, 30, 2)
    .b <- .ss(280, 12, 1, 2, 15, 2)
    .a <- .ss(1200, 48, 2, 1, 62, 1)
    .ssLagExpectWritten(.m, rbind(.c, .b, .a, .plain(4, 35)), .o)
    .ssLagExpectWritten(.m, rbind(.a, .b, .c, .plain(4, 35)), .o)
  })
  test_that("a settled series' repeats are ranked once a pairing drops", {
    .c <- .ss(400, 24, 0, 2, 20, 2)
    .a <- .ss(600, 24, 25, 2, 55, 2)
    .b <- .ss(140, 5, 30, 2, 37, 2)
    .ssLagExpectWritten(.m, rbind(.c, .a, .b, .plain(32, 34)), .o)
    .ssLagExpectWritten(.m, rbind(.c, .b, .a, .plain(32, 34)), .o)
  })
  # the central amounts of a solve in the occasion after an evid=3 reset
  .reset <- transform(.st, time = 0, amt = 0, evid = 3)
  .afterReset <- function(d, before = Inf) {
    .r <- suppressMessages(suppressWarnings(rxSolve(.m, d, returnType = "data.frame")))
    .r[.r$resetno == 2 & .r$time < before, "central"]
  }
  .sorted <- function(d) d[order(d$time), ]
  test_that("a dropped pairing before an evid=3 reset leaves the next occasion alone", {
    .occ2 <- .sorted(rbind(.ss(40, 12, 0, 2, 2, 2), .ss(600, 24, 3, 2, 33, 2), .o))
    .occ1 <- .sorted(rbind(
      transform(.st, time = 0, ii = 12, addl = 1),
      transform(.sp, time = 2, ii = 12, addl = 1),
      .ss(600, 24, 10, 2, 40, 2),
      transform(.o[1, ], time = 100)
    ))
    .got <- .afterReset(rbind(.occ1, .reset, .occ2))
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .afterReset(rbind(transform(.o[1, ], time = 100), .reset, .occ2)), tolerance = 1e-5)
  })
  test_that("a start left open by an evid=3 reset does not take a later ss stop", {
    .occ2 <- .sorted(rbind(.ss(600, 24, 10, 2, 40, 2), .o))
    # a plain infusion that ended, and a start left open, before the reset;
    # only the ss dose's own pairing is checked, as the existing pairing
    # still gives its later repeats to the open start (rxode2#2820)
    .got <- .afterReset(rbind(.plain(20, 25), transform(.st, time = 50), .reset, .occ2), 60)
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .afterReset(rbind(transform(.o[1, ], time = 50), .reset, .occ2), 60), tolerance = 1e-5)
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
    .d <- rbind(.ssLagAddl(.m, .a), transform(.st, time = 10), .every12(.b), transform(.sp, time = 40))
    .want <- .ssLagSolve(
      .m,
      rbind(transform(rbind(.a, .b), addl = 2), transform(.a, time = 10, ss = 0, ii = 0, addl = 0)),
      .oData
    )
    expect_equal(.ssLagSolve(.m, .d, .o), .want, tolerance = 1e-5)
  })
})
