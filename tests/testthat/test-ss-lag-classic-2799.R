rxTest({
  # a start of the same rate that either the ss start or it could own a stop
  # by: the table solves as it does written out row by row (rxode2#2799)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .h <- .h[.h$evid %% 100 != 1, ]
  .at <- .ssLagAt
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
      .ssLagExpectWritten(.m, rbind(.h, .s, .late, .extra), .o)
    }
  })
  test_that("a same-rate start before the ss start, stopped after its repeating stop", {
    .ssLagExpectWritten(.m, rbind(.at(.h, 10), .at(.s, 10), .at(.late, 10), .at(.st, 5), .at(.sp, 45)), .o)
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
      .ssLagExpectWritten(.m, .d, .o)
    }
  })
  test_that("an infusion longer than ii with a plain infusion in its first interval", {
    # either start could own either stop: the table reads as written out
    .ssLagExpectWritten(.m, rbind(.ssLagAddl(.m, .ssLagDose("drate", 600, 1)), .at(.st, 1), .at(.sp, -2)), .o)
  })
  test_that("a later ss record keeps its own stop when an earlier plain start is open", {
    # an ss stop row's repeats close the earliest open start, as written out
    # (nothing here is paired provisionally)
    .s2 <- .at(rbind(.h, .st), 12)
    .ssLagExpectWritten(
      .m,
      rbind(.h, .s, .at(.st, 10), transform(.sp, ii = 24, addl = 2), .s2, .at(.sp, 9), .at(.sp, 35)),
      .o
    )
  })
})
