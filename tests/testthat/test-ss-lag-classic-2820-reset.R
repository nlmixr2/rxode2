rxTest({
  # hand-encoded classic ss infusions around an evid=3 reset: a start the reset
  # ended without a stop does not count as open after it (rxode2#2820)
  .m <- suppressMessages(.ssLagMod("drate"))
  .o <- transform(.ssLagHandObs, addl = 0, time = .ssLagHandObs$time * 3)
  .h <- transform(.ssLagHand(.m, .ssLagDose("drate", 100, 1)), addl = 0)
  .st <- .h[.h$evid %% 100 == 1 & .h$amt > 0, ]
  .sp <- .h[.h$evid %% 100 == 1 & .h$amt < 0, ]
  .start <- function(at) transform(.st, time = at)
  .stop <- function(at) transform(.sp, time = at)
  .reset <- function(at) transform(.st, time = at, amt = 0, evid = 3)
  .ss <- function(...) .ssLagSeries(.m, ...)
  .sorted <- function(d) d[order(d$time), ]
  # `d` solves as `want`, both finite
  .same <- function(d, want) {
    .got <- .ssLagSolve(.m, d, NULL)
    expect_true(all(is.finite(.got)))
    expect_equal(.got, .ssLagSolve(.m, want, NULL), tolerance = 1e-5)
  }
  test_that("a start left open before a reset that restarts time", {
    .occ2 <- .sorted(rbind(.ss(600, 24, 10, 2, 40, 2), .o))
    .end <- transform(.o[1, ], time = 50)
    .same(rbind(.start(20), .end, .reset(0), .occ2), rbind(.start(20), .stop(49), .end, .reset(0), .occ2))
    # a stop only the start before the reset can own
    .same(
      rbind(.start(20), .end, .reset(0), .sorted(rbind(.occ2, .stop(4)))),
      rbind(.start(20), .stop(49), .end, .reset(0), .occ2)
    )
  })
  test_that("a start left open before a reset that does not restart time", {
    .a <- .ss(600, 24, 10, 2, 40, 2)
    # read in time order, or not
    .d <- rbind(.start(5), .reset(8), .a, .o)
    .want <- rbind(.start(5), .stop(5.5), .reset(8), .a, .o)
    .same(.sorted(.d), .want)
    .same(rbind(.a, .start(5), .reset(8), .o), .want)
    .same(.ssLagExpand(rbind(.a, .start(5), .reset(8), .o)), .want)
    # its stop follows the reset
    .same(rbind(.start(5), .stop(12), .reset(8), .a, .o), .want)
    .same(
      .sorted(rbind(.start(5), .stop(12), .reset(8), .ss(600, 24, 10, 0, 40), .o)),
      rbind(.start(5), .stop(5.5), .reset(8), .ss(600, 24, 10, 0, 40), .o)
    )
  })
  test_that("infusions written dose by dose after the reset keep their own stops", {
    # nested: time order alone would swap their stops
    for (.d in list(
      rbind(.ss(600, 24, 10, 0, 40), .ss(40, 24, 12, 0, 14)),
      rbind(.ss(600, 24, 10, 2, 40, 2), .ss(40, 12, 12, 2, 14, 2))
    )) {
      .same(rbind(.start(5), .reset(8), .d, .o), rbind(.start(5), .stop(5.5), .reset(8), .d, .o))
    }
  })
})
