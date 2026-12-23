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
  # c(start, stop) times of the ss dose starting at `at`
  .stopOf <- function(d, at) {
    .e <- suppressWarnings(etTrans(rbind(d, transform(.o[1, ], time = 400)), .m, keepDosingOnly = TRUE))
    .p <- matrix(as.integer(attr(.e, "rxInfPair")), nrow = 2)
    .e$TIME[.p[2, .e$TIME[.p[1, ]] == at]]
  }
  test_that("a start the reset ended keeps a stop only it could own when read", {
    .d <- rbind(.ss(900, 60, 5, 0, 50), .start(2), .start(10), .reset(30))
    expect_equal(.stopOf(.d, 5), 50)
    .d <- rbind(.ss(900, 60, 5, 0, 50), .ss(920, 60, 6, 0, 52), .start(2), .start(10), .start(12), .reset(30))
    expect_equal(.stopOf(.d, 5), 50)
    expect_equal(.stopOf(.d, 6), 52)
    # nor does a plain infusion the reset ended, whose stop was read, count
    .d <- rbind(.start(5), .stop(50), .ss(920, 60, 6, 0, 52), .start(2), .start(10), .start(12), .reset(30))
    expect_equal(.stopOf(.d, 6), 52)
    # nor does that stop close one of the start's repeats too
    .z <- .ss(40, 12, 45, 0, 47)
    .d <- rbind(.z[-nrow(.z), ], .ss(700, 12, 5, 2, 40, 2), .z[nrow(.z), ], .start(10), .reset(30))
    expect_equal(.stopOf(.d, 45), 47)
    # its repeats close the start's, ended or not
    .d <- rbind(
      .z[-nrow(.z), ],
      .ss(700, 12, 5, 2, 40, 2),
      .z[nrow(.z), ],
      .start(18),
      .start(19),
      .reset(30)
    )
    expect_equal(.stopOf(.d, 45), 47)
  })
  test_that("a start the reset ended does not take a later start's stop", {
    # the stop at 50 could be either start's, and that at 60 is read before its start
    .b <- .ss(20, 60, 10, 0, 11)
    .d <- rbind(.b[-nrow(.b), ], .start(20), .reset(30), .stop(50), .stop(60), .start(55))
    expect_equal(.stopOf(.d, 55), 60)
    # nor when another ss record's start is open too
    .w <- .ss(40, 60, 40, 0, 42)
    .d <- rbind(.w[-nrow(.w), ], .b[-nrow(.b), ], .start(45), .reset(30), .stop(50), .stop(42))
    expect_equal(.stopOf(.d, 40), 42)
    # nor when the reset ended the other start open with it
    .d <- rbind(.b[-nrow(.b), ], .start(20), .reset(30), .stop(60), .w[-nrow(.w), ], .stop(25))
    expect_equal(.stopOf(.d, 40), 60)
  })
  test_that("ss = 3 records are linked as ss = 1 records are", {
    .d <- rbind(.ss(600, 48, 0, 0, 30), .ss(40, 48, 12, 0, 14))
    .d3 <- transform(.d, evid = ifelse(evid %% 100 == 9, evid + 3, evid))
    expect_true(any(.d3$evid %% 100 == 12))
    expect_equal(.stopOf(.d3, 0), 30)
    expect_equal(.stopOf(.d3, 12), 14)
  })
})
