rxTest({
  # A grouped series (a classic start row with addl, then its stop row) written
  # after a later start of its evid and rate: that start cannot have the
  # series' stop, so the series still repeats as its rows pair (rxode2#2817)
  .m <- suppressMessages(rxode2(function() {
    ini({
      cl <- 1
      v <- 10
    })
    model({
      alag(central) <- 2
      f(central) <- 0.5
      d / dt(central) <- -cl / v * central
    })
  }))
  .warn <- "which stop is whose"
  .row <- function(time, evid, amt, ii = 0, addl = 0, rate = 0, ss = 0) {
    data.frame(
      id = 1,
      time = time,
      amt = amt,
      ii = ii,
      addl = addl,
      evid = evid,
      cmt = "central",
      rate = rate,
      ss = ss
    )
  }
  .ss <- function(time, f) {
    rbind(.row(time, 10099 + 10 * f, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20))
  }
  .series <- function(start, stop, ii, addl = 1) {
    rbind(.row(start, 10101, 20, ii, addl), .row(stop, 10101, -20, ii, addl))
  }
  .o <- .row(seq(0.5, 60, by = 0.5), 0, 0)
  .solve <- function(d) rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central

  test_that("a grouped series written inside a later ss dose solves as its dose rows (#2817)", {
    for (.f in 1:2) {
      .dose <- .row(10, 1, 40, 24, rate = 20, ss = .f)
      # the repeat (8 to 13) spans the ss stop
      .hand <- rbind(.ss(10, .f), .series(0, 5, 8), .row(12, 10101, -20))
      expect_no_warning(.got <- .solve(.hand))
      expect_equal(
        .got,
        .solve(rbind(.row(0, 1, 100, 8, 1, rate = 20), .dose)),
        tolerance = 1e-5,
        label = paste("ss =", .f)
      )
      # two series, the second's repeats at 9 and 15
      .hand <- rbind(.ss(10, .f), .series(0, 5, 8), .series(3, 7, 6, 2), .row(12, 10101, -20))
      expect_no_warning(.got <- .solve(.hand))
      .data <- rbind(.row(0, 1, 100, 8, 1, rate = 20), .row(3, 1, 80, 6, 2, rate = 20), .dose)
      expect_equal(.got, .solve(.data), tolerance = 1e-5, label = paste("two series, ss =", .f))
    }
  })

  test_that("a grouped series written inside a later plain infusion solves as its dose rows (#2817)", {
    .hand <- rbind(
      .row(20, 10101, 20),
      .series(0, 5, 8),
      .row(23, 10101, -20),
      .ss(10, 2),
      .row(12, 10101, -20)
    )
    .data <- rbind(
      .row(20, 1, 60, rate = 20),
      .row(0, 1, 100, 8, 1, rate = 20),
      .row(10, 1, 40, 24, rate = 20, ss = 2)
    )
    expect_no_warning(.got <- .solve(.hand))
    expect_equal(.got, .solve(.data), tolerance = 1e-5)
  })

  test_that("infusions closed before a grouped series do not block it (#2817)", {
    .dose <- .row(10, 1, 40, 24, rate = 20, ss = 2)
    # overlapping infusions; a zero-length one
    .closed <- list(
      rbind(.row(0, 10101, 20), .row(2, 10101, 20), .row(4, 10101, -20), .row(5, 10101, -20)),
      rbind(.row(5, 10101, 20), .row(5, 10101, -20))
    )
    .same <- list(rbind(.row(0, 1, 80, rate = 20), .row(2, 1, 60, rate = 20)), NULL)
    for (.i in seq_along(.closed)) {
      .hand <- rbind(.ss(10, 2), .closed[[.i]], .series(6, 8, 5), .row(12, 10101, -20))
      .data <- rbind(.same[[.i]], .row(6, 1, 40, 5, 1, rate = 20), .dose)
      expect_no_warning(.got <- .solve(.hand))
      expect_equal(.got, .solve(.data), tolerance = 1e-5, label = paste("table", .i))
    }
  })

  test_that("a backwards table that does not say whose stop is whose still warns (#2817)", {
    .warns <- list(
      # the ss start (at 4) is open by the series' stop (at 5)
      rbind(.ss(4, 1), .series(0, 5, 8), .row(9, 10101, -20)),
      # ... or starts at it
      rbind(.ss(5, 1), .series(0, 5, 8), .row(9, 10101, -20)),
      # an earlier plain start is open behind a later one
      rbind(.row(1, 10101, 20), .ss(10, 1), .series(2, 5, 8), .row(12, 10101, -20), .row(7, 10101, -20)),
      # a stop (at 5) before the open start (at 10) does not close it
      rbind(
        .row(10, 10101, 20),
        .row(5, 10101, -20),
        .row(30, 10101, 20),
        .series(9, 14, 6),
        .ss(16, 1),
        .row(12, 10101, -20),
        .row(18, 10101, -20),
        .row(33, 10101, -20),
        .row(0, 10101, 20)
      ),
      # the stop row is written before its start row
      rbind(.series(0, 5, 8)[2:1, ], .ss(10, 1), .row(12, 10101, -20)),
      # the ss dose is written between the series' rows
      rbind(.series(0, 5, 8)[1, ], .ss(10, 1), .row(12, 10101, -20), .series(0, 5, 8)[2, ])
    )
    for (.i in seq_along(.warns)) {
      expect_warning(etTrans(rbind(.warns[[.i]], .row(40, 0, 0)), .m), .warn, label = paste("table", .i))
    }
  })
})
