rxTest({
  # A zero-length grouped classic series (its start and stop rows at one time,
  # both with addl) in a lagged compartment pairs like any other grouped
  # series, so a later ss stop is its own (rxode2#2816)
  .m <- suppressMessages(rxode2(function() {
    ini({
      cl <- 1
      v <- 10
    })
    model({
      alag(central) <- 2
      d / dt(central) <- -cl / v * central
    })
  }))
  # with f() each pairing changes the solve
  .mf <- suppressMessages(rxode2(function() {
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
  .zero <- function(time, ii, addl) rbind(.row(time, 10101, 20, ii, addl), .row(time, 10101, -20, ii, addl))
  .ss <- function(time, stop, ss = 1) {
    rbind(
      .row(time, 10099 + 10 * ss, 20, 24),
      .row(time, 10108, -20, 24),
      .row(time, 10101, 20),
      .row(stop, 10101, -20)
    )
  }
  .solve <- function(m, d) {
    rxSolve(m, rbind(d, .row(seq(0.5, 60, by = 0.5), 0, 0)), returnType = "data.frame")$central
  }
  test_that("a zero-length grouped series with addl pairs and does not warn (#2816)", {
    .dose <- function(ss = 1) .row(10, 1, 40, 24, rate = 20, ss = ss)
    .cases <- list(
      "repeat before the ss dose" = list(rbind(.zero(0, 8, 1), .ss(10, 12)), .dose()),
      "repeat at the ss start" = list(rbind(.zero(2, 8, 1), .ss(10, 12)), .dose()),
      "repeat inside the ss infusion" = list(rbind(.zero(3, 8, 1), .ss(10, 12)), .dose()),
      "repeat at the ss stop" = list(rbind(.zero(4, 8, 1), .ss(10, 12)), .dose()),
      "three repeats" = list(rbind(.zero(0, 8, 3), .ss(10, 12)), .dose()),
      "ss = 2" = list(rbind(.zero(3, 8, 1), .ss(10, 12, 2)), .dose(2)),
      "two series" = list(rbind(.zero(0, 8, 1), .zero(3, 8, 1), .ss(10, 12)), .dose()),
      "two series at one time" = list(rbind(.zero(3, 8, 1), .zero(3, 8, 1), .ss(10, 12)), .dose()),
      "before a series with a duration" = list(
        rbind(.zero(1, 8, 1), .row(2, 10101, 20, 9, 1), .row(5, 10101, -20, 9, 1), .ss(10, 12)),
        rbind(.row(2, 1, 60, 9, 1, rate = 20), .dose())
      ),
      "repeat inside a plain infusion" = list(
        rbind(.zero(3, 8, 1), .row(10, 10101, 20), .row(12, 10101, -20)),
        .row(10, 1, 40, rate = 20)
      )
    )
    for (.n in names(.cases)) {
      for (.mod in list(.m, .mf)) {
        expect_no_warning(.got <- .solve(.mod, .cases[[.n]][[1]]))
        expect_equal(.got, .solve(.mod, .cases[[.n]][[2]]), tolerance = 1e-4, label = .n)
      }
    }
  })
  test_that("zero-length rows that are not a series still warn (#2816)", {
    .warns <- list(
      # another start is open: the stop row may be its
      rbind(.row(0, 10101, 20), .zero(3, 8, 1), .row(6, 10101, -20), .ss(10, 12)),
      # ... an ss start at that time
      rbind(.ss(0, 0)[1:3, ], .zero(0, 8, 1), .row(5, 10101, -20), .ss(10, 12)),
      # another infusion's repeat start is left open at the series' own time
      rbind(
        .row(0, 10101, 20, 8, 1),
        .row(2, 10101, -20),
        .zero(8, 24, 1),
        .ss(10, 12),
        .row(14, 10101, -20)
      ),
      # the stop row does not repeat
      rbind(.row(0, 10101, 20, 8, 1), .row(0, 10101, -20), .ss(10, 12), .row(13, 10101, -20)),
      # fewer stops than starts
      rbind(.row(0, 10101, 20, 8, 2), .row(0, 10101, -20, 8, 1), .ss(18, 20), .row(22, 10101, -20)),
      # a reset between the rows
      rbind(.row(0, 10101, 20, 8, 1), .row(0, 3, 0), .row(0, 10101, -20, 8, 1), .ss(10, 12))
    )
    for (.p in .warns) {
      expect_warning(etTrans(rbind(.p, .row(60, 0, 0)), .m), "which stop is whose")
    }
  })
})
