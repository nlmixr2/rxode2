rxTest({
  # A time-sorted table of co-timed lagged ss infusions written as classic
  # evids does not say which stop is whose: the same table is written for
  # ss flags 1/2 and 2/1, so etTrans() warns when that changes the answer
  # (rxode2#2751)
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
  .obs <- data.frame(id = 1, time = 0.5, amt = 0, ss = 0, ii = 0, evid = 0, cmt = "central", rate = 0)
  .dose <- function(amt, ss, ii = 24) {
    data.frame(id = 1, time = 0, amt = amt, ss = ss, ii = ii, evid = 1, cmt = "central", rate = 20)
  }
  # the classic records etTrans() makes of the dose rows
  .hand <- function(d) {
    .x <- as.data.frame(etTrans(rbind(d, .obs), .m))
    .x <- .x[.x$EVID >= 100, ]
    rbind(
      data.frame(id = 1, time = .x$TIME, amt = .x$AMT, ii = .x$II, evid = .x$EVID, cmt = "central"),
      .obs[, c("id", "time", "amt", "ii", "evid", "cmt")]
    )
  }
  .warn <- "which stop is whose"
  test_that("time-sorted classic ss twins whose stops matter warn", {
    .t12 <- .hand(rbind(.dose(100, 1), .dose(40, 2)))
    .t21 <- .hand(rbind(.dose(100, 2), .dose(40, 1)))
    # the two regimens give one table
    expect_equal(.t12, .t21)
    expect_warning(etTrans(.t21, .m), .warn)
    expect_warning(etTrans(.t21, .m), "rows: 1, 2$")
    expect_warning(etTrans(.hand(rbind(.dose(100, 1), .dose(40, 1))), .m), .warn)
    expect_warning(etTrans(.hand(rbind(.dose(100, 2, 24), .dose(40, 2, 12))), .m), .warn)
    # ss=2 twins started at different times: a stop at 3 fits both
    expect_warning(etTrans(.hand(rbind(.dose(100, 2), transform(.dose(40, 2), time = 1))), .m), .warn)
    # two subjects, rows interleaved: only the second one's ss records are named
    .s1 <- .hand(rbind(.dose(100, 2), .dose(40, 2)))
    .s2 <- transform(.t21, id = 2)
    .two <- rbind(.s1, .s2)[order(c(seq_len(nrow(.s1)), seq_len(nrow(.s2)) + 0.5)), ]
    .rows <- which(.two$id == 2 & .two$evid %in% c(10109, 10119))
    expect_length(.rows, 2)
    expect_warning(etTrans(.two, .m), paste0("rows: ", paste(.rows, collapse = ", "), "$"))
  })
  test_that("classic ss twins whose stops are known or interchangeable do not warn", {
    # ss=2 twins with one ii add up the same whichever stop each has
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 2), .dose(40, 2))), .m))
    # each dose's records written together
    .g <- rbind(.hand(.dose(100, 2)), .hand(.dose(40, 1)))
    .g <- .g[.g$evid != 0, ]
    expect_no_warning(etTrans(rbind(.g, .obs[, names(.g)]), .m))
  })
  test_that("an open plain start of the same rate makes the stop ambiguous", {
    .row <- function(time, evid, amt, ii = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, evid = evid, cmt = "central")
    }
    .ss <- function(f) rbind(.row(4, f, 20, 24), .row(4, 10108, -20, 24), .row(4, 10101, 20))
    # plain 0->6 and ss 3 h, or plain 0->7 and ss 2 h: one table
    .p <- rbind(.row(0, 10101, 20), .ss(10119), .row(6, 10101, -20), .row(7, 10101, -20), .row(8, 0, 0))
    expect_warning(etTrans(.p, .m), "rows: 2$")
    # ss=2 twins with one ii, and a plain infusion that may take a stop
    .p <- rbind(
      .row(0, 10101, 20),
      .ss(10119),
      .ss(10119),
      .row(6, 10101, -20),
      .row(7, 10101, -20),
      .row(9, 10101, -20),
      .row(10, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
  })
  test_that("open starts are counted at the stop's time, addl repeats included", {
    .row <- function(time, evid, amt, ii = 0, addl = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
    }
    .ss <- function(time, f) {
      rbind(.row(time, f, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20))
    }
    # the plain infusion's repeat starts after the ss stop: no other start is open
    .p <- rbind(
      .row(0, 10101, 20, 48, 1),
      .row(1, 10101, -20),
      .ss(4, 10109),
      .row(7, 10101, -20),
      .row(49, 10101, -20),
      .row(60, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # the stop at 49 closes the repeat: a later ss stop is the only one open
    .p <- rbind(.p[-nrow(.p), ], .ss(60, 10109), .row(63, 10101, -20), .row(70, 0, 0))
    expect_no_warning(etTrans(.p, .m))
    # the plain infusion's repeat (8 to 13) is open at the ss stop, but its
    # stop row repeats with its start row: the repeat stop at 13 is its own,
    # and the ss stop at 12 is the ss record's (#2782)
    .p <- rbind(
      .row(0, 10101, 20, 8, 1),
      .row(5, 10101, -20, 8, 1),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(20, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # ... as when the repeat stops (at 11) inside the ss infusion
    .p$time[2] <- 3
    expect_no_warning(etTrans(.p, .m))
    # ... or a reset (at 18) cuts the stop row's repeats short of the start row's
    .p <- rbind(
      .row(0, 10101, 20, 8, 2),
      .row(5, 10101, -20, 8, 2),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(18, 3, 0),
      .row(25, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # the repeat's stop is not written with it: it may have either stop
    .p <- rbind(
      .row(0, 10101, 20, 8, 1),
      .row(5, 10101, -20),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(13, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
    # a stop row's repeat (at 12) with no repeated start row may be any start's
    .p <- rbind(
      .row(0, 10101, 20),
      .row(1, 10101, 20),
      .row(2, 10101, -20, 10, 1),
      .ss(4, 10109),
      .row(7, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
    # a repeated start row whose repeat no stop row repeats with
    .p <- rbind(
      .row(0, 10101, 20, 8, 1),
      .row(2, 10101, -20),
      .row(5, 10101, -20),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(13, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
    # a repeat stop (at 11) that closes nothing does not hide an open start
    .p <- rbind(
      .row(0, 10101, 20),
      .row(1, 10101, -20, 10, 1),
      .row(12, 10101, 20),
      .ss(12, 10109),
      .row(15, 10101, -20),
      .row(20, 10101, -20),
      .row(22, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
    # the repeat stop (at 11) may be the ss start's own
    .p <- rbind(.row(0, 10101, 20), .row(1, 10101, -20, 10, 1), .ss(10, 10109), .row(13, 10101, -20), .row(20, 0, 0))
    expect_warning(etTrans(.p, .m), .warn)
    # ... also when a plain start follows that repeat stop
    .p <- rbind(
      .row(0, 10101, 20),
      .row(1, 10101, -20, 10, 1),
      .ss(10, 10109),
      .row(12, 10101, 20),
      .row(13, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), "rows: 3$")
    # ss=2 twins with one ii, a plain start that may take a stop, and a repeat stop
    .p <- rbind(
      .row(0, 10101, 20),
      .row(1, 10101, -20, 10, 1),
      .row(9, 10101, 20),
      .ss(10, 10119),
      .ss(10, 10119),
      .row(12, 10101, -20),
      .row(13, 10101, -20),
      .row(14, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
    # a repeated plain infusion closed before the ss start
    .p <- rbind(
      .row(0, 10101, 20, 10, 1),
      .row(2, 10101, -20, 10, 1),
      .ss(20, 10109),
      .row(23, 10101, -20),
      .row(30, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # its repeat stops with the ss infusion: either pairing is the same
    .p <- rbind(
      .row(0, 10101, 20, 10, 1),
      .row(2, 10101, -20, 10, 1),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(20, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # ... with a plain start at 12 too, written before or after the ss stop
    .head <- rbind(.row(0, 10101, 20, 10, 1), .row(2, 10101, -20, 10, 1), .ss(10, 10109))
    .tail <- rbind(.row(20, 10101, -20), .row(30, 0, 0))
    expect_no_warning(etTrans(rbind(.head, .row(12, 10101, 20), .row(12, 10101, -20), .tail), .m))
    expect_no_warning(etTrans(rbind(.head, .row(12, 10101, -20), .row(12, 10101, 20), .tail), .m))
    # a plain infusion repeated back to back: its repeat stop at 24 comes
    # before its repeat start there, and it stops with the ss one at 36
    .p <- rbind(
      .row(0, 10101, 20, 12, 2),
      .row(12, 10101, -20, 12, 2),
      .ss(34, 10109),
      .row(36, 10101, -20),
      .row(40, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # ss=2 twins with one ii and a repeat (10 to 12) that may have the later stop
    .p <- rbind(
      .row(0, 10101, 20, 10, 1),
      .row(2, 10101, -20),
      .row(10, 10101, -20),
      .ss(10, 10119),
      .ss(10, 10119),
      .row(12, 10101, -20),
      .row(12, 10101, -20),
      .row(15, 10101, -20),
      .row(20, 0, 0)
    )
    expect_warning(etTrans(.p, .m), "rows: 4, 7$")
    # ... but not when its stop row repeats with it: the repeat stop at 12 is its own
    .p <- rbind(
      .row(0, 10101, 20, 10, 1),
      .row(2, 10101, -20, 10, 1),
      .ss(10, 10119),
      .ss(10, 10119),
      .row(12, 10101, -20),
      .row(15, 10101, -20),
      .row(20, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # a repeat start at the ss stop's time is not open at it
    .p <- rbind(
      .row(0, 10101, 20, 12, 1),
      .row(6, 10101, -20, 12, 1),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(20, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # a plain infusion that stops with the ss one: either pairing is the same
    .p <- rbind(.row(0, 10101, 20), .ss(4, 10109), .row(7, 10101, -20), .row(7, 10101, -20), .row(8, 0, 0))
    expect_no_warning(etTrans(.p, .m))
    # its other stop never comes: which start has no stop is not known
    .p <- rbind(.row(0, 10101, 20), .ss(4, 10109), .row(7, 10101, -20), .row(8, 0, 0))
    expect_warning(etTrans(.p, .m), .warn)
    # ... named for that subject only, when a clean one follows
    .s2 <- transform(rbind(.ss(4, 10109), .row(7, 10101, -20), .row(8, 0, 0)), id = 2)
    expect_warning(etTrans(rbind(.p, .s2), .m), "rows: 2$")
    # a plain infusion closed before the ss start
    .p <- rbind(.row(0, 10101, 20), .row(2, 10101, -20), .ss(4, 10109), .row(7, 10101, -20), .row(8, 0, 0))
    expect_no_warning(etTrans(.p, .m))
  })
  test_that("twins at different rates each have their own stop", {
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 1), transform(.dose(40, 2), rate = 10))), .m))
  })
  test_that("twins whose stops come at one time swap nothing", {
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 1), .dose(100, 1))), .m))
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 1), .dose(100, 2))), .m))
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 2, 12), .dose(100, 2, 24))), .m))
  })
  test_that("ss=3 twins warn; three ss=2 twins with one ii do not", {
    expect_warning(etTrans(.hand(rbind(.dose(100, 3), .dose(40, 2))), .m), .warn)
    expect_no_warning(etTrans(.hand(rbind(.dose(100, 2), .dose(40, 2), .dose(60, 2))), .m))
  })
  test_that("tables with addl repeats solve as their repeats written out", {
    .row <- function(time, evid, amt, ii = 0, addl = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
    }
    .ss <- function(time, stop) {
      rbind(.row(time, 10109, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20), .row(stop, 10101, -20))
    }
    .plain <- function(start, stop) rbind(.row(start, 10101, 20), .row(stop, 10101, -20))
    .o <- .row(seq(0.5, 40, by = 0.5), 0, 0)
    .solve <- function(d) {
      suppressWarnings(rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central)
    }
    .cases <- list(
      list(
        rbind(.row(0, 10101, 20, 10, 1), .row(2, 10101, -20, 10, 1), .ss(10, 12)),
        rbind(.plain(0, 2), .plain(10, 12), .ss(10, 12))
      ),
      list(
        rbind(.row(0, 10101, 20, 12, 2), .row(12, 10101, -20, 12, 2), .ss(34, 36)),
        rbind(.plain(0, 12), .plain(12, 24), .plain(24, 36), .ss(34, 36))
      ),
      list(
        rbind(.row(0, 10101, 20, 12, 1), .row(6, 10101, -20, 12, 1), .ss(10, 12)),
        rbind(.plain(0, 6), .plain(12, 18), .ss(10, 12))
      ),
      # grouped tables whose repeat (8 to 13, or 8 to 11) overlaps the ss dose (#2782)
      list(
        rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 1), .ss(10, 12)),
        rbind(.plain(0, 5), .ss(10, 12), .plain(8, 13))
      ),
      list(
        rbind(.row(0, 10101, 20, 8, 1), .row(3, 10101, -20, 8, 1), .ss(10, 12)),
        rbind(.plain(0, 3), .ss(10, 12), .plain(8, 11))
      )
    )
    # a plain stop at the ss start's time, written after or before the ss start
    .cases <- c(
      .cases,
      list(
        list(
          rbind(.row(0, 10101, 20), .ss(4, 7)[1:3, ], .row(4, 10101, -20), .row(7, 10101, -20)),
          rbind(.plain(0, 4), .ss(4, 7))
        ),
        list(
          rbind(.plain(0, 4), .ss(4, 7)),
          rbind(.ss(4, 7), .plain(0, 4))
        )
      )
    )
    for (.c in .cases) {
      expect_no_warning(etTrans(rbind(.c[[1]], .o), .m))
      expect_equal(.solve(.c[[1]]), .solve(.c[[2]]), tolerance = 1e-5)
    }
  })
  test_that("a grouped table whose addl repeat overlaps a later ss dose solves as its dose rows (#2782)", {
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
    .o <- .row(seq(0.5, 40, by = 0.5), 0, 0)
    .solve <- function(d) rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central
    for (.f in c(1, 2)) {
      for (.stop in c(3, 5)) {
        .hand <- rbind(
          .row(0, 10101, 20, 8, 1),
          .row(.stop, 10101, -20, 8, 1),
          .row(10, 10109 + 10 * (.f - 1), 20, 24),
          .row(10, 10108, -20, 24),
          .row(10, 10101, 20),
          .row(12, 10101, -20)
        )
        .data <- rbind(.row(0, 1, 20 * .stop, 8, 1, rate = 20), .row(10, 1, 40, 24, rate = 20, ss = .f))
        expect_no_warning(.got <- .solve(.hand))
        expect_equal(.got, .solve(.data), tolerance = 1e-5, label = paste("ss =", .f, "stop =", .stop))
      }
    }
  })
  test_that("a stop row repeats only with the start row right before it (#2782)", {
    .row <- function(time, evid, amt, ii = 0, addl = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
    }
    .ss <- function(time, stop) {
      rbind(.row(time, 10109, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20), .row(stop, 10101, -20))
    }
    .end <- .row(40, 0, 0)
    .warns <- list(
      # another start and stop come between the start row and the stop row
      rbind(.row(0, 10101, 20, 8, 1), .row(2, 10101, -20), .row(3, 10101, 20), .row(5, 10101, -20, 8, 1), .ss(10, 12)),
      # a later stop row does not take a repeat its start row's stop row left
      rbind(
        .row(0, 10101, 20, 8, 2),
        .row(2, 10101, -20, 8, 1),
        .row(5, 10101, 20),
        .row(6, 10101, -20, 8, 2),
        .ss(18, 20)
      ),
      # a different ii
      rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 10, 1), .ss(10, 12)),
      # a stop more than one ii after its start
      rbind(.row(0, 10101, 20, 8, 1), .row(10, 10101, -20, 8, 1), .ss(12, 14)),
      # another start is open beside the start row: the stop row may be its
      rbind(
        .row(0, 10101, 20),
        .row(1, 10101, 20, 8, 1),
        .row(5, 10101, -20, 8, 1),
        .row(7, 10101, -20),
        .ss(10, 15)
      ),
      # a repeat stop (at 4) closes the start row before its stop row
      rbind(
        .row(0, 10101, 20),
        .row(1, 10101, -20, 3, 1),
        .row(2, 10101, 20, 8, 1),
        .row(5, 10101, -20, 8, 1),
        .ss(11, 14)
      ),
      # a reset cuts the stop row's repeat (13) short: the repeat start at 8
      # may have the ss stop
      rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 1), .ss(10, 12), .row(12.5, 3, 0)),
      # a stop row after a reset does not repeat with a start row before it
      rbind(
        .row(0, 10101, 20, 8, 1),
        .row(10, 0, 0),
        .row(0, 3, 0),
        .row(5, 10101, -20, 8, 1),
        .ss(10, 15)
      ),
      # ... nor after a reset and dose (evid = 4)
      rbind(
        .row(0, 10101, 20, 8, 1),
        .row(10, 0, 0),
        .row(0, 4, 100),
        .row(5, 10101, -20, 8, 1),
        .ss(10, 15)
      ),
      # a stop at a started ss record's own time leaves it open beside the start row
      rbind(
        .ss(0, 0)[1:3, ],
        .row(0, 10101, -20),
        .row(1, 10101, 20, 8, 1),
        .row(5, 10101, -20, 8, 1),
        .row(7, 10101, -20)
      ),
      # a repeat stop (at 10) at a later start's time closes nothing: two
      # starts are open beside the start row
      rbind(
        .row(0, 10101, 20),
        .row(2, 10101, -20, 8, 1),
        .row(10, 10101, 20),
        .row(11, 10101, 20, 8, 1),
        .row(13, 10101, -20, 8, 1),
        .row(15, 10101, -20),
        .ss(20, 22)
      ),
      # ... nor the ss start at its time
      rbind(
        .row(0, 10101, 20),
        .row(2, 10101, -20, 8, 1),
        .ss(10, 12)[1:3, ],
        .row(11, 10101, 20),
        .row(12, 10101, -20),
        .row(14, 10101, -20)
      ),
      # a stop row with more repeats than its start row may stop other starts
      rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 2), .ss(10, 12), .row(15, 10101, 20))
    )
    for (.p in .warns) {
      expect_warning(etTrans(rbind(.p, .end), .m), .warn)
    }
    .quiet <- list(
      # two grouped infusions with one ii, the second's repeat (36 to 38)
      # overlapping the ss dose
      rbind(
        .row(0, 10101, 20, 24, 1),
        .row(2, 10101, -20, 24, 1),
        .row(12, 10101, 20, 24, 1),
        .row(14, 10101, -20, 24, 1),
        .ss(37, 37.5)
      ),
      # back to back, the repeat (12 to 24) overlapping the ss dose
      rbind(.row(0, 10101, 20, 12, 1), .row(12, 10101, -20, 12, 1), .ss(14, 16))
    )
    for (.p in .quiet) {
      expect_no_warning(etTrans(rbind(.p, .end), .m))
    }
  })
  test_that("a grouped table's second repeat overlapping an ss dose solves as its dose rows (#2782)", {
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
    .o <- .row(seq(0.5, 40, by = 0.5), 0, 0)
    .solve <- function(d) rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central
    .hand <- rbind(
      .row(0, 10101, 20, 8, 2),
      .row(5, 10101, -20, 8, 2),
      .row(18, 10109, 20, 24),
      .row(18, 10108, -20, 24),
      .row(18, 10101, 20),
      .row(20, 10101, -20)
    )
    .data <- rbind(.row(0, 1, 100, 8, 2, rate = 20), .row(18, 1, 40, 24, rate = 20, ss = 1))
    expect_no_warning(.got <- .solve(.hand))
    expect_equal(.got, .solve(.data), tolerance = 1e-5)
  })
  test_that("grouped repeats overlapping ss=2 twins solve as their dose rows (#2782)", {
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
    .ss2 <- function(time) rbind(.row(time, 10119, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20))
    .o <- .row(seq(0.5, 40, by = 0.5), 0, 0)
    .solve <- function(d) rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central
    .twins <- rbind(.row(10, 1, 40, 24, rate = 20, ss = 2), .row(10, 1, 100, 24, rate = 20, ss = 2))
    # the repeat 8 to 13 spans the first twin's stop; 13 to 14 opens between them
    for (.c in list(c(0, 5, 8), c(3, 4, 10))) {
      .hand <- rbind(
        .row(.c[1], 10101, 20, .c[3], 1),
        .row(.c[2], 10101, -20, .c[3], 1),
        .ss2(10),
        .ss2(10),
        .row(12, 10101, -20),
        .row(15, 10101, -20)
      )
      .data <- rbind(.row(.c[1], 1, 20 * (.c[2] - .c[1]), .c[3], 1, rate = 20), .twins)
      expect_no_warning(.got <- .solve(.hand))
      expect_equal(.got, .solve(.data), tolerance = 1e-5, label = paste(.c, collapse = "/"))
    }
  })
  test_that("grouped repeats pair as their rows do; resets (#2782)", {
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
    .o <- .row(seq(0.5, 60, by = 0.5), 0, 0)
    # nested grouped series, with f() so each pairing changes the solve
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
    .solve <- function(m, d) rxSolve(m, rbind(d, .o), returnType = "data.frame")$central
    .hand <- rbind(
      .row(0, 10101, 20, 24, 1),
      .row(10, 10101, -20, 24, 1),
      .row(5, 10101, 20, 24, 1),
      .row(7, 10101, -20, 24, 1)
    )
    .data <- rbind(.row(0, 1, 200, 24, 1, rate = 20), .row(5, 1, 40, 24, 1, rate = 20))
    expect_equal(.solve(.mf, .hand), .solve(.mf, .data), tolerance = 1e-5)
    # a zero-length plain infusion before the ss dose, alone or before a
    # grouped series
    .z <- rbind(.row(0, 10101, 20), .row(0, 10101, -20))
    .ss <- rbind(.row(10, 10109, 20, 24), .row(10, 10108, -20, 24), .row(10, 10101, 20), .row(12, 10101, -20))
    expect_no_warning(etTrans(rbind(.z, .ss, .row(20, 0, 0)), .m))
    .hand <- rbind(.z, .row(1, 10101, 20, 8, 1), .row(6, 10101, -20, 8, 1), .ss)
    .data <- rbind(.row(1, 1, 100, 8, 1, rate = 20), .row(10, 1, 40, 24, rate = 20, ss = 1))
    expect_no_warning(.got <- .solve(.m, .hand))
    expect_equal(.got, .solve(.m, .data), tolerance = 1e-5)
    # two zero-length plain infusions at one time
    .zz <- rbind(.z, .z)
    expect_no_warning(etTrans(rbind(.zz, .ss, .row(20, 0, 0)), .m))
    expect_no_warning(etTrans(rbind(.zz[c(1, 3, 2, 4), ], .ss, .row(20, 0, 0)), .m))
    # a zero-length plain infusion at the ss start's own time
    .hand <- rbind(.ss[1:3, ], .row(10, 10101, 20), .row(10, 10101, -20), .ss[4, ])
    .data <- .row(10, 1, 40, 24, rate = 20, ss = 1)
    expect_no_warning(.got <- .solve(.m, .hand))
    expect_equal(.got, .solve(.m, .data), tolerance = 1e-5)
    # a reset (at 12) inside an ss infusion: its stop is its own
    .p <- rbind(
      .row(10, 10109, 20, 24),
      .row(10, 10108, -20, 24),
      .row(10, 10101, 20),
      .row(12, 3, 0),
      .row(14, 10101, -20),
      .row(20, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # a reset (at 3) does not let a plain infusion's stop (at 5) pair with
    # a later ss start
    .p <- rbind(
      .row(0, 10101, 20),
      .row(3, 3, 0),
      .row(4, 10109, 20, 24),
      .row(4, 10108, -20, 24),
      .row(4, 10101, 20),
      .row(5, 10101, -20),
      .row(7, 10101, -20)
    )
    .data <- rbind(.row(0, 1, 100, rate = 20), .row(3, 3, 0), .row(4, 1, 60, 24, rate = 20, ss = 1))
    expect_equal(suppressWarnings(.solve(.m, .p)), .solve(.m, .data), tolerance = 1e-5)
  })
  test_that("ss=2 twins with one ii warn when a start opens between their stops", {
    .row <- function(time, evid, amt, ii = 0, addl = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
    }
    .ss <- rbind(.row(0, 10119, 20, 24), .row(0, 10108, -20, 24), .row(0, 10101, 20))
    .p <- rbind(
      .ss,
      .ss,
      .row(2, 10101, -20),
      .row(3, 10101, 20),
      .row(5, 10101, -20),
      .row(8, 10101, -20),
      .row(9, 0, 0)
    )
    expect_warning(etTrans(.p, .m), "rows: 1, 4$")
    # a start at the first stop's time, in either row order, may take the later
    .tl <- rbind(.row(5, 10101, -20), .row(8, 10101, -20), .row(9, 0, 0))
    expect_warning(etTrans(rbind(.ss, .ss, .row(2, 10101, -20), .row(2, 10101, 20), .tl), .m), .warn)
    expect_warning(etTrans(rbind(.ss, .ss, .row(2, 10101, 20), .row(2, 10101, -20), .tl), .m), .warn)
    # a start at the later stop's time cannot take it
    .p <- rbind(
      .ss,
      .ss,
      .row(2, 10101, -20),
      .row(5, 10101, 20),
      .row(5, 10101, -20),
      .row(8, 10101, -20),
      .row(9, 0, 0)
    )
    expect_no_warning(etTrans(.p, .m))
    # the start a repeat (at 13) of an earlier plain one
    .ss10 <- transform(.ss, time = 10)
    .p <- rbind(
      .row(3, 10101, 20, 10, 1),
      .row(4, 10101, -20),
      .ss10,
      .ss10,
      .row(12, 10101, -20),
      .row(15, 10101, -20),
      .row(18, 10101, -20),
      .row(19, 0, 0)
    )
    expect_warning(etTrans(.p, .m), .warn)
  })
  test_that("a model without alag() does not warn", {
    .m0 <- suppressMessages(rxode2(function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        d / dt(central) <- -cl / v * central
      })
    }))
    .x <- as.data.frame(etTrans(rbind(.dose(100, 1), .dose(40, 2), .obs), .m0))
    .x <- .x[.x$EVID >= 100, ]
    .h <- data.frame(id = 1, time = .x$TIME, amt = .x$AMT, ii = .x$II, evid = .x$EVID, cmt = "central")
    expect_no_warning(etTrans(rbind(.h, .obs[, names(.h)]), .m0))
  })
  test_that("swapped ss=2 twins with one ii solve the same", {
    .o <- data.frame(
      id = 1,
      time = seq(0.5, 30, by = 0.5),
      amt = 0,
      ss = 0,
      ii = 0,
      evid = 0,
      cmt = "central",
      rate = 0
    )
    .solve <- function(d) rxSolve(.m, d, returnType = "data.frame")$central
    .handO <- .o[-1, c("id", "time", "amt", "ii", "evid", "cmt")]
    .got <- .solve(rbind(.hand(rbind(.dose(100, 2), .dose(40, 2))), .handO))
    expect_equal(.got, .solve(rbind(.dose(100, 2), .dose(40, 2), .o)), tolerance = 1e-5)
    expect_equal(.got, .solve(rbind(.dose(40, 2), .dose(100, 2), .o)), tolerance = 1e-5)
  })
})
