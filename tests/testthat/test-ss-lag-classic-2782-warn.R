rxTest({
  # A grouped classic table (each dose's records written together) whose plain
  # infusion's addl repeat overlaps a later lagged ss dose: a stop row with
  # addl right after its start row closes that row's repeats, so the ss stop is
  # its own (rxode2#2782)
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
  .warn <- "which stop is whose"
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
  test_that("a grouped repeat's own stop row closes it; other stops may be anyone's (#2782)", {
    .row <- function(time, evid, amt, ii = 0, addl = 0) {
      data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
    }
    .ss <- function(time, f) {
      rbind(.row(time, f, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20))
    }
    .p <- rbind(
      .row(0, 10101, 20, 8, 1),
      .row(5, 10101, -20, 8, 1),
      .ss(10, 10109),
      .row(12, 10101, -20),
      .row(20, 0, 0)
    )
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
  })
})
