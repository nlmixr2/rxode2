rxTest({
  # ss=2 twins with one ii and start time add up the same whichever stop each
  # has, also when one of those stops is an addl repeat of another stop row
  # (rxode2#2781)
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
  .row <- function(time, evid, amt, ii = 0, addl = 0) {
    data.frame(id = 1, time = time, amt = amt, ii = ii, addl = addl, evid = evid, cmt = "central")
  }
  .ss <- function(f = 10119) {
    rbind(.row(10, f, 20, 24), .row(10, 10108, -20, 24), .row(10, 10101, 20))
  }
  .start <- function(time) .row(time, 10101, 20)
  .stop <- function(time) .row(time, 10101, -20)
  # a plain infusion whose stop row repeats at `at`
  .plain <- function(start, stop, at) {
    rbind(.start(start), .row(stop, 10101, -20, at - stop, 1))
  }
  .obs <- .row(seq(0.5, 40, by = 0.5), 0, 0)
  test_that("exempt ss=2 twins do not warn when a stop is an addl repeat (#2781)", {
    .twins <- rbind(.ss(), .ss())
    .written <- rbind(.start(0), .stop(5), .twins, .stop(12), .stop(15))
    .cases <- list(
      # the later stop, after the last record
      list(rbind(.plain(0, 5, 15), .twins, .stop(12)), .written),
      # ... and before a later plain infusion, or one starting at that stop
      list(
        rbind(.plain(0, 5, 15), .twins, .stop(12), .start(16), .stop(18)),
        rbind(.written, .start(16), .stop(18))
      ),
      list(
        rbind(.plain(0, 5, 15), .twins, .stop(12), .start(15), .stop(18)),
        rbind(.written, .start(15), .stop(18))
      ),
      # the first stop
      list(rbind(.plain(0, 5, 12), .twins, .stop(15)), .written),
      # both stops, before a later plain infusion
      list(
        rbind(.plain(0, 5, 12), .plain(5, 6, 15), .twins, .start(20), .stop(22)),
        rbind(.start(0), .stop(5), .start(5), .stop(6), .twins, .stop(12), .stop(15), .start(20), .stop(22))
      ),
      # with another stop, at its time
      list(
        rbind(.plain(0, 5, 15), .twins, .ss(), .stop(12), .stop(15)),
        rbind(.start(0), .stop(5), .twins, .ss(), .stop(12), .stop(15), .stop(15))
      )
    )
    .solve <- function(d) rxSolve(.m, rbind(d, .obs), returnType = "data.frame")$central
    for (.c in .cases) {
      expect_no_warning(etTrans(rbind(.c[[1]], .obs), .m))
      expect_equal(.solve(.c[[1]]), .solve(.c[[2]]), tolerance = 1e-5)
    }
  })
  test_that("ss twins with an addl repeat stop still warn when it matters (#2781)", {
    .twins <- rbind(.ss(), .ss())
    .cases <- list(
      # a plain start opens between the twins' stops: the repeat is the later
      rbind(.plain(0, 5, 15), .twins, .stop(12), .start(13), .stop(18)),
      # ... or the first, also at that start's time
      rbind(.plain(0, 5, 12), .twins, .start(13), .stop(15), .stop(18)),
      rbind(.plain(0, 5, 12), .twins, .start(12), .stop(15), .stop(18)),
      # two plain starts open between them, and one stops last
      rbind(.plain(0, 5, 12), .twins, .start(13), .start(14), .stop(15), .stop(15), .stop(18)),
      # a twin has no stop
      rbind(.plain(0, 5, 12), .twins, .start(30)),
      # the twins are not interchangeable
      rbind(.plain(0, 5, 15), .ss(10109), .ss(), .stop(12)),
      rbind(.plain(0, 5, 12), .ss(10109), .ss(), .stop(15))
    )
    for (.c in .cases) {
      expect_warning(etTrans(rbind(.c, .obs), .m), "which stop is whose.*rows: 3, 6$")
    }
    # the start between them is a repeat too, after the last record
    .p <- rbind(
      .row(3, 10101, 20, 10, 1),
      .stop(4),
      .plain(4, 5, 15),
      .plain(5, 6, 18),
      .twins,
      .stop(12)
    )
    expect_warning(etTrans(rbind(.p, .obs), .m), "which stop is whose.*rows: 7, 10$")
  })
  test_that("ss twins whose stops are all repeats after the last record (#2781)", {
    .two <- function(at1, at2) rbind(.plain(0, 5, at1), .plain(5, 6, at2))
    .quiet <- list(
      rbind(.two(12, 15), .ss(), .ss()),
      # not interchangeable, but both stop at one time
      rbind(.two(15, 15), .ss(10109), .ss()),
      # one ss record, the only open start
      rbind(.plain(0, 5, 12), .ss(10109)),
      # ... whose stop comes before repeats of plain infusions
      rbind(
        .row(0, 10101, 20, 20, 1),
        .row(2, 10101, 20, 20, 1),
        .start(3),
        .row(5, 10101, -20, 20, 1),
        .row(8, 10101, -20, 20, 1),
        .row(9, 10101, -20, 3, 1),
        .ss(10109)
      )
    )
    # a start opens between the twins' stops, and stops with the later one: as
    # repeats, and as records
    .quiet <- c(
      .quiet,
      list(
        rbind(.row(3, 10101, 20, 10, 1), .row(4, 10101, -20, 8, 1), .plain(4, 5, 15), .plain(5, 6, 15), .ss(), .ss()),
        rbind(.ss(), .ss(), .stop(12), .start(13), .stop(15), .stop(15))
      )
    )
    for (.c in .quiet) {
      expect_no_warning(etTrans(rbind(.c, .obs), .m))
    }
    expect_warning(
      etTrans(rbind(.two(12, 15), .ss(10109), .ss(), .obs), .m),
      "which stop is whose.*rows: 5, 8$"
    )
    # a later ss record is the only open start at its repeat stop
    expect_warning(
      etTrans(rbind(.two(12, 25), .ss(10109), transform(.ss(10109), time = 20), .obs), .m),
      "which stop is whose.*rows: 5$"
    )
    # a plain start may have the ss record's stop
    expect_warning(
      etTrans(rbind(.two(12, 15), .start(8), .ss(10109), .obs), .m),
      "which stop is whose.*rows: 6$"
    )
  })
})
