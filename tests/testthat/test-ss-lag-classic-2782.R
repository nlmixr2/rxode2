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
})
