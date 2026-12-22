rxTest({
  # A reset cancels the addl repeats of a grouped classic table's stop row but
  # not the start row's earlier repeat, which then has no stop in the table and
  # is not the later ss stop's (rxode2#2814)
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
    rbind(.row(time, f, 20, 24), .row(time, 10108, -20, 24), .row(time, 10101, 20), .row(time + 2, 10101, -20))
  }
  .o <- .row(seq(0.25, 60, by = 0.5), 0, 0)
  .solve <- function(d) rxSolve(.m, rbind(d, .o), returnType = "data.frame")$central

  test_that("a reset inside a grouped plain repeat before the ss dose solves as its dose rows (#2814)", {
    # the reset is before the stop repeat (13), around the start repeat (8)
    for (.addl in c(1, 3)) {
      .g <- rbind(.row(0, 10101, 20, 8, .addl), .row(5, 10101, -20, 8, .addl))
      .d <- .row(0, 1, 100, 8, .addl, rate = 20)
      for (.f in 1:2) {
        .f10 <- c(10109, 10119)[.f]
        .dss <- function(time) .row(time, 1, 40, 24, rate = 20, ss = .f)
        for (.evid in 3:4) {
          .reset <- .row(10, .evid, if (.evid == 4) 30 else 0)
          .dreset <- .row(10, .evid, if (.evid == 4) 30 else 0)
          .lab <- paste("addl =", .addl, "ss =", .f, "evid =", .evid)
          # reset written before the ss rows
          expect_no_warning(.got <- .solve(rbind(.g, .reset, .ss(14, .f10))))
          expect_equal(.got, .solve(rbind(.d, .dreset, .dss(14))), tolerance = 1e-4, label = .lab)
        }
        # ... and after them
        .reset <- .row(12.5, 3, 0)
        expect_no_warning(.got <- .solve(rbind(.g, .ss(10, .f10), .reset)))
        expect_equal(.got, .solve(rbind(.d, .dss(10), .reset)), tolerance = 1e-4, label = paste(.lab, "post"))
      }
    }
  })

  test_that("a cut start repeat takes no later infusion's stop (#2814)", {
    .g <- rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 1), .row(10, 3, 0))
    .d <- rbind(.row(0, 1, 100, 8, 1, rate = 20), .row(10, 3, 0))
    # ss = 2 twins, whose stops are left to the fallback pairing
    .ss2 <- .ss(14, 10119)[1:3, ]
    .dss2 <- .row(14, 1, 100, 24, rate = 20, ss = 2)
    .dss2$amt <- 40
    expect_no_warning(.got <- .solve(rbind(.g, .ss2, .row(16, 10101, -20), .ss2, .row(19, 10101, -20))))
    .dss2b <- .dss2
    .dss2b$amt <- 100
    expect_equal(.got, .solve(rbind(.d, .dss2, .dss2b)), tolerance = 1e-4)
    # a plain infusion after the reset, with f() moving the stop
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
    .solveF <- function(d) rxSolve(.mf, rbind(d, .o), returnType = "data.frame")$central
    .p <- rbind(.g, .row(12, 10101, 20), .row(14, 10101, -20))
    expect_no_warning(.got <- .solveF(.p))
    expect_equal(.got, .solveF(rbind(.d, .row(12, 1, 40, rate = 20))), tolerance = 1e-4)
  })

  test_that("a stop written after the reset keeps the cut start repeat open (#2814)", {
    .g <- rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 1))
    # it pairs with that repeat, which the reset cancels
    .p <- rbind(.g, .row(9, 3, 0), .row(13, 10101, -20))
    expect_no_warning(.got <- .solve(.p))
    expect_equal(.got, .solve(rbind(.row(0, 1, 100, 8, 1, rate = 20), .row(9, 3, 0))), tolerance = 1e-4)
    # ... so a later ss stop could be either's
    .p <- rbind(.g, .row(10, 3, 0), .ss(10.5, 10109)[1:3, ], .row(11, 10101, -20), .row(14, 10101, -20))
    expect_warning(etTrans(rbind(.p, .row(40, 0, 0)), .m), "which stop is whose")
  })

  test_that("a spare stop beside a start left running keeps the cut start repeat open (#2814)", {
    .g <- rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 8, 1))
    .p <- rbind(.g, .row(9, 3, 0), .row(13, 10101, -20), .row(20, 10101, 20))
    expect_equal(
      .solve(.p),
      .solve(rbind(.row(0, 1, 100, 8, 1, rate = 20), .row(9, 3, 0), .row(20, 10101, 20))),
      tolerance = 1e-4
    )
    .p <- rbind(
      .g,
      .row(10, 3, 0),
      .ss(10.5, 10109)[1:3, ],
      .row(11, 10101, -20),
      .row(14, 10101, -20),
      .row(40, 10101, 20)
    )
    expect_warning(etTrans(rbind(.p, .row(50, 0, 0)), .m), "which stop is whose")
  })

  test_that("a reset cutting a stop row that does not repeat with the start row still warns (#2814)", {
    # a different ii: the repeat start at 8 may have the ss stop
    .p <- rbind(.row(0, 10101, 20, 8, 1), .row(5, 10101, -20, 10, 1), .row(10, 3, 0), .ss(14, 10109))
    expect_warning(etTrans(rbind(.p, .row(40, 0, 0)), .m), "which stop is whose")
  })
})
