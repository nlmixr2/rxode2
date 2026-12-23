rxTest({
  # A time-varying alag() starts a stop-less classic infusion after a later one
  # of the same rate; it must not replace the rate that one's stop removes
  # (rxode2#2814)
  test_that("an infusion without a stop record leaves another's stop alone (#2814)", {
    .m <- suppressMessages(rxode2(function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        lg <- 1
        if (t < 9.5) lg <- 4
        fb <- 1
        if (t >= 12) fb <- 2
        alag(central) <- lg
        f(central) <- fb
        d / dt(central) <- -cl / v * central
      })
    }))
    .row <- function(time, amt, ii = 0, addl = 0, evid = 20101, dur = 0) {
      data.frame(
        id = 1,
        time = time,
        amt = amt,
        ii = ii,
        addl = addl,
        evid = evid,
        cmt = "central",
        dur = dur
      )
    }
    .o <- .row(seq(10.5, 16, by = 0.25), 0, evid = 0)
    .reset <- .row(13.9, 0, evid = 3)
    .solve <- function(d) rxSolve(.m, rbind(d, .reset, .o), returnType = "data.frame")$central
    # the model is linear, so the parts add
    # the start at 9 (starting at 13) has no stop; the translated infusion has its own
    .whole <- .row(10, 48, evid = 1, dur = 2.4) # 11 to 13.4, rate 20
    expect_equal(
      .solve(rbind(.row(9, 20), .whole)),
      .solve(.row(9, 20)) + .solve(.whole),
      tolerance = 1e-5
    )
    # a start repeat at 9 whose stop repeat falls after the reset
    .series <- rbind(.row(1, 20, 8, 1), .row(6, -20, 8, 1))
    .whole <- rbind(.row(10, 20), .row(12.4, -20)) # 11 to 13.4
    expect_equal(
      .solve(rbind(.series, .whole)),
      .solve(rbind(.row(1, 20), .row(6, -20))) + .solve(.row(9, 20)) + .solve(.whole),
      tolerance = 1e-5
    )
  })
})
