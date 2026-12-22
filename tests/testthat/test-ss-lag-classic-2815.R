rxTest({
  # A back-to-back grouped classic series (its stop row at its start row's first
  # repeat) where start + ii rounds off the written stop: the two are one time,
  # so the series still pairs as its rows do (rxode2#2815)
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
  .table <- function(start, stop, ii, addl, ss = 1) {
    rbind(
      .row(start, 10101, 20, ii, addl),
      .row(stop, 10101, -20, ii, addl),
      .row(10, 10099 + 10 * ss, 20, 24),
      .row(10, 10108, -20, 24),
      .row(10, 10101, 20),
      .row(12, 10101, -20)
    )
  }
  .solve <- function(d) {
    rxSolve(.m, rbind(d, .row(seq(0.5, 40, by = 0.5), 0, 0)), returnType = "data.frame")$central
  }

  test_that("a back-to-back series with inexact times solves as its dose rows (#2815)", {
    # start, written stop, ii; the repeats run past the ss stop
    .cases <- list(c(0.1, 0.8, 0.7), c(0.3, 0.9, 0.6), c(0.7, 0.8, 0.1))
    for (.c in .cases) {
      expect_lt(.c[1] + .c[3], .c[2])
      .addl <- ceiling((12 - .c[1]) / .c[3])
      for (.ss in 1:2) {
        .data <- rbind(
          .row(.c[1], 1, 20 * .c[3], .c[3], .addl, rate = 20),
          .row(10, 1, 40, 24, rate = 20, ss = .ss)
        )
        expect_no_warning(.got <- .solve(.table(.c[1], .c[2], .c[3], .addl, .ss)))
        expect_equal(.got, .solve(.data), tolerance = 1e-4, label = paste(c(.c, .ss), collapse = " "))
      }
    }
  })

  test_that("a series with a negative start pairs when its terms cancel (#2815)", {
    .data <- rbind(.row(-10, 1, 202, 10.1, 3, rate = 20), .row(10, 1, 40, 24, rate = 20, ss = 1))
    # negative times also warn once a session about initial conditions
    expect_no_warning(.got <- .solve(.table(-10, 0.1, 10.1, 3)), message = "which stop is whose")
    expect_equal(.got, .solve(.data), tolerance = 1e-4)
  })

  test_that("a series with non-terminating times pairs when its terms cancel (#2815)", {
    .ii <- 10 + 1 / 3
    for (.stop in c(1 / 3, -10 + .ii)) {
      expect_no_warning(.solve(.table(-10, .stop, .ii, 3)), message = "which stop is whose")
    }
  })

  test_that("a repeat stop at the stop row's time still comes between the rows (#2815)", {
    # 0.05 + 0.75 is the series' stop row time, 0.8, after 0.1 + 0.7; with
    # 2^-53 more it rounds just past it
    for (.ii in c(0.75, 0.75 + 2^-53)) {
      .hand <- rbind(
        .row(0, 10101, 20),
        .row(0.05, 10101, -20, .ii, 1),
        .table(0.1, 0.8, 0.7, 17),
        .row(13, 10101, 20) # the start of the stop at 0.8
      )
      expect_warning(.solve(.hand), "which stop is whose")
    }
  })

  test_that("a stop past the first repeat by more than rounding still warns (#2815)", {
    expect_warning(.solve(.table(0.1, 0.8 + 1e-9, 0.7, 17)), "which stop is whose")
    # later repeats do not widen what counts as the first one's time
    expect_warning(.solve(.table(0, 1 + 2^-47, 1, 16)), "which stop is whose")
  })
})
