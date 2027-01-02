rxTest({
  # rxode2#2618: at an evid = 3 reset the lhs walk clears its dose history the
  # way the solve does, so tlast()/tad() agree on both sides after a reset.
  .m <- function() {
    ini({
      ka <- 1
      k <- 0.1
    })
    model({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - k * central
      d/dt(rna) <- -50 * (rna - is.na(tlast()))
      d/dt(rnad) <- -50 * (rnad - is.na(tlast(depot)))
      d/dt(rtad) <- -50 * (rtad - tad0())
      lna <- is.na(tlast())
      lnad <- is.na(tlast(depot))
      ltad <- tad0()
    })
  }
  .cmp <- function(ev, ...) {
    .s <- as.data.frame(rxSolve(.m, ev, addDosing = TRUE, ...))
    # the relaxed states need time after a change, so no observation is co-timed
    .s <- .s[.s$evid == 0 & .s$time > 0, ]
    expect_equal(.s$rna, .s$lna, tolerance = 1e-3)
    expect_equal(.s$rnad, .s$lnad, tolerance = 1e-3)
    expect_equal(.s$rtad, .s$ltad, tolerance = 0.05)
    .s
  }

  test_that("a reset after a dose clears the lhs tlast() (#2618)", {
    .ev <- et(amt = 100, time = 0) |>
      et(time = 5, evid = 3) |>
      et(seq(0.5, 12, by = 2))
    .s <- .cmp(.ev)
    expect_true(all(.s$lna[.s$time > 5] == 1))
    expect_true(all(.s$lna[.s$time < 5] == 0))
  })

  test_that("a dose after a reset sets the lhs tlast() again (#2618)", {
    .ev <- et(amt = 100, time = 0) |>
      et(time = 5, evid = 3) |>
      et(amt = 50, time = 8) |>
      et(seq(0.5, 12, by = 2))
    .s <- .cmp(.ev)
    expect_equal(.s$lna, as.numeric(.s$time > 5 & .s$time < 8))
  })

  test_that("a co-timed reset with tieOrder = 'data' clears tlast() (#2618)", {
    .ev <- data.frame(
      id = 1,
      time = c(0, 0, 2, 6),
      evid = c(1, 3, 0, 0),
      amt = c(100, NA, NA, NA),
      cmt = c(1, NA, NA, NA)
    )
    .s <- .cmp(.ev, tieOrder = "data")
    expect_true(all(.s$lna == 1))
  })

  test_that("an evid = 4 reset and dose keeps tlast() at the dose (#2618)", {
    .ev <- et(amt = 100, time = 0) |>
      et(amt = 100, time = 5, evid = 4) |>
      et(seq(0.5, 12, by = 2))
    .s <- .cmp(.ev)
    expect_true(all(.s$lna == 0))
  })
})
