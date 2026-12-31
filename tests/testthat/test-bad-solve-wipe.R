rxTest({
  test_that("a failed subject of a dose-pushing model does not write past its solve", {
    # _rxPushDose() grows ind->n_all_times during the solve, while ind->solve
    # holds what the subject was allocated, so wiping n_all_times events on a
    # failed subject wrote past the end of the array (#3213).  Heap corruption
    # does not raise an R condition -- it aborts the process -- so this test
    # exists to run the solve at all; it fails loudly by taking the suite down
    # with it, and under valgrind or ASAN it names the write.
    .m <- rxode2({
      d/dt(cent) <- -cl * cent
      f(cent) <- ff
      if (t < 1e-8) {
        infuse(25, 50, cent, 3, 2, 0)
      }
    })
    .d <- data.frame(
      id = 1L,
      time = c(1.1, 19.7, 23.3),
      amt = c(100, 100, 50),
      rate = c(12.5, -1, 0),
      dur = 0,
      evid = c(1L, 1L, 10101L),
      cmt = c(1L, 2L, 1L),
      ii = c(0, 12, 0),
      addl = 0L,
      ss = 0L,
      ff = c(0.5, 1.5, 1.5)
    )
    # the subject's event table is corrupt, so the solve fails cleanly
    expect_error(
      suppressWarnings(rxSolve(.m, c(cl = 0.1), .d, addDosing = TRUE, subsetNonmem = FALSE)),
      "could not solve"
    )
  })

  test_that("a dose-pushing model that solves keeps its results", {
    # the same wipe bound must not shorten a good solve: this one pushes many
    # infusions and must still come back with finite states throughout
    .m <- rxode2({
      d/dt(cent) <- -cl * cent
      amount <- cent
      if (t > 0.95 && t < 1.05) {
        infuse(100, 50, 1, 0, 0, 0)
      }
    })
    .ev <- et(amt = 100, ii = 4, addl = 9) |> et(seq(0, 48, by = 0.5))
    .s <- rxSolve(.m, c(cl = 0.1), .ev, cores = 1L)
    expect_true(all(is.finite(.s$amount)))
    expect_gt(max(.s$amount), 100)
  })
})
