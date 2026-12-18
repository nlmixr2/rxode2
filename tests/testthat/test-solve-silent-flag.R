rxTest({
  test_that("building a model inside suppressMessages() does not silence later solve warnings", {
    # rxode2() sets the C-level silent flag from the current message
    # suppression; a later solve outside suppressMessages() must see it restored
    suppressMessages(
      .mod <- rxode2({
        d/dt(a) <- -ka * a
        ka <- 5
      })
    )
    .ev <- et(amt = 100, time = 0) |> et(seq(0.5, 10, by = 0.5))
    .out <- capture.output(
      try(rxSolve(.mod, .ev, method = "dop853", maxsteps = 2L, atol = 1e-12, rtol = 1e-12), silent = TRUE),
      type = "output"
    )
    expect_true(any(grepl("warning", .out)))
  })

  test_that("rxode2() inside suppressMessages() restores the silent flag", {
    rxSetSilentErr(0L)
    suppressMessages(rxode2({
      d/dt(b) <- -kb * b
      kb <- 2
    }))
    expect_identical(.rxGetSilent(), 0L)
  })

  test_that("rxode2() restores a flag set by any setter, not a cached copy", {
    suppressMessages(rxSuppressMsg())
    rxSetSilentErr(0L)
    rxode2({
      d/dt(c) <- -kc * c
      kc <- 3
    })
    expect_identical(.rxGetSilent(), 0L)
    rxParseSetSilentErr(1L)
    rxode2({
      d/dt(c) <- -kc * c
      kc <- 4
    })
    expect_identical(.rxGetSilent(), 1L)
    rxSetSilentErr(0L)
  })
})
