rxTest({
  test_that("building a model inside suppressMessages() does not silence later solve warnings", {
    # rxode2() sets the C-level silent flag from the current message
    # suppression; a later solve outside suppressMessages() must set it again
    suppressMessages(
      .mod <- rxode2({
        d/dt(a) <- -ka * a
        ka <- 5
      })
    )
    .ev <- et(amt = 100, time = 0) |> et(seq(0.5, 10, by = 0.5))
    .out <- capture.output(
      suppressMessages(
        try(rxSolve(.mod, .ev, method = "dop853", maxsteps = 2L, atol = 1e-12, rtol = 1e-12), silent = TRUE)
      ),
      type = "output"
    )
    expect_identical(.out, character(0))
    .out <- capture.output(
      try(rxSolve(.mod, .ev, method = "dop853", maxsteps = 2L, atol = 1e-12, rtol = 1e-12), silent = TRUE),
      type = "output"
    )
    expect_true(any(grepl("warning", .out)))
  })
})
