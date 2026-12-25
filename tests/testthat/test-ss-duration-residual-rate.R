rxTest({
  # the stop of a fixed-duration steady-state infusion removes the rate its start
  # added, also when f() reads t or a covariate (both with the start's F)
  test_that("an ss = 1 fixed-duration infusion into a time-dependent f() leaves no residual rate (#2285)", {
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- expit(0.4 + 0.05*t)")
    for (.ii in c(6, 20)) {
      .e <- et(amt = 100, cmt = "depot", ii = .ii, ss = 1, dur = 14) |> et(c(14, 20, 30, 40))
      .s <- as.data.frame(suppressWarnings(rxSolve(.m, .e, method = "dop853", maxSS = 2000)))
      expect_lt(diff(range(.s$depot)), 1e-6 * max(.s$depot))
    }
  })
})
