rxTest({
  test_that("a direct solve says when an alag() reading a state has no jump sensitivities", {
    # an f() reading t on the same compartment: not served (test-event-sens-lag-own-read.R for those that are)
    .txt <- "d/dt(a) <- -ka*a\nd/dt(b) <- -0.2*b\nalag(b) <- tl + 0.02*a\nf(b) <- 1 + 0.01*t\n"
    expect_warning(
      .m <- rxode2(.txt, calcSens = c("ka", "tl"), eventSens = "jump"),
      "alag\\(b\\) depends on a state"
    )
    expect_equal(.m$eventSens, "fd")
    # the default eventSens says it too; a lag of parameters only does not
    expect_warning(rxode2(.txt, calcSens = c("ka", "tl")), "alag\\(b\\) depends on a state")
    expect_no_warning(rxode2("d/dt(a) <- -ka*a\nalag(a) <- tl\n", calcSens = c("ka", "tl")))
    # an ordinary model is not concerned
    expect_no_warning(rxode2(.txt))
  })
})
