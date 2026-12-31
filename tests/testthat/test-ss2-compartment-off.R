rxTest({
  test_that("ss = 2 does not add a turned-off compartment's amount a second time (#3108)", {
    m <- rxode2("d/dt(depot) <- -depot\nd/dt(central) <- depot - 0.1*central\ncentral(0) <- 7")
    for (rate in c(0, 1e-4)) {
      ev <- data.frame(
        time = c(0, 6, 13, 14),
        evid = c(0, 2, 1, 0),
        amt = c(0, 0, 1e-4, 0),
        rate = c(0, 0, rate, 0),
        ii = c(0, 0, 6, 0),
        ss = c(0, 0, 2, 0),
        cmt = c("central", "-central", "depot", "central")
      )
      expect_equal(rxSolve(m, ev)$central, c(7, 7))
    }
  })

  test_that("nor in a model with sensitivities", {
    m <- suppressMessages(rxode2(
      "d/dt(depot) <- -ka*depot\nd/dt(central) <- ka*depot - 0.1*central\ncentral(0) <- 7",
      calcSens = "ka"
    ))
    ev <- data.frame(
      time = c(0, 6, 13, 14),
      evid = c(0, 2, 1, 0),
      amt = c(0, 0, 10, 0),
      ii = c(0, 0, 6, 0),
      ss = c(0, 0, 2, 0),
      cmt = c("central", "-central", "depot", "central")
    )
    s <- rxSolve(m, c(ka = 1), ev)
    expect_equal(s$central, c(7, 7))
    expect_equal(s$rx__sens_central_BY_ka__, c(0, 0))
  })
})
