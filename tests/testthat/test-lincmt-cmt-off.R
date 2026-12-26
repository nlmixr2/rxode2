rxTest({
  # a linCmt() depot or central compartment turned off (EVID = 2, negative cmt) holds its amount and nothing flows out
  # of or into it, as in the same model written as ODEs
  skip_on_cran()

  test_that("an rxode2lincmt that does not hold a turned-off compartment refuses the record", {
    lin <- rxode2({
      cp <- linCmt(ka, cl, v)
    })
    p <- c(ka = 1.2, cl = 0.37, v = 2.7)
    local_mocked_bindings(.rxLinCmtHoldsOff = function() FALSE)
    # a negative cmt and the classic event id of the central compartment
    neg <- et(amt = 100, cmt = "depot") |>
      et(time = 1.5, cmt = "-central", evid = 2) |>
      et(c(1, 3))
    cls <- data.frame(id = 1, time = c(0, 1, 2, 3), evid = c(101, 0, 230, 0), amt = c(100, 0, 0, 0))
    expect_error(rxSolve(lin, p, neg), "compartment cannot be turned off")
    expect_error(rxSolve(lin, p, cls), "compartment cannot be turned off")
  })

  test_that("linCmt() with a compartment turned off solves as the ODE model does", {
    skip_if_not(rxode2:::.rxLinCmtHoldsOff(), "needs an rxode2lincmt that holds a turned-off compartment")
    lin <- rxode2({
      cp <- linCmt(ka, cl, v, q, vp)
    })
    ode <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - (cl + q) / v * central + q / vp * p1
      d/dt(p1) <- q / v * central - q / vp * p1
      cp <- central / v
    })
    p <- c(ka = 1.2, cl = 0.37, v = 2.7, q = 0.4, vp = 3)
    for (off in c("depot", "central")) {
      ev <- et(amt = 100, cmt = "depot") |>
        et(amt = 20, rate = 5, cmt = "central") |>
        et(time = 1.5, cmt = paste0("-", off), evid = 2) |>
        et(time = 6, amt = 60, cmt = off) |>
        et(c(0.5, 1, 2, 3, 5, 7, 9, 12))
      a <- rxSolve(lin, p, ev, returnType = "data.frame")
      b <- rxSolve(ode, p, ev, returnType = "data.frame", atol = 1e-12, rtol = 1e-12)
      expect_equal(a$cp, b$cp, tolerance = 1e-7, info = off)
    }
  })
})
