rxTest({
  # A model that mixes linCmt() with an ODE reading one of its amounts used to
  # crash R in rxSolve() once it carried sensitivities: the ODE's read of the
  # amount became a raw linCmtB() read that ran before the row's value call.
  # rxode2() now refuses to build it and points to linToOde().
  .mixed <- "
    cp <- linCmt(ka, cl, v)
    d/dt(eff) <- ke0 * (central / v - eff)
  "

  test_that("linCmt() + ODE reading its amount with calcSens errors", {
    expect_error(rxode2(.mixed, calcSens = c("ka", "cl", "v")), "linToOde")
    expect_error(rxode2(.mixed, calcSens = "cl", linCmtSens = "linCmtB"), "linToOde")
  })

  test_that("an ODE reading the linCmt() output errors for a linCmt() parameter's sensitivity", {
    # the sensitivity equations read the linCmt() amounts and their
    # sensitivities (frozen over the interval): wrong sensitivities, no crash
    .cp <- "
      cp <- linCmt(ka, cl, v)
      d/dt(eff) <- ke0 * (cp - eff)
    "
    expect_error(rxode2(.cp, calcSens = "cl"), "linToOde")
    expect_error(rxode2(.cp, calcSens = c("v", "ke0")), "linToOde")
    expect_no_error(rxode2(.cp, calcSens = "ke0"))
    # peripheral1 is a parameter next to a one-compartment linCmt()
    expect_no_error(rxode2("
      cp <- linCmt(cl, v)
      d/dt(eff) <- ke0 * (peripheral1 - eff)
    ", calcSens = c("cl", "ke0")))
  })

  test_that("the same model without sensitivities, and as ODEs with them, still builds", {
    expect_no_error(rxode2(.mixed))
    expect_no_error(rxode2(.mixed, calcSens = FALSE, linCmtSens = "linCmtB"))
    expect_no_error(rxode2("
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      d/dt(eff) <- ke0 * (central / v - eff)
    ", calcSens = c("ka", "cl", "v")))
    expect_no_error(rxode2("cp <- linCmt(ka, cl, v)", calcSens = c("ka", "cl", "v")))
  })

  test_that("the converted model solves with sensitivities", {
    .ui <- rxode2(.mixed)
    .m <- linToOde(.ui)
    .ev <- et(amt = 100, cmt = "depot") |> et(c(1, 4, 8))
    .s <- rxSolve(rxode2(.m, calcSens = "cl"), c(ka = 1, cl = 2, v = 10, ke0 = 0.3), .ev, returnType = "data.frame")
    expect_true(all(is.finite(.s$eff)))
  })
})
