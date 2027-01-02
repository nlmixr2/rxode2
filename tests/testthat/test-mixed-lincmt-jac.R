rxTest({
  # calc_jac read a linCmt() amount from the state vector, the amount at the
  # start of the interval, while the right-hand side reads it at t; a Rosenbrock
  # step then used a Jacobian that is off by O(dt) and lost its order
  .ode <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- -k * central * eff + kin
  })
  .p <- c(ka = 0.5, cl = 1, v = 10, k = 0.05, kin = 1)
  .e <- et(amt = 100, time = 0) |> et(amt = 50, time = 18) |> et(seq(1, 24, by = 1))
  .ref <- rxSolve(.ode, .p, .e, method = "dop853", atol = 1e-12, rtol = 1e-12)

  test_that("an analytic Jacobian reading a linCmt() amount is the one at t", {
    mod <- rxode2({
      cp <- linCmt(ka, cl, v)
      d/dt(eff) <- -k * central * eff + kin
      df(eff)/dy(eff) <- -k * central
    })
    for (meth in c("ros4", "ros6", "ros54p", "sdirk43")) {
      got <- rxSolve(mod, .p, .e, method = meth, atol = 1e-8, rtol = 1e-8)
      expect_lt(max(abs(got$eff / .ref$eff - 1)), if (meth == "ros6") 1e-9 else 1e-7, label = meth)
    }
  })

  test_that("calc_jac refreshes the amounts after linCmtA() as dydt does", {
    mod <- rxode2({
      cp <- linCmt(ka, cl, v)
      d/dt(eff) <- -k * central * eff + kin
      df(eff)/dy(eff) <- -k * central
    })
    .c <- rxC(mod)
    .x <- readLines(.c)
    # the prefix ends in "_<r_arch>_", so "__" only where r_arch is empty
    .j <- grep("_calc_jac(int", .x, fixed = TRUE)[1]
    expect_false(is.na(.j))
    .l <- .x[.j:(.j + 60)]
    .a <- grep("linCmtA(", .l, fixed = TRUE)[1]
    expect_true(any(grepl("central = _ind->linCmtSave[1]", .l[.a:length(.l)], fixed = TRUE)))
  })

  test_that("a d/dt() and df()/dy() above the linCmt() line read the amount at t too", {
    mod <- rxode2({
      d/dt(eff) <- -k * central * eff + kin
      df(eff)/dy(eff) <- -k * central
      cp <- linCmt(ka, cl, v)
    })
    for (meth in c("ros4", "ros6")) {
      got <- rxSolve(mod, .p, .e, method = meth, atol = 1e-8, rtol = 1e-8)
      expect_lt(max(abs(got$eff / .ref$eff - 1)), if (meth == "ros6") 1e-9 else 1e-7, label = meth)
    }
  })

  test_that("a model without the mix gets the same calc_jac", {
    mod <- rxode2({
      d/dt(a) <- -k * a
      df(a)/dy(a) <- -k
    })
    .x <- readLines(rxC(mod))
    expect_false(any(grepl("linCmtSave", .x, fixed = TRUE)))
  })
})
