rxTest({
  # Slot 121 of the function-pointer table is read by number by rxode2lincmt (host.c,
  # LC_RXODE2_PTR_IND_LIN_CMT_INI) as `double *f(rx_solving_options_ind *ind)`: the subject's
  # initial amounts of the linCmt() blocks.  The seed setter of the seeded adjoint had been put
  # there (2026-12-01), so a linCmt() solve called it with the subject pointer: the amounts it read
  # back were junk, and the seed callback of every later solve was that pointer.
  test_that("slot 121 is the linCmt initial-amount accessor, the seed setter is appended", {
    .n <- names(.rxode2ptrs())
    expect_identical(.n[122L], "rxode2IndLinCmtIni")
    expect_identical(.n[135L], "rxode2AdjSeedSet")
  })

  test_that("a linCmt() solve with an initial amount equals its ODE twin and registers no seed", {
    .skipIfNoLinCmtInits()
    .lin <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      c0 <- exp(tc0)
      central(0) <- c0 * v
      cp <- linCmt()
    })
    .ode <- rxode2({
      cl <- exp(tcl)
      v <- exp(tv)
      ka <- exp(tka)
      c0 <- exp(tc0)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      central(0) <- c0 * v
      cp <- central / v
    })
    .p <- c(tcl = log(4), tv = log(20), tka = log(1.1), tc0 = log(2.5))
    .e <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1, 2, 4, 8, 12))
    expect_false(.Call(`_rxode2_rxAdjSeedRegistered`, PACKAGE = "rxode2"))
    .a <- rxSolve(.lin, .e, params = .p)
    # the seed registration is process state: no linCmt() solve touches it
    expect_false(.Call(`_rxode2_rxAdjSeedRegistered`, PACKAGE = "rxode2"))
    .b <- rxSolve(.ode, .e, params = .p, atol = 1e-12, rtol = 1e-12)
    expect_equal(.a$cp, .b$cp, tolerance = 1e-6)
  })
})
