rxTest({
  # Matrix-exponential sensitivities of a right-hand side reading
  # tad()/tlast()/tafd()/tfirst() of a dose moved by a modeled alag() (#1921):
  # the forcing carries the dose-time slots and the switch of the dose history
  # jumps the sensitivities, as on the ODE path.
  .mexpTad <- function(h, lag = "exp(tlag + eta_lag)") {
    sprintf(
      "ka <- exp(tka + eta_ka); cl <- exp(tcl); v <- exp(tv)
      alag(depot) <- %s
      d/dt(depot) <- -ka * depot * (1 + 0.1 * %s)
      d/dt(central) <- ka * depot - cl / v * central - 0.02 * %s * central",
      lag,
      h,
      h
    )
  }
  .p <- c("eta_ka", "eta_lag")
  .pars <- c(tka = log(1.1), tlag = log(0.4), eta_ka = 0.1, eta_lag = 0.1, tcl = log(2), tv = log(10))
  .e <- et(amt = 50, cmt = "central") |>
    et(amt = 100, cmt = "depot") |>
    et(amt = 100, time = 6, cmt = "depot") |>
    et(seq(0.9, 12, by = 0.7))

  test_that("matExp sensitivities of tad()/tlast()/tafd()/tfirst() with a modeled alag() match the ODE path (#1921)", {
    for (.h in c(
      "tad0(depot)",
      "(t-tlast0(depot))",
      "tlast0(depot)",
      "tad()",
      "tafd0(depot)",
      "tfirst0(depot)",
      "(tad0(depot)+tlast0(depot))",
      "(tad0(depot)*tlast0(depot))"
    )) {
      .m <- .mexpTad(.h)
      mm <- rxode2(rxSensMatExp(.m, calcSens = .p, calcSens2 = .p))
      mo <- rxode2(.m, calcSens = .p, calcSens2 = .p, eventSens = "jump")
      a <- as.data.frame(rxSolve(mm, .e, .pars, method = "indLin", atol = 1e-10, rtol = 1e-10))
      b <- as.data.frame(rxSolve(mo, .e, .pars, atol = 1e-10, rtol = 1e-10))
      for (.c in grep("^rx__sens_", names(b), value = TRUE)) {
        expect_equal(a[[.c]], b[[.c]], tolerance = 1e-7, label = paste(.h, .c))
      }
    }
  })

  test_that("indLin = TRUE sensitivities of the #1921 model match the ODE path", {
    .m <- "ka <- exp(tka + eta_ka); cl <- exp(tcl); v <- exp(tv)
      alag(depot) <- exp(tlag + eta_lag)
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central - 0.02 * tad0(depot) * central"
    mm <- rxode2(.m, calcSens = .p, calcSens2 = .p, indLin = TRUE, eventSens = "jump")
    mo <- rxode2(.m, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    a <- as.data.frame(rxSolve(mm, .e, .pars, method = "indLin", atol = 1e-10, rtol = 1e-10))
    b <- as.data.frame(rxSolve(mo, .e, .pars, atol = 1e-10, rtol = 1e-10))
    for (.c in grep("^rx__sens_", names(b), value = TRUE)) {
      expect_equal(a[[.c]], b[[.c]], tolerance = 1e-7, label = .c)
    }
  })

  test_that("matExp tad() sensitivities with a mixed second alag() derivative match the ODE path", {
    .m <- .mexpTad("tad0(depot)", "exp(tlag + eta_lag) * (1 + eta_ka)")
    mm <- rxode2(rxSensMatExp(.m, calcSens = .p, calcSens2 = .p))
    mo <- rxode2(.m, calcSens = .p, calcSens2 = .p, eventSens = "jump")
    a <- as.data.frame(rxSolve(mm, .e, .pars, method = "indLin", atol = 1e-10, rtol = 1e-10))
    b <- as.data.frame(rxSolve(mo, .e, .pars, atol = 1e-10, rtol = 1e-10))
    for (.c in grep("^rx__sens_", names(b), value = TRUE)) {
      expect_equal(a[[.c]], b[[.c]], tolerance = 1e-7, label = .c)
    }
  })

  test_that("matExp tad() sensitivities with calcSens2 a subset of calcSens match the ODE path", {
    .m <- .mexpTad("tad0(depot)")
    .p1 <- c("eta_ka", "eta_lag", "tcl")
    mm <- rxode2(rxSensMatExp(.m, calcSens = .p1, calcSens2 = "eta_lag"))
    mo <- rxode2(.m, calcSens = .p1, calcSens2 = "eta_lag", eventSens = "jump")
    a <- as.data.frame(rxSolve(mm, .e, .pars, method = "indLin", atol = 1e-10, rtol = 1e-10))
    b <- as.data.frame(rxSolve(mo, .e, .pars, atol = 1e-10, rtol = 1e-10))
    for (.c in grep("^rx__sens_", names(b), value = TRUE)) {
      expect_equal(a[[.c]], b[[.c]], tolerance = 1e-7, label = .c)
    }
  })

  test_that("a steady-state dose fails a matExp subject whose sensitivities read a moving dose time", {
    mm <- rxode2(rxSensMatExp(.mexpTad("tad0(depot)"), calcSens = .p))
    expect_error(
      rxSolve(mm, et(amt = 100, cmt = "depot", ss = 1, ii = 12) |> et(1:3), .pars, method = "indLin"),
      "steady-state"
    )
  })

  test_that("third-order matExp sensitivities of tad() with a modeled alag() are refused", {
    expect_error(
      rxSensMatExp(.mexpTad("tad0(depot)"), calcSens = .p, calcSens2 = .p, calcSens3 = .p),
      "third-order matrix-exponential"
    )
  })
})
