rxTest({
  # rxode2#2612: a lagged steady-state infusion lasting ii enters its lagged
  # start into the dose history only (#2593), clearing the dose-time
  # sensitivity slots (_rxTlS()).  The ODE path fails a subject whose
  # right-hand side reads them; the matExp()/indLin() (_rxEsUseCalcJac) path
  # skips that check because no model it solves can read them.
  .tadOde <- "
    alag(central) <- exp(tlag)
    d/dt(central) = -k*central + 0.01*tad(central)
  "

  test_that("matExp()/indLin() sensitivity builders refuse tad() of a dose with a modeled alag()", {
    .msg <- "do not support tad\\(\\)/tlast\\(\\)/tafd\\(\\)/tfirst\\(\\) of a dose with a modeled alag\\(\\)"
    expect_error(rxSensMatExp(.tadOde, calcSens = c("tlag", "k")), .msg)
    expect_error(
      suppressMessages(rxode2(.tadOde, calcSens = c("tlag", "k"), indLin = TRUE)),
      .msg
    )
    expect_error(
      suppressMessages(rxode2(.tadOde, calcSens = c("tlag", "k"), indLin = TRUE, eventSens = "jump")),
      .msg
    )
  })

  test_that("a matExp() model with forward sensitivities of tad() and a modeled alag() does not compile", {
    .m <- "
      matExp()
      alag(central) <- exp(tlag)
      k_central_output = k + 0.001*tad(central)
    "
    expect_error(suppressMessages(rxode2(.m, calcSens = c("tlag", "k"))))
  })

  test_that("matExp() alag() sensitivities of a lagged ss=1 infusion lasting ii match the ODE model", {
    .ode <- "
      alag(central) <- exp(tlag)
      d/dt(central) = -k*central
    "
    .sp <- c("tlag", "k")
    .mexp <- suppressMessages(rxode2(rxSensMatExp(.ode, calcSens = .sp)))
    expect_false(any(grepl("rx__tls_", rxNorm(.mexp), fixed = TRUE)))
    expect_true(length(rxModelVars(.mexp)$indLin) > 0L)
    .mode <- suppressMessages(rxode2(.ode, calcSens = .sp, eventSens = "jump"))
    .pars <- c(k = 0.3, tlag = log(2))
    for (.dose in list(c(dur = 12), c(rate = 10 / 12))) {
      .e <- do.call(et, c(list(amt = 10, cmt = "central", ss = 1, ii = 12), as.list(.dose))) |>
        et(seq(0.5, 24, by = 0.5))
      .a <- rxSolve(.mexp, .e, .pars, method = "indLin", atol = 1e-12, rtol = 1e-12)
      .b <- rxSolve(.mode, .e, .pars, atol = 1e-12, rtol = 1e-12)
      expect_equal(.a$central, .b$central, tolerance = 1e-6, label = names(.dose))
      expect_true(any(abs(.b$rx__sens_central_BY_tlag__) > 1e-3), label = names(.dose))
      for (.n in grep("^rx__sens_central_BY_", names(.b), value = TRUE)) {
        expect_true(all(is.finite(.a[[.n]])), label = paste(names(.dose), .n))
        expect_equal(.a[[.n]], .b[[.n]], tolerance = 1e-6, label = paste(names(.dose), .n))
      }
    }
  })
})
