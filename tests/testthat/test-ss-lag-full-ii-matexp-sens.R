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
  .lagOde <- "
    alag(central) <- exp(tlag)
    d/dt(central) = -k*central
  "
  .sp <- c("tlag", "k")
  # every generated function, the event-sensitivity side tables included
  .readsTlS <- function(m) {
    any(grepl("_rxTlS(", readLines(rxC(m)), fixed = TRUE))
  }

  test_that("matExp()/indLin() sensitivity builders refuse tad() of a dose with a modeled alag()", {
    .msg <- "do not support tad\\(\\)/tlast\\(\\)/tafd\\(\\)/tfirst\\(\\) of a dose with a modeled alag\\(\\)"
    for (.fn in c(
      "tad()",
      "tad(central)",
      "tad0(central)",
      "tlast()",
      "tlast(central)",
      "tafd()",
      "tafd(central)",
      "tfirst(central)"
    )) {
      .ode <- paste0("alag(central) <- exp(tlag)\nd/dt(central) = -k*central + 0.01*", .fn)
      expect_error(rxSensMatExp(.ode, calcSens = .sp), .msg, label = .fn)
    }
    expect_error(
      suppressMessages(rxode2(.tadOde, calcSens = .sp, indLin = TRUE)),
      .msg
    )
    expect_error(
      suppressMessages(rxode2(.tadOde, calcSens = .sp, indLin = TRUE, eventSens = "jump")),
      .msg
    )
    # matExp() input: tad() in a rate constant and in an indLin() forcing
    .k <- "
      matExp()
      alag(central) <- exp(tlag)
      k_central_output = k + 0.001*tad(central)
    "
    .f <- "
      matExp()
      alag(central) <- exp(tlag)
      k_central_output = k
      indLin(central) <- 0.001*tad(central)
    "
    for (.m in list(.k, .f)) {
      expect_error(rxSensMatExp(.m, calcSens = .sp), .msg)
      expect_error(suppressMessages(rxode2(.m, calcSens = .sp, indLin = TRUE)), .msg)
    }
  })

  # The ODE route (calcSens without indLin = TRUE) adds d/dt() sensitivity
  # lines, which a matExp() model refuses, with or without tad(): it never
  # yields a compiled matExp() model that could read the slots.
  test_that("matExp() input with calcSens but not indLin = TRUE never compiles", {
    .tad <- "
      matExp()
      alag(central) <- exp(tlag)
      k_central_output = k + 0.001*tad(central)
    "
    .plain <- "
      matExp()
      alag(central) <- exp(tlag)
      k_central_output = k
    "
    for (.m in list(.tad, .plain)) {
      expect_error(
        utils::capture.output(suppressMessages(rxode2(.m, calcSens = .sp))),
        "syntax errors"
      )
    }
  })

  # The refusals above are the guard: a matExp() model that reads tad() of a
  # modeled alag() is never built.  This checks the models that are built,
  # with and without tad(), emit no _rxTlS() in any generated function, side
  # tables included.
  test_that("matExp() sensitivity models of a modeled alag() never read the dose-time slots", {
    .m1 <- suppressMessages(rxode2(rxSensMatExp(.lagOde, calcSens = .sp)))
    .m2 <- suppressMessages(rxode2(rxSensMatExp(.lagOde, calcSens = .sp, calcSens2 = .sp)))
    .m3 <- suppressMessages(rxode2(.lagOde, calcSens = .sp, calcSens2 = .sp, indLin = TRUE, eventSens = "jump"))
    # tad() of a constant alag() is built; its dose time does not move
    .m4 <- suppressMessages(rxode2(rxSensMatExp(
      "alag(central) <- 2\nd/dt(central) = -k*central + 0.01*tad()",
      calcSens = "k"
    )))
    expect_true(any(grepl("_tlast0()", readLines(rxC(.m4)), fixed = TRUE)))
    for (.m in list(.m1, .m2, .m3, .m4)) {
      expect_true(length(rxModelVars(.m)$indLin) > 0L)
      expect_false(.readsTlS(.m))
    }
    # the ODE model reading tad() does, so the check above can see it
    expect_true(.readsTlS(suppressMessages(rxode2(.tadOde, calcSens = .sp, eventSens = "jump"))))
  })

  test_that("matExp() alag() sensitivities of a lagged ss=1 infusion lasting ii match finite differences", {
    .mexp <- suppressMessages(rxode2(rxSensMatExp(.lagOde, calcSens = .sp)))
    .mode <- suppressMessages(rxode2(.lagOde, calcSens = .sp, eventSens = "jump"))
    .plain <- rxode2(.lagOde)
    .pars <- c(k = 0.3, tlag = log(2))
    .h <- 1e-5
    for (.dose in list(c(dur = 12), c(rate = 10 / 12))) {
      .e <- do.call(et, c(list(amt = 10, cmt = "central", ss = 1, ii = 12), as.list(.dose))) |>
        et(seq(0.25, 24, by = 0.5)) # off the kinks at t = 2 + 12k
      .a <- rxSolve(.mexp, .e, .pars, method = "indLin", atol = 1e-12, rtol = 1e-12)
      .b <- rxSolve(.mode, .e, .pars, atol = 1e-12, rtol = 1e-12)
      expect_equal(.a$central, .b$central, tolerance = 1e-6, label = names(.dose))
      for (.p in .sp) {
        .n <- paste0("rx__sens_central_BY_", .p, "__")
        .pp <- .pars
        .pm <- .pars
        .pp[.p] <- .pp[.p] + .h
        .pm[.p] <- .pm[.p] - .h
        .fd <- (rxSolve(.plain, .e, .pp, atol = 1e-12, rtol = 1e-12)$central -
          rxSolve(.plain, .e, .pm, atol = 1e-12, rtol = 1e-12)$central) /
          (2 * .h)
        expect_true(any(abs(.fd) > 1e-3), label = paste(names(.dose), .p))
        expect_equal(.a[[.n]], .fd, tolerance = 1e-5, label = paste("matExp", names(.dose), .n))
        expect_equal(.b[[.n]], .fd, tolerance = 1e-5, label = paste("ODE", names(.dose), .n))
      }
    }
  })
})
