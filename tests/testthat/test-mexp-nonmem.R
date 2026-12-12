rxTest({
  test_that("NONMEM-like matrix exponential syntax errors are caught", {
    # 1. matExp() with ODEs throws error
    expect_error(rxode2({
      matExp()
      d/dt(depot) = -k_depot_central * depot
      d/dt(central) = k_depot_central * depot - k_central_output * central
    }))

    # 2. indLin() without matExp() throws error
    expect_error(rxode2({
      cmt(depot)
      cmt(central)
      indLin(central) <- 1.5
      k_depot_central = 0.5
    }))

    # 3. self-transfer k_cmt1_cmt1 throws error
    expect_error(rxode2({
      matExp()
      cmt(depot)
      k_depot_depot = 0.1
    }))

    expect_error(rxode2({
      matExp()
      cmt(depot)
      k.depot.depot = 0.1
    }))
  })

  test_that("NONMEM-like matrix exponential compiles and solves correctly", {
    # Test a simple 2-compartment model
    mod1 <- rxode2({
      matExp()
      k_depot_central = 0.5
      k_central_output = 0.2
      # CP calculation using compartment amount
      cp = central / 10.0
    })

    # Verify that depot and central are state variables
    expect_true(any(mod1$state == "depot"))
    expect_true(any(mod1$state == "central"))

    # Solve it with some doses
    et1 <- eventTable() %>%
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) %>%
      add.sampling(seq(0, 10, by = 1))

    res1 <- rxSolve(mod1, et1, method = "indLin")

    # Solve the analytical/ode version to compare
    modOde <- rxode2({
      d/dt(depot) = -0.5 * depot
      d/dt(central) = 0.5 * depot - 0.2 * central
      cp = central / 10.0
    })
    resOde <- rxSolve(modOde, et1)

    expect_equal(res1$depot, resOde$depot, tolerance = 1e-4)
    expect_equal(res1$central, resOde$central, tolerance = 1e-4)
    expect_equal(res1$cp, resOde$cp, tolerance = 1e-4)
  })

  test_that("NONMEM-like matrix exponential works with dot notation and indLin prop", {
    mod2 <- rxode2({
      matExp()
      cmt(depot)
      cmt(central)
      k.depot.central = 0.5
      k.central.output = 0.2
      indLin(central) <- 1.5
    })

    et2 <- eventTable() %>%
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) %>%
      add.sampling(seq(0, 10, by = 1))

    res2 <- rxSolve(mod2, et2, method = "indLin")

    # Solve the ODE version to compare (since indLin(central) <- 1.5 adds a constant infusion/rate of 1.5 to central)
    modOde <- rxode2({
      d/dt(depot) = -0.5 * depot
      d/dt(central) = 0.5 * depot - 0.2 * central + 1.5
    })
    resOde <- rxSolve(modOde, et2)

    expect_equal(res2$depot, resOde$depot, tolerance = 1e-4)
    expect_equal(res2$central, resOde$central, tolerance = 1e-4)
  })

  test_that("NONMEM-like matrix exponential works with infusions", {
    mod3 <- rxode2({
      matExp()
      k_depot_central = 0.5
      k_central_output = 0.2
    })

    et3 <- eventTable() %>%
      add.dosing(dose = 100, rate = 10, start.time = 0) %>% # 10 hour infusion
      add.sampling(seq(0, 15, by = 1))

    res3 <- rxSolve(mod3, et3, method = "indLin")

    modOde <- rxode2({
      d/dt(depot) = -0.5 * depot
      d/dt(central) = 0.5 * depot - 0.2 * central
    })
    resOde <- rxSolve(modOde, et3)

    expect_equal(res3$depot, resOde$depot, tolerance = 1e-4)
    expect_equal(res3$central, resOde$central, tolerance = 1e-4)
  })

  test_that("indLin, rxOdeToIndLin, and rxToIndLin transition ODEs correctly", {
    # 1. Simple 2-compartment model
    ode_code <- "
      d/dt(depot) = -0.5 * depot
      d/dt(central) = 0.5 * depot - 0.2 * central
      cp = central / 10.0
    "
    mexp_code <- indLin(ode_code)

    # Verify that the generated code contains the correct elements
    expect_true(any(grepl("matExp\\(\\)", mexp_code)))
    expect_true(any(grepl("cmt\\(depot\\)", mexp_code)))
    expect_true(any(grepl("cmt\\(central\\)", mexp_code)))
    expect_true(any(grepl("k_depot_central\\s*=\\s*0.5", mexp_code)))
    expect_true(any(grepl("k_central_output\\s*=\\s*0.2", mexp_code)))
    expect_true(any(grepl("cp\\s*=\\s*central\\s*/\\s*10(\\.0)?", mexp_code)))
    expect_false(any(grepl("d/dt\\(", mexp_code)))

    # Verify compilation and solve
    mod_mexp <- rxode2(mexp_code)
    et <- eventTable() %>%
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) %>%
      add.sampling(seq(0, 10, by = 1))
    res_mexp <- rxSolve(mod_mexp, et, method = "indLin")

    mod_ode <- rxode2(ode_code)
    res_ode <- rxSolve(mod_ode, et)
    expect_equal(res_mexp$depot, res_ode$depot, tolerance = 1e-4)
    expect_equal(res_mexp$central, res_ode$central, tolerance = 1e-4)
    expect_equal(res_mexp$cp, res_ode$cp, tolerance = 1e-4)

    # 2. Parameter names matching micro-constants (self-assignment avoidance)
    ode_code_params <- "
      d/dt(depot) = -k_depot_central * depot
      d/dt(central) = k_depot_central * depot - k_central_output * central
    "
    mexp_code_params <- rxToIndLin(ode_code_params)
    expect_true(any(grepl("param\\(k_depot_central\\)", mexp_code_params)))
    expect_true(any(grepl("param\\(k_central_output\\)", mexp_code_params)))
    expect_false(any(grepl("k_depot_central\\s*=\\s*k_depot_central", mexp_code_params)))

    mod_mexp_params <- rxode2(mexp_code_params)
    res_mexp_params <- rxSolve(
      mod_mexp_params,
      et,
      method = "indLin",
      params = c(k_depot_central = 0.5, k_central_output = 0.2)
    )
    expect_equal(res_mexp_params$depot, res_ode$depot, tolerance = 1e-4)
    expect_equal(res_mexp_params$central, res_ode$central, tolerance = 1e-4)

    # 3. Forcing functions / constant inputs (indLin property)
    ode_code_forcing <- "
      d/dt(depot) = -0.5 * depot
      d/dt(central) = 0.5 * depot - 0.2 * central + 1.5
    "
    mexp_code_forcing <- rxOdeToIndLin(ode_code_forcing)
    expect_true(any(grepl("indLin\\(central\\)\\s*<-\\s*1\\.5", mexp_code_forcing)))

    mod_mexp_forcing <- rxode2(mexp_code_forcing)
    res_mexp_forcing <- rxSolve(mod_mexp_forcing, et, method = "indLin")

    mod_ode_forcing <- rxode2(ode_code_forcing)
    res_ode_forcing <- rxSolve(mod_ode_forcing, et)
    expect_equal(res_mexp_forcing$depot, res_ode_forcing$depot, tolerance = 1e-4)
    expect_equal(res_mexp_forcing$central, res_ode_forcing$central, tolerance = 1e-4)
  })

  test_that("NONMEM-like matrix exponential compartment naming restrictions", {
    # Invalid names containing '_' or '.' (without 'rx' prefix) must throw syntax error
    expect_error(rxode2({
      matExp()
      cmt(dep_ot)
      k_dep_ot_central = 0.5
    }))
    expect_error(rxode2({
      matExp()
      cmt(depot)
      cmt(cent.ral)
      k_depot_cent.ral = 0.5
    }))

    # Valid names (normal names or starting with 'rx' with '_' or '.') must succeed
    expect_error(
      rxode2({
      matExp()
      cmt(depot)
      cmt(central)
      cmt(rx__sens_depot_BY_ka__)
      k_depot_central = 0.5
      k_depot_rx__sens_depot_BY_ka___nd = -1.0
    }),
      NA
    )
  })

  test_that("NONMEM-like matrix exponential forward sensitivities solve correctly", {
    # 1. 2-compartment model
    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl/v * central
    "

    mexp_sens_code <- rxSensMatExp(ode_code, calcSens = c("ka", "cl"))
    expect_true(any(grepl("matExp\\(\\)", mexp_sens_code)))
    expect_true(any(grepl("cmt\\(rx__sens_depot_BY_ka__\\)", mexp_sens_code)))
    expect_true(any(grepl("k_depot_rx__sens_depot_BY_ka___nd\\s*=", mexp_sens_code)))

    mod_mexp <- rxode2(mexp_sens_code)
    mod_ode <- rxode2(ode_code, calcSens = c("ka", "cl"))

    et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))

    res_mexp <- rxSolve(mod_mexp, et, method = "indLin", params = c(ka = 0.5, cl = 0.2, v = 10))
    res_ode <- rxSolve(mod_ode, et, params = c(ka = 0.5, cl = 0.2, v = 10))

    expect_equal(res_mexp$central, res_ode$central, tolerance = 1e-4)
    expect_equal(res_mexp$rx__sens_depot_BY_ka__, res_ode$rx__sens_depot_BY_ka__, tolerance = 1e-4)
    expect_equal(res_mexp$rx__sens_central_BY_ka__, res_ode$rx__sens_central_BY_ka__, tolerance = 1e-4)
    expect_equal(res_mexp$rx__sens_central_BY_cl__, res_ode$rx__sens_central_BY_cl__, tolerance = 1e-4)

    # 2. Non-linear Michaelis-Menten elimination model
    ode_code_mm <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - Vm * central / (Km + central)
    "
    mexp_sens_mm <- rxSensMatExp(ode_code_mm, calcSens = c("ka", "Vm", "Km"))
    # The nonlinear part rides in the indLin() forcing -- on the primal and on
    # every sensitivity compartment it reaches -- so no rate constant reads a
    # compartment (rxode2#1186, #1187).
    .lines <- strsplit(mexp_sens_mm, "\n")[[1L]]
    expect_true(any(grepl("^indLin\\(central\\) <- ", .lines)))
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_Vm__\\) <- ", .lines)))
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_Km__\\) <- ", .lines)))
    .k <- grep("^k_", .lines, value = TRUE)
    .rhsVars <- unique(unlist(lapply(.k, function(.l) {
      all.vars(parse(text = sub("^[^=]*=", "", .l)))
    })))
    expect_false(any(c("depot", "central") %in% .rhsVars))

    mod_mexp_mm <- rxode2(mexp_sens_mm)
    # A forcing that reads a state puts the model on the iterating solver path.
    expect_true(rxModelVars(mod_mexp_mm)$indLin$fullIndLin)

    mod_ode_mm <- rxode2(ode_code_mm, calcSens = c("ka", "Vm", "Km"))
    pars_mm <- c(ka = 0.5, Vm = 10, Km = 5)
    res_mexp_mm <- rxSolve(mod_mexp_mm, et, method = "indLin", params = pars_mm)
    res_ode_mm <- rxSolve(mod_ode_mm, et, params = pars_mm, atol = 1e-12, rtol = 1e-12)

    expect_equal(res_mexp_mm$central, res_ode_mm$central, tolerance = 1e-4)
    expect_equal(res_mexp_mm$rx__sens_depot_BY_ka__, res_ode_mm$rx__sens_depot_BY_ka__, tolerance = 1e-4)
    expect_equal(res_mexp_mm$rx__sens_central_BY_ka__, res_ode_mm$rx__sens_central_BY_ka__, tolerance = 1e-4)
    expect_equal(res_mexp_mm$rx__sens_central_BY_Vm__, res_ode_mm$rx__sens_central_BY_Vm__, tolerance = 1e-4)
    expect_equal(res_mexp_mm$rx__sens_central_BY_Km__, res_ode_mm$rx__sens_central_BY_Km__, tolerance = 1e-4)

    # The forcing Jacobian only gets formed under the schemes that need one, so
    # solve under each of them as well.  rxSensMatExp() emits df()/dy() for the
    # physical block only, so `calc_jac - A` would be -A on every sensitivity
    # row; an explicit indLinJac="symbolic" has to fall back to differencing the
    # forcing just as "auto" does, or exprb/exprb32 integrate the wrong Jacobian.
    for (.sch in c("newton", "exprb", "exprb32")) {
      for (.jac in c("auto", "symbolic", "fd")) {
        .r <- rxSolve(mod_mexp_mm, et, method = "indLin", params = pars_mm, indLinIteration = .sch, indLinJac = .jac)
        expect_equal(.r$central, res_ode_mm$central, tolerance = 1e-4)
        expect_equal(.r$rx__sens_central_BY_Vm__, res_ode_mm$rx__sens_central_BY_Vm__, tolerance = 1e-4)
      }
    }
  })

  test_that("rxSensMatExp() carries a state-free input term into the forcing", {
    # `k0` is invisible to the Jacobian, so the old Jacobian-derived rate matrix
    # dropped it outright; it is part of the forcing residual now.
    ode_code <- "d/dt(x) = k0 - ke*x"
    .code <- rxSensMatExp(ode_code, calcSens = c("ke", "k0"))
    expect_true(any(grepl("^indLin\\(x\\) <- k0$", strsplit(.code, "\n")[[1L]])))
    expect_true(any(grepl("^indLin\\(rx__sens_x_BY_k0__\\) <- 1$", strsplit(.code, "\n")[[1L]])))

    .et <- eventTable() |> add.sampling(seq(0, 10, by = 1))
    .p <- c(k0 = 3, ke = 0.4)
    .m <- rxSolve(rxode2(.code), .et, method = "indLin", params = .p)
    .o <- rxSolve(rxode2(ode_code, calcSens = c("ke", "k0")), .et, params = .p, atol = 1e-12, rtol = 1e-12)
    expect_equal(.m$x, .o$x, tolerance = 1e-4)
    expect_equal(.m$rx__sens_x_BY_ke__, .o$rx__sens_x_BY_ke__, tolerance = 1e-4)
    expect_equal(.m$rx__sens_x_BY_k0__, .o$rx__sens_x_BY_k0__, tolerance = 1e-4)
  })

  test_that("rxSensMatExp() keeps an already-matExp() model's indLin() forcing", {
    # The preserve loop drops any indLin() line in the input, so the forcing has
    # to be re-derived rather than passed through.  It used to be re-expressed
    # as a state-dependent rate constant instead, which propagated A(X).X in
    # place of f(X).
    mexp_code <- paste(
      "matExp()",
      "cmt(depot)",
      "cmt(central)",
      "k_depot_central = ka",
      "indLin(central) <- -Vm*central/(Km + central)",
      sep = "\n"
    )
    ode_code <- "
      d/dt(depot) = -ka*depot
      d/dt(central) = ka*depot - Vm*central/(Km + central)
    "
    .code <- rxSensMatExp(mexp_code, calcSens = c("ka", "Vm", "Km"))
    .lines <- strsplit(.code, "\n")[[1L]]
    expect_true(any(grepl("^indLin\\(central\\) <- ", .lines)))
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_Vm__\\) <- ", .lines)))

    .et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    .p <- c(ka = 0.5, Vm = 10, Km = 5)
    .m <- rxSolve(rxode2(.code), .et, method = "indLin", params = .p)
    .o <- rxSolve(rxode2(ode_code, calcSens = c("ka", "Vm", "Km")), .et, params = .p, atol = 1e-12, rtol = 1e-12)
    expect_equal(.m$central, .o$central, tolerance = 1e-4)
    expect_equal(.m$rx__sens_central_BY_ka__, .o$rx__sens_central_BY_ka__, tolerance = 1e-4)
    expect_equal(.m$rx__sens_central_BY_Vm__, .o$rx__sens_central_BY_Vm__, tolerance = 1e-4)
    expect_equal(.m$rx__sens_central_BY_Km__, .o$rx__sens_central_BY_Km__, tolerance = 1e-4)
  })

  test_that("rxSensMatExp() handles reserved and dotted names in a forcing", {
    # `I`, `E` and `Catalan` are symengine constants, so a compartment with one
    # of those names has to be differentiated by its rx_SymPy_Res_* symbol; a
    # dotted parameter (`eta.cl`) cannot be re-parsed by symengine at all and
    # gives a sensitivity compartment whose name carries a `.`.
    .ie <- "d/dt(I) = -ka*I\nd/dt(E) = ka*I - kout*E/(km + E)\n"
    .code <- rxSensMatExp(.ie, calcSens = c("ka", "kout"))
    expect_true(any(grepl("^indLin\\(rx__sens_E_BY_kout__\\) <- ", strsplit(.code, "\n")[[1L]])))
    expect_no_error(suppressMessages(rxode2(.code)))

    .dot <- "cl <- exp(tcl + eta.cl)\nd/dt(central) = -cl/v*central - vm*central/(km + central)\n"
    .codeDot <- rxSensMatExp(.dot, calcSens = "eta.cl")
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_eta.cl__\\) <- ", strsplit(.codeDot, "\n")[[1L]])))
    .et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    .p <- c(tcl = log(4), eta.cl = 0.1, v = 70, vm = 5, km = 1)
    .m <- rxSolve(rxode2(.codeDot), .et, method = "indLin", params = .p)
    .o <- rxSolve(rxode2(.dot, calcSens = "eta.cl"), .et, params = .p, atol = 1e-12, rtol = 1e-12)
    expect_equal(.m$central, .o$central, tolerance = 1e-4)
    expect_equal(.m[["rx__sens_central_BY_eta.cl__"]], .o[["rx__sens_central_BY_eta.cl__"]], tolerance = 1e-4)
  })

  test_that("a long indLin() compartment name gets its own C symbol", {
    # The forcing's LHS symbol is `rx_indLin_<cmt>`, and a second-order
    # sensitivity compartment name passes 150 bytes with ordinary parameter
    # names.  A fixed buffer truncated it silently, so two compartments shared
    # one symbol and one forcing overwrote the other in a model that still
    # compiled.
    .st <- "centralCompartmentConcentrationStateVariable"
    .p1 <- "etaBetweenSubjectVariabilityParameterNumberOne"
    .p2 <- "etaBetweenSubjectVariabilityParameterNumberTwo"
    .code <- rxSensMatExp(
      sprintf("d/dt(%s) = -%s*%s - %s*%s/(km + %s)\n", .st, .p1, .st, .p2, .st, .st),
      calcSens = c(.p1, .p2),
      calcSens2 = c(.p1, .p2)
    )
    .lines <- grep("^indLin\\(", strsplit(.code, "\n")[[1L]], value = TRUE)
    expect_gt(length(.lines), 1L)
    .m <- suppressMessages(rxode2(.code))
    .c <- paste(summary(rxC(.m)), collapse = "\n")
    .sym <- unique(regmatches(.c, gregexpr("rx_indLin_[A-Za-z0-9_]+", .c))[[1L]])
    expect_equal(length(.sym), length(.lines))
    expect_gt(max(nchar(.sym)), 150L)
  })

  test_that("rxSensMatExp() splits a state dependency hidden behind an lhs", {
    # The split reads the symengine right-hand side, which has every lhs
    # substituted into it, not the source text.  So a nonlinearity reached
    # through an intermediate still lands in the forcing rather than becoming a
    # state-reading rate constant.
    .code <- rxSensMatExp("my_rate = vmax/(km + central)\nd/dt(central) = -my_rate*central\n", calcSens = "vmax")
    .lines <- strsplit(.code, "\n")[[1L]]
    expect_true(any(grepl("^indLin\\(central\\) <- ", .lines)))
    expect_length(grep("^k_", .lines), 0L)
    expect_no_error(suppressMessages(rxode2(.code)))

    # ... and an lhs whose name merely starts with `k_` is inlined the same way,
    # so dropping its line does not turn it into a required parameter.
    .m <- suppressMessages(rxode2(rxSensMatExp(
      "k_el = CL/V\nd/dt(central) = -k_el*central\n", calcSens = "CL")))
    expect_equal(sort(rxModelVars(.m)$params), c("CL", "V"))
  })

  test_that("event-time jumps are right when the nonlinearity is in the forcing", {
    # The replace/multiply dtau rows need f_cmt, the right-hand side at the
    # pre-event state.  For a matExp() model that used to come from the
    # Jacobian row dotted with the state, which is f_cmt only while the whole
    # right-hand side is A.X -- with a Michaelis-Menten forcing it is short by
    # a factor Km/(Km + central), and these sensitivities came out ~3.6% off.
    .ode <- "alag(central) <- tlag*exp(eta_lag)\nd/dt(central) = -Vm*central/(Km + central)\n"
    .mx <- rxode2(rxSensMatExp(.ode, calcSens = "eta_lag"), eventSens = "jump")
    .od <- rxode2(.ode, calcSens = "eta_lag", eventSens = "jump")
    .p <- c(tlag = 1.5, eta_lag = 0.1, Vm = 8, Km = 4)
    # et() reads `evid`/`amt` with NSE, so bind plain scalars rather than
    # indexing into a list inside the call
    for (.i in 1:2) {
      .evid <- c(5L, 6L)[.i]
      .amt <- c(50, 2)[.i]
      .e <- et(amt = 100, cmt = "central") |>
        et(time = 3, amt = .amt, cmt = "central", evid = .evid) |>
        et(seq(0, 10, by = 0.7))
      .a <- rxSolve(.mx, .e, method = "indLin", params = .p)
      .b <- rxSolve(.od, .e, params = .p, atol = 1e-12, rtol = 1e-12)
      expect_equal(.a$central, .b$central, tolerance = 1e-4)
      # non-trivial: a wrong f_cmt shows up here, not in the states
      expect_gt(max(abs(.b$rx__sens_central_BY_eta_lag__)), 1)
      expect_equal(.a$rx__sens_central_BY_eta_lag__, .b$rx__sens_central_BY_eta_lag__, tolerance = 1e-4)
    }
  })

  test_that("rxSensMatExp() emits a third-order forcing", {
    .mm <- "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - Vm*central/(Km + central)\n"
    .lines <- strsplit(rxSensMatExp(.mm, calcSens = c("ka", "Vm"), calcSens2 = "Vm", calcSens3 = "Vm"), "\n")[[1L]]
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_Vm_BY_Vm_BY_Vm__\\) <- ", .lines)))
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_ka_BY_Vm_BY_Vm__\\) <- ", .lines)))
    # a linear model has no forcing at any order
    .lin <- "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - cl/v*central\n"
    expect_false(any(grepl(
      "^indLin\\(",
      strsplit(rxSensMatExp(.lin, calcSens = c("ka", "cl"), calcSens2 = "cl", calcSens3 = "cl"), "\n")[[1L]]
    )))
  })

  test_that("rxSensMatExp() second-order forcing matches the ODE calcSens2 path", {
    ode_code <- "
      d/dt(depot) = -ka*depot
      d/dt(central) = ka*depot - Vm*central/(Km + central)
    "
    .code <- rxSensMatExp(ode_code, calcSens = c("ka", "Vm", "Km"), calcSens2 = c("Vm", "Km"))
    expect_true(any(grepl("^indLin\\(rx__sens_central_BY_Vm_BY_Vm__\\) <- ", strsplit(.code, "\n")[[1L]])))

    .et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    .p <- c(ka = 0.5, Vm = 10, Km = 5)
    .m <- rxSolve(rxode2(.code), .et, method = "indLin", params = .p)
    .o <- rxSolve(
      rxode2(ode_code, calcSens = c("ka", "Vm", "Km"),
                         calcSens2 = c("Vm", "Km")),
      .et,
      params = .p,
      atol = 1e-12,
      rtol = 1e-12
    )
    for (.cn in c(
      "rx__sens_central_BY_ka_BY_Vm__",
      "rx__sens_central_BY_Vm_BY_Vm__",
      "rx__sens_central_BY_Km_BY_Vm__",
      "rx__sens_central_BY_ka_BY_Km__",
      "rx__sens_central_BY_Vm_BY_Km__",
      "rx__sens_central_BY_Km_BY_Km__"
    )) {
      expect_equal(.m[[.cn]], .o[[.cn]], tolerance = 1e-4)
    }
  })

  test_that("rxSensMatExp() third-order forcing matches the ODE calcSens3 path", {
    ode_code <- "
      d/dt(depot) = -ka*depot
      d/dt(central) = ka*depot - Vm*central/(Km + central)
    "
    .cs <- c("ka", "Vm", "Km")
    .m <- suppressMessages(rxode2(rxSensMatExp(ode_code, calcSens = .cs,
                                               calcSens2 = c("Vm", "Km"),
                                               calcSens3 = "Vm")))
    .o <- suppressMessages(rxode2(ode_code, calcSens = .cs,
                                  calcSens2 = c("Vm", "Km"), calcSens3 = "Vm"))
    .et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    .p <- c(ka = 0.5, Vm = 10, Km = 5)
    .rm <- rxSolve(.m, .et, method = "indLin", params = .p, atol = 1e-12, rtol = 1e-12)
    .ro <- rxSolve(.o, .et, params = .p, atol = 1e-12, rtol = 1e-12)
    for (.cn in c(
      "rx__sens_central_BY_ka_BY_Vm_BY_Vm__",
      "rx__sens_central_BY_Vm_BY_Vm_BY_Vm__",
      "rx__sens_central_BY_Km_BY_Vm_BY_Vm__",
      "rx__sens_central_BY_ka_BY_Km_BY_Vm__",
      "rx__sens_central_BY_Vm_BY_Km_BY_Vm__",
      "rx__sens_central_BY_Km_BY_Km_BY_Vm__"
    )) {
      # non-trivial: without the forcing these are not merely inaccurate, they
      # are a different quantity
      expect_gt(max(abs(.ro[[.cn]])), 0.01)
      expect_equal(.rm[[.cn]], .ro[[.cn]], tolerance = 1e-4)
    }

    # ... and against finite differences of the second-order sensitivities,
    # which is the reference that does not share the ODE path's own machinery
    .h <- 1e-3
    .pu <- .p
    .pu[["Vm"]] <- .p[["Vm"]] + .h
    .pd <- .p
    .pd[["Vm"]] <- .p[["Vm"]] - .h
    .ru <- rxSolve(.m, .et, method = "indLin", params = .pu, atol = 1e-12, rtol = 1e-12)
    .rd <- rxSolve(.m, .et, method = "indLin", params = .pd, atol = 1e-12, rtol = 1e-12)
    for (.nm in c("Vm_BY_Vm", "Km_BY_Vm", "ka_BY_Vm")) {
      expect_equal(
        .rm[[paste0("rx__sens_central_BY_", .nm, "_BY_Vm__")]],
        (.ru[[paste0("rx__sens_central_BY_", .nm, "__")]] -
          .rd[[paste0("rx__sens_central_BY_", .nm, "__")]]) /
          (2 * .h),
        tolerance = 1e-4
      )
    }
  })

  test_that("rxSensMatExp() third-order forcing handles a fully repeated parameter", {
    # p == q == r: every differentiation path lands on the same compartment, so
    # the chained forcing must still be one line per target and the cross terms
    # must sum rather than collide.
    ode_code <- "
      d/dt(central) = -Vm*central/(Km + central)
    "
    .code <- rxSensMatExp(ode_code, calcSens = "Vm", calcSens2 = "Vm", calcSens3 = "Vm")
    .lines <- strsplit(.code, "\n")[[1L]]
    expect_equal(sum(grepl("^indLin\\(rx__sens_central_BY_Vm_BY_Vm_BY_Vm__\\) <- ", .lines)), 1L)
    .m <- suppressMessages(rxode2(.code))
    .o <- suppressMessages(rxode2(ode_code, calcSens = "Vm", calcSens2 = "Vm",
                                  calcSens3 = "Vm"))
    .et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0, cmt = "central") |>
      add.sampling(seq(0, 10, by = 1))
    .p <- c(Vm = 10, Km = 5)
    .rm <- rxSolve(.m, .et, method = "indLin", params = .p, atol = 1e-12, rtol = 1e-12)
    .ro <- rxSolve(.o, .et, params = .p, atol = 1e-12, rtol = 1e-12)
    expect_gt(max(abs(.ro$rx__sens_central_BY_Vm_BY_Vm_BY_Vm__)), 0.01)
    expect_equal(.rm$rx__sens_central_BY_Vm_BY_Vm_BY_Vm__, .ro$rx__sens_central_BY_Vm_BY_Vm_BY_Vm__, tolerance = 1e-4)
  })

  test_that("matExp symengine env can build jacobians and sensitivities", {
    mod <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
        eta.ka ~ 0.6
        eta.cl ~ 0.3
        eta.v ~ 0.1
        add.sd <- 0.7
      })
      model({
        matExp()
        k_depot_central = exp(tka + eta.ka)
        k_central_output = exp(tcl + eta.cl) / exp(tv + eta.v)
        cp = central / exp(tv + eta.v)
        cp ~ add(add.sd)
      })
    }

    s <- rxS(rxode2(mod), doConst = TRUE, promoteLinSens = TRUE)
    expect_no_error(.rxJacobian(s, c("ETA_1_", "ETA_2_", "ETA_3_")))
    expect_no_error(.rxSens(s, c("ETA_1_", "ETA_2_", "ETA_3_")))
    expect_true(exists("..jacobian", envir = s, inherits = FALSE))
    expect_true(exists("..sens", envir = s, inherits = FALSE))
  })

  test_that("matrix-exp sensitivities obey reset and multiply event jumps", {
    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl / v * central
    "
    mod <- rxode2(rxSensMatExp(ode_code, calcSens = c("ka", "cl")))
    mod_ode <- rxode2(ode_code, calcSens = c("ka", "cl"), eventSens = "jump")
    expect_equal(mod$eventSens, "jump")
    expect_false(is.null(mod$eventSensInfo))

    pars <- c(ka = 0.5, cl = 0.2, v = 10)
    et_base <- et(amt = 100, cmt = "depot") |>
      et(seq(0, 10, 1))
    et_reset <- et(amt = 100, cmt = "depot") |>
      et(time = 5, evid = 3) |>
      et(seq(0, 10, 1))
    et_mult <- et(amt = 100, cmt = "depot") |>
      et(time = 5, amt = 0.5, cmt = "central", evid = 6) |>
      et(seq(0, 10, 1))

    res_base <- rxSolve(mod, et_base, params = pars, method = "indLin")
    res_reset <- rxSolve(mod, et_reset, params = pars, method = "indLin")
    res_mult <- rxSolve(mod, et_mult, params = pars, method = "indLin")
    res_ode_reset <- rxSolve(mod_ode, et_reset, params = pars)
    res_ode_mult <- rxSolve(mod_ode, et_mult, params = pars)

    expect_equal(res_reset$central, res_ode_reset$central, tolerance = 1e-5)
    expect_equal(res_reset$rx__sens_central_BY_ka__, res_ode_reset$rx__sens_central_BY_ka__, tolerance = 1e-5)
    expect_equal(res_reset$rx__sens_central_BY_cl__, res_ode_reset$rx__sens_central_BY_cl__, tolerance = 1e-5)
    expect_equal(res_mult$central, res_ode_mult$central, tolerance = 1e-5)
    expect_equal(res_mult$rx__sens_central_BY_ka__, res_ode_mult$rx__sens_central_BY_ka__, tolerance = 1e-5)
    expect_equal(res_mult$rx__sens_central_BY_cl__, res_ode_mult$rx__sens_central_BY_cl__, tolerance = 1e-5)
  })

  test_that("matExp additive-bolus F and lag jumps match the generic ODE path", {
    # Regression: rxSensMatExp()'s additive-bolus dtau (lag-time) jump row was
    # a silent no-op for matExp models -- matExp()/indLin() models have no
    # functional dydt() (matrix-exponential primal solve, not RHS evaluation),
    # so handle_evid's usual central-difference-of-dydt Jacobian column was
    # always exactly zero for them. Fixed by having rxSensMatExp() emit
    # explicit df(x)/dy(y) lines from its already-known Jacobian (legal in a
    # matExp() model even though d/dt() lines are not) and having handle_evid
    # read the column from calc_jac instead for these models
    # (`_rxEsUseCalcJac`, set from `.rxEventSensUseCalcJac()`/`mv$indLin`).
    ode_code <- "
      alag(depot) <- exp(tlag)
      f(depot)    <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    mexp <- rxSensMatExp(ode_code, calcSens = c("tlag", "tf"))
    expect_true(any(grepl("df\\(depot\\)/dy\\(depot\\)", mexp)))
    expect_true(any(grepl("df\\(central\\)/dy\\(depot\\)", mexp)))
    expect_true(any(grepl("df\\(central\\)/dy\\(central\\)", mexp)))

    mod_mexp <- rxode2(mexp)
    mod_ode <- rxode2(ode_code, calcSens = c("tlag", "tf"), eventSens = "jump")

    pars <- c(ka = 0.5, cl = 0.2, v = 10, tlag = log(0.5), tf = qlogis(0.7))
    et1 <- et(amt = 100, cmt = "depot") |> et(seq(0, 10, by = 0.5))

    res_mexp <- rxSolve(mod_mexp, et1, params = pars, method = "indLin")
    res_ode <- rxSolve(mod_ode, et1, params = pars)

    for (cc in c(
      "central",
      "rx__sens_central_BY_tlag__",
      "rx__sens_central_BY_tf__"
    )) {
      expect_equal(res_mexp[[cc]], res_ode[[cc]], tolerance = 1e-4)
    }
  })

  test_that("matExp infusion jumps (modeled rate) match the generic ODE path", {
    ode_code <- "
      rate(depot) <- exp(trate)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    mexp <- rxSensMatExp(ode_code, calcSens = c("trate"))
    mod_mexp <- rxode2(mexp)
    mod_ode <- rxode2(ode_code, calcSens = c("trate"), eventSens = "jump")

    pars <- c(ka = 0.5, cl = 0.2, v = 10, trate = log(20))
    et1 <- et(amt = 100, cmt = "depot", rate = -1) |> et(seq(0, 10, by = 0.5))

    res_mexp <- rxSolve(mod_mexp, et1, params = pars, method = "indLin")
    res_ode <- rxSolve(mod_ode, et1, params = pars)

    expect_equal(res_mexp$central, res_ode$central, tolerance = 1e-4)
    expect_equal(res_mexp$rx__sens_central_BY_trate__, res_ode$rx__sens_central_BY_trate__, tolerance = 1e-4)
  })

  test_that("2nd-order (Hessian) jumps fire correctly for matExp compartments", {
    # Confirms the currently-implemented 2nd-order jump pieces (additive-bolus
    # F, replace, multiply -- see the event-sensitivities plan Phase F; the
    # dtau/infusion 2nd-order rows are not implemented for ANY model type
    # yet, so they are not exercised here) work identically for matExp's
    # standard-layout 2nd-order compartments as for the equivalent ODE model,
    # during an actual eventSens="jump" solve with parameter-dependent
    # dosing (not just plain ODE-sensitivity math with constant doses, which
    # is all the calcSens2/calcSens3 addition itself validated).
    ode_code_f <- "
      alag(depot) <- exp(tlag)
      f(depot)    <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars_f <- c(ka = 0.5, cl = 0.2, v = 10, tlag = log(0.5), tf = qlogis(0.7))
    et_f <- et(amt = 100, cmt = "depot") |> et(seq(0, 10, by = 0.5))
    mexp_f <- rxode2(rxSensMatExp(ode_code_f, calcSens = c("tlag", "tf"), calcSens2 = c("tlag", "tf")))
    ode_f <- rxode2(ode_code_f, calcSens = c("tlag", "tf"), calcSens2 = c("tlag", "tf"), eventSens = "jump")
    res_mexp_f <- rxSolve(mexp_f, et_f, params = pars_f, method = "indLin")
    res_ode_f <- rxSolve(ode_f, et_f, params = pars_f)
    expect_equal(res_mexp_f$rx__sens_central_BY_tf_BY_tf__, res_ode_f$rx__sens_central_BY_tf_BY_tf__, tolerance = 1e-4)

    ode_code_rm <- "
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars_rm <- c(ka = 0.5, cl = 0.2, v = 10)
    mexp_rm <- rxode2(rxSensMatExp(ode_code_rm, calcSens = "ka", calcSens2 = "ka"))
    ode_rm <- rxode2(ode_code_rm, calcSens = "ka", calcSens2 = "ka", eventSens = "jump")
    for (.evid in c(5, 6)) {
      .amt <- if (.evid == 5) 50 else 0.5
      e <- et(amt = 100, cmt = "depot") |>
        et(time = 5, amt = .amt, cmt = "central", evid = .evid) |>
        et(seq(0.5, 12, 1))
      res_mexp <- rxSolve(mexp_rm, e, params = pars_rm, method = "indLin")
      res_ode <- rxSolve(ode_rm, e, params = pars_rm)
      expect_equal(
        res_mexp$rx__sens_central_BY_ka_BY_ka__,
        res_ode$rx__sens_central_BY_ka_BY_ka__,
        tolerance = 1e-4,
        info = paste0("evid: ", .evid)
      )
    }
  })

  test_that("2nd-order additive-bolus F jump uses matExp's OWN compartment layout for a proper-subset calcSens2", {
    # The 2nd-order ddelta (F) jump write used the ODE (rxExpandSens2_)
    # compartment-index formula UNCONDITIONALLY until 2026-07-01: harmless
    # when calcSens2==calcSens (d2F is symmetric in (p,q), so the ODE and
    # matExp layouts are just a transpose of each other and every value
    # lands on a slot expecting that same value by coincidence -- see the
    # "2nd-order (Hessian) jumps" test above, which only ever used
    # calcSens2==calcSens and so could never catch this), but a REAL bug
    # once calcSens2 is a PROPER SUBSET with fewer elements than calcSens
    # (some calcSens-only index no longer has a valid "transposed" slot in
    # the smaller calcSens2 range). Isolated to a pure-F (no alag) model to
    # avoid conflating with the separately-scoped alag/dtau-row gap for
    # parameters outside calcSens2 (see the plan/memory notes on that).
    ode_code_f <- "
      f(depot) <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars_f <- c(ka = 0.5, cl = 0.2, v = 10, tf = qlogis(0.7))
    et_f <- et(amt = 100, cmt = "depot") |> et(seq(0, 10, by = 0.5))
    calcSens <- c("tf", "ka", "cl")
    calcSens2 <- c("tf")
    mexp_f <- rxode2(rxSensMatExp(ode_code_f, calcSens = calcSens, calcSens2 = calcSens2))
    ode_f <- rxode2(ode_code_f, calcSens = calcSens, calcSens2 = calcSens2, eventSens = "jump")
    res_mexp_f <- rxSolve(mexp_f, et_f, params = pars_f, method = "indLin")
    res_ode_f <- rxSolve(ode_f, et_f, params = pars_f)
    for (cc in c(
      "rx__sens_central_BY_tf_BY_tf__",
      "rx__sens_central_BY_ka_BY_tf__",
      "rx__sens_central_BY_cl_BY_tf__"
    )) {
      expect_equal(res_mexp_f[[cc]], res_ode_f[[cc]], tolerance = 1e-4)
    }
  })

  test_that("3rd-order additive-bolus F jump fires correctly for matExp compartments (Phase H1)", {
    # Same confirmation as the 2nd-order test above, one order deeper: the
    # H1 additive-bolus F-row 3rd-order jump (the only 3rd-order jump piece
    # implemented so far) works identically for matExp's standard-layout
    # 3rd-order compartments as for the equivalent ODE model.
    ode_code_f <- "
      f(depot)    <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars_f <- c(ka = 0.5, cl = 0.2, v = 10, tf = qlogis(0.7))
    et_f <- et(amt = 100, cmt = "depot") |> et(seq(0, 10, by = 0.5))
    mexp3 <- rxode2(rxSensMatExp(ode_code_f,
      calcSens = c("tf", "ka"), calcSens2 = c("tf", "ka"), calcSens3 = "tf"
    ))
    ode3 <- rxode2(ode_code_f,
      calcSens = c("tf", "ka"), calcSens2 = c("tf", "ka"), calcSens3 = "tf",
      eventSens = "jump"
    )
    res_mexp <- rxSolve(mexp3, et_f, params = pars_f, method = "indLin")
    res_ode <- rxSolve(ode3, et_f, params = pars_f)
    expect_equal(
      res_mexp$rx__sens_central_BY_tf_BY_tf_BY_tf__,
      res_ode$rx__sens_central_BY_tf_BY_tf_BY_tf__,
      tolerance = 1e-4
    )
  })

  test_that("second-order dtau/lag row (Leibniz term) fires correctly for matExp compartments", {
    # Regression for a genuine compartment-ORDER mismatch found while
    # investigating why the dtau row's 2nd-order jump appeared to vanish for
    # matExp: rxSensMatExp() lists 2nd-order compartments p-outer/q-inner,
    # while the ODE path's rxExpandSens2_ layout is q-outer/p-inner. d2F/d3F
    # never exposed this because their (p,q) values are symmetric by
    # construction (differentiating F symbolically twice always commutes),
    # so writing into the "swapped" slot is invisible. The dtau row's
    # 3-term-only piece is NOT symmetric on its own; only after the Leibniz
    # term was added (making the full result symmetric again) did the
    # per-model-type compartment index actually matter for correctness. The
    # Leibniz term itself also needs a matExp-specific source for dS^p_k/dt
    # (dydt() is a no-op stub for matExp) -- computed from the constant
    # (time-invariant) physical Jacobian via calc_jac dotted with the
    # pre/post-jump sensitivity difference, exact for a linear system.
    ode_code <- "
      alag(depot) <- exp(tlag)
      f(depot)    <- expit(tf)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars <- c(ka = 0.5, cl = 0.2, v = 10, tlag = log(0.5), tf = qlogis(0.7))
    e <- et(amt = 100, cmt = "depot") |> et(seq(0.55, 10, by = 0.5))
    mexp2 <- rxode2(rxSensMatExp(ode_code, calcSens = c("tlag", "tf"), calcSens2 = c("tlag", "tf")))
    ode2 <- rxode2(ode_code, calcSens = c("tlag", "tf"), calcSens2 = c("tlag", "tf"),
                   eventSens = "jump")
    res_mexp <- rxSolve(mexp2, e, pars, method = "indLin", atol = 1e-12, rtol = 1e-12)
    res_ode <- rxSolve(ode2, e, pars, atol = 1e-12, rtol = 1e-12)
    expect_equal(res_mexp$rx__sens_central_BY_tlag_BY_tf__, res_ode$rx__sens_central_BY_tlag_BY_tf__, tolerance = 1e-8)
    expect_gt(max(abs(res_ode$rx__sens_central_BY_tlag_BY_tf__)), 1)
  })

  test_that("second-order infusion-boundary Leibniz term fires correctly for matExp compartments", {
    # Same compartment-order + matExp-specific-Jacobian-source fix as the
    # dtau row's own matExp regression above, applied to the infusion
    # moving-boundary-from-alag case: a fixed-rate infusion whose start/stop
    # time shifts with a modeled alag.
    ode_code <- "
      alag(central) <- exp(tlag)
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars <- c(ka = 0.5, cl = 0.2, v = 10, tlag = log(0.5))
    e <- et(amt = 100, cmt = "central", rate = 20) |> et(seq(0.55, 15, by = 0.5))
    mexp2 <- rxode2(rxSensMatExp(ode_code, calcSens = "tlag", calcSens2 = "tlag"))
    ode2 <- rxode2(ode_code, calcSens = "tlag", calcSens2 = "tlag", eventSens = "jump")
    res_mexp <- rxSolve(mexp2, e, pars, method = "indLin", atol = 1e-12, rtol = 1e-12)
    res_ode <- rxSolve(ode2, e, pars, atol = 1e-12, rtol = 1e-12)
    expect_equal(
      res_mexp$rx__sens_central_BY_tlag_BY_tlag__,
      res_ode$rx__sens_central_BY_tlag_BY_tlag__,
      tolerance = 1e-8
    )
    expect_gt(max(abs(res_ode$rx__sens_central_BY_tlag_BY_tlag__)), 1)
  })

  test_that("second-order infusion-boundary Leibniz term propagates to a coupled matExp compartment", {
    # Same coupled-compartment regression as the dtau row above, for the
    # infusion-boundary Leibniz term: depot infused (alag/F/dur all
    # modeled), central observed.
    ode_code <- "
      alag(depot) <- tlag
      f(depot)    <- doseAmt
      dur(depot)  <- tinf
      d/dt(depot)   = -ka * depot
      d/dt(central) =  ka * depot - cl/v * central
    "
    pars <- c(ka = 1, cl = 6, v = 60, tlag = 10, doseAmt = 200, tinf = 10)
    e <- et(amt = 1, cmt = "depot", rate = -2) |> et(seq(0.53, 60, by = 0.5))
    mexp2 <- rxode2(rxSensMatExp(ode_code,
      calcSens = c("tlag", "doseAmt", "tinf"), calcSens2 = c("tlag", "doseAmt", "tinf")
    ))
    ode2 <- rxode2(ode_code,
      calcSens = c("tlag", "doseAmt", "tinf"), calcSens2 = c("tlag", "doseAmt", "tinf"),
      eventSens = "jump"
    )
    res_mexp <- rxSolve(mexp2, e, pars, method = "indLin", atol = 1e-11, rtol = 1e-11)
    res_ode <- rxSolve(ode2, e, pars, atol = 1e-11, rtol = 1e-11)
    expect_equal(
      res_mexp$rx__sens_central_BY_tlag_BY_tlag__,
      res_ode$rx__sens_central_BY_tlag_BY_tlag__,
      tolerance = 1e-8
    )
    expect_gt(max(abs(res_ode$rx__sens_central_BY_tlag_BY_tlag__)), 1)
  })

  test_that("rxS() incorporates indLin() forcing (Michaelis-Menten) without error", {
    .mm <- paste(
      "matExp()",
      "cmt(depot)",
      "cmt(central)",
      "k_depot_central = exp(THETA[1])",
      "indLin(central) <- -exp(THETA[2])*central/(exp(THETA[3])+central)",
      "cp = central/exp(THETA[4])",
      "rx_pred_~cp",
      "rx_r_~1",
      sep = "\n"
    )
    # Regression: rxS() previously threw "attempt to use zero-length variable
    # name" on the indLin() left-hand side.
    .s <- rxode2::rxS(.mm, TRUE, promoteLinSens = FALSE)
    expect_true(is.environment(.s))
    # The materialized d/dt(central) Jacobian must include the Michaelis-Menten
    # term (forcing incorporated, not dropped) and a non-zero parameter
    # sensitivity for Vmax (THETA[2]).
    .jac <- rxode2::.rxJacobian(.s, c("depot", "central", "THETA_2_"))
    expect_true(any(
      grepl("df\\(central\\)/dy\\(central\\)", .jac) &
        grepl("exp\\(THETA\\[3\\]\\)", .jac)
    ))
    expect_true(any(
      grepl("df\\(central\\)/dy\\(THETA_2_\\)", .jac) &
        grepl("central", .jac)
    ))
  })

  test_that("an indLin() forcing that references a state is evaluated at that state", {
    # rxode2#1183: the forcing function took no state vector and codegen skipped
    # the __zzStateVar__ population loop for ode_indLinVec, so the state locals
    # kept their NA_REAL declaration and a Michaelis-Menten forcing solved to NA.
    # The matExp model is a string so the micro-constant name stays out of R.
    mexp <- suppressMessages(rxode2(paste("matExp()",
                                          "cmt(depot)",
                                          "cmt(central)",
                                          "k_depot_central = 1",
                                          "vmax = 10",
                                          "km = 5",
                                          "indLin(central) <- -vmax*central/(km+central)",
                                          "cp = central/20",
                                          sep = "\n")))
    ode <- suppressMessages(rxode2({
      vmax <- 10
      km <- 5
      d/dt(depot) <- -1 * depot
      d/dt(central) <- 1 * depot - vmax * central / (km + central)
      cp <- central / 20
    }))
    e <- et(amt = 100, cmt = "depot") |> et(seq(0, 20, by = 0.5))
    ref <- rxSolve(ode, e, atol = 1e-10, rtol = 1e-10)

    fine <- rxSolve(mexp, e, method = "indLin", hmax = 0.001)
    expect_false(any(is.na(fine$central)))
    expect_equal(fine$central, ref$central, tolerance = 1e-3)
    expect_gt(max(abs(ref$central)), 1)

    # rxode2#1185: the relinearization step is chosen from a local error
    # estimate now, so `atol`/`rtol` -- not `hmax` -- is what refines the
    # answer.  It is still first order, so the error falls like the square root
    # of the tolerance.
    dCoarse <- max(abs(rxSolve(mexp, e, method = "indLin", atol = 1e-4, rtol = 1e-4)$central - ref$central))
    dFine <- max(abs(rxSolve(mexp, e, method = "indLin", atol = 1e-8, rtol = 1e-8)$central - ref$central))
    expect_lt(dFine, dCoarse / 2)

    # Same forcing through the braced rxode2({...}) front end rather than a
    # string.  One compartment, so no k_from_to micro constant is needed.
    mexpBraced <- suppressMessages(rxode2({
      matExp()
      cmt(central)
      vmax <- 10
      km <- 5
      indLin(central) <- -vmax * central / (km + central)
    }))
    odeMm <- suppressMessages(rxode2({
      vmax <- 10
      km <- 5
      d/dt(central) <- -vmax * central / (km + central)
    }))
    eb <- et(amt = 100, cmt = "central") |> et(seq(0, 20, by = 0.5))
    refMm <- rxSolve(odeMm, eb, atol = 1e-10, rtol = 1e-10)
    fineBraced <- rxSolve(mexpBraced, eb, method = "indLin", hmax = 0.001)
    expect_false(any(is.na(fineBraced$central)))
    expect_equal(fineBraced$central, refMm$central, tolerance = 1e-3)
  })

  test_that("wIndLin reports the states whose indLin() forcing depends on a state", {
    # rxode2#1184: modelVars$indLin$wIndLin was hardcoded empty, so it claimed
    # no state ever carries a state-dependent forcing.  It is now filled by
    # replaying the parsed assignments and indLin() forcings in source order, so
    # hand-written matExp() models are covered too.  fullIndLin stays FALSE, so
    # rxData.cpp still selects doIndLin 1/2 and nothing changes numerically.
    .wIndLin <- function(code) {
      rxModelVars(suppressMessages(rxode2(paste(code, collapse = "\n"))))$indLin$wIndLin
    }

    # a linear matExp() model has no forcing at all
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(depot)",
        "cmt(central)",
        "k_depot_central = 1",
        "k_central_output = 0.1",
        "cp = central/20"
      )),
      setNames(integer(0), character(0))
    )

    # a forcing that references no state keeps the cheap non-iterating path
    expect_equal(
      .wIndLin(c("matExp()", "cmt(Gc)", "k_Gc_output = 0.1", "Gprod = 3", "indLin(Gc) <- Gprod")),
      setNames(integer(0), character(0))
    )

    # Michaelis-Menten: the forcing on central references central
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(depot)",
        "cmt(central)",
        "k_depot_central = 1",
        "vmax = 10",
        "km = 5",
        "indLin(central) <- -vmax*central/(km+central)",
        "cp = central/20"
      )),
      c(central = 1L)
    )

    # van der Pol: the forcing on dy references both y and dy
    expect_equal(
      .wIndLin(c("matExp()", "cmt(y)", "cmt(dy)", "k_dy_y = 1", "indLin(dy) <- mu*(1-y^2)*dy - y")),
      c(dy = 1L)
    )

    # a forcing may reference a state other than its own
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(depot)",
        "cmt(central)",
        "k_depot_central = 1",
        "kin = 3",
        "indLin(central) <- kin*depot"
      )),
      c(central = 1L)
    )

    # each forcing is classified on its own
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(a)",
        "cmt(b)",
        "k_a_b = 1",
        "kin = 3",
        "vmax = 1",
        "km = 2",
        "indLin(a) <- kin",
        "indLin(b) <- -vmax*b/(km+b)"
      )),
      c(b = 1L)
    )

    # an unconditional forcing overwrites rx_indLin_<state>, so only the last
    # one counts
    expect_equal(
      .wIndLin(c("matExp()", "cmt(a)", "kin = 3", "indLin(a) <- a", "indLin(a) <- kin")),
      setNames(integer(0), character(0))
    )
    expect_equal(.wIndLin(c("matExp()", "cmt(a)", "kin = 3", "indLin(a) <- kin", "indLin(a) <- a")), c(a = 0L))

    # a forcing inside an if/while may not run, so it adds to the forcings
    # already recorded rather than replacing them
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(a)",
        "kin = 3",
        "if (t < 2) {",
        "  indLin(a) <- a",
        "} else {",
        "  indLin(a) <- kin",
        "}"
      )),
      c(a = 0L)
    )
    expect_equal(
      .wIndLin(c("matExp()", "cmt(a)", "kin = 3", "indLin(a) <- kin", "if (t < 2) {", "  indLin(a) <- a", "}")),
      c(a = 0L)
    )
    # ... but an unconditional forcing after the block still wins
    expect_equal(
      .wIndLin(c("matExp()", "cmt(a)", "kin = 3", "if (t < 2) {", "  indLin(a) <- a", "}", "indLin(a) <- kin")),
      setNames(integer(0), character(0))
    )
    # nested blocks nest: the forcing is still only conditional
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(a)",
        "kin = 3",
        "if (t < 2) {",
        "  if (t < 1) {",
        "    indLin(a) <- a",
        "  }",
        "  indLin(a) <- kin",
        "}"
      )),
      c(a = 0L)
    )
    # a while block counts the same way
    expect_equal(
      .wIndLin(c("matExp()", "cmt(a)", "kin = 3", "n = 0", "while (n < 1) {", "  indLin(a) <- a", "  n = n + 1", "}")),
      c(a = 0L)
    )
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(a)",
        "kin = 3",
        "n = 0",
        "while (n < 1) {",
        "  indLin(a) <- a",
        "  n = n + 1",
        "}",
        "indLin(a) <- kin"
      )),
      setNames(integer(0), character(0))
    )

    # the compartment may be declared after the forcing that references it
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(depot)",
        "indLin(depot) <- kin*central",
        "cmt(central)",
        "k_depot_central = 1",
        "kin = 3"
      )),
      c(depot = 0L)
    )

    # the forcing may reach the state through an lhs rather than naming it
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "vmax = 1",
        "km = 2",
        "cp = central/20",
        "indLin(central) <- -vmax*cp/(km+cp)"
      )),
      c(central = 0L)
    )
    # ... through a chain of them
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "cp = central/20",
        "eff = 3*cp",
        "indLin(central) <- -eff"
      )),
      c(central = 0L)
    )
    # ... but an lhs that never sees a state does not flag it
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "kin = 3",
        "eff = 2*kin",
        "indLin(central) <- eff"
      )),
      setNames(integer(0), character(0))
    )

    # statement order decides: an lhs reassigned to something state free before
    # the forcing reads it no longer carries the state
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "kin = 3",
        "cp = central/20",
        "cp = kin",
        "indLin(central) <- cp"
      )),
      setNames(integer(0), character(0))
    )
    # ... but reassigning it after the forcing has read it changes nothing
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "kin = 3",
        "cp = central/20",
        "indLin(central) <- cp",
        "cp = kin"
      )),
      c(central = 0L)
    )
    # ... and a conditional reassignment may not happen, so it only adds
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "kin = 3",
        "cp = central/20",
        "if (t < 2) {",
        "  cp = kin",
        "}",
        "indLin(central) <- cp"
      )),
      c(central = 0L)
    )
    # ... including a reassignment inside a while block
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "kin = 3",
        "cp = central/20",
        "n = 0",
        "while (n < 1) {",
        "  cp = kin",
        "  n = n + 1",
        "}",
        "indLin(central) <- cp"
      )),
      c(central = 0L)
    )
    # a self-referencing update keeps the dependency
    expect_equal(
      .wIndLin(c(
        "matExp()",
        "cmt(central)",
        "k_central_output = 0.1",
        "cp = central/20",
        "cp = cp*2",
        "indLin(central) <- cp"
      )),
      c(central = 0L)
    )

    # a model converted from ODEs by indLin() round-trips: the conversion puts
    # every state-dependent term in the A matrix, so its forcing is state free
    .conv <- suppressMessages(rxode2(indLin(suppressMessages(rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central + kin
    })))))
    expect_false(is.null(rxModelVars(.conv)$indLin$f))
    expect_equal(rxModelVars(.conv)$indLin$wIndLin, setNames(integer(0), character(0)))

    # rxode2#1185 drives fullIndLin off wIndLin, so a state-dependent forcing
    # now selects the iterating dispatch (codes 3/4) and a state-free one does
    # not
    .mexp <- suppressMessages(rxode2(paste("matExp()",
                                           "cmt(central)",
                                           "vmax = 10",
                                           "km = 5",
                                           "indLin(central) <- -vmax*central/(km+central)",
                                           sep = "\n")))
    expect_true(rxModelVars(.mexp)$indLin$fullIndLin)
    expect_false(rxModelVars(.conv)$indLin$fullIndLin)

    # a plain ODE model has no indLin element to report
    expect_length(
      rxModelVars(suppressMessages(rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
    })))$indLin,
      0
    )
  })

  test_that("rxSensMatExp() calcSens2/calcSens3 match the generic ODE path (linear)", {
    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl/v * central
    "
    et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    pars <- c(ka = 0.5, cl = 0.2, v = 10)

    mexp2 <- rxSensMatExp(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"))
    expect_true(any(grepl("cmt\\(rx__sens_central_BY_ka_BY_cl__\\)", mexp2)))

    mod_mexp <- rxode2(mexp2)
    mod_ode <- rxode2(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"))
    res_mexp <- rxSolve(mod_mexp, et, method = "indLin", params = pars)
    res_ode <- rxSolve(mod_ode, et, params = pars)

    for (cc in c(
      "rx__sens_central_BY_ka_BY_ka__",
      "rx__sens_central_BY_ka_BY_cl__",
      "rx__sens_central_BY_cl_BY_ka__",
      "rx__sens_central_BY_cl_BY_cl__"
    )) {
      expect_equal(res_mexp[[cc]], res_ode[[cc]], tolerance = 1e-4)
    }

    # Third order: no generic-ODE calcSens3 path exists yet to compare against
    # (see the event-sensitivities plan), so validate against a finite
    # difference of the analytic *second*-order sensitivity (the same
    # cross-check strategy used for the second-order DDE/event-jump work).
    eps <- 1e-4
    p1 <- pars
    p1["cl"] <- pars["cl"] + eps
    p2 <- pars
    p2["cl"] <- pars["cl"] - eps
    r1 <- rxSolve(mod_mexp, et, method = "indLin", params = p1)
    r2 <- rxSolve(mod_mexp, et, method = "indLin", params = p2)
    fd3 <- (r1$rx__sens_central_BY_ka_BY_ka__ - r2$rx__sens_central_BY_ka_BY_ka__) / (2 * eps)

    mexp3 <- rxSensMatExp(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"), calcSens3 = c("ka", "cl"))
    expect_true(any(grepl("cmt\\(rx__sens_central_BY_ka_BY_ka_BY_cl__\\)", mexp3)))
    mod_mexp3 <- rxode2(mexp3)
    res_mexp3 <- rxSolve(mod_mexp3, et, method = "indLin", params = pars)
    expect_equal(fd3, res_mexp3$rx__sens_central_BY_ka_BY_ka_BY_cl__, tolerance = 1e-4)
  })

  test_that("rxSensMatExp() calcSens2/calcSens3 handle repeated parameters (Hessian diagonal)", {
    # calcSens2/calcSens3 reusing a calcSens parameter makes several distinct
    # cross-term families route to the same source compartment (e.g. the
    # "from S^p_k" and "from S^q_j" terms collapse when p == q); regression
    # test for the accumulator that sums (rather than duplicates/overwrites)
    # those contributions -- see .rxIndLinNdAccumulator().
    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl/v * central
    "
    mexp2 <- rxSensMatExp(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"))
    # exactly one definition per (from,to) pair -- no duplicate/conflicting
    # k_..._nd assignment for the ka-ka diagonal entry
    .lhs <- sub("\\s*=.*$", "", grep("^k[_.]", mexp2, value = TRUE))
    expect_equal(sum(duplicated(.lhs)), 0L)

    et <- eventTable() |>
      add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |>
      add.sampling(seq(0, 10, by = 1))
    pars <- c(ka = 0.5, cl = 0.2, v = 10)
    mod_mexp <- rxode2(mexp2)
    mod_ode <- rxode2(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"))
    res_mexp <- rxSolve(mod_mexp, et, method = "indLin", params = pars)
    res_ode <- rxSolve(mod_ode, et, params = pars)
    expect_equal(res_mexp$rx__sens_central_BY_ka_BY_ka__, res_ode$rx__sens_central_BY_ka_BY_ka__, tolerance = 1e-4)

    # fully-degenerate third order (p == q == r)
    mexp3 <- rxSensMatExp(ode_code, calcSens = c("ka", "cl"), calcSens2 = c("ka", "cl"), calcSens3 = c("ka"))
    .lhs3 <- sub("\\s*=.*$", "", grep("^k[_.]", mexp3, value = TRUE))
    expect_equal(sum(duplicated(.lhs3)), 0L)
    mod_mexp3 <- rxode2(mexp3)
    res_mexp3 <- rxSolve(mod_mexp3, et, method = "indLin", params = pars)
    expect_true(is.numeric(res_mexp3$rx__sens_central_BY_ka_BY_ka_BY_ka__))
  })

  test_that("rxSensMatExp() calcSens2/calcSens3 validation errors", {
    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl/v * central
    "
    expect_error(rxSensMatExp(ode_code, calcSens = "ka", calcSens2 = "cl"))
    expect_error(rxSensMatExp(ode_code, calcSens = "ka", calcSens3 = "ka"))
    expect_error(rxSensMatExp(ode_code, calcSens = "ka", calcSens2 = "ka", calcSens3 = "cl"))
  })

  test_that("rxSensMatExp() excludes linCmt() states from calcSens2/calcSens3", {
    mod <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
      })
      model({
        matExp()
        k_depot_central <- exp(tka)
        k_central_output <- exp(tcl) / exp(tv)
        cp <- central / exp(tv)
        cp ~ add(0.1)
      })
    }
    .code <- rxSensMatExp(rxode2(mod), calcSens = "tka", calcSens2 = "tka")
    # a plain matExp() model has no linCmt() compartments, so nothing should
    # be excluded/changed -- this is the regression guard for the exclusion
    # logic itself (states are computed as setdiff(rxState(.env),
    # c("output", .rxLinCmt(.mv)))) not silently dropping ordinary states.
    expect_true(any(grepl("cmt\\(rx__sens_central_BY_tka_BY_tka__\\)", .code)))
    expect_true(any(grepl("cmt\\(rx__sens_depot_BY_tka_BY_tka__\\)", .code)))
  })

  test_that("inspecting rxSensMatExp() output without solving does not leak indLin state to the next model", {
    # Regression for a real crash (uncaught Rcpp::exception "unsupported
    # indLin code: 0", also observed as a C stack overflow depending on
    # platform/timing): `.rxState$indLinInfo` (R/rxode2.R) is a package-level
    # global used to carry matExp/indLin metadata into codegen. It was only
    # ever reset via `.clearME()`'s `on.exit()` on the FULL model-compile
    # closure -- a code path that calling `rxSensMatExp()` on a model and
    # merely inspecting the generated text (as above, never solving it)
    # does NOT reach. That left `.rxState$indLinInfo` set from this matExp model,
    # which then silently attached itself to the NEXT, completely
    # unrelated model built afterward -- corrupting its `mv$indLin` field
    # and making `rxSolve.default()` force-select `method="indLin"` on a
    # plain ODE model, which then crashed inside `indLin()` since the
    # model's own `doIndLin` was correctly 0. Fixed by resetting
    # `.rxState$indLinInfo` in `rxGetModel()` whenever the CURRENT model has no
    # indLin structure of its own.
    mod <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
      })
      model({
        matExp()
        k_depot_central <- exp(tka)
        k_central_output <- exp(tcl) / exp(tv)
        cp <- central / exp(tv)
        cp ~ add(0.1)
      })
    }
    .code <- rxSensMatExp(rxode2(mod), calcSens = "tka", calcSens2 = "tka")

    ode_code <- "
      d/dt(depot) = -ka * depot
      d/dt(central) = ka * depot - cl / v * central
    "
    plain <- rxode2(ode_code)
    expect_equal(length(rxModelVars(plain)$indLin), 0L)
    et <- eventTable() |> add.dosing(dose = 100, nbr.doses = 1, start.time = 0) |> add.sampling(seq(0, 10, by = 1))
    expect_no_error(
      rxSolve(plain, et, params = c(ka = 0.5, cl = 0.2, v = 10))
    )
  })

  test_that("matExp(): cmt() of an assigned variable is a compartment, not a state, as in an ODE model", {
    # the ODE twin: cmt(cp) after the states is an extra compartment
    o <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      cp <- central / v
      cmt(cp)
    })
    expect_identical(rxModelVars(o)$state, c("depot", "central"))
    expect_identical(rxModelVars(o)$stateExtra, "cp")
    p <- c(ka = 0.5, cl = 10, v = 50)
    ev <- et(amt = 100, cmt = "depot") |> et(c(0, 1, 4, 12))
    # observations named by the extra compartment are valid too
    evCp <- et(amt = 100, cmt = "depot") |> et(c(0, 1, 4, 12), cmt = "cp")
    .ode <- function(e) {
      as.data.frame(rxSolve(o, p, e, rtol = 1e-10, atol = 1e-12))[, c("time", "cp", "depot", "central")]
    }
    ode <- .ode(ev)
    expect_equal(.ode(evCp), ode)
    # the cmt(cp) last, first, before its assignment, and with the rate
    # constants' sink declared before it
    for (code in c(
      "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v\ncmt(cp)",
      "matExp()\ncmt(cp)\ncmt(depot)\ncmt(central)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v",
      "matExp()\ncmt(depot)\ncmt(central)\ncmt(cp)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v",
      "matExp()\ncmt(depot)\ncmt(central)\ncmt(output)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v\ncmt(cp)"
    )) {
      m <- rxode2(code)
      mv <- rxModelVars(m)
      expect_setequal(mv$state, c("depot", "central", "output"))
      expect_identical(mv$stateExtra, "cp")
      for (e in list(ev, evCp)) {
        s <- as.data.frame(rxSolve(m, p, e, method = "indLin"))
        expect_identical(sum(names(s) == "cp"), 1L)
        # 1e-8: the matrix exponential is exact to rounding, and the ODE twin
        # is solved to rtol 1e-10
        expect_equal(s[, c("time", "cp", "depot", "central")], ode, tolerance = 1e-8)
        expect_equal(s$output, 100 - s$depot - s$central, tolerance = 1e-8)
      }
    }
    # a dose into the extra compartment is ignored, as in the ODE twin
    evDose <- et(amt = 100, cmt = "depot") |> et(amt = 5, time = 2, cmt = "cp") |> et(c(0, 1, 2, 4, 12))
    expect_warning(
      .o <- as.data.frame(rxSolve(o, p, evDose, rtol = 1e-10, atol = 1e-12)),
      "dose to compartment 3 ignored"
    )
    expect_warning(
      .s <- as.data.frame(rxSolve(
        rxode2("matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v\ncmt(cp)"),
        p,
        evDose,
        method = "indLin"
      )),
      "dose to compartment 4 ignored"
    )
    expect_equal(.s[, c("time", "cp", "depot", "central")], .o[, c("time", "cp", "depot", "central")], tolerance = 1e-8)
  })

  test_that("matExp(): an initial condition next to a cmt() of an assigned variable stays in each subject's states", {
    # Pins that the initial-condition write-back for the extra cp does not
    # touch depot: cp has no slot among the op->neq states.  Only a
    # parameter-dependent x(0) (depot(0) = d0) generates the write-back; a
    # constant one is set another way.  With two subjects on one core, a write
    # past subject 2's states would show as subject 1's depot at t = 0.
    p <- c(ka = 0.5, cl = 10, v = 50, d0 = 100)
    ev <- rbind(
      data.frame(id = 1L, time = c(0, 1, 2), amt = 0, evid = 0L, cmt = "central"),
      data.frame(id = 2L, time = 0, amt = 0, evid = 0L, cmt = "central")
    )
    m <- rxode2(
      "matExp()\ncmt(depot)\ncmt(central)\ncmt(cp)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v\ndepot(0) = d0"
    )
    expect_identical(rxModelVars(m)$stateExtra, "cp")
    o <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      depot(0) <- d0
      cp <- central / v
      cmt(cp)
    })
    s <- as.data.frame(rxSolve(m, p, ev, method = "indLin", cores = 1L))
    .o <- as.data.frame(rxSolve(o, p, ev, cores = 1L, rtol = 1e-10, atol = 1e-12))
    expect_equal(s$id, c(1L, 1L, 1L, 2L))
    expect_equal(s$depot, 100 * exp(-0.5 * c(0, 1, 2, 0)), tolerance = 1e-8)
    # 1e-8: the matrix exponential is exact to rounding, and the ODE twin is
    # solved to rtol 1e-10
    expect_equal(
      s[, c("id", "time", "cp", "depot", "central")],
      .o[, c("id", "time", "cp", "depot", "central")],
      tolerance = 1e-8
    )
  })

  test_that("matExp(): the ODE parser's refusals of a d/dt() apply to a compartment a rate constant names", {
    # the parser prints the reason and raises "syntax errors"
    .err <- function(code, why) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      expect_match(paste(.out, collapse = "\n"), why, fixed = TRUE)
    }
    .head <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    # assigned with `=`, whichever comes first, or a constant value
    .err("matExp()\ncmt(depot)\ncmt(cp)\nk_depot_cp = ka\ncp = 3", "cannot assign state variable cp;")
    .err(paste0(.head, "cp = central/v\ncmt(cp)\nk_central_cp = ka"), "cannot assign state variable cp;")
    .err(paste0(.head, "k_central_cp = ka\ncp = central/v"), "cannot assign state variable cp;")
    .err(paste0(.head, "cp = 5\nk_central_cp = ka"), "cannot assign state variable cp;")
    # an indLin() forcing moves amount into it as a rate constant does
    .err(paste0(.head, "cp = central/v\ncmt(cp)\nindLin(cp) <- 1.5"), "cannot assign state variable cp;")
    # a string variable, with or without cmt(), and suppressed
    for (.s in c("s = \"a\"\nk_depot_s = ka", "s = \"a\"\ncmt(s)\nk_depot_s = ka", "s ~ \"a\"\nk_depot_s = ka")) {
      .err(paste0(.head, .s), "'s' cannot be a derivative and string variable")
    }
    # levels() declares a string variable too, before or after its cmt()
    for (.s in c(
      "levels(s) <- c(\"a\", \"b\")\nk_depot_s = ka",
      "levels(s) <- c(\"a\", \"b\")\ncmt(s)\nk_depot_s = ka",
      "cmt(s)\nlevels(s) <- c(\"a\", \"b\")\nk_depot_s = ka",
      "levels(s) ~ c(\"a\", \"b\")\nk_depot_s = ka"
    )) {
      .err(paste0(.head, .s), "'s' cannot be a derivative and string variable")
    }
    # a string variable with cmt() and no rate constant is an extra, as in an
    # ODE model
    .ode <- "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot\n"
    for (.s in c(
      "s = \"a\"\ncmt(s)",
      "levels(s) <- c(\"a\", \"b\")\ncmt(s)",
      "cmt(s)\nlevels(s) <- c(\"a\", \"b\")",
      "levels(s) ~ c(\"a\", \"b\")\ncmt(s)"
    )) {
      expect_identical(rxModelVars(rxode2(paste0(.head, .s)))$stateExtra, "s")
      if (!startsWith(.s, "s =")) {
        expect_identical(rxModelVars(rxode2(paste0(.ode, .s)))$stateExtra, "s")
      }
    }
  })

  test_that("matExp(): a suppressed `~` assignment that a rate constant names is refused, in any order", {
    # later reads of a `~`-assigned compartment would see the assignment, not
    # the state; the refusal is the one `=` gets, printed once
    .msg <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      grep("cannot assign state variable cp", .out, value = TRUE)
    }
    .why <- ":ERR: cannot assign state variable cp; For initial condition assignment use 'cp(0) = #'.:"
    .head <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    for (.s in c(
      "cp ~ central/v\nk_central_cp = ka",
      "k_central_cp = ka\ncp ~ central/v",
      "cp ~ central/v\ncmt(cp)\nk_central_cp = ka",
      "cmt(cp)\ncp ~ central/v\nk_central_cp = ka",
      "k_central_cp = ka\ncmt(cp)\ncp ~ central/v",
      "k_central_cp = ka\ncp ~ central/v\ncmt(cp)",
      "cp ~ 5\nk_central_cp = ka",
      "cp ~ 5\ncmt(cp)\nk_central_cp = ka"
    )) {
      expect_identical(.msg(paste0(.head, .s)), .why)
    }
  })

  test_that("matExp(): a suppressed `~` assignment declared with cmt() and no rate constant is an extra", {
    .head <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    p <- c(ka = 0.5, v = 50)
    ev <- et(amt = 100, cmt = "depot") |> et(c(0, 1, 2))
    for (.s in c("cp ~ central/(2*v)\ncmt(cp)\ny <- cp", "cmt(cp)\ncp ~ central/(2*v)\ny <- cp")) {
      m <- rxode2(paste0(.head, .s))
      expect_identical(rxModelVars(m)$state, c("depot", "central"))
      expect_identical(rxModelVars(m)$stateExtra, "cp")
      s <- as.data.frame(rxSolve(m, p, ev, method = "indLin"))
      expect_equal(s$y, s$central / 100, tolerance = 1e-12)
    }
  })

  test_that("matExp(): a user compartment whose name starts with rx is not exempt", {
    .head <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    m <- rxode2(paste0(.head, "rxn = central/v\ncmt(rxn)"))
    expect_identical(rxModelVars(m)$state, c("depot", "central"))
    expect_identical(rxModelVars(m)$stateExtra, "rxn")
    .out <- capture.output(expect_error(
      rxode2(paste0(.head, "cmt(rxn)\nrxn = central/v\nk_central_rxn = ka")),
      "syntax errors"
    ))
    expect_match(paste(.out, collapse = "\n"), "cannot assign state variable rxn;", fixed = TRUE)
  })

  test_that("matExp(): a rate constant may read a cmt() of a state-free assigned variable", {
    # the ODE twin accepts it; the extra is not a state, so it does not make the
    # rate constant state dependent (a literal constant reads NA through cmt()
    # here, as in an ODE model, until #2278)
    m <- rxode2("matExp()\ncmt(depot)\ncmt(central)\nscale = 2*v\ncmt(scale)\nk_depot_central = ka*scale")
    expect_identical(rxModelVars(m)$stateExtra, "scale")
    s <- as.data.frame(rxSolve(
      m,
      c(ka = 0.5, v = 1),
      et(amt = 100, cmt = "depot") |> et(c(0, 1, 2)),
      method = "indLin"
    ))
    expect_equal(s$depot, 100 * exp(-c(0, 1, 2)), tolerance = 1e-8)
    expect_equal(s$scale, rep(2, 3))
    # an extra that reads a state still makes the rate constant state dependent
    .out <- capture.output(expect_error(
      rxode2("matExp()\ncmt(depot)\ncmt(central)\ncp = central/v\ncmt(cp)\nk_depot_central = ka*cp"),
      "syntax errors"
    ))
    expect_match(paste(.out, collapse = "\n"), "depends on the compartment", fixed = TRUE)
    # so does one assigned from a state after the rate constant reads it: the
    # read sees the last record's value
    .out <- capture.output(expect_error(
      rxode2("matExp()\ncmt(depot)\ncmt(central)\ncmt(cp)\nk_depot_central = ka*cp\ncp = central/v"),
      "syntax errors"
    ))
    expect_match(paste(.out, collapse = "\n"), "depends on the compartment", fixed = TRUE)
    # the dependence is followed through a chain of extras
    .out <- capture.output(expect_error(
      rxode2(
        "matExp()\ncmt(depot)\ncmt(central)\ncmt(a)\ncmt(b)\nk_depot_central = ka*a\na = b\nb = central/v"
      ),
      "syntax errors"
    ))
    expect_match(paste(.out, collapse = "\n"), "depends on the compartment", fixed = TRUE)
    # and an indLin() forcing that reads an extra before its state-dependent
    # assignment iterates
    m <- rxode2(
      "matExp()\ncmt(depot)\ncmt(central)\ncmt(cp)\nk_depot_central = ka\nindLin(central) <- -vmax*cp/(km+cp)\ncp = central/v"
    )
    expect_true("central" %in% names(rxModelVars(m)$indLin$wIndLin))
    # an extra assigned in if/else or to a literal, with no state read, is
    # state free too, before or after the rate constant reads it
    for (.s in c(
      "if (wt > 70) {\n  scale = 2*v\n} else {\n  scale = v\n}\ncmt(scale)\nk_depot_central = ka*scale",
      "cmt(scale)\nk_depot_central = ka*scale\nif (wt > 70) {\n  scale = 2*v\n} else {\n  scale = v\n}",
      "scale = 2\ncmt(scale)\nk_depot_central = ka*scale",
      "cmt(scale)\nk_depot_central = ka*scale\nscale = 2*v"
    )) {
      m <- rxode2(paste0("matExp()\ncmt(depot)\ncmt(central)\n", .s))
      expect_identical(rxModelVars(m)$stateExtra, "scale")
    }
  })

  test_that("matExp(): two cmt() of assigned variables are both extras", {
    m <- rxode2(
      "matExp()\ncmt(depot)\ncmt(cp)\ncmt(central)\ncmt(ce)\nk_depot_central = ka\nk_central_output = cl/v\ncp = central/v\nce = 2*cp"
    )
    expect_setequal(rxModelVars(m)$state, c("depot", "central", "output"))
    expect_identical(rxModelVars(m)$stateExtra, c("cp", "ce"))
    p <- c(ka = 0.5, cl = 10, v = 50)
    s <- as.data.frame(rxSolve(m, p, et(amt = 100, cmt = "depot") |> et(c(0, 1, 4)), method = "indLin"))
    expect_equal(s$cp, s$central / 50, tolerance = 1e-12)
    expect_equal(s$ce, 2 * s$cp, tolerance = 1e-12)
    expect_equal(s$depot, 100 * exp(-0.5 * c(0, 1, 4)), tolerance = 1e-8)
  })

  test_that("matExp(): a rate constant cannot name a reserved variable", {
    .out <- capture.output(expect_error(
      rxode2("matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\nk_depot_time = ka"),
      "syntax errors"
    ))
    expect_match(
      paste(.out, collapse = "\n"),
      "'time' is a reserved variable and cannot be a compartment",
      fixed = TRUE
    )
    .msg <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      paste(.out, collapse = "\n")
    }
    .head <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    # as the source compartment, through cmt() or indLin(), and in an ODE model
    for (.code in c(
      paste0(.head, "k_time_central = ka"),
      paste0(.head, "cmt(time)"),
      paste0(.head, "indLin(time) <- 1.5"),
      "d/dt(depot) = -ka*depot\ncmt(time)",
      "d/dt(depot) = -ka*depot\ncmt(t)",
      "d/dt(time) = -ka*time",
      "d/dt(depot) = -ka*depot\ntime(0) = d0",
      paste0(.head, "time(0) = d0")
    )) {
      expect_match(.msg(.code), "is a reserved variable and cannot be a compartment", fixed = TRUE)
    }
    # names new_or_ith() forbids have no symbol slot either
    for (.v in c("id", "evid", "EVID")) {
      expect_error(
        suppressMessages(capture.output(rxode2(paste0(
          "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\nk_depot_",
          .v,
          " = ka"
        )))),
        "syntax errors"
      )
    }
  })
})
