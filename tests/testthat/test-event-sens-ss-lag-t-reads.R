rxTest({
  # ssAtDoseTime = FALSE: the lag moves the whole steady-state dose, whose cycles run on the time since the dose.  The
  # lag sensitivity is right when the equations read t, or are forced by it (rxode2#3136).
  .forms <- list(
    decay = "d/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central",
    nonlinear = "d/dt(central) <- -exp(tcl)*central*10/(10+central) - 0.2*(1+sin(t))*central",
    forced = "d/dt(central) <- -exp(tcl)*central + sin(t)",
    fauto = "f(central) <- exp(tf)\nd/dt(central) <- -exp(tcl)*central",
    two = paste0(
      "d/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central - 0.4*central + 0.2*peri\n",
      "d/dt(peri) <- 0.4*central - 0.2*peri"
    ),
    cov = "d/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central*wt/70",
    f = "f(central) <- exp(tf)\nd/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central"
  )
  .p <- c(tcl = -1, tlag = -0.7, tf = -0.2)
  # largest difference of the sensitivities from central differences; no observation sits on a dose, start or stop
  .err <- function(form, ss, rate, lag = "exp(tlag)", order = 1, dur = 0) {
    .mod <- paste0(.forms[[form]], "\nalag(central) <- ", lag)
    .q <- if (form %in% c("f", "fauto")) .p else .p[1:2]
    .m0 <- rxode2(.mod)
    .m <- if (order == 1) {
      rxode2(.mod, calcSens = names(.q))
    } else {
      rxode2(.mod, calcSens = names(.q), calcSens2 = names(.q))
    }
    .e <- data.frame(
      time = c(0, 3, 4, 6, 8, 12),
      evid = c(1, 1, 0, 0, 0, 0),
      amt = c(30, 40, 0, 0, 0, 0),
      ii = c(0, 5, 0, 0, 0, 0),
      ss = c(0, ss, 0, 0, 0, 0),
      rate = c(0, rate, 0, 0, 0, 0),
      cmt = "central"
    )
    if (dur > 0) {
      .e$dur <- c(0, dur, 0, 0, 0, 0)
    }
    if (form == "cov") {
      .e$wt <- c(60, 70, 80, 90, 100, 110)
    }
    .solve <- function(mod, q) {
      rxSolve(
        mod,
        q,
        .e,
        method = "dop853",
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 10000,
        ssAtDoseTime = FALSE
      )
    }
    .s <- .solve(.m, .q)
    if (order == 2) {
      # against central differences of the first-order columns
      return(max(vapply(
        names(.q),
        function(r) {
          .h <- (names(.q) == r) * 1e-4
          .up <- .solve(.m, .q + .h)
          .dn <- .solve(.m, .q - .h)
          max(vapply(
            names(.q),
            function(n) {
              .n1 <- paste0("rx__sens_central_BY_", n, "__")
              .n2 <- paste0("rx__sens_central_BY_", n, "_BY_", r, "__")
              if (is.null(.s[[.n2]])) {
                .n2 <- paste0("rx__sens_central_BY_", r, "_BY_", n, "__")
              }
              max(abs(.s[[.n2]] - (.up[[.n1]] - .dn[[.n1]]) / 2e-4))
            },
            numeric(1)
          ))
        },
        numeric(1)
      )))
    }
    max(vapply(
      names(.q),
      function(n) {
        .h <- (names(.q) == n) * 1e-4
        .fd <- (.solve(.m0, .q + .h)$central - .solve(.m0, .q - .h)$central) / 2e-4
        max(abs(.s[[paste0("rx__sens_central_BY_", n, "__")]] - .fd))
      },
      numeric(1)
    ))
  }

  test_that("lag sensitivity of a moved steady-state infusion when the equations read t", {
    for (.ss in 1:3) {
      # shorter and longer than ii
      expect_lt(.err("decay", .ss, 20), 1e-5)
      expect_lt(.err("decay", .ss, 5), 1e-5)
    }
    expect_lt(.err("f", 1, 20), 1e-5)
    # a lag over ii
    expect_lt(.err("decay", 1, 20, "exp(tlag)*12"), 1e-4)
  })

  test_that("lag sensitivity of a moved steady-state bolus when the equations read t", {
    for (.ss in 1:2) {
      expect_lt(.err("nonlinear", .ss, 0), 1e-5)
      expect_lt(.err("forced", .ss, 0), 1e-5)
    }
  })

  test_that("second-order lag sensitivities of a moved steady-state dose when the equations read t", {
    for (.ss in 1:2) {
      expect_lt(.err("decay", .ss, 20, order = 2), 1e-4)
      expect_lt(.err("decay", .ss, 5, order = 2), 1e-4)
      expect_lt(.err("nonlinear", .ss, 0, order = 2), 1e-4)
    }
    expect_lt(.err("forced", 1, 0, order = 2), 1e-4)
    expect_lt(.err("forced", 2, 0, order = 2), 1e-4)
    expect_lt(.err("forced", 3, 0, order = 2), 1e-4)
  })

  test_that("second-order terms of overlapping steady-state infusions whose f() moves them", {
    for (.ss in 1:2) {
      expect_lt(.err("fauto", .ss, 0, order = 2, dur = 8), 1e-4)
    }
  })

  test_that("a moved steady-state dose with two states or a time-varying covariate", {
    for (.order in 1:2) {
      .tol <- c(1e-5, 1e-4)[.order]
      for (.ss in 1:2) {
        expect_lt(.err("two", .ss, 20, order = .order), .tol)
        expect_lt(.err("cov", .ss, 20, order = .order), .tol)
      }
      # a data duration, and a lag over ii
      expect_lt(.err("decay", 1, 0, order = .order, dur = 2), .tol)
      expect_lt(.err("decay", 1, 20, "exp(tlag)*12", order = .order), .tol * 10)
    }
  })
})
