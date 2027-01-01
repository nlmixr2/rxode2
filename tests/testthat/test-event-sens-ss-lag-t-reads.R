rxTest({
  # ssAtDoseTime = FALSE: the lag moves the whole steady-state dose, whose cycles run on the time since the dose.  The
  # lag sensitivity is right when the equations read t, or are forced by it (rxode2#3136).
  .forms <- list(
    decay = "d/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central",
    nonlinear = "d/dt(central) <- -exp(tcl)*central*10/(10+central) - 0.2*(1+sin(t))*central",
    forced = "d/dt(central) <- -exp(tcl)*central + sin(t)",
    f = "f(central) <- exp(tf)\nd/dt(central) <- -exp(tcl)*(1+0.3*sin(t))*central"
  )
  .p <- c(tcl = -1, tlag = -0.7, tf = -0.2)
  # largest difference of the sensitivities from central differences; no observation sits on a dose, start or stop
  .err <- function(form, ss, rate, lag = "exp(tlag)") {
    .mod <- paste0(.forms[[form]], "\nalag(central) <- ", lag)
    .q <- if (form == "f") .p else .p[1:2]
    .m0 <- rxode2(.mod)
    .m <- rxode2(.mod, calcSens = names(.q))
    .e <- data.frame(
      time = c(0, 3, 4, 6, 8, 12),
      evid = c(1, 1, 0, 0, 0, 0),
      amt = c(30, 40, 0, 0, 0, 0),
      ii = c(0, 5, 0, 0, 0, 0),
      ss = c(0, ss, 0, 0, 0, 0),
      rate = c(0, rate, 0, 0, 0, 0),
      cmt = "central"
    )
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
})
