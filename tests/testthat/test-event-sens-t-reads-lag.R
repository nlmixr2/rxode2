rxTest({
  # Forward event sensitivities of a lagged dose whose f() reads t or a covariate:
  # alag() reads the dose record's time, and with doseAtRecord = TRUE f() is read at
  # the dose record at every order.
  .p <- .esTrP
  .ev <- .esTrEv
  .err <- .esTrErr

  test_that("a bolus whose f() and alag() both read t: alag() reads the dose record's time", {
    .m <- "\nf(depot) = exp(tf + b*t/10)\nalag(depot) = exp(tl + tw*t/10)"
    .cs <- c("tf", "b", "tl", "tw")
    .e1 <- .ev(dt = c(0, 6))
    .e2 <- .ev(dt = 0, obs = c(1.37, 2.61, 4.13, 5.77, 7.31, 9.43, 11.9, 13.3, 15.1, 18.7), addl = 3, ii = 3.3)
    for (.ci in c("locf", "nocb")) {
      expect_lt(.err(.m, .p, .cs, .e1, .ci), 1e-7)
      expect_lt(.err(.m, .p, .cs, .e2, .ci), 1e-7)
    }
    expect_lt(.err("\nf(depot) = exp(tf)\nalag(depot) = exp(tl + tw*t/10)", .p, c("tf", "tl", "tw"), .e1), 1e-7)
    expect_lt(.err(.m, .p, .cs, .e1, "locf", 2), 1e-6)
    expect_lt(.err(.m, .p, .cs, .e1, "locf", 3), 1e-4)
  })

  # doseAtRecord = TRUE reads f() at the dose's own record: the lag adds no f'(t) term
  # to the sensitivities of a data-duration infusion (ordinary doses, ss = 0).
  .evDur <- function(addl = 0, ii = 0) {
    .e <- .ev(dt = 0, obs = c(1, 2.5, 4, 5, 7, 8.5, 11, 12.5, 14, 17.5, 22))
    .e$dur <- ifelse(.e$evid == 1, 3, 0)
    .e$addl <- ifelse(.e$evid == 1, addl, 0)
    .e$ii <- ifelse(.e$evid == 1, ii, 0)
    .e
  }
  .fAt <- c(t = "exp(tf + b*t/10)", cov = "exp(tf + b*WT/100)")
  test_that("doseAtRecord: a data-duration infusion with a lag and an f() reading t or a covariate", {
    for (.f in .fAt) {
      .x <- paste0("\nf(depot) = ", .f, "\nalag(depot) = exp(tl)")
      for (.e in list(.evDur(), .evDur(2, 7))) {
        expect_lt(.err(.x, .p, c("tf", "b", "tl", "lka"), .e, "linear", doseAtRecord = TRUE), 1e-7, label = .f)
      }
    }
  })
  test_that("doseAtRecord: second and third order of that infusion read f() at the record", {
    for (.f in .fAt) {
      .x <- paste0("\nf(depot) = ", .f, "\nalag(depot) = exp(tl)")
      for (.e in list(.evDur(), .evDur(2, 7))) {
        expect_lt(.err(.x, .p, c("tf", "b", "tl"), .e, "linear", 2, doseAtRecord = TRUE), 1e-6, label = .f)
      }
      expect_lt(.err(.x, .p, c("tf", "tl"), .evDur(), "linear", 3, doseAtRecord = TRUE), 1e-4, label = .f)
    }
  })
  # the ODE reads a covariate: at the stop of a modeled dur() infusion a nocb
  # covariate has the value of the interval that follows it (second and third order)
  .baseWt <- "d/dt(depot) = -exp(lka + 0.01*(WT-70))*depot
d/dt(central) = exp(lka + 0.01*(WT-70))*depot - exp(lcl-lv)*central"
  test_that("a modeled dur() stop with an ODE covariate: nocb and locf, every order", {
    for (.ci in c("nocb", "locf")) {
      for (.o in 1:3) {
        expect_lt(
          .err(
            "\nf(depot) = exp(tf)\ndur(depot) = exp(td + b*t/10)",
            .p,
            c("tf", "b", "td"),
            .ev(rate = -2),
            .ci,
            .o,
            durAtDoseTime = TRUE,
            base = .baseWt
          ),
          1e-6,
          label = paste(.ci, "order", .o)
        )
      }
    }
  })
  # the same at the stop of a modeled rate() infusion (#2298)
  test_that("a modeled rate() stop with an ODE covariate: nocb and locf, every order", {
    for (.ci in c("nocb", "locf")) {
      for (.o in 1:3) {
        expect_lt(
          .err(
            "\nf(depot) = exp(tf)\nrate(depot) = exp(td + b*t/10)",
            c(.p[names(.p) != "td"], td = log(150)),
            c("tf", "b", "td"),
            .ev(rate = -1),
            .ci,
            .o,
            rateAtDoseTime = TRUE,
            base = .baseWt
          ),
          1e-6,
          label = paste(.ci, "order", .o)
        )
      }
    }
  })
})
