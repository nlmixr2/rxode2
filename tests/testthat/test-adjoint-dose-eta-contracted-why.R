rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The second-order (contracted) dose jumps of .rxAdjointDoseTangents() that are not formed say why (#2219); the
  # formed ones are checked in test-adjoint-dose-eta-contracted.R.
  .tan <- .ctTan
  .sg <- .ctSg
  .wn <- .ctWn
  .oral <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl); v <- exp(tv)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent
  "

  test_that("the uncovered second-order cases say why", {
    .w <- .wn(c("eta.F", "eta.lag"))
    .why <- function(base, dirs = c("eta.F", "eta.lag"), kind = "bolus", covs = character(0)) {
      .rxAdjointDoseTangents(base, dirs, .tan, kind, contracted = .sg, weight = .w, covs = covs)$why
    }
    # no eta in f() or alag(): nothing to add
    expect_null(.why(paste0(.oral, "\nf(depot) <- expit(tF)")))
    expect_identical(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nf(depot) <- expit(tF)"),
        "eta.F",
        .tan,
        contracted = .sg,
        weight = .w
      )$lines,
      character(0)
    )
    # an infusion
    .inf <- "
      d/dt(cent) <- -exp(tcl - tv) * cent
      f(cent) <- exp(tF + eta.F)
    "
    expect_match(.why(.inf, "eta.F", "infusion"), "infusion \\(second order\\)")
    # the first-order jump of the same infusion is still formed
    expect_null(.rxAdjointDoseTangents(.inf, "eta.F", .tan, "infusion")$why)
    # an eta in the lag of a bolus whose Jacobian column times the Jacobian reads a state
    .mm <- "
      d/dt(depot) <- -exp(tka) * depot
      d/dt(cent) <- exp(tka) * depot - exp(tvm) * cent / (exp(tkm) + cent)
      alag(depot) <- exp(tlag + eta.lag)
    "
    expect_match(.why(.mm, "eta.lag"), "moves with the states \\(second order\\)")
    # the same as a lagged infusion into the Michaelis-Menten compartment
    .mmInf <- "
      d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)
      alag(cent) <- exp(tlag + eta.lag)
    "
    expect_match(.why(.mmInf, "eta.lag", "infusion"), "moves with the states \\(second order\\)")
    expect_match(
      .why(paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag + 0.01 * t)"), "eta.lag", "infusion"),
      "reads the time"
    )
    expect_match(
      .why(sub("ka * depot", "ka * WT * depot", .mmInf, fixed = TRUE), "eta.lag", "infusion", "WT"),
      "states|covariate"
    )
    expect_match(
      .why(
        paste0(sub("ka * depot", "ka * WT * depot", .oral, fixed = TRUE), "\nalag(depot) <- exp(tlag + eta.lag)"),
        "eta.lag",
        "infusion",
        "WT"
      ),
      "covariate"
    )
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)"),
        "eta.lag",
        .tan,
        "infusion",
        contracted = function(j) paste0("rx_s2_", j),
        weight = .w
      )$why,
      "rx_sg_"
    )
    # without a contracted state the first-order jump is formed
    expect_null(.rxAdjointDoseTangents(.mm, "eta.lag", .tan)$why)
    # a bioavailability that reads the time under an eta in the lag
    .tm <- paste0(.oral, "\nf(depot) <- expit(tF + 0.01 * t)\nalag(depot) <- exp(tlag + eta.lag)")
    expect_match(.why(.tm, "eta.lag"), "reads the time")
    # a lag that reads the time (read at the dose record, the copy at arrival)
    expect_match(.why(paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag + 0.01 * t)"), "eta.lag"), "reads the time")
    # a lag that reads newind (the dose record's, the copy reads the arrival's)
    expect_match(.why(paste0(.oral, "\nalag(depot) <- newind * exp(tlag + eta.lag)"), "eta.lag"), "reads the time")
    # a covariate in the Jacobian column under an eta in the lag; without the lag eta it is taken
    .cv <- sub("ka * depot", "ka * WT * depot", .oral, fixed = TRUE)
    .cv <- paste0(.cv, "\nalag(depot) <- exp(tlag + eta.lag)\nf(depot) <- expit(tF + eta.F)")
    expect_match(.why(.cv, covs = "WT"), "covariate")
    expect_null(.why(.cv, "eta.F", covs = "WT"))
    # a weight named like a symengine constant stays a parameter
    .ew <- .rxAdjointDoseTangents(
      paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"),
      "eta.F",
      .tan,
      contracted = .sg,
      weight = function(k, l) "e"
    )$lines
    expect_match(grep("^f\\(rx_sg_", .ew, value = TRUE), "\\*e$|\\be\\*")
    # a contracted state the caller does not have
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"),
        "eta.F",
        .tan,
        contracted = function(j) NA_character_,
        weight = .w
      )$why,
      "contracted state"
    )
  })

  test_that("an eta in a modeled rate or duration with a nonlinear Jacobian, or reading a covariate, says why (second order)", {
    .w2 <- .wn("eta.r")
    .why <- function(base, covs = character(0)) {
      .rxAdjointDoseTangents(base, "eta.r", .tan, "infusion", contracted = .sg, weight = .w2, covs = covs)$why
    }
    .lin <- "d/dt(cent) <- -exp(tcl - tv) * cent"
    expect_null(.why(paste0(.lin, "\nrate(cent) <- exp(tr + eta.r)")))
    expect_match(
      .why(paste0("d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)\nrate(cent) <- exp(tr + eta.r)")),
      "modeled rate.*Jacobian moves with the states"
    )
    expect_match(.why(paste0(.lin, "\nrate(cent) <- exp(tr + eta.r) * WT / 70"), "WT"), "modeled rate.*covariate")
    # both declared: the record picks which one runs, the copies are written for one
    expect_match(
      .why(paste0(.lin, "\nrate(cent) <- exp(tr + eta.r)\ndur(cent) <- exp(td)")),
      "both rate\\(\\) and dur\\(\\)"
    )
    expect_null(.why(paste0(.lin, "\ndur(cent) <- exp(tr + eta.r)")))
    .mm <- "d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)\ndur(cent) <- exp(tr + eta.r)"
    expect_match(.why(.mm), "Jacobian moves with the states")
    # the stop's copy reads D and F at the stop: neither may read the time or a covariate
    .wt <- paste0(.lin, "\ndur(cent) <- exp(tr + eta.r) * WT / 70")
    expect_match(.why(.wt, "WT"), "covariate")
    expect_match(
      .why(paste0(.lin, "\nf(cent) <- expit(tF) * WT / 70\ndur(cent) <- exp(tr + eta.r)"), "WT"),
      "covariate"
    )
    # (a covariate not named time-varying is read like a constant)
    expect_null(.why(.wt))
    expect_match(.why(paste0(.lin, "\ndur(cent) <- exp(tr + eta.r + 0.01 * t)")), "time")
    # a duration or F reading a state: declined at first order already
    .st <- paste0(.lin, "\ndur(cent) <- exp(tr + eta.r) * (1 + 0.01 * cent)")
    expect_match(.why(.st), "reads a state")
    expect_match(.rxAdjointDoseTangents(.st, "eta.r", .tan, "infusion")$why, "reads a state")
    .stF <- paste0(.lin, "\nf(cent) <- 1 / (1 + 0.01 * cent)\ndur(cent) <- exp(tr + eta.r)")
    expect_match(.why(.stF), "reads a state")
    # the first-order jump of both is still formed
    expect_null(.rxAdjointDoseTangents(paste0(.lin, "\nrate(cent) <- exp(tr + eta.r)"), "eta.r", .tan, "infusion")$why)
  })
})
