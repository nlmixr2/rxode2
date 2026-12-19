rxTest({
  # The dose copies of .rxAdjointDoseTangents() cannot carry the jump of these models: it says why (#2219).
  .tan <- function(j, k) paste0("rx_as_", j, "_", k)
  .oral <- "
    ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); q <- exp(tq)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent - q / v * cent + q / 3 * peri
    d/dt(peri) <- q / v * cent - q / 3 * peri
  "
  .inf <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    f(cent) <- exp(tF + eta.F)
  "
  test_that("models whose dose copies miss a term are declined", {
    # an eta in the lag of an infusion with a modeled F that has no eta: the F scales the rate (a data duration)
    # or the window (a data rate), which the copies' boluses of the record's rate miss
    expect_match(
      .rxAdjointDoseTangents(
        paste0(sub("exp(tF + eta.F)", "exp(tF)", .inf, fixed = TRUE), "\nalag(cent) <- exp(tlag + eta.lag)"),
        "eta.lag",
        .tan,
        "infusion"
      )$why,
      "lag of an infusion"
    )
    # an eta in the lag of a model whose right-hand side reads the time since a dose
    .tadM <- sub("q / 3 * peri\n", "q / 3 * peri + 0.5 * tad0()\n", .oral, fixed = TRUE)
    for (.k in c("bolus", "infusion")) {
      expect_match(
        .rxAdjointDoseTangents(paste0(.tadM, "\nalag(depot) <- exp(tlag + eta.lag)"), "eta.lag", .tan, .k)$why,
        "time since a dose"
      )
    }
    # dosenum() in a right-hand side and tfirst0() in a bioavailability
    .dn <- sub("q / 3 * peri\n", "q / 3 * peri + 0.1 * dosenum()\n", .oral, fixed = TRUE)
    expect_match(
      .rxAdjointDoseTangents(paste0(.dn, "\nalag(depot) <- exp(tlag + eta.lag)"), "eta.lag", .tan)$why,
      "dosenum"
    )
    # dosenum() counts the split copies: also without a lag
    expect_match(.rxAdjointDoseTangents(paste0(.dn, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", .tan)$why, "dosenum")
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)\nf(depot) <- 1 + 0.01 * tfirst0()"),
        "eta.lag",
        .tan
      )$why,
      "time since a dose"
    )
    # an infusion in a model that pushes doses with evid_()
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.inf, "\nif (t > 100) evid_(t + 1, 1, 10, 1, 0, 0, 0, 0)"),
        "eta.F",
        .tan,
        "infusion"
      )$why,
      "pushes doses"
    )
    expect_match(
      .rxAdjointDoseTangents(paste0(.inf, "\nif (t > 100) evid_(t + 1, 1, 10, 1, 0, 0, 0, 0)"), "eta.F", .tan)$why,
      "pushes doses"
    )
    # a dose count read only by an output
    expect_match(.rxAdjointDoseTangents(paste0(.inf, "\npred <- cent * dosenum()"), "eta.F", .tan)$why, "dosenum")
    # the reserved variable tlast, without parentheses
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)\nf(depot) <- 1 + 0.01 * tlast"),
        "eta.lag",
        .tan
      )$why,
      "time since a dose"
    )
    # a parameter whose name contains tad is no dose history
    .kt <- sub("ka * depot", "ktad * depot", .oral, fixed = TRUE)
    expect_null(.rxAdjointDoseTangents(paste0(.kt, "\nalag(depot) <- exp(tlag + eta.lag)"), "eta.lag", .tan)$why)
    expect_null(.rxAdjointDoseTangents(paste0(.tadM, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", .tan)$why)
  })
})
