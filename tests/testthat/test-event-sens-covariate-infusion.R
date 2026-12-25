rxTest({
  # f() of a lagged infusion with an addl repeat: a data duration reads it at
  # the arrival (the dose record with doseAtRecord), a data rate and a modeled
  # rate()/dur() at the dose record's time; addlKeepsCov keeps the record's
  # covariates for the repeat as for a bolus
  .kinds <- list(
    ddur = list(model = "base", dose = list(dur = 2)),
    drate = list(model = "base", dose = list(rate = 160)),
    mdur = list(model = "mdur", dose = list(rate = -2)),
    mrate = list(model = "mrate", dose = list(rate = -1))
  )
  .obs <- c(1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14)

  for (.k in names(.kinds)) {
    test_that(paste("a lagged addl infusion:", .k), {
      .ev <- do.call(.esCovEv, c(list(.obs, ii = 4, addl = 1), .kinds[[.k]]$dose))
      for (.akc in c(FALSE, TRUE)) {
        for (.ci in .esCovInterp) {
          for (.dar in c(FALSE, TRUE)) {
            # doseAtRecord refuses the higher orders of a lagged data duration: first order
            .e <- .esCovFirst(
              if (.dar && .k == "ddur") "base1" else .kinds[[.k]]$model,
              .ev,
              .obs,
              addlKeepsCov = .akc,
              covsInterpolation = .ci,
              doseAtRecord = .dar
            )
            expect_lt(max(.e), 1e-6, label = paste(.k, "addlKeepsCov", .akc, .ci, "doseAtRecord", .dar))
          }
        }
      }
    })
  }

  test_that("addlKeepsCov: an infusion and its addl repeat read the dose record's covariates", {
    # f*amt of each dose, read off depot with absorption switched off
    .p <- .esCovP
    .p["lka"] <- -40
    for (.k in c("bolus", "drate", "mdur")) {
      .ev <- .esCovEv(
        c(1, 2, 4.5, 9.5, 12.5, 30),
        ii = 10,
        addl = 1,
        rate = switch(.k, bolus = 0, drate = 160, mdur = -2)
      )
      .s <- as.data.frame(rxSolve(
        .esCovModel(if (.k == "mdur") "mdur" else "base"),
        .p,
        .ev,
        addlKeepsCov = TRUE,
        atol = 1e-12,
        rtol = 1e-12
      ))
      .a1 <- .s$depot[.s$time == 12.5]
      .a2 <- .s$depot[.s$time == 30] - .a1
      expect_equal(c(.a1, .a2), rep(320 * exp(0.1 + 70 / 100), 2), tolerance = 1e-8, label = .k)
    }
  })
})
