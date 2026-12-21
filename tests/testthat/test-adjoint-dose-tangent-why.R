rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # the dose-tangent lines .rxAdjointDoseTangents() writes, and the models it declines (with the reason)
  test_that("no eta in f() or alag() adds nothing; the uncovered cases say why", {
    expect_identical(
      .rxAdjointDoseTangents(paste0(.adjDoseOral, "\nf(depot) <- expit(tF)"), "eta.F", .adjDoseTan)$lines,
      character(0)
    )
    expect_null(.rxAdjointDoseTangents(paste0(.adjDoseOral, "\nf(depot) <- expit(tF)"), "eta.F", .adjDoseTan)$why)
    # a lag with an infusion together with a modeled F is still declined
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.adjDoseInfF, "\nalag(cent) <- exp(tlag + eta.lag)"),
        c("eta.lag", "eta.F"),
        .adjDoseTan,
        "infusion"
      )$why,
      "lag of an infusion"
    )
    # an eta in the bioavailability of a lagged infusion: its copy would be taken for a lag tangent
    for (.x in c("", "\nrate(cent) <- exp(trate)")) {
      expect_match(
        .rxAdjointDoseTangents(
          paste0(.adjDoseInfF, "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjDoseTan,
          "infusion"
        )$why,
        "lagged infusion"
      )
    }
    # an eta in the rate or duration of a lagged infusion (alone or with one in f())
    for (.x in c("\nrate(cent) <- exp(trate + eta.F)", "\ndur(cent) <- exp(tdur + eta.F)")) {
      expect_match(
        .rxAdjointDoseTangents(
          paste0(.adjDoseInfF, "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjDoseTan,
          "infusion"
        )$why,
        "rate or duration of a lagged infusion"
      )
      expect_match(
        .rxAdjointDoseTangents(
          paste0(sub("exp(tF + eta.F)", "exp(tF)", .adjDoseInfF, fixed = TRUE), "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjDoseTan,
          "infusion"
        )$why,
        "rate or duration of a lagged infusion"
      )
    }
    # a bolus with the same lines is covered
    expect_null(
      .rxAdjointDoseTangents(paste0(.adjDoseInfF, "\nalag(cent) <- exp(tlag)"), "eta.F", .adjDoseTan, "bolus")$why
    )
    # etas in the bioavailability of two compartments
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)\nf(cent) <- expit(tF + eta.lag)"),
        c("eta.F", "eta.lag"),
        .adjDoseTan
      )$why,
      "more than one compartment"
    )
    # a lag into a compartment whose column of the Jacobian moves with the states
    expect_match(
      .rxAdjointDoseTangents(
        "d/dt(depot) <- -vm * depot / (km + depot)\nd/dt(cent) <- vm * depot / (km + depot) - k * cent\nalag(depot) <- exp(tlag + eta.lag)",
        "eta.lag",
        .adjDoseTan
      )$why,
      "Jacobian column"
    )
    # a tangent state the model does not have
    expect_match(
      .rxAdjointDoseTangents(paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", function(j, k) {
        NA_character_
      })$why,
      "not in the model"
    )
    # a dose-splitting directive of the model's own
    expect_match(
      .rxAdjointDoseTangents(
        paste0("splitBolus(depot, depot, cent)\n", .adjDoseOral, "\nf(depot) <- expit(tF + eta.F)"),
        "eta.F",
        .adjDoseTan
      )$why,
      "dose-splitting"
    )
  })
})
