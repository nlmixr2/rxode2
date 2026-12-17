rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  .tobs <- c(0.25, 0.5, 1, 2, 4, 8, 12)

  test_that("an eta in the bioavailability of a bolus", {
    .base <- paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)")
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.tobs)
    .adjEtaCheck(.base, "eta.F", .ev, .adjEtaPOral, c("tka", "tcl", "tF", "eta.F"), .tobs, multi = TRUE)
  })

  test_that("an eta in the lag of a bolus, repeated doses", {
    .base <- paste0(.adjEtaOral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .ev <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(.tobs)
    .adjEtaCheck(.base, "eta.lag", .ev, .adjEtaPOral, c("tka", "tcl", "tlag", "eta.lag"), .tobs, multi = TRUE)
  })

  test_that("etas in both, with a dose exactly at an observation", {
    .base <- paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(.tobs, 6)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 40, time = 6, cmt = "depot") |> et(.t)
    .adjEtaCheck(
      .base,
      c("eta.F", "eta.lag"),
      .ev,
      .adjEtaPOral,
      c("tka", "tF", "tlag", "eta.F", "eta.lag"),
      .t,
      multi = TRUE
    )
  })

  test_that("etas in both with a saturable elimination of the central compartment", {
    .base <- "
      d/dt(depot) <- -exp(tka) * depot
      d/dt(cent) <- exp(tka) * depot - exp(tvm) * cent / (exp(tkm) + cent)
      f(depot) <- expit(tF + eta.F)
      alag(depot) <- exp(tlag + eta.lag)
    "
    .p <- c(tka = 0.1, tvm = 2, tkm = 3, tF = 0.3, tlag = -1, eta.F = 0.2, eta.lag = 0.1)
    .t <- c(0.25, 0.5, 1, 2, 4, 8, 12)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.t)
    .adjEtaCheck(.base, c("eta.F", "eta.lag"), .ev, .p, c("tka", "tvm", "tF", "tlag", "eta.F", "eta.lag"), .t)
  })

  test_that("a lag with a theta on a bolus into a Michaelis-Menten compartment, with an eta in f()", {
    # the lag term of the bolus is w'(f(x-) - f(x+)) dlag, f the right-hand side of the whole z model
    # (x and the tangent dx/deta together are nonlinear); the old -F amt dlag (J(x+)'w)[c] is wrong here
    .base <- "
      d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)
      f(cent) <- expit(tF + eta.F)
      alag(cent) <- exp(tlag)
    "
    .p <- c(tvm = 1.5, tkm = 2, tF = 0.3, tlag = -0.5, eta.F = 0.2)
    .t <- c(0.25, 0.5, 1, 2, 4, 8, 12)
    .ev <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 4, cmt = "cent") |> et(.t)
    .adjEtaCheck(.base, "eta.F", .ev, .p, c("tvm", "tkm", "tF", "tlag", "eta.F"), .t)
    # the one-step adjoint: the primary and the tangent state's doses land in one step
    .adjEtaCheck(
      .base,
      "eta.F",
      .ev,
      .p,
      c("tvm", "tkm", "tF", "tlag", "eta.F"),
      .t,
      fwdTan = FALSE,
      method = "dop853s"
    )
  })

  test_that("the split expansion is applied once: a table translated again keeps its dose records", {
    .z <- .adjEtaZText(paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F")
    .m <- rxode2(.z$txt)
    .tr <- function(x) {
      as.data.frame(rxode2::etTrans(x, .m, addCmt = TRUE, dropUnits = TRUE, allTimeVar = TRUE, keepDosingOnly = FALSE))
    }
    .t1 <- .tr(as.data.frame(et(amt = 100, cmt = "depot") |> et(amt = 50, time = 4, cmt = "depot") |> et(c(1, 2, 6))))
    .t2 <- .tr(.t1)
    .d1 <- .t1[.t1$EVID >= 100, c("TIME", "EVID", "AMT", "CMT")]
    .d2 <- .t2[.t2$EVID >= 100, c("TIME", "EVID", "AMT", "CMT")]
    expect_gt(nrow(.d1), 2L)
    expect_equal(.d2, .d1, ignore_attr = TRUE)
  })

  test_that("an eta in the bioavailability or lag of a steady-state bolus: the tangent's copies are dosed in the same ss cycle", {
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    .b <- paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)")
    .adjEtaCheck(
      .b,
      "eta.F",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .adjEtaPOral,
      c("tka", "tcl", "tF", "eta.F"),
      .t,
      multi = TRUE
    )
    .l <- paste0(.adjEtaOral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .adjEtaCheck(
      .l,
      "eta.lag",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .adjEtaPOral,
      c("tka", "tlag", "eta.lag"),
      .t,
      multi = TRUE
    )
    .fl <- paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .adjEtaCheck(
      .fl,
      c("eta.F", "eta.lag"),
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .adjEtaPOral,
      c("tka", "tF", "tlag", "eta.F", "eta.lag"),
      .t
    )
    # ss = 2 and a lag over ii
    .t2 <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .ev2 <- et(amt = 50, cmt = "depot") |> et(time = 6, amt = 100, cmt = "depot", ii = 24, ss = 2) |> et(.t2)
    .adjEtaCheck(.b, "eta.F", .ev2, .adjEtaPOral, c("tka", "tcl", "tF", "eta.F"), .t2, ftol = 1e-6)
    # (rxode2's own forward event sensitivity of an ss = 2 dose into a lagged compartment is wrong: no forward comparison there)
    .adjEtaCheck(
      .fl,
      c("eta.F", "eta.lag"),
      .ev2,
      .adjEtaPOral,
      c("tka", "tF", "tlag", "eta.F", "eta.lag"),
      .t2,
      fwdTan = FALSE
    )
  })

  test_that("no eta in f() or alag() adds nothing; the uncovered cases say why", {
    expect_identical(
      .rxAdjointDoseTangents(paste0(.adjEtaOral, "\nf(depot) <- expit(tF)"), "eta.F", .adjEtaTan)$lines,
      character(0)
    )
    expect_null(.rxAdjointDoseTangents(paste0(.adjEtaOral, "\nf(depot) <- expit(tF)"), "eta.F", .adjEtaTan)$why)
    # a lag with an infusion together with a modeled F is still declined
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.adjEtaInf, "\nalag(cent) <- exp(tlag + eta.lag)"),
        c("eta.lag", "eta.F"),
        .adjEtaTan,
        "infusion"
      )$why,
      "lag of an infusion"
    )
    # an eta in the bioavailability of a lagged infusion: its copy would be taken for a lag tangent
    for (.x in c("", "\nrate(cent) <- exp(trate)")) {
      expect_match(
        .rxAdjointDoseTangents(
          paste0(.adjEtaInf, "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjEtaTan,
          "infusion"
        )$why,
        "lagged infusion"
      )
    }
    # an eta in the rate or duration of a lagged infusion (alone or with one in f())
    for (.x in c("\nrate(cent) <- exp(trate + eta.F)", "\ndur(cent) <- exp(tdur + eta.F)")) {
      expect_match(
        .rxAdjointDoseTangents(
          paste0(.adjEtaInf, "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjEtaTan,
          "infusion"
        )$why,
        "rate or duration of a lagged infusion"
      )
      expect_match(
        .rxAdjointDoseTangents(
          paste0(sub("exp(tF + eta.F)", "exp(tF)", .adjEtaInf, fixed = TRUE), "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .adjEtaTan,
          "infusion"
        )$why,
        "rate or duration of a lagged infusion"
      )
    }
    # a bolus with the same lines is covered
    expect_null(
      .rxAdjointDoseTangents(paste0(.adjEtaInf, "\nalag(cent) <- exp(tlag)"), "eta.F", .adjEtaTan, "bolus")$why
    )
    # etas in the bioavailability of two compartments
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)\nf(cent) <- expit(tF + eta.lag)"),
        c("eta.F", "eta.lag"),
        .adjEtaTan
      )$why,
      "more than one compartment"
    )
    # a lag into a compartment whose column of the Jacobian moves with the states
    expect_match(
      .rxAdjointDoseTangents(
        "d/dt(depot) <- -vm * depot / (km + depot)\nd/dt(cent) <- vm * depot / (km + depot) - k * cent\nalag(depot) <- exp(tlag + eta.lag)",
        "eta.lag",
        .adjEtaTan
      )$why,
      "Jacobian column"
    )
    # a tangent state the model does not have
    expect_match(
      .rxAdjointDoseTangents(paste0(.adjEtaOral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", function(j, k) {
        NA_character_
      })$why,
      "not in the model"
    )
    # a dose-splitting directive of the model's own
    expect_match(
      .rxAdjointDoseTangents(
        paste0("splitBolus(depot, depot, cent)\n", .adjEtaOral, "\nf(depot) <- expit(tF + eta.F)"),
        "eta.F",
        .adjEtaTan
      )$why,
      "dose-splitting"
    )
  })
})
