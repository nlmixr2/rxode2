rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The one-step adjoint methods share the dose code: the explicit (rk4s, dop853s), the stiff (ros4s, radauiia5s, given the analytic
  # Jacobian) and the composite.  Each dose case of test-adjoint-dose-rest.R that reaches it runs on every one, against central differences.
  .oneStep <- c("dop853s", "ros4s", "rk4s", "radauiia5s", "dop853s+ros4s")
  test_that("one-step methods: a lagged steady-state infusion and bolus", {
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    for (.m in .oneStep) {
      # (the stiff methods get the analytic Jacobian, as rxSolveAdjoint() emits it: with a numerical one ros4s's own solution has an error
      # of 4e-6 whatever the tolerance)
      .tl <- if (.m == "ros4s") 1e-7 else 1e-6
      for (.lag in c(0.7, 11, 20)) {
        .S <- .mk4(
          "\nalag(central) = exp(tlag)",
          c(names(.p04), "tlag"),
          c(.p04, tlag = log(.lag)),
          stiff = .rxAdjointMethodStiff(.m)
        )
        .check4(
          .S,
          et(amt = 320, rate = 40, cmt = "central", ii = 24, ss = 1) |> et(.oD),
          active = "tlag",
          method = .m,
          tol = .tl
        )
        .S <- .mk4(
          "\nalag(depot) = exp(tlag)",
          c(names(.p04), "tlag"),
          c(.p04, tlag = log(.lag)),
          stiff = .rxAdjointMethodStiff(.m)
        )
        .check4(
          .S,
          et(amt = 320, cmt = "depot", ii = 24, ss = 1) |> et(.oD),
          active = "tlag",
          method = .m,
          tol = .tl
        )
      }
    }
  })

  test_that("one-step methods: a steady-state infusion with a modeled rate() or dur()", {
    # (the period's dR/dp forcing and moving stop are the same transpose on every one-step method)
    .o <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 23)
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .st <- .rxAdjointMethodStiff(.m)
      .SR <- .mk4("\nrate(central) = exp(trt)", c(names(.p04), "trt"), c(.p04, trt = log(100)), stiff = .st)
      .SD <- .mk4("\ndur(central) = exp(tdu)", c(names(.p04), "tdu"), c(.p04, tdu = log(3.2)), stiff = .st)
      .SF <- .mk4(
        "\nf(central) = expit(tF)\ndur(central) = exp(tdu)",
        c(names(.p04), "tF", "tdu"),
        c(.p04, tF = 0.4, tdu = log(3.2)),
        stiff = .st
      )
      for (.ii in c(12, 24)) {
        .check4(
          .SR,
          et(amt = 320, rate = -1, cmt = "central", ii = .ii, ss = 1) |> et(.o[.o < .ii]),
          active = "trt",
          method = .m
        )
        .check4(
          .SD,
          et(amt = 320, rate = -2, cmt = "central", ii = .ii, ss = 1) |> et(.o[.o < .ii]),
          active = "tdu",
          method = .m
        )
      }
      .check4(.SF, et(amt = 320, rate = -2, cmt = "central", ii = 24, ss = 1) |> et(.o), active = "tF", method = .m)
    }
  })

  test_that("one-step methods: ss = 2 with a lag, and with a modeled bioavailability", {
    .o <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1)
    .ev <- et(amt = 50, cmt = "depot") |> et(time = 6, amt = 100, cmt = "depot", ii = 24, ss = 2) |> et(.o)
    for (.m in .oneStep) {
      .tl <- if (.m == "ros4s") 1e-7 else 1e-6
      .st <- .rxAdjointMethodStiff(.m)
      for (.lag in c(0.9, 30.5)) {
        .S <- .mk4("\nalag(depot) = exp(tlag)", c(names(.p04), "tlag"), c(.p04, tlag = log(.lag)), stiff = .st)
        .check4(.S, .ev, active = "tlag", method = .m, tol = .tl)
        .S <- .mk4(
          "\nf(depot) = expit(tF)\nalag(depot) = exp(tlag)",
          c(names(.p04), "tF", "tlag"),
          c(.p04, tF = 0.4, tlag = log(.lag)),
          stiff = .st
        )
        .check4(.S, .ev, method = .m, tol = .tl)
      }
      # (a modeled bioavailability of an ss = 2 bolus without a lag: the period was recorded with the raw amount and S2 had no dF term)
      .S <- .mk4("\nf(depot) = expit(tF)", c(names(.p04), "tF"), c(.p04, tF = 0.4), stiff = .st)
      .check4(.S, .ev, active = "tF", method = .m, tol = .tl)
    }
  })

  # the one-step methods for the tangent cases: net-zero copies (an eta in a modeled rate or duration), the stop-only bolus of a fixed-rate
  # window, the copies over the source's window; the grouped ss infusion
  test_that("one-step methods: the tangent copies of a moving infusion window", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    for (.m in .oneStep) {
      .evR <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
      .adjDoseCheck(
        .adjDoseInfR,
        "eta.r",
        .evR,
        .adjDosePR,
        c("tcl", "tv", "trate", "eta.r"),
        .t,
        kind = "infusion",
        method = .m,
        multi = TRUE
      )
      .ev <- et(amt = 100, cmt = "cent", rate = 40) |>
        et(amt = 50, time = 6, cmt = "cent", rate = 30, addl = 1, ii = 8) |>
        et(.t)
      .adjDoseCheck(
        .adjDoseInfF,
        "eta.F",
        .ev,
        .adjDosePF,
        c("tcl", "tv", "tF", "eta.F"),
        .t,
        kind = "infusion",
        method = .m
      )
      .tS <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
      .adjDoseCheck(
        .adjDoseInfR,
        "eta.r",
        et(amt = 100, cmt = "cent", rate = -1, ii = 24, ss = 1) |> et(.tS),
        .adjDosePR,
        c("tcl", "tv", "trate", "eta.r"),
        .tS,
        kind = "infusion",
        method = .m
      )
      .adjDoseCheck(
        .adjDoseInfD,
        "eta.d",
        et(amt = 100, cmt = "cent", rate = -2, ii = 12, ss = 1) |> et(.tS[.tS < 12]),
        .adjDosePR,
        c("tcl", "tv", "tdur", "eta.d"),
        .tS[.tS < 12],
        kind = "infusion",
        method = .m
      )
      .adjDoseCheck(
        .adjDoseInfFR,
        "eta.F",
        .evR,
        .adjDosePFR,
        c("tcl", "tv", "tF", "trate", "eta.F"),
        .t,
        kind = "infusion",
        method = .m
      )
      .adjDoseCheck(
        .adjDoseInfFR,
        c("eta.F", "eta.r"),
        .evR,
        .adjDosePFR,
        c("tcl", "tv", "tF", "trate", "eta.F", "eta.r"),
        .t,
        kind = "infusion",
        method = .m
      )
    }
  })
})
