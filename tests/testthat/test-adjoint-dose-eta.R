rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in a modeled bioavailability f() or lag time alag(): the tangent states
  # T_jk = dx_j/deta_k of the adjoint's forward model z = (x, T) need the dose jump
  # (dF/deta_k) A (and, for a lag, -(f(x+) - f(x-)) dalag/deta_k).  .rxAdjointDoseTangents()
  # writes it as a split dose into the tangent states with their own f(), which the
  # engine's modeled-f() terms then reverse.

  .pOral <- c(tka = 0.1, tcl = -1, tv = 1, tq = -0.5, tF = 0.3, tlag = -1, eta.F = 0.2, eta.lag = 0.1)

  .tobs <- c(0.25, 0.5, 1, 2, 4, 8, 12)

  test_that("an eta in the bioavailability of a bolus", {
    .base <- paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)")
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.tobs)
    .adjDoseCheck(.base, "eta.F", .ev, .pOral, c("tka", "tcl", "tF", "eta.F"), .tobs, multi = TRUE)
  })

  test_that("an eta in the lag of a bolus, repeated doses", {
    .base <- paste0(.adjDoseOral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .ev <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(.tobs)
    .adjDoseCheck(.base, "eta.lag", .ev, .pOral, c("tka", "tcl", "tlag", "eta.lag"), .tobs, multi = TRUE)
  })

  test_that("etas in both, with a dose exactly at an observation", {
    .base <- paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(.tobs, 6)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 40, time = 6, cmt = "depot") |> et(.t)
    .adjDoseCheck(
      .base,
      c("eta.F", "eta.lag"),
      .ev,
      .pOral,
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
    .adjDoseCheck(.base, c("eta.F", "eta.lag"), .ev, .p, c("tka", "tvm", "tF", "tlag", "eta.F", "eta.lag"), .t)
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
    .adjDoseCheck(.base, "eta.F", .ev, .p, c("tvm", "tkm", "tF", "tlag", "eta.F"), .t)
    # the one-step adjoints: the primary and the tangent state's doses land in one step
    for (.m in c("dop853s", "ros4s", "rk4s", "radauiia5s", "dop853s+ros4s")) {
      .adjDoseCheck(.base, "eta.F", .ev, .p, c("tvm", "tkm", "tF", "tlag", "eta.F"), .t, fwdTan = FALSE, method = .m)
    }
  })

  .pInf <- c(tcl = -1, tv = 1, tF = -0.3, tdur = 0.2, eta.F = 0.2)

  test_that("an eta in the bioavailability of an infusion with a data duration", {
    .ev <- et(amt = 100, cmt = "cent", dur = 2) |>
      et(amt = 50, time = 6, cmt = "cent", dur = 3, addl = 1, ii = 8) |>
      et(c(0.5, 1, 2, 4, 6, 7, 8, 12, 14, 16, 24))
    .adjDoseCheck(
      .adjDoseInfF,
      "eta.F",
      .ev,
      .pInf,
      c("tcl", "tF", "eta.F"),
      c(0.5, 1, 2, 4, 6, 7, 8, 12, 14, 16, 24),
      kind = "infusion",
      multi = TRUE
    )
  })

  test_that("an eta in the bioavailability of an infusion with a modeled duration", {
    .base <- paste0(.adjDoseInfF, "\ndur(cent) <- exp(tdur)")
    .t <- c(0.5, 1, 2, 4, 6, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .adjDoseCheck(.base, "eta.F", .ev, .pInf, c("tcl", "tdur", "tF", "eta.F"), .t, kind = "infusion")
  })

  # an eta in a modeled rate() / dur(): the stop of the infusion moves with the eta, so the tangent's input is an infusion of the
  # same window (F R_k / R, or -F D_k / D) and the opposite bolus at the stop (the stop of its copy is translated with ii = -1)
  test_that("an eta in the rate of a modeled-rate infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .adjDoseCheck(
      .adjDoseInfR,
      "eta.r",
      .ev,
      .adjDosePR,
      c("tcl", "tv", "trate", "eta.r"),
      .t,
      kind = "infusion",
      multi = TRUE
    )
    # the rate falling with the eta: the copy infuses R_k < 0
    .infRn <- sub("trate + eta.r", "trate - eta.r", .adjDoseInfR, fixed = TRUE)
    .adjDoseCheck(.infRn, "eta.r", .ev, .adjDosePR, c("tcl", "tv", "trate", "eta.r"), .t, kind = "infusion")
  })
  # the stop of a copy over its source's window moves with the source's rate(), read at the dose (#2510)
  test_that("an eta in f() of a modeled-rate infusion whose rate() reads time", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", time = 1, rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .b <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- exp(tF + eta.F)
      rate(cent) <- exp(trate + eta.r) * (1 + 0.02 * t)
    "
    .p <- c(tcl = -1, tv = 1, tF = -0.3, trate = log(40), eta.F = 0.2, eta.r = 0.1)
    for (.d in list("eta.F", c("eta.F", "eta.r"))) {
      suppressWarnings(.adjDoseCheck(
        .b,
        .d,
        .ev,
        .p,
        c("tcl", "tF", "trate", .d),
        .t,
        kind = "infusion",
        rateAtDoseTime = TRUE,
        durAtDoseTime = TRUE
      ))
    }
  })
  test_that("an eta in the duration of a modeled-duration infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .adjDoseCheck(
      .adjDoseInfD,
      "eta.d",
      .ev,
      .adjDosePR,
      c("tcl", "tv", "tdur", "eta.d"),
      .t,
      kind = "infusion",
      multi = TRUE
    )
  })

  test_that("the split expansion is applied once: a table translated again keeps its dose records", {
    .z <- .adjDoseZText(paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F")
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
    .b <- paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)")
    .adjDoseCheck(
      .b,
      "eta.F",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .pOral,
      c("tka", "tcl", "tF", "eta.F"),
      .t,
      multi = TRUE
    )
    .l <- paste0(.adjDoseOral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .adjDoseCheck(
      .l,
      "eta.lag",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .pOral,
      c("tka", "tlag", "eta.lag"),
      .t,
      multi = TRUE
    )
    .fl <- paste0(.adjDoseOral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .adjDoseCheck(
      .fl,
      c("eta.F", "eta.lag"),
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .pOral,
      c("tka", "tF", "tlag", "eta.F", "eta.lag"),
      .t
    )
    # ss = 2 and a lag over ii
    .t2 <- c(2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .ev2 <- et(amt = 50, cmt = "depot") |> et(time = 6, amt = 100, cmt = "depot", ii = 24, ss = 2) |> et(.t2)
    .adjDoseCheck(.b, "eta.F", .ev2, .pOral, c("tka", "tcl", "tF", "eta.F"), .t2, ftol = 1e-6)
    # (rxode2's own forward event sensitivity of an ss = 2 dose into a lagged compartment is wrong: no forward comparison there)
    .adjDoseCheck(
      .fl,
      c("eta.F", "eta.lag"),
      .ev2,
      .pOral,
      c("tka", "tF", "tlag", "eta.F", "eta.lag"),
      .t2,
      fwdTan = FALSE
    )
  })

  test_that("a table of an eta in the lag of a fixed infusion translated again keeps one bolus copy per record", {
    .base <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      alag(cent) <- exp(tlag + eta.lag)
    "
    .z <- .adjDoseZText(.base, "eta.lag", "infusion")$txt
    .m <- rxode2(.z)
    .e <- et(amt = 100, cmt = "cent", dur = 2) |> et(c(0.4, 3.1))
    .t1 <- etTrans(.e, .m)
    .t2 <- etTrans(as.data.frame(.t1), .m)
    expect_equal(nrow(.t2), nrow(.t1))
  })

  test_that("an eta in the lag of a fixed infusion: the tangent gets a bolus at the start and the opposite one at the stop", {
    .base <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      alag(cent) <- exp(tlag + eta.lag)
    "
    .p <- c(tcl = -1, tv = 1, tlag = -0.3, eta.lag = 0.1)
    .t <- c(0.4, 0.9, 1.3, 2.1, 3.3, 4.4, 6.2, 7.5, 9.3, 12.1)
    .ev <- et(amt = 100, cmt = "cent", dur = 2) |> et(amt = 50, time = 6, cmt = "cent", dur = 3) |> et(.t)
    .adjDoseCheck(.base, "eta.lag", .ev, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion", multi = TRUE)
    .ev2 <- et(amt = 100, cmt = "cent", rate = 40, ii = 8, addl = 1) |> et(.t)
    .adjDoseCheck(.base, "eta.lag", .ev2, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion")
  })
})
