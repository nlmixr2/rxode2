rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The dose cases the discrete adjoint engine refused (see .rxAdjointDoseFixes()), each against fourth-order central
  # differences of the plain model on data with no observation at a dose arrival, an infusion end or a lag-shifted time.

  # (1) steady state with an eta in a modeled rate() / dur(): the tangent copies of the infusion run in the same ss cycle as the source
  test_that("an eta in the rate or duration of a steady-state infusion (grouped ss infusion)", {
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    for (.ii in c(12, 24)) {
      .to <- .t[.t < .ii]
      .adjDoseCheck(
        .adjDoseInfR,
        "eta.r",
        et(amt = 100, cmt = "cent", rate = -1, ii = .ii, ss = 1) |> et(.to),
        .adjDosePR,
        c("tcl", "tv", "trate", "eta.r"),
        .to,
        kind = "infusion",
        multi = (.ii == 24)
      )
      .adjDoseCheck(
        .adjDoseInfD,
        "eta.d",
        et(amt = 100, cmt = "cent", rate = -2, ii = .ii, ss = 1) |> et(.to),
        .adjDosePR,
        c("tcl", "tv", "tdur", "eta.d"),
        .to,
        kind = "infusion",
        multi = (.ii == 24)
      )
    }
    # an ss infusion after a plain one, and with ADDL
    .t2 <- c(0.7, 2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .adjDoseCheck(
      .adjDoseInfR,
      "eta.r",
      et(amt = 60, cmt = "cent", rate = -1) |>
        et(amt = 100, time = 6, cmt = "cent", rate = -1, ii = 24, ss = 1) |>
        et(.t2),
      .adjDosePR,
      c("tcl", "tv", "trate", "eta.r"),
      .t2,
      kind = "infusion"
    )
    .t3 <- c(0.7, 2.2, 5.3, 13.9, 17.1, 25.5, 31.2)
    .adjDoseCheck(
      .adjDoseInfD,
      "eta.d",
      et(amt = 100, cmt = "cent", rate = -2, ii = 12, ss = 1, addl = 2) |> et(.t3),
      .adjDosePR,
      c("tcl", "tv", "tdur", "eta.d"),
      .t3,
      kind = "infusion"
    )
  })

  # (1b) ss = 2 with an eta in a modeled rate / dur: the tangent states are right (the copies run in the same superposed cycle)
  test_that("an eta in the rate or duration of an ss = 2 infusion: the tangent states equal the forward sensitivities", {
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    .tol <- list(atol = 1e-13, rtol = 1e-13, ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 100000L)
    .cmp <- function(base, k, ev, p) {
      .z <- .adjDoseZText(base, k, "infusion")
      .sz <- as.data.frame(do.call(rxSolve, c(list(rxode2(.z$txt), p, ev), .tol)))
      .sj <- as.data.frame(do.call(rxSolve, c(list(.z$mj, p, ev), .tol)))
      expect_equal(.sz[[.adjDoseTan("cent", k)]], .sj[[sprintf("rx__sens_cent_BY_%s__", k)]], tolerance = 1e-9)
    }
    for (.ii in c(12, 24)) {
      .to <- .t[.t < .ii]
      .cmp(.adjDoseInfR, "eta.r", et(amt = 100, cmt = "cent", rate = -1, ii = .ii, ss = 2) |> et(.to), .adjDosePR)
      .cmp(.adjDoseInfD, "eta.d", et(amt = 100, cmt = "cent", rate = -2, ii = .ii, ss = 2) |> et(.to), .adjDosePR)
    }
    .cmp(
      .adjDoseInfR,
      "eta.r",
      et(amt = 60, cmt = "cent", rate = -1) |>
        et(amt = 100, time = 6, cmt = "cent", rate = -1, ii = 24, ss = 2) |>
        et(.t + 6.05),
      .adjDosePR
    )
  })

  # (1b') the copies' group takes in no other infusion, a later ss = 2 record cancels a running copy with its stop, and a tangent rate
  # falling with the eta (R_k < 0) infuses a negative amount
  test_that("ss tangent copies next to other infusions, and a negative tangent rate", {
    .two <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(depot) <- -0.5 * depot
      d/dt(cent) <- 0.5 * depot - cl / v * cent
      rate(cent) <- exp(trate + eta.r)
      rate(depot) <- 7
    "
    .p2 <- c(tcl = -1, tv = 1, trate = log(40), eta.r = 0.2)
    .t <- c(0.5, 1, 2, 3, 4, 6, 9, 11.5)
    .tol <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 100000L)
    .cmp <- function(base, ev) {
      .z <- .adjDoseZText(base, "eta.r", "infusion")
      .sz <- as.data.frame(suppressWarnings(do.call(rxSolve, c(list(rxode2(.z$txt), .p2, ev), .tol))))
      .sj <- as.data.frame(suppressWarnings(do.call(rxSolve, c(list(.z$mj, .p2, ev), .tol))))
      expect_equal(.sz$depot, .sj$depot, tolerance = 1e-9)
      expect_equal(.sz$cent, .sj$cent, tolerance = 1e-9)
      expect_equal(.sz[[.adjDoseTan("cent", "eta.r")]], .sj$rx__sens_cent_BY_eta.r__, tolerance = 1e-9)
    }
    .neg <- sub("trate + eta.r", "trate - eta.r", .two, fixed = TRUE)
    for (.b in c(.two, .neg)) {
      # a modeled-rate ss = 2 infusion of another compartment at the same time, with another duration
      .cmp(
        .b,
        et(amt = 100, cmt = "cent", rate = -1, ss = 2, ii = 12) |>
          et(amt = 70, cmt = "depot", rate = -1, ss = 2, ii = 12) |>
          et(.t)
      )
      # a later ss = 2 record while the copy runs
      .cmp(
        .b,
        et(amt = 100, cmt = "cent", rate = -1, ss = 2, ii = 12) |>
          et(amt = 70, cmt = "depot", rate = 7, ss = 2, ii = 12, time = 1) |>
          et(.t)
      )
    }
    .cmp(.neg, et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 70, cmt = "depot", rate = 7, time = 1) |> et(.t))
    .cmp(.neg, et(amt = 100, cmt = "cent", rate = -1, ss = 1, ii = 12) |> et(.t))
  })

  # (1c) and the seeded gradient of such a record: the added regimen's own steady state is superposed on the present state, so the
  # costate of the state before the dose passes unchanged and the added part is transposed as the ss = 1 steady state of the window
  test_that("an eta in the rate or duration of an ss = 2 infusion: the seeded gradient (etaRateDurSs2)", {
    expect_true(.rxAdjointDoseFixes()[["etaRateDurSs2"]])
    .two <- "
      cl <- exp(tcl); v <- exp(tv); k12 <- exp(tk12); k21 <- exp(tk21)
      d/dt(cent) <- -cl / v * cent - k12 * cent + k21 * peri
      d/dt(peri) <- k12 * cent - k21 * peri
    "
    .nl <- "
      vm <- exp(tvm); km <- exp(tkm); v <- exp(tv)
      d/dt(cent) <- -vm * cent / (km + cent) / v
    "
    .mods <- list(
      one = list(m = NULL, p = .adjDosePR, cs = c("tcl", "tv")),
      two = list(m = .two, p = c(.adjDosePR, tk12 = -1, tk21 = -0.7), cs = c("tcl", "tv", "tk12", "tk21")),
      nonlinear = list(
        m = .nl,
        p = c(tvm = 3.5, tkm = 0.7, tv = 0, trate = log(40), tdur = 0.2, eta.r = 0.2, eta.d = -0.1),
        cs = c("tvm", "tkm", "tv")
      )
    )
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    .t2 <- c(0.7, 2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .t3 <- c(0.7, 2.2, 5.3, 13.9, 17.1, 25.5, 31.2)
    for (.nm in names(.mods)) {
      .M <- .mods[[.nm]]
      for (.k in c("eta.r", "eta.d")) {
        .mod <- if (is.null(.M$m)) {
          if (.k == "eta.r") .adjDoseInfR else .adjDoseInfD
        } else {
          paste(
            .M$m,
            if (.k == "eta.r") "rate(cent) <- exp(trate + eta.r)" else "dur(cent) <- exp(tdur + eta.d)",
            sep = "\n"
          )
        }
        .cs <- c(.M$cs, if (.k == "eta.r") c("trate", "eta.r") else c("tdur", "eta.d"))
        .rt <- if (.k == "eta.r") -1 else -2
        .chk <- function(ev, to, ...) .adjDoseCheck(.mod, .k, ev, .M$p, .cs, to, kind = "infusion", ...)
        .chk(
          et(amt = 100, cmt = "cent", rate = .rt, ii = 12, ss = 2) |> et(.t[.t < 12]),
          .t[.t < 12],
          multi = (.nm == "one")
        )
        .chk(et(amt = 100, cmt = "cent", rate = .rt, ii = 24, ss = 2) |> et(.t[.t < 24]), .t[.t < 24])
        # after earlier ordinary doses
        .chk(
          et(amt = 60, cmt = "cent", rate = .rt) |>
            et(amt = 100, time = 6, cmt = "cent", rate = .rt, ii = 24, ss = 2) |>
            et(.t2),
          .t2
        )
        # with ADDL
        .chk(et(amt = 100, cmt = "cent", rate = .rt, ii = 12, ss = 2, addl = 2) |> et(.t3), .t3)
      }
    }
  })

  # (2) a fixed-RATE infusion (RATE > 0 in the data) with an eta in the bioavailability: the window ends at ton + F D0, so the input
  # derivative is the bolus A F_k at the stop and nothing else
  test_that("an eta in the bioavailability of a fixed-rate infusion: a bolus at the moving stop", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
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
      multi = TRUE
    )
    # a steady-state fixed-rate infusion has no stop-only copy (it stops loudly in etTran rather than giving a scaled infusion)
    .zs <- .adjDoseZText(.adjDoseInfF, "eta.F", "infusion")
    expect_error(
      rxSolve(rxode2(.zs$txt), .adjDosePF, et(amt = 100, cmt = "cent", rate = 40, ii = 24, ss = 1) |> et(.t[.t < 24])),
      "steady-state fixed-rate"
    )
    # fixed-rate and fixed-duration records in one data set
    .ev2 <- et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 50, time = 6, cmt = "cent", dur = 3) |> et(.t)
    .adjDoseCheck(.adjDoseInfF, "eta.F", .ev2, .adjDosePF, c("tcl", "tv", "tF", "eta.F"), .t, kind = "infusion")
  })

  # (3) a modeled-RATE infusion with an eta in the bioavailability: the stop moves with F, so the copy is the bolus f(T) A at the source's
  # stop; an eta in the rate of the same infusion (another eta) is the net-zero copy next to it
  test_that("an eta in the bioavailability of a modeled-rate infusion, alone and next to an eta in the rate", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .adjDoseCheck(
      .adjDoseInfFR,
      "eta.F",
      .ev,
      .adjDosePFR,
      c("tcl", "tv", "tF", "trate", "eta.F"),
      .t,
      kind = "infusion",
      multi = TRUE
    )
    .adjDoseCheck(
      .adjDoseInfFR,
      c("eta.F", "eta.r"),
      .ev,
      .adjDosePFR,
      c("tcl", "tv", "tF", "trate", "eta.F", "eta.r"),
      .t,
      kind = "infusion"
    )
    # the same eta in the bioavailability and in the rate or duration: the copy infuses at its own rate over the source's window and gets
    # the bolus f(T) A less what it infused at the stop
    .bR <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- exp(tF + eta.F)
      rate(cent) <- exp(trate + eta.F)
    "
    .bD <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- exp(tF + eta.F)
      dur(cent) <- exp(tdur + eta.F)
    "
    .pS <- c(tcl = -1, tv = 1, tF = -0.3, eta.F = 0.2, trate = log(40), tdur = 0.2)
    .evR <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .evD <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .adjDoseCheck(.bR, "eta.F", .evR, .pS, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion", multi = TRUE)
    .adjDoseCheck(.bD, "eta.F", .evD, .pS, c("tcl", "tv", "tF", "tdur", "eta.F"), .t, kind = "infusion", multi = TRUE)
    # the copy's rate is negative: R_k < 0 (rate falls with the eta), or F_k < F D_k / D (duration grows faster than F)
    .nR <- sub("trate + eta.F", "trate - eta.F", .bR, fixed = TRUE)
    .nD <- sub("tdur + eta.F", "tdur + 2 * eta.F", .bD, fixed = TRUE)
    .adjDoseCheck(.nR, "eta.F", .evR, .pS, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion")
    .adjDoseCheck(.nD, "eta.F", .evD, .pS, c("tcl", "tv", "tF", "tdur", "eta.F"), .t, kind = "infusion")
  })
})
