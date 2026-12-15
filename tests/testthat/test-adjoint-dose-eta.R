rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in a modeled bioavailability f() or lag time alag(): the tangent states
  # T_jk = dx_j/deta_k of the adjoint's forward model z = (x, T) need the dose jump
  # (dF/deta_k) A (and, for a lag, -(f(x+) - f(x-)) dalag/deta_k).  .rxAdjointDoseTangents()
  # writes it as a split dose into the tangent states with their own f(), which the
  # engine's modeled-f() terms then reverse.

  .tan <- function(j, k) paste0("rx_as_", j, "_", k)
  .zText <- function(base, dirs, kind = "bolus") {
    .mj <- rxode2(base, calcSens = dirs)
    .l <- strsplit(rxNorm(.mj), "\n", fixed = TRUE)[[1]]
    .l <- .l[startsWith(.l, "d/dt(rx__sens_")]
    .l <- gsub("rx__sens_(.+?)_BY_(.+?)__", "rx_as_\\1_\\2", .l, perl = TRUE)
    .h <- .rxAdjointDoseTangents(base, dirs, .tan, kind)
    expect_null(.h$why)
    list(txt = paste(c(.h$lines, base, .l), collapse = "\n"), mj = .mj)
  }

  .oral <- "
    ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); q <- exp(tq)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent - q / v * cent + q / 3 * peri
    d/dt(peri) <- q / v * cent - q / 3 * peri
  "
  .pOral <- c(tka = 0.1, tcl = -1, tv = 1, tq = -0.5, tF = 0.3, tlag = -1, eta.F = 0.2, eta.lag = 0.1)

  # forward tangents == rxode2's own sensitivities; the seeded gradient == 4th order central differences
  .check <- function(
    base,
    dirs,
    ev,
    p,
    cs,
    tobs,
    kind = "bolus",
    multi = FALSE,
    ftol = 1e-9,
    fwdTan = TRUE,
    method = "liblsodaadj"
  ) {
    .z <- .zText(base, dirs, kind)
    .st <- rxModelVars(rxode2(.z$txt))$state
    .sz <- as.data.frame(rxSolve(
      rxode2(.z$txt),
      p,
      ev,
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 100000L
    ))
    .sj <- as.data.frame(rxSolve(
      .z$mj,
      p,
      ev,
      atol = 1e-13,
      rtol = 1e-13,
      ssAtol = 1e-13,
      ssRtol = 1e-13,
      maxSS = 100000L
    ))
    for (.k in if (fwdTan) dirs else character(0)) {
      for (.j in rxModelVars(.z$mj)$state[!startsWith(rxModelVars(.z$mj)$state, "rx__sens_")]) {
        expect_equal(
          .sz[[.tan(.j, .k)]],
          .sj[[sprintf("rx__sens_%s_BY_%s__", .j, .k)]],
          tolerance = ftol,
          info = paste(.j, .k)
        )
      }
    }
    .ev <- ev
    .ev$id <- 1L
    set.seed(11)
    .no <- length(tobs)
    .cov <- list(list(matrix(stats::rnorm(.no * length(.st)), .no, length(.st))))
    .r <- rxSolveAdjointSeeded(
      .z$txt,
      .ev,
      p,
      cs,
      .cov,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 100000L
    )
    expect_equal(.r$ok, 1L)
    .x <- .rxAdjointExpand(.z$txt, cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .st <- rxModelVars(.m)$state[seq_along(.st)]
    .Y <- function(q) {
      .s <- as.data.frame(rxSolve(
        .m,
        q,
        ev,
        atol = 1e-13,
        rtol = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 100000L
      ))
      as.matrix(.s[.s$time %in% tobs, .st])
    }
    .fd <- vapply(
      cs,
      function(.n) {
        .h <- 1e-3
        .w <- function(d) {
          .q <- p
          .q[.n] <- .q[.n] + d
          sum(.cov[[1]][[1]] * .Y(.q))
        }
        (-.w(2 * .h) + 8 * .w(.h) - 8 * .w(-.h) + .w(-2 * .h)) / (12 * .h)
      },
      numeric(1)
    )
    expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-7)
    if (multi) {
      # one and four threads, several subjects
      .n <- 6L
      .e <- do.call(
        rbind,
        lapply(seq_len(.n), function(i) {
          .d <- as.data.frame(ev)
          .d$id <- i
          .d$amt <- .d$amt * (1 + 0.1 * i)
          .d
        })
      )
      .cv <- lapply(seq_len(.n), function(i) matrix(stats::rnorm(.no * length(.st)), .no, length(.st)))
      .a <- rxSolveAdjointSeeded(
        .z$txt,
        .e,
        p,
        cs,
        list(.cv),
        method = "liblsodaadj",
        cores = 1L,
        atol = 1e-11,
        rtol = 1e-11
      )
      .b <- rxSolveAdjointSeeded(
        .z$txt,
        .e,
        p,
        cs,
        list(.cv),
        method = "liblsodaadj",
        cores = 4L,
        atol = 1e-11,
        rtol = 1e-11
      )
      expect_identical(.a$grad, .b$grad)
      expect_equal(.a$ok, rep(1L, .n))
    }
    invisible(.r)
  }

  .tobs <- c(0.25, 0.5, 1, 2, 4, 8, 12)

  test_that("an eta in the bioavailability of a bolus", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)")
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.tobs)
    .check(.base, "eta.F", .ev, .pOral, c("tka", "tcl", "tF", "eta.F"), .tobs, multi = TRUE)
  })

  test_that("an eta in the lag of a bolus, repeated doses", {
    .base <- paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .ev <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(.tobs)
    .check(.base, "eta.lag", .ev, .pOral, c("tka", "tcl", "tlag", "eta.lag"), .tobs, multi = TRUE)
  })

  test_that("etas in both, with a dose exactly at an observation", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(.tobs, 6)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 40, time = 6, cmt = "depot") |> et(.t)
    .check(.base, c("eta.F", "eta.lag"), .ev, .pOral, c("tka", "tF", "tlag", "eta.F", "eta.lag"), .t, multi = TRUE)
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
    .check(.base, c("eta.F", "eta.lag"), .ev, .p, c("tka", "tvm", "tF", "tlag", "eta.F", "eta.lag"), .t)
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
    .check(.base, "eta.F", .ev, .p, c("tvm", "tkm", "tF", "tlag", "eta.F"), .t)
    # the one-step adjoint: the primary and the tangent state's doses land in one step
    .check(.base, "eta.F", .ev, .p, c("tvm", "tkm", "tF", "tlag", "eta.F"), .t, fwdTan = FALSE, method = "dop853s")
  })

  .inf <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    f(cent) <- exp(tF + eta.F)
  "
  .pInf <- c(tcl = -1, tv = 1, tF = -0.3, tdur = 0.2, eta.F = 0.2)

  test_that("an eta in the bioavailability of an infusion with a data duration", {
    .ev <- et(amt = 100, cmt = "cent", dur = 2) |>
      et(amt = 50, time = 6, cmt = "cent", dur = 3, addl = 1, ii = 8) |>
      et(c(0.5, 1, 2, 4, 6, 7, 8, 12, 14, 16, 24))
    .check(
      .inf,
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
    .base <- paste0(.inf, "\ndur(cent) <- exp(tdur)")
    .t <- c(0.5, 1, 2, 4, 6, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .check(.base, "eta.F", .ev, .pInf, c("tcl", "tdur", "tF", "eta.F"), .t, kind = "infusion")
  })

  # an eta in a modeled rate() / dur(): the stop of the infusion moves with the eta, so the tangent's input is an infusion of the
  # same window (F R_k / R, or -F D_k / D) and the opposite bolus at the stop (the stop of its copy is translated with ii = -1)
  .infR <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    rate(cent) <- exp(trate + eta.r)
  "
  .infD <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    dur(cent) <- exp(tdur + eta.d)
  "
  .pR <- c(tcl = -1, tv = 1, trate = log(40), tdur = 0.2, eta.r = 0.2, eta.d = -0.1)
  test_that("an eta in the rate of a modeled-rate infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .check(.infR, "eta.r", .ev, .pR, c("tcl", "tv", "trate", "eta.r"), .t, kind = "infusion", multi = TRUE)
    # the rate falling with the eta: the copy infuses R_k < 0
    .infRn <- sub("trate + eta.r", "trate - eta.r", .infR, fixed = TRUE)
    .check(.infRn, "eta.r", .ev, .pR, c("tcl", "tv", "trate", "eta.r"), .t, kind = "infusion")
  })
  test_that("an eta in the duration of a modeled-duration infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .check(.infD, "eta.d", .ev, .pR, c("tcl", "tv", "tdur", "eta.d"), .t, kind = "infusion", multi = TRUE)
  })

  test_that("the split expansion is applied once: a table translated again keeps its dose records", {
    .z <- .zText(paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F")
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
    .b <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)")
    .check(
      .b,
      "eta.F",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .pOral,
      c("tka", "tcl", "tF", "eta.F"),
      .t,
      multi = TRUE
    )
    .l <- paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .check(
      .l,
      "eta.lag",
      et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t),
      .pOral,
      c("tka", "tlag", "eta.lag"),
      .t,
      multi = TRUE
    )
    .fl <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .check(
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
    .check(.b, "eta.F", .ev2, .pOral, c("tka", "tcl", "tF", "eta.F"), .t2, ftol = 1e-6)
    # (rxode2's own forward event sensitivity of an ss = 2 dose into a lagged compartment is wrong: no forward comparison there)
    .check(.fl, c("eta.F", "eta.lag"), .ev2, .pOral, c("tka", "tF", "tlag", "eta.F", "eta.lag"), .t2, fwdTan = FALSE)
  })

  test_that("a table of an eta in the lag of a fixed infusion translated again keeps one bolus copy per record", {
    .base <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      alag(cent) <- exp(tlag + eta.lag)
    "
    .z <- .zText(.base, "eta.lag", "infusion")$txt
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
    .check(.base, "eta.lag", .ev, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion", multi = TRUE)
    .ev2 <- et(amt = 100, cmt = "cent", rate = 40, ii = 8, addl = 1) |> et(.t)
    .check(.base, "eta.lag", .ev2, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion")
  })

  test_that("no eta in f() or alag() adds nothing; the uncovered cases say why", {
    expect_identical(
      .rxAdjointDoseTangents(paste0(.oral, "\nf(depot) <- expit(tF)"), "eta.F", .tan)$lines,
      character(0)
    )
    expect_null(.rxAdjointDoseTangents(paste0(.oral, "\nf(depot) <- expit(tF)"), "eta.F", .tan)$why)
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
    # a parameter whose name contains tad is no dose history
    .kt <- sub("ka * depot", "ktad * depot", .oral, fixed = TRUE)
    expect_null(.rxAdjointDoseTangents(paste0(.kt, "\nalag(depot) <- exp(tlag + eta.lag)"), "eta.lag", .tan)$why)
    expect_null(.rxAdjointDoseTangents(paste0(.tadM, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", .tan)$why)
    # a lag with an infusion together with a modeled F is still declined
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.inf, "\nalag(cent) <- exp(tlag + eta.lag)"),
        c("eta.lag", "eta.F"),
        .tan,
        "infusion"
      )$why,
      "lag of an infusion"
    )
    # an eta in the bioavailability of a lagged infusion: its copy would be taken for a lag tangent
    for (.x in c("", "\nrate(cent) <- exp(trate)")) {
      expect_match(
        .rxAdjointDoseTangents(paste0(.inf, "\nalag(cent) <- exp(tlag)", .x), "eta.F", .tan, "infusion")$why,
        "lagged infusion"
      )
    }
    # an eta in the rate or duration of a lagged infusion (alone or with one in f())
    for (.x in c("\nrate(cent) <- exp(trate + eta.F)", "\ndur(cent) <- exp(tdur + eta.F)")) {
      expect_match(
        .rxAdjointDoseTangents(paste0(.inf, "\nalag(cent) <- exp(tlag)", .x), "eta.F", .tan, "infusion")$why,
        "rate or duration of a lagged infusion"
      )
      expect_match(
        .rxAdjointDoseTangents(
          paste0(sub("exp(tF + eta.F)", "exp(tF)", .inf, fixed = TRUE), "\nalag(cent) <- exp(tlag)", .x),
          "eta.F",
          .tan,
          "infusion"
        )$why,
        "rate or duration of a lagged infusion"
      )
    }
    # a bolus with the same lines is covered
    expect_null(.rxAdjointDoseTangents(paste0(.inf, "\nalag(cent) <- exp(tlag)"), "eta.F", .tan, "bolus")$why)
    # etas in the bioavailability of two compartments
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nf(cent) <- expit(tF + eta.lag)"),
        c("eta.F", "eta.lag"),
        .tan
      )$why,
      "more than one compartment"
    )
    # a lag into a compartment whose column of the Jacobian moves with the states
    expect_match(
      .rxAdjointDoseTangents(
        "d/dt(depot) <- -vm * depot / (km + depot)\nd/dt(cent) <- vm * depot / (km + depot) - k * cent\nalag(depot) <- exp(tlag + eta.lag)",
        "eta.lag",
        .tan
      )$why,
      "Jacobian column"
    )
    # a tangent state the model does not have
    expect_match(
      .rxAdjointDoseTangents(paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"), "eta.F", function(j, k) {
        NA_character_
      })$why,
      "not in the model"
    )
    # a dose-splitting directive of the model's own
    expect_match(
      .rxAdjointDoseTangents(
        paste0("splitBolus(depot, depot, cent)\n", .oral, "\nf(depot) <- expit(tF + eta.F)"),
        "eta.F",
        .tan
      )$why,
      "dose-splitting"
    )
  })
})
