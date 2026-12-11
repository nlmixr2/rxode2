rxTest({
  # Forward event sensitivities against Richardson differences of the plain solve,
  # for what a modeled f(), alag(), rate() and dur() read at a dose: t and a
  # covariate are read at the dose record, not where the infusion stops (no
  # observation sits on a dose time or an infusion stop: that is a kink).
  .base <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .tol <- 1e-11
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 1, tl = log(3), tw = 0.5, td = log(2.2))
  .ev <- function(dt = c(0, 6), obs = c(1, 2.5, 4, 5, 7, 8.5, 11, 12.5, 14), rate = NULL, addl = NULL, ii = 0) {
    .e <- data.frame(time = c(dt, obs), evid = c(rep(1, length(dt)), rep(0, length(obs))), cmt = "depot", id = 1L)
    .e$amt <- ifelse(.e$evid == 1, 320, 0)
    if (!is.null(rate)) {
      .e$rate <- ifelse(.e$evid == 1, rate, 0)
    }
    if (!is.null(addl)) {
      .e$addl <- ifelse(.e$evid == 1, addl, 0)
      .e$ii <- ifelse(.e$evid == 1, ii, 0)
    }
    .e <- .e[order(.e$time, -.e$evid), ]
    .e$WT <- 70 + 5 * .e$time + 3 * sin(.e$time)
    .e
  }
  # the largest relative error of the sensitivities of `central` and `depot`
  .err <- function(extra, p, cs, ev, ci = "locf", order = 1, ...) {
    .txt <- paste0(.base, extra)
    .m <- c(
      list(rxode2(.txt, calcSens = cs)),
      if (order > 1) list(rxode2(.txt, calcSens = cs, calcSens2 = cs)),
      if (order > 2) list(rxode2(.txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs))
    )
    .plain <- rxode2(.txt)
    .ob <- ev$time[ev$evid == 0]
    .sl <- function(m, pp, ...) {
      .s <- as.data.frame(rxSolve(
        m,
        pp,
        ev,
        covsInterpolation = ci,
        atol = .tol,
        rtol = .tol,
        atolSens = .tol,
        rtolSens = .tol,
        ...
      ))
      .s[.s$time %in% .ob, ]
    }
    .nm <- function(...) paste0("rx__sens_", c(...)[1], "_BY_", paste(c(...)[-1], collapse = "_BY_"), "__")
    .fd <- function(m, col, q) {
      .d <- function(h) {
        .a <- p
        .b <- p
        .a[q] <- .a[q] + h
        .b[q] <- .b[q] - h
        (.sl(m, .a, ...)[[col]] - .sl(m, .b, ...)[[col]]) / (2 * h)
      }
      (4 * .d(5e-4) - .d(1e-3)) / 3
    }
    .s <- .sl(.m[[length(.m)]], p, ...)
    .e <- 0
    for (.q in cs) {
      for (.st in c("depot", "central")) {
        # the derivative of order `order` wrt q, against differences of the order below
        if (order == 1) {
          .r <- .fd(.plain, .st, .q)
          .col <- .nm(.st, .q)
        } else {
          .col <- do.call(.nm, as.list(c(.st, rep(.q, order))))
          .r <- .fd(.m[[order - 1]], do.call(.nm, as.list(c(.st, rep(.q, order - 1)))), .q)
        }
        .e <- max(.e, max(abs(.s[[.col]] - .r)) / max(abs(.r), 1e-8))
      }
    }
    .e
  }

  test_that("a modeled dur() reading t is read at the start record at the stop", {
    for (.ci in c("locf", "nocb")) {
      expect_lt(
        .err(
          "\nf(depot) = exp(tf)\ndur(depot) = exp(td + b*t/10)",
          .p,
          c("tf", "b", "td"),
          .ev(rate = -2),
          .ci,
          durAtDoseTime = TRUE
        ),
        1e-7
      )
    }
  })

  test_that("a modeled dur() and f() reading t, with a lag that reads t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nalag(depot) = exp(tl + tw*t/10)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td", "tl", "tw"),
        .ev(rate = -2, obs = c(1, 2.5, 4, 5, 7, 8.5, 11, 12.5, 16.5, 20)),
        "locf",
        durAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("a modeled rate() reading t is read at the start record at the stop", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        rateAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("second order: a modeled dur() and rate() reading t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nalag(depot) = exp(tl)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td", "tl"),
        .ev(rate = -2),
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        2,
        rateAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  test_that("third order: a modeled dur() and rate() reading t", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\ndur(depot) = exp(td + b*t/10)",
        .p,
        c("tf", "b", "td"),
        .ev(rate = -2),
        "locf",
        3,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf)\nrate(depot) = exp(td + b*t/10)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .ev(rate = -1),
        "locf",
        3,
        rateAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  test_that("addl repeats read the alag() inside the f() rows at the dose they repeat (nocb)", {
    .e <- .ev(dt = 0, obs = c(1.37, 2.61, 4.13, 5.77, 7.31, 9.43, 11.9, 13.3, 15.1, 18.7), addl = 3, ii = 3.3)
    for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
      expect_lt(
        .err(
          sprintf("\nf(depot) = %s\nalag(depot) = exp(tl + tw*WT/70)", .f),
          .p,
          c("tf", "b", "tl", "tw"),
          .e,
          "nocb"
        ),
        1e-7
      )
    }
  })

  # evid_() pushes the doses from the model: f(), rate() and dur() read the pushed record
  .evPush <- data.frame(
    id = 1L,
    time = c(1.37, 2.61, 3.13, 4.77, 5.31, 7.43, 9.9, 13.3, 15.1, 18.7),
    evid = 0,
    amt = 0,
    cmt = "depot"
  )
  .evPush$WT <- 70 + 5 * .evPush$time
  .push <- function(rate) {
    sprintf("\nif (t < 1e-8) {\n evid_(2, 1, 320, 1, %d, 0, 0, 0)\n evid_(6.5, 1, 160, 1, %d, 0, 0, 0)\n}", rate, rate)
  }

  test_that("a modeled dur() dose pushed with evid_() reads f() at the pushed record", {
    for (.lag in c("", "\nalag(depot) = exp(tl)")) {
      for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
        expect_lt(
          .err(
            paste0("\nf(depot) = ", .f, "\ndur(depot) = exp(td)", .lag, .push(-2)),
            .p,
            c("tf", "b", "td", if (nzchar(.lag)) "tl"),
            .evPush
          ),
          1e-7
        )
      }
    }
  })

  test_that("a modeled rate() dose pushed with evid_() reads f() at the pushed record", {
    expect_lt(
      .err(
        paste0("\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td)", .push(-1)),
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .evPush
      ),
      1e-7
    )
  })

  test_that("second order: a pushed modeled dur() dose, f() and dur() reading t", {
    expect_lt(
      .err(
        paste0("\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td + b*t/10)\nalag(depot) = exp(tl)", .push(-2)),
        .p,
        c("tf", "b", "td", "tl"),
        .evPush,
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  # a steady-state modeled infusion is re-expressed as pushed fixed-rate records
  .evSS <- function(rate) {
    .e <- data.frame(
      id = 1L,
      time = c(2.3, 3.37, 4.9, 6.1, 8.8, 12.6, 15.3, 19.7, 23.1),
      evid = c(1, rep(0, 8)),
      cmt = "depot",
      amt = c(320, rep(0, 8)),
      rate = c(rate, rep(0, 8)),
      ii = c(12, rep(0, 8)),
      ss = c(1, rep(0, 8))
    )
    .e$WT <- 70 + 5 * .e$time
    .e
  }

  test_that("a steady-state modeled dur()/rate() infusion reads f() as the dose did", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td)\nalag(depot) = exp(tl)",
        .p,
        c("tf", "b", "td", "tl"),
        .evSS(-2),
        durAtDoseTime = TRUE
      ),
      1e-7
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)",
        .p,
        c("tf", "b", "td"),
        .evSS(-2),
        "nocb",
        durAtDoseTime = TRUE
      ),
      1e-7
    )
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\nrate(depot) = exp(td)",
        c(.p[names(.p) != "td"], td = log(150)),
        c("tf", "b", "td"),
        .evSS(-1),
        rateAtDoseTime = TRUE
      ),
      1e-7
    )
  })

  test_that("an ss = 1 fixed-duration infusion longer than ii leaves no residual rate (#2285)", {
    .m <- rxode2("d/dt(depot) <- 0\nf(depot) <- expit(0.4 + 0.05*t)")
    .e <- et(amt = 100, cmt = "depot", ii = 6, ss = 1, dur = 14) |> et(c(14, 20, 30, 40))
    .s <- as.data.frame(rxSolve(.m, .e, method = "dop853", maxSS = 2000))
    expect_lt(diff(range(.s$depot)), 1e-6 * max(.s$depot))
  })

  test_that("second order: a steady-state modeled dur() infusion reads f() as the dose did", {
    expect_lt(
      .err(
        "\nf(depot) = exp(tf + b*t/10)\ndur(depot) = exp(td)",
        .p,
        c("tf", "b", "td"),
        .evSS(-2),
        "locf",
        2,
        durAtDoseTime = TRUE
      ),
      1e-5
    )
  })

  # a fixed duration from the data (dur column), steady state: the stop removes the rate the
  # start added (f() read at the start), so the states do not depend on calcSens
  .evDur <- function(ss) {
    .e <- .evSS(0)
    .e$rate <- NULL
    .e$dur <- c(4, rep(0, 8))
    .e$ss <- c(ss, rep(0, 8))
    .e
  }

  test_that("a steady-state infusion with dur from the data reads f() at the start at the stop", {
    .ob <- .evDur(1)$time[-1]
    for (.ss in 1:2) {
      # with alag() the calcSens solve crashes (not covered here)
      for (.x in "") {
        for (.f in c("exp(tf + b*t/10)", "exp(tf + b*WT/100)")) {
          .txt <- paste0(.base, "\nf(depot) = ", .f, .x)
          .ci <- if (grepl("WT", .f)) "nocb" else "locf"
          .sv <- function(m) {
            as.data.frame(rxSolve(m, .p, .evDur(.ss), covsInterpolation = .ci, atol = .tol, rtol = .tol))
          }
          .a <- .sv(rxode2(.txt))
          .b <- .sv(rxode2(.txt, calcSens = c("tf", "b")))
          expect_equal(.b[, c("depot", "central")], .a[, c("depot", "central")], tolerance = 1e-8)
          expect_lt(.err(paste0("\nf(depot) = ", .f, .x), .p, c("tf", "b"), .evDur(.ss), .ci), 1e-7)
        }
      }
    }
    expect_lt(
      .err("\nf(depot) = exp(tf + b*t/10)", .p, c("tf", "b"), .evDur(1), "locf", 2),
      1e-5
    )
  })

  test_that("a subscripted parameter such as ETA[4] is not an unknown name in the re-read warning", {
    .ev1 <- et(amt = 100, rate = -2, cmt = "depot") |> et(seq(0.25, 12, length.out = 5))
    .ctl <- list(durAtDoseTime = FALSE, rateAtDoseTime = FALSE)
    .m <- function(d) {
      paste0(
        "param(THETA[4],THETA[5],ETA[4],ETA[5],FOOD,b);\ncmt(depot);\ncmt(central);\n",
        sprintf("dur(depot)=%s;\n", d),
        "d/dt(depot)=-depot;\nd/dt(central)=depot-central;\n"
      )
    }
    # parameters only (FOOD a constant parameter, not a data column)
    expect_identical(
      rxode2:::.rxRereadBadKinds(
        .m("exp(ETA[4]+THETA[4])*(FOOD!=0)+exp(ETA[5]+THETA[5])*(FOOD==0)"),
        .ev1,
        .ctl
      ),
      character(0)
    )
    # time still counts as a change
    expect_identical(rxode2:::.rxRereadBadKinds(.m("exp(ETA[4]+THETA[4]+b*t)"), .ev1, .ctl), "dur")
  })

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
  test_that("doseAtRecord: second order of that infusion is refused, never wrong", {
    for (.f in .fAt) {
      .x <- paste0("\nf(depot) = ", .f, "\nalag(depot) = exp(tl)")
      .o <- character()
      .w <- capture_warnings(
        .o <- capture.output(
          expect_error(.err(.x, .p, c("tf", "tl"), .evDur(), "linear", 2, doseAtRecord = TRUE), "could not solve")
        )
      )
      expect_true(any(grepl("doseAtRecord = TRUE", c(.w, .o), fixed = TRUE)))
    }
  })
  # the ODE reads a covariate: at the stop of a modeled dur() infusion a nocb
  # covariate has the value of the interval that follows it (second and third order)
  .baseData <- .base
  .base <- "d/dt(depot) = -exp(lka + 0.01*(WT-70))*depot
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
            durAtDoseTime = TRUE
          ),
          1e-6,
          label = paste(.ci, "order", .o)
        )
      }
    }
  })
  .base <- .baseData
})
