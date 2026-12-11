rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The dose cases the discrete adjoint engine refused (see .rxAdjointDoseFixes()), each against fourth-order central
  # differences of the plain model on data with no observation at a dose arrival, an infusion end or a lag-shifted time.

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
        method = method,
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
        method = method,
        cores = 4L,
        atol = 1e-11,
        rtol = 1e-11
      )
      expect_identical(.a$grad, .b$grad)
      expect_equal(.a$ok, rep(1L, .n))
    }
    invisible(.r)
  }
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

  # (1) steady state with an eta in a modeled rate() / dur(): the tangent copies of the infusion run in the same ss cycle as the source
  test_that("an eta in the rate or duration of a steady-state infusion (grouped ss infusion)", {
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    for (.ii in c(12, 24)) {
      .to <- .t[.t < .ii]
      .check(
        .infR,
        "eta.r",
        et(amt = 100, cmt = "cent", rate = -1, ii = .ii, ss = 1) |> et(.to),
        .pR,
        c("tcl", "tv", "trate", "eta.r"),
        .to,
        kind = "infusion",
        multi = (.ii == 24)
      )
      .check(
        .infD,
        "eta.d",
        et(amt = 100, cmt = "cent", rate = -2, ii = .ii, ss = 1) |> et(.to),
        .pR,
        c("tcl", "tv", "tdur", "eta.d"),
        .to,
        kind = "infusion",
        multi = (.ii == 24)
      )
    }
    # an ss infusion after a plain one, and with ADDL
    .t2 <- c(0.7, 2.2, 5.3, 7.4, 9.2, 12.3, 20.1, 29.4)
    .check(
      .infR,
      "eta.r",
      et(amt = 60, cmt = "cent", rate = -1) |>
        et(amt = 100, time = 6, cmt = "cent", rate = -1, ii = 24, ss = 1) |>
        et(.t2),
      .pR,
      c("tcl", "tv", "trate", "eta.r"),
      .t2,
      kind = "infusion"
    )
    .t3 <- c(0.7, 2.2, 5.3, 13.9, 17.1, 25.5, 31.2)
    .check(
      .infD,
      "eta.d",
      et(amt = 100, cmt = "cent", rate = -2, ii = 12, ss = 1, addl = 2) |> et(.t3),
      .pR,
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
      .z <- .zText(base, k, "infusion")
      .sz <- as.data.frame(do.call(rxSolve, c(list(rxode2(.z$txt), p, ev), .tol)))
      .sj <- as.data.frame(do.call(rxSolve, c(list(.z$mj, p, ev), .tol)))
      expect_equal(.sz[[.tan("cent", k)]], .sj[[sprintf("rx__sens_cent_BY_%s__", k)]], tolerance = 1e-9)
    }
    for (.ii in c(12, 24)) {
      .to <- .t[.t < .ii]
      .cmp(.infR, "eta.r", et(amt = 100, cmt = "cent", rate = -1, ii = .ii, ss = 2) |> et(.to), .pR)
      .cmp(.infD, "eta.d", et(amt = 100, cmt = "cent", rate = -2, ii = .ii, ss = 2) |> et(.to), .pR)
    }
    .cmp(
      .infR,
      "eta.r",
      et(amt = 60, cmt = "cent", rate = -1) |>
        et(amt = 100, time = 6, cmt = "cent", rate = -1, ii = 24, ss = 2) |>
        et(.t + 6.05),
      .pR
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
      .z <- .zText(base, "eta.r", "infusion")
      .sz <- as.data.frame(suppressWarnings(do.call(rxSolve, c(list(rxode2(.z$txt), .p2, ev), .tol))))
      .sj <- as.data.frame(suppressWarnings(do.call(rxSolve, c(list(.z$mj, .p2, ev), .tol))))
      expect_equal(.sz$depot, .sj$depot, tolerance = 1e-9)
      expect_equal(.sz$cent, .sj$cent, tolerance = 1e-9)
      expect_equal(.sz[[.tan("cent", "eta.r")]], .sj$rx__sens_cent_BY_eta.r__, tolerance = 1e-9)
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
      one = list(m = NULL, p = .pR, cs = c("tcl", "tv")),
      two = list(m = .two, p = c(.pR, tk12 = -1, tk21 = -0.7), cs = c("tcl", "tv", "tk12", "tk21")),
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
          if (.k == "eta.r") .infR else .infD
        } else {
          paste(
            .M$m,
            if (.k == "eta.r") "rate(cent) <- exp(trate + eta.r)" else "dur(cent) <- exp(tdur + eta.d)",
            sep = "\n"
          )
        }
        .cs <- c(.M$cs, if (.k == "eta.r") c("trate", "eta.r") else c("tdur", "eta.d"))
        .rt <- if (.k == "eta.r") -1 else -2
        .chk <- function(ev, to, ...) .check(.mod, .k, ev, .M$p, .cs, to, kind = "infusion", ...)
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
  .infF <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    f(cent) <- exp(tF + eta.F)
  "
  .pF <- c(tcl = -1, tv = 1, tF = -0.3, eta.F = 0.2)
  test_that("an eta in the bioavailability of a fixed-rate infusion: a bolus at the moving stop", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    .ev <- et(amt = 100, cmt = "cent", rate = 40) |>
      et(amt = 50, time = 6, cmt = "cent", rate = 30, addl = 1, ii = 8) |>
      et(.t)
    .check(.infF, "eta.F", .ev, .pF, c("tcl", "tv", "tF", "eta.F"), .t, kind = "infusion", multi = TRUE)
    # a steady-state fixed-rate infusion has no stop-only copy (it stops loudly in etTran rather than giving a scaled infusion)
    .zs <- .zText(.infF, "eta.F", "infusion")
    expect_error(
      rxSolve(rxode2(.zs$txt), .pF, et(amt = 100, cmt = "cent", rate = 40, ii = 24, ss = 1) |> et(.t[.t < 24])),
      "steady-state fixed-rate"
    )
    # fixed-rate and fixed-duration records in one data set
    .ev2 <- et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 50, time = 6, cmt = "cent", dur = 3) |> et(.t)
    .check(.infF, "eta.F", .ev2, .pF, c("tcl", "tv", "tF", "eta.F"), .t, kind = "infusion")
  })

  # (3) a modeled-RATE infusion with an eta in the bioavailability: the stop moves with F, so the copy is the bolus f(T) A at the source's
  # stop; an eta in the rate of the same infusion (another eta) is the net-zero copy next to it
  .infFR <- paste0(.infF, "\nrate(cent) <- exp(trate + eta.r)")
  .pFR <- c(.pF, trate = log(40), eta.r = 0.2)
  test_that("an eta in the bioavailability of a modeled-rate infusion, alone and next to an eta in the rate", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .check(.infFR, "eta.F", .ev, .pFR, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion", multi = TRUE)
    .check(
      .infFR,
      c("eta.F", "eta.r"),
      .ev,
      .pFR,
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
    .check(.bR, "eta.F", .evR, .pS, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion", multi = TRUE)
    .check(.bD, "eta.F", .evD, .pS, c("tcl", "tv", "tF", "tdur", "eta.F"), .t, kind = "infusion", multi = TRUE)
    # the copy's rate is negative: R_k < 0 (rate falls with the eta), or F_k < F D_k / D (duration grows faster than F)
    .nR <- sub("trate + eta.F", "trate - eta.F", .bR, fixed = TRUE)
    .nD <- sub("tdur + eta.F", "tdur + 2 * eta.F", .bD, fixed = TRUE)
    .check(.nR, "eta.F", .evR, .pS, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion")
    .check(.nD, "eta.F", .evD, .pS, c("tcl", "tv", "tF", "tdur", "eta.F"), .t, kind = "infusion")
  })

  # (4) the one-step methods: a lagged steady-state infusion, ss = 2 with a lag
  .base4 <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .p04 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .mk4 <- function(extra, cs, p, stiff = FALSE) {
    .txt <- paste0(.base4, extra)
    .x <- .rxAdjointExpand(.txt, cs, slots = FALSE, stiff = stiff)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(
      txt = .txt,
      cs = cs,
      p = p,
      x = .x,
      m = .m,
      plain = rxode2(.txt),
      jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    )
  }
  .fd4 <- function(S, ev, cv, obs) {
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(
        S$plain,
        p,
        ev,
        atol = 1e-13,
        rtol = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 100000L
      ))
      .s <- .s[.s$time %in% obs, ]
      sum(cv * as.matrix(.s[, c("depot", "central")]))
    }
    vapply(
      S$cs,
      function(n) {
        .h <- 1e-4 * max(1, abs(S$p[[n]]))
        .d <- function(h) {
          .a <- S$p
          .b <- S$p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
  }
  # every parameter column against the central differences, on data that really activates the modifier
  .check4 <- function(S, ev, tol = 1e-6, active = NULL, method = "liblsodaadj") {
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    obs <- .ev$time[.ev$evid == 0]
    set.seed(2)
    .cv <- matrix(rnorm(length(obs) * 2), length(obs), 2)
    .r <- suppressWarnings(.rxAdjointSeeded(
      S$m,
      S$p,
      .ev,
      NULL,
      S$x$np,
      method = method,
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 100000L,
      passes = list(list(list(.cv))),
      jac = if (identical(method, "liblsodaadj")) S$jl else NULL
    ))
    expect_equal(as.integer(.r$ok), 1L)
    .g <- as.numeric(.r$grad[[1]][[1]])
    .ref <- .fd4(S, .ev, .cv, obs)
    if (!is.null(active)) {
      # the modifier's parameter changes the solution: its FD column is not zero
      expect_true(abs(.ref[[active]]) > 1e-3 * max(abs(.ref)))
    }
    expect_equal(.g, unname(.ref), tolerance = tol, info = paste(method, S$p[["tlag"]]))
    invisible(.g)
  }
  test_that("one-step methods: a lagged steady-state infusion", {
    .oD <- c(0.3, 0.9, 1.6, 2.4, 3.7, 5.2, 7.7, 9.3, 14.1, 20.3, 23.4)
    for (.m in c("dop853s", "ros4s")) {
      # (the Rosenbrock method gets the analytic Jacobian, as rxSolveAdjoint() emits it: with a numerical one its own solution has an error
      # of 4e-6 whatever the tolerance)
      .tl <- if (.m == "ros4s") 1e-7 else 1e-6
      for (.lag in c(0.7, 11, 20)) {
        .S <- .mk4(
          "\nalag(central) = exp(tlag)",
          c(names(.p04), "tlag"),
          c(.p04, tlag = log(.lag)),
          stiff = .m == "ros4s"
        )
        .check4(
          .S,
          et(amt = 320, rate = 40, cmt = "central", ii = 24, ss = 1) |> et(.oD),
          active = "tlag",
          method = .m,
          tol = .tl
        )
      }
    }
  })

  test_that("one-step methods: a steady-state infusion with a modeled rate() or dur()", {
    # (the stiff methods used to refuse it; the period's dR/dp forcing and moving stop are the same transpose as dop853s's)
    .o <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 23)
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .st <- .m != "dop853s"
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
    for (.m in c("dop853s", "ros4s")) {
      .tl <- if (.m == "ros4s") 1e-7 else 1e-6
      .st <- .m == "ros4s"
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

  # the one-step methods (dop853s, ros4s) for the tangent cases: net-zero copies (an eta in a modeled rate or duration), the stop-only bolus
  # of a fixed-rate window, the copies over the source's window; the grouped ss infusion
  test_that("one-step methods: the tangent copies of a moving infusion window", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.5, 7, 8.3, 12, 14.5, 17, 24)
    for (.m in c("dop853s", "ros4s")) {
      .evR <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
      .check(
        .infR,
        "eta.r",
        .evR,
        .pR,
        c("tcl", "tv", "trate", "eta.r"),
        .t,
        kind = "infusion",
        method = .m,
        multi = TRUE
      )
      .ev <- et(amt = 100, cmt = "cent", rate = 40) |>
        et(amt = 50, time = 6, cmt = "cent", rate = 30, addl = 1, ii = 8) |>
        et(.t)
      .check(.infF, "eta.F", .ev, .pF, c("tcl", "tv", "tF", "eta.F"), .t, kind = "infusion", method = .m)
      .tS <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
      .check(
        .infR,
        "eta.r",
        et(amt = 100, cmt = "cent", rate = -1, ii = 24, ss = 1) |> et(.tS),
        .pR,
        c("tcl", "tv", "trate", "eta.r"),
        .tS,
        kind = "infusion",
        method = .m
      )
      .check(
        .infD,
        "eta.d",
        et(amt = 100, cmt = "cent", rate = -2, ii = 12, ss = 1) |> et(.tS[.tS < 12]),
        .pR,
        c("tcl", "tv", "tdur", "eta.d"),
        .tS[.tS < 12],
        kind = "infusion",
        method = .m
      )
      .check(.infFR, "eta.F", .evR, .pFR, c("tcl", "tv", "tF", "trate", "eta.F"), .t, kind = "infusion", method = .m)
      .check(
        .infFR,
        c("eta.F", "eta.r"),
        .evR,
        .pFR,
        c("tcl", "tv", "tF", "trate", "eta.F", "eta.r"),
        .t,
        kind = "infusion",
        method = .m
      )
    }
  })
})
