rxTest({
  # (1) f() read at the arrival time: a modeled alag() moves the arrival, and
  #     with it the covariate (linear interpolation) or t that f() reads.
  # (2) a modeled rate()/dur() read at the dose: the forward sensitivities and
  #     their states keep it there, so they match a solve with
  #     rateAtDoseTime/durAtDoseTime = TRUE, and warn once when the default
  #     solve would re-read it.
  .base <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .ev <- data.frame(
    time = c(0, 1, 2, 2.5, 4, 5, 8, 12),
    evid = c(1, rep(0, 7)),
    amt = 320,
    cmt = "depot",
    WT = c(70, 75, 80, 82.5, 90, 95, 100, 105),
    id = 1L
  )
  .ev$amt <- ifelse(.ev$evid == 1, 320, 0)
  .tol <- 1e-13
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 1, tl = log(3))

  .check <- function(extra, p, cs, ci = "locf", ev = .ev, tolAbs = 1e-6, ...) {
    .txt <- paste0(.base, extra)
    .plain <- rxode2(.txt)
    .fwd <- rxode2(.txt, calcSens = cs)
    .ob <- ev$time[ev$evid == 0]
    .sl <- function(m, pp, ...) {
      .s <- as.data.frame(rxSolve(m, pp, ev, covsInterpolation = ci, atol = .tol, rtol = .tol, ...))
      .s[.s$time %in% .ob, ]
    }
    .s <- .sl(.fwd, p, atolSens = .tol, rtolSens = .tol, ...)
    for (.n in cs) {
      .d <- function(h) {
        .a <- p
        .b <- p
        .a[.n] <- .a[.n] + h
        .b[.n] <- .b[.n] - h
        (as.matrix(.sl(.plain, .a, ...)[, c("depot", "central")]) -
          as.matrix(.sl(.plain, .b, ...)[, c("depot", "central")])) /
          (2 * h)
      }
      .ref <- (4 * .d(5e-4) - .d(1e-3)) / 3
      for (.j in 1:2) {
        .st <- c("depot", "central")[.j]
        .fw <- .s[[paste0("rx__sens_", .st, "_BY_", .n, "__")]]
        expect_lt(max(abs(.fw - .ref[, .j])) / max(abs(.ref)), tolAbs, label = paste(.st, .n, ci))
      }
    }
  }

  test_that("f() reading a linearly interpolated covariate moves with the lag", {
    .check("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", .p, c("lka", "tf", "b", "tl"), "linear")
  })

  test_that("f() reading t moves with the lag", {
    .check("\nf(depot) = exp(tf + b*t/10)\nalag(depot) = exp(tl)", .p, c("lka", "tf", "b", "tl"))
  })

  test_that("the alag() inside the f() rows reads its covariates at the dose record", {
    .pw <- c(.p, tw = 0.5)
    .cs <- c("tf", "b", "tl", "tw")
    for (.ci in c("linear", "nocb")) {
      .check("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl + tw*WT/70)", .pw, .cs, .ci)
    }
    .check("\nf(depot) = exp(tf + b*t/10)\nalag(depot) = exp(tl + tw*WT/70)", .pw, .cs, "linear")
  })

  test_that("f() of a modeled rate()/dur() dose reads the dose record's covariates at the stop", {
    for (.ci in c("locf", "nocb")) {
      .check(
        "\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)",
        c(.p, td = log(2.2)),
        c("tf", "b", "td"),
        .ci,
        transform(.ev, rate = ifelse(evid == 1, -2, 0)),
        durAtDoseTime = TRUE
      )
      .check(
        "\nf(depot) = exp(tf + b*WT/100)\nrate(depot) = exp(td)",
        c(.p, td = log(150)),
        c("tf", "b", "td"),
        .ci,
        transform(.ev, rate = ifelse(evid == 1, -1, 0)),
        rateAtDoseTime = TRUE
      )
    }
  })

  test_that("a step covariate has no arrival-time term", {
    for (.ci in c("locf", "nocb")) {
      .check("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", .p, c("lka", "tf", "b", "tl"), .ci)
    }
  })

  test_that("an arrival at a knot of the covariate stays finite", {
    # lag 2: the dose arrives exactly at the covariate's knot at t = 2
    .m <- rxode2(paste0(.base, "\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)"),
                 calcSens = c("tf", "b", "tl"))
    .pp <- .p
    .pp["tl"] <- log(2)
    .s <- as.data.frame(rxSolve(.m, .pp, .ev, covsInterpolation = "linear", atol = .tol, rtol = .tol))
    expect_true(all(is.finite(as.matrix(.s[, grep("rx__sens", names(.s))]))))
  })

  for (.kind in c("rate", "dur")) {
    local({
      .kind <- .kind
      .rate <- if (.kind == "rate") -1 else -2
      .evr <- transform(.ev, rate = ifelse(evid == 1, .rate, 0))
      .args <- list(rateAtDoseTime = TRUE, durAtDoseTime = TRUE)
      test_that(paste("modeled", .kind, "reading a changing covariate, at the dose"), {
        # tf = 4: a rate of ~110 stops the infusion inside the window, so the stop is checked
        .pk <- .p
        if (.kind == "rate") {
          .pk["tf"] <- 4
        }
        for (.ci in c("locf", "nocb", "linear")) {
          do.call(
            .check,
            c(list(sprintf("\n%s(depot) = exp(tf + b*WT/100)", .kind), .pk, c("tf", "b"), .ci, .evr), .args)
          )
        }
        do.call(
          .check,
          c(
            list(
              sprintf("\n%s(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", .kind),
              .p,
              c("tf", "b", "tl"),
              "locf",
              .evr
            ),
            .args
          )
        )
      })
    })
  }

  test_that("the default solve warns once that the rate is kept at the dose", {
    .m <- rxode2(paste0(.base, "\nrate(depot) = exp(tf + b*WT/100)"), calcSens = c("tf", "b"))
    .evr <- transform(.ev, rate = ifelse(evid == 1, -1, 0))
    assign("done", NULL, envir = .rxEsRereadWarned)
    expect_warning(rxSolve(.m, .p, .evr), "keep a modeled rate\\(\\) at the value read at the dose")
    expect_no_warning(rxSolve(.m, .p, .evr))
    assign("done", NULL, envir = .rxEsRereadWarned)
    expect_no_warning(rxSolve(.m, .p, .evr, rateAtDoseTime = TRUE))
  })
  # second and third order against central differences of the order below
  .base2 <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central"
  .ho <- function(extra, cs, p, ci = "linear", rate = 0, base = .base2, third = TRUE, ...) {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot") |>
        et(time = 6, amt = 160, cmt = "depot") |>
        et(c(1, 2, 2.5, 4, 6.5, 8, 12))
    )
    .ev$WT <- 70 + 5 * .ev$time
    .ev$id <- 1L
    if (rate != 0) {
      .ev$rate <- ifelse(.ev$evid == 1, rate, 0)
    }
    .ob <- .ev$time[.ev$evid == 0]
    .txt <- paste0(base, extra)
    .m1 <- rxode2(.txt, calcSens = cs)
    .m2 <- rxode2(.txt, calcSens = cs, calcSens2 = cs)
    .m3 <- rxode2(.txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
    .sl <- function(m, pp) {
      .s <- as.data.frame(rxSolve(
        m,
        pp,
        .ev,
        covsInterpolation = ci,
        atol = .tol,
        rtol = .tol,
        atolSens = .tol,
        rtolSens = .tol,
        ...
      ))
      .s[.s$time %in% .ob, ]
    }
    .nm <- function(...) {
      .a <- c(...)
      paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
    }
    .fd <- function(m, col, q) {
      .d <- function(h) {
        .a <- p
        .b <- p
        .a[q] <- .a[q] + h
        .b[q] <- .b[q] - h
        (.sl(m, .a)[[col]] - .sl(m, .b)[[col]]) / (2 * h)
      }
      (4 * .d(5e-4) - .d(1e-3)) / 3
    }
    .s2 <- .sl(.m2, p)
    .s3 <- .sl(.m3, p)
    for (.p in cs) {
      for (.q in cs) {
        .col <- .nm("central", .p, .q)
        if (!.col %in% names(.s2)) {
          next
        }
        .r <- .fd(.m1, .nm("central", .p), .q)
        expect_lt(max(abs(.s2[[.col]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col)
        for (.r3 in if (third) cs else character(0)) {
          .col3 <- .nm("central", .p, .q, .r3)
          if (!.col3 %in% names(.s3)) {
            next
          }
          .r <- .fd(.m2, .col, .r3)
          expect_lt(max(abs(.s3[[.col3]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col3)
        }
      }
    }
  }
  .p2 <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0.1, b = 1, tl = log(3))

  test_that("second and third order: f() reading a linearly interpolated covariate with a lag", {
    .ho("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", c("tka", "tf", "b", "tl"), .p2)
  })

  test_that("second and third order: f() and alag() both reading a linearly interpolated covariate", {
    .ho(
      "\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl + tw*WT/70)",
      c("tka", "tf", "b", "tl", "tw"),
      c(.p2, tw = 0.5)
    )
  })

  test_that("second and third order: f() of a modeled rate()/dur() dose reads the dose record", {
    .pd <- c(.p2, td = log(2.2))
    .cs <- c("tf", "b", "td")
    for (.ci in c("locf", "nocb")) {
      .ho("\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)", .cs, .pd, .ci, -2, durAtDoseTime = TRUE)
    }
    .ho(
      "\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)\nalag(depot) = exp(tl)",
      c(.cs, "tl"),
      .pd,
      "locf",
      -2,
      durAtDoseTime = TRUE
    )
    .ho(
      "\nf(depot) = exp(tf + b*WT/100)\nrate(depot) = exp(td)\nalag(depot) = exp(tl)",
      c(.cs, "tl"),
      c(.p2, td = log(150)),
      "nocb",
      -1,
      rateAtDoseTime = TRUE
    )
  })

  test_that("second order: the stop window's right-hand side reads the covariates of its time", {
    # nocb fills the stop record from the next valued record, not by time
    .ho(
      "\nf(depot) = exp(tf + b*WT/100)\ndur(depot) = exp(td)",
      c("tka", "tf", "b", "td"),
      c(.p2, td = log(2.2)),
      "nocb",
      -2,
      # third order: the stop window with a nocb covariate in the right-hand side is
      # off on main too, with or without f()
      third = FALSE,
      base = "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*(WT/70)*central",
      durAtDoseTime = TRUE
    )
  })

  test_that("second order with a spline covariate through the lag is refused, not wrong", {
    .cs <- c("tf", "b", "tl")
    .m2 <- rxode2(paste0(.base, "\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)"),
                  calcSens = .cs, calcSens2 = .cs)
    expect_error(
      suppressWarnings(rxSolve(.m2, .p, .ev, covsInterpolation = "spline")),
      "could not solve the system"
    )
    expect_no_warning(rxSolve(.m2, .p, .ev, covsInterpolation = "linear"))
  })
})
