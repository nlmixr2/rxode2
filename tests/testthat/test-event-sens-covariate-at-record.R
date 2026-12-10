rxTest({
  # Forward event sensitivities of f() read the covariates the way f() does
  # (at the time the dose arrives), not at the dose record: with a modeled
  # alag() and a covariate that changes between the record and the arrival,
  # d(f)/dp used the record's value.
  .base <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central"
  .ev <- data.frame(
    time = c(0, 1, 2, 2.5, 4, 5, 8, 12),
    evid = c(1, rep(0, 7)),
    amt = c(320, rep(0, 7)),
    cmt = c("depot", rep(NA, 7)),
    WT = c(70, 75, 80, 82.5, 90, 95, 100, 105),
    id = 1L
  )
  .tol <- 1e-13

  .check <- function(extra, p, cs, ci, tolAbs = 1e-6) {
    .txt <- paste0(.base, extra)
    .plain <- rxode2(.txt)
    .fwd <- rxode2(.txt, calcSens = cs)
    .ob <- .ev$time[.ev$evid == 0]
    .sl <- function(m, pp, ...) {
      .s <- as.data.frame(rxSolve(m, pp, .ev, covsInterpolation = ci, atol = .tol, rtol = .tol, ...))
      .s[.s$time %in% .ob, ]
    }
    .s <- .sl(.fwd, p, atolSens = .tol, rtolSens = .tol)
    for (.n in cs) {
      .d <- function(h) {
        .a <- p
        .b <- p
        .a[.n] <- .a[.n] + h
        .b[.n] <- .b[.n] - h
        (as.matrix(.sl(.plain, .a)[, c("depot", "central")]) -
          as.matrix(.sl(.plain, .b)[, c("depot", "central")])) /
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

  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 0.01, tl = log(3))

  test_that("d(f)/dp reads the covariates as f() does, with a lag", {
    for (.ci in c("locf", "nocb")) {
      .check("\nf(depot) = exp(tf + b*WT)\nalag(depot) = exp(tl)", .p, c("lka", "tf", "b", "tl"), .ci)
    }
    # linear interpolation: the covariate also moves with the arrival time,
    # which the lag sensitivity does not carry, so the tf and b columns only
    .check("\nf(depot) = exp(tf + b*WT)\nalag(depot) = exp(tl)", .p, c("tf", "b"), "linear")
  })

  test_that("f() and alag() both reading the covariate", {
    .p2 <- c(.p, tw = 0.1)
    .p2["tl"] <- log(3) - 0.1
    for (.ci in c("locf", "nocb")) {
      .check("\nf(depot) = exp(tf + b*WT)\nalag(depot) = exp(tl + tw*WT/70)", .p2, c("tf", "b", "tl", "tw"), .ci)
    }
  })

  test_that("f() reading the covariate without a lag stays right", {
    .check("\nf(depot) = exp(tf + b*WT)", .p, c("lka", "tf", "b"), "locf")
  })
  # second and third order against central differences of the order below: f() reads
  # the covariates at the arrival (dF, d2F and d3F, read as f() reads) while the rows
  # of a lag that reads a covariate keep the dose record's (d3F read as alag() reads)
  .base2 <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central"
  .ho <- function(extra, cs, p, ci = "locf") {
    .ev <- as.data.frame(
      et(amt = 320, cmt = "depot") |>
        et(time = 6, amt = 160, cmt = "depot") |>
        et(c(1, 2, 2.5, 4, 6.5, 8, 12))
    )
    .ev$WT <- 70 + 5 * .ev$time
    .ev$id <- 1L
    .ob <- .ev$time[.ev$evid == 0]
    .txt <- paste0(.base2, extra)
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
        rtolSens = .tol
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
    .n2 <- 0L
    .n3 <- 0L
    for (.st in c("depot", "central")) {
      for (.p in cs) {
        for (.q in cs) {
          .col <- .nm(.st, .p, .q)
          if (!.col %in% names(.s2)) {
            next
          }
          .n2 <- .n2 + 1L
          .r <- .fd(.m1, .nm(.st, .p), .q)
          expect_lt(max(abs(.s2[[.col]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col)
        }
      }
    }
    for (.p in cs) {
      for (.q in cs) {
        for (.r3 in cs) {
          .col <- .nm("central", .p, .q, .r3)
          if (!.col %in% names(.s3)) {
            next
          }
          .n3 <- .n3 + 1L
          .r <- .fd(.m2, .nm("central", .p, .q), .r3)
          expect_lt(max(abs(.s3[[.col]] - .r)) / max(abs(.r), 1e-8), 1e-6, label = .col)
        }
      }
    }
    # the column names matched: a mismatch would compare nothing
    expect_gt(.n2, 0L)
    expect_gt(.n3, 0L)
  }
  .p2 <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0.1, b = 1, tl = log(3), tw = 0.5)

  test_that("second and third order: f() reading a changing covariate with a lag", {
    for (.ci in c("locf", "nocb")) {
      .ho("\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)", c("tka", "tf", "b", "tl"), .p2, .ci)
    }
  })

  test_that("second and third order: a lag reading a changing covariate stays right", {
    for (.ci in c("locf", "nocb")) {
      .ho("\nalag(depot) = exp(tl + tw*WT/100)", c("tka", "tl", "tw"), .p2, .ci)
      .ho("\nf(depot) = exp(tf)\nalag(depot) = exp(tl + tw*WT/100)", c("tka", "tf", "tl", "tw"), .p2, .ci)
    }
  })

  test_that("doseAtRecord: d(f)/dp reads the dose record's covariates, as f() does", {
    .txt <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(central) = exp(tf + b*WT)
alag(central) = exp(tl)"
    .plain <- rxode2(.txt)
    .fwd <- rxode2(.txt, calcSens = c("tf", "b"))
    # a data duration, and a data rate (f() moves the stop)
    for (.k in c("dur", "rate")) {
      for (.dar in c(FALSE, TRUE)) {
        .evi <- .ev
        .evi$cmt[1] <- "central"
        .evi[[.k]] <- c(if (.k == "dur") 2 else 160, rep(0, 7))
        .ob <- setdiff(.evi$time[.evi$evid == 0], 5)
        .sl <- function(m, pp, ...) {
          .s <- as.data.frame(rxSolve(m, pp, .evi, doseAtRecord = .dar, atol = .tol, rtol = .tol, ...))
          .s[.s$time %in% .ob, ]
        }
        .s <- .sl(.fwd, .p, atolSens = .tol, rtolSens = .tol)
        for (.n in c("tf", "b")) {
          .d <- function(h) {
            .a <- .p
            .b <- .p
            .a[.n] <- .a[.n] + h
            .b[.n] <- .b[.n] - h
            (.sl(.plain, .a)$central - .sl(.plain, .b)$central) / (2 * h)
          }
          .ref <- (4 * .d(5e-4) - .d(1e-3)) / 3
          .fw <- .s[[paste0("rx__sens_central_BY_", .n, "__")]]
          expect_lt(max(abs(.fw - .ref)) / max(abs(.ref)), 1e-6, label = paste(.k, .n, .dar))
        }
      }
    }
  })

  test_that("a lagged modeled rate()/dur() infusion: d(f)/dp reads the start record, as f() does", {
    for (.k in c("dur", "rate")) {
      .txt <- paste0(
        "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT)
alag(depot) = exp(tl)\n",
        .k,
        "(depot) = exp(td)"
      )
      .evm <- .ev
      .evm$time[6] <- 4.5
      .evm$rate <- c(if (.k == "dur") -2 else -1, rep(0, 7))
      .pm <- c(.p, td = if (.k == "dur") log(2) else log(160))
      .plain <- rxode2(.txt)
      .fwd <- rxode2(.txt, calcSens = c("tf", "b"))
      .ob <- .evm$time[.evm$evid == 0]
      for (.dar in c(FALSE, TRUE)) {
        .sl <- function(m, pp, ...) {
          .s <- as.data.frame(rxSolve(m, pp, .evm, doseAtRecord = .dar, atol = .tol, rtol = .tol, ...))
          .s[.s$time %in% .ob, ]
        }
        .s <- .sl(.fwd, .pm, atolSens = .tol, rtolSens = .tol)
        for (.n in c("tf", "b")) {
          .d <- function(h) {
            .a <- .pm
            .b <- .pm
            .a[.n] <- .a[.n] + h
            .b[.n] <- .b[.n] - h
            (.sl(.plain, .a)$central - .sl(.plain, .b)$central) / (2 * h)
          }
          .ref <- (4 * .d(5e-4) - .d(1e-3)) / 3
          .fw <- .s[[paste0("rx__sens_central_BY_", .n, "__")]]
          expect_lt(max(abs(.fw - .ref)) / max(abs(.ref)), 1e-3, label = paste(.k, .n, .dar))
        }
      }
    }
  })

  test_that("third order: the rate() rows of d3F keep the dose record's covariates with a modeled f()", {
    # f(depot) = exp(tf) at tf = 0 is the model without f(): the rate() columns must agree
    .b3 <- "d/dt(depot) = -exp(tka)*depot
d/dt(central) = exp(tka)*depot - exp(tcl-tv)*central
alag(depot) = exp(tl)
rate(depot) = exp(tr + c*WT/100)"
    .ev3 <- as.data.frame(
      et(amt = 320, cmt = "depot", rate = -1) |>
        et(time = 6, amt = 160, cmt = "depot", rate = -1) |>
        et(c(1, 2, 2.5, 4, 6.5, 8, 12))
    )
    .ev3$WT <- 70 + 5 * .ev3$time
    .ev3$id <- 1L
    .pp <- c(tka = log(1.2), tcl = log(3), tv = log(30), tf = 0, tl = log(3), tr = log(100), c = 0.5)
    .cs <- c("tl", "tr", "c")
    .sv <- function(txt, cs) {
      .m <- rxode2(txt, calcSens = cs, calcSens2 = cs, calcSens3 = cs)
      as.data.frame(rxSolve(.m, .pp, .ev3, atol = 1e-12, rtol = 1e-12, atolSens = 1e-12, rtolSens = 1e-12))
    }
    .s0 <- .sv(.b3, .cs)
    .s1 <- .sv(paste0(.b3, "\nf(depot) = exp(tf)"), c(.cs, "tf"))
    .cols <- grep("^rx__sens_.*_BY_.*_BY_.*_BY_", names(.s0), value = TRUE)
    expect_true(length(.cols) > 0)
    for (.col in .cols) {
      expect_equal(.s1[[.col]], .s0[[.col]], tolerance = 1e-8, label = .col)
    }
  })
})
