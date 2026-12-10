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
})
