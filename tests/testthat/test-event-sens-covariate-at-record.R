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
})
