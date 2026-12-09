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
        for (.ci in c("locf", "nocb", "linear")) {
          do.call(
            .check,
            c(list(sprintf("\n%s(depot) = exp(tf + b*WT/100)", .kind), .p, c("tf", "b"), .ci, .evr), .args)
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
    assign("done", NULL, envir = rxode2:::.rxEsRereadWarned)
    expect_warning(rxSolve(.m, .p, .evr), "keep a modeled rate\\(\\) at the value read at the dose")
    expect_no_warning(rxSolve(.m, .p, .evr))
    assign("done", NULL, envir = rxode2:::.rxEsRereadWarned)
    expect_no_warning(rxSolve(.m, .p, .evr, rateAtDoseTime = TRUE))
  })
  test_that("second order with the covariate slope through the lag is refused, not wrong", {
    .txt <- paste0(.base, "\nf(depot) = exp(tf + b*WT/100)\nalag(depot) = exp(tl)")
    .cs <- c("tf", "b", "tl")
    .m2 <- rxode2(.txt, calcSens = .cs, calcSens2 = .cs)
    expect_error(
      suppressWarnings(rxSolve(.m2, .p, .ev, covsInterpolation = "linear")),
      "could not solve the system"
    )
    # a step covariate has no slope: it solves
    expect_no_warning(rxSolve(.m2, .p, .ev, covsInterpolation = "locf"))
  })
})
