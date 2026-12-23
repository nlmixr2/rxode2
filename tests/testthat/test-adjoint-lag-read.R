# The adjoint evaluates the derivative of an alag() as the solve read it for each record: which record, newind, time and
# dose history.  Reference: differences of the solution (the forward sensitivities guess the read in the same way)
rxTest({
  .p <- c(tcl = -1, tv = 1, tlag = -0.7)
  .cs <- c("tcl", "tlag")
  .obs <- seq(0.13, 24, 1.42)
  .methods <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  .mod <- function(lag, extra = "") {
    paste0(
      "cl <- exp(tcl); v <- exp(tv)\nalag(cent) <- ",
      lag,
      "\nd/dt(cent) <- -cl/v*cent - cent/(7+cent)",
      extra
    )
  }
  .doses <- function(amt, time, ...) {
    et(amt = amt[1], time = time[1], cmt = "cent", ...) |>
      et(amt = amt[2], time = time[2], cmt = "cent", ...)
  }
  .expectLag <- function(txt, ev, methods = .methods, wt = NULL, ...) {
    .ev <- as.data.frame(et(ev, .obs))
    .ev$id <- 1L
    if (!is.null(wt)) {
      .ev$WT <- wt(.ev$time)
    }
    .ctl <- list(atol = 1e-11, rtol = 1e-11, maxsteps = 500000L, ...)
    .m <- rxode2(txt)
    .st <- rxModelVars(.m)$state
    .w <- matrix(0, sum(.ev$evid == 0), length(.st))
    .w[, match("cent", .st)] <- 1
    .sum <- function(n, d) {
      .q <- .p
      .q[n] <- .q[n] + d
      sum(as.data.frame(do.call(rxSolve, c(list(.m, .q, .ev), .ctl)))$cent)
    }
    .h <- 1e-3
    .fd <- vapply(
      .cs,
      function(n) (.sum(n, -2 * .h) - 8 * .sum(n, -.h) + 8 * .sum(n, .h) - .sum(n, 2 * .h)) / (12 * .h),
      0
    )
    for (.me in methods) {
      .g <- do.call(rxSolveAdjointSeeded, c(list(txt, .ev, .p, .cs, list(list(.w)), method = .me), .ctl))
      expect_equal(as.integer(.g$ok), 1L, label = .me)
      expect_lt(max(abs(.g$grad[[1]][1, ] - .fd)) / max(abs(.fd)), 1e-6, label = .me)
    }
  }
  .wt <- function(t) 1 + t / 12

  test_that("an alag() reading the dose history: the history of the read that timed the dose", {
    skip_on_cran()
    for (.x in c("0.002*dose0()", "0.05*dosenum()")) {
      .lag <- paste0("exp(tlag + ", .x, ")")
      # the second dose is given before the first lands: both are timed with no dose in the history
      .expectLag(.mod(.lag), .doses(c(100, 100), c(1, 1.2)))
      .expectLag(.mod(.lag), .doses(c(100, 60), c(1, 1.2)))
      .expectLag(.mod(.lag), .doses(c(100, 60), c(1, 7)))
      # repeats whose data time is no record of the solve keep the lag of the sort
      .addl <- et(amt = 100, time = 1, cmt = "cent", addl = 2, ii = 6)
      .expectLag(.mod(.lag), .addl)
      .expectLag(.mod(.lag), .addl, addlKeepsCov = TRUE)
      .expectLag(.mod(.lag), .doses(c(100, 60), c(1, 7), rate = 40))
    }
  })

  test_that("an alag() reading the time of a dose that has a lag itself", {
    skip_on_cran()
    .expectLag(.mod("exp(tlag)*(1 + 0.05*tad0())"), .doses(c(100, 60), c(1, 7)))
    .expectLag(.mod("exp(tlag)*(1 + 0.02*tafd0())"), .doses(c(100, 60), c(1, 7)))
  })

  test_that("an alag() reading the dose history next to equations reading the dose clock", {
    skip_on_cran()
    .expectLag(
      .mod("exp(tlag + 0.002*dose0())", " - 0.05*cent*exp(-0.3*tad0())"),
      .doses(c(100, 60), c(1, 7)),
      methods = "liblsodaadj"
    )
  })

  test_that("a steady-state dose after a dose", {
    skip_on_cran()
    for (.ss in 1:2) {
      .ev <- et(amt = 100, time = 1, cmt = "cent") |> et(amt = 60, time = 10, ss = .ss, ii = 12, cmt = "cent")
      .expectLag(.mod("exp(tlag)*WT"), .ev, wt = .wt, ssAtol = 1e-12, ssRtol = 1e-12)
      # (the steady-state solve reads dosenum() with the dose counted, the sort without it)
      .expectLag(.mod("exp(tlag)*(1 + 0.1*dosenum())"), .ev, ssAtol = 1e-12, ssRtol = 1e-12)
      .inf <- et(amt = 100, time = 1, cmt = "cent") |>
        et(amt = 60, time = 10, rate = 25, ss = .ss, ii = 12, cmt = "cent")
      # (rate 25: at 30 the infusion stops 4e-4 after an observation, a kink within the difference step)
      .expectLag(.mod("exp(tlag)*WT"), .inf, methods = "liblsodaadj", wt = .wt, ssAtol = 1e-12, ssRtol = 1e-12)
    }
  })

  test_that("a start or a stop of a steady-state regimen at the very time of its record", {
    skip_on_cran()
    # ii = 4: a lag of whole intervals starts one there, lag + duration of whole intervals stops one
    for (.x in list(c(10, 2), c(6, 2), c(2, 2), c(8, 4), c(6, 4), c(2, 4), c(4, 4))) {
      .ev <- et(amt = 10 * .x[1], rate = 10, time = 1, cmt = "cent", ss = 1, ii = 4)
      .lag <- .mod(sprintf("%g*exp(tlag + 0.7)", .x[2]))
      .expectLag(.lag, .ev, ssAtol = 1e-13, ssRtol = 1e-13)
      .expectLag(.lag, et(.ev, time = 10, evid = 3), ssAtol = 1e-13, ssRtol = 1e-13)
    }
  })

  test_that("a compartment that is switched off after a steady-state dose", {
    skip_on_cran()
    # the period is replayed after the solve: with the on flags it was solved with, not those of the end
    for (.ss in 1:2) {
      for (.e in list(
        et(amt = 20, time = 1, cmt = "cent", ss = .ss, ii = 4),
        et(amt = 10, rate = 5, time = 1, cmt = "cent", ss = .ss, ii = 4),
        et(amt = 30, rate = 5, time = 1, cmt = "cent", ss = .ss, ii = 4)
      )) {
        .ev <- et(.e, time = 11, evid = 2, cmt = "-cent")
        .expectLag(.mod("exp(tlag)"), .ev, ssAtol = 1e-13, ssRtol = 1e-13)
      }
    }
    # a constant infusion, also as the first record of the subject
    for (.t in 0:1) {
      .ev <- et(amt = 0, rate = 5, time = .t, cmt = "cent", ss = 1) |> et(time = 11, evid = 2, cmt = "-cent")
      .expectLag(.mod("exp(tlag)"), .ev, ssAtol = 1e-13, ssRtol = 1e-13)
    }
  })

  test_that("two steady-state doses at one time", {
    skip_on_cran()
    for (.ss in list(c(1, 2), c(2, 2), c(2, 1))) {
      .ev <- et(amt = 60, time = 6, cmt = "cent", ss = .ss[1], ii = 12) |>
        et(amt = 30, time = 6, cmt = "cent", ss = .ss[2], ii = 8) |>
        et(amt = 20, time = 17, cmt = "cent")
      .expectLag(.mod("exp(tlag)"), .ev, ssAtol = 1e-12, ssRtol = 1e-12)
    }
  })

  test_that("doses into two compartments at one time", {
    skip_on_cran()
    .txt <- paste0(
      "cl <- exp(tcl); v <- exp(tv)\nalag(depot) <- exp(tlag + 0.002*dose0())\n",
      "alag(cent) <- 0.8*exp(tlag + 0.002*dose0())\nd/dt(depot) <- -0.9*depot\n",
      "d/dt(cent) <- 0.9*depot - cl/v*cent - cent/(7+cent)"
    )
    .ev <- et(amt = 100, time = 1, cmt = "depot") |>
      et(amt = 100, time = 1, cmt = "cent") |>
      et(amt = 70, time = 9, cmt = "depot")
    .expectLag(.txt, .ev)
  })

  test_that("an alag() reading newind, the time, or a nocb covariate of an addl dose", {
    skip_on_cran()
    .two <- .doses(c(100, 60), c(1, 7))
    .inf <- .doses(c(100, 60), c(1, 7), rate = 40)
    .expectLag(.mod("exp(tlag)*(1 + (newind == 2))"), .two)
    .expectLag(.mod("exp(tlag)*(1 + (newind == 2))"), .inf)
    .expectLag(.mod("exp(tlag)*(1 + 0.03*t)"), .two)
    .expectLag(.mod("exp(tlag)*(1 + 0.03*t)"), .inf)
    .expectLag(paste0("f(cent) <- 0.9\n", .mod("exp(tlag)*(1 + 0.03*t)")), .inf)
    .addl <- et(amt = 100, time = 1, cmt = "cent", addl = 2, ii = 6)
    .expectLag(.mod("exp(tlag)*WT"), .addl, wt = .wt, covsInterpolation = "nocb")
  })

  test_that("an alag() that compares the time, or reads the time and a covariate", {
    skip_on_cran()
    .expectLag(.mod("exp(tlag)*(1 + (t < 6))"), et(amt = 100, time = 0, cmt = "cent"))
    .expectLag(.mod("exp(tlag)*(1 + (t > 6))"), .doses(c(100, 60), c(0, 12)))
    .lag <- .mod("exp(tlag)*WT*(1 + t/12)")
    .rate <- .doses(c(100, 60), c(0, 12), rate = 40)
    .dur <- .doses(c(100, 60), c(0, 12), dur = 2)
    for (.f in c("", "f(cent) <- 0.9\n")) {
      for (.at in c(FALSE, TRUE)) {
        .expectLag(paste0(.f, .lag), .rate, wt = .wt, doseAtRecord = .at)
        .expectLag(paste0(.f, .lag), .dur, wt = .wt, doseAtRecord = .at)
      }
    }
  })

  # one model per case: gradient against differences (`refused`: no gradient, with a reason)
  .grad <- function(txt, ev, p, refused = FALSE, wt = NULL, ...) {
    .ev <- as.data.frame(ev)
    .ev$id <- 1L
    if (!is.null(wt)) {
      .ev$WT <- wt(.ev$time)
    }
    .ctl <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 20000L, ...)
    .m <- rxode2(txt)
    .st <- rxModelVars(.m)$state
    .w <- withr::with_seed(3, matrix(rnorm(sum(.ev$evid == 0) * length(.st)), ncol = length(.st)))
    .y <- function(n, d) {
      .q <- p
      .q[n] <- .q[n] + d
      sum(.w * as.matrix(as.data.frame(do.call(rxSolve, c(list(.m, .q, .ev), .ctl)))[, .st]))
    }
    .fd <- vapply(
      names(p),
      function(n) (.y(n, -2e-3) - 8 * .y(n, -1e-3) + 8 * .y(n, 1e-3) - .y(n, 2e-3)) / 12e-3,
      0
    )
    for (.me in .methods) {
      .g <- suppressWarnings(try(
        do.call(rxSolveAdjointSeeded, c(list(txt, .ev, p, names(p), list(list(.w)), method = .me), .ctl)),
        silent = TRUE
      ))
      if (refused) {
        expect_true(inherits(.g, "try-error") || !isTRUE(.g$ok[1] == 1), label = .me)
      } else {
        expect_equal(as.integer(.g$ok), 1L, label = .me)
        expect_lt(max(abs(.g$grad[[1]][1, ] - .fd)) / max(abs(.fd)), 1e-6, label = .me)
      }
    }
  }
  .one <- function(lag, extra = "") paste0("d/dt(cen) <- -k*cen\nalag(cen) <- ", lag, extra)

  test_that("resets at the time of a stop, and stops that a reset has cancelled", {
    skip_on_cran()
    .k <- c(k = 0.25)
    .inf <- et(amt = 30, rate = 10, cmt = "cen")
    .grad(.one("lg"), .inf |> et(time = 3.5, evid = 3) |> et(c(1, 4, 6)), c(.k, lg = 0.5))
    .twice <- .inf |> et(time = 1.5, evid = 3) |> et(time = 3.5, evid = 3) |> et(c(1, 2, 4))
    .grad(.one("lg", "\ncen(0) <- 1"), .twice, c(.k, lg = 0.5))
    .wt <- function(t) as.numeric(t < 2)
    .grad(.one("0.5+p*WT"), .inf |> et(time = 3.5, evid = 3) |> et(c(1, 3, 4.5)), c(.k, p = 0), wt = .wt)
    # a start and a stop that the steady-state solve pushed
    .two <- "d/dt(cen) <- -k*cen\nd/dt(oth) <- -0.3*oth\nalag(cen) <- lg"
    .ss <- et(amt = 60, rate = 10, ii = 4, ss = 1, cmt = "cen") |>
      et(amt = 5, cmt = "oth", time = 0.5) |>
      et(time = 0.5, evid = 3) |>
      et(c(0.25, 1.5, 3))
    .grad(.two, .ss, c(.k, lg = 4.5), tieOrder = "data")
    .ss <- et(amt = 104, rate = 10, ii = 4, ss = 1, time = 1, cmt = "cen") |>
      et(time = 7.9, evid = 3) |>
      et(c(2, 5, 8.5))
    .grad(.one("lg"), .ss, c(.k, lg = 0.5))
  })

  test_that("a lagged steady-state infusion: a lag that reads the time, an f() read at the landing", {
    skip_on_cran()
    .ev <- function(...) et(ii = 4, ss = 1, time = 1, cmt = "cen", ...) |> et(c(0.25, 1.25, 3.3))
    .p <- c(k = 0.25, p = 0)
    .grad(.one("2+p*t"), .ev(amt = 60, rate = 10), .p)
    # the derivative of f() is zero at the record and not where a fixed duration lands: no term, no wrong number
    .f <- .one("0.5", "\nf(cen) <- 1+p*(t-1)")
    .grad(.f, .ev(amt = 60, dur = 6), .p, refused = TRUE, doseAtRecord = FALSE)
    .grad(.f, .ev(amt = 60, dur = 6), .p, doseAtRecord = TRUE)
    # a start next to the record, on either side
    for (.l in c(4.00000003, 3.99999999)) {
      .grad(.one("lg"), .ev(amt = 20, rate = 10), c(k = 0.25, lg = .l))
    }
  })
})
