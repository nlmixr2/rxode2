# Each dosing record has the reads the solve made for it: its own covariates, its own place in the dose history, and the
# infusions that run around it, whatever the size of the amounts
rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .drM <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
  # adjoint (and `fwd`: forward) sensitivities against differences of the solve
  .drExpect <- function(txt, ev, p, me = .drM, fwd = FALSE, tol = 1e-6, ...) {
    .ref <- .adjFd(txt, ev, p, ...)
    .sc <- max(vapply(.ref, function(x) max(abs(x)), 0))
    .chk <- function(a, nm) {
      for (.n in names(.ref)) {
        expect_lt(max(abs(a[[.n]] - .ref[[.n]])) / .sc, tol, label = paste(nm, .n))
      }
    }
    for (.m in me) {
      .chk(
        rxSolveAdjointRk4(
          txt,
          ev,
          params = p,
          calcSens = names(p),
          method = .m,
          atol = 1e-10 * max(1, .sc / 100),
          rtol = 1e-10,
          ssAtol = 1e-12,
          ssRtol = 1e-12,
          maxSS = 5000,
          maxsteps = 500000L,
          ...
        ),
        .m
      )
    }
    if (fwd) {
      .chk(.adjFdSolve(rxode2(txt, calcSens = names(p)), ev, p, ...), "forward")
    }
  }
  .drObs <- c(1, 2.5, 3.4, 5, 8)
  .drEl <- "d/dt(cent) <- -exp(tcl)*cent\n"

  test_that("overlapping infusions of any size add up to the rate of the solve", {
    for (.a in c(1e-6, 1, 1e6)) {
      .e <- et(amt = .a, cmt = "cent", dur = 0.7) |>
        et(time = 0.3, amt = 0.6 * .a, cmt = "cent", dur = 1.1) |>
        et(.drObs)
      .g <- lapply(.drM[1:2], function(m) {
        rxSolveAdjointRk4(
          paste0(.drEl, "f(cent) <- exp(tF)"),
          .e,
          params = c(tcl = -1, tF = -0.2),
          calcSens = c("tcl", "tF"),
          method = m,
          atol = 1e-10 * .a,
          rtol = 1e-10
        )
      })
      # (d/d tF is the state itself)
      for (.x in .g) {
        expect_equal(.x$rx__sens_cent_BY_tF__ / .a, .x$cent / .a, tolerance = 1e-7)
      }
    }
  })

  test_that("an EVID 7 record switches its compartment on when it lands", {
    .txt <- "d/dt(depot) <- -exp(tka)*depot
      d/dt(cent) <- exp(tka)*depot - exp(tcl)*cent*(1 + cent/90)
      alag(cent) <- exp(tlag)"
    .e <- et(amt = 100, cmt = "depot") |>
      et(time = 1, evid = 2, cmt = "-cent") |>
      et(time = 1.5, amt = 30, evid = 7, cmt = "cent") |>
      et(c(1.2, 2.5, 4, 6))
    .drExpect(.txt, .e, c(tka = 0.2, tcl = -1, tlag = -0.7))
  })

  test_that("doses and observations of one time read their own covariates and dose history", {
    .rec <- function(...) {
      .d <- rbind(
        data.frame(time = 0, evid = 1, amt = 100, WT = 1),
        ...,
        data.frame(time = .drObs, evid = 0, amt = 0, WT = 1)
      )
      .d$cmt <- "cent"
      .d[order(.d$time), ]
    }
    .two <- function(ev, amt, t = 3) data.frame(time = t, evid = ev, amt = amt, WT = c(1.5, 0.8))
    .L <- list(
      .rec(.two(1, c(60, 40))),
      .rec(.two(c(1, 6), c(60, 0.5))),
      .rec(.two(c(6, 6), c(0.5, 0.8))),
      .rec(.two(c(5, 1), c(30, 60))),
      # an observation at the time of the record, with another covariate
      .rec(data.frame(time = 3, evid = 6, amt = 0.5, WT = 0.8), data.frame(time = 3, evid = 0, amt = 0, WT = 1.4)),
      # no step at all
      data.frame(time = 0, evid = c(1, 1, 6, 0), amt = c(60, 40, 0.5, 0), WT = c(1.5, 0.8, 1.2, 1), cmt = "cent")
    )
    .de <- "d/dt(cent) <- -exp(tcl)*cent - 0.2*delay(cent, 1.3)\n"
    .p <- c(tcl = -1, tF = -0.3)
    for (.e in .L) {
      .f <- "f(cent) <- exp(tF*WT)"
      .drExpect(paste0(.drEl, .f), .e, .p, c(.drM, "abs", "cvodesadj"), covsInterpolation = "locf")
      .drExpect(paste0(.de, .f), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
      .f <- "f(cent) <- exp(tF)*(1 + 0.1*tad())"
      .drExpect(paste0(.drEl, .f), .e, .p, c(.drM, "abs", "cvodesadj"), covsInterpolation = "locf")
      .drExpect(paste0(.de, .f), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
    }
    # an infusion next to a bolus, with delay()
    .e <- .L[[1]]
    .e$dur <- ifelse(.e$amt == 40, 1, 0)
    .drExpect(paste0(.de, "f(cent) <- exp(tF*WT)"), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
  })

  test_that("a compartment switched off before the start of a lagged steady-state infusion", {
    .b <- paste0(.drEl, "alag(cent) <- exp(tlag)\nf(cent) <- exp(tF)\n")
    .p <- c(tcl = -1, tlag = -0.5, tF = -0.3)
    .o <- function(e) e |> et(time = 5.2, evid = 2, cmt = "-cent") |> et(c(1, 5.1, 5.7, 6.33, 7, 8.2, 9.1, 12.3))
    .e <- function(...) .o(et(time = 5, amt = 81, cmt = "cent", ii = 4, ss = 1, ...))
    .drExpect(paste0(.b, "rate(cent) <- exp(trate)"), .e(rate = -1), c(.p, trate = 3.4), .drM[1:2], fwd = TRUE)
    .drExpect(paste0(.b, "dur(cent) <- exp(tdur)"), .e(rate = -2), c(.p, tdur = 1.8), .drM[1:2], fwd = TRUE)
    .drExpect(.b, .e(rate = 30), .p, .drM[1:2], fwd = TRUE)
    .drExpect(.b, .e(dur = 6), .p, .drM[1:2], fwd = TRUE)
  })

  test_that("the f() of a lagged steady-state infusion is read with the dose history before it", {
    .txt <- "d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)
      f(cent) <- exp(tF)*(1 + 0.1*tad())
      alag(cent) <- exp(tlag)"
    for (.a in list(list(dur = 2), list(dur = 6), list(dur = 4), list(rate = 11))) {
      .e <- et(time = 3, amt = 78, cmt = "cent") |>
        (\(e) do.call(et, c(list(e, time = 4, amt = 22, cmt = "cent", ii = 4, ss = 1), .a)))() |>
        et(c(1, 3.4, 4.3, 5.1, 6.33, 7.2, 8.2, 9.1, 12.3))
      # (the solve warns that the steady state did not converge)
      suppressWarnings(.drExpect(.txt, .e, c(tcl = -1, tF = -0.3, tlag = -0.7)))
    }
  })

  test_that("the delayed arrival of a lagged replace or multiply moves with its lag", {
    .txt <- "d/dt(cent) <- -exp(tcl)*cent - 0.2*delay(cent, 1.3)
      alag(cent) <- exp(tlag)"
    for (.v in list(c(5, 30), c(6, 0.5))) {
      .e <- data.frame(
        time = c(0, 3, .drObs),
        evid = c(1, .v[1], rep(0, 5)),
        amt = c(100, .v[2], rep(0, 5)),
        cmt = "cent"
      )
      .e <- .e[order(.e$time), ]
      .drExpect(.txt, .e, c(tcl = -1, tlag = -0.7), c("dop853s", "ros4s", "abs", "cvodesadj"))
    }
  })

  test_that("an observation before a dose and a reset of one later time", {
    .e <- et(6) |>
      et(time = 6, amt = 92, cmt = "cent", rate = 40, ii = 4, ss = 1) |>
      et(time = 7, amt = 27, cmt = "cent") |>
      et(time = 7, evid = 3) |>
      et(9)
    suppressWarnings(
      .drExpect("d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)\nf(cent) <- exp(tF)", .e, c(tcl = -1, tF = -0.3))
    )
    # a reset right after a steady-state dose: nothing is integrated in between
    .e <- et(1) |>
      et(time = 1, amt = 24, cmt = "cent", rate = 12, ii = 6, ss = 1) |>
      et(time = 1.5, evid = 3) |>
      et(3)
    suppressWarnings(
      .drExpect("d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)\nf(cent) <- exp(tF)", .e, c(tcl = -1, tF = -0.3))
    )
  })
})
