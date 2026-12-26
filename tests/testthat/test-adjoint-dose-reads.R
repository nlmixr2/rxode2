# Each dosing record has the reads the solve made for it: its own covariates, its own place in the dose history, and the
# infusions that run around it, whatever the size of the amounts
rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .drM <- c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")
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
    .adjExpect(.txt, .e, c(tka = 0.2, tcl = -1, tlag = -0.7))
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
      .adjExpect(paste0(.drEl, .f), .e, .p, c(.drM, "abs", "cvodesadj"), covsInterpolation = "locf")
      .adjExpect(paste0(.de, .f), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
      .f <- "f(cent) <- exp(tF)*(1 + 0.1*tad())"
      .adjExpect(paste0(.drEl, .f), .e, .p, c(.drM, "abs", "cvodesadj"), covsInterpolation = "locf")
      .adjExpect(paste0(.de, .f), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
    }
    # an infusion next to a bolus, with delay()
    .e <- .L[[1]]
    .e$dur <- ifelse(.e$amt == 40, 1, 0)
    .adjExpect(paste0(.de, "f(cent) <- exp(tF*WT)"), .e, .p, c("dop853s", "ros4s"), covsInterpolation = "locf")
  })

  test_that("a lagged dose that lands at the time of another record reads the covariate of the solve", {
    .txt <- paste0(.drEl, "f(cent) <- exp(tF*WT)\nalag(cent) <- 0.5\n")
    .e <- data.frame(
      time = c(0, 1, 1.5, 2, 2.25, 3, 4, 4.5, 6),
      evid = c(1, 0, 5, 0, 0, 1, 0, 0, 0),
      amt = c(28, 0, 8, 0, 0, 40, 0, 0, 0),
      rate = c(14, 0, 0, 0, 0, 20, 0, 0, 0),
      WT = c(1, 1.1, 1.2, 1.18, 1.26, 1.03, 0.85, 0.9, 0.94)
    )
    .e$cmt <- "cent"
    .e <- rbind(.e, data.frame(time = 5.5, evid = 1, amt = 30, rate = 0, WT = 1.3, cmt = "cent"))
    .e <- .e[order(.e$time), ]
    for (.i in c("locf", "nocb", "linear", "midpoint")) {
      .adjExpect(.txt, .e, c(tcl = -1, tF = -0.1), covsInterpolation = .i)
    }
  })

  test_that("a steady-state infusion reads f() with its record's covariate beside an observation of its time", {
    .txt <- paste0(.drEl, "f(cent) <- exp(tF*WT)\n")
    for (.s in 1:2) {
      for (.d in c(0, 1)) {
        .e <- data.frame(time = c(0, 1, 1, 0.4, 2, 4.5), evid = c(1, 1, 0, 0, 0, 0), amt = c(40, 27, 0, 0, 0, 0))
        .e$rate <- c(0, if (.d == 0) 27 else 0, 0, 0, 0, 0)
        .e$dur <- c(0, .d, 0, 0, 0, 0)
        .e$ss <- c(0, .s, 0, 0, 0, 0)
        .e$ii <- c(0, 3, 0, 0, 0, 0)
        .e$WT <- c(1.268, 1.268, 1.168, 1.1, 1.1, 1.1)
        .e$cmt <- "cent"
        .e <- .e[order(.e$time), ]
        .p <- c(tcl = 0.5, tF = -0.3)
        .adjExpect(.txt, .e, .p, .drM[1:2], fwd = TRUE, covsInterpolation = "nocb")
        .adjExpect(
          paste0(.txt, "alag(cent) <- exp(tlag)"),
          .e,
          c(.p, tlag = -0.7),
          .drM[1:2],
          fwd = TRUE,
          covsInterpolation = "nocb"
        )
      }
    }
  })

  test_that("a model time read by the equations of a steady state, also one before its dose (#3091)", {
    .b <- "\nd/dt(depot) <- -exp(tka)*depot
      d/dt(cent) <- exp(tka)*depot*(1 + (t > m1)) - exp(tcl)*cent"
    .p <- c(tka = 0.3, tcl = -2)
    for (.m in c("mtime(m1) <- -1", "mtime(m1) <- 1.7", "tl <- 1.7\nmtime(m1) <- tl")) {
      for (.s in 1:2) {
        .e <- et(amt = 100, cmt = "depot", ss = .s, ii = 12) |> et(c(1, 3, 5, 11))
        .adjExpect(paste0(.m, .b), .e, .p, .drM[1:2], fwd = TRUE)
      }
    }
  })

  test_that("a modifier that reads the time of another dose moves with that dose's lag", {
    .b <- "d/dt(depot) <- -exp(tka)*depot
      d/dt(cent) <- exp(tka)*depot - exp(tcl)*cent
      alag(depot) <- exp(tlag)\n"
    .e <- et(amt = 50, cmt = "depot") |>
      et(amt = 60, time = 3, cmt = "cent") |>
      et(amt = 40, time = 5, cmt = "cent", rate = 20) |>
      et(.drObs + 0.1)
    .p <- c(tka = 0.2, tcl = -1, tF = -0.3, tlag = -0.7)
    .adjExpect(paste0(.b, "f(cent) <- exp(tF - 0.02*tfirst())"), .e, .p, .drM[1:2], fwd = TRUE)
    .adjExpect(paste0(.b, "f(cent) <- exp(tF)*(1 + 0.05*tafd())"), .e, .p, .drM[1:2], fwd = TRUE)
    .e <- et(amt = 50, cmt = "depot") |> et(amt = 60, time = 3, cmt = "cent", rate = -1) |> et(.drObs + 0.1)
    .adjExpect(paste0(.b, "rate(cent) <- exp(3 + tF*tfirst0())"), .e, .p, .drM[1], rateAtDoseTime = TRUE)
  })

  test_that("equations that read the time have no constant steady state: refused, not wrong", {
    # an infusion as long as its interval; one that is longer has a periodic state and is served
    .b <- "d/dt(cent) <- -exp(tcl)*(1 + 0.3*sin(t))*cent - 0.5*cent + 0.2*per
      d/dt(per) <- 0.5*cent - 0.2*per
      alag(cent) <- exp(tlag)"
    .p <- c(tcl = 0.2, tlag = -0.5)
    .r <- lapply(c(38, 57), function(a) {
      .e <- et(time = 1, amt = a, cmt = "cent", rate = 9.5, ii = 4, ss = 1) |> et(c(1.2, 3, 7))
      suppressWarnings(rxSolveAdjointRk4(.b, .e, params = .p, calcSens = names(.p), method = "dop853s"))
    })
    expect_true(all(is.nan(.r[[1]]$rx__sens_cent_BY_tcl__)))
    expect_false(anyNA(.r[[2]]$rx__sens_cent_BY_tcl__))
  })

  test_that("a multiply at the time of an ss = 2 dose takes the state of the solve", {
    .txt <- "d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)\nf(cent) <- exp(tF)"
    .ss <- et(time = 3, amt = 95, cmt = "cent", ii = 3, ss = 2)
    .mu <- et(time = 3, amt = 1.57, evid = 6, cmt = "cent")
    for (.l in list(list(.ss, .mu), list(.mu, .ss))) {
      .e <- do.call(rbind, c(list(et(amt = 40, cmt = "cent")), .l)) |> et(c(1, 3, 4.5, 7))
      suppressWarnings(.adjExpect(.txt, .e, c(tcl = 0.5, tF = -0.3), .drM[1:2]))
    }
  })

  test_that("a constant steady-state infusion lands with another covariate than that of its record", {
    .txt <- "d/dt(cent) <- -exp(tcl)*WT*cent\nalag(cent) <- exp(tlag)*WT"
    .e <- data.frame(time = c(0, 0.2, 1, 2.5, 4), evid = c(1, 0, 0, 0, 0), amt = 0, rate = c(25, 0, 0, 0, 0))
    .e$ss <- c(1, 0, 0, 0, 0)
    .e$WT <- c(0.7, 0.75, 0.9, 1.1, 1.3)
    .e$cmt <- "cent"
    for (.i in c("locf", "linear")) {
      .adjExpect(.txt, .e, c(tcl = -1, tlag = -0.5), fwd = TRUE, covsInterpolation = .i)
    }
  })

  test_that("a compartment switched off before the start of a lagged steady-state infusion", {
    .b <- paste0(.drEl, "alag(cent) <- exp(tlag)\nf(cent) <- exp(tF)\n")
    .p <- c(tcl = -1, tlag = -0.5, tF = -0.3)
    .o <- function(e) e |> et(time = 5.2, evid = 2, cmt = "-cent") |> et(c(1, 5.1, 5.7, 6.33, 7, 8.2, 9.1, 12.3))
    .e <- function(...) .o(et(time = 5, amt = 81, cmt = "cent", ii = 4, ss = 1, ...))
    .adjExpect(paste0(.b, "rate(cent) <- exp(trate)"), .e(rate = -1), c(.p, trate = 3.4), .drM[1:2], fwd = TRUE)
    .adjExpect(paste0(.b, "dur(cent) <- exp(tdur)"), .e(rate = -2), c(.p, tdur = 1.8), .drM[1:2], fwd = TRUE)
    .adjExpect(.b, .e(rate = 30), .p, .drM[1:2], fwd = TRUE)
    .adjExpect(.b, .e(dur = 6), .p, .drM[1:2], fwd = TRUE)
  })

  test_that("the Jacobian at a moving stop has the covariates of the steps next to it", {
    .txt <- "cl <- exp(tcl)
      d/dt(cent) <- -cl*WT*cent*(1 + cent/90)
      d/dt(rx_as_cent_eta) <- -cl*WT*rx_as_cent_eta*(1 + 2*cent/90)
      f(cent) <- exp(tF + eta)"
    .o <- c(3.17, 4.71, 6.33, 7.67, 9.1, 12.3)
    # (the stops are at 7.48 and 8.2, in the data between 6.33 and 7.67)
    for (.r in c(24, 28)) {
      for (.i in c("linear", "locf")) {
        .e <- data.frame(id = 1, time = c(3.16, .o), evid = c(1, rep(0, 6)), amt = c(99, rep(0, 6)), cmt = "cent")
        .e$rate <- c(.r, rep(0, 6))
        .e$WT <- c(0.5, 1.5, 1.2, 0.7, 1, 1, 1)
        .p <- c(tcl = -1.9, tF = 0, eta = 0.2)
        .w <- matrix(c(rep(0, 6), 1, -1, 0.5, 2, 1, 1), 6)
        .m <- rxode2(.txt)
        .y <- function(p) {
          sum(.w * as.matrix(.adjFdSolve(.m, .e, p, covsInterpolation = .i)[, c("cent", "rx_as_cent_eta")]))
        }
        .ref <- .adjFdOf(.y, .p)
        for (.me in c("liblsodaadj", "dop853s", "ros4s", "radauiia5s")) {
          .g <- rxSolveAdjointSeeded(
            .txt,
            .e,
            .p,
            names(.p),
            list(list(.w)),
            method = .me,
            atol = 1e-10,
            rtol = 1e-10,
            covsInterpolation = .i
          )
          expect_lt(max(abs(.g$grad[[1]][1, ] - .ref)) / max(abs(.ref)), 1e-5, label = paste(.r, .i, .me))
        }
      }
    }
  })

  test_that("an f() with tad(<compartment>) reads the time of a dose, not the state", {
    .txt <- "d/dt(depot) <- -0.5*depot
      d/dt(cent) <- 0.5*depot - exp(tcl)*cent*(1 + cent/90)
      f(cent) <- exp(tF)*(1 + 0.05*tad(depot))
      alag(depot) <- exp(tlag)"
    .e <- et(amt = 60, cmt = "depot") |>
      et(time = 2, amt = 50, cmt = "cent") |>
      et(time = 4, amt = 40, cmt = "depot") |>
      et(time = 6, amt = 50, cmt = "cent") |>
      et(c(1, 3, 5, 7, 10))
    .adjExpect(.txt, .e, c(tcl = -1, tF = -0.3, tlag = -0.7), fwd = TRUE)
  })

  test_that("the f() of a lagged steady-state dose is read with the dose history of the solve", {
    .txt <- "d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)
      f(cent) <- exp(tF)*(1 + 0.1*tad())
      alag(cent) <- exp(tlag)"
    # (the bolus after the first one has itself in the history)
    for (.a in list(list(dur = 2), list(dur = 6), list(dur = 4), list(rate = 11), list(), list(ss = 2))) {
      .a <- modifyList(list(ss = 1), .a)
      .e <- et(time = 3, amt = 78, cmt = "cent") |>
        (\(e) do.call(et, c(list(e, time = 4, amt = 22, cmt = "cent", ii = 4), .a)))() |>
        et(c(1, 3.4, 4.3, 5.1, 6.33, 7.2, 8.2, 9.1, 12.3))
      # (the solve warns that the steady state did not converge)
      suppressWarnings(.adjExpect(.txt, .e, c(tcl = -1, tF = -0.3, tlag = -0.7)))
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
      .adjExpect(.txt, .e, c(tcl = -1, tlag = -0.7), c("dop853s", "ros4s", "abs", "cvodesadj"))
    }
  })

  test_that("an observation before a dose and a reset of one later time", {
    .e <- et(6) |>
      et(time = 6, amt = 92, cmt = "cent", rate = 40, ii = 4, ss = 1) |>
      et(time = 7, amt = 27, cmt = "cent") |>
      et(time = 7, evid = 3) |>
      et(9)
    suppressWarnings(
      .adjExpect("d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)\nf(cent) <- exp(tF)", .e, c(tcl = -1, tF = -0.3))
    )
    # a reset right after a steady-state dose: nothing is integrated in between
    .e <- et(1) |>
      et(time = 1, amt = 24, cmt = "cent", rate = 12, ii = 6, ss = 1) |>
      et(time = 1.5, evid = 3) |>
      et(3)
    suppressWarnings(
      .adjExpect("d/dt(cent) <- -exp(tcl)*cent*(1 + cent/90)\nf(cent) <- exp(tF)", .e, c(tcl = -1, tF = -0.3))
    )
  })
})
