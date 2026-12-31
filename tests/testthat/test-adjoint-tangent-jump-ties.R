# The jumps of the eta tangents at the dosing records (helper-adjoint-tangent-jump.R): doses, stops and observations at one time
rxTest({
  .t0 <- c("tcl", "tvm")
  .E <- c("eta.cl", "eta.F")
  .EL <- c(.E, "eta.lag")
  .FL <- c(.t0, "tF", "tlag", .EL)
  .m <- paste0(.tjOne, .tjF, .tjL)

  test_that("lagged doses into two compartments at one time, seen in the tangents of the other one", {
    .l2 <- "\nalag(depot) <- exp(tlag + eta.lag)\nalag(cent) <- exp(tlag + eta.lag)"
    .two <- et(amt = 100, cmt = "depot") |>
      et(amt = 60, time = 5, cmt = "depot") |>
      et(amt = 40, time = 5, cmt = "cent")
    .cs <- c("tka", .t0, "tlag", "eta.cl", "eta.lag")
    .tjExpect("two compartments", paste0(.tjOral, .l2), c("eta.cl", "eta.lag"), .cs, .tjEv(.two))
    # (with a multiply there too the forward second-order sensitivities are 3e-6 off: against differences)
    .mult <- et(.two, amt = 0.5, time = 5, cmt = "depot", evid = 6)
    .r <- .tjBoth(
      paste0(.tjOral, .l2),
      c("eta.cl", "eta.lag"),
      .cs,
      .tjEv(.mult),
      fd = TRUE,
      fwd2 = FALSE
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-8)
  })

  test_that("a start or stop within rounding of an observation counts on the side the solve puts it", {
    .lag <- exp(sum(.tjP[c("tlag", "eta.lag")]))
    .dur <- exp(sum(.tjP[c("tdur", "eta.d")]))
    for (.d in c(0, -1e-10, 1e-10, -5e-9, 5e-9)) {
      .o <- c(0.25, .lag + .d, 7.6)
      .e <- et(et(amt = 100, cmt = "cent", rate = 40), .o)
      .tjExpect(
        paste("start", .d),
        paste0(.tjOne, .tjL),
        c("eta.cl", "eta.lag"),
        c("tcl", "tlag", "eta.cl", "eta.lag"),
        .e,
        .o
      )
      .o <- c(0.25, 1.3, 2 + .dur + .d)
      .e <- et(et(amt = 100, cmt = "cent", rate = -2, time = 2), .o)
      .tjExpect(
        paste("stop", .d),
        paste0(.tjOne, .tjD),
        c("eta.cl", "eta.d"),
        c("tcl", "tdur", "eta.cl", "eta.d"),
        .e,
        .o
      )
    }
  })

  test_that("zero amounts and a bioavailability of zero", {
    .tjExpect("zero amount", .m, .EL, .FL, .tjEv(et(amt = 100, cmt = "cent") |> et(amt = 0, time = 5, cmt = "cent")))
    .p <- .tjP
    .p[c("tF", "eta.F")] <- 0
    .f0 <- paste0(.tjOne, "\nf(cent) <- tF + eta.F")
    .cs <- c(.t0, "tF", .E)
    .tjExpect("f = 0, duration", .f0, .E, .cs, .tjEv(et(amt = 100, cmt = "cent", dur = 2)), p = .p)
    .tjExpect("f = 0, bolus", .f0, .E, .cs, .tjEv(et(amt = 100, cmt = "cent")), p = .p)
  })

  test_that("the bioavailability of an infusion is read at its start, not at its stop", {
    # dx/db = 0 for f = 0.5 + b * t and an infusion that starts at 0
    .g <- do.call(
      rxSolveAdjointSeeded,
      c(
        list(
          "d/dt(x) <- -x\nf(x) <- 0.5 + b * t",
          et(amt = 144, cmt = "x", rate = 12) |> et(c(1, 6)) |> et(id = 1L),
          c(b = 0),
          "b",
          list(list(matrix(1, 2, 1)))
        ),
        .tjCtl
      )
    )
    expect_equal(as.integer(.g$ok), 1L)
    expect_equal(unname(.g$grad[[1]][1, ]), 0, tolerance = 1e-10)
  })

  test_that("an alag() with a covariate that changes between the start and the stop of an infusion", {
    .lw <- "\nalag(cent) = exp(tlag + eta.lag)*(1 + 0.05*WT)"
    .ev <- function(e) {
      .d <- as.data.frame(.tjEv(e))
      .d$WT <- ifelse(.d$time < 1, 6, 9)
      .d
    }
    .bol <- .ev(et(amt = 100, cmt = "cent"))
    .rate <- .ev(et(amt = 100, cmt = "cent", rate = 40))
    .dur <- .ev(et(amt = 100, cmt = "cent", dur = 2.5))
    .mod <- .ev(et(amt = 100, cmt = "cent", rate = -1))
    .csL <- c(.t0, "tlag", "eta.cl", "eta.lag")
    .cases <- list(
      # an f() next to a fixed rate: the solve then times the stop with the start's lag
      list("bolus", .tjF, .EL, .FL, .bol, c(FALSE, TRUE)),
      list("rate, f()", .tjF, .EL, .FL, .rate, c(FALSE, TRUE)),
      list("rate", "", c("eta.cl", "eta.lag"), .csL, .rate, c(FALSE, TRUE)),
      list("dur, f()", .tjF, .EL, .FL, .dur, c(FALSE, TRUE)),
      list("modeled rate", .tjR, c("eta.cl", "eta.lag"), .csL, .mod, c(FALSE, TRUE))
    )
    for (.c in .cases) {
      for (.rec in .c[[6]]) {
        .r <- .tjBoth(
          paste0(.tjOne, .c[[2]], .lw),
          .c[[3]],
          .c[[4]],
          .c[[5]],
          fd = TRUE,
          fwd2 = FALSE,
          doseAtRecord = .rec
        )
        expect_equal(as.integer(.r$ok), 1L, info = .c[[1]])
        .fd <- .r$fd
        if (.c[[1]] == "rate, f()" && !.rec) {
          # The solve times this stop with its start's lag, as with doseAtRecord: the same solution.  The differences are
          # those of forward tangents, which move it by the stop's own lag in an ordinary solve
          .t <- paste0(.tjOne, .c[[2]], .lw)
          .s <- lapply(c(FALSE, TRUE), function(.d) {
            .y <- .tjSolve(rxode2(.t), .tjP, .c[[5]], doseAtRecord = .d)
            .y[, rxModelVars(rxode2(.t))$state]
          })
          expect_equal(.s[[1]], .s[[2]], tolerance = 1e-10)
          .fd <- .tjBoth(.t, .c[[3]], .c[[4]], .c[[5]], fd = TRUE, fwd2 = FALSE, doseAtRecord = TRUE)$fd
        }
        expect_lt(.tjErr(.r$grad, .fd), 1e-7, label = paste(.c[[1]], .rec))
      }
    }
    # without an eta in the lag
    .r <- .tjBoth(
      paste0(.tjOne, .tjF, "\nalag(cent) = exp(tlag)*(1 + 0.05*WT)"),
      .E,
      c(.t0, "tF", "tlag", .E),
      .rate,
      fd = TRUE,
      fwd2 = FALSE
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_lt(.tjErr(.r$grad, .r$fd), 1e-7)
  })
})
