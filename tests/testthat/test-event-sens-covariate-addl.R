rxTest({
  # f() of a lagged dose and its addl repeats reads the covariates as the solve
  # does: imputed at the arrival (addlKeepsCov = FALSE) or the dose record's
  # (addlKeepsCov = TRUE), for every interpolation, with or without doseAtRecord
  # (which a bolus does not use); a linear/spline/pchip covariate moves with the
  # arrival, so the lag column carries its slope
  .ev <- data.frame(
    time = c(0, 1, 2, 2.5, 4, 5, 6.5, 8, 9.5, 12, 14),
    evid = c(1, rep(0, 10)),
    amt = c(320, rep(0, 10)),
    ii = c(4, rep(0, 10)),
    addl = c(2, rep(0, 10)),
    cmt = c("depot", rep(NA, 10)),
    id = 1L
  )
  .ev$WT <- .esCovWt(.ev$time)
  .ob <- .ev$time[.ev$evid == 0]
  .base <- "d/dt(depot) = -exp(lka)*depot
d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central
f(depot) = exp(tf + b*WT)\n"

  test_that("an addl bolus with a lag: f() read at the arrival or the dose record", {
    .txt <- paste0(.base, "alag(depot) = exp(tl)")
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 0.01, tl = log(3))
    # no observation at an arrival (3, 7, 11): the state has a kink there
    for (.akc in c(FALSE, TRUE)) {
      for (.ci in .esCovInterp) {
        for (.dar in c(FALSE, TRUE)) {
          .e <- .esCovFirst(
            .txt,
            .ev,
            .p,
            c("tf", "b", "tl"),
            .ob,
            addlKeepsCov = .akc,
            covsInterpolation = .ci,
            doseAtRecord = .dar
          )
          expect_lt(max(.e), 1e-5, label = paste("addlKeepsCov", .akc, .ci, "doseAtRecord", .dar))
        }
      }
    }
  })

  test_that("an addl bolus whose alag() reads the covariate too", {
    .txt <- paste0(.base, "alag(depot) = exp(tl + tw*WT/70)")
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 0.01, tl = log(3) - 0.1, tw = 0.1)
    for (.akc in c(FALSE, TRUE)) {
      for (.ci in .esCovInterp) {
        .e <- .esCovFirst(.txt, .ev, .p, c("tf", "b", "tl", "tw"), .ob, addlKeepsCov = .akc, covsInterpolation = .ci)
        expect_lt(max(.e), 1e-5, label = paste("addlKeepsCov", .akc, .ci))
      }
    }
  })
  test_that("THETA[n] in alag(), dotted names and a covariate named like a constant", {
    .lin <- function(txt, p, cs) {
      .esCovFirst(paste0(.base, txt), .ev, p, cs, .ob, covsInterpolation = "linear")
    }
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tf = 0.1, b = 0.01)
    expect_lt(max(.lin("alag(depot) = exp(THETA[1] + etal)", c(.p, etal = 0.1, `THETA[1]` = log(3)), "etal")), 1e-5)
    expect_lt(
      max(.esCovFirst(
        paste0(sub("b*WT)", "b*WT + eta.f)", .base, fixed = TRUE), "alag(depot) = exp(t.l)"),
        .ev,
        c(.p, eta.f = 0, t.l = log(3)),
        c("eta.f", "t.l"),
        .ob,
        covsInterpolation = "linear"
      )),
      1e-5
    )
    expect_lt(
      max(.esCovFirst(
        paste0(sub("b*WT)", "b*E)", .base, fixed = TRUE), "alag(depot) = exp(tl)"),
        transform(.ev, E = WT),
        c(.p, tl = log(3)),
        c("tf", "tl"),
        .ob,
        covsInterpolation = "linear"
      )),
      1e-5
    )
  })
})
