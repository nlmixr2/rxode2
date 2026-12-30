# alag() = 0.5 + th * eta at th = eta = 0: both first derivatives are 0, the mixed second one is 1.
rxTest({
  test_that("the second-order sensitivities have the mixed derivative of alag() when both first ones are zero", {
    .cs <- c("tcl", "th", "eta")
    .b <- "d/dt(cent) = -exp(tcl)*cent - cent/(5 + cent)\nalag(cent) = 0.5 + th*eta"
    .m1 <- rxode2(.b, calcSens = .cs)
    .m2 <- rxode2(.b, calcSens = .cs, calcSens2 = .cs)
    .t <- c(1, 4, 7, 9)
    .solve <- function(m, ev, th = 0, eta = 0) {
      .s <- rxSolve(m, c(tcl = -1, th = th, eta = eta), ev, atol = 1e-12, rtol = 1e-12)
      as.data.frame(.s)
    }
    .bol <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent")
    .evs <- list(
      bolus = .bol,
      infusion = et(amt = 100, cmt = "cent", rate = 40) |> et(amt = 60, time = 5, cmt = "cent", rate = 50),
      replace = et(.bol, amt = 10, time = 2, cmt = "cent", evid = 5),
      multiply = et(.bol, amt = 0.5, time = 2, cmt = "cent", evid = 6),
      `ss = 1` = et(amt = 60, cmt = "cent", ss = 1, ii = 12),
      `ss = 2` = et(amt = 100, cmt = "cent", ss = 1, ii = 12) |> et(amt = 60, time = 5, cmt = "cent", ss = 2, ii = 12),
      `ss = 2 infusion` = et(amt = 100, cmt = "cent", ss = 1, ii = 12) |>
        et(amt = 60, time = 5, cmt = "cent", rate = 40, ss = 2, ii = 12)
    )
    .h <- 1e-3
    for (.n in names(.evs)) {
      .ev <- et(.evs[[.n]], .t)
      .s2 <- .solve(.m2, .ev)
      .fd <- (.solve(.m1, .ev, th = .h)$rx__sens_cent_BY_eta__ - .solve(.m1, .ev, th = -.h)$rx__sens_cent_BY_eta__) /
        (2 * .h)
      expect_gt(max(abs(.fd)), 1)
      expect_equal(.s2$rx__sens_cent_BY_eta_BY_th__, .fd, tolerance = 1e-5, info = .n)
      expect_equal(.s2$rx__sens_cent_BY_th_BY_eta__, .fd, tolerance = 1e-5, info = .n)
    }
  })

  test_that("the same with a right-hand side that reads tad()", {
    .cs <- c("tcl", "th", "eta")
    # tad() is 0 at the dose itself, so the switch is `>= 0`: `> 0` would be false there, and the jump of the
    # sensitivities reads the right-hand side at the dose
    .b <- "ka <- 0.5\nif (tad() >= 0) ka <- 0.5 + 0.3*exp(-tad())\nd/dt(cent) = -ka*cent\nalag(cent) = 0.5 + th*eta + 0*tcl"
    .m2 <- rxode2(.b, calcSens = .cs, calcSens2 = .cs)
    .ev <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 5, cmt = "cent") |> et(c(1, 4, 7, 9))
    .f <- function(m, th, eta = 0) {
      as.data.frame(rxSolve(m, c(tcl = -1, th = th, eta = eta), .ev, atol = 1e-12, rtol = 1e-12))
    }
    # reference: the mixed difference of the state itself
    .h <- 1e-3
    .fd <- (.f(.m2, .h, .h)$cent - .f(.m2, .h, -.h)$cent - .f(.m2, -.h, .h)$cent + .f(.m2, -.h, -.h)$cent) /
      (4 * .h^2)
    expect_gt(max(abs(.fd)), 1)
    expect_equal(.f(.m2, 0)$rx__sens_cent_BY_eta_BY_th__, .fd, tolerance = 1e-5)
  })

  test_that("the same for an ss = 2 record its lag moves as a whole", {
    # with ssAtDoseTime = TRUE a lagged ss = 2 record is split at its data time and never needs esSS2LagFix()
    .cs <- c("tcl", "th", "eta")
    .b <- "d/dt(cent) = -exp(tcl)*cent - cent/(5 + cent)\nalag(cent) = 0.5 + th*eta"
    .m1 <- rxode2(.b, calcSens = .cs)
    .m2 <- rxode2(.b, calcSens = .cs, calcSens2 = .cs)
    .t <- c(1, 4, 6, 7, 9)
    .f <- function(m, ev, th) {
      as.data.frame(rxSolve(m, c(tcl = -1, th = th, eta = 0), ev, atol = 1e-12, rtol = 1e-12, ssAtDoseTime = FALSE))
    }
    .first <- et(amt = 100, cmt = "cent")
    .classic <- data.frame(
      time = c(0, 5, .t),
      evid = c(101, 120, 0 * .t),
      amt = c(100, 60, 0 * .t),
      ii = c(0, 12, 0 * .t)
    )
    .evs <- list(
      bolus = et(.first, amt = 60, time = 5, cmt = "cent", ss = 2, ii = 12) |> et(.t),
      infusion = et(.first, amt = 60, time = 5, cmt = "cent", rate = 40, ss = 2, ii = 12) |> et(.t),
      `classic evid = 120` = .classic[order(.classic$time), ]
    )
    for (.n in names(.evs)) {
      .ev <- .evs[[.n]]
      .s2 <- .f(.m2, .ev, 0)
      .fd <- (.f(.m1, .ev, 1e-3)$rx__sens_cent_BY_eta__ - .f(.m1, .ev, -1e-3)$rx__sens_cent_BY_eta__) / 2e-3
      expect_equal(.s2$rx__sens_cent_BY_eta_BY_th__, .fd, tolerance = 1e-5, info = .n)
      expect_equal(.s2$rx__sens_cent_BY_th_BY_eta__, .fd, tolerance = 1e-5, info = .n)
    }
  })
})
