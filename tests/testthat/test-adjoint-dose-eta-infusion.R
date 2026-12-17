rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in f() or alag() of an infusion (see helper-adjoint-dose-eta.R).
  test_that("an eta in the bioavailability of an infusion with a data duration", {
    .ev <- et(amt = 100, cmt = "cent", dur = 2) |>
      et(amt = 50, time = 6, cmt = "cent", dur = 3, addl = 1, ii = 8) |>
      et(c(0.5, 1, 2, 4, 6, 7, 8, 12, 14, 16, 24))
    .adjEtaCheck(
      .adjEtaInf,
      "eta.F",
      .ev,
      .adjEtaPInf,
      c("tcl", "tF", "eta.F"),
      c(0.5, 1, 2, 4, 6, 7, 8, 12, 14, 16, 24),
      kind = "infusion",
      multi = TRUE
    )
  })

  test_that("an eta in the bioavailability of an infusion with a modeled duration", {
    .base <- paste0(.adjEtaInf, "\ndur(cent) <- exp(tdur)")
    .t <- c(0.5, 1, 2, 4, 6, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .adjEtaCheck(.base, "eta.F", .ev, .adjEtaPInf, c("tcl", "tdur", "tF", "eta.F"), .t, kind = "infusion")
  })

  # an eta in a modeled rate() / dur(): the stop of the infusion moves with the eta, so the tangent's input is an infusion of the
  # same window (F R_k / R, or -F D_k / D) and the opposite bolus at the stop (the stop of its copy is translated with ii = -1)
  .infR <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    rate(cent) <- exp(trate + eta.r)
  "
  .infD <- "
    cl <- exp(tcl); v <- exp(tv)
    d/dt(cent) <- -cl / v * cent
    dur(cent) <- exp(tdur + eta.d)
  "
  .pR <- c(tcl = -1, tv = 1, trate = log(40), tdur = 0.2, eta.r = 0.2, eta.d = -0.1)
  test_that("an eta in the rate of a modeled-rate infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .adjEtaCheck(.infR, "eta.r", .ev, .pR, c("tcl", "tv", "trate", "eta.r"), .t, kind = "infusion", multi = TRUE)
    # the rate falling with the eta: the copy infuses R_k < 0
    .infRn <- sub("trate + eta.r", "trate - eta.r", .infR, fixed = TRUE)
    .adjEtaCheck(.infRn, "eta.r", .ev, .pR, c("tcl", "tv", "trate", "eta.r"), .t, kind = "infusion")
  })
  # the stop of a copy over its source's window moves with the source's rate(), read at the dose (#2510)
  test_that("an eta in f() of a modeled-rate infusion whose rate() reads time", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", time = 1, rate = -1) |> et(amt = 50, time = 6, cmt = "cent", rate = -1) |> et(.t)
    .b <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      f(cent) <- exp(tF + eta.F)
      rate(cent) <- exp(trate + eta.r) * (1 + 0.02 * t)
    "
    .p <- c(tcl = -1, tv = 1, tF = -0.3, trate = log(40), eta.F = 0.2, eta.r = 0.1)
    for (.d in list("eta.F", c("eta.F", "eta.r"))) {
      suppressWarnings(.adjEtaCheck(
        .b,
        .d,
        .ev,
        .p,
        c("tcl", "tF", "trate", .d),
        .t,
        kind = "infusion",
        rateAtDoseTime = TRUE,
        durAtDoseTime = TRUE
      ))
    }
  })
  test_that("an eta in the duration of a modeled-duration infusion", {
    .t <- c(0.5, 1, 2, 2.9, 4, 6.2, 7, 8, 12)
    .ev <- et(amt = 100, cmt = "cent", rate = -2) |> et(amt = 50, time = 6, cmt = "cent", rate = -2) |> et(.t)
    .adjEtaCheck(.infD, "eta.d", .ev, .pR, c("tcl", "tv", "tdur", "eta.d"), .t, kind = "infusion", multi = TRUE)
  })

  test_that("a table of an eta in the lag of a fixed infusion translated again keeps one bolus copy per record", {
    .base <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      alag(cent) <- exp(tlag + eta.lag)
    "
    .z <- .adjEtaZText(.base, "eta.lag", "infusion")$txt
    .m <- rxode2(.z)
    .e <- et(amt = 100, cmt = "cent", dur = 2) |> et(c(0.4, 3.1))
    .t1 <- etTrans(.e, .m)
    .t2 <- etTrans(as.data.frame(.t1), .m)
    expect_equal(nrow(.t2), nrow(.t1))
  })

  test_that("an eta in the lag of a fixed infusion: the tangent gets a bolus at the start and the opposite one at the stop", {
    .base <- "
      cl <- exp(tcl); v <- exp(tv)
      d/dt(cent) <- -cl / v * cent
      alag(cent) <- exp(tlag + eta.lag)
    "
    .p <- c(tcl = -1, tv = 1, tlag = -0.3, eta.lag = 0.1)
    .t <- c(0.4, 0.9, 1.3, 2.1, 3.3, 4.4, 6.2, 7.5, 9.3, 12.1)
    .ev <- et(amt = 100, cmt = "cent", dur = 2) |> et(amt = 50, time = 6, cmt = "cent", dur = 3) |> et(.t)
    .adjEtaCheck(.base, "eta.lag", .ev, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion", multi = TRUE)
    .ev2 <- et(amt = 100, cmt = "cent", rate = 40, ii = 8, addl = 1) |> et(.t)
    .adjEtaCheck(.base, "eta.lag", .ev2, .p, c("tcl", "tlag", "eta.lag"), .t, kind = "infusion")
  })
})
