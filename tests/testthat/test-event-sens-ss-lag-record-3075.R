rxTest({
  # alag() reads wt; an evid=2 record at the lagged steady-state dose's time
  # carries another wt, which the solve does not read alag() with (#3075)
  test_that("alag() derivatives of a lagged ss dose read the dose record's covariates", {
    skip_on_cran()
    .mod <- "alag(central) = tl*wt/70\nrate(central) = tr\nd/dt(central) = -0.1*central"
    .m <- rxode2(.mod)
    .s <- rxode2(.mod, calcSens = "tl", calcSens2 = "tl")
    .rec <- function(time, wt, evid = 0, amt = 0, ss = 0, ii = 0, rate = 0) {
      data.frame(time, evid, amt, ss, ii, rate, cmt = 1, wt)
    }
    .obs <- .rec(c(11, 13, 17, 21, 26), 90)
    .solve <- function(model, d, tl) {
      .x <- rxSolve(
        model,
        c(tl = tl, tr = 100 / 3),
        d,
        covsInterpolation = "locf",
        method = "dop853",
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        addDosing = FALSE,
        returnType = "data.frame"
      )
      .x[.x$time %in% .obs$time, ]
    }
    for (.ss in 1:2) {
      .pre <- if (.ss == 2) .rec(0, 90, 1, 60)
      .dose <- .rec(10, 90, 1, 100, .ss, 12, -1)
      .other <- .rec(10, 50, 2)
      for (.d in list(rbind(.pre, .dose, .other, .obs), rbind(.pre, .other, .dose, .obs))) {
        .x <- .solve(.s, .d, 2)
        .h <- 1e-4
        expect_equal(
          .x$rx__sens_central_BY_tl__,
          (.solve(.m, .d, 2 + .h)$central - .solve(.m, .d, 2 - .h)$central) / (2 * .h),
          tolerance = 1e-5
        )
        expect_equal(
          .x$rx__sens_central_BY_tl_BY_tl__,
          (.solve(.s, .d, 2 + .h)$rx__sens_central_BY_tl__ -
            .solve(.s, .d, 2 - .h)$rx__sens_central_BY_tl__) /
            (2 * .h),
          tolerance = 1e-5
        )
      }
    }
  })
})
