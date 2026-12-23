rxTest({
  test_that("a fixed-rate stop moved by f() reads alag() at its start record (#2933)", {
    skip_on_cran()
    .obs <- c(0.6, 1.5, 3, 5, 8)
    .ev <- as.data.frame(et(amt = 100, cmt = "cent", rate = 40) |> et(.obs))
    # the covariate differs between the start and the stop record
    .ev$WT <- ifelse(.ev$time < 1, 6, 9)
    .p <- c(tlag = -0.7, tcl = -1.2)
    .h <- 1e-4
    for (.lag in c(
      "exp(tlag) * (1 + 0.05 * WT)",
      "exp(tlag) * (1 + t / 12)",
      "exp(tlag) * (1 + 0.05 * WT) * (1 + t / 12)"
    )) {
      .txt <- paste0("alag(cent) <- ", .lag, "\nf(cent) <- 0.9\n", "d/dt(cent) <- -exp(tcl) * cent")
      .m <- rxode2(.txt)
      .s <- rxode2(.txt, calcSens = "tlag", calcSens2 = "tlag", eventSens = "jump")
      .solve <- function(model, p) {
        as.data.frame(rxSolve(model, p, .ev, method = "dop853", atol = 1e-12, rtol = 1e-12))
      }
      .y <- function(d) .solve(.m, .p + c(d, 0))$cent
      .g <- .solve(.s, .p)
      expect_equal(.g$rx__sens_cent_BY_tlag__, (.y(.h) - .y(-.h)) / (2 * .h), tolerance = 1e-6, info = .lag)
      expect_equal(
        .g$rx__sens_cent_BY_tlag_BY_tlag__,
        (.y(.h) - 2 * .y(0) + .y(-.h)) / .h^2,
        tolerance = 1e-4,
        info = .lag
      )
    }
  })

  test_that("a fixed-rate stop moved by f(), a covariate in alag() and another dose before it", {
    skip_on_cran()
    .obs <- c(0.25, 0.9, 1.3, 2.45, 3.1, 4.7, 6.31, 7.6, 9.1, 12.3)
    .ev <- as.data.frame(
      et(amt = 100, cmt = "center") |> et(amt = 80, rate = 35, time = 4, cmt = "center") |> et(.obs)
    )
    .ev$WT <- 65 + 3 * .ev$time
    .txt <- paste0(
      "f(center) <- exp(lf)\nalag(center) <- exp(lg) * (WT / 70)^0.7\nd/dt(depot) <- -1.3 * depot\n",
      "d/dt(center) <- 1.3 * depot - kel * center"
    )
    .m <- rxode2(.txt)
    .s <- rxode2(.txt, calcSens = "lg", eventSens = "jump")
    .p <- c(lf = -0.38, lg = -0.94, kel = 0.09)
    .h <- 1e-4
    for (.interp in c("locf", "nocb")) {
      .solve <- function(model, d) {
        as.data.frame(rxSolve(
          model,
          .p + c(0, d, 0),
          .ev,
          method = "dop853",
          atol = 1e-12,
          rtol = 1e-12,
          covsInterpolation = .interp
        ))
      }
      .fd <- (.solve(.m, .h)$center - .solve(.m, -.h)$center) / (2 * .h)
      expect_equal(.solve(.s, 0)$rx__sens_center_BY_lg__, .fd, tolerance = 1e-6, info = .interp)
    }
  })
})
