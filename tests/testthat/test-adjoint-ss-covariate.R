rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A steady-state solve reads the covariates at its dose record (ssTime), also
  # when a covariate changes inside the period.  The steady-state starting term
  # of the discrete adjoint must re-solve and differentiate that period on the
  # same clock, or the sensitivities after an ss = 1 dose read the covariates at
  # the period's own times.  Checked per column against Richardson finite
  # differences, for an ss dose at the first record (window start) and after an
  # earlier dose (interior), locf and linear covariates, constant and changing.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)*(WT/70)^wcl/exp(lv)*central"
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), wcl = 0.75)
  .obs <- c(1, 2, 4, 6, 8, 11, 13, 16, 24)
  .evs <- list(
    ss0 = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(.obs),
    ss6 = et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", ii = 12, ss = 1, time = 6) |> et(.obs)
  )
  .wt <- list(constant = function(t) rep(80, length(t)), changing = function(t) 70 * (1 + 0.05 * t))

  for (.wn in names(.wt)) {
    for (.ip in c("locf", "linear")) {
      test_that(paste("discrete adjoint: a steady state reads the covariates at its dose record,", .wn, .ip), {
        skip_on_cran()
        for (.en in names(.evs)) {
          .ev <- as.data.frame(.evs[[.en]])
          .ev$id <- 1L
          .ev$WT <- .wt[[.wn]](.ev$time)
          .ref <- .adjFd(.txt, .ev, .p, covsInterpolation = .ip)
          .sc <- max(abs(unlist(.ref)))
          # (the stiff drivers are checked with locf: with a linearly interpolated, changing
          # covariate they are 4e-4 off even without a steady state, a separate issue)
          .ms <- c("dop853s", "liblsodaadj", "rk4s")
          if (.ip == "locf") {
            .ms <- c(.ms, "ros4s", "radauiia5s")
          }
          for (.m in .ms) {
            .a <- rxSolveAdjointRk4(
              .txt,
              .ev,
              params = .p,
              calcSens = names(.p),
              method = .m,
              atol = 1e-10,
              rtol = 1e-10,
              ssAtol = 1e-13,
              ssRtol = 1e-13,
              maxSS = 50000,
              covsInterpolation = .ip
            )
            for (.cn in names(.ref)) {
              expect_lt(
                max(abs(.a[[.cn]] - .ref[[.cn]])) / max(abs(.ref[[.cn]]), 1e-3 * .sc),
                1e-6,
                label = paste(.en, .m, .cn)
              )
            }
          }
        }
      })
    }
  }

  test_that("discrete adjoint: a first-record steady state re-solves with the newind its ss solve saw", {
    skip_on_cran()
    .txtF <- "f(depot) = 1 + pf*(newind == 1)\nd/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl)/exp(lv)*central"
    .pF <- c(lka = log(1.2), lcl = log(3), lv = log(30), pf = 0.3)
    .ev <- as.data.frame(et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 2, 4, 8, 11, 16, 24)))
    .ev$id <- 1L
    .ref <- .adjFd(.txtF, .ev, .pF)
    .sc <- max(abs(unlist(.ref)))
    for (.m in c("dop853s", "liblsodaadj")) {
      .a <- rxSolveAdjointRk4(
        .txtF,
        .ev,
        params = .pF,
        calcSens = names(.pF),
        method = .m,
        atol = 1e-10,
        rtol = 1e-10,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 50000
      )
      for (.cn in names(.ref)) {
        expect_lt(
          max(abs(.a[[.cn]] - .ref[[.cn]])) / max(abs(.ref[[.cn]]), 1e-3 * .sc),
          1e-6,
          label = paste(.m, .cn)
        )
      }
    }
  })
})
