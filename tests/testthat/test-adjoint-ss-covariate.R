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
    ss6 = et(amt = 100, cmt = "depot") |> et(amt = 100, cmt = "depot", ii = 12, ss = 1, time = 6) |> et(.obs),
    # an interior continuous-infusion steady state (-J^{-1} df/dp at its dose record)
    cont6 = et(amt = 100, cmt = "depot") |> et(amt = 0, rate = 10, cmt = "central", ss = 1, time = 6) |> et(.obs)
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
          for (.m in c("dop853s", "liblsodaadj", "rk4s", "ros4s", "radauiia5s")) {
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

  # A full-interval ss = 2 infusion (dur = ii) added after a dose: its steady
  # state is a -J^{-1} df/dp solve read at the ss = 2 record
  test_that("discrete adjoint: a full-interval ss = 2 infusion reads the covariates at its dose record", {
    skip_on_cran()
    .ev <- as.data.frame(
      et(amt = 100, cmt = "depot") |>
        et(amt = 120, rate = 10, ii = 12, cmt = "central", ss = 2, time = 6) |>
        et(.obs[.obs < 18])
    )
    .ev$id <- 1L
    .ev$WT <- 70 * (1 + 0.05 * .ev$time)
    for (.ip in c("locf", "linear")) {
      .ref <- .adjFd(.txt, .ev, .p, covsInterpolation = .ip)
      .sc <- max(abs(unlist(.ref)))
      for (.m in c("dop853s", "rk4s", "ros4s", "radauiia5s")) {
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
            label = paste(.ip, .m, .cn)
          )
        }
      }
    }
  })

  # Two ss = 1 doses at the same time with different covariates: the second
  # sets the steady state, so the period is re-solved at its record
  test_that("discrete adjoint: co-timed ss doses read the covariates at the last dose record", {
    skip_on_cran()
    .ev <- data.frame(
      id = 1L,
      time = c(6, 6, 9, 12, 15, 18),
      amt = c(100, 50, 0, 0, 0, 0),
      evid = c(1, 1, 0, 0, 0, 0),
      cmt = c("depot", "depot", rep("central", 4)),
      ii = c(12, 12, 0, 0, 0, 0),
      ss = c(1, 1, 0, 0, 0, 0),
      WT = c(70, 140, 90, 95, 100, 105)
    )
    for (.ip in c("locf", "linear")) {
      .ref <- .adjFd(.txt, .ev, .p, covsInterpolation = .ip)
      .sc <- max(abs(unlist(.ref)))
      for (.m in c("dop853s", "liblsodaadj", "ros4s")) {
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
            label = paste(.ip, .m, .cn)
          )
        }
      }
    }
  })
})
