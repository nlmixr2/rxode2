rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The kinds of dose that move no breaking-point jump of a delay()
  # sensitivity, or have none implemented (#2571)
  .ode <- .ddeJumpOde
  .pars <- .ddeJumpPars
  .par <- .ddeJumpPar
  .sens <- paste0("rx__sens_central_BY_", .par, "__")
  .obs <- .ddeJumpObs
  .classic <- .ddeJumpClassic
  .m0 <- rxode2(.ode)
  .m <- rxode2(.ode, calcSens = .par)
  .solve <- function(ev, mod = .m, pars = .pars) .ddeJumpSolve(ev, mod, pars)
  .ev <- et(amt = 100, time = 0, cmt = "depot") |>
    et(amt = 100, time = 5, cmt = "central") |>
    et(.obs)

  test_that("a table translated by etTrans() is solved as it is, with a warning (#2571)", {
    .cov <- as.data.frame(.ev)
    .cov$kd <- 0.05 # constant, so kept only in the class attribute
    .p <- .pars[names(.pars) != "kd"]
    .f <- function(ev) {
      as.data.frame(rxSolve(.m, events = ev, params = .p, method = "dop853", checkModeledRateDur = FALSE))
    }
    .tr <- etTrans(.cov, .m, checkModeledRateDur = FALSE)
    expect_warning(.s <- .f(.tr), class = "rxDelaySensJumpTranslated")
    expect_equal(.s$central, .f(.cov)$central, tolerance = 1e-4)
    # once per solve, also when the solve recurses for the Jacobian
    .n <- 0
    withCallingHandlers(
      .solve(etTrans(.ev, .m, checkModeledRateDur = FALSE)),
      rxDelaySensJumpTranslated = function(w) {
        .n <<- .n + 1
        invokeRestart("muffleWarning")
      }
    )
    expect_equal(.n, 1)
    # no dose into the delayed state
    .tr <- etTrans(et(amt = 100, time = 0, cmt = "depot") |> et(.obs), .m)
    expect_no_warning(.solve(.tr))
  })

  test_that("an infusion moves no delay() jump, and its sensitivities are exact (#2571)", {
    # y stays continuous, so no breaking-point jump is needed
    .evi <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 100, time = 5, cmt = "central", rate = -2) |>
      et(.obs)
    .s <- .solve(.evi)
    for (.i in seq_along(.par)) {
      .d <- function(h) {
        .pu <- .pd <- .pars
        .pu[.par[.i]] <- .pu[.par[.i]] + h
        .pd[.par[.i]] <- .pd[.par[.i]] - h
        (.solve(.evi, .m0, .pu)$central - .solve(.evi, .m0, .pd)$central) / (2 * h)
      }
      .fd <- (4 * .d(5e-4) - .d(1e-3)) / 3
      expect_lt(max(abs(.s[[.sens[.i]]] - .fd)) / max(abs(.fd)), 1e-4, label = .par[.i])
    }
  })

  test_that("sensitivities of a transitDose() model are refused (#2571)", {
    expect_error(rxode2(paste0("transitDose(central)\n", .ode), calcSens = "ltau"), "transitDose")
  })
})
