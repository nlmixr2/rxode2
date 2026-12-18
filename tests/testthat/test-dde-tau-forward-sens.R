rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A dose into a state read by delay(y, tau(p)) makes the forward sensitivity
  # jump by -(d f/d delay) * [y] * d tau/dp at t_dose + tau.  The jump must be
  # applied once, also when the solve recurses (here: after generating the
  # Jacobian the default method needs).
  .txt <- "d/dt(central) <- -k * delay(central, tau)"
  .p <- c(k = 0.3, tau = 2)
  # observations off the breaking points (t_dose + n*tau), where a central
  # difference straddles a kink
  .scen <- list(
    doseT0 = et(amt = 10, cmt = "central") |> et(c(0.7, 2.4, 4.1, 5.8, 7.5)),
    doseLater = et(amt = 10, cmt = "central", time = 1) |> et(c(1.7, 3.4, 5.1, 6.8, 8.5)),
    twoDoses = et(amt = 10, cmt = "central") |>
      et(amt = 5, cmt = "central", time = 3) |>
      et(c(0.7, 2.4, 4.1, 5.8, 7.5, 9.6, 11.6))
  )
  .fd <- function(ev) {
    .m <- rxode2(.txt)
    .h <- 1e-5
    .pu <- .p
    .pd <- .p
    .pu["tau"] <- .pu["tau"] + .h
    .pd["tau"] <- .pd["tau"] - .h
    (rxSolve(.m, ev, params = .pu, atol = 1e-12, rtol = 1e-12)$central -
      rxSolve(.m, ev, params = .pd, atol = 1e-12, rtol = 1e-12)$central) /
      (2 * .h)
  }

  test_that("the forward tau sensitivity applies the dose-induced jump once", {
    for (.nm in names(.scen)) {
      .ev <- .scen[[.nm]]
      .ref <- .fd(.ev)
      expect_gt(max(abs(.ref)), 2)
      for (.es in list(NULL, "fd", "jump")) {
        .m <- if (is.null(.es)) {
          rxode2(.txt, calcSens = c("k", "tau"))
        } else {
          rxode2(.txt, calcSens = c("k", "tau"), eventSens = .es)
        }
        .s <- as.data.frame(rxSolve(.m, .ev, params = .p, atol = 1e-10, rtol = 1e-10))
        # the finite difference itself is accurate to about 1e-5 here
        expect_lt(
          max(abs(.s$rx__sens_central_BY_tau__ - .ref)),
          1e-4,
          label = paste(.nm, if (is.null(.es)) "default" else .es)
        )
      }
    }
  })

  # The jump assumes the delay duration and the delayed state's f()/alag()
  # depend only on parameters (#2572); warn when they read time, a state or a
  # time-varying covariate.
  test_that("the jump warns when its inputs depend on time, states or covariates", {
    .ev <- .scen$doseT0
    .evCov <- as.data.frame(.ev)
    .evCov$WT <- seq(60, 80, length.out = nrow(.evCov))
    .evConst <- as.data.frame(.ev)
    .evConst$WT <- 70
    .solve <- function(txt, ev) {
      rxSolve(rxode2(txt, calcSens = c("k", "tau")), ev, params = .p)
    }
    .w <- "delay\\(\\) breaking point"
    expect_warning(.solve("d/dt(central) <- -k * delay(central, tau)", .ev), NA)
    expect_warning(
      .solve("d/dt(central) <- -k * delay(central, tau * (1 + 0.1 * t))", .ev),
      paste0(.w, ".*depend on time")
    )
    expect_warning(
      .solve("f(central) <- 1 / (1 + central)\nd/dt(central) <- -k * delay(central, tau)", .ev),
      paste0(.w, ".*state 'central'")
    )
    expect_warning(
      .solve("d/dt(central) <- -k * delay(central, tau * (1 + 0.01 * tad0()))", .ev),
      paste0(.w, ".*depend on time")
    )
    expect_warning(
      .solve("f(central) <- 1 + 0.01 * time\nd/dt(central) <- -k * delay(central, tau)", .ev),
      paste0(.w, ".*depend on time")
    )
    .tauWt <- "d/dt(central) <- -k * delay(central, tau * exp(0.01 * WT))"
    expect_warning(.solve(.tauWt, .evCov), paste0(.w, ".*time-varying covariate 'WT'"))
    expect_warning(.solve(.tauWt, .evConst), NA)
    expect_warning(
      .solve("alag(central) <- 0.5 * exp(0.01 * WT)\nd/dt(central) <- -k * delay(central, tau)", .evCov),
      paste0(.w, ".*time-varying covariate 'WT'")
    )
  })

  test_that("the jump warning is given once per solve, also when chunked", {
    .m <- rxode2("d/dt(central) <- -k * delay(central, tau * (1 + 0.1 * t))", calcSens = c("k", "tau"))
    .ev <- et(amt = 10, cmt = "central") |>
      et(c(0.7, 2.4, 4.1)) |>
      et(id = 1:3)
    .n <- 0L
    .count <- function(expr) {
      .n <<- 0L
      withCallingHandlers(expr, rxDelaySensJumpWarning = function(w) {
        .n <<- .n + 1L
        invokeRestart("muffleWarning")
      })
      .n
    }
    expect_equal(.count(rxSolve(.m, .ev, params = .p)), 1L)
    .f <- tempfile("rxDelayJump")
    on.exit(unlink(paste0(.f, "*")), add = TRUE)
    expect_equal(.count(rxSolve(.m, .ev, params = .p, file = .f, chunkSize = 1)), 1L)
  })
})
