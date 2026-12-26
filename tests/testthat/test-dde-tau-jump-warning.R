rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  .p <- .ddeTauP

  # The jump assumes the delay duration and the delayed state's f()/alag()
  # depend only on parameters (#2572); warn when they read time, a state or a
  # time-varying covariate.
  test_that("the jump warns when its inputs depend on time, states or covariates", {
    .ev <- .ddeTauDoseT0()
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
    # a reserved symengine name as the state
    expect_warning(
      rxSolve(
        rxode2("f(I) <- 1 / (1 + I)\nd/dt(I) <- -k * delay(I, tau)", calcSens = c("k", "tau")),
        et(amt = 10, cmt = "I") |> et(c(0.7, 2.4, 4.1)),
        params = .p
      ),
      paste0(.w, ".*state 'I'")
    )
    # no dose into the delayed state, so no jump
    expect_warning(
      rxSolve(
        rxode2(
          "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * delay(central, tau * (1 + 0.1 * t))",
          calcSens = c("k", "tau")
        ),
        et(amt = 10, cmt = "depot") |> et(c(0.7, 2.4, 4.1)) |> et(time = 1, evid = 2, cmt = "central"),
        params = c(.p, ka = 1)
      ),
      NA
    )
    .tauWt <- "d/dt(central) <- -k * delay(central, tau * exp(0.01 * WT))"
    expect_warning(.solve(.tauWt, .evCov), paste0(.w, ".*time-varying covariate 'WT'"))
    expect_warning(.solve(.tauWt, .evConst), NA)
    # covariates imported into an et() table
    .map <- .rxDelaySensJumpMap(rxode2(.tauWt, calcSens = c("k", "tau")), c("k", "tau"))
    expect_equal(
      .rxDelaySensJumpUnsupported(.map$jumpMap, .map$st, as.et(.evCov)),
      "time-varying covariate 'WT'"
    )
    # a dose written as evid 0 with an amt and no dv
    .dfObs <- data.frame(time = c(0, 0.7, 2.4), amt = c(10, NA, NA), evid = 0L, dv = c(NA, 1, 1), cmt = "central")
    .mT <- rxode2("d/dt(central) <- -k * delay(central, tau * (1 + 0.1 * t))", calcSens = c("k", "tau"))
    .mapT <- .rxDelaySensJumpMap(.mT, c("k", "tau"))
    expect_equal(.rxDelaySensJumpUnsupported(.mapT$jumpMap, .mapT$st, .dfObs), "time")
    .dfObs$dv[1] <- 1
    expect_equal(.rxDelaySensJumpUnsupported(.mapT$jumpMap, .mapT$st, .dfObs), character(0))
    # without evid, mdv is the event id: an amt on an mdv = 0 row is no dose
    .dfMdv <- data.frame(time = c(0, 0.7), amt = c(10, NA), mdv = c(0L, 0L), cmt = "central")
    expect_equal(.rxDelaySensJumpUnsupported(.mapT$jumpMap, .mapT$st, .dfMdv), character(0))
    .dfMdv$mdv[1] <- 1L
    expect_equal(.rxDelaySensJumpUnsupported(.mapT$jumpMap, .mapT$st, .dfMdv), "time")
    # an infusion leaves the delayed state continuous, so no jump
    expect_warning(
      .solve(
        "d/dt(central) <- -k * delay(central, tau * (1 + 0.1 * t))",
        et(amt = 10, rate = 5, cmt = "central") |> et(c(0.7, 2.4, 4.1))
      ),
      NA
    )
    expect_warning(
      .solve("d/dt(central) <- -k * delay(central, tau * exp(0.01 * first(WT)))", .evCov),
      NA
    )
    expect_warning(
      .solve("alag(central) <- 0.5 * exp(0.01 * WT)\nd/dt(central) <- -k * delay(central, tau)", .evCov),
      paste0(.w, ".*time-varying covariate 'WT'")
    )
  })

  test_that("the jump warning covers the second-order jump of a coupled dose", {
    .m2 <- rxode2(
      "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * delay(central, tau * (1 + 0.01 * t))",
      calcSens = c("k", "tau"),
      calcSens2 = c("k", "tau")
    )
    .ev <- et(amt = 10, cmt = "depot") |> et(c(0.7, 2.4, 4.1))
    expect_warning(
      rxSolve(.m2, .ev, params = c(.p, ka = 1)),
      "delay\\(\\) breaking point.*depend on time"
    )
  })

  test_that("a large second-order model keeps its first-order jump", {
    # its Jacobian-expanded text is longer than an environment name may be
    .txt2 <- "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * delay(central, tau * (1 + 0.01 * t))"
    .ev <- et(amt = 10, cmt = "central") |> et(c(0.7, 2.4, 4.1, 5.8))
    .pp <- c(.p, ka = 1)
    .m1 <- rxode2(.txt2, calcSens = c("k", "tau"))
    .m2 <- rxode2(.txt2, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .a <- suppressWarnings(as.data.frame(rxSolve(.m1, .ev, params = .pp)))$rx__sens_central_BY_tau__
    .b <- suppressWarnings(as.data.frame(rxSolve(.m2, .ev, params = .pp)))$rx__sens_central_BY_tau__
    expect_gt(max(abs(.a)), 1)
    expect_equal(.b, .a, tolerance = 1e-4)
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
    # a time-varying covariate too
    .mWt <- rxode2("d/dt(central) <- -k * delay(central, tau * exp(0.01 * WT))", calcSens = c("k", "tau"))
    .evWt <- as.data.frame(.ev)
    .evWt$WT <- seq(60, 80, length.out = nrow(.evWt))
    expect_equal(.count(rxSolve(.mWt, .evWt, params = .p, file = .f, chunkSize = 1)), 1L)
  })
})
