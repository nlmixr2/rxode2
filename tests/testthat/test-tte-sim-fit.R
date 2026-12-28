rxTest({
  test_that("rxSolve() on a fit simulates its tte() endpoint (#3105)", {
    f <- function() {
      ini({
        lh <- log(0.05)
        beta <- -0.5
      })
      model({
        haz <- exp(lh + beta * trt)
        ev ~ tte(haz, maxEventNumber = 1)
      })
    }
    .ui <- rxUiDecompress(f())
    .d <- data.frame(id = rep(1:100, each = 2), time = c(0, 30), evid = 0, trt = rep(0:1, each = 2))
    # the parts of a nlmixr2 fit that rxSolve() reads
    .fit <- new.env(parent = emptyenv())
    .fit$env <- new.env(parent = emptyenv())
    .fit$finalUi <- .ui
    .fit$theta <- .ui$theta
    .fit$thetaLower <- .ui$thetaLower
    .fit$thetaUpper <- .ui$thetaUpper
    .fit$simulationModel <- .ui$simulationModel
    .fit$origData <- .d
    makeActiveBinding("rxControlWithVar", function() .fit$env$control, .fit)
    .solve <- function(method, object, ...) {
      withr::with_seed(3, {
        rxSetSeed(3)
        on.exit(rxSetSeed(-1))
        as.data.frame(suppressMessages(method(object, ...)))
      })
    }
    .cols <- c("id", "time", "sim", "rx_tteH_ev")
    .s0 <- .solve(rxSolve.rxUi, .ui, events = .d)
    expect_gt(sum(.s0$sim), 0)
    expect_equal(.solve(rxSolve.nlmixr2FitData, .fit, events = .d)[, .cols], .s0[, .cols])
    expect_equal(.solve(rxSolve.nlmixr2FitData, .fit, .d)[, .cols], .s0[, .cols])
    # without events the original data is used
    expect_equal(.solve(rxSolve.nlmixr2FitData, .fit)[, .cols], .s0[, .cols])
    # the configuration does not outlive the solve
    .after <- as.data.frame(rxSolve(.ui$simulationModel, params = .ui$theta, events = .d))
    expect_true(all(.after$sim == 0))
  })
})
