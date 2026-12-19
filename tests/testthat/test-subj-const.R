rxTest({
  # The same model with and without the values computed once per subject
  # (#1726) must solve to identical output.
  .scBoth <- function(code, ...) {
    .on <- rxode2(code)
    .off <- withr::with_options(list(rxode2.subjConst = FALSE), rxode2(code))
    expect_true(grepl("_rxScGet", paste(readLines(rxC(.on)), collapse = "\n"), fixed = TRUE))
    expect_false(grepl("_rxScGet", paste(readLines(rxC(.off)), collapse = "\n"), fixed = TRUE))
    .s1 <- rxWithSeed(42, rxSolve(.on, ..., returnType = "data.frame"))
    .s0 <- rxWithSeed(42, rxSolve(.off, ..., returnType = "data.frame"))
    expect_identical(.s1, .s0)
    invisible(.s1)
  }
  .ev <- et(amt = 100, ii = 24, addl = 2) |>
    et(seq(0.5, 72, by = 2)) |>
    et(id = 1:6)
  .p <- data.frame(
    id = 1:6,
    lcl = log(2),
    lv = log(20),
    lka = log(1.1),
    eta.cl = seq(-0.3, 0.3, length.out = 6),
    eta.v = seq(0.2, -0.2, length.out = 6)
  )

  test_that("ODE and linCmt() models solve the same with subject-level values (#1726)", {
    .scBoth(
      "cl <- exp(lcl + eta.cl)
       v <- exp(lv + eta.v)
       ka <- exp(lka)
       d/dt(depot) <- -ka * depot
       d/dt(central) <- ka * depot - cl / v * central
       cp <- central / v",
      .ev,
      params = .p
    )
    .scBoth(
      "cl <- exp(lcl + eta.cl)
       v <- exp(lv + eta.v)
       cp <- linCmt()",
      .ev,
      params = .p
    )
  })

  test_that("covariates: constant per subject or time-varying (#1726)", {
    .code <- "if (wt > 70) {
         cl <- exp(lcl + eta.cl) * (wt / 70)^0.75
       } else {
         cl <- exp(lcl + eta.cl)
       }
       v <- exp(lv + eta.v) * wt / 70
       d/dt(central) <- -cl / v * central
       cp <- central / v"
    .d <- as.data.frame(.ev)
    # constant within each subject
    .d$wt <- 50 + 10 * .d$id
    .scBoth(.code, .d, params = .p)
    # time-varying within each subject, every interpolation
    .d$wt <- 50 + 10 * .d$id + .d$time / 4
    for (.i in c("locf", "nocb", "linear", "midpoint")) {
      .scBoth(.code, .d, params = .p, covsInterpolation = .i)
    }
  })

  test_that("without the covariate key a time-varying covariate runs per call (#1726)", {
    .code <- "cl <- exp(lcl + eta.cl) * (wt / 70)^0.75
       v <- exp(lv + eta.v) * wt / 70
       d/dt(central) <- -cl / v * central
       cp <- central / v"
    .d <- as.data.frame(.ev)
    .d$wt <- 50 + 10 * .d$id + .d$time / 4
    .nokey <- withr::with_options(list(rxode2.subjConstCovKey = FALSE), rxode2(.code))
    .off <- withr::with_options(list(rxode2.subjConst = FALSE), rxode2(.code))
    for (.i in c("locf", "nocb", "midpoint")) {
      expect_identical(
        rxSolve(.nokey, .d, params = .p, covsInterpolation = .i, returnType = "data.frame"),
        rxSolve(.off, .d, params = .p, covsInterpolation = .i, returnType = "data.frame")
      )
    }
  })

  test_that("models are enabled per solve; the enable function is registered (#1726)", {
    .a <- rxode2("cl <- exp(lcl + eta.cl)
       v <- exp(lv + eta.v)
       d/dt(central) <- -cl / v * central
       cp <- central / v")
    .none <- rxode2("d/dt(central) <- -t * central")
    .c <- paste(readLines(rxC(.a)), collapse = "\n")
    expect_match(.c, "subjConstEnable(int gen)", fixed = TRUE)
    expect_false(grepl("_rxScTag", .c, fixed = TRUE))
    expect_match(paste(readLines(rxC(.none)), collapse = "\n"), "subjConstEnable(int gen)", fixed = TRUE)
    expect_identical(.Call(`_rxode2_rxSubjConstEnable_`, rxModelVars(.a)$trans), 1L)
    expect_identical(.Call(`_rxode2_rxSubjConstEnable_`, rxModelVars(.none)$trans), 1L)
    # enabling another model on the solve does not change the solved one
    .ref <- rxSolve(.a, .ev, params = .p, returnType = "data.frame")
    .Call(`_rxode2_rxSubjConstEnable_`, rxModelVars(.none)$trans)
    expect_identical(rxSolve(.a, .ev, params = .p, returnType = "data.frame"), .ref)
  })

  test_that("alag(), steady state and time in the model (#1726)", {
    .scBoth(
      "cl <- exp(lcl + eta.cl)
       v <- exp(lv + eta.v)
       lag <- 0.5 * exp(eta.v)
       k <- cl / v * (1 + 0.01 * t)
       d/dt(central) <- -k * central
       alag(central) <- lag
       cp <- central / v",
      et(amt = 100, ii = 12, ss = 1) |> et(seq(0.5, 24, by = 1)) |> et(id = 1:6),
      params = .p
    )
  })

  test_that("a delay() pre-history reading a step covariate (#1726)", {
    # delay() calls _rxPast() from inside dydt(); its covariate reads must not
    # change the subject-level values dydt() still uses
    .d <- data.frame(
      id = rep(1:3, each = 13),
      time = rep(seq(0, 3, by = 0.25), 3),
      evid = 0
    )
    .d$wt <- 60 + 10 * .d$id + 20 * (.d$time >= 1.5)
    .scBoth(
      "k <- exp(lk) * wt / 70
       y(0) <- 1
       d/dt(y) <- -k * delay(y, 1)
       past(y, 1) <- exp(-k * t)",
      .d,
      params = c(lk = log(0.5)),
      covsInterpolation = "locf"
    )
  })

  test_that("residual draws and simulated subjects (#1726)", {
    .code <- "cl <- exp(lcl + eta.cl)
       v <- exp(lv + eta.v)
       e <- err
       d/dt(central) <- -cl / v * central
       cp <- central / v
       y <- cp * (1 + e)"
    .scBoth(
      .code,
      et(amt = 100) |> et(seq(1, 24, by = 1)),
      params = c(lcl = log(2), lv = log(20)),
      omega = lotri::lotri(eta.cl ~ 0.09, eta.v ~ 0.09),
      sigma = lotri::lotri(err ~ 0.01),
      nSub = 20,
      nStud = 2
    )
    .s <- .scBoth(
      .code,
      et(amt = 100) |> et(seq(1, 24, by = 1)),
      params = c(lcl = log(2), lv = log(20)),
      omega = lotri::lotri(eta.cl ~ 0.09, eta.v ~ 0.09),
      sigma = lotri::lotri(err ~ 0.01),
      nSub = 20,
      cores = 2
    )
    # the per-record residual draw is not frozen per subject
    expect_gt(length(unique(.s$e[.s$sim.id == 1])), 1L)
  })

  test_that("a user function's line is cached unless registered impure (#1726)", {
    suppressMessages(rxFun("scUsrS1726", "a", "double scUsrS1726(double a) {\n  return a * 2;\n}\n"))
    withr::defer(suppressWarnings(rxRmFun("scUsrS1726")))
    .code <- "cl <- scUsrS1726(exp(lcl + eta.cl))
       v <- exp(lv + eta.v)
       d/dt(central) <- -cl / v * central
       cp <- central / v"
    .s <- .scBoth(.code, .ev, params = .p)
    rxImpureFun("scUsrS1726")
    withr::defer(rxRmImpureFun("scUsrS1726"))
    .on <- rxode2(.code)
    .c <- paste(readLines(rxC(.on)), collapse = "\n")
    # cl is computed per call now; v is still cached
    expect_false(grepl("cl = _sc[", .c, fixed = TRUE))
    expect_true(grepl("v = _sc[", .c, fixed = TRUE))
    expect_identical(rxSolve(.on, .ev, params = .p, returnType = "data.frame"), .s)
  })

  test_that("a function loads only the cached values its slice keeps (#1726)", {
    .m <- rxode2("cl <- exp(lcl + eta.cl)
       x <- exp(lv + eta.v) * 2
       d/dt(central) <- -cl * central
       out <- x + central")
    .c <- paste(readLines(rxC(.m)), collapse = "\n")
    .fn <- function(name) {
      .i <- regexpr(paste0(name, "\\(int"), .c)
      .rest <- substring(.c, .i)
      substring(.rest, 1, regexpr("\n}\n", .rest))
    }
    .dydt <- .fn("dydt")
    .lhs <- .fn("calc_lhs")
    # dydt needs cl only; calc_lhs needs x
    expect_match(.dydt, "cl = _sc[", fixed = TRUE)
    expect_false(grepl("x = _sc[", .dydt, fixed = TRUE))
    expect_match(.lhs, "x = _sc[", fixed = TRUE)
    .s1 <- rxSolve(.m, .ev, params = .p, returnType = "data.frame")
    .off <- withr::with_options(
      list(rxode2.subjConst = FALSE),
      rxode2("cl <- exp(lcl + eta.cl)
       x <- exp(lv + eta.v) * 2
       d/dt(central) <- -cl * central
       out <- x + central")
    )
    expect_identical(.s1, rxSolve(.off, .ev, params = .p, returnType = "data.frame"))
  })
  test_that("a model exports the size of its block, for a caller that calls its dydt() itself", {
    .txt <- function(code) paste(readLines(rxC(rxode2(code))), collapse = "\n")
    expect_true(grepl(
      "subjConstSize\\(void\\) \\{\\s+return [1-9][0-9]*;",
      .txt("cl <- exp(lcl + eta.cl)\nd/dt(central) <- -cl * central")
    ))
    expect_true(grepl("subjConstSize(void) { return 0; }", .txt("d/dt(central) <- -0.1 * central"), fixed = TRUE))
  })
})
