rxTest({
  .mod <- function(err, ini) {
    eval(str2lang(paste0(
      "function() {\n ini({\n k <- 0.1\n eta.k ~ 0.001\n s <- 20\n ",
      ini,
      "\n })\n model({\n d/dt(a) <- -k * exp(eta.k) * a\n cp <- a\n cp ~ ",
      err,
      "\n })\n}"
    )))
  }
  # M4 rows bound cp at 5
  .d <- data.frame(
    ID = rep(1:300, each = 4),
    TIME = 0:3,
    EVID = c(1, 0, 0, 0),
    AMT = c(30, 0, 0, 0),
    DV = c(30, 30, 30, 10),
    CENS = c(0, 0, 0, 1),
    LIMIT = c(NA, NA, NA, 5)
  )
  .solve <- function(mod, d = .d, ...) {
    rxSolve(mod, d, returnType = "data.frame", seed = 42, ...)
  }

  .err <- list(
    normal = c("add(s)", ""),
    t = c("add(s) + t(nu)", "nu <- 4"),
    cauchy = c("add(s) + cauchy()", ""),
    ar = c("add(s) + ar(r)", "r <- 0.5"),
    boxCox = c("add(s) + boxCox(lam)", "lam <- 0.5"),
    logit = c("logitNorm(s, 0, 100)", "")
  )
  for (.n in names(.err)) {
    test_that(paste("simulations respect LIMIT:", .n), {
      .m <- .mod(.err[[.n]][1], .err[[.n]][2])
      .s <- .solve(.m)
      .u <- .solve(.m, simBounds = FALSE)
      expect_true(all(is.finite(.s$sim) & .s$sim >= 5))
      expect_lt(min(.u$sim), 5)
      expect_equal(.s$ipredSim, .u$ipredSim)
      # data without LIMIT simulate as without bounds
      expect_identical(.solve(.m, .d[names(.d) != "LIMIT"])$sim, .u$sim)
    })
  }

  test_that("the bounded residual has the truncated distribution", {
    .u <- function(cdf, s) {
      .p <- cdf((5 - s$ipredSim) / 20)
      (cdf((s$sim - s$ipredSim) / 20) - .p) / (1 - .p)
    }
    .s <- .solve(.mod("add(s)", ""))
    expect_gt(stats::ks.test(.u(stats::pnorm, .s), "punif")$p.value, 0.001)
    .s <- .solve(.mod("add(s) + t(nu)", "nu <- 4"))
    expect_gt(stats::ks.test(.u(function(q) stats::pt(q, 4), .s), "punif")$p.value, 0.001)
  })

  test_that("rxTruncZ() is accurate far from the bounds", {
    .m <- rxode2("y = rxTruncZ(z, lo, hi, 0, 1, 1, 2, 0, 1, nu)")
    .z <- function(z, lo, hi, nu = 0) {
      rxSolve(.m, et(0), params = c(z = z, lo = lo, hi = hi, nu = nu), returnType = "data.frame")$y
    }
    expect_equal(.z(1.3, -Inf, Inf), 1.3)
    expect_equal(.z(1.3, NA, NA), 1.3)
    expect_equal(.z(9, -50, Inf), 9)
    expect_equal(.z(-9, -Inf, 50), -9)
    expect_equal(.z(0, 1, Inf), stats::qnorm(1 - stats::pnorm(-1) / 2))
    expect_equal(.z(0, 1, 2), stats::qnorm(mean(stats::pnorm(1:2))))
    expect_equal(.z(0, 1, 2, 4), stats::qt(mean(stats::pt(1:2, 4)), 4))
    # the probability beyond the bound underflows
    expect_equal(.z(0, 45, Inf), 45 + log(2) / 45, tolerance = 1e-5)
    expect_equal(.z(0, -Inf, -45), -45 - log(2) / 45, tolerance = 1e-5)
  })

  test_that("rxSimBounds() reads M2, M3 and M4 data", {
    .ui <- .mod("add(s)", "")()
    .b <- function(...) {
      .x <- .d
      .a <- list(...)
      .x[names(.a)] <- .a
      suppressWarnings(rxSimBounds(.ui, .x))
    }
    .none <- numeric(0)
    expect_equal(.b(), c(rx.simLower.cp = 5))
    # M3: a censored row without LIMIT
    expect_length(.b(LIMIT = NA_real_), 0)
    expect_length(rxSimBounds(.ui, .d[names(.d) != "LIMIT"]), 0)
    # right censored
    expect_equal(.b(CENS = -.d$CENS, LIMIT = ifelse(.d$CENS == 1, 50, NA)), c(rx.simUpper.cp = 50))
    # M2 on every observation, below or above DV
    expect_equal(.b(CENS = 0, LIMIT = 1), c(rx.simLower.cp = 1))
    expect_equal(.b(CENS = 0, LIMIT = 60), c(rx.simUpper.cp = 60))
    # M2 on some observations
    expect_length(.b(CENS = 0), 0)
    # a design without observed values
    expect_equal(.b(DV = NA_real_), c(rx.simLower.cp = 5))
    expect_equal(.b(DV = NA_real_, CENS = -.d$CENS), c(rx.simUpper.cp = 5))
    expect_equal(rxSimBounds(.ui, etTrans(.d, .ui$simulationModel)), c(rx.simLower.cp = 5))
  })

  test_that("bounds given as parameters are used, and win over LIMIT", {
    .m <- .mod("add(s)", "")
    .s <- .solve(.m, .d[names(.d) != "LIMIT"], params = c(rx.simLower.cp = 10, rx.simUpper.cp = 20))
    expect_true(all(.s$sim >= 10 & .s$sim <= 20))
    .s <- .solve(.m, params = c(rx.simLower.cp = 0))
    expect_true(all(.s$sim >= 0))
    expect_lt(min(.s$sim), 5)
    .s <- .solve(.m, params = data.frame(k = rep(c(0.1, 0.2), 150)))
    expect_true(all(.s$sim >= 5))
  })

  test_that("a prediction is not truncated", {
    .s <- .solve(.mod("add(s)", ""), omega = NA, sigma = NA)
    expect_equal(.s$sim, .s$ipredSim)
  })

  test_that("only the censored endpoint is bounded", {
    .two <- function() {
      ini({
        k <- 0.1
        eta.k ~ 0.001
        a.sd <- 20
        b.sd <- 20
      })
      model({
        d/dt(a) <- -k * exp(eta.k) * a
        cp <- a
        eff <- 10 + a
        cp ~ add(a.sd)
        eff ~ add(b.sd)
      })
    }
    .e <- .d[.d$EVID == 0, ]
    .e$CENS <- 0
    .e$LIMIT <- NA
    .x <- rbind(cbind(.d, DVID = "cp"), cbind(.e, DVID = "eff"))
    .x <- .x[order(.x$ID, .x$TIME, -.x$EVID), ]
    expect_equal(rxSimBounds(.two(), .x), c(rx.simLower.cp = 5))
    .s <- .solve(.two, .x)
    .eff <- .s$ipredSim == .s$eff
    expect_equal(sum(.eff), 900)
    expect_true(all(.s$sim[!.eff] >= 5))
    expect_lt(min(.s$sim[.eff]), 5)
  })

  test_that("only the simulation model has the bounds", {
    .ui <- .mod("add(s)", "")()
    expect_equal(rxModelVars(.ui$simulationModel)$optional, c("rx.simLower.cp", "rx.simUpper.cp"))
    expect_equal(rxModelVars(.ui$symengineModelNoPrune)$optional, character(0))
    expect_length(.ui$allCovs, 0)
  })

  test_that("rxControl() reads the options of the solve", {
    .m <- rxode2("d/dt(a) = -0.1*a; b = rxControl(simBounds); s = rxControl(maxsteps); n = rxControl(ssAtol)")
    .r <- rxSolve(.m, et(0:1), maxsteps = 1234L, returnType = "data.frame")
    expect_equal(.r$b, c(1, 1))
    expect_equal(.r$s, c(1234, 1234))
    .r <- rxSolve(.m, et(0:1), simBounds = FALSE)
    expect_equal(.r$b, c(0, 0))
    expect_false(any(grepl("rxControl", names(.r$params))))
    expect_equal(rxToSE("rxControl(simBounds)"), "rxControl(simBounds)")
    expect_equal(rxFromSE("rxControl(simBounds)"), "rxControl(simBounds)")
    expect_error(rxSolve(rxode2("b = rxControl(notAnOption)"), et(0)), "notAnOption")
    expect_error(suppressMessages(rxode2("b = rxControl(1)")))
    expect_error(suppressMessages(rxode2("rxControl.cores = 1; b = rxControl(cores)")))
    .u <- function() {
      model({
        cp <- a0 * rxControl(simBounds)
      })
    }
    expect_equal(.u()$allCovs, "a0")
  })

  test_that("one compiled model simulates with and without bounds", {
    .m <- .mod("add(s)", "")()$simulationModel
    .p <- c(k = 0.1, eta.k = 0, s = 20, rxerr.cp = -2, rx.simLower.cp = 5)
    .e <- .d[.d$ID == 1, 1:4]
    .f <- function(...) rxSolve(.m, params = .p, events = .e, returnType = "data.frame", ...)
    .s <- .f()
    .u <- .f(simBounds = FALSE)
    expect_true(all(.s$sim > 5))
    expect_equal(.u$sim, .u$ipredSim - 40)
  })

  test_that("a solved simulation model of a ui is bounded, without re-parsing messages", {
    .m <- .mod("add(s)", "")()$simulationIniModel
    expect_true(all(.solve(.m)$sim >= 5))
    expect_no_warning(.solve(.m, .d[names(.d) != "LIMIT"]))
  })

  test_that("only simulation models made from a model function read simBounds", {
    .ui <- .mod("add(s)", "")()
    .has <- function(m) any(grepl("rxControl(simBounds)", rxNorm(m), fixed = TRUE))
    expect_true(.has(.ui$simulationModel))
    expect_true(.has(.ui$simulationIniModel))
    expect_false(.has(.ui$symengineModelNoPrune))
    # LIMIT does nothing for a plain rxode2 model
    .m <- rxode2("d/dt(a) = -0.1*a; sim = a + err")
    .s <- rxSolve(.m, .d[.d$ID == 1, ], params = c(err = -100), returnType = "data.frame")
    expect_true(all(.s$sim < 5))
  })
})
