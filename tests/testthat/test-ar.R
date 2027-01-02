rxTest({
  # helper: pooled within-subject lag-k autocorrelation of a residual vector
  .arLagCor <- function(res, id, k = 1) {
    .prev <- ave(res, id, FUN = function(x) c(rep(NA, k), head(x, -k)))
    .ok <- !is.na(.prev)
    cor(res[.ok], .prev[.ok])
  }

  test_that("ar() parses and stores per-endpoint information", {
    .estCor <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 0.5; ar1.cor <- 0.5})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    ui <- rxode2(.estCor)
    # estimated correlation lives in iniDf (err == "ar"); there is no $predDf
    # ar column (it must never be added -- reverse dependencies rely on the
    # $predDf schema)
    expect_false("ar" %in% colnames(ui$predDf))
    .w <- which(ui$iniDf$name == "ar1.cor")
    expect_equal(ui$iniDf$err[.w], "ar")
    expect_equal(ui$iniDf$condition[.w], "cp")
    expect_equal(ui$iniDf$lower[.w], 0)
    expect_equal(ui$iniDf$upper[.w], 1)

    # a numeric literal correlation becomes an auto-generated FIX parameter in
    # the $iniDf (rx.<endpoint>.ar), not a $predDf entry
    .litCor <- function() {
      ini({tcl <- log(1); add.sd <- 0.5})
      model({cl <- exp(tcl); cp <- cl; cp ~ add(add.sd) + ar(0.5)})
    }
    .lit <- rxode2(.litCor)
    expect_false("ar" %in% colnames(.lit$predDf))
    .wl <- which(.lit$iniDf$name == "rx.cp.ar")
    expect_equal(length(.wl), 1L)
    expect_true(.lit$iniDf$fix[.wl])
    expect_equal(.lit$iniDf$est[.wl], 0.5)
    expect_equal(.lit$iniDf$err[.wl], "ar")
    expect_equal(.lit$iniDf$condition[.wl], "cp")

    # numeric literals in other error functions (add()/prop()) are likewise
    # turned into FIX $iniDf params (rx.<endpoint>.<func>) rather than being
    # silently dropped
    .litAddProp <- function() {
      ini({tcl <- log(1)})
      model({cl <- exp(tcl); cp <- cl; cp ~ add(0.7) + prop(0.1)})
    }
    .lap <- rxode2(.litAddProp)
    .wa <- which(.lap$iniDf$name == "rx.cp.add")
    expect_equal(length(.wa), 1L)
    expect_true(.lap$iniDf$fix[.wa])
    expect_equal(.lap$iniDf$est[.wa], 0.7)
    expect_equal(.lap$iniDf$err[.wa], "add")
    expect_equal(.lap$iniDf$condition[.wa], "cp")
    expect_equal(.lap$iniDf$lower[.wa], 0)
    .wp <- which(.lap$iniDf$name == "rx.cp.prop")
    expect_equal(length(.wp), 1L)
    expect_true(.lap$iniDf$fix[.wp])
    expect_equal(.lap$iniDf$est[.wp], 0.1)
    expect_equal(.lap$iniDf$err[.wp], "prop")
    expect_equal(.lap$iniDf$condition[.wp], "cp")

    # multi-argument error functions (pow(alpha, exponent)): a literal in a
    # non-first argument is fixed into $iniDf and named after its `err` spec
    # (rx.<endpoint>.<func><argno>), keeping an estimated first argument
    .litPow <- function() {
      ini({tcl <- log(1); pw <- 0.5})
      model({cl <- exp(tcl); cp <- cl; cp ~ pow(pw, 1.5)})
    }
    .lp <- rxode2(.litPow)
    # the estimated first argument stays a normal parameter
    .we <- which(.lp$iniDf$name == "pw")
    expect_equal(length(.we), 1L)
    expect_false(.lp$iniDf$fix[.we])
    expect_equal(.lp$iniDf$err[.we], "pow")
    # the literal exponent becomes a FIX param named rx.cp.pow2 (err == "pow2")
    .wpow2 <- which(.lp$iniDf$name == "rx.cp.pow2")
    expect_equal(length(.wpow2), 1L)
    expect_true(.lp$iniDf$fix[.wpow2])
    expect_equal(.lp$iniDf$est[.wpow2], 1.5)
    expect_equal(.lp$iniDf$err[.wpow2], "pow2")
    expect_equal(.lp$iniDf$condition[.wpow2], "cp")

    # both pow() arguments literal: distinct names keyed to their err specs
    # (rx.cp.pow / rx.cp.pow2), no collision on the bare function name
    .litPow2 <- function() {
      ini({tcl <- log(1)})
      model({cl <- exp(tcl); cp <- cl; cp ~ pow(1.5, 2)})
    }
    .lp2 <- rxode2(.litPow2)
    .wp1 <- which(.lp2$iniDf$name == "rx.cp.pow")
    .wp2 <- which(.lp2$iniDf$name == "rx.cp.pow2")
    expect_equal(length(.wp1), 1L)
    expect_equal(length(.wp2), 1L)
    expect_equal(.lp2$iniDf$est[.wp1], 1.5)
    expect_equal(.lp2$iniDf$est[.wp2], 2)
    expect_equal(.lp2$iniDf$err[.wp1], "pow")
    expect_equal(.lp2$iniDf$err[.wp2], "pow2")
    expect_true(all(.lp2$iniDf$fix[c(.wp1, .wp2)]))

    # a modeled correlation (a calculated model variable) is neither a parameter
    # nor a $predDf column; it is recovered from the endpoint error expression
    .modCor <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 0.5; tcor <- 0.3})
      model({
        cl <- exp(tcl); v <- exp(tv); corv <- expit(tcor)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        cp ~ add(add.sd) + ar(corv)
      })
    }
    .mod <- rxode2(.modCor)
    expect_false("ar" %in% colnames(.mod$predDf))
    expect_false("corv" %in% .mod$iniDf$name)
    expect_true(rxHasAr(.mod))
  })

  test_that("ar() works with a variety of transformably-normal error models", {
    # each case pairs an ini block (only the params it uses) with an rhs
    .cases <- list(
      c("add.sd <- 0.5; prop.sd <- 0.1; ar1.cor <- 0.4", "add(add.sd) + prop(prop.sd) + ar(ar1.cor)"),
      c("add.sd <- 0.5; ar1.cor <- 0.4", "lnorm(add.sd) + ar(ar1.cor)"),
      c("add.sd <- 0.5; df <- 5; lam <- 0.5; ar1.cor <- 0.4", "add(add.sd) + dt(df) + yeoJohnson(lam) + ar(ar1.cor)"),
      c("add.sd <- 0.5; lam <- 0.5; ar1.cor <- 0.4", "add(add.sd) + boxCox(lam) + ar(ar1.cor)"),
      c("ar1.cor <- 0.4", "cauchy() + ar(ar1.cor)")
    )
    for (.case in .cases) {
      .txt <- paste0(
        "function() {\n",
        "  ini({tcl <- log(1); tv <- log(10); ",
        .case[1],
        "})\n",
        "  model({\n",
        "    cl <- exp(tcl); v <- exp(tv)\n",
        "    d/dt(central) <- -cl / v * central\n",
        "    cp <- central / v\n",
        "    cp ~ ",
        .case[2],
        "\n",
        "  })\n}"
      )
      .f <- eval(parse(text = .txt))
      expect_error(rxode2(.f), NA)
    }
  })

  test_that("ar() rejects invalid usage", {
    # ar alone (no normal error term)
    .arAlone <- function() {
      ini({tcl <- log(1); ar1.cor <- 0.5})
      model({cl <- exp(tcl); cp <- cl; cp ~ ar(ar1.cor)})
    }
    expect_error(rxode2(.arAlone))

    # ar twice on one endpoint
    .arTwice <- function() {
      ini({tcl <- log(1); add.sd <- 0.5; c1 <- 0.5; c2 <- 0.3})
      model({cl <- exp(tcl); cp <- cl; cp ~ add(add.sd) + ar(c1) + ar(c2)})
    }
    expect_error(rxode2(.arTwice))

    # ar with a generalized-likelihood distribution
    .arPois <- function() {
      ini({tcl <- log(1); ar1.cor <- 0.5})
      model({cl <- exp(tcl); cp <- cl; cp ~ pois(cp) + ar(ar1.cor)})
    }
    expect_error(rxode2(.arPois))

    # out-of-range numeric literal
    .arBadLit <- function() {
      ini({tcl <- log(1); add.sd <- 0.5})
      model({cl <- exp(tcl); cp <- cl; cp ~ add(add.sd) + ar(1.5)})
    }
    expect_error(rxode2(.arBadLit))
  })

  test_that("ar() generates lag0()-based simulation lines", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 0.5; ar1.cor <- 0.8})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    .txt <- vapply(rxCombineErrorLines(rxode2(.f)), deparse1, character(1))
    .all <- paste(.txt, collapse = "\n")
    # the self-referential AR(1) residual recurrence via lag0(), mirroring the
    # estimation likelihood (previous residual/time via lag0(),
    # seen-an-observation flag)
    expect_true(grepl("rx.arRes.cp", .all, fixed = TRUE))
    expect_true(grepl("lag0(rx.arRes.cp, 1)", .all, fixed = TRUE))
    expect_true(grepl("lag0(rx.arS.cp, 1)", .all, fixed = TRUE))
  })

  test_that("ar() simulation reproduces the target autocorrelation and stationary variance", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 2; ar1.cor <- 0.8})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v + 50
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    ui <- rxode2(.f)
    ev <- et(amt = 100, cmt = "central") %>% et(0:200)
    s <- rxWithSeed(42, rxSolve(ui, ev, nSub = 200, returnType = "data.frame"))
    .res <- s$sim - s$ipredSim
    # stationary marginal variance stays add.sd (pooled, unbiased)
    expect_equal(sd(.res), 2, tolerance = 0.05)
    # continuous-time decay: lag-k correlation = cor^k on the unit grid
    expect_equal(.arLagCor(.res, s$sim.id, 1), 0.8, tolerance = 0.03)
    expect_equal(.arLagCor(.res, s$sim.id, 2), 0.64, tolerance = 0.03)
  })

  test_that("ar(0) reduces to iid residuals", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 2; ar1.cor <- 0})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v + 50
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    ui <- suppressMessages(rxode2(.f) |> ini(ar1.cor=0))
    ev <- et(amt = 100, cmt = "central") %>% et(0:100)
    s <- rxWithSeed(7, rxSolve(ui, ev, nSub = 200, returnType = "data.frame"))
    .res <- s$sim - s$ipredSim
    expect_equal(.arLagCor(.res, s$sim.id, 1), 0, tolerance = 0.03)
  })

  test_that("ar() correlation decays with the actual time gap (continuous AR(1))", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 2; ar1.cor <- 0.8})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v + 50
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    ui <- rxode2(.f)
    # gaps of 1 then 2 repeated: 0,1,3,4,6,7,...
    .t <- as.vector(rbind(seq(0, 300, by = 3), seq(1, 301, by = 3)))
    .t <- sort(.t[.t <= 300])
    ev <- et(amt = 100, cmt = "central") %>% et(.t)
    s <- rxWithSeed(11, rxSolve(ui, ev, nSub = 300, returnType = "data.frame"))
    s$res <- s$sim - s$ipredSim
    .prev <- ave(s$res, s$sim.id, FUN = function(x) c(NA, head(x, -1)))
    .dt <- ave(s$time, s$sim.id, FUN = function(x) c(NA, diff(x)))
    # correlation across a gap of 1 vs a gap of 2 should be 0.8 vs 0.8^2
    .c1 <- cor(s$res[!is.na(.prev) & .dt == 1], .prev[!is.na(.prev) & .dt == 1])
    .c2 <- cor(s$res[!is.na(.prev) & .dt == 2], .prev[!is.na(.prev) & .dt == 2])
    expect_equal(.c1, 0.8, tolerance = 0.04)
    expect_equal(.c2, 0.64, tolerance = 0.04)
  })

  test_that("ar() is independent per endpoint in a multiple-endpoint model", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); a1 <- 2; a2 <- 3; c1 <- 0.9; c2 <- 0.3})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v + 50
        ef <- 100 - central / v
        cp ~ add(a1) + ar(c1)
        ef ~ add(a2) + ar(c2)
      })
    }
    ui <- rxode2(.f)
    ev <- et(amt = 100, cmt = "central") %>%
      et(0:120, cmt = "cp") %>%
      et(0:120, cmt = "ef")
    s <- rxWithSeed(5, rxSolve(ui, ev, nSub = 150, returnType = "data.frame"))
    s$res <- s$sim - s$ipredSim
    .cp <- s[s$CMT == 2, ]
    .ef <- s[s$CMT == 3, ]
    expect_equal(.arLagCor(.cp$res, .cp$sim.id, 1), 0.9, tolerance = 0.04)
    expect_equal(.arLagCor(.ef$res, .ef$sim.id, 1), 0.3, tolerance = 0.04)
  })
})

rxTest({
  test_that("ar() on two endpoints sharing a variable keeps separate state", {
    .f <- function() {
      ini({
        tcl <- 1
        tv <- 3
        add.sd1 <- 0.7
        add.sd2 <- 0.5
        ar1.cor <- 0.5
        ar2.cor <- 0.3
      })
      model({
        cl <- exp(tcl)
        v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        cp ~ add(add.sd1) + ar(ar1.cor) | phase1
        cp ~ add(add.sd2) + ar(ar2.cor) | phase2
      })
    }
    .ui <- .f()
    expect_equal(.ui$predDf$var, c("rx.cp.phase1", "rx.cp.phase2"))
    .all <- paste(vapply(rxCombineErrorLines(.ui), deparse1, character(1)), collapse = "\n")
    expect_true(grepl("rx.arRes.rx.cp.phase1", .all, fixed = TRUE))
    expect_true(grepl("rx.arRes.rx.cp.phase2", .all, fixed = TRUE))
    # each endpoint uses its own correlation, found through the `| cond`
    expect_true(grepl("ar1.cor", .all, fixed = TRUE))
    expect_true(grepl("ar2.cor", .all, fixed = TRUE))
  })
})

rxTest({
  test_that("ar() estimation lines key the previous residual on observation records (#1453)", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); add.sd <- 0.5; ar1.cor <- 0.7})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        cp ~ add(add.sd) + ar(ar1.cor)
      })
    }
    .ui <- rxode2(.f)
    .toModel <- function(lines) {
      .txt <- vapply(
        lines,
        function(l) {
          if (identical(l[[1]], quote(`~`))) {
            l[[1]] <- quote(`=`)
          }
          deparse1(l)
        },
        character(1)
      )
      rxode2(paste(c("cl <- exp(tcl); v <- exp(tv)",
                     "d/dt(central) <- -cl / v * central",
                     "cp <- central / v", .txt), collapse = "\n"))
    }
    .p <- c(tcl = log(1), tv = log(10), add.sd = 0.5, ar1.cor = 0.7)
    # dose at 0 (before any observation) and a dose between observations
    .d <- data.frame(
      id = 1,
      time = c(0, 0.5, 1.5, 2, 2.5, 3, 4),
      amt = c(100, NA, NA, 100, NA, NA, NA),
      evid = c(1, 0, 0, 1, 0, 2, 0),
      DV = c(NA, 9, 8, NA, 15, NA, 12)
    )
    .obs <- which(.d$evid == 0)
    for (.arNorm in c(TRUE, FALSE)) {
      .m <- .toModel(.handleSingleErrTypeNormOrTFoceiBase(.ui, .ui$predDf[1, ], 1L, arNorm = .arNorm))
      .s <- rxSolve(.m, .d, .p, addDosing = TRUE, returnType = "data.frame")
      .d2 <- .d
      .d2$DV[.d2$evid != 0] <- 1e6 # whatever a non-observation carries must not matter
      .s2 <- rxSolve(.m, .d2, .p, addDosing = TRUE, returnType = "data.frame")
      expect_equal(.s$rx_pred_[.obs], .s2$rx_pred_[.obs])
      .so <- .s[.s$evid == 0, ]
      .res <- .d$DV[.obs] - .so$rx_pred_f_
      # first observation: marginal likelihood
      expect_equal(.so$rx_arPhi_cp[1], 0)
      expect_equal(.so$rx_arEp_cp[1], 0)
      # later observations: previous OBSERVATION's residual and time gap,
      # skipping the dose at t=2 and the evid=2 record at t=3
      expect_equal(.so$rx_arEp_cp[-1], head(.res, -1))
      expect_equal(.so$rx_arDt_cp[-1], diff(.d$time[.obs]))
      expect_equal(.so$rx_arPhi_cp[-1], 0.7^diff(.d$time[.obs]))
      if (.arNorm) {
        expect_equal(.so$rx_r_, 0.25 * (1 - .so$rx_arPhi_cp^2))
      }
    }
  })
})

rxTest({
  test_that("ar() estimation chains stay per endpoint when the CMT branches are flattened (#1453)", {
    .f <- function() {
      ini({tcl <- log(1); tv <- log(10); a1 <- 0.5; a2 <- 2; c1 <- 0.7; c2 <- 0.3})
      model({
        cl <- exp(tcl); v <- exp(tv)
        d/dt(central) <- -cl / v * central
        cp <- central / v
        ef <- 100 - central / v
        cp ~ add(a1) + ar(c1)
        ef ~ add(a2) + ar(c2)
      })
    }
    .ui <- rxode2(.f)
    .l <- lapply(1:2, function(i) .handleSingleErrTypeNormOrTFoceiBase(.ui, .ui$predDf[i, ], i, arNorm = TRUE))
    # useIf = FALSE: every endpoint's lines run on every record, like the pruned model
    .m <- eval(rxCombineErrorLines(.ui, errLines = .l, useIf = FALSE))
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 1, 2, 3, 3),
      amt = c(100, NA, NA, NA, NA, NA),
      evid = c(1, 0, 0, 0, 0, 0),
      cmt = c("central", "cp", "ef", "cp", "ef", "cp"),
      DV = c(NA, 9, 91, 8, 93, 7)
    )
    .s <- rxSolve(
      .m,
      .d,
      c(tcl = 0, tv = log(10), a1 = 0.5, a2 = 2, c1 = 0.7, c2 = 0.3),
      addDosing = TRUE,
      returnType = "data.frame"
    )
    .cp <- .s[.s$evid == 0 & .s$CMT == .ui$predDf$cmt[1], ]
    .ef <- .s[.s$evid == 0 & .s$CMT == .ui$predDf$cmt[2], ]
    .resCp <- c(9, 8, 7) - .cp$cp
    .resEf <- c(91, 93) - .ef$ef
    expect_equal(.cp$rx_arPhi_cp, c(0, 0.7, 0.7))
    expect_equal(.cp$rx_arEp_cp[-1], head(.resCp, -1))
    expect_equal(.ef$rx_arPhi_ef, c(0, 0.3^2))
    expect_equal(.ef$rx_arEp_ef[-1], head(.resEf, -1))
  })

  .arTwo <- function() {
    ini({tcl <- log(1); tv <- log(10); add.sd <- 0.5; rho <- 0.8; eff.sd <- 0.7; rho2 <- 0.3})
    model({
      cl <- exp(tcl); v <- exp(tv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
      eff <- 2 * cp
      cp ~ add(add.sd) + ar(rho)
      eff ~ add(eff.sd) + ar(rho2)
    })
  }
  .arTwoPar <- c(tcl = 0, tv = log(10), add.sd = 0.5, rho = 0.8, eff.sd = 0.7, rho2 = 0.3)
  # doses, evid = 2 records and the other endpoint between observations
  .arTwoData <- function() {
    .d <- rbind(
      data.frame(time = c(0, 4.2), evid = 1, amt = 100, cmt = "central"),
      data.frame(time = 6.3, evid = 2, amt = 0, cmt = "central"),
      data.frame(time = c(1, 2, 3.5, 5, 8, 12), evid = 0, amt = 0, cmt = "cp"),
      data.frame(time = c(1, 2.5, 4, 5.5, 8.5, 12.5), evid = 0, amt = 0, cmt = "eff")
    )
    .d <- .d[order(.d$time), ]
    .d$dv <- ifelse(.d$evid == 0, 5 + sin(seq_len(nrow(.d))), 0)
    .d
  }

  test_that("ar(): the estimation lines of each endpoint keep its previous observation", {
    .ui <- rxode2(.arTwo)
    .lines <- lapply(seq_along(.ui$predDf$cond), function(.i) {
      lapply(.handleSingleErrTypeNormOrTFoceiBase(.ui, .ui$predDf[.i, ], .i), function(.l) {
        # keep the per-record log-likelihood in the output
        if (identical(.l[[2]], quote(rx_pred_))) {
          .l[[1]] <- quote(`<-`)
        }
        .l
      })
    })
    .m <- eval(rxCombineErrorLines(.ui, errLines = .lines))
    .d <- .arTwoData()
    .s <- rxSolve(.m, .arTwoPar, .d, returnType = "data.frame", addDosing = TRUE, atol = 1e-12, rtol = 1e-12)
    for (.e in list(list("cp", "add.sd", "rho", 1), list("eff", "eff.sd", "rho2", 2))) {
      .w <- which(.d$evid == 0 & .d$cmt == .e[[1]])
      .o <- .s[.s$evid == 0 & .s$time %in% .d$time[.w] & .s$CMT == .ui$predDf$cmt[.e[[4]]], ]
      .r <- .d$dv[.w] - .e[[4]] * .o$cp
      .phi <- c(0, .arTwoPar[[.e[[3]]]]^diff(.d$time[.w]))
      .ll <- dnorm(.r, .phi * c(0, head(.r, -1)), .arTwoPar[[.e[[2]]]] * sqrt(1 - .phi^2), log = TRUE)
      expect_equal(.o$rx_pred_, .ll, tolerance = 1e-8, info = .e[[1]])
    }
  })

  test_that("ar(): the simulated residual of each endpoint keeps its correlation", {
    .d <- .arTwoData()
    .d$dv <- NULL
    .d <- do.call(rbind, lapply(1:3000, function(.i) cbind(id = .i, .d)))
    rxWithSeed(42, {
      .s <- suppressWarnings(rxSolve(rxode2(.arTwo), .d, returnType = "data.frame", addDosing = TRUE))
    })
    for (.e in list(list(1, "add.sd", "rho"), list(2, "eff.sd", "rho2"))) {
      .o <- .s[.s$evid == 0 & .s$CMT == rxode2(.arTwo)$predDf$cmt[.e[[1]]], ]
      .res <- .o$sim - .o$ipredSim
      expect_equal(sd(.res), .arTwoPar[[.e[[2]]]], tolerance = 0.03)
      # residuals standardized over the gap: the correlation is rho^dt
      .prev <- ave(.res, .o$id, FUN = function(.x) c(NA, head(.x, -1)))
      .phi <- .arTwoPar[[.e[[3]]]]^(.o$time - ave(.o$time, .o$id, FUN = function(.x) c(NA, head(.x, -1))))
      .ok <- !is.na(.prev)
      .z <- (.res - .phi * .prev)[.ok] / sqrt(1 - .phi[.ok]^2)
      expect_equal(sd(.z), .arTwoPar[[.e[[2]]]], tolerance = 0.03)
      expect_lt(abs(cor(.z, .prev[.ok])), 0.03)
    }
  })
})

rxTest({
  .arOne <- function() {
    ini({
      add.sd <- 1
      rho <- c(0, 0.7, 1)
    })
    model({
      d/dt(depot) <- -depot
      cp <- 10 + 0 * depot
      cp ~ add(add.sd) + ar(rho)
    })
  }

  test_that("ar(): a dose or evid=2 record does not become the previous observation (#3087)", {
    .ui <- rxode2(.arOne)
    .n <- 4000
    for (.evid in 1:2) {
      # a leading dose, and two records between the first two observations
      .ev <- data.frame(
        id = rep(seq_len(.n), each = 6),
        time = rep(c(0, 1, 1.5, 1.5, 2, 3), .n),
        evid = rep(c(1, 0, .evid, .evid, 0, 0), .n),
        amt = rep(c(100, 0, rep(if (.evid == 1) 50 else 0, 2), 0, 0), .n)
      )
      .r <- rxWithSeed(42, suppressWarnings(rxSolve(.ui, .ev, returnType = "data.frame", addDosing = NULL)))
      .r <- .r[.r$time %in% 1:3, ]
      .w <- matrix(.r$sim - 10, ncol = 3, byrow = TRUE)
      expect_equal(apply(.w, 2, sd), c(1, 1, 1), tolerance = 0.04, info = paste("evid", .evid))
      expect_equal(
        cor(.w)[cbind(c(1, 2, 1), c(2, 3, 3))],
        c(0.7, 0.7, 0.49),
        tolerance = 0.05,
        info = paste("evid", .evid)
      )
    }
  })

  test_that("ar(): a non-finite residual of a dose or evid=2 record is not carried on", {
    .f <- function() {
      ini({prop.sd <- 0.1; rho <- 0.7})
      model({
        d/dt(depot) <- -depot
        cp <- 10 * exp(1000 * W) + 0 * depot
        cp ~ prop(prop.sd) + ar(rho)
      })
    }
    .ui <- rxode2(.f)
    for (.evid in 1:2) {
      .ev <- data.frame(
        id = 1,
        time = c(0, 1, 2, 2.5, 3, 4),
        evid = c(1, 0, 0, .evid, 0, 0),
        amt = c(100, 0, 0, if (.evid == 1) 50 else 0, 0, 0),
        W = c(0, 0, 0, 1, 0, 0)
      )
      .s <- rxWithSeed(1, rxSolve(.ui, .ev, returnType = "data.frame", addDosing = TRUE))
      expect_false(is.finite(.s$sim[4]), info = paste("evid", .evid))
      expect_true(all(is.finite(.s$sim[.s$evid == 0])), info = paste("evid", .evid))
    }
  })

  test_that("ar(): a first observation at a negative time has a finite residual", {
    .ev <- data.frame(id = 1, time = -3000 + 0:2, evid = 0, amt = 0)
    .s <- rxWithSeed(1, suppressWarnings(rxSolve(rxode2(.arOne), .ev, returnType = "data.frame")))
    expect_equal(.s$rx.arPhi.cp, c(0, 0.7, 0.7))
    expect_true(all(is.finite(.s$sim)))
  })
})
