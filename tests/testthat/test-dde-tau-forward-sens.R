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
})

rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # A bolus with a modeled alag() reaches delay(central, T) at
  # t = dose + alag + T; that breaking point moves with the lag, so the
  # sensitivity jumps there by -(d f/d delay) * [central] * d(alag + T)/dp (#2551)
  .base <- "
    d/dt(depot)   = -ka * depot
    d/dt(central) =  ka * depot - cl / v * central - kd * delay(central, tau)
  "
  .pars <- c(ka = 0.5, cl = 0.2, v = 10, kd = 0.05, tlag = log(0.5), ltau = log(1.5))
  # second dose at 5 + 0.5 lands on the lookup at 7, 8.5, 10, ...
  .ev <- et(amt = 100, time = 0, cmt = "depot") |>
    et(amt = 100, time = 5, cmt = "central") |>
    et(c(5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3))
  .richardson <- function(ode, ev, p, v, pars) {
    .m <- rxode2(ode)
    .c <- function(pp) rxSolve(.m, events = ev, params = pp, atol = 1e-12, rtol = 1e-12)[[v]]
    .d <- function(h) {
      .pu <- pars
      .pd <- pars
      .pu[p] <- .pu[p] + h
      .pd[p] <- .pd[p] - h
      (.c(.pu) - .c(.pd)) / (2 * h)
    }
    (4 * .d(5e-4) - .d(1e-3)) / 3
  }
  .check <- function(ode, ev, p, label, v = "central", pars = .pars) {
    .ref <- .richardson(ode, ev, p, v, pars)
    expect_gt(max(abs(.ref)), 1)
    for (.es in c("jump", "fd")) {
      .m <- rxode2(ode, calcSens = p, eventSens = .es)
      .s <- rxSolve(.m, events = ev, params = pars, atol = 1e-12, rtol = 1e-12)[[paste0(
        "rx__sens_",
        v,
        "_BY_",
        p,
        "__"
      )]]
      expect_lt(max(abs(.s - .ref)) / max(abs(.ref)), 1e-4, label = paste(label, .es))
    }
  }

  test_that("a moving dose lag moves the delay() breaking point (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base)
    .m <- rxode2(.ode, calcSens = "tlag")
    .n <- strsplit(rxNorm(.m), "\n", fixed = TRUE)[[1]]
    expect_true(any(grepl("alag(rx__sens_central_BY_tlag__)=", .n, fixed = TRUE)))
    .check(.ode, .ev, "tlag", "moving lag")
  })

  test_that("a moving dose lag and a moving delay jump at dose + alag + tau (#2551)", {
    .ode <- paste0("tau <- exp(ltau)\n alag(central) <- exp(tlag)\n", .base)
    .check(.ode, .ev, "tlag", "lag with moving delay")
    .check(.ode, .ev, "ltau", "moving delay with lag")
    # one parameter moving both the lag and the delay
    .ode <- paste0("tau <- 2 * exp(tlag)\n alag(central) <- exp(tlag)\n", .base)
    .check(.ode, .ev, "tlag", "lag and delay from one parameter")
    # a constant lag still delays the jump of a moving delay
    .ode <- paste0("tau <- exp(ltau)\n alag(central) <- 0.5\n", .base)
    .check(.ode, .ev, "ltau", "moving delay with constant lag")
  })

  test_that("the moving-lag delay jump is scaled by the bioavailability (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n f(central) <- 0.6\n", .base)
    .check(.ode, .ev, "tlag", "moving lag with f")
  })

  test_that("a lagged infusion makes no delay() jump (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base)
    .evi <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 100, time = 5, cmt = "central", dur = 1) |>
      et(c(5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3))
    .check(.ode, .evi, "tlag", "lagged infusion")
  })

  test_that("a lag-only delay term does not displace a moving delay's jump (#2551)", {
    # both terms land on rx__sens_z_BY_lt__; the moving delay of b keeps its jump
    .ode <- "
      tau <- exp(lt)
      alag(a) <- exp(lt)
      d/dt(a) = -0.3 * a
      d/dt(b) = -0.2 * b
      d/dt(z) = -0.1 * delay(a, 1) - 0.4 * delay(b, tau)
    "
    .evb <- et(amt = 100, time = 0, cmt = "b") |> et(c(0.5, 1.2, 2.1, 2.9, 3.7, 4.6, 5.5))
    .check(.ode, .evb, "lt", "lag-only and moving delay", v = "z", pars = c(lt = log(1.5)))
  })

  test_that("the moving-lag delay jump reads upper-case and cmt-less data (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base)
    .m <- rxode2(.ode, calcSens = "tlag")
    .s <- function(ev) rxSolve(.m, events = ev, params = .pars, atol = 1e-12, rtol = 1e-12)$rx__sens_central_BY_tlag__
    .d <- as.data.frame(.ev)
    names(.d) <- toupper(names(.d))
    expect_equal(.s(.d), .s(.ev), tolerance = 1e-10)
    # numeric NONMEM-style data keeps its real doses in their compartments
    .n <- data.frame(
      ID = 1,
      TIME = c(0, 5, 5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3),
      AMT = c(100, 100, rep(0, 8)),
      EVID = c(1, 1, rep(0, 8)),
      CMT = c(1, 2, rep(2, 8)),
      DV = c(NA, NA, rep(1, 8))
    )
    .a <- rxSolve(rxode2(.ode), events = .n, params = .pars, atol = 1e-12, rtol = 1e-12)$central
    .b <- rxSolve(.m, events = .n, params = .pars, atol = 1e-12, rtol = 1e-12)
    expect_equal(.b$central, .a, tolerance = 1e-8)
    expect_equal(.b$rx__sens_central_BY_tlag__, .s(.ev), tolerance = 1e-10)
    # an observation carrying an amount with no dv column is not a dose
    .o <- data.frame(
      time = c(0, 5, 5.6, 6.3, 7.2),
      amt = 100,
      evid = c(1, 1, 0, 0, 0),
      cmt = c("depot", "central", rep("central", 3))
    )
    .o2 <- .o
    .o2$amt[3:5] <- NA
    expect_equal(
      rxSolve(.m, events = .o, params = .pars, atol = 1e-12, rtol = 1e-12)$rx__sens_central_BY_tlag__,
      rxSolve(.m, events = .o2, params = .pars, atol = 1e-12, rtol = 1e-12)$rx__sens_central_BY_tlag__,
      tolerance = 1e-10
    )
    # a factor cmt is read by its label, not its code
    .f <- as.data.frame(.ev)
    .f$cmt <- factor(.f$cmt, levels = c("central", "depot"))
    expect_equal(.s(.f), .s(.ev), tolerance = 1e-10)
    # a dose without a cmt goes to the first state
    .ode1 <- "
      tau <- 1.5
      alag(central) <- exp(tlag)
      d/dt(central) = -cl / v * central - kd * delay(central, tau)
    "
    .ev1 <- data.frame(time = c(0, 0.6, 1.4, 2.3, 3.1, 4.2, 5.6), amt = c(100, rep(NA, 6)), evid = c(1, rep(0, 6)))
    .check(.ode1, .ev1, "tlag", "no cmt column")
    .check(.ode1, et(amt = 100) |> et(c(0.6, 1.4, 2.3, 3.1, 4.2, 5.6)), "tlag", "et() dose without a cmt")
  })

  test_that("a mirrored steady-state dose does not re-solve the steady state (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base)
    .evs <- et(amt = 100, time = 0, cmt = "central", ss = 1, ii = 12) |> et(c(0.3, 1.1, 2.4, 3.9, 6.2))
    .a <- rxSolve(rxode2(.ode), .evs, .pars, atol = 1e-12, rtol = 1e-12)$central
    .b <- rxSolve(rxode2(.ode, calcSens = "tlag"), .evs, .pars, atol = 1e-12, rtol = 1e-12)$central
    expect_equal(.b, .a, tolerance = 1e-8)
  })

  test_that("the moving-lag delay jump keeps imported covariates and a reset dose (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base)
    .m <- rxode2(.ode, calcSens = "tlag")
    .p <- .pars[names(.pars) != "kd"]
    # kd comes from an event-table covariate
    .d <- as.data.frame(.ev)
    .d$kd <- 0.05
    .s <- rxSolve(.m, events = et(.d), params = .p, atol = 1e-12, rtol = 1e-12)
    .r <- rxSolve(.m, events = .ev, params = .pars, atol = 1e-12, rtol = 1e-12)
    expect_equal(.s$rx__sens_central_BY_tlag__, .r$rx__sens_central_BY_tlag__, tolerance = 1e-10)
    # a mirrored reset+dose does not reset the real compartments again
    .ev4 <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 100, time = 5, cmt = "central", evid = 4) |>
      et(c(5.6, 6.3, 7.2, 7.9, 8.7, 9.4, 10.2, 11.3))
    .a <- rxSolve(rxode2(.ode), events = .ev4, params = .pars, atol = 1e-12, rtol = 1e-12)$central
    .b <- rxSolve(.m, events = .ev4, params = .pars, atol = 1e-12, rtol = 1e-12)$central
    expect_equal(.b, .a, tolerance = 1e-8)
  })

  test_that("cmt-less data of a linCmt() delay model keeps its dose in the depot (#2551)", {
    .ode <- "
      cp <- linCmt(cl, v, ka)
      tau <- exp(ltau)
      d/dt(resp) = 1 - 0.1 * resp - kd * delay(resp, tau)
    "
    .e <- data.frame(time = c(0, 0.5, 1.3, 2.2, 3.1, 4.4), amt = c(100, rep(NA, 5)), evid = c(1, rep(0, 5)))
    .p <- c(cl = 1, v = 10, ka = 1, ltau = log(1.5), kd = 0.05)
    .a <- rxSolve(rxode2(.ode), events = .e, params = .p)$cp
    .b <- rxSolve(rxode2(.ode, calcSens = "ltau"), events = .e, params = .p)$cp
    expect_equal(.b, .a, tolerance = 1e-6)
  })

  test_that("a model reading the dose history gets no mirrored dose (#2551)", {
    .ode <- paste0("tau <- 1.5\n alag(central) <- exp(tlag)\n", .base, "\n d/dt(eff) = -0.1 * tad() * eff\n eff(0) = 1")
    .a <- rxSolve(rxode2(.ode), events = .ev, params = .pars, atol = 1e-12, rtol = 1e-12)$eff
    .b <- rxSolve(rxode2(.ode, calcSens = "tlag"), events = .ev, params = .pars, atol = 1e-12, rtol = 1e-12)$eff
    expect_equal(.b, .a, tolerance = 1e-8)
  })

  test_that("an event table given as params gets the jump", {
    .m <- rxode2(.txt, calcSens = c("k", "tau"))
    .ev <- .scen$doseT0
    .a <- as.data.frame(rxSolve(.m, .ev, params = .p))
    .df <- as.data.frame(.ev)
    .df$k <- .p[["k"]]
    .df$tau <- .p[["tau"]]
    .b <- as.data.frame(rxSolve(.m, .df))
    expect_gt(max(abs(.a$rx__sens_central_BY_tau__)), 2)
    expect_equal(.b$rx__sens_central_BY_tau__, .a$rx__sens_central_BY_tau__, tolerance = 1e-6)
    # the warning reads it too, once
    .mWt <- rxode2("d/dt(central) <- -k * delay(central, tau * exp(0.01 * WT))", calcSens = c("k", "tau"))
    .dfWt <- .df
    .dfWt$WT <- seq(60, 80, length.out = nrow(.dfWt))
    .n <- 0L
    withCallingHandlers(rxSolve(.mWt, .dfWt), rxDelaySensJumpWarning = function(w) {
      .n <<- .n + 1L
      invokeRestart("muffleWarning")
    })
    expect_equal(.n, 1L)
    # the event table and the parameters given in each other's place
    .s <- as.data.frame(rxSolve(.m, as.data.frame(.ev), .p))
    expect_equal(.s$rx__sens_central_BY_tau__, .a$rx__sens_central_BY_tau__, tolerance = 1e-6)
    # and when chunked
    .df2 <- as.data.frame(.ev |> et(id = 1:2))
    .df2$k <- .p[["k"]]
    .df2$tau <- .p[["tau"]]
    .f <- tempfile("rxDelayJump")
    on.exit(unlink(paste0(.f, "*")), add = TRUE)
    .c <- as.data.frame(rxSolve(.m, .df2, file = .f, chunkSize = 1))
    expect_equal(.c$rx__sens_central_BY_tau__, rep(.a$rx__sens_central_BY_tau__, 2), tolerance = 1e-6)
    # the second-order jump, unchunked and chunked
    .m2 <- rxode2(.txt, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .a2 <- as.data.frame(rxSolve(.m2, .ev, params = .p))$rx__sens_central_BY_tau_BY_tau__
    expect_gt(max(abs(.a2)), 0)
    .b2 <- as.data.frame(rxSolve(.m2, .df))$rx__sens_central_BY_tau_BY_tau__
    expect_equal(.b2, .a2, tolerance = 1e-6)
    .c2 <- as.data.frame(rxSolve(.m2, .df2, file = .f, chunkSize = 1))$rx__sens_central_BY_tau_BY_tau__
    expect_equal(.c2, rep(.a2, 2), tolerance = 1e-6)
  })

  test_that("the jump reads the event columns as the solver does", {
    .m <- rxode2(.txt, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .ev <- .scen$doseT0
    .cols <- c("rx__sens_central_BY_tau__", "rx__sens_central_BY_tau_BY_tau__")
    .a <- as.data.frame(rxSolve(.m, .ev, params = .p))[, .cols]
    expect_gt(max(abs(.a[[1]])), 2)
    expect_gt(max(abs(.a[[2]])), 0)
    .df <- as.data.frame(.ev)
    .upper <- .df
    names(.upper) <- toupper(names(.upper))
    .noCmt <- .df
    .noCmt$cmt <- NULL
    .noEvid <- .noCmt
    .noEvid$evid <- NULL
    .cases <- list(
      upper = .upper,
      noCmt = .noCmt,
      noEvid = .noEvid,
      etDefault = et(amt = 10) |> et(c(0.7, 2.4, 4.1, 5.8, 7.5))
    )
    for (.nm in names(.cases)) {
      .b <- as.data.frame(rxSolve(.m, .cases[[.nm]], params = .p))[, .cols]
      expect_equal(.b, .a, tolerance = 1e-6, label = .nm)
    }
  })

  # the second-order jump mirrors a dose into a state coupled to the delayed one
  .txtDepot <- "d/dt(depot) <- -ka * depot\nd/dt(central) <- ka * depot - k * delay(central, tau)"
  .pDepot <- c(.p, ka = 1)

  test_that("the second-order jump mirrors boluses only, with or without an evid column", {
    .m <- rxode2(.txtDepot, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .p <- .pDepot
    .col <- "rx__sens_central_BY_tau_BY_tau__"
    .obs <- c(0.7, 2.4, 4.1, 5.8, 7.5)
    .inf <- data.frame(
      time = c(0, .obs),
      amt = c(10, rep(NA, 5)),
      rate = c(5, rep(NA, 5)),
      evid = c(1L, rep(0L, 5)),
      cmt = "depot"
    )
    .map2 <- .rxDelaySensJump2Map(.m)
    expect_false(is.null(.map2))
    expect_equal(nrow(.rxDelaySensJump2Events(.map2, .inf, .p)), nrow(.inf))
    .bol <- .inf
    .bol$rate <- NULL
    expect_equal(nrow(.rxDelaySensJump2Events(.map2, .bol, .p)), nrow(.bol) + 1L)
    .a <- as.data.frame(rxSolve(.m, .inf, params = .p))[[.col]]
    .noEvid <- .inf
    .noEvid$evid <- NULL
    expect_equal(nrow(.rxDelaySensJump2Events(.map2, .noEvid, .p)), nrow(.noEvid))
    expect_equal(as.data.frame(rxSolve(.m, .noEvid, params = .p))[[.col]], .a, tolerance = 1e-6)
    # without evid, mdv is the event id
    .mdv <- data.frame(time = c(0, .obs), amt = c(10, rep(NA, 5)), mdv = c(1L, rep(0L, 5)), cmt = "depot")
    .ref <- as.data.frame(rxSolve(.m, et(amt = 10, cmt = "depot") |> et(.obs), params = .p))[[.col]]
    expect_gt(max(abs(.ref)), 0)
    expect_equal(as.data.frame(rxSolve(.m, .mdv, params = .p))[[.col]], .ref, tolerance = 1e-6)
    .mdv0 <- .mdv
    .mdv0$amt[2] <- 5
    .mdv0$dv <- c(NA, 3, 4, 5, 6, 7)
    .out <- .rxDelaySensJump2Events(.map2, .mdv0, .p)
    expect_false("evid" %in% names(.out))
    expect_equal(nrow(.out), nrow(.mdv0) + 1L)
    .mdvNoAmt <- .mdv0
    .mdvNoAmt$amt[2] <- NA
    .cs <- c("central", .col)
    expect_equal(
      as.data.frame(rxSolve(.m, .mdv0, params = .p))[, .cs],
      as.data.frame(rxSolve(.m, .mdvNoAmt, params = .p))[, .cs],
      tolerance = 1e-6
    )
  })

  test_that("the second-order jump: upper-case ss/addl, numeric cmt, dose history and linCmt()", {
    .m <- rxode2(.txtDepot, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .p <- .pDepot
    .map2 <- .rxDelaySensJump2Map(.m)
    .df <- data.frame(
      ID = 1L,
      TIME = c(0, 0.7, 2.4),
      EVID = c(1L, 0L, 0L),
      AMT = c(10, NA, NA),
      CMT = "depot",
      SS = c(1L, 0L, 0L),
      II = c(12, 0, 0),
      ADDL = c(2L, 0L, 0L)
    )
    .out <- .rxDelaySensJump2Events(.map2, .df, .p)
    .add <- .out[-seq_len(nrow(.df)), , drop = FALSE]
    expect_equal(nrow(.add), 1L)
    # ss is cleared; the addl series stays, each repeat starting its own jump
    expect_true(all(.add$SS == 0L & .add$II == 12 & .add$ADDL == 2L))
    .obsT <- seq(0.5, 40, by = 1)
    .addl <- et(amt = 10, cmt = "depot", ii = 12, addl = 2) |> et(.obsT)
    .expl <- et(amt = 10, cmt = "depot", time = c(0, 12, 24)) |> et(.obsT)
    .cs <- c("rx__sens_central_BY_tau__", "rx__sens_central_BY_tau_BY_tau__")
    expect_equal(
      as.data.frame(rxSolve(.m, .addl, params = .p, atol = 1e-10, rtol = 1e-10))[, .cs],
      as.data.frame(rxSolve(.m, .expl, params = .p, atol = 1e-10, rtol = 1e-10))[, .cs],
      tolerance = 1e-6
    )
    # a numeric cmt stays a compartment number (named when rows are added)
    .num <- data.frame(
      id = 1L,
      time = c(0, 1, 2, 4),
      amt = c(10, NA, NA, NA),
      evid = c(1L, 0L, 0L, 0L),
      cmt = c(1L, 2L, 2L, 2L)
    )
    .nam <- .num
    .nam$cmt <- c("depot", "central", "central", "central")
    .cols <- c("depot", "central", "rx__sens_central_BY_tau__", "rx__sens_central_BY_tau_BY_tau__")
    expect_equal(
      as.data.frame(rxSolve(.m, .num, params = .p))[, .cols],
      as.data.frame(rxSolve(.m, .nam, params = .p))[, .cols],
      tolerance = 1e-6
    )
    # covariates an et() imported are kept
    .cov <- data.frame(
      id = 1L,
      time = c(0, 0.7, 2.4),
      amt = c(10, NA, NA),
      evid = c(1L, 0L, 0L),
      cmt = "depot",
      WT = c(60, 70, 80)
    )
    .outEt <- .rxDelaySensJump2Events(.map2, as.et(.cov), .p)
    expect_true("WT" %in% names(.outEt))
    expect_equal(nrow(.outEt), nrow(.cov) + 1L)
    # the solver's other names for amt and cmt are left alone
    .alias <- data.frame(id = 1L, time = c(0, 0.7, 2.4), evid = c(1L, 0L, 0L), value = c(10, NA, NA), cmt = "depot")
    expect_identical(.rxDelaySensJump2Events(.map2, .alias, .p), .alias)
    .alias2 <- data.frame(id = 1L, time = c(0, 0.7, 2.4), evid = c(1L, 0L, 0L), amt = c(10, NA, NA), state = "depot")
    expect_identical(.rxDelaySensJump2Events(.map2, .alias2, .p), .alias2)
    # a model reading the dose history gets no mirrored doses
    .mh <- rxode2(paste0(.txtDepot, "\nnd <- dosenum()"), calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .maph <- .rxDelaySensJump2Map(.mh)
    expect_true(isTRUE(attr(.maph$st, "doseHistory")))
    expect_equal(.rxDelaySensJump2Events(.maph, .df, .p), .df)
    # linCmt() compartments are not ODE state numbers
    .stLin <- structure(c("eff", "rx__sens_eff_BY_k__"), linCmt = TRUE)
    expect_true(is.na(.rxDelaySensJumpCmtName("(default)", .stLin)))
    expect_equal(.rxDelaySensJumpCmtName(1L, .stLin), "1")
    expect_equal(.rxDelaySensJumpCmtName("(default)", c("eff", "x")), "eff")
  })

  test_that("a chunked solve applies the jump once", {
    .m <- rxode2(.txt, calcSens = c("k", "tau"))
    .ev <- .scen$doseT0 |> et(id = 1:2)
    .a <- as.data.frame(rxSolve(.m, .ev, params = .p))
    .f <- tempfile("rxDelayJump")
    on.exit(unlink(paste0(.f, "*")), add = TRUE)
    .b <- as.data.frame(rxSolve(.m, .ev, params = .p, file = .f, chunkSize = 1))
    expect_equal(.b$rx__sens_central_BY_tau__, .a$rx__sens_central_BY_tau__, tolerance = 1e-6)
    # the second-order jump (history bolus and mirrored doses) too
    .m2 <- rxode2(.txt, calcSens = c("k", "tau"), calcSens2 = c("k", "tau"))
    .a2 <- as.data.frame(rxSolve(.m2, .ev, params = .p))
    .b2 <- as.data.frame(rxSolve(.m2, .ev, params = .p, file = .f, chunkSize = 1))
    .s2 <- grep("^rx__sens_central_BY_.+_BY_.+__$", names(.a2), value = TRUE)
    expect_true("rx__sens_central_BY_tau_BY_tau__" %in% .s2)
    expect_gt(max(abs(.a2$rx__sens_central_BY_tau_BY_tau__)), 0)
    for (.c in .s2) {
      expect_equal(.b2[[.c]], .a2[[.c]], tolerance = 1e-6, label = .c)
    }
  })
})
