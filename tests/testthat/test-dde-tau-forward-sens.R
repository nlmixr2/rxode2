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
})
