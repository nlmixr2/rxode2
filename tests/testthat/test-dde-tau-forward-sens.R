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

  test_that("the forward tau sensitivity of a steady-state bolus applies its jumps (#2403)", {
    .txt2 <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b"
    .p2 <- c(k = 0.5, kb = 0.3, tau = 1.2)
    .fd2 <- function(ev, p, txt = .txt2) {
      .m <- rxode2(txt)
      vapply(
        names(p),
        function(.n) {
          .h <- 1e-4 * p[[.n]]
          .pu <- .pd <- p
          .pu[.n] <- p[[.n]] + .h
          .pd[.n] <- p[[.n]] - .h
          (rxSolve(.m, ev, params = .pu, atol = 1e-13, rtol = 1e-13, method = "dop853")$b -
            rxSolve(.m, ev, params = .pd, atol = 1e-13, rtol = 1e-13, method = "dop853")$b) /
            (2 * .h)
        },
        numeric(nrow(as.data.frame(ev)[as.data.frame(ev)$evid == 0, ]))
      )
    }
    .tt <- c(0.3, 0.7, 1.4, 2.2, 3.1, 4.4, 5.5, 6.6, 8.3)
    # observations off the jump times (dose + tau + n*ii)
    .scen <- list(
      ss1 = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt), .p2),
      ss1Later = list(et(amt = 10, cmt = "a", time = 3, ss = 1, ii = 4) |> et(.tt + 3), .p2),
      tauOverIi = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt + 0.05), c(k = 0.5, kb = 0.3, tau = 5.3)),
      tauIsIi = list(et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt), c(k = 0.5, kb = 0.3, tau = 4)),
      ssAddl = list(et(amt = 10, cmt = "a", ss = 1, ii = 4, addl = 2) |> et(c(.tt, 9.1, 10.5, 13.4)), .p2),
      ss2 = list(
        et(amt = 10, cmt = "a", time = 2) |>
          et(amt = 5, cmt = "a", time = 6, ss = 2, ii = 4) |>
          et(c(.tt, 9.1, 10.5, 13.4)),
        .p2
      )
    )
    .m2 <- rxode2(.txt2, calcSens = names(.p2))
    for (.nm in names(.scen)) {
      .ev <- .scen[[.nm]][[1L]]
      .p <- .scen[[.nm]][[2L]]
      .ref <- .fd2(.ev, .p)
      .s <- as.data.frame(rxSolve(.m2, .ev, params = .p, atol = 1e-10, rtol = 1e-10))
      for (.n in names(.p)) {
        .r <- .ref[, .n]
        expect_lt(
          max(abs(.s[[paste0("rx__sens_b_BY_", .n, "__")]] - .r)) / max(abs(.r)),
          1e-5,
          label = paste(.nm, .n)
        )
      }
    }
    # one steady-state dose (minSS = maxSS = 1): no cycle doses, only the record's jump
    .ev <- et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt)
    .m0 <- rxode2(.txt2)
    .h <- 1e-4
    .pu <- .pd <- .p2
    .pu["tau"] <- .pu["tau"] + .h
    .pd["tau"] <- .pd["tau"] - .h
    .ref <- (rxSolve(.m0, .ev, params = .pu, minSS = 1, maxSS = 1, atol = 1e-13, rtol = 1e-13)$b -
      rxSolve(.m0, .ev, params = .pd, minSS = 1, maxSS = 1, atol = 1e-13, rtol = 1e-13)$b) /
      (2 * .h)
    .s <- as.data.frame(rxSolve(.m2, .ev, params = .p2, minSS = 1, maxSS = 1, atol = 1e-10, rtol = 1e-10))
    expect_lt(max(abs(.s$rx__sens_b_BY_tau__ - .ref)) / max(abs(.ref)), 1e-5, label = "minSS = maxSS = 1")
    # a lagged steady-state dose
    .txt3 <- paste0(.txt2, "\nalag(a) <- 0.7")
    .m3 <- rxode2(.txt3, calcSens = names(.p2))
    .ev <- et(amt = 10, cmt = "a", ss = 1, ii = 4) |> et(.tt)
    .ref <- .fd2(.ev, .p2, .txt3)
    .s <- as.data.frame(rxSolve(.m3, .ev, params = .p2, atol = 1e-10, rtol = 1e-10))
    expect_lt(max(abs(.s$rx__sens_b_BY_tau__ - .ref[, "tau"])) / max(abs(.ref[, "tau"])), 1e-5, label = "alag")
  })

  test_that("steady-state delay() jumps: rounding, delay() in the jump, evid = 4, addlDropSs, nested solves (#2403)", {
    .txt <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b"
    .p <- c(k = 0.5, kb = 0.3, tau = 1.2)
    .tt <- c(0.3, 0.7, 1.4, 2.3, 3.1, 4.4, 5.5, 6.6, 8.3, 9.1, 10.5, 13.4)
    .chk <- function(label, txt, ev, p, ..., sens = names(p), rows = TRUE) {
      .m0 <- rxode2(txt)
      .g <- function(d) {
        p["tau"] <- p["tau"] + d
        rxSolve(.m0, ev, params = p, atol = 1e-13, rtol = 1e-13, method = "dop853", ...)$b
      }
      .fd <- (.g(1e-4) - .g(-1e-4)) / 2e-4
      .s <- as.data.frame(rxSolve(rxode2(txt, calcSens = sens), ev, params = p, atol = 1e-10, rtol = 1e-10, ...))
      .d <- .s$rx__sens_b_BY_tau__ - .fd
      expect_lt(max(abs(.d[rows])) / max(abs(.fd)), 1e-5, label = label)
    }
    # t0 + tau - t0 is not a multiple of ii in floating point
    .pii <- c(k = 0.5, kb = 0.3, tau = 1.3)
    .ev <- et(amt = 10, cmt = "a", time = 10, ss = 1, ii = 1.3) |> et(10 + c(0.2, 0.5, 1.1, 1.5))
    .chk("tau = ii at t0 = 10", .txt, .ev, .pii)
    .pii["tau"] <- 0.6
    .ev <- et(amt = 10, cmt = "a", time = 7, ss = 1, ii = 0.3) |> et(7 + c(0.1, 0.2, 0.5, 1.1))
    .chk("tau = 2 ii at t0 = 7", .txt, .ev, .pii, ssAtol = 1e-10, ssRtol = 1e-10, maxSS = 5000)
    .txtC <- paste0(
      "d/dt(a) <- -k*a\nd/dt(c) <- 0.5 - kc*c\n",
      "d/dt(b) <- k*delay(a, tau)*(1 + delay(c, tau2)) - kb*b"
    )
    .ss <- function(...) et(amt = 10, cmt = "a", ss = 1, ii = 4, ...)
    .pC <- c(k = 0.5, kc = 0.2, kb = 0.3, tau = 1.2, tau2 = 1.5)
    .chk("delay() in the jump", .txtC, .ss() |> et(.tt), .pC, sens = "tau")
    .chk("delay() in the jump, alag", paste0(.txtC, "\nalag(a) <- 0.7"), .ss() |> et(.tt), .pC, sens = "tau")
    .chk("evid = 4", .txt, .ss(evid = 4, addl = 2) |> et(.tt), .p)
    .ev <- et(amt = 10, cmt = "a", time = 1, ss = 2, ii = 4, addl = 2) |> et(.tt)
    .chk("ss = 2 addlDropSs = FALSE", .txt, .ev, .p, addlDropSs = FALSE)
    .chk("ss = 2 addlDropSs = TRUE", .txt, .ev, .p, addlDropSs = TRUE)
    # a short delay at a late time, a lag far past ii whose jump lands on the dose
    .short <- base::replace(.p, "tau", 0.05)
    .chk("short tau at t0 = 100", .txt, et(amt = 10, cmt = "a", time = 100, ss = 1, ii = 4) |> et(100 + .tt), .short)
    .lag <- paste0(.txt, "\nalag(a) <- 1000.7")
    .ev <- et(amt = 10, cmt = "a", ss = 1, ii = 1) |> et(c(0.1, 0.5, 0.9))
    .chk("alag past ii, jump on the dose", .lag, .ev, base::replace(.p, "tau", 0.3))
    .chk("alag past ii", paste0(.txt, "\nalag(a) <- 9.5"), .ss() |> et(.tt), .p)
    .p53 <- base::replace(.p, "tau", 5.3)
    .chk("alag past ii, tau > ii", paste0(.txt, "\nalag(a) <- 9.5"), .ss() |> et(.tt), .p53)
    .chk("jump just after the dose", paste0(.txt, "\nalag(a) <- 3"), .ss() |> et(.tt), .p)
    .ev <- et(amt = 7, cmt = "a") |> et(amt = 10, cmt = "a", time = 1.1, ss = 2, ii = 4) |> et(.tt)
    .chk("ss = 2, tau > ii", .txt, .ev, .p53)
    .chk("one repeat", .txt, .ss(addl = 1) |> et(.tt), .p)
    .chk("anderson", .txt, .ss() |> et(.tt), .p, ssMethod = "anderson")
    # delay() longer than ii, one steady-state dose: no jump has arrived yet
    .chk(
      "minSS = maxSS = 1, tau > ii",
      .txt,
      .ss() |> et(.tt),
      base::replace(.p, "tau", 5.3),
      minSS = 1,
      maxSS = 1,
      rows = 1:2
    )
    # a reset before the first repeat cancels the repeats
    .jm <- list(list(stateJ = "a", sensCmt = "s"))
    .ev <- .ss(addl = 2) |> et(time = 2, evid = 3)
    .n <- function(ev, ...) sum(.rxDelaySensJumpEvents(.jm, c("a", "b", "s"), ev, list(...))$cmt %in% "s")
    expect_equal(.n(.ev), 0L)
    expect_equal(.n(.ev, resetCancelsPending = FALSE), 1L)
    .ev <- data.frame(
      time = 0,
      evid = c(1, 3),
      amt = c(10, 0),
      cmt = c("a", NA),
      ss = c(1, 0),
      ii = c(4, 0),
      addl = c(2, 0)
    )
    expect_equal(.n(.ev, tieOrder = "data"), 0L)
    expect_equal(.n(.ev, tieOrder = "evid"), 1L)
    # a leading reset is dropped, so it cancels nothing
    .lead <- .ev[2:1, ]
    .lead$time <- c(2, 0)
    expect_equal(.n(.lead), 1L)
    .ev <- rbind(cbind(id = 1, .ev[1, ]), cbind(id = 2, base::replace(.ev[2, ], "time", 2)))
    expect_equal(.n(.ev), 1L)
    # ss without ii is a plain dose
    .ev <- suppressWarnings(as.data.frame(.ss() |> et(.tt)))
    .ev$ii <- 0
    suppressWarnings(.chk("ss without ii", .txt, .ev, .p))
    # two delays of one state, with and without f()
    .txt2 <- "d/dt(a) <- -k*a\nd/dt(b) <- k*delay(a, tau) - kb*b\nd/dt(c) <- k*delay(a, tau2) - kb*c + 0.1*b\nf(a) <- 0.6"
    .chk("two delays, f()", .txt2, .ss() |> et(.tt), c(.p, tau2 = 9), sens = c("tau", "tau2"))
    # a huge delay pushes no jump past the last record
    .s <- as.data.frame(rxSolve(
      rxode2(.txt, calcSens = "tau"),
      .ss() |> et(.tt),
      params = base::replace(.p, "tau", 1e9)
    ))
    expect_true(all(is.finite(.s$rx__sens_b_BY_tau__)))
    # subjects of one parallel solve keep their own jumps
    .m <- rxode2(.txt, calcSens = names(.p))
    .tau <- c(1.2, 5.3, 4, 2.7)
    .pars <- data.frame(k = 0.5, kb = 0.3, tau = .tau)
    .all <- as.data.frame(rxSolve(.m, .ss() |> et(.tt), params = .pars, cores = 2L))
    for (.i in seq_along(.tau)) {
      .one <- as.data.frame(rxSolve(.m, .ss() |> et(.tt), params = c(k = 0.5, kb = 0.3, tau = .tau[.i])))
      expect_equal(.all$rx__sens_b_BY_tau__[.all$sim.id == .i], .one$rx__sens_b_BY_tau__, tolerance = 1e-10)
    }
    # an infinite delay is refused by the solver, with no endless push of its jumps
    expect_error(rxSolve(.m, .ss() |> et(.tt), params = c(k = 0.5, kb = 0.3, tau = Inf)))
    # the pairs of an outer solve do not reach a nested solve of another model, and are kept for the outer
    .m1 <- rxode2("d/dt(x) <- -0.1*x")
    .ev1 <- et(amt = 10, ss = 1, ii = 4) |> et(0:4)
    .ref <- rxSolve(.m1, .ev1)$x
    .prev <- .rxSetDelaySensJumpSS(list(list(stateJ = "x", sensCmt = "z")), c("x", "y", "z"))
    on.exit(.rxRestoreDelaySensJumpSS(.prev), add = TRUE)
    expect_equal(rxSolve(.m1, .ev1)$x, .ref)
    expect_equal(.rxDelaySensJumpSSEnv$pairs, list(0L, 2L))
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
