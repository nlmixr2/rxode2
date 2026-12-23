rxTest({
  # The hook of the linCmt() costate sweep (rxode2LinCmtAdjArm(), pointer slot 149): the C++ side arms it and counts
  # the calls and the tape rows of every subject.
  test_that("the hook of the linCmt() costate sweep has its slot in the pointer table", {
    expect_identical(names(.rxode2ptrs())[150:151], c("rxode2LinCmtAdjArm", "rxode2LinCmtDoseRec"))
    expect_identical(names(.rxode2ptrs())[154], "rxode2LinCmtAdjArmThread")
  })

  # the tape's entries come with rxode2lincmt's costate sweep; an older one has nothing to arm
  testthat::skip_if_not(
    exists(".lcAdjObs", envir = asNamespace("rxode2lincmt"), inherits = FALSE),
    "rxode2lincmt without the costate-sweep entries"
  )
  skip_on_cran()
  skip_if_not_installed("Rcpp")
  .inc <- function(p) paste0("-I", system.file("include", package = p))
  withr::local_envvar(c(PKG_CPPFLAGS = paste(.inc("rxode2"), .inc("lotri"), .inc("RcppArmadillo"))))
  Rcpp::sourceCpp(testthat::test_path("lincmt-adj-arm.cpp"), env = environment(), verbose = FALSE)

  # the solve of `mod` with the hook armed: list(calls, rows, sim)
  .armed <- function(mod, ev, par, nsub, ..., thread = FALSE) {
    adjArm(.rxode2ptrs(), nsub, thread)
    .done <- FALSE
    on.exit(if (!.done) adjDisarm())
    .sim <- rxSolve(mod, par, ev, returnType = "data.frame", ...)
    .done <- TRUE
    c(adjDisarm(), list(sim = .sim))
  }
  # the call nlmixr2est's gradient models make: only linCmtB() keeps a tape
  .lin <- rxode2("cp <- linCmtB(rx__PTR__, t, 1, 2, 1, -1, -1, 1, cl, v, q, vp, 0, 1, ka)")
  .par <- c(cl = 2.1, v = 21, q = 3.3, vp = 43, ka = 1.3)
  .ev <- et(amt = 100, cmt = "depot") |>
    et(amt = 60, rate = 20, time = 6, cmt = "central") |>
    et(c(1.7, 3.1, 7.2, 9.3, 11.9)) |>
    et(id = 1:6)

  test_that("an armed hook runs once per linCmt() subject with its tape, and the solve is unchanged", {
    .ref <- rxSolve(.lin, .par, .ev, returnType = "data.frame")
    for (.cores in 1:2) {
      .r <- .armed(.lin, .ev, .par, 6L, cores = .cores)
      expect_identical(.r$calls, rep(1L, 6))
      expect_true(all(.r$rows >= 5L))
      expect_identical(length(unique(.r$rows)), 1L)
      expect_identical(.r$sim, .ref)
    }
  })

  test_that("a hook of one thread sees the solves of that thread only", {
    .ref <- rxSolve(.lin, .par, .ev, returnType = "data.frame")
    .r <- .armed(.lin, .ev, .par, 6L, cores = 1L, thread = TRUE)
    expect_identical(.r$calls, rep(1L, 6))
    expect_identical(.r$sim, .ref)
    # the main thread armed: the subjects of the other thread are solved without a tape
    .r <- .armed(.lin, .ev, .par, 6L, cores = 2L, thread = TRUE)
    expect_true(all(.r$calls %in% 0:1))
    expect_identical(.r$sim, .ref)
    # disarmed again
    expect_identical(rxSolve(.lin, .par, .ev, returnType = "data.frame"), .ref)
  })

  test_that("the start of an infusion reports the f() the solve applied to it", {
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 5, 6, 8),
      evid = c(1, 0, 1, 0, 0),
      amt = c(100, 0, 60, 0, 0),
      rate = c(20, 0, 0, 0, 0),
      dur = c(0, 0, 4, 0, 0),
      cmt = 1
    )
    .mod <- rxode2("f(central) <- 0.5 + 0.02 * t; cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)")
    .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)
    for (.t in c(0, 5)) {
      .f <- .r$recs[.r$recs[, "time"] == .t, "f"]
      expect_equal(unname(.f[!is.na(.f)]), 0.5 + 0.02 * .t, tolerance = 1e-12, label = paste(.t))
    }
  })

  # rxode2LinCmtDoseRec(), read in the callback, so after the subject's last record
  test_that("the f() of a bolus or multiply record is the one the solve applied, whatever f() reads", {
    # observations an hour before and after each multiply (elimination 0.1 per hour), and a dose after both: the history
    # has moved on in the callback
    .d <- data.frame(
      id = 1,
      time = c(0, 5, 6, 6, 7, 8, 9, 12, 20),
      evid = c(1, 0, 6, 0, 0, 6, 0, 1, 0),
      amt = c(100, 0, 0.4, 0, 0, 0.7, 0, 60, 0),
      cmt = 1,
      w = 1:9
    )
    for (.f in c("0.5", "0.5 + 0.02 * t + 0.1 * w", "1 / (1 + 0.3 * dosenum())", "0.5 + 0.1 * podo0(central) / 100")) {
      .mod <- rxode2(paste0(
        "f(central) <- ",
        .f,
        "; cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)"
      ))
      .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)
      .cp <- .r$sim$cp[match(c(5, 7, 9), .r$sim$time)]
      # the bolus at 0 is seen alone at 5
      expect_equal(unname(.r$recs[1, "f"]), .cp[1] * 10 * exp(0.5) / 100, tolerance = 1e-10, label = .f)
      expect_equal(
        unname(.r$recs[.r$recs[, "time"] %in% c(6, 8), "f"]),
        exp(0.2) * c(.cp[2] / .cp[1] / 0.4, .cp[3] / .cp[2] / 0.7),
        tolerance = 1e-10,
        label = .f
      )
    }
  })

  test_that("the stop of an infusion names the start it belongs to", {
    .mod <- rxode2("cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)")
    # equal rates, the second infusion ends first
    .d <- data.frame(id = 1, time = c(0, 2, 20), evid = c(1, 1, 0), amt = c(100, 30, 0), rate = c(10, 10, 0), cmt = 1)
    .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)$recs
    .r <- .r[.r[, "on"] >= 0, ]
    expect_equal(unname(.r[, "time"]), c(5, 10))
    expect_equal(unname(.r[, "start"]), c(2, 0))
    # a modeled duration: the stop too
    .mod <- rxode2("dur(central) <- 3; cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)")
    .d <- data.frame(id = 1, time = c(1, 20), evid = 1:0, amt = c(100, 0), rate = c(-2, 0), cmt = 1)
    .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)$recs
    expect_equal(unname(.r[, "time"]), c(1, 4))
    expect_equal(unname(.r[, "start"]), c(NA, 1))
  })

  test_that("a record that a reset cancels is reported as not applied", {
    .mod <- rxode2("alag(central) <- 2; cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)")
    for (.evid in c(1, 5, 6)) {
      # the record at 5 would arrive at 7, the reset at 6 cancels it; the one at 9 arrives
      .d <- data.frame(
        id = 1,
        time = c(0, 5, 6, 9, 20),
        evid = c(1, .evid, 3, .evid, 0),
        amt = c(100, 0.4, 0, 0.4, 0),
        cmt = 1
      )
      .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)$recs
      expect_equal(unname(.r[, "time"]), c(2, 7, 11), label = paste("evid", .evid))
      expect_equal(unname(.r[, "on"]), c(-1, -2, -1), label = paste("evid", .evid))
      expect_equal(unname(.r[, "f"]), c(1, NA, 1), label = paste("evid", .evid))
      .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L, resetCancelsPending = FALSE)$recs
      expect_equal(unname(.r[, "on"]), c(-1, -1, -1), label = paste("evid", .evid, "not cancelled"))
    }
  })

  test_that("a disarmed hook and a model with ODEs do not run it", {
    adjArm(.rxode2ptrs(), 6L)
    adjDisarm()
    rxSolve(.lin, .par, .ev, returnType = "data.frame")
    expect_identical(adjDisarm()$calls, integer(6))
    .ode <- rxode2("d/dt(depot) <- -ka * depot; d/dt(central) <- ka * depot - cl / v * central; cp <- central / v")
    expect_identical(.armed(.ode, .ev, .par, 6L)$calls, integer(6))
  })

  # A steady state may stop at a few iterated doses that agree to ssAtol/ssRtol.  The tape follows the closed form
  # only, so an armed solve must take that one, whatever the tolerance.
  test_that("an armed solve takes the closed-form steady state, not the iterated one", {
    .mod <- rxode2("cp <- linCmt(cl, v)")
    .k <- 0.1
    .tau <- 12
    .t <- c(1, 5, 11)
    .bolus <- 100 / 10 * exp(-.k * .t) / (1 - exp(-.k * .tau))
    # infusion of 4 h at rate 25 into 10 L, read after its end
    .inf <- 25 / (.k * 10) * (1 - exp(-.k * 4)) * exp(-.k * (.t - 4)) / (1 - exp(-.k * .tau))
    for (.ss in 1:2) {
      for (.rate in c(0, 25)) {
        .ev <- et(amt = 100, rate = .rate, ss = .ss, ii = .tau) |> et(.t)
        .use <- if (.rate > 0) .t > 4 else rep(TRUE, 3)
        .want <- (if (.rate > 0) .inf else .bolus)[.use]
        .err <- function(sim) max(abs(sim$cp[.use] / .want - 1))
        .plain <- rxSolve(.mod, c(cl = 1, v = 10), .ev, returnType = "data.frame", ssAtol = 1e-2, ssRtol = 1e-2)
        .r <- .armed(.mod, .ev, c(cl = 1, v = 10), 1L, ssAtol = 1e-2, ssRtol = 1e-2)
        expect_gt(.err(.plain), 1e-9) # the case does stop at the iterated steady state
        expect_lt(.err(.r$sim), 1e-12)
        expect_identical(.r$calls, 1L)
      }
    }
  })
})
