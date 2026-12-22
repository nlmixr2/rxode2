rxTest({
  # The hook of the linCmt() costate sweep (rxode2LinCmtAdjArm(), pointer slot 149): the C++ side arms it and counts
  # the calls and the tape rows of every subject.
  test_that("the hook of the linCmt() costate sweep has its slot in the pointer table", {
    expect_identical(names(.rxode2ptrs())[150:151], c("rxode2LinCmtAdjArm", "rxode2LinCmtDoseRec"))
  })

  # the tape's entries come with rxode2lincmt's costate sweep; an older one has nothing to arm
  testthat::skip_if_not(
    exists(".lcAdjEig", envir = asNamespace("rxode2lincmt"), inherits = FALSE),
    "rxode2lincmt without the costate-sweep entries"
  )
  skip_on_cran()
  skip_if_not_installed("Rcpp")
  .inc <- function(p) paste0("-I", system.file("include", package = p))
  withr::local_envvar(c(PKG_CPPFLAGS = paste(.inc("rxode2"), .inc("lotri"), .inc("RcppArmadillo"))))
  Rcpp::sourceCpp(testthat::test_path("lincmt-adj-arm.cpp"), env = environment(), verbose = FALSE)

  # the solve of `mod` with the hook armed: list(calls, rows, sim)
  .armed <- function(mod, ev, par, nsub, ...) {
    adjArm(.rxode2ptrs(), nsub)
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

  # rxode2LinCmtDoseRec(), read for every dosing record in the callback
  test_that("the f() of a record and the start of a stopped infusion are those of the solve", {
    .mod <- rxode2("f(central) <- 0.5 + 0.02 * t + 0.1 * w; cp <- linCmtB(rx__PTR__, t, 1, 1, 0, -1, -1, 1, cl, v, 0, 0, 0, 0, 0)")
    # equal rates, the second infusion ends first
    .d <- data.frame(
      id = 1,
      time = c(0, 2, 4, 6, 8, 20),
      evid = c(1, 1, 0, 6, 5, 0),
      amt = c(120, 30, 0, 0.4, 30, 0),
      rate = c(10, 10, 0, 0, 0, 0),
      cmt = 1,
      w = c(1, 2, 3, 4, 5, 6)
    )
    .r <- .armed(.mod, .d, c(cl = 1, v = 10), 1L)$recs
    .t <- .r[, "time"]
    .value <- .t %in% c(6, 8)
    expect_equal(.r[.value, "f"], 0.5 + 0.02 * c(6, 8) + 0.1 * c(4, 5))
    .stop <- .r[, "on"] >= 0
    expect_equal(sum(.stop), 2)
    # lengths f() * 12 and f() * 3, f() read at the start of each
    .f <- 0.5 + c(0.1, 0.04 + 0.2)
    .start <- c(0, 2)[match(.r[.stop, "start"], c(0, 2))]
    expect_setequal(.start, c(0, 2))
    expect_equal(.t[.stop], .start + ifelse(.start == 0, 12 * .f[1], 3 * .f[2]))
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
