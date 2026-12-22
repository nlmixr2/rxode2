rxTest({
  # The hook of the linCmt() costate sweep (rxode2LinCmtAdjSet(), pointer slot 149): the C++ side arms it and counts
  # the calls and the tape rows of every subject.
  test_that("the hook of the linCmt() costate sweep has its slot in the pointer table", {
    expect_identical(names(.rxode2ptrs())[150], "rxode2LinCmtAdjSet")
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

  test_that("a disarmed hook and a model with ODEs do not run it", {
    adjArm(.rxode2ptrs(), 6L)
    adjDisarm()
    rxSolve(.lin, .par, .ev, returnType = "data.frame")
    expect_identical(adjDisarm()$calls, integer(6))
    .ode <- rxode2("d/dt(depot) <- -ka * depot; d/dt(central) <- ka * depot - cl / v * central; cp <- central / v")
    expect_identical(.armed(.ode, .ev, .par, 6L)$calls, integer(6))
  })
})
