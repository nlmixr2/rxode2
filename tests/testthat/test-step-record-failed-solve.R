rxTest({
  # A failed inner solve of a subject drops that subject's older pending record: it must not be flushed into the
  # subject's slot and replayed by a later gradient.  The C entries of rxStepRec.cpp are driven the way est drives them.
  # (The singular-pivot path of the small-n LU, luFactorOrFail in rk4s.cpp, is a static function that only a step whose
  # matrix I/(h gamma) - J is exactly singular reaches; no model reaches that in floating point, so it has no test here.)
  test_that("a failed solve followed by a good one: the stale pending record is not replayed", {
    skip_on_cran()
    skip_on_os(c("windows", "mac"))
    skip_if_not_installed("Rcpp")
    # the rxode2 library loaded now (installed, or built by load_all)
    .so <- getLoadedDLLs()[["rxode2"]][["path"]]
    skip_if(is.null(.so) || !file.exists(.so), "rxode2.so not found")
    withr::local_envvar(c(PKG_CPPFLAGS = paste0("-I", system.file("include", package = "Rcpp"))))
    .ok <- !inherits(
      try(
        Rcpp::sourceCpp(testthat::test_path("step-rec-pending.cpp"), env = environment(), verbose = FALSE),
        silent = TRUE
      ),
      "try-error"
    )
    skip_if_not(.ok, "the driver does not compile here")
    expect_equal(stepRecPendingDrive(.so), c(1L, 0L, 0L, 1L, 1L, 1L, 1L, 0L, 0L, 0L, 1L, 1L, 0L, 0L, 1L, 0L))
  })
})

rxTest({
  test_that("replay is refused when any start component differs; segment storage is reported", {
    skip_on_cran()
    skip_on_os(c("windows", "mac"))
    skip_if_not_installed("Rcpp")
    .h <- testthat::test_path("../../src/rxStepRec.h")
    skip_if_not(file.exists(.h), "source tree not available")
    withr::local_envvar(c(PKG_CPPFLAGS = paste0("-I", system.file("include", package = "Rcpp"))))
    .ok <- !inherits(
      try(
        Rcpp::sourceCpp(testthat::test_path("step-rec-replay.cpp"), env = environment(), verbose = FALSE),
        silent = TRUE
      ),
      "try-error"
    )
    skip_if_not(.ok, "the driver does not compile here")
    expect_equal(stepRecReplayDrive(), c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L))
  })
})
