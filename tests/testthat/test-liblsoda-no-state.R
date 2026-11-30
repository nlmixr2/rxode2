rxTest({
  # nlmixr2est can hand liblsoda a subject solve with no ODE states (a peer
  # model whose only states are linCmt() ones, under neqOverride).
  # lsoda_prepare() refuses neq = 0; the per-thread context pool also freed a
  # context it had never prepared, and the error was raised on an OpenMP
  # worker.  The peer-solve test hook solves a narrower peer the way
  # nlmixr2est does.  It runs in a separate R process because the crash took
  # the session down.
  .noStateSolve <- function(cores) {
    .dev <- requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("rxode2")
    .path <- if (.dev) pkgload::pkg_path(system.file(package = "rxode2")) else ""
    callr::r(
      function(lib, dev, path, cores) {
        .libPaths(lib)
        if (dev) {
          pkgload::load_all(path, quiet = TRUE)
        } else {
          library(rxode2)
        }
        .m <- rxode2("d/dt(depot) <- -ka * depot\nd/dt(center) <- ka * depot - k * center")
        .ev <- et(amt = 100) |> et(0:2) |> et(id = 1:2)
        .s <- rxSolve(.m, .ev, c(ka = 1, k = 0.1), method = "liblsoda", cores = cores)
        .err <- tryCatch(
          {
            .Call("_rxode2_rxPeerSolveTest", rxModelVars(.m)$trans, 0L, PACKAGE = "rxode2")
            "no error"
          },
          error = function(e) conditionMessage(e)
        )
        # the next solve is unaffected
        .s2 <- rxSolve(.m, et(amt = 100) |> et(0:2), c(ka = 1, k = 0.1), method = "liblsoda", cores = cores)
        list(err = .err, center = .s2$center)
      },
      list(.libPaths(), .dev, .path, cores)
    )
  }

  test_that("a liblsoda subject solve with no ODE states is an R error naming the cause", {
    skip_if_not_installed("callr")
    skip_on_cran()
    for (.cores in 1:2) {
      .r <- .noStateSolve(.cores)
      expect_identical(.r$err, "liblsoda: the solve of subject 1 has no ODE states (neq = 0)", label = .cores)
      expect_equal(.r$center, 100 / 0.9 * (exp(-0.1 * 0:2) - exp(-(0:2))), tolerance = 1e-6, label = .cores)
    }
  })
})
