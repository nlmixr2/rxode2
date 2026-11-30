rxTest({
  # nlmixr2est can hand liblsoda a subject solve with no ODE states (a peer
  # model whose only states are linCmt() ones, under neqOverride).
  # lsoda_prepare() refuses neq = 0.  On the main thread outside a loop that
  # is an R error at once; on a worker it is recorded, the subject fails, and
  # the message is taken on the main thread after the loop.  The test hooks
  # solve a narrower peer the way nlmixr2est does, serially and on a team
  # whose threads name themselves with setRxThreadId().
  .nsM <- rxode2("d/dt(depot) <- -ka * depot\nd/dt(center) <- ka * depot - k * center")
  .nsP <- c(ka = 1, k = 0.1)
  .nsMsg <- function(id) sprintf("liblsoda: the solve of subject %d has no ODE states (neq = 0)", id)
  # center of one dose of 100 at t = 0, 1, 2
  .nsCenter <- 100 / 0.9 * (exp(-0.1 * 0:2) - exp(-(0:2)))
  .nsSetup <- function(cores) {
    invisible(rxSolve(.nsM, et(amt = 100) |> et(0:2) |> et(id = 1:4), .nsP, method = "liblsoda", cores = cores))
  }
  .nsNext <- function(cores) {
    rxSolve(.nsM, et(amt = 100) |> et(0:2), .nsP, method = "liblsoda", cores = cores, atol = 1e-10, rtol = 1e-10)$center
  }

  test_that("a liblsoda subject solve with no ODE states outside a loop is an R error naming the cause", {
    for (.cores in 1:2) {
      .nsSetup(.cores)
      expect_error(
        .Call("_rxode2_rxPeerSolveTest", rxModelVars(.nsM)$trans, 0L, PACKAGE = "rxode2"),
        .nsMsg(1),
        fixed = TRUE,
        label = .cores
      )
      expect_equal(.nsNext(.cores), .nsCenter, tolerance = 1e-8, label = .cores)
    }
  })

  test_that("on a worker it is recorded, the subjects fail, and it is taken after the loop", {
    skip_if_not(rxCores() >= 2L, "needs 2 threads")
    .nsSetup(2L)
    .r <- .Call("_rxode2_rxPeerSolveTeamTest", rxModelVars(.nsM)$trans, 0L, 2L, PACKAGE = "rxode2")
    # one of the four subjects' messages, whichever thread recorded first
    expect_true(.r$msg %in% .nsMsg(1:4))
    expect_true(.r$again)
    expect_true(all(.r$err != 0L))
    expect_true(.r$badSolve)
    expect_equal(.nsNext(2L), .nsCenter, tolerance = 1e-8)
  })

  test_that("on a one-thread external team the thread id alone defers it", {
    skip_if_not(rxCores() >= 2L, "needs 2 threads")
    .nsSetup(2L)
    # one thread is an inactive region: omp_in_parallel() is false there, so
    # only the id set with setRxThreadId() keeps the error from being raised
    .r <- .Call("_rxode2_rxPeerSolveTeamTest", rxModelVars(.nsM)$trans, 0L, 1L, PACKAGE = "rxode2")
    # one thread solves the subjects in order, so subject 1 records first
    expect_identical(.r$msg, .nsMsg(1))
    expect_true(.r$again)
    expect_true(all(.r$err != 0L))
    expect_true(.r$badSolve)
    expect_equal(.nsNext(2L), .nsCenter, tolerance = 1e-8)
  })
})
