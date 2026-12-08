rxTest({
  # liblsoda decides a switch Adams -> BDF after an accepted step.  When that step
  # is the last one of an lsoda() call (it reached tout), the switch has to be
  # completed at the start of the next call, as Fortran LSODA does (JSTART = -1
  # kept in common); otherwise the solve goes on with the BDF Newton iteration
  # and the Adams coefficients.  Robertson's problem with outputs denser than the
  # step size around the switch puts the switch on an output time.
  test_that("liblsoda completes a method switch decided on the last step of a call (matches Fortran LSODA)", {
    .m <- rxode2({
      d/dt(y1) <- -0.04 * y1 + 1e4 * y2 * y3
      d/dt(y2) <- 0.04 * y1 - 1e4 * y2 * y3 - 3e7 * y2^2
      d/dt(y3) <- 3e7 * y2^2
      y1(0) <- 1
    })
    .ev <- et(c(seq(0, 0.01, by = 1e-4), seq(0.02, 1, by = 0.01), 2:40))
    .s <- function(method) {
      .o <- as.data.frame(rxSolve(.m, NULL, .ev, method = method, atol = 1e-6, rtol = 1e-6, maxsteps = 1e6))
      as.matrix(.o[, c("y1", "y2", "y3")])
    }
    .lib <- .s("liblsoda")
    .ftn <- .s("lsoda")
    # same algorithm, same tolerances: the two agree to roundoff (1.3e-2 before the fix)
    .rel <- max(abs(.lib - .ftn) / (abs(.ftn) + 1e-6 * max(abs(.ftn))))
    expect_lt(.rel, 1e-8)
  })
})
