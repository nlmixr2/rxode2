rxTest({
  # A model solved as a peer in a larger model's pool (nlmixr2est: neqOverride) has rxEffNeq() < op->neq.  The
  # steady-state period replay of the adjoint drivers sizes its state vectors with the solve's own state count and must
  # hand rks_step_interval() that count too (op->neq - numLin... is the pool model's: the replay read and integrated
  # past the end of the vector, a heap-buffer-overflow under ASan).  Two models cannot be pooled from R (rxSolve()
  # reloads the globals), so the convention is asserted against the sources, where it regresses.
  .src <- file.path("..", "..", "src")
  .read <- function(f) {
    .p <- file.path(.src, f)
    skip_if(!file.exists(.p), "source tree not available (installed package)")
    readLines(.p, warn = FALSE)
  }
  test_that("the steady-state replays count the solve's own states, not the pool model's", {
    for (.f in c("lsoda_adjoint.cpp", "rk4s.cpp", "cvodes_adjoint.cpp", "par_solve.cpp")) {
      .l <- .read(.f)
      .i <- grep("int neqOde = ", .l, fixed = TRUE)
      expect_true(length(.i) >= 1L, info = .f)
      expect_false(any(grepl("int neqOde = op->neq", .l[.i], fixed = TRUE)), info = .f)
      # (par_solve.cpp: every count of the solve's own states starts from the effective count or the caller's own)
      expect_false(any(grepl("int neqOde = op->neq", .l[.i], fixed = TRUE)), info = .f)
      if (.f != "par_solve.cpp") expect_true(all(grepl("int neqOde = eff - ", .l[.i], fixed = TRUE)), info = .f)
    }
  })
})
