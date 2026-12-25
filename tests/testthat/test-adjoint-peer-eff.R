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
      if (.f != "par_solve.cpp") expect_true(all(grepl("int neqOde = eff - ", .l[.i], fixed = TRUE)), info = .f)
    }
    # par_solve.cpp: the generic loop's CVODE context counts the effective states
    .l <- .read("par_solve.cpp")
    expect_true(any(grepl("int neqOde = rxEffNeq(ind, op) - op->numLin", .l, fixed = TRUE)))
  })
  test_that("a peer with no ODE states is not refused for a missing CVODE context", {
    # the generic loop's guard counts the effective states, as rxGenericCtxInit() does
    .l <- .read("par_solve.cpp")
    .i <- grep("ctx == NULL && rxBaseMethod(op) == 21", .l, fixed = TRUE)
    expect_length(.i, 1L)
    expect_true(grepl("eff > op->numLin", .l[.i + 1L], fixed = TRUE))
    # cvode_solveWith1Pt() returns before it needs a context when there is nothing to integrate
    .l <- .read("cvode.cpp")
    .n <- grep("if (neqOde <= 0) { *xp_ptr = xout; *istate = 1; return; }", .l, fixed = TRUE)
    .c <- grep("if (!ctx_ptr) { *istate = -1;", .l, fixed = TRUE)
    expect_length(.n, 1L)
    expect_length(.c, 1L)
    expect_lt(.n, .c)
  })
  test_that("every solver leaves the linCmt() carry states out of the ODE state count", {
    # a solver that counts them integrates the closed-form carry slots as ODE states
    skip_if(!dir.exists(.src), "source tree not available (installed package)")
    for (.f in list.files(.src, pattern = "[.](cpp|c|h)$")) {
      .l <- .read(.f)
      .i <- grep("int neqOde = .*op->numLinSens", .l)
      expect_true(all(grepl("op->numLinCarry", .l[.i], fixed = TRUE)), info = .f)
    }
  })
})
