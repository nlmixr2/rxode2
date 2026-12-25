rxTest({
  # A model pool (nlmixr2est) solves several models through ind_solve(), each with its own right-hand side,
  # while the global dydt_liblsoda is the model loaded LAST.  A solver that reads the global integrates the
  # wrong model: with a wider one loaded last it writes past liblsoda's work arrays (savf into acor),
  # which showed as corrector failures, 13x more steps and a BDF switch in discrete-adjoint solves.
  # Two models cannot be pooled from R (rxSolve() reloads the globals), so the convention is asserted
  # against the sources, where it regresses.
  .src <- file.path("..", "..", "src")
  .read <- function(f) {
    .p <- file.path(.src, f)
    skip_if(!file.exists(.p), "source tree not available (installed package)")
    readLines(.p, warn = FALSE)
  }
  .fun <- function(l, start) {
    .i <- grep(start, l, fixed = TRUE)[1L]
    expect_false(is.na(.i))
    .j <- .i + which(l[-seq_len(.i)] == "}")[1L]
    l[.i:.j]
  }

  test_that("the liblsoda adjoint driver integrates the solved model's right-hand side", {
    .l <- .read("lsoda_adjoint.cpp")
    .f <- .fun(.l, "extern \"C\" void ind_liblsodaadj(rx_solve *rx, int solveid, t_dydt_liblsoda dydt_lls")
    expect_false(any(grepl("dydt_liblsoda,", .f, fixed = TRUE)))
    expect_true(any(grepl("ind_liblsodaadj_0(rx, op, opt, solveid, dydt_lls,", .f, fixed = TRUE)))
    .p <- .read("par_solve.cpp")
    expect_true(any(grepl("ind_liblsodaadj(rx, cid, dydt_lls, c_dydt, u_inis);", .p, fixed = TRUE)))
  })

  test_that("CVODE reads the right-hand side ind_solve() was given", {
    .c <- .read("cvode.cpp")
    expect_false(any(grepl("return dydt_liblsoda(", .c, fixed = TRUE)))
    .p <- .read("par_solve.cpp")
    expect_false(any(grepl("return dydt_liblsoda(t, y, ydot, data);", .p, fixed = TRUE)))
    expect_true(any(grepl(
      "rxCurDydtLiblsoda()(t, rxDydtState((int *)data, y), ydot, data)",
      .p,
      fixed = TRUE
    )))
  })

  test_that("the plain adjoint and CVODE solves still agree with liblsoda", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp <- center / v
    })
    .ev <- et(amt = 100, ii = 12, until = 24) |> et(seq(0, 24, by = 2))
    .p <- c(ka = 1.5, cl = 2.7, v = 31)
    .ref <- rxSolve(.m, .ev, .p, method = "liblsoda", atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    for (.meth in c("liblsodaadj", "cvode")) {
      .s <- rxSolve(.m, .ev, .p, method = .meth, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
      expect_equal(.s$cp, .ref$cp, tolerance = 1e-6)
    }
  })
})
