rxTest({
  # Two models with the same parameters run alternately on ONE individual and ONE
  # block (a caller's, as nlmixr2est's pool attaches them, or rxode2's own thread
  # slice): each must get its own values, whoever filled the block before.  The
  # C++ side drives the generated functions directly.
  test_that("a block filled by one model is never read by another (#1726)", {
    skip_on_cran()
    skip_if_not_installed("Rcpp")
    .inc <- function(p) paste0("-I", system.file("include", package = p))
    .flags <- paste(.inc("rxode2"), .inc("Rcpp"), .inc("lotri"), .inc("RcppArmadillo"))
    withr::local_envvar(c(PKG_CPPFLAGS = .flags))
    .src <- testthat::test_path("subj-const-owner.cpp")
    .ok <- !inherits(try(Rcpp::sourceCpp(.src, env = environment(), verbose = FALSE), silent = TRUE), "try-error")
    skip_if_not(.ok, "the driver does not compile here")
    # same parameter layout, different values at the same block positions
    A <- rxode2("a <- exp(p1 + eta1); b <- 2 * p2; d/dt(x) <- -a * x + b; r <- a + 100 * b")
    B <- rxode2("a <- 3 * exp(p1 + eta1); b <- 5 * p2; d/dt(x) <- -a * x + b; r <- a + 100 * b")
    # a different layout: one extra subject-level line first
    C <- rxode2("z <- exp(p1 * 0 + eta1 * 0 + p2); a <- exp(p1 + eta1) + z; b <- 7 * p2; d/dt(x) <- -a * x + b; r <- a + 100 * b")
    ev <- et(amt = 1, cmt = "x") |> et(1) |> et(id = 1)
    pr <- c(p1 = 0.3, p2 = 1.7, eta1 = -0.2)
    chk <- function(X, Y) {
      rxode2::rxSolve(X, ev, params = pr, .setupOnly = 1L)
      mvA <- rxModelVars(X)
      mvB <- rxModelVars(Y)
      nb <- max(mvA$flags[["subjConst"]], mvB$flags[["subjConst"]])
      # the expected values from the formulas, per model
      f <- function(id, x = 0.5) {
        a <- list(A = exp(0.3 - 0.2), B = 3 * exp(0.3 - 0.2), C = exp(0.3 - 0.2) + exp(1.7))[[id]]
        b <- list(A = 2 * 1.7, B = 5 * 1.7, C = 7 * 1.7)[[id]]
        z <- exp(1.7)
        if (id == "C") {
          c(yd = -a * x + b, a = z, b = a, r = b)
        } else {
          c(yd = -a * x + b, a = a, b = b, r = a + 100 * b)
        }
      }
      ids <- c(deparse(substitute(X)), deparse(substitute(Y)))
      # dydt x3, then the other model, alternating; and one model marking the
      # block before the other fills it (the tag must not depend on the layout)
      opsL <- list(
        c(0, 0, 0, 2, 3, 2, 0, 1, 3, 2, 2, 0, 1, 3, 3, 1, 0, 2, 0, 3),
        c(0, 2, 2, 0, 0, 1, 2, 3),
        c(2, 0, 0, 2, 2, 3, 0, 1)
      )
      bad <- 0L
      .ptrs <- .rxode2ptrs()
      .par <- unname(pr[mvA$params])
      for (ops in opsL) {
        for (att in 0:1) {
          o <- advRun(.ptrs, mvA$trans, mvB$trans, nb, as.integer(ops), .par, att, 0.5)
          for (i in seq_along(ops)) {
            k <- ops[i] %/% 2 + 1L
            kind <- ops[i] %% 2
            e <- f(ids[k])
            got <- if (kind == 0) o[i, 1] else c(o[i, 2], o[i, 3], o[i, 4])
            want <- if (kind == 0) e[["yd"]] else unname(e[c("a", "b", "r")])
            if (!isTRUE(all.equal(unname(got), unname(want), tolerance = 1e-14))) bad <- bad + 1L
          }
        }
      }
      bad
    }

    expect_identical(chk(A, B), 0L)
    expect_identical(chk(A, C), 0L)
    expect_identical(chk(C, A), 0L)
  })
})
