# The deprecation warning of the Omega^-1 handle is checked in test-syminv-deprecate.R
.oldSymInvWarned <- .rxSymInvEnv$warned
assign(
  "warned",
  c("rxSymInvCholCreate", "rxSymInvChol", "rxSymInvCholN", "rxBlockZeros"),
  envir = .rxSymInvEnv
)
rxTest({
  rxWithSeed(
    42,
    {
      dgs <- c("sqrt", "log", "identity")
      for (dg in dgs) {
        for (d in seq_len(rxSymInvCholN())) {
          test_that(sprintf("Omega Cholesky %sx%s, %s", d, d, dg), {
            ## Creating covariance matrix
            tmp <- matrix(rnorm(d^2), d, d)
            mcov <- tcrossprod(tmp, tmp)
            v <- suppressMessages(rxSymInvCholCreate(mcov, dg))
            expect_equal(v$ntheta, sum((lower.tri(mcov, TRUE)) * 1))
            expect_equal(length(v$xType), sum((lower.tri(mcov, TRUE)) * 1))
            expect_equal(v$omega, mcov, tolerance = 1e-4)
            expect_equal(v$omegaInv, solve(mcov), tolerance = 1e-4)
            expect_equal(v$chol.omegaInv, chol(solve(mcov)), tolerance = 1e-4)
            expect_equal(v$chol.omega, chol(mcov), tolerance = 1e-4)
            expect_equal(v$log.det.OMGAinv.5, 0.5 * log(det(solve(mcov))), tolerance = 1e-4)
            expect_equal(length(v$d.omegaInv), v$ntheta, tolerance = 1e-4)
            expect_equal(length(v$d.D.omegaInv), v$ntheta, tolerance = 1e-4)
            ## This is to make sure there is no run-time error in calculation
            expect_type(v$tr.28, "double")
            expect_type(v$omega.47, "list")
            if (d != 1) {
              expect_error(v$theta <- 3)
            } else {
              v$theta <- 3 # Should work
            }
          })
        }

        test_that("diagonal indicator give correct values", {
          tmp <- rxSymInvCholCreate(matrix(c(1, 0.9, 0, 0.9, 1, 0, 0, 0, 1), ncol = 3))
          expect_equal(tmp$theta.diag, c(TRUE, FALSE, TRUE, TRUE))
          tmp <- rxSymInvCholCreate(matrix(c(1, 0.9, 0.9, 1), ncol = 2))
          expect_equal(tmp$theta.diag, c(TRUE, FALSE, TRUE))
        })
      }
    }
  )
  test_that("an off-diagonal zero outside a block structure is a free parameter (#1365)", {
    ## opt-in while the released nlmixr2est still infers omega parameter
    ## positions from the zero pattern (see rxSymInvCreateC_)
    .rxSymInvBlockZeroFreeCallback(function() TRUE)
    on.exit(.rxSymInvBlockZeroFreeCallback(NULL), add = TRUE)
    .chk <- function(m, dg) {
      v <- suppressMessages(rxSymInvCholCreate(mat = m, diag.xform = dg))
      .n <- sum(lower.tri(m, TRUE))
      expect_equal(v$ntheta, .n)
      expect_length(v$theta, .n)
      if (dg == "sqrt") {
        expect_length(v$theta.diag, .n)
      }
      expect_equal(v$omega, m, ignore_attr = TRUE, tolerance = 1e-8)
      expect_equal(v$omegaInv, solve(m), ignore_attr = TRUE, tolerance = 1e-8)
      expect_length(v$d.omegaInv, .n)
      expect_length(v$d.D.omegaInv, .n)
    }
    m <- matrix(c(1, 0.1, 0.1, 0.1, 1, 0, 0.1, 0, 1), 3, 3)
    dimnames(m) <- list(paste0("e", 1:3), paste0("e", 1:3))
    for (dg in c("sqrt", "log", "identity")) {
      .chk(m, dg)
    }
    ## a permuted block pattern is not contiguous either
    .chk(matrix(c(1, 0, 0.1, 0, 1, 0, 0.1, 0, 1), 3, 3), "sqrt")
    ## near-singular SAEM Omega with one exact zero
    m <- unname(rbind(
      c(2.6563e-02, 2.3205e-02, 7.5781e-15, 7.5791e-15),
      c(2.3205e-02, 3.2003e-02, -3.0305e-14, -4.5475e-14),
      c(7.5781e-15, -3.0305e-14, 5.2647e-10, 0),
      c(7.5791e-15, -4.5475e-14, 0, 5.2647e-10)
    ))
    v <- suppressMessages(rxSymInvCholCreate(mat = m, diag.xform = "sqrt"))
    expect_equal(v$ntheta, 10L)
    expect_equal(v$omega, m, ignore_attr = TRUE, tolerance = 1e-6)
    ## a zero inside one block of a block diagonal Omega
    m <- lotri::lotri(a + b + c ~ c(1, 0.1, 1, 0.1, 0, 1), d ~ 2)
    v <- suppressMessages(rxSymInvCholCreate(mat = m, diag.xform = "sqrt"))
    expect_equal(v$ntheta, 7L)
    expect_equal(v$omega, unclass(m), ignore_attr = TRUE, tolerance = 1e-8)
  })

  test_that("derivatives of a non-block Omega with a zero match finite differences (#1365)", {
    .rxSymInvBlockZeroFreeCallback(function() TRUE)
    on.exit(.rxSymInvBlockZeroFreeCallback(NULL), add = TRUE)
    .fd <- function(r, th) {
      for (k in seq_along(th)) {
        .h <- 1e-6
        .p <- th
        .p[k] <- .p[k] + .h
        .q <- th
        .q[k] <- .q[k] - .h
        expect_equal(r$fn(th, as.integer(k)), (r$fn(.p, -1L) - r$fn(.q, -1L)) / (2 * .h), tolerance = 1e-6)
      }
    }
    m <- matrix(c(1, 0.1, 0.1, 0.1, 1, 0, 0.1, 0, 1), 3, 3)
    r <- rxSymInvCholCreate(m, diag.xform = "sqrt", create.env = FALSE)
    .fd(r, as.double(r$ini))
    ## a repeated block with an internal zero shares its master's thetas
    m2 <- lotri::lotriMat(list(m, m))
    r <- rxSymInvCholCreate(m2, diag.xform = "sqrt", create.env = FALSE, same = c(0L, 0L, 0L, 1L, 2L, 3L))
    expect_equal(r$fn(NULL, -2L), 6)
    th <- as.double(r$ini)
    expect_equal(r$fn(th, -1L), solve(m2), ignore_attr = TRUE, tolerance = 1e-8)
    .fd(r, th)
  })
})

test_that("theta.diag flags the diagonal thetas of chol(Omega^-1)", {
  skip_if_not_installed("lotri")
  .chk <- function(m, xform = "sqrt") {
    r <- rxSymInvCholCreate(m, diag.xform = xform)
    td <- r$theta.diag
    th <- r$theta
    expect_length(td, length(th))
    .u <- chol(solve(m))
    .d <- diag(.u)
    .d <- switch(xform, sqrt = sqrt(.d), log = log(.d), .d)
    expect_equal(sum(td), nrow(m))
    expect_equal(th[td], .d, tolerance = 1e-8)
  }
  withr::local_seed(209)
  .spd <- function(n) {
    x <- matrix(rnorm(n * n), n)
    crossprod(x) / n + diag(n)
  }
  for (n in 1:6) {
    .chk(.spd(n))
  }
  .chk(lotri::lotriMat(list(.spd(3), .spd(2), .spd(1))))
  .chk(lotri::lotriMat(list(.spd(4), .spd(3))))
  ## a zero inside a block is not a parameter
  r <- rxSymInvCholCreate(matrix(c(1, 0.1, 0.1, 0.1, 1, 0, 0.1, 0, 1), 3, 3), create.env = FALSE)
  expect_equal(r$fn(NULL, NULL), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  ## a SAME block has no thetas of its own, so no flags either
  m <- .spd(3)
  r <- rxSymInvCholCreate(lotri::lotriMat(list(m, m)), same = c(0L, 0L, 0L, 1L, 2L, 3L))
  expect_equal(r$theta.diag, c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(r$theta[r$theta.diag], sqrt(diag(chol(solve(m)))), tolerance = 1e-8)
  skip_on_cran()
  skip_if_not_installed("symengine")
  skip_if_not_installed("inline")
  .chk(.spd(3), "log")
  .chk(.spd(4), "identity")
  .chk(lotri::lotriMat(list(.spd(2), .spd(1))), "log")
})

assign("warned", .oldSymInvWarned, envir = .rxSymInvEnv)
