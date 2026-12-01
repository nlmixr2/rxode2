rxTest({
  # sdirk43s: the discrete-adjoint sdirk43 adapts its step as libode's sdirk43 (embedded order-3
  # estimate, OdeEmbedded controller); the adjoint transposes the accepted steps
  .fz <- function(m, n = 1L) invisible(.Call(`_rxode2_rxAutoFreeze`, as.integer(m), as.integer(n), PACKAGE = "rxode2"))
  .txt <- paste("param(lka, lvm, lkm, lk12, lk21, llag, lf)",
    "d/dt(depot) = -exp(lka)*depot",
    "d/dt(center) = exp(lka)*depot - exp(lvm)*center/(exp(lkm)+center) - exp(lk12)*center + exp(lk21)*periph",
    "d/dt(periph) = exp(lk12)*center - exp(lk21)*periph",
    "alag(depot) = exp(llag)", "f(depot) = 1/(1+exp(-lf))", sep = "\n")
  .cs <- c("lka", "lvm", "lkm", "lk12", "lk21", "llag", "lf")
  .pr <- c(lka = 0.2, lvm = 2, lkm = 1.5, lk12 = log(40), lk21 = log(20), llag = log(0.33), lf = 0.4)
  .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, cmt = "depot", time = 5) |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
  .mb <- rxode2(.txt)
  .rel <- function(a, b) max(abs(a - b) / pmax(abs(b), 1e-8))

  test_that("sdirk43s solves as sdirk43 (same adaptive steps)", {
    skip_on_cran()
    for (.tol in c(1e-6, 1e-9)) {
      .a <- rxSolve(.mb, .pr, .ev, method = "sdirk43s", atol = .tol, rtol = .tol, returnType = "data.frame")
      .b <- rxSolve(.mb, .pr, .ev, method = "sdirk43", atol = .tol, rtol = .tol, returnType = "data.frame")
      expect_lt(.rel(as.matrix(.a[, c("center", "periph")]), as.matrix(.b[, c("center", "periph")])), 1e-9)
    }
  })

  test_that("sdirk43s seeded adjoint = Richardson differences on its frozen steps (lag and F included)", {
    skip_on_cran()
    for (.jac in c(TRUE, FALSE)) {
      .x <- .rxAdjointExpand(.mb, .cs, stiff = TRUE, slots = FALSE, vjp = !.jac, jac = .jac)
      .m <- rxode2(.x$text)
      .v <- if (.jac) NULL else .rxAdjointVjpModel(.m, .x$vjpText)
      set.seed(3)
      .cov <- matrix(rnorm(8 * .x$ns), 8, .x$ns)
      .so <- list(method = "sdirk43s", atol = 1e-6, rtol = 1e-6)
      .g <- do.call(.rxAdjointSeeded, c(list(.m, .pr, .ev, .cov, .x$np), .so, list(vjp = .v)))
      expect_equal(.g$ok, 1L)
      .fz(1L)
      invisible(do.call(rxSolve, c(list(.m, .pr, .ev, returnType = "data.frame", addDosing = FALSE), .so)))
      .J <- function(p) {
        .fz(2L)
        .d <- do.call(rxSolve, c(list(.m, p, .ev, returnType = "data.frame", addDosing = FALSE), .so))
        sum(.cov * as.matrix(.d[, .x$st]))
      }
      .fd <- function(h) vapply(.cs, function(k) {
        .p <- .pr; .q <- .pr; .p[k] <- .p[k] + h; .q[k] <- .q[k] - h
        (.J(.p) - .J(.q)) / (2 * h)
      }, 0)
      .r <- (4 * .fd(5e-5) - .fd(1e-4)) / 3
      .fz(0L, 0L)
      expect_lt(.rel(as.vector(.g$grad), .r), 1e-6)
    }
  })
})
