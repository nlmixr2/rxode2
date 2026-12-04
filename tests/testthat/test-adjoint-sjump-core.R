rxTest({
  # The forward tangent jump of a bolus (rk4sSJump::jump), the record layout the engines
  # build on: with slice tangents S_a = dx/dh_a stored at tan[a, k], a bolus into c with
  # F(h) and lag(h) moves them by  S_a += amt F_a e_c + (f(x-) - f(x+)) L_a.
  .probe <- function(tan, fa, la, xs, c, amt, fm, fp, y) {
    .Call(`_rxode2_rxAdjSJumpProbe`, tan, fa, la, xs, c, amt, fm, fp, y, PACKAGE = "rxode2")
  }
  test_that("a bolus moves the tangents by amt F_a and the lag transversality", {
    # two base states (indices 0, 1), two directions; S_{k,a} at y[2 + 2 a + k]
    tan <- matrix(c(2L, 4L, 3L, 5L), 2L, 2L) # row a, column k
    fa <- matrix(c(0.3, -0.1, 0, 0), 2L, 2L) # dF_c/dh_a at c = 0
    la <- matrix(c(0.2, 0.5, 0, 0), 2L, 2L) # dlag_c/dh_a
    fm <- c(-1.5, 0.75)
    fp <- c(-0.5, 0.25)
    y0 <- c(7, 8, 1, 2, 3, 4)
    y <- .probe(tan, fa, la, 0:1L, 0L, 10, fm, fp, y0)
    expect_equal(y[1:2], y0[1:2])
    for (a in 1:2) {
      expect_equal(y[tan[a, 1] + 1L], y0[tan[a, 1] + 1L] + 10 * fa[a, 1] + (fm[1] - fp[1]) * la[a, 1])
      expect_equal(y[tan[a, 2] + 1L], y0[tan[a, 2] + 1L] + (fm[2] - fp[2]) * la[a, 1])
    }
    # no lag, no F derivative: nothing moves
    z <- matrix(0, 2L, 2L)
    expect_identical(.probe(tan, z, z, 0:1L, 0L, 10, fm, fp, y0), y0)
    # a tangent that is not stored (-1) is skipped
    t1 <- tan
    t1[2, 2] <- -1L
    y1 <- .probe(t1, fa, la, 0:1L, 0L, 10, fm, fp, y0)
    expect_equal(y1[-(tan[2, 2] + 1L)], y[-(tan[2, 2] + 1L)])
    expect_equal(y1[tan[2, 2] + 1L], y0[tan[2, 2] + 1L])
    expect_error(.probe(tan, fa, la[, 1, drop = FALSE], 0:1L, 0L, 10, fm, fp, y0), "dimensions")
    # indices out of range are refused, never read or written
    expect_error(.probe(tan, fa, la, 0:1L, 2L, 10, fm, fp, y0), "dimensions")
    expect_error(.probe(tan, fa, la, c(0L, 2L), 0L, 10, fm, fp, y0), "dimensions")
    expect_error(.probe(tan, fa, la, 0:1L, 0L, 10, fm, fp, y0[1:5]), "dimensions")
    expect_error(.probe(tan + 0, fa, la, 0:1L, 0L, 10, fm, fp, y0), "types")
  })

  test_that("the event derivative block is emitted when a dosing modifier reads an hvp parameter", {
    skip_if_not_installed("symengine")
    .m <- "d/dt(depot) = -ka*depot\nd/dt(central) = ka*depot - k*central\nka = exp(lka)\nk = exp(lk + etae)"
    .e <- function(extra) {
      .rxAdjointExpand(
        paste(.m, extra, sep = "\n"),
        c("etae", "lka"),
        slots = FALSE,
        vjp = TRUE,
        jac = FALSE,
        hvp = "etae"
      )$text
    }
    # marker -(1000 ns + nh) - 0.5 = -2001.5 (ns = 2 states, nh = 1)
    .t <- .e("f(depot) = exp(lF + etae)")
    expect_true(any(grepl("rx__adjEv_0__=-2001.5", gsub(" ", "", .t), fixed = TRUE)))
    expect_false(any(grepl("rx__adjEv_", .e(""), fixed = TRUE)))
  })
})
