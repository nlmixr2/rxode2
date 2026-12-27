rxTest({
  .solve <- function(mod, n, times = 0, params = NULL, ...) {
    suppressWarnings(rxSolve(mod, params, et(times) |> et(id = seq_len(n)), returnType = "data.frame", ...))
  }
  .ks <- function(x, y) suppressWarnings(stats::ks.test(x, y)$p.value)

  test_that("rxTnormAr() is the multivariate normal of rxRmvn()", {
    .m <- rxode2("y = rxTnormAr(t, 2, 0, Inf, 0.6)")
    .n <- 10000
    .y <- matrix(.solve(.m, .n, 0:2, seed = 3)$y, ncol = 3, byrow = TRUE)
    .r <- rxWithSeed(4, rxRmvn(.n, 0:2, 4 * 0.6^abs(outer(1:3, 1:3, "-")), lower = 0, upper = Inf))
    expect_true(all(.y > 0))
    for (.i in 1:3) {
      expect_gt(.ks(.y[, .i], .r[, .i]), 0.001)
    }
    expect_equal(cor(.y), unname(cor(.r)), tolerance = 0.1)
  })

  test_that("bounded ar() residuals are the unbounded ones that respect the bounds", {
    .f <- function() {
      ini({
        s <- 1
        r <- 0.8
      })
      model({
        cp <- 0.3 * t
        cp ~ add(s) + ar(r)
      })
    }
    .n <- 10000
    .free <- matrix(.solve(.f, .n, 0:3, seed = 1)$sim, ncol = 4, byrow = TRUE)
    .free <- .free[apply(.free > 0, 1, all), ]
    .y <- matrix(.solve(.f, .n, 0:3, c(rx.simLower.cp = 0), seed = 2)$sim, ncol = 4, byrow = TRUE)
    expect_true(all(.y > 0))
    for (.i in 1:4) {
      expect_gt(.ks(.free[, .i], .y[, .i]), 0.001)
    }
    expect_equal(cor(.y), cor(.free), tolerance = 0.1)
  })

  test_that("joint draws do not depend on threads or disturb other draws and columns", {
    .m <- rxode2("z=rxnorm(); y=rxTnormAr(z, 1, 0, Inf, 0.6); w=rxnorm(); y2=y+0*w")
    .a <- .solve(.m, 200, 0:4, seed = 5, cores = 1L)
    expect_identical(.a, .solve(.m, 200, 0:4, seed = 5, cores = 2L))
    expect_false(anyDuplicated(c(.a$z, .a$w)) > 0)
    expect_gt(.ks(c(.a$z, .a$w), stats::pnorm), 0.001)
    expect_equal(.a$y, .a$y2)
    expect_true(all(.a$y > 0))
    expect_equal(.a$time, rep(0:4, 200))
  })

  test_that("draws made while solving are given the record before", {
    .m <- rxode2("d/dt(a)=-0.1*a; y=rxTnormAr(0,1,0.5,Inf,0.8); if (time==2) {bolus(y, a, 0, 0, 0)}")
    .s <- .solve(.m, 200, 0:5, seed = 2)
    expect_true(all(.s$y >= 0.5))
    expect_equal(.s$a[.s$time == 3], .s$y[.s$time == 2] * exp(-0.1), tolerance = 1e-4)
  })

  test_that("a block that is too long is drawn record by record", {
    .m <- rxode2("y = rxTnormAr(0, 1, 0, Inf, 0.6)")
    expect_warning(.s <- rxSolve(.m, et(0:600), returnType = "data.frame"), "jointly")
    expect_true(all(.s$y >= 0))
  })

  test_that("rxTtAr() is the multivariate t of rxRmvt(), jointly and record by record", {
    .n <- 10000
    .ar <- 0.6^abs(outer(1:3, 1:3, "-"))
    .y <- matrix(.solve(rxode2("y = rxTtAr(4, t, 2, 0, Inf, 0.6)"), .n, 0:2, seed = 3)$y, ncol = 3, byrow = TRUE)
    .r <- rxWithSeed(4, rxRmvt(.n, 0:2, 4 * .ar, df = 4, lower = 0, upper = Inf))
    expect_true(all(.y > 0))
    # a dose given while solving needs the draws one at a time; without bounds these are the same distribution
    .p <- rxode2("d/dt(a) = -0.1*a; y = rxTtAr(4, 0, 1, -Inf, Inf, 0.6); if (time == 1) {bolus(y, a, 0, 0, 0)}")
    .z <- matrix(.solve(.p, .n, 0:2, seed = 5)$y, ncol = 3, byrow = TRUE)
    .rz <- rxWithSeed(6, rxRmvt(.n, rep(0, 3), .ar, df = 4))
    for (.i in 1:3) {
      expect_gt(.ks(.y[, .i], .r[, .i]), 0.001)
      expect_gt(.ks(.z[, .i], .rz[, .i]), 0.001)
    }
    expect_gt(.ks(rowSums(.y^2), rowSums(.r^2)), 0.001)
    expect_gt(.ks(rowSums(.z^2), rowSums(.rz^2)), 0.001)
    expect_equal(cor(.y, method = "spearman"), cor(.r, method = "spearman"), tolerance = 0.1)
  })

  test_that("a joint draw that depends on another one respects its own arguments", {
    .m <- rxode2({
      x <- rxTnormAr(0, 1, 0.5, 3, 0.5)
      y <- rxTnormAr(0, 1, x, x + 1, 0.5)
      z <- 0
      if (x > 1) {
        z <- rxTnormAr(0, 1, 1, 2, 0.5)
      }
    })
    expect_warning(.s <- rxSolve(.m, et(0:4) |> et(id = 1:200), seed = 1, returnType = "data.frame"), "jointly")
    expect_true(all(.s$y >= .s$x & .s$y <= .s$x + 1))
    expect_true(all(.s$z[.s$x > 1] >= 1))
    expect_true(all(.s$z[.s$x <= 1] == 0))
    expect_identical(.s, .solve(.m, 200, 0:4, seed = 1, cores = 2L))
    # the warning is not left for the next solve
    expect_no_warning(rxSolve(rxode2("x = rxTnormAr(0, 1, 0, 1, 0.5)"), et(0:4)))
  })

  test_that("a record without a draw ends the block", {
    .m <- rxode2("y = rxTnormAr(0, 1, 0, 2 - 3 * (t == 1), 0.9)")
    .p <- rxode2("d/dt(a) = -a; y = rxTnormAr(0, 1, 0, 2 - 3 * (t == 1), 0.9); if (time == 3) {bolus(1, a, 0, 0, 0)}")
    for (.i in list(.m, .p)) {
      .y <- matrix(.solve(.i, 4000, 0:3, seed = 1)$y, ncol = 4, byrow = TRUE)
      expect_true(all(is.na(.y[, 2])) && !anyNA(.y[, -2]))
      expect_lt(abs(cor(.y[, 1], .y[, 3])), 0.06)
    }
  })
})
