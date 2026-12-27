rxTest({
  .solve <- function(mod, n, times = 0, params = NULL, ...) {
    suppressWarnings(rxSolve(mod, params, et(times) |> et(id = seq_len(n)), returnType = "data.frame", ...))
  }
  .ks <- function(x, y) suppressWarnings(stats::ks.test(x, y)$p.value)

  test_that("rxTnorm() and rxTt() have the truncated distribution", {
    .m <- rxode2({
      a <- rxTnorm(1, 2, 2, 4)
      b <- rxTnorm(0, 1, 30, Inf)
      c <- rxTt(4, 0, 1, -Inf, -1)
      d <- rxTt(0.5, 0, 1, 3, 4)
      e <- rxTt(1, 0, 1, 5, Inf)
      f <- rxTnorm(0, 1, NA, Inf)
    })
    .s <- .solve(.m, 5000, seed = 1)
    .cdf <- function(p, l, u) function(q) (p(q) - p(l)) / (p(u) - p(l))
    expect_gt(.ks(.s$a, .cdf(function(q) pnorm(q, 1, 2), 2, 4)), 0.001)
    expect_true(all(.s$b >= 30))
    expect_equal(mean(.s$b), 30 + 1 / 30, tolerance = 1e-3)
    expect_gt(.ks(.s$c, .cdf(function(q) pt(q, 4), -Inf, -1)), 0.001)
    expect_gt(.ks(.s$d, .cdf(function(q) pt(q, 0.5), 3, 4)), 0.001)
    expect_gt(.ks(.s$e, .cdf(function(q) pt(q, 1), 5, Inf)), 0.001)
    expect_gt(.ks(.s$f, stats::pnorm), 0.001)
  })

  test_that("riTnorm() and riTt() draw once for each individual", {
    .m <- rxode2({
      a <- riTnorm(1, 2, 2, 4)
      b <- riTt(4, 0, 1, -Inf, -1)
      c <- riTnorm(NA, 1, 0, 1)
      d <- rinorm()
      d/dt(x) <- -a * x
      x(0) <- 1
    })
    .s <- .solve(.m, 5000, 0:2, seed = 1)
    .one <- .s[.s$time == 0, ]
    for (.v in c("a", "b", "d")) {
      expect_equal(.s[[.v]], rep(.one[[.v]], each = 3))
      expect_false(anyDuplicated(.one[[.v]]) > 0)
    }
    expect_true(all(is.na(.s$c)))
    expect_gt(.ks(.one$a, function(q) (pnorm(q, 1, 2) - pnorm(2, 1, 2)) / (pnorm(4, 1, 2) - pnorm(2, 1, 2))), 0.001)
    expect_gt(.ks(.one$b, function(q) pt(q, 4) / pt(-1, 4)), 0.001)
    # d/dt() sees the same value
    expect_equal(.s$x, exp(-.s$a * .s$time), tolerance = 1e-4)
    expect_identical(.s, .solve(.m, 5000, 0:2, seed = 1, cores = 2L))
  })

  test_that("model functions take named arguments", {
    .f <- function() {
      model({
        a <- rxTnorm(mean = 0, sd = 1, upper = 2, lower = 1)
        b <- rxTt(df = 4, mean = 0, sd = 1, lower = 1, upper = 2)
        c <- riTnorm(lower = 1, upper = 2, mean = 0, sd = 1)
        d <- riTt(4, 0, 1, upper = 2, lower = 1)
        e <- rxTnormAr(0, 1, phi = 0.5, lower = 1, upper = 2)
        f <- rxTnorm(lower = 1)
        g <- riTt(3, upper = -1)
        h <- rxTcauchy(location = 0, scale = 1, lower = 1, upper = 2)
        i <- riTcauchy(lower = 1, upper = 2)
        j <- rxTtAr(df = 4, phi = 0.5, lower = 1, upper = 2)
      })
    }
    .s <- .solve(.f, 20, 0:2, seed = 1)
    for (.v in c("a", "b", "c", "d", "e", "h", "i", "j")) {
      expect_true(all(.s[[.v]] >= 1 & .s[[.v]] <= 2))
    }
    expect_true(all(.s$f >= 1 & .s$g <= -1))
  })

  test_that("a draw that is not defined is NA, one without variance the mean", {
    .m <- rxode2("a=rxTnorm(0,1,2,1); b=rxTnorm(NA,1,0,1); c=rxTnormAr(0,1,0,1,1.5); d=rxTnorm(1,0,-9,9)")
    .s <- .solve(.m, 1)
    expect_true(all(is.na(c(.s$a, .s$b, .s$c))))
    expect_equal(.s$d, 1)
    for (.b in c("a=rxTnorm(0,1)", "a=rxTt(1,0,1)", "a=rxTnormAr(0,1,2,3)")) {
      expect_error(suppressMessages(rxode2(.b)), "arguments|syntax")
    }
  })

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

  test_that("rxTcauchy() and riTcauchy() are truncated Cauchy draws", {
    .m <- rxode2("a = rxTcauchy(1, 2, 2, 9); b = riTcauchy(0, 1, -Inf, -1)")
    .s <- .solve(.m, 5000, seed = 1)
    .cdf <- function(l, u, ...) function(q) (pcauchy(q, ...) - pcauchy(l, ...)) / (pcauchy(u, ...) - pcauchy(l, ...))
    expect_gt(.ks(.s$a, .cdf(2, 9, 1, 2)), 0.001)
    expect_gt(.ks(.s$b, .cdf(-Inf, -1)), 0.001)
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

  test_that("the R functions draw from the same distributions as the model", {
    rxWithSeed(1, {
      expect_gt(
        .ks(rxTnorm(1, 2, 2, 4, n = 5000), function(q) {
          (pnorm(q, 1, 2) - pnorm(2, 1, 2)) / (pnorm(4, 1, 2) - pnorm(2, 1, 2))
        }),
        0.001
      )
      expect_gt(.ks(rxTt(4, upper = -1, n = 5000), function(q) pt(q, 4) / pt(-1, 4)), 0.001)
      expect_gt(
        .ks(rxTt(0.5, lower = 1, upper = 3, n = 5000), function(q) {
          (pt(q, 0.5) - pt(1, 0.5)) / (pt(3, 0.5) - pt(1, 0.5))
        }),
        0.001
      )
      expect_gt(.ks(rxTcauchy(lower = 0, n = 5000), function(q) 2 * pcauchy(q) - 1), 0.001)
      expect_gt(.ks(rxTnorm(1, 2, NA, NA, n = 5000), function(q) pnorm(q, 1, 2)), 0.001)
      .a <- rxTnormAr(0:3, c(1, 2, 1, 1), lower = 0, phi = c(0, 0.5, 0, 0.5), n = 4000)
      .t <- rxTtAr(4, 0:1, lower = 0, phi = 0.5, n = 10)
    })
    expect_equal(dim(.a), c(4000L, 4L))
    expect_true(all(.a >= 0) && all(.t >= 0))
    expect_gt(cor(.a[, 1], .a[, 2]), 0.1)
    expect_lt(abs(cor(.a[, 2], .a[, 3])), 0.06)
    expect_error(rxTnorm(lower = 2, upper = 1), "below")
    expect_error(rxTnormAr(0:2, phi = c(0.1, 0.2)), "length")
  })
})
