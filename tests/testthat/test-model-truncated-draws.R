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

  test_that("rxTcauchy() and riTcauchy() are truncated Cauchy draws", {
    .m <- rxode2("a = rxTcauchy(1, 2, 2, 9); b = riTcauchy(0, 1, -Inf, -1)")
    .s <- .solve(.m, 5000, seed = 1)
    .cdf <- function(l, u, ...) function(q) (pcauchy(q, ...) - pcauchy(l, ...)) / (pcauchy(u, ...) - pcauchy(l, ...))
    expect_gt(.ks(.s$a, .cdf(2, 9, 1, 2)), 0.001)
    expect_gt(.ks(.s$b, .cdf(-Inf, -1)), 0.001)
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
