rxTest({
  # value of a rxode2 derivative text at `at`; the llik<F>D<arg>() of rxode2ll are read from its R interface
  .llikEval <- function(txt, at) {
    .env <- list2env(as.list(at), parent = baseenv())
    .env$Rx_pow_di <- .env$Rx_pow <- function(x, y) x^y
    .env$tetragamma <- function(x) psigamma(x, 2)
    eval(str2lang(txt), .env)
  }

  # central differences of the compiled derivative with a step relative to the argument, extrapolated
  .llikRef <- function(f, at, v) {
    .d <- function(h) {
      .up <- .dn <- at
      .up[[v]] <- at[[v]] * (1 + h)
      .dn[[v]] <- at[[v]] * (1 - h)
      (f(.up) - f(.dn)) / (.up[[v]] - .dn[[v]])
    }
    (4 * .d(5e-4) - .d(1e-3)) / 3
  }

  .llikCases <- list(
    list(
      "Norm",
      c("mean", "sd"),
      llikNorm,
      list(c(x = 1.3, mean = 0.4, sd = 0.7), c(x = 2e-4, mean = 1e-4, sd = 3e-4))
    ),
    list("Pois", "lambda", llikPois, list(c(x = 3, lambda = 2.1), c(x = 1, lambda = 1e-5), c(x = 0, lambda = 1e-5))),
    list("Binom", "prob", llikBinom, list(c(x = 3, size = 10, prob = 0.4), c(x = 1, size = 10, prob = 1e-5))),
    list(
      "Nbinom",
      c("size", "prob"),
      llikNbinom,
      list(c(x = 3, size = 2.5, prob = 0.4), c(x = 1, size = 2.5, prob = 1e-4))
    ),
    list(
      "NbinomMu",
      c("size", "mu"),
      llikNbinomMu,
      list(c(x = 3, size = 2.5, mu = 4), c(x = 1, size = 2.5, mu = 1e-5))
    ),
    list(
      "Beta",
      c("shape1", "shape2"),
      llikBeta,
      list(c(x = 0.3, shape1 = 2, shape2 = 3), c(x = 0.3, shape1 = 1e-3, shape2 = 2))
    ),
    list(
      "T",
      c("df", "mean", "sd"),
      llikT,
      list(c(x = 1.3, df = 4, mean = 0.4, sd = 0.7), c(x = 3e-4, df = 4, mean = 1e-4, sd = 2e-4))
    ),
    list("Chisq", "df", llikChisq, list(c(x = 1.3, df = 4), c(x = 1.3, df = 1e-3))),
    list("Exp", "rate", llikExp, list(c(x = 1.3, rate = 0.8), c(x = 1e3, rate = 1e-3), c(x = 1e5, rate = 1e-5))),
    list("F", c("df1", "df2"), llikF, list(c(x = 1.3, df1 = 4, df2 = 6), c(x = 1.3, df1 = 1e-2, df2 = 6))),
    list("Geom", "prob", llikGeom, list(c(x = 3, prob = 0.3), c(x = 1e5, prob = 1e-5))),
    list(
      "Unif",
      c("alpha", "beta"),
      llikUnif,
      list(c(x = 1.3, alpha = 1, beta = 2), c(x = 2e-4, alpha = 1e-4, beta = 3e-4))
    ),
    list(
      "Weibull",
      c("shape", "scale"),
      llikWeibull,
      list(c(x = 1.3, shape = 1.5, scale = 2), c(x = 2e-4, shape = 1.5, scale = 1e-4))
    ),
    list(
      "Gamma",
      c("shape", "rate"),
      llikGamma,
      list(c(x = 1.3, shape = 2, rate = 1.5), c(x = 1e5, shape = 2, rate = 1e-5))
    ),
    list(
      "Cauchy",
      c("location", "scale"),
      llikCauchy,
      list(c(x = 1.3, location = 0.4, scale = 0.7), c(x = 3e-4, location = 1e-4, scale = 2e-4))
    )
  )

  # the compiled derivative with respect to `v`: rxode2ll names the column d<V>
  .llikFirst <- function(fun, v) {
    function(at) {
      .r <- do.call(fun, c(unname(as.list(at)), full = TRUE))
      .r[[match(tolower(paste0("d", v)), tolower(names(.r)))]]
    }
  }

  test_that("second derivatives of the llik*() functions are exact, small parameters included", {
    for (.c in .llikCases) {
      .args <- names(.c[[4]][[1]])
      .par <- setdiff(.c[[2]], "size")
      for (.pre in c("llik", "llikX")) {
        .call <- paste0(.pre, .c[[1]], "(", if (.pre == "llikX") "1, ", paste(.args, collapse = ", "), ")")
        for (.p in .par) {
          for (.v in .c[[2]]) {
            .z <- paste0("Derivative(", .call, ", ", .p, ", ", .v, ")")
            .txt <- rxFromSE(.z, unknownDerivatives = "error")
            expect_false(grepl("llik", .txt), info = .call)
            for (.at in .c[[4]]) {
              .ref <- .llikRef(.llikFirst(.c[[3]], .p), .at, .v)
              .scale <- max(abs(.ref), 1e-6 / abs(.at[[.p]] * .at[[.v]]))
              expect_lt(abs(.llikEval(.txt, .at) - .ref) / .scale, 1e-5, label = paste(.call, .p, .v, .at[[.p]]))
            }
          }
        }
      }
    }
  })

  test_that("the size of a negative binomial and the observation of a density have a first derivative", {
    .val <- function(fun, at) do.call(fun, c(unname(as.list(at)), full = TRUE))$fx
    for (.c in .llikCases) {
      .v <- if (.c[[1]] %in% c("Nbinom", "NbinomMu")) {
        "size"
      } else if (.c[[1]] %in% c("Pois", "Binom", "Geom")) {
        NULL
      } else {
        "x"
      }
      for (.w in .v) {
        .call <- paste0("llik", .c[[1]], "(", paste(names(.c[[4]][[1]]), collapse = ", "), ")")
        .z <- paste0("Derivative(", .call, ", ", .w, ")")
        .txt <- rxFromSE(.z, unknownDerivatives = "error")
        .at <- .c[[4]][[1]]
        expect_equal(
          .llikEval(.txt, .at),
          .llikRef(function(a) .val(.c[[3]], a), .at, .w),
          tolerance = 1e-6,
          info = .call
        )
      }
    }
  })

  test_that("a third derivative follows from the closed form", {
    .txt <- rxFromSE("Derivative(llikExp(x, rate), rate, rate, rate)", unknownDerivatives = "error")
    expect_equal(.llikEval(.txt, c(x = 1, rate = 1e-5)), 2e15, tolerance = 1e-12)
    .txt <- rxFromSE("Derivative(llikGamma(x, shape, rate), shape, shape, shape)", unknownDerivatives = "error")
    expect_equal(.llikEval(.txt, c(x = 1, shape = 2, rate = 1)), -psigamma(2, 2), tolerance = 1e-12)
  })

  test_that("the size of a negative binomial has second and third derivatives", {
    .at <- c(x = 3, size = 2.5, p = 0.4)
    for (.f in c("llikNbinom", "llikNbinomMu", "llikXNbinom", "llikXNbinomMu")) {
      .call <- paste0(.f, "(", if (startsWith(.f, "llikX")) "1, ", "x, size, p)")
      # the derivative of an order against differences of the order below it
      .txt <- vapply(
        1:3,
        function(n) {
          .z <- paste0("Derivative(", .call, ", ", paste(rep("size", n), collapse = ", "), ")")
          rxFromSE(.z, unknownDerivatives = "error")
        },
        ""
      )
      for (.n in 2:3) {
        .ref <- .llikRef(function(a) .llikEval(.txt[.n - 1L], a), .at, "size")
        expect_equal(.llikEval(.txt[.n], .at), .ref, tolerance = 1e-7, info = paste(.call, .n))
      }
    }
  })

  test_that("a size that depends on a parameter is served to the third derivative, compiled", {
    # tetragamma() and pentagamma() were not known when a nested derivative was converted a second time
    expect_equal(rxFromSE("tetragamma(x)"), "tetragamma(x)")
    expect_equal(rxFromSE("pentagamma(x)"), "pentagamma(x)")
    .s <- rxS("sz = exp(a)\nmu = 2 * exp(a)\ny = llikNbinomMu(k, sz, mu)")
    .d <- list(get("y", .s))
    for (.i in 1:3) {
      .d[[.i + 1L]] <- symengine::D(.d[[.i]], "a")
    }
    .txt <- vapply(.d, function(e) rxFromSE(e, unknownDerivatives = "error"), "")
    .m <- rxode2(paste0("k = 3\n", paste0("y", 0:3, " = ", .txt, collapse = "\n")))
    .val <- function(a) unlist(rxSolve(.m, c(a = a), et(0), returnType = "data.frame")[paste0("y", 0:3)])
    .h <- 1e-3
    .fd <- (8 * (.val(0.7 + .h) - .val(0.7 - .h)) - (.val(0.7 + 2 * .h) - .val(0.7 - 2 * .h))) / (12 * .h)
    expect_equal(unname(.val(0.7)[2:4]), unname(.fd[1:3]), tolerance = 1e-8)
  })

  test_that("a count is truncated in the derivatives, as in the value", {
    for (.z in c(
      "Derivative(llikPois(x, a), a, a)",
      "Derivative(llikGeom(x, a), a, a)",
      "Derivative(llikBinom(x, 9, a), a, a)",
      "Derivative(llikNbinom(x, 2.5, a), a, a)",
      "Derivative(llikNbinomMu(x, a, 4), a)"
    )) {
      .txt <- rxFromSE(.z, unknownDerivatives = "error")
      expect_equal(.llikEval(.txt, c(x = 2.7, a = 0.4)), .llikEval(.txt, c(x = 2, a = 0.4)), info = .z)
    }
    # and its own derivative is 0
    for (.f in c("llikPois(x, a)", "llikGeom(x, a)", "llikXGeom(1, x, a)", "llikBinom(x, 9, a)")) {
      .z <- paste0("Derivative(", .f, ", x)")
      expect_equal(rxFromSE(.z, unknownDerivatives = "error"), "0", info = .f)
    }
  })

  test_that("unknownDerivatives = 'error' reaches a higher-order derivative", {
    # gammapDera() has no registered derivative in its first argument
    .z <- "Derivative(gammapDera(a, z), a, a)"
    expect_error(rxFromSE(.z, unknownDerivatives = "error"))
    expect_match(rxFromSE(.z), "gammapDera", fixed = TRUE)
  })
})
