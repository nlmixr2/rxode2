rxTest({
  .discrete <- c("Pois", "Binom", "Nbinom", "NbinomMu", "Geom")

  # "llikX<F>(1, x, ...)" or "llik<F>(x, ...)" of a case
  .llikCall <- function(case, pre) {
    .arg <- paste(names(case[[4]][[1]]), collapse = ", ")
    paste0(pre, case[[1]], "(", if (pre == "llikX") "1, ", .arg, ")")
  }

  .llikDeriv <- function(call, ...) {
    .z <- paste0("Derivative(", call, ", ", paste(c(...), collapse = ", "), ")")
    rxFromSE(.z, unknownDerivatives = "error")
  }

  test_that("mixed derivatives agree in either order, the observation and size included", {
    for (.c in .llikCases) {
      .at <- .c[[4]][[1]]
      .var <- c(if (!(.c[[1]] %in% .discrete)) "x", .c[[2]])
      # the variables whose first derivative is an expression, not a compiled function
      .own <- intersect(.var, c("x", "size"))
      for (.pre in c("llik", "llikX")) {
        .call <- .llikCall(.c, .pre)
        for (.u in .own) {
          .first <- .llikDeriv(.call, .u)
          for (.v in .var) {
            .ref <- .llikRef(function(a) .llikEval(.first, a), .at, .v)
            .info <- paste(.call, .u, .v)
            expect_equal(.llikEval(.llikDeriv(.call, .u, .v), .at), .ref, tolerance = 1e-5, info = .info)
            expect_equal(.llikEval(.llikDeriv(.call, .v, .u), .at), .ref, tolerance = 1e-5, info = .info)
          }
        }
      }
    }
  })

  test_that("the derivative in a count is 0 and the size of the binomial is truncated", {
    for (.c in Filter(function(.c) .c[[1]] %in% .discrete, .llikCases)) {
      for (.pre in c("llik", "llikX")) {
        expect_equal(.llikDeriv(.llikCall(.c, .pre), "x"), "0", info = .c[[1]])
      }
    }
    .txt <- .llikDeriv("llikBinom(x, n, a)", "a", "a")
    expect_equal(.llikEval(.txt, c(x = 2, n = 9.7, a = 0.4)), .llikEval(.txt, c(x = 2, n = 9, a = 0.4)))
  })

  # one variable each: C leaves a chain of them to the R walker
  .expectSameTranslation <- function(z, mode) {
    # NA when C declines, which rxFromSE() hides
    .cTxt <- .rxFromSEC(z, c(error = 0L, forward = 1L, central = 2L)[[mode]])
    withr::local_options(rxode2.symengineC = FALSE, rxode2.symengineCache = FALSE)
    expect_identical(.cTxt, rxFromSE(z, unknownDerivatives = mode), info = z)
  }

  test_that("the C translator and the R walker write the same llik*() derivatives", {
    for (.c in .llikCases) {
      for (.pre in c("llik", "llikX")) {
        .call <- .llikCall(.c, .pre)
        for (.v in c("x", .c[[2]])) {
          .expectSameTranslation(paste0("Derivative(", .call, ", ", .v, ")"), "error")
        }
        for (.p in setdiff(.c[[2]], "size")) {
          .first <- sub("(", paste0("D", .p, "("), .call, fixed = TRUE)
          for (.v in c("x", .c[[2]])) {
            .expectSameTranslation(paste0("Derivative(", .first, ", ", .v, ")"), "error")
          }
        }
      }
    }
  })

  test_that("the central difference has the sign of the derivative in C and in R", {
    .z <- "Derivative(gammapDera(a, z), a)"
    .expectSameTranslation(.z, "central")
    expect_match(rxFromSE(.z, unknownDerivatives = "central"), "^\\(gammapDera\\(a\\+")
  })

  test_that("the derivatives of every density compile to the value of their text", {
    .txt <- .ref <- .par <- NULL
    for (.c in .llikCases) {
      .at <- .c[[4]][[1]]
      .p <- .c[[2]][length(.c[[2]])]
      .t <- c(.llikDeriv(.llikCall(.c, "llik"), "x"), .llikDeriv(.llikCall(.c, "llikX"), .p, .p))
      if (.c[[1]] == "Gamma") {
        .t <- c(.t, .llikDeriv(.llikCall(.c, "llik"), rep("shape", 4)))
        expect_match(.t[3], "pentagamma", fixed = TRUE)
      }
      .ref <- c(.ref, vapply(.t, .llikEval, 0, at = .at))
      # every density has parameters of its own in the one model
      for (.v in names(.at)) {
        .t <- gsub(paste0("\\b", .v, "\\b"), paste0(.v, .c[[1]]), .t, perl = TRUE)
      }
      .txt <- c(.txt, .t)
      .par <- c(.par, stats::setNames(.at, paste0(names(.at), .c[[1]])))
    }
    .n <- paste0("out", seq_along(.txt))
    # a bare 0 (a count density in x) would declare a parameter: add a zero that reads the time
    .m <- rxode2(paste(.n, "=", .txt, "+ 0 * t", collapse = "\n"))
    .r <- rxSolve(.m, .par, et(0), returnType = "data.frame")
    expect_equal(unlist(.r[.n], use.names = FALSE), unname(.ref), tolerance = 1e-10)
  })

  test_that("second derivatives are finite at a boundary of the support, compiled", {
    # the zero count multiplies 1/0^2, which the generated code guards
    .m <- rxode2(paste0(
      "pois = ",
      .llikDeriv("llikPois(x, lam)", "lam", "lam"),
      "\nbin0 = ",
      .llikDeriv("llikBinom(x, 5, p0)", "p0", "p0"),
      "\nbin1 = ",
      .llikDeriv("llikBinom(n, 5, p1)", "p1", "p1")
    ))
    .r <- rxSolve(.m, c(x = 0, lam = 0, p0 = 0, n = 5, p1 = 1), et(0), returnType = "data.frame")
    expect_equal(c(.r$pois, .r$bin0, .r$bin1), c(0, -5, -5))
  })

  test_that("a user function is found after and inside a higher-order derivative", {
    # named like stats::mad(), which the search found first
    mad <- function(z) z^2
    for (.useC in c(TRUE, FALSE)) {
      withr::local_options(rxode2.symengineC = .useC, rxode2.symengineCache = FALSE)
      .txt <- rxFromSE("Derivative(llikExp(x, rate), rate, rate, rate) + mad(x)")
      expect_match(.txt, "mad(x)", fixed = TRUE)
      # and inside of one
      expect_match(rxFromSE("Derivative(mad(x), x, x)"), "mad(", fixed = TRUE)
    }
  })
})
