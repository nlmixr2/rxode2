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

  test_that("the C translator and the R walker write the same llik*() derivatives", {
    .all <- function(useC) {
      withr::local_options(rxode2.symengineC = useC, rxode2.symengineCache = FALSE)
      unlist(lapply(.llikCases, function(.c) {
        .call <- .llikCall(.c, "llik")
        .p <- .c[[2]][1]
        c(.llikDeriv(.call, "x"), .llikDeriv(.call, .p, .p), .llikDeriv(.call, .p, .p, .p))
      }))
    }
    expect_identical(.all(TRUE), .all(FALSE))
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

  test_that("a user function is found after a higher-order derivative", {
    # named like stats::mad(), which the search found first
    mad <- function(z) z^2
    for (.useC in c(TRUE, FALSE)) {
      withr::local_options(rxode2.symengineC = .useC, rxode2.symengineCache = FALSE)
      .txt <- rxFromSE("Derivative(llikExp(x, rate), rate, rate, rate) + mad(x)")
      expect_match(.txt, "mad(x)", fixed = TRUE)
    }
  })
})
