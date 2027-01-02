rxTest({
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

rxTest({
  test_that("an order 3 derivative of a function without a rule is refused by name", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.suppressSyntaxInfo = TRUE)
    myUdf <- function(x) exp(x)
    rxFun(myUdf)
    on.exit(rxRmFun("myUdf"), add = TRUE)
    if (exists("myUdf", envir = rxode2::rxode2parseD())) {
      rm("myUdf", envir = rxode2::rxode2parseD())
    }
    .d <- symengine::S(rxToSE("myUdf(x)"))
    for (k in 1:3) {
      .d <- symengine::D(.d, symengine::S("x"))
      for (m in c("forward", "central")) {
        if (k < 3) {
          .v <- eval(parse(text = rxFromSE(.d, unknownDerivatives = m)), list(x = 1, myUdf = exp))
          expect_equal(.v, exp(1), tolerance = 1e-3)
        } else {
          expect_error(rxFromSE(.d, unknownDerivatives = m), "order 3 of 'myUdf'")
        }
      }
    }
  })
})
