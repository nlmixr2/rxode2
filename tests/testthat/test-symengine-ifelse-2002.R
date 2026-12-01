rxTest({
  .rxFromSEv <- function(txt, .s) {
    .b <- eval(parse(text = txt))
    rxFromSE(.b)
  }
  # ifelse() is a selection in the symengine translators (#2002): the C
  # translators take it (no R fallback), as the R walker does, and an R
  # function called ifelse in the caller's environment is never consulted.

  test_that("rxToSE() translates ifelse() in C as the R walker does", {
    .in <- c(
      "ifelse(a > 1, b, c)",
      "ifelse((a==1)*(1-(b>2)), x^2, -y)",
      "exp(ifelse(a, b + 1, 2))",
      "ifelse(THETA[1] > 1, ETA[2], THETA[3])"
    )
    .c <- .rxToSEC(.in)
    expect_false(anyNA(.c))
    .r <- vapply(.in, function(.x) .rxToSE(str2lang(.x)), character(1), USE.NAMES = FALSE)
    expect_identical(.c, .r)
  })

  test_that("rxFromSE() translates ifelse() in C as the R walker does", {
    .in <- c("ifelse(rxGt(a, 1), b, c)", "ifelse(rxEq(a, 1)*(1 - rxGt(b, 2)), x^2, -y)", "2*ifelse(a, 1, 0)")
    .c <- .rxFromSEC(.in)
    expect_false(anyNA(.c))
    .r <- vapply(.in, function(.x) .rxFromSE(str2lang(.x)), character(1), USE.NAMES = FALSE)
    expect_identical(.c, .r)
  })

  test_that("an R function named ifelse does not change the R walker's translation", {
    .f <- function() {
      ifelse <- function(...) base::ifelse(...)
      withr::with_options(list(rxode2.symengineC = FALSE), {
        c(rxToSE("ifelse(a > 1, b, c)"), rxFromSE("ifelse(rxGt(a, 1), b, c)"))
      })
    }
    expect_identical(.f(), c("ifelse(rxGt(a,1), b, c)", "ifelse((a>1), b, c)"))
  })

  test_that("a constant ifelse() folds the same in C and R", {
    .r <- function(x) {
      tryCatch(.rxFromSE(str2lang(x)), error = function(e) NA_character_)
    }
    # R folds or rejects these; C must decline them or agree
    .in <- c(
      "a + ifelse(rxGt(2, 1), 3, 4)",
      "2*ifelse(rxGt(2, 1), 1, 0)",
      "a + ifelse(1 - rxEq(1, 1), 2, 0)",
      "ifelse(rxEq(1, 1), 2, 3) + 1",
      "a*ifelse(rxGt(2, 1), 1e-06, 2)",
      "a + ifelse(rxGt(pi, 1), 2, 3)",
      "a + ifelse(rxGt(2, 1), pi, 0)",
      "a + ifelse(rxGt(2, 1), exp(2), 0)",
      "a*ifelse(rxGt(2, 1), exp(0), 0)",
      "a + ifelse(rxGt(2, 1), 3, Inf)",
      "ifelse(rxGt(2, 1), 3, NaN) + 1",
      "ifelse(a, b, NA)",
      "ifelse(a, b, NULL)",
      "ifelse(a, b, NA_complex_)",
      "ifelse(a, b, NA_real_)",
      "a + ifelse(rxGt(2, 1), 3, rx_f_NA_complex__)",
      "ifelse(a, b, in)",
      "ifelse(_x, 1, 2)",
      "ifelse(a, b, rxQ__Yes__rxQ)",
      "ifelse(a, b)",
      "Derivative(ifelse(c, a, b), a)",
      "Derivative(ifelse(c, a^2, b), c)",
      "Derivative(ifelse(c, a^2, b), a, a)",
      "a + Derivative(ifelse(rxGt(2, 1), x, y), x)",
      "2*Derivative(ifelse(rxGt(80, 70), eta, 0), eta)",
      "Derivative(ifelse(rxGt(2, 1), x, y), y) + 1",
      "a + Derivative(ifelse(x, rxGt(2, 1), 0), x)",
      "ifelse(a, b, rx_f_1_.e + NA*x)",
      "a + exp(rxGt(2, 1))",
      "a + ifelse(rxNot(0), 3, rx_f_1L_)",
      "ifelse(rxNot(0), 3, rx_f_1L_) + 1",
      "x^ifelse(rxNot(0), 1, rx_f_1L_)",
      "a + Derivative(ifelse(rxNot(0), x, y), x)",
      "a + Derivative(ifelse(rxMod(3, 2), x, y), x)",
      "a + exp(rxNot(0))",
      "a + exp(rxMod(3, 2))",
      "ifelse(rxGt(2, 1), 3, 4)",
      "1 + rxEq(1, rxQ___29_2ba__rxQ)",
      "a + exp(rxEq(1, rxQ___29_2ba__rxQ))",
      "1 + rxEq(rxQ___2ba__rxQ, rxQ___2ba__rxQ)"
    )
    .c <- .rxFromSEC(.in)
    .rr <- vapply(.in, .r, character(1), USE.NAMES = FALSE)
    .bad <- which(!is.na(.c) & (is.na(.rr) | .c != .rr))
    expect_equal(length(.bad), 0L, info = paste(.in[.bad], .c[.bad], .rr[.bad], collapse = "\n"))
    # with a variable there is nothing for R to fold: C takes it
    .in2 <- c("a + ifelse(rxGt(x, 1), 3, Inf)", "2*ifelse(x, 1, 0)", "ifelse(rxGt(x, pi), exp(2), NaN)")
    .c2 <- .rxFromSEC(.in2)
    expect_false(anyNA(.c2))
    expect_identical(.c2, vapply(.in2, .r, character(1), USE.NAMES = FALSE))
    expect_identical(rxFromSE("a + ifelse(rxGt(2, 1), 3, 4)"), "a+3")
  })

  test_that("rxToSE(envir=) binds ifelse on the C path as on the R path", {
    .bind <- function(.o) {
      .e <- new.env()
      withr::with_options(list(rxode2.symengineC = .o), try(rxToSE("y = ifelse(a, b, c)", envir = .e), silent = TRUE))
      sort(setdiff(ls(.e, all.names = TRUE), "..curCall"))
    }
    .c <- .bind(TRUE)
    expect_true("ifelse" %in% .c)
    expect_identical(.c, .bind(FALSE))
  })

  test_that("rxS() of a pruned model is the same with the C and R paths", {
    .m <- "td = tad()\nif (dosed == 0) td = 0\nif (WT > 70) {\n cl = exp(THETA[1] + ETA[1])\n} else {\n cl = exp(THETA[2])\n}\ny = ifelse(td > 1, cl, -td)"
    .p <- rxPrune(.m)
    .f <- function(.o) {
      withr::with_options(list(rxode2.symengineC = .o), {
        .s <- rxS(.p)
        c(
          .rxFromSEv('assign("rxTmpX", with(.s, td), envir = .s)', .s),
          .rxFromSEv('assign("rxTmpX", with(.s, cl), envir = .s)', .s),
          .rxFromSEv('assign("rxTmpX", with(.s, y), envir = .s)', .s)
        )
      })
    }
    expect_identical(.f(TRUE), .f(FALSE))
  })

  test_that("ifelse() with the wrong number of arguments is an error, not a user function", {
    .f <- function() {
      ifelse <- function(u, v) u + v
      withr::with_options(list(rxode2.symengineC = FALSE), {
        expect_error(rxFromSE("a + ifelse(x, y)"), "3 arguments")
        expect_error(.rxToSE(str2lang("ifelse(x, y)")), "3 arguments")
      })
      expect_error(rxFromSE("a + ifelse(rxGt(2, 1), 3, 4) + ifelse(x, y)"), "3 arguments")
    }
    .f()
  })

  test_that("a pruned negated condition differentiates (#2002)", {
    .d <- function(naSafe) {
      .s <- rxS(rxPrune("if (!dosed) cl <- exp(tcl + eta.cl)", naSafe = naSafe))
      .rxFromSEv('assign("rxTmpD", with(.s, D(cl, eta.cl)), envir = .s)', .s)
    }
    expect_equal(.d(TRUE), "exp(eta.cl+tcl)*ifelse((!(dosed)), 1, 0)")
    expect_equal(.d(FALSE), "exp(eta.cl+tcl)*(!(dosed))")
  })

  test_that("second derivatives of a pruned ifelse() match the indicator form (#2002)", {
    .m <- "if (WT > 70) {\n  cl <- exp(tcl + eta.cl)*WT\n} else {\n  cl <- exp(tcl + 2*eta.cl)\n}"
    .d2 <- function(naSafe, wrt2) {
      .s <- rxS(rxPrune(.m, naSafe = naSafe))
      .t <- .rxFromSEv(paste0('assign("rxTmpD", with(.s, D(D(cl, eta.cl), ', wrt2, ')), envir = .s)'), .s)
      expect_false(grepl("e-06", .t, fixed = TRUE))
      .f <- function(WT, tcl, eta.cl) {
        Rx_pow_di <- function(a, b) a^b
        eval(parse(text = .t))
      }
      c(.f(80, 0.1, 0.2), .f(60, 0.1, 0.2), .f(70.05, 0.1, 0.2))
    }
    expect_equal(.d2(TRUE, "eta.cl"), .d2(FALSE, "eta.cl"))
    expect_equal(.d2(TRUE, "WT"), .d2(FALSE, "WT"))
  })
})
