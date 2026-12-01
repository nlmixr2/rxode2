rxTest({
  .rxFromSEv <- function(txt, .s) {
    .b <- eval(parse(text = txt))
    rxFromSE(.b)
  }
  # ifelse() is a selection in the symengine translators (#2002): the C
  # translators take it (no R fallback), as the R walker does, and an R
  # function called ifelse in the caller's environment is never consulted.

  test_that("rxToSE() translates ifelse() in C as the R walker does", {
    .in <- c("ifelse(a > 1, b, c)", "ifelse((a==1)*(1-(b>2)), x^2, -y)", "exp(ifelse(a, b + 1, 2))")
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

  test_that("an R function named ifelse does not change the translation", {
    .f <- function() {
      ifelse <- function(...) base::ifelse(...)
      .s <- rxS(rxPrune("if (a == 1) x <- 2"))
      .rxFromSEv('assign("rxTmpX", with(.s, x), envir = .s)', .s)
    }
    expect_equal(.f(), "ifelse((a==1), 2, 0)")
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
})
