# the linCmtB() translation cache never keeps an answer that depends on the caller's environment
rxTest({
  test_that("a node that calls the caller's function is not cached: the function is checked each time", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE)
    rxode2::rxSymEngineCacheReset()
    .n <- paste0("Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,g(v),0,0,0,0,0),cl)")
    g <- function(x) x
    .a <- tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e))
    g <- function(x, ...) x
    .b <- tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e))
    withr::local_options(rxode2.symengineCache = FALSE)
    rxode2::rxSymEngineCacheReset()
    .b0 <- tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e))
    expect_identical(.b, .b0)
  })

  test_that("caller-dependent text is never cached", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE)
    # 1: a space between the name and the bracket
    rxode2::rxSymEngineCacheReset()
    .n <- "Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,g (v),0,0,0,0,0),cl)"
    g <- function(x) x
    .a <- tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e))
    g <- function(x, ...) x
    .b <- tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e))
    withr::local_options(rxode2.symengineCache = FALSE)
    rxode2::rxSymEngineCacheReset()
    expect_identical(.b, tryCatch(rxode2::rxFromSE(.n), error = function(e) conditionMessage(e)))
    withr::local_options(rxode2.symengineCache = TRUE)
    expect_true(.rxSEcallerFree("a*b"))
    expect_false(.rxSEcallerFree("g (v)"))
    expect_false(.rxSEcallerFree("`g`(v)"))
    # 2: a registered derivative that captures a variable of the caller
    .d <- rxode2parseD()
    withr::defer(if (exists("gW2668", .d, inherits = FALSE)) rm("gW2668", envir = .d))
    .mk <- function(k) list(function(x) as.character(k))
    assign("gW2668", .mk(2), envir = .d)
    .rxSEinvalidate()
    expect_false(.rxSEcallerFree("gW2668(z)"))
    expect_true(.rxSEcallerFree("logspace_add(z,w)"))
    # 5: OutDec
    rxode2::rxSymEngineCacheReset()
    .n <- .lcNode("1.5")
    withr::local_options(rxode2.symengineCache = FALSE)
    .ref <- .rxFromSEtxt(.n)
    withr::local_options(rxode2.symengineCache = TRUE, OutDec = ",")
    .rxFromSEtxt(.n)
    expect_false(.rxSEcallerFree(.n))
    withr::local_options(OutDec = ".")
    expect_identical(.rxFromSEtxt(.n), .ref)
  })

  test_that("a linCmtB() second derivative leaves the caller's environment in place, cached or not", {
    skip_if_not_installed("symengine")
    g <- function(x) x
    .f <- function() {
      g <- function(x, ...) x
      tryCatch(
        rxFromSE("Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,v,0,0,0,0,0),cl,cl) + g(a)"),
        error = function(e) conditionMessage(e)
      )
    }
    for (.cache in c(FALSE, TRUE)) {
      withr::local_options(rxode2.symengineCache = .cache)
      rxSymEngineCacheReset()
      # both calls see .f()'s own g(), which is refused
      expect_match(.f(), "variable number of arguments")
      expect_match(.f(), "variable number of arguments")
    }
    # the derivative mode survives the nested translation
    .st <- .rxSEstate
    .old <- .st$fromNumDer
    withr::defer(.st$fromNumDer <- .old)
    .st$fromNumDer <- 2L
    .rxFromSEtxt("Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,v,0,0,0,0,0),cl,cl)")
    expect_identical(.st$fromNumDer, 2L)
  })

  test_that("the linCmtB() node cache is keyed on the C translator switch", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE)
    .x <- "Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,v,0,0,0,0,0),cl,cl)"
    rxSymEngineCacheReset()
    rxFromSE(.x)
    .st <- .rxSEstate
    .h <- .st$linHits
    withr::local_options(rxode2.symengineC = FALSE)
    rxFromSE(.x)
    expect_identical(.st$linHits, .h)
  })
})
