rxTest({
  .lcNode <- function(vol = "v", sub = "") {
    paste0(
      "Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,",
      vol,
      ",0,0,0,0,0),cl",
      sub,
      ")"
    )
  }

  .lcTxt <- c(
    paste0(
      "exp(2*ETA_2_)*Subs(Derivative(linCmtB(rx__PTR__, t, 2.0, 1.0, 1.0, -1.0, -1.0, 1.0, ",
      "exp(ETA_1_)*THETA_1_, _xi_10, 0.0, 0.0, 0.0, 0.0, exp(ETA_3_)*THETA_3_), _xi_10, _xi_10), ",
      "(_xi_10), (exp(ETA_2_)*THETA_2_))"
    ),
    paste0(
      "Subs(Derivative(linCmtB(rx__PTR__, t, 2.0, 1.0, 1.0, -1.0, -1.0, 1.0, ",
      "exp(ETA_1_)*THETA_1_, _xi_10, 0.0, 0.0, 0.0, 0.0, exp(ETA_3_)*THETA_3_), _xi_10, _xi_10), ",
      "(_xi_10), (exp(ETA_2_)*THETA_2_))*THETA_4_ + ETA_1_"
    ),
    .lcNode(),
    .lcNode("v", ",cl"),
    .lcNode("10+Derivative(rxGt(z,0),z)")
  )

  ## every text under one mode of the event-sensitivity switch and of unknown derivatives
  .lcRun <- function(cache, zero, mode, txts = .lcTxt) {
    withr::local_options(rxode2.symengineCache = cache)
    .st <- .rxSEstate
    .old <- list(.st$stepZeroD, .st$fromNumDer)
    on.exit({
      .st$stepZeroD <- .old[[1]]
      .st$fromNumDer <- .old[[2]]
    })
    .st$stepZeroD <- zero
    .st$fromNumDer <- c(error = 0L, forward = 1L, central = 2L)[[mode]]
    vapply(
      txts,
      function(x) {
        tryCatch(paste(.rxFromSEtxt(x), collapse = "\n"), error = function(e) paste("ERR", conditionMessage(e)))
      },
      ""
    )
  }

  test_that("the linCmtB() caches give the uncached translation byte for byte in every mode", {
    skip_if_not_installed("symengine")
    .modes <- expand.grid(zero = c(FALSE, TRUE), mode = c("error", "forward", "central"), stringsAsFactors = FALSE)
    rxode2::rxSymEngineCacheReset()
    .ref <- lapply(seq_len(nrow(.modes)), function(i) .lcRun(FALSE, .modes$zero[i], .modes$mode[i]))
    rxode2::rxSymEngineCacheReset()
    .st <- .rxSEstate
    # the modes in turn on one cache, then in reverse order: no mode may see another mode's answer
    for (.ord in list(seq_len(nrow(.modes)), rev(seq_len(nrow(.modes))))) {
      for (i in .ord) {
        expect_identical(.lcRun(TRUE, .modes$zero[i], .modes$mode[i]), .ref[[i]])
      }
    }
    # the second pass over the modes was served from the cache
    .h <- .st$linHits
    expect_identical(.lcRun(TRUE, TRUE, "forward"), .ref[[which(.modes$zero & .modes$mode == "forward")]])
    expect_gt(.st$linHits, .h)
    # the event-sensitivity mode changes the answer where a comparison is derived
    expect_false(identical(.ref[[1]][5], .ref[[2]][5]))
    # (the unknown-derivative mode is reset by every rxFromSE() call, so it is exercised by
    # the next test, through unknownDerivatives=, not by this matrix)
    # restoring the switches leaves their type alone
    .st <- .rxSEstate
    .st$stepZeroD <- TRUE
    .lcRun(TRUE, FALSE, "forward", .lcTxt[1])
    expect_identical(.st$stepZeroD, TRUE)
    .st$stepZeroD <- FALSE
  })

  test_that("rxFromSE() with a linCmtB() derivative is the same cached and uncached, also nested", {
    skip_if_not_installed("symengine")
    .x <- paste0(
      .lcNode("10+Derivative(logspace_add(z,w),z)"),
      " + ",
      .lcNode("v", ",cl"),
      " + Derivative(logspace_add(a,b),a)"
    )
    for (.m in c("forward", "central")) {
      withr::local_options(rxode2.symengineCache = FALSE)
      rxode2::rxSymEngineCacheReset()
      .ref <- rxode2::rxFromSE(.x, unknownDerivatives = .m)
      withr::local_options(rxode2.symengineCache = TRUE)
      rxode2::rxSymEngineCacheReset()
      expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = .m), .ref)
      expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = .m), .ref)
    }
    withr::local_options(rxode2.symengineCache = FALSE)
    expect_false(identical(
      rxode2::rxFromSE(.x, unknownDerivatives = "central"),
      rxode2::rxFromSE(.x, unknownDerivatives = "forward")
    ))
    withr::local_options(rxode2.symengineCache = TRUE)
    # the other mode afterwards, on the same cache
    rxode2::rxSymEngineCacheReset()
    .c <- rxode2::rxFromSE(.x, unknownDerivatives = "central")
    .f <- rxode2::rxFromSE(.x, unknownDerivatives = "forward")
    expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = "central"), .c)
    expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = "forward"), .f)
  })

  test_that("the cache counts hits and the node cache serves a node inside a new text", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE)
    rxode2::rxSymEngineCacheReset()
    .st <- .rxSEstate
    .one <- .rxFromSEtxt(.lcTxt[1])
    .h <- .st$linHits
    expect_identical(.rxFromSEtxt(.lcTxt[1]), .one)
    expect_equal(.st$linHits, .h + 1L)
    # a new text whose linCmtB() node is already there: the node is a hit, the text is a miss
    .h <- .st$linHits
    .m <- .st$linMiss
    .rxFromSEtxt(.lcTxt[2])
    expect_gt(.st$linHits, .h)
    expect_gt(.st$linMiss, .m)
    expect_null(.st$linNBusy)
  })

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

  test_that("a long node translates (no environment name limit) and the cache is emptied by a reset", {
    skip_if_not_installed("symengine")
    .v <- paste0("v", formatC(seq_len(120), width = 3, flag = "0"), strrep("x", 86), collapse = "+")
    .n <- .lcNode(.v)
    withr::local_options(rxode2.symengineCache = FALSE)
    .ref <- .rxFromSEtxt(.n)
    withr::local_options(rxode2.symengineCache = TRUE)
    rxode2::rxSymEngineCacheReset()
    expect_identical(.rxFromSEtxt(.n), .ref)
    expect_identical(.rxFromSEtxt(.n), .ref)
    expect_gt(length(.rxSEstate$linCache), 0L)
    rxode2::rxSymEngineCacheReset()
    expect_null(.rxSEstate$linCache)
    expect_equal(.rxSEstate$linBytes, 0)
  })

  test_that("the cache stays under its byte bound and other text does not use it", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE, rxode2.symengineCacheMB = 1L)
    rxode2::rxSymEngineCacheReset()
    .st <- .rxSEstate
    for (i in 1:300) {
      .rxFromSEtxt(.lcNode(paste0("v", i, "*", strrep("w", 400))))
      expect_lte(.st$linBytes, 262144)
    }
    .h <- c(.st$linHits, .st$linMiss)
    rxode2::rxSymEngineCacheReset()
    .rxFromSEtxt("a*b + exp(c)")
    .rxFromSEtxt("a*b + exp(c)")
    expect_identical(c(.st$linHits, .st$linMiss), .h)
    expect_null(.st$linCache)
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

  test_that("an oversized answer is not stored, keys use no symbols, numbers keep every digit", {
    skip_if_not_installed("symengine")
    withr::local_options(rxode2.symengineCache = TRUE, rxode2.symengineCacheMB = 1L)
    .st <- .rxSEstate
    # 3
    rxode2::rxSymEngineCacheReset()
    .n <- .lcNode(paste0("max(", paste(rep(strrep("w", 900), 300), collapse = ","), ")"))
    .rxFromSEtxt(.n)
    expect_lte(.st$linBytes, 262144)
    expect_equal(.st$linN, 0L)
    # 4: a key is never an environment binding, so no new symbols
    rxode2::rxSymEngineCacheReset()
    for (i in 1:50) {
      .rxFromSEtxt(.lcNode(paste0("v*", i)))
    }
    expect_lte(length(ls(.st$linCache, all.names = TRUE)), 4096L)
    expect_true(all(nchar(ls(.st$linCache, all.names = TRUE)) == 3L))
    expect_equal(.st$linN, sum(lengths(as.list(.st$linCache))))
    # 6: two exponents that deparse() writes alike are two nodes
    withr::local_options(rxode2.symengineCacheMB = 256L)
    .a <- .lcNode("v^2")
    .b <- .lcNode("v^2.0000000000000004")
    withr::local_options(rxode2.symengineCache = FALSE)
    .ra <- .rxFromSEtxt(.a)
    .rb <- .rxFromSEtxt(.b)
    withr::local_options(rxode2.symengineCache = TRUE)
    rxode2::rxSymEngineCacheReset()
    expect_identical(.rxFromSEtxt(.a), .ra)
    expect_identical(.rxFromSEtxt(.b), .rb)
    expect_identical(.rxFromSEtxt(.a), .ra)
  })
})

rxTest({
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
