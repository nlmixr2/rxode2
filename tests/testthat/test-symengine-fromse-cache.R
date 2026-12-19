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
  .st <- rxode2:::.rxSEstate
  .old <- c(.st$stepZeroD, .st$fromNumDer)
  on.exit({
    .st$stepZeroD <- .old[1]
    .st$fromNumDer <- .old[2]
  })
  .st$stepZeroD <- zero
  .st$fromNumDer <- c(error = 0L, forward = 1L, central = 2L)[[mode]]
  vapply(
    txts,
    function(x) {
      tryCatch(paste(rxode2:::.rxFromSEtxt(x), collapse = "\n"), error = function(e) paste("ERR", conditionMessage(e)))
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
  .st <- rxode2:::.rxSEstate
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
})

test_that("rxFromSE() with a linCmtB() derivative is the same cached and uncached, also nested", {
  skip_if_not_installed("symengine")
  .x <- paste0(.lcNode(), " + ", .lcNode("v", ",cl"), " + Derivative(logspace_add(a,b),a)")
  for (.m in c("forward", "central")) {
    withr::local_options(rxode2.symengineCache = FALSE)
    rxode2::rxSymEngineCacheReset()
    .ref <- rxode2::rxFromSE(.x, unknownDerivatives = .m)
    withr::local_options(rxode2.symengineCache = TRUE)
    rxode2::rxSymEngineCacheReset()
    expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = .m), .ref)
    expect_identical(rxode2::rxFromSE(.x, unknownDerivatives = .m), .ref)
  }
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
  .st <- rxode2:::.rxSEstate
  .one <- rxode2:::.rxFromSEtxt(.lcTxt[1])
  expect_identical(.st$linHits, .st$linHits)
  .h <- .st$linHits
  expect_identical(rxode2:::.rxFromSEtxt(.lcTxt[1]), .one)
  expect_equal(.st$linHits, .h + 1L)
  # a new text whose linCmtB() node is already there: the node is a hit, the text is a miss
  .h <- .st$linHits
  .m <- .st$linMiss
  rxode2:::.rxFromSEtxt(.lcTxt[2])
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
  .ref <- rxode2:::.rxFromSEtxt(.n)
  withr::local_options(rxode2.symengineCache = TRUE)
  rxode2::rxSymEngineCacheReset()
  expect_identical(rxode2:::.rxFromSEtxt(.n), .ref)
  expect_identical(rxode2:::.rxFromSEtxt(.n), .ref)
  expect_gt(length(rxode2:::.rxSEstate$linCache), 0L)
  rxode2::rxSymEngineCacheReset()
  expect_null(rxode2:::.rxSEstate$linCache)
  expect_equal(rxode2:::.rxSEstate$linBytes, 0)
})

test_that("the cache stays under its byte bound and other text does not use it", {
  skip_if_not_installed("symengine")
  withr::local_options(rxode2.symengineCache = TRUE, rxode2.symengineCacheMB = 1L)
  rxode2::rxSymEngineCacheReset()
  .st <- rxode2:::.rxSEstate
  for (i in 1:300) {
    rxode2:::.rxFromSEtxt(.lcNode(paste0("v", i, "*", strrep("w", 400))))
    expect_lte(.st$linBytes, 262144)
  }
  .h <- c(.st$linHits, .st$linMiss)
  rxode2::rxSymEngineCacheReset()
  rxode2:::.rxFromSEtxt("a*b + exp(c)")
  rxode2:::.rxFromSEtxt("a*b + exp(c)")
  expect_identical(c(.st$linHits, .st$linMiss), .h)
  expect_null(.st$linCache)
})
