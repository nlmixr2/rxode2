rxTest({
  test_that(".rxSeShare is remembered per input and forgets it when the user functions change", {
    .e <- list(symengine::S("exp(a*b) + exp(a*b)^2"), symengine::S("exp(a*b)*c"))
    .r1 <- .rxSeShare(.e, "rx_memo_t_")
    # the same expressions again: the same text
    expect_identical(.rxSeShare(.e, "rx_memo_t_"), .r1)
    # equal expressions, built again, also hit the memo
    .e2 <- list(symengine::S("exp(a*b) + exp(a*b)^2"), symengine::S("exp(a*b)*c"))
    expect_identical(.rxSeShare(.e2, "rx_memo_t_"), .r1)
    # a different expression of the same hash length does not
    .e3 <- list(symengine::S("exp(a*b) + exp(a*b)^3"), symengine::S("exp(a*b)*c"))
    expect_false(identical(.rxSeShare(.e3, "rx_memo_t_"), .r1))
    # a registered user function: re-registering it with other C code changes the key, so the text is made again
    withr::defer(suppressMessages(try(rxRmFun("rxMemoUdf"), silent = TRUE)))
    suppressMessages(rxFun("rxMemoUdf", c("x"), "double rxMemoUdf(double x) { return 2*x; }"))
    .k1 <- .rxSeShareKey(.e, "rx_memo_t_")
    .u <- list(symengine::S("exp(a*b) + exp(a*b)^2"))
    .u1 <- .rxSeShare(.u, "rx_memo_t_")
    rxRmFun("rxMemoUdf")
    suppressMessages(rxFun("rxMemoUdf", c("x"), "double rxMemoUdf(double x) { return 3*x; }"))
    expect_false(identical(.rxSeShareKey(.e, "rx_memo_t_"), .k1))
    expect_identical(.rxSeShare(.u, "rx_memo_t_"), .rxSeShareWrite(.u, "rx_memo_t_"))
    expect_identical(.u1, .rxSeShareWrite(.u, "rx_memo_t_"))
  })

  test_that(".rxSeShare memo key of a long table is hashed (environment names are limited to 10000 bytes)", {
    .e <- lapply(seq_len(600), function(i) symengine::S(paste0("exp(a", i, "*b) + exp(a", i, "*b)^2 + c", i)))
    .raw <- paste(
      vapply(.e, function(.x) paste0(symengine::get_type(.x), ":", symengine::get_hash(.x)), ""),
      collapse = "|"
    )
    expect_gt(nchar(.raw, "bytes"), 10000L)
    .k <- .rxSeShareKey(.e, "rx_memo_long_")
    expect_lt(nchar(.k, "bytes"), 100L)
    .r1 <- expect_no_error(.rxSeShare(.e, "rx_memo_long_"))
    expect_identical(.rxSeShare(.e, "rx_memo_long_"), .r1)
    expect_true(exists(.k, envir = .rxSeShareMemo, inherits = FALSE))
    .e2 <- .e
    .e2[[300]] <- symengine::S("exp(a300*b)^5")
    expect_false(identical(.rxSeShareKey(.e2, "rx_memo_long_"), .k))
  })

  test_that(".rxSeShare writes the new derivative after rxD()", {
    withr::defer(suppressMessages(try(rxRmFun("rxMemoD"), silent = TRUE)))
    rxMemoD <- function(x) {
      x^2
    }
    suppressMessages(rxFun(rxMemoD))
    .x <- symengine::S("x")
    .e <- list(symengine::D(symengine::S("a*rxMemoD(x)"), .x))
    .r1 <- .rxSeShare(.e, "rx_memo_d_")
    rxD(
      "rxMemoD",
      list(function(x) {
        paste0("2*(", x, ")")
      })
    )
    .r2 <- .rxSeShare(.e, "rx_memo_d_")
    expect_false(identical(.r2, .r1))
    expect_identical(.r2, .rxSeShareWrite(.e, "rx_memo_d_"))
  })
})
