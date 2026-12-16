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
})
