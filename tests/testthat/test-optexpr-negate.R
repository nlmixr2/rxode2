## rxOptExpr() turned `(1)*a` into `-a`: the unit-coefficient branch checked
## the literal but not that the left factor is a unary minus.
rxTest({
  test_that("rxOptExpr keeps the sign of a parenthesized positive literal", {
    .env <- list(a = 3, b = 5)
    for (.r in c(
      "(1)*a",
      "(2)*a",
      "(-1)*a",
      "-1*a",
      "1*a",
      "(1)*(a+b)",
      "(1)*a+(-0.1)*b",
      "(-1)*(a-b)",
      "(1)*a-(1)*b",
      "(b-a)*(1)"
    )) {
      .o <- suppressMessages(rxOptExpr(paste0("y=", .r), chunkLines = 0L))
      .rhs <- sub("^y=", "", strsplit(.o, "\n", fixed = TRUE)[[1]][1])
      expect_equal(eval(str2lang(.rhs), .env), eval(str2lang(.r), .env), info = .r)
    }
    expect_false(grepl("^y=-a", suppressMessages(rxOptExpr("y=(1)*a", chunkLines = 0L))))
  })
})
