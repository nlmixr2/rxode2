rxTest({
  test_that("rxOptExpr() does not move a bare podo() or transit() (#3296)", {
    m <- "
    d/dt(depot) <- -depot + 0 * exp(tcl)
    d/dt(center) <- depot - exp(tcl) * (1 + podo() / 100) * center + 0 * (1 + podo() / 100) +
      transit(2, 1) + transit(2, 1)"
    e <- et(amt = 100, cmt = "depot") |>
      et(amt = 1, cmt = "center") |>
      et(amt = 5, cmt = "center", time = 2) |>
      et(c(3, 4))
    for (.c in c(TRUE, FALSE)) {
      .opt <- withr::with_options(list(rxode2.symengineC = .c), rxOptExpr(m))
      expect_false(grepl("rx_expr_[0-9]+~(podo|transit)", .opt))
      expect_equal(
        rxSolve(rxode2(.opt), c(tcl = -2), e)$center,
        rxSolve(rxode2(m), c(tcl = -2), e)$center
      )
    }
  })
})
