rxTest({
  test_that("lgamma family in the adjoint's output expressions has an exact derivative (no finite difference)", {
    for (.f in c("lgamma(x + r)", "lfactorial(x + r)", "lgamma1p(x + r)")) {
      .e <- symengine::D(.rxSEfromRx(.f), symengine::S("r"))
      .d <- rxFromSE(.e)
      expect_false(grepl("e-0", .d, fixed = TRUE), info = .f)
      expect_match(.d, "digamma", info = .f)
    }
  })
})
