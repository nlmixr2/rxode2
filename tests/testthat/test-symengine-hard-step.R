test_that("a 1e30-scaled switch is constant for symengine and restored in the text", {
  skip_if_not_installed("symengine")
  .s <- rxS(
    "f <- a*exp(eta)\nr <- pe*sqrt(f^2)\ng <- ifelse(r*1e30 <= 0, 1, ifelse(r*1e30 < 1e-8*1e30, 1e-4, r))\ny <- g*f"
  )
  .d1 <- symengine::D(.s$y, "eta")
  .d3 <- symengine::D(symengine::D(.d1, "eta"), "eta")
  expect_false(grepl("Derivative(rx", as.character(.d3), fixed = TRUE))
  expect_false(grepl("Derivative(rxLt", as.character(.d3), fixed = TRUE))
  .t <- rxFromSE(.d3)
  expect_false(grepl("rx_hs_", .t, fixed = TRUE))
  expect_true(grepl("<=", .t, fixed = TRUE) || grepl("rxLeq", .t, fixed = TRUE))
  # the value keeps the guard
  .y <- .s$y
  .v <- rxFromSE(.y)
  expect_false(grepl("rx_hs_", .v, fixed = TRUE))
  expect_true(grepl("1e+30", .v, fixed = TRUE) || grepl("1e30", .v, fixed = TRUE) || grepl("1.0e+30", .v, fixed = TRUE))
})
