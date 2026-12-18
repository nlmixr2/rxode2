test_that("the linCmtB() text cache and the name and fold caches do not change the translation", {
  skip_if_not_installed("symengine")
  .txt <- paste0(
    "exp(2*ETA_2_)*Subs(Derivative(linCmtB(rx__PTR__, t, 2.0, 1.0, 1.0, -1.0, -1.0, 1.0, ",
    "exp(ETA_1_)*THETA_1_, _xi_10, 0.0, 0.0, 0.0, 0.0, exp(ETA_3_)*THETA_3_), _xi_10, _xi_10), ",
    "(_xi_10), (exp(ETA_2_)*THETA_2_))"
  )
  rxode2::rxSymEngineCacheReset()
  .first <- rxode2:::.rxFromSEtxt(.txt)
  .again <- rxode2:::.rxFromSEtxt(.txt)
  expect_identical(.again, .first)
  withr::local_options(rxode2.symengineCache = FALSE)
  expect_identical(rxode2:::.rxFromSEtxt(.txt), .first)
  expect_identical(rxode2:::.rxSEfoldValue("2*pi"), 2 * pi)
  expect_identical(rxode2:::.rxSEfoldValue("2*pi"), 2 * pi)
  expect_null(rxode2:::.rxSEfoldValue("x + 1"))
  # a text longer than an environment name can be is translated without the cache
  expect_identical(rxode2:::.rxSEfoldValue(paste0("2*pi", strrep(" ", 3000))), 2 * pi)
  expect_identical(rxode2:::.rxFromSE(quote(ETA_1_)), rxode2:::.rxFromSEatom(quote(ETA_1_)))
})

test_that("the Subs(Derivative(linCmtB())) node cache gives the walker's answer, also in a new text", {
  skip_if_not_installed("symengine")
  .node <- paste0(
    "Subs(Derivative(linCmtB(rx__PTR__, t, 2.0, 1.0, 1.0, -1.0, -1.0, 1.0, ",
    "exp(ETA_1_)*THETA_1_, _xi_10, 0.0, 0.0, 0.0, 0.0, exp(ETA_3_)*THETA_3_), _xi_10, _xi_10), ",
    "(_xi_10), (exp(ETA_2_)*THETA_2_))"
  )
  .txts <- c(paste0("2*", .node), paste0(.node, "*THETA_4_ + ETA_1_"))
  withr::local_options(rxode2.symengineCache = FALSE)
  rxode2::rxSymEngineCacheReset()
  .ref <- vapply(.txts, rxode2:::.rxFromSEtxt, "")
  withr::local_options(rxode2.symengineCache = TRUE)
  rxode2::rxSymEngineCacheReset()
  .ex <- rxode2:::.rxSEstate
  .ex$linNCache <- NULL
  .one <- vapply(.txts, rxode2:::.rxFromSEtxt, "")
  expect_identical(.one, .ref)
  expect_gt(length(.ex$linNCache), 0L)
  # the second text hits the node cached by the first
  expect_identical(vapply(rev(.txts), rxode2:::.rxFromSEtxt, ""), rev(.ref))
  expect_null(.ex$linNBusy)
})
