rxTest({
  ## the memos belong to the R walker, which the C translator would bypass
  .walk <- function(txt) {
    withr::with_options(list(rxode2.symengineC = FALSE), paste(rxFromSE(txt), collapse = ""))
  }

  test_that("memoised folds, names and Subs() texts give the same answers as fresh ones", {
    .txt <- c(
      "exp(THETA_1_ + ETA_1_)*THETA_2_",
      "ETA_1_*THETA_2_ + 2^3*pi - rx__PTR__ + 1.0000000000000002*x",
      "Subs(Derivative(dnorm(_xi_1, y), _xi_1), (_xi_1), (THETA_1_*ETA_1_))"
    )
    .fresh <- vapply(
      .txt,
      function(.t) {
        rxSymEngineCacheReset()
        .walk(.t)
      },
      character(1)
    )
    rxSymEngineCacheReset()
    for (.i in 1:2) {
      expect_identical(vapply(.txt, .walk, character(1)), .fresh)
    }
    expect_gt(length(.rxSEleafMemo), 0L)
    expect_gt(.rxSEmemoEnv$n, length(.rxSEleafMemo))
    rxSymEngineCacheReset()
    expect_identical(.rxSEmemoEnv$n, 0L)
    expect_identical(length(.rxSEleafMemo), 0L)
  })

  test_that("constants written without digits still fold", {
    expect_identical(.rxSEfoldValue("TRUE+TRUE"), 2)
    expect_identical(.rxSEfoldValue("exp(FALSE)"), 1)
    expect_identical(.rxSEfoldValue("prod()"), 1)
    expect_identical(.rxSEfoldValue("NA_real_"), NA_real_)
    expect_identical(.walk("TRUE+TRUE"), "2")
    expect_identical(.walk("a*exp(FALSE)"), "a")
  })

  test_that("name translations count towards the memo bound", {
    rxSymEngineCacheReset()
    .rxFromSEleaf(quote(THETA_1_))
    expect_identical(.rxSEmemoEnv$n, 1L)
    .rxSEmemoEnv$n <- 16384L
    .rxFromSEleaf(quote(THETA_2_))
    expect_identical(ls(.rxSEleafMemo), "THETA_2_")
    expect_identical(.rxSEmemoEnv$n, 1L)
    rxSymEngineCacheReset()
  })
})
