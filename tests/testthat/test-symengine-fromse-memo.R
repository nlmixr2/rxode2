rxTest({
  test_that("memoised folds and names give the same answers as fresh ones", {
    .txt <- c(
      "exp(THETA_1_ + ETA_1_)*THETA_2_",
      "ETA_1_*THETA_2_ + 2^3*pi - rx__PTR__ + 1.0000000000000002*x",
      "ETA_1_*THETA_2_ + 2^3*pi - rx__PTR__ + 1.0000000000000004*x"
    )
    .fresh <- vapply(
      .txt,
      function(.t) {
        rxode2::rxSymEngineCacheReset()
        paste(rxode2::rxFromSE(.t), collapse = "")
      },
      character(1)
    )
    rxode2::rxSymEngineCacheReset()
    for (.i in 1:2) {
      expect_identical(vapply(.txt, function(.t) paste(rxode2::rxFromSE(.t), collapse = ""), character(1)), .fresh)
    }
  })

  test_that("rxSymEngineCacheReset() empties the memos", {
    rxode2::rxSymEngineCacheReset()
    expect_identical(rxode2:::.rxSEfoldValue("2^3"), 8)
    expect_identical(rxode2:::.rxSEfoldValue("2^3"), 8)
    expect_true(rxode2:::.rxSEmemoEnv$n >= 1L)
    rxode2::rxSymEngineCacheReset()
    expect_identical(rxode2:::.rxSEmemoEnv$n, 0L)
    expect_identical(length(rxode2:::.rxSEleafMemo), 0L)
  })
})
