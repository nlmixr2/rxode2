test_that("rxForget() knows every memoised function of the namespace", {
  .ns <- asNamespace("rxode2")
  .memo <- Filter(
    function(fn) {
      .v <- get(fn, envir = .ns, inherits = FALSE)
      is.function(.v) && memoise::is.memoised(.v)
    },
    ls(envir = .ns, all.names = TRUE)
  )
  expect_equal(sort(rxode2:::.rxMemoisedFns), sort(.memo))
  expect_silent(rxForget())
})
