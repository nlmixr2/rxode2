rxTest({
  test_that("model text of PATH_MAX bytes is not taken for a file name (#3161)", {
    # file.exists() of such a string answers TRUE when a warning handler that reads
    # another path runs first; PATH_MAX is 1024 on macOS and 4096 on linux
    for (.n in c(1024L, 4096L)) {
      for (.sep in c("\n", " ")) {
        .head <- paste0("d/dt(a) = -k*a", .sep, "# ")
        .txt <- paste0(.head, strrep("x", .n - nchar(.head)))
        .state <- withCallingHandlers(
          rxModelVars(.txt)$state,
          warning = function(w) {
            invisible(file.exists("~"))
            invokeRestart("muffleWarning")
          }
        )
        expect_equal(.state, "a", info = paste(.n, .sep == "\n"))
      }
    }
  })
})
