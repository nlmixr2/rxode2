test_that("options(rxode2.cache.directory=) set after loading moves the cache; a new session reuses it", {
  skip_on_cran()
  .dir <- tempfile("rxcache")
  dir.create(.dir)
  on.exit(unlink(.dir, recursive = TRUE), add = TRUE)
  .script <- tempfile(fileext = ".R")
  on.exit(unlink(.script), add = TRUE)
  writeLines(
    c(
      "suppressMessages(library(rxode2))",
      sprintf("options(rxode2.cache.directory = %s)", deparse(.dir)),
      "m <- rxode2('d/dt(x) <- -cl*x; y <- x + 0.123456')",
      "cat('RXODE2-DIR', rxTempDir(), '\\n')",
      "cat('RXODE2-DLL', rxDll(m), '\\n')"
    ),
    .script
  )
  .rscript <- file.path(R.home("bin"), "Rscript")
  .run <- function() {
    withr::with_envvar(
      c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), rxTempDir = "", MC_CORES = "1"),
      suppressWarnings(system2(.rscript, args = c("--vanilla", shQuote(.script)), stdout = TRUE, stderr = TRUE))
    )
  }
  .dlls <- function() {
    .f <- list.files(.dir, "\\.(so|dll)$", recursive = TRUE, full.names = TRUE)
    setNames(file.mtime(.f), .f)
  }
  .out1 <- .run()
  .built <- .dlls()
  expect_true(length(.built) >= 1L, info = paste(utils::tail(.out1, 10), collapse = "\n"))
  .out2 <- .run()
  # the second process loaded the library of the first: same file, not rebuilt
  expect_identical(.dlls(), .built)
  .dll <- function(.o) sub("^RXODE2-DLL ", "", grep("^RXODE2-DLL", .o, value = TRUE))
  expect_identical(.dll(.out2), .dll(.out1))
})

test_that("options(rxode2.cache.directory=) set after loading never wipes a non-cache directory", {
  .old <- rxTempDir()
  .oldTemp <- .cacheIsTemp
  on.exit(
    {
      options(rxode2.cache.directory = .old)
      Sys.setenv(rxTempDir = .old)
      assignInNamespace(".rxTempDir0", .old, "rxode2")
      assignInNamespace(".cacheIsTemp", .oldTemp, "rxode2")
    },
    add = TRUE
  )
  .keep <- tempfile("rxkeep")
  dir.create(.keep)
  on.exit(unlink(.keep, recursive = TRUE), add = TRUE)
  writeLines("data", file.path(.keep, "keep.txt"))
  options(rxode2.cache.directory = .keep)
  expect_warning(.cur <- rxTempDir(), "not an rxode2 cache")
  expect_identical(.cur, .old)
  expect_true(file.exists(file.path(.keep, "keep.txt")))
  # a new directory becomes the cache, stamped, with no version-change message
  .new <- tempfile("rxnew")
  on.exit(unlink(.new, recursive = TRUE), add = TRUE)
  options(rxode2.cache.directory = .new)
  expect_silent(.cur <- rxTempDir())
  expect_identical(.cur, .normalizePath(.new))
  expect_true(file.exists(file.path(.new, paste0(rxode2.md5, ".md5"))))
  writeLines("dll", file.path(.new, "model.so"))
  expect_silent(rxTempDir())
  expect_true(file.exists(file.path(.new, "model.so")))
})
