# Run by the assertions shards of _tests.yaml after their test files, with the
# results as a data frame (as.data.frame() of what testthat::test_dir() returns).
#
# The libstdc++ assertions only help where the tests reach the code they guard.
# The K-fixed seed copy (rxAdjKFixCopySeed in src/adjSeed.h) is reached by one
# test, in the one shard that runs test-adjoint-continuous-pair.R; if that test
# were skipped (it starts with skip_if_not_installed("symengine")) or renamed,
# the shard would stay green over the bug it exists to catch.  The shard fails
# instead.  The other shard does not run the file and passes.
#
#   Rscript .github/scripts/ci-assertions-gate.R results.rds
#
# or source() it and call ciAssertionsGate().

ciAssertionsGate <- function(
  results,
  file = "test-adjoint-continuous-pair.R",
  test = "continuous pair quadratures: output terms match finite differences"
) {
  .rows <- results[results$file == file, , drop = FALSE]
  if (nrow(.rows) == 0L) {
    message("assertions gate: ", file, " is not in this shard")
    return(invisible(TRUE))
  }
  .row <- .rows[.rows$test == test, , drop = FALSE]
  if (nrow(.row) != 1L) {
    stop(
      "assertions gate: ",
      file,
      " has ",
      nrow(.row),
      " tests named '",
      test,
      "' (one expected); ",
      "if it was renamed, update .github/scripts/ci-assertions-gate.R",
      call. = FALSE
    )
  }
  if (sum(.row$skipped) > 0L || sum(.row$passed) == 0L) {
    stop(
      "assertions gate: '",
      test,
      "' did not run (",
      sum(.row$passed),
      " passed, ",
      sum(.row$skipped),
      " skipped), so this build never reached rxAdjKFixCopySeed",
      call. = FALSE
    )
  }
  message("assertions gate: '", test, "' ran (", sum(.row$passed), " expectations)")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  .args <- commandArgs(trailingOnly = TRUE)
  if (length(.args) != 1L) {
    stop("usage: Rscript .github/scripts/ci-assertions-gate.R results.rds", call. = FALSE)
  }
  ciAssertionsGate(readRDS(.args[[1L]]))
}
