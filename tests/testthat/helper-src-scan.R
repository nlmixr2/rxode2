# Shared by the tests that read rxode2's own C/C++ sources
# (test-format-includes.R, test-ind-solve-seed.R, test-vector-end-pointer.R).

# The C/C++ files under src/ of a source checkout.  The calling test is skipped
# where src/ is absent (an installed package).  An empty listing, or a missing
# file named in `need`, fails: a lookup that finds nothing must not let the
# scan pass over zero files.  `exclude` is a regular expression on the path
# relative to src/.
.srcFiles <- function(pattern = "\\.(c|cc|cpp|h|hpp|inc)$", recursive = TRUE,
                      need = character(), exclude = NULL) {
  .src <- testthat::test_path("..", "..", "src")
  testthat::skip_if(!dir.exists(.src), "source tree not available (installed package)")
  .rel <- list.files(.src, pattern = pattern, recursive = recursive)
  if (!is.null(exclude)) {
    .rel <- .rel[!grepl(exclude, .rel)]
  }
  testthat::expect_true(length(.rel) > 0L)
  testthat::expect_true(all(need %in% basename(.rel)))
  file.path(.src, .rel)
}

# Comments, strings and character literals in one left-to-right pass, so a "//"
# inside a string, a quote inside a character literal ('"') and a comment
# marker inside either are each read as what they are.
.srcTokenRe <- "(?s)/\\*.*?\\*/|//[^\n]*|\"(?:[^\"\\\\\n]|\\\\.)*\"|'(?:[^'\\\\\n]|\\\\.)*'"

# What a matched token becomes: a comment nothing (a block comment keeps its
# newlines), a literal an empty one of the same kind, or itself when `strings`
# is FALSE.
.srcToken <- function(tok, strings) {
  .c <- substr(tok, 1L, 1L)
  if (.c == "/") {
    return(if (substr(tok, 2L, 2L) == "*") strrep("\n", nchar(gsub("[^\n]", "", tok))) else "")
  }
  if (strings) paste0(.c, .c) else tok
}

# `text` (one string, the file's lines joined by "\n") without its comments
# and, unless `strings = FALSE`, without the contents of its string and
# character literals.  Line numbers are those of the file.  A test that looks
# for a name inside a literal (an #include "...") keeps them with
# `strings = FALSE`.  Not handled: C++ raw strings and digit separators
# (1'000); neither occurs in src/.
.srcStrip <- function(text, strings = TRUE) {
  .m <- gregexpr(.srcTokenRe, text, perl = TRUE)
  regmatches(text, .m) <- lapply(regmatches(text, .m), function(x) {
    vapply(x, .srcToken, character(1), strings = strings, USE.NAMES = FALSE)
  })
  text
}
