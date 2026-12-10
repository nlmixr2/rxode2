# A range end written as &v[n] calls std::vector::operator[] with n == size()
# when the range reaches the end of the vector.  The copy itself is in range,
# but a build with _GLIBCXX_ASSERTIONS (the default at -O0 on current Ubuntu,
# which is what devtools::load_all() and testthat::test_local() compile with)
# aborts on it, and -O2/-O3 builds never define the macro, so no behavior test
# can see it.  The end of a range is written base + n (base is v.data() or a
# pointer into it); this scan keeps &v[n] out of the end position of the
# standard iterator-range algorithms.

# the algorithms whose second argument ends the range ([first, last, ...])
.vepAlgos <- c(
  "copy", "fill", "accumulate", "sort", "stable_sort", "transform", "reverse",
  "rotate", "find", "find_if", "equal", "max_element", "min_element", "iota",
  "partial_sum", "inner_product", "for_each", "swap_ranges", "replace", "count",
  "count_if", "any_of", "all_of", "none_of", "unique", "assign", "lower_bound",
  "upper_bound", "reduce", "remove", "remove_if"
)

# the newlines of each block comment, so blanking one keeps the line count
.vepNewlines <- function(x) {
  vapply(lengths(regmatches(x, gregexpr("\n", x, fixed = TRUE))),
         function(n) paste(rep("\n", n), collapse = ""), character(1))
}

# source text with block comments, line comments and string literals blanked,
# keeping the line count so reported line numbers stay those of the file
.vepStrip <- function(txt) {
  .m <- gregexpr("(?s)/\\*.*?\\*/", txt, perl = TRUE)
  regmatches(txt, .m) <- lapply(regmatches(txt, .m), .vepNewlines)
  .m <- gregexpr("\"([^\"\\\\\n]|\\\\.)*\"", txt, perl = TRUE)
  regmatches(txt, .m) <- lapply(regmatches(txt, .m), function(x) rep("\"\"", length(x)))
  gsub("//[^\n]*", "", txt, perl = TRUE)
}

# the arguments of the call whose "(" is at position `open` of `txt`, split at
# top-level commas
.vepArgs <- function(txt, open) {
  .ch <- strsplit(substr(txt, open + 1L, min(nchar(txt), open + 4000L)), "")[[1]]
  .depth <- 1L
  .args <- character()
  .cur <- character()
  for (.c in .ch) {
    if (.c %in% c("(", "[", "{")) {
      .depth <- .depth + 1L
    } else if (.c %in% c(")", "]", "}")) {
      .depth <- .depth - 1L
      if (.depth == 0L) {
        return(c(.args, paste(.cur, collapse = "")))
      }
    }
    if (.c == "," && .depth == 1L) {
      .args <- c(.args, paste(.cur, collapse = ""))
      .cur <- character()
    } else {
      .cur <- c(.cur, .c)
    }
  }
  character() # an unterminated call is not a call of the shapes scanned for
}

# the lines of a source text that end an iterator range with a bare &v[n]
# (n other than 0); a range end that adds to a base (&v[a] + n) is fine
.vepScan <- function(txt) {
  .txt <- .vepStrip(txt)
  .re <- paste0("\\b(?:std::)?(?:", paste(.vepAlgos, collapse = "|"), ")\\s*\\(")
  .m <- gregexpr(.re, .txt, perl = TRUE)[[1]]
  if (.m[1L] < 0L) {
    return(integer())
  }
  .hit <- vapply(seq_along(.m), function(i) {
    .a <- .vepArgs(.txt, .m[i] + attr(.m, "match.length")[i] - 1L)
    if (length(.a) < 2L) {
      return(FALSE)
    }
    .end <- trimws(.a[2L])
    grepl("^&\\s*[A-Za-z_][A-Za-z0-9_.>-]*\\s*\\[.+\\]$", .end, perl = TRUE) &&
      !grepl("^&[^\\[]*\\[\\s*0\\s*\\]$", .end, perl = TRUE)
  }, logical(1))
  vapply(.m[.hit], function(p) nchar(gsub("[^\n]", "", substr(.txt, 1L, p))) + 1L, integer(1))
}

test_that("the scan flags &v[n] as a range end and nothing else", {
  # the call this scan was written for: the last subject's end is size()
  .bad <- paste0(
    "  std::copy(&seed[(size_t)off * nOut], &seed[(size_t)(off + nObs) * nOut], outSeed);"
  )
  expect_equal(.vepScan(.bad), 1L)
  # across lines, and the line reported is the one the call starts on
  expect_equal(.vepScan(c("int x;\n  std::fill(&v[a],\n            &v[b],\n            0.0);")), 2L)
  expect_equal(.vepScan("pre.assign(&g[o], &g[o2]);"), 1L)
  # ends that add to a base are fine, whatever the begin is written as
  expect_identical(.vepScan("std::copy(seed + a, seed + b, out);"), integer())
  expect_identical(.vepScan("std::copy(&v[a], &v[a] + n, out);"), integer())
  expect_identical(.vepScan("std::copy(v.begin() + a, v.begin() + b, out);"), integer())
  expect_identical(.vepScan("std::copy(v.data() + a, v.data() + b, out);"), integer())
  # &v[0] is in range for any non-empty vector, and the output iterator is a begin
  expect_identical(.vepScan("std::copy(&v[0], &v[0], out);"), integer())
  expect_identical(.vepScan("std::copy(rc[k], rc[k] + nb, &H.c[o + k * nb]);"), integer())
  # comments and string literals are not code
  expect_identical(.vepScan("// std::copy(&v[a], &v[b], out);"), integer())
  expect_identical(.vepScan("/* std::copy(&v[a],\n &v[b], out); */"), integer())
  expect_identical(.vepScan("Rprintf(\"std::copy(&v[a], &v[b], out)\");"), integer())
  # an unrelated name that ends in an algorithm name is not the algorithm
  expect_identical(.vepScan("myscopy(&v[a], &v[b], out);"), integer())
})

test_that("rxode2's own sources end no iterator range with &v[n]", {
  .src <- testthat::test_path("..", "..", "src")
  skip_if(!dir.exists(.src), "source tree not available (installed package)")
  .f <- list.files(.src, pattern = "\\.(c|cpp|h)$", full.names = TRUE)
  # the sources this test is about are there to read
  expect_true(all(c("adjSeed.h", "rk4s.cpp", "rxData.cpp") %in% basename(.f)))
  .f <- .f[!(basename(.f) %in% c("RcppExports.cpp", "tran.g.d_parser.h"))]
  .hits <- unlist(lapply(.f, function(file) {
    .l <- .vepScan(paste(readLines(file, warn = FALSE), collapse = "\n"))
    if (length(.l)) paste0(basename(file), ":", .l) else character()
  }))
  expect_identical(as.character(.hits), character())
})
