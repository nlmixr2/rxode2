# A range end written &v[n] calls std::vector::operator[] with n == size()
# when the range reaches the end of the vector.  The copy itself is in range,
# but a build with _GLIBCXX_ASSERTIONS (the default at -O0 on current Ubuntu,
# which is what devtools::load_all() and testthat::test_local() compile with)
# aborts on it, and -O2/-O3 builds never define the macro, so no behavior test
# can see it.  The end of a range is written base + n (base is v.data() or a
# pointer into it).
#
# This scan rejects a bare &v[n] as the end argument of the standard
# iterator-range algorithms, of the three-argument insert() and of a
# std::vector range constructor.  Any &v[n] used as an end is rejected on
# purpose, even where n is in range (&v[1] of a longer vector): data() + n is
# always the fix, and a scan cannot tell the two apart.  For the same reason a
# vector of pointers filled as (count, &v[n]) reads as a range and is rejected.
#
# What it does not see: begin pointers (&v[off] with off == size() and a count
# of 0, as in rxAdjSeedKFixedFn), which look the same as valid code; count
# forms (copy_n, fill_n, memcpy, memmove); and other spellings of the same
# element address (&v.at(b), &(v[b]), &*v.end()).

# the algorithms whose second argument ends the range ([first, last, ...])
.vepAlgos <- c(
  "copy",
  "copy_backward",
  "move",
  "move_backward",
  "fill",
  "accumulate",
  "sort",
  "stable_sort",
  "transform",
  "reverse",
  "rotate",
  "find",
  "find_if",
  "equal",
  "max_element",
  "min_element",
  "iota",
  "partial_sum",
  "inner_product",
  "for_each",
  "swap_ranges",
  "replace",
  "count",
  "count_if",
  "any_of",
  "all_of",
  "none_of",
  "unique",
  "assign",
  "lower_bound",
  "upper_bound",
  "reduce",
  "remove",
  "remove_if"
)

# the calls scanned, each with the position of its range end among the arguments
.vepCalls <- list(
  list(
    re = paste0("\\b(?:std::)?(?:", paste(.vepAlgos, collapse = "|"), ")\\s*\\("),
    end = 2L
  ),
  # container.insert(position, first, last)
  list(re = "\\binsert\\s*\\(", end = 3L),
  # std::vector<T>(first, last) and std::vector<T> name(first, last)
  list(re = "\\bstd::vector\\s*<[^;(){}]*>\\s*(?:[A-Za-z_][A-Za-z0-9_]*\\s*)?\\(", end = 2L)
)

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

# the positions of the calls of `call` in `txt` whose range end is a bare
# address of a container element, &name[n]; a range end that adds to a base
# (&v[a] + n) is fine
.vepHits <- function(txt, call) {
  .m <- gregexpr(call$re, txt, perl = TRUE)[[1]]
  if (.m[1L] < 0L) {
    return(integer())
  }
  .len <- attr(.m, "match.length")
  .hit <- vapply(
    seq_along(.m),
    function(i) {
      .a <- .vepArgs(txt, .m[i] + .len[i] - 1L)
      length(.a) >= call$end &&
        grepl("^&\\s*[A-Za-z_][A-Za-z0-9_.>-]*\\s*\\[.+\\]$", trimws(.a[call$end]), perl = TRUE)
    },
    logical(1)
  )
  as.integer(.m[.hit])
}

# the lines of a source text that end a range with a bare &v[n]
.vepScan <- function(txt) {
  .txt <- .srcStrip(txt)
  .at <- sort(unique(as.integer(unlist(lapply(.vepCalls, function(x) .vepHits(.txt, x))))))
  vapply(.at, function(p) nchar(gsub("[^\n]", "", substr(.txt, 1L, p))) + 1L, integer(1))
}

test_that(".srcStrip() blanks comments and literals and keeps the line count", {
  .t <- "int a; // c1\n/* c2\n c3 */ char q = '\"'; const char *s = \"x//y\"; int b;\n"
  .s <- .srcStrip(.t)
  expect_identical(.s, "int a; \n\n char q = ''; const char *s = \"\"; int b;\n")
  expect_identical(lengths(regmatches(.s, gregexpr("\n", .s, fixed = TRUE))), 3L)
  # strings = FALSE keeps the literals (an #include "..." is one) but not the comments
  expect_identical(
    .srcStrip("#include \"a.h\" // b.h\n/* c.h */ x", strings = FALSE),
    "#include \"a.h\" \n x"
  )
  # a quote inside a character literal does not open a string, and a comment
  # marker inside a string does not open a comment
  expect_identical(.srcStrip("'\"' int x; \"a\" /* y */ z", strings = TRUE), "'' int x; \"\"  z")
  expect_identical(.srcStrip("\"a//b\" f();"), "\"\" f();")
  expect_identical(.srcStrip("'\\'' g(); \"\\\"\" h();"), "'' g(); \"\" h();")
})

test_that("the scan flags &v[n] as a range end and nothing else", {
  # the call this scan was written for: the last subject's end is size()
  .bad <- paste0(
    "  std::copy(&seed[(size_t)off * nOut], &seed[(size_t)(off + nObs) * nOut], outSeed);"
  )
  expect_equal(.vepScan(.bad), 1L)
  # across lines, and the line reported is the one the call starts on
  expect_equal(.vepScan(c("int x;\n  std::fill(&v[a],\n            &v[b],\n            0.0);")), 2L)
  expect_equal(.vepScan("pre.assign(&g[o], &g[o2]);"), 1L)
  # the other algorithms with an end in second place
  expect_equal(.vepScan("std::copy_backward(&v[a], &v[b], out);"), 1L)
  expect_equal(.vepScan("std::move(&v[a], &v[b], out);"), 1L)
  expect_equal(.vepScan("std::move_backward(&v[a], &v[b], out);"), 1L)
  expect_equal(.vepScan("auto s = std::accumulate(&v[a], &v[b], 0.0);"), 1L)
  # insert(position, first, last) has it third, and a vector constructor second
  expect_equal(.vepScan("w.insert(w.end(), &v[a], &v[b]);"), 1L)
  expect_equal(.vepScan("std::vector<double> w(&v[a], &v[b]);"), 1L)
  expect_equal(.vepScan("auto w = std::vector<std::pair<int, int> >(&v[a], &v[b]);"), 1L)
  # an element address is rejected as an end even where it is in range, and a
  # fill constructor of pointers (count, &v[a]) reads as a range, so it is
  # rejected too
  expect_equal(.vepScan("std::copy(&v[0], &v[1], out);"), 1L)
  expect_equal(.vepScan("std::vector<const double *> w(n, &v[a]);"), 1L)
  # ends that add to a base are fine, whatever the begin is written as
  expect_identical(.vepScan("std::copy(seed + a, seed + b, out);"), integer())
  expect_identical(.vepScan("std::copy(&v[a], &v[a] + n, out);"), integer())
  expect_identical(.vepScan("std::copy(v.begin() + a, v.begin() + b, out);"), integer())
  expect_identical(.vepScan("std::copy(v.data() + a, v.data() + b, out);"), integer())
  expect_identical(.vepScan("w.insert(w.end(), &v[a], &v[a] + n);"), integer())
  expect_identical(.vepScan("std::vector<double> w(&v[a], &v[a] + n);"), integer())
  # the output iterator and a value are not ends
  expect_identical(.vepScan("std::copy(rc[k], rc[k] + nb, &H.c[o + k * nb]);"), integer())
  expect_identical(.vepScan("w.insert(it, &v[a]);"), integer())
  # comments, string literals and character literals are not code ...
  expect_identical(.vepScan("// std::copy(&v[a], &v[b], out);"), integer())
  expect_identical(.vepScan("/* std::copy(&v[a],\n &v[b], out); */"), integer())
  expect_identical(.vepScan("Rprintf(\"std::copy(&v[a], &v[b], out)\");"), integer())
  # ... and they do not hide the code after them
  expect_equal(.vepScan("char q = '\"';\nstd::copy(&v[a], &v[b], out);\nchar r = '\"';"), 2L)
  expect_equal(.vepScan("const char *u = \"a//b\"; std::copy(&v[a], &v[b], out);"), 1L)
  # an unrelated name that ends in an algorithm name is not the algorithm
  expect_identical(.vepScan("myscopy(&v[a], &v[b], out);"), integer())
  # known gaps (see the header): begin pointers and count forms are not flagged
  expect_identical(.vepScan("const double *s = &v[off]; std::copy(s, s + 0, out);"), integer())
  expect_identical(.vepScan("std::copy_n(&v[a], n, out);"), integer())
})

test_that("rxode2's own sources end no range with &v[n]", {
  # sundials_*: the vendored SUNDIALS sources, headers (sundials_inc/) and its
  # vector header (stl/), which are third-party code
  .f <- .srcFiles(need = c("adjSeed.h", "rk4s.cpp", "rxData.cpp"), exclude = "^(sundials_|stl/)")
  .hits <- unlist(lapply(.f, function(file) {
    .l <- .vepScan(paste(readLines(file, warn = FALSE), collapse = "\n"))
    if (length(.l)) paste0(basename(file), ":", .l) else character()
  }))
  expect_identical(as.character(.hits), character())
})
