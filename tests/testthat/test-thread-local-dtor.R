rxTest({
  # A thread_local object with a destructor crashes an exiting OpenMP worker on Windows
  # (MinGW's emulated TLS frees its storage first, GCC bug 80816): such objects are
  # declared with RX_TLS_OBJ() (inst/include/rxTls.h).  A plain thread_local may only
  # hold a pointer, a reference or a type with no destructor.
  test_that("every plain thread_local is trivially destructible", {
    .inc <- testthat::test_path("..", "..", "inst", "include")
    skip_if(!dir.exists(.inc), "source tree not available (installed package)")
    .files <- c(
      .srcFiles(exclude = "^tran[.]g[.]d_parser[.]h$"),
      list.files(.inc, pattern = "\\.h$", full.names = TRUE)
    )
    .files <- .files[basename(.files) != "rxTls.h"]
    .trivial <- c(
      "int",
      "double",
      "bool",
      "unsigned",
      "char",
      "uint32_t",
      "int64_t",
      "size_t",
      "void",
      "esSSReg",
      "esSSLagRegT",
      "_esLagHistT",
      "ssWindowT",
      "rxAdjArenaState",
      "rxLcAdjCb_t", # a function pointer
      "lsAdjLimCache",
      "rxCovCacheT",
      "rx_fn_pointers",
      "sitmo::threefry"
    )
    .bad <- character(0)
    for (.f in .files) {
      .txt <- .srcStrip(paste(readLines(.f, warn = FALSE), collapse = "\n"))
      .m <- regmatches(.txt, gregexpr("thread_local[^;=(){]*", .txt, perl = TRUE))[[1]]
      for (.d in .m) {
        if (grepl("[*&]", .d)) {
          next
        } # a pointer or a reference
        .ty <- sub("^thread_local\\s+(?:static\\s+)?(?:const\\s+)?([A-Za-z0-9_:]+).*$", "\\1", trimws(.d), perl = TRUE)
        if (!(.ty %in% .trivial) && !startsWith(.ty, "t_")) {
          .bad <- c(.bad, paste0(basename(.f), ": ", trimws(.d)))
        }
      }
    }
    expect_identical(.bad, character(0))
  })
})
