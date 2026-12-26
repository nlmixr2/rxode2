rxTest({
  # An error raised inside the per-subject parallel loop longjmps from a worker
  # thread onto the main thread's stack and crashes R, and a C++ exception that
  # leaves the loop ends in std::terminate().  The solve has to end with the
  # ordinary R error, the session has to be alive, and the next solve has to be
  # right.  A crash takes the session down, so each case runs in its own R
  # process with 4 threads.  The failures are forced with a test hook
  # (.Call("_rxTestParFail")): 1 makes lsoda_prepare() refuse its options, as
  # it does when its work memory cannot be allocated; 2 throws std::bad_alloc;
  # 3 calls the rxode2LinCmtSolveErr recorder rxode2lincmt binds by name; 4
  # throws std::bad_alloc from every subject of every method's loop; 5 does as
  # 4 and fails the GPU timeline launch too.
  .pseErrScript <- function(hook, method = "liblsoda", cores = 4L, pre = character(0), extra = character(0)) {
    .script <- tempfile(fileext = ".R")
    writeLines(
      c(
        sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
        "suppressMessages(library(rxode2))",
        "m <- rxode2('d/dt(cen) = -k * cen; cp = cen')",
        "ev <- do.call(rbind, lapply(1:24, function(i) data.frame(id = i, time = c(0, 1, 2, 4), amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0))))",
        sprintf(
          "sol <- function() as.data.frame(rxSolve(m, c(k = 0.3), ev, method = '%s', cores = %dL, atol = 1e-10, rtol = 1e-10))",
          method,
          cores
        ),
        pre,
        sprintf(".Call('_rxTestParFail', %dL, PACKAGE = 'rxode2')", hook),
        "r <- tryCatch(sol(), error = function(e) conditionMessage(e))",
        "cat('FIRST-ERROR:', if (is.character(r)) r else 'none', '\\n')",
        ".Call('_rxTestParFail', 0L, PACKAGE = 'rxode2')",
        "s <- sol()",
        "ok <- all(abs(s$cen - 100 * exp(-0.3 * s$time)) < 1e-6) && nrow(s) == sum(ev$evid == 0)",
        "cat('NEXT-SOLVE-OK:', ok, '\\n')",
        extra,
        "cat('ALIVE\\n')"
      ),
      .script
    )
    # system2(env=) makes the Windows child fail at once (status 5): the variables
    # are set in this process and inherited
    .out <- withr::with_envvar(
      c(NOT_CRAN = "true", OMP_NUM_THREADS = "4"),
      suppressWarnings(
        system2(
          file.path(R.home("bin"), "Rscript"),
          args = c("--vanilla", shQuote(.script)),
          stdout = TRUE,
          stderr = TRUE
        )
      )
    )
    unlink(.script)
    .out
  }

  test_that("liblsoda: a context that cannot be prepared is an R error with 4 threads", {
    skip_on_cran()
    .out <- .pseErrScript(1L)
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_true(any(grepl("FIRST-ERROR: .*not enough memory for lsoda context", .out)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK: TRUE", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
  })

  test_that("liblsoda: a std::bad_alloc inside the loop is an R error with 4 threads", {
    skip_on_cran()
    .out <- .pseErrScript(2L)
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_true(any(grepl("FIRST-ERROR: .*not enough memory while solving", .out)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK: TRUE", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
  })

  test_that("rxode2LinCmtSolveErr is in the table and binds by name", {
    expect_identical(sum(names(.rxode2ptrs()) == "rxode2LinCmtSolveErr"), 1L)
    expect_true(.Call("_rxTestSolveErrHook", .rxode2ptrs(), PACKAGE = "rxode2"))
    expect_false(.Call("_rxTestSolveErrHook", list(), PACKAGE = "rxode2"))
  })

  test_that("rxode2LinCmtSolveErr called inside the loop is an R error after it", {
    skip_on_cran()
    .pre <- "cat('HOOK:', .Call('_rxTestSolveErrHook', .rxode2ptrs(), PACKAGE = 'rxode2'), '\\n')"
    for (.cores in c(4L, 1L)) {
      .out <- .pseErrScript(3L, cores = .cores, pre = .pre)
      .info <- paste(utils::tail(.out, 15), collapse = "\n")
      expect_true(any(grepl("HOOK: TRUE", .out, fixed = TRUE)), info = .info)
      expect_true(any(grepl("FIRST-ERROR: .*linCmt test: not enough memory for the rate history", .out)), info = .info)
      expect_true(any(grepl("NEXT-SOLVE-OK: TRUE", .out, fixed = TRUE)), info = .info)
      expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
    }
  })

  test_that("the same errors are raised with 1 thread", {
    skip_on_cran()
    .out <- .pseErrScript(1L, cores = 1L)
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_true(any(grepl("FIRST-ERROR: .*not enough memory for lsoda context", .out)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK: TRUE", .out, fixed = TRUE)), info = .info)
    .out <- .pseErrScript(2L, cores = 1L)
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_true(any(grepl("FIRST-ERROR: .*not enough memory while solving", .out)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK: TRUE", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
  })

  test_that("every solver method's per-subject loop raises a C++ exception as an R error with 4 threads", {
    skip_on_cran()
    # hook 4 throws std::bad_alloc at the start of each subject's solve
    # (RX_PAR_SUBJECT), so each method whose loop is not wrapped crashes R;
    # Fortran lsoda has no parallel loop.  The GPU methods run on the host
    # build, as timelines and, with alag() (m2), as batched rounds.
    .out <- .pseErrScript(
      0L,
      extra = c(
        "for (meth in setdiff(eval(formals(rxSolve)$method), 'lsoda')) {",
        "  .Call('_rxTestParFail', 4L, PACKAGE = 'rxode2')",
        "  r <- tryCatch(as.data.frame(rxSolve(m, c(k = 0.3), ev, method = meth, cores = 4L, gpuBackend = 'cpu')), error = function(e) conditionMessage(e))",
        "  .Call('_rxTestParFail', 0L, PACKAGE = 'rxode2')",
        "  if (!is.character(r) || !grepl('not enough memory while solving|adjoint expansion', r[1])) cat('METHOD-NOT-RAISED:', meth, '\\n')",
        "}",
        "m2 <- rxode2('d/dt(cen) = -k * cen; alag(cen) = 0.1; cp = cen')",
        "for (meth in grep('^gpu', eval(formals(rxSolve)$method), value = TRUE)) {",
        "  .Call('_rxTestParFail', 4L, PACKAGE = 'rxode2')",
        "  r <- tryCatch(as.data.frame(rxSolve(m2, c(k = 0.3), ev, method = meth, cores = 4L, gpuBackend = 'cpu')), error = function(e) conditionMessage(e))",
        "  .Call('_rxTestParFail', 0L, PACKAGE = 'rxode2')",
        "  if (!is.character(r) || !grepl('not enough memory while solving', r[1])) cat('METHOD-NOT-RAISED:', meth, 'alag\\n')",
        "}",
        "cat('NEXT-SOLVE-OK-2:', isTRUE(all.equal(sol()$cen, s$cen)), '\\n')"
      )
    )
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_false(any(grepl("METHOD-NOT-RAISED", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK-2: TRUE", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
  })

  test_that("GPU methods: a subject's error is raised, not the failed launch after it", {
    skip_on_cran()
    .out <- .pseErrScript(
      0L,
      extra = c(
        # the launch that fails is a timeline launch
        "options(rxode2.gpuTimeline = TRUE)",
        ".Call('_rxTestParFail', 5L, PACKAGE = 'rxode2')",
        "r <- tryCatch(as.data.frame(rxSolve(m, c(k = 0.3), ev, method = 'gpuT54', cores = 4L, gpuBackend = 'cpu')), error = function(e) conditionMessage(e))",
        ".Call('_rxTestParFail', 0L, PACKAGE = 'rxode2')",
        "cat('GPU-ERROR:', if (is.character(r)) r else 'none', '\\n')",
        "cat('NEXT-SOLVE-OK-2:', isTRUE(all.equal(sol()$cen, s$cen)), '\\n')"
      )
    )
    .info <- paste(utils::tail(.out, 15), collapse = "\n")
    expect_true(any(grepl("GPU-ERROR: .*not enough memory while solving", .out)), info = .info)
    expect_true(any(grepl("NEXT-SOLVE-OK-2: TRUE", .out, fixed = TRUE)), info = .info)
    expect_true(any(grepl("ALIVE", .out, fixed = TRUE)), info = .info)
  })
})
