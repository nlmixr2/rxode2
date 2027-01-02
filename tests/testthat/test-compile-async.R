rxTest({
  # internal (non-exported) helpers of the package under test
  .rxi <- function(.n) utils::getFromNamespace(.n, "rxode2")
  # a model text no cache (a persistent rxode2 cache included) can hold yet, so each
  # build below really compiles
  .nonce <- function() sprintf("%.0f%04d", as.numeric(Sys.time()) * 1000, sample.int(9999L, 1L))

  test_that("background compiles give the same models and solves", {
    .n <- .nonce()
    .txt <- function(k) {
      sprintf(
        "ka = %s; cl = 1.1; d/dt(depot) = -ka*depot; d/dt(center) = ka*depot - cl*center; cp = center + 0*%s",
        k,
        .n
      )
    }
    .ev <- et(amt = 10) |> et(seq(0, 12, by = 2))
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 2L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(.rxi(".rxCompileAsyncEnd")(.tok), add = TRUE)
      .m1 <- rxode2(.txt("0.731"))
      .m2 <- rxode2(.txt("0.732"))
      .m3 <- rxode2(.txt("0.733")) # a third queues (2 jobs): R does not wait
      .pd <- .rxi(".rxCompileAsyncEnv")$pend
      # all three are background builds (nothing was in a cache)
      for (.m in list(.m1, .m2, .m3)) {
        expect_false(is.null(.pd[[rxDll(.m)]]))
      }
      .running <- sum(vapply(.pd, function(.p) !is.null(.p$pid) && is.null(.p$status), logical(1)))
      expect_lte(.running, 2L)
      # a solve joins its own library only (queued, it waits for a free slot)
      .s2 <- rxSolve(.m2, .ev)
      expect_true(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m2)]]))
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m1)]]))
      # the same model again joins its pending build
      .m3b <- rxode2(.txt("0.733"))
      expect_true(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m3)]]))
      # one model joined on its own
      expect_true(.rxi(".rxCompileAsyncJoinModel")(.m1))
      expect_false(.rxi(".rxCompileAsyncJoinModel")(.m1))
      .rxi(".rxCompileAsyncEnd")(.tok)
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      .s1 <- as.data.frame(rxSolve(.m1, .ev))
    })
    # the same model compiled in the foreground, from scratch: its library is removed
    # first, so this is a second build, not a reload of the background one
    .dll <- rxDll(.m1)
    rxDelete(.m1)
    expect_false(file.exists(.dll))
    withr::with_options(list(rxode2.compile.async = FALSE), {
      .k1 <- rxode2(.txt("0.731"))
      expect_true(file.exists(rxDll(.k1)))
      expect_equal(rxModelVars(.k1), rxModelVars(.m1))
      expect_identical(as.data.frame(rxSolve(.k1, .ev)), .s1)
    })
  })

  test_that("background compiles are on by default; jobs follow the caller's cores", {
    .jobs <- .rxi(".rxCompileAsyncJobs")
    .begin <- .rxi(".rxCompileAsyncBegin")
    .end <- .rxi(".rxCompileAsyncEnd")
    withr::with_options(list(rxode2.compile.async = NULL, rxode2.compile.jobs = NULL), {
      expect_identical(.jobs(), min(3L, getRxThreads()))
      expect_identical(.jobs(8L), 3L)
      expect_identical(.jobs(1L), 1L)
      .tok1 <- .begin(cores = 1L)
      expect_identical(.jobs(), 1L)
      .tok2 <- .begin(cores = 8L)
      expect_identical(.jobs(), 3L)
      .end(.tok2)
      expect_identical(.jobs(), 1L)
      .end(.tok1)
      expect_identical(.jobs(), min(3L, getRxThreads()))
      # no cores, or rxControl()'s 0, takes the thread count
      .tok0 <- .begin(cores = 0L)
      expect_identical(.jobs(), min(3L, getRxThreads()))
      .end(.tok0)
      withr::with_options(list(rxode2.compile.jobs = 2L), expect_identical(.jobs(8L), 2L))
      withr::with_options(list(rxode2.compile.async = FALSE), expect_identical(.jobs(8L), 0L))
      withr::with_options(list(rxode2.compile.jobs = 0L), expect_identical(.jobs(), 0L))
    })
  })

  test_that("rxControl(compileCores=) is separate from cores and defaults to NULL", {
    expect_null(rxControl()$compileCores)
    expect_identical(rxControl(compileCores = 2)$compileCores, 2L)
    expect_identical(rxControl(cores = 4L, compileCores = 1L)$cores, 4L)
    expect_error(rxControl(compileCores = -1L))
    expect_error(rxControl(compileCores = NA))
  })

  test_that("an ended scope leaves `keep` pending; a later end is a no-op", {
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .f <- function() {
        .tok <- .rxi(".rxCompileAsyncBegin")()
        on.exit(.rxi(".rxCompileAsyncEnd")(.tok), add = TRUE)
        .m <- rxode2(sprintf("a = 0.4131; d/dt(x) = -a*x + 0*%s", .nonce()))
        .rxi(".rxCompileAsyncEnd")(.tok, keep = rxDll(.m))
        .m
      }
      .m <- .f()
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m)]]))
      expect_false(.rxi(".rxCompileAsyncOn")())
      # joined at its first load
      expect_true(rxDynLoad(.m))
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      expect_true(rxIsLoaded(.m))
    })
  })

  test_that("joining a queued build keeps to the job limit", {
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m1 <- rxode2(sprintf("a = 0.4136; d/dt(x) = -a*x + 0*%s", .nonce()))
      .m2 <- rxode2(sprintf("a = 0.4137; d/dt(x) = -a*x + 0*%s", .nonce()))
      # a fast (ccache) build of .m1 may be done already, so .m2 may have started:
      # only the limit itself is checked, not whether .m2 is still queued
      expect_lte(.rxi(".rxCompileAsyncRunning")(), 1L)
      .n <- 0L
      .start <- .rxi(".rxCompileAsyncStart")
      testthat::local_mocked_bindings(
        .rxCompileAsyncStart = function(dll) {
          .n <<- max(.n, .rxi(".rxCompileAsyncRunning")())
          .start(dll)
        }
      )
      expect_true(.rxi(".rxCompileAsyncJoinModel")(.m2))
      # nothing else was running when .m2 started
      expect_identical(.n, 0L)
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
  })

  test_that("a recompile joins its pending build when an existing path is spelled differently (#2706)", {
    # as Windows' shortPathName(): only a path that exists is rewritten
    .norm <- .rxi(".normalizePath")
    testthat::local_mocked_bindings(
      .normalizePath = function(path, ...) {
        .o <- .norm(path, ...)
        ifelse(dir.exists(path) & grepl("[.]rxd$", .o), paste0(dirname(.o), "/./", basename(.o)), .o)
      }
    )
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L, rxode2.buildLockTimeout = 2), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .txt <- sprintf("a = 0.4138; d/dt(x) = -a*x + 0*%s", .nonce())
      .m1 <- rxode2(.txt)
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m1)]]))
      expect_no_message(.m1b <- rxode2(.txt), message = "waiting for lock")
      expect_identical(rxDll(.m1b), rxDll(.m1))
      expect_true(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m1)]]))
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
  })

  test_that("compiles are synchronous outside a scope or when off", {
    expect_false(.rxi(".rxCompileAsyncOn")())
    withr::with_options(list(rxode2.compile.async = FALSE), {
      expect_identical(.rxi(".rxCompileAsyncJobs")(), 0L)
      # off: a scope alone does not start background builds
      .tok0 <- .rxi(".rxCompileAsyncBegin")()
      expect_false(.rxi(".rxCompileAsyncOn")())
      .m0 <- suppressMessages(rxode2(sprintf("a = 0.4130; d/dt(x) = -a*x + 0*%s", .nonce())))
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      expect_true(file.exists(rxDll(.m0)))
      .rxi(".rxCompileAsyncEnd")(.tok0)
    })
  })
})
