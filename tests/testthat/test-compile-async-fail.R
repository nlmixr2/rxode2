rxTest({
  # internal (non-exported) helpers of the package under test
  .rxi <- function(.n) utils::getFromNamespace(.n, "rxode2")
  # a model text no cache (a persistent rxode2 cache included) can hold yet, so each
  # build below really compiles
  .nonce <- function() sprintf("%.0f%04d", as.numeric(Sys.time()) * 1000, sample.int(9999L, 1L))

  test_that("a background build that fails is reported when it is joined", {
    .txt <- sprintf("a = 0.4127; d/dt(x) = -a*x + 0*%s", .nonce())
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L, rxode2.compile.O = "zz"), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- suppressMessages(rxode2(.txt))
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m)]]))
      expect_error(suppressMessages(.rxi(".rxCompileAsyncEnd")(.tok)), "error building model")
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
    })
  })

  test_that("a failed background build joined from a C binder is an R error", {
    # this .Call entry joins the pending build before binding the model's
    # functions; a failed build must not abort R there
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L, rxode2.compile.O = "zz"), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- suppressMessages(rxode2(paste0("a = 0.53811; d/dt(x) = -a*x + 0*", .nonce())))
      .tr <- rxModelVars(.m)$trans
      expect_error(
        suppressMessages(
          .Call("_rxode2_eventSensLoadFull", .tr, 0L, 1L, 1L, 0L, 0L, 0L, PACKAGE = "rxode2")
        ),
        "error building model"
      )
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      suppressMessages(.rxi(".rxCompileAsyncEnd")(.tok))
    })
  })

  test_that("a failed background build joined on its own errors as a synchronous build does", {
    .txt <- sprintf("a = 0.4128; d/dt(x) = -a*x + 0*%s", .nonce())
    .msgSync <- NULL
    withr::with_options(list(rxode2.compile.async = FALSE, rxode2.compile.O = "zz"), {
      .e <- tryCatch(
        withCallingHandlers(rxode2(.txt), message = function(m) {
          .msgSync <<- c(.msgSync, conditionMessage(m))
          invokeRestart("muffleMessage")
        }),
        error = function(e) conditionMessage(e)
      )
      expect_match(.e, "error building model")
    })
    .msgAsync <- NULL
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L, rxode2.compile.O = "zz"), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- rxode2(.txt)
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.m)]]))
      .e <- tryCatch(
        withCallingHandlers(.rxi(".rxCompileAsyncJoinModel")(.m), message = function(m) {
          .msgAsync <<- c(.msgAsync, conditionMessage(m))
          invokeRestart("muffleMessage")
        }),
        error = function(e) conditionMessage(e)
      )
      expect_match(.e, "error building model")
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
    # the same report: its headline and the pointers to rxLastCompile()
    .head <- function(.m) sum(trimws(.m) == "Error building the model: error building model")
    expect_identical(.head(.msgAsync), 1L)
    expect_identical(.head(.msgSync), 1L)
    for (.l in grep("rxLastCompile", .msgSync, fixed = TRUE, value = TRUE)) {
      expect_true(.l %in% .msgAsync)
    }
  })
})

rxTest({
  .rxi <- function(.n) utils::getFromNamespace(.n, "rxode2")
  # an interrupt is a condition, not an error: the join's tryCatch(error=) lets it through
  .simInterrupt <- function() {
    stop(structure(class = c("rxSimInterrupt", "condition"), list(message = "simulated interrupt", call = NULL)))
  }

  test_that("an interrupt in the join closes the scope but a later end joins the pending builds", {
    .txt <- sprintf("a = 0.4129; d/dt(x) = -a*x + 0*%.0f", as.numeric(Sys.time()) * 1000)
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .env <- .rxi(".rxCompileAsyncEnv")
      .on0 <- .env$on
      .cores0 <- .env$cores
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- suppressMessages(rxode2(.txt))
      expect_false(is.null(.env$pend[[rxDll(.m)]]))
      .real <- .rxi(".rxCompileJoinAll")
      .n <- 0L
      testthat::local_mocked_bindings(
        .rxCompileJoinAll = function(keep = character(0), tok = NULL) {
          .n <<- .n + 1L
          if (.n == 1L) {
            .simInterrupt()
          }
          .real(keep, tok)
        },
        .package = "rxode2"
      )
      expect_equal(tryCatch(.rxi(".rxCompileAsyncEnd")(.tok), rxSimInterrupt = function(e) "int"), "int")
      # closed at once: a caller that drops the token leaves no scope open
      expect_false(.tok$open)
      expect_equal(.env$on, .on0)
      expect_equal(.env$cores, .cores0)
      expect_true(.tok$join)
      expect_false(is.null(.env$pend[[rxDll(.m)]]))
      suppressMessages(.rxi(".rxCompileAsyncEnd")(.tok))
      expect_false(.tok$join)
      expect_equal(.env$on, .on0)
      expect_length(.env$pend, 0L)
    })
  })

  test_that("a build error from before an interrupt is raised by the end that finishes the join", {
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .env <- .rxi(".rxCompileAsyncEnv")
      expect_length(.env$pend, 0L)
      .tok <- .rxi(".rxCompileAsyncBegin")()
      expect_true(.tok$open)
      .env$pend <- list(rxFakeA = list(), rxFakeB = list())
      on.exit(.env$pend <- list(), add = TRUE)
      .int <- TRUE
      testthat::local_mocked_bindings(
        .rxCompileJoin = function(dll) {
          if (dll == "rxFakeB" && .int) {
            .int <<- FALSE
            .simInterrupt()
          }
          .env$pend[[dll]] <- NULL
          if (dll == "rxFakeA") {
            stop("build A failed", call. = FALSE)
          }
          invisible()
        },
        .package = "rxode2"
      )
      expect_equal(tryCatch(.rxi(".rxCompileAsyncEnd")(.tok), rxSimInterrupt = function(e) "int"), "int")
      expect_named(.env$pend, "rxFakeB")
      expect_error(.rxi(".rxCompileAsyncEnd")(.tok), "build A failed")
      expect_false(.tok$join)
      expect_length(.env$pend, 0L)
      expect_null(.rxi(".rxCompileAsyncEnd")(.tok))
    })
  })
})
