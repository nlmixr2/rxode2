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
      # a solve joins its own library only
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

  test_that("a library rebuilt at its own path joins (its model variables are still registered)", {
    # rxClean() unloads and deletes a registered model's library; nlmixr2est then
    # rebuilds its cached bundle models from their normalized text.  model_vars()
    # returns rxode2's registered copy (the first text's md5s): the join must
    # take it as the same model, as a synchronous build does, not fail (the fit
    # would decline to finite differences)
    .txt <- sprintf("a = 0.4129; d/dt(x) = -a*x + 0*%s; y = x + 1", .nonce())
    .ev <- et(amt = 1) |> et(0:3)
    .m1 <- rxode2(.txt)
    .s1 <- rxSolve(.m1, .ev)
    .dll <- rxDll(.m1)
    suppressMessages(rxode2(sprintf("b = 2; d/dt(z) = -b*z + 0*%s", .nonce())))
    dyn.unload(.dll)
    unlink(.dll)
    expect_false(file.exists(.dll))
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m2 <- suppressMessages(rxode2(rxNorm(.m1)))
      expect_identical(rxDll(.m2), .dll)
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[.dll]]))
      expect_no_error(.rxi(".rxCompileAsyncEnd")(.tok))
    })
    expect_true(file.exists(.dll))
    expect_equal(rxSolve(.m2, .ev)$y, .s1$y)
    # a library of another model still fails the check
    .mv <- rxModelVars(.m1)
    .mvF <- .mv
    .mvF$md5[["file_md5"]] <- "0"
    expect_true(.rxi(".rxCompileSameModelVars")(.mv, .mvF))
    .mvF$md5[["parsed_md5"]] <- "0"
    expect_true(.rxi(".rxCompileSameModelVars")(.mv, .mvF))
    .mvP <- .mv
    .mvP$trans[["prefix"]] <- "rx_0_"
    expect_false(.rxi(".rxCompileSameModelVars")(.mv, .mvP))
    .mvS <- .mv
    .mvS$state <- c(.mvS$state, "zz")
    expect_false(.rxi(".rxCompileSameModelVars")(.mv, .mvS))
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

  test_that("a deleted library rebuilt by rxDynLoad() inside a scope is loaded", {
    .m <- rxode2(sprintf("a = 0.4132; d/dt(x) = -a*x + 0*%s", .nonce()))
    .ev <- et(amt = 1) |> et(0:2)
    .s <- as.data.frame(rxSolve(.m, .ev))
    rxDelete(.m)
    expect_false(file.exists(rxDll(.m)))
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      expect_true(suppressMessages(rxDynLoad(.m)))
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      expect_equal(as.data.frame(rxSolve(.m, .ev)), .s)
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
  })

  test_that("rxDelete() drops a pending build instead of loading it later", {
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- rxode2(sprintf("a = 0.4133; d/dt(x) = -a*x + 0*%s", .nonce()))
      .dll <- rxDll(.m)
      expect_false(is.null(.rxi(".rxCompileAsyncEnv")$pend[[.dll]]))
      expect_true(rxDelete(.m))
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      expect_no_error(.rxi(".rxCompileAsyncEnd")(.tok))
      expect_false(file.exists(.dll))
      expect_false(dir.exists(paste0(rxC(.m), ".lock")))
    })
  })

  test_that("an implicit-method solve of a pending model joins its Jacobian model", {
    .ev <- et(amt = 1) |> et(0:4)
    .txt <- sprintf("a = 0.4135; d/dt(x) = -a*x + 0*%s", .nonce())
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 2L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .m <- rxode2(.txt)
      # the solve swaps in the Jacobian model: it is joined and stays cached
      .j <- .rxi(".rxJacCached")(.m)
      expect_true(is.null(.rxi(".rxCompileAsyncEnv")$pend[[rxDll(.j$obj)]]))
      expect_true(rxIsLoaded(.j$obj))
      .s <- as.data.frame(rxSolve(.m, .ev, method = "ros4"))
      expect_identical(.rxi(".rxJacCached")(.m), .j)
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
    expect_equal(.s$x, exp(-0.4135 * (0:4)), tolerance = 1e-4)
  })

  test_that("a build into a shared directory stays synchronous", {
    # one Makevars/extraC.h per directory: the next model would rewrite it
    .d <- withr::local_tempdir()
    .mv <- rxModelVars(sprintf("a = 0.4134; d/dt(x) = -a*x + 0*%s", .nonce()))
    withr::with_options(list(rxode2.compile.async = TRUE, rxode2.compile.jobs = 1L), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      on.exit(suppressMessages(try(.rxi(".rxCompileAsyncEnd")(.tok), silent = TRUE)), add = TRUE)
      .dll <- suppressMessages(rxCompile(.mv, dir = .d))
      expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
      expect_true(file.exists(rxDll(.dll)))
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
  })

  test_that("compiles are synchronous outside a scope or when off", {
    expect_false(.rxi(".rxCompileAsyncOn")())
    # off by default: a scope alone does not start background builds
    expect_identical(.rxi(".rxCompileAsyncJobs")(), 0L)
    .tok0 <- .rxi(".rxCompileAsyncBegin")()
    expect_false(.rxi(".rxCompileAsyncOn")())
    .m0 <- suppressMessages(rxode2(sprintf("a = 0.4130; d/dt(x) = -a*x + 0*%s", .nonce())))
    expect_length(.rxi(".rxCompileAsyncEnv")$pend, 0L)
    expect_true(file.exists(rxDll(.m0)))
    .rxi(".rxCompileAsyncEnd")(.tok0)
    withr::with_options(list(rxode2.compile.async = FALSE), {
      .tok <- .rxi(".rxCompileAsyncBegin")()
      expect_false(.rxi(".rxCompileAsyncOn")())
      .rxi(".rxCompileAsyncEnd")(.tok)
    })
  })
})
