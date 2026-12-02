rxTest({
  # internal (non-exported) helpers of the package under test
  .rxi <- function(.n) utils::getFromNamespace(.n, "rxode2")
  # a model text no cache (a persistent rxode2 cache included) can hold yet, so each
  # build below really compiles
  .nonce <- function() sprintf("%.0f%04d", as.numeric(Sys.time()) * 1000, sample.int(9999L, 1L))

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
})
