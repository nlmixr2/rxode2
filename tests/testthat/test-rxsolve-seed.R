rxTest({
  # An explicit rxSolve(seed=) must not depend on an earlier rxSetSeed()
  # (#1507) and must leave the caller's .Random.seed as it was (#1503)

  .modRef <- function() {
    model({
      C <- 0 + err
    })
  }
  .ev <- et(0:9)
  .solve <- function(...) {
    rxSolve(.modRef, .ev, sigma = lotri::lotri(err ~ 1), returnType = "data.frame", ...)$C
  }

  test_that("rxSolve(seed=) is reproducible after rxSetSeed()", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    rxSetSeed(-1L)
    .ref <- .solve(seed = 10)
    rxSetSeed(1L)
    expect_equal(.solve(seed = 10), .ref)
    expect_equal(.solve(seed = 10), .ref)
  })

  test_that("rxSolve(seed=) keeps the rxSetSeed() stream where it was", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    rxSetSeed(5L)
    .solve(seed = 10)
    expect_equal(rxGetSeed(), 5L)
    rxSetSeed(-1L)
    .solve(seed = 10)
    expect_equal(rxGetSeed(), -1L)
  })

  test_that("without seed=, rxSolve() still follows rxSetSeed()", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    rxSetSeed(3L)
    .a <- .solve()
    expect_false(rxGetSeed() == 3L)
    rxSetSeed(3L)
    expect_equal(.solve(), .a)
  })

  test_that("rxSolve(seed=) suspends rxSetSeed() for an rxode2() model too", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    .m <- rxode2({
      z <- rxnorm()
    })
    rxSetSeed(-1L)
    .ref <- rxSolve(.m, .ev, seed = 7, returnType = "data.frame")$z
    rxSetSeed(2L)
    expect_equal(rxSolve(.m, .ev, seed = 7, returnType = "data.frame")$z, .ref)
    expect_equal(rxGetSeed(), 2L)
  })

  test_that("rxSolve(seed=) restores the caller's .Random.seed", {
    set.seed(1)
    .before <- .Random.seed
    .a <- .solve(seed = 42)
    expect_identical(.Random.seed, .before)
    .u <- runif(1)
    set.seed(1)
    expect_equal(.u, runif(1))
    # the draws for a given seed are what set.seed(seed) gives
    set.seed(99)
    expect_equal(.solve(seed = 42), .a)
    set.seed(42)
    expect_equal(.solve(), .a)
  })

  test_that("rxSolve(seed=) leaves no .Random.seed when there was none", {
    .old <- .rxGetRandomSeed()
    on.exit(.rxRestoreRandomSeed(.old), add = TRUE)
    .rxRestoreRandomSeed(NULL)
    .solve(seed = 42)
    expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  })

  test_that("rxControl(seed=) leaves the session's random stream alone (#1550)", {
    set.seed(1)
    .before <- .Random.seed
    .ctl <- rxControl(seed = 10)
    expect_identical(.Random.seed, .before)
    expect_equal(.ctl$seed, 10)
  })

  test_that("a seed carried in the control works like rxSolve(seed=) (#1550)", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    .m <- function() {
      model({
        C <- rxnorm()
      })
    }
    .mSeed <- function() {
      seed <- 10
      model({
        C <- rxnorm()
      })
    }
    rxSetSeed(-1L)
    .ref <- rxSolve(.m, .ev, seed = 10, returnType = "data.frame")$C
    set.seed(1)
    .before <- .Random.seed
    rxSetSeed(3L)
    expect_equal(rxSolve(.mSeed, .ev, returnType = "data.frame")$C, .ref)
    expect_equal(rxGetSeed(), 3L)
    expect_identical(.Random.seed, .before)
    # a control list spread into rxSolve() gives the same draws
    .ctl <- rxControl(seed = 10, returnType = "data.frame")
    expect_equal(do.call(rxSolve, c(list(.m, .ev), .ctl))$C, .ref)
  })

  test_that("re-solving by assignment reapplies the stored seed (#1550)", {
    on.exit(rxSetSeed(-1L), add = TRUE)
    .m <- function() {
      model({
        C <- a + err
      })
    }
    .sig <- lotri::lotri(err ~ 1)
    rxSetSeed(-1L)
    .s1 <- rxSolve(.m, c(a = 1), .ev, sigma = .sig, seed = 10)
    expect_equal(.s1$.args$seed, 10)
    set.seed(1)
    .before <- .Random.seed
    rxSetSeed(3L)
    .s2 <- .s1
    .s2$a <- 2
    expect_equal(.s2$C, .s1$C + 1)
    .s3 <- .s1
    .s3[["params"]] <- c(a = 3)
    expect_equal(.s3$C, .s1$C + 2)
    .s4 <- .s1
    .s4[, "a"] <- 4
    expect_equal(.s4$C, .s1$C + 3)
    expect_equal(rxGetSeed(), 3L)
    expect_identical(.Random.seed, .before)
    # without a stored seed a re-solve still draws fresh values
    rxSetSeed(-1L)
    .s5 <- rxSolve(.m, c(a = 1), .ev, sigma = .sig)
    .s6 <- .s5
    .s6$a <- 2
    expect_false(isTRUE(all.equal(.s6$C, .s5$C + 1)))
  })

  test_that("rxSolve() without seed= still follows set.seed()", {
    set.seed(5)
    .a <- .solve()
    set.seed(5)
    expect_equal(.solve(), .a)
  })
  test_that("seeds drawn before the etTrans() callback are not handed out again (#1928)", {
    .m <- rxode2({
      cl <- exp(eta.cl)
      d / dt(central) <- -cl * central
    })
    .ev <- et(amt = 100) |> et(c(1, 2)) |> et(id = 1:3)
    .tr <- etTrans(.ev, .m)
    .sim <- function(e) {
      rxWithSeed(42, rxSolve(.m, NULL, e, omega = lotri::lotri(eta.cl ~ 1), nSub = 3))$params$eta.cl
    }
    .ref <- .sim(.ev)
    expect_equal(.sim(.tr), .ref)
    # the same seed gives the same etas when no Rcpp export is reached
    .orig <- etTrans
    local_mocked_bindings(etTrans = function(inData, obj, ...) {
      if (inherits(inData, "rxEtTran")) inData else .orig(inData, obj, ...)
    })
    expect_equal(.sim(.tr), .ref)
    # the etas do not share the thread engines' key (the first seed)
    .s <- withr::with_seed(42, floor(runif(1, 1, 4294967295)))
    .first <- rxWithSeed(1, rxRmvn(3, 0, matrix(1)), rxseed = .s)[, 1]
    expect_false(isTRUE(all.equal(.ref, .first)))
  })
})
