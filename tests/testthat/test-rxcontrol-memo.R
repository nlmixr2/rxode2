rxTest({
  # The rxSolve(NULL) branch caches the control it built last.  Every build
  # must equal the build the same call makes with an empty cache, whatever was
  # built in between, and a build that warns must warn every time.

  .clear <- function() {
    .rxControlMemo$key <- NULL
    .rxControlMemo$value <- NULL
  }

  .fresh <- function(args) {
    .clear()
    do.call(rxControl, args)
  }

  .sets <- list(
    list(),
    list(cores = 1L),
    list(cores = 2L),
    list(method = "dop853"),
    list(method = "lsoda"),
    list(method = "liblsoda", cores = 1L),
    list(atol = 1e-10),
    list(rtol = 1e-10, atol = 1e-10),
    list(maxsteps = 1000L),
    list(hmax = 1),
    list(hmax = NULL),
    list(hmin = 0.1),
    list(sigdig = 4),
    list(nSub = 10L),
    list(nStud = 2L),
    list(seed = 42L),
    list(addDosing = TRUE),
    list(addDosing = NA),
    list(keep = "WT"),
    list(keep = c("WT", "SEX")),
    list(drop = "cp"),
    list(returnType = "data.frame"),
    list(returnType = "matrix"),
    list(covsInterpolation = "nocb"),
    list(safeZero = FALSE),
    list(nonmem = TRUE),
    list(ssMethod = "anderson"),
    list(scale = c(cent = 2)),
    list(minSS = 5L, maxSS = 100L),
    list(indLinMatExpOrder = 3L),
    list(cores = 1L, method = "dop853", atol = 1e-8, maxsteps = 500L)
  )

  .ref <- lapply(.sets, .fresh)

  test_that("a cached control equals the control built with an empty cache", {
    for (.i in seq_along(.sets)) {
      expect_identical(do.call(rxControl, .sets[[.i]]), .ref[[.i]], info = paste("set", .i))
    }
  })

  test_that("interleaving controls never serves a stale one", {
    .ord <- c(seq_along(.sets), rev(seq_along(.sets)), rep(c(1L, 2L, 4L), 3))
    for (.i in .ord) {
      expect_identical(do.call(rxControl, .sets[[.i]]), .ref[[.i]], info = paste("set", .i))
    }
  })

  test_that("an option the build reads invalidates the cache", {
    .clear()
    .a <- rxControl(cores = 1L)
    .op <- options(rxode2.useLinCmt = TRUE)
    .b <- rxControl(cores = 1L)
    options(.op)
    .c <- rxControl(cores = 1L)
    expect_false(identical(.a$useLinCmt, .b$useLinCmt))
    expect_identical(.c, .a)
  })

  test_that("a build that warns warns every time", {
    .clear()
    expect_warning(rxControl(istateReset = FALSE), "deprecated")
    expect_warning(rxControl(istateReset = FALSE), "deprecated")
    .clear()
    expect_warning(rxControl(keep = "id"), "keep")
    expect_warning(rxControl(keep = "id"), "keep")
    .clear()
    expect_warning(rxControl(dense = TRUE, method = "ck54"), "ck54")
    expect_warning(rxControl(dense = TRUE, method = "ck54"), "ck54")
  })

  test_that("a build that stops stops every time", {
    .clear()
    expect_error(rxControl(minSS = 100L, maxSS = 5L))
    expect_error(rxControl(minSS = 100L, maxSS = 5L))
  })

  test_that("a positional call is not cached", {
    .clear()
    expect_null(.rxControlMemoKey(quote(rxSolve(NULL, 1, 2)), environment(), list()))
  })

  test_that("solves with repeated controls give the same answer", {
    .m <- rxode2({
      d/dt(depot) <- -ka * depot
      d/dt(cent) <- ka * depot - ke * cent
      cp <- cent / v
    })
    .ev <- et(amt = 100) |> et(seq(0, 24, 4))
    .p <- data.frame(ka = c(1, 1.2), ke = c(0.1, 0.2), v = c(20, 25))
    .clear()
    .s1 <- rxSolve(.m, .p, .ev, cores = 1L)
    .s2 <- rxSolve(.m, .p, .ev, cores = 1L)
    .s3 <- rxSolve(.m, .p, .ev, cores = 1L, atol = 1e-10)
    .s4 <- rxSolve(.m, .p, .ev, cores = 1L)
    expect_equal(as.data.frame(.s2), as.data.frame(.s1))
    expect_equal(as.data.frame(.s4), as.data.frame(.s1))
    expect_equal(.s3$cp, .s1$cp, tolerance = 1e-5)
  })
})
