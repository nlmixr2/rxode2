rxTest({
  # The key of the translation cache (.rxEtTransCached()) holds everything the
  # translation reads, by value: a solve after any of it has changed must
  # answer as it would with an empty cache.

  # these tests need the cache on, whatever the session has set
  .oldOpt <- options(rxode2.etTransCache = TRUE)

  .clear <- function() {
    .rxEtTransCacheClear()
  }

  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cent) <- ka * depot - ke * cent
    cp <- cent / v
  })
  .p <- c(ka = 1, ke = 0.1, v = 20)
  .sum <- function(x) sum(as.data.frame(x)$cp)
  .ev <- function(amt = 100) {
    data.frame(
      id = 1L,
      time = c(0, 1, 2, 4, 8),
      amt = c(amt, NA, NA, NA, NA),
      evid = c(1L, 0L, 0L, 0L, 0L)
    )
  }

  test_that("a table edited in place is not served the translation of what it was", {
    # data.table::set() edits without copying, so a key holding the table by
    # reference would compare the edited table against itself
    .dt <- data.table::data.table(.ev())
    .clear()
    .a <- .sum(rxSolve(.m, .p, .dt, cores = 1L))
    data.table::set(.dt, 1L, "amt", 999)
    .b <- .sum(rxSolve(.m, .p, .dt, cores = 1L))
    data.table::set(.dt, 1L, "amt", 100)
    .c <- .sum(rxSolve(.m, .p, .dt, cores = 1L))
    expect_false(isTRUE(all.equal(.a, .b)))
    expect_equal(.c, .a)
    # the same through a data.frame
    .df <- .ev()
    .clear()
    .d <- .sum(rxSolve(.m, .p, .df, cores = 1L))
    data.table::set(.df, 1L, "amt", 555)
    .e <- .sum(rxSolve(.m, .p, .df, cores = 1L))
    expect_false(isTRUE(all.equal(.d, .e)))
  })

  test_that("rxSetIni0() is honored after a cached solve", {
    # _ini0 is read inside etTrans() rather than passed to it, so it is in the
    # key; without it the second solve would answer with the first's table
    .evi <- data.frame(
      id = 1L,
      time = c(1, 2, 4),
      amt = c(100, NA, NA),
      evid = c(1L, 0L, 0L)
    )
    .old <- rxGetIni0()
    on.exit(rxSetIni0(.old), add = TRUE)
    rxSetIni0(TRUE)
    .clear()
    .a <- .sum(suppressWarnings(rxSolve(.m, .p, .evi, cores = 1L)))
    rxSetIni0(FALSE)
    expect_warning(.b <- .sum(rxSolve(.m, .p, .evi, cores = 1L)))
    rxSetIni0(TRUE)
    .c <- .sum(suppressWarnings(rxSolve(.m, .p, .evi, cores = 1L)))
    .clear()
    rxSetIni0(FALSE)
    .bFresh <- .sum(suppressWarnings(rxSolve(.m, .p, .evi, cores = 1L)))
    rxSetIni0(TRUE)
    expect_equal(.b, .bFresh)
    expect_equal(.c, .a)
  })

  test_that("rxGetIni0() reads rxSetIni0() without changing it", {
    .old <- rxGetIni0()
    on.exit(rxSetIni0(.old), add = TRUE)
    rxSetIni0(TRUE)
    expect_true(rxGetIni0())
    expect_true(rxGetIni0())
    rxSetIni0(FALSE)
    expect_false(rxGetIni0())
    expect_false(rxGetIni0())
    rxSetIni0(TRUE)
    expect_true(rxGetIni0())
  })

  test_that("an 'iCov' edited in place is not served the translation of what it was", {
    .mw <- rxode2({
      d / dt(cent) <- -ke * wt * cent
      cp <- cent
    })
    .evw <- .ev()
    .ic <- data.frame(id = 1L, wt = 1)
    .solve <- function() {
      .sum(rxSolve(.mw, c(ke = 0.1), .evw, iCov = .ic, cores = 1L))
    }
    .clear()
    .a <- .solve()
    data.table::set(.ic, 1L, "wt", 5)
    .b <- .solve()
    .clear()
    expect_identical(.b, .solve())
    expect_false(isTRUE(all.equal(.a, .b)))
  })

  test_that("a quieted translation is not served to a solve that should warn", {
    .ms <- rxode2({
      d / dt(cent) <- -ke * cent
      cp <- cent
      if (trt == "drug") {
        cp <- 2 * cent
      }
    })
    .warns <- function() {
      expect_warning(
        rxSolve(.ms, c(ke = 0.1, trt = 1), .ev(), cores = 1L),
        "is compared to strings"
      )
    }
    # 'params' gives the string, so etTrans() does not warn
    .clear()
    expect_no_warning(
      rxSolve(.ms, data.frame(ke = 0.1, trt = "drug"), .ev(), cores = 1L)
    )
    .warns()
    # 'iCov' gives the string, so the pass without it is quiet
    .clear()
    expect_no_warning(
      rxSolve(.ms, c(ke = 0.1), .ev(), iCov = data.frame(id = 1L, trt = "drug"), cores = 1L)
    )
    .warns()
  })

  test_that("dates are translated again when the time zone changes", {
    # 01:00 to 05:00 spans the start of daylight saving time in New York
    .evd <- data.frame(
      id = 1L,
      DATE = "3-10-2024",
      TIME = c("00:00", "01:00", "05:00"),
      amt = c(100, NA, NA),
      evid = c(1L, 0L, 0L)
    )
    .time <- function() {
      as.data.frame(rxSolve(.m, .p, .evd, cores = 1L))$time
    }
    .clear()
    expect_equal(withr::with_timezone("UTC", .time()), c(1, 5))
    expect_equal(withr::with_timezone("America/New_York", .time()), c(1, 4))
  })

  test_that("a covariate changed from 0 to -0 is not a hit", {
    .evz <- .ev()
    .evz$wt <- 0
    .mz <- rxode2({
      d / dt(cent) <- -ke * wt * cent
    })
    .wt <- function() {
      .t <- .rxEtTransCached(.evz, .mz, allTimeVar = TRUE)
      1 / .t$wt[1]
    }
    .clear()
    expect_identical(.wt(), Inf)
    .evz$wt <- -0
    expect_identical(.wt(), -Inf)
  })

  options(.oldOpt)
})
