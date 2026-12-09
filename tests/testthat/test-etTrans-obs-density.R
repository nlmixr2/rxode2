rxTest({
  test_that("etTrans stores the mean and sd of observations per subject", {
    .n <- c(2, 7, 3, 12, 1)
    tr <- etTrans(.srData(.n), .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, mean(.n))
    expect_equal(.lst$nobsSd, sd(.n))
  })

  test_that("evid=2 records are not counted as observations", {
    d <- .srData(c(3, 3))
    d <- rbind(d, data.frame(id = 1, time = 0.5, amt = NA, evid = 2))
    d <- d[order(d$id, d$time), ]
    tr <- etTrans(d, .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, 3)
    expect_equal(.lst$nobsSd, 0)
  })

  test_that("mdv=1 records are not counted as observations", {
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 3),
      amt = c(100, 0, 0, 0),
      dv = c(NA, 1, NA, 2),
      mdv = c(1, 0, 1, 0)
    )
    .s <- rxSparseRich(etTrans(d, .srMod()))
    expect_equal(.s$mean, 2)
  })

  test_that("a single subject has sd 0", {
    tr <- etTrans(.srData(5), .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, 5)
    expect_equal(.lst$nobsSd, 0)
  })

  test_that("a homogeneous group counts once per real subject", {
    ev <- et(time = 0, amt = 100, cmt = 1) |>
      et(1:4) |>
      et(id = 1:3)
    prep <- .etPrepareSolveEvents(ev, rxControl())
    tr <- etTrans(prep, .srMod())
    .s <- rxSparseRich(tr)
    expect_equal(.s$nid, 3L)
    expect_equal(.s$mean, 4)
    expect_equal(.s$sd, 0)

    # two groups of different size and density: weights must match the
    # equivalent expanded data
    d <- .srData(c(2, 6))
    attr(d, "rxHomGroups") <- list(1:3, 4L)
    attr(d, "rxHomIdLevels") <- c("1", "2", "3", "4")
    tr2 <- etTrans(d, .srMod())
    .s2 <- rxSparseRich(tr2)
    .full <- c(2, 2, 2, 6)
    expect_equal(.s2$nid, 4L)
    expect_equal(.s2$mean, mean(.full))
    expect_equal(.s2$sd, sd(.full))
    expect_equal(.s2$endpoint$nid, 4L)
    expect_equal(.s2$endpoint$mean, mean(.full))
    expect_equal(.s2$endpoint$sd, sd(.full))
  })

  test_that("a dropped dosing-only homogeneous group is not counted", {
    d <- data.frame(
      id = c(1, 2, 2, 2),
      time = c(0, 0, 1, 2),
      amt = c(100, 100, NA, NA),
      evid = c(1, 1, 0, 0)
    )
    attr(d, "rxHomGroups") <- list(1:3, 4:5)
    attr(d, "rxHomIdLevels") <- as.character(1:5)
    .s <- suppressWarnings(rxSparseRich(etTrans(d, .srMod())))
    expect_equal(.s$nid, 2L)
    expect_equal(.s$mean, 2)
    expect_equal(.s$endpoint$nid, 2L)
  })
})
