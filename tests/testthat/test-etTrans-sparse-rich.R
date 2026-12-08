rxTest({
  .srMod <- function() {
    rxode2parse(
      "
      ka = 1
      d/dt(depot) = -ka * depot
    "
    )
  }

  # one dose then n observations for each subject
  .srData <- function(nobs) {
    do.call(
      rbind,
      lapply(seq_along(nobs), function(i) {
        data.frame(
          id = i,
          time = c(0, seq_len(nobs[i])),
          amt = c(100, rep(NA, nobs[i])),
          evid = c(1, rep(0, nobs[i]))
        )
      })
    )
  }

  test_that("etTrans stores the mean and sd of observations per subject", {
    .n <- c(2, 7, 3, 12, 1)
    tr <- etTrans(.srData(.n), .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, mean(.n))
    expect_equal(.lst$nobsSd, sd(.n))
  })

  test_that("mdv=1 and evid=2 records are not counted as observations", {
    d <- .srData(c(3, 3))
    d <- rbind(d, data.frame(id = 1, time = 0.5, amt = NA, evid = 2))
    d <- d[order(d$id, d$time), ]
    tr <- etTrans(d, .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, 3)
    expect_equal(.lst$nobsSd, 0)
  })

  test_that("a single subject has sd 0", {
    tr <- etTrans(.srData(5), .srMod())
    .lst <- attr(class(tr), ".rxode2.lst")
    expect_equal(.lst$nobsMean, 5)
    expect_equal(.lst$nobsSd, 0)
  })

  test_that("rxSparseRich classifies sparse, mixed and rich designs", {
    .s <- rxSparseRich(etTrans(.srData(c(1, 2, 3, 2)), .srMod()))
    expect_equal(.s$type, "sparse")
    expect_equal(.s$nid, 4L)
    expect_equal(.s$mean, 2)

    .m <- rxSparseRich(etTrans(.srData(c(1, 2, 12, 12)), .srMod()))
    expect_equal(.m$type, "mixed")

    .r <- rxSparseRich(etTrans(.srData(c(10, 12, 11, 12)), .srMod()))
    expect_equal(.r$type, "rich")
    expect_equal(.r$sd, sd(c(10, 12, 11, 12)))

    expect_equal(rxSparseRich(etTrans(.srData(c(10, 12)), .srMod()), sparse = 20)$type, "sparse")
    expect_error(rxSparseRich(.srData(1)), "etTrans")
  })

  test_that("rxSparseRich reports each endpoint over the subjects observing it", {
    m <- rxode2parse(
      "
      d/dt(depot) = -ka * depot
      d/dt(center) = ka * depot - k * center
      cp = center / v
      eff = e0 + cp
    "
    )
    # every subject has pk samples; only subjects 1 and 3 have pd samples
    .pk <- c(3, 5, 4)
    .pd <- c(8, 0, 10)
    d <- do.call(
      rbind,
      lapply(1:3, function(i) {
        data.frame(
          id = i,
          time = c(0, seq_len(.pk[i]), seq_len(.pd[i]) + 0.5),
          amt = c(100, rep(NA, .pk[i] + .pd[i])),
          evid = c(1, rep(0, .pk[i] + .pd[i])),
          cmt = c("depot", rep("cp", .pk[i]), rep("eff", .pd[i]))
        )
      })
    )
    d <- d[order(d$id, d$time), ]
    .s <- rxSparseRich(etTrans(d, m))
    .all <- .pk + .pd
    expect_equal(.s$mean, mean(.all))
    expect_equal(.s$sd, sd(.all))
    .e <- .s$endpoint
    expect_equal(.e$endpoint, c("cp", "eff"))
    expect_equal(.e$cmt, c(3L, 4L))
    expect_equal(.e$nid, c(3L, 2L))
    expect_equal(.e$mean, c(mean(.pk), 9))
    expect_equal(.e$sd, c(sd(.pk), sd(c(8, 10))))
    expect_equal(.e$type, c("mixed", "rich"))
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
})
