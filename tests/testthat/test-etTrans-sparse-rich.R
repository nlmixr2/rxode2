rxTest({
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

  test_that("endpoints are named for numeric and absent cmt", {
    m <- rxode2parse(
      "
      d/dt(depot) = -ka * depot
      d/dt(center) = ka * depot - k * center
    "
    )
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2),
      amt = c(100, NA, NA),
      evid = c(1, 0, 0),
      cmt = c(1, 2, 2)
    )
    expect_equal(rxSparseRich(etTrans(d, m))$endpoint$endpoint, "center")
    d$cmt <- NULL
    expect_equal(rxSparseRich(etTrans(d, m))$endpoint$endpoint, "depot")
  })

  test_that("an out-of-range cmt number costs one endpoint slot", {
    d <- data.frame(
      id = 1,
      time = c(0, 1),
      amt = c(100, NA),
      evid = c(1, 0),
      cmt = c(1L, 100000000L)
    )
    .e <- rxSparseRich(etTrans(d, .srMod()))$endpoint
    expect_equal(.e$cmt, 100000000L)
    expect_true(is.na(.e$endpoint))
  })

  test_that("no observations give a zero-row character-typed endpoint table", {
    tr <- etTrans(
      data.frame(id = 1, time = 0, amt = 100, evid = 1),
      .srMod(),
      keepDosingOnly = TRUE
    )
    .s <- rxSparseRich(tr)
    expect_equal(.s$mean, 0)
    expect_equal(nrow(.s$endpoint), 0L)
    expect_type(.s$endpoint$type, "character")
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
})
