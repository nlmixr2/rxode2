rxTest({
  # The output's row count is worked out by walking every record of every
  # subject, one subject at a time.  The walk runs on several threads, so the
  # count has to come out the same whatever the thread count, including for the
  # tables whose subjects do not all produce the same number of rows.

  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cent) <- ka * depot - (cl / v) * cent
    cp <- cent / v
  })
  .p <- c(ka = 1, cl = 4, v = 70)

  .acrossCores <- function(.data, ...) {
    .ref <- NULL
    for (.cc in c(1L, 2L, 4L)) {
      .s <- as.data.frame(rxSolve(.m, .p, .data, cores = .cc, ...))
      if (is.null(.ref)) {
        .ref <- .s
      } else {
        expect_identical(nrow(.s), nrow(.ref))
        expect_equal(.s, .ref)
      }
    }
    invisible(.ref)
  }

  test_that("a ragged table gives the same rows on any number of threads", {
    # the subjects deliberately differ in how many records they carry; more than
    # 64 of them, or the walk stays on one thread
    .d <- do.call(
      rbind,
      lapply(1:140, function(.i) {
        .n <- 3L + (.i %% 7L)
        data.frame(
          id = .i,
          time = c(0, seq_len(.n)),
          amt = c(100, rep(NA_real_, .n)),
          evid = c(1L, rep(0L, .n))
        )
      })
    )
    .r <- .acrossCores(.d)
    expect_identical(nrow(.r), sum(3L + (1:140 %% 7L)))
  })

  test_that("doses, resets and observations only count once each", {
    .d <- do.call(
      rbind,
      lapply(1:70, function(.i) {
        data.frame(
          id = .i,
          time = c(0, 1, 2, 6, 6, 7, 8),
          amt = c(100, NA, NA, NA, 100, NA, NA),
          evid = c(1L, 0L, 0L, 3L, 1L, 0L, 0L)
        )
      })
    )
    # four observations a subject: the reset and the two doses are not rows here
    .obs <- .acrossCores(.d)
    expect_identical(nrow(.obs), 70L * 4L)
    # with the doses kept, every record is a row, the reset included
    .all <- .acrossCores(.d, addDosing = TRUE)
    expect_identical(nrow(.all), 70L * 7L)
  })

  test_that("the count is the same above and below the thread threshold", {
    # the walk only runs on several threads past a number of subjects, so the
    # two sides of that have to agree with each other
    for (.n in c(8L, 64L, 65L, 200L)) {
      .d <- do.call(
        rbind,
        lapply(seq_len(.n), function(.i) {
          data.frame(
            id = .i,
            time = c(0, 1, 2, 4),
            amt = c(100, NA, NA, NA),
            evid = c(1L, 0L, 0L, 0L)
          )
        })
      )
      .r <- .acrossCores(.d)
      expect_identical(nrow(.r), .n * 3L)
    }
  })

  test_that("several studies count the same on any number of threads", {
    .mEta <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(cent) <- ka * depot - (cl / (v * exp(eta.v))) * cent
      cp <- cent / (v * exp(eta.v))
    })
    .ev <- et(amt = 100) |> et(seq(0, 24, by = 2))
    .ref <- NULL
    for (.cc in c(1L, 2L, 4L)) {
      .s <- as.data.frame(rxSolve(
        .mEta,
        .p,
        .ev,
        omega = lotri::lotri(eta.v ~ 0.01),
        nSub = 30,
        nStud = 4,
        seed = 11,
        cores = .cc
      ))
      if (is.null(.ref)) .ref <- .s else expect_equal(.s, .ref)
    }
    expect_identical(nrow(.ref), 30L * 4L * 13L)
  })

  test_that("an event pushed while solving is counted on any number of threads", {
    # evid_() adds a record during the solve, which the estimates made before
    # the walk know nothing about; the walk is what counts it
    .mp <- rxode2({
      d / dt(cent) <- -(cl / v) * cent
      cp <- cent / v
      if (t > 0.95 && t < 1.05) {
        evid_(t + 0.3, 1, 50, 1, 0, 0, 0, 0)
      }
    })
    .d <- do.call(
      rbind,
      lapply(1:80, function(.i) {
        data.frame(
          id = .i,
          time = c(0, 1, 1.25, 2, 4),
          amt = c(100, NA, NA, NA, NA),
          evid = c(1L, 0L, 0L, 0L, 0L)
        )
      })
    )
    .ref <- NULL
    for (.cc in c(1L, 2L, 4L)) {
      .s <- as.data.frame(rxSolve(
        .mp,
        c(cl = 4, v = 70),
        .d,
        cores = .cc,
        addDosing = TRUE,
        method = "dop853"
      ))
      if (is.null(.ref)) .ref <- .s else expect_equal(.s, .ref)
    }
    expect_false(anyNA(.ref$cp))
    # the pushed dose is a row of its own, over the five records of the table
    expect_identical(nrow(.ref), 80L * 6L)
  })
})
