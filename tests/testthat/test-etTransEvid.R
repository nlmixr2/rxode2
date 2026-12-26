rxTest({
  .m <- rxode2::rxode2({
    d / dt(depot) <- -0.5 * depot
    d / dt(center) <- 0.5 * depot - 0.1 * center
    cp <- center
  })
  # a leading dose, the record under test, a closing observation
  .rec <- function(r) {
    .d <- data.frame(
      ID = 1,
      TIME = c(0, r$time, 2),
      DV = c(NA, r$dv, 3),
      CMT = c(1, r$cmt, 2)
    )
    .d$AMT <- c(100, r$amt, 0)
    if (!(r$evid %in% -1)) {
      .d$EVID <- c(1, r$evid, 0)
    }
    if (!(r$mdv %in% -1)) {
      .d$MDV <- c(1, r$mdv, 0)
    }
    .d$RATE <- c(0, r$rate, 0)
    .d
  }
  # what etTrans() made of it: "obs", "dose" or "other"; NULL when it stops
  .etRead <- function(d) {
    .e <- tryCatch(suppressWarnings(rxode2::etTrans(d, .m)), error = function(e) NULL)
    if (is.null(.e)) {
      return(NULL)
    }
    # a rate with a missing AMT gets a stop at a missing time
    .w <- which(.e$TIME == 1)
    .ev <- .e$EVID[.w]
    if (any(.ev == 0)) {
      "obs"
    } else if (any(.ev > 100 & .ev %% 100 == 1 & .e$AMT[.w] != 0, na.rm = TRUE)) {
      "dose"
    } else {
      "other"
    }
  }

  test_that("etTransEvid() reads every record as etTrans() does", {
    .g <- expand.grid(
      evid = c(-1, 0, 1, 2, 3, NA),
      dv = c(4, NA, NaN),
      mdv = c(-1, 0, 1, 2, NA),
      amt = c(0, NA, NaN, 50, -50),
      rate = c(0, 10, -2),
      time = c(1, NA),
      cmt = c(2, -2)
    )
    .n <- c(obs = 0L, dose = 0L, other = 0L)
    .bad <- character(0)
    for (.i in seq_len(nrow(.g))) {
      .d <- .rec(.g[.i, ])
      .want <- .etRead(.d)
      if (is.null(.want)) {
        next
      }
      .got <- etTransEvid(.d)[2]
      .same <- identical(.got %in% 0L, .want == "obs") &&
        (.want != "dose" || .got %in% 1L)
      if (!.same) {
        .bad <- c(.bad, paste(names(.g), .g[.i, ], .want, .got, collapse = " "))
      }
      .n[.want] <- .n[.want] + 1L
    }
    expect_identical(.bad, character(0))
    expect_true(all(.n > 50L))
  })

  test_that("etTransEvid() gives each kind of record its EVID", {
    .d <- data.frame(
      time = c(0, 1, 2, NA, 4, 5, 6),
      evid = c(1, 0, 0, 0, 3, 101, 0),
      amt = c(100, 0, 50, 0, 0, 10, 0),
      dv = c(NA, 1, NA, 1, NA, NA, NA)
    )
    expect_identical(etTransEvid(.d), c(1L, 0L, 1L, NA, 3L, 101L, 2L))
    # without EVID: MDV stands in for it, else the amount or rate decides
    expect_identical(etTransEvid(list(AMT = c(0, NA, 5, 0), RATE = c(0, 0, 0, 5))), c(0L, 0L, 1L, 1L))
    expect_identical(etTransEvid(list(MDV = c(1, 1, 0, NA, NA), AMT = c(5, 0, 0, 0, 5))), c(1L, 2L, 0L, 2L, 1L))
    # a compartment turned off by number or name
    expect_identical(etTransEvid(list(EVID = c(0, 0), CMT = c(-2, 2))), c(2L, 0L))
    expect_identical(etTransEvid(list(EVID = c(0, 0), CMT = c("-center", "center"))), c(2L, 0L))
    # the names etTrans() takes for 'amt' and 'cmt', and a clock time
    expect_identical(etTransEvid(list(DOSE = c(100, 0), DV = c(NA, 1))), c(1L, 0L))
    expect_identical(etTransEvid(list(EVID = 0, STATE = "-center")), 2L)
    expect_identical(etTransEvid(list(EVID = c(0, 0), TIME = c("08:30", NA))), c(0L, NA))
    # an exact 'cmt' comes before other cases
    expect_identical(etTransEvid(list(CMT = 2, cmt = -2, EVID = 0)), 2L)
    expect_identical(etTransEvid(list(cmt = 2, CMT = -2, EVID = 0)), 0L)
    # deSolve events
    .ds <- data.frame(var = "center", time = 1:3, value = c(0, 2, 0), method = c("rep", "mult", "add"))
    expect_identical(etTransEvid(.ds), c(5L, 6L, 1L))
    .ds$method <- factor(.ds$method)
    expect_identical(etTransEvid(.ds), c(5L, 6L, 1L))
    .ds$method <- c(1, 3, 2)
    expect_identical(etTransEvid(.ds), c(5L, 6L, 1L))
    # an event table, also one too long to keep its columns in the data frame
    .et <- rxode2::et(rxode2::et(amt = 100), seq(0, 2000))
    expect_identical(table(etTransEvid(.et)), table(rep(0:1, c(2001, 1))))
    expect_identical(etTransEvid(.d[0, ]), integer(0))
    expect_identical(etTransEvid(list()), integer(0))
  })

  test_that("etTransEvid() rejects the column types etTrans() rejects, with its message", {
    expect_error(etTransEvid(list(EVID = "0")), "event id ('evid') needs to be an integer", fixed = TRUE)
    expect_error(etTransEvid(list(EVID = 0, MDV = "0")), "('mdv') needs to be an integer", fixed = TRUE)
    expect_error(etTransEvid(list(EVID = 0, AMT = "0")), "amount ('amt') needs to be a number", fixed = TRUE)
  })

  test_that("etTransEvid() stops for columns of different lengths", {
    expect_error(etTransEvid(list(TIME = 1:3, EVID = 0)), "'evid' column does not have the same length")
    expect_error(etTransEvid(list(EVID = 0, TIME = 1:3)), "'time' column does not have the same length")
    expect_error(etTransEvid(list(x = NULL, EVID = c(1, 0))), "'evid' column does not have the same length")
  })

  test_that("a missing 'method' is an error, not a read outside the column", {
    .d <- data.frame(var = "center", time = 1:2, value = c(10, 0))
    for (.method in list(factor(c("add", NA)), c("add", NA))) {
      .d$method <- .method
      expect_error(etTransEvid(.d), "unknown method: 'NA'")
      expect_error(rxode2::etTrans(.d, .m), "unknown method: 'NA'")
    }
    .d$method <- NA
    expect_error(etTransEvid(.d), "'method' needs to be")
    expect_error(rxode2::etTrans(.d, .m), "'method' needs to be")
  })

  test_that("etTransEvid() reads the same one of two columns that differ in case as etTrans()", {
    .d <- data.frame(TIME = 0:1, EVID = c(1, 0), evid = c(0, 1), AMT = c(100, 0), DV = c(NA, 1))
    expect_identical(etTransEvid(.d), c(1L, 0L))
    .e <- suppressWarnings(rxode2::etTrans(.d, .m))
    expect_identical(.e$EVID[.e$TIME == 0 & .e$EVID > 100], 101L)
    expect_identical(.e$EVID[.e$TIME == 1], 0L)
  })
})
