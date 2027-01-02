test_that(".rxEvCol() reads an event column whatever its case", {
  .df <- data.frame(ID = 1, RATE = 2, dur = 3, Ss = 4)
  expect_identical(.rxEvCol(.df, "rate"), 2)
  expect_identical(.rxEvCol(.df, "dur"), 3)
  expect_identical(.rxEvCol(.df, "ss"), 4)
  expect_null(.rxEvCol(.df, "ii"))
  expect_null(.rxEvCol(NULL, "rate"))
  # a missing column can default to one value per row
  expect_identical(.rxEvCol(data.frame(ID = 1:3), "rate", 0), c(0, 0, 0))
  expect_identical(.rxEvCol(.df, "rate", 0), 2)
})

# A one-compartment model with and without an occasion eta, and one subject
# dosed in two occasions
.emptyEvNoIov <- function() {
  ini({
    lcl <- log(1)
    lvc <- log(10)
    etalcl ~ 0.1
    addSd <- 0.1
  })
  model({
    cl <- exp(lcl + etalcl)
    vc <- exp(lvc)
    d/dt(central) <- -cl / vc * central
    Cc <- central / vc
    Cc ~ add(addSd)
  })
}

.emptyEvIov <- function() {
  ini({
    lcl <- log(1)
    lvc <- log(10)
    etalcl ~ 0.1
    etaiov_cl ~ 0.05 | OCC
    addSd <- 0.1
  })
  model({
    cl <- exp(lcl + etalcl + etaiov_cl)
    vc <- exp(lvc)
    d/dt(central) <- -cl / vc * central
    Cc <- central / vc
    Cc ~ add(addSd)
  })
}

.emptyEvData <- function() {
  data.frame(
    id = 1L,
    time = c(0, 1, 24, 25),
    amt = c(100, 0, 100, 0),
    evid = c(1L, 0L, 1L, 0L),
    cmt = "central",
    OCC = c(1L, 1L, 2L, 2L)
  )
}

# rxSolve() of `ev`, given as `params` and as `events`, stops with the no-rows
# error and no warning, with and without an occasion eta
.expectNoRowsError <- function(ev, label) {
  .models <- list(noIov = .emptyEvNoIov, iov = .emptyEvIov)
  for (.nm in names(.models)) {
    .lab <- paste(label, .nm)
    .e <- expect_no_warning(expect_error(rxSolve(.models[[.nm]], ev)))
    expect_identical(conditionMessage(.e), "no rows in event table or input data", label = .lab)
    .e <- expect_no_warning(expect_error(rxSolve(.models[[.nm]], events = ev)))
    expect_identical(conditionMessage(.e), "no rows in event table or input data", label = .lab)
  }
}

rxTest({
  test_that("an event table with no rows stops with the no-rows error and no warning", {
    # with an occasion eta the empty table must not reach the nesting
    # expansion, and the memory estimate must not see it either
    .ev <- .emptyEvData()
    expect_identical(nrow(rxSolve(.emptyEvIov, .ev, returnType = "data.frame")), 2L)
    .ev <- .ev[0, ]
    .expectNoRowsError(.ev, "data.frame")
    .expectNoRowsError(data.table::as.data.table(.ev), "data.table")
    .e <- expect_no_warning(expect_error(rxSolve(.emptyEvNoIov, et())))
    expect_identical(conditionMessage(.e), "no rows in event table or input data")
    # a compiled model given the nested omega, with the table as `params`
    .ui <- .emptyEvIov()
    .e <- expect_no_warning(expect_error(rxSolve(.ui$simulationModel, .ev, .ui$theta, omega = .ui$omega)))
    expect_identical(conditionMessage(.e), "no rows in event table or input data")
  })

  test_that("a tibble with no rows stops with the no-rows error", {
    skip_if_not_installed("tibble")
    .expectNoRowsError(tibble::as_tibble(.emptyEvData())[0, ], "tibble")
  })

  test_that("event tables with rows pass the no-rows check", {
    # an et() with more than 1000 records, as `params` and as `events`
    .big <- et(et(amt = 100, cmt = "central"), seq(0.5, 600, by = 0.5))
    expect_identical(nrow(rxSolve(.emptyEvNoIov, .big, returnType = "data.frame")), 1200L)
    expect_identical(nrow(rxSolve(.emptyEvNoIov, events = .big, returnType = "data.frame")), 1200L)
    # one observation row, as a data.frame, a data.table and a tibble
    .ev1 <- .emptyEvData()[2, ]
    expect_identical(nrow(rxSolve(.emptyEvNoIov, .ev1, returnType = "data.frame")), 1L)
    expect_identical(nrow(rxSolve(.emptyEvNoIov, data.table::as.data.table(.ev1), returnType = "data.frame")), 1L)
    skip_if_not_installed("tibble")
    expect_identical(nrow(rxSolve(.emptyEvNoIov, tibble::as_tibble(.ev1), returnType = "data.frame")), 1L)
  })

  test_that("a chunked solve (file=) of an empty table returns an empty result", {
    # the chunked solve returns before the no-rows check
    .dir <- withr::local_tempdir()
    .ev <- .emptyEvData()[0, ]
    .models <- list(noIov = .emptyEvNoIov, iov = .emptyEvIov)
    for (.nm in names(.models)) {
      .out <- suppressWarnings(rxSolve(.models[[.nm]], .ev, file = file.path(.dir, .nm)))
      expect_s3_class(.out, "rxSolveOom")
      expect_identical(nrow(.out), 0L, label = .nm)
    }
  })
})
