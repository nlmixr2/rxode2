test_that(".rxEvCol() reads an event column whatever its case", {
  .df <- data.frame(ID = 1, RATE = 2, dur = 3, Ss = 4)
  expect_identical(.rxEvCol(.df, "rate"), 2)
  expect_identical(.rxEvCol(.df, "dur"), 3)
  expect_identical(.rxEvCol(.df, "ss"), 4)
  expect_null(.rxEvCol(.df, "ii"))
  expect_null(.rxEvCol(NULL, "rate"))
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

rxTest({
  test_that("an event table with no rows stops with the no-rows error and no warning", {
    # with an occasion eta the empty table must not reach the nesting
    # expansion, and the memory estimate must not see it either
    .ev <- .emptyEvData()
    expect_identical(nrow(rxSolve(.emptyEvIov, .ev, returnType = "data.frame")), 2L)
    .ev <- .ev[0, ]
    .models <- list(noIov = .emptyEvNoIov, iov = .emptyEvIov)
    for (.nm in names(.models)) {
      .e <- expect_no_warning(expect_error(rxSolve(.models[[.nm]], .ev)))
      expect_identical(conditionMessage(.e), "no rows in event table or input data", label = .nm)
      .e <- expect_no_warning(expect_error(rxSolve(.models[[.nm]], events = .ev)))
      expect_identical(conditionMessage(.e), "no rows in event table or input data", label = .nm)
    }
    .e <- expect_no_warning(expect_error(rxSolve(.emptyEvNoIov, et())))
    expect_identical(conditionMessage(.e), "no rows in event table or input data")
    # a compiled model given the nested omega, with the table as `params`
    .ui <- .emptyEvIov()
    .e <- expect_no_warning(expect_error(rxSolve(.ui$simulationModel, .ev, .ui$theta, omega = .ui$omega)))
    expect_identical(conditionMessage(.e), "no rows in event table or input data")
  })
})
