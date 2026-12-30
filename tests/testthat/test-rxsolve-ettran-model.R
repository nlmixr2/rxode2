rxTest({
  # rxSolve() hands every data frame to etTrans(), which returns a table
  # already translated for the solved model as it is and translates any other
  # table for that model, including one translated for another model.  A
  # translation records where each covariate sits among its model's
  # parameters: .modA reads WT as its 13th parameter and .modB as its 1st, so
  # .modA's table solved in .modB's layout would write WT past the end of
  # .modB's parameters.  WT changes within each subject, so it stays a column
  # of the translated table that a second translation reads (a covariate that
  # is constant within subject is kept in the translation's own list instead).
  .modA <- rxode2({
    ka <- p1 + p2 + p3 + p4 + p5 + p6
    v <- p7 + p8 + p9 + p10 + p11 + p12
    cl <- (WT / 70)^0.75
    d / dt(depot) <- -ka * depot
    d / dt(central) <- ka * depot - cl / v * central
    cp <- central / v
  })
  .modB <- rxode2({
    cl <- 2 * (WT / 70) * exp(eta.cl)
    v <- 10
    ka <- 1
    d / dt(depot) <- -ka * depot
    d / dt(central) <- ka * depot - cl / v * central
    cp <- central / v * (1 + prop.err)
  })
  .times <- c(0, 0.5, 1, 2, 4, 8, 12, 24)
  .d <- data.frame(
    id = rep(1:3, each = 8),
    time = rep(.times, 3),
    amt = rep(c(100, rep(0, 7)), 3),
    evid = rep(c(1L, rep(0L, 7)), 3),
    cmt = 1L,
    WT = rep(c(50, 70, 90), each = 8) + rep(c(0, 0, 0, 0, 5, 5, 5, 5), 3)
  )
  .pB <- c(eta.cl = 0, prop.err = 0)

  # etTrans() wrapped to record, for each call rxSolve() makes through
  # rxode2's etTrans() binding, whether it handed its input back as it is
  .etTransCalls <- new.env(parent = emptyenv())
  .etTransCalls$asIs <- logical(0)
  .etTransOrig <- etTrans
  .etTransRecorded <- function(inData, obj, ...) {
    .ret <- .etTransOrig(inData, obj, ...)
    .etTransCalls$asIs <- c(.etTransCalls$asIs, identical(.ret, inData))
    .ret
  }

  # Seeded simulations of .modB from `events`: etas only, and two studies with
  # residual errors, whose setup translates the events itself
  .etaSim <- function(events) {
    as.data.frame(rxWithSeed(42, {
      rxSolve(.modB, c(prop.err = 0), events, omega = lotri(eta.cl ~ 0.1), nSub = 3)
    }))
  }
  .studySim <- function(events) {
    as.data.frame(rxWithSeed(42, {
      rxSolve(
        .modB,
        c(),
        events,
        omega = lotri(eta.cl ~ 0.1),
        sigma = lotri(prop.err ~ 0.01),
        nStud = 2,
        nSub = 3
      )
    }))
  }

  # rxEtTranForModel(): whether etTrans() hands a table back as it is
  .forModel <- function(tbl, mod) .Call("_rxTestEtTranForModel", tbl, mod, PACKAGE = "rxode2")

  test_that("a table counts as translated for a model only when etTrans() keeps it", {
    expect_false(.forModel(.d, .modB))
    expect_true(.forModel(etTrans(.d, .modB), .modB))
    expect_false(.forModel(etTrans(.d, .modA), .modB))
    # etTrans() collapses a table translated with allTimeVar = TRUE
    expect_false(.forModel(etTrans(.d, .modB, allTimeVar = TRUE), .modB))
    # the class without the translation's list it carries
    .bare <- etTrans(.d, .modB)
    class(.bare) <- c("rxEtTran", "data.frame")
    expect_null(attr(class(.bare), ".rxode2.lst"))
    expect_false(.forModel(.bare, .modB))
    # etTrans() translates it again instead of reading the missing list
    expect_s3_class(etTrans(.bare, .modB), "rxEtTran")
    # rxIs() checks it by its column names, and rxSolve() translates it again
    expect_true(rxIs(.bare, "event.data.frame"))
    expect_equal(
      as.data.frame(rxSolve(.modB, .pB, .bare)),
      as.data.frame(rxSolve(.modB, .pB, etTrans(.bare, .modB)))
    )
    # a translation list with empty entries, and a model that is not one
    .empty <- etTrans(.d, .modB)
    .cls <- class(.empty)
    .lst <- attr(.cls, ".rxode2.lst")
    .lst[] <- list(NULL)
    attr(.cls, ".rxode2.lst") <- .lst
    class(.empty) <- .cls
    expect_false(.forModel(.empty, .modB))
    expect_error(.forModel(etTrans(.d, .modB), 1))
  })

  test_that("the models read WT at different parameter positions", {
    expect_equal(match("WT", rxModelVars(.modA)$params), 13L)
    expect_equal(match("WT", rxModelVars(.modB)$params), 1L)
  })

  test_that("a table translated for another model is translated for the solved one", {
    .tA <- etTrans(.d, .modA)
    .tA0 <- unserialize(serialize(.tA, NULL))
    .ref <- rxSolve(.modB, .pB, etTrans(.tA, .modB))
    .etTransCalls$asIs <- logical(0)
    local_mocked_bindings(etTrans = .etTransRecorded, .package = "rxode2")
    .s <- rxSolve(.modB, .pB, .tA)
    expect_identical(.etTransCalls$asIs, FALSE)
    expect_equal(as.data.frame(.s), as.data.frame(.ref))
    expect_identical(.tA, .tA0)
  })

  test_that("a table translated for the solved model is used as it is", {
    # counts translator calls, so the translation cache must not answer any
    .oldCache <- options(rxode2.etTransCache = FALSE)
    on.exit(options(.oldCache), add = TRUE)
    .tB <- etTrans(.d, .modB)
    .tB0 <- unserialize(serialize(.tB, NULL))
    .raw <- rxSolve(.modB, .pB, .d)
    .etTransCalls$asIs <- logical(0)
    local_mocked_bindings(etTrans = .etTransRecorded, .package = "rxode2")
    .s <- rxSolve(.modB, .pB, .tB)
    expect_identical(.etTransCalls$asIs, TRUE)
    expect_equal(as.data.frame(.s), as.data.frame(.raw))
    expect_identical(.tB, .tB0)
    # a raw data frame is translated
    rxSolve(.modB, .pB, .d)
    expect_identical(.etTransCalls$asIs, c(TRUE, FALSE))
  })

  test_that("a seeded simulation draws the same numbers from a raw or translated table", {
    .tB <- etTrans(.d, .modB)
    expect_equal(.etaSim(.tB), .etaSim(.d))
    expect_equal(.studySim(.tB), .studySim(.d))
  })

  test_that("simulating studies from another model's table matches its translation", {
    .tA <- etTrans(.d, .modA)
    .tA0 <- unserialize(serialize(.tA, NULL))
    expect_equal(.studySim(.tA), .studySim(etTrans(.tA, .modB)))
    expect_identical(.tA, .tA0)
  })
})
