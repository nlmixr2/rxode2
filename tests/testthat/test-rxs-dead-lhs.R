test_that(".rxDropDeadLhs() drops assignments overwritten before a read (#2126)", {
  expect_null(.rxDropDeadLhs(NULL))
  expect_equal(.rxDropDeadLhs("a=b"), "a=b")
  expect_equal(.rxDropDeadLhs(c("a=b", "a=c")), "a=c")
  expect_equal(.rxDropDeadLhs(c("a=b", "c=d", "a=e")), c("c=d", "a=e"))
  # read between the assignments
  expect_equal(.rxDropDeadLhs(c("a=b", "c=a", "a=e")), c("a=b", "c=a", "a=e"))
  # read by its own redefinition
  expect_equal(.rxDropDeadLhs(c("a=b", "a=a*2")), c("a=b", "a=a*2"))
  # a read of a longer name is not a read
  expect_equal(.rxDropDeadLhs(c("a=b", "c=ab+a.1", "a=e")), c("c=ab+a.1", "a=e"))
  # three assignments, the middle one read by a later line
  expect_equal(
    .rxDropDeadLhs(c("a=1+b", "a=2+b", "c=a", "a=3+b")),
    c("a=2+b", "c=a", "a=3+b")
  )
  # linCmt() reads the PK parameters without naming them
  expect_equal(
    .rxDropDeadLhs(c("cl=exp(tcl)", "cp=linCmt()", "cl=2*exp(tcl)")),
    c("cl=exp(tcl)", "cp=linCmt()", "cl=2*exp(tcl)")
  )
})

rxTest({
  test_that("rxS() keeps only the live assignment of an if/else lhs (#2126)", {
    .s <- .rxLoadPrune(
      paste(
        "cl <- exp(tcl)",
        "v <- exp(tv)",
        "k <- exp(tk)",
        "if (WT > 70) {",
        "  kel <- k",
        "} else {",
        "  kel <- cl/v",
        "}",
        "b <- kel*3",
        "d/dt(central) <- -kel*central",
        sep = "\n"
      )
    )
    .kel <- grep("^kel=", .s$..lhs, value = TRUE)
    expect_length(.kel, 1L)
    expect_true(grepl("tcl", .kel))
    expect_false(any(duplicated(sub("=.*$", "", .s$..lhs))))
  })

  test_that("rxS() keeps the assignment a lagged snapshot reads (#2126)", {
    .s <- rxS(
      paste(
        "x <- a",
        "y <- x + 1",
        "x <- b",
        "z <- lag(x)",
        sep = "\n"
      )
    )
    expect_equal(sum(grepl("^x=", .s$..lhs)), 2L)
  })

  test_that("rxS() keeps a PK parameter that linCmt() reads (#2126)", {
    .s <- rxS("cl <- exp(tcl)\nv <- exp(tv)\ncp <- linCmt()\ncl <- cl*2\n")
    expect_equal(sum(grepl("^cl=", .s$..lhs)), 2L)
  })
})
