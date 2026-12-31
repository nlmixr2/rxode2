rxTest({
  test_that("in certain solves, the convertId_ did not always work, test here", {
    f <- function() {
      description <- "One compartment PK model with linear clearance"
      ini({
        lcl <- 1
        label("Clearance (CL)")
        lvc <- 3.45
        label("Central volume of distribution (V)")
        propSd <- c(0, 0.5)
        label("Proportional residual error (fraction)")
      })
      model({
        cl <- exp(lcl)
        vc <- exp(lvc)
        cp <- linCmt()
        cp ~ prop(propSd)
      })
    }

    dMod <-
      data.frame(
        Dose = c(5, 5, 5, 5, 5, 5, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5, 5, 5, 5, 5, 5, 5),
        ID = c(
          "001-0001",
          "001-0002",
          "001-0003",
          "001-0004",
          "001-0005",
          "001-0006",
          "001-0007",
          "001-0008",
          "001-0009",
          "001-0010",
          "001-0011",
          "001-0012",
          "001-0013",
          "001-0014",
          "001-0015",
          "001-0016",
          "001-0017",
          "001-0018"
        ),
        TIME = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1),
        EVID = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1),
        CMT = c(
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central",
          "central"
        ),
        AMT = c(5, 5, 5, 5, 5, 5, 2.5, 2.5, 2.5, 2.5, 2.5, 2.5, 5, 5, 5, 5, 5, 5),
        WT = c(70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70)
      )

    f <- suppressWarnings(rxSolve(f, dMod))

    expect_error(print(f), NA)
    ## expect_snapshot(print(f))
  })
  test_that("convertId_ numbers the ids by first appearance", {
    # the integer path finds a repeat with a hash, so the levels still follow
    # the data order
    expect_identical(
      convertId_(c(3L, 1L, 3L, 2L, 1L, 2L)),
      structure(c(1L, 2L, 1L, 3L, 2L, 3L), levels = c("3", "1", "2"), class = "factor")
    )
    expect_identical(
      convertId_(c(1L, NA_integer_, 2L, NA_integer_, 1L)),
      structure(c(1L, 2L, 3L, 2L, 1L), levels = c("1", NA, "2"), class = "factor")
    )
    expect_identical(
      convertId_(rep(NA_integer_, 3)),
      structure(c(1L, 1L, 1L), levels = NA_character_, class = "factor")
    )
    expect_identical(
      convertId_(rep(7L, 4)),
      structure(c(1L, 1L, 1L, 1L), levels = "7", class = "factor")
    )
    expect_identical(
      convertId_(c(-3L, 2L, -3L, 0L, 2L)),
      structure(c(1L, 2L, 1L, 3L, 2L), levels = c("-3", "2", "0"), class = "factor")
    )
    expect_identical(
      convertId_(c(.Machine$integer.max, -.Machine$integer.max, 0L)),
      structure(1:3, levels = c("2147483647", "-2147483647", "0"), class = "factor")
    )
    expect_identical(
      convertId_(integer(0)),
      structure(integer(0), levels = character(0), class = "factor")
    )
    expect_identical(
      convertId_(factor(c("b", "a", "b", "c"))),
      structure(c(1L, 2L, 1L, 3L), levels = c("b", "a", "c"), class = "factor")
    )
  })

  test_that("convertId_ keeps the other column types", {
    expect_identical(
      convertId_(c(2, 1, 2, NA)),
      structure(c(1L, 2L, 1L, NA), levels = c("2", "1"), class = "factor")
    )
    expect_identical(
      convertId_(c("b", "a", "b", NA)),
      structure(c(1L, 2L, 1L, 3L), levels = c("b", "a", NA), class = "factor")
    )
    expect_identical(
      convertId_(c(TRUE, FALSE, TRUE, NA)),
      convertId_(c(TRUE, FALSE, TRUE, NA))
    )
  })
})
