rxTest({
  # returnType="pointer" solves without building the output columns: the handle
  # reports the size the solve settled and solves again for the values.
  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - (cl / v) * center
    cp <- center / v
  })
  .p <- data.frame(ka = 1, cl = 4, v = 70)
  .ev <- et(amt = 100, cmt = "depot") |>
    et(amt = 50, cmt = "center", rate = 10) |>
    et(seq(0, 48, length.out = 25))

  test_that("the handle reports the same size as the solve it stands for", {
    .h <- rxSolve(.m, .p, .ev, returnType = "pointer")
    .d <- rxSolve(.m, .p, .ev, returnType = "data.frame")
    expect_s3_class(.h, "rxSolvePointer")
    expect_equal(nrow(.h), nrow(.d))
    expect_equal(dim(.h)[1], nrow(.d))
    expect_equal(as.integer(dim(.h)[2]), ncol(.d))
  })

  test_that("asking for the values gives the solve the ordinary path gives", {
    .h <- rxSolve(.m, .p, .ev, returnType = "pointer")
    .d <- rxSolve(.m, .p, .ev, returnType = "data.frame")
    expect_equal(as.data.frame(.h), .d, ignore_attr = TRUE)
    expect_identical(names(.h), names(.d))
    expect_equal(.h$cp, .d$cp)
    expect_equal(nrow(head(.h, 3L)), 3L)
    expect_equal(nrow(utils::tail(.h, 2L)), 2L)
    expect_equal(dim(.h[1:4, ]), c(4L, ncol(.d)))
    expect_equal(.h[[1]], .d[[1]])
    expect_equal(as.matrix(.h), as.matrix(.d), ignore_attr = TRUE)
  })

  test_that("the values are solved for once and kept", {
    .h <- rxSolve(.m, .p, .ev, returnType = "pointer")
    expect_null(unclass(.h)$env$data)
    .first <- as.data.frame(.h)
    expect_false(is.null(unclass(.h)$env$data))
    expect_identical(as.data.frame(.h), .first)
  })

  test_that("a handle prints without solving for the values", {
    .h <- rxSolve(.m, .p, .ev, returnType = "pointer")
    expect_output(print(.h), "without output columns")
    expect_output(print(.h), "solves for the values")
    expect_null(unclass(.h)$env$data)
  })

  test_that("the column count is withheld when the fill decides it", {
    # addDosing=TRUE drops whichever of rate, dur, ss and ii stayed empty, and
    # that is only known once every record has been walked
    .h <- rxSolve(.m, .p, .ev, returnType = "pointer", addDosing = TRUE)
    expect_true(is.na(dim(.h)[2]))
    expect_equal(nrow(.h), nrow(rxSolve(.m, .p, .ev, returnType = "data.frame", addDosing = TRUE)))
    expect_equal(ncol(as.data.frame(.h)), ncol(rxSolve(.m, .p, .ev, returnType = "data.frame", addDosing = TRUE)))
  })

  test_that("returnType='pointer' is accepted as its integer code", {
    .h <- rxSolve(.m, .p, .ev, returnType = 6L)
    expect_s3_class(.h, "rxSolvePointer")
    expect_equal(nrow(.h), nrow(rxSolve(.m, .p, .ev, returnType = "data.frame")))
  })

  test_that("a model written as a function solves to a handle too", {
    .f <- function() {
      ini({
        tka <- 0.5
        tcl <- 1.4
        tv <- 4
      })
      model({
        ka <- exp(tka)
        cl <- exp(tcl)
        v <- exp(tv)
        d / dt(depot) <- -ka * depot
        d / dt(center) <- ka * depot - (cl / v) * center
        cp <- center / v
      })
    }
    .h <- rxSolve(.f, .ev, returnType = "pointer")
    expect_s3_class(.h, "rxSolvePointer")
    expect_equal(nrow(.h), nrow(rxSolve(.f, .ev, returnType = "data.frame")))
    expect_equal(as.data.frame(.h), rxSolve(.f, .ev, returnType = "data.frame"), ignore_attr = TRUE)
  })

  .ev3 <- et(amt = 100) |>
    et(0:5) |>
    et(id = 1:3)

  test_that("drop= is taken off the column count", {
    .drop <- function(drop) rxSolve(.m, .p, .ev3, returnType = "pointer", drop = drop, warnDrop = FALSE)
    for (.x in list("cp", c("time", "center"), "id")) {
      .h <- .drop(.x)
      .n <- dim(.h)[2]
      expect_equal(.n, ncol(as.data.frame(.h)))
    }
    .h <- .drop("notThere")
    expect_true(is.na(dim(.h)[2]))
    as.data.frame(.h)
    expect_equal(dim(.h)[2], 5L)
  })

  test_that("a warning of the solve is given with the handle", {
    .ss <- et(amt = 100, ii = 24, ss = 1) |> et(1:2)
    .slow <- data.frame(ka = 1, cl = 0.01, v = 70)
    expect_warning(
      rxSolve(.m, .slow, .ss, returnType = "pointer", maxSS = 11),
      "steady state did not converge"
    )
  })

  test_that("an output named like a field of the handle is the output", {
    .m2 <- rxode2("d/dt(x) <- -k*x; nrow <- x * 2; env <- x * 3")
    .h <- rxSolve(.m2, c(k = 1), et(1:2), inits = c(x = 1), returnType = "pointer")
    .d <- rxSolve(.m2, c(k = 1), et(1:2), inits = c(x = 1), returnType = "data.frame")
    expect_equal(.h$nrow, .d$nrow)
    expect_equal(.h$env, .d$env)
  })

  test_that("a chunked solve writes its values", {
    .d <- rxSolve(.m, .p, .ev3, returnType = "data.frame")
    .h <- rxSolve(.m, .p, .ev3, returnType = "pointer", file = withr::local_tempfile(), chunkSize = 1L)
    expect_s3_class(.h, "rxSolveOom")
    expect_equal(as.data.frame(.h)$cp, .d$cp)
  })

  test_that("the memory estimate counts no output", {
    .est <- function(rt) rxMemoryEstimate(as.data.frame(.ev3), .m, rxControl(returnType = rt))$outputData
    expect_equal(as.numeric(.est("pointer")), 0)
    expect_gt(as.numeric(.est("data.frame")), 0)
  })
})
