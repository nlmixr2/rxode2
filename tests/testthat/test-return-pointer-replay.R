rxTest({
  # asking a returnType="pointer" handle for its values repeats the solve it
  # stands for: same arguments, same random state, same ui setup
  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - (cl / v) * center
    cp <- center / v
  })
  .p <- data.frame(ka = 1, cl = 4, v = 70)
  .sim <- function() {
    ini({
      tka <- 0.5
      tcl <- 1.4
      tv <- 4
      eta.cl ~ 0.1
      add.sd <- 0.2
    })
    model({
      ka <- exp(tka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      d / dt(depot) <- -ka * depot
      d / dt(center) <- ka * depot - (cl / v) * center
      cp <- center / v
      cp ~ add(add.sd)
    })
  }
  .ev3 <- et(amt = 100) |>
    et(0:5) |>
    et(id = 1:3)

  test_that("the values are the draws of the solve the handle stands for", {
    withr::with_seed(42, {
      .d <- rxSolve(.sim, .ev3, returnType = "data.frame")
      .after <- .Random.seed
    })
    withr::with_seed(42, {
      .h <- rxSolve(.sim, .ev3, returnType = "pointer")
      expect_identical(.Random.seed, .after)
      stats::runif(3)
      .before <- .Random.seed
      expect_equal(as.data.frame(.h), .d, ignore_attr = TRUE)
      # and the caller's random state is left alone
      expect_identical(.Random.seed, .before)
    })
  })

  test_that("an argument that draws does not shift the solve's own draws", {
    .f <- function(rt) {
      withr::with_seed(7, rxSolve(.sim, c(tka = stats::runif(1)), .ev3, returnType = rt))
    }
    expect_equal(as.data.frame(.f("pointer")), .f("data.frame"), ignore_attr = TRUE)
  })

  test_that("a seeded solve leaves a session without a random state without one", {
    withr::with_preserve_seed({
      .rmRseed()
      .h <- rxSolve(.sim, .ev3, returnType = "pointer", seed = 42)
      expect_null(.rxGetRandomSeed())
      .got <- as.data.frame(.h)
      expect_null(.rxGetRandomSeed())
      expect_equal(.got, rxSolve(.sim, .ev3, returnType = "data.frame", seed = 42), ignore_attr = TRUE)
      # and without a seed the draws still repeat
      .h <- rxSolve(.sim, .ev3, returnType = "pointer")
      .got <- as.data.frame(.h)
      expect_true(all(is.finite(.got$sim)))
    })
  })

  test_that("a ui without variability keeps its handle and its column names", {
    .h <- rxSolve(.sim, .ev3, returnType = "pointer", omega = NA, sigma = NA)
    .d <- rxSolve(.sim, .ev3, returnType = "data.frame", omega = NA, sigma = NA)
    expect_null(unclass(.h)$env$data)
    expect_equal(dim(.h), dim(.d))
    expect_identical(names(.h), names(.d))
    expect_true("pred" %in% names(.h))
    expect_equal(as.data.frame(.h), .d, ignore_attr = TRUE)
  })

  test_that("changing an argument after the solve does not change the values", {
    .q <- .p
    .e <- et(amt = 100)
    .e$add.sampling(0:3)
    .d <- rxSolve(.m, .q, .e, returnType = "data.frame")
    .n <- 0
    .h <- rxSolve(
      .m,
      {
        .n <- .n + 1
        .q
      },
      .e,
      returnType = "pointer"
    )
    .q$ka <- 9
    .e$add.sampling(10:13)
    expect_equal(as.data.frame(.h), .d, ignore_attr = TRUE)
    expect_equal(.n, 1)
  })

  test_that("a pipeline solve can be asked for its values", {
    .h <- .m |>
      et(amt = 100) |>
      et(0:3) |>
      rxSolve(.p, returnType = "pointer")
    expect_equal(nrow(as.data.frame(.h)), 4L)
    expect_null(.pipeRx(NA))
  })
})
