rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # .rxLsodaAdjOpt(polish =) iterates liblsoda's corrector to roundoff after its
  # own test; .rxSetErrNeq(n) limits the error norms to the first n states.
  # Both are off by default and leave every solve bitwise unchanged.
  .pk <- rxode2("
    d/dt(depot) = -ka*depot
    d/dt(central) = ka*depot - cl/v*central - q/v*central + q/v2*periph
    d/dt(periph) = q/v*central - q/v2*periph
    cp = central/v
  ")
  .stiff <- rxode2("
    d/dt(a) = -0.04*a + 1e4*b*c
    d/dt(b) = 0.04*a - 1e4*b*c - 3e7*b*b
    d/dt(c) = 3e7*b*b
    d/dt(d) = -d + 1e-3*a
  ")
  .mm <- rxode2("
    d/dt(gut) = -ka*gut
    d/dt(cen) = ka*gut - vm*cen/(km + cen)
  ")
  .evPk <- et(amt = 100, cmt = "depot") |>
    et(amt = 200, time = 4, rate = 50, cmt = "central") |>
    et(amt = 50, time = 12, cmt = "depot") |>
    et(seq(0.5, 30, by = 1.5)) |>
    et(id = 1:4)
  .pPk <- c(ka = 1.2, cl = 3, v = 30, q = 2, v2 = 40)
  .evSt <- et(amt = 1, time = 0, cmt = "a") |>
    et(amt = 0.5, time = 1e3, cmt = "a") |>
    et(c(0.01, 0.1, 1, 10, 100, 1e3, 1e3 + 1, 1e4)) |>
    et(id = 1:4)
  .evMm <- et(amt = 300, cmt = "gut") |>
    et(amt = 300, time = 10, cmt = "gut") |>
    et(seq(1, 40, by = 3)) |>
    et(id = 1:4)
  .cases <- list(
    pk = list(.pk, .evPk, .pPk),
    stiff = list(.stiff, .evSt, NULL),
    mm = list(.mm, .evMm, c(ka = 0.8, vm = 20, km = 15))
  )
  .solve <- function(case, cores = 1L, method = "liblsoda", ...) {
    as.data.frame(rxSolve(
      case[[1]],
      case[[3]],
      case[[2]],
      method = method,
      cores = cores,
      atol = 1e-8,
      rtol = 1e-8,
      ...
    ))
  }
  .reset <- function() {
    .rxLsodaAdjOpt(0L)
    .rxSetErrNeq(0L)
  }
  .reset()
  withr::defer(.reset())

  test_that(".rxLsodaAdjOpt returns the previous polish and the counters", {
    .r <- .rxLsodaAdjOpt(1L)
    expect_equal(unname(.r["polish"]), 0)
    expect_equal(unname(.rxLsodaAdjOpt(NA_integer_)["polish"]), 1)
    expect_equal(unname(.rxLsodaAdjOpt(0L)["polish"]), 1)
    expect_equal(unname(.rxLsodaAdjOpt(NA_integer_)["polish"]), 0)
    expect_error(.rxLsodaAdjOpt(1:2))
  })

  test_that("polish off and the default error norm are the default, bitwise", {
    for (.nm in names(.cases)) {
      for (.cores in c(1L, 4L)) {
        .a <- .solve(.cases[[.nm]], .cores)
        .reset()
        .rxLsodaAdjOpt(0L)
        .b <- .solve(.cases[[.nm]], .cores)
        expect_identical(.b, .a, label = paste(.nm, .cores))
        # n at or beyond the state count is the full norm
        .old <- .rxSetErrNeq(99L)
        .c <- .solve(.cases[[.nm]], .cores)
        .rxSetErrNeq(.old)
        expect_identical(.c, .a, label = paste(.nm, .cores, "n >= neq"))
      }
    }
    # LSODA (Fortran) does not read either setting
    .rxLsodaAdjOpt(1L)
    .old <- .rxSetErrNeq(1L)
    .l1 <- .solve(.cases$pk, 1L, "lsoda")
    .reset()
    expect_identical(.solve(.cases$pk, 1L, "lsoda"), .l1)
  })

  test_that("polish on matches off within tolerance and runs", {
    for (.nm in names(.cases)) {
      .reset()
      .off <- .solve(.cases[[.nm]], 1L)
      .rxLsodaAdjOpt(1L)
      .on <- .solve(.cases[[.nm]], 1L)
      .ct <- .rxLsodaAdjOpt(0L)
      expect_gt(.ct[["polishSteps"]], 0)
      expect_gt(.ct[["polishF"]], .ct[["polishSteps"]])
      .v <- setdiff(names(.off), c("id", "time"))
      for (.n in .v) {
        .sc <- max(abs(.off[[.n]]))
        expect_lt(max(abs(.on[[.n]] - .off[[.n]])) / .sc, 1e-6, label = paste(.nm, .n))
      }
    }
    # four threads: same answer as one
    .rxLsodaAdjOpt(1L)
    expect_equal(.solve(.cases$pk, 4L), .solve(.cases$pk, 1L), tolerance = 1e-12)
    .reset()
  })

  test_that("the masked error norm changes only the step control", {
    # a decoupled trailing state: with n = nBase the base states take the plain
    # model's steps
    .base <- rxode2("d/dt(a) = -0.5*a + 3*sin(t)\nd/dt(b) = 0.5*a - 2*b")
    .ext <- rxode2("d/dt(a) = -0.5*a + 3*sin(t)\nd/dt(b) = 0.5*a - 2*b\nd/dt(z) = -3*z + a\nz(0) = 1")
    .ev <- et(amt = 5, cmt = "b") |> et(seq(0.5, 20, by = 0.5))
    .s <- function(m, ...) {
      as.data.frame(rxSolve(m, .ev, method = "liblsoda", atol = 1e-4, rtol = 1e-4, ...))
    }
    .ref <- .s(.base)
    .rxSetErrNeq(2L)
    .m <- .s(.ext)
    .rxSetErrNeq(0L)
    .f <- .s(.ext)
    expect_equal(.m$a, .ref$a, tolerance = 1e-10)
    expect_equal(.m$b, .ref$b, tolerance = 1e-10)
    # the full norm takes other steps at these tolerances, so the values move
    expect_gt(max(abs(.f$b - .ref$b)), 1e-9)
    # both are solutions of the same ODE
    expect_equal(.f$b, .ref$b, tolerance = 1e-2)
    # the masked z is still solved (accuracy is the caller's trade)
    .tight <- as.data.frame(rxSolve(.ext, .ev, method = "liblsoda", atol = 1e-12, rtol = 1e-12))
    expect_equal(.m$z, .tight$z, tolerance = 1e-2)
  })
})
