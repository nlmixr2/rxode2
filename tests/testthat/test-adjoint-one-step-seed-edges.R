# output seeds on the one-step engines' companion: a target index outside the states and parameters, a zero seed
# next to a non-finite derivative, and the dose history at each observation (Codex review of #2690)
rxTest({
  .oseed <- function(txt, p, ev, outs, seeds, nObs, method = "dop853s", edit = NULL, nBase = 1L, stiff = FALSE) {
    .x <- .rxAdjointExpand(txt, names(p), slots = FALSE, jac = FALSE, stiff = stiff, stiffSp = stiff, outputs1 = outs)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    if (!is.null(edit)) {
      .jc <- edit(.jc)
    }
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .r <- .rxAdjointSeeded(
      .m,
      p,
      ev,
      NULL,
      .x$np,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      passes = list(list(matrix(0, nObs, nBase))),
      pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(list(seeds))),
      jac = .jac
    )
    .r$grad[[1]][[1]]
  }

  test_that("a zero output seed does not turn a finite derivative into NaN", {
    skip_on_cran()
    .g <- .oseed(
      "d/dt(x) = -k*x",
      c(k = 0),
      et(amt = 1, cmt = "x") |> et(1),
      c("x", "exp(709*x)"),
      matrix(c(1, 0), 1, 2),
      1
    )
    expect_equal(as.numeric(.g), -1, tolerance = 1e-6)
  })

  test_that("an output's explicit terms read the dose history of its own observation", {
    skip_on_cran()
    .g <- .oseed(
      "d/dt(x) = -k*x",
      c(k = 0.5),
      et(amt = 1, cmt = "x") |> et(amt = 1, cmt = "x", time = 4) |> et(c(1, 5)),
      "k*tad(x)",
      matrix(c(1, 0), 2, 1),
      2
    )
    # d(k*tad)/dk at time 1 (tad = 1); the final dose (time 4) would give tad = -3
    expect_equal(as.numeric(.g), 1, tolerance = 1e-8)
  })

  test_that("an output gradient with a target outside the states and parameters is refused or ignored, never written", {
    skip_on_cran()
    .bad <- function(jc) {
      .o <- jc$h2$row >= max(jc$h2$row)
      jc$h2$u[.o] <- 2L
      jc$h2$r[.o] <- 2L
      jc
    }
    expect_no_error(suppressWarnings(
      .oseed("d/dt(x) = -k*x", c(k = 0.5), et(amt = 1, cmt = "x") |> et(1), "x", matrix(1, 1, 1), 1, edit = .bad)
    ))
  })

  test_that("a constant Jacobian runs the stiff sparse sweep", {
    skip_on_cran()
    .ctl0 <- .rxOneStepCtl(TRUE)
    withr::defer(.rxOneStepCtl(.ctl0))
    .g <- .oseed(
      "d/dt(x) = eta - x\nd/dt(y) = -y",
      c(eta = 0.3),
      et(amt = 1, cmt = "y") |> et(1),
      "x + y",
      matrix(1, 1, 1),
      1,
      method = "ros4s",
      nBase = 2L,
      stiff = TRUE
    )
    expect_true(all(is.finite(.g)))
  })
})

rxTest({
  test_that("output seeds survive a later jac$blk registration (dop853s)", {
    skip_on_cran()
    .x <- .rxAdjointExpand(
      "d/dt(x) = -exp(k)*x\nd/dt(y) = exp(k)*x - y",
      "k",
      slots = FALSE,
      jac = FALSE,
      outputs1 = c("y", "x*k")
    )
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .ev <- et(amt = 10, cmt = "x") |> et(c(1, 2, 4))
    .os <- list(matrix(c(0.3, -1.2, 0.8, 1.5, 0.4, -0.7), 3, 2))
    .g <- function(blk) {
      if (blk) {
        .jac$blk <- matrix(c(0L, 1L), 1, 2)
      }
      .r <- .rxAdjointSeeded(
        .m,
        c(k = 0.2),
        .ev,
        NULL,
        .x$np,
        method = "dop853s",
        atol = 1e-10,
        rtol = 1e-10,
        passes = list(list(matrix(0, 3, 2))),
        pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(list(.os))),
        jac = .jac
      )
      unlist(.r$grad[[1]])
    }
    .g0 <- .g(FALSE)
    expect_true(abs(.g0) > 0)
    expect_equal(.g(TRUE), .g0)
  })
})
