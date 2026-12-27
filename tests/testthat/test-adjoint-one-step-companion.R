# A companion-only expansion (no dense derivative lhs): its memory estimate, the stiffSp arguments, and the
# lag-only and steady-state cases from the Codex review of #2690.
test_that("the memory estimate counts a companion-only expansion's stand-in lhs, cubic in the states for dJ/dy", {
  skip_on_cran()
  .n <- 20L
  .txt <- paste0("d/dt(x", seq_len(.n), ") = -k*x", seq_len(.n), " + x", c(.n, seq_len(.n - 1L)), "^2", collapse = "\n")
  .x <- .rxAdjointExpand(.txt, "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE)
  .mv <- rxModelVars(rxode2(.x$text))
  .co <- rxMemoryAdjCompanion_(.mv, 0L)
  expect_identical(unname(.co[1:2]), c(as.numeric(.n), 1))
  expect_gte(.co[3], .n^3)
  .a <- rxMemoryAdjointComponents_(.n, .n, 1L, 4L, 20, .co[3])
  expect_equal(unname(.a["adjointSweep"]), 4 * .co[3] * 8)
  expect_gt(unname(.a["adjointSweep"]), 4 * .n^3 * 8)
})

test_that("stiffSp refuses hvp (its companion has no pair block for those outputs)", {
  expect_error(
    .rxAdjointExpand("d/dt(x) = -k*x", "k", slots = FALSE, jac = FALSE, stiff = TRUE, stiffSp = TRUE, hvp = "k"),
    "does not take `hvp`"
  )
})

# Codex review of #2690: a lag-only companion keeps the time-dependent bioavailability, a companion-only text meets the
# fixed-count steady-state guard
rxTest({
  test_that("a lag-only companion keeps the time-dependent bioavailability of the landed dose", {
    skip_on_cran()
    .txt <- "d/dt(x) = -k*x\nalag(x) = L\nf(x) = 1 + 0.1*WT\n"
    .ev <- as.data.frame(et(amt = 100, time = 0, cmt = "x") |> et(c(1, 2)))
    .ev$WT <- .ev$time
    .ev$id <- 1L
    .p <- c(k = 0.2, L = 0.5)
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "dop853s",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(matrix(c(0, 1), 2, 1))),
      jac = .jac,
      covsInterpolation = "linear"
    )
    expect_equal(as.integer(.r$ok), 1L)
    expect_equal(.r$grad[[1]][[1]][1, 2], 31 * exp(-0.3), tolerance = 1e-6)
  })

  test_that("a companion-only text meets the fixed-count steady-state guard", {
    skip_on_cran()
    .txt <- "d/dt(x) = -0.1*x\nf(x) = p\n"
    .ev <- as.data.frame(et(amt = 1, time = 0, cmt = "x", ss = 1, ii = 1) |> et(0.5))
    .ev$id <- 1L
    .p <- c(p = 1)
    .x <- .rxAdjointExpand(.txt, "p", slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jc <- .x$jacComp
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .jc$text)), .jc[c("row", "col", "val", "h2")])
    expect_error(
      .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "dop853s",
        minSS = 3L,
        maxSS = 3L,
        passes = list(list(matrix(1, 1, 1))),
        jac = .jac
      ),
      "fixed number of doses"
    )
  })
})
