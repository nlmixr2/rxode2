rxTest({
  # The one-step discrete adjoint engines (dop853s, ros4s, radauiia5s) on a companion expansion form the covers and explicit
  # terms of OUTPUT seeds from the Jacobian companion's output gradients, as liblsodaadj does: K sets, no pair rows.
  .txt <- paste(
    "param(tka, tcl, tv, tf)",
    "d/dt(depot) = -exp(tka)*depot",
    "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central*(1 + central/(50 + central))",
    "f(depot) = 1/(1 + exp(-tf))",
    sep = "\n"
  )
  .cs <- c("tka", "tcl", "tv", "tf")
  .p <- c(tka = 0.3, tcl = 1, tv = 3, tf = 0.4)
  .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |>
    et(amt = 50, cmt = "depot", time = 30, rate = 10) |>
    et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24, 31, 36, 40))
  .outs <- c("central/exp(tv)", "log(1 + central^2)", "depot*tka")
  .grad <- function(method, stiff = FALSE, sp = FALSE) {
    .x <- .rxAdjointExpand(
      .txt,
      .cs,
      slots = FALSE,
      jac = stiff && !sp,
      stiff = stiff,
      stiffSp = sp,
      outputs1 = .outs
    )
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    set.seed(5)
    .zero <- lapply(1:3, function(k) matrix(0, 11, 2))
    .os <- lapply(1:3, function(k) matrix(rnorm(11 * 3), 11, 3))
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      passes = list(.zero),
      pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(.os)),
      jac = .jac
    )
    do.call(rbind, .r$grad[[1]])
  }

  test_that("dop853s: three output-seed sets through one pass equal liblsodaadj's", {
    skip_on_cran()
    .g0 <- .grad("liblsodaadj")
    .g1 <- .grad("dop853s")
    expect_true(all(is.finite(.g1)))
    expect_true(all(colSums(abs(.g1)) > 0))
    expect_equal(.g1, .g0, tolerance = 1e-6)
  })

  test_that("the stiff one-step engines run the output seeds, on the expansion with its dense lhs and on the companion rows", {
    skip_on_cran()
    .g0 <- .grad("liblsodaadj")
    for (.m in c("ros4s", "radauiia5s")) {
      .g1 <- .grad(.m, stiff = TRUE)
      expect_true(all(is.finite(.g1)))
      expect_equal(.g1, .g0, tolerance = 1e-4)
      # dJ/dy and dJ/dtheta as rows of the companion (stiffSp): the same numbers as the dense lhs
      expect_equal(.grad(.m, stiff = TRUE, sp = TRUE), .g1, tolerance = 1e-10)
    }
  })

  test_that("a modeled lag alone reaches the one-step engines' gradient on a companion expansion", {
    skip_on_cran()
    .txtL <- paste(
      "param(tka, tcl, tv, tlag)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central",
      "alag(depot) = exp(tlag)",
      sep = "\n"
    )
    .csL <- c("tka", "tcl", "tv", "tlag")
    .pL <- c(tka = 0.3, tcl = 1, tv = 3, tlag = -1)
    .evL <- et(amt = 100, cmt = "depot") |>
      et(amt = 50, cmt = "depot", time = 6) |>
      et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24))
    .gL <- function(method, sp = FALSE) {
      .x <- .rxAdjointExpand(.txtL, .csL, slots = FALSE, jac = FALSE, stiff = sp, stiffSp = sp, outputs1 = .outs[1:2])
      .m <- rxode2(.x$text)
      .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
      set.seed(5)
      .os <- lapply(1:2, function(k) matrix(rnorm(8 * 2), 8, 2))
      .r <- .rxAdjointSeeded(
        .m,
        .pL,
        .evL,
        NULL,
        .x$np,
        method = method,
        atol = 1e-11,
        rtol = 1e-11,
        passes = list(lapply(1:2, function(k) matrix(0, 8, 2))),
        pairs = list(all = TRUE, seedCover = TRUE, tan = integer(0), par = integer(0), outSeed = list(.os)),
        jac = .jac
      )
      do.call(rbind, .r$grad[[1]])
    }
    .g0 <- .gL("liblsodaadj")
    expect_gt(max(abs(.g0[, 4])), 1e-3)
    expect_equal(.gL("dop853s"), .g0, tolerance = 1e-6)
    expect_equal(.gL("ros4s", sp = TRUE), .g0, tolerance = 1e-3)
  })
})
