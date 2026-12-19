rxTest({
  # The Jacobian companion of liblsodaadj: plain Jacobian / second-derivative slots (no on / infusion-rate
  # wrapper) and a block of subject-level values of its own for every sweep.  These tests fail when either is dead.
  .txt <- paste(
    "param(tka, tcl, tv, tf, tlag, tb)",
    "d/dt(depot) = -exp(tka)*depot",
    "d/dt(central) = exp(tka)*depot - exp(tcl - tv)*central*(1 + central/(50 + central))",
    "f(depot) = 1/(1 + exp(-tf))",
    "alag(depot) = exp(tlag)",
    "central(0) = exp(tb)",
    sep = "\n"
  )
  .cs <- c("tka", "tcl", "tv", "tf", "tlag", "tb")
  .p <- c(tka = 0.3, tcl = 1, tv = 3, tf = 0.4, tlag = -1, tb = 0.5)
  .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |>
    et(amt = 50, cmt = "depot", time = 30, rate = 10) |>
    et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24, 31, 36, 40))
  .ctl <- function(off = NULL, reset = FALSE) .Call(`_rxode2_rxAdjScCtl`, off, reset, PACKAGE = "rxode2")

  test_that("the companion's slots are plain outputs, those of a user model keep the on / infusion-rate wrapper", {
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
    .c <- .rxAdjointVjpModel(rxode2(.x$text), .x$jacComp$text)
    .cTxt <- paste(readLines(rxC(.c)), collapse = "\n")
    # the two base states (0, 1) keep the wrapper; the first Jacobian slot (state 2) is a plain assignment
    expect_true(grepl("_ON[__DDT0__]", .cTxt, fixed = TRUE))
    expect_true(grepl("__DDtStateVar__[__DDT2__] = (", .cTxt, fixed = TRUE))
    expect_false(grepl("_ON[__DDT2__]", .cTxt, fixed = TRUE))
    expect_false(grepl("_IR[__DDT2__]", .cTxt, fixed = TRUE))
    .u <- rxode2("d/dt(rx__jac_0__) <- -k * rx__jac_0__\nd/dt(y) <- -k * y")
    .uTxt <- paste(readLines(rxC(.u)), collapse = "\n")
    expect_true(grepl("_ON[", .uTxt, fixed = TRUE))
    expect_true(grepl("_IR[", .uTxt, fixed = TRUE))
  })

  test_that("a sweep on the companion gets a block of subject-level values of its own, and the gradient is the same without", {
    set.seed(7)
    .cv <- lapply(1:2, function(k) matrix(rnorm(22), 11, 2))
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE, jac = FALSE)
    .m <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    .run <- function() {
      .rxAdjointSeeded(.m, .p, .ev, NULL, .x$np, method = "liblsodaadj", atol = 1e-9, rtol = 1e-9,
                       passes = list(.cv), jac = .jac)
    }
    on.exit(.ctl(FALSE), add = TRUE)
    .ctl(FALSE, TRUE)
    .on <- .run()
    # Windows resolves the library functions by the module's name; the block is attached there too
    expect_gt(.ctl(), 0L)
    .ctl(TRUE, TRUE)
    .off <- .run()
    expect_identical(.ctl(), 0L)
    .g1 <- do.call(rbind, .on$grad[[1]])
    .g0 <- do.call(rbind, .off$grad[[1]])
    expect_true(all(is.finite(.g1)))
    expect_true(all(colSums(abs(.g1)) > 0))
    expect_equal(.g1, .g0, tolerance = 1e-12)
  })
})
