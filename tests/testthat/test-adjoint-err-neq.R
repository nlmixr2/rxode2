rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # .rxSetErrNeq(n): the adaptive explicit-RK error norm covers the first n
  # states, so models that differ only in appended sensitivity states take the
  # same steps as the plain model.
  .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central"
  .p <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .ev <- et(amt = 100, cmt = "depot") |>
    et(amt = 50, time = 6, cmt = "depot") |>
    et(c(0.5, 1, 2, 4, 8, 12, 24))
  # loose tolerances: few steps, so a different error norm moves the solution
  .solve <- function(m, method = "dop853s") {
    as.data.frame(rxSolve(
      m,
      .p,
      .ev,
      method = method,
      atol = 1e-4,
      rtol = 1e-4,
      returnType = "data.frame",
      addDosing = FALSE
    ))
  }

  test_that(".rxSetErrNeq returns the previous value; the default covers every state", {
    .old <- .rxSetErrNeq(3L)
    on.exit(.rxSetErrNeq(.old))
    expect_equal(.old, 0L)
    expect_equal(.rxSetErrNeq(0L), 3L)
    # a negative value or NA resets a non-zero setting
    .rxSetErrNeq(3L)
    expect_equal(.rxSetErrNeq(-1L), 3L)
    expect_equal(.rxSetErrNeq(3L), 0L)
    expect_equal(.rxSetErrNeq(NA), 3L)
    expect_equal(.rxSetErrNeq(3L), 0L)
    # rejected inputs leave the setting alone
    expect_error(.rxSetErrNeq(NULL))
    expect_error(.rxSetErrNeq(1:2))
    expect_error(.rxSetErrNeq(1.5))
    expect_equal(.rxSetErrNeq(0L), 3L)
  })

  test_that("trailing states with a non-zero error are left out of the norm", {
    # a fast, non-trivial trailing state: in the default norm it changes the steps
    .m2 <- rxode2(.txt)
    .mz <- rxode2(paste0(.txt, "\nd/dt(z) = -2*z + depot\nz(0) = 1"))
    .old <- .rxSetErrNeq(2L)
    on.exit(.rxSetErrNeq(.old))
    for (.meth in c("dop853s", "dop5s")) {
      .a <- .solve(.m2, .meth)
      .b <- .solve(.mz, .meth)
      for (.n in c("depot", "central")) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-12, label = paste(.meth, .n))
      }
    }
    .rxSetErrNeq(0L)
    expect_gt(max(abs(.solve(.mz)$central - .solve(.m2)$central)), 1e-8)
  })

  test_that("adjoint expansions with one and three parameters take the same steps", {
    .x1 <- .rxAdjointExpand(rxode2(.txt), "lka")
    .x3 <- .rxAdjointExpand(rxode2(.txt), c("lka", "lcl", "lv"))
    .m1 <- rxode2(.x1$text)
    .m3 <- rxode2(.x3$text)
    .cols <- c(.x1$st, "rx__sens_depot_BY_lka__", "rx__sens_central_BY_lka__")
    .old <- .rxSetErrNeq(.x1$ns)
    on.exit(.rxSetErrNeq(.old))
    for (.meth in c("dop853s", "dop5s")) {
      .a <- .solve(.m1, .meth)
      .b <- .solve(.m3, .meth)
      for (.n in .cols) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-12, label = paste(.meth, .n))
      }
    }
    # all states in the norm: the extra output slots change the steps
    .rxSetErrNeq(0L)
    expect_gt(max(abs(.solve(.m3)$central - .solve(.m1)$central)), 1e-8)
  })

  test_that("an adjoint expansion steps like the plain model", {
    .x <- .rxAdjointExpand(rxode2(.txt), c("lka", "lcl", "lv"))
    .mx <- rxode2(.x$text)
    .m0 <- rxode2(.txt)
    .old <- .rxSetErrNeq(.x$ns)
    on.exit(.rxSetErrNeq(.old))
    for (.meth in c("dop5s", "dop853s")) {
      .a <- .solve(.m0, .meth)
      .b <- .solve(.mx, .meth)
      for (.n in .x$st) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-12, label = paste(.meth, .n))
      }
    }
    # the zero-derivative rx__sens_* slots enlarge the default norm's divisor
    .rxSetErrNeq(0L)
    .c <- .solve(.mx)
    expect_gt(max(abs(.c$central - .a$central)), 1e-8)
    # n past the state count covers every state (the default)
    .rxSetErrNeq(1000L)
    expect_identical(.solve(.mx)$central, .c$central)
  })

  test_that("fixed-step methods ignore the setting", {
    .m <- rxode2(.rxAdjointExpand(rxode2(.txt), c("lka", "lcl", "lv"))$text)
    .a <- .solve(.m, "rk4s")
    .old <- .rxSetErrNeq(2L)
    on.exit(.rxSetErrNeq(.old))
    expect_identical(.solve(.m, "rk4s"), .a)
  })
})
