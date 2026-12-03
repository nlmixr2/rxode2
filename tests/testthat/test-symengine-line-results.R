rxTest({
  test_that("rxS() does not paste the accumulated d/dt, Jacobian, sensitivity and lhs lists per line", {
    .n <- 60L
    .i <- seq_len(.n)
    .mod <- paste(
      c(
        sprintf("k%d <- exp(tk%d)", .i, .i),
        sprintf(
          "d/dt(A%d) = -k%d*A%d%s",
          .i,
          .i,
          .i,
          c("", sprintf(" + k%d*A%d", .i[-.n], .i[-.n]))
        ),
        sprintf("df(A%d)/dy(A%d) = -k%d", .i, .i, .i),
        sprintf("c%d <- A%d/k%d", .i, .i, .i)
      ),
      collapse = "\n"
    )
    .orig <- .rxToSECurlyBrace
    .mx <- 0
    .s <- testthat::with_mocked_bindings(
      rxS(.mod),
      .rxToSECurlyBrace = function(...) {
        .r <- .orig(...)
        .mx <<- max(.mx, sum(nchar(.r)))
        .r
      },
      .package = "rxode2"
    )
    ## the accumulated lists/vectors were pasted once per line
    expect_lt(.mx, 10000)
    expect_length(.s$..ddt.., .n)
    expect_length(.s$..jac0.., .n)
    expect_length(.s$..lhs, 2L * .n)
  })

  test_that("a sensitivity model loads with all its sensitivity lines", {
    .base <- paste0(
      "cl <- tcl; v1 <- tv1; q1 <- tq1; v2 <- tv2; ka <- tka\n",
      "d/dt(depot) = -ka*depot\n",
      "d/dt(cen) = ka*depot - cl/v1*cen - q1/v1*cen + q1/v2*p1\n",
      "d/dt(p1) = q1/v1*cen - q1/v2*p1\n",
      "cp = cen/v1"
    )
    .sm <- rxGetModel(.base, calcSens = c("tcl", "tv1"), collapseModel = FALSE)
    .origAssign <- .rxToSEAssignOperators
    .notNull <- 0L
    .s <- testthat::with_mocked_bindings(
      rxS(.sm),
      .rxToSEAssignOperators = function(...) {
        .r <- .origAssign(...)
        if (!is.null(.r)) {
          .notNull <<- .notNull + 1L
        }
        .r
      },
      .package = "rxode2"
    )
    ## no line returns the list accumulated so far
    expect_equal(.notNull, 0L)
    ## 3 states x 2 parameters
    expect_length(.s$..sens0.., 6L)
    expect_length(.s$..ddt.., 3L)
  })
})
