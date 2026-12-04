test_that("kernel lines: parameter-only subexpressions left inline are hoisted, same trees", {
  .h <- utils::getFromNamespace(".rxAdjointHoistInline", "rxode2")
  ln <- c(
    "rx_expr_17=(rx_expr_10)*rx__vjpL_8__",
    "d/dt(x)=(-rx_expr_29-exp(rx_expr_30-(rx_expr_27)))*L1+(rx_expr_29*rx_expr_14+exp(rx_expr_30-(rx_expr_27))*rx_expr_14)*center",
    "d/dt(z)=(-4+rx_expr_0)*y+rnorm()*y",
    "d/dt(w)=0",
    "d/dt(v)=(-rx_expr_0)*y"
  )
  lhs <- trimws(sub("[~=].*$", "", ln))
  rhs <- sub("^[^~=]*[~=]", "", ln)
  known <- c("rx_expr_10", "rx_expr_29", "rx_expr_30", "rx_expr_27", "rx_expr_14", "rx_expr_0")
  r <- .h(rhs, lhs, rep(FALSE, length(ln)), known)
  expect_equal(r$name, c("rx_expr_h1", "rx_expr_h2", "rx_expr_h3"))
  expect_equal(r$line, 2:3)
  # a hoisted subtree is replaced by its name, the rest of the tree unchanged
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[1])), quote(rx_expr_h1 * L1 + rx_expr_h2 * center))
  expect_equal(str2lang(r$text[1]), quote((-rx_expr_29 - exp(rx_expr_30 - (rx_expr_27)))))
  # an impure call (rnorm) and a bare sign / parenthesis are left in place
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[2])), quote(rx_expr_h3 * y + rnorm() * y))
  # the same values: each line evaluated before and after
  e <- list2env(list(
    rx_expr_10 = 1.3,
    rx_expr_29 = 0.7,
    rx_expr_30 = 2.1,
    rx_expr_27 = 0.4,
    rx_expr_14 = -0.2,
    rx_expr_0 = 3.3,
    L1 = 0.9,
    center = 11.5,
    y = 2.5
  ))
  for (k in seq_along(r$name)) {
    assign(r$name[k], eval(str2lang(r$text[k]), e), envir = e)
  }
  expect_identical(eval(str2lang(rhs[2]), e), eval(str2lang(sub("^[^=]*=", "", r$repl[1])), e))
})
