# The adjoint companions take a parameter name with a dot (eta.cl) as one symbol, not as text to parse.
rxTest({
  test_that("companions of a model with dotted parameter names are those of the model without the dots", {
    .m <- c(
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(cent) = exp(tka)*depot - exp(tcl + eta.cl)*cent - exp(tvm)*cent/(exp(eta.km) + cent)",
      "f(depot) = exp(tf.x)"
    )
    .cs <- c("tka", "tcl", "tvm", "tf.x", "eta.cl", "eta.km")
    .plain <- function(x) gsub("eta.", "eta_", gsub("tf.x", "tf_x", x, fixed = TRUE), fixed = TRUE)
    .get <- function(m, cs, ...) {
      .x <- .rxAdjointExpand(paste(m, collapse = "\n"), cs, slots = FALSE, hvp = cs[5:6], ...)
      c(.x[c("text", "vjpText")], .x$jacComp[c("text", "row", "col", "val")])
    }
    .same <- function(...) {
      .a <- .get(.m, .cs, ...)
      .b <- .get(.plain(.m), .plain(.cs), ...)
      expect_equal(rapply(.a, .plain, classes = "character", how = "replace"), .b)
      .a
    }
    .h <- .same(jac = FALSE, outputs = "cent")
    expect_true(any(grepl("eta.km", unlist(.h), fixed = TRUE)))
    .same(vjp = TRUE)
  })
})
