rxTest({
  # .rxAdjointVjpText() writes each costate row factored (monomial of the states x parameter
  # factors x signed costate sums); each row must equal sum_i e[i] * L_i
  .lname <- function(cc, i) if (cc == 0L) sprintf("rx__vjpL_%d__", i) else sprintf("rx__vjpL%d_%d__", cc, i)
  test_that("factored VJP rows equal the plain sums", {
    .st <- c("a", "b", "c")
    # brackets, repeated parameter factors, opposite sign pairs, a state quotient
    .fx <- matrix(
      c(
        "-exp(THETA[1])*a",
        "exp(THETA[1])*a",
        "0",
        "exp(THETA[1])*b-exp(THETA[2])*(THETA[3]+1)",
        "-exp(THETA[1])*b",
        "2*exp(THETA[2])",
        "0",
        "1/(1+c)*THETA[3]",
        "-exp(THETA[2])*c*THETA[3]"
      ),
      3,
      3,
      byrow = TRUE
    )
    .fp <- matrix(
      c(
        "-exp(THETA[1])*a",
        "exp(THETA[1])*a",
        "0",
        "-exp(THETA[1])*a",
        "exp(THETA[1])*a",
        "-3*THETA[3]"
      ),
      3,
      2
    )
    set.seed(11)
    .env <- list2env(list(a = 1.3, b = 0.7, c = 0.4, THETA = c(0.3, -0.2, 0.9)))
    for (nc in 1:2) {
      for (cc in seq_len(nc) - 1L) {
        for (i in 0:2) {
          assign(.lname(cc, i), runif(1, 0.5, 1.5), envir = .env)
        }
      }
      .t <- .rxAdjointVjpText(.st, .fx, .fp, nc)
      .rhs <- sub("^d/dt\\([^)]*\\)=", "", .t)
      .val <- vapply(.rhs, function(l) eval(str2lang(l), .env), numeric(1), USE.NAMES = FALSE)
      .ref <- function(e, cc) {
        sum(vapply(seq_along(e), function(i) eval(str2lang(e[i]), .env) * get(.lname(cc, i - 1L), .env), numeric(1)))
      }
      for (cc in seq_len(nc) - 1L) {
        expect_equal(
          .val[3L + cc * 3L + 1:3],
          vapply(1:3, function(j) .ref(.fx[, j], cc), numeric(1)),
          tolerance = 1e-13
        )
        expect_equal(
          .val[3L + nc * 3L + cc * 2L + 1:2],
          vapply(1:2, function(p) .ref(.fp[, p], cc), numeric(1)),
          tolerance = 1e-13
        )
      }
    }
  })
  test_that("a power of a difference is not multiplied out (no cancellation)", {
    .t <- .rxAdjointVjpText(
      c("a", "b"),
      matrix(c("(THETA[1]-THETA[2])^2*a", "0", "0", "1"), 2, 2),
      matrix(c("a", "b"), 2, 1)
    )
    .env <- list2env(list(
      a = 1.3,
      b = 0.7,
      THETA = c(1e8, 1e8 + 1),
      rx__vjpL_0__ = 1,
      rx__vjpL_1__ = 1,
      Rx_pow_di = function(x, n) x^n
    ))
    .rhs <- sub("^d/dt\\([^)]*\\)=", "", .t[3L])
    expect_equal(eval(str2lang(.rhs), .env), 1.3, tolerance = 1e-13)
  })
  test_that("names symengine reads as constants stay variables; coefficients keep full precision", {
    .fx <- matrix(c("-1/3*E", "5/3*e*a", "0.12345678901234567*E", "-I*a"), 2, 2)
    .fp <- matrix(c("e*E", "a"), 2, 1)
    .t <- .rxAdjointVjpText(c("E", "a"), .fx, .fp)
    expect_false(any(grepl("M_E|exp\\(|im\\b|rx_SymPy_Res_", .t)))
    .env <- list2env(list(E = 1.3, a = 0.7, e = 0.4, I = 0.9, rx__vjpL_0__ = 0.8, rx__vjpL_1__ = 1.2))
    .rhs <- sub("^d/dt\\([^)]*\\)=", "", .t)
    .ref <- function(e) {
      sum(vapply(seq_along(e), function(i) eval(str2lang(e[i]), .env) * get(sprintf("rx__vjpL_%d__", i - 1L), .env), 1))
    }
    for (j in 1:2) {
      expect_equal(eval(str2lang(.rhs[2L + j]), .env), .ref(.fx[, j]), tolerance = 1e-15)
    }
    expect_equal(eval(str2lang(.rhs[5L]), .env), .ref(.fp[, 1L]), tolerance = 1e-15)
  })
  test_that("a row the factoring cannot represent is written as the plain sum", {
    .t <- .rxAdjointVjpText(
      c("a", "b"),
      matrix(c("foo_bar_unknown(a)", "0", "0", "1"), 2, 2),
      matrix(c("a", "b"), 2, 1)
    )
    expect_true(any(grepl("(foo_bar_unknown(a))*rx__vjpL_0__", .t, fixed = TRUE)))
  })
})
