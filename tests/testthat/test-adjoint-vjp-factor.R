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
  test_that("a row the factoring cannot represent is written as the plain sum", {
    .t <- .rxAdjointVjpText(
      c("a", "b"),
      matrix(c("foo_bar_unknown(a)", "0", "0", "1"), 2, 2),
      matrix(c("a", "b"), 2, 1)
    )
    expect_true(any(grepl("(foo_bar_unknown(a))*rx__vjpL_0__", .t, fixed = TRUE)))
  })
})
