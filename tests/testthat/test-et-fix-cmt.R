rxTest({
  test_that(".etFixCmtForSolve converts a cmt column only when every name is a number", {
    .df <- function(cmt) data.frame(time = seq_along(cmt), cmt = cmt)
    # named compartments: the column is left alone
    expect_identical(
      .etFixCmtForSolve(.df(c("depot", "center", "depot"))),
      .df(c("depot", "center", "depot"))
    )
    # one name among numbers is still a name, so nothing converts
    expect_identical(
      .etFixCmtForSolve(.df(c("1", "depot", "2"))),
      .df(c("1", "depot", "2"))
    )
    expect_identical(
      .etFixCmtForSolve(.df(c("(default)", "(obs)", "depot"))),
      .df(c("(default)", "(obs)", "depot"))
    )
    # all numbers: converted, with the sentinels as compartment 1 and NA kept
    expect_identical(.etFixCmtForSolve(.df(c("1", "2", "1")))$cmt, c(1L, 2L, 1L))
    expect_identical(.etFixCmtForSolve(.df(c("1", NA, "2")))$cmt, c(1L, NA, 2L))
    expect_identical(.etFixCmtForSolve(.df(c("(default)", "(obs)", "2")))$cmt, c(1L, 1L, 2L))
    expect_identical(.etFixCmtForSolve(.df(c("-1", "2", "-3")))$cmt, c(-1L, 2L, -3L))
    expect_identical(.etFixCmtForSolve(.df(c("3.7", "2", "1")))$cmt, c(3L, 2L, 1L))
    expect_identical(.etFixCmtForSolve(.df(c(" 2 ", "1", "3")))$cmt, c(2L, 1L, 3L))
    expect_identical(.etFixCmtForSolve(.df(rep(NA_character_, 3)))$cmt, rep(NA_integer_, 3))
    # an integer wider than R's integer does not convert, so the column stays
    expect_identical(
      .etFixCmtForSolve(.df(c("2147483648", "1", "2"))),
      .df(c("2147483648", "1", "2"))
    )
    expect_identical(.etFixCmtForSolve(.df(c("", "1", "2"))), .df(c("", "1", "2")))
    # a column that is not character is returned as it came
    expect_identical(.etFixCmtForSolve(.df(c(1L, 2L, 1L))), .df(c(1L, 2L, 1L)))
    expect_identical(.etFixCmtForSolve(.df(c(1, 2, 1))), .df(c(1, 2, 1)))
    expect_identical(
      .etFixCmtForSolve(.df(factor(c("depot", "center")))),
      .df(factor(c("depot", "center")))
    )
    # no names to rule the conversion out, so an empty column converts
    expect_identical(
      .etFixCmtForSolve(data.frame(time = integer(0), cmt = character(0))),
      data.frame(time = integer(0), cmt = integer(0))
    )
    expect_identical(.etFixCmtForSolve(data.frame(time = 1:3)), data.frame(time = 1:3))
  })
  test_that(".etFixCmtForSolve reads past the prefix of a long cmt column", {
    .df <- function(cmt) data.frame(time = seq_along(cmt), cmt = cmt)
    .num <- rep(c("1", "2"), 2000)
    # a name only after the prefix still leaves the column alone
    .late <- .df(c(.num, "depot"))
    expect_identical(.etFixCmtForSolve(.late), .late)
    .early <- .df(c("depot", .num))
    expect_identical(.etFixCmtForSolve(.early), .early)
    expect_identical(.etFixCmtForSolve(.df(.num))$cmt, rep(c(1L, 2L), 2000))
    # sentinels and NA filling the prefix do not rule the conversion out
    expect_identical(.etFixCmtForSolve(.df(c(rep("(obs)", 3000), "2")))$cmt, c(rep(1L, 3000), 2L))
    expect_identical(.etFixCmtForSolve(.df(c(rep("(default)", 3000), "2")))$cmt, c(rep(1L, 3000), 2L))
    expect_identical(.etFixCmtForSolve(.df(c(rep(NA, 3000), "2")))$cmt, c(rep(NA, 3000), 2L))
  })
})
