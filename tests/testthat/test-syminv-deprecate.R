rxTest({
  test_that("the Omega^-1 handle warns once per function and says it is deprecated", {
    .old <- rxode2:::.rxSymInvEnv$warned
    on.exit(assign("warned", .old, envir = rxode2:::.rxSymInvEnv), add = TRUE)
    assign("warned", character(), envir = rxode2:::.rxSymInvEnv)

    expect_warning(rxSymInvCholN(), "'rxSymInvCholN\\(\\)' is deprecated")
    expect_no_warning(rxSymInvCholN())

    expect_warning(rxBlockZeros(diag(2), 1L), "'rxBlockZeros\\(\\)' is deprecated")
    expect_no_warning(rxBlockZeros(diag(2), 1L))

    .m <- matrix(c(1, 0.5, 0.5, 1), 2)
    expect_warning(
      suppressMessages(.x <- rxSymInvCholCreate(.m, create.env = FALSE)),
      "'rxSymInvCholCreate\\(\\)' is deprecated"
    )
    expect_no_warning(suppressMessages(rxSymInvCholCreate(.m, create.env = FALSE)))

    assign("warned", character(), envir = rxode2:::.rxSymInvEnv)
    expect_warning(rxSymInvChol(.x, .x$ini, "omegaInv"), "'rxSymInvChol\\(\\)' is deprecated")
    expect_no_warning(rxSymInvChol(.x, .x$ini, "omegaInv"))
    expect_equal(dim(suppressWarnings(rxSymInvChol(.x, .x$ini, "omegaInv"))), c(2L, 2L))
  })

  test_that("rxInv() is not deprecated", {
    assign("warned", character(), envir = rxode2:::.rxSymInvEnv)
    expect_no_warning(rxInv(matrix(c(2, 1, 1, 2), 2)))
  })
})
