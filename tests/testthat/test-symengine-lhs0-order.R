rxTest({
  test_that("rxS(doConst = FALSE) keeps a constant after a non-constant in place (#2150)", {
    s <- rxS("z = a*2\nz = 3", doConst = FALSE)
    expect_equal(unname(s$..lhs0), "z=3")
    expect_equal(s$..lhs, "z=3")
    s <- rxS("z = a*2\nw = z\nz = 3\nz = b\nz = 5", doConst = FALSE)
    expect_equal(unname(s$..lhs0), "z=5")
    expect_equal(s$..lhs, c("w=2*a", "z=5"))
    # a constant first stays only in ..lhs0
    s <- rxS("z = 3\ny = z*a", doConst = FALSE)
    expect_equal(unname(s$..lhs0), "z=3")
    expect_equal(s$..lhs, "y=a*z")
  })

  test_that("calcSens/calcJac models keep a reassigned constant as the final value (#2150)", {
    m <- rxode2({
      ka <- 0.5
      z <- ka * 2
      z <- 3
      d/dt(depot) <- -ka * depot
    })
    e <- et(amt = 10) |> et(1:3)
    expect_equal(rxSolve(rxode2(m, calcSens = TRUE), e)$z, rep(3, 3))
    expect_equal(rxSolve(rxode2(m, calcJac = TRUE), e)$z, rep(3, 3))
  })
})
