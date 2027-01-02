rxTest({
  test_that("a bare podo() keeps its compartment in a model with sensitivities (#3296)", {
    m <- "
    ka <- exp(tka)
    cl <- exp(tcl) * (1 + podo() / 100)
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - cl * center"
    p <- c(tka = 0.4, tcl = -2)
    e <- et(amt = 100, cmt = "depot") |> et(c(1, 4, 8))
    .solve <- function(x) rxSolve(x, p, e, returnType = "data.frame")

    .plain <- .solve(rxode2(m))
    .sens <- rxode2(m, calcSens = c("tka", "tcl"))
    expect_false(grepl("podo()", rxNorm(.sens), fixed = TRUE))
    .s <- .solve(.sens)
    expect_equal(.s$center, .plain$center, tolerance = 1e-5)
    # cl is written after the sensitivity d/dt() lines
    expect_equal(.s$cl, .plain$cl)
  })

  test_that("transit() before any d/dt() reads the first compartment in symengine (#3296)", {
    .s <- rxS("tr <- transit(2, 1)\nd/dt(depot) <- tr - ka * depot\nd/dt(center) <- ka * depot")
    .b <- .s$tr
    .tr <- rxFromSE(.b)
    expect_true(grepl("podo0(depot)", .tr, fixed = TRUE))
    expect_true(grepl("tlast0(depot)", .tr, fixed = TRUE))
  })
})
