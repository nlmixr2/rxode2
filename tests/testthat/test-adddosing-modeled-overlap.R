rxTest({
  test_that("addDosing keeps the doses given while a modeled infusion runs (#3064)", {
    m <- rxode2("
      dur(cen) <- 4
      dur(c2) <- 3
      d/dt(cen) <- -0.1*cen
      d/dt(c2) <- -0.1*c2
    ")
    d <- data.frame(
      time = c(0, 2, 4, 12), evid = c(0, 1, 1, 0), amt = c(0, 100, 50, 0),
      cmt = c(1, 2, 1, 1), rate = c(0, -2, -2, 0)
    )
    for (add in list(TRUE, NA)) {
      s <- rxSolve(m, NULL, d, addDosing = add, returnType = "data.frame")
      expect_equal(s$time[s$evid != 0], c(2, 4))
      expect_equal(s$amt[s$evid != 0], c(100, 50))
    }
    s <- rxSolve(m, NULL, d, addDosing = TRUE, subsetNonmem = FALSE, returnType = "data.frame")
    expect_equal(s$amt[which(s$amt > 0)], c(100, 50))
  })
})
