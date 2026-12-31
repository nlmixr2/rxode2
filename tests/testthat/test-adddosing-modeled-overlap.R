rxTest({
  test_that("addDosing keeps the doses given while a modeled infusion runs (#3064)", {
    m <- rxode2("
      dur(cen) <- 4
      dur(c2) <- 3
      d/dt(cen) <- -0.1*cen
      d/dt(c2) <- -0.1*c2
    ")
    d <- data.frame(
      time = c(0, 2, 4, 12),
      evid = c(0, 1, 1, 0),
      amt = c(0, 100, 50, 0),
      cmt = c(1, 2, 1, 1),
      rate = c(0, -2, -2, 0)
    )
    for (args in list(list(TRUE, TRUE), list(TRUE, FALSE), list(NA, TRUE))) {
      s <- rxSolve(m, NULL, d, addDosing = args[[1]], subsetNonmem = args[[2]], returnType = "data.frame")
      i <- which(s$amt > 0)
      expect_equal(s$time[i], c(2, 4))
      expect_equal(s$amt[i], c(100, 50))
    }
  })
})
