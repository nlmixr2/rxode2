rxTest({
  test_that("a translated table with many co-timed doses is not split again", {
    od <- "d/dt(depot) = -0.5 * depot\nd/dt(central) = -0.3 * central\n"
    for (dir in c("splitBolus", "splitInfusion")) {
      m <- rxode2(paste0(od, dir, "(depot, depot, central)"))
      ev <- data.frame(
        id = 1,
        time = c(rep(0, 5), 1, 2),
        amt = c(100, 40, 30, 20, 10, 0, 0),
        rate = if (dir == "splitInfusion") c(rep(200, 5), 0, 0) else 0,
        evid = c(rep(1, 5), 0, 0),
        cmt = "depot"
      )
      once <- etTrans(ev, m, addCmt = TRUE)
      twice <- etTrans(as.data.frame(once), m, addCmt = TRUE)
      expect_equal(sum(twice$EVID >= 100), sum(once$EVID >= 100))
      expect_equal(
        rxSolve(m, as.data.frame(once), returnType = "data.frame")$central,
        rxSolve(m, ev, returnType = "data.frame")$central,
        tolerance = 1e-6
      )
      # also without the column that says which doses were split
      d <- as.data.frame(once)
      d$.rxAdded <- NULL
      expect_equal(sum(etTrans(d, m, addCmt = TRUE)$EVID >= 100), sum(once$EVID >= 100))
      expect_equal(
        rxSolve(m, d, returnType = "data.frame")$central,
        rxSolve(m, ev, returnType = "data.frame")$central,
        tolerance = 1e-6
      )
    }
  })
})
