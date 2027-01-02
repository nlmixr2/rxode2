rxTest({
  test_that("linCmt() with peripherals: data naming the endpoints read as numbered data (rxode2 #3288)", {
    m <- function() {
      ini({
        tka <- 0.45; tcl <- 1; tv <- 3.45; tq <- 0; tvp <- 3; tq2 <- 0; tvp2 <- 2
        a <- 0.7; b <- 0.7; c <- 0.7
      })
      model({
        ka <- exp(tka); cl <- exp(tcl); v <- exp(tv)
        q <- exp(tq); vp <- exp(tvp); q2 <- exp(tq2); vp2 <- exp(tvp2)
        cp <- linCmt()
        cq <- cp / 2
        cr <- cp / 3
        cq ~ add(b)
        cp ~ add(a)
        cr ~ add(c)
      })
    }
    u <- rxode2(m)
    # the endpoints are numbered 3, 4, 5: depot and central, without the peripherals
    expect_equal(u$predDf$cond, c("cq", "cp", "cr"))
    expect_equal(u$predDf$cmt, 3:5)
    d <- function(cmt) {
      data.frame(id = 1, time = c(0, 0.5, 1, 1, 1), amt = c(100, 50, 0, 0, 0), evid = c(1, 1, 0, 0, 0), cmt = cmt)
    }
    names <- c("depot", "central", "cq", "cp", "cr")
    for (.cmt in list(names, factor(names))) {
      e <- etTrans(d(.cmt), u$simulationModel)
      expect_equal(e$CMT[e$EVID == 0], 3:5)
      .k <- c("time", "cp", "cq", "cr")
      expect_equal(as.data.frame(rxSolve(u, d(.cmt)))[, .k], as.data.frame(rxSolve(u, d(c(1, 2, 3, 4, 5))))[, .k])
    }
    # a single named endpoint gets its own number (it was read as the next endpoint's)
    e <- etTrans(d(c("depot", "central", "cp", "cp", "cp")), u$simulationModel)
    expect_equal(e$CMT[e$EVID == 0], c(4L, 4L, 4L))
    # a dose into a peripheral compartment by name stays there
    e <- etTrans(d(c("peripheral1", "central", "cq", "cp", "cr")), u$simulationModel)
    expect_equal(e$CMT[e$EVID != 0], c(3L, 2L))
    # a dose that names an endpoint is still ignored with a warning, not put into a peripheral compartment
    .dose <- function(d) {
      expect_warning(.r <- rxSolve(u, d, returnType = "data.frame"), "ignored")
      expect_equal(.r$cp, c(0, 0))
    }
    .one <- data.frame(id = 1, time = c(0, 1, 2), amt = c(100, 0, 0), cmt = c("cq", "cp", "cr"))
    .dose(.one)
    .dose(cbind(.one, evid = c(1, 0, 0)))
    .dose(cbind(.one, mdv = c(1, 0, 0)))
    # the observed endpoints have their own names, for named and for numbered data
    for (.cmt in list(names, 1:5)) {
      .n <- rxSparseRich(etTrans(d(.cmt), u$simulationModel))$endpoint
      expect_equal(as.character(.n$endpoint), c("cq", "cp", "cr"))
      expect_equal(.n$cmt, 3:5)
    }
  })

  test_that("a model that numbers its compartments by position keeps them", {
    mod <- rxode2({
      cp <- linCmt(ka, cl, v, q, vp)
      cmt(cq)
      cmt(cr)
    })
    e <- etTrans(
      data.frame(id = 1, time = c(0, 1, 1), amt = c(100, 0, 0), evid = c(1, 0, 0), cmt = c("depot", "cq", "cr")),
      mod
    )
    expect_equal(e$CMT[e$EVID == 0], c(4L, 5L))
  })
})
