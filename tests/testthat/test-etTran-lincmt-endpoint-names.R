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

  # a 2-compartment oral model: endpoints cp, cq are 3, 4 in numbered data, the 4th and 5th compartments
  two <- function(extra = "") {
    f <- eval(parse(
      text = paste0(
        "function() {
      ini({ tka <- 0.45; tcl <- 1; tv <- 3.45; tq <- 0; tvp <- 3; a <- 0.7; b <- 0.7 })
      model({ ka <- exp(tka); cl <- exp(tcl); v <- exp(tv); q <- exp(tq); vp <- exp(tvp)
        ",
        extra,
        "
        cp <- linCmt(); cq <- cp / 2
        cp ~ add(a); cq ~ add(b) })
    }"
      )
    ))
    suppressMessages(rxode2(f))$simulationModel
  }
  same <- function(mod, named, numbered) {
    d <- function(cmt) cbind(named, cmt = cmt)[, c(setdiff(names(named), "cmt"), "cmt")]
    .a <- suppressWarnings(etTrans(d(named$cmt), mod))
    .b <- suppressWarnings(etTrans(d(numbered), mod))
    expect_equal(as.list(as.data.frame(.a)), as.list(as.data.frame(.b)))
  }

  test_that("named endpoints on records the row loop reads as observations or EVID 2", {
    mod <- two()
    d <- data.frame(id = 1, time = c(0, 1, 2), amt = c(100, 0, 0), dv = c(NA, 2, 1), cmt = c("depot", "cq", "cp"))
    # a missing EVID without dose information
    same(mod, cbind(d, evid = c(1, NA, 0)), c(1, 4, 3))
    # MDV for EVID, with an amount beside the observation
    .d <- d
    .d$amt[2] <- 50
    same(mod, cbind(.d, mdv = c(1, 0, 0)), c(1, 4, 3))
    # EVID 2 and a missing observation
    same(mod, cbind(d, evid = c(1, 2, 0)), c(1, 4, 3))
    same(mod, cbind(d, mdv = c(1, 1, 0)), c(1, 4, 3))
    # a dvid column that names them
    .d <- d[, c("id", "time", "amt", "dv")]
    .d$evid <- c(1, 0, 0)
    expect_equal(
      etTrans(cbind(.d, dvid = c("cp", "cq", "cp")), mod)$CMT,
      etTrans(cbind(.d, dvid = c(1, 2, 1)), mod)$CMT
    )
  })

  test_that("a dose that the row loop reads from an EVID 0 record, or a reset, is not renumbered", {
    mod <- two()
    # no DV and an amount: a dose, which an endpoint name ignores (number 4 is not a dose into `cq`)
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2),
      amt = c(100, 50, 0),
      evid = c(1, 0, 0),
      dv = c(NA, NA, 1),
      cmt = c("depot", "cp", "cp")
    )
    .e <- suppressWarnings(etTrans(d, mod))
    .one <- suppressWarnings(etTrans(d[-2, ], mod))
    expect_equal(.e$CMT[.e$EVID != 0 & .e$AMT %in% 50], 4L)
    .s <- function(d) suppressWarnings(rxSolve(mod, d, returnType = "data.frame"))
    .x <- .s(d)
    expect_equal(.x$cp[.x$time == 2], .s(d[-2, ])$cp)
    # a reset
    d$evid <- c(1, 3, 0)
    d$amt <- c(100, 0, 0)
    expect_equal(etTrans(d, mod)$CMT[2], 4L)
  })

  test_that("another cmt() in the model does not stop the endpoints from being found by name", {
    mod <- two("cmt(eff)")
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2),
      amt = c(100, 0, 0),
      evid = c(1, 0, 0),
      dv = c(NA, 2, 1),
      cmt = c("depot", "cq", "cp")
    )
    same(mod, d, c(1, 4, 3))
    .n <- rxSparseRich(etTrans(d, mod))$endpoint
    expect_equal(sort(as.character(.n$endpoint)), c("cp", "cq"))
  })

  test_that("with sensitivities the endpoints are named at the numbers their observations carry", {
    mod <- rxode2("cp = linCmt(cl, v, q, vp, ka)\ncq = cp/2\ncmt(cp)\ncmt(cq)\ndvid(3,4)",
                  calcSens = c("cl", "v"))
    d <- data.frame(
      id = 1,
      time = c(0, 1, 2),
      amt = c(100, 0, 0),
      evid = c(1, 0, 0),
      dv = c(NA, 2, 1),
      cmt = c("depot", "cq", "cp")
    )
    same(mod, d, c(1, 4, 3))
    for (.cmt in list(d$cmt, c(1, 4, 3))) {
      d$cmt <- .cmt
      .n <- rxSparseRich(etTrans(d, mod))$endpoint
      expect_equal(sort(as.character(.n$endpoint)), c("cp", "cq"))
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
