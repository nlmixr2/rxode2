test_that("endpoint compartments follow every linCmt() compartment, peripherals included", {
  .f <- function(two) {
    if (two) {
      function() {
        ini({
          tcl <- 1; tv <- 3; tq <- 0.5; tvp <- 3; tka <- 0
          prop.sd <- 0.1; add.sd <- 0.1
        })
        model({
          cl <- exp(tcl); v <- exp(tv); q <- exp(tq); vp <- exp(tvp); ka <- exp(tka)
          cp <- linCmt()
          d/dt(R) <- cp - R
          Reff <- R
          cp ~ prop(prop.sd)
          Reff ~ add(add.sd)
        })
      }
    } else {
      function() {
        ini({
          tcl <- 1; tv <- 3; tka <- 0
          prop.sd <- 0.1; add.sd <- 0.1
        })
        model({
          cl <- exp(tcl); v <- exp(tv); ka <- exp(tka)
          cp <- linCmt()
          d/dt(R) <- cp - R
          Reff <- R
          cp ~ prop(prop.sd)
          Reff ~ add(add.sd)
        })
      }
    }
  }
  # R, depot, central, [peripheral1], then the endpoints
  expect_equal(.f(FALSE) |> rxode2::rxode2() |> (\(u) u$predDf$cmt)(), c(4L, 5L))
  expect_equal(.f(TRUE) |> rxode2::rxode2() |> (\(u) u$predDf$cmt)(), c(5L, 6L))
  # a pure linCmt() model has no ODE states and keeps its numbering
  .p <- function() {
    ini({
      tcl <- 1; tv <- 3; tq <- 0.5; tvp <- 3; tka <- 0
      add.sd <- 0.1
    })
    model({
      cl <- exp(tcl); v <- exp(tv); q <- exp(tq); vp <- exp(tvp); ka <- exp(tka)
      cp <- linCmt()
      cp ~ add(add.sd)
    })
  }
  expect_equal(.p |> rxode2::rxode2() |> (\(u) u$predDf$cmt)(), 3L)
  # an ODE named depot with an IV linCmt(): depot, central, peripheral1, then cp
  .i <- function() {
    ini({
      tcl <- 1; tv <- 3; tq <- 0.5; tvp <- 3; kd <- 1
      add.sd <- 0.1
    })
    model({
      cl <- exp(tcl); v <- exp(tv); q <- exp(tq); vp <- exp(tvp)
      d/dt(depot) <- -kd * depot
      cp <- linCmt(cl, v, q, vp)
      cp ~ add(add.sd)
    })
  }
  expect_equal(suppressWarnings(.i |> rxode2::rxode2() |> (\(u) u$predDf$cmt)()), 4L)
})

test_that("translated data with an observation on an ODE state that a linCmt() model lists in dvid()", {
  # R is the first state; dvid(5, 1): cp (after R, depot, central, peripheral1) and R itself
  .m <- rxode2::rxode2("
    cl <- 3; v <- 20; q <- 2; vp <- 30; ka <- 1
    cp <- linCmt()
    d/dt(R) <- cp - R
    cmt(cp)
    dvid(5, 1)
  ")
  .d <- data.frame(
    ID = 1L,
    TIME = c(0, 1, 1, 2, 2),
    EVID = c(1L, 0L, 0L, 0L, 0L),
    AMT = c(100, 0, 0, 0, 0),
    # NONMEM order: depot 1, central 2, R 3, peripheral1 4, cp 5
    CMT = c(1L, 5L, 3L, 5L, 3L),
    DV = c(NA, 1, 2, 1, 2)
  )
  .t <- rxode2::etTrans(.d, .m, addCmt = TRUE)
  # the translation numbers the states R, depot, central, peripheral1; the
  # observations stay on cp (5) and R (1), the dose goes to the depot (201)
  .t <- as.data.frame(.t)
  expect_equal(.t$CMT[.t$EVID == 0], c(5L, 1L, 5L, 1L))
  # translating the translated data again must not move the observation on R
  # nor the dose
  .t2 <- as.data.frame(rxode2::etTrans(.t, .m, addCmt = TRUE))
  expect_equal(.t2$CMT[.t2$EVID == 0], c(5L, 1L, 5L, 1L))
  expect_equal(.t2$EVID[.t2$EVID != 0], 201L)
  # in data not translated before an observation on CMT 1 is on the depot
  .d$CMT[3] <- 1L
  expect_error(
    suppressMessages(capture.output(rxode2::etTrans(.d, .m, addCmt = TRUE))),
    "undefined compartment"
  )
})

test_that("translated data keep each observation on its ODE state of a linCmt() model", {
  # A, B, C, depot, central; endpoints A and C
  .m <- rxode2::rxode2("
    cl <- 3; v <- 20; ka <- 1
    cp <- linCmt()
    d/dt(A) <- cp - A
    d/dt(B) <- A - B
    d/dt(C) <- B - C
    dvid(1, 3)
  ")
  .d <- data.frame(
    ID = 1L,
    TIME = c(0, 1, 1),
    EVID = c(1L, 0L, 0L),
    AMT = c(100, 0, 0),
    # NONMEM order: depot 1, central 2, A 3, B 4, C 5
    CMT = c(1L, 3L, 5L),
    DV = c(NA, 1, 2)
  )
  .t <- as.data.frame(rxode2::etTrans(.d, .m, addCmt = TRUE))
  expect_equal(.t$CMT[.t$EVID == 0], c(1L, 3L))
  # read in NONMEM order, C (3) would be A, another endpoint
  .t2 <- as.data.frame(rxode2::etTrans(.t, .m, addCmt = TRUE))
  expect_equal(.t2$CMT[.t2$EVID == 0], c(1L, 3L))
})
