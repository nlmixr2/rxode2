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
})
