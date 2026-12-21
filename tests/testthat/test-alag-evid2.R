rxTest({
  # alag() moves doses only: a compartment turn-off (evid 2, negative cmt) or
  # turn-on (evid 2, positive cmt) stays at its data time, as in NONMEM (#2275)
  test_that("alag() does not move a turn-off or turn-on (evid 2) of its compartment", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .lag <- function() {
      ini({
        ka <- 0.7
        k <- 0.2
        tlag <- 1.3
      })
      model({
        alag(depot) <- tlag
        d / dt(depot) <- -ka * depot
        d / dt(central) <- ka * depot - k * central
      })
    }
    # the same model with the doses moved by hand
    .noLag <- function() {
      ini({
        ka <- 0.7
        k <- 0.2
      })
      model({
        d / dt(depot) <- -ka * depot
        d / dt(central) <- ka * depot - k * central
      })
    }
    .obs <- seq(0, 14, by = 0.25)
    .ev <- function(doseTime) {
      ev <- rbind(
        data.frame(
          time = c(doseTime, 2.5, 5, doseTime + 7, doseTime + 1.5),
          evid = c(1, 2, 2, 1, 1),
          amt = c(100, 0, 0, 50, 40),
          cmt = c(1, -1, 1, 1, 1)
        ),
        data.frame(time = .obs, evid = 0, amt = 0, cmt = 2)
      )
      ev <- ev[order(ev$time, -ev$evid), ]
      ev$id <- 1L
      ev
    }
    .s <- function(m, ev) {
      rxSolve(m, ev, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    }
    s1 <- .s(.lag, .ev(0))
    s2 <- .s(.noLag, .ev(1.3))
    # the 40 dose at 1.5 lands at 2.8, inside the off window [2.5, 5)
    expect_equal(s1$depot, s2$depot, tolerance = 1e-8)
    expect_equal(s1$central, s2$central, tolerance = 1e-8)
    # off at 2.5 (not 3.8), back on with the lagged dose at 2.8
    expect_true(s1$depot[s1$time == 2.25][1] > 0)
    expect_equal(s1$depot[s1$time == 2.75], 0)
    expect_true(s1$depot[s1$time == 3][1] > 0)
  })
})
