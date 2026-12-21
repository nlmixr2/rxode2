rxTest({
  # A cancelled fixed-duration infusion must not hand its rate to the later
  # steady-state stop on the same compartment (rxode2#2753)
  test_that("a cancelled fixed-duration infusion leaves no rate for a later ss stop", {
    mod <- function() {
      ini({
        k <- 0.1
      })
      model({
        d / dt(central) <- -k * central
      })
    }
    .obs <- data.frame(
      id = 1,
      time = seq(0, 36, by = 0.5),
      amt = 0,
      rate = 0,
      dur = 0,
      ss = 0,
      ii = 0,
      evid = 0,
      cmt = "central"
    )
    .d <- function(time, amt, rate = 0, dur = 0, ss = 0, ii = 0, evid = 1) {
      data.frame(
        id = 1,
        time = time,
        amt = amt,
        rate = rate,
        dur = dur,
        ss = ss,
        ii = ii,
        evid = evid,
        cmt = "central"
      )
    }
    .check <- function(doses, ref) {
      .s <- rxSolve(mod, rbind(doses, .obs))
      .r <- rxSolve(mod, rbind(ref, .obs))
      .w <- .s$time >= ref$time[1]
      expect_equal(.s$central[.w], .r$central[.w], tolerance = 1e-5)
    }
    .ssRate <- .d(1, 100, rate = 20, ss = 1, ii = 12)
    .ssDur <- .d(1, 100, dur = 5, ss = 1, ii = 12)
    # cancelled by a steady-state dose
    .check(rbind(.d(0, 300, dur = 4), .ssRate), .ssRate)
    .check(rbind(.d(0, 300, dur = 4, ss = 1, ii = 12), .ssRate), .ssRate)
    .check(rbind(.d(0, 300, dur = 4), .ssDur), .ssDur)
    .check(rbind(.d(0, 300, dur = 4, ss = 1, ii = 12), .ssDur), .ssDur)
    # cancelled by a reset
    .ssRate2 <- .d(1.5, 100, rate = 20, ss = 1, ii = 12)
    .check(rbind(.d(0, 300, dur = 4), .d(1, 0, evid = 3), .ssRate2), .ssRate2)
    .check(
      rbind(.d(0, 300, dur = 4, ss = 1, ii = 12), .d(1, 0, evid = 3), .ssRate2),
      .ssRate2
    )
  })
})
