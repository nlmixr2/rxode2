rxTest({
  # the solve re-reads a modeled dur()/rate() at each later data record
  # (durAtDoseTime = FALSE, rateAtDoseTime = FALSE); every adjoint driver
  # re-reads it in its primal and differentiates each re-read (rxode2#2085)
  test_that("the rk4s-family adjoint differentiates a re-read modeled dur()", {
    skip_on_cran()
    .md <- paste0(.rrB, "dur(depot)=D1*(newind <= 1) + D2*(newind > 1)")
    .rrExpectRich(.md, c("ka", "cl", "D1", "D2"), .rrEvDur)
    # a duration that moves with time, read at an observation inside the infusion
    .ev <- et(et(amt = 100, cmt = "depot", rate = -2), c(0.5, 1, 1.5, 2, 5, 7))
    .mt <- paste0(.rrB, "dur(depot)=D1*exp(-b*t)")
    .rrExpectRich(.mt, c("ka", "cl", "D1", "b"), .ev)
    # with a modeled bioavailability
    .rrExpectRich(paste0(.mt, "\nf(depot)=fd"), c("ka", "D1", "b", "fd"), .ev)
    # a new duration that ends the infusion before the record stops it there
    .rrExpectRich(
      paste0(.rrB, "dur(depot)=D1*exp(-3*b*t)"),
      c("ka", "D1", "b"),
      .ev,
      c("dop853s", "liblsodaadj", "cvodesadj")
    )
    # read from the next data record (nonmem = TRUE)
    .rrExpectRich(
      .mt,
      c("ka", "D1", "b"),
      .ev,
      c("dop853s", "liblsodaadj", "cvodesadj"),
      nonmem = TRUE,
      durAtDoseTime = FALSE
    )
    # two infusions
    .ev2 <- et(amt = 100, cmt = "depot", rate = -2) |>
      et(time = 1, amt = 50, cmt = "depot", rate = -2) |>
      et(c(0.5, 1.5, 2, 4.5, 7))
    .rrExpectRich(.mt, c("ka", "D1", "b"), .ev2, c("dop853s", "liblsodaadj", "cvodesadj"))
  })

  test_that("a re-read that keeps the value but not its derivative is differentiated", {
    skip_on_cran()
    .ev <- et(et(amt = 100, cmt = "depot", rate = -2), c(0.5, 1, 1.5, 2, 5, 7))
    # b = 0.2: the duration is D1 at every record, its b derivative is not 0 after the dose
    .rrExpectRich(paste0(.rrB, "dur(depot)=(D1-0.1)*exp(-(b-0.2)*t)"), c("ka", "D1", "b"), .ev)
    # D2 = 2.5: the duration read later equals the dose's but moves with D2
    .rrExpectRich(
      paste0(.rrB, "dur(depot)=D1*(newind <= 1) + (D1 + D2 - 2.5)*(newind > 1)"),
      c("ka", "D1", "D2"),
      .rrEvDur
    )
    .ev <- et(et(amt = 100, cmt = "depot", rate = -1), c(0.5, 1, 1.5, 2, 5, 7))
    .rrExpectRich(paste0(.rrB, "rate(depot)=R1*exp(-(b-0.2)*t)"), c("ka", "R1", "b"), .ev)
  })

  test_that("the rk4s-family adjoint differentiates a re-read modeled rate()", {
    skip_on_cran()
    .ev <- et(et(amt = 100, cmt = "depot", rate = -1), c(0.5, 1, 1.5, 2, 5, 7))
    .mr <- paste0(.rrB, "rate(depot)=R1*exp(-b*t)")
    .rrExpectRich(.mr, c("ka", "cl", "R1", "b"), .ev)
    .rrExpectRich(paste0(.mr, "\nf(depot)=fd"), c("ka", "R1", "b", "fd"), .ev, c("dop853s", "liblsodaadj", "cvodesadj"))
  })

  test_that("the rk4s-family adjoint differentiates a dur() read from a time-varying covariate", {
    skip_on_cran()
    .m <- "d/dt(center)=-(cl/v)*center\ndur(center)=D1*(1+0.2*WT)"
    .d <- data.frame(
      id = 1,
      time = c(0, 0.5, 1, 1.5, 2, 5),
      amt = c(100, 0, 0, 0, 0, 0),
      rate = c(-2, 0, 0, 0, 0, 0),
      evid = c(1, 0, 0, 0, 0, 0),
      cmt = 1,
      WT = c(1, 2, 3, 1, 1, 1)
    )
    .rrExpectRich(.m, c("cl", "D1"), .d, c("dop853s", "liblsodaadj", "cvodesadj"))
  })

  test_that("abs follows the re-read primal of a dur()/rate() the sensitivity parameters do not reach", {
    skip_on_cran()
    .ev <- et(et(amt = 100, cmt = "depot", rate = -2), c(0.5, 1, 1.5, 2, 5, 7))
    .rrExpectRich(paste0(.rrB, "dur(depot)=D1*exp(-b*t)"), c("ka", "cl"), .ev, "abs")
    .ev <- et(et(amt = 100, cmt = "depot", rate = -1), c(0.5, 1, 1.5, 2, 5, 7))
    .rrExpectRich(paste0(.rrB, "rate(depot)=R1*exp(-b*t)"), c("ka", "cl"), .ev, "abs")
  })
})
