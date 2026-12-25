rxTest({
  # ss = 3 and ss = 1 records of one time keep the data order, so the later one
  # gives the steady state (#3095)
  .ode <- "cl <- 0.35; v <- 3.3; d/dt(central) <- -cl / v * central; cp <- central / v"
  .models <- list(
    plain = rxode2(.ode),
    lagged = rxode2(paste0("alag(central) <- 0.5; ", .ode)),
    # mtime() re-sorts the records while solving
    mtime = rxode2(paste0("mtime(m1) <- 0.5; ", .ode))
  )
  .dose <- function(ss, amt, rate = 0, ii = 12) {
    data.frame(
      time = c(0, 1, 6),
      evid = c(1, 0, 0),
      amt = c(amt, 0, 0),
      rate = c(rate, 0, 0),
      ss = c(ss, 0, 0),
      ii = c(ii, 0, 0),
      cmt = "central"
    )
  }
  # the two doses at time 0 followed by the observations
  .two <- function(ss, amt, rate = c(0, 0), ii = 12) {
    rbind(
      .dose(ss[1], amt[1], rate[1], ii)[1, ],
      .dose(ss[2], amt[2], rate[2], ii)
    )
  }
  .cp <- function(m, d) {
    .s <- rxSolve(m, d, returnType = "data.frame")
    .s$cp[.s$time %in% c(1, 6)]
  }
  .regimens <- list(
    bolus = list(amt = c(100, 50), rate = c(0, 0), ii = 12),
    infusion = list(amt = c(100, 50), rate = c(20, 20), ii = 12),
    constant = list(amt = c(0, 0), rate = c(20, 10), ii = 0)
  )

  for (.n in names(.models)) {
    for (.r in names(.regimens)) {
      test_that(paste("co-timed ss = 3 records order as ss = 1:", .n, .r), {
        .m <- .models[[.n]]
        .g <- .regimens[[.r]]
        .ss1 <- .cp(.m, .two(c(1, 1), .g$amt, .g$rate, .g$ii))
        # a lagged bolus also keeps the first record's lagged arrival (#2726)
        if (!(.n == "lagged" && .r == "bolus")) {
          expect_equal(.ss1, .cp(.m, .dose(1, .g$amt[2], .g$rate[2], .g$ii)), tolerance = 1e-5)
        }
        for (.ss in list(c(1, 3), c(3, 1), c(3, 3))) {
          expect_equal(
            .cp(.m, .two(.ss, .g$amt, .g$rate, .g$ii)),
            .ss1,
            tolerance = 1e-5,
            info = paste(.ss, collapse = ",")
          )
        }
      })
    }
  }

  test_that("co-timed ss = 1/3 doses pushed by evid_() keep the push order", {
    .last <- .cp(.models$plain, .dose(1, 50))
    for (.ss in list(c(1, 3), c(3, 1))) {
      .push <- rxode2(sprintf(
        paste0(
          "cl <- 0.35; v <- 3.3\n",
          "d/dt(central) <- -cl / v * central\n",
          "cp <- central / v\n",
          "if (t < 1e-8) {\n",
          "  evid_(10, 1, 100, 1, 0, 12, 0, %d)\n",
          "  evid_(10, 1, 50, 1, 0, 12, 0, %d)\n",
          "}"
        ),
        .ss[1],
        .ss[2]
      ))
      .s <- rxSolve(.push, data.frame(time = c(0, 11, 16), amt = 0, evid = 0), returnType = "data.frame")
      expect_equal(.s$cp[-1], .last, tolerance = 1e-5, info = paste(.ss, collapse = ","))
    }
  })
})
