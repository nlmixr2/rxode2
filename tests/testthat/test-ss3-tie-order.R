rxTest({
  # ss = 3 and ss = 1 records of one time keep the data order, so the later one
  # gives the steady state (#3095)
  .ode <- "cl <- 0.35; v <- 3.3; d/dt(central) <- -cl / v * central; cp <- central / v"
  .variants <- function(ode) {
    list(
      plain = rxode2(ode),
      lagged = rxode2(paste0("alag(central) <- 0.5; ", ode)),
      # mtime() re-sorts the records while solving
      mtime = rxode2(paste0("mtime(m1) <- 0.5; ", ode))
    )
  }
  .models <- .variants(.ode)
  .modeled <- .variants(paste("rate(central) <- 20; dur(central) <- 3;", .ode))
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
    constant = list(amt = c(0, 0), rate = c(20, 10), ii = 0),
    modeledRate = list(amt = c(100, 50), rate = c(-1, -1), ii = 12),
    modeledDur = list(amt = c(100, 50), rate = c(-2, -2), ii = 12)
  )

  for (.n in names(.models)) {
    for (.r in names(.regimens)) {
      test_that(paste("co-timed ss = 3 records order as ss = 1:", .n, .r), {
        .set <- if (startsWith(.r, "modeled")) .modeled else .models
        .m <- .set[[.n]]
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

  # classic evids with no rxDoseRow link: twins that sort together are ranked
  # together, whichever of them is ss = 3
  test_that("hand-encoded lagged ss = 1/3 twins keep their own infusion stops", {
    .row <- function(time, evid, amt, ii = 0) {
      data.frame(time = time, evid = evid, amt = amt, ii = ii, cmt = "central")
    }
    # a rate of 20 for stop hours behind the ss record with code ss
    .h <- function(ss, stop) {
      rbind(
        .row(0, 10100 + ss, 20, 24),
        .row(0, 10108, -20, 24),
        .row(0, 10101, 20),
        .row(stop, 10101, -20)
      )
    }
    .solve <- function(a, b) {
      .d <- rbind(.h(a, 2), .h(b, 5), .row(c(1, 6, 12), 0, 0))
      .cp(.models$lagged, .d[order(.d$time > 0), ])
    }
    .ss1 <- .solve(9, 9)
    for (.ss in list(c(9, 12), c(12, 9), c(12, 12))) {
      expect_equal(.solve(.ss[1], .ss[2]), .ss1, tolerance = 1e-5, info = paste(.ss, collapse = ","))
    }
  })

  # classic codes reach the sorts of et(), date/time data and the modeled-stop
  # re-pairing without an 'ss' column
  test_that("et() keeps the order of co-timed classic ss = 3 and ss = 1 codes", {
    for (.evid in list(c(110, 111), c(111, 110))) {
      .first <- .evid[1]
      .second <- .evid[2]
      .e <- et(time = 0, evid = .first, amt = 100, ii = 12) |>
        et(time = 0, evid = .second, amt = 50, ii = 12) |>
        et(c(1, 6))
      expect_equal(.e$amt[!is.na(.e$amt)], c(100, 50))
    }
  })

  test_that("date/time data keeps the order of co-timed classic ss = 3 and ss = 1 codes", {
    for (.evid in list(c(110, 111), c(111, 110))) {
      .d <- data.frame(
        ID = 1,
        DATE = "01-01-2020",
        TIME = c("08:00", "08:00", "09:00"),
        EVID = c(.evid, 0),
        AMT = c(100, 50, 0),
        II = c(12, 12, 0),
        CMT = 1
      )
      expect_equal(.convertExtra(.d, tieOrder = "evid")$AMT, c(100, 50, 0))
    }
  })

  test_that("hand-encoded modeled stops pair with their own ss = 3 start", {
    .pairs <- function(ss) {
      .d <- data.frame(
        time = 0,
        evid = c(90100 + ss[1], 90100 + ss[2], 70100 + ss[1], 70100 + ss[2], 0),
        amt = c(100, 50, 100, 50, 0),
        ii = c(12, 12, 12, 12, 0),
        cmt = 1
      )
      .t <- etTrans(.d, .modeled$plain)
      .t$AMT[!is.na(.t$AMT)]
    }
    for (.ss in list(c(10, 11), c(11, 10), c(11, 11))) {
      expect_equal(.pairs(.ss), .pairs(c(10, 10)), info = paste(.ss, collapse = ","))
    }
  })
})
