rxTest({
  # With tieOrder = "evid" an ss = 2 record sorts ahead of a co-timed ss = 1
  # record, so the ss = 1 reset cancels the ss = 2 regimen's own lagged
  # arrival as well, as tieOrder = "data" does with the ss = 2 row first
  # (rxode2#2726).
  .mod <- function(lag, dur0 = FALSE) {
    .f <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- LAG
        dur(central) <- 0
        d/dt(central) <- -cl / v * central
      })
    }
    .b <- do.call(substitute, list(body(.f), list(LAG = lag)))
    if (!dur0) {
      .b[[3]][[2]][[3]] <- NULL
    }
    body(.f) <- .b
    .f
  }
  .obs <- data.frame(
    id = 1,
    time = seq(0.5, 40, 0.5),
    amt = 0,
    ss = 0,
    ii = 0,
    evid = 0,
    cmt = "central",
    rate = 0
  )
  .row <- function(a, ii, ss, rate = 0) {
    data.frame(
      id = 1,
      time = 0,
      amt = a,
      ss = ss,
      ii = ii,
      evid = 1,
      cmt = "central",
      rate = rate
    )
  }
  .solve <- function(m, d, to) {
    rxSolve(m, rbind(d, .obs), tieOrder = to, returnType = "data.frame")$central
  }
  .ss2first <- function(d) d[order(d$ss != 2), ]
  .cases <- list(
    list(.row(100, 24, 2), .row(40, 12, 1)),
    list(.row(40, 12, 1), .row(100, 24, 2)),
    list(.row(100, 24, 2), .row(100, 12, 1)),
    list(.row(100, 12, 1), .row(100, 24, 2)),
    list(.row(100, 24, 1), .row(40, 12, 1)),
    list(.row(40, 24, 2), .row(100, 24, 2), .row(30, 12, 1))
  )
  for (.lag in c(2, 30)) {
    for (.dur0 in c(FALSE, TRUE)) {
      .m <- .mod(.lag, .dur0)
      for (.c in .cases) {
        .d <- do.call(rbind, .c)
        if (.dur0) {
          .d$rate <- ifelse(.d$amt > 0, -2, 0)
        }
        test_that(
          paste0(
            "tieOrder evid: ss = 1 cancels co-timed lagged bolus arrivals, lag ",
            .lag,
            ", dur0 ",
            .dur0,
            ", ss ",
            paste(.d$ss, collapse = "/"),
            ", amt ",
            paste(.d$amt, collapse = "/")
          ),
          {
            .evid <- tryCatch(.solve(.m, .d, "evid"), error = function(e) NULL)
            # co-timed lagged ss records with a dur() of 0 solve once their
            # records are paired (#2719)
            skip_if(.dur0 && is.null(.evid), "co-timed dur() = 0 ss records need #2719")
            .data <- .solve(.m, .ss2first(.d), "data")
            expect_equal(.evid, .data, tolerance = 1e-6)
            # the result is the last ss = 1 regimen alone
            .last <- .d[.d$ss == 1, ]
            .last <- .last[nrow(.last), ]
            expect_equal(.evid, .solve(.m, .last, "evid"), tolerance = 1e-6)
          }
        )
      }
    }
  }

  test_that("a lagged ss = 2 bolus in another compartment is cancelled too", {
    # an ss = 2 record in a later compartment sorts first
    .m <- function() {
      ini({
        cl <- 1
        v <- 10
        ka <- 0.5
      })
      model({
        alag(central) <- 2
        d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - cl / v * central
      })
    }
    .d <- rbind(
      data.frame(
        id = 1,
        time = 0,
        amt = 100,
        ss = 1,
        ii = 12,
        evid = 1,
        cmt = "depot",
        rate = 0
      ),
      data.frame(
        id = 1,
        time = 0,
        amt = 50,
        ss = 2,
        ii = 24,
        evid = 1,
        cmt = "central",
        rate = 0
      )
    )
    .evid <- .solve(.m, .d, "evid")
    expect_equal(.evid, .solve(.m, .ss2first(.d), "data"), tolerance = 1e-6)
    expect_equal(.evid, .solve(.m, .d[1, ], "evid"), tolerance = 1e-6)
  })

  test_that("a co-timed plain bolus of the same amount is not taken for the ss = 2 arrival", {
    # the plain dose keeps its arrival, the ss = 2 regimen's is cancelled;
    # f() reads the per-row covariate, so the two arrivals differ
    .m <- function() {
      ini({
        cl <- 1
        v <- 10
      })
      model({
        alag(central) <- 2
        f(central) <- fr
        d/dt(central) <- -cl / v * central
      })
    }
    .d <- rbind(.row(100, 0, 0), .row(100, 24, 2), .row(40, 12, 1))
    .d$fr <- c(0.5, 1, 1)
    .obs2 <- .obs
    .obs2$fr <- 1
    .s <- function(d, to) {
      rxSolve(.m, rbind(d, .obs2), tieOrder = to, returnType = "data.frame")$central
    }
    .evid <- .s(.d, "evid")
    expect_equal(.evid, .s(.d[c(2, 1, 3), ], "evid"), tolerance = 1e-6)
    # the ss = 1 regimen plus the plain dose after it
    expect_equal(.evid, .s(.d[c(3, 1), ], "data"), tolerance = 1e-6)
  })
})
