rxTest({
  # Event sensitivities of a modeled dur() where f() is exactly 0 (#2912).  The
  # model is linear in f(), so each derivative with one fp in it is the same at
  # fp = 0 as at fp = 1, and those without fp are 0 at fp = 0.
  .txt <- function(lag) {
    paste(
      c(
        "f(depot) <- fp",
        "dur(depot) <- q",
        if (lag) "alag(depot) <- tl",
        "d/dt(depot) <- -ka*depot",
        "d/dt(cen) <- ka*depot - k*cen"
      ),
      collapse = "\n"
    )
  }
  .obs <- c(0.32, 1.71, 3.31, 9, 14)
  .ev <- function(ss, amt = 100, extra = NULL) {
    .d <- data.frame(time = 0, evid = 1, amt = amt, rate = -2, ii = if (ss > 0) 12 else 0, ss = ss, cmt = "depot")
    if (ss == 2) {
      .d <- rbind(data.frame(time = -3, evid = 1, amt = 50, rate = -2, ii = 0, ss = 0, cmt = "depot"), .d)
    }
    .o <- data.frame(time = .obs, evid = 0, amt = 0, rate = 0, ii = 0, ss = 0, cmt = "cen")
    .d <- rbind(.d, extra, .o)
    .d[order(.d$time), ]
  }
  .extra <- function(evid, amt = 0, rate = 0, ii = 0, ss = 0, cmt = "depot") {
    data.frame(time = 1, evid = evid, amt = amt, rate = rate, ii = ii, ss = ss, cmt = cmt)
  }
  .p <- c(ka = 1.3, k = 0.2, tl = 0.7)
  .solve <- function(m, e, fp, q) {
    as.data.frame(rxSolve(
      m,
      c(.p, q = q, fp = fp),
      e,
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12,
      maxSS = 5000,
      returnType = "data.frame"
    ))
  }
  .check <- function(m, e, q, info) {
    .a <- .solve(m, e, 0, q)
    .b <- .solve(m, e, 1, q)
    .n <- grep("^rx__sens_", names(.a), value = TRUE)
    .nf <- lengths(regmatches(.n, gregexpr("_BY_fp", .n)))
    expect_true(any(.nf == 1))
    for (.v in .n[.nf == 1]) {
      expect_equal(.a[[.v]], .b[[.v]], tolerance = 1e-7, info = paste(info, .v))
    }
    for (.v in .n[.nf != 1]) {
      expect_lt(max(abs(.a[[.v]])), 1e-6)
    }
  }

  test_that("modeled dur() at f() = 0: first and second order, one dose and steady state (#2912)", {
    for (lag in c(FALSE, TRUE)) {
      .cs <- c("fp", "q", "ka", if (lag) "tl")
      m <- rxode2(.txt(lag), calcSens = .cs, calcSens2 = .cs, eventSens = "jump")
      for (ss in 0:2) {
        # shorter and longer than ii
        for (q in if (ss == 0) 2 else c(2, 15)) {
          .check(m, .ev(ss), q, paste("lag", lag, "ss", ss, "q", q))
        }
      }
    }
  })

  test_that("a reset, a dose or an off compartment while it runs at f() = 0", {
    .cs <- c("fp", "q")
    m <- rxode2(.txt(FALSE), calcSens = .cs, calcSens2 = .cs, eventSens = "jump")
    .extras <- list(
      reset = .extra(3),
      resetDose = .extra(4, 30, -2),
      dose = .extra(1, 30, -2),
      ss1 = .extra(1, 30, -2, 12, 1),
      ss2 = .extra(1, 30, -2, 12, 2),
      off = .extra(2, cmt = "-depot"),
      replace = .extra(5, 0),
      multiply = .extra(6, 0.5)
    )
    for (.n in names(.extras)) {
      for (ss in 0:1) {
        .e <- .extras[[.n]]
        # f() scales a replacement value or a factor too: keep the check linear in f()
        if (.n == "multiply") {
          .e$cmt <- "cen"
        }
        for (q in c(2, 15)) {
          .check(m, .ev(ss, extra = .e), q, paste(.n, "ss", ss, "q", q))
        }
      }
    }
  })

  test_that("a reset while a data duration runs at f() = 0", {
    .txt2 <- "f(depot) <- fp\nd/dt(depot) <- -ka*depot\nd/dt(cen) <- ka*depot - k*cen"
    m <- rxode2(.txt2, calcSens = c("fp", "ka"), calcSens2 = c("fp", "ka"), eventSens = "jump")
    for (.e in list(.extra(3), .extra(2, cmt = "-depot"))) {
      .e <- .ev(0, extra = .e)
      .e$dur <- ifelse(.e$rate == -2, 2, 0)
      .e$rate <- NULL
      .check(m, .e, 2, paste("data duration, evid", .e$evid[.e$time == 1]))
    }
  })

  test_that("modeled dur() at f() = 0: third order (#2912)", {
    .cs <- c("fp", "q", "tl")
    m <- rxode2(.txt(TRUE), calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs, eventSens = "jump")
    .check(m, .ev(0), 2, "third order")
    .check(m, .ev(1), 2, "third order, ss = 1")
  })
})
