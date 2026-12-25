# translating an already translated table keeps modeled rate/duration pairs (#2188)
rxTest({
  .mod <- function(w, lag = FALSE) {
    .rd <- if (w == "dur") c("dur(a) <- 2", "dur(b) <- exp(lb)") else c("rate(a) <- 30", "rate(b) <- 20 + lb")
    rxode2::rxode2(paste(c(
      "lb <- 0.1", "d/dt(a) <- -0.3*a", "d/dt(b) <- -0.2*b + 0.1*a", .rd,
      if (lag) "alag(a) <- 0.25", "cp <- b/10"), collapse = "\n"))
  }

  # records after one and after two translations, and their solutions
  .same <- function(.m, .d) {
    .t1 <- rxode2::etTrans(.d, .m, checkModeledRateDur = FALSE)
    expect_no_warning(.t2 <- rxode2::etTrans(as.data.frame(.t1), .m, checkModeledRateDur = FALSE))
    .a <- as.data.frame(.t1)
    .b <- as.data.frame(.t2)
    .cols <- intersect(c("ID", "TIME", "EVID", "AMT", "II", "CMT"), names(.a))
    expect_equal(.b[, .cols], .a[, .cols])
    .s <- function(x) {
      rxode2::rxSolve(
        .m,
        events = x,
        atol = 1e-12,
        rtol = 1e-12,
        checkModeledRateDur = FALSE,
        returnType = "data.frame"
      )
    }
    .r0 <- .s(.d)
    expect_equal(.s(.t1)$b, .r0$b, tolerance = 1e-12)
    expect_equal(.s(.t2)$b, .r0$b, tolerance = 1e-12)
    expect_equal(.s(.t2)$a, .r0$a, tolerance = 1e-12)
  }

  .obs <- function(id, t) {
    data.frame(id = id, time = t, evid = 0, amt = 0, rate = 0, cmt = 2, dv = 1, addl = 0, ii = 0, ss = 0)
  }
  .dose <- function(id, t, cmt, amt, rate, addl = 0, ii = 0, ss = 0) {
    data.frame(
      id = id,
      time = t,
      evid = 1,
      amt = amt,
      rate = rate,
      cmt = cmt,
      dv = NA_real_,
      addl = addl,
      ii = ii,
      ss = ss
    )
  }
  .ord <- function(d) d[order(d$id, d$time), ]

  for (.w in c("dur", "rate")) {
    .r <- if (.w == "dur") -2 else -1
    .m <- .mod(.w)
    test_that(paste("#2188: one dose in each of two compartments at one time,", .w), {
      .d <- .ord(rbind(.dose(1, 0, 1, 100, .r), .dose(1, 0, 2, 50, .r), .obs(1, c(0.5, 1, 2, 4, 8))))
      .same(.m, .d)
    })
    test_that(paste("#2188: addl, a later dose and several subjects,", .w), {
      .d <- .ord(rbind(
        .dose(1, 0, 1, 100, .r, addl = 2, ii = 2),
        .dose(1, 0, 2, 50, .r),
        .dose(1, 3, 2, 40, .r),
        .obs(1, c(0.5, 1, 2, 3.5, 5, 8)),
        .dose(2, 0, 1, 80, .r),
        .dose(2, 0, 2, 60, .r, addl = 1, ii = 4),
        .obs(2, c(1, 4, 6, 9))
      ))
      .same(.m, .d)
    })
    test_that(paste("#2188: a fixed rate infusion and a bolus next to it,", .w), {
      .d <- .ord(rbind(
        .dose(1, 0, 1, 100, .r),
        .dose(1, 0, 2, 50, 10),
        .dose(1, 0, 1, 20, 0),
        .dose(1, 0, 2, 5, .r),
        .obs(1, c(1, 2, 6))
      ))
      .same(.m, .d)
    })
    test_that(paste("#2188: steady state,", .w), {
      .d <- .ord(rbind(
        .dose(1, 0, 1, 100, .r, ii = 12, ss = 1),
        .dose(1, 0, 2, 50, .r, ii = 12, ss = 1),
        .obs(1, c(1, 5, 10))
      ))
      .same(.m, .d)
    })
    test_that(paste("#2188: a lag time,", .w), {
      .d <- .ord(rbind(.dose(1, 0, 1, 100, .r), .dose(1, 0, 2, 50, .r), .obs(1, c(0.1, 1, 2, 6))))
      .same(.mod(.w, lag = TRUE), .d)
    })
    test_that(paste("#2188: a lagged steady state,", .w), {
      .d <- .ord(rbind(
        .dose(1, 0, 1, 100, .r, ii = 12, ss = 1),
        .dose(1, 0, 2, 50, .r, ii = 12, ss = 1),
        .obs(1, c(1, 5, 10))
      ))
      .same(.mod(.w, lag = TRUE), .d)
    })
  }

  test_that("#2188: a modeled duration and a modeled rate tied at one time", {
    .m <- rxode2::rxode2(paste(
      c("d/dt(a) <- -0.3*a", "d/dt(b) <- -0.2*b + 0.1*a", "dur(a) <- 2", "rate(b) <- 20", "cp <- b/10"),
      collapse = "\n"
    ))
    .d <- .ord(rbind(
      .dose(1, 0, 1, 100, -2),
      .dose(1, 0, 2, 50, -1),
      .dose(1, 0, 1, 30, -2),
      .obs(1, c(0.5, 1, 2, 4, 8))
    ))
    .same(.m, .d)
  })

  test_that("#2188: a hand-encoded modeled stop sorted before its start is paired", {
    .m <- .mod("dur")
    .ref <- rxode2::rxSolve(
      .m,
      events = .ord(rbind(.dose(1, 0, 1, 100, -2), .obs(1, c(1, 2, 4)))),
      checkModeledRateDur = FALSE,
      returnType = "data.frame"
    )
    .s <- function(d, ...) {
      expect_no_warning(.t <- rxode2::etTrans(d, .m, ...))
      .t <- as.data.frame(.t)
      expect_equal(.t$EVID[1:2], c(80101L, 60101L))
      .r <- rxode2::rxSolve(.m, events = d, ..., returnType = "data.frame")
      expect_equal(.r$a, .ref$a, tolerance = 1e-6)
    }
    # an amt=0 stop sorts first
    .s(data.frame(id = 1, time = c(0, 0, 1, 2, 4), evid = c(80101, 60101, 0, 0, 0), amt = c(100, 0, 0, 0, 0)))
    # amt=0 stops into two compartments both sort ahead of their starts
    .d2 <- data.frame(
      id = 1,
      time = c(0, 0, 0, 0, 1, 2, 4),
      evid = c(80101, 60101, 80201, 60201, 0, 0, 0),
      amt = c(100, 0, 50, 0, 0, 0, 0)
    )
    expect_no_warning(.t2 <- as.data.frame(rxode2::etTrans(.d2, .m)))
    .st <- which(.t2$EVID %in% c(80101L, 80201L))
    expect_equal(.t2$EVID[.st + 1], .t2$EVID[.st] - 20000L)
    .ref2 <- rxode2::rxSolve(
      .m,
      events = .ord(rbind(.dose(1, 0, 1, 100, -2), .dose(1, 0, 2, 50, -2), .obs(1, c(1, 2, 4)))),
      checkModeledRateDur = FALSE,
      returnType = "data.frame"
    )
    expect_equal(rxode2::rxSolve(.m, events = .d2, returnType = "data.frame")$b, .ref2$b, tolerance = 1e-6)
    # with tieOrder="data" the stop listed first stays first
    .s(
      data.frame(id = 1, time = c(0, 0, 1, 2, 4), evid = c(60101, 80101, 0, 0, 0), amt = c(100, 100, 0, 0, 0)),
      tieOrder = "data"
    )
  })

  test_that("#2325: hand-encoded stops listed before their starts pair in evid order", {
    .m <- .mod("dur")
    .d <- data.frame(
      id = 1,
      time = c(0, 0, 0, 0, 1),
      evid = c(60101, 80101, 60101, 80101, 0),
      amt = c(1, 100, 2, 200, 0)
    )
    .t <- as.data.frame(rxode2::etTrans(.d, .m))
    expect_equal(.t$EVID[1:4], c(80101L, 60101L, 80101L, 60101L))
    expect_equal(.t$AMT[1:4], c(100, 1, 200, 2))
  })

  test_that("#2325: an unmatched stop keeps its evid order next to a steady-state start", {
    .m <- .mod("dur")
    .d <- data.frame(id = 1, time = c(0, 0, 1), evid = c(70101, 80109, 0), amt = c(1, 10, 0), ii = c(0, 12, 0))
    .t <- as.data.frame(rxode2::etTrans(.d, .m, keepDosingOnly = TRUE))
    expect_equal(.t$EVID[1:2], c(80109L, 70101L))
  })

  test_that("#2188: bolus and reset records are the identity", {
    .m <- .mod("dur")
    .d <- .ord(rbind(
      .dose(1, 0, 1, 100, 0),
      .dose(1, 0, 2, 50, 0),
      .obs(1, c(1, 2)),
      data.frame(id = 1, time = 3, evid = 3, amt = 0, rate = 0, cmt = 1, dv = NA_real_, addl = 0, ii = 0, ss = 0),
      .dose(1, 5, 1, 10, 0),
      .obs(1, 6)
    ))
    .same(.m, .d)
  })
})

rxTest({
  test_that("a raw dose to a split target at the source's dose time is the user's own, not a copy", {
    .m <- rxode2::rxode2("splitBolus(a, a, b)\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b")
    .d <- data.frame(
      id = 1,
      time = c(0, 0, 1, 2),
      evid = c(1, 1, 0, 0),
      amt = c(100, 30, 0, 0),
      cmt = c("a", "b", "b", "b")
    )
    .s <- rxode2::rxSolve(.m, events = .d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    # a gets 100; b gets the copy of 100 plus its own 30
    expect_equal(.s$a, 100 * exp(-0.3 * c(1, 2)), tolerance = 1e-6)
    expect_equal(.s$b, 130 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
  })

  test_that("a translated split table translated again keeps one copy, also without a CMT column and next to raw rows", {
    .m <- rxode2::rxode2("splitBolus(a, a, b)\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b")
    .d <- data.frame(id = 1, time = c(0, 1), evid = c(1, 0), amt = c(100, 0), cmt = c("a", "b"))
    .t1 <- as.data.frame(rxode2::etTrans(.d, .m))
    .t2 <- as.data.frame(rxode2::etTrans(.t1, .m))
    .dose <- function(x) x[x$EVID >= 100, c("TIME", "EVID", "AMT")]
    expect_equal(.dose(.t2), .dose(.t1), ignore_attr = TRUE)
    # translated rows (with a CMT column) and raw rows dosing the source and the target at one time
    .c1 <- as.data.frame(rxode2::etTrans(.d, .m, addCmt = TRUE))
    .c1 <- .c1[, c("ID", "TIME", "EVID", "AMT", "CMT")]
    .raw <- data.frame(ID = 1, TIME = c(4, 4, 5, 6), EVID = c(1, 1, 0, 0), AMT = c(100, 30, 0, 0), CMT = c(1, 2, 2, 2))
    .s <- rxode2::rxSolve(.m, events = rbind(.c1, .raw), atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    # b: the copy of the first dose, then the copy of the second plus its own 30
    expect_equal(.s$b, c(100 * exp(-0.2), 100 * exp(-0.2 * c(5, 6)) + 130 * exp(-0.2 * c(1, 2))), tolerance = 1e-6)
  })

  # mtime() records are the model's, so a translated table's own are replaced
  .mt <- rxode2::rxode2({
    mtime(t1) <- 2.5
    mtime(t2) <- 5 + lag2
    k <- 0.1
    if (t >= t1) {
      k <- 0.3
    }
    if (t >= t2) {
      k <- 0.05
    }
    d / dt(a) <- -k * a
    cp <- a * wt
  })
  .mtData <- function() {
    .one <- function(i) {
      data.frame(
        id = i,
        time = c(0, 0:8, 9),
        evid = c(1, rep(0, 9), 1),
        amt = c(100, rep(0, 9), 50),
        dv = c(NA, rep(1, 9), NA),
        cmt = 1,
        wt = 1 + i * c(0, 0:8, 9)
      )
    }
    rbind(.one(1), .one(2), data.frame(id = 2, time = 12, evid = 0, amt = 0, dv = 1, cmt = 1, wt = 3))
  }
  .plainTrans <- function(d, m) as.data.frame(lapply(as.data.frame(rxode2::etTrans(d, m)), as.vector))

  test_that("a translated table with mtime() records can be translated again", {
    .t1 <- .plainTrans(.mtData(), .mt)
    expect_equal(sum(.t1$EVID %in% 10:99), 4)
    expect_no_warning(.t2 <- .plainTrans(.t1, .mt))
    expect_equal(.t2, .t1)
    # a translated table's id is a factor, so compare its labels
    .s <- function(d) {
      .r <- rxode2::rxSolve(.mt, c(lag2 = 0.5), d, returnType = "data.frame")
      .r$id <- as.integer(as.character(.r$id))
      .r
    }
    .r0 <- .s(.mtData())
    expect_true(all(c(2.5, 5.5) %in% .r0$time))
    expect_equal(.s(.t1), .r0)
    expect_equal(.s(.t2), .r0)
  })

  test_that("the mtime() records are those of the model that solves", {
    .t1 <- .plainTrans(.mtData(), .mt)
    .none <- rxode2::rxode2({
      d / dt(a) <- -0.1 * a
      cp <- a * wt
    })
    expect_equal(.plainTrans(.t1, .none), .plainTrans(.mtData(), .none))
  })

  test_that("censoring is kept when a translated table has lost its DV", {
    .d <- data.frame(
      id = 1,
      time = 0:4,
      evid = c(1, 0, 0, 0, 0),
      amt = c(100, 0, 0, 0, 0),
      dv = c(NA, 3, 3, 3, 3),
      cens = c(0, 0, 1, 1, -1),
      limit = c(NA, NA, 1, 0, 9),
      wt = 1
    )
    .t1 <- .plainTrans(.d, .mt)
    .noDv <- .t1[, names(.t1) != "DV"]
    expect_no_warning(.t2 <- .plainTrans(.noDv, .mt))
    expect_equal(.t2[, c("TIME", "EVID", "CENS", "LIMIT")], .t1[, c("TIME", "EVID", "CENS", "LIMIT")])
    # a missing DV in a DV column still cannot be censored
    .d$dv[3] <- NA
    expect_warning(.t3 <- .plainTrans(.d, .mt), "censoring missing 'DV'")
    expect_equal(.t3$CENS[.t3$TIME == 2], 0)
  })

  test_that("dropping the constant covariates of a table keeps its infusion pairs", {
    .m <- rxode2::rxode2({
      d / dt(a) <- -0.1 * a * wt
      f(a) <- 0.5
      cp <- a
    })
    .d <- data.frame(
      id = 1,
      time = c(0, 2, 0:20),
      evid = c(1, 1, rep(0, 21)),
      amt = c(100, 30, rep(0, 21)),
      rate = c(10, 10, rep(0, 21)),
      dv = 0,
      wt = 1
    )
    .d <- .d[order(.d$time, -.d$evid), ]
    .all <- rxode2::etTrans(.d, .m, allTimeVar = TRUE)
    .one <- rxode2::etTrans(.d, .m)
    .drop <- rxode2::etTrans(.all, .m)
    expect_false(is.null(attr(.one, "rxInfPair")))
    expect_equal(names(.drop), names(.one))
    for (.a in setdiff(names(attributes(.one)), "class")) {
      expect_equal(attr(.drop, .a), attr(.one, .a), info = .a)
    }
    .cp <- function(ev) as.data.frame(rxode2::rxSolve(.m, ev))$cp
    expect_equal(.cp(.all), .cp(.d))
  })

  test_that("a dose with a missing amount is still an error", {
    .d <- .mtData()
    .d$amt[1] <- NA
    expect_error(rxode2::etTrans(.d, .mt), "'amt' value NA")
    # and so is another event with an mtime() record's number: those are at time 0
    .d <- .mtData()
    .d$evid[11] <- 99
    .d$amt[11] <- NA
    expect_error(rxode2::etTrans(.d, .mt), "'amt' value NA")
  })
})
