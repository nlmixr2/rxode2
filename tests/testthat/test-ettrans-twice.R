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

  test_that("a translated split table is not split again when other doses' records tie with its copies", {
    .dose <- function(x) {
      x <- as.data.frame(x)
      x <- x[x$EVID >= 100, c("TIME", "EVID", "AMT")]
      x[order(x$TIME, x$EVID, x$AMT), ]
    }
    .twice <- function(m, d) {
      .t1 <- rxode2::etTrans(d, m, addCmt = TRUE)
      .t2 <- rxode2::etTrans(as.data.frame(.t1), m, addCmt = TRUE)
      expect_equal(.dose(.t2), .dose(.t1), ignore_attr = TRUE)
      .s <- lapply(list(d, as.data.frame(.t1)), function(x) {
        rxode2::rxSolve(m, events = x, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
      })
      expect_equal(.s[[2]]$b, .s[[1]]$b, tolerance = 1e-6)
    }
    # six doses of the source at one time
    .m <- rxode2::rxode2("splitBolus(a, a, b)\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b")
    .twice(
      .m,
      data.frame(id = 1, time = c(rep(0, 6), 1, 2), evid = c(rep(1, 6), 0, 0), amt = c(1:6 * 10, 0, 0), cmt = "a")
    )
    # infusions that start where others stop
    .m <- rxode2::rxode2("splitInfusion(a, a, b)\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b")
    .twice(
      .m,
      data.frame(
        id = 1,
        time = c(0, 0, 0, 3, 3, 3, 4, 8),
        evid = c(rep(1, 6), 0, 0),
        amt = c(30, 60, 90, 20, 40, 80, 0, 0),
        rate = c(10, 20, 30, 10, 20, 40, 0, 0),
        cmt = "a"
      )
    )
  })

  test_that("another dose into a split target is not taken for the copy", {
    # hand-written evids: b gets the copy of 100, three doses of cc lie between, and its own 30
    .m <- rxode2::rxode2("splitBolus(a, a, b)\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b\nd/dt(cc) <- -0.1*cc")
    .ob <- data.frame(id = 1, time = c(1, 2), evid = 0, amt = 0)
    .d <- data.frame(id = 1, time = 0, evid = c(101, 301, 301, 301, 201), amt = c(100, 5, 5, 5, 30))
    .b <- function(d) {
      rxode2::rxSolve(.m, events = d, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")$b
    }
    for (.i in c(0, 1, 2, 3)) {
      expect_equal(.b(rbind(.d[c(1, seq_len(.i) + 1, 5), ], .ob)), 130 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    }
    # a new dose into the source at the time of a dose that is split already: only the new one is split, whichever row is first
    .t <- as.data.frame(rxode2::etTrans(rbind(data.frame(id = 1, time = 0, evid = 1, amt = 100), .ob), .m))
    .t <- .t[, c("ID", "TIME", "EVID", "AMT")]
    .new <- data.frame(ID = 1, TIME = 0, EVID = 101, AMT = 40)
    expect_equal(.b(rbind(.t, .new)), 140 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    expect_equal(.b(rbind(.new, .t)), 140 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    .new$AMT <- 100
    expect_equal(.b(rbind(.t, .new)), 200 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
  })

  test_that("a split is applied once: every directive, source compartment, with and without CMT, one or several records at a time, marked or not", {
    .dose <- function(x) {
      x <- as.data.frame(x)
      x <- x[x$EVID >= 100, c("TIME", "EVID", "AMT")]
      x[order(x$TIME, x$EVID, x$AMT), ]
    }
    .solve <- function(m, x) {
      .r <- suppressWarnings(rxode2::rxSolve(m, events = x, atol = 1e-10, rtol = 1e-10, returnType = "data.frame"))
      .r[, c("c1", "c2", "c3", "c4")]
    }
    .d <- function(src, n, rate) {
      # n doses at 0 (one also into the target: the user's own), one at 5 where an infusion of 0 stops
      .o <- data.frame(
        id = 1,
        time = c(rep(0, n), 0, 5, 1, 4, 9),
        evid = c(rep(1, n + 2), 0, 0, 0),
        amt = c(rep(20, n), 7, 30, 0, 0, 0),
        cmt = c(rep(src, n), 3, src, 1, 1, 1)
      )
      if (rate) {
        .o$rate <- c(rep(4, n), 0, 6, 0, 0, 0)
      }
      .o
    }
    .mods <- list(
      list("splitBolus(S, S, c3)", "", FALSE),
      list("splitBolus(S, c3, c4)", "", FALSE),
      list("splitBolus(S, S, c3)", "transitDose(S)", FALSE),
      list("splitBolus(S, S, c3)", "transitDose(c3)", FALSE),
      list("splitInfusion(S, S, c3)", "", TRUE),
      list("splitInfusion(S, S, c3, c4)", "", TRUE)
    )
    for (.sp in c(
      "splitInfusionBolus(S, c3, S)",
      "splitBolusInfusion(S, S, c3)",
      "splitBolusInfusion(S, c3, S)",
      "splitInfusionBolus(S, S, c3)",
      "splitInfusionBolus(S, c3, c4)"
    )) {
      for (.md in c("", "dur(c3) <- 2", "rate(c3) <- 4", "dur(S) <- 2", "dur(S) <- 2\ndur(c3) <- 3")) {
        .mods <- c(.mods, list(list(.sp, .md, FALSE)))
      }
    }
    for (.x in .mods) {
      for (.src in 1:2) {
        .m <- rxode2::rxode2(gsub(
          "\\bS\\b",
          paste0("c", .src),
          paste(.x[[1]], paste0("d/dt(c", 1:4, ") <- -0.", 1:4, "*c", 1:4, collapse = "\n"), .x[[2]], sep = "\n")
        ))
        for (.n in c(1, 4)) {
          .raw <- .d(.src, .n, .x[[3]])
          .ref <- .solve(.m, .raw)
          for (.cmt in c(TRUE, FALSE)) {
            # .rxAdded says which doses are split already; without it the records tell
            for (.mark in c(TRUE, FALSE)) {
              .info <- paste(.x[[1]], .x[[2]], "source", .src, "doses", .n, "CMT", .cmt, "mark", .mark)
              .tab <- function(x) {
                .t <- as.data.frame(suppressWarnings(rxode2::etTrans(x, .m, addCmt = .cmt)))
                .t[, setdiff(names(.t), c(if (!.cmt) "CMT", if (!.mark) ".rxAdded"))]
              }
              expect_true(
                ".rxAdded" %in% names(suppressWarnings(as.data.frame(rxode2::etTrans(.raw, .m)))),
                info = .info
              )
              .t1 <- .tab(.raw)
              .t2 <- .tab(.t1)
              expect_equal(.dose(.t2), .dose(.t1), ignore_attr = TRUE, info = .info)
              expect_equal(.solve(.m, .t1), .ref, tolerance = 1e-6, info = .info)
              expect_equal(.solve(.m, .t2), .ref, tolerance = 1e-6, info = .info)
            }
          }
        }
      }
    }
  })

  .ab <- "\nd/dt(a) <- -0.3*a\nd/dt(b) <- -0.2*b\n"
  .solveB <- function(m, x) {
    rxode2::rxSolve(m, events = x, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")[, c("a", "b")]
  }
  test_that("a modeled infusion (RATE = -1, -2) into a source that is its own infusion target is split once", {
    for (.sp in c("splitInfusionBolus(a, a, b)", "splitBolusInfusion(a, b, a)")) {
      for (.md in c("dur(a) <- 2\ndur(b) <- 3", "dur(a) <- 2", "rate(a) <- 40\nrate(b) <- 50")) {
        .m <- rxode2::rxode2(paste0(.sp, .ab, .md))
        .rate <- if (grepl("dur(a)", .md, fixed = TRUE)) -2 else -1
        # one modeled infusion, alone and with a bolus at its time
        for (.r in list(.rate, c(.rate, 0), c(0, .rate))) {
          .d <- rbind(
            data.frame(id = 1, time = 0, evid = 1, amt = 100, cmt = "a", rate = .r),
            data.frame(id = 1, time = c(1, 3, 6), evid = 0, amt = 0, cmt = "a", rate = 0)
          )
          .ref <- suppressWarnings(.solveB(.m, .d))
          expect_false(anyNA(.ref))
          .t <- as.data.frame(suppressWarnings(rxode2::etTrans(.d, .m, addCmt = TRUE)))
          for (.x in list(.t, .t[, setdiff(names(.t), ".rxAdded")])) {
            expect_equal(
              suppressWarnings(.solveB(.m, .x)),
              .ref,
              tolerance = 1e-6,
              info = paste(.sp, .md, .r[1], length(.r))
            )
          }
        }
      }
    }
  })

  test_that("the user's own infusion with the rate of a copy and one end in common is not half taken for it", {
    .m <- rxode2::rxode2(paste0("splitInfusion(a, a, b)", .ab))
    .two <- rxode2::rxode2(.ab)
    .ob <- data.frame(id = 1, time = c(1, 4, 9, 31), evid = 0, amt = 0)
    .inf <- function(evid, on, off) data.frame(id = 1, time = c(on, off), evid = evid, amt = c(20, -20))
    # c(start, stop) of the user's own infusion into b; the one into a runs from 0 to 5
    for (.own in list(c(2, 5), c(0, 7), c(0, 3), c(1, 6))) {
      .d <- rbind(.inf(10101, 0, 5), .inf(10201, .own[1], .own[2]), .ob)
      .d <- .d[order(.d$time), ]
      .e <- rbind(.inf(10101, 0, 5), .inf(10201, 0, 5), .inf(10201, .own[1], .own[2]), .ob)
      .e <- .e[order(.e$time), ]
      expect_equal(.solveB(.m, .d), .solveB(.two, .e), tolerance = 1e-6, info = paste(.own, collapse = " to "))
    }
  })

  test_that("a marked table needs no guess: an identical dose, another directive, lag() of a covariate", {
    .m <- rxode2::rxode2(paste0("splitBolus(a, a, b)", .ab))
    .d <- data.frame(id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), amt = c(100, 0, 0))
    .t <- as.data.frame(rxode2::etTrans(.d, .m, addCmt = TRUE))
    # the user's own doses, equal to the split dose and to its copy
    .own <- .t[.t$EVID > 100, ]
    .own$.rxAdded <- NA
    expect_equal(.solveB(.m, rbind(.t, .own[.own$EVID == 201, ]))$b, 200 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    expect_equal(.solveB(.m, rbind(.t, .own[.own$EVID == 101, ]))$b, 200 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    # a model without the directive hands the mark on; one with another directive splits its own way
    .plain <- rxode2::rxode2(.ab)
    .t0 <- as.data.frame(rxode2::etTrans(.t, .plain, addCmt = TRUE))
    expect_equal(.solveB(.m, .t0), .solveB(.m, .d), tolerance = 1e-6)
    .other <- rxode2::rxode2(paste0("splitBolus(a, a, cc)", .ab, "d/dt(cc) <- -0.1*cc"))
    .s <- rxode2::rxSolve(.other, events = .t, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")
    expect_equal(.s$cc, 100 * exp(-0.1 * c(1, 2)), tolerance = 1e-6)
    expect_equal(.s$b, 100 * exp(-0.2 * c(1, 2)), tolerance = 1e-6)
    # no column for a model without a split
    expect_false(".rxAdded" %in% names(as.data.frame(rxode2::etTrans(.d, .plain))))
    # both uses of the column
    .l <- rxode2::rxode2(paste0("splitInfusion(a, a, b)", .ab, "l <- lag0(wt, 1)"))
    .d <- data.frame(
      id = 1,
      time = c(0, 1, 2, 4, 6),
      evid = c(1, 0, 0, 0, 0),
      amt = c(30, 0, 0, 0, 0),
      rate = c(10, 0, 0, 0, 0)
    )
    .d$wt <- 100 + .d$time
    .f <- function(x) {
      rxode2::rxSolve(.l, events = x, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")[, c("a", "b", "l")]
    }
    .t <- as.data.frame(rxode2::etTrans(.d, .l, addCmt = TRUE, allTimeVar = TRUE))
    expect_equal(.f(.d)$l, c(100, 101, 102, 104))
    expect_equal(.f(.t), .f(.d), tolerance = 1e-6)
    expect_equal(.f(as.data.frame(rxode2::etTrans(.t, .l, addCmt = TRUE, allTimeVar = TRUE))), .f(.d), tolerance = 1e-6)
  })

  test_that("marked doses of the same split written differently, or with more targets, are not split again", {
    .three <- paste0(.ab, "d/dt(cc) <- -0.1*cc")
    .mm <- function(x) rxode2::rxode2(paste0(x, .three))
    .s <- function(m, x) {
      rxode2::rxSolve(m, events = x, atol = 1e-10, rtol = 1e-10, returnType = "data.frame")[, c("a", "b", "cc")]
    }
    .d <- data.frame(id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), amt = c(100, 0, 0), rate = 0, cmt = "a")
    .inf <- .d
    .inf$rate[1] <- 50
    for (.p in list(
      c("splitBolus(a, b, a)", "splitBolus(a, a, b)"),
      c("splitBolus(a, a, b)", "splitBolus(a, b, a)"),
      c("splitBolus(a, a, cc, b)", "splitBolus(a, a, b, cc)"),
      c("splitBolus(a, a, b, cc)", "splitBolus(a, a, b)"),
      c("splitInfusion(a, b, a)", "splitInfusion(a, a, b)"),
      c("splitInfusionBolus(a, a, b)", "splitBolus(a, a, b)")
    )) {
      .from <- .mm(.p[1])
      .to <- .mm(.p[2])
      .x <- if (startsWith(.p[1], "splitInfusion(")) .inf else .d
      .t <- as.data.frame(rxode2::etTrans(.x, .from, addCmt = TRUE))
      # the table holds what the first model made of the dose
      .ref <- .s(.from, .x)
      .info <- paste(.p, collapse = " -> ")
      expect_equal(.s(.to, .t), .ref, tolerance = 1e-6, info = .info)
      # and again, with the marks of both directives in one table
      .t2 <- as.data.frame(rxode2::etTrans(.t, .to, addCmt = TRUE))
      expect_equal(.s(.to, .t2), .ref, tolerance = 1e-6, info = .info)
      expect_equal(.s(.from, .t2), .ref, tolerance = 1e-6, info = .info)
    }
  })

  test_that("the mark of an etTrans() object is not read once its rows are reordered", {
    .m <- rxode2::rxode2(paste0("splitBolus(a, a, b)", .ab))
    .m2 <- rxode2::rxode2(paste0("splitBolus(a, a, b)", .ab, "zz <- 1"))
    .d <- data.frame(id = 1, time = c(0.5, 1, 0, 3), evid = c(0, 0, 1, 0), amt = c(0, 0, 100, 0))
    .d <- .d[order(.d$time), ]
    .x <- rxode2::etTrans(.d, .m, addCmt = TRUE)
    expect_equal(.solveB(.m2, .x[rev(seq_len(nrow(.x))), ]), .solveB(.m, .d), tolerance = 1e-6)
    # as.data.frame() of the reordered or subset object marks the same rows
    for (.i in list(rev(seq_len(nrow(.x))), which(.x$TIME < 3))) {
      .y <- as.data.frame(.x[.i, ])
      expect_equal(.y$.rxAdded, as.data.frame(.x)$.rxAdded[.i])
    }
  })

  test_that("a text column .rxAdded is the user's own; a table without a split dose has the column too", {
    .m <- rxode2::rxode2(paste0("splitBolus(a, a, b)", .ab))
    .d <- data.frame(id = 1, time = c(0, 1, 2), evid = c(1, 0, 0), amt = c(100, 0, 0))
    for (.v in list("x", factor("x"), TRUE)) {
      .x <- .d
      .x$.rxAdded <- .v
      expect_equal(.solveB(.m, .x), .solveB(.m, .d), tolerance = 1e-6, info = class(.v))
      expect_equal(.solveB(rxode2::rxode2(.ab), .x)$b, c(0, 0), info = class(.v))
    }
    .t <- as.data.frame(rxode2::etTrans(.d, .m, addCmt = TRUE))
    .d0 <- data.frame(id = 2, time = c(0, 1, 2), evid = 0, amt = 0)
    .t0 <- as.data.frame(rxode2::etTrans(.d0, .m, addCmt = TRUE))
    expect_identical(names(.t0), names(.t))
  })
})
