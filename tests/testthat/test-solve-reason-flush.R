rxTest({
  test_that("reasons name the simulation, and a later clean solve prints none", {
    .m <- rxode2(paste0("cl <- exp(tcl + eta.cl)\n", .fsText))
    .d <- .fsData[rep(seq_len(5), 4), ]
    .d$ID <- rep(c(101, 102, 103, 104), each = 5)
    .d$RATE[.d$ID %in% c(102, 104) & .d$EVID == 1] <- -1
    .par <- c(ka = 1.2, v = 25, tcl = log(3.5))
    set.seed(1)
    .o <- .cap(suppressWarnings(rxSolve(
      .m,
      .d,
      params = .par,
      omega = lotri::lotri(eta.cl ~ 0.1),
      nStud = 2
    )))
    expect_identical(.o, paste0(.rateReason, "4 warning(s) for subject(s): 102, 104, 102 (sim 2), 104 (sim 2)"))
    .o <- .cap(suppressWarnings(rxSolve(.m, .fsData, params = c(.par, eta.cl = 0))))
    expect_identical(.o, character(0))
  })

  test_that("cvode names a subject's failure on the steady-state path", {
    .m <- rxode2("d/dt(y) <- -k * y")
    .d <- data.frame(
      ID = rep(101:104, each = 4),
      TIME = rep(c(0, 0, 1, 2), 4),
      EVID = rep(c(1, 0, 0, 0), 4),
      AMT = rep(c(1, 0, 0, 0), 4),
      SS = rep(c(1, 0, 0, 0), 4),
      II = rep(c(12, 0, 0, 0), 4),
      CMT = "y"
    )
    .p <- data.frame(ID = 101:104, k = c(1, 1, Inf, 1))
    .w <- capture_warnings(.o <- .cap(.s <- as.data.frame(rxSolve(.m, .d, params = .p, method = "cvode"))))
    expect_identical(unique(.w), "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'")
    expect_true(all(is.na(.s$y[.s$id == "103"])))
    expect_identical(.noDiag(.o), paste0("[solve error: ", .solverFail, "]: 1 warning(s) for subject(s): 103"))
    .ref <- as.data.frame(rxSolve(.m, .d[.d$ID != 103, ], params = .p[.p$ID != 103, ], method = "cvode"))
    .ok <- .s[.s$id != "103", c("time", "y")]
    rownames(.ok) <- NULL
    expect_identical(.ok, .ref[, c("time", "y")])
  })

  test_that("ind_solve() pushes a failed subject's reasons for its caller to flush", {
    .m <- rxode2(.fsText)
    .d <- .fsData[rep(seq_len(5), 4), ]
    .d$ID <- rep(c(101, 102, 103, 104), each = 5)
    .d$RATE[.d$ID %in% c(102, 104) & .d$EVID == 1] <- -1
    .drive <- function() capture.output(invisible(.Call("_rxode2_rxIndLinDriveTeam", 2L, FALSE, PACKAGE = "rxode2")))
    expect_identical(.fsSolve(.m, .d, "liblsoda", 2L)$o, paste0(.rateReason, "2 warning(s) for subject(s): 102, 104"))
    # the drive solves every subject through ind_solve() and prints nothing ...
    expect_identical(.drive(), character(0))
    # ... until its caller flushes
    expect_identical(.flush(), paste0(.rateReason, "2 warning(s) for subject(s): 102, 104"))
    # an rxSolve() starts from an empty summary: an unflushed drive's lines are
    # not this solve's
    expect_identical(.drive(), character(0))
    expect_identical(.fsSolve(.m, .fsData[.fsData$ID != 1, ], "liblsoda", 1L)$o, character(0))
  })

  test_that("par_solve() keeps the lines pushed before it, as SAEM needs", {
    # SAEM calls par_solve() between its subjects' ind_solve() calls and
    # flushes after; a reset inside par_solve() would drop what they pushed
    .m <- rxode2(.fsText)
    expect_identical(.fsSolve(.m, .fsData, "liblsoda", 1L)$o, character(0))
    expect_identical(
      .cap(.Call("_rxTestParSolveAfterPush", PACKAGE = "rxode2")),
      "[rxTest -- pushed before par_solve()]: 1 warning(s)"
    )
  })

  test_that("liblsoda fails a subject whose interpolation to an output time fails", {
    # dy/dt = 1e308 overflows y after its first step, so intdy() cannot reach
    # the outputs; the subject's state there was never computed
    .m <- rxode2("d/dt(y) <- r")
    .d <- data.frame(ID = rep(1:3, each = 4), TIME = rep(c(0.5, 1, 1.5, 2), 3), EVID = 0)
    .p <- data.frame(ID = 1:3, r = c(1, 1e308, 2))
    .w <- capture_warnings(.o <- .cap(.s <- as.data.frame(rxSolve(.m, .d, params = .p, method = "liblsoda"))))
    expect_identical(unique(.w), "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'")
    expect_true(all(is.na(.s$y[.s$id == "2"])))
    # the other subjects solve as they do alone
    .ref <- as.data.frame(rxSolve(.m, .d[.d$ID != 2, ], params = .p[.p$ID != 2, ], method = "liblsoda"))
    .ok <- .s[.s$id != "2", c("time", "y")]
    rownames(.ok) <- NULL
    expect_identical(.ok, .ref[, c("time", "y")])
    expect_identical(.o[1], "[IDID=-3, illegal input detected (see printed message).]: 1 warning(s) for subject(s): 2")
    expect_match(.o[2], "^\\[intdy -- t = [-0-9.e+]+ illegal\\]: 1 warning\\(s\\) for subject\\(s\\): 2$")
  })

  test_that("liblsoda interpolates to output times a few ulps apart at negative times", {
    # intdy()'s window takes the magnitudes of tn and hu, as dlsoda.f does;
    # with their signed sum the window shrank at negative times and these
    # outputs fell outside it
    rxSetIni0(FALSE)
    withr::defer(rxSetIni0(TRUE))
    .m <- rxode2("d/dt(y) <- -0.3*y")
    .t <- c(-99.900000000000006, -99.899999999998997, -99.899999999998897)
    .w <- capture_warnings(.o <- .cap(.s <- as.data.frame(rxSolve(.m, et(.t), inits = c(y = 1), method = "liblsoda"))))
    expect_false(any(grepl("could not solve", .w)))
    expect_identical(.o, character(0))
    expect_equal(.s$y, exp(-0.3 * (.s$time - .s$time[1])), tolerance = 1e-10)
  })
})
