rxTest({
  # A subject that fails leaves every other subject as the same method solves it
  # without that subject.  A modeled rate (rate = -1) in a model with no rate()
  # fails subject 1 in every driver; a method that needs the adjoint expansion
  # gets the expanded model, so its sensitivities are compared too.
  .fsText <- "d/dt(depot)=-ka*depot\nd/dt(center)=ka*depot-(cl/v)*center\ncp=center/v"
  .fsPar <- c(ka = 1.2, cl = 3.5, v = 25)
  .fsData <- data.frame(
    ID = rep(1:3, each = 5),
    TIME = rep(c(0, 0.5, 1, 2, 4), 3),
    AMT = rep(c(100, 0, 0, 0, 0), 3),
    EVID = rep(c(1, 0, 0, 0, 0), 3),
    CMT = "depot",
    RATE = 0
  )
  # the solve as a data frame, its warnings and its printed lines, or the error
  # message
  .fsSolve <- function(m, d, method, cores) {
    tryCatch(
      {
        .w <- capture_warnings(
          .o <- capture.output(
            .s <- rxSolve(m, d, params = .fsPar, method = method, cores = cores, checkModeledRateDur = FALSE)
          )
        )
        list(d = as.data.frame(.s), w = .w, o = .o)
      },
      error = conditionMessage
    )
  }
  # a solve with its own params, as .fsSolve() gives it
  .nfSolve <- function(m, d, params, method) {
    tryCatch(
      {
        .w <- capture_warnings(
          .o <- capture.output(.s <- rxSolve(m, d, params = params, method = method, checkModeledRateDur = FALSE))
        )
        list(d = as.data.frame(.s), w = .w, o = .o)
      },
      error = conditionMessage
    )
  }
  # the printed lines without the failed-solve diagnostics (test-solve-diag.R)
  .noDiag <- function(o) {
    o[!grepl("^\\[solve error: (last derivative|non-finite|states span)", o)]
  }
  .fsReason <- function(ids) {
    paste0(
      "[solve error: Modeled rate requested in event table, but not in model; use 'rate(cmt) =']: ",
      length(ids),
      " warning(s) for subject(s): ",
      paste(ids, collapse = ", ")
    )
  }

  test_that("a subject that fails leaves the other subjects as they solve without it, for every method", {
    .mPlain <- rxode2(.fsText)
    .mAdj <- rxode2(rxode2::.rxAdjointExpand(.fsText, names(.fsPar))$text)
    .bad <- .fsData
    .bad$RATE[.bad$ID == 1 & .bad$EVID == 1] <- -1
    .msg <- "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'"
    .n <- c(plain = 0L, adjoint = 0L)
    for (.meth in eval(formals(rxode2::rxSolve)$method)) {
      # vv refuses a model whose states are not coordinate-momentum pairs (#1469)
      if (.meth == "vv") {
        next
      }
      .m <- .mPlain
      .ref <- .fsSolve(.m, .fsData[.fsData$ID != 1, ], .meth, 1L)
      if (is.character(.ref) && grepl("adjoint expansion", .ref, fixed = TRUE)) {
        .m <- .mAdj
        .ref <- .fsSolve(.m, .fsData[.fsData$ID != 1, ], .meth, 1L)
      }
      expect_true(is.list(.ref), label = .meth)
      if (!is.list(.ref)) {
        next
      }
      .cols <- setdiff(names(.ref$d), c("id", "time"))
      for (.cores in c(1L, 2L)) {
        .lab <- paste(.meth, "cores", .cores)
        .s <- .fsSolve(.m, .bad, .meth, .cores)
        expect_true(is.list(.s), label = .lab)
        if (!is.list(.s)) {
          next
        }
        expect_identical(.s$w, .msg, label = .lab)
        # the failing subject's reason, once, whichever thread solved it
        expect_identical(.s$o, .fsReason(1), label = .lab)
        # every observation row is there; the failing subject's states are NA
        # (a column of parameters alone is not), the others' exactly the solve
        # without it
        expect_identical(nrow(.s$d), 12L, label = .lab)
        .one <- .s$d[.s$d$id == 1, c("depot", "center")]
        expect_true(all(is.na(as.matrix(.one))), label = .lab)
        .rest <- .s$d[.s$d$id != 1, .cols]
        rownames(.rest) <- NULL
        expect_equal(.rest, .ref$d[, .cols], tolerance = 1e-12, label = .lab)
      }
      .kind <- if (identical(.m, .mAdj)) "adjoint" else "plain"
      .n[[.kind]] <- .n[[.kind]] + 1L
    }
    # a method added to rxSolve() needs these counts raised
    expect_identical(.n, c(plain = 169L, adjoint = 10L))
  })

  test_that("each failed subject's reason names it, whichever thread solved it", {
    .d <- .fsData[rep(seq_len(5), 4), ]
    .d$ID <- rep(c(101, 102, 103, 104), each = 5)
    .d$RATE[.d$ID %in% c(102, 104) & .d$EVID == 1] <- -1
    .mOde <- rxode2(.fsText)
    .mLin <- rxode2("cp <- linCmt(ka, cl, v)")
    for (.meth in c("dop853", "liblsoda", "lsoda", "rk4", "linCmt")) {
      .m <- if (.meth == "linCmt") .mLin else .mOde
      for (.cores in c(1L, 2L)) {
        .s <- .fsSolve(.m, .d, if (.meth == "linCmt") "liblsoda" else .meth, .cores)
        expect_identical(.s$o, .fsReason(c(102, 104)), label = paste(.meth, "cores", .cores))
      }
    }
  })

  test_that("a solver's failure code gives its own text", {
    # lsoda's istate -1 is its first message; a step limit only subject 103
    # reaches gives it
    .m <- rxode2("d/dt(y) <- -k * y\ny(0) <- 1")
    .d <- data.frame(ID = rep(c(101, 102, 103), each = 4), TIME = rep(c(0, 1, 5, 10), 3), EVID = 0, CMT = "y")
    .p <- data.frame(ID = c(101, 102, 103), k = c(1, 2, 1e5))
    for (.cores in c(1L, 2L)) {
      .o <- capture.output(suppressWarnings(rxSolve(
        .m,
        .d,
        params = .p,
        method = "lsoda",
        maxsteps = 40,
        cores = .cores
      )))
      expect_identical(
        grep("^\\[IDID", .o, value = TRUE),
        "[IDID=-1, excess work done on this call (perhaps wrong jt).]: 1 warning(s) for subject(s): 103",
        label = paste("cores", .cores)
      )
    }
  })

  test_that("an adjoint method's backward sweep runs for the subjects after a failing one", {
    # liblsodaadj and abs also solve the plain model; with the expanded one they
    # run the backward sweep that fills the sensitivities
    .mAdj <- rxode2(rxode2::.rxAdjointExpand(.fsText, names(.fsPar))$text)
    .bad <- .fsData
    .bad$RATE[.bad$ID == 1 & .bad$EVID == 1] <- -1
    for (.meth in c("liblsodaadj", "abs", "cvodesadj")) {
      .ref <- .fsSolve(.mAdj, .fsData[.fsData$ID != 1, ], .meth, 1L)$d
      .sens <- grep("^rx__sens_", names(.ref), value = TRUE)
      expect_length(.sens, 6L)
      # center depends on every parameter, so its sensitivities are not zero
      .center <- grep("^rx__sens_center_", .sens, value = TRUE)
      expect_length(.center, 3L)
      expect_true(all(colSums(abs(as.matrix(.ref[, .center]))) > 0), label = .meth)
      .s <- .fsSolve(.mAdj, .bad, .meth, 1L)$d
      expect_true(all(is.na(as.matrix(.s[.s$id == 1, c("depot", "center", .sens)]))), label = .meth)
      .rest <- .s[.s$id != 1, .sens]
      rownames(.rest) <- NULL
      expect_equal(.rest, .ref[, .sens], tolerance = 1e-12, label = .meth)
    }
  })

  # the solve-error test hooks: _rxTestSolveErrPush(err) resets the aggregator,
  # pushes the reasons err's bits stand for (no subject) and flushes;
  # _rxTestSolveWarnFlush() flushes, as an ind_solve() caller does
  .errPush <- function(err) {
    capture.output(invisible(.Call("_rxTestSolveErrPush", as.integer(err), PACKAGE = "rxode2")))
  }
  .flush <- function() capture.output(invisible(.Call("_rxTestSolveWarnFlush", PACKAGE = "rxode2")))
  .cap <- function(expr) capture.output(invisible(expr))
  .solverFail <- "the ODE solver failed (an exception, or a step it could not take)"
  .rateReason <- "[solve error: Modeled rate requested in event table, but not in model; use 'rate(cmt) =']: "

  test_that("an adjoint method rxSolve() cannot run is named, with the reason", {
    .d <- data.frame(ID = 1, TIME = c(0, 0, 1), EVID = c(1, 0, 0), AMT = c(1, 0, 0), CMT = "y")
    .build <- "; build it with calcSens or rxode2::.rxAdjointExpand()"
    # the stiff adjoint methods (and cvodesadj) size their factorization from
    # the expanded system, so they cannot solve a plain model forward-only
    .m <- rxode2("d/dt(y) <- -k * y")
    for (.meth in c(.rxAdjointStiffMethods, "cvodesadj")) {
      expect_identical(
        .nfSolve(.m, .d, c(k = 1), .meth),
        paste0("method='", .meth, "' cannot solve a model without the adjoint expansion", .build),
        label = .meth
      )
    }
    # the other adjoint methods solve it forward-only
    expect_true(is.list(.nfSolve(.m, .d, c(k = 1), "rk4s")))
    # sensitivity states without the expansion's Jacobian lhs
    .ms <- rxode2("d/dt(y) <- -k * y\nd/dt(rx__sens_y_BY_k__) <- -k * rx__sens_y_BY_k__ - y")
    expect_identical(
      .nfSolve(.ms, .d, c(k = 1), "rk4s"),
      paste0(
        "method='rk4s' needs the adjoint expansion's Jacobian lhs (rx__adjFX_*, rx__adjFP_*) for the model's sensitivities",
        .build
      )
    )
    # a model with no ODE state
    expect_identical(
      .nfSolve(rxode2("y <- k * t"), data.frame(ID = 1, TIME = 0:2, EVID = 0), c(k = 1), "rk4s"),
      "method='rk4s' needs a model with ODE states"
    )
  })

  test_that("every error bit has its own reason text", {
    # bit k is 2^k, as in inst/include/rxode2dataErr.h
    .texts <- c(
      "Corrupted event table during sort (1)",
      "Rate is zero/negative",
      "Modeled rate requested in event table, but not in model; use 'rate(cmt) ='",
      "Corrupted event table during sort (2)",
      "Duration is zero/negative",
      "Modeled duration requested in event table, but not in model; use 'dur(cmt) ='",
      "Data error 686: end of a modeled duration ('rate=-2') infusion is not preceded by its start",
      "Data Error -6: end of a modeled duration ('rate=-2') infusion is the first record",
      "Data Error 8: a modeled duration ('rate=-2') infusion starts on the last record, so it has no end",
      "Data error 886: start of a modeled duration ('rate=-2') infusion is not followed by its end",
      "Data error 797: end of a modeled rate ('rate=-1') infusion is not preceded by its start",
      "Data Error -7: end of a modeled rate ('rate=-1') infusion is the first record",
      "Data Error 9: a modeled rate ('rate=-1') infusion starts on the last record, so it has no end",
      "Data error 997: start of a modeled rate ('rate=-1') infusion is not followed by its end",
      "Corrupted event table during sort (3)",
      "Corrupted event table",
      "Supplied an invalid EVID",
      "Corrupted events",
      "Corrupted event table (during sync)",
      "Corrupted event table (end of sync)",
      "SS=2 & Modeled F does not work",
      "SS=2 & Modeled F does not work",
      "SS=2 & Modeled F does not work",
      "Rate is zero/negative",
      "Inductive linearization could not reach 'atol'/'rtol' within 'maxsteps' relinearization steps; loosen 'atol'/'rtol' or raise 'maxsteps'",
      "Unsupported inductive linearization code; the model's 'indLin' descriptor does not match the solver",
      "Inductive linearization failed with an unhandled exception (most likely out of memory)",
      "the ODE solver failed (an exception, or a step it could not take)",
      "method='vv' needs coordinate-momentum state pairs with d/dt(q_i) = p_i",
      "an extended solve error with no reason recorded"
    )
    # the extended reasons: bit k of errExt, pushed with rxErrExt (2^30) in err
    .extTexts <- c(
      paste0(
        "the sensitivity jump at a moving mtime() is not supported here: a linear, spline or pchip interpolated ",
        "covariate in the right-hand side at second order (use locf, nocb or midpoint), a covariate in the modeled ",
        "time that changes within the subject, a covariate in the right-hand side that changes at the switch, a ",
        "calcSens2 parameter not in calcSens, or a ",
        "modeled time that does not match"
      ),
      paste0(
        "forward sensitivities of tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag() ",
        "do not support steady-state doses"
      ),
      paste0(
        "the sensitivity jump at a moving mtime() is not supported when another switch of the right-hand side ",
        "falls at the same time and does not move with it (a kink); move one of the two switch times"
      ),
      paste0(
        "this adjoint method cannot reverse a record of the subject (a compartment-off record, a later phantom ",
        "(evid = 7) record, or one together with a modeled lag time, an infusion with modeled ",
        "rate/duration/bioavailability or a steady-state dose), or a steady-state dose into a linCmt() ",
        "compartment; use another adjoint method or forward sensitivities"
      ),
      # rxExtErrEsSsLagF: retired, its bit is reserved with no text
      "extended code 16",
      # rxExtErrEsRecF: retired, its bit is reserved with no text
      "extended code 32",
      paste0(
        "the one-step adjoint methods do not reverse this steady-state dose into a compartment with a lag time ",
        "(an ss = 2 infusion; an infusion with a modeled rate, duration or bioavailability, or as long as ii; ",
        "or a period that does not close on the record's state); use method = 'liblsodaadj' or forward sensitivities"
      ),
      paste0(
        "second- and third-order forward sensitivities of a steady-state infusion with a duration from the data ",
        "equal to its interval (ii) are not supported; use first-order sensitivities"
      ),
      paste0(
        "forward sensitivities of an alag() that reads the dose history (tad(), tlast(), podo(), dosenum(), ...) ",
        "are not supported for an infusion or a steady-state dose, or when another dose arrives between a lagged ",
        "dose's record time and its arrival; use eventSens = \"fd\""
      ),
      paste0(
        "a modeled rate() or dur() changes while its infusion runs: forward sensitivities do not support ",
        "this for a steady-state dose, a compartment of linCmt() or, with nonmem = TRUE, where another ",
        "infusion stops; keep the rate of the dose with rateAtDoseTime = TRUE / durAtDoseTime = TRUE"
      ),
      paste0(
        "forward sensitivities of an estimated alag() are not supported with addlKeepsCov = TRUE and a linear, ",
        "spline or pchip interpolated covariate that changes within the subject; use locf, nocb or midpoint, or ",
        "addlKeepsCov = FALSE; an adjoint method (use sensMethod=\"forward\") and third-order sensitivities also ",
        "stop where the right-hand side steps with a lagged dose's covariates"
      )
    )
    # bits 0-28, then rxErrExt (2^30): 2^29 is free
    .want <- 2^c(0:28, 30)
    # every rxErr bit in the installed header has a text: the NA-time codes
    # (rxErrNaTime*, 1-5) are not bits
    .hdr <- system.file("include", "rxode2dataErr.h", package = "rxode2")
    skip_if(!nzchar(.hdr), "rxode2dataErr.h not installed")
    .l <- readLines(.hdr, warn = FALSE)
    .def <- regmatches(.l, regexec("^#define +(rxErr[A-Za-z0-9]+) +([0-9]+)", .l))
    .def <- .def[lengths(.def) == 3L]
    .bits <- setNames(as.numeric(vapply(.def, `[`, "", 3L)), vapply(.def, `[`, "", 2L))
    .bits <- sort(.bits[!grepl("^rxErrNaTime", names(.bits))])
    expect_identical(unname(.bits), .want)
    for (.k in seq_along(.bits)) {
      .line <- .errPush(.bits[[.k]])
      expect_false(grepl("^\\[solve error: code [0-9]+\\]", .line), label = names(.bits)[.k])
      expect_identical(.line, paste0("[solve error: ", .texts[.k], "]: 1 warning(s)"), label = names(.bits)[.k])
    }
    .ext <- regmatches(.l, regexec("^#define +(rxExtErr[A-Za-z0-9]+) +([0-9]+)", .l))
    .ext <- .ext[lengths(.ext) == 3L]
    .extBits <- sort(setNames(as.numeric(vapply(.ext, `[`, "", 3L)), vapply(.ext, `[`, "", 2L)))
    # 2^9 is free here (#2583 uses it)
    expect_identical(unname(.extBits), 2^c(0:8, 10, 11))
    .rxErrExt <- bitwShiftL(1L, 30L)
    for (.k in seq_along(.extBits)) {
      expect_identical(
        .errPush(c(.rxErrExt, as.integer(.extBits[[.k]]))),
        paste0("[solve error: ", .extTexts[.k], "]: 1 warning(s)"),
        label = names(.extBits)[.k]
      )
    }
    expect_identical(.errPush(c(.rxErrExt, 512L)), "[solve error: extended code 512]: 1 warning(s)")
    # an extended reason comes with the other bits' reasons (the lines are sorted)
    expect_identical(
      .errPush(c(.rxErrExt + 2L, 1L)),
      c(
        "[solve error: Rate is zero/negative]: 1 warning(s)",
        paste0("[solve error: ", .extTexts[1L], "]: 1 warning(s)")
      )
    )
    # a bit with no text is pushed as its code: bits 0-30 of err all have one, so an
    # unassigned extended bit
    expect_identical(
      .errPush(c(.rxErrExt, bitwShiftL(1L, 29L))),
      "[solve error: extended code 536870912]: 1 warning(s)"
    )
    expect_identical(.errPush(NA_integer_), "[solve error: code -2147483648]: 1 warning(s)")
    # bits that share a text push it once
    expect_identical(
      .errPush(bitwShiftL(1L, 20L) + bitwShiftL(1L, 21L) + bitwShiftL(1L, 22L)),
      "[solve error: SS=2 & Modeled F does not work]: 1 warning(s)"
    )
    expect_identical(.errPush(2L + bitwShiftL(1L, 23L)), "[solve error: Rate is zero/negative]: 1 warning(s)")
  })

  test_that("no solver failure sets an event-table bit", {
    # err = 1 is "Corrupted event table during sort (1)"; a driver's own failure
    # is rxSolverFail(), which sets rxErrSolverFail
    .src <- testthat::test_path("..", "..", "src")
    skip_if(!dir.exists(.src), "source tree not available (installed package)")
    .f <- c(
      list.files(.src, pattern = "\\.(c|cpp|h|hpp)$", full.names = TRUE, recursive = TRUE),
      list.files(
        testthat::test_path("..", "..", "inst", "include"),
        pattern = "\\.(h|hpp)$",
        full.names = TRUE,
        recursive = TRUE
      )
    )
    expect_true("odeinter.h" %in% basename(.f))
    # implicit_euler_rxode2.h is written when the package is configured (.gitignore), so a
    # source tree that was never built in place does not have it
    if (file.exists(file.path(.src, "Makevars"))) {
      expect_true("implicit_euler_rxode2.h" %in% basename(.f))
    }
    expect_true(any(grepl("/ode/", .f, fixed = TRUE)))
    # = 1, |= 1, += 1, = 1u, = (1) or = rxErrCorruptETSort on an err field
    .gate <- "(->|\\.)err *(\\|=|\\+=|=) *(1u?\\b|\\(1\\))|(->|\\.)err *= *rxErrCorruptETSort\\b"
    .hit <- vapply(
      .f,
      function(f) any(grepl(.gate, readLines(f, warn = FALSE), perl = TRUE)),
      logical(1)
    )
    expect_identical(basename(.f[.hit]), character(0))
  })

  test_that("a solver's own failure says so, for the bridges and the odeint checker", {
    .m <- rxode2("y(0) <- 1\nd/dt(y) <- -k * y")
    .d <- data.frame(ID = rep(101:104, each = 3), TIME = rep(c(0, 1, 2), 4), EVID = 0, CMT = "y")
    # an infinite rate: the bridges' non-finite right-hand side
    .p <- data.frame(ID = 101:104, k = c(1, 1, Inf, 1))
    for (.meth in c("f45", "dop54", "cvode")) {
      .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = .p, method = .meth)))
      expect_identical(
        .noDiag(.o),
        paste0("[solve error: ", .solverFail, "]: 1 warning(s) for subject(s): 103"),
        label = .meth
      )
    }
    # a step limit every subject reaches: odeinter.h's checker (rk4, ab), and
    # cvode's negative return, which has no IDID text
    for (.meth in c("rk4", "ab", "cvode")) {
      .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = c(k = 1), method = .meth, maxsteps = 3L)))
      expect_identical(
        .o,
        paste0("[solve error: ", .solverFail, "]: 4 warning(s) for subject(s): 101, 102, 103, 104"),
        label = .meth
      )
    }
    # liblsoda gives its istate text, as lsoda does
    .p <- data.frame(ID = 101:104, k = c(1e5, 1, 1, 1))
    .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = .p, method = "liblsoda", maxsteps = 40L)))
    # followed by its own text of the failure (#2603)
    expect_identical(
      .o,
      c(
        "[IDID=-1, excess work done on this call (perhaps wrong jt).]: 1 warning(s) for subject(s): 101",
        "[[lsoda] 40 steps taken before reaching tout]: 1 warning(s) for subject(s): 101"
      )
    )
    # dop853 reports its step limit itself, with the x it stopped at: one line,
    # and no IDID line besides
    .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = c(k = 1), method = "dop853", maxsteps = 1L)))
    expect_length(.o, 1L)
    expect_match(
      .o,
      "^\\[exit of dop853 at x = [-0-9.e+]+ \\+/- [-0-9.e+]+ \\([-0-9.e+]+/[-0-9.e+]+\\), more than nmax = 1 are needed\\]: 4 warning\\(s\\) for subject\\(s\\): 101, 102, 103, 104$"
    )
  })

  test_that("a non-finite right-hand side fails its subject alone, for every method", {
    # k = Inf makes subject 103's derivative -Inf from its dose on; a stepper
    # that carries the state on gives non-finite values, or keeps the dose
    .nfText <- "d/dt(y) <- -k * y"
    .mPlain <- rxode2(.nfText)
    .mAdj <- rxode2(rxode2::.rxAdjointExpand(.nfText, "k")$text)
    .d <- data.frame(
      ID = rep(101:104, each = 4),
      TIME = rep(c(0, 0, 1, 2), 4),
      EVID = rep(c(1, 0, 0, 0), 4),
      AMT = rep(c(1, 0, 0, 0), 4),
      CMT = "y"
    )
    .p <- data.frame(ID = 101:104, k = c(1, 1, Inf, 1))
    .msg <- "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'"
    .line <- paste0("[solve error: ", .solverFail, "]: 1 warning(s) for subject(s): 103")
    # the solvers that print their own text first; those in .ownReason end
    # with the solver's failure as well, since they carried the state on.
    # liblsoda fails the subject itself when intdy() cannot interpolate.
    .liblsoda <- "^\\[IDID=-3, illegal input detected \\(see printed message\\)\\.\\]: 1 warning\\(s\\) for subject\\(s\\): 103$"
    # the GPU methods report their device integrator's step-size failure
    .gpu <- "^\\[IDID=-2, the device integrator step size fell below its minimum\\]: 1 warning\\(s\\) for subject\\(s\\): 103$"
    .own <- c(
      gpuT54 = .gpu,
      gpuVern76 = .gpu,
      gpuRos54p = .gpu,
      "gpuT54+gpuRos54p" = .gpu,
      "gpuVern76+gpuRos54p" = .gpu,
      lsoda = "^DLSODA-",
      lsode = "^DLSODE-",
      bdf = "^DLSODE-",
      liblsoda = .liblsoda,
      liblsodaadj = .liblsoda,
      dop853 = "^\\[exit of dop853 at x = [-0-9.e+]+, step size too small h = [-0-9.e+]+\\]: 1 warning\\(s\\) for subject\\(s\\): 103$"
    )
    # the device integrators report their own step failure
    .gpuOwn <- "^\\[IDID=-2, the device integrator step size fell below its minimum\\]: 1 warning\\(s\\) for subject\\(s\\): 103$"
    .gpuMeths <- c("gpuT54", "gpuVern76", "gpuRos54p", "gpuT54+gpuRos54p", "gpuVern76+gpuRos54p")
    .own <- c(.own, stats::setNames(rep(.gpuOwn, length(.gpuMeths)), .gpuMeths))
    .ownReason <- "lsoda"
    # vv refuses a model whose states are not coordinate-momentum pairs
    .skip <- "vv"
    .meths <- eval(formals(rxode2::rxSolve)$method)
    expect_true(all(.skip %in% .meths))
    .n <- 0L
    for (.meth in setdiff(.meths, .skip)) {
      .m <- .mPlain
      .ref <- .nfSolve(.m, .d[.d$ID != 103, ], .p[.p$ID != 103, ], .meth)
      if (is.character(.ref) && grepl("adjoint expansion", .ref, fixed = TRUE)) {
        .m <- .mAdj
        .ref <- .nfSolve(.m, .d[.d$ID != 103, ], .p[.p$ID != 103, ], .meth)
      }
      expect_true(is.list(.ref), label = .meth)
      if (!is.list(.ref)) {
        next
      }
      .s <- .nfSolve(.m, .d, .p, .meth)
      expect_true(is.list(.s), label = .meth)
      if (!is.list(.s)) {
        next
      }
      .n <- .n + 1L
      .cols <- setdiff(names(.ref$d), c("id", "time"))
      .ok <- .s$d[.s$d$id != "103", .cols, drop = FALSE]
      rownames(.ok) <- NULL
      expect_identical(.ok, .ref$d[, .cols, drop = FALSE], label = .meth)
      # subject 103's states and sensitivities; the adjoint lhs are computed
      # from k and keep their values
      .st <- intersect(.cols, rxModelVars(.m)$state)
      expect_true("y" %in% .st, label = .meth)
      expect_true(all(is.na(as.matrix(.s$d[.s$d$id == "103", .st, drop = FALSE]))), label = .meth)
      expect_identical(unique(.s$w), .msg, label = .meth)
      if (.meth %in% names(.own)) {
        expect_true(grepl(.own[[.meth]], .s$o[1]), label = .meth)
        expect_identical(.s$o[length(.s$o)] == .line, .meth %in% .ownReason, label = .meth)
      } else {
        expect_identical(.noDiag(.s$o), .line, label = .meth)
      }
    }
    expect_identical(.n, length(.meths) - length(.skip))
  })

  test_that("a trial stage's non-finite derivative does not fail a ros4 solve", {
    # a negative trial-stage C makes C^g NaN; rosenbrock4 rejects that step and
    # retries a smaller one, so the solve goes on, as liblsoda's does
    .m <- rxode2("
      d/dt(central) = -ke*central
      C = central/V
      d/dt(E) = kin - kout*E*(1 + Emax*C^g/(EC50^g + C^g))
      E(0) = kin/kout
    ")
    .ev <- et(amt = 100, cmt = "central") |> et(c(0.5, 1, 2, 4, 8, 12, 24, 48, 72, 96, 168))
    .p <- c(ke = 0.3, V = 10, kin = 10, kout = 0.5, Emax = 3, EC50 = 0.2, g = 1.7)
    .w <- capture_warnings(.s <- as.data.frame(rxSolve(.m, .p, .ev, method = "ros4")))
    expect_identical(.w, character(0))
    .ref <- as.data.frame(rxSolve(.m, .p, .ev, method = "liblsoda", atol = 1e-12, rtol = 1e-10))
    expect_equal(.s$E, .ref$E, tolerance = 1e-3)
    expect_equal(.s$E[.s$time == 168], 20, tolerance = 1e-3)
  })

  test_that("a non-finite derivative fails its subject on the steady-state and lagged-dose paths", {
    .d <- data.frame(
      ID = rep(101:104, each = 4),
      TIME = rep(c(0, 0, 1, 2), 4),
      EVID = rep(c(1, 0, 0, 0), 4),
      AMT = rep(c(1, 0, 0, 0), 4),
      CMT = "y"
    )
    .p <- data.frame(ID = 101:104, k = c(1, 1, Inf, 1))
    .msg <- "some ID(s) could not solve the ODEs correctly; These values are replaced with 'NA'"
    .line <- paste0("[solve error: ", .solverFail, "]: 1 warning(s) for subject(s): 103")
    .ss <- .d
    .ss$SS <- rep(c(1, 0, 0, 0), 4)
    .ss$II <- rep(c(12, 0, 0, 0), 4)
    .cases <- list(
      ss = list(m = rxode2("d/dt(y) <- -k * y"), d = .ss),
      lag = list(m = rxode2("d/dt(y) <- -k * y\nalag(y) <- 0.5"), d = .d)
    )
    for (.c in names(.cases)) {
      .m <- .cases[[.c]]$m
      .dd <- .cases[[.c]]$d
      for (.meth in c("rk4", "ros4", "bs", "ab", "trapz")) {
        .lab <- paste(.c, .meth)
        .ref <- .nfSolve(.m, .dd[.dd$ID != 103, ], .p[.p$ID != 103, ], .meth)
        .s <- .nfSolve(.m, .dd, .p, .meth)
        expect_true(is.list(.ref) && is.list(.s), label = .lab)
        if (!is.list(.s) || !is.list(.ref)) {
          next
        }
        .ok <- .s$d[.s$d$id != "103", c("time", "y")]
        rownames(.ok) <- NULL
        expect_identical(.ok, .ref$d[, c("time", "y")], label = .lab)
        expect_true(all(is.na(.s$d$y[.s$d$id == "103"])), label = .lab)
        expect_identical(unique(.s$w), .msg, label = .lab)
        expect_identical(.noDiag(.s$o), .line, label = .lab)
      }
    }
  })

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
    expect_match(
      .o[2],
      "^\\[\\[lsoda\\] trouble from intdy, itask = 4, tout = 0.5\\]: 1 warning\\(s\\) for subject\\(s\\): 2$"
    )
    expect_match(.o[3], "^\\[intdy -- t = [-0-9.e+]+ illegal\\]: 1 warning\\(s\\) for subject\\(s\\): 2$")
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
