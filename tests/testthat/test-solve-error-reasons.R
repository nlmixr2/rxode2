rxTest({
  # the solve-error test hook: _rxTestSolveErrPush(err) resets the aggregator,
  # pushes the reasons err's bits stand for (no subject) and flushes
  .errPush <- function(err) {
    capture.output(invisible(.Call("_rxTestSolveErrPush", as.integer(err), PACKAGE = "rxode2")))
  }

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
        "forward sensitivities of tafd()/tfirst() of a dose with a modeled alag() ",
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
        "forward sensitivities of tad()/tlast() of a dose with a modeled alag() support at most 16 lagged ",
        "steady-state records whose doses are still to arrive, and 8 compartments dosed by one steady state"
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
    expect_identical(unname(.extBits), 2^(seq_along(.extTexts) - 1))
    .rxErrExt <- bitwShiftL(1L, 30L)
    for (.k in seq_along(.extBits)) {
      expect_identical(
        .errPush(c(.rxErrExt, as.integer(.extBits[[.k]]))),
        paste0("[solve error: ", .extTexts[.k], "]: 1 warning(s)"),
        label = names(.extBits)[.k]
      )
    }
    expect_identical(.errPush(c(.rxErrExt, 4096L)), "[solve error: extended code 4096]: 1 warning(s)")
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
})
