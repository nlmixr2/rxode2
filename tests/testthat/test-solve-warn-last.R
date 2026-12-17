rxTest({
  # .rxSolveWarnLast(): the lines of the last solve-warning flush, printed or
  # silenced (#2586)
  .fsText <- "d/dt(y) <- -k * y"
  .d <- data.frame(
    ID = rep(1:3, each = 3),
    TIME = rep(c(0, 1, 2), 3),
    EVID = rep(c(1, 0, 0), 3),
    AMT = rep(c(1, 0, 0), 3),
    RATE = 0
  )
  # subject 2 asks for a modeled rate the model does not have
  .d$RATE[.d$ID == 2 & .d$EVID == 1] <- -1
  .reason <- paste0(
    "[solve error: Modeled rate requested in event table, but not in model; use 'rate(cmt) =']: ",
    "1 warning(s) for subject(s): 2"
  )
  .solve <- function(m) {
    suppressWarnings(rxSolve(m, .d, params = c(k = 1), checkModeledRateDur = FALSE))
  }

  test_that("a failed subject's reason line is kept after it prints", {
    .m <- rxode2(.fsText)
    .o <- capture.output(invisible(.solve(.m)))
    expect_identical(.o, .reason)
    expect_identical(.rxSolveWarnLast(), .reason)
    # a solve without warnings leaves no lines
    .o <- capture.output(invisible(rxSolve(.m, .d[.d$ID != 2, ], params = c(k = 1))))
    expect_identical(.o, character(0))
    expect_identical(.rxSolveWarnLast(), character(0))
  })

  test_that("a failed subject's reason line is kept when messages are silenced", {
    # rxode2() under suppressMessages() silences rxode2's printing until the
    # next rxode2() call; the reasons are still recorded
    .m <- suppressMessages(rxode2(.fsText))
    withr::defer(rxSuppressMsg())
    expect_silent(.solve(.m))
    expect_identical(.rxSolveWarnLast(), .reason)
  })

  test_that("a solver failure's lines are kept when messages are silenced", {
    .m <- suppressMessages(rxode2(.fsText))
    withr::defer(rxSuppressMsg())
    .e <- et(amt = 1) |> et(seq(0, 100, by = 10))
    expect_silent(expect_error(rxSolve(.m, .e, params = c(k = 1), maxsteps = 2L), "could not solve"))
    expect_true(any(grepl("^\\[IDID=-1, ", .rxSolveWarnLast())))
    # dop853 reports its own step failures
    expect_silent(expect_error(
      rxSolve(.m, .e, params = c(k = 1), maxsteps = 2L, method = "dop853"),
      "could not solve"
    ))
    expect_true(any(grepl("^\\[exit of dop853 at x = ", .rxSolveWarnLast())))
  })

  test_that("a failed steady state's line is kept when messages are silenced", {
    .m <- suppressMessages(rxode2(.fsText))
    withr::defer(rxSuppressMsg())
    .e <- et(amt = 1, ss = 1, ii = 12) |> et(seq(1, 12, by = 1))
    expect_silent(expect_error(rxSolve(.m, .e, params = c(k = 1), maxsteps = 2L), "could not solve"))
    expect_identical(
      .rxSolveWarnLast(),
      "[IDID=-1, excess work done on this call (perhaps wrong jt).]: 1 warning(s) for subject(s): 1"
    )
  })

  test_that("a failed GPU steady state gives a reason line, silenced or not", {
    .e <- et(amt = 1, ss = 1, ii = 12) |> et(seq(1, 12, by = 1))
    .line <- "[IDID=-1, the device integrator reached mxstep]: 1 warning(s) for subject(s): 1"
    .gpu <- function(m) {
      rxSolve(m, .e, params = c(k = 1), maxsteps = 2L, method = "gpuT54", gpuBackend = "cpu")
    }
    .m <- rxode2(.fsText)
    expect_output(expect_error(.gpu(.m), "could not solve"), .line, fixed = TRUE)
    expect_identical(.rxSolveWarnLast(), .line)
    .m <- suppressMessages(rxode2(.fsText))
    withr::defer(rxSuppressMsg())
    expect_silent(expect_error(.gpu(.m), "could not solve"))
    expect_identical(.rxSolveWarnLast(), .line)
  })

  test_that("a GPU composite probe leaves no line when its stiff solver takes over", {
    .m <- rxode2(.fsText)
    .e <- et(amt = 1, ss = 1, ii = 12) |> et(seq(1, 12, by = 1))
    .gpu <- function(...) {
      rxSolve(.m, .e, params = c(k = 1000), maxsteps = 100L, method = "gpuT54", gpuBackend = "cpu", ...)
    }
    # alone, the GPU method fails this interval
    expect_output(expect_error(.gpu(), "could not solve"), "IDID=-1", fixed = TRUE)
    .r <- .gpu(stiff2 = 13L)
    expect_true(all(is.finite(.r$y)))
    expect_identical(.rxSolveWarnLast(), character(0))
  })

  test_that("an error recorded inside the loop comes after the other subjects' reasons", {
    # hook 3 records an rxode2lincmt-style error from lsoda_prepare() and lets
    # the solve go on (test-parallel-solver-errors.R)
    expect_true(.Call("_rxTestSolveErrHook", .rxode2ptrs(), PACKAGE = "rxode2"))
    .Call("_rxTestParFail", 3L, PACKAGE = "rxode2")
    withr::defer(.Call("_rxTestParFail", 0L, PACKAGE = "rxode2"))
    .m <- rxode2(.fsText)
    expect_output(
      expect_error(.solve(.m), "linCmt test: not enough memory for the rate history"),
      "Modeled rate requested",
      fixed = TRUE
    )
    expect_identical(.rxSolveWarnLast(), .reason)
  })

  test_that("the test flush hooks are read the same way", {
    capture.output(.Call("_rxTestSolveErrPush", c(1073741824L, 2L), PACKAGE = "rxode2"))
    expect_identical(
      .rxSolveWarnLast(),
      paste0(
        "[solve error: forward sensitivities of tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag() ",
        "do not support steady-state doses]: 1 warning(s)"
      )
    )
    # other solve warnings are dropped when silenced, as before
    rxSetSilentErr(1L)
    withr::defer(rxSuppressMsg())
    expect_silent(.Call("_rxTestSolveWarnLabels", c("101", "202"), c(0L, 1L), TRUE, 64L, PACKAGE = "rxode2"))
    expect_identical(.rxSolveWarnLast(), character(0))
    expect_silent(.Call("_rxTestSolveWarnStat", c(1, 2), PACKAGE = "rxode2"))
    expect_identical(.rxSolveWarnLast(), character(0))
    expect_silent(.Call("_rxTestSolveErrPush", c(1073741824L, 2L), PACKAGE = "rxode2"))
    expect_match(.rxSolveWarnLast(), "do not support steady-state doses]: 1 warning(s)", fixed = TRUE)
  })

  test_that("a solve that stops early shows no earlier solve's lines", {
    .m <- rxode2(.fsText)
    capture.output(invisible(.solve(.m)))
    expect_identical(.rxSolveWarnLast(), .reason)
    # no time column
    expect_error(rxSolve(.m, .d[, c("ID", "EVID", "AMT")], params = c(k = 1)), "without event information")
    expect_identical(.rxSolveWarnLast(), character(0))
  })
})
