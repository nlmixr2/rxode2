# Shared by the test-solve-failed-subject.R family (failure isolation, failure
# texts, adjoint, non-finite derivatives, reason flushing)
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

# the solve-error test hook _rxTestSolveWarnFlush() flushes, as an
# ind_solve() caller does (the reasons' texts: test-solve-error-reasons.R)
.flush <- function() capture.output(invisible(.Call("_rxTestSolveWarnFlush", PACKAGE = "rxode2")))
.cap <- function(expr) capture.output(invisible(expr))
.solverFail <- "the ODE solver failed (an exception, or a step it could not take)"
.rateReason <- "[solve error: Modeled rate requested in event table, but not in model; use 'rate(cmt) =']: "
