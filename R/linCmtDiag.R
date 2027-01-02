# Internal counters and test hooks that forward to rxode2lincmt

#' Read (and optionally reset) the amortized linCmt() sequential counters
#'
#' @param reset logical; when TRUE zero the counters after reading
#' @return named integer vector: seqFullRows (kept for compatibility; the
#'   one kernel always reports 0), valueCompute (value executions that solved
#'   the row), valueRestore (value executions that restored an
#'   already-solved row), memoHit (value executions short-circuited by the
#'   last-row memo), valueLite (already-solved value re-executions served
#'   by the thin fx-plus-scaling path with the Jacobian restore skipped),
#'   dualRows (rows solved by one multi-direction pass)
#' @keywords internal
#' @export
linCmtSeqStats <- function(reset = FALSE) {
  rxode2lincmt::.linCmtSeqStats(reset)
}

#' Toggle the linCmt() carry-advance runtime fast path (test/benchmark hook)
#'
#' @param enable logical; new state
#' @return the previous state, invisibly
#' @keywords internal
#' @export
linCmtCarrySetFast <- function(enable) {
  rxode2lincmt::.linCmtCarrySetFast(enable)
}

#' Highest carry sentinel `linCmtB(which1 = -k)` this build understands
#'
#' nlmixr2est gates its carry codegen on this: `-8` (the fast-path pin an
#' event-modifier jump needs) is only emitted when the loaded rxode2 has it.
#' @return integer, the magnitude of the most negative carry sentinel
#' @keywords internal
#' @export
linCmtCarrySentinelMax <- function() {
  rxode2lincmt::.linCmtCarrySentinelMax()
}

#' Carry pairs a linCmt() model can carry at once
#'
#' The `linCmt()` sensitivity carry is kept in each model's solve buffer
#' (`ind->solve`), sized to the pairs the model uses, so there is no cap:
#' this is `.Machine$integer.max`, or 8 with an rxode2lincmt that only knows
#' the fixed array.  nlmixr2est keeps a model's carry within it.
#' @return integer
#' @keywords internal
#' @export
linCmtCarryMaxPairs <- function() {
  rxode2lincmt::.linCmtCarryMaxPairs()
}

#' Read (and optionally reset) the linCmt() carry-advance fast-path counters
#'
#' @param reset logical; when TRUE zero the counters after reading
#' @return named numeric vector: advCalls (every which1=-5 invocation),
#'   advFast (subset that took the constant-theta skip)
#' @keywords internal
#' @export
linCmtCarryFastStats <- function(reset = FALSE) {
  rxode2lincmt::.linCmtCarryFastStats(reset)
}

# Internal test/benchmark hooks into rxode2lincmt's per-row kernel
linCmtModelDouble <- function(
  dt,
  p1,
  v1,
  p2,
  p3,
  p4,
  p5,
  ka,
  alastNV,
  rateNV,
  ncmt,
  oral0,
  trans,
  deriv,
  type,
  tau,
  tinf,
  amt,
  bolusCmt,
  ndiff,
  sensType = 3L,
  sensH = 0.001
) {
  rxode2lincmt::linCmtModelDouble(
    dt,
    p1,
    v1,
    p2,
    p3,
    p4,
    p5,
    ka,
    alastNV,
    rateNV,
    ncmt,
    oral0,
    trans,
    deriv,
    type,
    tau,
    tinf,
    amt,
    bolusCmt,
    ndiff,
    sensType,
    sensH
  )
}

linCmtCarryLiveTest <- function(id, t, tPrior, theta, ncmt, oral0, trans, which1, which2, addVal = NULL) {
  rxode2lincmt::.linCmtCarryLiveTest(id, t, tPrior, theta, ncmt, oral0, trans, which1, which2, addVal)
}

linCmtBSensTypesSeen <- function(reset) {
  rxode2lincmt::.linCmtBSensTypesSeen(reset)
}

linCmtBThreadsSeen <- function(reset) {
  rxode2lincmt::.linCmtBThreadsSeen(reset)
}
