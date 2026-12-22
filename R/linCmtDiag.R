# Internal counters and test hooks that forward to rxode2lincmt

#' Force the delta-keyed exponential memo on or off (tests/benchmarks)
#'
#' @param on integer: 1 forces the memo on, 0 forces it off, -1 (the
#'   default) follows the RX_LINCMT_DELTA_MEMO environment latch read at
#'   window-fill time
#' @return the previous setting, invisibly usable to restore it
#' @keywords internal
#' @export
linCmtDeltaMemo <- function(on = -1L) {
  rxode2lincmt::.linCmtDeltaMemo(on)
}

#' Read (and optionally reset) the amortized linCmt() sequential counters
#'
#' @param reset logical; when TRUE zero the counters after reading
#' @return named integer vector: windows (window-constant recomputations),
#'   seqTailRows (rows evaluated from the window's dt-dependent tail),
#'   seqFullRows (rows that fell back to the full forward evaluator),
#'   valueCompute (value executions that solved the row),
#'   valueRestore (value executions that restored an already-solved row),
#'   memoHit (value executions short-circuited by the last-row memo),
#'   valueLite (already-solved value re-executions served by the thin
#'   fx-plus-scaling path with the Jacobian restore skipped),
#'   expBuild (delta-keyed exponential-memo builds: one per distinct row
#'   gap per theta window), expHit (rows whose exponentials came from the
#'   delta memo; disable with RX_LINCMT_DELTA_MEMO=off), expSolo (of
#'   those builds, the ones that went to the within-row slot the guard
#'   keeps serving after it stops speculating), dualRows (rows
#'   whose tail took one multi-direction pass, linCmtSensType="ADm"),
#'   phiAnalyticRows (rows propagated through the closed-form transition
#'   matrix; RX_LINCMT_PHI=2)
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
