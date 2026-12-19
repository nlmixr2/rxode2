#' Test driver of the linCmt costate sweep (rxode2LinCmtAdjGrad, inst/include/rxode2LinCmtAdj.h)
#'
#' Solves one subject of a pure `linCmtB()` model with the tape on and returns the gradient of
#' `S = sum_o wPred_o * C_o` over the `cs` parameters, chained by the C entry.  Single subject, one core.
#'
#' @param object model (rxode2 object or text)
#' @param params named parameters
#' @param events event table of one subject
#' @param spec list: `th` (slot values, theta layout), `geo` = c(ncmt, oral, trans, ncs, slotsTv),
#'   `obsRow`, `wPred`, `dslot` (nSlot x ncs, row-major), `doseRec`, `doseInf`, optional `dA`, `dLag`,
#'   `dRate`, `dDur` (nDose x ncs, row-major), `lane`, `wLane`
#' @return list(grad, why, msg, nCalls)
#' @noRd
.rxLinCmtAdjGrad <- function(object, params, events, spec, ...) {
  .Call(`_rxTestLinCmtAdjArm`, spec, PACKAGE = "rxode2")
  .done <- FALSE
  on.exit(if (!.done) .Call(`_rxTestLinCmtAdjResult`, PACKAGE = "rxode2"))
  rxSolve(object, params, events, cores = 1L, returnType = "data.frame", ...)
  .done <- TRUE
  .Call(`_rxTestLinCmtAdjResult`, PACKAGE = "rxode2")
}
