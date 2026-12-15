#' Tangent-block model of the sensitivities `z = (x, S_eta)`
#'
#' The one generator of the rows the exact FOCEI gradient integrates (`z`, the
#' states `x` and their first-order sensitivities `rx__sens_<x>_BY_<eta>__`)
#' together with the tangent blocks of `z` along every eta and every swept
#' theta: `S_theta`, `S_eta,theta` and the symmetric `S_eta_l,eta_m` (one state
#' per unordered pair).  These are exactly `rxGetModel(calcSens = c(eta, theta),
#' calcSens2 = eta)` under rxode2's own naming, so every event jump (bolus F,
#' lag, rate/dur, ss, replace/multiply, reset) is registered by the existing
#' event-sensitivity machinery.  A model without modeled alag/F/rate/dur and
#' mtime() gets the pruned symmetric layout (structurally zero tangents dropped,
#' per-state jump list); one with them the symmetric layout without pruning (the
#' event jumps address the pair grid).  The Laplace information adds its sigma rows on top of this
#' model.
#'
#' @param model rxode2 model (anything `rxModelVars()` accepts; not `linCmt()`, `matExp()` or `indLin()`)
#' @param eta random-effect parameter names
#' @param theta swept theta names (those without an eta that need a direction)
#' @param prune,symmetric build the pruned symmetric layout (default); pruning is
#'   dropped for modeled alag/F/rate/dur and mtime(); `FALSE` forces the dense grid
#' @return list: `model` (model text), `z` (state names of `z`), `tangent`
#'   (state names of the tangent blocks); a pruned (structurally zero) state is
#'   in neither
#' @author Hidde van de Beek
#' @keywords internal
#' @noRd
.rxSensTangent <- function(model, eta, theta = character(0), prune = TRUE, symmetric = prune) {
  force(symmetric)
  eta <- unique(eta)
  theta <- setdiff(unique(theta), eta)
  .mv0 <- rxModelVars(model)
  if (.rxLinNcmt(.mv0)["numLin"] > 0L || length(.mv0$indLin) > 0L) {
    stop("'.rxSensTangent()' does not support linCmt(), matExp() or indLin() models", call. = FALSE)
  }
  if (length(unlist(.rxEventSensProp(.mv0))) || isTRUE(as.integer(.mv0$nMtime) > 0L)) {
    prune <- FALSE
  }
  .old <- options(rxode2.sensPrune = prune, rxode2.sensSymmetric = symmetric)
  on.exit(options(.old))
  .mv <- rxGetModel(.mv0, calcSens = c(eta, theta), calcSens2 = eta, collapseModel = FALSE)
  .st <- .mv$state
  .base <- rxStateOde(.mv0)
  .by <- rep(.rxSensNameSE(eta), each = length(.base))
  .z <- intersect(.st, c(.base, paste0("rx__sens_", rep(.base, times = length(eta)), "_BY_", .by, "__")))
  list(model = unname(.mv$model[["normModel"]]), z = .z, tangent = setdiff(.st, .z))
}
