#' Remove a metabolite compartment
#'
#' Removes the metabolite compartment and the parameters added by
#' [addMetabolite()].  Only the terminal metabolite this function
#' builds is removed; the parent model is left as it was.
#'
#' @inheritParams addMetabolite
#' @return a model without the metabolite compartment
#' @family Metabolite building blocks
#' @export
#' @author Matthew L. Fidler
removeMetabolite <- function(
  ui,
  metab = "metab",
  clm = "clm",
  vm = "vmc",
  fm = "fm",
  concentration = "Cm",
  central = "central",
  kpm = "kpm",
  kmp = "kmp",
  model
) {
  .useModelAsUi()
  .ui <- assertRxUi(ui)
  assertCompartmentName(metab)
  assertVariableName(clm)
  assertVariableName(vm)
  assertVariableName(fm)
  assertVariableName(concentration)
  assertVariableName(kpm)
  assertVariableName(kmp)
  if (!testCompartmentExists(.ui, metab)) {
    stop("no metabolite compartment '", metab, "' is present", call. = FALSE)
  }
  .modelLines <- .rmDdt(.ui$lstExpr, metab)
  .modelLines <- .rmCmtPropLines(.modelLines, metab)
  # a rate-form metabolite also added transfer terms to the parent (and to
  # the metabolite's own ODE, already removed above); drop exactly those
  .transfer <- list(
    str2lang(paste0(kpm, " * ", central)),
    str2lang(paste0(kmp, " * ", metab))
  )
  .modelLines <- .dropParentTransfers(.modelLines, central, .transfer)
  # the fm line is dropped by removeLinesAndInis() below
  .conc <- list(
    str2lang(sprintf("%s <- %s / %s", concentration, metab, vm)),
    str2lang(sprintf("%s = %s / %s", concentration, metab, vm))
  )
  .modelLines <- Filter(
    function(l) {
      !any(vapply(.conc, function(e) identical(l, e), logical(1), USE.NAMES = FALSE))
    },
    .modelLines
  )
  .ui <- .setModelLines(.ui, .modelLines)
  rxUiCompress(removeLinesAndInis(
    .ui,
    c(clm, vm, fm, paste0("logit", fm), kpm, kmp)
  ))
}
