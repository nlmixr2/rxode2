#' Remove a metabolite compartment
#'
#' Removes the metabolite compartment and the parameters added by
#' [addMetabolite()].  Only the terminal metabolite this function
#' builds is removed.  A fraction-form metabolite leaves the parent as it
#' was; a rate-form one (`transform = "rate"`) also has its `kpm` (and
#' `kmp`) transfer terms removed from the parent ODE, so `central`, `kpm`
#' and `kmp` must match the `addMetabolite()` call.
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
  k12m = "k12m",
  k21m = "k21m",
  vmm = "vmm",
  kmm = "kmm",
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
  assertVariableName(k12m)
  assertVariableName(k21m)
  assertVariableName(vmm)
  assertVariableName(kmm)
  if (!testCompartmentExists(.ui, metab)) {
    stop("no metabolite compartment '", metab, "' is present", call. = FALSE)
  }
  # the metabolite's own ODE tells the two forms apart: the rate form reads
  # kpm (and kmp when reversible), the fraction form reads fm
  .metabVars <- all.vars(.ui$lstExpr[[.whichDdt(.ui$lstExpr, metab)]][[3L]])
  .rate <- kpm %in% .metabVars
  if (!.rate && !(fm %in% .metabVars)) {
    stop(
      "d/dt(",
      metab,
      ") reads neither '",
      fm,
      "' nor '",
      kpm,
      "': pass the fm or kpm used by addMetabolite()",
      call. = FALSE
    )
  }
  .rev <- .rate && kmp %in% .metabVars
  .modelLines <- .rmDdt(.ui$lstExpr, metab)
  .modelLines <- .rmCmtPropLines(.modelLines, metab)
  .rmPar <- c(clm, vm)
  # the metabolite's peripheral compartments and its Michaelis-Menten
  # parameters, when the model has them
  .peripheral <- grep("^metabPeripheral[0-9]+$", .ui$state, value = TRUE)
  if (length(.peripheral) > 0L) {
    for (.p in .peripheral) {
      .modelLines <- .rmDdt(.modelLines, .p)
    }
    .rmPar <- c(.rmPar, k12m, k21m)
  }
  if (vmm %in% .metabVars || kmm %in% .metabVars) {
    .rmPar <- c(.rmPar, vmm, kmm)
  }
  if (.rate) {
    # the rate form also put transfer terms on the parent; drop exactly those
    if (!(central %in% .metabVars)) {
      stop("d/dt(", metab, ") does not read '", central, "': pass the parent as central =", call. = FALSE)
    }
    .transfer <- list(str2lang(paste0(kpm, " * ", central)))
    if (.rev) {
      .transfer <- c(.transfer, list(str2lang(paste0(kmp, " * ", metab))))
    }
    .modelLines <- .dropParentTransfers(.modelLines, central, .transfer)
    .rmPar <- c(.rmPar, kpm, if (.rev) kmp)
  } else {
    .rmPar <- c(.rmPar, fm, paste0("logit", fm))
  }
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
  .left <- Filter(function(l) metab %in% all.vars(l), .modelLines)
  if (length(.left) > 0L) {
    stop(
      "'",
      metab,
      "' is still used after its removal: ",
      paste(vapply(.left, deparse1, character(1)), collapse = "; "),
      call. = FALSE
    )
  }
  .ui <- .setModelLines(.ui, .modelLines)
  rxUiCompress(removeLinesAndInis(.ui, .rmPar))
}
