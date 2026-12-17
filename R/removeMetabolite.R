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
  k13m = "k13m",
  k31m = "k31m",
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
  assertVariableName(k13m)
  assertVariableName(k31m)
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
  # the metabolite's elimination: Michaelis-Menten when its ODE reads both
  # vmm and kmm, otherwise the linear clm / vm
  .mm <- vmm %in% .metabVars && kmm %in% .metabVars
  .rmPar <- c(if (.mm) c(vmm, kmm) else clm, vm)
  .periph <- .metabPeripheralsOf(.ui, metab, .metabVars, list(c(k12m, k21m), c(k13m, k31m)))
  for (.p in .periph$peripheral) {
    .modelLines <- .rmDdt(.modelLines, .p)
    .modelLines <- .rmCmtPropLines(.modelLines, .p)
  }
  .rmPar <- c(.rmPar, .periph$rates)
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

# this metabolite's own peripheral compartments: named for it, read in its
# ODE and exchanging with it; anything else named like a peripheral belongs
# to another metabolite and is left alone
.metabPeripheralsOf <- function(ui, metab, metabVars, rates) {
  .peripheral <- character(0)
  .rates <- character(0)
  for (.i in seq_along(rates)) {
    .p <- paste0(metab, "Peripheral", .i)
    if (!(.p %in% ui$state) || !(.p %in% metabVars)) {
      next
    }
    if (!(metab %in% all.vars(ui$lstExpr[[.whichDdt(ui$lstExpr, .p)]][[3L]]))) {
      next
    }
    .peripheral <- c(.peripheral, .p)
    .rates <- c(.rates, rates[[.i]])
  }
  list(peripheral = .peripheral, rates = .rates)
}
