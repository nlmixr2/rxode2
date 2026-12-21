# Rate-form metabolite (transform = "rate"): a free parent-to-metabolite
# transfer that adds to the parent's total loss, as in the library's
# transfer(from = parent, to = metabolite, kt = Kpm).  Removal drops those
# terms again, so both directions stay symmetric.

.addMetaboliteRate <- function(
  ui,
  central,
  metab,
  clm,
  vm,
  concentration,
  kpm,
  kmp,
  reversible,
  nperipheral = 0L,
  k12m = "k12m",
  k21m = "k21m",
  k13m = "k13m",
  k31m = "k31m",
  elimination = "linear",
  vmm = "vmm",
  kmm = "kmm"
) {
  .names <- c(
    metab,
    if (elimination == "mm") c(vmm, kmm) else clm,
    vm,
    concentration,
    kpm,
    if (reversible) kmp,
    if (nperipheral >= 1L) c(k12m, k21m),
    if (nperipheral >= 2L) c(k13m, k31m)
  )
  if (anyDuplicated(.names)) {
    stop(
      "metabolite names must differ: ",
      paste(unique(.names[duplicated(.names)]), collapse = ", "),
      call. = FALSE
    )
  }
  assertVariableNew(ui, vm)
  assertVariableNew(ui, paste0("l", vm))
  assertVariableNew(ui, kpm)
  assertVariableNew(ui, paste0("l", kpm))
  assertVariableNew(ui, concentration)
  if (reversible) {
    assertVariableNew(ui, kmp)
    assertVariableNew(ui, paste0("l", kmp))
  }
  .kin <- .metabKinetics(
    ui,
    metab = metab,
    clm = clm,
    vm = vm,
    elimination = elimination,
    vmm = vmm,
    kmm = kmm,
    nperipheral = nperipheral,
    k12m = k12m,
    k21m = k21m,
    k13m = k13m,
    k31m = k31m
  )
  .ui <- .kin$ui
  .ui <- addLogEstimates(.ui, stats::setNames("Metabolite volume (Vm)", vm))
  .ui <- addLogEstimates(.ui, stats::setNames("Parent to metabolite rate (Kpm)", kpm))
  if (reversible) {
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite to parent rate (Kmp)", kmp))
  }
  .modelLines <- .ui$lstExpr
  .wc <- .whichDdt(.modelLines, central)
  .rhs <- .modelLines[[.wc]][[3L]]
  .rhs <- .absorptionSubtract(.rhs, str2lang(paste0(kpm, " * ", central)))
  if (reversible) {
    .rhs <- .absorptionAdd(.rhs, str2lang(paste0(kmp, " * ", metab)))
  }
  .modelLines[[.wc]][[3L]] <- .rhs
  .metabRhs <- paste0(kpm, " * ", central, " - ", .kin$elim)
  if (reversible) {
    .metabRhs <- paste0(.metabRhs, " - ", kmp, " * ", metab)
  }
  .metabRhs <- paste0(.metabRhs, .kin$centralExchange)
  .new <- c(
    list(
      str2lang(sprintf("d/dt(%s) <- %s", metab, .metabRhs)),
      str2lang(sprintf("%s <- %s / %s", concentration, metab, vm))
    ),
    .kin$peripheralLines
  )
  .modelLines <- c(.modelLines[seq_len(.wc)], .new, .modelLines[-seq_len(.wc)])
  .setModelLines(.ui, .modelLines)
}

# parent-side transfer terms: (rhs) - term and (rhs) + term
.absorptionSubtract <- function(rhs, term) {
  as.call(list(as.name("-"), rhs, term))
}

.absorptionAdd <- function(rhs, term) {
  as.call(list(as.name("+"), rhs, term))
}

# drop the additive terms equal to `terms` from the ODE of `cmt`, keeping
# the signs and order of the remaining terms
.dropParentTransfers <- function(modelLines, cmt, terms) {
  # a fraction-form metabolite's parent need not be named `cmt`: no ODE, no-op
  .wc <- tryCatch(.whichDdt(modelLines, cmt), error = function(e) integer(0))
  if (length(.wc) != 1L) {
    return(modelLines)
  }
  .rhs <- .dropSumTerms(modelLines[[.wc]][[3L]], terms)
  if (is.null(.rhs)) {
    return(modelLines)
  }
  modelLines[[.wc]][[3L]] <- .rhs
  modelLines
}

# remove the terms of a sum (a - b + c) that match one of `terms`; returns
# NULL when every term is removed
.dropSumTerms <- function(expr, terms) {
  if (!is.call(expr) || !(as.character(expr[[1L]]) %in% c("+", "-")) || length(expr) != 3L) {
    return(if (any(vapply(terms, function(t) identical(expr, t), logical(1)))) NULL else expr)
  }
  .left <- .dropSumTerms(expr[[2L]], terms)
  .rightMatch <- any(vapply(terms, function(t) identical(expr[[3L]], t), logical(1)))
  if (.rightMatch) {
    return(.left)
  }
  .right <- .dropSumTerms(expr[[3L]], terms)
  if (is.null(.left)) {
    return(if (as.character(expr[[1L]]) == "-") as.call(list(as.name("-"), .right)) else .right)
  }
  if (is.null(.right)) {
    return(.left)
  }
  as.call(list(expr[[1L]], .left, .right))
}
