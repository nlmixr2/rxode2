# Rate-form metabolite (transform = "rate"): a free parent-to-metabolite
# transfer that adds to the parent's total loss, as in the library's
# transfer(from = parent, to = metabolite, kt = Kpm).  Removal drops those
# terms again, so both directions stay symmetric.

# Rate form: a free parent-to-metabolite transfer kpm (and optional kmp back
# transfer) that adds to the parent's total loss, as in the library's
# transfer(from = parent, to = metabolite, kt = Kpm)
.addMetaboliteRate <- function(ui, central, metab, clm, vm, concentration, kpm, kmp, reversible) {
  assertVariableNew(ui, clm)
  assertVariableNew(ui, paste0("l", clm))
  assertVariableNew(ui, vm)
  assertVariableNew(ui, paste0("l", vm))
  assertVariableNew(ui, kpm)
  assertVariableNew(ui, paste0("l", kpm))
  assertVariableNew(ui, concentration)
  if (reversible) {
    assertVariableNew(ui, kmp)
    assertVariableNew(ui, paste0("l", kmp))
  }
  .ui <- addLogEstimates(ui, stats::setNames("Metabolite clearance (Clm)", clm))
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
  .metabRhs <- paste0(kpm, " * ", central, " - (", clm, " / ", vm, ") * ", metab)
  if (reversible) {
    .metabRhs <- paste0(.metabRhs, " - ", kmp, " * ", metab)
  }
  .new <- list(
    str2lang(sprintf("d/dt(%s) <- %s", metab, .metabRhs)),
    str2lang(sprintf("%s <- %s / %s", concentration, metab, vm))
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
  .wc <- .whichDdt(modelLines, cmt)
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
