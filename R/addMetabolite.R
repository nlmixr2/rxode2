#' Add a metabolite compartment
#'
#' Adds a terminal metabolite compartment.  With `transform = "fraction"`
#' (the default) a logit-normal fraction `fm` (initial 0.5) of the parent
#' elimination flux, `(cl / v) * central` (`"clv"`) or `kel * central`
#' (`"kel"`; `"auto"` uses `clv` when both variables exist), forms the
#' metabolite: `d/dt(<metab>) <- fm * <flux> - (clm / vm) * <metab>`.  The
#' parent elimination is unchanged, so `fm < 1` is parent cleared by other
#' routes.
#'
#' With `transform = "rate"` the transformation is a free first-order rate
#' `kpm` (parent to metabolite) that adds to the parent's total loss:
#' `d/dt(<central>) <- ... - kpm * <central>` and
#' `d/dt(<metab>) <- kpm * <central> - (clm / vm) * <metab>`.  With
#' `reversible = TRUE` a back-transformation `kmp` returns metabolite to
#' parent: `+ kmp * <metab>` on the parent and `- kmp * <metab>` on the
#' metabolite.  The parent elimination is not read in this form.
#'
#' In both forms the concentration is `<concentration> <- <metab> / vm`.
#'
#' @inheritParams addDepot
#' @param metab name of the metabolite compartment
#' @param cl parent clearance variable (`clv` parameterization)
#' @param v parent central volume variable (`clv` parameterization)
#' @param kel parent elimination rate variable (`kel` parameterization)
#' @param clm metabolite clearance variable
#' @param vm metabolite volume variable
#' @param fm fraction of the parent elimination that forms the
#'   metabolite
#' @param concentration metabolite concentration variable name
#' @param parameterization how to read the parent elimination for
#'   `transform = "fraction"`: `"auto"`, `"clv"` or `"kel"`
#' @param transform `"fraction"` (formation as a fraction of the parent
#'   elimination) or `"rate"` (formation as a free transfer rate)
#' @param kpm parent-to-metabolite transfer rate variable (`transform =
#'   "rate"`)
#' @param kmp metabolite-to-parent back-transfer rate variable (`transform =
#'   "rate"` with `reversible = TRUE`)
#' @param reversible whether metabolite back-transforms to parent
#'   (`transform = "rate"` only)
#' @return a model with the metabolite compartment
#' @family Metabolite building blocks
#' @export
#' @author Matthew L. Fidler
#' @examples
#' pk1cmtDes <- function() {
#'   ini({
#'     lka <- 0.45; label("Absorption rate (Ka)")
#'     lcl <- 1; label("Clearance (CL)")
#'     lvc <- 3.45; label("Central volume of distribution (V)")
#'     propSd <- 0.5; label("Proportional residual error (fraction)")
#'   })
#'   model({
#'     ka <- exp(lka)
#'     cl <- exp(lcl)
#'     vc <- exp(lvc)
#'     kel <- cl / vc
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - kel * central
#'     Cc <- central / vc
#'     Cc ~ prop(propSd)
#'   })
#' }
#'
#' pk1cmtDes |> addMetabolite()
#'
addMetabolite <- function(
  ui,
  central = "central",
  metab = "metab",
  cl = "cl",
  v = "vc",
  kel = "kel",
  clm = "clm",
  vm = "vmc",
  fm = "fm",
  concentration = "Cm",
  parameterization = c("auto", "clv", "kel"),
  transform = c("fraction", "rate"),
  kpm = "kpm",
  kmp = "kmp",
  reversible = FALSE,
  model
) {
  .useModelAsUi()
  parameterization <- match.arg(parameterization)
  transform <- match.arg(transform)
  .ui <- assertRxUi(ui)
  central <- assertCompartmentExists(.ui, central)
  assertCompartmentName(metab)
  if (testCompartmentExists(.ui, metab)) {
    stop("compartment '", metab, "' already exists", call. = FALSE)
  }
  assertVariableName(cl)
  assertVariableName(v)
  assertVariableName(kel)
  assertVariableName(clm)
  assertVariableName(vm)
  assertVariableName(fm)
  assertVariableName(concentration)
  assertVariableName(kpm)
  assertVariableName(kmp)
  checkmate::assertFlag(reversible)
  if (transform == "rate") {
    return(.addMetaboliteRate(
      .ui,
      central = central,
      metab = metab,
      clm = clm,
      vm = vm,
      concentration = concentration,
      kpm = kpm,
      kmp = kmp,
      reversible = reversible
    ))
  }
  if (reversible) {
    stop("a reversible metabolite needs transform = \"rate\"", call. = FALSE)
  }
  if (parameterization == "auto") {
    if (testVariableExists(.ui, cl) && testVariableExists(.ui, v)) {
      parameterization <- "clv"
    } else if (testVariableExists(.ui, kel)) {
      parameterization <- "kel"
    } else {
      stop(
        "cannot find the parent elimination: the model has neither '",
        cl,
        "'/'",
        v,
        "' nor '",
        kel,
        "'",
        call. = FALSE
      )
    }
  }
  if (parameterization == "clv") {
    if (!testVariableExists(.ui, cl) || !testVariableExists(.ui, v)) {
      stop(
        "the 'clv' parameterization needs both '",
        cl,
        "' and '",
        v,
        "' in the model",
        call. = FALSE
      )
    }
    .flux <- sprintf("(%s / %s) * %s", cl, v, central)
  } else {
    if (!testVariableExists(.ui, kel)) {
      stop("the 'kel' parameterization needs '", kel, "' in the model", call. = FALSE)
    }
    .flux <- sprintf("%s * %s", kel, central)
  }
  assertVariableNew(.ui, clm)
  assertVariableNew(.ui, paste0("l", clm))
  assertVariableNew(.ui, vm)
  assertVariableNew(.ui, paste0("l", vm))
  assertVariableNew(.ui, fm)
  assertVariableNew(.ui, paste0("logit", fm))
  assertVariableNew(.ui, concentration)
  .ui <- addLogEstimates(.ui, stats::setNames("Metabolite clearance (Clm)", clm))
  .ui <- addLogEstimates(.ui, stats::setNames("Metabolite volume (Vm)", vm))
  .modelLines <- .ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .new <- list(
    str2lang(sprintf("%s <- expit(logit%s)", fm, fm)),
    str2lang(sprintf(
      "d/dt(%s) <- %s * %s - (%s / %s) * %s",
      metab,
      fm,
      .flux,
      clm,
      vm,
      metab
    )),
    str2lang(sprintf("%s <- %s / %s", concentration, metab, vm))
  )
  .modelLines <- c(.modelLines[seq_len(.w)], .new, .modelLines[-seq_len(.w)])
  .ui <- .setModelLines(.ui, .modelLines)
  # ini() can only set an estimate for a model variable, so the expit() line
  # must be in place first
  .iniAddTheta(
    .ui,
    paste0("logit", fm),
    est = 0,
    label = paste0("Fraction of the parent elimination forming ", metab, " (", fm, ")")
  )
}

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
