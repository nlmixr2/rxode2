#' Add a metabolite compartment
#'
#' Adds a terminal metabolite to a parent model.  A fraction `fm` of the
#' parent's elimination flux forms the metabolite, which has its own
#' clearance (`clm`) and volume (`vm`).  The parent elimination is left
#' unchanged, so `fm < 1` accounts for the parent cleared by other
#' routes.
#'
#' The parent elimination is taken from the model's parameterization:
#' with `parameterization = "clv"` the flux is `(cl / v) * central`;
#' with `"kel"` it is `kel * central`.  `"auto"` (the default) uses
#' `clv` when both variables are present and `kel` otherwise.
#'
#' `fm` is a logit-normal fraction in (0, 1) with an initial value of
#' 0.5.  The added lines are
#' `fm <- expit(logitfm)`,
#' `d/dt(<metab>) <- fm * <parent elimination flux> - (clm / vm) * <metab>`,
#' and the metabolite concentration `<concentration> <- <metab> / vm`.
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
#' @param parameterization how to read the parent elimination:
#'   `"auto"`, `"clv"` or `"kel"`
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
  model
) {
  .useModelAsUi()
  parameterization <- match.arg(parameterization)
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
  .ui <- rxUiDecompress(.ui)
  if (exists("description", envir = .ui$meta)) {
    rm("description", envir = .ui$meta)
  }
  model(.ui) <- .modelLines
  .ui <- rxUiCompress(.ui)
  # ini() can only set an estimate for a model variable, so the expit() line
  # must be in place first
  .iniAddTheta(
    .ui,
    paste0("logit", fm),
    est = 0,
    label = paste0("Fraction of the parent elimination forming ", metab, " (", fm, ")")
  )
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
  model
) {
  .useModelAsUi()
  .ui <- assertRxUi(ui)
  assertCompartmentName(metab)
  assertVariableName(clm)
  assertVariableName(vm)
  assertVariableName(fm)
  assertVariableName(concentration)
  if (!testCompartmentExists(.ui, metab)) {
    stop("no metabolite compartment '", metab, "' is present", call. = FALSE)
  }
  .modelLines <- .rmDdt(.ui$lstExpr, metab)
  .modelLines <- .rmCmtPropLines(.modelLines, metab)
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
  .ui <- rxUiDecompress(.ui)
  if (exists("description", envir = .ui$meta)) {
    rm("description", envir = .ui$meta)
  }
  model(.ui) <- .modelLines
  .ui <- rxUiCompress(.ui)
  rxUiCompress(removeLinesAndInis(.ui, c(clm, vm, fm, paste0("logit", fm))))
}
