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
#' @param nperipheral number of peripheral metabolite compartments (0, 1
#'   or 2), exchanging with the metabolite's central compartment
#' @param k12m metabolite central-to-peripheral exchange rate
#' @param k21m metabolite peripheral-to-central exchange rate
#' @param elimination the metabolite's elimination: `"linear"` (`clm`
#'   over `vm`) or `"mm"` (Michaelis-Menten with `vmm` and `kmm`)
#' @param vmm metabolite maximum elimination rate (`elimination = "mm"`)
#' @param kmm metabolite Michaelis-Menten constant (`elimination = "mm"`)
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
  nperipheral = 0L,
  k12m = "k12m",
  k21m = "k21m",
  elimination = c("linear", "mm"),
  vmm = "vmm",
  kmm = "kmm",
  model
) {
  .useModelAsUi()
  parameterization <- match.arg(parameterization)
  transform <- match.arg(transform)
  elimination <- match.arg(elimination)
  checkmate::assertIntegerish(nperipheral, lower = 0L, upper = 2L, len = 1L, any.missing = FALSE)
  nperipheral <- as.integer(nperipheral)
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
  assertVariableName(k12m)
  assertVariableName(k21m)
  assertVariableName(vmm)
  assertVariableName(kmm)
  checkmate::assertFlag(reversible)
  for (.v in c(k12m, k21m, paste0("l", k12m), paste0("l", k21m))) {
    if (testVariableExists(.ui, .v)) {
      stop("'", .v, "' is already present in the model", call. = FALSE)
    }
  }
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
  # the metabolite's elimination: linear (clm/vm) or Michaelis-Menten
  if (elimination == "mm") {
    assertVariableNew(.ui, vmm)
    assertVariableNew(.ui, paste0("l", vmm))
    assertVariableNew(.ui, kmm)
    assertVariableNew(.ui, paste0("l", kmm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite maximum rate (Vmm)", vmm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite Michaelis-Menten constant (Kmm)", kmm))
    # the Michaelis-Menten rate is Vmm*C/(Km + C) with C the metabolite
    # concentration; the amount rate multiplies it by the volume
    .metabElim <- sprintf(
      "(%s * (%s / %s))/(%s + (%s / %s)) * %s",
      vmm,
      metab,
      vm,
      kmm,
      metab,
      vm,
      vm
    )
    # the amount rate is Vmm*C/(Km + C) with C the metabolite
    # concentration, times the metabolite volume
  } else {
    .metabElim <- sprintf("(%s / %s)", clm, vm)
  }
  # the metabolite's peripheral compartments exchange with the central one
  .peripheral <- if (nperipheral > 0L) paste0("metabPeripheral", seq_len(nperipheral)) else character(0)
  if (nperipheral > 0L) {
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite central to peripheral rate (k12m)", k12m))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite peripheral to central rate (k21m)", k21m))
  }
  .modelLines <- .ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .new <- list(str2lang(sprintf("%s <- expit(logit%s)", fm, fm)))
  # the metabolite central ODE: formation, elimination and the exchange
  .metabRhs <- if (elimination == "mm") {
    sprintf("%s * %s - %s", fm, .flux, .metabElim)
  } else {
    sprintf("%s * %s - %s * %s", fm, .flux, .metabElim, metab)
  }
  for (.i in seq_along(.peripheral)) {
    .metabRhs <- sprintf("%s - %s * %s + %s * %s", .metabRhs, k12m, metab, k21m, .peripheral[.i])
  }
  .new <- c(
    .new,
    list(str2lang(sprintf("d/dt(%s) <- %s", metab, .metabRhs))),
    list(str2lang(sprintf("%s <- %s / %s", concentration, metab, vm)))
  )
  # the peripheral compartments
  for (.i in seq_along(.peripheral)) {
    .new <- c(
      .new,
      list(str2lang(sprintf(
        "d/dt(%s) <- %s * %s - %s * %s",
        .peripheral[.i],
        k12m,
        metab,
        k21m,
        .peripheral[.i]
      )))
    )
  }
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
