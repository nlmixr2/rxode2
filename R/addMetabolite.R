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
#' In both forms the concentration is `<concentration> <- <metab> / vm`,
#' `nperipheral` adds metabolite peripheral compartments exchanging with
#' it (`k12m`/`k21m`, and `k13m`/`k31m` for the second), and
#' `elimination = "mm"` replaces the linear `(clm / vm) * <metab>` loss
#' with the Michaelis-Menten `vmm * C / (kmm + C) * vm`, `C` the
#' metabolite concentration.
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
#'   or 2), exchanging with the metabolite's central compartment; they are
#'   named `<metab>Peripheral1` and `<metab>Peripheral2`
#' @param k12m metabolite central to first peripheral exchange rate
#' @param k21m metabolite first peripheral to central exchange rate
#' @param k13m metabolite central to second peripheral exchange rate
#'   (`nperipheral = 2`)
#' @param k31m metabolite second peripheral to central exchange rate
#'   (`nperipheral = 2`)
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
  k13m = "k13m",
  k31m = "k31m",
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
  assertVariableName(k13m)
  assertVariableName(k31m)
  assertVariableName(vmm)
  assertVariableName(kmm)
  checkmate::assertFlag(reversible)
  # the metabolite kinetics, built by .metabKinetics() in each transform
  kinArgs <- list(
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
      reversible = reversible,
      nperipheral = nperipheral,
      k12m = k12m,
      k21m = k21m,
      k13m = k13m,
      k31m = k31m,
      elimination = elimination,
      vmm = vmm,
      kmm = kmm,
      kinArgs = kinArgs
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
  assertVariableNew(.ui, vm)
  assertVariableNew(.ui, paste0("l", vm))
  assertVariableNew(.ui, fm)
  assertVariableNew(.ui, paste0("logit", fm))
  assertVariableNew(.ui, concentration)
  .kin <- do.call(.metabKinetics, c(list(.ui), kinArgs))
  .ui <- .kin$ui
  .ui <- addLogEstimates(.ui, stats::setNames("Metabolite volume (Vm)", vm))
  .modelLines <- .ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .new <- list(str2lang(sprintf("%s <- expit(logit%s)", fm, fm)))
  # the metabolite central ODE: formation, elimination and the exchange
  .metabRhs <- paste0(sprintf("%s * %s - %s", fm, .flux, .kin$elim), .kin$centralExchange)
  .new <- c(
    .new,
    list(str2lang(sprintf("d/dt(%s) <- %s", metab, .metabRhs))),
    list(str2lang(sprintf("%s <- %s / %s", concentration, metab, vm))),
    .kin$peripheralLines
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

#' The metabolite's elimination and peripheral kinetics
#'
#' Shared by both `addMetabolite()` transforms: it adds the elimination
#' (and peripheral) estimates to the model and returns the amount-rate
#' elimination term, the exchange terms for the metabolite's central ODE
#' and the peripheral ODE lines.
#'
#' @inheritParams addMetabolite
#' @return list with `ui`, `elim`, `centralExchange`, `peripheralLines`
#'   and `peripheral` (the compartment names)
#' @noRd
#' @author Matthew L. Fidler
.metabKinetics <- function(
  ui,
  metab,
  clm,
  vm,
  elimination,
  vmm,
  kmm,
  nperipheral,
  k12m,
  k21m,
  k13m,
  k31m
) {
  .ui <- ui
  # the metabolite's elimination: linear (clm/vm) or Michaelis-Menten
  if (elimination == "mm") {
    assertVariableNew(.ui, vmm)
    assertVariableNew(.ui, paste0("l", vmm))
    assertVariableNew(.ui, kmm)
    assertVariableNew(.ui, paste0("l", kmm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite maximum rate (Vmm)", vmm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite Michaelis-Menten constant (Kmm)", kmm))
    # the amount rate is Vmm*C/(Kmm + C) times the metabolite volume, with
    # C the metabolite concentration
    .elim <- sprintf(
      "(%s * (%s / %s))/(%s + (%s / %s)) * %s",
      vmm,
      metab,
      vm,
      kmm,
      metab,
      vm,
      vm
    )
  } else {
    assertVariableNew(.ui, clm)
    assertVariableNew(.ui, paste0("l", clm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite clearance (Clm)", clm))
    .elim <- sprintf("(%s / %s) * %s", clm, vm, metab)
  }
  # the metabolite's peripheral compartments exchange with its central one;
  # the second peripheral has its own rates, as peripheral2 does for the parent
  .peripheral <- character(0)
  .kIn <- character(0)
  .kOut <- character(0)
  if (nperipheral >= 1L) {
    .peripheral <- paste0(metab, "Peripheral1")
    .kIn <- k12m
    .kOut <- k21m
  }
  if (nperipheral >= 2L) {
    .peripheral <- c(.peripheral, paste0(metab, "Peripheral2"))
    .kIn <- c(.kIn, k13m)
    .kOut <- c(.kOut, k31m)
  }
  if (anyDuplicated(c(.kIn, .kOut)) > 0L) {
    stop(
      "the metabolite exchange rates must differ: ",
      paste(unique(c(.kIn, .kOut)[duplicated(c(.kIn, .kOut))]), collapse = ", "),
      call. = FALSE
    )
  }
  for (.p in .peripheral) {
    if (testCompartmentExists(.ui, .p)) {
      stop("compartment '", .p, "' already exists", call. = FALSE)
    }
    assertVariableNew(.ui, .p)
  }
  for (.i in seq_along(.peripheral)) {
    assertVariableNew(.ui, .kIn[.i])
    assertVariableNew(.ui, paste0("l", .kIn[.i]))
    assertVariableNew(.ui, .kOut[.i])
    assertVariableNew(.ui, paste0("l", .kOut[.i]))
    .ui <- addLogEstimates(
      .ui,
      stats::setNames(
        sprintf("Metabolite central to peripheral %d rate (%s)", .i, .kIn[.i]),
        .kIn[.i]
      )
    )
    .ui <- addLogEstimates(
      .ui,
      stats::setNames(
        sprintf("Metabolite peripheral %d to central rate (%s)", .i, .kOut[.i]),
        .kOut[.i]
      )
    )
  }
  .centralExchange <- ""
  .lines <- list()
  for (.i in seq_along(.peripheral)) {
    .centralExchange <- paste0(
      .centralExchange,
      sprintf(" - %s * %s + %s * %s", .kIn[.i], metab, .kOut[.i], .peripheral[.i])
    )
    .lines <- c(
      .lines,
      list(str2lang(sprintf(
        "d/dt(%s) <- %s * %s - %s * %s",
        .peripheral[.i],
        .kIn[.i],
        metab,
        .kOut[.i],
        .peripheral[.i]
      )))
    )
  }
  list(
    ui = .ui,
    elim = .elim,
    centralExchange = .centralExchange,
    peripheralLines = .lines,
    peripheral = .peripheral
  )
}
