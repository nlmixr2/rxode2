#' Add a first-pass effect to a parent-metabolite model
#'
#' Splits an oral dose between the parent's and the metabolite's central
#' compartments, so part of the dose is transformed before it reaches the
#' systemic circulation.  This is the library's first-pass effect: the
#' dose is split with a fraction `fd` going to the parent and `1 - fd`
#' to the metabolite, and each part is absorbed with its own process
#' (`ka`/`kam` for first-order, `tk0`/`tk0m` for zero-order).
#'
#' The dose is recorded on `depot` and split by the
#' `splitInfusionBolus()` directive, so no dose line is duplicated.  The
#' parent route uses the existing depot and `ka`; the metabolite route
#' gets its own depot with `kam` draining into the metabolite's central
#' compartment, or takes the dose directly over `tk0m` for the
#' zero-order route.
#'
#' `fd` is a logit fraction in (0, 1) with an initial value of 0.5, as
#' the library uses.  With `apportionment = FALSE` the split is left to
#' the two absorption rates (`ka` and `kam`); the `fd` fraction is then
#' not used and the two routes are not scaled.
#'
#' @inheritParams addDepot
#' @param metabCentral name of the metabolite's central compartment; it
#'   is created when it does not exist yet
#' @param fd fraction of the dose that reaches the parent
#' @param kam metabolite absorption rate variable
#' @param tk0m zero-order metabolite absorption duration variable
#' @param clm metabolite clearance variable (used when the metabolite's
#'   central compartment is created here)
#' @param vm metabolite volume variable (used when the metabolite's
#'   central compartment is created here)
#' @param absorption `"first"` (first-order `ka`/`kam`) or `"zero"`
#'   (zero-order `tk0`/`tk0m`) absorption for both routes
#' @param apportionment whether the dose is apportioned with `fd`
#' @return a model with a first-pass effect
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
#' pk1cmtDes |> addFirstPassEffect()
#'
addFirstPassEffect <- function(
  ui,
  central = "central",
  depot = "depot",
  metabCentral = "metabCentral",
  ka = "ka",
  kam = "kam",
  tk0m = "tk0m",
  clm = "clm",
  vm = "vmc",
  fd = "fd",
  absorption = c("first", "zero"),
  apportionment = TRUE,
  model
) {
  .useModelAsUi()
  absorption <- match.arg(absorption)
  checkmate::assertFlag(apportionment)
  .ui <- assertRxUi(ui)
  central <- assertCompartmentExists(.ui, central)
  assertCompartmentName(depot)
  assertCompartmentName(metabCentral)
  assertVariableName(ka)
  assertVariableName(kam)
  assertVariableName(tk0m)
  assertVariableName(clm)
  assertVariableName(vm)
  assertVariableName(fd)
  .metabDepot <- paste0(depot, "m")
  .newMetab <- !testCompartmentExists(.ui, metabCentral)
  if (.newMetab) {
    assertVariableNew(.ui, clm)
    assertVariableNew(.ui, paste0("l", clm))
    assertVariableNew(.ui, vm)
    assertVariableNew(.ui, paste0("l", vm))
  }
  .ui <- addLogEstimates(.ui, stats::setNames("Metabolite absorption rate (kam)", kam))
  if (.newMetab) {
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite clearance (Clm)", clm))
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite volume (Vm)", vm))
  }
  if (absorption == "zero") {
    .ui <- addLogEstimates(
      .ui,
      stats::setNames("Metabolite zero-order absorption duration (Tk0m)", tk0m)
    )
  }
  if (apportionment) {
    assertVariableNew(.ui, fd)
    assertVariableNew(.ui, paste0("logit", fd))
  }
  .ui <- .firstPassEffectCompartments(
    .ui,
    central,
    depot,
    metabCentral,
    .metabDepot,
    kam,
    clm,
    vm,
    tk0m,
    absorption
  )
  .ui <- .firstPassEffectSplit(
    .ui,
    central = central,
    depot = depot,
    metabCentral = metabCentral,
    metabDepot = .metabDepot,
    ka = ka,
    kam = kam,
    clm = clm,
    vm = vm,
    tk0m = tk0m,
    fd = fd,
    absorption = absorption,
    apportionment = apportionment
  )
  # ini() can only set an estimate for a model variable, so the expit()
  # line must be in place first
  if (apportionment) {
    .ui <- .iniAddTheta(
      .ui,
      paste0("logit", fd),
      est = 0,
      label = paste0("Fraction of the dose reaching the parent (", fd, ")")
    )
  }
  .ui
}

# the metabolite's central compartment and, for the first-order route, its
# own depot
.firstPassEffectCompartments <- function(ui, central, depot, metabCentral, metabDepot, kam, clm, vm, tk0m, absorption) {
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .new <- list()
  if (absorption == "first") {
    .new <- c(.new, list(str2lang(sprintf("d/dt(%s) <- -%s * %s", metabDepot, kam, metabDepot))))
  }
  .modelLines <- c(.modelLines[seq_len(.w)], .new, .modelLines[-seq_len(.w)])
  ui <- .setModelLines(ui, .modelLines)
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .metabLine <- if (absorption == "first") {
    sprintf(
      "d/dt(%s) <- %s * %s - (%s / %s) * %s",
      metabCentral,
      kam,
      metabDepot,
      clm,
      vm,
      metabCentral
    )
  } else {
    sprintf("d/dt(%s) <- -(%s / %s) * %s", metabCentral, clm, vm, metabCentral)
  }
  .new <- list(str2lang(.metabLine))
  if (absorption == "zero") {
    .new <- c(.new, list(str2lang(sprintf("dur(%s) <- %s", metabCentral, tk0m))))
  }
  .modelLines <- c(.modelLines[seq_len(.w)], .new, .modelLines[-seq_len(.w)])
  .setModelLines(ui, .modelLines)
}

# the dose split and the bioavailability of the two routes
.firstPassEffectSplit <- function(
  ui,
  central,
  depot,
  metabCentral,
  metabDepot,
  ka,
  kam,
  clm,
  vm,
  tk0m,
  fd,
  absorption,
  apportionment
) {
  # the dose is recorded on the parent's depot: it is the source of the
  # split.  For the first-order route the parent's depot is also its own
  # first target and the metabolite's depot the second.  For the
  # zero-order route the metabolite's central compartment takes the dose
  # over tk0m, and a modeled-duration target must come first in the split
  # so that it is promoted to an infusion.
  if (absorption == "first") {
    .splitLine <- sprintf("splitInfusionBolus(%s, %s, %s)", depot, depot, metabDepot)
    .parentTarget <- depot
    .metabTarget <- metabDepot
  } else {
    .splitLine <- sprintf("splitInfusionBolus(%s, %s, %s)", depot, metabCentral, depot)
    .parentTarget <- depot
    .metabTarget <- metabCentral
  }
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, depot)
  .new <- list(str2lang(.splitLine))
  if (apportionment) {
    .new <- c(
      .new,
      list(
        str2lang(sprintf("%s <- expit(logit%s)", fd, fd)),
        str2lang(sprintf("f(%s) <- %s", .parentTarget, fd)),
        str2lang(sprintf("f(%s) <- 1 - %s", .metabTarget, fd))
      )
    )
  }
  .modelLines <- c(.modelLines[seq_len(.w)], .new, .modelLines[-seq_len(.w)])
  .setModelLines(ui, .modelLines)
}
