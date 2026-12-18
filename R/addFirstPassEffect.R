#' Add a first-pass effect to a parent-metabolite model
#'
#' Splits an oral dose between the parent's and the metabolite's central
#' compartments, so part of the dose is transformed before it reaches the
#' systemic circulation: a logit fraction `fd` (initial 0.5) goes to the
#' parent through `depot` and `ka`, and `1 - fd` to the metabolite, either
#' through its own depot drained at `kam` (`absorption = "first"`) or
#' directly into its central compartment over `tk0m`
#' (`absorption = "zero"`).  One dose record on `depot` feeds both routes
#' through `splitInfusionBolus()`.  An existing metabolite compartment
#' keeps its equation, with the absorbed input added.  With
#' `apportionment = FALSE` (first-order only) there is no `fd`: the parent's
#' depot drains into both compartments at `ka` and `kam`, so the parent's
#' share is `ka / (ka + kam)`.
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
#' @param absorption `"first"` (first-order `kam`) or `"zero"`
#'   (zero-order `tk0m`) absorption of the metabolite route; the parent
#'   route keeps the first-order `ka`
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
  if (!apportionment && absorption == "zero") {
    stop(
      "apportionment = FALSE needs absorption = \"first\": a zero-order route cannot split the dose by rate",
      call. = FALSE
    )
  }
  if (!is.null(.absorptionSplitLine(.ui))) {
    stop("the model already has a split directive", call. = FALSE)
  }
  .metabDepot <- paste0(depot, "m")
  if (absorption == "first" && apportionment) {
    assertCompartmentNew(.ui, .metabDepot)
  }
  .abs <- if (absorption == "first") kam else tk0m
  assertVariableNew(.ui, .abs)
  assertVariableNew(.ui, paste0("l", .abs))
  .newMetab <- !testCompartmentExists(.ui, metabCentral)
  if (absorption == "zero" && !.newMetab) {
    # the zero-order route sets dur(metabCentral); another dur() or rate()
    # there would override it
    .cp <- .ui$props$cmtProp
    if (!is.null(.cp) && any(.cp$Compartment == metabCentral & .cp$Property %in% c("dur", "rate"))) {
      stop("'", metabCentral, "' already has a modeled dur() or rate()", call. = FALSE)
    }
  }
  if (.newMetab) {
    assertVariableNew(.ui, clm)
    assertVariableNew(.ui, paste0("l", clm))
    assertVariableNew(.ui, vm)
    assertVariableNew(.ui, paste0("l", vm))
  }
  if (apportionment) {
    assertVariableNew(.ui, fd)
    assertVariableNew(.ui, paste0("logit", fd))
    .assertNoBioavailability(.ui, c(depot, if (absorption == "zero") metabCentral))
  }
  if (absorption == "first") {
    .ui <- addLogEstimates(.ui, stats::setNames("Metabolite absorption rate (kam)", kam))
  }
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
  .ui <- .firstPassEffectCompartments(
    .ui,
    central = central,
    depot = depot,
    metabCentral = metabCentral,
    metabDepot = .metabDepot,
    kam = kam,
    clm = clm,
    vm = vm,
    tk0m = tk0m,
    absorption = absorption,
    apportionment = apportionment,
    newMetab = .newMetab
  )
  if (apportionment) {
    .ui <- .firstPassEffectSplit(
      .ui,
      depot = depot,
      metabCentral = metabCentral,
      metabDepot = .metabDepot,
      fd = fd,
      absorption = absorption
    )
    # an analytic transit input (transitDose()) ignores f(), so the
    # parent's fraction moves into transit()'s bioavailability
    .ui <- .secondAbsorptionFirstTransitBio(.ui, depot)
    # ini() can only set an estimate for a model variable, so the expit()
    # line must be in place first
    .ui <- .iniAddTheta(
      .ui,
      paste0("logit", fd),
      est = 0,
      label = paste0("Fraction of the dose reaching the parent (", fd, ")")
    )
  }
  .ui
}

# adds `term` to the right-hand side of d/dt(cmt)
.firstPassEffectAddInput <- function(modelLines, cmt, term) {
  .w <- .whichDdt(modelLines, cmt)
  .l <- modelLines[[.w]]
  .l[[3]] <- call("+", .l[[3]], str2lang(term))
  modelLines[[.w]] <- .l
  modelLines
}

# inserts `new` after d/dt(cmt)
.firstPassEffectInsertAfter <- function(modelLines, cmt, new) {
  .w <- .whichDdt(modelLines, cmt)
  c(modelLines[seq_len(.w)], new, modelLines[-seq_len(.w)])
}

# the metabolite's central compartment (created, or its existing equation
# extended with the absorbed input) and, for the first-order route, its
# depot; without apportionment the parent's depot also drains into the
# metabolite at kam
.firstPassEffectCompartments <- function(
  ui,
  central,
  depot,
  metabCentral,
  metabDepot,
  kam,
  clm,
  vm,
  tk0m,
  absorption,
  apportionment,
  newMetab
) {
  .modelLines <- ui$lstExpr
  .src <- NULL
  if (absorption == "first") {
    if (apportionment) {
      .src <- metabDepot
      .modelLines <- .firstPassEffectInsertAfter(
        .modelLines,
        central,
        list(str2lang(sprintf("d/dt(%s) <- -%s * %s", metabDepot, kam, metabDepot)))
      )
    } else {
      .src <- depot
      .w <- .whichDdt(.modelLines, depot)
      .l <- .modelLines[[.w]]
      .l[[3]] <- call("-", .l[[3]], str2lang(sprintf("%s * %s", kam, depot)))
      .modelLines[[.w]] <- .l
    }
  }
  if (newMetab) {
    .rhs <- sprintf("-(%s / %s) * %s", clm, vm, metabCentral)
    if (!is.null(.src)) {
      .rhs <- sprintf("%s * %s %s", kam, .src, .rhs)
    }
    .after <- if (absorption == "first" && apportionment) metabDepot else central
    .modelLines <- .firstPassEffectInsertAfter(
      .modelLines,
      .after,
      list(str2lang(sprintf("d/dt(%s) <- %s", metabCentral, .rhs)))
    )
  } else if (!is.null(.src)) {
    .modelLines <- .firstPassEffectAddInput(.modelLines, metabCentral, sprintf("%s * %s", kam, .src))
  }
  if (absorption == "zero") {
    .modelLines <- .firstPassEffectInsertAfter(
      .modelLines,
      metabCentral,
      list(str2lang(sprintf("dur(%s) <- %s", metabCentral, tk0m)))
    )
  }
  .setModelLines(ui, .modelLines)
}

# the dose split and the bioavailability of the two routes
.firstPassEffectSplit <- function(ui, depot, metabCentral, metabDepot, fd, absorption) {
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
  .new <- list(
    str2lang(.splitLine),
    str2lang(sprintf("%s <- expit(logit%s)", fd, fd)),
    str2lang(sprintf("f(%s) <- %s", .parentTarget, fd)),
    str2lang(sprintf("f(%s) <- 1 - %s", .metabTarget, fd))
  )
  # before d/dt(depot): an analytic transit input there reads fd
  .modelLines <- c(.modelLines[seq_len(.w - 1L)], .new, .modelLines[-seq_len(.w - 1L)])
  .setModelLines(ui, .modelLines)
}
