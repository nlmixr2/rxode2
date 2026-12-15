#' Add a second absorption path for double-absorption models
#'
#' Adds a parallel absorption path to a model that already has
#' first-order absorption through `depot`, for Monolix-style
#' double-absorption models: one dose record is split at translation
#' time into two parallel inputs with a logit-parameterized `F1`
#' apportionment.  The second path can itself be zero-order
#' (`type = "zero"`, Monolix's `Tk02` modeled duration directly on the
#' central compartment), first-order (`type = "first"`, `ka2`, which
#' adds `depot2`), or either behind a transit delay
#' (`delay = "transit"`), with an optional lag.  The transit delay is
#' either an explicit compartment chain (`transitType = "ode"`) or the
#' analytic `transit()` input (`transitType = "analytic"`, first-order
#' second path only).  A zero-order second path with a transit delay
#' infuses over `tk0` into `depot2`, which empties through the
#' `transitB1..n` chain into `central` at the rate `ktrB`.  When the
#' first path is zero-order (`addZeroOrderAbs()`), a zero-order second
#' path (without a transit delay) gets its own input port `depot2` with
#' `dur(depot2)` (Monolix's `Tk02`), delivered into the central
#' compartment through [infusionInto()][infusionInto-directive].
#'
#' Only one second absorption path is supported per model; applying
#' this twice raises an error.
#'
#' @inheritParams addDepot
#' @param type second-path input type: `"zero"` for a zero-order
#'   input (Monolix's `Tk02`: a modeled duration `dur(central)` on the
#'   central compartment, or `dur(depot2)` on an input port of the
#'   central compartment when the first path is zero-order too) or
#'   `"first"` for a first-order (`ka2`) input.
#' @param delay second-path delay: `"none"`, `"lag"` (an `alag` on the
#'   second path), or `"transit"` (a transit delay before the second
#'   path).
#' @param n number of transit compartments when `delay = "transit"`
#' @param depot2 name of the second depot compartment
#' @param ka2 name of the second first-order absorption rate
#' @param tk0 name of the zero-order duration on the second path; when
#'   the first path is zero-order and `tk0` is not given, `"tk02"` is
#'   used
#' @param mtt2 mean transit time variable of the analytic second-path
#'   transit delay
#' @param ktr2 transit rate variable of the analytic second-path transit
#'   delay
#' @param transitType how a transit delay is built: `"ode"` (the default)
#'   adds one ODE state per transit compartment (see [addTransit()]);
#'   `"analytic"` evaluates the delay with the `transit()` pseudo-function
#'   from `mtt2`/`ktr2` and marks `depot2` with `transitDose()` (see
#'   [addTransitAnalytic()]).  The two forms solve the same profile.
#' @param f1 initial fraction of the dose entering the first path, in
#'   (0,1); the library's default is 0.5
#' @param libraryNames use the library's parameter names for the
#'   parameters this function adds: the fraction is `F1` and the
#'   zero-order duration is `Tk01` (`Tk02` after a zero-order first
#'   path)
#' @return a model with two parallel absorption paths
#' @family Absorption building blocks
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
#'
#' # simultaneous first-order + first-order (Monolix oral1_oral1)
#' pk1cmtDes |>
#'   addSecondAbsorption(type = "first", delay = "lag", f1 = 0.7)
#'
#' # simultaneous zero-order + first-order (Monolix oral0_oral1:
#' # Tk02 as dur(central), F1 on the first-order depot)
#' pk1cmtDes |>
#'   addSecondAbsorption(type = "zero", f1 = 0.5)
#'
#' # zero-order second path behind a transit delay
#' pk1cmtDes |>
#'   addSecondAbsorption(type = "zero", delay = "transit", n = 3)
#'
#' # simultaneous zero-order + zero-order (Monolix oral0_oral0: Tk02 as
#' # dur(depot2), an input port of central)
#' pk1cmtDes |>
#'   addZeroOrderAbs() |>
#'   addSecondAbsorption(type = "zero", f1 = 0.5)
#'
addSecondAbsorption <- function(
  ui,
  type = c("first", "zero"),
  delay = c("none", "lag", "transit"),
  n = NULL,
  central = "central",
  depot = "depot",
  depot2 = "depot2",
  ka = "ka",
  ka2 = "ka2",
  tk0 = "tk0",
  mtt2 = "Mtt2",
  ktr2 = "Ktr2",
  transitType = c("ode", "analytic"),
  f1 = 0.5,
  libraryNames = FALSE
) {
  .useModelAsUi()
  type <- match.arg(type)
  delay <- match.arg(delay)
  transitType <- match.arg(transitType)
  checkmate::assertFlag(libraryNames)
  .ui <- assertRxUi(ui)
  if (libraryNames && identical(tk0, "tk0")) {
    # the library names the added zero-order duration Tk01, or Tk02
    # after a zero-order first path already uses tk0 (and the fraction
    # F1, below); the parent model's ka is left alone
    tk0 <- if (type == "zero" && !testCompartmentExists(.ui, depot)) "Tk02" else "Tk01"
    # a library-derived model may already define the duration
    assertVariableNew(.ui, tk0)
    assertVariableNew(.ui, paste0("l", tk0))
  } else if (type == "zero" && missing(tk0) && !testCompartmentExists(.ui, depot)) {
    # the first path's duration is already tk0
    tk0 <- "tk02"
  }
  .cmt <- as.character(substitute(depot2))
  depot2 <- try(force(depot2), silent = TRUE)
  if (inherits(depot2, "try-error")) {
    depot2 <- .cmt
  }
  assertCompartmentName(depot2)
  .ka2 <- as.character(substitute(ka2))
  ka2 <- try(force(ka2), silent = TRUE)
  if (inherits(ka2, "try-error")) {
    ka2 <- .ka2
  }
  assertVariableName(ka2)
  .cp <- .ui$props$cmtProp
  if (!is.null(.cp) && any(.cp$Compartment == depot2)) {
    stop("a second absorption path ('", depot2, "') is already present", call. = FALSE)
  }
  # a split directive means a second path is already present even when
  # it addresses differently-named compartments
  if (!is.null(.absorptionSplitLine(.ui))) {
    stop("a second absorption path is already present (model has a split directive)", call. = FALSE)
  }
  .path <- .secondAbsorptionPath(.ui, type, delay, n, central, depot, depot2, ka2, tk0, transitType)
  .ui <- .path$ui
  # logit F1 split with the estimated fraction on the first path
  # (Monolix F1 convention); for a zero-order first path there is no
  # depot compartment, so the split is between central (which keeps
  # the modeled-duration input) and the second path
  .f1name <- if (libraryNames) "F1" else NULL
  .ui <- addBioavailability(
    .ui,
    .path$src,
    .path$secondCmt,
    scale = "logit",
    f = f1,
    f1 = .f1name
  )
  # a phantom (transitDose) first path ignores f(), so its fraction moves
  # into transit()'s bioavailability argument
  .ui <- .secondAbsorptionFirstTransitBio(.ui, .path$src)
  if (isTRUE(.path$analytic)) {
    .ui <- .secondAbsorptionAnalyticTransit(.ui, depot2, mtt2, ktr2)
  }
  # one dose record on the dosing compartment feeds both paths at
  # translation time; splitInfusionBolus() gives the FIRST target the
  # modeled-duration infusion and the other target a bolus copy, so a
  # zero-order second path puts central first (its dur() promotes it)
  .src <- .path$src
  .splitTargets <- .path$splitTargets
  .modelLines <- .ui$lstExpr
  .w <- .whichDdt(.modelLines, .src)
  .tmp <- .extractModelLinesAtW(.modelLines, .w)
  .ui <- rxUiDecompress(.ui)
  if (exists("description", envir = .ui$meta)) {
    rm("description", envir = .ui$meta)
  }
  model(.ui) <- c(
    .tmp$pre,
    list(str2lang(paste0("splitInfusionBolus(", .src, ", ", .splitTargets, ")"))),
    .tmp$w,
    .tmp$post
  )
  rxUiCompress(.ui)
}

# the model's split directive call (splitBolus(), splitInfusion(),
# splitInfusionBolus() or splitBolusInfusion()), or NULL without one
.absorptionSplitLine <- function(ui) {
  .split <- c("splitInfusionBolus", "splitBolusInfusion", "splitBolus", "splitInfusion")
  for (.l in ui$lstExpr) {
    if (is.call(.l) && is.name(.l[[1L]]) && as.character(.l[[1L]]) %in% .split) {
      return(.l)
    }
  }
  NULL
}

.secondAbsorptionCheckZero <- function(ui, type, delay, zoFirst, central, transitType = "ode") {
  if (type != "zero") {
    return(invisible(NULL))
  }
  # dur(central) has to be written into the ODE block; linCmt() models
  # have no d/dt(central) line to attach it to
  .hasLinCmt <- any(vapply(
    ui$lstExpr,
    function(l) grepl("linCmt(", deparse1(l), fixed = TRUE),
    logical(1),
    USE.NAMES = FALSE
  ))
  if (.hasLinCmt) {
    stop(
      "a zero-order second path needs an ODE model (the model uses linCmt())",
      call. = FALSE
    )
  }
  .cp <- ui$props$cmtProp
  .hasDur <- !is.null(.cp) && any(.cp$Compartment == central & .cp$Property == "dur")
  if (zoFirst && !.hasDur) {
    stop(
      "a zero-order second path needs a first-order or zero-order first path; ",
      "use addZeroOrderAbs() for a zero-order route",
      call. = FALSE
    )
  }
  if (delay == "transit" && transitType == "analytic") {
    stop(
      "a zero-order second path with a transit delay needs transitType = \"ode\"; ",
      "the analytic transit() input only delays a bolus dose",
      call. = FALSE
    )
  }
  assertCompartmentExists(ui, central)
  if (delay == "transit") {
    if (zoFirst) {
      stop(
        "two zero-order absorption routes are not supported with a transit delay; ",
        "use delay = \"none\" or \"lag\" after a zero-order first path",
        call. = FALSE
      )
    }
    # the infusion goes into the second path's own chain, not central
    return(invisible(NULL))
  }
  if (!zoFirst && .hasDur) {
    stop("modeled duration already present for compartment '", central, "'", call. = FALSE)
  }
  invisible(NULL)
}

.secondAbsorptionPath <- function(ui, type, delay, n, central, depot, depot2, ka2, tk0, transitType = "ode") {
  .zoFirst <- !testCompartmentExists(ui, depot)
  .analytic <- delay == "transit" && transitType == "analytic"
  if (delay == "transit" && !.analytic) {
    checkmate::assertIntegerish(n, lower = 1L, len = 1L, any.missing = FALSE)
  }
  # Monolix's zero-order absorption route (Tk02) is a modeled duration
  # on the central compartment; it does not add a depot or a rate.  It
  # is only expressible when the first path keeps a depot: when the
  # first path is zero-order the duration is already on central, and
  # the second route then has to be first-order (the depot2 path).
  .secondAbsorptionCheckZero(ui, type, delay, .zoFirst, central, transitType)
  .zeroTransit <- type == "zero" && delay == "transit"
  # after a zero-order first path, the second duration is on its own
  # input port depot2, which infusionInto() delivers into central
  .zeroPort <- type == "zero" && .zoFirst && !.zeroTransit
  .zeroDirect <- type == "zero" && !.zoFirst && !.zeroTransit
  if (type == "zero") {
    ui <- addLogEstimates(
      ui,
      stats::setNames(
        "Zero-order absorption duration on the second path (Tk0)",
        tk0
      )
    )
  }
  if (.zeroPort) {
    ui <- .addSecondAbsorptionPort(ui, central, depot2, tk0)
  } else if (.zeroDirect) {
    ui <- .addSecondAbsorptionDur(ui, central, tk0)
  } else if (.zeroTransit) {
    ui <- .addSecondAbsorptionZeroTransit(ui, n, central, depot2, "transitB", "ktrB", tk0)
  } else {
    ui <- addDepot(ui, central = central, depot = depot2, ka = ka2)
  }
  .src <- if (.zoFirst) central else depot
  .lagCmt <- if (.zeroDirect) central else depot2
  if (delay == "lag") {
    ui <- addLag(ui, .lagCmt)
  } else if (.analytic) {
    # the transit input is added after the F1 split, when its fraction is
    # known (see .secondAbsorptionAnalyticTransit)
  } else if (.zeroTransit) {
    # the chain was built with the zero-order input above
  } else if (delay == "transit") {
    # the second chain gets a letter-tagged prefix and rate (transitB1..N,
    # ktrB) so it can never collide with the first path's numbered chain
    # (transit1..N, ktr) -- a numeric prefix would clash once a chain
    # reaches 10+ compartments
    ui <- addTransit(ui, n, central = central, depot = depot2, transit = "transitB", ktr = "ktrB", ka = ka2)
  }
  list(
    ui = ui,
    src = .src,
    secondCmt = if (.zeroDirect) central else depot2,
    # the modeled-duration target goes first so splitInfusionBolus()
    # promotes it to the infusion
    splitTargets = if (.zeroDirect) {
      paste0(central, ", ", depot)
    } else if (.zeroTransit) {
      paste0(depot2, ", ", depot)
    } else {
      paste0(.src, ", ", depot2)
    },
    analytic = .analytic
  )
}

# zero-order input (dur(depot2) <- tk0) into a depot2 -> transitB1..n ->
# central chain where every step runs at ktrB, so convertTransitMtt()'s
# ktrB = (n + 1)/Mtt2 is the chain's mean transit time
.addSecondAbsorptionZeroTransit <- function(ui, n, central, depot2, transit, ktr, tk0) {
  assertVariableName(ktr)
  assertVariableNew(ui, ktr)
  assertVariableNew(ui, paste0("l", ktr))
  .v <- seq_len(n)
  .chain <- c(depot2, paste0(transit, .v))
  for (.c in .chain[-1L]) {
    if (testCompartmentExists(ui, .c)) {
      stop("compartment '", .c, "' is already present", call. = FALSE)
    }
  }
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .newLines <- c(
    list(
      str2lang(paste0(ktr, " <- exp(l", ktr, ")")),
      str2lang(paste0("d/dt(", depot2, ") <- -", ktr, "*", depot2)),
      str2lang(paste0("dur(", depot2, ") <- ", tk0))
    ),
    lapply(.v, function(i) {
      str2lang(paste0(
        "d/dt(",
        .chain[i + 1L],
        ") <- ",
        ktr,
        "*",
        .chain[i],
        " - ",
        ktr,
        "*",
        .chain[i + 1L]
      ))
    })
  )
  .modLine <- str2lang(paste0(deparse1(.modelLines[[.w]]), "+", ktr, "*", .chain[n + 1L]))
  .before <- if (.w > 1L) .modelLines[seq_len(.w - 1L)] else list()
  .after <- if (.w < length(.modelLines)) .modelLines[(.w + 1L):length(.modelLines)] else list()
  .ui <- rxUiDecompress(ui)
  .absorptionDropDescription(.ui)
  model(.ui) <- c(.before, .newLines, list(.modLine), .after)
  .ui <- .iniAddTheta(.ui, paste0("l", ktr), label = paste0("First order transition rate (", ktr, ")"))
  rxUiCompress(as.rxUi(.ui))
}

# the zero-order input port of central: depot2 holds nothing, its doses
# take dur(depot2) and go to central
.addSecondAbsorptionPort <- function(ui, central, depot2, durVar) {
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, central)
  .tmp <- .extractModelLinesAtW(.modelLines, .w)
  .ui <- rxUiDecompress(ui)
  .absorptionDropDescription(.ui)
  model(.ui) <- c(
    .tmp$pre,
    str2lang(paste0("d/dt(", depot2, ") <- 0")),
    str2lang(paste0("dur(", depot2, ") <- ", durVar)),
    str2lang(paste0("infusionInto(", depot2, ", ", central, ")")),
    .tmp$w,
    .tmp$post
  )
  rxUiCompress(.ui)
}

.addSecondAbsorptionDur <- function(ui, cmt, durVar) {
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, cmt)
  .tmp <- .extractModelLinesAtW(.modelLines, .w)
  .ui <- rxUiDecompress(ui)
  if (exists("description", envir = .ui$meta)) {
    rm("description", envir = .ui$meta)
  }
  model(.ui) <- c(
    .tmp$pre,
    .tmp$w,
    str2lang(paste0("dur(", cmt, ") <- ", durVar)),
    .tmp$post
  )
  rxUiCompress(.ui)
}

# move f(cmt)'s fraction into the transit() input of a phantom path,
# dropping the f() line (a phantom dose ignores it, so without this the
# transit chain receives the full dose)
.secondAbsorptionFirstTransitBio <- function(ui, cmt) {
  .modelLines <- ui$lstExpr
  .directive <- paste0("transitDose(", cmt, ")")
  .hasDirective <- any(vapply(
    .modelLines,
    function(l) identical(deparse1(l), .directive),
    logical(1),
    USE.NAMES = FALSE
  ))
  if (!.hasDirective) {
    return(ui)
  }
  .fPat <- sprintf("f(%s) <- ", cmt)
  .wf <- which(vapply(
    .modelLines,
    function(l) grepl(.fPat, deparse1(l), fixed = TRUE),
    logical(1),
    USE.NAMES = FALSE
  ))
  if (length(.wf) != 1L) {
    return(ui)
  }
  .frac <- .modelLines[[.wf[1L]]][[3L]]
  .modelLines <- .modelLines[-.wf]
  .w <- .whichDdt(.modelLines, cmt)
  .modelLines[[.w]][[3L]] <- .absorptionReplaceTransitBio(.modelLines[[.w]][[3L]], .frac)
  ui <- rxUiDecompress(ui)
  .absorptionDropDescription(ui)
  model(ui) <- .modelLines
  rxUiCompress(ui)
}

# set the bioavailability argument of every transit() call in an expression
.absorptionReplaceTransitBio <- function(expr, bioExpr) {
  if (!is.call(expr)) {
    return(expr)
  }
  if (identical(as.character(expr[[1L]]), "transit")) {
    .args <- as.list(expr)
    .args[[4L]] <- bioExpr
    return(as.call(.args))
  }
  for (.i in seq_along(expr)[-1L]) {
    expr[[.i]] <- .absorptionReplaceTransitBio(expr[[.i]], bioExpr)
  }
  expr
}

# the analytic transit input of the second path: its F1 fraction comes from
# the split's f(depot2) line, moved into transit()'s bioavailability because
# a phantom dose ignores f(); the depot2 ODE gets the transit term and the
# depot2 dose record becomes a phantom dose through transitDose()
.secondAbsorptionAnalyticTransit <- function(ui, depot2, mtt2, ktr2) {
  assertVariableName(mtt2)
  assertVariableName(ktr2)
  assertVariableNew(ui, mtt2)
  assertVariableNew(ui, paste0("l", mtt2))
  assertVariableNew(ui, ktr2)
  assertVariableNew(ui, paste0("l", ktr2))
  .modelLines <- ui$lstExpr
  .fPat <- sprintf("f(%s) <- ", depot2)
  .wf <- which(vapply(
    .modelLines,
    function(l) grepl(.fPat, deparse1(l), fixed = TRUE),
    logical(1),
    USE.NAMES = FALSE
  ))
  if (length(.wf) != 1L) {
    stop("the second absorption path has no bioavailability to drive its transit input", call. = FALSE)
  }
  .frac <- deparse1(.modelLines[[.wf[1L]]][[3L]])
  .modelLines <- .modelLines[-.wf]
  ui <- rxUiDecompress(ui)
  .absorptionDropDescription(ui)
  model(ui) <- .modelLines
  ui <- rxUiCompress(ui)
  ui <- addLogEstimates(ui, stats::setNames("Second mean transit time (Mtt2)", mtt2))
  ui <- addLogEstimates(ui, stats::setNames("Second transit rate (Ktr2)", ktr2))
  .modelLines <- ui$lstExpr
  .w <- .whichDdt(.modelLines, depot2)
  .rhs <- .modelLines[[.w]][[3L]]
  .transit <- str2lang(paste0("transit(", mtt2, " * ", ktr2, " - 1, ", mtt2, ", ", .frac, ")"))
  .modelLines[[.w]][[3L]] <- .absorptionAddTerm(.transit, .rhs)
  .modelLines <- c(
    .modelLines[seq_len(.w)],
    list(str2lang(paste0("transitDose(", depot2, ")"))),
    .modelLines[-seq_len(.w)]
  )
  ui <- rxUiDecompress(ui)
  .absorptionDropDescription(ui)
  model(ui) <- .modelLines
  rxUiCompress(ui)
}
