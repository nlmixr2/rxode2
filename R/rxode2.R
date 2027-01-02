rex::register_shortcuts("rxode2")
# Hack for Rcpp->R initial values problem
R_NegInf <- -Inf # nolint
R_PosInf <- Inf # nolint
NA_LOGICAL <- NA # nolint

## Must match what `rxode2()` stores for its `linCmtSens` default (the default
## choice vector collapsed to the value `match.arg()` picks): it is folded into
## the parsed md5, so a NULL here would make the first build of a session hash
## differently from every later one (c() drops NULL).
.rxState$linCmtSens <- "linCmtA"
.clearME <- function() {
  .rxState$meCode <- ""
  .rxState$indLinInfo <- list()
}
.rxState$fullPrint <- FALSE
#' Create an ODE-based model specification
#'
#' Create a dynamic ODE-based model object suitably for translation
#' into fast C code
#'
#' @param model This is the ODE model specification.  It can be:
#'
#'
#'  * a string containing the set of ordinary differential
#'     equations (ODE) and other expressions defining the changes in
#'     the dynamic system.
#'
#'  * a file name where the ODE system equation is contained
#'
#'   An ODE expression enclosed in `\{\}`
#'
#' (see also the `filename` argument). For
#'     details, see the sections \dQuote{Details} and
#'     `rxode2 Syntax` below.
#'
#' @param modName a string to be used as the model name. This string
#'     is used for naming various aspects of the computations,
#'     including generating C symbol names, dynamic libraries,
#'     etc. Therefore, it is necessary that `modName` consists of
#'     simple ASCII alphanumeric characters starting with a letter.
#'
#' @param wd character string with a working directory where to
#'     create a subdirectory according to `modName`. When
#'     specified, a subdirectory named after the
#'     \dQuote{`modName.d`} will be created and populated with a
#'     C file, a dynamic loading library, plus various other working
#'     files. If missing, the files are created (and removed) in the
#'     temporary directory, and the rxode2 DLL for the model is
#'     created in the current directory named `rx_????_platform`, for
#'     example `rx_129f8f97fb94a87ca49ca8dafe691e1e_i386.dll`
#'
#' @param filename A file name or connection object where the
#'     ODE-based model specification resides. Only one of `model`
#'     or `filename` may be specified.
#'
#' @param extraC  Extra c code to include in the model.  This can be
#'     useful to specify functions in the model.  These C functions
#'     should usually take `double` precision arguments, and
#'     return `double` precision values.
#'
#' @param debug is a boolean indicating if the executable should be
#'     compiled with verbose debugging information turned on.
#'
#' @param calcSens boolean indicating if rxode2 will calculate the
#'     sensitivities according to the specified ODEs.  May also be a
#'     character vector of the states/parameters whose first-order
#'     sensitivities (`rx__sens_<state>_BY_<param>__`) should be
#'     generated.
#'
#' @param calcSens2 character vector (or `NULL`) requesting
#'     second-order sensitivities in addition to the first-order ones
#'     from `calcSens`.  When supplied, rxode2 also generates the
#'     `rx__sens_<state>_BY_<p>_BY_<q>__` compartments (the Hessian
#'     path), where `p` ranges over `calcSens` and `q` over
#'     `calcSens2`.  Used, for example, for population (`THETA`)
#'     second-order event sensitivities.  `NULL` (the default) skips the
#'     second-order generation.
#'
#' @param calcSens3 character vector (or `NULL`) requesting third-order
#'     sensitivities in addition to the first- and second-order ones.
#'     Requires `calcSens2` to also be supplied (every `calcSens3`
#'     parameter needs its own already-built second-order sensitivity
#'     compartment, from the pairing of `calcSens2` with `calcSens3`, to
#'     reference -- so `calcSens3` should be a subset of `calcSens2`,
#'     which itself should be a subset of `calcSens`, mirroring how
#'     `calcSens2` is used everywhere else in rxode2 today).  When
#'     supplied, generates the `rx__sens_<state>_BY_<p>_BY_<q>_BY_<r>__`
#'     compartments, where `p` ranges over `calcSens`, `q` over
#'     `calcSens2`, and `r` over `calcSens3`, via `rxExpandSens3_()`.
#'     `NULL` (the default) skips the third-order generation.
#'
#' @param eventSens controls how dosing/event-parameter (alag, F, rate,
#'     dur, amt) sensitivities are computed when sensitivities are
#'     generated: `"jump"` injects the analytic event ("jump")
#'     sensitivities into the sensitivity states at each dosing event,
#'     `"fd"` keeps the legacy finite-difference behavior (the
#'     backward-compatible opt-out), and `"both"` computes both for
#'     cross-checking.  `NULL` (the default) uses
#'     `getOption("rxode2.eventSens", "jump")` for any model with
#'     sensitivities.  When not `"fd"` and
#'     `calcSens` is supplied, `calcJac` is forced to `TRUE` so the
#'     Jacobian is available for the jump injection.
#'
#' @param calcJac boolean indicating if rxode2 will calculate the
#'     Jacobain according to the specified ODEs.
#'
#' @param collapseModel boolean indicating if rxode2 will remove all
#'     LHS variables when calculating sensitivities.
#'
#' @param package Package name for pre-compiled binaries.
#'
#' @param ... ignored arguments.
#'
#' @param linCmtSens The method to calculate the linCmt() solutions
#'
#' @param indLin Calculate inductive linearization matrices and
#'     compile with inductive linearization support.
#'
#' @param verbose When `TRUE` be verbose with the linear
#'   compartmental model
#'
#' @param fullPrint When using `printf` within the model, if `TRUE`
#'   print on every step (except ME/indLin), otherwise when `FALSE`
#'   print only when calculating the `d/dt`
#'
#' @inheritParams rxode2parse
#'
#' @details
#'
#' The `Rx` in the name `rxode2` is meant to suggest the
#' abbreviation *Rx* for a medical prescription, and thus to
#' suggest the package emphasis on pharmacometrics modeling, including
#' pharmacokinetics (PK), pharmacodynamics (PD), disease progression,
#' drug-disease modeling, etc.
#'
#' Each generated C function (the ODE right-hand side, the calculated
#' variables, `f()`/`alag()`/`rate()`/`dur()`, ...) evaluates only the model
#' statements its own outputs depend on; `options(rxode2.fullOpt = "none")`
#' evaluates every statement in every function instead.  Statements whose
#' value cannot change within a subject (no time, state, random draw or
#' smoothly interpolated covariate) are computed once per subject, and again
#' when a locf/nocb/midpoint covariate they read changes;
#' `options(rxode2.subjConst = FALSE)` computes them on every call instead.
#'
#' @includeRmd man/rmdhunks/rxode2-create-models.Rmd
#'
#' @includeRmd man/rmdhunks/rxode2-syntax-hunk.Rmd
#'
#' @return An object (environment) of class `rxode2` (see Chambers and Temple Lang (2001))
#'      consisting of the following list of strings and functions:
#'
#'     * `model` a character string holding the source model specification.
#'     * `get.modelVars`a function that returns a list with 3 character
#'         vectors, `params`, `state`, and `lhs` of variable names used in the model
#'         specification. These will be output when the model is computed (i.e., the ODE solved by integration).
#'
#'       * `solve`{this function solves (integrates) the ODE. This
#'           is done by passing the code to [rxSolve()].
#'           This is as if you called `rxSolve(rxode2object, ...)`,
#'           but returns a matrix instead of a rxSolve object.
#'
#'           `params`: a numeric named vector with values for every parameter
#'           in the ODE system; the names must correspond to the parameter
#'           identifiers used in the ODE specification;
#'
#'           `events`: an `eventTable` object describing the
#'           input (e.g., doses) to the dynamic system and observation
#'           sampling time points (see  [eventTable()]);
#'
#'           `inits`: a vector of initial values of the state variables
#'           (e.g., amounts in each compartment), and the order in this vector
#'           must be the same as the state variables (e.g., PK/PD compartments);
#'
#'
#'           `stiff`: a logical (`TRUE` by default) indicating whether
#'           the ODE system is stiff or not.
#'
#'           For stiff ODE systems (`stiff = TRUE`), `rxode2` uses
#'           the LSODA (Livermore Solver for Ordinary Differential Equations)
#'           Fortran package, which implements an automatic method switching
#'           for stiff and non-stiff problems along the integration interval,
#'           authored by Hindmarsh and Petzold (2003).
#'
#'           For non-stiff systems (`stiff = FALSE`), `rxode2` uses `DOP853`,
#'           an explicit Runge-Kutta method of order 8(5, 3) of Dormand and Prince
#'           as implemented in C by Hairer and Wanner (1993).
#'
#'           `trans_abs`: a logical (`FALSE` by default) indicating
#'           whether to fit a transit absorption term
#'           (TODO: need further documentation and example);
#'
#'           `atol`: a numeric absolute tolerance (1e-08 by default);
#'
#'           `rtol`: a numeric relative tolerance (1e-06 by default).
#'
#'           The output of \dQuote{solve} is a matrix with as many rows as there
#'           are sampled time points and as many columns as system variables
#'           (as defined by the ODEs and additional assignments in the rxode2 model
#'               code).}
#'
#'       * `isValid` a function that (naively) checks for model validity,
#'           namely that the C object code reflects the latest model
#'           specification.
#'       * `version` a string with the version of the `rxode2`
#'           object (not the package).
#'       * `dynLoad` a function with one `force = FALSE` argument
#'           that dynamically loads the object code if needed.
#'       * `dynUnload` a function with no argument that unloads
#'           the model object code.
#'       * `delete` removes all created model files, including C and DLL files.
#'           The model object is no longer valid and should be removed, e.g.,
#'           `rm(m1)`.
#'       * `run` deprecated, use `solve`.
#'       * `get.index` deprecated.
#'       * `getObj` internal (not user callable) function.
#'
#' @references
#'
#' Chamber, J. M. and Temple Lang, D. (2001)
#' *Object Oriented Programming in R*.
#' R News, Vol. 1, No. 3, September 2001.
#' <https://cran.r-project.org/doc/Rnews/Rnews_2001-3.pdf>.
#'
#' Hindmarsh, A. C.
#' *ODEPACK, A Systematized Collection of ODE Solvers*.
#' Scientific Computing, R. S. Stepleman et al. (Eds.),
#' North-Holland, Amsterdam, 1983, pp. 55-64.
#'
#' Petzold, L. R.
#' *Automatic Selection of Methods for Solving Stiff and Nonstiff
#' Systems of Ordinary Differential Equations*.
#' Siam J. Sci. Stat. Comput. 4 (1983), pp. 136-148.
#'
#' Hairer, E., Norsett, S. P., and Wanner, G.
#' *Solving ordinary differential equations I, nonstiff problems*.
#' 2nd edition, Springer Series in Computational Mathematics,
#' Springer-Verlag (1993).
#'
#' Plevyak, J.
#' *`dparser`*, <https://dparser.sourceforge.net/>. Web. 12 Oct. 2015.
#'
#' @author Melissa Hallow, Wenping Wang and Matthew Fidler
#'
#' @seealso [eventTable()], [et()], [add.sampling()], [add.dosing()]
#'
#' @examples
#' \donttest{
#'
#' mod <- function() {
#'   ini({
#'     KA   <- .291
#'     CL   <- 18.6
#'     V2   <- 40.2
#'     Q    <- 10.5
#'     V3   <- 297.0
#'     Kin  <- 1.0
#'     Kout <- 1.0
#'     EC50 <- 200.0
#'   })
#'   model({
#'     # A 4-compartment model, 3 PK and a PD (effect) compartment
#'     # (notice state variable names 'depot', 'centr', 'peri', 'eff')
#'     C2 <- centr/V2
#'     C3 <- peri/V3
#'     d/dt(depot) <- -KA*depot;
#'     d/dt(centr) <- KA*depot - CL*C2 - Q*C2 + Q*C3;
#'     d/dt(peri)  <-                    Q*C2 - Q*C3;
#'     d/dt(eff)   <- Kin - Kout*(1-C2/(EC50+C2))*eff;
#'     eff(0)      <- 1
#'   })
#' }
#'
#' m1 <- rxode2(mod)
#' print(m1)
#'
#' # Step 2 - Create the model input as an EventTable,
#' # including dosing and observation (sampling) events
#'
#' # QD (once daily) dosing for 5 days.
#'
#' qd <- et(amountUnits = "ug", timeUnits = "hours") |>
#'   et(amt = 10000, addl = 4, ii = 24)
#'
#' # Sample the system hourly during the first day, every 8 hours
#' # then after
#' qd <- qd |> et(0:24) |>
#'   et(from = 24 + 8, to = 5 * 24, by = 8)
#'
#' # Step 3 - solve the system
#'
#' qd.cp <- rxSolve(m1, qd)
#'
#' head(qd.cp)
#'
#' }
#'
#' @keywords models nonlinear
#' @concept Nonlinear regression
#' @concept ODE models
#' @concept Ordinary differential equations
#' @concept Pharmacokinetics (PK)
#' @concept Pharmacodynamics (PD)
#' @useDynLib rxode2, .registration=TRUE
#' @eval .rxodeBuildCode()
#' @importFrom PreciseSums fsum
#' @importFrom Rcpp evalCpp
#' @importFrom checkmate qassert
#' @importFrom utils getFromNamespace assignInMyNamespace download.file head sessionInfo compareVersion packageVersion
#' @importFrom utils removeSource
#' @importFrom stats setNames update dnorm integrate
#' @importFrom methods signature is
#' @importFrom memoise memoise is.memoised
#' @importFrom utils capture.output
#' @import tools
#' @import data.table
#' @export
#' @family Model definition
rxode2 <- # nolint
  function(
    model,
    modName = basename(wd),
    wd = getwd(),
    filename = NULL,
    extraC = NULL,
    debug = FALSE,
    calcJac = NULL,
    calcSens = NULL,
    calcSens2 = NULL,
    calcSens3 = NULL,
    collapseModel = FALSE,
    package = NULL,
    ...,
    linCmtSens = c("linCmtA", "linCmtB"),
    indLin = FALSE,
    eventSens = NULL,
    verbose = FALSE,
    fullPrint = getOption("rxode2.fullPrint", FALSE),
    envir = parent.frame()
  ) {
    if (!missing(wd) && missing(modName)) {
      stop(
        "working directory specified, but modName not declared, need to specify modName to create rxode2 c-files as a sub-directory of `wd`", # nolint: line_length_linter.
        call. = FALSE
      )
    }
    .udfEnvLocal(envir)
    .rxState$fullPrint <- fullPrint
    # the flag is for the messages of this compile only
    .rxSilentPrev <- .rxGetSilent()
    on.exit(rxSetSilentErr(.rxSilentPrev), add = TRUE)
    rxSuppressMsg()
    rxParseSuppressMsg()
    # named where it is used, so a `rxModelName()` method sees the model
    # expression only after it has been forced
    .modelNameExpr <- substitute(model)
    if (!missing(modName)) {
      if (!checkmate::testCharacter(modName, max.len = 1)) {
        stop("'modName' has to be a single length character", call. = FALSE)
      }
    }
    if (!missing(extraC)) {
      if (!checkmate::testAccess(extraC, "r")) {
        stop("'extraC' needs to point to a file that exists and is readable", call. = FALSE)
      }
    }
    if (!checkmate::checkLogical(collapseModel, max.len = 1, any.missing = FALSE)) {
      stop("'collapseModel' needs to be logical", call. = FALSE)
    }
    if (!checkmate::checkLogical(indLin, max.len = 1, any.missing = FALSE)) {
      stop("'indLin' needs to be logical", call. = FALSE)
    }
    if (!checkmate::checkLogical(debug, max.len = 1, any.missing = FALSE)) {
      stop("'debug' needs to be logical", call. = FALSE)
    }
    rxTempDir()
    if (!is.null(package)) {
      if (!checkmate::checkCharacter(package, max.len = 1, any.missing = FALSE)) {
        stop("'package' needs to a single character for the package name", call. = FALSE)
      }
      if (missing(modName)) {
        stop("with packages 'modName' is required", call. = FALSE)
      }
      modName <- paste0(package, "_", modName)
    }
    if (!missing(model) && !missing(filename)) {
      stop("must specify exactly one of 'model' or 'filename'", call. = FALSE)
    }
    if (missing(model) && !missing(filename)) {
      model <- filename
    }
    if (!missing(model) && missing(filename)) {
      if (is(substitute(model), "{")) {
        model <- deparse(substitute(model))
        if (model[1] == "{") {
          model <- model[-1]
          model <- model[-length(model)]
        }
        model <- paste(model, collapse = "\n")
      } else if (inherits(model, "rxUi")) {
        return(model)
      } else if (inherits(model, "function")) {
        .args <- as.list(match.call())[-1]
        if (length(.args) != 1L) {
          stop("model functions can only be called with one argument", call. = FALSE)
        }
        .tmp <- rxUiDecompress(.rxFunction2ui(model))
        # unconditional: `model()` named this after the function
        # `.rxFunction2ui()` rebuilt, so an unnamed model has to clear that
        assign("modelName", .rxModelNameFromExpr(.modelNameExpr, envir = envir), envir = .tmp)
        return(rxUiCompress(.tmp))
      } else if (is(model, "rxode2")) {
        package <- get("package", model)
        if (!is.null(package)) {
          modName <- get("modName", model)
        }
        model <- model$.model
        class(model) <- NULL
      } else if ((is(model, "function") || is(model, "call"))) {
        model <- deparse(body(model))[-1]
        model <- paste(model[-length(model)], collapse = "\n")
      }
    }
    .env <- new.env(parent = baseenv())
    ## Event ("jump") sensitivities: when enabled, the runtime jump injection
    ## needs the full state Jacobian, which is otherwise generated only on
    ## demand -- force it on.  See ~/src/rxode2-event-sensitivities-plan.md.
    .eventSensMode <- .rxEventSensMode(eventSens)
    ## Unspecified eventSens: jump whenever the model has sensitivities.
    .eventSensActiveReq <- !identical(.eventSensMode, "fd") &&
      (!missing(eventSens) || !is.null(calcSens))
    ## ODE jumps read dydt; only an explicit eventSens forces calcJac.
    .eventSensNeedsJac <- .eventSensActiveReq && !missing(eventSens) && !is.null(calcSens)
    ## Fold the mode into the parsed md5/cache key for the duration of this build
    ## (reset after) so "fd" and "jump" of the same model do not collide in the
    ## compiled-DLL cache.  "fd" -> "" -> md5 unchanged.
    .rxState$eventSensCacheKey <- if (.eventSensActiveReq) .eventSensMode else ""
    on.exit(.rxState$eventSensCacheKey <- "", add = TRUE)
    .rxState$eventSensFd <- identical(.eventSensMode, "fd")
    on.exit(.rxState$eventSensFd <- FALSE, add = TRUE)
    ## Set BEFORE the parse: `.rxState$linCmtSens` is folded into the parsed md5, so
    ## assigning it afterwards hashed this build with the previous call's value.
    ## The default is the whole choice vector, which `match.arg()` resolves to
    ## its first element -- so collapse an in-effect default to that scalar and
    ## the default and an explicit "linCmtA" share one cache key instead of
    ## compiling the identical model twice.  Only the untouched default is
    ## collapsed; an explicit value is passed through so validation is unchanged.
    if (identical(linCmtSens, c("linCmtA", "linCmtB"))) {
      linCmtSens <- "linCmtA"
    }
    .rxState$linCmtSens <- linCmtSens
    ## Detection parse -- no sensitivity/Jacobian expansion yet.  A linCmt()
    ## model has to have its linCmt() resolved (linCmtGen) BEFORE the
    ## sensitivities are expanded: expanding first and then re-parsing the
    ## expanded text with `calcSens=` (what this used to do) ran the expansion
    ## twice, splicing spurious 2nd/3rd-order rx__sens_rx__sens_*__ compartments
    ## into the model and interleaving the state layout, which broke the
    ## sensitivities of every mixed ODE+linCmt() model (nlmixr2/rxode2#1119).
    ## `linCmtGen()` rewrites the text of whatever was parsed LAST, so it has to
    ## run directly after this parse -- hence also `indLin=FALSE` here, since
    ## rxToIndLin() would leave a rewritten matrix-exponential model as the last
    ## parse.
    .env$.mv <- rxGetModel(model, collapseModel = collapseModel, indLin = FALSE)
    ## Ask the model, not the parser global: the flag is sticky across parses and
    ## `rxGetModel()` does not re-parse model variables it is handed, so reading
    ## it here both missed a real linCmt() model and claimed one that was not
    ## (nlmixr2/rxode2#1227).
    .isLinCmt <- .rxHasUnexpandedLinCmt(.env$.mv)
    if (.eventSensNeedsJac && !.isLinCmt && !isTRUE(calcJac)) {
      calcJac <- TRUE
    }
    if (.isLinCmt) {
      .env$.linCmtM <- rxNorm(.env$.mv)
      .vars <- c(.env$.mv$params, .env$.mv$lhs, .env$.mv$slhs)
      model <- .Call(
        `_rxode2_linCmtGen`,
        length(.env$.mv$state),
        .vars,
        setNames(
          c(
            "linCmtA" = 1L,
            "linCmtB" = 2L
          )[match.arg(linCmtSens)],
          NULL
        ),
        verbose
      )
    }
    ## The linCmt()-resolved but NOT yet sensitivity-expanded text.  Every
    ## re-parse below restarts from here: re-parsing the EXPANDED text with
    ## `calcSens=` expands a second time (nlmixr2/rxode2#1119).
    .modelBase <- model
    .eventSensKeyAtParse <- .rxState$eventSensCacheKey
    ## A plain model (no linCmt() rewrite, no sensitivities, no Jacobian, no
    ## indLin) asks the same question as the detection parse above: its model
    ## variables and the parser state are already those of this text, so
    ## parse it once.
    .plainParse <- !.isLinCmt &&
      is.null(calcSens) &&
      is.null(calcSens2) &&
      is.null(calcSens3) &&
      is.null(calcJac) &&
      identical(indLin, FALSE)
    .mvBase <- NULL
    if (!.plainParse) {
      .mvBase <- if (.isLinCmt) rxModelVars(.modelBase) else .env$.mv
      .env$.mv <- rxGetModel(.modelBase, calcSens = calcSens, calcJac = calcJac,
                             collapseModel = collapseModel, indLin = indLin,
                             calcSens2 = calcSens2, calcSens3 = calcSens3)
    }
    .eventSensEffectiveMode <- .rxEventSensEffectiveMode(.eventSensMode, .env$.mv)
    ## Warn when sensitivities are requested on a linCmt() model whose ODE
    ## compartment name collides with a linCmt reserved name: the ODE state loses
    ## its sensitivity expansion, so its sensitivities are silently incorrect.
    if (!is.null(calcSens)) {
      .linCollide <- .rxLinCmtNameCollision(.env$.mv)
      if (length(.linCollide) > 0L) {
        warning(
          "ODE compartment(s) '",
          paste(.linCollide, collapse = "', '"),
          "' share a name with linCmt() reserved compartments; ",
          "sensitivities will be incorrect -- rename them",
          call. = FALSE
        )
      }
    }
    ## linCmtB(which1 = -3) (the dose-time sensitivity, nlmixr2/rxode2#1119)
    ## assumes every dose feeding the linear system shares one alag(); refuse
    ## rather than silently return the single-delay answer for a model that
    ## lags its linCmt() compartments differently (nlmixr2/rxode2#1237).
    .rxLinCmtDoseTimeSensCheck(.env$.mv)
    if (!is.null(calcSens) && !isFALSE(calcSens)) {
      .rxLinCmtOdeReadCheck(.env$.mv)
    }
    .indLinSens <- length(.env$.mv$indLin) > 0L &&
      length(.env$.mv$sens) > 0L
    if (.indLinSens) {
      .eventSensEffectiveMode <- "jump"
    }
    ## a fully pruned layout keeps its fingerprint but no sensitivity state
    if (length(.env$.mv$sens) > 0L || grepl("rx__sensEvFp__", .env$.mv$model["normModel"], fixed = TRUE)) {
      .rxSensEventFpCheck(.env$.mv)
    }
    .eventSensDefault <- missing(eventSens) &&
      (length(.env$.mv$sens) > 0L || any(startsWith(.env$.mv$state, "rx_as_")))
    if (.eventSensActiveReq || .indLinSens || .eventSensDefault) {
      .eventSensEffectiveMode <- .rxEventSensModeForMap(.eventSensEffectiveMode, .env$.mv)
    }
    .eventSensActive <- (!identical(.eventSensEffectiveMode, "fd") &&
      (!missing(eventSens) || .eventSensDefault)) ||
      .indLinSens
    .eventSensNeedsJac <- .eventSensActive &&
      !missing(eventSens) &&
      !is.null(calcSens) &&
      length(.rxEventSensOdeStates(.env$.mv)) > 0L
    .eventSensCacheKey <- if (.eventSensActive) .eventSensEffectiveMode else ""
    .rxState$eventSensCacheKey <- .eventSensCacheKey
    ## Re-parse only when the decision above changed an input to the parse: the
    ## jump injection needs the full state Jacobian, and the mode is folded into
    ## the parsed md5/cache key.  Always from `.modelBase`, never from the
    ## already-expanded text.
    if (
      (.eventSensNeedsJac && !isTRUE(calcJac)) ||
        !identical(.eventSensCacheKey, .eventSensKeyAtParse)
    ) {
      if (.eventSensNeedsJac) {
        calcJac <- TRUE
      }
      .env$.mv <- rxGetModel(.modelBase, calcSens = calcSens, calcJac = calcJac,
                             collapseModel = collapseModel, indLin = indLin,
                             calcSens2 = calcSens2, calcSens3 = calcSens3)
    }
    .env$eventSens <- .eventSensEffectiveMode
    .env$.readFirst <- NULL
    if (!is.null(.mvBase) && !identical(rxNorm(.mvBase), rxNorm(.env$.mv))) {
      .env$.readFirst <- .rxReadFirstGenerated(.mvBase, .env$.mv)
    }
    model <- rxNorm(.env$.mv)
    class(model) <- "rxModelText"
    .env$.model <- model
    .env$missing.modName <- missing(modName)
    wd <- .normalizePath(wd, "/", mustWork = FALSE)
    if (.env$missing.modName) {
      if (getOption("rxode2.tempfiles", TRUE)) {
        .env$mdir <- suppressMessages(.normalizePath(rxTempDir(), mustWork = FALSE))
      } else {
        .env$mdir <- suppressMessages(.normalizePath(wd, mustWork = FALSE))
      }
    } else {
      .env$mdir <- suppressMessages(.normalizePath(file.path(wd, sprintf("%s.d", modName)), mustWork = FALSE))
    }

    if (!file.exists(wd)) {
      dir.create(wd, recursive = TRUE, showWarnings = FALSE)
    }

    .env$modName <- modName
    .env$model <- model
    .env$extraC <- extraC
    # C code of the model user functions in scope, for compiling outside it
    .env$extraCmodel <- .udfModelActiveC()
    .env$debug <- debug
    .env$calcJac <- calcJac
    .env$calcSens <- calcSens
    ## Phase-A event-sensitivity metadata (index map + dosing-parameter total
    ## derivatives); NULL for mode "fd" or models without sensitivities.
    .env$eventSensInfo <- if (.eventSensActive) .rxEventSensInfo(.env$.mv, .eventSensEffectiveMode) else NULL
    ## "fd" still resets the sensitivities at replace / multiply / turn-off records
    .env$eventSensReset <- if (identical(.eventSensEffectiveMode, "fd")) .rxEventSensReset(.env$.mv) else NULL
    .env$collapseModel <- collapseModel

    .env$wd <- wd
    .env$package <- package
    if (!is.null(.env$package)) {
      .env$mdir <- .rxPkgDir(.env)
    }
    .env$compile <- eval(bquote(function() {
      with(.(.env), {
        .rx <- base::loadNamespace("rxode2")
        if (!file.exists(wd)) {
          dir.create(wd, recursive = TRUE, showWarnings = FALSE)
        }
        on.exit({
          .rx$.clearME()
        })
        .rx$.rxWithWd(wd, {
          rxode2::.extraC(extraC, extraCmodel)
          ## Event ("jump") sensitivities: dLag/dF body lines passed straight to
          ## codegen (empty for mode "fd" or models without sensitivities).
          .esCode <- .rx$.rxEventSensCodeStrings(eventSensInfo)
          if (missing.modName) {
            .rxDll <- .rx$rxCompile(.mv, debug = debug, package = .(.env$package), eventSensCode = .esCode)
          } else {
            .rxDll <- .rx$rxCompile(
              .mv,
              dir = mdir,
              debug = debug,
              modName = modName,
              package = .(.env$package),
              eventSensCode = .esCode
            )
          }
          .rxDll$linCmtM <- .(ifelse(exists(".linCmtM", .env), get(".linCmtM", .env), NA))
          if (!is.null(.readFirst)) {
            .rxDll$modVars$readFirst <- .readFirst
          }
          assign("rxDll", .rxDll, envir = .(.env))
          assign(".mv", .rxDll$modVars, envir = .(.env))
        })
      })
    }))
    rxode2::.extraC(extraC, .env$extraCmodel)
    .env$compile()
    .env$get.modelVars <- eval(bquote(function() {
      with(.(.env), {
        .ret <- .mv[c("params", "state", "lhs")]
        .p <- .ret["params"]
        .ini <- names(.mv$.ini)
        .init <- rxode2::rxInit(rxDll)
        .ret$params <- .ret$params[!(.ret$params %in% names(.init))]
        class(.ret) <- "list"
        return(.ret)
      })
    }))
    .env$state <- .env$.mv$state
    if (.env$.mv$extraCmt == 1) {
      .extra <- c("central", .env$.mv$stateExtra)
    } else if (.env$.mv$extraCmt == 2) {
      .extra <- c("depot", "central", .env$.mv$stateExtra)
    } else {
      .extra <- .env$.mv$stateExtra
    }
    .env$stateExtra <- .extra
    .env$lhs <- .env$.mv$lhs
    .env$params <- .env$.mv$params
    .env$version <- .rxVersion["version"]
    .env$solve <- eval(bquote(function(..., returnType = "matrix", object = NULL) {
      rxode2::rxSolve(object = get("rxDll", envir = .(.env)), ..., returnType = "matrix")
    }))
    .env$dll <- new.env(parent = baseenv())
    .env$assignPtr <- eval(bquote(function() {
      rxode2::rxAssignPtr(get("rxDll", envir = .(.env)))
    }))
    .env$run <- .env$solve
    .env$modName <- modName
    .env$model <- model # actual model code
    ## cmpMgr = cmpMgr,
    .env$dynLoad <- eval(bquote(function(force = FALSE) {
      rx <- .(.env)
      rxode2::rxDynLoad(rx)
    }))
    .env$load <- .env$dynLoad
    .env$dynUnload <- eval(bquote(function() {
      rx <- .(.env)
      rxode2::rxDynUnload(rx)
    }))
    .env$unload <- .env$dynUnload
    .pkgStuff <- FALSE
    if (!is.null(.env$package)) {
      if (regexpr("_new", .env$modName) == -1) {
        .pkgStuff <- TRUE
        .env$isValid <- eval(bquote(function() {
          if (!all(is.null(getLoadedDLLs()[[.(.env$package)]]))) {
            if (
              loadNamespace("rxode2")$.pkgModelCurrent &&
                utils::packageVersion("rxode2") == .(utils::packageVersion("rxode2"))
            ) {
              return(TRUE)
            } else {
              return(FALSE)
            }
          } else {
            return(file.exists(rxode2::rxDll(get("rxDll", envir = .(.env)))))
          }
        }))
        .env$isLoaded <- eval(bquote(function() {
          if (
            (!all(is.null(getLoadedDLLs()[[.(.env$package)]]))) &&
              loadNamespace("rxode2")$.pkgModelCurrent &&
              utils::packageVersion("rxode2") == .(utils::packageVersion("rxode2"))
          ) {
            return(TRUE)
          } else {
            rx <- .(.env)
            rxode2::rxIsLoaded(rx)
          }
        }))
        .env$delete <- eval(bquote(function() {
          if (
            (!all(is.null(getLoadedDLLs()[[.(.env$package)]]))) &&
              loadNamespace("rxode2")$.pkgModelCurrent &&
              utils::packageVersion("rxode2") == .(utils::packageVersion("rxode2"))
          ) {
            stop("cannot delete Dll in package", call. = FALSE)
          } else {
            rx <- .(.env)
            rxode2::rxDelete(rx)
          }
        }))
      }
    }
    if (!.pkgStuff) {
      .env$isValid <- eval(bquote(function() {
        return(file.exists(rxode2::rxDll(get("rxDll", envir = .(.env)))))
      }))
      .env$isLoaded <- eval(bquote(function() {
        rx <- .(.env)
        rxode2::rxIsLoaded(rx)
      }))
      .env$delete <- eval(bquote(function() {
        rx <- .(.env)
        rxode2::rxDelete(rx)
      }))
    }

    .env$parse <- with(.env, function() {
      stop("'$parse' is no longer supported", call. = FALSE)
    })
    .env$get.index <- eval(bquote(function(s) {
      return(rxState(get("rxDll", envir = .(.env)), s))
    }))
    .mv <- .env$.mv
    .env$lib.name <- .mv$trans["lib.name"] # nolint
    tmp <- list(
      dllfile = rxode2::rxDll(.env$rxDll),
      ode_solver = as.vector(.mv$trans["ode_solver"]),
      ode_solver_ptr = as.vector(.mv$trans["ode_solver_ptr"]),
      prefix = as.vector(.mv$trans["prefix"]),
      model = model,
      isValid = eval(bquote(function() {
        with(.(.env), isValid())
      })),
      parse = eval(bquote(function() {
        with(.(.env), parse())
      })),
      compile = eval(bquote(function() {
        with(.(.env), compile())
      })),
      dynLoad = eval(bquote(function() {
        with(.(.env), dynLoad())
      })),
      dynUnload = eval(bquote(function() {
        with(.(.env), dynUnload())
      })),
      modelDir = .env$mdir, # model directory
      get.modelVars = eval(bquote(function() {
        with(.(.env), get.modelVars())
      })),
      delete = eval(bquote(function() {
        with(.(.env), delete())
      })),
      get.index = eval(bquote(function(...) {
        with(.(.env), get.index(...))
      })),
      .rxDll = .env$rxDll,
      rxDll = eval(bquote(function() {
        with(.(.env), return(rxDll))
      }))
    )
    tmp <- list2env(tmp, parent = .env)
    class(tmp) <- "RxCompilationManager"
    .env$cmpMgr <- tmp
    ## Strip source refs from the generated helper closures.  Under
    ## devtools::load_all() (keep.source=TRUE) each eval(bquote(function(){...}))
    ## closure carries a srcref to the pkgload srcfile of rxode2.R, whose lazy
    ## `lines` promise captures the entire session -- serializing any one of them
    ## drags the whole session into the rds.  removeSource() drops the srcref
    ## (no-op for installed/source-less builds).
    for (.n in ls(.env, all.names = TRUE)) {
      if (is.function(.env[[.n]])) assign(.n, removeSource(.env[[.n]]), envir = .env)
    }
    for (.n in ls(.env$cmpMgr, all.names = TRUE)) {
      .f <- get(.n, envir = .env$cmpMgr)
      if (is.function(.f)) assign(.n, removeSource(.f), envir = .env$cmpMgr)
    }
    ## Two closures escape the sweep above -- assignPtr's `.f`, and `.badBuild` inside
    ## the LIST .rxDll$.call, which ls() never walks.  They hold independent references
    ## to the same srcfilealias, so leaving either keeps the session alive and the sweep
    ## measures as no change at all.  See rxStripModelSrc().
    rxStripModelSrc(.env)
    .env$calcJac <- (length(.mv$dfdy) > 0)
    .env$calcSens <- (length(.mv$sens) > 0)
    class(.env) <- "rxode2"
    rxode2::rxForget()
    if (!is.null(.env$package)) {
      .o <- rxDll(.env)
      .o <- paste0(substr(.o, 0, nchar(.o) - nchar(.Platform$dynlib.ext)), ".o")
      if (file.exists(.o)) {
        unlink(.o)
      }
      .make <- file.path(.env$mdir, "Makevars")
      if (file.exists(.make)) {
        unlink(.make)
      }
      if (.rxPkgLoaded(.env$package)) {
        .ns <- loadNamespace(.env$package)
        if (!exists(".rxUpdated", .ns)) {
          stop("cannot update package model", call. = FALSE)
        } else {
          .as <- .ns$.rxUpdated
          assign(.env$modName, .env)
        }
      }
    } else {
      rxode2::rxIsLoaded(.env) # Show this is loaded.
    }
    return(.env)
  }

#' @rdname rxode2
#' @export
RxODE <- rxode2

#' @rdname rxode2
#' @export
rxode <- rxode2

#' Get model properties without compiling it.
#'
#' @param mv rxode2 model variables
#'
#' Sensitivity-named states (`rx__sens_<state>_BY_<var>__`) are
#' stripped of their `d/dt()` when calcJac/calcSens regenerate the
#' sensitivity block.  A state that is read by `delay()` is a
#' load-bearing ODE (`delay(X, T)` requires `d/dt(X)`), so it must
#' never be stripped -- e.g. nlmixr2est's analytic-cov augmented model
#' supplies delayed sensitivity ODEs directly.  Returns the sens
#' states safe to strip (those not referenced by any delay() term).
#'
#' @return rxode2 trans list
#'
#' @author Matthew L. Fidler
#' @family Developer API
.rxSensStrippable <- function(mv) {
  .sens <- mv$sens
  if (length(.sens) == 0) {
    return(.sens)
  }
  if (!isTRUE(mv$flags[["hasDelay"]] == 1L)) {
    return(.sens)
  }
  .delayed <- tryCatch(.rxDelayTerms(mv)$state, error = function(e) NULL)
  setdiff(.sens, .delayed)
}

# Normalized model text without the d/dt() of the sensitivity states `strip`.
# Once no d/dt(rx__sens_*) is left, a line still reading a dose-time slot (a
# temporary rxOptExpr() hoisted out of them) goes too: it feeds only those
# lines, and the parser refuses the slot without them.
.rxSensStripText <- function(txt, strip) {
  .new <- setNames(
    gsub(
      rex::rex("d/dt(", or(strip), ")=", zero_or_more(none_of("\n")), "\n"),
      "",
      txt
    ),
    NULL
  )
  .ln <- strsplit(.new, "\n", fixed = TRUE)[[1]]
  if (!any(startsWith(.ln, "d/dt(rx__sens_"))) {
    .drop <- grepl(.rxTlSlotRe, .ln, perl = TRUE)
    if (any(.drop)) {
      .new <- paste0(paste(.ln[!.drop], collapse = "\n"), "\n")
    }
  }
  .new
}

## symengine rewrites a literal `THETA_1_`/`ETA_1_` parameter to the reserved
## indexed form `THETA[1]`/`ETA[1]` inside expressions, but the Jacobian dy()
## targets and the original param() declaration keep the literal form.  In a
## calcJac/calcSens reassembly the two forms then coexist and rxode2 treats them
## as two distinct parameters (so `params=` keyed by the literal name cannot fill
## the indexed one).  Restore the literal name for exactly the indices the
## original model declared as literals -- native `THETA[1]` models (whose params
## are the indexed form) declare no such literal and are left untouched.
## In-model dosing calls (bolus(), evid_(), ...) that rxPrune() captured as
## `rxCaptureId<N>` before the symengine load; put them back into a reassembled
## model.  collapseModel drops ..lhs, so keep the capture definitions then.
.rxRestoreDosingLines <- function(s, collapseModel = FALSE) {
  .restore <- s$..restoreLines
  if (length(.restore) == 0L) {
    return(NULL)
  }
  if (collapseModel) {
    .restore <- c(grep("^rxCaptureId[0-9]+=", s$..lhs, value = TRUE), .restore)
  }
  .restore
}

.rxRestoreLiteralThetaEta <- function(txt, params) {
  .lit <- grep("^(THETA|ETA)_[0-9]+_$", params, value = TRUE)
  for (.p in .lit) {
    .m <- regmatches(.p, regexec("^(THETA|ETA)_([0-9]+)_$", .p))[[1]]
    txt <- gsub(paste0(.m[2], "[", .m[3], "]"), .p, txt, fixed = TRUE)
  }
  txt
}

#' Get the rxode2 model variables without compiling the model
#'
#' Normalizes the input to an `rxModelVars` object and optionally
#' rewrites the model text first: adding/stripping forward
#' sensitivity equations (`calcSens`/`calcSens2`/`calcSens3`),
#' adding/removing the `df()/dy()` Jacobian block (`calcJac`),
#' dropping LHS definitions (`collapseModel`), or converting to an
#' inductive linearization model (`indLin`).
#'
#' @param model The model to get the model variables from.  It can
#'   be: rxode2 model text (a character string, `rxModelText`, or a
#'   `{}` expression), a function or call whose body is the model, an
#'   `rxode2` object, an `rxModelVars` object, an `rxDll` object, or
#'   anything else `rxModelVars()` accepts.
#'
#' @inheritParams rxode2
#'
#' @return An `rxModelVars` object of the (possibly rewritten) model
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' rxGetModel("d/dt(depot) = -ka*depot; d/dt(central) = ka*depot - kel*central")
#'
#' @export
#' @keywords internal
rxGetModel <- function(
  model,
  calcSens = NULL,
  calcJac = NULL,
  collapseModel = NULL,
  indLin = FALSE,
  calcSens2 = NULL,
  calcSens3 = NULL
) {
  # start queued background builds whose slot came free (R/compileAsync.R)
  .rxCompileAsyncPump()
  if (is(substitute(model), "call")) {
    model <- model
  }
  if (is(substitute(model), "{")) {
    model <- deparse(substitute(model))
    if (model[1] == "{") {
      model <- model[-1]
      model <- model[-length(model)]
    }
    model <- paste(model, collapse = "\n")
  } else if (inherits(model, "function") || inherits(model, "call")) {
    model <- deparse(body(model))
    if (model[1] == "{") {
      model <- model[-1]
      model <- model[-length(model)]
    }
    model <- paste(model, collapse = "\n")
  } else if (inherits(model, "name")) {
    model <- eval(model)
  } else if (inherits(model, "character") || inherits(model, "rxModelText")) {
    model <- as.vector(model)
  } else if (inherits(model, "rxode2")) {
    model <- rxModelVars(model)
    ## class(model) <- NULL;
  } else if (inherits(model, "rxModelVars")) {} else if (inherits(model, "rxDll")) {
    model <- model$args$model
  } else {
    model <- rxModelVars(model)
    if (!inherits(model, "rxModelVars")) {
      stop("cannot figure out how to handle the model argument", call. = FALSE)
    }
  }
  .oldEventSensKey <- .rxState$eventSensCacheKey
  on.exit(.rxState$eventSensCacheKey <- .oldEventSensKey, add = TRUE)
  ## `.rxState$indLinInfo` is a session global folded into the parsed md5 by rxMd5().  It
  ## is an OUTPUT of parsing (this call's own indLin/mexp branches below re-set
  ## it before codegen), never an input, so clear any value left by a prior
  ## build BEFORE the parse below hashes the model -- otherwise a stale
  ## descriptor from an earlier matrix-exponential build (or from a rxSensMatExp
  ## that never fully compiled) makes an unrelated plain model hash differently
  ## depending on build order.
  .rxState$indLinInfo <- list()
  ## Model variables are returned below WITHOUT re-parsing, so the parser-global
  ## linCmt() state -- both `_rxode2_isLinCmt` and the text `linCmtGen()`
  ## rewrites -- would still describe whatever was parsed last.  Model variables
  ## that still carry an unexpanded `linCmt()` then never got expanded, and
  ## `linCmt()` reached the C code generator verbatim (nlmixr2/rxode2#1227).
  ## Re-parse from the normalized text so the parse state matches the model in
  ## hand; already-expanded (`linCmtA()`/`linCmtB()`) models short-circuit as
  ## before.
  if (inherits(model, "rxModelVars") && .rxHasUnexpandedLinCmt(model)) {
    model <- setNames(rxNorm(model), NULL)
  }
  .ret <- rxModelVars(model)
  ## indLin=TRUE builds its sensitivities with rxSensMatExp() from the
  ## unexpanded model; expanding here first nests rx__sens_rx__sens_* states.
  if (indLin && !is.null(calcSens) && !isFALSE(calcSens)) {
    if (isTRUE(calcSens)) {
      calcSens <- .rxParams(model, TRUE)
    }
    .lhs0 <- .ret$lhs
    .mexpCode <- rxSensMatExp(.ret, calcSens = calcSens, calcSens2 = calcSens2, calcSens3 = calcSens3)
    if (isTRUE(collapseModel) && length(.lhs0) > 0L) {
      ## The user's own outputs become local (~) assignments.
      .mexpCode <- rxNorm(rxModelVars(.mexpCode))
      for (.l in .lhs0) {
        .re <- gsub(".", "\\.", .l, fixed = TRUE)
        .mexpCode <- gsub(paste0("(^|\n)", .re, "="), paste0("\\1", .l, "~"), .mexpCode)
      }
    }
    .ret <- rxModelVars(.mexpCode)
    .rxState$indLinInfo <- .ret$indLin
    return(.ret)
  }
  if (!is.null(calcSens)) {
    .calcSens <- TRUE
    if (is(calcSens, "logical")) {
      if (!calcSens) {
        .calcSens <- FALSE
      }
    }
    if (.calcSens) {
      if (length(rxState(.ret)) == 0L) {
        stop("sensitivities do not make sense for models without ODEs", call. = FALSE)
      }
      .stateInfo <- .rxGenFunState(.ret)
      # third order has no exact jump at a moving switch: its derivative is 0
      # and let .rxTimeSwitchCheck() warn
      .rxSEstate$mtimeSmooth <- !is.null(calcSens3)
      .rxSEstate$clockSmooth <- isTRUE(.rxState$eventSensFd)
      .s <- tryCatch(
        .rxLoadPrune(
          .ret,
          FALSE,
          pkTime = TRUE,
          timeSwitch = if (is.null(calcSens3)) TRUE else "check",
          histName = if (isTRUE(calcSens)) .rxParams(.ret, TRUE) else unique(c(calcSens, calcSens2, calcSens3))
        ),
        finally = {
          .rxSEstate$mtimeSmooth <- FALSE
          .rxSEstate$clockSmooth <- FALSE
        }
      )
      .s$..stateInfo <- .stateInfo
      if (rxIs(calcSens, "logical") && calcSens) {
        calcSens <- .rxParams(model, TRUE)
      }
      .sensPars <- .rxParams(model, TRUE)
      calcSens <- .rxSensVarNames(calcSens, .sensPars)
      if (!is.null(calcSens2)) {
        calcSens2 <- .rxSensVarNames(calcSens2, .sensPars)
      }
      if (!is.null(calcSens3)) {
        calcSens3 <- .rxSensVarNames(calcSens3, .sensPars)
      }
      ## the 2nd-order equations read the 1st-order sensitivities of both parameters
      if (length(.miss <- setdiff(calcSens2, calcSens))) {
        stop(
          "'calcSens2' must be a subset of 'calcSens' (every second-order parameter needs its own ",
          "first-order sensitivity); not in 'calcSens': ",
          paste(.miss, collapse = ", "),
          call. = FALSE
        )
      }
      .rxMtimeCmpCheck(.s, unique(c(calcSens, calcSens2, calcSens3)))
      .rxTimeSwitchCheck(.s, unique(c(calcSens, calcSens2, calcSens3)))
      .rxDoseClockSwitchCheck(
        .s,
        rxStateOde(.s),
        unique(c(calcSens, calcSens2, calcSens3)),
        second = !is.null(calcSens2),
        served = is.null(calcSens3) && !isTRUE(.rxState$eventSensFd)
      )
      .tswLines <- .rxTimeSwitchLines(.s, unique(c(calcSens, calcSens2, calcSens3)))
      ## the parameter columns of the Jacobian are exactly the ones differentiated
      .rxJacobian(.s, unique(c(calcSens, calcSens2, calcSens3)))
      ## base ODE states, captured BEFORE .rxSens splices in the rx__sens_*
      ## variational compartments -- used to build the full-system stiff Jacobian
      ## by reusing the F_X/F_p just computed (see .rxFwdSensJacBlock).
      .baseState <- rxStateOde(.s)
      if (!is(calcJac, "logical")) {
        calcJac <- FALSE
      }
      if (is.null(calcJac)) {
        calcJac <- FALSE
      }
      ## .rxSens augments the sensitivity ODEs with the delayed (variational)
      ## terms for delay() models (no-op otherwise).
      .rxSens(.s, calcSens)
      ## Second-order sensitivities (for a Hessian / population THETA path): the
      ## 2nd-order ODEs reference the 1st-order sens compartments, so they are
      ## generated *after* the 1st-order ones and both are emitted into the model.
      ## `..sens2` stays NULL (dropped from the paste) when calcSens2 is absent.
      .sens2 <- NULL
      ## options(rxode2.sensSymmetric) drops the mirrored 2nd-order pairs; a
      ## 3rd-order build keeps the dense grid (its event jumps need it)
      .sym <- isTRUE(getOption("rxode2.sensSymmetric", FALSE)) && is.null(calcSens3)
      if (!is.null(calcSens2)) {
        ## a modeled-dose model keeps the second order its third order reads
        assign("..sens3Next", !is.null(calcSens3), envir = .s)
        .rxSens(.s, calcSens, calcSens2, symmetric = .sym)
        .sens2 <- .s$..sens2
      }
      ## Third-order sensitivities (Phase H0): the 3rd-order ODEs reference
      ## the 2nd-order sens compartments (the pair calcSens2/calcSens3), so
      ## they are only generated when calcSens2 is *also* present; requires
      ## rxExpandSens3_ (PR #1092), which .rxSens() already dispatches to
      ## when given all three variable sets.
      .sens3 <- NULL
      if (!is.null(calcSens3)) {
        if (is.null(calcSens2)) {
          stop("'calcSens3' requires 'calcSens2' to be supplied", call. = FALSE)
        }
        .rxSens(.s, calcSens, calcSens2, calcSens3, symmetric = .sym)
        .sens3 <- .s$..sens3
      }
      .sensVars <- Filter(Negate(is.null), list(calcSens, calcSens2, calcSens3))
      .hist <- .rxHistSensLines(
        .s,
        .rxHistSensInfo(.s, unique(unlist(.sensVars))),
        c(.s$..sens, .sens2, .sens3),
        .sensVars
      )
      .tmp2 <- .rxLhsPost(.s, collapseModel)
      ## Jacobian for stiff (Rosenbrock/implicit) solvers.  `.rxJacobian(.s)`
      ## above ran over the ORIGINAL states only (it feeds the variational
      ## equations), so `.s$..jacobian` is the base-system Jacobian -- INCOMPLETE
      ## for the expanded state, because each rx__sens_* variational compartment
      ## adds its own nonzero Jacobian rows/cols (the sens x sens block is F_X,
      ## sens x base couples through dF_X/dy).  A stiff solver integrates the
      ## FULL expanded system, so it needs that system's Jacobian.  Recompute
      ## calcJac AFTER the sensitivity expansion: assemble the expanded model
      ## once with no Jacobian, reload it (registers base + sens as ODE states),
      ## and take .rxJacobian over the full state, then splice that df()/dy()
      ## block back in.  Without it the stiff solvers get J == 0 and boost's
      ## rosenbrock4 cannot even find a step size (others fall back to a costly
      ## numeric Jacobian).
      ## The df()/dy() Jacobian block must come AFTER every d/dt definition it
      ## references -- the full-system Jacobian references the rx__sens_* sens
      ## compartments, so it is spliced in after .sens/.sens2/.sens3 (a base-only
      ## Jacobian could sit above them, the full one cannot).
      .assembleSens <- function(.jacBlock) {
        paste(
          c(
            .s$..stateInfo["state"],
            .s$..mtimeLines,
            .tswLines,
            .s$..lhs0,
            .hist$pre,
            .rxLhsPre(.s, collapseModel),
            .s$..ddt,
            .s$..sens,
            .sens2,
            .sens3,
            .jacBlock,
            ## DDE non-constant pre-history: base past(state,tau)<-expr (dropped from
            ## ..ddt by the symengine interception) + per-sens-compartment histories
            ## past(rx__sens_state_BY_p__,tau)=d expr/d p.  Placed after every d/dt so
            ## the referenced (sensitivity) compartments are already defined.
            .s$..pastLines,
            ## DDE param-dependent-delay dose-jump: alag()/f() on the sens compartments
            ## (no-op unless rxSolve adds the mirroring sens-compartment doses).
            .s$..sensDelayAlagF,
            ## DDE param-dependent-delay 2nd-order breaking-point jump: alag()/f() on
            ## the 2nd-order sens compartments (no-op unless rxSolve adds the t0 doses).
            .s$..sens2DelayAlagF,
            .tmp2,
            .hist$post,
            .rxRestoreDosingLines(.s, collapseModel),
            .s$..stateInfo["statef"],
            .s$..stateInfo["dvid"],
            ""
          ),
          collapse = "\n"
        )
      }
      .jacBlock <- ""
      if (calcJac) {
        ## Ordinary ODE forward sensitivities: build the full-system Jacobian by
        ## REUSING the F_X/F_p already computed for the variational equations,
        ## computing only the sens x base block (== 0 for linear F).  Fall back to
        ## a fresh full-system .rxJacobian when 2nd/3rd-order sens compartments are
        ## present (their block structure is not covered by the reuse), or if the
        ## reuse errors for any reason.  (For ODE models the eventSens jump uses a
        ## central difference of dydt, not calc_jac, so this fuller Jacobian only
        ## ever feeds the stiff ODE steppers.  indLin / matExp models are a
        ## matrix-exponential method, out of scope for stiff ODE stepping.)
        .jacLines <- NULL
        if (is.null(calcSens2) && is.null(calcSens3)) {
          .jacLines <- tryCatch(.rxFwdSensJacBlock(.s, .baseState, calcSens), error = function(e) NULL)
        }
        if (is.null(.jacLines)) {
          .sj <- .rxLoadPrune(rxModelVars(.assembleSens("")), FALSE)
          .jacLines <- .rxJacobian(.sj, FALSE)
        }
        .jacBlock <- paste(.jacLines, collapse = "\n")
      }
      .new <- .assembleSens(.jacBlock)
      .ret <- rxModelVars(.new)
    } else {
      ## calcSens=FALSE removes the sensitivity equations.
      .stateInfo <- .rxGenFunState(.ret)
      .s <- .rxLoadPrune(.ret, FALSE, pkTime = TRUE)
      .s$..stateInfo <- .stateInfo
      .sensStrip <- .rxSensStrippable(.ret)
      if (length(.sensStrip) != 0) {
        .ret <- rxModelVars(.rxSensStripText(.ret$model["normModel"], .sensStrip))
      }
      .calcJac <- FALSE
      if (!is.null(calcJac)) {
        if (is(calcJac, "logical")) {
          if (calcJac) {
            .calcJac <- TRUE
          }
        }
      }
      if (.calcJac) {
        .rxJacobian(.s)
        ## calcJac=TRUE, calcSens=FALSE
      }
      .tmp1 <- .s$..jacobian
      if (!.calcJac) {
        .tmp1 <- ""
      }
      .tmp2 <- .rxLhsPost(.s, collapseModel)
      .new <- paste(
        c(
          .s$..stateInfo["state"],
          .s$..mtimeLines,
          .s$..lhs0,
          .rxLhsPre(.s, collapseModel),
          .s$..ddt,
          .tmp1,
          .tmp2,
          .rxRestoreDosingLines(.s, collapseModel),
          .s$..stateInfo["statef"],
          .s$..stateInfo["dvid"],
          ""
        ),
        collapse = "\n"
      )
      .ret <- rxModelVars(.new)
    }
  } else if (!is.null(calcJac)) {
    .sensStrip <- .rxSensStrippable(.ret)
    if (length(.sensStrip) != 0) {
      .ret <- rxModelVars(.rxSensStripText(.ret$model["normModel"], .sensStrip))
    }
    .calcJac <- TRUE
    if (is(calcJac, "logical")) {
      if (!calcJac) {
        .calcJac <- FALSE
      }
    }
    .litParams <- .ret$params
    if (.calcJac) {
      if (length(rxState(.ret)) <= 0) {
        ## Jacobian capitalized because it should be spelled with a capital
        stop("Jacobians do not make sense for models without ODEs", call. = FALSE)
      }
      .stateInfo <- .rxGenFunState(.ret)
      .s <- .rxLoadPrune(.ret, FALSE, pkTime = TRUE)
      .s$..stateInfo <- .stateInfo
      .rxJacobian(.s)
      .tmp1 <- .s$..jacobian
      if (!.calcJac) {
        .tmp1 <- ""
      }
      .tmp2 <- .rxLhsPost(.s, collapseModel)
      .new <- paste(
        c(
          .s$..stateInfo["state"],
          .s$..mtimeLines,
          .s$..lhs0,
          .rxLhsPre(.s, collapseModel),
          .s$..ddt,
          .rxPastBaseLinesFromEnv(.s),
          .tmp1,
          .tmp2,
          .rxRestoreDosingLines(.s, collapseModel),
          .s$..stateInfo["statef"],
          .s$..stateInfo["dvid"],
          ""
        ),
        collapse = "\n"
      )
      .new <- .rxRestoreLiteralThetaEta(.new, .litParams)
      .ret <- rxModelVars(.new)
    } else {
      ## remove Jacobian
      .stateInfo <- .rxGenFunState(.ret)
      .s <- .rxLoadPrune(.ret, FALSE, pkTime = TRUE)
      .s$..stateInfo <- .stateInfo
      .tmp2 <- .rxLhsPost(.s, collapseModel)
      .new <- paste(
        c(
          .s$..stateInfo["state"],
          .s$..mtimeLines,
          .s$..lhs0,
          .rxLhsPre(.s, collapseModel),
          .s$..ddt,
          .rxPastBaseLinesFromEnv(.s),
          .tmp2,
          .rxRestoreDosingLines(.s, collapseModel),
          .s$..stateInfo["statef"],
          .s$..stateInfo["dvid"],
          ""
        ),
        collapse = "\n"
      )
      .new <- .rxRestoreLiteralThetaEta(.new, .litParams)
      .ret <- rxModelVars(.new)
    }
  }
  if (indLin) {
    ## Convert the ODE model to a pure matrix exponential model using
    ## rxToIndLin() so it uses doIndLin == 1/2 (not the old 3/4 paths).
    .mexpCode <- rxToIndLin(.ret)
    .ret <- rxModelVars(.mexpCode)
    .rxState$indLinInfo <- .ret$indLin
  } else if (length(.ret$indLin) == 4L) {
    ## NONMEM-like matrix exponential model: the parser already set up
    ## a 4-element indLin list via genModelVars.c (when tb.isMexp=1).
    ## Propagate it to .rxState$indLinInfo so codegen serializes it into the DLL.
    .rxState$indLinInfo <- .ret$indLin
  } else {
    ## This model has NO indLin structure -- `.rxState$indLinInfo` MUST be reset
    ## here rather than left as-is, or it silently carries over the LAST
    ## matExp/indLin model's 4-element descriptor into this (unrelated)
    ## plain-ODE model's compiled vars via rxCompile.rxModelVars()'s
    ## `.rxModelVarsLast[[17]] <- .rxState$indLinInfo` line. `.clearME()` resets
    ## this too, but only fires via `on.exit()` on the FULL compile
    ## closure (R/rxode2.R's `.env$compile`) -- code paths that call
    ## rxGetModel()/rxSensMatExp() WITHOUT ever fully compiling/solving a
    ## model (e.g. inspecting rxSensMatExp()'s generated text directly, as
    ## in several test-mexp-nonmem.R tests) never reach that on.exit, so
    ## `.rxState$indLinInfo` leaked forward and corrupted the NEXT unrelated
    ## model's `mv$indLin` (and hence its solve-time method dispatch:
    ## rxSolve.default force-selects method="indLin" whenever
    ## `length(rxModelVars(object)$indLin) > 0L`) -- confirmed by FD/CI as
    ## a real, reproducible "C stack overflow" / uncaught Rcpp::exception
    ## crash (`unsupported indLin code: 0`) when an unrelated population
    ## solve ran right after such a test. Resetting unconditionally here
    ## (whenever THIS model isn't indLin) closes the leak at its source.
    if (length(.rxState$indLinInfo) > 0L) {
      .rxState$indLinInfo <- list()
    }
  }
  return(.ret)
}

#' Add item to solved system of equations
#'
#' @title rxChain  Chain or add item to solved system of equations
#'
#' @param obj1 Solved object.
#'
#' @param obj2 New object to be added/piped/chained to solved object.
#'
#' @return When `newObject` is an event table, return a new
#'     solved object with the new event table.
#'
#' @author Matthew L. Fidler
#'
#' @keywords internal
#'
#' @family Developer API
#' @export
rxChain <- function(obj1, obj2) {
  .args <- rev(as.list(match.call())[-1])
  names(.args) <- c("obj", "solvedObject")
  return(do.call("rxChain2", .args, envir = parent.frame(1)))
}

#' @rdname rxChain
#' @export
"+.solveRxDll" <- function(obj1, obj2) {
  return(rxode2::rxChain(obj1, obj2))
}

#' Second command in chaining commands
#'
#' This is s3 method is called internally with `+` and `\%>\%` operators.
#'
#' @param obj the object being added/chained/piped to the solved object
#' @param solvedObject the solved object
#' @return chained operation
#' @keywords internal
#' @author Matthew L.Fidler
#' @export
rxChain2 <- function(obj, solvedObject) {
  UseMethod("rxChain2")
}

#' @rdname rxChain2
#' @export
rxChain2.default <- function(obj, solvedObject) {
  .args <- as.list(match.call())
  stop(
    sprintf(
      gettext("Do not know how to add %s to rxode2 solved object %s"),
      toString(.args[[2]]),
      toString(.args[[3]])
    ),
    call. = FALSE
  )
}

#' @rdname rxChain2
#' @export
rxChain2.EventTable <- function(obj, solvedObject) {
  .args <- rev(as.list(match.call())[-1])
  names(.args) <- c("object", "events")
  return(do.call("rxSolve", .args, envir = parent.frame(1)))
}

.isLatex <- function() {
  ## nocov start
  if (!("knitr" %in% loadedNamespaces())) {
    return(FALSE)
  }
  get("is_latex_output", asNamespace("knitr"))()
  ## nocov end
}
#' Internal function to figure out if this session supports Unicode
#'
#' @return boolean indicating if this session supports Unicode
#'
#' @keywords internal
#'
#' @export
.useUtf <- function() {
  ## nocov start
  opt <- getOption("cli.unicode", NULL)
  if (!is.null(opt)) {
    isTRUE(opt)
  } else {
    l10n_info()$`UTF-8` && !.isLatex()
  }
  ## nocov end
}
.rxState$getBoundRemember <- NULL
.getBound <- function(x, parent = parent.frame(2)) {
  ## nocov start
  if (!is.null(.rxState$getBoundRemember)) {
    return(.rxState$getBoundRemember)
  }
  .isRx <- try(rxIs(x, "rxode2"), silent = TRUE)
  if (inherits(.isRx, "try-error")) {
    .isRx <- FALSE
  }
  if (.isRx) {
    if (!is.null(x$package)) {
      return(substr(x$modName, nchar(x$package) + 2, nchar(x$modName)))
    }
  }
  bound <- do.call(
    "c",
    lapply(ls(globalenv()), function(cur) {
      if (identical(parent[[cur]], x)) {
        return(cur)
      }
      return(NULL)
    })
  )
  if (length(bound) > 1) {
    bound <- bound[1]
  }
  if (length(bound) == 0) {
    bound <- do.call(
      "c",
      lapply(ls(parent), function(cur) {
        if (identical(parent[[cur]], x)) {
          return(cur)
        }
        return(NULL)
      })
    )
    if (length(bound) > 1) {
      bound <- bound[1]
    }
    if (length(bound) == 0) {
      bound <- ""
    }
  }
  return(bound)
  ## nocov end
}
.getReal <- function(x) {
  ## Should always be in sync
  if (rxIs(x, "rxode2")) {
    if (!is.null(x$package)) {
      .ns <- loadNamespace(x$package)
      if (exists(".rxUpdated", .ns)) {
        .rxu <- get(".rxUpdated", .ns)
      }
      if (exists(x$modName, .rxu)) {
        return(get(x$modName, .rxu))
      }
    }
  }
  return(x)
}

#' Return the rxode2 coefficients
#'
#' This returns the parameters , state variables
#'
#' @param object is an rxode2 object
#' @param ... ignored arguments
#'
#' @return a rxCoef object with the following
#'
#' * `params`  is a list of strings for parameters for the rxode2 object
#' * `state` is a list of strings for the names of each state in
#'     the rxode2 object.
#' * `ini` is the model specified default values for the
#'     parameters.
#' * `rxode2` is the referring rxode2 object
#' @author Matthew L.Fidler
#' @keywords internal
#' @importFrom stats coef
#'
#' @export
coef.rxode2 <- function(object, ...) {
  .ret <- rxode2::rxModelVars(object)[c("params", "state", "ini", "sens", "fn.ini")]
  .ret$rxode2 <- object
  class(.ret) <- "rxCoef"
  return(.ret)
}

.rxPre <- function(model, modName = NULL, eventSensCode = NULL) {
  if (!is.null(modName)) {
    if (is.null(.rxState$pkg)) {
      .modelPrefix <- paste0(gsub("\\W", "_", modName), "_", .Platform$r_arch, "_")
    } else {
      .modelPrefix <- paste0(gsub("\\W", "_", modName), "_")
    }
  } else {
    .mv <- rxModelVars(model)
    if (.Call(`_rxode2_codeLoaded`) == 0L) {
      .rxModelVarsCharacter(setNames(rxNorm(.mv), NULL))
    }
    .cache <- .rxState$modelVarsCCache
    .modelPrefix <- paste0("rx_", .mv$md5["parsed_md5"], "_", .Platform$r_arch, "_")
  }
  # `eventSensCode` changes the GENERATED C but is not part of the model text, so
  # without it two variants of one model (event sensitivities on vs off) derive the
  # same prefix -- and therefore the same .c/.so path in the rxode2 cache.  The second
  # build overwrites the first, while any model object created earlier still resolves
  # its entry points BY NAME (R_GetCCallable) and so silently starts executing the
  # other variant: declared `lhs` width unchanged, most slots never written.  See #1171.
  #
  # Only extend the prefix when there IS event-sensitivity code, so every existing
  # cache entry keeps its current path and nothing is invalidated for the common case.
  .esKey <- .rxEventSensKey(eventSensCode)
  if (nzchar(.esKey)) {
    .modelPrefix <- paste0(substr(.modelPrefix, 0, nchar(.modelPrefix) - 1), "es", .esKey, "_")
  }
  return(.modelPrefix)
}

#' Drop the srcrefs that pin a whole R session onto a compiled model
#'
#' A compiled model is kept in `.rxModels` for the life of the session, so
#' anything it retains is retained forever.  [utils::removeSource()] is already
#' swept over the model environment and its `cmpMgr`, but two closures escape
#' that sweep -- `.f` in `assignPtr`'s environment and `.badBuild` in the list
#' `.rxDll$.call` -- and each holds an independent reference to a srcref whose
#' `srcfilealias` captures the session, so both must be stripped.  Called
#' internally by [rxode2()]; exported for downstream packages that build models
#' themselves.
#'
#' @param mod compiled rxode2 model
#' @return `mod`, modified in place
#' @examples
#' \donttest{
#' mod <- rxode2({
#'   d/dt(intestine) <- -a * intestine
#'   d/dt(blood) <- a * intestine - b * blood
#' })
#' rxStripModelSrc(mod)
#' }
#' @export
#' @keywords internal
rxStripModelSrc <- function(mod) {
  if (!is.environment(mod)) {
    return(mod)
  }
  .strip <- function(env, nm) {
    if (!is.environment(env)) {
      return(invisible(NULL))
    }
    .f <- tryCatch(get(nm, envir = env, inherits = FALSE), error = function(e) NULL)
    if (is.function(.f)) {
      tryCatch(assign(nm, removeSource(.f), envir = env), error = function(e) NULL)
    }
    invisible(NULL)
  }
  .ap <- tryCatch(get("assignPtr", envir = mod, inherits = FALSE), error = function(e) NULL)
  if (is.function(.ap)) {
    .strip(environment(.ap), ".f")
  }
  .dll <- tryCatch(get(".rxDll", envir = mod, inherits = FALSE), error = function(e) NULL)
  if (is.list(.dll) && is.function(.dll$.call)) {
    .strip(environment(.dll$.call), ".badBuild")
  }
  mod
}

#' Short digest of the event-sensitivity code bodies, or "" when there are none
#'
#' Part of the compiled-model cache key: two builds of one model text whose
#' `eventSensCode` differs generate different C and must not share a `.so`.
#' @param eventSensCode character vector of C body lines, or NULL
#' @return a short hex string, or "" when there is no event-sensitivity code
#' @noRd
.rxEventSensKey <- function(eventSensCode) {
  if (is.null(eventSensCode)) {
    return("")
  }
  .code <- as.character(eventSensCode)
  # NA is normalized to "" IN PLACE rather than dropped: dropping changes the vector's
  # LENGTH, which both makes c("a", NA) and c("a") key differently (a needless
  # recompile) and -- worse -- lets two different slot layouts collapse onto one key.
  .code[is.na(.code)] <- ""
  if (length(.code) == 0L || !any(nzchar(.code))) {
    return("")
  }
  # digest the VECTOR, not a pasted string: a slot's body may itself contain newlines,
  # so any in-band separator is ambiguous -- c("a\nb", "") and c("a", "b") would have to
  # be told apart by trailing-separator count alone.  Serializing the vector keeps the
  # element boundaries.
  substr(digest::digest(.code, algo = "md5"), 1L, 8L)
}

.md5Rx <- NULL

#' Is this string the name of a model file, and not model text?
#'
#' `file.exists()` of a string of exactly `PATH_MAX` bytes (1024 on macOS, 4096
#' on linux) warns and can answer `TRUE` when a warning handler runs before it
#' returns (#3161); model text with more than one line is never a file name.
#'
#' @param x length one character: model text or a file name
#' @return logical scalar
#' @noRd
.rxIsModelFile <- function(x) {
  !grepl("\n", x, fixed = TRUE, useBytes = TRUE) && suppressWarnings(file.exists(x))
}

#' Return the md5 of an rxode2 object or file
#'
#' This md5 is based on the model and possibly the extra c code
#' supplied for the model.  In addition the md5 is based on syntax
#' options, compiled rxode2 library md5, and the rxode2
#' version/repository.
#'
#' @inheritParams rxode2
#'
#'
#' @param ... ignored arguments
#'
#' @return If this is a rxode2 object, return a named list:
#'
#' * `file_md5` is the model's file's md5
#'
#' * `parsed_md5`  is the parsed model's file's md5.
#'
#' Otherwise return the md5 based on the arguments provided
#'
#' @keywords internal
#' @author Matthew L.Fidler
#' @export rxMd5
rxMd5 <- function(
  model, # Model File
  ...
) {
  ## rxMd5 returns MD5 of model file.
  ## digest(file = TRUE) includes file times, so it doesn't work for this needs.
  if (missing(model)) {
    return(rxode2.md5)
  } else if (is(model, "character")) {
    if (length(model) == 1) {
      if (.rxIsModelFile(model)) {
        .ret <- readLines(model, warn = FALSE)
      } else {
        .ret <- model
      }
    } else {
      if (any(names(model) == "normModel")) {
        .ret <- setNames(model["normModel"], NULL)
        if (any(names(model) == "indLin")) {
          if (model["indLin"] != "") {
            .ret <- setNames(
              paste0(
                .ret,
                "\n",
                model["indLin"]
              ),
              NULL
            )
          }
        }
      } else {
        stop("unknown model", call. = FALSE)
      }
    }
    ## rxSyncOptions()
    .tmp <- c(
      getOption("rxode2.syntax.allow.ini", TRUE),
      getOption("rxode2.calculate.jacobian", FALSE),
      getOption("rxode2.calculate.sensitivity", FALSE)
    )
    .ret <- c(
      .ret,
      .tmp,
      .rxIndLinStrategy,
      .rxIndLinState,
      .rxState$linCmtSens,
      .udfMd5Info(),
      .rxState$fullPrint
    )
    if (is.null(.md5Rx)) {
      .tmp <- getLoadedDLLs()$rxode2
      class(.tmp) <- "list"
      assignInMyNamespace(".md5Rx", digest::digest(.tmp$path, file = TRUE, algo = "xxhash64"))
    }
    ## new rxode2 DLLs gives different digests.
    .ret <- c(.ret, .md5Rx)
    ## Add version and github repository information
    .ret <- c(.ret, .rxVersion)
    return(list(
      text = model,
      digest = digest::digest(list(.ret, .rxState$indLinInfo), serialize = TRUE, algo = "md5")
    ))
  } else {
    rxode2::rxModelVars(model)$md5
  }
} # end function rxMd5

.rxState$lastModels <- NULL

.rxShouldUnload <- function(parseMd5) {
  if (is.null(.rxState$lastModels)) {
    return(TRUE)
  }
  return(!(parseMd5 %in% .rxState$lastModels))
}

.rxTimeId <- function(parseMd5) {
  if (exists(parseMd5, envir = .rxModels)) {
    .timeId <- get(parseMd5, envir = .rxModels)
  } else {
    .timeId <- as.integer(Sys.time())
    assign(parseMd5, .timeId, envir = .rxModels)
    .rxLastModels <- c(parseMd5, .rxState$lastModels)
    .nKeep <- getOption("rxode2.dontUnload", 10)
    .nKeep <- as.integer(.nKeep)
    if (.nKeep <= 0L) {
      .rxLastModels <- NULL
    } else if (length(.rxLastModels) < .nKeep) {
      .rxLastModels <- .rxLastModels[seq_len(.nKeep)]
    }
    .rxState$lastModels <- .rxLastModels
  }
  return(.timeId)
}

#' Translate the model to C code if needed
#'
#' This function translates the model to C code, if needed
#'
#'
#' @inheritParams rxode2
#'
#'
#' @param modelPrefix Prefix of the model functions that will be
#'     compiled to make sure that multiple rxode2 objects can coexist
#'     in the same R session.
#'
#' @param md5 Is the md5 of the model before parsing, and is used to
#'     embed the md5 into DLL, and then provide for functions like
#'     [rxModelVars()].
#'
#' @param fullOptKey `rxode2.fullOpt` level key folded into the parsed md5
#'     ("" at "none"); a formal for the same memoise reason as `eventSensKey`.
#'
#' @param eventSensKey event ("jump") sensitivity mode key folded into
#'     the parsed md5 cache key so the same model text translated in
#'     different modes (e.g. `"fd"` vs `"jump"`) compiles to distinct
#'     DLLs instead of colliding on a cached translation.  Defaults to
#'     the session global `.rxState$eventSensCacheKey` (set by [rxode2()]
#'     before parsing); an empty string leaves the md5 unchanged so the
#'     legacy `"fd"` path keeps existing caches valid.  It is a formal
#'     argument (rather than read from the global in the body) because
#'     `rxTrans.character` is memoised and `memoise` keys on
#'     default-valued formals, so the cache distinguishes the modes.
#'
#' @param ... Ignored parameters.
#'
#'
#' @param modVars returns the model variables instead of the named
#'     vector of translated properties.
#'
#'
#'
#' @return a named vector of translated model properties
#'       including what type of jacobian is specified, the `C` function prefixes,
#'       as well as the `C` functions names to be called through the compiled model.
#' @seealso [rxode2()], [rxCompile()].
#' @author Matthew L.Fidler
#' @family Developer API
#' @export
rxTrans <- function(
  model,
  modelPrefix = "", # Model Prefix
  md5 = "", # Md5 of model
  modName = NULL, # Model name for DLL
  modVars = FALSE, # Return modVars
  ...
) {
  UseMethod("rxTrans")
} # end function rxTrans


#' @rdname rxTrans
#' @export
rxTrans.default <- function(
  model,
  modelPrefix = "", # Model Prefix
  md5 = "", # Md5 of model
  modName = NULL, # Model name for DLL
  modVars = FALSE, # Return modVars
  ...
) {
  .mv <- rxode2::rxModelVars(model)
  if (modVars) {
    return(.mv)
  } else {
    return(c(.mv$trans, .mv$md5))
  }
}

.rxState$meCode <- ""

## Event ("jump") sensitivities: current mode folded into the parsed md5 (cache
## key) so that the same model text built in different modes compiles to distinct
## DLLs.  Empty for the default "fd" path -> md5 unchanged (existing caches stay
## valid).  Set by rxode2() before parsing; see .rxEventSensMode().
.rxState$eventSensCacheKey <- ""

#' The body of [rxTrans.character()], without the memoisation
#'
#' `rxTrans.character()` is memoised, and translating is not only a
#' computation: it also leaves the parsed model in the C parser's state, which
#' the code generator reads.  A caller that needs that state (rather than the
#' returned model variables) has to translate for real, so it calls this
#' directly -- see the `force` argument of \code{.rxModelVarsCharacter()}.
#'
#' @inheritParams rxTrans
#' @return a named vector of translated model properties, or the model
#'   variables when `modVars` is `TRUE`
#' @noRd
.rxTransCharacter <- function(
  model,
  modelPrefix = "", # Model Prefix
  md5 = "", # Md5 of model
  modName = NULL, # Model name for DLL
  modVars = FALSE, # Return modVars
  eventSensKey = .rxState$eventSensCacheKey, # nolint
  fullOptKey = .rxFullOptKey(), # nolint
  ...
) {
  ## `eventSensKey` MUST be a formal (defaulting to the session global) rather
  ## than read from `.rxState$eventSensCacheKey` inside the body: memoise keys on the
  ## arguments (including default-valued ones), so a body-read global would make
  ## "fd" and "jump" builds of the same model text share one memoise entry -- the
  ## first builder's mode-folded parsed_md5 would then be reused for the other
  ## mode and compiled with the wrong (empty/stale) dLag/dF.  As a formal it is
  ## part of the key, so each mode gets its own entry and its own parsed_md5.
  ## rxTrans returns a list of compiled properties
  .pde <- .rxPdeModelText(model)
  if (!is.null(.pde)) {
    model <- .pde
  }
  if (.rxIsModelFile(model)) {
    .isStr <- 0L
  } else {
    .isStr <- 1L
  }
  if (missing(md5)) {
    md5 <- rxMd5(model)$digest
  }
  .ret <- .Call(
    `_rxode2_trans`,
    model,
    modelPrefix,
    md5,
    .isStr,
    as.integer(crayon::has_color()),
    .rxState$meCode,
    .rxSupportedFuns(),
    .rxState$fullPrint
  )
  if (inherits(.ret, "try-error")) {
    message("model")
    if (.isStr == 0L) {
      message(suppressWarnings(readLines(model)))
    } else {
      message(model)
    }
    stop("cannot create rxode2 model", call. = FALSE)
  }
  .parsedMd5 <- rxMd5(c(
    .ret$model,
    .ret$ini,
    .ret$state,
    .ret$params,
    .ret$lhs
  ))$digest
  ## Fold the event-sensitivity mode into the parsed md5 so that the same
  ## normalized model built as "fd" vs "jump" compiles to distinct DLLs.  This is
  ## required for correctness independent of the codegen channel: the compiled
  ## DLL is keyed by parsed_md5, and a cache hit SKIPS codegen entirely -- so the
  ## mode-dependent dLag/dF bodies (which are NOT part of the normalized model
  ## text and so do not affect the base md5) must be reflected here, or a prior fd
  ## build (empty dLag/dF) is silently reused for a jump solve.  The fold must be
  ## a real re-digest: `rxMd5()` hashes only the `normModel`/`indLin` slots of its
  ## argument and ignores any extra vector elements, so appending the key to its
  ## input is a no-op.  "" (the "fd" default) leaves the md5 unchanged, preserving
  ## existing fd caches.
  if (nzchar(eventSensKey)) {
    .parsedMd5 <- digest::digest(c(.parsedMd5, paste0("eventSens=", eventSensKey)), serialize = TRUE, algo = "md5")
  }
  ## the code generated per function depends on rxode2.fullOpt; "" at "none"
  .parsedMd5 <- .rxFullOptMd5(.parsedMd5, fullOptKey)
  ## options(rxode2.subjConst = FALSE) keeps every line per call (#1726)
  if (!isTRUE(getOption("rxode2.subjConst", TRUE))) {
    .parsedMd5 <- digest::digest(c(.parsedMd5, "subjConst=0"), serialize = TRUE, algo = "md5")
  } else {
    if (!isTRUE(getOption("rxode2.subjConstCovKey", TRUE))) {
      .parsedMd5 <- digest::digest(c(.parsedMd5, "subjConstCovKey=0"), serialize = TRUE, algo = "md5")
    }
    ## a function registered with rxImpureFun() keeps its lines per call; the
    ## rxode2.fullOpt key already carries the registration unless it is "none"
    if (length(.rxImpureEnv$names) > 0L && identical(fullOptKey, "")) {
      .parsedMd5 <- digest::digest(
        c(.parsedMd5, paste0("subjConstImpure=", paste(sort(.rxImpureEnv$names), collapse = ","))),
        serialize = TRUE,
        algo = "md5"
      )
    }
  }
  ## the size of the pieces a very long function is cut into changes the C code
  ## (options(rxode2.chunk.bytes), see codegenChunk.h); an unset option leaves the md5 as it was
  .chunkBytes <- getOption("rxode2.chunk.bytes")
  if (
    is.numeric(.chunkBytes) &&
      length(.chunkBytes) == 1L &&
      is.finite(.chunkBytes) &&
      .chunkBytes >= 0 &&
      .chunkBytes <= 1e9
  ) {
    .parsedMd5 <- digest::digest(
      c(.parsedMd5, paste0("chunkBytes=", trunc(.chunkBytes))),
      serialize = TRUE,
      algo = "md5"
    )
  }
  md5 <- c(file_md5 = md5, parsed_md5 = .parsedMd5)
  .rxTimeId(md5["parsed_md5"])
  .ret$md5 <- md5
  if (.isStr == 1L) {
    ## Now update trans.
    .prefix <- paste0("rx_", md5["parsed_md5"], "_", .Platform$r_arch, "_")
    .libName <- substr(.prefix, 0, nchar(.prefix) - 1)
    .ret <- .Call(`_rxode2_rxUpdateTrans_`, .ret, .prefix, .libName)
  }
  ## dparser::dpReload();
  ## rxReload()
  if (modVars) {
    return(.ret)
  } else {
    return(c(.ret$trans, .ret$md5))
  }
}

#' @rdname rxTrans
#' @export
rxTrans.character <- memoise::memoise(.rxTransCharacter)

#' @rdname rxIsLoaded
#' @export
rxDllLoaded <- rxIsLoaded
#' Compile a model if needed
#'
#' This is the compilation workhorse creating the rxode2 model DLL
#' files.
#'
#' @inheritParams rxode2
#'
#' @param dir This is the model directory where the C file will be
#'     stored for compiling.
#'
#'     If unspecified, the C code is stored in a temporary directory,
#'     then the model is compiled and moved to the current directory.
#'     Afterwards the C code is removed.
#'
#'     If specified, the C code is stored in the specified directory
#'     and then compiled in that directory.  The C code is not removed
#'     after the DLL is created in the same directory.  This can be
#'     useful to debug the c-code outputs.
#'
#' @param prefix is a string indicating the prefix to use in the C
#'     based functions.  If missing, it is calculated based on file
#'     name, or md5 of parsed model.
#'
#'
#' @param force is a boolean stating if the (re)compile should be
#'     forced if rxode2 detects that the models are the same as already
#'     generated.
#'
#' @param eventSensCode character vector of length 14 giving the C body
#'     lines for the event ("jump") sensitivity helper functions
#'     `dLag`/`dF`/`dRate`/`dDur`/`d2F`/`d2Lag`/`d2Rate`/`d2Dur`/`d3F`/`dFQ`/
#'     `dLagJac`/`dLagQ`/`dDurQ`/`dMt` (in that order).  These are the per-model
#'     dosing-parameter total-derivative assignments produced by the
#'     event-sensitivity code generator and are emitted verbatim into the
#'     corresponding generated functions.  The default of fourteen empty
#'     strings produces trivial (no-op) helpers, which is what
#'     non-sensitivity models and `eventSens = "fd"` models use.
#'
#' @param ... Other arguments sent to the [rxTrans()]
#'     function.
#'
#' @details
#' Background compiles are on by default (`options(rxode2.compile.async = FALSE)`
#' turns them off).  A caller can open a scope with the
#' internal `.rxCompileAsyncBegin()` and close it with `.rxCompileAsyncEnd()`;
#' inside it a model that needs a C compile is generated as usual but
#' `R CMD SHLIB` runs in the background and `rxCompile()` returns at once.  The
#' library is joined (waited for, loaded, and checked against the model variables
#' that were returned) at its first load or bind (a solve, [rxDynLoad()],
#' [rxAssignPtr()]), when the same model is compiled again, and at the end of
#' the scope.  At most `min(3, cores)` builds run at once, `cores` being what
#' the caller passes from its control (`getRxThreads()` when it passes none);
#' `options(rxode2.compile.jobs = n)` overrides that.  Later ones queue.  The
#' libraries are the same files a synchronous build writes.  A failed background build raises the
#' same error and messages as a synchronous one, when it is joined.
#'
#' @return An rxDll object that has the following components
#'
#' * `dll` DLL path
#' * `model` model specification
#' * `.c` A function to call C code in the correct context from the DLL
#'          using the [.C()] function.
#' * `.call` A function to call C code in the correct context from the DLL
#'          using the [.Call()] function.
#' * `args` A list of the arguments used to create the rxDll object.
#' @inheritParams rxode2
#' @seealso [rxode2()]
#' @author Matthew L.Fidler
#' @importFrom sys exec_internal
#' @export
#' @family Model definition
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' dll <- rxCompile(rxModelVars(mod()), dir = file.path(tempdir(), "rxCompile"))
#' dll
#' }
rxCompile <- function(model, dir, prefix, force = FALSE, modName = NULL, package = NULL, ...) {
  UseMethod("rxCompile")
}

.getIncludeDir <- function() {
  .cache <- R_user_dir("rxode2", "cache")
  .parseInclude <- system.file("include", package = "rxode2")
  if (dir.exists(.cache)) {
    .include <- .normalizePath(file.path(.cache, "include"))
    if (!dir.exists(.include)) {
      .malert("creating rxode2 include directory")
      dir.create(.include, recursive = TRUE, showWarnings = FALSE)
      .sysInclude <- system.file("include", package = "rxode2")
      .files <- list.files(.parseInclude)
      lapply(.files, function(file) {
        file.copy(file.path(.parseInclude, file), file.path(.include, file))
      })
      .files <- list.files(.sysInclude)
      lapply(.files, function(file) {
        file.copy(file.path(.sysInclude, file), file.path(.include, file))
      })
      .malert("getting R compile options")
      .cc <- rawToChar(sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "config", "CC"))$stdout)
      .cc <- gsub("\n", "", .cc)
      .cflags <- rawToChar(sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "config", "CFLAGS"))$stdout)
      .cflags <- gsub("\n", "", .cflags)
      .cflags <- paste0(.cflags, " -O", getOption("rxode2.compile.O", "3"))
      .shlibCflags <- rawToChar(
        sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "config", "SHLIB_CFLAGS"))$stdout
      )
      .shlibCflags <- gsub("\n", "", .shlibCflags)
      .cpicflags <- rawToChar(sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "config", "CPICFLAGS"))$stdout)
      .cpicflags <- gsub("\n", "", .cpicflags)

      .malert("precompiling headers")
      .args <- paste0(
        .cc,
        " -I",
        gsub("[\\]", "/", .normalizePath(R.home("include"))),
        " ",
        " -I\"",
        .normalizePath(.parseInclude),
        "\" ",
        .cflags,
        " ",
        .shlibCflags,
        " ",
        .cpicflags,
        " -I",
        gsub("[\\]", "/", .normalizePath(.include)),
        " ",
        paste(gsub("[\\]", "/", .normalizePath(.include)), "rxode2_model_shared.h", sep = "/"),
        ""
      )
      system(.args)
      .msuccess("done")
      return(.include)
    }
  }
  return(.normalizePath(system.file("include", package = "rxode2")))
}

.rxCompileEnv <- new.env(parent = emptyenv())
.rxCompileEnv$success <- TRUE
.rxCompileEnv$lst <- list()
.rxCompileEnv$cc <- NA_character_
#' Get the last compiled model information as alist
#'
#' @param what Which elements to message to the console; by default all of
#'   them.  Use `what="stderr"` for the compiler error alone, or
#'   `what=character(0)` to message nothing and only take the returned list.
#'
#' @return A list contains the following elements:
#'
#' * `msg` the message for a bad compilation, or NULL if successful.
#'
#' * `stdout` the standard output from the compilation
#'
#' * `stderr` the standard error from the compilation
#'
#' * `c` the code code that was used
#'
#' This list will be returned invisibly, but the function will
#' also message the contents to the console.
#'
#' @export
#' @author Matthew L. Fidler
#' @examples
#' \donttest{
#' rxode2({
#'   a <- b
#' })
#' rxLastCompile()
#' }
#' @family Model definition
rxLastCompile <- function(what = c("msg", "stderr", "stdout", "c")) {
  what <- intersect(what, names(.rxCompileEnv$lst))
  lapply(what, function(nm) {
    message(cli::rule(left = nm))
    message(.rxCompileEnv$lst[[nm]])
  })
  return(invisible(.rxCompileEnv$lst))
}
#' Compiler diagnostic lines from a compilation's standard error
#'
#' @param stderr Character vector (or single string) of the compiler's
#'   standard error.
#'
#' @param max Maximum number of diagnostic lines to return.
#'
#' @return Character vector of the compiler's error lines (warnings and
#'   progress chatter dropped), at most `max` long.  The number of
#'   diagnostic lines found before truncation is in the `"n"` attribute.
#'
#' @author Matthew L. Fidler
#' @keywords internal
#' @noRd
.rxCompileErrLines <- function(stderr, max = getOption("rxode2.compileErrLines", 10L)) {
  # this runs while reporting a build failure, so a bad option must not throw
  max <- suppressWarnings(try(as.integer(max), silent = TRUE))
  if (inherits(max, "try-error") || length(max) != 1L || is.na(max) || max < 1L) {
    max <- 10L
  }
  if (length(stderr) == 0L) {
    return(structure(character(0), n = 0L))
  }
  # a localized toolchain emits bytes that need not be valid in this locale,
  # and strsplit() and every regex below would choke on them
  .txt <- iconv(paste(stderr, collapse = "\n"), "", "UTF-8", sub = "?")
  if (length(.txt) != 1L || is.na(.txt)) {
    return(structure(character(0), n = 0L))
  }
  .lines <- unlist(strsplit(.txt, "\n", fixed = TRUE))
  .lines <- sub("\r$", "", .lines)
  .lines <- .lines[nzchar(trimws(.lines))]
  # "error:", "fatal error:" and the MSVC-style "error C2065:"
  .reErr <- paste0(
    "(^|[^[:alnum:]_])(fatal error|error)[[:space:]]*:",
    "|(^|[^[:alnum:]_])error[[:space:]]+[A-Z]+[0-9]+[[:space:]]*:"
  )
  # a compiler, linker or loader diagnostic, not a warning or a progress line
  .re <- paste0(
    .reErr,
    "|undefined reference to",
    "|undefined symbol",
    "|unable to load shared object",
    "|cannot open output file",
    "|cannot find -l",
    "|cannot execute",
    # the tool may be named by its full path
    "|(^|[[:space:]])([^[:space:]]*[/\\\\])?(ld|collect2|cc1|cc1plus)(\\.exe)?:",
    "|ld returned [0-9]+ exit status"
  )
  .err <- unique(.lines[grepl(.re, .lines, perl = TRUE, ignore.case = TRUE)])
  # R CMD SHLIB's own wrapper line says nothing the diagnostics do not
  .err <- .err[!grepl("^ERROR: compilation failed", .err)]
  # a line the tool names may have dragged in that is only a warning
  .err <- .err[
    !grepl("(^|[^[:alnum:]_])warning[[:space:]]*:", .err, perl = TRUE, ignore.case = TRUE) |
      grepl(.reErr, .err, perl = TRUE, ignore.case = TRUE)
  ]
  .n <- length(.err)
  if (.n > max) {
    .err <- .err[seq_len(max)]
  }
  structure(.err, n = .n)
}
#' Does a failed compilation look like a broken toolchain?
#'
#' @param stderr Character vector (or single string) of the compiler's
#'   standard error.
#'
#' @param errLines Compiler diagnostics from \code{.rxCompileErrLines()}.
#'
#' @return `TRUE` when the failure points at the user's compiler setup
#'   (nothing was compiled, a tool was missing, a library was not found)
#'   rather than at the C code rxode2 generated.  A diagnostic naming a
#'   source file and line is about the code being compiled -- that is,
#'   rxode2's generated C -- while a compiler driver, linker or loader that
#'   fails without ever reaching the source is about the setup.
#'
#' @author Matthew L. Fidler
#' @keywords internal
#' @noRd
.rxCompileToolchainProblem <- function(stderr, errLines = .rxCompileErrLines(stderr)) {
  if (length(errLines) == 0L) {
    return(TRUE)
  }
  # eg "rx_abc.c:214:23: error: 'ETA' undeclared", or the MSVC-style
  # "rx_abc.c(214): error C2065: 'ETA': undeclared identifier"
  .located <- paste0(
    "(^|[[:space:]])[^[:space:]]+",
    "(:[0-9]+(:[0-9]+)?:|\\([0-9]+(,[0-9]+)?\\)[[:space:]]*:)",
    "[[:space:]]*(fatal[[:space:]]+)?error([[:space:]]+[A-Z]+[0-9]+)?[[:space:]]*:"
  )
  if (any(grepl(.located, errLines, perl = TRUE, ignore.case = TRUE))) {
    return(FALSE)
  }
  # a symbol rxode2 asked for and did not supply is also rxode2's to fix
  !any(grepl("undefined reference to|undefined symbol", errLines, perl = TRUE, ignore.case = TRUE))
}
#' Message a failed model build
#'
#' Shows the compiler's own diagnostics (and nothing else) plus how to get
#' the full compiler output, and blames the toolchain only when the failure
#' actually looks like a toolchain problem.
#'
#' @param msg The message describing what step failed.
#'
#' @param stderr Standard error of the compilation, possibly `NULL`.
#'
#' @param kind One of `"compile"` (the model did not build), `"load"` (it
#'   built but would not load) or `"modelVars"` (it loaded without the model
#'   variables).
#'
#' @return Nothing, called for the messages
#'
#' @author Matthew L. Fidler
#' @keywords internal
#' @noRd
.rxBadBuildMsg <- function(msg, stderr, kind = "compile") {
  .err <- .rxCompileErrLines(stderr)
  .toolchain <- .rxCompileToolchainProblem(stderr, .err)
  message(paste0("Error building the model: ", msg))
  if (length(.err) > 0L) {
    message(paste(.err, collapse = "\n"))
    .n <- attr(.err, "n")
    if (.n > length(.err)) {
      message(sprintf("(%d more compiler error line(s) not shown)", .n - length(.err)))
    }
  }
  message("for the full compiler output and the generated C code use:")
  message("  rxode2::rxLastCompile(\"stderr\") # the whole compiler error")
  message("  rxode2::rxLastCompile(\"c\")      # the generated C code")
  message("  rxode2::rxLastCompile()         # everything, as a list too")
  if (kind == "load") {
    message("the model compiled but could not be loaded")
  }
  if (kind == "modelVars" || !.toolchain) {
    message("this points at the C code rxode2 generated, not at your setup;")
    message("please report it at https://github.com/nlmixr2/rxode2/issues")
    return(invisible())
  }
  if (.Platform$OS.type == "windows") {
    message("this could be because your Rtools is not set up correctly")
  } else {
    message("please make sure you have a working C compiler set up")
  }
  message("you may use nlmixr2::nlmixr2CheckInstall() to help diagnose installation issues")
  invisible()
}
#' Was the last compilation successful?
#'
#' @param set Logical flag. If missing, returns the current compilation
#'   status. If provided, sets the compilation status.
#'
#' @return this determines if the last compilation was successful.  This is useful for
#'   debugging and testing purposes.
#'
#' @export
#'
#' @author Matthew L. Fidler
#'
#' @keywords internal
#'
#' @examples
#'
#' .rxLastCompileSuccess()
#'
.rxLastCompileSuccess <- function(set) {
  if (missing(set)) {
    return(.rxCompileEnv$success)
  } else {
    .rxCompileEnv$success <- set
  }
  .rxCompileEnv$success
}
#' Get the number of loaded rxode2 DLLs
#'
#'
#' @return Number of loaded rxode2 DLLs
#' @export
#' @author Matthew L. Fidler
#' @examples
#' rxNumLoaded()
#' @family Utilities
rxNumLoaded <- function() {
  .dlls <- getLoadedDLLs()
  length(grep(rex::rex(start, "rx_", n_times(any, 32), or("_x64", "_i386", "_", "")), names(.dlls)))
}

.rxRConfigCflagsCache <- new.env(parent = emptyenv())
#' `R CMD config CFLAGS`, cached per session
#'
#' The subprocess costs ~0.05 s per compile.  Its output depends only on R and
#' the Makevars files it reads, so the cache key is those files' paths and
#' modification times; editing or repointing a Makevars re-reads it.
#'
#' @return R's `CFLAGS`, or `""` when it cannot be read (not cached)
#' @noRd
.rxRConfigCflags <- function() {
  .env <- Sys.getenv(c("R_MAKEVARS_USER", "R_MAKEVARS_SITE", "HOME"))
  .files <- c(
    .env[1:2],
    file.path(R.home("etc"), "Makevars.site"),
    path.expand(file.path(
      "~",
      ".R",
      c("Makevars", "Makevars.win", "Makevars.win64", "Makevars.ucrt", paste0("Makevars-", R.version$platform))
    ))
  )
  .files <- .files[.files != ""]
  .key <- paste(c(.env, .files, as.character(file.mtime(.files))), collapse = "\r")
  if (identical(.rxRConfigCflagsCache$key, .key)) {
    return(.rxRConfigCflagsCache$value)
  }
  .cflags <- tryCatch(
    gsub(
      "\n",
      "",
      rawToChar(
        sys::exec_internal(
          file.path(R.home("bin"), "R"),
          c("CMD", "config", "CFLAGS")
        )$stdout
      )
    ),
    error = function(e) ""
  )
  if (.cflags != "") {
    .rxRConfigCflagsCache$key <- .key
    .rxRConfigCflagsCache$value <- .cflags
  }
  .cflags
}

#' Is `make` in this session sure to run as under `R CMD SHLIB`?
#'
#' `bin/R` exports `R_INCLUDE_DIR` and `R_SHARE_DIR`, which `Makeconf` needs and
#' an embedded R may lack (without `R_HOME` there is no `R.home()` at all), and
#' `SHLIB` adds arguments for a non-empty `SHLIB_LIBADD` or a cross build.
#' @param conf path of R's `Makeconf`
#' @return logical
#' @noRd
.rxShlibSameAsR <- function(conf) {
  all(nzchar(Sys.getenv(c("R_INCLUDE_DIR", "R_SHARE_DIR")))) &&
    !nzchar(Sys.getenv("R_CROSS_BUILD")) &&
    !any(grepl("^SHLIB_LIBADD *= *[^ ]", readLines(conf, warn = FALSE)))
}

#' Run the makefiles of `R CMD SHLIB` without starting R
#'
#' `R CMD SHLIB` starts an R process only to work out which makefiles to give
#' `make`; that start-up is about 0.2 s of every model's 0.6-0.8 s build.  On
#' Unix this returns the `make` command it would have run (same makefiles, same
#' order: `Makevars`, `Makeconf`, `shlib.mk`, the user's Makevars), so the
#' compiler flags and the library are the same.  `NULL` (use `R CMD SHLIB`)
#' on Windows, with a `Makevars.site`, a multi-arch `R_ARCH`, a platform
#' specific user Makevars, a relative `MAKE` or `R_MAKEVARS_USER` (resolved in
#' the build directory, not here), when \code{.rxShlibSameAsR()} is `FALSE`, or with
#' `options(rxode2.compile.direct = FALSE)`.  An empty `R_MAKEVARS_USER` means no
#' user Makevars, as in `R CMD SHLIB`.
#'
#' @param dll library file to link
#' @param cFile C file in the working directory
#' @return list(cmd, args), or `NULL`
#' @noRd
.rxShlibDirect <- function(dll, cFile) {
  if (.Platform$OS.type != "unix" || !isTRUE(getOption("rxode2.compile.direct", TRUE))) {
    return(NULL)
  }
  .makeEnv <- Sys.getenv("MAKE", "make")
  .make <- Sys.which(.makeEnv)[[1]]
  .conf <- file.path(R.home("etc"), "Makeconf")
  .mk <- file.path(R.home("share"), "make", "shlib.mk")
  if (
    !nzchar(.make) ||
      !file.exists(.conf) ||
      !file.exists(.mk) ||
      nzchar(Sys.getenv("R_ARCH")) ||
      nzchar(Sys.getenv("R_MAKEVARS_SITE")) ||
      file.exists(file.path(R.home("etc"), "Makevars.site")) ||
      grepl("^[^/~].*/", .makeEnv) ||
      !.rxShlibSameAsR(.conf)
  ) {
    return(NULL)
  }
  .user <- Sys.getenv("R_MAKEVARS_USER", NA_character_)
  if (is.na(.user)) {
    if (file.exists(path.expand(paste0("~/.R/Makevars-", Sys.getenv("R_PLATFORM"))))) {
      return(NULL)
    }
    .user <- path.expand("~/.R/Makevars")
  } else if (grepl("^[^/~]", .user)) {
    return(NULL)
  }
  .files <- c("Makevars", .conf, .mk, if (file.exists(.user)) .user)
  list(
    cmd = .make,
    args = c(
      as.vector(rbind("-f", .files)),
      paste0("SHLIB=", dll),
      paste0("OBJECTS=", sub("\\.c$", ".o", cFile))
    )
  )
}

#' Make `rxode2.compile.O` actually take effect for `R CMD SHLIB`
#'
#' `R CMD SHLIB` builds `ALL_CFLAGS = $(PKG_CFLAGS) $(CPICFLAGS) $(SHLIB_CFLAGS)
#' $(CFLAGS)`, so the `-O` this package writes into the generated Makevars'
#' `PKG_CFLAGS` is followed by R's own `CFLAGS` -- and the compiler takes the
#' last `-O` it is given.  A `CFLAGS` assignment in the package Makevars does not
#' help either: the user Makevars is read after it.  The user Makevars is the one
#' place whose `CFLAGS` wins, so this writes a temporary one and points
#' `R_MAKEVARS_USER` at it for the duration of the build.
#'
#' The real user Makevars is inlined AFTER our line, so anyone who sets `CFLAGS`
#' there keeps control; only R's default `-O` is displaced.  (Inlining it is what
#' preserves their settings at all, since pointing `R_MAKEVARS_USER` elsewhere
#' stops R from reading their file.  `R CMD config CFLAGS` already reflects it,
#' so their flags survive in both lines and the later one -- theirs -- wins.)  Everything else in
#' R's `CFLAGS` (hardening, `-g`, prefix maps) is carried over untouched -- only
#' the `-O` is swapped.
#'
#' @return path to the temporary Makevars, or `NULL` when nothing needs changing
#' @noRd
.rxCompileOMakevars <- function() {
  .o <- getOption("rxode2.compile.O", "3")
  if (length(.o) != 1L) {
    return(NULL)
  }
  .o <- as.character(.o)
  if (is.na(.o) || .o == "") {
    return(NULL)
  }
  .cflags <- .rxRConfigCflags()
  if (.cflags == "") {
    return(NULL)
  }
  # already what was asked for, so leave the environment alone
  if (grepl(paste0("(^| )-O", .o, "( |$)"), .cflags)) {
    return(NULL)
  }
  .new <- paste0(gsub("(^| )-O[0-9a-zA-Z]+", " ", .cflags), " -O", .o)
  .user <- Sys.getenv("R_MAKEVARS_USER")
  if (.user == "") {
    .user <- path.expand(file.path(
      "~",
      ".R",
      if (.Platform$OS.type == "windows") "Makevars.win" else "Makevars"
    ))
  }
  .lines <- paste0("CFLAGS = ", .new)
  if (file.exists(.user)) {
    # inlined rather than `include`d: make's include does not handle a path
    # with spaces, which a Windows home directory routinely has
    .lines <- c(.lines, readLines(.user, warn = FALSE))
  }
  .f <- tempfile("rxode2-Makevars-")
  # binary connection with an explicit "\n": make treats a CRLF line ending as
  # part of the value, so a text connection on Windows would hand the compiler
  # a stray carriage return
  .con <- file(.f, "wb")
  on.exit(close(.con), add = TRUE)
  writeLines(.lines, .con, sep = "\n")
  .f
}
.rxState$pkg <- NULL
#' @rdname rxCompile
#' @export
rxCompile.rxModelVars <- function(
  model, # Model
  dir = NULL, # Directory
  prefix = NULL, # Prefix
  force = FALSE, # Force compile
  modName = NULL, # Model Name
  package = NULL,
  eventSensCode = rep("", 14L), # dLag/dF/dRate/dDur/d2F/d2Lag/d2Rate/d2Dur/d3F/dFQ/dLagJac/dLagQ/dDurQ/dMt body lines
  ...
) {
  .rxState$pkg <- package
  ## rxCompile returns the DLL name that was created.
  model <- rxGetModel(model)

  if (is.null(prefix)) {
    prefix <- .rxPre(model, modName, eventSensCode)
  }
  if (is.null(dir)) {
    if (getOption("rxode2.tempfiles", TRUE)) {
      .dir <- file.path(rxTempDir(), paste0(prefix, ".rxd"))
    } else {
      .dir <- getwd()
    }
  } else {
    .dir <- dir
    if (file.exists(.dir)) {
      if (!file.exists(file.path(.dir, paste0(rxode2.md5, ".md5")))) {
        .malert("remove old rxode2 dir {.file {.dir}}")
        unlink(.dir, recursive = TRUE, force = TRUE)
        .msuccess("done")
      }
    }
  }
  .dir <- suppressMessages(.normalizePath(.dir, mustWork = FALSE))
  if (!file.exists(.dir)) {
    dir.create(.dir, recursive = TRUE, showWarnings = FALSE)
    writeLines("rxode2", file.path(.dir, paste0(rxode2.md5, ".md5")))
  }

  .cFile <- file.path(.dir, sprintf("%s.c", substr(prefix, 0, nchar(prefix) - 1)))
  .cDllFile <- file.path(.dir, sprintf("%s%s", substr(prefix, 0, nchar(prefix) - 1), .Platform$dynlib.ext))
  .allModVars <- NULL
  .needCompile <- TRUE
  # a background build of this very library (.rxCompileAsyncBegin()) is joined first
  .async <- FALSE
  if (!is.null(.rxCompileAsyncEnv$pend[[.cDllFile]])) {
    .rxCompileJoin(.cDllFile)
  }
  .rxCompileAsyncPump()
  # .out is filled in by the compilation below; the load/model-variable
  # failures are reachable without compiling, so .badBuild is defined here
  # (and tolerates a NULL .out) rather than inside the compilation branch.
  .out <- NULL
  # whatever is saved belongs to an earlier model; a cached load that never
  # compiles would otherwise leave rxLastCompile() reporting that one, and
  # .rxLastCompileSuccess() still reporting its failure
  .rxCompileEnv$lst <- list()
  .rxCompileEnv$success <- TRUE
  .badBuild <- function(msg, cSrc = TRUE, kind = "compile", detail = NULL) {
    if (!is.null(.out)) {
      .rxCompileEnv$lst[["stdout"]] <- rawToChar(.out$stdout)
    }
    .rxCompileEnv$lst[["msg"]] <- gettext(msg)
    if (cSrc && file.exists(.cFile)) {
      .rxCompileEnv$lst[["c"]] <- paste(readLines(.cFile), collapse = "\n")
    }
    if (length(detail) > 0L) {
      # eg what the loader said, which is the only account of that failure
      .rxCompileEnv$lst[["stderr"]] <-
        paste(c(.rxCompileEnv$lst[["stderr"]], detail), collapse = "\n")
    }
    .rxCompileEnv$success <- FALSE
    .rxBadBuildMsg(msg, .rxCompileEnv$lst[["stderr"]], kind)
    stop(msg, call. = FALSE)
  }
  if (file.exists(.cDllFile)) {
    .modVars <- sprintf("%smodel_vars", prefix)
    if (
      !missing(prefix) &&
        !missing(dir) &&
        regexpr(
          rex::rex(start, "rx_", n_times(any, 32), or("_x64", "_i386", "_", "")),
          prefix
        ) ==
          -1 &&
        is.loaded(.modVars)
    ) {
      .rxBandDropDll(.cDllFile)
      try(dyn.unload(.cDllFile), silent = TRUE)
      unlink(.cFile)
      .tmp <- try(unlink(.cDllFile), silent = TRUE)
      if (inherits(.tmp, "try-error")) {
        if (file.exists(.cDllFile)) {
          stop("cannot seem to remove '", .cDllFile, "'", call. = FALSE)
        }
      }
    } else {
      if (!is.loaded(.modVars)) {
        try(dynLoad(.cDllFile), silent = TRUE)
      }
      if (is.loaded(.modVars)) {
        .allModVars <- eval(parse(text = sprintf(".Call(\"%s\")", .modVars)), envir = .GlobalEnv)
        .modVars <- .allModVars$md5
        if (!any(names(.modVars) == "file_md5")) {
          .needCompile <- FALSE
        } else {
          .needCompile <- FALSE
        }
      } else {
        # an unloadable file (still being linked by another process, or left
        # empty) goes to the lock: wait for its builder or rebuild it (#1558)
        .needCompile <- TRUE
      }
    }
  }
  if (force || .needCompile) {
    .lock <- paste0(.cFile, ".lock")
    ## Acquire the lock ATOMICALLY.  This was file.exists() followed by sink():
    ## a check-then-create pair, so two processes could both see no lock and
    ## both build the SAME artifact into the same directory.  That is not
    ## hypothetical -- rxTempDir() exports itself with Sys.setenv(), so every
    ## subprocess (testthat's parallel workers, for one) inherits ONE shared
    ## build directory, and the concurrent builds surface as "error building
    ## model", "cannot open the connection" or "cannot change working
    ## directory" depending on which write lost.  dir.create() is the portable
    ## atomic test-and-set: it creates the directory or returns FALSE, never
    ## both.
    if (file.exists(.lock) && !dir.exists(.lock)) {
      unlink(.lock) # stale file lock from an older rxode2
    }
    .haveLock <- dir.create(.lock, showWarnings = FALSE)
    if (!.haveLock) {
      message("rxode2 already building model, waiting for lock file removal")
      message(sprintf("lock file: \"%s\"", .lock))
      ## Bounded: a builder killed mid-compile leaves the lock behind, and an
      ## unbounded wait would then wedge every later build of this model.
      .lockWait <- getOption("rxode2.buildLockTimeout", 300)
      .waited <- 0
      while (dir.exists(.lock) && .waited < .lockWait) {
        Sys.sleep(0.5)
        .waited <- .waited + 0.5
        message(".", appendLF = FALSE)
      }
      message("")
      if (dir.exists(.lock)) {
        unlink(.lock, recursive = TRUE) # abandoned; take it over
        .haveLock <- dir.create(.lock, showWarnings = FALSE)
      }
    }
    if (!.haveLock) {
      if (!(file.exists(.cDllFile))) {
        stop("error building model on another thread", call. = FALSE)
      }
    } else {
      on.exit(
        {
          # a background build keeps the lock until it is joined
          if (!.async) unlink(.lock, recursive = TRUE)
        },
        add = TRUE
      )
      .Makevars <- .normalizePath(file.path(.dir, "Makevars"))
      if (file.exists(.Makevars)) {
        .firstMake <- readLines(.Makevars, 1)
        if (length(.firstMake) == 0) {
          unlink(.Makevars)
        } else if ("#rxode2 Makevars" == .firstMake) {
          unlink(.Makevars)
        } else {
          file.rename(.Makevars, paste0(.Makevars, ".bakrx"))
        }
      }
      .trans <- model
      if (file.exists(.cDllFile)) {
        if (inherits(.modVars, "list")) {
          if (.modVars["parsed_md5"] == .trans["parsed_md5"]) {
            message("do not need to recompile, minimal change to model detected")
            .needCompile <- FALSE
          }
        }
      }
      if (force || .needCompile) {
        ## Setup Makevars
        ## Now create C file
        .mv <- model
        .j <- 0
        .i <- 0
        .trans <- c(.mv$trans, .mv$md5)
        ## Load model into memory if needed.
        ##
        ## `_rxode2_codegen` below emits C from the parser's GLOBAL
        ## `.rxState$modelVarsLast`, not from `model` -- so the parsed state has to be
        ## THIS model.  Testing `codeLoaded() == 0L` alone is not enough: it only
        ## asks whether *some* model is loaded.  Whenever the loaded model is a
        ## DIFFERENT one, the C written out is that other model's while the
        ## artifact keeps this model's md5-derived name, and the returned
        ## `modVars` (read back from the DLL) describe the wrong model entirely.
        ##
        ## `rxode2()` never hits this, because it parses and then immediately
        ## compiles.  A RE-compile does: an existing model object whose .so is
        ## gone (a saved fit restored in a new session -- its DLL lived in the
        ## original session's tempdir) reaches here via rxDynLoad() ->
        ## `$compile()` long after some other model was parsed.  Measured on a
        ## restored SAEM fit: the mu-referenced prediction model `param(tcl,tv)`
        ## came back as the fit's base model `param(tcl,eta.cl,tv,eta.v)`, so
        ## every later solve failed with "parameter(s) are required for solving:
        ## eta.v, eta.cl".
        ##
        ## Re-parse unless the loaded model is provably this one.  Only the model
        ## SYNTAX (`normModel`) is parsed: the sibling `indLin` slot holds
        ## generated matrix-exponential C, and it is restored from `.rxState$indLinInfo`
        ## / `.rxState$meCode` a few lines below anyway.
        ## parse and generate at the level and rxImpureFun() registration the stored
        ## md5 was made with, not the current options
        .fullOptOf <- .rxFullOptOf(as.character(.trans["parsed_md5"]))
        .rxFullOptState$level <- .fullOptOf$level
        .rxFullOptState$impure <- .fullOptOf$impure
        on.exit(
          {
            .rxFullOptState$level <- NULL
            .rxFullOptState$impure <- NULL
          },
          add = TRUE
        )
        .lastMd5 <- .rxState$modelVarsLast$md5["parsed_md5"]
        if (
          .Call(`_rxode2_codeLoaded`) == 0L ||
            length(.lastMd5) != 1L ||
            anyNA(.lastMd5) ||
            !identical(as.character(.lastMd5), as.character(.mv$md5["parsed_md5"]))
        ) {
          .rxModelVarsCharacter(setNames(rxNorm(.mv), NULL))
        }
        .prefix2 <- .rxState$modelVarsCCache[[3]]
        ## Register the model for unload bookkeeping
        .rxTimeId(.trans["parsed_md5"])
        .newMod <- FALSE
        if (!is.null(modName)) {
          .newMod <- regexpr("_new", modName) != -1
        }
        ## a local copy: the global parser state is left as parsed
        .rxModelVarsLast <- .rxState$modelVarsLast
        ## a re-parse above hashes with the current options (e.g. rxode2.fullOpt):
        ## keep the md5 this model was compiled under
        .rxModelVarsLast$md5 <- .mv$md5
        .rxModelVarsLast[[17]] <- .rxState$indLinInfo
        .model <- .rxModelVarsLast$model
        .model["indLin"] <- .rxState$meCode
        .rxModelVarsLast$model <- .model
        .rxModelVarsLast <- .rxEventSensDelayMark(.rxModelVarsLast, eventSensCode)
        if (!is.null(package) && !.newMod) {
          .libname <- c(package, gsub(.Platform$dynlib.ext, "", basename(.cDllFile)))
          .Call(
            `_rxode2_codegen`,
            .cFile,
            prefix,
            .libname,
            .trans["parsed_md5"],
            .rxModelVarsLast,
            .rxSupportedFuns(),
            eventSensCode[1],
            eventSensCode[2],
            eventSensCode[3],
            eventSensCode[4],
            eventSensCode[5],
            eventSensCode[6],
            eventSensCode[7],
            eventSensCode[8],
            eventSensCode[9],
            eventSensCode[10],
            eventSensCode[11],
            eventSensCode[12],
            eventSensCode[13],
            eventSensCode[14]
          )
        } else {
          .libname <- gsub(.Platform$dynlib.ext, "", basename(.cDllFile))
          .libname <- c(.libname, .libname)
          .Call(
            `_rxode2_codegen`,
            .cFile,
            prefix,
            .libname,
            .trans["parsed_md5"],
            .rxModelVarsLast,
            .rxSupportedFuns(),
            eventSensCode[1],
            eventSensCode[2],
            eventSensCode[3],
            eventSensCode[4],
            eventSensCode[5],
            eventSensCode[6],
            eventSensCode[7],
            eventSensCode[8],
            eventSensCode[9],
            eventSensCode[10],
            eventSensCode[11],
            eventSensCode[12],
            eventSensCode[13],
            eventSensCode[14]
          )
        }
        .defs <- ""

        if (is.na(.rxCompileEnv$cc)) {
          .compilerPath <- tools::Rcmd("config CC", stdout = TRUE)
          .versionInfo <- try(system(paste(.compilerPath, "--version"), intern = TRUE))
          if (inherits(.versionInfo, "try-error")) {
            .rxCompileEnv$cc <- "unknown"
          } else if (any(grepl("clang", .versionInfo, ignore.case = TRUE))) {
            .rxCompileEnv$cc <- "clang"
          } else if (any(grepl("gcc", .versionInfo, ignore.case = TRUE))) {
            .rxCompileEnv$cc <- "gcc"
          } else {
            .rxCompileEnv$cc <- "unknown"
          }
        }
        if (.rxCompileEnv$cc == "clang") {
          .extra <- "-fno-math-errno -mtune=native -fno-sanitize=address "
        } else if (.rxCompileEnv$cc == "gcc") {
          .extra <- "-fno-math-errno -mtune=native "
        } else {
          .extra <- " "
        }
        .ret <- sprintf(
          "#rxode2 Makevars\nPKG_CFLAGS=-O%s %s %s -I\"%s\" -I\"%s\"\nPKG_LIBS=$(BLAS_LIBS) $(LAPACK_LIBS) $(FLIBS)\n",
          getOption("rxode2.compile.O", "3"),
          .extra,
          .defs,
          .getIncludeDir(),
          system.file("include", package = "rxode2")
        )
        ## .ret <- paste(.ret, "-g")
        sink(.Makevars)
        cat(.ret)
        sink()
        sink(.normalizePath(file.path(.dir, "extraC.h")))
        .extraCtxt <- rxode2::.extraCnow()
        if (any(nzchar(trimws(.extraCtxt)))) {
          # user C code may draw random numbers, so keep _setThreadInd() per call
          cat("#define _rxNeedThreadInd 1\n")
        }
        cat(.extraCtxt)
        sink()
        .rxBandDropDll(.cDllFile)
        try(dyn.unload(.cDllFile), silent = TRUE)
        try(unlink(.cDllFile))
        .cmd <- file.path(R.home("bin"), "R")
        # link to a private name and rename it into place, so a process sharing
        # rxTempDir() never loads a partly written library (#1558)
        .tmpDll <- paste0(
          tools::file_path_sans_ext(basename(.cDllFile)),
          "_",
          Sys.getpid(),
          .Platform$dynlib.ext
        )
        .args <- c("CMD", "SHLIB", "-o", .tmpDll, basename(.cFile))
        .rxBinpref <- Sys.getenv("rxBINPREF")
        if (.rxBinpref != "") {
          .oldBinpref <- Sys.getenv("BINPREF")
          Sys.setenv("BINPREF" = .rxBinpref)
          on.exit(Sys.setenv("BINPREF" = .oldBinpref), add = TRUE)
        }
        rxode2::rxReq("sys")
        # `rxode2.compile.O` lands in PKG_CFLAGS, which R's own CFLAGS then
        # overrides; this is what makes the requested -O the effective one
        .mkO <- .rxCompileOMakevars()
        if (!is.null(.mkO)) {
          .oldMkO <- Sys.getenv("R_MAKEVARS_USER", unset = NA_character_)
          Sys.setenv("R_MAKEVARS_USER" = .mkO)
          on.exit(
            {
              if (is.na(.oldMkO)) {
                Sys.unsetenv("R_MAKEVARS_USER")
              } else {
                Sys.setenv("R_MAKEVARS_USER" = .oldMkO)
              }
              if (!.async) unlink(.mkO)
            },
            add = TRUE
          )
        }
        # after R_MAKEVARS_USER points at the -O Makevars above: the direct
        # make reads the user Makevars the way R CMD SHLIB would at this point
        .direct <- .rxShlibDirect(.tmpDll, basename(.cFile))
        # what to run instead should the direct make fail
        .fallback <- NULL
        if (!is.null(.direct)) {
          .fallback <- list(cmd = .cmd, args = .args)
          .cmd <- .direct$cmd
          .args <- .direct$args
        }
        # swap in the load-time (clean) compiler environment for the build:
        # another package may have leaked PKG_CPPFLAGS/PKG_LIBS/USE_CXX17
        # into the session (rstan::stan_model does, with a forced C++
        # -include), which otherwise makes this C compile die with
        # "compilation terminated"
        if (is.null(package) && is.null(dir) && getOption("rxode2.tempfiles", TRUE) && .rxCompileAsyncOn()) {
          # inside .rxCompileAsyncBegin(): build in the background (queued while the
          # build slots are busy); the library is loaded when it is joined (its first
          # load, or .rxCompileAsyncEnd()).  Only in the model's own directory: a
          # shared one has one Makevars/extraC.h that the next model rewrites.
          # The model variables the library returns: a copy still registered for
          # this prefix, as a synchronous build returns, else the list codegen
          # serialized (rxQs) into its model_vars(), which hands back its rxQr()
          .allModVars <- get0(sprintf("%smodel_vars", prefix), envir = rxModels_(), inherits = FALSE)
          if (is.null(.allModVars) || !isTRUE(tryCatch(rxIsCurrent(.allModVars), error = function(e) FALSE))) {
            .allModVars <- rxQr(rxQs(.rxModelVarsLast))
          }
          .rxCompileAsyncAdd(list(
            dll = .cDllFile,
            tmp = file.path(.dir, .tmpDll),
            c = .cFile,
            lock = .lock,
            mk = .mkO,
            prefix = prefix,
            mv = .allModVars,
            run = list(
              cmd = .cmd,
              args = .args,
              fallback = .fallback,
              dir = .dir,
              env = Sys.getenv(c("R_MAKEVARS_USER", "BINPREF"), unset = NA_character_)
            )
          ))
          # registered: the lock and Makevars now belong to the pending build
          .async <- TRUE
          .rxCompileEnv$lst <- list()
          .rxCompileEnv$success <- TRUE
        } else {
          .rxWithCleanCompileEnv(.rxWithWd(.dir, {
            .out <- sys::exec_internal(cmd = .cmd, args = .args, error = FALSE)
            if (!is.null(.fallback) && !(.out$status == 0 && file.exists(.tmpDll))) {
              unlink(c(.tmpDll, sub("\\.c$", ".o", basename(.cFile))))
              .out <- sys::exec_internal(cmd = .fallback$cmd, args = .fallback$args, error = FALSE)
              .fallback <- NULL
            }
          }))
          .rxCompileEnv$route <- if (is.null(.fallback)) "SHLIB" else "make"
          .stderr <- rawToChar(.out$stderr)
          .rxCompileEnv$lst <- list()
          if (!(all(.stderr == "") && length(.stderr) == 1)) {
            .rxCompileEnv$lst[["stderr"]] <- paste(.stderr, collapse = "\n")
          }
          .rxCompileEnv$success <- TRUE
          .tmpDll <- file.path(.dir, .tmpDll)
          if (.out$status == 0 && file.exists(.tmpDll)) {
            file.rename(.tmpDll, .cDllFile)
          }
          unlink(.tmpDll)
          if (!(.out$status == 0 && file.exists(.cDllFile))) {
            .badBuild("error building model")
          }
        }
      }
    }
    if (!.async) {
      .tmp <- try(dynLoad(.cDllFile), silent = FALSE)
      if (inherits(.tmp, "try-error")) {
        ## Try unloading rxode2 dlls now...
        rxUnloadAll()
        .tmp <- try(dynLoad(.cDllFile), silent = TRUE)
        if (inherits(.tmp, "try-error")) {
          .badBuild(
            "Error loading model (though dll exists)",
            cSrc = FALSE,
            kind = "load",
            detail = conditionMessage(attr(.tmp, "condition"))
          )
        } else {
          warning("unloaded all rxode2 dlls before loading the current DLL", call. = FALSE)
        }
      }
      .modVars <- sprintf("%smodel_vars", prefix)
      if (is.loaded(.modVars)) {
        .allModVars <- eval(parse(text = sprintf(".Call(\"%s\")", .modVars)), envir = .GlobalEnv)
      } else {
        .badBuild("Error, model doesn't have correct model variables.", kind = "modelVars")
      }
    }
  }
  ## removeSource() so this generated closure does not carry a srcref back to
  ## the (pkgload) srcfile of rxode2.R -- under load_all that srcfile holds a
  ## lazy `lines` promise capturing the whole session, which would balloon any
  ## saveRDS() of a model/fit (see the fit-fixture size regression).
  .call <- removeSource(function(...) {
    return(.Call(...))
  })
  .args <- list(
    model = model,
    dir = .dir,
    prefix = prefix,
    force = force,
    modName = modName,
    ...
  )
  if (is.null(.allModVars)) {
    stop("something went wrong in compilation")
  }
  # a cached DLL keeps the user-function record of the session that built it,
  # naming an environment that is gone; this session's parse has the live one
  .udfAddr <- as.character(names(.allModVars$udf)[is.na(.allModVars$udf)])
  .udfAddr <- .udfAddr[!startsWith(.udfAddr, "model:")]
  if (length(.udfAddr) > 0L && length(model$udf) > 0L && !is.environment(.udfEnv$envList[[.udfAddr[1]]])) {
    .allModVars$udf <- model$udf
  }
  assign(.cDllFile, 0L, envir = .rxModels) ## Loaded model.
  ret <- suppressWarnings({
    list(
      dll = .cDllFile,
      c = .cFile,
      model = .allModVars$model["normModel"],
      modVars = .allModVars,
      .call = .call,
      args = .args
    )
  })
  class(ret) <- "rxDll"
  return(ret)
}

#' @rdname rxCompile
#' @export
rxCompile.character <- rxCompile.rxModelVars

#' @rdname rxCompile
#' @export
rxCompile.rxDll <- function(model, ...) {
  .args <- as.list(match.call(expand.dots = TRUE))
  .rxDllArgs <- model$args
  if (any(names(.rxDllArgs) == "dir")) {
    .args$dir <- .rxDllArgs$dir
  }
  if (any(names(.rxDllArgs) == "prefix")) {
    .args$prefix <- .rxDllArgs$prefix
  }
  if (any(names(.rxDllArgs) == "force")) {
    .args$force <- .rxDllArgs$force
  }
  if (any(names(.rxDllArgs) == "modName")) {
    .args$modName <- .rxDllArgs$modName
  }
  .args$model <- .rxDllArgs$model
  return(do.call(getFromNamespace("rxCompile", "rxode2"), .args, envir = parent.frame(1)))
}

#' @rdname rxCompile
#' @export
rxCompile.rxode2 <- function(model, ...) {
  model$compile()
}

#' @rdname rxDynLoad
#' @export
rxLoad <- rxDynLoad

#' @rdname rxDynUnload
#' @export
rxUnload <- rxDynUnload

.rxState$conditionLst <- list()
#' The `.rxState$conditionLst` key for an already-normalized model
#'
#' Split out of `rxCondition()` so `rxNorm()` can look a condition up with the
#' normalized model it is about to return anyway.  Normalizing is a parse, and
#' `rxCondition()` normalizes purely to build this key, so calling it from
#' `rxNorm()` used to parse the same model twice per call.
#'
#' @param norm normalized model text, exactly as `rxNorm(obj, FALSE)` returns
#'   it (unnamed, length one) -- the key is a digest, so any difference in
#'   attributes is a different key
#' @return the md5 key into `.rxState$conditionLst`
#' @author Matthew L. Fidler
#' @noRd
.rxConditionKey <- function(norm) {
  digest::digest(norm, algo = "md5", serialize = TRUE)
}

#' Current Condition for rxode2 object
#'
#' @param obj rxode2 object
#' @param condition If specified and is one of the conditions in the
#'     rxode2 object (as determined by [rxExpandIfElse()]),
#'     assign the rxode2 current condition to this parameter.  If the
#'     condition is not one of the known condition, the condition is
#'     set to `NULL`, implying no conditioning currently used.
#' @return Current condition for rxode2 object
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
rxCondition <- function(obj, condition = NULL) {
  .key <- .rxConditionKey(rxode2::rxNorm(obj, FALSE))
  if (!missing(condition) && is.null(condition)) {
    condition <- FALSE
  }
  if (is.null(condition)) {
    return(.rxState$conditionLst[[.key]])
  } else if (any(condition == rxNorm(obj, TRUE))) {
    .lst <- .rxState$conditionLst
    .lst[[.key]] <- condition
    .rxState$conditionLst <- .lst
    return(.rxState$conditionLst[[.key]])
  } else {
    .lst <- .rxState$conditionLst
    .lst[[.key]] <- NULL
    .rxState$conditionLst <- .lst
    return(.rxState$conditionLst[[.key]])
  }
}

#' Get the normalized model
#'
#'
#' This get the syntax preferred model for processing
#'
#' @inheritParams rxModelVars
#' @param condition Character string of a logical condition to use
#'   for subsetting the normalized model.  When missing, and a
#'   condition is not set via `rxCondition`, return the whole
#'   code with all the conditional settings intact.  When a condition
#'   is set with `rxCondition`, use that condition.
#' @param removeInis A boolean indicating if parameter initialization
#'   will be removed from the model
#' @param removeJac A boolean indicating if the Jacobians will be
#'   removed.
#' @param removeSens A boolean indicating if the sensitivities will
#'   be removed.
#' @return Normalized Normal syntax (no comments)
#' @author Matthew L. Fidler
#' @export
#' @family Model definition
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' cat(rxNorm(mod()))
#' }
rxNorm <- function(obj, condition = NULL, removeInis, removeJac, removeSens) {
  if (!missing(removeInis) || !missing(removeJac) || !missing(removeSens)) {
    .ret <- strsplit(rxNorm(obj, condition), "\n")[[1]]
    if (missing(removeInis)) {
      removeInis <- FALSE
    }
    if (missing(removeJac)) {
      removeJac <- FALSE
    }
    if (missing(removeSens)) {
      removeSens <- FALSE
    }
    if (removeInis) {
      .ret <- .rxRmIni(.ret)
    }
    if (removeJac) {
      stop("'removeJac' is no longer supported")
      ## .ret <- .rxRmJac(.ret)
    }
    if (removeSens) {
      stop("'removeSens' is no longer supported")
      ## .ret <- .rxRmSens(.ret)
    }
    return(paste(.ret, collapse = "\n"))
  } else {
    .norm <- function() {
      .tmp <- rxode2::rxModelVars(obj)$model["normModel"]
      names(.tmp) <- NULL
      .tmp
    }
    if (is(condition, "logical")) {
      ## explicit FALSE asks for the unconditional model; no condition lookup
      if (!condition) {
        return(.norm())
      }
      return(names(rxode2::rxExpandIfElse(obj)))
    }
    if (is.null(condition)) {
      ## rxCondition()'s lookup key is a digest of the normalized model, and
      ## the normalized model is also what this returns when no condition is
      ## set.  Normalize ONCE and use the same text for both: calling
      ## rxCondition() here parsed the model a second time purely to build the
      ## key, and a parse is by far the most expensive thing rxNorm() does.
      .tmp <- .norm()
      condition <-
        .rxState$conditionLst[[.rxConditionKey(.tmp)]]
      if (is.null(condition)) {
        return(.tmp)
      }
    }
    if (is(condition, "character")) {
      .tmp <- rxode2::rxExpandIfElse(obj)[condition]
      names(.tmp) <- NULL
      return(.tmp)
    }
    return(rxNorm(obj, FALSE))
  }
}


.rxState$modelVarsCCache <- NULL
.rxState$modelVarsLast <- NULL
#' Model variables of a model given as text, and the parser state that goes with it
#'
#' Always translates for real, never through the memoised `rxTrans.character()`.
#' Translating is not only a computation: it leaves the parsed model in the C
#' parser's state, and callers of this function depend on that state -- code
#' generation reads it, and so do model loading, model piping and the model
#' description.  A cache hit would return the same model variables while
#' leaving the parser holding whatever model it last saw.
#'
#' Not memoising here is also what keeps the cache from growing: the prefix
#' below used to be `tempfile()`-derived, and since memoise keys on every
#' argument, each call missed the cache and added an entry to it that was kept
#' for the life of the session.
#'
#' @param obj model text (or a file name)
#' @return model variables
#' @noRd
.rxModelVarsCharacter <- function(obj) {
  .oldEventSensKey <- .rxState$eventSensCacheKey
  on.exit(.rxState$eventSensCacheKey <- .oldEventSensKey, add = TRUE)
  if (length(obj) == 1) {
    .exists <- .rxIsModelFile(obj)
    .parseModel <- obj
    ## The prefix has to be unique per model, and it used to be made unique per
    ## CALL with `tempfile("parseModel4")`.  Deriving it from the model keeps
    ## it unique per model -- all it has to be, since for a model given as text
    ## the translation replaces it with the parsed-md5 prefix anyway -- while
    ## making it stable across calls, so repeated translations of one model
    ## stop minting a new name (which R interns for the life of the session).
    ## It digests the text itself rather than calling rxMd5(): rxMd5() folds in
    ## `.udfMd5Info()`, which carries `Sys.time()` once a user defined function
    ## is in use, so the prefix would vary from call to call again -- exactly
    ## what this avoids -- in the sessions the leak matters most in.
    .prefix <- paste0(
      "parseModel4",
      digest::digest(.parseModel, serialize = TRUE, algo = "md5"),
      "_",
      .Platform$r_arch,
      "_"
    )
    .ret <- .rxTransCharacter(.parseModel, modelPrefix = .prefix, modVars = TRUE)
    .cFile <- list(.exists, ifelse(.exists, obj, ""), .prefix)
    .rxState$modelVarsCCache <- .cFile
    .rxState$modelVarsLast <- .ret
    return(.ret)
  } else {
    .rxModelVarsCharacter(paste(obj, collapse = "\n"))
  }
}

#' @rdname rxInits
#' @export
rxInit <- rxInits
#' Reload rxode2 DLL
#'
#' Can be useful for debugging
#'
#' @author Matthew L. Fidler
#' @keywords internal
#' @return boolean of if the object is reloaded
#' @export
rxReload <- function() {
  .tmp <- getLoadedDLLs()$rxode2
  class(.tmp) <- "list"
  dyn.unload(.tmp$path)
  .ret <- is.null(getLoadedDLLs()$rxode2)
  dynLoad(.tmp$path)
  .ret <- .ret && !is.null(getLoadedDLLs()$rxode2)
  return(.ret)
}

.rxModels <- new.env(parent = emptyenv())
#' Get the rxModels  information
#' @param env boolean that returns the environment where models are stored (TRUE), or the currently assigned rxode2
#' model variables (FALSE).
#' @keywords internal
#' @return internal rxModels information environment
#' @export
rxModels_ <- # nolint
  function(env = TRUE) {
    if (env) {
      return(getFromNamespace(".rxModels", "rxode2"))
    } else {
      return(.Call(rxode2_get_mv, PACKAGE = "rxode2"))
    }
  }

#' All model variables for a rxode2 object
#'
#' Return all the known model variables for a specified rxode2 object
#'
#' These items are only calculated after compilation; they are
#' built-into the rxode2 compiled DLL.
#'
#' To allow extension, an s3 hook is added in the function `rxModelVarsS3`.
#'
#' @param obj rxode2 family of objects
#'
#' @return A list of rxode2 model properties including:
#'
#' * `params`  a character vector of names of the model parameters
#' * `lhs` a character vector of the names of the model calculated parameters
#' * `state` a character vector of the compartments in rxode2 object
#' * `trans` a named vector of translated model properties
#'       including what type of jacobian is specified, the `C` function prefixes,
#'       as well as the `C` functions names to be called through the compiled model.
#' * `md5` a named vector that gives the digest of the model (`file_md5`) and the parsed model
#'      (`parsed_md5`)
#' * `model`  a named vector giving the input model (`model`),
#'    normalized model (no comments and standard syntax for parsing, `normModel`),
#'    and interim code that is used to generate the final C file `parseModel`
#'
#' @keywords internal
#' @family Query model information
#' @author Matthew L. Fidler
#' @export
rxModelVars <- function(obj) {
  if (is(substitute(obj), "{")) {
    .obj <- deparse(substitute(obj))
    if (.obj[1] == "{") {
      .obj <- .obj[-1]
      .obj <- .obj[-length(.obj)]
    }
    .obj <- paste(.obj, collapse = "\n")
    return(rxModelVars_(.obj))
  }
  if (
    (is.list(obj) &&
      inherits(obj, "rxUi")) ||
      inherits(obj, "raw")
  ) {
    obj <- rxUiDecompress(obj)
  }
  if (is(obj, "rxModelVars")) {
    return(obj)
  }
  .tmp <- try(obj, silent = TRUE)
  if (inherits(.tmp, "try-error")) {
    obj <- as.character(substitute(obj))
  }
  rxModelVars_(obj)
}

#' @rdname rxModelVars
#' @export
rxModelVarsS3 <- function(obj) {
  UseMethod("rxModelVarsS3")
}

#' @rdname rxModelVars
#' @export
rxModelVarsS3.rxUi <- function(obj) {
  .ret <- rxUiDecompress(obj)
  get("mv0", .ret)
}


#' @rdname rxModelVars
#' @export
rxModelVarsS3.default <- function(obj) {
  stop("need an rxode2-type object to extract model variables", call. = FALSE)
}

.rxGetParseModel <- function(type = c("normal", "dt"), collapse = TRUE) {
  .type.idx <- c("normal" = 0L, "dt" = 1L)
  if (is(type, "character")) {
    type <- .type.idx[match.arg(type)]
  }
  .ret <- .Call(`_rxode2_parseModel`, type)
  if (collapse) {
    .ret <- paste(.ret, collapse = "")
  }
  return(.ret)
}

.rxGetModelInfoFromDll <- function(dll) {
  .base <- basename(dll)
  if (nchar(.base) >= 36) {
    if (substr(.base, 36, 36) == "_") {
      .md5 <- substring(.base, 4, 35)
      return(c(.md5, paste0("rx_", .md5, "_", .Platform$r_arch, "_")))
    }
  }
  .extra <- nchar(.Platform$r_arch) + 1 + nchar(.Platform$dynlib.ext)
  .mod <- substring(.base, 0, nchar(.base) - .extra)
  return(c(.mod, paste0(.mod, "_", .Platform$r_arch, "_")))
}
