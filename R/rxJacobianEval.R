.rxJacEvalCache <- new.env(parent = emptyenv())

#' Model variables and default parameters for a Jacobian evaluation
#'
#' @param model rxode2 model, model function or `rxUi`
#' @return list with the model variables `mv`, default parameters `params`
#'   (the numeric defaults in the model code, then the `ini()` estimates of an
#'   `rxUi` with zero etas) and the parameters the `rxUi` forces
#'   (`rxForcedPars()`) as `forced`
#' @noRd
.rxJacEvalModel <- function(model) {
  if (is.function(model)) {
    model <- rxode2(model)
  }
  .params <- NULL
  .forced <- NULL
  if (inherits(model, "rxUi")) {
    .iniDf <- model$iniDf
    .th <- .iniDf[!is.na(.iniDf$ntheta) & is.na(.iniDf$err), , drop = FALSE]
    .eta <- .iniDf[!is.na(.iniDf$neta1) & .iniDf$neta1 == .iniDf$neta2, , drop = FALSE]
    .params <- c(
      setNames(.th$est, .th$name),
      setNames(rep(0, nrow(.eta)), .eta$name)
    )
    .forced <- rxForcedPars(model)
  }
  .mv <- rxModelVars(model)
  .ini <- .mv$ini
  .ini <- .ini[names(.ini) %in% .mv$params & !is.na(.ini)]
  .ini[names(.params)] <- .params
  .params <- .ini[names(.ini) %in% .mv$params]
  list(mv = .mv, params = .params, forced = .forced)
}

#' Parameters for a Jacobian evaluation solve
#'
#' @param m list from `.rxJacEvalModel()`
#' @param params named parameter values (or a one-row matrix or data frame)
#'   given by the user
#' @param model compiled Jacobian model
#' @return named numeric parameter values, a one-row data frame when a
#'   parameter is not numeric (a character covariate), or `NULL` when there
#'   are none
#' @noRd
.rxJacEvalParams <- function(m, params, model) {
  if (is.matrix(params) || is.data.frame(params)) {
    if (NROW(params) != 1L) {
      stop("'params' must be a single parameter set", call. = FALSE)
    }
    params <- as.list(as.data.frame(params, stringsAsFactors = FALSE))
  } else if (length(params) > 0L) {
    checkmate::assertNumeric(params, names = "unique", .var.name = "params")
    params <- as.list(params)
  }
  if (length(params) > 0L) {
    checkmate::assertNames(names(params), type = "unique", .var.name = "names(params)")
  }
  .ret <- as.list(m$params)
  .ret[names(params)] <- params
  .ret[names(m$forced)] <- as.list(m$forced)
  .ret <- .ret[names(.ret) %in% rxModelVars(model)$params]
  if (length(.ret) == 0L) {
    return(NULL)
  }
  if (all(vapply(.ret, is.numeric, logical(1)))) {
    return(unlist(.ret))
  }
  as.data.frame(.ret, stringsAsFactors = FALSE)
}

#' Symbolic ODE-state Jacobian of a model
#'
#' @param mv model variables
#' @return list with `state` (ODE state names), `i`, `j` (row and column of
#'   each entry) and `expr` (the rxode2 expression of each entry), or a
#'   character string explaining why there is no Jacobian
#' @noRd
.rxJacEvalLines <- function(mv) {
  .key <- paste0("lines:", mv$md5["parsed_md5"])
  .ret <- get0(.key, envir = .rxJacEvalCache, inherits = FALSE)
  if (!is.null(.ret)) {
    return(.ret)
  }
  .state <- rxStateOde(mv)
  if (length(.state) == 0L) {
    .ret <- "the model has no ODE states"
  } else {
    .ret <- tryCatch(
      {
        .s <- .rxLoadPrune(mv, FALSE, pkTime = TRUE)
        .lines <- .rxJacobian(.s, FALSE)
        .re <- "^df[(]([^)]+)[)]/dy[(]([^)]+)[)]=(.*)$"
        list(
          state = .state,
          i = match(sub(.re, "\\1", .lines), .state),
          j = match(sub(.re, "\\2", .lines), .state),
          expr = sub(.re, "\\3", .lines)
        )
      },
      error = function(e) {
        paste0("the symbolic Jacobian could not be calculated (", conditionMessage(e), ")")
      }
    )
    if (is.list(.ret) && (anyNA(.ret$i) || anyNA(.ret$j))) {
      .ret <- "the symbolic Jacobian does not match the ODE states"
    }
  }
  assign(.key, .ret, envir = .rxJacEvalCache)
  .ret
}

#' Lhs names holding the Jacobian entries
#'
#' @param jac list from `.rxJacEvalLines()`
#' @return character vector of lhs names
#' @noRd
.rxJacEvalLhs <- function(jac) {
  paste0("rx__jac_", jac$i, "_", jac$j, "__")
}

#' Compiled model that outputs the Jacobian entries as lhs
#'
#' @param mv model variables
#' @param jac list from `.rxJacEvalLines()`
#' @param frozen when `TRUE` every ODE derivative is zero, so the states stay
#'   at their initial values and the Jacobian is evaluated at those values at
#'   any output time; when `FALSE` the Jacobian lines are added to the full
#'   model so it is evaluated along the solved trajectory
#' @return compiled rxode2 model, or a character string with the reason it
#'   could not be built
#' @noRd
.rxJacEvalCompiled <- function(mv, jac, frozen) {
  .key <- paste0(if (frozen) "frozen:" else "full:", mv$md5["parsed_md5"])
  .ret <- get0(.key, envir = .rxJacEvalCache, inherits = FALSE)
  if (!is.null(.ret)) {
    return(.ret)
  }
  if (frozen && any(grepl("\\b(delay|past)[(]", jac$expr))) {
    return("the Jacobian depends on delayed states; use rxStiffness() along a solved trajectory")
  }
  .jacLines <- paste0(.rxJacEvalLhs(jac), "=", jac$expr, ";")
  if (frozen) {
    .txt <- c(
      if (length(mv$params) > 0L) paste0("param(", paste(mv$params, collapse = ","), ");"),
      paste0("d/dt(", jac$state, ")=0;"),
      .jacLines
    )
  } else {
    .txt <- c(mv$model["normModel"], .jacLines)
  }
  .ret <- tryCatch(
    rxode2(paste(.txt, collapse = "\n")),
    error = function(e) {
      paste0("the Jacobian model could not be compiled (", conditionMessage(e), ")")
    }
  )
  if (!is.character(.ret)) {
    assign(.key, .ret, envir = .rxJacEvalCache)
  }
  .ret
}

#' ODE state values for a Jacobian evaluation
#'
#' @param jac list from `.rxJacEvalLines()`
#' @param inits named state values given by the user
#' @return named state values, zero for the states not given
#' @noRd
.rxJacEvalInits <- function(jac, inits) {
  .ret <- setNames(rep(0, length(jac$state)), jac$state)
  if (length(inits) > 0L) {
    checkmate::assertNumeric(inits, names = "unique", any.missing = FALSE)
    checkmate::assertSubset(names(inits), jac$state, .var.name = "names(inits)")
    .ret[names(inits)] <- inits
  }
  .ret
}

#' Fill a list of Jacobian matrices from solved output
#'
#' @param solved data frame with the Jacobian lhs columns
#' @param jac list from `.rxJacEvalLines()`
#' @return list of matrices, one per row of `solved`
#' @noRd
.rxJacEvalMatrices <- function(solved, jac) {
  .n <- length(jac$state)
  .lhs <- .rxJacEvalLhs(jac)
  .vals <- as.matrix(as.data.frame(solved)[, .lhs, drop = FALSE])
  lapply(seq_len(nrow(.vals)), function(k) {
    .m <- matrix(0, .n, .n, dimnames = list(jac$state, jac$state))
    .m[cbind(jac$i, jac$j)] <- .vals[k, ]
    .m
  })
}

#' Evaluate the ODE Jacobian of a model at given values
#'
#' Evaluates the symbolic Jacobian `df(state)/dy(state)` of the ODE
#' right-hand side at a parameter set, a state and a time. When no symbolic
#' Jacobian can be calculated (for example a model without ODEs), a message
#' gives the reason and `NULL` is returned.
#'
#' @param model rxode2 model, model function or `rxUi`
#' @param params named parameter (and covariate) values, or a one-row
#'   matrix or data frame; for a model function or `rxUi` the `ini()`
#'   estimates (with zero etas) are the defaults and the parameters it forces
#'   (`rxForcedPars()`) take precedence
#' @param inits named ODE state values; states not given are zero
#' @param time time at which the Jacobian is evaluated
#' @return square matrix with rows the derivatives `d/dt(state)` and columns
#'   the states they are differentiated by, or `NULL` when no Jacobian is
#'   available
#' @author Matthew L. Fidler
#' @family Solver options and performance
#' @export
#' @examples
#' \donttest{
#' one <- function() {
#'   ini({
#'     ka <- 1
#'     cl <- 2
#'     v <- 10
#'   })
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'   })
#' }
#' rxJacobianEval(one)
#' rxJacobianEval(one, params = c(ka = 4), inits = c(depot = 100))
#' }
rxJacobianEval <- function(model, params = NULL, inits = NULL, time = 0) {
  checkmate::assertNumber(time, finite = TRUE)
  .m <- .rxJacEvalModel(model)
  .jac <- .rxJacEvalLines(.m$mv)
  if (is.character(.jac)) {
    message("no Jacobian available: ", .jac)
    return(invisible(NULL))
  }
  .model <- .rxJacEvalCompiled(.m$mv, .jac, TRUE)
  if (is.character(.model)) {
    message("no Jacobian available: ", .model)
    return(invisible(NULL))
  }
  .params <- .rxJacEvalParams(.m, params, .model)
  .inits <- .rxJacEvalInits(.jac, inits)
  .s <- rxSolve(.model, params = .params, events = et(time), inits = .inits, returnType = "data.frame")
  .rxJacEvalMatrices(.s, .jac)[[1]]
}
