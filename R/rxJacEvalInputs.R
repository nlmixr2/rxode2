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
