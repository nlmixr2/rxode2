#' Bounds that censored data put on simulated observations
#'
#' With `CENS = 1`, a finite `LIMIT` is the lowest value an observation of the
#' endpoint can have (M4); with `CENS = -1` it is the highest.  With `CENS = 0`
#' (or no `CENS`) observations beyond `LIMIT` are not in the data (M2), so
#' `LIMIT` is a lower bound when it is not above `DV`, or there is no `DV`, and an
#' upper bound otherwise.  An endpoint has no bound on a side where a censored
#' row has no `LIMIT` (M3), or where only some of its observations have an M2
#' `LIMIT`.  [rxSolve()] of a ui model or a fit applies these bounds unless
#' `simBounds = FALSE`: the residual error is drawn from its distribution
#' truncated at the bounds.
#'
#' @param ui rxode2 ui model
#' @param data event data, or data translated by [etTrans()]
#' @return named vector of the parameters of the simulation model that hold the
#'   bounds, `rx.simLower.<endpoint>` and `rx.simUpper.<endpoint>`; empty when
#'   the data do not bound any normal, t or Cauchy endpoint
#' @export
#' @author Matthew L. Fidler
#' @family Developer API
#' @keywords internal
rxSimBounds <- function(ui, data) {
  if (!("limit" %in% tolower(names(data)))) {
    return(numeric(0))
  }
  .ui <- rxUiDecompress(assertRxUi(ui))
  .predDf <- .ui$predDf
  if (is.null(.predDf)) {
    return(numeric(0))
  }
  if (!inherits(data, "rxEtTran")) {
    data <- .rxSimBoundData(.ui, data)
  }
  data <- as.data.frame(data)
  names(data) <- tolower(names(data))
  if (is.null(data$limit)) {
    return(numeric(0))
  }
  # the translation drops a CENS column that is all 0
  .cens <- if (is.null(data$cens)) rep(0L, nrow(data)) else data$cens
  .obs <- data.frame(cens = ifelse(is.na(.cens), 0L, .cens), limit = data$limit, dv = data$dv)
  .obs$cmt <- if (is.null(data$cmt)) NA_integer_ else as.integer(data$cmt)
  .obs <- .obs[data$evid == 0, , drop = FALSE]
  .ret <- lapply(which(as.character(.predDf$distribution) %in% .rxSimBoundDist), function(i) {
    .cur <- if (nrow(.predDf) > 1L) .obs[.obs$cmt %in% .predDf$cmt[i], , drop = FALSE] else .obs
    .val <- c(.rxSimBoundSide(.cur, 1, min), .rxSimBoundSide(.cur, -1, max))
    stats::setNames(.val, paste0(c("rx.simLower.", "rx.simUpper."), .predDf$var[i]))
  })
  .ret <- unlist(.ret)
  as.numeric(.ret[!is.na(.ret)]) |> stats::setNames(names(.ret)[!is.na(.ret)])
}

#' Bound of one endpoint on one side
#'
#' @param obs observations of the endpoint: `cens`, `limit` and `dv`
#' @param side `1` for the lower bound, `-1` for the upper
#' @param fun picks the bound from the limits
#' @return the bound, `NA` without one
#' @noRd
.rxSimBoundSide <- function(obs, side, fun) {
  .cens <- obs$cens == side
  .lower <- is.na(obs$dv) | obs$limit <= obs$dv
  .m2 <- obs$cens == 0 & is.finite(obs$limit) & .lower == (side == 1)
  if (!any(.cens | .m2) || !all(is.finite(obs$limit[.cens])) || !(any(.cens) || all(.m2))) {
    return(NA_real_)
  }
  fun(obs$limit[.cens | .m2])
}

#' Translate event data to the compartments of the model's endpoints
#'
#' @param ui rxode2 ui model
#' @param data event data with a `LIMIT` column
#' @return translated data, or an empty data frame when it cannot be translated
#'   (the solve then reports why)
#' @noRd
.rxSimBoundData <- function(ui, data) {
  data <- as.data.frame(data)
  .nm <- tolower(names(data))
  .limit <- data[[which(.nm == "limit")[1]]]
  .w <- which(.nm == "cens")
  .dv <- which(.nm == "dv")
  if (length(.w) == 1L) {
    # the translation ignores CENS without a DV; the side is all that is needed
    .cens <- data[[.w]]
    .dvVal <- if (length(.dv) == 1L) data[[.dv]] else rep(NA_real_, nrow(data))
    .fix <- which(is.na(.dvVal) & !is.na(.cens) & .cens != 0)
    .dvVal[.fix] <- ifelse(is.finite(.limit[.fix]), .limit[.fix] + .cens[.fix], 0)
    data[[if (length(.dv) == 1L) .dv else "DV"]] <- .dvVal
  }
  tryCatch(
    suppressWarnings(suppressMessages(etTrans(data, ui$simulationModel, addCmt = TRUE))),
    error = function(e) data.frame()
  )
}

#' Add the bounds of the event data to the parameters of a solve
#'
#' @param lst arguments of the solve
#' @param ui rxode2 ui model
#' @return `lst`, with the bounds in `params`
#' @noRd
.rxSimBoundsSolve <- function(lst, ui) {
  if (isFALSE(lst$simBounds) || is.null(lst$events)) {
    return(lst)
  }
  if (inherits(lst$events, "rxEtFile")) {
    if (any(tolower(names(.rxEtFileReadHead(lst$events))) == "limit")) {
      warning("'LIMIT' of an event file does not bound the simulation; supply the bounds with 'params'", call. = FALSE)
    }
    return(lst)
  }
  .data <- .rxSolveUiEventData(lst$events)
  if (!("limit" %in% tolower(names(.data)))) {
    return(lst)
  }
  # a simulation model of a ui keeps its ui only as code
  ui <- suppressWarnings(rxUiDecompress(assertRxUi(ui)))
  .bounds <- rxSimBounds(ui, .data)
  # a normal endpoint without a simulated residual is its prediction
  .predDf <- ui$predDf
  .norm <- .predDf$var[as.character(.predDf$distribution) %in% c("norm", "dnorm")]
  if (is.matrix(lst$sigma)) {
    .norm <- .norm[!(paste0("rxerr.", .norm) %in% colnames(lst$sigma))]
  } else if (!is.null(lst$sigma)) {
    .norm <- character(0)
  }
  .drop <- c(outer(c("rx.simLower.", "rx.simUpper."), .norm, paste0))
  .have <- c(.rxParamsNms(lst$params), names(.data), names(lst$iCov))
  .keep <- names(.bounds) %in% rxModelVars(lst$object)$optional & !(names(.bounds) %in% c(.drop, .have))
  .bounds <- .bounds[.keep]
  if (length(.bounds) == 0L) {
    return(lst)
  }
  .rxSimBoundSigmaWarn(lst, sub("^rx[.]sim(Lower|Upper)[.]", "", names(.bounds)))
  if (is.data.frame(lst$params)) {
    lst$params[names(.bounds)] <- as.list(.bounds)
  } else if (is.matrix(lst$params)) {
    lst$params <- cbind(
      lst$params,
      matrix(.bounds, nrow(lst$params), length(.bounds), byrow = TRUE, dimnames = list(NULL, names(.bounds)))
    )
  } else {
    lst$params <- c(lst$params, .bounds)
  }
  attr(lst, "simBounds") <- names(.bounds)
  lst
}

#' Keep the names of the bounds that came from the data with the solve
#'
#' @param ret solved object
#' @param nms names of the bounds
#' @return nothing, called for its side effect
#' @noRd
.rxSimBoundsMark <- function(ret, nms) {
  .env <- attr(class(ret), ".rxode2.env")
  if (length(nms) > 0L && is.environment(.env)) {
    assign(".simBounds", nms, envir = .env)
  }
  invisible()
}

#' Drop the bounds of the previous data from the parameters of a re-solve
#'
#' @param params parameters stored in the solve
#' @param object solved object
#' @return `params` without them
#' @noRd
.rxSimBoundsDrop <- function(params, object) {
  .nms <- attr(class(object), ".rxode2.env")$.simBounds
  params[!(names(params) %in% .nms)]
}

#' Warn when a truncated draw does not use the residual options of the solve
#'
#' @param lst arguments of the solve
#' @param var bounded endpoints
#' @return nothing, called for the warning
#' @noRd
.rxSimBoundSigmaWarn <- function(lst, var) {
  .sigma <- lst$sigma
  .err <- intersect(paste0("rxerr.", var), colnames(.sigma))
  if (!is.matrix(.sigma) || length(.err) == 0L) {
    return(invisible())
  }
  .unit <- outer(.err, colnames(.sigma), `==`) * 1
  .same <- isTRUE(all.equal(unname(.sigma[.err, , drop = FALSE]), .unit))
  .free <- is.null(lst$sigmaDf) && !any(is.finite(c(unlist(lst$sigmaLower), unlist(lst$sigmaUpper))))
  if (!.same || !.free) {
    warning(
      "residuals bounded by 'LIMIT' ignore 'sigmaDf', 'sigmaLower', 'sigmaUpper' and a 'sigma' other than ",
      "independent unit variances; use 'simBounds = FALSE' to simulate with them",
      call. = FALSE
    )
  }
  invisible()
}
