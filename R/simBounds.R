# Endpoint distributions whose residual draw can be truncated
.rxSimBoundDist <- c("norm", "dnorm", "t", "cauchy")

#' Model lines that simulate an endpoint inside its bounds
#'
#' The lines follow the endpoint's usual simulation lines and replace `sim` only
#' when the solve has `simBounds = TRUE` and `rx.simLower.<var>` or
#' `rx.simUpper.<var>` is supplied (see [rxSimBounds()]), so one model simulates
#' with and without bounds.
#'
#' @param lines simulation lines of the endpoint
#' @param var endpoint variable
#' @return `lines` with the bounded simulation appended
#' @noRd
.rxSimBoundLines <- function(lines, var) {
  .is <- function(line, name) {
    is.call(line) && identical(line[[1]], quote(`<-`)) && identical(line[[2]], as.name(name))
  }
  .which <- function(name) which(vapply(lines, .is, logical(1), name = name))
  .res <- paste0("rx.arRes.", var)
  .w <- .which(.res)
  .ar <- length(.w) == 1L
  .sim <- .which("sim")
  if (length(.sim) != 1L) {
    return(lines)
  }
  .lower <- as.name(paste0("rx.simLower.", var))
  .upper <- as.name(paste0("rx.simUpper.", var))
  # mean + sqrt(variance) * draw
  .sum <- if (.ar) lines[[.w]][[3]] else lines[[.sim]][[3]][[2]]
  .draw <- .sum[[3]][[3]]
  .nu <- 0
  if (is.call(.draw)) {
    if (length(.draw) > 1L && identical(.draw[[1]], quote(rcauchy))) {
      return(lines) # not a standard draw
    }
    .nu <- switch(as.character(.draw[[1]]), rt = .draw[[2]], rcauchy = 1)
  }
  .mean <- if (.ar) bquote(rx_pred_ + .(.sum[[2]])) else .sum[[2]]
  .sum[[3]][[3]] <- bquote(rxTruncZ(
    .(.draw),
    .(.lower),
    .(.upper),
    .(.mean),
    .(.sum[[3]][[2]][[2]]),
    rx_lambda_,
    rx_yj_,
    rx_low_,
    rx_hi_,
    .(.nu)
  ))
  .new <- lines[[.sim]]
  if (.ar) {
    .new <- list(bquote(.(as.name(.res)) <- .(.sum)), .new)
  } else {
    .new[[3]][[2]] <- .sum
    .new <- list(.new)
  }
  c(
    lines,
    list(call(
      "if",
      bquote(rxControl(simBounds) && (present(.(.lower)) || present(.(.upper)))),
      as.call(c(list(quote(`{`)), .new))
    ))
  )
}

#' Simulation lines of every endpoint, with their bounded simulation
#'
#' @param ui rxode2 ui model
#' @return list with the lines of each endpoint, `NULL` without endpoints
#' @noRd
.rxSimErrLines <- function(ui) {
  .predDf <- ui$predDf
  if (is.null(.predDf)) {
    return(NULL)
  }
  .lines <- rxGetDistributionSimulationLines(ui)
  lapply(seq_along(.lines), function(i) {
    if (!(as.character(.predDf$distribution[i]) %in% .rxSimBoundDist)) {
      return(.lines[[i]])
    }
    .rxSimBoundLines(.lines[[i]], .predDf$var[i])
  })
}

#' Bounds that censored data put on simulated observations
#'
#' With `CENS = 1`, a finite `LIMIT` is the lowest value an observation of the
#' endpoint can have (M4); with `CENS = -1` it is the highest.  With `CENS = 0`
#' (or no `CENS`) observations beyond `LIMIT` are not in the data (M2), so
#' `LIMIT` is a lower bound when it is below `DV`, or there is no `DV`, and an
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
  .have <- c(.rxParamsNms(lst$params), names(.data))
  .keep <- names(.bounds) %in% rxModelVars(lst$object)$optional & !(names(.bounds) %in% c(.drop, .have))
  .bounds <- .bounds[.keep]
  if (length(.bounds) == 0L) {
    return(lst)
  }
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
  lst
}
