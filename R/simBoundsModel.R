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
  # the ar() residual; with rx.arNew.<var> its state advances at observations only
  .arNew <- paste0("rx.arNew.", var)
  .obsState <- length(.which(.arNew)) == 1L
  .res <- if (.obsState) .arNew else paste0("rx.arRes.", var)
  .w <- .which(.res)
  .ar <- length(.w) == 1L
  .sim <- .which("sim")
  if (length(.sim) != 1L) {
    return(lines)
  }
  .lower <- as.name(paste0("rx.simLower.", var))
  .upper <- as.name(paste0("rx.simUpper.", var))
  .tbs <- function(bound) {
    .ret <- bquote(rxTBS(.(bound), rx_lambda_, rx_yj_, rx_low_, rx_hi_))
    # the ar() residual at a dose is not observed, so it is not bounded (NA)
    if (.ar && !.obsState) bquote(ifelse(rx__isObs__, .(.ret), NA)) else .ret
  }
  # mean + sd * draw
  .sum <- if (.ar) lines[[.w]][[3]] else lines[[.sim]][[3]][[2]]
  .sd <- .sum[[3]][[2]]
  .draw <- .sum[[3]][[3]]
  .new <- lines[[.sim]]
  if (!is.call(.draw)) {
    .trunc <- if (.ar) {
      # the ar() residuals of a subject are drawn jointly
      .phi <- as.name(paste0("rx.arPhi.", var))
      bquote(rxTnormAr(rx_pred_, sqrt(rx_r_), .(.tbs(.lower)), .(.tbs(.upper)), .(.phi)))
    } else {
      bquote(rxTnorm(.(.sum[[2]]), .(.sd), .(.tbs(.lower)), .(.tbs(.upper))))
    }
  } else {
    if (length(.draw) > 1L && identical(.draw[[1]], quote(rcauchy))) {
      return(lines) # not a standard draw
    }
    .nu <- switch(as.character(.draw[[1]]), rt = .draw[[2]], rcauchy = 1)
    # with ar(), the t innovation given the residual before it
    .mean <- if (.ar) bquote(rx_pred_ + .(.sum[[2]])) else .sum[[2]]
    .trunc <- bquote(rxTt(.(.nu), .(.mean), .(.sd), .(.tbs(.lower)), .(.tbs(.upper))))
  }
  .cond <- bquote(rxControl(simBounds) && (present(.(.lower)) || present(.(.upper))))
  if (.obsState) {
    # drawn at observations, and then the state is the bounded residual
    .cond <- bquote(rx__isObs__ && .(.cond))
    .state <- as.name(paste0("rx.arRes.", var))
    .new <- list(bquote(.(as.name(.res)) <- .(.trunc) - rx_pred_), bquote(.(.state) <- .(as.name(.res))), .new)
  } else if (.ar) {
    .new <- list(bquote(.(as.name(.res)) <- .(.trunc) - rx_pred_), .new)
  } else {
    .new[[3]][[2]] <- .trunc
    .new <- list(.new)
  }
  c(
    lines,
    list(call(
      "if",
      .cond,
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
