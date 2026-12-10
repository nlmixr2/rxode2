#' Right-hand sides of the d/dt() lines of a model, by state
#'
#' A state with several d/dt() lines (in if/else branches) gets their union.
#'
#' @param model anything `rxNorm()` accepts.
#' @return named character vector of rhs texts.
#' @noRd
.rxDdtRhs <- function(model) {
  .ddt <- character(0)
  .collect <- function(x) {
    if (!is.call(x)) {
      return(invisible(NULL))
    }
    if (
      (identical(x[[1L]], quote(`=`)) || identical(x[[1L]], quote(`<-`))) &&
        .rxIsDdtLhs(x[[2L]])
    ) {
      .nm <- as.character(x[[2L]][[3L]][[2L]])
      .rhs <- deparse1(x[[3L]])
      .ddt[[.nm]] <<- if (.nm %in% names(.ddt)) paste0("(", .ddt[[.nm]], ")+(", .rhs, ")") else .rhs
    } else if (identical(x[[1L]], quote(`if`)) || identical(x[[1L]], quote(`{`))) {
      for (.i in seq_along(x)[-1L]) {
        .collect(x[[.i]])
      }
    }
    invisible(NULL)
  }
  for (.st in .rxNormStatements(model)) {
    .collect(.st)
  }
  .ddt
}

#' Is this the lhs `d/dt(state)`?
#' @noRd
.rxIsDdtLhs <- function(lhs) {
  is.call(lhs) &&
    identical(lhs[[1L]], quote(`/`)) &&
    identical(lhs[[2L]], quote(d)) &&
    is.call(lhs[[3L]]) &&
    identical(lhs[[3L]][[1L]], quote(dt)) &&
    is.name(lhs[[3L]][[2L]])
}

#' Lower and upper bandwidth of a model's ODE Jacobian
#'
#' Each state's d/dt() depends on the states it reaches through the model's
#' assignments; the bandwidths are the largest distances, in state order,
#' below and above the diagonal.
#'
#' @param model rxode2 model.
#' @return integer vector `c(ml, mu)`.
#' @noRd
.rxStateBandwidth <- function(model) {
  .state <- rxModelVars(model)$state
  .ddt <- .rxDdtRhs(model)
  .defs <- .rxModelDefs(model)
  .ml <- 0L
  .mu <- 0L
  for (.i in seq_along(.state)) {
    .rhs <- .ddt[.state[.i]]
    if (is.na(.rhs)) {
      next
    }
    .j <- match(.rxResolveRootVars(.rhs, .defs), .state)
    .j <- .j[!is.na(.j)]
    if (length(.j) == 0L) {
      next
    }
    .ml <- max(.ml, .i - min(.j))
    .mu <- max(.mu, max(.j) - .i)
  }
  c(.ml, .mu)
}

.rxBandCache <- new.env(parent = emptyenv())

#' Cached `.rxStateBandwidth()`; `c(-1L, -1L)` when it cannot be read
#' @noRd
.rxBandwidthCached <- function(object, mv) {
  .key <- paste(mv$md5, collapse = "")
  .band <- .rxBandCache[[.key]]
  if (is.null(.band)) {
    .band <- tryCatch(.rxStateBandwidth(object), error = function(e) c(-1L, -1L))
    assign(.key, .band, envir = .rxBandCache)
  }
  .band
}

#' Number of ODE states the stiff solvers integrate
#'
#' `$state` also lists the `linCmt()` compartments, which follow the ODE
#' states and are not part of the solver's system.
#' @noRd
.rxBandOdeN <- function(object, mv) {
  .n <- length(mv$state)
  if (mv$flags["linCmt"] <= 0L) {
    return(.n)
  }
  .key <- paste0("n", paste(mv$md5, collapse = ""))
  .ret <- .rxBandCache[[.key]]
  if (is.null(.ret)) {
    .ret <- tryCatch(sum(mv$state %in% names(.rxDdtRhs(object))), error = function(e) .n)
    assign(.key, .ret, envir = .rxBandCache)
  }
  .ret
}

#' Validate `rxControl(band=)`
#' @noRd
.rxBandControl <- function(band) {
  if (is.character(band)) {
    checkmate::assertChoice(band, "auto", .var.name = "band")
    return(band)
  }
  if (is.logical(band)) {
    checkmate::assertFlag(band, .var.name = "band")
    return(band)
  }
  checkmate::assertIntegerish(band, len = 2L, lower = 0L, any.missing = FALSE, .var.name = "band")
  as.integer(band)
}

#' Resolve `rxControl(band=)` for the model being solved
#'
#' `"auto"` uses the detected band for models of at least 20 states whose band
#' is at most a quarter of them wide; `TRUE` (and `"auto"` with
#' `cvodeLinSolver = "band"`) whenever it is narrower than the system.
#'
#' @param object rxode2 model.
#' @param ctl solve control list.
#' @return integer `c(ml, mu, n)`, or `NULL` for a dense Jacobian.
#' @noRd
.rxBandResolve <- function(object, ctl) {
  .band <- ctl$band
  if (is.null(.band) || isFALSE(.band)) {
    return(NULL)
  }
  if (ctl$method == 21L) {
    .ls <- as.integer(ctl$cvodeLinSolver)
    if (!(.ls %in% 1:2)) {
      return(NULL)
    }
    if (.ls == 2L && identical(.band, "auto")) {
      .band <- TRUE
    }
  }
  .mv <- rxModelVars(object)
  .n <- .rxBandOdeN(object, .mv)
  if (is.numeric(.band)) {
    return(c(.band, .n))
  }
  if (identical(.band, "auto") && .n < 20L) {
    return(NULL)
  }
  if (identical(unname(.mv$trans["jac"]), "fulluser")) {
    return(NULL)
  }
  .bw <- .rxBandwidthCached(object, .mv)
  .w <- sum(.bw) + 1L
  if (any(.bw < 0L) || .w >= .n || (!isTRUE(.band) && 4L * .w > .n)) {
    return(NULL)
  }
  c(.bw, .n)
}

#' Set the Jacobian band for this solve
#'
#' A model without a band is set dense for the solve, so a band registered
#' with `rxSetModelBand()` does not override `band=`.
#'
#' @param object rxode2 model.
#' @param ctl solve control list.
#' @return the previous band.
#' @noRd
.rxSetBand <- function(object, ctl) {
  .band <- .rxBandResolve(object, ctl)
  if (is.null(.band)) {
    .band <- c(-1L, -1L, .rxBandOdeN(object, rxModelVars(object)))
  }
  .Call(`_rxode2_setRxBand`, .band[1L], .band[2L], .band[3L])
}

#' Give a model its own Jacobian band
#'
#' Registers the band of the stiff solvers' Jacobian (see `band` in
#' [rxSolve()]) for one model.  A caller that solves several models through
#' rxode2's per-subject solver (as nlmixr2est's estimation pools do) uses it so
#' each model, also one swapped in for another, takes its own band.  The band
#' `rxSolve()` sets for the model it solves takes precedence; the registration
#' lasts until it is replaced or the model is unloaded.
#'
#' @param object rxode2 model.
#' @param band `"auto"`, `TRUE`, `FALSE` or `c(ml, mu)`, as in [rxSolve()];
#'   `FALSE` (or a band that does not apply) removes the registration.
#' @return invisibly, the registered `c(ml, mu, n)`, or `NULL` when the model
#'   has no band.
#' @family Developer API
#' @author Matthew L. Fidler
#' @export
rxSetModelBand <- function(object, band = "auto") {
  .band <- .rxBandResolve(object, list(band = .rxBandControl(band), method = -1L))
  if (!rxDynLoad(object)) {
    stop("cannot load the model", call. = FALSE)
  }
  .trans <- rxModelVars(object)$trans
  if (is.null(.band)) {
    .Call(`_rxode2_rxSetModelBand`, .trans, -1L, -1L, -1L)
    return(invisible(NULL))
  }
  if (!.Call(`_rxode2_rxSetModelBand`, .trans, .band[1L], .band[2L], .band[3L])) {
    warning("too many models have a band registered; this one keeps the dense Jacobian", call. = FALSE)
    return(invisible(NULL))
  }
  invisible(.band)
}

#' Drop the bands (`rxSetModelBand()`) of the model in a dll before it is unloaded
#'
#' @param dll path of the dll; the model's library is named by its file
#'   without the extension.
#' @return how many models keep a band, invisibly
#' @noRd
.rxBandDropDll <- function(dll) {
  invisible(.Call(`_rxode2_rxBandModelDropLib`, tools::file_path_sans_ext(basename(dll))))
}

#' Restore the Jacobian band
#'
#' @param band previous band from `.rxSetBand()`.
#' @noRd
.rxRestoreBand <- function(band) {
  .Call(`_rxode2_setRxBand`, band[1L], band[2L], band[3L])
  invisible(NULL)
}
