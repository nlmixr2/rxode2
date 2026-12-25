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
