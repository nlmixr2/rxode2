#' Deliver one compartment's doses into another (model directive)
#'
#' @description
#' `infusionInto(cmt, target)` is a model-only directive that makes `cmt`
#' an input port of `target`.  A dose recorded against `cmt` uses the
#' compartment properties of `cmt` (`f()`, `alag()`, `rate()` and
#' `dur()`), but its amount, or its infusion rate, goes to `target`; `cmt`
#' itself stays at zero.  This gives one compartment two modeled
#' infusions with different modeled durations, for example a zero-order
#' absorption path with its own duration next to the one already on
#' `central` (see [addSecondAbsorption()]).  Write `d/dt(cmt) <- 0` for
#' the input port.
#'
#' Replace (`evid = 5`) and multiply (`evid = 6`) records act on a
#' state, so they address `target`, never the input port (`etTrans()`
#' refuses them on the port).
#'
#' Event ("jump") sensitivities of the dose move to `target` too.  A
#' compartment is the source of at most one directive and is never also a
#' target.  The directive is not available in `matExp()` models, on the
#' GPU, or with the adjoint sensitivity methods.
#'
#' There is no R function named `infusionInto()` exported by rxode2; the
#' directive is parsed from the model text directly.
#'
#' @section Usage inside a model:
#' ```
#' model({
#'   dur(central) <- tk01
#'   dur(zo2) <- tk02
#'   infusionInto(zo2, central)
#'   d/dt(zo2) <- 0
#'   d/dt(central) <- -cl / v * central
#' })
#' ```
#' A dose with `rate = -2` on `zo2` becomes an infusion into `central`
#' over `tk02`, while a dose with `rate = -2` on `central` infuses over
#' `tk01`.
#'
#' @examples
#' \donttest{
#' f <- function() {
#'   model({
#'     dur(central) <- 4
#'     dur(zo2) <- 7
#'     infusionInto(zo2, central)
#'     d/dt(zo2) <- 0
#'     d/dt(central) <- -0.2 * central
#'   })
#' }
#' ev <- et(amt = 60, cmt = "central", rate = -2) |>
#'   et(amt = 40, cmt = "zo2", rate = -2) |>
#'   et(0:24)
#' rxSolve(f, ev)
#' }
#' @name infusionInto-directive
#' @aliases infusionInto infusionInto()
#' @family Event tables
NULL
