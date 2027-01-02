## Doses a model gives itself (`bolus()`, `evid_()`, `reset()`, ...), for packages that generate models from
## rxS(): the symengine load drops these calls, so they are captured and put back.

#' The doses a model gives itself
#'
#' For packages that generate models from `rxS()`, which drops the in-model dosing calls (`bolus()`, `evid_()`,
#' `reset()`, ...).
#'
#' - `.rxModelDoseHas()`: does an expression hold a dosing call?
#' - `.rxModelDoseLines()`: the lines that give the model's doses in a generated model.  Every value a dosing call
#'   reads is a variable `rxDoseArg<N>` and every condition a variable `rxCaptureId<N>`, both assigned with `~`.
#' - `.rxModelDoseSplit()`: the model's `splitBolus()`, `splitInfusion()`, `splitInfusionBolus()` or
#'   `splitBolusInfusion()` line.  A dose the model gives is split by the model that solves.
#' - `.rxModelDoseRecords()`: one event record for each dosing call.  A value the model computes counts as 1.
#' - `.rxModelDoseData()`: event data followed by these records.  Their `TIME` and `ID` are missing.
#'
#' @param x expression
#' @param fns names of the functions to look for
#' @param ui rxode2 ui model
#' @param model braced expression of the model the generated one is made from, without endpoint lines; it
#'   assigns what the dosing calls read
#' @param data event data with upper-case column names
#' @return `.rxModelDoseHas()`: logical; `.rxModelDoseLines()` and `.rxModelDoseSplit()`: character vector of model
#'   lines; `.rxModelDoseRecords()`: data.frame with `EVID`, `AMT`, `CMT` (character), `RATE`, `DUR`, `II`, `ADDL`
#'   and `SS`; `.rxModelDoseData()`: data.frame, `data` itself for a model without dosing records.
#'   `.rxModelDoseLines()` and `.rxModelDoseRecords()` are `NULL` without them.
#' @name rxModelDose
#' @keywords internal
#' @author Hidde van de Beek and Matthew L. Fidler
NULL

#' @rdname rxModelDose
#' @export
.rxModelDoseHas <- function(x, fns = .adaptiveDosingFns) {
  if (!is.call(x)) {
    return(FALSE)
  }
  as.character(x[[1]])[1] %in% fns || any(vapply(as.list(x)[-1], .rxModelDoseHas, logical(1), fns = fns))
}

#' Which argument of a dosing call names the compartment
#' @param x dosing call
#' @return position in the call, 0 without one
#' @noRd
.rxModelDoseCmtPos <- function(x) {
  .marked <- x
  for (.i in seq_along(x)[-1]) {
    .marked[[.i]] <- as.name(paste0(".rxArg", .i))
  }
  .cmt <- tryCatch(
    match.call(get(as.character(x[[1]])[1], envir = asNamespace("rxode2")), .marked)$cmt,
    error = function(e) NULL
  )
  if (is.null(.cmt)) 0L else as.integer(sub(".rxArg", "", as.character(.cmt), fixed = TRUE))
}

#' Give the values a dosing call reads their own variables
#'
#' They are assigned right before the call, so that symengine expands them into what the generated model knows.
#' @param x expression
#' @param assigned names the model or its `ini()` block assigns
#' @param env environment with the states (`state`) and the number of variables so far (`n`)
#' @return the expression
#' @noRd
.rxModelDoseArgs <- function(x, assigned, env) {
  if (!is.call(x) || !.rxModelDoseHas(x)) {
    return(x)
  }
  if (!(as.character(x[[1]])[1] %in% .adaptiveDosingFns)) {
    for (.i in seq_along(x)[-1]) {
      x[[.i]] <- .rxModelDoseArgs(x[[.i]], assigned, env)
    }
    return(x)
  }
  .cmt <- .rxModelDoseCmtPos(x)
  .pre <- list()
  for (.i in seq_along(x)[-1]) {
    # a compartment name is no value; the same name as an amount is one (`bolus(a, a)`)
    # (`-a` turns the compartment off)
    .c <- x[[.i]]
    if (is.call(.c) && length(.c) == 2L && identical(.c[[1]], quote(`-`))) {
      .c <- .c[[2]]
    }
    .isCmt <- identical(.i, .cmt) && is.name(.c) && !(as.character(.c) %in% assigned)
    if (.isCmt || !any(all.vars(x[[.i]]) %in% c(assigned, env$state))) {
      next
    }
    env$n <- env$n + 1L
    .v <- as.name(paste0("rxDoseArg", env$n))
    .pre <- c(.pre, list(call("<-", .v, x[[.i]])))
    x[[.i]] <- .v
  }
  as.call(c(list(quote(`{`)), .pre, list(x)))
}

#' Names assigned anywhere in an expression
#' @param x expression
#' @return character vector
#' @noRd
.rxModelDoseAssigned <- function(x) {
  if (!is.call(x)) {
    return(character(0))
  }
  .ret <- unlist(lapply(as.list(x)[-1], .rxModelDoseAssigned))
  if (as.character(x[[1]])[1] %in% c("<-", "=", "~") && is.name(x[[2]])) {
    .ret <- c(as.character(x[[2]]), .ret)
  }
  .ret
}

#' @rdname rxModelDose
#' @export
.rxModelDoseLines <- function(ui, model) {
  if (!.rxModelDoseHas(model)) {
    return(NULL)
  }
  .env <- new.env(parent = emptyenv())
  .env$n <- 0L
  .env$state <- ui$mv0$state
  .m <- .rxModelDoseArgs(model, unique(c(.rxModelDoseAssigned(model), ui$iniDf$name)), .env)
  .txt <- .rxPruneWalkR(.m, rxModelVars(ui)$strAssign)
  .captures <- attr(.txt, "capturedEvid")
  .s <- rxS(rxGetModel(as.vector(.txt)), TRUE, promoteLinSens = FALSE)
  .vars <- c(
    vapply(.captures, function(.c) .c$capVar, character(1)),
    if (.env$n > 0L) paste0("rxDoseArg", seq_len(.env$n))
  )
  .defs <- vapply(
    .vars,
    function(.v) {
      .e <- get(.v, envir = .s) # rxFromSE() captures its argument
      paste0(.v, "~", rxFromSE(.e))
    },
    character(1)
  )
  unname(c(.defs, .restoreAdaptiveDosing(.captures)))
}

#' @rdname rxModelDose
#' @export
.rxModelDoseSplit <- function(ui) {
  vapply(.rxUiSplitDirectiveLines(ui), deparse1, character(1))
}
