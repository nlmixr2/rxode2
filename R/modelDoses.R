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

#' The dosing calls in an expression
#' @param x expression
#' @return list of calls
#' @noRd
.rxModelDoseCalls <- function(x) {
  if (!is.call(x)) {
    return(list())
  }
  if (as.character(x[[1]])[1] %in% .adaptiveDosingFns) {
    return(list(x))
  }
  unlist(lapply(as.list(x)[-1], .rxModelDoseCalls), recursive = FALSE)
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
    .isCmt <- identical(.i, .cmt) && is.name(x[[.i]]) && !(as.character(x[[.i]]) %in% assigned)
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

#' The event record one dosing call gives
#' @param x dosing call
#' @return data.frame, or `NULL` for `phantom()` and `obs()`
#' @noRd
.rxModelDoseRecord <- function(x) {
  .fn <- as.character(x[[1]])[1]
  if (.fn %in% c("phantom", "obs")) {
    return(NULL)
  }
  .x <- match.call(get(.fn, envir = asNamespace("rxode2")), x)
  .num <- function(arg, computed = 1) {
    .v <- .x[[arg]]
    if (is.null(.v)) {
      return(0)
    }
    if (length(all.vars(.v)) == 0L) as.numeric(eval(.v, baseenv())) else computed
  }
  .evid <- switch(.fn, reset = 3, replace = 5, multiply = 6, evid_ = .num("evid"), 1)
  .amt <- .num("amt")
  .cmt <- .x$cmt
  data.frame(
    EVID = .evid,
    # (a replace or multiply record counts whatever its amount)
    AMT = if (.evid == 3) {
      0
    } else if (.amt == 0) {
      1
    } else {
      .amt
    },
    CMT = if (is.null(.cmt)) {
      "1"
    } else if (is.name(.cmt) || is.character(.cmt)) {
      as.character(.cmt)
    } else {
      as.character(.num("cmt", NA))
    },
    RATE = .num("rate"),
    DUR = .num("dur"),
    II = .num("ii"),
    ADDL = .num("addl"),
    SS = .num("ss")
  )
}

#' @rdname rxModelDose
#' @export
.rxModelDoseRecords <- function(ui) {
  .calls <- unlist(lapply(ui$lstExpr, .rxModelDoseCalls), recursive = FALSE)
  do.call(rbind, lapply(.calls, .rxModelDoseRecord))
}

#' @rdname rxModelDose
#' @export
.rxModelDoseData <- function(ui, data) {
  .rec <- .rxModelDoseRecords(ui)
  if (is.null(.rec)) {
    return(data)
  }
  .d <- as.data.frame(data)
  # compartments as the data names them: by number or by name (the default is compartment 1)
  .states <- rxModelVars(ui)$state
  .num <- suppressWarnings(as.integer(.rec$CMT))
  if (is.null(.d$CMT)) {
    .d$CMT <- rep(1L, nrow(.d))
  }
  if (is.factor(.d$CMT)) {
    .d$CMT <- as.character(.d$CMT)
  }
  if (is.numeric(.d$CMT)) {
    .rec$CMT <- ifelse(is.na(.num), match(.rec$CMT, .states), .num)
  } else {
    # (a negative number turns the compartment off: `-<name>`)
    .name <- .states[match(abs(.num), seq_along(.states))]
    .off <- which(.num < 0 & !is.na(.name))
    .name[.off] <- paste0("-", .name[.off])
    .rec$CMT <- ifelse(is.na(.num), .rec$CMT, .name)
  }
  for (.n in setdiff(names(.rec), names(.d))) {
    .d[[.n]] <- rep(0, nrow(.d))
  }
  .add <- .d[rep(NA_integer_, nrow(.rec)), , drop = FALSE]
  .add[names(.rec)] <- .rec
  .ret <- rbind(.d, .add)
  rownames(.ret) <- NULL
  .ret
}
