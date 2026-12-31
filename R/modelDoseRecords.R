## The doses a model gives itself as event records (documented in modelDoses.R)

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
