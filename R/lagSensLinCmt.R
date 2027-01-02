# The linCmt() part of the sensitivities through lag() (R/lagSens.R): how a lagged variable reads the linCmt() amounts.

.rxLinToOdeHint <- "convert the model with linToOde() first"

#' The reads of the linCmt() amounts of a loaded model
#'
#' @param model symengine environment
#' @return named list, amount -> the text of its `linCmtB()` read in symengine syntax; empty without a linCmt()
#' @noRd
.rxLinAmtReads <- function(model) {
  if (!exists("..linCmtCtx", envir = model, inherits = FALSE)) {
    return(list())
  }
  .rxSErestoreLinCmt(model)
  .amt <- setdiff(rxState(model), rxStateOde(model))
  .amt <- intersect(c("depot", "central", "peripheral1", "peripheral2"), .amt)
  Filter(Negate(is.null), sapply(.amt, .rxToSEtoLinCmt, simplify = FALSE))
}

#' Do the linCmt() parameters read the time, a state or a history value?
#'
#' The linCmt() sensitivities are those of parameters that are the same at every record.  A covariate that changes looks
#' like a parameter in the model text, so it is not found here.
#'
#' @param model symengine environment with a linCmt()
#' @param hist names of the history values
#' @return logical
#' @noRd
.rxLinArgsMove <- function(model, hist) {
  .rxSErestoreLinCmt(model)
  .arg <- unlist(mget(c("p1", "v1", "p2", "p3", "p4", "p5", "ka"), envir = .rxToSElinCmt))
  .fs <- lapply(.arg, function(.a) .rxEventSensFreeSyms(symengine::S(eval(parse(text = .a), envir = model))))
  any(c("t", "rx_time_pk", .rxSEres(rxState(model)), hist) %in% unlist(.fs))
}

#' Name the linCmt() amounts in lines that lag() reads
#'
#' At a dose record a `linCmtB()` read answers with the amount before the dose; the state is the amount after it, which
#' is the value `lag()` gives at the next record.
#'
#' @param model symengine environment
#' @param lines rxode2 lines
#' @return `lines` with each read of an amount written as the state
#' @noRd
.rxLinAmtNames <- function(model, lines) {
  if (!any(grepl("linCmtB(", lines, fixed = TRUE))) {
    return(lines)
  }
  .lin <- .rxLinAmtReads(model)
  for (.n in names(.lin)) {
    .read <- eval(parse(text = .lin[[.n]]), envir = model)
    lines <- gsub(rxFromSE(.read), .n, lines, fixed = TRUE)
  }
  lines
}
