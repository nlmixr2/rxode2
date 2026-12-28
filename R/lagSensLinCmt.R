# The linCmt() part of the sensitivities through lag() (R/lagSens.R): how a lagged variable reads the linCmt() amounts.

.rxLinToOdeHint <- "convert the model with linToOde() first"
.rxLinMoveWhat <- "when it reads a linCmt() whose parameters change with time"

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
#' A covariate that changes looks like a parameter in the model text: rxSolve() finds it (.rxLinSlopeLines()).
#'
#' @param model symengine environment with a linCmt()
#' @param hist names of the history values
#' @return logical
#' @noRd
.rxLinArgsMove <- function(model, hist) {
  .rxSErestoreLinCmt(model)
  .arg <- unlist(mget(c("p1", "v1", "p2", "p3", "p4", "p5", "ka"), envir = .rxToSElinCmt))
  .fs <- lapply(.arg, function(.a) .rxEventSensFreeSyms(symengine::S(eval(parse(text = .a), envir = model))))
  # a variable that is assigned again keeps its earlier value as rx_lagv<i>_<name>
  .fs <- sub("^rx_lagv[0-9]+_", "", unlist(.fs))
  any(c("t", "rx_time_pk", .rxSEres(rxState(model)), hist) %in% .fs)
}

# Calls that can change between the records of a subject whose covariates do not: the dose and the record history.
.rxLinSlopeMoves <- "(^|[^A-Za-z0-9_.])(tad|tafd|tlast|tfirst|dose|podo|dosenum|lag|lead|diff)0?\\("

# Start of the names of the lines of .rxLinSlopeLines(); src/rxData.cpp looks for it.
.rxLinSlopePre <- "rx__linSlope"

#' The derivatives of the linCmt() parameters, as lines that rxSolve() checks
#'
#' The sensitivity of an amount is `dA/dcl * dcl/dp`, with `dA/dcl` that of a change of `cl` at every record.  This is
#' right only when `dcl/dp` is the same at every record, which depends on the data: rxSolve() stops for a covariate that
#' changes within a subject and feeds one of these lines.  One that reads the dose or record history stops here.
#'
#' @param model symengine environment
#' @param info `.rxHistSensInfo()`
#' @return rxode2 lines with suppressed variables; empty when no history value reads a linCmt() amount
#' @noRd
.rxLinSlopeLines <- function(model, info) {
  .w <- vapply(info$val, function(.v) grepl("linCmtB(", as.character(.v), fixed = TRUE), NA)
  if (!any(.w)) {
    return(character(0))
  }
  .rxSErestoreLinCmt(model)
  # the depot amount (compartment 0 of an oral model) depends on ka only
  .reads <- gsub(" ", "", vapply(info$val[.w], as.character, ""), fixed = TRUE)
  .reads <- unlist(regmatches(.reads, gregexpr("linCmtB\\((?:[^,()]*,){7}", .reads, perl = TRUE)))
  .slot <- if (length(.reads) > 0L && all(grepl(",1([.]0)?,0([.]0)?,-2([.]0)?,$", .reads))) {
    "ka"
  } else {
    c("p1", "v1", "p2", "p3", "p4", "p5", "ka")
  }
  .arg <- unlist(mget(.slot, envir = .rxToSElinCmt))
  .ret <- character(0)
  for (.a in .arg) {
    .e <- symengine::S(eval(parse(text = .a), envir = model))
    .fs <- .rxEventSensFreeSyms(.e)
    for (.p in colnames(info$nz)[colSums(info$nz[.w, , drop = FALSE]) > 0]) {
      if (.rxSEres(.p) %in% .fs) {
        .d <- symengine::D(.e, symengine::Symbol(.rxSEres(.p)))
        .ret <- c(.ret, rxFromSE(.d))
      }
    }
  }
  .ret <- unique(.ret)
  if (length(.ret) == 0L) {
    return(character(0))
  }
  if (any(grepl(.rxLinSlopeMoves, .ret))) {
    .rxHistStop(info$hist$var[.w][1L], .rxLinMoveWhat, .rxLinToOdeHint)
  }
  paste0(.rxLinSlopePre, seq_along(.ret), "__~", .ret)
}

#' The variables that the derivatives of the linCmt() parameters depend on
#'
#' `first(wt)` and `last(wt)` are the same at every record, so they are no dependency on `wt`.
#'
#' @param mv model variables
#' @return as `.rxLinCmtDepends()`
#' @noRd
.rxLinSlopeDepends <- function(mv) {
  mv$model["normModel"] <- gsub(
    "(?<![A-Za-z0-9_.])(first|last)0?\\([A-Za-z0-9_.]+\\)",
    "1",
    mv$model["normModel"],
    perl = TRUE
  )
  .rxLinCmtDepends(mv, grep(paste0("^", .rxLinSlopePre), mv$slhs, value = TRUE))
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
