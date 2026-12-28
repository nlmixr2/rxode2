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

#' The parameters of the linCmt() calls that expressions read
#'
#' They are taken from the `linCmtB()` calls: `cl` may be assigned again below the linCmt() line.
#'
#' @param val list of symengine expressions
#' @return list of symengine expressions: p1, v1, p2, p3, p4, p5 and ka, or only ka for a read of the depot amount
#' @noRd
.rxLinCallPars <- function(val) {
  .call <- lapply(val, function(.v) {
    .rxFindNamedCalls(str2lang(gsub("**", "^", as.character(.v), fixed = TRUE)), "linCmtB")
  })
  .par <- lapply(unlist(.call, recursive = FALSE), function(.c) {
    # rx__PTR__, t, linCmt, ncmt, oral0, which1, which2, trans, p1, v1, p2, p3, p4, p5, ka
    .a <- vapply(as.list(.c)[-1L], deparse1, "")
    .depot <- identical(as.numeric(vapply(.a[5:7], function(.x) eval(str2lang(.x)), 0)), c(1, 0, -2))
    if (.depot) .a[15L] else .a[9:15]
  })
  lapply(unique(unlist(.par)), .rxLinSym)
}

# symengine::S() of the text `txt`, which cannot read a dotted name (eta.cl).
.rxLinSym <- function(txt) {
  .e <- str2lang(txt)
  .dot <- grep(".", all.vars(.e), fixed = TRUE, value = TRUE)
  .tmp <- sprintf("rx_linDot%d_", seq_along(.dot))
  .e <- do.call(substitute, list(.e, stats::setNames(lapply(.tmp, as.name), .dot)))
  .e <- symengine::S(paste(deparse(.e, width.cutoff = 500L), collapse = " "))
  for (.i in seq_along(.dot)) {
    .e <- symengine::subs(.e, symengine::Symbol(.tmp[.i]), symengine::Symbol(.dot[.i]))
  }
  .e
}

#' Do the linCmt() parameters read the time, a state or a history value?
#'
#' A covariate that changes looks like a parameter in the model text: rxSolve() finds it (.rxLinSlopeLines()).
#'
#' @param model symengine environment with a linCmt()
#' @param val the values of the history variables
#' @param hist names of the history values
#' @return logical
#' @noRd
.rxLinArgsMove <- function(model, val, hist) {
  .fs <- lapply(.rxLinCallPars(val), .rxEventSensFreeSyms)
  # a variable that is assigned again keeps its earlier value as rx_lagv<i>_<name>
  .fs <- sub("^rx_lagv[0-9]+_", "", unlist(.fs))
  any(c("t", "rx_time_pk", .rxSEres(rxState(model)), hist) %in% .fs)
}

# The expression `e` with the ifelse() calls of condition `cond` replaced by their branch `yes`; sums lose a 0, and parentheses go
# (deparse() writes the ones that are needed).
.rxIfelsePick <- function(e, cond, yes) {
  if (!is.call(e)) {
    return(e)
  }
  if (identical(e[[1L]], quote(ifelse)) && identical(e[[2L]], cond)) {
    return(.rxIfelsePick(e[[if (yes) 3L else 4L]], cond, yes))
  }
  e[-1L] <- lapply(as.list(e)[-1L], .rxIfelsePick, cond = cond, yes = yes)
  if (identical(e[[1L]], quote(`(`))) {
    return(e[[2L]])
  }
  if (identical(e[[1L]], quote(`+`)) && length(e) == 3L) {
    if (identical(e[[2L]], 0)) {
      return(e[[3L]])
    }
    if (identical(e[[3L]], 0)) {
      return(e[[2L]])
    }
  }
  e
}

#' Drop the conditions that do not change a derivative
#'
#' `if (wt > 80) cl <- cl + 1` gives `ifelse(wt>80,x,0)+ifelse(wt>80,0,x)`, which is `x` at every record.
#'
#' @param txt rxode2 expression
#' @return rxode2 expression, `txt` when no condition can be dropped
#' @noRd
.rxIfelseFold <- function(txt) {
  .e <- str2lang(txt)
  repeat {
    .done <- TRUE
    for (.c in unique(lapply(.rxFindNamedCalls(.e, "ifelse"), `[[`, 2L))) {
      .yes <- .rxIfelsePick(.e, .c, TRUE)
      if (identical(.yes, .rxIfelsePick(.e, .c, FALSE))) {
        .e <- .yes
        .done <- FALSE
        break
      }
    }
    if (.done) {
      break
    }
    txt <- deparse1(.e, collapse = " ")
  }
  txt
}

# Calls that can change between the records of a subject whose covariates do not: the dose and the record history.
.rxLinSlopeMoves <- "(^|[^A-Za-z0-9_.])(tad|tafd|tlast|tfirst|dose|podo|dosenum|tteTime|tteCount|lag|lead|diff)0?\\("

# Start of the names of the lines of .rxLinSlopeLines(); src/rxData.cpp looks for it.
.rxLinSlopePre <- "rx__linSlope"

#' The derivatives of the linCmt() parameters, as lines that rxSolve() checks
#'
#' The sensitivity of an amount is `dA/dcl * dcl/dp`, with `dA/dcl` that of a change of `cl` at every record.  This is
#' right only when `dcl/dp` is the same at every record, which depends on the data: rxSolve() stops for a covariate that
#' changes within a subject and feeds one of these lines.  One that reads the dose or record history stops here.
#'
#' @param info `.rxHistSensInfo()`
#' @return rxode2 lines with suppressed variables; empty when no history value reads a linCmt() amount
#' @noRd
.rxLinSlopeLines <- function(info) {
  .w <- vapply(info$val, function(.v) grepl("linCmtB(", as.character(.v), fixed = TRUE), NA)
  if (!any(.w)) {
    return(character(0))
  }
  .ret <- character(0)
  for (.e in .rxLinCallPars(info$val[.w])) {
    .fs <- .rxEventSensFreeSyms(.e)
    for (.p in colnames(info$nz)[colSums(info$nz[.w, , drop = FALSE]) > 0]) {
      if (.rxSEres(.p) %in% .fs) {
        .d <- symengine::D(.e, symengine::Symbol(.rxSEres(.p)))
        .ret <- c(.ret, .rxIfelseFold(rxFromSE(.d)))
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
