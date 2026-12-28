# Which model variables a linCmt() parameter, or another variable, is calculated from.

#' Variables the linCmt() parameters depend on
#'
#' Walks the normalized model back from the `linCmtA()`/`linCmtB()` arguments
#' through the assignments (and the `if()` conditions around them) that feed
#' them.  rxSolve() refuses "linear" interpolation only for a time-varying
#' covariate in this set.  The walk ignores statement order, so it may include
#' a variable whose assignment is overwritten (refusing more, never less).
#'
#' @param mv model variables
#' @param vars names of variables to walk back from instead of the
#'   `linCmtA()`/`linCmtB()` arguments
#' @return character vector of variable names, or `NULL` when the model
#'   cannot be walked (every covariate is then treated as a dependency)
#' @noRd
.rxLinCmtDepends <- function(mv, vars = NULL) {
  tryCatch(
    {
      # braces let a normalized `else` start its own line
      .exprs <- str2lang(paste0("{\n", mv$model["normModel"], "\n}"))
      .lhs <- character(0)
      .rhs <- list()
      .seed <- character(0)
      .walk <- function(e, cond) {
        if (is.call(e)) {
          .f <- e[[1]]
          if (identical(.f, quote(`{`))) {
            for (.i in seq_along(e)[-1]) {
              .walk(e[[.i]], cond)
            }
            return(invisible())
          }
          if (identical(.f, quote(`if`)) || identical(.f, quote(`while`))) {
            .seed <<- c(.seed, .rxLinCmtCallVars(e[[2]]))
          }
          if (identical(.f, quote(`if`))) {
            .c <- c(cond, all.vars(e[[2]]))
            .walk(e[[3]], .c)
            if (length(e) == 4L) {
              .walk(e[[4]], .c)
            }
            return(invisible())
          }
          if (identical(.f, quote(`while`))) {
            # a break under any if() in the body ends every later assignment
            .walk(e[[3]], c(cond, all.vars(e[[2]]), .rxLinCmtIfVars(e[[3]])))
            return(invisible())
          }
          if (identical(.f, quote(`=`)) || identical(.f, quote(`<-`)) || identical(.f, quote(`~`))) {
            .l <- e[[2]]
            .r <- if (length(e) == 3L) e[[3]] else NULL
            if (is.call(.l) && identical(.l[[1]], quote(`/`)) && identical(.l[[2]], quote(d))) {
              .l <- .l[[3]][[2]]
            }
            .lin <- .rxLinCmtCallVars(.r)
            .seed <<- c(.seed, .lin)
            if (is.name(.l)) {
              .lhs <<- c(.lhs, as.character(.l))
              .rhs[[length(.lhs)]] <<- unique(c(cond, all.vars(.r)))
            }
            return(invisible())
          }
          .seed <<- c(.seed, .rxLinCmtCallVars(e))
        }
        invisible()
      }
      .walk(.exprs, character(0))
      .need <- if (is.null(vars)) unique(.seed) else vars
      repeat {
        .add <- unique(unlist(.rhs[.lhs %in% .need]))
        .new <- setdiff(.add, .need)
        if (length(.new) == 0L) {
          break
        }
        .need <- c(.need, .new)
      }
      .need
    },
    error = function(e) NULL
  )
}

#' Variables in every if() condition in `e`
#' @noRd
.rxLinCmtIfVars <- function(e) {
  if (!is.call(e)) {
    return(character(0))
  }
  .ret <- unlist(lapply(as.list(e)[-1], .rxLinCmtIfVars))
  if (identical(e[[1]], quote(`if`)) || identical(e[[1]], quote(`while`))) {
    .ret <- c(all.vars(e[[2]]), .ret)
  }
  unique(.ret)
}

#' Variables in the arguments of every linCmtA()/linCmtB() call in `e`
#' @noRd
.rxLinCmtCallVars <- function(e) {
  if (!is.call(e)) {
    return(character(0))
  }
  if (identical(e[[1]], quote(linCmtA)) || identical(e[[1]], quote(linCmtB))) {
    return(all.vars(e))
  }
  unlist(lapply(as.list(e)[-1], .rxLinCmtCallVars))
}
