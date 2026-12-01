# Adaptive dosing function names that must be captured before symengine sees them
.adaptiveDosingFns <- c("evid_", "bolus", "infuse", "infuseDur", "reset", "replace", "multiply", "phantom", "obs")

#' Replace strings with numbers for the strAssign
#'
#' @param lhs string for the left hand side of equation or variable
#'   that is trying to be replaced with an integer
#' @param ret expression that will be returned if no replacement is
#'   made
#' @param strAssign The `strAssign` list from the model variables
#' @return either `ret` or the integer that corresponds to the string
#'   assignment
#' @noRd
#' @author Matthew L. Fidler
.rxPruneStrAssign <- function(lhs, ret, strAssign = list()) {
  if (length(strAssign) == 0L) {
    return(ret)
  }
  # the position of this variable's levels in strAssign
  .w <- match(lhs, names(strAssign))
  if (length(.w) == 1L && !is.na(.w)) {
    # Replace with integer
    .w <- which(vapply(
      seq_along(strAssign[[.w]]),
      function(i) {
        identical(ret, strAssign[[.w]][i])
      },
      logical(1)
    ))
    if (length(.w) == 1L) {
      return(as.numeric(.w))
    }
  }
  ret
}

#' Parenthesize an operand of `%%` when needed
#'
#' The rxode2 grammar requires a primary expression on both sides of
#' `%%`, so anything that is not a plain identifier or number has to be
#' wrapped in parentheses.
#'
#' @param x character string of an already-translated operand
#' @return `x`, parenthesized when it is not a primary expression
#' @noRd
#' @author Matthew L. Fidler
.rxModOperand <- function(x) {
  if (
    grepl("^([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$", x) ||
      grepl("^[a-zA-Z._][a-zA-Z0-9._]*$", x)
  ) {
    x
  } else {
    paste0("(", x, ")")
  }
}

#'  Internal Pruning function
#'
#' @param x List of quoted lines
#' @param envir Environment where information is stored
#' @param strAssign string assignment list from  model variables
#' @param naSafe when `TRUE`, branches become `ifelse()` selections, so a
#'   `NA`/`NaN`/`Inf` value in the branch not taken does not reach the
#'   result; when `FALSE` (default) they become arithmetic with 0/1
#'   indicators, for software without `ifelse()`
#' @return Pruned model code
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
.rxPrune <- function(x, envir = parent.frame(), strAssign = list(), naSafe = FALSE) {
  naSafe <- isTRUE(naSafe)
  if (is.name(x) || is.atomic(x)) {
    if (is.character(x)) {
      return(deparse1(x))
    }
    return(as.character(x))
  } else if (is.call(x)) {
    if (identical(x[[1]], quote(`if`))) {
      .if <- envir$.if
      .if[length(.if) + 1] <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      envir$.if <- .if
      .x2 <- x[-(1:2)]
      if (length(.x2) == 2) {
        .ret1 <- .rxPrune(.x2[[1]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        .if[length(.if)] <- paste0("1-(", .if[length(.if)], ")")
        envir$.if <- .if
        .else <- envir$.else
        envir$.else <- unique(c(findLhs(eval(parse(text = paste0("quote({", .ret1, "})"))))))
        .ret2 <- .rxPrune(.x2[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        envir$.else <- .else
        .ret <- paste0(.ret1, "\n", .ret2)
      } else if (length(.x2) == 1) {
        .ret <- .rxPrune(.x2[[1]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      }
      .if <- .if[-length(.if)]
      envir$.if <- .if
      return(.ret)
    } else if (identical(x[[1]], quote(`(`))) {
      return(paste0("(", .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe), ")"))
    } else if (identical(x[[1]], quote(`{`))) {
      .x2 <- x[-1]
      return(paste0(lapply(.x2, .rxPrune, envir = envir, strAssign = strAssign, naSafe = naSafe), collapse = "\n"))
    } else if (
      identical(x[[1]], quote(`==`)) ||
        identical(x[[1]], quote(`!=`))
    ) {
      ## These cases can be strings that are assigned to integers.
      ## Here we need to check left/right hand sides
      .x2 <- deparse1(x[[2]])
      .x3 <- deparse1(x[[3]])
      x[[2]] <- .rxPruneStrAssign(.x3, x[[2]], strAssign = strAssign)
      x[[3]] <- .rxPruneStrAssign(.x2, x[[3]], strAssign = strAssign)
      .ret <- paste0(
        .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe),
        as.character(x[[1]]),
        .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      )
      return(.ret)
    } else if (
      identical(x[[1]], quote(`>=`)) ||
        identical(x[[1]], quote(`<=`)) ||
        identical(x[[1]], quote(`>`)) ||
        identical(x[[1]], quote(`<`)) ||
        identical(x[[1]], quote(`&&`)) ||
        identical(x[[1]], quote(`||`)) ||
        identical(x[[1]], quote(`&`)) ||
        identical(x[[1]], quote(`|`))
    ) {
      .ret <- paste0(
        .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe),
        as.character(x[[1]]),
        .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      )
      return(.ret)
    } else if (
      identical(x[[1]], quote(`=`)) ||
        identical(x[[1]], quote(`<-`)) ||
        identical(x[[1]], quote(`~`))
    ) {
      .lhs <- deparse1(x[[2]])
      x[[3]] <- .rxPruneStrAssign(.lhs, x[[3]], strAssign = strAssign)
      if (length(envir$.if > 0)) {
        .f2 <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        .if <- paste0(paste0("(", envir$.if, ")"), collapse = "*")
        if (naSafe) {
          # R checks `.def1` before pruning the rhs
          .no <- if (any(envir$.def1 == .f2) || any(envir$.else == .f2)) .f2 else "0"
          .ret <- paste0(
            .f2,
            as.character(x[[1]]),
            "ifelse(",
            .if,
            ",",
            .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe),
            ",",
            .no,
            ")"
          )
        } else if (any(envir$.def1 == .f2)) {
          .ret <- paste0(
            .f2,
            as.character(x[[1]]),
            .if,
            "*(",
            .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe),
            ")+(1-(",
            .if,
            "))*(",
            .f2,
            ")"
          )
        } else {
          .ret <- paste0(
            .f2,
            as.character(x[[1]]),
            .if,
            "*(",
            .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe),
            ")",
            ifelse(any(envir$.else == .f2), paste0("+", .f2), "")
          )
        }
        assign(".def1", unique(c(envir$.def1, .f2)), envir)
        return(.ret)
      } else {
        .f2 <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        assign(".def1", unique(c(envir$.def1, .f2)), envir)
        return(paste0(
          .f2,
          as.character(x[[1]]),
          .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        ))
      }
    } else if (identical(x[[1]], quote(`%%`))) {
      return(paste0(
        .rxModOperand(.rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)),
        "%%",
        .rxModOperand(.rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe))
      ))
    } else if (
      identical(x[[1]], quote(`*`)) ||
        identical(x[[1]], quote(`^`)) ||
        identical(x[[1]], quote(`+`)) ||
        identical(x[[1]], quote(`-`)) ||
        identical(x[[1]], quote(`/`))
    ) {
      if (length(x) == 3) {
        return(paste0(
          .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe),
          as.character(x[[1]]),
          .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        ))
      } else {
        ## Unary Operators
        paste0(
          as.character(x[[1]]),
          .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
        )
      }
    } else if (identical(x[[1]], quote(`ifelse`))) {
      .f2 <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      .f3 <- .rxPrune(x[[3]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      .f4 <- .rxPrune(x[[4]], envir = envir, strAssign = strAssign, naSafe = naSafe)
      if (naSafe) {
        return(paste0("ifelse(", .f2, ",", .f3, ",", .f4, ")"))
      }
      return(paste0("((", .f2, ")*(", .f3, ")+(1-(", .f2, "))*(", .f4, "))"))
    } else if (identical(x[[1]], quote(`[`))) {
      .type <- toupper(as.character(x[[2]]))
      ## Since only THETA/ETA are allowed with rxode2 pruning
      ## only will take legal rxode2; Therefore just paste these.
      return(paste0(.type, "[", x[[3]], "]"))
    } else if (
      exists("..captureN", envir = envir, inherits = FALSE) &&
        as.character(x[[1]]) %in% .adaptiveDosingFns
    ) {
      # Adaptive dosing call: replace with rxCaptureId<N> <- condition so that
      # symengine can process the model without encountering unknown functions.
      .cond <- if (length(envir$.if) > 0L) {
        paste0(paste0("(", envir$.if, ")"), collapse = "*")
      } else {
        "1"
      }
      envir$..captureN <- envir$..captureN + 1L
      .n <- envir$..captureN
      .var <- paste0("rxCaptureId", .n)
      envir$..capturedEvid[[.n]] <- list(
        id = .n,
        original = deparse1(x),
        condition = .cond,
        capVar = .var
      )
      return(paste0(.var, " <- ", .cond))
    } else {
      .ret0 <- lapply(x, .rxPrune, envir = envir, strAssign = strAssign, naSafe = naSafe)
      .ret <- paste0(.ret0[[1]], "(")
      .ret0 <- .ret0[-1]
      .ret <- paste0(.ret, paste0(unlist(.ret0), collapse = ", "), ")")
      return(.ret)
    }
  } else {
    ## nocov start
    ## is.pairlist OR is.atomic OR unknown...
    stop("unsupported expression", call. = FALSE)
  } ## nocov end
}


#' Prune a parsed model with the R walker
#'
#' @param expr quoted `{...}` of the normalized model
#' @param strAssign `strAssign` list from the model variables
#' @param naSafe see `.rxPrune()`
#' @return Pruned model text, with a `capturedEvid` attribute when an
#'   adaptive dosing call was captured
#' @noRd
#' @author Matthew L. Fidler
.rxPruneWalkR <- function(expr, strAssign, naSafe = TRUE) {
  .env <- new.env(parent = emptyenv())
  .env$.if <- NULL
  .env$.def1 <- NULL
  .env$..captureN <- 0L
  .env$..capturedEvid <- list()
  .ret <- .rxPrune(expr, envir = .env, strAssign = strAssign, naSafe = naSafe)
  if (length(.env$..capturedEvid) > 0L) {
    attr(.ret, "capturedEvid") <- .env$..capturedEvid
  }
  .ret
}

#' Parse a model for pruning
#'
#' @param x rxode2 model that can be accessed by rxNorm
#' @return list with the quoted model (`expr`) and its `strAssign`
#' @noRd
#' @author Matthew L. Fidler
.rxPruneParse <- function(x) {
  .mv <- rxModelVars(x)
  list(
    expr = eval(parse(text = paste0("quote({", rxNorm(x), "})"))),
    strAssign = .mv$strAssign
  )
}

#' Prune branches with the R walker
#'
#' Reference implementation of `rxPrune()`, kept for the equality test
#' and benchmark against the C walker.
#'
#' @inheritParams rxPrune
#' @return Pruned rxode2 model text.
#' @noRd
#' @author Matthew L. Fidler
.rxPruneR <- function(x, naSafe = TRUE) {
  .p <- .rxPruneParse(x)
  .rxPruneWalkR(.p$expr, .p$strAssign, naSafe)
}

#' Prune branches (ie if/else) from rxode2
#'
#' This prunes branches (ie if/else) from rxode2.
#'
#' @param x rxode2 model that can be accessed by rxNorm
#' @param naSafe when `TRUE` (default), branches become `ifelse()`
#'   selections, so a `NA`/`NaN`/`Inf` value in the branch not taken
#'   does not reach the result; when `FALSE` they become arithmetic with
#'   0/1 indicators
#' @return Pruned rxode2 model text.
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
rxPrune <- function(x, naSafe = TRUE) {
  naSafe <- isTRUE(naSafe)
  .p <- .rxPruneParse(x)
  .ret <- .Call(`_rxode2_rxPruneC`, .p$expr, .p$strAssign, TRUE, naSafe)
  if (is.null(.ret)) {
    # a construct the C walker does not reproduce exactly
    .ret <- .rxPruneWalkR(.p$expr, .p$strAssign, naSafe)
  }
  .ret
}
