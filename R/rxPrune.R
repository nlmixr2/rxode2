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

# R's precedence of the infix operators the pruner writes infix
.rxPruneInfixPrec <- c(
  "^" = 15L,
  "%%" = 12L,
  "*" = 11L,
  "/" = 11L,
  "+" = 10L,
  "-" = 10L,
  "<" = 9L,
  ">" = 9L,
  "<=" = 9L,
  ">=" = 9L,
  "==" = 9L,
  "!=" = 9L,
  "&" = 7L,
  "&&" = 7L,
  "|" = 6L,
  "||" = 6L,
  "~" = 5L,
  "<-" = 3L,
  "=" = 2L
)

#' Precedence of an expression written as an operand
#'
#' @param x expression
#' @return R precedence of its outermost operator (14 for a sign or a
#'   negative number), `NA` when it is a primary expression
#' @noRd
#' @author Matthew L. Fidler
.rxPruneOperandPrec <- function(x) {
  if (typeof(x) %in% c("double", "integer") && length(x) == 1L && !is.na(unclass(x)) && unclass(x) < 0) {
    return(14L)
  }
  if (!is.call(x) || !is.name(x[[1]])) {
    return(NA_integer_)
  }
  .op <- as.character(x[[1]])
  if (.op == "if") {
    # pruned into assignments, which bind loosest
    return(1L)
  }
  if (.op == "{" && length(x) == 2L) {
    # a one-statement block is written as its statement
    return(.rxPruneOperandPrec(x[[2]]))
  }
  if (length(x) == 2L) {
    if (.op %in% c("-", "+")) {
      return(14L)
    }
    if (.op == "!") {
      return(8L)
    }
  } else if (length(x) == 3L && .op %in% names(.rxPruneInfixPrec)) {
    return(.rxPruneInfixPrec[[.op]])
  }
  NA_integer_
}

#' Does an operand need parentheses to keep its grouping?
#'
#' A syntax tree built with `substitute()`/`bquote()` need not have a
#' `(` call around a compound operand, so the parentheses that R's
#' operator precedence requires are added here, as `deparse()` does.
#'
#' @param x operand expression
#' @param prec precedence of the operator it is an operand of
#' @param side `"l"`/`"r"` for the left/right operand of an infix
#'   operator, `"u"` for the operand of a sign
#' @return `TRUE` when `x` has to be parenthesized
#' @noRd
#' @author Matthew L. Fidler
.rxPruneNeedParen <- function(x, prec, side) {
  while (is.call(x) && identical(x[[1]], quote(`{`)) && length(x) == 2L) {
    # a one-statement block is written as its statement
    x <- x[[2]]
  }
  .c <- .rxPruneOperandPrec(x)
  if (is.na(.c)) {
    return(FALSE)
  }
  if (side == "u") {
    # the grammar takes no sign or negation right after a sign
    return(.c != 15L)
  }
  if (.c == 14L && side == "r") {
    # a sign on the right takes only the operand that follows it, but the
    # grammar wants a power after `^-` parenthesized
    return(prec == 15L && is.call(x) && .rxPruneOperandPrec(x[[2]]) %in% 15L)
  }
  if (.c != prec) {
    return(.c < prec)
  }
  if (prec %in% c(9L, 15L)) {
    # comparisons do not associate, nor does `^` in the grammar
    return(TRUE)
  }
  if (prec %in% c(3L, 2L)) {
    side == "l"
  } else {
    side == "r"
  }
}

#' Prune an operand, parenthesized when precedence requires it
#'
#' @inheritParams .rxPruneNeedParen
#' @param envir,strAssign passed to `.rxPrune()`
#' @return pruned operand text
#' @noRd
#' @author Matthew L. Fidler
.rxPruneOperand <- function(x, prec, side, envir, strAssign) {
  .ret <- .rxPrune(x, envir = envir, strAssign = strAssign)
  if (.rxPruneNeedParen(x, prec, side)) {
    .ret <- paste0("(", .ret, ")")
  }
  .ret
}

#' Prune an infix call `x`, keeping the grouping of its operands
#'
#' @param x call of an operator in `.rxPruneInfixPrec`
#' @param envir,strAssign passed to `.rxPrune()`
#' @return pruned text
#' @noRd
#' @author Matthew L. Fidler
.rxPruneInfix <- function(x, envir, strAssign) {
  .op <- as.character(x[[1]])
  .prec <- .rxPruneInfixPrec[[.op]]
  # the left operand is pruned first: its assignments are seen by the right
  .lhs <- .rxPruneOperand(x[[2]], .prec, "l", envir, strAssign)
  .rhs <- .rxPruneOperand(x[[3]], .prec, "r", envir, strAssign)
  if (.op == "<" && any(startsWith(.rhs, "-"), na.rm = TRUE)) {
    # `a<-b` would read as an assignment
    .rhs <- paste0("(", .rhs, ")")
  }
  paste0(.lhs, .op, .rhs)
}

#' Operators whose result is already 0 or 1
#' @noRd
.rxPruneBoolOps <- c("==", "!=", ">=", "<=", ">", "<", "&&", "||", "&", "|", "!")

#' Is a condition already 0 or 1?
#'
#' @param x quoted condition
#' @return `TRUE` when `x` is a comparison or logical operation (possibly
#'   parenthesized), a logical literal or the number 0 or 1
#' @noRd
#' @author Matthew L. Fidler
.rxPruneIsBool <- function(x) {
  while (is.call(x) && identical(x[[1]], quote(`(`)) && length(x) == 2L) {
    x <- x[[2]]
  }
  if (is.call(x)) {
    ## 1-(c) and c1*c2 of 0/1 conditions, as rxPrune() writes nested and else
    ## branches, are 0/1 too, so a second prune leaves them alone (#2002)
    if (length(x) == 3L && identical(x[[1]], quote(`-`)) && identical(x[[2]], 1)) {
      return(.rxPruneIsBool(x[[3]]))
    }
    if (length(x) == 3L && identical(x[[1]], quote(`*`))) {
      return(.rxPruneIsBool(x[[2]]) && .rxPruneIsBool(x[[3]]))
    }
    return(is.name(x[[1]]) && as.character(x[[1]]) %in% .rxPruneBoolOps)
  }
  if (is.logical(x) || is.numeric(x)) {
    return(length(x) == 1L && !is.na(x) && x %in% c(0, 1))
  }
  FALSE
}

#' Prune an if/ifelse condition so it is 0 or 1
#'
#' A condition that is not already 0/1 (eg `if (DOSE)`) is tested as
#' `(cond)!=0`, matching C's truth rule.
#'
#' @param x quoted condition
#' @param envir,strAssign passed to `.rxPrune()`
#' @return pruned condition text
#' @noRd
#' @author Matthew L. Fidler
.rxPruneCond <- function(x, envir, strAssign) {
  .ret <- .rxPrune(x, envir = envir, strAssign = strAssign)
  if (.rxPruneIsBool(x)) {
    return(.ret)
  }
  paste0("(", .ret, ")!=0")
}

## A dose modifier (alag(), f(), rate(), dur()) or mtime() is assigned, never read, so
## one set inside if/else is carried by a hidden helper variable (a normal
## variable for the pruner) that starts at the modifier's default (f() 1, the
## others 0) and is copied to the modifier after each assignment.
.rxPruneModRe <- "^(alag|lag|f|F|rate|dur|mtime)[(]"

## The one name of a modifier's helper: only the parenthesis is replaced, so
## two modifiers (a.b, a_b, a_dot_b) never share one
.rxPruneModHelper <- function(lhs) {
  paste0("rx_", sub("(", "_", sub("[)]$", "", lhs), fixed = TRUE))
}

## Modifiers assigned anywhere inside an if/else of the quoted model
.rxPruneModInIf <- function(x, inIf = FALSE) {
  if (!is.call(x)) {
    return(character(0))
  }
  if (inIf && (identical(x[[1]], quote(`=`)) || identical(x[[1]], quote(`<-`)) || identical(x[[1]], quote(`~`)))) {
    .lhs <- deparse1(x[[2]])
    return(if (grepl(.rxPruneModRe, .lhs)) .lhs else character(0))
  }
  .in <- inIf || identical(x[[1]], quote(`if`))
  unique(unlist(lapply(as.list(x)[-1], .rxPruneModInIf, inIf = .in)))
}

## The variable an assignment to `lhs` writes: the hidden helper of a modifier
## set inside if/else, otherwise `lhs` itself
.rxPruneModTarget <- function(lhs, envir) {
  if (!any(envir$.modInIf == lhs)) {
    return(lhs)
  }
  .h <- .rxPruneModHelper(lhs)
  if (grepl("^(f|F)[(]", lhs)) {
    assign(".modHelperDefault", unique(c(envir$.modHelperDefault, .h)), envir)
  }
  .h
}

## One assignment line; a helper is hidden (`~`) and copied to its modifier; an
## mtime() is also an output, hidden with `~`
.rxPruneModLine <- function(mod, target, op, v) {
  if (identical(mod, target)) {
    return(paste0(target, op, v))
  }
  paste0(target, "~", v, "\n", mod, if (startsWith(mod, "mtime(")) op else "=", target)
}

.rxPruneKeep <- function(lhs, envir) {
  if (any(envir$.def1 == lhs) || any(envir$.else == lhs)) {
    return(lhs)
  }
  if (any(envir$.modHelperDefault == lhs)) "1" else "0"
}

#'  Internal Pruning function
#'
#' @param x List of quoted lines
#' @param envir Environment where information is stored
#' @param strAssign string assignment list from  model variables
#' @return Pruned model code
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
.rxPrune <- function(x, envir = parent.frame(), strAssign = list()) {
  if (is.name(x) || is.atomic(x)) {
    if (is.character(x)) {
      return(deparse1(x))
    }
    return(as.character(x))
  } else if (is.call(x)) {
    if (length(envir$.ifCond) == 0L) {
      x <- .rxPruneHold(x, envir)
    }
    if (identical(x[[1]], quote(`if`))) {
      .if <- envir$.if
      .cond <- .rxPruneCond(x[[2]], envir = envir, strAssign = strAssign)
      .if[length(.if) + 1] <- .cond
      envir$.if <- .if
      .ifCond <- envir$.ifCond
      .ifCond[length(.ifCond) + 1] <- .cond
      envir$.ifCond <- .ifCond
      .ifElse <- envir$.ifElse
      .ifElse[length(.ifElse) + 1] <- FALSE
      envir$.ifElse <- .ifElse
      .x2 <- x[-(1:2)]
      if (length(.x2) == 2) {
        .ret1 <- .rxPrune(.x2[[1]], envir = envir, strAssign = strAssign)
        .if[length(.if)] <- paste0("1-(", .if[length(.if)], ")")
        envir$.if <- .if
        .ifElse[length(.ifElse)] <- TRUE
        envir$.ifElse <- .ifElse
        .else <- envir$.else
        envir$.else <- unique(c(findLhs(eval(parse(text = paste0("quote({", .ret1, "})"))))))
        .ret2 <- .rxPrune(.x2[[2]], envir = envir, strAssign = strAssign)
        envir$.else <- .else
        .ret <- paste0(.ret1, "\n", .ret2)
      } else if (length(.x2) == 1) {
        .ret <- .rxPrune(.x2[[1]], envir = envir, strAssign = strAssign)
      }
      .if <- .if[-length(.if)]
      envir$.if <- .if
      envir$.ifCond <- .ifCond[-length(.ifCond)]
      envir$.ifElse <- .ifElse[-length(.ifElse)]
      return(.ret)
    } else if (identical(x[[1]], quote(`(`))) {
      return(paste0("(", .rxPrune(x[[2]], envir = envir, strAssign = strAssign), ")"))
    } else if (identical(x[[1]], quote(`{`))) {
      x <- .rxPdeExpandBlock(x)
      .x2 <- x[-1]
      return(paste0(lapply(.x2, .rxPrune, envir = envir, strAssign = strAssign), collapse = "\n"))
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
      return(.rxPruneInfix(x, envir, strAssign))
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
      return(.rxPruneInfix(x, envir, strAssign))
    } else if (
      identical(x[[1]], quote(`=`)) ||
        identical(x[[1]], quote(`<-`)) ||
        identical(x[[1]], quote(`~`))
    ) {
      .lhs <- deparse1(x[[2]])
      x[[3]] <- .rxPruneStrAssign(.lhs, x[[3]], strAssign = strAssign)
      if (length(envir$.if > 0)) {
        .f2 <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign)
        ## ifelse() keeps a NA/Inf in the branch not taken out of the
        ## result, which an indicator blend c*a+(1-c)*b would not (#2002);
        ## nesting one ifelse() per condition (an else branch in the `no`
        ## slot) lets symengine fold an if/else if/else chain
        .mod <- .f2
        .f2 <- .rxPruneModTarget(.f2, envir)
        .fb <- .rxPruneKeep(.f2, envir)
        .v <- .rxPrune(x[[3]], envir = envir, strAssign = strAssign)
        for (.i in rev(seq_along(envir$.ifCond))) {
          .v <- if (envir$.ifElse[.i]) {
            paste0("ifelse((", envir$.ifCond[.i], "), ", .fb, ", ", .v, ")")
          } else {
            paste0("ifelse((", envir$.ifCond[.i], "), ", .v, ", ", .fb, ")")
          }
        }
        assign(".def1", unique(c(envir$.def1, .f2)), envir)
        return(.rxPruneModLine(.mod, .f2, as.character(x[[1]]), .v))
      } else {
        .mod <- .rxPrune(x[[2]], envir = envir, strAssign = strAssign)
        .f2 <- .rxPruneModTarget(.mod, envir)
        assign(".def1", unique(c(envir$.def1, .f2)), envir)
        .v <- .rxPrune(x[[3]], envir = envir, strAssign = strAssign)
        return(.rxPruneModLine(.mod, .f2, as.character(x[[1]]), .v))
      }
    } else if (identical(x[[1]], quote(`%%`))) {
      return(paste0(
        .rxModOperand(.rxPrune(x[[2]], envir = envir, strAssign = strAssign)),
        "%%",
        .rxModOperand(.rxPrune(x[[3]], envir = envir, strAssign = strAssign))
      ))
    } else if (
      identical(x[[1]], quote(`*`)) ||
        identical(x[[1]], quote(`^`)) ||
        identical(x[[1]], quote(`+`)) ||
        identical(x[[1]], quote(`-`)) ||
        identical(x[[1]], quote(`/`))
    ) {
      if (length(x) == 3) {
        return(.rxPruneInfix(x, envir, strAssign))
      } else {
        ## Unary Operators
        paste0(
          as.character(x[[1]]),
          .rxPruneOperand(x[[2]], 14L, "u", envir, strAssign)
        )
      }
    } else if (identical(x[[1]], quote(`ifelse`))) {
      .f2 <- .rxPruneCond(x[[2]], envir = envir, strAssign = strAssign)
      .f3 <- .rxPrune(x[[3]], envir = envir, strAssign = strAssign)
      .f4 <- .rxPrune(x[[4]], envir = envir, strAssign = strAssign)
      return(paste0("ifelse(", .f2, ", ", .f3, ", ", .f4, ")"))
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
      .ret0 <- lapply(x, .rxPrune, envir = envir, strAssign = strAssign)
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
#' @return Pruned model text, with a `capturedEvid` attribute when an
#'   adaptive dosing call was captured
#' @noRd
#' @author Matthew L. Fidler
.rxPruneWalkR <- function(expr, strAssign) {
  .env <- new.env(parent = emptyenv())
  .env$.if <- NULL
  .env$.ifCond <- NULL
  .env$.ifElse <- NULL
  .env$.def1 <- NULL
  .env$.modInIf <- .rxPruneModInIf(expr)
  .env$..captureN <- 0L
  .env$..capturedEvid <- list()
  .ret <- .rxPrune(expr, envir = .env, strAssign = strAssign)
  if (length(.env$..capturedEvid) > 0L) {
    attr(.ret, "capturedEvid") <- .env$..capturedEvid
  }
  .ret
}

## An `if` whose condition is read again after its variable was assigned takes
## the wrong branch, since each pruned line evaluates the condition again. The
## lines of an `if` give what they write (a symbol, `d/dt()`, `mtime()`'s
## variable, "" for an adaptive dosing call)
.rxPruneWrites <- function(x) {
  if (!is.call(x)) {
    return(character(0))
  }
  .op <- deparse1(x[[1]])
  if (.op %in% c("=", "<-", "~")) {
    .lhs <- x[[2]]
    if (is.call(.lhs) && identical(.lhs[[1]], quote(mtime))) {
      .lhs <- .lhs[[2]]
    }
    return(deparse1(.lhs))
  }
  if (.op %in% .adaptiveDosingFns) {
    return("")
  }
  unlist(lapply(as.list(x)[-1], .rxPruneWrites))
}

## The variables (and `d/dt()` terms) a condition reads
.rxPruneReads <- function(x) {
  if (is.call(x) && identical(x[[1]], quote(`/`)) && identical(x[[2]], quote(d))) {
    return(deparse1(x))
  }
  if (is.call(x)) {
    return(unlist(lapply(as.list(x)[-1], .rxPruneReads)))
  }
  if (is.name(x)) as.character(x) else character(0)
}

## When a line of an `if` follows an assignment to a variable of its condition,
## keep the value of the condition in a hidden variable before the first branch
.rxPruneHoldCond <- function(x, envir) {
  if (!is.call(x) || !(identical(x[[1]], quote(`if`)) || identical(x[[1]], quote(`{`)))) {
    return(x)
  }
  .first <- if (identical(x[[1]], quote(`if`))) 3L else 2L
  for (.i in seq_along(x)[seq_along(x) >= .first]) {
    x[[.i]] <- .rxPruneHoldCond(x[[.i]], envir)
  }
  if (.first == 2L) {
    return(x)
  }
  .w <- unlist(lapply(as.list(x)[-(1:2)], .rxPruneWrites))
  if (!any(.w[-length(.w)] %in% .rxPruneReads(x[[2]]))) {
    return(x)
  }
  repeat {
    envir$.nHold <- max(envir$.nHold, 0L) + 1L
    .h <- paste0("rx_if", envir$.nHold, "_")
    if (!any(envir$.used == .h)) break
  }
  .assign <- call("~", as.name(.h), x[[2]])
  x[[2]] <- as.name(.h)
  call("{", .assign, x)
}

## `.rxPruneHoldCond()` of statements outside any `if`; `.rxPrune()` runs it too,
## since nlmixr2est gives it the model block directly
.rxPruneHold <- function(x, envir) {
  if (!identical(x[[1]], quote(`if`)) && !identical(x[[1]], quote(`{`))) {
    return(x)
  }
  envir$.used <- unique(c(envir$.used, all.vars(x)))
  .rxPruneHoldCond(x, envir)
}

#' Parse a model for pruning
#'
#' @param x rxode2 model that can be accessed by rxNorm
#' @return list with the quoted model (`expr`) and its `strAssign`
#' @noRd
#' @author Matthew L. Fidler
.rxPruneParse <- function(x) {
  .mv <- rxModelVars(x)
  .expr <- eval(parse(text = paste0("quote({", rxNorm(x), "})")))
  list(
    expr = .rxPruneHold(.expr, new.env(parent = emptyenv())),
    strAssign = .mv$strAssign
  )
}

#' Prune branches with the R walker
#'
#' Reference implementation of `rxPrune()`, kept for the equality test
#' and benchmark against the C walker.
#'
#' @param x rxode2 model that can be accessed by rxNorm
#' @return Pruned rxode2 model text.
#' @noRd
#' @author Matthew L. Fidler
.rxPruneR <- function(x) {
  .p <- .rxPruneParse(x)
  .rxPruneWalkR(.p$expr, .p$strAssign)
}

#' Prune branches (ie if/else) from rxode2
#'
#' This prunes branches (ie if/else) from rxode2.
#'
#' @param x rxode2 model that can be accessed by rxNorm
#' @return Pruned rxode2 model text.
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
rxPrune <- function(x) {
  .p <- .rxPruneParse(x)
  .ret <- .Call(`_rxode2_rxPruneC`, .p$expr, .p$strAssign, TRUE)
  if (is.null(.ret)) {
    # a construct the C walker does not reproduce exactly
    .ret <- .rxPruneWalkR(.p$expr, .p$strAssign)
  }
  .ret
}
