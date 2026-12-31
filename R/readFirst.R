#' Names that a generated model reads after it has assigned them
#'
#' The expressions of a sensitivity, Jacobian or adjoint model are written in
#' the inputs of the model, so such a read is meant to be the input (#3210).
#'
#' @param text generated model lines
#' @param names variables to look for
#' @param set the ones of `names` that are assigned ahead of `text`
#' @return the ones of `names` that are read after an assignment
#' @noRd
.rxReadAfterAssign <- function(text, names, set = character(0)) {
  .ret <- character(0)
  for (.e in as.list(parse(text = text, keep.source = FALSE))) {
    if (!is.call(.e) || length(.e) != 3L || !(as.character(.e[[1L]])[1L] %in% c("=", "<-", "~"))) {
      next
    }
    .ret <- union(.ret, intersect(all.vars(.e[[3L]]), set))
    if (is.name(.e[[2L]])) {
      set <- union(set, intersect(as.character(.e[[2L]]), names))
    }
  }
  .ret
}

#' `modelVars$readFirst` of a generated model
#'
#' A supplied value and an assignment of the same name do not both count in a
#' generated model when they do not in the model itself (`readFirst`), nor when
#' an input that is assigned once (`wt <- wt/70`) is read after that.  The
#' generated text does not show this any more, so it is taken from the model.
#' The result has names, which tells the solve to say it is a generated model.
#'
#' @param mv model variables of the model
#' @param gen model variables of the model generated from it
#' @param lines the generated lines, when they follow the lines of the model
#' @return character vector
#' @noRd
.rxReadFirstGenerated <- function(mv, gen, lines = NULL) {
  .in <- intersect(mv$params, mv$lhs)
  .after <- if (length(.in) == 0L) {
    character(0)
  } else if (is.null(lines)) {
    .rxReadAfterAssign(rxNorm(gen), .in)
  } else {
    .rxReadAfterAssign(lines, .in, .in)
  }
  .ret <- c(mv$readFirst, .after, gen$readFirst)
  .ret <- unique(unname(.ret))
  stats::setNames(.ret, .ret)
}

#' Give a compiled generated model its `modelVars$readFirst`
#'
#' @param model compiled `rxode2` model
#' @param object the model it was generated from
#' @inheritParams .rxReadFirstGenerated
#' @return `model`
#' @noRd
.rxReadFirstSet <- function(model, object, lines = NULL) {
  mv <- rxModelVars(object)
  if (length(mv$readFirst) == 0L && length(intersect(mv$params, mv$lhs)) == 0L) {
    return(model)
  }
  .dll <- model$rxDll
  .dll$modVars$readFirst <- .rxReadFirstGenerated(mv, .dll$modVars, lines)
  assign("rxDll", .dll, envir = model)
  model
}

#' Warn for supplied values that a solve does not combine with what the model assigns
#'
#' @param mv model variables
#' @param supplied the ones of `mv$readFirst` that are supplied
#' @return nothing
#' @noRd
.rxReadFirstWarn <- function(mv, supplied) {
  if (length(supplied) == 0L || isTRUE(.rxState$readFirstQuiet)) {
    return(invisible())
  }
  .rxState$readFirstGiven <- TRUE
  supplied <- sort(unique(supplied))
  # .rxReadFirstGenerated() names them; `wt ~ wt/70` leaves a parameter
  .par <- supplied %in% setdiff(mv$params, mv$lhs)
  .both <- !is.null(names(mv$readFirst)) | (.par & !(supplied %in% names(mv$ini)))
  .q <- function(x) paste0("'", x, "'", collapse = ", ")
  .msg <- c(
    if (any(!.both & !.par)) {
      paste0(
        gettext("supplied values not used, since the model also assigns the variable: "),
        .q(supplied[!.both & !.par])
      )
    },
    if (any(!.both & .par)) {
      paste0(gettext("assigned constant not used, since the variable is supplied: "), .q(supplied[!.both & .par]))
    },
    if (any(.both)) {
      paste0(
        gettext("supplied values and what the model assigns to the variable may not both be used: "),
        .q(supplied[.both])
      )
    },
    gettext("assign the result to a new variable instead, like 'wt2 <- wt; if (wt > 70) wt2 <- 70'")
  )
  warning(paste(.msg, collapse = "\n"), call. = FALSE)
}

#' Evaluate without the warning of `.rxReadFirstWarn()`
#'
#' @param expr expression
#' @param quiet `FALSE` keeps the warning
#' @return value of `expr`
#' @noRd
.rxReadFirstQuiet <- function(expr, quiet = TRUE) {
  .old <- .rxState$readFirstQuiet
  on.exit(.rxState$readFirstQuiet <- .old)
  .rxState$readFirstQuiet <- quiet || isTRUE(.old)
  expr
}
