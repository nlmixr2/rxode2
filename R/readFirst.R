#' Names that a generated model reads after it has assigned them
#'
#' The expressions of a sensitivity, Jacobian or adjoint model are written in
#' the inputs of the model, so such a read is meant to be the input (#3210).
#'
#' @param text normalized model text without `if` / `else`
#' @param names variables to look for
#' @return the ones of `names` that are read after an assignment
#' @noRd
.rxReadAfterAssign <- function(text, names) {
  .set <- .ret <- character(0)
  for (.e in as.list(parse(text = text, keep.source = FALSE))) {
    if (!is.call(.e) || length(.e) != 3L) {
      next
    }
    .ret <- union(.ret, intersect(all.names(.e[[3L]]), .set))
    if (is.name(.e[[2L]])) {
      .set <- union(.set, intersect(as.character(.e[[2L]]), names))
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
#' @return character vector
#' @noRd
.rxReadFirstGenerated <- function(mv, gen) {
  .ret <- c(mv$readFirst, .rxReadFirstInput(mv, gen), gen$readFirst)
  .ret <- unique(unname(.ret))
  stats::setNames(.ret, .ret)
}

.rxReadFirstInput <- function(mv, gen) {
  .in <- intersect(mv$params, mv$lhs)
  if (length(.in) == 0L) {
    return(character(0))
  }
  .rxReadAfterAssign(rxNorm(gen), .in)
}

#' Give a compiled generated model its `modelVars$readFirst`
#'
#' @param model compiled `rxode2` model
#' @param object the model it was generated from
#' @return `model`
#' @noRd
.rxReadFirstSet <- function(model, object) {
  mv <- rxModelVars(object)
  if (length(mv$readFirst) == 0L && length(intersect(mv$params, mv$lhs)) == 0L) {
    return(model)
  }
  .dll <- model$rxDll
  .dll$modVars$readFirst <- .rxReadFirstGenerated(mv, .dll$modVars)
  assign("rxDll", .dll, envir = model)
  model
}

#' Evaluate without the warning about supplied values of assigned variables
#'
#' @param expr expression with a second solve of the same model and data
#' @return value of `expr`
#' @noRd
.rxReadFirstQuiet <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (
      grepl(
        "the model (also )?assigns the variable|the model assigns to the variable|the variable is supplied",
        conditionMessage(w)
      )
    ) {
      invokeRestart("muffleWarning")
    }
  })
}
