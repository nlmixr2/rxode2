## Which models the implicit methods solve block by block with the Jacobian of
## the plain states alone (src/sensBlock.h).

#' Do the implicit methods need only the plain states' Jacobian of a model?
#'
#' The names of the sensitivity states give the blocks; whether the equations
#' have the form those names stand for is checked on the equations themselves
#' (`.rxSensBlockForm()`), so adjoint quadratures, a user's states with such
#' names, or plain states that read a sensitivity keep the whole Jacobian.
#' This is the only place that decides: a model with the plain states'
#' Jacobian says so in its own model variables (`trans["jac"]` is `"plain"`).
#'
#' @param object rxode2 model
#' @return logical
#' @noRd
.rxJacPlainOnly <- function(object) {
  .mv <- rxModelVars(object)
  if (length(.mv$sens) == 0L || !isTRUE(.mv$flags[["linCmtFlg"]] == 0L)) {
    return(FALSE)
  }
  .key <- paste0(.mv$md5["parsed_md5"], "_sensBlock")
  .ret <- .rxSolveCacheGet(.key)
  if (is.null(.ret)) {
    .lay <- .Call(`_rxode2_rxSensBlockLay`, .mv$state)
    .ret <- !is.null(.lay) &&
      isTRUE(tryCatch(suppressWarnings(.rxSensBlockForm(.mv, .lay)), error = function(e) FALSE))
    .rxSolveCacheSet(.key, .ret)
  }
  .ret
}

#' Can a solve with an implicit method use the model's own Jacobian lines?
#'
#' @param object rxode2 model
#' @return logical; `FALSE` when `.rxJacStateModel()` has to write them
#' @noRd
.rxJacReady <- function(object) {
  switch(rxModelVars(object)$trans[["jac"]], fulluser = TRUE, plain = .rxJacPlainOnly(object), FALSE)
}

#' Text of a model without the lines that read or set a sensitivity state
#'
#' The plain states' equations do not depend on them.
#'
#' @param text normalized model text, one statement per line
#' @return the text; the openings of `if` blocks stay
#' @noRd
.rxJacDropSens <- function(text) {
  .line <- strsplit(text, "\n", fixed = TRUE)[[1]]
  .drop <- grepl("rx__sens_", .line, fixed = TRUE) & !grepl("[{}]", .line)
  paste0(paste(.line[!.drop], collapse = "\n"), "\n")
}

#' Text of a model without the Jacobian lines `.rxJacStateModel()` wrote
#'
#' @param text normalized model text, one statement per line
#' @return the text without `df()/dy()` lines and their shared temporaries
#' @noRd
.rxJacDropLines <- function(text) {
  .line <- strsplit(text, "\n", fixed = TRUE)[[1]]
  paste0(paste(.line[!grepl("^(df\\(|rx_expr_rxJacShareX*_)", .line)], collapse = "\n"), "\n")
}
