## Which models the implicit methods solve block by block with the Jacobian of
## the plain states alone (src/sensBlock.h).

#' Do the implicit methods need only the plain states' Jacobian of a model?
#'
#' The names of the sensitivity states give the blocks; whether the equations
#' have the form those names stand for is checked on the equations themselves
#' (`.rxSensBlockForm()`), so adjoint quadratures, a user's states with such
#' names, or plain states that read a sensitivity keep the whole Jacobian.
#' This is the only place that decides: a model with the block Jacobian says so
#' in its own model variables (`trans["jac"]` is `"coupled"`).
#'
#' @param object rxode2 model
#' @return logical
#' @noRd
.rxJacPlainOnly <- function(object) {
  .mv <- rxModelVars(object)
  if (length(.mv$sens) == 0L || !isTRUE(.mv$flags[["linCmtFlg"]] == 0L)) {
    return(FALSE)
  }
  if (identical(.mv$trans[["jac"]], "coupled")) {
    # .rxJacStateModel() wrote its lines for a block model; they are not read again
    return(TRUE)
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
  switch(rxModelVars(object)$trans[["jac"]], fulluser = TRUE, coupled = .rxJacPlainOnly(object), FALSE)
}

#' Text of a model without the Jacobian lines `.rxJacStateModel()` wrote
#'
#' The shared temporaries `rx_expr_rxJacShare...` go with the `df()/dy()` lines
#' that read them; one that an equation of the model reads is the model's own.
#'
#' @param text normalized model text, one statement per line
#' @return the text without `df()/dy()` lines, their temporaries and the mark
#' @noRd
.rxJacDropLines <- function(text) {
  .line <- strsplit(text, "\n", fixed = TRUE)[[1]]
  .line <- .line[!grepl("^(df\\(|rx__jacBlock__)", .line)]
  .tmp <- grepl("^rx_expr_rxJacShareX*_[^~=]*[~=]", .line)
  .keep <- !.tmp
  repeat {
    .rhs <- sub("^[^~=]*[~=]", "", .line[.keep])
    .read <- unlist(regmatches(.rhs, gregexpr("rx_expr_rxJacShare[A-Za-z0-9_.]*", .rhs)))
    .more <- !.keep & sub("[~=].*", "", .line) %in% .read
    if (!any(.more)) {
      break
    }
    .keep <- .keep | .more
  }
  paste0(paste(.line[.keep], collapse = "\n"), "\n")
}
