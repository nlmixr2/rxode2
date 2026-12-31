# flags["histRec"] of reparsed old models, by parsed md5
.rxHistRecCache <- new.env(parent = emptyenv())

#' `flags["histRec"]` for model variables parsed before the flag existed
#'
#' Called from C at solve setup.  Reparses the normalized model; nothing is
#' compiled.
#'
#' @param mv model variables without the `histRec` flag
#' @return 1 when `d/dt()` reads record history (or the reparse fails), else 0
#' @noRd
#' @author Matthew L. Fidler
.rxHistRecOld <- function(mv) {
  .model <- unname(mv$model["normModel"])
  # a text check first: most models have no history function to reparse for
  .hist <- "(^|[^A-Za-z0-9_.])(lag|lead|diff|first|last)0?[ \t]*\\("
  if (length(mv$state) == 0L || !isTRUE(grepl(.hist, .model))) {
    return(0L)
  }
  .key <- unname(mv$md5["parsed_md5"])
  .ret <- .rxHistRecCache[[.key]]
  if (is.null(.ret)) {
    # restarting at every record is correct when the flag cannot be known
    # the parser prints its syntax errors; they are not this solve's
    utils::capture.output(
      .ret <- tryCatch(
        as.integer(rxModelVars(.model)$flags[["histRec"]]),
        error = function(e) 1L
      )
    )
    assign(.key, .ret, envir = .rxHistRecCache)
  }
  .ret
}
