#' Names whose value a function rebuilt from source cannot reach
#'
#' @param fun rebuilt function
#' @param orig the function it was written from
#' @param envir frame of the rebuilt model function
#' @return logical, whether a name `fun` uses means something else where `orig`
#'   was defined; names written in the rebuilt model function do not count
#' @noRd
#' @author Matthew L. Fidler
.udfModelLost <- function(fun, orig, envir) {
  .get <- function(.n, .e, .mode) {
    # a missing argument in a frame is an error to read
    tryCatch(get0(.n, envir = .e, mode = .mode), error = function(e) NULL)
  }
  .differs <- function(.nms, .mode) {
    for (.n in setdiff(unique(.nms), ls(envir, all.names = TRUE))) {
      .o <- .get(.n, environment(orig), .mode)
      if (!is.null(.o) && !identical(.o, .get(.n, envir, .mode))) {
        return(TRUE)
      }
    }
    FALSE
  }
  .differs(.udfModelFreeVars(fun), "any") || .differs(.udfModelCallNames(body(fun)), "function")
}

#' Active binding that reads and writes a variable of another environment
#'
#' @param name variable name
#' @param env environment holding it
#' @return function for `makeActiveBinding()`
#' @noRd
#' @author Matthew L. Fidler
.udfModelShare <- function(name, env) {
  force(name)
  force(env)
  function(value) {
    if (missing(value)) {
      env[[name]]
    } else {
      assign(name, value, envir = env)
    }
  }
}

#' Give rebuilt model functions access to where they were defined
#'
#' `ui$fun` writes the model's own functions as source, so running it loses the
#' variables they read from outside the model function.  A function that needs
#' them is evaluated in an environment that shares what the model function
#' defines (so edits to it count), enclosed by the environment of the original.
#'
#' @param envir frame of the model function
#' @param closure environment enclosing the model function; `rxUiGet.fun()`
#'   leaves the `meta` of the ui there as `.udfMeta`
#' @return nothing, called for side effects on `envir`
#' @noRd
#' @author Matthew L. Fidler
.udfModelRebind <- function(envir, closure) {
  .meta <- get0(".udfMeta", envir = closure, inherits = FALSE)
  if (!is.environment(.meta) || environmentName(envir) != "") {
    return(invisible())
  }
  .isFun <- function(.n, .e) {
    .f <- get0(.n, envir = .e, mode = "function", inherits = FALSE)
    is.function(.f) && !is.primitive(.f)
  }
  .nms <- Filter(function(.n) .isFun(.n, .meta) && .isFun(.n, envir), ls(.meta, all.names = TRUE))
  # an object that has no source was written as NULL
  for (.v in unique(unlist(lapply(.nms, function(.n) .udfModelFreeVars(envir[[.n]]))))) {
    if (exists(.v, envir = envir, inherits = FALSE) && is.null(envir[[.v]]) && !is.null(.meta[[.v]])) {
      assign(.v, .meta[[.v]], envir = envir)
    }
  }
  .nms <- Filter(function(.n) .udfModelLost(envir[[.n]], .meta[[.n]], envir), .nms)
  # one environment for each defining environment
  .new <- list()
  for (.n in .nms) {
    .parent <- environment(.meta[[.n]])
    if (exists(".udfRebound", envir = .parent, inherits = FALSE)) {
      # made here for an earlier copy of this model
      .parent <- parent.env(.parent)
    }
    .w <- which(vapply(.new, function(.e) identical(parent.env(.e), .parent), logical(1)))
    if (length(.w) == 0L) {
      .new <- c(.new, list(new.env(parent = .parent)))
      .w <- length(.new)
    }
    .f <- envir[[.n]]
    environment(.f) <- .new[[.w]]
    assign(.n, .f, envir = envir)
  }
  for (.e in .new) {
    for (.n in ls(envir, all.names = TRUE)) {
      makeActiveBinding(.n, .udfModelShare(.n, envir), .e)
    }
    assign(".udfRebound", TRUE, envir = .e)
  }
  invisible()
}
