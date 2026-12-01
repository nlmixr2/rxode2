#' First time an expression crosses zero (threshold crossing)
#'
#' Inside a model, `crossTime(expr, direction)` is the first time `expr`
#' reaches 0 (so `crossTime(cp - 2)` is the time `cp` first reaches 2), `NA`
#' at times before it; `crossValue(expr, direction)` is 0 once `expr` has
#' crossed and `expr` until then, a companion value for subjects that never
#' cross. The solver watches `expr` while it integrates, confirms a crossing
#' on the re-integrated solution and locates it by root finding, so the time
#' is exact rather than rounded to a record, also when `expr` crosses and
#' returns between two records. Sensitivities (as `nlmixr2` uses them) follow
#' the implicit-function rule `dtc/dp = -(dg/dp)/(dg/dt)` at the crossing,
#' for an `expr` of the model's ODE states. A crossing needs `expr` to move
#' from one side of 0 to the other, so being on the crossed side at the
#' subject's first record is not one (reaching 0 from the other side is); a
#' dose (or another crossing) that moves `expr` across crosses at that time.
#' The values are model outputs: they cannot be used inside `d/dt()` (assign
#' them to a variable first) and need a model with at least one ODE.
#'
#' @param expr expression in the model's variables; its crossing of 0 is
#'   located.
#' @param direction `"both"` (the default) for either direction, `"up"` for
#'   `expr` rising through 0, or `"down"` for falling through 0 (in the model
#'   mini-language `0`, `1` and `-1`).
#' @return These functions are only meaningful inside an rxode2 model; called
#'   from R they signal an error.
#' @export
#' @author Matthew L. Fidler
#' @family Special functions
#' @examples
#' \donttest{
#' f <- function() {
#'   ini({
#'     ka <- 1; cl <- 1; v <- 10
#'   })
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(center) <- ka * depot - cl / v * center
#'     cp <- center / v
#'     tc <- crossTime(cp - 2, direction = "up")
#'     rv <- crossValue(cp - 2, direction = "up")
#'   })
#' }
#' rxSolve(f, et(amt = 100) |> et(c(0.1, 0.5, 1, 2, 4)))
#' }
crossTime <- function(expr, direction = c("both", "up", "down")) {
  stop("'crossTime()' can only be used inside an rxode2 model block", call. = FALSE)
}

#' @rdname crossTime
#' @export
crossValue <- function(expr, direction = c("both", "up", "down")) {
  stop("'crossValue()' can only be used inside an rxode2 model block", call. = FALSE)
}

#' Model mini-language code of a crossing direction
#'
#' @param dir unevaluated `direction` argument (`NULL` when missing)
#' @param fun function name for the error message
#' @return `"0"`, `"1"` or `"-1"`
#' @author Matthew L. Fidler
#' @noRd
.rxCrossDirection <- function(dir, fun) {
  if (is.null(dir)) {
    return("0")
  }
  .val <- if (is.name(dir)) as.character(dir) else try(eval(dir, envir = baseenv()), silent = TRUE)
  .codes <- c(both = "0", up = "1", down = "-1")
  if (is.character(.val) && length(.val) == 1L && .val %in% names(.codes)) {
    return(.codes[[.val]])
  }
  if (is.numeric(.val) && length(.val) == 1L && .val %in% c(-1, 0, 1)) {
    return(as.character(.val))
  }
  stop(
    sprintf("'%s()' requires 'direction' to be \"both\", \"up\" or \"down\"", fun),
    call. = FALSE
  )
}

#' ui translation of crossTime()/crossValue(): the direction as its code
#'
#' @param fun the `crossTime(...)`/`crossValue(...)` call
#' @return list with the `replace` text
#' @author Matthew L. Fidler
#' @noRd
.rxUdfUiCross <- function(fun) {
  .f <- as.character(fun[[1]])
  .mc <- match.call(crossTime, fun)
  if (is.null(.mc$expr)) {
    stop(sprintf("'%s()' requires an expression", .f), call. = FALSE)
  }
  list(replace = paste0(.f, "(", deparse1(.mc$expr), ",", .rxCrossDirection(.mc$direction, .f), ")"))
}

#' @export
#' @keywords internal
#' @rdname rxUdfUi
rxUdfUi.crossTime <- function(fun) {
  .rxUdfUiCross(fun)
}

#' @export
#' @keywords internal
#' @rdname rxUdfUi
rxUdfUi.crossValue <- function(fun) {
  .rxUdfUiCross(fun)
}

#' ODE states a crossing model freezes for its sensitivities
#'
#' @param mv model variables
#' @return state names (no sensitivity or frozen states)
#' @author Matthew L. Fidler
#' @noRd
.rxCrossStates <- function(mv) {
  .s <- rxStateOde(mv)
  .s[!startsWith(.s, "rx__sens_") & !startsWith(.s, "rx_crossW")]
}

#' Give a crossing model the frozen states its sensitivities need
#'
#' Each `crossTime(g, dir)` call is numbered `m` (`crossTime(g, dir, m)`)
#' and gets a frozen copy `rx_crossW<m>_<state>` (`d/dt = 0`) of every ODE
#' state; the solver sets the copies, and their sensitivities, to the source
#' values at the crossing (`src/cross.cpp`).
#'
#' @param mv model variables
#' @return model variables of the augmented model, or `NULL` when there is
#'   nothing to add
#' @author Matthew L. Fidler
#' @noRd
.rxCrossAugment <- function(mv) {
  .n <- mv$flags["nCross"]
  if (is.na(.n) || .n == 0L || any(startsWith(rxState(mv), "rx_crossW"))) {
    return(NULL)
  }
  .m <- 0L
  .walk <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    e <- as.call(lapply(as.list(e), .walk))
    if (identical(e[[1]], quote(crossTime)) && length(e) %in% 2:3) {
      .m <<- .m + 1L
      if (length(e) == 2L) {
        e[[3]] <- 0
      }
      e[[4]] <- as.numeric(.m)
    }
    e
  }
  .expr <- .walk(eval(parse(text = paste0("quote({", rxNorm(mv), "})"))))
  if (.m == 0L) {
    return(NULL)
  }
  .state <- .rxCrossStates(mv)
  .w <- unlist(lapply(seq_len(.m), function(.i) {
    paste0("d/dt(rx_crossW", .i, "_", .state, ")=0")
  }))
  rxModelVars(paste(c(vapply(as.list(.expr)[-1], deparse1, character(1)), .w), collapse = "\n"))
}

#' The symengine crossTime() of a crossing model
#'
#' `crossTime(g, dir, m)` becomes `crossTime(g, dir, m, gW)`, gW being g on
#' the frozen states of group `m` with time at the crossing; its derivative
#' rule (`.rxD$crossTime`) gives the implicit-function sensitivity.
#'
#' @param states the model's ODE states
#' @return function building the symengine expression
#' @author Matthew L. Fidler
#' @noRd
.rxCrossSE <- function(states) {
  force(states)
  function(...) {
    .args <- list(...)
    if (length(.args) != 3L) {
      return(symengine::FunctionSymbol("crossTime", unlist(.args)))
    }
    .ct <- symengine::FunctionSymbol("crossTime", unlist(.args))
    .m <- as.numeric(.args[[3]])
    .gw <- .args[[1]]
    if (!inherits(.gw, "Basic")) {
      .gw <- symengine::S(as.character(.gw))
    }
    for (.s in states) {
      .gw <- symengine::subs(.gw, symengine::Symbol(.s), symengine::Symbol(paste0("rx_crossW", .m, "_", .s)))
    }
    for (.t in c("t", "time")) {
      .gw <- symengine::subs(.gw, symengine::Symbol(.t), .ct)
    }
    symengine::FunctionSymbol("crossTime", c(unlist(.args), .gw))
  }
}
