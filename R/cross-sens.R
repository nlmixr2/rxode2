# crossTime() sensitivities: rxS() gives a crossing model frozen copies of its
# ODE states (src/cross.cpp sets them at the crossing).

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
  if (length(.state) == 0L) {
    return(NULL)
  }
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
    # the frozen-state substitution has to see the states in a guard comparison
    .args <- lapply(list(...), .rxSEunHardBasic)
    if (length(.args) != 3L) {
      return(symengine::FunctionSymbol("crossTime", unlist(.args)))
    }
    .ct <- symengine::FunctionSymbol("crossTime", unlist(.args))
    .m <- as.numeric(.args[[3]])
    .gw <- .args[[1]]
    if (!inherits(.gw, "Basic")) {
      .gw <- symengine::S(as.character(.gw))
    }
    # an earlier crossing inside g keeps its own states and time (indexed
    # in .fns each time: a list of Basics cannot be built)
    .fns <- tryCatch(symengine::function_symbols(.gw), error = function(e) NULL)
    .w <- integer(0)
    # outermost first: one holding another is the longer
    .len <- vapply(
      seq_along(.fns),
      function(.i) {
        .fn <- .fns[[.i]]
        nchar(rxFromSE(.fn))
      },
      integer(1)
    )
    for (.i in order(.len, decreasing = TRUE)) {
      .fn <- .fns[[.i]]
      if (any(startsWith(rxFromSE(.fn), paste0(.rxCrossFuns, "(")))) {
        .w <- c(.w, .i)
        .gw <- symengine::subs(.gw, .fns[[.i]], symengine::Symbol(paste0("rxCrossNestTmp", .i)))
      }
    }
    for (.s in states) {
      # a reserved name (E, I, ...) is bound as rx_SymPy_Res_<name>
      .gw <- symengine::subs(.gw, symengine::Symbol(.rxSEres(.s)), symengine::Symbol(paste0("rx_crossW", .m, "_", .s)))
    }
    for (.t in c("t", "time")) {
      .gw <- symengine::subs(.gw, symengine::Symbol(.t), .ct)
    }
    for (.i in .w) {
      .gw <- symengine::subs(.gw, symengine::Symbol(paste0("rxCrossNestTmp", .i)), .fns[[.i]])
    }
    symengine::FunctionSymbol("crossTime", c(unlist(.args), .gw))
  }
}
