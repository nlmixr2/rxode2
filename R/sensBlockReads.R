## Where the equations of a model may read its states, for the check of the block
## form (.rxSensBlockForm()).

## The comparisons of the model language
.rxCompareOps <- c(">", "<", ">=", "<=", "==", "!=")

#' Arguments of a call in which a sensitivity state can stand
#'
#' Forward sensitivity equations are polynomials in the sensitivities, so the
#' other arguments and functions (`abs()`, a comparison) must not read one.
#'
#' @param e call
#' @param op its function
#' @return positions in `e`
#' @noRd
.rxSensPolyArgs <- function(e, op) {
  if (op %in% c("+", "-", "*", "(", "{", "sum", "prod")) {
    seq_along(e)[-1L]
  } else if (op %in% c("/", "delay")) {
    # the delayed state is no value of now
    2L
  } else if (op %in% c("^", "**", "Rx_pow", "Rx_pow_di", "R_pow", "R_pow_di", "pow")) {
    if (is.numeric(e[[3L]]) && e[[3L]] >= 0 && e[[3L]] == round(e[[3L]])) 2L else integer(0)
  } else if (op %in% c("if", "ifelse")) {
    seq_along(e)[-(1:2)]
  } else {
    integer(0)
  }
}

## Functions with a jump, or a jump in their derivative, besides the comparisons
.rxHardFun <- c(
  "abs",
  "fabs",
  "abs0",
  "abs1",
  "dabs",
  "dabs1",
  "dabs2",
  "max",
  "min",
  "sign",
  "floor",
  "ceil",
  "ceiling",
  "round",
  "trunc",
  "%%",
  "%/%",
  "rxGt",
  "rxGeq",
  "rxLt",
  "rxLeq",
  "rxEq",
  "rxNeq",
  "rxAnd",
  "rxOr",
  "rxNot",
  "ReLU",
  "dReLU",
  "lReLU",
  "dlReLU",
  "PReLU",
  "dPReLU",
  "dPReLUa",
  "dPReLUa1",
  "SELU",
  "dSELU",
  "ELU",
  "dELU",
  "d2ELU",
  "d2aELU",
  "dELUa",
  "d2ELUa"
)

#' Variables that a condition, a comparison or a function with a jump reads
#'
#' @param e expression
#' @return their names
#' @noRd
.rxHardVars <- function(e) {
  if (!is.call(e)) {
    return(character(0))
  }
  .op <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
  if (.op %in% c(.rxCompareOps, .rxHardFun)) {
    return(all.vars(e))
  }
  c(
    if (.op == "ifelse") all.vars(e[[2L]]),
    if (.op == "delay") all.vars(e[[3L]]),
    unlist(lapply(as.list(e)[-1L], .rxHardVars))
  )
}

#' Do the equations read a state where the block system does not allow it?
#'
#' That is a sensitivity state in the equation of a plain state, or in another
#' way than as a polynomial; and any state in a condition, a comparison or a
#' function with a jump: the couplings are differences of the right-hand side
#' (src/sensBlock.h), and one across a jump is as large as the step is small.
#' Also through other variables.  Lines that no equation reads do not count.
#'
#' @param st statements of the model
#' @param plain,sens names of the plain and of the sensitivity states
#' @return logical
#' @noRd
.rxSensBlockReads <- function(st, plain, sens) {
  # per line and condition: the variable it sets ("": an equation), all it reads, what must be no sensitivity and
  # what must be no state
  .line <- list()
  .not <- function(e) {
    if (!is.call(e)) {
      return(character(0))
    }
    .ok <- .rxSensPolyArgs(e, if (is.name(e[[1L]])) as.character(e[[1L]]) else "")
    .arg <- as.list(e)
    c(all.vars(as.call(c(quote(`{`), .arg[-c(1L, .ok)]))), unlist(lapply(.arg[.ok], .not)))
  }
  .add <- function(set, e, not, hard = .rxHardVars(e)) {
    .line[[length(.line) + 1L]] <<- list(set = set, read = all.vars(e), not = not, hard = hard)
  }
  .walk <- function(e) {
    .op <- if (is.call(e)) as.character(e[[1L]])[1L] else ""
    if (.op %in% c("{", "if")) {
      if (.op == "if") {
        .add("", e[[2L]], character(0), all.vars(e[[2L]]))
      }
      lapply(as.list(e)[-seq_len(if (.op == "if") 2L else 1L)], .walk)
    } else if (.op %in% c("=", "<-", "~") && length(e) == 3L) {
      if (is.name(e[[2L]])) {
        .add(as.character(e[[2L]]), e[[3L]], .not(e[[3L]]))
      } else if (.rxIsDdtLhs(e[[2L]])) {
        .isPlain <- as.character(e[[2L]][[3L]][[2L]]) %in% plain
        .add("", e[[3L]], if (.isPlain) all.vars(e[[3L]]) else .not(e[[3L]]))
      }
    }
    invisible(NULL)
  }
  lapply(st, .walk)
  .set <- vapply(.line, function(l) l$set, character(1))
  .grow <- function(from, step) {
    repeat {
      .new <- setdiff(step(from), from)
      if (length(.new) == 0L) {
        return(from)
      }
      from <- c(from, .new)
    }
  }
  .needed <- .grow("", function(x) unlist(lapply(.line[.set %in% x], function(l) l$read)))
  # the variables that follow one of these states
  .follow <- function(state) {
    .grow(state, function(x) .set[vapply(.line, function(l) l$set != "" && any(l$read %in% x), logical(1))])
  }
  .read <- function(what) unlist(lapply(.line[.set %in% .needed], function(l) l[[what]]))
  any(.read("not") %in% .follow(sens)) || any(.read("hard") %in% .follow(c(plain, sens)))
}
