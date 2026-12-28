## The conditions of a model, for the check of the block form
## (.rxSensBlockForm()).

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
  } else if (op == "/") {
    2L
  } else if (op %in% c("^", "**", "Rx_pow", "Rx_pow_di", "R_pow", "R_pow_di", "pow")) {
    if (is.numeric(e[[3L]]) && e[[3L]] >= 0 && e[[3L]] == round(e[[3L]])) 2L else integer(0)
  } else if (op %in% c("if", "ifelse")) {
    seq_along(e)[-(1:2)]
  } else {
    integer(0)
  }
}

#' Do the equations read a sensitivity state where forward ones do not?
#'
#' That is in the equation of a plain state, or in another way than as a
#' polynomial, also through other variables.  At one point the values can hide
#' it.  Lines that no equation reads do not count.
#'
#' @param st statements of the model
#' @param plain,sens names of the plain and of the sensitivity states
#' @return logical
#' @noRd
.rxSensBlockReads <- function(st, plain, sens) {
  .line <- list() # per line and condition: the variable it sets ("": an equation), all it reads, what must not be one
  .not <- function(e) {
    if (!is.call(e)) {
      return(character(0))
    }
    .ok <- .rxSensPolyArgs(e, if (is.name(e[[1L]])) as.character(e[[1L]]) else "")
    .arg <- as.list(e)
    c(all.vars(as.call(c(quote(`{`), .arg[-c(1L, .ok)]))), unlist(lapply(.arg[.ok], .not)))
  }
  .add <- function(set, e, not) .line[[length(.line) + 1L]] <<- list(set = set, read = all.vars(e), not = not)
  .walk <- function(e) {
    .op <- if (is.call(e)) as.character(e[[1L]])[1L] else ""
    if (.op %in% c("{", "if")) {
      if (.op == "if") {
        .add("", e[[2L]], all.vars(e[[2L]]))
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
  .isSens <- .grow(sens, function(x) .set[vapply(.line, function(l) l$set != "" && any(l$read %in% x), logical(1))])
  any(unlist(lapply(.line[.set %in% .needed], function(l) l$not)) %in% .isSens)
}

#' The combinations of branches the block form is checked in
#'
#' @param st statements of the model
#' @param max most combinations to check
#' @return `NULL` when more than `max` combinations can be reached; otherwise
#'   list with the statements `st`, where the number of the condition replaces
#'   the test of every `if` and `ifelse()`, and the combinations `branch`, one
#'   logical per condition each (`NA`: not reached)
#' @noRd
.rxSensBlockBranches <- function(st, max = 32L) {
  .path <- list() # the branches that lead to each condition
  .walk <- function(e, path) {
    if (!is.call(e)) {
      return(e)
    }
    .op <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    .arg <- seq_along(e)[-1L]
    .i <- NULL
    if (.op %in% c("if", "ifelse")) {
      .path[[length(.path) + 1L]] <<- path
      .i <- length(.path)
      e[[2L]] <- .i
      .arg <- .arg[-1L]
    }
    for (.k in .arg) {
      if (is.call(e[[.k]])) {
        e[[.k]] <- .walk(e[[.k]], if (is.null(.i)) path else c(path, setNames(.k == 3L, .i)))
      }
    }
    e
  }
  st <- lapply(st, .walk, path = logical(0))
  .set <- list(rep(NA, length(.path)))
  for (.i in seq_along(.path)) {
    .p <- .path[[.i]]
    .set <- unlist(
      lapply(.set, function(x) {
        if (!all(x[as.integer(names(.p))] %in% TRUE == .p)) {
          return(list(x))
        }
        list(base::replace(x, .i, TRUE), base::replace(x, .i, FALSE))
      }),
      recursive = FALSE
    )
    if (length(.set) > max) {
      return(NULL)
    }
  }
  list(st = st, branch = .set)
}

#' The sets of comparisons to take the other way round
#'
#' Every set for up to 4 comparisons.  With more, all of them and 15 fixed
#' sets: sensitivity models rxode2 writes can have many, and they have the
#' block form by construction.
#'
#' @param n number of comparisons
#' @return list of logical vectors, without the empty set
#' @noRd
.rxSensBlockFlips <- function(n) {
  if (n == 0L) {
    return(list())
  }
  if (n <= 4L) {
    return(lapply(seq_len(2^n - 1), function(i) bitwAnd(i, 2^(seq_len(n) - 1)) > 0))
  }
  c(
    list(rep(TRUE, n)),
    lapply(seq_len(15L), function(i) .rxSensBlockNum(i * n + seq_len(n), c(0, 1)) > 0.5)
  )
}
