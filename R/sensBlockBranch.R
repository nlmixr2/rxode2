## The conditions of a model, for the check of the block form
## (.rxSensBlockForm()).

## The comparisons of the model language
.rxCompareOps <- c(">", "<", ">=", "<=", "==", "!=")

#' Does a plain state or a condition read a sensitivity state?
#'
#' Also through other variables.  At one point a comparison or a branch hides
#' that it does.
#'
#' @param st statements of the model
#' @param plain,sens names of the plain and of the sensitivity states
#' @return logical
#' @noRd
.rxSensBlockReads <- function(st, plain, sens) {
  .lhs <- character(0) # the variables assigned, and what each reads
  .rhs <- list()
  .must <- list() # what must not read a sensitivity
  .walk <- function(e) {
    if (!is.call(e)) {
      return(invisible(NULL))
    }
    .op <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (.op %in% c("if", "ifelse")) {
      .must[[length(.must) + 1L]] <<- all.vars(e[[2L]])
    } else if (.op %in% .rxCompareOps) {
      .must[[length(.must) + 1L]] <<- all.vars(e)
    } else if (.op %in% c("=", "<-", "~") && length(e) == 3L) {
      if (is.name(e[[2L]])) {
        .lhs[length(.lhs) + 1L] <<- as.character(e[[2L]])
        .rhs[[length(.rhs) + 1L]] <<- all.vars(e[[3L]])
      } else if (.rxIsDdtLhs(e[[2L]]) && as.character(e[[2L]][[3L]][[2L]]) %in% plain) {
        .must[[length(.must) + 1L]] <<- all.vars(e[[3L]])
      }
    }
    for (.a in as.list(e)[-1L]) {
      .walk(.a)
    }
  }
  lapply(st, .walk)
  .read <- sens
  repeat {
    .new <- setdiff(.lhs[vapply(.rhs, function(v) any(v %in% .read), logical(1))], .read)
    if (length(.new) == 0L) {
      break
    }
    .read <- c(.read, .new)
  }
  any(unlist(.must) %in% .read)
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
