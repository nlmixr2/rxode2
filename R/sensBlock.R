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

#' Do the equations have the block form of forward sensitivities?
#'
#' With f the plain states' right-hand side and g_S that of block S:
#' - f does not depend on a sensitivity state;
#' - d(g_S)/d(s_S) = df/dy, also in that a state without a sensitivity state in
#'   the block has a zero one;
#' - d(g_S)/d(s_T) = m d(g_O)/dy for every split of S into T and O, and zero for
#'   every other block.
#'
#' These are identities in the states and parameters, so they are checked at a
#' point without special values, along one direction without special values
#' per block, by central differences.  All the points are one evaluation of the
#' model's statements on vectors.  With `if` or `ifelse()` in the
#' model, this is done for each set of branches of `.rxSensBlockBranches()`.
#'
#' @param mv model variables
#' @param lay layout of the states, from `_rxode2_rxSensBlockLay`
#' @return logical; `FALSE` also for a model that cannot be evaluated in R
#' @noRd
.rxSensBlockForm <- function(mv, lay) {
  .st <- .rxNormStatements(mv)
  .br <- .rxSensBlockBranches(.st)
  .st <- .br$st
  for (.b in .br$branch) {
    # another range for equations with a limited domain
    .ok <- NA
    for (.range in list(c(0.5, 1.5), c(0.1, 0.4), c(1.5, 4))) {
      .ok <- .rxSensBlockFormAt(.st, mv$state, lay, .b, .range)
      if (!is.na(.ok)) {
        break
      }
    }
    if (!isTRUE(.ok)) {
      return(FALSE)
    }
  }
  TRUE
}

#' The sets of branches the block form is checked in
#'
#' Every combination for up to 4 conditions; with more, sets that together
#' reach both branches of every condition, nested ones included.
#'
#' @param st statements of the model
#' @return list with the statements `st`, where the number of the condition
#'   replaces the test of every `if` and `ifelse()`, and the sets `branch`, one
#'   logical per condition each
#' @noRd
.rxSensBlockBranches <- function(st) {
  .path <- list() # the branches that lead to each side of each condition
  .n <- 0L
  .walk <- function(e, path) {
    if (!is.call(e)) {
      return(e)
    }
    if (is.name(e[[1L]]) && as.character(e[[1L]]) %in% c("if", "ifelse")) {
      .n <<- .n + 1L
      .i <- .n
      e[[2L]] <- .i
      for (.k in seq_along(e)[-(1:2)]) {
        e[[.k]] <- .walk(e[[.k]], c(path, setNames(.k == 3L, .i)))
      }
      for (.v in c(TRUE, FALSE)) {
        .path[[length(.path) + 1L]] <<- c(path, setNames(.v, .i))
      }
      return(e)
    }
    for (.k in seq_along(e)[-1L]) {
      if (is.call(e[[.k]])) {
        e[[.k]] <- .walk(e[[.k]], path)
      }
    }
    e
  }
  st <- lapply(st, .walk, path = logical(0))
  if (.n == 0L) {
    return(list(st = st, branch = list(logical(0))))
  }
  if (.n <= 4L) {
    .all <- as.matrix(expand.grid(rep(list(c(TRUE, FALSE)), .n)))
    return(list(st = st, branch = lapply(seq_len(nrow(.all)), function(i) unname(.all[i, ]))))
  }
  .set <- list(rep(TRUE, .n), rep(FALSE, .n))
  for (.p in .path) {
    .at <- as.integer(names(.p))
    .fit <- FALSE
    for (.j in seq_along(.set)) {
      .cur <- .set[[.j]][.at]
      if (all(is.na(.cur) | .cur == .p)) {
        .set[[.j]][.at] <- .p
        .fit <- TRUE
        break
      }
    }
    if (!.fit) {
      .new <- rep(NA, .n)
      .new[.at] <- .p
      .set[[length(.set) + 1L]] <- .new
    }
  }
  list(st = st, branch = lapply(.set, function(x) ifelse(is.na(x), TRUE, x)))
}

#' Numbers without special values, the same in every session
#' @noRd
.rxSensBlockNum <- function(i, range) {
  range[1] + (range[2] - range[1]) * ((sin(i * 12.9898 + 4.1414) * 43758.5453) %% 1)
}

#' `.rxSensBlockForm()` at one point
#'
#' @param st statements of the model, from `.rxSensBlockBranches()`
#' @param state state names
#' @param lay layout of the states
#' @param branch the branch each `if` and `ifelse()` takes, by its number
#' @param range range of the values
#' @return logical; `NA` when an equation has no finite value there
#' @noRd
.rxSensBlockFormAt <- function(st, state, lay, branch, range) {
  .n <- lay$n
  .ns <- length(state)
  .nb <- length(lay$off) - 1L
  .block <- rep(seq_len(.nb), diff(lay$off))
  .row <- lay$row + 1L
  .d <- 1e-4
  .y <- .rxSensBlockNum(seq_len(.ns), range)
  .u <- .rxSensBlockNum(.ns + seq_len(.n), c(0.5, 1.5))
  # columns: the point, the point with other sensitivities, and per sensitivity block +- along its states and
  # +- along the plain states it has a row for
  .x <- matrix(.y, .ns, 2L + 4L * (.nb - 1L))
  .sens <- seq_len(.ns) > .n
  .x[.sens, 2L] <- .rxSensBlockNum(2L * .ns + which(.sens), range)
  .col <- function(b, k) 2L + 4L * (b - 2L) + k
  for (.b in seq_len(.nb)[-1L]) {
    .r <- which(.block == .b)
    .dx <- .d * .u[.row[.r]]
    .x[.r, .col(.b, 1L)] <- .y[.r] + .dx
    .x[.r, .col(.b, 2L)] <- .y[.r] - .dx
    .x[.row[.r], .col(.b, 3L)] <- .y[.row[.r]] + .dx
    .x[.row[.r], .col(.b, 4L)] <- .y[.row[.r]] - .dx
  }
  .f <- .rxEvalDdt(st, state, .x, branch, range)
  if (is.null(.f)) {
    return(FALSE)
  }
  if (!all(is.finite(.f))) {
    return(NA)
  }
  .size <- abs(.f[, 1L])
  .same <- function(a, b, r) all(abs(a - b) <= 1e-6 * (abs(a) + abs(b) + .size[r]))
  .plain <- seq_len(.n)
  if (!.same(.f[.plain, 1L], .f[.plain, 2L], .plain)) {
    return(FALSE)
  }
  .pos <- matrix(NA_integer_, .n, .nb)
  .pos[cbind(.row, .block)] <- seq_len(.ns)
  for (.b in seq_len(.nb)[-1L]) {
    .ds <- (.f[, .col(.b, 1L)] - .f[, .col(.b, 2L)]) / (2 * .d)
    .dy <- (.f[, .col(.b, 3L)] - .f[, .col(.b, 4L)]) / (2 * .d)
    .r <- which(.block == .b)
    .want <- numeric(.ns)
    .want[.r] <- .dy[.row[.r]]
    for (.p in which(lay$pair[2L, ] == .b - 1L)) {
      .q <- which(.block == lay$pair[1L, .p] + 1L)
      .o <- .dy[.pos[cbind(.row[.q], lay$pair[3L, .p] + 1L)]]
      .want[.q] <- .want[.q] + lay$pair[4L, .p] * ifelse(is.na(.o), 0, .o)
    }
    .none <- setdiff(.plain, .row[.r])
    if (!.same(.ds, .want, seq_len(.ns)) || !.same(.dy[.none], 0, .none)) {
      return(FALSE)
    }
  }
  TRUE
}

## The C names in a normalized model, and R's functions that do not work element by element
.rxEvalVecFun <- list(
  Rx_pow = function(x, y) x^y,
  Rx_pow_di = function(x, y) x^y,
  R_pow = function(x, y) x^y,
  R_pow_di = function(x, y) x^y,
  pow = function(x, y) x^y,
  fabs = function(x) abs(x),
  max = function(...) pmax(...),
  min = function(...) pmin(...),
  sum = function(...) Reduce(`+`, list(...)),
  prod = function(...) Reduce(`*`, list(...)),
  `&&` = function(e1, e2) e1 & e2,
  `||` = function(e1, e2) e1 | e2,
  # the derivatives of comparisons and of abs() are smoothed with tanh(10 x): away from the switch, where both sides
  # of an identity mean the same (and sign() has the derivative 1 - tanh(x)^2 = 0 too)
  tanh = function(x) sign(x),
  abs1 = function(x) abs(x),
  dabs = function(x) sign(x),
  dabs1 = function(x) sign(x),
  dabs2 = function(x) 0 * x,
  # a derivative read back, or a loop: not evaluated
  dt = function(...) stop("not evaluated"),
  `while` = function(...) stop("not evaluated")
)

#' Right-hand sides of the d/dt() lines on vectors of states
#'
#' @param st statements of the model, from `.rxSensBlockBranches()`
#' @param state state names
#' @param x matrix of the states' values, one row per state
#' @param branch the branch each `if` and `ifelse()` takes, by its number
#' @param range range of the values the parameters, covariates and times take
#' @return matrix like `x`, or `NULL` when a state has no equation
#' @noRd
.rxEvalDdt <- function(st, state, x, branch, range) {
  .fun <- list2env(.rxEvalVecFun, parent = asNamespace("rxode2"))
  .fun$ifelse <- function(test, yes, no) if (branch[test]) yes else no
  .const <- new.env(parent = emptyenv())
  # functions whose value does not follow the current state: a number of their own while the states move
  for (.f in c(.rxToSEDualVarFunction, "delay", "crossTime", "crossDot", "crossBefore")) {
    assign(
      .f,
      eval(bquote(function(...) .value(paste(.(.f), deparse1(substitute(list(...))))))),
      envir = .fun
    )
  }
  .i <- 3L * nrow(x)
  .value <- function(key) {
    if (is.null(.const[[key]])) {
      .i <<- .i + 1L
      assign(key, .rxSensBlockNum(.i, range), envir = .const)
    }
    .const[[key]]
  }
  .env <- new.env(parent = .fun)
  for (.v in setdiff(all.vars(as.call(c(quote(`{`), st))), state)) {
    # THETA[], ETA[] and the like are vectors
    assign(.v, .value(.v), envir = .env)
  }
  for (.v in intersect(c("THETA", "ETA"), ls(.env))) {
    assign(.v, .rxSensBlockNum(nrow(x) * 5 + match(.v, c("THETA", "ETA")) * 1e4 + seq_len(5000), range), envir = .env)
  }
  for (.k in seq_along(state)) {
    assign(state[.k], x[.k, ], envir = .env)
  }
  .ddt <- new.env(parent = emptyenv())
  .run <- function(s) {
    if (!is.call(s)) {
      return(invisible(NULL))
    }
    .op <- as.character(s[[1L]])[1L]
    if (.op == "{") {
      for (.s in as.list(s)[-1L]) {
        .run(.s)
      }
    } else if (.op == "if") {
      if (branch[s[[2L]]]) {
        .run(s[[3L]])
      } else if (length(s) == 4L) {
        .run(s[[4L]])
      }
    } else if (.op == "while") {
      stop("not evaluated")
    } else if (.op %in% c("=", "<-", "~") && length(s) == 3L) {
      if (is.name(s[[2L]])) {
        # one that cannot be evaluated matters only to an equation that reads it, which then is not finite
        assign(as.character(s[[2L]]), tryCatch(eval(s[[3L]], .env), error = function(e) NULL), envir = .env)
      } else if (.rxIsDdtLhs(s[[2L]])) {
        assign(as.character(s[[2L]][[3L]][[2L]]), eval(s[[3L]], .env), envir = .ddt)
      }
    }
    invisible(NULL)
  }
  for (.s in st) {
    .run(.s)
  }
  if (!all(state %in% ls(.ddt, all.names = TRUE))) {
    return(NULL)
  }
  .n <- ncol(x)
  t(vapply(state, function(s) rep_len(as.numeric(.ddt[[s]]), .n), numeric(.n)))
}
