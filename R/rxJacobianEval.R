.rxJacEvalCache <- new.env(parent = emptyenv())

#' Symbolic ODE-state Jacobian of a model
#'
#' @param mv model variables
#' @return list with `state` (ODE state names), `i`, `j` (row and column of
#'   each entry) and `expr` (the rxode2 expression of each entry), or a
#'   character string explaining why there is no Jacobian
#' @noRd
.rxJacEvalLines <- function(mv) {
  .key <- paste0("lines:", mv$md5["parsed_md5"])
  .ret <- get0(.key, envir = .rxJacEvalCache, inherits = FALSE)
  if (!is.null(.ret)) {
    return(.ret)
  }
  .state <- rxStateOde(mv)
  if (length(.state) == 0L) {
    .ret <- "the model has no ODE states"
  } else {
    .ret <- tryCatch(
      {
        .s <- .rxLoadPrune(mv, FALSE)
        .lines <- .rxJacobian(.s, FALSE)
        .re <- "^df[(]([^)]+)[)]/dy[(]([^)]+)[)]=(.*)$"
        list(
          state = .state,
          i = match(sub(.re, "\\1", .lines), .state),
          j = match(sub(.re, "\\2", .lines), .state),
          expr = sub(.re, "\\3", .lines)
        )
      },
      error = function(e) {
        paste0("the symbolic Jacobian could not be calculated (", conditionMessage(e), ")")
      }
    )
    if (is.list(.ret) && (anyNA(.ret$i) || anyNA(.ret$j))) {
      .ret <- "the symbolic Jacobian does not match the ODE states"
    }
  }
  assign(.key, .ret, envir = .rxJacEvalCache)
  .ret
}

#' Lhs names holding the Jacobian entries
#'
#' @param jac list from `.rxJacEvalLines()`
#' @return character vector of lhs names
#' @noRd
.rxJacEvalLhs <- function(jac) {
  paste0("rx__jac_", jac$i, "_", jac$j, "__")
}

# Functions whose value at a point depends on the solve's history, so a frozen
# single-record solve cannot evaluate them
.rxJacEvalHistoryRe <- paste0(
  "\\b(delay|past|tad|tad0|tafd|tafd0|tlast|tlast0|tfirst|tfirst0|",
  "podo|podo0|dose|dose0|dosenum|transit|lag|lag0|lead|lead0|diff|diff0|",
  "first|last)[(]"
)

#' Compiled model that outputs the Jacobian entries as lhs
#'
#' @param mv model variables
#' @param jac list from `.rxJacEvalLines()`
#' @param frozen when `TRUE` every ODE derivative is zero, so the states stay
#'   at their initial values and the Jacobian is evaluated at those values at
#'   any output time; when `FALSE` the Jacobian lines are added to the full
#'   model so it is evaluated along the solved trajectory
#' @return compiled rxode2 model, or a character string with the reason it
#'   could not be built
#' @noRd
.rxJacEvalCompiled <- function(mv, jac, frozen) {
  .key <- paste0(if (frozen) "frozen:" else "full:", mv$md5["parsed_md5"])
  .ret <- get0(.key, envir = .rxJacEvalCache, inherits = FALSE)
  if (!is.null(.ret)) {
    return(.ret)
  }
  if (frozen && any(grepl(.rxJacEvalHistoryRe, jac$expr))) {
    return(paste(
      "the Jacobian depends on delayed states, dosing history or earlier records;",
      "use rxStiffness() along a solved trajectory"
    ))
  }
  .jacLines <- paste0(.rxJacEvalLhs(jac), "=", jac$expr, ";")
  if (frozen) {
    .txt <- c(
      paste0("d/dt(", jac$state, ")=0;"),
      .jacLines
    )
  } else {
    .txt <- c(mv$model["normModel"], .jacLines)
  }
  .ret <- tryCatch(
    rxode2(paste(.txt, collapse = "\n")),
    error = function(e) {
      paste0("the Jacobian model could not be compiled (", conditionMessage(e), ")")
    }
  )
  if (!is.character(.ret)) {
    assign(.key, .ret, envir = .rxJacEvalCache)
  }
  .ret
}

#' Fill a list of Jacobian matrices from solved output
#'
#' @param solved data frame with the Jacobian lhs columns
#' @param jac list from `.rxJacEvalLines()`
#' @return list of matrices, one per row of `solved`
#' @noRd
.rxJacEvalMatrices <- function(solved, jac) {
  .n <- length(jac$state)
  .lhs <- .rxJacEvalLhs(jac)
  .vals <- as.matrix(as.data.frame(solved)[, .lhs, drop = FALSE])
  lapply(seq_len(nrow(.vals)), function(k) {
    .m <- matrix(0, .n, .n, dimnames = list(jac$state, jac$state))
    .m[cbind(jac$i, jac$j)] <- .vals[k, ]
    .m
  })
}

#' Evaluate the ODE Jacobian of a model at given values
#'
#' Evaluates the symbolic Jacobian `df(state)/dy(state)` of the ODE
#' right-hand side at a parameter set, a state and a time. When no symbolic
#' Jacobian can be evaluated at a point (a model without ODEs, or one whose
#' Jacobian reads delayed states or the dosing history), a message
#' gives the reason and `NULL` is returned.
#'
#' @param model rxode2 model, model function or `rxUi`
#' @param params named parameter (and covariate) values, or a one-row
#'   matrix or data frame; for a model function or `rxUi` the `ini()`
#'   estimates (with zero etas) are the defaults and the parameters it forces
#'   (`rxForcedPars()`) take precedence
#' @param inits named ODE state values; states not given are zero
#' @param time time at which the Jacobian is evaluated
#' @return square matrix with rows the derivatives `d/dt(state)` and columns
#'   the states they are differentiated by, or `NULL` when no Jacobian is
#'   available
#' @author Matthew L. Fidler
#' @family Solver options and performance
#' @export
#' @examples
#' \donttest{
#' one <- function() {
#'   ini({
#'     ka <- 1
#'     cl <- 2
#'     v <- 10
#'   })
#'   model({
#'     d/dt(depot) <- -ka * depot
#'     d/dt(central) <- ka * depot - cl / v * central
#'   })
#' }
#' rxJacobianEval(one)
#' rxJacobianEval(one, params = c(ka = 4), inits = c(depot = 100))
#' }
rxJacobianEval <- function(model, params = NULL, inits = NULL, time = 0) {
  checkmate::assertNumber(time, finite = TRUE)
  .m <- .rxJacEvalModel(model)
  .jac <- .rxJacEvalLines(.m$mv)
  if (is.character(.jac)) {
    message("no Jacobian available: ", .jac)
    return(invisible(NULL))
  }
  .model <- .rxJacEvalCompiled(.m$mv, .jac, TRUE)
  if (is.character(.model)) {
    message("no Jacobian available: ", .model)
    return(invisible(NULL))
  }
  .params <- .rxJacEvalParams(.m, params, .model)
  .inits <- .rxJacEvalInits(.jac, inits)
  .s <- rxSolve(.model, params = .params, events = et(time), inits = .inits, returnType = "data.frame")
  .rxJacEvalMatrices(.s, .jac)[[1]]
}
