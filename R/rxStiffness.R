#' Stiffness measures of one Jacobian
#'
#' @param m Jacobian matrix
#' @param zeroTol relative size below which a real part counts as zero
#' @return list with the eigenvalues, the largest and smallest nonzero
#'   absolute real parts and their ratio (all `NA` for a non-finite Jacobian,
#'   such as the output of a failed subject)
#' @noRd
.rxStiffnessOne <- function(m, zeroTol) {
  if (!all(is.finite(m))) {
    return(list(ev = rep(NA_complex_, nrow(m)), max = NA_real_, min = NA_real_, ratio = NA_real_))
  }
  .ev <- as.complex(eigen(m, only.values = TRUE)$values)
  .a <- abs(Re(.ev))
  .max <- max(.a)
  .nz <- .a[.a > 0 & .a >= zeroTol * .max]
  if (.max == 0 || length(.nz) == 0L) {
    return(list(ev = .ev, max = .max, min = .max, ratio = 1))
  }
  .min <- min(.nz)
  list(ev = .ev, max = .max, min = .min, ratio = .max / .min)
}

#' Classify a stiffness ratio
#'
#' @param ratio stiffness ratio
#' @param thresholds named `moderate` and `stiff` thresholds
#' @return character classification
#' @noRd
.rxStiffnessClass <- function(ratio, thresholds) {
  ifelse(
    ratio >= thresholds[["stiff"]],
    "stiff",
    ifelse(ratio >= thresholds[["moderate"]], "moderately stiff", "non-stiff")
  )
}

#' Assess the stiffness of an ODE model along a solved trajectory
#'
#' Solves the model and, at every output time, evaluates the symbolic ODE
#' Jacobian (see [rxJacobianEval()]) and its eigenvalues. The stiffness ratio
#' is `max|Re(lambda)| / min|Re(lambda)|` over the eigenvalues with a nonzero
#' real part, and the fastest time scale is `1 / max|Re(lambda)|`. The largest
#' ratio along the trajectory classifies the model as non-stiff, moderately
#' stiff or stiff; a stiff model is usually solved faster by a stiff method
#' (`"liblsoda"`, `"ros4"`, `"sdirk43"`, ...) than by `"dop853"`. The solve's
#' solver work (`$counts`: solver calls, right-hand side and Jacobian
#' evaluations) is kept. When no symbolic Jacobian can be calculated, a
#' message gives the reason and `NULL` is returned.
#'
#' @inheritParams rxJacobianEval
#' @param events event table (or data) to solve; the Jacobian is evaluated at
#'   each output time
#' @param ... other arguments passed to [rxSolve()], such as `method`; `returnType`
#'   is ignored
#' @param thresholds named stiffness ratios at which a model is
#'   `moderate`ly stiff and `stiff`
#' @param zeroTol eigenvalues whose absolute real part is below `zeroTol`
#'   times the largest one are treated as zero (conserved quantities) and do
#'   not enter the ratio
#' @return `rxStiffness` object: a list with `stiffness` (a data frame with
#'   the time, the largest and smallest nonzero absolute real part `maxRe` and
#'   `minRe`, the `ratio`, the fastest time scale `fastest` and the
#'   classification at each output), `eigen` (complex matrix of eigenvalues,
#'   one row per output), `ratio` (largest ratio), `time` (when it occurs),
#'   `fastest` (shortest time scale), `classification`, `thresholds` and
#'   `counts` (the solve's `$counts`); or `NULL` when no Jacobian is available
#' @author Matthew L. Fidler
#' @family Solver options and performance
#' @export
#' @examples
#' \donttest{
#' tmdd <- function() {
#'   ini({
#'     kel <- 0.1
#'     kon <- 1000
#'     koff <- 0.1
#'     kint <- 0.05
#'     ksyn <- 1
#'     kdeg <- 0.1
#'   })
#'   model({
#'     r(0) <- ksyn / kdeg
#'     d/dt(l) <- -kel * l - kon * l * r + koff * cpx
#'     d/dt(r) <- ksyn - kdeg * r - kon * l * r + koff * cpx
#'     d/dt(cpx) <- kon * l * r - koff * cpx - kint * cpx
#'   })
#' }
#' ev <- et(amt = 100, cmt = "l") |> et(seq(0, 24, by = 0.5))
#' s <- rxStiffness(tmdd, events = ev)
#' s
#' summary(s)
#' }
rxStiffness <- function(
  model,
  events,
  params = NULL,
  inits = NULL,
  ...,
  thresholds = c(moderate = 100, stiff = 1000),
  zeroTol = 1e-10
) {
  checkmate::assertNumeric(thresholds, lower = 1, len = 2, any.missing = FALSE)
  checkmate::assertSubset(
    c("moderate", "stiff"),
    names(thresholds),
    .var.name = "names(thresholds)"
  )
  checkmate::assertNumber(zeroTol, lower = 0, upper = 1)
  .m <- .rxJacEvalModel(model)
  .jac <- .rxJacEvalLines(.m$mv)
  if (is.character(.jac)) {
    message("no Jacobian available: ", .jac)
    return(invisible(NULL))
  }
  .model <- .rxJacEvalCompiled(.m$mv, .jac, FALSE)
  if (is.character(.model)) {
    message("no Jacobian available: ", .model)
    return(invisible(NULL))
  }
  .params <- .rxJacEvalParams(.m, params, .model)
  .args <- list(...)
  .args$returnType <- NULL
  if (is.data.frame(events) && length(.m$forced) > 0L) {
    events <- events[, setdiff(names(events), names(.m$forced)), drop = FALSE]
  }
  .s <- do.call(rxSolve, c(list(.model, params = .params, events = events, inits = inits), .args))
  .counts <- .s$counts
  .df <- as.data.frame(.s)
  .one <- lapply(
    .rxJacEvalMatrices(.df, .jac),
    .rxStiffnessOne,
    zeroTol = zeroTol
  )
  .ev <- do.call(rbind, lapply(.one, function(x) x$ev))
  colnames(.ev) <- NULL
  .st <- data.frame(
    time = .df$time,
    maxRe = vapply(.one, function(x) x$max, numeric(1)),
    minRe = vapply(.one, function(x) x$min, numeric(1)),
    ratio = vapply(.one, function(x) x$ratio, numeric(1))
  )
  for (.c in intersect(c("id", "sim.id"), names(.df))) {
    .st <- cbind(.df[.c], .st)
  }
  .st$fastest <- 1 / .st$maxRe
  .st$classification <- .rxStiffnessClass(.st$ratio, thresholds)
  .w <- which.max(.st$ratio)
  if (length(.w) == 0L) {
    stop("the Jacobian is not finite at any output", call. = FALSE)
  }
  structure(
    list(
      stiffness = .st,
      eigen = .ev,
      ratio = .st$ratio[.w],
      time = .st$time[.w],
      fastest = min(.st$fastest, na.rm = TRUE),
      classification = .st$classification[.w],
      thresholds = thresholds,
      counts = .counts
    ),
    class = "rxStiffness"
  )
}

#' @export
print.rxStiffness <- function(x, ...) {
  cat("ODE stiffness assessment (", nrow(x$stiffness), " outputs)\n", sep = "")
  cat(
    "  maximum stiffness ratio: ",
    format(x$ratio, digits = 4),
    " (time ",
    format(x$time, digits = 4),
    ")\n",
    sep = ""
  )
  cat("  fastest time scale: ", format(x$fastest, digits = 4), "\n", sep = "")
  cat("  classification: ", x$classification, "\n", sep = "")
  invisible(x)
}

#' @export
summary.rxStiffness <- function(object, ...) {
  .q <- function(v) stats::quantile(v, c(0, 0.5, 1), names = FALSE, na.rm = TRUE)
  .tab <- data.frame(
    min = c(.q(object$stiffness$ratio)[1], .q(object$stiffness$fastest)[1]),
    median = c(.q(object$stiffness$ratio)[2], .q(object$stiffness$fastest)[2]),
    max = c(.q(object$stiffness$ratio)[3], .q(object$stiffness$fastest)[3]),
    row.names = c("stiffness ratio", "time scale")
  )
  .cls <- table(factor(
    object$stiffness$classification,
    levels = c("non-stiff", "moderately stiff", "stiff")
  ))
  .rec <- switch(
    object$classification,
    "non-stiff" = "a non-stiff method such as \"dop853\" should do well",
    "moderately stiff" = paste(
      "an automatic stiffness-switching method",
      "such as \"liblsoda\" is a safe choice"
    ),
    "stiff" = "use a stiff method such as \"liblsoda\", \"ros4\" or \"sdirk43\""
  )
  structure(
    list(
      object = object,
      table = .tab,
      outputs = .cls,
      recommendation = .rec,
      counts = object$counts
    ),
    class = "summary.rxStiffness"
  )
}

#' @export
print.summary.rxStiffness <- function(x, ...) {
  print(x$object)
  cat("\n")
  print(x$table, digits = 4)
  cat("\nOutputs by classification:\n")
  print(x$outputs)
  if (!is.null(x$counts)) {
    cat("\nSolver work ($counts):\n")
    print(x$counts)
  }
  cat("\nRecommendation: ", x$recommendation, "\n", sep = "")
  invisible(x)
}
