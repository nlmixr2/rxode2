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
