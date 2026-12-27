#' Simulate from truncated normal, t and Cauchy distributions
#'
#' Draws inside `[lower, upper]` by the samplers of [rxRmvn()] and [rxRmvt()].
#' The same functions can be used in a model, where they draw for each record;
#' `riTnorm()`, `riTt()` and `riTcauchy()` exist only in a model and draw once
#' for each individual. `rxTnormAr()` and `rxTtAr()` are multivariate, with
#' autoregressive correlation: over the elements of `mean` in R, over the
#' records of a subject in a model.
#'
#' @param mean,location Location of the distribution before truncation.
#' @param sd,scale Scale of the distribution before truncation (the standard
#'   deviation for the normal). With 0 nothing is drawn and the bounds do not
#'   apply: the value is the mean, plus `phi` times the residual before it for
#'   `rxTnormAr()` and `rxTtAr()`.
#' @param df Degrees of freedom.
#' @param lower,upper Bounds; `-Inf`, `Inf` or `NA` does not bound that side.
#' @param phi Autoregressive coefficient of each element on the one before it,
#'   between -1 and 1; their correlation when `sd` is constant. The first is not
#'   used, and 0 starts a new independent block.
#' @param n Number of draws.
#' @param ncores Number of cores.
#' @return A numeric vector of length `n`; for `rxTnormAr()` and `rxTtAr()` a
#'   matrix with `n` rows and one column for each element of `mean`.
#' @details
#' The residual of element `i` before truncation is
#' `e[i] = phi[i] * e[i - 1] + sd[i] * sqrt(1 - phi[i]^2) * z[i]`, as for `ar()`
#' residuals.
#'
#' In a model, `n` and `ncores` are not arguments. In a model function the
#' others can be named and have the same defaults as here.
#' @examples
#' \donttest{
#' rxTnorm(5, 2, lower = 0, n = 10)
#' rxTt(4, lower = 1, upper = 2, n = 10)
#' rxTnormAr(1:3, 2, lower = 0, phi = 0.6, n = 5)
#'
#' rx <- function() {
#'   model({
#'     a <- rxTnorm(lower = 0)
#'     b <- riTt(df = 4, upper = 1)
#'     c <- rxTnormAr(sd = 2, lower = 0, phi = 0.6)
#'   })
#' }
#' rxSolve(rx, et(0:2, id = 1:2))
#' }
#' @export
#' @family Random variables
rxTnorm <- function(mean = 0, sd = 1, lower = -Inf, upper = Inf, n = 1L, ncores = 1L) {
  .rxTruncDraw(0, mean, sd, lower, upper, n, ncores)
}

#' @rdname rxTnorm
#' @export
rxTt <- function(df, mean = 0, sd = 1, lower = -Inf, upper = Inf, n = 1L, ncores = 1L) {
  checkmate::assertNumber(df, lower = .Machine$double.xmin, finite = TRUE)
  .rxTruncDraw(df, mean, sd, lower, upper, n, ncores)
}

#' @rdname rxTnorm
#' @export
rxTcauchy <- function(location = 0, scale = 1, lower = -Inf, upper = Inf, n = 1L, ncores = 1L) {
  .rxTruncDraw(1, location, scale, lower, upper, n, ncores)
}

#' @rdname rxTnorm
#' @export
rxTnormAr <- function(mean = 0, sd = 1, lower = -Inf, upper = Inf, phi, n = 1L, ncores = 1L) {
  .rxTruncDrawAr(0, mean, sd, lower, upper, phi, n, ncores)
}

#' @rdname rxTnorm
#' @export
rxTtAr <- function(df, mean = 0, sd = 1, lower = -Inf, upper = Inf, phi, n = 1L, ncores = 1L) {
  checkmate::assertNumber(df, lower = 1, finite = TRUE)
  .rxTruncDrawAr(df, mean, sd, lower, upper, phi, n, ncores)
}

#' Bounds of a truncated draw with `NA` as unbounded
#'
#' @param lower,upper bounds
#' @return list of the two bounds
#' @noRd
.rxTruncBounds <- function(lower, upper) {
  lower[is.na(lower)] <- -Inf
  upper[is.na(upper)] <- Inf
  if (!all(lower < upper)) {
    stop("'lower' must be below 'upper'", call. = FALSE)
  }
  list(lower = as.double(lower), upper = as.double(upper))
}

#' Independent truncated draws
#'
#' @param df degrees of freedom, 0 for the normal
#' @inheritParams rxTnorm
#' @return numeric vector
#' @noRd
.rxTruncDraw <- function(df, mean, sd, lower, upper, n, ncores) {
  checkmate::assertNumber(mean, finite = TRUE)
  checkmate::assertNumber(sd, lower = 0, finite = TRUE)
  checkmate::assertNumber(lower, na.ok = TRUE)
  checkmate::assertNumber(upper, na.ok = TRUE)
  checkmate::assertCount(n)
  checkmate::assertCount(ncores)
  .b <- .rxTruncBounds(lower, upper)
  if (sd == 0) {
    return(rep(as.double(mean), n))
  }
  .l <- (.b$lower - mean) / sd
  .u <- (.b$upper - mean) / sd
  if (df == 0) {
    .z <- rxRmvn(n, 0, matrix(1), lower = .l, upper = .u, ncores = ncores)
  } else if (df >= 1) {
    .z <- rxRmvt(n, 0, matrix(1), df = df, lower = .l, upper = .u, ncores = ncores)
  } else {
    .z <- .rxTruncQt(df, .l, .u, rxunif(n = n, ncores = ncores))
  }
  mean + sd * as.vector(.z)
}

#' Quantile of a truncated t by its nearer tail
#'
#' @param df degrees of freedom
#' @param l,u bounds
#' @param p uniform draws
#' @return draws
#' @noRd
.rxTruncQt <- function(df, l, u, p) {
  if (l > 0) {
    return(-.rxTruncQt(df, -u, -l, p))
  }
  .pu <- stats::pt(u, df, log.p = TRUE)
  .r <- exp(stats::pt(l, df, log.p = TRUE) - .pu)
  pmin(pmax(stats::qt(.pu + log(.r + (1 - .r) * p), df, log.p = TRUE), l), u)
}

#' Joint truncated draws with autoregressive correlation
#'
#' @inheritParams .rxTruncDraw
#' @param phi correlation with the element before
#' @return matrix with n rows
#' @noRd
.rxTruncDrawAr <- function(df, mean, sd, lower, upper, phi, n, ncores) {
  .d <- length(mean)
  .len <- function(x) length(x) %in% c(1L, .d)
  checkmate::assertNumeric(mean, finite = TRUE, any.missing = FALSE, min.len = 1)
  checkmate::assertNumeric(sd, lower = 0, finite = TRUE, any.missing = FALSE)
  checkmate::assertNumeric(phi, lower = -1, upper = 1, any.missing = FALSE)
  checkmate::assertCount(n)
  checkmate::assertCount(ncores)
  if (!all(vapply(list(sd, lower, upper, phi), .len, logical(1)))) {
    stop("'sd', 'lower', 'upper' and 'phi' must have length 1 or the length of 'mean'", call. = FALSE)
  }
  if (any(abs(phi) == 1)) {
    stop("'phi' must be between -1 and 1", call. = FALSE)
  }
  .b <- .rxTruncBounds(rep_len(lower, .d), rep_len(upper, .d))
  sd <- rep_len(sd, .d)
  phi <- rep_len(phi, .d)
  .ret <- lapply(split(seq_len(.d), cumsum(phi == 0 | seq_len(.d) == 1L)), function(i) {
    # an element with sd = 0 follows from the one before it, without a draw
    .w <- which(sd[i] > 0)
    .k <- i[.w]
    .e <- matrix(0, n, length(i))
    if (length(.k) > 0L) {
      .s <- .rxTruncArCov(sd[i], phi[i])[.w, .w, drop = FALSE]
      .l <- .b$lower[.k] - mean[.k]
      .u <- .b$upper[.k] - mean[.k]
      if (df == 0) {
        .e[, .w] <- rxRmvn(n, rep(0, length(.k)), .s, lower = .l, upper = .u, ncores = ncores)
      } else {
        .e[, .w] <- rxRmvt(n, rep(0, length(.k)), .s, df = df, lower = .l, upper = .u, ncores = ncores)
      }
    }
    for (.j in setdiff(seq_along(i), c(1L, .w))) {
      .e[, .j] <- phi[i[.j]] * .e[, .j - 1L]
    }
    sweep(.e, 2, mean[i], `+`)
  })
  matrix(unlist(.ret, use.names = FALSE), nrow = n)
}

#' Covariance of autoregressive residuals
#'
#' @param sd standard deviations
#' @param phi correlations; the first is not used
#' @return covariance matrix
#' @noRd
.rxTruncArCov <- function(sd, phi) {
  phi[1] <- 0
  .l <- diag(length(sd))
  for (.i in seq_along(sd)[-1]) {
    .l[.i, ] <- phi[.i] * .l[.i - 1L, ]
    .l[.i, .i] <- 1
  }
  tcrossprod(.l %*% diag(sd * sqrt(1 - phi^2), length(sd)))
}
