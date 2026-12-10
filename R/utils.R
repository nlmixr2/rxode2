#' Internal messaging statements
#'
#' @param text Text
#' @param ... Other arguments
#' @param .envir Environment to evaluate in
#' @return Nothing, called for side effects
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
.minfo <- function(text, ..., .envir = parent.frame()) {
  cli::cli_alert_info(gettext(text), ..., .envir = .envir)
}
#' @rdname dot-minfo
#' @export
.malert <- function(text, ..., .envir = parent.frame()) {
  cli::cli_alert(gettext(text), ..., .envir = .envir)
}
#' @rdname dot-minfo
#' @export
.mwarn <- function(text, ..., .envir = parent.frame()) {
  cli::cli_alert_warning(gettext(text), ..., .envir = .envir)
}
#' @rdname dot-minfo
#' @export
.msuccess <- function(text, ..., .envir = parent.frame()) {
  cli::cli_alert_success(gettext(text), ..., .envir = .envir)
}
#' Internal function to tell if the linCmt() is the model variables
#'
#'
#' @return 0 or 1
#' @author Matthew L. Fidler
#' @keywords internal
#' @export
.rxIsLinCmt <- function() {
  .Call(`_rxode2_isLinCmt`)
}
#'  Internal function to generate the model variables for a linCmt() model
#'
#'
#' @param lenState Length of the state
#' @param vars Variables in the model
#' @return Model variables of expanded linCmt model
#' @author Matthew L. Fidler
#' @family Developer API
#' @export
.rxLinCmtGen <- function(lenState, vars) {
  rxGetModel(.Call(
    `_rxode2_linCmtGen`,
    lenState, vars, 1L, FALSE))
}

.normalizePath <- function(path, ...) {
  ifelse(
    .Platform$OS.type == "windows",
    suppressWarnings(utils::shortPathName(normalizePath(path, ...))),
    ifelse(
      regexpr("^[/~]", path) != -1,
      suppressWarnings(normalizePath(path, ...)),
      suppressWarnings(normalizePath(file.path(getwd(), path), ...))
    )
  )
}

#' Use cat when rxode2.verbose is TRUE
#'
#' @param ... Parameters sent to cat
#' @author Matthew L. Fidler
#' @keywords internal
#' @return nothing
#' @export
rxCat <- function(a, ...) {
  ## nocov start
  if (getOption("rxode2.verbose", TRUE)) {
    if (is(a, "rxode2")) {
      message(rxode2::rxNorm(a), appendLF = FALSE)
    } else {
      message(a, ..., appendLF = FALSE)
    }
  }
  ## nocov end
}

#' Cleanup anonymous DLLs by unloading them
#'
#' This cleans up any rxode2 loaded DLLs
#'
#' @param wd What directory should be cleaned; (DEPRECIATED), this no
#'     longer does anything.
#'
#' This unloads all rxode2 anonymous dlls.
#'
#' @return TRUE if successful
#'
#' @author Matthew L. Fidler
#' @export
#' @family Model definition
#' @examples
#' # unloads all model DLLs and empties the rxode2 cache directory
#' if (interactive()) {
#'   rxClean()
#' }
rxClean <- function(wd) {
  if (!missing(wd)) {
    warning("'wd' is depreciated")
  }
  .rxCompileAsyncDiscard() # background builds write into rxTempDir()
  rxUnloadAll()
  unlink(rxTempDir(), recursive = TRUE, force = TRUE)
  suppressMessages(.mkCache(rxTempDir()))
}

#' Defunct setting of sum
#'
#' @param type used to be type of product
#'
#' @return nothing
#'
#' @export
#' @family Solver options and performance
#' @examples
#' # defunct: choose the summation with rxSolve(..., sumType=) instead
#' try(rxSetSum("kahan"))
rxSetSum <- function(type = c("pairwise", "fsum", "kahan", "neumaier", "c")) {
  stop("'rxSetSum' has been moved to rxSolve(...,sum=)", call. = FALSE)
}

#' Defunct setting of product
#'
#' @param type used to be type of product
#' @return nothing
#'
#' @export
#' @family Solver options and performance
#' @examples
#' # defunct: choose the product with rxSolve(..., prodType=) instead
#' try(rxSetProd("logify"))
rxSetProd <- function(type = c("long double", "double", "logify")) {
  stop("'rxSetProd' has been moved to rxSolve(...,sum=)", call. = FALSE)
}

#' Set timing for progress bar
#'
#' @param seconds This sets the number of seconds that need to elapse
#'     before drawing the next segment of the progress bar.  When
#'     this is zero or below this turns off the progress bar.
#'
#' @return nothing, used for side effects
#'
#' @export
#' @author Matthew Fidler
#' @family Solver options and performance
#' @examples
#' # draw a progress bar segment at most every 5 seconds
#' rxSetProgressBar(5)
#' # restore the default of 1 second
#' rxSetProgressBar(1)
rxSetProgressBar <- function(seconds = 1.0) {
  invisible(.Call(`_rxParProgress`, as.double(seconds)))
}


#' Error function
#'
#'
#' @param x vector or real values
#' @return erf of x
#' @author Matthew L. Fidler
#' @examples
#' erf(1.0)
#' @export
#' @family Special functions
erf <- function(x) {
  checkmate::assertNumeric(x)
  .Call(`_rxode2_rxErf`, x, PACKAGE = "rxode2")
}
#' Gammap: normalized lower incomplete gamma function
#'
#' This is the gamma_p from the boost library
#'
#' @param a The numeric 'a' parameter in the normalized lower
#'   incomplete gamma
#'
#' @param z The numeric 'z' parameter in the normalized lower
#'   incomplete gamma
#'
#' @details
#'
#' The gamma p function is given by:
#'
#' gammap = lowergamma(a, z)/gamma(a)
#'
#' @return gammap results
#' @author Matthew L. Fidler
#' @examples
#'
#' gammap(1, 3)
#' gammap(1:3, 3)
#' gammap(1, 1:3)
#' @export
#' @family Special functions
gammap <- function(a, z) {
  .Call(`_gammap`, a, z, PACKAGE = "rxode2")
}

#' Gammaq: normalized upper incomplete gamma function
#'
#' This is the gamma_q from the boost library
#'
#' @param a The numeric 'a' parameter in the normalized upper
#'   incomplete gamma
#'
#' @param z The numeric 'z' parameter in the normalized upper
#'   incomplete gamma
#'
#' @details
#'
#' The gamma q function is given by:
#'
#' gammaq = uppergamma(a, z)/gamma(a)
#'
#' @return gammaq results
#' @author Matthew L. Fidler
#' @examples
#'
#' gammaq(1, 3)
#' gammaq(1:3, 3)
#' gammaq(1, 1:3)
#' @export
#' @family Special functions
gammaq <- function(a, z) {
  .Call(`_gammaq`, a, z, PACKAGE = "rxode2")
}
#' uppergamma:  upper incomplete gamma function
#'
#' This is the tgamma from the boost library
#'
#' @param a The numeric 'a' parameter in the upper
#'   incomplete gamma
#'
#' @param z The numeric 'z' parameter in the upper
#'   incomplete gamma
#'
#' @details
#'
#' The uppergamma function is given by:
#'
#' \eqn{uppergamma(a, z) = \int_{z}^{\infty}t^{a-1}\cdot e^{-t} dt}
#'
#' @return uppergamma results
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' uppergamma(1, 3)
#'
#' uppergamma(1:3, 3)
#'
#' uppergamma(1, 1:3)
#' @export
#' @family Special functions
uppergamma <- function(a, z) {
  .Call(`_uppergamma`, a, z, PACKAGE = "rxode2")
}

#' lowergamma:  upper incomplete gamma function
#'
#' This is the tgamma_lower from the boost library
#'
#' @param a The numeric 'a' parameter in the upper
#'   incomplete gamma
#'
#' @param z The numeric 'z' parameter in the upper
#'   incomplete gamma
#'
#' @details
#'
#' The lowergamma function is given by:
#'
#' \deqn{lowergamma(a, z) = \int_{0}^{z}t^{a-1}\cdot e^{-t} dt}
#'
#' @return lowergamma results
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' lowergamma(1, 3)
#'
#' lowergamma(1:3, 3)
#'
#' lowergamma(1, 1:3)
#' @export
#' @family Special functions
lowergamma <- function(a, z) {
  .Call(`_lowergamma`, a, z, PACKAGE = "rxode2")
}

#' gammapDer:  derivative of gammap
#'
#' This is the gamma_p_derivative from the boost library
#'
#' @param a The numeric 'a' parameter in the upper
#'   incomplete gamma
#'
#' @param z The numeric 'z' parameter in the upper
#'   incomplete gamma
#'
#' @return lowergamma results
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' gammapDer(1:3, 3)
#'
#' gammapDer(1, 1:3)
#' @export
#' @family Special functions
gammapDer <- function(a, z) {
  .Call(`_gammapDer`, a, z, PACKAGE = "rxode2")
}

#' gammaqInv and gammaqInva:  Inverses of normalized gammaq function
#'
#' @param a The numeric 'a' parameter in the upper
#'   incomplete gamma
#'
#' @param x The numeric 'x' parameter in the upper incomplete gamma
#'
#' @param q The numeric 'q' parameter in the upper
#'   incomplete gamma
#'
#' @details
#'
#' With the equation:
#'
#' q = gammaq(a, x)
#'
#' The 'gammaqInv' function returns a value 'x' that satisfies the
#' equation above
#'
#' The 'gammaqInva' function returns a value 'a' that satisfies the
#' equation above
#'
#' NOTE: gammaqInva is slow
#'
#' @return inverse gammaq results
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' gammaqInv(1:3, 0.5)
#'
#' gammaqInv(1, 1:3 / 3)
#'
#' gammaqInv(1:3, 1:3 / 3.1)
#'
#' gammaqInva(1:3, 1:3 / 3.1)
#' @export
#' @family Special functions
gammaqInv <- function(a, q) {
  .Call(`_gammaqInv`, a, q, PACKAGE = "rxode2")
}

#' @rdname gammaqInv
#' @export
gammaqInva <- function(x, q) {
  .Call(`_gammaqInva`, x, q, PACKAGE = "rxode2")
}


#' gammapInv and gammapInva:  Inverses of normalized gammap function
#'
#' @param a The numeric 'a' parameter in the upper
#'   incomplete gamma
#'
#' @param x The numeric 'x' parameter in the upper incomplete gamma
#'
#' @param p The numeric 'p' parameter in the upper incomplete gamma
#'
#' @details
#'
#' With the equation:
#'
#' p = gammap(a, x)
#'
#' The 'gammapInv' function returns a value 'x' that satisfies the
#' equation above
#'
#' The 'gammapInva' function returns a value 'q' that satisfies the
#' equation above
#'
#' NOTE: gammapInva is slow
#'
#' @return inverse gammap results
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' gammapInv(1:3, 0.5)
#'
#' gammapInv(1, 1:3 / 3.1)
#'
#' gammapInv(1:3, 1:3 / 3.1)
#'
#' gammapInva(1:3, 1:3 / 3.1)
#' @export
#' @family Special functions
gammapInv <- function(a, p) {
  .Call(`_gammapInv`, a, p, PACKAGE = "rxode2")
}

#' @rdname gammapInv
#' @export
gammapInva <- function(x, p) {
  .Call(`_gammapInva`, x, p, PACKAGE = "rxode2")
}
#' rxode2 general transformation function
#'
#' @param x value that will be transformed
#' @param lambda lambda value for the transformation
#' @param transform transformation to use (can be integer or string
#'   matching supported transformations)
#' @param low lower bound for the transformation
#' @param high upper bound for the transformation
#' @param inverse boolean if the inverse transformation should be performed
#' @return transformed value
#' @export
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#'
#' logit(0.25)
#'
#' .rxTransform(0.25, transform="logit")
#'
#' expit(-1.09)
#'
#' .rxTransform(-1.09, transform="logit", inverse=TRUE)
#'
.rxTransform <- function(
  x,
  lambda = 1.0,
  low = 0.0,
  high = 1.0,
  transform = c(
    "boxCox",
    "yeoJohnson",
    "untransformed",
    "lnorm",
    "logit",
    "logit + yeoJohnson",
    "probit",
    "probit + yeoJohnson",
    "logit + boxCox",
    "probit + boxCox"
  ),
  inverse = FALSE
) {
  .w <- which(is.na(x))
  if (length(.w) > 0L) {
    .ret <- numeric(length(x))
    .ret[.w] <- NA_real_
    .ret[-.w] <- .rxTransform(x[-.w], lambda, low, high, transform, inverse)
    return(.ret)
  }
  if (is.integer(transform)) {} else {
    transform <- factor(
      match.arg(transform),
      levels = c(
        "boxCox",
        "yeoJohnson",
        "untransformed",
        "lnorm",
        "logit",
        "logit + yeoJohnson",
        "probit",
        "probit + yeoJohnson",
        "logit + boxCox",
        "probit + boxCox"
      )
    )
    transform <- as.integer(transform) - 1L
  }
  if (
    length(lambda) > 1 ||
      length(low) > 1 ||
      length(high) > 1 ||
      length(transform) > 1 ||
      length(inverse) > 1
  ) {
    .df <- data.frame(x = x, lambda = lambda, low = low, high = high, transform = transform, inverse = inverse)
    vapply(
      seq_len(nrow(.df)),
      function(i) {
        .rxTransform(.df$x[i], .df$lambda[i], .df$low[i], .df$high[i], .df$transform[i], .df$inverse[i])
      },
      numeric(1),
      USE.NAMES = FALSE
    )
  } else {
    checkmate::assertNumeric(x, any.missing = FALSE)
    checkmate::assertNumeric(lambda, any.missing = FALSE)
    checkmate::assertNumeric(low, any.missing = FALSE)
    checkmate::assertNumeric(high, any.missing = FALSE)
    checkmate::assertInteger(transform, any.missing = FALSE)
    checkmate::assertLogical(inverse, any.missing = FALSE)
    .Call(`_rxode2_powerD`, x, low, high, lambda, transform, inverse)
  }
}

#' Transform log-Jacobian (powerL) and its lambda gradient (powerDL)
#'
#' Internal test hook; the underlying C functions are only shared through
#' `R_RegisterCCallable()` (consumed by nlmixr2est) and are otherwise
#' unreachable from R.
#'
#' @param x numeric vector on the transformed scale
#' @param lambda transform parameter
#' @param low,high transform bounds
#' @param transform integer transform code (same coding as `.rxTransform`)
#' @param dLambda when `TRUE` return the lambda gradient (`powerDL`) instead
#'   of the log-Jacobian (`powerL`)
#' @return numeric vector
#' @author Matthew L. Fidler
#' @noRd
.rxTransformL <- function(x, lambda = 1.0, low = 0.0, high = 1.0, transform = 2L, dLambda = FALSE) {
  .Call(
    `_rxode2_powerLDL`,
    as.double(x),
    as.double(low),
    as.double(high),
    as.double(lambda),
    as.integer(transform),
    as.integer(dLambda)
  )
}

#' logit and inverse logit (expit) functions
#'
#' @param x Input value(s) in range \[low,high\] to translate -Inf to
#'   Inf
#'
#' @param alpha Infinite value(s) to translate to range of \[low,
#'   high\]
#'
#' @param low Lowest value in the range
#'
#' @param high Highest value in the range
#'
#' @param mean logit-scale mean
#'
#' @param sd logit-scale standard deviation
#'
#' @inheritParams stats::integrate
#'
#' @param ... other parameters passed to `integrate()`
#'
#' @return  values from logit and expit
#'
#' @details
#'
#' logit is given by:
#'
#' logit(x, low, high) = log(x-low) - log(high-x)
#'
#' which equals `-log(1/p-1)` with `p = (x-low)/(high-low)` but keeps
#' precision near the bounds; it is `-Inf` at `x = low`, `Inf` at
#' `x = high` (like `qlogis()`) and `NaN` outside `[low, high]`.
#'
#'  expit is given by:
#'
#' expit(p, low, high) = (high-low)/(1+exp(-alpha)) + low
#'
#' so `expit(-Inf) = low` and `expit(Inf) = high`.
#'
#' The `logitNormInfo()` gives the mean, variance and coefficient of
#' variability on the untransformed scale.
#'
#' @examples
#'
#' logit(0.25)
#'
#' expit(-1.09)
#'
#' logitNormInfo(logit(0.25), sd = 0.1)
#'
#' logitNormInfo(logit(1, 0, 10), sd = 1, low = 0, high = 10)
#'
#' @export
#' @family Special functions
logit <- function(x, low = 0, high = 1) {
  .rxTransform(x, 1.0, low, high, 4L, FALSE)
}
#' @rdname logit
#' @export
expit <- function(alpha, low = 0, high = 1) {
  .rxTransform(alpha, 1.0, low, high, 4L, TRUE)
}

#' Handle arguments for ui functions
#'
#' Note this is an internal function but it is exported in case it is
#' useful.
#'
#' @param char This is the character equivalent of the argument
#' @param f This is the forced equivalent of the argument
#' @param dp This is deparsed expression
#' @return character representing the underlying rxode2 code for the argument
#' @export
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#'
#' .uiArg("1.0", 1.0, "1.0")
.uiArg <- function(char, f, dp) {
  if (!inherits(f, "try-error")) {
    if (is.numeric(f)) {
      return(as.character(f))
    }
    if (is.character(f)) {
      return(f)
    }
  }
  if (length(char) > 1) {
    dp
  } else {
    char
  }
}

#' @rdname logit
#' @export
logitNormInfo <- function(mean = 0, sd = 1, low = 0, high = 1, abs.tol = 1e-6, ...) {
  .fM1 <- function(x) {
    expit(x, low, high) * dnorm(x, mean = mean, sd = sd)
  }
  .m <- integrate(.fM1, -Inf, Inf, abs.tol = abs.tol, ...)$value
  .fV <- function(x) {
    (expit(x, low, high) - .m)^2 * dnorm(x, mean = mean, sd = sd)
  }
  .v <- integrate(.fV, -Inf, Inf, abs.tol = abs.tol, ...)$value
  c(mean = .m, var = .v, cv = sqrt(.v) / .m)
}

#' probit and inverse probit functions
#'
#' @inheritParams logit
#' @return values from probit, probitInv and probitNormInfo
#' @examples
#'
#' probit(0.25)
#'
#' probitInv(-0.674)
#'
#' probitNormInfo(probit(0.25), sd = 0.1)
#'
#' probitNormInfo(probit(1, 0, 10), sd = 1, low = 0, high = 10)
#' @export
#' @family Special functions
probit <- function(x, low = 0, high = 1) {
  .rxTransform(x, 1.0, low, high, 6L, FALSE)
}

#' @rdname probit
#' @export
probitInv <- function(x, low = 0, high = 1) {
  .rxTransform(x, 1.0, low, high, 6L, TRUE)
}


#' @rdname logit
#' @export
probitNormInfo <- function(mean = 0, sd = 1, low = 0, high = 1, abs.tol = 1e-6, ...) {
  .fM1 <- function(x) probitInv(x, low, high) * dnorm(x, mean = mean, sd = sd)
  .m <- integrate(.fM1, -Inf, Inf, abs.tol = abs.tol, ...)$value
  .fV <- function(x) (probitInv(x, low, high) - .m)^2 * dnorm(x, mean = mean, sd = sd)
  .v <- integrate(.fV, -Inf, Inf, abs.tol = abs.tol, ...)$value
  c(mean = .m, var = .v, cv = sqrt(.v) / .m)
}

#' boxCox/yeoJohnson and inverse boxCox/yeoJohnson functions
#'
#' @param x input value(s) to transform
#' @param lambda lambda value for the transformation
#' @return values from boxCox and boxCoxInv
#' @export
#' @examples
#'
#' boxCox(10, 0.5)
#'
#' boxCoxInv(4.32, 0.5)
#'
#' yeoJohnson(10, 0.5)
#'
#' yeoJohnsonInv(4.32, 0.5)
#'
#' @family Special functions
boxCox <- function(x, lambda = 1.0) {
  checkmate::assertNumeric(x, lower = 0.0, any.missing = FALSE)
  .rxTransform(x, lambda, low = 0.0, high = 1.0, 0L, FALSE)
}
#' @rdname boxCox
#' @export
boxCoxInv <- function(x, lambda = 1.0) {
  .rxTransform(x, lambda, low = 0.0, high = 1.0, 0L, TRUE)
}
#' @rdname boxCox
#' @export
yeoJohnson <- function(x, lambda = 1.0) {
  .rxTransform(x, lambda, low = 0.0, high = 1.0, 1L, FALSE)
}
#' @rdname boxCox
#' @export
yeoJohnsonInv <- function(x, lambda = 1.0) {
  .rxTransform(x, lambda, low = 0.0, high = 1.0, 1L, TRUE)
}
#' Get/Set the number of threads that rxode2 uses
#'
#' @param threads NULL (default) rereads environment variables
#'   specified by OpenMP (`OMP_THREAD_LIMIT`).  If they are not
#'   specified, this determines based the logical cores available. 0
#'   means to use all logical CPU threads available. Otherwise a number >= 1
#'
#' @param percent If provided it should be a number between 2 and
#'   100; the percentage of logical CPUs to use. By default on
#'   startup, 50 percent.
#'
#' @param throttle 2 (default) means that, roughly speaking, a
#'   single thread will be used when number subjects solved for is <=2, 2 threads when
#'   the number of all points is <=4, etc. The throttle is to speed up small data
#'   tasks (especially when repeated many times) by not incurring the
#'   overhead of managing multiple threads.
#'
#'   The throttle will also suppress sorting which ID will be solved first
#'   when there are (nsubject solved)*throttle <= nthreads.  In
#'   `rxode2` this sorting occurs to minimize the time for waiting for
#'   another thread to finish. If the last item solved is has a long
#'   solving time, all the other solving have to wait for that last
#'   costly solving to occur. If the items which are likely to take
#'   more time are solved first, this wait is less likely to have an
#'   impact on the overall solving time.
#'
#'   rxode2 itself solves the ids in data order; the sort is reached
#'   through a C interface that resorts them by the total time each id has
#'   spent solving so far (largest first).  This allows packages like
#'   nlmixr2 to sort by solving time between iterations of a fit.
#'
#'   Overall the the number of threads is throttled (restricted) for
#'   small tasks and sorting for ids are suppressed.
#'
#' @param verbose Display the value of relevant OpenMP settings
#' @return number of threads that rxode2 uses
#' @export
#' @family Solver options and performance
#' @examples
#' getRxThreads()
#' .old <- getRxThreads()
#' setRxThreads(1) # solve single threaded
#' getRxThreads()
#' setRxThreads(.old) # restore
getRxThreads <- function(verbose = FALSE) {
  .Call(`getRxThreads_R`, verbose)
}

#' @rdname getRxThreads
#' @export
setRxThreads <- function(threads = NULL, percent = NULL, throttle = NULL) {
  if (!missing(percent)) {
    if (!missing(threads)) {
      stop("provide either threads= or percent= but not both")
    }
    if (length(percent) != 1) {
      stop("percent= is provided but is length ", length(percent))
    }
    percent <- as.integer(percent)
    if (is.na(percent) || percent < 2L || percent > 100L) {
      stop("percent==", percent, " but should be a number between 2 and 100")
    }
    invisible(.Call(`setRxthreads`, percent, TRUE, as.integer(throttle)))
  } else {
    invisible(.Call(`setRxthreads`, as.integer(threads), FALSE, as.integer(throttle)))
  }
}

#' @rdname getRxThreads
#' @export
rxCores <- getRxThreads

.rxUnloadAllEnv <- new.env(parent = emptyenv())
.rxUnloadAllEnv$reallyUnload <- TRUE

#' Unloads all rxode2 compiled DLLs
#'
#' @param set If specified and `TRUE`, unloads all rxode2 dlls.  If
#'   specified and `FALSE`, block a simple `rxUnloadAll()` will not
#'   actually unload all dlls (helps with CRAN ASAN check)
#'
#' @return boolean telling if `rxUnloadAll()` completed the unloading procedure
#'
#' @examples
#'
#' # print(rxUnloadAll())
#' @export
#'
#' @family Model definition
rxUnloadAll <- function(set = TRUE) {
  if (missing(set) && !.rxUnloadAllEnv$reallyUnload) {
    return(invisible(FALSE))
  }
  if (!missing(set) && isTRUE(set)) {
    .rxUnloadAllEnv$reallyUnload <- TRUE
  }
  if (.rxUnloadAllEnv$reallyUnload && isTRUE(set)) {
    #try(rxUnloadAll_(), silent = TRUE)
  } else if (isTRUE(set)) {
    return(invisible(FALSE))
  } else if (isFALSE(set)) {
    .rxUnloadAllEnv$reallyUnload <- FALSE
    return(invisible(FALSE))
  }
  # First slice down on the keep
  .nKeep <- getOption("rxode2.dontUnload", 10)
  if (checkmate::testIntegerish(.nKeep, lower = 0, len = 1)) {
    .nKeep <- as.integer(.nKeep)
  } else {
    .nKeep <- 10L
  }
  .nKeep <- as.integer(.nKeep)
  .rxLastModels <- .rxState$lastModels
  if (.nKeep <= 0L) {
    .rxLastModels <- NULL
  } else if (length(.rxLastModels) < .nKeep) {
    .rxLastModels <- .rxLastModels[!is.na(.rxLastModels)]
    .rxLastModels <- .rxLastModels[seq_len(.nKeep)]
    .rxState$lastModels <- .rxLastModels
  }
  .ret <- try(rxUnloadAll_(), silent = TRUE)
  # Now Look for orphan rxode2 DLLs
  .loadedDLLs <- getLoadedDLLs()
  .checkOrphans <- getOption("rxode2.checkOrphans", 75)
  if (length(.loadedDLLs) >= .checkOrphans) {
    .orphans <- character(0)
    .n <- 0L
    for (i in seq_along(.loadedDLLs)) {
      .dll <- .loadedDLLs[[i]]
      .name <- .dll[["name"]]
      .path <- .dll[["path"]]
      .mv <- paste0(.name, "_model_vars")

      .mv <- try(eval(str2lang(paste0(".", "Call(", deparse1(.mv), ")")), envir = globalenv()), silent = TRUE)
      if (!inherits(.mv, "try-error")) {
        # This is a rxode2 DLL
        .md5 <- .mv$md5["parsed_md5"]
        if (.rxShouldUnload(.md5)) {
          .n <- .n + 1L
          # These are orphan models that should be unloaded
          # unload, after dropping its band (rxSetModelBand())
          .rxBandDropDll(.path)
          dyn.unload(.path)
          # and remove information
          .info <- .rxGetModelInfoFromDll(.path)
          for (i in .info) {
            .t <- try(exists(i, envir = .rxModels), silent = TRUE)
            if (isTRUE(.t)) {
              rm(list = i, envir = .rxModels)
            } else if (inherits(.t, "try-error")) {
              try(rm(list = i, envir = .rxModels), silent = TRUE)
            }
          }
        } else {
          # This is a model for consideration later
          .orphans <- c(.orphans, .path)
        }
      }
    }
    .nKeep <- .nKeep - .n
    if (length(.orphans) > .nKeep && .nKeep >= 0L) {
      # If there are more orphans than the number of models to keep,
      # then we will remove the last nKeep orphans
      .orphans <- .orphans[-seq_len(.nKeep)]

      for (o in .orphans) {
        # Remove the orphan DLLs, after dropping their bands (rxSetModelBand())
        .rxBandDropDll(o)
        dyn.unload(o)
        # and remove information
        .info <- .rxGetModelInfoFromDll(.path)
        for (i in .info) {
          .t <- try(exists(i, envir = .rxModels), silent = TRUE)
          if (isTRUE(.t)) {
            rm(list = i, envir = .rxModels)
          } else if (inherits(.t, "try-error")) {
            try(rm(list = i, envir = .rxModels), silent = TRUE)
          }
        }
      }
    }
  }
  invisible(TRUE)
}
#' With one sink, then release
#'
#' @param file the path to the file sink while running the `code`
#'
#' @param code The code to run during the sink
#'
#' @return Will return the results of the `code` section
#'
#' @details
#'
#' `.rxWithSink` captures output from `cat`
#'
#' `.rxWithSinkBoth` captures output from `cat` and `message`
#'
#' @export
#'
#' @keywords internal
#'
#' @author Matthew Fidler
#'
#' @examples
#'
#' t <- tempfile()
#' .rxWithSink(t, cat("message\n"))
#' cat("cat2\n") # now you can see the cat2
#' lines <- readLines(t)
#' unlink(t)
.rxWithSink <- function(file, code) {
  sink(file) # nolint
  on.exit(sink()) # nolint
  force(code)
}

#' @rdname dot-rxWithSink
#' @export
.rxWithSinkBoth <- function(file, code) {
  zz <- file(file, open = "wt")
  sink(zz) # nolint
  sink(zz, type = "message") # nolint
  on.exit({
    sink() # nolint
    sink(type = "message") # nolint
    close(zz)
  })
  force(code)
}


#' Temporarily set options then restore them while running code
#'
#' @param ops list of options that will be temporarily set for the
#'   `code`
#'
#' @inheritParams .rxWithSink
#'
#' @return value of code
#'
#' @family Developer API
#' @export
#' @examples
#'
#' .rxWithOptions(list(digits = 21), {
#'   print(pi)
#' })
#'
#' print(pi)
.rxWithOptions <- function(ops, code) {
  .old <- options() # nolint
  do.call(options, as.list(ops)) # nolint
  on.exit({
    options(.old) # nolint
  })
  force(code)
}


#' Temporarily set options then restore them while running code
#'
#' @param wd working directory to temporarily set the system to while
#'   evaluating the code
#'
#' @return value of code
#'
#' @inheritParams .rxWithSink
#'
#' @family Developer API
#' @export
#' @examples
#'
#' .rxWithWd(tempdir(), {
#'   getwd()
#' })
#'
#' getwd()
.rxWithWd <- function(wd, code) {
  .old <- getwd() # nolint
  on.exit({
    setwd(.old) # nolint
  })
  setwd(wd) # nolint
  force(code)
}

.qassert <- function(x, rules, .var.name = checkmate::vname(x)) {
  .val <- try(checkmate::qassert(x, rules, .var.name = .var.name), silent = TRUE)
  if (inherits(.val, "try-error")) {
    return(attr(.val, "condition")$message)
  }
  ""
}

use.utf <- function() {
  opt <- getOption("cli.unicode", NULL)
  if (!is.null(opt)) {
    isTRUE(opt)
  } else {
    l10n_info()$`UTF-8` && !is.latex()
  }
}

is.latex <- function() {
  if (!("knitr" %in% loadedNamespaces())) {
    return(FALSE)
  }
  get("is_latex_output", asNamespace("knitr"))()
}


.nsToLoad <- function() {
  vapply(
    rxode2parseGetPackagesToLoad(),
    function(pkg) {
      requireNamespace(pkg, quietly = TRUE)
    },
    logical(1)
  )
}

#' Check if a language object matches a template language object
#'
#' \itemize{
#'   \item{If \code{template == str2lang(".")}, it will match anything.}
#'   \item{If \code{template == str2lang(".name")}, it will match any name.}
#'   \item{If \code{template == str2lang(".call()")}, it will match any call.}
#' }
#'
#' @param x The object to check
#' @param template The template object it should match
#' @return TRUE if it matches, FALSE, otherwise
#' @keywords Internal
#' @examples
#' .matchesLangTemplate(str2lang("d/dt(foo)"), str2lang("d/dt(.name)"))
#' .matchesLangTemplate(str2lang("d/dt(foo)"), str2lang("d/foo(.name)"))
#' .matchesLangTemplate(str2lang("d/dt(foo)"), str2lang("d/."))
#' @family Developer API
#' @export
.matchesLangTemplate <- function(x, template) {
  if (identical(template, as.name("."))) {
    ret <- TRUE
  } else if (is.name(x) && identical(template, as.name(".name"))) {
    ret <- TRUE
  } else if (is.call(x) && identical(template, str2lang(".call()"))) {
    ret <- TRUE
  } else {
    # A more specific match is needed
    ret <- all(class(x) == class(template))
    if (ret) {
      if (length(x) == length(template)) {
        if (length(x) > 1) {
          for (idx in seq_along(x)) {
            ret <- ret && .matchesLangTemplate(x[[idx]], template[[idx]])
          }
        } else if (is.name(x)) {
          # Check for a value if the name is not ".name"
          ret <- x == template
        } else {
          # Require identical for one-length calls (e.g. `linCmt()`), numeric,
          # character, etc.
          ret <- identical(x, template)
        }
      } else {
        ret <- FALSE
      }
    }
  }
  ret
}
#' Print out a table in the documentation
#'
#' @param table data frame
#' @param caption a character vector representing the caption for the latex table
#' @return based on the `knitr` context:
#' - output a `kableExtra::kbl` for `latex` output
#' - output a `DT::datatable` for html output
#' - otherwise output a `knitr::kable`
#' @keywords internal
#' @export
#' @author Matthew L. Fidler
#' @examples
#' .rxDocTable(rxReservedKeywords)
.rxDocTable <- function(table, caption = "none") {
  rxReq("knitr")
  if (knitr::is_latex_output()) {
    rxReq("kableExtra")
    kableExtra::kbl(table, longtable = TRUE, booktabs = TRUE, caption = caption) |>
      kableExtra::kable_styling(latex_options = c("repeat_header", "striped", "hold_position"))
  } else if (knitr::is_html_output(excludes = "gfm")) {
    rxReq("DT")
    DT::datatable(table, rownames = FALSE, filter = "top", options = list(pageLength = 5, scrollX = TRUE))
  } else {
    knitr::kable(table)
  }
}

#' Calculate expected confidence bands or prediction intreval with normal or t sampling distribution
#'
#' The generic function `meanProbs` produces expected confidence bands
#' under either the t distribution or the normal sampling
#' distribution. This uses `qnorm()` or `qt()` with the mean and
#' standard deviation.
#'
#' For a single probability, p, it uses either:
#'
#' mean + qt(p, df=n)*sd/sqrt(n)
#'
#' or
#'
#' mean + qnorm(p)*sd/sqrt(n)
#'
#' The smallest observation corresponds to a probability of 0 and the
#' largest to a probability of 1 and the mean corresponds to 0.5.
#'
#' The mean and standard deviation of the sample is calculated based
#' on Welford's method for a single pass.
#'
#' This is meant to perform in the same way as `quantile()` so it can
#' be a drop in replacement for code using `quantile()` but using
#' distributional assumptions.
#'
#' @param x numeric vector whose mean and probability based confidence
#'   values are wanted, NA and NaN values are not allowed in numeric
#'   vectors unless 'na.rm' is 'TRUE'.
#' @param probs numeric vector of probabilities with values in the
#'   interval from 0 to 1 .
#' @param na.rm logical; if true, any NA and NaN's are removed from
#'   `x` before the quantiles are computed.
#' @param names logical; if true, the result has a names attribute.
#' @param useT logical; if true, use the t-distribution to calculate
#'   the confidence-based estimates. If false use the normal
#'   distribution to calculate the confidence based estimates.
#' @param onlyProbs logical; if true, only return the probability
#'   based confidence interval estimates, otherwise return
#' @param pred logical; if true use the prediction interval instead of
#'   the confidence interval
#' @param n integer/integerish; this is the n used to calculate the
#'   prediction or confidence interval.  When `n=0` (default) use the
#'   number of non-`NA` observations.
#' @param ... Arguments passed to default method, allows many
#'   different methods to be applied.
#' @return By default the return has the probabilities as names (if
#'   named) with the points where the expected distribution are
#'   located given the sampling mean and standard deviation. If
#'   `onlyProbs=FALSE` then it would prepend mean, variance, standard
#'   deviation, minimum, maximum and number of non-NA observations.
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' quantile(x<- rnorm(1001))
#' meanProbs(x)
#'
#' # Can get some extra statistics if you request onlyProbs=FALSE
#' meanProbs(x, onlyProbs=FALSE)
#'
#' x[2] <- NA_real_
#'
#' meanProbs(x, onlyProbs=FALSE)
#'
#' quantile(x<- rnorm(42))
#'
#' meanProbs(x)
#'
#' meanProbs(x, useT=FALSE)
#'
#' @family Random variables
meanProbs <- function(x, ...) {
  UseMethod("meanProbs")
}

#' @rdname meanProbs
#' @export
meanProbs.default <- function(
  x,
  probs = seq(0, 1, 0.25),
  na.rm = FALSE,
  names = TRUE,
  useT = TRUE,
  onlyProbs = TRUE,
  pred = FALSE,
  n = 0L,
  ...
) {
  checkmate::assertNumeric(x)
  checkmate::assertNumeric(probs, min.len = 1, any.missing = FALSE, lower = 0.0, upper = 1.0)
  checkmate::assertLogical(na.rm, any.missing = FALSE, len = 1)
  checkmate::assertLogical(names, any.missing = FALSE, len = 1)
  checkmate::assertLogical(useT, any.missing = FALSE, len = 1)
  checkmate::assertLogical(onlyProbs, any.missing = FALSE, len = 1)
  checkmate::assertLogical(pred, any.missing = FALSE, len = 1)
  checkmate::assertIntegerish(n, min.len = 1, max.len = 1, any.missing = FALSE, lower = 0)
  n <- as.integer(n)
  .ret <- .Call(`_rxode2_meanProbs_`, x, probs, na.rm, useT, pred, n)
  .names <- NULL
  if (names) {
    .names <- paste0(probs * 100, "%")
  }
  if (onlyProbs) {
    .ret <- .ret[-1L:-6L]
    if (names) {
      names(.ret) <- .names
    }
  } else if (names) {
    names(.ret) <- c("mean", "var", "sd", "min", "max", "n", .names)
  }
  .ret
}

#' Calculate expected confidence bands with binomial sampling distribution
#'
#' This is meant to perform in the same way as `quantile()` so it can
#' be a drop in replacement for code using `quantile()` but using
#' distributional assumptions.
#'
#' It is used for confidence intervals with rxode2 solved objects using
#' `confint(mean="binom")`
#'
#' @param x numeric vector whose mean and probability based confidence
#'   values are wanted, NA and NaN values are not allowed in numeric
#'   vectors unless `na.rm` is `TRUE`.
#'
#' @param probs numeric vector of probabilities with values in the
#'   interval 0 to 1, inclusive. When 0, it represents the maximum
#'   observed, when 1, it represents the maximum observed. When 0.5 it
#'   represents the expected probability (mean).
#'
#' @param na.rm logical; if true, any NA and NaN's are removed from
#'   `x` before the quantiles are computed.
#'
#' @param names logical; if true, the result has a names attribute.
#'
#' @param onlyProbs logical; if true, only return the probability
#'   based confidence interval/prediction interval estimates,
#'   otherwise return extra statistics.
#'
#' @param n integer/integerish; this is the n used to calculate the
#'   prediction or confidence interval.  When `n=0` (default) use the
#'   number of non-`NA` observations.  When calculating the prediction
#'   interval, this represents the number of observations used in the
#'   input ("true") distribution.
#'
#' @param pred Use a prediction interval instead of a confidence
#'   interval.  By default this is `FALSE`.
#'
#' @param m integer.  When using the prediction interval this
#'   represents the number of samples that will be observed in the
#'   future for the prediction interval.
#'
#' @param piMethod gives the prediction interval method (currently only lim) from Lu 2020
#'
#' @param M number of simulations to run for the LIM PI.
#'
#' @param tol tolerance of root finding in the LIM prediction interval
#'
#' @param ciMethod gives the method for calculating the confidence
#'   interval.
#'
#'  Can be:
#'
#'  - "argestiCoull" or "ac" -- Agresti-Coull method. For a 95\% confidence
#'     interval, this method does not use the concept   of "adding 2
#'     successes and 2 failures," but rather uses the formulas explicitly
#'     described in the following link:
#'
#' https://en.wikipedia.org/wiki/Binomial_proportion_confidence_interval#Agresti-Coull_Interval.
#'
#'   - "wilson" -- Wilson Method
#'
#'   - "wilsonCorrect" or "wc" -- Wilson method with continuity correction
#'
#'   - "wald" -- Wald confidence interval or standard z approximation.
#'
#' @param ... Arguments passed to default method, allows many
#'   different methods to be applied.
#'
#' @return By default the return has the probabilities as names (if
#'   named) with the points where the expected distribution are
#'   located given the sampling mean and standard deviation. If
#'   `onlyProbs=FALSE` then it would prepend mean, variance, standard
#'   deviation, minimum, maximum and number of non-NA observations.
#'
#' @export
#' @author Matthew L. Fidler
#' @references
#'
#' - Newcombe, R. G. (1998). "Two-sided confidence intervals for the single
#'   proportion: comparison of seven methods". Statistics
#'   in Medicine. 17 (8):
#'   857-872. doi:10.1002/(SICI)1097-0258(19980430)17:8<857::AID-SIM777>3.0.CO;2-E. PMID
#'   9595616.
#'
#' - Hezhi Lu, Hua Jin,
#'   A new prediction interval for binomial random variable based on inferential models,
#'   Journal of Statistical Planning and Inference,
#'   Volume 205,
#'   2020,
#'   Pages 156-174,
#'   ISSN 0378-3758,
#'   https://doi.org/10.1016/j.jspi.2019.07.001.
#' @examples
#'
#' x<- rbinom(7001, p=0.375, size=1)
#' binomProbs(x)
#'
#' # you can also use the prediction interval
#' \donttest{
#' binomProbs(x, pred=TRUE)
#' }
#'
#' # Can get some extra statistics if you request onlyProbs=FALSE
#' binomProbs(x, onlyProbs=FALSE)
#'
#' x[2] <- NA_real_
#'
#' binomProbs(x, onlyProbs=FALSE)
#'
#' binomProbs(x, na.rm=TRUE)
#'
#' @family Random variables
binomProbs <- function(x, ...) {
  UseMethod("binomProbs")
}

#' @rdname binomProbs
#' @export
binomProbs.default <- function(
  x,
  probs = c(0.025, 0.05, 0.5, 0.95, 0.975),
  na.rm = FALSE,
  names = TRUE,
  onlyProbs = TRUE,
  n = 0L,
  m = 0L,
  pred = FALSE,
  piMethod = "lim",
  M = 500000,
  tol = .Machine$double.eps^0.25,
  ciMethod = c("wilson", "wilsonCorrect", "agrestiCoull", "wald", "wc", "ac"),
  ...
) {
  checkmate::assertNumeric(x, min.len = 1, lower = 0.0, upper = 1.0)
  x <- as.double(x)
  checkmate::assertIntegerish(n, min.len = 1, lower = 0, any.missing = FALSE)
  n <- as.integer(n)
  checkmate::assertIntegerish(m, min.len = 1, lower = 0, any.missing = FALSE)
  m <- as.integer(m)
  checkmate::assertNumeric(probs, min.len = 1, any.missing = FALSE, lower = 0.0, upper = 1.0)
  checkmate::assertLogical(na.rm, any.missing = FALSE, len = 1)
  checkmate::assertLogical(names, any.missing = FALSE, len = 1)
  checkmate::assertLogical(onlyProbs, any.missing = FALSE, len = 1)
  if (pred) {
    .m <- mean(x, na.rm = na.rm)
    if (is.na(.m)) {
      .ret <- stats::quantile(NULL, probs = probs)
      if (!onlyProbs) {
        .ret <- c("mean" = NA_real_, "var" = NA_real_, "sd" = NA_real_, "n" = NA_real_, .ret)
      }
    } else {
      .nC <- sum(!is.na(x))
      if (n == 0L) {
        n <- as.integer(.nC)
      }
      if (m == 0L) {
        m <- as.integer(.nC)
      }
      .Y <- round(.nC * .m) # number of successes
      .ret <- stats::quantile(.Call(`_rxode2_binomProbsPredVec_`, n, m, .Y, M, TRUE, tol), probs = probs)
      if (!onlyProbs) {
        .ret <- c("mean" = .m, "var" = .m * (1.0 - .m), "sd" = sqrt(.m * (1.0 - .m)), "n" = .nC, .ret)
      }
    }
    if (!names) {
      names(.ret) <- NULL
    }
    .ret
  } else {
    ciMethod <- match.arg(ciMethod)
    ciMethod <- setNames(
      c("wilson" = 1L, "wilsonCorrect" = 0L, "agrestiCoull" = 3L, "wald" = 2L, "ac" = 3L, "wc" = 0L)[ciMethod],
      NULL
    )
    .ret <- .Call(`_rxode2_binomProbs_`, x, probs, na.rm, n, ciMethod)
    .names <- NULL
    if (names) {
      .names <- paste0(probs * 100, "%")
    }
    if (onlyProbs) {
      .ret <- .ret[-1L:-4L]
      if (names) {
        names(.ret) <- .names
      }
    } else if (names) {
      names(.ret) <- c("mean", "var", "sd", "n", .names)
    }
    .ret
  }
}


#' Convert a factor/char to an id
#'
#' @param a value to convert to an id
#' @return id factor
#' @export
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#' .convertId("a")
.convertId <- function(a) {
  .Call(`_rxode2_convertId_`, a)
}

#' Get the internal breakdown of an evid
#'
#' @param i evid to breakdown
#' @return named evid integer vector
#' @export
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#'
#' .getWh(1001)
#' .getWh(10401)
#'
.getWh <- function(i) {
  checkmate::assertIntegerish(i, len = 1, any.missing = FALSE)
  .Call(`_rxode2_getWh`, as.integer(i))
}

#' This converts NONMEM-style EVIDs to classic RxODE events
#'
#' @param cmt compartment flag
#' @param amt dose amount
#' @param rate dose rate
#' @param dur dose duration
#' @param ii inter-dose interval
#' @param evid event id
#' @param ss steady state
#' @return classic evids, excluding evids that are added (you need to
#'   add them manually) or simply use etTran.  This is mostly for
#'   testing and really shouldn't be used directly.
#' @family Developer API
#' @export
#' @author Matthew L. Fidler
#' @examples
#' .toClassicEvid(cmt=10, amt=3, evid=1)
#' .toClassicEvid(cmt=10, amt=3, rate=2, evid=1)
#' .toClassicEvid(cmt=10, amt=3, rate=-1, evid=1)
#' .toClassicEvid(cmt=10, amt=3, rate=-2, evid=1)
#' .toClassicEvid(cmt=10, amt=3, dur=2, evid=1)
#' .toClassicEvid(cmt=304, amt=3, dur=2, evid=1)
#' .toClassicEvid(cmt=7, amt=0, rate=2, evid=1, ss=1)
#' .toClassicEvid(cmt=-10, amt=3, evid=1)
#' .toClassicEvid(cmt=10, amt=3, evid=5)
#' .toClassicEvid(cmt=6, amt=3, evid=6)
#' .toClassicEvid(cmt=6, amt=3, evid=7)
#' .toClassicEvid(evid=2)
#' .toClassicEvid(evid=4)
.toClassicEvid <- function(cmt = 1L, amt = 0.0, rate = 0.0, dur = 0.0, ii = 0.0, evid = 0L, ss = 0.0) {
  .w <- which(is.na(cmt))
  if (length(.w) > 0) {
    cmt[.w] <- 1
  }
  checkmate::assertIntegerish(cmt)
  checkmate::assertIntegerish(evid, any.missing = FALSE)
  checkmate::assertNumeric(amt)
  checkmate::assertNumeric(dur, any.missing = FALSE)
  checkmate::assertNumeric(ii)
  checkmate::assertNumeric(ss)
  .df <- data.frame(
    cmt = as.integer(cmt),
    evid = as.integer(evid),
    amt = as.double(amt),
    rate = as.double(rate),
    dur = as.double(dur),
    ii = as.double(ii),
    ss = as.double(ss)
  )
  .Call(`_rxode2_getClassicEvid`, .df$cmt, .df$amt, .df$rate, .df$dur, .df$ii, .df$evid, .df$ss)
}

.rxDerivedReg <- rex::rex(
  start,
  or(
    group(or("V", "Q", "VP", "VT", "CLD"), number),
    "KA",
    "VP",
    "VT",
    "CLD",
    "V",
    "VC",
    "CL",
    "VSS",
    "K",
    "KE",
    "KEL",
    "Q",
    "VT",
    group("K", number, number),
    "AOB",
    "ALPHA",
    "BETA",
    "GAMMA",
    "A",
    "B",
    "C"
  ),
  end
)


#' Calculate derived parameters for the 1-, 2-, and 3- compartment
#' linear models.
#'
#' This calculates the derived parameters based on what is provided
#' in a data frame or arguments
#'
#' @param ... The input can be:
#'
#'
#'  * A data frame with PK parameters in it; This should ideally
#'  be a data frame with one pk parameter per row since it will
#'  output a data frame with one PK parameter per row.
#'
#'  * PK parameters as either a vector or a scalar
#'
#'
#' @param verbose boolean that when TRUE provides a message about the detected pk parameters
#'   and the detected compartmental model.  By default this is `FALSE`.
#'
#' @param digits represents the number of significant digits for the
#'   output; If the number is zero or below (default), do not round.
#'
#' @return Return a data.frame of derived PK parameters for a 1-, 2-,
#'   or 3-compartment linear model given provided clearances and
#'   volumes based on the inferred model type.
#'
#' The model parameters that will be provided in the data frame are:
#'
#' * `vc`: Central Volume (for 1-, 2- and 3-
#'   compartment models)
#'
#' * `kel`: First-order elimination rate (for 1-, 2-, and
#'   3-compartment models)
#'
#' * `k12`: First-order rate of transfer from central to
#'   first peripheral compartment; (for 2- and 3-compartment models)
#'
#' * `k21`: First-order rate of transfer from first
#'   peripheral to central compartment, (for 2- and 3-compartment
#'   models)
#'
#' * `k13`: First-order rate of transfer from central to
#'   second peripheral compartment; (3-compartment model)
#'
#' * `k31`: First-order rate of transfer from second
#'   peripheral to central compartment (3-compartment model)
#'
#' * `vp`: Peripheral Volume (for 2- and 3- compartment models)
#'
#' * `vp2`: Peripheral Volume for 3rd compartment (3- compartment model)
#'
#' * `vss`: Volume of distribution at steady state; (1-, 2-, and 3-compartment models)
#'
#' * `t12alpha`: \eqn{t_{1/2,\alpha}}; (1-, 2-, and 3-compartment models)
#'
#' * `t12beta`: \eqn{t_{1/2,\beta}}; (2- and 3-compartment models)
#'
#' * `t12gamma`: \eqn{t_{1/2,\gamma}}; (3-compartment model)
#'
#' * `alpha`: \eqn{\alpha}; (1-, 2-, and 3-compartment models)
#'
#' * `beta`: \eqn{\beta}; (2- and 3-compartment models)
#'
#' * `gamma`: \eqn{\beta}; (3-compartment model)
#'
#' * `A`: true `A`; (1-, 2-, and 3-compartment models)
#'
#' * `B`: true `B`; (2- and 3-compartment models)
#'
#' * `C`: true `C`; (3-compartment model)
#'
#' * `fracA`: fractional A; (1-, 2-, and 3-compartment models)
#'
#' * `fracB`: fractional B; (2- and 3-compartment models)
#'
#' * `fracC`: fractional C; (3-compartment model)
#'
#' @author Matthew Fidler and documentation from Justin Wilkins, \email{justin.wilkins@@occams.com}
#'
#' @references Shafer S. L. `CONVERT.XLS`
#'
#' @references Rowland M, Tozer TN. Clinical Pharmacokinetics and Pharmacodynamics: Concepts and Applications (4th).
#' Clipping Williams & Wilkins, Philadelphia, 2010.
#'
#' @examples
#'
#' ## Note that rxode2 parses the names to figure out the best PK parameter
#'
#' params <- rxDerived(cl = 29.4, v = 23.4, Vp = 114, vp2 = 4614, q = 270, q2 = 73)
#'
#' ## That is why this gives the same results as the value before
#'
#' params <- rxDerived(CL = 29.4, V1 = 23.4, V2 = 114, V3 = 4614, Q2 = 270, Q3 = 73)
#'
#' ## You may also use micro-constants alpha/beta etc.
#'
#' params <- rxDerived(k12 = 0.1, k21 = 0.2, k13 = 0.3, k31 = 0.4, kel = 10, v = 10)
#'
#' ## or you can mix vectors and scalars
#'
#' params <- rxDerived(CL = 29.4, V = 1:3)
#'
#' ## If you want, you can round to a number of significant digits
#' ## with the `digits` argument:
#'
#' params <- rxDerived(CL = 29.4, V = 1:3, digits = 2)
#' @export
#' @family Utilities
rxDerived <- function(..., verbose = FALSE, digits = 0) {
  .lst <- list(...)
  if (inherits(.lst[[1]], "data.frame")) {
    .lst <- .lst[[1]]
  }
  .namesU <- toupper(names(.lst))
  .w <- which(regexpr(.rxDerivedReg, .namesU) != -1)
  if (length(.w) > 1L) {
    if (verbose) {
      message("parameters: ", paste(names(.lst)[.w], collapse = ","))
    }
    .lst <- as.data.frame(.lst)
    .linCmt <- .Call(
      `_linCmtParse`,
      names(.lst)[.w],
      c(
        "with(.lst,.rxDerivedCalc(",
        "list(",
        "0, 0, 0, 0, ",
        ", 0, 0, 0, 0),digits))"
      ),
      verbose
    )$str
    .env <- environment()
    eval(parse(text = .linCmt), envir = .env)
  } else {
    stop("cannot figure out PK parameters to convert", call. = FALSE)
  }
}

# rxDerived() evaluates a generated call to this; the conversion engine lives
# in rxode2lincmt
.rxDerivedCalc <- function(...) {
  rxode2lincmt::.calcDerived(...)
}

#' Get the information about the rxode2 derived parameter transformation
#'
#'
#' @param ... Parameters translated, should be unquoted and not assigned to anything.
#' @return Translation information; This list contains:
#'
#' - `$str` A named string of the parameters as seen in the underlying C/C++
#'   code. The parameters that are NA are not used in the linear
#'   compartment model calculations.
#'
#' - `$ncmt` the number of compartments in the model
#'
#' - `$trans` the rxode2 translation number of the parameterization
#'
#' This contains the linCmt()
#'   translation number, the number of compartments and the parameters
#' @export
#' @author Matthew L. Fidler
#' @keywords internal
#' @examples
#'
#' .rxTransInfo(cl, v , Vp, vp2, q, q2)
#'
#' .rxTransInfo(k12, k21, k13, k31, kel, v)
#'
#' .rxTransInfo(k12, k21, k13, k31, kel, v, ka)
#'
#' .rxTransInfo(CL, V)
#'
.rxTransInfo <- function(...) {
  .args <- as.list(match.call(expand.dots = TRUE))[-1]
  .args <- as.character(.args)
  .namesU <- toupper(as.character(.args))
  .w <- which(regexpr(.rxDerivedReg, .namesU) != -1)
  if (length(.w) > 1L) {
    .linCmt <- .Call(
      `_linCmtParse`,
      .args[.w],
      c(
        "",
        "",
        "tlag, F, rate1, dur1, ",
        ", tlag2, F2, rate2, dur2"
      ),
      FALSE
    )
    .str <- .linCmt$str
    .str <- strsplit(.str, ", +")[[1]]
    .str <- .str[-(1:2)]
    .str <- .str[c(1:6, 11)]
    .str <- vapply(
      seq_along(.str),
      function(i) {
        .num <- suppressWarnings(as.numeric(.str[i]))
        if (is.na(.num)) {
          return(.str[i])
        }
        NA_character_
      },
      character(1),
      USE.NAMES = FALSE
    )
    names(.str) <- c("p1", "v1", "p2", "p3", "p4", "p5", "ka")
    .linCmt$str <- .str
    .linCmt
  } else {
    stop("cannot figure out PK parameters to use", call. = FALSE)
  }
}

## nocov start
.dummy <- function() {
  #dummy import to make check() and CRAN happy
  .r <- rex::rex(start, end)
  .d <- data.table::data.table(a = 1)
}
## nocov end

#' Get the number of linear compartments
#'
#' @param obj rxode2 object
#' @return A named integer vector with the number of linear compartments (numLin, numLinSens and depotLin)
#' @export
#' @keywords internal
#' @author Matthew L. Fidler
.rxLinNcmt <- function(obj) {
  .mv <- rxModelVars(obj)
  .flag <- setNames(.mv$flags["linCmtFlg"], NULL)
  if (.flag <= 0) {
    c(numLin = 0L, numLinSens = 0L, depotLin = 0L)
  } else {
    .numLinSens <- floor(.flag / 100)
    .numLin <- floor((.flag - .numLinSens * 100) / 10)
    .depotLin <- floor((.flag - .numLinSens * 100 - .numLin * 10))
    c(numLin = .numLin, numLinSens = .numLinSens, depotLin = .depotLin)
  }
}

#' Get the linear compartment model states
#'
#' @param obj rxode2 type of object
#' @return compartment names
#' @export
#' @keywords internal
#' @author Matthew L. Fidler
.rxLinCmt <- function(obj) {
  .ncmt <- .rxLinNcmt(obj)
  .ret <- character(0)
  if (.ncmt["numLin"] <= 0) {
    return(.ret)
  }
  ## `numLin` counts every physical linCmt compartment, the depot included, so
  ## the number of disposition (central + peripheral) compartments -- and hence
  ## the number of structural parameters -- is `numLin - depotLin`.  Treating
  ## `numLin` as the disposition count invented a `peripheral1` for every oral
  ## model, which then dropped a same-named ODE state out of `rxStateOde()` (so
  ## it never got a sensitivity expansion) and tripped a bogus reserved-name
  ## collision (nlmixr2/rxode2#1119).
  .nDisp <- .ncmt["numLin"] - .ncmt["depotLin"]
  if (.nDisp <= 0) {
    return(.ret)
  }
  .vars <- c("p1", "v1", "p2", "p3", "p4", "p5")[seq_len(2 * .nDisp)]
  .periph <- if (.nDisp > 1L) paste0("peripheral", seq_len(.nDisp - 1L)) else character(0)
  if (.ncmt["depotLin"] > 0) {
    .ret <- c(.ret, "depot")
    .vars <- c(.vars, "ka")
  }
  .ret <- c(.ret, "central", .periph)
  if (.ncmt["numLinSens"] > 0L) {
    .ret <- c(
      .ret,
      unlist(
        lapply(c("central", .periph), function(.x) {
          paste0("rx__sens_", .x, "_BY_", .vars)
        }),
        use.names = FALSE
      )
    )
    if (.ncmt["depotLin"] > 0) {
      .ret <- c(.ret, "rx__sens_depot_BY_ka")
    }
  }
  unname(.ret)
}

#' Get the ODE states only
#'
#' @param obj rxode2 object
#' @return ODE states only
#' @export
#' @author Matthew L. Fidler
#' @examples
#' \donttest{
#' mod <- rxode2({
#'   Cp <- linCmt(Cl, V, Q2, V2, Q3, V3)
#'   ke0 <- log(2)/(50)
#'   d/dt(Ce) <- (Cp-Ce)*ke0
#' })
#'
#' rxStateOde(mod)
#'
#' rxState(mod)
#'
#' mod <- rxode2({
#'   Cp <- linCmt(Cl, V, Q2, V2, Q3, V3, ka)
#'   ke0 <- log(2)/(50)
#'   d/dt(Ce) <- (Cp-Ce)*ke0
#' }, linCmtSens="linCmtB")
#'
#' rxStateOde(mod)
#'
#' rxState(mod)
#' }
#'
#' @family Query model information
rxStateOde <- function(obj) {
  .state <- rxState(obj)
  .mv <- rxModelVars(obj)
  if (length(.mv$indLin) > 0L) {
    .state <- setdiff(.state, "output")
  }
  setdiff(.state, c(.rxLinCmt(obj), .rxLinCarry(.state)))
}

#' linCmt() carry states (`rx__carry_<k>__`) among state names
#'
#' They follow the linCmt() sensitivities and have no ODE behind them.
#' @param state state names
#' @return the carry state names
#' @noRd
.rxLinCarry <- function(state) {
  grep("^rx__carry_[0-9]+__$", state, value = TRUE)
}

#' Inverse CDFs for declared non-normal random effects
#'
#' These are the pieces a declared non-normal random effect is built
#' from (see the `dist()` line of an `ini({})` block).  The latent random
#' effect stays standard normal, `phiU()` maps it to a uniform, and the
#' family's inverse CDF maps that uniform to the random effect.
#'
#' `phiU()` is `phi()` bounded away from 0 and 1 by 1e-15.  `phi()`
#' saturates to exactly 0 or 1 in double precision around `|q| = 8.3`,
#' where an inverse CDF would return an infinity.
#'
#' `ibeta()`, `ibetaDer()` and `ibetaInv()` are the regularized
#' incomplete beta function, its derivative in `x` and its inverse -- ie
#' `pbeta()`, `dbeta()` and `qbeta()`.  `studentTCdf()`, `studentTDen()`
#' and `studentTInv()` are the Student t CDF, density and quantile,
#' written on the incomplete beta so the quantile is exactly the
#' inverse of the CDF at the same tolerance.
#'
#' `gammapDera()`, `ibetaDera()`, `ibetaDerb()` and `studentTCdfDnu()`
#' are the derivatives of those CDFs with respect to their SHAPE
#' parameters.  None has an elementary closed form, so they are central
#' differences with one Richardson extrapolation.  They exist so that
#' rxode2's derivative table is complete for these functions: without
#' them a model using an inverse CDF silently degrades to a one sided
#' finite difference, which is precisely wrong in the tails.
#'
#' @param q normal deviate (`phiU()`)
#' @param a first shape parameter
#' @param b second shape parameter
#' @param x value at which the CDF (or its derivative) is taken
#' @param p probability
#' @param nu degrees of freedom
#'
#' @return numeric vector, recycled to the longest argument
#'
#' @author Matthew L. Fidler
#'
#' @examples
#'
#' phiU(c(-9, 0, 9))
#'
#' ibetaInv(2, 3, 0.5) ## == qbeta(0.5, 2, 3)
#'
#' studentTInv(0.975, 6) ## == qt(0.975, 6)
#'
#' @export
#' @family Special functions
phiU <- function(q) {
  .Call(`_rxode2_phiU`, q, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
ibeta <- function(a, b, x) {
  .Call(`_rxode2_ibeta`, a, b, x, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
ibetaDer <- function(a, b, x) {
  .Call(`_rxode2_ibetaDer`, a, b, x, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
ibetaInv <- function(a, b, p) {
  .Call(`_rxode2_ibetaInv`, a, b, p, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
ibetaDera <- function(a, b, x) {
  .Call(`_rxode2_ibetaDera`, a, b, x, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
ibetaDerb <- function(a, b, x) {
  .Call(`_rxode2_ibetaDerb`, a, b, x, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
gammapDera <- function(a, x) {
  .Call(`_rxode2_gammapDera`, a, x, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
studentTDen <- function(x, nu) {
  .Call(`_rxode2_studentTDen`, x, nu, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
studentTCdf <- function(x, nu) {
  .Call(`_rxode2_studentTCdf`, x, nu, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
studentTCdfDnu <- function(x, nu) {
  .Call(`_rxode2_studentTCdfDnu`, x, nu, PACKAGE = "rxode2")
}

#' @rdname phiU
#' @export
studentTInv <- function(p, nu) {
  .Call(`_rxode2_studentTInv`, p, nu, PACKAGE = "rxode2")
}

#' Shape transforms for random effects
#'
#' Transforms of a random effect `eta` with an estimated shape parameter, used
#' as `cl <- tcl*exp(etaBoxCox(eta.cl, lambda))` (Petersson et al. 2009).  Each
#' keeps `eta = 0` at 0 and the rank order of `eta`, and has a shape giving the
#' identity, so the shape can be tested with a likelihood ratio test.
#' `etaBoxCox()` is `(exp(eta)^lambda - 1)/lambda`, which is `eta` at
#' `lambda = 0` and skews the distribution (roughly `lambda` in `(-3, 3)`).
#' `etaJohnDraper()` is the modulus transform
#' `sign(eta)*((abs(eta) + 1)^lambda - 1)/lambda`, the identity at
#' `lambda = 1`, which changes the tails symmetrically.  `etaYeoJohnson()` is
#' `((eta + 1)^lambda - 1)/lambda` for `eta >= 0` and
#' `-((1 - eta)^(2 - lambda) - 1)/(2 - lambda)` below, the identity at
#' `lambda = 1`, which skews.  `etaHeavyTail()` is `eta*abs(eta)^theta`
#' (Petersson's heavy-tailed transform), the identity at `theta = 0`, with
#' heavier tails for `theta > 0` and a symmetric bimodal shape for `theta` in
#' `(-1, 0)`.
#' `etaLogit()` is Petersson's logit transform
#' `(expit(logit(theta1) + eta) - theta1)*theta2` (`theta1` in `(0, 1)` sets the
#' skewness, `theta2 > 0` the width; it is near the identity for `theta1 = 0.5`,
#' `theta2 = 4`).  `etaSinhAsinh()` is the sinh-arcsinh transform of Jones and
#' Pewsey, centered so `eta = 0` stays at 0,
#' `sinh(delta*asinh(eta) - eps) + sinh(eps)`; `eps` sets the skewness and
#' `delta > 0` the tails (heavier above 1), the identity at `eps = 0`,
#' `delta = 1`.  `etaTukeyGH()` is Tukey's g-and-h transform
#' `(exp(g*eta) - 1)/g*exp(h*eta^2/2)`; `g` sets the skewness and `h >= 0` the
#' tails, the identity at `g = 0`, `h = 0`.
#' `exprelD(z, n)` is the n-th derivative of `(exp(z) - 1)/z`; it keeps every
#' derivative exact through a shape of 0.  `absPowLog(x, p, k)` is
#' `abs(x)^p*log(abs(x))^k` with its limit at `x = 0`, the derivative helper of
#' `etaHeavyTail()`.  In a model, named arguments are matched and expanded into the
#' positional call, eg `etaBoxCox(lambda = lcl, eta = eta.cl)`.
#'
#' @param eta random effect
#' @param lambda shape parameter
#' @param z value of `z`
#' @param n derivative order (non-negative integer)
#' @param theta heavy-tail shape parameter
#' @param x value of `x`
#' @param p power
#' @param k power of the log
#' @param theta1 logit skewness parameter, in `(0, 1)`
#' @param theta2 logit width parameter, positive
#' @param eps sinh-arcsinh skewness parameter
#' @param delta sinh-arcsinh tail parameter, positive
#' @param g Tukey g (skewness) parameter
#' @param h Tukey h (tail) parameter, non-negative
#' @return numeric vector, recycled to the longest argument
#' @references Petersson KJ, Hanze E, Savic RM, Karlsson MO. Semiparametric
#'   distributions with estimated shape parameters. Pharm Res. 2009;
#'   26(9):2174-85.
#'
#'   Jones MC, Pewsey A. Sinh-arcsinh distributions. Biometrika. 2009;
#'   96(4):761-80.
#' @author Matthew L. Fidler
#' @examples
#' etaBoxCox(c(-1, 0, 1), 0.5)
#' etaBoxCox(c(-1, 0, 1), 0) ## identity
#' etaJohnDraper(c(-1, 0, 1), 1) ## identity
#' etaYeoJohnson(c(-1, 0, 1), 1) ## identity
#' etaHeavyTail(c(-1, 0, 1), 0.5)
#' etaLogit(c(-1, 0, 1), 0.5, 4)
#' etaSinhAsinh(c(-1, 0, 1), 0, 1) ## identity
#' etaTukeyGH(c(-1, 0, 1), 0, 0) ## identity
#' exprelD(0, 0:3)
#' @export
#' @family Special functions
etaBoxCox <- function(eta, lambda) {
  .Call(`_rxode2_etaBoxCox`, eta, lambda, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaJohnDraper <- function(eta, lambda) {
  .Call(`_rxode2_etaJohnDraper`, eta, lambda, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
exprelD <- function(z, n) {
  .Call(`_rxode2_exprelD`, z, n, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaYeoJohnson <- function(eta, lambda) {
  .Call(`_rxode2_etaYeoJohnson`, eta, lambda, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaHeavyTail <- function(eta, theta) {
  .Call(`_rxode2_etaHeavyTail`, eta, theta, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaLogit <- function(eta, theta1, theta2) {
  .Call(`_rxode2_etaLogit`, eta, theta1, theta2, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaSinhAsinh <- function(eta, eps = 0, delta = 1) {
  .Call(`_rxode2_etaSinhAsinh`, eta, eps, delta, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
etaTukeyGH <- function(eta, g = 0, h = 0) {
  .Call(`_rxode2_etaTukeyGH`, eta, g, h, PACKAGE = "rxode2")
}

#' @rdname etaBoxCox
#' @export
absPowLog <- function(x, p, k) {
  .Call(`_rxode2_absPowLog`, x, p, k, PACKAGE = "rxode2")
}
