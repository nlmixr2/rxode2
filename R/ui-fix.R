#' Parenthesize negative literals that are operands of an arithmetic operator
#'
#' A negative number substituted for a variable deparses without parentheses
#' (`-lsd` becomes `--0.3`, `-k^2` becomes `--0.5^2`), which is a syntax error
#' or changes the precedence.
#' @param call call whose arguments were already substituted
#' @return `call` with negative numeric operands wrapped in
#'   parentheses
#' @noRd
.rxFixPopParen <- function(call) {
  if (!is.name(call[[1]]) || !(as.character(call[[1]]) %in% c("-", "+", "*", "/", "^", "**"))) {
    return(call)
  }
  for (i in seq_along(call)[-1]) {
    if (is.numeric(call[[i]]) && length(call[[i]]) == 1L && !is.na(call[[i]]) && call[[i]] < 0) {
      call[[i]] <- as.call(list(quote(`(`), call[[i]]))
    }
  }
  call
}

#' Hard fix population variables
#'
#' @param item expression to consider
#' @param var variable list to fix
#' @param isLhs is the expression a lhs expression?
#' @return expression with variables replaced with constants
#' @noRd
#' @author Matthew L. Fidler
.rxFixPopVar <- function(item, var, isLhs = FALSE) {
  if (is.atomic(item)) {
    return(item)
  }
  if (is.name(item)) {
    .n <- as.character(item)
    .n <- var[.n]
    if (!is.na(.n)) {
      return(setNames(.n, NULL))
    }
    return(item)
  } else if (is.call(item)) {
    if (isLhs && identical(item[[1]], quote(`/`))) {
      # handle d/dt() differently so that d doesn't get renamed
      .num <- item[[2]]
      .denom <- item[[3]]
      if (is.call(.num)) {
        .num <- as.call(lapply(.num, .rxFixPopVar, var = var, isLhs = TRUE))
      }
      if (is.call(.denom)) {
        .denom <- as.call(lapply(.denom, .rxFixPopVar, var = var, isLhs = TRUE))
      }
      return(as.call(c(list(item[[1]]), .num, .denom)))
    } else if (isLhs && length(item) == 2L && is.numeric(item[[2]])) {
      .env <- new.env(parent = emptyenv())
      .env$new <- NULL
      lapply(seq_along(var), function(i) {
        if (!is.null(.env$new)) {
          return(NULL)
        }
        .curVal <- setNames(var[i], NULL)
        .old <- str2lang(names(var[i]))
        if (identical(item[[1]], .old)) {
          .env$new <- .curVal
        }
        return(NULL)
      })
      if (!is.null(.env$new)) {
        # handle x(0) = items
        return(as.call(c(.env$new, lapply(item[-1], .rxFixPopVar, var = var, isLhs = isLhs))))
      }
    }
    if (
      identical(item[[1]], quote(`=`)) ||
        identical(item[[1]], quote(`<-`)) ||
        identical(item[[1]], quote(`~`))
    ) {
      .elhs <- lapply(item[c(-1, -3)], .rxFixPopVar, var = var, isLhs = TRUE)
      .erhs <- lapply(item[c(-1, -2)], .rxFixPopVar, var = var, isLhs = FALSE)
      return(as.call(c(item[[1]], .elhs, .erhs)))
    } else {
      return(.rxFixPopParen(as.call(c(list(item[[1]]), lapply(item[-1], .rxFixPopVar, var = var, isLhs = isLhs)))))
    }
  } else {
    stop("unknown expression", call. = FALSE)
  }
}

#' Apply the fixed population estimated parameters
#'
#' @param ui rxode2 ui function
#' @param returnNull boolean for if unchanged values should return the
#'   original ui (`FALSE`) or null (`TRUE`)
#' @return when `returnNull` is TRUE, NULL if nothing was changed, or
#'   the changed model ui.  When `returnNull` is FALSE, return a ui no
#'   matter if it is changed or not.
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' One.comp.transit.allo <- function() {
#'  ini({
#'    # Where initial conditions/variables are specified
#'    lktr <- log(1.15)  #log k transit (/h)
#'    lcl  <- log(0.15)  #log Cl (L/hr)
#'    lv   <- log(7)     #log V (L)
#'    ALLC <- fix(0.75)  #allometric exponent cl
#'    ALLV <- fix(1.00)  #allometric exponent v
#'    prop.err <- 0.15   #proportional error (SD/mean)
#'    add.err <- 0.6     #additive error (mg/L)
#'    eta.ktr ~ 0.5
#'    eta.cl ~ 0.1
#'    eta.v ~ 0.1
#'  })
#'  model({
#'    #Allometric scaling on weight
#'    cl <- exp(lcl + eta.cl + ALLC * logWT70)
#'    v  <- exp(lv + eta.v + ALLV * logWT70)
#'    ktr <- exp(lktr + eta.ktr)
#'    # RxODE-style differential equations are supported
#'    d/dt(depot)   = -ktr * depot
#'    d/dt(central) =  ktr * trans - (cl/v) * central
#'    d/dt(trans)   =  ktr * depot - ktr * trans
#'    ## Concentration is calculated
#'    cp = central/v
#'    # And is assumed to follow proportional and additive error
#'    cp ~ prop(prop.err) + add(add.err)
#'  })
#' }
#'
#' m <- rxFixPop(One.comp.transit.allo)
#' m
#'
#' # now everything is already fixed, so calling again will do nothing
#'
#' rxFixPop(m)
#'
#' # if you call it with returnNull=TRUE when no changes have been
#' # performed, the function will return NULL
#'
#' rxFixPop(m, returnNull=TRUE)
#'
#' @family Model UI and piping
rxFixPop <- function(ui, returnNull = FALSE) {
  checkmate::assertLogical(returnNull, any.missing = FALSE, len = 1, null.ok = FALSE)
  .model <- rxUiDecompress(assertRxUi(ui))
  .model <- .copyUi(.model)
  .iniDf <- .model$iniDf
  # a mixture proportion (ui$mixProbs) is structural: mix() requires it as a named
  # model-block variable, so it cannot be literally substituted with its (fixed)
  # value -- doing so makes the re-parse below throw from mix().  Exclude it.
  .mixProbs <- tryCatch(.model$mixProbs, error = function(e) NULL)
  .w <- which(!is.na(.iniDf$ntheta) & is.na(.iniDf$err) & .iniDf$fix & !(.iniDf$name %in% .mixProbs))
  if (length(.w) == 0L) {
    if (returnNull) {
      return(NULL)
    }
    return(.model)
  }
  .v <- setNames(.iniDf$est[.w], .iniDf$name[.w])
  .lst <- lapply(.model$lstExpr, function(e) {
    .rxFixPopVar(e, .v)
  })
  .iniDf <- .iniDf[-.w, ]
  .iniDf$ntheta <- ifelse(is.na(.iniDf$ntheta), NA_integer_, seq_along(.iniDf$ntheta))
  assign("iniDf", .iniDf, envir = .model)
  suppressMessages({
    model(.model) <- .lst
    .model
  })
}
#' Fixed residual parameters named in a line
#'
#' @param line parsed line to check
#' @param errs fixed residual parameter names to check against
#' @return the subset of `errs` named in `line`
#' @noRd
#' @author Matthew L. Fidler
.lineFixedRes <- function(line, errs) {
  errs[errs %in% all.names(line)]
}

#' Literally fix residual parameters
#'
#' @inheritParams rxFixPop
#' @return model with residual parameters literally fixed in the model
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' One.comp.transit.allo <- function() {
#'  ini({
#'    # Where initial conditions/variables are specified
#'    lktr <- log(1.15)  #log k transit (/h)
#'    lcl  <- log(0.15)  #log Cl (L/hr)
#'    lv   <- log(7)     #log V (L)
#'    ALLC <- 0.75  #allometric exponent cl
#'    ALLV <- 1.00  #allometric exponent v
#'    prop.err <- fix(0.15)   #proportional error (SD/mean)
#'    add.err <- fix(0.6)     #additive error (mg/L)
#'    eta.ktr ~ 0.5
#'    eta.cl ~ 0.1
#'    eta.v ~ 0.1
#'  })
#'  model({
#'    #Allometric scaling on weight
#'    cl <- exp(lcl + eta.cl + ALLC * logWT70)
#'    v  <- exp(lv + eta.v + ALLV * logWT70)
#'    ktr <- exp(lktr + eta.ktr)
#'    # RxODE-style differential equations are supported
#'    d/dt(depot)   = -ktr * depot
#'    d/dt(central) =  ktr * trans - (cl/v) * central
#'    d/dt(trans)   =  ktr * depot - ktr * trans
#'    ## Concentration is calculated
#'    cp = central/v
#'    # And is assumed to follow proportional and additive error
#'    cp ~ prop(prop.err) + add(add.err)
#'  })
#' }
#'
#' m <- rxFixRes(One.comp.transit.allo)
#' @family Model UI and piping
rxFixRes <- function(ui, returnNull = FALSE) {
  checkmate::assertLogical(returnNull, any.missing = FALSE, len = 1, null.ok = FALSE)
  .model <- rxUiDecompress(assertRxUi(ui))
  .model <- .copyUi(.model)
  .iniDf <- .model$iniDf
  .w <- which(!is.na(.iniDf$ntheta) & !is.na(.iniDf$err) & .iniDf$fix)
  .lstExpr0 <- .model$lstExpr
  .isEndpoint <- vapply(
    .lstExpr0,
    function(.item) {
      is.call(.item) && identical(.item[[1]], quote(`~`))
    },
    logical(1),
    USE.NAMES = FALSE
  )
  # a literal residual value (e.g. add(0.5), c(p0=0, 1)) is already literal in
  # the model; its auto-generated FIX row is never named there, so skip it
  .w <- .w[.iniDf$name[.w] %in% unlist(lapply(.lstExpr0[.isEndpoint], all.names))]
  if (length(.w) == 0L) {
    if (returnNull) {
      return(NULL)
    }
    return(.model)
  }
  .v <- setNames(.iniDf$est[.w], .iniDf$name[.w])
  .env <- new.env(parent = emptyenv())
  .env$fix <- .iniDf$name[.w]
  .lst <- do.call(
    c,
    lapply(.lstExpr0, function(.item) {
      # assign each value before the first line naming it
      .cerr <- .lineFixedRes(.item, .env$fix)
      .env$fix <- setdiff(.env$fix, .cerr)
      c(lapply(.cerr, function(.e) str2lang(paste0(.e, " <- ", .v[.e]))), list(.item))
    })
  )

  .iniDf <- .iniDf[-.w, ]
  .iniDf$ntheta <- ifelse(is.na(.iniDf$ntheta), NA_integer_, seq_along(.iniDf$ntheta))
  assign("iniDf", .iniDf, envir = .model)
  suppressMessages({
    model(.model) <- .lst
    .model
  })
}
