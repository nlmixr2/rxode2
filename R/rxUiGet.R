# backward-compatible list
.rxUiBackward <- c(
  "model.desc" = "modelDesc",
  "fun.txt" = "funTxt",
  "all.covs" = "allCovs"
)

#' Convert rxode2 UI object to object for `rxUiGet`
#'
#' @param obj rxode2 ui object
#' @param arg argument that you are trying to get from rxui
#' @param exact exact argument
#' @return object for `rxUiGet`
#' @author Matthew L. Fidler
#' @noRd
.uiToRxUiGet <- function(obj, arg, exact = TRUE) {
  if (is.list(obj) || inherits(obj, "raw")) {
    obj <- rxUiDecompress(obj)
  }
  .lst <- list(obj, exact)
  .arg <- .rxUiBackward[arg]
  if (is.na(.arg)) {
    .arg <- arg
  }
  class(.lst) <- c(.arg, "rxUiGet")
  .lst
}

#' @export
`$.rxUi` <- function(obj, arg, exact = TRUE) {
  # need to assign environment correctly for UDF
  #
  # The model() and rxode2() assign the parent environments for UDF
  # parsing, if the object is in that environment lock it and then
  # unlock on exit
  .f1 <- parent.frame(1)
  if (identical(topenv(.f1, NULL), globalenv())) {
    .udfEnvLocal(list(.f1, parent.frame(2))) # user code, the common case
  } else {
    .udfEnvLocal(.udfUserFrames(sys.nframe(), .f1, parent.frame(2)))
  }
  # the model's own user functions; the caller may parse what it read (as
  # nlmixr2est does with model text), so they stay a last resort there
  .meta <- .udfModelMeta(obj)
  .udfModelLocal(.meta)
  if (!identical(.f1, globalenv())) {
    .udfModelLocal(.meta, frame = .f1, weak = TRUE)
  }
  .obj <- .uiToRxUiGet(obj = obj, arg = arg, exact = exact)
  if (.rstudioComplete()) {
    # If Rstudio is running completion, then we need to simply
    # return a dummy object so it doesn't calculate the value.
    #
    # However, if the object actually exists, then use the rxUiGet.default method
    # to get the value.
    .v <- as.character(utils::methods("rxUiGet"))
    .cls <- class(.obj)[1]
    .method <- paste0("rxUiGet.", .cls)
    if (.method %in% .v) {
      # If there is a rstudio value in the method, assume that is what you
      # wish to return for the rstudio auto-completion method
      .rstudio <- attr(utils::getS3method("rxUiGet", .cls), "rstudio")
      if (is.null(.rstudio)) {
        return(list("calculated value"))
      } else if (is.na(.rstudio)) {
        # If it is NA, then return the value
        return(rxUiGet(.obj))
      } else {
        return(.rstudio)
      }
    }
  }
  rxUiGet(.obj)
}

#' S3 for getting information from UI model
#'
#' @param x list of (UIenvironment, exact).  UI environment is the
#'   parsed function for rxode2.  `exact` is a boolean that says if an
#'   exact match is required.
#' @param ... Other arguments
#' @return value that was requested from the UI object
#' @author Matthew Fidler
#' @family Developer API
#' @export
rxUiGet <- function(x, ...) {
  if (!inherits(x, "rxUiGet")) {
    stop("object is wrong type for `rxUiGet`")
  }
  UseMethod("rxUiGet")
}

#' @rdname rxUiGet
#' @export
rxUiGet.levels <- function(x, ...) {
  .x <- x[[1]]
  .mv <- rxModelVars(.x)
  .str <- .mv$strAssign
  .names <- names(.str)
  lapply(
    vapply(
      seq_along(.str),
      function(i) {
        paste0("levels(", .names[i], ") <- ", deparse1(.str[[i]]))
      },
      character(1),
      USE.NAMES = FALSE
    ),
    str2lang
  )
}
attr(rxUiGet.levels, "rstudio") <- quote(levels(a))

#' @rdname rxUiGet
#' @export
rxUiGet.state <- function(x, ...) {
  .ui <- x[[1]]
  rxModelVars(.ui)$state
}
attr(rxUiGet.state, "desc") <- "states associated with the model (in order)"
attr(rxUiGet.state, "rstudio") <- "state" # character

#' @rdname rxUiGet
#' @export
rxUiGet.stateDf <- function(x, ...) {
  .ui <- x[[1]]
  .mv <- rxModelVars(.ui)
  .state <- .mv$state
  .cmt <- .getCmtNum(.mv)
  if (.mv$flags["linCmtFlg"] != 0) {
    data.frame(
      "Compartment Number" = seq_along(.cmt),
      "Compartment Name" = names(.cmt),
      "Rate" = cmtSupportsInfusion_(.cmt, .mv),
      "Off" = cmtSupportsOff_(.cmt, .mv),
      "Internal #" = setNames(.cmt, NULL),
      check.names = FALSE
    )
  } else {
    data.frame("Compartment Number" = seq_along(.cmt), "Compartment Name" = names(.cmt), check.names = FALSE)
  }
}
attr(rxUiGet.stateDf, "desc") <- "states and cmt number data.frame"
attr(rxUiGet.stateDf, "rstudio") <- NA # passthrough

#' @export
#' @rdname rxUiGet
rxUiGet.statePropDf <- function(x, ...) {
  .ui <- x[[1]]
  .mv <- rxModelVars(.ui)
  do.call(
    rbind,
    lapply(seq_along(.mv$stateProp), function(i) {
      .prop <- .mv$stateProp[i]
      if (length(.prop) != 1) {
        return(NULL)
      }
      if (.prop == 0) {
        return(NULL)
      }
      .name <- names(.mv$stateProp)[i]
      .props <- character(0)
      if (bitwAnd(.prop, 1)) {
        .props <- c(.props, "ini")
      }
      if (bitwAnd(.prop, 2)) {
        .props <- c(.props, "f")
      }
      if (bitwAnd(.prop, 4)) {
        .props <- c(.props, "alag")
      }
      if (bitwAnd(.prop, 8)) {
        .props <- c(.props, "rate")
      }
      if (bitwAnd(.prop, 16)) {
        .props <- c(.props, "dur")
      }
      if (length(.props) == 0) {
        return(NULL)
      }
      data.frame("Compartment" = .name, "Property" = .props)
    })
  )
}
attr(rxUiGet.statePropDf, "rstudio") <- NA

#' @export
#' @rdname rxUiGet
rxUiGet.props <- function(x, ...) {
  .x <- x[[1]]
  .ini <- .x$iniDf
  .w <- !is.na(.ini$ntheta) & is.na(.ini$err)
  .pop <- .ini$name[.w]
  .w <- !is.na(.ini$ntheta) & !is.na(.ini$err)
  .resid <- .ini$name[.w]
  .w <- !is.na(.ini$neta1)
  ## group on the BASE condition, so a repeated (`same()`) block does not
  ## look like one extra level of variability per mirrored element
  .base <- .lotriBaseCondition(.ini$condition)
  .cnds <- unique(.base[.w])
  .var <- lapply(.cnds, function(cnd) {
    .w <- which(
      .base == cnd &
        .ini$neta1 == .ini$neta2
    )
    .ini$name[.w]
  })
  .mv <- rxGetModel(.x)
  .lin <- FALSE
  .doseExtra <- character(0)
  .mv <- rxModelVars(.x)
  if (!is.null(.x$.linCmtM)) {
    .lin <- TRUE
    if (.mv$extraCmt == 2L) {
      .doseExtra <- c("depot", "central")
    } else if (.mv$extraCmt == 1L) {
      .doseExtra <- "central"
    }
  }
  .predDf <- .x$predDf
  if (!.lin && any(.predDf$linCmt)) {
    .lin <- TRUE
    if (.mv$flags["ka"] == 1L) {
      .doseExtra <- c("depot", "central")
    } else {
      .doseExtra <- "central"
    }
  }
  .dose <- c(.doseExtra, .x$state)
  names(.var) <- .cnds
  .lhs <- .mv$lhs
  .state <- .mv$state
  .end <- unique(.rxEndpointSourceVar(.x))
  .end <- .end[.end %in% c(.lhs, .state)]
  .lhs <- .lhs[!(.lhs %in% .end)]
  .varLhs <- .x$varLhs
  .primary <- .lhs[.lhs %in% .varLhs]
  .secondary <- .lhs[!(.lhs %in% .primary)]
  list(
    pop = .pop,
    resid = .resid,
    group = .var,
    linCmt = .lin,
    cmt = .dose,
    output = list(primary = .primary, secondary = .secondary, endpoint = .end, state = .x$state),
    cmtProp = rxUiGet.statePropDf(x, ...)
  )
}
attr(rxUiGet.props, "desc") <- "rxode2 model properties"

#' @export
#' @rdname rxUiGet
rxUiGet.theta <- function(x, ...) {
  .x <- x[[1]]
  .ini <- .x$iniDf
  .w <- !is.na(.ini$ntheta)
  setNames(.ini$est[.w], .ini$name[.w])
}
attr(rxUiGet.theta, "desc") <- "Initial Population/Fixed Effects estimates, theta"
attr(rxUiGet.theta, "rstudio") <- c("theta" = 1.0) # named vector

#' @export
#' @rdname rxUiGet
rxUiGet.lstChr <- function(x, ...) {
  vapply(
    get("lstExpr", envir = x[[1]]),
    function(x) {
      deparse1(x)
    },
    character(1),
    USE.NAMES = FALSE
  )
}
#attr(rxUiGet.lstChr, "desc") <- "Get a character vector of the model expressions (by line)"

#' @export
#' @rdname rxUiGet
rxUiGet.omega <- function(x, ...) {
  .x <- x[[1]]
  .lotri <- lotri::as.lotri(.x$iniDf)
  if (inherits(.lotri, "matrix")) {
    attr(.lotri, "lotriEst") <- NULL
    class(.lotri) <- NULL
  } else {
    attr(.lotri, "lotriEst") <- NULL
    if (length(.lotri) == 0) {
      .lotri <- NULL
    } else if (!inherits(.lotri, "lotri")) {
      class(.lotri) <- c("lotri", class(.lotri))
    }
  }
  .lotri
}
attr(rxUiGet.omega, "desc") <- "Initial Random Effects variability matrix, omega"

#' @export
#' @rdname rxUiGet
rxUiGet.omegaSameMap <- function(x, ...) {
  ## Which etas repeat an earlier block, as `rxSymInvCholCreate(same=)`
  ## wants it.  Deliberately NOT carried as an attribute on `$omega`:
  ## `chol()`, `.foceiRepairOmega()` and friends drop attributes, and a
  ## silently dropped map would turn a repeated block back into
  ## independently estimated parameters.
  .iniDf <- x[[1]]$iniDf
  if (is.null(.iniDf)) {
    return(NULL)
  }
  .map <- .lotriSameMap(.iniDf)
  if (length(.map) == 0L || all(.map == 0L)) {
    return(NULL)
  }
  .map
}
attr(rxUiGet.omegaSameMap, "desc") <- "Map of omega blocks that repeat an earlier block"
attr(rxUiGet.omega, "rstudio") <- lotri::lotri(a + b ~ c(1, .1, 1))

#' @export
#' @rdname rxUiGet
rxUiGet.funTxt <- function(x, ...) {
  paste(rxUiGet.lstChr(x, ...), collapse = "\n")
}
attr(rxUiGet.funTxt, "desc") <- "Get function text for the model({}) block"
attr(rxUiGet.funTxt, "rstudio") <- "model text" # character

#' @export
#' @rdname rxUiGet
rxUiGet.allCovs <- function(x, ...) {
  get("covariates", envir = x[[1]])
}
attr(rxUiGet.allCovs, "desc") <- "Get all covariates defined in the model"
attr(rxUiGet.allCovs, "rstudio") <- "covariates" # character

#' @export
#' @rdname rxUiGet
rxUiGet.muRefTable <- function(x, ...) {
  .x <- x[[1]]
  .exact <- x[[2]]
  .muRef <- get("muRefDataFrame", .x)
  if (length(.muRef$theta) == 0) {
    return(NULL)
  }
  .muRefCov <- rbind(
    get("muRefCovariateDataFrame", .x),
    get("mu2RefCovariateReplaceDataFrame", .x)[, c("theta", "covariate", "covariateParameter")]
  )
  if (length(.muRefCov$theta) > 0) {
    .env <- new.env(parent = emptyenv())
    lapply(seq_along(.muRefCov$theta), function(i) {
      .theta <- .muRefCov$theta[i]
      .cov <- paste0(.muRefCov$covariate[i], "*", .muRefCov$covariateParameter[i])
      if (exists(.theta, .env)) {
        assign(.theta, c(get(.theta, .env), .cov), .env)
      } else {
        assign(.theta, .cov, .env)
      }
    })
    .muRef$covariates <- vapply(
      .muRef$theta,
      function(theta) {
        if (exists(theta, .env)) {
          return(paste(get(theta, .env), collapse = " + "))
        }
        return("")
      },
      character(1),
      USE.NAMES = FALSE
    )
  }
  .muRef
}
attr(rxUiGet.muRefTable, "desc") <- "table of mu-referenced items in a model"
attr(rxUiGet.muRefTable, "rstudio") <- NA # passthrough

# Literal uses of each name in the model lines (an assignment counts its
# right-hand side only); 2L (">1", conservative) when the lines are unknown.
.muRefNameUses <- function(lst, names) {
  .names <- as.character(names)
  if (is.null(lst)) {
    return(stats::setNames(rep(2L, length(.names)), .names))
  }
  .cnt <- function(e, nm) {
    if (is.name(e)) {
      return(as.integer(identical(as.character(e), nm)))
    }
    if (is.call(e)) {
      return(sum(vapply(as.list(e)[-1L], .cnt, integer(1), nm = nm)))
    }
    0L
  }
  .asg <- function(e) {
    is.call(e) && length(e) == 3L && (identical(e[[1]], quote(`<-`)) || identical(e[[1]], quote(`=`)))
  }
  stats::setNames(
    vapply(
      .names,
      function(nm) {
        sum(vapply(lst, function(e) .cnt(if (.asg(e)) e[[3]] else e, nm), integer(1)))
      },
      integer(1)
    ),
    .names
  )
}

#' @export
#' @rdname rxUiGet
rxUiGet.muRefUse <- function(x, ...) {
  .x <- x[[1]]
  .lst <- tryCatch(get("lstExpr", .x), error = function(e) NULL)
  .ini <- get("iniDf", .x)
  .pairs <- get("muRefDataFrame", .x)
  .pairs$nEtaOnTheta <- vapply(.pairs$theta, function(th) sum(.pairs$theta == th), integer(1), USE.NAMES = FALSE)
  .pairs$thetaUses <- unname(.muRefNameUses(.lst, .pairs$theta))
  .pairs$etaUses <- unname(.muRefNameUses(.lst, .pairs$eta))
  .cov <- get("muRefCovariateDataFrame", .x)
  .cov$coefFixed <- as.logical(.ini$fix[match(.cov$covariateParameter, .ini$name)])
  .cov$coefUses <- unname(.muRefNameUses(.lst, .cov$covariateParameter))
  list(pairs = .pairs, cov = .cov)
}
attr(rxUiGet.muRefUse, "desc") <- "mu-reference pairs and covariates with sharing information"
attr(rxUiGet.muRefUse, "rstudio") <- NA # passthrough

#' @rdname rxUiGet
#' @export
rxUiGet.multipleEndpoint <- function(x, ...) {
  .x <- x[[1]]
  .exact <- x[[2]]
  .info <- get("predDf", .x)
  if (is.null(.info)) {
    return(invisible())
  }
  if (length(.info$cond) == 1) {
    return(NULL)
  }
  # show the user's variable, not a generated endpoint alias
  .info$var <- .rxEndpointSourceVar(.x)
  if (getOption("rxode2.combine.dvid", TRUE)) {
    .info <- .info[order(.info$dvid), ]
  }
  .info <- with(
    .info,
    data.frame(
      variable = paste(var, "~", ifelse(use.utf(), "\u2026", "...")),
      cmt = paste0("cmt='", cond, "' or cmt=", cmt),
      "dvid*" = ifelse(is.na(dvid), "", paste0("dvid='", cond, "' or dvid=", dvid)),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  )
  if (!getOption("rxode2.combine.dvid", TRUE)) {
    .info <- .info[, names(.info) != "dvid*"]
  }
  .info
}
attr(rxUiGet.multipleEndpoint, "desc") <- "table of multiple endpoint translations"
attr(rxUiGet.multipleEndpoint, "rstudio") <- NA
#' This is a generic function for deparsing certain objects when
#' printing out a rxode2 object.  Currently it is used for any meta-information
#'
#' @param object object to be deparsed
#' @param var variable name to be assigned
#' @return parsed R expression that can be used for printing and
#'   `as.function()` calls.
#' @family Developer API
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' mat <- matrix(c(1, 0.1, 0.1, 1), 2, 2, dimnames=list(c("a", "b"), c("a", "b")))
#'
#' rxUiDeparse(matrix(c(1, 0.1, 0.1, 1), 2, 2, dimnames=list(c("a", "b"), c("a", "b"))), "x")
rxUiDeparse <- function(object, var) {
  UseMethod("rxUiDeparse")
}

#' @rdname rxUiDeparse
#' @export
rxUiDeparse.lotriFix <- function(object, var) {
  .val <- lotri::lotriAsExpression(object)
  bquote(.(str2lang(var)) <- .(.val))
}

#' @rdname rxUiDeparse
#' @export
rxUiDeparse.default <- function(object, var) {
  # This is a default method for deparsing objects
  if (checkmate::testMatrix(object, any.missing = FALSE, row.names = "strict", col.names = "strict")) {
    .dn <- dimnames(object)
    if (identical(.dn[[1]], .dn[[2]]) && isSymmetric(object)) {
      return(rxUiDeparse.lotriFix(object, var))
    }
  }
  # keep the line breaks: the statements of a function body need them to parse
  .ret <- try(str2lang(paste0(var, "<-", paste(deparse(object), collapse = "\n"))), silent = TRUE)
  if (inherits(.ret, "try-error")) {
    .ret <- str2lang("NULL")
  }
  .ret
}

#' @rdname rxUiGet
#' @export
rxUiGet.funPrint <- function(x, ...) {
  .x <- x[[1]]
  .ls <- setdiff(ls(.x$meta, all.names = TRUE), ".simModelBase")
  .hasIni <- length(.x$iniDf$cond) > 0
  .ret <- vector("list", length(.ls) + ifelse(.hasIni, 3, 2))
  .ret[[1]] <- quote(`{`)
  for (.i in seq_along(.ls)) {
    .var <- .ls[.i]
    .val <- .x$meta[[.ls[.i]]]
    .ret[[.i + 1]] <- rxUiDeparse(.val, .var)
  }
  .theta <- x$theta
  .omega <- x$omega
  if (.hasIni) {
    .len <- length(.ls)
    .ret[[.len + 2]] <- .x$iniFun
    .ret[[.len + 3]] <- .x$modelFun
  } else {
    .len <- length(.ls)
    .ret[[.len + 2]] <- .x$modelFun
  }
  .ret
}
attr(rxUiGet.funPrint, "desc") <- "Normalized, quoted model function (for printing)"

#' @export
#' @rdname rxUiGet
rxUiGet.fun <- function(x, ...) {
  .ret <- rxUiGet.funPrint(x, ...)
  # read by .udfModelRebind() when the function is run
  .udfMeta <- .udfModelMeta(x[[1]])
  .ret2 <- function() {}
  body(.ret2) <- as.call(.ret)
  .ret2
}
attr(rxUiGet.fun, "desc") <- "Normalized model function"
attr(rxUiGet.fun, "rstudio") <- function() {}

#' @export
#' @rdname rxUiGet
rxUiGet.funPartsDigest <- function(x, ...) {
  .ui <- x[[1]]
  list(
    normModel = .ui$mv0$model["normModel"],
    iniDf = .ui$iniDf,
    errLinesI = .ui$predDf$line,
    errLines = vapply(
      .ui$predDf$line,
      function(l) {
        deparse1(.ui$lstExpr[[l]])
      },
      character(1),
      USE.NAMES = FALSE
    ),
    # Now get environment specific differences in the model
    # This changes how models can be expressed (and their output)
    allow.ini = getOption("rxode2.syntax.allow.ini", TRUE),
    # Defined lower level functions and udf functions
    definedFuns = ls(.symengineFs(), all.names = TRUE),
    # Defined rxUdfUi methods
    uiFuns = as.character(utils::methods("rxUdfUi")),
    # Add version of rxode2
    rxVersion = .rxVersion
  )
}

#' @export
#' @rdname rxUiGet
rxUiGet.md5 <- function(x, ...) {
  digest::digest(rxUiGet.funPartsDigest(x, ...), algo = "md5")
}
attr(rxUiGet.md5, "desc") <- "MD5 hash of the UI model"
attr(rxUiGet.md5, "rstudio") <- "md5 hash of the model"

#' @export
#' @rdname rxUiGet
rxUiGet.sha1 <- function(x, ...) {
  digest::digest(rxUiGet.funPartsDigest(x, ...), algo = "sha1")
}
attr(rxUiGet.sha1, "desc") <- "SHA1 hash of the UI model"
attr(rxUiGet.sha1, "rstudio") <- "sha1 hash of the model"

sha1.rxUi <- function(x, digits = 14L, zapsmall = 7L, ..., algo = "sha1") {
  digest::sha1(rxUiGet.funPartsDigest(list(x)), digits = digits, zapsmall = zapsmall, ..., algo = algo)
}

#' @export
#' @rdname rxUiGet
rxUiGet.ini <- function(x, ...) {
  get("iniDf", x[[1]])
}
attr(rxUiGet.ini, "desc") <- "Model initializations/bounds object"
attr(rxUiGet.ini, "rstudio") <- NA

#'@export
#' @rdname rxUiGet
rxUiGet.iniFun <- function(x, ...) {
  .x <- x[[1]]
  .arg <- class(x)[1]
  lotri::lotriDataFrameToLotriExpression(.x$iniDf, useIni = TRUE)
}
attr(rxUiGet.iniFun, "desc") <- "normalized, quoted `ini()` block"
attr(rxUiGet.iniFun, "rstudio") <- quote(ini({}))

#' @export
#' @rdname rxUiGet
rxUiGet.modelFun <- function(x, ...) {
  .x <- x[[1]]
  bquote(model(.(as.call(c(quote(`{`), .rxPdeIniGridRestore(.x$lstExpr))))))
}
attr(rxUiGet.modelFun, "desc") <- "normalized, quoted `model()` block"
attr(rxUiGet.modelFun, "rstudio") <- quote(model({}))

#' @export
#' @rdname rxUiGet
rxUiGet.model <- rxUiGet.modelFun


#' @export
#' @rdname rxUiGet
rxUiGet.modelDesc <- function(x, ...) {
  .mv <- get("mv0", x[[1]])
  .mvL <- get("mvL", x[[1]])
  if (!is.null(.mvL)) {
    # With the new linear models, need to remove anything from them
    .rxUiLinCompartmentNames <- c("depot", "central", "peripheral1", "peripheral2")
    .state <- .mvL$state[
      !((.mvL$state %in% .rxUiLinCompartmentNames) |
        startsWith(.mvL$state, "rx__sens_") |
        startsWith(.mvL$state, "rx__carry_"))
    ]
    return(sprintf(
      "rxode2-based solved PK %s-compartment model%s%s",
      .mvL$flags["ncmt"],
      ifelse(.mv$extraCmt == 2, " with first-order absorption", ""),
      ifelse(length(.state) == 0L, "", sprintf(" mixed with free from %d-cmt ODE model", length(.state)))
    ))
  } else if (length(.mv$state) > 0) {
    return(sprintf("rxode2-based free-form %d-cmt ODE model", length(.mv$state)))
  } else {
    return("rxode2-based Pred model")
  }
}
attr(rxUiGet.modelDesc, "desc") <- "Model description (ie linear compartment, pred, ode etc)"
attr(rxUiGet.modelDesc, "rstudio") <- "model description"

#' @export
#' @rdname rxUiGet
rxUiGet.thetaLower <- function(x, ...) {
  .x <- x[[1]]
  .ini <- .x$iniDf
  .w <- !is.na(.ini$ntheta)
  setNames(.ini$lower[.w], .ini$name[.w])
}
attr(rxUiGet.thetaLower, "desc") <- "thetaLower"
attr(rxUiGet.thetaLower, "rstudio") <- c("thetaLower" = 1.0) # named vector

#' @export
#' @rdname rxUiGet
rxUiGet.thetaUpper <- function(x, ...) {
  .x <- x[[1]]
  .ini <- .x$iniDf
  .w <- !is.na(.ini$ntheta)
  setNames(.ini$upper[.w], .ini$name[.w])
}
attr(rxUiGet.thetaUpper, "desc") <- "thetaUpper"
attr(rxUiGet.thetaUpper, "rstudio") <- c("thetaUpper" = 1.0) # named vector

# Variable names and the lhs each defines, from the eta/theta/cov/level lhs frames
.uiVarLhsPairs <- function(x) {
  .x <- x[[1]]
  .eta <- get("etaLhsDf", .x)
  .theta <- get("thetaLhsDf", .x)
  .cov <- get("covLhsDf", .x)
  if (exists("levelLhsDf", .x)) {
    .level <- get("levelLhsDf", .x)
  } else {
    .level <- list(level = character(0), lhs = character(0))
  }
  list(
    var = c(.eta$eta, .theta$theta, .cov$cov, .level$level),
    lhs = c(.eta$lhs, .theta$lhs, .cov$lhs, .level$lhs)
  )
}

#' @export
#' @rdname rxUiGet
rxUiGet.lhsVar <- function(x, ...) {
  .p <- .uiVarLhsPairs(x)
  setNames(.p$var, .p$lhs)
}

#' @export
#' @rdname rxUiGet
rxUiGet.varLhs <- function(x, ...) {
  .p <- .uiVarLhsPairs(x)
  setNames(.p$lhs, .p$var)
}
attr(rxUiGet.varLhs, "desc") <- "var->lhs translation"
attr(rxUiGet.varLhs, "rstudio") <- c("varLhs" = "lhs") # character

#' @export
#' @rdname rxUiGet
rxUiGet.lhsEta <- function(x, ...) {
  .x <- x[[1]]
  .eta <- get("etaLhsDf", .x)
  setNames(.eta$eta, .eta$lhs)
}
attr(rxUiGet.lhsEta, "desc") <- "lhs->eta translation"
attr(rxUiGet.lhsEta, "rstudio") <- c("lhsEta" = "eta") # character

#' @export
#' @rdname rxUiGet
rxUiGet.lhsTheta <- function(x, ...) {
  .x <- x[[1]]
  .eta <- get("thetaLhsDf", .x)
  setNames(.eta$theta, .eta$lhs)
}
attr(rxUiGet.lhsTheta, "desc") <- "lhs->theta translation"
attr(rxUiGet.lhsTheta, "rstudio") <- c("lhsTheta" = "theta") # character

#' @export
#' @rdname rxUiGet
rxUiGet.lhsCov <- function(x, ...) {
  .x <- x[[1]]
  .cov <- get("covLhsDf", .x)
  setNames(.cov$cov, .cov$lhs)
}
attr(rxUiGet.lhsCov, "desc") <- "lhs->cov translation"
attr(rxUiGet.lhsCov, "rstudio") <- c("lhsCov" = "cov") # character

#' @export
#' @rdname rxUiGet
rxUiGet.etaLhs <- function(x, ...) {
  .x <- x[[1]]
  .eta <- get("etaLhsDf", .x)
  setNames(.eta$lhs, .eta$eta)
}
attr(rxUiGet.etaLhs, "desc") <- "eta->lhs translation"
attr(rxUiGet.etaLhs, "rstudio") <- c("etaLhs" = "etaLhs") # character

#' @export
#' @rdname rxUiGet
rxUiGet.thetaLhs <- function(x, ...) {
  .x <- x[[1]]
  .theta <- get("thetaLhsDf", .x)
  setNames(.theta$lhs, .theta$theta)
}
attr(rxUiGet.thetaLhs, "desc") <- "theta->lhs translation"
attr(rxUiGet.thetaLhs, "rstudio") <- c("theta" = "lhs")

#' @export
#' @rdname rxUiGet
rxUiGet.covLhs <- function(x, ...) {
  .x <- x[[1]]
  .cov <- get("covLhsDf", .x)
  setNames(.cov$lhs, .cov$cov)
}
attr(rxUiGet.covLhs, "desc") <- "cov->lhs translation"
attr(rxUiGet.covLhs, "rstudio") <- "covLhs" # character

#' @export
#' @rdname rxUiGet
rxUiGet.levelLhs <- function(x, ...) {
  .x <- x[[1]]
  if (exists("levelLhsDf", .x)) {
    .level <- get("levelLhsDf", .x)
  } else {
    .level <- list(level = character(0), lhs = character(0))
  }
  setNames(.level$lhs, .level$level)
}
attr(rxUiGet.levelLhs, "desc") <- "level->lhs translation"
attr(rxUiGet.levelLhs, "rstudio") <- "levelLhs" # character

#' @export
#' @rdname rxUiGet
rxUiGet.default <- function(x, ...) {
  .arg <- class(x)[1]
  .ui <- x[[1]]
  if (!exists(.arg, envir = .ui)) {
    .meta <- get("meta", envir = .ui)
    if (exists(.arg, envir = .meta)) {
      return(get(.arg, envir = .meta))
    }
    return(NULL)
  }
  get(.arg, .ui)
}

.rxUiGetEnvInfo <- c(
  "model" = "Original Model (with comments if available)",
  "meta" = "Model meta information",
  "iniDf" = "Initialization data frame for UI"
)

.rxUiDevelop <- new.env(parent = emptyenv())
.rxUiDevelop$enable <- FALSE

#' rxUiDevelop - Enable/Disable rxUi development.  Here all $ completions are given
#'
#'
#' @param enable boolean to enable/disable rxUi development mode.
#' @return nothing, called for side effects
#' @family Developer API
#' @export
#' @author Matthew L. Fidler
#' @examples
#'
#' rxUiDevelop(TRUE)
#' rxUiDevelop(FALSE)
rxUiDevelop <- function(enable = TRUE) {
  .rxUiDevelop$enable <- enable
}

.rxUiGetSupportedDollars <- function() {
  .v <- as.character(utils::methods("rxUiGet"))
  .v <- .v[.v != "rxUiGet.default"]
  .cls <- vapply(
    .v,
    function(methodStr) {
      substr(methodStr, 9, nchar(methodStr))
    },
    character(1),
    USE.NAMES = FALSE
  )
  .v <- vapply(
    .cls,
    function(cls) {
      .desc <- attr(utils::getS3method("rxUiGet", cls), "desc")
      if (is.null(.desc)) {
        if (.rxUiDevelop$enable) {
          .desc <- " "
        } else {
          .desc <- ""
        }
      }
      if (is.character(.desc)) {
        .desc
      } else {
        message("Bad description for rxUiGet method: ", cls, " - should be character or NULL, got: ", class(.desc))
        ""
      }
    },
    character(1),
    USE.NAMES = TRUE
  )
  # Take out any "hidden methods"
  .w <- which(.v != "")
  .v <- c(.v[.w], .rxUiGetEnvInfo)
  .v
}

#' @export
str.rxUi <- function(object, ...) {
  cat("rxode2 model function\n")
  .s <- .rxUiGetSupportedDollars()
  cat(paste(
    strtrim(
      paste(
        vapply(
          names(.s),
          function(x) {
            .nchar <- nchar(x)
            if (.nchar >= 10) {
              return(paste0(" $ ", x, ": "))
            } else {
              return(paste0(" $ ", x, paste(rep(" ", 10 - .nchar), collapse = ""), ": "))
            }
          },
          character(1),
          USE.NAMES = FALSE
        ),
        .s
      ),
      128
    ),
    collapse = "\n"
  ))
  cat("\n")
  invisible()
}

#' @export
.DollarNames.rxUi <- function(x, pattern) {
  .cmp <- names(.rxUiGetSupportedDollars())
  grep(pattern, .cmp, value = TRUE)
}
